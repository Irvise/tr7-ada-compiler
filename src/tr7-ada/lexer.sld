;;; Ada 2022 lexer for the tr7-ada compiler.
(define-library (tr7-ada lexer)
  (export tokenize token-kind token-value token-line token-column
          token=? token-is-keyword? token-is-value?
          ada-keywords ada-keyword?)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) ada-error remove-underscores)
          (only (tr7-ada exact-numbers) exact-rational->fixnum parse-exact-real)
          )
  (begin
;; ---------------------------------------------------------------------------
;;; Lexer
;; ---------------------------------------------------------------------------

(define ada-keywords
  '(abort abs abstract accept access aliased all and array at begin body case
    constant declare delay delta digits do else elsif end entry exception exit
    for function generic goto if in interface is limited loop mod new not null
    of or others out overriding package pragma private procedure protected raise
    range record rem renames requeue return reverse select separate some subtype
    synchronized tagged task terminate then type until use when while with xor))

(define (ada-keyword? sym) (and (memq sym ada-keywords) #t))

(define (token-kind t) (vector-ref t 0))
(define (token-value t) (vector-ref t 1))
(define (token-line t) (vector-ref t 2))
(define (token-column t) (vector-ref t 3))
(define (make-token kind value line column) (vector kind value line column))

(define (token=? t kind value)
  (and (eq? (token-kind t) kind)
       (if (symbol? value)
           (eq? (token-value t) value)
           (equal? (token-value t) value))))

(define (token-is-keyword? t kw)
  (and (eq? (token-kind t) 'keyword) (eq? (token-value t) kw)))

(define (token-is-value? t v)
  (and (eq? (token-kind t) 'delim) (string=? (token-value t) v)))

(define (digit-char? c) (and (char>=? c #\0) (char<=? c #\9)))
(define (ident-start-char? c) (char-alphabetic? c))
(define (ident-char? c)
  (or (char-alphabetic? c) (digit-char? c) (char=? c #\_)))

(define (tokenize source)
  ;; TR7 strings are UTF-8 and string-ref scans from the start of the string,
  ;; making repeated string-ref at increasing positions quadratic. Convert to
  ;; a character vector once so indexing is O(1).
  (let ((chars (list->vector (string->list source)))
        (len (string-length source))
        (pos 0)
        (line 1)
        (column 1))

    (define (at-end?) (>= pos len))
    (define (current) (if (at-end?) #\nul (vector-ref chars pos)))
    (define (char-at n)
      (let ((i (+ pos n)))
        (if (>= i len) #\nul (vector-ref chars i))))
    (define (slice start end)
      (vector->string chars start end))
    (define (bump!)
      (let ((c (current)))
        (set! pos (+ pos 1))
        (if (char=? c #\newline)
            (begin (set! line (+ line 1)) (set! column 1))
            (set! column (+ column 1)))
        c))
    (define (bump-n! n) (let loop ((i 0)) (if (< i n) (begin (bump!) (loop (+ i 1))))))

    (define (skip-atmosphere)
      (let loop ()
        (cond
          ((at-end?) #f)
          ((char-whitespace? (current)) (bump!) (loop))
          ((and (char=? (current) #\-) (char=? (char-at 1) #\-))
           (let skip-line ()
             (if (or (at-end?) (char=? (current) #\newline))
                 (loop)
                 (begin (bump!) (skip-line)))))
          (else #f))))

    (define (read-identifier)
      (let ((start pos))
        (let loop ()
          (if (and (not (at-end?)) (ident-char? (current)))
              (begin (bump!) (loop))
              #f))
        (string->symbol
         (string-downcase (slice start pos)))))

    (define (read-digits)
      (let loop ()
        (if (and (not (at-end?))
                 (or (digit-char? (current)) (char=? (current) #\_)))
            (begin (bump!) (loop))
            #f)))

    (define (based-delimiter? c)
      ;; Ada 83 allows ':' as an alternative to '#' in based literals.
      (or (char=? c #\#)
          (and (char=? c #\:)
               (let ((n (char-at 1)))
                 (or (digit-char? n) (char-alphabetic? n) (char=? n #\_))))))

    (define (read-number)
      (let ((start pos))
        (read-digits)
        (let ((int-part (slice start pos)))
          (cond
            ;; Based literal: BASE#DIGITS[.DIGITS]#[Eexp], with ':' also
            ;; allowed as the delimiter in Ada 83.
            ((and (not (at-end?)) (based-delimiter? (current)))
             (let ((base (string->number (remove-underscores int-part)))
                   (delim (current)))
               (if (or (not base) (< base 2) (> base 16))
                   (ada-error "invalid base in based literal" line column))
               (bump!) ; delimiter
               (let ((dig-start pos))
                 (let loop ()
                   (if (and (not (at-end?))
                            (or (char-alphabetic? (current))
                                (digit-char? (current))
                                (char=? (current) #\_)))
                       (begin (bump!) (loop))
                       #f))
                 (when (= dig-start pos)
                   (ada-error "invalid digits in based literal" line column))
                 (let ((has-fraction #f))
                   (when (and (not (at-end?)) (char=? (current) #\.))
                     (set! has-fraction #t)
                     (bump!)
                     (let ((fs pos))
                       (let loop ()
                         (if (and (not (at-end?))
                                  (or (char-alphabetic? (current))
                                      (digit-char? (current))
                                      (char=? (current) #\_)))
                             (begin (bump!) (loop))
                             #f))
                       (when (= fs pos)
                         (ada-error "invalid fractional digits in based literal"
                                    line column))))
                   (unless (and (not (at-end?)) (char=? (current) delim))
                     (ada-error "missing based-literal delimiter" line column))
                   (bump!)
                   (let ((negative-exp? #f))
                     (when (and (not (at-end?))
                                (char=? (char-downcase (current)) #\e))
                       (bump!)
                       (when (and (not (at-end?))
                                  (memv (current) '(#\+ #\-)))
                         (when (char=? (current) #\-)
                           (set! negative-exp? #t))
                         (bump!))
                       (let ((es pos))
                         (read-digits)
                         (when (= es pos)
                           (ada-error "invalid exponent" line column))))
                     (when (and negative-exp? (not has-fraction))
                       (ada-error "negative exponent not allowed for integer literal"
                                  line column))
                     (let* ((raw (slice start pos))
                            (raw (if (char=? delim #\:)
                                     (list->string
                                      (map (lambda (c)
                                             (if (char=? c #\:) #\# c))
                                           (string->list raw)))
                                     raw))
                            (value
                             (guard (e (#t (ada-error "invalid based literal"
                                                      line column)))
                               (parse-exact-real raw))))
                       (if has-fraction
                           (make-token 'real value line column)
                           (let ((n (exact-rational->fixnum value)))
                             (if n
                                 (make-token 'int n line column)
                                 (ada-error "integer literal out of range"
                                            line column))))))))))
            ;; Ordinary decimal literal.
            (else
             (let ((is-real #f)
                   (negative-exponent #f))
               (when (and (not (at-end?)) (char=? (current) #\.)
                          (digit-char? (char-at 1)))
                 (set! is-real #t)
                 (bump!)
                 (read-digits))
               (when (and (not (at-end?))
                          (memv (char-downcase (current)) '(#\e)))
                 (bump!)
                 (when (and (not (at-end?)) (memv (current) '(#\+ #\-)))
                   (when (char=? (current) #\-)
                     (set! negative-exponent #t))
                   (bump!))
                 (when (and negative-exponent (not is-real))
                   (ada-error "negative exponent not allowed for integer literal"
                              line column))
                 (let ((es pos))
                   (read-digits)
                   (when (= es pos)
                     (ada-error "invalid exponent" line column))))
               (let* ((raw (slice start pos))
                      (value
                       (guard (e (#t (ada-error "invalid numeric literal"
                                                line column)))
                         (parse-exact-real raw))))
                 (if is-real
                     (make-token 'real value line column)
                     (let ((num (exact-rational->fixnum value)))
                       (if num
                           (make-token 'int num line column)
                           (ada-error "integer literal out of range"
                                      line column)))))))))))

    (define (read-string-literal)
      ;; Opening string bracket has not been consumed yet.  Ada 83 allows
      ;; either '"' or '%' as the bracket, with a doubled bracket escaping it.
      (let ((delim (current))
            (chars '()) (start-line line) (start-col column))
        (bump!)
        (let loop ()
          (if (at-end?)
              (ada-error "unterminated string literal" start-line start-col)
              (let ((c (current)))
                (cond
                  ((char=? c delim)
                   (bump!)
                   (if (and (not (at-end?)) (char=? (current) delim))
                       (begin (bump!) (set! chars (cons delim chars)) (loop))
                       (make-token 'string
                                   (list->string (reverse chars))
                                   start-line start-col)))
                  (else (bump!) (set! chars (cons c chars)) (loop))))))))

    (define (tick-context? previous)
      ;; After a name or closing parenthesis, an apostrophe introduces an
      ;; attribute or a qualified expression, not a character literal.
      (and previous
           (or (eq? (token-kind previous) 'ident)
               (token-is-value? previous ")")
               (token-is-value? previous "]"))))

    (define (read-apostrophe previous)
      (let ((start-line line) (start-col column))
        ;; Character literal: 'X' (including the apostrophe literal), unless
        ;; the apostrophe follows a name/parenthesis (attribute/qualification).
        (if (and (not (at-end?))
                 (not (char=? (char-at 1) #\nul))
                 (char=? (char-at 2) #\')
                 (not (tick-context? previous)))
            (let ((c (char-at 1)))
              (bump-n! 3)
              (make-token 'char c start-line start-col))
            (begin
              (bump!)
              (make-token 'tick "'" start-line start-col)))))

    (define (read-operator)
      (let ((start-line line) (start-col column))
        (define (two? a b)
          (and (not (at-end?))
               (char=? (current) a)
               (not (at-end?))
               (char=? (char-at 1) b)))
        (cond
          ((two? #\: #\=) (bump-n! 2)
           (make-token 'delim ":=" start-line start-col))
          ((two? #\= #\>) (bump-n! 2)
           (make-token 'delim "=>" start-line start-col))
          ((two? #\. #\.) (bump-n! 2)
           (make-token 'delim ".." start-line start-col))
          ((two? #\* #\*) (bump-n! 2)
           (make-token 'op "**" start-line start-col))
          ((two? #\/ #\=) (bump-n! 2)
           (make-token 'op "/=" start-line start-col))
          ((two? #\< #\=) (bump-n! 2)
           (make-token 'op "<=" start-line start-col))
          ((two? #\> #\=) (bump-n! 2)
           (make-token 'op ">=" start-line start-col))
          ((two? #\< #\<) (bump-n! 2)
           (make-token 'op "<<" start-line start-col))
          ((two? #\> #\>) (bump-n! 2)
           (make-token 'op ">>" start-line start-col))
          ((two? #\< #\>) (bump-n! 2)
           (make-token 'op "<>" start-line start-col))
          (else
           (let ((c (bump!)))
             (cond
               ((memv c '(#\( #\) #\, #\: #\; #\. #\[ #\] #\@))
                (make-token 'delim (string c) start-line start-col))
               ((memv c '(#\+ #\- #\* #\/ #\= #\< #\> #\& #\| #\!))
                (make-token 'op (string c) start-line start-col))
               (else
                (ada-error (string-append "unexpected character "
                                          (string c))
                           start-line start-col))))))))

    (define (next-token previous)
      (skip-atmosphere)
      (if (at-end?)
          (make-token 'eof "" line column)
          (let ((l line) (c column) (ch (current)))
            (cond
              ((ident-start-char? ch)
               (let ((id (read-identifier)))
                 (make-token (if (ada-keyword? id) 'keyword 'ident)
                             id l c)))
              ((digit-char? ch) (read-number))
              ((or (char=? ch #\") (char=? ch #\%)) (read-string-literal))
              ((char=? ch #\') (read-apostrophe previous))
              (else (read-operator))))))

    (let loop ((acc '()) (previous #f))
      (let ((tok (next-token previous)))
        (if (eq? (token-kind tok) 'eof)
            (reverse (cons tok acc))
            (loop (cons tok acc) tok)))))
)))
