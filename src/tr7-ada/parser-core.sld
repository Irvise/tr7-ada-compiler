; Parser cursor, token helpers and name parsing shared by parser modules.
(define-library (tr7-ada parser-core)
  (export peek-token peek-token-n advance-token!
        peek-kind? peek-keyword? peek-value? peek-op? peek-ident?
        parse-error
        expect-keyword! accept-keyword! expect-value! accept-value!
        expect-op! accept-op! expect-ident! accept-ident!
        expect-any-name! expect-selected-component-name!
        operator-name? expect-defining-name! accept-defining-name!
        peek-choice-separator? accept-choice-separator!
        parse-selected-name initialize-parser!
        parser-position set-parser-position!)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) ada-error string-join)
          (only (tr7-ada lexer) token-column token-is-keyword? token-is-value? token-kind token-line token-value)
          )
  (begin
;; ---------------------------------------------------------------------------
;;; Parser state
;; ---------------------------------------------------------------------------

(define *tokens* #f)
(define *tpos* 0)

(define (peek-token) (vector-ref *tokens* *tpos*))
(define (peek-token-n n)
  (let ((i (+ *tpos* n)))
    (if (< i (vector-length *tokens*))
        (vector-ref *tokens* i)
        (vector-ref *tokens* (- (vector-length *tokens*) 1)))))
(define (advance-token!)
  (let ((t (peek-token)))
    (set! *tpos* (+ *tpos* 1))
    t))
(define (peek-kind? k) (eq? (token-kind (peek-token)) k))
(define (peek-keyword? k) (token-is-keyword? (peek-token) k))
(define (peek-value? v) (token-is-value? (peek-token) v))
(define (peek-op? v)
  (and (eq? (token-kind (peek-token)) 'op)
       (string=? (token-value (peek-token)) v)))
(define (peek-ident?) (peek-kind? 'ident))

(define (parse-error message)
  (ada-error message (token-line (peek-token)) (token-column (peek-token))))

(define (expect-keyword! kw)
  (if (peek-keyword? kw)
      (advance-token!)
      (parse-error (string-append "expected keyword '"
                                  (symbol->string kw) "'"))))
(define (accept-keyword! kw)
  (if (peek-keyword? kw) (begin (advance-token!) #t) #f))
(define (expect-value! v)
  (if (peek-value? v)
      (advance-token!)
      (parse-error (string-append "expected '" v "'"))))
(define (accept-value! v)
  (if (peek-value? v) (begin (advance-token!) #t) #f))
(define (expect-op! v)
  (if (peek-op? v)
      (advance-token!)
      (parse-error (string-append "expected operator '" v "'"))))
(define (accept-op! v)
  (if (peek-op? v) (begin (advance-token!) #t) #f))
(define (expect-ident!)
  (if (peek-ident?)
      (token-value (advance-token!))
      (parse-error "expected an identifier")))
(define (accept-ident!)
  (if (peek-ident?) (token-value (advance-token!)) #f))
(define (expect-any-name!)
  (let ((k (token-kind (peek-token))))
    (if (or (eq? k 'ident) (eq? k 'keyword))
        (token-value (advance-token!))
        (parse-error "expected an identifier"))))

(define (expect-selected-component-name!)
  (let ((k (token-kind (peek-token))))
    (cond
      ((eq? k 'ident)
       (token-value (advance-token!)))
      ((eq? k 'keyword)
       (let ((value (token-value (peek-token))))
         (advance-token!)
         (if (operator-name? value)
             (string->symbol (string-downcase
                              (if (symbol? value)
                                  (symbol->string value)
                                  value)))
             value)))
      ((and (eq? k 'string)
            (operator-name? (token-value (peek-token))))
       (string->symbol (string-downcase (token-value (advance-token!)))))
      (else (parse-error "expected a component or operator name")))))

(define *operator-symbols*
  '("=" "/=" "<" "<=" ">" ">=" "+" "-" "*" "/" "**" "&"
    "abs" "not" "and" "or" "xor" "mod" "rem"))

(define (operator-name? value)
  (let ((text (if (symbol? value) (symbol->string value) value)))
    (and (string? text)
         (member (string-downcase text) *operator-symbols*) #t)))

(define (expect-defining-name!)
  (let ((tok (peek-token)))
    (cond
      ((eq? (token-kind tok) 'ident)
       (token-value (advance-token!)))
      ((and (member (token-kind tok) '(string keyword))
            (operator-name? (token-value tok)))
       (advance-token!)
       (string->symbol
        (string-downcase
         (if (symbol? (token-value tok))
             (symbol->string (token-value tok))
             (token-value tok)))))
      (else (parse-error "expected an identifier or operator symbol")))))

(define (accept-defining-name!)
  (let ((tok (peek-token)))
    (if (or (and (eq? (token-kind tok) 'ident))
            (and (member (token-kind tok) '(string keyword))
                 (operator-name? (token-value tok))))
        (expect-defining-name!)
        #f)))

(define (peek-choice-separator?)
  (let ((tok (peek-token)))
    (and (eq? (token-kind tok) 'op)
         (member (token-value tok) '("|" "!")))))

(define (accept-choice-separator!)
  (if (peek-choice-separator?)
      (begin (advance-token!) #t)
      #f))

(define (parse-selected-name)
  (let ((name (expect-ident!)))
    (let loop ((parts (list (symbol->string name))))
      (if (peek-value? ".")
          (begin
            (advance-token!)
            (loop (cons (symbol->string
                         (expect-selected-component-name!))
                        parts)))
          (string->symbol (string-join (reverse parts) "."))))))

(define (initialize-parser! tokens)
  (set! *tokens* tokens)
  (set! *tpos* 0))
(define (parser-position) *tpos*)
(define (set-parser-position! position) (set! *tpos* position))

))
