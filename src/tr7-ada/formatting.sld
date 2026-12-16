;;; Bounded string and decimal output formatting packages/helpers.
(define-library (tr7-ada formatting)
  (export
    decimal-valid-picture-value?
    decimal-round-split
    decimal-image-render
    decimal-image-string
    bounded-truncate
    bounded-replicate-text
    bounded-trim-sets
    install-bounded-package!
    install-unbounded-io-package!
    install-bounded-io-package!
    install-decimal-output-instance!)
  (import (scheme base)
          (scheme char)
          (scheme write)
          (tr7-ada util)
          (tr7-ada state)
          (tr7-ada exact-numbers)
          (tr7-ada values)
          (tr7-ada types)
          (tr7-ada env)
          (tr7-ada text-io)
          (tr7-ada strings))
  (begin
(define (decimal-number value)
  (if (exact-rational? value)
      (exact-rational->flonum value)
      value))

(define (decimal-valid-picture-value? item0 picture currency)
  (let ((item (decimal-number item0)))
  (if (not (picture-value? picture))
      #f
      (let* ((text (editing-uppercase-string (picture-value-string picture)))
             (radix (let loop ((i 0))
                      (cond ((>= i (string-length text)) #f)
                            ((or (char=? (string-ref text i) #\.)
                                 (char=? (string-ref text i) #\V)) i)
                            (else (loop (+ i 1))))))
             (prefix (if radix (substring text 0 radix) text))
             (sign-run
              (let loop ((i 0) (acc '()))
                (if (and (< i (string-length prefix))
                         (memv (string-ref prefix i)
                               '(#\+ #\- #\_ #\B #\0 #\/)))
                    (loop (+ i 1)
                          (if (memv (string-ref prefix i) '(#\+ #\-))
                              (cons i acc) acc))
                    (reverse acc))))
             (digit-capacity
              (let loop ((i 0) (n 0))
                (if (>= i (string-length prefix))
                    n
                    (loop (+ i 1)
                          (if (memv (string-ref prefix i)
                                    '(#\9 #\Z #\* #\# #\$))
                              (+ n 1) n)))))
             (capacity
              (+ digit-capacity
                 (if (> (length sign-run) 1)
                     (length sign-run) 0)))
             (capacity (if (string-index-char prefix #\$ 0 0)
                           (max 0 (- capacity 1))
                           capacity))
             (negative (and (number? item) (< item 0)))
             (sign? (or (string-index-char text #\+ 0 0)
                        (string-index-char text #\- 0 0)
                        (string-index-char text #\< 0 0)))
             (digits (let loop ((v (if (number? item)
                                       (exact (truncate (abs item)))
                                       0))
                                (n 1))
                       (if (< v 10) n (loop (quotient v 10) (+ n 1))))))
        (and (or (not negative) sign?)
             (or (= capacity 0)
                 (<= digits capacity)))))))


(define (decimal-round-split value0 fraction-digits)
  (let* ((value (decimal-number value0))
         (factor (expt 10 fraction-digits))
         (scaled (exact (floor (+ (* (abs value) factor) 0.5))))
         (integer-part (quotient scaled factor))
         (fraction-part (remainder scaled factor))
         (integer-text (number->string integer-part))
         (fraction-text (number->string fraction-part))
         (fraction-text
          (if (< (string-length fraction-text) fraction-digits)
              (string-append
               (make-string (- fraction-digits
                               (string-length fraction-text))
                            #\0)
               fraction-text)
              fraction-text)))
    (list integer-text fraction-text)))


(define (decimal-image-render item picture currency fill separator radix-mark)
  (let ((picture-text (editing-uppercase-string
                       (picture-value-string picture))))
    (if (and (string-index-char picture-text #\$ 0 0)
             (> (string-length currency) 1))
        (let* ((fixed (decimal-image-string item picture "$"
                                            fill separator radix-mark))
               (position (string-char-position fixed #\$)))
          (if position
              (string-append
               (substring fixed 0 position)
               currency
               (substring fixed (+ position 1) (string-length fixed)))
              fixed))
        (decimal-image-string item picture currency fill separator
                              radix-mark))))


(define (decimal-image-string item0 picture currency fill separator radix-mark)
  (let* ((item (decimal-number item0))
         (chars (list->vector
                 (string->list
                  (editing-uppercase-string (picture-value-string picture)))))
         (original (list->vector (vector->list chars)))
         (n (vector-length chars))
         (bracket (and (>= n 2)
                       (char=? (vector-ref chars 0) #\<)
                       (char=? (vector-ref chars (- n 1)) #\>)))
         (bracket-count
          (let loop ((i 0) (count 0))
            (if (>= i n) count
                (loop (+ i 1)
                      (if (char=? (vector-ref chars i) #\<)
                          (+ count 1) count)))))
         (floating-bracket (and bracket (> bracket-count 1)))
         (negative (< item 0))
         (radix-position
          (let loop ((i 0))
            (cond ((>= i n) n)
                  ((or (char=? (vector-ref chars i) #\.)
                       (char=? (vector-ref chars i) #\V)) i)
                  (else (loop (+ i 1))))))
         (fraction-positions
          (let loop ((i (+ radix-position 1)) (acc '()))
            (if (>= i n) (reverse acc)
                (loop (+ i 1)
                      (if (if floating-bracket
                              (memv (vector-ref chars i)
                                    '(#\9 #\Z #\* #\<))
                              (memv (vector-ref chars i)
                                    '(#\9 #\Z #\* #\# #\$)))
                          (cons i acc) acc)))))
         (fraction-digits (length fraction-positions))
         (parts (decimal-round-split item fraction-digits))
         (integer-digits (car parts))
         (fraction-digits-text (cadr parts))
         (start (if bracket 1 0))
         (sign-positions
          (let loop ((i start) (acc '()))
            (if (and (< i n)
                     (memv (vector-ref chars i)
                           '(#\+ #\- #\_ #\B #\0 #\/)))
                (loop (+ i 1)
                      (if (memv (vector-ref chars i) '(#\+ #\-))
                          (cons i acc) acc))
                (reverse acc))))
         (floating-sign (> (length sign-positions) 1))
         ;; fixed leading sign
         (fixed-sign
          (and (not floating-sign) (pair? sign-positions)
               (car sign-positions))))
    (when fixed-sign
      (let ((c (vector-ref chars fixed-sign)))
        (vector-set! chars fixed-sign
                     (if negative
                         (if (char=? c #\+) #\+ #\-)
                         (if (char=? c #\+) #\+ #\space)))))
    ;; trailing sign
    (let ((trailing
           (and (not bracket)
                (> n 0)
                (memv (vector-ref chars (- n 1)) '(#\+ #\-))
                (or (not fixed-sign)
                    (< fixed-sign (- n 1))))))
      (when trailing
        (vector-set! chars (- n 1)
                     (if negative
                         (if (char=? (vector-ref chars (- n 1)) #\+)
                             #\- #\-)
                         (if (char=? (vector-ref chars (- n 1)) #\+)
                             #\+ #\space)))))
    (let* ((sign-group-end
            (let loop ((i start))
              (if (and (< i n)
                       (memv (vector-ref chars i)
                             '(#\+ #\- #\_ #\B #\0 #\/)))
                  (loop (+ i 1)) i)))
           (integer-positions
            (append
             (if floating-sign
                 (let loop ((i start) (acc '()))
                   (if (>= i sign-group-end)
                       (reverse acc)
                       (loop (+ i 1)
                             (if (memv (vector-ref chars i)
                                       '(#\_ #\B #\0 #\/))
                                 acc (cons i acc)))))
                 '())
             (let loop ((i (if floating-sign start sign-group-end))
                        (acc '()))
               (if (>= i radix-position)
                   (reverse acc)
                   (loop (+ i 1)
                         (if (or (memv (vector-ref chars i)
                                       '(#\9 #\Z #\* #\# #\$))
                                 (and floating-bracket
                                      (char=? (vector-ref chars i) #\<)))
                             (cons i acc) acc))))))
           (has-nine
            (let loop ((i 0))
              (and (< i radix-position)
                   (or (char=? (vector-ref chars i) #\9)
                       (loop (+ i 1))))))
           (suppress-integer-zero
            (and (not has-nine) (string=? integer-digits "0")))
           (integer-text (if suppress-integer-zero "" integer-digits))
           (filled (make-vector n #f))
           (integer-index (- (length integer-positions) 1))
           (digit-index (- (string-length integer-text) 1)))
      ;; fill integer digits from right to left
      (let loop ()
        (when (and (>= digit-index 0) (>= integer-index 0))
          (vector-set! filled (list-ref integer-positions integer-index) #t)
          (vector-set! chars (list-ref integer-positions integer-index)
                       (string-ref integer-text digit-index))
          (set! digit-index (- digit-index 1))
          (set! integer-index (- integer-index 1))
          (loop)))
      ;; fill fraction digits left to right
      (let loop ((positions fraction-positions) (i 0))
        (when (and (pair? positions)
                   (< i (string-length fraction-digits-text)))
          (vector-set! filled (car positions) #t)
          (vector-set! chars (car positions)
                       (string-ref fraction-digits-text i))
          (loop (cdr positions) (+ i 1))))
      (let* ((first-digit
              (let loop ((i start))
                (cond ((>= i n) #f)
                      ((vector-ref filled i) i)
                      (else (loop (+ i 1))))))
             (currency-positions
              (let loop ((i start) (acc '()))
                (if (>= i (if floating-bracket n radix-position))
                    (reverse acc)
                    (loop (+ i 1)
                          (if (memv (vector-ref original i) '(#\# #\$))
                              (cons i acc) acc)))))
             (currency-start (and (pair? currency-positions)
                                  (apply min currency-positions)))
             (currency-end (and (pair? currency-positions)
                                (apply max currency-positions)))
             (currency-field
              (and currency-start
                   (let loop ((i currency-start) (acc '()))
                     (if (> i currency-end) (reverse acc)
                         (loop (+ i 1)
                               (if (memv (vector-ref original i)
                                         '(#\9 #\Z #\*))
                                   acc (cons i acc)))))))
             (blank-zero
              (and (= (abs item) 0) (not has-nine))))
        (if blank-zero
            (make-string n #\space)
            (let ((out (make-vector n #\space)))
              ;; initial rendering
              (let loop ((i 0))
                (when (< i n)
                  (let ((c (vector-ref chars i)))
                    (cond
                      ((and bracket (not floating-bracket)
                            (or (= i 0) (= i (- n 1))))
                       (vector-set! out i
                                    (cond ((= i 0)
                                           (if negative #\( #\space))
                                          (else
                                           (if negative #\) #\space)))))
                      ((vector-ref filled i)
                       (vector-set! out i c))
                      ((and floating-bracket (= i (- n 1)))
                       (vector-set! out i (if negative #\) #\space)))
                      ((and floating-bracket
                            (char=? (vector-ref original i) #\<))
                       (vector-set! out i #\space))
                      ((char=? c #\9) (vector-set! out i #\0))
                      ((char=? c #\Z) (vector-set! out i #\space))
                      ((char=? c #\*) (vector-set! out i fill))
                      ((char=? c #\B) (vector-set! out i #\space))
                      ((memv c '(#\_ #\/))
                       (let ((left (let loop ((j start))
                                     (and (< j i)
                                          (or (vector-ref filled j)
                                              (loop (+ j 1))))))
                             (right (let loop ((j (+ i 1)))
                                      (and (< j radix-position)
                                           (or (vector-ref filled j)
                                               (loop (+ j 1)))))))
                         (vector-set! out i
                                      (cond ((and left right) separator)
                                            ((and first-digit
                                                  (< i first-digit)
                                                  (let loop ((j start))
                                                    (and (< j i)
                                                         (or (char=?
                                                              (vector-ref chars j)
                                                              #\*)
                                                             (loop (+ j 1))))))
                                             fill)
                                            (else #\space)))))
                      ((memv c '(#\# #\$))
                       (vector-set! out i #\space))
                      ((or (char=? c #\.) (char=? c #\V))
                       (vector-set! out i radix-mark))
                      (else (vector-set! out i c))))
                  (loop (+ i 1))))
              ;; floating sign
              (when floating-sign
                (for-each (lambda (i)
                            (unless (vector-ref filled i)
                              (vector-set! out i #\space)))
                          sign-positions)
                (when (and negative first-digit)
                  (vector-set! out (- first-digit 1) #\-)))
              (when (and floating-bracket first-digit)
                (vector-set! out (- first-digit 1)
                             (if negative #\( #\space)))
              ;; currency insertion
              (when (and currency-field first-digit
                         (> currency-start radix-position))
                (let ((st currency-start))
                  (for-each
                   (lambda (i)
                     (unless (vector-ref filled i)
                       (vector-set! out i #\space)))
                   currency-field)
                  (let loop ((k 0))
                    (when (< k (string-length currency))
                      (vector-set! out (+ st k) (string-ref currency k))
                      (loop (+ k 1))))))
              (when (and currency-field first-digit
                         (<= currency-start radix-position))
                (let ((candidates
                       (let loop ((cs currency-field) (acc '()))
                         (cond ((null? cs) (reverse acc))
                               ((and (< (car cs) first-digit)
                                     (not (vector-ref filled (car cs))))
                                (loop (cdr cs) (cons (car cs) acc)))
                               (else (loop (cdr cs) acc))))))
                  (when (pair? candidates)
                    (let* ((end (apply max candidates))
                           (st (- end (- (string-length currency) 1))))
                      (for-each
                       (lambda (i)
                         (unless (vector-ref filled i)
                           (let ((left (let loop ((j start))
                                         (and (< j i)
                                              (or (vector-ref filled j)
                                                  (loop (+ j 1))))))
                                 (right (let loop ((j (+ i 1)))
                                          (and (< j radix-position)
                                               (or (vector-ref filled j)
                                                   (loop (+ j 1)))))))
                             (unless (and (memv (vector-ref original i)
                                                '(#\_ #\/))
                                          left right)
                               (vector-set! out i #\space)))))
                       currency-field)
                      (let loop ((k 0))
                        (when (< k (string-length currency))
                          (let ((pos (+ st k)))
                            (when (and (>= pos start)
                                       (not (vector-ref filled pos)))
                              (vector-set! out pos (string-ref currency k))))
                          (loop (+ k 1))))))))
              ;; all digits suppressed but currency field exists
              (when (and currency-field (not first-digit))
                (let* ((end (apply max currency-field))
                       (st (- end (- (string-length currency) 1))))
                  (for-each
                   (lambda (i)
                     (unless (vector-ref filled i)
                       (vector-set! out i #\space)))
                   currency-field)
                  (let loop ((k 0))
                    (when (< k (string-length currency))
                      (let ((pos (+ st k)))
                        (when (and (>= pos start)
                                   (not (vector-ref filled pos)))
                          (vector-set! out pos (string-ref currency k))))
                      (loop (+ k 1))))))
              (list->string
               (let loop ((i 0) (acc '()))
                 (if (>= i n)
                     (reverse acc)
                     (let ((c (vector-ref out i)))
                       (loop (+ i 1)
                             (if (char=? c #\V) acc (cons c acc)))))))))))))


(define (bounded-truncate max text drop env)
  (if (<= (string-length text) max)
      text
      (let ((kind (if (and (enum-value? drop) (= (enum-value-index drop) 0))
                      'left
                      (if (and (enum-value? drop) (= (enum-value-index drop) 1))
                          'right 'error))))
        (cond ((eq? kind 'left)
               (substring text (- (string-length text) max)
                          (string-length text)))
              ((eq? kind 'right) (substring text 0 max))
              (else
               (raise (list 'ada-exception
                            *strings-length-error*
                            "bounded string too long")))))))

(define (bounded-replicate-text count text)
  (let loop ((i 0) (result ""))
    (if (>= i count) result
        (loop (+ i 1) (string-append result text)))))


(define (bounded-trim-sets text left-set right-set)
  (let ((n (string-length text)))
    (let loop-left ((left 0))
      (if (and (< left n)
               (vector-ref (array-value-elems left-set)
                           (char->integer (string-ref text left))))
          (loop-left (+ left 1))
          (let loop-right ((right n))
            (if (and (> right left)
                     (vector-ref (array-value-elems right-set)
                                 (char->integer (string-ref text (- right 1)))))
                (loop-right (- right 1))
                (substring text left right)))))))


(define (install-bounded-package! name max frame env . wide-arg)
  (let* ((wide-kind (and (pair? wide-arg) (car wide-arg)))
         (wide-wide (eq? wide-kind 'wide-wide))
         (wide (and wide-kind #t))
         (type (list 'bounded-string 'bounded_string max))
         (integer-type (lookup-type 'integer env)))
    (define-type! 'bounded_string type (list frame))
    (define-object! 'max_length (make-cell integer-type #f max) (list frame))
    (define-object! 'null_bounded_string
                    (make-cell type #f (make-bounded-value max ""))
                    (list frame))
    (define-proc!
     'to_bounded_string
     (builtin "bounded.to_bounded_string"
              (lambda (args)
                (let ((drop (if (>= (length args) 2) (cadr args) #f)))
                  (make-bounded-value
                   max
                   (bounded-truncate max (bounded-as-text (car args)) drop env)))))
     (list frame))
    (define-proc!
     'to_string
     (builtin "bounded.to_string"
              (lambda (args) (bounded-text (car args))))
     (list frame))
    (define-proc!
     'length
     (builtin "bounded.length"
              (lambda (args) (string-length (bounded-text (car args)))))
     (list frame))
    (define-proc!
     'slice
     (builtin "bounded.slice"
              (lambda (args)
                (let* ((text (bounded-text (car args)))
                       (n (string-length text))
                       (low (cadr args))
                       (high (caddr args)))
                  (if (or (< low 1) (> low (+ n 1))
                          (< high 0) (> high n))
                      (raise (list 'ada-exception *strings-index-error*
                                   "Slice index out of range")))
                  (let* ((start (min (- low 1) n))
                         (limit (min high n))
                         (end (if (< limit start) start limit))
                         (result (substring text start end)))
                    (register-string-lower-bound! result low)
                    (when (not (= high (+ low (string-length result) -1)))
                      (register-string-upper-bound! result high))
                    result))))
     (list frame))
    (define-proc!
     'element
     (builtin "bounded.element"
              (lambda (args)
                (string-ref (bounded-text (car args)) (- (cadr args) 1))))
     (list frame))
    (define-proc!
     'replace_element
     (builtin "bounded.replace_element"
              (lambda (args)
                (let* ((source (car args)) (index (cadr args))
                       (char (caddr args))
                       (text (string-copy (bounded-text source))))
                  (string-set! text (- index 1) char)
                  (bounded-set-text! source text)
                  source)))
     (list frame))
    (define-proc!
     'head
     (builtin "bounded.head"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (count (cadr args))
                       (pad (if (>= (length args) 3) (caddr args) #\space))
                       (drop (if (>= (length args) 4) (cadddr args) #f))
                       (raw (string-head text count pad)))
                  (let ((result (bounded-truncate max raw drop env)))
                    (if *statement-call*
                        (begin (bounded-set-text! source result) source)
                        (make-bounded-value max result))))))
     (list frame))
    (define-proc!
     'tail
     (builtin "bounded.tail"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (count (cadr args))
                       (pad (if (>= (length args) 3) (caddr args) #\space))
                       (drop (if (>= (length args) 4) (cadddr args) #f))
                       (raw (string-tail text count pad)))
                  (let ((result (bounded-truncate max raw drop env)))
                    (if *statement-call*
                        (begin (bounded-set-text! source result) source)
                        (make-bounded-value max result))))))
     (list frame))
    (define-proc!
     'append
     (builtin "bounded.append"
              (lambda (args)
                (let* ((source (car args))
                       (left (bounded-as-text source))
                       (right (bounded-as-text (cadr args)))
                       (drop (if (>= (length args) 3) (caddr args) #f))
                       (combined (string-append left right)))
                  (let ((text (bounded-truncate max combined drop env)))
                    (if *statement-call*
                        (begin (bounded-set-text! source text) source)
                        (make-bounded-value max text))))))
     (list frame))
    (define-proc!
     '*
     (builtin "bounded.*"
              (lambda (args)
                (let* ((count (car args))
                       (item (cadr args))
                       (text (cond ((bounded-value? item)
                                    (bounded-text item))
                                   ((char? item) (string item))
                                   (else item))))
                  (make-bounded-value
                   max
                   (bounded-truncate max
                                     (bounded-replicate-text count text)
                                     #f env)))))
     (list frame))
    (define-proc!
     'replicate
     (builtin "bounded.replicate"
              (lambda (args)
                (let* ((count (car args))
                       (text (bounded-as-text (cadr args)))
                       (drop (if (>= (length args) 3) (caddr args) #f)))
                  (make-bounded-value
                   max
                   (bounded-truncate
                    max (bounded-replicate-text count text) drop env)))))
     (list frame))
    (define-proc!
     'index_non_blank
     (builtin "bounded.index_non_blank"
              (lambda (args)
                (let* ((text (bounded-text (car args)))
                       (direction (if (>= (length args) 2)
                                      (strings-direction-index (cadr args))
                                      0)))
                  (if (= direction 0)
                      (string-index-non-blank text)
                      (let loop ((i (- (string-length text) 1)))
                        (cond ((< i 0) 0)
                              ((char=? (string-ref text i) #\space)
                               (loop (- i 1)))
                              (else (+ i 1))))))))
     (list frame))
    (define-proc!
     'count
     (builtin "bounded.count"
              (lambda (args)
                (let* ((text (bounded-text (car args)))
                       (pattern (cadr args))
                       (mapping (let loop ((as (cddr args)))
                                  (cond ((null? as) #f)
                                        ((or (character-mapping-value? (car as))
                                             (and (array-value? (car as))
                                                  (>= (vector-length
                                                       (array-value-elems
                                                        (car as)))
                                                      256))
                                             (access-value? (car as)))
                                         (car as))
                                        (else (loop (cdr as))))))
                       (text (if mapping
                                 (string-translate-by text mapping)
                                 text)))
                  (if (and (string? pattern) (= (string-length pattern) 0))
                      (raise (list 'ada-exception *strings-pattern-error*
                                   "null pattern")))
                  (if (character-set-value? pattern)
                      (let loop ((i 0) (n 0))
                        (if (>= i (string-length text)) n
                            (loop (+ i 1)
                                  (if (vector-ref
                                       (array-value-elems pattern)
                                       (char->integer (string-ref text i)))
                                      (+ n 1) n))))
                      (let ((pattern (bounded-as-text pattern)))
                        (let loop ((pos 0) (n 0))
                          (let ((found (string-find text pattern pos)))
                            (if (or (not found)
                                    (= (string-length pattern) 0))
                                n
                                (loop (+ found (string-length pattern))
                                      (+ n 1))))))))))
     (list frame))
    (define-proc!
     'index
     (builtin "bounded.index"
              (lambda (args)
                (let* ((text (bounded-text (car args)))
                       (pattern (cadr args))
                       (mapping (let loop ((as (cddr args)))
                                  (cond ((null? as) #f)
                                        ((or (character-mapping-value? (car as))
                                             (and (array-value? (car as))
                                                  (>= (vector-length
                                                       (array-value-elems
                                                        (car as)))
                                                      256))
                                             (access-value? (car as)))
                                         (car as))
                                        (else (loop (cdr as))))))
                       (text (if mapping
                                 (string-translate-by text mapping)
                                 text)))
                  (if (and (string? pattern) (= (string-length pattern) 0))
                      (raise (list 'ada-exception *strings-pattern-error*
                                   "null pattern")))
                  (if (character-set-value? pattern)
                      (let* ((membership
                              (if (and (>= (length args) 3)
                                       (enum-value? (caddr args))
                                       (= (enum-value-index (caddr args)) 1))
                                  'outside 'inside))
                             (direction
                              (if (>= (length args) 4)
                                  (strings-direction-index (cadddr args))
                                  0)))
                        (string-index-set text pattern membership
                                          (= direction 1)))
                      (let* ((pattern (bounded-as-text pattern))
                             (direction (if (and (>= (length args) 3)
                                                 (enum-value? (caddr args)))
                                            (strings-direction-index (caddr args))
                                            0))
                             (found
                              (if (= direction 0)
                                  (string-find text pattern 0)
                                  (let loop ((i (- (string-length text)
                                                   (string-length pattern))))
                                    (cond ((< i 0) #f)
                                          ((string=? (substring text i
                                                                (+ i (string-length pattern)))
                                                     pattern) i)
                                          (else (loop (- i 1))))))))
                        (if found (+ found 1) 0))))))
     (list frame))
    (define-proc!
     'bounded_slice
     (builtin "bounded.bounded_slice"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (n (string-length text))
                       (procedure? (and (>= (length args) 4)
                                        (bounded-value? (cadr args))))
                       (target (and procedure? (cadr args)))
                       (low (if procedure? (caddr args) (cadr args)))
                       (high (if procedure? (cadddr args) (caddr args))))
                  (if (or (< low 1) (> low (+ n 1))
                          (< high 0) (> high n))
                      (raise (list 'ada-exception *strings-index-error*
                                   "Bounded_Slice index out of range")))
                  (let* ((start (min (- low 1) n))
                         (limit (min high n))
                         (end (if (< limit start) start limit))
                         (result (bounded-truncate
                                  max (substring text start end) #f env)))
                    (if procedure?
                        (begin (bounded-set-text! target result) #f)
                        (make-bounded-value max result))))))
     (list frame))
    (define-proc!
     'find_token
     (builtin "bounded.find_token" (lambda (args) #f))
     (list frame))
    (define-proc!
     'insert
     (builtin "bounded.insert"
              (lambda (args)
                (let* ((text (bounded-text (car args)))
                       (before (cadr args))
                       (item (bounded-as-text (caddr args)))
                       (drop (if (>= (length args) 4) (cadddr args) #f))
                       (combined (string-append
                                  (substring text 0 (- before 1))
                                  item
                                  (substring text (- before 1)
                                             (string-length text))))
                       (result (make-bounded-value
                                max (bounded-truncate max combined drop env))))
                  (if *statement-call*
                      (begin
                        (bounded-set-text! (car args) (bounded-text result))
                        (car args))
                      result))))
     (list frame))
    (define-proc!
     'overwrite
     (builtin "bounded.overwrite"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (position (cadr args))
                       (item (bounded-as-text (caddr args)))
                       (drop (if (>= (length args) 4) (cadddr args) #f))
                       (start (- position 1))
                       (end (min (+ start (string-length item))
                                 (string-length text)))
                       (combined (string-append
                                  (substring text 0 (min start
                                                         (string-length text)))
                                  item
                                  (substring text end (string-length text)))))
                  (let ((result (bounded-truncate max combined drop env)))
                    (if *statement-call*
                        (begin (bounded-set-text! source result) source)
                        (make-bounded-value max result))))))
     (list frame))
    (define-proc!
     'replace_slice
     (builtin "bounded.replace_slice"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (low (cadr args))
                       (high (caddr args))
                       (by (bounded-as-text (cadddr args)))
                       (drop (if (>= (length args) 5)
                                 (car (cddddr args)) #f))
                       (text-length (string-length text)))
                  (if (or (< low 1) (> low (+ text-length 1))
                          (< high 0))
                      (raise (list 'ada-exception *strings-index-error*
                                   "Replace_Slice index out of range")))
                  (let* ((suffix-start (if (> low high)
                                           (- low 1)
                                           (min high text-length)))
                         (combined (string-append
                                    (substring text 0 (- low 1))
                                    by
                                    (substring text suffix-start
                                               text-length))))
                    (let ((result (bounded-truncate max combined drop env)))
                      (if *statement-call*
                          (begin (bounded-set-text! source result) source)
                          (make-bounded-value max result)))))))
     (list frame))
    (define-proc!
     'delete
     (builtin "bounded.delete"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (from (cadr args))
                       (through (caddr args))
                       (combined
                        (if (> from through)
                            text
                            (string-append
                             (substring text 0 (- from 1))
                             (substring text (min through
                                                  (string-length text))
                                        (string-length text))))))
                  (if *statement-call*
                      (begin (bounded-set-text! source combined) source)
                      (make-bounded-value max combined)))))
     (list frame))
    (define-proc!
     'trim
     (builtin "bounded.trim"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source)))
                  (if (and (>= (length args) 2)
                           (character-set-value? (cadr args)))
                      (let* ((left-set (cadr args))
                             (right-set (if (>= (length args) 3)
                                            (caddr args)
                                            left-set))
                             (result (bounded-trim-sets text left-set right-set))
                             (value (make-bounded-value max result)))
                        (if *statement-call*
                            (begin (bounded-set-text! source result) source)
                            value))
                      (let* ((side (if (>= (length args) 2)
                                       (strings-trim-side (cadr args)) 2))
                             (drop (if (>= (length args) 3)
                                       (caddr args) #f))
                             (result (bounded-truncate
                                      max (strings-trim text side) drop env))
                             (value (make-bounded-value max result)))
                        (if *statement-call*
                            (begin (bounded-set-text! source result) source)
                            value))))))
     (list frame))
    (define-proc!
     'translate
     (builtin "bounded.translate"
              (lambda (args)
                (let* ((source (car args))
                       (text (string-translate-by (bounded-text source)
                                                  (cadr args))))
                  (if *statement-call*
                      (begin (bounded-set-text! source text) source)
                      (make-bounded-value max text)))))
     (list frame))
    (when wide
      (let* ((bounded-type (lookup-type 'bounded_string (list frame)))
             (null-location (lookup-object 'null_bounded_string
                                           (list frame)))
             (to-bounded (lookup-proc 'to_bounded_string (list frame)))
             (to-string (lookup-proc 'to_string (list frame))))
        (define-type! 'bounded_wide_string bounded-type (list frame))
        (define-object!
         'null_bounded_wide_string
         (make-cell bounded-type #f (location-get null-location))
         (list frame))
        (define-proc! 'to_bounded_wide_string to-bounded (list frame))
        (define-proc! 'to_wide_string to-string (list frame))
        (when wide-wide
          (define-type! 'bounded_wide_wide_string bounded-type (list frame))
          (define-object!
           'null_bounded_wide_wide_string
           (make-cell bounded-type #f (location-get null-location))
           (list frame))
          (define-proc! 'to_bounded_wide_wide_string to-bounded (list frame))
          (define-proc! 'to_wide_wide_string to-string (list frame)))))
    (for-each
     (lambda (entry)
       (when (builtin? (cdr entry))
         (register-builtin-bounded-max! (cdr entry) max)))
     (frame-slot frame 2))
    (register-package-frame! name frame)
    (mirror-package! name frame env)))


(define (text-io-put-argument entries text-of line?)
  (let* ((file-entry (or (assq 'file entries) (assq 0 entries)))
         (item-entry (or (assq 'item entries) (assq 1 entries)))
         (file (and file-entry (cdr file-entry)))
         (item (and item-entry (cdr item-entry)))
         (file (if (text-file? file) file #f))
         (text (text-of item)))
    (text-io-output-text! file text)
    (when line? (text-io-output-newline! file))
    #f))

(define (install-unbounded-io-package! env)
  (let ((frame (make-frame)))
    (define-proc!
     'put
     (builtin "ada.text_io.unbounded_io.put"
              (lambda (entries types env expected)
                (text-io-put-argument entries unbounded-text #f))
              '(named))
     (list frame))
    (define-proc!
     'put_line
     (builtin "ada.text_io.unbounded_io.put_line"
              (lambda (entries types env expected)
                (text-io-put-argument entries unbounded-text #t))
              '(named))
     (list frame))
    (define-proc!
     'get_line
     (builtin "ada.text_io.unbounded_io.get_line"
              (lambda args #f)
              '(text-io-get-line unbounded))
     (list frame))
    (register-package-frame! 'ada.text_io.unbounded_io frame)
    (mirror-package! 'ada.text_io.unbounded_io frame env)))

(define (install-bounded-io-package! name frame env package-name)
  (let* ((resolved (or (expand-package-alias package-name) package-name))
         (source-frame (find-package-frame resolved))
         (bounded-entry
          (and source-frame (assq 'bounded_string (frame-slot source-frame 1))))
         (bounded-type (and bounded-entry (cdr bounded-entry)))
         (max (and bounded-type (caddr bounded-type))))
    (unless max
      (ada-internal-error "Text_IO.Bounded_IO needs a bounded string package"))
    (define-proc!
     'put
     (builtin "ada.text_io.bounded_io.put"
              (lambda (entries types env expected)
                (text-io-put-argument entries bounded-text #f))
              '(named))
     (list frame))
    (define-proc!
     'put_line
     (builtin "ada.text_io.bounded_io.put_line"
              (lambda (entries types env expected)
                (text-io-put-argument entries bounded-text #t))
              '(named))
     (list frame))
    (define-proc!
     'get_line
     (builtin "ada.text_io.bounded_io.get_line"
              (lambda args #f)
              (list 'text-io-get-line 'bounded max bounded-type))
     (list frame))
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (install-decimal-output-instance! name num-type frame default-currency default-fill default-separator default-radix)
  (define-proc!
   'length
   (builtin "decimal_output.length"
            (lambda (args)
              (let* ((pic (car args))
                     (currency (if (>= (length args) 2)
                                   (cadr args) default-currency))
                     (text (picture-value-string pic))
                     (currency-adjust
                      (if (string-index-char text #\$ 0 0)
                          (- (string-length currency) 1)
                          0))
                     (v-adjust (if (string-index-char
                                    (editing-uppercase-string text)
                                    #\V 0 0)
                                   -1 0)))
                (+ (string-length text) currency-adjust v-adjust))))
   (list frame))
  (define-proc!
   'valid
   (builtin "decimal_output.valid"
            (lambda (args)
              (let ((item (car args))
                    (pic (cadr args))
                    (currency (if (>= (length args) 3)
                                   (caddr args) default-currency)))
                (decimal-valid-picture-value? item pic currency))))
   (list frame))
  (define-proc!
   'image
   (builtin "decimal_output.image"
            (lambda (args)
              (let ((item (car args))
                    (pic (cadr args))
                    (currency (if (>= (length args) 3)
                                   (caddr args) default-currency))
                    (fill (if (>= (length args) 4)
                              (cadddr args) default-fill))
                    (separator (if (>= (length args) 5)
                                   (car (cddddr args)) default-separator))
                    (radix-mark (if (>= (length args) 6)
                                    (cadr (cddddr args)) default-radix)))
                (if (not (decimal-valid-picture-value?
                          item pic currency))
                    (raise (list 'ada-exception *layout-error*
                                 "edited output does not fit")))
                (decimal-image-render item pic currency fill separator
                                     radix-mark))))
   (list frame))
  (define-proc!
   'put
   (builtin "decimal_output.put"
            (lambda (args)
              (let* ((file (and (pair? args) (text-file? (car args))
                                (car args)))
                     (target (and (pair? args) (string? (car args))
                                  (car args)))
                     (rest (cond (file (cdr args))
                                 (target (cdr args))
                                 (else args)))
                     (item (car rest))
                     (pic (cadr rest))
                     (currency (if (>= (length rest) 3)
                                   (caddr rest) default-currency))
                     (fill (if (>= (length rest) 4)
                               (cadddr rest) default-fill))
                     (separator (if (>= (length rest) 5)
                                    (car (cddddr rest)) default-separator))
                     (radix-mark (if (>= (length rest) 6)
                                     (cadr (cddddr rest)) default-radix))
                     (result (decimal-image-render item pic currency fill
                                                   separator radix-mark)))
                (cond
                  (file
                   (text-file-put! file result)
                   #f)
                  (target
                   (if (> (string-length result) (string-length target))
                       (raise (list 'ada-exception *layout-error*
                                    "edited output does not fit")))
                   (let ((start (- (string-length target)
                                   (string-length result))))
                     (let loop ((i 0))
                       (when (< i (string-length target))
                         (string-set! target i #\space)
                         (loop (+ i 1))))
                     (let loop ((i 0))
                       (when (< i (string-length result))
                         (string-set! target (+ start i)
                                      (string-ref result i))
                         (loop (+ i 1)))))
                   #f)
                  (else
                   (display result)
                   #f)))))
   (list frame))
  frame)
))
