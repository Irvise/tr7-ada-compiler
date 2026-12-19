;;; Decimal output picture validation, rendering and package installer.
(define-library (tr7-ada formatting-decimal)
  (export decimal-image-render
          decimal-image-string
          decimal-round-split
          decimal-valid-picture-value?
          install-decimal-output-instance!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (only (tr7-ada util) cadddr caddr cddddr)
          (only (tr7-ada state) *layout-error*)
          (only (tr7-ada exact-numbers) exact-rational->flonum exact-rational?)
          (only (tr7-ada values) builtin)
          (only (tr7-ada env) define-proc!)
          (only (tr7-ada text-io) text-file-put! text-file?)
          (only (tr7-ada strings) editing-uppercase-string picture-value-string picture-value? string-char-position string-index-char)
          )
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
