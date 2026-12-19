;;; Pure discrete-domain, numeric-value parsing, and floating attribute helpers.
(define-library (tr7-ada attributes)
  (export
    discrete-next
    discrete-prev
    discrete-compare
    scalar-domain-values
    enum-domain-values
    discrete-sort-dedupe
    range->bounds
    parse-ada-integer-value
    floating-scalar-type?
    floating-effective-digits
    floating-exponent-fraction
    floating-rounding-away
    floating-adjacent
    floating-leading-part)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) ada-internal-error caddr)
          (only (tr7-ada values) boolean-value? exact-integer-value? raise-constraint! type-name)
          (only (tr7-ada types) enum-high enum-low enum-type? enum-value-index enum-value-type enum-value? make-enum-value scalar-base scalar-delta scalar-digits scalar-high scalar-low scalar-type?)
          (only (tr7-ada exact-numbers) numeric-compare)
          (only (tr7-ada numeric-support) asan-flonum flonum-binary-exponent flonum-ulp)
          (only (tr7-ada runtime-values) comparison-value value-equal?)
          )
  (begin

(define (discrete-next value)
  (cond
    ((exact-integer-value? value) (+ value 1))
    ((boolean-value? value)
     (if value (ada-internal-error "no successor for True") #t))
    ((char? value) (integer->char (+ (char->integer value) 1)))
    ((enum-value? value)
     (make-enum-value (enum-value-type value)
                      (+ (enum-value-index value) 1)))
    (else (ada-internal-error "value is not a discrete type"))))

(define (discrete-prev value)
  (cond
    ((exact-integer-value? value) (- value 1))
    ((boolean-value? value)
     (if value #f (ada-internal-error "no predecessor for False")))
    ((char? value) (integer->char (- (char->integer value) 1)))
    ((enum-value? value)
     (make-enum-value (enum-value-type value)
                      (- (enum-value-index value) 1)))
    (else (ada-internal-error "value is not a discrete type"))))

(define (discrete-compare a b)
  (let ((x (comparison-value a))
        (y (comparison-value b)))
    (cond ((or (not x) (not y))
           (ada-internal-error "values are not discrete"))
          (else (numeric-compare x y)))))

(define (scalar-domain-values type)
  (let ((low (scalar-low type))
        (high (scalar-high type)))
    (cond
      ((and (exact-integer-value? low) (exact-integer-value? high))
       (let ((count (+ (- high low) 1)))
         (cond ((<= count 0) '())
               ((> count 4096) #f)
               (else
                (let loop ((v low) (acc '()))
                  (if (> v high)
                      (reverse acc)
                      (loop (+ v 1) (cons v acc))))))))
      ((and (char? low) (char? high))
       (let ((lo (char->integer low)) (hi (char->integer high)))
         (if (> (- hi lo) 4096)
             #f
             (let loop ((i lo) (acc '()))
               (if (> i hi)
                   (reverse acc)
                   (loop (+ i 1)
                         (cons (integer->char i) acc)))))))
      ((and (boolean? low) (boolean? high))
       (if low (if high '(#t) #f)
           (if high '(#f #t) '(#f))))
      (else #f))))

(define (enum-domain-values type)
  (let loop ((i (enum-low type)) (acc '()))
    (if (> i (enum-high type))
        (reverse acc)
        (loop (+ i 1) (cons (make-enum-value type i) acc)))))

(define (discrete-sort-dedupe values)
  (define (insert v sorted)
    (cond ((null? sorted) (list v))
          ((value-equal? v (car sorted)) sorted)
          ((< (discrete-compare v (car sorted)) 0)
           (cons v sorted))
          (else (cons (car sorted) (insert v (cdr sorted))))))
  (let loop ((xs values) (acc '()))
    (if (null? xs)
        acc
        (loop (cdr xs) (insert (car xs) acc)))))

(define (range->bounds range)
  (cond
    ((and (pair? range) (eq? (car range) 'range))
     (values (cadr range) (caddr range)))
    ((enum-type? range)
     (values (make-enum-value range (enum-low range))
             (make-enum-value range (enum-high range))))
    ((and (scalar-type? range) (eq? (scalar-base range) 'boolean))
     (values (if (boolean? (scalar-low range)) (scalar-low range) #f)
             (if (boolean? (scalar-high range)) (scalar-high range) #t)))
    ((and (scalar-type? range) (eq? (scalar-base range) 'character))
     (values (or (scalar-low range) (integer->char 0))
             (or (scalar-high range) (integer->char 255))))
    ((and (scalar-type? range) (scalar-low range))
     (values (scalar-low range) (scalar-high range)))
    (else (ada-internal-error "expression is not a discrete range"))))

(define (parse-ada-integer-value text)
  (let ((s (let loop ((start 0) (end (string-length text)))
             (cond ((and (< start end)
                         (char=? (string-ref text start) #\space))
                    (loop (+ start 1) end))
                   ((and (< start end)
                         (char=? (string-ref text (- end 1)) #\space))
                    (loop start (- end 1)))
                   (else (substring text start end))))))
    (define (bad!) (raise-constraint! "invalid integer value"))
    (define (digit-value c base)
      (let* ((dc (char-downcase c))
             (code (char->integer dc))
             (value (cond ((<= (char->integer #\0) code
                               (char->integer #\9))
                           (- code (char->integer #\0)))
                          ((<= (char->integer #\a) code
                               (char->integer #\f))
                           (+ 10 (- code (char->integer #\a))))
                          (else #f))))
        (and value (< value base) value)))
    (define n (string-length s))
    (define (read-numeral start base)
      (let ((first (and (< start n) (digit-value (string-ref s start) base))))
        (unless first (bad!))
        (let loop ((p (+ start 1)) (value first) (underscore? #f))
          (if (>= p n)
              (if underscore? (bad!) (values value p))
              (let ((c (string-ref s p)))
                (cond
                  ((char=? c #\_)
                   (if underscore? (bad!) (loop (+ p 1) value #t)))
                  ((digit-value c base)
                   => (lambda (d)
                        (loop (+ p 1) (+ (* value base) d) #f)))
                  (else
                   (if underscore? (bad!) (values value p)))))))))
    (define (integer-power base exp)
      (let loop ((e exp) (acc 1))
        (if (= e 0) acc (loop (- e 1) (* acc base)))))
    (define (read-exponent start base)
      (if (and (< start n)
               (memv (char-downcase (string-ref s start)) '(#\e)))
          (let ((p (+ start 1)))
            (when (and (< p n)
                       (memv (string-ref s p) '(#\+ #\-)))
              (if (char=? (string-ref s p) #\-)
                  (bad!)
                  (set! p (+ p 1))))
            (let-values (((exp end) (read-numeral p 10)))
              (values exp end)))
          (values 0 start)))
    (if (= n 0) (bad!)
        (let* ((neg? (char=? (string-ref s 0) #\-))
               (pos0 (if (or (char=? (string-ref s 0) #\-)
                             (char=? (string-ref s 0) #\+))
                         1 0)))
          (when (>= pos0 n) (bad!))
          (let-values (((first end) (read-numeral pos0 10)))
            (cond
              ((and (< end n)
                    (memv (string-ref s end) '(#\# #\:)))
               (let* ((delim (string-ref s end))
                      (base first))
                 (unless (and (>= base 2) (<= base 16)) (bad!))
                 (let-values (((digits p) (read-numeral (+ end 1) base)))
                   (unless (and (< p n) (char=? (string-ref s p) delim))
                     (bad!))
                   (let-values (((exp last) (read-exponent (+ p 1) base)))
                     (unless (= last n) (bad!))
                     (let ((value (* digits (integer-power base exp))))
                       (if neg? (- value) value))))))
              (else
               (let-values (((exp last) (read-exponent end 10)))
                 (unless (= last n) (bad!))
                 (let ((value (* first (integer-power 10 exp))))
                   (if neg? (- value) value))))))))))

(define (floating-scalar-type? type)
  (and (scalar-type? type)
       (eq? (scalar-base type) 'float)
       (not (scalar-delta type))
       (not (eq? (type-name type) 'duration))))

(define (floating-effective-digits type)
  (let ((digits (or (scalar-digits type) 6)))
    (max 1 (min 15 digits))))

(define (floating-exponent-fraction value)
  (let ((v (asan-flonum value)))
    (if (= v 0.0)
        (cons 0 0.0)
        (let* ((e (+ 1 (flonum-binary-exponent (abs v))))
               (fraction (* v (expt 2.0 (- e)))))
          (cons e fraction)))))

(define (floating-rounding-away value)
  (let ((v (asan-flonum value)))
    (asan-flonum
     (if (>= v 0.0)
         (floor (+ v 0.5))
         (ceiling (- v 0.5))))))

(define (floating-adjacent value towards)
  (let ((x (asan-flonum value))
        (y (asan-flonum towards)))
    (cond
      ((= x y) x)
      ((= x 0.0)
       (if (> y 0.0) 4.9406564584124654e-324
           -4.9406564584124654e-324))
      ((< x y) (+ x (flonum-ulp x)))
      (else (- x (flonum-ulp x))))))

(define (floating-leading-part value count)
  (let ((x (asan-flonum value))
        (n (exact count)))
    (cond ((= x 0.0) x)
          ((<= n 0) (if (< x 0.0) -0.0 0.0))
          ((>= n 53) x)
          (else
           (let* ((exp (car (floating-exponent-fraction x)))
                  (step (expt 2.0 (- exp n))))
             (* (asan-flonum (truncate (/ x step))) step))))))

))
