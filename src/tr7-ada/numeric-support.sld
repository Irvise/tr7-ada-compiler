;;; Shared numeric conversion helpers used by interpreter/core packages.
(define-library (tr7-ada numeric-support)
  (export numeric-real? asan-flonum asan-flonum-if-number
          exact-rational-operand? as-exact-rational complex-safe-number
          flonum-binary-exponent flonum-ulp coerce-integral-exact)
  (import
          (scheme base)
          (scheme inexact)
          (only (tr7-ada exact-numbers) exact-rational->fixnum exact-rational->flonum exact-rational? integer->exact-rational)
          (only (tr7-ada values) exact-integer-value? number-value?)
          )
  (begin

(define (asan-flonum value)
  (if (exact-rational? value)
      (exact-rational->flonum value)
      (inexact value)))

(define (numeric-real? value)
  (or (number-value? value) (exact-rational? value)))

(define (exact-rational-operand? value)
  (or (exact-integer-value? value) (exact-rational? value)))

(define (as-exact-rational value)
  (if (exact-rational? value)
      value
      (integer->exact-rational value)))

(define (complex-safe-number value)
  (if (exact-rational? value)
      (exact-rational->flonum value)
      value))

(define (asan-flonum-if-number value)
  (cond ((exact-rational? value) (exact-rational->flonum value))
        ((number? value) (inexact value))
        (else value)))

(define (flonum-binary-exponent value)
  (let ((a (abs (asan-flonum value))))
    (if (= a 0.0)
        0
        (let loop ((x a) (e 0))
          (cond ((< x 1.0) (loop (* x 2.0) (- e 1)))
                ((>= x 2.0) (loop (/ x 2.0) (+ e 1)))
                (else e))))))

(define (flonum-ulp value)
  (let* ((e (flonum-binary-exponent value))
         (n (- e 52)))
    (let loop ((n n) (step 1.0))
      (cond ((> n 0) (loop (- n 1) (* step 2.0)))
            ((< n 0) (loop (+ n 1) (/ step 2.0)))
            (else step)))))

(define (coerce-integral-exact value)
  (if (exact-rational? value)
      (let ((n (exact-rational->fixnum value)))
        (if n n value))
      value))

))
