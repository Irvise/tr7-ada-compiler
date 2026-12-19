;;; Numerics: elementary helpers.
(define-library (tr7-ada numerics-elementary)
  (export
    math-e
    math-e-exact
    math-pi
    math-pi-exact
    math-two-pi
    random-default-seed
    random-modulus
    random-seed-limit
    random-max-image-width
    to-flonum
    make-imaginary-type
    make-imaginary-value
    flonum-negative-zero?
    install-numerics-package!
    math-num
    math-param-entry
    math-param
    math-near?
    math-cycle-fraction
    math-sqrt-value
    math-log-value
    math-exp-value
    math-pow
    math-sin-value
    math-cos-value
    math-tan-value
    math-cot-value
    math-arcsin-value
    math-arccos-value
    math-arctan-value
    math-arccot-value
    math-sinh-value
    math-cosh-value
    math-tanh-value
    math-coth-value
    math-arcsinh-value
    math-arccosh-value
    math-arctanh-value
    math-arccoth-value
    install-elementary-functions-instance!
    install-elementary-functions-package!
    )
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme inexact)
          (only (tr7-ada util) ada-internal-error cadddr caddr)
          (only (tr7-ada state) *argument-error* *complex-type-registry* *random-reset-count*)
          (only (tr7-ada exact-numbers) exact-rational->flonum exact-rational? parse-exact-real)
          (only (tr7-ada numeric-support) numeric-real?)
          (only (tr7-ada values) boolean-value? builtin exact-integer-value? find-raw-entry location-get make-cell make-exception-object number-value? raise-argument-error! raise-constraint! type-name)
          (only (tr7-ada types) enum-high enum-low enum-type? enum-value-index enum-value? make-enum-value make-record-type make-record-value make-scalar-type record-field-location record-value-type record-value? scalar-base scalar-high scalar-low scalar-type?)
          (only (tr7-ada env) define-object! define-proc! define-type! lookup-type make-frame mirror-package! register-package-frame!)
          )
  (begin

(define (to-flonum value)
  (cond ((exact-rational? value) (exact-rational->flonum value))
        ((number-value? value) (inexact value))
        (else (ada-internal-error "numeric conversion requires a number"))))

(define random-default-seed 123456789)
(define random-modulus 2147483647)
(define random-seed-limit 2147483646)
(define random-max-image-width 128)
(define math-pi
  3.14159265358979323846264338327950288419716939937511)
(define math-e
  2.71828182845904523536028747135266249775724709369996)
(define math-pi-exact
  (parse-exact-real
   "3.14159265358979323846264338327950288419716939937511"))
(define math-e-exact
  (parse-exact-real
   "2.71828182845904523536028747135266249775724709369996"))
(define math-two-pi (* 2.0 math-pi))


(define (make-imaginary-type name real-type complex-type)
  (list 'imaginary-type name real-type complex-type))

(define (make-imaginary-value type coefficient)
  (vector 'imaginary type (to-flonum coefficient)))

(define (flonum-negative-zero? x)
  (and (real? x)
       (= x 0.0)
       (let ((text (number->string x)))
         (and (> (string-length text) 0)
              (char=? (string-ref text 0) #\-)))))

(define (install-numerics-package! env)
  (let ((frame (make-frame))
        (float-type (lookup-type 'float env)))
    (define-object! 'pi (make-cell float-type #f math-pi-exact) (list frame))
    (define-object! 'e (make-cell float-type #f math-e-exact) (list frame))
    (let ((error (make-exception-object 'ada.numerics.argument_error)))
      (set! *argument-error* error)
      (define-object! 'argument_error (make-cell #f #f error)
                      (list frame)))
    (register-package-frame! 'ada.numerics frame)
    (register-package-frame! 'numerics frame)
    (mirror-package! 'ada.numerics frame env)
    (mirror-package! 'numerics frame env)))

(define (math-num value where)
  (if (numeric-real? value)
      (to-flonum value)
      (ada-internal-error
       (string-append where " requires a numeric argument"))))

(define (math-param-entry entries name position)
  (or (find-raw-entry entries name)
      (find-raw-entry entries position)))

(define (math-param entries name position default)
  (let ((entry (math-param-entry entries name position)))
    (if entry (cdr entry) default)))

(define (math-near? a b)
  (< (abs (- a b)) 1.0e-12))

(define (math-cycle-fraction x cycle where)
  (if (<= cycle 0.0)
      (raise-argument-error!
       (string-append where ": Cycle must be positive")))
  (let* ((q (/ x cycle))
         (fraction (- q (floor q))))
    (if (or (math-near? fraction 0.0)
            (math-near? fraction 1.0))
        0.0
        fraction)))

(define (math-sqrt-value value)
  (let ((x (math-num value "Sqrt")))
    (cond ((< x 0.0)
           (raise-argument-error! "Sqrt argument is negative"))
          ((= x 0.0) 0.0)
          ((= x 1.0) 1.0)
          (else (sqrt x)))))

(define (math-log-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Log"))
         (base-entry (math-param-entry entries 'base 1)))
    (cond
      ((< x 0.0) (raise-argument-error! "Log argument is negative"))
      ((= x 0.0) (raise-constraint! "Log argument is zero"))
      ((not base-entry)
       (if (= x 1.0) 0.0 (log x)))
      (else
       (let ((base (math-num (cdr base-entry) "Log")))
         (cond ((or (<= base 0.0) (= base 1.0))
                (raise-argument-error! "invalid Log base"))
               ((= x 1.0) 0.0)
               ((= base math-e) (log x))
               (else (/ (log x) (log base)))))))))

(define (math-exp-value value)
  (let ((x (math-num value "Exp")))
    (if (= x 0.0) 1.0 (exp x))))

(define (math-pow left right)
  (let ((left (to-flonum left))
        (right (to-flonum right)))
    (cond
      ((< left 0.0)
       (raise-argument-error! "negative left operand of **"))
      ((and (= left 0.0) (= right 0.0))
       (raise-argument-error! "zero ** zero"))
      ((and (= left 0.0) (< right 0.0))
       (raise-constraint! "zero ** negative exponent"))
      ((= right 0.0) 1.0)
      ((= right 1.0) left)
      ((= left 1.0) 1.0)
      ((= left 0.0) 0.0)
      (else (expt left right)))))

(define (math-sin-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Sin"))
         (cycle-entry (math-param-entry entries 'cycle 1)))
    (if cycle-entry
        (let ((f (math-cycle-fraction
                  x (math-num (cdr cycle-entry) "Sin") "Sin")))
          (cond
            ((math-near? f 0.0) 0.0)
            ((math-near? f 0.25) 1.0)
            ((math-near? f 0.5) 0.0)
            ((math-near? f 0.75) -1.0)
            (else (sin (* math-two-pi f)))))
        (if (= x 0.0) 0.0 (sin x)))))

(define (math-cos-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Cos"))
         (cycle-entry (math-param-entry entries 'cycle 1)))
    (if cycle-entry
        (let ((f (math-cycle-fraction
                  x (math-num (cdr cycle-entry) "Cos") "Cos")))
          (cond
            ((math-near? f 0.0) 1.0)
            ((math-near? f 0.25) 0.0)
            ((math-near? f 0.5) -1.0)
            ((math-near? f 0.75) 0.0)
            (else (cos (* math-two-pi f)))))
        (if (= x 0.0) 1.0 (cos x)))))

(define (math-tan-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Tan"))
         (cycle-entry (math-param-entry entries 'cycle 1)))
    (if cycle-entry
        (let ((f (math-cycle-fraction
                  x (math-num (cdr cycle-entry) "Tan") "Tan")))
          (cond
            ((or (math-near? f 0.25) (math-near? f 0.75))
             (raise-constraint! "Tan is undefined at this cycle point"))
            ((or (math-near? f 0.0) (math-near? f 0.5)) 0.0)
            (else (tan (* math-two-pi f)))))
        (if (= x 0.0) 0.0 (tan x)))))

(define (math-cot-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Cot"))
         (cycle-entry (math-param-entry entries 'cycle 1)))
    (if cycle-entry
        (let ((f (math-cycle-fraction
                  x (math-num (cdr cycle-entry) "Cot") "Cot")))
          (cond
            ((or (math-near? f 0.0) (math-near? f 0.5))
             (raise-constraint! "Cot is undefined at this cycle point"))
            ((or (math-near? f 0.25) (math-near? f 0.75)) 0.0)
            (else
             (let ((angle (* math-two-pi f)))
               (/ (cos angle) (sin angle))))))
        (if (= x 0.0)
            (raise-constraint! "Cot is undefined at zero")
            (/ (cos x) (sin x))))))

(define (math-arcsin-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Arcsin"))
         (cycle-entry (math-param-entry entries 'cycle 1)))
    (when cycle-entry
      (math-cycle-fraction x (math-num (cdr cycle-entry) "Arcsin")
                           "Arcsin"))
    (if (> (abs x) 1.0)
        (raise-argument-error! "Arcsin argument outside -1 .. 1"))
    (let ((result (if (= x 0.0) 0.0 (asin x))))
      (if cycle-entry
          (* result (/ (to-flonum (cdr cycle-entry)) math-two-pi))
          result))))

(define (math-arccos-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Arccos"))
         (cycle-entry (math-param-entry entries 'cycle 1)))
    (when cycle-entry
      (math-cycle-fraction x (math-num (cdr cycle-entry) "Arccos")
                           "Arccos"))
    (if (> (abs x) 1.0)
        (raise-argument-error! "Arccos argument outside -1 .. 1"))
    (let ((result (if (= x 1.0) 0.0 (acos x))))
      (if cycle-entry
          (* result (/ (to-flonum (cdr cycle-entry)) math-two-pi))
          result))))

(define (math-arctan-value entries)
  (let* ((y (math-num (math-param entries 'y 0 #f) "Arctan"))
         (x (math-num (math-param entries 'x 1 1.0) "Arctan"))
         (cycle-entry (math-param-entry entries 'cycle 2)))
    (if (and (= y 0.0) (= x 0.0))
        (raise-argument-error! "Arctan(0.0, 0.0) is undefined"))
    (when cycle-entry
      (math-cycle-fraction y (math-num (cdr cycle-entry) "Arctan")
                           "Arctan"))
    (let ((result (if (and (= y 0.0) (> x 0.0)) 0.0 (atan y x))))
      (if cycle-entry
          (* result (/ (to-flonum (cdr cycle-entry)) math-two-pi))
          result))))

(define (math-arccot-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Arccot"))
         (y (math-num (math-param entries 'y 1 1.0) "Arccot"))
         (cycle-entry (math-param-entry entries 'cycle 2)))
    (if (and (= x 0.0) (= y 0.0))
        (raise-argument-error! "Arccot(0.0, 0.0) is undefined"))
    (when cycle-entry
      (math-cycle-fraction x (math-num (cdr cycle-entry) "Arccot")
                           "Arccot"))
    (let ((result (if (and (= y 0.0) (> x 0.0)) 0.0 (atan y x))))
      (if cycle-entry
          (* result (/ (to-flonum (cdr cycle-entry)) math-two-pi))
          result))))

(define (math-sinh-value value)
  (let ((x (math-num value "Sinh")))
    (cond ((= x 0.0) 0.0)
          ((> x 40.0) (* 0.5 (exp x)))
          ((< x -40.0) (* -0.5 (exp (- x))))
          (else (/ (- (exp x) (exp (- x))) 2.0)))))

(define (math-cosh-value value)
  (let ((x (math-num value "Cosh")))
    (cond ((= x 0.0) 1.0)
          ((> x 40.0) (* 0.5 (exp x)))
          ((< x -40.0) (* 0.5 (exp (- x))))
          (else (/ (+ (exp x) (exp (- x))) 2.0)))))

(define (math-tanh-value value)
  (let ((x (math-num value "Tanh")))
    (cond ((= x 0.0) 0.0)
          ((> x 20.0) 1.0)
          ((< x -20.0) -1.0)
          (else
           (let ((e (exp (* 2.0 x))))
             (/ (- e 1.0) (+ e 1.0)))))))

(define (math-coth-value value)
  (let ((x (math-num value "Coth")))
    (cond ((= x 0.0) (raise-constraint! "Coth is undefined at zero"))
          ((> x 20.0) 1.0)
          ((< x -20.0) -1.0)
          (else (/ (math-cosh-value x) (math-sinh-value x))))))

(define (math-arcsinh-value value)
  (let ((x (math-num value "Arcsinh")))
    (cond ((= x 0.0) 0.0)
          ((< x 0.0) (- (math-arcsinh-value (- x))))
          ((> x 1.0e150) (log (* 2.0 x)))
          (else (log (+ x (sqrt (+ (* x x) 1.0))))))))

(define (math-arccosh-value value)
  (let ((x (math-num value "Arccosh")))
    (cond ((< x 1.0)
           (raise-argument-error! "Arccosh argument is less than one"))
          ((= x 1.0) 0.0)
          ((> x 1.0e150) (log (* 2.0 x)))
          (else (log (+ x (sqrt (* (- x 1.0) (+ x 1.0)))))))))

(define (math-arctanh-value value)
  (let ((x (math-num value "Arctanh"))
        (ax (abs (to-flonum value))))
    (cond ((> ax 1.0)
           (raise-argument-error! "Arctanh argument magnitude exceeds one"))
          ((= ax 1.0)
           (raise-constraint! "Arctanh is undefined at +/-1"))
          ((= x 0.0) 0.0)
          (else (* 0.5 (log (/ (+ 1.0 x) (- 1.0 x))))))))

(define (math-arccoth-value value)
  (let ((x (math-num value "Arccoth"))
        (ax (abs (to-flonum value))))
    (cond ((< ax 1.0)
           (raise-argument-error! "Arccoth argument magnitude is below one"))
          ((= ax 1.0)
           (raise-constraint! "Arccoth is undefined at +/-1"))
          (else (* 0.5 (log (/ (+ x 1.0) (- x 1.0))))))))

(define (install-elementary-functions-instance! tag frame env)
  (for-each
   (lambda (op)
     (define-proc!
      op
      (builtin (string-append "math." (symbol->string tag) "."
                              (symbol->string op))
               (lambda (args) #f)
               (list 'math op))
      (list frame)))
   '(sqrt log exp ** sin cos tan cot arcsin arccos arctan arccot
     sinh cosh tanh coth arcsinh arccosh arctanh arccoth)))

(define (install-elementary-functions-package! env)
  (let ((frame (make-frame))
        (long-frame (make-frame))
        (long-long-frame (make-frame)))
    (install-elementary-functions-instance! 'elementary_functions frame env)
    (register-package-frame! 'ada.numerics.elementary_functions frame)
    (register-package-frame! 'elementary_functions frame)
    (mirror-package! 'ada.numerics.elementary_functions frame env)
    (mirror-package! 'elementary_functions frame env)
    (install-elementary-functions-instance!
     'long_elementary_functions long-frame env)
    (register-package-frame! 'ada.numerics.long_elementary_functions long-frame)
    (mirror-package! 'ada.numerics.long_elementary_functions long-frame env)
    (install-elementary-functions-instance!
     'long_long_elementary_functions long-long-frame env)
    (register-package-frame!
     'ada.numerics.long_long_elementary_functions long-long-frame)
    (mirror-package!
     'ada.numerics.long_long_elementary_functions long-long-frame env)))
))
