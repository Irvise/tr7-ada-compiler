;;; Numerics predefined packages and pure mathematical helpers.
(define-library (tr7-ada numerics)
  (export
    random-default-seed
    random-modulus
    random-seed-limit
    random-max-image-width
    make-random-generator
    random-generator?
    random-generator-type
    random-generator-state
    random-generator-set-state!
    make-random-state
    random-state?
    random-state-type
    random-state-value
    random-state-set-value!
    random-state-equal?
    random-seed-value
    random-generator-next!
    float-random-value
    random-state-image
    random-state-from-image
    random-ordinal-value
    random-type-ordinal-bounds
    random-type-from-ordinal
    random-discrete-default
    random-discrete-range
    install-random-procedures!
    install-float-random-package!
    install-discrete-random-package!
    register-complex-record-type!
    complex-type-info
    complex-record-type?
    complex-value?
    imaginary-type?
    make-imaginary-type
    imaginary-type-real-type
    imaginary-type-complex-type
    make-imaginary-value
    imaginary-value?
    imaginary-value-type
    imaginary-value-coefficient
    imaginary-value-set-coefficient!
    complex-value-type
    complex-type-real-type
    complex-type-imaginary-type
    make-complex-value
    complex-re
    complex-im
    complex-pair
    complex-result-type
    cp-add
    cp-sub
    cp-mul
    cp-div
    cp-sqrt
    cp-exp
    cp-log
    cp-scale
    cp-neg
    cp-sin
    cp-cos
    cp-sinh
    cp-cosh
    cp-tan
    cp-cot
    cp-tanh
    cp-coth
    cp-i-mul
    cp-neg-i-mul
    cp-arcsin
    cp-arccos
    cp-arctan
    cp-arccot
    cp-arcsinh
    cp-arccosh
    cp-arctanh
    cp-arccoth
    cp-pow
    cp-integer-power
    complex-argument-pair
    complex-modulus-of
    complex-conjugate-value
    complex-binary-op
    complex-unary-op
    math-pi
    math-e
    math-two-pi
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
    complex-real-value
    complex-raw-entry
    install-complex-types-package!
    complex-math-result-type
    complex-math-value
    install-complex-elementary-functions-package!
    install-predefined-complex-packages!)
  (import (scheme base)
          (scheme char)
          (scheme write)
          (scheme inexact)
          (tr7-ada util)
          (tr7-ada state)
          (tr7-ada exact-numbers)
          (tr7-ada numeric-support)
          (tr7-ada values)
          (tr7-ada types)
          (tr7-ada env))
  (begin
(define (to-flonum value)
  (cond ((exact-rational? value) (exact-rational->flonum value))
        ((number-value? value) (inexact value))
        (else (ada-internal-error "numeric conversion requires a number"))))

(define random-default-seed 123456789)
(define random-modulus 2147483647)
(define random-seed-limit 2147483646)
(define random-max-image-width 128)

(define (make-random-generator type state)
  (vector 'random-generator type state))
(define (random-generator? v)
  (and (vector? v) (eq? (vector-ref v 0) 'random-generator)))
(define (random-generator-type v) (vector-ref v 1))
(define (random-generator-state v) (vector-ref v 2))
(define (random-generator-set-state! v state) (vector-set! v 2 state))

(define (make-random-state type value)
  (vector 'random-state type value))
(define (random-state? v)
  (and (vector? v) (eq? (vector-ref v 0) 'random-state)))
(define (random-state-type v) (vector-ref v 1))
(define (random-state-value v) (vector-ref v 2))
(define (random-state-set-value! v value) (vector-set! v 2 value))

(define (random-state-equal? a b)
  (and (random-state? a) (random-state? b)
       (eq? (type-name (random-state-type a))
            (type-name (random-state-type b)))
       (= (random-state-value a) (random-state-value b))))

(define (random-seed-value initiator)
  (+ 1 (modulo initiator random-seed-limit)))

(define (random-generator-next! generator)
  (if (not (random-generator? generator))
      (ada-internal-error "random operation needs a Generator"))
  (let* ((old (random-generator-state generator))
         (old (if (or (not (exact-integer-value? old))
                      (= old 0))
                  1 old))
         (next (modulo (* 48271 old) random-modulus)))
    (when (= next 0) (set! next 1))
    (random-generator-set-state! generator next)
    next))

(define (float-random-value generator)
  (/ (- (random-generator-next! generator) 1) 2147483646.0))

(define (random-state-image state)
  (if (random-state? state)
      (number->string (random-state-value state))
      (ada-internal-error "Image needs a random generator State")))

(define (random-state-from-image type coded)
  (if (not (string? coded))
      (ada-internal-error "Value needs a coded state string"))
  (let ((value (string->number coded)))
    (if (and (exact-integer-value? value)
             (>= value 0)
             (< value random-modulus))
        (make-random-state type value)
        (raise-constraint! "invalid random generator state image"))))

(define (random-ordinal-value value)
  (cond
    ((exact-integer-value? value) value)
    ((char? value) (char->integer value))
    ((boolean-value? value) (if value 1 0))
    ((enum-value? value) (enum-value-index value))
    (else (ada-internal-error "random range value is not discrete"))))

(define (random-type-ordinal-bounds type)
  (cond
    ((enum-type? type)
     (cons (enum-low type) (enum-high type)))
    ((scalar-type? type)
     (case (scalar-base type)
       ((integer)
        (cons (or (scalar-low type) -2147483648)
              (or (scalar-high type) 2147483647)))
       ((character)
        (cons (char->integer
               (or (scalar-low type) (integer->char 0)))
              (char->integer
               (or (scalar-high type) (integer->char 255)))))
       ((boolean) (cons 0 1))
       (else (ada-internal-error "type is not discrete"))))
    (else (ada-internal-error "type is not discrete"))))

(define (random-type-from-ordinal type ordinal)
  (cond
    ((enum-type? type) (make-enum-value type ordinal))
    ((scalar-type? type)
     (case (scalar-base type)
       ((integer) ordinal)
       ((character) (integer->char ordinal))
       ((boolean) (not (= ordinal 0)))
       (else (ada-internal-error "type is not discrete"))))
    (else (ada-internal-error "type is not discrete"))))

(define (random-discrete-default generator result-type)
  (let* ((bounds (random-type-ordinal-bounds result-type))
         (low (car bounds))
         (high (cdr bounds))
         (span (+ 1 (- high low)))
         (raw (random-generator-next! generator)))
    (random-type-from-ordinal
     result-type (+ low (modulo (- raw 1) span)))))

(define (random-discrete-range generator result-type first last)
  (let ((low (random-ordinal-value first))
        (high (random-ordinal-value last)))
    (if (> low high)
        (raise-constraint! "random range has First greater than Last"))
    (let* ((span (+ 1 (- high low)))
           (raw (random-generator-next! generator)))
      (random-type-from-ordinal
       result-type (+ low (modulo (- raw 1) span))))))

(define (install-random-procedures! tag frame env kind result-type
                                   state-type)
  (let* ((prefix (string-append "random."
                                (symbol->string tag) "."))
         (random-function
          (lambda (args)
            (let ((generator (car args)))
              (if (eq? kind 'float)
                  (float-random-value generator)
                  (cond
                    ((= (length args) 1)
                     (random-discrete-default generator result-type))
                    ((= (length args) 3)
                     (random-discrete-range generator result-type
                                            (cadr args) (caddr args)))
                    (else
                     (ada-internal-error
                      "Discrete Random needs one or three arguments"))))))))
    (define-proc!
     'random
     (builtin (string-append prefix "random")
              random-function
              (list 'random kind result-type))
     (list frame))
    (define-proc!
     'uniform
     (builtin (string-append prefix "uniform")
              random-function
              (list 'random kind result-type))
     (list frame))
    (define-proc!
     'value
     (builtin (string-append prefix "value")
              (lambda (args)
                (let ((value (car args)))
                  (cond
                    ((string? value)
                     (random-state-from-image state-type value))
                    ((random-generator? value)
                     (random-function args))
                    (else
                     (ada-internal-error
                      "Value needs a coded state string")))))
              (list 'random kind result-type))
     (list frame))
    (define-proc!
     'image
     (builtin (string-append prefix "image")
              (lambda (args) (random-state-image (car args)))
              (list 'random kind result-type))
     (list frame))
    (define-proc!
     'reset
     (builtin (string-append prefix "reset")
              (lambda (args)
                (let ((generator (car args))
                      (rest (cdr args)))
                  (if (not (random-generator? generator))
                      (ada-internal-error "Reset needs a Generator"))
                  (cond
                    ((null? rest)
                     (set! *random-reset-count* (+ *random-reset-count* 1))
                     (random-generator-set-state!
                      generator
                      (random-seed-value (+ 7919 (* 104729
                                                    *random-reset-count*)))))
                    ((random-state? (car rest))
                     (random-generator-set-state!
                      generator (random-state-value (car rest))))
                    ((exact-integer-value? (car rest))
                     (random-generator-set-state!
                      generator (random-seed-value (car rest))))
                    (else
                     (ada-internal-error
                      "Reset needs an Integer or State argument")))
                  #f))
              (list 'random kind result-type))
     (list frame))
    (define-proc!
     'restore
     (builtin (string-append prefix "restore")
              (lambda (args)
                (let ((generator (car args))
                      (state (cadr args)))
                  (if (and (random-generator? generator)
                           (random-state? state))
                      (begin
                        (random-generator-set-state!
                         generator (random-state-value state))
                        #f)
                      (ada-internal-error
                       "Restore needs a Generator and State")))))
     (list frame))
    (define-proc!
     'save
     (builtin (string-append prefix "save")
              (lambda (args)
                (let ((generator (car args))
                      (state (cadr args)))
                  (if (and (random-generator? generator)
                           (random-state? state))
                      (begin
                        (random-state-set-value!
                         state (random-generator-state generator))
                        #f)
                      (ada-internal-error
                       "Save needs a Generator and State")))))
     (list frame))
    (define-proc!
     '=
     (builtin (string-append prefix "=")
              (lambda (args)
                (if (random-state-equal? (car args) (cadr args)) #t #f)))
     (list frame))
    (define-proc!
     '/=
     (builtin (string-append prefix "/=")
              (lambda (args)
                (if (random-state-equal? (car args) (cadr args)) #f #t)))
     (list frame))))

(define (install-float-random-package! env)
  (let* ((frame (make-frame))
         (integer-type (lookup-type 'integer env))
         (generator-type
          (list 'random-generator
                'ada.numerics.float_random.generator 'float))
         (state-type
          (list 'random-state
                'ada.numerics.float_random.state 'float))
         (uniform-type
          (make-scalar-type 'uniformly_distributed 'float 0.0 1.0)))
    (define-type! 'generator generator-type (list frame))
    (define-type! 'state state-type (list frame))
    (define-type! 'uniformly_distributed uniform-type (list frame))
    (define-object!
     'max_image_width
     (make-cell integer-type #f random-max-image-width)
     (list frame))
    (install-random-procedures! 'float_random frame env 'float #f
                                state-type)
    (register-package-frame! 'ada.numerics.float_random frame)
    (register-package-frame! 'float_random frame)
    (mirror-package! 'ada.numerics.float_random frame env)
    (mirror-package! 'float_random frame env)))

(define (install-discrete-random-package! name result-type frame env)
  (let* ((integer-type (lookup-type 'integer env))
         (stem (symbol->string name))
         (generator-type
          (list 'random-generator
                (string->symbol (string-append stem ".generator"))
                'discrete))
         (state-type
          (list 'random-state
                (string->symbol (string-append stem ".state"))
                'discrete)))
    (define-type! 'result_subtype result-type (list frame))
    (define-type! 'generator generator-type (list frame))
    (define-type! 'state state-type (list frame))
    (define-object!
     'max_image_width
     (make-cell integer-type #f random-max-image-width)
     (list frame))
    (install-random-procedures! name frame env 'discrete result-type
                                state-type)
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (register-complex-record-type! complex-type real-type imaginary-type)
  (set! *complex-type-registry*
        (cons (list complex-type real-type imaginary-type)
              *complex-type-registry*)))

(define (complex-type-info type)
  (let loop ((entries *complex-type-registry*))
    (cond ((null? entries) #f)
          ((eq? (caar entries) type) (car entries))
          (else (loop (cdr entries))))))

(define (complex-record-type? type)
  (and (complex-type-info type) #t))

(define (complex-value? value)
  (and (record-value? value)
       (complex-record-type? (record-value-type value))))

(define (imaginary-type? type)
  (and (pair? type) (eq? (car type) 'imaginary-type)))
(define (make-imaginary-type name real-type complex-type)
  (list 'imaginary-type name real-type complex-type))
(define (imaginary-type-real-type type) (caddr type))
(define (imaginary-type-complex-type type) (cadddr type))

(define (make-imaginary-value type coefficient)
  (vector 'imaginary type (to-flonum coefficient)))
(define (imaginary-value? value)
  (and (vector? value) (eq? (vector-ref value 0) 'imaginary)))
(define (imaginary-value-type value) (vector-ref value 1))
(define (imaginary-value-coefficient value) (vector-ref value 2))
(define (imaginary-value-set-coefficient! value coefficient)
  (vector-set! value 2 (to-flonum coefficient)))

(define (complex-value-type value) (record-value-type value))
(define (complex-type-real-type complex-type)
  (cadr (complex-type-info complex-type)))
(define (complex-type-imaginary-type complex-type)
  (caddr (complex-type-info complex-type)))

(define (make-complex-value complex-type re im)
  (let ((real-type (complex-type-real-type complex-type)))
    (make-record-value
     complex-type
     (list (cons 're (make-cell real-type #t (to-flonum re)))
           (cons 'im (make-cell real-type #t (to-flonum im)))))))

(define (complex-re value)
  (cond ((complex-value? value)
         (location-get (record-field-location value 're)))
        ((imaginary-value? value) 0.0)
        ((numeric-real? value) (to-flonum value))
        (else (ada-internal-error "Re requires a complex value"))))

(define (complex-im value)
  (cond ((complex-value? value)
         (location-get (record-field-location value 'im)))
        ((imaginary-value? value)
         (imaginary-value-coefficient value))
        ((numeric-real? value) 0.0)
        (else (ada-internal-error "Im requires a complex value"))))

(define (complex-pair value)
  (cons (complex-re value) (complex-im value)))

(define (complex-result-type left right)
  (cond ((complex-value? left) (complex-value-type left))
        ((complex-value? right) (complex-value-type right))
        ((imaginary-value? left)
         (imaginary-type-complex-type (imaginary-value-type left)))
        ((imaginary-value? right)
         (imaginary-type-complex-type (imaginary-value-type right)))
        (else #f)))

(define (cp-add a b)
  (cons (+ (car a) (car b)) (+ (cdr a) (cdr b))))
(define (cp-sub a b)
  (cons (- (car a) (car b)) (- (cdr a) (cdr b))))
(define (cp-mul a b)
  (cons (- (* (car a) (car b)) (* (cdr a) (cdr b)))
        (+ (* (car a) (cdr b)) (* (cdr a) (car b)))))
(define (cp-div a b)
  (let ((c (car b)) (d (cdr b)))
    (if (and (= c 0.0) (= d 0.0))
        (raise-constraint! "complex division by zero")
        (let ((den (+ (* c c) (* d d))))
          (cons (/ (+ (* (car a) c) (* (cdr a) d)) den)
                (/ (- (* (cdr a) c) (* (car a) d)) den))))))

(define (flonum-negative-zero? x)
  (and (real? x)
       (= x 0.0)
       (let ((text (number->string x)))
         (and (> (string-length text) 0)
              (char=? (string-ref text 0) #\-)))))

(define (cp-sqrt z)
  (let ((x (car z)) (y (cdr z)))
    (cond
      ((= y 0.0)
       (cond ((> x 0.0) (cons (sqrt x) 0.0))
             ((= x 0.0) (cons 0.0 0.0))
             (else
              (let ((r (sqrt (- x))))
                (cons 0.0
                      (if (flonum-negative-zero? y) (- r) r))))))
      ((= x 0.0)
       (let ((r (sqrt (/ (abs y) 2.0))))
         (cons r (if (> y 0.0) r (- r)))))
      (else
       (let* ((r (sqrt (+ (* x x) (* y y))))
              (re (sqrt (/ (+ r x) 2.0)))
              (im (sqrt (/ (- r x) 2.0))))
         (cons re (if (< y 0.0) (- im) im)))))))

(define (cp-exp z)
  (let ((e (exp (car z))))
    (cons (* e (cos (cdr z))) (* e (sin (cdr z))))))

(define (cp-log z)
  (if (and (= (car z) 0.0) (= (cdr z) 0.0))
      (raise-constraint! "Log of complex zero")
      (cons (log (sqrt (+ (* (car z) (car z)) (* (cdr z) (cdr z)))))
            (let ((arg (complex-argument-pair z)))
              (if (> arg math-pi) (- arg (* 2.0 math-pi)) arg)))))

(define (cp-scale z factor)
  (cons (* factor (car z)) (* factor (cdr z))))

(define (cp-neg z) (cons (- (car z)) (- (cdr z))))

(define (cp-sin z)
  (let ((x (car z)) (y (cdr z)))
    (cons (* (sin x) (math-cosh-value y))
          (* (cos x) (math-sinh-value y)))))

(define (cp-cos z)
  (let ((x (car z)) (y (cdr z)))
    (cons (* (cos x) (math-cosh-value y))
          (- (* (sin x) (math-sinh-value y))))))

(define (cp-sinh z)
  (let ((x (car z)) (y (cdr z)))
    (cons (* (math-sinh-value x) (cos y))
          (* (math-cosh-value x) (sin y)))))

(define (cp-cosh z)
  (let ((x (car z)) (y (cdr z)))
    (cons (* (math-cosh-value x) (cos y))
          (* (math-sinh-value x) (sin y)))))

(define (cp-tan z) (cp-div (cp-sin z) (cp-cos z)))
(define (cp-cot z) (cp-div (cp-cos z) (cp-sin z)))
(define (cp-tanh z) (cp-div (cp-sinh z) (cp-cosh z)))
(define (cp-coth z) (cp-div (cp-cosh z) (cp-sinh z)))

(define (cp-i-mul z)
  (cons (- (cdr z)) (car z)))
(define (cp-neg-i-mul z)
  (cons (cdr z) (- (car z))))

(define (cp-arcsin z)
  (if (and (math-near? (car z) 0.0) (math-near? (cdr z) 0.0))
      (cons 0.0 0.0)
      (cp-neg-i-mul
       (cp-log (cp-add (cp-i-mul z)
                       (cp-sqrt (cp-sub (cons 1.0 0.0)
                                        (cp-mul z z))))))))

(define (cp-arccos z)
  (let ((result
         (cp-neg-i-mul
          (cp-log (cp-add z
                          (cp-i-mul (cp-sqrt
                                     (cp-sub (cons 1.0 0.0)
                                             (cp-mul z z)))))))))
    result))

(define (cp-arctan z)
  (if (and (math-near? (car z) 0.0) (math-near? (cdr z) 0.0))
      (cons 0.0 0.0)
      (cp-scale
       (cp-neg-i-mul
        (cp-sub (cp-log (cp-add (cons 1.0 0.0) (cp-i-mul z)))
                (cp-log (cp-sub (cons 1.0 0.0) (cp-i-mul z)))))
       0.5)))

(define (cp-arccot z)
  (if (and (math-near? (car z) 0.0) (math-near? (cdr z) 0.0))
      (cons (/ math-pi 2.0) 0.0)
      (let* ((iz (cp-i-mul z))
             (result (cp-scale
                      (cp-i-mul
                       (cp-log (cp-div (cp-sub z (cons 0.0 1.0))
                                       (cp-add z (cons 0.0 1.0)))))
                      0.5)))
        (if (< (car result) 0.0)
            (cons (+ math-pi (car result)) (cdr result))
            result))))

(define (cp-arcsinh z)
  (cp-log (cp-add z (cp-sqrt (cp-add (cons 1.0 0.0)
                                     (cp-mul z z))))))

(define (cp-arccosh z)
  (let* ((one (cons 1.0 0.0))
         (half (cons 0.5 0.0))
         (a (cp-sqrt (cp-mul (cp-add one z) half)))
         (b (cp-sqrt (cp-mul (cp-sub z one) half)))
         (result (cp-scale (cp-log (cp-add a b)) 2.0)))
    (if (<= (car result) 0.0) (cp-neg result) result)))

(define (cp-arctanh z)
  (cp-scale (cp-sub (cp-log (cp-add (cons 1.0 0.0) z))
                    (cp-log (cp-sub (cons 1.0 0.0) z)))
            0.5))

(define (cp-arccoth z)
  (cond
    ((and (= (car z) 0.0) (= (cdr z) 0.0))
     (cons 0.0 (/ math-pi 2.0)))
    (else
     (let* ((result
             (cp-scale (cp-log (cp-div (cp-add (cons 1.0 0.0) z)
                                       (cp-sub z (cons 1.0 0.0))))
                       0.5))
            (result (if (< (cdr result) 0.0)
                        (cons (car result) (+ math-pi (cdr result)))
                        result))
            (result (if (= (car z) 0.0)
                        (cons 0.0 (cdr result))
                        result)))
       result))))

(define (cp-pow a b)
  (cond
    ((and (= (car a) 0.0) (= (cdr a) 0.0)
          (= (car b) 0.0) (= (cdr b) 0.0))
     (raise-argument-error! "zero complex ** zero"))
    ((and (= (car a) 0.0) (= (cdr a) 0.0) (< (car b) 0.0))
     (raise-constraint! "zero complex ** negative exponent"))
    ((and (= (car a) 0.0) (= (cdr a) 0.0)) a)
    ((and (= (car b) 0.0) (= (cdr b) 0.0)) (cons 1.0 0.0))
    ((and (= (car b) 1.0) (= (cdr b) 0.0)) a)
    (else (cp-exp (cp-mul b (cp-log a))))))

(define (cp-integer-power z n)
  (let loop ((result (cons 1.0 0.0))
             (factor z)
             (exponent n))
    (cond ((= exponent 0) result)
          ((< exponent 0)
           (cp-div (cons 1.0 0.0)
                   (cp-integer-power z (- n))))
          ((odd? exponent)
           (loop (cp-mul result factor) (cp-mul factor factor)
                 (quotient exponent 2)))
          (else
           (loop result (cp-mul factor factor)
                 (quotient exponent 2))))))

(define (complex-argument-pair z)
  (let ((a (car z)) (b (cdr z)))
    (cond
      ((= b 0.0) (if (>= a 0.0) 0.0 math-pi))
      ((= a 0.0) (if (>= b 0.0) (/ math-pi 2.0) (- (/ math-pi 2.0))))
      (else (atan b a)))))

(define (complex-modulus-of value)
  (cond ((complex-value? value)
         (let ((z (complex-pair value)))
           (sqrt (+ (* (car z) (car z)) (* (cdr z) (cdr z))))))
        ((imaginary-value? value)
         (abs (imaginary-value-coefficient value)))
        ((numeric-real? value) (abs (to-flonum value)))
        (else (ada-internal-error "Modulus requires a complex value"))))

(define (complex-conjugate-value value)
  (cond ((complex-value? value)
         (let ((z (complex-pair value)))
           (make-complex-value (complex-value-type value)
                               (car z) (- (cdr z)))))
        ((imaginary-value? value)
         (make-imaginary-value (imaginary-value-type value)
                               (- (imaginary-value-coefficient value))))
        (else (ada-internal-error "Conjugate requires a complex value"))))

(define (complex-binary-op op left right)
  (cond
    ((memq op '(< <= > >=))
     (if (and (imaginary-value? left) (imaginary-value? right))
         (op (imaginary-value-coefficient left)
             (imaginary-value-coefficient right))
         (ada-internal-error "complex ordering requires Imaginary operands")))
    ((eq? op '**)
     (let ((ctype (complex-result-type left right)))
       (cond
         ((and (imaginary-value? left)
               (exact-integer-value? right))
          (let* ((n right)
                 (m (expt (imaginary-value-coefficient left) n))
                 (sel (modulo n 4)))
            (make-complex-value
             ctype
             (cond ((= sel 0) m) ((= sel 2) (- m)) (else 0.0))
             (cond ((= sel 1) m) ((= sel 3) (- m)) (else 0.0)))))
         ((and (complex-value? left)
               (exact-integer-value? right))
          (let ((z (cp-integer-power (complex-pair left) right)))
            (make-complex-value ctype (car z) (cdr z))))
         (else
          (let* ((lp (if (numeric-real? left)
                         (cons (to-flonum left) 0.0)
                         (complex-pair left)))
                 (rp (if (numeric-real? right)
                         (cons (to-flonum right) 0.0)
                         (complex-pair right)))
                 (z (cp-pow lp rp)))
            (make-complex-value ctype (car z) (cdr z)))))))
    ((and (imaginary-value? left) (imaginary-value? right))
     (case op
       ((+)
        (make-imaginary-value
         (imaginary-value-type left)
         (+ (imaginary-value-coefficient left)
            (imaginary-value-coefficient right))))
       ((-)
        (make-imaginary-value
         (imaginary-value-type left)
         (- (imaginary-value-coefficient left)
            (imaginary-value-coefficient right))))
       ((*)
        (- (* (imaginary-value-coefficient left)
              (imaginary-value-coefficient right))))
       ((/)
        (let ((den (imaginary-value-coefficient right)))
          (if (= den 0.0)
              (raise-constraint! "imaginary division by zero")
              (/ (imaginary-value-coefficient left) den))))
       (else (ada-internal-error "unsupported Imaginary operation"))))
    ((and (imaginary-value? left) (numeric-real? right))
     (let ((a (imaginary-value-coefficient left))
           (b (to-flonum right))
           (itype (imaginary-value-type left))
           (ctype (imaginary-type-complex-type
                   (imaginary-value-type left))))
       (case op
         ((+) (make-complex-value ctype b a))
         ((-) (make-complex-value ctype (- b) a))
         ((*) (make-imaginary-value itype (* a b)))
         ((/) (if (= b 0.0)
                  (raise-constraint! "division by zero")
                  (make-imaginary-value itype (/ a b))))
         (else (ada-internal-error "unsupported Imaginary/Real operation")))))
    ((and (numeric-real? left) (imaginary-value? right))
     (let ((a (to-flonum left))
           (b (imaginary-value-coefficient right))
           (itype (imaginary-value-type right))
           (ctype (imaginary-type-complex-type
                   (imaginary-value-type right))))
       (case op
         ((+) (make-complex-value ctype a b))
         ((-) (make-complex-value ctype a (- b)))
         ((*) (make-imaginary-value itype (* a b)))
         ((/) (if (= b 0.0)
                  (raise-constraint! "division by zero")
                  (make-imaginary-value itype (- (/ a b)))))
         (else (ada-internal-error "unsupported Real/Imaginary operation")))))
    (else
     (let ((ctype (complex-result-type left right))
           (lp (complex-pair left))
           (rp (complex-pair right)))
       (case op
         ((+) (let ((z (cp-add lp rp)))
                (make-complex-value ctype (car z) (cdr z))))
         ((-) (let ((z (cp-sub lp rp)))
                (make-complex-value ctype (car z) (cdr z))))
         ((*) (let ((z (cp-mul lp rp)))
                (make-complex-value ctype (car z) (cdr z))))
         ((/) (let ((z (cp-div lp rp)))
                (make-complex-value ctype (car z) (cdr z))))
         (else (ada-internal-error "unsupported complex operation")))))))

(define (complex-unary-op op value)
  (case op
    ((+)
     (cond ((complex-value? value) value)
           ((imaginary-value? value) value)
           ((numeric-real? value) (to-flonum value))
           (else (ada-internal-error "+ requires a numeric value"))))
    ((-)
     (cond ((complex-value? value)
            (let ((z (complex-pair value)))
              (make-complex-value (complex-value-type value)
                                  (- (car z)) (- (cdr z)))))
           ((imaginary-value? value)
            (make-imaginary-value (imaginary-value-type value)
                                  (- (imaginary-value-coefficient value))))
           ((numeric-real? value) (- (to-flonum value)))
           (else (ada-internal-error "- requires a numeric value"))))
    ((abs)
     (cond ((or (complex-value? value) (imaginary-value? value)
                (numeric-real? value))
            (complex-modulus-of value))
           (else (ada-internal-error "abs requires a numeric value"))))
    (else (ada-internal-error "unsupported complex unary operation"))))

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

(define (complex-real-value value where)
  (if (numeric-real? value)
      (to-flonum value)
      (ada-internal-error (string-append where " requires a real argument"))))

(define (complex-raw-entry entries name position)
  (or (find-raw-entry entries name)
      (find-raw-entry entries position)))

(define (install-complex-types-package! name frame env real-type)
  (let* ((stem (symbol->string name))
         (complex-type
          (make-record-type
           (string->symbol (string-append stem ".complex"))
           (list (list 're real-type) (list 'im real-type))))
         (imaginary-type
          (make-imaginary-type
           (string->symbol (string-append stem ".imaginary"))
           real-type complex-type)))
    (register-complex-record-type! complex-type real-type imaginary-type)
    (define-type! 'complex complex-type (list frame))
    (define-type! 'imaginary imaginary-type (list frame))
    (define-object! 'i
                    (make-cell imaginary-type #f
                               (make-imaginary-value imaginary-type 1.0))
                    (list frame))
    (define-object! 'j
                    (make-cell imaginary-type #f
                               (make-imaginary-value imaginary-type 1.0))
                    (list frame))
    (for-each
     (lambda (op)
       (define-proc!
        op
        (builtin (string-append "complex." stem "."
                                (symbol->string op))
                 (lambda (args) #f)
                 (list 'complex op complex-type imaginary-type real-type))
        (list frame)))
     '(re im set_re set_im compose_from_cartesian modulus abs
       argument compose_from_polar conjugate + - * / ** < <= > >=))
    (register-package-frame! name frame)
    (mirror-package! name frame env)
    (list complex-type imaginary-type real-type)))

(define (complex-math-result-type value default-type)
  (cond ((complex-value? value) (complex-value-type value))
        ((imaginary-value? value)
         (imaginary-type-complex-type (imaginary-value-type value)))
        (else default-type)))

(define (complex-math-value op value default-type)
  (let* ((ctype (complex-math-result-type value default-type))
         (z (complex-pair value))
         (result
          (case op
            ((sqrt) (cp-sqrt z))
            ((log) (cp-log z))
            ((exp) (cp-exp z))
            ((sin) (cp-sin z))
            ((cos) (cp-cos z))
            ((tan) (cp-tan z))
            ((cot) (cp-cot z))
            ((arcsin) (cp-arcsin z))
            ((arccos) (cp-arccos z))
            ((arctan) (cp-arctan z))
            ((arccot) (cp-arccot z))
            ((sinh) (cp-sinh z))
            ((cosh) (cp-cosh z))
            ((tanh) (cp-tanh z))
            ((coth) (cp-coth z))
            ((arcsinh) (cp-arcsinh z))
            ((arccosh) (cp-arccosh z))
            ((arctanh) (cp-arctanh z))
            ((arccoth) (cp-arccoth z))
            (else (ada-internal-error
                   "unknown complex elementary function")))))
    (make-complex-value ctype (car result) (cdr result))))

(define (install-complex-elementary-functions-package!
         name frame env complex-type imaginary-type real-type)
  (let ((stem (symbol->string name)))
    (define-type! 'complex_type complex-type (list frame))
    (for-each
     (lambda (op)
       (define-proc!
        op
        (builtin (string-append "complex_math." stem "."
                                (symbol->string op))
                 (lambda (args) #f)
                 (list 'complex-math op complex-type
                       imaginary-type real-type))
        (list frame)))
     '(sqrt log exp ** sin cos tan cot arcsin arccos arctan arccot
       sinh cosh tanh coth arcsinh arccosh arctanh arccoth))
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (install-predefined-complex-packages! env)
  (let* ((frame (make-frame))
         (info (install-complex-types-package!
                'ada.numerics.complex_types frame env
                (lookup-type 'float env)))
         (complex-type (car info))
         (imaginary-type (cadr info))
         (real-type (caddr info))
         (ef-frame (make-frame)))
    (register-package-frame! 'complex_types frame)
    (mirror-package! 'complex_types frame env)
    (install-complex-elementary-functions-package!
     'ada.numerics.complex_elementary_functions
     ef-frame env complex-type imaginary-type real-type)
    (register-package-frame! 'complex_elementary_functions ef-frame)
    (mirror-package! 'complex_elementary_functions ef-frame env)))

))
