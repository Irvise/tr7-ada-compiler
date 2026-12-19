;;; Numerics: complex helpers.
(define-library (tr7-ada numerics-complex)
  (export
    register-complex-record-type!
    complex-type-info
    complex-record-type?
    complex-value?
    imaginary-type?
    imaginary-type-real-type
    imaginary-type-complex-type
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
    complex-real-value
    complex-raw-entry
    install-complex-types-package!
    complex-math-result-type
    complex-math-value
    install-complex-elementary-functions-package!
    install-predefined-complex-packages!
    )
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme inexact)
          (only (tr7-ada numerics-elementary) math-e math-e-exact math-pi math-pi-exact math-two-pi)
          (only (tr7-ada util) ada-internal-error cadddr caddr)
          (only (tr7-ada state) *argument-error* *complex-type-registry* *random-reset-count*)
          (only (tr7-ada exact-numbers) exact-rational->flonum exact-rational? parse-exact-real)
          (only (tr7-ada numeric-support) numeric-real?)
          (only (tr7-ada values) boolean-value? builtin exact-integer-value? find-raw-entry location-get make-cell make-exception-object number-value? raise-argument-error! raise-constraint! type-name)
          (only (tr7-ada types) enum-high enum-low enum-type? enum-value-index enum-value? make-enum-value make-record-type make-record-value make-scalar-type record-field-location record-value-type record-value? scalar-base scalar-high scalar-low scalar-type?)
          (only (tr7-ada env) define-object! define-proc! define-type! lookup-type make-frame mirror-package! register-package-frame!)
          (only (tr7-ada numerics-elementary) flonum-negative-zero? make-imaginary-type make-imaginary-value math-cosh-value math-near? math-sinh-value to-flonum)
          )
  (begin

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

(define (imaginary-type-real-type type) (caddr type))

(define (imaginary-type-complex-type type) (cadddr type))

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
