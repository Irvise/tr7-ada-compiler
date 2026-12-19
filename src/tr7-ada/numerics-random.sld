;;; Numerics: random helpers.
(define-library (tr7-ada numerics-random)
  (export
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
    )
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada numerics-elementary) random-max-image-width random-modulus random-seed-limit)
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
))
