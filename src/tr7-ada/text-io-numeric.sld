;;; Numeric Text_IO formatting helpers and package installer.
(define-library (tr7-ada text-io-numeric)
  (export fixed-type-aft-default
          fixed-type-fore-default
          format-fixed-render
          format-scientific-render
          install-numeric-io-package!
          numeric-target-value
          pad-output-zero
          parse-numeric-string-token
          positive-integer-digits
          render-floating-image
          scale-power10
          scientific-parts)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (only (tr7-ada util) ada-internal-error)
          (only (tr7-ada state) *data-error*)
          (only (tr7-ada numeric-support) asan-flonum)
          (only (tr7-ada values) builtin location-type make-cell type-tag)
          (only (tr7-ada types) decimal-aft pad-output-left scalar-base scalar-delta scalar-digits scalar-high scalar-low scalar-type?)
          (only (tr7-ada env) define-object! define-proc! lookup-type)
          (only (tr7-ada text-io-model) ada-parse-number text-io-new-line-args)
          )
  (begin

(define (positive-integer-digits n)
  (let loop ((value (exact (floor (abs n)))) (digits 1))
    (if (< value 10)
        digits
        (loop (quotient value 10) (+ digits 1)))))

(define (fixed-type-aft-default type)
  (or (and (scalar-type? type) (scalar-delta type)
           (decimal-aft (scalar-delta type)))
      0))

(define (fixed-type-fore-default type)
  (let* ((delta (and (scalar-type? type) (scalar-delta type)))
         (digits (and (scalar-type? type) (scalar-digits type)))
         (aft (fixed-type-aft-default type))
         (low (and (scalar-type? type) (scalar-low type)))
         (high (and (scalar-type? type) (scalar-high type))))
    (cond
      ((and (number? low) (number? high))
       (+ 1 (positive-integer-digits (max (abs low) (abs high)))))
      ((and digits (>= digits aft))
       (+ 1 (- digits aft)))
      (delta 2)
      (else 2))))

(define (pad-output-zero text width)
  (if (>= (string-length text) width)
      text
      (string-append (make-string (- width (string-length text)) #\0)
                     text)))

(define (scale-power10 value exponent)
  (if (>= exponent 0)
      (* value (expt 10 exponent))
      (/ value (expt 10 (- exponent)))))

(define (format-fixed-render value aft fore)
  (let* ((factor (expt 10 (max aft 0)))
         (scaled (exact (round (* (asan-flonum value) factor))))
         (negative? (< scaled 0))
         (abs-scaled (abs scaled))
         (int-part (quotient abs-scaled factor))
         (frac-part (remainder abs-scaled factor))
         (frac-string (pad-output-zero (number->string frac-part)
                                       (max aft 0)))
         (before (string-append (if negative? "-" "")
                                (number->string int-part)))
         (padded-before (pad-output-left before fore)))
    (if (> aft 0)
        (string-append padded-before "." frac-string)
        (string-append padded-before "."))))

(define (scientific-parts value aft)
  (let ((value (asan-flonum value)))
  (if (= value 0.0)
      (cons 0.0 0)
      (let* ((magnitude (abs value))
             (exponent
              (let loop ((e 0) (m magnitude))
                (cond
                  ((>= m 10.0) (loop (+ e 1) (/ m 10.0)))
                  ((< m 1.0) (loop (- e 1) (* m 10.0)))
                  (else e))))
             (mantissa (/ value
                          (scale-power10 1.0 exponent)))
             (factor (expt 10 (max aft 0)))
             (rounded (/ (round (* mantissa factor)) factor)))
        (cond
          ((>= (abs rounded) 10.0)
           (cons (/ rounded 10.0) (+ exponent 1)))
          ((and (not (= rounded 0.0)) (< (abs rounded) 1.0))
           (cons (* rounded 10.0) (- exponent 1)))
          (else (cons rounded exponent)))))))

(define (format-scientific-render value aft fore exp-field)
  (let* ((parts (scientific-parts value aft))
         (mantissa (car parts))
         (exponent (cdr parts))
         (digits (max 1 (- exp-field 1)))
         (exp-digits (pad-output-zero
                      (number->string (abs exponent)) digits))
         (sign (if (< exponent 0) "-" "+")))
    (string-append
     (format-fixed-render mantissa aft fore)
     "E" sign exp-digits)))

(define (render-floating-image value fore aft exp)
  (if (> exp 0)
      (format-scientific-render value aft fore exp)
      (format-fixed-render value aft fore)))

(define (numeric-target-value location value)
  (let ((type (location-type location)))
    (if (and (pair? type)
             (eq? (type-tag type) 'scalar)
             (eq? (scalar-base type) 'float))
        (inexact value)
        (if (exact? value) value (round value)))))

(define (parse-numeric-string-token string)
  (let* ((len (string-length string))
         (start (let loop ((i 0))
                  (cond
                    ((>= i len) i)
                    ((char-whitespace? (string-ref string i))
                     (loop (+ i 1)))
                    (else i)))))
    (if (>= start len)
        (cons #f start)
        (let* ((end (let loop ((i start))
                      (cond
                        ((>= i len) i)
                        ((char-whitespace? (string-ref string i)) i)
                        (else (loop (+ i 1))))))
               (token (substring string start end))
               (value (ada-parse-number token)))
          (if value
              (cons value end)
              (raise (list 'ada-exception *data-error*
                           "invalid numeric input")))))))

(define (install-numeric-io-package! suffix type frame env)
  (let* ((kind (case suffix
                 ((enumeration_io) 'enumeration)
                 ((integer_io) 'integer)
                 ((float_io) 'float)
                 ((fixed_io) 'fixed)
                 ((decimal_io) 'decimal)
                 ((modular_io) 'modular)
                 (else (ada-internal-error
                        "unknown numeric IO instance"))))
         (integer-type (lookup-type 'integer env))
         (data (list 'io kind type frame)))
    (case kind
      ((enumeration)
       (define-object! 'default_width
                       (make-cell integer-type #t 0) (list frame)))
      ((integer modular)
       (define-object! 'default_width
                       (make-cell integer-type #t 11) (list frame))
       (define-object! 'default_base
                       (make-cell integer-type #t 10) (list frame)))
      ((float)
       (let ((digits (or (scalar-digits type) 6)))
         (define-object! 'default_fore
                         (make-cell integer-type #t 2) (list frame))
         (define-object! 'default_aft
                         (make-cell integer-type #t (max 0 (- digits 1)))
                         (list frame))
         (define-object! 'default_exp
                         (make-cell integer-type #t 3) (list frame))))
      (else
       (define-object! 'default_fore
                       (make-cell integer-type #t
                                  (fixed-type-fore-default type))
                       (list frame))
       (define-object! 'default_aft
                       (make-cell integer-type #t
                                  (fixed-type-aft-default type))
                       (list frame))
       (define-object! 'default_exp
                       (make-cell integer-type #t 0) (list frame))))
    (define-proc!
     'put
     (builtin (string-append (symbol->string suffix) ".put")
              (lambda (args) #f)
              data)
     (list frame))
    (define-proc!
     'get
     (builtin (string-append (symbol->string suffix) ".get")
              (lambda (args) #f)
              data)
     (list frame))
    (define-proc!
     'new_line
     (builtin "text_io_child.new_line"
              (lambda (args) (text-io-new-line-args args)))
     (list frame))))

))
