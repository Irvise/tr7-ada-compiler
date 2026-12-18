;;; Extension and delta aggregate evaluation plus fixed-point binary operation helpers.
(define-library (tr7-ada evaluator-expression-aggregates)
  (export box-expression?
          eval-delta-aggregate
          eval-extension-aggregate
          eval-fixed-binary
          fixed-scalar-type?
          set-evaluator-expression-aggregates-hooks!)
  (import (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (tr7-ada util)
          (tr7-ada state)
          (tr7-ada exact-numbers)
          (tr7-ada numeric-support)
          (tr7-ada values)
          (tr7-ada types)
          (tr7-ada env)
          (tr7-ada simple-packages)
          (tr7-ada numerics)
          (tr7-ada text-io)
          (tr7-ada utf-encoding)
          (tr7-ada strings)
          (tr7-ada formatting)
          (tr7-ada runtime-values)
          (tr7-ada representations)
          (tr7-ada attributes)
          (tr7-ada controlled)
          (tr7-ada unchecked)
          (tr7-ada tasking)
          (tr7-ada containers)
          (tr7-ada names)
          (tr7-ada package-runtime)
          (tr7-ada checks)
          (tr7-ada hooks)
          (tr7-ada evaluator-types)
          (tr7-ada evaluator-attributes)
          (tr7-ada evaluator-lvalues)
          (tr7-ada evaluator-defaults)
          (tr7-ada evaluator-operators)
          (tr7-ada evaluator-calls)
          (tr7-ada evaluator-statements)

          )
  (begin

(define *eval-expr-hook* (make-hook "evaluator-expression-aggregates eval-expr"))
(define (eval-expr expr env) (hook-invoke *eval-expr-hook* expr env))
(define *eval-expr-typed-hook* (make-hook "evaluator-expression-aggregates eval-expr-typed"))
(define (eval-expr-typed expr env expected) (hook-invoke *eval-expr-typed-hook* expr env expected))

(define (set-evaluator-expression-aggregates-hooks! eval-expr eval-expr-typed)
  (hook-set! *eval-expr-hook* eval-expr)
  (hook-set! *eval-expr-typed-hook* eval-expr-typed)
  #t)

(define (box-expression? value)
  (and (pair? value) (eq? (car value) 'box)))
(define (eval-extension-aggregate ancestor assocs type env)
  (let* ((fields (record-fields type))
         (cells (map (lambda (field)
                       (cons (car field)
                             (make-cell (cadr field) #t
                                        (if (>= (length field) 3)
                                            (field-default-value field)
                                            (default-value (cadr field))))))
                     fields))
         (used (make-vector (length fields) #f)))
    (let* ((ancestor-value
            (if (and (pair? ancestor) (eq? (car ancestor) 'name)
                     (lookup-type (cadr ancestor) env))
                (default-value (lookup-type (cadr ancestor) env))
                (eval-expr ancestor env)))
           (base-fields (and (record-value? ancestor-value)
                             (record-value-fields ancestor-value)))
           (base-type (and (record-value? ancestor-value)
                           (record-value-type ancestor-value)))
           (base-count
            (if (and (pair? base-type) (record-type? base-type)
                     (pair? (record-fields base-type)))
                (length (record-fields base-type))
                (if base-fields (length base-fields) 0))))
      (when base-fields
        (for-each
         (lambda (entry)
           (let loop ((fs fields) (i 0))
             (when (pair? fs)
               (if (eq? (caar fs) (car entry))
                   (begin
                     (location-set! (cdr (list-ref cells i))
                                    (copy-value (location-get (cdr entry))))
                     (vector-set! used i #t))
                   (loop (cdr fs) (+ i 1))))))
         base-fields))
      (let ((positional-extension 0))
      (for-each
       (lambda (assoc)
         (case (car assoc)
           ((pos)
            (let ((i (+ base-count positional-extension)))
              (when (>= i (length fields))
                (ada-internal-error "unknown extension component"))
              (set! positional-extension (+ positional-extension 1))
              (let* ((field (list-ref fields i))
                     (value (eval-expr-typed (cadr assoc) env
                                             (cadr field))))
                (unless (box-expression? value)
                  (location-set! (cdr (list-ref cells i)) value))
                (vector-set! used i #t))))
           ((named)
            (let ((name (cadr assoc)))
              (let loop ((fs fields) (i 0))
                (cond ((null? fs)
                       (ada-internal-error "unknown extension component"))
                      ((eq? (caar fs) name)
                       (let ((value (eval-expr-typed (caddr assoc) env
                                                     (cadr (car fs)))))
                         (unless (box-expression? value)
                           (location-set! (cdr (list-ref cells i)) value))
                         (vector-set! used i #t))
                       #t)
                      (else (loop (cdr fs) (+ i 1)))))))
           ((others)
            (let loop ((i 0))
              (when (< i (length fields))
                (unless (vector-ref used i)
                  (let ((value (eval-expr-typed (cadr assoc) env
                                                (cadr (list-ref fields i)))))
                    (unless (box-expression? value)
                      (location-set! (cdr (list-ref cells i)) value))))
                (loop (+ i 1)))))
           (else (ada-internal-error "invalid extension aggregate"))))
       assocs)
      (make-record-value type cells)))))
(define (delta-index-position value)
  (if (exact-integer-value? value)
      value
      (discrete-position value)))
(define (delta-value-offsets raw low env)
  (define (add-bounds bounds acc)
    (let ((lo (car bounds))
          (hi (cadr bounds)))
      (let loop ((p (delta-index-position lo)) (acc acc))
        (if (> p (delta-index-position hi))
            acc
            (loop (+ p 1) (cons (- p (delta-index-position low)) acc))))))
  (cond
    ((and (pair? raw) (eq? (car raw) 'range))
     (add-bounds (list (cadr raw) (caddr raw)) '()))
    ((and (pair? raw) (eq? (car raw) 'choices))
     (let loop ((cs (cadr raw)) (acc '()))
       (if (null? cs)
           acc
           (loop (cdr cs) (add-bounds (choice-bounds (car cs) env) acc)))))
    (else (add-bounds (list raw raw) '()))))
(define (delta-choice-offsets choice env low)
  (let ((raw
         (if (symbol? choice)
             (eval-expr (list 'name choice) env)
             (eval-expr choice env))))
    (delta-value-offsets raw low env)))
(define (eval-delta-aggregate base-expr assocs expected env)
  (let* ((base (eval-expr-typed base-expr env (if expected expected #f)))
         (result (copy-value base)))
    (cond
      ((record-value? result)
       (let* ((fields (record-value-fields result))
              (used (make-hash-table eq? hash-by-identity)))
         (for-each
          (lambda (assoc)
            (case (car assoc)
              ((named)
               (let ((name (cadr assoc)))
                 (if (not (symbol? name))
                     (ada-internal-error
                      "record delta aggregate requires component names"))
                 (let loop ((fs fields))
                   (cond
                     ((null? fs)
                      (ada-internal-error
                       (string-append "unknown record component "
                                      (symbol->string name))))
                     ((eq? (caar fs) name)
                      (let* ((cell (cdar fs))
                             (ftype (location-type cell))
                             (v (eval-expr-typed (caddr assoc) env ftype))
                             (v (coerce-record-assignment
                                 ftype
                                 (coerce-array-assignment ftype v env))))
                        (location-set!
                         cell
                         (require-type ftype v "delta aggregate component"))
                        (hash-table-set! used name #t)))
                     (else (loop (cdr fs)))))))
              ((choices)
               (for-each
                (lambda (choice)
                  (when (and (pair? choice) (eq? (car choice) 'name)
                             (symbol? (cadr choice)))
                    (let ((name (cadr choice)))
                      (let loop ((fs fields))
                        (cond
                          ((null? fs)
                           (ada-internal-error
                            (string-append "unknown record component "
                                           (symbol->string name))))
                          ((eq? (caar fs) name)
                           (let* ((cell (cdar fs))
                                  (ftype (location-type cell))
                                  (v (eval-expr-typed (caddr assoc) env ftype))
                                  (v (coerce-record-assignment
                                      ftype
                                      (coerce-array-assignment ftype v env))))
                             (location-set!
                              cell
                              (require-type ftype v
                                            "delta aggregate component"))
                             (hash-table-set! used name #t)))
                          (else (loop (cdr fs))))))))
                (cadr assoc)))
              ((others)
               (for-each
                (lambda (entry)
                  (unless (hash-table-ref/default used (car entry) #f)
                    (let* ((cell (cdr entry))
                           (ftype (location-type cell))
                           (v (eval-expr-typed (cadr assoc) env ftype))
                           (v (coerce-record-assignment
                               ftype
                               (coerce-array-assignment ftype v env))))
                      (location-set!
                       cell
                       (require-type ftype v "delta aggregate component")))))
                fields))
              (else
               (ada-internal-error
                "invalid association in record delta aggregate"))))
          assocs)
         result))
      ((or (array-value? result) (string? result))
       (let* ((text? (string? result))
              (dims (if text?
                        (list (list 'string
                                    (string-lower-bound result)
                                    (+ (string-lower-bound result)
                                       (string-length result) -1)))
                        (array-value-dims result)))
              (low (cadr (car dims)))
              (high (caddr (car dims)))
              (count (max 0 (+ (- (delta-index-position high)
                                  (delta-index-position low)) 1)))
              (used (make-vector count #f))
              (elem-type (if text?
                             (lookup-type 'character env)
                             (array-element-type
                              (array-value-type result))))
              (elements (if text?
                            result
                            (array-value-elems result))))
         (unless (= (length dims) 1)
           (ada-internal-error
            "delta aggregate for multidimensional arrays is not supported"))
         (define (check-offset offset context)
           (unless (and (exact-integer? offset) (>= offset 0)
                        (< offset count))
             (raise-constraint!
              (string-append "delta aggregate index out of range: "
                             context)))
           offset)
         (define (put-offset! offset expr)
           (let* ((idx (check-offset offset "component"))
                  (v (eval-expr-typed expr env elem-type)))
             (if text?
                 (let ((ch (require-type elem-type v
                                         "delta aggregate component")))
                   (if (not (char? ch))
                       (ada-internal-error
                        "string delta aggregate requires a character")
                       (string-set! elements idx ch)))
                 (vector-set! elements idx
                              (require-type elem-type v
                                            "delta aggregate component")))
             (vector-set! used idx #t)))
         (for-each
          (lambda (assoc)
            (case (car assoc)
              ((named)
               (let ((idx-val (eval-array-index-choice (cadr assoc) env)))
                 (for-each
                  (lambda (offset) (put-offset! offset (caddr assoc)))
                  (delta-value-offsets idx-val low env))))
              ((choices)
               (for-each
                (lambda (choice)
                  (for-each
                   (lambda (offset) (put-offset! offset (caddr assoc)))
                   (delta-choice-offsets choice env low)))
                (cadr assoc)))
              ((others)
               (let loop ((offset 0))
                 (when (< offset count)
                   (unless (vector-ref used offset)
                     (put-offset! offset (cadr assoc)))
                   (loop (+ offset 1)))))
              (else
               (ada-internal-error
                "invalid association in array delta aggregate"))))
          assocs)
         result))
      (else
       (ada-internal-error
        "delta aggregate requires an array, string or record value")))))
(define (fixed-scalar-type? type)
  (and (scalar-type? type)
       (eq? (scalar-base type) 'float)
       (scalar-delta type)))
(define (fixed-operand-value expr env type)
  (if (and (pair? expr)
           (eq? (car expr) 'binary)
           (memq (cadr expr) '(+ - * /))
           (fixed-scalar-type? type))
      (eval-expr-typed expr env type)
      (eval-expr expr env)))
(define (eval-fixed-binary op left-expr right-expr env type)
  (let ((left (fixed-operand-value left-expr env type))
        (right (fixed-operand-value right-expr env type)))
    (if (not (and (numeric-real? left) (numeric-real? right)))
        (ada-internal-error "fixed-point arithmetic requires numeric operands"))
    (let* ((lf (asan-flonum left))
           (rf (asan-flonum right))
           (result
            (case op
              ((+) (+ lf rf))
              ((-) (- lf rf))
              ((*) (* lf rf))
              ((/)
               (if (= rf 0.0)
                   (raise-constraint! "fixed-point division by zero")
                   (/ lf rf)))
              (else (ada-internal-error "unsupported fixed-point operator")))))
      (require-type type result "fixed-point arithmetic"))))

))
