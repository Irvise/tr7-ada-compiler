;;; Semantic analysis and interpreter for the tr7-ada Ada 2022 compiler.
;;;
;;; Values are Scheme values where possible:
;;;   Integer -> exact integer        Float -> inexact real
;;;   Boolean -> #t/#f                Character -> Scheme char
;;;   String  -> Scheme string        Enumeration -> #(enum type index)
;;;   Array   -> #(array type low high elems)
;;;   Record  -> #(record type ((field . location) ...))
;;;
;;; Every object binding is a *location* (#(loc type mutable? get set)), so
;;; variables, record components and array elements share one assignment
;;; mechanism and out/in-out parameters can alias caller locations.

(define-library (tr7-ada interpreter)
  (export interpret-units set-trace! call-stack)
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
          (tr7-ada evaluator-attributes)
          (tr7-ada evaluator-lvalues)
          (tr7-ada evaluator-types)
          (tr7-ada evaluator-defaults)
          (tr7-ada evaluator-operators)
          (tr7-ada evaluator-calls)
          (tr7-ada evaluator-statements)
          (tr7-ada evaluator-expressions)
          (tr7-ada evaluator-declarations))
  (begin

;; ---------------------------------------------------------------------------
;;; Small helpers
;; ---------------------------------------------------------------------------


(define (box-value? value)
  (and (pair? value)
       (eq? (car value) 'box)
       (null? (cdr value))))

(define (set-trace! value) (set! *trace?* value))
(define (call-stack) *call-stack*)


(define (trace-line label name depth)
  (display (make-string (* 2 depth) #\space))
  (display label)
  (display " ")
  (display name)
  (newline))

;; ---------------------------------------------------------------------------
;;; Random number generator values

(define (resolve-discrete-random-actual actuals env)
  (let ((actual (let loop ((as actuals) (fallback #f))
                  (cond
                    ((null? as) fallback)
                    ((and (pair? (car as))
                          (eq? (car (car as)) 'generic-actual)
                          (eq? (cadr (car as)) 'result_subtype))
                     (car as))
                    ((and (pair? (car as))
                          (eq? (car (car as)) 'generic-actual))
                     (car as))
                    ((not fallback)
                     (loop (cdr as) (car as)))
                    (else (loop (cdr as) fallback))))))
    (or (cond
         ((not actual) #f)
         ((eq? (car actual) 'generic-actual)
          (let* ((expr (caddr actual))
                 (name (cond
                         ((and (pair? expr) (eq? (car expr) 'name))
                          (cadr expr))
                         ((and (pair? expr)
                               (memq (car expr) '(name select)))
                          (dotted-name expr))
                         (else #f))))
            (and name (lookup-type name env))))
         (else (resolve-type-spec actual env)))
        (ada-internal-error
         "Discrete_Random needs a discrete type actual"))))


(define (ast-mentions-symbols? expr names)
  (cond ((symbol? expr) (and (memq expr names) #t))
        ((pair? expr)
         (or (ast-mentions-symbols? (car expr) names)
             (ast-mentions-symbols? (cdr expr) names)))
        (else #f)))

(define (preelaborate-protected-components components discriminants env)
  (let ((names (map car discriminants)))
    (let loop ((decls components) (acc '()))
      (cond
        ((null? decls) (reverse acc))
        ((eq? (car (car decls)) 'object-decl)
         (let* ((decl (car decls))
                (obj-names (cadr decl))
                (constant (caddr decl))
                (spec (cadddr decl))
                (init (car (cddddr decl))))
           (if (and spec
                    (not (ast-mentions-symbols? spec names))
                    (not (ast-mentions-symbols? init names)))
               (let ((type (resolve-type-spec spec env)))
                 (let loop-names ((ns obj-names) (acc acc))
                   (if (null? ns)
                       (loop (cdr decls) acc)
                       (let ((value
                              (if (and constant (not init))
                                  #f
                                  (eval-object-init init type env (car ns)))))
                         (loop-names (cdr ns)
                                     (cons (list (car ns) type constant value)
                                           acc))))))
               (loop (cdr decls) acc))))
        (else (loop (cdr decls) acc))))))

(define (install-protected-template-component! entry env)
  (let ((name (car entry))
        (type (cadr entry))
        (constant (caddr entry))
        (value (cadddr entry)))
    (define-object! name
                    (make-cell type (not constant) (copy-value value))
                    env)))

(define (make-protected-object type)
  (let* ((frame (make-frame))
         (env (cons frame (protected-type-env type)))
         (bindings (protected-type-bindings type))
         (template (protected-type-template type)))
    (for-each
     (lambda (disc)
       (let* ((name (car disc))
              (spec (cadr disc))
              (default (caddr disc))
              (dtype (resolve-type-spec spec env))
              (binding (assoc name bindings))
              (value (if binding
                         (cdr binding)
                         (if default
                             (eval-expr-typed default env dtype)
                             (default-value dtype)))))
         (define-object! name (make-cell dtype #f value) env)))
     (protected-type-discriminants type))
    (for-each
     (lambda (decl)
       (if (and (eq? (car decl) 'object-decl)
                (let ((names (cadr decl)))
                  (and (pair? names)
                       (let loop ((ns names))
                         (cond ((null? ns) #t)
                               ((assoc (car ns) template)
                                (loop (cdr ns)))
                               (else #f))))))
           (for-each
            (lambda (name)
              (install-protected-template-component!
               (assoc name template) env))
            (cadr decl))
           (exec-declaration decl env)))
     (protected-type-components type))
    (make-protected-value type frame)))

(define (specialize-protected-type-with-constraints base constraints env)
  (let* ((discs (protected-type-discriminants base))
         (values (map (lambda (c) (eval-expr c env)) constraints)))
    (if (> (length values) (length discs))
        (ada-internal-error "too many protected discriminant constraints"))
    (make-protected-type
     (type-name base)
     discs
     (protected-type-ops base)
     (protected-type-components base)
     (protected-type-env base)
     (map cons (map car discs) values)
     (protected-type-template base))))

(define (extend-env env)
  (cons (make-frame) env))

(define (record-variant-fields variants disc-name disc-value env)
  (if (not variants)
      '()
      (let* ((alts (cadr variants))
             (chosen
              (let loop ((rest alts))
                (cond ((null? rest) '())
                      ((let choice-loop ((cs (caar rest)))
                         (cond ((null? cs) #t)
                               ((eq? (caar cs) 'others-choice) #t)
                               ((eq? (caar cs) 'range-choice)
                                (and (number-value? disc-value)
                                     (>= disc-value
                                         (eval-expr (car (cdar cs)) env))
                                     (<= disc-value
                                         (eval-expr (car (cddr (car cs))) env))))
                               (else
                                (value-equal?
                                 (eval-expr (car (cdar cs)) env)
                                 disc-value))))
                       (cdar rest))
                      (else (loop (cdr rest)))))))
        chosen)))

(define (resolve-record-field field env)
  (let* ((spec (cadr field))
         (type (if (and (pair? spec)
                        (memq (car spec)
                              '(scalar enum array record string access
                                      task-type protected-type class-wide
                                      tag-type)))
                   spec
                   (resolve-type-spec spec env)))
         (default
          (if (and (>= (length field) 3) (caddr field))
              (let ((spec (caddr field)))
                (if (and (vector? spec)
                         (eq? (vector-ref spec 0) 'field-default))
                    spec
                    (make-field-default spec env type)))
              (make-field-default #f env type))))
    (list (car field) type default)))

(define (concrete-record-fields type env)
  ;; Assumes discriminant names are already bound in env. Returns resolved
  ;; components in declaration order.
  (let* ((env (record-env-with-declaration type env))
         (fixed (map (lambda (field) (resolve-record-field field env))
                     (record-fields type)))
         (variants (record-variants type))
         (variant-fields
          (if variants
              (let* ((dname (car variants))
                     (loc (lookup-object dname env))
                     (dvalue (if loc (location-get loc) #f)))
                (map (lambda (field) (resolve-record-field field env))
                     (record-variant-fields variants dname dvalue env)))
              '())))
    (append fixed variant-fields)))

;; ---------------------------------------------------------------------------
;;; Constructors / images
;; ---------------------------------------------------------------------------

(define (make-builtins) '())

;; ---------------------------------------------------------------------------
;;; Global environment
;; ---------------------------------------------------------------------------

(define (execute-math-builtin proc args env)
  (let* ((op (cadr (builtin-data proc)))
         (entries (evaluate-raw-args args env)))
    (case op
      ((sqrt)
       (math-sqrt-value (math-param entries 'x 0 #f)))
      ((log) (math-log-value entries))
      ((exp)
       (math-exp-value (math-param entries 'x 0 #f)))
      ((**)
       (math-pow (math-num (math-param entries 'left 0 #f) "**")
                 (math-num (math-param entries 'right 1 #f) "**")))
      ((sin) (math-sin-value entries))
      ((cos) (math-cos-value entries))
      ((tan) (math-tan-value entries))
      ((cot) (math-cot-value entries))
      ((arcsin) (math-arcsin-value entries))
      ((arccos) (math-arccos-value entries))
      ((arctan) (math-arctan-value entries))
      ((arccot) (math-arccot-value entries))
      ((sinh)
       (math-sinh-value (math-param entries 'x 0 #f)))
      ((cosh)
       (math-cosh-value (math-param entries 'x 0 #f)))
      ((tanh)
       (math-tanh-value (math-param entries 'x 0 #f)))
      ((coth)
       (math-coth-value (math-param entries 'x 0 #f)))
      ((arcsinh)
       (math-arcsinh-value (math-param entries 'x 0 #f)))
      ((arccosh)
       (math-arccosh-value (math-param entries 'x 0 #f)))
      ((arctanh)
       (math-arctanh-value (math-param entries 'x 0 #f)))
      ((arccoth)
       (math-arccoth-value (math-param entries 'x 0 #f)))
      (else (ada-internal-error "unknown elementary function")))))

(define (resolve-generic-float-actual actuals env)
  (let ((actual (let loop ((as actuals) (fallback #f))
                  (cond
                    ((null? as) fallback)
                    ((and (pair? (car as))
                          (eq? (car (car as)) 'generic-actual)
                          (eq? (cadr (car as)) 'float_type))
                     (car as))
                    ((and (pair? (car as))
                          (eq? (car (car as)) 'generic-actual))
                     (car as))
                    ((not fallback) (loop (cdr as) (car as)))
                    (else (loop (cdr as) fallback))))))
    (or (cond
         ((not actual) #f)
         ((eq? (car actual) 'generic-actual)
          (let* ((expr (caddr actual))
                 (name (cond
                         ((and (pair? expr) (eq? (car expr) 'name))
                          (cadr expr))
                         ((and (pair? expr)
                               (memq (car expr) '(name select)))
                          (dotted-name expr))
                         (else #f))))
            (and name (lookup-type name env))))
         (else (resolve-type-spec actual env)))
        (ada-internal-error
         "Generic_Elementary_Functions needs a floating type actual"))))

(define (install-generic-elementary-functions-package! name result-type
                                                        frame env)
  (define-type! 'float_type result-type (list frame))
  (install-elementary-functions-instance! name frame env)
  (register-package-frame! name frame)
  (mirror-package! name frame env))

(define (execute-complex-builtin proc args env)
  (let* ((data (builtin-data proc))
         (op (cadr data))
         (complex-type (caddr data))
         (imaginary-type (cadddr data))
         (entries (evaluate-raw-args args env)))
    (case op
      ((re)
       (complex-re (math-param entries 'x 0 #f)))
      ((im)
       (complex-im (math-param entries 'x 0 #f)))
      ((set_re)
       (let* ((target-location
               (eval-lvalue (assoc-arg-expr args 'x 0) env))
              (current (location-get target-location))
              (new-re (complex-real-value
                       (eval-expr (assoc-arg-expr args 're 1) env)
                       "Set_Re")))
         (if (not (complex-value? current))
             (ada-internal-error "Set_Re needs a Complex target"))
         (let ((z (complex-pair current)))
           (location-set!
            target-location
            (make-complex-value (complex-value-type current)
                                new-re (cdr z))))
         #f))
      ((set_im)
       (let* ((target-location
               (eval-lvalue (assoc-arg-expr args 'x 0) env))
              (current (location-get target-location))
              (new-im (complex-real-value
                       (eval-expr (assoc-arg-expr args 'im 1) env)
                       "Set_Im")))
         (cond
           ((complex-value? current)
            (let ((z (complex-pair current)))
              (location-set!
               target-location
               (make-complex-value (complex-value-type current)
                                   (car z) new-im))))
           ((imaginary-value? current)
            (location-set!
             target-location
             (make-imaginary-value (imaginary-value-type current)
                                   new-im)))
           (else (ada-internal-error "Set_Im needs a Complex or Imaginary target")))
         #f))
      ((compose_from_cartesian)
       (let* ((re-entry (complex-raw-entry entries 're 0))
              (im-entry (complex-raw-entry entries 'im 1)))
         (cond
           ((and re-entry im-entry)
            (let ((re (cdr re-entry)) (im (cdr im-entry)))
              (make-complex-value
               complex-type
               (if (numeric-real? re) (asan-flonum re) (complex-re re))
               (if (numeric-real? im) (asan-flonum im) (complex-im im)))))
           (re-entry
            (let ((v (cdr re-entry)))
              (if (imaginary-value? v)
                  (make-complex-value complex-type 0.0
                                      (imaginary-value-coefficient v))
                  (make-complex-value complex-type
                                      (complex-real-value
                                       v "Compose_From_Cartesian")
                                      0.0))))
           (im-entry
            (let ((v (cdr im-entry)))
              (make-complex-value
               complex-type 0.0
               (if (imaginary-value? v)
                   (imaginary-value-coefficient v)
                   (complex-real-value v "Compose_From_Cartesian")))))
           (else
            (ada-internal-error
             "Compose_From_Cartesian needs Re and/or Im")))))
      ((modulus)
       (complex-modulus-of (math-param entries 'x 0 #f)))
      ((abs)
       (let ((value (math-param entries 'right 0 #f)))
         (if (or (complex-value? value) (imaginary-value? value)
                 (numeric-real? value))
             (complex-modulus-of value)
             (ada-internal-error "abs requires a complex value"))))
      ((argument)
       (let* ((x (math-param entries 'x 0 #f))
              (cycle-entry (complex-raw-entry entries 'cycle 1))
              (angle (complex-argument-pair (complex-pair x))))
         (if cycle-entry
             (let ((cycle (complex-real-value (cdr cycle-entry) "Argument")))
               (if (<= cycle 0.0)
                   (raise-argument-error! "Argument Cycle must be positive")
                   (* angle (/ cycle math-two-pi))))
             angle)))
      ((compose_from_polar)
       (let* ((modulus (complex-real-value
                        (math-param entries 'modulus 0 #f)
                        "Compose_From_Polar"))
              (argument (complex-real-value
                         (math-param entries 'argument 1 #f)
                         "Compose_From_Polar"))
              (cycle-entry (complex-raw-entry entries 'cycle 2)))
         (cond
           ((= modulus 0.0)
            (make-complex-value complex-type 0.0 0.0))
           ((not cycle-entry)
            (make-complex-value complex-type
                                (* modulus (cos argument))
                                (* modulus (sin argument))))
           (else
            (let ((cycle (complex-real-value (cdr cycle-entry)
                                             "Compose_From_Polar")))
              (if (<= cycle 0.0)
                  (raise-argument-error!
                   "Compose_From_Polar Cycle must be positive")
                  (cond
                    ((= argument 0.0)
                     (make-complex-value complex-type modulus 0.0))
                    ((= argument (/ cycle 4.0))
                     (make-complex-value complex-type 0.0 modulus))
                    ((= argument (/ cycle 2.0))
                     (make-complex-value complex-type (- modulus) 0.0))
                    ((= argument (* 3.0 (/ cycle 4.0)))
                     (make-complex-value complex-type 0.0 (- modulus)))
                    (else
                     (let ((angle (/ (* math-two-pi argument) cycle)))
                       (make-complex-value
                        complex-type
                        (* modulus (cos angle))
                        (* modulus (sin angle))))))))))))
      ((conjugate)
       (complex-conjugate-value (math-param entries 'x 0 #f)))
      ((+ -)
       (if (= (length args) 1)
           (complex-unary-op op (math-param entries 'right 0 #f))
           (complex-binary-op op
                              (math-param entries 'left 0 #f)
                              (math-param entries 'right 1 #f))))
      ((* / ** < <= > >=)
       (complex-binary-op op
                          (math-param entries 'left 0 #f)
                          (math-param entries 'right 1 #f)))
      (else (ada-internal-error "unknown complex types operation")))))

(define (execute-complex-math-builtin proc args env)
  (let* ((data (builtin-data proc))
         (op (cadr data))
         (default-complex-type (caddr data))
         (entries (evaluate-raw-args args env)))
    (case op
      ((**)
       (let* ((left (math-param entries 'left 0 #f))
              (right (math-param entries 'right 1 #f))
              (ctype (complex-result-type left right))
              (ctype (or ctype default-complex-type))
              (lp (complex-pair left))
              (rp (complex-pair right))
              (z (cp-pow lp rp)))
         (make-complex-value ctype (car z) (cdr z))))
      (else
       (complex-math-value op (math-param entries 'x 0 #f)
                           default-complex-type)))))

(define (actual-package-name actuals env)
  (let ((actual (if (pair? actuals) (car actuals) #f)))
    (cond
      ((not actual) #f)
      ((eq? (car actual) 'type-ref) (cadr actual))
      ((eq? (car actual) 'generic-actual)
       (let ((expr (caddr actual)))
         (cond ((and (pair? expr) (eq? (car expr) 'name)) (cadr expr))
               ((and (pair? expr) (eq? (car expr) 'select))
                (dotted-name expr))
               (else #f))))
      (else #f))))

(define (container-comparator-symbol expr)
  (cond ((and (pair? expr) (eq? (car expr) 'string))
         (string->symbol (cadr expr)))
        ((and (pair? expr) (eq? (car expr) 'name)) (cadr expr))
        (else '<)))

(define (generic-actual-function-procedure spec env)
  (and spec
       (let* ((expr (generic-actual-expression spec))
              (name (cond ((and (pair? expr) (eq? (car expr) 'name))
                           (cadr expr))
                          ((and (pair? expr) (eq? (car expr) 'select))
                           (dotted-name expr))
                          (else #f))))
         (and name
              (let ((proc (lookup-proc name env)))
                (cond ((procedure-value? proc) proc)
                      ((overload-set? proc)
                       (and (pair? (overload-set-procs proc))
                            (car (overload-set-procs proc))))
                      (else #f)))))))

(define (container-function-value-closure proc key-type env)
  (lambda (a b)
    (eval-procedure-call
     proc
     (list (list 'pos (list 'pref-location (make-cell key-type #f a)))
           (list 'pos (list 'pref-location (make-cell key-type #f b))))
     env)))

(define (container-hash-function-closure proc key-type env)
  (lambda (value)
    (eval-procedure-call
     proc
     (list (list 'pos (list 'pref-location (make-cell key-type #f value))))
     env)))

(define (queue-actual-package-name spec)
  (and spec
       (let ((expr (generic-actual-expression spec)))
         (cond ((and (pair? expr) (eq? (car expr) 'name)) (cadr expr))
               ((and (pair? expr) (eq? (car expr) 'select))
                (dotted-name expr))
               ((symbol? spec) spec)
               (else #f)))))

(define (call-container-procedure-on-location proc location env)
  (eval-procedure-call
   proc (list (list 'pos (list 'pref-location location))) env))

(define (call-container-procedure-on-key-element proc key-location element-location env)
  (eval-procedure-call
   proc (list (list 'pos (list 'pref-location key-location))
              (list 'pos (list 'pref-location element-location)))
   env))

(define (container-current-task-hook) *current-task*)

(define (make-global-environment)
  (set-container-hooks! eval-expr eval-lvalue default-value
                        call-container-procedure-on-location
                        call-container-procedure-on-key-element
                        eval-expr-typed
                        container-current-task-hook)
  (set! *predefined-exceptions* '())
  (let ((env (list (make-frame))))
    (define-type! 'integer
                 (make-scalar-type 'integer 'integer min-integer max-integer) env)
    (define-type! 'natural
                 (make-scalar-type 'natural 'integer 0 max-integer) env)
    (define-type! 'positive
                 (make-scalar-type 'positive 'integer 1 max-integer) env)
    (define-type! 'short_integer
                 (make-scalar-type 'short_integer 'integer -32768 32767) env)
    (define-type! 'long_integer
                 (make-scalar-type 'long_integer 'integer
                                   -2305843009213693951
                                   2305843009213693951) env)
    (define-type! 'float (make-scalar-float-type 'float #f #f 6) env)
    (define-type! 'short_float
                 (make-scalar-float-type 'short_float #f #f 6) env)
    (define-type! 'long_float
                 (make-scalar-float-type 'long_float #f #f 15) env)
    (define-type! 'long_long_float
                 (make-scalar-float-type 'long_long_float #f #f 15) env)
    (define-type! 'duration (make-scalar-type 'duration 'float -1.0e9 1.0e9) env)
    (define-type! 'boolean (make-scalar-type 'boolean 'boolean #f #t) env)
    (define-type! 'character
                 (make-scalar-type 'character 'character
                                   (integer->char 0) (integer->char 255)) env)
    (define-type! 'string (make-string-type 'string 1 #f) env)
    (let* ((finalization-frame (make-frame))
           (fenv (list finalization-frame)))
      (mark-tagged-type! 'controlled #f)
      (mark-tagged-type! 'limited_controlled #f)
      (define-type! 'controlled (make-record-type 'controlled '()) fenv)
      (define-type! 'limited_controlled
                    (make-record-type 'limited_controlled '()) fenv)
      (register-package-frame! 'ada.finalization finalization-frame)
      (mirror-package! 'ada.finalization finalization-frame env))
    (install-calendar-package! env)
    (install-calendar-formatting-package! env)
    (install-calendar-time-zones-package! env)
    (install-calendar-arithmetic-package! env)
    (install-real-time-package! env)
    (install-synchronous-task-control-package! env)
    (install-dynamic-priorities-package! env)
    (install-tags-package! env)
    (install-exceptions-package! env)
    ;; Ada.Assertions is installed after the predefined exception objects
    ;; are created below.
    (install-task-identification-package! env)
    (install-strings-package! env)
    (install-unbounded-package! env)
    (install-editing-package! env)
    (install-text-io-package! env)
    (install-unbounded-io-package! env)
    (install-wide-text-io-package! env)
    (install-text-io-child-packages! env)
    (install-wide-strings-package! env)
    (install-wide-wide-package! env)
    (install-utf-encoding-package! env)
    (install-characters-handling! env)
    (install-numerics-package! env)
    (install-elementary-functions-package! env)
    (install-predefined-complex-packages! env)
    (install-float-random-package! env)
    (let ((address-type (make-scalar-type 'address 'integer 0 2305843009213693951))
          (integer-type (lookup-type 'integer env))
          (frame (make-frame)))
      (define-type! 'address address-type env)
      (define-object! 'null_address
                      (make-cell address-type #f 0) env)
      (define-type! 'address address-type (list frame))
      (define-object! 'null_address
                      (make-cell address-type #f 0) (list frame))
      (define-object! 'min_int
                      (make-cell integer-type #f min-integer) (list frame))
      (define-object! 'max_int
                      (make-cell integer-type #f max-integer) (list frame))
      (define-object! 'storage_unit
                      (make-cell integer-type #f 8) (list frame))
      (define-object! 'word_size
                      (make-cell integer-type #f 64) (list frame))
      (define-object! 'max_binary_modulus
                      (make-cell integer-type #f 4294967296) (list frame))
      (define-object! 'max_nonbinary_modulus
                      (make-cell integer-type #f 4294967295) (list frame))
      (define-object! 'max_digits
                      (make-cell integer-type #f 18) (list frame))
      (define-object! 'max_mantissa
                      (make-cell integer-type #f 127) (list frame))
      (define-object! 'fine_delta
                      (make-cell (lookup-type 'float env) #f 1.0e-6)
                      (list frame))
      (define-object! 'tick
                      (make-cell (lookup-type 'duration env) #f 0.001)
                      (list frame))
      (let ((priority-type
             (make-scalar-type 'system.priority 'integer 0 30))
            (interrupt-priority-type
             (make-scalar-type 'system.interrupt_priority 'integer 31 31)))
        (define-type! 'priority priority-type (list frame))
        (define-type! 'interrupt_priority interrupt-priority-type (list frame))
        (define-object! 'default_priority
                        (make-cell priority-type #f 15) (list frame)))
      (register-package-frame! 'system frame)
      (mirror-package! 'system frame env))
    (install-extra-modular-packages! env)
    (let ((builtins (make-builtins)))
      (for-each
       (lambda (entry) (define-proc! (car entry) (cdr entry) env))
       builtins)
      ;; Unqualified names after "use Ada.Text_IO".
      (define-proc! 'put_line
                   (lookup-proc 'ada.text_io.put_line env) env)
      (define-proc! 'put (lookup-proc 'ada.text_io.put env) env)
      (define-proc! 'new_line
                   (lookup-proc 'ada.text_io.new_line env) env))
    ;; Boolean literals (Ada enumeration literals, not keywords).
    (define-object! 'false (make-cell (lookup-type 'boolean env) #f #f) env)
    (define-object! 'true (make-cell (lookup-type 'boolean env) #f #t) env)
    (for-each
     (lambda (name)
       (let ((object (make-exception-object name))
             (text-frame (find-package-frame 'ada.text_io)))
         (set! *predefined-exceptions*
               (cons (cons name object) *predefined-exceptions*))
         (define-object! name (make-cell #f #f object) env)
         (when (and text-frame
                    (memq name '(status_error mode_error name_error use_error
                                 device_error end_error data_error
                                 layout_error)))
           (define-object! name (make-cell #f #f object)
                           (list text-frame)))))
     '(constraint_error program_error storage_error tasking_error
       assertion_error capacity_error
       status_error mode_error name_error use_error device_error end_error
       data_error layout_error))
    (define-object! 'ada.containers.capacity_error
                    (make-cell #f #f (predefined-exception 'capacity_error))
                    env)
    (let ((cframe (find-package-frame 'ada.containers)))
      (when cframe
        (define-object! 'capacity_error
                        (make-cell #f #f
                                   (predefined-exception 'capacity_error))
                        (list cframe))))
    (install-assertions-package! env)
    (install-directories-package! env)
    (install-command-line-package! env)
    (install-environment-variables-package! env)
    (let ((text-frame (find-package-frame 'ada.text_io)))
      (when text-frame
        (mirror-package! 'ada.text_io text-frame env)
        (mirror-package! 'text_io text-frame env)))
    (set! *layout-error* (predefined-exception 'layout_error))
    (set! *data-error* (predefined-exception 'data_error))
    (define-object! 'ada.text_io.layout_error
                    (make-cell #f #f (predefined-exception 'layout_error))
                    env)
    env))

;; ---------------------------------------------------------------------------
;;; Numeric and text I/O handlers
;; ---------------------------------------------------------------------------


(define (numeric-get-target-value proc item-location value)
  (let* ((data (and proc (builtin-data proc)))
         (kind (and (pair? data) (cadr data)))
         (type (location-type item-location)))
    (if (and (eq? kind 'modular)
             (scalar-type? type)
             (or (not (exact-integer-value? value))
                 (and (scalar-low type)
                      (< value (scalar-low type)))
                 (and (scalar-high type)
                      (> value (scalar-high type)))))
        (raise (list 'ada-exception *data-error*
                     "modular input outside base range"))
        (numeric-target-value item-location value))))

(define (execute-numeric-get proc args env)
  (let* ((raw-first (and (pair? args)
                         (assoc-value-expr (car args))))
         (first-value (and raw-first (eval-expr raw-first env)))
         (explicit-file?
          (and first-value (text-file? first-value)))
         (explicit-source?
          (and first-value (string? first-value)))
         (item-expr
          (assoc-arg-expr args 'item
                          (cond (explicit-file? 1)
                                (explicit-source? 1)
                                (else 0))))
         (item-location (eval-lvalue item-expr env)))
    (cond
      (explicit-source?
       (let* ((last-expr (assoc-arg-expr args 'last 2))
              (parsed (parse-numeric-string-token first-value))
              (value (car parsed))
              (end-index (cdr parsed))
              (lower (string-lower-bound first-value)))
         (when value
           (location-set! item-location
                          (numeric-get-target-value proc item-location value)))
         (when last-expr
           (let ((last-location (eval-lvalue last-expr env)))
             (location-set!
              last-location
              (if value (+ lower (- end-index 1))
                  (- lower 1)))))
         #f))
      (else
       (let* ((file (if explicit-file? first-value
                        *current-input-file*))
              (value (text-input-number file)))
         (when value
           (location-set! item-location
                          (numeric-get-target-value proc item-location value)))
         #f)))))

(define (execute-numeric-put proc args env)
  (let* ((data (builtin-data proc))
         (kind (cadr data))
         (type (caddr data))
         (frame (list-ref data 3))
         (entries (evaluate-raw-args args env))
         (named-to (find-raw-entry entries 'to))
         (named-file (find-raw-entry entries 'file))
         (pos0 (find-raw-entry entries 0))
         (to-entry (cond (named-to named-to)
                         ((and pos0 (string? (cdr pos0))) pos0)
                         (else #f)))
         (file-entry (cond (named-file named-file)
                           ((and pos0 (text-file? (cdr pos0))) pos0)
                           (else #f)))
         (item-position (if (or to-entry file-entry) 1 0))
         (item-entry (or (find-raw-entry entries 'item)
                         (find-raw-entry entries item-position)))
         (param-base (+ item-position 1)))
    (if (not item-entry)
        (ada-internal-error "numeric Put needs an item"))
    (let* ((item (cdr item-entry))
           (to-mode (and to-entry #t))
           (target (cond (to-entry (cdr to-entry))
                         (file-entry (cdr file-entry))
                         (else #f)))
           (image
            (case kind
              ((integer modular)
               (let* ((width (if to-mode
                                 (string-length (cdr to-entry))
                                 (numeric-param
                                  entries 'width param-base
                                  (io-frame-default frame 'default_width 11))))
                      (base (numeric-param
                             entries 'base (+ param-base 1)
                             (io-frame-default frame 'default_base 10)))
                      (text (ada-integer-base-image item base)))
                 (if to-mode (pad-output-left text width)
                     (pad-output-left text width))))
              ((enumeration)
               (let* ((width (numeric-param
                              entries 'width param-base
                              (io-frame-default frame 'default_width 0)))
                      (text (ada-image item type)))
                 (pad-output-left text width)))
              (else
               (let* ((fore
                       (numeric-param
                        entries 'fore param-base
                        (if to-mode 1
                            (io-frame-default frame 'default_fore 2))))
                      (aft
                       (numeric-param
                        entries 'aft (+ param-base 1)
                        (io-frame-default frame 'default_aft 6)))
                      (exp
                       (numeric-param
                        entries 'exp (+ param-base 2)
                        (io-frame-default frame 'default_exp 0))))
                 (render-floating-image item fore aft exp))))))
      (if to-mode
          (write-put-target! target image)
          (write-put-target! target image)))))

(define (execute-wide-text-get args env)
  (let* ((raw-first (and (pair? args) (assoc-value-expr (car args))))
         (first-value (and raw-first (eval-expr raw-first env)))
         (explicit-file? (and first-value (text-file? first-value)))
         (file (if explicit-file? first-value *current-input-file*))
         (target-expr (if explicit-file?
                          (and (pair? (cdr args))
                               (assoc-value-expr (cadr args)))
                          raw-first))
         (location (eval-lvalue target-expr env))
         (target (location-get location)))
    (if (string? target)
        (let loop ((i 0))
          (when (< i (string-length target))
            (let ((ch (text-file-input-char file)))
              (if ch
                  (begin (string-set! target i ch) (loop (+ i 1)))
                  (raise (list 'ada-exception
                               (predefined-exception 'end_error)
                               "Wide_Text_IO.Get: end of file"))))))
        (let ((ch (text-file-input-char file)))
          (if ch
              (location-set! location ch)
              (raise (list 'ada-exception
                           (predefined-exception 'end_error)
                           "Wide_Text_IO.Get: end of file")))))
    (text-file-sync-position! file)
    #f))

(define (text-io-arg-positional-expressions args)
  (let loop ((as args) (acc '()))
    (cond ((null? as) (reverse acc))
          ((eq? (caar as) 'pos)
           (loop (cdr as) (cons (cadr (car as)) acc)))
          (else (loop (cdr as) acc)))))

(define (text-io-expression-type-name expr env)
  (let ((type (guard (e (#t #f))
                (infer-expression-type expr env))))
    (and (pair? type) (type-name type))))

(define (text-io-single-file-expression? expr env)
  (let ((name (text-io-expression-type-name expr env)))
    (or (memq name '(ada.text_io.file_type file_type text_io.file_type))
        (let ((value (guard (e (#t #f)) (eval-expr expr env))))
          (text-file? value)))))

(define (text-io-make-line-value data line)
  (let ((kind (cadr data)))
    (if (eq? kind 'unbounded)
        (make-unbounded (string-copy line))
        (let* ((max (caddr data))
               (type (cadddr data)))
          (when (> (string-length line) max)
            (raise (list 'ada-exception
                         *strings-length-error*
                         "Get_Line: bounded string overflow")))
          (make-bounded-value max (string-copy line))))))

(define (execute-text-io-get-line proc args env)
  (let* ((data (builtin-data proc))
         (named-file (calendar-split-named-arg-expr args 'file))
         (named-item (calendar-split-named-arg-expr args 'item))
         (positional (text-io-arg-positional-expressions args))
         (count (length positional))
         (file-expr #f)
         (item-expr #f))
    (cond
      ((>= count 2)
       (set! file-expr (car positional))
       (set! item-expr (cadr positional)))
      ((= count 1)
       (cond
         (named-file
          (set! file-expr named-file)
          (set! item-expr (car positional)))
         (named-item
          (set! item-expr named-item)
          (set! file-expr (car positional)))
         ((text-io-single-file-expression? (car positional) env)
          (set! file-expr (car positional)))
         (else
          (set! item-expr (car positional)))))
      (else
       (set! file-expr named-file)
       (set! item-expr named-item)))
    (when named-file (set! file-expr named-file))
    (when named-item (set! item-expr named-item))
    (let* ((file (if file-expr
                     (eval-expr file-expr env)
                     *current-input-file*))
           (line (text-io-read-line! file))
           (value (text-io-make-line-value data line)))
      (if item-expr
          (begin
            (location-set! (eval-lvalue item-expr env) value)
            #f)
          value))))

(define (execute-get-line args env)
  (let* ((explicit-file (assoc-arg-expr args 'file 0))
         (file (if explicit-file
                   (eval-expr explicit-file env)
                   *current-input-file*))
         (target-expr (assoc-arg-expr args 'item
                                      (if explicit-file 1 0)))
         (last-expr (assoc-arg-expr args 'last
                                    (if explicit-file 2 1)))
         (target (eval-expr target-expr env))
         (last-location (eval-lvalue last-expr env))
         (_ (when (and (text-file? file)
                       (eq? (text-file-kind file) 'file)
                       (not (= (text-file-mode file) 0)))
              (raise (list 'ada-exception
                           (predefined-exception 'mode_error)
                           "Get_Line requires a file of mode In_File"))))
         (lines (or (text-file-lines (text-file-name file)) '()))
         (position (text-file-position file))
         (line (if (< position (length lines))
                   (list-ref lines position) ""))
         (base (string-lower-bound target))
         (available (max 0 (- (+ base (string-length target)) base)))
         (count (min available (string-length line))))
    (let loop ((i 0))
      (when (< i count)
        (string-set! target i (string-ref line i))
        (loop (+ i 1))))
    (let ((new-position (+ position 1)))
      (text-file-set-position! file new-position)
      (if (eq? (text-file-kind file) 'file)
          (text-file-set-input-offset!
           file (input-offset-for-line lines new-position))))
    (location-set!
     last-location (if (= count 0) (- base 1) (+ base count -1)))
    #f))


(set-runtime-predicate-checker-hook! check-runtime-predicates!)

;; ---------------------------------------------------------------------------
;;; Program execution and checking
;; ---------------------------------------------------------------------------

;;; Multi-unit programs and packages
;; ---------------------------------------------------------------------------


(define (find-separate-unit name)
  (let ((entry (assq name *separate-units*)))
    (and entry (cdr entry))))

(define (separate-unit-decl body)
  (if (and (pair? body) (memq (car body) '(program subprogram-unit))
           (pair? (caddr body)))
      (caddr body)
      body))

(define (separate-unit-name body)
  (let ((decl (separate-unit-decl body)))
    (and (pair? decl) (cadr decl))))

(define (find-generic-package-template name)
  (let ((entry (assq name *generic-package-templates*)))
    (and entry (cdr entry))))

(define (register-generic-package-template! name formals unit)
  (let ((template (vector 'generic-package name formals unit #f #f #f)))
    (set! *generic-package-templates*
          (cons (cons name template) *generic-package-templates*))
    template))

(define (run-package-spec! unit env)
  (if (memq (car unit) '(package-instantiation package-rename))
      (let ((contexts (if (eq? (car unit) 'package-instantiation)
                          (list-ref unit 4)
                          (cadddr unit))))
        (apply-use-clauses! contexts (car env) env)
        (exec-declaration unit env))
      (let* ((name (cadr unit))
             (decls (caddr unit))
             (contexts (cadddr unit))
             (frame (make-frame))
             (penv (package-scope-env frame name env)))
        (register-package-frame! name frame)
        (apply-use-clauses! contexts frame env)
        (exec-declarations decls penv)
        (mirror-package! name frame env))))

(define (run-package-body! unit env)
  (let* ((name (cadr unit))
         (decls (caddr unit))
         (stmts (cadddr unit))
         (contexts (car (cddddr unit)))
         (template (find-generic-package-template name)))
    (if template
        (begin
          (vector-set! template 4 decls)
          (vector-set! template 5 stmts))
        (let* ((frame (or (find-package-frame name)
                          (ada-internal-error
                           (string-append "package body without spec: "
                                          (symbol->string name)))))
               (penv (package-scope-env frame name env)))
          (apply-use-clauses! contexts frame env)
          (let ((saved *private-scope*))
            (set! *private-scope* #t)
            (exec-declarations decls penv)
            (set! *private-scope* saved))
          (mirror-package! name frame env)
          (let ((signal (execute-body stmts penv)))
            (when (not (eq? signal 'normal))
              (ada-internal-error
               "invalid control signal in package body")))))))

(define (activate-all-package-tasks!)
  (for-each (lambda (entry) (activate-tasks-in-frame! (cdr entry)))
            *package-frames*))


(define (package-unit-contexts unit)
  (case (car unit)
    ((package-body)
     (if (>= (length unit) 5) (list-ref unit 4) '()))
    ((package-instantiation)
     (if (>= (length unit) 5) (list-ref unit 4) '()))
    ((package-rename)
     (if (>= (length unit) 4) (cadddr unit) '()))
    (else
     (if (>= (length unit) 4) (cadddr unit) '()))))

(define (order-package-units specs bodies)
  (let ((spec-table (map (lambda (u) (cons (cadr u) u)) specs))
        (body-table (map (lambda (u) (cons (cadr u) u)) bodies))
        (done-specs '())
        (done-bodies '())
        (visiting-specs '())
        (visiting-bodies '())
        (result '()))
    (define (remove-name name xs)
      (let loop ((rest xs) (acc '()))
        (cond ((null? rest) acc)
              ((eq? (car rest) name) (loop (cdr rest) acc))
              (else (loop (cdr rest) (cons (car rest) acc))))))
    (define (emit-spec spec)
      (let ((name (cadr spec)))
        (unless (or (memq name done-specs)
                    (memq name visiting-specs))
          (set! visiting-specs (cons name visiting-specs))
          (for-each
           (lambda (clause)
             (case (car clause)
               ((with-clause)
                (let ((dep (assq (cadr clause) spec-table)))
                  (when dep (emit-spec (cdr dep)))))
               ((elaborate-clause)
                (let* ((dep-name (caddr clause))
                       (dep-spec (assq dep-name spec-table))
                       (dep-body (assq dep-name body-table)))
                  (when dep-spec (emit-spec (cdr dep-spec)))
                  (when dep-body (emit-body (cdr dep-body)))))
               (else #t)))
           (package-unit-contexts spec))
          (set! visiting-specs (remove-name name visiting-specs))
          (set! done-specs (cons name done-specs))
          (set! result (cons (list 'spec spec) result)))))
    (define (emit-body body)
      (let ((name (cadr body)))
        (unless (or (memq name done-bodies)
                    (memq name visiting-bodies))
          (set! visiting-bodies (cons name visiting-bodies))
          (let ((own-spec (assq name spec-table)))
            (when own-spec (emit-spec (cdr own-spec))))
          (for-each
           (lambda (clause)
             (case (car clause)
               ((with-clause)
                (let* ((dep-name (cadr clause))
                       (dep-spec (assq dep-name spec-table))
                       (dep-body (assq dep-name body-table)))
                  (when dep-spec (emit-spec (cdr dep-spec)))
                  (when dep-body (emit-body (cdr dep-body)))))
               ((elaborate-clause)
                (let* ((dep-name (caddr clause))
                       (dep-spec (assq dep-name spec-table))
                       (dep-body (assq dep-name body-table)))
                  (when dep-spec (emit-spec (cdr dep-spec)))
                  (when dep-body (emit-body (cdr dep-body)))))
               (else #t)))
           (package-unit-contexts body))
          (set! visiting-bodies (remove-name name visiting-bodies))
          (set! done-bodies (cons name done-bodies))
          (set! result (cons (list 'body body) result)))))
    ;; Generic package template bodies must be attached before any
    ;; instantiation of those templates is elaborated.
    (for-each
     (lambda (body)
       (let ((spec-entry (assq (cadr body) spec-table)))
         (when (and spec-entry
                    (let ((decls (caddr (cdr spec-entry))))
                      (and (pair? decls)
                           (pair? (car decls))
                           (eq? (caar decls) 'generic-declaration))))
           (emit-body body))))
     bodies)
    (for-each emit-spec specs)
    (for-each emit-body bodies)
    (reverse result)))

(define (interpret-units units)
  (static-check-units units)
  (set! *package-frames* '())
  (set! *package-aliases* '())
  (set! *separate-units* '())
  (set! *type-qualified-names* '())
  (set! *record-type-envs* '())
  (set! *record-specialized-from* '())
  (set! *tag-registry* '())
  (set! *aggregate-base-dims* '())
  (set! *fortran-array-types* '())
  (set! *array-subtype-descriptors* '())
  (set! *static-predicates* '())
  (set! *private-subtype-copies* '())
  (set! *type-base-descriptors* '())
  (set! *implicit-dereference-discriminants* '())
  (set! *access-type-levels* '())
  (set! *access-type-owners* '())
  (set! *controlled-allocations* '())
  (set! *deferred-task-activations* '())
  (set! *task-completing* '())
  (set! *task-owner-frames* '())
  (set! *aggregate-choice-cache* #f)
  (set! *string-lower-bounds* (make-hash-table eq? hash-by-identity))
  (set! *string-upper-bounds* (make-hash-table eq? hash-by-identity))
  (set! *dotted-name-cache* (make-hash-table eq? hash-by-identity))
  (set! *user-operator-defined?* #f)
  (reset-object-identity!)
  (set! *deferred-constrained-types* '())
  (set! *derived-type-parents* '())
  (set! *generic-formal-type-names* '())
  (set! *tagged-type-parents* '())
  (set! *type-interfaces* '())
  (set! *interface-types* '())
  (set! *constrained-record-types* '())
  (set! *type-default-values* '())
  (set! *type-representations* '())
  (set! *type-default-component-values* '())
  (set! *modular-types* '())
  (set! *limited-types* '())
  (set! *generic-package-templates* '())
  (set! *generic-subprogram-formals* '())
  (set! *package-instance-origins* '())
  (set! *task-bodies* '())
  (set! *task-type-priorities* '())
  (set! *protected-ceilings* '())
  (set! *activated-tasks* '())
  (set! *task-waits* '())
  (set! *task-pending-calls* '())
  (set! *expected-indexed-element-type* #f)
  (set! *expected-apply-type* #f)
  (set! *static-predicate-policy* 'ignore)
  (set! *dynamic-predicate-policy* 'ignore)
  (set! *assert-check-policy* 'ignore)
  (set! *suppress-predicate-checks* #f)
  (set! *share-next-aggregate-cache* #f)
  (set! *assignment-rhs-expr* #f)
  (set! *assignment-target-location* #f)
  (set! *controlled-objects* '())
  (set! *suspended-tasks* '())
  (set! *protected-bodies* '())
  (set! *hidden-procedures* '())
  (set! *builtin-bounded-max* '())
  (set! *anonymous-type-counter* 0)
  (set! *component-default-override* #f)
  (set! *private-scope* #f)
  (set! *current-exception* #f)
  (set! *current-stmt* #f)
  (set! *return-type* #f)
  (set! *call-stack* '())
  (set! *statement-call* #f)
  (set! *standard-input-buffer* "")
  (set! *standard-input-offset* 0)
  (set! *standard-input-pending-newline* #f)
  (set! *current-input-file* #f)
  (set! *text-files* '())
  (set! *random-reset-count* 0)
  (set! *complex-type-registry* '())
  (let ((env (make-global-environment))
        (specs '())
        (bodies '())
        (subprograms '())
        (main #f))
    (for-each
     (lambda (unit)
       (case (car unit)
         ((separate-unit)
          (let ((body (caddr unit)))
            (set! *separate-units*
                  (cons (cons (separate-unit-name body) body)
                        *separate-units*))))
         ((package-spec package-instantiation package-rename)
          (set! specs (cons unit specs)))
         ((package-body) (set! bodies (cons unit bodies)))
         ((subprogram-unit) (set! subprograms (cons unit subprograms)))
         ((program)
          (if main
              (ada-internal-error "multiple main subprograms")
              (set! main unit)))
         (else (ada-internal-error "unknown compilation unit"))))
     units)
    (when (not main)
      (ada-internal-error "no main procedure or function"))
    (for-each
     (lambda (entry)
       (if (eq? (car entry) 'spec)
           (run-package-spec! (cadr entry) env)
           (run-package-body! (cadr entry) env)))
     (order-package-units (reverse specs) (reverse bodies)))
    (for-each (lambda (u) (exec-declaration (caddr u) env))
              (reverse subprograms))
    (activate-all-package-tasks!)
    (let* ((m (program-main main))
           (params (cadddr m))
           (decls (cadr (cddddr m)))
           (body (caddr (cddddr m)))
           (main-frame (make-frame))
           (main-env (cons main-frame env)))
      (if (not (null? params))
          (ada-internal-error "the main subprogram cannot have parameters"))
      (set! *main-program-name* (cadr (program-main main)))
      (apply-use-clauses! (cadr main) main-frame env)
      (set-accessibility-level! 1)
      (exec-declarations decls main-env)
      (activate-tasks-in-frame! main-frame)
      (set! *return-type* #f)
      (let ((signal (execute-body body main-env)))
        (cond ((eq? signal 'normal) (if #f #f))
              ((and (pair? signal) (eq? (car signal) 'return))
               (if #f #f))
              (else (ada-internal-error
                     "invalid control signal at program level"))))
      (drain-runnable-tasks!)
      (finalize-controlled-in-frame! main-frame)
      (finalize-controlled-objects!)
      (set-accessibility-level! 0))))


(set-package-runtime-hooks!
 eval-expr eval-lvalue infer-expression-type call-procedure-with-values
 resume-task-now! yield-current-task!)

(set-evaluator-attributes-hooks! call-closure convert-value default-value eval-expr fresh-anonymous-type-name infer-expression-type location-of-object modulus-for-type static-predicates-for task-completing? value-satisfies-static-predicates?)

(set-evaluator-lvalues-hooks! convert-value eval-conversion eval-expr eval-expr-typed eval-positional-values eval-procedure-call infer-expression-type overload-result-type-compatible? procedure-may-return-implicit-deref? record-implicit-dereference-location resolve-type-spec select-base-with-implicit-deref)

(set-evaluator-types-hooks! bound-in-index-subtype? concrete-record-fields dim-null-range? eval-expr eval-expr-typed extend-env specialize-protected-type-with-constraints)

(set-evaluator-defaults-hooks! aggregate-expression? box-expression? coerce-array-assignment concrete-record-fields dim-null-range? eval-expr eval-expr-typed extend-env make-protected-object register-string-bound-for-type! validate-array-dim-bounds!)

(set-evaluator-operators-hooks! choose-complete-procedure derived-procedure? eval-expr eval-expr-typed eval-procedure-call fixed-scalar-type? operator-candidates operator-rename-to-predefined?)

(set-evaluator-calls-hooks! activate-tasks-in-frame! all-procedures-named call-protected-operation call-task-entry coerce-array-assignment derived-procedure? eval-expr eval-expr-typed eval-name eval-procedure-call exec-declarations execute-body extend-env package-instance-origin prefixed-view-bound-procedure record-package-origin! register-string-bound-for-type! resolve-package-template-target resume-task-now! terminate-tasks-in-frame! trace-line yield-current-task!)

(set-evaluator-statements-hooks! activate-tasks-in-frame! array-canonical-offsets bound-in-index-subtype? case-parsed-choice-matches? case-selector-type clear-task-wait! dim-null-range? drain-runnable-tasks! eval-expr eval-expr-typed eval-name exec-declarations execute-accept-stmt execute-select-stmt finalize-task-frame! register-string-bound-for-type! resume-suspended-tasks! run-deferred-tasks! yield-current-task!)

(set-evaluator-expressions-hooks! exec-declarations execute-complex-builtin execute-complex-math-builtin execute-get-line execute-math-builtin execute-numeric-get execute-numeric-put execute-text-io-get-line execute-wide-text-get)

(set-evaluator-declarations-hooks! actual-package-name box-value? container-comparator-symbol container-function-value-closure container-hash-function-closure find-generic-package-template find-separate-unit generic-actual-function-procedure install-generic-elementary-functions-package! make-protected-object preelaborate-protected-components queue-actual-package-name register-generic-package-template! resolve-discrete-random-actual resolve-generic-float-actual separate-unit-decl)

)) ;; end library
