;;; Interpreter-side support helpers for protected objects, records, generic actuals and runtime state.
(define-library (tr7-ada interpreter-support)
  (export box-value?
          call-stack
          concrete-record-fields
          extend-env
          make-protected-object
          preelaborate-protected-components
          resolve-discrete-random-actual
          set-trace!
          specialize-protected-type-with-constraints
          trace-line)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error cadddr caddr cddddr)
          (only (tr7-ada state) *call-stack* *trace?* state-set-trace-p!)
          (only (tr7-ada values) location-get make-cell number-value? type-name)
          (only (tr7-ada types) make-field-default make-protected-type make-protected-value protected-type-bindings protected-type-components protected-type-discriminants protected-type-env protected-type-ops protected-type-template record-fields record-variants)
          (only (tr7-ada env) define-object! lookup-object lookup-type make-frame)
          (only (tr7-ada runtime-values) copy-value value-equal?)
          (only (tr7-ada names) dotted-name)
          (only (tr7-ada attributes) discrete-compare)
          (only (tr7-ada evaluator-types) resolve-type-spec)
          (only (tr7-ada evaluator-defaults) default-value record-env-with-declaration)
          (only (tr7-ada evaluator-expressions) eval-expr eval-expr-typed)
          (only (tr7-ada evaluator-declarations) eval-object-init exec-declaration)
          )
  (begin

(define (box-value? value)
  (and (pair? value)
       (eq? (car value) 'box)
       (null? (cdr value))))

(define (set-trace! value) (state-set-trace-p! value))

(define (call-stack) *call-stack*)

(define trace-max-indent-depth 40)

(define (trace-line label name depth)
  ;; Cap indentation: unbounded depth makes trace output quadratic in the
  ;; recursion depth and can exhaust memory on a runaway call.
  (display (make-string (* 2 (min depth trace-max-indent-depth)) #\space))
  (display label)
  (display " ")
  (display name)
  (newline))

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
                         (cond ((null? cs) #f)
                               ((eq? (caar cs) 'others-choice) #t)
                               ((eq? (caar cs) 'range-choice)
                                (let ((low (eval-expr (car (cdar cs)) env))
                                      (high (eval-expr (car (cddr (car cs))) env)))
                                  (or (and (>= (discrete-compare disc-value low) 0)
                                           (<= (discrete-compare disc-value high) 0))
                                      (choice-loop (cdr cs)))))
                               (else
                                (or (value-equal?
                                     (eval-expr (car (cdar cs)) env)
                                     disc-value)
                                    (choice-loop (cdr cs))))))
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

))
