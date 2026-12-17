;;; Declaration elaboration, representation clauses, controlled tasks,
;;; object initialization and generic package/subprogram instantiation.
(define-library (tr7-ada evaluator-declarations)
  (export eval-object-init exec-declaration exec-declarations
          package-instance-origin record-package-origin!
          register-string-bound-for-type! resolve-package-template-target
          set-evaluator-declarations-hooks!)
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
          (tr7-ada evaluator-expressions))
  (begin

(define *actual-package-name-hook* (make-hook "evaluator-declarations actual-package-name"))
(define *box-value?-hook* (make-hook "evaluator-declarations box-value?"))
(define *container-comparator-symbol-hook* (make-hook "evaluator-declarations container-comparator-symbol"))
(define *container-function-value-closure-hook* (make-hook "evaluator-declarations container-function-value-closure"))
(define *container-hash-function-closure-hook* (make-hook "evaluator-declarations container-hash-function-closure"))
(define *find-generic-package-template-hook* (make-hook "evaluator-declarations find-generic-package-template"))
(define *find-separate-unit-hook* (make-hook "evaluator-declarations find-separate-unit"))
(define *generic-actual-function-procedure-hook* (make-hook "evaluator-declarations generic-actual-function-procedure"))
(define *install-generic-elementary-functions-package!-hook* (make-hook "evaluator-declarations install-generic-elementary-functions-package!"))
(define *make-protected-object-hook* (make-hook "evaluator-declarations make-protected-object"))
(define *preelaborate-protected-components-hook* (make-hook "evaluator-declarations preelaborate-protected-components"))
(define *queue-actual-package-name-hook* (make-hook "evaluator-declarations queue-actual-package-name"))
(define *register-generic-package-template!-hook* (make-hook "evaluator-declarations register-generic-package-template!"))
(define *resolve-discrete-random-actual-hook* (make-hook "evaluator-declarations resolve-discrete-random-actual"))
(define *resolve-generic-float-actual-hook* (make-hook "evaluator-declarations resolve-generic-float-actual"))
(define *separate-unit-decl-hook* (make-hook "evaluator-declarations separate-unit-decl"))

(define (actual-package-name actuals env) (hook-invoke *actual-package-name-hook* actuals env))
(define (box-value? value) (hook-invoke *box-value?-hook* value))
(define (container-comparator-symbol expr) (hook-invoke *container-comparator-symbol-hook* expr))
(define (container-function-value-closure proc key-type env) (hook-invoke *container-function-value-closure-hook* proc key-type env))
(define (container-hash-function-closure proc key-type env) (hook-invoke *container-hash-function-closure-hook* proc key-type env))
(define (find-generic-package-template target) (hook-invoke *find-generic-package-template-hook* target))
(define (find-separate-unit name) (hook-invoke *find-separate-unit-hook* name))
(define (generic-actual-function-procedure spec env) (hook-invoke *generic-actual-function-procedure-hook* spec env))
(define (install-generic-elementary-functions-package! name result-type frame env) (hook-invoke *install-generic-elementary-functions-package!-hook* name result-type frame env))
(define (make-protected-object type) (hook-invoke *make-protected-object-hook* type))
(define (preelaborate-protected-components components discriminants env) (hook-invoke *preelaborate-protected-components-hook* components discriminants env))
(define (queue-actual-package-name spec) (hook-invoke *queue-actual-package-name-hook* spec))
(define (register-generic-package-template! name formals unit) (hook-invoke *register-generic-package-template!-hook* name formals unit))
(define (resolve-discrete-random-actual actuals env) (hook-invoke *resolve-discrete-random-actual-hook* actuals env))
(define (resolve-generic-float-actual actuals env) (hook-invoke *resolve-generic-float-actual-hook* actuals env))
(define (separate-unit-decl body) (hook-invoke *separate-unit-decl-hook* body))

(define (set-evaluator-declarations-hooks! actual-package-name box-value? container-comparator-symbol container-function-value-closure container-hash-function-closure find-generic-package-template find-separate-unit generic-actual-function-procedure install-generic-elementary-functions-package! make-protected-object preelaborate-protected-components queue-actual-package-name register-generic-package-template! resolve-discrete-random-actual resolve-generic-float-actual separate-unit-decl)
  (hook-set! *actual-package-name-hook* actual-package-name)
  (hook-set! *box-value?-hook* box-value?)
  (hook-set! *container-comparator-symbol-hook* container-comparator-symbol)
  (hook-set! *container-function-value-closure-hook* container-function-value-closure)
  (hook-set! *container-hash-function-closure-hook* container-hash-function-closure)
  (hook-set! *find-generic-package-template-hook* find-generic-package-template)
  (hook-set! *find-separate-unit-hook* find-separate-unit)
  (hook-set! *generic-actual-function-procedure-hook* generic-actual-function-procedure)
  (hook-set! *install-generic-elementary-functions-package!-hook* install-generic-elementary-functions-package!)
  (hook-set! *make-protected-object-hook* make-protected-object)
  (hook-set! *preelaborate-protected-components-hook* preelaborate-protected-components)
  (hook-set! *queue-actual-package-name-hook* queue-actual-package-name)
  (hook-set! *register-generic-package-template!-hook* register-generic-package-template!)
  (hook-set! *resolve-discrete-random-actual-hook* resolve-discrete-random-actual)
  (hook-set! *resolve-generic-float-actual-hook* resolve-generic-float-actual)
  (hook-set! *separate-unit-decl-hook* separate-unit-decl))

(define (register-string-bound-for-type! type value)
  (when (and (string? value) (string-type? type) (string-high type))
    (register-string-lower-bound! value (or (string-low type) 1))
    (register-string-upper-bound! value (string-high type)))
  value)
(define (record-type-has-explicit-defaults? type)
  (and (record-type? type)
       (let loop ((fields (record-fields type)))
         (cond ((null? fields) #f)
               ((and (>= (length (car fields)) 3)
                     (let ((d (caddr (car fields))))
                       (or (not (vector? d))
                           (vector-ref d 1))))
                #t)
               (else (loop (cdr fields)))))))
(define (eval-object-init init type env name)
  (let ((value (if init
                   (copy-value (eval-expr-typed init env type))
                   (default-value type))))
    ;; Predicate checks are not performed on default initialization except
    ;; when the type has explicit component default expressions.
    (if (or init (record-type-has-explicit-defaults? type))
        (require-type type
                      (coerce-record-assignment
                       type
                       (coerce-array-assignment type value env))
                      (symbol->string name))
        (let ((saved *suppress-predicate-checks*))
          (set! *suppress-predicate-checks* #t)
          (guard (e (#t (set! *suppress-predicate-checks* saved) (raise e)))
            (let ((result
                   (require-type type
                                 (coerce-record-assignment
                                  type
                                  (coerce-array-assignment type value env))
                                 (symbol->string name))))
              (set! *suppress-predicate-checks* saved)
              result))))))
(define (value-declared-type value)
  (cond ((exact-integer-value? value) (make-scalar-type 'integer 'integer min-integer max-integer))
        ((or (flonum-value? value) (exact-rational? value))
         (make-scalar-type 'float 'float #f #f))
        ((string? value) (make-string-type 'string 1 #f))
        ((char? value) (make-scalar-type 'character 'character #f #f))
        ((boolean-value? value) (make-scalar-type 'boolean 'boolean #f #t))
        ((enum-value? value) (enum-value-type value))
    ((access-value? value) (access-value-type value))
        ((array-value? value) (array-value-type value))
        ((record-value? value) (record-value-type value))
        ((container-vector-value? value) (container-vector-value-type value))
        ((container-cursor-value? value) (container-cursor-value-type value))
        ((imaginary-value? value) (imaginary-value-type value))
        ((random-generator? value) (random-generator-type value))
        ((random-state? value) (random-state-type value))
        ((text-file? value)
         (list 'file-type 'ada.text_io.file_type))
        ((picture-value? value)
         (list 'picture-type 'ada.text_io.editing.picture))
        ((bounded-value? value)
         (list 'bounded-string 'bounded_string (bounded-max value)))
        ((unbounded-value? value) (make-unbounded-type 'unbounded_string))
        ((tag-value? value) (list 'tag-type 'ada.tags.tag))
        ((protected-value? value) (protected-value-type value))
        (else (ada-internal-error "cannot infer the type of a constant"))))
(define (record-declaration-env def env)
  (if (eq? (car def) 'record-extension-def)
      (let* ((spec (cadr def))
             (base-name (and (pair? spec)
                             (case (car spec)
                               ((type-ref) (cadr spec))
                               ((constrained-array) (cadr spec))
                               (else #f))))
             (base (and base-name
                        (guard (e (#t #f))
                          (lookup-type base-name env))))
             (entry (and base (assq base *record-type-envs*)))
             (entry
              (or entry
                  (and base-name
                       (let loop ((all *record-type-envs*))
                         (cond ((null? all) #f)
                               ((eq? (type-name (caar all)) base-name)
                                (car all))
                               (else (loop (cdr all)))))))))
        (if entry (append env (cdr entry)) env))
      env))
(define (decimal-output-actual-named? actual name)
  (and (pair? actual) (eq? (car actual) 'generic-actual)
       (eq? (cadr actual) name)))
(define (decimal-output-num-actual actuals)
  (let loop ((as actuals))
    (cond ((null? as) #f)
          ((decimal-output-actual-named? (car as) 'num) (car as))
          ((eq? (car (car as)) 'generic-actual) (loop (cdr as)))
          (else (car as)))))
(define (resolve-decimal-num-type actual env)
  (cond
    ((not actual)
     (ada-internal-error "Decimal_Output needs a numeric type actual"))
    ((eq? (car actual) 'generic-actual)
     (let* ((expr (caddr actual))
            (name (cond ((and (pair? expr) (eq? (car expr) 'name))
                         (cadr expr))
                        ((and (pair? expr)
                              (memq (car expr) '(name select)))
                         (dotted-name expr))
                        (else #f))))
       (if name
           (or (lookup-type name env)
               (ada-internal-error "unknown decimal type actual"))
           (ada-internal-error "invalid decimal type actual"))))
    (else (resolve-type-spec actual env))))
(define (decimal-output-option actuals name default env)
  (let loop ((as actuals))
    (cond ((null? as) default)
          ((decimal-output-actual-named? (car as) name)
           (eval-expr (caddr (car as)) env))
          (else (loop (cdr as))))))
(define (resolve-protected-operation op env)
  (case (car op)
    ((subprogram-forward)
     (let ((name (cadr op))
           (is-function (caddr op))
           (params (resolve-params (cadddr op) env))
           (ret (let ((r (car (cddddr op))))
                  (if r (resolve-type-spec r env) #f))))
       (list name (if is-function 'function 'procedure) params ret #f)))
    ((entry-decl)
     (list (cadr op) 'entry
           (resolve-params (cadddr op) env) #f (caddr op)))
    (else (ada-internal-error "invalid protected operation"))))
(define (exec-protected-body-decl decl env)
  (let* ((name (cadr decl))
         (items (caddr decl))
         (ops
          (map
           (lambda (item)
             (case (car item)
               ((subprogram)
                (let* ((opname (cadr item))
                       (params (resolve-params (cadddr item) env))
                       (ret (let ((r (car (cddddr item))))
                              (if r (resolve-type-spec r env) #f)))
                       (decls (cadr (cddddr item)))
                       (body (caddr (cddddr item))))
                  (list opname
                        (make-procedure opname params ret decls body env)
                        #f)))
               ((protected-entry-body)
                (let* ((opname (cadr item))
                       (family (caddr item))
                       (params (resolve-params (cadddr item) env))
                       (condition (car (cddddr item)))
                       (decls (cadr (cddddr item)))
                       (body (caddr (cddddr item))))
                  (list opname
                        (make-procedure opname params #f decls body env)
                        condition)))
               (else (ada-internal-error
                      "invalid protected body operation"))))
           items)))
    (set! *protected-bodies*
          (cons (cons name ops) *protected-bodies*))))
(define (rep-attr-numeric-category attr)
  (case attr
    ((small) 'real)
    ((size storage_size component_size alignment) 'integer)
    (else #f)))
(define (rep-category-type category env)
  (let ((name (if (eq? category 'real) 'float 'integer)))
    (or (lookup-type name env)
        (if (eq? category 'real)
            (make-scalar-type 'float 'float #f #f)
            (make-scalar-type 'integer 'integer #f #f)))))
(define (type-matches-rep-category? type category)
  (and (scalar-type? type)
       (eq? (scalar-base type)
            (if (eq? category 'real) 'float 'integer))))
(define (select-overload-for-rep-category proc category)
  (let ((procs (cond ((overload-set? proc) (overload-set-procs proc))
                     ((procedure-value? proc) (list proc))
                     (else '()))))
    (let ((matching
           (let loop ((ps procs) (acc '()))
             (cond ((null? ps) (reverse acc))
                   ((and (procedure-value? (car ps))
                         (type-matches-rep-category?
                          (procedure-return (car ps)) category))
                    (loop (cdr ps) (cons (car ps) acc)))
                   (else (loop (cdr ps) acc))))))
      (cond ((null? matching) proc)
            ((null? (cdr matching)) (car matching))
            (else
             (let ((complete
                    (let loop ((ps matching) (acc '()))
                      (cond ((null? ps) (reverse acc))
                            ((procedure-forward? (car ps)) (loop (cdr ps) acc))
                            (else (loop (cdr ps) (cons (car ps) acc)))))))
               (choose-complete-procedure
                (if (null? complete) matching complete))))))))
(define (eval-representation-attribute-expression attr expr env)
  (let ((category (rep-attr-numeric-category attr)))
    (if (not category)
        (eval-expr expr env)
        (cond
          ((and (pair? expr) (eq? (car expr) 'operator-call))
           (eval-operator-call (cadr expr) (caddr expr) env
                               (rep-category-type category env)))
          ((and (pair? expr) (eq? (car expr) 'apply))
           (let* ((base-expr (cadr expr))
                  (args (caddr expr))
                  (full (dotted-name base-expr))
                  (proc (and full (lookup-proc full env))))
             (if proc
                 (let ((selected
                        (select-overload-for-rep-category proc category)))
                   (if (and (procedure-value? selected)
                            (not (procedure-forward? selected)))
                       (eval-procedure-call selected args env)
                       (eval-expr expr env)))
                 (eval-expr expr env))))
          (else (eval-expr expr env))))))
(define (aggregate-initializer-expression? expr)
  (and (pair? expr)
       (case (car expr)
         ((aggregate extension-aggregate null-record-aggregate) #t)
         ((qualified) (aggregate-initializer-expression? (caddr expr)))
         (else #f))))
(define (procedure-returns-controlled? proc)
  (cond
    ((procedure-value? proc)
     (let ((ret (procedure-return proc)))
       (and ret (controlled-contains? ret))))
    ((overload-set? proc)
     (any procedure-returns-controlled? (overload-set-procs proc)))
    (else #f)))
(define (function-result-initializer-expression? expr env)
  (and (pair? expr)
       (or (memq (car expr) '(apply operator-call))
           (and (eq? (car expr) 'qualified)
                (function-result-initializer-expression? (caddr expr) env))
           (and (eq? (car expr) 'name)
                (let ((proc (guard (e (#t #f))
                              (lookup-proc (cadr expr) env))))
                  (and proc (procedure-returns-controlled? proc)))))))
(define (controlled-initializer-operation init env)
  (cond
    ((not init) 'initialize)
    ((aggregate-initializer-expression? init) #f)
    ((function-result-initializer-expression? init env) #f)
    (else 'adjust)))
(define (package-instance-origin name)
  (let loop ((n name) (seen '()))
    (and (symbol? n)
         (not (memq n seen))
         (let ((entry (assq n *package-instance-origins*)))
           (if entry
               (let ((next (cdr entry)))
                 (or (loop next (cons n seen)) next))
               #f)))))
(define (package-ancestor-frames name)
  (let loop ((parent (package-parent-name name)) (acc '()))
    (if parent
        (let ((frame (find-package-frame parent)))
          (loop (package-parent-name parent)
                (if frame (append acc (list frame)) acc)))
        acc)))
(define (record-package-origin! name origin)
  (when (and (symbol? name) (symbol? origin))
    (set! *package-instance-origins*
          (cons (cons name origin) *package-instance-origins*))))
(define (resolve-package-template-target target)
  (if (not (symbol? target))
      target
      (let* ((text (symbol->string target))
             (dot (let loop ((i 0))
                    (cond ((>= i (string-length text)) #f)
                          ((char=? (string-ref text i) #\.) i)
                          (else (loop (+ i 1)))))))
        (if dot
            (let* ((prefix (string->symbol (substring text 0 dot)))
                   (alias (package-instance-origin prefix)))
              (if alias
                  (replace-dotted-first-component target alias)
                  target))
            target))))
(define (find-generic-package-template-resolved target)
  (or (find-generic-package-template target)
      (let ((resolved (resolve-package-template-target target)))
        (and (not (eq? resolved target))
             (find-generic-package-template resolved)))
      (let ((suffix (and (symbol? target)
                         (symbol-last-suffix target))))
        (and suffix (find-generic-package-template suffix)))))
(define (generic-template-visible-type-names decls)
  (let loop ((ds decls) (acc '()))
    (cond
      ((null? ds) (reverse acc))
      ((and (pair? (car ds)) (eq? (car (car ds)) 'private-part))
       (reverse acc))
      ((and (pair? (car ds)) (eq? (car (car ds)) 'type-decl)
            (symbol? (cadr (car ds))))
       (loop (cdr ds) (cons (cadr (car ds)) acc)))
      (else (loop (cdr ds) acc)))))
(define (install-placeholder-formal-package! formal env)
  (let* ((formal-name (cadr formal))
         (raw-target (caddr formal))
         (target (resolve-package-template-target raw-target))
         (template (find-generic-package-template-resolved raw-target)))
    (if (not template)
        (ada-internal-error
         (string-append "unknown generic formal package target: "
                        (symbol->string raw-target)))
        (let* ((spec (vector-ref template 3))
               (decls (if (and (pair? spec) (>= (length spec) 3))
                          (caddr spec)
                          '()))
               (formals (vector-ref template 2))
               (type-names (unique-names
                            (append (generic-template-visible-type-names decls)
                                    (let loop ((fs formals) (acc '()))
                                      (cond ((null? fs) (reverse acc))
                                            ((and (pair? (car fs))
                                                  (eq? (car (car fs)) 'type-decl)
                                                  (symbol? (cadr (car fs))))
                                             (loop (cdr fs)
                                                   (cons (cadr (car fs)) acc)))
                                            (else (loop (cdr fs) acc)))))))
               (frame (make-frame)))
          (for-each
           (lambda (type-name)
             (define-type! type-name (make-private-type type-name)
                           (list frame)))
           type-names)
          (register-package-frame! formal-name frame)
          (mirror-package! formal-name frame env)
          (record-package-origin! formal-name
                                  (vector-ref template 1))
          frame))))
(define (exec-declaration decl env)
  (case (car decl)
    ((protected-type-decl)
     (let* ((name (cadr decl))
            (discriminants (caddr decl))
            (ops (map (lambda (op)
                        (resolve-protected-operation op env))
                      (cadddr decl)))
            (components (car (cddddr decl)))
            (ceiling-expr (and (>= (length decl) 6) (list-ref decl 5)))
            (_ (when ceiling-expr
                 (set! *protected-ceilings*
                       (cons (cons name (eval-expr ceiling-expr env))
                             *protected-ceilings*))))
            (template
             (preelaborate-protected-components
              components discriminants env))
            (type (make-protected-type name discriminants ops components
                                       env '() template))
            (existing (lookup-type name env)))
       (if (and existing (private-type? existing))
           (begin
             (set-car! existing (car type))
             (set-cdr! existing (cdr type)))
           (define-type! name type env))))
    ((protected-type-stub)
     (define-type! (cadr decl)
                   (make-protected-type (cadr decl) '() '() '()
                                        env '() '())
                   env))
    ((protected-decl)
     (let* ((name (cadr decl))
            (discriminants (caddr decl))
            (ops (map (lambda (op)
                        (resolve-protected-operation op env))
                      (cadddr decl)))
            (components (car (cddddr decl)))
            (ceiling-expr (and (>= (length decl) 6) (list-ref decl 5)))
            (_ (when ceiling-expr
                 (set! *protected-ceilings*
                       (cons (cons name (eval-expr ceiling-expr env))
                             *protected-ceilings*))))
            (template
             (preelaborate-protected-components
              components discriminants env))
            (type (make-protected-type name discriminants ops components
                                       env '() template)))
       (define-type! name type env)
       (define-object! name
                       (make-cell type #f (make-protected-object type))
                       env)))
    ((protected-stub)
     (let* ((name (cadr decl))
            (type (make-protected-type name '() '() '() env '() '())))
       (define-type! name type env)
       (define-object! name
                       (make-cell type #f (make-protected-object type))
                       env)))
    ((protected-body-decl)
     (exec-protected-body-decl decl env))
    ((object-decl)
     (let* ((names (cadr decl))
            (constant (caddr decl))
            (type-spec (cadddr decl))
            (init (car (cddddr decl))))
       (if (and (pair? init) (eq? (car init) 'renames))
           (let ((target (eval-lvalue (cadr init) env)))
             (for-each (lambda (name)
                         (define-object! name target env))
                       names))
       (for-each
        (lambda (name)
          ;; Each named object re-elaborates its subtype indication and
          ;; initialization expression (RM 3.3.1).
          (let* ((declared-type
                  (if type-spec (resolve-type-spec type-spec env) #f))
                 (raw-value
                  (if (and constant (not init) declared-type)
                      #f
                      (if declared-type
                          (eval-object-init init declared-type env name)
                          (if init
                              (eval-expr init env)
                              (ada-internal-error
                               "named number needs an initial value")))))
                 (type (if (and constant (not init) declared-type)
                           declared-type
                           (or declared-type
                               (value-declared-type raw-value))))
                 (value (if (and (record-value? raw-value)
                                 (or constant
                                     (record-type-constrained? type)))
                            (begin
                              (record-value-set-constrained! raw-value #t)
                              raw-value)
                            raw-value))
                 (object-type
                  (if (and (string-type? type)
                           (string? value)
                           (not (string-high type)))
                      (make-string-type (type-name type)
                                        (string-lower-bound value)
                                        (string-upper-bound value))
                      type)))
            (register-string-bound-for-type! object-type value)
            (define-object! name
                            (make-cell object-type (not constant) value)
                            env)
            (when (task-value? value)
              (register-task-owner! value (car env)))
            (when (controlled-contains? object-type)
              (set! *controlled-objects*
                    (cons (list object-type name env (car env))
                          *controlled-objects*))
              (let ((operation (controlled-initializer-operation init env)))
                (when operation
                  (let ((location (lookup-object name env)))
                    (controlled-tree-operation!
                     operation object-type location env)))))))
        names))))
    ((exception-decl)
     (for-each
      (lambda (name)
        (define-object! name
                        (make-cell #f #f (make-exception-object name))
                        env))
      (cadr decl)))
    ((type-decl)
     (let* ((name (cadr decl))
            (raw-def (caddr decl))
            (limited? (and (pair? raw-def)
                           (eq? (car raw-def) 'limited-def)))
            (def (if limited? (cadr raw-def) raw-def))
            (descriptor
             (case (car def)
               ((range-def)
                (let ((low (coerce-integral-exact
                            (eval-expr (cadr def) env)))
                      (high (coerce-integral-exact
                             (eval-expr (caddr def) env))))
                  (if (and (exact-integer-value? low) (exact-integer-value? high))
                      (make-scalar-type name 'integer low high)
                      (if (and (char? low) (char? high))
                          (make-scalar-type name 'character low high)
                          (ada-internal-error "range bounds must be scalars")))))
               ((mod-def)
                (let* ((mod-expr (cadr def))
                       (formal-mod?
                        (and (pair? mod-expr) (eq? (car mod-expr) 'box)))
                       (modulus (if formal-mod?
                                    65536
                                    (eval-expr mod-expr env))))
                  (when (not formal-mod?)
                    (set! *modular-types*
                          (cons (cons name modulus) *modular-types*)))
                  (make-scalar-type name 'integer 0 (- modulus 1))))
               ((access-def)
                (make-access-type name (resolve-type-spec (cadr def) env)))
               ((access-subprogram-def)
                (make-access-type name #f))
               ((private-def) (make-private-type name))
               ((fixed-def)
                (let* ((raw-delta (eval-expr (cadr def) env))
                       (delta (if (box-value? raw-delta)
                                  #f
                                  (asan-flonum-if-number raw-delta)))
                       (raw-digits (and (caddr def)
                                        (eval-expr (caddr def) env)))
                       (digits (if (box-value? raw-digits) #f raw-digits))
                       (low (if (cadddr def)
                                (asan-flonum-if-number
                                 (eval-expr (cadddr def) env))
                                #f))
                       (high (if (car (cddddr def))
                                 (asan-flonum-if-number
                                  (eval-expr (car (cddddr def)) env))
                                 #f)))
                  (make-fixed-type name low high digits delta delta)))
               ((float-def)
                (let* ((raw-digits (eval-expr (cadr def) env))
                       (digits (if (box-value? raw-digits) #f raw-digits))
                       (low (if (caddr def)
                                (asan-flonum-if-number
                                 (eval-expr (caddr def) env))
                                #f))
                       (high (if (cadddr def)
                                 (asan-flonum-if-number
                                  (eval-expr (cadddr def) env))
                                 #f)))
                  (make-scalar-float-type name low high digits)))
               ((enum-def)
                (make-enum-type name (cadr def)))
               ((generic-range-def)
                (make-scalar-type name 'integer min-integer max-integer))
               ((generic-enum-def)
                (make-enum-type name '(generic_first generic_middle generic_last)))
               ((array-def)
                (let* ((indices (cadr def))
                       (elem (resolve-type-spec (caddr def) env))
                       (dims (map (lambda (index)
                                    (resolve-index-definition index env))
                                  indices)))
                  (make-array-type-dims
                   name (car (car dims)) (cadr (car dims)) (caddr (car dims))
                   elem name dims)))
               ((incomplete-type-decl)
                (make-private-type name))
               ((task-interface-def)
                (register-type-interfaces! name (list name))
                (set! *interface-types* (cons name *interface-types*))
                (make-task-type name '()))
               ((interface-def)
                (let* ((progenitors (map (lambda (p) (resolve-type-spec p env))
                                         (cadr def)))
                       (interfaces
                        (apply append
                               (map (lambda (p)
                                      (cons (type-name p)
                                            (or (interfaces-of (type-name p)) '())))
                                    progenitors))))
                  (set! *interface-types* (cons name *interface-types*))
                  (register-type-interfaces! name (cons name interfaces))
                  (mark-tagged-type! name #f)
                  (make-record-type name '())))
               ((extension-private-def)
                (make-private-type name))
               ((task-type-decl)
                (make-task-type name (cadr def)))
               ((null-record-def)
                (let ((discs (if (>= (length def) 2) (cadr def) '())))
                  (if (null? discs)
                      (make-record-type name '())
                      (make-discriminated-record-type
                       name '() discs #f))))
               ((null-tagged-record-def)
                (mark-tagged-type! name #f)
                (let ((discs (if (>= (length def) 2) (cadr def) '())))
                  (if (null? discs)
                      (make-record-type name '())
                      (make-discriminated-record-type
                       name '() discs #f))))
               ((tagged-record-def)
                (mark-tagged-type! name #f)
                (let ((fields (cadr def))
                      (discriminants (caddr def))
                      (variants (cadddr def)))
                  (if (null? discriminants)
                      (make-record-type
                       name
                       (map (lambda (field)
                              (let ((type (resolve-type-spec (cadr field) env)))
                                (list (car field) type
                                      (if (and (>= (length field) 3)
                                               (caddr field))
                                          (make-field-default (caddr field) env type)
                                          (make-field-default #f env type)))))
                            fields))
                      (make-discriminated-record-type
                       name fields discriminants variants))))
               ((record-extension-def)
                (let* ((base (resolve-type-spec (cadr def) env))
                       (new-fields (caddr def))
                       (extra-specs (if (>= (length def) 4) (cadddr def) '()))
                       (extension-variants
                        (if (>= (length def) 5) (list-ref def 4) #f))
                       (extension-discriminants
                        (if (>= (length def) 6) (list-ref def 5) '()))
                       (extras (map (lambda (p) (resolve-type-spec p env))
                                    extra-specs))
                       (resolved
                        (map (lambda (field)
                               (let ((type (resolve-type-spec (cadr field) env)))
                                 (list (car field) type
                                       (if (and (>= (length field) 3)
                                                (caddr field))
                                           (make-field-default (caddr field) env type)
                                           (make-field-default #f env type)))))
                             new-fields)))
                  (if (not (record-type? base))
                      (ada-internal-error "type extension requires a record"))
                  (let ((interfaces
                         (append
                          (or (interfaces-of (type-name base)) '())
                          (apply append
                                 (map (lambda (p)
                                        (cons (type-name p)
                                              (or (interfaces-of (type-name p)) '())))
                                      extras)))))
                    (register-type-interfaces! name interfaces)
                    (mark-tagged-type! name (type-name base))
                    (let* ((fields (append (record-fields base) resolved))
                           (discs (if (null? extension-discriminants)
                                      (record-discriminants base)
                                      extension-discriminants)))
                      (cond
                        ((and (record-type-constrained? base)
                              (null? extension-discriminants))
                         (make-specialized-record-type
                          name fields (record-constraints base)))
                        ((pair? discs)
                         (make-record-full
                          name fields discs
                          (or extension-variants (record-variants base)) '()))
                        (else
                         (make-record-type name fields)))))))
               ((record-def)
                (let ((fields (cadr def))
                      (discriminants (caddr def))
                      (variants (cadddr def)))
                  (if (null? discriminants)
                      (make-record-type
                       name
                       (map (lambda (field)
                              (let ((type (resolve-type-spec (cadr field) env)))
                                (list (car field) type
                                      (if (and (>= (length field) 3)
                                               (caddr field))
                                          (make-field-default (caddr field) env type)
                                          (make-field-default #f env type)))))
                            fields))
                      (make-discriminated-record-type
                       name fields discriminants
                       variants))))
               ((derived-def)
                (let* ((base (resolve-type-spec (cadr def) env))
                       (digits (let ((d (and (caddr def)
                                             (eval-expr (caddr def) env))))
                                 (if (box-value? d) #f d)))
                       (low (and (car (cddddr def))
                                 (eval-expr (car (cddddr def)) env)))
                       (high (and (cadr (cddddr def))
                                  (eval-expr (cadr (cddddr def)) env)))
                       (low (if (and low (number? low)
                                     (not (exact-integer? low))
                                     (scalar-type? base)
                                     (eq? (scalar-base base) 'integer))
                                (let ((v (exact low)))
                                  (if (integer? v) v low))
                                low))
                       (high (if (and high (number? high)
                                      (not (exact-integer? high))
                                      (scalar-type? base)
                                      (eq? (scalar-base base) 'integer))
                                 (let ((v (exact high)))
                                   (if (integer? v) v high))
                                 high))
                       (low (if (and low (scalar-type? base)
                                     (eq? (scalar-base base) 'integer)
                                     (exact-rational? low))
                                (coerce-integral-exact low) low))
                       (high (if (and high (scalar-type? base)
                                      (eq? (scalar-base base) 'integer)
                                      (exact-rational? high))
                                 (coerce-integral-exact high) high))
                       (low (if (and low (scalar-type? base)
                                     (eq? (scalar-base base) 'float))
                                (asan-flonum-if-number low) low))
                       (high (if (and high (scalar-type? base)
                                      (eq? (scalar-base base) 'float))
                                 (asan-flonum-if-number high) high))
                       (delta (let ((d (and (cadddr def)
                                            (eval-expr (cadddr def) env))))
                                (cond ((box-value? d) #f)
                                      ((exact-rational? d)
                                       (exact-rational->flonum d))
                                      (else d)))))
                  (case (type-tag base)
                    ((scalar)
                     (if (eq? (scalar-base base) 'float)
                         (make-scalar-float-full
                          name
                          (or low (scalar-low base))
                          (or high (scalar-high base))
                          (scalar-base-low base) (scalar-base-high base)
                          (or digits (scalar-digits base))
                          (scalar-base-digits base)
                          (or delta (scalar-delta base))
                          (scalar-base-delta base))
                         (make-scalar-type-constrained
                          name (scalar-base base)
                          (or low (scalar-low base))
                          (or high (scalar-high base))
                          (scalar-base-low base) (scalar-base-high base))))
                    ((enum)
                     (make-enum-subtype name (enum-literals base)
                                        (enum-low base) (enum-high base)
                                        (enum-base-name base)))
                    ((array)
                     (make-array-type-dims
                      name (array-index-name base)
                      (array-low base) (array-high base)
                      (array-element-type base) name
                      (map (lambda (d)
                             (if (dim-bounded? d)
                                 (list name (cadr d) (caddr d) #t)
                                 (list name (cadr d) (caddr d))))
                           (array-type-dims base))))
                    ((record)
                     (let ((desc
                            (cond
                              ((record-type-constrained? base)
                               (set! *constrained-record-types*
                                     (cons name *constrained-record-types*))
                               (make-specialized-record-type
                                name (record-fields base)
                                (record-constraints base)))
                              ((discriminated-record-type? base)
                               (make-record-full
                                name (record-fields base)
                                (record-discriminants base)
                                (record-variants base) '()))
                              (else
                               (make-record-type name (record-fields base))))))
                       (inherit-type-representations! (type-name base) name)
                       desc))
                    ((string) (make-string-type name (string-low base)
                                                (string-high base)))
                    ((access) (make-access-type
                               name (access-type-designated base)))
                    ((task-type) (make-task-type
                                  name (task-type-entries base)))
                    (else base))))
               (else (ada-internal-error "unsupported type definition")))))
       (let* ((frame-entry (frame-lookup-entry (car env) 1 name))
              (existing (and frame-entry (cdr frame-entry))))
         (if (and existing (private-type? existing))
             (begin
               (set-car! existing (car descriptor))
               (set-cdr! existing (cdr descriptor))
               (for-each
                (lambda (entry)
                  (when (eq? (cdr entry) existing)
                    (set-car! (car entry) (car descriptor))
                    (set-cdr! (car entry) (cdr descriptor))))
                *private-subtype-copies*)
               (set! descriptor existing)
               (finalize-deferred-constrained-types! existing))
             (define-type! name descriptor env)))
       (when (and (pair? descriptor) (eq? (type-tag descriptor) 'record)
                  (not (assq descriptor *record-type-envs*)))
         (set! *record-type-envs*
               (cons (cons descriptor
                           (record-declaration-env def env))
                     *record-type-envs*)))
       (let ((descriptor-limited?
              (or limited?
                  (and (array-type? descriptor)
                       (let ((elem (array-element-type descriptor)))
                         (and (pair? elem)
                              (symbol? (type-name elem))
                              (memq (type-name elem) *limited-types*))))
                  (and (eq? (car def) 'derived-def)
                       (let* ((spec (cadr def))
                              (base-spec
                               (if (and (pair? spec)
                                        (eq? (car spec) 'range-type))
                                   (list 'type-ref (cadr spec))
                                   spec))
                              (base (guard (e (#t #f))
                                      (resolve-type-spec base-spec env))))
                         (and base
                              (symbol? (type-name base))
                              (memq (type-name base) *limited-types*)))))))
         (when descriptor-limited?
           (unless (memq name *limited-types*)
             (set! *limited-types* (cons name *limited-types*)))))
       (when (memq (car def) '(generic-range-def generic-enum-def))
         (set! *generic-formal-type-names*
               (cons name *generic-formal-type-names*)))
       (cond
         ((eq? (car def) 'record-extension-def)
          (let* ((base (resolve-type-spec (cadr def) env))
                 (extras (if (>= (length def) 4)
                             (map (lambda (p) (resolve-type-spec p env))
                                  (cadddr def))
                             '())))
            (derive-from-type! base descriptor env)
            (for-each
             (lambda (extra)
               (derive-from-type! extra descriptor env))
             extras)))
         ((eq? (car def) 'derived-def)
          (let ((spec (cadr def)))
            (let* ((range-constrained
                    (and (pair? spec) (eq? (car spec) 'range-type)))
                   (base (resolve-type-spec
                          (if range-constrained
                              (list 'type-ref (cadr spec))
                              spec)
                          env)))
              (record-derived-type-parent! (type-name descriptor)
                                           (type-name base))
              (when (and (not (private-type? base))
                         (not (record-type? base)))
                (derive-primitive-subprograms!
                 base
                 (if range-constrained base descriptor)
                 (if range-constrained base descriptor)
                 env))))))
       (when (and (eq? (car def) 'derived-def)
                  (scalar-type? descriptor)
                  (eq? (scalar-base descriptor) 'boolean)
                  (not (assq 'true (frame-slot (car env) 0))))
         (define-object! 'false (make-cell descriptor #f #f) env)
         (define-object! 'true (make-cell descriptor #f #t) env))
       (if (enum-type? descriptor)
           (let loop ((literals (enum-literals descriptor)) (i 0))
             (when (pair? literals)
               (when (symbol? (car literals))
                 (define-object! (car literals)
                                 (make-cell descriptor #f
                                            (make-enum-value descriptor i))
                                 env))
               (loop (cdr literals) (+ i 1)))))
       (when (access-type? descriptor)
         (register-access-type-level! descriptor)
         (register-access-type-owner! descriptor (car env)))
       (let ((aspects (if (>= (length decl) 4) (cadddr decl) '())))
         (let ((convention (assq 'convention aspects)))
           (when (and (array-type? descriptor)
                      convention
                      (let ((v (cdr convention)))
                        (and (pair? v)
                             (eq? (car v) 'name)
                             (eq? (cadr v) 'fortran))))
             (unless (memq name *fortran-array-types*)
               (set! *fortran-array-types*
                     (cons name *fortran-array-types*)))))
         (let ((default-aspect (assq 'default_value aspects)))
           (when default-aspect
             (set! *type-default-values*
                   (cons (cons name (eval-expr (cdr default-aspect) env))
                         *type-default-values*))))
         (let ((component-aspect
                (assq 'default_component_value aspects)))
           (when component-aspect
             (set! *type-default-component-values*
                   (cons (cons name
                               (eval-expr (cdr component-aspect) env))
                         *type-default-component-values*))))
         (let ((predicate-aspect (or (assq 'static_predicate aspects)
                                     (assq 'dynamic_predicate aspects))))
           (when predicate-aspect
             (install-static-predicates! descriptor descriptor
                                          aspects env name)))
         (let ((deref-aspect (assq 'implicit_dereference aspects)))
           (when deref-aspect
             (let* ((raw (cdr deref-aspect))
                    (field (cond ((and (pair? raw) (eq? (car raw) 'name))
                                  (cadr raw))
                                 ((symbol? raw) raw)
                                 (else #f))))
               (when field
                 (set! *implicit-dereference-discriminants*
                       (cons (cons name field)
                             *implicit-dereference-discriminants*)))))))))
    ((subtype-decl)
     (let* ((name (cadr decl))
            (base (resolve-type-spec (caddr decl) env))
            (low-expr (cadddr decl))
            (high-expr (car (cddddr decl)))
            (digits-expr (cadr (cddddr decl)))
            (delta-expr (caddr (cddddr decl)))
            (aspects (if (>= (length decl) 8) (list-ref decl 7) '()))
            (low (if low-expr (eval-expr low-expr env)
                     (if (scalar-type? base) (scalar-low base) #f)))
            (high (if high-expr (eval-expr high-expr env)
                      (if (scalar-type? base) (scalar-high base) #f)))
            (low (if (and low (scalar-type? base)
                          (eq? (scalar-base base) 'integer)
                          (exact-rational? low))
                     (coerce-integral-exact low) low))
            (high (if (and high (scalar-type? base)
                           (eq? (scalar-base base) 'integer)
                           (exact-rational? high))
                      (coerce-integral-exact high) high))
            (low (if (and low (scalar-type? base)
                          (eq? (scalar-base base) 'float))
                     (asan-flonum-if-number low) low))
            (high (if (and high (scalar-type? base)
                           (eq? (scalar-base base) 'float))
                      (asan-flonum-if-number high) high))
            (digits (if digits-expr
                        (let ((d (eval-expr digits-expr env)))
                          (if (box-value? d) #f d))
                        #f))
            (delta (if delta-expr
                       (let ((d (eval-expr delta-expr env)))
                         (if (box-value? d)
                             #f
                             (asan-flonum-if-number d)))
                       #f)))
       (cond
         ((enum-type? base)
          (let ((low-index (if low (enum-value-index low) (enum-low base)))
                (high-index (if high (enum-value-index high) (enum-high base))))
            (define-type! name
                         (make-enum-subtype name (enum-literals base)
                                            low-index high-index
                                            (enum-base-name base))
                         env)))
         ((scalar-type? base)
          (if (eq? (scalar-base base) 'float)
              (define-type! name
                           (make-scalar-float-full
                            name
                            (or low (scalar-low base))
                            (or high (scalar-high base))
                            (scalar-base-low base) (scalar-base-high base)
                            (or digits (scalar-digits base))
                            (scalar-base-digits base)
                            (or delta (scalar-delta base))
                            (scalar-base-delta base))
                           env)
              (define-type! name
                           (make-scalar-type-constrained
                            name (scalar-base base) low high
                            (scalar-base-low base) (scalar-base-high base))
                           env)))
         ((array-type? base)
          (let ((desc
                 (make-array-type-dims
                  (array-base-name base)
                  (array-index-name base)
                  (or low (array-low base))
                  (or high (array-high base))
                  (array-element-type base)
                  (array-base-name base)
                  (array-type-dims base))))
            (set! *array-subtype-descriptors*
                  (cons desc *array-subtype-descriptors*))
            (define-type! name desc env)))
         ((string-type? base)
          (define-type! name
                       (make-string-type name
                                         (or low (string-low base) 1)
                                         (or high (string-high base)))
                       env))
         ((access-type? base)
          (let ((desc (make-access-type (type-name base)
                                        (access-type-designated base))))
            (define-type! name desc env)
            (let ((owner (access-type-owner-frame base)))
              (when owner
                (register-access-type-owner! desc owner)))))
         (else
          ;; Only keep a distinct descriptor when this subtype adds its own
          ;; predicate; otherwise preserve the base descriptor identity (which
          ;; carries tagged/specialized record mappings).
          (if (or (assq 'static_predicate aspects)
                  (assq 'dynamic_predicate aspects))
              (let ((copy (append base '())))
                (when (private-type? base)
                  (set! *private-subtype-copies*
                        (cons (cons copy base) *private-subtype-copies*)))
                (define-type! name copy env))
              (define-type! name base env))))
       (let ((desc (guard (e (#t #f)) (lookup-type name env))))
         (when desc
           (install-static-predicates! desc base aspects env name)
           (when (access-type? desc)
             (register-access-type-level! desc))))
       (let ((base-default (type-default-value (type-name base))))
         (when (and base-default (not (type-default-value name)))
           (set! *type-default-values*
                 (cons (cons name base-default) *type-default-values*))))))
    ((subprogram-instantiation)
     (let* ((name (cadr decl))
            (target-name (cadddr decl))
            (suffix (or (symbol-last-suffix target-name) target-name)))
       (cond
        ((eq? suffix 'unchecked_conversion)
         (let* ((actual-specs (car (cddddr decl)))
                (source-type (resolve-type-spec (car actual-specs) env))
                (target-type (resolve-type-spec (cadr actual-specs) env))
                (converter
                 (builtin
                  (string-append "unchecked_conversion."
                                 (symbol->string name))
                  (lambda (args)
                    (unchecked-convert-value source-type target-type
                                             (car args))))))
           (define-proc! name converter env)))
        ((eq? suffix 'unchecked_deallocation)
         (let* ((actual-specs (car (cddddr decl)))
                (find-named
                 (lambda (wanted)
                   (let loop ((as actual-specs))
                     (cond ((null? as) #f)
                           ((and (pair? (car as))
                                 (eq? (car (car as)) 'generic-actual)
                                 (eq? (cadr (car as)) wanted))
                            (car as))
                           (else (loop (cdr as)))))))
                (object-spec
                 (or (find-named 'object)
                     (and (pair? actual-specs) (car actual-specs))))
                (name-spec
                 (or (find-named 'name)
                     (and (pair? actual-specs)
                          (pair? (cdr actual-specs))
                          (cadr actual-specs))))
                (access-type
                 (if name-spec
                     (resolve-type-spec
                      (generic-type-actual-spec name-spec) env)
                     (make-access-type
                      (fresh-anonymous-type-name) #f)))
                (designated-type
                 (if object-spec
                     (resolve-type-spec
                      (generic-type-actual-spec object-spec) env)
                     (access-type-designated access-type))))
           (unless (access-type? access-type)
             (ada-internal-error
              "Unchecked_Deallocation Name actual must be an access type"))
           (define-proc!
            name
            (make-procedure
             name
             (list (list 'x 'in-out access-type #f))
             #f '() (list 'unchecked-deallocate designated-type) env)
            env)))
        ((memq suffix '(equal_case_insensitive less_case_insensitive))
           (define-proc!
            name
            (builtin (string-append "case_insensitive."
                                    (symbol->string suffix))
                     (lambda (args)
                       (if (eq? suffix 'equal_case_insensitive)
                           (equal-case-insensitive (car args) (cadr args))
                           (less-case-insensitive (car args) (cadr args)))))
            env))
        (else
           (let* ((actual-specs (car (cddddr decl)))
                  (generic-formals
                   (let ((entry (or (assq target-name *generic-subprogram-formals*)
                                    (let ((suffix (symbol-last-suffix target-name)))
                                      (and suffix
                                           (assq suffix
                                                 *generic-subprogram-formals*))))))
                     (and entry (cdr entry))))
                  (object-specs
                   (utf-filter (lambda (spec)
                                 (eq? (car spec) 'generic-actual))
                               actual-specs))
                  (type-specs
                   (utf-filter (lambda (spec)
                                 (not (memq (car spec)
                                            '(generic-actual
                                              generic-actual-value))))
                               actual-specs))
                  (object-bindings
                   (if generic-formals
                       '()
                       (map (lambda (spec)
                              (cons (cadr spec)
                                    (eval-expr (caddr spec) env)))
                            object-specs)))
                  (target (or (lookup-proc target-name env)
                              (ada-internal-error
                               (string-append "generic subprogram not found: "
                                              (symbol->string target-name))))))
       (if (overload-set? target)
           (let ((templates
                  (let loop ((ps (overload-set-procs target)) (acc '()))
                    (cond
                      ((null? ps) (reverse acc))
                      ((let ((profile
                              (append (map (lambda (p) (type-name (caddr p)))
                                           (procedure-params (car ps)))
                                      (let ((r (procedure-return (car ps))))
                                        (if r (list (type-name r)) '())))))
                         (any (lambda (n)
                                (memq n *generic-formal-type-names*))
                              profile))
                       (loop (cdr ps) (cons (car ps) acc)))
                      (else (loop (cdr ps) acc))))))
             (if (null? templates)
                 (if generic-formals
                     (let loop ((ps (overload-set-procs target))
                                (fallback #f))
                       (cond ((null? ps)
                              (if fallback
                                  (set! target fallback)
                                  (ada-internal-error
                                   "no generic template found")))
                             ((and (procedure-value? (car ps))
                                   (not (procedure-forward? (car ps))))
                              (set! target (car ps)))
                             ((and (not fallback)
                                   (procedure-value? (car ps)))
                              (loop (cdr ps) (car ps)))
                             (else (loop (cdr ps) fallback))))
                     (ada-internal-error "no generic template found"))
                 (set! target (car templates)))))
       (if generic-formals
           (subprogram-instance-from-formals target generic-formals
                                             actual-specs env name)
           (subprogram-instance
            target
            (map (lambda (spec) (resolve-type-spec spec env)) type-specs)
            env name object-bindings)))))))
    ((subprogram-rename)
     (let* ((name (cadr decl))
            (params (resolve-params (cadddr decl) env))
            (ret (let ((r (car (cddddr decl))))
                   (if r (resolve-type-spec r env) #f)))
            (target-name (list-ref decl 5))
            (prefixed
             (and (symbol? target-name)
                  (prefixed-view-bound-procedure
                   target-name env (list params ret))))
            (target (or (compatible-rename-target
                         (lookup-proc target-name env) params ret)
                        (let ((op (dotted-operator-suffix target-name)))
                          (and op (list 'operator op)))
                        (let ((suffix (symbol-last-suffix target-name)))
                          (and suffix
                               (compatible-rename-target
                                (lookup-proc suffix env) params ret)))
                        (and (lookup-object target-name env)
                             (list 'object-rename target-name))
                        (let* ((prefix (and (symbol? target-name)
                                            (package-parent-name target-name)))
                               (suffix (and prefix
                                            (symbol-last-suffix target-name)))
                               (location (and prefix (lookup-object prefix env))))
                          (and location
                               (task-value? (location-get location))
                               (list 'task-entry-rename prefix suffix)))
                        (and (not prefixed)
                             (ada-internal-error
                              (string-append "renamed subprogram not found: "
                                             (symbol->string target-name)))))))
       (let ((new-proc
              (if prefixed
                  (make-procedure
                   name params ret '()
                   (procedure-body prefixed) env)
                  (make-procedure
                   name params ret '()
                   (if (and (pair? target)
                            (eq? (car target) 'object-rename))
                       target
                       (list 'rename target))
                   env))))
         (let ((primitive-type
                (or (primitive-override-type name params ret env)
                    (operator-primitive-type name params ret))))
           (when primitive-type
             (mark-primitive! new-proc primitive-type)))
         (define-proc! name new-proc env))))
    ((subprogram)
     (let* ((name (cadr decl))
            (params (resolve-params (cadddr decl) env))
            (ret (let ((r (car (cddddr decl))))
                   (if r (resolve-type-spec r env) #f)))
            (decls (cadr (cddddr decl)))
            (body (caddr (cddddr decl)))
            (existing (lookup-proc-local name env))
            (primitive-type (or (primitive-override-type name params ret env)
                                (operator-primitive-type name params ret))))
       (cond
         ((and existing (procedure-forward? existing))
          (procedure-complete! existing params ret decls body))
         ((and (overload-set? existing)
               (let loop ((ps (overload-set-procs existing)))
                 (cond ((null? ps) #f)
                       ((and (procedure-forward? (car ps))
                             (procedure-profile-matches? (car ps) params ret))
                        (procedure-complete! (car ps) params ret decls body)
                        #t)
                       (else (loop (cdr ps)))))))
         (else
          (let ((new-proc (make-procedure name params ret decls body env)))
            (when primitive-type
              (mark-primitive! new-proc primitive-type))
            (define-proc! name new-proc env))))))
    ((subprogram-forward)
     (let* ((name (cadr decl))
            (params (resolve-params (cadddr decl) env))
            (ret (let ((r (car (cddddr decl))))
                   (if r (resolve-type-spec r env) #f))))
       (let ((new-proc (make-procedure name params ret '() '() env)))
         (let ((primitive-type
                (or (primitive-override-type name params ret env)
                    (operator-primitive-type name params ret))))
           (when primitive-type
             (mark-primitive! new-proc primitive-type))
           (define-proc! name new-proc env)))))
    ((private-part)
     (let ((saved *private-scope*))
       (set! *private-scope* #t)
       (exec-declarations (cadr decl) env)
       (set! *private-scope* saved)))
    ((priority-pragma)
     (let ((value (eval-expr (cadr decl) env)))
       (set-current-priority! value)))
    ((assertion-policy-decl)
     (for-each
      (lambda (entry)
        (let ((key (car entry))
              (value (cdr entry)))
          (case key
            ((all)
             (set! *static-predicate-policy* value)
             (set! *dynamic-predicate-policy* value)
             (set! *assert-check-policy* value))
            ((assert)
             (set! *assert-check-policy* value))
            ((static_predicate)
             (set! *static-predicate-policy* value))
            ((dynamic_predicate)
             (set! *dynamic-predicate-policy* value))
            ((predicate)
             (set! *static-predicate-policy* value)
             (set! *dynamic-predicate-policy* value))
            (else #f))))
      (cadr decl)))
    ((incomplete-type-decl)
     (define-type! (cadr decl) (make-private-type (cadr decl)) env))
    ((extension-private-def)
     (define-type! (cadr decl) (make-private-type (cadr decl)) env))
    ((generic-object-decl generic-subprogram-decl generic-package-decl)
     (if #f #f))
    ((task-type-decl)
     (let* ((progenitors (if (>= (length decl) 4) (cadddr decl) '()))
            (raw-discs (if (>= (length decl) 5) (list-ref decl 4) '()))
            (priority-expr (if (>= (length decl) 6) (list-ref decl 5) #f))
            (discriminants (resolve-task-discriminants raw-discs env))
            (interfaces
             (apply append
                    (map (lambda (p)
                           (let ((pt (resolve-type-spec p env)))
                             (cons (type-name pt)
                                   (or (interfaces-of (type-name pt)) '()))))
                         progenitors))))
       (register-type-interfaces! (cadr decl) interfaces)
       (when priority-expr
         (set! *task-type-priorities*
               (cons (cons (cadr decl) (eval-expr priority-expr env))
                     *task-type-priorities*)))
       (define-type! (cadr decl)
                     (make-task-type (cadr decl) (caddr decl)
                                     discriminants '()) env)))
    ((task-decl)
     (let* ((raw-discs (if (>= (length decl) 4) (cadddr decl) '()))
            (priority-expr (if (>= (length decl) 5) (list-ref decl 4) #f))
            (discriminants (resolve-task-discriminants raw-discs env))
            (type (make-task-type (cadr decl) (caddr decl)
                                  discriminants '()))
            (task (make-task-value type)))
       (when priority-expr
         (set! *task-type-priorities*
               (cons (cons (cadr decl) (eval-expr priority-expr env))
                     *task-type-priorities*)))
       (task-value-set-priority!
        task (if priority-expr (eval-expr priority-expr env)
                 (current-priority)))
       (define-object! (cadr decl)
                       (make-cell type #t task)
                       env)
       (register-task-owner! task (car env))))
    ((task-body-decl)
     (let* ((name (cadr decl))
            (info (vector (caddr decl) (cadddr decl) env)))
       (set! *task-bodies* (cons (cons name info) *task-bodies*))
       (let* ((declared-type (lookup-type name env))
              (object-location (lookup-object name env))
              (object-value (and object-location
                                 (location-get object-location)))
              (type (or declared-type
                        (and (task-value? object-value)
                             (task-value-type object-value)))))
         (when (and type (task-type? type)
                    (null? (task-type-entries type))
                    (null? (task-type-discriminants type))
                    (not (assq name *task-type-priorities*)))
           (cond
             ((and (task-value? object-value)
                   (not (task-value-done? object-value))
                   *current-task*)
              (defer-task-activation! *current-task* object-value))
             ((and (not object-value) (not *current-task*))
              ;; Preserve eager elaboration for standalone task-type bodies
              ;; declared outside an active task (allocator activation order
              ;; tests depend on this).
              (let ((task-env (cons (make-frame) env)))
                (exec-declarations (caddr decl) task-env)
                (execute-body (cadddr decl) task-env))))))))
    ((generic-declaration)
     (let* ((formals (cadr decl))
            (unit (caddr decl)))
       (for-each
        (lambda (formal)
          (cond
            ((and (pair? formal) (eq? (car formal) 'generic-package-decl))
             (install-placeholder-formal-package! formal env))
            ((and (pair? formal)
                  (memq (car formal)
                        '(use-clause use-type-clause use-all-type-clause)))
             #f)
            (else (exec-declaration formal env))))
        formals)
       (for-each
        (lambda (formal)
          (when (and (pair? formal)
                     (eq? (car formal) 'use-clause))
            (import-package! (cadr formal) (car env) env)))
        formals)
       (cond
         ((eq? (car unit) 'package-spec)
          (register-generic-package-template! (cadr unit) formals unit))
         ((eq? (car unit) 'generic-rename)
          (let* ((name (caddr unit))
                 (target-name (cadddr unit))
                 (target (or (lookup-proc target-name env)
                             (let ((suffix (symbol-last-suffix target-name)))
                               (and suffix (lookup-proc suffix env)))
                             (ada-internal-error
                              (string-append
                               "generic renamed subprogram not found: "
                               (symbol->string target-name)))))
                 (target-formals
                  (let ((entry (or (assq target-name
                                         *generic-subprogram-formals*)
                                   (let ((suffix (symbol-last-suffix
                                                  target-name)))
                                     (and suffix
                                          (assq suffix
                                                *generic-subprogram-formals*))))))
                    (and entry (cdr entry)))))
            (define-proc! name target env)
            (set! *generic-subprogram-formals*
                  (cons (cons name target-formals)
                        *generic-subprogram-formals*))))
         (else
          (exec-declaration unit env)
          (if (memq (car unit)
                    '(subprogram subprogram-forward subprogram-rename))
              (let* ((registered-formals
                      (if (and (null? formals)
                               (eq? (car unit) 'subprogram-rename)
                               (>= (length unit) 6))
                          (let* ((target-name (list-ref unit 5))
                                 (entry (or (assq target-name
                                                  *generic-subprogram-formals*)
                                            (let ((suffix
                                                   (symbol-last-suffix
                                                    target-name)))
                                              (and suffix
                                                   (assq suffix
                                                         *generic-subprogram-formals*))))))
                            (if entry (cdr entry) formals))
                          formals)))
                (set! *generic-subprogram-formals*
                      (cons (cons (cadr unit) registered-formals)
                            *generic-subprogram-formals*))))))))
    ((package-instantiation)
     (let* ((name (cadr decl))
            (target (caddr decl))
            (resolved (or (expand-package-alias target) target))
            (actual-specs (cadddr decl)))
       (cond
        ((eq? (symbol-last-suffix resolved) 'generic_bounded_length)
         (let* ((frame (make-frame))
                (max (bounded-length-actual actual-specs env))
                (wide-kind
                 (cond
                   ((memq resolved
                          '(ada.strings.wide_wide_bounded.generic_bounded_length
                            wide_wide_bounded.generic_bounded_length))
                    'wide-wide)
                   ((memq resolved
                          '(ada.strings.wide_bounded.generic_bounded_length
                            wide_bounded.generic_bounded_length))
                    'wide)
                   (else #f))))
           (install-bounded-package! name max frame env wide-kind)))
        ((or (eq? target 'editing.decimal_output)
             (eq? target 'ada.text_io.editing.decimal_output)
             (eq? target 'decimal_output))
           (let* ((frame (make-frame))
                  (num-type
                   (resolve-decimal-num-type
                    (decimal-output-num-actual actual-specs) env))
                  (currency (decimal-output-option
                             actual-specs 'default_currency "$" env))
                  (fill (decimal-output-option
                         actual-specs 'default_fill #\* env))
                  (separator (decimal-output-option
                              actual-specs 'default_separator #\, env))
                  (radix (decimal-output-option
                          actual-specs 'default_radix_mark #\. env)))
             (install-decimal-output-instance! name num-type frame
                                               currency fill separator radix)
             (register-package-frame! name frame)
             (mirror-package! name frame env)))
        ((or (eq? resolved 'generic_complex_types)
             (eq? (symbol-last-suffix resolved) 'generic_complex_types))
         (let* ((frame (make-frame))
                (real-type
                 (resolve-generic-float-actual actual-specs env)))
           (install-complex-types-package! name frame env real-type)))
        ((or (eq? resolved 'generic_complex_elementary_functions)
             (eq? (symbol-last-suffix resolved)
                  'generic_complex_elementary_functions))
         (let* ((frame (make-frame))
                (package-name (actual-package-name actual-specs env)))
           (install-generic-complex-elementary-package!
            name frame env package-name)))
        ((or (eq? resolved 'ada.text_io.complex_io)
             (eq? resolved 'complex_io)
             (eq? (symbol-last-suffix resolved) 'complex_io))
         (let* ((frame (make-frame))
                (package-name (actual-package-name actual-specs env)))
           (install-generic-complex-io-package!
            name frame env package-name)))
        ((or (eq? resolved 'ada.text_io.bounded_io)
             (eq? resolved 'bounded_io)
             (eq? (symbol-last-suffix resolved) 'bounded_io))
         (let* ((frame (make-frame))
                (package-name (actual-package-name actual-specs env)))
           (install-bounded-io-package! name frame env package-name)))
        ((or (eq? resolved 'generic_sorting)
             (eq? (symbol-last-suffix resolved) 'generic_sorting))
         (let* ((frame (make-frame))
                (parent-name (package-parent-name resolved))
                (parent-resolved (or (expand-package-alias parent-name)
                                     parent-name))
                (less-spec (container-actual-spec actual-specs '< 0))
                (less-expr (and less-spec (generic-actual-expression less-spec)))
                (comparator (container-comparator-symbol less-expr)))
           (install-vector-sorting-package!
            name frame env parent-resolved comparator)))
        ((or (eq? resolved 'ada.containers.ordered_sets.generic_keys)
             (eq? (symbol-last-suffix resolved) 'generic_keys))
         (let* ((frame (make-frame))
                (parent-name (package-parent-name resolved))
                (parent-resolved (or (expand-package-alias parent-name)
                                     parent-name))
                (key-spec (container-actual-spec actual-specs 'key_type 0))
                (key-fn-spec (container-actual-spec actual-specs 'key 1))
                (less-spec (container-actual-spec actual-specs '< 2))
                (eq-spec (container-actual-spec actual-specs '= 3))
                (key-type (resolve-type-spec
                           (generic-type-actual-spec key-spec) env))
                (key-proc (or (generic-actual-function-procedure key-fn-spec env)
                              (ada-internal-error
                               "Generic_Keys needs a Key function actual")))
                (key-fn
                 (lambda (value)
                   (eval-procedure-call
                    key-proc
                    (list (list 'pos
                                (list 'pref-location
                                      (make-cell #f #f value))))
                    env)))
                (less-comparator
                 (if less-spec
                     (container-comparator-symbol
                      (generic-actual-expression less-spec))
                     '<))
                (eq-comparator
                 (if eq-spec
                     (container-comparator-symbol
                      (generic-actual-expression eq-spec))
                     '=)))
           (install-generic-keys-package!
            name frame env parent-resolved key-type key-fn
            less-comparator eq-comparator)))
        ((or (eq? resolved 'ada.containers.synchronized_queue_interfaces)
             (eq? (symbol-last-suffix resolved) 'synchronized_queue_interfaces))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-queue-interface-package! name frame env element-type)))
        ((or (eq? resolved 'ada.containers.unbounded_synchronized_queues)
             (eq? (symbol-last-suffix resolved) 'unbounded_synchronized_queues))
         (let* ((frame (make-frame))
                (iface-spec (container-actual-spec actual-specs 'queue_interfaces 0))
                (iface-name (queue-actual-package-name iface-spec)))
           (install-queue-package!
            name frame env iface-name #f #f #f #f #f #f)))
        ((or (eq? resolved 'ada.containers.bounded_synchronized_queues)
             (eq? (symbol-last-suffix resolved) 'bounded_synchronized_queues))
         (let* ((frame (make-frame))
                (iface-spec (container-actual-spec actual-specs 'queue_interfaces 0))
                (iface-name (queue-actual-package-name iface-spec))
                (cap-spec (container-actual-spec actual-specs 'default_capacity 1))
                (capacity (and cap-spec
                               (eval-expr (generic-actual-expression cap-spec) env))))
           (install-queue-package!
            name frame env iface-name #t capacity #f #f #f #f)))
        ((or (eq? resolved 'ada.containers.unbounded_priority_queues)
             (eq? (symbol-last-suffix resolved) 'unbounded_priority_queues))
         (let* ((frame (make-frame))
                (iface-spec (container-actual-spec actual-specs 'queue_interfaces 0))
                (iface-name (queue-actual-package-name iface-spec))
                (priority-spec (container-actual-spec actual-specs 'queue_priority 1))
                (get-prio-spec (container-actual-spec actual-specs 'get_priority 2))
                (before-spec (container-actual-spec actual-specs 'before 3))
                (priority-type (and priority-spec
                                    (resolve-type-spec
                                     (generic-type-actual-spec priority-spec) env)))
                (get-proc (and get-prio-spec
                               (generic-actual-function-procedure
                                get-prio-spec env)))
                (element-type (queue-interface-element-type iface-name))
                (priority-fn (and get-proc
                                  (container-hash-function-closure
                                   get-proc (or element-type #f) env)))
                (before (if before-spec
                            (container-comparator-symbol
                             (generic-actual-expression before-spec))
                            '<)))
           (install-queue-package!
            name frame env iface-name #f #f #t priority-type
            priority-fn before)))
        ((or (eq? resolved 'ada.containers.bounded_priority_queues)
             (eq? (symbol-last-suffix resolved) 'bounded_priority_queues))
         (let* ((frame (make-frame))
                (iface-spec (container-actual-spec actual-specs 'queue_interfaces 0))
                (iface-name (queue-actual-package-name iface-spec))
                (priority-spec (container-actual-spec actual-specs 'queue_priority 1))
                (get-prio-spec (container-actual-spec actual-specs 'get_priority 2))
                (before-spec (container-actual-spec actual-specs 'before 3))
                (cap-spec (container-actual-spec actual-specs 'default_capacity 4))
                (capacity (and cap-spec
                               (eval-expr (generic-actual-expression cap-spec) env)))
                (priority-type (and priority-spec
                                    (resolve-type-spec
                                     (generic-type-actual-spec priority-spec) env)))
                (get-proc (and get-prio-spec
                               (generic-actual-function-procedure
                                get-prio-spec env)))
                (element-type (queue-interface-element-type iface-name))
                (priority-fn (and get-proc
                                  (container-hash-function-closure
                                   get-proc (or element-type #f) env)))
                (before (if before-spec
                            (container-comparator-symbol
                             (generic-actual-expression before-spec))
                            '<)))
           (install-queue-package!
            name frame env iface-name #t capacity #t priority-type
            priority-fn before)))
        ((or (eq? resolved 'ada.containers.indefinite_hashed_sets)
             (eq? (symbol-last-suffix resolved) 'indefinite_hashed_sets))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (hash-spec (container-actual-spec actual-specs 'hash 1))
                (eq-spec (container-actual-spec actual-specs 'equivalent_elements 2))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (hash-proc (and hash-spec
                                (generic-actual-function-procedure hash-spec env)))
                (eq-proc (and eq-spec
                              (generic-actual-function-procedure eq-spec env)))
                (hash-fn (if hash-proc
                             (container-hash-function-closure
                              hash-proc element-type env)
                             (lambda (v) 0)))
                (eq-comparator
                 (cond
                   (eq-proc
                    (container-function-value-closure
                     eq-proc element-type env))
                   (eq-spec
                    (container-comparator-symbol
                     (generic-actual-expression eq-spec)))
                   (else '=))))
           (install-hashed-sets-package!
            name frame env element-type eq-comparator hash-fn)))
        ((or (eq? resolved 'ada.containers.bounded_hashed_sets)
             (eq? (symbol-last-suffix resolved) 'bounded_hashed_sets))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (hash-spec (container-actual-spec actual-specs 'hash 1))
                (eq-spec (container-actual-spec actual-specs 'equivalent_elements 2))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (hash-proc (and hash-spec
                                (generic-actual-function-procedure hash-spec env)))
                (eq-proc (and eq-spec
                              (generic-actual-function-procedure eq-spec env)))
                (hash-fn (if hash-proc
                             (container-hash-function-closure
                              hash-proc element-type env)
                             (lambda (v) 0)))
                (eq-comparator
                 (cond
                   (eq-proc
                    (container-function-value-closure
                     eq-proc element-type env))
                   (eq-spec
                    (container-comparator-symbol
                     (generic-actual-expression eq-spec)))
                   (else '=))))
           (install-bounded-hashed-sets-package!
            name frame env element-type eq-comparator hash-fn)))
        ((or (eq? resolved 'ada.containers.hashed_sets)
             (eq? (symbol-last-suffix resolved) 'hashed_sets))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (hash-spec (container-actual-spec actual-specs 'hash 1))
                (eq-spec (container-actual-spec actual-specs 'equivalent_elements 2))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (hash-proc (and hash-spec
                                (generic-actual-function-procedure hash-spec env)))
                (eq-proc (and eq-spec
                              (generic-actual-function-procedure eq-spec env)))
                (hash-fn (if hash-proc
                             (container-hash-function-closure
                              hash-proc element-type env)
                             (lambda (v) 0)))
                (eq-comparator
                 (cond
                   (eq-proc
                    (container-function-value-closure
                     eq-proc element-type env))
                   (eq-spec
                    (container-comparator-symbol
                     (generic-actual-expression eq-spec)))
                   (else '=))))
           (install-hashed-sets-package!
            name frame env element-type eq-comparator hash-fn)))
        ((or (eq? resolved 'ada.containers.indefinite_ordered_sets)
             (eq? (symbol-last-suffix resolved) 'indefinite_ordered_sets))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (less-spec (container-actual-spec actual-specs '< 1))
                (eq-spec (container-actual-spec actual-specs '= 2))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (less-comparator
                 (if less-spec
                     (container-comparator-symbol
                      (generic-actual-expression less-spec))
                     '<))
                (eq-comparator
                 (if eq-spec
                     (container-comparator-symbol
                      (generic-actual-expression eq-spec))
                     '=)))
           (install-ordered-sets-package!
            name frame env element-type less-comparator eq-comparator)))
        ((or (eq? resolved 'ada.containers.bounded_ordered_sets)
             (eq? (symbol-last-suffix resolved) 'bounded_ordered_sets))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (less-spec (container-actual-spec actual-specs '< 1))
                (eq-spec (container-actual-spec actual-specs '= 2))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (less-comparator
                 (if less-spec
                     (container-comparator-symbol
                      (generic-actual-expression less-spec))
                     '<))
                (eq-comparator
                 (if eq-spec
                     (container-comparator-symbol
                      (generic-actual-expression eq-spec))
                     '=)))
           (install-bounded-sets-package!
            name frame env element-type less-comparator eq-comparator)))
        ((or (eq? resolved 'ada.containers.ordered_sets)
             (eq? (symbol-last-suffix resolved) 'ordered_sets))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (less-spec (container-actual-spec actual-specs '< 1))
                (eq-spec (container-actual-spec actual-specs '= 2))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (less-comparator
                 (if less-spec
                     (container-comparator-symbol
                      (generic-actual-expression less-spec))
                     '<))
                (eq-comparator
                 (if eq-spec
                     (container-comparator-symbol
                      (generic-actual-expression eq-spec))
                     '=)))
           (install-ordered-sets-package!
            name frame env element-type less-comparator eq-comparator)))
        ((or (eq? resolved 'ada.containers.bounded_doubly_linked_lists)
             (eq? (symbol-last-suffix resolved) 'bounded_doubly_linked_lists))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-bounded-list-package! name frame env element-type)))
        ((or (eq? resolved 'ada.containers.indefinite_doubly_linked_lists)
             (eq? (symbol-last-suffix resolved) 'indefinite_doubly_linked_lists))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-list-package! name frame env element-type)))
        ((or (eq? resolved 'ada.containers.doubly_linked_lists)
             (eq? (symbol-last-suffix resolved) 'doubly_linked_lists))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-list-package! name frame env element-type)))
        ((or (eq? resolved 'ada.containers.bounded_ordered_maps)
             (eq? (symbol-last-suffix resolved) 'bounded_ordered_maps))
         (let* ((frame (make-frame))
                (key-spec (container-actual-spec actual-specs 'key_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (less-spec (container-actual-spec actual-specs '< 2))
                (eq-spec (container-actual-spec actual-specs '= 3))
                (key-type (resolve-type-spec
                           (generic-type-actual-spec key-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (less-comparator
                 (if less-spec
                     (container-comparator-symbol
                      (generic-actual-expression less-spec))
                     '<))
                (eq-comparator
                 (if eq-spec
                     (container-comparator-symbol
                      (generic-actual-expression eq-spec))
                     '=)))
           (install-bounded-maps-package!
            name frame env key-type element-type
            less-comparator eq-comparator)))
        ((or (eq? resolved 'ada.containers.bounded_hashed_maps)
             (eq? (symbol-last-suffix resolved) 'bounded_hashed_maps))
         (let* ((frame (make-frame))
                (key-spec (container-actual-spec actual-specs 'key_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (hash-spec (container-actual-spec actual-specs 'hash 2))
                (eq-spec (container-actual-spec actual-specs 'equivalent_keys 3))
                (key-type (resolve-type-spec
                           (generic-type-actual-spec key-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (hash-proc (and hash-spec
                                (generic-actual-function-procedure
                                 hash-spec env)))
                (eq-proc (and eq-spec
                              (generic-actual-function-procedure eq-spec env)))
                (hash-fn (if hash-proc
                             (container-hash-function-closure
                              hash-proc key-type env)
                             (lambda (v) 0)))
                (eq-comparator
                 (cond
                   (eq-proc
                    (container-function-value-closure
                     eq-proc key-type env))
                   (eq-spec
                    (container-comparator-symbol
                     (generic-actual-expression eq-spec)))
                   (else '=))))
           (install-bounded-hashed-maps-package!
            name frame env key-type element-type
            eq-comparator hash-fn)))
        ((or (eq? resolved 'ada.containers.indefinite_hashed_maps)
             (eq? (symbol-last-suffix resolved) 'indefinite_hashed_maps))
         (let* ((frame (make-frame))
                (key-spec (container-actual-spec actual-specs 'key_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (hash-spec (container-actual-spec actual-specs 'hash 2))
                (eq-spec (container-actual-spec actual-specs 'equivalent_keys 3))
                (key-type (resolve-type-spec
                           (generic-type-actual-spec key-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (hash-proc (and hash-spec
                                (generic-actual-function-procedure
                                 hash-spec env)))
                (eq-proc (and eq-spec
                              (generic-actual-function-procedure eq-spec env)))
                (hash-fn (if hash-proc
                             (container-hash-function-closure
                              hash-proc key-type env)
                             (lambda (v) 0)))
                (eq-comparator
                 (cond
                   (eq-proc
                    (container-function-value-closure
                     eq-proc key-type env))
                   (eq-spec
                    (container-comparator-symbol
                     (generic-actual-expression eq-spec)))
                   (else '=))))
           (install-hashed-maps-package!
            name frame env key-type element-type
            eq-comparator hash-fn)))
        ((or (eq? resolved 'ada.containers.hashed_maps)
             (eq? (symbol-last-suffix resolved) 'hashed_maps))
         (let* ((frame (make-frame))
                (key-spec (container-actual-spec actual-specs 'key_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (hash-spec (container-actual-spec actual-specs 'hash 2))
                (eq-spec (container-actual-spec actual-specs 'equivalent_keys 3))
                (key-type (resolve-type-spec
                           (generic-type-actual-spec key-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (hash-proc (and hash-spec
                                (generic-actual-function-procedure
                                 hash-spec env)))
                (eq-proc (and eq-spec
                              (generic-actual-function-procedure eq-spec env)))
                (hash-fn (if hash-proc
                             (container-hash-function-closure
                              hash-proc key-type env)
                             (lambda (v) 0)))
                (eq-comparator
                 (cond
                   (eq-proc
                    (container-function-value-closure
                     eq-proc key-type env))
                   (eq-spec
                    (container-comparator-symbol
                     (generic-actual-expression eq-spec)))
                   (else '=))))
           (install-hashed-maps-package!
            name frame env key-type element-type
            eq-comparator hash-fn)))
        ((or (eq? resolved 'ada.containers.bounded_vectors)
             (eq? (symbol-last-suffix resolved) 'bounded_vectors))
         (let* ((frame (make-frame))
                (index-spec (container-actual-spec actual-specs 'index_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (index-type (resolve-type-spec
                             (generic-type-actual-spec index-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-bounded-vectors-package!
            name frame env index-type element-type)))
        ((or (eq? resolved 'ada.containers.indefinite_ordered_maps)
             (eq? (symbol-last-suffix resolved) 'indefinite_ordered_maps))
         (let* ((frame (make-frame))
                (key-spec (container-actual-spec actual-specs 'key_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (less-spec (container-actual-spec actual-specs '< 2))
                (eq-spec (container-actual-spec actual-specs '= 3))
                (key-type (resolve-type-spec
                           (generic-type-actual-spec key-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (less-comparator
                 (if less-spec
                     (container-comparator-symbol
                      (generic-actual-expression less-spec))
                     '<))
                (eq-comparator
                 (if eq-spec
                     (container-comparator-symbol
                      (generic-actual-expression eq-spec))
                     '=)))
           (install-ordered-maps-package!
            name frame env key-type element-type
            less-comparator eq-comparator)))
        ((or (eq? resolved 'ada.containers.ordered_maps)
             (eq? (symbol-last-suffix resolved) 'ordered_maps))
         (let* ((frame (make-frame))
                (key-spec (container-actual-spec actual-specs 'key_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (less-spec (container-actual-spec actual-specs '< 2))
                (eq-spec (container-actual-spec actual-specs '= 3))
                (key-type (resolve-type-spec
                           (generic-type-actual-spec key-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (less-comparator
                 (if less-spec
                     (container-comparator-symbol
                      (generic-actual-expression less-spec))
                     '<))
                (eq-comparator
                 (if eq-spec
                     (container-comparator-symbol
                      (generic-actual-expression eq-spec))
                     '=)))
           (install-ordered-maps-package!
            name frame env key-type element-type
            less-comparator eq-comparator)))
        ((or (eq? resolved 'ada.containers.indefinite_multiway_trees)
             (eq? (symbol-last-suffix resolved) 'indefinite_multiway_trees))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-tree-package! name frame env element-type #f)))
        ((or (eq? resolved 'ada.containers.bounded_multiway_trees)
             (eq? (symbol-last-suffix resolved) 'bounded_multiway_trees))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-tree-package! name frame env element-type #t)))
        ((or (eq? resolved 'ada.containers.multiway_trees)
             (eq? (symbol-last-suffix resolved) 'multiway_trees))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-tree-package! name frame env element-type #f)))
        ((or (eq? resolved 'ada.containers.indefinite_holders)
             (eq? (symbol-last-suffix resolved) 'indefinite_holders))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-holder-package! name frame env element-type)))
        ((or (eq? resolved 'ada.containers.indefinite_vectors)
             (eq? (symbol-last-suffix resolved) 'indefinite_vectors))
         (let* ((frame (make-frame))
                (index-spec (container-actual-spec actual-specs 'index_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (index-type (resolve-type-spec
                             (generic-type-actual-spec index-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-vectors-package! name frame env index-type element-type)))
        ((or (eq? resolved 'ada.containers.vectors)
             (eq? (symbol-last-suffix resolved) 'vectors))
         (let* ((frame (make-frame))
                (index-spec (container-actual-spec actual-specs 'index_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (index-type (resolve-type-spec
                             (generic-type-actual-spec index-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-vectors-package! name frame env index-type element-type)))
        ((or (eq? resolved 'generic_elementary_functions)
             (eq? (symbol-last-suffix resolved)
                  'generic_elementary_functions))
         (let* ((frame (make-frame))
                (result-type
                 (resolve-generic-float-actual actual-specs env)))
           (install-generic-elementary-functions-package!
            name result-type frame env)))
        ((or (eq? resolved 'discrete_random)
             (eq? (symbol-last-suffix resolved) 'discrete_random))
         (let* ((frame (make-frame))
                (result-type
                 (resolve-discrete-random-actual actual-specs env)))
           (install-discrete-random-package! name result-type frame env)))
        ((memq (symbol-last-suffix resolved)
               '(enumeration_io integer_io modular_io float_io fixed_io decimal_io))
         (let* ((frame (make-frame))
                (suffix (symbol-last-suffix resolved))
                (actual (car actual-specs))
                (type (resolve-type-spec actual env)))
           (install-numeric-io-package! suffix type frame env)
           (register-package-frame! name frame)
           (mirror-package! name frame env)))
        (else
     (let* ((template
             (or (find-generic-package-template-resolved target)
                 (ada-internal-error
                  (string-append "unknown generic package "
                                 (symbol->string target)))))
            (formals (expand-generic-formals (vector-ref template 2)))
            (spec (vector-ref template 3))
            (body-decls (vector-ref template 4))
            (body-stmts (vector-ref template 5))
            (formal-frame (make-frame))
            (frame (make-frame))
            (ancestor-frames (package-ancestor-frames name))
            (penv (cons frame (cons formal-frame
                                    (append ancestor-frames env)))))
       (if (not (= (length formals) (length actual-specs)))
           (ada-internal-error "generic package actual count mismatch"))
       (for-each
        (lambda (formal actual-spec)
          (case (car formal)
            ((type)
             (define-in-frame! formal-frame 1 (cadr formal)
                               (resolve-type-spec
                                (generic-type-actual-spec actual-spec)
                                env)))
            ((subprogram)
             (let* ((expr (generic-actual-expression actual-spec))
                    (proc (resolve-generic-actual-subprogram expr env))
                    (profile-env (cons formal-frame env))
                    (matches?
                     (if (overload-set? proc)
                         (any (lambda (candidate)
                                (formal-subprogram-profile-matches?
                                 formal candidate profile-env))
                              (overload-set-procs proc))
                         (formal-subprogram-profile-matches?
                          formal proc profile-env))))
               (if (not matches?)
                   (ada-internal-error
                    (string-append
                     "generic actual subprogram '"
                     (symbol->string (cadr formal))
                     "' does not match formal profile")))
               (define-proc! (cadr formal) proc (list formal-frame))))
            ((package)
             (let* ((resolved
                     (resolve-generic-formal-package-actual
                      formal actual-spec env))
                    (pkg-frame (cadr resolved)))
               (mirror-package! (cadr formal) pkg-frame
                                (list formal-frame))
               (register-package-frame! (cadr formal) pkg-frame)
               (record-package-origin!
                (cadr formal)
                (or (package-instance-origin (car resolved))
                    (car resolved)))))
            (else
             (let* ((name (cadr formal))
                    (mode (caddr formal))
                    (type (resolve-type-spec (cadddr formal)
                                             (cons formal-frame env)))
                    (actual-expr (generic-actual-expression actual-spec)))
               (if (memq mode '(out in-out))
                   (define-object! name (eval-lvalue actual-expr env)
                                   (list formal-frame))
                   (let ((value
                          (copy-value
                           (require-type type
                                         (eval-expr-typed actual-expr env type)
                                         (symbol->string name)))))
                     (when (record-value? value)
                       (record-value-set-constrained! value #t))
                     (register-string-bound-for-type! type value)
                     (define-object! name
                                     (make-cell type
                                                (if (eq? mode 'in) #f #t)
                                                value)
                                     (list formal-frame))))))))
        formals actual-specs)
       ;; Use clauses in the generic formal part are visible throughout the
       ;; instantiated package.
       (for-each
        (lambda (formal)
          (when (and (pair? formal)
                     (eq? (car formal) 'use-clause))
            (import-package! (cadr formal) frame env)))
        (vector-ref template 2))
       ;; Generic formal types are visible as declarations of each instance
       ;; (for qualified names such as Instance.Element_Type and to make
       ;; formal-package visible parts include the template formal part).
       (for-each
        (lambda (formal)
          (when (and (pair? formal) (eq? (car formal) 'type))
            (let* ((fname (cadr formal))
                   (entry (frame-lookup-entry formal-frame 1 fname)))
              (when entry
                (define-in-frame! frame 1 fname (cdr entry))))))
        formals)
       (register-package-frame! name frame)
       (apply-use-clauses! (cadddr spec) frame env)
       (exec-declarations (caddr spec) penv)
       (when body-decls
         (let ((body-env
                (let ((captured (vector-ref template 6)))
                  (if captured
                      (cons frame
                            (cons formal-frame
                                  (append ancestor-frames
                                          (append captured env))))
                      penv))))
           (exec-declarations body-decls body-env)
           (let ((signal (execute-body body-stmts body-env)))
             (when (not (eq? signal 'normal))
               (ada-internal-error
                "invalid control signal in generic package body")))))
       (record-package-origin! name (vector-ref template 1))
       (mirror-package! name frame env))))))
    ((separate-body-stub)
     (let ((unit (or (find-separate-unit (cadr decl))
                     (ada-internal-error "separate body not found"))))
       (exec-declaration (separate-unit-decl unit) env)))
    ((separate-subprogram-stub)
     (let ((unit (or (find-separate-unit (cadr decl))
                     (ada-internal-error "separate subprogram not found"))))
       (exec-declaration (separate-unit-decl unit) env)))
    ((package-rename)
     (let* ((name (cadr decl))
            (target (caddr decl))
            (frame (find-package-frame target)))
       (if (or frame
               (memq target
                     '(ada.strings.bounded ada.strings.wide_bounded
                       ada.strings.wide_wide_bounded
                       ada.strings.wide_unbounded
                       ada.strings.wide_wide_unbounded
                       ada.text_io.editing.decimal_output)))
           (begin
             (set! *package-aliases* (cons (cons name target) *package-aliases*))
             (when frame
               (register-package-frame! name frame)
               (record-package-origin! name
                                       (or (package-instance-origin target)
                                           target))
               (remove-qualified-bindings! (car env) name)
               (mirror-package! name frame env)))
           (ada-internal-error "renamed package not found"))))
    ((package-spec)
     (let* ((name (cadr decl))
            (decls (caddr decl))
            (contexts (cadddr decl))
            (frame (make-frame))
            (penv (package-scope-env frame name env)))
       (register-package-frame! name frame)
       (apply-use-clauses! contexts frame env)
       (exec-declarations decls penv)
       (mirror-package! name frame env)))
    ((package-body)
     (let* ((name (cadr decl))
            (decls (caddr decl))
            (stmts (cadddr decl))
            (contexts (car (cddddr decl)))
            (template (find-generic-package-template name)))
       (if template
           (begin
             (vector-set! template 4 decls)
             (vector-set! template 5 stmts)
             (vector-set! template 6 env))
           (let* ((frame (or (find-package-frame name)
                             (ada-internal-error "package body without spec")))
                  (penv (package-scope-env frame name env)))
             (apply-use-clauses! contexts frame env)
             (exec-declarations decls penv)
             (mirror-package! name frame env)
             (let ((signal (execute-body stmts penv)))
               (when (not (eq? signal 'normal))
                 (ada-internal-error
                  "invalid control signal in package body")))))))
    ((use-clause)
     (for-each (lambda (name) (import-package! name (car env) env))
               (cdr decl)))
    ((use-type-clause)
     (let* ((name (cadr decl))
            (pkg (package-parent-name name))
            (pkg (or (and pkg (expand-package-alias pkg)) pkg))
            (frame (and pkg (find-package-frame pkg)))
            (type-desc (guard (e (#t #f)) (lookup-type name env)))
            (target-type (or (and type-desc (type-name type-desc))
                             (symbol-last-suffix name)
                             name))
            (operators '(= /= < <= > >= + - * / ** & and or xor not abs mod rem)))
       (when frame
         (for-each
          (lambda (entry)
            (when (memq (car entry) operators)
              (let* ((value (cdr entry))
                     (procs (if (overload-set? value)
                                (overload-set-procs value)
                                (list value)))
                     (matching
                      (let loop ((ps procs) (acc '()))
                        (cond ((null? ps) (reverse acc))
                              ((or (builtin? (car ps))
                                   (and (procedure-value? (car ps))
                                        (let ((ptype
                                               (procedure-primitive-type
                                                (car ps))))
                                          (and ptype
                                               (eq? ptype target-type)))))
                               (loop (cdr ps) (cons (car ps) acc)))
                              (else (loop (cdr ps) acc))))))
                (when (pair? matching)
                  (let ((binding (if (null? (cdr matching))
                                     (car matching)
                                     (make-overload-set matching))))
                    (import-visible-binding! (car env) 2 (car entry)
                                             binding frame))))))
          (reverse (frame-slot frame 2))))))
    ((use-all-type-clause)
     (let* ((name (cadr decl))
            (pkg (package-parent-name name))
            (pkg (or (and pkg (expand-package-alias pkg)) pkg))
            (frame (and pkg (find-package-frame pkg)))
            (type-desc (guard (e (#t #f)) (lookup-type name env)))
            (target-type (or (and type-desc (type-name type-desc))
                             (symbol-last-suffix name)
                             name))
            (operators '(= /= < <= > >= + - * / ** & and or xor not abs mod rem)))
       (when (and frame type-desc (enum-type? type-desc))
         (for-each
          (lambda (literal)
            (when (symbol? literal)
              (let ((entry (assq literal (frame-slot frame 0))))
                (when entry
                  (import-visible-binding! (car env) 0 literal
                                           (cdr entry) frame)))))
          (enum-literals type-desc)))
       (when frame
         (for-each
          (lambda (entry)
            (when (memq (car entry) operators)
              (let* ((value (cdr entry))
                     (procs (if (overload-set? value)
                                (overload-set-procs value)
                                (list value)))
                     (matching
                      (let loop ((ps procs) (acc '()))
                        (cond ((null? ps) (reverse acc))
                              ((or (builtin? (car ps))
                                   (and (procedure-value? (car ps))
                                        (let ((ptype
                                               (procedure-primitive-type
                                                (car ps))))
                                          (and ptype
                                               (eq? ptype target-type)))))
                               (loop (cdr ps) (cons (car ps) acc)))
                              (else (loop (cdr ps) acc))))))
                (when (pair? matching)
                  (let ((binding (if (null? (cdr matching))
                                     (car matching)
                                     (make-overload-set matching))))
                    (import-visible-binding! (car env) 2 (car entry)
                                             binding frame))))))
          (reverse (frame-slot frame 2))))))
    ((representation-attribute)
     (let* ((target (cadr decl))
            (attr (caddr decl))
            (expr (cadddr decl))
            (type (lookup-type target env))
            (value (eval-representation-attribute-expression
                    attr expr env)))
       (if type
           (begin
             (set-type-representation! (type-name type) attr value)
             (set-type-representation! target attr value))
           (when (lookup-object target env)
             (set-type-representation! target attr value)))
       #f))
    ((representation-use)
     (let* ((target (cadr decl))
            (expr (caddr decl))
            (type (lookup-type target env)))
       (when type
         (let ((codes
                (if (and (pair? type) (enum-type? type)
                         (pair? expr) (eq? (car expr) 'aggregate))
                    (let* ((literals (enum-literals type))
                           (n (length literals))
                           (codes (let loop ((i 0) (acc '()))
                                    (if (= i n) (reverse acc)
                                        (loop (+ i 1) (cons i acc))))))
                      (for-each
                       (lambda (assoc)
                         (let* ((shape (car assoc))
                                (key (if (eq? shape 'named)
                                         (cadr assoc)
                                         #f))
                                (value-expr (if (eq? shape 'named)
                                                (caddr assoc)
                                                (cadr assoc))))
                           (when (and (pair? key) (eq? (car key) 'name))
                             (set! key (cadr key)))
                           (when (symbol? key)
                             (let loop ((ls literals) (i 0))
                               (cond ((null? ls) #f)
                                     ((eq? (car ls) key)
                                      (set-car! (list-tail codes i)
                                                (eval-expr value-expr env)))
                                     (else (loop (cdr ls) (+ i 1))))))))
                       (cadr expr))
                      codes)
                    (list 'enum_representation expr))))
           (set-type-representation! (type-name type) 'enum_representation expr)
           (set-type-representation! target 'enum_representation expr)
           (when (and (pair? type) (enum-type? type))
             (set-type-representation! (type-name type) 'enum_codes codes)
             (set-type-representation! target 'enum_codes codes))))
       #f))
    ((representation-record)
     (let* ((target (cadr decl))
            (at-mod-expr (caddr decl))
            (components (cadddr decl))
            (type (lookup-type target env)))
       (when type
         (let ((at-mod (and at-mod-expr (eval-expr at-mod-expr env)))
               (layout
                (map (lambda (component)
                       (let ((names (car component))
                             (offset-expr (cadr component))
                             (low-expr (caddr component))
                             (high-expr (cadddr component)))
                         (list names
                               (eval-expr offset-expr env)
                               (eval-expr low-expr env)
                               (eval-expr high-expr env))))
                     components)))
           (set-type-representation! (type-name type) 'record_layout layout)
           (set-type-representation! target 'record_layout layout)
           (when at-mod
             (set-type-representation! (type-name type)
                                       'record_at_mod at-mod)
             (set-type-representation! target 'record_at_mod at-mod))))
       #f))
    ((pragma-pack)
     (for-each
      (lambda (target)
        (let ((type (lookup-type target env)))
          (when type
            (set-type-representation! (type-name type) 'packed #t)
            (set-type-representation! target 'packed #t))))
      (cadr decl))
     #f)
    ((with-clause) (if #f #f))
    (else (ada-internal-error "unknown declaration"))))
(define (exec-declarations decls env)
  (for-each (lambda (d) (exec-declaration d env)) decls)
  env)

))
