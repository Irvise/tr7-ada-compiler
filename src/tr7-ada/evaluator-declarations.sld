;;; Declaration elaboration facade: object/subprogram declarations and
;;; orchestration, composing tasking, type/representation and generic
;;; instantiation declaration family modules behind the public surface.
(define-library (tr7-ada evaluator-declarations)
  (export eval-object-init
          exec-declaration
          exec-declarations
          package-instance-origin
          record-package-origin!
          register-string-bound-for-type!
          resolve-package-template-target
          set-evaluator-declarations-hooks!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error cadddr caddr cddddr package-parent-name)
          (only (tr7-ada state) *assert-check-policy* *controlled-objects* *exception-decl-cache* *dynamic-predicate-policy* *static-predicate-policy* *suppress-predicate-checks* *user-operator-defined?* state-set-assert-check-policy! state-set-controlled-objects! state-set-dynamic-predicate-policy! state-set-static-predicate-policy! state-set-suppress-predicate-checks! state-set-user-operator-defined-p!)
          (only (tr7-ada exact-numbers) exact-rational?)
          (only (tr7-ada values) any boolean-value? bounded-max bounded-value? builtin? exact-integer-value? flonum-value? location-get make-cell make-exception-object make-overload-set make-procedure mark-primitive! max-integer min-integer overload-set-procs overload-set? procedure-body procedure-complete! procedure-env procedure-forward? procedure-params procedure-set-env! procedure-primitive-type procedure-return procedure-value? scope-instance-marker-same? type-name)
          (only (tr7-ada types) access-value-type access-value? array-value-type array-value? container-cursor-value-type container-cursor-value? container-vector-value-type container-vector-value? enum-literals enum-type? enum-value-type enum-value? make-scalar-type make-string-type protected-value-type protected-value? record-fields record-type-constrained? record-type? record-value-set-constrained! record-value-type record-value? string-high string-low string-type? task-type-entries task-type? task-value-type task-value?)
          (only (tr7-ada env) define-object! define-proc! snapshot-env-frame expand-package-alias find-package-frame frame-slot import-package! import-visible-binding! lookup-object lookup-proc lookup-proc-local lookup-type package-parent-name procedure-profile-matches? symbol-last-suffix)
          (only (tr7-ada simple-packages) set-current-priority! tag-value?)
          (only (tr7-ada numerics) imaginary-value-type imaginary-value? random-generator-type random-generator? random-state-type random-state?)
          (only (tr7-ada text-io) text-file?)
          (only (tr7-ada strings) make-unbounded-type picture-value? register-string-lower-bound! register-string-upper-bound! string-lower-bound string-upper-bound unbounded-value?)
          (only (tr7-ada runtime-values) coerce-record-assignment controlled-contains? copy-value require-type)
          (only (tr7-ada controlled) controlled-tree-operation!)
          (only (tr7-ada names) dotted-operator-suffix)
          (only (tr7-ada hooks) hook-invoke hook-set! make-hook)
          (only (tr7-ada tasking) task-value-from-value)
          (only (tr7-ada evaluator-types) resolve-type-spec)
          (only (tr7-ada evaluator-lvalues) eval-lvalue)
          (only (tr7-ada evaluator-defaults) default-value)
          (only (tr7-ada evaluator-calls) compatible-rename-target operator-primitive-type primitive-override-type resolve-params)
          (only (tr7-ada evaluator-statements) coerce-array-assignment)
          (only (tr7-ada evaluator-expressions) eval-expr eval-expr-typed prefixed-view-bound-procedure register-task-owner!)
          (only (tr7-ada evaluator-declaration-tasking) exec-tasking-declaration set-evaluator-declaration-tasking-hooks!)
          (only (tr7-ada evaluator-declaration-types) exec-types-declaration set-evaluator-declaration-types-hooks!)
          (only (tr7-ada evaluator-declaration-generics) exec-generics-declaration package-instance-origin record-package-origin! resolve-package-template-target set-evaluator-declaration-generics-hooks!)
          )
  (begin

(define *find-separate-unit-hook* (make-hook "evaluator-declarations find-separate-unit"))
(define (find-separate-unit name) (hook-invoke *find-separate-unit-hook* name))
(define *separate-unit-decl-hook* (make-hook "evaluator-declarations separate-unit-decl"))
(define (separate-unit-decl body) (hook-invoke *separate-unit-decl-hook* body))

(define (set-evaluator-declarations-hooks! actual-package-name box-value? container-comparator-symbol container-function-value-closure container-hash-function-closure find-generic-package-template find-separate-unit generic-actual-function-procedure install-generic-elementary-functions-package! make-protected-object preelaborate-protected-components queue-actual-package-name register-generic-package-template! resolve-discrete-random-actual resolve-generic-float-actual separate-unit-decl)
  (set-evaluator-declaration-tasking-hooks! make-protected-object preelaborate-protected-components exec-declarations)
  (set-evaluator-declaration-types-hooks! box-value? exec-declarations)
  (set-evaluator-declaration-generics-hooks! actual-package-name container-comparator-symbol container-function-value-closure container-hash-function-closure find-generic-package-template generic-actual-function-procedure install-generic-elementary-functions-package! queue-actual-package-name register-generic-package-template! resolve-discrete-random-actual resolve-generic-float-actual exec-declaration exec-declarations register-string-bound-for-type!)
  (hook-set! *find-separate-unit-hook* find-separate-unit)
  (hook-set! *separate-unit-decl-hook* separate-unit-decl)
  #t)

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
          (state-set-suppress-predicate-checks! #t)
          (guard (e (#t (state-set-suppress-predicate-checks! saved) (raise e)))
            (let ((result
                   (require-type type
                                 (coerce-record-assignment
                                  type
                                  (coerce-array-assignment type value env))
                                 (symbol->string name))))
              (state-set-suppress-predicate-checks! saved)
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

(define (find-task-entry-declaration type entry-name)
  (let ((entries (and (pair? type) (task-type? type)
                      (task-type-entries type))))
    (let loop ((items (if (list? entries) entries '())))
      (cond ((null? items) #f)
            ((and (pair? (car items))
                  (eq? (car (car items)) 'entry-decl)
                  (eq? (cadr (car items)) entry-name))
             (car items))
            (else (loop (cdr items)))))))
(define (task-entry-rename-descriptor target-name env)
  (let* ((family? (and (pair? target-name)
                       (eq? (car target-name) 'entry-family-rename)))
         (raw-name (if family? (cadr target-name) target-name))
         (prefix (and (symbol? raw-name) (package-parent-name raw-name)))
         (suffix (and prefix (symbol-last-suffix raw-name)))
         (location (and prefix (lookup-object prefix env)))
         (task (and location (task-value-from-value (location-get location))))
         (type (and task (task-value-type task)))
         (entry (and type suffix
                     (find-task-entry-declaration type suffix)))
         (params (and entry
                      (guard (e (#t #f))
                        (resolve-params (cadddr entry) env)))))
    (and task entry
         (list task suffix
               (and family? (eval-expr (caddr target-name) env))
               params))))
(define (merge-rename-params params target-params)
  (if (or (not target-params)
          (not (= (length params) (length target-params))))
      params
      (map (lambda (param target)
             (list (car param) (cadr param) (caddr target)
                   (cadddr param)))
           params target-params)))

(define (universal-numeric-expression? expr)
  (cond
    ((not (pair? expr)) #f)
    ((eq? (car expr) 'int) #t)
    ((eq? (car expr) 'real) #t)
    ((memq (car expr) '(unary operator-call))
     (let ((op (cadr expr))
           (args (caddr expr)))
       (and (memq op '(+ - abs))
            (pair? args)
            (let loop ((as args))
              (cond ((null? as) #t)
                    ((and (pair? (car as))
                          (universal-numeric-expression? (cadr (car as))))
                     (loop (cdr as)))
                    (else #f))))))
    ((eq? (car expr) 'binary)
     (and (memq (cadr expr) '(+ - * / ** mod rem))
          (universal-numeric-expression? (caddr expr))
          (universal-numeric-expression? (cadddr expr))))
    ((eq? (car expr) 'operator-call)
     (let ((op (cadr expr))
           (args (caddr expr)))
       (and (memq op '(+ - abs))
            (pair? args)
            (let loop ((as args))
              (cond ((null? as) #t)
                    ((universal-numeric-expression? (car as)) (loop (cdr as)))
                    (else #f))))))
    (else #f)))
(define (eval-universal-initializer expr env)
  (let ((saved *user-operator-defined?*))
    (state-set-user-operator-defined-p! #f)
    (guard (e (#t (state-set-user-operator-defined-p! saved) (raise e)))
      (let ((value (eval-expr expr env)))
        (state-set-user-operator-defined-p! saved)
        value))))

(define (cached-exception-object marker decl name)
  ;; An exception declaration has one identity per declaration site, shared
  ;; across recursive activations; generic instantiations carry their own
  ;; marker chain so separate instances get distinct exception entities.
  ;; The state-owned table is keyed by declaration AST, with a small alist
  ;; per declaration for the distinct elaboration instances (normally one).
  (let* ((entries (or (hash-table-ref/default *exception-decl-cache*
                                              decl #f)
                      '()))
         (entry
          (let loop ((es entries))
            (cond ((null? es) #f)
                  ((and (eq? (cadr (car es)) name)
                        (scope-instance-marker-same?
                         (car (car es)) marker))
                   (car es))
                  (else (loop (cdr es)))))))
    (if entry
        (caddr entry)
        (let ((object (make-exception-object name)))
          (hash-table-set! *exception-decl-cache* decl
                           (cons (list marker name object) entries))
          object))))
(define (exec-declaration decl env)
  (let ((tag (car decl)))
    (cond
      ((memq tag '(protected-type-decl protected-type-stub protected-decl protected-stub protected-body-decl task-type-decl task-decl task-body-decl))
       (exec-tasking-declaration decl env))
      ((memq tag '(type-decl subtype-decl incomplete-type-decl extension-private-def private-part representation-attribute representation-use representation-record pragma-pack))
       (exec-types-declaration decl env))
      ((memq tag '(generic-declaration package-instantiation subprogram-instantiation package-rename package-spec package-body))
       (exec-generics-declaration decl env))
      (else
       (case tag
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
                              (if (universal-numeric-expression? init)
                                  (eval-universal-initializer init env)
                                  (eval-expr init env))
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
              (state-set-controlled-objects! (cons (list object-type name env (car env))
                          *controlled-objects*))
              (let ((operation (controlled-initializer-operation init env)))
                (when operation
                  (let ((location (lookup-object name env)))
                    (controlled-tree-operation!
                     operation object-type location env)))))))
        names))))
((exception-decl)
     (let* ((marker-location (lookup-object '$scope-instance env))
            (marker (and marker-location (location-get marker-location))))
       (for-each
        (lambda (name)
          (define-object!
           name
           (make-cell #f #f
                      (cached-exception-object marker decl name))
           env))
        (cadr decl))))
((exception-rename)
     (let ((target (eval-lvalue (caddr decl) env)))
       (for-each (lambda (name) (define-object! name target env))
                 (cadr decl))))
((subprogram-rename)
     (let* ((name (cadr decl))
            (params (resolve-params (cadddr decl) env))
            (ret (let ((r (car (cddddr decl))))
                   (if r (resolve-type-spec r env) #f)))
            (target-name (list-ref decl 5))
            (entry-rename (task-entry-rename-descriptor target-name env))
            (params (if entry-rename
                        (merge-rename-params params (cadddr entry-rename))
                        params))
            (prefixed
             (and (symbol? target-name)
                  (prefixed-view-bound-procedure
                   target-name env (list params ret))))
            (target (or (and entry-rename
                             (list 'task-entry-rename-object
                                   (car entry-rename) (cadr entry-rename)
                                   (caddr entry-rename)))
                        (and (pair? target-name)
                             (eq? (car target-name) 'char)
                             (list 'literal-rename target-name))
                        (compatible-rename-target
                         (lookup-proc target-name env) params ret)
                        (let ((op (or (and (symbol? target-name)
                                           (memq target-name
                                                 '(= /= < <= > >= + - * / ** &
                                                   and or xor not abs mod rem))
                                           target-name)
                                      (dotted-operator-suffix target-name))))
                          (and op (list 'standard-operator op)))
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
       (let* ((effective-params
               (if (and (not prefixed)
                        (not entry-rename)
                        (procedure-value? target)
                        (procedure-params target))
                   (merge-rename-params params (procedure-params target))
                   params))
              (new-proc
              (if prefixed
                  (make-procedure
                   name params ret '()
                   (procedure-body prefixed) env)
                  (make-procedure
                   name effective-params ret '()
                   (if (and (pair? target)
                            (eq? (car target) 'literal-rename))
                       (list (list 'return (cadr target)))
                       (if (and (pair? target)
                                (eq? (car target) 'object-rename))
                           target
                           (list 'rename target)))
                   env))))
         (let ((primitive-type
                (or (primitive-override-type name params ret env)
                    (operator-primitive-type name params ret))))
           (when primitive-type
             (mark-primitive! new-proc primitive-type)))
         (define-proc! name new-proc env))))
((subprogram)
     (let* ((name (cadr decl))
            (existing (lookup-proc-local name env))
            (decl-env (if (and (procedure-value? existing)
                               (procedure-forward? existing))
                          ;; A generic subprogram completion resolves its
                          ;; profile in the generic's formal scope.
                          (procedure-env existing)
                          env))
            (params (resolve-params (cadddr decl) decl-env))
            (ret (let ((r (car (cddddr decl))))
                   (if r (resolve-type-spec r decl-env) #f)))
            (decls (cadr (cddddr decl)))
            (body (caddr (cddddr decl)))
            (primitive-type (or (primitive-override-type name params ret env)
                                (operator-primitive-type name params ret))))
       (cond
         ((and existing (procedure-forward? existing))
          (procedure-complete! existing params ret decls body)
          (when (and (procedure-value? existing)
                     (pair? (procedure-env existing))
                     (eq? (car (procedure-env existing)) (car env)))
            (procedure-set-env! existing (snapshot-env-frame env))))
         ((and (overload-set? existing)
               (let loop ((ps (overload-set-procs existing)))
                 (cond ((null? ps) #f)
                       ((and (procedure-forward? (car ps))
                             (procedure-profile-matches? (car ps) params ret))
                        (procedure-complete! (car ps) params ret decls body)
                        (when (and (procedure-value? (car ps))
                                   (pair? (procedure-env (car ps)))
                                   (eq? (car (procedure-env (car ps)))
                                        (car env)))
                          (procedure-set-env! (car ps)
                                              (snapshot-env-frame env)))
                        #t)
                       (else (loop (cdr ps)))))))
         (else
          (let* ((proc-env (snapshot-env-frame env))
                 (new-proc (make-procedure name params ret decls body proc-env)))
            (when primitive-type
              (mark-primitive! new-proc primitive-type))
            (define-proc! name new-proc (list (car proc-env)))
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
             (state-set-static-predicate-policy! value)
             (state-set-dynamic-predicate-policy! value)
             (state-set-assert-check-policy! value))
            ((assert)
             (state-set-assert-check-policy! value))
            ((static_predicate)
             (state-set-static-predicate-policy! value))
            ((dynamic_predicate)
             (state-set-dynamic-predicate-policy! value))
            ((predicate)
             (state-set-static-predicate-policy! value)
             (state-set-dynamic-predicate-policy! value))
            (else #f))))
      (cadr decl)))
((generic-object-decl generic-subprogram-decl generic-package-decl)
     (if #f #f))
((separate-body-stub)
     (let ((unit (or (find-separate-unit (cadr decl))
                     (ada-internal-error "separate body not found"))))
       (exec-declaration (separate-unit-decl unit) env)))
((separate-subprogram-stub)
     (let ((unit (or (find-separate-unit (cadr decl))
                     (ada-internal-error "separate subprogram not found"))))
       (exec-declaration (separate-unit-decl unit) env)))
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
((with-clause) (if #f #f))
(else (ada-internal-error "unknown declaration"))
       )))))

(define (exec-declarations decls env)
  (for-each (lambda (d) (exec-declaration d env)) decls)
  env)

))
