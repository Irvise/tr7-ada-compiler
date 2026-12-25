;;; Subprogram binding/call mechanics, closures, argument copying and
;;; generic subprogram instantiation, using evaluator hooks for upward calls.
(define-library (tr7-ada evaluator-calls)
  (export bind-arguments! bounded-length-actual call-closure
          compatible-rename-target derive-from-type!
          derive-primitive-subprograms! formal-subprogram-profile-matches?
          generic-type-actual-spec operator-primitive-type
          perform-argument-copy-outs! primitive-override-type
          resolve-generic-actual-subprogram
          resolve-formal-subprogram-actual resolve-generic-formal-package-actual resolve-params set-call-standard-operator-hook! task-entry-actual-procedure enum-literal-actual-procedure operator-actual-procedure
          subprogram-instance subprogram-instance-from-formals
          set-evaluator-calls-hooks!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error cadddr caddr cddddr display-to-string package-parent-name)
          (only (tr7-ada state) *assignment-target-location* *call-stack* *current-task* *generic-formal-type-names* *invoke-mapping-function* *package-frames* *return-type* *tagged-type-parents* *trace?* record-subprogram-origin! state-set-assignment-target-location! state-set-call-stack! state-set-invoke-mapping-function! state-set-return-type!)
          (only (tr7-ada values) builtin-function builtin? current-accessibility-level location-accessibility location-get location-identity location-set! location-type make-cell make-location make-overload-set make-procedure mark-primitive! overload-set-procs overload-set? procedure-body procedure-decls procedure-env procedure-forward? procedure-name procedure-params procedure-primitive? procedure-return procedure-value? raise-constraint! raise-program-error! register-derived-procedure! set-accessibility-level! type-name)
          (only (tr7-ada types) access-type-designated access-type-null-excluding? access-type? access-value-cell access-value? array-type-dims array-type? array-value-dims array-value? dim-unbounded? enum-type? enum-value-type enum-value? make-access-type null-access null-access? record-type-constrained? record-type? record-value-set-constrained! record-value? scalar-type? task-value-done? task-value? task-type? task-type-entries task-value-type enum-literals make-enum-value profile-type-compatible?)
          (only (tr7-ada env) define-object! define-proc! define-type! expand-package-alias find-package-frame frame-slot hidden-name? import-package! lookup-object lookup-proc lookup-proc-local lookup-type make-frame mirror-package! procedure-hidden? procedure-profile-matches? procedure-same-profile? register-package-frame! symbol-last-suffix)
          (only (tr7-ada runtime-values) coerce-record-assignment controlled-contains? copy-value interfaces-of require-type type-accepts? value-equal?)
          (only (tr7-ada controlled) controlled-tree-operation! finalize-controlled-in-frame!)
          (only (tr7-ada unchecked) unchecked-convert-value)
          (only (tr7-ada tasking) task-value-from-value)
          (only (tr7-ada containers) container-reference-location container-reference-value? container-take-pending-wakes! execute-container-op)
          (only (tr7-ada names) dotted-name expand-generic-formals generic-actual-expression generic-actual-subprogram-name substitute-type unique-names)
          (only (tr7-ada hooks) hook-invoke hook-set! make-hook)
          (only (tr7-ada evaluator-types) resolve-type-spec subtype-ultimate-base unregister-controlled-allocation!)
          (only (tr7-ada evaluator-lvalues) eval-lvalue)
          (only (tr7-ada evaluator-defaults) default-value)
          (only (tr7-ada evaluator-operators) eval-binary eval-unary)
          )
  (begin

(define *activate-tasks-in-frame!-hook* (make-hook "evaluator-calls activate-tasks-in-frame!"))
(define *await-tasks-in-frame!-hook* (make-hook "evaluator-calls await-tasks-in-frame!"))
(define *all-procedures-named-hook* (make-hook "evaluator-calls all-procedures-named"))
(define *call-protected-operation-hook* (make-hook "evaluator-calls call-protected-operation"))
(define *call-task-entry-hook* (make-hook "evaluator-calls call-task-entry"))
(define *coerce-array-assignment-hook* (make-hook "evaluator-calls coerce-array-assignment"))
(define *derived-procedure?-hook* (make-hook "evaluator-calls derived-procedure?"))
(define *eval-expr-hook* (make-hook "evaluator-calls eval-expr"))
(define *eval-expr-typed-hook* (make-hook "evaluator-calls eval-expr-typed"))
(define *eval-name-hook* (make-hook "evaluator-calls eval-name"))
(define *eval-procedure-call-hook* (make-hook "evaluator-calls eval-procedure-call"))
(define *call-standard-operator-hook* (make-hook "evaluator-calls standard operator"))
(define *exec-declarations-hook* (make-hook "evaluator-calls exec-declarations"))
(define *execute-body-hook* (make-hook "evaluator-calls execute-body"))
(define *extend-env-hook* (make-hook "evaluator-calls extend-env"))
(define *package-instance-origin-hook* (make-hook "evaluator-calls package-instance-origin"))
(define *prefixed-view-bound-procedure-hook* (make-hook "evaluator-calls prefixed-view-bound-procedure"))
(define *record-package-origin!-hook* (make-hook "evaluator-calls record-package-origin!"))
(define *register-string-bound-for-type!-hook* (make-hook "evaluator-calls register-string-bound-for-type!"))
(define *resolve-package-template-target-hook* (make-hook "evaluator-calls resolve-package-template-target"))
(define *resume-task-now!-hook* (make-hook "evaluator-calls resume-task-now!"))
(define *terminate-tasks-in-frame!-hook* (make-hook "evaluator-calls terminate-tasks-in-frame!"))
(define *trace-line-hook* (make-hook "evaluator-calls trace-line"))
(define *yield-current-task!-hook* (make-hook "evaluator-calls yield-current-task!"))

(define (activate-tasks-in-frame! frame) (hook-invoke *activate-tasks-in-frame!-hook* frame))
(define (await-tasks-in-frame! frame) (hook-invoke *await-tasks-in-frame!-hook* frame))
(define (all-procedures-named name env) (hook-invoke *all-procedures-named-hook* name env))
(define (call-protected-operation obj op-name arg-asts caller-env) (hook-invoke *call-protected-operation-hook* obj op-name arg-asts caller-env))
(define (call-task-entry . args) (apply hook-invoke *call-task-entry-hook* args))
(define (coerce-array-assignment type value env) (hook-invoke *coerce-array-assignment-hook* type value env))
(define (derived-procedure? proc) (hook-invoke *derived-procedure?-hook* proc))
(define (eval-expr expr env) (hook-invoke *eval-expr-hook* expr env))
(define (eval-expr-typed expr env expected) (hook-invoke *eval-expr-typed-hook* expr env expected))
(define (eval-name name env) (hook-invoke *eval-name-hook* name env))
(define (eval-procedure-call proc args env) (hook-invoke *eval-procedure-call-hook* proc args env))
(define (exec-declarations decls env) (hook-invoke *exec-declarations-hook* decls env))
(define (execute-body stmts env) (hook-invoke *execute-body-hook* stmts env))
(define (extend-env env) (hook-invoke *extend-env-hook* env))
(define (package-instance-origin name) (hook-invoke *package-instance-origin-hook* name))
(define (prefixed-view-bound-procedure target-name env . signature-arg) (apply hook-invoke *prefixed-view-bound-procedure-hook* target-name env signature-arg))
(define (record-package-origin! name origin) (hook-invoke *record-package-origin!-hook* name origin))
(define (register-string-bound-for-type! type value) (hook-invoke *register-string-bound-for-type!-hook* type value))
(define (resolve-package-template-target target) (hook-invoke *resolve-package-template-target-hook* target))
(define (resume-task-now! task) (hook-invoke *resume-task-now!-hook* task))
(define (terminate-tasks-in-frame! frame) (hook-invoke *terminate-tasks-in-frame!-hook* frame))
(define (trace-line label name depth) (hook-invoke *trace-line-hook* label name depth))
(define (yield-current-task! . args) (apply hook-invoke *yield-current-task!-hook* args))

(define (set-call-standard-operator-hook! proc)
  (hook-set! *call-standard-operator-hook* proc))

(define (set-evaluator-calls-hooks! activate-tasks-in-frame! await-tasks-in-frame! all-procedures-named call-protected-operation call-task-entry coerce-array-assignment derived-procedure? eval-expr eval-expr-typed eval-name eval-procedure-call exec-declarations execute-body extend-env package-instance-origin prefixed-view-bound-procedure record-package-origin! register-string-bound-for-type! resolve-package-template-target resume-task-now! terminate-tasks-in-frame! trace-line yield-current-task!)
  (hook-set! *activate-tasks-in-frame!-hook* activate-tasks-in-frame!)
  (hook-set! *await-tasks-in-frame!-hook* await-tasks-in-frame!)
  (hook-set! *all-procedures-named-hook* all-procedures-named)
  (hook-set! *call-protected-operation-hook* call-protected-operation)
  (hook-set! *call-task-entry-hook* call-task-entry)
  (hook-set! *coerce-array-assignment-hook* coerce-array-assignment)
  (hook-set! *derived-procedure?-hook* derived-procedure?)
  (hook-set! *eval-expr-hook* eval-expr)
  (hook-set! *eval-expr-typed-hook* eval-expr-typed)
  (hook-set! *eval-name-hook* eval-name)
  (hook-set! *eval-procedure-call-hook* eval-procedure-call)
  (hook-set! *exec-declarations-hook* exec-declarations)
  (hook-set! *execute-body-hook* execute-body)
  (hook-set! *extend-env-hook* extend-env)
  (hook-set! *package-instance-origin-hook* package-instance-origin)
  (hook-set! *prefixed-view-bound-procedure-hook* prefixed-view-bound-procedure)
  (hook-set! *record-package-origin!-hook* record-package-origin!)
  (hook-set! *register-string-bound-for-type!-hook* register-string-bound-for-type!)
  (hook-set! *resolve-package-template-target-hook* resolve-package-template-target)
  (hook-set! *resume-task-now!-hook* resume-task-now!)
  (hook-set! *terminate-tasks-in-frame!-hook* terminate-tasks-in-frame!)
  (hook-set! *trace-line-hook* trace-line)
  (hook-set! *yield-current-task!-hook* yield-current-task!))

(define (bounded-length-actual actuals env)
  (let* ((actual
         (let loop ((as actuals))
           (cond ((null? as) #f)
                 ((and (pair? (car as))
                       (eq? (car (car as)) 'generic-actual)
                       (eq? (cadr (car as)) 'max))
                  (car as))
                 ((and (pair? (car as))
                       (eq? (car (car as)) 'generic-actual-value))
                  (car as))
                 (else (loop (cdr as))))))
        (actual (or actual (and (pair? actuals) (car actuals)))))
    (if (not actual)
        (ada-internal-error "Generic_Bounded_Length needs a bound")
        (eval-expr (generic-actual-expression actual) env))))
(define (conforming-subtype? formal actual)
  (and (pair? formal) (pair? actual)
       (profile-type-compatible? formal actual)))
(define (formal-subprogram-profile-matches? formal proc env)
  (and (procedure-value? proc)
       (let* ((formal-params (cadddr formal))
              (formal-ret (car (cddddr formal)))
              (actual-params (procedure-params proc))
              (actual-ret (procedure-return proc))
              (params-match?
               (and (= (length formal-params) (length actual-params))
                    (let loop ((fs formal-params) (ps actual-params))
                      (cond
                        ((null? fs) #t)
                        ((and (pair? (car fs)) (>= (length (car fs)) 3)
                              (pair? (car ps)))
                         (let* ((formal-type
                                 (resolve-type-spec (caddr (car fs)) env))
                                (actual-type (caddr (car ps))))
                           (if (and (eq? (cadr (car fs)) (cadr (car ps)))
                                    (conforming-subtype?
                                     formal-type actual-type))
                               (loop (cdr fs) (cdr ps))
                               #f)))
                        (else #f)))))
              (ret-match?
               (if formal-ret
                   (let ((formal-type (resolve-type-spec formal-ret env)))
                     (and actual-ret
                          (conforming-subtype? formal-type actual-ret)))
                   (not actual-ret))))
         (and params-match? ret-match?))))
(define (resolve-generic-actual-subprogram expr env)
  (let* ((raw-name (generic-actual-subprogram-name expr))
         ;; An operator symbol such as "+" is a valid generic actual.
         (name (or raw-name
                   (and (pair? expr) (eq? (car expr) 'string)
                        (string? (cadr expr))
                        (string->symbol (string-downcase (cadr expr))))))
         (suffix (and name (symbol-last-suffix name)))
         (prefixed (and name
                        (prefixed-view-bound-procedure name env))))
    (or prefixed
        (and name (lookup-proc name env))
        (and suffix (lookup-proc suffix env))
        ;; An enumeration literal is a valid actual for a parameterless
        ;; formal function returning that enumeration type.
        (let* ((actual-name (or name suffix))
               (location (and actual-name (lookup-object actual-name env)))
               (value (and location (location-get location))))
          (and (enum-value? value)
               (make-procedure
                actual-name '() (enum-value-type value) '()
                (list (list 'return (list 'name actual-name)))
                env)))
        #f)))
(define *standard-operator-symbols*
  '(= /= < <= > >= + - * / ** & abs not and or xor mod rem))

(define (standard-operator-arity-ok? op arity)
  (and (memq op *standard-operator-symbols*)
       (or (and (= arity 1) (memq op '(+ - abs not)))
           (and (= arity 2) (not (eq? op 'not))))))
(define (standard-operator-select-op expr)
  (and (pair? expr)
       (eq? (car expr) 'select)
       (pair? (cadr expr))
       (eq? (car (cadr expr)) 'name)
       (eq? (cadr (cadr expr)) 'standard)
       (symbol? (caddr expr))
       (memq (caddr expr) *standard-operator-symbols*)
       (caddr expr)))

(define (operator-actual-procedure expr formal env)
  ;; An operator symbol actual gets a procedure with the formal profile that
  ;; dispatches through the standard operator path.  Only actual Ada operator
  ;; symbols with a legal arity are accepted; arbitrary string literals must
  ;; not be turned into callable procedures.
  (let* ((text (and (pair? expr) (eq? (car expr) 'string)
                    (string? (cadr expr))
                    (string-downcase (cadr expr))))
         (op (or (and text (string->symbol text))
                 (standard-operator-select-op expr)))
         (arity (and formal (>= (length formal) 4)
                     (let ((ps (list-ref formal 3)))
                       (and (list? ps) (length ps))))))
    (and op arity (standard-operator-arity-ok? op arity)
         (>= (length formal) 5)
         (let* ((params (resolve-params (list-ref formal 3) env))
                (ret (let ((r (car (cddddr formal))))
                       (and r (resolve-type-spec r env)))))
           (make-procedure
            op params ret '()
            (list 'rename (list 'standard-operator op))
            env)))))

(define (enum-literal-actual-procedure expr formal env)
  ;; Resolve an enumeration literal (name or character literal) against the
  ;; formal function's return type.
  (let* ((name (generic-actual-subprogram-name expr))
         (literal (or name
                      (and (pair? expr) (eq? (car expr) 'char)
                           (cadr expr))))
         (ret-spec (and formal (>= (length formal) 5)
                        (car (cddddr formal))))
         (type (and ret-spec
                    (guard (e (#t #f)) (resolve-type-spec ret-spec env)))))
    (and literal type (enum-type? type)
         (let loop ((literals (enum-literals type)) (index 0))
           (cond ((null? literals) #f)
                 ((equal? (car literals) literal)
                  (let* ((env2 (extend-env env))
                         (tmp (string->symbol "$enum_literal")))
                    (define-object!
                     tmp (make-cell type #f (make-enum-value type index)) env2)
                    (make-procedure
                     (or name 'enum_literal) '() type '()
                     (list (list 'return (list 'name tmp))) env2)))
                 (else (loop (cdr literals) (+ index 1))))))))

(define (task-entry-actual-procedure expr formal env . lookup-env-arg)
  ;; Resolve TK.E as a generic actual using the formal's profile, so the
  ;; entry overload is chosen by the formal rather than by argument values.
  (let* ((lookup-env (if (pair? lookup-env-arg) (car lookup-env-arg) env))
         (name (generic-actual-subprogram-name expr))
         (prefix (and name (package-parent-name name)))
         (suffix (and name (symbol-last-suffix name)))
         (location (and prefix (lookup-object prefix lookup-env)))
         (task (and location (task-value-from-value (location-get location))))
         (type (and task (task-value-type task)))
         (entries (and type (task-type? type) (task-type-entries type)))
         (present?
          (let loop ((es (if (list? entries) entries '())))
            (cond ((null? es) #f)
                  ((and (pair? (car es))
                        (eq? (car (car es)) 'entry-decl)
                        (eq? (cadr (car es)) suffix))
                   #t)
                  (else (loop (cdr es)))))))
    (and present?
         (>= (length formal) 5)
         (let* ((params (resolve-params (list-ref formal 3) env))
                (ret (let ((r (car (cddddr formal))))
                       (and r (resolve-type-spec r env)))))
           (make-procedure
            name params ret '()
            (list 'rename
                  (list 'task-entry-rename-profile
                        prefix suffix
                        (list (map caddr params) ret)))
            env)))))

(define (attribute-default-actual-procedure expr formal formal-env)
  (and (pair? expr)
       (eq? (car expr) 'attr)
       (>= (length formal) 5)
       (let* ((unconstrain
               (lambda (type)
                 (if (and (pair? type)
                          (or (scalar-type? type) (enum-type? type)))
                     (subtype-ultimate-base type)
                     type)))
              (params
               (map (lambda (p)
                      (list (car p) (cadr p)
                            (unconstrain (caddr p))
                            (cadddr p)))
                    (resolve-params (list-ref formal 3) formal-env)))
              (ret-raw (car (cddddr formal)))
              (ret (and ret-raw
                        (unconstrain
                         (resolve-type-spec ret-raw formal-env))))
              (base-expr (cadr expr))
              (attr (caddr expr))
              (arg-asts
               (map (lambda (p) (list 'pos (list 'name (car p)))) params))
              (attr-expr (list 'attr base-expr attr arg-asts)))
         (make-procedure
          (cadr formal) params ret '()
          (list (list 'return attr-expr))
          formal-env))))
(define (resolve-formal-subprogram-actual expr formal actual-env formal-env)
  ;; Try the value-based actuals first; a standard operator is the fallback
  ;; when no visible user-defined operator matches the formal profile.
  (or (select-formal-subprogram-actual
       (enum-literal-actual-procedure expr formal formal-env) formal formal-env)
      (select-formal-subprogram-actual
       (task-entry-actual-procedure expr formal formal-env actual-env) formal formal-env)
      (and (standard-operator-select-op expr)
           (select-formal-subprogram-actual
            (operator-actual-procedure expr formal formal-env)
            formal formal-env))
      (select-formal-subprogram-actual
       (resolve-generic-actual-subprogram expr actual-env) formal formal-env)
      (select-formal-subprogram-actual
       (attribute-default-actual-procedure expr formal formal-env) formal formal-env)
      (select-formal-subprogram-actual
       (operator-actual-procedure expr formal formal-env) formal formal-env)))

(define (select-formal-subprogram-actual proc formal env)
  (cond
    ((builtin? proc) proc)
    ((procedure-value? proc)
     (and (formal-subprogram-profile-matches? formal proc env) proc))
    ((overload-set? proc)
     (let loop ((ps (overload-set-procs proc)) (found #f))
       (cond
         ((null? ps) found)
         ((and (procedure-value? (car ps))
               (formal-subprogram-profile-matches? formal (car ps) env))
          (loop (cdr ps) (car ps)))
         (else (loop (cdr ps) found)))))
    (else #f)))
(define (generic-type-actual-spec spec)
  (cond
    ((and (pair? spec) (eq? (car spec) 'type-ref)) spec)
    ((and (pair? spec) (eq? (car spec) 'generic-actual))
     (let* ((expr (caddr spec))
            (name (cond ((and (pair? expr) (eq? (car expr) 'name))
                         (cadr expr))
                        ((and (pair? expr) (memq (car expr) '(name select)))
                         (dotted-name expr))
                        (else #f))))
       (if name (list 'type-ref name) spec)))
    ((and (pair? spec) (eq? (car spec) 'generic-actual-value))
     (let* ((expr (cadr spec))
            (name (cond ((and (pair? expr) (eq? (car expr) 'name))
                         (cadr expr))
                        ((and (pair? expr) (memq (car expr) '(name select)))
                         (dotted-name expr))
                        (else #f))))
       (if name (list 'type-ref name) spec)))
    (else spec)))
(define (resolve-generic-formal-package-actual formal actual-spec env)
  (let* ((expr (generic-actual-expression actual-spec))
         (pkg-name (generic-actual-subprogram-name expr))
         (pkg-name (or (and pkg-name (expand-package-alias pkg-name))
                       pkg-name))
         (pkg-frame (and pkg-name (find-package-frame pkg-name))))
    (if (not pkg-frame)
        (ada-internal-error
         (string-append
          "generic package actual not found: "
          (if pkg-name (symbol->string pkg-name) "<invalid>")))
        (let* ((raw-target (caddr formal))
               (formal-target
                (if (symbol? raw-target)
                    (resolve-package-template-target raw-target)
                    raw-target))
               (origin (or (package-instance-origin pkg-name)
                           pkg-name)))
          (when (and (symbol? formal-target)
                     (not (equal? origin formal-target)))
            (ada-internal-error
             (string-append
              "generic formal package actual '"
              (symbol->string pkg-name)
              "' is not an instance of '"
              (symbol->string formal-target) "'")))
          (list pkg-name pkg-frame)))))
(define (generic-expanded-name unit-name name)
  (and (symbol? unit-name) (symbol? name)
       (string->symbol
        (string-append (symbol->string unit-name) "."
                       (symbol->string name)))))

(define (subprogram-instance-from-formals target formals actual-specs env name)
  (let* ((expanded (expand-generic-formals formals))
         (n (length expanded))
         (slots (make-vector n #f)))
    (if (> (length actual-specs) n)
        (ada-internal-error "too many generic actuals"))
    (let loop ((as actual-specs) (pos 0))
      (when (pair? as)
        (let ((spec (car as)))
          (if (and (pair? spec)
                   (eq? (car spec) 'generic-actual)
                   (symbol? (cadr spec)))
              (let find ((i 0))
                (if (>= i n)
                    (ada-internal-error
                     (string-append "unknown generic formal parameter '"
                                    (symbol->string (cadr spec)) "'"))
                    (if (eq? (cadr (list-ref expanded i)) (cadr spec))
                        (begin
                          (vector-set! slots i spec)
                          (loop (cdr as) pos))
                        (find (+ i 1)))))
              (let place ((p pos))
                (cond
                  ((>= p n)
                   (ada-internal-error "too many generic actuals"))
                  ((vector-ref slots p)
                   (place (+ p 1)))
                  (else
                   (vector-set! slots p spec)
                   (loop (cdr as) (+ p 1)))))))))
    (let check ((i 0))
      (if (< i n)
          (let* ((formal (list-ref expanded i))
                 (spec (vector-ref slots i))
                 (default (or (and (eq? (car formal) 'object)
                                   (>= (length formal) 5)
                                   (list-ref formal 4))
                              (and (eq? (car formal) 'subprogram)
                                   (>= (length formal) 6)
                                   (list-ref formal 5)))))
            (if (or spec default)
                (check (+ i 1))
                (ada-internal-error "generic actual count mismatch")))))
    (let* ((clone-env (extend-env (procedure-env target)))
           (unit-name (procedure-name target))
           (subst '()))
      (when (symbol? unit-name)
        (record-subprogram-origin! name unit-name))
      (let loop ((i 0))
        (when (< i n)
          (let* ((formal (list-ref expanded i))
                 (spec (vector-ref slots i))
                 (tag (car formal)))
            (cond
              ((eq? tag 'type)
               (let* ((fname (cadr formal))
                      (actual-type
                       (resolve-type-spec
                        (generic-type-actual-spec spec) env)))
                 (define-type! fname actual-type clone-env)
                 (let ((expanded (generic-expanded-name unit-name fname)))
                   (when expanded
                     (define-type! expanded actual-type clone-env)))
                 (set! subst (cons (cons fname actual-type) subst))))
              ((eq? tag 'object)
               (let* ((oname (cadr formal))
                      (mode (caddr formal))
                      (type-spec (cadddr formal))
                      (default (and (>= (length formal) 5)
                                    (list-ref formal 4)))
                      (type (resolve-type-spec type-spec clone-env))
                      (missing? (not spec))
                      (actual-expr
                       (if missing?
                           default
                           (generic-actual-expression spec))))
                 (if (memq mode '(out in-out))
                     (let ((location (eval-lvalue actual-expr env)))
                       (define-object! oname location clone-env)
                       (let ((expanded (generic-expanded-name unit-name oname)))
                         (when expanded
                           (define-object! expanded location clone-env))))
                     (let ((value
                            (copy-value
                             (require-type
                              type
                              (eval-expr-typed
                               actual-expr (if missing? clone-env env) type)
                              (symbol->string oname)))))
                       (when (record-value? value)
                         (record-value-set-constrained! value #t))
                       (register-string-bound-for-type! type value)
                       (let ((cell (make-cell type #f value)))
                         (define-object! oname cell clone-env)
                         (let ((expanded (generic-expanded-name unit-name oname)))
                           (when expanded
                             (define-object! expanded cell clone-env))))))))
              ((eq? tag 'package)
               (let* ((formal-name (cadr formal))
                      (spec (vector-ref slots i))
                      (resolved
                       (resolve-generic-formal-package-actual
                        formal spec env))
                      (pkg-frame (cadr resolved)))
                 (mirror-package! formal-name pkg-frame clone-env)
                 (register-package-frame! formal-name pkg-frame)
                 (let* ((actual-name (car resolved))
                        (actual-origin (or (package-instance-origin actual-name)
                                           actual-name)))
                   (record-package-origin! formal-name actual-origin))
                 (for-each
                  (lambda (type-entry)
                    (let ((type-name (car type-entry))
                          (type-desc (cdr type-entry)))
                      (define-type! type-name type-desc clone-env)
                      (unless (assq type-name subst)
                        (set! subst
                              (cons (cons type-name type-desc)
                                    subst)))))
                  (reverse (frame-slot pkg-frame 1)))))
              ((eq? tag 'subprogram)
               (let* ((default (and (>= (length formal) 6)
                                    (list-ref formal 5)))
                      (expr (cond
                              (spec (generic-actual-expression spec))
                              ((eq? default 'box)
                               (list 'name (cadr formal)))
                              ((pair? default) default)
                              (default (list 'name default))
                              (else (ada-internal-error
                                     "missing generic subprogram actual"))))
                      (resolution-env
                       (if (and (not spec)
                                default
                                (not (eq? default 'box)))
                           (or (procedure-env target) env)
                           env))
                      (raw-proc
                       (or (resolve-formal-subprogram-actual
                            expr formal resolution-env clone-env)
                           (ada-internal-error
                            (string-append
                            "generic actual subprogram not found: "
                            (let ((n (and (pair? expr)
                                          (memq (car expr) '(name select))
                                          (dotted-name expr))))
                              (cond ((and n (symbol? n)) (symbol->string n))
                                    ((pair? expr) (symbol->string (car expr)))
                                    (else "atom")))))))
                      (proc (or (select-formal-subprogram-actual
                                 raw-proc formal clone-env)
                                (ada-internal-error
                                 (string-append
                                  "generic actual subprogram for '"
                                  (symbol->string (cadr formal))
                                  "' does not match formal profile"))))
                      (pname (cadr formal))
                      (formal-params (and (>= (length formal) 4)
                                          (list-ref formal 3)))
                      (formal-ret (and (>= (length formal) 5)
                                       (list-ref formal 4)))
                      (resolved-params
                       (if (list? formal-params)
                           (resolve-params formal-params clone-env)
                           '()))
                      (resolved-ret
                       (and formal-ret
                            (resolve-type-spec formal-ret clone-env)))
                      (wrapper
                       (make-procedure pname resolved-params resolved-ret '()
                                       (list 'rename proc) clone-env)))
                 (define-proc! pname wrapper clone-env)))
              (else #t)))
          (loop (+ i 1))))
      (for-each
       (lambda (formal)
         (when (and (pair? formal)
                    (eq? (car formal) 'use-clause))
           (import-package! (cadr formal) (car clone-env) clone-env)))
       formals)
      (let* ((params (procedure-params target))
             (ret (procedure-return target))
             (proc (make-procedure
                    name
                    (map (lambda (p)
                           (list (car p) (cadr p)
                                 (substitute-type (caddr p) subst)
                                 (cadddr p)))
                         params)
                    (and ret (substitute-type ret subst))
                    (procedure-decls target)
                    (procedure-body target)
                    clone-env)))
        (when (symbol? unit-name)
          (define-proc! unit-name proc clone-env))
        (define-proc! name proc env)))))
(define (subprogram-instance target actuals env name . object-actuals)
  (let* ((params (procedure-params target))
         (ret (procedure-return target))
         (profile-names
          (unique-names
           (append (map (lambda (p) (type-name (caddr p))) params)
                   (if ret (list (type-name ret)) '()))))
         (formals (let loop ((names *generic-formal-type-names*) (acc '()))
                    (cond ((null? names) (reverse acc))
                          ((memq (car names) profile-names)
                           (loop (cdr names) (cons (car names) acc)))
                          (else (loop (cdr names) acc)))))
         (subst (map cons formals actuals))
         (unit-name (procedure-name target))
         (clone-env (extend-env (procedure-env target))))
    (when (symbol? unit-name)
      (record-subprogram-origin! name unit-name))
    (if (not (= (length formals) (length actuals)))
        (ada-internal-error "generic actual count mismatch"))
    (for-each (lambda (pair)
                (define-type! (car pair) (cdr pair) clone-env)
                (let ((expanded (generic-expanded-name unit-name (car pair))))
                  (when expanded
                    (define-type! expanded (cdr pair) clone-env))))
              subst)
    (when (pair? object-actuals)
      (for-each
       (lambda (entry)
         (let ((cell (make-cell #f #t (cdr entry))))
           (define-object! (car entry) cell clone-env)
           (let ((expanded (generic-expanded-name unit-name (car entry))))
             (when expanded
               (define-object! expanded cell clone-env)))))
       (car object-actuals)))
    (define-object! '*generic-instance*
                    (make-cell #f #f #t) clone-env)
    (let ((proc
           (make-procedure
            name
            (map (lambda (p)
                   (list (car p) (cadr p)
                         (substitute-type (caddr p) subst)
                         (cadddr p)))
                 params)
            (and ret (substitute-type ret subst))
            (procedure-decls target)
            (procedure-body target)
            clone-env)))
      (when (symbol? unit-name)
        (define-proc! unit-name proc clone-env))
      (define-proc! name proc env))))
(define (type-mentions-base? type base-name)
  (cond
    ((not (pair? type)) #f)
    ((eq? (type-name type) base-name) #t)
    ((access-type? type)
     (let ((designated (access-type-designated type)))
       (and designated (type-mentions-base? designated base-name))))
    (else #f)))
(define (derive-type-mentioning type base-name descriptor)
  (cond
    ((not (pair? type)) type)
    ((eq? (type-name type) base-name) descriptor)
    ((access-type? type)
     (let ((designated (access-type-designated type)))
       (if (and designated (type-mentions-base? designated base-name))
           (make-access-type
            (type-name type)
            (derive-type-mentioning designated base-name descriptor)
            (access-type-null-excluding? type))
           type)))
    (else type)))
(define (derive-subprogram proc base param-descriptor ret-descriptor)
  (if (not (procedure-value? proc))
      proc
      (let* ((params (procedure-params proc))
             (ret (procedure-return proc))
             (base-name (type-name base))
             (mentions
              (or (and ret (type-mentions-base? ret base-name))
                  (let loop ((ps params))
                    (cond ((null? ps) #f)
                          ((type-mentions-base? (caddr (car ps)) base-name) #t)
                          (else (loop (cdr ps))))))))
        (if (not mentions)
            #f
            (make-procedure
             (procedure-name proc)
             (map (lambda (p)
                    (list (car p) (cadr p)
                          (derive-type-mentioning
                           (caddr p) base-name param-descriptor)
                          (cadddr p)))
                  params)
             (if (and ret (type-mentions-base? ret base-name))
                 (derive-type-mentioning ret base-name ret-descriptor)
                 ret)
             (procedure-decls proc)
             (procedure-body proc)
             (procedure-env proc))))))
(define (local-procedure-same-profile name proc env)
  (let ((entry (assq name (frame-slot (car env) 2))))
    (and entry
         (let loop ((ps (if (overload-set? (cdr entry))
                            (overload-set-procs (cdr entry))
                            (list (cdr entry)))))
           (cond ((null? ps) #f)
                 ((and (procedure-value? (car ps))
                       (procedure-same-profile? (car ps) proc))
                  (car ps))
                 (else (loop (cdr ps))))))))
(define (symbol-qualified? name)
  (and (memv #\. (string->list (symbol->string name))) #t))
(define (derive-primitive-subprograms! base param-descriptor ret-descriptor env)
  (let* ((seen '())
         (extra
          (let loop ((ps (map cdr *package-frames*)) (acc '()))
            (cond ((null? ps) (reverse acc))
                  ((memq (car ps) env) (loop (cdr ps) acc))
                  (else (loop (cdr ps) (cons (car ps) acc))))))
         (frames (append env extra)))
    (for-each
     (lambda (frame)
       (let ((include-hidden? (memq frame env)))
       (for-each
        (lambda (entry)
          (let ((value (cdr entry)))
            (unless (or (symbol-qualified? (car entry))
                        (and (not include-hidden?)
                             (hidden-name? frame 2 (car entry))))
            (for-each
             (lambda (proc)
               (if (and (procedure-value? proc)
                        (not (memq proc seen))
                        (or include-hidden?
                            (not (procedure-hidden? proc))))
                   (begin
                     (set! seen (cons proc seen))
                     (mark-primitive! proc (type-name base))
                     (let ((derived (derive-subprogram proc base
                                                       param-descriptor
                                                       ret-descriptor)))
                       (when derived
                         (let ((local (local-procedure-same-profile
                                       (procedure-name proc) derived env)))
                           (if local
                               (mark-primitive! local
                                                (type-name param-descriptor))
                               (begin
                                 (mark-primitive! derived
                                                  (type-name param-descriptor))
                                 (register-derived-procedure! proc derived)
                                 (define-proc! (procedure-name proc)
                                               derived env)))))))))
             (reverse
              (if (overload-set? value)
                  (overload-set-procs value)
                  (list value)))))))
        (frame-slot frame 2))))
     frames)))
(define (derive-from-type! base descriptor env)
  (derive-primitive-subprograms! base descriptor descriptor env)
  (for-each
   (lambda (iname)
     (let ((iface (lookup-type iname env)))
       (when (and iface (not (eq? (type-name iface)
                                  (type-name base))))
         (derive-primitive-subprograms!
          iface descriptor descriptor env))))
   (or (interfaces-of (type-name base)) '())))
(define (compatible-rename-target target params ret)
  (cond
    ((not target) #f)
    ((builtin? target) target)
    ((procedure-value? target)
     (and (procedure-profile-matches? target params ret) target))
    ((overload-set? target)
     (let ((matching
            (let loop ((ps (overload-set-procs target)) (acc '()))
              (cond ((null? ps) (reverse acc))
                    ((or (builtin? (car ps))
                         (and (procedure-value? (car ps))
                              (procedure-profile-matches?
                               (car ps) params ret)))
                     (loop (cdr ps) (cons (car ps) acc)))
                    (else (loop (cdr ps) acc))))))
       (cond ((null? matching) #f)
             ((null? (cdr matching)) (car matching))
             (else (make-overload-set matching)))))
    (else #f)))
(define (predefined-scalar-type-name? name)
  (memq name '(integer natural positive short_integer long_integer
               float short_float long_float duration boolean character
               wide_character wide_wide_character string wide_string
               wide_wide_string)))
(define (operator-primitive-type name params ret)
  (and (memq name '(= /= < <= > >= + - * / ** & and or xor not abs mod rem))
       (let loop ((ps params))
         (cond
           ((null? ps)
            (and ret
                 (let ((n (and (pair? ret) (type-name ret))))
                   (and n (symbol? n)
                        (not (predefined-scalar-type-name? n))
                        n))))
           (else
            (let* ((type (caddr (car ps)))
                   (n (and (pair? type) (type-name type))))
              (if (and n (symbol? n)
                       (not (predefined-scalar-type-name? n)))
                  n
                  (loop (cdr ps)))))))))
(define (primitive-override-type name params ret env)
  (let* ((candidate (make-procedure name params ret '() '() env))
         (existing (lookup-proc-local name env))
         (procs (cond ((overload-set? existing) (overload-set-procs existing))
                      (existing (list existing))
                      (else '()))))
    (let loop ((ps procs))
      (cond ((null? ps) #f)
            ((and (procedure-value? (car ps))
                  (procedure-primitive? (car ps))
                  (procedure-same-profile? (car ps) candidate)
                  (pair? params)
                  (pair? (procedure-params (car ps)))
                  (eq? (type-name (caddr (car params)))
                       (type-name (caddr (car (procedure-params (car ps)))))))
             (type-name (caddr (car params))))
            (else (loop (cdr ps)))))))
(define (resolve-params params env)
  (map (lambda (p)
         (let* ((type-spec (caddr p))
                (resolved (resolve-type-spec type-spec env))
                (resolved
                 (if (and (pair? type-spec)
                          (memq (car type-spec)
                                '(access-spec not-null-spec))
                          (access-type? resolved)
                          (let* ((designated
                                  (access-type-designated resolved)))
                            (and designated
                                 (let ((name (type-name designated)))
                                   (and (symbol? name)
                                        (assq name *tagged-type-parents*))))))
                     (make-access-type
                      (type-name resolved)
                      (access-type-designated resolved) #t)
                     resolved)))
           (list (car p) (cadr p) resolved (cadddr p))))
       params))
(define (array-bounds-exact-match? formal-dims actual-dims)
  (cond
    ((or (null? formal-dims) (null? actual-dims))
     (and (null? formal-dims) (null? actual-dims)))
    ((dim-unbounded? (car formal-dims))
     (array-bounds-exact-match? (cdr formal-dims) (cdr actual-dims)))
    ((not (value-equal? (cadr (car formal-dims))
                        (cadr (car actual-dims))))
     #f)
    ((not (value-equal? (caddr (car formal-dims))
                        (caddr (car actual-dims))))
     #f)
    (else (array-bounds-exact-match? (cdr formal-dims)
                                     (cdr actual-dims)))))
(define (formal-composite-actual-compatible? type value)
  (cond
    ((array-type? type)
     (and (array-value? value)
          (array-bounds-exact-match? (array-type-dims type)
                                     (array-value-dims value))
          (type-accepts? type value)))
    ((record-type? type)
     (and (record-value? value)
          (type-accepts? type value)))
    (else #t)))
(define (perform-argument-copy-outs! copy-outs)
  (for-each
   (lambda (entry)
     (let ((location (car entry))
           (actual-type (cadr entry))
           (formal-cell (caddr entry))
           (name (cadddr entry)))
       (location-set! location
                      (require-type actual-type
                                    (location-get formal-cell)
                                    "out parameter"))))
   copy-outs))
(define (bind-arguments! proc arg-asts caller-env frame)
  (let* ((params (procedure-params proc))
         (n (length params))
         (slots (make-vector n #f))
         (positional 0))
    (for-each
     (lambda (assoc)
       (cond
         ((eq? (car assoc) 'named)
          (let ((name (cadr assoc)))
            (if (not (symbol? name))
                (ada-internal-error "named parameter must be an identifier"))
            (let loop ((ps params) (i 0))
              (cond
                ((null? ps)
                 (ada-internal-error
                  (string-append "unknown parameter " (symbol->string name))))
                ((eq? (caar ps) name)
                 (vector-set! slots i (caddr assoc)))
                (else (loop (cdr ps) (+ i 1)))))))
         ((eq? (car assoc) 'pos)
          (if (>= positional n)
              (ada-internal-error
                (string-append
                 "too many arguments: "
                 (if (symbol? (procedure-name proc))
                     (symbol->string (procedure-name proc)) "?")
                 " got " (number->string (length arg-asts))
                 " expected " (number->string n))))
          (vector-set! slots positional (cadr assoc))
          (set! positional (+ positional 1)))
         (else (ada-internal-error (string-append "invalid argument association " (display-to-string assoc))))))
     arg-asts)
    (let loop ((index 0) (copy-outs '()))
      (if (>= index n)
          (reverse copy-outs)
        (let* ((param (list-ref params index))
               (name (car param))
               (mode (cadr param))
               (type (caddr param))
               (default (cadddr param))
               (arg (vector-ref slots index)))
          (cond
            ((not arg)
             (if default
                 (define-object!
                  name
                  (make-cell type (if (eq? mode 'in) #f #t)
                             (register-string-bound-for-type!
                              type
                              (require-type
                               type
                               (coerce-record-assignment
                                type
                                (coerce-array-assignment
                                 type
                                 (eval-expr-typed default
                                                  (procedure-env proc) type)
                                 (procedure-env proc)))
                               (symbol->string name))))
                  (list frame))
                 (ada-internal-error
                  (string-append "missing argument for "
                                 (symbol->string name))))
             (loop (+ index 1) copy-outs))
            ((memq mode '(out in-out))
             (let ((location (eval-lvalue arg caller-env)))
               (if (or (scalar-type? type) (enum-type? type)
                       (access-type? type))
                   (let* ((formal-cell
                           (make-cell
                            type #t
                            (if (eq? mode 'in-out)
                                (require-type type (location-get location)
                                              (symbol->string name))
                                (default-value type)))))
                     (define-object! name formal-cell (list frame))
                     (loop (+ index 1)
                           (cons (list location (location-type location)
                                       formal-cell name)
                                 copy-outs)))
                   (let* ((actual-type (location-type location))
                          ;; A distinct descriptor preserves the effective
                          ;; subtype constraints without applying its subtype
                          ;; predicates inside the subprogram body.  A formal
                          ;; constrained record subtype makes the view
                          ;; constrained even when the actual is unconstrained.
                          (view-type
                           (append
                            (if (and (record-type? type)
                                     (record-type-constrained? type))
                                type
                                actual-type)
                            '()))
                          (formal-location
                           (make-location
                            view-type #t
                            (lambda () (location-get location))
                            (lambda (v) (location-set! location v))
                            (location-identity location)
                            (location-accessibility location))))
                     (when (not (formal-composite-actual-compatible?
                                 type (location-get location)))
                       (raise-constraint!
                        "actual parameter subtype constraints mismatch"))
                     (define-object! name formal-location (list frame))
                     ;; Out/in-out composite actuals alias storage but are
                     ;; checked against the actual subtype on return.
                     (loop (+ index 1)
                           (cons (list location actual-type
                                       formal-location name)
                                 copy-outs))))))
            (else
             (let* ((raw (eval-expr-typed arg caller-env type))
                    (raw (if (container-reference-value? raw)
                             (location-get (container-reference-location raw))
                             raw))
                    (value (copy-value
                            (require-type type raw
                                          (symbol->string name)))))
               (when (record-value? value)
                 (record-value-set-constrained! value #t))
               (register-string-bound-for-type! type value)
               (define-object! name (make-cell type (if (eq? mode 'in) #f #t) value)
                               (list frame))
               (loop (+ index 1) copy-outs)))))))))
(define (invoke-function-value proc value)
  (cond
    ((builtin? proc) ((builtin-function proc) (list value)))
    ((procedure-value? proc)
     (call-closure proc (list (list 'pos value)) '()))
    (else
     (ada-internal-error "mapping function value is not callable"))))
(state-set-invoke-mapping-function! invoke-function-value)

(define (find-completed-derived-original proc)
  (let* ((name (procedure-name proc))
         (arity (length (procedure-params proc)))
         (all (append
               (let ((visible (lookup-proc name (procedure-env proc))))
                 (cond ((overload-set? visible)
                        (overload-set-procs visible))
                       ((procedure-value? visible) (list visible))
                       (else '())))
               (all-procedures-named name (procedure-env proc)))))
    (let loop ((ps all))
      (cond
        ((null? ps) #f)
        ((and (procedure-value? (car ps))
              (not (eq? (car ps) proc))
              (not (procedure-forward? (car ps)))
              (not (derived-procedure? (car ps)))
              (= (length (procedure-params (car ps))) arity))
         (car ps))
        (else (loop (cdr ps)))))))
(define (call-container-op-with-blocking op info arg-asts caller-env)
  (let loop ()
    (let ((result
           (guard (e ((and (pair? e) (eq? (car e) 'container-queue-block))
                      (yield-current-task! #t)
                      (loop)))
             (execute-container-op op info arg-asts caller-env))))
      (let ((wakes (container-take-pending-wakes!)))
        (for-each
         (lambda (task)
           (when (and task (task-value? task) (not (task-value-done? task)))
             (resume-task-now! task)))
         wakes))
      result)))
(define (call-closure proc arg-asts caller-env)
  (if (and (pair? (procedure-body proc))
           (eq? (car (procedure-body proc)) 'container-op))
      (call-container-op-with-blocking
       (cadr (procedure-body proc))
       (caddr (procedure-body proc))
       arg-asts caller-env)
      (call-closure-general proc arg-asts caller-env)))
(define (argument-ast-expression entry)
  (if (and (pair? entry) (eq? (car entry) 'named))
      (caddr entry)
      (cadr entry)))
(define (call-closure-general proc arg-asts caller-env)
  (if (and (pair? (procedure-body proc))
           (eq? (car (procedure-body proc)) 'unchecked-conversion))
      (let* ((body (procedure-body proc))
             (source-type (cadr body))
             (target-type (caddr body))
             (value (if (pair? arg-asts)
                        (eval-expr-typed
                         (argument-ast-expression (car arg-asts))
                         caller-env source-type)
                        (ada-internal-error
                         "Unchecked_Conversion expects one argument"))))
        (unchecked-convert-value source-type target-type value))
      (if (and (pair? (procedure-body proc))
               (eq? (car (procedure-body proc)) 'unchecked-deallocate))
      (if (or (null? arg-asts) (not (eq? (caar arg-asts) 'pos)))
          (ada-internal-error "Unchecked_Deallocation needs an access object")
          (let* ((body (procedure-body proc))
                 (designated-type (and (pair? (cdr body)) (cadr body)))
                 (location (eval-lvalue (cadr (car arg-asts)) caller-env))
                 (value (location-get location)))
            (unless (access-value? value)
              (ada-internal-error
               "Unchecked_Deallocation requires an access object"))
            (when (not (null-access? value))
              (let ((cell (access-value-cell value)))
                (when (and designated-type
                           (controlled-contains? designated-type))
                  (unregister-controlled-allocation! cell)
                  (controlled-tree-operation!
                   'finalize designated-type cell caller-env))))
            (location-set! location (null-access))))
  (if (and (pair? (procedure-body proc))
           (eq? (car (procedure-body proc)) 'prefixed-view-bound))
      (let* ((target (cadr (procedure-body proc)))
             (prefix-node (caddr (procedure-body proc)))
             (full-args (cons (list 'pos prefix-node) arg-asts)))
        (eval-procedure-call target full-args caller-env))
  (if (and (pair? (procedure-body proc))
           (eq? (car (procedure-body proc)) 'protected-operation-access))
      (call-protected-operation (cadr (procedure-body proc))
                                (caddr (procedure-body proc))
                                arg-asts caller-env)
  (begin
  (when (procedure-forward? proc)
    (let ((real (and (derived-procedure? proc)
                     (find-completed-derived-original proc))))
      (if real
          (set! proc real)
          (raise-program-error!
           (string-append "call of unelaborated subprogram "
                          (symbol->string (procedure-name proc)))))))
  (if (and (pair? (procedure-body proc))
           (eq? (car (procedure-body proc)) 'object-rename))
      (eval-name (cadr (procedure-body proc)) caller-env)
  (if (and (pair? (procedure-body proc))
           (eq? (car (procedure-body proc)) 'rename))
      (let ((target (cadr (procedure-body proc))))
        (cond
          ((and (pair? target)
                (eq? (car target) 'task-entry-rename-profile))
           (let* ((location (lookup-object (cadr target) caller-env))
                  (task-value (and location (location-get location)))
                  (task (and (task-value? task-value)
                             (task-value-from-value task-value))))
             (if (not task)
                 (ada-internal-error "task entry rename target not found")
                 (call-task-entry task (caddr target) #f
                                  arg-asts caller-env
                                  (cadddr target)))))
          ((and (pair? target)
                (eq? (car target) 'task-entry-rename-current))
           (let* ((task (and *current-task*
                             (task-value-from-value *current-task*)))
                  (family? (and (>= (length target) 3) (caddr target)))
                  (first-arg (and family? (pair? arg-asts) (car arg-asts)))
                  (index-expr (and first-arg
                                   (if (eq? (car first-arg) 'named)
                                       (caddr first-arg)
                                       (cadr first-arg))))
                  (index (and index-expr (eval-expr index-expr caller-env)))
                  (call-args (if family?
                                 (if (pair? arg-asts) (cdr arg-asts) '())
                                 arg-asts)))
             (if (not task)
                 (ada-internal-error "task entry rename target not found")
                 (call-task-entry task (cadr target) index
                                  call-args caller-env))))
          ((and (pair? target)
                (eq? (car target) 'task-entry-rename-object))
           (let* ((task (cadr target))
                  (entry-name (caddr target))
                  (index (and (>= (length target) 4)
                              (list-ref target 3)))
                  (frame (make-frame))
                  (copy-outs (bind-arguments! proc arg-asts caller-env frame))
                  (call-env (cons frame (procedure-env proc)))
                  (forward-args
                   (map (lambda (p)
                          (list 'pos (list 'name (car p))))
                        (procedure-params proc)))
                  (result (call-task-entry task entry-name index
                                           forward-args call-env #f #t)))
             (perform-argument-copy-outs! copy-outs)
             result))
          ((and (pair? target)
                (eq? (car target) 'task-entry-rename))
           (let* ((location (lookup-object (cadr target) caller-env))
                  (task-value (and location (location-get location)))
                  (task (and (task-value? task-value)
                             (task-value-from-value task-value))))
             (if (not task)
                 (ada-internal-error "task entry rename target not found")
                 (call-task-entry task (caddr target) #f
                                  arg-asts caller-env))))
          ((and (pair? target) (eq? (car target) 'standard-operator))
           (hook-invoke *call-standard-operator-hook*
                        (cadr target) arg-asts caller-env))
          ((and (pair? target) (eq? (car target) 'operator))
           (let ((op (cadr target)))
             (cond
               ((= (length arg-asts) 1)
                (eval-unary op (eval-expr (cadr (car arg-asts))
                                          caller-env)))
               ((= (length arg-asts) 2)
                (eval-binary op (cadr (car arg-asts))
                             (cadr (cadr arg-asts)) caller-env))
               (else
                (ada-internal-error "operator rename arity")))))
          (else
           (if (pair? (procedure-params proc))
               (let* ((frame (make-frame))
                      (copy-outs
                       (bind-arguments! proc arg-asts caller-env frame))
                      (call-env (cons frame (procedure-env proc)))
                      (forward-args
                       (map (lambda (p)
                              (list 'pos (list 'name (car p))))
                            (procedure-params proc)))
                      (result (eval-procedure-call target forward-args
                                                   call-env)))
                 (perform-argument-copy-outs! copy-outs)
                 result)
               (eval-procedure-call target arg-asts caller-env)))))
  (let ((frame (make-frame))
        (saved-return-type *return-type*)
        (saved-stack *call-stack*)
        (saved-target *assignment-target-location*))
    (define-object! '$scope-instance (make-cell #f #f proc) (list frame))
    (define-object! '$subprogram-name
                    (make-cell #f #f (procedure-name proc)) (list frame))
    (when *trace?*
      (trace-line "CALL" (procedure-name proc) (length saved-stack)))
    (state-set-call-stack! (cons (procedure-name proc) saved-stack))
    (let ((copy-outs (bind-arguments! proc arg-asts caller-env frame)))
    ;; A target name in the caller's assignment RHS is not visible in the
    ;; callee's body.
    (state-set-assignment-target-location! #f)
    (let ((call-env (cons frame (procedure-env proc)))
          (saved-accessibility (current-accessibility-level)))
      (set-accessibility-level! (+ saved-accessibility 1))
      (let ((signal
             (guard (e (#t
                        (set-accessibility-level! saved-accessibility)
                        (state-set-return-type! saved-return-type)
                        (state-set-call-stack! saved-stack)
                        (state-set-assignment-target-location! saved-target)
                        (await-tasks-in-frame! frame)
                        (terminate-tasks-in-frame! frame)
                        (finalize-controlled-in-frame! frame)
                        (raise e)))
               (exec-declarations (procedure-decls proc) call-env)
               (activate-tasks-in-frame! frame)
               (state-set-return-type! (procedure-return proc))
               (execute-body (procedure-body proc) call-env))))
        (set-accessibility-level! saved-accessibility)
        (state-set-return-type! saved-return-type)
        (state-set-call-stack! saved-stack)
        (state-set-assignment-target-location! saved-target)
        (when *trace?*
          (trace-line "RET " (procedure-name proc) (length saved-stack)))
        (let ((result
        (cond
          ((eq? signal 'normal)
           (if (procedure-return proc)
               (raise-program-error!
                (string-append "function "
                               (symbol->string (procedure-name proc))
                               " returned without a value"))
               (if #f #f)))
          ((and (pair? signal) (eq? (car signal) 'return))
           (if (procedure-return proc)
               (if (eq? (cadr signal) 'no-value)
                   (raise-program-error!
                    (string-append "function "
                                   (symbol->string (procedure-name proc))
                                   " returned without a value"))
                   (require-type (procedure-return proc) (cadr signal)
                                 "function result"))
               (if (eq? (cadr signal) 'no-value)
                   (if #f #f)
                   (ada-internal-error "procedure returned a value"))))
          (else (ada-internal-error "invalid control signal in procedure")))))
          (await-tasks-in-frame! frame)
          (perform-argument-copy-outs! copy-outs)
          (terminate-tasks-in-frame! frame)
          (finalize-controlled-in-frame! frame)
          result)))))))))))))

))
