;;; Statement execution and control-flow mechanics, using evaluator hooks
;;; to avoid import cycles with declarations and expression evaluation.
(define-library (tr7-ada evaluator-statements)
  (export clear-task-exception-handlers! coerce-array-assignment
          dispatch-task-exception! eval-condition execute-body
          execute-body-with-prelude execute-statements
          signal-current-task-abort! task-abort-condition?
          set-evaluator-statements-hooks!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error cadddr caddr cddddr remove-eq)
          (only (tr7-ada state) *assert-check-policy* *assignment-rhs-expr* *assignment-target-location* *call-stack* *current-exception* *current-stmt* *current-task* *modular-types* *return-type* *share-next-aggregate-cache* *statement-call* *suspended-tasks* *task-exception-handlers* state-set-assignment-rhs-expr! state-set-assignment-target-location! state-set-call-stack! state-set-current-exception! state-set-current-stmt! state-set-return-type! state-set-share-next-aggregate-cache! state-set-statement-call! state-set-suspended-tasks! state-set-task-exception-handlers!)
          (only (tr7-ada values) ada-exception-condition? any boolean-value? current-accessibility-level exact-integer-value? exception-object? location-get location-set! location-type make-cell make-location raise-assertion! raise-constraint! set-accessibility-level! type-name)
          (only (tr7-ada types) access-value? array-base-name array-element-type array-index-name array-type-dims array-type? array-value-dims array-value-elems array-value-type array-value? container-vector-value? dim-count dim-unbounded? enum-type? enum-value-type enum-value? make-array-type-dims make-array-value-dims make-string-type record-discriminants record-value-constrained? record-value-fields record-value-type record-value? scalar-type? string-high string-type? task-value-identity task-value-set-done! task-value?)
          (only (tr7-ada env) define-object! find-package-frame lookup-object lookup-type make-frame mirror-package! register-package-frame! symbol-last-suffix)
          (only (tr7-ada strings) string-lower-bound string-upper-bound)
          (only (tr7-ada runtime-values) coerce-record-assignment coerce-value-constrainedness controlled-contains? copy-value require-type value-equal?)
          (only (tr7-ada attributes) discrete-compare discrete-next discrete-prev range->bounds)
          (only (tr7-ada controlled) controlled-tree-operation! finalize-controlled-in-frame!)
          (only (tr7-ada tasking) task-value-from-value)
          (only (tr7-ada containers) container-check-assignment-tamper! container-for-of-begin! container-for-of-end! container-iterator-begin! container-iterator-end! container-iterator? container-preserve-assignment! container-vector-for-of-locations container-vector-iterator-cursor-type container-vector-iterator-cursors)
          (only (tr7-ada checks) statement-label)
          (only (tr7-ada hooks) hook-invoke hook-set! make-hook)
          (only (tr7-ada evaluator-types) resolve-type-spec value-satisfies-static-predicates?)
          (only (tr7-ada evaluator-attributes) static-predicate-loop-values)
          (only (tr7-ada evaluator-lvalues) eval-lvalue)
          (only (tr7-ada evaluator-defaults) call-with-shared-aggregate-choice-cache default-value eval-aggregate inferred-aggregate-array-type)
          (only (tr7-ada evaluator-operators) aggregate-expression?)
          (only (tr7-ada packages-time) calendar-advance-clock!)
          )
  (begin

(define *activate-tasks-in-frame!-hook* (make-hook "evaluator-statements activate-tasks-in-frame!"))
(define *abort-task-expression!-hook* (make-hook "evaluator-statements abort-task-expression!"))
(define *array-canonical-offsets-hook* (make-hook "evaluator-statements array-canonical-offsets"))
(define *await-tasks-in-frame!-hook* (make-hook "evaluator-statements await-tasks-in-frame!"))
(define *bound-in-index-subtype?-hook* (make-hook "evaluator-statements bound-in-index-subtype?"))
(define *case-parsed-choice-matches?-hook* (make-hook "evaluator-statements case-parsed-choice-matches?"))
(define *case-selector-type-hook* (make-hook "evaluator-statements case-selector-type"))
(define *clear-task-wait!-hook* (make-hook "evaluator-statements clear-task-wait!"))
(define *dim-null-range?-hook* (make-hook "evaluator-statements dim-null-range?"))
(define *drain-runnable-tasks!-hook* (make-hook "evaluator-statements drain-runnable-tasks!"))
(define *eval-expr-hook* (make-hook "evaluator-statements eval-expr"))
(define *eval-expr-typed-hook* (make-hook "evaluator-statements eval-expr-typed"))
(define *eval-condition-hook* (make-hook "evaluator-statements eval-condition"))
(define *eval-name-hook* (make-hook "evaluator-statements eval-name"))
(define *exec-declarations-hook* (make-hook "evaluator-statements exec-declarations"))
(define *execute-accept-stmt-hook* (make-hook "evaluator-statements execute-accept-stmt"))
(define *execute-select-stmt-hook* (make-hook "evaluator-statements execute-select-stmt"))
(define *expire-timed-entry-calls!-hook* (make-hook "evaluator-statements expire-timed-entry-calls!"))
(define *finalize-task-frame!-hook* (make-hook "evaluator-statements finalize-task-frame!"))
(define *register-string-bound-for-type!-hook* (make-hook "evaluator-statements register-string-bound-for-type!"))
(define *resume-suspended-tasks!-hook* (make-hook "evaluator-statements resume-suspended-tasks!"))
(define *run-deferred-tasks!-hook* (make-hook "evaluator-statements run-deferred-tasks!"))
(define *yield-current-task!-hook* (make-hook "evaluator-statements yield-current-task!"))

(define (abort-task-expression! expr env) (hook-invoke *abort-task-expression!-hook* expr env))
(define (activate-tasks-in-frame! frame) (hook-invoke *activate-tasks-in-frame!-hook* frame))
(define (array-canonical-offsets array) (hook-invoke *array-canonical-offsets-hook* array))
(define (await-tasks-in-frame! frame) (hook-invoke *await-tasks-in-frame!-hook* frame))
(define (bound-in-index-subtype? value index-type) (hook-invoke *bound-in-index-subtype?-hook* value index-type))
(define (case-parsed-choice-matches? choice value selector-type env) (hook-invoke *case-parsed-choice-matches?-hook* choice value selector-type env))
(define (case-selector-type expr value env) (hook-invoke *case-selector-type-hook* expr value env))
(define (clear-task-wait! task) (hook-invoke *clear-task-wait!-hook* task))
(define (dim-null-range? low high) (hook-invoke *dim-null-range?-hook* low high))
(define (drain-runnable-tasks! . args) (apply hook-invoke *drain-runnable-tasks!-hook* args))
(define (eval-expr expr env) (hook-invoke *eval-expr-hook* expr env))
(define (eval-expr-typed expr env expected) (hook-invoke *eval-expr-typed-hook* expr env expected))
(define (eval-condition expr env) (hook-invoke *eval-condition-hook* expr env))
(define (eval-name name env) (hook-invoke *eval-name-hook* name env))
(define (exec-declarations decls env) (hook-invoke *exec-declarations-hook* decls env))
(define (execute-accept-stmt stmt env) (hook-invoke *execute-accept-stmt-hook* stmt env))
(define (execute-select-stmt stmt env) (hook-invoke *execute-select-stmt-hook* stmt env))
(define (expire-timed-entry-calls! task duration) (hook-invoke *expire-timed-entry-calls!-hook* task duration))
(define (finalize-task-frame! task) (hook-invoke *finalize-task-frame!-hook* task))
(define (register-string-bound-for-type! type value) (hook-invoke *register-string-bound-for-type!-hook* type value))
(define (resume-suspended-tasks! . args) (apply hook-invoke *resume-suspended-tasks!-hook* args))
(define (run-deferred-tasks! parent) (hook-invoke *run-deferred-tasks!-hook* parent))
(define (yield-current-task! . args) (apply hook-invoke *yield-current-task!-hook* args))

(define (set-evaluator-statements-hooks! abort-task-expression! activate-tasks-in-frame! array-canonical-offsets await-tasks-in-frame! bound-in-index-subtype? case-parsed-choice-matches? case-selector-type clear-task-wait! dim-null-range? drain-runnable-tasks! eval-expr eval-expr-typed eval-name exec-declarations eval-condition execute-accept-stmt execute-select-stmt expire-timed-entry-calls! finalize-task-frame! register-string-bound-for-type! resume-suspended-tasks! run-deferred-tasks! yield-current-task!)
  (hook-set! *abort-task-expression!-hook* abort-task-expression!)
  (hook-set! *activate-tasks-in-frame!-hook* activate-tasks-in-frame!)
  (hook-set! *array-canonical-offsets-hook* array-canonical-offsets)
  (hook-set! *await-tasks-in-frame!-hook* await-tasks-in-frame!)
  (hook-set! *bound-in-index-subtype?-hook* bound-in-index-subtype?)
  (hook-set! *case-parsed-choice-matches?-hook* case-parsed-choice-matches?)
  (hook-set! *case-selector-type-hook* case-selector-type)
  (hook-set! *clear-task-wait!-hook* clear-task-wait!)
  (hook-set! *dim-null-range?-hook* dim-null-range?)
  (hook-set! *drain-runnable-tasks!-hook* drain-runnable-tasks!)
  (hook-set! *eval-expr-hook* eval-expr)
  (hook-set! *eval-expr-typed-hook* eval-expr-typed)
  (hook-set! *eval-condition-hook* eval-condition)
  (hook-set! *eval-name-hook* eval-name)
  (hook-set! *exec-declarations-hook* exec-declarations)
  (hook-set! *execute-accept-stmt-hook* execute-accept-stmt)
  (hook-set! *execute-select-stmt-hook* execute-select-stmt)
  (hook-set! *expire-timed-entry-calls!-hook* expire-timed-entry-calls!)
  (hook-set! *finalize-task-frame!-hook* finalize-task-frame!)
  (hook-set! *register-string-bound-for-type!-hook* register-string-bound-for-type!)
  (hook-set! *resume-suspended-tasks!-hook* resume-suspended-tasks!)
  (hook-set! *run-deferred-tasks!-hook* run-deferred-tasks!)
  (hook-set! *yield-current-task!-hook* yield-current-task!))

(define (label-name-matches? actual requested)
  (or (eq? actual requested)
      (let ((suffix (symbol-last-suffix requested)))
        (and suffix (eq? actual suffix)))))
(define (find-label-index label stmts)
  (let loop ((rest stmts) (index 0))
    (cond
      ((null? rest) #f)
      ((label-name-matches? (statement-label (car rest)) label) index)
      (else (loop (cdr rest) (+ index 1))))))
(define (execute-statements stmts env)
  (let loop ((rest stmts))
    (if (null? rest)
        'normal
        (let ((signal (execute-statement (car rest) env)))
          (cond
            ((eq? signal 'normal) (loop (cdr rest)))
            ((and (pair? signal) (eq? (car signal) 'goto))
             (let ((index (find-label-index (cadr signal) stmts)))
               (if index
                   (loop (list-tail stmts index))
                   signal)))
            (else signal))))))
(define *task-abort-signal* (list 'task-abort))

(define (task-abort-condition? value)
  (eq? value *task-abort-signal*))

(define (signal-current-task-abort!)
  (raise *task-abort-signal*))

(define (dispatch-exception condition handlers env
                              saved-return-type saved-stack
                              . unhandled-thunk)
  (let ((exception (cadr condition))
        (unhandled (and (pair? unhandled-thunk) (car unhandled-thunk))))

    (let loop ((rest handlers))
      (if (null? rest)
          (if unhandled
              (unhandled)
              (raise condition))
          (let* ((handler (car rest))
                 (choices (car handler))
                 (body (cadr handler))
                 (param (if (>= (length handler) 3) (caddr handler) #f))
                 (matches (or (memq 'others choices)
                              (any (lambda (name)
                                     (let ((value (eval-name name env)))
                                       (and (exception-object? value)
                                            (eq? value exception))))
                                   choices))))
            (if matches
                (let ((saved-exception *current-exception*)
                      (handler-env
                       (if param
                           (let ((frame (make-frame)))
                             (define-object! param
                                             (make-cell #f #f condition)
                                             (list frame))
                             (cons frame env))
                           env)))
                  (state-set-return-type! saved-return-type)
                  (state-set-call-stack! saved-stack)
                  (state-set-current-exception! condition)
                  (let ((result (execute-body body handler-env)))
                    (state-set-current-exception! saved-exception)
                    result))
                (loop (cdr rest))))))))

(define (register-expanded-block-packages! label decls)
  ;; A package declared inside a labeled block has an expanded name
  ;; (for example DD.P).  Register the label-qualified name for exact lookup
  ;; without allowing arbitrary suffix aliasing between unrelated packages.
  (for-each
   (lambda (decl)
     (when (and (pair? decl)
                (memq (car decl) '(package-instantiation package-rename))
                (symbol? (cadr decl)))
       (let* ((name (cadr decl))
              (frame (find-package-frame name)))
         (when frame
           (register-package-frame!
            (string->symbol
             (string-append (symbol->string label) "." (symbol->string name)))
            frame)))))
   decls))

(define (task-handler-key task)
  (if (task-value? task) (task-value-identity task) task))
(define (task-exception-frames task)
  (hash-table-ref/default *task-exception-handlers* (task-handler-key task) '()))
(define (push-task-exception-frame! task frame)
  (let ((key (task-handler-key task)))
    (hash-table-set! *task-exception-handlers* key
                     (cons frame (hash-table-ref/default
                                  *task-exception-handlers* key '())))))
(define (remove-task-exception-frame! task frame)
  (let* ((key (task-handler-key task))
         (remaining (let loop ((fs (hash-table-ref/default
                                    *task-exception-handlers* key '()))
                               (acc '()))
                      (cond ((null? fs) (reverse acc))
                            ((eq? (car fs) frame) (loop (cdr fs) acc))
                            (else (loop (cdr fs) (cons (car fs) acc)))))))
    (if (null? remaining)
        (hash-table-delete! *task-exception-handlers* key)
        (hash-table-set! *task-exception-handlers* key remaining))))
(define (clear-task-exception-handlers! task)
  (hash-table-delete! *task-exception-handlers* (task-handler-key task)))
(define (dispatch-task-exception! condition)
  (let* ((task *current-task*)
         (frame (and task (car (or (task-exception-frames task) '())))))
    (if (not frame)
        (raise condition)
        (begin
          (remove-task-exception-frame! task frame)
          (let ((escape (list-ref frame 4)))
            (escape (cons 'task-exception-escape condition)))))))
(define (execute-body-in-task body handlers env saved-return-type saved-stack
                              task-root? prelude)
  ;; Explicit task exception frame plus handler.  Task roots isolate unhandled
  ;; Ada exceptions by terminating the task; internal errors and abort control
  ;; signals are never converted into normal completion.  A handler body that
  ;; re-raises (or raises another exception) also unwinds to the task root
  ;; rather than escaping the task's scheduler frame.
  (let* ((unhandled (and task-root? (lambda () 'normal)))
         (dispatch (lambda (condition)
                     (let ((run (lambda ()
                                  (dispatch-exception
                                   condition handlers env
                                   saved-return-type saved-stack unhandled))))
                       (if task-root?
                           (guard
                               (e ((ada-exception-condition? e) 'normal)
                                  ((task-abort-condition? e) 'task-aborted)
                                  (else (raise e)))
                             (run))
                           (run)))))
         (result
          (call/cc
          (lambda (escape)
            (let ((frame (list handlers env saved-return-type
                               saved-stack escape)))
              (push-task-exception-frame! *current-task* frame)
              (let ((result
                     (guard
                         (e ((ada-exception-condition? e)
                             (remove-task-exception-frame!
                              *current-task* frame)
                             (dispatch e))
                            ((and task-root? (task-abort-condition? e))
                             (remove-task-exception-frame!
                              *current-task* frame)
                             'task-aborted)
                            (else
                             (remove-task-exception-frame!
                              *current-task* frame)
                             (raise e)))
                       (prelude)
                       (execute-statements body env))))
                (remove-task-exception-frame! *current-task* frame)
                (cons 'normal result)))))))
    (if (and (pair? result)
             (eq? (car result) 'task-exception-escape))
        (dispatch (cdr result))
        (cdr result))))

(define (execute-body-impl stmts env task-root? prelude)
  (let* ((reversed (reverse stmts))
         (has-handlers?
          (and (pair? reversed)
               (pair? (car reversed))
               (eq? (car (car reversed)) 'exception-handlers))))
    (if has-handlers?
        (let ((body (reverse (cdr reversed)))
              (handlers (cadr (car reversed)))
              (saved-return-type *return-type*)
              (saved-stack *call-stack*))
          (if *current-task*
              (execute-body-in-task body handlers env saved-return-type
                                    saved-stack task-root? prelude)
              (guard (e ((ada-exception-condition? e)
                         (dispatch-exception e handlers env
                                             saved-return-type saved-stack))
                        (else (raise e)))
                (prelude)
                (execute-statements body env))))
        (if (and task-root? *current-task*)
            (execute-body-in-task stmts '() env *return-type* *call-stack* #t
                                  prelude)
            (begin
              (prelude)
              (execute-statements stmts env))))))
(define (execute-body-noop-prelude) #f)
(define (execute-body stmts env . root-arg)
  (execute-body-impl stmts env (and (pair? root-arg) (car root-arg))
                     execute-body-noop-prelude))
(define (execute-body-with-prelude stmts env prelude)
  (execute-body-impl stmts env #f prelude))
(define (ast-has-target-name? expr)
  (cond ((not (pair? expr)) #f)
        ((eq? (car expr) 'target-name) #t)
        (else
         (let loop ((xs expr))
           (cond ((not (pair? xs))
                  (ast-has-target-name? xs))
                 ((ast-has-target-name? (car xs)) #t)
                 (else (loop (cdr xs))))))))
(define (eval-assignment-source type expr env)
  (if (and (array-type? type)
           (aggregate-expression? expr)
           (let ((assocs (cadr expr)))
             (and (any (lambda (assoc)
                         (memq (car assoc) '(named choices)))
                       assocs)
                  (not (any (lambda (assoc)
                              (eq? (car assoc) 'others))
                            assocs)))))
      (call-with-shared-aggregate-choice-cache
       (lambda ()
         (let* ((inferred (inferred-aggregate-array-type type (cadr expr) env))
                (saved-share *share-next-aggregate-cache*))
           (state-set-share-next-aggregate-cache! #t)
           (guard (e (#t
                      (state-set-share-next-aggregate-cache! saved-share)
                      (raise e)))
             (let ((result (eval-aggregate (cadr expr) inferred env)))
               (state-set-share-next-aggregate-cache! saved-share)
               result)))))
      (eval-expr-typed expr env type)))
(define (coerce-array-assignment type value env)
  (if (and (array-type? type) (array-value? value))
      (let* ((target-dims (array-type-dims type))
             (source-dims (array-value-dims value)))
        (cond
          ((not (= (length target-dims) (length source-dims)))
           (raise-constraint! "array assignment rank mismatch"))
          ((any (lambda (d) (dim-unbounded? d))
                target-dims)
           value)
          ((= (length target-dims) 1)
           (let* ((target-dim (car target-dims))
                  (source-dim (car source-dims))
                  (index-type (and (symbol? (car target-dim))
                                   (lookup-type (car target-dim) env))))
             (when (and index-type
                        (not (dim-null-range?
                              (cadr source-dim) (caddr source-dim)))
                        (not (and (bound-in-index-subtype?
                                   (cadr source-dim) index-type)
                                  (bound-in-index-subtype?
                                   (caddr source-dim) index-type))))
               (raise-constraint!
                "array assignment bound outside index subtype"))
             (if (not (= (dim-count target-dim)
                         (dim-count source-dim)))
                 (raise-constraint! "array assignment length mismatch")
                 (make-array-value-dims
                  type target-dims (array-value-elems value)))))
          (else
           (let loop ((ts target-dims) (ss source-dims))
             (cond
               ((null? ts)
                (make-array-value-dims
                 type target-dims (array-value-elems value)))
               ((let* ((td (car ts))
                       (sd (car ss))
                       (it (and (symbol? (car td))
                                (lookup-type (car td) env))))
                  (and it
                       (not (dim-null-range? (cadr sd) (caddr sd)))
                       (not (and (bound-in-index-subtype?
                                  (cadr sd) it)
                                 (bound-in-index-subtype?
                                  (caddr sd) it)))))
                (raise-constraint!
                 "array assignment bound outside index subtype"))
               ((not (= (dim-count (car ts)) (dim-count (car ss))))
                (raise-constraint! "array assignment length mismatch"))
               (else (loop (cdr ts) (cdr ss))))))))
      value))
(define (access-designated-assignment-target? expr env)
  (and (pair? expr)
       (eq? (car expr) 'select)
       (eq? (caddr expr) 'all)
       (let ((base (guard (e (#t #f)) (eval-expr (cadr expr) env))))
         (and (access-value? base) #t))))
(define (check-record-discriminant-assignment! type value target
                                               access-target?)
  (let ((old (location-get target)))
    (when (and (record-value? old) (record-value? value)
               (or access-target?
                   (record-value-constrained? old)))
      (let* ((discs (record-discriminants type))
             (old-type (record-value-type old))
             (discs (if (pair? discs) discs
                        (record-discriminants old-type))))
        (for-each
         (lambda (disc)
           (let* ((name (car disc))
                  (old-entry (assq name (record-value-fields old)))
                  (new-entry (assq name (record-value-fields value))))
             (when (and old-entry new-entry
                        (not (value-equal? (location-get (cdr old-entry))
                                           (location-get (cdr new-entry)))))
               (raise-constraint!
                "cannot change discriminant component by assignment"))))
         discs)))))
(define (effective-assignment-type type value)
  (cond
    ((and (array-type? type)
          (any (lambda (d) (dim-unbounded? d))
               (array-type-dims type))
          (array-value? value)
          (= (length (array-type-dims type))
             (length (array-value-dims value))))
     (let ((dims (array-value-dims value)))
       (make-array-type-dims
        (type-name type)
        (array-index-name type)
        (cadr (car dims)) (caddr (car dims))
        (array-element-type type)
        (array-base-name type)
        dims)))
    ((and (string-type? type)
          (not (string-high type))
          (string? value))
     (make-string-type (type-name type)
                       (string-lower-bound value)
                       (string-upper-bound value)))
    (else type)))
(define (execute-container-iterator-for var iterator reverse? body env)
  (let ((cursors (container-vector-iterator-cursors iterator reverse?))
        (cursor-type (container-vector-iterator-cursor-type iterator))
        (token (container-iterator-begin! iterator)))
    (guard (e (#t (container-iterator-end! token) (raise e)))
      (let ((result
             (let loop ((cs cursors))
               (if (null? cs)
                   'normal
                   (let* ((frame (make-frame))
                          (current (car cs))
                          (location
                           (make-location cursor-type #f
                                          (lambda () current)
                                          (lambda (v) (set! current v)))))
                     (define-object! var location (list frame))
                     (let ((signal (execute-statements body (cons frame env))))
                       (cond
                         ((eq? signal 'normal) (loop (cdr cs)))
                         ((and (pair? signal) (eq? (car signal) 'exit)
                               (or (not (cadr signal)) (eq? (cadr signal) #f)))
                          'normal)
                         (else signal))))))))
        (container-iterator-end! token)
        result))))
(define (execute-statement stmt env)
  (state-set-current-stmt! stmt)
  (case (car stmt)
    ((assign)
     (let* ((rhs-expr (caddr stmt))
            (saved-rhs-hint *assignment-rhs-expr*)
            (target
             (begin
               (state-set-assignment-rhs-expr! rhs-expr)
               (if (and (pair? (cadr stmt)) (eq? (car (cadr stmt)) 'name))
                   (let ((loc (eval-lvalue (cadr stmt) env)))
                     (state-set-assignment-rhs-expr! saved-rhs-hint)
                     loc)
                   (guard (e (#t
                              (state-set-assignment-rhs-expr! saved-rhs-hint)
                              (raise e)))
                     (let ((loc (eval-lvalue (cadr stmt) env)))
                       (state-set-assignment-rhs-expr! saved-rhs-hint)
                       loc)))))
            (nominal-type (location-type target))
            (old-value (location-get target)))
       (if (and (scalar-type? nominal-type)
                (not (assq (type-name nominal-type) *modular-types*))
                (not (controlled-contains? nominal-type)))
           (let* ((type (effective-assignment-type nominal-type old-value))
                  (value
                   (if (ast-has-target-name? rhs-expr)
                       (let ((saved-target *assignment-target-location*))
                         (state-set-assignment-target-location! target)
                         (guard (e (#t
                                    (state-set-assignment-target-location! saved-target)
                                    (raise e)))
                           (let ((result
                                  (eval-assignment-source
                                   type rhs-expr env)))
                             (state-set-assignment-target-location! saved-target)
                             result)))
                       (eval-assignment-source type rhs-expr env))))
             (location-set! target
                            (require-type type value "assignment"))
             'normal)
           (let* ((_ (container-check-assignment-tamper! old-value))
                  (type (effective-assignment-type nominal-type old-value))
                  (value
                   (if (ast-has-target-name? rhs-expr)
                       (let ((saved-target *assignment-target-location*))
                         (state-set-assignment-target-location! target)
                         (guard (e (#t
                                    (state-set-assignment-target-location! saved-target)
                                    (raise e)))
                           (let ((result
                                  (eval-assignment-source
                                   type rhs-expr env)))
                             (state-set-assignment-target-location! saved-target)
                             result)))
                       (eval-assignment-source type rhs-expr env)))
                  (value (let ((entry (and (scalar-type? type)
                                           (assq (type-name type) *modular-types*))))
                           (if (and entry (exact-integer-value? value))
                               (modulo value (cdr entry))
                               value)))
                  (coerced
                   (coerce-value-constrainedness
                    type
                    (container-preserve-assignment!
                     old-value
                     (copy-value
                      (coerce-record-assignment
                       type
                       (coerce-array-assignment
                        type
                        (require-type type value "assignment")
                        env)))))))
             (check-record-discriminant-assignment!
              type coerced target
              (access-designated-assignment-target? (cadr stmt) env))
             (if (controlled-contains? type)
                 (controlled-tree-operation! 'finalize type target env))
             (location-set! target
                            (register-string-bound-for-type! type coerced))
             (when (controlled-contains? type)
               (controlled-tree-operation! 'adjust type target env))
             'normal))))
    ((call-stmt)
     ;; Install a fresh statement-call context.  The first procedure call that
     ;; runs under it claims it; calls nested inside that call (arguments,
     ;; callbacks, defaults) run with no statement context, so only the
     ;; outermost call performs in-out write-back.
     (let ((saved *statement-call*))
       (state-set-statement-call! (cons #f 'statement-call))
       (guard (e (#t (state-set-statement-call! saved) (raise e)))
         (eval-expr (cadr stmt) env)
         (state-set-statement-call! saved)
         'normal)))
    ((if)
     (let loop ((branches (cadr stmt)) (else-body (caddr stmt)))
       (if (null? branches)
           (execute-statements else-body env)
           (let* ((branch (car branches))
                  (condition (eval-condition (car branch) env)))
             (if (not (boolean-value? condition))
                 (ada-internal-error "if condition is not Boolean")
                 (if condition
                     (execute-statements (cadr branch) env)
                     (loop (cdr branches) else-body)))))))
    ((case)
     (let* ((selector-expr (cadr stmt))
            (value (eval-expr selector-expr env))
            (selector-type (case-selector-type selector-expr value env))
            (alternatives (caddr stmt)))
       (let loop ((alts alternatives))
         (if (null? alts)
             (raise-constraint! "case has no matching alternative")
             (let* ((alt (car alts))
                    (choices (car alt))
                    (body (cadr alt)))
               (if (or (and (pair? choices) (eq? (caar choices) 'others-choice))
                       (any (lambda (choice)
                              (and (not (eq? (car choice) 'others-choice))
                                   (case-parsed-choice-matches?
                                    choice value selector-type env)))
                            choices))
                   (execute-statements body env)
                   (loop (cdr alts))))))))
    ((for)
     (let* ((var (cadr stmt))
            (reverse? (caddr stmt))
            (range-spec (cadddr stmt))
            (body (car (cddddr stmt)))
            (range (eval-expr range-spec env))
            (range-type (if (or (scalar-type? range) (enum-type? range))
                            range
                            #f)))
       (if (container-iterator? range)
           (execute-container-iterator-for var range reverse? body env)
       (call-with-values
        (lambda () (range->bounds range))
        (lambda (raw-low raw-high)
          (let* ((low (if reverse? raw-high raw-low))
                 (high (if reverse? raw-low raw-high))
                 (var-type (cond ((enum-value? raw-low)
                                  (enum-value-type raw-low))
                                 ((boolean-value? raw-low)
                                  (lookup-type 'boolean env))
                                 ((char? raw-low)
                                  (lookup-type 'character env))
                                 (else (lookup-type 'integer env))))
                 (frame (make-frame))
                 (cell (make-cell var-type #t low))
                 (valid (<= (discrete-compare raw-low raw-high) 0))
                 (static-values
                  (if range-type
                      (static-predicate-loop-values range-type)
                      #f)))
            (define-object! var
                            (make-location var-type #f
                                           (lambda () (location-get cell))
                                           (lambda (v) (location-set! cell v)))
                            (list frame))
            (if (not valid)
                'normal
                (let ((loop-env (cons frame env)))
                  (if (and (not range-type)
                           (not reverse?)
                           (exact-integer-value? low)
                           (exact-integer-value? high))
                      (let loop ((value low))
                        (if (> value high)
                            'normal
                            (begin
                              (location-set! cell value)
                              (let ((signal
                                     (execute-statements body loop-env)))
                                (cond
                                  ((eq? signal 'normal)
                                   (loop (+ value 1)))
                                  ((and (pair? signal)
                                        (eq? (car signal) 'exit)
                                        (or (not (cadr signal))
                                            (eq? (cadr signal) #f)))
                                   'normal)
                                  (else signal))))))
                      (let ()
                        (define (past-end? value)
                          (if reverse?
                              (<= (discrete-compare value high) 0)
                              (>= (discrete-compare value high) 0)))
                        (define (next-value value)
                          (if reverse?
                              (discrete-prev value)
                              (discrete-next value)))
                        (define (run-one value)
                          (location-set! cell value)
                          (execute-statements body loop-env))
                        (define (run-candidates values)
                          (if (null? values)
                              'normal
                              (let ((signal (run-one (car values))))
                                (cond
                                  ((eq? signal 'normal)
                                   (run-candidates (cdr values)))
                                  ((and (pair? signal)
                                        (eq? (car signal) 'exit)
                                        (or (not (cadr signal))
                                            (eq? (cadr signal) #f)))
                                   'normal)
                                  (else signal)))))
                        (if static-values
                            (run-candidates
                             (if reverse?
                                 (reverse static-values)
                                 static-values))
                            (let loop ((value low))
                              (if (and range-type
                                       (not (value-satisfies-static-predicates?
                                             range-type value)))
                                  (if (past-end? value)
                                      'normal
                                      (loop (next-value value)))
                                  (let ((signal (run-one value)))
                                    (cond
                                      ((eq? signal 'normal)
                                       (if (past-end? value)
                                           'normal
                                           (loop (next-value value))))
                                      ((and (pair? signal)
                                            (eq? (car signal) 'exit)
                                            (or (not (cadr signal))
                                                (eq? (cadr signal) #f)))
                                       'normal)
                                      (else signal))))))))))))))))
    ((for-of)
     (let* ((var (cadr stmt))
            (reverse? (caddr stmt))
            (sequence (eval-expr (cadddr stmt) env))
            (body (car (cddddr stmt))))
       (define (run-indexed n elem-type getter setter)
         (let loop ((i (if reverse? (- n 1) 0)))
           (if (or (and reverse? (< i 0))
                   (and (not reverse?) (>= i n)))
               'normal
               (let* ((frame (make-frame))
                      (location
                       (make-location elem-type #t
                                      (lambda () (getter i))
                                      (lambda (v) (setter i v)))))
                 (define-object! var location (list frame))
                 (let ((signal (execute-statements body
                                                   (cons frame env))))
                   (cond
                     ((eq? signal 'normal)
                      (loop (+ i (if reverse? -1 1))))
                     ((and (pair? signal) (eq? (car signal) 'exit)
                           (or (not (cadr signal))
                               (eq? (cadr signal) #f)))
                      'normal)
                     (else signal)))))))
       (cond
         ((container-vector-value? sequence)
          (let ((token (container-for-of-begin! sequence))
                (locations (container-vector-for-of-locations
                            sequence reverse?)))
            (guard (e (#t (container-for-of-end! token) (raise e)))
              (let ((result
                     (let loop ((rest locations))
                       (if (null? rest)
                           'normal
                           (let* ((frame (make-frame))
                                  (location (car rest)))
                             (define-object! var location (list frame))
                             (let ((signal (execute-statements body
                                                               (cons frame env))))
                               (cond
                                 ((eq? signal 'normal) (loop (cdr rest)))
                                 ((and (pair? signal) (eq? (car signal) 'exit)
                                       (or (not (cadr signal))
                                           (eq? (cadr signal) #f)))
                                  'normal)
                                 (else signal))))))))
                (container-for-of-end! token)
                result))))
         ((array-value? sequence)
          (let* ((elems (array-value-elems sequence))
                 (elem-type (array-element-type (array-value-type sequence)))
                 (offsets (array-canonical-offsets sequence))
                 (ordered (if reverse?
                              (reverse offsets)
                              offsets)))
            (let loop ((rest ordered))
              (if (null? rest)
                  'normal
                  (let* ((index (car rest))
                         (frame (make-frame))
                         (location
                          (make-location elem-type #t
                                         (lambda ()
                                           (vector-ref elems index))
                                         (lambda (v)
                                           (vector-set! elems index v)))))
                    (define-object! var location (list frame))
                    (let ((signal (execute-statements body
                                                      (cons frame env))))
                      (cond
                        ((eq? signal 'normal) (loop (cdr rest)))
                        ((and (pair? signal) (eq? (car signal) 'exit)
                              (or (not (cadr signal))
                                  (eq? (cadr signal) #f)))
                         'normal)
                        (else signal))))))))
         ((string? sequence)
          (let ((n (string-length sequence))
                (char-type (lookup-type 'character env)))
            (run-indexed n char-type
                         (lambda (i) (string-ref sequence i))
                         (lambda (i v) (string-set! sequence i v)))))
         (else
          (ada-internal-error "for .. of requires an array or string")))))
    ((while)
     (let loop ()
       (let ((condition (eval-condition (cadr stmt) env)))
         (if condition
             (let ((signal (execute-statements (caddr stmt) env)))
               (cond ((eq? signal 'normal) (loop))
                     ((and (pair? signal) (eq? (car signal) 'exit)
                           (or (not (cadr signal)) (eq? (cadr signal) #f)))
                      'normal)
                     (else signal)))
             'normal))))
    ((loop)
     (let loop ()
       (let ((signal (execute-statements (cadr stmt) env)))
         (cond ((eq? signal 'normal) (loop))
               ((and (pair? signal) (eq? (car signal) 'exit)
                     (or (not (cadr signal)) (eq? (cadr signal) #f)))
                'normal)
               (else signal)))))
    ((exit)
     (let ((condition (caddr stmt)))
       (if (and condition (not (eval-condition condition env)))
           'normal
           (list 'exit (cadr stmt)))))
    ((extended-return)
     (let* ((name (cadr stmt))
            (type (resolve-type-spec (caddr stmt) env))
            (init (cadddr stmt))
            (body (car (cddddr stmt)))
            (frame (make-frame))
            (env2 (cons frame env))
            (value (if init
                       (eval-expr-typed init env2 type)
                       (default-value type))))
       (define-object! name (make-cell type #t value) env2)
       (activate-tasks-in-frame! frame)
       (let ((signal (execute-body body env2)))
         (cond
           ((eq? signal 'normal)
            (list 'return (location-get (lookup-object name env2))))
           ((and (pair? signal) (eq? (car signal) 'return)
                 (eq? (cadr signal) 'no-value))
            (list 'return (location-get (lookup-object name env2))))
           (else signal)))))
    ((return)
     (if (eq? (cadr stmt) 'no-value)
         (list 'return 'no-value)
         (let* ((return-type *return-type*)
                (value (eval-expr-typed (cadr stmt) env return-type))
                (value (if return-type
                           (require-type return-type value "return statement")
                           value))
                (value
                 (if (and return-type (controlled-contains? return-type))
                     ;; Build and adjust the function result before local
                     ;; blocks/frames are finalized.
                     (let* ((copy (copy-value value))
                            (tmp (make-cell return-type #t copy)))
                       (controlled-tree-operation! 'adjust return-type tmp env)
                       (location-get tmp))
                     value)))
           (list 'return value))))
    ((accept-stmt) (execute-accept-stmt stmt env))
    ((async-select-stmt)
     (execute-statement (cadr stmt) env))
    ((select-stmt) (execute-select-stmt stmt env))
    ((delay-stmt)
     (let ((duration (and (cadr stmt)
                          (eval-expr-typed (cadr stmt) env
                                           (lookup-type 'duration env)))))
       (if *current-task*
           (begin
             (when duration
               (expire-timed-entry-calls! *current-task* duration)
               (calendar-advance-clock! duration))
             (run-deferred-tasks! *current-task*)
             (clear-task-wait! *current-task*)
             (yield-current-task! #t))
           (begin
             (when duration
               (calendar-advance-clock! duration))
             (resume-suspended-tasks!))))
     'normal)
    ((abort-stmt)
     (for-each
      (lambda (expr)
        (abort-task-expression! expr env))
      (cadr stmt))
     'normal)
    ((labeled)
     (let* ((label (cadr stmt))
            (target (caddr stmt)))
       (if (and (pair? target) (eq? (car target) 'block))
           (let ((frame (make-frame))
                 (decls (cadr target))
                 (body (caddr target))
                 (saved-level (current-accessibility-level)))
             (set-accessibility-level! (+ saved-level 1))
             (let ((block-env (cons frame env)))
               (define-object! '$block-label
                               (make-cell #f #f label) block-env)
               (let ((signal
                      (guard (e (#t
                                 (await-tasks-in-frame! frame)
                                 (set-accessibility-level! saved-level)
                                 (finalize-controlled-in-frame! frame)
                                 (raise e)))
                        (let loop ((rest decls))
                          (when (pair? rest)
                            (exec-declarations (list (car rest)) block-env)
                            (mirror-package! label frame block-env)
                            (loop (cdr rest))))
                        (register-expanded-block-packages! label decls)
                        (mirror-package! label frame block-env)
                        (let ((result
                               (execute-body-with-prelude
                                body block-env
                                (lambda ()
                                  (activate-tasks-in-frame! frame)))))
                          (await-tasks-in-frame! frame)
                          (drain-runnable-tasks! frame)
                          result))))
                 (set-accessibility-level! saved-level)
                 (finalize-controlled-in-frame! frame)
                 signal)))
           (let ((signal (execute-statement target env)))
             (if (and (pair? target)
                      (memq (car target) '(for for-of while loop))
                      (pair? signal)
                      (eq? (car signal) 'exit)
                      (eq? (cadr signal) label))
                 'normal
                 signal)))))
    ((goto)
     (list 'goto (cadr stmt)))
    ((null-stmt) 'normal)
    ((pragma-assert)
     (when (eq? *assert-check-policy* 'check)
       (let ((condition (eval-condition (cadr stmt) env)))
         (unless condition
           (let* ((message-expr (and (pair? (cddr stmt)) (caddr stmt)))
                  (message (if message-expr
                               (let ((value (eval-expr message-expr env)))
                                 (if (string? value)
                                     value
                                     "Assertion failed"))
                               "Assertion failed")))
             (raise-assertion! message)))))
     'normal)
    ((raise-stmt)
     (let ((exception (cadr stmt))
           (message (caddr stmt)))
       (cond
         ((not exception)
          (if *current-exception*
              (raise *current-exception*)
              (ada-internal-error "raise without an active exception")))
         (else
          (let ((value (eval-expr exception env))
                (msg (if message (eval-expr message env) #f)))
            (if (not (exception-object? value))
                (ada-internal-error "raise requires an exception"))
            (raise (list 'ada-exception value msg)))))))
    ((block)
     (let ((frame (make-frame))
           (decls (cadr stmt))
           (body (caddr stmt))
           (saved-level (current-accessibility-level)))
       (set-accessibility-level! (+ saved-level 1))
       (let ((block-env (cons frame env)))
         (let ((signal
                (guard (e (#t
                           (await-tasks-in-frame! frame)
                           (set-accessibility-level! saved-level)
                           (finalize-controlled-in-frame! frame)
                           (raise e)))
                  (exec-declarations decls block-env)
                  (let ((result
                         (execute-body-with-prelude
                          body block-env
                          (lambda ()
                            (activate-tasks-in-frame! frame)))))
                    (await-tasks-in-frame! frame)
                    (drain-runnable-tasks! frame)
                    result))))
           (set-accessibility-level! saved-level)
           (finalize-controlled-in-frame! frame)
           signal))))
    (else (ada-internal-error "unknown statement"))))

))
