;;; Task and protected-object declaration elaboration handlers.
(define-library (tr7-ada evaluator-declaration-tasking)
  (export exec-tasking-declaration set-evaluator-declaration-tasking-hooks!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error cadddr caddr cddddr)
          (only (tr7-ada state) *current-task* *protected-bodies* *protected-ceilings* *task-bodies* *task-type-priorities*)
          (only (tr7-ada values) location-get make-cell make-procedure type-name)
          (only (tr7-ada types) make-protected-type make-task-type make-task-value private-type? task-type-discriminants task-type-entries task-type? task-value-done? task-value-set-priority! task-value-type task-value?)
          (only (tr7-ada env) define-object! define-type! lookup-object lookup-type make-frame)
          (only (tr7-ada simple-packages) current-priority)
          (only (tr7-ada runtime-values) interfaces-of register-type-interfaces!)
          (only (tr7-ada hooks) hook-invoke hook-set! make-hook)
          (only (tr7-ada evaluator-types) resolve-task-discriminants resolve-type-spec)
          (only (tr7-ada evaluator-calls) resolve-params)
          (only (tr7-ada evaluator-statements) execute-body)
          (only (tr7-ada evaluator-expressions) defer-task-activation! eval-expr register-task-owner!)
          )
  (begin

(define *make-protected-object-hook* (make-hook "evaluator-declaration-tasking make-protected-object"))
(define (make-protected-object . args) (apply hook-invoke *make-protected-object-hook* args))
(define *preelaborate-protected-components-hook* (make-hook "evaluator-declaration-tasking preelaborate-protected-components"))
(define (preelaborate-protected-components . args) (apply hook-invoke *preelaborate-protected-components-hook* args))
(define *exec-declarations-hook* (make-hook "evaluator-declaration-tasking exec-declarations"))
(define (exec-declarations . args) (apply hook-invoke *exec-declarations-hook* args))

(define (set-evaluator-declaration-tasking-hooks! make-protected-object preelaborate-protected-components exec-declarations)
  (hook-set! *make-protected-object-hook* make-protected-object)
  (hook-set! *preelaborate-protected-components-hook* preelaborate-protected-components)
  (hook-set! *exec-declarations-hook* exec-declarations)
  #t)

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

(define (exec-tasking-declaration decl env)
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
    (else (ada-internal-error "unexpected declaration tag in handler"))))

))
