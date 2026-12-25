;;; Task activation/runtime scheduling, protected operations, entry calls, accept and select statement execution.
(define-library (tr7-ada evaluator-tasking)
  (export abort-task-expression!
          activate-tasks-in-frame!
          activate-tasks-in-value!
          await-tasks-in-frame!
          call-protected-operation
          call-task-entry
          clear-task-wait!
          current-task-for-name
          defer-task-activation!
          drain-runnable-tasks!
          expire-timed-entry-calls!
          execute-accept-stmt
          execute-select-stmt
          finalize-task-frame!
          protected-application-info
          protected-select
          register-task-owner!
          resume-suspended-tasks!
          resume-task-now!
          run-deferred-tasks!
          set-evaluator-tasking-hooks!
          start-task!
          task-activating?
          task-completing?
          task-entry-call-info
          terminate-tasks-in-frame!
          yield-current-task!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error cadddr caddr remove-eq)
          (only (tr7-ada state) *activated-tasks* *activating-tasks* *call-stack* *completed-masters* *pending-abort-tasks* *pending-completion-tasks* *rendezvous-tasks* *current-task* *current-task-entry* *deferred-task-activations* *package-frames* *protected-ceilings* *return-type* *select-entry-call-context* *select-force-delay-tasks* *suspended-tasks* *task-bodies* *task-completing* *task-owner-frames* *task-pending-calls* *task-exception-handlers* *task-return* *task-type-priorities* *task-waits* state-set-activated-tasks! state-set-activating-tasks! state-set-call-stack! state-set-completed-masters! state-set-pending-abort-tasks! state-set-pending-completion-tasks! state-set-rendezvous-tasks! state-set-current-task! state-set-current-task-entry! state-set-deferred-task-activations! state-set-return-type! state-set-select-entry-call-context! state-set-select-force-delay-tasks! state-set-suspended-tasks! state-set-task-completing! state-set-task-owner-frames! state-set-task-pending-calls! state-set-task-return! state-set-task-waits!)
          (only (tr7-ada values) ada-exception-condition? location-type any location-force-set! location-get location-mutable? make-location make-procedure overload-set-procs overload-set? predefined-exception procedure-body procedure-decls procedure-env procedure-name procedure-params procedure-return procedure-value? raise-constraint! raise-program-error! type-name)
          (only (tr7-ada types) access-value? array-value-elems array-value? dereference-access protected-value-frame protected-value-type protected-value? record-type? record-value-fields record-value? task-type-discriminants task-type-entries task-type? task-value-done? task-value-env task-value-frame task-value-pending-exception task-value-priority task-value-resume task-value-set-done! task-value-set-env! task-value-set-frame! task-value-set-pending-exception! task-value-set-resume! task-value-set-waiting! task-value-type task-value-waiting? task-value? scalar-type? scalar-low scalar-high enum-type? enum-base-name scalar-base profile-type-compatible? task-value-identity)
          (only (tr7-ada env) define-object! define-proc! find-package-frame frame-lookup-entry frame-slot lookup-object lookup-proc lookup-type make-frame)
          (only (tr7-ada simple-packages) current-active-priority set-active-priority!)
          (only (tr7-ada runtime-values) compare-values record-descendant-of?)
          (only (tr7-ada controlled) finalize-controlled-in-frame! set-controlled-hooks!)
          (only (tr7-ada tasking) protected-body-operations protected-operation-info task-value-from-value)
          (only (tr7-ada names) dotted-name)
          (only (tr7-ada hooks) hook-invoke hook-set! make-hook)
          (only (tr7-ada evaluator-types) derived-type-parent install-task-discriminants! resolve-type-spec)
          (only (tr7-ada evaluator-calls) bind-arguments! call-closure perform-argument-copy-outs! resolve-params)
          (only (tr7-ada evaluator-statements) clear-task-exception-handlers! eval-condition execute-body execute-statements signal-current-task-abort!)
          (only (tr7-ada packages-time) calendar-advance-clock!)
          (only (tr7-ada evaluator-expression-indexing) eval-positional-values)
          (only (tr7-ada evaluator-overloads) tagged-distance)
          )
  (begin

(define *eval-expr-hook* (make-hook "evaluator-tasking eval-expr"))
(define (eval-expr expr env) (hook-invoke *eval-expr-hook* expr env))
(define *exec-declarations-hook* (make-hook "evaluator-tasking exec-declarations"))
(define (exec-declarations decls env) (hook-invoke *exec-declarations-hook* decls env))

(define (set-evaluator-tasking-hooks! eval-expr exec-declarations)
  (hook-set! *eval-expr-hook* eval-expr)
  (hook-set! *exec-declarations-hook* exec-declarations)
  #t)

;; Task-keyed hash/queue helpers.  Task values use their shared state vector
;; as identity so derived-type views still denote the same underlying task.
(define (task-key task)
  (if (task-value? task) (task-value-identity task) task))
(define (task-list-member? task tasks)
  (and (pair? tasks)
       (any (lambda (entry) (eq? (task-key entry) (task-key task))) tasks)))
(define (task-list-remove task tasks)
  (let loop ((es tasks) (acc '()))
    (cond ((null? es) (reverse acc))
          ((eq? (task-key (car es)) (task-key task))
           (loop (cdr es) acc))
          (else (loop (cdr es) (cons (car es) acc))))))
(define (task-set-contains? table task)
  (hash-table-exists? table (task-key task)))
(define (task-set-add! table task)
  (hash-table-set! table (task-key task) task))
(define (task-set-remove! table task)
  (hash-table-delete! table (task-key task)))
(define (task-map-ref table task default)
  (hash-table-ref/default table (task-key task) default))
(define (task-map-set! table task value)
  (hash-table-set! table (task-key task) value))
(define (task-map-delete! table task)
  (hash-table-delete! table (task-key task)))

(define (make-task-queue)
  (vector 'task-queue '() '() (make-hash-table eq?)))
(define (task-queue? q)
  (and (vector? q)
       (= (vector-length q) 4)
       (eq? (vector-ref q 0) 'task-queue)))
(define (task-queue-push! q task)
  (let ((key (task-key task))
        (set (vector-ref q 3)))
    (unless (hash-table-exists? set key)
      (hash-table-set! set key task)
      (vector-set! q 2 (cons task (vector-ref q 2))))))
(define (task-queue-normalize! q)
  (when (null? (vector-ref q 1))
    (vector-set! q 1 (reverse (vector-ref q 2)))
    (vector-set! q 2 '())))
(define (task-queue-pop! q)
  (task-queue-normalize! q)
  (let ((front (vector-ref q 1)))
    (if (null? front)
        #f
        (let ((task (car front)))
          (vector-set! q 1 (cdr front))
          (hash-table-delete! (vector-ref q 3) (task-key task))
          task))))
(define (task-queue-remove! q task)
  (let ((key (task-key task)))
    (when (hash-table-exists? (vector-ref q 3) key)
      (hash-table-delete! (vector-ref q 3) key)
      (let ((filter (lambda (es)
                      (let loop ((xs es) (acc '()))
                        (cond ((null? xs) (reverse acc))
                              ((eq? (task-key (car xs)) key)
                               (loop (cdr xs) acc))
                              (else (loop (cdr xs) (cons (car xs) acc))))))))
        (vector-set! q 1 (filter (vector-ref q 1)))
        (vector-set! q 2 (filter (vector-ref q 2)))))))
(define (task-queue-contains? q task)
  (hash-table-exists? (vector-ref q 3) (task-key task)))
(define (task-queue-empty? q)
  (and (null? (vector-ref q 1)) (null? (vector-ref q 2))))
(define (task-queue->list q)
  (append (vector-ref q 1) (reverse (vector-ref q 2))))
(define (task-queue-from-list tasks)
  (let ((q (make-task-queue)))
    (for-each (lambda (task) (task-queue-push! q task)) tasks)
    q))
(define (suspended-queue)
  (let ((q *suspended-tasks*))
    (if (task-queue? q)
        q
        (let ((fresh (task-queue-from-list (if (list? q) q '()))))
          (state-set-suspended-tasks! fresh)
          fresh))))

(define (arg-association-expr assoc)
  (if (and (pair? assoc) (eq? (car assoc) 'named))
      (caddr assoc)
      (cadr assoc)))

(define (expression-static-type expr env)
  (cond ((and (pair? expr) (eq? (car expr) 'name))
         (let ((loc (lookup-object (cadr expr) env)))
           (and loc (location-type loc))))
        ((and (pair? expr) (eq? (car expr) 'int)) (lookup-type 'integer env))
        ((and (pair? expr) (eq? (car expr) 'real)) (lookup-type 'float env))
        ((and (pair? expr) (eq? (car expr) 'char)) (lookup-type 'character env))
        ((and (pair? expr) (eq? (car expr) 'attr)
              (pair? (cadr expr)) (eq? (car (cadr expr)) 'name))
         (lookup-type (cadr (cadr expr)) env))
        ((and (pair? expr) (eq? (car expr) 'qualified)
              (pair? (cadr expr)) (eq? (car (cadr expr)) 'name))
         (lookup-type (cadr (cadr expr)) env))
        (else #f)))


(define (accept-profile-matches? stmt args caller-env task-env)
  ;; A call may omit trailing parameters that have defaults.
  (let loop ((params (list-ref stmt 3)) (actuals args))
    (cond ((null? actuals)
           (or (null? params)
               (and (pair? params)
                    (cadddr (car params))
                    (loop (cdr params) actuals))))
          ((null? params) #f)
          (else
           (let* ((param (car params))
                  (mode (cadr param))
                  (formal (guard (e (#t #f))
                            (resolve-type-spec (caddr param) task-env)))
                  (actual (guard (e (#t #f))
                            (expression-static-type
                             (arg-association-expr (car actuals))
                             caller-env))))
             (and (profile-type-compatible? formal actual)
                  (loop (cdr params) (cdr actuals))))))))

(define (accept-profile-tag-matches? stmt env profile)
  ;; PROFILE is (PARAM-TYPES RETURN-TYPE) from the formal subprogram.
  (let ((params (list-ref stmt 3)))
    (and (= (length params) (length (car profile)))
         (let loop ((ps params) (ts (car profile)))
           (cond ((null? ps) #t)
                 ((profile-type-compatible?
                   (guard (e (#t #f))
                     (resolve-type-spec (caddr (car ps)) env))
                   (car ts))
                  (loop (cdr ps) (cdr ts)))
                 (else #f))))))

(define (task-accept-matches? stmt env entry-name call-index ambiguous?)
  (let ((accept-name (list-ref stmt 1))
        (accept-index (list-ref stmt 2))
        (profile (and *current-task-entry*
                      (>= (length *current-task-entry*) 6)
                      (list-ref *current-task-entry* 5))))
    (and (eq? accept-name entry-name)
         (if accept-index
             (let ((value (eval-expr accept-index env)))
               (or (not call-index) (equal? value call-index)))
             (cond
               (profile (accept-profile-tag-matches? stmt env profile))
               ;; Only disambiguate overloads of the same entry name; a
               ;; single accept keeps the historical name/index match.
               (ambiguous?
                (accept-profile-matches?
                 stmt
                 (if *current-task-entry* (caddr *current-task-entry*) '())
                 (if *current-task-entry* (cadddr *current-task-entry*) env)
                 env))
               (else #t))))))
(define (yield-current-task! . waiting-arg)
  (let ((waiting? (and (pair? waiting-arg) (car waiting-arg))))
    (call/cc
     (lambda (k)
       (task-value-set-resume! *current-task* k)
       (task-value-set-waiting! *current-task* (if waiting? #t #f))
       (let ((queue (suspended-queue)))
         (unless (task-queue-contains? queue *current-task*)
           (task-queue-push! queue *current-task*)))
       (*task-return* 'yielded)))))
(define (task-type-name-derives-from? name base-name)
  (cond
    ((eq? name base-name) #t)
    (else
     (let ((parent (derived-type-parent name)))
       (and parent (task-type-name-derives-from? parent base-name))))))
(define (same-task-type-identity? declared type)
  (or (eq? declared type)
      ;; Task discriminant constraints create a specialized task type copy
      ;; that shares the declaration's entries and discriminant descriptors.
      ;; A derived task type also inherits its parent's body and entries.
      (and (task-type? declared) (task-type? type)
           (eq? (type-name declared) (type-name type))
           (eq? (task-type-entries declared) (task-type-entries type))
           (eq? (task-type-discriminants declared)
                (task-type-discriminants type)))
      (and (task-type? declared) (task-type? type)
           (eq? (task-type-entries declared) (task-type-entries type))
           (not (eq? (type-name type) (type-name declared)))
           (task-type-name-derives-from? (type-name type)
                                         (type-name declared)))))
(define (task-body-entry-for-type-instance type name)
  ;; Task body registrations are keyed by simple task name for compatibility,
  ;; but homographic task types in different packages each keep their own
  ;; body entry.  Match the body's elaboration environment type identity so
  ;; each instance resolves the body elaborated with its own type.
  (let ((candidates
         (let loop ((entries *task-bodies*) (acc '()))
           (cond ((null? entries) (reverse acc))
                 ((and (pair? (car entries))
                       (eq? (caar entries) name))
                  (loop (cdr entries) (cons (car entries) acc)))
                 (else (loop (cdr entries) acc))))))
    (let loop ((entries candidates))
      (cond
        ((null? entries)
         (assq name *task-bodies*))
        (else
         (let* ((info (cdar entries))
                (env (and (vector? info)
                          (>= (vector-length info) 3)
                          (vector-ref info 2)))
                (declared (and env
                               (guard (e (#t #f))
                                 (lookup-type name env)))))
           (if (and declared
                    (same-task-type-identity? declared type))
               (car entries)
               (loop (cdr entries)))))))))
(define (task-body-entry-for-type type)
  (let loop ((name (and (pair? type) (type-name type))))
    (cond
      ((not (symbol? name)) #f)
      (else
       (or (task-body-entry-for-type-instance type name)
           (let ((parent (derived-type-parent name)))
             (and parent (loop parent))))))))
(define (register-task-owner! task frame)
  (if (and (task-value? task) frame)
      (begin
        (task-map-set! *task-owner-frames* task (cons task frame))
        #t)
      #f))
(define (task-owned-by-frame? task frame)
  (let ((entry (and (task-value? task)
                    (task-map-ref *task-owner-frames* task #f))))
    (and entry (eq? (cdr entry) frame))))
(define (mark-master-complete! frame)
  (when frame
    (hash-table-set! *completed-masters* frame #t)))
(define (unmark-master-complete! frame)
  (when frame
    (hash-table-delete! *completed-masters* frame)))
(define (master-complete? frame)
  (and frame (hash-table-exists? *completed-masters* frame)))
(define (task-master-frame task)
  (let ((entry (and (task-value? task)
                    (task-map-ref *task-owner-frames* task #f))))
    (and entry (cdr entry))))
(define (task-waiting-open-terminate? task)
  (let ((wait (task-wait-info task)))
    (and (pair? wait)
         (eq? (car wait) 'select)
         (>= (length wait) 4)
         (list-ref wait 3))))
(define (frame-dependent-tasks frame)
  ;; Traverse descendants once, avoiding repeated per-task scans.
  (let loop ((work (frame-owned-tasks frame))
             (seen (make-hash-table eq?))
             (acc '()))
    (cond
      ((null? work) (reverse acc))
      ((hash-table-exists? seen (task-key (car work)))
       (loop (cdr work) seen acc))
      (else
       (let* ((task (car work))
              (child-frame (and (task-value? task)
                                (task-value-frame task)))
              (children (if child-frame
                            (frame-owned-tasks child-frame)
                            '())))
         (hash-table-set! seen (task-key task) #t)
         (loop (append children (cdr work)) seen (cons task acc)))))))
(define (task-dependent-tasks task)
  (let ((frame (and (task-value? task) (task-value-frame task))))
    (if (not frame)
        '()
        (frame-dependent-tasks frame))))
(define (same-master-tasks frame)
  (hash-table-fold
   *task-owner-frames*
   (lambda (key value acc)
     (if (eq? (cdr value) frame)
         (cons (car value) acc)
         acc))
   '()))
(define (task-terminate-ready? task)
  (let ((frame (task-master-frame task)))
    (and frame
         (master-complete? frame)
         (let ((deps (append (task-dependent-tasks task)
                             (same-master-tasks frame))))
           (let loop ((deps deps))
             (cond
               ((null? deps) #t)
               ((or (eq? (task-key (car deps)) (task-key task))
                    (task-value-done? (car deps))
                    (task-waiting-open-terminate? (car deps)))
                (loop (cdr deps)))
               (else #f)))))))
(define (task-completing? task)
  (and task (task-set-contains? *task-completing* task) #t))
(define (mark-task-completing! task)
  (unless (task-set-contains? *task-completing* task)
    (task-set-add! *task-completing* task)))
(define (unmark-task-completing! task)
  (task-set-remove! *task-completing* task))
(define (task-activating? task)
  (and task (task-set-contains? *activating-tasks* task) #t))
(define (defer-task-activation! parent task)
  (let* ((key (task-key parent))
         (tasks (hash-table-ref/default *deferred-task-activations* key '())))
    (unless (task-list-member? task tasks)
      (hash-table-set! *deferred-task-activations* key (cons task tasks)))))
(define (ast-contains-entry-call-alt? tree)
  (cond
    ((not (pair? tree)) #f)
    ((eq? (car tree) 'entry-call-alt) #t)
    (else
     (or (ast-contains-entry-call-alt? (car tree))
         (ast-contains-entry-call-alt? (cdr tree))))))
(define (defer-frame-tasks! parent frame)
  (for-each
   (lambda (entry)
     (let ((value (location-get (cdr entry))))
       (when (and (task-value? value)
                  (let ((type (task-value-type value)))
                    (and (pair? type) (task-type? type)))
                  (not (task-value-done? value))
                  (not (task-set-contains? *activated-tasks* value)))
         (defer-task-activation! parent value))))
   (frame-slot frame 0)))
(define (run-deferred-tasks! parent)
  (let* ((key (task-key parent))
         (tasks (hash-table-ref/default *deferred-task-activations* key #f)))
    (when tasks
      (hash-table-delete! *deferred-task-activations* key)
      (for-each
       (lambda (task)
         (unless (or (task-value-done? task)
                     (task-value-resume task)
                     (task-set-contains? *activated-tasks* task))
           (activate-task! task)))
       (reverse tasks)))))
(define (terminate-tasks-in-frame! frame)
  (for-each
   (lambda (entry)
     (let* ((location (cdr entry))
            (value (location-get location)))
       (when (and (task-value? value)
                  (not (task-value-done? value))
                  (task-owned-by-frame? value frame))
         (let ((wait (task-wait-info value)))
           (when (and (pair? wait)
                      (eq? (car wait) 'select)
                      (>= (length wait) 3)
                      (caddr wait)
                      (task-value-resume value))
             (force-select-delay-task! value)
             (resume-task-now! value)))
         (when (not (task-value-done? value))
           (task-value-set-done! value #t)
           (task-queue-remove! (suspended-queue) value)
           (finalize-task-frame! value)
           (cleanup-task-references! value)))))
   (frame-slot frame 0)))
(define (force-select-delay-task! task)
  (task-set-add! *select-force-delay-tasks* task))
(define (unforce-select-delay-task! task)
  (task-set-remove! *select-force-delay-tasks* task))
(define (cleanup-task-references! task)
  ;; Resolve callers pending on this task and drop all scheduler references to
  ;; it so continuations and task values do not stay reachable.
  (abort-pending-calls-for-task! task)
  (remove-caller-pending-calls! task)
  (task-value-set-resume! task #f)
  (task-value-set-waiting! task #f)
  (task-value-set-pending-exception! task #f)
  (task-queue-remove! (suspended-queue) task)
  (task-map-delete! *task-waits* task)
  (task-set-remove! *activated-tasks* task)
  (task-set-remove! *activating-tasks* task)
  (task-set-remove! *task-completing* task)
  (task-set-remove! *select-force-delay-tasks* task)
  (task-map-delete! *task-owner-frames* task)
  (let* ((key (task-key task))
         (keys (hash-table-keys *deferred-task-activations*)))
    (for-each
     (lambda (parent-key)
       (if (eq? parent-key key)
           (hash-table-delete! *deferred-task-activations* parent-key)
           (let ((remaining
                  (task-list-remove
                   task
                   (hash-table-ref/default *deferred-task-activations*
                                           parent-key '()))))
             (if (null? remaining)
                 (hash-table-delete! *deferred-task-activations* parent-key)
                 (hash-table-set! *deferred-task-activations*
                                  parent-key remaining)))))
     keys))
  (task-set-remove! *rendezvous-tasks* task)
  (task-set-remove! *pending-abort-tasks* task)
  (task-set-remove! *pending-completion-tasks* task))
(define (finalize-task-frame! task)
  (let ((frame (task-value-frame task)))
    (when frame
      ;; Exceptions from task-local finalization are ignored on task
      ;; completion/termination.
      (guard (e (#t #f))
        (finalize-controlled-in-frame! frame)))))
(define (collect-tasks-in-value value acc)
  (cond
    ((task-value? value) (cons value acc))
    ((array-value? value)
     (let ((elems (array-value-elems value)))
       (let loop ((i 0) (acc acc))
         (if (>= i (vector-length elems))
             acc
             (loop (+ i 1)
                   (collect-tasks-in-value (vector-ref elems i) acc))))))
    ((record-value? value)
     (let loop ((fields (record-value-fields value)) (acc acc))
       (if (null? fields)
           acc
           (loop (cdr fields)
                 (collect-tasks-in-value
                  (let ((field (cdr (car fields))))
                    (guard (e (#t field))
                      (location-get field)))
                  acc)))))
    (else acc)))
(define (frame-owned-tasks frame)
  (let ((tasks
         (let loop ((entries (frame-slot frame 0)) (acc '()))
           (if (null? entries)
               acc
               (loop (cdr entries)
                     (collect-tasks-in-value
                      (location-get (cdr (car entries))) acc))))))
    (let loop ((ts tasks) (acc '()))
      (cond
        ((null? ts) (reverse acc))
        ((let ((entry (task-map-ref *task-owner-frames* (car ts) #f)))
           (or (not entry) (eq? (cdr entry) frame)))
         (loop (cdr ts) (cons (car ts) acc)))
        (else (loop (cdr ts) acc))))))
(define (pending-dependent-tasks frame)
  (let loop ((tasks (frame-dependent-tasks frame)) (acc '()))
    (cond ((null? tasks) (reverse acc))
          ((not (task-value-done? (car tasks)))
           (loop (cdr tasks) (cons (car tasks) acc)))
          (else (loop (cdr tasks) acc)))))
(define (await-tasks-in-frame! frame)
  (mark-master-complete! frame)
  (let loop ()
    (let ((pending (pending-dependent-tasks frame)))
      (unless (null? pending)
        (drain-runnable-tasks!)
        (let* ((pending (pending-dependent-tasks frame))
               (ready-terminate
                (let find ((tasks pending))
                  (cond ((null? tasks) #f)
                        ((and (task-waiting-open-terminate? (car tasks))
                              (task-value-resume (car tasks))
                              (task-terminate-ready? (car tasks)))
                         (car tasks))
                        (else (find (cdr tasks))))))
               (delayed
                (let find ((tasks pending))
                  (cond ((null? tasks) #f)
                        ((and (task-value-waiting? (car tasks))
                              (task-value-resume (car tasks))
                              (not (task-wait-info (car tasks))))
                         (car tasks))
                        (else (find (cdr tasks)))))))
          (cond
            (ready-terminate
             (resume-task-now! ready-terminate)
             (loop))
            (delayed
             (resume-task-now! delayed)
             (loop)))))))
  ;; All dependent tasks are done; the frame no longer needs to be retained
  ;; in the completed-master set.
  (unmark-master-complete! frame))
(define (mark-task-abort-pending! task)
  (unless (task-set-contains? *pending-abort-tasks* task)
    (task-set-add! *pending-abort-tasks* task)))
(define (unmark-task-abort-pending! task)
  (task-set-remove! *pending-abort-tasks* task))
(define (enter-rendezvous! task)
  (when (and task (not (task-set-contains? *rendezvous-tasks* task)))
    (task-set-add! *rendezvous-tasks* task)))
(define (leave-rendezvous! task)
  (when task
    (task-set-remove! *rendezvous-tasks* task)))
(define (resolve-pending-aborts!)
  (let loop ()
    (let ((pending
           (let find ((ts (hash-table-values *pending-abort-tasks*)))
             (cond
               ((null? ts) #f)
               ((and (not (task-value-done? (car ts)))
                     (not (task-set-contains? *rendezvous-tasks* (car ts)))
                     (let ((deps (task-dependent-tasks (car ts))))
                       (not (any (lambda (d)
                                   (or (task-set-contains? *rendezvous-tasks* d)
                                       (task-set-contains? *pending-abort-tasks* d)))
                                 deps))))
                (car ts))
               (else (find (cdr ts)))))))
      (when pending
        (abort-task-tree! pending)
        (loop)))))
(define (abort-task-tree! task)
  (when (and task (task-value? task) (not (task-value-done? task)))
    (cond
      ((task-set-contains? *rendezvous-tasks* task)
       (mark-task-abort-pending! task))
      (else
       (remove-caller-pending-calls! task)
       (let ((frame (task-value-frame task)))
         (when frame
           (for-each abort-task-tree! (frame-owned-tasks frame))))
       (if (let ((deps (let ((frame (task-value-frame task)))
                         (if frame (frame-owned-tasks frame) '()))))
             (any (lambda (d)
                    (and (not (task-value-done? d))
                         (task-set-contains? *pending-abort-tasks* d)))
                  deps))
           (mark-task-abort-pending! task)
           (begin
             (clear-task-wait! task)
             (clear-task-exception-handlers! task)
             (task-value-set-done! task #t)
             (task-queue-remove! (suspended-queue) task)
             (finalize-task-frame! task)
             (abort-pending-calls-for-task! task)
             (unmark-task-abort-pending! task)
             (cleanup-task-references! task)
             (resolve-pending-aborts!)
             (resolve-pending-completions!)))))))
(define (abort-task-expression! expr env)
  (let ((task (task-value-from-expression expr env)))
    (when task
      (abort-task-tree! task)
      ;; Aborting the executing task (directly or by aborting an enclosing
      ;; task whose tree includes it) must stop its body immediately.  The
      ;; control signal unwinds through the task root guard so no subsequent
      ;; statement runs.
      (when (and *current-task*
                 (let ((current (task-value-from-value *current-task*)))
                   (and current (task-value-done? current))))
        (signal-current-task-abort!)))))

(define (task-dependents-done? task)
  (let ((frame (task-value-frame task)))
    (let loop ((deps (if frame (frame-owned-tasks frame) '())))
      (cond ((null? deps) #t)
            ((task-value-done? (car deps)) (loop (cdr deps)))
            (else #f)))))
(define (add-pending-completion! task)
  (unless (task-set-contains? *pending-completion-tasks* task)
    (task-set-add! *pending-completion-tasks* task)))
(define (remove-pending-completion! task)
  (task-set-remove! *pending-completion-tasks* task))
(define (resolve-pending-completions!)
  (let loop ()
    (let ((ready
           (let find ((ts (hash-table-values *pending-completion-tasks*)))
             (cond ((null? ts) #f)
                   ((and (not (task-value-done? (car ts)))
                         (task-dependents-done? (car ts)))
                    (car ts))
                   (else (find (cdr ts)))))))
      (when ready
        (remove-pending-completion! ready)
        (let ((frame (task-value-frame ready)))
          (when frame
            (terminate-tasks-in-frame! frame)
            (finalize-task-frame! ready)))
        (clear-task-exception-handlers! ready)
        (task-value-set-done! ready #t)
        (cleanup-task-references! ready)
        (resolve-pending-aborts!)
        (loop)))))
(define (complete-task! task)
  (mark-task-completing! task)
  (run-deferred-tasks! task)
  (let ((frame (task-value-frame task)))
    (when frame
      (await-tasks-in-frame! frame)
      (if (task-dependents-done? task)
          (begin
            (terminate-tasks-in-frame! frame)
            (finalize-task-frame! task))
          (add-pending-completion! task))))
  (unmark-task-completing! task)
  (if (task-set-contains? *pending-completion-tasks* task)
      (if (task-dependents-done? task)
          (begin
            (remove-pending-completion! task)
            (let ((frame (task-value-frame task)))
              (when frame
                (terminate-tasks-in-frame! frame)
                (finalize-task-frame! task)))
            (clear-task-exception-handlers! task)
            (task-value-set-done! task #t)
            (cleanup-task-references! task)
            (resolve-pending-aborts!)
            (resolve-pending-completions!))
          #t)
      (begin
        (clear-task-exception-handlers! task)
        (task-value-set-done! task #t)
        (cleanup-task-references! task)
        (resolve-pending-completions!))))
(define (collect-rename-targets tree acc)
  (cond ((not (pair? tree)) acc)
        ((and (symbol? (car tree))
              (eq? (car tree) 'subprogram-rename)
              (>= (length tree) 6))
         (collect-rename-targets (cdr tree) (cons (list-ref tree 5) acc)))
        (else
         (collect-rename-targets
          (cdr tree)
          (collect-rename-targets (car tree) acc)))))

(define (install-task-entry-procedures! type decls body frame env)
  ;; Inside a task body an entry name is a callable subprogram when it is
  ;; renamed (PROCEDURE E1 RENAMES E;).  Bind only the renamed entries so a
  ;; plain entry call keeps its normal task-entry resolution.
  (let ((targets (collect-rename-targets (cons decls body) '()))
        (entries (task-type-entries type)))
    (for-each
     (lambda (entry)
       (when (and (pair? entry)
                  (eq? (car entry) 'entry-decl)
                  (symbol? (cadr entry))
                  (memq (cadr entry) targets))
         (let* ((name (cadr entry))
                (family (caddr entry))
                (params (resolve-params (cadddr entry) env))
                (params (if family
                            (cons (list 'index 'in
                                        (lookup-type 'integer env) #f)
                                  params)
                            params))
                (proc (make-procedure
                       name params #f '()
                       (list 'rename
                             (list 'task-entry-rename-current name
                                   (and family #t)))
                       env)))
           (define-proc! name proc (list frame)))))
     (if (list? entries) entries '()))))

(define (start-task! task)
  (if (or (task-value-done? task) (task-value-resume task))
      task
      (let* ((type (task-value-type task))
             (body-entry (task-body-entry-for-type type))
             (body-info (and body-entry (cdr body-entry)))
             (decls (and body-info (vector-ref body-info 0)))
             (body (and body-info (vector-ref body-info 1)))
             (saved-task *current-task*)
             (saved-entry *current-task-entry*)
             (saved-return *task-return*)
             (parent-active (current-active-priority))
             (task-base (task-value-priority task))
             (activation-active (if (> task-base parent-active)
                                    task-base parent-active))
             (saved-active (current-active-priority))
             (activation-pending? #t)
             (started? #f))
        (if (not body)
            (raise-program-error!
             "task activated before its body is elaborated"))
        (let ((result
               (guard
                   (e ((ada-exception-condition? e)
                       (set-active-priority! #f)
                       (state-set-current-task! saved-task)
                       (state-set-current-task-entry! saved-entry)
                       (state-set-task-return! saved-return)
                       (let ((frame (task-value-frame task)))
                         (when frame
                           (terminate-tasks-in-frame! frame)
                           (finalize-task-frame! task)))
                       (clear-task-exception-handlers! task)
                       (task-value-set-done! task #t)
                       (cleanup-task-references! task)
                       (set-active-priority! saved-active)
                       (raise
                        (list 'ada-exception
                              (predefined-exception 'tasking_error)
                              "exception during task activation")))
                      (else
                       (set-active-priority! saved-active)
                       (state-set-current-task! saved-task)
                       (state-set-current-task-entry! saved-entry)
                       (state-set-task-return! saved-return)
                       (raise e)))
                 (let loop ()
                   (let ((step-result
                          (call/cc
                           (lambda (caller)
                             (state-set-task-return! caller)
                             (state-set-current-task! task)
                             (state-set-current-task-entry! (list #f #f '() #f))
                             (if (not started?)
                                 (begin
                                   (set! started? #t)
                                   (let* ((frame (make-frame))
                                          (task-env (cons frame
                                                          (vector-ref body-info 2))))
                                     (task-value-set-frame! task frame)
                                     (task-value-set-env! task task-env)
                                     (install-task-discriminants! type frame)
                                     (install-task-entry-procedures!
                                      type decls body frame task-env)
                                     (dynamic-wind
                                      (lambda ()
                                        (set-active-priority! activation-active)
                                        (task-set-add! *activating-tasks* task))
                                      (lambda ()
                                        (exec-declarations decls task-env))
                                      (lambda ()
                                        (task-set-remove! *activating-tasks* task)))
                                     (when (ast-contains-entry-call-alt? body)
                                       (defer-frame-tasks! task frame))
                                     ;; Activation is complete once the
                                     ;; declarative part has been elaborated;
                                     ;; statements may suspend the new task.
                                     (set! activation-pending? #f)
                                     (unless (ast-contains-entry-call-alt? body)
                                       (activate-tasks-in-frame! frame)
                                       (run-deferred-tasks! task))
                                     (when (assq (type-name type)
                                                 *task-type-priorities*)
                                       (activate-tasks-in-frame! frame))
                                     (set-active-priority! #f)
                                     (let ((signal (execute-body body task-env #t)))
                                       (when (or (eq? signal 'normal)
                                                 (eq? signal 'task-terminate))
                                         (complete-task! task))
                                       (*task-return* 'done))))
                                 (let ((resume (task-value-resume task)))
                                   (task-value-set-resume! task #f)
                                   (task-value-set-waiting! task #f)
                                   (resume 'resume)))))))
                     (if (and (eq? step-result 'yielded)
                              activation-pending?)
                         (loop)
                         step-result))))))
          (when (and (eq? result 'yielded)
                     (not (task-value-done? task))
                     (ast-contains-entry-call-alt? body))
            (run-deferred-tasks! task))
          (set-active-priority! saved-active)
          (state-set-current-task! saved-task)
          (state-set-current-task-entry! saved-entry)
          (state-set-task-return! saved-return)
          result))))
(define (resume-suspended-tasks! . exclude)
  (let* ((queue (suspended-queue))
         (tasks (task-queue->list queue))
         (new-queue (make-task-queue))
         (excluded '())
         (saved-task *current-task*)
         (saved-entry *current-task-entry*)
         (saved-return *task-return*))
    (state-set-suspended-tasks! new-queue)
    (for-each
     (lambda (task)
       (if (task-list-member? task exclude)
           (set! excluded (cons task excluded))
           (let ((resume (task-value-resume task)))
             (when (and resume (not (task-value-done? task)))
               (task-value-set-resume! task #f)
               (task-value-set-waiting! task #f)
               (state-set-current-task! task)
               (state-set-current-task-entry! (list #f #f '() #f))
               (call/cc
                (lambda (caller)
                  (state-set-task-return! caller)
                  (resume 'resume)))))))
     tasks)
    (for-each (lambda (task) (task-queue-push! new-queue task))
              (reverse excluded))
    (state-set-current-task! saved-task)
    (state-set-current-task-entry! saved-entry)
    (state-set-task-return! saved-return)))
(define (resume-task-now! task)
  (task-queue-remove! (suspended-queue) task)
  (let ((resume (task-value-resume task))
        (saved-task *current-task*)
        (saved-return *task-return*)
        (saved-entry *current-task-entry*))
    (when (and resume (not (task-value-done? task)))
      (task-value-set-resume! task #f)
      (task-value-set-waiting! task #f)
      (state-set-current-task! task)
      (state-set-current-task-entry! (list #f #f '() #f))
      (call/cc
       (lambda (caller)
         (state-set-task-return! caller)
         (resume 'resume)))
      (state-set-current-task! saved-task)
      (state-set-task-return! saved-return)
      (state-set-current-task-entry! saved-entry))))
(define (task-runnable? task)
  (and (not (task-value-done? task))
       (not (task-value-waiting? task))
       (task-value-resume task)))
(define (resume-task-continuation! task)
  (let ((resume (task-value-resume task))
        (saved-task *current-task*)
        (saved-return *task-return*)
        (saved-entry *current-task-entry*))
    (task-value-set-resume! task #f)
    (task-value-set-waiting! task #f)
    (state-set-current-task! task)
    (state-set-current-task-entry! (list #f #f '() #f))
    (call/cc
     (lambda (caller)
       (state-set-task-return! caller)
       (resume 'resume)))
    (state-set-current-task! saved-task)
    (state-set-task-return! saved-return)
    (state-set-current-task-entry! saved-entry)))
(define (drain-runnable-tasks! . frame-arg)
  (let ((owner-frame (and (pair? frame-arg) (car frame-arg))))
    (define (owned? task)
      (or (not owner-frame)
          (task-owned-by-frame? task owner-frame)))
    (let loop ()
      (let* ((initial (task-queue->list (suspended-queue)))
             (pending (make-task-queue)))
        (state-set-suspended-tasks! (make-task-queue))
        (for-each (lambda (task) (task-queue-push! pending task)) initial)
        (let process ((parked '()))
          (let ((task (task-queue-pop! pending)))
            (cond
              ((not task)
               (state-set-suspended-tasks!
                (task-queue-from-list (reverse parked)))
               (let ((delayed
                      (let find ((tasks (reverse parked)))
                        (cond
                          ((null? tasks) #f)
                          ((let* ((t (car tasks))
                                  (wait (task-wait-info t)))
                             (and (not (task-value-done? t))
                                  (not (eq? (task-key t) (task-key *current-task*)))
                                  (not (task-set-contains? *select-force-delay-tasks* t))
                                  (task-value-resume t)
                                  (owned? t)
                                  (pair? wait)
                                  (eq? (car wait) 'select)
                                  (>= (length wait) 3)
                                  (caddr wait)))
                           (car tasks))
                          (else (find (cdr tasks)))))))
                 (when delayed
                   (force-select-delay-task! delayed)
                   (resume-task-now! delayed)
                   (loop))))
              ((task-value-done? task)
               (process parked))
              ((and (owned? task) (task-runnable? task))
               (resume-task-continuation! task)
               (let* ((new-queue (suspended-queue))
                      (newly (task-queue->list new-queue)))
                 (state-set-suspended-tasks! (make-task-queue))
                 (for-each (lambda (t) (task-queue-push! pending t)) newly)
                 (process parked)))
              (else
               (process (cons task parked))))))))))

(define (make-protected-method-frame obj)
  (let* ((type (protected-value-type obj))
         (key (type-name type))
         (components (protected-value-frame obj))
         (frame (make-frame))
         (ops (or (protected-body-operations key) '())))
    (for-each
     (lambda (info)
       (let* ((proc (cadr info))
              (env (cons frame
                         (cons components (procedure-env proc)))))
         (define-proc! (car info)
                       (make-procedure (procedure-name proc)
                                       (procedure-params proc)
                                       (procedure-return proc)
                                       (procedure-decls proc)
                                       (procedure-body proc)
                                       env)
                       (list frame))))
     ops)
    frame))
(define (call-protected-operation obj op-name arg-asts caller-env)
  (let* ((type (protected-value-type obj))
         (key (type-name type))
         (ceiling-entry (assq key *protected-ceilings*))
         (_ (when (and ceiling-entry
                       (> (current-active-priority) (cdr ceiling-entry)))
              (raise-program-error!
               "protected operation ceiling priority exceeded")))
         (info (protected-operation-info key op-name)))
    (if (not info)
        (ada-internal-error
         (string-append "unknown protected operation "
                        (symbol->string op-name))))
    (let* ((proc (cadr info))
           (condition (caddr info))
           (components (protected-value-frame obj))
           (methods (make-protected-method-frame obj))
           (env (cons methods
                      (cons components (procedure-env proc))))
           (target (make-procedure (procedure-name proc)
                                   (procedure-params proc)
                                   (procedure-return proc)
                                   (procedure-decls proc)
                                   (procedure-body proc)
                                   env)))
      (let loop ()
        (if (or (not condition) (eval-expr condition env))
            (call-closure target arg-asts caller-env)
            (if *current-task*
                (begin (yield-current-task! #t) (loop))
                (raise-program-error!
                 (string-append "protected entry barrier closed for "
                                (symbol->string op-name)))))))))
(define (protected-select base name env)
  (if (protected-operation-info (type-name (protected-value-type base))
                                name)
      (call-protected-operation base name '() env)
      (ada-internal-error
       (string-append "no protected operation "
                      (symbol->string name)))))
(define (package-qualified-select? base-expr)
  (and (pair? base-expr)
       (eq? (car base-expr) 'select)
       (let ((prefix (dotted-name (cadr base-expr))))
         (and (symbol? prefix) (find-package-frame prefix) #t))))
(define (protected-application-info base-expr env)
  (and (pair? base-expr)
       (eq? (car base-expr) 'select)
       (not (package-qualified-select? base-expr))
       (let ((value (guard (e (#t #f))
                      (eval-expr (cadr base-expr) env))))
         (let ((value (if (access-value? value)
                          (dereference-access value)
                          value)))
           (and (protected-value? value)
                (list value (caddr base-expr)))))))
(define (entry-family-range family env)
  (cond
    ((not family) #f)
    ((and (pair? family) (eq? (car family) 'range))
     (cons (eval-expr (cadr family) env)
           (eval-expr (caddr family) env)))
    ((and (pair? family) (eq? (car family) 'typed-range))
     (cons (eval-expr (caddr family) env)
           (eval-expr (cadddr family) env)))
    (else
     (let ((type (if (and (pair? family)
                          (eq? (car family) 'name))
                     (guard (e (#t #f)) (lookup-type (cadr family) env))
                     (guard (e (#t #f)) (resolve-type-spec family env)))))
       (if (and (scalar-type? type) (scalar-low type) (scalar-high type))
           (cons (scalar-low type) (scalar-high type))
           #f)))))

(define (check-entry-family-value type entry-name index env)
  (let* ((entry (task-entry-declaration type entry-name))
         (family (and entry (caddr entry)))
         (bounds (and family (entry-family-range family env))))
    (when bounds
      (let ((low (car bounds))
            (high (cdr bounds)))
        (when (or (compare-values index low <)
                  (compare-values index high >))
          (raise-constraint!
           "entry family index is out of range"))))))

(define (check-task-entry-family-bounds type entry-name index env)
  (check-entry-family-value type entry-name index env))
(define (entry-declarations-named type name)
  (let loop ((entries (let ((e (task-type-entries type)))
                        (if (list? e) e '())))
             (acc '()))
    (cond
      ((null? entries) (reverse acc))
      ((and (pair? (car entries))
            (eq? (car (car entries)) 'entry-decl)
            (eq? (cadr (car entries)) name))
       (loop (cdr entries) (cons (car entries) acc)))
      (else (loop (cdr entries) acc)))))

(define (entry-decl-profile-matches? entry profile formal-env)
  (and profile
       (pair? profile)
       (list? (car profile))
       (let ((raw-params (if (and entry (>= (length entry) 4))
                             (list-ref entry 3)
                             '())))
         (and (= (length raw-params) (length (car profile)))
              (let ((params (guard (e (#t #f))
                             (resolve-params raw-params formal-env))))
                (and params
                     (let loop ((ps params) (ts (car profile)))
                       (cond
                         ((null? ps) (null? ts))
                         ((null? ts) #f)
                         ((or (profile-type-compatible? (caddr (car ps))
                                                         (car ts))
                              (profile-type-compatible? (car ts)
                                                         (caddr (car ps))))
                          (loop (cdr ps) (cdr ts)))
                         (else #f)))))))))
(define (prepare-task-entry-call task entry-name index args caller-env . profile-arg)
  ;; Resolve the entry profile and bind/check actual parameters once in the
  ;; caller's context before any rendezvous or task switch.  Default-expression
  ;; evaluation, subtype checks and Constraint_Error propagation stay on the
  ;; calling task; the accept side binds from the prepared formals.
  (let* ((type (task-value-type task))
         (candidates (entry-declarations-named type entry-name))
         (first-entry (and (pair? candidates) (car candidates)))
         (family (and first-entry (caddr first-entry)))
         (profile (and (pair? profile-arg) (car profile-arg)))
         (args-exclude-index?
          (and (pair? profile-arg) (pair? (cdr profile-arg))
               (cadr profile-arg)))
         (drop-first?
          (and family (not index) (not args-exclude-index?)
               (pair? args)))
         (param-args (if drop-first? (cdr args) args))
         (body-entry (task-body-entry-for-type type))
         (body-info (and body-entry (cdr body-entry)))
         (formal-env (or (task-value-env task)
                         (if (and body-info (>= (vector-length body-info) 3))
                             (vector-ref body-info 2)
                             caller-env)))
         (entry
          (or (and profile
                   (let loop ((cs candidates))
                     (and (pair? cs)
                          (if (entry-decl-profile-matches?
                               (car cs) profile formal-env)
                              (car cs)
                              (loop (cdr cs))))))
              (let loop ((cs candidates))
                (and (pair? cs)
                     (if (accept-profile-matches?
                          (list 'entry-decl entry-name family
                                (if (>= (length (car cs)) 4)
                                    (list-ref (car cs) 3)
                                    '()))
                          param-args caller-env formal-env)
                         (car cs)
                         (loop (cdr cs)))))
              first-entry))
         (raw-params (if (and entry (>= (length entry) 4))
                         (list-ref entry 3)
                         '()))
         (params (resolve-params raw-params formal-env))
         (effective-index
          (if drop-first?
              (let ((first-arg (car args)))
                (eval-expr
                 (if (and (pair? first-arg) (eq? (car first-arg) 'named))
                     (caddr first-arg)
                     (cadr first-arg))
                 caller-env))
              index))
         (effective-profile
          (or profile
              (list (map (lambda (p) (caddr p)) params) #f)))
         (prep-frame (make-frame))
         (prep-proc (make-procedure entry-name params #f '() '() formal-env))
         (copy-outs (bind-arguments! prep-proc param-args caller-env prep-frame))
         (forward-args
          (map (lambda (p) (list 'pos (list 'name (car p)))) params)))
    (vector task entry-name effective-index effective-profile
            forward-args (cons prep-frame caller-env) copy-outs
            (or args-exclude-index? drop-first?))))
(define (prepared-entry-task prepared) (vector-ref prepared 0))
(define (prepared-entry-name prepared) (vector-ref prepared 1))
(define (prepared-entry-index prepared) (vector-ref prepared 2))
(define (prepared-entry-profile prepared) (vector-ref prepared 3))
(define (prepared-entry-args prepared) (vector-ref prepared 4))
(define (prepared-entry-env prepared) (vector-ref prepared 5))
(define (prepared-entry-copy-outs prepared) (vector-ref prepared 6))
(define (prepared-entry-exclude-index? prepared) (vector-ref prepared 7))
(define (perform-prepared-entry-copy-outs! prepared)
  (perform-argument-copy-outs! (prepared-entry-copy-outs prepared)))
(define (invoke-prepared-task-entry! prepared)
  (let ((result
         (call-task-entry-core
          (prepared-entry-task prepared)
          (prepared-entry-name prepared)
          (prepared-entry-index prepared)
          (prepared-entry-args prepared)
          (prepared-entry-env prepared)
          (prepared-entry-profile prepared)
          (prepared-entry-exclude-index? prepared))))
    (perform-prepared-entry-copy-outs! prepared)
    result))
(define (call-task-entry task entry-name index args caller-env . profile-arg)
  (invoke-prepared-task-entry!
   (apply prepare-task-entry-call
          task entry-name index args caller-env profile-arg)))
(define (environment-wait-until-entry! task entry-name index)
  (let loop ()
    (cond
      ((or (task-value-done? task) (task-completing? task))
       (raise (list 'ada-exception
                    (predefined-exception 'tasking_error)
                    "entry call on terminated task")))
      ((task-waiting-for-entry? task entry-name index)
       #t)
      ((task-runnable? task)
       (resume-task-now! task)
       (loop))
      ((and (task-queue-empty? (suspended-queue))
            (not (task-value-resume task)))
       (raise (list 'ada-exception
                    (predefined-exception 'tasking_error)
                    "entry call cannot be accepted")))
      (else
       (if (fire-one-timed-pending-call!)
           (loop)
           (begin
             (resume-suspended-tasks! task)
             (loop)))))))
(define (call-task-entry-core task entry-name index args caller-env . profile-arg)
  (let* ((type (task-value-type task))
         (body-entry (task-body-entry-for-type type))
         (body-info (and body-entry (cdr body-entry)))
         (decls (and body-info (vector-ref body-info 0)))
         (body (and body-info (vector-ref body-info 1))))
    (if (not body)
        (raise (list 'ada-exception
                     (predefined-exception 'tasking_error)
                     "entry call on task before activation")))
    (when index
      (check-task-entry-family-bounds type entry-name index caller-env))
    (if (or (task-value-done? task) (task-completing? task))
        (raise (list 'ada-exception
                     (predefined-exception 'tasking_error)
                     "entry call on terminated task")))
    ;; The environment task can block on an entry call; drive other tasks
    ;; until the target reaches a matching accept.
    (when (and (not *current-task*)
               (task-value-waiting? task)
               (task-wait-info task)
               (not (task-waiting-for-entry? task entry-name index)))
      (environment-wait-until-entry! task entry-name index))
    (task-queue-remove! (suspended-queue) task)
    (let ((saved-task *current-task*)
          (saved-entry *current-task-entry*)
          (saved-return *task-return*)
          (profile (and (pair? profile-arg) (car profile-arg)))
          (args-exclude-index?
           (and (pair? profile-arg) (pair? (cdr profile-arg))
                (cadr profile-arg)))
          (caller-priority (current-active-priority)))
      (if (or (and (task-value-frame task)
                   (not (task-value-resume task)))
              (and saved-task
                   (or (not (task-set-contains? *activated-tasks* task))
                       (task-has-matching-pending-call?
                        task entry-name index))))
          (begin
            (when (not saved-task)
              (ada-internal-error "entry call to busy task with no caller task"))
            (let ((outcome
                   (call/cc
                    (lambda (resume-call)
                      (add-pending-call!
                       task
                       (list entry-name index args caller-env resume-call
                             saved-task saved-entry saved-return
                             caller-priority profile))
                      (state-set-current-task! saved-task)
                      (state-set-current-task-entry! saved-entry)
                      (state-set-task-return! saved-return)
                      (*task-return* 'blocked)))))
              (cond
                ((eq? outcome 'aborted)
                 (raise (list 'ada-exception
                              (predefined-exception 'tasking_error)
                              "entry call on aborted task")))
                ((ada-exception-condition? outcome) (raise outcome))
                (else 'normal))))
          (let* ((direct-token (vector 'entry-call #f #f))
                 (result
                 (begin
                   (enter-rendezvous! saved-task)
                   (call/cc
                  (lambda (caller)
                    (state-set-task-return! caller)
                    (state-set-current-task! task)
                    (state-set-current-task-entry!
                     (list entry-name index args caller-env
                           caller-priority profile args-exclude-index?
                           direct-token))
                    (let ((resume (task-value-resume task)))
                      (task-value-set-waiting! task #f)
                      (if resume
                          (begin
                            (task-value-set-resume! task #f)
                            (resume 'resume))
                          (let* ((frame (make-frame))
                                 (task-env (cons frame (vector-ref body-info 2))))
                            (task-value-set-frame! task frame)
                            (task-value-set-env! task task-env)
                            (install-task-discriminants! type frame)
                            (exec-declarations decls task-env)
                            (let ((signal (execute-body body task-env #t)))
                              (if (not (or (eq? signal 'normal)
                                           (eq? signal 'task-terminate)
                                           (eq? signal 'task-aborted)
                                           (and (pair? signal)
                                                (eq? (car signal) 'return)
                                                (eq? (cadr signal) 'no-value))))
                                  (ada-internal-error
                                   "invalid control signal in task body"))
                              (unless (eq? signal 'task-aborted)
                                (complete-task! task))
                              (*task-return* 'done))))))))))
            (when (and (vector-ref direct-token 2)
                       (not (vector-ref direct-token 1))
                       (or (not (task-wait-info task))
                           (and (not saved-task)
                                (task-has-pending-call? task))))
              (let loop ()
                (cond
                  ((vector-ref direct-token 1) #t)
                  ((or (task-value-done? task)
                       (task-completing? task))
                   #t)
                  ((task-queue-empty? (suspended-queue)) #t)
                  (else
                   (resume-suspended-tasks!)
                   (drain-runnable-tasks!)
                   (loop)))))
            (leave-rendezvous! saved-task)
            (let ((outcome (vector-ref direct-token 1)))
              (if outcome
                  (begin
                    (state-set-current-task! saved-task)
                    (state-set-current-task-entry! saved-entry)
                    (state-set-task-return! saved-return)
                    (cond
                      ((and saved-task
                            (task-set-contains? *pending-abort-tasks* saved-task))
                       (abort-task-tree! saved-task)
                       (*task-return* 'done))
                      ((eq? outcome 'ok) 'normal)
                      (else (raise outcome))))
              (let ((pending-exception (task-value-pending-exception task)))
              (if pending-exception
                  (begin
                    (state-set-current-task! saved-task)
                    (state-set-current-task-entry! saved-entry)
                    (state-set-task-return! saved-return)
                    (raise pending-exception))
                  (begin
            (when (or (task-value-done? task) (task-completing? task))
              (raise (list 'ada-exception
                           (predefined-exception 'tasking_error)
                           "entry call on terminated task")))
            (cond
             ((and saved-task
                   (or (task-value-waiting? task)
                       (task-wait-info task)))
              (let ((outcome
                     (call/cc
                      (lambda (resume-call)
                        (add-pending-call!
                         task
                         (list entry-name index args caller-env resume-call
                               saved-task saved-entry saved-return
                               caller-priority profile))
                        (state-set-current-task! saved-task)
                        (state-set-current-task-entry! saved-entry)
                        (state-set-task-return! saved-return)
                        (*task-return* 'blocked)))))
                (cond
                  ((eq? outcome 'aborted)
                   (raise (list 'ada-exception
                                (predefined-exception 'tasking_error)
                                "entry call on aborted task")))
                  ((ada-exception-condition? outcome) (raise outcome))
                  (else 'normal))))
             ((and (task-value-waiting? task)
                   (task-wait-info task))
              (if saved-task
                  (ada-internal-error
                   "entry call blocked while no caller task is active")
                  (begin
                    (environment-wait-until-entry! task entry-name index)
                    (call-task-entry-core
                     task entry-name index args caller-env
                     profile args-exclude-index?))))
             (else
              (resume-suspended-tasks! task)
              (state-set-current-task! saved-task)
              (state-set-current-task-entry! saved-entry)
              (state-set-task-return! saved-return)
              (cond
                ((and saved-task
                      (task-set-contains? *pending-abort-tasks* saved-task))
                 (abort-task-tree! saved-task)
                 (*task-return* 'done))
                ((and (not saved-task)
                      (not (or (task-value-done? task)
                               (task-completing? task)))
                      (task-value-resume task))
                 ;; The environment caller stays blocked until the target
                 ;; accepts; if the target yielded before reaching its
                 ;; matching accept (for example after another rendezvous's
                 ;; trailing statements), drive it again.
                 (call-task-entry-core task entry-name index args caller-env
                                       profile args-exclude-index?))
                (else result))))))))))))))
(define (task-wait-info task)
  (task-map-ref *task-waits* task #f))
(define (clear-task-wait! task)
  (task-map-delete! *task-waits* task))
(define (set-task-wait! task info)
  (task-map-set! *task-waits* task info))
(define (pending-queue-ref task)
  (task-map-ref *task-pending-calls* task #f))
(define (pending-queue-empty? queue)
  (or (not queue)
      (and (null? (car queue)) (null? (cdr queue)))))
(define (pending-queue->list queue)
  (if queue
      (append (car queue) (reverse (cdr queue)))
      '()))
(define (set-pending-queue! task records)
  (if (null? records)
      (task-map-delete! *task-pending-calls* task)
      (task-map-set! *task-pending-calls* task (cons records '()))))
(define (remove-pending-call-entry! task)
  (task-map-delete! *task-pending-calls* task))
(define (add-pending-call! task record)
  (let ((queue (or (pending-queue-ref task) (cons '() '()))))
    (task-map-set!
     *task-pending-calls* task
     (cons (car queue) (cons record (cdr queue))))))
(define (pending-call-matches? pending name index env)
  (let ((pname (car pending))
        (pidx (cadr pending)))
    (and (eq? pname name)
         (if index
             (let ((value (eval-expr index env)))
               (or (not pidx) (equal? value pidx)))
             #t))))
(define (pending-call-matches-accept? pending stmt env)
  (let ((profile (and (>= (length pending) 10)
                      (list-ref pending 9))))
    (and (pending-call-matches? pending (list-ref stmt 1) (list-ref stmt 2) env)
         (or (not profile)
             (accept-profile-tag-matches? stmt env profile)))))
(define (take-pending-call task name index env . stmt-arg)
  (let ((stmt (and (pair? stmt-arg) (car stmt-arg)))
        (found #f)
        (records (pending-queue->list (pending-queue-ref task))))
    (let ((remaining
           (let loop ((cs records) (prefix '()))
             (cond
               ((null? cs) records)
               ((if stmt
                    (pending-call-matches-accept? (car cs) stmt env)
                    (pending-call-matches? (car cs) name index env))
                (set! found (car cs))
                (append (reverse prefix) (cdr cs)))
               (else (loop (cdr cs) (cons (car cs) prefix)))))))
      (when found
        (set-pending-queue! task remaining))
      found)))
(define (pending-call-available? task name index env . stmt-arg)
  (let ((stmt (and (pair? stmt-arg) (car stmt-arg)))
        (records (and task (pending-queue->list (pending-queue-ref task)))))
    (and (pair? records)
         (any (lambda (pending)
                (if stmt
                    (pending-call-matches-accept? pending stmt env)
                    (pending-call-matches? pending name index env)))
              records))))
(define (task-has-pending-call? task)
  (and task
       (not (pending-queue-empty? (pending-queue-ref task)))))
(define (task-has-matching-pending-call? task name index)
  (and task
       (let ((records (pending-queue->list (pending-queue-ref task))))
         (any (lambda (pending)
                (and (eq? (car pending) name)
                     (or (not index)
                         (not (cadr pending))
                         (equal? (cadr pending) index))))
              records))))
(define (pending-call-timed? pending)
  (and (>= (length pending) 11)
       (eq? (list-ref pending 10) 'timed-select)))

(define (remove-pending-record! task record)
  (let ((remaining
         (let loop ((rs (pending-queue->list (pending-queue-ref task)))
                    (acc '()))
           (cond ((null? rs) (reverse acc))
                 ((eq? (car rs) record) (loop (cdr rs) acc))
                 (else (loop (cdr rs) (cons (car rs) acc)))))))
    (set-pending-queue! task remaining)))

(define (remove-caller-pending-calls! task)
  (let ((caller-key (task-key task)))
    (for-each
     (lambda (target-key)
       (let* ((records (pending-queue->list
                        (hash-table-ref/default *task-pending-calls*
                                                target-key #f)))
              (remaining
               (let loop ((rs records) (acc '()))
                 (cond ((null? rs) (reverse acc))
                       ((and (>= (length (car rs)) 6)
                             (eq? (task-key (list-ref (car rs) 5)) caller-key))
                        (loop (cdr rs) acc))
                       (else (loop (cdr rs) (cons (car rs) acc)))))))
         (if (null? remaining)
             (hash-table-delete! *task-pending-calls* target-key)
             (hash-table-set! *task-pending-calls* target-key
                              (cons remaining '())))))
     (hash-table-keys *task-pending-calls*))))

(define (abort-pending-calls-for-task! task)
  (let ((queue (pending-queue-ref task)))
    (when queue
      (let ((records (pending-queue->list queue)))
        (remove-pending-call-entry! task)
        (for-each
         (lambda (pending)
           (let ((caller (and (>= (length pending) 6)
                              (list-ref pending 5))))
             (when (and caller (task-value? caller)
                        (not (task-value-done? caller)))
               (resume-pending-call-with pending 'aborted))))
         records)))))

(define (take-first-timed-pending-call!)
  (let loop ((keys (hash-table-keys *task-pending-calls*)))
    (cond
      ((null? keys) #f)
      (else
       (let* ((target-key (car keys))
              (queue (hash-table-ref/default *task-pending-calls*
                                             target-key #f))
              (records (pending-queue->list queue))
              (found (let find ((rs records))
                       (cond ((null? rs) #f)
                             ((pending-call-timed? (car rs)) (car rs))
                             (else (find (cdr rs)))))))
         (if found
             (let ((remaining
                    (let loop ((rs records) (acc '()))
                      (cond ((null? rs) (reverse acc))
                            ((eq? (car rs) found) (loop (cdr rs) acc))
                            (else (loop (cdr rs) (cons (car rs) acc)))))))
               (if (null? remaining)
                   (hash-table-delete! *task-pending-calls* target-key)
                   (hash-table-set! *task-pending-calls* target-key
                                    (cons remaining '())))
               found)
             (loop (cdr keys))))))))

(define (fire-one-timed-pending-call!)
  (let ((pending (take-first-timed-pending-call!)))
    (when pending
      (let ((caller (list-ref pending 5)))
        (when (and caller (not (task-value-done? caller)))
          (resume-pending-call-with pending 'timeout)))
      #t)))

(define (timed-pending-delay pending)
  (and (>= (length pending) 12) (list-ref pending 11)))

(define (expire-timed-entry-calls! task duration)
  (let ((records (pending-queue->list (pending-queue-ref task))))
    (when (pair? records)
      (let ((expired
             (let loop ((rs records) (acc '()))
               (cond
                 ((null? rs) (reverse acc))
                 ((and (pending-call-timed? (car rs))
                       (let ((d (timed-pending-delay (car rs))))
                         (and d (compare-values d duration <=))))
                  (loop (cdr rs) (cons (car rs) acc)))
                 (else (loop (cdr rs) acc))))))
        (for-each
         (lambda (pending)
           (remove-pending-record! task pending)
           (let ((caller (list-ref pending 5)))
             (when (and caller (not (task-value-done? caller)))
               (resume-pending-call-with pending 'timeout))))
         expired)))
    #t))

(define (run-accept-with-priority stmt env args caller-env caller-priority drop-index?)
  (let* ((own-active (current-active-priority))
         (saved-active own-active)
         (rendezvous-priority
          (if (and caller-priority (> caller-priority own-active))
              caller-priority
              own-active)))
    (set-active-priority! rendezvous-priority)
    (guard (e (#t (set-active-priority! saved-active) (raise e)))
      (let ((signal (accept-bind-and-run stmt env args caller-env drop-index?)))
        (set-active-priority! saved-active)
        signal))))
(define (accept-bind-and-run stmt env args caller-env drop-index?)
  (let* ((family-index (list-ref stmt 2))
         ;; A family entry call carries the index as its first argument; it
         ;; belongs to the accept index, not to the entry parameter profile.
         (args (if (and family-index drop-index? (pair? args)) (cdr args) args))
         (raw-params (list-ref stmt 3))
         (params
          (map (lambda (p)
                 (list (car p) (cadr p)
                       (resolve-type-spec (caddr p) env)
                       (cadddr p)))
               raw-params))
         (proc (make-procedure (list-ref stmt 1) params #f '() '() env))
         (accept-frame (make-frame)))
    (let ((copy-outs (bind-arguments! proc args caller-env accept-frame)))
      (let ((signal (execute-body (list-ref stmt 4)
                                  (cons accept-frame env))))
        (perform-argument-copy-outs! copy-outs)
        (if (and (pair? signal) (eq? (car signal) 'return)
                 (eq? (cadr signal) 'no-value))
            'normal
            signal)))))
(define (resume-pending-call-with pending signal)
  (let ((resume-call (list-ref pending 4))
        (caller-task (list-ref pending 5))
        (caller-entry (list-ref pending 6))
        (saved-task *current-task*)
        (saved-entry *current-task-entry*)
        (saved-return *task-return*))
    (call/cc
     (lambda (back)
       (state-set-current-task! caller-task)
       (state-set-current-task-entry! caller-entry)
       (state-set-task-return! back)
       (resume-call signal)))
    (state-set-current-task! saved-task)
    (state-set-current-task-entry! saved-entry)
    (state-set-task-return! saved-return)))
(define (resume-pending-call pending)
  (resume-pending-call-with pending 'accepted))
(define (run-accept-capturing-exception
         stmt env args caller-env caller-priority drop-index?)
  (guard (e ((ada-exception-condition? e)
             (when *current-task*
               (task-value-set-pending-exception! *current-task* e))
             (cons #f e))
            (else (raise e)))
    (cons #t
          (run-accept-with-priority
           stmt env args caller-env caller-priority drop-index?))))
(define (raise-task-pending-exception! task)
  (let ((pending (and task (task-value-pending-exception task))))
    (when pending
      (task-value-set-pending-exception! task #f)
      (raise pending))))
(define (execute-accept-stmt stmt env)
  (if (not *current-task-entry*)
      (ada-internal-error "accept outside a task entry call"))
  (let* ((name (list-ref stmt 1))
         (index-expr (list-ref stmt 2))
         (index-value (and index-expr (eval-expr index-expr env)))
         (task (and *current-task* (task-value-from-value *current-task*)))
         (_ (when (and index-expr task)
              (check-entry-family-value
               (task-value-type task) name index-value env))))
    (let loop ()
      (let ((call-name (car *current-task-entry*))
            (call-index (cadr *current-task-entry*))
            (args (caddr *current-task-entry*))
            (caller-env (cadddr *current-task-entry*)))
        (cond
          ((not call-name)
           (let ((pending
                  (and *current-task*
                       (take-pending-call *current-task*
                                          name index-expr env stmt))))
             (if pending
                 (let ((caller (list-ref pending 5)))
                   (clear-task-wait! *current-task*)
                   (enter-rendezvous! caller)
                   (let* ((outcome
                           (run-accept-capturing-exception
                            stmt env (list-ref pending 2)
                            (list-ref pending 3)
                            (and (>= (length pending) 9)
                                 (list-ref pending 8))
                            (not (list-ref pending 1))))
                          (ok? (car outcome))
                          (signal (cdr outcome)))
                     (leave-rendezvous! caller)
                     (cond
                       ((and caller
                             (task-set-contains? *pending-abort-tasks* caller))
                        (abort-task-tree! caller)
                        (resolve-pending-aborts!)
                        (yield-current-task! #f)
                        (unless ok?
                          (raise-task-pending-exception! *current-task*))
                        signal)
                       (else
                        (if ok?
                            (resume-pending-call pending)
                            (resume-pending-call-with pending signal))
                        (yield-current-task! #f)
                        (unless ok?
                          (raise-task-pending-exception! *current-task*))
                        signal))))
                 (begin
                   (set-task-wait! *current-task*
                                   (list 'accept name index-expr index-value))
                   (yield-current-task! #t)
                   (loop)))))
          ((not (and (eq? name call-name)
                     (if index-expr
                         (or (not call-index)
                             (equal? index-value call-index))
                         #t)))
           (set-task-wait! *current-task*
                           (list 'accept name index-expr index-value))
           (yield-current-task! #t)
           (loop))
          (else
           (clear-task-wait! *current-task*)
           (set-task-wait! *current-task* (list 'accepting name))
           (let ((caller-priority
                  (and (>= (length *current-task-entry*) 5)
                       (list-ref *current-task-entry* 4)))
                 (args-exclude-index?
                  (and (>= (length *current-task-entry*) 7)
                       (list-ref *current-task-entry* 6))))
             (let* ((token (and (>= (length *current-task-entry*) 8)
                                (list-ref *current-task-entry* 7)))
                    (_ (when token (vector-set! token 2 #t)))
                    (outcome
                     (run-accept-capturing-exception
                      stmt env args caller-env caller-priority
                      (and (not args-exclude-index?)
                           (not call-index))))
                    (ok? (car outcome))
                    (signal (cdr outcome)))
               (when token
                 (vector-set! token 1 (if ok? 'ok signal)))
               (clear-task-wait! *current-task*)
               (yield-current-task! #f)
               (unless ok?
                 (raise-task-pending-exception! *current-task*))
               signal))))))))
(define (activate-task! task)
  (if (not (task-set-contains? *activated-tasks* task))
      (begin
        (task-set-add! *activated-tasks* task)
        (let* ((type (task-value-type task))
               (body-entry (task-body-entry-for-type type)))
          (when body-entry
            (start-task! task))))))
(define (activatable-tasks values)
  (let filter ((ts values) (a '()))
    (cond
      ((null? ts) (reverse a))
      ((let* ((task (car ts))
              (type (and (task-value? task) (task-value-type task))))
         (and (pair? type) (task-type? type)
              (not (task-value-done? task))
              (not (task-set-contains? *activated-tasks* task))))
       (filter (cdr ts) (cons (car ts) a)))
      (else (filter (cdr ts) a)))))
(define (activate-task-list! tasks)
  ;; Activation is all-or-nothing: if any task body has not yet been
  ;; elaborated, raise Program_Error before starting any task.  Exceptions
  ;; raised during activation terminate only the affected task; activation
  ;; continues for the others and Tasking_Error is raised afterwards.
  (for-each
   (lambda (task)
     (unless (task-body-entry-for-type (task-value-type task))
       (raise-program-error!
        "task activated before its body is elaborated")))
   tasks)
  (for-each (lambda (task) (task-set-add! *activated-tasks* task)) tasks)
  (let ((failed? #f))
    (for-each
     (lambda (task)
       (guard (e ((ada-exception-condition? e)
                  (set! failed? #t)))
         (start-task! task)))
     tasks)
    (when failed?
      (raise (list 'ada-exception
                   (predefined-exception 'tasking_error)
                   "exception during task activation")))))
(define (activate-tasks-in-frame! frame)
  (let loop ((entries (frame-slot frame 0)) (tasks '()))
    (cond
      ((null? entries)
       (let ((tasks (activatable-tasks (reverse tasks))))
         (when (pair? tasks)
           (activate-task-list! tasks))))
      (else
       (let* ((location (cdr (car entries)))
              (found (reverse
                      (collect-tasks-in-value (location-get location) '()))))
         (loop (cdr entries) (append found tasks)))))))
(define (activate-tasks-in-value! value)
  (let ((tasks (activatable-tasks
                (reverse (collect-tasks-in-value value '())))))
    (when (pair? tasks)
      (if (and *current-task* (task-activating? *current-task*))
          (for-each (lambda (task)
                      (defer-task-activation! *current-task* task))
                    tasks)
          (activate-task-list! tasks)))))
(define (find-primitive-operation name type env)
  (let* ((visible (lookup-proc name env))
         (procs (append
                 (if visible
                     (if (overload-set? visible)
                         (overload-set-procs visible)
                         (list visible))
                     '())
                 (let loop ((frames (append env (map cdr *package-frames*)))
                            (acc '()))
                   (cond
                     ((null? frames) (reverse acc))
                     (else
                      (let ((entry (frame-lookup-entry (car frames) 2 name)))
                        (if entry
                            (let ((value (cdr entry)))
                              (loop (cdr frames)
                                    (append acc
                                            (if (overload-set? value)
                                                (overload-set-procs value)
                                                (list value)))))
                            (loop (cdr frames) acc)))))))))
    (let loop ((ps procs) (best #f) (best-distance 1000))
      (cond
        ((null? ps) best)
        ((and (procedure-value? (car ps))
              (pair? (procedure-params (car ps)))
              (record-type? (caddr (car (procedure-params (car ps)))))
              (record-descendant-of?
               type (type-name (caddr (car (procedure-params (car ps)))))))
         (let ((distance (tagged-distance
                          type (type-name (caddr (car (procedure-params (car ps))))))))
           (if (and distance (< distance best-distance))
               (loop (cdr ps) (car ps) distance)
               (loop (cdr ps) best best-distance))))
        (else (loop (cdr ps) best best-distance))))))
(define (call-primitive-on-location! name type location env)
  (let ((proc (find-primitive-operation name type env)))

    (when proc
      (let* ((params (procedure-params proc))
             (frame (make-frame))
             (call-env (cons frame (procedure-env proc)))
             (saved-return *return-type*)
             (saved-stack *call-stack*))
        (when (pair? params)
          (let ((formal-location
                 (if (location-mutable? location)
                     location
                     ;; Finalize may update a constant controlled object.
                     (make-location
                      (location-type location) #t
                      (lambda () (location-get location))
                      (lambda (v) (location-force-set! location v))))))
            (define-object! (car (car params)) formal-location (list frame))))
        (state-set-call-stack! (cons (procedure-name proc) saved-stack))
        (exec-declarations (procedure-decls proc) call-env)
        (state-set-return-type! (procedure-return proc))
        (let ((signal (execute-body (procedure-body proc) call-env)))
          (state-set-return-type! saved-return)
          (state-set-call-stack! saved-stack)
          (if (not (eq? signal 'normal))
              (ada-internal-error "invalid control signal in controlled op")))))))
(define (find-select-alt alts tag)
  (let loop ((as alts))
    (cond ((null? as) #f)
          ((and (pair? (car as))
                (eq? (car (car as)) tag))
           (car as))
          (else (loop (cdr as))))))

(define (select-guard-open? alt env)
  (if (and (pair? alt) (eq? (car alt) 'guard-alt))
      (eval-condition (cadr alt) env)
      #t))

(define (select-unwrap-alt alt)
  (if (and (pair? alt) (eq? (car alt) 'guard-alt))
      (caddr alt)
      alt))

(define (open-select-alts alts env)
  (let loop ((as alts) (acc '()))
    (cond
      ((null? as) (reverse acc))
      ((select-guard-open? (car as) env)
       (loop (cdr as) (cons (select-unwrap-alt (car as)) acc)))
      (else (loop (cdr as) acc)))))
(define (evaluate-open-delay-alts alts env)
  ;; Open delay-alternative expressions are evaluated when the select
  ;; statement is entered, even if another alternative is taken.  Replace
  ;; the expression with #f and retain the evaluated value in the fourth
  ;; slot so it is not evaluated again when the delay branch is selected.
  (map
   (lambda (alt)
     (if (and (pair? alt)
              (eq? (car alt) 'delay-alt)
              (>= (length alt) 2)
              (cadr alt))
         (let ((value (eval-expr (cadr alt) env)))
           (list 'delay-alt #f
                 (if (>= (length alt) 3) (caddr alt) '())
                 value))
         alt))
   alts))

(define (select-entry-call-info stmt env)
  (let ((saved *select-entry-call-context*))
    (state-set-select-entry-call-context! #t)
    (guard (e (#t (state-set-select-entry-call-context! saved) (raise e)))
      (let ((result
             (let ((expr (and (pair? stmt)
                              (eq? (car stmt) 'call-stmt)
                              (cadr stmt))))
               (and (pair? expr)
                    (eq? (car expr) 'apply)
                    (task-entry-call-info (cadr expr) (caddr expr) env)))))
        (state-set-select-entry-call-context! saved)
        result))))

(define (task-accepting? task)
  (let ((wait (task-wait-info task)))
    (and (pair? wait) (eq? (car wait) 'accepting))))
(define (task-waiting-for-entry? task entry-name index)
  (let ((wait (task-wait-info task)))
    (cond
      ((and (pair? wait) (eq? (car wait) 'accept))
       (and (eq? (cadr wait) entry-name)
            (if (and (>= (length wait) 4) index)
                (let ((accept-index (list-ref wait 3)))
                  (or (not accept-index) (equal? accept-index index)))
                #t)))
      ((and (pair? wait) (eq? (car wait) 'select))
       (and (memq entry-name (cadr wait)) #t))
      (else #f))))

(define (attempt-prepared-entry-call prepared)
  ;; Return #t when accepted, #f when not immediately possible.
  (let* ((task (prepared-entry-task prepared))
         (entry-name (prepared-entry-name prepared))
         (index (prepared-entry-index prepared)))
    (when index
      (check-task-entry-family-bounds
       (task-value-type task) entry-name index (prepared-entry-env prepared)))
    (cond
      ((or (task-value-done? task) (task-completing? task))
       (raise (list 'ada-exception
                    (predefined-exception 'tasking_error)
                    "entry call on terminated task")))
      ((task-waiting-for-entry? task entry-name index)
       (invoke-prepared-task-entry! prepared)
       #t)
      (else #f))))

(define (defer-timed-entry-call! prepared delay-value)
  (let* ((task (prepared-entry-task prepared))
         (entry-name (prepared-entry-name prepared))
         (index (prepared-entry-index prepared))
         (args (prepared-entry-args prepared))
         (env (prepared-entry-env prepared))
         (caller *current-task*)
         (saved-entry *current-task-entry*)
         (saved-return *task-return*)
         (priority (current-active-priority))
         (outcome
          (call/cc
           (lambda (resume-select)
             (add-pending-call!
              task
              (list entry-name index args env resume-select
                    caller saved-entry saved-return priority #f
                    'timed-select delay-value))
             (set-task-wait! caller (list 'timed-entry task entry-name index))
             (task-value-set-waiting! caller #t)
             (task-value-set-resume! caller #f)
             (*task-return* 'blocked)))))
    (clear-task-wait! caller)
    (task-value-set-waiting! caller #f)
    outcome))

(define (execute-entry-call-select alts env)
  (let* ((entry-alt (car alts))
         (stmt (cadr entry-alt))
         (tail (caddr entry-alt))
         (entry-info (select-entry-call-info stmt env))
         (prepared (and entry-info
                        (prepare-task-entry-call
                         (car entry-info) (cadr entry-info)
                         (caddr entry-info) (cadddr entry-info) env)))
         (alts (evaluate-open-delay-alts alts env))
         (else-alt (find-select-alt alts 'else-alt))
         (delay-alt (find-select-alt alts 'delay-alt))
         (delay-value
          (and delay-alt
               (if (>= (length delay-alt) 4)
                   (list-ref delay-alt 3)
                   (if (and (pair? delay-alt) (cadr delay-alt))
                       (eval-expr (cadr delay-alt) env)
                       0.0)))))
    (define (run-delay-branch)
      (if delay-value (calendar-advance-clock! delay-value))
      (let ((delay-tail (and delay-alt (>= (length delay-alt) 3)
                             (caddr delay-alt))))
        (if (and (pair? delay-tail) (pair? (car delay-tail)))
            (execute-statements delay-tail env)
            'normal)))
    (let loop ()
      (let ((accepted (and prepared (attempt-prepared-entry-call prepared))))
        (cond
          (accepted
           (if (and (pair? tail) (pair? (car tail)))
               (execute-statements tail env)
               'normal))
          ((and prepared (not accepted) else-alt)
           (execute-statements (cadr else-alt) env))
          ((and prepared (not accepted) delay-alt)
           ;; A timed entry call lets a target task suspended in a delay
           ;; reach its accept statement before the timeout branch is taken.
           (let* ((task (prepared-entry-task prepared))
                  (entry-name (prepared-entry-name prepared))
                  (index (prepared-entry-index prepared))
                  (deferred?
                   ;; A timed entry call from a task is queued immediately
                   ;; when the target is not waiting for a matching entry;
                   ;; queueing it before driving the target is observable
                   ;; through 'Count and lets a target that is looping on
                   ;; its entry queue make progress.
                   (and *current-task*
                        task
                        (task-value-frame task)
                        (task-value-resume task)
                        (or (task-wait-info task)
                            (task-value-waiting? task))
                        (not (eq? task *current-task*))
                        (not (task-value-done? task))
                        (not (task-completing? task))
                        (not (task-accepting? task))))
                  (resumable?
                   (and (not deferred?)
                        (not (eq? task *current-task*))
                        (not (task-value-done? task))
                        (not (task-wait-info task))
                        (or (not *current-task*)
                            (not (task-value-waiting? task)))
                        (task-value-resume task))))
             (cond
              (deferred?
               (let ((outcome (defer-timed-entry-call! prepared delay-value)))
                 (cond
                  ((eq? outcome 'accepted)
                   (perform-prepared-entry-copy-outs! prepared)
                   (if (and (pair? tail) (pair? (car tail)))
                       (execute-statements tail env)
                       'normal))
                  ((eq? outcome 'aborted)
                   (raise (list 'ada-exception
                                (predefined-exception 'tasking_error)
                                "entry call on aborted task")))
                  (else
                   (run-delay-branch)))))
              (resumable?
               (resume-task-now! task)
               (loop))
              (else
               (run-delay-branch)))))
          (else
           ;; Not a task entry call or no branch available: execute normally.
           (execute-statements (list stmt) env)))))))

(define (execute-select-stmt stmt env)
  (let* ((raw-alts (cadr stmt))
         (opened-alts (open-select-alts raw-alts env))
         (entry-alt (find-select-alt opened-alts 'entry-call-alt)))
    (if entry-alt
        (execute-entry-call-select opened-alts env)
        (let* ((alts (evaluate-open-delay-alts opened-alts env))
               (_ (when *current-task*
                    (let ((task (task-value-from-value *current-task*)))
                      (for-each
                       (lambda (alt)
                         (when (and (pair? alt)
                                    (eq? (car alt) 'accept-stmt)
                                    (list-ref alt 2))
                           (let ((index (eval-expr (list-ref alt 2) env)))
                             (check-entry-family-value
                              (task-value-type task)
                              (list-ref alt 1) index env))))
                       alts))))
               (else-alt (find-select-alt alts 'else-alt))
               (delay-alt (find-select-alt alts 'delay-alt))
               (terminate? (and (find-select-alt alts 'terminate-alt) #t))
               (has-accept? (and (find-select-alt alts 'accept-stmt) #t))
               (accept-names
                (let loop ((as alts) (names '()))
                  (cond
                    ((null? as) (reverse names))
                    ((and (pair? (car as))
                          (eq? (car (car as)) 'accept-stmt))
                     (loop (cdr as) (cons (list-ref (car as) 1) names)))
                    (else (loop (cdr as) names))))))
          (let loop ()
            (let* ((call-name (and *current-task-entry*
                                   (car *current-task-entry*)))
                   (call-index (and *current-task-entry*
                                    (cadr *current-task-entry*)))
                   (ready
                   (let scan ((as alts))
                     (cond
                       ((null? as) #f)
                       ((and (pair? (car as))
                             (eq? (car (car as)) 'accept-stmt))
                        (let* ((alt (car as))
                               (ambiguous?
                                (let count ((rest alts) (n 0))
                                  (cond ((null? rest) (> n 1))
                                        ((and (pair? (car rest))
                                              (eq? (car (car rest)) 'accept-stmt)
                                              (eq? (list-ref (car rest) 1)
                                                   (list-ref alt 1)))
                                         (count (cdr rest) (+ n 1)))
                                        (else (count (cdr rest) n))))))
                          (if (or (and call-name
                                       (task-accept-matches? alt env
                                                             call-name call-index
                                                             ambiguous?))
                                  (and (not call-name)
                                       *current-task*
                                       (pending-call-available?
                                        *current-task*
                                        (list-ref alt 1)
                                        (list-ref alt 2) env alt)))
                              alt
                              (scan (cdr as)))))
                       (else (scan (cdr as)))))))
              (cond
                (ready
                 (let ((signal (execute-accept-stmt ready env)))
                   (if (eq? signal 'normal)
                       (let ((tail (and (>= (length ready) 6)
                                        (list-ref ready 5))))
                         (if (and (pair? tail) (pair? (car tail)))
                             (execute-statements tail env)
                             'normal))
                       signal)))
                (else
                 (cond
                   (else-alt
                    (execute-statements (cadr else-alt) env))
                   ((null? alts)
                    (raise-program-error!
                     "all select alternatives are closed"))
                   ((and terminate? *current-task*
                         (task-terminate-ready? *current-task*))
                    (clear-task-wait! *current-task*)
                    'task-terminate)
                   ((and *current-task*
                         (task-set-contains? *select-force-delay-tasks* *current-task*)
                         delay-alt)
                    (unforce-select-delay-task! *current-task*)
                    (when (cadr delay-alt)
                      (let ((duration (eval-expr (cadr delay-alt) env)))
                        (calendar-advance-clock! duration)))
                    (let ((tail (if (>= (length delay-alt) 3)
                                    (caddr delay-alt)
                                    '())))
                      (if (and (pair? tail) (pair? (car tail)))
                          (execute-statements tail env)
                          'normal)))
                   ((and *current-task*
                         (or terminate? call-name has-accept?))
                    (set-task-wait!
                     *current-task*
                     (list 'select accept-names
                           (and delay-alt #t)
                           terminate?))
                    (yield-current-task! #t)
                    (loop))
                   (delay-alt
                    (when (cadr delay-alt)
                      (let ((duration (eval-expr (cadr delay-alt) env)))
                        (calendar-advance-clock! duration)))
                    (let ((tail (if (>= (length delay-alt) 3)
                                    (caddr delay-alt)
                                    '())))
                      (if (and (pair? tail) (pair? (car tail)))
                          (execute-statements tail env)
                          'normal)))
                   (else 'normal))))))))))
(define (task-type-named? type name)
  (let loop ((t type))
    (cond
      ((not (pair? t)) #f)
      ((eq? (type-name t) name) #t)
      (else (let ((parent (derived-type-parent (type-name t))))
              (and parent (loop parent)))))))

(define (current-task-for-name name env)
  (and name *current-task*
       (let ((current (task-value-from-value *current-task*)))
         (and current
              (task-type-named? (task-value-type current) name)
              current))))
(define (task-value-from-expression expr env)
  (let* ((name (dotted-name expr))
         (value (guard (e (#t #f)) (eval-expr expr env)))
         (task (and value (task-value-from-value value))))
    (or task
        (current-task-for-name name env))))

(define (task-entry-declaration type name)
  (let loop ((entries (let ((e (task-type-entries type)))
                        (if (list? e) e '()))))
    (cond
      ((null? entries) #f)
      ((and (pair? (car entries))
            (eq? (car (car entries)) 'entry-decl)
            (eq? (cadr (car entries)) name))
       (car entries))
      (else (loop (cdr entries))))))

(define (task-entry-family type name)
  (let ((entry (task-entry-declaration type name)))
    (and entry (caddr entry))))

(define (normalize-task-entry-info task entry-name index args env)
  (let ((family (task-entry-family (task-value-type task) entry-name)))
    (if (and *select-entry-call-context*
             (not index) family (pair? args))
        (let ((index-value (eval-expr (arg-association-expr (car args)) env)))
          (list task entry-name index-value (cdr args)))
        (list task entry-name index args))))

(define (current-task-has-entry? entry-name)
  (and *current-task*
       (let* ((task (task-value-from-value *current-task*))
              (type (and task (task-value-type task))))
         (and type (task-entry-declaration type entry-name) #t))))
(define (lexically-visible-entry-task entry-name env)
  (let loop ((frames env))
    (and (pair? frames)
         (let scan ((entries (frame-slot (car frames) 0)))
           (cond
             ((null? entries) (loop (cdr frames)))
             (else
              (let* ((location (cdr (car entries)))
                     (value (location-get location)))
                (if (and (task-value? value)
                         (let ((type (task-value-type value)))
                           (and type (task-type? type)
                                (task-entry-declaration type entry-name))))
                    value
                    (scan (cdr entries))))))))))
(define (entry-task-for-name entry-name env)
  (cond
    ((current-task-has-entry? entry-name)
     (task-value-from-value *current-task*))
    ((and *current-task*
          (let ((task (task-value-from-value *current-task*))
                (found (lexically-visible-entry-task entry-name env)))
            (and found
                 (not (eq? found task))
                 found))))
    (else #f)))
(define (task-entry-args-compatible? entry-name task args env)
  (let* ((type (task-value-type task))
         (entries (entry-declarations-named type entry-name))
         (task-env (or (task-value-env task) env)))
    (any (lambda (entry)
           (guard (e (#t #f))
             (accept-profile-matches? entry args env task-env)))
         entries)))
(define (entry-task-for-call entry-name args env)
  (let ((task (entry-task-for-name entry-name env)))
    (cond
      ((not task) #f)
      ((and (lookup-proc entry-name env)
            (not (task-entry-args-compatible? entry-name task args env)))
       #f)
      (else task))))

(define (task-entry-call-info base-expr args env)
  (guard (e (#t #f))
  (cond
    ((and (pair? base-expr) (eq? (car base-expr) 'name)
          (entry-task-for-call (cadr base-expr) args env))
     (let* ((entry-name (cadr base-expr))
            (task (entry-task-for-call entry-name args env)))
       (normalize-task-entry-info task entry-name #f args env)))
    ((and (pair? base-expr) (eq? (car base-expr) 'apply)
          (pair? (cadr base-expr))
          (eq? (car (cadr base-expr)) 'name)
          (entry-task-for-call (cadr (cadr base-expr)) args env))
     (let* ((inner (cadr base-expr))
            (entry-name (cadr inner))
            (task (entry-task-for-call entry-name args env))
            (index-values (eval-positional-values (caddr base-expr) env))
            (index (and (pair? index-values) (car index-values))))
       (normalize-task-entry-info task entry-name index args env)))
    ((and (pair? base-expr) (eq? (car base-expr) 'select))
     (and (not (package-qualified-select? base-expr))
          (let ((task (task-value-from-expression (cadr base-expr) env)))
            (and task
                 (normalize-task-entry-info task (caddr base-expr) #f args env)))))
    ((and (pair? base-expr) (eq? (car base-expr) 'apply)
          (pair? (cadr base-expr))
          (eq? (car (cadr base-expr)) 'select)
          (not (package-qualified-select? (cadr base-expr))))
     (let* ((inner (cadr base-expr))
            (task (task-value-from-expression (cadr inner) env))
            (index-values (eval-positional-values (caddr base-expr) env)))
       (and task
            (normalize-task-entry-info
             task (caddr inner)
             (and (pair? index-values) (car index-values))
             args env))))
    (else #f))))

(set-controlled-hooks! call-primitive-on-location!)

))
