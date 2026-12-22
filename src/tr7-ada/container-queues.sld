;;; Ada.Containers synchronized/priority queue interfaces and packages.
(define-library (tr7-ada container-queues)
  (export install-queue-interface-package!
          install-queue-package!
          queue-interface-element-type
          reset-queue-state!
          container-take-pending-wakes!
          try-execute-queue-container-op)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) ada-internal-error caddr)
          (only (tr7-ada values) location-get location-mutable? location-set! make-procedure raise-program-error! type-name)
          (only (tr7-ada types) make-record-type record-field-location record-value-type record-value?)
          (only (tr7-ada env) define-proc! define-type! expand-package-alias lookup-type mirror-package! register-package-frame!)
          (only (tr7-ada simple-packages) mark-tagged-type!)
          (only (tr7-ada runtime-values) copy-value)
          (only (tr7-ada container-support) container-current-task-value container-eval-expr container-eval-lvalue container-named-expr container-positional-exprs container-sort-less?)
          )
  (begin

;;; Synchronized queue packages

(define *queue-interface-registry* '())
;; Pending wakes are batches of tasks, newest batch first. Batches are
;; concatenated only when drained, preserving the previous resume order.
(define *container-pending-wakes* '())

(define (reset-queue-state!)
  (set! *queue-interface-registry* '())
  (set! *container-pending-wakes* '()))

(define (install-queue-interface-package! name frame env element-type)
  (let ((entry (assq name *queue-interface-registry*)))
    (if entry
        (set-cdr! entry element-type)
        (set! *queue-interface-registry*
              (cons (cons name element-type) *queue-interface-registry*))))
  (register-package-frame! name frame)
  (mirror-package! name frame env))

(define (queue-interface-element-type name)
  (let* ((expanded (or (expand-package-alias name) name))
         (entry (or (assq name *queue-interface-registry*)
                    (assq expanded *queue-interface-registry*))))
    (and entry (cdr entry))))

(define (queue-info-type info) (vector-ref info 1))
(define (queue-info-bounded? info) (vector-ref info 3))
(define (queue-info-capacity info) (vector-ref info 4))
(define (queue-info-priority? info) (vector-ref info 5))
(define (queue-info-priority-fn info) (vector-ref info 6))
(define (queue-info-before info) (vector-ref info 7))

(define (queue-container-value args info env)
  (let* ((expr (or (container-named-expr args 'container)
                   (let ((ps (container-positional-exprs args)))
                     (and (pair? ps) (car ps)))))
         (value (and expr (container-eval-expr expr env))))
    (if (and (record-value? value)
             (eq? (type-name (record-value-type value))
                  (type-name (queue-info-type info))))
        value
        (ada-internal-error "expected a Queue argument"))))

(define (queue-entry-state queue)
  (let ((value (location-get (record-field-location queue 'entries))))
    (if (and (pair? value) (eq? (car value) 'queue-entries))
        value
        (list 'queue-entries (if (list? value) value '()) '()))))

(define (queue-entry-front state) (cadr state))
(define (queue-entry-back state) (caddr state))

(define (queue-entries queue)
  (let ((state (queue-entry-state queue)))
    (append (queue-entry-front state)
            (reverse (queue-entry-back state)))))

(define (queue-set-entry-state! queue state)
  (location-set! (record-field-location queue 'entries) state))

(define (queue-set-entries! queue entries)
  (queue-set-entry-state! queue (list 'queue-entries entries '())))

(define (queue-pop-front! queue)
  ;; Removes and returns the first logical entry in O(1) amortized time.
  (let* ((state (queue-entry-state queue))
         (front (queue-entry-front state))
         (back (queue-entry-back state)))
    (cond
      ((pair? front)
       (queue-set-entry-state! queue
                               (list 'queue-entries (cdr front) back))
       (car front))
      ((pair? back)
       (let ((reversed (reverse back)))
         (queue-set-entry-state! queue
                                 (list 'queue-entries (cdr reversed) '()))
         (car reversed)))
      (else #f))))

(define (queue-current queue)
  (location-get (record-field-location queue 'current)))

(define (queue-peak queue)
  (location-get (record-field-location queue 'peak)))

(define (queue-set-current! queue n)
  (location-set! (record-field-location queue 'current) n))

(define (queue-set-peak! queue n)
  (location-set! (record-field-location queue 'peak) n))

(define (queue-waiters queue kind)
  (let ((value (location-get
                (record-field-location
                 queue (if (eq? kind 'read) 'read_waiters 'write_waiters)))))
    (if (list? value) value '())))

(define (queue-set-waiters! queue kind tasks)
  (location-set! (record-field-location
                  queue (if (eq? kind 'read) 'read_waiters 'write_waiters))
                 tasks))

(define (queue-block! info queue kind)
  (let ((task (container-current-task-value)))
    (if (not task)
        (raise-program-error! "queue operation would block environment task")
        (begin
          (queue-set-waiters! queue kind
                              (cons task (queue-waiters queue kind)))
          (raise (list 'container-queue-block kind))))))

(define (queue-wake! info queue kind)
  ;; Keep each wake batch as-is (newest first); draining concatenates them.
  (let ((tasks (queue-waiters queue kind)))
    (when (pair? tasks)
      (queue-set-waiters! queue kind '())
      (set! *container-pending-wakes*
            (cons tasks *container-pending-wakes*)))))

(define (container-take-pending-wakes!)
  (let ((batches *container-pending-wakes*))
    (set! *container-pending-wakes* '())
    ;; Batches are newest-first; prepending each batch oldest-first rebuilds
    ;; the original order without copying the backlog per wake.
    (let loop ((bs (reverse batches)) (acc '()))
      (if (null? bs)
          acc
          (loop (cdr bs) (append (car bs) acc))))))

(define (queue-before? info a b)
  (container-sort-less? (queue-info-before info) a b))

(define (queue-best-index info entries at-least)
  (let ((priority? (queue-info-priority? info)))
    (let loop ((es entries) (i 0) (best #f) (best-prio #f))
      (if (null? es)
          best
          (let* ((entry (car es))
                 (prio (cdr entry))
                 (high? (or (not at-least)
                            (not priority?)
                            (queue-before? info prio at-least))))
            (if (and high?
                     (or (not best)
                         (and priority?
                              (queue-before? info prio best-prio))))
                (loop (cdr es) (+ i 1) i prio)
                (loop (cdr es) (+ i 1) best best-prio)))))))

(define (queue-remove-index entries index)
  (let loop ((es entries) (i 0) (acc '()))
    (if (null? es)
        (reverse acc)
        (if (= i index)
            (append (reverse acc) (cdr es))
            (loop (cdr es) (+ i 1) (cons (car es) acc))))))

(define (queue-set-out! args env name position value)
  (let ((expr (or (container-named-expr args name)
                  (let ((ps (container-positional-exprs args)))
                    (and (< position (length ps)) (list-ref ps position))))))
    (when expr
      (let ((loc (container-eval-lvalue expr env)))
        (when (and loc (location-mutable? loc))
          (location-set! loc value))))))

(define (queue-op-enqueue args info env)
  (let* ((queue (queue-container-value args info env))
         (item-expr (or (container-named-expr args 'new_item)
                        (let ((ps (container-positional-exprs args)))
                          (and (pair? ps) (pair? (cdr ps)) (cadr ps)))))
         (item (container-eval-expr item-expr env)))
    (let loop ()
      (let ((current (queue-current queue))
            (capacity (queue-info-capacity info)))
        (if (and (queue-info-bounded? info)
                 capacity
                 (>= current capacity))
            (begin
              (queue-block! info queue 'write)
              (loop))
            (let* ((priority (if (queue-info-priority? info)
                                 ((queue-info-priority-fn info) item)
                                 #f))
                   (state (queue-entry-state queue))
                   (new-current (+ current 1))
                   (new-state
                    ;; Enqueue at the back in O(1).
                    (list 'queue-entries
                          (queue-entry-front state)
                          (cons (cons (copy-value item) priority)
                                (queue-entry-back state))))
                   (peak (max (queue-peak queue) new-current)))
              (queue-set-entry-state! queue new-state)
              (queue-set-current! queue new-current)
              (queue-set-peak! queue peak)
              (queue-wake! info queue 'read))))))
    #f)

(define (queue-op-dequeue args info env only-high?)
  (let ((queue (queue-container-value args info env)))
    (let loop ()
      (let ((state (queue-entry-state queue)))
        (if (and (null? (queue-entry-front state))
                 (null? (queue-entry-back state)))
            (begin
              (queue-block! info queue 'read)
              (loop))
            (if (and (not only-high?) (not (queue-info-priority? info)))
                ;; FIFO path: pop the head in O(1) amortized time.
                (let ((entry (queue-pop-front! queue)))
                  (queue-set-current! queue (- (queue-current queue) 1))
                  (queue-set-out! args env 'element 1 (copy-value (car entry)))
                  (queue-wake! info queue 'write)
                  #f)
                (let* ((entries (queue-entries queue))
                       (at-least
                        (and only-high?
                             (let ((expr (or (container-named-expr args 'at_least)
                                             (let ((ps (container-positional-exprs args)))
                                               (and (pair? ps) (pair? (cdr ps))
                                                    (cadr ps))))))
                               (and expr (container-eval-expr expr env)))))
                       (index (queue-best-index info entries at-least)))
                  (if (not index)
                      (begin
                        (when only-high?
                          (queue-set-out! args env 'success 3 #f))
                        #f)
                      (let* ((entry (list-ref entries index))
                             (value (copy-value (car entry)))
                             (remaining (queue-remove-index entries index))
                             (current (- (queue-current queue) 1)))
                        (queue-set-entries! queue remaining)
                        (queue-set-current! queue current)
                        (if only-high?
                            (begin
                              (queue-set-out! args env 'element 2 value)
                              (queue-set-out! args env 'success 3 #t)
                              (queue-wake! info queue 'write))
                            (begin
                              (queue-set-out! args env 'element 1 value)
                              (queue-wake! info queue 'write)))
                        #f)))))))
    #f))

(define (queue-op-current-use args info env)
  (queue-current (queue-container-value args info env)))

(define (queue-op-peak-use args info env)
  (queue-peak (queue-container-value args info env)))

(define (install-queue-package! name frame env interface-name bounded?
                                default-capacity priority? priority-type
                                priority-fn before-comparator)
  (let* ((element-type (or (queue-interface-element-type interface-name)
                           (ada-internal-error
                            "queue interface package not found")))
         (pkg (symbol->string name))
         (count-type (or (lookup-type 'count_type env)
                         (lookup-type 'ada.containers.count_type env)
                         (lookup-type 'integer env)))
         (bool-type (lookup-type 'boolean env))
         (priority-type (or priority-type count-type))
         (queue-type
          (make-record-type
           (string->symbol (string-append pkg ".queue"))
           (list (list 'entries count-type)
                 (list 'current count-type)
                 (list 'peak count-type)
                 (list 'read_waiters count-type)
                 (list 'write_waiters count-type))))
         (info (vector 'queue-info queue-type element-type
                       bounded? default-capacity priority?
                       priority-fn before-comparator))
         (params
          (list (list 'container 'in-out queue-type #t)
                (list 'new_item 'in element-type #t)
                (list 'element 'out element-type #t)
                (list 'at_least 'in priority-type #t)
                (list 'success 'out bool-type #t))))
    (mark-tagged-type! (type-name queue-type) #f)
    (define-type! 'queue queue-type (list frame))
    (for-each
     (lambda (entry)
       (define-proc!
        (car entry)
        (make-procedure (car entry) params (cadr entry) #f
                        (list 'container-op (caddr entry) info) env)
        (list frame)))
     (list
      (list 'enqueue #f 'queue_enqueue)
      (list 'dequeue #f 'queue_dequeue)
      (list 'current_use count-type 'queue_current_use)
      (list 'peak_use count-type 'queue_peak_use)
      (list 'dequeue_only_high_priority #f 'queue_dequeue_high)))
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (try-execute-queue-container-op op info arg-asts caller-env)
  (case op
    ((queue_enqueue) (cons #t (queue-op-enqueue arg-asts info caller-env)))
    ((queue_dequeue) (cons #t (queue-op-dequeue arg-asts info caller-env #f)))
    ((queue_current_use) (cons #t (queue-op-current-use arg-asts info caller-env)))
    ((queue_peak_use) (cons #t (queue-op-peak-use arg-asts info caller-env)))
    ((queue_dequeue_high) (cons #t (queue-op-dequeue arg-asts info caller-env #t)))
    (else #f)))

))
