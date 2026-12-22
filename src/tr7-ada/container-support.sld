;;; Shared container infrastructure: evaluator callbacks, metadata accessors,
;;; tamper tracking, and registry lookups.
(define-library (tr7-ada container-support)
  (export
    set-container-hooks!
    container-eval-expr
    container-eval-expr-typed
    container-eval-lvalue
    container-default-value
    container-assoc-value-expr
    container-named-expr
    container-positional-exprs
    container-arg-expr
    container-vector-expr
    container-info
    container-info-vector-type
    container-info-cursor-type
    container-info-index-type
    container-info-element-type
    container-info-first-index
    container-info-constant-reference-type
    container-info-reference-type
    container-info-element-access-type
    container-info-no-index
    container-info-kind
    container-info-locks-storage?
    container-registry-register!
    container-registry-ref
    container-registry-info-for-type
    container-registry-info-for-container
    container-reference-type
    make-container-reference
    call-with-container-tamper
    comparator-equal?
    container-no-element
    container-items
    container-length
    raise-capacity-error!
    container-check-capacity!
    container-specialize-bounded
    container-ensure-capacity!
    container-set-items!
    container-check-tampering!
    container-element-location
    container-info-from-vector
    container-key-offset
    container-current-task-value
    container-call-map-process
    container-callback-procedure
    container-call-location
    container-broad-params
    map-set-out!
    container-set-inout!
    container-sort-less?
    container-reference-value?
    container-reference-location
    container-iterator?
    container-vector-iterator-cursor-type
    container-iterator-begin!
    container-iterator-end!)
  (import
          (scheme base)
          (scheme char)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error caddr string-suffix?)
          (only (tr7-ada values) exact-integer-value? location-get location-mutable? location-set! make-cell make-location predefined-exception raise-constraint! raise-program-error! type-name)
          (only (tr7-ada types) access-value-cell access-value? container-cursor-index container-cursor-storage container-cursor-value? container-storage-capacity container-storage-items container-storage-length container-storage-set-capacity! container-storage-set-items! container-storage-set-tampered! container-storage-tampered? container-vector-storage container-vector-type-bounded? container-vector-type-capacity container-vector-type-element container-vector-type-eq container-vector-type-first container-vector-type-index container-vector-type? container-vector-value-type container-vector-value? make-access-value make-container-cursor-value make-container-vector-type make-record-value null-access? record-field-location record-value-type record-value?)
          (only (tr7-ada runtime-values) compare-values copy-value value-equal?)
          (only (tr7-ada state) *statement-call*)
          (only (tr7-ada hooks) hook-installed? hook-invoke hook-set! make-hook)
          )
  (begin

(define *container-eval-expr-hook* (make-hook "container eval-expr"))
(define *container-eval-expr-typed-hook*
  (make-hook "container eval-expr-typed"))
(define *container-eval-lvalue-hook* (make-hook "container eval-lvalue"))
(define *container-default-value-hook*
  (make-hook "container default-value"))
(define *container-call-location-hook*
  (make-hook "container call-location"))
(define *container-call-map-process-hook*
  (make-hook "container call-map-process"))
(define *container-current-task-hook*
  (make-hook "container current-task"))

(define (container-current-task-value)
  (if (hook-installed? *container-current-task-hook*)
      (hook-invoke *container-current-task-hook*)
      #f))

(define (set-container-hooks!
         eval-expr eval-lvalue default-value call-location
         call-map-process eval-expr-typed current-task)
  (hook-set! *container-eval-expr-hook* eval-expr)
  (hook-set! *container-eval-lvalue-hook* eval-lvalue)
  (hook-set! *container-default-value-hook* default-value)
  (hook-set! *container-call-location-hook* call-location)
  (hook-set! *container-call-map-process-hook* call-map-process)
  (hook-set! *container-eval-expr-typed-hook* eval-expr-typed)
  (hook-set! *container-current-task-hook* current-task))

(define (call-without-statement-context thunk)
  ;; An argument expression is never itself a procedure-call statement, even
  ;; when it is evaluated while executing one.
  (let ((saved *statement-call*)
        (result #f))
    (dynamic-wind
      (lambda () (set! *statement-call* #f))
      (lambda () (set! result (thunk)))
      (lambda () (set! *statement-call* saved)))
    result))

(define (container-eval-expr expr env)
  (call-without-statement-context
   (lambda () (hook-invoke *container-eval-expr-hook* expr env))))

(define (container-eval-expr-typed expr env type)
  (call-without-statement-context
   (lambda () (hook-invoke *container-eval-expr-typed-hook* expr env type))))

(define (container-eval-lvalue expr env)
  (call-without-statement-context
   (lambda () (hook-invoke *container-eval-lvalue-hook* expr env))))

(define (container-default-value type)
  (hook-invoke *container-default-value-hook* type))

(define (container-assoc-value-expr assoc)
  (case (car assoc)
    ((pos) (cadr assoc))
    ((named choices) (if (>= (length assoc) 3) (caddr assoc) #f))
    ((others) (cadr assoc))
    (else (cadr assoc))))

(define (container-named-expr args name)
  (let loop ((as args))
    (cond ((null? as) #f)
          ((and (eq? (car (car as)) 'named)
                (eq? (cadr (car as)) name))
           (container-assoc-value-expr (car as)))
          (else (loop (cdr as))))))

(define (container-positional-exprs args)
  (let loop ((as args) (acc '()))
    (cond ((null? as) (reverse acc))
          ((eq? (car (car as)) 'pos)
           (loop (cdr as) (cons (container-assoc-value-expr (car as)) acc)))
          (else (loop (cdr as) acc)))))

(define (container-arg-expr args name position)
  (or (container-named-expr args name)
      (let ((ps (container-positional-exprs args)))
        (and (>= position 0) (< position (length ps))
             (list-ref ps position)))))

(define (container-vector-expr args env)
  (let ((expr (or (container-named-expr args 'container)
                  (let ((ps (container-positional-exprs args)))
                    (and (pair? ps) (car ps))))))
    (let ((value (container-eval-expr expr env)))
      (if (container-vector-value? value)
          value
          (ada-internal-error "expected a Vector argument")))))

(define (container-info vector-type cursor-type index-type element-type first-index . extra)
  (append (list vector-type cursor-type index-type element-type first-index) extra))

(define (container-info-vector-type info) (list-ref info 0))

(define (container-info-cursor-type info) (list-ref info 1))

(define (container-info-index-type info) (list-ref info 2))

(define (container-info-element-type info) (list-ref info 3))

(define (container-info-first-index info) (list-ref info 4))

(define (container-info-constant-reference-type info) (list-ref info 5))

(define (container-info-reference-type info) (list-ref info 6))

(define (container-info-element-access-type info) (list-ref info 7))

(define (container-info-no-index info) (- (container-info-first-index info) 1))

(define (container-info-kind info)
  (let ((tag (and (>= (length info) 9) (list-ref info 8))))
    (if (memq tag '(list map set tree)) tag 'vector)))

(define (container-info-locks-storage? info)
  (memq (container-info-kind info) '(list map set tree)))

(define (container-registry? registry)
  (and (vector? registry)
       (>= (vector-length registry) 3)
       (eq? (vector-ref registry 0) 'container-registry)))

(define (make-container-registry)
  (vector 'container-registry '() (make-hash-table eq? hash)))

(define (container-registry-info-type-name info)
  (let ((vector-type (and info (container-info-vector-type info))))
    (and vector-type
         (container-vector-type? vector-type)
         (type-name vector-type))))

(define (container-registry-register! registry name info)
  (let* ((registry (if (container-registry? registry)
                       registry
                       (make-container-registry)))
         (entries (vector-ref registry 1))
         (index (vector-ref registry 2))
         (entry (assq name entries))
         (new-type-name (container-registry-info-type-name info)))
    (when entry
      (let ((old-type-name
             (container-registry-info-type-name (cdr entry))))
        (when (and old-type-name
                   (not (eq? old-type-name new-type-name)))
          ;; Another entry may still use the old type name; only drop the
          ;; index entry when this was the last reference to it.
          (unless (let loop ((es entries))
                    (cond ((null? es) #f)
                          ((eq? (car es) entry) (loop (cdr es)))
                          ((eq? (container-registry-info-type-name
                                 (cdar es))
                                old-type-name)
                           #t)
                          (else (loop (cdr es)))))
            (hash-table-delete! index old-type-name)))))
    (if entry
        (set-cdr! entry info)
        (vector-set! registry 1 (cons (cons name info) entries)))
    (when new-type-name
      (hash-table-set! index new-type-name info))
    registry))

(define (container-registry-ref registry name)
  (and (container-registry? registry)
       (let ((entry (assq name (vector-ref registry 1))))
         (and entry (cdr entry)))))

(define (container-registry-info-for-type registry type)
  (and (container-registry? registry)
       (container-vector-type? type)
       (hash-table-ref/default (vector-ref registry 2)
                               (type-name type) #f)))

(define (container-registry-info-for-container registry vec)
  (container-registry-info-for-type registry
                                    (container-vector-value-type vec)))

(define (container-reference-type info constant?)
  (if constant?
      (container-info-constant-reference-type info)
      (container-info-reference-type info)))

(define (make-container-reference ref-type access-type location)
  (let ((access (make-access-value access-type location)))
    (make-record-value
     ref-type
     (list (cons 'element (make-cell access-type #t access))))))

(define (call-with-container-tamper storage thunk)
  (let ((saved (container-storage-tampered? storage)))
    (container-storage-set-tampered! storage #t)
    (guard (e (#t (container-storage-set-tampered! storage saved)
                  (raise e)))
      (let ((result (thunk)))
        (container-storage-set-tampered! storage saved)
        result))))

(define (comparator-equal? comparator a b)
  (cond
    ((procedure? comparator) (if (comparator a b) #t #f))
    ((memq comparator '(< <= > >= = /=))
     (if (eq? comparator '=)
         (value-equal? a b)
         (compare-values a b comparator)))
    (else (value-equal? a b))))

(define (container-no-element info)
  (make-container-cursor-value (container-info-cursor-type info) #f -1))

(define (container-items vec)
  (container-storage-items (container-vector-storage vec)))

(define (container-length vec)
  (container-storage-length (container-vector-storage vec)))

(define (raise-capacity-error! message)
  (raise (list 'ada-exception
               (predefined-exception 'capacity_error)
               message)))

(define (container-check-capacity! vec needed)
  (let* ((type (container-vector-value-type vec))
         (cap (and (container-vector-type? type)
                   (container-vector-type-capacity type))))
    (when (and (number? cap) (> needed cap))
      (raise-capacity-error! "bounded container capacity exceeded"))))

(define (container-specialize-bounded type capacity)
  (if (container-vector-type-bounded? type)
      (make-container-vector-type
       (type-name type)
       (container-vector-type-element type)
       (container-vector-type-index type)
       (container-vector-type-eq type)
       (container-vector-type-first type)
       capacity)
      type))

(define (container-ensure-capacity! storage needed)
  (when (> needed (container-storage-capacity storage))
    (container-storage-set-capacity! storage needed)))

(define (container-set-items! vec items)
  (container-storage-set-items! (container-vector-storage vec) items))

(define (container-check-tampering! vec)
  (when (container-storage-tampered? (container-vector-storage vec))
    (raise-program-error! "container tampering detected")))

(define (container-element-location vec offset info)
  (let* ((storage (container-vector-storage vec))
         (items (container-storage-items storage))
         (n (container-storage-length storage)))
    (if (or (< offset 0) (>= offset n))
        (raise-constraint! "vector index out of range"))
    (container-storage-set-tampered! storage #t)
    (make-location
     (container-info-element-type info) #t
     (lambda () (vector-ref items offset))
     (lambda (v) (vector-set! items offset (copy-value v))))))

(define (container-info-from-vector vec)
  (let ((vt (container-vector-value-type vec)))
    (container-info vt #f (container-vector-type-index vt)
                    (container-vector-type-element vt)
                    (container-vector-type-first vt)
                    #f #f #f)))

(define (container-key-offset key info)
  (cond
    ((container-cursor-value? key)
     (if (not (container-cursor-storage key))
         -1
         (container-cursor-index key)))
    ((exact-integer-value? key)
     (- key (container-info-first-index info)))
    (else (ada-internal-error "expected Cursor or vector index"))))


(define (container-callback-procedure value)
  (cond ((and (access-value? value) (not (null-access? value)))
         (location-get (access-value-cell value)))
        (else value)))

(define (container-call-location callback location env)
  (hook-invoke *container-call-location-hook* callback location env))

(define (container-call-map-process callback key-location element-location env)
  (hook-invoke *container-call-map-process-hook*
               callback key-location element-location env))

(define (container-broad-params info)
  (let ((vector-type (container-info-vector-type info))
        (cursor-type (container-info-cursor-type info))
        (index-type (container-info-index-type info))
        (element-type (container-info-element-type info)))
    (list (list 'container 'in-out vector-type #t)
          (list 'position 'in cursor-type #t)
          (list 'index 'in index-type #t)
          (list 'new_item 'in element-type #t)
          (list 'before 'in cursor-type #t)
          (list 'count 'in index-type #t)
          (list 'item 'in element-type #t)
          (list 'source 'in vector-type #t)
          (list 'length 'in index-type #t)
          (list 'capacity 'in index-type #t)
          (list 'i 'in index-type #t)
          (list 'j 'in index-type #t)
          (list 'start 'in cursor-type #t)
          (list 'process 'in #f #t)
          (list 'target 'in-out vector-type #t))))

(define (map-set-out! expr env value)
  (when expr
    (let ((loc (container-eval-lvalue expr env)))
      (when (and loc (location-mutable? loc))
        (location-set! loc value)))))

(define (container-eval-inout-lvalue expr env)
  ;; Evaluate EXPR as an lvalue.  A non-variable target is reported by the
  ;; evaluator as an ada-error; return #f for that.  An Ada exception raised
  ;; while evaluating the actual itself is a genuine user error and propagates.
  (guard (e ((and (pair? e) (eq? (car e) 'ada-error)) #f))
    (container-eval-lvalue expr env)))

(define (container-set-inout! expr env value)
  ;; Assign VALUE to the in-out actual EXPR.  A statement call to a container
  ;; procedure requires a variable actual (RM 6.4.1), so an immutable actual
  ;; (a constant cursor) is rejected instead of being silently ignored.
  ;; Function-form calls pass a value, not a variable, and only write when
  ;; EXPR denotes a mutable object.
  (when expr
    (let ((loc (container-eval-inout-lvalue expr env)))
      ;; Only a procedure-call statement has an in out actual. Function-form
      ;; calls pass a value and must not write back to their argument.
      (cond ((and *statement-call* loc (location-mutable? loc))
             (location-set! loc value))
            (*statement-call*
             (raise-program-error!
              "actual for in out parameter must be a variable"))
            (else #f)))))


(define (container-sort-less? comparator a b)
  (let ((op (case comparator
              ((>) >) ((<) <) ((>=) >=) ((<=) <=) ((=) =) (else <))))
    (compare-values a b op)))


(define (container-reference-value? value)
  (and (record-value? value)
       (let* ((type (record-value-type value))
              (name (symbol->string (type-name type))))
         (or (string-suffix? ".reference_type" name)
             (string-suffix? ".constant_reference_type" name)))))

(define (container-reference-location value)
  (let ((field (record-field-location value 'element)))
    (access-value-cell (location-get field))))

(define (container-iterator? value)
  (and (vector? value) (>= (vector-length value) 4)
       (eq? (vector-ref value 0) 'container-vector-iterator)))

(define (container-vector-iterator-cursor-type iter)
  (container-info-cursor-type (vector-ref iter 1)))

(define (container-iterator-begin! iterator)
  (let* ((info (vector-ref iterator 1))
         (vec (vector-ref iterator 2))
         (storage (container-vector-storage vec)))
    (if (container-info-locks-storage? info)
        (let ((saved (container-storage-tampered? storage)))
          (container-storage-set-tampered! storage #t)
          (list storage saved))
        #f)))

(define (container-iterator-end! token)
  (when token
    (container-storage-set-tampered! (car token) (cadr token))))

))
