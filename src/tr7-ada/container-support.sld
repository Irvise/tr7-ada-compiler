;;; Shared container infrastructure: evaluator callbacks, metadata accessors,
;;; tamper tracking, and registry lookups.
(define-library (tr7-ada container-support)
  (export
    set-container-evaluators!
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
    container-call-location-callback
    container-call-map-process-callback
    container-callback-procedure
    container-call-location
    container-broad-params
    map-set-out!
    container-sort-less?)
  (import (scheme base)
          (scheme char)
          (tr7-ada util)
          (tr7-ada values)
          (tr7-ada types)
          (tr7-ada runtime-values))
  (begin

(define *container-eval-expr* #f)
(define *container-eval-lvalue* #f)
(define *container-default-value* #f)
(define *container-call-location* #f)
(define *container-call-map-process* #f)
(define *container-eval-expr-typed* #f)
(define *container-current-task* #f)
(define *container-queue-yield* #f)
(define *container-queue-wake* #f)

(define (container-current-task-value)
  (and *container-current-task* (*container-current-task*)))

(define (container-call-location-callback)
  *container-call-location*)

(define (container-call-map-process-callback)
  *container-call-map-process*)

(define (set-container-evaluators! eval-expr eval-lvalue default-value . call)
  (set! *container-eval-expr* eval-expr)
  (set! *container-eval-lvalue* eval-lvalue)
  (set! *container-default-value* default-value)
  (when (pair? call) (set! *container-call-location* (car call)))
  (when (and (pair? call) (pair? (cdr call)))
    (set! *container-call-map-process* (cadr call)))
  (when (and (pair? call) (pair? (cdr call)) (pair? (cddr call)))
    (set! *container-eval-expr-typed* (caddr call)))
  (when (and (pair? call) (pair? (cdr call)) (pair? (cddr call))
             (pair? (cdddr call)))
    (set! *container-current-task* (cadddr call)))
  (when (and (pair? call) (pair? (cdr call)) (pair? (cddr call))
             (pair? (cdddr call)) (pair? (cdr (cddddr call))))
    (set! *container-queue-yield* (car (cddddr call))))
  (when (and (pair? call) (pair? (cdr call)) (pair? (cddr call))
             (pair? (cdddr call)) (pair? (cdr (cddddr call)))
             (pair? (cddr (cddddr call))))
    (set! *container-queue-wake* (cadr (cddddr call)))))

(define (container-eval-expr expr env)
  (*container-eval-expr* expr env))

(define (container-eval-expr-typed expr env type)
  (*container-eval-expr-typed* expr env type))

(define (container-eval-lvalue expr env)
  (*container-eval-lvalue* expr env))

(define (container-default-value type)
  (*container-default-value* type))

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

(define (container-registry-register! registry name info)
  (let ((entry (assq name registry)))
    (if entry
        (begin (set-cdr! entry info) registry)
        (cons (cons name info) registry))))

(define (container-registry-ref registry name)
  (let ((entry (assq name registry)))
    (and entry (cdr entry))))

(define (container-registry-info-for-type registry type)
  (let loop ((entries registry))
    (cond ((null? entries) #f)
          ((and (container-vector-type? type)
                (eq? (type-name (container-info-vector-type (cdar entries)))
                     (type-name type)))
           (cdar entries))
          (else (loop (cdr entries))))))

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
  (vector-length (container-items vec)))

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
         (n (vector-length items)))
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
  ((container-call-location-callback) callback location env))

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


(define (container-sort-less? comparator a b)
  (let ((op (case comparator
              ((>) >) ((<) <) ((>=) >=) ((<=) <=) ((=) =) (else <))))
    (compare-values a b op)))

))
