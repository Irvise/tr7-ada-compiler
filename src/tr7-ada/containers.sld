;;; Ada.Containers facade: sequence/map/set/key/tree/queue/holder coordination and dispatch.
(define-library (tr7-ada containers)
  (export container-check-assignment-tamper! container-concat-values
          reset-container-state!
          container-for-of-begin! container-for-of-end!
          container-iterator-begin! container-iterator-end!
          container-iterator? container-preserve-assignment!
          container-reference-location container-reference-value?
          container-set-binary-op container-take-pending-wakes!
          container-vector-for-of-locations container-vector-index-location
          container-vector-index-value container-vector-iterator-cursor-type
          container-vector-iterator-cursors execute-container-op
          install-bounded-hashed-maps-package!
          install-bounded-hashed-sets-package! install-bounded-list-package!
          install-bounded-maps-package! install-bounded-sets-package!
          install-bounded-vectors-package! install-generic-keys-package!
          install-hashed-maps-package! install-hashed-sets-package!
          install-holder-package! install-list-package!
          install-ordered-maps-package! install-ordered-sets-package!
          install-queue-interface-package! install-queue-package!
          install-tree-package! install-vector-sorting-package!
          install-vectors-package! queue-interface-element-type
          set-container-hooks! tree-initialize-container!)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) ada-internal-error)
          (only (tr7-ada values) exact-integer-value? location-get make-location raise-constraint!)
          (only (tr7-ada types) container-cursor-index container-cursor-storage container-cursor-value? container-items-ref container-items-set! container-storage-items container-storage-set-tampered! container-storage-tampered? container-vector-storage container-vector-type-element container-vector-value-type container-vector-value?)
          (only (tr7-ada runtime-values) copy-value set-runtime-values-hooks!)
          (only (tr7-ada container-support) container-element-location container-info-from-vector container-info-kind container-items container-iterator-begin! container-iterator-end! container-iterator? container-key-offset container-length container-reference-location container-reference-value? container-vector-iterator-cursor-type set-container-hooks!)
          (only (tr7-ada container-sequences) container-concat-values container-cursor-at container-cursor-current-offset install-bounded-list-package! install-bounded-vectors-package! install-list-package! install-vector-sorting-package! install-vectors-package! list-cursor-at list-cursor-node list-info-for-container list-info-for-type list-items list-node-index list-node-location try-execute-sequence-container-op)
          (only (tr7-ada container-lists) reset-list-state!)
          (only (tr7-ada container-vectors) reset-vector-state!)
          (only (tr7-ada container-maps) install-bounded-hashed-maps-package! install-bounded-maps-package! install-hashed-maps-package! install-ordered-maps-package! map-info-for-container map-info-for-type map-map-key-location map-node-element-location reset-map-state! try-execute-map-container-op)
          (only (tr7-ada container-sets) container-set-binary-op install-bounded-hashed-sets-package! install-bounded-sets-package! install-hashed-sets-package! install-ordered-sets-package! try-execute-set-container-op)
          (only (tr7-ada container-keys) install-generic-keys-package! try-execute-keys-container-op)
          (only (tr7-ada container-trees) container-preserve-assignment! install-tree-package! reset-tree-state! tree-alive-node-at tree-container-value-equal? tree-cursor-at tree-descendant-ids tree-info-for-container tree-info-for-type tree-initialize-container! tree-mark-ref-tampered! tree-node-from-cursor tree-node-value-location try-execute-tree-container-op)
          (only (tr7-ada container-queues) container-take-pending-wakes! install-queue-interface-package! install-queue-package! queue-interface-element-type reset-queue-state! try-execute-queue-container-op)
          (only (tr7-ada container-holders) container-check-assignment-tamper! install-holder-package! reset-holder-state! try-execute-holder-container-op)
          )
  (begin

(define (reset-container-state!)
  (reset-holder-state!)
  (reset-map-state!)
  (reset-tree-state!)
  (reset-queue-state!)
  (reset-list-state!)
  (reset-vector-state!)
  #t)

(define (container-vector-index-location vec key)
  (cond
    ((and (container-vector-value? vec)
          (map-info-for-container vec))
     (map-map-key-location vec key))
    ((and (container-vector-value? vec)
          (list-info-for-container vec))
     (let ((node (if (container-cursor-value? key)
                     (list-cursor-node key)
                     (let* ((items (list-items vec))
                            (idx (if (exact-integer-value? key)
                                     key -1)))
                       (and (>= idx 0) (< idx (container-length vec))
                            (container-items-ref items idx))))))
       (if (not node)
           (raise-constraint! "list index does not designate an element")
           (list-node-location node))))
    ((and (container-vector-value? vec)
          (tree-info-for-container vec))
     (let* ((info (tree-info-for-container vec))
            (storage (container-vector-storage vec))
            (cursor key))
       (unless (and (container-cursor-value? cursor)
                    (container-cursor-storage cursor)
                    (eq? (container-cursor-storage cursor) storage))
         (raise-constraint! "tree index is not a cursor for this tree"))
       (let ((node (tree-node-from-cursor cursor info)))
         (tree-mark-ref-tampered! storage)
         (tree-node-value-location node))))
    (else
     (let* ((info (container-info-from-vector vec))
            (offset (container-key-offset key info)))
       (container-element-location vec offset info)))))

(define (container-vector-index-value vec key)
  (cond
    ((and (container-vector-value? vec)
          (map-info-for-container vec))
     (copy-value (location-get (map-map-key-location vec key))))
    ((and (container-vector-value? vec)
          (list-info-for-container vec))
     (copy-value (location-get (container-vector-index-location vec key))))
    ((and (container-vector-value? vec)
          (tree-info-for-container vec))
     (copy-value (location-get (container-vector-index-location vec key))))
    (else (location-get (container-vector-index-location vec key)))))

(define (container-for-of-begin! vec)
  (let ((storage (container-vector-storage vec)))
    (if (or (map-info-for-container vec)
            (tree-info-for-container vec))
        (let ((saved (container-storage-tampered? storage)))
          (container-storage-set-tampered! storage #t)
          (list storage saved))
        #f)))

(define (container-for-of-end! token)
  (when token
    (container-storage-set-tampered! (car token) (cadr token))))

(define (container-vector-for-of-locations vec reverse?)
  (let* ((storage (container-vector-storage vec))
         (items (container-storage-items storage))
         (n (container-length vec))
         (vt (container-vector-value-type vec))
         (elem-type (container-vector-type-element vt)))
    (if (not (map-info-for-type vt))
        (container-storage-set-tampered! storage #t))
    (cond
      ((map-info-for-type vt)
       (let loop ((i (if reverse? (- n 1) 0)) (acc '()))
         (if (or (and reverse? (< i 0)) (and (not reverse?) (>= i n)))
             (reverse acc)
             (let ((offset i))
               (loop (+ i (if reverse? -1 1))
                     (cons (map-node-element-location
                            (container-items-ref items offset))
                           acc))))))
      ((list-info-for-type vt)
       (let loop ((i (if reverse? (- n 1) 0)) (acc '()))
         (if (or (and reverse? (< i 0)) (and (not reverse?) (>= i n)))
             (reverse acc)
             (let ((offset i))
               (loop (+ i (if reverse? -1 1))
                     (cons (list-node-location
                            (container-items-ref items offset))
                           acc))))))
      ((tree-info-for-type vt)
       (let* ((ids (tree-descendant-ids vec))
              (ordered (if reverse? (reverse ids) ids)))
         (map (lambda (id)
                (let ((node (tree-alive-node-at vec id)))
                  (if node
                      (tree-node-value-location node)
                      (raise-constraint! "stale tree iterator element"))))
              ordered)))
      (else
        (let loop ((i (if reverse? (- n 1) 0)) (acc '()))
          (if (or (and reverse? (< i 0)) (and (not reverse?) (>= i n)))
              (reverse acc)
              (let ((offset i))
                (loop (+ i (if reverse? -1 1))
                      (cons (make-location
                             elem-type #t
                             (lambda () (container-items-ref items offset))
                             (lambda (v) (container-items-set! items offset (copy-value v))))
                            acc)))))))))

(define (container-vector-iterator-cursors iter reverse?)
  (let* ((info (vector-ref iter 1))
         (vec (vector-ref iter 2))
         (start (vector-ref iter 3))
         (n (container-length vec))
         (kind (container-info-kind info))
         (is-list? (eq? kind 'list))
         (is-tree? (eq? kind 'tree))
         (items (container-items vec))
         (tree-ids (and is-tree?
                        (if (>= (vector-length iter) 5)
                            (vector-ref iter 4)
                            (tree-descendant-ids vec))))
         (start-offset
          (cond
            ((and (container-cursor-value? start)
                  (container-cursor-storage start))
             (if is-list?
                 (list-node-index items (list-cursor-node start) (container-length vec))
                 (container-cursor-current-offset start)))
            ((container-cursor-value? start) -1)
            (reverse? (- n 1))
            (else 0))))
    (if is-tree?
        (map (lambda (id) (tree-cursor-at vec id info))
             (if reverse? (reverse tree-ids) tree-ids))
        (let loop ((offset start-offset) (acc '()))
          (if (or (not offset) (< offset 0) (>= offset n))
              (reverse acc)
              (loop (+ offset (if reverse? -1 1))
                    (cons (if is-list?
                              (list-cursor-at vec (container-items-ref items offset) info)
                              (container-cursor-at vec offset info))
                          acc)))))))

(define *container-dispatchers*
  (list try-execute-sequence-container-op
        try-execute-map-container-op
        try-execute-set-container-op
        try-execute-keys-container-op
        try-execute-queue-container-op
        try-execute-holder-container-op
        try-execute-tree-container-op))

(define (execute-container-op op info arg-asts caller-env)
  (let loop ((dispatchers *container-dispatchers*)
             (result #f))
    (if (or result (null? dispatchers))
        (if result
            (cdr result)
            (ada-internal-error
             (string-append "unsupported container operation "
                            (symbol->string op))))
        (loop (cdr dispatchers)
              (or result ((car dispatchers) op info arg-asts caller-env))))))

(set-runtime-values-hooks!
 (lambda (a b) (tree-container-value-equal? a b)))

))
