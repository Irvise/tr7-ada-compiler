;;; Ada.Containers facade: sequence/map/set/key/tree/queue/holder coordination and dispatch.
(define-library (tr7-ada containers)
  (export container-check-assignment-tamper! container-concat-values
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
  (import (scheme base)
          (scheme char)
          (tr7-ada util)
          (tr7-ada state)
          (tr7-ada values)
          (tr7-ada types)
          (tr7-ada names)
          (tr7-ada env)
          (tr7-ada simple-packages)
          (tr7-ada runtime-values)
          (tr7-ada container-support)
          (tr7-ada container-sequences)
          (tr7-ada container-maps)
          (tr7-ada container-sets)
          (tr7-ada container-keys)
          (tr7-ada container-trees)
          (tr7-ada container-queues)
          (tr7-ada container-holders)
          )
  (begin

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
                       (and (>= idx 0) (< idx (vector-length items))
                            (vector-ref items idx))))))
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
         (n (vector-length items))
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
                            (vector-ref items offset))
                           acc))))))
      ((list-info-for-type vt)
       (let loop ((i (if reverse? (- n 1) 0)) (acc '()))
         (if (or (and reverse? (< i 0)) (and (not reverse?) (>= i n)))
             (reverse acc)
             (let ((offset i))
               (loop (+ i (if reverse? -1 1))
                     (cons (list-node-location
                            (vector-ref items offset))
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
                             (lambda () (vector-ref items offset))
                             (lambda (v) (vector-set! items offset (copy-value v))))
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
                 (list-node-index items (list-cursor-node start))
                 (container-cursor-index start)))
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
                              (list-cursor-at vec (vector-ref items offset) info)
                              (container-cursor-at vec offset info))
                          acc)))))))

(define (execute-container-op op info arg-asts caller-env)
  (let ((result (or (try-execute-sequence-container-op
                     op info arg-asts caller-env)
                    (try-execute-map-container-op
                     op info arg-asts caller-env)
                    (try-execute-set-container-op
                     op info arg-asts caller-env)
                    (try-execute-keys-container-op
                     op info arg-asts caller-env)
                    (try-execute-queue-container-op
                     op info arg-asts caller-env)
                    (try-execute-holder-container-op
                     op info arg-asts caller-env)
                    (try-execute-tree-container-op
                     op info arg-asts caller-env))))
    (if result
        (cdr result)
        (ada-internal-error
         (string-append "unsupported container operation "
                        (symbol->string op))))))

(set-runtime-values-hooks!
 (lambda (a b) (tree-container-value-equal? a b)))

))
