;;; Doubly-linked list container operations and package installers.
(define-library (tr7-ada container-lists)
  (export install-bounded-list-package!
          install-list-package!
          list-info-for-container
          list-info-for-type
          list-items
          list-node-location
          list-op-append
          list-op-assign
          list-op-clear
          list-op-contains
          list-op-copy
          list-op-delete
          list-op-delete-first
          list-op-delete-last
          list-op-element
          list-op-find
          list-op-first
          list-op-first-element
          list-op-has-element
          list-op-insert
          list-op-is-empty
          list-op-iterate
          list-op-last
          list-op-last-element
          list-op-length
          list-op-move
          list-op-next
          list-op-prepend
          list-op-previous
          list-op-query
          list-op-reference
          list-op-replace
          list-op-reverse
          list-op-sort-is-sorted
          list-op-sort-merge
          list-op-sort-sort
          list-op-splice
          list-op-swap
          list-op-swap-links
          list-package-info
          reset-list-state!)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) caddr)
          (only (tr7-ada values) location-get location-set! make-cell make-procedure raise-constraint! type-name)
          (only (tr7-ada types) container-cursor-storage container-cursor-value? container-items-ref container-storage-ensure-backing! container-storage-items container-storage-length container-storage-set-length! container-storage-set-tampered! container-storage-tampered? container-vector-storage make-access-type make-container-cursor-type make-container-storage make-container-vector-type make-container-vector-value make-record-type make-record-value record-field-location)
          (only (tr7-ada env) define-object! define-proc! define-type! lookup-type mirror-package! register-package-frame!)
          (only (tr7-ada simple-packages) mark-tagged-type!)
          (only (tr7-ada runtime-values) copy-value value-equal?)
          (only (tr7-ada container-support) container-arg-expr container-broad-params container-call-location container-callback-procedure container-check-capacity! container-check-tampering! container-ensure-capacity! container-eval-expr container-eval-lvalue container-info container-info-cursor-type container-info-element-access-type container-info-element-type container-info-vector-type container-items container-length container-named-expr container-positional-exprs container-reference-type container-registry-info-for-container container-registry-info-for-type container-registry-ref container-registry-register! container-set-inout! container-set-items! container-sort-less? container-vector-expr make-container-reference)
          (only (tr7-ada container-sequence-core) container-info-comparator container-info-node-type container-make-slot-value list-cursor-at list-cursor-node list-no-element list-node-index)
          )
  (begin

(define *list-package-registry* '())

(define (reset-list-state!)
  (set! *list-package-registry* '()))

(define (register-list-package! name info)
  (set! *list-package-registry*
        (container-registry-register! *list-package-registry* name info)))

(define (list-package-info name)
  (container-registry-ref *list-package-registry* name))

(define (list-info-for-container vec)
  (container-registry-info-for-container *list-package-registry* vec))

(define (list-info-for-type type)
  (container-registry-info-for-type *list-package-registry* type))

(define (list-node-type info) (container-info-node-type info))

(define (list-node-value node)
  (location-get (record-field-location node 'value)))

(define (list-node-set-value! node value)
  (location-set! (record-field-location node 'value) (copy-value value)))

(define (list-node-location node)
  (record-field-location node 'value))

(define (list-make-node info value)
  (let* ((ntype (list-node-type info))
         (etype (container-info-element-type info)))
    (make-record-value ntype
                       (list (cons 'value (make-cell etype #t (copy-value value)))))))

(define (list-items vec) (container-items vec))

(define (list-length vec) (container-length vec))

(define (list-valid-node? vec node)
  (and node (list-node-index (list-items vec) node (container-length vec)) #t))

(define (list-cursor-live? cursor)
  (and (container-cursor-value? cursor)
       (container-cursor-storage cursor)
       (let* ((storage (container-cursor-storage cursor))
              (node (list-cursor-node cursor))
              (items (container-storage-items storage)))
         (and node (list-node-index items node
                                    (container-storage-length storage)) #t))))

(define (list-copy-node info node)
  (list-make-node info (list-node-value node)))

(define (list-copy-items info vec)
  (let* ((old (list-items vec))
         (n (container-length vec))
         (new (make-vector n)))
    (let loop ((i 0))
      (when (< i n)
        (vector-set! new i (list-copy-node info (vector-ref old i)))
        (loop (+ i 1))))
    new))

(define (list-set-items! vec items)
  (container-set-items! vec items))

(define (list-insert-nodes! vec index nodes)
  (let* ((storage (container-vector-storage vec))
         (n (container-storage-length storage))
         (m (vector-length nodes))
         (index (max 0 (min index n))))
    (container-storage-ensure-backing! storage (+ n m))
    (let ((items (container-storage-items storage)))
      (let loop ((i (- n 1)))
        (when (>= i index)
          (vector-set! items (+ i m) (vector-ref items i))
          (loop (- i 1))))
      (let loop ((i 0))
        (when (< i m)
          (vector-set! items (+ index i) (vector-ref nodes i))
          (loop (+ i 1))))
      (container-storage-set-length! storage (+ n m))
      (container-ensure-capacity! storage (+ n m)))))

(define (list-delete-range! vec index count)
  (let* ((storage (container-vector-storage vec))
         (n (container-storage-length storage))
         (index (max 0 (min index n)))
         (count (max 0 (min count (- n index)))))
    (when (> count 0)
      (let* ((items (container-storage-items storage))
             (new-length (- n count)))
        (let loop ((i index) (j (+ index count)))
          (when (< j n)
            (vector-set! items i (vector-ref items j))
            (loop (+ i 1) (+ j 1))))
        (let loop ((i new-length))
          (when (< i n)
            (vector-set! items i #f)
            (loop (+ i 1))))
        (container-storage-set-length! storage new-length)))))

(define (list-before-index args info env vec)
  (let ((expr (container-arg-expr args 'before 1)))
    (if (not expr)
        (list-length vec)
        (let ((value (container-eval-expr expr env)))
          (cond ((container-cursor-value? value)
                 (if (or (not (container-cursor-storage value))
                         (not (list-valid-node? vec (list-cursor-node value))))
                     (list-length vec)
                     (list-node-index (list-items vec) (list-cursor-node value)
                                     (container-length vec))))
                (else (list-length vec)))))))

(define (list-op-prepend-core args info env prepend?)
  (let* ((vec (container-vector-expr args env))
         (expr (container-arg-expr args 'new_item 1))
         (value (container-eval-expr expr env))
         (count-expr (or (container-named-expr args 'count)
                         (container-arg-expr args 'count 2)))
         (count (max 0 (if count-expr (container-eval-expr count-expr env) 1)))
         (storage (container-vector-storage vec))
         (n (container-storage-length storage)))
    (container-check-tampering! vec)
    (container-check-capacity! vec (+ n count))
    (container-storage-ensure-backing! storage (+ n count))
    (let ((items (container-storage-items storage)))
      (if prepend?
          (begin
            (let loop ((i (- n 1)))
              (when (>= i 0)
                (vector-set! items (+ i count) (vector-ref items i))
                (loop (- i 1))))
            (let loop ((i 0))
              (when (< i count)
                (vector-set! items i (list-make-node info value))
                (loop (+ i 1)))))
          (let loop ((i 0))
            (when (< i count)
              (vector-set! items (+ n i) (list-make-node info value))
              (loop (+ i 1)))))
      (container-storage-set-length! storage (+ n count))
      (container-ensure-capacity! storage (+ n count)))
    #f))

(define (list-op-prepend args info env) (list-op-prepend-core args info env #t))

(define (list-op-append args info env) (list-op-prepend-core args info env #f))

(define (list-op-length args info env) (list-length (container-vector-expr args env)))

(define (list-op-is-empty args info env) (= (list-length (container-vector-expr args env)) 0))

(define (list-op-first args info env)
  (let* ((vec (container-vector-expr args env)) (items (list-items vec))
         (n (list-length vec)))
    (list-cursor-at vec (and (> n 0) (vector-ref items 0)) info)))

(define (list-op-last args info env)
  (let* ((vec (container-vector-expr args env)) (items (list-items vec))
         (n (list-length vec)))
    (list-cursor-at vec (and (> n 0) (vector-ref items (- n 1))) info)))

(define (list-op-first-element args info env)
  (let* ((vec (container-vector-expr args env)) (items (list-items vec)))
    (if (= (list-length vec) 0)
        (raise-constraint! "First_Element on empty list")
        (copy-value (list-node-value (vector-ref items 0))))))

(define (list-op-last-element args info env)
  (let* ((vec (container-vector-expr args env)) (items (list-items vec))
         (n (list-length vec)))
    (if (= n 0) (raise-constraint! "Last_Element on empty list")
        (copy-value (list-node-value (vector-ref items (- n 1)))))))

(define (list-op-element args info env)
  (let* ((pos-expr (container-arg-expr args 'position 0))
         (cursor (container-eval-expr pos-expr env)))
    (if (not (list-cursor-live? cursor))
        (raise-constraint! "Element applied to No_Element")
        (copy-value (list-node-value (list-cursor-node cursor))))))

(define (list-op-clear args info env)
  (let ((vec (container-vector-expr args env)))
    (list-set-items! vec (make-vector 0))
    (container-storage-set-tampered! (container-vector-storage vec) #f)
    #f))

(define (list-op-next args info env reverse?)
  (let* ((expr (container-arg-expr args 'position 0))
         (cursor (container-eval-expr expr env))
         (node (and (container-cursor-value? cursor) (list-cursor-node cursor)))
         (storage (and (container-cursor-value? cursor) (container-cursor-storage cursor)))
         (vec (and storage (make-container-vector-value (container-info-vector-type info) storage)))
         (items (and vec (list-items vec)))
         (n (and vec (list-length vec)))
         (result (if (and items node)
                     (let ((idx (list-node-index items node n)))
                       (if idx
                           (let ((new-idx (+ idx (if reverse? -1 1))))
                             (if (and (>= new-idx 0) (< new-idx n))
                                 (list-cursor-at vec (vector-ref items new-idx) info)
                                 (list-no-element info)))
                           (list-no-element info)))
                     (list-no-element info))))
    (container-set-inout! expr env result)
    result))

(define (list-op-previous args info env) (list-op-next args info env #t))

(define (list-op-has-element args info env)
  (let* ((expr (container-arg-expr args 'position 0))
         (cursor (container-eval-expr expr env)))
    (list-cursor-live? cursor)))

(define (list-op-replace args info env)
  (let* ((vec (container-vector-expr args env))
         (pos-expr (container-arg-expr args 'position 1))
         (cursor (container-eval-expr pos-expr env))
         (node (and (container-cursor-value? cursor) (list-cursor-node cursor)))
         (item (container-eval-expr (container-arg-expr args 'new_item 2) env)))
    (container-check-tampering! vec)
    (when (not (and node
                    (container-cursor-storage cursor)
                    (eq? (container-cursor-storage cursor)
                         (container-vector-storage vec))
                    (list-valid-node? vec node)))
      (raise-constraint! "Replace_Element invalid cursor"))
    (list-node-set-value! node item)
    #f))

(define (list-op-query args info env)
  (let* ((pos-expr (container-arg-expr args 'position 0))
         (cursor (container-eval-expr pos-expr env))
         (node (and (container-cursor-value? cursor) (list-cursor-node cursor)))
         (storage (and (container-cursor-value? cursor) (container-cursor-storage cursor)))
         (vec (and storage (make-container-vector-value (container-info-vector-type info) storage)))
         (callback (container-callback-procedure
                    (container-eval-expr (container-arg-expr args 'process 2) env)))
         (saved (and storage (container-storage-tampered? storage))))
    (when (not (and node storage vec (list-valid-node? vec node)))
      (raise-constraint! "Query/Update_Element No_Element"))
    (container-storage-set-tampered! storage #t)
    (guard (e (#t (container-storage-set-tampered! storage saved) (raise e)))
      (container-call-location callback (list-node-location node) env))
    (container-storage-set-tampered! storage saved)
    #f))

(define (list-op-iterate args info env reverse?)
  (let* ((vec (container-vector-expr args env))
         (storage (container-vector-storage vec))
         (saved (container-storage-tampered? storage))
         (items (list-items vec))
         (n (list-length vec))
         (named-process (container-named-expr args 'process))
         (second-expr (container-arg-expr args 'start 1))
         (second-value (and second-expr (container-eval-expr second-expr env)))
         (is-callback? (or named-process
                           (and second-value
                                (not (container-cursor-value? second-value)))))
         (callback (and is-callback?
                        (container-callback-procedure
                         (if named-process
                             (container-eval-expr named-process env)
                             second-value)))))
    (if is-callback?
        (begin
          (container-storage-set-tampered! storage #t)
          (guard (e (#t (container-storage-set-tampered! storage saved)
                        (raise e)))
            (let loop ((i (if reverse? (- n 1) 0)))
              (when (and (>= i 0) (< i n))
                (let ((cursor (list-cursor-at vec (vector-ref items i) info)))
                  (container-call-location
                   callback
                   (make-cell (container-info-cursor-type info) #f cursor)
                   env))
                (loop (+ i (if reverse? -1 1))))))
          (container-storage-set-tampered! storage saved)
          #f)
        (vector 'container-vector-iterator info vec second-value))))

(define (list-op-reference args info env constant?)
  (let* ((pos-expr (or (container-named-expr args 'position)
                       (container-arg-expr args 'position 0)))
         (cursor (container-eval-expr pos-expr env))
         (node (and (container-cursor-value? cursor)
                    (list-cursor-node cursor)))
         (storage (and (container-cursor-value? cursor)
                       (container-cursor-storage cursor))))
    (when (or (not node) (not storage)
              (not (list-valid-node?
                    (make-container-vector-value
                     (container-info-vector-type info) storage)
                    node)))
      (raise-constraint! "Reference applied to No_Element"))
    (let* ((location (list-node-location node))
           (ref-type (container-reference-type info constant?))
           (access-type (container-info-element-access-type info)))
      (container-storage-set-tampered! storage #t)
      (make-container-reference ref-type access-type location))))

(define (list-op-reverse args info env)
  (let* ((vec (container-vector-expr args env)) (items (list-items vec))
         (n (list-length vec)))
    (container-check-tampering! vec)
    (let loop ((i 0) (j (- n 1)))
      (when (< i j)
        (let ((tmp (vector-ref items i)))
          (vector-set! items i (vector-ref items j))
          (vector-set! items j tmp))
        (loop (+ i 1) (- j 1)))))
  #f)

(define (list-op-copy args info env)
  (let* ((source (container-eval-expr
                  (or (container-named-expr args 'source)
                      (container-arg-expr args 'source 0)) env)))
    (copy-value source)))

(define (list-op-assign args info env)
  (let* ((target (container-vector-expr args env))
         (source (container-eval-expr
                  (or (container-named-expr args 'source)
                      (let ((ps (container-positional-exprs args)))
                        (and (pair? ps) (cadr ps)))) env)))
    (container-check-capacity! target (list-length source))
    (list-set-items! target (list-copy-items info source))
    (container-storage-set-tampered! (container-vector-storage target) #f)
    #f))

(define (list-op-move args info env)
  (let* ((target (container-vector-expr args env))
         (source (container-eval-expr
                  (or (container-named-expr args 'source)
                      (let ((ps (container-positional-exprs args)))
                        (and (pair? ps) (cadr ps)))) env)))
    (container-check-capacity! target (list-length source))
    (list-set-items! target (list-copy-items info source))
    (container-storage-set-tampered! (container-vector-storage target) #f)
    (list-set-items! source (make-vector 0))
    (container-storage-set-tampered! (container-vector-storage source) #f)
    #f))

(define (list-op-insert args info env)
  (let* ((vec (container-vector-expr args env))
         (idx (list-before-index args info env vec))
         (count-expr (container-named-expr args 'count))
         (count (if count-expr (container-eval-expr count-expr env) 1))
         (item-expr (container-named-expr args 'new_item))
         (item (if item-expr
                   (container-eval-expr item-expr env)
                   (container-make-slot-value info env)))
         (nodes (make-vector (max 0 count)))
         (pos-expr (container-named-expr args 'position)))
    (container-check-tampering! vec)
    (container-check-capacity! vec (+ (list-length vec)
                                      (max 0 count)))
    (let loop ((i 0))
      (when (< i (max 0 count))
        (vector-set! nodes i (list-make-node info item))
        (loop (+ i 1))))
    (list-insert-nodes! vec idx nodes)
    (when pos-expr
      (location-set! (container-eval-lvalue pos-expr env)
                     (list-cursor-at vec (and (> count 0) (vector-ref nodes 0)) info)))
    #f))

(define (list-op-swap-links args info env)
  (let* ((vec (container-vector-expr args env))
         (items (list-items vec))
         (i-cursor (container-eval-expr (container-arg-expr args 'i 1) env))
         (j-cursor (container-eval-expr (container-arg-expr args 'j 2) env))
         (inode (list-cursor-node i-cursor))
         (jnode (list-cursor-node j-cursor))
         (n (list-length vec))
         (i (list-node-index items inode n))
         (j (list-node-index items jnode n)))
    (container-check-tampering! vec)
    (when (and i j)
      (let ((tmp (vector-ref items i)))
        (vector-set! items i (vector-ref items j))
        (vector-set! items j tmp)))
    #f))

(define (list-op-swap values? args info env)
  (let* ((vec (container-vector-expr args env))
         (ic (container-eval-expr (container-arg-expr args 'i 1) env))
         (jc (container-eval-expr (container-arg-expr args 'j 2) env))
         (in (list-cursor-node ic)) (jn (list-cursor-node jc)))
    (container-check-tampering! vec)
    (when (not (and (list-cursor-live? ic) (list-cursor-live? jc)
                    (eq? (container-cursor-storage ic)
                         (container-vector-storage vec))
                    (eq? (container-cursor-storage jc)
                         (container-vector-storage vec))))
      (raise-constraint! "Swap invalid cursor"))
    (let ((tmp (list-node-value in)))
      (list-node-set-value! in (list-node-value jn))
      (list-node-set-value! jn tmp))
    #f))

(define (list-op-delete args info env)
  (let* ((vec (container-vector-expr args env))
         (cursor (container-eval-expr (container-arg-expr args 'position 1) env))
         (count-expr (container-named-expr args 'count))
         (count (if count-expr (container-eval-expr count-expr env) 1))
         (idx (list-node-index (list-items vec) (list-cursor-node cursor)
                                (list-length vec))))
    (container-check-tampering! vec)
    (when idx (list-delete-range! vec idx count))
    #f))

(define (list-op-delete-first args info env)
  (let* ((vec (container-vector-expr args env))
         (count-expr (container-named-expr args 'count))
         (count (if count-expr (container-eval-expr count-expr env) 1)))
    (container-check-tampering! vec)
    (list-delete-range! vec 0 count)
    #f))

(define (list-op-delete-last args info env)
  (let* ((vec (container-vector-expr args env))
         (count-expr (container-named-expr args 'count))
         (count (if count-expr (container-eval-expr count-expr env) 1))
         (n (list-length vec)))
    (container-check-tampering! vec)
    (list-delete-range! vec (max 0 (- n count)) count)
    #f))

(define (list-op-find args info env reverse?)
  (let* ((vec (container-vector-expr args env))
         (item (container-eval-expr (container-arg-expr args 'item 1) env))
         (items (list-items vec))
         (n (list-length vec))
         (found #f))
    (let loop ((i (if reverse? (- n 1) 0)))
      (when (and (not found) (>= i 0) (< i n))
        (if (value-equal? (list-node-value (vector-ref items i)) item)
            (set! found (vector-ref items i))
            (loop (+ i (if reverse? -1 1))))))
    (list-cursor-at vec found info)))

(define (list-op-contains args info env)
  (let ((cursor (list-op-find args info env #f)))
    (and (list-cursor-node cursor) #t)))

(define (list-remove-node-from-items items node . count-arg)
  (let* ((n (if (pair? count-arg) (car count-arg) (vector-length items)))
         (idx (list-node-index items node n)))
    (if (not idx)
        items
        (let ((out (make-vector (- n 1))))
          (let loop ((i 0) (k 0))
            (when (< i n)
              (if (= i idx)
                  (loop (+ i 1) k)
                  (begin
                    (vector-set! out k (vector-ref items i))
                    (loop (+ i 1) (+ k 1))))))
          out))))

(define (list-op-splice args info env)
  (let* ((target (container-vector-expr args env))
         (before-cursor (container-eval-expr (container-arg-expr args 'before 1) env))
         (before-node (list-cursor-node before-cursor))
         (target-items (list-items target))
         (target-n (list-length target))
         (source-expr (container-named-expr args 'source))
         (pos-expr (container-named-expr args 'position)))
    (container-check-tampering! target)
    (if (not source-expr)
        ;; Move one element within the same list.
        (let* ((pos-cursor (container-eval-expr pos-expr env))
               (node (list-cursor-node pos-cursor))
               (idx (list-node-index target-items node target-n)))
          (when (and node idx)
            (let* ((without (list-remove-node-from-items target-items node target-n))
                   (without-n (- target-n 1))
                   (insert-idx (or (list-node-index without before-node without-n)
                                   without-n))
                   (n without-n)
                   (result (make-vector (+ n 1))))
              (let loop ((i 0))
                (when (< i insert-idx)
                  (vector-set! result i (vector-ref without i))
                  (loop (+ i 1))))
              (vector-set! result insert-idx node)
              (let loop ((i insert-idx))
                (when (< i n)
                  (vector-set! result (+ i 1) (vector-ref without i))
                  (loop (+ i 1))))
              (list-set-items! target result)))
          #f)
        (let* ((source (container-eval-expr source-expr env))
               (source-items (list-items source))
               (source-n (list-length source))
               (before-idx (or (list-node-index target-items before-node target-n)
                               target-n))
               (moved
                (if pos-expr
                    (let* ((pc (container-eval-expr pos-expr env))
                           (node (list-cursor-node pc)))
                      (if (and node (list-node-index source-items node source-n))
                          (begin
                            (list-set-items!
                             source
                             (list-remove-node-from-items source-items node source-n))
                            (vector node))
                          (make-vector 0)))
                    (let ((copy (make-vector source-n)))
                      (let loop ((i 0))
                        (when (< i source-n)
                          (vector-set! copy i
                                       (container-items-ref (list-items source) i))
                          (loop (+ i 1))))
                      copy)))
               (m (vector-length moved)))
          (container-check-tampering! source)
          (container-check-capacity! target (+ target-n m))
          (if (not pos-expr)
              (list-set-items! source (make-vector 0)))
          (let ((new-target (make-vector (+ target-n m))))
            (let loop ((i 0))
              (when (< i before-idx)
                (vector-set! new-target i (vector-ref target-items i))
                (loop (+ i 1))))
            (let loop ((i 0))
              (when (< i m)
                (vector-set! new-target (+ before-idx i) (vector-ref moved i))
                (loop (+ i 1))))
            (let loop ((i before-idx))
              (when (< i target-n)
                (vector-set! new-target (+ i m) (vector-ref target-items i))
                (loop (+ i 1))))
            (list-set-items! target new-target))
          #f))))

(define (list-op-sort-is-sorted args info env)
  (let* ((vec (container-vector-expr args env))
         (items (list-items vec))
         (n (list-length vec))
         (less (container-info-comparator info)))
    (let loop ((i 1))
      (cond ((>= i n) #t)
            ((container-sort-less? less
                                   (list-node-value (vector-ref items i))
                                   (list-node-value (vector-ref items (- i 1))))
             #f)
            (else (loop (+ i 1)))))))

(define (list-op-sort-sort args info env)
  (let* ((vec (container-vector-expr args env))
         (items (list-items vec))
         (n (list-length vec))
         (less (container-info-comparator info)))
    (container-check-tampering! vec)
    (let loop ((i 1))
      (when (< i n)
        (let inner ((j i))
          (when (and (> j 0)
                     (container-sort-less? less
                                           (list-node-value (vector-ref items j))
                                           (list-node-value (vector-ref items (- j 1)))))
            (let ((tmp (vector-ref items j)))
              (vector-set! items j (vector-ref items (- j 1)))
              (vector-set! items (- j 1) tmp))
            (inner (- j 1))))
        (loop (+ i 1))))
    #f))

(define (list-op-sort-merge args info env)
  (let* ((target (container-eval-expr
                  (or (container-named-expr args 'target)
                      (container-named-expr args 'container)
                      (let ((ps (container-positional-exprs args)))
                        (and (pair? ps) (car ps)))) env))
         (source (container-eval-expr
                  (or (container-named-expr args 'source)
                      (let ((ps (container-positional-exprs args)))
                        (and (pair? ps) (pair? (cdr ps)) (cadr ps)))) env))
         (less (container-info-comparator info))
         (a (list-items target)) (b (list-items source))
         (na (list-length target)) (nb (list-length source))
         (out (make-vector (+ na nb))))
    (container-check-tampering! target)
    (container-check-tampering! source)
    (container-check-capacity! target (+ na nb))
    (let loop ((i 0) (j 0) (k 0))
      (cond
        ((and (< i na) (< j nb))
         (if (container-sort-less? less (list-node-value (vector-ref b j))
                                   (list-node-value (vector-ref a i)))
             (begin (vector-set! out k (vector-ref b j)) (loop i (+ j 1) (+ k 1)))
             (begin (vector-set! out k (vector-ref a i)) (loop (+ i 1) j (+ k 1)))))
        ((< i na) (vector-set! out k (vector-ref a i)) (loop (+ i 1) j (+ k 1)))
        ((< j nb) (vector-set! out k (vector-ref b j)) (loop i (+ j 1) (+ k 1)))
        (else
         (list-set-items! target out)
         (list-set-items! source (make-vector 0)))))
    #f))

(define (install-list-package! name frame env element-type . bounded-arg)
  (let* ((bounded? (and (pair? bounded-arg) (car bounded-arg)))
         (pkg (symbol->string name))
         (index-type (lookup-type 'integer env))
         (list-type (make-container-vector-type
                     (string->symbol (string-append pkg ".list"))
                     element-type index-type #f 0
                     (if bounded? 'bounded #f)))
         (cursor-type (make-container-cursor-type
                       (string->symbol (string-append pkg ".cursor"))
                       list-type))
         (element-access-type
          (make-access-type
           (string->symbol (string-append pkg ".element_access"))
           element-type))
         (constant-ref-type
          (make-record-type
           (string->symbol (string-append pkg ".constant_reference_type"))
           (list (list 'element element-access-type))))
         (ref-type
          (make-record-type
           (string->symbol (string-append pkg ".reference_type"))
           (list (list 'element element-access-type))))
         (node-type (make-record-type
                     (string->symbol (string-append pkg ".node"))
                     (list (list 'value element-type))))
         (info (append (container-info list-type cursor-type index-type
                                       element-type 0 constant-ref-type
                                       ref-type element-access-type)
                       (list 'list node-type)))
         (params (container-broad-params info))
         (bool-type (lookup-type 'boolean env)))
    (mark-tagged-type! (type-name list-type) #f)
    (mark-tagged-type! (type-name cursor-type) #f)
    (define-type! 'list list-type (list frame))
    (define-type! 'cursor cursor-type (list frame))
    (define-type! 'constant_reference_type constant-ref-type (list frame))
    (define-type! 'reference_type ref-type (list frame))
    (define-object! 'empty_list
                    (make-cell list-type #f
                               (make-container-vector-value
                                list-type (make-container-storage 0 (make-vector 0))))
                    (list frame))
    (define-object! 'no_element
                    (make-cell cursor-type #f (list-no-element info))
                    (list frame))
    (for-each
     (lambda (entry)
       (define-proc!
        (car entry)
        (make-procedure (car entry) params (cadr entry) #f
                        (list 'container-op (caddr entry) info) env)
        (list frame)))
     (list
      (list 'append list-type 'list_append)
      (list 'prepend list-type 'list_prepend)
      (list 'length index-type 'list_length)
      (list 'is_empty bool-type 'list_is_empty)
      (list 'first cursor-type 'list_first)
      (list 'last cursor-type 'list_last)
      (list 'first_element element-type 'list_first_element)
      (list 'last_element element-type 'list_last_element)
      (list 'element element-type 'list_element)
      (list 'clear #f 'list_clear)
      (list 'next cursor-type 'list_next)
      (list 'previous cursor-type 'list_previous)
      (list 'has_element bool-type 'list_has_element)
      (list 'replace_element #f 'list_replace)
      (list 'reference ref-type 'list_reference)
      (list 'constant_reference constant-ref-type 'list_constant_reference)
      (list 'query_element #f 'list_query)
      (list 'update_element #f 'list_query)
      (list 'iterate #f 'list_iterate)
      (list 'reverse_iterate #f 'list_reverse_iterate)
      (list 'reverse_elements #f 'list_reverse)
      (list 'copy list-type 'list_copy)
      (list 'assign #f 'list_assign)
      (list 'move #f 'list_move)
      (list 'insert #f 'list_insert)
      (list 'swap_links #f 'list_swap_links)
      (list 'swap #f 'list_swap)
      (list 'delete #f 'list_delete)
      (list 'delete_first #f 'list_delete_first)
      (list 'delete_last #f 'list_delete_last)
      (list 'find cursor-type 'list_find)
      (list 'reverse_find cursor-type 'list_reverse_find)
      (list 'contains bool-type 'list_contains)
      (list 'splice #f 'list_splice)))
    (register-list-package! name info)
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (install-bounded-list-package! name frame env element-type)
  (install-list-package! name frame env element-type #t))

))
