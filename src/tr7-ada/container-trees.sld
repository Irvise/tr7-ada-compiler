;;; Ada.Containers.Multiway_Trees support: tree nodes, operations, equality,
;;; preservation, package installation and dispatch.
(define-library (tr7-ada container-trees)
  (export tree-info-for-type
          tree-info-for-container
          reset-tree-state!
          tree-mark-ref-tampered!
          tree-node-from-cursor
          tree-node-value-location
          tree-alive-node-at
          tree-descendant-ids
          tree-cursor-at
          tree-initialize-container!
          tree-container-value-equal?
          container-preserve-assignment!
          install-tree-package!
          try-execute-tree-container-op)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) caddr)
          (only (tr7-ada state) *statement-call*)
          (only (tr7-ada values) any location-get location-mutable? location-set! make-cell make-procedure procedure-value? raise-constraint! raise-program-error! type-name)
          (only (tr7-ada types) access-value? container-cursor-index container-cursor-storage container-cursor-value-type container-cursor-value? container-storage-items container-storage-length container-storage-set-items-and-length! container-storage-set-items! container-storage-set-length! container-storage-set-tampered! container-storage-tampered? container-storage? container-vector-storage container-vector-type-bounded? container-vector-value-type container-vector-value? make-access-type make-container-cursor-type make-container-cursor-value make-container-storage make-container-vector-type make-container-vector-value make-record-type make-record-value record-field-location)
          (only (tr7-ada env) define-object! define-proc! define-type! lookup-type mirror-package! register-package-frame!)
          (only (tr7-ada simple-packages) mark-tagged-type!)
          (only (tr7-ada runtime-values) copy-value value-equal?)
          (only (tr7-ada container-support) container-arg-expr container-broad-params container-call-location container-callback-procedure container-check-capacity! container-default-value container-eval-expr container-eval-lvalue container-info container-info-cursor-type container-info-element-access-type container-info-element-type container-info-vector-type container-items container-length container-named-expr container-positional-exprs container-reference-type container-registry-info-for-type container-registry-register! container-vector-expr make-container-reference map-set-out!)
          )
  (begin

;;; Ada.Containers.Multiway_Trees support

(define *tree-package-registry* '())
(define *tree-ref-tampered* '())
;; Per-storage cached alive-node count (alist storage -> count or #f).
(define *tree-alive-counts* '())

(define (reset-tree-state!)
  (set! *tree-package-registry* '())
  (set! *tree-ref-tampered* '())
  (set! *tree-alive-counts* '()))

(define (tree-alive-count-cached storage)
  (let ((entry (assq storage *tree-alive-counts*)))
    (and entry (cdr entry))))

(define (tree-set-alive-count! storage count)
  (let ((entry (assq storage *tree-alive-counts*)))
    (if entry
        (set-cdr! entry count)
        (set! *tree-alive-counts*
              (cons (cons storage count) *tree-alive-counts*)))))

(define (tree-note-alive-delta! storage delta)
  (let ((count (tree-alive-count-cached storage)))
    (when count
      (tree-set-alive-count! storage (+ count delta)))))

(define (register-tree-package! name info)
  (set! *tree-package-registry*
        (container-registry-register! *tree-package-registry* name info)))

(define (tree-info-for-type type)
  (container-registry-info-for-type *tree-package-registry* type))

(define (tree-info-for-container vec)
  (tree-info-for-type (container-vector-value-type vec)))

(define (tree-info-node-type info) (list-ref info 9))

(define (tree-ref-tampered? storage)
  (and (memq storage *tree-ref-tampered*) #t))

(define (tree-mark-ref-tampered! storage)
  (unless (memq storage *tree-ref-tampered*)
    (set! *tree-ref-tampered* (cons storage *tree-ref-tampered*))))

(define (tree-clear-ref-tampered! storage)
  (set! *tree-ref-tampered*
        (let loop ((s *tree-ref-tampered*) (acc '()))
          (cond ((null? s) (reverse acc))
                ((eq? (car s) storage) (loop (cdr s) acc))
                (else (loop (cdr s) (cons (car s) acc)))))))

(define (tree-check-tampering! vec)
  (when (or (container-storage-tampered?
             (container-vector-storage vec))
            (tree-ref-tampered? (container-vector-storage vec)))
    (raise-program-error! "container tampering detected")))

(define (tree-node-alive? node)
  (location-get (record-field-location node 'alive)))

(define (tree-node-set-alive! node flag)
  (location-set! (record-field-location node 'alive) flag))

(define (tree-node-value node)
  (location-get (record-field-location node 'value)))

(define (tree-node-value-location node)
  (record-field-location node 'value))

(define (tree-node-set-value! node value)
  (location-set! (tree-node-value-location node) (copy-value value)))

(define (tree-node-parent node)
  (location-get (record-field-location node 'parent)))

(define (tree-node-set-parent! node parent)
  (location-set! (record-field-location node 'parent) parent))

(define (tree-children-state node)
  (let ((value (location-get (record-field-location node 'children))))
    (if (and (pair? value) (eq? (car value) 'tree-children))
        value
        (list 'tree-children (if (list? value) value '()) '()))))

(define (tree-node-children node)
  ;; Children are kept as a front list plus a reversed back list so that
  ;; appending a child is O(1); reads materialize the logical order.
  (let ((state (tree-children-state node)))
    (let ((front (cadr state))
          (back (caddr state)))
      (if (null? back)
          front
          (append front (reverse back))))))

(define (tree-node-set-children! node children)
  (location-set! (record-field-location node 'children)
                 (list 'tree-children children '())))

(define (tree-node-append-child! node id)
  (let* ((state (tree-children-state node))
         (new-state (list 'tree-children
                          (cadr state)
                          (cons id (caddr state)))))
    (location-set! (record-field-location node 'children) new-state)))

(define (tree-node-prepend-child! node id)
  (let* ((state (tree-children-state node))
         (new-state (list 'tree-children
                          (cons id (cadr state))
                          (caddr state))))
    (location-set! (record-field-location node 'children) new-state)))

(define (tree-node-children-empty? node)
  (let ((state (tree-children-state node)))
    (and (null? (cadr state)) (null? (caddr state)))))

(define (tree-node-child-count node)
  (let ((state (tree-children-state node)))
    (+ (length (cadr state)) (length (caddr state)))))

(define (tree-make-node-simple info value parent children alive?)
  (make-record-value
   (tree-info-node-type info)
   (list (cons 'value
               (make-cell (container-info-element-type info) #t
                          (copy-value value)))
         (cons 'parent (make-cell #f #t parent))
         (cons 'children (make-cell #f #t children))
         (cons 'alive (make-cell #f #t alive?)))))

(define (tree-items vec)
  (container-items vec))

(define (tree-node-at vec id)
  (let ((items (tree-items vec)))
    (and (exact-integer? id) (>= id 0) (< id (container-length vec))
         (vector-ref items id))))

(define (tree-alive-node-at vec id)
  (let ((node (tree-node-at vec id)))
    (and node (tree-node-alive? node) node)))

(define (tree-root vec)
  (tree-alive-node-at vec 0))

(define (tree-cursor-at vec id info)
  (if (tree-alive-node-at vec id)
      (make-container-cursor-value
       (container-info-cursor-type info) (container-vector-storage vec) id)
      (tree-no-element info)))

(define (tree-no-element info)
  (make-container-cursor-value (container-info-cursor-type info) #f -1))

(define (tree-cursor-valid-node cursor info)
  (and (container-cursor-value? cursor)
       (container-cursor-storage cursor)
       (exact-integer? (container-cursor-index cursor))
       (>= (container-cursor-index cursor) 0)
       (< (container-cursor-index cursor)
          (container-storage-length
           (container-cursor-storage cursor)))
       (let* ((items (container-storage-items (container-cursor-storage cursor)))
              (node (vector-ref items (container-cursor-index cursor))))
         (and (tree-node-alive? node) node))))

(define (tree-node-from-cursor cursor info)
  (or (tree-cursor-valid-node cursor info)
      (raise-constraint! "tree cursor does not designate an element")))

(define (tree-value-from-storage info storage)
  (make-container-vector-value (container-info-vector-type info) storage))

(define (tree-value-from-cursor cursor info)
  (let ((storage (and (container-cursor-value? cursor)
                      (container-cursor-storage cursor))))
    (if (not (and storage (container-storage? storage)))
        (raise-constraint! "tree cursor has no container")
        (tree-value-from-storage info storage))))

(define (tree-arg-pair args name env predicate)
  (let ((named (container-named-expr args name)))
    (if named
        (let ((v (container-eval-expr named env)))
          (if (predicate v) (cons named v) #f))
        (let loop ((ps (container-positional-exprs args)))
          (if (null? ps)
              #f
              (let* ((expr (car ps))
                     (v (container-eval-expr expr env)))
                (if (predicate v) (cons expr v) (loop (cdr ps)))))))))

(define (tree-arg args name env predicate)
  (let ((pair (tree-arg-pair args name env predicate)))
    (and pair (cdr pair))))

(define (tree-container-predicate v)
  (and (container-vector-value? v)
       (tree-info-for-container v)
       #t))

(define (tree-container-value args info env)
  (let ((vec (or (tree-arg args 'container env tree-container-predicate)
                 (container-vector-expr args env))))
    (tree-ensure-initialized! vec info)
    vec))

(define (tree-cursor-value args name info env)
  (tree-arg args name env
            (lambda (v) (and (container-cursor-value? v)
                             (or (not (container-cursor-storage v))
                                 (eq? (type-name (container-cursor-value-type v))
                                      (type-name (container-info-cursor-type info))))
                             #t))))

(define (tree-resolve-parent args info env)
  (let* ((parent (or (tree-cursor-value args 'parent info env)
                     (tree-cursor-value args 'target_parent info env)))
         (tree (or (tree-arg args 'container env tree-container-predicate)
                   (tree-value-from-cursor parent info))))
    (list tree parent (tree-node-from-cursor parent info))))

(define (tree-ensure-initialized! vec info)
  (when (= (container-length vec) 0)
    (let ((storage (container-vector-storage vec)))
      (container-storage-set-items!
       storage
       (vector (tree-make-node-simple
                info (container-default-value
                      (container-info-element-type info))
                -1 '() #t)))
      (tree-set-alive-count! storage 1))))

(define (tree-initialize-container! vec)
  (let ((info (and (container-vector-value? vec)
                   (tree-info-for-container vec))))
    (when info (tree-ensure-initialized! vec info)))
  vec)

(define (tree-alive-count vec)
  (let* ((storage (container-vector-storage vec))
         (cached (tree-alive-count-cached storage)))
    (if cached
        cached
        (let* ((items (container-storage-items storage))
               (n (container-storage-length storage)))
          (let loop ((i 0) (count 0))
            (if (>= i n)
                (begin (tree-set-alive-count! storage count) count)
                (loop (+ i 1)
                      (if (tree-node-alive? (vector-ref items i))
                          (+ count 1)
                          count))))))))

(define (tree-check-capacity-total! vec total)
  (when (container-vector-type-bounded? (container-vector-value-type vec))
    (container-check-capacity! vec (max 0 (- total 1)))))

(define (tree-check-capacity! vec additional)
  (when (container-vector-type-bounded? (container-vector-value-type vec))
    (tree-check-capacity-total! vec (+ (tree-alive-count vec) additional))))

(define (tree-append-node! vec info value parent-id)
  (let* ((storage (container-vector-storage vec))
         (items (container-storage-items storage))
         (id (container-storage-length storage))
         (node (tree-make-node-simple info value parent-id '() #t)))
    (if (>= id (vector-length items))
        (let* ((capacity (vector-length items))
               (new-capacity (max (+ id 1) 4
                                  (if (= capacity 0) 1 (* capacity 2))))
               (new-items (make-vector new-capacity)))
          (vector-copy! new-items 0 items 0 id)
          (vector-set! new-items id node)
          (container-storage-set-items-and-length!
           storage new-items (+ id 1)))
        (begin
          (vector-set! items id node)
          (container-storage-set-length! storage (+ id 1))))
    (tree-note-alive-delta! storage 1)
    id))

(define (tree-forest-preorder vec ids)
  ;; Iterative preorder over a forest of node ids. The stack is built by
  ;; consing children in reverse, so each node is visited once (O(n)).
  (let loop ((stack ids) (acc '()))
    (if (null? stack)
        (reverse acc)
        (let ((node (tree-alive-node-at vec (car stack))))
          (if (not node)
              (loop (cdr stack) acc)
              (let push ((cs (reverse (tree-node-children node)))
                         (rest (cdr stack)))
                (if (null? cs)
                    (loop rest (cons (car stack) acc))
                    (push (cdr cs) (cons (car cs) rest)))))))))

(define (tree-preorder vec id)
  (tree-forest-preorder vec (list id)))

(define (tree-descendant-ids vec)
  (let ((root (tree-alive-node-at vec 0)))
    (if (not root)
        '()
        (tree-forest-preorder vec (tree-node-children root)))))

(define (tree-subtree-ids vec id)
  (if (= id 0)
      (tree-descendant-ids vec)
      (tree-preorder vec id)))

(define (tree-list-remove-id ids target)
  (let loop ((cs ids) (acc '()))
    (cond ((null? cs) (reverse acc))
          ((= (car cs) target) (append (reverse acc) (cdr cs)))
          (else (loop (cdr cs) (cons (car cs) acc))))))

(define (tree-list-insert-before ids before-id new-ids)
  (let loop ((cs ids) (acc '()))
    (cond
      ((null? cs) (append (reverse acc) new-ids))
      ((= (car cs) before-id) (append (reverse acc) new-ids cs))
      (else (loop (cdr cs) (cons (car cs) acc))))))

(define (tree-list-remove-ids ids targets)
  (let loop ((cs ids) (acc '()))
    (cond ((null? cs) (reverse acc))
          ((memv (car cs) targets) (loop (cdr cs) acc))
          (else (loop (cdr cs) (cons (car cs) acc))))))

(define (tree-forest-node-count vec ids)
  (length (tree-forest-preorder vec ids)))

(define (tree-node-contained? vec ancestor-id node-id)
  (let loop ((id node-id))
    (cond ((or (not (exact-integer? id)) (< id 0)) #f)
          ((= id ancestor-id) #t)
          (else
           (let ((node (tree-alive-node-at vec id)))
             (and node (loop (tree-node-parent node))))))))

(define (tree-before-id args target-parent-id info env vec)
  (let ((before (tree-cursor-value args 'before info env)))
    (if (and before (container-cursor-value? before)
             (container-cursor-storage before)
             (tree-cursor-valid-node before info))
        (let ((bid (container-cursor-index before)))
          (if (and (memv bid (tree-node-children
                              (tree-alive-node-at vec target-parent-id))))
              bid
              #f))
        #f)))

(define (tree-op-root args info env)
  (let ((vec (tree-container-value args info env)))
    (tree-cursor-at vec 0 info)))

(define (tree-op-node-count args info env)
  (let ((vec (tree-container-value args info env)))
    (tree-ensure-initialized! vec info)
    (tree-alive-count vec)))

(define (tree-op-is-empty args info env)
  (let* ((vec (tree-container-value args info env))
         (root (tree-root vec)))
    (or (not root) (tree-node-children-empty? root))))

(define (tree-op-clear args info env)
  (let* ((vec (tree-container-value args info env))
         (storage (container-vector-storage vec)))
    (container-storage-set-items!
     storage
     (vector (tree-make-node-simple
              info (container-default-value
                    (container-info-element-type info))
              -1 '() #t)))
    (tree-set-alive-count! storage 1)
    (container-storage-set-tampered! storage #f)
    (tree-clear-ref-tampered! storage)
    #f))

(define (tree-new-item-pair args info env)
  (let ((named (container-named-expr args 'new_item)))
    (if named
        (cons named (container-eval-expr named env))
        (let loop ((ps (reverse (container-positional-exprs args))))
          (if (null? ps)
              (cons #f (container-default-value
                        (container-info-element-type info)))
              (let* ((expr (car ps))
                     (value (guard (e (#t 'skip))
                              (container-eval-expr expr env))))
                (if (or (eq? value 'skip)
                        (container-vector-value? value)
                        (container-cursor-value? value))
                    (loop (cdr ps))
                    (cons expr value))))))))

(define (tree-op-append-child args info env prepend?)
  (let* ((resolved (tree-resolve-parent args info env))
         (vec (car resolved))
         (parent-id (container-cursor-index (cadr resolved)))
         (item-pair (tree-new-item-pair args info env))
         (item (cdr item-pair)))
    (tree-check-tampering! vec)
    (tree-check-capacity! vec 1)
    (let* ((node-id (tree-append-node! vec info item parent-id))
           (parent (tree-alive-node-at vec parent-id)))
      (if prepend?
          (tree-node-prepend-child! parent node-id)
          (tree-node-append-child! parent node-id)))
    #f))

(define (tree-op-insert-child args info env)
  (let* ((resolved (tree-resolve-parent args info env))
         (vec (car resolved))
         (parent-id (container-cursor-index (cadr resolved)))
         (parent (tree-alive-node-at vec parent-id))
         (before-id (tree-before-id args parent-id info env vec))
         (count-expr (container-named-expr args 'count))
         (count (max 0 (if count-expr (container-eval-expr count-expr env) 1)))
         (item-pair (tree-new-item-pair args info env))
         (item (cdr item-pair))
         (pos-expr (container-named-expr args 'position)))
    (tree-check-tampering! vec)
    (tree-check-capacity! vec count)
    (let loop ((i 0) (added '()))
      (if (>= i count)
          (let* ((children (tree-node-children parent))
                 (new-children
                  (if before-id
                      (tree-list-insert-before children before-id (reverse added))
                      (append children (reverse added)))))
            (tree-node-set-children! parent new-children)
            (when pos-expr
              (map-set-out!
               pos-expr env
               (if (pair? added)
                   (tree-cursor-at vec (car (reverse added)) info)
                   (tree-no-element info)))))
          (let ((id (tree-append-node! vec info item parent-id)))
            (loop (+ i 1) (cons id added)))))
    #f))

(define (tree-op-child-count args info env)
  (let* ((resolved (tree-resolve-parent args info env))
         (node (caddr resolved)))
    (tree-node-child-count node)))

(define (tree-op-first-child args info env last?)
  (let* ((resolved (tree-resolve-parent args info env))
         (vec (car resolved))
         (children (tree-node-children (caddr resolved))))
    (if (null? children)
        (tree-no-element info)
        (tree-cursor-at vec
                        (if last? (car (reverse children)) (car children))
                        info))))

(define (tree-op-child-element args info env last?)
  (let* ((resolved (tree-resolve-parent args info env))
         (children (tree-node-children (caddr resolved))))
    (if (null? children)
        (raise-constraint! "First/Last_Child_Element on leaf")
        (let* ((id (if last? (car (reverse children)) (car children)))
               (node (tree-alive-node-at (car resolved) id)))
          (copy-value (tree-node-value node))))))

(define (tree-op-is-root args info env)
  (let* ((cursor (tree-cursor-value args 'position info env))
         (node (tree-node-from-cursor cursor info)))
    (= (container-cursor-index cursor) 0)))

(define (tree-op-is-leaf args info env)
  (let* ((cursor (tree-cursor-value args 'position info env))
         (node (tree-node-from-cursor cursor info)))
    (tree-node-children-empty? node)))

(define (tree-op-parent args info env)
  (let* ((cursor (tree-cursor-value args 'position info env))
         (node (tree-node-from-cursor cursor info))
         (parent-id (tree-node-parent node))
         (vec (tree-value-from-cursor cursor info)))
    (if (or (not (exact-integer? parent-id)) (< parent-id 0))
        (tree-no-element info)
        (tree-cursor-at vec parent-id info))))

(define (tree-op-sibling args info env reverse?)
  (let* ((pair (tree-arg-pair args 'position env container-cursor-value?))
         (cursor (and pair (cdr pair)))
         (node (tree-node-from-cursor cursor info))
         (vec (tree-value-from-cursor cursor info))
         (parent-id (tree-node-parent node))
         (parent (and (exact-integer? parent-id) (>= parent-id 0)
                      (tree-alive-node-at vec parent-id)))
         (children (if parent (tree-node-children parent) '()))
         (id (container-cursor-index cursor))
         (pos (let loop ((cs children) (i 0))
                (cond ((null? cs) #f)
                      ((= (car cs) id) i)
                      (else (loop (cdr cs) (+ i 1))))))
         (next-pos (and pos (+ pos (if reverse? -1 1))))
         (result (if (and next-pos (>= next-pos 0)
                          (< next-pos (length children)))
                     (tree-cursor-at vec (list-ref children next-pos) info)
                     (tree-no-element info))))
    (when (and pair *statement-call*)
      (let ((loc (guard (e (#t #f))
                   (container-eval-lvalue (car pair) env))))
        (when (and loc (location-mutable? loc))
          (location-set! loc result))))
    result))

(define (tree-op-element args info env)
  (let* ((cursor (tree-cursor-value args 'position info env))
         (node (tree-node-from-cursor cursor info)))
    (copy-value (tree-node-value node))))

(define (tree-op-replace-element args info env)
  (let* ((cursor (tree-cursor-value args 'position info env))
         (node (tree-node-from-cursor cursor info))
         (vec (tree-value-from-cursor cursor info))
         (new-expr (or (container-named-expr args 'new_item)
                       (let ((ps (container-positional-exprs args)))
                         (and (pair? ps) (pair? (cdr ps)) (cadr ps)))))
         (value (container-eval-expr new-expr env)))
    (tree-check-tampering! vec)
    (tree-node-set-value! node value)
    #f))

(define (tree-op-swap args info env)
  (let* ((i-cursor (tree-cursor-value args 'i info env))
         (j-cursor (tree-cursor-value args 'j info env))
         (i-node (tree-node-from-cursor i-cursor info))
         (j-node (tree-node-from-cursor j-cursor info))
         (vec (tree-value-from-cursor i-cursor info)))
    (tree-check-tampering! vec)
    (let ((tmp (tree-node-value i-node)))
      (tree-node-set-value! i-node (tree-node-value j-node))
      (tree-node-set-value! j-node tmp))
    #f))

(define (tree-op-query args info env)
  (let* ((cursor (tree-cursor-value args 'position info env))
         (node (tree-node-from-cursor cursor info))
         (vec (tree-value-from-cursor cursor info))
         (storage (container-vector-storage vec))
         (saved (container-storage-tampered? storage))
         (process-expr (or (container-named-expr args 'process)
                           (container-arg-expr args 'process 2)))
         (callback (container-callback-procedure
                    (container-eval-expr process-expr env))))
    (container-storage-set-tampered! storage #t)
    (guard (e (#t (container-storage-set-tampered! storage saved) (raise e)))
      (container-call-location callback (tree-node-value-location node) env))
    (container-storage-set-tampered! storage saved)
    #f))

(define (tree-op-has-element args info env)
  (let ((cursor (tree-cursor-value args 'position info env)))
    (and cursor (tree-cursor-valid-node cursor info) #t)))

(define (tree-op-find args info env reverse?)
  (let* ((vec (tree-container-value args info env))
         (item-expr (or (container-named-expr args 'item)
                        (container-arg-expr args 'item 1)))
         (item (container-eval-expr item-expr env)))
    (let loop ((ids (tree-descendant-ids vec)))
      (cond ((null? ids) (tree-no-element info))
            ((value-equal? (tree-node-value (tree-alive-node-at vec (car ids)))
                           item)
             (tree-cursor-at vec (car ids) info))
            (else (loop (cdr ids)))))))

(define (tree-op-contains args info env)
  (let ((cursor (tree-op-find args info env #f)))
    (and (tree-cursor-valid-node cursor info) #t)))

(define (tree-op-subtree-count args info env)
  (let* ((cursor (tree-cursor-value args 'position info env))
         (vec (tree-value-from-cursor cursor info))
         (id (container-cursor-index cursor)))
    (length (tree-preorder vec id))))

(define (tree-op-depth args info env)
  (let* ((cursor (tree-cursor-value args 'position info env))
         (vec (tree-value-from-cursor cursor info)))
    (let loop ((id (container-cursor-index cursor)) (depth 0))
      (if (< id 0)
          depth
          (loop (tree-node-parent (tree-alive-node-at vec id))
                (+ depth 1))))))

(define (tree-op-child-depth args info env)
  (let* ((parent (tree-cursor-value args 'parent info env))
         (child (tree-cursor-value args 'child info env))
         (vec (tree-value-from-cursor parent info))
         (parent-id (container-cursor-index parent)))
    (let loop ((id (container-cursor-index child)) (depth 0))
      (cond ((= id parent-id) depth)
            ((< id 0) (raise-constraint! "Child is not below Parent"))
            (else (loop (tree-node-parent (tree-alive-node-at vec id))
                        (+ depth 1)))))))

(define (tree-op-equal-subtree args info env)
  (let* ((left (tree-cursor-value args 'left_position info env))
         (right (tree-cursor-value args 'right_position info env))
         (lvec (tree-value-from-cursor left info))
         (rvec (tree-value-from-cursor right info)))
    (let node-equal ((lid (container-cursor-index left))
                     (rid (container-cursor-index right)))
      (let ((lnode (tree-alive-node-at lvec lid))
            (rnode (tree-alive-node-at rvec rid)))
        (and lnode rnode
             (value-equal? (tree-node-value lnode) (tree-node-value rnode))
             (let ((lc (tree-node-children lnode))
                   (rc (tree-node-children rnode)))
               (and (= (length lc) (length rc))
                    (let loop ((a lc) (b rc))
                      (or (null? a)
                          (and (node-equal (car a) (car b))
                               (loop (cdr a) (cdr b))
                               #t))))))))))

(define (tree-op-find-in-subtree args info env)
  (let* ((cursor (tree-cursor-value args 'position info env))
         (vec (tree-value-from-cursor cursor info))
         (item-expr (or (container-named-expr args 'item)
                        (container-arg-expr args 'item 1)))
         (item (container-eval-expr item-expr env))
         (ids (let ((start-id (container-cursor-index cursor)))
                (if (= start-id 0)
                    (tree-descendant-ids vec)
                    (tree-preorder vec start-id)))))
    (let loop ((is ids))
      (cond ((null? is) (tree-no-element info))
            ((value-equal? (tree-node-value (tree-alive-node-at vec (car is)))
                           item)
             (tree-cursor-at vec (car is) info))
            (else (loop (cdr is)))))))

(define (tree-op-ancestor-find args info env)
  (let* ((cursor (tree-cursor-value args 'position info env))
         (vec (tree-value-from-cursor cursor info))
         (item-expr (or (container-named-expr args 'item)
                        (container-arg-expr args 'item 1)))
         (item (container-eval-expr item-expr env))
         (start-id (tree-node-parent
                    (tree-node-from-cursor cursor info))))
    (let loop ((id (if (exact-integer? start-id) start-id -1)))
      (cond ((< id 0) (tree-no-element info))
            ((and (>= id 0)
                  (value-equal?
                   (tree-node-value (tree-alive-node-at vec id)) item))
             (tree-cursor-at vec id info))
            (else (loop (tree-node-parent (tree-alive-node-at vec id))))))))

(define (tree-op-iterate args info env reverse? kind)
  (let* ((cursor (cond ((eq? kind 'subtree)
                        (tree-cursor-value args 'position info env))
                       ((eq? kind 'children)
                        (tree-cursor-value args 'parent info env))
                       (else #f)))
         (vec (if cursor
                  (tree-value-from-cursor cursor info)
                  (tree-container-value args info env)))
         (ids (case kind
                ((tree) (tree-descendant-ids vec))
                ((subtree) (tree-subtree-ids vec
                                             (container-cursor-index cursor)))
                ((children) (tree-node-children
                             (tree-node-from-cursor cursor info)))))
         (named-process (container-named-expr args 'process))
         (positional (container-positional-exprs args))
         (last-expr (and (pair? positional) (car (reverse positional))))
         (last-value (and (not named-process) last-expr
                          (guard (e (#t #f))
                            (container-eval-expr last-expr env))))
         (is-callback? (or named-process
                           (and last-value
                                (or (access-value? last-value)
                                    (procedure-value? last-value)))))
         (callback (and is-callback?
                        (container-callback-procedure
                         (if named-process
                             (container-eval-expr named-process env)
                             last-value))))
         (storage (and vec (container-vector-storage vec)))
         (saved (and storage (container-storage-tampered? storage))))
    (if is-callback?
        (begin
          (container-storage-set-tampered! storage #t)
          (guard (e (#t (container-storage-set-tampered! storage saved)
                        (raise e)))
            (for-each
             (lambda (id)
               (container-call-location
                callback
                (make-cell (container-info-cursor-type info) #f
                           (tree-cursor-at vec id info))
                env))
             (if reverse? (reverse ids) ids)))
          (container-storage-set-tampered! storage saved)
          #f)
        (vector 'container-vector-iterator info vec #f
                (if reverse? (reverse ids) ids)))))

(define (tree-op-delete-children args info env)
  (let* ((resolved (tree-resolve-parent args info env))
         (vec (car resolved))
         (node (caddr resolved)))
    (tree-check-tampering! vec)
    (let ((children (tree-node-children node)))
      (for-each
       (lambda (id)
         (tree-mark-dead-subtree! vec id))
       children)
      (tree-node-set-children! node '()))
    #f))

(define (tree-op-delete-subtree args info env)
  (let* ((pair (tree-arg-pair args 'position env container-cursor-value?))
         (cursor (and pair (cdr pair)))
         (node (tree-node-from-cursor cursor info))
         (vec (tree-value-from-cursor cursor info))
         (id (container-cursor-index cursor)))
    (tree-check-tampering! vec)
    (when (= id 0) (raise-constraint! "cannot delete root"))
    (let* ((parent-id (tree-node-parent node))
           (parent (tree-alive-node-at vec parent-id)))
      (tree-node-set-children!
       parent (tree-list-remove-id (tree-node-children parent) id)))
    (tree-mark-dead-subtree! vec id)
    #f))

(define (tree-op-delete-leaf args info env)
  (let* ((pair (tree-arg-pair args 'position env container-cursor-value?))
         (cursor (and pair (cdr pair)))
         (node (tree-node-from-cursor cursor info))
         (vec (tree-value-from-cursor cursor info))
         (id (container-cursor-index cursor))
         (count-expr (container-named-expr args 'count))
         (count (max 1 (if count-expr (container-eval-expr count-expr env) 1))))
    (tree-check-tampering! vec)
    (let* ((parent-id (tree-node-parent node))
           (parent (tree-alive-node-at vec parent-id))
           (children (tree-node-children parent))
           (pos (let loop ((cs children) (i 0))
                  (cond ((null? cs) #f)
                        ((= (car cs) id) i)
                        (else (loop (cdr cs) (+ i 1)))))))
      (if (not pos)
          (raise-constraint! "Delete_Leaf invalid position")
          (let* ((to-delete (list-tail children pos))
                 (n (min count (length to-delete)))
                 (deleted (let loop ((k 0) (ds to-delete) (acc '()))
                            (if (or (>= k n) (null? ds))
                                (reverse acc)
                                (loop (+ k 1) (cdr ds) (cons (car ds) acc))))))
            (let ((removed 0))
              (for-each
               (lambda (did)
                 (let ((dn (tree-alive-node-at vec did)))
                   (when dn
                     (tree-node-set-alive! dn #f)
                     (set! removed (+ removed 1)))))
               deleted)
              (tree-note-alive-delta! (container-vector-storage vec)
                                      (- removed)))
            (let loop ((cs children) (acc '()))
              (if (null? cs)
                  (tree-node-set-children! parent (reverse acc))
                  (if (memv (car cs) deleted)
                      (loop (cdr cs) acc)
                      (loop (cdr cs) (cons (car cs) acc))))))))
    #f))

(define (tree-clone-subtree! target-vec source-vec source-id target-parent info)
  (let* ((src (tree-alive-node-at source-vec source-id))
         (new-id (tree-append-node! target-vec info
                                    (tree-node-value src)
                                    target-parent))
         (new-node (tree-alive-node-at target-vec new-id)))
    (let loop ((cs (tree-node-children src)) (child-ids '()))
      (if (null? cs)
          (begin
            (tree-node-set-children! new-node (reverse child-ids))
            new-id)
          (let ((cid (tree-clone-subtree! target-vec source-vec
                                          (car cs) new-id info)))
            (loop (cdr cs) (cons cid child-ids)))))))

(define (tree-op-copy-subtree args info env)
  (let* ((resolved (tree-resolve-parent args info env))
         (vec (car resolved))
         (parent-id (container-cursor-index (cadr resolved)))
         (parent (caddr resolved))
         (source (tree-cursor-value args 'source info env))
         (source-node (tree-node-from-cursor source info))
         (source-vec (tree-value-from-cursor source info))
         (source-id (container-cursor-index source))
         (before-id (tree-before-id args parent-id info env vec))
         (count (length (tree-preorder source-vec source-id))))
    (tree-check-tampering! vec)
    (tree-check-capacity! vec count)
    (let* ((new-id (tree-clone-subtree! vec source-vec source-id parent-id info))
           (children (tree-node-children parent)))
      (tree-node-set-children!
       parent (if before-id
                  (tree-list-insert-before children before-id (list new-id))
                  (append children (list new-id)))))
    #f))

(define (tree-mark-dead-subtree! vec id)
  (let ((ids (tree-preorder vec id)))
    (tree-note-alive-delta! (container-vector-storage vec)
                            (- (length ids)))
    (for-each
     (lambda (nid)
       (let ((n (tree-alive-node-at vec nid)))
         (when n (tree-node-set-alive! n #f))))
     ids)))

(define (tree-op-splice-children args info env)
  (let* ((resolved (tree-resolve-parent args info env))
         (target (car resolved))
         (target-parent-id (container-cursor-index (cadr resolved)))
         (target-parent (caddr resolved))
         (source-expr (container-named-expr args 'source))
         (source (if source-expr
                     (container-eval-expr source-expr env)
                     target))
         (source-parent-cursor (tree-cursor-value args 'source_parent info env))
         (source-vec (tree-value-from-cursor source-parent-cursor info))
         (source-parent (tree-node-from-cursor source-parent-cursor info))
         (moved-ids (tree-node-children source-parent))
         (before-id (tree-before-id args target-parent-id info env target)))
    (tree-check-tampering! target)
    (tree-check-tampering! source)
    (tree-check-tampering! source-vec)
    (unless (eq? (container-vector-storage source)
                 (container-vector-storage source-vec))
      (raise-constraint! "Source does not contain Source_Parent"))
    (when (any (lambda (id)
                 (tree-node-contained? target id target-parent-id))
               moved-ids)
      (raise-constraint! "cannot splice children under their descendant"))
    (if (eq? (container-vector-storage target)
             (container-vector-storage source-vec))
        (let ((same-parent? (eq? source-parent target-parent)))
          (tree-node-set-children!
           source-parent
           (tree-list-remove-ids (tree-node-children source-parent) moved-ids))
          (for-each
           (lambda (id)
             (let ((n (tree-alive-node-at target id)))
               (when n (tree-node-set-parent! n target-parent-id))))
           moved-ids)
          (let* ((children (tree-node-children target-parent))
                 (new-children
                  (if before-id
                      (tree-list-insert-before children before-id moved-ids)
                      (append children moved-ids))))
            (tree-node-set-children! target-parent new-children)
            (unless same-parent? #t)))
        (let ((moved-count (tree-forest-node-count source-vec moved-ids)))
          (tree-check-capacity! target moved-count)
          (let ((new-ids
                 (map (lambda (id)
                        (tree-clone-subtree! target source-vec id
                                             target-parent-id info))
                      moved-ids)))
            (for-each (lambda (id) (tree-mark-dead-subtree! source-vec id))
                      moved-ids)
            (tree-node-set-children! source-parent '())
            (tree-node-set-children!
             target-parent
             (let ((children (tree-node-children target-parent)))
               (if before-id
                   (tree-list-insert-before children before-id new-ids)
                   (append children new-ids)))))))
    #f))

(define (tree-op-splice-subtree args info env)
  (let* ((resolved (tree-resolve-parent args info env))
         (target (car resolved))
         (target-parent-id (container-cursor-index (cadr resolved)))
         (target-parent (caddr resolved))
         (position (tree-arg args 'position env container-cursor-value?))
         (source-expr (container-named-expr args 'source))
         (source (if source-expr
                     (container-eval-expr source-expr env)
                     target))
         (source-vec (tree-value-from-cursor position info))
         (source-id (container-cursor-index position))
         (source-node (tree-node-from-cursor position info))
         (before-id (tree-before-id args target-parent-id info env target))
         (same-tree? (eq? (container-vector-storage target)
                          (container-vector-storage source-vec)))
         (old-parent-id (tree-node-parent source-node)))
    (tree-check-tampering! target)
    (tree-check-tampering! source)
    (tree-check-tampering! source-vec)
    (unless (eq? (container-vector-storage source)
                 (container-vector-storage source-vec))
      (raise-constraint! "Source does not contain Position"))
    (when (and same-tree? (= source-id 0))
      (raise-constraint! "cannot splice root subtree"))
    (when (and same-tree?
               (tree-node-contained? target source-id target-parent-id))
      (raise-constraint! "cannot splice subtree under its descendant"))
    (when same-tree?
      (let ((old-parent (and (exact-integer? old-parent-id)
                             (>= old-parent-id 0)
                             (tree-alive-node-at target old-parent-id))))
        (when old-parent
          (tree-node-set-children!
           old-parent
           (tree-list-remove-id (tree-node-children old-parent) source-id)))
        (tree-node-set-parent! source-node target-parent-id)
        (let ((children (tree-node-children target-parent)))
          (tree-node-set-children!
           target-parent
           (if before-id
               (tree-list-insert-before children before-id (list source-id))
               (append children (list source-id)))))))
    (when (not same-tree?)
      (tree-check-capacity!
       target (length (tree-preorder source-vec source-id)))
      (let ((new-id (tree-clone-subtree! target source-vec source-id
                                         target-parent-id info)))
        (let ((old-parent (and (exact-integer? old-parent-id)
                               (>= old-parent-id 0)
                               (tree-alive-node-at source-vec old-parent-id))))
          (when old-parent
            (tree-node-set-children!
             old-parent
             (tree-list-remove-id (tree-node-children old-parent) source-id))))
        (tree-mark-dead-subtree! source-vec source-id)
        (let ((children (tree-node-children target-parent)))
          (tree-node-set-children!
           target-parent
           (if before-id
               (tree-list-insert-before children before-id (list new-id))
               (append children (list new-id)))))))
    #f))

(define (tree-op-assign args info env move?)
  (let* ((target (tree-container-value args info env))
         (source-expr (or (container-named-expr args 'source)
                          (let ((ps (container-positional-exprs args)))
                            (and (pair? ps) (pair? (cdr ps)) (cadr ps)))))
         (source (container-eval-expr source-expr env))
         (copied (copy-value source)))
    (tree-check-tampering! target)
    (tree-check-tampering! source)
    (tree-check-capacity-total! target (tree-alive-count copied))
    (container-storage-set-items!
     (container-vector-storage target)
     (container-items copied))
    (tree-set-alive-count! (container-vector-storage target)
                           (tree-alive-count copied))
    (tree-clear-ref-tampered! (container-vector-storage target))
    (when move?
      (let* ((storage (container-vector-storage source)))
        (container-storage-set-items!
         storage
         (vector (tree-make-node-simple
                  info (container-default-value
                        (container-info-element-type info))
                  -1 '() #t)))
        (tree-set-alive-count! storage 1)
        (container-storage-set-tampered! storage #f)
        (tree-clear-ref-tampered! storage)))
    #f))

(define (tree-op-copy args info env)
  (let* ((source-expr (or (container-named-expr args 'source)
                          (let ((ps (container-positional-exprs args)))
                            (and (pair? ps) (car ps)))))
         (source (container-eval-expr source-expr env)))
    (copy-value source)))

(define (tree-op-reference args info env constant?)
  (let* ((cursor (tree-cursor-value args 'position info env))
         (node (tree-node-from-cursor cursor info))
         (vec (tree-value-from-cursor cursor info))
         (storage (container-vector-storage vec))
         (location (tree-node-value-location node))
         (ref-type (container-reference-type info constant?))
         (access-type (container-info-element-access-type info)))
    (tree-mark-ref-tampered! storage)
    (make-container-reference ref-type access-type location)))

(define (tree-container-value-equal? a b)
  (let ((ia (and (container-vector-value? a) (tree-info-for-container a)))
        (ib (and (container-vector-value? b) (tree-info-for-container b))))
    (if (and ia ib
             (eq? (type-name (container-info-vector-type ia))
                  (type-name (container-info-vector-type ib))))
        (let node-equal ((aid 0) (bid 0))
          (let ((an (tree-alive-node-at a aid))
                (bn (tree-alive-node-at b bid)))
            (and an bn
                 (value-equal? (tree-node-value an) (tree-node-value bn))
                 (let ((ac (tree-node-children an))
                       (bc (tree-node-children bn)))
                   (and (= (length ac) (length bc))
                        (let loop ((xs ac) (ys bc))
                          (or (null? xs)
                              (and (node-equal (car xs) (car ys))
                                   (loop (cdr xs) (cdr ys))))))))))
        'not-handled)))

(define (container-preserve-assignment! old new)
  (if (and (container-vector-value? old)
           (container-vector-value? new)
           (tree-info-for-container old)
           (tree-info-for-container new)
           (eq? (type-name (container-vector-value-type old))
                (type-name (container-vector-value-type new))))
      (let* ((storage (container-vector-storage old))
             (copied (copy-value new)))
        (tree-check-capacity-total! old (tree-alive-count copied))
        (container-storage-set-items! storage (container-items copied))
        (tree-set-alive-count! storage (tree-alive-count copied))
        (container-storage-set-tampered! storage #f)
        (tree-clear-ref-tampered! storage)
        old)
      new))

(define (install-tree-package! name frame env element-type bounded?)
  (let* ((pkg (symbol->string name))
         (count-type (or (lookup-type 'count_type env)
                         (lookup-type 'ada.containers.count_type env)
                         (lookup-type 'integer env)))
         (bool-type (lookup-type 'boolean env))
         (tree-type (make-container-vector-type
                     (string->symbol (string-append pkg ".tree"))
                     element-type count-type #f 0
                     (if bounded? 'bounded #f)))
         (cursor-type (make-container-cursor-type
                       (string->symbol (string-append pkg ".cursor"))
                       tree-type))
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
                     (list (list 'value element-type)
                           (list 'parent count-type)
                           (list 'children count-type)
                           (list 'alive bool-type))))
         (info (append (container-info tree-type cursor-type count-type
                                       element-type 0 constant-ref-type
                                       ref-type element-access-type)
                       (list 'tree node-type)))
         (params (append
                  (container-broad-params info)
                  (list (list 'item 'in element-type #t)
                        (list 'parent 'in cursor-type #t)
                        (list 'child 'in cursor-type #t)
                        (list 'before 'in cursor-type #t)
                        (list 'target_parent 'in cursor-type #t)
                        (list 'source_parent 'in cursor-type #t)
                        (list 'left_position 'in cursor-type #t)
                        (list 'right_position 'in cursor-type #t)))))
    (mark-tagged-type! (type-name tree-type) #f)
    (mark-tagged-type! (type-name cursor-type) #f)
    (define-type! 'tree tree-type (list frame))
    (define-type! 'cursor cursor-type (list frame))
    (define-type! 'constant_reference_type constant-ref-type (list frame))
    (define-type! 'reference_type ref-type (list frame))
    (register-tree-package! name info)
    (define-object! 'empty_tree
                    (make-cell
                     tree-type #f
                     (make-container-vector-value
                      tree-type
                      (make-container-storage
                       0
                       (vector (tree-make-node-simple
                                info
                                (container-default-value element-type)
                                -1 '() #t)))))
                    (list frame))
    (define-object! 'no_element
                    (make-cell cursor-type #f (tree-no-element info))
                    (list frame))
    (for-each
     (lambda (entry)
       (define-proc!
        (car entry)
        (make-procedure (car entry) params (cadr entry) #f
                        (list 'container-op (caddr entry) info) env)
        (list frame)))
     (list
      (list 'root cursor-type 'tree_root)
      (list 'node_count count-type 'tree_node_count)
      (list 'is_empty bool-type 'tree_is_empty)
      (list 'clear #f 'tree_clear)
      (list 'append_child #f 'tree_append_child)
      (list 'prepend_child #f 'tree_prepend_child)
      (list 'insert_child #f 'tree_insert_child)
      (list 'child_count count-type 'tree_child_count)
      (list 'first_child cursor-type 'tree_first_child)
      (list 'last_child cursor-type 'tree_last_child)
      (list 'first_child_element element-type 'tree_first_child_element)
      (list 'last_child_element element-type 'tree_last_child_element)
      (list 'is_root bool-type 'tree_is_root)
      (list 'is_leaf bool-type 'tree_is_leaf)
      (list 'parent cursor-type 'tree_parent)
      (list 'next_sibling cursor-type 'tree_next_sibling)
      (list 'previous_sibling cursor-type 'tree_previous_sibling)
      (list 'element element-type 'tree_element)
      (list 'replace_element #f 'tree_replace_element)
      (list 'swap #f 'tree_swap)
      (list 'query_element #f 'tree_query)
      (list 'update_element #f 'tree_query)
      (list 'has_element bool-type 'tree_has_element)
      (list 'find cursor-type 'tree_find)
      (list 'contains bool-type 'tree_contains)
      (list 'subtree_node_count count-type 'tree_subtree_count)
      (list 'depth count-type 'tree_depth)
      (list 'child_depth count-type 'tree_child_depth)
      (list 'equal_subtree bool-type 'tree_equal_subtree)
      (list 'find_in_subtree cursor-type 'tree_find_in_subtree)
      (list 'ancestor_find cursor-type 'tree_ancestor_find)
      (list 'iterate tree-type 'tree_iterate)
      (list 'iterate_subtree cursor-type 'tree_iterate_subtree)
      (list 'iterate_children cursor-type 'tree_iterate_children)
      (list 'reverse_iterate_children #f 'tree_reverse_iterate_children)
      (list 'delete_children #f 'tree_delete_children)
      (list 'delete_subtree #f 'tree_delete_subtree)
      (list 'delete_leaf #f 'tree_delete_leaf)
      (list 'copy_subtree #f 'tree_copy_subtree)
      (list 'splice_children #f 'tree_splice_children)
      (list 'splice_subtree #f 'tree_splice_subtree)
      (list 'assign #f 'tree_assign)
      (list 'move #f 'tree_move)
      (list 'copy tree-type 'tree_copy)
      (list 'reference ref-type 'tree_reference)
      (list 'constant_reference constant-ref-type 'tree_constant_reference)))
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (try-execute-tree-container-op op info arg-asts caller-env)
  (case op
    ((tree_root) (cons #t (tree-op-root arg-asts info caller-env)))
    ((tree_node_count) (cons #t (tree-op-node-count arg-asts info caller-env)))
    ((tree_is_empty) (cons #t (tree-op-is-empty arg-asts info caller-env)))
    ((tree_clear) (cons #t (tree-op-clear arg-asts info caller-env)))
    ((tree_append_child) (cons #t (tree-op-append-child arg-asts info caller-env #f)))
    ((tree_prepend_child) (cons #t (tree-op-append-child arg-asts info caller-env #t)))
    ((tree_insert_child) (cons #t (tree-op-insert-child arg-asts info caller-env)))
    ((tree_child_count) (cons #t (tree-op-child-count arg-asts info caller-env)))
    ((tree_first_child) (cons #t (tree-op-first-child arg-asts info caller-env #f)))
    ((tree_last_child) (cons #t (tree-op-first-child arg-asts info caller-env #t)))
    ((tree_first_child_element) (cons #t (tree-op-child-element arg-asts info caller-env #f)))
    ((tree_last_child_element) (cons #t (tree-op-child-element arg-asts info caller-env #t)))
    ((tree_is_root) (cons #t (tree-op-is-root arg-asts info caller-env)))
    ((tree_is_leaf) (cons #t (tree-op-is-leaf arg-asts info caller-env)))
    ((tree_parent) (cons #t (tree-op-parent arg-asts info caller-env)))
    ((tree_next_sibling) (cons #t (tree-op-sibling arg-asts info caller-env #f)))
    ((tree_previous_sibling) (cons #t (tree-op-sibling arg-asts info caller-env #t)))
    ((tree_element) (cons #t (tree-op-element arg-asts info caller-env)))
    ((tree_replace_element) (cons #t (tree-op-replace-element arg-asts info caller-env)))
    ((tree_swap) (cons #t (tree-op-swap arg-asts info caller-env)))
    ((tree_query) (cons #t (tree-op-query arg-asts info caller-env)))
    ((tree_has_element) (cons #t (tree-op-has-element arg-asts info caller-env)))
    ((tree_find) (cons #t (tree-op-find arg-asts info caller-env #f)))
    ((tree_contains) (cons #t (tree-op-contains arg-asts info caller-env)))
    ((tree_subtree_count) (cons #t (tree-op-subtree-count arg-asts info caller-env)))
    ((tree_depth) (cons #t (tree-op-depth arg-asts info caller-env)))
    ((tree_child_depth) (cons #t (tree-op-child-depth arg-asts info caller-env)))
    ((tree_equal_subtree) (cons #t (tree-op-equal-subtree arg-asts info caller-env)))
    ((tree_find_in_subtree) (cons #t (tree-op-find-in-subtree arg-asts info caller-env)))
    ((tree_ancestor_find) (cons #t (tree-op-ancestor-find arg-asts info caller-env)))
    ((tree_iterate) (cons #t (tree-op-iterate arg-asts info caller-env #f 'tree)))
    ((tree_iterate_subtree) (cons #t (tree-op-iterate arg-asts info caller-env #f 'subtree)))
    ((tree_iterate_children) (cons #t (tree-op-iterate arg-asts info caller-env #f 'children)))
    ((tree_reverse_iterate_children) (cons #t (tree-op-iterate arg-asts info caller-env #t 'children)))
    ((tree_delete_children) (cons #t (tree-op-delete-children arg-asts info caller-env)))
    ((tree_delete_subtree) (cons #t (tree-op-delete-subtree arg-asts info caller-env)))
    ((tree_delete_leaf) (cons #t (tree-op-delete-leaf arg-asts info caller-env)))
    ((tree_copy_subtree) (cons #t (tree-op-copy-subtree arg-asts info caller-env)))
    ((tree_splice_children) (cons #t (tree-op-splice-children arg-asts info caller-env)))
    ((tree_splice_subtree) (cons #t (tree-op-splice-subtree arg-asts info caller-env)))
    ((tree_assign) (cons #t (tree-op-assign arg-asts info caller-env #f)))
    ((tree_move) (cons #t (tree-op-assign arg-asts info caller-env #t)))
    ((tree_copy) (cons #t (tree-op-copy arg-asts info caller-env)))
    ((tree_reference) (cons #t (tree-op-reference arg-asts info caller-env #f)))
    ((tree_constant_reference) (cons #t (tree-op-reference arg-asts info caller-env #t)))
    (else #f)))

))
