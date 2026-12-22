;;; Ada.Containers ordered/hashed/bounded map support.
(define-library (tr7-ada container-maps)
  (export install-bounded-hashed-maps-package! install-bounded-maps-package!
          install-hashed-maps-package! install-ordered-maps-package!
          map-check-tampering! map-clear-ref-tampered!
          map-cursor-index-valid? map-delete-range! map-find-index-by-key
          map-info-for-container map-info-for-cursor map-info-for-type
          map-insert-node! map-items map-key-equal? map-length
          map-lower-bound map-make-node map-map-key-location
          map-mark-ref-tampered! map-no-element map-node-element
          reset-map-state!
          map-node-element-location map-node-for-cursor map-node-key
          map-node-key-location map-node-set-element! map-op-first
          map-op-last map-package-info map-resolve-node map-set-items!
          register-map-package! try-execute-map-container-op)
  (import
          (scheme base)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error caddr)
          (only (tr7-ada values) location-get location-set! make-cell make-procedure raise-constraint! raise-program-error! type-name)
          (only (tr7-ada types) container-cursor-index container-cursor-storage container-cursor-type-vector container-cursor-type? container-cursor-value-type container-cursor-value? container-storage-capacity container-storage-items container-storage-length container-storage-set-items-and-length! container-storage-set-length! container-storage-set-tampered! container-storage-tampered? container-vector-storage container-vector-value-type container-vector-value? make-access-type make-container-cursor-type make-container-cursor-value make-container-storage make-container-vector-type make-container-vector-value make-record-type make-record-value record-field-location)
          (only (tr7-ada env) define-object! define-proc! define-type! lookup-type mirror-package! register-package-frame!)
          (only (tr7-ada simple-packages) mark-tagged-type!)
          (only (tr7-ada runtime-values) copy-value)
          (only (tr7-ada container-support) comparator-equal? container-arg-expr container-broad-params container-call-location container-call-map-process container-callback-procedure container-check-capacity! container-check-tampering! container-ensure-capacity! container-eval-expr container-eval-expr-typed container-info container-info-cursor-type container-info-element-access-type container-info-element-type container-info-kind container-items container-length container-named-expr container-positional-exprs container-reference-type container-registry-info-for-type container-registry-ref container-registry-register! container-set-items! container-sort-less? container-vector-expr make-container-reference map-set-out!)
          (only (tr7-ada container-sequences) container-copy-items container-cursor-at container-make-slot-value container-vector-cursors)
          )
  (begin

(define *map-package-registry* '())

(define *map-reference-tampered* '())

;; Hashed maps keep a maintained key index beside the sorted entry vector:
;; buckets hash-value -> nodes, and positions node -> current vector index.
;; Structural shifts update the positions, so lookups do not binary-search by
;; hash.  The index is keyed by the entry vector's identity.
(define *map-hash-indexes* (make-hash-table eq? hash-by-identity))

(define (reset-map-state!)
  (set! *map-package-registry* '())
  (set! *map-reference-tampered* '())
  (set! *map-hash-indexes* (make-hash-table eq? hash-by-identity)))

(define (map-ref-tampered? storage)
  (and (memq storage *map-reference-tampered*) #t))

(define (map-mark-ref-tampered! storage)
  (unless (memq storage *map-reference-tampered*)
    (set! *map-reference-tampered*
          (cons storage *map-reference-tampered*))))

(define (map-clear-ref-tampered! storage)
  (set! *map-reference-tampered*
        (let loop ((s *map-reference-tampered*) (acc '()))
          (cond ((null? s) (reverse acc))
                ((eq? (car s) storage) (loop (cdr s) acc))
                (else (loop (cdr s) (cons (car s) acc)))))))

(define (map-check-tampering! vec)
  (when (or (container-storage-tampered?
             (container-vector-storage vec))
            (map-ref-tampered? (container-vector-storage vec)))
    (raise-program-error! "container tampering detected")))

(define (register-map-package! name info)
  (set! *map-package-registry*
        (container-registry-register! *map-package-registry* name info)))

(define (map-package-info name)
  (container-registry-ref *map-package-registry* name))

(define (map-info-for-type type)
  (container-registry-info-for-type *map-package-registry* type))

(define (map-info-for-container vec)
  (map-info-for-type (container-vector-value-type vec)))

(define (map-info-for-cursor cursor)
  (let ((ctype (and (container-cursor-value? cursor)
                    (container-cursor-value-type cursor))))
    (and (container-cursor-type? ctype)
         (map-info-for-type (container-cursor-type-vector ctype)))))

(define (map-info-node-type info) (list-ref info 9))

(define (map-info-key-type info) (list-ref info 10))

(define (map-info-less info) (list-ref info 11))

(define (map-info-equal info) (list-ref info 12))

(define (map-info-hashed? info)
  (and (>= (length info) 14) (list-ref info 13)))

(define (map-info-hash-fn info) (list-ref info 13))

(define (map-index-buckets index) (vector-ref index 0))

(define (map-index-positions index) (vector-ref index 1))

(define (map-build-hash-index info items n)
  (let ((buckets (make-hash-table eqv?))
        (positions (make-hash-table eq? hash-by-identity))
        (hash-fn (map-info-hash-fn info)))
    (let loop ((i 0))
      (when (< i n)
        (let* ((node (vector-ref items i))
               (h (hash-fn (map-node-key node))))
          (hash-table-set! buckets h
                           (cons node (hash-table-ref/default buckets h '())))
          (hash-table-set! positions node i))
        (loop (+ i 1))))
    (vector buckets positions)))

(define (map-hash-index-existing items)
  (hash-table-ref/default *map-hash-indexes* items #f))

(define (map-hash-index-for info items n)
  ;; Return a valid index for this entry vector, rebuilding it if the entry
  ;; count no longer matches (a defensive check; shifts keep it exact).
  (and (map-info-hashed? info)
       (eq? (container-info-kind info) 'map)
       (let ((index (map-hash-index-existing items)))
         (if (and index
                  (= (hash-table-size (map-index-positions index)) n))
             index
             (let ((index (map-build-hash-index info items n)))
               (hash-table-set! *map-hash-indexes* items index)
               index)))))

(define (map-index-add-node! index hash-fn node position)
  (let* ((buckets (map-index-buckets index))
         (positions (map-index-positions index))
         (h (hash-fn (map-node-key node))))
    (hash-table-set! buckets h
                     (cons node (hash-table-ref/default buckets h '())))
    (hash-table-set! positions node position)))

(define (map-index-remove-node! index hash-fn node)
  (let* ((buckets (map-index-buckets index))
         (positions (map-index-positions index))
         (h (hash-fn (map-node-key node)))
         (bucket (hash-table-ref/default buckets h '())))
    (hash-table-set! buckets h
                     (let loop ((nodes bucket) (kept '()))
                       (cond ((null? nodes) (reverse kept))
                             ((eq? (car nodes) node) (loop (cdr nodes) kept))
                             (else (loop (cdr nodes)
                                         (cons (car nodes) kept))))))
    (hash-table-delete! positions node)))

(define (map-index-set-position! index node position)
  (hash-table-set! (map-index-positions index) node position))

(define (map-key-less? info a b)
  (container-sort-less? (map-info-less info) a b))

(define (map-key-equal? info a b)
  (comparator-equal? (map-info-equal info) a b))

(define (map-node-key node)
  (location-get (record-field-location node 'key)))

(define (map-node-element node)
  (location-get (record-field-location node 'element)))

(define (map-node-key-location node)
  (record-field-location node 'key))

(define (map-node-element-location node)
  (record-field-location node 'element))

(define (map-node-set-element! node value)
  (location-set! (map-node-element-location node) (copy-value value)))

(define (map-make-node info key element)
  (make-record-value
   (map-info-node-type info)
   (list (cons 'key
               (make-cell (map-info-key-type info) #f (copy-value key)))
         (cons 'element
               (make-cell (container-info-element-type info) #t
                          (copy-value element))))))

(define (map-items vec) (container-items vec))

(define (map-length vec) (container-length vec))

(define (map-no-element info)
  (make-container-cursor-value (container-info-cursor-type info) #f -1))

(define (map-set-items! vec items)
  ;; Replacing the entry vector invalidates any maintained hash index.
  (hash-table-delete! *map-hash-indexes*
                      (container-storage-items (container-vector-storage vec)))
  (container-set-items! vec items))

(define (map-hash-lower-bound hash-fn items target n)
  (let loop ((lo 0) (hi n))
    (if (>= lo hi)
        lo
        (let ((mid (quotient (+ lo hi) 2)))
          (if (< (hash-fn (map-node-key (vector-ref items mid))) target)
              (loop (+ mid 1) hi)
              (loop lo mid))))))

(define (map-lower-bound info items key n)
  ;; Entries are kept sorted by key order (or by hash for hashed maps), so
  ;; the insertion point is found by binary search.
  (if (map-info-hashed? info)
      (let* ((hash-fn (map-info-hash-fn info))
             (target (hash-fn key)))
        (let loop ((lo 0) (hi n))
          (if (>= lo hi)
              lo
              (let ((mid (quotient (+ lo hi) 2)))
                (if (<= (hash-fn (map-node-key (vector-ref items mid))) target)
                    (loop (+ mid 1) hi)
                    (loop lo mid))))))
      (let loop ((lo 0) (hi n))
        (if (>= lo hi)
            lo
            (let ((mid (quotient (+ lo hi) 2)))
              (if (map-key-less? info (map-node-key (vector-ref items mid)) key)
                  (loop (+ mid 1) hi)
                  (loop lo mid)))))))

(define (map-find-index-by-key info items key n)
  (if (map-info-hashed? info)
      (let ((index (map-hash-index-for info items n)))
        (if index
            (let* ((hash-fn (map-info-hash-fn info))
                   (target (hash-fn key))
                   (bucket (hash-table-ref/default
                            (map-index-buckets index) target '())))
              (let loop ((nodes bucket))
                (cond ((null? nodes) #f)
                      ((map-key-equal? info (map-node-key (car nodes)) key)
                       (hash-table-ref/default
                        (map-index-positions index) (car nodes) #f))
                      (else (loop (cdr nodes))))))
            ;; Sets share this code but keep the sorted-vector search.
            (let* ((hash-fn (map-info-hash-fn info))
                   (target (hash-fn key))
                   (start (map-hash-lower-bound hash-fn items target n)))
              (let loop ((i start))
                (cond ((>= i n) #f)
                      ((not (= (hash-fn (map-node-key (vector-ref items i)))
                               target))
                       #f)
                      ((map-key-equal? info
                                       (map-node-key (vector-ref items i))
                                       key)
                       i)
                      (else (loop (+ i 1))))))))
      (let ((i (map-lower-bound info items key n)))
        (if (and (< i n)
                 (map-key-equal? info (map-node-key (vector-ref items i)) key))
            i
            #f))))

(define (map-ensure-backing-capacity! vec needed)
  ;; Grow the backing vector geometrically, keeping the live length.
  (let* ((storage (container-vector-storage vec))
         (items (container-storage-items storage))
         (capacity (vector-length items))
         (length (container-storage-length storage)))
    (when (> needed capacity)
      (let* ((new-capacity (max needed 4
                                (if (= capacity 0) 1 (* capacity 2))))
             (new (make-vector new-capacity))
             (index (map-hash-index-existing items)))
        (vector-copy! new 0 items 0 length)
        ;; Keep the maintained hash index attached to the same entries.
        (when index
          (hash-table-delete! *map-hash-indexes* items)
          (hash-table-set! *map-hash-indexes* new index))
        (container-storage-set-items-and-length! storage new length)))))

(define (map-insert-node! vec info index node)
  (let* ((n (map-length vec))
         (index (max 0 (min index n))))
    (container-check-capacity! vec (+ n 1))
    (map-ensure-backing-capacity! vec (+ n 1))
    (let* ((items (map-items vec))
           (hash-index (map-hash-index-existing items)))
      (if hash-index
          (let ((hash-fn (map-info-hash-fn info)))
            ;; Shift right in place, keeping indexed positions current.
            (let loop ((i n))
              (when (> i index)
                (let ((moved (vector-ref items (- i 1))))
                  (vector-set! items i moved)
                  (map-index-set-position! hash-index moved i))
                (loop (- i 1))))
            (vector-set! items index node)
            (map-index-add-node! hash-index hash-fn node index))
          (begin
            ;; No maintained index: plain in-place shift.
            (let loop ((i n))
              (when (> i index)
                (vector-set! items i (vector-ref items (- i 1)))
                (loop (- i 1))))
            (vector-set! items index node))))
    (container-storage-set-length!
     (container-vector-storage vec) (+ n 1))
    (container-ensure-capacity! (container-vector-storage vec) (+ n 1))))

(define (map-delete-range! vec index count)
  (let* ((storage (container-vector-storage vec))
         (old (container-storage-items storage))
         (n (container-storage-length storage))
         (index (max 0 (min index n)))
         (count (max 0 (min count (- n index))))
         (new-length (- n count)))
    (when (> count 0)
      (let* ((hash-index (map-hash-index-existing old))
             (hash-fn (and hash-index
                           (let ((info (map-info-for-container vec)))
                             (and info (map-info-hash-fn info))))))
        (if (and hash-index hash-fn)
            (begin
              ;; Drop removed nodes from the maintained index first.
              (let loop ((i index))
                (when (< i (+ index count))
                  (map-index-remove-node!
                   hash-index hash-fn (vector-ref old i))
                  (loop (+ i 1))))
              ;; Shift left in place, keeping indexed positions current.
              (let loop ((i index) (j (+ index count)))
                (when (< j n)
                  (let ((moved (vector-ref old j)))
                    (vector-set! old i moved)
                    (map-index-set-position! hash-index moved i)
                    (loop (+ i 1) (+ j 1)))))
              (let loop ((i new-length))
                (when (< i n)
                  (vector-set! old i #f)
                  (loop (+ i 1)))))
            (begin
              ;; No usable index: plain in-place shift and release.
              (when hash-index
                (hash-table-delete! *map-hash-indexes* old))
              (let loop ((i index) (j (+ index count)))
                (when (< j n)
                  (vector-set! old i (vector-ref old j))
                  (loop (+ i 1) (+ j 1))))
              (let loop ((i new-length))
                (when (< i n)
                  (vector-set! old i #f)
                  (loop (+ i 1))))))))
    ;; Do not retain an index for an emptied map.
    (when (= new-length 0)
      (hash-table-delete! *map-hash-indexes* old))
    (container-storage-set-length! storage new-length)))

(define (map-cursor-index-valid? cursor)
  (and (container-cursor-value? cursor)
       (container-cursor-storage cursor)
       (>= (container-cursor-index cursor) 0)
       (< (container-cursor-index cursor)
          (container-storage-length
           (container-cursor-storage cursor)))))

(define (map-cursor-for-container-valid? cursor vec info)
  (and (map-cursor-index-valid? cursor)
       (eq? (container-cursor-storage cursor)
            (container-vector-storage vec))
       (eq? (type-name (container-cursor-value-type cursor))
            (type-name (container-info-cursor-type info)))))

(define (map-node-for-cursor info cursor)
  (if (not (map-cursor-index-valid? cursor))
      (raise-constraint! "map cursor does not designate an element")
      (vector-ref
       (container-storage-items (container-cursor-storage cursor))
       (container-cursor-index cursor))))

(define (map-node-location-by-key vec info key)
  (let* ((items (map-items vec))
         (idx (map-find-index-by-key info items key (map-length vec))))
    (if (not idx)
        (raise-constraint! "key not found in map")
        (map-node-element-location (vector-ref items idx)))))

(define (map-map-key-location vec key)
  (let ((info (or (map-info-for-container vec)
                  (ada-internal-error "expected an Ordered_Maps map"))))
    (if (container-cursor-value? key)
        (if (not (map-cursor-index-valid? key))
            (raise-constraint! "map cursor does not designate an element")
            (map-node-element-location (map-node-for-cursor info key)))
        (map-node-location-by-key vec info key))))

(define (map-container-key-args args env)
  (let* ((vec (container-vector-expr args env))
         (info (or (map-info-for-container vec)
                   (ada-internal-error "expected an Ordered_Maps map")))
         (named-key (container-named-expr args 'key))
         (ps (container-positional-exprs args))
         (key-expr (or named-key
                       (and (pair? ps) (pair? (cdr ps)) (cadr ps)))))
    (if (not key-expr)
        (ada-internal-error "map operation missing Key argument")
        (list vec info (container-eval-expr key-expr env)))))

(define (map-resolve-node args info env)
  (let* ((named-key (container-named-expr args 'key))
         (named-pos (container-named-expr args 'position)))
    (cond
      (named-key
       (let* ((vec (container-vector-expr args env))
              (minfo (or (map-info-for-container vec) info))
              (key (container-eval-expr named-key env))
              (items (map-items vec))
              (idx (map-find-index-by-key minfo items key (map-length vec))))
         (if (not idx)
             (raise-constraint! "key not found in map")
             (list (vector-ref items idx)
                   (container-vector-storage vec)
                   minfo))))
      (named-pos
       (let* ((cursor (container-eval-expr named-pos env))
              (minfo (or (map-info-for-cursor cursor) info))
              (node (map-node-for-cursor minfo cursor)))
         (list node (container-cursor-storage cursor) minfo)))
      (else
       (let* ((ps (container-positional-exprs args))
              (values (map (lambda (e) (container-eval-expr e env)) ps)))
         (cond
           ((and (pair? values) (container-cursor-value? (car values)))
            (let* ((cursor (car values))
                   (minfo (or (map-info-for-cursor cursor) info))
                   (node (map-node-for-cursor minfo cursor)))
              (list node (container-cursor-storage cursor) minfo)))
           ((and (pair? values) (pair? (cdr values))
                 (container-vector-value? (car values)))
            (let* ((vec (car values))
                   (minfo (or (map-info-for-container vec) info))
                   (target (cadr values)))
              (cond
                ((container-cursor-value? target)
                 (list (map-node-for-cursor minfo target)
                       (container-cursor-storage target) minfo))
                (else
                 (let* ((items (map-items vec))
                        (idx (map-find-index-by-key minfo items target
                                                   (map-length vec))))
                   (if (not idx)
                       (raise-constraint! "key not found in map")
                       (list (vector-ref items idx)
                             (container-vector-storage vec)
                             minfo)))))))
           (else
            (ada-internal-error "invalid map element selector"))))))))

(define (map-op-length args info env)
  (map-length (container-vector-expr args env)))

(define (map-op-is-empty args info env)
  (= (map-length (container-vector-expr args env)) 0))

(define (map-op-first args info env)
  (let ((vec (container-vector-expr args env)))
    (container-cursor-at vec 0 info)))

(define (map-op-last args info env)
  (let* ((vec (container-vector-expr args env))
         (n (map-length vec)))
    (container-cursor-at vec (- n 1) info)))

(define (map-op-first-element args info env)
  (let* ((vec (container-vector-expr args env))
         (items (map-items vec)))
    (if (= (map-length vec) 0)
        (raise-constraint! "First_Element on empty map")
        (copy-value (map-node-element (vector-ref items 0))))))

(define (map-op-last-element args info env)
  (let* ((vec (container-vector-expr args env))
         (items (map-items vec))
         (n (map-length vec)))
    (if (= n 0)
        (raise-constraint! "Last_Element on empty map")
        (copy-value (map-node-element (vector-ref items (- n 1)))))))

(define (map-op-first-key args info env)
  (let* ((vec (container-vector-expr args env))
         (items (map-items vec)))
    (if (= (map-length vec) 0)
        (raise-constraint! "First_Key on empty map")
        (copy-value (map-node-key (vector-ref items 0))))))

(define (map-op-last-key args info env)
  (let* ((vec (container-vector-expr args env))
         (items (map-items vec))
         (n (map-length vec)))
    (if (= n 0)
        (raise-constraint! "Last_Key on empty map")
        (copy-value (map-node-key (vector-ref items (- n 1)))))))

(define (map-op-element args info env)
  (let ((node (car (map-resolve-node args info env))))
    (copy-value (map-node-element node))))

(define (map-op-key args info env)
  (let ((node (car (map-resolve-node args info env))))
    (copy-value (map-node-key node))))

(define (map-key-operand-key info value)
  (if (container-cursor-value? value)
      (let ((minfo (or (map-info-for-cursor value) info)))
        (map-node-key (map-node-for-cursor minfo value)))
      value))

(define (map-op-equivalent-keys args info env)
  (let* ((left (container-eval-expr (container-arg-expr args 'left 0) env))
         (right (container-eval-expr (container-arg-expr args 'right 1) env))
         (left-key (map-key-operand-key info left))
         (right-key (map-key-operand-key info right)))
    (if (map-key-equal? info left-key right-key) #t #f)))

(define (map-op-contains args info env)
  (let* ((triple (map-container-key-args args env))
         (vec (car triple))
         (minfo (cadr triple))
         (key (caddr triple)))
    (if (map-find-index-by-key minfo (map-items vec) key (map-length vec))
        #t #f)))

(define (map-op-find args info env reverse?)
  (let* ((triple (map-container-key-args args env))
         (vec (car triple))
         (minfo (cadr triple))
         (key (caddr triple))
         (items (map-items vec))
         (n (map-length vec))
         (idx (map-find-index-by-key minfo items key n)))
    (if (not idx)
        (map-no-element info)
        (container-cursor-at vec idx info))))

(define (map-op-floor args info env)
  (let* ((triple (map-container-key-args args env))
         (vec (car triple))
         (minfo (cadr triple))
         (key (caddr triple))
         (items (map-items vec))
         (n (map-length vec))
         (i (map-lower-bound minfo items key n)))
    (let ((idx (cond
                 ((and (< i n)
                       (map-key-equal? minfo
                                       (map-node-key (vector-ref items i))
                                       key))
                  i)
                 ((> i 0) (- i 1))
                 (else #f))))
      (if (not idx)
          (map-no-element info)
          (container-cursor-at vec idx info)))))

(define (map-op-ceiling args info env)
  (let* ((triple (map-container-key-args args env))
         (vec (car triple))
         (minfo (cadr triple))
         (key (caddr triple))
         (items (map-items vec))
         (n (map-length vec))
         (i (map-lower-bound minfo items key n)))
    (if (>= i n)
        (map-no-element info)
        (container-cursor-at vec i info))))

(define (map-op-insert args info env include?)
  (let* ((vec (container-vector-expr args env))
         (minfo (or (map-info-for-container vec) info))
         (ps (container-positional-exprs args))
         (user-ps (if (pair? ps) (cdr ps) '()))
         (named-key (container-named-expr args 'key))
         (named-new (container-named-expr args 'new_item))
         (named-pos (container-named-expr args 'position))
         (named-ins (container-named-expr args 'inserted))
         (key-expr (or named-key
                       (and (pair? user-ps) (car user-ps))))
         (pos-expr (or named-pos
                       (cond
                         ((= (length user-ps) 4) (list-ref user-ps 2))
                         ((and (not named-pos) (not named-ins)
                               (= (length user-ps) 3))
                          (caddr user-ps))
                         (else #f))))
         (ins-expr (or named-ins
                       (and (= (length user-ps) 4)
                            (list-ref user-ps 3))))
         (new-expr (or named-new
                       (cond
                         ((and (or named-pos named-ins)
                               (>= (length user-ps) 2))
                          (cadr user-ps))
                         ((= (length user-ps) 4) (cadr user-ps))
                         ((= (length user-ps) 2) (cadr user-ps))
                         (else #f))))
         (key (container-eval-expr key-expr env))
         (new-item (if new-expr
                       (container-eval-expr new-expr env)
                       (container-make-slot-value minfo env)))
         (items (map-items vec))
         (n (map-length vec))
         (idx (map-find-index-by-key minfo items key n)))
    (map-check-tampering! vec)
    (cond
      (idx
       (if include?
           (map-node-set-element! (vector-ref items idx) new-item)
           (if (or pos-expr ins-expr)
               (begin
                 (when pos-expr
                   (map-set-out! pos-expr env
                                 (container-cursor-at vec idx info)))
                 (when ins-expr
                   (map-set-out! ins-expr env #f)))
               (raise-constraint! "Insert duplicate key"))))
      (else
       (let* ((insert-at (map-lower-bound minfo items key n))
              (node (map-make-node minfo key new-item)))
         (map-insert-node! vec minfo insert-at node)
         (when pos-expr
           (map-set-out! pos-expr env
                         (container-cursor-at vec insert-at info)))
         (when ins-expr
           (map-set-out! ins-expr env #t)))))
    #f))

(define (map-op-replace-element args info env)
  (let* ((vec (container-vector-expr args env))
         (minfo (or (map-info-for-container vec) info))
         (ps (container-positional-exprs args))
         (user-ps (if (pair? ps) (cdr ps) '()))
         (named-pos (container-named-expr args 'position))
         (named-key (container-named-expr args 'key))
         (named-new (container-named-expr args 'new_item))
         (target-expr (or named-pos named-key
                          (and (pair? user-ps) (car user-ps))))
         (new-expr (or named-new
                       (and (>= (length user-ps) 2) (cadr user-ps))))
         (target (container-eval-expr target-expr env))
         (new-item (container-eval-expr-typed
                    new-expr env (container-info-element-type info)))
         (items (map-items vec))
         (idx (if (container-cursor-value? target)
                  (let ((i (container-cursor-index target)))
                    (and (map-cursor-for-container-valid?
                          target vec minfo) i))
                  (map-find-index-by-key minfo items target
                                         (map-length vec)))))
    (if (not idx)
        (raise-constraint! "Replace_Element invalid position")
        (map-node-set-element! (vector-ref items idx) new-item))
    #f))

(define (map-op-replace args info env)
  (let* ((triple (map-container-key-args args env))
         (vec (car triple))
         (minfo (cadr triple))
         (key (caddr triple))
         (ps (container-positional-exprs args))
         (user-ps (if (pair? ps) (cdr ps) '()))
         (new-expr (or (container-named-expr args 'new_item)
                       (and (>= (length user-ps) 2) (cadr user-ps))))
         (new-item (container-eval-expr new-expr env))
         (items (map-items vec))
         (idx (map-find-index-by-key minfo items key (map-length vec))))
    (if (not idx)
        (raise-constraint! "Replace key not found in map")
        (map-node-set-element! (vector-ref items idx) new-item))
    #f))

(define (map-op-delete args info env)
  (let* ((vec (container-vector-expr args env))
         (minfo (or (map-info-for-container vec) info))
         (ps (container-positional-exprs args))
         (user-ps (if (pair? ps) (cdr ps) '()))
         (named-pos (container-named-expr args 'position))
         (named-key (container-named-expr args 'key))
         (named-count (container-named-expr args 'count))
         (target-expr (or named-pos named-key
                          (and (pair? user-ps) (car user-ps))))
         (target (container-eval-expr target-expr env))
         (count (if named-count
                    (container-eval-expr named-count env)
                    1))
         (items (map-items vec))
         (idx (if (container-cursor-value? target)
                  (if (map-cursor-for-container-valid?
                       target vec minfo)
                      (container-cursor-index target)
                      #f)
                  (map-find-index-by-key minfo items target
                                         (map-length vec)))))
    (map-check-tampering! vec)
    (if (not idx)
        (if named-key
            (raise-constraint! "Delete key not found in map")
            (raise-constraint! "Delete invalid position"))
        (map-delete-range! vec idx count))
    #f))

(define (map-op-exclude args info env)
  (let* ((triple (map-container-key-args args env))
         (vec (car triple))
         (minfo (cadr triple))
         (key (caddr triple))
         (items (map-items vec))
         (idx (map-find-index-by-key minfo items key (map-length vec))))
    (map-check-tampering! vec)
    (when idx
      (map-delete-range! vec idx 1))
    #f))

(define (map-op-delete-first args info env)
  (let* ((vec (container-vector-expr args env))
         (count-expr (or (container-named-expr args 'count)
                         (container-arg-expr args 'count 1)))
         (count (if count-expr (container-eval-expr count-expr env) 1)))
    (map-check-tampering! vec)
    (map-delete-range! vec 0 count)
    #f))

(define (map-op-delete-last args info env)
  (let* ((vec (container-vector-expr args env))
         (count-expr (or (container-named-expr args 'count)
                         (container-arg-expr args 'count 1)))
         (count (if count-expr (container-eval-expr count-expr env) 1))
         (n (map-length vec)))
    (map-check-tampering! vec)
    (map-delete-range! vec (max 0 (- n count)) count)
    #f))

(define (map-op-clear args info env)
  (let* ((vec (container-vector-expr args env))
         (storage (container-vector-storage vec))
         (items (container-storage-items storage))
         (n (container-storage-length storage)))
    (container-check-tampering! vec)
    (hash-table-delete! *map-hash-indexes* items)
    ;; Drop element references but keep the backing vector for reuse.
    (let loop ((i 0))
      (when (< i n)
        (vector-set! items i #f)
        (loop (+ i 1))))
    (container-storage-set-length! storage 0)
    (container-storage-set-tampered! storage #f)
    (map-clear-ref-tampered! storage)
    #f))

(define (map-op-assign args info env)
  (let* ((target (container-vector-expr args env))
         (source-expr (or (container-named-expr args 'source)
                          (let ((ps (container-positional-exprs args)))
                            (and (pair? ps) (pair? (cdr ps)) (cadr ps)))))
         (source (container-eval-expr source-expr env)))
    (map-check-tampering! target)
    (map-check-tampering! source)
    (container-check-capacity! target (map-length source))
    (map-set-items! target (container-copy-items (map-items source)
                                                (map-length source)))
    (map-clear-ref-tampered! (container-vector-storage target))
    #f))

(define (map-op-move args info env)
  (let* ((target (container-vector-expr args env))
         (source-expr (or (container-named-expr args 'source)
                          (let ((ps (container-positional-exprs args)))
                            (and (pair? ps) (pair? (cdr ps)) (cadr ps)))))
         (source (container-eval-expr source-expr env)))
    (map-check-tampering! target)
    (map-check-tampering! source)
    (container-check-capacity! target (map-length source))
    (map-set-items! target (container-copy-items (map-items source)
                                                (map-length source)))
    (map-clear-ref-tampered! (container-vector-storage target))
    (map-set-items! source (make-vector 0))
    (container-storage-set-tampered! (container-vector-storage source) #f)
    (map-clear-ref-tampered! (container-vector-storage source))
    #f))

(define (map-op-capacity args info env)
  (container-storage-capacity
   (container-vector-storage (container-vector-expr args env))))

(define (map-op-reserve args info env)
  (let* ((vec (container-vector-expr args env))
         (cap-expr (or (container-named-expr args 'capacity)
                       (container-arg-expr args 'capacity 1)))
         (cap (container-eval-expr cap-expr env)))
    (container-check-capacity! vec cap)
    (container-ensure-capacity! (container-vector-storage vec) cap)
    (map-ensure-backing-capacity! vec cap)
    #f))

(define (map-op-default-modulus args info env)
  (let* ((cap-expr (or (container-named-expr args 'capacity)
                       (container-arg-expr args 'capacity 0)))
         (cap (if cap-expr (container-eval-expr cap-expr env) 0)))
    (max 1 cap)))

(define (map-op-copy args info env)
  (let* ((source-expr (or (container-named-expr args 'source)
                          (let ((ps (container-positional-exprs args)))
                            (and (pair? ps) (car ps)))))
         (source (container-eval-expr source-expr env)))
    (copy-value source)))

(define (map-op-reference args info env constant?)
  (let* ((resolved (map-resolve-node args info env))
         (node (car resolved))
         (storage (cadr resolved))
         (minfo (caddr resolved))
         (location (map-node-element-location node))
         (ref-type (container-reference-type minfo constant?))
         (access-type (container-info-element-access-type minfo)))
    (map-mark-ref-tampered! storage)
    (make-container-reference ref-type access-type location)))

(define (map-op-query args info env update?)
  (let* ((resolved (map-resolve-node args info env))
         (node (car resolved))
         (storage (cadr resolved))
         (minfo (caddr resolved))
         (key-location (map-node-key-location node))
         (elem-location (map-node-element-location node))
         (ps (container-positional-exprs args))
         (process-expr (or (container-named-expr args 'process)
                           (and (pair? ps) (car (reverse ps))))))
    (let ((callback (container-callback-procedure
                     (container-eval-expr process-expr env)))
          (saved (container-storage-tampered? storage)))
      (container-storage-set-tampered! storage #t)
      (guard (e (#t (container-storage-set-tampered! storage saved) (raise e)))
        (container-call-map-process
         callback key-location elem-location env))
      (container-storage-set-tampered! storage saved)
      #f)))

(define (map-op-iterate args info env reverse?)
  (let* ((vec (container-vector-expr args env))
         (start-expr (container-arg-expr args 'start 1))
         (process-expr (container-named-expr args 'process)))
    (if process-expr
        (let* ((start (and start-expr (container-eval-expr start-expr env)))
               (callback (container-callback-procedure
                          (container-eval-expr process-expr env)))
               (cursors (container-vector-cursors vec info start reverse?))
               (storage (container-vector-storage vec))
               (saved (container-storage-tampered? storage)))
          (container-storage-set-tampered! storage #t)
          (guard (e (#t (container-storage-set-tampered! storage saved)
                        (raise e)))
            (for-each
             (lambda (cursor)
               (container-call-location
                callback (make-cell (container-info-cursor-type info) #f cursor)
                env))
             cursors))
          (container-storage-set-tampered! storage saved)
          #f)
        (vector 'container-vector-iterator info vec
                (and start-expr (container-eval-expr start-expr env))))))

(define (map-op-reverse-iterate args info env)
  (map-op-iterate args info env #t))

(define (install-map-package! name frame env key-type element-type
                              less-comparator eq-comparator hashed?
                              hash-fn bounded?)
  (let* ((pkg (symbol->string name))
         (count-type (or (lookup-type 'count_type env)
                         (lookup-type 'integer env)))
         (bool-type (lookup-type 'boolean env))
         (map-type (make-container-vector-type
                    (string->symbol (string-append pkg ".map"))
                    element-type key-type #f 0
                    (if bounded? 'bounded #f)))
         (cursor-type (make-container-cursor-type
                       (string->symbol (string-append pkg ".cursor"))
                       map-type))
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
         (node-type
          (make-record-type
           (string->symbol (string-append pkg ".node"))
           (list (list 'key key-type)
                 (list 'element element-type))))
         (info (append (container-info map-type cursor-type count-type
                                       element-type 0 constant-ref-type
                                       ref-type element-access-type)
                       (list 'map node-type key-type
                             less-comparator eq-comparator)
                       (if hash-fn (list hash-fn) '())))
         (params (append
                  (container-broad-params info)
                  (list (list 'key 'in key-type #t)
                        (list 'inserted 'out bool-type #t)
                        (list 'left 'in key-type #t)
                        (list 'right 'in key-type #t)))))
    (mark-tagged-type! (type-name map-type) #f)
    (mark-tagged-type! (type-name cursor-type) #f)
    (define-type! 'map map-type (list frame))
    (define-type! 'cursor cursor-type (list frame))
    (define-type! 'constant_reference_type constant-ref-type (list frame))
    (define-type! 'reference_type ref-type (list frame))
    (define-object! 'empty_map
                    (make-cell map-type #f
                               (make-container-vector-value
                                map-type
                                (make-container-storage 0 (make-vector 0))))
                    (list frame))
    (define-object! 'no_element
                    (make-cell cursor-type #f (map-no-element info))
                    (list frame))
    (for-each
     (lambda (entry)
       (define-proc!
        (car entry)
        (make-procedure (car entry) params (cadr entry) #f
                        (list 'container-op (caddr entry) info) env)
        (list frame)))
     (list
      (list 'insert #f 'map_insert)
      (list 'include #f 'map_include)
      (list 'replace #f 'map_replace)
      (list 'replace_element #f 'map_replace_element)
      (list 'assign #f 'map_assign)
      (list 'move #f 'map_move)
      (list 'clear #f 'map_clear)
      (list 'delete #f 'map_delete)
      (list 'delete_first #f 'map_delete_first)
      (list 'delete_last #f 'map_delete_last)
      (list 'exclude #f 'map_exclude)
      (list 'length count-type 'map_length)
      (list 'capacity count-type 'map_capacity)
      (list 'reserve_capacity #f 'map_reserve)
      (list 'is_empty bool-type 'map_is_empty)
      (list 'first cursor-type 'map_first)
      (list 'last cursor-type 'map_last)
      (list 'first_element element-type 'map_first_element)
      (list 'last_element element-type 'map_last_element)
      (list 'first_key key-type 'map_first_key)
      (list 'last_key key-type 'map_last_key)
      (list 'element element-type 'map_element)
      (list 'key key-type 'map_key)
      (list 'equivalent_keys bool-type 'map_equivalent_keys)
      (list 'find cursor-type 'map_find)
      (list 'floor cursor-type 'map_floor)
      (list 'ceiling cursor-type 'map_ceiling)
      (list 'contains bool-type 'map_contains)
      (list 'has_element bool-type 'has_element)
      (list 'next cursor-type 'next)
      (list 'previous cursor-type 'previous)
      (list 'query_element #f 'map_query)
      (list 'update_element #f 'map_update)
      (list 'iterate map-type 'map_iterate)
      (list 'reverse_iterate #f 'map_reverse_iterate)
      (list 'reference ref-type 'map_reference)
      (list 'constant_reference constant-ref-type 'map_constant_reference)
      (list 'copy map-type 'map_copy)))
    (when (and bounded? hashed?)
      (define-proc!
       'default_modulus
       (make-procedure 'default_modulus params count-type #f
                       (list 'container-op 'map_default_modulus info) env)
       (list frame)))
    (register-map-package! name info)
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (install-ordered-maps-package! name frame env key-type element-type
                                       less-comparator eq-comparator)
  (install-map-package! name frame env key-type element-type
                        less-comparator eq-comparator #f #f #f))

(define (install-hashed-maps-package! name frame env key-type element-type
                                      eq-comparator hash-fn)
  (install-map-package! name frame env key-type element-type
                        '< eq-comparator #t hash-fn #f))

(define (install-bounded-maps-package! name frame env key-type element-type
                                       less-comparator eq-comparator)
  (install-map-package! name frame env key-type element-type
                        less-comparator eq-comparator #f #f #t))

(define (install-bounded-hashed-maps-package!
         name frame env key-type element-type eq-comparator hash-fn)
  (install-map-package! name frame env key-type element-type
                        '< eq-comparator #t hash-fn #t))

(define (try-execute-map-container-op op info arg-asts caller-env)
  (case op
    ((map_insert) (cons #t (map-op-insert arg-asts info caller-env #f)))
    ((map_include) (cons #t (map-op-insert arg-asts info caller-env #t)))
    ((map_replace) (cons #t (map-op-replace arg-asts info caller-env)))
    ((map_replace_element) (cons #t (map-op-replace-element arg-asts info caller-env)))
    ((map_assign) (cons #t (map-op-assign arg-asts info caller-env)))
    ((map_move) (cons #t (map-op-move arg-asts info caller-env)))
    ((map_clear) (cons #t (map-op-clear arg-asts info caller-env)))
    ((map_delete) (cons #t (map-op-delete arg-asts info caller-env)))
    ((map_delete_first) (cons #t (map-op-delete-first arg-asts info caller-env)))
    ((map_delete_last) (cons #t (map-op-delete-last arg-asts info caller-env)))
    ((map_exclude) (cons #t (map-op-exclude arg-asts info caller-env)))
    ((map_length) (cons #t (map-op-length arg-asts info caller-env)))
    ((map_is_empty) (cons #t (map-op-is-empty arg-asts info caller-env)))
    ((map_first) (cons #t (map-op-first arg-asts info caller-env)))
    ((map_last) (cons #t (map-op-last arg-asts info caller-env)))
    ((map_first_element) (cons #t (map-op-first-element arg-asts info caller-env)))
    ((map_last_element) (cons #t (map-op-last-element arg-asts info caller-env)))
    ((map_first_key) (cons #t (map-op-first-key arg-asts info caller-env)))
    ((map_last_key) (cons #t (map-op-last-key arg-asts info caller-env)))
    ((map_element) (cons #t (map-op-element arg-asts info caller-env)))
    ((map_key) (cons #t (map-op-key arg-asts info caller-env)))
    ((map_equivalent_keys) (cons #t (map-op-equivalent-keys arg-asts info caller-env)))
    ((map_find) (cons #t (map-op-find arg-asts info caller-env #f)))
    ((map_floor) (cons #t (map-op-floor arg-asts info caller-env)))
    ((map_ceiling) (cons #t (map-op-ceiling arg-asts info caller-env)))
    ((map_contains) (cons #t (map-op-contains arg-asts info caller-env)))
    ((map_query) (cons #t (map-op-query arg-asts info caller-env #f)))
    ((map_update) (cons #t (map-op-query arg-asts info caller-env #t)))
    ((map_iterate) (cons #t (map-op-iterate arg-asts info caller-env #f)))
    ((map_reverse_iterate) (cons #t (map-op-reverse-iterate arg-asts info caller-env)))
    ((map_reference) (cons #t (map-op-reference arg-asts info caller-env #f)))
    ((map_constant_reference) (cons #t (map-op-reference arg-asts info caller-env #t)))
    ((map_default_modulus) (cons #t (map-op-default-modulus arg-asts info caller-env)))
    ((map_capacity) (cons #t (map-op-capacity arg-asts info caller-env)))
    ((map_reserve) (cons #t (map-op-reserve arg-asts info caller-env)))
    ((map_copy) (cons #t (map-op-copy arg-asts info caller-env)))
    (else #f)))

))
