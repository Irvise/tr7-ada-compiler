;;; Ada.Containers ordered/hashed/bounded set support.
(define-library (tr7-ada container-sets)
  (export container-set-binary-op install-bounded-hashed-sets-package!
          install-bounded-sets-package! install-hashed-sets-package!
          install-ordered-sets-package! set-info-for-container set-info?
          set-node-set-element! set-remove-node-from-storage!
          set-replace-node-sorted!
          try-execute-set-container-op)
  (import
          (scheme base)
          (only (tr7-ada util) ada-internal-error cadddr caddr)
          (only (tr7-ada values) location-force-set! make-cell make-procedure raise-constraint! type-name)
          (only (tr7-ada types) container-cursor-index container-cursor-node container-cursor-set-index! container-cursor-set-node! container-cursor-value? container-entry-store-delete-range! container-entry-store-from-vector container-entry-store-node-at container-entry-store-node-rank container-items-ref container-storage-items container-storage-length container-storage-set-items! container-storage-set-length! container-storage-set-tampered! container-storage-tampered? container-vector-storage container-vector-value-type container-vector-value? make-access-type make-container-cursor-type make-container-storage make-container-vector-type make-container-vector-value make-record-type)
          (only (tr7-ada env) define-object! define-proc! define-type! lookup-type mirror-package! register-package-frame!)
          (only (tr7-ada simple-packages) mark-tagged-type!)
          (only (tr7-ada runtime-values) copy-value value-equal?)
          (only (tr7-ada container-support) container-arg-expr container-broad-params container-call-location container-callback-procedure container-check-tampering! container-eval-expr container-eval-expr-typed container-info container-info-element-type container-info-kind container-named-expr container-positional-exprs container-vector-expr map-set-out!)
          (only (tr7-ada container-sequences) container-copy-items container-cursor-at container-make-slot-value container-op-set-length)
          (only (tr7-ada container-maps) map-check-tampering! map-clear-ref-tampered! map-clear-storage! map-cursor-for-container-valid? map-cursor-index-valid? map-cursor-rank map-delete-range! map-entry-store? map-find-index-by-key map-info-for-container map-info-for-cursor map-insert-node! map-items map-key-equal? map-length map-lower-bound map-make-node map-no-element map-node-element map-node-element-location map-node-for-cursor map-node-key map-node-key-location map-node-set-element! map-op-first map-op-last map-resolve-node map-set-items! register-map-package!)
          )
  (begin

(define (set-info? info)
  (and (>= (length info) 13) (eq? (container-info-kind info) 'set)))

(define (set-info-for-container vec)
  (let ((info (map-info-for-container vec)))
    (and info (set-info? info) info)))

(define (set-node-set-element! node value)
  (location-force-set! (map-node-key-location node) (copy-value value))
  (map-node-set-element! node value))

(define (set-make-node info element)
  (map-make-node info element element))

(define (set-new-value-like vec items)
  (if (map-entry-store? items)
      (make-container-vector-value
       (container-vector-value-type vec)
       (make-container-storage
        (max 0 (container-storage-length (container-vector-storage vec)))
        items))
      (let ((n (vector-length items)))
        (make-container-vector-value
         (container-vector-value-type vec)
         (make-container-storage
          n (container-entry-store-from-vector items n))))))

(define (set-copy-items-filtered items pred n)
  (let loop ((i 0) (acc '()))
    (if (>= i n)
        (list->vector (reverse acc))
        (let ((node (container-items-ref items i)))
          (if (pred node)
              (loop (+ i 1) (cons (copy-value node) acc))
              (loop (+ i 1) acc))))))

(define (set-contains-index? info items key n)
  (map-find-index-by-key info items key n))

(define (set-algebra-value op left right info)
  (let* ((left-items (map-items left))
         (right-items (map-items right))
         (left-n (map-length left))
         (right-n (map-length right)))
    (case op
      ((union)
       (let* ((result (set-new-value-like
                       left (set-copy-items-filtered left-items
                                                     (lambda (n) #t)
                                                     left-n))))
         (let loop ((i 0))
           (when (< i right-n)
             (let* ((node (container-items-ref right-items i))
                    (key (map-node-key node))
                    (items (map-items result)))
               (if (not (set-contains-index? info items key
                                             (map-length result)))
                   (map-insert-node! result info
                                     (map-lower-bound info items key
                                                      (map-length result))
                                     (copy-value node))))
             (loop (+ i 1))))
         result))
      ((intersection)
       (set-new-value-like
        left
        (set-copy-items-filtered
         left-items
         (lambda (n)
           (set-contains-index? info right-items (map-node-key n) right-n))
         left-n)))
      ((difference)
       (set-new-value-like
        left
        (set-copy-items-filtered
         left-items
         (lambda (n)
           (not (set-contains-index? info right-items
                                     (map-node-key n) right-n)))
         left-n)))
      ((symmetric-difference)
       (let* ((result (set-new-value-like
                       left
                       (set-copy-items-filtered
                        left-items
                        (lambda (n)
                          (not (set-contains-index? info right-items
                                                    (map-node-key n)
                                                    right-n)))
                        left-n))))
         (let loop ((i 0))
           (when (< i right-n)
             (let* ((node (container-items-ref right-items i))
                    (key (map-node-key node))
                    (items (map-items result)))
               (if (not (set-contains-index? info left-items key left-n))
                   (map-insert-node! result info
                                     (map-lower-bound info items key
                                                      (map-length result))
                                     (copy-value node))))
             (loop (+ i 1))))
         result))
      (else (ada-internal-error "unknown set algebra operation")))))

(define (set-arg-container-item args env)
  (let* ((vec (container-vector-expr args env))
         (info (or (set-info-for-container vec)
                   (map-info-for-container vec)
                   (ada-internal-error "expected an Ordered_Sets set")))
         (named-item (or (container-named-expr args 'item)
                         (container-named-expr args 'new_item)))
         (ps (container-positional-exprs args))
         (item-expr (or named-item
                        (and (pair? ps) (pair? (cdr ps)) (cadr ps)))))
    (if (not item-expr)
        (ada-internal-error "set operation missing Item argument")
        (list vec info (container-eval-expr item-expr env)))))

(define (set-op-length args info env)
  (map-length (container-vector-expr args env)))

(define (set-op-is-empty args info env)
  (= (map-length (container-vector-expr args env)) 0))

(define (set-op-first args info env) (map-op-first args info env))

(define (set-op-last args info env) (map-op-last args info env))

(define (set-op-first-element args info env)
  (let* ((vec (container-vector-expr args env))
         (items (map-items vec)))
    (if (= (map-length vec) 0)
        (raise-constraint! "First_Element on empty set")
        (copy-value (map-node-element (container-items-ref items 0))))))

(define (set-op-last-element args info env)
  (let* ((vec (container-vector-expr args env))
         (items (map-items vec))
         (n (map-length vec)))
    (if (= n 0)
        (raise-constraint! "Last_Element on empty set")
        (copy-value (map-node-element (container-items-ref items (- n 1)))))))

(define (set-op-element args info env)
  (let ((node (car (map-resolve-node args info env))))
    (copy-value (map-node-element node))))

(define (set-op-insert args info env include?)
  (let* ((vec (container-vector-expr args env))
         (minfo (or (set-info-for-container vec) info))
         (ps (container-positional-exprs args))
         (user-ps (if (pair? ps) (cdr ps) '()))
         (named-item (container-named-expr args 'new_item))
         (named-pos (container-named-expr args 'position))
         (named-ins (container-named-expr args 'inserted))
         (item-expr (or named-item
                        (and (pair? user-ps) (car user-ps))))
         (pos-expr (or named-pos
                       (cond ((= (length user-ps) 4) (caddr user-ps))
                             ((and (= (length user-ps) 3)
                                   (not named-pos) (not named-ins))
                              (cadr user-ps))
                             (else #f))))
         (ins-expr (or named-ins
                       (cond ((= (length user-ps) 4)
                              (cadddr user-ps))
                             ((and (= (length user-ps) 3)
                                   (not named-pos) (not named-ins))
                              (caddr user-ps))
                             (else #f))))
         (item (if item-expr
                   (container-eval-expr item-expr env)
                   (container-make-slot-value minfo env)))
         (items (map-items vec))
         (n (map-length vec))
         (idx (map-find-index-by-key minfo items item n)))
    (map-check-tampering! vec)
    (cond
      (idx
       (if include?
           #f
           (if (or pos-expr ins-expr)
               (begin
                 (when pos-expr
                   (map-set-out! pos-expr env
                                 (container-cursor-at vec idx info)))
                 (when ins-expr
                   (map-set-out! ins-expr env #f)))
               (raise-constraint! "Insert duplicate element"))))
      (else
       (let* ((insert-at (map-lower-bound minfo items item n))
              (node (set-make-node minfo item)))
         (map-insert-node! vec minfo insert-at node)
         (when pos-expr
           (map-set-out! pos-expr env
                         (container-cursor-at vec insert-at info)))
         (when ins-expr
           (map-set-out! ins-expr env #t)))))
    #f))

(define (set-replace-node-sorted! vec info old-node new-item)
  ;; Replace the element of OLD-NODE while restoring the container's sorted
  ;; order.  Returns the newly inserted node.
  (let* ((items (map-items vec))
         (n (map-length vec))
         (idx (map-find-index-by-key info items
                                     (map-node-key old-node) n)))
    (if (not idx)
        (raise-constraint! "Replace_Element invalid position")
        (begin
          (let loop ((i 0))
            (when (< i n)
              (unless (= i idx)
                (when (map-key-equal?
                       info
                       (map-node-key (container-items-ref items i))
                       new-item)
                  (raise-constraint!
                   "Replace_Element: duplicate element in set")))
              (loop (+ i 1))))
          (let ((same? (and (map-key-equal? info
                                            (map-node-key old-node)
                                            new-item)
                            #t)))
            (if same?
                (begin
                  (set-node-set-element! old-node new-item)
                  old-node)
                (begin
                  (map-delete-range! vec idx 1)
                  (let* ((remaining-items (map-items vec))
                         (insert-at (map-lower-bound info remaining-items
                                                     new-item (- n 1)))
                         (new-node (set-make-node info new-item)))
                    (map-insert-node! vec info insert-at new-node)
                    new-node))))))))

(define (set-op-replace-element args info env)
  (let* ((vec (container-vector-expr args env))
         (ps (container-positional-exprs args))
         (user-ps (if (pair? ps) (cdr ps) '()))
         (named-pos (container-named-expr args 'position))
         (named-item (container-named-expr args 'new_item))
         (target-expr (or named-pos
                          (and (pair? user-ps) (car user-ps))))
         (new-expr (or named-item
                       (and (>= (length user-ps) 2) (cadr user-ps))))
         (target (container-eval-expr target-expr env))
         (new-item (container-eval-expr-typed
                    new-expr env (container-info-element-type info)))
         (items (map-items vec))
         (cursor-target? (container-cursor-value? target))
         (idx (if cursor-target?
                  (and (map-cursor-for-container-valid? target vec info)
                       (map-cursor-rank target))
                  (map-find-index-by-key
                   info items target (map-length vec)))))
    (if (not idx)
        (raise-constraint! "Replace_Element invalid position")
        (let* ((old-node (container-items-ref items idx))
               (new-node (set-replace-node-sorted! vec info old-node new-item)))
          (when (and cursor-target?
                     (not (eq? old-node new-node)))
            (let* ((new-items (map-items vec))
                   (new-rank (map-find-index-by-key
                              info new-items (map-node-key new-node)
                              (map-length vec))))
              (container-cursor-set-node!
               target (container-entry-store-node-at new-items new-rank))
              (container-cursor-set-index! target new-rank)))))
    #f))

(define (set-op-replace args info env)
  (let* ((triple (set-arg-container-item args env))
         (vec (car triple))
         (minfo (cadr triple))
         (item (caddr triple))
         (items (map-items vec))
         (idx (map-find-index-by-key minfo items item (map-length vec))))
    (if (not idx)
        (raise-constraint! "Replace element not found in set")
        (set-replace-node-sorted!
         vec minfo (container-items-ref items idx) item))
    #f))

(define (set-op-delete args info env)
  (let* ((vec (container-vector-expr args env))
         (minfo (or (set-info-for-container vec) info))
         (ps (container-positional-exprs args))
         (user-ps (if (pair? ps) (cdr ps) '()))
         (named-pos (container-named-expr args 'position))
         (named-item (container-named-expr args 'item))
         (target-expr (or named-pos named-item
                          (and (pair? user-ps) (car user-ps))))
         (target (container-eval-expr target-expr env))
         (items (map-items vec))
         (idx (if (container-cursor-value? target)
                  (and (map-cursor-for-container-valid? target vec minfo)
                       (map-cursor-rank target))
                  (map-find-index-by-key minfo items target
                                         (map-length vec)))))
    (map-check-tampering! vec)
    (if (not idx)
        (if named-item
            (raise-constraint! "Delete element not found in set")
            (raise-constraint! "Delete invalid position"))
        (map-delete-range! vec idx 1))
    #f))

(define (set-op-exclude args info env)
  (let* ((triple (set-arg-container-item args env))
         (vec (car triple))
         (minfo (cadr triple))
         (item (caddr triple))
         (items (map-items vec))
         (idx (map-find-index-by-key minfo items item (map-length vec))))
    (map-check-tampering! vec)
    (when idx (map-delete-range! vec idx 1))
    #f))

(define (set-op-delete-first args info env)
  (let* ((vec (container-vector-expr args env))
         (count-expr (or (container-named-expr args 'count)
                         (container-arg-expr args 'count 1)))
         (count (if count-expr (container-eval-expr count-expr env) 1)))
    (map-check-tampering! vec)
    (map-delete-range! vec 0 count)
    #f))

(define (set-op-delete-last args info env)
  (let* ((vec (container-vector-expr args env))
         (count-expr (or (container-named-expr args 'count)
                         (container-arg-expr args 'count 1)))
         (count (if count-expr (container-eval-expr count-expr env) 1))
         (n (map-length vec)))
    (map-check-tampering! vec)
    (map-delete-range! vec (max 0 (- n count)) count)
    #f))

(define (set-op-clear args info env)
  (let ((vec (container-vector-expr args env)))
    (container-check-tampering! vec)
    (map-clear-storage! vec)
    (container-storage-set-tampered! (container-vector-storage vec) #f)
    (map-clear-ref-tampered! (container-vector-storage vec))
    #f))

(define (set-op-find args info env)
  (let* ((triple (set-arg-container-item args env))
         (vec (car triple))
         (minfo (cadr triple))
         (item (caddr triple))
         (idx (map-find-index-by-key minfo (map-items vec) item
                                    (map-length vec))))
    (if idx
        (container-cursor-at vec idx info)
        (map-no-element info))))

(define (set-op-floor args info env)
  (let* ((triple (set-arg-container-item args env))
         (vec (car triple))
         (minfo (cadr triple))
         (item (caddr triple))
         (items (map-items vec))
         (n (map-length vec))
         (i (map-lower-bound minfo items item n)))
    (let ((idx (cond ((and (< i n)
                           (map-key-equal? minfo
                                           (map-node-key (container-items-ref items i))
                                           item))
                      i)
                     ((> i 0) (- i 1))
                     (else #f))))
      (if idx
          (container-cursor-at vec idx info)
          (map-no-element info)))))

(define (set-op-ceiling args info env)
  (let* ((triple (set-arg-container-item args env))
         (vec (car triple))
         (minfo (cadr triple))
         (item (caddr triple))
         (items (map-items vec))
         (n (map-length vec))
         (i (map-lower-bound minfo items item n)))
    (if (>= i n)
        (map-no-element info)
        (container-cursor-at vec i info))))

(define (set-op-contains args info env)
  (let* ((triple (set-arg-container-item args env))
         (vec (car triple))
         (minfo (cadr triple))
         (item (caddr triple)))
    (if (map-find-index-by-key minfo (map-items vec) item
                              (map-length vec))
        #t #f)))

(define (set-op-equivalent-elements args info env)
  (let* ((left (container-eval-expr (container-arg-expr args 'left 0) env))
         (right (container-eval-expr (container-arg-expr args 'right 1) env))
         (left (if (container-cursor-value? left)
                   (map-node-element
                    (map-node-for-cursor
                     (or (map-info-for-cursor left) info) left))
                   left))
         (right (if (container-cursor-value? right)
                    (map-node-element
                     (map-node-for-cursor
                      (or (map-info-for-cursor right) info) right))
                    right)))
    (if (map-key-equal? info left right) #t #f)))

(define (set-op-query args info env)
  (let* ((resolved (map-resolve-node args info env))
         (node (car resolved))
         (storage (cadr resolved))
         (elem-location (map-node-element-location node))
         (ps (container-positional-exprs args))
         (process-expr (or (container-named-expr args 'process)
                           (and (pair? ps) (car (reverse ps))))))
    (let ((callback (container-callback-procedure
                     (container-eval-expr process-expr env)))
          (saved (container-storage-tampered? storage)))
      (container-storage-set-tampered! storage #t)
      (guard (e (#t (container-storage-set-tampered! storage saved) (raise e)))
        (container-call-location callback elem-location env))
      (container-storage-set-tampered! storage saved)
      #f)))

(define (set-op-algebra args info env op)
  (let ((left-expr (container-named-expr args 'left))
        (right-expr (container-named-expr args 'right))
        (source-expr (container-named-expr args 'source)))
    (if (and left-expr right-expr)
        (let* ((left (container-eval-expr left-expr env))
               (right (container-eval-expr right-expr env))
               (minfo (or (set-info-for-container left) info)))
          (set-algebra-value op left right minfo))
        (let* ((target (container-vector-expr args env))
               (minfo (or (set-info-for-container target) info))
               (source (if source-expr
                           (container-eval-expr source-expr env)
                           (let ((ps (container-positional-exprs args)))
                             (if (and (pair? ps) (pair? (cdr ps)))
                                 (container-eval-expr (cadr ps) env)
                                 (ada-internal-error "set operation missing Source")))))
               (result (set-algebra-value op target source minfo)))
          (map-check-tampering! target)
          (map-set-items! target (container-copy-items (map-items result)
                                                      (map-length result)))
          #f))))

(define (set-op-overlap args info env)
  (let* ((left (container-eval-expr (container-arg-expr args 'left 0) env))
         (right (container-eval-expr (container-arg-expr args 'right 1) env))
         (minfo (or (set-info-for-container left) info))
         (litems (map-items left))
         (ln (map-length left))
         (ritems (map-items right))
         (rn (map-length right))
         (found #f))
    (let loop ((i 0))
      (when (and (not found) (< i ln))
        (if (map-find-index-by-key minfo ritems
                                   (map-node-key (container-items-ref litems i))
                                   rn)
            (set! found #t)
            (loop (+ i 1)))))
    found))

(define (set-op-is-subset args info env)
  (let* ((subset (container-eval-expr (container-arg-expr args 'subset 0) env))
         (of-set (container-eval-expr (container-arg-expr args 'of_set 1) env))
         (minfo (or (set-info-for-container of-set) info))
         (sitems (map-items subset))
         (sn (map-length subset))
         (oitems (map-items of-set))
         (on (map-length of-set))
         (ok #t))
    (let loop ((i 0))
      (when (and ok (< i sn))
        (if (map-find-index-by-key minfo oitems
                                   (map-node-key (container-items-ref sitems i))
                                   on)
            (loop (+ i 1))
            (set! ok #f))))
    ok))

(define (set-op-equivalent-sets args info env)
  (let* ((left (container-eval-expr (container-arg-expr args 'left 0) env))
         (right (container-eval-expr (container-arg-expr args 'right 1) env)))
    (if (value-equal? left right) #t #f)))

(define (container-set-binary-op op left right)
  (let ((linfo (and (container-vector-value? left)
                    (set-info-for-container left)))
        (rinfo (and (container-vector-value? right)
                    (set-info-for-container right))))
    (if (and linfo rinfo (memq op '(- and or xor)))
        (let ((algebra-op (case op
                            ((-) 'difference)
                            ((and) 'intersection)
                            ((or) 'union)
                            ((xor) 'symmetric-difference))))
          (set-algebra-value algebra-op left right linfo))
        #f)))

(define (set-remove-node-from-storage! storage node)
  (let* ((items (container-storage-items storage))
         (n (container-storage-length storage))
         (idx (let loop ((i 0))
                (cond ((>= i n) #f)
                      ((eq? (container-items-ref items i) node) i)
                      (else (loop (+ i 1)))))))
    (when idx
      (if (map-entry-store? items)
          (begin
            (container-entry-store-delete-range! items idx 1)
            (container-storage-set-length! storage (- n 1)))
          (let ((out (make-vector (- n 1))))
            (let loop ((i 0) (k 0))
              (when (< i n)
                (if (= i idx)
                    (loop (+ i 1) k)
                    (begin
                      (vector-set! out k (container-items-ref items i))
                      (loop (+ i 1) (+ k 1))))))
            (container-storage-set-items! storage out))))))

(define (install-set-package! name frame env element-type
                              less-comparator eq-comparator
                              bounded? hashed? hash-fn)
  (let* ((pkg (symbol->string name))
         (count-type (or (lookup-type 'count_type env)
                         (lookup-type 'integer env)))
         (bool-type (lookup-type 'boolean env))
         (set-type (make-container-vector-type
                    (string->symbol (string-append pkg ".set"))
                    element-type element-type #f 0
                    (if bounded? 'bounded #f)))
         (cursor-type (make-container-cursor-type
                       (string->symbol (string-append pkg ".cursor"))
                       set-type))
         (element-access-type
          (make-access-type
           (string->symbol (string-append pkg ".element_access"))
           element-type))
         (constant-ref-type
          (make-record-type
           (string->symbol
            (string-append pkg ".constant_reference_type"))
           (list (list 'element element-access-type))))
         (ref-type
          (make-record-type
           (string->symbol (string-append pkg ".reference_type"))
           (list (list 'element element-access-type))))
         (node-type
          (make-record-type
           (string->symbol (string-append pkg ".node"))
           (list (list 'key element-type)
                 (list 'element element-type))))
         (info (append (container-info set-type cursor-type count-type
                                       element-type 0 constant-ref-type
                                       ref-type element-access-type)
                       (list 'set node-type element-type
                             less-comparator eq-comparator)
                       (if hashed? (list hash-fn) '())))
         (params (append
                  (container-broad-params info)
                  (list (list 'item 'in element-type #t)
                        (list 'inserted 'out bool-type #t)
                        (list 'left 'in element-type #t)
                        (list 'right 'in element-type #t)
                        (list 'subset 'in set-type #t)
                        (list 'of_set 'in set-type #t)))))
    (mark-tagged-type! (type-name set-type) #f)
    (mark-tagged-type! (type-name cursor-type) #f)
    (define-type! 'set set-type (list frame))
    (define-type! 'cursor cursor-type (list frame))
    (define-type! 'constant_reference_type constant-ref-type (list frame))
    (define-type! 'reference_type ref-type (list frame))
    (define-object! 'empty_set
                    (make-cell set-type #f
                               (make-container-vector-value
                                set-type
                                (make-container-storage
                                 0
                                 (container-entry-store-from-vector
                                  (make-vector 0) 0))))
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
      (list 'insert #f 'set_insert)
      (list 'include #f 'set_include)
      (list 'replace #f 'set_replace)
      (list 'replace_element #f 'set_replace_element)
      (list 'assign #f 'map_assign)
      (list 'move #f 'map_move)
      (list 'copy set-type 'map_copy)
      (list 'clear #f 'set_clear)
      (list 'delete #f 'set_delete)
      (list 'delete_first #f 'set_delete_first)
      (list 'delete_last #f 'set_delete_last)
      (list 'exclude #f 'set_exclude)
      (list 'length count-type 'set_len)
      (list 'capacity count-type 'map_capacity)
      (list 'reserve_capacity #f 'map_reserve)
      (list 'is_empty bool-type 'set_is_empty)
      (list 'first cursor-type 'set_first)
      (list 'last cursor-type 'set_last)
      (list 'first_element element-type 'set_first_element)
      (list 'last_element element-type 'set_last_element)
      (list 'element element-type 'set_element)
      (list 'equivalent_elements bool-type 'set_equivalent_elements)
      (list 'find cursor-type 'set_find)
      (list 'floor cursor-type 'set_floor)
      (list 'ceiling cursor-type 'set_ceiling)
      (list 'contains bool-type 'set_contains)
      (list 'has_element bool-type 'has_element)
      (list 'next cursor-type 'next)
      (list 'previous cursor-type 'previous)
      (list 'query_element #f 'set_query)
      (list 'iterate set-type 'map_iterate)
      (list 'reverse_iterate #f 'map_reverse_iterate)
      (list 'constant_reference constant-ref-type 'map_constant_reference)
      (list 'reference ref-type 'map_reference)
      (list 'union set-type 'set_union)
      (list 'intersection set-type 'set_intersection)
      (list 'difference set-type 'set_difference)
      (list 'symmetric_difference set-type 'set_symmetric_difference)
      (list 'equivalent_sets bool-type 'set_equivalent_sets)
      (list 'overlap bool-type 'set_overlap)
      (list 'is_subset bool-type 'set_is_subset)))
    (when (and hashed? bounded?)
      (define-proc!
       'default_modulus
       (make-procedure 'default_modulus params count-type #f
                       (list 'container-op 'map_default_modulus info) env)
       (list frame)))
    (register-map-package! name info)
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (install-ordered-sets-package! name frame env element-type
                                       less-comparator eq-comparator)
  (install-set-package! name frame env element-type
                        less-comparator eq-comparator #f #f #f))

(define (install-bounded-sets-package! name frame env element-type
                                       less-comparator eq-comparator)
  (install-set-package! name frame env element-type
                        less-comparator eq-comparator #t #f #f))

(define (install-hashed-sets-package! name frame env element-type
                                      eq-comparator hash-fn)
  (install-set-package! name frame env element-type
                        '< eq-comparator #f #t hash-fn))

(define (install-bounded-hashed-sets-package!
         name frame env element-type eq-comparator hash-fn)
  (install-set-package! name frame env element-type
                        '< eq-comparator #t #t hash-fn))

(define (try-execute-set-container-op op info arg-asts caller-env)
  (case op
    ((set_length) (cons #t (container-op-set-length arg-asts info caller-env)))
    ((set_insert) (cons #t (set-op-insert arg-asts info caller-env #f)))
    ((set_include) (cons #t (set-op-insert arg-asts info caller-env #t)))
    ((set_replace) (cons #t (set-op-replace arg-asts info caller-env)))
    ((set_replace_element) (cons #t (set-op-replace-element arg-asts info caller-env)))
    ((set_clear) (cons #t (set-op-clear arg-asts info caller-env)))
    ((set_delete) (cons #t (set-op-delete arg-asts info caller-env)))
    ((set_delete_first) (cons #t (set-op-delete-first arg-asts info caller-env)))
    ((set_delete_last) (cons #t (set-op-delete-last arg-asts info caller-env)))
    ((set_exclude) (cons #t (set-op-exclude arg-asts info caller-env)))
    ((set_len) (cons #t (set-op-length arg-asts info caller-env)))
    ((set_is_empty) (cons #t (set-op-is-empty arg-asts info caller-env)))
    ((set_first) (cons #t (set-op-first arg-asts info caller-env)))
    ((set_last) (cons #t (set-op-last arg-asts info caller-env)))
    ((set_first_element) (cons #t (set-op-first-element arg-asts info caller-env)))
    ((set_last_element) (cons #t (set-op-last-element arg-asts info caller-env)))
    ((set_element) (cons #t (set-op-element arg-asts info caller-env)))
    ((set_equivalent_elements) (cons #t (set-op-equivalent-elements arg-asts info caller-env)))
    ((set_find) (cons #t (set-op-find arg-asts info caller-env)))
    ((set_floor) (cons #t (set-op-floor arg-asts info caller-env)))
    ((set_ceiling) (cons #t (set-op-ceiling arg-asts info caller-env)))
    ((set_contains) (cons #t (set-op-contains arg-asts info caller-env)))
    ((set_query) (cons #t (set-op-query arg-asts info caller-env)))
    ((set_union) (cons #t (set-op-algebra arg-asts info caller-env 'union)))
    ((set_intersection) (cons #t (set-op-algebra arg-asts info caller-env 'intersection)))
    ((set_difference) (cons #t (set-op-algebra arg-asts info caller-env 'difference)))
    ((set_symmetric_difference) (cons #t (set-op-algebra arg-asts info caller-env 'symmetric-difference)))
    ((set_equivalent_sets) (cons #t (set-op-equivalent-sets arg-asts info caller-env)))
    ((set_overlap) (cons #t (set-op-overlap arg-asts info caller-env)))
    ((set_is_subset) (cons #t (set-op-is-subset arg-asts info caller-env)))
    (else #f)))

))
