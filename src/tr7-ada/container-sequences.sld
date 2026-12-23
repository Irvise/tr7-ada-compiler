;;; Ada.Containers sequence facade over shared sequence core, list and vector
;;; family modules; coordinates installers and operation dispatch.
(define-library (tr7-ada container-sequences)
  (export container-concat-values
          container-copy-items
          container-cursor-at
          container-cursor-current-offset
          container-make-slot-value
          container-op-set-length
          container-vector-cursors
          install-bounded-list-package!
          install-bounded-vectors-package!
          install-list-package!
          install-vector-sorting-package!
          install-vectors-package!
          list-cursor-at
          list-cursor-node
          list-info-for-container
          list-info-for-type
          list-items
          list-node-index
          list-node-location
          try-execute-sequence-container-op)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) ada-internal-error)
          (only (tr7-ada values) make-procedure)
          (only (tr7-ada env) define-proc! lookup-type mirror-package! register-package-frame!)
          (only (tr7-ada container-support) container-broad-params)
          (only (tr7-ada container-sequence-core) container-concat-values container-copy-items container-cursor-at container-cursor-current-offset container-list-info? container-make-slot-value container-op-append container-op-append-vector container-op-assign container-op-capacity container-op-clear container-op-contains container-op-copy container-op-delete container-op-delete-first container-op-delete-last container-op-element container-op-find container-op-find-index container-op-first container-op-first-element container-op-first-index container-op-has-element container-op-insert container-op-insert-space container-op-insert-vector container-op-is-empty container-op-iterate container-op-last container-op-last-element container-op-last-index container-op-length container-op-move container-op-next container-op-prepend container-op-previous container-op-query container-op-reference container-op-replace-element container-op-reserve container-op-reverse-elements container-op-reverse-iterate container-op-set-length container-op-sort-is-sorted container-op-sort-merge container-op-sort-sort container-op-swap container-op-to-cursor container-op-to-index container-op-to-vector container-vector-cursors list-cursor-at list-cursor-node list-node-index)
          (only (tr7-ada container-lists) install-bounded-list-package! install-list-package! list-info-for-container list-info-for-type list-items list-node-location list-op-append list-op-assign list-op-clear list-op-contains list-op-copy list-op-delete list-op-delete-first list-op-delete-last list-op-element list-op-find list-op-first list-op-first-element list-op-has-element list-op-insert list-op-is-empty list-op-iterate list-op-last list-op-last-element list-op-length list-op-move list-op-next list-op-prepend list-op-previous list-op-query list-op-reference list-op-replace list-op-reverse list-op-sort-is-sorted list-op-sort-merge list-op-sort-sort list-op-splice list-op-swap list-op-swap-links list-package-info)
          (only (tr7-ada container-vectors) install-bounded-vectors-package! install-vectors-package! vector-package-info)
          )
  (begin

(define (install-vector-sorting-package! name frame env parent-name comparator)
  (let* ((vinfo (vector-package-info parent-name))
         (linfo (list-package-info parent-name))
         (info (or vinfo linfo)))
    (when (not info)
      (ada-internal-error "Generic_Sorting parent container package not found"))
    (let* ((sinfo (append info (list comparator)))
           (params (container-broad-params info))
           (boolean-type (lookup-type 'boolean env))
           (is-list (container-list-info? info))
           (is-sorted-op (if is-list 'list_sort_is_sorted 'sort_is_sorted))
           (sort-op (if is-list 'list_sort_sort 'sort_sort))
           (merge-op (if is-list 'list_sort_merge 'sort_merge)))
      (define-proc!
       'is_sorted
       (make-procedure 'is_sorted params boolean-type #f
                       (list 'container-op is-sorted-op sinfo) env)
       (list frame))
      (define-proc!
       'sort
       (make-procedure 'sort params #f #f
                       (list 'container-op sort-op sinfo) env)
       (list frame))
      (define-proc!
       'merge
       (make-procedure 'merge params #f #f
                       (list 'container-op merge-op sinfo) env)
       (list frame))
      (register-package-frame! name frame)
      (mirror-package! name frame env))))

(define (try-execute-sequence-container-op op info arg-asts caller-env)
  (case op
    ((append) (cons #t (container-op-append arg-asts info caller-env)))
    ((prepend) (cons #t (container-op-prepend arg-asts info caller-env)))
    ((element) (cons #t (container-op-element arg-asts info caller-env)))
    ((first_element) (cons #t (container-op-first-element arg-asts info caller-env)))
    ((last_element) (cons #t (container-op-last-element arg-asts info caller-env)))
    ((replace_element) (cons #t (container-op-replace-element arg-asts info caller-env)))
    ((insert) (cons #t (container-op-insert arg-asts info caller-env)))
    ((insert_vector) (cons #t (container-op-insert-vector arg-asts info caller-env)))
    ((delete) (cons #t (container-op-delete arg-asts info caller-env)))
    ((delete_first) (cons #t (container-op-delete-first arg-asts info caller-env)))
    ((delete_last) (cons #t (container-op-delete-last arg-asts info caller-env)))
    ((clear) (cons #t (container-op-clear arg-asts info caller-env)))
    ((reserve_capacity) (cons #t (container-op-reserve arg-asts info caller-env)))
    ((length) (cons #t (container-op-length arg-asts info caller-env)))
    ((capacity) (cons #t (container-op-capacity arg-asts info caller-env)))
    ((is_empty) (cons #t (container-op-is-empty arg-asts info caller-env)))
    ((first_index) (cons #t (container-op-first-index arg-asts info caller-env)))
    ((last_index) (cons #t (container-op-last-index arg-asts info caller-env)))
    ((first) (cons #t (container-op-first arg-asts info caller-env)))
    ((last) (cons #t (container-op-last arg-asts info caller-env)))
    ((to_cursor) (cons #t (container-op-to-cursor arg-asts info caller-env)))
    ((to_index) (cons #t (container-op-to-index arg-asts info caller-env)))
    ((next) (cons #t (container-op-next arg-asts info caller-env)))
    ((previous) (cons #t (container-op-previous arg-asts info caller-env)))
    ((has_element) (cons #t (container-op-has-element arg-asts info caller-env)))
    ((reverse_elements) (cons #t (container-op-reverse-elements arg-asts info caller-env)))
    ((contains) (cons #t (container-op-contains arg-asts info caller-env)))
    ((find) (cons #t (container-op-find arg-asts info caller-env #f)))
    ((reverse_find) (cons #t (container-op-find arg-asts info caller-env #t)))
    ((find_index) (cons #t (container-op-find-index arg-asts info caller-env #f)))
    ((reverse_find_index) (cons #t (container-op-find-index arg-asts info caller-env #t)))
    ((copy) (cons #t (container-op-copy arg-asts info caller-env)))
    ((reference) (cons #t (container-op-reference arg-asts info caller-env #f)))
    ((constant_reference) (cons #t (container-op-reference arg-asts info caller-env #t)))
    ((iterate) (cons #t (container-op-iterate arg-asts info caller-env #f)))
    ((reverse_iterate) (cons #t (container-op-reverse-iterate arg-asts info caller-env)))
    ((query_element) (cons #t (container-op-query arg-asts info caller-env #f)))
    ((update_element) (cons #t (container-op-query arg-asts info caller-env #t)))
    ((assign) (cons #t (container-op-assign arg-asts info caller-env)))
    ((move) (cons #t (container-op-move arg-asts info caller-env)))
    ((insert_space) (cons #t (container-op-insert-space arg-asts info caller-env)))
    ((append_vector) (cons #t (container-op-append-vector arg-asts info caller-env)))
    ((swap) (cons #t (container-op-swap arg-asts info caller-env)))
    ((to_vector) (cons #t (container-op-to-vector arg-asts info caller-env)))
    ((sort_is_sorted) (cons #t (container-op-sort-is-sorted arg-asts info caller-env)))
    ((sort_sort) (cons #t (container-op-sort-sort arg-asts info caller-env)))
    ((sort_merge) (cons #t (container-op-sort-merge arg-asts info caller-env)))
    ((list_append) (cons #t (list-op-append arg-asts info caller-env)))
    ((list_prepend) (cons #t (list-op-prepend arg-asts info caller-env)))
    ((list_length) (cons #t (list-op-length arg-asts info caller-env)))
    ((list_is_empty) (cons #t (list-op-is-empty arg-asts info caller-env)))
    ((list_first) (cons #t (list-op-first arg-asts info caller-env)))
    ((list_last) (cons #t (list-op-last arg-asts info caller-env)))
    ((list_first_element) (cons #t (list-op-first-element arg-asts info caller-env)))
    ((list_last_element) (cons #t (list-op-last-element arg-asts info caller-env)))
    ((list_element) (cons #t (list-op-element arg-asts info caller-env)))
    ((list_clear) (cons #t (list-op-clear arg-asts info caller-env)))
    ((list_next) (cons #t (list-op-next arg-asts info caller-env #f)))
    ((list_previous) (cons #t (list-op-previous arg-asts info caller-env)))
    ((list_has_element) (cons #t (list-op-has-element arg-asts info caller-env)))
    ((list_replace) (cons #t (list-op-replace arg-asts info caller-env)))
    ((list_reference) (cons #t (list-op-reference arg-asts info caller-env #f)))
    ((list_constant_reference) (cons #t (list-op-reference arg-asts info caller-env #t)))
    ((list_query) (cons #t (list-op-query arg-asts info caller-env)))
    ((list_iterate) (cons #t (list-op-iterate arg-asts info caller-env #f)))
    ((list_reverse_iterate) (cons #t (list-op-iterate arg-asts info caller-env #t)))
    ((list_reverse) (cons #t (list-op-reverse arg-asts info caller-env)))
    ((list_copy) (cons #t (list-op-copy arg-asts info caller-env)))
    ((list_assign) (cons #t (list-op-assign arg-asts info caller-env)))
    ((list_move) (cons #t (list-op-move arg-asts info caller-env)))
    ((list_insert) (cons #t (list-op-insert arg-asts info caller-env)))
    ((list_swap_links) (cons #t (list-op-swap-links arg-asts info caller-env)))
    ((list_swap) (cons #t (list-op-swap #t arg-asts info caller-env)))
    ((list_delete) (cons #t (list-op-delete arg-asts info caller-env)))
    ((list_delete_first) (cons #t (list-op-delete-first arg-asts info caller-env)))
    ((list_delete_last) (cons #t (list-op-delete-last arg-asts info caller-env)))
    ((list_find) (cons #t (list-op-find arg-asts info caller-env #f)))
    ((list_reverse_find) (cons #t (list-op-find arg-asts info caller-env #t)))
    ((list_contains) (cons #t (list-op-contains arg-asts info caller-env)))
    ((list_splice) (cons #t (list-op-splice arg-asts info caller-env)))
    ((list_sort_is_sorted) (cons #t (list-op-sort-is-sorted arg-asts info caller-env)))
    ((list_sort_sort) (cons #t (list-op-sort-sort arg-asts info caller-env)))
    ((list_sort_merge) (cons #t (list-op-sort-merge arg-asts info caller-env)))
    (else #f)))

))
