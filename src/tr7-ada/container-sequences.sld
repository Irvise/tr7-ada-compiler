;;; Ada.Containers sequence facade over shared sequence core, list and vector
;;; family modules; coordinates installers and operation dispatch.
(define-library (tr7-ada container-sequences)
  (export container-concat-values
          container-copy-items
          container-cursor-at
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
  (import (scheme base)
          (scheme char)
          (tr7-ada util)
          (tr7-ada state)
          (tr7-ada values)
          (tr7-ada types)
          (tr7-ada env)
          (tr7-ada simple-packages)
          (tr7-ada runtime-values)
          (tr7-ada container-support)
          (tr7-ada container-sequence-core)
          (tr7-ada container-lists)
          (tr7-ada container-vectors)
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
