;;; Vector container package installers.
(define-library (tr7-ada container-vectors)
  (export install-bounded-vectors-package!
          install-vectors-package!
          reset-vector-state!
          vector-package-info)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) caddr)
          (only (tr7-ada values) exact-integer-value? make-cell make-procedure type-name)
          (only (tr7-ada types) make-access-type make-container-cursor-type make-container-storage make-container-vector-type make-container-vector-value make-record-type scalar-low scalar-type?)
          (only (tr7-ada env) define-object! define-proc! define-type! lookup-type mirror-package! register-package-frame!)
          (only (tr7-ada simple-packages) mark-tagged-type!)
          (only (tr7-ada container-support) container-broad-params container-no-element container-registry-ref container-registry-register!)
          )
  (begin

(define *vector-package-registry* '())

(define (reset-vector-state!)
  (set! *vector-package-registry* '()))

(define (register-vector-package! name info)
  (set! *vector-package-registry*
        (container-registry-register! *vector-package-registry* name info)))

(define (vector-package-info name)
  (container-registry-ref *vector-package-registry* name))

(define (install-vectors-package! name frame env index-type element-type
                                  . bounded-arg)
  (let* ((bounded? (and (pair? bounded-arg) (car bounded-arg)))
         (first-index (if (and (scalar-type? index-type)
                               (exact-integer-value? (scalar-low index-type)))
                          (scalar-low index-type)
                          0))
         (pkg (symbol->string name))
         (vector-type
          (make-container-vector-type
           (string->symbol (string-append pkg ".vector"))
           element-type index-type #f first-index
           (if bounded? 'bounded #f)))
         (cursor-type
          (make-container-cursor-type
           (string->symbol (string-append pkg ".cursor"))
           vector-type))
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
         (info (list vector-type cursor-type index-type element-type
                     first-index constant-ref-type ref-type element-access-type))
         (no-index (- first-index 1))
         (broad-params (container-broad-params info)))
    (mark-tagged-type! (type-name vector-type) #f)
    (mark-tagged-type! (type-name cursor-type) #f)
    (define-type! 'vector vector-type (list frame))
    (define-type! 'cursor cursor-type (list frame))
    (define-type! 'constant_reference_type constant-ref-type (list frame))
    (define-type! 'reference_type ref-type (list frame))
    (define-object! 'empty_vector
                    (make-cell vector-type #f
                               (make-container-vector-value
                                vector-type
                                (make-container-storage 0 (make-vector 0))))
                    (list frame))
    (define-object! 'no_index
                    (make-cell index-type #f no-index)
                    (list frame))
    (define-object! 'no_element
                    (make-cell cursor-type #f (container-no-element info))
                    (list frame))
    (for-each
     (lambda (entry)
       (let ((opname (car entry))
             (op (cadr entry))
             (ret (caddr entry)))
         (define-proc!
          opname
          (make-procedure
           opname
           broad-params
           ret #f (list 'container-op op info) env)
          (list frame))))
     (list
      (list 'append 'append element-type)
      (list 'prepend 'prepend element-type)
      (list 'length 'length index-type)
      (list 'capacity 'capacity index-type)
      (list 'is_empty 'is_empty (lookup-type 'boolean env))
      (list 'first_index 'first_index index-type)
      (list 'last_index 'last_index index-type)
      (list 'first 'first cursor-type)
      (list 'last 'last cursor-type)
      (list 'first_element 'first_element element-type)
      (list 'last_element 'last_element element-type)
      (list 'clear 'clear #f)
      (list 'reserve_capacity 'reserve_capacity #f)
      (list 'to_cursor 'to_cursor cursor-type)
      (list 'replace_element 'replace_element #f)
      (list 'insert 'insert #f)
      (list 'insert_vector 'insert_vector #f)
      (list 'delete 'delete #f)
      (list 'delete_first 'delete_first #f)
      (list 'delete_last 'delete_last #f)
      (list 'reverse_elements 'reverse_elements #f)
      (list 'contains 'contains (lookup-type 'boolean env))
      (list 'find 'find cursor-type)
      (list 'reverse_find 'reverse_find cursor-type)
      (list 'find_index 'find_index index-type)
      (list 'reverse_find_index 'reverse_find_index index-type)
      (list 'element 'element element-type)
      (list 'to_index 'to_index index-type)
      (list 'next 'next cursor-type)
      (list 'previous 'previous cursor-type)
      (list 'has_element 'has_element (lookup-type 'boolean env))
      (list 'copy 'copy vector-type)
      (list 'constant_reference 'constant_reference constant-ref-type)
      (list 'reference 'reference ref-type)
      (list 'iterate 'iterate vector-type)
      (list 'reverse_iterate 'reverse_iterate #f)
      (list 'query_element 'query_element #f)
      (list 'update_element 'update_element #f)
      (list 'assign 'assign #f)
      (list 'move 'move #f)
      (list 'set_length 'set_length #f)
      (list 'insert_space 'insert_space #f)
      (list 'append_vector 'append_vector #f)
      (list 'swap 'swap #f)
      (list 'to_vector 'to_vector vector-type)))
    (register-vector-package! name info)
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (install-bounded-vectors-package! name frame env index-type element-type)
  (install-vectors-package! name frame env index-type element-type #t))

))
