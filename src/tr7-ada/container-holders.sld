;;; Ada.Containers.Indefinite_Holders support.
(define-library (tr7-ada container-holders)
  (export install-holder-package!
          container-check-assignment-tamper!
          reset-holder-state!
          try-execute-holder-container-op)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) ada-internal-error caddr string-suffix?)
          (only (tr7-ada values) location-get location-set! make-cell make-procedure raise-constraint! raise-program-error! type-name)
          (only (tr7-ada types) make-access-type make-record-type record-field-location record-value-type record-value?)
          (only (tr7-ada env) define-object! define-proc! define-type! lookup-type mirror-package! register-package-frame!)
          (only (tr7-ada simple-packages) mark-tagged-type!)
          (only (tr7-ada runtime-values) copy-value)
          (only (tr7-ada container-support) container-arg-expr container-call-location container-callback-procedure container-default-value container-eval-expr container-named-expr container-positional-exprs make-container-reference)
          )
  (begin

;;; Ada.Containers.Indefinite_Holders

(define *holder-tampered* '())

(define (reset-holder-state!)
  (set! *holder-tampered* '()))

(define (holder-info-type info) (vector-ref info 1))
(define (holder-info-element-type info) (vector-ref info 2))
(define (holder-info-ref-type info) (vector-ref info 3))
(define (holder-info-const-ref-type info) (vector-ref info 4))
(define (holder-info-access-type info) (vector-ref info 5))

(define (holder-mark-tampered! holder)
  (unless (memq holder *holder-tampered*)
    (set! *holder-tampered* (cons holder *holder-tampered*))))

(define (holder-clear-tampered! holder)
  (set! *holder-tampered*
        (let loop ((hs *holder-tampered*) (acc '()))
          (cond ((null? hs) (reverse acc))
                ((eq? (car hs) holder) (loop (cdr hs) acc))
                (else (loop (cdr hs) (cons (car hs) acc)))))))

(define (holder-check-tampered! holder)
  (when (memq holder *holder-tampered*)
    (raise-program-error! "container tampering detected")))

(define (container-check-assignment-tamper! value)
  (when (and (record-value? value)
             (let ((name (symbol->string (type-name (record-value-type value)))))
               (string-suffix? ".holder" name))
             (memq value *holder-tampered*))
    (raise-program-error! "container tampering detected")))

(define (holder-arg args info env)
  (let ((expr (or (container-named-expr args 'container)
                  (let ((ps (container-positional-exprs args)))
                    (and (pair? ps) (car ps))))))
    (let ((value (container-eval-expr expr env)))
      (if (and (record-value? value)
               (eq? (type-name (record-value-type value))
                    (type-name (holder-info-type info))))
          value
          (ada-internal-error "expected a Holder argument")))))

(define (holder-value-location holder)
  (record-field-location holder 'value))

(define (holder-present-location holder)
  (record-field-location holder 'present))

(define (holder-is-empty? holder)
  (not (location-get (holder-present-location holder))))

(define (holder-set-value! holder value)
  (location-set! (holder-value-location holder) (copy-value value))
  (location-set! (holder-present-location holder) #t))

(define (holder-clear! info holder)
  (location-set! (holder-value-location holder)
                 (container-default-value (holder-info-element-type info)))
  (location-set! (holder-present-location holder) #f)
  (holder-clear-tampered! holder))

(define (holder-op-element args info env)
  (let ((holder (holder-arg args info env)))
    (if (holder-is-empty? holder)
        (raise-constraint! "Element of empty Holder")
        (copy-value (location-get (holder-value-location holder))))))

(define (holder-op-is-empty args info env)
  (holder-is-empty? (holder-arg args info env)))

(define (holder-op-clear args info env)
  (holder-clear! info (holder-arg args info env))
  #f)

(define (holder-op-to-holder args info env)
  (let* ((expr (or (container-named-expr args 'new_item)
                   (container-named-expr args 'element)
                   (let ((ps (container-positional-exprs args)))
                     (and (pair? ps) (car ps)))))
         (value (container-eval-expr expr env))
         (holder (container-default-value (holder-info-type info))))
    (holder-set-value! holder value)
    holder))

(define (holder-op-replace args info env)
  (let* ((holder (holder-arg args info env))
         (expr (or (container-named-expr args 'new_item)
                   (let ((ps (container-positional-exprs args)))
                     (and (pair? ps) (pair? (cdr ps)) (cadr ps)))))
         (value (container-eval-expr expr env)))
    (holder-check-tampered! holder)
    (if (holder-is-empty? holder)
        (raise-constraint! "Replace_Element on empty Holder")
        (holder-set-value! holder value))
    #f))

(define (holder-op-query args info env)
  (let* ((holder (holder-arg args info env))
         (process-expr (or (container-named-expr args 'process)
                           (container-arg-expr args 'process 1)))
         (callback (container-callback-procedure
                    (container-eval-expr process-expr env))))
    (when (holder-is-empty? holder)
      (raise-constraint! "Query/Update_Element on empty Holder"))
    (holder-mark-tampered! holder)
    (guard (e (#t (holder-clear-tampered! holder) (raise e)))
      (container-call-location callback (holder-value-location holder) env))
    (holder-clear-tampered! holder)
    #f))

(define (holder-op-assign args info env move?)
  (let* ((target (holder-arg args info env))
         (source-expr (or (container-named-expr args 'source)
                          (let ((ps (container-positional-exprs args)))
                            (and (pair? ps) (pair? (cdr ps)) (cadr ps)))))
         (source (container-eval-expr source-expr env)))
    (holder-check-tampered! target)
    (holder-check-tampered! source)
    (if (holder-is-empty? source)
        (holder-clear! info target)
        (holder-set-value! target
                           (location-get (holder-value-location source))))
    (when move?
      (holder-clear! info source))
    #f))

(define (holder-op-copy args info env)
  (let* ((source-expr (or (container-named-expr args 'source)
                          (let ((ps (container-positional-exprs args)))
                            (and (pair? ps) (car ps)))))
         (source (container-eval-expr source-expr env))
         (result (container-default-value (holder-info-type info))))
    (if (not (holder-is-empty? source))
        (holder-set-value! result (location-get (holder-value-location source))))
    result))

(define (holder-op-reference args info env constant?)
  (let* ((holder (holder-arg args info env))
         (location (holder-value-location holder))
         (ref-type (if constant?
                       (holder-info-const-ref-type info)
                       (holder-info-ref-type info)))
         (access-type (holder-info-access-type info)))
    (when (holder-is-empty? holder)
      (raise-constraint! "Reference to empty Holder"))
    (holder-mark-tampered! holder)
    (make-container-reference ref-type access-type location)))

(define (install-holder-package! name frame env element-type)
  (let* ((pkg (symbol->string name))
         (bool-type (lookup-type 'boolean env))
         (holder-type
          (make-record-type
           (string->symbol (string-append pkg ".holder"))
           (list (list 'value element-type)
                 (list 'present bool-type))))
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
         (info (vector 'holder-info holder-type element-type
                       ref-type constant-ref-type element-access-type))
         (params
          (list (list 'container 'in-out holder-type #t)
                (list 'new_item 'in element-type #t)
                (list 'source 'in holder-type #t)
                (list 'process 'in #f #t)
                (list 'element 'in element-type #t))))
    (mark-tagged-type! (type-name holder-type) #f)
    (define-type! 'holder holder-type (list frame))
    (define-type! 'reference_type ref-type (list frame))
    (define-type! 'constant_reference_type constant-ref-type (list frame))
    (define-object! 'empty_holder
                    (make-cell holder-type #f
                               (container-default-value holder-type))
                    (list frame))
    (for-each
     (lambda (entry)
       (define-proc!
        (car entry)
        (make-procedure (car entry) params (cadr entry) #f
                        (list 'container-op (caddr entry) info) env)
        (list frame)))
     (list
      (list 'element element-type 'holder_element)
      (list 'is_empty bool-type 'holder_is_empty)
      (list 'clear #f 'holder_clear)
      (list 'to_holder holder-type 'holder_to_holder)
      (list 'replace_element #f 'holder_replace)
      (list 'query_element #f 'holder_query)
      (list 'update_element #f 'holder_query)
      (list 'assign #f 'holder_assign)
      (list 'move #f 'holder_move)
      (list 'copy holder-type 'holder_copy)
      (list 'reference ref-type 'holder_reference)
      (list 'constant_reference constant-ref-type 'holder_constant_reference)))
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (try-execute-holder-container-op op info arg-asts caller-env)
  (case op
    ((holder_element) (cons #t (holder-op-element arg-asts info caller-env)))
    ((holder_is_empty) (cons #t (holder-op-is-empty arg-asts info caller-env)))
    ((holder_clear) (cons #t (holder-op-clear arg-asts info caller-env)))
    ((holder_to_holder) (cons #t (holder-op-to-holder arg-asts info caller-env)))
    ((holder_replace) (cons #t (holder-op-replace arg-asts info caller-env)))
    ((holder_query) (cons #t (holder-op-query arg-asts info caller-env)))
    ((holder_assign) (cons #t (holder-op-assign arg-asts info caller-env #f)))
    ((holder_move) (cons #t (holder-op-assign arg-asts info caller-env #t)))
    ((holder_copy) (cons #t (holder-op-copy arg-asts info caller-env)))
    ((holder_reference) (cons #t (holder-op-reference arg-asts info caller-env #f)))
    ((holder_constant_reference) (cons #t (holder-op-reference arg-asts info caller-env #t)))
    (else #f)))

))
