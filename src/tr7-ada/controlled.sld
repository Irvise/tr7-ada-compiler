;;; Controlled-type tree operations, initializers/adjusters, and finalization.
(define-library (tr7-ada controlled)
  (export
    set-controlled-hooks!
    adjustable-controlled-type?
    controlled-tree-operation!
    finalize-controlled-objects!
    finalize-controlled-in-frame!)
  (import
          (scheme base)
          (only (tr7-ada util) cadddr caddr)
          (only (tr7-ada state) *controlled-allocations* *controlled-objects* state-set-controlled-allocations! state-set-controlled-objects!)
          (only (tr7-ada values) ada-exception-condition? location-get make-location raise-program-error!)
          (only (tr7-ada types) array-element-type array-type? array-value-elems array-value? protected-type-env protected-type-template protected-type? protected-value-frame protected-value? record-fields record-type? record-value-fields record-value?)
          (only (tr7-ada env) lookup-object)
          (only (tr7-ada runtime-values) controlled-type? record-descendant-of?)
          (only (tr7-ada hooks) hook-invoke hook-set! make-hook)
          )
  (begin

(define *controlled-operation-hook*
  (make-hook "controlled operation call"))

(define (set-controlled-hooks! proc)
  (hook-set! *controlled-operation-hook* proc))

(define (controlled-operation-hook! operation type location env)
  (hook-invoke *controlled-operation-hook* operation type location env))

(define (adjustable-controlled-type? type)
  (and (record-type? type)
       (record-descendant-of? type 'controlled)))

(define (controlled-operation-call-eligible? operation type)
  (and (controlled-type? type)
       (or (not (eq? operation 'adjust))
           (adjustable-controlled-type? type))))

(define (controlled-tree-operation-body! operation type location env)
  (let ((value (location-get location))
        (finalizing? (eq? operation 'finalize)))
    (cond
      ((and (protected-type? type) (protected-value? value))
       (let* ((frame (protected-value-frame value))
              (env2 (append (list frame) (protected-type-env type) env))
              (entries (protected-type-template type))
              (ordered (if finalizing? (reverse entries) entries)))
         (for-each
          (lambda (entry)
            (let ((location (lookup-object (car entry) (list frame))))
              (when location
                (controlled-tree-operation!
                 operation (cadr entry) location env2))))
          ordered)))
      ((and (record-type? type) (record-value? value))
       (let* ((failed? #f)
              (run-finalize!
               (lambda (thunk)
                 (guard (e (#t (set! failed? #t)))
                   (thunk))))
              (operate-components!
               (lambda ()
                 (for-each
                  (lambda (field)
                    (let* ((name (car field))
                           (ftype (cadr field))
                           (entry (assq name (record-value-fields value))))
                      (when entry
                        (if finalizing?
                            (run-finalize!
                             (lambda ()
                               (controlled-tree-operation!
                                operation ftype (cdr entry) env)))
                            (controlled-tree-operation!
                             operation ftype (cdr entry) env)))))
                  (if finalizing?
                      (reverse (record-fields type))
                      (record-fields type))))))
         ;; Ada finalization finalizes the object before its components, with
         ;; components/array elements in reverse order. Initialization and
         ;; adjustment run component operations in declaration/index order first.
         (if finalizing?
             (begin
               (when (controlled-operation-call-eligible? operation type)
                 (run-finalize!
                  (lambda ()
                    (controlled-operation-hook! operation type location env))))
               (operate-components!)
               (when failed?
                 (raise-program-error!
                  "exception raised during controlled finalization")))
             (begin
               (operate-components!)
               (when (controlled-operation-call-eligible? operation type)
                 (controlled-operation-hook! operation type location env))))))
      ((and (array-type? type) (array-value? value))
       (let* ((elems (array-value-elems value))
              (elem-type (array-element-type type))
              (n (vector-length elems))
              (failed? #f)
              (run-finalize!
               (lambda (thunk)
                 (guard (e (#t (set! failed? #t)))
                   (thunk))))
              (operate-index!
               (lambda (i)
                 (let ((element-location
                        (make-location
                         elem-type #t
                         (lambda () (vector-ref elems i))
                         (lambda (v) (vector-set! elems i v)))))
                   (if finalizing?
                       (run-finalize!
                        (lambda ()
                          (controlled-tree-operation! operation elem-type
                                                      element-location env)))
                       (controlled-tree-operation! operation elem-type
                                                   element-location env))))))
         (if finalizing?
             (begin
               (let loop ((i (- n 1)))
                 (when (>= i 0)
                   (operate-index! i)
                   (loop (- i 1))))
               (when failed?
                 (raise-program-error!
                  "exception raised during controlled finalization")))
             (let loop ((i 0))
               (when (< i n)
                 (operate-index! i)
                 (loop (+ i 1))))))))))

(define (controlled-tree-operation! operation type location env)
  (if (eq? operation 'adjust)
      (guard (e ((ada-exception-condition? e)
                 (raise-program-error!
                  "exception raised during controlled Adjust"))
                (else (raise e)))
        (controlled-tree-operation-body! operation type location env))
      (controlled-tree-operation-body! operation type location env)))

(define (finalize-controlled-objects!)
  (let ((failed? #f))
    (for-each
     (lambda (entry)
       (guard (e (#t (set! failed? #t)))
         (let* ((type (car entry))
                (name (cadr entry))
                (env (caddr entry))
                (location (lookup-object name env)))
           (when location
             (controlled-tree-operation! 'finalize type location env)))))
     *controlled-objects*)
    (for-each
     (lambda (entry)
       (guard (e (#t (set! failed? #t)))
         (controlled-tree-operation! 'finalize (cadr entry) (car entry)
                                     (cadddr entry))))
     *controlled-allocations*)
    (state-set-controlled-objects! '())
    (state-set-controlled-allocations! '())
    (when failed?
      (raise-program-error! "exception raised during controlled finalization"))))

(define (finalize-controlled-allocations-in-frame! frame)
  (let ((failed? #f))
    (let ((remaining
           (let loop ((entries *controlled-allocations*) (keep '()))
             (cond
               ((null? entries) (reverse keep))
               ((eq? (caddr (car entries)) frame)
                (let* ((entry (car entries))
                       (cell (car entry))
                       (type (cadr entry))
                       (env (cadddr entry)))
                  (guard (e (#t (set! failed? #t)))
                    (controlled-tree-operation! 'finalize type cell env)))
                (loop (cdr entries) keep))
               (else (loop (cdr entries) (cons (car entries) keep)))))))
      (state-set-controlled-allocations! remaining))
    (when failed?
      (raise-program-error! "exception raised during controlled finalization"))))

(define (finalize-controlled-in-frame! frame)
  (let ((failed? #f))
    (let ((remaining
           (let loop ((entries *controlled-objects*) (keep '()))
             (cond
               ((null? entries) (reverse keep))
               ((eq? (cadddr (car entries)) frame)
                (let* ((entry (car entries))
                       (type (car entry))
                       (name (cadr entry))
                       (env (caddr entry))
                       (location (lookup-object name env)))
                  (when location
                    (guard (e (#t (set! failed? #t)))
                      (controlled-tree-operation! 'finalize type location env))))
                (loop (cdr entries) keep))
               (else (loop (cdr entries) (cons (car entries) keep)))))))
      (state-set-controlled-objects! remaining))
    (guard (e (#t (set! failed? #t)))
      (finalize-controlled-allocations-in-frame! frame))
    (when failed?
      (raise-program-error! "exception raised during controlled finalization"))))

))
