;;; Tasking and protected-object metadata helpers.
(define-library (tr7-ada tasking)
  (export
    task-value-from-value
    ast-contains-task-wait?
    protected-body-operations
    protected-operation-info)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada state) *protected-bodies*)
          (only (tr7-ada values) location-get)
          (only (tr7-ada types) access-value-cell access-value? null-access? task-value?)
          )
  (begin
(define (protected-operation-info key name)
  (let ((entry (assq key *protected-bodies*)))
    (and entry (assq name (cdr entry)))))

(define (protected-body-operations key)
  (let ((entry (assq key *protected-bodies*)))
    (and entry (cdr entry))))

(define (ast-contains-task-wait? expr)
  (cond
    ((null? expr) #f)
    ((not (pair? expr)) #f)
    ((memq (car expr) '(accept-stmt select-stmt)) #t)
    (else (or (ast-contains-task-wait? (car expr))
              (ast-contains-task-wait? (cdr expr))))))

(define (task-value-from-value value)
  (cond ((task-value? value) value)
        ((and (access-value? value) (not (null-access? value)))
         (task-value-from-value (location-get (access-value-cell value))))
        (else #f)))
))
