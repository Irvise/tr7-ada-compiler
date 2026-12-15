;;; Tasking and protected-object metadata helpers.
(define-library (tr7-ada tasking)
  (export
    accept-parameters
    task-value-from-value
    ast-contains-task-wait?
    protected-body-operations
    protected-operation-info)
  (import (scheme base)
          (scheme char)
          (tr7-ada util)
          (tr7-ada state)
          (tr7-ada values)
          (tr7-ada types))
  (begin
(define (protected-operation-info key name)
  (let ((entry (assq key *protected-bodies*)))
    (and entry (assq name (cdr entry)))))

(define (accept-parameters entries name)
  (let ((entry (let loop ((es entries))
                 (cond ((null? es) #f)
                       ((eq? (caar es) name) (car es))
                       (else (loop (cdr es)))))))
    (and entry (cadddr entry))))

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
