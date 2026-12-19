;;; Uniform optional callback hooks used to break dependency cycles between
;;; leaf helper libraries and the evaluator core.
(define-library (tr7-ada hooks)
  (export make-hook
          hook-set!
          hook-installed?
          hook-invoke)
  (import
          (scheme base)
          (only (tr7-ada util) ada-internal-error)
          )
  (begin

(define (make-hook name)
  (vector 'hook name #f))

(define (hook-set! hook proc)
  (if (not (procedure? proc))
      (ada-internal-error
       (string-append "hook requires a procedure: " (vector-ref hook 1)))
      (begin
        (vector-set! hook 2 proc)
        hook)))

(define (hook-installed? hook)
  (and (vector-ref hook 2) #t))

(define (hook-invoke hook . args)
  (let ((proc (vector-ref hook 2)))
    (if proc
        (apply proc args)
        (ada-internal-error
         (string-append "hook is not installed: " (vector-ref hook 1))))))

))
