;;; Static legality checks over the parsed compilation-unit AST.
(define-library (tr7-ada checks)
  (export static-check-units check-units statement-label program-main)
  (import (scheme base)
          (tr7-ada util)
          (tr7-ada checks-scope)
          (tr7-ada checks-legality))
  (begin

(define (static-check-units units)
  (run-scope-pass! units)
  (for-each static-check-unit units))

(define (check-program program)
  (let ((main (program-main program)))
    (unless (eq? (car main) 'subprogram)
      (ada-internal-error "invalid main subprogram"))
    (unless (null? (cadddr main))
      (ada-internal-error "the main subprogram cannot have parameters"))
    #t))

(define (check-units units)
  (static-check-units units)
  (let loop ((rest units) (main #f))
    (cond
      ((null? rest)
       (if main #t (ada-internal-error "no main subprogram")))
      ((eq? (car (car rest)) 'program)
       (if main (ada-internal-error "multiple main subprograms"))
       (check-program (car rest))
       (loop (cdr rest) (car rest)))
      (else (loop (cdr rest) main)))))

))
