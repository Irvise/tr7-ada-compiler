;;; ada.scm -- entry point for the tr7-ada Ada 2022 compiler.
;;;
;;; Run with TR7 in -1 mode so that (command-line) receives the arguments:
;;;
;;;   tr7i -1 src/ada.scm [--check|--ast|--tokens] FILE.adb
;;;
;;; Front-end only modes (--check, --ast, --tokens) do not need the semantic
;;; interpreter. Dispatch them to a lightweight entry point so that startup
;;; does not pay for compiling the large interpreter library.

(import (scheme base)
        (scheme load)
        (scheme process-context))

(define (script-directory)
  (let* ((script (car (command-line)))
         (n (string-length script)))
    (let loop ((i (- n 1)))
      (cond
        ((< i 0) "")
        ((char=? (string-ref script i) #\/)
         (substring script 0 (+ i 1)))
        (else (loop (- i 1)))))))

(define (front-end-mode? args)
  (let loop ((rest args) (mode 'run))
    (cond
      ((null? rest) (not (eq? mode 'run)))
      ((string=? (car rest) "--check") (loop (cdr rest) 'check))
      ((string=? (car rest) "--ast") (loop (cdr rest) 'ast))
      ((string=? (car rest) "--tokens") (loop (cdr rest) 'tokens))
      ((string=? (car rest) "--trace") (loop (cdr rest) mode))
      ((and (> (string-length (car rest)) 1)
            (char=? (string-ref (car rest) 0) #\-))
       (loop (cdr rest) mode))
      (else (loop (cdr rest) mode)))))

(let* ((dir (script-directory))
       (driver (if (front-end-mode? (cdr (command-line)))
                   "ada-syntax.scm"
                   "ada-run.scm")))
  (load (string-append dir driver)))
