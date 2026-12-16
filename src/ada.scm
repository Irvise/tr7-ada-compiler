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
        (scheme process-context)
        (tr7-ada cli))

(define (script-directory)
  (let* ((script (car (command-line)))
         (n (string-length script)))
    (let loop ((i (- n 1)))
      (cond
        ((< i 0) "")
        ((char=? (string-ref script i) #\/)
         (substring script 0 (+ i 1)))
        (else (loop (- i 1)))))))

(let* ((dir (script-directory))
       (driver (if (front-end-args? (cdr (command-line)))
                   "ada-syntax.scm"
                   "ada-run.scm")))
  (load (string-append dir driver)))
