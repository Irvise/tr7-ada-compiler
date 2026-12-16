;;; ada-syntax.scm -- front-end (token/parse/check) driver for tr7-ada.
;;;
;;; This entry point intentionally imports only the lexer, parser, checks and
;;; small CLI helpers so that --check, --ast and --tokens avoid compiling the
;;; semantic interpreter.

(import (scheme base)
        (scheme char)
        (scheme write)
        (scheme process-context)
        (tr7-ada util)
        (tr7-ada cli)
        (tr7-ada lexer)
        (tr7-ada parser)
        (tr7-ada checks))

(define (parse-file path)
  (let ((source (read-ada-file path)))
    (set-diagnostic-source! source)
    (parse-source-units source)))

(define (run-compiler mode files)
  (case mode
    ((tokens)
     (for-each
      (lambda (path)
        (display path) (display ":")
        (newline)
        (write (map (lambda (t) (list (token-kind t)
                                      (token-value t)
                                      (token-line t)
                                      (token-column t)))
                    (tokenize (read-ada-file path))))
        (newline))
      files))
    ((ast)
     (write (apply append (map parse-file files)))
     (newline))
    ((check)
     (let ((units (apply append (map parse-file files))))
       (check-units units))
     (display "OK: ")
     (display (string-join files " "))
     (newline))
    (else
     (error "unexpected front-end mode" mode))))

(define (main)
  (let* ((parsed (parse-command-line (cdr (command-line))))
         (mode (car parsed))
         (files (cadr parsed)))
    (guard (e (#t (report-error e '()) (exit 1)))
      (run-compiler mode files))))

(main)
