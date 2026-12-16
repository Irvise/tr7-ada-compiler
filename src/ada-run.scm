;;; ada-run.scm -- full compiler/interpreter driver for tr7-ada.

(import (scheme base)
        (scheme process-context)
        (tr7-ada cli)
        (tr7-ada parser)
        (tr7-ada interpreter))

(define (parse-file path)
  (let ((source (read-ada-file path)))
    (set-diagnostic-source! source)
    (parse-source-units source)))

(define (main)
  (let* ((parsed (parse-command-line (cdr (command-line))))
         (mode (car parsed))
         (files (cadr parsed))
         (trace? (list-ref parsed 2)))
    (when trace? (set-trace! #t))
    (unless (eq? mode 'run)
      (error "unexpected run mode" mode))
    (guard (e (#t (report-error e (call-stack)) (exit 1)))
      (interpret-units (apply append (map parse-file files))))))

(main)
