;;; ada.scm -- entry point for the tr7-ada Ada 2022 compiler.
;;;
;;; Run with TR7 in -1 mode so that (command-line) receives the arguments:
;;;
;;;   tr7i -1 src/ada.scm [--check|--ast|--tokens] FILE.adb

(import (scheme base)
        (scheme char)
        (scheme write)
        (scheme file)
        (scheme process-context)
        (tr7-ada util)
        (tr7-ada lexer)
        (tr7-ada parser)
        (tr7-ada interpreter))

(define (usage)
  (display "usage: tr7i -1 src/ada.scm [--check|--ast|--tokens] FILE.adb")
  (newline)
  (exit 1))

(define (read-file source-path)
  (let ((port (open-input-file source-path)))
    (let loop ((chars '()))
      (let ((c (read-char port)))
        (if (eof-object? c)
            (begin (close-input-port port)
                   (list->string (reverse chars)))
            (loop (cons c chars)))))))

(define (report-error e)
  (if (and (pair? e) (eq? (car e) 'ada-error))
      (let ((msg (cadr e)) (line (caddr e)) (col (cadddr e)))
        (if (and line col)
            (begin
              (display "error: ")
              (display line)
              (display ":")
              (display col)
              (display ": ")
              (display msg)
              (newline))
            (begin (display "error: ") (display msg) (newline))))
      (if (error-object? e)
          (begin
            (display "error: ")
            (display (error-object-message e))
            (newline)
            (write (error-object-irritants e))
            (newline))
          (begin
            (display "error: ")
            (write e)
            (newline)))))

(define (main)
  (let loop ((mode 'run) (files '()) (rest (cdr (command-line))))
    (cond
      ((null? rest)
       (if (null? files)
           (usage)
           (run-compiler mode (reverse files))))
      ((string=? (car rest) "--check") (loop 'check files (cdr rest)))
      ((string=? (car rest) "--ast") (loop 'ast files (cdr rest)))
      ((string=? (car rest) "--tokens") (loop 'tokens files (cdr rest)))
      ((and (> (string-length (car rest)) 1)
            (char=? (string-ref (car rest) 0) #\-))
       (usage))
      (else (loop mode (cons (car rest) files) (cdr rest))))))

(define (run-compiler mode files)
  (guard (e (#t (report-error e) (exit 1)))
    (cond
      ((eq? mode 'tokens)
       (for-each
        (lambda (path)
          (display path) (display ":")
          (newline)
          (write (map (lambda (t) (list (token-kind t)
                                        (token-value t)
                                        (token-line t)
                                        (token-column t)))
                      (tokenize (read-file path))))
          (newline))
        files))
      (else
       (let ((units (map (lambda (path)
                           (parse-source (read-file path)))
                         files)))
         (cond
           ((eq? mode 'ast)
            (write units)
            (newline))
           ((eq? mode 'check)
            (check-units units)
            (display "OK: ")
            (display (string-join files " "))
            (newline))
           (else
            (interpret-units units))))))))

(main)
