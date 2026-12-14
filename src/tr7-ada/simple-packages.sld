;;; Lightweight predefined packages: Ada.Calendar and Ada.Exceptions.
(define-library (tr7-ada simple-packages)
  (export install-calendar-package! install-exceptions-package!)
  (import (scheme base)
          (scheme char)
          (tr7-ada util)
          (tr7-ada values)
          (tr7-ada types)
          (tr7-ada env))
  (begin
(define (calendar-encode year month day seconds)
  (+ (* year 10000.0) (* month 100.0) day
     (/ seconds 86400.0)))

(define (calendar-whole value)
  (exact (round (floor value))))

(define (install-calendar-package! env)
  (let ((frame (make-frame))
        (time-type (make-scalar-type 'ada.calendar.time 'float #f #f)))
    (define-type! 'time time-type (list frame))
    (define-proc!
     'time_of
     (builtin "ada.calendar.time_of"
              (lambda (args)
                (if (< (length args) 3)
                    (ada-internal-error "Time_Of needs year, month and day")
                    (calendar-encode (car args) (cadr args) (caddr args)
                                     (if (null? (cdddr args)) 0.0
                                         (cadddr args))))))
     (list frame))
    (define-proc!
     'clock
     (builtin "ada.calendar.clock"
              (lambda (args) (calendar-encode 2026 12 14 0.0)))
     (list frame))
    (define-proc!
     'year
     (builtin "ada.calendar.year"
              (lambda (args)
                (quotient (calendar-whole (car args)) 10000)))
     (list frame))
    (define-proc!
     'month
     (builtin "ada.calendar.month"
              (lambda (args)
                (quotient (modulo (calendar-whole (car args)) 10000) 100)))
     (list frame))
    (define-proc!
     'day
     (builtin "ada.calendar.day"
              (lambda (args)
                (modulo (calendar-whole (car args)) 100)))
     (list frame))
    (define-proc!
     'seconds
     (builtin "ada.calendar.seconds"
              (lambda (args)
                (* (- (car args) (floor (car args))) 86400.0)))
     (list frame))
    (define-proc!
     '+
     (builtin "ada.calendar.+"
              (lambda (args)
                (+ (car args) (/ (cadr args) 86400.0))))
     (list frame))
    (define-proc!
     '-
     (builtin "ada.calendar.-"
              (lambda (args)
                (if (and (number? (cadr args))
                         (> (abs (cadr args)) 100000.0))
                    (* (- (car args) (cadr args)) 86400.0)
                    (- (car args) (/ (cadr args) 86400.0)))))
     (list frame))
    (register-package-frame! 'ada.calendar frame)
    (mirror-package! 'ada.calendar frame env)))

(define (install-exceptions-package! env)
  (let* ((frame (make-frame))
         (occurrence-type (list 'exception-occurrence
                                'ada.exceptions.exception_occurrence)))
    (define-type! 'exception_occurrence occurrence-type (list frame))
    (define-proc!
     'exception_name
     (builtin "ada.exceptions.exception_name"
              (lambda (args)
                (let ((value (car args)))
                  (if (ada-exception-condition? value)
                      (string-upcase
                       (symbol->string
                        (exception-object-name (cadr value))))
                      ""))))
     (list frame))
    (define-proc!
     'exception_message
     (builtin "ada.exceptions.exception_message"
              (lambda (args)
                (let ((value (car args)))
                  (if (and (ada-exception-condition? value)
                           (caddr value)
                           (string? (caddr value)))
                      (caddr value)
                      ""))))
     (list frame))
    (define-proc!
     'exception_information
     (builtin "ada.exceptions.exception_information"
              (lambda (args)
                (let ((value (car args)))
                  (if (ada-exception-condition? value)
                      (string-append
                       (string-upcase
                        (symbol->string
                         (exception-object-name (cadr value))))
                       ": "
                       (if (and (caddr value) (string? (caddr value)))
                           (caddr value) ""))
                      ""))))
     (list frame))
    (define-proc!
     'reraise_occurrence
     (builtin "ada.exceptions.reraise_occurrence"
              (lambda (args)
                (let ((value (car args)))
                  (if (ada-exception-condition? value)
                      (raise value)
                      (ada-internal-error
                       "Reraise_Occurrence needs an exception occurrence")))))
     (list frame))
    (register-package-frame! 'ada.exceptions frame)
    (mirror-package! 'ada.exceptions frame env)))
))
