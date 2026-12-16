;;; Lightweight predefined packages: Calendar, Real_Time,
;;; Synchronous_Task_Control, Dynamic_Priorities, Exceptions, Directories,
;;; Assertions, Command_Line, Environment_Variables, Task_Identification, Tags.
(define-library (tr7-ada simple-packages)
  (export install-calendar-package! install-real-time-package! install-synchronous-task-control-package! install-dynamic-priorities-package! install-exceptions-package! install-directories-package!
          current-priority set-current-priority!
          current-active-priority set-active-priority!
          install-assertions-package!
          install-command-line-package!
          install-environment-variables-package!
          environment-variables-list
          install-task-identification-package!
          install-tags-package!
          make-tag tag-value? tag-value-name tag-type?
          tag-origin-name tag-name-for-type make-registered-tag
          lookup-tag-name raise-tag-error!
          mark-tagged-type! tagged-type-parent)
  (import (scheme base)
          (scheme char)
          (scheme file)
          (scheme process-context)
          (tr7-ada util)
          (tr7-ada state)
          (tr7-ada exact-numbers)
          (tr7-ada values)
          (tr7-ada types)
          (tr7-ada env))
  (begin
(define (calendar-number value)
  (cond ((exact-rational? value) (exact-rational->flonum value))
        ((number-value? value) (inexact value))
        (else value)))

(define (calendar-encode year month day seconds)
  (+ (* (calendar-number year) 10000.0)
     (* (calendar-number month) 100.0)
     (calendar-number day)
     (/ (calendar-number seconds) 86400.0)))

(define (calendar-whole value)
  (exact (round (floor (calendar-number value)))))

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
                (let ((value (calendar-number (car args))))
                  (* (- value (floor value)) 86400.0))))
     (list frame))
    (define-proc!
     '+
     (builtin "ada.calendar.+"
              (lambda (args)
                (+ (calendar-number (car args))
                   (/ (calendar-number (cadr args)) 86400.0))))
     (list frame))
    (define-proc!
     '-
     (builtin "ada.calendar.-"
              (lambda (args)
                (let ((a (calendar-number (car args)))
                      (b (calendar-number (cadr args))))
                  (if (and (number? b)
                           (> (abs b) 100000.0))
                      (* (- a b) 86400.0)
                      (- a (/ b 86400.0))))))
     (list frame))
    (register-package-frame! 'ada.calendar frame)
    (mirror-package! 'ada.calendar frame env)))

(define (install-assertions-package! env)
  (let* ((frame (make-frame))
         (assertion-error (predefined-exception 'assertion_error)))
    (define-object! 'assertion_error
                    (make-cell #f #f assertion-error)
                    (list frame))
    (define-proc!
     'assert
     (builtin "ada.assertions.assert"
              (lambda (args)
                (if (null? args)
                    (ada-internal-error "Assert needs a condition")
                    (if (car args)
                        #f
                        (raise-assertion!
                         (if (and (pair? (cdr args))
                                  (string? (cadr args)))
                             (cadr args)
                             "Assertion failed"))))))
     (list frame))
    (register-package-frame! 'ada.assertions frame)
    (mirror-package! 'ada.assertions frame env)))

(define (install-command-line-package! env)
  (let* ((frame (make-frame))
         (exit-status-type
          (make-enum-type 'ada.command_line.exit_status
                          '(success failure))))
    (define-type! 'exit_status exit-status-type (list frame))
    (define-object! 'success
                    (make-cell exit-status-type #f
                               (make-enum-value exit-status-type 0))
                    (list frame))
    (define-object! 'failure
                    (make-cell exit-status-type #f
                               (make-enum-value exit-status-type 1))
                    (list frame))
    (define-proc!
     'argument_count
     (builtin "ada.command_line.argument_count" (lambda (args) 0))
     (list frame))
    (define-proc!
     'argument
     (builtin "ada.command_line.argument"
              (lambda (args)
                (raise-constraint! "argument number out of range")))
     (list frame))
    (define-proc!
     'command_name
     (builtin "ada.command_line.command_name" (lambda (args) ""))
     (list frame))
    (define-proc!
     'set_exit_status
     (builtin "ada.command_line.set_exit_status" (lambda (args) #f))
     (list frame))
    (register-package-frame! 'ada.command_line frame)
    (mirror-package! 'ada.command_line frame env)))

(define (install-synchronous-task-control-package! env)
  (let* ((frame (make-frame))
         (boolean-type (lookup-type 'boolean env))
         (object-type
          (make-record-type 'ada.synchronous_task_control.suspension_object
                            (list (list 'state boolean-type)
                                  (list 'waiting boolean-type)))))
    (define-type! 'suspension_object object-type (list frame))
    (define-proc!
     'current_state
     (builtin "ada.synchronous_task_control.current_state"
              (lambda (args)
                (location-get
                 (record-field-location (car args) 'state))))
     (list frame))
    (define-proc!
     'set_true
     (builtin "ada.synchronous_task_control.set_true"
              (lambda (args)
                (location-set!
                 (record-field-location (car args) 'state) #t)
                #f))
     (list frame))
    (define-proc!
     'set_false
     (builtin "ada.synchronous_task_control.set_false"
              (lambda (args)
                (location-set!
                 (record-field-location (car args) 'state) #f)
                #f))
     (list frame))
    (define-proc!
     'suspend_until_true
     (builtin "ada.synchronous_task_control.suspend_until_true"
              (lambda (args)
                (let ((location
                       (record-field-location (car args) 'state)))
                  (cond
                    ((location-get location)
                     (location-set! location #f)
                     #f)
                    ((location-get
                      (record-field-location (car args) 'waiting))
                     (raise-program-error!
                      "Suspend_Until_True already has a waiting task"))
                    (else
                     (raise-program-error!
                      "Suspend_Until_True would block in single-task mode"))))))
     (list frame))
    (register-package-frame! 'ada.synchronous_task_control frame)
    (mirror-package! 'ada.synchronous_task_control frame env)))

(define (directory-name-error!)
  (raise (list 'ada-exception (predefined-exception 'name_error)
               "invalid directory name")))

(define (directory-use-error!)
  (raise (list 'ada-exception (predefined-exception 'use_error)
               "directory operation not permitted")))

(define (directory-starts-slash? s)
  (and (> (string-length s) 0)
       (char=? (string-ref s 0) #\/)))

(define (directory-simple-name? name)
  (and (string? name)
       (> (string-length name) 0)
       (let loop ((i 0))
         (cond ((>= i (string-length name)) #t)
               ((char=? (string-ref name i) #\/) #f)
               (else (loop (+ i 1)))))))

(define (directory-segments name)
  (let loop ((i 0) (start #f) (acc '()))
    (cond
      ((>= i (string-length name))
       (reverse (if start (cons (substring name start i) acc) acc)))
      ((char=? (string-ref name i) #\/)
       (loop (+ i 1) #f (if start (cons (substring name start i) acc) acc)))
      ((not start) (loop (+ i 1) i acc))
      (else (loop (+ i 1) start acc)))))

(define (directory-join-segments segments)
  (let loop ((ss segments) (out ""))
    (if (null? ss)
        out
        (loop (cdr ss)
              (if (string=? out "")
                  (car ss)
                  (string-append out "/" (car ss)))))))

(define (directory-but-last segments)
  (let loop ((ss segments) (acc '()))
    (cond ((or (null? ss) (null? (cdr ss))) (reverse acc))
          (else (loop (cdr ss) (cons (car ss) acc))))))

(define (directory-compose directory relative . ext-arg)
  (let ((extension (if (pair? ext-arg) (car ext-arg) "")))
    (when (or (not (string? relative)) (string=? relative "")
              (directory-starts-slash? relative))
      (directory-name-error!))
    (let* ((relative
            (if (and (string? extension) (> (string-length extension) 0))
                (string-append relative extension)
                relative))
           (directory (if (string? directory) directory "")))
      (cond
        ((string=? directory "") relative)
        ((string=? directory "/") (string-append "/" relative))
        ((directory-starts-slash? directory)
         (if (let ((n (string-length directory)))
               (char=? (string-ref directory (- n 1)) #\/))
             (string-append directory relative)
             (string-append directory "/" relative)))
        (else
         (if (let ((n (string-length directory)))
               (and (> n 0) (char=? (string-ref directory (- n 1)) #\/)))
             (string-append directory relative)
             (string-append directory "/" relative)))))))

(define (directory-initial name)
  (when (or (not (string? name)) (string=? name "")) (directory-name-error!))
  (if (directory-starts-slash? name)
      "/"
      (let ((segs (directory-segments name)))
        (if (null? segs) (directory-name-error!) (car segs)))))

(define (directory-relative-name name)
  (when (or (not (string? name)) (string=? name "")) (directory-name-error!))
  (cond
    ((directory-simple-name? name) (directory-name-error!))
    ((member name '("." ".." "/")) (directory-name-error!))
    ((directory-starts-slash? name)
     (let ((segs (directory-segments name)))
       (if (null? segs) (directory-name-error!)
           (directory-join-segments segs))))
    (else
     (let ((segs (directory-segments name)))
       (if (or (null? segs) (null? (cdr segs)))
           (directory-name-error!)
           (directory-join-segments (cdr segs)))))))

(define (directory-containing name)
  (when (or (not (string? name)) (string=? name "")) (directory-name-error!))
  (cond
    ((string=? name "/") (directory-use-error!))
    ((or (string=? name ".") (string=? name "..")
         (directory-simple-name? name))
     (directory-use-error!))
    ((directory-starts-slash? name)
     (let* ((segs (directory-segments name))
            (prefix (directory-but-last segs)))
       (if (null? prefix) "/" (string-append "/" (directory-join-segments prefix)))))
    (else
     (let* ((segs (directory-segments name))
            (prefix (directory-but-last segs)))
       (if (null? prefix) (directory-use-error!)
           (directory-join-segments prefix))))))

(define (directory-simple name)
  (when (or (not (string? name)) (string=? name "")) (directory-name-error!))
  (if (string=? name "/")
      "/"
      (let ((segs (directory-segments name)))
        (if (null? segs) (directory-name-error!)
            (let loop ((ss segs))
              (if (null? (cdr ss)) (car ss) (loop (cdr ss))))))))

(define (install-directories-package! env)
  (let* ((parent (make-frame))
         (child (make-frame))
         (case-kind-type
          (make-enum-type 'ada.directories.name_case_kind
                          '(unknown case_sensitive case_insensitive
                            case_preserving))))
    (define-type! 'name_case_kind case-kind-type (list parent))
    (define-object! 'unknown
                    (make-cell case-kind-type #f
                               (make-enum-value case-kind-type 0))
                    (list parent))
    (define-object! 'case_sensitive
                    (make-cell case-kind-type #f
                               (make-enum-value case-kind-type 1))
                    (list parent))
    (define-object! 'case_insensitive
                    (make-cell case-kind-type #f
                               (make-enum-value case-kind-type 2))
                    (list parent))
    (define-object! 'case_preserving
                    (make-cell case-kind-type #f
                               (make-enum-value case-kind-type 3))
                    (list parent))
    (define-proc!
     'current_directory
     (builtin "ada.directories.current_directory"
              (lambda (args) "/tmp"))
     (list parent))
    (define-proc!
     'full_name
     (builtin "ada.directories.full_name"
              (lambda (args)
                (let ((name (car args)))
                  (when (or (not (string? name)) (string=? name ""))
                    (directory-name-error!))
                  (if (directory-starts-slash? name)
                      name
                      (string-append "/tmp/" name)))))
     (list parent))
    (define-proc!
     'delete_file
     (builtin "ada.directories.delete_file"
              (lambda (args)
                (let ((name (car args)))
                  (if (and (string? name) (file-exists? name))
                      (begin (delete-file name) #f)
                      (directory-name-error!)))))
     (list parent))
    (define-proc!
     'name_case_equivalence
     (builtin "ada.directories.name_case_equivalence"
              (lambda (args)
                (let ((name (car args)))
                  (when (or (not (string? name)) (string=? name ""))
                    (directory-name-error!))
                  (make-enum-value case-kind-type 1))))
     (list parent))
    (for-each
     (lambda (entry)
       (define-proc!
        (car entry)
        (builtin (cadr entry) (caddr entry))
        (list parent))
       (define-proc!
        (car entry)
        (builtin (cadr entry) (caddr entry))
        (list child)))
     (list
      (list 'is_simple_name "ada.directories.is_simple_name"
            (lambda (args) (directory-simple-name? (car args))))
      (list 'is_root_directory_name "ada.directories.is_root_directory_name"
            (lambda (args) (string=? (car args) "/")))
      (list 'is_parent_directory_name "ada.directories.is_parent_directory_name"
            (lambda (args) (string=? (car args) "..")))
      (list 'is_current_directory_name "ada.directories.is_current_directory_name"
            (lambda (args) (string=? (car args) ".")))
      (list 'is_full_name "ada.directories.is_full_name"
            (lambda (args) (and (string? (car args))
                                (directory-starts-slash? (car args)))))
      (list 'is_relative_name "ada.directories.is_relative_name"
            (lambda (args)
              (and (string? (car args))
                   (> (string-length (car args)) 0)
                   (not (directory-starts-slash? (car args))))))
      (list 'simple_name "ada.directories.simple_name"
            (lambda (args) (directory-simple (car args))))
      (list 'containing_directory "ada.directories.containing_directory"
            (lambda (args) (directory-containing (car args))))
      (list 'initial_directory "ada.directories.initial_directory"
            (lambda (args) (directory-initial (car args))))
      (list 'relative_name "ada.directories.relative_name"
            (lambda (args) (directory-relative-name (car args))))
      (list 'compose "ada.directories.compose"
            (lambda (args)
              (directory-compose (car args) (cadr args)
                                 (if (and (pair? (cddr args))
                                          (string? (caddr args)))
                                     (caddr args)
                                     ""))))))
    (define-object! 'name_error
                    (make-cell #f #f (predefined-exception 'name_error))
                    (list parent))
    (define-object! 'use_error
                    (make-cell #f #f (predefined-exception 'use_error))
                    (list parent))
    (define-object! 'name_error
                    (make-cell #f #f (predefined-exception 'name_error))
                    (list child))
    (define-object! 'use_error
                    (make-cell #f #f (predefined-exception 'use_error))
                    (list child))
    (register-package-frame! 'ada.directories parent)
    (register-package-frame! 'ada.directories.hierarchical_file_names child)
    (mirror-package! 'ada.directories parent env)
    (mirror-package! 'ada.directories.hierarchical_file_names child env)))

(define *main-priority* 15)
(define *active-priority* #f)

(define (current-active-priority)
  (or *active-priority* (current-priority)))
(define (set-active-priority! priority)
  (set! *active-priority* priority))

(define (current-priority)
  (cond ((and *current-task* (task-value? *current-task*))
         (task-value-priority *current-task*))
        (else *main-priority*)))

(define (set-current-priority! priority)
  (cond ((and *current-task* (task-value? *current-task*))
         (task-value-set-priority! *current-task* priority))
        (else (set! *main-priority* priority))))

(define (install-dynamic-priorities-package! env)
  (let ((frame (make-frame)))
    (set! *main-priority* 15)
    (set! *active-priority* #f)
    (define-proc!
     'get_priority
     (builtin "ada.dynamic_priorities.get_priority"
              (lambda (args)
                (if (and (pair? args) (task-value? (car args)))
                    (task-value-priority (car args))
                    (current-priority))))
     (list frame))
    (define-proc!
     'set_priority
     (builtin "ada.dynamic_priorities.set_priority"
              (lambda (args)
                (let ((priority (car args))
                      (task (and (pair? (cdr args)) (cadr args))))
                  (cond ((and task (task-value? task))
                         (task-value-set-priority! task priority))
                        ((and *current-task* (task-value? *current-task*))
                         (task-value-set-priority! *current-task* priority))
                        (else (set! *main-priority* priority)))
                  #f)))
     (list frame))
    (register-package-frame! 'ada.dynamic_priorities frame)
    (mirror-package! 'ada.dynamic_priorities frame env)))

(define *real-time-clock* 0)
(define real-time-clock-tick 100000000)
(define real-time-unit 1000000000)

(define (install-real-time-package! env)
  (let* ((frame (make-frame))
         (bound 1000000000000000000)
         (time-type (make-scalar-type 'ada.real_time.time 'integer
                                      (- bound) bound))
         (span-type (make-scalar-type 'ada.real_time.time_span 'integer
                                      (- bound) bound))
         (seconds-type (make-scalar-type 'ada.real_time.seconds_count 'integer
                                         min-integer max-integer)))
    (set! *real-time-clock* real-time-unit)
    (define-type! 'time time-type (list frame))
    (define-type! 'time_span span-type (list frame))
    (define-type! 'seconds_count seconds-type (list frame))
    (define-object! 'time_first
                    (make-cell time-type #f (- bound)) (list frame))
    (define-object! 'time_last
                    (make-cell time-type #f bound) (list frame))
    (define-object! 'time_span_first
                    (make-cell span-type #f (- bound)) (list frame))
    (define-object! 'time_span_last
                    (make-cell span-type #f bound) (list frame))
    (define-object! 'time_span_zero
                    (make-cell span-type #f 0) (list frame))
    (define-object! 'time_span_unit
                    (make-cell span-type #f 1) (list frame))
    (define-proc!
     '<
     (builtin "ada.real_time.<"
              (lambda (args) (< (car args) (cadr args))))
     (list frame))
    (define-proc!
     '<=
     (builtin "ada.real_time.<="
              (lambda (args) (<= (car args) (cadr args))))
     (list frame))
    (define-proc!
     '>
     (builtin "ada.real_time.>"
              (lambda (args) (> (car args) (cadr args))))
     (list frame))
    (define-proc!
     '>=
     (builtin "ada.real_time.>="
              (lambda (args) (>= (car args) (cadr args))))
     (list frame))
    (define-proc!
     '=
     (builtin "ada.real_time.="
              (lambda (args) (= (car args) (cadr args))))
     (list frame))
    (define-proc!
     '/=
     (builtin "ada.real_time./="
              (lambda (args) (/= (car args) (cadr args))))
     (list frame))
    (define-proc!
     '+
     (builtin "ada.real_time.+"
              (lambda (args) (+ (car args) (cadr args))))
     (list frame))
    (define-proc!
     '-
     (builtin "ada.real_time.-"
              (lambda (args)
                (if (null? (cdr args))
                    (- (car args))
                    (- (car args) (cadr args)))))
     (list frame))
    (define-proc!
     '*
     (builtin "ada.real_time.*"
              (lambda (args) (* (car args) (cadr args))))
     (list frame))
    (define-proc!
     '/
     (builtin "ada.real_time./"
              (lambda (args)
                (let ((right (cadr args)))
                  (if (= right 0)
                      (raise-constraint! "Real_Time division by zero")
                      (quotient (car args) right)))))
     (list frame))
    (define-proc!
     'abs
     (builtin "ada.real_time.abs"
              (lambda (args) (abs (car args))))
     (list frame))
    (define-proc!
     'clock
     (builtin "ada.real_time.clock"
              (lambda (args)
                (let ((now *real-time-clock*))
                  (set! *real-time-clock*
                        (+ *real-time-clock* real-time-clock-tick))
                  now)))
     (list frame))
    (define-proc!
     'time_of
     (builtin "ada.real_time.time_of"
              (lambda (args)
                (+ (* (car args) real-time-unit) (cadr args))))
     (list frame))
    (define-proc!
     'split
     (builtin "ada.real_time.split" (lambda (args) #f))
     (list frame))
    (define-proc!
     'to_duration
     (builtin "ada.real_time.to_duration"
              (lambda (args)
                (/ (inexact (calendar-number (car args))) 1.0e9)))
     (list frame))
    (define-proc!
     'to_time_span
     (builtin "ada.real_time.to_time_span"
              (lambda (args)
                (exact (round (* (inexact (calendar-number (car args)))
                                 1.0e9)))))
     (list frame))
    (define-proc!
     'nanoseconds
     (builtin "ada.real_time.nanoseconds"
              (lambda (args) (car args)))
     (list frame))
    (define-proc!
     'microseconds
     (builtin "ada.real_time.microseconds"
              (lambda (args) (* (car args) 1000)))
     (list frame))
    (define-proc!
     'milliseconds
     (builtin "ada.real_time.milliseconds"
              (lambda (args) (* (car args) 1000000)))
     (list frame))
    (register-package-frame! 'ada.real_time frame)
    (mirror-package! 'ada.real_time frame env)))

(define *environment-variables* '())

(define (environment-variable-entry name)
  (let loop ((entries *environment-variables*))
    (cond ((null? entries) #f)
          ((string=? (caar entries) name) (car entries))
          (else (loop (cdr entries))))))

(define (environment-variable-remove name)
  (let loop ((entries *environment-variables*) (acc '()))
    (cond ((null? entries) (reverse acc))
          ((string=? (caar entries) name) (loop (cdr entries) acc))
          (else (loop (cdr entries) (cons (car entries) acc))))))

(define (environment-variables-list)
  (map (lambda (entry)
         (cons (substring (car entry) 0 (string-length (car entry)))
               (substring (cdr entry) 0 (string-length (cdr entry)))))
       *environment-variables*))

(define (install-environment-variables-package! env)
  (let ((frame (make-frame)))
    (set! *environment-variables*
          (map (lambda (entry)
                 (cons (substring (car entry) 0 (string-length (car entry)))
                       (substring (cdr entry) 0 (string-length (cdr entry)))))
               (get-environment-variables)))
    (define-proc!
     'exists
     (builtin "ada.environment_variables.exists"
              (lambda (args)
                (and (environment-variable-entry (car args)) #t)))
     (list frame))
    (define-proc!
     'value
     (builtin "ada.environment_variables.value"
              (lambda (args)
                (let ((entry (environment-variable-entry (car args))))
                  (cond
                    (entry (string-copy (cdr entry)))
                    ((>= (length args) 2)
                     (string-copy (cadr args)))
                    (else
                     (raise-constraint!
                      "environment variable does not exist"))))))
     (list frame))
    (define-proc!
     'set
     (builtin "ada.environment_variables.set"
              (lambda (args)
                (let ((name (string-copy (car args)))
                      (value (string-copy (cadr args))))
                  (set! *environment-variables*
                        (cons (cons name value)
                              (environment-variable-remove name)))
                  #f)))
     (list frame))
    (define-proc!
     'clear
     (builtin "ada.environment_variables.clear"
              (lambda (args)
                (if (null? args)
                    (set! *environment-variables* '())
                    (set! *environment-variables*
                          (environment-variable-remove (car args))))
                #f))
     (list frame))
    (define-proc!
     'iterate
     (builtin "ada.environment_variables.iterate"
              (lambda (args) #f))
     (list frame))
    (register-package-frame! 'ada.environment_variables frame)
    (mirror-package! 'ada.environment_variables frame env)))

(define (exception-id-name value)
  (cond
    ((ada-exception-condition? value)
     (string-upcase
      (symbol->string (exception-object-name (cadr value)))))
    ((exception-object? value)
     (string-upcase
      (symbol->string (exception-object-name value))))
    (else "")))

(define (install-exceptions-package! env)
  (let* ((frame (make-frame))
         (occurrence-type (list 'exception-occurrence
                                'ada.exceptions.exception_occurrence))
         (exception-id-type (list 'exception-id
                                  'ada.exceptions.exception_id))
         (null-id (make-exception-object 'null_id)))
    (define-type! 'exception_occurrence occurrence-type (list frame))
    (define-type! 'exception_id exception-id-type (list frame))
    (define-object! 'null_id
                    (make-cell exception-id-type #f null-id)
                    (list frame))
    (set! *type-default-values*
          (cons (cons 'ada.exceptions.exception_id null-id)
                *type-default-values*))
    (define-proc!
     'exception_name
     (builtin "ada.exceptions.exception_name"
              (lambda (args)
                (exception-id-name (car args))))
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
                  (string-append
                   (exception-id-name value) ": "
                   (if (and (ada-exception-condition? value)
                            (caddr value) (string? (caddr value)))
                       (caddr value) "")))))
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

(define (install-task-identification-package! env)
  (let* ((frame (make-frame))
         (task-id-type (list 'task-id 'ada.task_identification.task_id))
         (null-task (make-task-value #f)))
    (define-type! 'task_id task-id-type (list frame))
    (define-object! 'null_task_id
                    (make-cell task-id-type #f null-task)
                    (list frame))
    (set! *type-default-values*
          (cons (cons 'ada.task_identification.task_id null-task)
                *type-default-values*))
    (define-proc!
     'image
     (builtin "ada.task_identification.image"
              (lambda (args)
                (let ((value (car args)))
                  (if (eq? value null-task)
                      "null task"
                      (string-append "task:" (number->string (object-address-value (make-cell #f #f value))))))))
     (list frame))
    (define-proc!
     'current_task
     (builtin "ada.task_identification.current_task"
              (lambda (args)
                (if *current-task* *current-task* null-task)))
     (list frame))
    (register-package-frame! 'ada.task_identification frame)
    (mirror-package! 'ada.task_identification frame env)))

(define (install-tags-package! env)
  (let ((frame (make-frame))
        (tag-type (list 'tag-type 'ada.tags.tag)))
    (define-type! 'tag tag-type (list frame))
    (let ((error (make-exception-object 'ada.tags.tag_error)))
      (set! *ada-tag-error* error)
      (define-object! 'tag_error (make-cell #f #f error) (list frame)))
    (define-proc!
     'external_tag
     (builtin "ada.tags.external_tag"
              (lambda (args)
                (if (or (null? args) (not (tag-value? (car args))))
                    (ada-internal-error "External_Tag needs a tag")
                    (tag-value-name (car args)))))
     (list frame))
    (define-proc!
     'expanded_name
     (builtin "ada.tags.expanded_name"
              (lambda (args)
                (if (or (null? args) (not (tag-value? (car args))))
                    (ada-internal-error "Expanded_Name needs a tag")
                    (tag-value-name (car args)))))
     (list frame))
    (define-proc!
     'internal_tag
     (builtin "ada.tags.internal_tag"
              (lambda (args)
                (if (or (null? args) (not (string? (car args))))
                    (ada-internal-error "Internal_Tag needs a string")
                    (or (lookup-tag-name (car args))
                        (raise-tag-error!
                         (string-append "unknown tag "
                                        (car args)))))))
     (list frame))
    (define-proc!
     '=
     (builtin "ada.tags.="
              (lambda (args)
                (and (= (length args) 2)
                     (tag-value? (car args))
                     (tag-value? (cadr args))
                     (string-ci=? (tag-value-name (car args))
                                  (tag-value-name (cadr args))))))
     (list frame))
    (define-proc!
     '/=
     (builtin "ada.tags./="
              (lambda (args)
                (not (and (= (length args) 2)
                          (tag-value? (car args))
                          (tag-value? (cadr args))
                          (string-ci=? (tag-value-name (car args))
                                       (tag-value-name (cadr args)))))))
     (list frame))
    (register-package-frame! 'ada.tags frame)
    (mirror-package! 'ada.tags frame env)))

(define (make-tag type name)
  (vector 'ada-tag type name))
(define (tag-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'ada-tag)))
(define (tag-value-name v) (vector-ref v 2))
(define (tag-type? t) (and (pair? t) (eq? (car t) 'tag-type)))

(define (tag-origin-name type)
  (let loop ((entries *record-specialized-from*))
    (cond
      ((null? entries) #f)
      ((eq? (car (car entries)) type)
       (let* ((base (cdr (car entries)))
              (entry (and base (assq base *type-qualified-names*))))
         (or (and entry (cdr entry))
             (and base (tag-origin-name base)))))
      (else (loop (cdr entries))))))

(define (tag-name-for-type type)
  (let* ((entry (and type (assq type *type-qualified-names*)))
         (same-name
          (and type
               (let loop ((all *type-qualified-names*) (best #f))
                 (cond
                   ((null? all) best)
                   ((eq? (type-name (car (car all))) (type-name type))
                    (let ((candidate (cdr (car all))))
                      (loop (cdr all)
                            (if (or (not best)
                                    (< (string-length candidate)
                                       (string-length best)))
                                candidate
                                best))))
                   (else (loop (cdr all) best))))))
         (qualified (if entry
                        (cdr entry)
                        (or (and type (tag-origin-name type))
                            same-name
                            (if type (symbol->string (type-name type))
                                "UNKNOWN"))))
         (main (and *main-program-name*
                    (symbol->string *main-program-name*)))
         (qualified
          (if (and main
                   (not (string-prefix?
                         (string-append main ".") qualified)))
              (string-append main "." qualified)
              qualified)))
    (string-upcase qualified)))

(define (make-registered-tag type)
  (let* ((name (tag-name-for-type type))
         (existing (assoc name *tag-registry*)))
    (if existing
        (cdr existing)
        (let ((tag (make-tag type name)))
          (set! *tag-registry* (cons (cons name tag) *tag-registry*))
          tag))))

(define (lookup-tag-name name)
  (let loop ((entries *tag-registry*))
    (cond ((null? entries) #f)
          ((string-ci=? name (car (car entries))) (cdr (car entries)))
          (else (loop (cdr entries))))))

(define (raise-tag-error! message)
  (raise (list 'ada-exception *ada-tag-error* message)))

(define (mark-tagged-type! name parent-name)
  (set! *tagged-type-parents* (cons (cons name parent-name) *tagged-type-parents*)))

(define (tagged-type-parent name)
  (let ((entry (assq name *tagged-type-parents*)))
    (and entry (cdr entry))))

))
