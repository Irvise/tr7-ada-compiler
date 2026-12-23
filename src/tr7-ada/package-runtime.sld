;;; Predefined-package runtime handlers and installers: Complex_IO,
;;; Calendar/Real_Time split operations, Synchronous_Task_Control,
;;; Environment_Variables iteration, wide Text_IO and extra modular packages.
(define-library (tr7-ada package-runtime)
  (export set-package-runtime-hooks!
          install-generic-complex-elementary-package!
          execute-complex-io-put
          execute-complex-io-get
          install-generic-complex-io-package!
          execute-stc-set-true
          execute-stc-set-false
          execute-stc-suspend
          execute-calendar-split
          execute-real-time-split
          execute-environment-variables-iterate
          install-extra-modular-packages!
          install-wide-text-io-package!
          evaluate-raw-args
          numeric-param
          io-frame-default
          write-put-target!
          assoc-arg-expr
          assoc-value-expr
          calendar-split-named-arg-expr
          find-raw-entry)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) ada-internal-error caddr)
          (only (tr7-ada state) *current-input-file* *current-task* *data-error* *layout-error* *modular-types* *task-waits* state-set-modular-types! state-set-task-waits!)
          (only (tr7-ada values) builtin builtin-data builtin? find-raw-entry location-get location-set! location-type make-cell procedure-value? raise-constraint! raise-program-error! type-name)
          (only (tr7-ada types) access-value-cell access-value? make-scalar-type null-access? pad-output-left record-field-location scalar-digits task-value?)
          (only (tr7-ada env) define-in-frame! define-object! define-proc! define-type! expand-package-alias find-package-frame frame-lookup-type frame-slot lookup-object lookup-type make-frame mirror-package! register-package-frame!)
          (only (tr7-ada simple-packages) calendar-arithmetic-difference-values calendar-split-day-duration-values calendar-split-time-values environment-variables-list)
          (only (tr7-ada text-io) render-floating-image text-file-input-char text-file-unread-char text-file? text-io-output-text!)
          (only (tr7-ada strings) string-lower-bound)
          (only (tr7-ada numerics) complex-im complex-re complex-type-real-type complex-value? install-complex-elementary-functions-package! make-complex-value)
          (only (tr7-ada hooks) hook-invoke hook-set! make-hook)
          )
  (begin

(define *package-runtime-eval-expr-hook* (make-hook "package-runtime eval-expr"))
(define *package-runtime-eval-lvalue-hook*
  (make-hook "package-runtime eval-lvalue"))
(define *package-runtime-infer-type-hook*
  (make-hook "package-runtime infer-expression-type"))
(define *package-runtime-call-procedure-hook*
  (make-hook "package-runtime call-procedure-with-values"))
(define *package-runtime-resume-task-hook*
  (make-hook "package-runtime resume-task-now!"))
(define *package-runtime-yield-task-hook*
  (make-hook "package-runtime yield-current-task!"))

(define (set-package-runtime-hooks!
         eval-expr eval-lvalue infer-type call-procedure
         resume-task yield-task)
  (hook-set! *package-runtime-eval-expr-hook* eval-expr)
  (hook-set! *package-runtime-eval-lvalue-hook* eval-lvalue)
  (hook-set! *package-runtime-infer-type-hook* infer-type)
  (hook-set! *package-runtime-call-procedure-hook* call-procedure)
  (hook-set! *package-runtime-resume-task-hook* resume-task)
  (hook-set! *package-runtime-yield-task-hook* yield-task))

(define (eval-expr expr env)
  (hook-invoke *package-runtime-eval-expr-hook* expr env))
(define (eval-lvalue expr env)
  (hook-invoke *package-runtime-eval-lvalue-hook* expr env))
(define (infer-expression-type expr env)
  (hook-invoke *package-runtime-infer-type-hook* expr env))
(define (call-procedure-with-values proc values env)
  (hook-invoke *package-runtime-call-procedure-hook* proc values env))
(define (resume-task-now! task)
  (hook-invoke *package-runtime-resume-task-hook* task))
(define (yield-current-task! . args)
  (if (null? args)
      (hook-invoke *package-runtime-yield-task-hook*)
      (hook-invoke *package-runtime-yield-task-hook* (car args))))

(define (assoc-value-expr assoc)
  (case (car assoc)
    ((pos) (cadr assoc))
    ((named) (caddr assoc))
    ((others) (cadr assoc))
    (else #f)))

(define (assoc-arg-expr args name position)
  (let ((named (let loop ((as args))
                 (cond ((null? as) #f)
                       ((and (eq? (caar as) 'named)
                             (eq? (cadr (car as)) name))
                        (assoc-value-expr (car as)))
                       (else (loop (cdr as)))))))
    (or named
        (if (and (< position (length args))
                 (eq? (car (list-ref args position)) 'pos))
            (assoc-value-expr (list-ref args position))
            #f))))

(define (evaluate-raw-args args env)
  (let loop ((as args) (i 0) (acc '()))
    (if (null? as)
        (reverse acc)
        (let* ((assoc (car as))
               (key (if (eq? (car assoc) 'named)
                        (cadr assoc)
                        i))
               (value (eval-expr (assoc-value-expr assoc) env)))
          (loop (cdr as) (+ i 1) (cons (cons key value) acc))))))

(define (numeric-param entries name position default)
  (let ((entry (or (find-raw-entry entries name)
                   (find-raw-entry entries position))))
    (if entry (cdr entry) default)))

(define (io-frame-default frame name fallback)
  (let ((object (lookup-object name (list frame))))
    (if object (location-get object) fallback)))

(define (write-put-target! target image)
  (if (string? target)
      (let ((length (string-length target)))
        (if (> (string-length image) length)
            (raise (list 'ada-exception *layout-error*
                         "Put target string is too short"))
            (let* ((padded (pad-output-left image length)))
              (let loop ((i 0))
                (when (< i length)
                  (string-set! target i (string-ref padded i))
                  (loop (+ i 1))))
              #f)))
      (begin (text-io-output-text! target image) #f)))

(define (install-generic-complex-elementary-package!
         name frame env package-name)
  (let* ((resolved (or (expand-package-alias package-name) package-name))
         (source-frame (find-package-frame resolved))
         (complex-type (and source-frame
                            (frame-lookup-type source-frame 'complex)))
         (imaginary-type (and source-frame
                              (frame-lookup-type source-frame 'imaginary))))
    (when (or (not complex-type) (not imaginary-type))
      (ada-internal-error
       "Generic_Complex_Elementary_Functions needs a Complex_Types instance"))
    (install-complex-elementary-functions-package!
     name frame env complex-type imaginary-type
     (complex-type-real-type complex-type))))

(define (complex-io-data-error!)
  (raise (list 'ada-exception *data-error*
               "invalid complex numeric input")))

(define (make-complex-io-source-vector read unread position)
  (vector read unread position))

(define (complex-io-source-read src) ((vector-ref src 0)))
(define (complex-io-source-unread src) ((vector-ref src 1)))
(define (complex-io-source-position src) ((vector-ref src 2)))

(define (make-complex-io-file-source file)
  (make-complex-io-source-vector
   (lambda () (text-file-input-char file))
   (lambda () (text-file-unread-char file))
   (lambda () #f)))

(define (make-complex-io-string-source string)
  (let ((index 0)
        (length (string-length string)))
    (make-complex-io-source-vector
     (lambda ()
       (if (< index length)
           (let ((ch (string-ref string index)))
             (set! index (+ index 1))
             ch)
           #f))
     (lambda ()
       (when (> index 0)
         (set! index (- index 1))))
     (lambda () index))))

(define (complex-io-skip-whitespace src)
  (let loop ()
    (let ((ch (complex-io-source-read src)))
      (cond ((not ch) #f)
            ((char-whitespace? ch) (loop))
            (else (complex-io-source-unread src) #t)))))

(define (complex-io-delimiter? ch)
  (or (char-whitespace? ch)
      (char=? ch #\,)
      (char=? ch #\()
      (char=? ch #\))))

(define (complex-io-read-token src)
  (let loop ((chars '()))
    (let ((ch (complex-io-source-read src)))
      (cond
        ((not ch)
         (if (null? chars) #f (list->string (reverse chars))))
        ((complex-io-delimiter? ch)
         (complex-io-source-unread src)
         (if (null? chars) "" (list->string (reverse chars))))
        (else (loop (cons ch chars)))))))

(define (complex-io-parse-real token)
  (and (string? token)
       (> (string-length token) 0)
       (let* ((len (string-length token))
              (normalized
               (if (char=? (string-ref token (- len 1)) #\.)
                   (string-append token "0")
                   token))
              (value (string->number normalized)))
         (and (real? value) value))))

(define (complex-io-parse-complex src)
  (complex-io-skip-whitespace src)
  (let* ((first-char (complex-io-source-read src))
         (parenthesized? (and first-char (char=? first-char #\()))
         (_ (cond ((not first-char) (complex-io-data-error!))
                  (parenthesized? #f)
                  (else (complex-io-source-unread src)))))
    (when parenthesized?
      (complex-io-skip-whitespace src))
    (let* ((tok1 (complex-io-read-token src))
           (re (complex-io-parse-real tok1)))
      (when (not re) (complex-io-data-error!))
      (complex-io-skip-whitespace src)
      (let ((separator (complex-io-source-read src)))
        (cond ((not separator) (complex-io-data-error!))
              ((char=? separator #\,) #f)
              (else (complex-io-source-unread src))))
      (complex-io-skip-whitespace src)
      (let* ((tok2 (complex-io-read-token src))
             (im (complex-io-parse-real tok2)))
        (when (not im) (complex-io-data-error!))
        (let ((token-end (complex-io-source-position src)))
          (if parenthesized?
              (begin
                (complex-io-skip-whitespace src)
                (let ((close (complex-io-source-read src)))
                  (if (and close (char=? close #\)))
                      (list re im (complex-io-source-position src))
                      (begin
                        (when close (complex-io-source-unread src))
                        (complex-io-data-error!)))))
              (list re im token-end)))))))

(define (complex-io-put-image re im fore aft exp)
  (string-append "("
                 (render-floating-image re fore aft exp)
                 ","
                 (render-floating-image im fore aft exp)
                 ")"))

(define (execute-complex-io-put proc args env)
  (let* ((data (builtin-data proc))
         (frame (list-ref data 2))
         (entries (evaluate-raw-args args env))
         (named-file (find-raw-entry entries 'file))
         (named-to (find-raw-entry entries 'to))
         (named-item (find-raw-entry entries 'item))
         (pos0 (find-raw-entry entries 0))
         (pos1 (find-raw-entry entries 1))
         (mode (cond (named-file 'file)
                     (named-to 'to)
                     ((and pos0 (text-file? (cdr pos0))) 'file)
                     ((and pos0 (string? (cdr pos0))) 'to)
                     (else 'default-file)))
         (item-entry (or named-item
                         (if (eq? mode 'default-file) pos0 pos1)))
         (target (cond ((eq? mode 'to) (cdr (or named-to pos0)))
                       ((eq? mode 'file)
                        (and (or named-file
                                 (and pos0 (text-file? (cdr pos0)) pos0))
                             (cdr (or named-file
                                      (and pos0 (text-file? (cdr pos0)) pos0)))))
                       (else #f))))
    (when (not item-entry)
      (ada-internal-error "Complex_IO.Put needs an Item"))
    (let* ((item (cdr item-entry))
           (_ (when (not (complex-value? item))
                (ada-internal-error "Complex_IO.Put needs a Complex item")))
           (re (complex-re item))
           (im (complex-im item))
           (param-base (cond ((eq? mode 'to) 2)
                             ((eq? mode 'file) 2)
                             (else 1)))
           (aft (numeric-param entries 'aft param-base
                               (io-frame-default frame 'default_aft 5)))
           (exp (numeric-param entries 'exp (+ param-base 1)
                               (io-frame-default frame 'default_exp 3))))
      (if (eq? mode 'to)
          (let* ((base (complex-io-put-image re im 1 aft exp))
                 (target-length (string-length target))
                 (padding (max 0 (- target-length (string-length base)))))
            (if (> (string-length base) target-length)
                (raise (list 'ada-exception *layout-error*
                             "Complex_IO.Put target string is too short")))
            (let ((image
                   (string-append
                    "("
                    (render-floating-image re 1 aft exp)
                    ","
                    (make-string padding #\space)
                    (render-floating-image im 1 aft exp)
                    ")")))
              (write-put-target! target image)))
          (let* ((fore (numeric-param entries 'fore param-base
                                      (io-frame-default frame 'default_fore 2)))
                 (image (complex-io-put-image re im fore aft exp)))
            (write-put-target! target image))))))

(define (stc-object-argument args)
  (when (not (= (length args) 1))
    (ada-internal-error "Suspension_Object operation needs one argument"))
  (assoc-value-expr (car args)))

(define (execute-stc-set-true args env)
  (let* ((obj (eval-expr (stc-object-argument args) env))
         (waiting-location (record-field-location obj 'waiting))
         (waiting (location-get waiting-location)))
    (if (and waiting (task-value? waiting))
        (begin
          (location-set! waiting-location #f)
          (resume-task-now! waiting))
        (location-set! (record-field-location obj 'state) #t))
    #f))

(define (execute-stc-set-false args env)
  (let ((obj (eval-expr (stc-object-argument args) env)))
    (location-set! (record-field-location obj 'state) #f)
    #f))

(define (stc-mark-task-waiting! task)
  (state-set-task-waits! (cons (cons task '(stc)) *task-waits*)))
(define (stc-clear-task-wait! task)
  (state-set-task-waits!
   (let loop ((entries *task-waits*) (acc '()))
     (cond ((null? entries) (reverse acc))
           ((eq? (caar entries) task) (loop (cdr entries) acc))
           (else (loop (cdr entries) (cons (car entries) acc)))))))

(define (execute-stc-suspend args env)
  (let* ((obj (eval-expr (stc-object-argument args) env))
         (state-location (record-field-location obj 'state))
         (waiting-location (record-field-location obj 'waiting)))
    (cond
      ((location-get state-location)
       (location-set! state-location #f)
       #f)
      ((location-get waiting-location)
       (raise-program-error!
        "Suspend_Until_True already has a waiting task"))
      ((not *current-task*)
       (raise-program-error!
        "Suspend_Until_True would block the environment task"))
      (else
       (location-set! waiting-location *current-task*)
       (stc-mark-task-waiting! *current-task*)
       (yield-current-task! #t)
       (stc-clear-task-wait! *current-task*)
       (location-set! waiting-location #f)
       (location-set! state-location #f)
       #f))))

(define (calendar-split-named-arg-expr args name)
  (let loop ((as args))
    (cond ((null? as) #f)
          ((and (eq? (caar as) 'named)
                (eq? (cadr (car as)) name))
           (assoc-value-expr (car as)))
          (else (loop (cdr as))))))

(define (calendar-split-positional-count args)
  (let loop ((as args) (n 0))
    (if (null? as)
        n
        (loop (cdr as) (if (eq? (caar as) 'pos) (+ n 1) n)))))

(define (calendar-split-positional-boolean-target? args position env)
  (let ((entry (list-ref args position)))
    (and entry
         (eq? (car entry) 'pos)
         (let ((location
                (guard (e (#t #f))
                  (eval-lvalue (cadr entry) env))))
           (and location
                (let ((type (location-type location)))
                  (and (pair? type)
                       (eq? (type-name type) 'boolean))))))))

(define (calendar-split-set-out! args name position value env)
  (let ((expr (assoc-arg-expr args name position)))
    (when expr
      (location-set! (eval-lvalue expr env) value))))

(define (execute-calendar-split proc args env)
  (let* ((variant (cadr (builtin-data proc)))
         (default-tz
          (lambda (expr)
            (if expr
                (let ((value (eval-expr expr env)))
                  (if (number? value) value 0))
                0))))
    (cond
      ((eq? variant 'calendar)
       (let* ((date-expr (assoc-arg-expr args 'date 0))
              (date (eval-expr date-expr env))
              (values (calendar-split-time-values date 0))
              (year (list-ref values 0))
              (month (list-ref values 1))
              (day (list-ref values 2))
              (seconds (list-ref values 7)))
         (calendar-split-set-out! args 'year 1 year env)
         (calendar-split-set-out! args 'month 2 month env)
         (calendar-split-set-out! args 'day 3 day env)
         (calendar-split-set-out! args 'seconds 4 seconds env)))
      ((eq? variant 'formatting-seconds)
       (let* ((seconds-expr (assoc-arg-expr args 'seconds 0))
              (seconds (eval-expr seconds-expr env))
              (values (calendar-split-day-duration-values seconds)))
         (calendar-split-set-out! args 'hour 1 (list-ref values 0) env)
         (calendar-split-set-out! args 'minute 2 (list-ref values 1) env)
         (calendar-split-set-out! args 'second 3 (list-ref values 2) env)
         (calendar-split-set-out! args 'sub_second 4 (list-ref values 3) env)))
      ((eq? variant 'formatting)
       (let* ((positional-count (calendar-split-positional-count args))
              (named-seconds (calendar-split-named-arg-expr args 'seconds))
              (named-dateish
               (or (calendar-split-named-arg-expr args 'date)
                   (calendar-split-named-arg-expr args 'year)
                   (calendar-split-named-arg-expr args 'month)
                   (calendar-split-named-arg-expr args 'day)))
              (named-hms
               (or (calendar-split-named-arg-expr args 'hour)
                   (calendar-split-named-arg-expr args 'minute)
                   (calendar-split-named-arg-expr args 'second)
                   (calendar-split-named-arg-expr args 'sub_second)))
              (first-assoc (and (pair? args) (car args)))
              (first-expr (and first-assoc (assoc-value-expr first-assoc)))
              (first-type
               (and first-expr
                    (guard (e (#t #f))
                      (infer-expression-type first-expr env))))
              (duration-form?
               (cond
                 (named-dateish #f)
                 (named-seconds #t)
                 ((and (pair? first-type)
                       (eq? (type-name first-type) 'ada.calendar.time))
                  #f)
                 ((and (pair? first-type)
                       (or (eq? (type-name first-type) 'duration)
                           (eq? (type-name first-type)
                                'ada.calendar.day_duration)))
                  #t)
                 ((and first-expr
                       (eq? (caar args) 'pos))
                  (let ((value (guard (e (#t #f))
                                 (eval-expr first-expr env))))
                    (and (number? value) (< value 100000.0))))
                 (else #f)))
              (day-seconds-form?
               (or named-seconds
                   (and (not named-hms) (<= positional-count 7))))
              (date-expr (assoc-arg-expr args 'date 0))
              (date (and (not duration-form?)
                         (eval-expr date-expr env))))
         (cond
           (duration-form?
            (let* ((seconds-expr (assoc-arg-expr args 'seconds 0))
                   (seconds (eval-expr seconds-expr env))
                   (values (calendar-split-day-duration-values seconds)))
              (calendar-split-set-out! args 'hour 1 (list-ref values 0) env)
              (calendar-split-set-out! args 'minute 2 (list-ref values 1) env)
              (calendar-split-set-out! args 'second 3 (list-ref values 2) env)
              (calendar-split-set-out!
               args 'sub_second 4 (list-ref values 3) env)))
           (day-seconds-form?
            (let* ((tz-expr (assoc-arg-expr args 'time_zone 6))
                   (tz (default-tz tz-expr))
                   (values (calendar-split-time-values date tz))
                   (year (list-ref values 0))
                   (month (list-ref values 1))
                   (day (list-ref values 2))
                   (seconds (list-ref values 7)))
              (calendar-split-set-out! args 'year 1 year env)
              (calendar-split-set-out! args 'month 2 month env)
              (calendar-split-set-out! args 'day 3 day env)
              (calendar-split-set-out! args 'seconds 4 seconds env)
              (calendar-split-set-out! args 'leap_second 5 #f env)))
           (else
            (let* ((named-leap
                    (calendar-split-named-arg-expr args 'leap_second))
                   (has-leap?
                    (or named-leap
                        (>= positional-count 10)
                        (and (= positional-count 9)
                             (calendar-split-positional-boolean-target?
                              args 8 env))))
                   (tz-position (if has-leap? 9 8))
                   (tz-expr (assoc-arg-expr args 'time_zone tz-position))
                   (tz (default-tz tz-expr))
                   (values (calendar-split-time-values date tz)))
              (calendar-split-set-out! args 'year 1 (list-ref values 0) env)
              (calendar-split-set-out! args 'month 2 (list-ref values 1) env)
              (calendar-split-set-out! args 'day 3 (list-ref values 2) env)
              (calendar-split-set-out! args 'hour 4 (list-ref values 3) env)
              (calendar-split-set-out! args 'minute 5 (list-ref values 4) env)
              (calendar-split-set-out! args 'second 6 (list-ref values 5) env)
              (calendar-split-set-out!
               args 'sub_second 7 (list-ref values 6) env)
              (when has-leap?
                (calendar-split-set-out!
                 args 'leap_second 8 #f env)))))))
      ((eq? variant 'arithmetic-difference)
       (let* ((left-expr (assoc-arg-expr args 'left 0))
              (right-expr (assoc-arg-expr args 'right 1))
              (left (eval-expr left-expr env))
              (right (eval-expr right-expr env))
              (values (calendar-arithmetic-difference-values left right)))
         (calendar-split-set-out! args 'days 2 (list-ref values 0) env)
         (calendar-split-set-out! args 'seconds 3 (list-ref values 1) env)
         (calendar-split-set-out!
          args 'leap_seconds 4 (list-ref values 2) env))))
    #f))

(define (execute-real-time-split args env)
  (let* ((time-expr (assoc-arg-expr args 't 0))
         (sc-expr (assoc-arg-expr args 'sc 1))
         (ts-expr (assoc-arg-expr args 'ts 2))
         (time (eval-expr time-expr env))
         (unit 1000000000)
         (q (quotient time unit))
         (r (remainder time unit))
         (sc (if (< r 0) (- q 1) q))
         (ts (if (< r 0) (+ r unit) r)))
    (location-set! (eval-lvalue sc-expr env) sc)
    (location-set! (eval-lvalue ts-expr env) ts)
    #f))

(define (execute-environment-variables-iterate args env)
  (when (not (= (length args) 1))
    (ada-internal-error "Environment_Variables.Iterate needs one Process"))
  (let* ((value (eval-expr (assoc-value-expr (car args)) env))
         (proc (cond ((access-value? value)
                      (when (null-access? value)
                        (raise-constraint!
                         "Environment_Variables.Iterate has null Process"))
                      (location-get (access-value-cell value)))
                     ((or (procedure-value? value) (builtin? value)) value)
                     (else
                      (ada-internal-error
                       "Environment_Variables.Iterate needs a procedure")))))
    (for-each
     (lambda (entry)
       (call-procedure-with-values proc (list (car entry) (cdr entry)) env))
     (environment-variables-list))
    #f))

(define (execute-complex-io-get proc args env)
  (let* ((data (builtin-data proc))
         (complex-type (cadr data))
         (raw-first (and (pair? args)
                         (assoc-value-expr (car args))))
         (first-value (and raw-first (eval-expr raw-first env)))
         (explicit-file? (and first-value (text-file? first-value)))
         (explicit-source? (and first-value (string? first-value)))
         (item-expr (assoc-arg-expr
                     args 'item
                     (cond ((or explicit-file? explicit-source?) 1)
                           (else 0))))
         (item-location (eval-lvalue item-expr env))
         (last-expr (if explicit-source?
                        (assoc-arg-expr args 'last 2)
                        #f))
         (source
          (cond
            (explicit-source?
             (make-complex-io-string-source first-value))
            (explicit-file?
             (make-complex-io-file-source first-value))
            (else
             (make-complex-io-file-source *current-input-file*))))
         (parsed (complex-io-parse-complex source))
         (re (car parsed))
         (im (cadr parsed))
         (end-position (caddr parsed)))
    (location-set! item-location
                   (make-complex-value complex-type re im))
    (when last-expr
      (let ((lower (string-lower-bound first-value))
            (last-location (eval-lvalue last-expr env)))
        (location-set!
         last-location
         (+ lower (- end-position 1)))))
    #f))

(define (install-generic-complex-io-package! name frame env package-name)
  (let* ((resolved (or (expand-package-alias package-name) package-name))
         (source-frame (find-package-frame resolved))
         (complex-type (and source-frame
                            (frame-lookup-type source-frame 'complex)))
         (integer-type (lookup-type 'integer env)))
    (when (not complex-type)
      (ada-internal-error "Complex_IO needs a Complex_Types instance"))
    (let* ((real-type (complex-type-real-type complex-type))
           (digits (or (scalar-digits real-type) 6)))
      (define-object! 'default_fore
                      (make-cell integer-type #t 2) (list frame))
      (define-object! 'default_aft
                      (make-cell integer-type #t (max 0 (- digits 1)))
                      (list frame))
      (define-object! 'default_exp
                      (make-cell integer-type #t 3) (list frame)))
    (define-proc!
     'put
     (builtin "complex_io.put"
              (lambda (args) #f)
              (list 'complex-io complex-type frame))
     (list frame))
    (define-proc!
     'get
     (builtin "complex_io.get"
              (lambda (args) #f)
              (list 'complex-io complex-type frame))
     (list frame))
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (install-extra-modular-packages! env)
  (let ((se-frame (make-frame))
        (stream-frame (make-frame))
        (containers-frame (make-frame)))
    (let ((se-type
           (make-scalar-type 'system.storage_elements.storage_element
                             'integer 0 255)))
      (define-type! 'storage_element se-type (list se-frame))
      (state-set-modular-types! (cons (cons 'system.storage_elements.storage_element 256)
                  *modular-types*))
      (register-package-frame! 'system.storage_elements se-frame)
      (mirror-package! 'system.storage_elements se-frame env))
    (let ((stream-type
           (make-scalar-type 'ada.streams.stream_element 'integer 0 255)))
      (define-type! 'stream_element stream-type (list stream-frame))
      (state-set-modular-types! (cons (cons 'ada.streams.stream_element 256)
                  *modular-types*))
      (register-package-frame! 'ada.streams stream-frame)
      (mirror-package! 'ada.streams stream-frame env))
    (let ((count-type
           (make-scalar-type 'ada.containers.count_type 'integer
                             0 4294967295))
          (hash-type
           (make-scalar-type 'ada.containers.hash_type 'integer
                             0 4294967295)))
      (define-type! 'count_type count-type (list containers-frame))
      (define-type! 'hash_type hash-type (list containers-frame))
      (state-set-modular-types! (cons (cons 'ada.containers.hash_type 4294967296)
                  *modular-types*))
      (register-package-frame! 'ada.containers containers-frame)
      (mirror-package! 'ada.containers containers-frame env))))

(define (install-wide-text-io-package! env)
  (let* ((text-frame (find-package-frame 'ada.text_io))
         (frame (make-frame)))
    (let loop ((namespace 0))
      (when (< namespace 3)
        (for-each
         (lambda (entry)
           (define-in-frame! frame namespace (car entry) (cdr entry)))
         (reverse (frame-slot text-frame namespace)))
        (loop (+ namespace 1))))
    (define-proc!
     'get
     (builtin "wide_text_io.get" (lambda (args) #f))
     (list frame))
    (register-package-frame! 'ada.wide_text_io frame)
    (mirror-package! 'ada.wide_text_io frame env)))

))
