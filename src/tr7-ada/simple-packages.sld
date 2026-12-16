;;; Lightweight predefined packages: Calendar, Real_Time,
;;; Synchronous_Task_Control, Dynamic_Priorities, Exceptions, Directories,
;;; Assertions, Command_Line, Environment_Variables, Task_Identification, Tags.
(define-library (tr7-ada simple-packages)
  (export install-calendar-package! install-calendar-formatting-package! install-calendar-time-zones-package! install-calendar-arithmetic-package! calendar-split-time-values calendar-split-day-duration-values calendar-arithmetic-difference-values install-real-time-package! install-synchronous-task-control-package! install-dynamic-priorities-package! install-exceptions-package! install-directories-package!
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
(define *calendar-time-error* #f)

(define (calendar-number value)
  (cond ((exact-rational? value) (exact-rational->flonum value))
        ((number-value? value) (inexact value))
        (else value)))

(define (calendar-int value where)
  (cond ((exact-integer-value? value) value)
        ((or (number-value? value) (exact-rational? value))
         (exact (round (calendar-number value))))
        (else
         (raise-constraint! (string-append where " requires an integer")))))

(define (calendar-leap-year? year)
  (and (or (= (modulo year 4) 0) (= (modulo year 400) 0))
       (not (= (modulo year 100) 0))))

(define (calendar-days-in-month year month)
  (case month
    ((1 3 5 7 8 10 12) 31)
    ((4 6 9 11) 30)
    ((2) (if (calendar-leap-year? year) 29 28))
    (else 0)))

(define (calendar-valid-date? year month day)
  (and (>= year 1901) (<= year 2399)
       (>= month 1) (<= month 12)
       (>= day 1) (<= day (calendar-days-in-month year month))))

;; Days since 1970-01-01 (Howard Hinnant's civil calendar algorithm).
(define (calendar-days-from-civil year month day)
  (let* ((y (if (<= month 2) (- year 1) year))
         (era (quotient (if (>= y 0) y (- y 399)) 400))
         (yoe (- y (* era 400)))
         (mop (if (> month 2) (- month 3) (+ month 9)))
         (doy (+ (quotient (+ (* 153 mop) 2) 5) day -1))
         (doe (+ (* yoe 365) (quotient yoe 4)
                 (- (quotient yoe 100)) doy)))
    (+ (* era 146097) doe -719468)))

(define (calendar-civil-from-days z)
  (let* ((z (+ z 719468))
         (era (quotient (if (>= z 0) z (- z 146096)) 146097))
         (doe (- z (* era 146097)))
         (yoe (quotient
               (+ (- doe (quotient doe 1460))
                  (quotient doe 36524)
                  (- (quotient doe 146096)))
               365))
         (y (+ yoe (* era 400)))
         (doy (- doe (+ (* 365 yoe) (quotient yoe 4)
                        (- (quotient yoe 100)))))
         (mp (quotient (+ (* 5 doy) 2) 153))
         (day (+ (- doy (quotient (+ (* 153 mp) 2) 5)) 1))
         (month (if (< mp 10) (+ mp 3) (- mp 9)))
         (year (if (<= month 2) (+ y 1) y)))
    (list year month day)))

(define (calendar-epoch-days)
  (calendar-days-from-civil 1 1 1))

;; A Calendar.Time value is stored as a floating-point count of days since
;; 0001-01-01 plus a fraction of a day.  The epoch keeps Time values above
;; 100000, preserving the existing Time/Time-Duration '-' distinction.
(define (calendar-encode year month day seconds)
  (let* ((y (calendar-int year "time year"))
         (m (calendar-int month "time month"))
         (d (calendar-int day "time day"))
         (secs (calendar-number seconds))
         (carry (exact (floor (/ secs 86400.0))))
         (rem (- secs (* carry 86400.0)))
         (days (+ (- (calendar-days-from-civil y m d)
                     (calendar-epoch-days))
                  carry)))
    (+ (inexact days) (/ rem 86400.0))))

(define (calendar-decode-value value)
  (let* ((v (calendar-number value))
         (whole (exact (floor v)))
         (frac (- v whole))
         (secs (* frac 86400.0))
         (civil (calendar-civil-from-days
                  (+ whole (calendar-epoch-days)))))
    (list (car civil) (cadr civil) (caddr civil) secs)))

(define (calendar-raise-time-error! message)
  (raise (list 'ada-exception
               (or *calendar-time-error*
                   (predefined-exception 'time_error))
               message)))

(define (calendar-entry entries name position)
  (or (assq name entries) (assq position entries)))

(define (calendar-named entries name position default)
  (let ((entry (calendar-entry entries name position)))
    (if entry (cdr entry) default)))

(define (calendar-time-of-named entries types env expected)
  (let ((year (calendar-named entries 'year 0 #f))
        (month (calendar-named entries 'month 1 #f))
        (day (calendar-named entries 'day 2 #f))
        (seconds (calendar-named entries 'seconds 3 0.0)))
    (when (or (not year) (not month) (not day))
      (ada-internal-error "Time_Of needs Year, Month and Day"))
    (let* ((y (calendar-int year "Time_Of Year"))
           (m (calendar-int month "Time_Of Month"))
           (d (calendar-int day "Time_Of Day"))
           (secs (calendar-number seconds)))
      (unless (calendar-valid-date? y m d)
        (calendar-raise-time-error! "Time_Of: invalid date"))
      (when (or (not (number? secs)) (< secs 0.0) (> secs 86400.0))
        (calendar-raise-time-error! "Time_Of: Seconds out of range"))
      (calendar-encode y m d secs))))

(define (install-calendar-package! env)
  (let ((frame (make-frame))
        (time-type (make-scalar-type 'ada.calendar.time 'float #f #f))
        (year-type (make-scalar-type 'ada.calendar.year_number
                                     'integer 1901 2399))
        (month-type (make-scalar-type 'ada.calendar.month_number
                                      'integer 1 12))
        (day-type (make-scalar-type 'ada.calendar.day_number
                                    'integer 1 31))
        (duration-type (make-scalar-type 'ada.calendar.day_duration
                                         'float 0.0 86400.0))
        (time-error (make-exception-object 'ada.calendar.time_error)))
    (set! *calendar-time-error* time-error)
    (define-type! 'time time-type (list frame))
    (define-type! 'year_number year-type (list frame))
    (define-type! 'month_number month-type (list frame))
    (define-type! 'day_number day-type (list frame))
    (define-type! 'day_duration duration-type (list frame))
    (define-object! 'time_error (make-cell #f #f time-error) (list frame))
    (define-proc!
     'time_of
     (builtin "ada.calendar.time_of"
              calendar-time-of-named
              '(named))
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
                (car (calendar-decode-value (car args)))))
     (list frame))
    (define-proc!
     'month
     (builtin "ada.calendar.month"
              (lambda (args)
                (cadr (calendar-decode-value (car args)))))
     (list frame))
    (define-proc!
     'day
     (builtin "ada.calendar.day"
              (lambda (args)
                (caddr (calendar-decode-value (car args)))))
     (list frame))
    (define-proc!
     'seconds
     (builtin "ada.calendar.seconds"
              (lambda (args)
                (cadddr (calendar-decode-value (car args)))))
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
    (define-proc!
     'split
     (builtin "ada.calendar.split"
              (lambda args #f) '(calendar-split calendar))
     (list frame))
    (register-package-frame! 'ada.calendar frame)
    (mirror-package! 'ada.calendar frame env)))

(define (calendar-pad-number n width)
  (let* ((text (number->string (abs (exact (round n)))))
         (len (string-length text)))
    (if (< len width)
        (string-append (make-string (- width len) #\0) text)
        text)))

(define (calendar-seconds-parts secs)
  (let ((hundredths (exact
                     (floor (+ (* secs 100.0) 0.01)))))
    (let* ((hour (quotient hundredths 360000))
           (rem (modulo hundredths 360000))
           (minute (quotient rem 6000))
           (rem2 (modulo rem 6000))
           (second (quotient rem2 100))
           (fraction (modulo rem2 100)))
      (list hour minute second fraction))))

(define (calendar-digit? ch)
  (and (char>=? ch #\0) (char<=? ch #\9)))

(define (calendar-parse-digits text start end)
  (let loop ((i start) (n 0))
    (if (= i end)
        n
        (let ((ch (string-ref text i)))
          (if (and (>= i 0) (< i (string-length text))
                   (calendar-digit? ch))
              (loop (+ i 1) (+ (* n 10) (- (char->integer ch) 48)))
              #f)))))

(define (calendar-parse-fraction text start end)
  (let ((n (calendar-parse-digits text start end)))
    (if (not n)
        #f
        (/ (inexact n) (inexact (expt 10 (- end start)))))))

(define (calendar-split-fields secs)
  (let* ((rounded (/ (round (* (calendar-number secs) 1000000.0))
                     1000000.0))
         (whole (exact (floor rounded)))
         (sub (- rounded whole))
         (hour (quotient whole 3600))
         (rem (modulo whole 3600))
         (minute (quotient rem 60))
         (second (modulo rem 60)))
    (list hour minute second sub)))

(define (calendar-split-day-duration-values seconds)
  (let ((secs (calendar-number seconds)))
    (when (or (not (number? secs)) (< secs 0.0) (> secs 86400.0))
      (raise-constraint! "Split: Seconds out of range"))
    (let* ((fields (calendar-split-fields secs))
           (hour (car fields)))
      (when (> hour 23)
        (calendar-raise-time-error! "Split: Hour out of range"))
      fields)))

(define (calendar-split-time-values date tz)
  (let* ((value (+ (calendar-number date) (/ (* tz 60.0) 86400.0)))
         (parts (calendar-decode-value value))
         (year (car parts))
         (month (cadr parts))
         (day (caddr parts))
         (secs (cadddr parts))
         (fields (calendar-split-fields secs)))
    (when (or (> (car fields) 23) (>= secs 86400.0))
      (calendar-raise-time-error! "Split: time out of range"))
    (list year month day
          (car fields) (cadr fields) (caddr fields) (cadddr fields)
          secs)))

(define (calendar-arithmetic-difference-values left right)
  (let* ((raw (* (- (calendar-number left) (calendar-number right))
                 86400.0))
         (negative? (< raw 0.0))
         (microseconds (exact (round (* (abs raw) 1000000.0))))
         (day-us 86400000000)
         (days (quotient microseconds day-us))
         (rem-us (remainder microseconds day-us))
         (secs (/ (inexact rem-us) 1000000.0)))
    (list (if negative? (- days) days)
          (cond ((= secs 0.0) 0.0)
                (negative? (- secs))
                (else secs))
          0)))

(define (formatting-time-image entries)
  (let* ((date (calendar-named entries 'date 0 #f))
         (include (calendar-named entries 'include_time_fraction 1 #f))
         (tz (calendar-int (calendar-named entries 'time_zone 2 0)
                           "Time_Zone"))
         (value (+ (calendar-number date) (/ (* tz 60.0) 86400.0)))
         (parts (calendar-decode-value value))
         (year (car parts))
         (month (cadr parts))
         (day (caddr parts))
         (secs (cadddr parts))
         (tp (calendar-seconds-parts secs))
         (hour (car tp))
         (minute (cadr tp))
         (second (caddr tp))
         (fraction (cadddr tp)))
    (string-append
     (calendar-pad-number year 4) "-"
     (calendar-pad-number month 2) "-"
     (calendar-pad-number day 2) " "
     (calendar-pad-number hour 2) ":"
     (calendar-pad-number minute 2) ":"
     (calendar-pad-number second 2)
     (if include
         (string-append "." (calendar-pad-number fraction 2))
         ""))))

(define (formatting-duration-image entries)
  (let* ((elapsed (calendar-number (calendar-named entries 'elapsed_time 0 #f)))
         (include (calendar-named entries 'include_time_fraction 1 #f))
         (negative? (< elapsed 0.0))
         (mag (abs elapsed)))
    (when (>= mag 360000.0)
      (calendar-raise-time-error! "Duration Image: at least 100 hours"))
    (let ((hundredths (exact
                       (floor (+ (* mag 100.0) 0.01)))))
      (when (>= hundredths 36000000)
        (calendar-raise-time-error! "Duration Image: at least 100 hours"))
      (let* ((hour (quotient hundredths 360000))
             (rem (modulo hundredths 360000))
             (minute (quotient rem 6000))
             (rem2 (modulo rem 6000))
             (second (quotient rem2 100))
             (fraction (modulo rem2 100)))
        (string-append
         (if negative? "-" "")
         (calendar-pad-number hour 2) ":"
         (calendar-pad-number minute 2) ":"
         (calendar-pad-number second 2)
         (if include
             (string-append "." (calendar-pad-number fraction 2))
             ""))))))

(define (formatting-image entries types env expected)
  (let* ((date (calendar-named entries 'date 0 #f))
         (type-entry (or (assq 'date types) (assq 0 types)))
         (arg-type (and type-entry (cdr type-entry))))
    (cond
      ((and (pair? arg-type)
            (eq? (type-name arg-type) 'ada.calendar.time))
       (formatting-time-image entries))
      ((and (pair? arg-type)
            (eq? (type-name arg-type) 'duration))
       (formatting-duration-image entries))
      (else
       (let ((value (calendar-number date)))
         (if (and (number? value) (>= value 100000.0))
             (formatting-time-image entries)
             (formatting-duration-image entries)))))))

(define (formatting-local-image entries types env expected)
  (let* ((date (calendar-named entries 'date 0 #f))
         (include (calendar-named entries 'include_time_fraction 1 #f))
         (local-entries
          (list (cons 'date date)
                (cons 'include_time_fraction include)
                (cons 'time_zone 0))))
    (formatting-time-image local-entries)))

(define (formatting-parse-time text tz)
  (unless (string? text)
    (raise-constraint! "Value: Time argument is not a string"))
  (let ((len (string-length text)))
    (when (or (< len 19)
              (not (char=? (string-ref text 4) #\-))
              (not (char=? (string-ref text 7) #\-))
              (not (char=? (string-ref text 10) #\space))
              (not (char=? (string-ref text 13) #\:))
              (not (char=? (string-ref text 16) #\:)))
      (raise-constraint! "Value: invalid Time image"))
    (let ((year (calendar-parse-digits text 0 4))
          (month (calendar-parse-digits text 5 7))
          (day (calendar-parse-digits text 8 10))
          (hour (calendar-parse-digits text 11 13))
          (minute (calendar-parse-digits text 14 16))
          (second (calendar-parse-digits text 17 19)))
      (when (or (not year) (not month) (not day) (not hour)
                (not minute) (not second)
                (not (calendar-valid-date? year month day))
                (< hour 0) (> hour 23)
                (< minute 0) (> minute 59)
                (< second 0) (> second 59))
        (raise-constraint! "Value: Time image out of range"))
      (let ((sub
             (cond
               ((= len 19) 0.0)
               ((and (> len 19) (char=? (string-ref text 19) #\.)
                     (> len 20))
                (let ((fraction (calendar-parse-fraction text 20 len)))
                  (if fraction
                      fraction
                      (raise-constraint! "Value: invalid Time fraction"))))
               (else (raise-constraint! "Value: invalid Time image")))))
        (when (>= sub 1.0)
          (raise-constraint! "Value: Time fraction out of range"))
        (let* ((seconds (+ (* hour 3600.0) (* minute 60.0) second sub))
               (utc-seconds (- seconds (* tz 60.0))))
          (calendar-encode year month day utc-seconds))))))

(define (formatting-parse-duration text)
  (unless (string? text)
    (raise-constraint! "Value: Duration argument is not a string"))
  (let* ((len (string-length text))
         (negative? (and (> len 0) (char=? (string-ref text 0) #\-)))
         (start (if negative? 1 0))
         (body-len (- len start)))
    (when (< body-len 8)
      (raise-constraint! "Value: invalid Duration image"))
    (unless (and (char=? (string-ref text (+ start 2)) #\:)
                 (char=? (string-ref text (+ start 5)) #\:))
      (raise-constraint! "Value: invalid Duration image"))
    (let ((hour (calendar-parse-digits text start (+ start 2)))
          (minute (calendar-parse-digits text (+ start 3) (+ start 5)))
          (second (calendar-parse-digits text (+ start 6) (+ start 8))))
      (when (or (not hour) (not minute) (not second)
                (< hour 0) (> hour 99)
                (< minute 0) (> minute 59)
                (< second 0) (> second 59))
        (raise-constraint! "Value: Duration image out of range"))
      (let ((fraction
             (cond
               ((= body-len 8) 0.0)
               ((and (> body-len 8)
                     (char=? (string-ref text (+ start 8)) #\.)
                     (> body-len 9))
                (let ((fraction
                       (calendar-parse-fraction text (+ start 9) len)))
                  (if fraction
                      fraction
                      (raise-constraint! "Value: invalid Duration fraction"))))
               (else (raise-constraint! "Value: invalid Duration image")))))
        (when (>= fraction 1.0)
          (raise-constraint! "Value: Duration fraction out of range"))
        (let ((value (+ (* hour 3600.0) (* minute 60.0)
                        second fraction)))
          (if negative? (- value) value))))))

(define (formatting-value entries types env expected)
  (let* ((date (calendar-named entries 'date 0 #f))
         (tz (calendar-int (calendar-named entries 'time_zone 1 0)
                           "Time_Zone"))
         (expected-time?
          (and (pair? expected)
               (eq? (type-name expected) 'ada.calendar.time)))
         (expected-duration?
          (and (pair? expected)
               (eq? (type-name expected) 'duration))))
    (cond
      (expected-time? (formatting-parse-time date tz))
      (expected-duration? (formatting-parse-duration date))
      ((and (string? date)
            (or (and (> (string-length date) 10)
                     (char=? (string-ref date 10) #\space))
                (and (> (string-length date) 4)
                     (char=? (string-ref date 4) #\-))))
       (formatting-parse-time date tz))
      (else (formatting-parse-duration date)))))

(define (formatting-date-parts entries zone?)
  (let* ((date (calendar-named entries 'date 0 #f))
         (tz (if zone?
                 (calendar-int (calendar-named entries 'time_zone 1 0)
                               "Time_Zone")
                 0))
         (value (+ (calendar-number date) (/ (* tz 60.0) 86400.0))))
    (calendar-decode-value value)))

(define (formatting-year entries types env expected)
  (list-ref (formatting-date-parts entries #t) 0))
(define (formatting-month entries types env expected)
  (list-ref (formatting-date-parts entries #t) 1))
(define (formatting-day entries types env expected)
  (list-ref (formatting-date-parts entries #t) 2))
(define (formatting-hour entries types env expected)
  (car (calendar-seconds-parts
        (list-ref (formatting-date-parts entries #t) 3))))
(define (formatting-minute entries types env expected)
  (cadr (calendar-seconds-parts
         (list-ref (formatting-date-parts entries #t) 3))))
(define (formatting-second entries types env expected)
  (caddr (calendar-seconds-parts
          (list-ref (formatting-date-parts entries #f) 3))))
(define (formatting-sub-second entries types env expected)
  (let ((fraction (cadddr (calendar-seconds-parts
                           (list-ref (formatting-date-parts entries #f) 3)))))
    (/ fraction 100.0)))

(define (formatting-seconds-of entries types env expected)
  (let ((hour (calendar-int (calendar-named entries 'hour 0 #f)
                            "Seconds_Of Hour"))
        (minute (calendar-int (calendar-named entries 'minute 1 #f)
                              "Seconds_Of Minute"))
        (second (calendar-int (calendar-named entries 'second 2 0)
                              "Seconds_Of Second"))
        (sub (calendar-number (calendar-named entries 'sub_second 3 0.0))))
    (unless (and (>= hour 0) (<= hour 23)
                 (>= minute 0) (<= minute 59)
                 (>= second 0) (<= second 59)
                 (>= sub 0.0) (<= sub 1.0))
      (raise-constraint! "Seconds_Of argument out of range"))
    (+ (* hour 3600.0) (* minute 60.0) second sub)))

(define (formatting-time-of entries types env expected)
  (let* ((named-hour? (calendar-entry entries 'hour 3))
         (named-minute? (calendar-entry entries 'minute 4))
         (named-second? (calendar-entry entries 'second 5))
         (named-seconds? (calendar-entry entries 'seconds 3))
         (positional-count
          (let loop ((es entries) (n 0))
            (if (null? es) n
                (loop (cdr es)
                      (if (symbol? (car (car es))) n (+ n 1))))))
         (hms? (or named-hour? named-minute? named-second?
                   (and (not named-seconds?) (>= positional-count 6)))))
    (if hms?
        (let* ((year (calendar-named entries 'year 0 #f))
               (month (calendar-named entries 'month 1 #f))
               (day (calendar-named entries 'day 2 #f))
               (hour (calendar-named entries 'hour 3 #f))
               (minute (calendar-named entries 'minute 4 #f))
               (second (calendar-named entries 'second 5 #f))
               (sub (calendar-number
                     (calendar-named entries 'sub_second 6 0.0)))
               (leap (calendar-named entries 'leap_second 7 #f))
               (tz (calendar-int
                    (calendar-named entries 'time_zone 8 0) "Time_Zone")))
          (when (or (not year) (not month) (not day)
                    (not hour) (not minute) (not second))
            (ada-internal-error "Time_Of: missing date or time argument"))
          (let* ((y (calendar-int year "Time_Of Year"))
                 (m (calendar-int month "Time_Of Month"))
                 (d (calendar-int day "Time_Of Day"))
                 (h (calendar-int hour "Time_Of Hour"))
                 (mi (calendar-int minute "Time_Of Minute"))
                 (s (calendar-int second "Time_Of Second")))
            (unless (and (calendar-valid-date? y m d)
                         (>= h 0) (<= h 23)
                         (>= mi 0) (<= mi 59)
                         (>= s 0) (<= s 59)
                         (>= sub 0.0) (<= sub 1.0)
                         (>= tz -1680) (<= tz 1680))
              (calendar-raise-time-error! "Time_Of: invalid date or time"))
            (let ((secs (+ (* h 3600.0) (* mi 60.0) s sub
                           (if leap 1.0 0.0))))
              (calendar-encode y m d (- secs (* tz 60.0))))))
        (let* ((year (calendar-named entries 'year 0 #f))
               (month (calendar-named entries 'month 1 #f))
               (day (calendar-named entries 'day 2 #f))
               (seconds (calendar-number
                         (calendar-named entries 'seconds 3 0.0)))
               (leap (calendar-named entries 'leap_second 4 #f))
               (tz (calendar-int
                    (calendar-named entries 'time_zone 5 0) "Time_Zone")))
          (when (or (not year) (not month) (not day))
            (ada-internal-error "Time_Of: missing date argument"))
          (let* ((y (calendar-int year "Time_Of Year"))
                 (m (calendar-int month "Time_Of Month"))
                 (d (calendar-int day "Time_Of Day")))
            (unless (and (calendar-valid-date? y m d)
                         (>= seconds 0.0) (<= seconds 86400.0)
                         (>= tz -1680) (<= tz 1680))
              (calendar-raise-time-error! "Time_Of: invalid date or time"))
            (let ((secs (+ seconds (if leap 1.0 0.0))))
              (calendar-encode y m d (- secs (* tz 60.0)))))))))

(define (install-calendar-formatting-package! env)
  (let* ((frame (make-frame))
         (day-name-type
          (make-enum-type 'ada.calendar.formatting.day_name
                          '(monday tuesday wednesday thursday
                            friday saturday sunday)))
         (hour-type (make-scalar-type
                     'ada.calendar.formatting.hour_number 'integer 0 23))
         (minute-type (make-scalar-type
                       'ada.calendar.formatting.minute_number 'integer 0 59))
         (second-number-type (make-scalar-type
                              'ada.calendar.formatting.second_number
                              'integer 0 59))
         (second-duration-type
          (make-scalar-type 'ada.calendar.formatting.second_duration
                            'float 0.0 1.0)))
    (define-type! 'day_name day-name-type (list frame))
    (define-type! 'hour_number hour-type (list frame))
    (define-type! 'minute_number minute-type (list frame))
    (define-type! 'second_number second-number-type (list frame))
    (define-type! 'second_duration second-duration-type (list frame))
    (for-each
     (lambda (entry)
       (let* ((name (car entry))
              (index (cdr entry)))
         (define-object! name
                         (make-cell day-name-type #f
                                    (make-enum-value day-name-type index))
                         (list frame))))
     '((monday . 0) (tuesday . 1) (wednesday . 2) (thursday . 3)
       (friday . 4) (saturday . 5) (sunday . 6)))
    (define-proc!
     'day_of_week
     (builtin "ada.calendar.formatting.day_of_week"
              (lambda (entries types env expected)
                (let* ((parts
                        (calendar-decode-value
                         (calendar-number
                          (calendar-named entries 'date 0 #f))))
                       (days (calendar-days-from-civil
                              (car parts) (cadr parts) (caddr parts)))
                       (index (modulo (+ days 3) 7)))
                  (make-enum-value day-name-type index)))
              '(named))
     (list frame))
    (define-proc!
     'image
     (builtin "ada.calendar.formatting.image"
              formatting-image '(named))
     (list frame))
    (define-proc!
     'value
     (builtin "ada.calendar.formatting.value"
              formatting-value '(named))
     (list frame))
    (define-proc!
     'time_of
     (builtin "ada.calendar.formatting.time_of"
              formatting-time-of '(named))
     (list frame))
    (define-proc!
     'year
     (builtin "ada.calendar.formatting.year"
              formatting-year '(named))
     (list frame))
    (define-proc!
     'month
     (builtin "ada.calendar.formatting.month"
              formatting-month '(named))
     (list frame))
    (define-proc!
     'day
     (builtin "ada.calendar.formatting.day"
              formatting-day '(named))
     (list frame))
    (define-proc!
     'hour
     (builtin "ada.calendar.formatting.hour"
              formatting-hour '(named))
     (list frame))
    (define-proc!
     'minute
     (builtin "ada.calendar.formatting.minute"
              formatting-minute '(named))
     (list frame))
    (define-proc!
     'second
     (builtin "ada.calendar.formatting.second"
              formatting-second '(named))
     (list frame))
    (define-proc!
     'sub_second
     (builtin "ada.calendar.formatting.sub_second"
              formatting-sub-second '(named))
     (list frame))
    (define-proc!
     'seconds_of
     (builtin "ada.calendar.formatting.seconds_of"
              formatting-seconds-of '(named))
     (list frame))
    (define-proc!
     'local_image
     (builtin "ada.calendar.formatting.local_image"
              formatting-local-image '(named))
     (list frame))
    (define-proc!
     'split
     (builtin "ada.calendar.formatting.split"
              (lambda args #f) '(calendar-split formatting))
     (list frame))
    (register-package-frame! 'ada.calendar.formatting frame)
    (mirror-package! 'ada.calendar.formatting frame env)))

(define (install-calendar-time-zones-package! env)
  (let* ((frame (make-frame))
         (offset-type
          (make-scalar-type 'ada.calendar.time_zones.time_offset
                            'integer -1680 1680))
         (unknown-zone
          (make-exception-object
           'ada.calendar.time_zones.unknown_zone_error)))
    (define-type! 'time_offset offset-type (list frame))
    (define-object! 'unknown_zone_error
                    (make-cell #f #f unknown-zone) (list frame))
    (define-proc!
     'local_time_offset
     (builtin "ada.calendar.time_zones.local_time_offset"
              (lambda (entries types env expected) 0)
              '(named))
     (list frame))
    (define-proc!
     'utc_time_offset
     (builtin "ada.calendar.time_zones.utc_time_offset"
              (lambda (entries types env expected) 0)
              '(named))
     (list frame))
    (register-package-frame! 'ada.calendar.time_zones frame)
    (mirror-package! 'ada.calendar.time_zones frame env)))

(define (install-calendar-arithmetic-package! env)
  (let* ((frame (make-frame))
         (day-count-type
          (make-scalar-type 'ada.calendar.arithmetic.day_count
                            'integer -182634 182634))
         (leap-count-type
          (make-scalar-type 'ada.calendar.arithmetic.leap_seconds_count
                            'integer -2047 2047)))
    (define-type! 'day_count day-count-type (list frame))
    (define-type! 'leap_seconds_count leap-count-type (list frame))
    (define-proc!
     'difference
     (builtin "ada.calendar.arithmetic.difference"
              (lambda args #f) '(calendar-split arithmetic-difference))
     (list frame))
    (define-proc!
     '+
     (builtin "ada.calendar.arithmetic.+"
              (lambda (args)
                (let ((left (calendar-number (car args)))
                      (right (calendar-number (cadr args))))
                  (cond
                    ((and (>= left 300000.0) (>= right 300000.0))
                     (raise-constraint! "Time + Time is not defined"))
                    ((>= left 300000.0) (+ left right))
                    ((>= right 300000.0) (+ left right))
                    (else
                     (raise-constraint!
                      "Day_Count + Day_Count is not defined"))))))
     (list frame))
    (define-proc!
     '-
     (builtin "ada.calendar.arithmetic.-"
              (lambda (args)
                (let ((left (calendar-number (car args)))
                      (right (calendar-number (cadr args))))
                  (if (and (>= left 300000.0) (>= right 300000.0))
                      (car (calendar-arithmetic-difference-values left right))
                      (- left right)))))
     (list frame))
    (register-package-frame! 'ada.calendar.arithmetic frame)
    (mirror-package! 'ada.calendar.arithmetic frame env)))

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
  ;; Package-local types can share a bare type name with their parent type.
  ;; Never overwrite an inherited parent chain with a self-cycle.
  (unless (eq? name parent-name)
    (set! *tagged-type-parents*
          (cons (cons name parent-name) *tagged-type-parents*))))

(define (tagged-type-parent name)
  (let ((entry (assq name *tagged-type-parents*)))
    (and entry (cdr entry))))

))
