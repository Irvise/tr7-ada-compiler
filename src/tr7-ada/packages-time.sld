;;; Time-related predefined packages: Ada.Calendar family and Ada.Real_Time.
(define-library (tr7-ada packages-time)
  (export install-calendar-package! install-calendar-formatting-package!
          install-calendar-time-zones-package!
          install-calendar-arithmetic-package! calendar-split-time-values
          calendar-split-day-duration-values
          calendar-arithmetic-difference-values install-real-time-package!
          calendar-advance-clock!)
  (import
          (scheme base)
          (scheme char)
          (scheme file)
          (scheme process-context)
          (only (tr7-ada util) ada-internal-error cadddr caddr)
          (only (tr7-ada exact-numbers) exact-rational->flonum exact-rational?
                exact-rational-add exact-rational-sub exact-rational-mul
                exact-rational-div exact-rational-compare exact-rational-floor
                exact-rational-fraction exact-rational-neg exact-rational-abs
                integer->exact-rational parse-exact-real
                exact-rational-zero?)
          (only (tr7-ada values) builtin exact-integer-value? make-cell make-exception-object max-integer min-integer number-value? predefined-exception raise-constraint! type-name)
          (only (tr7-ada state) *simulated-clock* state-set-simulated-clock!)
          (only (tr7-ada types) make-enum-type make-enum-value make-scalar-type)
          (only (tr7-ada env) define-object! define-proc! define-type! make-frame mirror-package! register-package-frame!)
          )
  (begin

(define *calendar-time-error* #f)

(define (calendar-number value)
  (cond ((exact-rational? value) (exact-rational->flonum value))
        ((number-value? value) (inexact value))
        (else value)))

(define calendar-seconds-per-day (integer->exact-rational 86400))
(define calendar-zero-rational (integer->exact-rational 0))

(define (calendar-exact-number value)
  (cond ((exact-rational? value) value)
        ((number? value)
         (let ((n (inexact value)))
           (if (< n 0)
               (exact-rational-neg
                (parse-exact-real (number->string (- n))))
               (parse-exact-real (number->string n)))))
        (else
         (raise-constraint! "calendar value is not numeric"))))

(define (calendar-exact-days value)
  (calendar-exact-number value))

(define (calendar-exact-seconds value)
  (calendar-exact-number value))

(define (calendar-days->seconds-exact days)
  (exact-rational-mul days calendar-seconds-per-day))

(define (calendar-seconds->days-exact seconds)
  (exact-rational-div (calendar-exact-seconds seconds)
                      calendar-seconds-per-day))

(define calendar-duration-limit (integer->exact-rational 1000000000))

(define (calendar-check-duration-difference seconds)
  (when (> (exact-rational-compare
            (exact-rational-abs seconds) calendar-duration-limit) 0)
    (calendar-raise-time-error!
     "Calendar time difference outside Duration range"))
  seconds)

(define (calendar-current-time)
  (let ((value *simulated-clock*))
    (if value
        value
        (let ((initial (calendar-encode 2026 12 14 0.0)))
          (state-set-simulated-clock! initial)
          initial))))

(define (calendar-advance-clock! seconds)
  (let ((delta (calendar-exact-seconds seconds)))
    (when (> (exact-rational-compare delta calendar-zero-rational) 0)
      (state-set-simulated-clock!
       (exact-rational-add (calendar-current-time)
                           (calendar-seconds->days-exact seconds))))))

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

(define (calendar-encode year month day seconds)
  (let* ((y (calendar-int year "time year"))
         (m (calendar-int month "time month"))
         (d (calendar-int day "time day"))
         (secs (calendar-exact-seconds seconds))
         (day-quotient
          (exact-rational-floor
           (exact-rational-div secs calendar-seconds-per-day)))
         (rem (exact-rational-sub
               secs
               (exact-rational-mul
                (integer->exact-rational day-quotient)
                calendar-seconds-per-day)))
         (days (+ (- (calendar-days-from-civil y m d)
                     (calendar-epoch-days))
                  day-quotient)))
    (exact-rational-add
     (integer->exact-rational days)
     (exact-rational-div rem calendar-seconds-per-day))))

(define (calendar-decode-value value)
  (let* ((v (calendar-exact-days value))
         (whole (exact-rational-floor v))
         (frac (exact-rational-fraction v))
         (secs (exact-rational->flonum
                (exact-rational-mul frac calendar-seconds-per-day)))
         (civil (calendar-civil-from-days
                  (+ whole (calendar-epoch-days)))))
    (list (car civil) (cadr civil) (caddr civil) secs)))

(define (calendar-raise-time-error! message)
  (raise (list 'ada-exception
               (or *calendar-time-error*
                   (predefined-exception 'time_error))
               message)))

(define (calendar-entry entries name position)
  (or (assq name entries) (assv position entries)))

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
      (unless (and (>= y 1901) (<= y 2399))
        (raise-constraint! "Time_Of: Year out of range"))
      (unless (and (>= m 1) (<= m 12))
        (raise-constraint! "Time_Of: Month out of range"))
      (unless (and (>= d 1) (<= d 31))
        (raise-constraint! "Time_Of: Day out of range"))
      (unless (and (number? secs) (>= secs 0.0) (<= secs 86400.0))
        (raise-constraint! "Time_Of: Seconds out of range"))
      (unless (calendar-valid-date? y m d)
        (calendar-raise-time-error! "Time_Of: invalid date"))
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
              (lambda (args) (calendar-current-time)))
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
                (let ((a (car args)) (b (cadr args)))
                  (cond
                    ((exact-rational? a)
                     (exact-rational-add
                      a (calendar-seconds->days-exact b)))
                    ((exact-rational? b)
                     (exact-rational-add
                      b (calendar-seconds->days-exact a)))
                    (else
                     (+ (calendar-number a)
                        (/ (calendar-number b) 86400.0)))))))
     (list frame))
    (define-proc!
     '-
     (builtin "ada.calendar.-"
              (lambda (args)
                (let ((a (car args)) (b (cadr args)))
                  (cond
                    ((and (exact-rational? a) (exact-rational? b)
                          (> (abs (calendar-number b)) 100000.0))
                     (calendar-check-duration-difference
                      (calendar-days->seconds-exact
                       (exact-rational-sub a b))))
                    ((exact-rational? a)
                     (exact-rational-sub
                      a (calendar-seconds->days-exact b)))
                    ((exact-rational? b)
                     (calendar-days->seconds-exact
                      (exact-rational-sub
                       (calendar-seconds->days-exact a) b)))
                    (else
                     (- (calendar-number a)
                        (/ (calendar-number b) 86400.0)))))))
     (list frame))
    (define-proc!
     'split
     (builtin "ada.calendar.split"
              (lambda args #f) '(calendar-split calendar))
     (list frame))
    (register-package-frame! 'ada.calendar frame)
    (register-package-frame! 'calendar frame)
    (mirror-package! 'ada.calendar frame env)
    (mirror-package! 'calendar frame env)))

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
  (let* ((tz-days (calendar-seconds->days-exact (* tz 60.0)))
         (value (exact-rational-add (calendar-exact-days date) tz-days))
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
         (type-entry (or (assq 'date types) (assv 0 types)))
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

))
