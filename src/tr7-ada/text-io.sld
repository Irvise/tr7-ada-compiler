;;; Host-backed Ada.Text_IO file model, formatting, child and numeric IO packages.
(define-library (tr7-ada text-io)
  (export
    make-text-file
    text-file?
    text-file-name
    text-file-mode
    text-file-open?
    text-file-position
    text-file-buffer
    text-file-kind
    text-file-set-kind!
    text-file-input-text
    text-file-input-offset
    text-file-set-input-text!
    text-file-set-input-offset!
    text-file-line-length
    text-file-page-length
    text-file-set-line-length!
    text-file-set-page-length!
    text-file-page
    text-file-line
    text-file-col
    text-file-set-page!
    text-file-set-line!
    text-file-set-col!
    text-file-set-name!
    text-file-set-mode!
    text-file-set-open!
    text-file-set-position!
    text-file-set-buffer!
    text-file-lines
    text-file-set-lines!
    text-file-put!
    text-file-new-line!
    host-file-lines
    host-write-text-file
    text-file-flush!
    text-io-output-text!
    text-io-output-newline!
    text-io-new-line-args
    join-lines
    count-newlines
    text-file-sync-position!
    input-offset-for-line
    text-io-read-line!
    text-file-input-char
    text-file-unread-char
    text-file-read-token
    ada-parse-number
    text-input-number
    install-text-io-package!
    install-text-io-child-packages!
    positive-integer-digits
    fixed-type-aft-default
    fixed-type-fore-default
    pad-output-zero
    scale-power10
    format-fixed-render
    scientific-parts
    format-scientific-render
    render-floating-image
    numeric-target-value
    parse-numeric-string-token
    install-numeric-io-package!)
  (import (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (tr7-ada util)
          (tr7-ada state)
          (tr7-ada values)
          (tr7-ada types)
          (tr7-ada env))
  (begin
(define (text-io-value-equal? a b)
  (cond
    ((and (number-value? a) (number-value? b)) (= a b))
    ((and (char? a) (char? b)) (char=? a b))
    ((and (boolean-value? a) (boolean-value? b)) (eq? a b))
    ((and (enum-value? a) (enum-value? b))
     (and (eq? (enum-base-name (enum-value-type a))
               (enum-base-name (enum-value-type b)))
          (= (enum-value-index a) (enum-value-index b))))
    ((and (string? a) (string? b)) (string=? a b))
    (else (eq? a b))))

(define (make-text-file) (vector 'text-file #f 0 #f 0 "" 'file "" 0 0 0 1 1 1))
(define (text-file? v)
  (and (vector? v) (eq? (vector-ref v 0) 'text-file)))
(define (text-file-name v) (vector-ref v 1))
(define (text-file-mode v) (vector-ref v 2))
(define (text-file-open? v) (vector-ref v 3))
(define (text-file-position v) (vector-ref v 4))
(define (text-file-buffer v) (vector-ref v 5))
(define (text-file-kind v)
  (if (>= (vector-length v) 7) (vector-ref v 6) 'file))
(define (text-file-set-kind! v kind) (vector-set! v 6 kind))
(define (text-file-input-text v)
  (if (>= (vector-length v) 9) (vector-ref v 7) ""))
(define (text-file-input-offset v)
  (if (>= (vector-length v) 9) (vector-ref v 8) 0))
(define (text-file-set-input-text! v text) (vector-set! v 7 text))
(define (text-file-set-input-offset! v offset) (vector-set! v 8 offset))
(define (text-file-line-length v)
  (if (>= (vector-length v) 11) (vector-ref v 9) 0))
(define (text-file-page-length v)
  (if (>= (vector-length v) 11) (vector-ref v 10) 0))
(define (text-file-set-line-length! v n) (vector-set! v 9 n))
(define (text-file-set-page-length! v n) (vector-set! v 10 n))
(define (text-file-page v)
  (if (>= (vector-length v) 14) (vector-ref v 11) 1))
(define (text-file-line v)
  (if (>= (vector-length v) 14) (vector-ref v 12) 1))
(define (text-file-col v)
  (if (>= (vector-length v) 14) (vector-ref v 13) 1))
(define (text-file-set-page! v n) (vector-set! v 11 n))
(define (text-file-set-line! v n) (vector-set! v 12 n))
(define (text-file-set-col! v n) (vector-set! v 13 n))
(define (text-file-set-name! v name) (vector-set! v 1 name))
(define (text-file-set-mode! v mode) (vector-set! v 2 mode))
(define (text-file-set-open! v flag) (vector-set! v 3 flag))
(define (text-file-set-position! v pos) (vector-set! v 4 pos))
(define (text-file-set-buffer! v text) (vector-set! v 5 text))
(define (text-file-lines name)
  (let ((entry (assoc name *text-files*)))
    (and entry (cdr entry))))
(define (text-file-set-lines! name lines)
  (let ((entry (assoc name *text-files*)))
    (if entry
        (set-cdr! entry lines)
        (set! *text-files* (cons (cons name lines) *text-files*)))))
(define (text-io-raise-mode-error! message)
  (raise (list 'ada-exception
               (predefined-exception 'mode_error)
               message)))

(define (text-file-require-input-mode! file where)
  (when (and (text-file? file)
             (eq? (text-file-kind file) 'file)
             (not (= (text-file-mode file) 0)))
    (text-io-raise-mode-error!
     (string-append where " requires a file of mode In_File"))))

(define (text-file-require-output-mode! file where)
  (when (and (text-file? file)
             (eq? (text-file-kind file) 'file)
             (= (text-file-mode file) 0))
    (text-io-raise-mode-error!
     (string-append where " requires a file of mode Out_File or Append_File"))))

(define (text-file-put! file text)
  (text-file-require-output-mode! file "Put")
  (case (text-file-kind file)
    ((standard-output) (display text) #f)
    ((standard-error) (display text (current-error-port)) #f)
    (else
     (let ((limit (text-file-line-length file)))
       (let loop ((i 0))
         (when (< i (string-length text))
           (when (and (> limit 0)
                      (> (text-file-col file) limit))
             (text-file-new-line! file))
           (text-file-set-buffer!
            file
            (string-append (text-file-buffer file)
                           (string (string-ref text i))))
           (text-file-set-col! file (+ (text-file-col file) 1))
           (loop (+ i 1))))))))
(define (text-file-new-line! file)
  (text-file-require-output-mode! file "New_Line")
  (case (text-file-kind file)
    ((standard-output) (newline) #f)
    ((standard-error) (newline (current-error-port)) #f)
    (else
     (let* ((name (text-file-name file))
            (lines (or (text-file-lines name) '())))
       (text-file-set-lines! name
                             (append lines (list (text-file-buffer file))))
       (text-file-set-buffer! file "")
       (text-file-set-line! file (+ (text-file-line file) 1))
       (text-file-set-col! file 1)))))

(define (host-file-lines name)
  (if (not (file-exists? name))
      '()
      (let* ((port (open-input-file name))
             (text
              (let loop ((chars '()))
                (let ((ch (read-char port)))
                  (if (eof-object? ch)
                      (begin (close-input-port port)
                             (list->string (reverse chars)))
                      (loop (cons ch chars))))))
             (n (string-length text)))
        (let loop ((i 0) (start 0) (acc '()))
          (cond
            ((>= i n)
             (reverse
              (if (< start n)
                  (cons (substring text start n) acc)
                  acc)))
            ((char=? (string-ref text i) #\newline)
             (let* ((line (substring text start i))
                    (line (if (and (> (string-length line) 0)
                                   (char=?
                                    (string-ref line
                                                (- (string-length line) 1))
                                    #\return))
                              (substring line 0 (- (string-length line) 1))
                              line)))
               (loop (+ i 1) (+ i 1) (cons line acc))))
            (else (loop (+ i 1) start acc)))))))

(define (host-write-text-file name lines buffer)
  (call-with-output-file
   name
   (lambda (port)
     (for-each (lambda (line)
                 (display line port)
                 (newline port))
               lines)
     (when (> (string-length buffer) 0)
       (display buffer port)))))

(define (text-file-flush! file)
  (when (and (text-file-open? file)
             (eq? (text-file-kind file) 'file)
             (text-file-name file)
             (not (= (text-file-mode file) 0)))
    (host-write-text-file
     (text-file-name file)
     (or (text-file-lines (text-file-name file)) '())
     (text-file-buffer file))))

(define (text-io-output-text! file text)
  (let ((target (or file *current-output-file*)))
    (if target
        (text-file-put! target text)
        (display text))))

(define (text-io-output-newline! file)
  (let ((target (or file *current-output-file*)))
    (if target
        (text-file-new-line! target)
        (newline))))

(define (text-io-new-line-args args)
  (let* ((explicit (and (pair? args) (text-file? (car args)) (car args)))
         (rest (if explicit (cdr args) args))
         (spacing (if (and (pair? rest) (number? (car rest)))
                      (car rest) 1)))
    (let loop ((i 0))
      (when (< i spacing)
        (text-io-output-newline! explicit)
        (loop (+ i 1))))
    #f))

(define (join-lines lines)
  (let ((port (open-output-string)))
    (let loop ((ls lines))
      (cond ((null? ls) (get-output-string port))
            ((null? (cdr ls)) (write-string (car ls) port))
            (else (write-string (car ls) port)
                  (write-string "\n" port)
                  (loop (cdr ls)))))
    (get-output-string port)))

(define (count-newlines text end)
  (let loop ((i 0) (n 0))
    (if (>= i end)
        n
        (loop (+ i 1)
              (if (char=? (string-ref text i) #\newline)
                  (+ n 1) n)))))

(define (text-file-sync-position! file)
  (text-file-set-position!
   file
   (count-newlines (text-file-input-text file)
                   (text-file-input-offset file))))

(define (input-offset-for-line lines position)
  (let loop ((ls lines) (i 0) (offset 0))
    (cond
      ((>= i position) offset)
      ((null? ls) offset)
      ((null? (cdr ls))
       (if (> position i)
           (+ offset (string-length (car ls)))
           offset))
      (else
       (loop (cdr ls)
             (+ i 1)
             (+ offset (string-length (car ls)) 1))))))

(define (text-io-read-line! file)
  (text-file-require-input-mode! file "Get_Line")
  (if (eq? (text-file-kind file) 'standard-input)
      (let loop ((chars '()))
        (let ((ch (text-file-input-char file)))
          (cond ((not ch)
                 (if (null? chars)
                     (raise (list 'ada-exception
                                  (predefined-exception 'end_error)
                                  "Get_Line: end of file"))
                     (list->string (reverse chars))))
                ((char=? ch #\newline)
                 (list->string (reverse chars)))
                (else (loop (cons ch chars))))))
      (let* ((lines (or (text-file-lines (text-file-name file)) '()))
             (position (text-file-position file)))
        (when (>= position (length lines))
          (raise (list 'ada-exception
                       (predefined-exception 'end_error)
                       "Get_Line: end of file")))
        (let ((line (list-ref lines position))
              (new-position (+ position 1)))
          (text-file-set-position! file new-position)
          (text-file-set-input-offset!
           file (input-offset-for-line lines new-position))
          line))))

(define (text-file-input-char file)
  (text-file-require-input-mode! file "Get")
  (cond
    ((eq? (text-file-kind file) 'standard-input)
     (let loop ()
       (cond
         ((< *standard-input-offset*
             (string-length *standard-input-buffer*))
          (let ((ch (string-ref *standard-input-buffer*
                                *standard-input-offset*)))
            (set! *standard-input-offset* (+ *standard-input-offset* 1))
            ch))
         (else
          (let ((line (read-line (current-input-port))))
            (if (eof-object? line)
                #f
                (begin
                  (set! *standard-input-buffer*
                        (string-append line "\n"))
                  (set! *standard-input-offset* 0)
                  (loop))))))))
    (else
     (let* ((text (text-file-input-text file))
            (offset (text-file-input-offset file)))
       (if (< offset (string-length text))
           (begin
             (text-file-set-input-offset! file (+ offset 1))
             (string-ref text offset))
           #f)))))

(define (text-file-unread-char file)
  (if (eq? (text-file-kind file) 'standard-input)
      (when (> *standard-input-offset* 0)
        (set! *standard-input-offset* (- *standard-input-offset* 1)))
      (let ((offset (text-file-input-offset file)))
        (when (> offset 0)
          (text-file-set-input-offset! file (- offset 1))))))

(define (text-file-read-token file)
  (let loop ((started #f) (chars '()))
    (let ((ch (text-file-input-char file)))
      (cond
        ((not ch)
         (if started
             (begin (text-file-sync-position! file)
                    (list->string (reverse chars)))
             #f))
        ((char-whitespace? ch)
         (if started
             (begin (text-file-unread-char file)
                    (text-file-sync-position! file)
                    (list->string (reverse chars)))
             (loop #f chars)))
        ((and started
              (or (char=? ch #\+) (char=? ch #\-))
              (let ((previous (car chars)))
                (not (or (char=? previous #\e) (char=? previous #\E)))))
         (text-file-unread-char file)
         (text-file-sync-position! file)
         (list->string (reverse chars)))
        (else (loop #t (cons ch chars)))))))

(define (ada-parse-number token)
  (if (not (string? token))
      #f
      (let* ((len (string-length token))
             (negative? (and (> len 0)
                             (char=? (string-ref token 0) #\-)))
             (positive? (and (> len 0)
                             (char=? (string-ref token 0) #\+)))
             (start (if (or negative? positive?) 1 0))
             (body (substring token start len))
             (hash (let loop ((i 0))
                     (cond ((>= i (string-length body)) #f)
                           ((char=? (string-ref body i) #\#) i)
                           (else (loop (+ i 1)))))))
        (if hash
            (let* ((base (string->number (substring body 0 hash)))
                   (rest (substring body (+ hash 1) (string-length body)))
                   (end (let loop ((i 0))
                          (cond ((>= i (string-length rest)) i)
                                ((char=? (string-ref rest i) #\#) i)
                                (else (loop (+ i 1))))))
                   (digits (substring rest 0 end))
                   (value (and base (string->number digits base))))
              (if (and value negative?) (- value)
                  (if negative? #f value)))
            (let ((value (string->number token)))
              (if value value #f))))))

(define (text-input-number file)
  (let ((token (text-file-read-token
                (or file *current-input-file*))))
    (if token
        (let ((value (ada-parse-number token)))
          (if value
              value
              (raise (list 'ada-exception *data-error*
                           "invalid numeric input"))))
        #f)))

(define (install-text-io-package! env)
  (let* ((frame (make-frame))
         (file-type (list 'file-type 'ada.text_io.file_type))
         (count-type (make-scalar-type 'count 'integer 0 max-integer))
         (mode-type (make-enum-type 'file_mode
                                    '(in_file out_file append_file))))
    (define-type! 'file_type file-type (list frame))
    (define-type! 'count count-type (list frame))
    (define-type! 'positive_count
                 (make-scalar-type 'positive_count 'integer 1 max-integer)
                 (list frame))
    (define-type! 'file_mode mode-type (list frame))
    (define-object! 'in_file
                    (make-cell mode-type #f (make-enum-value mode-type 0))
                    (list frame))
    (define-object! 'out_file
                    (make-cell mode-type #f (make-enum-value mode-type 1))
                    (list frame))
    (define-object! 'append_file
                    (make-cell mode-type #f (make-enum-value mode-type 2))
                    (list frame))
    (let ((stdin (make-text-file))
          (stdout (make-text-file))
          (stderr (make-text-file)))
      (text-file-set-kind! stdin 'standard-input)
      (text-file-set-open! stdin #t)
      (text-file-set-mode! stdin 0)
      (text-file-set-kind! stdout 'standard-output)
      (text-file-set-open! stdout #t)
      (text-file-set-mode! stdout 1)
      (text-file-set-kind! stderr 'standard-error)
      (text-file-set-open! stderr #t)
      (text-file-set-mode! stderr 1)
      (define-object! 'standard_input (make-cell file-type #f stdin)
                      (list frame))
      (define-object! 'standard_output (make-cell file-type #f stdout)
                      (list frame))
      (define-object! 'standard_error (make-cell file-type #f stderr)
                      (list frame))
      (set! *current-output-file* stdout)
      (set! *current-error-file* stderr)
      (set! *current-input-file* stdin)
      (define-proc!
       'set_input
       (builtin "ada.text_io.set_input"
                (lambda (args)
                  (set! *current-input-file* (car args))
                  #f))
       (list frame))
      (define-proc!
       'current_input
       (builtin "ada.text_io.current_input"
                (lambda (args) *current-input-file*))
       (list frame))
      (define-proc!
       'set_output
       (builtin "ada.text_io.set_output"
                (lambda (args)
                  (set! *current-output-file* (car args))
                  #f))
       (list frame))
      (define-proc!
       'set_error
       (builtin "ada.text_io.set_error"
                (lambda (args)
                  (set! *current-error-file* (car args))
                  #f))
       (list frame))
      (define-proc!
       'current_output
       (builtin "ada.text_io.current_output"
                (lambda (args) *current-output-file*))
       (list frame))
      (define-proc!
       'current_error
       (builtin "ada.text_io.current_error"
                (lambda (args) *current-error-file*))
       (list frame)))
    (let ((use-error (make-exception-object 'ada.text_io.use_error))
          (name-error (make-exception-object 'ada.text_io.name_error)))
      (define-object! 'use_error (make-cell #f #f use-error) (list frame))
      (define-object! 'name_error (make-cell #f #f name-error) (list frame)))
    (define-proc!
     'create
     (builtin "ada.text_io.create"
              (lambda (args)
                (let* ((file (car args))
                       (mode (cadr args))
                       (name-value (if (>= (length args) 3)
                                       (caddr args) "tr7_text_io.tmp"))
                       (name (if (string? name-value)
                                 name-value
                                 "tr7_text_io.tmp")))
                  (host-write-text-file name '() "")
                  (text-file-set-name! file name)
                  (text-file-set-mode! file
                                       (enum-value-index mode))
                  (text-file-set-open! file #t)
                  (text-file-set-position! file 0)
                  (text-file-set-buffer! file "")
                  (text-file-set-lines! name '())
                  (text-file-set-line-length! file 0)
                  (text-file-set-page-length! file 0)
                  (text-file-set-page! file 1)
                  (text-file-set-line! file 1)
                  (text-file-set-col! file 1)
                  (text-file-set-input-text! file "")
                  (text-file-set-input-offset! file 0)
                  #f)))
     (list frame))
    (define-proc!
     'open
     (builtin "ada.text_io.open"
              (lambda (args)
                (let* ((file (car args))
                       (mode (cadr args))
                       (name (caddr args))
                       (mode-index (enum-value-index mode)))
                  (if (not (file-exists? name))
                      (raise (list 'ada-exception
                                   (location-get
                                    (lookup-object 'name_error (list frame)))
                                   "Open: file does not exist")))
                  (let ((lines (if (= mode-index 0)
                                   (host-file-lines name)
                                   (if (= mode-index 2)
                                       (host-file-lines name)
                                       '()))))
                    (when (= mode-index 1)
                      (host-write-text-file name '() ""))
                    (text-file-set-name! file name)
                    (text-file-set-mode! file mode-index)
                    (text-file-set-open! file #t)
                    (text-file-set-position!
                     file (if (= mode-index 0) 0 (length lines)))
                    (text-file-set-buffer! file "")
                    (text-file-set-lines! name lines)
                    (text-file-set-line-length! file 0)
                    (text-file-set-page-length! file 0)
                  (text-file-set-page! file 1)
                  (text-file-set-line! file 1)
                  (text-file-set-col! file 1)
                    (text-file-set-input-text!
                     file (if (= mode-index 0) (join-lines lines) ""))
                    (text-file-set-input-offset! file 0)
                    #f))))
     (list frame))
    (define-proc!
     'close
     (builtin "ada.text_io.close"
              (lambda (args)
                (let ((file (car args)))
                  (text-file-flush! file)
                  (text-file-set-open! file #f)
                  #f)))
     (list frame))
    (define-proc!
     'delete
     (builtin "ada.text_io.delete"
              (lambda (args)
                (let ((file (car args)))
                  (when (text-file-name file)
                    (when (file-exists? (text-file-name file))
                      (delete-file (text-file-name file)))
                    (set! *text-files*
                          (let loop ((fs *text-files*))
                            (cond ((null? fs) '())
                                  ((equal? (car (car fs))
                                           (text-file-name file))
                                   (cdr fs))
                                  (else (cons (car fs) (loop (cdr fs))))))))
                  (text-file-set-open! file #f)
                  #f)))
     (list frame))
    (define-proc!
     'is_open
     (builtin "ada.text_io.is_open"
              (lambda (args) (text-file-open? (car args))))
     (list frame))
    (define-proc!
     'put
     (builtin "ada.text_io.put"
              (lambda (args)
                (if (null? args)
                    (ada-internal-error "Put needs one argument")
                    (let* ((explicit (and (pair? args)
                                          (text-file? (car args))
                                          (car args)))
                           (file (or explicit *current-output-file*))
                           (item (if explicit (cadr args) (car args)))
                           (text (value->string-for-output item)))
                      (if file
                          (begin (text-file-put! file text) #f)
                          (begin (display text) #f))))))
     (list frame))
    (define-proc!
     'put_line
     (builtin "ada.text_io.put_line"
              (lambda (args)
                (let* ((explicit (and (pair? args)
                                      (text-file? (car args))
                                      (car args)))
                       (file (or explicit *current-output-file*))
                       (rest (if explicit (cdr args) args))
                       (spacing (if (and (pair? rest)
                                         (>= (length rest) 2))
                                    (cadr rest) 1)))
                  (when (and file (pair? rest))
                    (text-file-put!
                     file (value->string-for-output (car rest))))
                  (let loop ((i 0))
                    (when (< i spacing)
                      (if file
                          (text-file-new-line! file)
                          (newline))
                      (loop (+ i 1))))
                  #f)))
     (list frame))
    (define-proc!
     'new_line
     (builtin "ada.text_io.new_line"
              (lambda (args)
                (let* ((explicit (and (pair? args)
                                      (text-file? (car args))
                                      (car args)))
                       (file (or explicit *current-output-file*))
                       (rest (if explicit (cdr args) args))
                       (spacing (if (and (pair? rest)
                                         (number? (car rest)))
                                    (car rest) 1)))
                  (let loop ((i 0))
                    (when (< i spacing)
                      (if file
                          (text-file-new-line! file)
                          (newline))
                      (loop (+ i 1))))
                  #f)))
     (list frame))
    (define-proc!
     'skip_line
     (builtin "ada.text_io.skip_line"
              (lambda (args)
                (let* ((file (car args))
                       (count (if (and (>= (length args) 2)
                                       (number? (cadr args)))
                                  (cadr args) 1)))
                  (let loop ((remaining count))
                    (when (> remaining 0)
                      (let skip ()
                        (let ((ch (text-file-input-char file)))
                          (cond
                            ((not ch) #f)
                            ((char=? ch #\newline)
                             (text-file-sync-position! file)
                             #f)
                            (else (skip)))))
                      (loop (- remaining 1))))
                  #f)))
     (list frame))
    (define-proc!
     'get
     (builtin "ada.text_io.get"
              (lambda (args)
                (let* ((explicit (and (pair? args)
                                      (text-file? (car args))
                                      (car args)))
                       (file (or explicit *current-input-file*))
                       (target (if explicit (cadr args) (car args))))
                  (if (string? target)
                      (let loop ((i 0))
                        (when (< i (string-length target))
                          (let ((ch (text-file-input-char file)))
                            (if ch
                                (begin
                                  (string-set! target i ch)
                                  (loop (+ i 1)))
                                (raise
                                 (list 'ada-exception
                                       (predefined-exception 'end_error)
                                       "Get: end of file"))))))
                      #f)
                  (text-file-sync-position! file)
                  #f)))
     (list frame))
    (define-proc!
     'get_line
     (builtin "ada.text_io.get_line"
              (lambda (args) #f))
     (list frame))
    (define-proc!
     'end_of_file
     (builtin "ada.text_io.end_of_file"
              (lambda (args)
                (let ((file (if (pair? args) (car args)
                                *current-input-file*)))
                  (text-file-require-input-mode! file "End_Of_File")
                  (if (and (text-file? file)
                           (eq? (text-file-kind file) 'file))
                      (let ((lines (or (text-file-lines
                                        (text-file-name file))
                                       '()))
                            (text (text-file-input-text file)))
                        (or (>= (text-file-position file) (length lines))
                            (and (> (string-length text) 0)
                                 (>= (text-file-input-offset file)
                                     (string-length text)))))
                      #f))))
     (list frame))
    (define-proc!
     'line_length
     (builtin "ada.text_io.line_length"
              (lambda (args) (text-file-line-length (car args))))
     (list frame))
    (define-proc!
     'page_length
     (builtin "ada.text_io.page_length"
              (lambda (args) (text-file-page-length (car args))))
     (list frame))
    (define-proc!
     'set_line_length
     (builtin "ada.text_io.set_line_length"
              (lambda (args)
                (text-file-set-line-length! (car args) (cadr args))
                #f))
     (list frame))
    (define-proc!
     'set_page_length
     (builtin "ada.text_io.set_page_length"
              (lambda (args)
                (text-file-set-page-length! (car args) (cadr args))
                #f))
     (list frame))
    (define-proc!
     'page
     (builtin "ada.text_io.page"
              (lambda (args) (text-file-page (car args))))
     (list frame))
    (define-proc!
     'line
     (builtin "ada.text_io.line"
              (lambda (args) (text-file-line (car args))))
     (list frame))
    (define-proc!
     'col
     (builtin "ada.text_io.col"
              (lambda (args) (text-file-col (car args))))
     (list frame))
    (define-proc!
     'set_line
     (builtin "ada.text_io.set_line"
              (lambda (args)
                (let ((file (car args))
                      (to (cadr args)))
                  (let loop ()
                    (when (< (text-file-line file) to)
                      (text-file-new-line! file)
                      (loop)))
                  (text-file-set-line! file to)
                  #f)))
     (list frame))
    (define-proc!
     'set_col
     (builtin "ada.text_io.set_col"
              (lambda (args)
                (let* ((file (car args))
                       (to (cadr args))
                       (col (text-file-col file)))
                  (when (< col to)
                    (text-file-set-buffer!
                     file
                     (string-append (text-file-buffer file)
                                    (make-string (- to col) #\space))))
                  (text-file-set-col! file to)
                  #f)))
     (list frame))
    (define-proc!
     'new_page
     (builtin "ada.text_io.new_page"
              (lambda (args)
                (let ((file (car args)))
                  (when (eq? (text-file-kind file) 'file)
                    (when (> (string-length (text-file-buffer file)) 0)
                      (text-file-new-line! file))
                    (let* ((name (text-file-name file))
                           (lines (or (text-file-lines name) '())))
                      (text-file-set-lines!
                       name (append lines (list (string (integer->char 12))))))
                    (text-file-set-page! file (+ (text-file-page file) 1))
                    (text-file-set-line! file 1)
                    (text-file-set-col! file 1)
                    (text-file-set-buffer! file ""))
                  #f)))
     (list frame))
    (define-proc!
     'skip_page
     (builtin "ada.text_io.skip_page"
              (lambda (args)
                (let* ((file (car args))
                       (name (text-file-name file))
                       (lines (or (text-file-lines name) '()))
                       (len (length lines)))
                  (if (eq? (text-file-kind file) 'file)
                      (let loop ((i (text-file-position file)))
                        (cond
                          ((>= i len)
                           (text-file-set-position! file len))
                          ((let ((line (list-ref lines i)))
                             (let scan ((j 0))
                               (cond ((>= j (string-length line)) #f)
                                     ((char=? (string-ref line j)
                                              (integer->char 12)) #t)
                                     (else (scan (+ j 1))))))
                           (text-file-set-position! file (+ i 1)))
                          (else (loop (+ i 1)))))
                      #f)
                  #f)))
     (list frame))
    (define-proc!
     'end_of_page
     (builtin "ada.text_io.end_of_page"
              (lambda (args)
                (let* ((file (car args))
                       (lines (or (text-file-lines
                                   (text-file-name file))
                                  '()))
                       (pos (text-file-position file)))
                  (or (>= pos (length lines))
                      (let ((line (list-ref lines pos)))
                        (let scan ((j 0))
                          (cond ((>= j (string-length line)) #f)
                                ((char=? (string-ref line j)
                                         (integer->char 12)) #t)
                                (else (scan (+ j 1))))))))))
     (list frame))
    (define-proc!
     '=
     (builtin "ada.text_io.="
              (lambda (args)
                (if (text-io-value-equal? (car args) (cadr args)) #t #f)))
     (list frame))
    (define-proc!
     '/=
     (builtin "ada.text_io./="
              (lambda (args)
                (if (text-io-value-equal? (car args) (cadr args)) #f #t)))
     (list frame))
    (define-proc!
     'reset
     (builtin "ada.text_io.reset"
              (lambda (args)
                (let* ((file (car args))
                       (mode (if (>= (length args) 2) (cadr args) #f))
                       (mode-index (if mode (enum-value-index mode)
                                       (text-file-mode file)))
                       (name (text-file-name file)))
                  (when (and (text-file-open? file)
                             (not (= (text-file-mode file) 0)))
                    (text-file-flush! file))
                  (let ((lines
                         (cond ((= mode-index 0)
                                (host-file-lines name))
                               ((= mode-index 1) '())
                               (else
                                (host-file-lines name)))))
                    (when (= mode-index 1)
                      (host-write-text-file name '() ""))
                    (text-file-set-mode! file mode-index)
                    (text-file-set-open! file #t)
                    (text-file-set-position!
                     file (if (= mode-index 0) 0 (length lines)))
                    (text-file-set-buffer! file "")
                    (text-file-set-lines! name lines)
                    (text-file-set-line-length! file 0)
                    (text-file-set-page-length! file 0)
                  (text-file-set-page! file 1)
                  (text-file-set-line! file 1)
                  (text-file-set-col! file 1)
                    (text-file-set-input-text! file (join-lines lines))
                    (text-file-set-input-offset! file 0)
                    #f))))
     (list frame))
    (register-package-frame! 'ada.text_io frame)
    (register-package-frame! 'text_io frame)
    (mirror-package! 'ada.text_io frame env)
    (mirror-package! 'text_io frame env)))

(define (install-text-io-child-packages! env)
  (let* ((integer-type (lookup-type 'integer env))
         (float-type (lookup-type 'float env)))
    (let ((frame (make-frame)))
      (define-object! 'default_width
                      (make-cell integer-type #f 11) (list frame))
      (define-proc!
       'put
       (builtin "ada.integer_text_io.put"
                (lambda (args)
                  (let* ((file (and (pair? args) (text-file? (car args))
                                    (car args)))
                         (rest (if file (cdr args) args))
                         (item (car rest))
                         (width (if (>= (length rest) 2)
                                    (cadr rest) 11))
                         (base (if (>= (length rest) 3)
                                   (caddr rest) 10))
                         (text (number->string (if (exact-integer-value? item)
                                                   item
                                                   (round item))
                                               base))
                         (text (if (>= (string-length text) width)
                                   text
                                   (string-append
                                    (make-string
                                     (- width (string-length text)) #\space)
                                    text))))
                    (text-io-output-text! file text)
                    #f)))
       (list frame))
      (define-proc!
       'new_line
       (builtin "ada.integer_text_io.new_line"
                (lambda (args) (text-io-new-line-args args)))
       (list frame))
      (define-proc!
       'get
       (builtin "ada.integer_text_io.get"
                (lambda (args) #f))
       (list frame))
      (register-package-frame! 'ada.integer_text_io frame)
      (mirror-package! 'ada.integer_text_io frame env))
    (let ((frame (make-frame)))
      (define-object! 'default_fore
                      (make-cell integer-type #f 2) (list frame))
      (define-object! 'default_aft
                      (make-cell integer-type #f 6) (list frame))
      (define-object! 'default_exp
                      (make-cell integer-type #f 3) (list frame))
      (define-proc!
       'put
       (builtin "ada.float_text_io.put"
                (lambda (args)
                  (let* ((file (and (pair? args) (text-file? (car args))
                                    (car args)))
                         (rest (if file (cdr args) args))
                         (text (value->string-for-output (car rest)))
                         (text (if (>= (string-length text) 12)
                                   text
                                   (string-append
                                    (make-string (- 12 (string-length text))
                                                 #\space)
                                    text))))
                    (text-io-output-text! file text)
                    #f)))
       (list frame))
      (define-proc!
       'new_line
       (builtin "ada.float_text_io.new_line"
                (lambda (args) (text-io-new-line-args args)))
       (list frame))
      (define-proc!
       'get
       (builtin "ada.float_text_io.get"
                (lambda (args) #f))
       (list frame))
      (register-package-frame! 'ada.float_text_io frame)
      (mirror-package! 'ada.float_text_io frame env))))

(define (positive-integer-digits n)
  (let loop ((value (exact (floor (abs n)))) (digits 1))
    (if (< value 10)
        digits
        (loop (quotient value 10) (+ digits 1)))))

(define (fixed-type-aft-default type)
  (or (and (scalar-type? type) (scalar-delta type)
           (decimal-aft (scalar-delta type)))
      0))

(define (fixed-type-fore-default type)
  (let* ((delta (and (scalar-type? type) (scalar-delta type)))
         (digits (and (scalar-type? type) (scalar-digits type)))
         (aft (fixed-type-aft-default type))
         (low (and (scalar-type? type) (scalar-low type)))
         (high (and (scalar-type? type) (scalar-high type))))
    (cond
      ((and (number? low) (number? high))
       (+ 1 (positive-integer-digits (max (abs low) (abs high)))))
      ((and digits (>= digits aft))
       (+ 1 (- digits aft)))
      (delta 2)
      (else 2))))

(define (pad-output-zero text width)
  (if (>= (string-length text) width)
      text
      (string-append (make-string (- width (string-length text)) #\0)
                     text)))

(define (scale-power10 value exponent)
  (if (>= exponent 0)
      (* value (expt 10 exponent))
      (/ value (expt 10 (- exponent)))))

(define (format-fixed-render value aft fore)
  (let* ((factor (expt 10 (max aft 0)))
         (scaled (exact (round (* (inexact value) factor))))
         (negative? (< scaled 0))
         (abs-scaled (abs scaled))
         (int-part (quotient abs-scaled factor))
         (frac-part (remainder abs-scaled factor))
         (frac-string (pad-output-zero (number->string frac-part)
                                       (max aft 0)))
         (before (string-append (if negative? "-" "")
                                (number->string int-part)))
         (padded-before (pad-output-left before fore)))
    (if (> aft 0)
        (string-append padded-before "." frac-string)
        (string-append padded-before "."))))

(define (scientific-parts value aft)
  (if (= value 0)
      (cons 0.0 0)
      (let* ((magnitude (abs (inexact value)))
             (exponent
              (let loop ((e 0) (m magnitude))
                (cond
                  ((>= m 10.0) (loop (+ e 1) (/ m 10.0)))
                  ((< m 1.0) (loop (- e 1) (* m 10.0)))
                  (else e))))
             (mantissa (/ (inexact value)
                          (scale-power10 1.0 exponent)))
             (factor (expt 10 (max aft 0)))
             (rounded (/ (round (* mantissa factor)) factor)))
        (cond
          ((>= (abs rounded) 10.0)
           (cons (/ rounded 10.0) (+ exponent 1)))
          ((and (not (= rounded 0.0)) (< (abs rounded) 1.0))
           (cons (* rounded 10.0) (- exponent 1)))
          (else (cons rounded exponent))))))

(define (format-scientific-render value aft fore exp-field)
  (let* ((parts (scientific-parts value aft))
         (mantissa (car parts))
         (exponent (cdr parts))
         (digits (max 1 (- exp-field 1)))
         (exp-digits (pad-output-zero
                      (number->string (abs exponent)) digits))
         (sign (if (< exponent 0) "-" "+")))
    (string-append
     (format-fixed-render mantissa aft fore)
     "E" sign exp-digits)))

(define (render-floating-image value fore aft exp)
  (if (> exp 0)
      (format-scientific-render value aft fore exp)
      (format-fixed-render value aft fore)))

(define (numeric-target-value location value)
  (let ((type (location-type location)))
    (if (and (pair? type)
             (eq? (type-tag type) 'scalar)
             (eq? (scalar-base type) 'float))
        (inexact value)
        (if (exact? value) value (round value)))))

(define (parse-numeric-string-token string)
  (let* ((len (string-length string))
         (start (let loop ((i 0))
                  (cond
                    ((>= i len) i)
                    ((char-whitespace? (string-ref string i))
                     (loop (+ i 1)))
                    (else i)))))
    (if (>= start len)
        (cons #f start)
        (let* ((end (let loop ((i start))
                      (cond
                        ((>= i len) i)
                        ((char-whitespace? (string-ref string i)) i)
                        (else (loop (+ i 1))))))
               (token (substring string start end))
               (value (ada-parse-number token)))
          (if value
              (cons value end)
              (raise (list 'ada-exception *data-error*
                           "invalid numeric input")))))))

(define (install-numeric-io-package! suffix type frame env)
  (let* ((kind (case suffix
                 ((enumeration_io) 'enumeration)
                 ((integer_io) 'integer)
                 ((float_io) 'float)
                 ((fixed_io) 'fixed)
                 ((decimal_io) 'decimal)
                 ((modular_io) 'modular)
                 (else (ada-internal-error
                        "unknown numeric IO instance"))))
         (integer-type (lookup-type 'integer env))
         (data (list 'io kind type frame)))
    (case kind
      ((enumeration)
       (define-object! 'default_width
                       (make-cell integer-type #t 0) (list frame)))
      ((integer modular)
       (define-object! 'default_width
                       (make-cell integer-type #t 11) (list frame))
       (define-object! 'default_base
                       (make-cell integer-type #t 10) (list frame)))
      ((float)
       (let ((digits (or (scalar-digits type) 6)))
         (define-object! 'default_fore
                         (make-cell integer-type #t 2) (list frame))
         (define-object! 'default_aft
                         (make-cell integer-type #t (max 0 (- digits 1)))
                         (list frame))
         (define-object! 'default_exp
                         (make-cell integer-type #t 3) (list frame))))
      (else
       (define-object! 'default_fore
                       (make-cell integer-type #t
                                  (fixed-type-fore-default type))
                       (list frame))
       (define-object! 'default_aft
                       (make-cell integer-type #t
                                  (fixed-type-aft-default type))
                       (list frame))
       (define-object! 'default_exp
                       (make-cell integer-type #t 0) (list frame))))
    (define-proc!
     'put
     (builtin (string-append (symbol->string suffix) ".put")
              (lambda (args) #f)
              data)
     (list frame))
    (when (memq kind '(integer modular float fixed decimal))
      (define-proc!
       'get
       (builtin (string-append (symbol->string suffix) ".get")
                (lambda (args) #f)
                data)
       (list frame)))
    (define-proc!
     'new_line
     (builtin "text_io_child.new_line"
              (lambda (args) (text-io-new-line-args args)))
     (list frame))))

))
