;;; Host-backed Text_IO file model, buffers, line/character input and token/number parsing.
(define-library (tr7-ada text-io-model)
  (export ada-parse-number
          count-newlines
          host-file-lines
          host-write-text-file
          input-offset-for-line
          join-lines
          make-text-file
          text-file-buffer
          text-file-col
          text-file-flush!
          text-file-input-char
          text-file-input-offset
          text-file-input-text
          text-file-kind
          text-file-line
          text-file-line-length
          text-file-lines
          text-file-lines-view
          text-file-mode
          text-file-name
          text-file-new-line!
          text-file-open?
          text-file-page
          text-file-page-length
          text-file-position
          text-file-put!
          text-file-read-token
          text-file-require-input-mode!
          text-file-set-buffer!
          text-file-set-col!
          text-file-set-input-offset!
          text-file-set-input-text!
          text-file-set-kind!
          text-file-set-line!
          text-file-set-line-length!
          text-file-set-lines!
          text-file-set-mode!
          text-file-set-name!
          text-file-set-open!
          text-file-set-page!
          text-file-set-page-length!
          text-file-set-position!
          text-file-sync-position!
          text-file-unread-char
          text-file?
          text-input-number
          text-io-new-line-args
          text-io-output-newline!
          text-io-output-text!
          text-io-read-line!
          text-io-value-equal?)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (only (tr7-ada state) *current-input-file* *current-output-file* *data-error* *standard-input-buffer* *standard-input-offset* *text-files* state-set-standard-input-buffer! state-set-standard-input-offset! state-set-text-files!)
          (only (tr7-ada values) boolean-value? number-value? predefined-exception)
          (only (tr7-ada types) enum-base-name enum-value-index enum-value-type enum-value?)
          )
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

(define (make-text-file) (vector 'text-file #f 0 #f 0 '() 'file "" 0 0 0 1 1 1))

(define (text-file? v)
  (and (vector? v) (eq? (vector-ref v 0) 'text-file)))

(define (text-file-name v) (vector-ref v 1))

(define (text-file-mode v) (vector-ref v 2))

(define (text-file-open? v) (vector-ref v 3))

(define (text-file-position v) (vector-ref v 4))

(define (text-file-buffer v)
  (let ((pieces (vector-ref v 5)))
    (if (null? pieces)
        ""
        (let ((port (open-output-string)))
          (for-each (lambda (piece) (write-string piece port))
                    (reverse pieces))
          (get-output-string port)))))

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

(define (text-file-set-buffer! v text)
  (vector-set! v 5 (if (> (string-length text) 0) (list text) '())))

(define (text-file-buffer-append! v text)
  (when (> (string-length text) 0)
    (vector-set! v 5 (cons text (vector-ref v 5)))))

(define (text-file-lines name)
  ;; Snapshot of the file's lines.  Callers may retain or mutate the result
  ;; without affecting the file model; use text-file-lines-view for the
  ;; shared read-only view.
  (let ((entry (assoc name *text-files*)))
    (and entry
         (let ((lines (car (cdr entry))))
           (if (pair? lines) (append lines '()) lines)))))

(define (text-file-lines-view name)
  ;; Live view of the file's lines, shared with the file model.  It must be
  ;; treated as read-only and not retained across writes: New_Line extends it
  ;; in place.  Internal hot paths use this to stay linear.
  (let ((entry (assoc name *text-files*)))
    (and entry (car (cdr entry)))))

(define (text-file-set-lines! name lines)
  (let ((entry (assoc name *text-files*)))
    (if entry
        (begin
          (set-car! (cdr entry) lines)
          (set-cdr! (cdr entry) (and (pair? lines) (last-pair lines))))
        (state-set-text-files! (cons (cons name
                          (cons lines (and (pair? lines) (last-pair lines))))
                    *text-files*)))))

(define (last-pair xs)
  (if (null? (cdr xs)) xs (last-pair (cdr xs))))

(define (text-file-append-line! name line)
  (let ((entry (assoc name *text-files*)))
    (if entry
        (let ((record (cdr entry))
              (cell (list line)))
          (if (null? (car record))
              (begin (set-car! record cell)
                     (set-cdr! record cell))
              (begin (set-cdr! (cdr record) cell)
                     (set-cdr! record cell))))
        (text-file-set-lines! name (list line)))))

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
     (let ((limit (text-file-line-length file))
           (n (string-length text)))
       (if (<= limit 0)
           (begin
             (text-file-buffer-append! file text)
             (text-file-set-col! file (+ (text-file-col file) n)))
           (let loop ((i 0) (start 0))
             (cond
               ((>= i n)
                (when (< start n)
                  (text-file-buffer-append! file (substring text start n))))
               ((> (text-file-col file) limit)
                (when (< start i)
                  (text-file-buffer-append! file (substring text start i)))
                (text-file-new-line! file)
                (loop i i))
               (else
                (text-file-set-col! file (+ (text-file-col file) 1))
                (loop (+ i 1) start)))))))))

(define (text-file-new-line! file)
  (text-file-require-output-mode! file "New_Line")
  (case (text-file-kind file)
    ((standard-output) (newline) #f)
    ((standard-error) (newline (current-error-port)) #f)
    (else
     (let ((name (text-file-name file)))
       (text-file-append-line! name (text-file-buffer file))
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
     (or (text-file-lines-view (text-file-name file)) '())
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
      (let* ((lines (or (text-file-lines-view (text-file-name file)) '()))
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

(define (text-file-recompute-input-position! file)
  (let* ((text (text-file-input-text file))
         (offset (text-file-input-offset file)))
    (let loop ((i 0) (line 1) (page 1) (col 1))
      (if (>= i offset)
          (begin (text-file-set-line! file line)
                 (text-file-set-page! file page)
                 (text-file-set-col! file col))
          (let ((ch (string-ref text i)))
            (cond
              ((char=? ch #\newline)
               (loop (+ i 1) (+ line 1) page 1))
              ((char=? ch (integer->char 12))
               (loop (+ i 1) 1 (+ page 1) 1))
              (else
               (loop (+ i 1) line page (+ col 1)))))))))

(define (text-file-advance-input-position! file ch)
  (cond
    ((char=? ch #\newline)
     (text-file-set-line! file (+ (text-file-line file) 1))
     (text-file-set-col! file 1))
    ((char=? ch (integer->char 12))
     (text-file-set-page! file (+ (text-file-page file) 1))
     (text-file-set-line! file 1)
     (text-file-set-col! file 1))
    (else
     (text-file-set-col! file (+ (text-file-col file) 1)))))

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
            (state-set-standard-input-offset! (+ *standard-input-offset* 1))
            ch))
         (else
          (let ((line (read-line (current-input-port))))
            (if (eof-object? line)
                #f
                (begin
                  (state-set-standard-input-buffer! (string-append line "\n"))
                  (state-set-standard-input-offset! 0)
                  (loop))))))))
    (else
     (let* ((text (text-file-input-text file))
            (offset (text-file-input-offset file)))
       (if (< offset (string-length text))
           (let ((ch (string-ref text offset)))
             (text-file-set-input-offset! file (+ offset 1))
             (text-file-advance-input-position! file ch)
             ch)
           #f)))))

(define (text-file-unread-char file)
  (if (eq? (text-file-kind file) 'standard-input)
      (when (> *standard-input-offset* 0)
        (state-set-standard-input-offset! (- *standard-input-offset* 1)))
      (let ((offset (text-file-input-offset file)))
        (when (> offset 0)
          (text-file-set-input-offset! file (- offset 1))
          (text-file-recompute-input-position! file)))))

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

))
