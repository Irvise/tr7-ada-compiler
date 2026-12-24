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
          text-file-buffer-append!
          text-file-char-at-offset
          text-file-close-output!
          text-file-col
          text-file-dirty?
          text-file-file-terminator?
          text-file-flush!
          text-file-input-char
          text-file-input-offset
          text-file-input-text
          text-file-input-total-length
          text-file-kind
          text-file-line
          text-file-line-length
          text-file-lines
          text-file-lines-view
          text-file-mode
          text-file-name
          text-file-new-line!
          text-file-open-output!
          text-file-open?
          text-file-output-append-line!
          text-file-page
          text-file-page-length
          text-file-position
          text-file-put!
          text-file-read-line-bounded!
          text-file-read-token
          text-file-require-input-mode!
          text-file-set-buffer!
          text-file-set-col!
          text-file-set-dirty!
          text-file-set-file-terminator!
          text-file-set-input-offset!
          text-file-set-input-text!
          text-file-set-input-text-lazy!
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

;; Bounds for numeric input parsing.  They keep adversarial Text_IO numeric
;; tokens from triggering unbounded bignum allocation or exponentiation.
(define max-numeric-digit-length 2000)
(define max-numeric-exponent 10000)
(define max-numeric-token-length 8192)

(define (make-text-file)
  (vector 'text-file #f 0 #f 0 '() 'file "" 0 0 0 1 1 1 #f
          #f 1 1 1 #f #f #f #f #f #f #f
          '() #f #f))

(define (text-file? v)
  (and (vector? v) (eq? (vector-ref v 0) 'text-file)))

(define (text-file-file-terminator? v)
  (and (>= (vector-length v) 15) (vector-ref v 14)))

(define (text-file-set-file-terminator! v flag)
  (when (>= (vector-length v) 15)
    (vector-set! v 14 (and flag #t))))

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

(define (text-file-clear-unread! v)
  (when (>= (vector-length v) 19)
    (vector-set! v 15 #f)))

(define (text-file-clear-input-line-cache! v)
  (when (>= (vector-length v) 22)
    (vector-set! v 19 #f)
    (vector-set! v 20 #f)
    (vector-set! v 21 #f))
  (when (>= (vector-length v) 25)
    (vector-set! v 23 #f)
    (vector-set! v 24 #f))
  (when (>= (vector-length v) 26)
    (vector-set! v 25 #f)))

(define (text-file-input-text v)
  (if (< (vector-length v) 9)
      ""
      (let ((text (vector-ref v 7)))
        (if (string? text)
            text
            ;; Lazy join: an input file stored as a line list is joined only
            ;; when character-level access actually needs the full string.
            (let* ((name (text-file-name v))
                   (lines (and name (text-file-lines-view name)))
                   (joined (if lines (join-lines lines) "")))
              (vector-set! v 7 joined)
              joined)))))

(define (text-file-input-offset v)
  (if (>= (vector-length v) 9) (vector-ref v 8) 0))

(define (text-file-set-input-text! v text)
  (vector-set! v 7 text)
  (text-file-clear-input-line-cache! v)
  (text-file-clear-unread! v))

(define (text-file-set-input-text-lazy! v)
  (vector-set! v 7 #f)
  (text-file-clear-input-line-cache! v)
  (text-file-clear-unread! v))

(define (text-file-input-total-length v)
  ;; Determine the input length without forcing a lazy full-file join when the
  ;; line cache can already answer it.
  (cond
    ((and (>= (vector-length v) 9) (string? (vector-ref v 7)))
     (string-length (vector-ref v 7)))
    ((eq? (text-file-kind v) 'file)
     (text-file-ensure-input-line-cache! v)
     (let ((starts (vector-ref v 21)))
       (if (> (vector-length starts) 1)
           (vector-ref starts (- (vector-length starts) 1))
           0)))
    (else 0)))

(define (text-file-set-input-offset! v offset)
  (vector-set! v 8 offset)
  (when (and (>= (vector-length v) 15)
             (< offset (text-file-input-total-length v)))
    (vector-set! v 14 #f))
  (text-file-clear-unread! v))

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

(define (text-file-dirty? v)
  (if (>= (vector-length v) 23) (vector-ref v 22) #f))

(define (text-file-set-dirty! v flag)
  (when (>= (vector-length v) 23)
    (vector-set! v 22 (and flag #t))))

(define (text-file-set-name! v name) (vector-set! v 1 name))

(define (text-file-set-mode! v mode) (vector-set! v 2 mode))

(define (text-file-set-open! v flag) (vector-set! v 3 flag))

(define (text-file-set-position! v pos) (vector-set! v 4 pos))

(define (text-file-set-buffer! v text)
  (vector-set! v 5 (if (> (string-length text) 0) (list text) '())))

(define (text-file-output-pending v)
  (if (>= (vector-length v) 27) (vector-ref v 26) '()))

(define (text-file-output-pending-append! v text)
  (when (and (> (string-length text) 0)
             (>= (vector-length v) 27))
    (vector-set! v 26 (cons text (vector-ref v 26)))
    (text-file-set-dirty! v #t)))

(define (text-file-output-pending-clear! v)
  (when (>= (vector-length v) 27)
    (vector-set! v 26 '())))

(define (text-file-output-port v)
  (and (>= (vector-length v) 28) (vector-ref v 27)))

(define (text-file-set-output-port! v port)
  (when (>= (vector-length v) 28)
    (vector-set! v 27 port)))

(define (text-file-output-prefix-pending? v)
  (and (>= (vector-length v) 29) (vector-ref v 28)))

(define (text-file-set-output-prefix-pending! v flag)
  (when (>= (vector-length v) 29)
    (vector-set! v 28 (and flag #t))))

(define (text-file-buffer-append! v text)
  (when (> (string-length text) 0)
    (vector-set! v 5 (cons text (vector-ref v 5)))
    (text-file-set-dirty! v #t)
    (text-file-output-pending-append! v text)))

;; *text-files* maps external names to immutable records
;; #(VERSION LINES LAST-PAIR).  Runtime updates replace the alist entry through
;; the state setter and bump VERSION so per-file line caches are invalidated,
;; including caches held by another view open on the same external name.  The
;; line list itself is a tail-extended shared view (LAST-PAIR points at its
;; final pair) to keep New_Line O(1).
(define (make-text-file-lines-record version lines)
  (vector version lines (and (pair? lines) (last-pair lines))))

(define (text-file-lines-record name)
  (let ((entry (assoc name *text-files*)))
    (and entry (cdr entry))))

(define (text-file-lines-record-version record)
  (vector-ref record 0))

(define (text-file-lines-record-lines record)
  (vector-ref record 1))

(define (text-file-replace-lines-record! name record)
  (let loop ((fs *text-files*) (acc '()))
    (cond
      ((null? fs)
       (state-set-text-files!
        (reverse (cons (cons name record) acc))))
      ((equal? (caar fs) name)
       (state-set-text-files!
        (append (reverse (cons (cons name record) acc)) (cdr fs))))
      (else (loop (cdr fs) (cons (car fs) acc))))))

(define (text-file-lines name)
  ;; Snapshot of the file's lines.  Callers may retain or mutate the result
  ;; without affecting the file model; use text-file-lines-view for the
  ;; shared read-only view.
  (let ((record (text-file-lines-record name)))
    (and record
         (let ((lines (text-file-lines-record-lines record)))
           (if (pair? lines) (append lines '()) lines)))))

(define (text-file-lines-view name)
  ;; Live view of the file's lines, shared with the file model.  It must be
  ;; treated as read-only and not retained across writes: New_Line extends it
  ;; in place.  Internal hot paths use this to stay linear.
  (let ((record (text-file-lines-record name)))
    (and record (text-file-lines-record-lines record))))

(define (text-file-set-lines! name lines)
  (let ((record (text-file-lines-record name)))
    (text-file-replace-lines-record!
     name
     (make-text-file-lines-record
      (if record (+ (text-file-lines-record-version record) 1) 0)
      lines))))

(define (last-pair xs)
  (if (null? (cdr xs)) xs (last-pair (cdr xs))))

(define (text-file-append-line! name line)
  (let ((record (text-file-lines-record name)))
    (if record
        (let* ((lines (text-file-lines-record-lines record))
               (cell (list line))
               (new-lines (if (null? lines) cell lines)))
          (when (pair? lines)
            (set-cdr! (vector-ref record 2) cell))
          (text-file-replace-lines-record!
           name
           (make-text-file-lines-record
            (+ (text-file-lines-record-version record) 1)
            new-lines)))
        (text-file-set-lines! name (list line)))))

(define (text-io-raise-mode-error! message)
  (raise (list 'ada-exception
               (predefined-exception 'mode_error)
               message)))

(define (text-file-require-input-mode! file where)
  (when (and (text-file? file)
             (not (= (text-file-mode file) 0)))
    (text-io-raise-mode-error!
     (string-append where " requires a file of mode In_File"))))

(define (text-file-require-output-mode! file where)
  (when (and (text-file? file)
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
     (text-file-set-dirty! file #t)
     (let* ((name (text-file-name file))
            (page-length (text-file-page-length file))
            (page-break? (and (> page-length 0)
                              (> (+ (text-file-line file) 1) page-length))))
       (text-file-append-line! name (text-file-buffer file))
       (text-file-set-buffer! file "")
       (text-file-output-pending-append! file "\n")
       (if page-break?
           (begin
             (text-file-append-line! name (string (integer->char 12)))
             (text-file-output-pending-append!
              file (string-append (string (integer->char 12)) "\n"))
             (text-file-set-page! file (+ (text-file-page file) 1))
             (text-file-set-line! file 1))
           (text-file-set-line! file (+ (text-file-line file) 1)))
       (text-file-set-col! file 1)))))

(define (strip-trailing-return line)
  (if (and (> (string-length line) 0)
           (char=? (string-ref line (- (string-length line) 1)) #\return))
      (substring line 0 (- (string-length line) 1))
      line))

(define (host-file-lines name)
  ;; Stream the host file in bounded chunks rather than materializing the
  ;; entire file as a character list plus a second full string.
  (if (not (file-exists? name))
      '()
      (let ((port (open-input-file name)))
        (let loop ((acc '()) (line-chars '()))
          (let ((chunk (read-string 8192 port)))
            (if (or (eof-object? chunk) (= (string-length chunk) 0))
                (begin
                  (close-input-port port)
                  (reverse
                   (if (null? line-chars)
                       acc
                       (cons (list->string (reverse line-chars)) acc))))
                (let scan ((cs (string->list chunk))
                           (a acc)
                           (lc line-chars))
                  (cond
                    ((null? cs) (loop a lc))
                    ((char=? (car cs) #\newline)
                     (let ((line (strip-trailing-return
                                  (list->string (reverse lc)))))
                       (scan (cdr cs) (cons line a) '())))
                    (else (scan (cdr cs) a (cons (car cs) lc)))))))))))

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

(define (text-file-output-append-line! file line)
  (let ((name (text-file-name file)))
    (text-file-append-line! name line)
    (text-file-output-pending-append! file (string-append line "\n"))
    (text-file-set-dirty! file #t)))

(define (text-file-close-output! file)
  (let ((port (text-file-output-port file)))
    (when port
      (close-output-port port)
      (text-file-set-output-port! file #f)))
  (text-file-output-pending-clear! file)
  (text-file-set-output-prefix-pending! file #f)
  (text-file-set-dirty! file #f))

(define (text-file-open-output! file name append?)
  ;; Out_File truncates immediately; Append_File defers opening the host port
  ;; until the first flush so the existing contents are preserved and only
  ;; written to the host once before later flushes append incrementally.
  (text-file-close-output! file)
  (text-file-output-pending-clear! file)
  (if append?
      (begin
        (text-file-set-output-port! file #f)
        (text-file-set-output-prefix-pending! file #t))
      (begin
        (text-file-set-output-port! file (open-output-file name))
        (text-file-set-output-prefix-pending! file #f)))
  (text-file-set-dirty! file #f))

(define (text-file-flush! file)
  (when (and (text-file-open? file)
             (eq? (text-file-kind file) 'file)
             (text-file-name file)
             (not (= (text-file-mode file) 0)))
    (let ((pending (text-file-output-pending file))
          (prefix? (text-file-output-prefix-pending? file)))
      (when (or (text-file-dirty? file)
                (pair? pending)
                prefix?)
        (let* ((name (text-file-name file))
               (existing (and prefix? (host-file-lines name)))
               (port (or (text-file-output-port file)
                         (let ((new-port (open-output-file name)))
                           (when existing
                             (for-each (lambda (line)
                                         (display line new-port)
                                         (newline new-port))
                                       existing))
                           (text-file-set-output-port! file new-port)
                           new-port))))
          (for-each (lambda (piece) (write-string piece port))
                    (reverse pending))
          (text-file-output-pending-clear! file)
          (text-file-set-output-prefix-pending! file #f)
          (flush-output-port port)
          (text-file-set-dirty! file #f))))))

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

(define (text-file-ensure-input-line-cache! file)
  (let* ((name (text-file-name file))
         (record (and name (text-file-lines-record name)))
         (version (and record (text-file-lines-record-version record)))
         (lines (and record (text-file-lines-record-lines record)))
         (head (if (pair? lines) lines '())))
    (unless (and (>= (vector-length file) 26)
                 (eq? (vector-ref file 19) head)
                 (equal? (vector-ref file 25) version)
                 (vector-ref file 20)
                 (vector-ref file 21))
      (let* ((lv (list->vector head))
             (n (vector-length lv))
             (starts (make-vector (+ n 1) 0)))
        (let loop ((k 0) (pos 0))
          (when (< k n)
            (let ((next (+ pos (string-length (vector-ref lv k)))))
              (if (= k (- n 1))
                  (vector-set! starts (+ k 1) next)
                  (begin
                    (vector-set! starts (+ k 1) (+ next 1))
                    (loop (+ k 1) (+ next 1)))))))
        (vector-set! file 19 head)
        (vector-set! file 20 lv)
        (vector-set! file 21 starts)
        (when (>= (vector-length file) 26)
          (vector-set! file 25 version))
        (when (>= (vector-length file) 25)
          (vector-set! file 23 #f)
          (vector-set! file 24 #f))))))

(define (text-file-line-index-for-offset starts n offset)
  ;; Largest k in [0,n] with starts[k] <= offset; callers cap the final line.
  (if (<= n 0)
      0
      (let loop ((lo 0) (hi n))
        (if (< lo hi)
            (let ((mid (quotient (+ lo hi 1) 2)))
              (if (<= (vector-ref starts mid) offset)
                  (loop mid hi)
                  (loop lo (- mid 1))))
            lo))))

(define (text-file-sync-position! file)
  (if (eq? (text-file-kind file) 'file)
      (begin
        (text-file-ensure-input-line-cache! file)
        (let* ((starts (vector-ref file 21))
               (n (- (vector-length starts) 1))
               (offset (text-file-input-offset file))
               (line-index (text-file-line-index-for-offset starts n offset)))
          (text-file-set-position!
           file (if (or (<= n 0) (< line-index n))
                    line-index
                    (- n 1)))))
      (text-file-set-position! file 0)))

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
      (let ((position (text-file-position file)))
        (text-file-ensure-input-line-cache! file)
        (let ((lines (vector-ref file 20))
              (starts (vector-ref file 21)))
          (when (>= position (vector-length lines))
            (raise (list 'ada-exception
                         (predefined-exception 'end_error)
                         "Get_Line: end of file")))
          (let ((line (vector-ref lines position))
                (new-position (+ position 1)))
            (text-file-set-position! file new-position)
            (text-file-set-input-offset! file (vector-ref starts new-position))
            line)))))

(define (text-file-line-chars file line-index)
  ;; Character vector for one input line, cached for the current line.  TR7
  ;; string-ref is O(index) for UTF-8 strings, so indexing a line string at a
  ;; growing column inside a scan would otherwise be quadratic.
  (text-file-ensure-input-line-cache! file)
  (unless (and (>= (vector-length file) 25)
               (vector-ref file 23)
               (= (vector-ref file 23) line-index)
               (vector-ref file 24))
    (let* ((lines (vector-ref file 20))
           (chars (list->vector
                   (string->list (vector-ref lines line-index)))))
      (vector-set! file 23 line-index)
      (vector-set! file 24 chars)))
  (vector-ref file 24))

(define (text-file-char-at-offset file offset)
  ;; Character at a joined-input offset, using the indexed line store.
  (text-file-ensure-input-line-cache! file)
  (let* ((starts (vector-ref file 21))
         (n (- (vector-length starts) 1)))
    (if (or (<= n 0)
            (>= offset (vector-ref starts n)))
        #f
        (let* ((k (text-file-line-index-for-offset starts n offset))
               (line-start (vector-ref starts k))
               (lines (vector-ref file 20))
               (line (vector-ref lines k))
               (line-len (string-length line)))
          (if (and (< k (- n 1))
                   (= offset (+ line-start line-len)))
              #\newline
              (let* ((col (- offset line-start))
                     (chars (text-file-line-chars file k)))
                (and (< col (vector-length chars))
                     (vector-ref chars col))))))))

(define (text-file-read-line-bounded! file max-length)
  ;; Read up to max-length characters of the current line, stopping at a line
  ;; or page terminator.  The file-backed path works over the indexed line
  ;; store instead of scanning a full joined string character by character.
  (text-file-require-input-mode! file "Get_Line")
  (if (eq? (text-file-kind file) 'standard-input)
      (let loop ((chars '()) (count 0))
        (cond
          ((>= count max-length) (list->string (reverse chars)))
          (else
           (let ((ch (text-file-input-char file)))
             (cond
               ((not ch)
                (if (text-file-file-terminator? file)
                    (raise (list 'ada-exception
                                 (predefined-exception 'end_error)
                                 "Get_Line: end of file"))
                    (begin
                      (text-file-set-file-terminator! file #t)
                      (text-file-sync-position! file)
                      (list->string (reverse chars)))))
               ((or (char=? ch #\newline)
                    (char=? ch (integer->char 12)))
                (list->string (reverse chars)))
               (else (loop (cons ch chars) (+ count 1))))))))
      (let ((start (text-file-input-offset file)))
        (text-file-ensure-input-line-cache! file)
        (let* ((starts (vector-ref file 21))
               (n-lines (- (vector-length starts) 1))
               (total (if (> (vector-length starts) 0)
                          (vector-ref starts n-lines) 0)))
          (cond
            ((or (<= n-lines 0) (>= start total))
             (if (text-file-file-terminator? file)
                 (raise (list 'ada-exception
                              (predefined-exception 'end_error)
                              "Get_Line: end of file"))
                 (begin
                   (text-file-set-file-terminator! file #t)
                   (text-file-sync-position! file)
                   "")))
            (else
             (let* ((k (text-file-line-index-for-offset starts n-lines start))
                    (line-start (vector-ref starts k))
                    (lines (vector-ref file 20))
                    (line (vector-ref lines k))
                    (line-len (string-length line))
                    (start-col (- start line-start))
                    (chars (text-file-line-chars file k)))
               (let scan ((col start-col) (count 0))
                 (cond
                   ((>= count max-length)
                    (text-file-set-input-offset! file (+ line-start col))
                    (text-file-set-col! file
                                        (+ (text-file-col file) count))
                    (text-file-sync-position! file)
                    (substring line start-col col))
                   ((>= col line-len)
                    (if (< k (- n-lines 1))
                        ;; Virtual newline at the end of a non-final line.
                        (begin
                          (text-file-set-input-offset!
                           file (+ line-start line-len 1))
                          (text-file-set-line!
                           file (+ (text-file-line file) 1))
                          (text-file-set-col! file 1)
                          (text-file-sync-position! file)
                          (substring line start-col col))
                        ;; End of the final line (no trailing newline).
                        (begin
                          (text-file-set-file-terminator! file #t)
                          (text-file-set-input-offset!
                           file (+ line-start line-len))
                          (text-file-set-col! file
                                              (+ (text-file-col file) count))
                          (text-file-sync-position! file)
                          (substring line start-col col))))
                   ((char=? (vector-ref chars col) (integer->char 12))
                    (let ((next-offset
                           (+ line-start col 1
                              (if (and (= (+ col 1) line-len)
                                       (< k (- n-lines 1)))
                                  1 0))))
                      (text-file-set-input-offset! file next-offset)
                      (text-file-set-page!
                       file (+ (text-file-page file) 1))
                      (text-file-set-line! file 1)
                      (text-file-set-col! file 1)
                      (text-file-sync-position! file)
                      (substring line start-col col)))
                   (else (scan (+ col 1) (+ count 1))))))))))))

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

(define (text-file-record-unread! file offset line page col)
  (when (>= (vector-length file) 19)
    (vector-set! file 15 offset)
    (vector-set! file 16 line)
    (vector-set! file 17 page)
    (vector-set! file 18 col)))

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
     (let* ((offset (text-file-input-offset file))
            (ch (text-file-char-at-offset file offset)))
       (if ch
           (let* ((next-offset
                   (if (and (char=? ch (integer->char 12))
                            (let ((next (text-file-char-at-offset
                                         file (+ offset 1))))
                              (and next (char=? next #\newline))))
                       (+ offset 2)
                       (+ offset 1)))
                  (prev-line (text-file-line file))
                  (prev-page (text-file-page file))
                  (prev-col (text-file-col file)))
             (text-file-set-input-offset! file next-offset)
             (text-file-advance-input-position! file ch)
             (text-file-record-unread! file offset prev-line prev-page prev-col)
             ch)
           #f)))))

(define (text-file-unread-char file)
  (if (eq? (text-file-kind file) 'standard-input)
      (when (> *standard-input-offset* 0)
        (state-set-standard-input-offset! (- *standard-input-offset* 1)))
      (let ((previous (and (>= (vector-length file) 19)
                           (vector-ref file 15))))
        (when previous
          (vector-set! file 8 previous)
          (when (< previous (text-file-input-total-length file))
            (text-file-set-file-terminator! file #f))
          (text-file-set-line! file (vector-ref file 16))
          (text-file-set-page! file (vector-ref file 17))
          (text-file-set-col! file (vector-ref file 18))
          (vector-set! file 15 #f)))))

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

(define (ada-decimal-token-bounds-ok? token start len)
  (let* ((body (substring token start len))
         (body-len (string-length body))
         (e-pos (string-find-exponent body))
         (mantissa (if e-pos (substring body 0 e-pos) body))
         (exp-text (if e-pos (substring body (+ e-pos 1) body-len) "")))
    (and (or (not e-pos) (parse-exponent-value exp-text))
         (let ((mantissa-len (string-length mantissa)))
           (let loop ((i 0) (digits 0))
             (cond
               ((>= i mantissa-len) (<= digits max-numeric-digit-length))
               (else
                (let ((ch (string-ref mantissa i)))
                  (if (and (char>=? ch #\0) (char<=? ch #\9))
                      (if (>= digits max-numeric-digit-length)
                          #f
                          (loop (+ i 1) (+ digits 1)))
                      (loop (+ i 1) digits))))))))))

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
        (and (> len 0)
             (<= len max-numeric-token-length)
             (if hash
                 (let* ((base-text (substring body 0 hash))
                        (base (and (<= (string-length base-text) 32)
                                   (string->number base-text)))
                        (rest (substring body (+ hash 1) (string-length body)))
                        (end (let loop ((i 0))
                               (cond ((>= i (string-length rest)) i)
                                     ((char=? (string-ref rest i) #\#) i)
                                     (else (loop (+ i 1))))))
                        (digits (substring rest 0 end))
                        (value (and base
                                    (<= (string-length digits)
                                        max-numeric-digit-length)
                                    (string->number digits base))))
                   (if (and value negative?) (- value)
                       (if negative? #f value)))
                 (let ((value (and (ada-decimal-token-bounds-ok?
                                    token start len)
                                   (string->number token))))
                   (if value value #f)))))))

(define (numeric-digit-value ch base)
  (cond
    ((and (char>=? ch #\0) (char<=? ch #\9))
     (let ((d (- (char->integer ch) (char->integer #\0))))
       (and (< d base) d)))
    ((or (and (char>=? ch #\a) (char<=? ch #\f))
         (and (char>=? ch #\A) (char<=? ch #\F)))
     (let ((d (+ 10 (- (char->integer (char-downcase ch))
                        (char->integer #\a)))))
       (and (< d base) d)))
    (else #f)))

(define (numeric-digits-value str base)
  (let ((len (string-length str)))
    (let loop ((i 0) (value 0) (any? #f))
      (cond
        ((= i len) (and any? value))
        ((char=? (string-ref str i) #\_)
         (and (> i 0)
              (< (+ i 1) len)
              (not (char=? (string-ref str (- i 1)) #\_))
              (not (char=? (string-ref str (+ i 1)) #\_))
              (numeric-digit-value (string-ref str (- i 1)) base)
              (numeric-digit-value (string-ref str (+ i 1)) base)
              (loop (+ i 1) value any?)))
        (else
         (let ((d (numeric-digit-value (string-ref str i) base)))
           (and d (loop (+ i 1) (+ (* value base) d) #t))))))))

(define (string-find-char str ch start)
  (let ((len (string-length str)))
    (let loop ((i start))
      (cond ((>= i len) #f)
            ((char=? (string-ref str i) ch) i)
            (else (loop (+ i 1)))))))

(define (string-find-exponent str)
  (let ((len (string-length str)))
    (let loop ((i 0))
      (cond ((>= i len) #f)
            ((or (char=? (string-ref str i) #\e)
                 (char=? (string-ref str i) #\E))
             i)
            (else (loop (+ i 1)))))))

(define (parse-bounded-decimal-digits str limit)
  ;; Parse non-negative decimal digits with Ada underscore rules, returning #f
  ;; as soon as the magnitude would exceed limit (before any bignum growth).
  (let ((len (string-length str)))
    (let loop ((i 0) (value 0) (any? #f) (prev-digit? #f))
      (cond
        ((= i len) (and any? value))
        ((char=? (string-ref str i) #\_)
         (and prev-digit?
              (< (+ i 1) len)
              (let ((d (numeric-digit-value (string-ref str (+ i 1)) 10)))
                (and d (loop (+ i 1) value any? #f)))))
        (else
         (let ((d (numeric-digit-value (string-ref str i) 10)))
           (and d
                (let ((next (+ (* value 10) d)))
                  (and (<= next limit)
                       (loop (+ i 1) next #t #t))))))))))

(define (parse-exponent-value str)
  (if (= (string-length str) 0)
      0
      (let* ((first (string-ref str 0))
             (negative? (char=? first #\-))
             (positive? (char=? first #\+))
             (start (if (or negative? positive?) 1 0)))
        (if (>= start (string-length str))
            #f
            (let ((digits (parse-bounded-decimal-digits
                           (substring str start (string-length str))
                           max-numeric-exponent)))
              (and digits
                   (if negative? (- digits) digits)))))))

(define (bounded-numeric-digits-value str base)
  (and (<= (string-length str) max-numeric-digit-length)
       (numeric-digits-value str base)))

(define (scaled-integer-value sig exp-adjust base kind)
  (cond
    ((or (not (integer? exp-adjust))
         (> (abs exp-adjust) max-numeric-exponent))
     #f)
    ((>= exp-adjust 0)
     (* sig (expt base exp-adjust)))
    (else
     (let ((denom (expt base (- exp-adjust))))
       (if (eq? kind 'integer)
           (and (= (modulo sig denom) 0) (quotient sig denom))
           (/ (inexact sig) (inexact denom)))))))

(define (parse-based-literal body delimiter-pos kind)
  (let* ((delimiter (string-ref body delimiter-pos))
         (base-text (substring body 0 delimiter-pos))
         (base (and (<= (string-length base-text) 32)
                    (numeric-digits-value base-text 10)))
         (close (string-find-char body delimiter (+ delimiter-pos 1))))
    (and base (>= base 2) (<= base 16) close
         (let* ((num-text (substring body (+ delimiter-pos 1) close))
                (dot (string-find-char num-text #\. 0))
                (int-text (if dot (substring num-text 0 dot) num-text))
                (frac-text (if dot
                               (substring num-text (+ dot 1)
                                          (string-length num-text))
                               #f))
                (int-val (and (> (string-length int-text) 0)
                              (bounded-numeric-digits-value int-text base)))
                (frac-len (if frac-text (string-length frac-text) 0))
                (frac-val (and frac-text
                               (> frac-len 0)
                               (bounded-numeric-digits-value frac-text base)))
                (exp-part (substring body (+ close 1) (string-length body)))
                (exp (cond
                       ((= (string-length exp-part) 0) 0)
                       ((or (char=? (string-ref exp-part 0) #\e)
                            (char=? (string-ref exp-part 0) #\E))
                        (parse-exponent-value
                         (substring exp-part 1 (string-length exp-part))))
                       (else #f))))
           (and int-val
                (if dot frac-val #t)
                exp
                (let ((sig (if dot
                               (+ (* int-val (expt base frac-len)) frac-val)
                               int-val)))
                  (scaled-integer-value sig (- exp frac-len) base kind)))))))

(define (parse-decimal-literal body kind)
  (let* ((e-pos (string-find-exponent body))
         (mantissa (if e-pos (substring body 0 e-pos) body))
         (exp-text (if e-pos
                       (substring body (+ e-pos 1) (string-length body))
                       ""))
         (dot (string-find-char mantissa #\. 0))
         (int-text (if dot (substring mantissa 0 dot) mantissa))
         (frac-text (if dot
                        (substring mantissa (+ dot 1) (string-length mantissa))
                        #f))
         (int-len (string-length int-text))
         (int-val (cond ((> int-len 0)
                         (bounded-numeric-digits-value int-text 10))
                        (dot 0)
                        (else #f)))
         (frac-len (if frac-text (string-length frac-text) 0))
         (frac-val (and frac-text
                        (> frac-len 0)
                        (bounded-numeric-digits-value frac-text 10)))
         (exp (parse-exponent-value exp-text)))
    (and int-val
         (if dot frac-val #t)
         exp
         (let ((sig (if dot
                        (+ (* int-val (expt 10 frac-len)) frac-val)
                        int-val)))
           (scaled-integer-value sig (- exp frac-len) 10 kind)))))

(define (parse-ada-numeric-literal token kind)
  (let* ((len (string-length token))
         (negative? (and (> len 0) (char=? (string-ref token 0) #\-)))
         (positive? (and (> len 0) (char=? (string-ref token 0) #\+)))
         (start (if (or negative? positive?) 1 0)))
    (and (> len start)
         (let* ((body (substring token start len))
                (bhash (string-find-char body #\# 0))
                (bcolon (string-find-char body #\: 0))
                (delimiter-pos
                 (cond ((and bhash bcolon) (min bhash bcolon))
                       (bhash bhash)
                       (bcolon bcolon)
                       (else #f)))
                (magnitude
                 (if delimiter-pos
                     (parse-based-literal body delimiter-pos kind)
                     (parse-decimal-literal body kind))))
           (and magnitude
                (if negative? (- magnitude) magnitude))))))

(define (numeric-char-next-state ch state delim kind)
  (let ((digit? (and (char>=? ch #\0) (char<=? ch #\9)))
        (hex? (or (and (char>=? ch #\0) (char<=? ch #\9))
                  (and (char>=? (char-downcase ch) #\a)
                       (char<=? (char-downcase ch) #\f)))))
    (case state
      ((start)
       (cond (digit? 'int)
             ((or (char=? ch #\+) (char=? ch #\-)) 'sign)
             (else #f)))
      ((sign)
       (and digit? 'int))
      ((int)
       (cond (digit? 'int)
             ((char=? ch #\_) 'int)
             ((or (char=? ch #\#) (char=? ch #\:)) 'base)
             ((char=? ch #\.) (if (eq? kind 'integer) #f 'frac))
             ((or (char=? ch #\e) (char=? ch #\E)) 'exp-sign)
             (else #f)))
      ((frac)
       (cond (digit? 'frac)
             ((char=? ch #\_) 'frac)
             ((or (char=? ch #\e) (char=? ch #\E)) 'exp-sign)
             (else #f)))
      ((base)
       (cond (hex? 'base-digits)
             ((char=? ch #\.) (if (eq? kind 'integer) #f 'base-frac))
             (else #f)))
      ((base-digits)
       (cond (hex? 'base-digits)
             ((char=? ch #\_) 'base-digits)
             ((and (or (char=? ch #\#) (char=? ch #\:))
                   (equal? delim ch))
              'base-after)
             ((char=? ch #\.) (if (eq? kind 'integer) #f 'base-frac))
             (else #f)))
      ((base-frac)
       (cond (hex? 'base-frac)
             ((char=? ch #\_) 'base-frac)
             ((and (or (char=? ch #\#) (char=? ch #\:))
                   (equal? delim ch))
              'base-after)
             (else #f)))
      ((base-after)
       (cond ((or (char=? ch #\e) (char=? ch #\E)) 'exp-sign)
             (else #f)))
      ((exp-sign)
       (cond (digit? 'exp-digits)
             ((or (char=? ch #\+) (char=? ch #\-)) 'exp-start)
             (else #f)))
      ((exp-start)
       (and digit? 'exp-digits))
      ((exp-digits)
       (cond (digit? 'exp-digits)
             ((char=? ch #\_) 'exp-digits)
             (else #f)))
      (else #f))))

(define (read-numeric-token file kind)
  (let loop ((state 'start) (delim #f) (previous #f) (chars '()) (count 0))
    (let ((ch (text-file-input-char file)))
      (if (not ch)
          (list->string (reverse chars))
          (let* ((delimiter-ch? (and (or (char=? ch #\#) (char=? ch #\:))
                                     (memq state '(int))))
                 (delim (if delimiter-ch? ch delim))
                 (next
                  (cond
                    ((and (char=? ch #\_)
                          (or (not previous)
                              (char=? previous #\_)))
                     #f)
                    (else
                     (numeric-char-next-state ch state delim kind))))
                 (next (if (and next (char=? ch #\_))
                           (if (memq state '(exp-sign exp-start)) #f state)
                           next)))
            (if next
                (if (>= count max-numeric-token-length)
                    (raise (list 'ada-exception *data-error*
                                 "numeric input too long"))
                    (loop next delim ch (cons ch chars) (+ count 1)))
                (begin
                  (text-file-unread-char file)
                  (list->string (reverse chars)))))))))

(define (trim-numeric-field token)
  (let* ((len (string-length token))
         (start (let loop ((i 0))
                  (cond ((>= i len) i)
                        ((or (char=? (string-ref token i) #\space)
                             (char=? (string-ref token i) #\tab))
                         (loop (+ i 1)))
                        (else i))))
         (end (let loop ((i len))
                (cond ((<= i start) i)
                      ((or (char=? (string-ref token (- i 1)) #\space)
                           (char=? (string-ref token (- i 1)) #\tab))
                       (loop (- i 1)))
                      (else i)))))
    (substring token start end)))

(define (numeric-get-token-value token kind)
  (let ((value (and (> (string-length token) 0)
                    (parse-ada-numeric-literal token kind))))
    
    (cond
      ((not value)
       (raise (list 'ada-exception *data-error*
                    "invalid numeric input")))
      ((and (eq? kind 'integer)
            (or (string-find-char token #\. 0)
                (not (integer? value))))
       (raise (list 'ada-exception *data-error*
                    "invalid numeric input")))
      (else value))))

(define (text-input-number file . optional)
  (let* ((width (if (and (pair? optional) (number? (car optional)))
                    (car optional)
                    0))
         (kind (cond ((and (pair? optional) (pair? (cdr optional)))
                      (cadr optional))
                     ((and (pair? optional) (symbol? (car optional)))
                      (car optional))
                     (else 'integer))))
    (if (> width 0)
        (let loop ((n 0) (chars '()) (hit-end? #f))
          (cond
            ((or (= n width) hit-end?)
             (let ((token (trim-numeric-field
                           (list->string (reverse chars)))))
               (numeric-get-token-value token kind)))
            (else
             (let ((ch (text-file-input-char file)))
               (cond
                 ((not ch)
                  (if (null? chars)
                      #f
                      (loop n chars #t)))
                 ((and (= n 0) (null? chars)
                       (char=? ch (integer->char 12)))
                  (let ((next (text-file-input-char file)))
                    (when (and next (not (char=? next #\newline)))
                      (text-file-unread-char file)))
                  (loop n chars #f))
                 ((or (char=? ch #\newline)
                      (char=? ch (integer->char 12)))
                  (text-file-unread-char file)
                  (loop n chars #t))
                 (else
                  (loop (+ n 1) (cons ch chars) #f)))))))
        (let skip ()
          (let ((ch (text-file-input-char file)))
            (cond
              ((not ch) #f)
              ((or (char=? ch #\space) (char=? ch #\tab)
                   (char=? ch #\newline)
                   (char=? ch (integer->char 12)))
               (skip))
              (else
               (text-file-unread-char file)
               (let ((token (read-numeric-token file kind)))
                 (numeric-get-token-value token kind)))))))))

))
