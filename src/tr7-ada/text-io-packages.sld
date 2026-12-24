;;; Ada.Text_IO and child package installers.
(define-library (tr7-ada text-io-packages)
  (export install-text-io-child-packages!
          install-text-io-package!
          reset-text-io-open-files!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (only (tr7-ada util) ada-internal-error caddr)
          (only (tr7-ada state) *current-error-file* *current-input-file* *current-output-file* *open-text-output-files* *text-files* state-set-current-error-file! state-set-open-text-output-files! state-set-current-input-file! state-set-current-output-file! state-set-text-files!)
          (only (tr7-ada values) builtin exact-integer-value? location-get make-cell make-exception-object max-integer predefined-exception)
          (only (tr7-ada types) enum-value-index make-enum-type make-enum-value make-scalar-type value->string-for-output)
          (only (tr7-ada env) define-object! define-proc! define-type! lookup-object lookup-type make-frame mirror-package! register-package-frame!)
          (only (tr7-ada text-io-model) host-file-lines host-write-text-file join-lines make-text-file text-file-buffer text-file-buffer-append! text-file-char-at-offset text-file-close-output! text-file-col text-file-file-terminator? text-file-flush! text-file-input-char text-file-input-offset text-file-input-total-length text-file-kind text-file-line text-file-line-length text-file-lines text-file-lines-view text-file-mode text-file-name text-file-new-line! text-file-open-output! text-file-open? text-file-output-append-line! text-file-page text-file-page-length text-file-position text-file-put! text-file-require-input-mode! text-file-set-buffer! text-file-set-col! text-file-set-file-terminator! text-file-set-dirty! text-file-set-input-offset! text-file-set-input-text! text-file-set-input-text-lazy! text-file-set-kind! text-file-set-line! text-file-set-line-length! text-file-set-lines! text-file-set-mode! text-file-set-name! text-file-set-open! text-file-set-page! text-file-set-page-length! text-file-set-position! text-file-sync-position! text-file-unread-char text-file? text-io-new-line-args text-io-output-text! text-io-value-equal?)
          )
  (begin

(define (reset-text-io-open-files!)
  (state-set-open-text-output-files! '()))

(define (register-open-output-file! file)
  (unless (memq file *open-text-output-files*)
    (state-set-open-text-output-files!
     (cons file *open-text-output-files*))))

(define (unregister-open-output-file! file)
  (state-set-open-text-output-files!
   (let loop ((fs *open-text-output-files*))
     (cond ((null? fs) '())
           ((eq? (car fs) file) (loop (cdr fs)))
           (else (cons (car fs) (loop (cdr fs))))))))

(define (require-open-text-file file where)
  (unless (and (text-file? file) (text-file-open? file))
    (raise (list 'ada-exception
                 (predefined-exception 'status_error)
                 (string-append where ": file is not open"))))
  file)

(define (require-open-input-text-file file where)
  (require-open-text-file file where)
  (when (and (text-file? file) (not (= (text-file-mode file) 0)))
    (raise (list 'ada-exception
                 (predefined-exception 'mode_error)
                 (string-append where ": file is not open for input"))))
  file)

(define (require-open-output-text-file file where)
  (require-open-text-file file where)
  (when (and (text-file? file) (= (text-file-mode file) 0))
    (raise (list 'ada-exception
                 (predefined-exception 'mode_error)
                 (string-append where ": file is not open for output"))))
  file)

(define (set-input-line! file target)
  (let* ((total (text-file-input-total-length file))
         (offset (text-file-input-offset file))
         (char-at (lambda (i)
                    (and (>= i 0) (< i total)
                         (text-file-char-at-offset file i))))
         ;; Locate the start of the current page so Set_Line can move
         ;; backward within a page as well as forward across page breaks.
         (page-break
          (let loop ((i (- offset 1)) (last #f))
            (cond ((< i 0) last)
                  ((let ((ch (char-at i)))
                     (and ch (char=? ch (integer->char 12)))) i)
                  (else (loop (- i 1) last)))))
         (start
          (if page-break
              (if (and (< (+ page-break 1) total)
                       (let ((ch (char-at (+ page-break 1))))
                         (and ch (char=? ch #\newline))))
                  (+ page-break 2)
                  (+ page-break 1))
              0))
         (start-page (if page-break (text-file-page file) 1)))
    (let loop ((i start) (line 1) (page start-page))
      (cond
        ((>= i total)
         (raise (list 'ada-exception
                      (predefined-exception 'end_error)
                      "Set_Line: line not found")))
        ((= line target)
         (text-file-set-input-offset! file i)
         (text-file-set-line! file line)
         (text-file-set-page! file page)
         (text-file-set-col! file 1)
         (text-file-sync-position! file)
         #t)
        ((let ((ch (char-at i)))
           (and ch (char=? ch #\newline)))
         (loop (+ i 1) (+ line 1) page))
        ((let ((ch (char-at i)))
           (and ch (char=? ch (integer->char 12))))
         (let ((j (if (and (< (+ i 1) total)
                           (let ((ch (char-at (+ i 1))))
                             (and ch (char=? ch #\newline))))
                      (+ i 2) (+ i 1))))
           (loop j 1 (+ page 1))))
        (else (loop (+ i 1) line page))))))

(define (set-input-col! file target)
  (if (= (text-file-col file) target)
      #t
      (let loop ()
        (let ((col (text-file-col file)))
          (if (= col target)
              (let ((ch (text-file-input-char file)))
                (cond
                  ((not ch)
                   (raise (list 'ada-exception
                                (predefined-exception 'end_error)
                                "Set_Col: file terminator")))
                  ((or (char=? ch #\newline)
                       (char=? ch (integer->char 12)))
                   (loop))
                  (else
                   (text-file-unread-char file)
                   (text-file-sync-position! file)
                   #t)))
              (if (text-file-input-char file)
                  (loop)
                  (raise (list 'ada-exception
                               (predefined-exception 'end_error)
                               "Set_Col: file terminator"))))))))

(define (install-text-io-package! env)
  (let* ((frame (make-frame))
         (file-type (list 'file-type 'ada.text_io.file_type))
         (count-type (make-scalar-type 'count 'integer 0 max-integer))
         (mode-type (make-enum-type 'file_mode
                                    '(in_file out_file append_file)))
         (type-set-type (make-enum-type 'type_set
                                        '(lower_case upper_case))))
    (define-type! 'file_type file-type (list frame))
    (define-type! 'count count-type (list frame))
    (define-type! 'positive_count
                 (make-scalar-type 'positive_count 'integer 1 max-integer)
                 (list frame))
    (define-type! 'field
                 (make-scalar-type 'field 'integer 0 max-integer)
                 (list frame))
    (define-type! 'number_base
                 (make-scalar-type 'number_base 'integer 2 16)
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
    (define-type! 'type_set type-set-type (list frame))
    (define-object! 'unbounded (make-cell count-type #f 0) (list frame))
    (define-object! 'lower_case
                    (make-cell type-set-type #f (make-enum-value type-set-type 0))
                    (list frame))
    (define-object! 'upper_case
                    (make-cell type-set-type #f (make-enum-value type-set-type 1))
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
      (state-set-current-output-file! stdout)
      (state-set-current-error-file! stderr)
      (state-set-current-input-file! stdin)
      (define-proc!
       'set_input
       (builtin "ada.text_io.set_input"
                (lambda (args)
                  (require-open-input-text-file (car args) "Set_Input")
                  (state-set-current-input-file! (car args))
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
                  (require-open-output-text-file (car args) "Set_Output")
                  (state-set-current-output-file! (car args))
                  #f))
       (list frame))
      (define-proc!
       'set_error
       (builtin "ada.text_io.set_error"
                (lambda (args)
                  (require-open-output-text-file (car args) "Set_Error")
                  (state-set-current-error-file! (car args))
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
                       (_ (when (text-file-open? file)
                            (raise (list 'ada-exception
                                         (predefined-exception 'status_error)
                                         "Create: file is already open"))))
                       (mode (if (>= (length args) 2)
                                 (cadr args)
                                 (make-enum-value mode-type 1)))
                       (name-value (if (>= (length args) 3)
                                       (caddr args) "tr7_text_io.tmp"))
                       (name (if (string? name-value)
                                 name-value
                                 "tr7_text_io.tmp"))
                       (mode-index (enum-value-index mode)))
                  (text-file-set-name! file name)
                  (text-file-set-mode! file mode-index)
                  (text-file-set-open! file #t)
                  (when (not (= mode-index 0))
                    (register-open-output-file! file))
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
                  (if (= mode-index 0)
                      (host-write-text-file name '() "")
                      (text-file-open-output! file name #f))
                  (text-file-set-dirty! file #f)
                  #f)))
     (list frame))
    (define-proc!
     'open
     (builtin "ada.text_io.open"
              (lambda (args)
                (let* ((file (car args))
                       (_ (when (text-file-open? file)
                            (raise (list 'ada-exception
                                         (predefined-exception 'status_error)
                                         "Open: file is already open"))))
                       (mode (cadr args))
                       (name (caddr args))
                       (mode-index (enum-value-index mode)))
                  (if (not (file-exists? name))
                      (raise (list 'ada-exception
                                   (location-get
                                    (lookup-object 'name_error (list frame)))
                                   "Open: file does not exist")))
                  (when (= mode-index 0)
                    (for-each
                     (lambda (f)
                       (when (and (text-file? f)
                                  (text-file-open? f)
                                  (equal? (text-file-name f) name)
                                  (not (= (text-file-mode f) 0)))
                         (text-file-flush! f)))
                     *open-text-output-files*))
                  (let ((lines (if (= mode-index 0)
                                   (host-file-lines name)
                                   (if (= mode-index 2)
                                       (host-file-lines name)
                                       '()))))
                    (text-file-set-name! file name)
                    (text-file-set-mode! file mode-index)
                    (text-file-set-open! file #t)
                    (if (= mode-index 0)
                        (unregister-open-output-file! file)
                        (register-open-output-file! file))
                    (when (= mode-index 2)
                      (register-open-output-file! file))
                    (text-file-set-position!
                     file (if (= mode-index 0) 0 (length lines)))
                    (text-file-set-buffer! file "")
                    (text-file-set-lines! name lines)
                    (text-file-set-line-length! file 0)
                    (text-file-set-page-length! file 0)
                  (text-file-set-page! file 1)
                  (text-file-set-line! file 1)
                  (text-file-set-col! file 1)
                    (if (= mode-index 0)
                        (text-file-set-input-text-lazy! file)
                        (text-file-set-input-text! file ""))
                    (text-file-set-input-offset! file 0)
                    (if (= mode-index 0)
                        (begin
                          (text-file-close-output! file)
                          (text-file-set-dirty! file #f))
                        (begin
                          (text-file-open-output! file name (= mode-index 2))
                          (text-file-set-dirty! file (= mode-index 2))))
                    #f))))
     (list frame))
    (define-proc!
     'close
     (builtin "ada.text_io.close"
              (lambda (args)
                (let ((file (require-open-text-file (car args) "Close")))
                  (text-file-flush! file)
                  (text-file-close-output! file)
                  (text-file-set-open! file #f)
                  (unregister-open-output-file! file)
                  (when (eq? file *current-output-file*)
                    (state-set-current-output-file!
                     (location-get
                      (lookup-object 'standard_output (list frame)))))
                  (when (eq? file *current-input-file*)
                    (state-set-current-input-file!
                     (location-get
                      (lookup-object 'standard_input (list frame)))))
                  (when (eq? file *current-error-file*)
                    (state-set-current-error-file!
                     (location-get
                      (lookup-object 'standard_error (list frame)))))
                  #f)))
     (list frame))
    (define-proc!
     'delete
     (builtin "ada.text_io.delete"
              (lambda (args)
                (let ((file (require-open-text-file (car args) "Delete")))
                  (text-file-close-output! file)
                  (when (text-file-name file)
                    (when (file-exists? (text-file-name file))
                      (delete-file (text-file-name file)))
                    (state-set-text-files! (let loop ((fs *text-files*))
                            (cond ((null? fs) '())
                                  ((equal? (car (car fs))
                                           (text-file-name file))
                                   (cdr fs))
                                  (else (cons (car fs) (loop (cdr fs))))))))
                  (text-file-set-open! file #f)
                  (unregister-open-output-file! file)
                  #f)))
     (list frame))
    (define-proc!
     'mode
     (builtin "ada.text_io.mode"
              (lambda (args)
                (let ((file (require-open-text-file (car args) "Mode")))
                  (make-enum-value mode-type
                                   (text-file-mode file)))))
     (list frame))
    (define-proc!
     'name
     (builtin "ada.text_io.name"
              (lambda (args)
                (let ((file (require-open-text-file (car args) "Name")))
                  (or (text-file-name file) ""))))
     (list frame))
    (define-proc!
     'form
     (builtin "ada.text_io.form"
              (lambda (args)
                (require-open-text-file (car args) "Form")
                ""))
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
                          (begin
                            (require-open-output-text-file file "Put")
                            (text-file-put! file text) #f)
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
                  (when file
                    (require-open-output-text-file file "Put_Line"))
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
                  (when file
                    (require-open-output-text-file file "New_Line"))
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
                (let* ((explicit (and (pair? args)
                                      (text-file? (car args))
                                      (car args)))
                       (file (or explicit *current-input-file*))
                       (rest (if explicit (cdr args) args))
                       (count (if (and (pair? rest)
                                       (number? (car rest)))
                                  (car rest) 1)))
                  (require-open-input-text-file file "Skip_Line")
                  (let loop ((remaining count))
                    (when (> remaining 0)
                      (let ((total (text-file-input-total-length file)))
                        (when (and (>= (text-file-input-offset file) total)
                                   (text-file-file-terminator? file))
                          (raise (list 'ada-exception
                                       (predefined-exception 'end_error)
                                       "Skip_Line: file terminator"))))
                      (let skip ()
                        (let ((ch (text-file-input-char file)))
                          (cond
                            ((not ch)
                             (text-file-set-file-terminator! file #t)
                             (text-file-set-page! file
                                                  (+ (text-file-page file) 1))
                             (text-file-set-line! file 1)
                             (text-file-set-col! file 1)
                             (text-file-sync-position! file))
                            ((char=? ch #\newline)
                             (let ((next (text-file-input-char file)))
                               (cond
                                 ((not next)
                                  (text-file-set-file-terminator! file #t)
                                  (text-file-sync-position! file))
                                 ((char=? next (integer->char 12))
                                  (text-file-sync-position! file))
                                 (else
                                  (text-file-unread-char file)
                                  (text-file-sync-position! file)))))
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
     'end_of_line
     (builtin "ada.text_io.end_of_line"
              (lambda (args)
                (let ((file (if (pair? args) (car args)
                                *current-input-file*)))
                  (require-open-input-text-file file "End_Of_Line")
                  (if (and (text-file? file)
                           (eq? (text-file-kind file) 'file))
                      (let ((ch (text-file-char-at-offset
                                 file (text-file-input-offset file))))
                        (or (not ch)
                            (char=? ch #\newline)
                            (char=? ch (integer->char 12))))
                      #f))))
     (list frame))
    (define-proc!
     'flush
     (builtin "ada.text_io.flush"
              (lambda (args)
                (let ((file (if (pair? args) (car args)
                                *current-output-file*)))
                  (text-file-flush! file)
                  #f)))
     (list frame))
    (define-proc!
     'end_of_file
     (builtin "ada.text_io.end_of_file"
              (lambda (args)
                (let ((file (if (pair? args) (car args)
                                *current-input-file*)))
                  (require-open-input-text-file file "End_Of_File")
                  (if (and (text-file? file)
                           (eq? (text-file-kind file) 'file))
                      (let ((total (text-file-input-total-length file))
                            (offset (text-file-input-offset file)))
                        (if (>= offset total)
                            #t
                            (let loop ((i offset))
                              (cond
                                ((>= i total) #t)
                                (else
                                 (let ((ch (text-file-char-at-offset file i)))
                                   (cond
                                     ((not ch) #t)
                                     ((or (char=? ch #\newline)
                                          (char=? ch (integer->char 12)))
                                      (loop (+ i 1)))
                                     (else #f))))))))
                      #f))))
     (list frame))
    (define-proc!
     'line_length
     (builtin "ada.text_io.line_length"
              (lambda (args)
                (let ((file (if (and (pair? args) (text-file? (car args)))
                                (car args) *current-output-file*)))
                  (require-open-output-text-file file "Line_Length")
                  (text-file-line-length file))))
     (list frame))
    (define-proc!
     'page_length
     (builtin "ada.text_io.page_length"
              (lambda (args)
                (let ((file (if (and (pair? args) (text-file? (car args)))
                                (car args) *current-output-file*)))
                  (require-open-output-text-file file "Page_Length")
                  (text-file-page-length file))))
     (list frame))
    (define-proc!
     'set_line_length
     (builtin "ada.text_io.set_line_length"
              (lambda (args)
                (let* ((explicit (and (pair? args)
                                      (text-file? (car args))
                                      (car args)))
                       (file (or explicit *current-output-file*))
                       (to (if explicit (cadr args) (car args))))
                  (require-open-output-text-file file "Set_Line_Length")
                  (when (or (not (exact-integer-value? to))
                            (< to 0) (> to max-integer))
                    (raise (list 'ada-exception
                                 (predefined-exception 'constraint_error)
                                 "Set_Line_Length: To out of range")))
                  (text-file-set-line-length! file to)
                  #f)))
     (list frame))
    (define-proc!
     'set_page_length
     (builtin "ada.text_io.set_page_length"
              (lambda (args)
                (let* ((explicit (and (pair? args)
                                      (text-file? (car args))
                                      (car args)))
                       (file (or explicit *current-output-file*))
                       (to (if explicit (cadr args) (car args))))
                  (require-open-output-text-file file "Set_Page_Length")
                  (when (or (not (exact-integer-value? to))
                            (< to 0) (> to max-integer))
                    (raise (list 'ada-exception
                                 (predefined-exception 'constraint_error)
                                 "Set_Page_Length: To out of range")))
                  (text-file-set-page-length! file to)
                  #f)))
     (list frame))
    (define-proc!
     'page
     (builtin "ada.text_io.page"
              (lambda (args)
                (let ((file (if (and (pair? args) (text-file? (car args)))
                                (car args) *current-output-file*)))
                  (require-open-text-file file "Page")
                  (text-file-page file))))
     (list frame))
    (define-proc!
     'line
     (builtin "ada.text_io.line"
              (lambda (args)
                (let ((file (if (and (pair? args) (text-file? (car args)))
                                (car args) *current-output-file*)))
                  (require-open-text-file file "Line")
                  (text-file-line file))))
     (list frame))
    (define-proc!
     'col
     (builtin "ada.text_io.col"
              (lambda (args)
                (let ((file (if (and (pair? args) (text-file? (car args)))
                                (car args) *current-output-file*)))
                  (require-open-text-file file "Col")
                  (text-file-col file))))
     (list frame))
    (define-proc!
     'set_line
     (builtin "ada.text_io.set_line"
              (lambda (args)
                (let* ((explicit (and (pair? args)
                                      (text-file? (car args))
                                      (car args)))
                       (file (or explicit *current-output-file*))
                       (to (if explicit (cadr args) (car args))))
                  (require-open-text-file file "Set_Line")
                  (when (or (not (exact-integer-value? to)) (< to 1))
                    (raise (list 'ada-exception
                                 (predefined-exception 'constraint_error)
                                 "Set_Line: To out of range")))
                  (let ((plen (text-file-page-length file)))
                    (when (and (> plen 0) (> to plen))
                      (raise (list 'ada-exception
                                   (predefined-exception 'layout_error)
                                   "Set_Line: To exceeds page length"))))
                  (if (= (text-file-mode file) 0)
                      (set-input-line! file to)
                      (begin
                        (let loop ()
                          (when (< (text-file-line file) to)
                            (text-file-new-line! file)
                            (loop)))
                        (text-file-set-line! file to)))
                  #f)))
     (list frame))
    (define-proc!
     'set_col
     (builtin "ada.text_io.set_col"
              (lambda (args)
                (let* ((explicit (and (pair? args)
                                      (text-file? (car args))
                                      (car args)))
                       (file (or explicit *current-output-file*))
                       (to (if explicit (cadr args) (car args))))
                  (require-open-text-file file "Set_Col")
                  (when (or (not (exact-integer-value? to)) (< to 1))
                    (raise (list 'ada-exception
                                 (predefined-exception 'constraint_error)
                                 "Set_Col: To out of range")))
                  (if (= (text-file-mode file) 0)
                      (set-input-col! file to)
                      (let ((ll (text-file-line-length file))
                            (col (text-file-col file)))
                        (when (and (> ll 0) (> to ll))
                          (raise (list 'ada-exception
                                       (predefined-exception 'layout_error)
                                       "Set_Col: To exceeds line length")))
                        (when (< to col)
                          (text-file-new-line! file)
                          (set! col 1))
                        (when (< col to)
                          (text-file-buffer-append!
                           file (make-string (- to col) #\space)))
                        (text-file-set-col! file to)))
                      #f)))
     (list frame))
    (define-proc!
     'new_page
     (builtin "ada.text_io.new_page"
              (lambda (args)
                (let ((file (if (and (pair? args) (text-file? (car args)))
                                (car args) *current-output-file*)))
                  (require-open-output-text-file file "New_Page")
                  (when (eq? (text-file-kind file) 'file)
                    (when (> (string-length (text-file-buffer file)) 0)
                      (text-file-new-line! file))
                    (text-file-output-append-line!
                     file (string (integer->char 12)))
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
                (let* ((file (if (and (pair? args)
                                      (text-file? (car args)))
                                 (car args) *current-input-file*)))
                  (require-open-input-text-file file "Skip_Page")
                  (let ((total (text-file-input-total-length file)))
                    (when (and (>= (text-file-input-offset file) total)
                               (text-file-file-terminator? file))
                      (raise (list 'ada-exception
                                   (predefined-exception 'end_error)
                                   "Skip_Page: at file terminator"))))
                  (if (eq? (text-file-kind file) 'file)
                      (let* ((total (text-file-input-total-length file))
                             (offset (text-file-input-offset file))
                             (found
                              (let loop ((i offset))
                                (cond
                                  ((>= i total) #f)
                                  ((let ((ch (text-file-char-at-offset file i)))
                                     (and ch
                                          (char=? ch (integer->char 12))))
                                   i)
                                  (else (loop (+ i 1)))))))
                        (if found
                            (let* ((next (text-file-char-at-offset file
                                                                 (+ found 1)))
                                   (j (if (and next (char=? next #\newline))
                                          (+ found 2)
                                          (+ found 1))))
                              (text-file-set-input-offset! file j)
                              (text-file-sync-position! file)
                              (text-file-set-page! file
                                                   (+ (text-file-page file) 1))
                              (text-file-set-line! file 1)
                              (text-file-set-col! file 1)
                              (when (>= j total)
                                (text-file-set-file-terminator! file #t)))
                            (begin
                              (text-file-set-input-offset! file total)
                              (text-file-set-file-terminator! file #t)
                              (text-file-sync-position! file)
                              (text-file-set-page! file
                                                   (+ (text-file-page file) 1)))))
                      #f)
                  #f)))
     (list frame))
    (define-proc!
     'end_of_page
     (builtin "ada.text_io.end_of_page"
              (lambda (args)
                (let* ((file (if (and (pair? args) (text-file? (car args)))
                                 (car args) *current-input-file*))
                       (_ (require-open-input-text-file file "End_Of_Page"))
                       (total (text-file-input-total-length file))
                       (offset (text-file-input-offset file)))
                  (cond
                    ((>= offset total) #t)
                    ((let ((ch (text-file-char-at-offset file offset)))
                       (and ch (char=? ch (integer->char 12)))) #t)
                    ((let ((ch (text-file-char-at-offset file offset)))
                       (and ch (char=? ch #\newline)))
                     (let loop ((i (+ offset 1)))
                       (cond
                         ((>= i total) #t)
                         ((let ((ch (text-file-char-at-offset file i)))
                            (and ch (char=? ch (integer->char 12)))) #t)
                         ((let ((ch (text-file-char-at-offset file i)))
                            (and ch (char=? ch #\newline)))
                          (loop (+ i 1)))
                         (else #f))))
                    (else #f)))))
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
                (let* ((file (require-open-text-file (car args) "Reset"))
                       (mode (if (>= (length args) 2) (cadr args) #f))
                       (mode-index (if mode (enum-value-index mode)
                                       (text-file-mode file)))
                       (name (text-file-name file)))
                  (when (and (eq? file *current-input-file*)
                             (not (= mode-index 0)))
                    (raise (list 'ada-exception
                                 (predefined-exception 'mode_error)
                                 "Reset: file is current default input")))
                  (when (and (or (eq? file *current-output-file*)
                                 (eq? file *current-error-file*))
                             (= mode-index 0))
                    (raise (list 'ada-exception
                                 (predefined-exception 'mode_error)
                                 "Reset: file is current default output")))
                  (when (and (text-file-open? file)
                             (not (= (text-file-mode file) 0)))
                    (text-file-flush! file))
                  (text-file-close-output! file)
                  (let ((lines
                         (cond ((= mode-index 0)
                                (host-file-lines name))
                               ((= mode-index 1) '())
                               (else
                                (host-file-lines name)))))
                    (text-file-set-mode! file mode-index)
                    (text-file-set-open! file #t)
                    (if (= mode-index 0)
                        (unregister-open-output-file! file)
                        (register-open-output-file! file))
                    (text-file-set-position!
                     file (if (= mode-index 0) 0 (length lines)))
                    (text-file-set-buffer! file "")
                    (text-file-set-lines! name lines)
                    (text-file-set-line-length! file 0)
                    (text-file-set-page-length! file 0)
                  (text-file-set-page! file 1)
                  (text-file-set-line! file 1)
                  (text-file-set-col! file 1)
                    (if (= mode-index 0)
                        (text-file-set-input-text-lazy! file)
                        (text-file-set-input-text! file ""))
                    (text-file-set-input-offset! file 0)
                    (if (= mode-index 0)
                        (begin
                          (text-file-close-output! file)
                          (text-file-set-dirty! file #f))
                        (begin
                          (text-file-open-output! file name (= mode-index 2))
                          (text-file-set-dirty! file (= mode-index 2))))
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

))
