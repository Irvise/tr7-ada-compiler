;;; Interpreter handlers for numeric and text I/O builtins.
(define-library (tr7-ada interpreter-io)
  (export execute-get-line
          execute-numeric-get
          execute-numeric-put
          execute-text-io-get-line
          execute-wide-text-get)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error cadddr caddr)
          (only (tr7-ada state) *current-input-file* *data-error* *strings-length-error*)
          (only (tr7-ada values) builtin-data builtin-name exact-integer-value? find-raw-entry location-get location-set! location-type make-bounded-value predefined-exception type-name)
          (only (tr7-ada types) ada-image ada-integer-base-image pad-output-left scalar-high scalar-low scalar-type?)
          (only (tr7-ada text-io) input-offset-for-line numeric-target-value parse-numeric-string-token render-floating-image text-file-input-char text-file-kind text-file-lines-view text-file-mode text-file-name text-file-position text-file-set-input-offset! text-file-set-position! text-file-sync-position! text-file? text-input-number text-io-read-line!)
          (only (tr7-ada strings) make-unbounded string-lower-bound)
          (only (tr7-ada package-runtime) assoc-arg-expr assoc-value-expr calendar-split-named-arg-expr evaluate-raw-args find-raw-entry io-frame-default numeric-param write-put-target!)
          (only (tr7-ada evaluator-lvalues) eval-lvalue)
          (only (tr7-ada evaluator-operators) infer-expression-type)
          (only (tr7-ada evaluator-expressions) eval-expr)
          )
  (begin

(define (numeric-get-target-value proc item-location value)
  (let* ((data (and proc (builtin-data proc)))
         (kind (and (pair? data) (cadr data)))
         (type (location-type item-location)))
    (if (and (eq? kind 'modular)
             (scalar-type? type)
             (or (not (exact-integer-value? value))
                 (and (scalar-low type)
                      (< value (scalar-low type)))
                 (and (scalar-high type)
                      (> value (scalar-high type)))))
        (raise (list 'ada-exception *data-error*
                     "modular input outside base range"))
        (numeric-target-value item-location value))))

(define (execute-numeric-get proc args env)
  (let* ((raw-first (and (pair? args)
                         (assoc-value-expr (car args))))
         (first-value (and raw-first (eval-expr raw-first env)))
         (explicit-file?
          (and first-value (text-file? first-value)))
         (explicit-source?
          (and first-value (string? first-value)))
         (item-expr
          (assoc-arg-expr args 'item
                          (cond (explicit-file? 1)
                                (explicit-source? 1)
                                (else 0))))
         (item-location (eval-lvalue item-expr env)))
    (cond
      (explicit-source?
       (let* ((last-expr (assoc-arg-expr args 'last 2))
              (parsed (parse-numeric-string-token first-value))
              (value (car parsed))
              (end-index (cdr parsed))
              (lower (string-lower-bound first-value)))
         (when value
           (location-set! item-location
                          (numeric-get-target-value proc item-location value)))
         (when last-expr
           (let ((last-location (eval-lvalue last-expr env)))
             (location-set!
              last-location
              (if value (+ lower (- end-index 1))
                  (- lower 1)))))
         #f))
      (else
       (let* ((file (if explicit-file? first-value
                        *current-input-file*))
              (value (text-input-number file)))
         (when value
           (location-set! item-location
                          (numeric-get-target-value proc item-location value)))
         #f)))))

(define (execute-numeric-put proc args env)
  (let* ((data (builtin-data proc))
         (kind (cadr data))
         (type (caddr data))
         (frame (list-ref data 3))
         (entries (evaluate-raw-args args env))
         (named-to (find-raw-entry entries 'to))
         (named-file (find-raw-entry entries 'file))
         (pos0 (find-raw-entry entries 0))
         (to-entry (cond (named-to named-to)
                         ((and pos0 (string? (cdr pos0))) pos0)
                         (else #f)))
         (file-entry (cond (named-file named-file)
                           ((and pos0 (text-file? (cdr pos0))) pos0)
                           (else #f)))
         (item-position (if (or to-entry file-entry) 1 0))
         (item-entry (or (find-raw-entry entries 'item)
                         (find-raw-entry entries item-position)))
         (param-base (+ item-position 1)))
    (if (not item-entry)
        (ada-internal-error "numeric Put needs an item"))
    (let* ((item (cdr item-entry))
           (to-mode (and to-entry #t))
           (target (cond (to-entry (cdr to-entry))
                         (file-entry (cdr file-entry))
                         (else #f)))
           (image
            (case kind
              ((integer modular)
               (let* ((width (if to-mode
                                 (string-length (cdr to-entry))
                                 (numeric-param
                                  entries 'width param-base
                                  (io-frame-default frame 'default_width 11))))
                      (base (numeric-param
                             entries 'base (+ param-base 1)
                             (io-frame-default frame 'default_base 10)))
                      (text (ada-integer-base-image item base)))
                 (if to-mode (pad-output-left text width)
                     (pad-output-left text width))))
              ((enumeration)
               (let* ((width (numeric-param
                              entries 'width param-base
                              (io-frame-default frame 'default_width 0)))
                      (text (ada-image item type)))
                 (pad-output-left text width)))
              (else
               (let* ((fore
                       (numeric-param
                        entries 'fore param-base
                        (if to-mode 1
                            (io-frame-default frame 'default_fore 2))))
                      (aft
                       (numeric-param
                        entries 'aft (+ param-base 1)
                        (io-frame-default frame 'default_aft 6)))
                      (exp
                       (numeric-param
                        entries 'exp (+ param-base 2)
                        (io-frame-default frame 'default_exp 0))))
                 (render-floating-image item fore aft exp))))))
      (if to-mode
          (write-put-target! target image)
          (write-put-target! target image)))))

(define (execute-wide-text-get args env)
  (let* ((raw-first (and (pair? args) (assoc-value-expr (car args))))
         (first-value (and raw-first (eval-expr raw-first env)))
         (explicit-file? (and first-value (text-file? first-value)))
         (file (if explicit-file? first-value *current-input-file*))
         (target-expr (if explicit-file?
                          (and (pair? (cdr args))
                               (assoc-value-expr (cadr args)))
                          raw-first))
         (location (eval-lvalue target-expr env))
         (target (location-get location)))
    (if (string? target)
        (let loop ((i 0))
          (when (< i (string-length target))
            (let ((ch (text-file-input-char file)))
              (if ch
                  (begin (string-set! target i ch) (loop (+ i 1)))
                  (raise (list 'ada-exception
                               (predefined-exception 'end_error)
                               "Wide_Text_IO.Get: end of file"))))))
        (let ((ch (text-file-input-char file)))
          (if ch
              (location-set! location ch)
              (raise (list 'ada-exception
                           (predefined-exception 'end_error)
                           "Wide_Text_IO.Get: end of file")))))
    (text-file-sync-position! file)
    #f))

(define (text-io-arg-positional-expressions args)
  (let loop ((as args) (acc '()))
    (cond ((null? as) (reverse acc))
          ((eq? (caar as) 'pos)
           (loop (cdr as) (cons (cadr (car as)) acc)))
          (else (loop (cdr as) acc)))))

(define (text-io-expression-type-name expr env)
  (let ((type (guard (e (#t #f))
                (infer-expression-type expr env))))
    (and (pair? type) (type-name type))))

(define (text-io-single-file-expression? expr env)
  (let ((name (text-io-expression-type-name expr env)))
    (or (memq name '(ada.text_io.file_type file_type text_io.file_type))
        (let ((value (guard (e (#t #f)) (eval-expr expr env))))
          (text-file? value)))))

(define (text-io-make-line-value data line)
  (let ((kind (cadr data)))
    (if (eq? kind 'unbounded)
        (make-unbounded (string-copy line))
        (let* ((max (caddr data))
               (type (cadddr data)))
          (when (> (string-length line) max)
            (raise (list 'ada-exception
                         *strings-length-error*
                         "Get_Line: bounded string overflow")))
          (make-bounded-value max (string-copy line))))))

(define (execute-text-io-get args env)
  (let* ((named-file (calendar-split-named-arg-expr args 'file))
         (named-item (calendar-split-named-arg-expr args 'item))
         (positional (text-io-arg-positional-expressions args))
         (count (length positional))
         (file-expr #f)
         (item-expr #f))
    (cond
      ((>= count 2)
       (set! file-expr (car positional))
       (set! item-expr (cadr positional)))
      ((= count 1)
       (cond
         (named-file
          (set! file-expr named-file)
          (set! item-expr (car positional)))
         (named-item
          (set! item-expr named-item)
          (set! file-expr (car positional)))
         ((text-io-single-file-expression? (car positional) env)
          (set! file-expr (car positional)))
         (else
          (set! item-expr (car positional)))))
      (else
       (set! file-expr named-file)
       (set! item-expr named-item)))
    (when named-file (set! file-expr named-file))
    (when named-item (set! item-expr named-item))
    (let* ((file (if file-expr
                     (eval-expr file-expr env)
                     *current-input-file*))
           (location (eval-lvalue item-expr env))
           (target (location-get location)))
      (if (string? target)
          (let loop ((i 0))
            (when (< i (string-length target))
              (let ((ch (let skip ()
                          (let ((c (text-file-input-char file)))
                            (cond
                              ((not c)
                               (raise (list 'ada-exception
                                            (predefined-exception 'end_error)
                                            "Get: end of file")))
                              ((or (char=? c #\newline)
                                   (char=? c (integer->char 12)))
                               (skip))
                              (else c))))))
                (string-set! target i ch)
                (loop (+ i 1)))))
          (let ((ch (let skip ()
                      (let ((c (text-file-input-char file)))
                        (cond
                          ((not c)
                           (raise (list 'ada-exception
                                        (predefined-exception 'end_error)
                                        "Get: end of file")))
                          ((or (char=? c #\newline)
                               (char=? c (integer->char 12)))
                           (skip))
                          (else c))))))
            (location-set! location ch)))
      (text-file-sync-position! file)
      #f)))

(define (execute-text-io-get-line proc args env)
  (if (string=? (builtin-name proc) "ada.text_io.get")
      (execute-text-io-get args env)
  (let* ((data (builtin-data proc))
         (named-file (calendar-split-named-arg-expr args 'file))
         (named-item (calendar-split-named-arg-expr args 'item))
         (positional (text-io-arg-positional-expressions args))
         (count (length positional))
         (file-expr #f)
         (item-expr #f))
    (cond
      ((>= count 2)
       (set! file-expr (car positional))
       (set! item-expr (cadr positional)))
      ((= count 1)
       (cond
         (named-file
          (set! file-expr named-file)
          (set! item-expr (car positional)))
         (named-item
          (set! item-expr named-item)
          (set! file-expr (car positional)))
         ((text-io-single-file-expression? (car positional) env)
          (set! file-expr (car positional)))
         (else
          (set! item-expr (car positional)))))
      (else
       (set! file-expr named-file)
       (set! item-expr named-item)))
    (when named-file (set! file-expr named-file))
    (when named-item (set! item-expr named-item))
    (let* ((file (if file-expr
                     (eval-expr file-expr env)
                     *current-input-file*))
           (line (text-io-read-line! file))
           (value (text-io-make-line-value data line)))
      (if item-expr
          (begin
            (location-set! (eval-lvalue item-expr env) value)
            #f)
          value)))))

(define (execute-get-line args env)
  (let* ((explicit-file (assoc-arg-expr args 'file 0))
         (file (if explicit-file
                   (eval-expr explicit-file env)
                   *current-input-file*))
         (target-expr (assoc-arg-expr args 'item
                                      (if explicit-file 1 0)))
         (last-expr (assoc-arg-expr args 'last
                                    (if explicit-file 2 1)))
         (target (eval-expr target-expr env))
         (last-location (eval-lvalue last-expr env))
         (_ (when (and (text-file? file)
                       (eq? (text-file-kind file) 'file)
                       (not (= (text-file-mode file) 0)))
              (raise (list 'ada-exception
                           (predefined-exception 'mode_error)
                           "Get_Line requires a file of mode In_File"))))
         (lines (or (text-file-lines-view (text-file-name file)) '()))
         (position (text-file-position file))
         (line (if (< position (length lines))
                   (list-ref lines position) ""))
         (base (string-lower-bound target))
         (available (max 0 (- (+ base (string-length target)) base)))
         (count (min available (string-length line))))
    (let loop ((i 0))
      (when (< i count)
        (string-set! target i (string-ref line i))
        (loop (+ i 1))))
    (let ((new-position (+ position 1)))
      (text-file-set-position! file new-position)
      (if (eq? (text-file-kind file) 'file)
          (text-file-set-input-offset!
           file (input-offset-for-line lines new-position))))
    (location-set!
     last-location (if (= count 0) (- base 1) (+ base count -1)))
    #f))

))
