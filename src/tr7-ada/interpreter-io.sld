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
          (only (tr7-ada values) builtin-data builtin-name exact-integer-value? find-raw-entry location-get location-set! location-type make-bounded-value max-integer predefined-exception raise-constraint! type-name type-tag)
          (only (tr7-ada types) ada-image ada-integer-base-image enum-high enum-literals enum-low enum-type? enum-value-index enum-value? make-enum-value pad-output-left scalar-base scalar-high scalar-low scalar-type?)
          (only (tr7-ada text-io) fixed-type-aft-default input-offset-for-line numeric-target-value parse-numeric-string-token render-floating-image text-file-file-terminator? text-file-input-char text-file-kind text-file-open? text-file-lines-view text-file-mode text-file-name text-file-position text-file-set-file-terminator! text-file-set-input-offset! text-file-set-position! text-file-sync-position! text-file? text-file-read-token text-file-unread-char text-input-number text-io-read-line!)
          (only (tr7-ada numeric-support) asan-flonum)
          (only (tr7-ada strings) make-unbounded register-string-lower-bound! register-string-upper-bound! string-lower-bound string-upper-bound)
          (only (tr7-ada package-runtime) assoc-arg-expr assoc-value-expr calendar-split-named-arg-expr evaluate-raw-args find-raw-entry io-frame-default numeric-param write-put-target!)
          (only (tr7-ada evaluator-lvalues) eval-lvalue)
          (only (tr7-ada evaluator-operators) infer-expression-type)
          (only (tr7-ada evaluator-expressions) eval-expr)
          (only (tr7-ada runtime-values) compare-values)
          )
  (begin

(define (numeric-get-target-value proc item-location value)
  (let* ((data (and proc (builtin-data proc)))
         (kind (and (pair? data) (cadr data)))
         (inst-type (and (pair? data) (caddr data)))
         (type (location-type item-location))
         (converted (numeric-target-value item-location value)))
    (define (out-of-range? check-type)
      (and (scalar-type? check-type)
           (let ((low (scalar-low check-type))
                 (high (scalar-high check-type)))
             (or (and low (compare-values converted low <))
                 (and high (compare-values converted high >))))))
    (when (out-of-range? inst-type)
      (raise (list 'ada-exception *data-error*
                   "numeric input outside target range")))
    (when (out-of-range? type)
      (raise-constraint! "numeric input outside item subtype"))
    converted))

(define (enum-token-match token type)
  (let ((text (string-downcase token)))
    (let loop ((lits (enum-literals type)) (index 0))
      (cond
        ((null? lits) #f)
        ((let ((lit (car lits)))
           (and (symbol? lit)
                (string=? text (string-downcase (symbol->string lit)))))
         (make-enum-value type index))
        (else (loop (cdr lits) (+ index 1)))))))

(define (read-enumeration-token-rest file chars)
  (let ((ch (text-file-input-char file)))
    (cond
      ((not ch) (cons 'ok (list->string (reverse chars))))
      ((or (char-alphabetic? ch) (char-numeric? ch))
       (read-enumeration-token-rest file (cons ch chars)))
      ((char=? ch #\_)
       (let ((after (text-file-input-char file)))
         (cond
           ((not after)
            (cons 'ok (list->string (reverse (cons ch chars)))))
           ((char-whitespace? after)
            (text-file-unread-char file)
            (cons 'ok (list->string (reverse (cons ch chars)))))
           ((or (char-alphabetic? after) (char-numeric? after))
            (read-enumeration-token-rest file (cons ch (cons after chars))))
           (else
            (text-file-unread-char file)
            (cons 'ok (list->string (reverse (cons ch chars))))))))
      (else
       (text-file-unread-char file)
       (cons 'ok (list->string (reverse chars)))))))

(define (read-enumeration-token file)
  ;; Returns (cons status token) with status 'ok, 'invalid, or 'eof.
  (let skip ()
    (let ((ch (text-file-input-char file)))
      (cond
        ((not ch) (cons 'eof ""))
        ((char-whitespace? ch) (skip))
        ((char-alphabetic? ch)
         (read-enumeration-token-rest file (list ch)))
        ((char=? ch #\')
         (let loop ((chars (list ch)))
           (let ((next (text-file-input-char file)))
             (cond
               ((not next)
                (cons 'ok (list->string (reverse chars))))
               ((char-whitespace? next)
                (text-file-unread-char file)
                (cons 'ok (list->string (reverse chars))))
               (else (loop (cons next chars)))))))
        (else
         (text-file-unread-char file)
         (cons 'invalid ""))))))

(define (execute-enumeration-get proc args env)
  (let* ((data (builtin-data proc))
         (type (caddr data))
         (raw-first (and (pair? args) (assoc-value-expr (car args))))
         (first-value (and raw-first (eval-expr raw-first env)))
         (explicit-file? (and first-value (text-file? first-value)))
         (explicit-source? (and first-value (string? first-value)))
         (item-expr (assoc-arg-expr args 'item
                                    (cond (explicit-file? 1)
                                          (explicit-source? 1)
                                          (else 0))))
         (item-location (eval-lvalue item-expr env))
         (last-expr (and explicit-source?
                         (assoc-arg-expr args 'last 2))))
    (let* ((read-result
            (cond
              (explicit-source?
               (let* ((text first-value)
                      (len (string-length text))
                      (start (let loop ((i 0))
                               (cond ((>= i len) i)
                                     ((char-whitespace? (string-ref text i))
                                      (loop (+ i 1)))
                                     (else i)))))
                 (if (>= start len)
                     (cons 'eof "")
                     (let* ((end (let loop ((i start))
                                   (cond ((>= i len) i)
                                         ((char-whitespace? (string-ref text i)) i)
                                         (else (loop (+ i 1))))))
                            (tok (substring text start end)))
                       (when last-expr
                         (location-set! (eval-lvalue last-expr env)
                                        (+ (string-lower-bound text) (- end 1))))
                       (cons 'ok tok)))))
              (else
               (let* ((file (if explicit-file? first-value
                                *current-input-file*)))
                 (when (and (text-file? file) (not (text-file-open? file)))
                   (raise (list 'ada-exception
                                (predefined-exception 'status_error)
                                "Get: file is not open")))
                 (read-enumeration-token file)))))
           (status (car read-result))
           (token (cdr read-result))
           (value (and (eq? status 'ok) (enum-token-match token type))))
      (cond
        ((eq? status 'eof)
         (raise (list 'ada-exception
                      (predefined-exception 'end_error)
                      "Get: end of file")))
        ((eq? status 'invalid)
         (raise (list 'ada-exception *data-error*
                      "invalid enumeration input")))
        ((not value)
         (raise (list 'ada-exception *data-error*
                      "invalid enumeration input")))
        (else
         (let* ((inst-type type)
                (item-type (location-type item-location))
                (index (enum-value-index value)))
           (when (and (enum-type? inst-type)
                      (or (< index (enum-low inst-type))
                          (> index (enum-high inst-type))))
             (raise (list 'ada-exception *data-error*
                          "enumeration input outside instantiated type")))
           (when (and (enum-type? item-type)
                      (or (< index (enum-low item-type))
                          (> index (enum-high item-type))))
             (raise-constraint! "enumeration input outside item subtype"))
           (location-set! item-location value)
           #f))))))

(define (string-has-substring? text part)
  (let ((n (string-length text))
        (m (string-length part)))
    (let loop ((i 0))
      (cond ((> (+ i m) n) #f)
            ((string=? (substring text i (+ i m)) part) #t)
            (else (loop (+ i 1)))))))

(define (execute-numeric-get proc args env)
  (let* ((data (and proc (builtin-data proc)))
         (kind (and (pair? data) (cadr data))))
    (if (eq? kind 'enumeration)
        (execute-enumeration-get proc args env)
        (execute-numeric-get-numeric proc args env))))

(define (execute-numeric-get-numeric proc args env)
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
         (item-location (eval-lvalue item-expr env))
         (width
          (if explicit-source?
              0
              (let ((width-expr
                     (assoc-arg-expr args 'width
                                     (+ (cond (explicit-file? 1) (else 0)) 1))))
                (if width-expr
                    (let ((width (eval-expr width-expr env)))
                      (when (or (not (exact-integer-value? width))
                                (< width 0) (> width max-integer))
                        (raise-constraint! "numeric Get Width out of range"))
                      width)
                    0))))
         (kind (let ((data (and proc (builtin-data proc)))
                     (name (and proc (builtin-name proc))))
                 (cond
                   ((and (pair? data) (pair? (cdr data)) (symbol? (cadr data)))
                    (cadr data))
                   ((and name (string? name))
                    (cond ((string-has-substring? name "float") 'float)
                          ((string-has-substring? name "fixed") 'fixed)
                          ((string-has-substring? name "decimal") 'decimal)
                          ((string-has-substring? name "modular") 'modular)
                          ((string-has-substring? name "enumeration") 'enumeration)
                          (else 'integer)))
                   (else 'integer)))))
    (cond
      (explicit-source?
       (let* ((last-expr (assoc-arg-expr args 'last 2))
              (parsed (parse-numeric-string-token first-value))
              (value (car parsed))
              (end-index (cdr parsed))
              (lower (string-lower-bound first-value)))
         (if value
             (location-set! item-location
                            (numeric-get-target-value proc item-location value))
             (raise (list 'ada-exception
                          (predefined-exception 'end_error)
                          "Get: end of file")))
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
              (_ (when (and (text-file? file) (not (text-file-open? file)))
                   (raise (list 'ada-exception
                                (predefined-exception 'status_error)
                                "Get: file is not open"))))
              (value (text-input-number file width kind)))
         (if value
             (location-set! item-location
                            (numeric-get-target-value proc item-location value))
             (raise (list 'ada-exception
                          (predefined-exception 'end_error)
                          "Get: end of file")))
         #f)))))

(define (numeric-check-param value name)
  (when (or (not (exact-integer-value? value))
            (< value 0) (> value max-integer))
    (raise-constraint! (string-append name " out of range")))
  value)

(define (numeric-put-item-value kind type item)
  (if (eq? kind 'enumeration)
      (begin
        (when (and (enum-type? type)
                   (or (not (enum-value? item))
                       (< (enum-value-index item) (enum-low type))
                       (> (enum-value-index item) (enum-high type))))
          (raise-constraint! "enumeration Put item out of range"))
        item)
  (let ((value (if (and (pair? type) (eq? (type-tag type) 'scalar)
                        (eq? (scalar-base type) 'float))
                   (asan-flonum item)
                   (if (and (number? item) (exact? item)) item (round item)))))
    (when (scalar-type? type)
      (let ((low (scalar-low type))
            (high (scalar-high type)))
        (when (or (and low (compare-values value low <))
                  (and high (compare-values value high >)))
          (raise-constraint! "numeric Put item out of range"))))
    (if (memq kind '(float fixed decimal)) value
        (if (exact-integer-value? value) value (round value))))))

(define (pad-output-right text width)
  (if (>= (string-length text) width)
      text
      (string-append text (make-string (- width (string-length text)) #\space))))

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
    (let* ((item (numeric-put-item-value kind type (cdr item-entry)))
           (to-mode (and to-entry #t))
           (target (cond (to-entry (cdr to-entry))
                         (file-entry (cdr file-entry))
                         (else #f)))
           (width (if to-mode
                      (string-length target)
                      (numeric-check-param
                       (numeric-param entries 'width param-base
                                      (io-frame-default frame 'default_width 11))
                       "Put Width")))
           (base (if (memq kind '(integer modular))
                     (numeric-param entries 'base
                                    (if to-mode param-base (+ param-base 1))
                                    (io-frame-default frame 'default_base 10))
                     #f))
           (_ (when base
                (when (or (not (exact-integer-value? base))
                          (< base 2) (> base 16))
                  (raise-constraint! "Put Base out of range"))))
           (validated-width
            (if to-mode width (numeric-check-param width "Put Width")))
           (fore (if (memq kind '(enumeration integer modular)) #f
                     (numeric-check-param
                      (numeric-param entries 'fore param-base
                                     (if to-mode 1
                                         (io-frame-default frame 'default_fore 2)))
                      "Put Fore")))
           (aft (if (memq kind '(enumeration integer modular)) #f
                    (numeric-check-param
                     (numeric-param entries 'aft (+ param-base 1)
                                    (io-frame-default frame 'default_aft 6))
                     "Put Aft")))
           (exp (if (memq kind '(enumeration integer modular)) #f
                    (numeric-check-param
                     (numeric-param entries 'exp (+ param-base 2)
                                    (io-frame-default frame 'default_exp 0))
                     "Put Exp")))
           (explicit-layout?
            (and to-entry
                 (> (length entries) (+ item-position 1))))
           (image
            (cond
              ((memq kind '(integer modular))
               (let ((text (ada-integer-base-image item base)))
                 (if to-mode
                     (pad-output-left text validated-width)
                     (pad-output-left text validated-width))))
              ((eq? kind 'enumeration)
               (pad-output-right (ada-image item type) validated-width))
              (else
               (render-floating-image item fore aft exp)))))
      ;; Fixed_IO requires a nonempty Fore field and enough Aft digits
      ;; to represent the type's delta.
      (when (and (eq? kind 'fixed) explicit-layout?
                 (or (< fore 1) (< aft (fixed-type-aft-default type))))
        (raise (list 'ada-exception
                     (predefined-exception 'layout_error)
                     "Fixed_IO layout cannot represent type precision")))
      ;; Parameter checks precede the file-status check.
      (when (and (text-file? target) (not (text-file-open? target)))
        (raise (list 'ada-exception
                     (predefined-exception 'status_error)
                     "Put: file is not open")))
      (write-put-target! target image))))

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
           (_ (when (or (not (text-file? file)) (not (text-file-open? file)))
                (raise (list 'ada-exception
                             (predefined-exception 'status_error)
                             "Get: file is not open"))))
           (_ (when (and (text-file? file) (not (= (text-file-mode file) 0)))
                (raise (list 'ada-exception
                             (predefined-exception 'mode_error)
                             "Get requires a file of mode In_File"))))
           (location (eval-lvalue item-expr env))
           (target (location-get location)))
      (if (string? target)
          (let loop ((i 0) (chars '()))
            (if (< i (string-length target))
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
                  (loop (+ i 1) (cons ch chars)))
                (let* ((cs (reverse chars))
                       (low (string-lower-bound target))
                       (high (string-upper-bound target))
                       (result (string-copy target)))
                  (let set ((i 0) (cs cs))
                    (when (pair? cs)
                      (string-set! result i (car cs))
                      (set (+ i 1) (cdr cs))))
                  (register-string-lower-bound! result low)
                  (register-string-upper-bound! result high)
                  (location-set! location result))))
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
  (let* ((named-file (calendar-split-named-arg-expr args 'file))
         (named-item (calendar-split-named-arg-expr args 'item))
         (named-last (calendar-split-named-arg-expr args 'last))
         (positional (text-io-arg-positional-expressions args))
         (file-expr #f)
         (item-expr #f)
         (last-expr #f))
    (cond
      (named-file
       (set! file-expr named-file)
       (if named-item
           (begin (set! item-expr named-item)
                  (set! last-expr (or named-last
                                      (and (pair? positional) (car positional)))))
           (begin (set! item-expr (and (pair? positional) (car positional)))
                  (set! last-expr (or named-last
                                      (and (pair? (cdr positional))
                                           (cadr positional)))))))
      ((and (pair? positional)
            (text-io-single-file-expression? (car positional) env))
       (set! file-expr (car positional))
       (set! item-expr (or named-item
                           (and (pair? (cdr positional)) (cadr positional))))
       (set! last-expr (or named-last
                           (and (pair? (cdr (cdr positional)))
                                (caddr positional)))))
      (else
       (set! item-expr (or named-item
                           (and (pair? positional) (car positional))))
       (set! last-expr (or named-last
                           (and (pair? (cdr positional)) (cadr positional))))))
    (let* ((file (if file-expr
                     (eval-expr file-expr env)
                     *current-input-file*))
           (_ (when (or (not (text-file? file)) (not (text-file-open? file)))
                (raise (list 'ada-exception
                             (predefined-exception 'status_error)
                             "Get_Line: file is not open"))))
           (_ (when (and (text-file? file) (not (= (text-file-mode file) 0)))
                (raise (list 'ada-exception
                             (predefined-exception 'mode_error)
                             "Get_Line requires a file of mode In_File"))))
           (location (eval-lvalue item-expr env))
           (target (location-get location))
           (base (string-lower-bound target))
           (limit (string-length target)))
      (if (= limit 0)
          (when last-expr
            (location-set! (eval-lvalue last-expr env) (- base 1)))
          (let loop ((chars '()) (count 0))
            (if (= count limit)
                (let* ((cs (reverse chars))
                       (last (if (= count 0) (- base 1)
                                 (+ base count -1))))
                  (let set ((i 0) (cs cs))
                    (when (pair? cs)
                      (string-set! target i (car cs))
                      (set (+ i 1) (cdr cs))))
                  (when last-expr
                    (location-set! (eval-lvalue last-expr env) last))
                  (text-file-sync-position! file)
                  #f)
                (let ((ch (text-file-input-char file)))
                  (cond
                    ((not ch)
                     (if (not (text-file-file-terminator? file))
                         (let* ((cs (reverse chars))
                                (last (if (= count 0) (- base 1)
                                          (+ base count -1))))
                           (text-file-set-file-terminator! file #t)
                           (let set ((i 0) (cs cs))
                             (when (pair? cs)
                               (string-set! target i (car cs))
                               (set (+ i 1) (cdr cs))))
                           (when last-expr
                             (location-set! (eval-lvalue last-expr env) last))
                           (text-file-sync-position! file)
                           #f)
                         (raise (list 'ada-exception
                                      (predefined-exception 'end_error)
                                      "Get_Line: end of file"))))
                    ((or (char=? ch #\newline)
                         (char=? ch (integer->char 12)))
                     (let ((cs (reverse chars))
                           (last (if (= count 0) (- base 1)
                                     (+ base count -1))))
                       (let set ((i 0) (cs cs))
                         (when (pair? cs)
                           (string-set! target i (car cs))
                           (set (+ i 1) (cdr cs))))
                       (when last-expr
                         (location-set! (eval-lvalue last-expr env) last))
                       (text-file-sync-position! file)
                       #f))
                    (else (loop (cons ch chars) (+ count 1)))))))))))

))
