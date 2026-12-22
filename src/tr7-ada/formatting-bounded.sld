;;; Bounded/unbounded string formatting helpers and IO package installers.
(define-library (tr7-ada formatting-bounded)
  (export bounded-replicate-text
          bounded-trim-sets
          bounded-truncate
          install-bounded-io-package!
          install-bounded-package!
          install-unbounded-io-package!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (only (tr7-ada util) ada-internal-error cadddr caddr cddddr)
          (only (tr7-ada state) *statement-call* *strings-index-error* *strings-length-error* *strings-pattern-error*)
          (only (tr7-ada values) bounded-as-text bounded-set-text! bounded-text bounded-value? builtin builtin? location-get make-bounded-value make-cell register-builtin-bounded-max!)
          (only (tr7-ada types) access-value? array-value-elems array-value? enum-value-index enum-value?)
          (only (tr7-ada env) define-object! define-proc! define-type! expand-package-alias find-package-frame frame-slot lookup-object lookup-proc lookup-type make-frame mirror-package! register-package-frame!)
          (only (tr7-ada text-io) text-file? text-io-output-newline! text-io-output-text!)
          (only (tr7-ada strings) character-mapping-value? character-set-value? register-string-lower-bound! register-string-upper-bound! string-find string-head string-index-non-blank string-index-set string-tail string-translate-by strings-direction-index strings-trim strings-trim-side unbounded-text)
          )
  (begin

(define (bounded-truncate max text drop env)
  (if (<= (string-length text) max)
      text
      (let ((kind (if (and (enum-value? drop) (= (enum-value-index drop) 0))
                      'left
                      (if (and (enum-value? drop) (= (enum-value-index drop) 1))
                          'right 'error))))
        (cond ((eq? kind 'left)
               (substring text (- (string-length text) max)
                          (string-length text)))
              ((eq? kind 'right) (substring text 0 max))
              (else
               (raise (list 'ada-exception
                            *strings-length-error*
                            "bounded string too long")))))))

(define (bounded-replicate-text count text)
  (let ((port (open-output-string)))
    (let loop ((i 0))
      (when (< i count)
        (write-string text port)
        (loop (+ i 1))))
    (get-output-string port)))

(define (bounded-trim-sets text left-set right-set)
  (let ((n (string-length text)))
    (let loop-left ((left 0))
      (if (and (< left n)
               (vector-ref (array-value-elems left-set)
                           (char->integer (string-ref text left))))
          (loop-left (+ left 1))
          (let loop-right ((right n))
            (if (and (> right left)
                     (vector-ref (array-value-elems right-set)
                                 (char->integer (string-ref text (- right 1)))))
                (loop-right (- right 1))
                (substring text left right)))))))

(define (install-bounded-package! name max frame env . wide-arg)
  (let* ((wide-kind (and (pair? wide-arg) (car wide-arg)))
         (wide-wide (eq? wide-kind 'wide-wide))
         (wide (and wide-kind #t))
         (type (list 'bounded-string 'bounded_string max))
         (integer-type (lookup-type 'integer env)))
    (define-type! 'bounded_string type (list frame))
    (define-object! 'max_length (make-cell integer-type #f max) (list frame))
    (define-object! 'null_bounded_string
                    (make-cell type #f (make-bounded-value max ""))
                    (list frame))
    (define-proc!
     'to_bounded_string
     (builtin "bounded.to_bounded_string"
              (lambda (args)
                (let ((drop (if (>= (length args) 2) (cadr args) #f)))
                  (make-bounded-value
                   max
                   (bounded-truncate max (bounded-as-text (car args)) drop env)))))
     (list frame))
    (define-proc!
     'to_string
     (builtin "bounded.to_string"
              (lambda (args) (bounded-text (car args))))
     (list frame))
    (define-proc!
     'length
     (builtin "bounded.length"
              (lambda (args) (string-length (bounded-text (car args)))))
     (list frame))
    (define-proc!
     'slice
     (builtin "bounded.slice"
              (lambda (args)
                (let* ((text (bounded-text (car args)))
                       (n (string-length text))
                       (low (cadr args))
                       (high (caddr args)))
                  (if (or (< low 1) (> low (+ n 1))
                          (< high 0) (> high n))
                      (raise (list 'ada-exception *strings-index-error*
                                   "Slice index out of range")))
                  (let* ((start (min (- low 1) n))
                         (limit (min high n))
                         (end (if (< limit start) start limit))
                         (result (substring text start end)))
                    (register-string-lower-bound! result low)
                    (when (not (= high (+ low (string-length result) -1)))
                      (register-string-upper-bound! result high))
                    result))))
     (list frame))
    (define-proc!
     'element
     (builtin "bounded.element"
              (lambda (args)
                (string-ref (bounded-text (car args)) (- (cadr args) 1))))
     (list frame))
    (define-proc!
     'replace_element
     (builtin "bounded.replace_element"
              (lambda (args)
                (let* ((source (car args)) (index (cadr args))
                       (char (caddr args))
                       (text (string-copy (bounded-text source))))
                  (string-set! text (- index 1) char)
                  (bounded-set-text! source text)
                  source)))
     (list frame))
    (define-proc!
     'head
     (builtin "bounded.head"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (count (cadr args))
                       (pad (if (>= (length args) 3) (caddr args) #\space))
                       (drop (if (>= (length args) 4) (cadddr args) #f))
                       (raw (string-head text count pad)))
                  (let ((result (bounded-truncate max raw drop env)))
                    (if *statement-call*
                        (begin (bounded-set-text! source result) source)
                        (make-bounded-value max result))))))
     (list frame))
    (define-proc!
     'tail
     (builtin "bounded.tail"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (count (cadr args))
                       (pad (if (>= (length args) 3) (caddr args) #\space))
                       (drop (if (>= (length args) 4) (cadddr args) #f))
                       (raw (string-tail text count pad)))
                  (let ((result (bounded-truncate max raw drop env)))
                    (if *statement-call*
                        (begin (bounded-set-text! source result) source)
                        (make-bounded-value max result))))))
     (list frame))
    (define-proc!
     'append
     (builtin "bounded.append"
              (lambda (args)
                (let* ((source (car args))
                       (left (bounded-as-text source))
                       (right (bounded-as-text (cadr args)))
                       (drop (if (>= (length args) 3) (caddr args) #f))
                       (combined (string-append left right)))
                  (let ((text (bounded-truncate max combined drop env)))
                    (if *statement-call*
                        (begin (bounded-set-text! source text) source)
                        (make-bounded-value max text))))))
     (list frame))
    (define-proc!
     '*
     (builtin "bounded.*"
              (lambda (args)
                (let* ((count (car args))
                       (item (cadr args))
                       (text (cond ((bounded-value? item)
                                    (bounded-text item))
                                   ((char? item) (string item))
                                   (else item))))
                  (make-bounded-value
                   max
                   (bounded-truncate max
                                     (bounded-replicate-text count text)
                                     #f env)))))
     (list frame))
    (define-proc!
     'replicate
     (builtin "bounded.replicate"
              (lambda (args)
                (let* ((count (car args))
                       (text (bounded-as-text (cadr args)))
                       (drop (if (>= (length args) 3) (caddr args) #f)))
                  (make-bounded-value
                   max
                   (bounded-truncate
                    max (bounded-replicate-text count text) drop env)))))
     (list frame))
    (define-proc!
     'index_non_blank
     (builtin "bounded.index_non_blank"
              (lambda (args)
                (let* ((text (bounded-text (car args)))
                       (direction (if (>= (length args) 2)
                                      (strings-direction-index (cadr args))
                                      0)))
                  (if (= direction 0)
                      (string-index-non-blank text)
                      (let loop ((i (- (string-length text) 1)))
                        (cond ((< i 0) 0)
                              ((char=? (string-ref text i) #\space)
                               (loop (- i 1)))
                              (else (+ i 1))))))))
     (list frame))
    (define-proc!
     'count
     (builtin "bounded.count"
              (lambda (args)
                (let* ((text (bounded-text (car args)))
                       (pattern (cadr args))
                       (mapping (let loop ((as (cddr args)))
                                  (cond ((null? as) #f)
                                        ((or (character-mapping-value? (car as))
                                             (and (array-value? (car as))
                                                  (>= (vector-length
                                                       (array-value-elems
                                                        (car as)))
                                                      256))
                                             (access-value? (car as)))
                                         (car as))
                                        (else (loop (cdr as))))))
                       (text (if mapping
                                 (string-translate-by text mapping)
                                 text)))
                  (if (and (string? pattern) (= (string-length pattern) 0))
                      (raise (list 'ada-exception *strings-pattern-error*
                                   "null pattern")))
                  (if (character-set-value? pattern)
                      (let loop ((i 0) (n 0))
                        (if (>= i (string-length text)) n
                            (loop (+ i 1)
                                  (if (vector-ref
                                       (array-value-elems pattern)
                                       (char->integer (string-ref text i)))
                                      (+ n 1) n))))
                      (let ((pattern (bounded-as-text pattern)))
                        (let loop ((pos 0) (n 0))
                          (let ((found (string-find text pattern pos)))
                            (if (or (not found)
                                    (= (string-length pattern) 0))
                                n
                                (loop (+ found (string-length pattern))
                                      (+ n 1))))))))))
     (list frame))
    (define-proc!
     'index
     (builtin "bounded.index"
              (lambda (args)
                (let* ((text (bounded-text (car args)))
                       (pattern (cadr args))
                       (mapping (let loop ((as (cddr args)))
                                  (cond ((null? as) #f)
                                        ((or (character-mapping-value? (car as))
                                             (and (array-value? (car as))
                                                  (>= (vector-length
                                                       (array-value-elems
                                                        (car as)))
                                                      256))
                                             (access-value? (car as)))
                                         (car as))
                                        (else (loop (cdr as))))))
                       (text (if mapping
                                 (string-translate-by text mapping)
                                 text)))
                  (if (and (string? pattern) (= (string-length pattern) 0))
                      (raise (list 'ada-exception *strings-pattern-error*
                                   "null pattern")))
                  (if (character-set-value? pattern)
                      (let* ((membership
                              (if (and (>= (length args) 3)
                                       (enum-value? (caddr args))
                                       (= (enum-value-index (caddr args)) 1))
                                  'outside 'inside))
                             (direction
                              (if (>= (length args) 4)
                                  (strings-direction-index (cadddr args))
                                  0)))
                        (string-index-set text pattern membership
                                          (= direction 1)))
                      (let* ((pattern (bounded-as-text pattern))
                             (direction (if (and (>= (length args) 3)
                                                 (enum-value? (caddr args)))
                                            (strings-direction-index (caddr args))
                                            0))
                             (found
                              (if (= direction 0)
                                  (string-find text pattern 0)
                                  (let loop ((i (- (string-length text)
                                                   (string-length pattern))))
                                    (cond ((< i 0) #f)
                                          ((string=? (substring text i
                                                                (+ i (string-length pattern)))
                                                     pattern) i)
                                          (else (loop (- i 1))))))))
                        (if found (+ found 1) 0))))))
     (list frame))
    (define-proc!
     'bounded_slice
     (builtin "bounded.bounded_slice"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (n (string-length text))
                       (procedure? (and (>= (length args) 4)
                                        (bounded-value? (cadr args))))
                       (target (and procedure? (cadr args)))
                       (low (if procedure? (caddr args) (cadr args)))
                       (high (if procedure? (cadddr args) (caddr args))))
                  (if (or (< low 1) (> low (+ n 1))
                          (< high 0) (> high n))
                      (raise (list 'ada-exception *strings-index-error*
                                   "Bounded_Slice index out of range")))
                  (let* ((start (min (- low 1) n))
                         (limit (min high n))
                         (end (if (< limit start) start limit))
                         (result (bounded-truncate
                                  max (substring text start end) #f env)))
                    (if procedure?
                        (begin (bounded-set-text! target result) #f)
                        (make-bounded-value max result))))))
     (list frame))
    (define-proc!
     'find_token
     (builtin "bounded.find_token" (lambda (args) #f))
     (list frame))
    (define-proc!
     'insert
     (builtin "bounded.insert"
              (lambda (args)
                (let* ((text (bounded-text (car args)))
                       (before (cadr args))
                       (item (bounded-as-text (caddr args)))
                       (drop (if (>= (length args) 4) (cadddr args) #f))
                       (combined (string-append
                                  (substring text 0 (- before 1))
                                  item
                                  (substring text (- before 1)
                                             (string-length text))))
                       (result (make-bounded-value
                                max (bounded-truncate max combined drop env))))
                  (if *statement-call*
                      (begin
                        (bounded-set-text! (car args) (bounded-text result))
                        (car args))
                      result))))
     (list frame))
    (define-proc!
     'overwrite
     (builtin "bounded.overwrite"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (position (cadr args))
                       (item (bounded-as-text (caddr args)))
                       (drop (if (>= (length args) 4) (cadddr args) #f))
                       (start (- position 1))
                       (end (min (+ start (string-length item))
                                 (string-length text)))
                       (combined (string-append
                                  (substring text 0 (min start
                                                         (string-length text)))
                                  item
                                  (substring text end (string-length text)))))
                  (let ((result (bounded-truncate max combined drop env)))
                    (if *statement-call*
                        (begin (bounded-set-text! source result) source)
                        (make-bounded-value max result))))))
     (list frame))
    (define-proc!
     'replace_slice
     (builtin "bounded.replace_slice"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (low (cadr args))
                       (high (caddr args))
                       (by (bounded-as-text (cadddr args)))
                       (drop (if (>= (length args) 5)
                                 (car (cddddr args)) #f))
                       (text-length (string-length text)))
                  (if (or (< low 1) (> low (+ text-length 1))
                          (< high 0))
                      (raise (list 'ada-exception *strings-index-error*
                                   "Replace_Slice index out of range")))
                  (let* ((suffix-start (if (> low high)
                                           (- low 1)
                                           (min high text-length)))
                         (combined (string-append
                                    (substring text 0 (- low 1))
                                    by
                                    (substring text suffix-start
                                               text-length))))
                    (let ((result (bounded-truncate max combined drop env)))
                      (if *statement-call*
                          (begin (bounded-set-text! source result) source)
                          (make-bounded-value max result)))))))
     (list frame))
    (define-proc!
     'delete
     (builtin "bounded.delete"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (from (cadr args))
                       (through (caddr args))
                       (combined
                        (if (> from through)
                            text
                            (string-append
                             (substring text 0 (- from 1))
                             (substring text (min through
                                                  (string-length text))
                                        (string-length text))))))
                  (if *statement-call*
                      (begin (bounded-set-text! source combined) source)
                      (make-bounded-value max combined)))))
     (list frame))
    (define-proc!
     'trim
     (builtin "bounded.trim"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source)))
                  (if (and (>= (length args) 2)
                           (character-set-value? (cadr args)))
                      (let* ((left-set (cadr args))
                             (right-set (if (>= (length args) 3)
                                            (caddr args)
                                            left-set))
                             (result (bounded-trim-sets text left-set right-set))
                             (value (make-bounded-value max result)))
                        (if *statement-call*
                            (begin (bounded-set-text! source result) source)
                            value))
                      (let* ((side (if (>= (length args) 2)
                                       (strings-trim-side (cadr args)) 2))
                             (drop (if (>= (length args) 3)
                                       (caddr args) #f))
                             (result (bounded-truncate
                                      max (strings-trim text side) drop env))
                             (value (make-bounded-value max result)))
                        (if *statement-call*
                            (begin (bounded-set-text! source result) source)
                            value))))))
     (list frame))
    (define-proc!
     'translate
     (builtin "bounded.translate"
              (lambda (args)
                (let* ((source (car args))
                       (text (string-translate-by (bounded-text source)
                                                  (cadr args))))
                  (if *statement-call*
                      (begin (bounded-set-text! source text) source)
                      (make-bounded-value max text)))))
     (list frame))
    (when wide
      (let* ((bounded-type (lookup-type 'bounded_string (list frame)))
             (null-location (lookup-object 'null_bounded_string
                                           (list frame)))
             (to-bounded (lookup-proc 'to_bounded_string (list frame)))
             (to-string (lookup-proc 'to_string (list frame))))
        (define-type! 'bounded_wide_string bounded-type (list frame))
        (define-object!
         'null_bounded_wide_string
         (make-cell bounded-type #f (location-get null-location))
         (list frame))
        (define-proc! 'to_bounded_wide_string to-bounded (list frame))
        (define-proc! 'to_wide_string to-string (list frame))
        (when wide-wide
          (define-type! 'bounded_wide_wide_string bounded-type (list frame))
          (define-object!
           'null_bounded_wide_wide_string
           (make-cell bounded-type #f (location-get null-location))
           (list frame))
          (define-proc! 'to_bounded_wide_wide_string to-bounded (list frame))
          (define-proc! 'to_wide_wide_string to-string (list frame)))))
    (for-each
     (lambda (entry)
       (when (builtin? (cdr entry))
         (register-builtin-bounded-max! (cdr entry) max)))
     (frame-slot frame 2))
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (text-io-put-argument entries text-of line?)
  (let* ((file-entry (or (assq 'file entries) (assq 0 entries)))
         (item-entry (or (assq 'item entries) (assq 1 entries)))
         (file (and file-entry (cdr file-entry)))
         (item (and item-entry (cdr item-entry)))
         (file (if (text-file? file) file #f))
         (text (text-of item)))
    (text-io-output-text! file text)
    (when line? (text-io-output-newline! file))
    #f))

(define (install-unbounded-io-package! env)
  (let ((frame (make-frame)))
    (define-proc!
     'put
     (builtin "ada.text_io.unbounded_io.put"
              (lambda (entries types env expected)
                (text-io-put-argument entries unbounded-text #f))
              '(named))
     (list frame))
    (define-proc!
     'put_line
     (builtin "ada.text_io.unbounded_io.put_line"
              (lambda (entries types env expected)
                (text-io-put-argument entries unbounded-text #t))
              '(named))
     (list frame))
    (define-proc!
     'get_line
     (builtin "ada.text_io.unbounded_io.get_line"
              (lambda args #f)
              '(text-io-get-line unbounded))
     (list frame))
    (register-package-frame! 'ada.text_io.unbounded_io frame)
    (mirror-package! 'ada.text_io.unbounded_io frame env)))

(define (install-bounded-io-package! name frame env package-name)
  (let* ((resolved (or (expand-package-alias package-name) package-name))
         (source-frame (find-package-frame resolved))
         (bounded-entry
          (and source-frame (assq 'bounded_string (frame-slot source-frame 1))))
         (bounded-type (and bounded-entry (cdr bounded-entry)))
         (max (and bounded-type (caddr bounded-type))))
    (unless max
      (ada-internal-error "Text_IO.Bounded_IO needs a bounded string package"))
    (define-proc!
     'put
     (builtin "ada.text_io.bounded_io.put"
              (lambda (entries types env expected)
                (text-io-put-argument entries bounded-text #f))
              '(named))
     (list frame))
    (define-proc!
     'put_line
     (builtin "ada.text_io.bounded_io.put_line"
              (lambda (entries types env expected)
                (text-io-put-argument entries bounded-text #t))
              '(named))
     (list frame))
    (define-proc!
     'get_line
     (builtin "ada.text_io.bounded_io.get_line"
              (lambda args #f)
              (list 'text-io-get-line 'bounded max bounded-type))
     (list frame))
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

))
