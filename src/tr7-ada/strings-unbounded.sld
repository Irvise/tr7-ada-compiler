;;; Ada.Strings.Unbounded package installer.
(define-library (tr7-ada strings-unbounded)
  (export install-unbounded-package!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (srfi 69)
          (only (tr7-ada util) cadddr caddr)
          (only (tr7-ada state) *statement-call* *strings-index-error* *strings-pattern-error*)
          (only (tr7-ada values) builtin exact-integer-value? make-cell)
          (only (tr7-ada types) access-value? array-value-elems array-value? enum-value-index enum-value?)
          (only (tr7-ada env) define-object! define-proc! define-type! frame-slot make-frame mirror-package! register-package-frame!)
          (only (tr7-ada strings-core) character-mapping-value? character-set-value? equal-case-insensitive less-case-insensitive make-unbounded make-unbounded-type register-string-lower-bound! register-string-upper-bound! string-character-in-set? string-delete-value string-find string-head string-index-non-blank string-mutate-copy! string-tail string-translate-by string-trim-sets strings-compare-values strings-direction-index strings-trim strings-trim-side strings-value-equal? unbounded-as-text unbounded-text unbounded-value?)
          )
  (begin

(define (install-unbounded-package! env)
  (let* ((frame (make-frame))
         (type (make-unbounded-type 'unbounded_string)))
    (define-type! 'unbounded_string type (list frame))
    (define-object! 'null_unbounded_string
                    (make-cell type #f (make-unbounded ""))
                    (list frame))
    (define-proc!
     'to_unbounded_string
     (builtin "ada.strings.unbounded.to_unbounded_string"
              (lambda (args)
                (let ((value (car args)))
                  (make-unbounded
                   (cond ((unbounded-value? value)
                          (string-copy (unbounded-text value)))
                         ((exact-integer-value? value)
                          (make-string value #\space))
                         (else (string-copy value)))))))
     (list frame))
    (define-proc!
     'to_string
     (builtin "ada.strings.unbounded.to_string"
              (lambda (args)
                (let* ((text (unbounded-text (car args)))
                       (result (string-copy text)))
                  (register-string-lower-bound! result 1)
                  result)))
     (list frame))
    (define-proc!
     'length
     (builtin "ada.strings.unbounded.length"
              (lambda (args) (string-length (unbounded-text (car args)))))
     (list frame))
    (define-proc!
     'slice
     (builtin "ada.strings.unbounded.slice"
              (lambda (args)
                (let* ((text (unbounded-text (car args)))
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
     'unbounded_slice
     (builtin "ada.strings.unbounded.unbounded_slice"
              (lambda (args)
                (let* ((source (car args))
                       (text (unbounded-text source))
                       (n (string-length text))
                       (procedure? (and (>= (length args) 4)
                                        (unbounded-value? (cadr args))))
                       (target (and procedure? (cadr args)))
                       (low (if procedure? (caddr args) (cadr args)))
                       (high (if procedure? (cadddr args) (caddr args))))
                  (if (or (< low 1) (> low (+ n 1))
                          (< high 0) (> high n))
                      (raise (list 'ada-exception *strings-index-error*
                                   "Unbounded_Slice index out of range")))
                  (let* ((start (min (- low 1) n))
                         (end (max start (min high n)))
                         (result (substring text start end)))
                    (if procedure?
                        (begin
                          (vector-set! target 1 result)
                          #f)
                        (make-unbounded result))))))
     (list frame))
    (define-proc!
     'index
     (builtin "ada.strings.unbounded.index"
              (lambda (args)
                (let* ((text (unbounded-text (car args)))
                       (pattern (cadr args))
                       (n (string-length text)))
                  (if (character-set-value? pattern)
                      (let* ((rest (cddr args))
                             (from (and (pair? rest)
                                        (integer? (car rest))
                                        (car rest)))
                             (rest (if from (cdr rest) rest))
                             (test (if (and (pair? rest)
                                            (enum-value? (car rest)))
                                       (enum-value-index (car rest))
                                       0))
                             (rest (if (and (pair? rest)
                                            (enum-value? (car rest)))
                                       (cdr rest) rest))
                             (going (if (and (pair? rest)
                                             (enum-value? (car rest)))
                                        (enum-value-index (car rest))
                                        0))
                             (membership (if (= test 1) 'outside 'inside))
                             (start (if from (max 0 (min n (- from 1))) 0))
                             (finish (if from
                                         (max 0 (min (- n 1) (- from 1)))
                                         (- n 1))))
                        (let loop ((i (if (= going 1) finish start)))
                          (cond
                            ((or (< i 0) (>= i n)) 0)
                            ((eq? (string-character-in-set?
                                   (string-ref text i) pattern)
                                  (if (eq? membership 'outside) #f #t))
                             (+ i 1))
                            (else (loop (if (= going 1) (- i 1) (+ i 1)))))))
                      (let* ((pattern (if (unbounded-value? pattern)
                                          (unbounded-text pattern)
                                          pattern))
                             (rest (cddr args))
                             (from (and (pair? rest)
                                        (integer? (car rest))
                                        (car rest)))
                             (rest (if from (cdr rest) rest))
                             (going (if (and (pair? rest)
                                             (enum-value? (car rest)))
                                        (strings-direction-index (car rest))
                                        0))
                             (rest (if (and (pair? rest)
                                            (enum-value? (car rest)))
                                       (cdr rest) rest))
                             (mapping (and (pair? rest) (car rest)))
                             (text (if mapping
                                       (string-translate-by text mapping)
                                       text))
                             (m (string-length pattern))
                             (start (if from (max 0 (min n (- from 1))) 0)))
                        (if (= m 0)
                            (raise (list 'ada-exception
                                         *strings-pattern-error*
                                         "null pattern")))
                        (if (= going 0)
                            (let ((found (string-find text pattern start)))
                              (if found (+ found 1) 0))
                            (let loop ((i (min (- n m)
                                               (if from (- from 1) (- n m)))))
                              (cond ((< i 0) 0)
                                    ((and (>= i start)
                                          (string=? (substring text i (+ i m))
                                                    pattern))
                                     (+ i 1))
                                    (else (loop (- i 1)))))))))))
     (list frame))
    (define-proc!
     'index_non_blank
     (builtin "ada.strings.unbounded.index_non_blank"
              (lambda (args)
                (let* ((text (unbounded-text (car args)))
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
     'tail
     (builtin "ada.strings.unbounded.tail"
              (lambda (args)
                (let* ((source (car args))
                       (pad (if (>= (length args) 3) (caddr args) #\space))
                       (text (string-tail (unbounded-text source)
                                          (cadr args) pad)))
                  (if *statement-call*
                      (begin (vector-set! source 1 text) #f)
                      (make-unbounded text)))))
     (list frame))
    (define-proc!
     'head
     (builtin "ada.strings.unbounded.head"
              (lambda (args)
                (let* ((source (car args))
                       (pad (if (>= (length args) 3) (caddr args) #\space))
                       (text (string-head (unbounded-text source)
                                          (cadr args) pad)))
                  (if *statement-call*
                      (begin (vector-set! source 1 text) #f)
                      (make-unbounded text)))))
     (list frame))
    (define-proc!
     'element
     (builtin "ada.strings.unbounded.element"
              (lambda (args)
                (string-ref (unbounded-text (car args)) (- (cadr args) 1))))
     (list frame))
    (define-proc!
     'replace_element
     (builtin "ada.strings.unbounded.replace_element"
              (lambda (args)
                (let ((text (unbounded-text (car args))))
                  (string-set! text (- (cadr args) 1) (caddr args))
                  #f)))
     (list frame))
    (define-proc!
     'equal_case_insensitive
     (builtin "ada.strings.unbounded.equal_case_insensitive"
              (lambda (args)
                (equal-case-insensitive (car args) (cadr args))))
     (list frame))
    (define-proc!
     'less_case_insensitive
     (builtin "ada.strings.unbounded.less_case_insensitive"
              (lambda (args)
                (less-case-insensitive (car args) (cadr args))))
     (list frame))
    (define-proc!
     'append
     (builtin "ada.strings.unbounded.append"
              (lambda (args)
                (let* ((source (car args))
                       (text (string-append (unbounded-text source)
                                            (unbounded-as-text (cadr args)))))
                  (if *statement-call*
                      (begin (vector-set! source 1 text) #f)
                      (make-unbounded text)))))
     (list frame))
    (define-proc!
     'prepend
     (builtin "ada.strings.unbounded.prepend"
              (lambda (args)
                (let* ((source (car args))
                       (text (string-append (unbounded-as-text (cadr args))
                                            (unbounded-text source))))
                  (if *statement-call*
                      (begin (vector-set! source 1 text) #f)
                      (make-unbounded text)))))
     (list frame))
    (define-proc!
     'insert
     (builtin "ada.strings.unbounded.insert"
              (lambda (args)
                (let* ((source (car args))
                       (text (unbounded-text source))
                       (before (cadr args))
                       (item (unbounded-as-text (caddr args)))
                       (n (string-length text)))
                  (if (or (< before 1) (> before (+ n 1)))
                      (raise (list 'ada-exception *strings-index-error*
                                   "Insert index out of range")))
                  (let ((result
                         (string-append (substring text 0 (- before 1))
                                        item
                                        (substring text (- before 1) n))))
                    (if *statement-call*
                        (begin (vector-set! source 1 result) #f)
                        (make-unbounded result))))))
     (list frame))
    (define-proc!
     'overwrite
     (builtin "ada.strings.unbounded.overwrite"
              (lambda (args)
                (let* ((source (car args))
                       (text (unbounded-text source))
                       (position (cadr args))
                       (item (unbounded-as-text (caddr args)))
                       (n (string-length text)))
                  (if (or (< position 1) (> position (+ n 1)))
                      (raise (list 'ada-exception *strings-index-error*
                                   "Overwrite index out of range")))
                  (let* ((start (- position 1))
                         (end (min (+ start (string-length item)) n))
                         (result (string-append
                                  (substring text 0 start)
                                  item
                                  (if (< end n) (substring text end n) ""))))
                    (if *statement-call*
                        (begin (vector-set! source 1 result) #f)
                        (make-unbounded result))))))
     (list frame))
    (define-proc!
     'replace_slice
     (builtin "ada.strings.unbounded.replace_slice"
              (lambda (args)
                (let* ((source (car args))
                       (text (unbounded-text source))
                       (low (cadr args))
                       (high (caddr args))
                       (by-value (cadddr args))
                       (by (if (unbounded-value? by-value)
                               (unbounded-text by-value)
                               by-value))
                       (n (string-length text)))
                  (if (or (< low 1) (> low (+ n 1))
                          (< high 0) (> high n))
                      (raise (list 'ada-exception *strings-index-error*
                                   "Replace_Slice index out of range")))
                  (let* ((start (- low 1))
                         (end (if (> low high) start (min high n)))
                         (result (string-append
                                  (substring text 0 start)
                                  by
                                  (substring text end n))))
                    (if *statement-call*
                        (begin (vector-set! source 1 result) #f)
                        (make-unbounded result))))))
     (list frame))
    (define-proc!
     '=
     (builtin "ada.strings.unbounded.="
              (lambda (args)
                (if (strings-value-equal? (car args) (cadr args)) #t #f)))
     (list frame))
    (define-proc!
     '/=
     (builtin "ada.strings.unbounded./="
              (lambda (args)
                (if (strings-value-equal? (car args) (cadr args)) #f #t)))
     (list frame))
    (define-proc!
     '<
     (builtin "ada.strings.unbounded.<"
              (lambda (args)
                (strings-compare-values (car args) (cadr args) <)))
     (list frame))
    (define-proc!
     '<=
     (builtin "ada.strings.unbounded.<="
              (lambda (args)
                (strings-compare-values (car args) (cadr args) <=)))
     (list frame))
    (define-proc!
     '>
     (builtin "ada.strings.unbounded.>"
              (lambda (args)
                (strings-compare-values (car args) (cadr args) >)))
     (list frame))
    (define-proc!
     '>=
     (builtin "ada.strings.unbounded.>="
              (lambda (args)
                (strings-compare-values (car args) (cadr args) >=)))
     (list frame))
    (define-proc!
     'count
     (builtin "ada.strings.unbounded.count"
              (lambda (args)
                (let* ((source0 (unbounded-text (car args)))
                       (second (cadr args))
                       (mapping (and (>= (length args) 3)
                                     (let ((m (caddr args)))
                                       (and (or (character-mapping-value? m)
                                                (and (array-value? m)
                                                     (>= (vector-length
                                                          (array-value-elems m))
                                                         256))
                                                (access-value? m))
                                            m))))
                       (source (if mapping
                                   (string-translate-by source0 mapping)
                                   source0)))
                  (if (character-set-value? second)
                      (let loop ((i 0) (count 0))
                        (if (>= i (string-length source))
                            count
                            (loop (+ i 1)
                                  (if (string-character-in-set?
                                       (string-ref source i) second)
                                      (+ count 1)
                                      count))))
                      (let ((pattern (if (unbounded-value? second)
                                         (unbounded-text second)
                                         second)))
                        (if (= (string-length pattern) 0)
                            (raise (list 'ada-exception
                                         *strings-pattern-error*
                                         "null pattern")))
                        (let loop ((pos 0) (count 0))
                          (let ((found (string-find source pattern pos)))
                            (if found
                                (loop (+ found (string-length pattern))
                                      (+ count 1))
                                count))))))))
     (list frame))
    (define-proc!
     'translate
     (builtin "ada.strings.unbounded.translate"
              (lambda (args)
                (let* ((source (unbounded-text (car args)))
                       (result (string-translate-by
                                source (cadr args))))
                  (if *statement-call*
                      (begin (string-mutate-copy! source result) #f)
                      (make-unbounded result)))))
     (list frame))
    (define-proc!
     'trim
     (builtin "ada.strings.unbounded.trim"
              (lambda (args)
                (let* ((source-value (car args))
                       (source (unbounded-text source-value))
                       (second (cadr args))
                       (result
                        (if (character-set-value? second)
                            (string-trim-sets source second (caddr args))
                            (strings-trim source
                                          (strings-trim-side second)))))
                  (if *statement-call*
                      (begin (vector-set! source-value 1 result) #f)
                      (make-unbounded result)))))
     (list frame))
    (define-proc!
     'delete
     (builtin "ada.strings.unbounded.delete"
              (lambda (args)
                (let* ((source (car args))
                       (result (string-delete-value (unbounded-text source)
                                                    (cadr args)
                                                    (caddr args))))
                  (if *statement-call*
                      (begin (vector-set! source 1 result) #f)
                      (make-unbounded result)))))
     (list frame))
    (define-proc!
     'find_token
     (builtin "ada.strings.unbounded.find_token"
              (lambda (args) #f))
     (list frame))
    (define-proc!
     '*
     (builtin "ada.strings.unbounded.*"
              (lambda (args)
                (let* ((count (car args))
                       (item (cadr args))
                       (text (cond ((unbounded-value? item)
                                    (unbounded-text item))
                                   ((char? item) (string item))
                                   (else item))))
                  (make-unbounded
                   (let ((port (open-output-string)))
                     (let loop ((i 0))
                       (when (< i count)
                         (write-string text port)
                         (loop (+ i 1))))
                     (get-output-string port))))))
     (list frame))
    (let ((wide-frame (make-frame)))
      (for-each
       (lambda (entry)
         (let ((name (car entry)))
           (define-object!
            (if (eq? name 'null_unbounded_string)
                'null_unbounded_wide_string
                name)
            (cdr entry) (list wide-frame))))
       (reverse (frame-slot frame 0)))
      (for-each
       (lambda (entry)
         (let ((name (car entry)))
           (define-type!
            (if (eq? name 'unbounded_string)
                'unbounded_wide_string
                name)
            (cdr entry) (list wide-frame))))
       (reverse (frame-slot frame 1)))
      (for-each
       (lambda (entry)
         (let ((name (car entry)))
           (define-proc!
            (cond ((eq? name 'to_unbounded_string)
                   'to_unbounded_wide_string)
                  ((eq? name 'to_string) 'to_wide_string)
                  (else name))
            (cdr entry) (list wide-frame))))
       (reverse (frame-slot frame 2)))
      (register-package-frame! 'ada.strings.wide_unbounded wide-frame)
      (mirror-package! 'ada.strings.wide_unbounded wide-frame env))
    (let ((wide-wide-frame (make-frame)))
      (for-each
       (lambda (entry)
         (let ((name (car entry)))
           (define-object!
            (cond ((eq? name 'null_unbounded_string)
                   'null_unbounded_wide_wide_string)
                  (else name))
            (cdr entry) (list wide-wide-frame))))
       (reverse (frame-slot frame 0)))
      (for-each
       (lambda (entry)
         (let ((name (car entry)))
           (define-type!
            (if (eq? name 'unbounded_string)
                'unbounded_wide_wide_string
                name)
            (cdr entry) (list wide-wide-frame))))
       (reverse (frame-slot frame 1)))
      (for-each
       (lambda (entry)
         (let ((name (car entry)))
           (define-proc!
            (cond ((eq? name 'to_unbounded_string)
                   'to_unbounded_wide_wide_string)
                  ((eq? name 'to_string) 'to_wide_wide_string)
                  (else name))
            (cdr entry) (list wide-wide-frame))))
       (reverse (frame-slot frame 2)))
      (register-package-frame! 'ada.strings.wide_wide_unbounded
                               wide-wide-frame)
      (mirror-package! 'ada.strings.wide_wide_unbounded
                       wide-wide-frame env))
    (register-package-frame! 'ada.strings.unbounded frame)
    (mirror-package! 'ada.strings.unbounded frame env)
    (register-package-frame! 'unbounded frame)
    (mirror-package! 'unbounded frame env)))

))
