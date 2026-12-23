;;; Ada.Strings package installer.
(define-library (tr7-ada strings-fixed)
  (export install-strings-package!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (srfi 69)
          (only (tr7-ada util) cadddr caddr cddddr)
          (only (tr7-ada state) *statement-call* *strings-index-error* *strings-length-error* *strings-pattern-error* *translation-error* state-set-strings-index-error! state-set-strings-length-error! state-set-strings-pattern-error! state-set-translation-error!)
          (only (tr7-ada values) builtin make-cell make-exception-object)
          (only (tr7-ada types) array-value-elems enum-value-index enum-value? make-access-type make-array-type-dims make-array-value-dims make-enum-type make-enum-value make-field-default make-record-type make-record-value make-string-type)
          (only (tr7-ada env) define-object! define-proc! define-type! find-package-frame lookup-type make-frame mirror-package! register-package-frame!)
          (only (tr7-ada strings-core) character-set-binary character-set-complement character-set-from-value character-set-subset? character-set-to-string character-set-value? equal-case-insensitive identity-character-mapping less-case-insensitive make-character-set-from-ranges make-empty-character-set mapping-domain mapping-range string-character-in-set? string-delete-value string-find string-head string-index-non-blank string-insert-value string-lower-bound string-move-value string-mutate-copy! string-overwrite-value string-tail string-translate-by string-trim-sets strings-direction-index strings-index-error strings-justify-kind strings-trim strings-trim-side strings-truncation-kind)
          )
  (begin

(define (install-strings-package! env)
  (let* ((strings-frame (make-frame))
         (maps-frame (make-frame))
         (fixed-frame (make-frame))
         (direction-type (make-enum-type 'direction '(forward backward)))
         (trim-end-type (make-enum-type 'trim_end
                                        '(left right both center error)))
         (boolean-type (lookup-type 'boolean env))
         (character-type (lookup-type 'character env))
         (sequence-type (make-string-type 'character_sequence 1 #f))
         (set-dims (list (list 'character (integer->char 0)
                               (integer->char 255))))
         (set-type (make-array-type-dims
                    'character_set 'character (integer->char 0)
                    (integer->char 255) boolean-type 'character_set set-dims))
         (mapping-type (make-array-type-dims
                        'character_mapping 'character (integer->char 0)
                        (integer->char 255) character-type
                        'character_mapping set-dims)))
    (define-type! 'direction direction-type (list strings-frame))
    (define-type! 'trim_end trim-end-type (list strings-frame))
    (define-object! 'forward
                    (make-cell direction-type #f
                               (make-enum-value direction-type 0))
                    (list strings-frame))
    (define-object! 'backward
                    (make-cell direction-type #f
                               (make-enum-value direction-type 1))
                    (list strings-frame))
    (define-object! 'left
                    (make-cell trim-end-type #f
                               (make-enum-value trim-end-type 0))
                    (list strings-frame))
    (define-object! 'right
                    (make-cell trim-end-type #f
                               (make-enum-value trim-end-type 1))
                    (list strings-frame))
    (define-object! 'both
                    (make-cell trim-end-type #f
                               (make-enum-value trim-end-type 2))
                    (list strings-frame))
    (define-object! 'error
                    (make-cell trim-end-type #f
                               (make-enum-value trim-end-type 4))
                    (list strings-frame))
    (define-object! 'center
                    (make-cell trim-end-type #f
                               (make-enum-value trim-end-type 3))
                    (list strings-frame))
    (let ((membership-type (make-enum-type 'membership '(inside outside))))
      (define-type! 'membership membership-type (list strings-frame))
      (define-object! 'inside
                      (make-cell membership-type #f
                                 (make-enum-value membership-type 0))
                      (list strings-frame))
      (define-object! 'outside
                      (make-cell membership-type #f
                                 (make-enum-value membership-type 1))
                      (list strings-frame)))
    (define-object! 'space
                    (make-cell (lookup-type 'character env) #f #\space)
                    (list strings-frame))
    (define-proc!
     'equal_case_insensitive
     (builtin "ada.strings.equal_case_insensitive"
              (lambda (args)
                (equal-case-insensitive (car args) (cadr args))))
     (list strings-frame))
    (define-proc!
     'less_case_insensitive
     (builtin "ada.strings.less_case_insensitive"
              (lambda (args)
                (less-case-insensitive (car args) (cadr args))))
     (list strings-frame))
    (define-proc!
     'equal_case_insensitive
     (builtin "ada.strings.fixed.equal_case_insensitive"
              (lambda (args)
                (equal-case-insensitive (car args) (cadr args))))
     (list fixed-frame))
    (define-proc!
     'less_case_insensitive
     (builtin "ada.strings.fixed.less_case_insensitive"
              (lambda (args)
                (less-case-insensitive (car args) (cadr args))))
     (list fixed-frame))
    (for-each
     (lambda (name)
       (let ((exception (make-exception-object name)))
         (case name
           ((length_error) (state-set-strings-length-error! exception))
           ((index_error) (state-set-strings-index-error! exception))
           ((pattern_error) (state-set-strings-pattern-error! exception)))
         (define-object! name
                         (make-cell #f #f exception)
                         (list strings-frame))))
     '(length_error pattern_error index_error))
    (define-type! 'character_sequence sequence-type (list maps-frame))
    (define-type! 'character_set set-type (list maps-frame))
    (define-type! 'character_mapping mapping-type (list maps-frame))
    (define-type! 'character_mapping_function
                 (make-access-type 'character_mapping_function #f)
                 (list maps-frame))
    (let* ((range-type
            (make-record-type
             'character_range
             (list (list 'low character-type
                         (make-field-default #f env character-type))
                   (list 'high character-type
                         (make-field-default #f env character-type)))))
           (ranges-dims (list (list 'character_range #f #f)))
           (ranges-type
            (make-array-type-dims
             'character_ranges 'character_range 1 #f range-type
             'character_ranges ranges-dims)))
      (define-type! 'character_range range-type (list maps-frame))
      (define-type! 'character_ranges ranges-type (list maps-frame))
      (define-proc!
       'to_ranges
       (builtin "ada.strings.maps.to_ranges"
                (lambda (args)
                  (let* ((value (car args))
                         (elems (if (character-set-value? value)
                                    (array-value-elems value)
                                    (array-value-elems value)))
                         (n (vector-length elems))
                         (records '()))
                    (let loop ((i 0) (start #f))
                      (cond
                        ((>= i n)
                         (when start
                           (set! records
                                 (cons (cons start (- n 1)) records))))
                        ((and (character-set-value? value)
                              (vector-ref elems i))
                         (loop (+ i 1) (or start i)))
                        (start
                         (set! records
                               (cons (cons start (- i 1)) records))
                         (loop (+ i 1) #f))
                        (else (loop (+ i 1) #f))))
                    (let* ((ranges (reverse records))
                           (count (length ranges))
                           (result (make-vector count)))
                      (let loop ((i 0) (rs ranges))
                        (when (pair? rs)
                          (let ((range (car rs)))
                            (vector-set!
                             result i
                             (make-record-value
                              range-type
                              (list
                               (cons 'low
                                     (make-cell character-type #f
                                                (integer->char (car range))))
                               (cons 'high
                                     (make-cell character-type #f
                                                (integer->char
                                                 (cdr range))))))))
                          (loop (+ i 1) (cdr rs))))
                      (make-array-value-dims
                       ranges-type (list (list 'character_range 1 count))
                       result)))))
       (list maps-frame)))
    (define-object! 'identity
                    (make-cell mapping-type #f
                               (identity-character-mapping mapping-type))
                    (list maps-frame))
    (define-object! 'null_set
                    (make-cell set-type #f
                               (make-empty-character-set set-type))
                    (list maps-frame))
    (let ((translation-error
           (make-exception-object 'ada.strings.maps.translation_error)))
      (state-set-translation-error! translation-error)
      (define-object! 'translation_error
                      (make-cell #f #f translation-error)
                      (list maps-frame))
      (define-object! 'translation_error
                      (make-cell #f #f translation-error)
                      (list strings-frame)))
    (define-proc!
     'to_set
     (builtin "ada.strings.maps.to_set"
              (lambda (args)
                (character-set-from-value set-type (car args))))
     (list maps-frame))
    (define-proc!
     'to_sequence
     (builtin "ada.strings.maps.to_sequence"
              (lambda (args)
                (character-set-to-string (car args))))
     (list maps-frame))
    (define-proc!
     'is_in
     (builtin "ada.strings.maps.is_in"
              (lambda (args)
                (vector-ref (array-value-elems (cadr args))
                            (char->integer (car args)))))
     (list maps-frame))
    (define-proc!
     'is_subset
     (builtin "ada.strings.maps.is_subset"
              (lambda (args)
                (character-set-subset? (car args) (cadr args))))
     (list maps-frame))
    (define-proc!
     'value
     (builtin "ada.strings.maps.value"
              (lambda (args)
                (vector-ref (array-value-elems (car args))
                            (char->integer (cadr args)))))
     (list maps-frame))
    (define-proc!
     'to_mapping
     (builtin "ada.strings.maps.to_mapping"
              (lambda (args)
                (let* ((from (car args))
                       (to (cadr args))
                       (from (if (char? from) (string from) from))
                       (to (if (char? to) (string to) to)))
                  (if (not (= (string-length from) (string-length to)))
                      (raise (list 'ada-exception *translation-error*
                                   "unequal mapping lengths")))
                  (let ((mapping (identity-character-mapping mapping-type))
                        (seen (make-vector 256 #f)))
                    (let loop ((i 0))
                      (when (< i (string-length from))
                        (let* ((fc (string-ref from i))
                               (tc (string-ref to i))
                               (index (char->integer fc)))
                          (if (vector-ref seen index)
                              (raise (list 'ada-exception *translation-error*
                                           "repeated mapping source"))
                              (begin
                                (vector-set! seen index #t)
                                (vector-set! (array-value-elems mapping)
                                             index tc))))
                        (loop (+ i 1))))
                    mapping))))
     (list maps-frame))
    (define-proc!
     'to_domain
     (builtin "ada.strings.maps.to_domain"
              (lambda (args) (mapping-domain (car args))))
     (list maps-frame))
    (define-proc!
     'to_range
     (builtin "ada.strings.maps.to_range"
              (lambda (args) (mapping-range (car args))))
     (list maps-frame))
    (define-proc!
     '-
     (builtin "ada.strings.maps.-"
              (lambda (args)
                (character-set-binary 'difference (car args) (cadr args))))
     (list maps-frame))
    (define-proc!
     'or
     (builtin "ada.strings.maps.or"
              (lambda (args) (character-set-binary 'or (car args) (cadr args))))
     (list maps-frame))
    (define-proc!
     'and
     (builtin "ada.strings.maps.and"
              (lambda (args) (character-set-binary 'and (car args) (cadr args))))
     (list maps-frame))
    (define-proc!
     'xor
     (builtin "ada.strings.maps.xor"
              (lambda (args) (character-set-binary 'xor (car args) (cadr args))))
     (list maps-frame))
    (define-proc!
     'not
     (builtin "ada.strings.maps.not"
              (lambda (args) (character-set-complement (car args))))
     (list maps-frame))
    (define-proc!
     '*
     (builtin "ada.strings.fixed.*"
              (lambda (args)
                (let ((count (car args)) (item (cadr args)))
                  (if (char? item)
                      (make-string count item)
                      (let ((port (open-output-string)))
                        (let loop ((i 0))
                          (when (< i count)
                            (write-string item port)
                            (loop (+ i 1))))
                        (get-output-string port))))))
     (list fixed-frame))
    (define-proc!
     'trim
     (builtin "ada.strings.fixed.trim"
              (lambda (args)
                (let ((source (car args)))
                  (if (character-set-value? (cadr args))
                      (let* ((left (cadr args))
                             (right (caddr args))
                             (justify (if (>= (length args) 4)
                                          (strings-justify-kind
                                           (cadddr args) 'left)
                                          'left))
                             (pad (if (>= (length args) 5)
                                      (list-ref args 4)
                                      #\space))
                             (trimmed (string-trim-sets source left right)))
                        (if *statement-call*
                            (begin
                              (string-move-value trimmed source 'right
                                                 justify pad)
                              #f)
                            trimmed))
                      (let* ((side (strings-trim-side (cadr args)))
                             (third (if (>= (length args) 3)
                                        (caddr args) #f))
                             (justify (if (and third (enum-value? third))
                                          (strings-justify-kind third 'left)
                                          'left))
                             (pad (cond ((and (>= (length args) 4)
                                              (char? (cadddr args)))
                                         (cadddr args))
                                        ((and third (char? third)) third)
                                        (else #\space)))
                             (trimmed (strings-trim source side)))
                        (if *statement-call*
                            (begin
                              (string-move-value trimmed source 'right
                                                 justify pad)
                              #f)
                            trimmed))))))
     (list fixed-frame))
    (define-proc!
     'count
     (builtin "ada.strings.fixed.count"
              (lambda (args)
                (let* ((source0 (car args))
                       (pattern (cadr args))
                       (source (if (>= (length args) 3)
                                   (string-translate-by
                                    source0 (caddr args))
                                   source0)))
                  (if (character-set-value? pattern)
                      (let loop ((i 0) (count 0))
                        (if (>= i (string-length source))
                            count
                            (loop (+ i 1)
                                  (if (string-character-in-set?
                                       (string-ref source i) pattern)
                                      (+ count 1)
                                      count))))
                      (begin
                        (if (= (string-length pattern) 0)
                            (raise (list 'ada-exception
                                         *strings-pattern-error*
                                         "null pattern")))
                        (let loop ((pos 0) (count 0))
                    (let ((found (string-find source pattern pos)))
                      (if (or (not found) (= (string-length pattern) 0))
                          count
                          (loop (+ found (string-length pattern))
                                (+ count 1))))))))))
     (list fixed-frame))
    (define-proc!
     'index
     (builtin "ada.strings.fixed.index"
              (lambda (args)
                (let* ((source (car args))
                       (pattern (cadr args))
                       (low (string-lower-bound source))
                       (n (string-length source)))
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
                             (start (if from (max 0 (min n (- from low))) 0))
                             (finish (if from
                                         (max 0 (min (- n 1) (- from low)))
                                         (- n 1))))
                        (let loop ((i (if (= going 1) finish start)))
                          (cond
                            ((or (< i 0) (>= i n)) 0)
                            ((eq? (string-character-in-set?
                                   (string-ref source i) pattern)
                                  (if (eq? membership 'outside) #f #t))
                             (+ low i))
                            (else (loop (if (= going 1) (- i 1) (+ i 1)))))))
                      (begin
                        (if (= (string-length pattern) 0)
                            (raise (list 'ada-exception
                                         *strings-pattern-error*
                                         "null pattern")))
                        (let* ((rest (cddr args))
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
                               (source (if mapping
                                           (string-translate-by source mapping)
                                           source))
                               (start (if from
                                          (max 0 (min n (- from low)))
                                          0))
                               (m (string-length pattern)))
                          (if (= going 0)
                              (let ((found (string-find source pattern start)))
                                (if found (+ low found) 0))
                              (let loop ((i (min (- n m)
                                                 (if from (- from low)
                                                     (- n m)))))
                                (cond
                                  ((< i 0) 0)
                                  ((and (>= i start)
                                        (string=? (substring source i (+ i m))
                                                  pattern))
                                   (+ low i))
                                  (else (loop (- i 1))))))))))))
     (list fixed-frame))
    (define-proc!
     'index_non_blank
     (builtin "ada.strings.fixed.index_non_blank"
              (lambda (args)
                (let* ((source (car args))
                       (backward (and (>= (length args) 2)
                                      (= (strings-direction-index (cadr args))
                                         1)))
                       (low (string-lower-bound source)))
                  (if backward
                      (let loop ((i (- (string-length source) 1)))
                        (cond ((< i 0) 0)
                              ((char=? (string-ref source i) #\space)
                               (loop (- i 1)))
                              (else (+ low i))))
                      (string-index-non-blank source)))))
     (list fixed-frame))
    (define-proc!
     'head
     (builtin "ada.strings.fixed.head"
              (lambda (args)
                (let ((source (car args))
                      (count (cadr args)))
                  (if *statement-call*
                      (let* ((third (if (>= (length args) 3)
                                        (caddr args) #f))
                             (justify (if (and third (enum-value? third))
                                          (strings-justify-kind third 'left)
                                          'left))
                             (pad (cond ((and (>= (length args) 4)
                                              (char? (cadddr args)))
                                         (cadddr args))
                                        ((and third (char? third)) third)
                                        (else #\space)))
                             (text (string-head source count pad)))
                        (string-move-value text source 'right justify pad)
                        #f)
                      (if (>= (length args) 3)
                          (string-head source count (caddr args))
                          (string-head source count))))))
     (list fixed-frame))
    (define-proc!
     'tail
     (builtin "ada.strings.fixed.tail"
              (lambda (args)
                (let ((source (car args))
                      (count (cadr args)))
                  (if *statement-call*
                      (let* ((third (if (>= (length args) 3)
                                        (caddr args) #f))
                             (justify (if (and third (enum-value? third))
                                          (strings-justify-kind third 'left)
                                          'left))
                             (pad (cond ((and (>= (length args) 4)
                                              (char? (cadddr args)))
                                         (cadddr args))
                                        ((and third (char? third)) third)
                                        (else #\space)))
                             (text (string-tail source count pad)))
                        (string-move-value text source 'right justify pad)
                        #f)
                      (if (>= (length args) 3)
                          (string-tail source count (caddr args))
                          (string-tail source count))))))
     (list fixed-frame))
    (define-proc!
     'delete
     (builtin "ada.strings.fixed.delete"
              (lambda (args)
                (let* ((source (car args))
                       (from (cadr args))
                       (through (caddr args))
                       (result (string-delete-value source from through)))
                  (if *statement-call*
                      (let ((justify (if (>= (length args) 4)
                                         (strings-justify-kind
                                          (cadddr args) 'left)
                                         'left))
                            (pad (if (>= (length args) 5)
                                     (list-ref args 4)
                                     #\space)))
                        (string-move-value result source 'right justify pad)
                        #f)
                      result))))
     (list fixed-frame))
    (define-proc!
     'insert
     (builtin "ada.strings.fixed.insert"
              (lambda (args)
                (let* ((source (car args))
                       (before (cadr args))
                       (item (caddr args))
                       (result (string-insert-value source before item)))
                  (if *statement-call*
                      (let ((drop (if (>= (length args) 4)
                                      (strings-truncation-kind
                                       (cadddr args) 'error)
                                      'error)))
                        (string-move-value result source drop 'left #\space)
                        #f)
                      result))))
     (list fixed-frame))
    (define-proc!
     'translate
     (builtin "ada.strings.fixed.translate"
              (lambda (args)
                (let* ((source (car args))
                       (result (string-translate-by source (cadr args))))
                  (if *statement-call*
                      (begin (string-mutate-copy! source result) #f)
                      result))))
     (list fixed-frame))
    (define-proc!
     'overwrite
     (builtin "ada.strings.fixed.overwrite"
              (lambda (args)
                (let* ((source (car args))
                       (position (cadr args))
                       (item (caddr args))
                       (result (string-overwrite-value source position item)))
                  (if *statement-call*
                      (let ((drop (if (>= (length args) 4)
                                      (strings-truncation-kind
                                       (cadddr args) 'right)
                                      'right)))
                        (string-move-value result source drop 'left #\space)
                        #f)
                      result))))
     (list fixed-frame))
    (define-proc!
     'move
     (builtin "ada.strings.fixed.move"
              (lambda (args)
                (let* ((source (car args))
                       (target (cadr args))
                       (drop
                        (if (>= (length args) 3)
                            (strings-truncation-kind (caddr args) 'error)
                            'error))
                       (justify
                        (if (>= (length args) 4)
                            (strings-justify-kind (cadddr args) 'left)
                            'left))
                       (pad (if (>= (length args) 5)
                                (let ((v (car (cddddr args))))
                                  (if (char? v) v #\space))
                                #\space)))
                  (string-move-value source target drop justify pad))))
     (list fixed-frame))
    (define-proc!
     'find_token
     (builtin "ada.strings.fixed.find_token"
              (lambda (args) #f))
     (list fixed-frame))
    (define-proc!
     'replace_slice
     (builtin "ada.strings.fixed.replace_slice"
              (lambda (args)
                (let* ((source (car args))
                       (low (cadr args))
                       (high (caddr args))
                       (by (cadddr args))
                       (drop (if (>= (length args) 5)
                                 (strings-truncation-kind
                                  (list-ref args 4) 'error)
                                 'error))
                       (justify (if (>= (length args) 6)
                                    (strings-justify-kind
                                     (list-ref args 5) 'left)
                                    'left))
                       (pad (if (>= (length args) 7)
                                (list-ref args 6)
                                #\space))
                       (lb (string-lower-bound source))
                       (n (string-length source))
                       (last (+ lb n -1)))
                  (if (or (< low lb) (> low (+ last 1))
                          (< high (- lb 1)) (> high last))
                      (strings-index-error "Replace_Slice index out of range"))
                  (let* ((start (- low lb))
                         (end (if (>= high (- low 1))
                                  (+ 1 (- high lb))
                                  start))
                         (combined
                          (string-append (substring source 0 start)
                                         by
                                         (substring source end))))
                    (if *statement-call*
                        (begin
                          (string-move-value combined source drop justify pad)
                          #f)
                        combined)))))
     (list fixed-frame))
    (register-package-frame! 'ada.strings strings-frame)
    (register-package-frame! 'ada.strings.maps maps-frame)
    (let ((constants-frame (make-frame))
          (lower (identity-character-mapping mapping-type))
          (upper (identity-character-mapping mapping-type)))
      (let loop ((i (char->integer #\A)))
        (when (<= i (char->integer #\Z))
          (let* ((lower-char (integer->char (+ i 32)))
                 (upper-char (integer->char i))
                 (lower-index (char->integer lower-char))
                 (upper-index i))
            (vector-set! (array-value-elems upper) lower-index upper-char)
            (vector-set! (array-value-elems lower) upper-index lower-char))
          (loop (+ i 1))))
      (define-object! 'lower_case_map
                      (make-cell mapping-type #f lower)
                      (list constants-frame))
      (define-object! 'upper_case_map
                      (make-cell mapping-type #f upper)
                      (list constants-frame))
      (define-object! 'control_set
                      (make-cell set-type #f
                                 (make-character-set-from-ranges
                                  set-type '((0 . 31) (127 . 127))))
                      (list constants-frame))
      (define-object! 'graphic_set
                      (make-cell set-type #f
                                 (make-character-set-from-ranges
                                  set-type '((32 . 126) (128 . 255))))
                      (list constants-frame))
      (for-each
       (lambda (entry)
         (define-object!
          (car entry)
          (make-cell set-type #f
                     (make-character-set-from-ranges set-type (cdr entry)))
          (list constants-frame)))
       (list
        (cons 'lower_set '((97 . 122)))
        (cons 'upper_set '((65 . 90)))
        (cons 'decimal_digit_set '((48 . 57)))
        (cons 'letter_set '((65 . 90) (97 . 122)))
        (cons 'alphanumeric_set '((48 . 57) (65 . 90) (97 . 122)))
        (cons 'hexadecimal_digit_set '((48 . 57) (65 . 70) (97 . 102)))
        (cons 'special_set '((32 . 47) (58 . 64) (91 . 96) (123 . 126)
                             (128 . 255)))
        (cons 'basic_set '((65 . 90) (97 . 122) (198 . 198) (208 . 208)
                           (222 . 223) (230 . 230) (240 . 240) (254 . 254)))
        (cons 'iso_646_set '((0 . 127)))))
      (register-package-frame! 'ada.strings.maps.constants constants-frame))
    (register-package-frame! 'ada.strings.fixed fixed-frame)
    (register-package-frame! 'ada.strings.bounded (make-frame))
    (register-package-frame! 'maps maps-frame)
    (mirror-package! 'ada.strings strings-frame env)
    (mirror-package! 'ada.strings.maps maps-frame env)
    (mirror-package! 'maps maps-frame env)
    (mirror-package! 'ada.strings.fixed fixed-frame env)
    (register-package-frame! 'fixed fixed-frame)
    (mirror-package! 'fixed fixed-frame env)
    (let ((constants-frame (find-package-frame 'ada.strings.maps.constants)))
      (when constants-frame
        (mirror-package! 'ada.strings.maps.constants constants-frame env)))
    (define-object! 'translation_error
                    (make-cell #f #f *translation-error*) env)))

))
