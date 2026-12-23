;;; Core string bounds, character sets, mappings, trimming and value helpers.
(define-library (tr7-ada strings-core)
  (export case-insensitive-text character-mapping-value? character-set-add!
          character-set-binary character-set-complement
          character-set-from-value character-set-size character-set-subset?
          character-set-to-string character-set-value? equal-case-insensitive
          identity-character-mapping identity-mapping-template
          less-case-insensitive make-character-set-from-ranges
          make-empty-character-set make-unbounded make-unbounded-type
          mapping-domain mapping-range mapping-selected-chars
          register-string-lower-bound! register-string-upper-bound!
          string-all-char? string-apply-character-mapping
          string-bounds-default? string-bounds-registered?
          string-character-in-set? string-delete-value string-find
          string-head string-index-non-blank string-index-set
          string-insert-value string-lower-bound string-move-value
          string-mutate-copy! string-overwrite-value string-tail
          string-translate-by string-translate-value string-trim-sets
          string-upper-bound strings-compare-values strings-direction-index
          strings-enum-index strings-index-error strings-justify-kind
          strings-trim strings-trim-side strings-truncation-kind
          strings-value-equal? unbounded-as-text unbounded-text
          unbounded-type? unbounded-value?)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error caddr string-ci<? string-ci=?)
          (only (tr7-ada state) *identity-mapping-templates* *invoke-mapping-function* *string-lower-bounds* *string-upper-bounds* *strings-index-error* *strings-length-error* state-set-identity-mapping-templates!)
          (only (tr7-ada values) boolean-value? bounded-text bounded-value? location-get number-value?)
          (only (tr7-ada types) access-value? array-element-type array-index-name array-type-dims array-value-dims array-value-elems array-value-type array-value? dereference-access discrete-position enum-value-index enum-value? make-array-value-dims record-field-location record-value? scalar-base scalar-type?)
          )
  (begin

(define (register-string-lower-bound! string low)
  (hash-table-set! *string-lower-bounds* string low)
  (register-string-upper-bound! string (+ low (string-length string) -1)))

(define (register-string-upper-bound! string high)
  (hash-table-set! *string-upper-bounds* string high))

(define (string-lower-bound string)
  (hash-table-ref/default *string-lower-bounds* string 1))

(define (string-bounds-default? string)
  (and (= (string-lower-bound string) 1)
       (= (string-upper-bound string) (string-length string))))

(define (string-bounds-registered? string)
  (or (hash-table-ref/default *string-lower-bounds* string #f)
      (hash-table-ref/default *string-upper-bounds* string #f)))

(define (string-upper-bound string)
  (hash-table-ref/default
   *string-upper-bounds* string
   (+ (string-lower-bound string) (string-length string) -1)))

(define (string-find source pattern start)
  (let ((n (string-length source))
        (m (string-length pattern)))
    (let loop ((i start))
      (cond ((> (+ i m) n) #f)
            ((string=? (substring source i (+ i m)) pattern) i)
            (else (loop (+ i 1)))))))

(define (strings-direction-index value)
  (if (enum-value? value) (enum-value-index value) 0))

(define (strings-trim-side value)
  (if (enum-value? value) (enum-value-index value) 2))

(define (string-trim-sets source left-set right-set)
  (let* ((n (string-length source))
         (left (let loop ((i 0))
                 (if (and (< i n)
                          (string-character-in-set? (string-ref source i)
                                                    left-set))
                     (loop (+ i 1))
                     i)))
         (right (let loop ((i n))
                  (if (and (> i left)
                           (string-character-in-set?
                            (string-ref source (- i 1)) right-set))
                      (loop (- i 1))
                      i))))
    (substring source left right)))

(define (string-delete-value source from through)
  (let* ((lb (string-lower-bound source))
         (n (string-length source))
         (last (+ lb n -1)))
    (if (or (< from lb) (> from (+ last 1)) (> through last))
        (strings-index-error "Delete index out of range"))
    (let* ((start (- from lb))
           (end (if (>= through (- from 1))
                    (+ 1 (- through lb))
                    start)))
      (string-append (substring source 0 start)
                     (substring source end)))))

(define (string-insert-value source before item)
  (let* ((lb (string-lower-bound source))
         (n (string-length source))
         (last (+ lb n -1)))
    (if (or (< before lb) (> before (+ last 1)))
        (strings-index-error "Insert index out of range"))
    (let ((start (- before lb)))
      (string-append (substring source 0 start)
                     item
                     (substring source start)))))

(define (string-overwrite-value source position item)
  (let* ((lb (string-lower-bound source))
         (n (string-length source))
         (last (+ lb n -1)))
    (if (or (< position lb) (> position (+ last 1)))
        (strings-index-error "Overwrite index out of range"))
    (let* ((start (- position lb))
           (end (min n (+ start (string-length item)))))
      (string-append (substring source 0 start)
                     item
                     (if (< end n) (substring source end) "")))))

(define (strings-trim source side)
  (let* ((n (string-length source))
         (left (if (memv side '(0 2))
                   (let loop ((i 0))
                     (if (and (< i n) (char=? (string-ref source i) #\space))
                         (loop (+ i 1)) i))
                   0))
         (right (if (memv side '(1 2))
                    (let loop ((i n))
                      (if (and (> i left)
                               (char=? (string-ref source (- i 1)) #\space))
                          (loop (- i 1)) i))
                    n)))
    (substring source left right)))

(define (make-character-set-from-ranges set-type ranges)
  (let* ((dims (array-type-dims set-type))
         (elems (make-vector (character-set-size dims) #f)))
    (for-each
     (lambda (range)
       (vector-fill! elems #t (car range) (+ (cdr range) 1)))
     ranges)
    (make-array-value-dims set-type dims elems)))

(define (character-set-size dims)
  (+ (- (discrete-position (caddr (car dims)))
        (discrete-position (cadr (car dims)))) 1))

(define (character-set-value? value)
  (and (array-value? value)
       (let* ((type (array-value-type value))
              (elem (array-element-type type))
              (dims (array-value-dims value)))
         (and (scalar-type? elem)
              (eq? (scalar-base elem) 'boolean)
              (memq (array-index-name type)
                    '(character wide_character wide_wide_character))
              (= (length dims) 1)
              (= (discrete-position (cadr (car dims))) 0)
              (= (vector-length (array-value-elems value))
                 (character-set-size dims))))))

(define (make-empty-character-set type)
  (let* ((dims (array-type-dims type))
         (size (character-set-size dims))
         (elems (make-vector size #f)))
    (make-array-value-dims type dims elems)))

(define (character-set-add! set char)
  (vector-set! (array-value-elems set)
               (char->integer char) #t)
  set)

(define (character-set-from-value type value)
  (let ((set (make-empty-character-set type)))
    (define (add-range! low high)
      (let loop ((i (char->integer low)))
        (when (<= i (char->integer high))
          (vector-set! (array-value-elems set) i #t)
          (loop (+ i 1)))))
    (define (add-record! record)
      (let ((low (location-get
                  (record-field-location record 'low)))
            (high (location-get
                   (record-field-location record 'high))))
        (if (and (char? low) (char? high))
            (add-range! low high)
            (ada-internal-error "To_Set range needs characters"))))
    (cond
      ((char? value) (character-set-add! set value))
      ((string? value)
       (let loop ((i 0))
         (when (< i (string-length value))
           (character-set-add! set (string-ref value i))
           (loop (+ i 1)))))
      ((record-value? value) (add-record! value))
      ((array-value? value)
       (let* ((elems (array-value-elems value))
              (n (vector-length elems)))
         (let loop ((i 0))
           (when (< i n)
             (add-record! (vector-ref elems i))
             (loop (+ i 1))))))
      (else (ada-internal-error "To_Set needs a character or string")))
    set))

(define (character-set-to-string set)
  (let ((elems (array-value-elems set)))
    (let loop ((i 0) (chars '()))
      (if (>= i (vector-length elems))
          (list->string (reverse chars))
          (loop (+ i 1)
                (if (vector-ref elems i)
                    (cons (integer->char i) chars)
                    chars))))))

(define (character-set-binary op left right)
  (let* ((a (array-value-elems left))
         (b (array-value-elems right))
         (elems (make-vector (vector-length a) #f)))
    (let loop ((i 0))
      (when (< i (vector-length a))
        (vector-set! elems i
                     (case op
                       ((or) (or (vector-ref a i) (vector-ref b i)))
                       ((and) (and (vector-ref a i) (vector-ref b i)))
                       ((xor) (not (eq? (vector-ref a i) (vector-ref b i))))
                       ((difference)
                        (and (vector-ref a i) (not (vector-ref b i))))
                       (else #f)))
        (loop (+ i 1))))
    (make-array-value-dims (array-value-type left)
                           (array-value-dims left) elems)))

(define (character-set-complement set)
  (let* ((elems (array-value-elems set))
         (result (make-vector (vector-length elems) #f)))
    (let loop ((i 0))
      (when (< i (vector-length elems))
        (vector-set! result i (not (vector-ref elems i)))
        (loop (+ i 1))))
    (make-array-value-dims (array-value-type set)
                           (array-value-dims set) result)))

(define (character-set-subset? left right)
  (let ((a (array-value-elems left))
        (b (array-value-elems right)))
    (let loop ((i 0))
      (or (>= i (vector-length a))
          (and (or (not (vector-ref a i)) (vector-ref b i))
               (loop (+ i 1)))))))

(define surrogate-characters-supported?
  (guard (e (#t #f))
    (integer->char #xD800)
    #t))

(define (identity-mapping-template size)
  (let ((entry (assv size *identity-mapping-templates*)))
    (if entry
        (cdr entry)
        (let ((template (make-vector size #\nul)))
          (let loop ((i 0))
            (when (< i size)
              ;; Surrogate code points are not Unicode scalar values and
              ;; implementations such as Guile reject integer->char on them.
              ;; Keep exact identity mapping where the host permits it (TR7).
              (vector-set! template i
                           (if (and (not surrogate-characters-supported?)
                                    (>= i #xD800) (<= i #xDFFF))
                               #\nul
                               (integer->char i)))
              (loop (+ i 1))))
          (state-set-identity-mapping-templates! (cons (cons size template) *identity-mapping-templates*))
          template))))

(define (identity-character-mapping type)
  (let* ((dims (array-type-dims type))
         (size (character-set-size dims))
         (elems (vector-copy (identity-mapping-template size))))
    (make-array-value-dims type dims elems)))

(define (character-mapping-value? value)
  (and (array-value? value)
       (= (vector-length (array-value-elems value)) 256)))

(define (string-index-non-blank string)
  (let ((low (string-lower-bound string)))
    (let loop ((i 0))
      (if (>= i (string-length string))
          0
          (if (char=? (string-ref string i) #\space)
              (loop (+ i 1))
              (+ low i))))))

(define (string-head string count . pad-arg)
  (let ((n (string-length string))
        (pad (if (pair? pad-arg) (car pad-arg) #\space)))
    (if (>= n count)
        (substring string 0 count)
        (string-append string (make-string (- count n) pad)))))

(define (string-tail string count . pad-arg)
  (let ((n (string-length string))
        (pad (if (pair? pad-arg) (car pad-arg) #\space)))
    (if (>= n count)
        (substring string (- n count) n)
        (string-append (make-string (- count n) pad) string))))

(define (string-character-in-set? char set)
  (vector-ref (array-value-elems set) (char->integer char)))

(define (string-index-set source set membership backward?)
  (let ((low (string-lower-bound source))
        (n (string-length source)))
    (let loop ((i (if backward? (- n 1) 0)))
      (cond ((or (< i 0) (>= i n)) 0)
            ((eq? (string-character-in-set?
                   (string-ref source i) set)
                  (if (eq? membership 'outside) #f #t))
             (+ low i))
            (else (loop (if backward? (- i 1) (+ i 1))))))))

(define (string-mutate-copy! target source)
  (let ((n (min (string-length target) (string-length source))))
    (let loop ((i 0))
      (when (< i n)
        (string-set! target i (string-ref source i))
        (loop (+ i 1))))))

(define (string-all-char? text char)
  (let loop ((i 0))
    (or (>= i (string-length text))
        (and (char=? (string-ref text i) char)
             (loop (+ i 1))))))

(define (strings-enum-index value default)
  (if (enum-value? value) (enum-value-index value) default))

(define (strings-truncation-kind value default)
  (case (strings-enum-index value default)
    ((0) 'left)
    ((1) 'right)
    ((4) 'error)
    (else default)))

(define (strings-justify-kind value default)
  (case (strings-enum-index value default)
    ((0) 'left)
    ((1) 'right)
    ((3) 'center)
    (else default)))

(define (strings-index-error message)
  (raise (list 'ada-exception *strings-index-error* message)))

(define (string-move-value source target drop justify pad)
  (let* ((n (string-length target))
         (m (string-length source))
         (text
          (cond
            ((= m n) source)
            ((> m n)
             (case drop
               ((left) (substring source (- m n) m))
               ((right) (substring source 0 n))
               ((error)
                (cond
                  ((eq? justify 'left)
                   (let ((dropped (substring source n m)))
                     (if (string-all-char? dropped pad)
                         (substring source 0 n)
                         (raise (list 'ada-exception
                                      *strings-length-error*
                                      "move would truncate non-pad data")))))
                  ((eq? justify 'right)
                   (let ((dropped (substring source 0 (- m n))))
                     (if (string-all-char? dropped pad)
                         (substring source (- m n) m)
                         (raise (list 'ada-exception
                                      *strings-length-error*
                                      "move would truncate non-pad data")))))
                  (else
                   (raise (list 'ada-exception *strings-length-error*
                                "move length mismatch")))))
               (else (substring source 0 n))))
            (else
             (let* ((amount (- n m))
                    (padding (make-string amount pad)))
               (case justify
                 ((right) (string-append padding source))
                 ((center)
                  (let ((left-pad (quotient amount 2)))
                    (string-append (make-string left-pad pad)
                                   source
                                   (make-string (- amount left-pad) pad))))
                 (else (string-append source padding))))))))
    (string-mutate-copy! target text)
    target))

(define (string-translate-by text mapping)
  (cond
    ((or (character-mapping-value? mapping)
         (and (array-value? mapping)
              (>= (vector-length (array-value-elems mapping)) 256)))
     (string-translate-value text mapping))
    ((access-value? mapping)
     (let ((proc (dereference-access mapping)))
       (list->string
        (map (lambda (ch) (*invoke-mapping-function* proc ch))
             (string->list text)))))
    (else text)))

(define (string-translate-value string mapping)
  (let* ((mapping-elems (array-value-elems mapping))
         (result (string-copy string)))
    (let loop ((i 0))
      (when (< i (string-length result))
        (string-set! result i
                     (vector-ref mapping-elems
                                 (char->integer (string-ref result i))))
        (loop (+ i 1))))
    result))

(define (mapping-selected-chars mapping pick)
  (let* ((elems (array-value-elems mapping))
         (n (vector-length elems))
         (chars '()))
    (let loop ((i 0))
      (when (< i n)
        (let* ((target (vector-ref elems i))
               ;; Some hosts cannot represent every code point (for
               ;; example surrogate positions); skip those rather than
               ;; failing while building a domain/range string.
               (source (and (char? target)
                            (guard (e (#t #f)) (integer->char i)))))
          (when (and source (not (char=? target source)))
            (set! chars
                  (cons (if (eq? pick 'domain) source target)
                        chars))))
        (loop (+ i 1))))
    (let ((result (list->string (reverse chars))))
      (register-string-lower-bound! result 1)
      result)))

(define (mapping-domain mapping)
  (mapping-selected-chars mapping 'domain))

(define (mapping-range mapping)
  (mapping-selected-chars mapping 'range))

(define (case-insensitive-text value)
  (cond ((bounded-value? value) (bounded-text value))
        ((unbounded-value? value) (unbounded-text value))
        (else value)))

(define (equal-case-insensitive a b)
  (string-ci=? (case-insensitive-text a) (case-insensitive-text b)))

(define (less-case-insensitive a b)
  (string-ci<? (case-insensitive-text a) (case-insensitive-text b)))

(define (make-unbounded-type name) (list 'unbounded-string name))

(define (unbounded-type? t)
  (and (pair? t) (eq? (car t) 'unbounded-string)))

(define (make-unbounded text) (vector 'unbounded text))

(define (unbounded-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'unbounded)))

(define (unbounded-text v) (vector-ref v 1))

(define (unbounded-as-text value)
  (cond ((unbounded-value? value) (unbounded-text value))
        ((char? value) (string value))
        (else value)))

(define (string-apply-character-mapping text mapping)
  (let ((elems (array-value-elems mapping))
        (result (string-copy text)))
    (let loop ((i 0))
      (when (< i (string-length result))
        (string-set! result i
                     (vector-ref elems
                                 (char->integer (string-ref result i))))
        (loop (+ i 1))))
    result))

(define (strings-comparison-text value)
  (cond ((unbounded-value? value) (unbounded-text value))
        ((bounded-value? value) (bounded-text value))
        (else value)))

(define (strings-value-equal? a b)
  (let ((ta (strings-comparison-text a))
        (tb (strings-comparison-text b)))
    (cond ((and (string? ta) (string? tb)) (string=? ta tb))
          ((and (number-value? ta) (number-value? tb)) (= ta tb))
          ((and (char? ta) (char? tb)) (char=? ta tb))
          ((and (boolean-value? ta) (boolean-value? tb)) (eq? ta tb))
          (else (eq? ta tb)))))

(define (strings-compare-values a b op)
  (let ((ta (strings-comparison-text a))
        (tb (strings-comparison-text b)))
    (cond ((and (string? ta) (string? tb))
           (cond ((eq? op <) (string<? ta tb))
                 ((eq? op >) (string>? ta tb))
                 ((eq? op <=) (string<=? ta tb))
                 ((eq? op >=) (string>=? ta tb))
                 (else #f)))
          ((and (number-value? ta) (number-value? tb)) (op ta tb))
          (else (op ta tb)))))

))
