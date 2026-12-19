;;; Wide and wide-wide string packages and character classification helpers.
(define-library (tr7-ada strings-wide)
  (export install-wide-strings-package!
          install-wide-wide-package!
          wide-wide-classification
          wide-wide-lower-char
          wide-wide-map-string
          wide-wide-upper-char)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (srfi 69)
          (only (tr7-ada state) *translation-error*)
          (only (tr7-ada values) bounded-as-text builtin make-cell symbol-append)
          (only (tr7-ada types) array-type-dims array-value-elems make-access-type make-array-type-dims make-field-default make-record-type make-scalar-type make-string-type)
          (only (tr7-ada env) define-object! define-proc! define-type! find-package-frame lookup-proc lookup-type make-frame mirror-package! register-package-frame!)
          (only (tr7-ada strings-core) character-set-from-value character-set-size character-set-subset? character-set-to-string identity-character-mapping make-character-set-from-ranges make-empty-character-set mapping-domain mapping-range)
          )
  (begin

(define (install-wide-strings-package! env)
  (define-type! 'wide_character
               (make-scalar-type 'wide_character 'character (integer->char 0) (integer->char 65535)) env)
  (define-type! 'wide_string (make-string-type 'wide_string 1 #f) env)
  (let ((strings-frame (find-package-frame 'ada.strings)))
    (when strings-frame
      (define-object! 'wide_space
                      (make-cell (lookup-type 'wide_character env) #f #\space)
                      (list strings-frame))
      (mirror-package! 'ada.strings strings-frame env)))
  (let* ((wm-frame (make-frame))
         (wf-frame (make-frame))
         (handling-frame (make-frame))
         (boolean-type (lookup-type 'boolean env))
         (character-type (lookup-type 'character env))
         (sequence-type (make-string-type 'wide_character_sequence 1 #f))
         (set-dims (list (list 'wide_character 0 65535)))
         (set-type (make-array-type-dims
                    'wide_character_set 'wide_character 0 65535
                    boolean-type 'wide_character_set set-dims))
         (mapping-type (make-array-type-dims
                        'wide_character_mapping 'wide_character 0 65535
                        character-type 'wide_character_mapping set-dims)))
    (define-type! 'wide_character_sequence sequence-type (list wm-frame))
    (define-type! 'wide_character_set set-type (list wm-frame))
    (define-type! 'wide_character_mapping mapping-type (list wm-frame))
    (define-type! 'wide_character_mapping_function
                 (make-access-type 'wide_character_mapping_function #f)
                 (list wm-frame))
    (let* ((range-type
            (make-record-type
             'wide_character_range
             (list (list 'low (lookup-type 'wide_character env)
                         (make-field-default #f env
                                             (lookup-type 'wide_character env)))
                   (list 'high (lookup-type 'wide_character env)
                         (make-field-default #f env
                                             (lookup-type 'wide_character env))))))
           (ranges-dims (list (list 'wide_character_range #f #f)))
           (ranges-type
            (make-array-type-dims
             'wide_character_ranges 'wide_character_range 1 #f range-type
             'wide_character_ranges ranges-dims)))
      (define-type! 'wide_character_range range-type (list wm-frame))
      (define-type! 'wide_character_ranges ranges-type (list wm-frame)))
    (define-object! 'identity
                    (make-cell mapping-type #f
                               (identity-character-mapping mapping-type))
                    (list wm-frame))
    (define-object! 'null_set
                    (make-cell set-type #f
                               (make-empty-character-set set-type))
                    (list wm-frame))
    (let ((constants-frame (make-frame))
          (lower (identity-character-mapping mapping-type))
          (upper (identity-character-mapping mapping-type)))
      (let loop ((i (char->integer #\A)))
        (when (<= i (char->integer #\Z))
          (let* ((lower-char (integer->char (+ i 32)))
                 (upper-char (integer->char i))
                 (lower-index (char->integer lower-char)))
            (vector-set! (array-value-elems upper) lower-index upper-char)
            (vector-set! (array-value-elems lower) i lower-char))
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
                                  set-type '((32 . 126) (128 . 65535))))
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
                             (128 . 65535)))
        (cons 'basic_set '((65 . 90) (97 . 122) (198 . 198) (208 . 208)
                           (222 . 223) (230 . 230) (240 . 240) (254 . 254)))
        (cons 'iso_646_set '((0 . 127)))))
      (register-package-frame! 'ada.strings.wide_maps.wide_constants
                               constants-frame)
      (mirror-package! 'ada.strings.wide_maps.wide_constants
                       constants-frame env))
    (for-each
     (lambda (proc-name)
       (let ((proc (lookup-proc (symbol-append 'ada.strings.maps. proc-name)
                                env)))
         (when proc (define-proc! proc-name proc (list wm-frame)))))
     '(to_set to_sequence to_mapping value is_in is_subset to_domain to_range
       or and xor not -))
    (define-proc!
     'to_set
     (builtin "ada.strings.wide_maps.to_set"
              (lambda (args)
                (character-set-from-value set-type (car args))))
     (list wm-frame))
    (define-proc!
     'to_mapping
     (builtin "ada.strings.wide_maps.to_mapping"
              (lambda (args)
                (let* ((from (bounded-as-text (car args)))
                       (to (bounded-as-text (cadr args)))
                       (from (if (char? from) (string from) from))
                       (to (if (char? to) (string to) to)))
                  (if (not (= (string-length from) (string-length to)))
                      (raise (list 'ada-exception *translation-error*
                                   "unequal mapping lengths")))
                  (let ((mapping (identity-character-mapping mapping-type))
                        (seen (make-vector
                               (character-set-size
                                (array-type-dims mapping-type))
                               #f)))
                    (let loop ((i 0))
                      (when (< i (string-length from))
                        (let* ((from-char (string-ref from i))
                               (index (char->integer from-char)))
                          (if (vector-ref seen index)
                              (raise (list 'ada-exception *translation-error*
                                           "repeated mapping source"))
                              (begin
                                (vector-set! seen index #t)
                                (vector-set! (array-value-elems mapping)
                                             index (string-ref to i)))))
                        (loop (+ i 1))))
                    mapping))))
     (list wm-frame))
    (for-each
     (lambda (proc-name)
       (let ((proc (lookup-proc (symbol-append 'ada.strings.fixed. proc-name)
                                env)))
         (when proc (define-proc! proc-name proc (list wf-frame)))))
     '(index index_non_blank count head tail delete insert overwrite trim
       replace_slice translate move find_token *))
    (define-proc!
     'to_lower
     (builtin "ada.wide_characters.handling.to_lower"
              (lambda (args)
                (let ((value (car args)))
                  (if (string? value)
                      (wide-wide-map-string value wide-wide-lower-char)
                      (wide-wide-lower-char value)))))
     (list handling-frame))
    (define-proc!
     'to_upper
     (builtin "ada.wide_characters.handling.to_upper"
              (lambda (args)
                (let ((value (car args)))
                  (if (string? value)
                      (wide-wide-map-string value wide-wide-upper-char)
                      (wide-wide-upper-char value)))))
     (list handling-frame))
    (for-each
     (lambda (name)
       (define-proc!
        name
        (builtin (string-append "ada.wide_characters.handling."
                                (symbol->string name))
                 (lambda (args) (wide-wide-classification name (car args))))
        (list handling-frame)))
     '(is_control is_letter is_lower is_upper is_digit is_decimal_digit
       is_hexadecimal_digit is_alphanumeric is_special is_line_terminator
       is_mark is_other_format is_punctuation_connector is_space is_graphic))
    (register-package-frame! 'ada.strings.wide_maps wm-frame)
    (register-package-frame! 'ada.strings.wide_fixed wf-frame)
    (register-package-frame! 'wide_maps wm-frame)
    (register-package-frame! 'wide_fixed wf-frame)
    (register-package-frame! 'ada.wide_characters.handling handling-frame)
    (mirror-package! 'ada.strings.wide_maps wm-frame env)
    (mirror-package! 'wide_maps wm-frame env)
    (mirror-package! 'wide_fixed wf-frame env)
    (mirror-package! 'ada.strings.wide_fixed wf-frame env)
    (mirror-package! 'ada.wide_characters.handling handling-frame env)))

(define (wide-wide-lower-char ch)
  (let ((code (char->integer ch)))
    (integer->char
     (cond ((and (>= code 65) (<= code 90)) (+ code 32))
           ((and (>= code 192) (<= code 214)) (+ code 32))
           ((and (>= code 216) (<= code 222)) (+ code 32))
           ((and (>= code #x391) (<= code #x3A1)) (+ code 32))
           ((and (>= code #x3A3) (<= code #x3A9)) (+ code 32))
           ((and (>= code #x400) (<= code #x40F)) (+ code 80))
           ((and (>= code #x410) (<= code #x42F)) (+ code 32))
           (else code)))))

(define (wide-wide-upper-char ch)
  (let ((code (char->integer ch)))
    (integer->char
     (cond ((and (>= code 97) (<= code 122)) (- code 32))
           ((and (>= code 224) (<= code 246)) (- code 32))
           ((and (>= code 248) (<= code 254)) (- code 32))
           ((= code #x3C2) #x3A3)
           ((and (>= code #x3B1) (<= code #x3C1)) (- code 32))
           ((and (>= code #x3C3) (<= code #x3C9)) (- code 32))
           ((and (>= code #x430) (<= code #x44F)) (- code 32))
           ((and (>= code #x450) (<= code #x45F)) (- code 80))
           (else code)))))

(define (wide-wide-map-string text proc)
  (list->string (map proc (string->list text))))

(define (wide-wide-classification name ch)
  (let ((code (char->integer ch))
        (name (if (eq? name 'is_decimal_digit) 'is_digit name)))
    (case name
      ((is_control) (or (< code 32) (and (>= code 127) (<= code 159))))
      ((is_letter) (or (and (>= code 65) (<= code 90))
                       (and (>= code 97) (<= code 122))
                       (= code 170) (= code 181) (= code 186)
                       (and (>= code 192) (<= code 214))
                       (and (>= code 216) (<= code 246))
                       (and (>= code 248) (<= code 255))
                       (and (>= code 256) (<= code 383))
                       (and (>= code #x391) (<= code #x3C9))
                       (and (>= code #x400) (<= code #x45F))
                       (and (>= code #x5D0) (<= code #x5EA))))
      ((is_lower) (or (and (>= code 97) (<= code 122))
                      (= code 170) (= code 181) (= code 186)
                      (and (>= code 223) (<= code 246))
                      (and (>= code 248) (<= code 255))
                      (= code 305)
                      (and (>= code #x3B1) (<= code #x3C9))
                      (and (>= code #x430) (<= code #x45F))))
      ((is_upper) (or (and (>= code 65) (<= code 90))
                      (and (>= code 192) (<= code 214))
                      (and (>= code 216) (<= code 222))
                      (= code 304)
                      (and (>= code #x391) (<= code #x3A9))
                      (and (>= code #x400) (<= code #x42F))))
      ((is_digit) (and (>= code 48) (<= code 57)))
      ((is_hexadecimal_digit)
       (or (and (>= code 48) (<= code 57))
           (and (>= code 65) (<= code 70))
           (and (>= code 97) (<= code 102))))
      ((is_alphanumeric)
       (or (wide-wide-classification 'is_letter ch)
           (wide-wide-classification 'is_digit ch)))
      ((is_special) (or (= code 32) (and (>= code 33) (<= code 47))
                        (and (>= code 58) (<= code 64))
                        (and (>= code 91) (<= code 96))
                        (and (>= code 123) (<= code 126)) (and (>= code 160) (<= code 191) (not (= code 170)) (not (= code 181)) (not (= code 186)))
                        (= code 215) (= code 247)
                        (and (>= code #x2000) (<= code #x2BFF))))
      ((is_line_terminator) (or (and (>= code 10) (<= code 13)) (= code 133)))
      ((is_mark) #f)
      ((is_other_format) (or (= code 173) (= code #x200B)))
      ((is_punctuation_connector) (= code 95))
      ((is_space) (or (= code 32) (= code 160)))
      ((is_graphic) (and (>= code 32) (not (and (>= code 127) (<= code 159)))))
      (else #f))))

(define (install-wide-wide-package! env)
  (define-type! 'wide_wide_character
               (make-scalar-type 'wide_wide_character 'character
                                 (integer->char 0) (integer->char 1114111))
               env)
  (define-type! 'wide_wide_string (make-string-type 'wide_wide_string 1 #f)
               env)
  (let ((strings-frame (find-package-frame 'ada.strings)))
    (when strings-frame
      (define-object! 'wide_wide_space
                      (make-cell (lookup-type 'wide_wide_character env)
                                 #f #\space)
                      (list strings-frame))
      (mirror-package! 'ada.strings strings-frame env)))
  (let* ((wm-frame (make-frame))
         (wf-frame (make-frame))
         (handling-frame (make-frame))
         (conversions-frame (make-frame))
         (boolean-type (lookup-type 'boolean env))
         (character-type (lookup-type 'character env))
         (sequence-type (make-string-type 'wide_wide_character_sequence 1 #f))
         (set-dims (list (list 'wide_wide_character 0 1114111)))
         (set-type (make-array-type-dims
                    'wide_wide_character_set 'wide_wide_character 0 1114111
                    boolean-type 'wide_wide_character_set set-dims))
         (mapping-type (make-array-type-dims
                        'wide_wide_character_mapping 'wide_wide_character
                        0 1114111 character-type
                        'wide_wide_character_mapping set-dims)))
    (define-type! 'wide_wide_character_sequence sequence-type (list wm-frame))
    (define-type! 'wide_wide_character_set set-type (list wm-frame))
    (define-type! 'wide_wide_character_mapping mapping-type (list wm-frame))
    (define-type! 'wide_wide_character_mapping_function
                 (make-access-type 'wide_wide_character_mapping_function #f)
                 (list wm-frame))
    (let* ((range-type
            (make-record-type
             'wide_wide_character_range
             (list (list 'low (lookup-type 'wide_wide_character env)
                         (make-field-default #f env
                                             (lookup-type 'wide_wide_character env)))
                   (list 'high (lookup-type 'wide_wide_character env)
                         (make-field-default #f env
                                             (lookup-type 'wide_wide_character env))))))
           (ranges-dims (list (list 'wide_wide_character_range #f #f)))
           (ranges-type
            (make-array-type-dims
             'wide_wide_character_ranges 'wide_wide_character_range 1 #f range-type
             'wide_wide_character_ranges ranges-dims)))
      (define-type! 'wide_wide_character_range range-type (list wm-frame))
      (define-type! 'wide_wide_character_ranges ranges-type (list wm-frame)))
    (define-object! 'identity
                    (make-cell mapping-type #f
                               (identity-character-mapping mapping-type))
                    (list wm-frame))
    (define-object! 'null_set
                    (make-cell set-type #f
                               (make-empty-character-set set-type))
                    (list wm-frame))
    (define-proc!
     'to_set
     (builtin "ada.strings.wide_wide_maps.to_set"
              (lambda (args)
                (character-set-from-value set-type (car args))))
     (list wm-frame))
    (define-proc!
     'to_sequence
     (builtin "ada.strings.wide_wide_maps.to_sequence"
              (lambda (args) (character-set-to-string (car args))))
     (list wm-frame))
    (define-proc!
     'is_in
     (builtin "ada.strings.wide_wide_maps.is_in"
              (lambda (args)
                (vector-ref (array-value-elems (cadr args))
                            (char->integer (car args)))))
     (list wm-frame))
    (define-proc!
     'is_subset
     (builtin "ada.strings.wide_wide_maps.is_subset"
              (lambda (args)
                (character-set-subset? (car args) (cadr args))))
     (list wm-frame))
    (define-proc!
     'value
     (builtin "ada.strings.wide_wide_maps.value"
              (lambda (args)
                (vector-ref (array-value-elems (car args))
                            (char->integer (cadr args)))))
     (list wm-frame))
    (define-proc!
     'to_domain
     (builtin "ada.strings.wide_wide_maps.to_domain"
              (lambda (args) (mapping-domain (car args))))
     (list wm-frame))
    (define-proc!
     'to_range
     (builtin "ada.strings.wide_wide_maps.to_range"
              (lambda (args) (mapping-range (car args))))
     (list wm-frame))
    (define-proc!
     'to_mapping
     (builtin "ada.strings.wide_wide_maps.to_mapping"
              (lambda (args)
                (let* ((from (bounded-as-text (car args)))
                       (to (bounded-as-text (cadr args)))
                       (from (if (char? from) (string from) from))
                       (to (if (char? to) (string to) to)))
                  (if (not (= (string-length from) (string-length to)))
                      (raise (list 'ada-exception *translation-error*
                                   "unequal mapping lengths")))
                  (let ((mapping (identity-character-mapping mapping-type))
                        (seen (make-vector
                               (character-set-size
                                (array-type-dims mapping-type))
                               #f)))
                    (let loop ((i 0))
                      (when (< i (string-length from))
                        (let* ((fc (string-ref from i))
                               (index (char->integer fc)))
                          (if (vector-ref seen index)
                              (raise (list 'ada-exception *translation-error*
                                           "repeated mapping source"))
                              (begin
                                (vector-set! seen index #t)
                                (vector-set! (array-value-elems mapping)
                                             index (string-ref to i)))))
                        (loop (+ i 1))))
                    mapping))))
     (list wm-frame))
    (for-each
     (lambda (proc-name)
       (let ((proc (lookup-proc (symbol-append 'ada.strings.maps. proc-name)
                                env)))
         (when proc (define-proc! proc-name proc (list wm-frame)))))
     '(or and xor not -))
    (for-each
     (lambda (proc-name)
       (let ((proc (lookup-proc (symbol-append 'ada.strings.fixed. proc-name)
                                env)))
         (when proc (define-proc! proc-name proc (list wf-frame)))))
     '(index index_non_blank count head tail delete insert overwrite trim
       replace_slice translate move find_token *))
    (define-proc!
     'to_lower
     (builtin "ada.wide_wide_characters.handling.to_lower"
              (lambda (args)
                (let ((value (car args)))
                  (if (string? value)
                      (wide-wide-map-string value wide-wide-lower-char)
                      (wide-wide-lower-char value)))))
     (list handling-frame))
    (define-proc!
     'to_upper
     (builtin "ada.wide_wide_characters.handling.to_upper"
              (lambda (args)
                (let ((value (car args)))
                  (if (string? value)
                      (wide-wide-map-string value wide-wide-upper-char)
                      (wide-wide-upper-char value)))))
     (list handling-frame))
    (for-each
     (lambda (name)
       (define-proc!
        name
        (builtin (string-append "ada.wide_wide_characters.handling."
                                (symbol->string name))
                 (lambda (args) (wide-wide-classification name (car args))))
        (list handling-frame)))
     '(is_control is_letter is_lower is_upper is_digit is_decimal_digit
       is_hexadecimal_digit is_alphanumeric is_special is_line_terminator
       is_mark is_other_format is_punctuation_connector is_space is_graphic))
    (define-proc!
     'to_wide_wide_character
     (builtin "ada.characters.conversions.to_wide_wide_character"
              (lambda (args) (car args)))
     (list conversions-frame))
    (define-proc!
     'to_wide_wide_string
     (builtin "ada.characters.conversions.to_wide_wide_string"
              (lambda (args) (car args)))
     (list conversions-frame))
    (define-proc!
     'to_wide_character
     (builtin "ada.characters.conversions.to_wide_character"
              (lambda (args) (car args)))
     (list conversions-frame))
    (define-proc!
     'to_wide_string
     (builtin "ada.characters.conversions.to_wide_string"
              (lambda (args) (car args)))
     (list conversions-frame))
    (define-proc!
     'to_character
     (builtin "ada.characters.conversions.to_character"
              (lambda (args) (car args)))
     (list conversions-frame))
    (define-proc!
     'to_string
     (builtin "ada.characters.conversions.to_string"
              (lambda (args) (car args)))
     (list conversions-frame))
    (register-package-frame! 'ada.strings.wide_wide_maps wm-frame)
    (register-package-frame! 'ada.strings.wide_wide_fixed wf-frame)
    (register-package-frame! 'wide_wide_maps wm-frame)
    (register-package-frame! 'wide_wide_fixed wf-frame)
    (register-package-frame! 'ada.wide_wide_characters.handling
                             handling-frame)
    (register-package-frame! 'ada.characters.conversions conversions-frame)
    (mirror-package! 'ada.strings.wide_wide_maps wm-frame env)
    (mirror-package! 'wide_wide_maps wm-frame env)
    (mirror-package! 'wide_wide_fixed wf-frame env)
    (mirror-package! 'ada.strings.wide_wide_fixed wf-frame env)
    (mirror-package! 'ada.wide_wide_characters.handling handling-frame env)
    (mirror-package! 'ada.characters.conversions conversions-frame env)))

))
