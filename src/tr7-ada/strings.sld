;;; String handling, editing, wide character and unbounded string packages.
(define-library (tr7-ada strings)
  (export
    editing-uppercase-string
    editing-bracket-ok?
    string-index-char
    string-char-position
    editing-valid-picture?
    make-picture
    picture-value?
    picture-value-string
    picture-value-flag
    install-wide-strings-package!
    wide-wide-lower-char
    wide-wide-upper-char
    wide-wide-map-string
    wide-wide-classification
    latin1-lower-char
    latin1-upper-char
    latin1-basic-char
    *latin1-names*
    install-characters-handling!
    install-wide-wide-package!
    install-editing-package!
    register-string-lower-bound!
    register-string-upper-bound!
    string-lower-bound
    string-bounds-default?
    string-bounds-registered?
    string-upper-bound
    string-find
    strings-direction-index
    strings-trim-side
    string-trim-sets
    string-delete-value
    string-insert-value
    string-overwrite-value
    strings-trim
    make-character-set-from-ranges
    character-set-size
    character-set-value?
    make-empty-character-set
    character-set-add!
    character-set-from-value
    character-set-to-string
    character-set-binary
    character-set-complement
    character-set-subset?
    identity-mapping-template
    identity-character-mapping
    character-mapping-value?
    string-index-non-blank
    string-head
    string-tail
    string-character-in-set?
    string-index-set
    string-mutate-copy!
    string-all-char?
    strings-enum-index
    strings-truncation-kind
    strings-justify-kind
    strings-index-error
    string-move-value
    string-translate-by
    string-translate-value
    mapping-selected-chars
    mapping-domain
    mapping-range
    case-insensitive-text
    equal-case-insensitive
    less-case-insensitive
    make-unbounded-type
    unbounded-type?
    make-unbounded
    unbounded-value?
    unbounded-text
    unbounded-as-text
    string-apply-character-mapping
    install-unbounded-package!
    install-strings-package!)
  (import (scheme base)
          (scheme char)
          (scheme write)
          (srfi 69)
          (tr7-ada util)
          (tr7-ada state)
          (tr7-ada values)
          (tr7-ada types)
          (tr7-ada env))
  (begin
(define (editing-uppercase-string string)
  (list->string
   (map (lambda (c) (char-upcase c))
        (string->list string))))

(define (editing-bracket-ok? picture)
  (let* ((n (string-length picture))
         (has-right (string-index-char picture #\> 0 0))
         (has-left (string-index-char picture #\< 0 0)))
    (if has-right
        (and (> n 1)
             (char=? (string-ref picture (- n 1)) #\>)
             has-left
             (char=? (string-ref picture 0) #\<)
             (not (string-index-char picture #\> 0 1)))
        (not has-left))))

(define (string-index-char string char start count)
  (let loop ((i start) (seen 0))
    (cond ((>= i (string-length string)) #f)
          ((char=? (string-ref string i) char)
           (if (= seen count) #t (loop (+ i 1) (+ seen 1))))
          (else (loop (+ i 1) seen)))))

(define (string-char-position string char)
  (let loop ((i 0))
    (cond ((>= i (string-length string)) #f)
          ((char=? (string-ref string i) char) i)
          (else (loop (+ i 1))))))

(define (editing-valid-picture? picture)
  (let* ((upper (editing-uppercase-string picture))
         (n (string-length upper))
         (allowed '(#\< #\> #\+ #\- #\$ #\# #\* #\Z #\9 #\.
                    #\V #\_ #\/ #\B #\0))
         (base? (lambda (c) (memv c '(#\9 #\Z #\* #\$ #\#))))
         (has-base
          (let loop ((i 0))
            (and (< i n)
                 (or (base? (string-ref upper i))
                     (loop (+ i 1)))))))
    (and (> n 0)
         (<= n 50)
         (not (string-index-char upper #\( 0 0))
         (not (string-index-char upper #\) 0 0))
         (let loop ((i 0))
           (or (>= i n)
               (and (memv (string-ref upper i) allowed)
                    (loop (+ i 1)))))
         (editing-bracket-ok? upper)
         (not (and (string-index-char upper #\* 0 0)
                   (string-index-char upper #\Z 0 0)))
         (not (and (string-index-char upper #\$ 0 0)
                   (string-index-char upper #\# 0 0)))
         (let ((radices
                (+ (if (string-index-char upper #\. 0 0) 1 0)
                   (if (string-index-char upper #\V 0 0) 1 0))))
           (<= radices 1))
         (or has-base
             (and (not (string-index-char upper #\B 0 0))
                  (or (string-index-char upper #\+ 0 0)
                      (string-index-char upper #\- 0 0))))
         (not (and (string-index-char upper #\+ 0 0)
                   (string-index-char upper #\- 0 0)))
         (let* ((first-base
                 (let loop ((i 0))
                   (cond ((>= i n) #f)
                         ((base? (string-ref upper i)) i)
                         (else (loop (+ i 1))))))
                (last-base
                 (let loop ((i (- n 1)))
                   (cond ((< i 0) #f)
                         ((base? (string-ref upper i)) i)
                         (else (loop (- i 1)))))))
           (or (not first-base)
               (not (and (let loop ((i 0))
                            (and (< i first-base)
                                 (or (memv (string-ref upper i) '(#\+ #\-))
                                     (loop (+ i 1)))))
                         (let loop ((i (+ last-base 1)))
                           (and (< i n)
                                (or (memv (string-ref upper i) '(#\+ #\-))
                                    (loop (+ i 1))))))))))))

(define (make-picture string flag)
  (vector 'picture string flag))
(define (picture-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'picture)))
(define (picture-value-string v) (vector-ref v 1))
(define (picture-value-flag v) (vector-ref v 2))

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

(define (latin1-lower-char ch)
  (let ((code (char->integer ch)))
    (integer->char
     (cond ((and (>= code 65) (<= code 90)) (+ code 32))
           ((and (>= code 192) (<= code 214)) (+ code 32))
           ((and (>= code 216) (<= code 222)) (+ code 32))
           (else code)))))

(define (latin1-upper-char ch)
  (let ((code (char->integer ch)))
    (integer->char
     (cond ((and (>= code 97) (<= code 122)) (- code 32))
           ((and (>= code 224) (<= code 246) (not (= code 247))) (- code 32))
           ((and (>= code 248) (<= code 254)) (- code 32))
           (else code)))))

(define (latin1-basic-char ch)
  (let ((code (char->integer ch)))
    (integer->char
     (cond
       ((or (and (>= code 65) (<= code 90))
            (and (>= code 97) (<= code 122))
            (and (>= code 48) (<= code 57))
            (= code 198) (= code 208) (= code 222)
            (= code 230) (= code 240) (= code 254)) code)
       ((and (>= code 192) (<= code 197)) 65)
       ((= code 198) 65)
       ((= code 199) 67)
       ((and (>= code 200) (<= code 203)) 69)
       ((and (>= code 204) (<= code 207)) 73)
       ((= code 208) 68)
       ((= code 209) 78)
       ((and (>= code 210) (<= code 214)) 79)
       ((= code 216) 79)
       ((and (>= code 217) (<= code 220)) 85)
       ((= code 221) 89)
       ((= code 222) 84)
       ((and (>= code 224) (<= code 229)) 97)
       ((= code 230) 97)
       ((= code 231) 99)
       ((and (>= code 232) (<= code 235)) 101)
       ((and (>= code 236) (<= code 239)) 105)
       ((= code 240) 100)
       ((= code 241) 110)
       ((and (>= code 242) (<= code 246)) 111)
       ((= code 248) 111)
       ((and (>= code 249) (<= code 252)) 117)
       ((= code 253) 121)
       ((= code 254) 116)
       ((= code 255) 121)
       (else code)))))

(define *latin1-names*
  '((nul . 0) (soh . 1) (stx . 2) (etx . 3) (eot . 4) (enq . 5)
    (ack . 6) (bel . 7) (bs . 8) (ht . 9) (lf . 10) (vt . 11)
    (ff . 12) (cr . 13) (so . 14) (si . 15) (dle . 16) (dc1 . 17)
    (dc2 . 18) (dc3 . 19) (dc4 . 20) (nak . 21) (syn . 22)
    (etb . 23) (can . 24) (em . 25) (sub . 26) (esc . 27)
    (fs . 28) (gs . 29) (rs . 30) (us . 31) (del . 127)
    (space . 32) (exclam . 33) (quotation . 34) (number_sign . 35)
    (dollar_sign . 36) (percent_sign . 37) (ampersand . 38)
    (apostrophe . 39) (left_parenthesis . 40) (right_parenthesis . 41)
    (asterisk . 42) (plus_sign . 43) (comma . 44) (hyphen . 45)
    (full_stop . 46) (solidus . 47) (colon . 58) (semicolon . 59)
    (less_than_sign . 60) (equals_sign . 61) (greater_than_sign . 62)
    (question . 63) (commercial_at . 64) (left_square_bracket . 91)
    (reverse_solidus . 92) (right_square_bracket . 93)
    (circumflex . 94) (low_line . 95) (grave . 96)
    (left_curly_bracket . 123) (vertical_line . 124)
    (right_curly_bracket . 125) (tilde . 126)
    (nbsp . 160) (no_break_space . 160)
    (currency_sign . 164) (section_sign . 167) (degree_sign . 176)
    (plus_minus_sign . 177) (superscript_one . 185) (superscript_two . 178)
    (superscript_three . 179) (acute . 180) (pilcrow_sign . 182)
    (middle_dot . 183) (right_angle_quotation . 187)
    (fraction_one_quarter . 188) (fraction_one_half . 189)
    (fraction_three_quarters . 190)
    (ssa . 134) (cent_sign . 162) (cedilla . 184)
    (pad . 128) (hop . 129) (bph . 130) (nbh . 131) (ind . 132)
    (nel . 133) (esa . 135) (hts . 136) (htj . 137) (vts . 138)
    (pld . 139) (plu . 140) (ri . 141) (ss2 . 142) (ss3 . 143)
    (dcs . 144) (pu1 . 145) (pu2 . 146) (sts . 147) (cch . 148)
    (mw . 149) (spa . 150) (epa . 151) (sos . 152) (sgc . 153)
    (sci . 154) (csi . 155) (st . 156) (osc . 157) (pm . 158) (apc . 159)
    (reserved_128 . 128) (broken_bar . 166) (inverted_question . 191)
    (minus_sign . 45) (paragraph_sign . 182) (pound_sign . 163)
    (ring_above . 176) (yen_sign . 165)
    (is1 . 28) (is2 . 29) (is3 . 30) (is4 . 31)
    (uc_a_grave . 192) (uc_a_acute . 193) (uc_a_circumflex . 194)
    (uc_a_tilde . 195) (uc_a_diaeresis . 196) (uc_a_ring . 197)
    (uc_ae_diphthong . 198) (uc_c_cedilla . 199)
    (uc_e_grave . 200) (uc_e_acute . 201) (uc_e_circumflex . 202)
    (uc_e_diaeresis . 203) (uc_i_grave . 204) (uc_i_acute . 205)
    (uc_i_circumflex . 206) (uc_i_diaeresis . 207)
    (uc_icelandic_eth . 208) (uc_n_tilde . 209)
    (uc_o_grave . 210) (uc_o_acute . 211) (uc_o_circumflex . 212)
    (uc_o_tilde . 213) (uc_o_diaeresis . 214) (uc_o_oblique_stroke . 216)
    (uc_u_grave . 217) (uc_u_acute . 218) (uc_u_circumflex . 219)
    (uc_u_diaeresis . 220) (uc_y_acute . 221)
    (uc_icelandic_thorn . 222) (lc_german_sharp_s . 223)
    (lc_a_grave . 224) (lc_a_acute . 225) (lc_a_circumflex . 226)
    (lc_a_tilde . 227) (lc_a_diaeresis . 228) (lc_a_ring . 229)
    (lc_ae_diphthong . 230) (lc_c_cedilla . 231)
    (lc_e_grave . 232) (lc_e_acute . 233) (lc_e_circumflex . 234)
    (lc_e_diaeresis . 235) (lc_i_grave . 236) (lc_i_acute . 237)
    (lc_i_circumflex . 238) (lc_i_diaeresis . 239)
    (lc_icelandic_eth . 240) (lc_n_tilde . 241)
    (lc_o_grave . 242) (lc_o_acute . 243) (lc_o_circumflex . 244)
    (lc_o_tilde . 245) (lc_o_diaeresis . 246)
    (lc_o_oblique_stroke . 248) (lc_u_grave . 249) (lc_u_acute . 250)
    (lc_u_circumflex . 251) (lc_u_diaeresis . 252)
    (lc_y_acute . 253) (lc_icelandic_thorn . 254) (lc_y_diaeresis . 255)))

(define (install-characters-handling! env)
  (let* ((frame (make-frame))
         (latin-frame (make-frame))
         (characters-frame (make-frame))
         (char-type (lookup-type 'character env)))
    (for-each
     (lambda (entry)
       (define-object! (car entry)
                       (make-cell char-type #f
                                  (integer->char (cdr entry)))
                       (list latin-frame)))
     *latin1-names*)
    (let loop ((code 65))
      (when (<= code 90)
        (define-object!
         (string->symbol (string-append "uc_" (string (integer->char (+ code 32)))))
         (make-cell char-type #f (integer->char code)) (list latin-frame))
        (define-object!
         (string->symbol (string-append "lc_" (string (integer->char (+ code 32)))))
         (make-cell char-type #f (integer->char (+ code 32))) (list latin-frame))
        (loop (+ code 1))))
    (define-proc!
     'to_lower
     (builtin "ada.characters.handling.to_lower"
              (lambda (args)
                (let ((value (car args)))
                  (if (string? value)
                      (wide-wide-map-string value latin1-lower-char)
                      (latin1-lower-char value)))))
     (list frame))
    (define-proc!
     'to_upper
     (builtin "ada.characters.handling.to_upper"
              (lambda (args)
                (let ((value (car args)))
                  (if (string? value)
                      (wide-wide-map-string value latin1-upper-char)
                      (latin1-upper-char value)))))
     (list frame))
    (define-proc!
     'to_basic
     (builtin "ada.characters.handling.to_basic"
              (lambda (args)
                (let ((value (car args)))
                  (if (string? value)
                      (wide-wide-map-string value latin1-basic-char)
                      (latin1-basic-char value)))))
     (list frame))
    (define-proc!
     'to_wide_character
     (builtin "ada.characters.handling.to_wide_character"
              (lambda (args) (car args)))
     (list frame))
    (define-proc!
     'to_wide_string
     (builtin "ada.characters.handling.to_wide_string"
              (lambda (args) (car args)))
     (list frame))
    (define-proc!
     'is_character
     (builtin "ada.characters.handling.is_character"
              (lambda (args) (<= (char->integer (car args)) 255)))
     (list frame))
    (define-proc!
     'is_string
     (builtin "ada.characters.handling.is_string"
              (lambda (args)
                (let loop ((chars (string->list (car args))))
                  (or (null? chars)
                      (and (<= (char->integer (car chars)) 255)
                           (loop (cdr chars)))))))
     (list frame))
    (define-proc!
     'to_character
     (builtin "ada.characters.handling.to_character"
              (lambda (args)
                (let ((value (car args))
                      (sub (if (>= (length args) 2) (cadr args) #\space)))
                  (if (<= (char->integer value) 255) value sub))))
     (list frame))
    (define-proc!
     'to_string
     (builtin "ada.characters.handling.to_string"
              (lambda (args)
                (let ((text (car args))
                      (sub (if (>= (length args) 2) (cadr args) #\space)))
                  (list->string
                   (map (lambda (ch)
                          (if (<= (char->integer ch) 255) ch sub))
                        (string->list text))))))
     (list frame))
    (for-each
     (lambda (name)
       (define-proc!
        name
        (builtin (string-append "ada.characters.handling."
                                (symbol->string name))
                 (lambda (args)
                   (let ((code (char->integer (car args))))
                     (if (and (>= code 160) (<= code 191))
                         (case name
                           ((is_special is_graphic) #t)
                           ((is_space) (= code 160))
                           ((is_other_format) (= code 173))
                           (else #f))
                         (wide-wide-classification name (car args))))))
        (list frame)))
     '(is_control is_letter is_lower is_upper is_digit is_decimal_digit
       is_hexadecimal_digit is_alphanumeric is_special is_line_terminator
       is_mark is_other_format is_punctuation_connector is_space is_graphic))
    (define-proc!
     'is_basic
     (builtin "ada.characters.handling.is_basic"
              (lambda (args)
                (let ((code (char->integer (car args))))
                  (or (and (>= code 65) (<= code 90))
                      (and (>= code 97) (<= code 122))
                      (= code 198) (= code 230)
                      (= code 208) (= code 240)
                      (= code 222) (= code 254)
                      (= code 223)))))
     (list frame))
    (define-type! 'iso_646
                 (make-scalar-type 'iso_646 'character
                                   (integer->char 0) (integer->char 127))
                 (list frame))
    (define-proc!
     'is_iso_646
     (builtin "ada.characters.handling.is_iso_646"
              (lambda (args)
                (let ((value (car args)))
                  (if (string? value)
                      (let loop ((chars (string->list value)))
                        (or (null? chars)
                            (and (<= (char->integer (car chars)) 127)
                                 (loop (cdr chars)))))
                      (<= (char->integer value) 127)))))
     (list frame))
    (define-proc!
     'to_iso_646
     (builtin "ada.characters.handling.to_iso_646"
              (lambda (args)
                (let ((value (car args))
                      (sub (if (>= (length args) 2) (cadr args) #\space)))
                  (if (string? value)
                      (list->string
                       (map (lambda (ch)
                              (if (<= (char->integer ch) 127) ch sub))
                            (string->list value)))
                      (if (<= (char->integer value) 127) value sub)))))
     (list frame))
    (register-package-frame! 'ada.characters.handling frame)
    (register-package-frame! 'ada.characters characters-frame)
    (register-package-frame! 'ada.characters.latin_1 latin-frame)
    (register-package-frame! 'latin_1 latin-frame)
    (register-package-frame! 'ascii latin-frame)
    (mirror-package! 'ada.characters.handling frame env)
    (mirror-package! 'handling frame env)
    (mirror-package! 'ada.characters characters-frame env)
    (mirror-package! 'ada.characters.latin_1 latin-frame env)
    (mirror-package! 'latin_1 latin-frame env)
    (mirror-package! 'ascii latin-frame env)))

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

(define (install-editing-package! env)
  (let* ((frame (make-frame))
         (picture-type (list 'picture-type 'ada.text_io.editing.picture)))
    (define-type! 'picture picture-type (list frame))
    (let ((error (make-exception-object 'ada.text_io.editing.picture_error)))
      (set! *picture-error* error)
      (define-object! 'picture_error (make-cell #f #f error) (list frame)))
    (define-object! 'max_picture_length
                    (make-cell (lookup-type 'integer env) #f 64)
                    (list frame))
    (define-proc!
     'valid
     (builtin "ada.text_io.editing.valid"
              (lambda (args)
                (let ((picture (car args))
                      (blank (if (>= (length args) 2) (cadr args) #f)))
                  (and (editing-valid-picture? picture)
                       (or (not blank)
                           (not (string-index-char
                                 (editing-uppercase-string picture)
                                 #\* 0 0)))))))
     (list frame))
    (define-proc!
     'to_picture
     (builtin "ada.text_io.editing.to_picture"
              (lambda (args)
                (let ((picture (car args))
                      (blank (if (>= (length args) 2) (cadr args) #f)))
                  (if (not (editing-valid-picture? picture))
                      (raise (list 'ada-exception *picture-error*
                                   "invalid picture string")))
                  (make-picture (editing-uppercase-string picture) blank))))
     (list frame))
    (define-proc!
     'pic_string
     (builtin "ada.text_io.editing.pic_string"
              (lambda (args) (picture-value-string (car args))))
     (list frame))
    (define-proc!
     'blank_when_zero
     (builtin "ada.text_io.editing.blank_when_zero"
              (lambda (args) (picture-value-flag (car args))))
     (list frame))
    (register-package-frame! 'ada.text_io.editing frame)
    (register-package-frame! 'editing frame)
    (mirror-package! 'ada.text_io.editing frame env)
    (mirror-package! 'editing frame env)))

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
  (let ((entry (assq size *identity-mapping-templates*)))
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
          (set! *identity-mapping-templates*
                (cons (cons size template) *identity-mapping-templates*))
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
        (let ((target (vector-ref elems i)))
          (when (and (char? target)
                     (not (char=? target (integer->char i))))
            (set! chars
                  (cons (if (eq? pick 'domain)
                            (integer->char i)
                            target)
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
                   (let loop ((i 0) (result ""))
                     (if (>= i count)
                         result
                         (loop (+ i 1) (string-append result text))))))))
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
           ((length_error) (set! *strings-length-error* exception))
           ((index_error) (set! *strings-index-error* exception))
           ((pattern_error) (set! *strings-pattern-error* exception)))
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
      (set! *translation-error* translation-error)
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
                      (let loop ((i 0) (result ""))
                        (if (>= i count)
                            result
                            (loop (+ i 1) (string-append result item))))))))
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
