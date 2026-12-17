;;; Wide-character, character-handling and editing packages/helpers.
(define-library (tr7-ada strings-characters)
  (export *latin1-names* editing-bracket-ok? editing-uppercase-string
          editing-valid-picture? install-characters-handling!
          install-editing-package! install-wide-strings-package!
          install-wide-wide-package! latin1-basic-char latin1-lower-char
          latin1-upper-char make-picture picture-value-flag
          picture-value-string picture-value? string-char-position
          string-index-char wide-wide-classification wide-wide-lower-char
          wide-wide-map-string wide-wide-upper-char)
  (import (scheme base)
          (scheme char)
          (scheme write)
          (srfi 69)
          (tr7-ada util)
          (tr7-ada state)
          (tr7-ada values)
          (tr7-ada types)
          (tr7-ada env)
          (tr7-ada strings-core)
          )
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

))
