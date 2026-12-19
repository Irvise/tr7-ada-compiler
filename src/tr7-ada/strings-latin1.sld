;;; Latin-1 character helpers and Ada.Characters.Handling package installer.
(define-library (tr7-ada strings-latin1)
  (export *latin1-names*
          install-characters-handling!
          latin1-basic-char
          latin1-lower-char
          latin1-upper-char)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (srfi 69)
          (only (tr7-ada values) builtin make-cell)
          (only (tr7-ada types) make-scalar-type)
          (only (tr7-ada env) define-object! define-proc! define-type! lookup-type make-frame mirror-package! register-package-frame!)
          (only (tr7-ada strings-wide) wide-wide-classification wide-wide-map-string)
          )
  (begin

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

))
