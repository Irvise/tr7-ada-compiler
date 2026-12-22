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
          (only (tr7-ada character-names) *latin1-names*)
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
    (register-package-frame! 'standard.ascii latin-frame)
    (mirror-package! 'ada.characters.handling frame env)
    (mirror-package! 'handling frame env)
    (mirror-package! 'ada.characters characters-frame env)
    (mirror-package! 'ada.characters.latin_1 latin-frame env)
    (mirror-package! 'latin_1 latin-frame env)
    (mirror-package! 'ascii latin-frame env)
    (mirror-package! 'standard.ascii latin-frame env)))

))
