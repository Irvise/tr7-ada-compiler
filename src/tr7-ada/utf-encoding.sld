;;; Ada.Strings.UTF_Encoding package and encoding conversion helpers.
(define-library (tr7-ada utf-encoding)
  (export
    utf8-encode-string
    utf8-decode-string
    utf16-encode-string
    utf16-decode-string
    utf-filter
    utf-scheme-index
    utf-encode-value
    utf-decode-value
    *bom8*
    *bom16be*
    *bom16le*
    install-utf-encoding-package!)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada state) *encoding-error* state-set-encoding-error!)
          (only (tr7-ada values) any builtin make-cell make-exception-object raise-encoding-error!)
          (only (tr7-ada types) enum-value-index enum-value? make-enum-type make-enum-value)
          (only (tr7-ada env) define-object! define-proc! define-type! lookup-type make-frame mirror-package! register-package-frame!)
          )
  (begin
(define (utf8-encode-string text)
  (let loop ((i 0) (port (open-output-string)))
    (cond
      ((>= i (string-length text)) (get-output-string port))
      (else
       (let* ((code (char->integer (string-ref text i)))
              (bytes
               (cond
                 ((<= code #x7F)
                  (string (integer->char code)))
                 ((<= code #x7FF)
                  (string (integer->char (+ #xC0 (quotient code 64)))
                          (integer->char (+ #x80 (modulo code 64)))))
                 ((<= code #xFFFF)
                  (string (integer->char (+ #xE0 (quotient code 4096)))
                          (integer->char (+ #x80 (quotient (modulo code 4096) 64)))
                          (integer->char (+ #x80 (modulo code 64)))))
                 (else
                  (string (integer->char (+ #xF0 (quotient code 262144)))
                          (integer->char (+ #x80 (quotient (modulo code 262144) 4096)))
                          (integer->char (+ #x80 (quotient (modulo code 4096) 64)))
                          (integer->char (+ #x80 (modulo code 64))))))))
         (write-string bytes port)
         (loop (+ i 1) port))))))

(define (utf8-decode-string text allow-wide?)
  (let loop ((i 0) (chars '()))
    (if (>= i (string-length text))
        (list->string (reverse chars))
        (let ((byte (char->integer (string-ref text i))))
          (cond
            ((< byte #x80)
             (loop (+ i 1) (cons (integer->char byte) chars)))
            ((< byte #xC0) (raise-encoding-error! "invalid UTF-8 start byte"))
            ((< byte #xE0)
             (if (>= (+ i 1) (string-length text))
                 (raise-encoding-error! "truncated UTF-8 sequence"))
             (let ((b2 (char->integer (string-ref text (+ i 1)))))
               (if (not (and (>= b2 128) (< b2 192)))
                   (raise-encoding-error! "invalid UTF-8 continuation byte"))
               (let ((code (+ (* (- byte #xC0) 64) (- b2 #x80))))
                 (when (and (not allow-wide?) (> code 255))
                   (raise-encoding-error! "code point does not fit in String"))
                 (loop (+ i 2) (cons (integer->char code) chars)))))
            ((< byte #xF0)
             (if (>= (+ i 2) (string-length text))
                 (raise-encoding-error! "truncated UTF-8 sequence"))
             (let ((b2 (char->integer (string-ref text (+ i 1))))
                   (b3 (char->integer (string-ref text (+ i 2)))))
               (if (or (not (and (>= b2 128) (< b2 192)))
                       (not (and (>= b3 128) (< b3 192))))
                   (raise-encoding-error! "invalid UTF-8 continuation byte"))
               (let ((code (+ (* (- byte #xE0) 4096)
                              (* (- b2 #x80) 64)
                              (- b3 #x80))))
                 (when (and (not allow-wide?) (> code 255))
                   (raise-encoding-error! "code point does not fit in String"))
                 (loop (+ i 3) (cons (integer->char code) chars)))))
            (else
             (if (>= (+ i 3) (string-length text))
                 (raise-encoding-error! "truncated UTF-8 sequence"))
             (let ((b2 (char->integer (string-ref text (+ i 1))))
                   (b3 (char->integer (string-ref text (+ i 2))))
                   (b4 (char->integer (string-ref text (+ i 3)))))
               (if (or (not (and (>= b2 128) (< b2 192)))
                       (not (and (>= b3 128) (< b3 192)))
                       (not (and (>= b4 128) (< b4 192))))
                   (raise-encoding-error! "invalid UTF-8 continuation byte"))
               (let ((code (+ (* (- byte #xF0) 262144)
                              (* (- b2 #x80) 4096)
                              (* (- b3 #x80) 64)
                              (- b4 #x80))))
                 (loop (+ i 4) (cons (integer->char code) chars))))))))))

(define (utf16-encode-string text little)
  (let loop ((i 0) (port (open-output-string)))
    (if (>= i (string-length text))
        (get-output-string port)
        (let* ((code (char->integer (string-ref text i)))
               (hi (quotient code 256))
               (lo (modulo code 256))
               (bytes (if little
                          (string (integer->char lo) (integer->char hi))
                          (string (integer->char hi) (integer->char lo)))))
          (write-string bytes port)
          (loop (+ i 1) port)))))

(define (utf16-decode-string text little allow-wide?)
  (if (not (= (modulo (string-length text) 2) 0))
      (raise-encoding-error! "odd length UTF-16 string"))
  (let loop ((i 0) (chars '()))
    (if (>= i (string-length text))
        (list->string (reverse chars))
        (let* ((b1 (char->integer (string-ref text i)))
               (b2 (char->integer (string-ref text (+ i 1))))
               (code (if little (+ b1 (* b2 256)) (+ (* b1 256) b2))))
          (when (and (not allow-wide?) (> code 255))
            (raise-encoding-error! "code point does not fit in String"))
          (loop (+ i 2) (cons (integer->char code) chars))))))

(define (utf-filter pred items)
  (let loop ((xs items) (acc '()))
    (cond ((null? xs) (reverse acc))
          ((pred (car xs)) (loop (cdr xs) (cons (car xs) acc)))
          (else (loop (cdr xs) acc)))))

(define (utf-scheme-index scheme) (enum-value-index scheme))

(define (utf-encode-value text scheme)
  (let ((index (utf-scheme-index scheme)))
    (cond ((= index 0) (utf8-encode-string text))
          ((= index 1) (utf16-encode-string text #f))
          ((= index 2) (utf16-encode-string text #t))
          (else (utf16-encode-string text #f)))))

(define (utf-decode-value text scheme allow-wide?)
  (let* ((index (utf-scheme-index scheme))
         (length (string-length text))
         (start
          (cond
            ((and (>= length 3) (string=? (substring text 0 3) *bom8*))
             (if (= index 0) 3
                 (raise-encoding-error! "inconsistent UTF-8 BOM")))
            ((and (>= length 2) (string=? (substring text 0 2) *bom16be*))
             (if (= index 1) 2
                 (raise-encoding-error! "inconsistent UTF-16BE BOM")))
            ((and (>= length 2) (string=? (substring text 0 2) *bom16le*))
             (if (= index 2) 2
                 (raise-encoding-error! "inconsistent UTF-16LE BOM")))
            (else 0))))
    (cond ((= index 0)
           (utf8-decode-string (substring text start length) allow-wide?))
          ((= index 1)
           (utf16-decode-string (substring text start length) #f allow-wide?))
          ((= index 2)
           (utf16-decode-string (substring text start length) #t allow-wide?))
          (else
           (utf16-decode-string (substring text start length) #f allow-wide?)))))

(define *bom8* (string (integer->char #xEF) (integer->char #xBB)
                       (integer->char #xBF)))
(define *bom16be* (string (integer->char #xFE) (integer->char #xFF)))
(define *bom16le* (string (integer->char #xFF) (integer->char #xFE)))

(define (install-utf-encoding-package! env)
  (let* ((frame (make-frame))
         (encoding-type (make-enum-type 'encoding
                                        '(utf_8 utf_16be utf_16le utf_16)))
         (string-type (lookup-type 'string env))
         (wide-string-type (lookup-type 'wide_string env))
         (encoding-error (make-exception-object 'encoding_error))
         (utf8-literal (make-enum-value encoding-type 0))
         (utf16be-literal (make-enum-value encoding-type 1))
         (utf16le-literal (make-enum-value encoding-type 2))
         (utf16-literal (make-enum-value encoding-type 3)))
    (define-type! 'encoding encoding-type (list frame))
    (define-type! 'utf_string string-type (list frame))
    (define-type! 'utf_8_string string-type (list frame))
    (define-type! 'utf_16be_string string-type (list frame))
    (define-type! 'utf_16le_string string-type (list frame))
    (define-type! 'utf_16_string string-type (list frame))
    (define-type! 'utf_16_wide_string wide-string-type (list frame))
    (define-object! 'utf_8 (make-cell encoding-type #f utf8-literal) (list frame))
    (define-object! 'utf_16be (make-cell encoding-type #f utf16be-literal)
                    (list frame))
    (define-object! 'utf_16le (make-cell encoding-type #f utf16le-literal)
                    (list frame))
    (define-object! 'utf_16 (make-cell encoding-type #f utf16-literal)
                    (list frame))
    (define-object! 'bom_8 (make-cell string-type #f *bom8*) (list frame))
    (define-object! 'bom_16be (make-cell string-type #f *bom16be*) (list frame))
    (define-object! 'bom_16le (make-cell string-type #f *bom16le*) (list frame))
    (define-object! 'bom_16
                    (make-cell wide-string-type #f
                               (string (integer->char #xFEFF)))
                    (list frame))
    (define-object! 'encoding_error
                    (make-cell #f #f encoding-error) (list frame))
    (state-set-encoding-error! encoding-error)
    (define-proc!
     'encode
     (builtin "ada.strings.utf_encoding.encode"
              (lambda (args)
                (utf-encode-value
                 (car args)
                 (if (and (>= (length args) 2) (enum-value? (cadr args)))
                     (cadr args) utf8-literal))))
     (list frame))
    (define-proc!
     'decode
     (builtin "ada.strings.utf_encoding.decode"
              (lambda (args)
                (utf-decode-value
                 (car args)
                 (if (and (>= (length args) 2) (enum-value? (cadr args)))
                     (cadr args) utf8-literal)
                 #f)))
     (list frame))
    (define-proc!
     'encoding
     (builtin "ada.strings.utf_encoding.encoding"
              (lambda (args)
                (let* ((text (car args))
                       (default
                        (if (and (>= (length args) 2)
                                 (enum-value? (cadr args)))
                            (cadr args) utf8-literal))
                       (length (string-length text)))
                  (cond
                    ((and (>= length 3)
                          (string=? (substring text 0 3) *bom8*))
                     utf8-literal)
                    ((and (>= length 2)
                          (string=? (substring text 0 2) *bom16be*))
                     utf16be-literal)
                    ((and (>= length 2)
                          (string=? (substring text 0 2) *bom16le*))
                     utf16le-literal)
                    (else default)))))
     (list frame))
    (define-proc!
     'convert
     (builtin "ada.strings.utf_encoding.convert"
              (lambda (args)
                (let* ((text (car args))
                       (rest (cdr args))
                       (schemes (utf-filter enum-value? rest))
                       (output-bom (any (lambda (v) (eq? v #t)) rest))
                       (input (if (pair? schemes) (car schemes) utf8-literal))
                       (output (if (>= (length schemes) 2)
                                   (cadr schemes)
                                   (if (pair? schemes) (car schemes)
                                       utf8-literal)))
                       (decoded (utf-decode-value text input #t))
                       (encoded (utf-encode-value decoded output)))
                  (if output-bom
                      (string-append
                       (cond ((= (utf-scheme-index output) 0) *bom8*)
                             ((= (utf-scheme-index output) 1) *bom16be*)
                             ((= (utf-scheme-index output) 2) *bom16le*)
                             (else *bom16be*))
                       encoded)
                      encoded))))
     (list frame))
    (register-package-frame! 'ada.strings.utf_encoding frame)
    (register-package-frame! 'ada.strings.utf_encoding.conversions frame)
    (register-package-frame! 'ada.strings.utf_encoding.strings frame)
    (mirror-package! 'ada.strings.utf_encoding frame env)
    (mirror-package! 'ada.strings.utf_encoding.conversions frame env)
    (mirror-package! 'ada.strings.utf_encoding.strings frame env)))

))
