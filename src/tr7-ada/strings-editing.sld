;;; Text_IO.Editing picture validation/helpers and editing package installer.
(define-library (tr7-ada strings-editing)
  (export editing-bracket-ok?
          editing-uppercase-string
          editing-valid-picture?
          install-editing-package!
          make-picture
          picture-value-flag
          picture-value-string
          picture-value?
          string-char-position
          string-index-char)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (srfi 69)
          (only (tr7-ada state) *picture-error* state-set-picture-error!)
          (only (tr7-ada values) builtin make-cell make-exception-object)
          (only (tr7-ada env) define-object! define-proc! define-type! lookup-type make-frame mirror-package! register-package-frame!)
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

(define (install-editing-package! env)
  (let* ((frame (make-frame))
         (picture-type (list 'picture-type 'ada.text_io.editing.picture)))
    (define-type! 'picture picture-type (list frame))
    (let ((error (make-exception-object 'ada.text_io.editing.picture_error)))
      (state-set-picture-error! error)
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
