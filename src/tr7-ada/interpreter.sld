;;; Semantic analysis and interpreter for the tr7-ada Ada 2022 compiler.
;;;
;;; Values are Scheme values where possible:
;;;   Integer -> exact integer        Float -> inexact real
;;;   Boolean -> #t/#f                Character -> Scheme char
;;;   String  -> Scheme string        Enumeration -> #(enum type index)
;;;   Array   -> #(array type low high elems)
;;;   Record  -> #(record type ((field . location) ...))
;;;
;;; Every object binding is a *location* (#(loc type mutable? get set)), so
;;; variables, record components and array elements share one assignment
;;; mechanism and out/in-out parameters can alias caller locations.

(define-library (tr7-ada interpreter)
  (export interpret-program interpret-units check-program check-units
          set-trace! call-stack)
  (import (scheme base)
          (scheme char)
          (scheme write)
          (tr7-ada util)
          (tr7-ada parser))
  (begin

;; ---------------------------------------------------------------------------
;;; Small helpers
;; ---------------------------------------------------------------------------

(define *return-type* #f)
(define *trace?* #f)
(define *call-stack* '())

(define (set-trace! value) (set! *trace?* value))
(define (call-stack) *call-stack*)

(define *current-exception* #f)
(define *predefined-exceptions* '())

(define (predefined-exception name)
  (let ((entry (assq name *predefined-exceptions*)))
    (and entry (cdr entry))))

(define (raise-constraint! message)
  (raise (list 'ada-exception
               (predefined-exception 'constraint_error)
               message)))

(define (make-exception-object name) (vector 'exception name))
(define (exception-object? value)
  (and (vector? value) (eq? (vector-ref value 0) 'exception)))
(define (exception-object-name value) (vector-ref value 1))
(define (ada-exception-condition? value)
  (and (pair? value) (eq? (car value) 'ada-exception)))

(define (trace-line label name depth)
  (display (make-string (* 2 depth) #\space))
  (display label)
  (display " ")
  (display name)
  (newline))

(define min-integer -2147483648)
(define max-integer 2147483647)

(define (symbol-append . parts)
  (string->symbol
   (apply string-append
          (map (lambda (p) (if (symbol? p) (symbol->string p) p)) parts))))

(define (boolean-value? v) (or (eq? v #t) (eq? v #f)))

(define (exact-integer-value? v)
  (and (integer? v) (exact? v)))

(define (flonum-value? v)
  (and (real? v) (inexact? v)))

(define (number-value? v) (or (exact-integer-value? v) (flonum-value? v)))

(define (any pred list)
  (cond ((null? list) #f)
        ((pred (car list)) #t)
        (else (any pred (cdr list)))))

(define (iota n)
  (let loop ((i (- n 1)) (acc '()))
    (if (< i 0) acc (loop (- i 1) (cons i acc)))))

;; ---------------------------------------------------------------------------
;;; Locations
;; ---------------------------------------------------------------------------

(define (make-location type mutable? getter setter)
  (vector 'loc type mutable? getter setter))

(define (location? x) (and (vector? x) (eq? (vector-ref x 0) 'loc)))
(define (location-type l) (vector-ref l 1))
(define (location-mutable? l) (vector-ref l 2))
(define (location-get l) ((vector-ref l 3)))
(define (location-set! l value)
  (if (not (location-mutable? l))
      (ada-internal-error "attempt to modify a constant")
      ((vector-ref l 4) value)))

(define (make-cell type mutable? value)
  (let ((box (vector value)))
    (make-location type mutable?
                   (lambda () (vector-ref box 0))
                   (lambda (v) (vector-set! box 0 v)))))

;; ---------------------------------------------------------------------------
;;; Environments
;; ---------------------------------------------------------------------------

;; A frame is #(objects types procedures), each an alist name -> binding.
(define (make-frame) (vector '() '() '()))
(define (frame-slot frame index) (vector-ref frame index))
(define (frame-set-slot! frame index value) (vector-set! frame index value))

(define (lookup-binding name env namespace)
  (let loop ((frames env))
    (if (null? frames)
        #f
        (let ((entry (assq name (frame-slot (car frames) namespace))))
          (if entry (cdr entry) (loop (cdr frames)))))))

(define (lookup-object name env) (lookup-binding name env 0))
(define (lookup-type name env) (lookup-binding name env 1))
(define (lookup-proc name env) (lookup-binding name env 2))

(define (define-in-frame! frame namespace name value)
  (let ((slot (frame-slot frame namespace)))
    (frame-set-slot! frame namespace (cons (cons name value) slot))
    value))

(define (define-object! name location env)
  (define-in-frame! (car env) 0 name location))
(define (define-type! name descriptor env)
  (define-in-frame! (car env) 1 name descriptor))
(define (define-proc! name closure env)
  (define-in-frame! (car env) 2 name closure))

(define (global-lookup-object name env) (lookup-object name env))
(define (global-lookup-proc name env) (lookup-proc name env))
(define (global-lookup-type name env) (lookup-type name env))

;; ---------------------------------------------------------------------------
;;; Type descriptors
;; ---------------------------------------------------------------------------

;; scalar:  (scalar name base low high)
;; enum:    (enum name (literal ...))
;; array:   (array name index-name low high element-type)
;; record:  (record name ((field type) ...))
;; string:  (string name low high)

(define (type-tag t) (car t))
(define (type-name t) (cadr t))
(define (scalar-type? t) (and (pair? t) (eq? (car t) 'scalar)))
(define (enum-type? t) (and (pair? t) (eq? (car t) 'enum)))
(define (array-type? t) (and (pair? t) (eq? (car t) 'array)))
(define (record-type? t) (and (pair? t) (eq? (car t) 'record)))
(define (string-type? t) (and (pair? t) (eq? (car t) 'string)))

(define (make-scalar-type name base low high) (list 'scalar name base low high))
(define (make-enum-type name literals) (list 'enum name literals))
(define (make-enum-subtype name literals low high base-name)
  (list 'enum name literals low high base-name))
(define (make-array-type name index-name low high elem) (list 'array name index-name low high elem))
(define (make-record-type name fields) (list 'record name fields))
(define (make-string-type name low high) (list 'string name low high))

(define (scalar-base t) (caddr t))
(define (scalar-low t) (cadddr t))
(define (scalar-high t) (car (cddddr t)))
(define (enum-literals t) (caddr t))
(define (enum-low t)
  (if (>= (length t) 5) (list-ref t 3) 0))
(define (enum-high t)
  (if (>= (length t) 6) (list-ref t 4) (- (length (enum-literals t)) 1)))
(define (enum-base-name t)
  (if (>= (length t) 6) (list-ref t 5) (type-name t)))
(define (array-low t) (cadddr t))
(define (array-high t) (car (cddddr t)))
(define (array-element-type t) (cadr (cddddr t)))
(define (array-index-name t) (caddr t))
(define (record-fields t) (caddr t))
(define (string-low t) (caddr t))
(define (string-high t) (cadddr t))

(define (make-enum-value type index)
  (vector 'enum type index))

(define (enum-char-index type character)
  (let loop ((literals (enum-literals type)) (index 0))
    (cond ((null? literals) #f)
          ((and (char? (car literals)) (char=? (car literals) character))
           index)
          (else (loop (cdr literals) (+ index 1))))))

(define (enum-char-value type character)
  (let ((index (enum-char-index type character)))
    (if index
        (make-enum-value type index)
        (ada-internal-error
         (string-append "character "
                        (string character)
                        " is not an enumeration literal of "
                        (symbol->string (type-name type)))))))

(define (enum-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'enum)))
(define (enum-value-type v) (vector-ref v 1))
(define (enum-value-index v) (vector-ref v 2))

(define (make-array-value type low high elems)
  (vector 'array type low high elems))
(define (array-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'array)))
(define (array-value-type v) (vector-ref v 1))
(define (array-value-low v) (vector-ref v 2))
(define (array-value-high v) (vector-ref v 3))
(define (array-value-elems v) (vector-ref v 4))

(define (make-record-value type fields)
  (vector 'record type fields))
(define (record-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'record)))
(define (record-value-type v) (vector-ref v 1))
(define (record-value-fields v) (vector-ref v 2))
(define (record-field-location record field)
  (let ((entry (assq field (record-value-fields record))))
    (if entry
        (cdr entry)
        (ada-internal-error (string-append "no record component "
                                          (symbol->string field))))))

;; ---------------------------------------------------------------------------
;;; Type checking
;; ---------------------------------------------------------------------------

(define (within-int-range? n low high)
  (and (or (not low) (>= n low))
       (or (not high) (<= n high))))

(define (scalar-accepts? type value)
  (let ((low (scalar-low type))
        (high (scalar-high type)))
    (case (scalar-base type)
      ((integer)
       (and (exact-integer-value? value)
            (within-int-range? value low high)))
      ((float)
       (and (flonum-value? value)
            (or (not low) (>= value low))
            (or (not high) (<= value high))))
      ((character)
       (and (char? value)
            (or (not low) (>= (char->integer value) (char->integer low)))
            (or (not high) (<= (char->integer value) (char->integer high)))))
      ((boolean) (boolean-value? value))
      (else #f))))

(define (type-accepts? type value)
  (case (type-tag type)
    ((scalar) (scalar-accepts? type value))
    ((enum)
     (let ((index (cond ((enum-value? value) (enum-value-index value))
                        ((char? value) (enum-char-index type value))
                        (else #f))))
       (and index
            (>= index (enum-low type))
            (<= index (enum-high type))
            (or (not (enum-value? value))
                (let ((value-type (enum-value-type value)))
                  (or (eq? (type-name value-type) (type-name type))
                      (eq? (enum-base-name value-type)
                           (enum-base-name type))))))))
    ((string)
     (and (string? value)
          (or (not (string-high type))
              (= (string-length value)
                 (+ (- (string-high type) (or (string-low type) 1)) 1)))))
    ((array)
     (and (array-value? value)
          (eq? (type-name (array-value-type value)) (type-name type))))
    ((record)
     (and (record-value? value)
          (eq? (type-name (record-value-type value)) (type-name type))))
    (else #f)))

(define (require-type type value where)
  (if (type-accepts? type value)
      value
      (raise-constraint!
       (string-append where ": value does not match declared type "
                      (symbol->string (type-name type))))))

(define (copy-value value)
  (cond
    ((string? value) (string-copy value))
    ((array-value? value)
     (let* ((elems (array-value-elems value))
            (n (vector-length elems))
            (copy (make-vector n)))
       (let loop ((i 0))
         (when (< i n)
           (vector-set! copy i (copy-value (vector-ref elems i)))
           (loop (+ i 1))))
       (make-array-value (array-value-type value)
                         (array-value-low value)
                         (array-value-high value)
                         copy)))
    ((record-value? value)
     (let ((factors (map (lambda (entry)
                           (cons (car entry)
                                 (make-cell (location-type (cdr entry))
                                            (location-mutable? (cdr entry))
                                            (copy-value (location-get (cdr entry))))))
                         (record-value-fields value))))
       (make-record-value (record-value-type value) factors)))
    (else value)))

(define (comparison-value value)
  (cond
    ((exact-integer-value? value) value)
    ((flonum-value? value) value)
    ((char? value) (char->integer value))
    ((boolean-value? value) (if value 1 0))
    ((enum-value? value) (enum-value-index value))
    (else #f)))

(define (value-equal? a b)
  (cond
    ((and (number-value? a) (number-value? b)) (= a b))
    ((and (char? a) (char? b)) (char=? a b))
    ((and (enum-value? a) (enum-value? b))
     (and (eq? (enum-base-name (enum-value-type a))
                (enum-base-name (enum-value-type b)))
          (= (enum-value-index a) (enum-value-index b))))
    ((and (string? a) (string? b)) (string=? a b))
    ((and (array-value? a) (array-value? b))
     (and (equal? (array-value-low a) (array-value-low b))
          (equal? (array-value-high a) (array-value-high b))
          (equal? (array-value-elems a) (array-value-elems b))))
    ((and (record-value? a) (record-value? b))
     (and (eq? (type-name (record-value-type a))
               (type-name (record-value-type b)))
          (let loop ((fa (record-value-fields a))
                     (fb (record-value-fields b)))
            (cond ((null? fa) (null? fb))
                  ((null? fb) #f)
                  ((not (eq? (caar fa) (caar fb))) #f)
                  ((not (value-equal? (location-get (cdar fa))
                                      (location-get (cdar fb)))) #f)
                  (else (loop (cdr fa) (cdr fb)))))))
    ((and (boolean-value? a) (boolean-value? b)) (eq? a b))
    (else (eq? a b))))

;; ---------------------------------------------------------------------------
;;; Constructors / images
;; ---------------------------------------------------------------------------

(define (ada-integer-image n)
  (string-append (if (>= n 0) " " "") (number->string n)))

(define (justify-left s width)
  (if (>= (string-length s) width)
      s
      (string-append s (make-string (- width (string-length s)) #\space))))

(define (ada-float-image x)
  (if (= x 0.0)
      " 0.00000E+00"
      (let ((negative? (< x 0.0))
            (ax (abs x)))
        (let loop ((m ax) (e 0))
          (cond ((>= m 10.0) (loop (/ m 10.0) (+ e 1)))
                ((< m 1.0) (loop (* m 10.0) (- e 1)))
                (else
                 (let* ((scaled (round (* m 100000)))
                        (scaled (if (>= scaled 1000000)
                                    (begin (set! e (+ e 1)) 100000)
                                    scaled))
                        (digits (number->string scaled))
                        (digits (string-append
                                 (make-string (max 0 (- 6 (string-length digits)))
                                              #\0)
                                 digits))
                        (mantissa (string-append (substring digits 0 1)
                                                 "."
                                                 (substring digits 1 6)))
                        (expstr (number->string (abs e)))
                        (expstr (if (< (string-length expstr) 2)
                                    (string-append "0" expstr)
                                    expstr))
                        (sign (if negative? "-" " ")))
                   (string-append sign mantissa "E"
                                  (if (>= e 0) "+" "-")
                                  expstr))))))))

(define *character-names*
  '#("NUL" "SOH" "STX" "ETX" "EOT" "ENQ" "ACK" "BEL"
     "BS" "HT" "LF" "VT" "FF" "CR" "SO" "SI"
     "DLE" "DC1" "DC2" "DC3" "DC4" "NAK" "SYN" "ETB"
     "CAN" "EM" "SUB" "ESC" "FS" "GS" "RS" "US"))

(define (ada-character-image c)
  (let ((code (char->integer c)))
    (cond
      ((< code 32) (vector-ref *character-names* code))
      ((= code 127) "DEL")
      ((and (>= code 128) (<= code 159))
       (string-append "RESERVED_" (number->string code)))
      (else (string-append "'" (string c) "'")))))

(define (ada-image value type-name)
  (cond
    ((exact-integer-value? value) (ada-integer-image value))
    ((flonum-value? value) (ada-float-image value))
    ((boolean-value? value) (if value "TRUE" "FALSE"))
    ((char? value) (ada-character-image value))
    ((enum-value? value)
     (let* ((index (enum-value-index value))
            (literal (list-ref (enum-literals (enum-value-type value)) index)))
       (if (char? literal)
           (ada-character-image literal)
           (string-upcase (symbol->string literal)))))
    (else (ada-internal-error "no 'Image for this value"))))

;; ---------------------------------------------------------------------------
;;; Built-in packages
;; ---------------------------------------------------------------------------

(define (builtin name fn) (vector 'builtin name fn))
(define (builtin? v) (and (vector? v) (eq? (vector-ref v 0) 'builtin)))
(define (builtin-name v) (vector-ref v 1))
(define (builtin-function v) (vector-ref v 2))

(define (display-value value)
  (cond
    ((string? value) (display value))
    ((char? value) (display value))
    ((exact-integer-value? value) (display (ada-integer-image value)))
    ((flonum-value? value) (display (ada-float-image value)))
    ((boolean-value? value) (display (if value "TRUE" "FALSE")))
    ((enum-value? value)
     (display (ada-image value (enum-value-type value))))
    (else (display value))))

(define (value->string-for-output value)
  (cond
    ((string? value) value)
    ((char? value) (string value))
    ((exact-integer-value? value) (ada-integer-image value))
    ((flonum-value? value) (ada-float-image value))
    ((boolean-value? value) (if value "TRUE" "FALSE"))
    ((enum-value? value) (ada-image value (enum-value-type value)))
    (else (display-to-string value))))

(define (make-builtins)
  (list
    (cons 'ada.text_io.put_line
          (builtin "ada.text_io.put_line"
                   (lambda (args)
                     (if (null? args)
                         (newline)
                         (begin
                           (display (value->string-for-output (car args)))
                           (newline))))))
    (cons 'ada.text_io.put
          (builtin "ada.text_io.put"
                   (lambda (args)
                     (if (null? args)
                         (ada-internal-error "Put needs one argument")
                         (display (value->string-for-output (car args)))))))
    (cons 'ada.text_io.new_line
          (builtin "ada.text_io.new_line"
                   (lambda (args)
                     (let ((n (if (null? args) 1 (car args))))
                       (let loop ((i 0))
                         (when (< i n) (newline) (loop (+ i 1))))))))
    (cons 'ada.integer_text_io.put
          (builtin "ada.integer_text_io.put"
                   (lambda (args)
                     (if (null? args)
                         (ada-internal-error "Integer_Text_IO.Put needs an argument")
                         (let* ((n (car args))
                                (width (if (null? (cdr args)) 11 (cadr args)))
                                (text (number->string (if (exact-integer-value? n)
                                                          n
                                                          (round n))))
                                (text (if (>= (string-length text) width)
                                          text
                                          (string-append
                                           (make-string (- width (string-length text))
                                                        #\space)
                                           text))))
                           (display text))))))
    (cons 'ada.float_text_io.put
          (builtin "ada.float_text_io.put"
                   (lambda (args)
                     (if (null? args)
                         (ada-internal-error "Float_Text_IO.Put needs an argument")
                         (display (ada-float-image (car args)))))))
    (cons 'ada.text_io.skip_line
          (builtin "ada.text_io.skip_line"
                   (lambda (args) (if #f #f))))))

;; ---------------------------------------------------------------------------
;;; Global environment
;; ---------------------------------------------------------------------------

(define (make-global-environment)
  (set! *predefined-exceptions* '())
  (let ((env (list (make-frame))))
    (define-type! 'integer
                 (make-scalar-type 'integer 'integer min-integer max-integer) env)
    (define-type! 'natural
                 (make-scalar-type 'natural 'integer 0 max-integer) env)
    (define-type! 'positive
                 (make-scalar-type 'positive 'integer 1 max-integer) env)
    (define-type! 'short_integer
                 (make-scalar-type 'short_integer 'integer -32768 32767) env)
    (define-type! 'long_integer
                 (make-scalar-type 'long_integer 'integer
                                   -2305843009213693951
                                   2305843009213693951) env)
    (define-type! 'float (make-scalar-type 'float 'float #f #f) env)
    (define-type! 'short_float (make-scalar-type 'short_float 'float #f #f) env)
    (define-type! 'long_float (make-scalar-type 'long_float 'float #f #f) env)
    (define-type! 'boolean (make-scalar-type 'boolean 'boolean #f #f) env)
    (define-type! 'character (make-scalar-type 'character 'character #f #f) env)
    (define-type! 'string (make-string-type 'string 1 #f) env)
    (let ((address-type (make-scalar-type 'address 'integer 0 2305843009213693951)))
      (define-type! 'address address-type env)
      (define-type! 'system.address address-type env)
      (define-object! 'null_address
                      (make-cell address-type #f 0) env)
      (define-object! 'system.null_address
                      (make-cell address-type #f 0) env))
    (let ((builtins (make-builtins)))
      (for-each
       (lambda (entry) (define-proc! (car entry) (cdr entry) env))
       builtins)
      ;; Unqualified names after "use Ada.Text_IO".
      (define-proc! 'put_line
                   (cdr (assq 'ada.text_io.put_line builtins)) env)
      (define-proc! 'put (cdr (assq 'ada.text_io.put builtins)) env)
      (define-proc! 'new_line
                   (cdr (assq 'ada.text_io.new_line builtins)) env))
    ;; Boolean literals (Ada enumeration literals, not keywords).
    (define-object! 'false (make-cell (lookup-type 'boolean env) #f #f) env)
    (define-object! 'true (make-cell (lookup-type 'boolean env) #f #t) env)
    (for-each
     (lambda (name)
       (let ((object (make-exception-object name)))
         (set! *predefined-exceptions*
               (cons (cons name object) *predefined-exceptions*))
         (define-object! name (make-cell #f #f object) env)))
     '(constraint_error program_error storage_error tasking_error
       status_error mode_error name_error use_error device_error end_error
       data_error layout_error))
    env))

;; ---------------------------------------------------------------------------
;;; Type resolution
;; ---------------------------------------------------------------------------

(define *anonymous-type-counter* 0)

(define (fresh-anonymous-type-name)
  (set! *anonymous-type-counter* (+ *anonymous-type-counter* 1))
  (string->symbol (string-append "anonymous-" (number->string *anonymous-type-counter*))))

(define (resolve-type-spec spec env)
  (case (car spec)
    ((type-ref)
     (let ((name (cadr spec)))
       (or (lookup-type name env)
           (ada-internal-error
            (string-append "undeclared type " (symbol->string name))))))
    ((range-type)
     (let* ((base-name (cadr spec))
            (base (or (lookup-type base-name env)
                      (ada-internal-error
                       (string-append "undeclared type "
                                      (symbol->string base-name)))))
            (low (eval-expr (caddr spec) env))
            (high (eval-expr (cadddr spec) env)))
       (cond
         ((scalar-type? base)
          (make-scalar-type (symbol-append (type-name base) "-range")
                            (scalar-base base) low high))
         ((enum-type? base)
          (if (and (enum-value? low) (enum-value? high))
              (make-enum-subtype
               (symbol-append (type-name base) "-range")
               (enum-literals base)
               (enum-value-index low)
               (enum-value-index high)
               (enum-base-name base))
              (ada-internal-error
               "enumeration range bounds must be enumeration values")))
         (else
          (ada-internal-error "range constraints require a discrete type")))))
    ((array-spec)
     (let* ((indices (cadr spec))
            (elem-spec (caddr spec))
            (elem (resolve-type-spec elem-spec env)))
       (if (not (= (length indices) 1))
           (ada-internal-error "only one-dimensional arrays are supported"))
       (let* ((index (car indices))
              (low (if (eq? (car index) 'index-range)
                       (eval-expr (caddr index) env)
                       (let ((it (lookup-type (cadr index) env)))
                         (if (and it (scalar-type? it))
                             (scalar-low it)
                             (ada-internal-error "invalid array index type")))))
              (high (if (eq? (car index) 'index-range)
                        (eval-expr (cadddr index) env)
                        (let ((it (lookup-type (cadr index) env)))
                          (if (and it (scalar-type? it))
                              (scalar-high it)
                              (ada-internal-error "invalid array index type"))))))
         (make-array-type (fresh-anonymous-type-name)
                          (if (eq? (car index) 'index-range)
                              (or (cadr index) 'integer)
                              (cadr index))
                          low high elem))))
    ((access-spec)
     (ada-internal-error "access types are not supported yet"))
    (else (ada-internal-error "invalid type specification"))))

;; ---------------------------------------------------------------------------
;;; Value defaulting and aggregate construction
;; ---------------------------------------------------------------------------

(define (default-value type)
  (case (type-tag type)
    ((scalar)
     (case (scalar-base type)
       ((integer) 0)
       ((float) 0.0)
       ((boolean) #f)
       ((character) #\nul)
       (else (ada-internal-error "cannot default this scalar type"))))
    ((enum) (make-enum-value type 0))
    ((string) "")
    ((array)
     (let* ((low (array-low type))
            (high (array-high type))
            (n (max 0 (+ (- high low) 1)))
            (elems (make-vector n)))
       (let loop ((i 0))
         (when (< i n)
           (vector-set! elems i (default-value (array-element-type type)))
           (loop (+ i 1))))
       (make-array-value type low high elems)))
    ((record)
     (make-record-value
      type
      (map (lambda (field)
             (cons (car field)
                   (make-cell (cadr field) #t
                              (if (>= (length field) 3)
                                  (caddr field)
                                  (default-value (cadr field))))))
           (record-fields type))))
    (else (ada-internal-error "cannot default this type"))))

(define (eval-aggregate assocs type env)
  (cond
    ((string-type? type)
     (ada-internal-error "string aggregates are not supported yet"))
    ((array-type? type)
     (let* ((low (array-low type))
            (high (array-high type))
            (n (max 0 (+ (- high low) 1)))
            (elems (make-vector n (default-value (array-element-type type))))
            (used (make-vector n #f))
            (next 0))
       (for-each
        (lambda (assoc)
          (case (car assoc)
            ((base)
       (cond
         ((enum-type? base)
          (make-enum-type (enum-base-name base) (enum-literals base)))
         ((or (scalar-type? base) (array-type? base)
              (record-type? base) (string-type? base))
          base)
         (else (ada-internal-error "'Base requires a type"))))
      ((size)
       (if (or (scalar-type? base) (enum-type? base)
               (array-type? base) (record-type? base)
               (string-type? base))
           (type-size-bits base)
           (value-size-bits base)))
      ((component_size)
       (if (and (array-type? base))
           (type-size-bits (array-element-type base))
           (ada-internal-error "'Component_Size requires an array type")))
      ((alignment)
       64)
      ((address)
       0)
      ((pos)
             (let ((value (eval-expr-typed (cadr assoc) env
                                           (array-element-type type))))
               (when (>= next n)
                 (ada-internal-error "too many array aggregate components"))
               (vector-set! elems next value)
               (vector-set! used next #t)
               (set! next (+ next 1))))
            ((named)
             (let* ((index-expr (cadr assoc))
                    (index (if (symbol? index-expr)
                               (eval-expr (list 'name index-expr) env)
                               (eval-expr index-expr env)))
                    (value (eval-expr-typed (caddr assoc) env
                                            (array-element-type type))))
               (let ((offset (- index low)))
                 (if (or (< offset 0) (>= offset n))
                     (raise-constraint! "array aggregate index out of range"))
                 (vector-set! elems offset value)
                 (vector-set! used offset #t))))
            ((others)
             (let ((value (eval-expr-typed (cadr assoc) env
                                           (array-element-type type))))
               (let loop ((i 0))
                 (when (< i n)
                   (if (vector-ref used i)
                       (loop (+ i 1))
                       (begin
                         (vector-set! elems i value)
                         (loop (+ i 1))))))))
            (else (ada-internal-error "invalid array aggregate"))))
        assocs)
       (make-array-value type low high elems)))
    ((record-type? type)
     (let* ((fields (record-fields type))
            (n (length fields))
            (cells (map (lambda (field)
                          (cons (car field)
                                (make-cell (cadr field) #t
                                           (if (>= (length field) 3)
                                               (caddr field)
                                               (default-value (cadr field))))))
                        fields))
            (used (make-vector n #f))
            (next 0))
       (for-each
        (lambda (assoc)
          (case (car assoc)
            ((base)
       (cond
         ((enum-type? base)
          (make-enum-type (enum-base-name base) (enum-literals base)))
         ((or (scalar-type? base) (array-type? base)
              (record-type? base) (string-type? base))
          base)
         (else (ada-internal-error "'Base requires a type"))))
      ((size)
       (if (or (scalar-type? base) (enum-type? base)
               (array-type? base) (record-type? base)
               (string-type? base))
           (type-size-bits base)
           (value-size-bits base)))
      ((component_size)
       (if (and (array-type? base))
           (type-size-bits (array-element-type base))
           (ada-internal-error "'Component_Size requires an array type")))
      ((alignment)
       64)
      ((address)
       0)
      ((pos)
             (if (>= next n)
                 (ada-internal-error "too many record aggregate components"))
             (let* ((field (list-ref fields next))
                    (value (eval-expr-typed (cadr assoc) env (cadr field))))
               (location-set! (cdr (list-ref cells next)) value)
               (vector-set! used next #t)
               (set! next (+ next 1))))
            ((named)
             (let* ((name (cadr assoc))
                    (index (if (not (symbol? name))
                               #f
                               (let loop ((fs fields) (i 0))
                               (cond ((null? fs) #f)
                                     ((eq? (caar fs) name) i)
                                     (else (loop (cdr fs) (+ i 1))))))))
               (if (not index)
                   (ada-internal-error
                    (string-append "unknown record component "
                                   (symbol->string name))))
               (let ((field (list-ref fields index))
                     (cell (list-ref cells index)))
                 (location-set! (cdr cell)
                                (eval-expr-typed (caddr assoc) env
                                                 (cadr field)))
                 (vector-set! used index #t))))
            ((others)
             (let loop ((i 0))
               (when (< i n)
                 (if (vector-ref used i)
                     (loop (+ i 1))
                     (begin
                       (location-set! (cdr (list-ref cells i))
                                      (eval-expr-typed
                                       (cadr assoc) env
                                       (cadr (list-ref fields i))))
                       (loop (+ i 1)))))))
            (else (ada-internal-error "invalid record aggregate"))))
        assocs)
       (make-record-value type cells)))
    (else (ada-internal-error "aggregate requires an array or record type"))))

;; ---------------------------------------------------------------------------
;;; Expression evaluation
;; ---------------------------------------------------------------------------

(define (eval-expr expr env) (eval-expr-typed expr env #f))

(define (eval-expr-typed expr env expected)
  (cond
    ((exact-integer-value? expr) expr)
    ((flonum-value? expr) expr)
    ((string? expr) expr)
    ((char? expr)
     (if (and expected (enum-type? expected))
         (enum-char-value expected expr)
         expr))
    ((boolean? expr) expr)
    ((eq? expr #t) #t)
    ((eq? expr #f) #f)
    ((null? expr) (if #f #f))
    (else
     (case (car expr)
       ((int real string char bool)
        (cadr expr))
       ((null-literal) (if #f #f))
       ((name)
        (eval-name (cadr expr) env))
       ((select)
        (eval-select expr env))
       ((apply)
        (eval-apply expr env))
       ((attr)
        (eval-attribute expr env))
       ((qualified)
        (let ((type (eval-attribute-base (cadr expr) env))
              (args (caddr expr)))
          (if (not (or (scalar-type? type) (enum-type? type)
                       (array-type? type) (record-type? type)
                       (string-type? type)))
              (ada-internal-error "qualification requires a type"))
          (if (and (= (length args) 1)
                   (eq? (car (car args)) 'pos))
              (eval-conversion type args env)
              (eval-aggregate args type env))))
       ((unary)
        (eval-unary (cadr expr) (eval-expr (caddr expr) env)))
       ((binary)
        (eval-binary (cadr expr) (caddr expr) (cadddr expr) env))
       ((membership)
        (let ((value (eval-expr (cadr expr) env))
              (choices (cadddr expr))
              (negated (caddr expr)))
          (let ((found
                 (any (lambda (choice)
                        (let ((item (eval-expr choice env)))
                          (cond
                            ((and (pair? item) (eq? (car item) 'range))
                             (let ((low (cadr item)) (high (caddr item)))
                               (and (>= (discrete-compare value low) 0)
                                    (<= (discrete-compare value high) 0))))
                            ((or (scalar-type? item) (enum-type? item)
                                 (string-type? item) (array-type? item)
                                 (record-type? item))
                             (type-accepts? item value))
                            (else (value-equal? value item)))))
                      choices)))
            (if negated (if found #f #t) found))))
       ((if-expr)
        (let ((condition (eval-expr (cadr expr) env)))
          (if (not (boolean-value? condition))
              (ada-internal-error "if expression condition is not Boolean")
              (if condition
                  (eval-expr-typed (caddr expr) env expected)
                  (eval-expr-typed (cadddr expr) env expected)))))
       ((aggregate)
        (if expected
            (eval-aggregate (cadr expr) expected env)
            (ada-internal-error "aggregate requires a known type")))
       ((range)
        (list 'range
              (eval-expr (cadr expr) env)
              (eval-expr (caddr expr) env)))
       (else (ada-internal-error "unknown expression"))))))

(define (eval-name name env)
  (let ((location (lookup-object name env)))
    (if location
        (location-get location)
        (let ((proc (lookup-proc name env)))
          (if proc
              proc
              (let ((type (lookup-type name env)))
                (if type
                    type
                    (ada-internal-error
                     (string-append "undeclared identifier "
                                    (symbol->string name))))))))))

(define (dotted-name expr)
  (cond
    ((and (pair? expr) (eq? (car expr) 'name)) (cadr expr))
    ((and (pair? expr) (eq? (car expr) 'select))
     (let ((left (dotted-name (cadr expr))))
       (and left
            (string->symbol
             (string-append (symbol->string left) "."
                            (symbol->string (caddr expr)))))))
    (else #f)))

(define (eval-select expr env)
  (let ((full (dotted-name expr)))
    (if full
        (let ((location (lookup-object full env)))
          (cond
            (location (location-get location))
            ((lookup-proc full env) (lookup-proc full env))
            ((lookup-type full env) (lookup-type full env))
            (else
             (let ((base (eval-expr (cadr expr) env)))
               (if (record-value? base)
                   (location-get
                    (record-field-location base (caddr expr)))
                   (ada-internal-error
                    (string-append "cannot select component "
                                   (symbol->string (caddr expr)))))))))
        (let ((base (eval-expr (cadr expr) env)))
          (if (record-value? base)
              (location-get (record-field-location base (caddr expr)))
              (ada-internal-error "selection requires a record value"))))))

(define (eval-apply expr env)
  (let* ((base-expr (cadr expr))
         (args (caddr expr))
         (full (dotted-name base-expr)))
    (define (call-object value)
      (cond
        ((array-value? value) (eval-index value args env))
        ((string? value) (eval-string-index value args env))
        ((vector? value) (eval-procedure-call value args env))
        (else (ada-internal-error "value is not callable"))))
    (let ((location (and full (lookup-object full env))))
      (cond
        (location (call-object (location-get location)))
        ((and full (lookup-proc full env))
         (eval-procedure-call (lookup-proc full env) args env))
        ((and full (lookup-type full env))
         (eval-conversion (lookup-type full env) args env))
        (else
         (cond
           ((and (pair? base-expr) (eq? (car base-expr) 'name))
            (let ((name (cadr base-expr)))
              (cond
                ((lookup-proc name env)
                 (eval-procedure-call (lookup-proc name env) args env))
                ((lookup-type name env)
                 (eval-conversion (lookup-type name env) args env))
                (else
                 (call-object (eval-name name env))))))
           ((and (pair? base-expr) (eq? (car base-expr) 'select))
            (let ((base (eval-expr base-expr env)))
              (cond
                ((array-value? base) (eval-index base args env))
                ((string? base) (eval-string-index base args env))
                ((record-value? base)
                 (ada-internal-error "record indexing is not supported"))
                ((or (vector? base) (builtin? base))
                 (eval-procedure-call base args env))
                (else (ada-internal-error "value is not callable")))))
           (else
            (call-object (eval-expr base-expr env)))))))))

(define (eval-positional-values args env)
  (map (lambda (assoc)
         (case (car assoc)
           ((base)
       (cond
         ((enum-type? base)
          (make-enum-type (enum-base-name base) (enum-literals base)))
         ((or (scalar-type? base) (array-type? base)
              (record-type? base) (string-type? base))
          base)
         (else (ada-internal-error "'Base requires a type"))))
      ((size)
       (if (or (scalar-type? base) (enum-type? base)
               (array-type? base) (record-type? base)
               (string-type? base))
           (type-size-bits base)
           (value-size-bits base)))
      ((component_size)
       (if (and (array-type? base))
           (type-size-bits (array-element-type base))
           (ada-internal-error "'Component_Size requires an array type")))
      ((alignment)
       64)
      ((address)
       0)
      ((pos) (eval-expr (cadr assoc) env))
           ((named)
            (ada-internal-error "named association is not valid here"))
           ((others)
            (ada-internal-error "others is not valid here"))
           (else (ada-internal-error (string-append "invalid argument " (display-to-string assoc))))))
       args))

(define (eval-array-index-value array index where)
  (let ((low (array-value-low array))
        (high (array-value-high array)))
    (if (or (< index low) (> index high))
        (raise-constraint! (string-append where ": index out of range")))
    (vector-ref (array-value-elems array) (- index low))))

(define (eval-index array args env)
  (let ((values (eval-positional-values args env)))
    (if (not (= (length values) 1))
        (ada-internal-error "one array index is supported"))
    (let ((index (car values)))
      (if (and (pair? index) (eq? (car index) 'range))
          (let* ((low (cadr index)) (high (caddr index))
                 (n (max 0 (+ (- high low) 1)))
                 (elems (make-vector n)))
            (let loop ((i 0))
              (when (< i n)
                (vector-set! elems i
                             (eval-array-index-value
                              array (+ low i) "array slice"))
                (loop (+ i 1))))
            (make-array-value (array-value-type array) low high elems))
          (eval-array-index-value array index "array index")))))

(define (eval-string-index string args env)
  (let ((values (eval-positional-values args env)))
    (if (not (= (length values) 1))
        (ada-internal-error "one string index is supported"))
    (let ((index (car values)))
      (if (and (pair? index) (eq? (car index) 'range))
          (let ((low (cadr index)) (high (caddr index)))
            (if (or (< low 1) (> high (string-length string)) (< high low))
                (raise-constraint! "string slice out of range"))
            (substring string (- low 1) high))
          (begin
            (if (or (< index 1) (> index (string-length string)))
                (raise-constraint! "string index out of range"))
            (string-ref string (- index 1)))))))

(define (eval-conversion type args env)
  (let ((values (eval-positional-values args env)))
    (if (not (= (length values) 1))
        (ada-internal-error "type conversion takes one argument"))
    (let ((value (car values)))
      (cond
        ((and (scalar-type? type) (eq? (scalar-base type) 'integer))
         (cond ((exact-integer-value? value)
                (require-type type value "conversion"))
               ((flonum-value? value)
                (require-type type (round value) "conversion"))
               (else (ada-internal-error "cannot convert to integer"))))
        ((and (scalar-type? type) (eq? (scalar-base type) 'float))
         (if (number-value? value)
             (inexact value)
             (ada-internal-error "cannot convert to float")))
        ((and (scalar-type? type) (eq? (scalar-base type) 'character))
         (if (char? value)
             value
             (ada-internal-error "cannot convert to character")))
        ((and (scalar-type? type) (eq? (scalar-base type) 'boolean))
         value)
        ((and (string-type? type) (char? value))
         (string value))
        ((enum-type? type)
         (cond ((enum-value? value)
                (make-enum-value type (enum-value-index value)))
               ((char? value)
                (enum-char-value type value))
               (else
                (ada-internal-error "cannot convert to enumeration type"))))
        (else (ada-internal-error "unsupported type conversion"))))))

(define (eval-args-values args env)
  (map (lambda (assoc)
         (cond
           ((eq? (car assoc) 'pos) (eval-expr (cadr assoc) env))
           ((eq? (car assoc) 'named) (eval-expr (caddr assoc) env))
           (else (ada-internal-error (string-append "invalid argument association " (display-to-string assoc))))))
       args))

(define (eval-procedure-call proc args env)
  (cond
    ((builtin? proc)
     (apply (builtin-function proc) (list (eval-args-values args env))))
    ((procedure-value? proc)
     (call-closure proc args env))
    (else (ada-internal-error "attempt to call a non-procedure"))))

;; ---------------------------------------------------------------------------
;;; Attributes
;; ---------------------------------------------------------------------------

(define (type-size-bits type)
  (case (type-tag type)
    ((scalar)
     (case (scalar-base type)
       ((integer) 32)
       ((float) 64)
       ((character) 8)
       ((boolean) 1)
       (else 32)))
    ((enum) 8)
    ((string) 8)
    ((array)
     (* (type-size-bits (array-element-type type))
        (max 1 (+ (- (array-high type) (array-low type)) 1))))
    ((record)
     (let loop ((fields (record-fields type)) (total 0))
       (if (null? fields)
           total
           (loop (cdr fields)
                 (+ total (type-size-bits (cadr (car fields))))))))
    (else 0)))

(define (value-size-bits value)
  (cond ((exact-integer-value? value) 32)
        ((flonum-value? value) 64)
        ((char? value) 8)
        ((boolean-value? value) 1)
        ((string? value) (* 8 (string-length value)))
        ((array-value? value)
         (* (type-size-bits (array-value-type value))
            (max 1 (+ (- (array-value-high value)
                         (array-value-low value)) 1))))
        ((record-value? value)
         (type-size-bits (record-value-type value)))
        ((enum-value? value) 8)
        (else 0)))

(define (attribute-argument base arg-exprs env)
  (if (null? arg-exprs)
      base
      (eval-expr (cadr (car arg-exprs)) env)))

(define (discrete-next value)
  (cond
    ((exact-integer-value? value) (+ value 1))
    ((boolean-value? value)
     (if value (ada-internal-error "no successor for True") #t))
    ((char? value) (integer->char (+ (char->integer value) 1)))
    ((enum-value? value)
     (make-enum-value (enum-value-type value)
                      (+ (enum-value-index value) 1)))
    (else (ada-internal-error "value is not a discrete type"))))

(define (discrete-prev value)
  (cond
    ((exact-integer-value? value) (- value 1))
    ((boolean-value? value)
     (if value #f (ada-internal-error "no predecessor for False")))
    ((char? value) (integer->char (- (char->integer value) 1)))
    ((enum-value? value)
     (make-enum-value (enum-value-type value)
                      (- (enum-value-index value) 1)))
    (else (ada-internal-error "value is not a discrete type"))))

(define (discrete-compare a b)
  (let ((x (comparison-value a))
        (y (comparison-value b)))
    (cond ((or (not x) (not y))
           (ada-internal-error "values are not discrete"))
          ((< x y) -1)
          ((> x y) 1)
          (else 0))))

(define (range->bounds range)
  (cond
    ((and (pair? range) (eq? (car range) 'range))
     (values (cadr range) (caddr range)))
    ((enum-type? range)
     (values (make-enum-value range (enum-low range))
             (make-enum-value range (enum-high range))))
    ((and (scalar-type? range) (eq? (scalar-base range) 'boolean))
     (values #f #t))
    ((and (scalar-type? range) (eq? (scalar-base range) 'character))
     (values (or (scalar-low range) (integer->char 0))
             (or (scalar-high range) (integer->char 255))))
    ((and (scalar-type? range) (scalar-low range))
     (values (scalar-low range) (scalar-high range)))
    (else (ada-internal-error "expression is not a discrete range"))))

(define (eval-attribute expr env)
  (let* ((base-expr (cadr expr))
         (attr (caddr expr))
         (arg-exprs (cadddr expr))
         (base (eval-attribute-base base-expr env)))
    (case attr
      ((image)
       (ada-image (attribute-argument base arg-exprs env) #f))
      ((length)
       (cond ((string? base) (string-length base))
             ((array-value? base)
              (+ (- (array-value-high base) (array-value-low base)) 1))
             ((record-value? base) (length (record-value-fields base)))
             (else (ada-internal-error "'Length is not defined for this value"))))
      ((first)
       (cond ((string? base) 1)
             ((array-value? base) (array-value-low base))
             ((enum-type? base)
              (make-enum-value base (enum-low base)))
             ((and (scalar-type? base) (eq? (scalar-base base) 'boolean)) #f)
             ((and (scalar-type? base) (eq? (scalar-base base) 'character))
              (or (scalar-low base) (integer->char 0)))
             ((and (scalar-type? base) (scalar-low base)) (scalar-low base))
             (else (ada-internal-error "'First is not defined for this value"))))
      ((last)
       (cond ((string? base) (string-length base))
             ((array-value? base) (array-value-high base))
             ((enum-type? base)
              (make-enum-value base (enum-high base)))
             ((and (scalar-type? base) (eq? (scalar-base base) 'boolean)) #t)
             ((and (scalar-type? base) (eq? (scalar-base base) 'character))
              (or (scalar-high base) (integer->char 255)))
             ((and (scalar-type? base) (scalar-high base)) (scalar-high base))
             (else (ada-internal-error "'Last is not defined for this value"))))
      ((range)
       (cond ((string? base) (list 'range 1 (string-length base)))
             ((array-value? base)
              (list 'range (array-value-low base) (array-value-high base)))
             ((enum-type? base)
              (list 'range
                    (make-enum-value base (enum-low base))
                    (make-enum-value base (enum-high base))))
             ((and (scalar-type? base) (eq? (scalar-base base) 'boolean))
              (list 'range #f #t))
             ((and (scalar-type? base) (eq? (scalar-base base) 'character))
              (list 'range (or (scalar-low base) (integer->char 0))
                    (or (scalar-high base) (integer->char 255))))
             ((and (scalar-type? base) (scalar-low base))
              (list 'range (scalar-low base) (scalar-high base)))
             (else (ada-internal-error "'Range is not defined for this value"))))
      ((base)
       (cond
         ((enum-type? base)
          (make-enum-type (enum-base-name base) (enum-literals base)))
         ((or (scalar-type? base) (array-type? base)
              (record-type? base) (string-type? base))
          base)
         (else (ada-internal-error "'Base requires a type"))))
      ((size)
       (if (or (scalar-type? base) (enum-type? base)
               (array-type? base) (record-type? base)
               (string-type? base))
           (type-size-bits base)
           (value-size-bits base)))
      ((component_size)
       (if (and (array-type? base))
           (type-size-bits (array-element-type base))
           (ada-internal-error "'Component_Size requires an array type")))
      ((alignment)
       64)
      ((address)
       0)
      ((pos)
       (let ((value (attribute-argument base arg-exprs env)))
         (cond ((char? value) (char->integer value))
               ((boolean-value? value) (if value 1 0))
               ((enum-value? value) (enum-value-index value))
               (else (ada-internal-error "'Pos requires a character or enumeration")))))
      ((val)
       (let ((n (if (null? arg-exprs)
                    base
                    (eval-expr (cadr (car arg-exprs)) env))))
         (cond ((char? base) (integer->char n))
               ((and (scalar-type? base)
                     (eq? (scalar-base base) 'boolean))
                (if (= n 0) #f #t))
               ((enum-type? base)
                (make-enum-value base n))
               ((and (scalar-type? base) (eq? (scalar-base base) 'character))
                (integer->char n))
               (else (ada-internal-error "'Val requires a scalar type")))))
      ((succ)
       (let ((value (attribute-argument base arg-exprs env)))
         (cond ((boolean-value? value) (if value (ada-internal-error "no successor for True") #t))
               ((char? value) (integer->char (+ (char->integer value) 1)))
               ((enum-value? value)
                (make-enum-value (enum-value-type value)
                                 (+ (enum-value-index value) 1)))
               ((exact-integer-value? value) (+ value 1))
               (else (ada-internal-error "'Succ is not defined for this value")))))
      ((pred)
       (let ((value (attribute-argument base arg-exprs env)))
         (cond ((boolean-value? value) (if value #f (ada-internal-error "no predecessor for False")))
               ((char? value) (integer->char (- (char->integer value) 1)))
               ((enum-value? value)
                (make-enum-value (enum-value-type value)
                                 (- (enum-value-index value) 1)))
               ((exact-integer-value? value) (- value 1))
               (else (ada-internal-error "'Pred is not defined for this value")))))
      (else (ada-internal-error "unsupported attribute")))))

(define (eval-attribute-base base-expr env)
  (cond
    ((and (pair? base-expr) (eq? (car base-expr) 'name))
     (let* ((name (cadr base-expr))
            (location (lookup-object name env))
            (proc (lookup-proc name env))
            (type (lookup-type name env)))
       (cond (location (location-get location))
             (proc proc)
             (type type)
             (else (ada-internal-error
                    (string-append "unknown attribute prefix "
                                   (symbol->string name)))))))
    ((and (pair? base-expr) (eq? (car base-expr) 'select))
     (let ((full (dotted-name base-expr)))
       (if full
           (let ((type (lookup-type full env))
                 (proc (lookup-proc full env))
                 (location (lookup-object full env)))
             (cond (location (location-get location))
                   (proc proc)
                   (type type)
                   (else (eval-expr base-expr env))))
           (eval-expr base-expr env))))
    (else (eval-expr base-expr env))))

;; ---------------------------------------------------------------------------
;;; Operators
;; ---------------------------------------------------------------------------

(define (eval-unary op value)
  (case op
    ((-) (if (number-value? value) (- value)
             (ada-internal-error "unary - requires a number")))
    ((+) value)
    ((not) (if (boolean-value? value) (not value)
               (ada-internal-error "not requires a boolean")))
    ((abs) (if (number-value? value) (abs value)
               (ada-internal-error "abs requires a number")))
    (else (ada-internal-error "unknown unary operator"))))

(define (eval-binary op left-expr right-expr env)
  (case op
    ((and-then)
     (let ((left (eval-expr left-expr env)))
       (if (not (boolean-value? left))
           (ada-internal-error "and then requires booleans"))
       (if left (eval-expr right-expr env) #f)))
    ((or-else)
     (let ((left (eval-expr left-expr env)))
       (if (not (boolean-value? left))
           (ada-internal-error "or else requires booleans"))
       (if left #t (eval-expr right-expr env))))
    (else
     (let* ((left0 (eval-expr left-expr env))
            (right0 (eval-expr right-expr env))
            (left (if (and (char? left0) (enum-value? right0))
                      (enum-char-value (enum-value-type right0) left0)
                      left0))
            (right (if (and (enum-value? left0) (char? right0))
                       (enum-char-value (enum-value-type left0) right0)
                       right0)))
       (case op
         ((+) (arith-add left right))
         ((-) (arith-sub left right))
         ((*) (arith-mul left right))
         ((/) (arith-div left right))
         ((**) (arith-pow left right))
         ((mod) (arith-mod left right))
         ((rem) (arith-rem left right))
         ((&) (concat-values left right))
         ((=) (if (value-equal? left right) #t #f))
         ((/=) (if (value-equal? left right) #f #t))
         ((<) (compare-values left right <))
         ((>) (compare-values left right >))
         ((<=) (compare-values left right <=))
         ((>=) (compare-values left right >=))
         ((and)
          (if (and (boolean-value? left) (boolean-value? right))
              (and left right)
              (ada-internal-error
               (string-append "and requires booleans: "
                              (display-to-string left) " / "
                              (display-to-string right)))))
         ((or)
          (if (and (boolean-value? left) (boolean-value? right))
              (or left right)
              (ada-internal-error
               (string-append "or requires booleans: "
                              (display-to-string left) " / "
                              (display-to-string right)))))
         ((xor)
          (if (and (boolean-value? left) (boolean-value? right))
              (if (eq? left right) #f #t)
              (ada-internal-error "xor requires booleans")))
         (else (ada-internal-error "unknown binary operator")))))))

(define (arith-add a b)
  (cond ((and (exact-integer-value? a) (exact-integer-value? b)) (+ a b))
        ((and (flonum-value? a) (flonum-value? b)) (+ a b))
        (else (ada-internal-error "+ requires operands of the same numeric type"))))
(define (arith-sub a b)
  (cond ((and (exact-integer-value? a) (exact-integer-value? b)) (- a b))
        ((and (flonum-value? a) (flonum-value? b)) (- a b))
        (else (ada-internal-error "- requires operands of the same numeric type"))))
(define (arith-mul a b)
  (cond ((and (exact-integer-value? a) (exact-integer-value? b)) (* a b))
        ((and (flonum-value? a) (flonum-value? b)) (* a b))
        (else (ada-internal-error "* requires operands of the same numeric type"))))
(define (arith-div a b)
  (cond ((and (exact-integer-value? a) (exact-integer-value? b))
         (if (= b 0)
             (raise-constraint! "division by zero")
             (quotient a b)))
        ((and (flonum-value? a) (flonum-value? b)) (/ a b))
        (else (ada-internal-error "/ requires operands of the same numeric type"))))
(define (arith-pow a b)
  (cond ((and (exact-integer-value? a) (exact-integer-value? b) (>= b 0))
         (expt a b))
        ((and (number-value? a) (number-value? b))
         (expt (inexact a) (inexact b)))
        (else (ada-internal-error "** requires numbers"))))
(define (arith-mod a b)
  (if (and (exact-integer-value? a) (exact-integer-value? b))
      (if (= b 0) (raise-constraint! "mod by zero") (modulo a b))
      (ada-internal-error "mod requires integers")))
(define (arith-rem a b)
  (if (and (exact-integer-value? a) (exact-integer-value? b))
      (if (= b 0) (raise-constraint! "rem by zero") (remainder a b))
      (ada-internal-error "rem requires integers")))
(define (concat-values a b)
  (cond ((and (string? a) (string? b)) (string-append a b))
        ((and (string? a) (char? b)) (string-append a (string b)))
        ((and (char? a) (string? b)) (string-append (string a) b))
        ((and (char? a) (char? b)) (string-append (string a) (string b)))
        (else (ada-internal-error "& requires strings or characters"))))

(define (compare-values a b op)
  (cond ((and (number-value? a) (number-value? b)) (op a b))
        ((and (char? a) (char? b)) (op (char->integer a) (char->integer b)))
        ((and (enum-value? a) (enum-value? b))
         (op (enum-value-index a) (enum-value-index b)))
        ((and (string? a) (string? b))
         (cond ((eq? op <) (string<? a b))
               ((eq? op >) (string>? a b))
               ((eq? op <=) (string<=? a b))
               ((eq? op >=) (string>=? a b))
               (else #f)))
        (else (ada-internal-error "incomparable values in relational operator"))))

;; ---------------------------------------------------------------------------
;;; Lvalues
;; ---------------------------------------------------------------------------

(define (location-of-object expr env)
  "Return the location of EXPR if it denotes an existing object, else #f."
  (cond
    ((and (pair? expr) (eq? (car expr) 'name))
     (lookup-object (cadr expr) env))
    ((and (pair? expr) (eq? (car expr) 'select))
     (let ((full (dotted-name expr)))
       (or (and full (lookup-object full env))
           (let ((base-location (location-of-object (cadr expr) env)))
             (and base-location
                  (record-value? (location-get base-location))
                  (let* ((field (record-field-location
                                 (location-get base-location) (caddr expr)))
                         (mutable (location-mutable? base-location)))
                    (make-location
                     (location-type field) mutable
                     (lambda () (location-get field))
                     (lambda (v) (location-set! field v)))))))))
    (else #f)))

(define (eval-lvalue expr env)
  (cond
    ((and (pair? expr) (eq? (car expr) 'name))
     (let ((location (lookup-object (cadr expr) env)))
       (or location
           (ada-internal-error
            (string-append "assignment to undeclared "
                           (symbol->string (cadr expr)))))))
    ((and (pair? expr) (eq? (car expr) 'select))
     (or (location-of-object expr env)
         (let ((base (eval-expr (cadr expr) env)))
           (if (record-value? base)
               (record-field-location base (caddr expr))
               (ada-internal-error "component selection is not assignable")))))
    ((and (pair? expr) (eq? (car expr) 'apply))
     (let* ((base-expr (cadr expr))
            (args (caddr expr))
            (base (eval-expr base-expr env))
            (values (eval-positional-values args env)))
       (if (not (= (length values) 1))
           (ada-internal-error "one index is required for assignment"))
       (let* ((base-location (location-of-object base-expr env))
              (mutable (if base-location
                           (location-mutable? base-location)
                           #t)))
         (cond
           ((array-value? base)
            (let* ((index (car values))
                   (low (array-value-low base))
                   (elems (array-value-elems base)))
              (if (or (< index low) (> index (array-value-high base)))
                  (raise-constraint! "array index out of range"))
              (let ((offset (- index low)))
                (make-location (array-element-type (array-value-type base))
                               mutable
                               (lambda () (vector-ref elems offset))
                               (lambda (v) (vector-set! elems offset v))))))
           ((string? base)
            (let ((index (car values))
                  (char-type (lookup-type 'character env)))
              (if (or (< index 1) (> index (string-length base)))
                  (raise-constraint! "string index out of range"))
              (let ((offset (- index 1)))
                (make-location char-type mutable
                               (lambda () (string-ref base offset))
                               (lambda (v) (string-set! base offset v))))))
           (else (ada-internal-error "indexed target is not an array"))))))
    (else (ada-internal-error "invalid assignment target"))))

;; ---------------------------------------------------------------------------
;;; Subprograms and calls
;; ---------------------------------------------------------------------------

(define (procedure-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'proc)))
(define (procedure-name v) (vector-ref v 1))
(define (procedure-params v) (vector-ref v 2))
(define (procedure-return v) (vector-ref v 3))
(define (procedure-decls v) (vector-ref v 4))
(define (procedure-body v) (vector-ref v 5))
(define (procedure-env v) (vector-ref v 6))
(define (procedure-forward? v)
  (and (procedure-value? v)
       (null? (procedure-decls v))
       (null? (procedure-body v))))
(define (procedure-complete! v params ret decls body)
  (vector-set! v 2 params)
  (vector-set! v 3 ret)
  (vector-set! v 4 decls)
  (vector-set! v 5 body)
  v)

(define (make-procedure name params ret decls body env)
  (vector 'proc name params ret decls body env))

(define (resolve-params params env)
  (map (lambda (p)
         (list (car p) (cadr p) (resolve-type-spec (caddr p) env)
               (cadddr p)))
       params))

(define (bind-arguments! proc arg-asts caller-env frame)
  (let* ((params (procedure-params proc))
         (n (length params))
         (slots (make-vector n #f))
         (positional 0))
    (for-each
     (lambda (assoc)
       (cond
         ((eq? (car assoc) 'named)
          (let ((name (cadr assoc)))
            (if (not (symbol? name))
                (ada-internal-error "named parameter must be an identifier"))
            (let loop ((ps params) (i 0))
              (cond
                ((null? ps)
                 (ada-internal-error
                  (string-append "unknown parameter " (symbol->string name))))
                ((eq? (caar ps) name)
                 (vector-set! slots i (caddr assoc)))
                (else (loop (cdr ps) (+ i 1)))))))
         ((eq? (car assoc) 'pos)
          (if (>= positional n)
              (ada-internal-error "too many arguments"))
          (vector-set! slots positional (cadr assoc))
          (set! positional (+ positional 1)))
         (else (ada-internal-error (string-append "invalid argument association " (display-to-string assoc))))))
     arg-asts)
    (let loop ((index 0))
      (when (< index n)
        (let* ((param (list-ref params index))
               (name (car param))
               (mode (cadr param))
               (type (caddr param))
               (default (cadddr param))
               (arg (vector-ref slots index)))
          (cond
            ((not arg)
             (if default
                 (define-object!
                  name
                  (make-cell type #t
                             (require-type
                              type
                              (eval-expr-typed default
                                               (procedure-env proc) type)
                              (symbol->string name)))
                  (list frame))
                 (ada-internal-error
                  (string-append "missing argument for "
                                 (symbol->string name)))))
            ((memq mode '(out in-out))
             (define-object! name (eval-lvalue arg caller-env) (list frame)))
            (else
             (define-object!
              name
              (make-cell type #t
                         (copy-value
                          (require-type type
                                        (eval-expr-typed arg caller-env type)
                                        (symbol->string name))))
              (list frame)))))
        (loop (+ index 1))))))

(define (call-closure proc arg-asts caller-env)
  (let ((frame (make-frame))
        (saved-return-type *return-type*)
        (saved-stack *call-stack*))
    (when *trace?*
      (trace-line "CALL" (procedure-name proc) (length saved-stack)))
    (set! *call-stack* (cons (procedure-name proc) saved-stack))
    (bind-arguments! proc arg-asts caller-env frame)
    (let ((call-env (cons frame (procedure-env proc))))
      (exec-declarations (procedure-decls proc) call-env)
      (set! *return-type* (procedure-return proc))
      (let ((signal (execute-body (procedure-body proc) call-env)))
        (set! *return-type* saved-return-type)
        (set! *call-stack* saved-stack)
        (when *trace?*
          (trace-line "RET " (procedure-name proc) (length saved-stack)))
        (cond
          ((eq? signal 'normal)
           (if (procedure-return proc)
               (ada-internal-error
                (string-append "function "
                               (symbol->string (procedure-name proc))
                               " returned without a value"))
               (if #f #f)))
          ((and (pair? signal) (eq? (car signal) 'return))
           (if (procedure-return proc)
               (if (cadr signal)
                   (require-type (procedure-return proc) (cadr signal)
                                 "function result")
                   (ada-internal-error
                    (string-append "function "
                                   (symbol->string (procedure-name proc))
                                   " returned without a value")))
               (if (cadr signal)
                   (ada-internal-error "procedure returned a value")
                   (if #f #f))))
          (else (ada-internal-error "invalid control signal in procedure")))))))

;; ---------------------------------------------------------------------------
;;; Declarations
;; ---------------------------------------------------------------------------

(define (eval-object-init init type env name)
  (require-type type
                (if init
                    (copy-value (eval-expr-typed init env type))
                    (default-value type))
                (symbol->string name)))

(define (exec-declaration decl env)
  (case (car decl)
    ((object-decl)
     (let* ((names (cadr decl))
            (constant (caddr decl))
            (type (resolve-type-spec (cadddr decl) env))
            (init (car (cddddr decl))))
       (for-each
        (lambda (name)
          (let* ((value (eval-object-init init type env name))
                 (object-type
                  (if (and (string-type? type)
                           (string? value)
                           (not (string-high type)))
                      (make-string-type (type-name type)
                                        (string-low type)
                                        (string-length value))
                      type)))
            (define-object! name
                            (make-cell object-type (not constant) value)
                            env)))
        names)))
    ((exception-decl)
     (for-each
      (lambda (name)
        (define-object! name
                        (make-cell #f #f (make-exception-object name))
                        env))
      (cadr decl)))
    ((type-decl)
     (let* ((name (cadr decl))
            (def (caddr decl))
            (descriptor
             (case (car def)
               ((range-def)
                (let ((low (eval-expr (cadr def) env))
                      (high (eval-expr (caddr def) env)))
                  (if (and (exact-integer-value? low) (exact-integer-value? high))
                      (make-scalar-type name 'integer low high)
                      (if (and (char? low) (char? high))
                          (make-scalar-type name 'character low high)
                          (ada-internal-error "range bounds must be scalars")))))
               ((mod-def)
                (make-scalar-type name 'integer 0 (- (eval-expr (cadr def) env) 1)))
               ((enum-def)
                (make-enum-type name (cadr def)))
               ((array-def)
                (let* ((indices (cadr def))
                       (elem (resolve-type-spec (caddr def) env)))
                  (if (not (= (length indices) 1))
                      (ada-internal-error "only one-dimensional arrays are supported"))
                  (let* ((index (car indices))
                         (low (if (eq? (car index) 'index-range)
                                  (eval-expr (caddr index) env)
                                  (let ((it (lookup-type (cadr index) env)))
                                    (if (and it (scalar-type? it))
                                        (scalar-low it)
                                        (ada-internal-error "invalid index type")))))
                         (high (if (eq? (car index) 'index-range)
                                   (eval-expr (cadddr index) env)
                                   (let ((it (lookup-type (cadr index) env)))
                                     (if (and it (scalar-type? it))
                                         (scalar-high it)
                                         (ada-internal-error "invalid index type"))))))
                    (make-array-type name
                                     (if (eq? (car index) 'index-range)
                                         (or (cadr index) 'integer)
                                         (cadr index))
                                     low high elem))))
               ((record-def)
                (make-record-type
                 name
                 (map (lambda (field)
                        (let ((type (resolve-type-spec (cadr field) env)))
                          (list (car field) type
                                (if (and (>= (length field) 3) (caddr field))
                                    (eval-expr (caddr field) env)
                                    (default-value type)))))
                      (cadr def))))
               ((derived-def)
                (let ((base (resolve-type-spec (cadr def) env)))
                  (case (type-tag base)
                    ((scalar)
                     (make-scalar-type name (scalar-base base)
                                       (scalar-low base) (scalar-high base)))
                    ((enum)
                     (make-enum-subtype name (enum-literals base)
                                        (enum-low base) (enum-high base)
                                        (enum-base-name base)))
                    ((array)
                     (make-array-type name (array-index-name base)
                                      (array-low base) (array-high base)
                                      (array-element-type base)))
                    ((record) (make-record-type name (record-fields base)))
                    ((string) (make-string-type name (string-low base)
                                                (string-high base)))
                    (else base))))
               (else (ada-internal-error "unsupported type definition")))))
       (define-type! name descriptor env)
       (if (enum-type? descriptor)
           (let loop ((literals (enum-literals descriptor)) (i 0))
             (when (pair? literals)
               (when (symbol? (car literals))
                 (define-object! (car literals)
                                 (make-cell descriptor #f
                                            (make-enum-value descriptor i))
                                 env))
               (loop (cdr literals) (+ i 1)))))))
    ((subtype-decl)
     (let* ((name (cadr decl))
            (base (resolve-type-spec (caddr decl) env))
            (low-expr (cadddr decl))
            (high-expr (car (cddddr decl)))
            (low (if low-expr (eval-expr low-expr env)
                     (if (scalar-type? base) (scalar-low base) #f)))
            (high (if high-expr (eval-expr high-expr env)
                      (if (scalar-type? base) (scalar-high base) #f))))
       (cond
         ((enum-type? base)
          (let ((low-index (if low (enum-value-index low) (enum-low base)))
                (high-index (if high (enum-value-index high) (enum-high base))))
            (define-type! name
                         (make-enum-subtype name (enum-literals base)
                                            low-index high-index
                                            (enum-base-name base))
                         env)))
         ((scalar-type? base)
          (define-type! name
                       (make-scalar-type name (scalar-base base) low high)
                       env))
         ((array-type? base)
          (define-type! name
                       (make-array-type name (array-index-name base)
                                        (or low (array-low base))
                                        (or high (array-high base))
                                        (array-element-type base))
                       env))
         ((string-type? base)
          (define-type! name (make-string-type name (or low 1) high) env))
         (else (define-type! name base env)))))
    ((subprogram)
     (let* ((name (cadr decl))
            (params (resolve-params (cadddr decl) env))
            (ret (let ((r (car (cddddr decl))))
                   (if r (resolve-type-spec r env) #f)))
            (decls (cadr (cddddr decl)))
            (body (caddr (cddddr decl)))
            (existing (lookup-proc name env)))
       (if (procedure-forward? existing)
           (procedure-complete! existing params ret decls body)
           (define-proc! name
                         (make-procedure name params ret decls body env)
                         env))))
    ((subprogram-forward)
     (let* ((name (cadr decl))
            (params (resolve-params (cadddr decl) env))
            (ret (let ((r (car (cddddr decl))))
                   (if r (resolve-type-spec r env) #f))))
       (define-proc! name
                     (make-procedure name params ret '() '() env)
                     env)))
    ((use-clause) (if #f #f))
    ((with-clause) (if #f #f))
    (else (ada-internal-error "unknown declaration"))))

(define (exec-declarations decls env)
  (apply-use-clauses! decls (car env) env)
  (for-each (lambda (d) (exec-declaration d env)) decls)
  env)

;; ---------------------------------------------------------------------------
;;; Statements
;; ---------------------------------------------------------------------------

(define (execute-statements stmts env)
  (let loop ((rest stmts))
    (if (null? rest)
        'normal
        (let ((signal (execute-statement (car rest) env)))
          (if (eq? signal 'normal)
              (loop (cdr rest))
              signal)))))

(define (dispatch-exception condition handlers env
                              saved-return-type saved-stack)
  (let ((exception (cadr condition)))
    (let loop ((rest handlers))
      (if (null? rest)
          (raise condition)
          (let* ((handler (car rest))
                 (choices (car handler))
                 (body (cadr handler))
                 (matches (or (memq 'others choices)
                              (any (lambda (name)
                                     (let ((value (eval-name name env)))
                                       (and (exception-object? value)
                                            (eq? value exception))))
                                   choices))))
            (if matches
                (let ((saved-exception *current-exception*))
                  (set! *return-type* saved-return-type)
                  (set! *call-stack* saved-stack)
                  (set! *current-exception* condition)
                  (let ((result (execute-body body env)))
                    (set! *current-exception* saved-exception)
                    result))
                (loop (cdr rest))))))))

(define (execute-body stmts env)
  (let ((reversed (reverse stmts)))
    (if (and (pair? reversed)
             (pair? (car reversed))
             (eq? (car (car reversed)) 'exception-handlers))
        (let ((body (reverse (cdr reversed)))
              (handlers (cadr (car reversed)))
              (saved-return-type *return-type*)
              (saved-stack *call-stack*))
          (guard (e ((ada-exception-condition? e)
                     (dispatch-exception e handlers env
                                         saved-return-type saved-stack))
                    (else (raise e)))
            (execute-statements body env)))
        (execute-statements stmts env))))

(define (execute-statement stmt env)
  (case (car stmt)
    ((assign)
     (let* ((target (eval-lvalue (cadr stmt) env))
            (type (location-type target))
            (value (eval-expr-typed (caddr stmt) env type)))
       (location-set! target (copy-value (require-type type value "assignment")))
       'normal))
    ((call-stmt)
     (eval-expr (cadr stmt) env)
     'normal)
    ((if)
     (let loop ((branches (cadr stmt)) (else-body (caddr stmt)))
       (if (null? branches)
           (execute-statements else-body env)
           (let* ((branch (car branches))
                  (condition (eval-expr (car branch) env)))
             (if (not (boolean-value? condition))
                 (ada-internal-error "if condition is not Boolean")
                 (if condition
                     (execute-statements (cadr branch) env)
                     (loop (cdr branches) else-body)))))))
    ((case)
     (let ((value (eval-expr (cadr stmt) env))
           (alternatives (caddr stmt)))
       (let loop ((alts alternatives))
         (if (null? alts)
             (ada-internal-error "case has no matching alternative")
             (let* ((alt (car alts))
                    (choices (car alt))
                    (body (cadr alt)))
               (if (or (and (pair? choices) (eq? (caar choices) 'others-choice))
                       (any (lambda (choice)
                              (case (car choice)
                                ((choice)
                                 (value-equal? value (eval-expr (cadr choice) env)))
                                ((range-choice)
                                 (let ((low (eval-expr (cadr choice) env))
                                       (high (eval-expr (caddr choice) env)))
                                   (and (>= (comparison-value value) (comparison-value low))
                                        (<= (comparison-value value) (comparison-value high)))))
                                (else #f)))
                            choices))
                   (execute-statements body env)
                   (loop (cdr alts))))))))
    ((for)
     (let* ((var (cadr stmt))
            (reverse? (caddr stmt))
            (range-spec (cadddr stmt))
            (body (car (cddddr stmt)))
            (range (eval-expr range-spec env)))
       (call-with-values
        (lambda () (range->bounds range))
        (lambda (raw-low raw-high)
          (let* ((low (if reverse? raw-high raw-low))
                 (high (if reverse? raw-low raw-high))
                 (var-type (cond ((enum-value? raw-low)
                                  (enum-value-type raw-low))
                                 ((boolean-value? raw-low)
                                  (lookup-type 'boolean env))
                                 ((char? raw-low)
                                  (lookup-type 'character env))
                                 (else (lookup-type 'integer env))))
                 (frame (make-frame))
                 (cell (make-cell var-type #t low))
                 (valid (<= (discrete-compare raw-low raw-high) 0)))
            (define-object! var
                            (make-location var-type #f
                                           (lambda () (location-get cell))
                                           (lambda (v) (location-set! cell v)))
                            (list frame))
            (if (not valid)
                'normal
                (let ((loop-env (cons frame env)))
                  (define (run-one value)
                    (location-set! cell value)
                    (execute-statements body loop-env))
                  (let loop ((value low))
                    (let ((signal (run-one value)))
                      (cond
                        ((eq? signal 'normal)
                         (let ((done (if reverse?
                                         (<= (discrete-compare value high) 0)
                                         (>= (discrete-compare value high) 0))))
                           (if done
                               'normal
                               (loop (if reverse?
                                         (discrete-prev value)
                                         (discrete-next value))))))
                        ((and (pair? signal) (eq? (car signal) 'exit)
                              (or (not (cadr signal))
                                  (eq? (cadr signal) #f)))
                         'normal)
                        (else signal)))))))))))
    ((for-of)
     (let* ((var (cadr stmt))
            (sequence (eval-expr (caddr stmt) env))
            (body (cadddr stmt)))
       (define (iterate values element-type)
         (let* ((frame (make-frame))
                (cell (make-cell element-type #t (if (null? values) (if #f #f) (car values)))))
           (define-object! var
                           (make-location element-type #f
                                          (lambda () (location-get cell))
                                          (lambda (v) (location-set! cell v)))
                           (list frame))
           (let ((loop-env (cons frame env)))
             (let loop ((rest values))
               (if (null? rest)
                   'normal
                   (begin
                     (location-set! cell (car rest))
                     (let ((signal (execute-statements body loop-env)))
                       (cond ((eq? signal 'normal) (loop (cdr rest)))
                             ((and (pair? signal) (eq? (car signal) 'exit)
                                   (or (not (cadr signal))
                                       (eq? (cadr signal) #f)))
                              'normal)
                             (else signal)))))))))
       (cond
         ((array-value? sequence)
          (let* ((elems (array-value-elems sequence))
                 (values (let loop ((i 0) (acc '()))
                           (if (>= i (vector-length elems))
                               (reverse acc)
                               (loop (+ i 1) (cons (vector-ref elems i) acc))))))
            (iterate values (array-element-type (array-value-type sequence)))))
         ((string? sequence)
          (let ((values (map (lambda (c) c) (string->list sequence))))
            (iterate values (lookup-type 'character env))))
         (else (ada-internal-error "for .. of requires an array or string")))))
    ((while)
     (let loop ()
       (let ((condition (eval-expr (cadr stmt) env)))
         (if (not (boolean-value? condition))
             (ada-internal-error "while condition is not Boolean"))
         (if condition
             (let ((signal (execute-statements (caddr stmt) env)))
               (cond ((eq? signal 'normal) (loop))
                     ((and (pair? signal) (eq? (car signal) 'exit)
                           (or (not (cadr signal)) (eq? (cadr signal) #f)))
                      'normal)
                     (else signal)))
             'normal))))
    ((loop)
     (let loop ()
       (let ((signal (execute-statements (cadr stmt) env)))
         (cond ((eq? signal 'normal) (loop))
               ((and (pair? signal) (eq? (car signal) 'exit)
                     (or (not (cadr signal)) (eq? (cadr signal) #f)))
                'normal)
               (else signal)))))
    ((exit)
     (let ((condition (caddr stmt)))
       (if (and condition (not (eval-expr condition env)))
           'normal
           (list 'exit (cadr stmt)))))
    ((return)
     (list 'return
           (if (cadr stmt)
               (eval-expr-typed (cadr stmt) env *return-type*)
               (if #f #f))))
    ((null-stmt) 'normal)
    ((raise-stmt)
     (let ((exception (cadr stmt))
           (message (caddr stmt)))
       (cond
         ((not exception)
          (if *current-exception*
              (raise *current-exception*)
              (ada-internal-error "raise without an active exception")))
         (else
          (let ((value (eval-expr exception env))
                (msg (if message (eval-expr message env) #f)))
            (if (not (exception-object? value))
                (ada-internal-error "raise requires an exception"))
            (raise (list 'ada-exception value msg)))))))
    ((block)
     (let ((frame (make-frame))
           (decls (cadr stmt))
           (body (caddr stmt)))
       (let ((block-env (cons frame env)))
         (exec-declarations decls block-env)
         (execute-body body block-env))))
    (else (ada-internal-error "unknown statement"))))

;; ---------------------------------------------------------------------------
;;; Program execution and checking
;; ---------------------------------------------------------------------------

(define (program-main program) (caddr program))

(define (interpret-program program)
  (let* ((main (program-main program))
         (name (cadr main))
         (params (cadddr main))
         (ret (car (cddddr main)))
         (decls (cadr (cddddr main)))
         (body (caddr (cddddr main)))
         (env (make-global-environment)))
    (if (not (null? params))
        (ada-internal-error "the main subprogram cannot have parameters"))
    (exec-declarations decls env)
    (let ((signal (execute-statements body env)))
      (cond ((eq? signal 'normal) (if #f #f))
            ((and (pair? signal) (eq? (car signal) 'return))
             (if #f #f))
            (else (ada-internal-error "invalid control signal at program level"))))))

(define (check-program program)
  (let ((main (program-main program)))
    (if (not (eq? (car main) 'subprogram))
        (ada-internal-error "invalid main subprogram"))
    (if (not (null? (cadddr main)))
        (ada-internal-error "the main subprogram cannot have parameters"))
    ;; A full static checker is future work; parsing plus this structural
    ;; validation is what --check currently guarantees.
    #t))

;; ---------------------------------------------------------------------------
;;; Multi-unit programs and packages
;; ---------------------------------------------------------------------------

(define *package-frames* '())

(define (find-package-frame name)
  (let ((entry (assq name *package-frames*)))
    (and entry (cdr entry))))

(define (register-package-frame! name frame)
  (set! *package-frames* (cons (cons name frame) *package-frames*)))

(define (mirror-package! package-name frame env)
  (let loop ((namespace 0))
    (when (< namespace 3)
      (for-each
       (lambda (entry)
         (define-in-frame!
          (car env) namespace
          (symbol-append package-name "." (car entry))
          (cdr entry)))
       (reverse (frame-slot frame namespace)))
      (loop (+ namespace 1)))))

(define (run-package-spec! unit env)
  (let* ((name (cadr unit))
         (decls (caddr unit))
         (contexts (cadddr unit))
         (frame (make-frame))
         (penv (cons frame env)))
    (register-package-frame! name frame)
    (apply-use-clauses! contexts frame env)
    (exec-declarations decls penv)
    (mirror-package! name frame env)))

(define (run-package-body! unit env)
  (let* ((name (cadr unit))
         (decls (caddr unit))
         (stmts (cadddr unit))
         (contexts (car (cddddr unit)))
         (frame (or (find-package-frame name)
                    (ada-internal-error
                     (string-append "package body without spec: "
                                    (symbol->string name)))))
         (penv (cons frame env)))
    (apply-use-clauses! contexts frame env)
    (exec-declarations decls penv)
    (mirror-package! name frame env)
    (let ((signal (execute-body stmts penv)))
      (when (not (eq? signal 'normal))
        (ada-internal-error "invalid control signal in package body")))))

(define (import-package! package-name target-frame env)
  (let ((source-frame (find-package-frame package-name)))
    (cond
      ((not source-frame)
       (if (not (or (string-prefix? "ada." (symbol->string package-name))
                    (eq? package-name 'system)))
           (ada-internal-error
            (string-append "use of unknown package "
                           (symbol->string package-name)))))
      (else
       (let loop ((namespace 0))
         (when (< namespace 3)
           (for-each
            (lambda (entry)
              (define-in-frame! target-frame namespace (car entry) (cdr entry)))
            (reverse (frame-slot source-frame namespace)))
           (loop (+ namespace 1))))))))

(define (apply-use-clauses! clauses target-frame env)
  (for-each
   (lambda (clause)
     (when (eq? (car clause) 'use-clause)
       (import-package! (cadr clause) target-frame env)))
   clauses))

(define (interpret-units units)
  (set! *package-frames* '())
  (let ((env (make-global-environment))
        (specs '())
        (bodies '())
        (main #f))
    (for-each
     (lambda (unit)
       (case (car unit)
         ((package-spec) (set! specs (cons unit specs)))
         ((package-body) (set! bodies (cons unit bodies)))
         ((program)
          (if main
              (ada-internal-error "multiple main subprograms")
              (set! main unit)))
         (else (ada-internal-error "unknown compilation unit"))))
     units)
    (when (not main)
      (ada-internal-error "no main procedure or function"))
    (for-each (lambda (u) (run-package-spec! u env)) (reverse specs))
    (for-each (lambda (u) (run-package-body! u env)) (reverse bodies))
    (let* ((m (program-main main))
           (params (cadddr m))
           (decls (cadr (cddddr m)))
           (body (caddr (cddddr m)))
           (main-frame (make-frame))
           (main-env (cons main-frame env)))
      (if (not (null? params))
          (ada-internal-error "the main subprogram cannot have parameters"))
      (apply-use-clauses! (cadr main) main-frame env)
      (apply-use-clauses! decls main-frame env)
      (exec-declarations decls main-env)
      (set! *return-type* #f)
      (let ((signal (execute-body body main-env)))
        (cond ((eq? signal 'normal) (if #f #f))
              ((and (pair? signal) (eq? (car signal) 'return))
               (if #f #f))
              (else (ada-internal-error
                     "invalid control signal at program level")))))))

(define (check-units units)
  (let loop ((rest units) (main #f))
    (cond
      ((null? rest)
       (if main #t (ada-internal-error "no main subprogram")))
      ((eq? (car (car rest)) 'program)
       (if main (ada-internal-error "multiple main subprograms"))
       (check-program (car rest))
       (loop (cdr rest) (car rest)))
      (else (loop (cdr rest) main)))))

)) ;; end library
