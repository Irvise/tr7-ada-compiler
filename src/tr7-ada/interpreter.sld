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
          (scheme file)
          (scheme inexact)
          (srfi 69)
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
(define *current-stmt* #f)
(define *predefined-exceptions* '())
(define *argument-error* #f)

(define (predefined-exception name)
  (let ((entry (assq name *predefined-exceptions*)))
    (and entry (cdr entry))))

(define (raise-constraint! message)
  (raise (list 'ada-exception
               (predefined-exception 'constraint_error)
               message)))

(define (raise-program-error! message)
  (raise (list 'ada-exception
               (predefined-exception 'program_error)
               message)))

(define (raise-argument-error! message)
  (raise (list 'ada-exception
               *argument-error*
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
(define (make-frame) (vector '() '() '() '()))
(define (frame-slot frame index) (vector-ref frame index))
(define (frame-set-slot! frame index value) (vector-set! frame index value))
(define *private-scope* #f)
(define *hidden-procedures* '())

(define (hide-procedure! proc)
  (unless (memq proc *hidden-procedures*)
    (set! *hidden-procedures* (cons proc *hidden-procedures*))))

(define (procedure-hidden? proc)
  (and (memq proc *hidden-procedures*) #t))

(define (mark-hidden! frame namespace name)
  (let* ((hidden (vector-ref frame 3))
         (entry (assq namespace hidden)))
    (if entry
        (unless (memq name (cdr entry))
          (set-cdr! entry (cons name (cdr entry))))
        (vector-set! frame 3
                     (cons (cons namespace (list name)) hidden)))))

(define (hidden-name? frame namespace name)
  (let ((entry (assq namespace (vector-ref frame 3))))
    (and entry (memq name (cdr entry)) #t)))

(define *main-program-name* #f)

(define (program-qualified-suffix name)
  (and (symbol? name) *main-program-name*
       (let* ((prefix (string-append
                       (symbol->string *main-program-name*) "."))
              (text (symbol->string name)))
         (and (string-prefix? prefix text)
              (> (string-length text) (string-length prefix))
              (string->symbol
               (substring text (string-length prefix)
                          (string-length text)))))))

(define (symbol-last-suffix name)
  (and (symbol? name)
       (let* ((text (symbol->string name))
              (last (let loop ((i (- (string-length text) 1)))
                      (and (>= i 0)
                           (if (char=? (string-ref text i) #\.) i
                               (loop (- i 1)))))))
         (and last
              (< (+ last 1) (string-length text))
              (string->symbol
               (substring text (+ last 1) (string-length text)))))))

(define (inherited-child-name name)
  (and (symbol? name)
       (let* ((text (symbol->string name))
              (last (let loop ((i (- (string-length text) 1)))
                      (and (>= i 0)
                           (if (char=? (string-ref text i) #\.) i
                               (loop (- i 1))))))
              (prev (and last
                         (let loop ((i (- last 1)))
                           (and (>= i 0)
                                (if (char=? (string-ref text i) #\.) i
                                    (loop (- i 1))))))))
         (and prev
              (string->symbol
               (string-append (substring text 0 prev)
                              "." (substring text (+ last 1)
                                             (string-length text))))))))

(define (expand-package-alias name)
  (and (symbol? name)
       (let* ((text (symbol->string name))
              (dot (let loop ((i 0))
                     (cond ((>= i (string-length text)) #f)
                           ((char=? (string-ref text i) #\.) i)
                           (else (loop (+ i 1)))))))
         (and dot
              (let* ((prefix (string->symbol (substring text 0 dot)))
                     (entry (assq prefix *package-aliases*)))
                (and entry
                     (string->symbol
                      (string-append
                       (symbol->string (cdr entry))
                       (substring text dot (string-length text))))))))))

(define (lookup-binding name env namespace)
  (let loop ((frames env))
    (if (null? frames)
        (let ((expanded (expand-package-alias name)))
          (if expanded
              (lookup-binding expanded env namespace)
              (let ((short (or (program-qualified-suffix name)
                               (inherited-child-name name))))
                (and short (lookup-binding short env namespace)))))
        (let ((entry (assq name (frame-slot (car frames) namespace))))
          (if entry
              (cdr entry)
              (loop (cdr frames)))))))

(define (lookup-object name env) (lookup-binding name env 0))
(define (lookup-type name env) (lookup-binding name env 1))
(define (lookup-proc-local name env)
  (lookup-binding name env 2))
(define (qualified-symbol? name)
  (and (symbol? name)
       (let ((text (symbol->string name)))
         (let loop ((i 0))
           (and (< i (string-length text))
                (or (char=? (string-ref text i) #\.)
                    (loop (+ i 1))))))))

(define (lookup-proc name env)
  (let loop ((frames env) (acc '()))
    (if (null? frames)
        (cond ((null? acc)
               (let ((expanded (expand-package-alias name)))
                 (or (and expanded (lookup-proc expanded env))
                     (let ((short (or (program-qualified-suffix name)
                                      (inherited-child-name name))))
                       (and short (lookup-proc short env))))))
              ((null? (cdr acc)) (car acc))
              (else (make-overload-set (reverse acc))))
        (let ((entry (assq name (frame-slot (car frames) 2))))
          (if entry
              (let ((value (cdr entry)))
                (if (qualified-symbol? name)
                    value
                    (loop (cdr frames)
                          (let ((new (if (overload-set? value)
                                         (overload-set-procs value)
                                         (list value))))
                            (let add ((xs new) (acc acc))
                              (cond ((null? xs) acc)
                                    ((let loop ((ys acc))
                                       (cond ((null? ys) #f)
                                             ((same-procedure-binding?
                                               (car xs) (car ys)) #t)
                                             (else (loop (cdr ys)))))
                                     (add (cdr xs) acc))
                                    (else
                                     (add (cdr xs)
                                          (append acc (list (car xs)))))))))))
              (loop (cdr frames) acc))))))

(define (make-overload-set procs) (vector 'overload procs))
(define (overload-set? v)
  (and (vector? v) (eq? (vector-ref v 0) 'overload)))
(define (overload-set-procs v) (vector-ref v 1))

(define (procedure-profile-matches? proc params ret)
  (and (= (length (procedure-params proc)) (length params))
       (let loop ((old (procedure-params proc)) (new params))
         (cond ((null? old) #t)
               ((eq? (type-name (caddr (car old)))
                     (type-name (caddr (car new))))
                (loop (cdr old) (cdr new)))
               (else #f)))
       (let ((old-ret (procedure-return proc)))
         (or (and (not old-ret) (not ret))
             (and old-ret ret
                  (eq? (type-name old-ret) (type-name ret)))))))

(define (procedure-same-profile? a b)
  (and (procedure-value? a) (procedure-value? b)
       (= (length (procedure-params a)) (length (procedure-params b)))
       (let ((ra (procedure-return a)) (rb (procedure-return b)))
         (or (and (not ra) (not rb))
             (and ra rb (eq? (type-name ra) (type-name rb)))))
       (let loop ((pa (procedure-params a)) (pb (procedure-params b)))
         (cond ((null? pa) #t)
               ((and (eq? (type-name (caddr (car pa)))
                          (type-name (caddr (car pb))))
                     (eq? (cadr (car pa)) (cadr (car pb))))
                (loop (cdr pa) (cdr pb)))
               (else #f)))))

(define (define-in-frame! frame namespace name value)
  (let* ((slot (frame-slot frame namespace))
         (entry (assq name slot))
         (private-proc (and *private-scope* (= namespace 2))))
    (when (and *private-scope* (not entry))
      (mark-hidden! frame namespace name))
    (when private-proc
      (for-each hide-procedure!
                (if (overload-set? value)
                    (overload-set-procs value)
                    (list value))))
    (if (and entry
             (or (procedure-value? (cdr entry)) (overload-set? (cdr entry)))
             (or (procedure-value? value) (overload-set? value)))
        (let* ((existing (cdr entry))
               (new-procs (if (overload-set? value)
                              (overload-set-procs value)
                              (list value)))
               (old-procs (if (overload-set? existing)
                              (overload-set-procs existing)
                              (list existing)))
               (procs (append
                       (let loop ((ps old-procs) (acc '()))
                         (cond
                           ((null? ps) (reverse acc))
                           ((and (not (and private-proc entry))
                                 (procedure-value? (car ps))
                                 (procedure-value? (car new-procs))
                                 (procedure-same-profile? (car ps)
                                                          (car new-procs)))
                            (loop (cdr ps) acc))
                           (else (loop (cdr ps) (cons (car ps) acc)))))
                       new-procs))
               (combined (make-overload-set procs)))
          (frame-set-slot! frame namespace
                           (cons (cons name combined) slot))
          combined)
        (begin
          (frame-set-slot! frame namespace
                           (cons (cons name value)
                                 (let loop ((s slot) (acc '()))
                                   (cond ((null? s) (reverse acc))
                                         ((eq? (caar s) name) (loop (cdr s) acc))
                                         (else (loop (cdr s) (cons (car s) acc)))))))
          value))))

(define (define-object! name location env)
  (define-in-frame! (car env) 0 name location))
(define (define-type! name descriptor env)
  (define-in-frame! (car env) 1 name descriptor))
(define (define-proc! name closure env)
  (when (and (memq name '(= /= < <= > >= + - * / ** & and or xor not
                         abs mod rem))
             (or (procedure-value? closure) (overload-set? closure)))
    (set! *user-operator-defined?* #t))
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
(define (access-type? t) (and (pair? t) (eq? (car t) 'access)))
(define (access-type-designated t) (caddr t))

(define (make-scalar-type name base low high)
  (list 'scalar name base low high low high #f #f #f #f))
(define (make-scalar-type-constrained name base low high base-low base-high)
  (list 'scalar name base low high base-low base-high #f #f #f #f))
(define (make-scalar-float-type name low high digits)
  (list 'scalar name 'float low high low high digits digits #f #f))
(define (make-scalar-float-type-base name low high digits base-digits
                                     delta base-delta)
  (list 'scalar name 'float low high low high digits base-digits
        delta base-delta))
(define (make-scalar-float-full name low high base-low base-high
                                digits base-digits delta base-delta)
  (list 'scalar name 'float low high base-low base-high
        digits base-digits delta base-delta))
(define (make-fixed-type name low high digits delta base-delta)
  (list 'scalar name 'float low high low high digits digits delta base-delta))
(define (make-enum-type name literals) (list 'enum name literals))
(define (make-enum-subtype name literals low high base-name)
  (list 'enum name literals low high base-name))
(define (make-array-type name index-name low high elem)
  (list 'array name index-name low high elem name
        (list (list index-name low high))))
(define (make-array-type-base name index-name low high elem base-name)
  (list 'array name index-name low high elem base-name
        (list (list index-name low high))))
(define (make-array-type-dims name index-name low high elem base-name dims)
  (list 'array name index-name low high elem base-name dims))
(define (make-record-type name fields)
  (list 'record name fields '() #f '()))
(define (make-discriminated-record-type name fields discriminants variants)
  (list 'record name fields discriminants variants '()))
(define (make-specialized-record-type name fields constraints)
  (list 'record name fields '() #f constraints))
(define (make-record-full name fields discriminants variants constraints)
  (list 'record name fields discriminants variants constraints))
(define (make-private-type name) (list 'private name))
(define (private-type? t) (and (pair? t) (eq? (car t) 'private)))
(define (make-string-type name low high) (list 'string name low high))
(define (make-access-type name designated) (list 'access name designated))
(define (make-task-type name entries) (list 'task-type name entries))
(define (task-type? t) (and (pair? t) (eq? (car t) 'task-type)))
(define (task-type-entries t) (caddr t))
(define (make-task-value type) (vector 'task type #f #f #f))
(define (task-value? v) (and (vector? v) (eq? (vector-ref v 0) 'task)))
(define (task-value-type v) (vector-ref v 1))
(define (task-value-resume v) (vector-ref v 2))
(define (task-value-done? v) (vector-ref v 3))
(define (task-value-frame v) (vector-ref v 4))
(define (task-value-set-resume! v k) (vector-set! v 2 k))
(define (task-value-set-done! v flag) (vector-set! v 3 flag))
(define (task-value-set-frame! v frame) (vector-set! v 4 frame))
(define *task-bodies* '())
(define *activated-tasks* '())
(define *controlled-objects* '())
(define *current-task-entry* #f)
(define *suspended-tasks* '())
(define *protected-bodies* '())

(define (make-protected-type name discriminants ops components env
                            bindings template)
  (list 'protected-type name discriminants ops components env
        bindings template))
(define (protected-type? t)
  (and (pair? t) (eq? (car t) 'protected-type)))
(define (protected-type-discriminants t) (caddr t))
(define (protected-type-ops t) (cadddr t))
(define (protected-type-components t) (car (cddddr t)))
(define (protected-type-env t) (cadr (cddddr t)))
(define (protected-type-bindings t) (caddr (cddddr t)))
(define (protected-type-template t) (cadddr (cddddr t)))

(define (make-protected-value type frame)
  (vector 'protected-value type frame))
(define (protected-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'protected-value)))
(define (protected-value-type v) (vector-ref v 1))
(define (protected-value-frame v) (vector-ref v 2))

;; ---------------------------------------------------------------------------
;;; Random number generator values

(define random-default-seed 123456789)
(define random-modulus 2147483647)
(define random-seed-limit 2147483646)
(define random-max-image-width 128)
(define *random-reset-count* 0)

(define (make-random-generator type state)
  (vector 'random-generator type state))
(define (random-generator? v)
  (and (vector? v) (eq? (vector-ref v 0) 'random-generator)))
(define (random-generator-type v) (vector-ref v 1))
(define (random-generator-state v) (vector-ref v 2))
(define (random-generator-set-state! v state) (vector-set! v 2 state))

(define (make-random-state type value)
  (vector 'random-state type value))
(define (random-state? v)
  (and (vector? v) (eq? (vector-ref v 0) 'random-state)))
(define (random-state-type v) (vector-ref v 1))
(define (random-state-value v) (vector-ref v 2))
(define (random-state-set-value! v value) (vector-set! v 2 value))

(define (random-state-equal? a b)
  (and (random-state? a) (random-state? b)
       (eq? (type-name (random-state-type a))
            (type-name (random-state-type b)))
       (= (random-state-value a) (random-state-value b))))

(define (random-seed-value initiator)
  (+ 1 (modulo initiator random-seed-limit)))

(define (random-generator-next! generator)
  (if (not (random-generator? generator))
      (ada-internal-error "random operation needs a Generator"))
  (let* ((old (random-generator-state generator))
         (old (if (or (not (exact-integer-value? old))
                      (= old 0))
                  1 old))
         (next (modulo (* 48271 old) random-modulus)))
    (when (= next 0) (set! next 1))
    (random-generator-set-state! generator next)
    next))

(define (float-random-value generator)
  (/ (- (random-generator-next! generator) 1) 2147483646.0))

(define (random-state-image state)
  (if (random-state? state)
      (number->string (random-state-value state))
      (ada-internal-error "Image needs a random generator State")))

(define (random-state-from-image type coded)
  (if (not (string? coded))
      (ada-internal-error "Value needs a coded state string"))
  (let ((value (string->number coded)))
    (if (and (exact-integer-value? value)
             (>= value 0)
             (< value random-modulus))
        (make-random-state type value)
        (raise-constraint! "invalid random generator state image"))))

(define (random-ordinal-value value)
  (cond
    ((exact-integer-value? value) value)
    ((char? value) (char->integer value))
    ((boolean-value? value) (if value 1 0))
    ((enum-value? value) (enum-value-index value))
    (else (ada-internal-error "random range value is not discrete"))))

(define (random-type-ordinal-bounds type)
  (cond
    ((enum-type? type)
     (cons (enum-low type) (enum-high type)))
    ((scalar-type? type)
     (case (scalar-base type)
       ((integer)
        (cons (or (scalar-low type) -2147483648)
              (or (scalar-high type) 2147483647)))
       ((character)
        (cons (char->integer
               (or (scalar-low type) (integer->char 0)))
              (char->integer
               (or (scalar-high type) (integer->char 255)))))
       ((boolean) (cons 0 1))
       (else (ada-internal-error "type is not discrete"))))
    (else (ada-internal-error "type is not discrete"))))

(define (random-type-from-ordinal type ordinal)
  (cond
    ((enum-type? type) (make-enum-value type ordinal))
    ((scalar-type? type)
     (case (scalar-base type)
       ((integer) ordinal)
       ((character) (integer->char ordinal))
       ((boolean) (not (= ordinal 0)))
       (else (ada-internal-error "type is not discrete"))))
    (else (ada-internal-error "type is not discrete"))))

(define (random-discrete-default generator result-type)
  (let* ((bounds (random-type-ordinal-bounds result-type))
         (low (car bounds))
         (high (cdr bounds))
         (span (+ 1 (- high low)))
         (raw (random-generator-next! generator)))
    (random-type-from-ordinal
     result-type (+ low (modulo (- raw 1) span)))))

(define (random-discrete-range generator result-type first last)
  (let ((low (random-ordinal-value first))
        (high (random-ordinal-value last)))
    (if (> low high)
        (raise-constraint! "random range has First greater than Last"))
    (let* ((span (+ 1 (- high low)))
           (raw (random-generator-next! generator)))
      (random-type-from-ordinal
       result-type (+ low (modulo (- raw 1) span))))))

(define (install-random-procedures! tag frame env kind result-type
                                   state-type)
  (let* ((prefix (string-append "random."
                                (symbol->string tag) "."))
         (make-name
          (lambda (operation)
            (builtin (string-append prefix operation)
                     (lambda (args) #f)
                     (list 'random kind result-type))))
         (random-function
          (lambda (args)
            (let ((generator (car args)))
              (if (eq? kind 'float)
                  (float-random-value generator)
                  (cond
                    ((= (length args) 1)
                     (random-discrete-default generator result-type))
                    ((= (length args) 3)
                     (random-discrete-range generator result-type
                                            (cadr args) (caddr args)))
                    (else
                     (ada-internal-error
                      "Discrete Random needs one or three arguments"))))))))
    (define-proc!
     'random
     (builtin (string-append prefix "random")
              random-function
              (list 'random kind result-type))
     (list frame))
    (define-proc!
     'uniform
     (builtin (string-append prefix "uniform")
              random-function
              (list 'random kind result-type))
     (list frame))
    (define-proc!
     'value
     (builtin (string-append prefix "value")
              (lambda (args)
                (let ((value (car args)))
                  (cond
                    ((string? value)
                     (random-state-from-image state-type value))
                    ((random-generator? value)
                     (random-function args))
                    (else
                     (ada-internal-error
                      "Value needs a coded state string")))))
              (list 'random kind result-type))
     (list frame))
    (define-proc!
     'image
     (builtin (string-append prefix "image")
              (lambda (args) (random-state-image (car args)))
              (list 'random kind result-type))
     (list frame))
    (define-proc!
     'reset
     (builtin (string-append prefix "reset")
              (lambda (args)
                (let ((generator (car args))
                      (rest (cdr args)))
                  (if (not (random-generator? generator))
                      (ada-internal-error "Reset needs a Generator"))
                  (cond
                    ((null? rest)
                     (set! *random-reset-count* (+ *random-reset-count* 1))
                     (random-generator-set-state!
                      generator
                      (random-seed-value (+ 7919 (* 104729
                                                    *random-reset-count*)))))
                    ((random-state? (car rest))
                     (random-generator-set-state!
                      generator (random-state-value (car rest))))
                    ((exact-integer-value? (car rest))
                     (random-generator-set-state!
                      generator (random-seed-value (car rest))))
                    (else
                     (ada-internal-error
                      "Reset needs an Integer or State argument")))
                  #f))
              (list 'random kind result-type))
     (list frame))
    (define-proc!
     'restore
     (builtin (string-append prefix "restore")
              (lambda (args)
                (let ((generator (car args))
                      (state (cadr args)))
                  (if (and (random-generator? generator)
                           (random-state? state))
                      (begin
                        (random-generator-set-state!
                         generator (random-state-value state))
                        #f)
                      (ada-internal-error
                       "Restore needs a Generator and State")))))
     (list frame))
    (define-proc!
     'save
     (builtin (string-append prefix "save")
              (lambda (args)
                (let ((generator (car args))
                      (state (cadr args)))
                  (if (and (random-generator? generator)
                           (random-state? state))
                      (begin
                        (random-state-set-value!
                         state (random-generator-state generator))
                        #f)
                      (ada-internal-error
                       "Save needs a Generator and State")))))
     (list frame))
    (define-proc!
     '=
     (builtin (string-append prefix "=")
              (lambda (args)
                (if (random-state-equal? (car args) (cadr args)) #t #f)))
     (list frame))
    (define-proc!
     '/=
     (builtin (string-append prefix "/=")
              (lambda (args)
                (if (random-state-equal? (car args) (cadr args)) #f #t)))
     (list frame))))

(define (install-float-random-package! env)
  (let* ((frame (make-frame))
         (integer-type (lookup-type 'integer env))
         (generator-type
          (list 'random-generator
                'ada.numerics.float_random.generator 'float))
         (state-type
          (list 'random-state
                'ada.numerics.float_random.state 'float))
         (uniform-type
          (make-scalar-type 'uniformly_distributed 'float 0.0 1.0)))
    (define-type! 'generator generator-type (list frame))
    (define-type! 'state state-type (list frame))
    (define-type! 'uniformly_distributed uniform-type (list frame))
    (define-object!
     'max_image_width
     (make-cell integer-type #f random-max-image-width)
     (list frame))
    (install-random-procedures! 'float_random frame env 'float #f
                                state-type)
    (register-package-frame! 'ada.numerics.float_random frame)
    (register-package-frame! 'float_random frame)
    (mirror-package! 'ada.numerics.float_random frame env)
    (mirror-package! 'float_random frame env)))

(define (install-discrete-random-package! name result-type frame env)
  (let* ((integer-type (lookup-type 'integer env))
         (stem (symbol->string name))
         (generator-type
          (list 'random-generator
                (string->symbol (string-append stem ".generator"))
                'discrete))
         (state-type
          (list 'random-state
                (string->symbol (string-append stem ".state"))
                'discrete)))
    (define-type! 'result_subtype result-type (list frame))
    (define-type! 'generator generator-type (list frame))
    (define-type! 'state state-type (list frame))
    (define-object!
     'max_image_width
     (make-cell integer-type #f random-max-image-width)
     (list frame))
    (install-random-procedures! name frame env 'discrete result-type
                                state-type)
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (resolve-discrete-random-actual actuals env)
  (let ((actual (let loop ((as actuals) (fallback #f))
                  (cond
                    ((null? as) fallback)
                    ((and (pair? (car as))
                          (eq? (car (car as)) 'generic-actual)
                          (eq? (cadr (car as)) 'result_subtype))
                     (car as))
                    ((and (pair? (car as))
                          (eq? (car (car as)) 'generic-actual))
                     (car as))
                    ((not fallback)
                     (loop (cdr as) (car as)))
                    (else (loop (cdr as) fallback))))))
    (or (cond
         ((not actual) #f)
         ((eq? (car actual) 'generic-actual)
          (let* ((expr (caddr actual))
                 (name (cond
                         ((and (pair? expr) (eq? (car expr) 'name))
                          (cadr expr))
                         ((and (pair? expr)
                               (memq (car expr) '(name select)))
                          (dotted-name expr))
                         (else #f))))
            (and name (lookup-type name env))))
         (else (resolve-type-spec actual env)))
        (ada-internal-error
         "Discrete_Random needs a discrete type actual"))))

(define *complex-type-registry* '())

(define (register-complex-record-type! complex-type real-type imaginary-type)
  (set! *complex-type-registry*
        (cons (list complex-type real-type imaginary-type)
              *complex-type-registry*)))

(define (complex-type-info type)
  (let loop ((entries *complex-type-registry*))
    (cond ((null? entries) #f)
          ((eq? (caar entries) type) (car entries))
          (else (loop (cdr entries))))))

(define (complex-record-type? type)
  (and (complex-type-info type) #t))

(define (complex-value? value)
  (and (record-value? value)
       (complex-record-type? (record-value-type value))))

(define (imaginary-type? type)
  (and (pair? type) (eq? (car type) 'imaginary-type)))
(define (make-imaginary-type name real-type complex-type)
  (list 'imaginary-type name real-type complex-type))
(define (imaginary-type-real-type type) (caddr type))
(define (imaginary-type-complex-type type) (cadddr type))

(define (make-imaginary-value type coefficient)
  (vector 'imaginary type (inexact coefficient)))
(define (imaginary-value? value)
  (and (vector? value) (eq? (vector-ref value 0) 'imaginary)))
(define (imaginary-value-type value) (vector-ref value 1))
(define (imaginary-value-coefficient value) (vector-ref value 2))
(define (imaginary-value-set-coefficient! value coefficient)
  (vector-set! value 2 (inexact coefficient)))

(define (complex-value-type value) (record-value-type value))
(define (complex-type-real-type complex-type)
  (cadr (complex-type-info complex-type)))
(define (complex-type-imaginary-type complex-type)
  (caddr (complex-type-info complex-type)))

(define (make-complex-value complex-type re im)
  (let ((real-type (complex-type-real-type complex-type)))
    (make-record-value
     complex-type
     (list (cons 're (make-cell real-type #t (inexact re)))
           (cons 'im (make-cell real-type #t (inexact im)))))))

(define (complex-re value)
  (cond ((complex-value? value)
         (location-get (record-field-location value 're)))
        ((imaginary-value? value) 0.0)
        ((number-value? value) (inexact value))
        (else (ada-internal-error "Re requires a complex value"))))

(define (complex-im value)
  (cond ((complex-value? value)
         (location-get (record-field-location value 'im)))
        ((imaginary-value? value)
         (imaginary-value-coefficient value))
        ((number-value? value) 0.0)
        (else (ada-internal-error "Im requires a complex value"))))

(define (complex-pair value)
  (cons (complex-re value) (complex-im value)))

(define (complex-result-type left right)
  (cond ((complex-value? left) (complex-value-type left))
        ((complex-value? right) (complex-value-type right))
        ((imaginary-value? left)
         (imaginary-type-complex-type (imaginary-value-type left)))
        ((imaginary-value? right)
         (imaginary-type-complex-type (imaginary-value-type right)))
        (else #f)))

(define (cp-add a b)
  (cons (+ (car a) (car b)) (+ (cdr a) (cdr b))))
(define (cp-sub a b)
  (cons (- (car a) (car b)) (- (cdr a) (cdr b))))
(define (cp-mul a b)
  (cons (- (* (car a) (car b)) (* (cdr a) (cdr b)))
        (+ (* (car a) (cdr b)) (* (cdr a) (car b)))))
(define (cp-div a b)
  (let ((c (car b)) (d (cdr b)))
    (if (and (= c 0.0) (= d 0.0))
        (raise-constraint! "complex division by zero")
        (let ((den (+ (* c c) (* d d))))
          (cons (/ (+ (* (car a) c) (* (cdr a) d)) den)
                (/ (- (* (cdr a) c) (* (car a) d)) den))))))

(define (cp-sqrt z)
  (let ((x (car z)) (y (cdr z)))
    (cond
      ((= y 0.0)
       (cond ((> x 0.0) (cons (sqrt x) 0.0))
             ((= x 0.0) (cons 0.0 0.0))
             (else (cons 0.0 (sqrt (- x))))))
      ((= x 0.0)
       (let ((r (sqrt (/ (abs y) 2.0))))
         (cons r (if (> y 0.0) r (- r)))))
      (else
       (let* ((r (sqrt (+ (* x x) (* y y))))
              (re (sqrt (/ (+ r x) 2.0)))
              (im (sqrt (/ (- r x) 2.0))))
         (cons re (if (< y 0.0) (- im) im)))))))

(define (cp-exp z)
  (let ((e (exp (car z))))
    (cons (* e (cos (cdr z))) (* e (sin (cdr z))))))

(define (cp-log z)
  (if (and (= (car z) 0.0) (= (cdr z) 0.0))
      (raise-constraint! "Log of complex zero")
      (cons (log (sqrt (+ (* (car z) (car z)) (* (cdr z) (cdr z)))))
            (let ((arg (complex-argument-pair z)))
              (if (> arg math-pi) (- arg (* 2.0 math-pi)) arg)))))

(define (cp-scale z factor)
  (cons (* factor (car z)) (* factor (cdr z))))

(define (cp-neg z) (cons (- (car z)) (- (cdr z))))

(define (cp-sin z)
  (let ((x (car z)) (y (cdr z)))
    (cons (* (sin x) (math-cosh-value y))
          (* (cos x) (math-sinh-value y)))))

(define (cp-cos z)
  (let ((x (car z)) (y (cdr z)))
    (cons (* (cos x) (math-cosh-value y))
          (- (* (sin x) (math-sinh-value y))))))

(define (cp-sinh z)
  (let ((x (car z)) (y (cdr z)))
    (cons (* (math-sinh-value x) (cos y))
          (* (math-cosh-value x) (sin y)))))

(define (cp-cosh z)
  (let ((x (car z)) (y (cdr z)))
    (cons (* (math-cosh-value x) (cos y))
          (* (math-sinh-value x) (sin y)))))

(define (cp-tan z) (cp-div (cp-sin z) (cp-cos z)))
(define (cp-cot z) (cp-div (cp-cos z) (cp-sin z)))
(define (cp-tanh z) (cp-div (cp-sinh z) (cp-cosh z)))
(define (cp-coth z) (cp-div (cp-cosh z) (cp-sinh z)))

(define (cp-i-mul z)
  (cons (- (cdr z)) (car z)))
(define (cp-neg-i-mul z)
  (cons (cdr z) (- (car z))))

(define (cp-arcsin z)
  (if (and (math-near? (car z) 0.0) (math-near? (cdr z) 0.0))
      (cons 0.0 0.0)
      (cp-neg-i-mul
       (cp-log (cp-add (cp-i-mul z)
                       (cp-sqrt (cp-sub (cons 1.0 0.0)
                                        (cp-mul z z))))))))

(define (cp-arccos z)
  (let ((result
         (cp-neg-i-mul
          (cp-log (cp-add z
                          (cp-i-mul (cp-sqrt
                                     (cp-sub (cons 1.0 0.0)
                                             (cp-mul z z)))))))))
    result))

(define (cp-arctan z)
  (if (and (math-near? (car z) 0.0) (math-near? (cdr z) 0.0))
      (cons 0.0 0.0)
      (cp-scale
       (cp-neg-i-mul
        (cp-sub (cp-log (cp-add (cons 1.0 0.0) (cp-i-mul z)))
                (cp-log (cp-sub (cons 1.0 0.0) (cp-i-mul z)))))
       0.5)))

(define (cp-arccot z)
  (if (and (math-near? (car z) 0.0) (math-near? (cdr z) 0.0))
      (cons (/ math-pi 2.0) 0.0)
      (let* ((iz (cp-i-mul z))
             (result (cp-scale
                      (cp-i-mul
                       (cp-log (cp-div (cp-sub z (cons 0.0 1.0))
                                       (cp-add z (cons 0.0 1.0)))))
                      0.5)))
        (if (< (car result) 0.0)
            (cons (+ math-pi (car result)) (cdr result))
            result))))

(define (cp-arcsinh z)
  (cp-log (cp-add z (cp-sqrt (cp-add (cons 1.0 0.0)
                                     (cp-mul z z))))))

(define (cp-arccosh z)
  (let* ((one (cons 1.0 0.0))
         (half (cons 0.5 0.0))
         (a (cp-sqrt (cp-mul (cp-add one z) half)))
         (b (cp-sqrt (cp-mul (cp-sub z one) half)))
         (result (cp-scale (cp-log (cp-add a b)) 2.0)))
    (if (<= (car result) 0.0) (cp-neg result) result)))

(define (cp-arctanh z)
  (cp-scale (cp-sub (cp-log (cp-add (cons 1.0 0.0) z))
                    (cp-log (cp-sub (cons 1.0 0.0) z)))
            0.5))

(define (cp-arccoth z)
  (cond
    ((and (= (car z) 0.0) (= (cdr z) 0.0))
     (cons 0.0 (/ math-pi 2.0)))
    (else
     (let* ((result
             (cp-scale (cp-log (cp-div (cp-add (cons 1.0 0.0) z)
                                       (cp-sub z (cons 1.0 0.0))))
                       0.5))
            (result (if (< (cdr result) 0.0)
                        (cons (car result) (+ math-pi (cdr result)))
                        result))
            (result (if (= (car z) 0.0)
                        (cons 0.0 (cdr result))
                        result)))
       result))))

(define (cp-pow a b)
  (cond
    ((and (= (car a) 0.0) (= (cdr a) 0.0)
          (= (car b) 0.0) (= (cdr b) 0.0))
     (raise-argument-error! "zero complex ** zero"))
    ((and (= (car a) 0.0) (= (cdr a) 0.0) (< (car b) 0.0))
     (raise-constraint! "zero complex ** negative exponent"))
    ((and (= (car a) 0.0) (= (cdr a) 0.0)) a)
    ((and (= (car b) 0.0) (= (cdr b) 0.0)) (cons 1.0 0.0))
    ((and (= (car b) 1.0) (= (cdr b) 0.0)) a)
    (else (cp-exp (cp-mul b (cp-log a))))))

(define (cp-integer-power z n)
  (let loop ((result (cons 1.0 0.0))
             (factor z)
             (exponent n))
    (cond ((= exponent 0) result)
          ((< exponent 0)
           (cp-div (cons 1.0 0.0)
                   (cp-integer-power z (- n))))
          ((odd? exponent)
           (loop (cp-mul result factor) (cp-mul factor factor)
                 (quotient exponent 2)))
          (else
           (loop result (cp-mul factor factor)
                 (quotient exponent 2))))))

(define (complex-argument-pair z)
  (let ((a (car z)) (b (cdr z)))
    (cond
      ((= b 0.0) (if (>= a 0.0) 0.0 math-pi))
      ((= a 0.0) (if (>= b 0.0) (/ math-pi 2.0) (- (/ math-pi 2.0))))
      (else (atan b a)))))

(define (complex-modulus-of value)
  (cond ((complex-value? value)
         (let ((z (complex-pair value)))
           (sqrt (+ (* (car z) (car z)) (* (cdr z) (cdr z))))))
        ((imaginary-value? value)
         (abs (imaginary-value-coefficient value)))
        ((number-value? value) (abs (inexact value)))
        (else (ada-internal-error "Modulus requires a complex value"))))

(define (complex-conjugate-value value)
  (cond ((complex-value? value)
         (let ((z (complex-pair value)))
           (make-complex-value (complex-value-type value)
                               (car z) (- (cdr z)))))
        ((imaginary-value? value)
         (make-imaginary-value (imaginary-value-type value)
                               (- (imaginary-value-coefficient value))))
        (else (ada-internal-error "Conjugate requires a complex value"))))

(define (complex-binary-op op left right)
  (cond
    ((memq op '(< <= > >=))
     (if (and (imaginary-value? left) (imaginary-value? right))
         (op (imaginary-value-coefficient left)
             (imaginary-value-coefficient right))
         (ada-internal-error "complex ordering requires Imaginary operands")))
    ((eq? op '**)
     (let ((ctype (complex-result-type left right)))
       (cond
         ((and (imaginary-value? left)
               (exact-integer-value? right))
          (let* ((n right)
                 (m (expt (imaginary-value-coefficient left) n))
                 (sel (modulo n 4)))
            (make-complex-value
             ctype
             (cond ((= sel 0) m) ((= sel 2) (- m)) (else 0.0))
             (cond ((= sel 1) m) ((= sel 3) (- m)) (else 0.0)))))
         ((and (complex-value? left)
               (exact-integer-value? right))
          (let ((z (cp-integer-power (complex-pair left) right)))
            (make-complex-value ctype (car z) (cdr z))))
         (else
          (let ((lp (if (number-value? left)
                        (cons (inexact left) 0.0)
                        (complex-pair left)))
                (rp (if (number-value? right)
                        (cons (inexact right) 0.0)
                        (complex-pair right))))
            (make-complex-value ctype (cp-pow lp rp)))))))
    ((and (imaginary-value? left) (imaginary-value? right))
     (case op
       ((+)
        (make-imaginary-value
         (imaginary-value-type left)
         (+ (imaginary-value-coefficient left)
            (imaginary-value-coefficient right))))
       ((-)
        (make-imaginary-value
         (imaginary-value-type left)
         (- (imaginary-value-coefficient left)
            (imaginary-value-coefficient right))))
       ((*)
        (- (* (imaginary-value-coefficient left)
              (imaginary-value-coefficient right))))
       ((/)
        (let ((den (imaginary-value-coefficient right)))
          (if (= den 0.0)
              (raise-constraint! "imaginary division by zero")
              (/ (imaginary-value-coefficient left) den))))
       (else (ada-internal-error "unsupported Imaginary operation"))))
    ((and (imaginary-value? left) (number-value? right))
     (let ((a (imaginary-value-coefficient left))
           (b (inexact right))
           (itype (imaginary-value-type left))
           (ctype (imaginary-type-complex-type
                   (imaginary-value-type left))))
       (case op
         ((+) (make-complex-value ctype b a))
         ((-) (make-complex-value ctype (- b) a))
         ((*) (make-imaginary-value itype (* a b)))
         ((/) (if (= b 0.0)
                  (raise-constraint! "division by zero")
                  (make-imaginary-value itype (/ a b))))
         (else (ada-internal-error "unsupported Imaginary/Real operation")))))
    ((and (number-value? left) (imaginary-value? right))
     (let ((a (inexact left))
           (b (imaginary-value-coefficient right))
           (itype (imaginary-value-type right))
           (ctype (imaginary-type-complex-type
                   (imaginary-value-type right))))
       (case op
         ((+) (make-complex-value ctype a b))
         ((-) (make-complex-value ctype a (- b)))
         ((*) (make-imaginary-value itype (* a b)))
         ((/) (if (= b 0.0)
                  (raise-constraint! "division by zero")
                  (make-imaginary-value itype (- (/ a b)))))
         (else (ada-internal-error "unsupported Real/Imaginary operation")))))
    (else
     (let ((ctype (complex-result-type left right))
           (lp (complex-pair left))
           (rp (complex-pair right)))
       (case op
         ((+) (let ((z (cp-add lp rp)))
                (make-complex-value ctype (car z) (cdr z))))
         ((-) (let ((z (cp-sub lp rp)))
                (make-complex-value ctype (car z) (cdr z))))
         ((*) (let ((z (cp-mul lp rp)))
                (make-complex-value ctype (car z) (cdr z))))
         ((/) (let ((z (cp-div lp rp)))
                (make-complex-value ctype (car z) (cdr z))))
         (else (ada-internal-error "unsupported complex operation")))))))

(define (complex-unary-op op value)
  (case op
    ((+)
     (cond ((complex-value? value) value)
           ((imaginary-value? value) value)
           ((number-value? value) value)
           (else (ada-internal-error "+ requires a numeric value"))))
    ((-)
     (cond ((complex-value? value)
            (let ((z (complex-pair value)))
              (make-complex-value (complex-value-type value)
                                  (- (car z)) (- (cdr z)))))
           ((imaginary-value? value)
            (make-imaginary-value (imaginary-value-type value)
                                  (- (imaginary-value-coefficient value))))
           ((number-value? value) (- value))
           (else (ada-internal-error "- requires a numeric value"))))
    ((abs)
     (cond ((or (complex-value? value) (imaginary-value? value)
                (number-value? value))
            (complex-modulus-of value))
           (else (ada-internal-error "abs requires a numeric value"))))
    (else (ada-internal-error "unsupported complex unary operation"))))

(define (ast-mentions-symbols? expr names)
  (cond ((symbol? expr) (and (memq expr names) #t))
        ((pair? expr)
         (or (ast-mentions-symbols? (car expr) names)
             (ast-mentions-symbols? (cdr expr) names)))
        (else #f)))

(define (preelaborate-protected-components components discriminants env)
  (let ((names (map car discriminants)))
    (let loop ((decls components) (acc '()))
      (cond
        ((null? decls) (reverse acc))
        ((eq? (car (car decls)) 'object-decl)
         (let* ((decl (car decls))
                (obj-names (cadr decl))
                (constant (caddr decl))
                (spec (cadddr decl))
                (init (car (cddddr decl))))
           (if (and spec
                    (not (ast-mentions-symbols? spec names))
                    (not (ast-mentions-symbols? init names)))
               (let ((type (resolve-type-spec spec env)))
                 (let loop-names ((ns obj-names) (acc acc))
                   (if (null? ns)
                       (loop (cdr decls) acc)
                       (let ((value
                              (if (and constant (not init))
                                  #f
                                  (eval-object-init init type env (car ns)))))
                         (loop-names (cdr ns)
                                     (cons (list (car ns) type constant value)
                                           acc))))))
               (loop (cdr decls) acc))))
        (else (loop (cdr decls) acc))))))

(define (install-protected-template-component! entry env)
  (let ((name (car entry))
        (type (cadr entry))
        (constant (caddr entry))
        (value (cadddr entry)))
    (define-object! name
                    (make-cell type (not constant) (copy-value value))
                    env)))

(define (make-protected-object type)
  (let* ((frame (make-frame))
         (env (cons frame (protected-type-env type)))
         (bindings (protected-type-bindings type))
         (template (protected-type-template type)))
    (for-each
     (lambda (disc)
       (let* ((name (car disc))
              (spec (cadr disc))
              (default (caddr disc))
              (dtype (resolve-type-spec spec env))
              (binding (assoc name bindings))
              (value (if binding
                         (cdr binding)
                         (if default
                             (eval-expr-typed default env dtype)
                             (default-value dtype)))))
         (define-object! name (make-cell dtype #f value) env)))
     (protected-type-discriminants type))
    (for-each
     (lambda (decl)
       (if (and (eq? (car decl) 'object-decl)
                (let ((names (cadr decl)))
                  (and (pair? names)
                       (let loop ((ns names))
                         (cond ((null? ns) #t)
                               ((assoc (car ns) template)
                                (loop (cdr ns)))
                               (else #f))))))
           (for-each
            (lambda (name)
              (install-protected-template-component!
               (assoc name template) env))
            (cadr decl))
           (exec-declaration decl env)))
     (protected-type-components type))
    (make-protected-value type frame)))

(define (specialize-protected-type-with-constraints base constraints env)
  (let* ((discs (protected-type-discriminants base))
         (values (map (lambda (c) (eval-expr c env)) constraints)))
    (if (> (length values) (length discs))
        (ada-internal-error "too many protected discriminant constraints"))
    (make-protected-type
     (type-name base)
     discs
     (protected-type-ops base)
     (protected-type-components base)
     (protected-type-env base)
     (map cons (map car discs) values)
     (protected-type-template base))))

(define (protected-operation-info key name)
  (let ((entry (assq key *protected-bodies*)))
    (and entry (assq name (cdr entry)))))

(define (remove-eq item items)
  (let loop ((rest items) (acc '()))
    (cond ((null? rest) (reverse acc))
          ((eq? (car rest) item) (loop (cdr rest) acc))
          (else (loop (cdr rest) (cons (car rest) acc))))))
(define *current-task* #f)
(define *task-return* #f)

(define (make-class-wide-type name base) (list 'class-wide name base))
(define (class-wide-type? t) (and (pair? t) (eq? (car t) 'class-wide)))
(define (class-wide-base t) (caddr t))

(define (scalar-base t) (caddr t))
(define (scalar-low t) (cadddr t))
(define (scalar-high t) (car (cddddr t)))
(define (scalar-base-low t)
  (if (>= (length t) 7) (list-ref t 5) (scalar-low t)))
(define (scalar-base-high t)
  (if (>= (length t) 7) (list-ref t 6) (scalar-high t)))
(define (scalar-digits t)
  (if (>= (length t) 8) (list-ref t 7) #f))
(define (scalar-base-digits t)
  (if (>= (length t) 9) (list-ref t 8) (scalar-digits t)))
(define (scalar-delta t)
  (if (>= (length t) 10) (list-ref t 9) #f))
(define (scalar-base-delta t)
  (if (>= (length t) 11) (list-ref t 10) (scalar-delta t)))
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
(define (array-base-name t)
  (if (>= (length t) 7) (list-ref t 6) (type-name t)))
(define (array-type-dims t)
  (if (and (>= (length t) 8) (list-ref t 7))
      (list-ref t 7)
      (list (list (array-index-name t) (array-low t) (array-high t)))))
(define (array-type-rank t) (length (array-type-dims t)))
(define (dims-length dims)
  (let loop ((dims dims) (n 1))
    (if (null? dims) n
        (let ((lo (discrete-position (cadr (car dims))))
              (hi (discrete-position (caddr (car dims)))))
          (loop (cdr dims) (* n (max 0 (+ (- hi lo) 1))))))))
(define (dims->type-dims name dims)
  (map (lambda (d) (list name (cadr d) (caddr d))) dims))
(define (record-fields t) (caddr t))
(define (record-discriminants t)
  (if (>= (length t) 4) (cadddr t) '()))
(define (record-variants t)
  (if (>= (length t) 5) (car (cddddr t)) #f))
(define (record-constraints t)
  (if (>= (length t) 6) (cadr (cddddr t)) '()))
(define (discriminated-record-type? t)
  (and (record-type? t) (pair? (record-discriminants t))))

(define (extend-env env)
  (cons (make-frame) env))

(define (record-variant-fields variants disc-name disc-value env)
  (if (not variants)
      '()
      (let* ((alts (cadr variants))
             (chosen
              (let loop ((rest alts))
                (cond ((null? rest) '())
                      ((let choice-loop ((cs (caar rest)))
                         (cond ((null? cs) #t)
                               ((eq? (caar cs) 'others-choice) #t)
                               ((eq? (caar cs) 'range-choice)
                                (and (number-value? disc-value)
                                     (>= disc-value
                                         (eval-expr (car (cdar cs)) env))
                                     (<= disc-value
                                         (eval-expr (car (cddr (car cs))) env))))
                               (else
                                (value-equal?
                                 (eval-expr (car (cdar cs)) env)
                                 disc-value))))
                       (cdar rest))
                      (else (loop (cdr rest)))))))
        chosen)))

(define (resolve-record-field field env)
  (let* ((spec (cadr field))
         (type (if (and (pair? spec)
                        (memq (car spec)
                              '(scalar enum array record string access
                                      task-type protected-type class-wide
                                      tag-type)))
                   spec
                   (resolve-type-spec spec env)))
         (default
          (if (and (>= (length field) 3) (caddr field))
              (let ((spec (caddr field)))
                (if (and (vector? spec)
                         (eq? (vector-ref spec 0) 'field-default))
                    (field-default-value spec)
                    (eval-expr-typed spec env type)))
              (default-value type))))
    (list (car field) type default)))

(define (concrete-record-fields type env)
  ;; Assumes discriminant names are already bound in env. Returns resolved
  ;; components in declaration order.
  (let* ((fixed (map (lambda (field) (resolve-record-field field env))
                     (record-fields type)))
         (variants (record-variants type))
         (variant-fields
          (if variants
              (let* ((dname (car variants))
                     (loc (lookup-object dname env))
                     (dvalue (if loc (location-get loc) #f)))
                (map (lambda (field) (resolve-record-field field env))
                     (record-variant-fields variants dname dvalue env)))
              '())))
    (append fixed variant-fields)))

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
  (make-array-value-dims type (list (list 'index low high)) elems))
(define (make-array-value-dims type dims elems)
  (vector 'array type
          (cadr (car dims)) (caddr (car dims)) elems dims))
(define (array-value-dims v)
  (if (>= (vector-length v) 6)
      (vector-ref v 5)
      (list (list 'index (array-value-low v) (array-value-high v)))))
(define (array-value-total v)
  (vector-length (array-value-elems v)))

(define (character-array-type? type)
  (and (array-type? type)
       (let ((elem (array-element-type type)))
         (and (scalar-type? elem) (eq? (scalar-base elem) 'character)))))

(define (string->character-array type text)
  (let* ((dims (array-type-dims type))
         (n (string-length text))
         (usable-dims
          (if (and (not (any (lambda (d)
                               (or (not (cadr d)) (not (caddr d))))
                             dims))
                   (= (dims-length dims) n))
              dims
              (list (list (array-index-name type) 1 n))))
         (elems (make-vector n)))
    (let loop ((i 0))
      (when (< i n)
        (vector-set! elems i (string-ref text i))
        (loop (+ i 1))))
    (make-array-value-dims type usable-dims elems)))

(define (coerce-value-to-type type value)
  (cond
    ((and (character-array-type? type) (string? value))
     (string->character-array type value))
    (else value)))
(define (array-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'array)))
(define (array-value-type v) (vector-ref v 1))
(define (array-value-low v) (vector-ref v 2))
(define (array-value-high v) (vector-ref v 3))
(define (array-value-elems v) (vector-ref v 4))

(define (make-access-value type cell)
  (vector 'access type cell))
(define (access-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'access)))
(define (access-value-type v) (vector-ref v 1))
(define (access-value-cell v) (vector-ref v 2))
(define (null-access) (make-access-value #f #f))
(define (null-access? v)
  (and (access-value? v) (not (access-value-cell v))))
(define (dereference-access value)
  (if (null-access? value)
      (raise-constraint! "dereference of null access")
      (location-get (access-value-cell value))))
(define (access-designated-type v)
  (let ((type (access-value-type v)))
    (and type (access-type-designated type))))

(define (record-type-constrained? type)
  (or (pair? (record-constraints type))
      (and (memq (type-name type) *constrained-record-types*) #t)))

(define (make-record-value type fields)
  (vector 'record type fields (record-type-constrained? type) type))
(define (make-record-value-with-constrained type fields constrained?)
  (vector 'record type fields constrained? type))
(define (record-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'record)))
(define (record-value-type v) (vector-ref v 1))
(define (record-value-fields v) (vector-ref v 2))
(define (record-value-constrained? v)
  (and (>= (vector-length v) 4) (vector-ref v 3)))
(define (record-value-set-constrained! v flag)
  (if (>= (vector-length v) 4) (vector-set! v 3 flag)))
(define (record-value-tag v)
  (if (>= (vector-length v) 5) (vector-ref v 4) (record-value-type v)))
(define (record-value-set-tag! v type)
  (if (>= (vector-length v) 5) (vector-set! v 4 type)))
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
      ((boolean)
       (and (boolean-value? value)
            (or (not (boolean? low))
                (>= (if value 1 0) (if low 1 0)))
            (or (not (boolean? high))
                (<= (if value 1 0) (if high 1 0)))))
      (else #f))))

(define (record-same-components? ta tb)
  (let loop ((fa (record-fields ta)) (fb (record-fields tb)))
    (cond ((null? fa) (null? fb))
          ((null? fb) #f)
          ((eq? (caar fa) (caar fb)) (loop (cdr fa) (cdr fb)))
          (else #f))))

(define (record-has-components? expected value)
  (let ((names (map car (record-value-fields value))))
    (let loop ((fields (append (record-discriminants expected)
                               (record-fields expected))))
      (cond ((null? fields) #t)
            ((memq (caar fields) names) (loop (cdr fields)))
            (else #f)))))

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
              (let ((low (or (string-low type) 1))
                    (high (string-high type)))
                (or (and (< high low) (= (string-length value) 0))
                    (= (string-length value) (+ (- high low) 1)))))))
    ((array)
     (and (array-value? value)
          (let ((target-element (array-element-type type))
                (value-element (array-element-type (array-value-type value))))
            (or (eq? (type-name target-element) (type-name value-element))
                (and (scalar-type? target-element)
                     (scalar-type? value-element)
                     (eq? (scalar-base target-element)
                          (scalar-base value-element)))))
          (let ((target-dims (array-type-dims type))
                (value-dims (array-value-dims value)))
            (and (= (length target-dims) (length value-dims))
                 (let loop ((td target-dims) (vd value-dims))
                   (cond ((null? td) #t)
                         ((not (cadr (car td))) (loop (cdr td) (cdr vd)))
                         ((not (= (dim-count (car td)) (dim-count (car vd))))
                          #f)
                         (else (loop (cdr td) (cdr vd)))))))))
    ((record)
     (and (record-value? value)
          (or (eq? (type-name (record-value-type value)) (type-name type))
              (record-same-components? (record-value-type value) type)
              (record-has-components? type value))
          (let loop ((constraints (record-constraints type)))
            (cond ((null? constraints) #t)
                  (else
                   (let ((entry (assq (caar constraints)
                                      (record-value-fields value))))
                     (and entry
                          (value-equal? (location-get (cdr entry))
                                        (cdar constraints))
                          (loop (cdr constraints)))))))))
    ((access)
     (and (access-value? value)
          (or (null-access? value)
              (not (access-type-designated type))
              (let ((designated (access-type-designated type)))
                (or (procedure-value?
                     (location-get (access-value-cell value)))
                    (type-accepts? designated
                                   (location-get
                                    (access-value-cell value))))))))
    ((imaginary-type)
     (and (imaginary-value? value)
          (eq? (type-name (imaginary-value-type value))
               (type-name type))))
    ((random-generator)
     (and (random-generator? value)
          (eq? (type-name (random-generator-type value))
               (type-name type))))
    ((random-state)
     (and (random-state? value)
          (eq? (type-name (random-state-type value))
               (type-name type))))
    ((file-type) (text-file? value))
    ((picture-type)
     (picture-value? value))
    ((bounded-string)
     (bounded-value? value))
    ((unbounded-string)
     (unbounded-value? value))
    ((tag-type)
     (tag-value? value))
    ((protected-type)
     (and (protected-value? value)
          (eq? (type-name (protected-value-type value))
               (type-name type))))
    ((task-type)
     (and (task-value? value)
          (eq? (type-name (task-value-type value))
               (type-name type))))
    ((class-wide)
     (cond
       ((record-value? value)
        (record-is-covered? (record-value-type value)
                            (type-name (class-wide-base type))))
       ((task-value? value)
        (record-is-covered? (task-value-type value)
                            (type-name (class-wide-base type))))
       (else #f)))
    (else #f)))

(define (require-type type value where)
  (let ((value (coerce-value-to-type type value)))
  (if (type-accepts? type value)
      value
      (raise-constraint!
       (string-append where ": value does not match declared type "
                      (symbol->string (type-name type)))))))

(define (coerce-record-assignment type value)
  (if (and (record-type? type) (record-value? value))
      (let ((result
             (make-record-value-with-constrained
              type (record-value-fields value)
              (or (record-type-constrained? type)
                  (record-value-constrained? value)))))
        (record-value-set-tag! result (record-value-tag value))
        result)
      value))

(define (copy-value value)
  (cond
    ((imaginary-value? value)
     (make-imaginary-value (imaginary-value-type value)
                           (imaginary-value-coefficient value)))
    ((random-state? value)
     (make-random-state (random-state-type value)
                        (random-state-value value)))
    ((unbounded-value? value)
     (make-unbounded (string-copy (unbounded-text value))))
    ((bounded-value? value)
     (make-bounded-value (bounded-max value)
                         (string-copy (bounded-text value))))
    ((text-file? value) value)
    ((string? value)
     (let* ((copy (string-copy value))
            (low (string-lower-bound value))
            (high (string-upper-bound value)))
       (register-string-lower-bound! copy low)
       (when (not (= high (+ low (string-length copy) -1)))
         (register-string-upper-bound! copy high))
       copy))
    ((array-value? value)
     (let* ((elems (array-value-elems value))
            (n (vector-length elems))
            (copy (make-vector n)))
       (let loop ((i 0))
         (when (< i n)
           (vector-set! copy i (copy-value (vector-ref elems i)))
           (loop (+ i 1))))
       (make-array-value-dims (array-value-type value)
                              (array-value-dims value)
                              copy)))
    ((record-value? value)
     (let ((factors (map (lambda (entry)
                           (cons (car entry)
                                 (make-cell (location-type (cdr entry))
                                            (location-mutable? (cdr entry))
                                            (copy-value (location-get (cdr entry))))))
                         (record-value-fields value))))
       (let ((result
              (make-record-value-with-constrained
               (record-value-type value) factors
               (record-value-constrained? value))))
         (record-value-set-tag! result (record-value-tag value))
         result)))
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
    ((and (access-value? a) (access-value? b))
     (cond ((and (null-access? a) (null-access? b)) #t)
           ((or (null-access? a) (null-access? b)) #f)
           (else (eq? (access-value-cell a) (access-value-cell b)))))
    ((and (string? a) (string? b)) (string=? a b))
    ((and (array-value? a) (array-value? b))
     (let ((ea (array-value-elems a))
           (eb (array-value-elems b))
           (da (array-value-dims a))
           (db (array-value-dims b)))
       (and (= (length da) (length db))
            (let shape ((da da) (db db))
              (cond ((null? da) #t)
                    ((not (= (dim-count (car da)) (dim-count (car db)))) #f)
                    (else (shape (cdr da) (cdr db)))))
            (= (vector-length ea) (vector-length eb))
            (let loop ((i 0))
              (or (>= i (vector-length ea))
                  (and (value-equal? (vector-ref ea i) (vector-ref eb i))
                       (loop (+ i 1))))))))
    ((and (bounded-value? a) (bounded-value? b))
     (string=? (bounded-text a) (bounded-text b)))
    ((or (and (bounded-value? a) (string? b))
         (and (string? a) (bounded-value? b)))
     (string=? (bounded-as-text a) (bounded-as-text b)))
    ((and (unbounded-value? a) (unbounded-value? b))
     (string=? (unbounded-text a) (unbounded-text b)))
    ((or (and (unbounded-value? a) (string? b))
         (and (string? a) (unbounded-value? b)))
     (string=? (if (unbounded-value? a) (unbounded-text a) a)
               (if (unbounded-value? b) (unbounded-text b) b)))
    ((and (tag-value? a) (tag-value? b))
     (string-ci=? (tag-value-name a) (tag-value-name b)))
    ((and (record-value? a) (record-value? b))
     (let loop ((fa (record-value-fields a)))
       (cond
         ((null? fa) #t)
         (else
          (let ((entry (assq (caar fa) (record-value-fields b))))
            (if entry
                (and (value-equal? (location-get (cdar fa))
                                   (location-get (cdr entry)))
                     (loop (cdr fa)))
                (loop (cdr fa))))))))
    ((and (imaginary-value? a) (imaginary-value? b))
     (and (= (imaginary-value-coefficient a)
             (imaginary-value-coefficient b))))
    ((and (random-state? a) (random-state? b))
     (random-state-equal? a b))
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

(define (builtin name fn . data)
  (list->vector (append (list 'builtin name fn) data)))
(define (builtin? v) (and (vector? v) (eq? (vector-ref v 0) 'builtin)))
(define (builtin-name v) (vector-ref v 1))
(define (builtin-function v) (vector-ref v 2))
(define (builtin-data v)
  (if (>= (vector-length v) 4) (vector-ref v 3) #f))
(define (same-builtin-data? a b)
  (let ((da (builtin-data a))
        (db (builtin-data b)))
    (cond
      ((and (not da) (not db)) #t)
      ((and da db (eq? (car da) 'io))
       (and (eq? (car db) 'io)
            (eq? (cadr da) (cadr db))
            (eq? (caddr da) (caddr db))
            (eq? (list-ref da 3) (list-ref db 3))))
      (else #f))))

(define *builtin-bounded-max* '())
(define (register-builtin-bounded-max! proc max)
  (set! *builtin-bounded-max* (cons (cons proc max) *builtin-bounded-max*)))
(define (builtin-bounded-max proc)
  (let ((entry (assq proc *builtin-bounded-max*)))
    (and entry (cdr entry))))

(define (same-procedure-binding? a b)
  (or (eq? a b)
      (and (builtin? a) (builtin? b)
           (string=? (builtin-name a) (builtin-name b))
           (equal? (builtin-bounded-max a) (builtin-bounded-max b))
           (same-builtin-data? a b))
      (and (overload-set? a) (overload-set? b)
           (equal? (overload-set-procs a) (overload-set-procs b)))))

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

(define (ada-integer-base-image n base)
  (if (= base 10)
      (if (exact-integer-value? n)
          (number->string n)
          (number->string (round n)))
      (let* ((value (if (exact-integer-value? n) n (round n)))
             (negative (< value 0))
             (digits (string-upcase
                      (number->string (if negative (- value) value) base)))
             (text (string-append (number->string base) "#" digits "#")))
        (if negative (string-append "-" text) text))))

(define (pad-output-left text width)
  (if (>= (string-length text) width)
      text
      (string-append (make-string (- width (string-length text)) #\space)
                     text)))

(define (value->string-for-output value)
  (cond
    ((string? value) value)
    ((char? value) (string value))
    ((exact-integer-value? value) (ada-integer-image value))
    ((flonum-value? value) (ada-float-image value))
    ((boolean-value? value) (if value "TRUE" "FALSE"))
    ((enum-value? value) (ada-image value (enum-value-type value)))
    (else (display-to-string value))))

(define (make-builtins) '())

;; ---------------------------------------------------------------------------
;;; Global environment
;; ---------------------------------------------------------------------------

(define (calendar-encode year month day seconds)
  (+ (* year 10000.0) (* month 100.0) day
     (/ seconds 86400.0)))

(define (calendar-whole value)
  (exact (round (floor value))))

(define (install-calendar-package! env)
  (let ((frame (make-frame))
        (time-type (make-scalar-type 'ada.calendar.time 'float #f #f)))
    (define-type! 'time time-type (list frame))
    (define-proc!
     'time_of
     (builtin "ada.calendar.time_of"
              (lambda (args)
                (if (< (length args) 3)
                    (ada-internal-error "Time_Of needs year, month and day")
                    (calendar-encode (car args) (cadr args) (caddr args)
                                     (if (null? (cdddr args)) 0.0
                                         (cadddr args))))))
     (list frame))
    (define-proc!
     'clock
     (builtin "ada.calendar.clock"
              (lambda (args) (calendar-encode 2026 12 14 0.0)))
     (list frame))
    (define-proc!
     'year
     (builtin "ada.calendar.year"
              (lambda (args)
                (quotient (calendar-whole (car args)) 10000)))
     (list frame))
    (define-proc!
     'month
     (builtin "ada.calendar.month"
              (lambda (args)
                (quotient (modulo (calendar-whole (car args)) 10000) 100)))
     (list frame))
    (define-proc!
     'day
     (builtin "ada.calendar.day"
              (lambda (args)
                (modulo (calendar-whole (car args)) 100)))
     (list frame))
    (define-proc!
     'seconds
     (builtin "ada.calendar.seconds"
              (lambda (args)
                (* (- (car args) (floor (car args))) 86400.0)))
     (list frame))
    (define-proc!
     '+
     (builtin "ada.calendar.+"
              (lambda (args)
                (+ (car args) (/ (cadr args) 86400.0))))
     (list frame))
    (define-proc!
     '-
     (builtin "ada.calendar.-"
              (lambda (args)
                (if (and (number? (cadr args))
                         (> (abs (cadr args)) 100000.0))
                    (* (- (car args) (cadr args)) 86400.0)
                    (- (car args) (/ (cadr args) 86400.0)))))
     (list frame))
    (register-package-frame! 'ada.calendar frame)
    (mirror-package! 'ada.calendar frame env)))

(define (install-tags-package! env)
  (let ((frame (make-frame))
        (tag-type (list 'tag-type 'ada.tags.tag)))
    (define-type! 'tag tag-type (list frame))
    (let ((error (make-exception-object 'ada.tags.tag_error)))
      (set! *ada-tag-error* error)
      (define-object! 'tag_error (make-cell #f #f error) (list frame)))
    (define-proc!
     'external_tag
     (builtin "ada.tags.external_tag"
              (lambda (args)
                (if (or (null? args) (not (tag-value? (car args))))
                    (ada-internal-error "External_Tag needs a tag")
                    (tag-value-name (car args)))))
     (list frame))
    (define-proc!
     'expanded_name
     (builtin "ada.tags.expanded_name"
              (lambda (args)
                (if (or (null? args) (not (tag-value? (car args))))
                    (ada-internal-error "Expanded_Name needs a tag")
                    (tag-value-name (car args)))))
     (list frame))
    (define-proc!
     'internal_tag
     (builtin "ada.tags.internal_tag"
              (lambda (args)
                (if (or (null? args) (not (string? (car args))))
                    (ada-internal-error "Internal_Tag needs a string")
                    (or (lookup-tag-name (car args))
                        (raise-tag-error!
                         (string-append "unknown tag "
                                        (car args)))))))
     (list frame))
    (define-proc!
     '=
     (builtin "ada.tags.="
              (lambda (args)
                (and (= (length args) 2)
                     (tag-value? (car args))
                     (tag-value? (cadr args))
                     (string-ci=? (tag-value-name (car args))
                                  (tag-value-name (cadr args))))))
     (list frame))
    (define-proc!
     '/=
     (builtin "ada.tags./="
              (lambda (args)
                (not (and (= (length args) 2)
                          (tag-value? (car args))
                          (tag-value? (cadr args))
                          (string-ci=? (tag-value-name (car args))
                                       (tag-value-name (cadr args)))))))
     (list frame))
    (register-package-frame! 'ada.tags frame)
    (mirror-package! 'ada.tags frame env)))

(define (install-exceptions-package! env)
  (let* ((frame (make-frame))
         (occurrence-type (list 'exception-occurrence
                                'ada.exceptions.exception_occurrence)))
    (define-type! 'exception_occurrence occurrence-type (list frame))
    (define-proc!
     'exception_name
     (builtin "ada.exceptions.exception_name"
              (lambda (args)
                (let ((value (car args)))
                  (if (ada-exception-condition? value)
                      (string-upcase
                       (symbol->string
                        (exception-object-name (cadr value))))
                      ""))))
     (list frame))
    (define-proc!
     'exception_message
     (builtin "ada.exceptions.exception_message"
              (lambda (args)
                (let ((value (car args)))
                  (if (and (ada-exception-condition? value)
                           (caddr value)
                           (string? (caddr value)))
                      (caddr value)
                      ""))))
     (list frame))
    (define-proc!
     'exception_information
     (builtin "ada.exceptions.exception_information"
              (lambda (args)
                (let ((value (car args)))
                  (if (ada-exception-condition? value)
                      (string-append
                       (string-upcase
                        (symbol->string
                         (exception-object-name (cadr value))))
                       ": "
                       (if (and (caddr value) (string? (caddr value)))
                           (caddr value) ""))
                      ""))))
     (list frame))
    (define-proc!
     'reraise_occurrence
     (builtin "ada.exceptions.reraise_occurrence"
              (lambda (args)
                (let ((value (car args)))
                  (if (ada-exception-condition? value)
                      (raise value)
                      (ada-internal-error
                       "Reraise_Occurrence needs an exception occurrence")))))
     (list frame))
    (register-package-frame! 'ada.exceptions frame)
    (mirror-package! 'ada.exceptions frame env)))

(define math-pi
  3.14159265358979323846264338327950288419716939937511)
(define math-e
  2.71828182845904523536028747135266249775724709369996)
(define math-two-pi (* 2.0 math-pi))

(define (install-numerics-package! env)
  (let ((frame (make-frame))
        (float-type (lookup-type 'float env)))
    (define-object! 'pi (make-cell float-type #f math-pi) (list frame))
    (define-object! 'e (make-cell float-type #f math-e) (list frame))
    (let ((error (make-exception-object 'ada.numerics.argument_error)))
      (set! *argument-error* error)
      (define-object! 'argument_error (make-cell #f #f error)
                      (list frame)))
    (register-package-frame! 'ada.numerics frame)
    (register-package-frame! 'numerics frame)
    (mirror-package! 'ada.numerics frame env)
    (mirror-package! 'numerics frame env)))

(define (math-num value where)
  (if (number-value? value)
      (inexact value)
      (ada-internal-error
       (string-append where " requires a numeric argument"))))

(define (math-param-entry entries name position)
  (or (find-raw-entry entries name)
      (find-raw-entry entries position)))

(define (math-param entries name position default)
  (let ((entry (math-param-entry entries name position)))
    (if entry (cdr entry) default)))

(define (math-near? a b)
  (< (abs (- a b)) 1.0e-12))

(define (math-cycle-fraction x cycle where)
  (if (<= cycle 0.0)
      (raise-argument-error!
       (string-append where ": Cycle must be positive")))
  (let* ((q (/ x cycle))
         (fraction (- q (floor q))))
    (if (or (math-near? fraction 0.0)
            (math-near? fraction 1.0))
        0.0
        fraction)))

(define (math-sqrt-value value)
  (let ((x (math-num value "Sqrt")))
    (cond ((< x 0.0)
           (raise-argument-error! "Sqrt argument is negative"))
          ((= x 0.0) 0.0)
          ((= x 1.0) 1.0)
          (else (sqrt x)))))

(define (math-log-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Log"))
         (base-entry (math-param-entry entries 'base 1)))
    (cond
      ((< x 0.0) (raise-argument-error! "Log argument is negative"))
      ((= x 0.0) (raise-constraint! "Log argument is zero"))
      ((not base-entry)
       (if (= x 1.0) 0.0 (log x)))
      (else
       (let ((base (math-num (cdr base-entry) "Log")))
         (cond ((or (<= base 0.0) (= base 1.0))
                (raise-argument-error! "invalid Log base"))
               ((= x 1.0) 0.0)
               ((= base math-e) (log x))
               (else (/ (log x) (log base)))))))))

(define (math-exp-value value)
  (let ((x (math-num value "Exp")))
    (if (= x 0.0) 1.0 (exp x))))

(define (math-pow left right)
  (let ((left (inexact left))
        (right (inexact right)))
    (cond
      ((< left 0.0)
       (raise-argument-error! "negative left operand of **"))
      ((and (= left 0.0) (= right 0.0))
       (raise-argument-error! "zero ** zero"))
      ((and (= left 0.0) (< right 0.0))
       (raise-constraint! "zero ** negative exponent"))
      ((= right 0.0) 1.0)
      ((= right 1.0) left)
      ((= left 1.0) 1.0)
      ((= left 0.0) 0.0)
      (else (expt left right)))))

(define (math-sin-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Sin"))
         (cycle-entry (math-param-entry entries 'cycle 1)))
    (if cycle-entry
        (let ((f (math-cycle-fraction
                  x (math-num (cdr cycle-entry) "Sin") "Sin")))
          (cond
            ((math-near? f 0.0) 0.0)
            ((math-near? f 0.25) 1.0)
            ((math-near? f 0.5) 0.0)
            ((math-near? f 0.75) -1.0)
            (else (sin (* math-two-pi f)))))
        (if (= x 0.0) 0.0 (sin x)))))

(define (math-cos-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Cos"))
         (cycle-entry (math-param-entry entries 'cycle 1)))
    (if cycle-entry
        (let ((f (math-cycle-fraction
                  x (math-num (cdr cycle-entry) "Cos") "Cos")))
          (cond
            ((math-near? f 0.0) 1.0)
            ((math-near? f 0.25) 0.0)
            ((math-near? f 0.5) -1.0)
            ((math-near? f 0.75) 0.0)
            (else (cos (* math-two-pi f)))))
        (if (= x 0.0) 1.0 (cos x)))))

(define (math-tan-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Tan"))
         (cycle-entry (math-param-entry entries 'cycle 1)))
    (if cycle-entry
        (let ((f (math-cycle-fraction
                  x (math-num (cdr cycle-entry) "Tan") "Tan")))
          (cond
            ((or (math-near? f 0.25) (math-near? f 0.75))
             (raise-constraint! "Tan is undefined at this cycle point"))
            ((or (math-near? f 0.0) (math-near? f 0.5)) 0.0)
            (else (tan (* math-two-pi f)))))
        (if (= x 0.0) 0.0 (tan x)))))

(define (math-cot-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Cot"))
         (cycle-entry (math-param-entry entries 'cycle 1)))
    (if cycle-entry
        (let ((f (math-cycle-fraction
                  x (math-num (cdr cycle-entry) "Cot") "Cot")))
          (cond
            ((or (math-near? f 0.0) (math-near? f 0.5))
             (raise-constraint! "Cot is undefined at this cycle point"))
            ((or (math-near? f 0.25) (math-near? f 0.75)) 0.0)
            (else
             (let ((angle (* math-two-pi f)))
               (/ (cos angle) (sin angle))))))
        (if (= x 0.0)
            (raise-constraint! "Cot is undefined at zero")
            (/ (cos x) (sin x))))))

(define (math-arcsin-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Arcsin"))
         (cycle-entry (math-param-entry entries 'cycle 1)))
    (when cycle-entry
      (math-cycle-fraction x (math-num (cdr cycle-entry) "Arcsin")
                           "Arcsin"))
    (if (> (abs x) 1.0)
        (raise-argument-error! "Arcsin argument outside -1 .. 1"))
    (let ((result (if (= x 0.0) 0.0 (asin x))))
      (if cycle-entry
          (* result (/ (inexact (cdr cycle-entry)) math-two-pi))
          result))))

(define (math-arccos-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Arccos"))
         (cycle-entry (math-param-entry entries 'cycle 1)))
    (when cycle-entry
      (math-cycle-fraction x (math-num (cdr cycle-entry) "Arccos")
                           "Arccos"))
    (if (> (abs x) 1.0)
        (raise-argument-error! "Arccos argument outside -1 .. 1"))
    (let ((result (if (= x 1.0) 0.0 (acos x))))
      (if cycle-entry
          (* result (/ (inexact (cdr cycle-entry)) math-two-pi))
          result))))

(define (math-arctan-value entries)
  (let* ((y (math-num (math-param entries 'y 0 #f) "Arctan"))
         (x (math-num (math-param entries 'x 1 1.0) "Arctan"))
         (cycle-entry (math-param-entry entries 'cycle 2)))
    (if (and (= y 0.0) (= x 0.0))
        (raise-argument-error! "Arctan(0.0, 0.0) is undefined"))
    (when cycle-entry
      (math-cycle-fraction y (math-num (cdr cycle-entry) "Arctan")
                           "Arctan"))
    (let ((result (if (and (= y 0.0) (> x 0.0)) 0.0 (atan y x))))
      (if cycle-entry
          (* result (/ (inexact (cdr cycle-entry)) math-two-pi))
          result))))

(define (math-arccot-value entries)
  (let* ((x (math-num (math-param entries 'x 0 #f) "Arccot"))
         (y (math-num (math-param entries 'y 1 1.0) "Arccot"))
         (cycle-entry (math-param-entry entries 'cycle 2)))
    (if (and (= x 0.0) (= y 0.0))
        (raise-argument-error! "Arccot(0.0, 0.0) is undefined"))
    (when cycle-entry
      (math-cycle-fraction x (math-num (cdr cycle-entry) "Arccot")
                           "Arccot"))
    (let ((result (if (and (= y 0.0) (> x 0.0)) 0.0 (atan y x))))
      (if cycle-entry
          (* result (/ (inexact (cdr cycle-entry)) math-two-pi))
          result))))

(define (math-sinh-value value)
  (let ((x (math-num value "Sinh")))
    (cond ((= x 0.0) 0.0)
          ((> x 40.0) (* 0.5 (exp x)))
          ((< x -40.0) (* -0.5 (exp (- x))))
          (else (/ (- (exp x) (exp (- x))) 2.0)))))

(define (math-cosh-value value)
  (let ((x (math-num value "Cosh")))
    (cond ((= x 0.0) 1.0)
          ((> x 40.0) (* 0.5 (exp x)))
          ((< x -40.0) (* 0.5 (exp (- x))))
          (else (/ (+ (exp x) (exp (- x))) 2.0)))))

(define (math-tanh-value value)
  (let ((x (math-num value "Tanh")))
    (cond ((= x 0.0) 0.0)
          ((> x 20.0) 1.0)
          ((< x -20.0) -1.0)
          (else
           (let ((e (exp (* 2.0 x))))
             (/ (- e 1.0) (+ e 1.0)))))))

(define (math-coth-value value)
  (let ((x (math-num value "Coth")))
    (cond ((= x 0.0) (raise-constraint! "Coth is undefined at zero"))
          ((> x 20.0) 1.0)
          ((< x -20.0) -1.0)
          (else (/ (math-cosh-value x) (math-sinh-value x))))))

(define (math-arcsinh-value value)
  (let ((x (math-num value "Arcsinh")))
    (cond ((= x 0.0) 0.0)
          ((< x 0.0) (- (math-arcsinh-value (- x))))
          ((> x 1.0e150) (log (* 2.0 x)))
          (else (log (+ x (sqrt (+ (* x x) 1.0))))))))

(define (math-arccosh-value value)
  (let ((x (math-num value "Arccosh")))
    (cond ((< x 1.0)
           (raise-argument-error! "Arccosh argument is less than one"))
          ((= x 1.0) 0.0)
          ((> x 1.0e150) (log (* 2.0 x)))
          (else (log (+ x (sqrt (* (- x 1.0) (+ x 1.0)))))))))

(define (math-arctanh-value value)
  (let ((x (math-num value "Arctanh"))
        (ax (abs (inexact value))))
    (cond ((> ax 1.0)
           (raise-argument-error! "Arctanh argument magnitude exceeds one"))
          ((= ax 1.0)
           (raise-constraint! "Arctanh is undefined at +/-1"))
          ((= x 0.0) 0.0)
          (else (* 0.5 (log (/ (+ 1.0 x) (- 1.0 x))))))))

(define (math-arccoth-value value)
  (let ((x (math-num value "Arccoth"))
        (ax (abs (inexact value))))
    (cond ((< ax 1.0)
           (raise-argument-error! "Arccoth argument magnitude is below one"))
          ((= ax 1.0)
           (raise-constraint! "Arccoth is undefined at +/-1"))
          (else (* 0.5 (log (/ (+ x 1.0) (- x 1.0))))))))

(define (execute-math-builtin proc args env)
  (let* ((op (cadr (builtin-data proc)))
         (entries (evaluate-raw-args args env)))
    (case op
      ((sqrt)
       (math-sqrt-value (math-param entries 'x 0 #f)))
      ((log) (math-log-value entries))
      ((exp)
       (math-exp-value (math-param entries 'x 0 #f)))
      ((**)
       (math-pow (math-num (math-param entries 'left 0 #f) "**")
                 (math-num (math-param entries 'right 1 #f) "**")))
      ((sin) (math-sin-value entries))
      ((cos) (math-cos-value entries))
      ((tan) (math-tan-value entries))
      ((cot) (math-cot-value entries))
      ((arcsin) (math-arcsin-value entries))
      ((arccos) (math-arccos-value entries))
      ((arctan) (math-arctan-value entries))
      ((arccot) (math-arccot-value entries))
      ((sinh)
       (math-sinh-value (math-param entries 'x 0 #f)))
      ((cosh)
       (math-cosh-value (math-param entries 'x 0 #f)))
      ((tanh)
       (math-tanh-value (math-param entries 'x 0 #f)))
      ((coth)
       (math-coth-value (math-param entries 'x 0 #f)))
      ((arcsinh)
       (math-arcsinh-value (math-param entries 'x 0 #f)))
      ((arccosh)
       (math-arccosh-value (math-param entries 'x 0 #f)))
      ((arctanh)
       (math-arctanh-value (math-param entries 'x 0 #f)))
      ((arccoth)
       (math-arccoth-value (math-param entries 'x 0 #f)))
      (else (ada-internal-error "unknown elementary function")))))

(define (install-elementary-functions-instance! tag frame env)
  (for-each
   (lambda (op)
     (define-proc!
      op
      (builtin (string-append "math." (symbol->string tag) "."
                              (symbol->string op))
               (lambda (args) #f)
               (list 'math op))
      (list frame)))
   '(sqrt log exp ** sin cos tan cot arcsin arccos arctan arccot
     sinh cosh tanh coth arcsinh arccosh arctanh arccoth)))

(define (install-elementary-functions-package! env)
  (let ((frame (make-frame)))
    (install-elementary-functions-instance! 'elementary_functions frame env)
    (register-package-frame! 'ada.numerics.elementary_functions frame)
    (register-package-frame! 'elementary_functions frame)
    (mirror-package! 'ada.numerics.elementary_functions frame env)
    (mirror-package! 'elementary_functions frame env)))

(define (resolve-generic-float-actual actuals env)
  (let ((actual (let loop ((as actuals) (fallback #f))
                  (cond
                    ((null? as) fallback)
                    ((and (pair? (car as))
                          (eq? (car (car as)) 'generic-actual)
                          (eq? (cadr (car as)) 'float_type))
                     (car as))
                    ((and (pair? (car as))
                          (eq? (car (car as)) 'generic-actual))
                     (car as))
                    ((not fallback) (loop (cdr as) (car as)))
                    (else (loop (cdr as) fallback))))))
    (or (cond
         ((not actual) #f)
         ((eq? (car actual) 'generic-actual)
          (let* ((expr (caddr actual))
                 (name (cond
                         ((and (pair? expr) (eq? (car expr) 'name))
                          (cadr expr))
                         ((and (pair? expr)
                               (memq (car expr) '(name select)))
                          (dotted-name expr))
                         (else #f))))
            (and name (lookup-type name env))))
         (else (resolve-type-spec actual env)))
        (ada-internal-error
         "Generic_Elementary_Functions needs a floating type actual"))))

(define (install-generic-elementary-functions-package! name result-type
                                                        frame env)
  (define-type! 'float_type result-type (list frame))
  (install-elementary-functions-instance! name frame env)
  (register-package-frame! name frame)
  (mirror-package! name frame env))

(define (complex-real-value value where)
  (if (number-value? value)
      (inexact value)
      (ada-internal-error (string-append where " requires a real argument"))))

(define (complex-raw-entry entries name position)
  (or (find-raw-entry entries name)
      (find-raw-entry entries position)))

(define (execute-complex-builtin proc args env)
  (let* ((data (builtin-data proc))
         (op (cadr data))
         (complex-type (caddr data))
         (imaginary-type (cadddr data))
         (entries (evaluate-raw-args args env)))
    (case op
      ((re)
       (complex-re (math-param entries 'x 0 #f)))
      ((im)
       (complex-im (math-param entries 'x 0 #f)))
      ((set_re)
       (let* ((target-location
               (eval-lvalue (assoc-arg-expr args 'x 0) env))
              (current (location-get target-location))
              (new-re (complex-real-value
                       (eval-expr (assoc-arg-expr args 're 1) env)
                       "Set_Re")))
         (if (not (complex-value? current))
             (ada-internal-error "Set_Re needs a Complex target"))
         (let ((z (complex-pair current)))
           (location-set!
            target-location
            (make-complex-value (complex-value-type current)
                                new-re (cdr z))))
         #f))
      ((set_im)
       (let* ((target-location
               (eval-lvalue (assoc-arg-expr args 'x 0) env))
              (current (location-get target-location))
              (new-im (complex-real-value
                       (eval-expr (assoc-arg-expr args 'im 1) env)
                       "Set_Im")))
         (cond
           ((complex-value? current)
            (let ((z (complex-pair current)))
              (location-set!
               target-location
               (make-complex-value (complex-value-type current)
                                   (car z) new-im))))
           ((imaginary-value? current)
            (location-set!
             target-location
             (make-imaginary-value (imaginary-value-type current)
                                   new-im)))
           (else (ada-internal-error "Set_Im needs a Complex or Imaginary target")))
         #f))
      ((compose_from_cartesian)
       (let* ((re-entry (complex-raw-entry entries 're 0))
              (im-entry (complex-raw-entry entries 'im 1)))
         (cond
           ((and re-entry im-entry)
            (let ((re (cdr re-entry)) (im (cdr im-entry)))
              (make-complex-value
               complex-type
               (if (number-value? re) (inexact re) (complex-re re))
               (if (number-value? im) (inexact im) (complex-im im)))))
           (re-entry
            (let ((v (cdr re-entry)))
              (if (imaginary-value? v)
                  (make-complex-value complex-type 0.0
                                      (imaginary-value-coefficient v))
                  (make-complex-value complex-type
                                      (complex-real-value
                                       v "Compose_From_Cartesian")
                                      0.0))))
           (im-entry
            (let ((v (cdr im-entry)))
              (make-complex-value
               complex-type 0.0
               (if (imaginary-value? v)
                   (imaginary-value-coefficient v)
                   (complex-real-value v "Compose_From_Cartesian")))))
           (else
            (ada-internal-error
             "Compose_From_Cartesian needs Re and/or Im")))))
      ((modulus)
       (complex-modulus-of (math-param entries 'x 0 #f)))
      ((abs)
       (let ((value (math-param entries 'right 0 #f)))
         (if (or (complex-value? value) (imaginary-value? value)
                 (number-value? value))
             (complex-modulus-of value)
             (ada-internal-error "abs requires a complex value"))))
      ((argument)
       (let* ((x (math-param entries 'x 0 #f))
              (cycle-entry (complex-raw-entry entries 'cycle 1))
              (angle (complex-argument-pair (complex-pair x))))
         (if cycle-entry
             (let ((cycle (complex-real-value (cdr cycle-entry) "Argument")))
               (if (<= cycle 0.0)
                   (raise-argument-error! "Argument Cycle must be positive")
                   (* angle (/ cycle math-two-pi))))
             angle)))
      ((compose_from_polar)
       (let* ((modulus (complex-real-value
                        (math-param entries 'modulus 0 #f)
                        "Compose_From_Polar"))
              (argument (complex-real-value
                         (math-param entries 'argument 1 #f)
                         "Compose_From_Polar"))
              (cycle-entry (complex-raw-entry entries 'cycle 2)))
         (cond
           ((= modulus 0.0)
            (make-complex-value complex-type 0.0 0.0))
           ((not cycle-entry)
            (make-complex-value complex-type
                                (* modulus (cos argument))
                                (* modulus (sin argument))))
           (else
            (let ((cycle (complex-real-value (cdr cycle-entry)
                                             "Compose_From_Polar")))
              (if (<= cycle 0.0)
                  (raise-argument-error!
                   "Compose_From_Polar Cycle must be positive")
                  (cond
                    ((= argument 0.0)
                     (make-complex-value complex-type modulus 0.0))
                    ((= argument (/ cycle 4.0))
                     (make-complex-value complex-type 0.0 modulus))
                    ((= argument (/ cycle 2.0))
                     (make-complex-value complex-type (- modulus) 0.0))
                    ((= argument (* 3.0 (/ cycle 4.0)))
                     (make-complex-value complex-type 0.0 (- modulus)))
                    (else
                     (let ((angle (/ (* math-two-pi argument) cycle)))
                       (make-complex-value
                        complex-type
                        (* modulus (cos angle))
                        (* modulus (sin angle))))))))))))
      ((conjugate)
       (complex-conjugate-value (math-param entries 'x 0 #f)))
      ((+ - abs)
       (if (= (length args) 1)
           (complex-unary-op op (math-param entries 'right 0 #f))
           (complex-binary-op op
                              (math-param entries 'left 0 #f)
                              (math-param entries 'right 1 #f))))
      ((* / ** < <= > >=)
       (complex-binary-op op
                          (math-param entries 'left 0 #f)
                          (math-param entries 'right 1 #f)))
      (else (ada-internal-error "unknown complex types operation")))))

(define (install-complex-types-package! name frame env real-type)
  (let* ((stem (symbol->string name))
         (complex-type
          (make-record-type
           (string->symbol (string-append stem ".complex"))
           (list (list 're real-type) (list 'im real-type))))
         (imaginary-type
          (make-imaginary-type
           (string->symbol (string-append stem ".imaginary"))
           real-type complex-type)))
    (register-complex-record-type! complex-type real-type imaginary-type)
    (define-type! 'complex complex-type (list frame))
    (define-type! 'imaginary imaginary-type (list frame))
    (define-object! 'i
                    (make-cell imaginary-type #f
                               (make-imaginary-value imaginary-type 1.0))
                    (list frame))
    (define-object! 'j
                    (make-cell imaginary-type #f
                               (make-imaginary-value imaginary-type 1.0))
                    (list frame))
    (for-each
     (lambda (op)
       (define-proc!
        op
        (builtin (string-append "complex." stem "."
                                (symbol->string op))
                 (lambda (args) #f)
                 (list 'complex op complex-type imaginary-type real-type))
        (list frame)))
     '(re im set_re set_im compose_from_cartesian modulus abs
       argument compose_from_polar conjugate + - * / ** < <= > >=))
    (register-package-frame! name frame)
    (mirror-package! name frame env)
    (list complex-type imaginary-type real-type)))

(define (complex-math-result-type value default-type)
  (cond ((complex-value? value) (complex-value-type value))
        ((imaginary-value? value)
         (imaginary-type-complex-type (imaginary-value-type value)))
        (else default-type)))

(define (complex-math-value op value default-type)
  (let* ((ctype (complex-math-result-type value default-type))
         (z (complex-pair value))
         (result
          (case op
            ((sqrt) (cp-sqrt z))
            ((log) (cp-log z))
            ((exp) (cp-exp z))
            ((sin) (cp-sin z))
            ((cos) (cp-cos z))
            ((tan) (cp-tan z))
            ((cot) (cp-cot z))
            ((arcsin) (cp-arcsin z))
            ((arccos) (cp-arccos z))
            ((arctan) (cp-arctan z))
            ((arccot) (cp-arccot z))
            ((sinh) (cp-sinh z))
            ((cosh) (cp-cosh z))
            ((tanh) (cp-tanh z))
            ((coth) (cp-coth z))
            ((arcsinh) (cp-arcsinh z))
            ((arccosh) (cp-arccosh z))
            ((arctanh) (cp-arctanh z))
            ((arccoth) (cp-arccoth z))
            (else (ada-internal-error
                   "unknown complex elementary function")))))
    (make-complex-value ctype (car result) (cdr result))))

(define (execute-complex-math-builtin proc args env)
  (let* ((data (builtin-data proc))
         (op (cadr data))
         (default-complex-type (caddr data))
         (entries (evaluate-raw-args args env)))
    (case op
      ((**)
       (let* ((left (math-param entries 'left 0 #f))
              (right (math-param entries 'right 1 #f))
              (ctype (complex-result-type left right))
              (ctype (or ctype default-complex-type))
              (lp (complex-pair left))
              (rp (complex-pair right))
              (z (cp-pow lp rp)))
         (make-complex-value ctype (car z) (cdr z))))
      (else
       (complex-math-value op (math-param entries 'x 0 #f)
                           default-complex-type)))))

(define (install-complex-elementary-functions-package!
         name frame env complex-type imaginary-type real-type)
  (let ((stem (symbol->string name)))
    (define-type! 'complex_type complex-type (list frame))
    (for-each
     (lambda (op)
       (define-proc!
        op
        (builtin (string-append "complex_math." stem "."
                                (symbol->string op))
                 (lambda (args) #f)
                 (list 'complex-math op complex-type
                       imaginary-type real-type))
        (list frame)))
     '(sqrt log exp ** sin cos tan cot arcsin arccos arctan arccot
       sinh cosh tanh coth arcsinh arccosh arctanh arccoth))
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (install-predefined-complex-packages! env)
  (let* ((frame (make-frame))
         (info (install-complex-types-package!
                'ada.numerics.complex_types frame env
                (lookup-type 'float env)))
         (complex-type (car info))
         (imaginary-type (cadr info))
         (real-type (caddr info))
         (ef-frame (make-frame)))
    (register-package-frame! 'complex_types frame)
    (mirror-package! 'complex_types frame env)
    (install-complex-elementary-functions-package!
     'ada.numerics.complex_elementary_functions
     ef-frame env complex-type imaginary-type real-type)
    (register-package-frame! 'complex_elementary_functions ef-frame)
    (mirror-package! 'complex_elementary_functions ef-frame env)))

(define (actual-package-name actuals env)
  (let ((actual (if (pair? actuals) (car actuals) #f)))
    (cond
      ((not actual) #f)
      ((eq? (car actual) 'type-ref) (cadr actual))
      ((eq? (car actual) 'generic-actual)
       (let ((expr (caddr actual)))
         (cond ((and (pair? expr) (eq? (car expr) 'name)) (cadr expr))
               ((and (pair? expr) (eq? (car expr) 'select))
                (dotted-name expr))
               (else #f))))
      (else #f))))

(define (frame-lookup-type frame name)
  (let ((entry (assq name (frame-slot frame 1))))
    (and entry (cdr entry))))

(define (install-generic-complex-elementary-package!
         name frame env package-name)
  (let* ((resolved (or (expand-package-alias package-name) package-name))
         (source-frame (find-package-frame resolved))
         (complex-type (and source-frame
                            (frame-lookup-type source-frame 'complex)))
         (imaginary-type (and source-frame
                              (frame-lookup-type source-frame 'imaginary))))
    (when (or (not complex-type) (not imaginary-type))
      (ada-internal-error
       "Generic_Complex_Elementary_Functions needs a Complex_Types instance"))
    (install-complex-elementary-functions-package!
     name frame env complex-type imaginary-type
     (complex-type-real-type complex-type))))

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
    (define-type! 'duration (make-scalar-type 'duration 'float 0.0 #f) env)
    (define-type! 'boolean (make-scalar-type 'boolean 'boolean #f #t) env)
    (define-type! 'character (make-scalar-type 'character 'character #f #f) env)
    (define-type! 'string (make-string-type 'string 1 #f) env)
    (let* ((finalization-frame (make-frame))
           (fenv (list finalization-frame)))
      (mark-tagged-type! 'controlled #f)
      (mark-tagged-type! 'limited_controlled #f)
      (define-type! 'controlled (make-record-type 'controlled '()) fenv)
      (define-type! 'limited_controlled
                    (make-record-type 'limited_controlled '()) fenv)
      (register-package-frame! 'ada.finalization finalization-frame)
      (mirror-package! 'ada.finalization finalization-frame env))
    (install-calendar-package! env)
    (install-tags-package! env)
    (install-exceptions-package! env)
    (install-strings-package! env)
    (install-unbounded-package! env)
    (install-editing-package! env)
    (install-text-io-package! env)
    (install-text-io-child-packages! env)
    (install-wide-strings-package! env)
    (install-wide-wide-package! env)
    (install-utf-encoding-package! env)
    (install-characters-handling! env)
    (install-numerics-package! env)
    (install-elementary-functions-package! env)
    (install-predefined-complex-packages! env)
    (install-float-random-package! env)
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
                   (lookup-proc 'ada.text_io.put_line env) env)
      (define-proc! 'put (lookup-proc 'ada.text_io.put env) env)
      (define-proc! 'new_line
                   (lookup-proc 'ada.text_io.new_line env) env))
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
    (set! *layout-error* (predefined-exception 'layout_error))
    (set! *data-error* (predefined-exception 'data_error))
    (define-object! 'ada.text_io.layout_error
                    (make-cell #f #f (predefined-exception 'layout_error))
                    env)
    env))

;; ---------------------------------------------------------------------------
;;; Type resolution
;; ---------------------------------------------------------------------------

(define *anonymous-type-counter* 0)
(define *derived-type-parents* '())
(define *generic-formal-type-names* '())
(define *tagged-type-parents* '())
(define *type-interfaces* '())
(define *interface-types* '())

(define (register-type-interfaces! name interfaces)
  (set! *type-interfaces*
        (cons (cons name interfaces) *type-interfaces*)))

(define (interfaces-of name)
  (let ((entry (assq name *type-interfaces*)))
    (and entry (cdr entry))))

(define (record-is-covered? type base-name)
  (let ((interfaces (interfaces-of (type-name type))))
    (or (record-descendant-of? type base-name)
        (and interfaces (memq base-name interfaces)))))
(define *constrained-record-types* '())
(define *type-default-values* '())
(define *modular-types* '())
(define *type-qualified-names* '())
(define *record-type-envs* '())
(define *record-specialized-from* '())
(define *tag-registry* '())
(define *ada-tag-error* #f)
(define *string-lower-bounds* (make-hash-table eq? hash-by-identity))
(define *string-upper-bounds* (make-hash-table eq? hash-by-identity))
(define *translation-error* #f)
(define *picture-error* #f)
(define *layout-error* #f)
(define *data-error* #f)
(define *strings-length-error* #f)
(define *strings-index-error* #f)
(define *strings-pattern-error* #f)
(define *encoding-error* #f)

(define (raise-encoding-error! message)
  (raise (list 'ada-exception *encoding-error* message)))
(define *text-files* '())
(define *current-output-file* #f)
(define *current-error-file* #f)
(define *current-input-file* #f)
(define *standard-input-buffer* "")
(define *standard-input-offset* 0)
(define *standard-input-pending-newline* #f)
(define *statement-call* #f)
(define *user-operator-defined?* #f)

(define (make-text-file) (vector 'text-file #f 0 #f 0 "" 'file "" 0 0 0 1 1 1))
(define (text-file? v)
  (and (vector? v) (eq? (vector-ref v 0) 'text-file)))
(define (text-file-name v) (vector-ref v 1))
(define (text-file-mode v) (vector-ref v 2))
(define (text-file-open? v) (vector-ref v 3))
(define (text-file-position v) (vector-ref v 4))
(define (text-file-buffer v) (vector-ref v 5))
(define (text-file-kind v)
  (if (>= (vector-length v) 7) (vector-ref v 6) 'file))
(define (text-file-set-kind! v kind) (vector-set! v 6 kind))
(define (text-file-input-text v)
  (if (>= (vector-length v) 9) (vector-ref v 7) ""))
(define (text-file-input-offset v)
  (if (>= (vector-length v) 9) (vector-ref v 8) 0))
(define (text-file-set-input-text! v text) (vector-set! v 7 text))
(define (text-file-set-input-offset! v offset) (vector-set! v 8 offset))
(define (text-file-line-length v)
  (if (>= (vector-length v) 11) (vector-ref v 9) 0))
(define (text-file-page-length v)
  (if (>= (vector-length v) 11) (vector-ref v 10) 0))
(define (text-file-set-line-length! v n) (vector-set! v 9 n))
(define (text-file-set-page-length! v n) (vector-set! v 10 n))
(define (text-file-page v)
  (if (>= (vector-length v) 14) (vector-ref v 11) 1))
(define (text-file-line v)
  (if (>= (vector-length v) 14) (vector-ref v 12) 1))
(define (text-file-col v)
  (if (>= (vector-length v) 14) (vector-ref v 13) 1))
(define (text-file-set-page! v n) (vector-set! v 11 n))
(define (text-file-set-line! v n) (vector-set! v 12 n))
(define (text-file-set-col! v n) (vector-set! v 13 n))
(define (text-file-set-name! v name) (vector-set! v 1 name))
(define (text-file-set-mode! v mode) (vector-set! v 2 mode))
(define (text-file-set-open! v flag) (vector-set! v 3 flag))
(define (text-file-set-position! v pos) (vector-set! v 4 pos))
(define (text-file-set-buffer! v text) (vector-set! v 5 text))
(define (text-file-lines name)
  (let ((entry (assoc name *text-files*)))
    (and entry (cdr entry))))
(define (text-file-set-lines! name lines)
  (let ((entry (assoc name *text-files*)))
    (if entry
        (set-cdr! entry lines)
        (set! *text-files* (cons (cons name lines) *text-files*)))))
(define (text-file-put! file text)
  (case (text-file-kind file)
    ((standard-output) (display text) #f)
    ((standard-error) (display text (current-error-port)) #f)
    (else
     (let ((limit (text-file-line-length file)))
       (let loop ((i 0))
         (when (< i (string-length text))
           (when (and (> limit 0)
                      (> (text-file-col file) limit))
             (text-file-new-line! file))
           (text-file-set-buffer!
            file
            (string-append (text-file-buffer file)
                           (string (string-ref text i))))
           (text-file-set-col! file (+ (text-file-col file) 1))
           (loop (+ i 1))))))))
(define (text-file-new-line! file)
  (case (text-file-kind file)
    ((standard-output) (newline) #f)
    ((standard-error) (newline (current-error-port)) #f)
    (else
     (let* ((name (text-file-name file))
            (lines (or (text-file-lines name) '())))
       (text-file-set-lines! name
                             (append lines (list (text-file-buffer file))))
       (text-file-set-buffer! file "")
       (text-file-set-line! file (+ (text-file-line file) 1))
       (text-file-set-col! file 1)))))

(define (host-file-lines name)
  (if (not (file-exists? name))
      '()
      (let* ((port (open-input-file name))
             (text
              (let loop ((chars '()))
                (let ((ch (read-char port)))
                  (if (eof-object? ch)
                      (begin (close-input-port port)
                             (list->string (reverse chars)))
                      (loop (cons ch chars))))))
             (n (string-length text)))
        (let loop ((i 0) (start 0) (acc '()))
          (cond
            ((>= i n)
             (reverse
              (if (< start n)
                  (cons (substring text start n) acc)
                  acc)))
            ((char=? (string-ref text i) #\newline)
             (let* ((line (substring text start i))
                    (line (if (and (> (string-length line) 0)
                                   (char=?
                                    (string-ref line
                                                (- (string-length line) 1))
                                    #\return))
                              (substring line 0 (- (string-length line) 1))
                              line)))
               (loop (+ i 1) (+ i 1) (cons line acc))))
            (else (loop (+ i 1) start acc)))))))

(define (host-write-text-file name lines buffer)
  (call-with-output-file
   name
   (lambda (port)
     (for-each (lambda (line)
                 (display line port)
                 (newline port))
               lines)
     (when (> (string-length buffer) 0)
       (display buffer port)))))

(define (text-file-flush! file)
  (when (and (text-file-open? file)
             (eq? (text-file-kind file) 'file)
             (text-file-name file)
             (not (= (text-file-mode file) 0)))
    (host-write-text-file
     (text-file-name file)
     (or (text-file-lines (text-file-name file)) '())
     (text-file-buffer file))))

(define (text-io-output-text! file text)
  (let ((target (or file *current-output-file*)))
    (if target
        (text-file-put! target text)
        (display text))))

(define (text-io-output-newline! file)
  (let ((target (or file *current-output-file*)))
    (if target
        (text-file-new-line! target)
        (newline))))

(define (text-io-new-line-args args)
  (let* ((explicit (and (pair? args) (text-file? (car args)) (car args)))
         (rest (if explicit (cdr args) args))
         (spacing (if (and (pair? rest) (number? (car rest)))
                      (car rest) 1)))
    (let loop ((i 0))
      (when (< i spacing)
        (text-io-output-newline! explicit)
        (loop (+ i 1))))
    #f))

(define (join-lines lines)
  (let ((port (open-output-string)))
    (let loop ((ls lines))
      (cond ((null? ls) (get-output-string port))
            ((null? (cdr ls)) (write-string (car ls) port))
            (else (write-string (car ls) port)
                  (write-string "\n" port)
                  (loop (cdr ls)))))
    (get-output-string port)))

(define (count-newlines text end)
  (let loop ((i 0) (n 0))
    (if (>= i end)
        n
        (loop (+ i 1)
              (if (char=? (string-ref text i) #\newline)
                  (+ n 1) n)))))

(define (text-file-sync-position! file)
  (text-file-set-position!
   file
   (count-newlines (text-file-input-text file)
                   (text-file-input-offset file))))

(define (input-offset-for-line lines position)
  (let loop ((ls lines) (i 0) (offset 0))
    (cond
      ((>= i position) offset)
      ((null? ls) offset)
      ((null? (cdr ls))
       (if (> position i)
           (+ offset (string-length (car ls)))
           offset))
      (else
       (loop (cdr ls)
             (+ i 1)
             (+ offset (string-length (car ls)) 1))))))

(define (text-file-input-char file)
  (cond
    ((eq? (text-file-kind file) 'standard-input)
     (let loop ()
       (cond
         ((< *standard-input-offset*
             (string-length *standard-input-buffer*))
          (let ((ch (string-ref *standard-input-buffer*
                                *standard-input-offset*)))
            (set! *standard-input-offset* (+ *standard-input-offset* 1))
            ch))
         (else
          (let ((line (read-line (current-input-port))))
            (if (eof-object? line)
                #f
                (begin
                  (set! *standard-input-buffer*
                        (string-append line "\n"))
                  (set! *standard-input-offset* 0)
                  (loop))))))))
    (else
     (let* ((text (text-file-input-text file))
            (offset (text-file-input-offset file)))
       (if (< offset (string-length text))
           (begin
             (text-file-set-input-offset! file (+ offset 1))
             (string-ref text offset))
           #f)))))

(define (text-file-unread-char file)
  (if (eq? (text-file-kind file) 'standard-input)
      (when (> *standard-input-offset* 0)
        (set! *standard-input-offset* (- *standard-input-offset* 1)))
      (let ((offset (text-file-input-offset file)))
        (when (> offset 0)
          (text-file-set-input-offset! file (- offset 1))))))

(define (text-file-read-token file)
  (let loop ((started #f) (chars '()))
    (let ((ch (text-file-input-char file)))
      (cond
        ((not ch)
         (if started
             (begin (text-file-sync-position! file)
                    (list->string (reverse chars)))
             #f))
        ((char-whitespace? ch)
         (if started
             (begin (text-file-unread-char file)
                    (text-file-sync-position! file)
                    (list->string (reverse chars)))
             (loop #f chars)))
        (else (loop #t (cons ch chars)))))))

(define (ada-parse-number token)
  (if (not (string? token))
      #f
      (let* ((len (string-length token))
             (negative? (and (> len 0)
                             (char=? (string-ref token 0) #\-)))
             (positive? (and (> len 0)
                             (char=? (string-ref token 0) #\+)))
             (start (if (or negative? positive?) 1 0))
             (body (substring token start len))
             (hash (let loop ((i 0))
                     (cond ((>= i (string-length body)) #f)
                           ((char=? (string-ref body i) #\#) i)
                           (else (loop (+ i 1)))))))
        (if hash
            (let* ((base (string->number (substring body 0 hash)))
                   (rest (substring body (+ hash 1) (string-length body)))
                   (end (let loop ((i 0))
                          (cond ((>= i (string-length rest)) i)
                                ((char=? (string-ref rest i) #\#) i)
                                (else (loop (+ i 1))))))
                   (digits (substring rest 0 end))
                   (value (and base (string->number digits base))))
              (if (and value negative?) (- value)
                  (if negative? #f value)))
            (let ((value (string->number token)))
              (if value value #f))))))

(define (text-input-number file)
  (let ((token (text-file-read-token
                (or file *current-input-file*))))
    (if token
        (let ((value (ada-parse-number token)))
          (if value
              value
              (raise (list 'ada-exception *data-error*
                           "invalid numeric input"))))
        #f)))

(define (install-text-io-package! env)
  (let* ((frame (make-frame))
         (file-type (list 'file-type 'ada.text_io.file_type))
         (count-type (make-scalar-type 'count 'integer 0 max-integer))
         (mode-type (make-enum-type 'file_mode
                                    '(in_file out_file append_file))))
    (define-type! 'file_type file-type (list frame))
    (define-type! 'count count-type (list frame))
    (define-type! 'positive_count
                 (make-scalar-type 'positive_count 'integer 1 max-integer)
                 (list frame))
    (define-type! 'file_mode mode-type (list frame))
    (define-object! 'in_file
                    (make-cell mode-type #f (make-enum-value mode-type 0))
                    (list frame))
    (define-object! 'out_file
                    (make-cell mode-type #f (make-enum-value mode-type 1))
                    (list frame))
    (define-object! 'append_file
                    (make-cell mode-type #f (make-enum-value mode-type 2))
                    (list frame))
    (let ((stdin (make-text-file))
          (stdout (make-text-file))
          (stderr (make-text-file)))
      (text-file-set-kind! stdin 'standard-input)
      (text-file-set-open! stdin #t)
      (text-file-set-mode! stdin 0)
      (text-file-set-kind! stdout 'standard-output)
      (text-file-set-open! stdout #t)
      (text-file-set-mode! stdout 1)
      (text-file-set-kind! stderr 'standard-error)
      (text-file-set-open! stderr #t)
      (text-file-set-mode! stderr 1)
      (define-object! 'standard_input (make-cell file-type #f stdin)
                      (list frame))
      (define-object! 'standard_output (make-cell file-type #f stdout)
                      (list frame))
      (define-object! 'standard_error (make-cell file-type #f stderr)
                      (list frame))
      (set! *current-output-file* stdout)
      (set! *current-error-file* stderr)
      (set! *current-input-file* stdin)
      (define-proc!
       'set_input
       (builtin "ada.text_io.set_input"
                (lambda (args)
                  (set! *current-input-file* (car args))
                  #f))
       (list frame))
      (define-proc!
       'current_input
       (builtin "ada.text_io.current_input"
                (lambda (args) *current-input-file*))
       (list frame))
      (define-proc!
       'set_output
       (builtin "ada.text_io.set_output"
                (lambda (args)
                  (set! *current-output-file* (car args))
                  #f))
       (list frame))
      (define-proc!
       'set_error
       (builtin "ada.text_io.set_error"
                (lambda (args)
                  (set! *current-error-file* (car args))
                  #f))
       (list frame))
      (define-proc!
       'current_output
       (builtin "ada.text_io.current_output"
                (lambda (args) *current-output-file*))
       (list frame))
      (define-proc!
       'current_error
       (builtin "ada.text_io.current_error"
                (lambda (args) *current-error-file*))
       (list frame)))
    (let ((use-error (make-exception-object 'ada.text_io.use_error))
          (name-error (make-exception-object 'ada.text_io.name_error)))
      (define-object! 'use_error (make-cell #f #f use-error) (list frame))
      (define-object! 'name_error (make-cell #f #f name-error) (list frame)))
    (define-proc!
     'create
     (builtin "ada.text_io.create"
              (lambda (args)
                (let* ((file (car args))
                       (mode (cadr args))
                       (name-value (if (>= (length args) 3)
                                       (caddr args) "tr7_text_io.tmp"))
                       (name (if (string? name-value)
                                 name-value
                                 "tr7_text_io.tmp")))
                  (host-write-text-file name '() "")
                  (text-file-set-name! file name)
                  (text-file-set-mode! file
                                       (enum-value-index mode))
                  (text-file-set-open! file #t)
                  (text-file-set-position! file 0)
                  (text-file-set-buffer! file "")
                  (text-file-set-lines! name '())
                  (text-file-set-line-length! file 0)
                  (text-file-set-page-length! file 0)
                  (text-file-set-page! file 1)
                  (text-file-set-line! file 1)
                  (text-file-set-col! file 1)
                  (text-file-set-input-text! file "")
                  (text-file-set-input-offset! file 0)
                  #f)))
     (list frame))
    (define-proc!
     'open
     (builtin "ada.text_io.open"
              (lambda (args)
                (let* ((file (car args))
                       (mode (cadr args))
                       (name (caddr args))
                       (mode-index (enum-value-index mode)))
                  (if (not (file-exists? name))
                      (raise (list 'ada-exception
                                   (location-get
                                    (lookup-object 'name_error (list frame)))
                                   "Open: file does not exist")))
                  (let ((lines (if (= mode-index 0)
                                   (host-file-lines name)
                                   (if (= mode-index 2)
                                       (host-file-lines name)
                                       '()))))
                    (when (= mode-index 1)
                      (host-write-text-file name '() ""))
                    (text-file-set-name! file name)
                    (text-file-set-mode! file mode-index)
                    (text-file-set-open! file #t)
                    (text-file-set-position!
                     file (if (= mode-index 0) 0 (length lines)))
                    (text-file-set-buffer! file "")
                    (text-file-set-lines! name lines)
                    (text-file-set-line-length! file 0)
                    (text-file-set-page-length! file 0)
                  (text-file-set-page! file 1)
                  (text-file-set-line! file 1)
                  (text-file-set-col! file 1)
                    (text-file-set-input-text!
                     file (if (= mode-index 0) (join-lines lines) ""))
                    (text-file-set-input-offset! file 0)
                    #f))))
     (list frame))
    (define-proc!
     'close
     (builtin "ada.text_io.close"
              (lambda (args)
                (let ((file (car args)))
                  (text-file-flush! file)
                  (text-file-set-open! file #f)
                  #f)))
     (list frame))
    (define-proc!
     'delete
     (builtin "ada.text_io.delete"
              (lambda (args)
                (let ((file (car args)))
                  (when (text-file-name file)
                    (when (file-exists? (text-file-name file))
                      (delete-file (text-file-name file)))
                    (set! *text-files*
                          (let loop ((fs *text-files*))
                            (cond ((null? fs) '())
                                  ((equal? (car (car fs))
                                           (text-file-name file))
                                   (cdr fs))
                                  (else (cons (car fs) (loop (cdr fs))))))))
                  (text-file-set-open! file #f)
                  #f)))
     (list frame))
    (define-proc!
     'is_open
     (builtin "ada.text_io.is_open"
              (lambda (args) (text-file-open? (car args))))
     (list frame))
    (define-proc!
     'put
     (builtin "ada.text_io.put"
              (lambda (args)
                (if (null? args)
                    (ada-internal-error "Put needs one argument")
                    (let* ((explicit (and (pair? args)
                                          (text-file? (car args))
                                          (car args)))
                           (file (or explicit *current-output-file*))
                           (item (if explicit (cadr args) (car args)))
                           (text (value->string-for-output item)))
                      (if file
                          (begin (text-file-put! file text) #f)
                          (begin (display text) #f))))))
     (list frame))
    (define-proc!
     'put_line
     (builtin "ada.text_io.put_line"
              (lambda (args)
                (let* ((explicit (and (pair? args)
                                      (text-file? (car args))
                                      (car args)))
                       (file (or explicit *current-output-file*))
                       (rest (if explicit (cdr args) args))
                       (spacing (if (and (pair? rest)
                                         (>= (length rest) 2))
                                    (cadr rest) 1)))
                  (when (and file (pair? rest))
                    (text-file-put!
                     file (value->string-for-output (car rest))))
                  (let loop ((i 0))
                    (when (< i spacing)
                      (if file
                          (text-file-new-line! file)
                          (newline))
                      (loop (+ i 1))))
                  #f)))
     (list frame))
    (define-proc!
     'new_line
     (builtin "ada.text_io.new_line"
              (lambda (args)
                (let* ((explicit (and (pair? args)
                                      (text-file? (car args))
                                      (car args)))
                       (file (or explicit *current-output-file*))
                       (rest (if explicit (cdr args) args))
                       (spacing (if (and (pair? rest)
                                         (number? (car rest)))
                                    (car rest) 1)))
                  (let loop ((i 0))
                    (when (< i spacing)
                      (if file
                          (text-file-new-line! file)
                          (newline))
                      (loop (+ i 1))))
                  #f)))
     (list frame))
    (define-proc!
     'skip_line
     (builtin "ada.text_io.skip_line"
              (lambda (args)
                (let* ((file (car args))
                       (count (if (and (>= (length args) 2)
                                       (number? (cadr args)))
                                  (cadr args) 1)))
                  (let loop ((remaining count))
                    (when (> remaining 0)
                      (let skip ()
                        (let ((ch (text-file-input-char file)))
                          (cond
                            ((not ch) #f)
                            ((char=? ch #\newline)
                             (text-file-sync-position! file)
                             #f)
                            (else (skip)))))
                      (loop (- remaining 1))))
                  #f)))
     (list frame))
    (define-proc!
     'get
     (builtin "ada.text_io.get"
              (lambda (args)
                (let* ((explicit (and (pair? args)
                                      (text-file? (car args))
                                      (car args)))
                       (file (or explicit *current-input-file*))
                       (target (if explicit (cadr args) (car args))))
                  (if (string? target)
                      (let loop ((i 0))
                        (when (< i (string-length target))
                          (let ((ch (text-file-input-char file)))
                            (if ch
                                (begin
                                  (string-set! target i ch)
                                  (loop (+ i 1)))
                                (raise
                                 (list 'ada-exception
                                       (predefined-exception 'end_error)
                                       "Get: end of file"))))))
                      #f)
                  (text-file-sync-position! file)
                  #f)))
     (list frame))
    (define-proc!
     'get_line
     (builtin "ada.text_io.get_line"
              (lambda (args) #f))
     (list frame))
    (define-proc!
     'end_of_file
     (builtin "ada.text_io.end_of_file"
              (lambda (args)
                (let ((file (if (pair? args) (car args)
                                *current-input-file*)))
                  (if (and (text-file? file)
                           (eq? (text-file-kind file) 'file))
                      (let ((lines (or (text-file-lines
                                        (text-file-name file))
                                       '()))
                            (text (text-file-input-text file)))
                        (or (>= (text-file-position file) (length lines))
                            (and (> (string-length text) 0)
                                 (>= (text-file-input-offset file)
                                     (string-length text)))))
                      #f))))
     (list frame))
    (define-proc!
     'line_length
     (builtin "ada.text_io.line_length"
              (lambda (args) (text-file-line-length (car args))))
     (list frame))
    (define-proc!
     'page_length
     (builtin "ada.text_io.page_length"
              (lambda (args) (text-file-page-length (car args))))
     (list frame))
    (define-proc!
     'set_line_length
     (builtin "ada.text_io.set_line_length"
              (lambda (args)
                (text-file-set-line-length! (car args) (cadr args))
                #f))
     (list frame))
    (define-proc!
     'set_page_length
     (builtin "ada.text_io.set_page_length"
              (lambda (args)
                (text-file-set-page-length! (car args) (cadr args))
                #f))
     (list frame))
    (define-proc!
     'page
     (builtin "ada.text_io.page"
              (lambda (args) (text-file-page (car args))))
     (list frame))
    (define-proc!
     'line
     (builtin "ada.text_io.line"
              (lambda (args) (text-file-line (car args))))
     (list frame))
    (define-proc!
     'col
     (builtin "ada.text_io.col"
              (lambda (args) (text-file-col (car args))))
     (list frame))
    (define-proc!
     'set_line
     (builtin "ada.text_io.set_line"
              (lambda (args)
                (let ((file (car args))
                      (to (cadr args)))
                  (let loop ()
                    (when (< (text-file-line file) to)
                      (text-file-new-line! file)
                      (loop)))
                  (text-file-set-line! file to)
                  #f)))
     (list frame))
    (define-proc!
     'set_col
     (builtin "ada.text_io.set_col"
              (lambda (args)
                (let* ((file (car args))
                       (to (cadr args))
                       (col (text-file-col file)))
                  (when (< col to)
                    (text-file-set-buffer!
                     file
                     (string-append (text-file-buffer file)
                                    (make-string (- to col) #\space))))
                  (text-file-set-col! file to)
                  #f)))
     (list frame))
    (define-proc!
     'new_page
     (builtin "ada.text_io.new_page"
              (lambda (args)
                (let ((file (car args)))
                  (when (eq? (text-file-kind file) 'file)
                    (when (> (string-length (text-file-buffer file)) 0)
                      (text-file-new-line! file))
                    (let* ((name (text-file-name file))
                           (lines (or (text-file-lines name) '())))
                      (text-file-set-lines!
                       name (append lines (list (string (integer->char 12))))))
                    (text-file-set-page! file (+ (text-file-page file) 1))
                    (text-file-set-line! file 1)
                    (text-file-set-col! file 1)
                    (text-file-set-buffer! file ""))
                  #f)))
     (list frame))
    (define-proc!
     'skip_page
     (builtin "ada.text_io.skip_page"
              (lambda (args)
                (let* ((file (car args))
                       (name (text-file-name file))
                       (lines (or (text-file-lines name) '()))
                       (len (length lines)))
                  (if (eq? (text-file-kind file) 'file)
                      (let loop ((i (text-file-position file)))
                        (cond
                          ((>= i len)
                           (text-file-set-position! file len))
                          ((let ((line (list-ref lines i)))
                             (let scan ((j 0))
                               (cond ((>= j (string-length line)) #f)
                                     ((char=? (string-ref line j)
                                              (integer->char 12)) #t)
                                     (else (scan (+ j 1))))))
                           (text-file-set-position! file (+ i 1)))
                          (else (loop (+ i 1)))))
                      #f)
                  #f)))
     (list frame))
    (define-proc!
     'end_of_page
     (builtin "ada.text_io.end_of_page"
              (lambda (args)
                (let* ((file (car args))
                       (lines (or (text-file-lines
                                   (text-file-name file))
                                  '()))
                       (pos (text-file-position file)))
                  (or (>= pos (length lines))
                      (let ((line (list-ref lines pos)))
                        (let scan ((j 0))
                          (cond ((>= j (string-length line)) #f)
                                ((char=? (string-ref line j)
                                         (integer->char 12)) #t)
                                (else (scan (+ j 1))))))))))
     (list frame))
    (define-proc!
     '=
     (builtin "ada.text_io.="
              (lambda (args)
                (if (value-equal? (car args) (cadr args)) #t #f)))
     (list frame))
    (define-proc!
     '/=
     (builtin "ada.text_io./="
              (lambda (args)
                (if (value-equal? (car args) (cadr args)) #f #t)))
     (list frame))
    (define-proc!
     'reset
     (builtin "ada.text_io.reset"
              (lambda (args)
                (let* ((file (car args))
                       (mode (if (>= (length args) 2) (cadr args) #f))
                       (mode-index (if mode (enum-value-index mode)
                                       (text-file-mode file)))
                       (name (text-file-name file)))
                  (when (and (text-file-open? file)
                             (not (= (text-file-mode file) 0)))
                    (text-file-flush! file))
                  (let ((lines
                         (cond ((= mode-index 0)
                                (host-file-lines name))
                               ((= mode-index 1) '())
                               (else
                                (host-file-lines name)))))
                    (when (= mode-index 1)
                      (host-write-text-file name '() ""))
                    (text-file-set-mode! file mode-index)
                    (text-file-set-open! file #t)
                    (text-file-set-position!
                     file (if (= mode-index 0) 0 (length lines)))
                    (text-file-set-buffer! file "")
                    (text-file-set-lines! name lines)
                    (text-file-set-line-length! file 0)
                    (text-file-set-page-length! file 0)
                  (text-file-set-page! file 1)
                  (text-file-set-line! file 1)
                  (text-file-set-col! file 1)
                    (text-file-set-input-text! file (join-lines lines))
                    (text-file-set-input-offset! file 0)
                    #f))))
     (list frame))
    (register-package-frame! 'ada.text_io frame)
    (register-package-frame! 'text_io frame)
    (mirror-package! 'ada.text_io frame env)
    (mirror-package! 'text_io frame env)))

(define (install-text-io-child-packages! env)
  (let* ((integer-type (lookup-type 'integer env))
         (float-type (lookup-type 'float env)))
    (let ((frame (make-frame)))
      (define-object! 'default_width
                      (make-cell integer-type #f 11) (list frame))
      (define-proc!
       'put
       (builtin "ada.integer_text_io.put"
                (lambda (args)
                  (let* ((file (and (pair? args) (text-file? (car args))
                                    (car args)))
                         (rest (if file (cdr args) args))
                         (item (car rest))
                         (width (if (>= (length rest) 2)
                                    (cadr rest) 11))
                         (base (if (>= (length rest) 3)
                                   (caddr rest) 10))
                         (text (number->string (if (exact-integer-value? item)
                                                   item
                                                   (round item))
                                               base))
                         (text (if (>= (string-length text) width)
                                   text
                                   (string-append
                                    (make-string
                                     (- width (string-length text)) #\space)
                                    text))))
                    (text-io-output-text! file text)
                    #f)))
       (list frame))
      (define-proc!
       'new_line
       (builtin "ada.integer_text_io.new_line"
                (lambda (args) (text-io-new-line-args args)))
       (list frame))
      (define-proc!
       'get
       (builtin "ada.integer_text_io.get"
                (lambda (args) #f))
       (list frame))
      (register-package-frame! 'ada.integer_text_io frame)
      (mirror-package! 'ada.integer_text_io frame env))
    (let ((frame (make-frame)))
      (define-object! 'default_fore
                      (make-cell integer-type #f 2) (list frame))
      (define-object! 'default_aft
                      (make-cell integer-type #f 6) (list frame))
      (define-object! 'default_exp
                      (make-cell integer-type #f 3) (list frame))
      (define-proc!
       'put
       (builtin "ada.float_text_io.put"
                (lambda (args)
                  (let* ((file (and (pair? args) (text-file? (car args))
                                    (car args)))
                         (rest (if file (cdr args) args))
                         (text (value->string-for-output (car rest)))
                         (text (if (>= (string-length text) 12)
                                   text
                                   (string-append
                                    (make-string (- 12 (string-length text))
                                                 #\space)
                                    text))))
                    (text-io-output-text! file text)
                    #f)))
       (list frame))
      (define-proc!
       'new_line
       (builtin "ada.float_text_io.new_line"
                (lambda (args) (text-io-new-line-args args)))
       (list frame))
      (define-proc!
       'get
       (builtin "ada.float_text_io.get"
                (lambda (args) #f))
       (list frame))
      (register-package-frame! 'ada.float_text_io frame)
      (mirror-package! 'ada.float_text_io frame env))))

(define (positive-integer-digits n)
  (let loop ((value (exact (floor (abs n)))) (digits 1))
    (if (< value 10)
        digits
        (loop (quotient value 10) (+ digits 1)))))

(define (fixed-type-aft-default type)
  (or (and (scalar-type? type) (scalar-delta type)
           (decimal-aft (scalar-delta type)))
      0))

(define (fixed-type-fore-default type)
  (let* ((delta (and (scalar-type? type) (scalar-delta type)))
         (digits (and (scalar-type? type) (scalar-digits type)))
         (aft (fixed-type-aft-default type))
         (low (and (scalar-type? type) (scalar-low type)))
         (high (and (scalar-type? type) (scalar-high type))))
    (cond
      ((and (number? low) (number? high))
       (+ 1 (positive-integer-digits (max (abs low) (abs high)))))
      ((and digits (>= digits aft))
       (+ 1 (- digits aft)))
      (delta 2)
      (else 2))))

(define (pad-output-zero text width)
  (if (>= (string-length text) width)
      text
      (string-append (make-string (- width (string-length text)) #\0)
                     text)))

(define (scale-power10 value exponent)
  (if (>= exponent 0)
      (* value (expt 10 exponent))
      (/ value (expt 10 (- exponent)))))

(define (format-fixed-render value aft fore)
  (let* ((factor (expt 10 (max aft 0)))
         (scaled (exact (round (* (inexact value) factor))))
         (negative? (< scaled 0))
         (abs-scaled (abs scaled))
         (int-part (quotient abs-scaled factor))
         (frac-part (remainder abs-scaled factor))
         (frac-string (pad-output-zero (number->string frac-part)
                                       (max aft 0)))
         (before (string-append (if negative? "-" "")
                                (number->string int-part)))
         (padded-before (pad-output-left before fore)))
    (if (> aft 0)
        (string-append padded-before "." frac-string)
        (string-append padded-before "."))))

(define (scientific-parts value aft)
  (if (= value 0)
      (cons 0.0 0)
      (let* ((magnitude (abs (inexact value)))
             (exponent
              (let loop ((e 0) (m magnitude))
                (cond
                  ((>= m 10.0) (loop (+ e 1) (/ m 10.0)))
                  ((< m 1.0) (loop (- e 1) (* m 10.0)))
                  (else e))))
             (mantissa (/ (inexact value)
                          (scale-power10 1.0 exponent)))
             (factor (expt 10 (max aft 0)))
             (rounded (/ (round (* mantissa factor)) factor)))
        (cond
          ((>= (abs rounded) 10.0)
           (cons (/ rounded 10.0) (+ exponent 1)))
          ((and (not (= rounded 0.0)) (< (abs rounded) 1.0))
           (cons (* rounded 10.0) (- exponent 1)))
          (else (cons rounded exponent))))))

(define (format-scientific-render value aft fore exp-field)
  (let* ((parts (scientific-parts value aft))
         (mantissa (car parts))
         (exponent (cdr parts))
         (digits (max 1 (- exp-field 1)))
         (exp-digits (pad-output-zero
                      (number->string (abs exponent)) digits))
         (sign (if (< exponent 0) "-" "+")))
    (string-append
     (format-fixed-render mantissa aft fore)
     "E" sign exp-digits)))

(define (render-floating-image value fore aft exp)
  (if (> exp 0)
      (format-scientific-render value aft fore exp)
      (format-fixed-render value aft fore)))

(define (numeric-target-value location value)
  (let ((type (location-type location)))
    (if (and (pair? type)
             (eq? (type-tag type) 'scalar)
             (eq? (scalar-base type) 'float))
        (inexact value)
        (if (exact? value) value (round value)))))

(define (parse-numeric-string-token string)
  (let* ((len (string-length string))
         (start (let loop ((i 0))
                  (cond
                    ((>= i len) i)
                    ((char-whitespace? (string-ref string i))
                     (loop (+ i 1)))
                    (else i)))))
    (if (>= start len)
        (cons #f start)
        (let* ((end (let loop ((i start))
                      (cond
                        ((>= i len) i)
                        ((char-whitespace? (string-ref string i)) i)
                        (else (loop (+ i 1))))))
               (token (substring string start end))
               (value (ada-parse-number token)))
          (if value
              (cons value end)
              (raise (list 'ada-exception *data-error*
                           "invalid numeric input")))))))

(define (execute-numeric-get args env)
  (let* ((raw-first (and (pair? args)
                         (assoc-value-expr (car args))))
         (first-value (and raw-first (eval-expr raw-first env)))
         (explicit-file?
          (and first-value (text-file? first-value)))
         (explicit-source?
          (and first-value (string? first-value)))
         (item-expr
          (assoc-arg-expr args 'item
                          (cond (explicit-file? 1)
                                (explicit-source? 1)
                                (else 0))))
         (item-location (eval-lvalue item-expr env)))
    (cond
      (explicit-source?
       (let* ((last-expr (assoc-arg-expr args 'last 2))
              (parsed (parse-numeric-string-token first-value))
              (value (car parsed))
              (end-index (cdr parsed))
              (lower (string-lower-bound first-value)))
         (when value
           (location-set! item-location
                          (numeric-target-value item-location value)))
         (when last-expr
           (let ((last-location (eval-lvalue last-expr env)))
             (location-set!
              last-location
              (if value (+ lower (- end-index 1))
                  (- lower 1)))))
         #f))
      (else
       (let* ((file (if explicit-file? first-value
                        *current-input-file*))
              (value (text-input-number file)))
         (when value
           (location-set! item-location
                          (numeric-target-value item-location value)))
         #f)))))

(define (evaluate-raw-args args env)
  (let loop ((as args) (i 0) (acc '()))
    (if (null? as)
        (reverse acc)
        (let* ((assoc (car as))
               (key (if (eq? (car assoc) 'named)
                        (cadr assoc)
                        i))
               (value (eval-expr (assoc-value-expr assoc) env)))
          (loop (cdr as) (+ i 1) (cons (cons key value) acc))))))

(define (find-raw-entry entries key)
  (let loop ((es entries))
    (cond ((null? es) #f)
          ((and (pair? (caar es))
                (equal? (caar es) key))
           (car es))
          ((and (symbol? key) (eq? (caar es) key))
           (car es))
          ((and (number? key) (number? (caar es))
                (= (caar es) key))
           (car es))
          (else (loop (cdr es))))))

(define (numeric-param entries name position default)
  (let ((entry (or (find-raw-entry entries name)
                   (find-raw-entry entries position))))
    (if entry (cdr entry) default)))

(define (io-frame-default frame name fallback)
  (let ((object (lookup-object name (list frame))))
    (if object (location-get object) fallback)))

(define (write-put-target! target image)
  (if (string? target)
      (let ((length (string-length target)))
        (if (> (string-length image) length)
            (raise (list 'ada-exception *layout-error*
                         "Put target string is too short"))
            (let* ((padded (pad-output-left image length)))
              (let loop ((i 0))
                (when (< i length)
                  (string-set! target i (string-ref padded i))
                  (loop (+ i 1))))
              #f)))
      (begin (text-io-output-text! target image) #f)))

(define (execute-numeric-put proc args env)
  (let* ((data (builtin-data proc))
         (kind (cadr data))
         (type (caddr data))
         (frame (list-ref data 3))
         (entries (evaluate-raw-args args env))
         (named-to (find-raw-entry entries 'to))
         (named-file (find-raw-entry entries 'file))
         (pos0 (find-raw-entry entries 0))
         (to-entry (cond (named-to named-to)
                         ((and pos0 (string? (cdr pos0))) pos0)
                         (else #f)))
         (file-entry (cond (named-file named-file)
                           ((and pos0 (text-file? (cdr pos0))) pos0)
                           (else #f)))
         (item-position (if (or to-entry file-entry) 1 0))
         (item-entry (or (find-raw-entry entries 'item)
                         (find-raw-entry entries item-position)))
         (param-base (+ item-position 1)))
    (if (not item-entry)
        (ada-internal-error "numeric Put needs an item"))
    (let* ((item (cdr item-entry))
           (to-mode (and to-entry #t))
           (target (cond (to-entry (cdr to-entry))
                         (file-entry (cdr file-entry))
                         (else #f)))
           (image
            (case kind
              ((integer)
               (let* ((width (if to-mode
                                 (string-length (cdr to-entry))
                                 (numeric-param
                                  entries 'width param-base
                                  (io-frame-default frame 'default_width 11))))
                      (base (numeric-param
                             entries 'base (+ param-base 1)
                             (io-frame-default frame 'default_base 10)))
                      (text (ada-integer-base-image item base)))
                 (if to-mode (pad-output-left text width)
                     (pad-output-left text width))))
              ((enumeration)
               (let* ((width (numeric-param
                              entries 'width param-base
                              (io-frame-default frame 'default_width 0)))
                      (text (ada-image item type)))
                 (pad-output-left text width)))
              (else
               (let* ((fore
                       (numeric-param
                        entries 'fore param-base
                        (if to-mode 1
                            (io-frame-default frame 'default_fore 2))))
                      (aft
                       (numeric-param
                        entries 'aft (+ param-base 1)
                        (io-frame-default frame 'default_aft 6)))
                      (exp
                       (numeric-param
                        entries 'exp (+ param-base 2)
                        (io-frame-default frame 'default_exp 0))))
                 (render-floating-image item fore aft exp))))))
      (if to-mode
          (write-put-target! target image)
          (write-put-target! target image)))))

(define (install-numeric-io-package! suffix type frame env)
  (let* ((kind (case suffix
                 ((enumeration_io) 'enumeration)
                 ((integer_io) 'integer)
                 ((float_io) 'float)
                 ((fixed_io) 'fixed)
                 ((decimal_io) 'decimal)
                 (else (ada-internal-error
                        "unknown numeric IO instance"))))
         (integer-type (lookup-type 'integer env))
         (data (list 'io kind type frame)))
    (case kind
      ((enumeration)
       (define-object! 'default_width
                       (make-cell integer-type #t 0) (list frame)))
      ((integer)
       (define-object! 'default_width
                       (make-cell integer-type #t 11) (list frame))
       (define-object! 'default_base
                       (make-cell integer-type #t 10) (list frame)))
      ((float)
       (let ((digits (or (scalar-digits type) 6)))
         (define-object! 'default_fore
                         (make-cell integer-type #t 2) (list frame))
         (define-object! 'default_aft
                         (make-cell integer-type #t (max 0 (- digits 1)))
                         (list frame))
         (define-object! 'default_exp
                         (make-cell integer-type #t 3) (list frame))))
      (else
       (define-object! 'default_fore
                       (make-cell integer-type #t
                                  (fixed-type-fore-default type))
                       (list frame))
       (define-object! 'default_aft
                       (make-cell integer-type #t
                                  (fixed-type-aft-default type))
                       (list frame))
       (define-object! 'default_exp
                       (make-cell integer-type #t 0) (list frame))))
    (define-proc!
     'put
     (builtin (string-append (symbol->string suffix) ".put")
              (lambda (args) #f)
              data)
     (list frame))
    (when (memq kind '(integer float fixed decimal))
      (define-proc!
       'get
       (builtin (string-append (symbol->string suffix) ".get")
                (lambda (args) #f)
                data)
       (list frame)))
    (define-proc!
     'new_line
     (builtin "text_io_child.new_line"
              (lambda (args) (text-io-new-line-args args)))
     (list frame))))

(define (assoc-arg-expr args name position)
  (let ((named (let loop ((as args))
                 (cond ((null? as) #f)
                       ((and (eq? (caar as) 'named)
                             (eq? (cadr (car as)) name))
                        (assoc-value-expr (car as)))
                       (else (loop (cdr as)))))))
    (or named
        (if (and (< position (length args))
                 (eq? (car (list-ref args position)) 'pos))
            (assoc-value-expr (list-ref args position))
            #f))))

(define (execute-get-line args env)
  (let* ((explicit-file (assoc-arg-expr args 'file 0))
         (file (if explicit-file
                   (eval-expr explicit-file env)
                   *current-input-file*))
         (target-expr (assoc-arg-expr args 'item
                                      (if explicit-file 1 0)))
         (last-expr (assoc-arg-expr args 'last
                                    (if explicit-file 2 1)))
         (target (eval-expr target-expr env))
         (last-location (eval-lvalue last-expr env))
         (lines (or (text-file-lines (text-file-name file)) '()))
         (position (text-file-position file))
         (line (if (< position (length lines))
                   (list-ref lines position) ""))
         (base (string-lower-bound target))
         (available (max 0 (- (+ base (string-length target)) base)))
         (count (min available (string-length line))))
    (let loop ((i 0))
      (when (< i count)
        (string-set! target i (string-ref line i))
        (loop (+ i 1))))
    (let ((new-position (+ position 1)))
      (text-file-set-position! file new-position)
      (if (eq? (text-file-kind file) 'file)
          (text-file-set-input-offset!
           file (input-offset-for-line lines new-position))))
    (location-set!
     last-location (if (= count 0) (- base 1) (+ base count -1)))
    #f))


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
                                 (make-character-set-from-predicate
                                  set-type
                                  (lambda (ch)
                                    (let ((code (char->integer ch)))
                                      (or (< code 32) (= code 127))))))
                      (list constants-frame))
      (define-object! 'graphic_set
                      (make-cell set-type #f
                                 (make-character-set-from-predicate
                                  set-type
                                  (lambda (ch)
                                    (let ((code (char->integer ch)))
                                      (and (>= code 32) (not (= code 127)))))))
                      (list constants-frame))
      (for-each
       (lambda (entry)
         (define-object!
          (car entry)
          (make-cell set-type #f
                     (make-character-set-from-predicate set-type (cdr entry)))
          (list constants-frame)))
       (list
        (cons 'lower_set
              (lambda (ch)
                (let ((c (char->integer ch))) (and (>= c 97) (<= c 122)))))
        (cons 'upper_set
              (lambda (ch)
                (let ((c (char->integer ch))) (and (>= c 65) (<= c 90)))))
        (cons 'decimal_digit_set
              (lambda (ch)
                (let ((c (char->integer ch))) (and (>= c 48) (<= c 57)))))
        (cons 'letter_set
              (lambda (ch)
                (let ((c (char->integer ch)))
                  (or (and (>= c 65) (<= c 90))
                      (and (>= c 97) (<= c 122))))))
        (cons 'alphanumeric_set
              (lambda (ch)
                (let ((c (char->integer ch)))
                  (or (and (>= c 48) (<= c 57))
                      (and (>= c 65) (<= c 90))
                      (and (>= c 97) (<= c 122))))))
        (cons 'hexadecimal_digit_set
              (lambda (ch)
                (let ((c (char->integer ch)))
                  (or (and (>= c 48) (<= c 57))
                      (and (>= c 65) (<= c 70))
                      (and (>= c 97) (<= c 102))))))
        (cons 'special_set
              (lambda (ch)
                (let ((c (char->integer ch)))
                  (and (>= c 32)
                       (not (and (>= c 48) (<= c 57)))
                       (not (and (>= c 65) (<= c 90)))
                       (not (and (>= c 97) (<= c 122)))
                       (not (= c 127))))))
        (cons 'basic_set
              (lambda (ch)
                (let ((c (char->integer ch)))
                  (or (and (>= c 65) (<= c 90))
                      (and (>= c 97) (<= c 122))
                      (memv c '(198 208 222 223 230 240 254))))))
        (cons 'iso_646_set
              (lambda (ch) (<= (char->integer ch) 127)))))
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
                        (seen (make-vector (vector-length
                                            (array-value-elems
                                             (identity-character-mapping
                                              mapping-type)))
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
    (mirror-package! 'ada.characters.handling frame env)
    (mirror-package! 'handling frame env)
    (mirror-package! 'ada.characters characters-frame env)
    (mirror-package! 'ada.characters.latin_1 latin-frame env)
    (mirror-package! 'latin_1 latin-frame env)))

(define (install-wide-wide-package! env)
  (define-type! 'wide_wide_character
               (make-scalar-type 'wide_wide_character 'character
                                 (integer->char 0) (integer->char 65535))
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
         (set-dims (list (list 'wide_wide_character 0 65535)))
         (set-type (make-array-type-dims
                    'wide_wide_character_set 'wide_wide_character 0 65535
                    boolean-type 'wide_wide_character_set set-dims))
         (mapping-type (make-array-type-dims
                        'wide_wide_character_mapping 'wide_wide_character
                        0 65535 character-type
                        'wide_wide_character_mapping set-dims)))
    (define-type! 'wide_wide_character_sequence sequence-type (list wm-frame))
    (define-type! 'wide_wide_character_set set-type (list wm-frame))
    (define-type! 'wide_wide_character_mapping mapping-type (list wm-frame))
    (define-type! 'wide_wide_character_mapping_function
                 (make-access-type 'wide_wide_character_mapping_function #f)
                 (list wm-frame))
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
                               (vector-length
                                (array-value-elems
                                 (identity-character-mapping mapping-type)))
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

(define (make-character-set-from-predicate set-type predicate)
  (let* ((dims (array-type-dims set-type))
         (elems (make-vector (character-set-size dims) #f)))
    (let loop ((i 0))
      (when (< i (vector-length elems))
        (when (predicate (integer->char i))
          (vector-set! elems i #t))
        (loop (+ i 1))))
    (make-array-value-dims set-type dims elems)))

(define (character-set-size dims)
  (+ (- (discrete-position (caddr (car dims)))
        (discrete-position (cadr (car dims)))) 1))

(define (character-set-value? value)
  (and (array-value? value)
       (let ((dims (array-value-dims value)))
         (and (= (length dims) 1)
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
    (cond
      ((char? value) (character-set-add! set value))
      ((string? value)
       (let loop ((i 0))
         (when (< i (string-length value))
           (character-set-add! set (string-ref value i))
           (loop (+ i 1)))))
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

(define (identity-character-mapping type)
  (let* ((dims (array-type-dims type))
         (size (character-set-size dims))
         (elems (make-vector size #\nul)))
    (let loop ((i 0))
      (when (< i size)
        (vector-set! elems i (integer->char i))
        (loop (+ i 1))))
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

(define (invoke-function-value proc value)
  (cond
    ((builtin? proc) ((builtin-function proc) (list value)))
    ((procedure-value? proc)
     (call-closure proc (list (list 'pos value)) '()))
    (else
     (ada-internal-error "mapping function value is not callable"))))

(define (string-translate-by text mapping)
  (cond
    ((or (character-mapping-value? mapping)
         (and (array-value? mapping)
              (>= (vector-length (array-value-elems mapping)) 256)))
     (string-translate-value text mapping))
    ((access-value? mapping)
     (let ((proc (dereference-access mapping)))
       (list->string
        (map (lambda (ch) (invoke-function-value proc ch))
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
                          (unbounded-text value))
                         ((exact-integer-value? value)
                          (make-string value #\space))
                         (else value))))))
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
                (if (value-equal? (car args) (cadr args)) #t #f)))
     (list frame))
    (define-proc!
     '/=
     (builtin "ada.strings.unbounded./="
              (lambda (args)
                (if (value-equal? (car args) (cadr args)) #f #t)))
     (list frame))
    (define-proc!
     '<
     (builtin "ada.strings.unbounded.<"
              (lambda (args)
                (compare-values (car args) (cadr args) <)))
     (list frame))
    (define-proc!
     '<=
     (builtin "ada.strings.unbounded.<="
              (lambda (args)
                (compare-values (car args) (cadr args) <=)))
     (list frame))
    (define-proc!
     '>
     (builtin "ada.strings.unbounded.>"
              (lambda (args)
                (compare-values (car args) (cadr args) >)))
     (list frame))
    (define-proc!
     '>=
     (builtin "ada.strings.unbounded.>="
              (lambda (args)
                (compare-values (car args) (cadr args) >=)))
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
    (register-package-frame! 'ada.strings.unbounded frame)
    (mirror-package! 'ada.strings.unbounded frame env)
    (register-package-frame! 'unbounded frame)
    (mirror-package! 'unbounded frame env)))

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
                                 (make-character-set-from-predicate
                                  set-type
                                  (lambda (ch)
                                    (let ((code (char->integer ch)))
                                      (or (< code 32) (= code 127))))))
                      (list constants-frame))
      (define-object! 'graphic_set
                      (make-cell set-type #f
                                 (make-character-set-from-predicate
                                  set-type
                                  (lambda (ch)
                                    (let ((code (char->integer ch)))
                                      (and (>= code 32) (not (= code 127)))))))
                      (list constants-frame))
      (for-each
       (lambda (entry)
         (define-object!
          (car entry)
          (make-cell set-type #f
                     (make-character-set-from-predicate set-type (cdr entry)))
          (list constants-frame)))
       (list
        (cons 'lower_set
              (lambda (ch)
                (let ((c (char->integer ch))) (and (>= c 97) (<= c 122)))))
        (cons 'upper_set
              (lambda (ch)
                (let ((c (char->integer ch))) (and (>= c 65) (<= c 90)))))
        (cons 'decimal_digit_set
              (lambda (ch)
                (let ((c (char->integer ch))) (and (>= c 48) (<= c 57)))))
        (cons 'letter_set
              (lambda (ch)
                (let ((c (char->integer ch)))
                  (or (and (>= c 65) (<= c 90))
                      (and (>= c 97) (<= c 122))))))
        (cons 'alphanumeric_set
              (lambda (ch)
                (let ((c (char->integer ch)))
                  (or (and (>= c 48) (<= c 57))
                      (and (>= c 65) (<= c 90))
                      (and (>= c 97) (<= c 122))))))
        (cons 'hexadecimal_digit_set
              (lambda (ch)
                (let ((c (char->integer ch)))
                  (or (and (>= c 48) (<= c 57))
                      (and (>= c 65) (<= c 70))
                      (and (>= c 97) (<= c 102))))))
        (cons 'special_set
              (lambda (ch)
                (let ((c (char->integer ch)))
                  (and (>= c 32)
                       (not (and (>= c 48) (<= c 57)))
                       (not (and (>= c 65) (<= c 90)))
                       (not (and (>= c 97) (<= c 122)))
                       (not (= c 127))))))
        (cons 'basic_set
              (lambda (ch)
                (let ((c (char->integer ch)))
                  (or (and (>= c 65) (<= c 90))
                      (and (>= c 97) (<= c 122))
                      (memv c '(198 208 222 223 230 240 254))))))
        (cons 'iso_646_set
              (lambda (ch) (<= (char->integer ch) 127)))))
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


(define (utf8-encode-string text)
  (let loop ((i 0) (acc ""))
    (cond
      ((>= i (string-length text)) acc)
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
         (loop (+ i 1) (string-append acc bytes)))))))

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
  (let loop ((i 0) (acc ""))
    (if (>= i (string-length text))
        acc
        (let* ((code (char->integer (string-ref text i)))
               (hi (quotient code 256))
               (lo (modulo code 256))
               (bytes (if little
                          (string (integer->char lo) (integer->char hi))
                          (string (integer->char hi) (integer->char lo)))))
          (loop (+ i 1) (string-append acc bytes))))))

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
    (set! *encoding-error* encoding-error)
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

(define (make-tag type name)
  (vector 'ada-tag type name))
(define (tag-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'ada-tag)))
(define (tag-value-name v) (vector-ref v 2))
(define (tag-type? t) (and (pair? t) (eq? (car t) 'tag-type)))

(define (tag-origin-name type)
  (let loop ((entries *record-specialized-from*))
    (cond
      ((null? entries) #f)
      ((eq? (car (car entries)) type)
       (let* ((base (cdr (car entries)))
              (entry (and base (assq base *type-qualified-names*))))
         (or (and entry (cdr entry))
             (and base (tag-origin-name base)))))
      (else (loop (cdr entries))))))

(define (tag-name-for-type type)
  (let* ((entry (and type (assq type *type-qualified-names*)))
         (same-name
          (and type
               (let loop ((all *type-qualified-names*) (best #f))
                 (cond
                   ((null? all) best)
                   ((eq? (type-name (car (car all))) (type-name type))
                    (let ((candidate (cdr (car all))))
                      (loop (cdr all)
                            (if (or (not best)
                                    (< (string-length candidate)
                                       (string-length best)))
                                candidate
                                best))))
                   (else (loop (cdr all) best))))))
         (qualified (if entry
                        (cdr entry)
                        (or (and type (tag-origin-name type))
                            same-name
                            (if type (symbol->string (type-name type))
                                "UNKNOWN"))))
         (main (and *main-program-name*
                    (symbol->string *main-program-name*)))
         (qualified
          (if (and main
                   (not (string-prefix?
                         (string-append main ".") qualified)))
              (string-append main "." qualified)
              qualified)))
    (string-upcase qualified)))

(define (make-registered-tag type)
  (let* ((name (tag-name-for-type type))
         (existing (assoc name *tag-registry*)))
    (if existing
        (cdr existing)
        (let ((tag (make-tag type name)))
          (set! *tag-registry* (cons (cons name tag) *tag-registry*))
          tag))))

(define (lookup-tag-name name)
  (let loop ((entries *tag-registry*))
    (cond ((null? entries) #f)
          ((string-ci=? name (car (car entries))) (cdr (car entries)))
          (else (loop (cdr entries))))))

(define (raise-tag-error! message)
  (raise (list 'ada-exception *ada-tag-error* message)))
(define *type-default-component-values* '())
(define *component-default-override* #f)

(define (mark-tagged-type! name parent-name)
  (set! *tagged-type-parents* (cons (cons name parent-name) *tagged-type-parents*)))

(define (tagged-type-parent name)
  (let ((entry (assq name *tagged-type-parents*)))
    (and entry (cdr entry))))

(define (controlled-type? type)
  (and (record-type? type)
       (or (record-descendant-of? type 'controlled)
           (record-descendant-of? type 'limited_controlled))))

(define (controlled-contains? type)
  (cond
    ((controlled-type? type) #t)
    ((record-type? type)
     (any (lambda (field) (controlled-contains? (cadr field)))
          (record-fields type)))
    ((array-type? type) (controlled-contains? (array-element-type type)))
    (else #f)))

(define (record-descendant-of? type base-name)
  (let loop ((name (type-name type)))
    (or (eq? name base-name)
        (let ((parent (tagged-type-parent name)))
          (and parent (loop parent))))))

(define (type-default-value name)
  (let ((entry (assq name *type-default-values*)))
    (and entry (cdr entry))))

(define (type-default-component-value name)
  (let ((entry (assq name *type-default-component-values*)))
    (and entry (cdr entry))))

(define (record-derived-type-parent! name parent-name)
  (set! *derived-type-parents*
        (cons (cons name parent-name) *derived-type-parents*)))

(define (derived-type-parent name)
  (let ((entry (assq name *derived-type-parents*)))
    (and entry (cdr entry))))

(define (type-name-compatible? expected actual)
  (or (eq? expected actual)
      (eq? expected (derived-type-parent actual))))

(define (fresh-anonymous-type-name)
  (set! *anonymous-type-counter* (+ *anonymous-type-counter* 1))
  (string->symbol (string-append "anonymous-" (number->string *anonymous-type-counter*))))

(define (resolve-index-definition index env)
  (cond
    ((eq? (car index) 'index-box)
     (list (or (cadr index) 'integer) #f #f))
    ((eq? (car index) 'index-range)
     (let* ((name (or (cadr index) 'integer))
            (it (lookup-type name env))
            (low (eval-expr (caddr index) env))
            (high (eval-expr (cadddr index) env)))
       (when it
         (cond
           ((scalar-type? it)
            (if (or (and (scalar-low it) (number-value? low)
                         (< low (scalar-low it)))
                    (and (scalar-high it) (number-value? high)
                         (> high (scalar-high it))))
                (raise-constraint! "array index range is outside its type")))
           ((enum-type? it)
            (if (and (enum-value? low) (enum-value? high))
                (let ((li (enum-value-index low))
                      (hi (enum-value-index high)))
                  (if (or (< li (enum-low it)) (> hi (enum-high it)))
                      (raise-constraint!
                       "array index range is outside its subtype")))
                (ada-internal-error "invalid enumeration index bounds")))))
       (list name low high)))
    (else
     (let ((it (lookup-type (cadr index) env)))
       (cond
         ((and it (scalar-type? it))
          (list (cadr index) (scalar-low it) (scalar-high it)))
         ((and it (enum-type? it))
          (list (cadr index)
                (make-enum-value it (enum-low it))
                (make-enum-value it (enum-high it))))
         (else (ada-internal-error "invalid array index type")))))))

(define (specialize-record-type-with-constraints base constraints env)
  (let* ((discs (record-discriminants base))
         (values (map (lambda (c) (eval-expr c env)) constraints))
         (decl-env (let ((entry (assq base *record-type-envs*)))
                     (and entry (cdr entry))))
         (env2 (extend-env
                (if decl-env
                    (append env decl-env)
                    env))))
    (if (> (length values) (length discs))
        (ada-internal-error "too many discriminant constraints"))
    (let loop ((ds discs) (vs values) (bindings '()))
      (if (null? ds)
          (let ((result
                 (make-specialized-record-type
                  (type-name base)
                  (append
                   (reverse
                    (map (lambda (b)
                           (list (car b) (cadr b) (caddr b)))
                         bindings))
                   (concrete-record-fields base env2))
                  (reverse (map (lambda (b) (cons (car b) (caddr b)))
                                bindings)))))
            (unless (assq result *record-specialized-from*)
              (set! *record-specialized-from*
                    (cons (cons result base) *record-specialized-from*)))
            (let ((entry (assq base *type-qualified-names*)))
              (when entry
                (set! *type-qualified-names*
                      (cons (cons result (cdr entry))
                            *type-qualified-names*))))
            result)
          (let* ((d (car ds))
                 (name (car d))
                 (type (resolve-type-spec (cadr d) env2))
                 (value (if (pair? vs)
                            (car vs)
                            (if (caddr d)
                                (eval-expr-typed (caddr d) env2 type)
                                (default-value type)))))
            (define-object! name (make-cell type #f value) env2)
            (loop (cdr ds) (if (pair? vs) (cdr vs) '())
                  (cons (list name type value) bindings)))))))

(define (constrain-range-type base low high)
  (cond
    ((scalar-type? base)
     (let ((base-low (scalar-base-low base))
           (base-high (scalar-base-high base)))
       (if (or (and base-low (number-value? low) (< low base-low))
               (and base-high (number-value? high) (> high base-high))
               (and (scalar-low base) (number-value? low)
                    (< low (scalar-low base)))
               (and (scalar-high base) (number-value? high)
                    (> high (scalar-high base))))
           (raise-constraint! "subtype range is outside the base type"))
       (if (eq? (scalar-base base) 'float)
           (make-scalar-float-full
            (symbol-append (type-name base) "-range")
            low high base-low base-high
            (scalar-digits base) (scalar-base-digits base)
            (scalar-delta base) (scalar-base-delta base))
           (make-scalar-type-constrained
            (symbol-append (type-name base) "-range")
            (scalar-base base) low high base-low base-high))))
    ((enum-type? base)
     (if (and (enum-value? low) (enum-value? high))
         (let ((li (enum-value-index low))
               (hi (enum-value-index high)))
           (if (or (< li (enum-low base)) (> hi (enum-high base)))
               (raise-constraint! "subtype range is outside the base type"))
           (make-enum-subtype
            (symbol-append (type-name base) "-range")
            (enum-literals base) li hi (enum-base-name base)))
         (ada-internal-error
          "enumeration range bounds must be enumeration values")))
    (else
     (ada-internal-error "range constraints require a discrete type"))))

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
       (constrain-range-type base low high)))
    ((range-type-expr)
     (let* ((base-name (cadr spec))
            (base (or (lookup-type base-name env)
                      (ada-internal-error
                       (string-append "undeclared type "
                                      (symbol->string base-name)))))
            (bounds (eval-expr (caddr spec) env)))
       (if (not (and (pair? bounds) (eq? (car bounds) 'range)))
           (ada-internal-error "range constraint needs a range value"))
       (constrain-range-type base (cadr bounds) (caddr bounds))))
    ((constrained-array)
     (let* ((base-name (cadr spec))
            (constraints (caddr spec))
            (base (or (lookup-type base-name env)
                      (ada-internal-error
                       (string-append "undeclared array type "
                                      (symbol->string base-name))))))
       (cond
         ((string-type? base)
          (if (not (= (length constraints) 1))
              (ada-internal-error "string subtype needs one index range"))
          (let* ((constraint (car constraints))
                 (bounds
                  (if (and (pair? constraint) (eq? (car constraint) 'range))
                      (list (eval-expr (cadr constraint) env)
                            (eval-expr (caddr constraint) env))
                      (let ((v (eval-expr constraint env)))
                        (if (and (pair? v) (eq? (car v) 'range))
                            (list (cadr v) (caddr v))
                            (ada-internal-error "invalid string range"))))))
            (make-string-type (type-name base) (car bounds) (cadr bounds))))
         ((record-type? base)
          (specialize-record-type-with-constraints base constraints env))
         ((protected-type? base)
          (specialize-protected-type-with-constraints base constraints env))
         ((and (access-type? base)
               (or (record-type? (access-type-designated base))
                   (protected-type? (access-type-designated base))))
          (make-access-type
           (type-name base)
           (if (record-type? (access-type-designated base))
               (specialize-record-type-with-constraints
                (access-type-designated base) constraints env)
               (specialize-protected-type-with-constraints
                (access-type-designated base) constraints env))))
         (else
          (let ((designated
                 (if (access-type? base) (access-type-designated base) base)))
            (if (not (array-type? designated))
                (ada-internal-error "index constraint requires an array type"))
            (if (not (= (length constraints)
                        (length (array-type-dims designated))))
                (ada-internal-error "wrong number of array index constraints"))
            (let ((new-dims
                   (map (lambda (constraint base-dim)
                          (let ((bounds
                                 (if (and (pair? constraint)
                                          (eq? (car constraint) 'range))
                                     (list (eval-expr (cadr constraint) env)
                                           (eval-expr (caddr constraint) env))
                                     (let ((value (eval-expr constraint env)))
                                       (cond
                                         ((and (pair? value)
                                               (eq? (car value) 'range))
                                          (list (cadr value) (caddr value)))
                                         ((and (pair? value) (scalar-type? value))
                                          (list (scalar-low value)
                                                (scalar-high value)))
                                         ((and (pair? value) (enum-type? value))
                                          (list (make-enum-value value
                                                                 (enum-low value))
                                                (make-enum-value value
                                                                 (enum-high value))))
                                         (else
                                          (ada-internal-error
                                           "invalid array index constraint")))))))
                            (list (car base-dim) (car bounds) (cadr bounds))))
                        constraints (array-type-dims designated))))
              (if (access-type? base)
                  (make-access-type
                   (type-name base)
                   (make-array-type-dims
                    (type-name designated) (array-index-name designated)
                    (cadr (car new-dims)) (caddr (car new-dims))
                    (array-element-type designated)
                    (array-base-name designated) new-dims))
                  (make-array-type-dims
                   (type-name designated) (array-index-name designated)
                   (cadr (car new-dims)) (caddr (car new-dims))
                   (array-element-type designated)
                   (array-base-name designated) new-dims))))))))
    ((array-spec)
     (let* ((indices (cadr spec))
            (elem-spec (caddr spec))
            (elem (resolve-type-spec elem-spec env)))
       (let* ((dims (map (lambda (index)
                           (resolve-index-definition index env))
                         indices))
              (name (fresh-anonymous-type-name)))
         (make-array-type-dims name
                               (car (car dims))
                               (cadr (car dims))
                               (caddr (car dims))
                               elem name dims))))
    ((class-wide-ref)
     (let ((base (lookup-type (cadr spec) env)))
       (if (not base)
           (ada-internal-error
            (string-append "undeclared class-wide type "
                           (symbol->string (cadr spec)))))
       (make-class-wide-type (symbol-append (type-name base) "-class")
                             base)))
    ((access-spec)
     (make-access-type (fresh-anonymous-type-name)
                       (resolve-type-spec (cadr spec) env)))
    (else (ada-internal-error "invalid type specification"))))

;; ---------------------------------------------------------------------------
;;; Value defaulting and aggregate construction
;; ---------------------------------------------------------------------------

(define (make-field-default expr env type)
  (vector 'field-default expr env type))
(define (field-default-value field)
  (let ((default
         (if (and (vector? field)
                  (eq? (vector-ref field 0) 'field-default))
             field
             (caddr field))))
    (if (and (vector? default) (eq? (vector-ref default 0) 'field-default))
        (let ((expr (vector-ref default 1))
              (env (vector-ref default 2))
              (type (vector-ref default 3)))
          (if expr
              (eval-expr-typed expr env type)
              (default-value type)))
        default)))

(define (default-value type)
  (case (type-tag type)
    ((scalar)
     (or (type-default-value (type-name type))
     (case (scalar-base type)
       ((integer) (if (exact-integer-value? (scalar-low type))
                      (scalar-low type) 0))
       ((float) (if (flonum-value? (scalar-low type))
                    (scalar-low type) 0.0))
       ((boolean) (if (boolean? (scalar-low type)) (scalar-low type) #f))
       ((character) (if (char? (scalar-low type)) (scalar-low type) #\nul))
       (else (ada-internal-error "cannot default this scalar type")))))
    ((enum)
     (if (type-default-value (type-name type))
         (let ((value (type-default-value (type-name type))))
           (if (enum-value? value)
               (make-enum-value type (enum-value-index value))
               value))
         (make-enum-value type (enum-low type))))
    ((access) (null-access))
    ((imaginary-type) (make-imaginary-value type 0.0))
    ((random-generator)
     (make-random-generator type random-default-seed))
    ((random-state) (make-random-state type 0))
    ((file-type) (make-text-file))
    ((picture-type) (make-picture "" #f))
    ((bounded-string) (make-bounded-value (caddr type) ""))
    ((unbounded-string) (make-unbounded ""))
    ((tag-type) (make-tag #f ""))
    ((protected-type) (make-protected-object type))
    ((task-type) (make-task-value type))
    ((string)
     (if (string-high type)
         (let* ((low (or (string-low type) 1))
                (high (string-high type))
                (count (max 0 (+ (- high low) 1)))
                (result (make-string count #\space)))
           (register-string-lower-bound! result low)
           (register-string-upper-bound! result high)
           result)
         ""))
    ((array)
     (let ((dims (array-type-dims type)))
       (if (any (lambda (d) (or (not (cadr d)) (not (caddr d)))) dims)
           (ada-internal-error "unconstrained array requires a constraint"))
       (let* ((low (array-low type))
              (high (array-high type))
              (n (dims-length dims))
              (elems (make-vector n)))
         (let ((component-default
                (type-default-component-value (type-name type))))
           (let loop ((i 0))
             (when (< i n)
               (vector-set! elems i
                              (if component-default
                                  component-default
                                  (default-value (array-element-type type))))
               (loop (+ i 1))))
           (make-array-value-dims type dims elems)))))
    ((record)
     (make-record-value
      type
      (map (lambda (field)
             (cons (car field)
                   (make-cell (cadr field) #t
                              (if (>= (length field) 3)
                                  (field-default-value field)
                                  (default-value (cadr field))))))
           (record-fields type))))
    (else (ada-internal-error (string-append "cannot default this type: " (display-to-string type))))))

(define (discrete-position value)
  (cond ((enum-value? value) (enum-value-index value))
        ((exact-integer-value? value) value)
        ((char? value) (char->integer value))
        ((boolean? value) (if value 1 0))
        (else value)))

(define (dim-count d)
  (max 0 (+ (- (discrete-position (caddr d))
               (discrete-position (cadr d))) 1)))

(define (repeat-vector v n)
  (let ((size (vector-length v))
        (result (make-vector (* (vector-length v) n))))
    (let loop ((i 0))
      (when (< i n)
        (let copy ((j 0))
          (when (< j size)
            (vector-set! result (+ (* i size) j) (vector-ref v j))
            (copy (+ j 1))))
        (loop (+ i 1))))
    result))

(define (eval-array-dim assocs dims elem-type env)
  (let* ((dim (car dims))
         (rest (cdr dims))
         (count (dim-count dim))
         (sub-total (if (null? rest) 1 (dims-length rest)))
         (total (* count sub-total)))
    (if (null? rest)
        (let ((elems (make-vector count
                                  (or *component-default-override*
                                      (default-value elem-type))))
              (used (make-vector count #f))
              (next 0))
          (for-each
           (lambda (assoc)
             (case (car assoc)
               ((pos)
                (let ((value (eval-expr-typed (cadr assoc) env elem-type)))
                  (when (>= next count)
                    (raise-constraint! "too many array aggregate components"))
                  (unless (box-expression? value)
                    (vector-set! elems next value))
                  (vector-set! used next #t)
                  (set! next (+ next 1))))
               ((named)
                (let* ((index-expr (cadr assoc))
                       (index (if (symbol? index-expr)
                                  (eval-expr (list 'name index-expr) env)
                                  (eval-expr index-expr env)))
                       (value (eval-expr-typed (caddr assoc) env elem-type)))
                  (define (put-index! i)
                    (let* ((position (discrete-position i))
                           (offset (- position
                                      (discrete-position (cadr dim)))))
                      (if (or (< offset 0) (>= offset count))
                          (raise-constraint!
                           "array aggregate index out of range"))
                      (unless (box-expression? value)
                        (vector-set! elems offset value))
                      (vector-set! used offset #t)))
                  (cond
                    ((and (symbol? index-expr)
                          (let ((choice-type (lookup-type index-expr env)))
                            (and choice-type
                                 (eq? (type-name choice-type)
                                      (car dim)))))
                     (let loop ((i (discrete-position (cadr dim))))
                       (when (<= i (discrete-position (caddr dim)))
                         (let* ((offset (- i (discrete-position (cadr dim))))
                                (component
                                 (eval-expr-typed (caddr assoc) env elem-type)))
                           (unless (box-expression? component)
                             (vector-set! elems offset component))
                           (vector-set! used offset #t))
                         (loop (+ i 1)))))
                    ((and (pair? index) (eq? (car index) 'range))
                     (let loop ((i (discrete-position (cadr index))))
                       (when (<= i (discrete-position (caddr index)))
                         (put-index! i)
                         (loop (+ i 1)))))
                    ((and (pair? index) (eq? (car index) 'choices))
                     (for-each
                      (lambda (choice)
                        (let ((choice-value
                               (if (symbol? choice)
                                   (eval-expr (list 'name choice) env)
                                   (eval-expr choice env))))
                          (if (and (pair? choice-value)
                                   (eq? (car choice-value) 'range))
                              (let loop ((i (discrete-position (cadr choice-value))))
                                (when (<= i (discrete-position (caddr choice-value)))
                                  (put-index! i)
                                  (loop (+ i 1))))
                              (put-index! choice-value))))
                      (cadr index)))
                    (else (put-index! index)))))
               ((choices)
                (let ((value (eval-expr-typed (caddr assoc) env elem-type)))
                  (define (put-choice! i)
                    (let* ((position (discrete-position i))
                           (offset (- position
                                      (discrete-position (cadr dim)))))
                      (if (or (< offset 0) (>= offset count))
                          (raise-constraint!
                           "array aggregate index out of range"))
                      (unless (box-expression? value)
                        (vector-set! elems offset value))
                      (vector-set! used offset #t)))
                  (for-each
                   (lambda (choice)
                     (let ((choice-value (eval-expr choice env)))
                       (if (and (pair? choice-value)
                                (eq? (car choice-value) 'range))
                           (let loop ((i (discrete-position (cadr choice-value))))
                             (when (<= i (discrete-position (caddr choice-value)))
                               (put-choice! i)
                               (loop (+ i 1))))
                           (put-choice! choice-value))))
                   (cadr assoc))))
               ((others)
                (let ((value (eval-expr-typed (cadr assoc) env elem-type)))
                  (let loop ((i 0))
                    (when (< i count)
                      (unless (vector-ref used i)
                        (unless (box-expression? value)
                          (vector-set! elems i value))
                        (vector-set! used i #t))
                      (loop (+ i 1))))))
               (else (ada-internal-error "invalid array aggregate"))))
           assocs)
          (let loop ((i 0))
            (when (< i count)
              (if (not (vector-ref used i))
                  (raise-constraint!
                            "missing array aggregate component"))
              (loop (+ i 1))))
          elems)
        (let ((slots (make-vector count #f))
              (flat '())
              (others-row #f)
              (nested? #f)
              (next 0))
          (define (set-row! i row)
            (let* ((position (discrete-position i))
                   (low (discrete-position (cadr dim))))
              (if (or (< position low) (>= position (+ low count)))
                  (raise-constraint! "array aggregate row index out of range"))
              (set! nested? #t)
              (vector-set! slots (- position low) row)))
          (for-each
           (lambda (assoc)
             (case (car assoc)
               ((pos)
                (let ((value-expr (cadr assoc)))
                  (if (aggregate-expression? value-expr)
                      (begin
                        (set-row! (+ (discrete-position (cadr dim)) next)
                                  (eval-array-dim (cadr value-expr)
                                                  rest elem-type env))
                        (set! next (+ next 1)))
                      (set! flat
                            (cons (eval-expr-typed value-expr env elem-type)
                                  flat)))))
               ((others)
                (let ((value-expr (cadr assoc)))
                  (if (aggregate-expression? value-expr)
                      (begin
                        (set! nested? #t)
                        (set! others-row
                              (eval-array-dim (cadr value-expr)
                                              rest elem-type env)))
                      (set! others-row
                            (repeat-vector
                             (vector (eval-expr-typed value-expr env elem-type))
                             sub-total)))))
               ((named)
                (let* ((index-expr (cadr assoc))
                       (value-expr (caddr assoc))
                       (index (if (symbol? index-expr)
                                  (eval-expr (list 'name index-expr) env)
                                  (eval-expr index-expr env))))
                  (if (not (aggregate-expression? value-expr))
                      (raise-constraint!
                       "multi-dimensional named aggregate needs a row aggregate"))
                  (let ((row (eval-array-dim (cadr value-expr)
                                             rest elem-type env)))
                    (cond
                      ((and (pair? index) (eq? (car index) 'range))
                       (let loop ((i (discrete-position (cadr index))))
                         (when (<= i (discrete-position (caddr index)))
                           (set-row! i row)
                           (loop (+ i 1)))))
                      (else (set-row! index row))))))
               ((choices)
                (let ((value-expr (caddr assoc)))
                  (if (not (aggregate-expression? value-expr))
                      (raise-constraint!
                       "multi-dimensional choice aggregate needs a row aggregate"))
                  (let ((row (eval-array-dim (cadr value-expr)
                                             rest elem-type env)))
                    (for-each
                     (lambda (choice)
                       (let ((choice-value (eval-expr choice env)))
                         (if (and (pair? choice-value)
                                  (eq? (car choice-value) 'range))
                             (let loop ((i (discrete-position (cadr choice-value))))
                               (when (<= i (discrete-position (caddr choice-value)))
                                 (set-row! i row)
                                 (loop (+ i 1))))
                             (set-row! choice-value row))))
                     (cadr assoc)))))
               (else (ada-internal-error "invalid array aggregate"))))
           assocs)
          (cond
            ((and (not nested?) (= (length flat) total))
             (let ((result (make-vector total)))
               (let loop ((i 0) (items flat))
                 (when (pair? items)
                   (vector-set! result i (car items))
                   (loop (+ i 1) (cdr items))))
               result))
            (nested?
             (when others-row
               (let loop ((i 0))
                 (when (< i count)
                   (unless (vector-ref slots i)
                     (vector-set! slots i others-row))
                   (loop (+ i 1)))))
             (let loop ((i 0))
               (when (< i count)
                 (unless (vector-ref slots i)
                   (raise-constraint! "wrong number of array aggregate rows"))
                 (loop (+ i 1))))
             (let ((result (make-vector total)))
               (let loop ((i 0))
                 (when (< i count)
                   (let copy ((j 0))
                     (when (< j sub-total)
                       (vector-set! result (+ (* i sub-total) j)
                                    (vector-ref (vector-ref slots i) j))
                       (copy (+ j 1))))
                   (loop (+ i 1))))
               result))
            (else
             (raise-constraint!
              (string-append "wrong number of array aggregate components: "
                             (display-to-string *current-stmt*)))))))))

(define (assoc-named-expression assocs name)
  (let loop ((rest assocs))
    (cond ((null? rest) #f)
          ((and (eq? (caar rest) 'named) (eq? (car (cdar rest)) name))
           (car (cdr (cdar rest))))
          (else (loop (cdr rest))))))

(define (positional-assoc-expression assocs n)
  (let loop ((rest assocs) (i 0))
    (cond ((null? rest) #f)
          ((eq? (caar rest) 'pos)
           (if (= i n) (car (cdar rest)) (loop (cdr rest) (+ i 1))))
          (else (loop (cdr rest) i)))))

(define (concrete-record-type-for-aggregate type assocs env)
  (let* ((discs (record-discriminants type))
         (constraints (record-constraints type))
         (env2 (extend-env env))
         (entries
          (let loop ((ds discs) (index 0) (acc '()))
            (if (null? ds)
                (reverse acc)
                (let* ((d (car ds))
                       (name (car d))
                       (dtype (resolve-type-spec (cadr d) env2))
                       (named (assoc-named-expression assocs name))
                       (pos (positional-assoc-expression assocs index))
                       (constrained (assq name constraints))
                       (value
                        (cond
                          (named (eval-expr-typed named env2 dtype))
                          (pos (eval-expr-typed pos env2 dtype))
                          (constrained (cdr constrained))
                          ((caddr d)
                           (eval-expr-typed (caddr d) env2 dtype))
                          (else
                           (raise-constraint!
                            "discriminated record needs discriminant values")))))
                  (define-object! name (make-cell dtype #t value) env2)
                  (loop (cdr ds) (+ index 1)
                        (cons (list name dtype value) acc)))))))
    (make-record-full
     (type-name type)
     (append entries (concrete-record-fields type env2))
     '() #f constraints)))

(define (eval-string-aggregate assocs type env)
  (let* ((low (or (string-low type) 1))
         (given-high (string-high type))
         (positional? (and (pair? assocs)
                           (let loop ((as assocs))
                             (or (null? as)
                                 (and (eq? (caar as) 'pos)
                                      (loop (cdr as)))))))
         (high (or given-high
                   (and positional?
                        (+ low (length assocs) -1)))))
    (if (not high)
        (raise-constraint! "unconstrained string aggregate needs a bound"))
    (let* ((n (+ (- high low) 1))
           (chars (make-vector n #\space))
           (used (make-vector n #f))
           (next 0))
      (define (put! index ch)
        (let ((offset (- index low)))
          (if (or (< offset 0) (>= offset n))
              (raise-constraint! "string aggregate index out of range"))
          (if (not (char? ch))
              (raise-constraint! "string aggregate component must be a character"))
          (vector-set! chars offset ch)
          (vector-set! used offset #t)))
      (for-each
       (lambda (assoc)
         (case (car assoc)
           ((pos)
            (if (>= next n)
                (raise-constraint! "too many string aggregate components"))
            (let ((value (eval-expr (cadr assoc) env)))
              (put! (+ low next) value)
              (set! next (+ next 1))))
           ((named)
            (let* ((index-expr (cadr assoc))
                   (index (if (symbol? index-expr)
                              (eval-expr (list 'name index-expr) env)
                              (eval-expr index-expr env)))
                   (value (eval-expr (caddr assoc) env)))
              (if (and (pair? index) (eq? (car index) 'range))
                  (let loop ((i (cadr index)))
                    (when (<= i (caddr index))
                      (put! i value)
                      (loop (+ i 1))))
                  (put! index value))))
           ((others)
            (let ((value (eval-expr (cadr assoc) env)))
              (let loop ((i 0))
                (when (< i n)
                  (if (vector-ref used i)
                      (loop (+ i 1))
                      (begin (put! (+ low i) value)
                             (loop (+ i 1))))))))
           (else (ada-internal-error "invalid string aggregate"))))
       assocs)
      (list->string (vector->list chars)))))

(define (eval-aggregate assocs type env)
  (cond
    ((string-type? type)
     (eval-string-aggregate assocs type env))
    ((array-type? type)
     (let ((dims (array-type-dims type)))
       (if (any (lambda (d) (or (not (cadr d)) (not (caddr d)))) dims)
           (ada-internal-error
            (string-append "unconstrained array aggregate needs a constraint: "
                           (symbol->string (type-name type)) " "
                           (display-to-string (array-type-dims type)))))
       (let ((saved *component-default-override*))
         (set! *component-default-override*
               (type-default-component-value (type-name type)))
         (let ((elems (eval-array-dim assocs dims
                                      (array-element-type type) env)))
           (set! *component-default-override* saved)
           (make-array-value-dims type dims elems)))))
    ((record-type? type)
     (if (discriminated-record-type? type)
         (eval-aggregate assocs
                         (concrete-record-type-for-aggregate type assocs env)
                         env)
     (let* ((fields (record-fields type))
            (n (length fields))
            (cells (map (lambda (field)
                          (cons (car field)
                                (make-cell (cadr field) #t
                                           (if (>= (length field) 3)
                                               (field-default-value field)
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
         ((scalar-type? base)
          (if (eq? (scalar-base base) 'float)
              (make-scalar-float-full
               (scalar-base base)
               (scalar-base-low base) (scalar-base-high base)
               (scalar-base-low base) (scalar-base-high base)
               (scalar-base-digits base) (scalar-base-digits base)
               (scalar-base-delta base) (scalar-base-delta base))
              (make-scalar-type-constrained
               (scalar-base base) (scalar-base base)
               (scalar-base-low base) (scalar-base-high base)
               (scalar-base-low base) (scalar-base-high base))))
         ((or (array-type? base) (record-type? base) (string-type? base))
          base)
         (else (ada-internal-error "'Base requires a type"))))
      ((value)
       (let ((text (attribute-argument base arg-exprs env)))
         (if (not (string? text))
             (ada-internal-error "'Value requires a string"))
         (cond
           ((enum-type? base)
            (let loop ((literals (enum-literals base)) (i 0))
              (cond ((null? literals)
                     (raise-constraint! "no enumeration literal for value"))
                    ((and (symbol? (car literals))
                          (string-ci=? text (symbol->string (car literals))))
                     (make-enum-value base i))
                    ((and (char? (car literals))
                          (or (string-ci=? text (string (car literals)))
                              (string-ci=? text (ada-character-image (car literals)))))
                     (make-enum-value base i))
                    (else (loop (cdr literals) (+ i 1))))))
           ((and (scalar-type? base) (eq? (scalar-base base) 'integer))
            (let ((n (string->number text)))
              (if (exact-integer-value? n)
                  n
                  (raise-constraint! "invalid integer value"))))
           ((and (scalar-type? base) (eq? (scalar-base base) 'boolean))
            (cond ((string-ci=? text "true") #t)
                  ((string-ci=? text "false") #f)
                  (else (raise-constraint! "invalid Boolean value"))))
           ((and (scalar-type? base) (eq? (scalar-base base) 'float))
            (let ((n (string->number text)))
              (if (number-value? n) (inexact n)
                  (raise-constraint! "invalid float value"))))
           (else (ada-internal-error "unsupported 'Value")))))
      ((machine_emax) 1024)
      ((machine_emin) -1022)
      ((machine_mantissa) 53)
      ((machine_overflows) #f)
      ((machine_radix) 2)
      ((machine_rounds) #t)
      ((machine_rounding)
       (inexact (round (attribute-argument base arg-exprs env))))
      ((delta) (or (scalar-delta base) 0.0))
      ((small) (or (scalar-delta base) 0.0))
      ((fore) (if (scalar-type? base)
                  (decimal-fore (scalar-low base) (scalar-high base))
                  0))
      ((aft) (if (scalar-type? base)
                 (decimal-aft (scalar-delta base))
                 0))
      ((digits)
       (if (and (scalar-type? base) (eq? (scalar-base base) 'float))
           (or (scalar-digits base) 6)
           (ada-internal-error "'Digits requires a floating type")))
      ((width)
       (cond
         ((enum-type? base)
          (let loop ((i (enum-low base)) (best 0))
            (if (> i (enum-high base))
                best
                (loop (+ i 1)
                      (max best
                           (string-length
                            (ada-image (make-enum-value base i) #f)))))))
         ((scalar-type? base)
          (case (scalar-base base)
            ((boolean)
             (max (string-length (ada-image (scalar-low base) #f))
                  (string-length (ada-image (scalar-high base) #f))))
            ((integer)
             (max (string-length (ada-integer-image
                                  (or (scalar-low base) 0)))
                  (string-length (ada-integer-image
                                  (or (scalar-high base) 0)))))
            ((character)
             (max (string-length (ada-character-image
                                  (or (scalar-low base) (integer->char 0))))
                  (string-length (ada-character-image
                                  (or (scalar-high base) (integer->char 255))))))
            (else 0)))
         ((or (array-type? base) (record-type? base))
          (string-length (ada-image (default-value base) #f)))
         (else (string-length (ada-image base #f)))))
      ((size)
       (if (or (scalar-type? base) (enum-type? base)
               (array-type? base) (record-type? base)
               (string-type? base) (access-type? base))
           (type-size-bits base)
           (value-size-bits base)))
      ((component_size)
       (if (and (array-type? base))
           (type-size-bits (array-element-type base))
           (ada-internal-error "'Component_Size requires an array type")))
      ((callable)
       (let ((task (task-value-from-value base)))
         (cond
           (task (not (task-value-done? task)))
           ((procedure-value? base) #t)
           (else #f))))
      ((terminated)
       (let ((task (task-value-from-value base)))
         (and task (task-value-done? task) #t)))
      ((constrained)
       (cond
         ((record-value? base) (record-value-constrained? base))
         ((array-type? base)
          (not (any (lambda (d) (or (not (cadr d)) (not (caddr d))))
                    (array-type-dims base))))
         ((record-type? base)
          (or (not (discriminated-record-type? base))
              (pair? (record-constraints base))))
         ((string-type? base) (and (string-high base) #t))
         (else #t)))
      ((alignment)
       64)
      ((storage_size)
       0)
      ((access)
       (let* ((raw (eval-attribute-base base-expr env))
              (value (or (sole-procedure-value raw) raw)))
         (if (not (or (procedure-value? value) (builtin? value)))
             (ada-internal-error "'Access requires a subprogram"))
         (make-access-value
          (make-access-type (fresh-anonymous-type-name) #f)
          (make-cell #f #t value))))
      ((address)
       0)
      ((position)
       0)
      ((first_bit)
       0)
      ((last_bit)
       (max 0 (- (value-size-bits base) 1)))
      ((pos)
             (if (>= next n)
                 (ada-internal-error "too many record aggregate components"))
             (let* ((field (list-ref fields next))
                    (value (eval-expr-typed (cadr assoc) env (cadr field))))
               (unless (box-expression? value)
                 (location-set! (cdr (list-ref cells next)) value))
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
               (let* ((field (list-ref fields index))
                      (cell (list-ref cells index))
                      (value (eval-expr-typed (caddr assoc) env
                                              (cadr field))))
                 (unless (box-expression? value)
                   (location-set! (cdr cell) value))
                 (vector-set! used index #t))))
            ((others)
             (let loop ((i 0))
               (when (< i n)
                 (if (vector-ref used i)
                     (loop (+ i 1))
                     (begin
                       (let ((value (eval-expr-typed
                                     (cadr assoc) env
                                     (cadr (list-ref fields i)))))
                         (unless (box-expression? value)
                           (location-set! (cdr (list-ref cells i)) value)))
                       (loop (+ i 1)))))))
            (else (ada-internal-error "invalid record aggregate"))))
        assocs)
       (make-record-value type cells))))
    (else (ada-internal-error "aggregate requires an array or record type"))))

;; ---------------------------------------------------------------------------
;;; Expression evaluation
;; ---------------------------------------------------------------------------

(define (operator-candidates proc arity)
  (let ((procs (cond ((overload-set? proc) (overload-set-procs proc))
                     ((procedure-value? proc) (list proc))
                     ((builtin? proc) (list proc))
                     (else '()))))
    (let loop ((ps procs) (acc '()))
      (cond ((null? ps) (reverse acc))
            ((builtin? (car ps)) (loop (cdr ps) (cons (car ps) acc)))
            ((= (length (procedure-params (car ps))) arity)
             (loop (cdr ps) (cons (car ps) acc)))
            (else (loop (cdr ps) acc))))))

(define (operator-match? proc values expected)
  (if (builtin? proc)
      #t
      (and (or (not expected)
               (let ((ret (procedure-return proc)))
                 (and ret (eq? (type-name ret) (type-name expected)))))
           (let loop ((ps (procedure-params proc)) (vs values))
             (cond ((null? ps) #t)
                   ((null? vs) #f)
                   (else (and (type-accepts? (caddr (car ps)) (car vs))
                              (loop (cdr ps) (cdr vs)))))))))

(define (derived-procedure? proc)
  (let loop ((entries *derived-procedures*))
    (cond ((null? entries) #f)
          ((memq proc (cdr (car entries))) #t)
          (else (loop (cdr entries))))))

(define (choose-complete-procedure complete)
  (let* ((explicit
          (let loop ((ps complete) (acc '()))
            (cond ((null? ps) (reverse acc))
                  ((derived-procedure? (car ps)) (loop (cdr ps) acc))
                  (else (loop (cdr ps) (cons (car ps) acc))))))
         (candidates (if (null? explicit) complete explicit))
         (hidden
          (let loop ((ps candidates) (acc '()))
            (cond ((null? ps) (reverse acc))
                  ((procedure-hidden? (car ps)) (loop (cdr ps) (cons (car ps) acc)))
                  (else (loop (cdr ps) acc))))))
    (if (null? hidden)
        (car (reverse candidates))
        (car (reverse hidden)))))

(define (select-operator proc values expected)
  (let* ((candidates (operator-candidates proc (length values)))
         (matching
          (let loop ((ps candidates) (acc '()))
            (cond ((null? ps) (reverse acc))
                  ((operator-match? (car ps) values expected)
                   (loop (cdr ps) (cons (car ps) acc)))
                  (else (loop (cdr ps) acc)))))
         (complete
          (let loop ((ps matching) (acc '()))
            (cond ((null? ps) (reverse acc))
                  ((procedure-forward? (car ps)) (loop (cdr ps) acc))
                  (else (loop (cdr ps) (cons (car ps) acc)))))))
    (cond ((null? matching) #f)
          ((null? complete) (car matching))
          (else (choose-complete-procedure complete)))))

(define (eval-operator-call op operands env expected)
  (let* ((values (map (lambda (e) (eval-expr e env)) operands))
         (proc (lookup-proc op env))
         (chosen (and proc (select-operator proc values expected))))
    (if chosen
        (eval-procedure-call chosen
                             (map (lambda (e) (list 'pos e)) operands)
                             env)
        (case (length values)
          ((1) (eval-unary op (car values)))
          (else (ada-internal-error "unknown operator"))))))

(define (box-expression? value)
  (and (pair? value) (eq? (car value) 'box)))

(define (eval-extension-aggregate ancestor assocs type env)
  (let* ((fields (record-fields type))
         (cells (map (lambda (field)
                       (cons (car field)
                             (make-cell (cadr field) #t
                                        (if (>= (length field) 3)
                                            (field-default-value field)
                                            (default-value (cadr field))))))
                     fields))
         (used (make-vector (length fields) #f)))
    (let* ((ancestor-value
            (if (and (pair? ancestor) (eq? (car ancestor) 'name)
                     (lookup-type (cadr ancestor) env))
                (default-value (lookup-type (cadr ancestor) env))
                (eval-expr ancestor env)))
           (base-fields (and (record-value? ancestor-value)
                             (record-value-fields ancestor-value))))
      (when base-fields
        (for-each
         (lambda (entry)
           (let loop ((fs fields) (i 0))
             (when (pair? fs)
               (if (eq? (caar fs) (car entry))
                   (begin
                     (location-set! (cdr (list-ref cells i))
                                    (copy-value (location-get (cdr entry))))
                     (vector-set! used i #t))
                   (loop (cdr fs) (+ i 1))))))
         base-fields))
      (for-each
       (lambda (assoc)
         (case (car assoc)
           ((pos)
            (ada-internal-error "positional extension aggregate unsupported"))
           ((named)
            (let ((name (cadr assoc)))
              (let loop ((fs fields) (i 0))
                (cond ((null? fs)
                       (ada-internal-error "unknown extension component"))
                      ((eq? (caar fs) name)
                       (let ((value (eval-expr-typed (caddr assoc) env
                                                     (cadr (car fs)))))
                         (unless (box-expression? value)
                           (location-set! (cdr (list-ref cells i)) value))
                         (vector-set! used i #t))
                       #t)
                      (else (loop (cdr fs) (+ i 1)))))))
           ((others)
            (let loop ((i 0))
              (when (< i (length fields))
                (unless (vector-ref used i)
                  (let ((value (eval-expr-typed (cadr assoc) env
                                                (cadr (list-ref fields i)))))
                    (unless (box-expression? value)
                      (location-set! (cdr (list-ref cells i)) value))))
                (loop (+ i 1)))))
           (else (ada-internal-error "invalid extension aggregate"))))
       assocs)
      (make-record-value type cells))))

(define (eval-expr expr env) (eval-expr-typed expr env #f))

(define (eval-expr-typed expr env expected)
  (cond
    ((exact-integer-value? expr) expr)
    ((flonum-value? expr) expr)
    ((string? expr)
     (if (and expected (character-array-type? expected))
         (string->character-array expected expr)
         expr))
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
       ((char)
        (let ((value (cadr expr)))
          (if (and expected (enum-type? expected))
              (enum-char-value expected value)
              value)))
       ((int real string bool)
        (cadr expr))
       ((null-literal) (null-access))
       ((new)
        (let* ((declared-type (resolve-type-spec (cadr expr) env))
               (init (caddr expr))
               (expected-designated
                (and expected (access-type? expected)
                     (access-type-designated expected)))
               (declared-type
                (if (and expected-designated
                         (or (private-type? declared-type)
                             (and (not (record-type? declared-type))
                                  (not (protected-type? declared-type))
                                  (or (not (array-type? declared-type))
                                      (any (lambda (d)
                                             (or (not (cadr d)) (not (caddr d))))
                                           (array-type-dims
                                            declared-type))))))
                    expected-designated
                    declared-type))
               (type
                (if (and (array-type? declared-type)
                         (any (lambda (d)
                                (or (not (cadr d)) (not (caddr d))))
                              (array-type-dims declared-type))
                         init
                         (aggregate-expression? init))
                    (let ((dims (infer-aggregate-dims (cadr init) env)))
                      (make-array-type-dims
                       (type-name declared-type)
                       (array-index-name declared-type)
                       (cadr (car dims)) (caddr (car dims))
                       (array-element-type declared-type)
                       (array-base-name declared-type)
                       dims))
                    declared-type))
               (access-type
                (if (and expected (access-type? expected))
                    expected
                    (make-access-type (fresh-anonymous-type-name) type)))
               (value (if init
                          (copy-value (eval-expr-typed init env type))
                          (default-value type)))
               (cell (make-cell type #t value)))
          (when (controlled-contains? type)
            (controlled-tree-operation!
             (if init 'adjust 'initialize) type cell env))
          (let ((result (make-access-value access-type cell)))
            (when (task-type? type)
              (start-task! value))
            result)))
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
              (inner (caddr expr)))
          (if (not (or (scalar-type? type) (enum-type? type)
                       (array-type? type) (record-type? type)
                       (string-type? type) (access-type? type)))
              (ada-internal-error "qualification requires a type"))
          (cond
            ((and (pair? inner) (eq? (car inner) 'aggregate))
             (eval-aggregate (cadr inner) type env))
            ((and (pair? inner) (eq? (car inner) 'null-record-aggregate))
             (make-record-value type '()))
            ((and (pair? inner) (eq? (car inner) 'extension-aggregate))
             (eval-extension-aggregate (cadr inner) (caddr inner)
                                       type env))
            (else
             (eval-conversion type (list (list 'pos inner)) env)))))
       ((operator-call)
        (eval-operator-call (cadr expr) (caddr expr) env expected))
       ((unary)
        (eval-unary (cadr expr) (eval-expr (caddr expr) env)))
       ((binary)
        (eval-binary (cadr expr) (caddr expr) (cadddr expr) env))
       ((membership)
        (let* ((choices (cadddr expr))
               (negated (caddr expr))
               (items (map (lambda (choice) (eval-expr choice env)) choices))
               (target-type
                (let loop ((rest items))
                  (cond ((null? rest) #f)
                        ((or (scalar-type? (car rest))
                             (enum-type? (car rest))
                             (string-type? (car rest))
                             (array-type? (car rest))
                             (record-type? (car rest))
                             (access-type? (car rest)))
                         (car rest))
                        (else (loop (cdr rest))))))
               (value-expr (cadr expr))
               (value
                (if (and (aggregate-expression? value-expr)
                         target-type (array-type? target-type))
                    (eval-expr-typed
                     value-expr env
                     (aggregate-type-for (cadr value-expr)
                                         (make-array-value target-type 1 0 (make-vector 0)) env))
                    (eval-expr value-expr env))))
          (let ((found
                 (any (lambda (item)
                        (cond
                          ((and (pair? item) (eq? (car item) 'range))
                           (let ((low (cadr item)) (high (caddr item)))
                             (and (>= (discrete-compare value low) 0)
                                  (<= (discrete-compare value high) 0))))
                          ((or (scalar-type? item) (enum-type? item)
                               (string-type? item) (array-type? item)
                               (record-type? item) (access-type? item))
                           (type-accepts? item value))
                          (else (value-equal? value item))))
                      items)))
            (if negated (if found #f #t) found))))
       ((raise-expr)
        (let ((value (eval-expr (cadr expr) env))
              (message (and (caddr expr) (eval-expr (caddr expr) env))))
          (if (not (exception-object? value))
              (ada-internal-error "raise expression requires an exception"))
          (raise (list 'ada-exception value message))))
       ((case-expr)
        (let ((value (eval-expr (cadr expr) env))
              (alternatives (caddr expr)))
          (let loop ((alts alternatives))
            (if (null? alts)
                (ada-internal-error "case expression has no matching alternative")
                (let* ((alt (car alts))
                       (choices (car alt))
                       (body (cadr alt)))
                  (if (or (and (pair? choices)
                               (eq? (caar choices) 'others-choice))
                          (any (lambda (choice)
                                 (case (car choice)
                                   ((choice)
                                    (value-equal? value
                                                  (eval-expr (cadr choice) env)))
                                   ((range-choice)
                                    (let ((low (eval-expr (cadr choice) env))
                                          (high (eval-expr (caddr choice) env)))
                                      (and (>= (comparison-value value)
                                               (comparison-value low))
                                           (<= (comparison-value value)
                                               (comparison-value high)))))
                                   (else #f)))
                               choices))
                      (eval-expr-typed body env expected)
                      (loop (cdr alts))))))))
       ((if-expr)
        (let ((condition (eval-expr (cadr expr) env)))
          (if (not (boolean-value? condition))
              (ada-internal-error "if expression condition is not Boolean")
              (if condition
                  (eval-expr-typed (caddr expr) env expected)
                  (eval-expr-typed (cadddr expr) env expected)))))
       ((box) (list 'box))
       ((null-record-aggregate)
        (if (and expected (record-type? expected))
            (make-record-value expected '())
            (ada-internal-error "null record aggregate needs a record type")))
       ((extension-aggregate)
        (if (not expected)
            (ada-internal-error "extension aggregate needs a type")
            (eval-extension-aggregate (cadr expr) (caddr expr) expected env)))
       ((aggregate)
        (if expected
            (eval-aggregate (cadr expr) expected env)
            (ada-internal-error
             (string-append "aggregate requires a known type in "
                            (display-to-string *current-stmt*)))))
       ((range)
        (list 'range
              (eval-expr (cadr expr) env)
              (eval-expr (caddr expr) env)))
       (else (ada-internal-error (string-append "unknown expression: " (display-to-string expr))))))))

(define (procedure-callable-nullary? proc)
  (and (procedure-value? proc)
       (procedure-return proc)
       (let loop ((ps (procedure-params proc)))
         (or (null? ps)
             (and (cadddr (car ps)) (loop (cdr ps)))))))

(define (nullary-function-call proc env)
  (cond
    ((procedure-callable-nullary? proc)
     (eval-procedure-call proc '() env))
    ((overload-set? proc)
     (let* ((candidates
             (let loop ((ps (overload-set-procs proc)) (acc '()))
               (cond ((null? ps) (reverse acc))
                     ((procedure-callable-nullary? (car ps))
                      (loop (cdr ps) (cons (car ps) acc)))
                     (else (loop (cdr ps) acc)))))
            (complete
             (let loop ((ps candidates) (acc '()))
               (cond ((null? ps) (reverse acc))
                     ((procedure-forward? (car ps)) (loop (cdr ps) acc))
                     (else (loop (cdr ps) (cons (car ps) acc)))))))
       (cond ((null? candidates) proc)
             ((null? complete)
              (eval-procedure-call (car candidates) '() env))
             (else (eval-procedure-call (choose-complete-procedure complete)
                                        '() env)))))
    (else proc)))

(define (eval-name name env)
  (let ((location (lookup-object name env)))
    (if location
        (location-get location)
        (let ((proc (lookup-proc name env)))
          (if proc
              (nullary-function-call proc env)
              (let ((type (lookup-type name env)))
                (if type
                    type
                    (ada-internal-error
                     (string-append "undeclared identifier "
                                    (symbol->string name)
                                    " in " (display-to-string *current-stmt*))))))))))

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
            ((lookup-proc full env)
             (nullary-function-call (lookup-proc full env) env))
            ((lookup-type full env) (lookup-type full env))
            (else
             (let ((base (eval-expr (cadr expr) env)))
               (cond
                 ((protected-value? base)
                  (protected-select base (caddr expr) env))
                 ((access-value? base)
                  (let ((target (dereference-access base)))
                    (cond
                      ((eq? (caddr expr) 'all) target)
                      ((protected-value? target)
                       (protected-select target (caddr expr) env))
                      ((record-value? target)
                       (location-get
                        (record-field-location target (caddr expr))))
                      (else
                       (ada-internal-error
                        "access target has no such component")))))
                 ((record-value? base)
                  (location-get
                   (record-field-location base (caddr expr))))
                 (else
                  (ada-internal-error
                   (string-append "cannot select component "
                                  (symbol->string (caddr expr))))))))))
        (let ((base (eval-expr (cadr expr) env)))
          (cond
            ((protected-value? base)
             (protected-select base (caddr expr) env))
            ((access-value? base)
             (let ((target (dereference-access base)))
               (cond
                 ((eq? (caddr expr) 'all) target)
                 ((protected-value? target)
                  (protected-select target (caddr expr) env))
                 ((record-value? target)
                  (location-get
                   (record-field-location target (caddr expr))))
                 (else
                  (ada-internal-error
                   "access target has no such component")))))
            ((record-value? base)
             (location-get (record-field-location base (caddr expr))))
            (else
             (ada-internal-error "selection requires a record value")))))))

(define (accept-parameters entries name)
  (let ((entry (let loop ((es entries))
                 (cond ((null? es) #f)
                       ((eq? (caar es) name) (car es))
                       (else (loop (cdr es)))))))
    (and entry (cadddr entry))))

(define (task-accept-matches? stmt env entry-name call-index)
  (let ((accept-name (list-ref stmt 1))
        (accept-index (list-ref stmt 2)))
    (and (eq? accept-name entry-name)
         (if accept-index
             (let ((value (eval-expr accept-index env)))
               (or (not call-index) (equal? value call-index)))
             #t))))

(define (yield-current-task!)
  (call/cc
   (lambda (k)
     (task-value-set-resume! *current-task* k)
     (if (not (memq *current-task* *suspended-tasks*))
         (set! *suspended-tasks* (cons *current-task* *suspended-tasks*)))
     (*task-return* 'yielded))))

(define (start-task! task)
  (if (or (task-value-done? task) (task-value-resume task))
      task
      (let* ((type (task-value-type task))
             (body-entry (assq (type-name type) *task-bodies*))
             (body-info (and body-entry (cdr body-entry)))
             (decls (and body-info (vector-ref body-info 0)))
             (body (and body-info (vector-ref body-info 1))))
        (if (not body)
            (ada-internal-error "task body is not defined"))
        (call/cc
         (lambda (caller)
           (set! *task-return* caller)
           (set! *current-task* task)
           (set! *current-task-entry* (list #f #f '() #f))
           (let* ((frame (make-frame))
                  (task-env (cons frame (vector-ref body-info 2))))
             (task-value-set-frame! task frame)
             (exec-declarations decls task-env)
             (let ((signal (execute-body body task-env)))
               (when (eq? signal 'normal)
                 (task-value-set-done! task #t))
               ((*task-return*) 'done))))))))

(define (resume-suspended-tasks! . exclude)
  (let ((tasks (reverse *suspended-tasks*))
        (excluded '())
        (saved-task *current-task*)
        (saved-return *task-return*))
    (set! *suspended-tasks* '())
    (for-each
     (lambda (task)
       (if (memq task exclude)
           (set! excluded (cons task excluded))
           (let ((resume (task-value-resume task)))
             (when (and resume (not (task-value-done? task)))
               (task-value-set-resume! task #f)
               (set! *current-task* task)
               (set! *current-task-entry* (list #f #f '() #f))
               (call/cc
                (lambda (caller)
                  (set! *task-return* caller)
                  (resume 'resume)))))))
     tasks)
    (set! *suspended-tasks*
          (append excluded *suspended-tasks*))
    (set! *current-task* saved-task)
    (set! *task-return* saved-return)))

(define (protected-body-operations key)
  (let ((entry (assq key *protected-bodies*)))
    (and entry (cdr entry))))

(define (make-protected-method-frame obj)
  (let* ((type (protected-value-type obj))
         (key (type-name type))
         (components (protected-value-frame obj))
         (frame (make-frame))
         (ops (or (protected-body-operations key) '())))
    (for-each
     (lambda (info)
       (let* ((proc (cadr info))
              (env (cons frame
                         (cons components (procedure-env proc)))))
         (define-proc! (car info)
                       (make-procedure (procedure-name proc)
                                       (procedure-params proc)
                                       (procedure-return proc)
                                       (procedure-decls proc)
                                       (procedure-body proc)
                                       env)
                       (list frame))))
     ops)
    frame))

(define (call-protected-operation obj op-name arg-asts caller-env)
  (let* ((type (protected-value-type obj))
         (key (type-name type))
         (info (protected-operation-info key op-name)))
    (if (not info)
        (ada-internal-error
         (string-append "unknown protected operation "
                        (symbol->string op-name))))
    (let* ((proc (cadr info))
           (condition (caddr info))
           (components (protected-value-frame obj))
           (methods (make-protected-method-frame obj))
           (env (cons methods
                      (cons components (procedure-env proc))))
           (target (make-procedure (procedure-name proc)
                                   (procedure-params proc)
                                   (procedure-return proc)
                                   (procedure-decls proc)
                                   (procedure-body proc)
                                   env)))
      (let loop ()
        (if (or (not condition) (eval-expr condition env))
            (call-closure target arg-asts caller-env)
            (if *current-task*
                (begin (yield-current-task!) (loop))
                (raise-program-error!
                 (string-append "protected entry barrier closed for "
                                (symbol->string op-name)))))))))

(define (protected-select base name env)
  (if (protected-operation-info (type-name (protected-value-type base))
                                name)
      (call-protected-operation base name '() env)
      (ada-internal-error
       (string-append "no protected operation "
                      (symbol->string name)))))

(define (protected-application-info base-expr env)
  (and (pair? base-expr)
       (eq? (car base-expr) 'select)
       (let ((value (guard (e (#t #f))
                      (eval-expr (cadr base-expr) env))))
         (let ((value (if (access-value? value)
                          (dereference-access value)
                          value)))
           (and (protected-value? value)
                (list value (caddr base-expr)))))))

(define (call-task-entry task entry-name index args caller-env)
  (let* ((type (task-value-type task))
         (body-entry (assq (type-name type) *task-bodies*))
         (body-info (and body-entry (cdr body-entry)))
         (decls (and body-info (vector-ref body-info 0)))
         (body (and body-info (vector-ref body-info 1))))
    (if (not body)
        (ada-internal-error "task body is not defined"))
    (if (task-value-done? task)
        (ada-internal-error "entry call on terminated task"))
    (set! *suspended-tasks* (remove-eq task *suspended-tasks*))
    (call/cc
     (lambda (caller)
       (set! *task-return* caller)
       (set! *current-task* task)
       (set! *current-task-entry* (list entry-name index args caller-env))
       (let ((resume (task-value-resume task)))
         (if resume
             (begin
               (task-value-set-resume! task #f)
               (resume 'resume))
             (let* ((frame (make-frame))
                    (task-env (cons frame (vector-ref body-info 2))))
               (task-value-set-frame! task frame)
               (exec-declarations decls task-env)
               (let ((signal (execute-body body task-env)))
                 (task-value-set-done! task #t)
                 (if (not (eq? signal 'normal))
                     (ada-internal-error
                      "invalid control signal in task body"))
                 ((*task-return*) 'done)))))))
    (resume-suspended-tasks! task)))

(define (execute-accept-stmt stmt env)
  (if (not *current-task-entry*)
      (ada-internal-error "accept outside a task entry call"))
  (let ((name (list-ref stmt 1))
        (index (list-ref stmt 2))
        (call-name (car *current-task-entry*))
        (call-index (cadr *current-task-entry*))
        (args (caddr *current-task-entry*))
        (caller-env (cadddr *current-task-entry*))
        (task-frame (task-value-frame *current-task*)))
    (let loop ()
      (let ((call-name (car *current-task-entry*))
            (call-index (cadr *current-task-entry*))
            (args (caddr *current-task-entry*))
            (caller-env (cadddr *current-task-entry*)))
        (cond
          ((not call-name)
           (yield-current-task!)
           (loop))
          ((not (and (eq? name call-name)
                     (if index
                         (let ((value (eval-expr index env)))
                           (or (not call-index) (equal? value call-index)))
                         #t)))
           'normal)
          (else
           (let* ((raw-params (list-ref stmt 3))
                  (params
                   (map (lambda (p)
                          (list (car p) (cadr p)
                                (resolve-type-spec (caddr p) env)
                                (cadddr p)))
                        raw-params))
                  (proc (make-procedure name params #f '() '() env)))
             (bind-arguments! proc args caller-env task-frame)
             (let ((signal (execute-body (list-ref stmt 4) env)))
               (yield-current-task!)
               signal))))))))

(define (ast-contains-task-wait? expr)
  (cond
    ((null? expr) #f)
    ((not (pair? expr)) #f)
    ((memq (car expr) '(accept-stmt select-stmt)) #t)
    (else (or (ast-contains-task-wait? (car expr))
              (ast-contains-task-wait? (cdr expr))))))

(define (activate-task! task)
  (if (not (memq task *activated-tasks*))
      (begin
        (set! *activated-tasks* (cons task *activated-tasks*))
        (let* ((type (task-value-type task))
               (body-entry (assq (type-name type) *task-bodies*)))
          (when body-entry
            (let* ((info (cdr body-entry))
                   (decls (vector-ref info 0))
                   (body (vector-ref info 1))
                   (env (vector-ref info 2)))
              (when (not (ast-contains-task-wait? body))
                (let ((task-env (cons (make-frame) env)))
                  (exec-declarations decls task-env)
                  (execute-body body task-env)
                  (task-value-set-done! task #t)))))))))

(define (activate-tasks-in-frame! frame)
  (for-each
   (lambda (entry)
     (let ((location (cdr entry)))
       (when (task-value? (location-get location))
         (activate-task! (location-get location)))))
   (frame-slot frame 0)))

(define (find-primitive-operation name type env)
  (let* ((visible (lookup-proc name env))
         (procs (append
                 (if visible
                     (if (overload-set? visible)
                         (overload-set-procs visible)
                         (list visible))
                     '())
                 (let loop ((frames (append env (map cdr *package-frames*)))
                            (acc '()))
                   (cond
                     ((null? frames) (reverse acc))
                     (else
                      (let ((entry (assq name (frame-slot (car frames) 2))))
                        (if entry
                            (let ((value (cdr entry)))
                              (loop (cdr frames)
                                    (append acc
                                            (if (overload-set? value)
                                                (overload-set-procs value)
                                                (list value)))))
                            (loop (cdr frames) acc)))))))))
    (let loop ((ps procs) (best #f) (best-distance 1000))
      (cond
        ((null? ps) best)
        ((and (procedure-value? (car ps))
              (pair? (procedure-params (car ps)))
              (record-type? (caddr (car (procedure-params (car ps)))))
              (record-descendant-of?
               type (type-name (caddr (car (procedure-params (car ps)))))))
         (let ((distance (tagged-distance
                          type (type-name (caddr (car (procedure-params (car ps))))))))
           (if (and distance (< distance best-distance))
               (loop (cdr ps) (car ps) distance)
               (loop (cdr ps) best best-distance))))
        (else (loop (cdr ps) best best-distance))))))

(define (call-controlled-operation! name type object-name env)
  (let ((proc (find-primitive-operation name type env)))
    (when proc
      (call-closure proc
                    (list (list 'pos (list 'name object-name)))
                    env))))

(define (adjustable-controlled-type? type)
  (and (record-type? type)
       (record-descendant-of? type 'controlled)))

(define (call-primitive-on-location! name type location env)
  (let ((proc (find-primitive-operation name type env)))

    (when proc
      (let* ((params (procedure-params proc))
             (frame (make-frame))
             (call-env (cons frame (procedure-env proc)))
             (saved-return *return-type*)
             (saved-stack *call-stack*))
        (when (pair? params)
          (define-object! (car (car params)) location (list frame)))
        (set! *call-stack* (cons (procedure-name proc) saved-stack))
        (exec-declarations (procedure-decls proc) call-env)
        (set! *return-type* (procedure-return proc))
        (let ((signal (execute-body (procedure-body proc) call-env)))
          (set! *return-type* saved-return)
          (set! *call-stack* saved-stack)
          (if (not (eq? signal 'normal))
              (ada-internal-error "invalid control signal in controlled op")))))))

(define (controlled-tree-operation! operation type location env)
  (let ((value (location-get location)))
    (cond
      ((and (record-type? type) (record-value? value))
       (for-each
        (lambda (field)
          (let* ((name (car field))
                 (ftype (cadr field))
                 (entry (assq name (record-value-fields value))))
            (when entry
              (controlled-tree-operation! operation ftype (cdr entry) env))))
        (record-fields type))
       (when (and (controlled-type? type)
                  (or (not (eq? operation 'adjust))
                      (adjustable-controlled-type? type)))
         (call-primitive-on-location! operation type location env)))
      ((and (array-type? type) (array-value? value))
       (let* ((elems (array-value-elems value))
              (elem-type (array-element-type type))
              (n (vector-length elems)))
         (let loop ((i 0))
           (when (< i n)
             (let ((element-location
                    (make-location
                     elem-type #t
                     (lambda () (vector-ref elems i))
                     (lambda (v) (vector-set! elems i v)))))
               (controlled-tree-operation! operation elem-type
                                           element-location env))
             (loop (+ i 1)))))))))

(define (finalize-controlled-objects!)
  (for-each
   (lambda (entry)
     (let* ((type (car entry))
            (name (cadr entry))
            (env (caddr entry))
            (location (lookup-object name env)))
       (when location
         (controlled-tree-operation! 'finalize type location env))))
   *controlled-objects*))

(define (finalize-controlled-in-frame! frame)
  (let ((remaining
         (let loop ((entries *controlled-objects*) (keep '()))
           (cond
             ((null? entries) (reverse keep))
             ((eq? (cadddr (car entries)) frame)
              (let* ((entry (car entries))
                     (type (car entry))
                     (name (cadr entry))
                     (env (caddr entry))
                     (location (lookup-object name env)))
                (when location
                  (controlled-tree-operation! 'finalize type location env)))
              (loop (cdr entries) keep))
             (else (loop (cdr entries) (cons (car entries) keep)))))))
    (set! *controlled-objects* remaining)))

(define (execute-select-stmt stmt env)
  (let loop ((alts (cadr stmt)))
    (cond
      ((null? alts) 'normal)
      ((eq? (caar alts) 'terminate-alt)
       (if (and *current-task* (not (car *current-task-entry*)))
           (begin
             (yield-current-task!)
             (execute-select-stmt stmt env))
           'normal))
      ((eq? (caar alts) 'delay-alt)
       (loop (cdr alts)))
      ((and (eq? (caar alts) 'accept-stmt)
            (task-accept-matches? (car alts) env
                                  (car *current-task-entry*)
                                  (cadr *current-task-entry*)))
       (execute-accept-stmt (car alts) env))
      (else (loop (cdr alts))))))

(define (task-value-from-value value)
  (cond ((task-value? value) value)
        ((and (access-value? value) (not (null-access? value)))
         (task-value-from-value (location-get (access-value-cell value))))
        (else #f)))

(define (task-entry-call-info base-expr args env)
  (guard (e (#t #f))
  (cond
    ((and (pair? base-expr) (eq? (car base-expr) 'select))
     (let ((task (task-value-from-value
                  (eval-expr (cadr base-expr) env))))
       (and task (list task (caddr base-expr) #f args))))
    ((and (pair? base-expr) (eq? (car base-expr) 'apply)
          (pair? (cadr base-expr))
          (eq? (car (cadr base-expr)) 'select))
     (let* ((inner (cadr base-expr))
            (task (task-value-from-value (eval-expr (cadr inner) env)))
            (index-values (eval-positional-values (caddr base-expr) env)))
       (and task
            (list task (caddr inner) (and (pair? index-values)
                                          (car index-values))
                  args))))
    (else #f))))

(define (dotted-operator-suffix name)
  (let ((text (symbol->string name)))
    (let loop ((ops '("=" "/=" "<" "<=" ">" ">=" "+" "-" "*" "/" "**" "&")))
      (cond ((null? ops) #f)
            ((string-suffix? (string-append "." (car ops)) text)
             (string->symbol (car ops)))
            (else (loop (cdr ops)))))))

(define (eval-apply expr env)
  (let* ((base-expr (cadr expr))
         (args (caddr expr))
         (full (dotted-name base-expr))
         (protected-info (protected-application-info base-expr env))
         (task-info (task-entry-call-info base-expr args env)))
    (cond
      (protected-info
       (call-protected-operation (car protected-info)
                                 (cadr protected-info) args env))
      (task-info
        (call-task-entry (car task-info) (cadr task-info)
                         (caddr task-info) (cadddr task-info) env))
      (else
    (letrec
        ((call-object
          (lambda (value)
            (cond
              ((array-value? value) (eval-index value args env))
              ((string? value) (eval-string-index value args env))
              ((access-value? value)
               (call-object (dereference-access value)))
              ((vector? value) (eval-procedure-call value args env))
              (else
               (ada-internal-error "value is not callable"))))))
    (let ((location (and full (lookup-object full env))))
      (cond
        ((and full (lookup-proc full env) (pair? args))
         (eval-procedure-call (lookup-proc full env) args env))
        (location (call-object (location-get location)))
        ((and full (lookup-proc full env))
         (eval-procedure-call (lookup-proc full env) args env))
        ((and full (lookup-type full env))
         (eval-conversion (lookup-type full env) args env))
        ((and full (dotted-operator-suffix full)
              (not (any (lambda (a) (not (memq (car a) '(pos named)))) args)))
         (let* ((op (dotted-operator-suffix full))
                (exprs (map (lambda (a)
                              (if (eq? (car a) 'named) (caddr a) (cadr a)))
                            args)))
           (case (length exprs)
             ((1) (eval-unary op (eval-expr (car exprs) env)))
             ((2) (eval-binary op (car exprs) (cadr exprs) env))
             (else (ada-internal-error "unsupported operator arity")))))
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
            (let ((base-object (eval-expr (cadr base-expr) env)))
              (cond
                ((task-value? base-object)
                 (call-task-entry base-object (caddr base-expr) args env))
                (else
              (let ((base (eval-expr base-expr env)))
              (cond
                ((array-value? base) (eval-index base args env))
                ((string? base) (eval-string-index base args env))
                ((record-value? base)
                 (ada-internal-error "record indexing is not supported"))
                ((or (vector? base) (builtin? base))
                 (eval-procedure-call base args env))
                (else (ada-internal-error "value is not callable"))))))))
           (else
            (call-object (eval-expr base-expr env))))))))))))

(define (eval-positional-values args env)
  (map (lambda (assoc)
         (case (car assoc)
           ((base)
       (cond
         ((enum-type? base)
          (make-enum-type (enum-base-name base) (enum-literals base)))
         ((scalar-type? base)
          (if (eq? (scalar-base base) 'float)
              (make-scalar-float-full
               (scalar-base base)
               (scalar-base-low base) (scalar-base-high base)
               (scalar-base-low base) (scalar-base-high base)
               (scalar-base-digits base) (scalar-base-digits base)
               (scalar-base-delta base) (scalar-base-delta base))
              (make-scalar-type-constrained
               (scalar-base base) (scalar-base base)
               (scalar-base-low base) (scalar-base-high base)
               (scalar-base-low base) (scalar-base-high base))))
         ((or (array-type? base) (record-type? base) (string-type? base))
          base)
         (else (ada-internal-error "'Base requires a type"))))
      ((value)
       (let ((text (attribute-argument base arg-exprs env)))
         (if (not (string? text))
             (ada-internal-error "'Value requires a string"))
         (cond
           ((enum-type? base)
            (let loop ((literals (enum-literals base)) (i 0))
              (cond ((null? literals)
                     (raise-constraint! "no enumeration literal for value"))
                    ((and (symbol? (car literals))
                          (string-ci=? text (symbol->string (car literals))))
                     (make-enum-value base i))
                    ((and (char? (car literals))
                          (or (string-ci=? text (string (car literals)))
                              (string-ci=? text (ada-character-image (car literals)))))
                     (make-enum-value base i))
                    (else (loop (cdr literals) (+ i 1))))))
           ((and (scalar-type? base) (eq? (scalar-base base) 'integer))
            (let ((n (string->number text)))
              (if (exact-integer-value? n)
                  n
                  (raise-constraint! "invalid integer value"))))
           ((and (scalar-type? base) (eq? (scalar-base base) 'boolean))
            (cond ((string-ci=? text "true") #t)
                  ((string-ci=? text "false") #f)
                  (else (raise-constraint! "invalid Boolean value"))))
           ((and (scalar-type? base) (eq? (scalar-base base) 'float))
            (let ((n (string->number text)))
              (if (number-value? n) (inexact n)
                  (raise-constraint! "invalid float value"))))
           (else (ada-internal-error "unsupported 'Value")))))
      ((machine_emax) 1024)
      ((machine_emin) -1022)
      ((machine_mantissa) 53)
      ((machine_overflows) #f)
      ((machine_radix) 2)
      ((machine_rounds) #t)
      ((machine_rounding)
       (inexact (round (attribute-argument base arg-exprs env))))
      ((delta) (or (scalar-delta base) 0.0))
      ((small) (or (scalar-delta base) 0.0))
      ((fore) (if (scalar-type? base)
                  (decimal-fore (scalar-low base) (scalar-high base))
                  0))
      ((aft) (if (scalar-type? base)
                 (decimal-aft (scalar-delta base))
                 0))
      ((digits)
       (if (and (scalar-type? base) (eq? (scalar-base base) 'float))
           (or (scalar-digits base) 6)
           (ada-internal-error "'Digits requires a floating type")))
      ((width)
       (cond
         ((enum-type? base)
          (let loop ((i (enum-low base)) (best 0))
            (if (> i (enum-high base))
                best
                (loop (+ i 1)
                      (max best
                           (string-length
                            (ada-image (make-enum-value base i) #f)))))))
         ((scalar-type? base)
          (case (scalar-base base)
            ((boolean)
             (max (string-length (ada-image (scalar-low base) #f))
                  (string-length (ada-image (scalar-high base) #f))))
            ((integer)
             (max (string-length (ada-integer-image
                                  (or (scalar-low base) 0)))
                  (string-length (ada-integer-image
                                  (or (scalar-high base) 0)))))
            ((character)
             (max (string-length (ada-character-image
                                  (or (scalar-low base) (integer->char 0))))
                  (string-length (ada-character-image
                                  (or (scalar-high base) (integer->char 255))))))
            (else 0)))
         ((or (array-type? base) (record-type? base))
          (string-length (ada-image (default-value base) #f)))
         (else (string-length (ada-image base #f)))))
      ((size)
       (if (or (scalar-type? base) (enum-type? base)
               (array-type? base) (record-type? base)
               (string-type? base) (access-type? base))
           (type-size-bits base)
           (value-size-bits base)))
      ((component_size)
       (if (and (array-type? base))
           (type-size-bits (array-element-type base))
           (ada-internal-error "'Component_Size requires an array type")))
      ((callable)
       (let ((task (task-value-from-value base)))
         (cond
           (task (not (task-value-done? task)))
           ((procedure-value? base) #t)
           (else #f))))
      ((terminated)
       (let ((task (task-value-from-value base)))
         (and task (task-value-done? task) #t)))
      ((constrained)
       (cond
         ((record-value? base) (record-value-constrained? base))
         ((array-type? base)
          (not (any (lambda (d) (or (not (cadr d)) (not (caddr d))))
                    (array-type-dims base))))
         ((record-type? base)
          (or (not (discriminated-record-type? base))
              (pair? (record-constraints base))))
         ((string-type? base) (and (string-high base) #t))
         (else #t)))
      ((alignment)
       64)
      ((storage_size)
       0)
      ((access)
       (let* ((raw (eval-attribute-base base-expr env))
              (value (or (sole-procedure-value raw) raw)))
         (if (not (or (procedure-value? value) (builtin? value)))
             (ada-internal-error "'Access requires a subprogram"))
         (make-access-value
          (make-access-type (fresh-anonymous-type-name) #f)
          (make-cell #f #t value))))
      ((address)
       0)
      ((position)
       0)
      ((first_bit)
       0)
      ((last_bit)
       (max 0 (- (value-size-bits base) 1)))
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
  (let ((values (eval-positional-values args env))
        (dims (array-value-dims array)))
    (cond
      ((and (= (length dims) 1)
            (= (length values) 1)
            (pair? (car values))
            (eq? (car (car values)) 'range))
       (let* ((range-value (car values))
              (low (cadr range-value))
              (high (caddr range-value))
              (n (max 0 (+ (- high low) 1)))
              (elems (make-vector n)))
         (let loop ((i 0))
           (when (< i n)
             (vector-set! elems i
                          (eval-array-index-value array (+ low i) "array slice"))
             (loop (+ i 1))))
         (make-array-value (array-value-type array) low high elems)))
      ((= (length values) (length dims))
       (vector-ref (array-value-elems array)
                   (array-index-offset array values "array index")))
      (else (ada-internal-error "wrong number of array indexes")))))

(define (eval-string-index string args env)
  (let* ((values (eval-positional-values args env))
         (base (string-lower-bound string))
         (last (+ base (string-length string) -1)))
    (if (not (= (length values) 1))
        (ada-internal-error "one string index is supported"))
    (let ((index (car values)))
      (if (and (pair? index) (eq? (car index) 'range))
          (let ((low (cadr index)) (high (caddr index)))
            (cond
              ((< high (- low 1))
               (raise-constraint! "string slice out of range"))
              ((= high (- low 1))
               (if (or (< low base) (> low (+ last 1)))
                   (raise-constraint! "string slice out of range")
                   (let ((result ""))
                     (register-string-lower-bound! result low)
                     (register-string-upper-bound! result high)
                     result)))
              ((or (< low base) (> high last))
               (raise-constraint! "string slice out of range"))
              (else
               (let ((result (substring string (- low base)
                                        (+ 1 (- high base)))))
                 (register-string-lower-bound! result low)
                 result))))
          (begin
            (if (or (< index base) (> index last))
                (raise-constraint! "string index out of range"))
            (string-ref string (- index base)))))))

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
                (require-type type (exact (round value)) "conversion"))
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
        ((record-type? type)
         (if (not (record-value? value))
             (ada-internal-error "cannot convert to record type")
             (let ((result
                    (make-record-value
                     type
                     (map (lambda (entry)
                            (cons (car entry)
                                  (make-cell (location-type (cdr entry)) #t
                                             (location-get (cdr entry)))))
                          (record-value-fields value)))))
               (record-value-set-tag! result (record-value-tag value))
               result)))
        ((access-type? type)
         (if (not (access-value? value))
             (ada-internal-error "cannot convert to access type")
             (if (null-access? value)
                 (null-access)
                 (make-access-value type (access-value-cell value)))))
        ((array-type? type)
         (if (not (array-value? value))
             (ada-internal-error "cannot convert to array type")
             (make-array-value-dims type
                                    (array-value-dims value)
                                    (array-value-elems value))))
        (else (ada-internal-error "unsupported type conversion"))))))

(define (eval-args-values args env)
  (map (lambda (assoc)
         (cond
           ((eq? (car assoc) 'pos) (eval-expr (cadr assoc) env))
           ((eq? (car assoc) 'named) (eval-expr (caddr assoc) env))
           (else (ada-internal-error (string-append "invalid argument association " (display-to-string assoc))))))
       args))

(define (matching-overloads proc args)
  (let loop ((ps (overload-set-procs proc)) (acc '()))
    (cond ((null? ps) (reverse acc))
          ((= (length (procedure-params (car ps))) (length args))
           (loop (cdr ps) (cons (car ps) acc)))
          (else (loop (cdr ps) acc)))))

(define (maybe-eval-for-overload expr env)
  (guard (e (#t (list 'unknown)))
    (eval-expr expr env)))

(define (overload-type-match? proc arg-asts env)
  (let loop ((ps (procedure-params proc)) (as arg-asts))
    (cond ((null? as) #t)
          ((null? ps) #f)
          ((not (eq? (caar as) 'pos)) #t)
          (else
           (let ((value (maybe-eval-for-overload (car (cdar as)) env)))
             (if (and (pair? value) (eq? (car value) 'unknown))
                 (loop (cdr ps) (cdr as))
                 (and (type-accepts? (caddr (car ps)) value)
                      (loop (cdr ps) (cdr as)))))))))

(define (tagged-distance type base-name)
  (let loop ((name (type-name type)) (distance 0))
    (cond ((eq? name base-name) distance)
          ((tagged-type-parent name)
           (loop (tagged-type-parent name) (+ distance 1)))
          (else #f))))

(define (overload-argument-score param value)
  (cond
    ((and (record-value? value) (class-wide-type? param)) 1)
    ((and (record-value? value) (record-type? param))
     (let ((distance (tagged-distance (record-value-type value)
                                      (type-name param))))
       (if distance (- 100 (* distance 10)) 0)))
    ((and (scalar-type? param) (char? value)
          (eq? (scalar-base param) 'character)) 6)
    ((and (enum-type? param) (enum-value? value)) 5)
    ((and (scalar-type? param) (boolean-value? value)
          (eq? (scalar-base param) 'boolean)) 5)
    ((and (scalar-type? param) (number-value? value)) 4)
    ((and (string-type? param) (string? value)) 5)
    ((and (string-type? param) (char? value)) 1)
    ((and (array-type? param) (array-value? value)) 4)
    (else 0)))

(define (overload-score proc args env)
  (let ((params (procedure-params proc)))
    (let loop ((as args) (pos 0) (score 0))
      (cond
        ((null? as) score)
        ((eq? (caar as) 'named)
         (let* ((name (cadr (car as)))
                (entry (let find ((ps params))
                         (cond ((null? ps) #f)
                               ((eq? (caar ps) name) (car ps))
                               (else (find (cdr ps)))))))
           (if entry
               (let ((value
                      (maybe-eval-for-overload (caddr (car as)) env)))
                 (if (and (pair? value) (eq? (car value) 'unknown))
                     (loop (cdr as) pos score)
                     (loop (cdr as) pos
                           (+ score
                              (overload-argument-score
                               (caddr entry) value)))))
               (loop (cdr as) pos (- score 1000)))))
        ((eq? (caar as) 'pos)
         (let ((param (if (< pos (length params))
                          (list-ref params pos)
                          #f))
               (value (maybe-eval-for-overload (car (cdar as)) env)))
           (loop (cdr as) (+ pos 1)
                 (if (or (not param)
                         (and (pair? value)
                              (eq? (car value) 'unknown)))
                     score
                     (+ score
                        (overload-argument-score
                         (caddr param) value))))))
        (else (loop (cdr as) pos score))))))

(define (select-overload proc args env)
  (let* ((matching (matching-overloads proc args))
         (typed (let loop ((ps matching) (acc '()))
                  (cond ((null? ps) (reverse acc))
                        ((overload-type-match? (car ps) args env)
                         (loop (cdr ps) (cons (car ps) acc)))
                        (else (loop (cdr ps) acc)))))
         (matching (if (null? typed) matching typed))
         (complete
          (let loop ((ps matching) (acc '()))
            (cond ((null? ps) (reverse acc))
                  ((procedure-forward? (car ps)) (loop (cdr ps) acc))
                  (else (loop (cdr ps) (cons (car ps) acc)))))))
    (cond
      ((null? matching) (ada-internal-error "no matching overload for call"))
      ((null? complete) (car matching))
      (else
       (let* ((scored (map (lambda (p)
                             (cons (overload-score p args env) p))
                           complete))
              (best (apply max (map car scored)))
              (best-procs (map cdr
                               (let loop ((ss scored) (acc '()))
                                 (cond ((null? ss) (reverse acc))
                                       ((= (car (car ss)) best)
                                        (loop (cdr ss) (cons (car ss) acc)))
                                       (else (loop (cdr ss) acc))))))
              (chosen (choose-complete-procedure best-procs)))
         chosen)))))

(define (dispatch-augmentation-allowed? name args env)
  (and (symbol? name)
       (not (memq (symbol->string name)
                  '("=" "/=" "<" "<=" ">" ">=" "+" "-" "*" "/" "**" "&")))
       (let loop ((as args))
         (cond
           ((null? as) #f)
           ((not (eq? (caar as) 'pos)) (loop (cdr as)))
           (else
            (let ((type (infer-expression-type (car (cdar as)) env)))
              (if (and type
                       (or (record-type? type)
                           (class-wide-type? type)
                           (task-type? type)))
                  #t
                  (loop (cdr as)))))))))

(define (all-procedures-named name env)
  (let loop ((frames (append env (map cdr *package-frames*))) (acc '()))
    (cond
      ((null? frames)
       (reverse acc))
      (else
       (let ((entry (assq name (frame-slot (car frames) 2))))
         (if entry
             (let ((value (cdr entry)))
               (loop (cdr frames)
                     (append acc
                             (if (overload-set? value)
                                 (overload-set-procs value)
                                 (list value)))))
             (loop (cdr frames) acc)))))))

(define (dispatch-candidates all base-proc)
  (let loop ((ps all) (acc '()))
    (cond ((null? ps) (reverse acc))
          ((and (procedure-value? (car ps))
                (or (eq? (car ps) base-proc)
                    (procedure-primitive? (car ps))))
           (loop (cdr ps) (cons (car ps) acc)))
          (else (loop (cdr ps) acc)))))

(define (string-token-range source set membership)
  (let* ((low (string-lower-bound source))
         (n (string-length source))
         (inside? (not (eq? membership 'outside))))
    (let loop ((i 0))
      (cond
        ((>= i n) (values low (- low 1)))
        ((eq? (string-character-in-set? (string-ref source i) set) inside?)
         (let extend ((j (+ i 1)))
           (if (and (< j n)
                    (eq? (string-character-in-set? (string-ref source j) set)
                         inside?))
               (extend (+ j 1))
               (values (+ low i) (+ low j -1)))))
        (else (loop (+ i 1)))))))

(define (execute-find-token args env)
  (let* ((source (eval-expr (assoc-value-expr (list-ref args 0)) env))
         (set (eval-expr (assoc-value-expr (list-ref args 1)) env))
         (test-value (eval-expr (assoc-value-expr (list-ref args 2)) env))
         (membership
          (if (and (enum-value? test-value)
                   (= (enum-value-index test-value) 1))
              'outside 'inside))
         (start-location (eval-lvalue (assoc-value-expr (list-ref args 3)) env))
         (stop-location (eval-lvalue (assoc-value-expr (list-ref args 4)) env)))
    (when (<= (string-lower-bound source) 0)
      (raise-constraint! "Find_Token Source'First must be positive"))
    (call-with-values
     (lambda () (string-token-range source set membership))
     (lambda (start stop)
       (location-set! start-location start)
       (location-set! stop-location stop)))
    #f))

(define (execute-bounded-find-token args env)
  (let* ((source-value (eval-expr (assoc-value-expr (list-ref args 0)) env))
         (source (if (bounded-value? source-value)
                     (bounded-text source-value)
                     source-value))
         (set (eval-expr (assoc-value-expr (list-ref args 1)) env))
         (test-value (eval-expr (assoc-value-expr (list-ref args 2)) env))
         (membership
          (if (and (enum-value? test-value)
                   (= (enum-value-index test-value) 1))
              'outside 'inside))
         (start-location (eval-lvalue (assoc-value-expr (list-ref args 3)) env))
         (stop-location (eval-lvalue (assoc-value-expr (list-ref args 4)) env)))
    (call-with-values
     (lambda () (string-token-range source set membership))
     (lambda (start stop)
       (location-set! start-location start)
       (location-set! stop-location stop)))
    #f))

(define (execute-unbounded-find-token args env)
  (let* ((source-value (eval-expr (assoc-value-expr (list-ref args 0)) env))
         (source (if (unbounded-value? source-value)
                     (unbounded-text source-value)
                     source-value))
         (set (eval-expr (assoc-value-expr (list-ref args 1)) env))
         (test-value (eval-expr (assoc-value-expr (list-ref args 2)) env))
         (membership
          (if (and (enum-value? test-value)
                   (= (enum-value-index test-value) 1))
              'outside 'inside))
         (start-location (eval-lvalue (assoc-value-expr (list-ref args 3)) env))
         (stop-location (eval-lvalue (assoc-value-expr (list-ref args 4)) env)))
    (call-with-values
     (lambda () (string-token-range source set membership))
     (lambda (start stop)
       (location-set! start-location start)
       (location-set! stop-location stop)))
    #f))

(define (choose-builtin-overload procs args env)
  (let* ((first-ast (and (pair? args) (assoc-value-expr (car args))))
         (first (and first-ast (maybe-eval-for-overload first-ast env))))
    (cond
      ((bounded-value? first)
       (let ((max (bounded-max first)))
         (or (let loop ((ps procs))
               (cond ((null? ps) #f)
                     ((and (builtin? (car ps))
                           (equal? (builtin-bounded-max (car ps)) max))
                      (car ps))
                     (else (loop (cdr ps)))))
             (car procs))))
      ((or (string? first) (char? first))
       (let ((length (if (char? first) 1 (string-length first))))
         (let loop ((ps procs) (best #f) (best-max #f))
           (cond
             ((null? ps)
              (or best (car procs)))
             ((and (builtin? (car ps))
                   (builtin-bounded-max (car ps))
                   (>= (builtin-bounded-max (car ps)) length)
                   (or (not best-max)
                       (< (builtin-bounded-max (car ps)) best-max)))
              (loop (cdr ps) (car ps) (builtin-bounded-max (car ps))))
             (else (loop (cdr ps) best best-max))))))
      (else (car procs)))))

(define (eval-procedure-call proc args env)
  (cond
    ((builtin? proc)
     (let ((saved-statement-call *statement-call*))
       (cond
         ((and (builtin-data proc)
               (eq? (car (builtin-data proc)) 'math))
          (set! *statement-call* #f)
          (let ((result (execute-math-builtin proc args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((and (builtin-data proc)
               (eq? (car (builtin-data proc)) 'complex))
          (set! *statement-call* #f)
          (let ((result (execute-complex-builtin proc args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((and (builtin-data proc)
               (eq? (car (builtin-data proc)) 'complex-math))
          (set! *statement-call* #f)
          (let ((result (execute-complex-math-builtin proc args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((member (builtin-name proc)
                  '("ada.integer_text_io.get" "integer_io.get"
                    "ada.float_text_io.get" "float_io.get"
                    "fixed_io.get" "decimal_io.get"))
          (set! *statement-call* #f)
          (let ((result (execute-numeric-get args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((member (builtin-name proc)
                  '("integer_io.put" "float_io.put"
                    "fixed_io.put" "decimal_io.put"
                    "enumeration_io.put"))
          (set! *statement-call* #f)
          (let ((result (execute-numeric-put proc args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((and (builtin-data proc)
               (eq? (car (builtin-data proc)) 'random)
               (string-suffix? ".uniform" (builtin-name proc))
               (= (length args) 2))
          (set! *statement-call* #f)
          (let* ((gen-expr (assoc-arg-expr args 'gen 0))
                 (result-expr (assoc-arg-expr args 'result 1))
                 (gen (eval-expr gen-expr env))
                 (target (eval-lvalue result-expr env))
                 (value ((builtin-function proc) (list gen))))
            (location-set! target value)
            (set! *statement-call* saved-statement-call)
            #f))
         ((string=? (builtin-name proc) "ada.strings.fixed.find_token")
          (set! *statement-call* #f)
          (let ((result (execute-find-token args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((string=? (builtin-name proc) "bounded.find_token")
          (set! *statement-call* #f)
          (let ((result (execute-bounded-find-token args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((string=? (builtin-name proc) "ada.strings.unbounded.find_token")
          (set! *statement-call* #f)
          (let ((result (execute-unbounded-find-token args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((string=? (builtin-name proc) "ada.text_io.get_line")
          (set! *statement-call* #f)
          (let ((result (execute-get-line args env)))
            (set! *statement-call* saved-statement-call)
            result))
         (else
          (set! *statement-call* #f)
          (let ((values (eval-args-values args env)))
            (set! *statement-call* saved-statement-call)
            (apply (builtin-function proc) (list values)))))))
    ((overload-set? proc)
     (if (let loop ((ps (overload-set-procs proc)))
           (cond ((null? ps) #t)
                 ((builtin? (car ps)) (loop (cdr ps)))
                 (else #f)))
         (eval-procedure-call
          (choose-builtin-overload (overload-set-procs proc) args env)
          args env)
     (let* ((first-proc
             (let loop ((ps (overload-set-procs proc)))
               (cond ((null? ps) #f)
                     ((procedure-value? (car ps)) (car ps))
                     (else (loop (cdr ps))))))
            (name (and first-proc (procedure-name first-proc)))
            (all (if (and name (pair? args)
                          first-proc
                          (procedure-primitive? first-proc)
                          (dispatch-augmentation-allowed? name args env))
                     (dispatch-candidates
                      (all-procedures-named name env) first-proc)
                     '()))
            (combined
             (if (null? all)
                 proc
                 (make-overload-set
                  (let loop ((ps all) (acc '()))
                    (cond ((null? ps) (reverse acc))
                          ((memq (car ps) acc) (loop (cdr ps) acc))
                          ((procedure-value? (car ps))
                           (loop (cdr ps) (cons (car ps) acc)))
                          (else (loop (cdr ps) acc))))))))
       (eval-procedure-call (select-overload combined args env) args env))))
    ((procedure-value? proc)
     (let* ((name (procedure-name proc))
            (all (if (and (pair? args)
                          (procedure-primitive? proc)
                          (dispatch-augmentation-allowed? name args env))
                     (dispatch-candidates
                      (all-procedures-named name env) proc)
                     '()))
            (others (let loop ((ps all) (acc '()))
                      (cond ((null? ps) (reverse acc))
                            ((eq? (car ps) proc) (loop (cdr ps) acc))
                            ((procedure-value? (car ps))
                             (loop (cdr ps) (cons (car ps) acc)))
                            (else (loop (cdr ps) acc)))))
            (chosen
             (if (null? others)
                 proc
                 (select-overload
                  (make-overload-set (cons proc others)) args env))))
       (let ((saved-statement-call *statement-call*))
         (set! *statement-call* #f)
         (let ((result (call-closure chosen args env)))
           (set! *statement-call* saved-statement-call)
           result))))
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
        (max 1 (dims-length (array-type-dims type)))))
    ((access) 64)
    ((class-wide) 64)
    ((record)
     (if (discriminated-record-type? type)
         32
         (let loop ((fields (record-fields type)) (total 0))
           (if (null? fields)
               total
               (loop (cdr fields)
                     (+ total (type-size-bits (cadr (car fields)))))))))
    ((private) 0)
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
        ((access-value? value) 64)
        (else 0)))

(define (attribute-dimension arg-exprs env)
  (if (null? arg-exprs)
      1
      (let ((value (eval-expr (cadr (car arg-exprs)) env)))
        (if (exact-integer-value? value) value 1))))

(define (dimension-at dims n)
  (if (or (< n 1) (> n (length dims)))
      (raise-constraint! "array dimension out of range")
      (list-ref dims (- n 1))))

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
     (values (if (boolean? (scalar-low range)) (scalar-low range) #f)
             (if (boolean? (scalar-high range)) (scalar-high range) #t)))
    ((and (scalar-type? range) (eq? (scalar-base range) 'character))
     (values (or (scalar-low range) (integer->char 0))
             (or (scalar-high range) (integer->char 255))))
    ((and (scalar-type? range) (scalar-low range))
     (values (scalar-low range) (scalar-high range)))
    (else (ada-internal-error "expression is not a discrete range"))))

(define (decimal-fore low high)
  (let ((magnitude (max (abs (or low 0)) (abs (or high 0)))))
    (let loop ((value magnitude) (digits 1))
      (if (< value 10)
          (if (and low (< low 0)) (+ digits 1) digits)
          (loop (/ value 10) (+ digits 1))))))

(define (decimal-aft delta)
  (if (not delta)
      0
      (let loop ((value (/ 1.0 delta)) (digits 0))
        (if (<= value 1.0)
            (if (= value 1.0) digits (max 0 digits))
            (loop (/ value 10.0) (+ digits 1))))))

(define (sole-procedure-value value)
  (cond ((procedure-value? value) value)
        ((builtin? value) value)
        ((and (overload-set? value)
              (pair? (overload-set-procs value))
              (null? (cdr (overload-set-procs value))))
         (car (overload-set-procs value)))
        (else #f)))

(define (eval-attribute expr env)
  (let* ((base-expr (cadr expr))
         (attr (caddr expr))
         (arg-exprs (cadddr expr))
         (base0 (eval-attribute-base base-expr env))
         (base (if (and (access-value? base0)
                        (memq attr '(length first last range)))
                   (dereference-access base0)
                   base0)))
    (case attr
      ((tag)
       (let ((type (cond ((record-value? base) (record-value-tag base))
                         ((task-value? base) (task-value-type base))
                         ((and (pair? base) (record-type? base)) base)
                         ((and (pair? base) (tag-type? base)) base)
                         (else #f))))
         (if type
             (make-registered-tag type)
             (ada-internal-error "'Tag requires a tagged value or type"))))
      ((external_tag)
       (if (and (pair? base) (record-type? base))
           (tag-name-for-type base)
           (ada-internal-error "'External_Tag requires a tagged type")))
      ((image)
       (ada-image (attribute-argument base arg-exprs env) #f))
      ((length)
       (let ((dimension (attribute-dimension arg-exprs env)))
         (cond ((string? base) (string-length base))
               ((array-value? base)
                (let ((dim (dimension-at (array-value-dims base) dimension)))
                  (max 0 (+ (- (caddr dim) (cadr dim)) 1))))
               ((array-type? base)
                (let ((dim (dimension-at (array-type-dims base) dimension)))
                  (max 0 (+ (- (caddr dim) (cadr dim)) 1))))
             ((record-value? base) (length (record-value-fields base)))
             (else (ada-internal-error "'Length is not defined for this value")))))
      ((first)
       (let ((dimension (attribute-dimension arg-exprs env)))
         (cond ((string? base) (string-lower-bound base))
               ((string-type? base) (or (string-low base) 1))
               ((array-value? base)
                (cadr (dimension-at (array-value-dims base) dimension)))
               ((array-type? base)
                (cadr (dimension-at (array-type-dims base) dimension)))
             ((enum-type? base)
              (make-enum-value base (enum-low base)))
             ((and (scalar-type? base) (eq? (scalar-base base) 'boolean))
              (scalar-low base))
             ((and (scalar-type? base) (eq? (scalar-base base) 'character))
              (or (scalar-low base) (integer->char 0)))
             ((and (scalar-type? base) (scalar-low base)) (scalar-low base))
             (else (ada-internal-error "'First is not defined for this value")))))
      ((last)
       (let ((dimension (attribute-dimension arg-exprs env)))
         (cond ((string? base)
                (string-upper-bound base))
               ((string-type? base) (or (string-high base)
                                        (ada-internal-error
                                         "unconstrained string has no 'Last")))
               ((array-value? base)
                (caddr (dimension-at (array-value-dims base) dimension)))
               ((array-type? base)
                (caddr (dimension-at (array-type-dims base) dimension)))
             ((enum-type? base)
              (make-enum-value base (enum-high base)))
             ((and (scalar-type? base) (eq? (scalar-base base) 'boolean))
              (scalar-high base))
             ((and (scalar-type? base) (eq? (scalar-base base) 'character))
              (or (scalar-high base) (integer->char 255)))
             ((and (scalar-type? base) (scalar-high base)) (scalar-high base))
             (else (ada-internal-error "'Last is not defined for this value")))))
      ((range)
       (let ((dimension (attribute-dimension arg-exprs env)))
         (cond ((string? base) (list 'range 1 (string-length base)))
               ((string-type? base)
                (list 'range (or (string-low base) 1)
                      (or (string-high base)
                          (ada-internal-error
                           "unconstrained string has no 'Range"))))
               ((array-value? base)
                (let ((dim (dimension-at (array-value-dims base) dimension)))
                  (list 'range (cadr dim) (caddr dim))))
               ((array-type? base)
                (let ((dim (dimension-at (array-type-dims base) dimension)))
                  (list 'range (cadr dim) (caddr dim))))
             ((enum-type? base)
              (list 'range
                    (make-enum-value base (enum-low base))
                    (make-enum-value base (enum-high base))))
             ((and (scalar-type? base) (eq? (scalar-base base) 'boolean))
              (list 'range (scalar-low base) (scalar-high base)))
             ((and (scalar-type? base) (eq? (scalar-base base) 'character))
              (list 'range (or (scalar-low base) (integer->char 0))
                    (or (scalar-high base) (integer->char 255))))
             ((and (scalar-type? base) (scalar-low base))
              (list 'range (scalar-low base) (scalar-high base)))
             (else (ada-internal-error "'Range is not defined for this value")))))
      ((base)
       (cond
         ((enum-type? base)
          (make-enum-type (enum-base-name base) (enum-literals base)))
         ((scalar-type? base)
          (if (eq? (scalar-base base) 'float)
              (make-scalar-float-full
               (scalar-base base)
               (scalar-base-low base) (scalar-base-high base)
               (scalar-base-low base) (scalar-base-high base)
               (scalar-base-digits base) (scalar-base-digits base)
               (scalar-base-delta base) (scalar-base-delta base))
              (make-scalar-type-constrained
               (scalar-base base) (scalar-base base)
               (scalar-base-low base) (scalar-base-high base)
               (scalar-base-low base) (scalar-base-high base))))
         ((or (array-type? base) (record-type? base) (string-type? base))
          base)
         (else (ada-internal-error "'Base requires a type"))))
      ((value)
       (let ((text (attribute-argument base arg-exprs env)))
         (if (not (string? text))
             (ada-internal-error "'Value requires a string"))
         (cond
           ((enum-type? base)
            (let loop ((literals (enum-literals base)) (i 0))
              (cond ((null? literals)
                     (raise-constraint! "no enumeration literal for value"))
                    ((and (symbol? (car literals))
                          (string-ci=? text (symbol->string (car literals))))
                     (make-enum-value base i))
                    ((and (char? (car literals))
                          (or (string-ci=? text (string (car literals)))
                              (string-ci=? text (ada-character-image (car literals)))))
                     (make-enum-value base i))
                    (else (loop (cdr literals) (+ i 1))))))
           ((and (scalar-type? base) (eq? (scalar-base base) 'integer))
            (let ((n (string->number text)))
              (if (exact-integer-value? n)
                  n
                  (raise-constraint! "invalid integer value"))))
           ((and (scalar-type? base) (eq? (scalar-base base) 'boolean))
            (cond ((string-ci=? text "true") #t)
                  ((string-ci=? text "false") #f)
                  (else (raise-constraint! "invalid Boolean value"))))
           ((and (scalar-type? base) (eq? (scalar-base base) 'float))
            (let ((n (string->number text)))
              (if (number-value? n) (inexact n)
                  (raise-constraint! "invalid float value"))))
           (else (ada-internal-error "unsupported 'Value")))))
      ((machine_emax) 1024)
      ((machine_emin) -1022)
      ((machine_mantissa) 53)
      ((machine_overflows) #f)
      ((machine_radix) 2)
      ((machine_rounds) #t)
      ((machine_rounding)
       (inexact (round (attribute-argument base arg-exprs env))))
      ((delta) (or (scalar-delta base) 0.0))
      ((small) (or (scalar-delta base) 0.0))
      ((fore) (if (scalar-type? base)
                  (decimal-fore (scalar-low base) (scalar-high base))
                  0))
      ((aft) (if (scalar-type? base)
                 (decimal-aft (scalar-delta base))
                 0))
      ((digits)
       (if (and (scalar-type? base) (eq? (scalar-base base) 'float))
           (or (scalar-digits base) 6)
           (ada-internal-error "'Digits requires a floating type")))
      ((width)
       (cond
         ((enum-type? base)
          (let loop ((i (enum-low base)) (best 0))
            (if (> i (enum-high base))
                best
                (loop (+ i 1)
                      (max best
                           (string-length
                            (ada-image (make-enum-value base i) #f)))))))
         ((scalar-type? base)
          (case (scalar-base base)
            ((boolean)
             (max (string-length (ada-image (scalar-low base) #f))
                  (string-length (ada-image (scalar-high base) #f))))
            ((integer)
             (max (string-length (ada-integer-image
                                  (or (scalar-low base) 0)))
                  (string-length (ada-integer-image
                                  (or (scalar-high base) 0)))))
            ((character)
             (max (string-length (ada-character-image
                                  (or (scalar-low base) (integer->char 0))))
                  (string-length (ada-character-image
                                  (or (scalar-high base) (integer->char 255))))))
            (else 0)))
         ((or (array-type? base) (record-type? base))
          (string-length (ada-image (default-value base) #f)))
         (else (string-length (ada-image base #f)))))
      ((size)
       (if (or (scalar-type? base) (enum-type? base)
               (array-type? base) (record-type? base)
               (string-type? base) (access-type? base))
           (type-size-bits base)
           (value-size-bits base)))
      ((component_size)
       (if (and (array-type? base))
           (type-size-bits (array-element-type base))
           (ada-internal-error "'Component_Size requires an array type")))
      ((callable)
       (let ((task (task-value-from-value base)))
         (cond
           (task (not (task-value-done? task)))
           ((procedure-value? base) #t)
           (else #f))))
      ((terminated)
       (let ((task (task-value-from-value base)))
         (and task (task-value-done? task) #t)))
      ((constrained)
       (cond
         ((record-value? base) (record-value-constrained? base))
         ((array-type? base)
          (not (any (lambda (d) (or (not (cadr d)) (not (caddr d))))
                    (array-type-dims base))))
         ((record-type? base)
          (or (not (discriminated-record-type? base))
              (pair? (record-constraints base))))
         ((string-type? base) (and (string-high base) #t))
         (else #t)))
      ((alignment)
       64)
      ((storage_size)
       0)
      ((access)
       (let* ((raw (eval-attribute-base base-expr env))
              (value (or (sole-procedure-value raw) raw)))
         (if (not (or (procedure-value? value) (builtin? value)))
             (ada-internal-error "'Access requires a subprogram"))
         (make-access-value
          (make-access-type (fresh-anonymous-type-name) #f)
          (make-cell #f #t value))))
      ((address)
       0)
      ((position)
       0)
      ((first_bit)
       0)
      ((last_bit)
       (max 0 (- (value-size-bits base) 1)))
      ((pos)
       (let ((value (attribute-argument base arg-exprs env)))
         (cond ((char? value) (char->integer value))
               ((boolean-value? value) (if value 1 0))
               ((enum-value? value) (enum-value-index value))
               ((exact-integer-value? value) value)
               (else (ada-internal-error "'Pos requires a discrete value")))))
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
               ((and (scalar-type? base) (eq? (scalar-base base) 'integer))
                n)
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
             ((and proc (null? (procedure-params proc)))
              (call-closure proc '() env))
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

(define (boolean-array? value)
  (and (array-value? value)
       (let ((elem (array-element-type (array-value-type value))))
         (and (scalar-type? elem) (eq? (scalar-base elem) 'boolean)))))

(define (boolean-array-map a b op)
  (let ((ea (array-value-elems a))
        (eb (array-value-elems b)))
    (if (not (= (vector-length ea) (vector-length eb)))
        (raise-constraint! "array operands have different lengths"))
    (let ((result (make-vector (vector-length ea))))
      (let loop ((i 0))
        (when (< i (vector-length ea))
          (vector-set! result i (op (vector-ref ea i) (vector-ref eb i)))
          (loop (+ i 1))))
      (make-array-value (array-value-type a)
                        (array-value-low a)
                        (array-value-high a)
                        result))))

(define (boolean-array-not a)
  (let* ((elems (array-value-elems a))
         (result (make-vector (vector-length elems))))
    (let loop ((i 0))
      (when (< i (vector-length elems))
        (vector-set! result i (not (vector-ref elems i)))
        (loop (+ i 1))))
    (make-array-value (array-value-type a)
                      (array-value-low a)
                      (array-value-high a)
                      result)))

(define (eval-unary op value)
  (if (and (memq op '(+ - abs))
           (or (complex-value? value) (imaginary-value? value)))
      (complex-unary-op op value)
      (case op
        ((-) (if (number-value? value) (- value)
                 (ada-internal-error "unary - requires a number")))
        ((+) value)
        ((not)
         (cond ((character-set-value? value) (character-set-complement value))
               ((boolean-value? value) (not value))
               ((boolean-array? value) (boolean-array-not value))
               (else (ada-internal-error "not requires a boolean or Boolean array"))))
        ((abs) (if (number-value? value) (abs value)
                   (ada-internal-error "abs requires a number")))
        (else (ada-internal-error "unknown unary operator")))))

(define (aggregate-expression? expr)
  (and (pair? expr) (eq? (car expr) 'aggregate)))

(define (value-type-descriptor value)
  (cond
    ((array-value? value)
     (let ((type (array-value-type value)))
       (make-array-type-dims
        (type-name type)
        (array-index-name type)
        (array-value-low value)
        (array-value-high value)
        (array-element-type type)
        (array-base-name type)
        (array-value-dims value))))
    ((record-value? value) (record-value-type value))
    ((enum-value? value) (enum-value-type value))
    ((access-value? value) (access-value-type value))
    ((exact-integer-value? value)
     (make-scalar-type 'integer 'integer min-integer max-integer))
    ((flonum-value? value) (make-scalar-type 'float 'float #f #f))
    ((char? value) (make-scalar-type 'character 'character #f #f))
    ((boolean-value? value) (make-scalar-type 'boolean 'boolean #f #t))
    (else #f)))

(define (assoc-value-expr assoc)
  (case (car assoc)
    ((pos) (cadr assoc))
    ((named) (caddr assoc))
    ((others) (cadr assoc))
    (else #f)))

(define (aggregate-index-range assoc)
  (if (eq? (car assoc) 'named)
      (let ((index (cadr assoc)))
        (if (and (pair? index) (eq? (car index) 'range))
            (list (cadr index) (caddr index))
            #f))
      #f))

(define (infer-aggregate-dims assocs env)
  (let* ((others? (any (lambda (assoc) (eq? (car assoc) 'others)) assocs))
         (first-nested
          (let loop ((rest assocs))
            (cond ((null? rest) #f)
                  ((aggregate-expression? (assoc-value-expr (car rest)))
                   (assoc-value-expr (car rest)))
                  (else (loop (cdr rest))))))
         (index-expr
          (and (pair? assocs) (eq? (caar assocs) 'named)
               (cadr (car assocs))))
         (index-value (and index-expr (eval-expr index-expr env)))
         (range (and (pair? index-value)
                     (eq? (car index-value) 'range)
                     (list (discrete-position (cadr index-value))
                           (discrete-position (caddr index-value)))))
         (count (if range (+ (- (cadr range) (car range)) 1)
                    (length assocs))))
    (if (or others? (not first-nested))
        (if range
            (list (list 'index (car range) (cadr range)))
            (list (list 'index 1 count)))
        (cons (if range
                  (list 'index (car range) (cadr range))
                  (list 'index 1 count))
              (infer-aggregate-dims (cadr first-nested) env)))))

(define (aggregate-type-for assocs value env)
  (let ((base (value-type-descriptor value)))
    (if (array-type? base)
        (let ((others? (any (lambda (assoc) (eq? (car assoc) 'others)) assocs)))
          (if (or others?
                  (any (lambda (assoc)
                         (not (eq? (car assoc) 'pos)))
                       assocs))
              base
              (let ((dims (infer-aggregate-dims assocs env)))
                (if (= (length dims) 1)
                    (make-array-type-base
                     (type-name base) (array-index-name base)
                     1 (caddr (car dims)) (array-element-type base)
                     (array-base-name base))
                    (make-array-type-dims
                     (type-name base) (array-index-name base)
                     1 (caddr (car dims))
                     (array-element-type base) (array-base-name base)
                     dims)))))
        base)))

(define (binary-operands left-expr right-expr env)
  (cond
    ((and (aggregate-expression? left-expr)
          (not (aggregate-expression? right-expr)))
     (let ((right (eval-expr right-expr env)))
       (list (eval-expr-typed left-expr env
                              (aggregate-type-for (cadr left-expr) right env))
             right)))
    ((and (aggregate-expression? right-expr)
          (not (aggregate-expression? left-expr)))
     (let ((left (eval-expr left-expr env)))
       (list left
             (eval-expr-typed right-expr env
                              (aggregate-type-for (cadr right-expr) left env)))))
    (else (list (eval-expr left-expr env)
                (eval-expr right-expr env)))))

(define (infer-expression-type expr env)
  (cond
    ((and (pair? expr) (eq? (car expr) 'name))
     (let ((loc (lookup-object (cadr expr) env)))
       (and loc (location-type loc))))
    ((and (pair? expr) (eq? (car expr) 'apply))
     (let ((base (cadr expr)))
       (if (and (pair? base) (eq? (car base) 'name))
           (let* ((name (cadr base))
                  (type (lookup-type name env)))
             (if type
                 type
                 (let ((proc (lookup-proc name env)))
                   (cond ((procedure-value? proc) (procedure-return proc))
                         ((overload-set? proc)
                          (let loop ((ps (overload-set-procs proc)))
                            (cond ((null? ps) #f)
                                  ((procedure-return (car ps))
                                   (procedure-return (car ps)))
                                  (else (loop (cdr ps))))))
                         (else #f)))))
           #f)))
    ((and (pair? expr) (eq? (car expr) 'operator-call))
     (infer-expression-type (car (caddr expr)) env))
    ((and (pair? expr) (eq? (car expr) 'binary))
     (infer-expression-type (caddr expr) env))
    (else #f)))

(define (user-binary-operator op left-expr right-expr env)
  (if (or (not (memq op '(+ - * / ** abs)))
          (not *user-operator-defined?*))
      #f
      (let* ((proc (lookup-proc op env))
             (left-type (infer-expression-type left-expr env))
             (right-type (infer-expression-type right-expr env)))
        (and proc
             (not (builtin? proc))
             (let* ((candidates (operator-candidates proc 2))
                    (matching
                     (let loop ((ps candidates) (acc '()))
                       (cond
                         ((null? ps) (reverse acc))
                         ((let ((p1 (caddr (car (procedure-params (car ps)))))
                                (p2 (caddr (cadr (procedure-params (car ps))))))
                            (and (or (not left-type)
                                     (type-name-compatible?
                                      (type-name p1) (type-name left-type)))
                                 (or (not right-type)
                                     (type-name-compatible?
                                      (type-name p2) (type-name right-type)))))
                          (loop (cdr ps) (cons (car ps) acc)))
                         (else (loop (cdr ps) acc)))))
                    (complete
                     (let loop ((ps matching) (acc '()))
                       (cond ((null? ps) (reverse acc))
                             ((procedure-forward? (car ps)) (loop (cdr ps) acc))
                             (else (loop (cdr ps) (cons (car ps) acc)))))))
               (if (null? matching)
                   #f
                   (let ((chosen (if (null? complete)
                                     (car matching)
                                     (choose-complete-procedure complete))))
                     (eval-procedure-call
                      chosen
                      (list (list 'pos left-expr) (list 'pos right-expr))
                      env))))))))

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
     (let ((user (user-binary-operator op left-expr right-expr env)))
       (if user
           user
     (let* ((operands (binary-operands left-expr right-expr env))
            (left0 (car operands))
            (right0 (cadr operands))
            (left (cond ((and (char? left0) (enum-value? right0))
                         (enum-char-value (enum-value-type right0) left0))
                        ((and (array-value? left0) (string? right0)
                              (character-array-type? (array-value-type left0)))
                         left0)
                        ((and (string? left0) (array-value? right0)
                              (character-array-type? (array-value-type right0)))
                         (string->character-array (array-value-type right0) left0))
                        (else left0)))
            (right (cond ((and (enum-value? left0) (char? right0))
                          (enum-char-value (enum-value-type left0) right0))
                         ((and (array-value? left0) (string? right0)
                               (character-array-type? (array-value-type left0)))
                          (string->character-array (array-value-type left0) right0))
                         (else right0))))
       (case op
         ((+) (arith-add left right))
         ((-) (if (and (character-set-value? left)
                       (character-set-value? right))
                  (character-set-binary 'difference left right)
                  (arith-sub left right)))
         ((*)
          (cond ((and (number-value? left)
                      (not (number-value? right))
                      (not (complex-value? right))
                      (not (imaginary-value? right)))
                 (replicate-value left right))
                ((and (not (number-value? left))
                      (number-value? right)
                      (not (complex-value? left))
                      (not (imaginary-value? left)))
                 (replicate-value right left))
                (else (arith-mul left right))))
         ((/) (arith-div left right))
         ((**) (arith-pow left right))
         ((mod) (arith-mod left right))
         ((rem) (arith-rem left right))
         ((&) (concat-values left right))
         ((=) (if (value-equal? left right) #t #f))
         ((/=) (if (value-equal? left right) #f #t))
         ((<) (compare-values left right <))
         ((>) (compare-values left right >))
         ((<=)
          (if (and (character-set-value? left)
                   (character-set-value? right))
              (character-set-subset? left right)
              (compare-values left right <=)))
         ((>=) (compare-values left right >=))
         ((and)
          (cond ((and (character-set-value? left)
                      (character-set-value? right))
                 (character-set-binary 'and left right))
                ((and (boolean-value? left) (boolean-value? right))
                 (and left right))
                ((and (boolean-array? left) (boolean-array? right))
                 (boolean-array-map left right (lambda (a b) (and a b))))
                (else
                 (ada-internal-error
                  (string-append "and requires booleans: "
                                 (display-to-string left) " / "
                                 (display-to-string right))))))
         ((or)
          (cond ((and (character-set-value? left)
                      (character-set-value? right))
                 (character-set-binary 'or left right))
                ((and (boolean-value? left) (boolean-value? right))
                 (or left right))
                ((and (boolean-array? left) (boolean-array? right))
                 (boolean-array-map left right (lambda (a b) (or a b))))
                (else
                 (ada-internal-error
                  (string-append "or requires booleans: "
                                 (display-to-string left) " / "
                                 (display-to-string right))))))
         ((xor)
          (cond ((and (character-set-value? left)
                      (character-set-value? right))
                 (character-set-binary 'xor left right))
                ((and (boolean-value? left) (boolean-value? right))
                 (if (eq? left right) #f #t))
                ((and (boolean-array? left) (boolean-array? right))
                 (boolean-array-map left right (lambda (a b) (if (eq? a b) #f #t))))
                (else (ada-internal-error "xor requires booleans"))))
         (else (ada-internal-error "unknown binary operator")))))))))

(define (numeric-pair a b)
  (and (number-value? a) (number-value? b)))

(define (complex-operand? value)
  (or (complex-value? value) (imaginary-value? value)))

(define (arith-add a b)
  (cond ((or (complex-operand? a) (complex-operand? b))
         (complex-binary-op '+ a b))
        ((and (exact-integer-value? a) (exact-integer-value? b)) (+ a b))
        ((numeric-pair a b) (+ (inexact a) (inexact b)))
        (else (ada-internal-error "+ requires numbers"))))
(define (arith-sub a b)
  (cond ((or (complex-operand? a) (complex-operand? b))
         (complex-binary-op '- a b))
        ((and (exact-integer-value? a) (exact-integer-value? b)) (- a b))
        ((numeric-pair a b) (- (inexact a) (inexact b)))
        (else (ada-internal-error "- requires numbers"))))
(define (arith-mul a b)
  (cond ((or (complex-operand? a) (complex-operand? b))
         (complex-binary-op '* a b))
        ((and (exact-integer-value? a) (exact-integer-value? b)) (* a b))
        ((numeric-pair a b) (* (inexact a) (inexact b)))
        (else (ada-internal-error "* requires numbers"))))
(define (arith-div a b)
  (cond ((or (complex-operand? a) (complex-operand? b))
         (complex-binary-op '/ a b))
        ((and (exact-integer-value? a) (exact-integer-value? b))
         (if (= b 0)
             (raise-constraint! "division by zero")
             (quotient a b)))
        ((numeric-pair a b)
         (if (= (inexact b) 0.0)
             (raise-constraint! "division by zero")
             (/ (inexact a) (inexact b))))
        (else (ada-internal-error "/ requires numbers"))))
(define (arith-pow a b)
  (cond ((or (complex-operand? a) (complex-operand? b))
         (complex-binary-op '** a b))
        ((and (exact-integer-value? a) (exact-integer-value? b) (>= b 0))
         (expt a b))
        ((and (number-value? a) (number-value? b))
         (if (or (flonum-value? a) (flonum-value? b))
             (math-pow (inexact a) (inexact b))
             (expt (inexact a) (inexact b))))
        (else (ada-internal-error "** requires numbers"))))
(define (arith-mod a b)
  (if (and (exact-integer-value? a) (exact-integer-value? b))
      (if (= b 0) (raise-constraint! "mod by zero") (modulo a b))
      (ada-internal-error "mod requires integers")))
(define (arith-rem a b)
  (if (and (exact-integer-value? a) (exact-integer-value? b))
      (if (= b 0) (raise-constraint! "rem by zero") (remainder a b))
      (ada-internal-error "rem requires integers")))
(define (array-elements-vector value)
  (array-value-elems value))

(define (concat-arrays a b)
  (let* ((a-array (array-value? a))
         (b-array (array-value? b))
         (a-elems (if a-array (array-value-elems a) #f))
         (b-elems (if b-array (array-value-elems b) #f))
         (a-count (if a-array (vector-length a-elems) 1))
         (b-count (if b-array (vector-length b-elems) 1))
         (total (+ a-count b-count))
         (type (cond (a-array (array-value-type a))
                     (b-array (array-value-type b))
                     (else #f)))
         (elem-type (cond (a-array (array-element-type (array-value-type a)))
                          (b-array (array-element-type (array-value-type b)))
                          (else (value-type-descriptor a))))
         (result-type
          (make-array-type-base
           (if type (type-name type) (fresh-anonymous-type-name))
           (if type (array-index-name type) 'integer)
           1 total elem-type
           (if type (array-base-name type) 'anonymous)))
         (result (make-vector total)))
    (let loop ((i 0))
      (when (< i a-count)
        (vector-set! result i
                     (if a-array (vector-ref a-elems i) a))
        (loop (+ i 1))))
    (let loop ((i 0))
      (when (< i b-count)
        (vector-set! result (+ a-count i)
                     (if b-array (vector-ref b-elems i) b))
        (loop (+ i 1))))
    (make-array-value result-type 1 total result)))

(define (replicate-value count value)
  (let ((text (cond ((bounded-value? value) (bounded-text value))
                    ((string? value) value)
                    ((char? value) (string value))
                    (else #f))))
    (if (not text)
        (ada-internal-error "* requires numbers")
        (let ((result
               (let loop ((i 0) (acc ""))
                 (if (>= i count) acc
                     (loop (+ i 1) (string-append acc text))))))
          (if (bounded-value? value)
              (make-bounded-value
               (bounded-max value)
               (if (> (string-length result) (bounded-max value))
                   (substring result 0 (bounded-max value))
                   result))
              result)))))

(define (concat-values a b)
  (cond
    ((or (bounded-value? a) (bounded-value? b))
     (let* ((max (cond ((bounded-value? a) (bounded-max a))
                       ((bounded-value? b) (bounded-max b))
                       (else 0)))
            (pa (bounded-as-text a))
            (pb (bounded-as-text b))
            (pa (if (char? pa) (string pa) pa))
            (pb (if (char? pb) (string pb) pb)))
       (make-bounded-value max
                           (if (> (string-length
                                   (string-append pa pb)) max)
                               (substring (string-append pa pb) 0 max)
                               (string-append pa pb)))))
    ((or (unbounded-value? a) (unbounded-value? b))
     (let ((pa (cond ((unbounded-value? a) (unbounded-text a))
                     ((string? a) a) ((char? a) (string a))
                     (else (ada-internal-error "invalid & operand"))))
           (pb (cond ((unbounded-value? b) (unbounded-text b))
                     ((string? b) b) ((char? b) (string b))
                     (else (ada-internal-error "invalid & operand")))))
       (make-unbounded (string-append pa pb))))
    ((and (string? a) (string? b)) (string-append a b))
        ((and (string? a) (char? b)) (string-append a (string b)))
        ((and (char? a) (string? b)) (string-append (string a) b))
        ((and (char? a) (char? b)) (string-append (string a) (string b)))
        ((and (array-value? a) (array-value? b)) (concat-arrays a b))
        ((and (array-value? a) (not (array-value? b))) (concat-arrays a b))
        ((and (not (array-value? a)) (array-value? b)) (concat-arrays a b))
        ((and (not (array-value? a)) (not (array-value? b)))
         (concat-arrays a b))
        (else (ada-internal-error "& requires strings, characters or arrays"))))

(define (compare-values a b op)
  (cond ((or (imaginary-value? a) (imaginary-value? b))
         (if (and (imaginary-value? a) (imaginary-value? b))
             (op (imaginary-value-coefficient a)
                 (imaginary-value-coefficient b))
             (ada-internal-error "ordering requires matching discrete types")))
        ((and (number-value? a) (number-value? b)) (op a b))
        ((and (char? a) (char? b)) (op (char->integer a) (char->integer b)))
        ((and (boolean-value? a) (boolean-value? b))
         (op (if a 1 0) (if b 1 0)))
        ((and (enum-value? a) (enum-value? b))
         (op (enum-value-index a) (enum-value-index b)))
        ((and (array-value? a) (array-value? b))
         (let* ((ea (array-value-elems a))
                (eb (array-value-elems b))
                (na (vector-length ea))
                (nb (vector-length eb)))
           (let loop ((i 0))
             (cond
               ((>= i na)
                (op (if (< na nb) -1 (if (= na nb) 0 1)) 0))
               ((>= i nb) (op 1 0))
               (else
                (let ((ca (comparison-value (vector-ref ea i)))
                      (cb (comparison-value (vector-ref eb i))))
                  (cond ((not (number-value? ca))
                         (ada-internal-error "array components are not discrete"))
                        ((< ca cb) (op -1 0))
                        ((> ca cb) (op 1 0))
                        (else (loop (+ i 1))))))))))
        ((and (bounded-value? a) (bounded-value? b))
         (compare-values (bounded-text a) (bounded-text b) op))
        ((and (unbounded-value? a) (unbounded-value? b))
         (compare-values (unbounded-text a) (unbounded-text b) op))
        ((or (bounded-value? a) (bounded-value? b)
             (unbounded-value? a) (unbounded-value? b))
         (compare-values
          (cond ((bounded-value? a) (bounded-text a))
                ((unbounded-value? a) (unbounded-text a))
                (else a))
          (cond ((bounded-value? b) (bounded-text b))
                ((unbounded-value? b) (unbounded-text b))
                (else b))
          op))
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

(define (array-index-offset array indices where)
  (let ((dims (array-value-dims array))
        (elems (array-value-elems array)))
    (if (not (= (length dims) (length indices)))
        (ada-internal-error (string-append where ": wrong number of indexes")))
    (let loop ((dims dims) (indices indices) (offset 0))
      (if (null? dims)
          offset
          (let* ((dim (car dims))
                 (index (car indices))
                 (low (discrete-position (cadr dim)))
                 (high (discrete-position (caddr dim)))
                 (index (discrete-position (car indices)))
                 (count (max 0 (+ (- high low) 1))))
            (if (not (exact-integer-value? index))
                (raise-constraint! (string-append where ": index is not discrete")))
            (if (or (< index low) (> index high))
                (raise-constraint! (string-append where ": index out of range")))
            (loop (cdr dims) (cdr indices)
                  (+ (* offset count) (- index low))))))))

(define (array-lvalue base indices mutable)
  (let ((elems (array-value-elems base))
        (type (array-value-type base))
        (dims (array-value-dims base))
        (first (car indices)))
    (if (and (= (length dims) 1)
             (pair? first) (eq? (car first) 'range))
        (let* ((low (array-value-low base))
               (high (array-value-high base))
               (slice-low (cadr first))
               (slice-high (caddr first))
               (count (max 0 (+ (- slice-high slice-low) 1)))
               (slice-type
                (make-array-type-base
                 (type-name type) (array-index-name type)
                 slice-low slice-high
                 (array-element-type type)
                 (array-base-name type))))
          (if (or (< slice-low low) (> slice-high high))
              (raise-constraint! "array slice out of range"))
          (make-location
           slice-type mutable
           (lambda ()
             (let ((slice (make-vector count)))
               (let loop ((i 0))
                 (when (< i count)
                   (vector-set! slice i
                                (vector-ref elems (+ (- slice-low low) i)))
                   (loop (+ i 1))))
               (make-array-value slice-type slice-low slice-high slice)))
           (lambda (value)
             (if (not (array-value? value))
                 (raise-constraint! "array slice assignment needs an array"))
             (if (not (= (array-value-total value) count))
                 (raise-constraint! "array slice length mismatch"))
             (let loop ((i 0))
               (when (< i count)
                 (vector-set! elems (+ (- slice-low low) i)
                              (vector-ref (array-value-elems value) i))
                 (loop (+ i 1)))))))
        (let ((offset (array-index-offset base indices "array index")))
          (make-location
           (array-element-type type) mutable
           (lambda () (vector-ref elems offset))
           (lambda (v) (vector-set! elems offset v)))))))

(define (string-lvalue base index mutable env)
  (let* ((char-type (lookup-type 'character env))
         (lb (string-lower-bound base))
         (last (+ lb (string-length base) -1)))
    (if (and (pair? index) (eq? (car index) 'range))
        (let* ((slice-low (cadr index))
               (slice-high (caddr index))
               (count (max 0 (+ (- slice-high slice-low) 1))))
          (if (cond
                ((< slice-high (- slice-low 1)) #t)
                ((= slice-high (- slice-low 1))
                 (or (< slice-low lb) (> slice-low (+ last 1))))
                (else (or (< slice-low lb) (> slice-high last))))
              (raise-constraint! "string slice out of range"))
          (make-location
           (make-string-type 'string slice-low (+ slice-low count -1))
           mutable
           (lambda ()
             (let ((result (substring base (- slice-low lb)
                                      (+ (- slice-low lb) count))))
               (register-string-lower-bound! result slice-low)
               result))
           (lambda (value)
             (if (not (string? value))
                 (raise-constraint! "string slice needs a string"))
             (if (not (= (string-length value) count))
                 (raise-constraint! "string slice length mismatch"))
             (let loop ((i 0))
               (when (< i count)
                 (string-set! base (+ (- slice-low lb) i)
                              (string-ref value i))
                 (loop (+ i 1)))))))
        (begin
          (if (or (< index lb) (> index last))
              (raise-constraint! "string index out of range"))
          (let ((offset (- index lb)))
            (make-location
             char-type mutable
             (lambda () (string-ref base offset))
             (lambda (v) (string-set! base offset v))))))))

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
           (cond
             ((access-value? base)
              (if (eq? (caddr expr) 'all)
                  (access-value-cell base)
                  (let ((target (dereference-access base)))
                    (if (record-value? target)
                        (record-field-location target (caddr expr))
                        (ada-internal-error
                         "access target has no such component")))))
             ((record-value? base)
              (record-field-location base (caddr expr)))
             (else (ada-internal-error "component selection is not assignable"))))))
    ((and (pair? expr) (eq? (car expr) 'apply)
          (dotted-name (cadr expr))
          (lookup-type (dotted-name (cadr expr)) env))
     (let* ((type (lookup-type (dotted-name (cadr expr)) env))
            (arg-exprs (map cadr (caddr expr))))
       (if (or (not (record-type? type)) (not (= (length arg-exprs) 1)))
           (let ((value (eval-conversion type (caddr expr) env)))
             (ada-internal-error
              (string-append "conversion target is not assignable: "
                             (display-to-string value))))
           (let ((source (eval-lvalue (car arg-exprs) env)))
             (make-location
              type (location-mutable? source)
              (lambda ()
                (let ((value (location-get source)))
                  (if (record-value? value)
                      (make-record-value-with-constrained
                       type (record-value-fields value)
                       (record-type-constrained? type))
                      value)))
              (lambda (value)
                (let ((source-value (location-get source)))
                  (if (and (record-value? source-value) (record-value? value))
                      (for-each
                       (lambda (entry)
                         (let ((target (assq (car entry)
                                             (record-value-fields source-value))))
                           (when target
                             (location-set! (cdr target)
                                            (copy-value
                                             (location-get (cdr entry)))))))
                       (record-value-fields value))
                      (location-set! source value)))))))))
    ((and (pair? expr) (eq? (car expr) 'apply))
     (let* ((base-expr (cadr expr))
            (args (caddr expr))
            (raw-base (eval-expr base-expr env))
            (base (if (access-value? raw-base)
                      (dereference-access raw-base)
                      raw-base))
            (values (eval-positional-values args env)))
       (if (null? values)
           (ada-internal-error "an index is required for assignment"))
       (let* ((base-location (location-of-object base-expr env))
              (mutable (if base-location
                           (location-mutable? base-location)
                           #t))
              (index (car values)))
         (cond
           ((array-value? base) (array-lvalue base values mutable))
           ((string? base) (string-lvalue base index mutable env))
           (else
            (ada-internal-error
             (string-append "indexed target is not an array: "
                            (display-to-string base) " expr="
                            (display-to-string expr))))))))
    (else (ada-internal-error
           (string-append "invalid assignment target: "
                          (display-to-string expr))))))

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
(define *derived-procedures* '())
(define *primitive-procedures* '())

(define (mark-primitive! proc type-name)
  (unless (assq proc *primitive-procedures*)
    (set! *primitive-procedures*
          (cons (cons proc type-name) *primitive-procedures*))))

(define (procedure-primitive? proc)
  (and (assq proc *primitive-procedures*) #t))

(define (register-derived-procedure! original derived)
  (let ((entry (assq original *derived-procedures*)))
    (if entry
        (set-cdr! entry (cons derived (cdr entry)))
        (set! *derived-procedures*
              (cons (cons original (list derived)) *derived-procedures*)))))

(define (propagate-completion! original decls body)
  (let ((entry (assq original *derived-procedures*)))
    (when entry
      (for-each (lambda (derived)
                  (when (procedure-forward? derived)
                    (vector-set! derived 4 decls)
                    (vector-set! derived 5 body)))
                (cdr entry)))))

(define (procedure-complete! v params ret decls body)
  (vector-set! v 2 params)
  (vector-set! v 3 ret)
  (vector-set! v 4 decls)
  (vector-set! v 5 body)
  (propagate-completion! v decls body)
  v)

(define (make-procedure name params ret decls body env)
  (vector 'proc name params ret decls body env))

(define (type-name-matches? type name)
  (and (pair? type) (eq? (type-name type) name)))

(define (unique-names names)
  (let loop ((rest names) (acc '()))
    (cond ((null? rest) (reverse acc))
          ((memq (car rest) acc) (loop (cdr rest) acc))
          (else (loop (cdr rest) (cons (car rest) acc))))))

(define (substitute-type type subst)
  (let ((entry (and (pair? type) (assq (type-name type) subst))))
    (if entry (cdr entry) type)))

(define (expand-generic-formals formals)
  (let loop ((rest formals) (acc '()))
    (cond
      ((null? rest) (reverse acc))
      ((eq? (caar rest) 'type-decl)
       (loop (cdr rest)
             (cons (list 'type (car (cdar rest)) (caddr (car rest))) acc)))
      ((eq? (caar rest) 'generic-object-decl)
       (let* ((decl (car rest))
              (names (cadr decl))
              (mode (caddr decl))
              (type (cadddr decl)))
         (loop (cdr rest)
               (append (reverse
                        (map (lambda (n) (list 'object n mode type)) names))
                       acc))))
      (else (loop (cdr rest) acc)))))

(define (generic-actual-expression spec)
  (cond ((and (pair? spec) (eq? (car spec) 'type-ref))
         (list 'name (cadr spec)))
        ((and (pair? spec) (eq? (car spec) 'generic-actual))
         (caddr spec))
        ((and (pair? spec) (eq? (car spec) 'generic-actual-value))
         (cadr spec))
        (else spec)))

(define (bounded-length-actual actuals env)
  (let* ((actual
         (let loop ((as actuals))
           (cond ((null? as) #f)
                 ((and (pair? (car as))
                       (eq? (car (car as)) 'generic-actual)
                       (eq? (cadr (car as)) 'max))
                  (car as))
                 ((and (pair? (car as))
                       (eq? (car (car as)) 'generic-actual-value))
                  (car as))
                 (else (loop (cdr as))))))
        (actual (or actual (and (pair? actuals) (car actuals)))))
    (if (not actual)
        (ada-internal-error "Generic_Bounded_Length needs a bound")
        (eval-expr (generic-actual-expression actual) env))))

(define (subprogram-instance target actuals env name . object-actuals)
  (let* ((params (procedure-params target))
         (ret (procedure-return target))
         (profile-names
          (unique-names
           (append (map (lambda (p) (type-name (caddr p))) params)
                   (if ret (list (type-name ret)) '()))))
         (formals (let loop ((names *generic-formal-type-names*) (acc '()))
                    (cond ((null? names) (reverse acc))
                          ((memq (car names) profile-names)
                           (loop (cdr names) (cons (car names) acc)))
                          (else (loop (cdr names) acc)))))
         (subst (map cons formals actuals))
         (clone-env (extend-env (procedure-env target))))
    (if (not (= (length formals) (length actuals)))
        (ada-internal-error "generic actual count mismatch"))
    (for-each (lambda (pair)
                (define-type! (car pair) (cdr pair) clone-env))
              subst)
    (when (pair? object-actuals)
      (for-each
       (lambda (entry)
         (define-object! (car entry)
                         (make-cell #f #t (cdr entry)) clone-env))
       (car object-actuals)))
    (define-object! '*generic-instance*
                    (make-cell #f #f #t) clone-env)
    (define-proc!
     name
     (make-procedure
      name
      (map (lambda (p)
             (list (car p) (cadr p)
                   (substitute-type (caddr p) subst)
                   (cadddr p)))
           params)
      (and ret (substitute-type ret subst))
      (procedure-decls target)
      (procedure-body target)
      clone-env)
     env)))

(define (derive-subprogram proc base param-descriptor ret-descriptor)
  (if (not (procedure-value? proc))
      proc
      (let* ((params (procedure-params proc))
             (ret (procedure-return proc))
             (mentions
              (or (and ret (type-name-matches? ret (type-name base)))
                  (let loop ((ps params))
                    (cond ((null? ps) #f)
                          ((type-name-matches? (caddr (car ps))
                                               (type-name base)) #t)
                          (else (loop (cdr ps))))))))
        (if (not mentions)
            #f
            (make-procedure
             (procedure-name proc)
             (map (lambda (p)
                    (list (car p) (cadr p)
                          (if (type-name-matches? (caddr p) (type-name base))
                              param-descriptor
                              (caddr p))
                          (cadddr p)))
                  params)
             (if (and ret (type-name-matches? ret (type-name base)))
                 ret-descriptor
                 ret)
             (procedure-decls proc)
             (procedure-body proc)
             (procedure-env proc))))))

(define (local-procedure-same-profile? name proc env)
  (let ((entry (assq name (frame-slot (car env) 2))))
    (and entry
         (let ((value (cdr entry)))
           (let loop ((ps (if (overload-set? value)
                              (overload-set-procs value)
                              (list value))))
             (cond ((null? ps) #f)
                   ((procedure-same-profile? (car ps) proc) #t)
                   (else (loop (cdr ps)))))))))

(define (local-procedure-same-profile name proc env)
  (let ((entry (assq name (frame-slot (car env) 2))))
    (and entry
         (let loop ((ps (if (overload-set? (cdr entry))
                            (overload-set-procs (cdr entry))
                            (list (cdr entry)))))
           (cond ((null? ps) #f)
                 ((and (procedure-value? (car ps))
                       (procedure-same-profile? (car ps) proc))
                  (car ps))
                 (else (loop (cdr ps))))))))

(define (symbol-qualified? name)
  (and (memv #\. (string->list (symbol->string name))) #t))

(define (derive-primitive-subprograms! base param-descriptor ret-descriptor env)
  (let* ((seen '())
         (extra
          (let loop ((ps (map cdr *package-frames*)) (acc '()))
            (cond ((null? ps) (reverse acc))
                  ((memq (car ps) env) (loop (cdr ps) acc))
                  (else (loop (cdr ps) (cons (car ps) acc))))))
         (frames (append env extra)))
    (for-each
     (lambda (frame)
       (let ((include-hidden? (memq frame env)))
       (for-each
        (lambda (entry)
          (let ((value (cdr entry)))
            (unless (or (symbol-qualified? (car entry))
                        (and (not include-hidden?)
                             (hidden-name? frame 2 (car entry))))
            (for-each
             (lambda (proc)
               (if (and (procedure-value? proc)
                        (not (memq proc seen))
                        (or include-hidden?
                            (not (procedure-hidden? proc))))
                   (begin
                     (set! seen (cons proc seen))
                     (mark-primitive! proc (type-name base))
                     (let ((derived (derive-subprogram proc base
                                                       param-descriptor
                                                       ret-descriptor)))
                       (when derived
                         (let ((local (local-procedure-same-profile
                                       (procedure-name proc) derived env)))
                           (if local
                               (mark-primitive! local
                                                (type-name param-descriptor))
                               (begin
                                 (mark-primitive! derived
                                                  (type-name param-descriptor))
                                 (register-derived-procedure! proc derived)
                                 (define-proc! (procedure-name proc)
                                               derived env)))))))))
             (reverse
              (if (overload-set? value)
                  (overload-set-procs value)
                  (list value)))))))
        (frame-slot frame 2))))
     frames)))

(define (derive-from-type! base descriptor env)
  (derive-primitive-subprograms! base descriptor descriptor env)
  (for-each
   (lambda (iname)
     (let ((iface (lookup-type iname env)))
       (when (and iface (not (eq? (type-name iface)
                                  (type-name base))))
         (derive-primitive-subprograms!
          iface descriptor descriptor env))))
   (or (interfaces-of (type-name base)) '())))

(define (primitive-override-type name params ret env)
  (let* ((candidate (make-procedure name params ret '() '() env))
         (existing (lookup-proc-local name env))
         (procs (cond ((overload-set? existing) (overload-set-procs existing))
                      (existing (list existing))
                      (else '()))))
    (let loop ((ps procs))
      (cond ((null? ps) #f)
            ((and (procedure-value? (car ps))
                  (procedure-primitive? (car ps))
                  (procedure-same-profile? (car ps) candidate)
                  (pair? params)
                  (pair? (procedure-params (car ps)))
                  (eq? (type-name (caddr (car params)))
                       (type-name (caddr (car (procedure-params (car ps)))))))
             (type-name (caddr (car params))))
            (else (loop (cdr ps)))))))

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
                             (register-string-bound-for-type!
                              type
                              (require-type
                               type
                               (eval-expr-typed default
                                                (procedure-env proc) type)
                               (symbol->string name))))
                  (list frame))
                 (ada-internal-error
                  (string-append "missing argument for "
                                 (symbol->string name)))))
            ((memq mode '(out in-out))
             (define-object! name (eval-lvalue arg caller-env) (list frame)))
            (else
             (let ((value (copy-value
                           (require-type type
                                         (eval-expr-typed arg caller-env type)
                                         (symbol->string name)))))
               (when (record-value? value)
                 (record-value-set-constrained! value #t))
               (register-string-bound-for-type! type value)
               (define-object! name (make-cell type #t value)
                               (list frame))))))
        (loop (+ index 1))))))

(define (call-closure proc arg-asts caller-env)
  (when (procedure-forward? proc)
    (raise-program-error!
     (string-append "call of unelaborated subprogram "
                    (symbol->string (procedure-name proc)))))
  (if (and (pair? (procedure-body proc))
           (eq? (car (procedure-body proc)) 'object-rename))
      (eval-name (cadr (procedure-body proc)) caller-env)
  (if (and (pair? (procedure-body proc))
           (eq? (car (procedure-body proc)) 'rename))
      (let ((target (cadr (procedure-body proc))))
        (if (and (pair? target) (eq? (car target) 'operator))
            (let ((op (cadr target)))
              (cond
                ((= (length arg-asts) 1)
                 (eval-unary op (eval-expr (cadr (car arg-asts))
                                           caller-env)))
                ((= (length arg-asts) 2)
                 (eval-binary op (cadr (car arg-asts))
                              (cadr (cadr arg-asts)) caller-env))
                (else
                 (ada-internal-error "operator rename arity"))))
            (eval-procedure-call target arg-asts caller-env)))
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
        (let ((result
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
               (if (eq? (cadr signal) 'no-value)
                   (ada-internal-error
                    (string-append "function "
                                   (symbol->string (procedure-name proc))
                                   " returned without a value"))
                   (require-type (procedure-return proc) (cadr signal)
                                 "function result"))
               (if (eq? (cadr signal) 'no-value)
                   (if #f #f)
                   (ada-internal-error "procedure returned a value"))))
          (else (ada-internal-error "invalid control signal in procedure")))))
          (finalize-controlled-in-frame! frame)
          result)))))))

;; ---------------------------------------------------------------------------
;;; Declarations
;; ---------------------------------------------------------------------------

(define (register-string-bound-for-type! type value)
  (when (and (string? value) (string-type? type) (string-high type))
    (register-string-lower-bound! value (or (string-low type) 1))
    (register-string-upper-bound! value (string-high type)))
  value)

(define (eval-object-init init type env name)
  (require-type type
                (coerce-record-assignment
                 type
                 (if init
                     (copy-value (eval-expr-typed init env type))
                     (default-value type)))
                (symbol->string name)))

(define (value-declared-type value)
  (cond ((exact-integer-value? value) (make-scalar-type 'integer 'integer min-integer max-integer))
        ((flonum-value? value)
         (make-scalar-type 'float 'float #f #f))
        ((string? value) (make-string-type 'string 1 #f))
        ((char? value) (make-scalar-type 'character 'character #f #f))
        ((boolean-value? value) (make-scalar-type 'boolean 'boolean #f #t))
        ((enum-value? value) (enum-value-type value))
    ((access-value? value) (access-value-type value))
        ((array-value? value) (array-value-type value))
        ((record-value? value) (record-value-type value))
        ((imaginary-value? value) (imaginary-value-type value))
        ((random-generator? value) (random-generator-type value))
        ((random-state? value) (random-state-type value))
        ((text-file? value)
         (list 'file-type 'ada.text_io.file_type))
        ((picture-value? value)
         (list 'picture-type 'ada.text_io.editing.picture))
        ((bounded-value? value)
         (list 'bounded-string 'bounded_string (bounded-max value)))
        ((unbounded-value? value) (make-unbounded-type 'unbounded_string))
        ((tag-value? value) (list 'tag-type 'ada.tags.tag))
        ((protected-value? value) (protected-value-type value))
        (else (ada-internal-error "cannot infer the type of a constant"))))

(define (record-declaration-env def env)
  (if (eq? (car def) 'record-extension-def)
      (let* ((spec (cadr def))
             (base-name (and (pair? spec)
                             (case (car spec)
                               ((type-ref) (cadr spec))
                               ((constrained-array) (cadr spec))
                               (else #f))))
             (base (and base-name
                        (guard (e (#t #f))
                          (lookup-type base-name env))))
             (entry (and base (assq base *record-type-envs*)))
             (entry
              (or entry
                  (and base-name
                       (let loop ((all *record-type-envs*))
                         (cond ((null? all) #f)
                               ((eq? (type-name (caar all)) base-name)
                                (car all))
                               (else (loop (cdr all)))))))))
        (if entry (append env (cdr entry)) env))
      env))

(define (decimal-valid-picture-value? item picture currency)
  (if (not (picture-value? picture))
      #f
      (let* ((text (editing-uppercase-string (picture-value-string picture)))
             (radix (let loop ((i 0))
                      (cond ((>= i (string-length text)) #f)
                            ((or (char=? (string-ref text i) #\.)
                                 (char=? (string-ref text i) #\V)) i)
                            (else (loop (+ i 1))))))
             (prefix (if radix (substring text 0 radix) text))
             (sign-run
              (let loop ((i 0) (acc '()))
                (if (and (< i (string-length prefix))
                         (memv (string-ref prefix i)
                               '(#\+ #\- #\_ #\B #\0 #\/)))
                    (loop (+ i 1)
                          (if (memv (string-ref prefix i) '(#\+ #\-))
                              (cons i acc) acc))
                    (reverse acc))))
             (digit-capacity
              (let loop ((i 0) (n 0))
                (if (>= i (string-length prefix))
                    n
                    (loop (+ i 1)
                          (if (memv (string-ref prefix i)
                                    '(#\9 #\Z #\* #\# #\$))
                              (+ n 1) n)))))
             (capacity
              (+ digit-capacity
                 (if (> (length sign-run) 1)
                     (length sign-run) 0)))
             (capacity (if (string-index-char prefix #\$ 0 0)
                           (max 0 (- capacity 1))
                           capacity))
             (negative (and (number? item) (< item 0)))
             (sign? (or (string-index-char text #\+ 0 0)
                        (string-index-char text #\- 0 0)
                        (string-index-char text #\< 0 0)))
             (digits (let loop ((v (if (number? item)
                                       (exact (truncate (abs item)))
                                       0))
                                (n 1))
                       (if (< v 10) n (loop (quotient v 10) (+ n 1))))))
        (and (or (not negative) sign?)
             (or (= capacity 0)
                 (<= digits capacity))))))

(define (decimal-round-split value fraction-digits)
  (let* ((factor (expt 10 fraction-digits))
         (scaled (exact (floor (+ (* (abs value) factor) 0.5))))
         (integer-part (quotient scaled factor))
         (fraction-part (remainder scaled factor))
         (integer-text (number->string integer-part))
         (fraction-text (number->string fraction-part))
         (fraction-text
          (if (< (string-length fraction-text) fraction-digits)
              (string-append
               (make-string (- fraction-digits
                               (string-length fraction-text))
                            #\0)
               fraction-text)
              fraction-text)))
    (list integer-text fraction-text)))

(define (decimal-image-render item picture currency fill separator radix-mark)
  (let ((picture-text (editing-uppercase-string
                       (picture-value-string picture))))
    (if (and (string-index-char picture-text #\$ 0 0)
             (> (string-length currency) 1))
        (let* ((fixed (decimal-image-string item picture "$"
                                            fill separator radix-mark))
               (position (string-char-position fixed #\$)))
          (if position
              (string-append
               (substring fixed 0 position)
               currency
               (substring fixed (+ position 1) (string-length fixed)))
              fixed))
        (decimal-image-string item picture currency fill separator
                              radix-mark))))

(define (decimal-image-string item picture currency fill separator radix-mark)
  (let* ((chars (list->vector
                 (string->list
                  (editing-uppercase-string (picture-value-string picture)))))
         (original (list->vector (vector->list chars)))
         (n (vector-length chars))
         (bracket (and (>= n 2)
                       (char=? (vector-ref chars 0) #\<)
                       (char=? (vector-ref chars (- n 1)) #\>)))
         (bracket-count
          (let loop ((i 0) (count 0))
            (if (>= i n) count
                (loop (+ i 1)
                      (if (char=? (vector-ref chars i) #\<)
                          (+ count 1) count)))))
         (floating-bracket (and bracket (> bracket-count 1)))
         (negative (< item 0))
         (radix-position
          (let loop ((i 0))
            (cond ((>= i n) n)
                  ((or (char=? (vector-ref chars i) #\.)
                       (char=? (vector-ref chars i) #\V)) i)
                  (else (loop (+ i 1))))))
         (fraction-positions
          (let loop ((i (+ radix-position 1)) (acc '()))
            (if (>= i n) (reverse acc)
                (loop (+ i 1)
                      (if (if floating-bracket
                              (memv (vector-ref chars i)
                                    '(#\9 #\Z #\* #\<))
                              (memv (vector-ref chars i)
                                    '(#\9 #\Z #\* #\# #\$)))
                          (cons i acc) acc)))))
         (fraction-digits (length fraction-positions))
         (parts (decimal-round-split item fraction-digits))
         (integer-digits (car parts))
         (fraction-digits-text (cadr parts))
         (start (if bracket 1 0))
         (sign-positions
          (let loop ((i start) (acc '()))
            (if (and (< i n)
                     (memv (vector-ref chars i)
                           '(#\+ #\- #\_ #\B #\0 #\/)))
                (loop (+ i 1)
                      (if (memv (vector-ref chars i) '(#\+ #\-))
                          (cons i acc) acc))
                (reverse acc))))
         (floating-sign (> (length sign-positions) 1))
         ;; fixed leading sign
         (fixed-sign
          (and (not floating-sign) (pair? sign-positions)
               (car sign-positions))))
    (when fixed-sign
      (let ((c (vector-ref chars fixed-sign)))
        (vector-set! chars fixed-sign
                     (if negative
                         (if (char=? c #\+) #\+ #\-)
                         (if (char=? c #\+) #\+ #\space)))))
    ;; trailing sign
    (let ((trailing
           (and (not bracket)
                (> n 0)
                (memv (vector-ref chars (- n 1)) '(#\+ #\-))
                (or (not fixed-sign)
                    (< fixed-sign (- n 1))))))
      (when trailing
        (vector-set! chars (- n 1)
                     (if negative
                         (if (char=? (vector-ref chars (- n 1)) #\+)
                             #\- #\-)
                         (if (char=? (vector-ref chars (- n 1)) #\+)
                             #\+ #\space)))))
    (let* ((sign-group-end
            (let loop ((i start))
              (if (and (< i n)
                       (memv (vector-ref chars i)
                             '(#\+ #\- #\_ #\B #\0 #\/)))
                  (loop (+ i 1)) i)))
           (integer-positions
            (append
             (if floating-sign
                 (let loop ((i start) (acc '()))
                   (if (>= i sign-group-end)
                       (reverse acc)
                       (loop (+ i 1)
                             (if (memv (vector-ref chars i)
                                       '(#\_ #\B #\0 #\/))
                                 acc (cons i acc)))))
                 '())
             (let loop ((i (if floating-sign start sign-group-end))
                        (acc '()))
               (if (>= i radix-position)
                   (reverse acc)
                   (loop (+ i 1)
                         (if (or (memv (vector-ref chars i)
                                       '(#\9 #\Z #\* #\# #\$))
                                 (and floating-bracket
                                      (char=? (vector-ref chars i) #\<)))
                             (cons i acc) acc))))))
           (has-nine
            (let loop ((i 0))
              (and (< i radix-position)
                   (or (char=? (vector-ref chars i) #\9)
                       (loop (+ i 1))))))
           (suppress-integer-zero
            (and (not has-nine) (string=? integer-digits "0")))
           (integer-text (if suppress-integer-zero "" integer-digits))
           (filled (make-vector n #f))
           (integer-index (- (length integer-positions) 1))
           (digit-index (- (string-length integer-text) 1)))
      ;; fill integer digits from right to left
      (let loop ()
        (when (and (>= digit-index 0) (>= integer-index 0))
          (vector-set! filled (list-ref integer-positions integer-index) #t)
          (vector-set! chars (list-ref integer-positions integer-index)
                       (string-ref integer-text digit-index))
          (set! digit-index (- digit-index 1))
          (set! integer-index (- integer-index 1))
          (loop)))
      ;; fill fraction digits left to right
      (let loop ((positions fraction-positions) (i 0))
        (when (and (pair? positions)
                   (< i (string-length fraction-digits-text)))
          (vector-set! filled (car positions) #t)
          (vector-set! chars (car positions)
                       (string-ref fraction-digits-text i))
          (loop (cdr positions) (+ i 1))))
      (let* ((first-digit
              (let loop ((i start))
                (cond ((>= i n) #f)
                      ((vector-ref filled i) i)
                      (else (loop (+ i 1))))))
             (currency-positions
              (let loop ((i start) (acc '()))
                (if (>= i (if floating-bracket n radix-position))
                    (reverse acc)
                    (loop (+ i 1)
                          (if (memv (vector-ref original i) '(#\# #\$))
                              (cons i acc) acc)))))
             (currency-start (and (pair? currency-positions)
                                  (apply min currency-positions)))
             (currency-end (and (pair? currency-positions)
                                (apply max currency-positions)))
             (currency-field
              (and currency-start
                   (let loop ((i currency-start) (acc '()))
                     (if (> i currency-end) (reverse acc)
                         (loop (+ i 1)
                               (if (memv (vector-ref original i)
                                         '(#\9 #\Z #\*))
                                   acc (cons i acc)))))))
             (blank-zero
              (and (= (abs item) 0) (not has-nine))))
        (if blank-zero
            (make-string n #\space)
            (let ((out (make-vector n #\space)))
              ;; initial rendering
              (let loop ((i 0))
                (when (< i n)
                  (let ((c (vector-ref chars i)))
                    (cond
                      ((and bracket (not floating-bracket)
                            (or (= i 0) (= i (- n 1))))
                       (vector-set! out i
                                    (cond ((= i 0)
                                           (if negative #\( #\space))
                                          (else
                                           (if negative #\) #\space)))))
                      ((vector-ref filled i)
                       (vector-set! out i c))
                      ((and floating-bracket (= i (- n 1)))
                       (vector-set! out i (if negative #\) #\space)))
                      ((and floating-bracket
                            (char=? (vector-ref original i) #\<))
                       (vector-set! out i #\space))
                      ((char=? c #\9) (vector-set! out i #\0))
                      ((char=? c #\Z) (vector-set! out i #\space))
                      ((char=? c #\*) (vector-set! out i fill))
                      ((char=? c #\B) (vector-set! out i #\space))
                      ((memv c '(#\_ #\/))
                       (let ((left (let loop ((j start))
                                     (and (< j i)
                                          (or (vector-ref filled j)
                                              (loop (+ j 1))))))
                             (right (let loop ((j (+ i 1)))
                                      (and (< j radix-position)
                                           (or (vector-ref filled j)
                                               (loop (+ j 1)))))))
                         (vector-set! out i
                                      (cond ((and left right) separator)
                                            ((and first-digit
                                                  (< i first-digit)
                                                  (let loop ((j start))
                                                    (and (< j i)
                                                         (or (char=?
                                                              (vector-ref chars j)
                                                              #\*)
                                                             (loop (+ j 1))))))
                                             fill)
                                            (else #\space)))))
                      ((memv c '(#\# #\$))
                       (vector-set! out i #\space))
                      ((or (char=? c #\.) (char=? c #\V))
                       (vector-set! out i radix-mark))
                      (else (vector-set! out i c))))
                  (loop (+ i 1))))
              ;; floating sign
              (when floating-sign
                (for-each (lambda (i)
                            (unless (vector-ref filled i)
                              (vector-set! out i #\space)))
                          sign-positions)
                (when (and negative first-digit)
                  (vector-set! out (- first-digit 1) #\-)))
              (when (and floating-bracket first-digit)
                (vector-set! out (- first-digit 1)
                             (if negative #\( #\space)))
              ;; currency insertion
              (when (and currency-field first-digit
                         (> currency-start radix-position))
                (let ((st currency-start))
                  (for-each
                   (lambda (i)
                     (unless (vector-ref filled i)
                       (vector-set! out i #\space)))
                   currency-field)
                  (let loop ((k 0))
                    (when (< k (string-length currency))
                      (vector-set! out (+ st k) (string-ref currency k))
                      (loop (+ k 1))))))
              (when (and currency-field first-digit
                         (<= currency-start radix-position))
                (let ((candidates
                       (let loop ((cs currency-field) (acc '()))
                         (cond ((null? cs) (reverse acc))
                               ((and (< (car cs) first-digit)
                                     (not (vector-ref filled (car cs))))
                                (loop (cdr cs) (cons (car cs) acc)))
                               (else (loop (cdr cs) acc))))))
                  (when (pair? candidates)
                    (let* ((end (apply max candidates))
                           (st (- end (- (string-length currency) 1))))
                      (for-each
                       (lambda (i)
                         (unless (vector-ref filled i)
                           (let ((left (let loop ((j start))
                                         (and (< j i)
                                              (or (vector-ref filled j)
                                                  (loop (+ j 1))))))
                                 (right (let loop ((j (+ i 1)))
                                          (and (< j radix-position)
                                               (or (vector-ref filled j)
                                                   (loop (+ j 1)))))))
                             (unless (and (memv (vector-ref original i)
                                                '(#\_ #\/))
                                          left right)
                               (vector-set! out i #\space)))))
                       currency-field)
                      (let loop ((k 0))
                        (when (< k (string-length currency))
                          (let ((pos (+ st k)))
                            (when (and (>= pos start)
                                       (not (vector-ref filled pos)))
                              (vector-set! out pos (string-ref currency k))))
                          (loop (+ k 1))))))))
              ;; all digits suppressed but currency field exists
              (when (and currency-field (not first-digit))
                (let* ((end (apply max currency-field))
                       (st (- end (- (string-length currency) 1))))
                  (for-each
                   (lambda (i)
                     (unless (vector-ref filled i)
                       (vector-set! out i #\space)))
                   currency-field)
                  (let loop ((k 0))
                    (when (< k (string-length currency))
                      (let ((pos (+ st k)))
                        (when (and (>= pos start)
                                   (not (vector-ref filled pos)))
                          (vector-set! out pos (string-ref currency k))))
                      (loop (+ k 1))))))
              (list->string
               (let loop ((i 0) (acc '()))
                 (if (>= i n)
                     (reverse acc)
                     (let ((c (vector-ref out i)))
                       (loop (+ i 1)
                             (if (char=? c #\V) acc (cons c acc)))))))))))))

(define (decimal-output-actual-named? actual name)
  (and (pair? actual) (eq? (car actual) 'generic-actual)
       (eq? (cadr actual) name)))

(define (decimal-output-num-actual actuals)
  (let loop ((as actuals))
    (cond ((null? as) #f)
          ((decimal-output-actual-named? (car as) 'num) (car as))
          ((eq? (car (car as)) 'generic-actual) (loop (cdr as)))
          (else (car as)))))

(define (resolve-decimal-num-type actual env)
  (cond
    ((not actual)
     (ada-internal-error "Decimal_Output needs a numeric type actual"))
    ((eq? (car actual) 'generic-actual)
     (let* ((expr (caddr actual))
            (name (cond ((and (pair? expr) (eq? (car expr) 'name))
                         (cadr expr))
                        ((and (pair? expr)
                              (memq (car expr) '(name select)))
                         (dotted-name expr))
                        (else #f))))
       (if name
           (or (lookup-type name env)
               (ada-internal-error "unknown decimal type actual"))
           (ada-internal-error "invalid decimal type actual"))))
    (else (resolve-type-spec actual env))))

(define (decimal-output-option actuals name default env)
  (let loop ((as actuals))
    (cond ((null? as) default)
          ((decimal-output-actual-named? (car as) name)
           (eval-expr (caddr (car as)) env))
          (else (loop (cdr as))))))

(define (make-bounded-value max text)
  (vector 'bounded-string max text))
(define (bounded-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'bounded-string)))
(define (bounded-max v) (vector-ref v 1))
(define (bounded-text v) (vector-ref v 2))
(define (bounded-set-text! v text) (vector-set! v 2 text))
(define (bounded-as-text value)
  (cond ((bounded-value? value) (bounded-text value))
        ((char? value) (string value))
        (else value)))
(define (bounded-truncate max text drop env)
  (if (<= (string-length text) max)
      text
      (let ((kind (if (and (enum-value? drop) (= (enum-value-index drop) 0))
                      'left
                      (if (and (enum-value? drop) (= (enum-value-index drop) 1))
                          'right 'error))))
        (cond ((eq? kind 'left)
               (substring text (- (string-length text) max)
                          (string-length text)))
              ((eq? kind 'right) (substring text 0 max))
              (else
               (raise (list 'ada-exception
                            *strings-length-error*
                            "bounded string too long")))))))
(define (bounded-replicate-text count text)
  (let loop ((i 0) (result ""))
    (if (>= i count) result
        (loop (+ i 1) (string-append result text)))))

(define (bounded-trim-sets text left-set right-set)
  (let ((n (string-length text)))
    (let loop-left ((left 0))
      (if (and (< left n)
               (vector-ref (array-value-elems left-set)
                           (char->integer (string-ref text left))))
          (loop-left (+ left 1))
          (let loop-right ((right n))
            (if (and (> right left)
                     (vector-ref (array-value-elems right-set)
                                 (char->integer (string-ref text (- right 1)))))
                (loop-right (- right 1))
                (substring text left right)))))))

(define (install-bounded-package! name max frame env . wide-arg)
  (let* ((wide (and (pair? wide-arg) (car wide-arg)))
         (type (list 'bounded-string 'bounded_string max))
         (integer-type (lookup-type 'integer env)))
    (define-type! 'bounded_string type (list frame))
    (define-object! 'max_length (make-cell integer-type #f max) (list frame))
    (define-object! 'null_bounded_string
                    (make-cell type #f (make-bounded-value max ""))
                    (list frame))
    (define-proc!
     'to_bounded_string
     (builtin "bounded.to_bounded_string"
              (lambda (args)
                (let ((drop (if (>= (length args) 2) (cadr args) #f)))
                  (make-bounded-value
                   max
                   (bounded-truncate max (bounded-as-text (car args)) drop env)))))
     (list frame))
    (define-proc!
     'to_string
     (builtin "bounded.to_string"
              (lambda (args) (bounded-text (car args))))
     (list frame))
    (define-proc!
     'length
     (builtin "bounded.length"
              (lambda (args) (string-length (bounded-text (car args)))))
     (list frame))
    (define-proc!
     'slice
     (builtin "bounded.slice"
              (lambda (args)
                (let* ((text (bounded-text (car args)))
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
     'element
     (builtin "bounded.element"
              (lambda (args)
                (string-ref (bounded-text (car args)) (- (cadr args) 1))))
     (list frame))
    (define-proc!
     'replace_element
     (builtin "bounded.replace_element"
              (lambda (args)
                (let* ((source (car args)) (index (cadr args))
                       (char (caddr args))
                       (text (string-copy (bounded-text source))))
                  (string-set! text (- index 1) char)
                  (bounded-set-text! source text)
                  source)))
     (list frame))
    (define-proc!
     'head
     (builtin "bounded.head"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (count (cadr args))
                       (pad (if (>= (length args) 3) (caddr args) #\space))
                       (drop (if (>= (length args) 4) (cadddr args) #f))
                       (raw (string-head text count pad)))
                  (let ((result (bounded-truncate max raw drop env)))
                    (if *statement-call*
                        (begin (bounded-set-text! source result) source)
                        (make-bounded-value max result))))))
     (list frame))
    (define-proc!
     'tail
     (builtin "bounded.tail"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (count (cadr args))
                       (pad (if (>= (length args) 3) (caddr args) #\space))
                       (drop (if (>= (length args) 4) (cadddr args) #f))
                       (raw (string-tail text count pad)))
                  (let ((result (bounded-truncate max raw drop env)))
                    (if *statement-call*
                        (begin (bounded-set-text! source result) source)
                        (make-bounded-value max result))))))
     (list frame))
    (define-proc!
     'append
     (builtin "bounded.append"
              (lambda (args)
                (let* ((source (car args))
                       (left (bounded-as-text source))
                       (right (bounded-as-text (cadr args)))
                       (drop (if (>= (length args) 3) (caddr args) #f))
                       (combined (string-append left right)))
                  (let ((text (bounded-truncate max combined drop env)))
                    (if *statement-call*
                        (begin (bounded-set-text! source text) source)
                        (make-bounded-value max text))))))
     (list frame))
    (define-proc!
     '*
     (builtin "bounded.*"
              (lambda (args)
                (let* ((count (car args))
                       (item (cadr args))
                       (text (cond ((bounded-value? item)
                                    (bounded-text item))
                                   ((char? item) (string item))
                                   (else item))))
                  (make-bounded-value
                   max
                   (bounded-truncate max
                                     (bounded-replicate-text count text)
                                     #f env)))))
     (list frame))
    (define-proc!
     'replicate
     (builtin "bounded.replicate"
              (lambda (args)
                (let* ((count (car args))
                       (text (bounded-as-text (cadr args)))
                       (drop (if (>= (length args) 3) (caddr args) #f)))
                  (make-bounded-value
                   max
                   (bounded-truncate
                    max (bounded-replicate-text count text) drop env)))))
     (list frame))
    (define-proc!
     'index_non_blank
     (builtin "bounded.index_non_blank"
              (lambda (args)
                (let* ((text (bounded-text (car args)))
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
     'count
     (builtin "bounded.count"
              (lambda (args)
                (let* ((text (bounded-text (car args)))
                       (pattern (cadr args))
                       (mapping (let loop ((as (cddr args)))
                                  (cond ((null? as) #f)
                                        ((or (character-mapping-value? (car as))
                                             (and (array-value? (car as))
                                                  (>= (vector-length
                                                       (array-value-elems
                                                        (car as)))
                                                      256))
                                             (access-value? (car as)))
                                         (car as))
                                        (else (loop (cdr as))))))
                       (text (if mapping
                                 (string-translate-by text mapping)
                                 text)))
                  (if (and (string? pattern) (= (string-length pattern) 0))
                      (raise (list 'ada-exception *strings-pattern-error*
                                   "null pattern")))
                  (if (character-set-value? pattern)
                      (let loop ((i 0) (n 0))
                        (if (>= i (string-length text)) n
                            (loop (+ i 1)
                                  (if (vector-ref
                                       (array-value-elems pattern)
                                       (char->integer (string-ref text i)))
                                      (+ n 1) n))))
                      (let ((pattern (bounded-as-text pattern)))
                        (let loop ((pos 0) (n 0))
                          (let ((found (string-find text pattern pos)))
                            (if (or (not found)
                                    (= (string-length pattern) 0))
                                n
                                (loop (+ found (string-length pattern))
                                      (+ n 1))))))))))
     (list frame))
    (define-proc!
     'index
     (builtin "bounded.index"
              (lambda (args)
                (let* ((text (bounded-text (car args)))
                       (pattern (cadr args))
                       (mapping (let loop ((as (cddr args)))
                                  (cond ((null? as) #f)
                                        ((or (character-mapping-value? (car as))
                                             (and (array-value? (car as))
                                                  (>= (vector-length
                                                       (array-value-elems
                                                        (car as)))
                                                      256))
                                             (access-value? (car as)))
                                         (car as))
                                        (else (loop (cdr as))))))
                       (text (if mapping
                                 (string-translate-by text mapping)
                                 text)))
                  (if (and (string? pattern) (= (string-length pattern) 0))
                      (raise (list 'ada-exception *strings-pattern-error*
                                   "null pattern")))
                  (if (character-set-value? pattern)
                      (let* ((membership
                              (if (and (>= (length args) 3)
                                       (enum-value? (caddr args))
                                       (= (enum-value-index (caddr args)) 1))
                                  'outside 'inside))
                             (direction
                              (if (>= (length args) 4)
                                  (strings-direction-index (cadddr args))
                                  0)))
                        (string-index-set text pattern membership
                                          (= direction 1)))
                      (let* ((pattern (bounded-as-text pattern))
                             (direction (if (and (>= (length args) 3)
                                                 (enum-value? (caddr args)))
                                            (strings-direction-index (caddr args))
                                            0))
                             (found
                              (if (= direction 0)
                                  (string-find text pattern 0)
                                  (let loop ((i (- (string-length text)
                                                   (string-length pattern))))
                                    (cond ((< i 0) #f)
                                          ((string=? (substring text i
                                                                (+ i (string-length pattern)))
                                                     pattern) i)
                                          (else (loop (- i 1))))))))
                        (if found (+ found 1) 0))))))
     (list frame))
    (define-proc!
     'bounded_slice
     (builtin "bounded.bounded_slice"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (n (string-length text))
                       (procedure? (and (>= (length args) 4)
                                        (bounded-value? (cadr args))))
                       (target (and procedure? (cadr args)))
                       (low (if procedure? (caddr args) (cadr args)))
                       (high (if procedure? (cadddr args) (caddr args))))
                  (if (or (< low 1) (> low (+ n 1))
                          (< high 0) (> high n))
                      (raise (list 'ada-exception *strings-index-error*
                                   "Bounded_Slice index out of range")))
                  (let* ((start (min (- low 1) n))
                         (limit (min high n))
                         (end (if (< limit start) start limit))
                         (result (bounded-truncate
                                  max (substring text start end) #f env)))
                    (if procedure?
                        (begin (bounded-set-text! target result) #f)
                        (make-bounded-value max result))))))
     (list frame))
    (define-proc!
     'find_token
     (builtin "bounded.find_token" (lambda (args) #f))
     (list frame))
    (define-proc!
     'insert
     (builtin "bounded.insert"
              (lambda (args)
                (let* ((text (bounded-text (car args)))
                       (before (cadr args))
                       (item (bounded-as-text (caddr args)))
                       (drop (if (>= (length args) 4) (cadddr args) #f))
                       (combined (string-append
                                  (substring text 0 (- before 1))
                                  item
                                  (substring text (- before 1)
                                             (string-length text))))
                       (result (make-bounded-value
                                max (bounded-truncate max combined drop env))))
                  (if *statement-call*
                      (begin
                        (bounded-set-text! (car args) (bounded-text result))
                        (car args))
                      result))))
     (list frame))
    (define-proc!
     'overwrite
     (builtin "bounded.overwrite"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (position (cadr args))
                       (item (bounded-as-text (caddr args)))
                       (drop (if (>= (length args) 4) (cadddr args) #f))
                       (start (- position 1))
                       (end (min (+ start (string-length item))
                                 (string-length text)))
                       (combined (string-append
                                  (substring text 0 (min start
                                                         (string-length text)))
                                  item
                                  (substring text end (string-length text)))))
                  (let ((result (bounded-truncate max combined drop env)))
                    (if *statement-call*
                        (begin (bounded-set-text! source result) source)
                        (make-bounded-value max result))))))
     (list frame))
    (define-proc!
     'replace_slice
     (builtin "bounded.replace_slice"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (low (cadr args))
                       (high (caddr args))
                       (by (bounded-as-text (cadddr args)))
                       (drop (if (>= (length args) 5)
                                 (car (cddddr args)) #f))
                       (text-length (string-length text)))
                  (if (or (< low 1) (> low (+ text-length 1))
                          (< high 0))
                      (raise (list 'ada-exception *strings-index-error*
                                   "Replace_Slice index out of range")))
                  (let* ((suffix-start (if (> low high)
                                           (- low 1)
                                           (min high text-length)))
                         (combined (string-append
                                    (substring text 0 (- low 1))
                                    by
                                    (substring text suffix-start
                                               text-length))))
                    (let ((result (bounded-truncate max combined drop env)))
                      (if *statement-call*
                          (begin (bounded-set-text! source result) source)
                          (make-bounded-value max result)))))))
     (list frame))
    (define-proc!
     'delete
     (builtin "bounded.delete"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source))
                       (from (cadr args))
                       (through (caddr args))
                       (combined
                        (if (> from through)
                            text
                            (string-append
                             (substring text 0 (- from 1))
                             (substring text (min through
                                                  (string-length text))
                                        (string-length text))))))
                  (if *statement-call*
                      (begin (bounded-set-text! source combined) source)
                      (make-bounded-value max combined)))))
     (list frame))
    (define-proc!
     'trim
     (builtin "bounded.trim"
              (lambda (args)
                (let* ((source (car args))
                       (text (bounded-text source)))
                  (if (and (>= (length args) 2)
                           (character-set-value? (cadr args)))
                      (let* ((left-set (cadr args))
                             (right-set (if (>= (length args) 3)
                                            (caddr args)
                                            left-set))
                             (result (bounded-trim-sets text left-set right-set))
                             (value (make-bounded-value max result)))
                        (if *statement-call*
                            (begin (bounded-set-text! source result) source)
                            value))
                      (let* ((side (if (>= (length args) 2)
                                       (strings-trim-side (cadr args)) 2))
                             (drop (if (>= (length args) 3)
                                       (caddr args) #f))
                             (result (bounded-truncate
                                      max (strings-trim text side) drop env))
                             (value (make-bounded-value max result)))
                        (if *statement-call*
                            (begin (bounded-set-text! source result) source)
                            value))))))
     (list frame))
    (define-proc!
     'translate
     (builtin "bounded.translate"
              (lambda (args)
                (let* ((source (car args))
                       (text (string-translate-by (bounded-text source)
                                                  (cadr args))))
                  (if *statement-call*
                      (begin (bounded-set-text! source text) source)
                      (make-bounded-value max text)))))
     (list frame))
    (when wide
      (let* ((bounded-type (lookup-type 'bounded_string (list frame)))
             (null-location (lookup-object 'null_bounded_string
                                           (list frame)))
             (to-bounded (lookup-proc 'to_bounded_string (list frame)))
             (to-string (lookup-proc 'to_string (list frame))))
        (define-type! 'bounded_wide_string bounded-type (list frame))
        (define-object!
         'null_bounded_wide_string
         (make-cell bounded-type #f (location-get null-location))
         (list frame))
        (define-proc! 'to_bounded_wide_string to-bounded (list frame))
        (define-proc! 'to_wide_string to-string (list frame))))
    (for-each
     (lambda (entry)
       (when (builtin? (cdr entry))
         (register-builtin-bounded-max! (cdr entry) max)))
     (frame-slot frame 2))
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (install-decimal-output-instance! name num-type frame default-currency default-fill default-separator default-radix)
  (define-proc!
   'length
   (builtin "decimal_output.length"
            (lambda (args)
              (let* ((pic (car args))
                     (currency (if (>= (length args) 2)
                                   (cadr args) default-currency))
                     (text (picture-value-string pic))
                     (currency-adjust
                      (if (string-index-char text #\$ 0 0)
                          (- (string-length currency) 1)
                          0))
                     (v-adjust (if (string-index-char
                                    (editing-uppercase-string text)
                                    #\V 0 0)
                                   -1 0)))
                (+ (string-length text) currency-adjust v-adjust))))
   (list frame))
  (define-proc!
   'valid
   (builtin "decimal_output.valid"
            (lambda (args)
              (let ((item (car args))
                    (pic (cadr args))
                    (currency (if (>= (length args) 3)
                                   (caddr args) default-currency)))
                (decimal-valid-picture-value? item pic currency))))
   (list frame))
  (define-proc!
   'image
   (builtin "decimal_output.image"
            (lambda (args)
              (let ((item (car args))
                    (pic (cadr args))
                    (currency (if (>= (length args) 3)
                                   (caddr args) default-currency))
                    (fill (if (>= (length args) 4)
                              (cadddr args) default-fill))
                    (separator (if (>= (length args) 5)
                                   (car (cddddr args)) default-separator))
                    (radix-mark (if (>= (length args) 6)
                                    (cadr (cddddr args)) default-radix)))
                (if (not (decimal-valid-picture-value?
                          item pic currency))
                    (raise (list 'ada-exception *layout-error*
                                 "edited output does not fit")))
                (decimal-image-render item pic currency fill separator
                                     radix-mark))))
   (list frame))
  (define-proc!
   'put
   (builtin "decimal_output.put"
            (lambda (args)
              (let* ((file (and (pair? args) (text-file? (car args))
                                (car args)))
                     (target (and (pair? args) (string? (car args))
                                  (car args)))
                     (rest (cond (file (cdr args))
                                 (target (cdr args))
                                 (else args)))
                     (item (car rest))
                     (pic (cadr rest))
                     (currency (if (>= (length rest) 3)
                                   (caddr rest) default-currency))
                     (fill (if (>= (length rest) 4)
                               (cadddr rest) default-fill))
                     (separator (if (>= (length rest) 5)
                                    (car (cddddr rest)) default-separator))
                     (radix-mark (if (>= (length rest) 6)
                                     (cadr (cddddr rest)) default-radix))
                     (result (decimal-image-render item pic currency fill
                                                   separator radix-mark)))
                (cond
                  (file
                   (text-file-put! file result)
                   #f)
                  (target
                   (if (> (string-length result) (string-length target))
                       (raise (list 'ada-exception *layout-error*
                                    "edited output does not fit")))
                   (let ((start (- (string-length target)
                                   (string-length result))))
                     (let loop ((i 0))
                       (when (< i (string-length target))
                         (string-set! target i #\space)
                         (loop (+ i 1))))
                     (let loop ((i 0))
                       (when (< i (string-length result))
                         (string-set! target (+ start i)
                                      (string-ref result i))
                         (loop (+ i 1)))))
                   #f)
                  (else
                   (display result)
                   #f)))))
   (list frame))
  frame)

(define (resolve-protected-operation op env)
  (case (car op)
    ((subprogram-forward)
     (let ((name (cadr op))
           (is-function (caddr op))
           (params (resolve-params (cadddr op) env))
           (ret (let ((r (car (cddddr op))))
                  (if r (resolve-type-spec r env) #f))))
       (list name (if is-function 'function 'procedure) params ret #f)))
    ((entry-decl)
     (list (cadr op) 'entry
           (resolve-params (cadddr op) env) #f (caddr op)))
    (else (ada-internal-error "invalid protected operation"))))

(define (exec-protected-body-decl decl env)
  (let* ((name (cadr decl))
         (items (caddr decl))
         (ops
          (map
           (lambda (item)
             (case (car item)
               ((subprogram)
                (let* ((opname (cadr item))
                       (params (resolve-params (cadddr item) env))
                       (ret (let ((r (car (cddddr item))))
                              (if r (resolve-type-spec r env) #f)))
                       (decls (cadr (cddddr item)))
                       (body (caddr (cddddr item))))
                  (list opname
                        (make-procedure opname params ret decls body env)
                        #f)))
               ((protected-entry-body)
                (let* ((opname (cadr item))
                       (family (caddr item))
                       (params (resolve-params (cadddr item) env))
                       (condition (car (cddddr item)))
                       (decls (cadr (cddddr item)))
                       (body (caddr (cddddr item))))
                  (list opname
                        (make-procedure opname params #f decls body env)
                        condition)))
               (else (ada-internal-error
                      "invalid protected body operation"))))
           items)))
    (set! *protected-bodies*
          (cons (cons name ops) *protected-bodies*))))

(define (exec-declaration decl env)
  (case (car decl)
    ((protected-type-decl)
     (let* ((name (cadr decl))
            (discriminants (caddr decl))
            (ops (map (lambda (op)
                        (resolve-protected-operation op env))
                      (cadddr decl)))
            (components (car (cddddr decl)))
            (template
             (preelaborate-protected-components
              components discriminants env))
            (type (make-protected-type name discriminants ops components
                                       env '() template))
            (existing (lookup-type name env)))
       (if (and existing (private-type? existing))
           (begin
             (set-car! existing (car type))
             (set-cdr! existing (cdr type)))
           (define-type! name type env))))
    ((protected-type-stub)
     (define-type! (cadr decl)
                   (make-protected-type (cadr decl) '() '() '()
                                        env '() '())
                   env))
    ((protected-decl)
     (let* ((name (cadr decl))
            (discriminants (caddr decl))
            (ops (map (lambda (op)
                        (resolve-protected-operation op env))
                      (cadddr decl)))
            (components (car (cddddr decl)))
            (template
             (preelaborate-protected-components
              components discriminants env))
            (type (make-protected-type name discriminants ops components
                                       env '() template)))
       (define-type! name type env)
       (define-object! name
                       (make-cell type #f (make-protected-object type))
                       env)))
    ((protected-stub)
     (let* ((name (cadr decl))
            (type (make-protected-type name '() '() '() env '() '())))
       (define-type! name type env)
       (define-object! name
                       (make-cell type #f (make-protected-object type))
                       env)))
    ((protected-body-decl)
     (exec-protected-body-decl decl env))
    ((object-decl)
     (let* ((names (cadr decl))
            (constant (caddr decl))
            (type-spec (cadddr decl))
            (type (if type-spec (resolve-type-spec type-spec env) #f))
            (init (car (cddddr decl))))
       (for-each
        (lambda (name)
          (let* ((raw-value
                  (if (and constant (not init) type)
                      #f
                      (if type
                          (eval-object-init init type env name)
                          (if init
                              (eval-expr init env)
                              (ada-internal-error
                               "named number needs an initial value")))))
                 (type (if (and constant (not init) type)
                           type
                           (or type (value-declared-type raw-value))))
                 (value (if (and (record-value? raw-value)
                                 (or constant
                                     (record-type-constrained? type)))
                            (begin
                              (record-value-set-constrained! raw-value #t)
                              raw-value)
                            raw-value))
                 (object-type
                  (if (and (string-type? type)
                           (string? value)
                           (not (string-high type)))
                      (make-string-type (type-name type)
                                        (string-lower-bound value)
                                        (string-upper-bound value))
                      type)))
            (register-string-bound-for-type! object-type value)
            (define-object! name
                            (make-cell object-type (not constant) value)
                            env)
            (when (controlled-contains? object-type)
              (set! *controlled-objects*
                    (cons (list object-type name env (car env))
                          *controlled-objects*))
              (let ((location (lookup-object name env)))
                (controlled-tree-operation!
                 (if init 'adjust 'initialize)
                 object-type location env)))))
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
                (let ((modulus (eval-expr (cadr def) env)))
                  (set! *modular-types* (cons (cons name modulus) *modular-types*))
                  (make-scalar-type name 'integer 0 (- modulus 1))))
               ((access-def)
                (make-access-type name (resolve-type-spec (cadr def) env)))
               ((access-subprogram-def)
                (make-access-type name #f))
               ((private-def) (make-private-type name))
               ((fixed-def)
                (let ((delta (eval-expr (cadr def) env))
                      (digits (and (caddr def)
                                   (eval-expr (caddr def) env)))
                      (low (if (cadddr def)
                               (eval-expr (cadddr def) env) #f))
                      (high (if (car (cddddr def))
                                (eval-expr (car (cddddr def)) env) #f)))
                  (make-fixed-type name low high digits delta delta)))
               ((float-def)
                (let ((low (if (caddr def) (eval-expr (caddr def) env) #f))
                      (high (if (cadddr def) (eval-expr (cadddr def) env) #f)))
                  (make-scalar-float-type name low high
                                          (eval-expr (cadr def) env))))
               ((enum-def)
                (make-enum-type name (cadr def)))
               ((generic-range-def)
                (make-scalar-type name 'integer min-integer max-integer))
               ((generic-enum-def)
                (make-enum-type name '(generic_first generic_middle generic_last)))
               ((array-def)
                (let* ((indices (cadr def))
                       (elem (resolve-type-spec (caddr def) env))
                       (dims (map (lambda (index)
                                    (resolve-index-definition index env))
                                  indices)))
                  (make-array-type-dims
                   name (car (car dims)) (cadr (car dims)) (caddr (car dims))
                   elem name dims)))
               ((incomplete-type-decl)
                (make-private-type name))
               ((task-interface-def)
                (register-type-interfaces! name (list name))
                (set! *interface-types* (cons name *interface-types*))
                (make-task-type name '()))
               ((interface-def)
                (let* ((progenitors (map (lambda (p) (resolve-type-spec p env))
                                         (cadr def)))
                       (interfaces
                        (apply append
                               (map (lambda (p)
                                      (cons (type-name p)
                                            (or (interfaces-of (type-name p)) '())))
                                    progenitors))))
                  (set! *interface-types* (cons name *interface-types*))
                  (register-type-interfaces! name (cons name interfaces))
                  (mark-tagged-type! name #f)
                  (make-record-type name '())))
               ((extension-private-def)
                (make-private-type name))
               ((task-type-decl)
                (make-task-type name (cadr def)))
               ((null-record-def)
                (make-record-type name '()))
               ((null-tagged-record-def)
                (mark-tagged-type! name #f)
                (make-record-type name '()))
               ((tagged-record-def)
                (mark-tagged-type! name #f)
                (let ((fields (cadr def))
                      (discriminants (caddr def))
                      (variants (cadddr def)))
                  (if (null? discriminants)
                      (make-record-type
                       name
                       (map (lambda (field)
                              (let ((type (resolve-type-spec (cadr field) env)))
                                (list (car field) type
                                      (if (and (>= (length field) 3)
                                               (caddr field))
                                          (make-field-default (caddr field) env type)
                                          (make-field-default #f env type)))))
                            fields))
                      (make-discriminated-record-type
                       name fields discriminants variants))))
               ((record-extension-def)
                (let* ((base (resolve-type-spec (cadr def) env))
                       (new-fields (caddr def))
                       (extra-specs (if (>= (length def) 4) (cadddr def) '()))
                       (extras (map (lambda (p) (resolve-type-spec p env))
                                    extra-specs))
                       (resolved
                        (map (lambda (field)
                               (let ((type (resolve-type-spec (cadr field) env)))
                                 (list (car field) type
                                       (if (and (>= (length field) 3)
                                                (caddr field))
                                           (make-field-default (caddr field) env type)
                                           (make-field-default #f env type)))))
                             new-fields)))
                  (if (not (record-type? base))
                      (ada-internal-error "type extension requires a record"))
                  (let ((interfaces
                         (append
                          (or (interfaces-of (type-name base)) '())
                          (apply append
                                 (map (lambda (p)
                                        (cons (type-name p)
                                              (or (interfaces-of (type-name p)) '())))
                                      extras)))))
                    (register-type-interfaces! name interfaces)
                    (mark-tagged-type! name (type-name base))
                    (cond
                      ((record-type-constrained? base)
                       (make-specialized-record-type
                        name (append (record-fields base) resolved)
                        (record-constraints base)))
                      ((discriminated-record-type? base)
                       (make-record-full
                        name (append (record-fields base) resolved)
                        (record-discriminants base)
                        (record-variants base) '()))
                      (else
                       (make-record-type
                        name (append (record-fields base) resolved)))))))
               ((record-def)
                (let ((fields (cadr def))
                      (discriminants (caddr def))
                      (variants (cadddr def)))
                  (if (null? discriminants)
                      (make-record-type
                       name
                       (map (lambda (field)
                              (let ((type (resolve-type-spec (cadr field) env)))
                                (list (car field) type
                                      (if (and (>= (length field) 3)
                                               (caddr field))
                                          (make-field-default (caddr field) env type)
                                          (make-field-default #f env type)))))
                            fields))
                      (make-discriminated-record-type
                       name fields discriminants
                       variants))))
               ((derived-def)
                (let* ((base (resolve-type-spec (cadr def) env))
                       (digits (and (caddr def) (eval-expr (caddr def) env)))
                       (low (and (car (cddddr def))
                                 (eval-expr (car (cddddr def)) env)))
                       (high (and (cadr (cddddr def))
                                  (eval-expr (cadr (cddddr def)) env))))
                  (case (type-tag base)
                    ((scalar)
                     (if (eq? (scalar-base base) 'float)
                         (make-scalar-float-full
                          name
                          (or low (scalar-low base))
                          (or high (scalar-high base))
                          (scalar-base-low base) (scalar-base-high base)
                          (or digits (scalar-digits base))
                          (scalar-base-digits base)
                          (or (and (cadddr def)
                                   (eval-expr (cadddr def) env))
                              (scalar-delta base))
                          (scalar-base-delta base))
                         (make-scalar-type-constrained
                          name (scalar-base base)
                          (or low (scalar-low base))
                          (or high (scalar-high base))
                          (scalar-base-low base) (scalar-base-high base))))
                    ((enum)
                     (make-enum-subtype name (enum-literals base)
                                        (enum-low base) (enum-high base)
                                        (enum-base-name base)))
                    ((array)
                     (make-array-type-dims
                      name (array-index-name base)
                      (array-low base) (array-high base)
                      (array-element-type base) name
                      (map (lambda (d) (list name (cadr d) (caddr d)))
                           (array-type-dims base))))
                    ((record)
                     (cond
                       ((record-type-constrained? base)
                        (set! *constrained-record-types*
                              (cons name *constrained-record-types*))
                        (make-specialized-record-type
                         name (record-fields base) (record-constraints base)))
                       ((discriminated-record-type? base)
                        (make-record-full
                         name (record-fields base)
                         (record-discriminants base)
                         (record-variants base) '()))
                       (else (make-record-type name (record-fields base)))))
                    ((string) (make-string-type name (string-low base)
                                                (string-high base)))
                    ((access) (make-access-type
                               name (access-type-designated base)))
                    (else base))))
               (else (ada-internal-error "unsupported type definition")))))
       (let ((existing (lookup-type name env)))
         (if (and existing (private-type? existing))
             (begin
               (set-car! existing (car descriptor))
               (set-cdr! existing (cdr descriptor))
               (set! descriptor existing))
             (define-type! name descriptor env)))
       (when (and (pair? descriptor) (eq? (type-tag descriptor) 'record)
                  (not (assq descriptor *record-type-envs*)))
         (set! *record-type-envs*
               (cons (cons descriptor
                           (record-declaration-env def env))
                     *record-type-envs*)))
       (when (memq (car def) '(generic-range-def generic-enum-def))
         (set! *generic-formal-type-names*
               (cons name *generic-formal-type-names*)))
       (cond
         ((eq? (car def) 'record-extension-def)
          (let* ((base (resolve-type-spec (cadr def) env))
                 (extras (if (>= (length def) 4)
                             (map (lambda (p) (resolve-type-spec p env))
                                  (cadddr def))
                             '())))
            (derive-from-type! base descriptor env)
            (for-each
             (lambda (extra)
               (derive-from-type! extra descriptor env))
             extras)))
         ((eq? (car def) 'derived-def)
          (let ((spec (cadr def)))
            (let* ((range-constrained
                    (and (pair? spec) (eq? (car spec) 'range-type)))
                   (base (resolve-type-spec
                          (if range-constrained
                              (list 'type-ref (cadr spec))
                              spec)
                          env)))
              (when (and range-constrained
                         (or (scalar-type? base) (enum-type? base)))
                (record-derived-type-parent! (type-name descriptor)
                                             (type-name base)))
              (if (or (scalar-type? base) (enum-type? base))
                  (derive-primitive-subprograms!
                   base
                   (if range-constrained base descriptor)
                   (if range-constrained base descriptor)
                   env))))))
       (if (enum-type? descriptor)
           (let loop ((literals (enum-literals descriptor)) (i 0))
             (when (pair? literals)
               (when (symbol? (car literals))
                 (define-object! (car literals)
                                 (make-cell descriptor #f
                                            (make-enum-value descriptor i))
                                 env))
               (loop (cdr literals) (+ i 1)))))
       (let ((aspects (if (>= (length decl) 4) (cadddr decl) '())))
         (let ((default-aspect (assq 'default_value aspects)))
           (when default-aspect
             (set! *type-default-values*
                   (cons (cons name (eval-expr (cdr default-aspect) env))
                         *type-default-values*))))
         (let ((component-aspect
                (assq 'default_component_value aspects)))
           (when component-aspect
             (set! *type-default-component-values*
                   (cons (cons name
                               (eval-expr (cdr component-aspect) env))
                         *type-default-component-values*)))))))
    ((subtype-decl)
     (let* ((name (cadr decl))
            (base (resolve-type-spec (caddr decl) env))
            (low-expr (cadddr decl))
            (high-expr (car (cddddr decl)))
            (digits-expr (cadr (cddddr decl)))
            (delta-expr (caddr (cddddr decl)))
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
          (if (eq? (scalar-base base) 'float)
              (define-type! name
                           (make-scalar-float-full
                            name
                            (or low (scalar-low base))
                            (or high (scalar-high base))
                            (scalar-base-low base) (scalar-base-high base)
                            (or (and digits-expr (eval-expr digits-expr env))
                                (scalar-digits base))
                            (scalar-base-digits base)
                            (or (and delta-expr (eval-expr delta-expr env))
                                (scalar-delta base))
                            (scalar-base-delta base))
                           env)
              (define-type! name
                           (make-scalar-type-constrained
                            name (scalar-base base) low high
                            (scalar-base-low base) (scalar-base-high base))
                           env)))
         ((array-type? base)
          (define-type! name
                       (make-array-type-dims
                        (array-base-name base)
                        (array-index-name base)
                        (or low (array-low base))
                        (or high (array-high base))
                        (array-element-type base)
                        (array-base-name base)
                        (array-type-dims base))
                       env))
         ((string-type? base)
          (define-type! name
                       (make-string-type name
                                         (or low (string-low base) 1)
                                         (or high (string-high base)))
                       env))
         ((access-type? base)
          (define-type! name
                       (make-access-type (type-name base)
                                         (access-type-designated base))
                       env))
         (else (define-type! name base env)))))
    ((subprogram-instantiation)
     (let* ((name (cadr decl))
            (target-name (cadddr decl))
            (suffix (symbol-last-suffix target-name)))
       (if (memq suffix '(equal_case_insensitive less_case_insensitive))
           (define-proc!
            name
            (builtin (string-append "case_insensitive."
                                    (symbol->string suffix))
                     (lambda (args)
                       (if (eq? suffix 'equal_case_insensitive)
                           (equal-case-insensitive (car args) (cadr args))
                           (less-case-insensitive (car args) (cadr args)))))
            env)
           (let* ((actual-specs (car (cddddr decl)))
                  (object-specs
                   (utf-filter (lambda (spec)
                                 (eq? (car spec) 'generic-actual))
                               actual-specs))
                  (type-specs
                   (utf-filter (lambda (spec)
                                 (not (memq (car spec)
                                            '(generic-actual
                                              generic-actual-value))))
                               actual-specs))
                  (object-bindings
                   (map (lambda (spec)
                          (cons (cadr spec)
                                (eval-expr (caddr spec) env)))
                        object-specs))
                  (target (or (lookup-proc target-name env)
                              (ada-internal-error
                               (string-append "generic subprogram not found: "
                                              (symbol->string target-name)))))
                  (actuals (map (lambda (spec) (resolve-type-spec spec env))
                                type-specs)))
       (if (overload-set? target)
           (let ((templates
                  (let loop ((ps (overload-set-procs target)) (acc '()))
                    (cond
                      ((null? ps) (reverse acc))
                      ((let ((profile
                              (append (map (lambda (p) (type-name (caddr p)))
                                           (procedure-params (car ps)))
                                      (let ((r (procedure-return (car ps))))
                                        (if r (list (type-name r)) '())))))
                         (any (lambda (n)
                                (memq n *generic-formal-type-names*))
                              profile))
                       (loop (cdr ps) (cons (car ps) acc)))
                      (else (loop (cdr ps) acc))))))
             (if (null? templates)
                 (ada-internal-error "no generic template found")
                 (set! target (car templates)))))
       (subprogram-instance target actuals env name object-bindings)))))
    ((subprogram-rename)
     (let* ((name (cadr decl))
            (params (resolve-params (cadddr decl) env))
            (ret (let ((r (car (cddddr decl))))
                   (if r (resolve-type-spec r env) #f)))
            (target-name (list-ref decl 5))
            (target (or (lookup-proc target-name env)
                        (let ((suffix (symbol-last-suffix target-name)))
                          (and suffix (lookup-proc suffix env)))
                        (let ((op (dotted-operator-suffix target-name)))
                          (and op (list 'operator op)))
                        (and (lookup-object target-name env)
                             (list 'object-rename target-name))
                        (ada-internal-error
                         (string-append "renamed subprogram not found: "
                                        (symbol->string target-name))))))
       (define-proc! name
                     (make-procedure
                      name params ret '()
                      (if (and (pair? target)
                               (eq? (car target) 'object-rename))
                          target
                          (list 'rename target))
                      env)
                     env)))
    ((subprogram)
     (let* ((name (cadr decl))
            (params (resolve-params (cadddr decl) env))
            (ret (let ((r (car (cddddr decl))))
                   (if r (resolve-type-spec r env) #f)))
            (decls (cadr (cddddr decl)))
            (body (caddr (cddddr decl)))
            (existing (lookup-proc-local name env))
            (primitive-type (primitive-override-type name params ret env)))
       (cond
         ((and existing (procedure-forward? existing))
          (procedure-complete! existing params ret decls body))
         ((and (overload-set? existing)
               (let loop ((ps (overload-set-procs existing)))
                 (cond ((null? ps) #f)
                       ((and (procedure-forward? (car ps))
                             (procedure-profile-matches? (car ps) params ret))
                        (procedure-complete! (car ps) params ret decls body)
                        #t)
                       (else (loop (cdr ps)))))))
         (else
          (let ((new-proc (make-procedure name params ret decls body env)))
            (when primitive-type
              (mark-primitive! new-proc primitive-type))
            (define-proc! name new-proc env))))))
    ((subprogram-forward)
     (let* ((name (cadr decl))
            (params (resolve-params (cadddr decl) env))
            (ret (let ((r (car (cddddr decl))))
                   (if r (resolve-type-spec r env) #f))))
       (let ((new-proc (make-procedure name params ret '() '() env)))
         (let ((primitive-type
                (primitive-override-type name params ret env)))
           (when primitive-type
             (mark-primitive! new-proc primitive-type)))
         (define-proc! name new-proc env))))
    ((private-part)
     (let ((saved *private-scope*))
       (set! *private-scope* #t)
       (exec-declarations (cadr decl) env)
       (set! *private-scope* saved)))
    ((incomplete-type-decl)
     (define-type! (cadr decl) (make-private-type (cadr decl)) env))
    ((extension-private-def)
     (define-type! (cadr decl) (make-private-type (cadr decl)) env))
    ((generic-object-decl) (if #f #f))
    ((task-type-decl)
     (let* ((progenitors (if (>= (length decl) 4) (cadddr decl) '()))
            (interfaces
             (apply append
                    (map (lambda (p)
                           (let ((pt (resolve-type-spec p env)))
                             (cons (type-name pt)
                                   (or (interfaces-of (type-name pt)) '()))))
                         progenitors))))
       (register-type-interfaces! (cadr decl) interfaces)
       (define-type! (cadr decl)
                     (make-task-type (cadr decl) (caddr decl)) env)))
    ((task-decl)
     (let ((type (make-task-type (cadr decl) (caddr decl))))
       (define-object! (cadr decl)
                       (make-cell type #t (make-task-value type))
                       env)))
    ((task-body-decl)
     (let* ((name (cadr decl))
            (info (vector (caddr decl) (cadddr decl) env)))
       (set! *task-bodies* (cons (cons name info) *task-bodies*))
       (let ((type (lookup-type name env)))
         (when (and type (task-type? type)
                    (null? (task-type-entries type)))
           (let ((task-env (cons (make-frame) env)))
             (exec-declarations (caddr decl) task-env)
             (execute-body (cadddr decl) task-env))))))
    ((generic-declaration)
     (let* ((formals (cadr decl))
            (unit (caddr decl)))
       (exec-declarations formals env)
       (exec-declaration unit env)
       (if (eq? (car unit) 'package-spec)
           (register-generic-package-template! (cadr unit) formals unit))))
    ((package-instantiation)
     (let* ((name (cadr decl))
            (target (caddr decl))
            (resolved (or (expand-package-alias target) target))
            (actual-specs (cadddr decl)))
       (cond
        ((eq? (symbol-last-suffix resolved) 'generic_bounded_length)
         (let* ((frame (make-frame))
                (max (bounded-length-actual actual-specs env))
                (wide? (memq resolved
                             '(ada.strings.wide_bounded.generic_bounded_length
                               wide_bounded.generic_bounded_length))))
           (install-bounded-package! name max frame env wide?)))
        ((or (eq? target 'editing.decimal_output)
             (eq? target 'ada.text_io.editing.decimal_output)
             (eq? target 'decimal_output))
           (let* ((frame (make-frame))
                  (num-type
                   (resolve-decimal-num-type
                    (decimal-output-num-actual actual-specs) env))
                  (currency (decimal-output-option
                             actual-specs 'default_currency "$" env))
                  (fill (decimal-output-option
                         actual-specs 'default_fill #\* env))
                  (separator (decimal-output-option
                              actual-specs 'default_separator #\, env))
                  (radix (decimal-output-option
                          actual-specs 'default_radix_mark #\. env)))
             (install-decimal-output-instance! name num-type frame
                                               currency fill separator radix)
             (register-package-frame! name frame)
             (mirror-package! name frame env)))
        ((or (eq? resolved 'generic_complex_types)
             (eq? (symbol-last-suffix resolved) 'generic_complex_types))
         (let* ((frame (make-frame))
                (real-type
                 (resolve-generic-float-actual actual-specs env)))
           (install-complex-types-package! name frame env real-type)))
        ((or (eq? resolved 'generic_complex_elementary_functions)
             (eq? (symbol-last-suffix resolved)
                  'generic_complex_elementary_functions))
         (let* ((frame (make-frame))
                (package-name (actual-package-name actual-specs env)))
           (install-generic-complex-elementary-package!
            name frame env package-name)))
        ((or (eq? resolved 'generic_elementary_functions)
             (eq? (symbol-last-suffix resolved)
                  'generic_elementary_functions))
         (let* ((frame (make-frame))
                (result-type
                 (resolve-generic-float-actual actual-specs env)))
           (install-generic-elementary-functions-package!
            name result-type frame env)))
        ((or (eq? resolved 'discrete_random)
             (eq? (symbol-last-suffix resolved) 'discrete_random))
         (let* ((frame (make-frame))
                (result-type
                 (resolve-discrete-random-actual actual-specs env)))
           (install-discrete-random-package! name result-type frame env)))
        ((memq (symbol-last-suffix resolved)
               '(enumeration_io integer_io float_io fixed_io decimal_io))
         (let* ((frame (make-frame))
                (suffix (symbol-last-suffix resolved))
                (actual (car actual-specs))
                (type (resolve-type-spec actual env)))
           (install-numeric-io-package! suffix type frame env)
           (register-package-frame! name frame)
           (mirror-package! name frame env)))
        (else
     (let* ((template (or (find-generic-package-template target)
                          (ada-internal-error
                           (string-append "unknown generic package "
                                          (symbol->string target)))))
            (formals (expand-generic-formals (vector-ref template 2)))
            (spec (vector-ref template 3))
            (body-decls (vector-ref template 4))
            (body-stmts (vector-ref template 5))
            (formal-frame (make-frame))
            (frame (make-frame))
            (penv (cons frame (cons formal-frame env))))
       (if (not (= (length formals) (length actual-specs)))
           (ada-internal-error "generic package actual count mismatch"))
       (for-each
        (lambda (formal actual-spec)
          (if (eq? (car formal) 'type)
              (define-in-frame! formal-frame 1 (cadr formal)
                                (resolve-type-spec actual-spec env))
              (let* ((name (cadr formal))
                     (mode (caddr formal))
                     (type (resolve-type-spec (cadddr formal) env))
                     (actual-expr (generic-actual-expression actual-spec)))
                (if (memq mode '(out in-out))
                    (define-object! name (eval-lvalue actual-expr env)
                                    (list formal-frame))
                    (let ((value
                           (copy-value
                            (require-type type
                                          (eval-expr-typed actual-expr env type)
                                          (symbol->string name)))))
                      (when (record-value? value)
                        (record-value-set-constrained! value #t))
                      (define-object! name (make-cell type #t value)
                                      (list formal-frame)))))))
        formals actual-specs)
       (register-package-frame! name frame)
       (apply-use-clauses! (cadddr spec) frame env)
       (exec-declarations (caddr spec) penv)
       (when body-decls
         (exec-declarations body-decls penv)
         (let ((signal (execute-body body-stmts penv)))
           (when (not (eq? signal 'normal))
             (ada-internal-error
              "invalid control signal in generic package body"))))
       (mirror-package! name frame env))))))
    ((separate-body-stub)
     (let ((unit (or (find-separate-unit (cadr decl))
                     (ada-internal-error "separate body not found"))))
       (exec-declaration (separate-unit-decl unit) env)))
    ((separate-subprogram-stub)
     (let ((unit (or (find-separate-unit (cadr decl))
                     (ada-internal-error "separate subprogram not found"))))
       (exec-declaration (separate-unit-decl unit) env)))
    ((package-rename)
     (let* ((name (cadr decl))
            (target (caddr decl))
            (frame (find-package-frame target)))
       (if (or frame
               (memq target
                     '(ada.strings.bounded ada.strings.wide_bounded
                       ada.strings.wide_wide_bounded
                       ada.strings.wide_unbounded
                       ada.strings.wide_wide_unbounded
                       ada.text_io.editing.decimal_output)))
           (begin
             (set! *package-aliases* (cons (cons name target) *package-aliases*))
             (when frame
               (register-package-frame! name frame)
               (remove-qualified-bindings! (car env) name)
               (mirror-package! name frame env)))
           (ada-internal-error "renamed package not found"))))
    ((package-spec)
     (let* ((name (cadr decl))
            (decls (caddr decl))
            (contexts (cadddr decl))
            (frame (make-frame))
            (penv (package-scope-env frame name env)))
       (register-package-frame! name frame)
       (apply-use-clauses! contexts frame env)
       (exec-declarations decls penv)
       (mirror-package! name frame env)))
    ((package-body)
     (let* ((name (cadr decl))
            (decls (caddr decl))
            (stmts (cadddr decl))
            (contexts (car (cddddr decl)))
            (template (find-generic-package-template name))
            (frame (or (find-package-frame name)
                       (ada-internal-error "package body without spec")))
            (penv (package-scope-env frame name env)))
       (if template
           (begin
             (vector-set! template 4 decls)
             (vector-set! template 5 stmts))
           (begin
             (apply-use-clauses! contexts frame env)
             (exec-declarations decls penv)
             (mirror-package! name frame env)
             (let ((signal (execute-body stmts penv)))
               (when (not (eq? signal 'normal))
                 (ada-internal-error
                  "invalid control signal in package body")))))))
    ((use-clause)
     (for-each (lambda (name) (import-package! name (car env) env))
               (cdr decl)))
    ((use-type-clause)
     (let* ((name (cadr decl))
            (pkg (package-parent-name name))
            (pkg (or (and pkg (expand-package-alias pkg)) pkg))
            (frame (and pkg (find-package-frame pkg)))
            (operators '(= /= < <= > >= + - * / ** & and or xor not abs mod rem)))
       (when frame
         (for-each
          (lambda (entry)
            (when (and (memq (car entry) operators)
                       (builtin? (cdr entry)))
              (import-visible-binding! (car env) 2 (car entry)
                                       (cdr entry) frame)))
          (reverse (frame-slot frame 2))))))
    ((with-clause) (if #f #f))
    (else (ada-internal-error "unknown declaration"))))

(define (exec-declarations decls env)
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
                 (param (if (>= (length handler) 3) (caddr handler) #f))
                 (matches (or (memq 'others choices)
                              (any (lambda (name)
                                     (let ((value (eval-name name env)))
                                       (and (exception-object? value)
                                            (eq? value exception))))
                                   choices))))
            (if matches
                (let ((saved-exception *current-exception*)
                      (handler-env
                       (if param
                           (let ((frame (make-frame)))
                             (define-object! param
                                             (make-cell #f #f condition)
                                             (list frame))
                             (cons frame env))
                           env)))
                  (set! *return-type* saved-return-type)
                  (set! *call-stack* saved-stack)
                  (set! *current-exception* condition)
                  (let ((result (execute-body body handler-env)))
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
  (set! *current-stmt* stmt)
  (case (car stmt)
    ((assign)
     (let* ((target (eval-lvalue (cadr stmt) env))
            (type (location-type target))
            (value (eval-expr-typed (caddr stmt) env type))
            (value (let ((entry (and (scalar-type? type)
                                     (assq (type-name type) *modular-types*))))
                     (if (and entry (exact-integer-value? value))
                         (modulo value (cdr entry))
                         value))))
       (if (controlled-contains? type)
           (controlled-tree-operation! 'finalize type target env))
       (location-set! target
                      (register-string-bound-for-type!
                       type
                       (copy-value
                        (coerce-record-assignment
                         type (require-type type value "assignment")))))
       (when (controlled-contains? type)
         (controlled-tree-operation! 'adjust type target env))
       'normal))
    ((call-stmt)
     (let ((saved *statement-call*))
       (set! *statement-call* #t)
       (guard (e (#t (set! *statement-call* saved) (raise e)))
         (eval-expr (cadr stmt) env)
         (set! *statement-call* saved)
         'normal)))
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
    ((extended-return)
     (let* ((name (cadr stmt))
            (type (resolve-type-spec (caddr stmt) env))
            (init (cadddr stmt))
            (body (car (cddddr stmt)))
            (frame (make-frame))
            (env2 (cons frame env))
            (value (if init
                       (eval-expr-typed init env2 type)
                       (default-value type))))
       (define-object! name (make-cell type #t value) env2)
       (let ((signal (execute-body body env2)))
         (cond
           ((eq? signal 'normal)
            (list 'return (location-get (lookup-object name env2))))
           ((and (pair? signal) (eq? (car signal) 'return)
                 (eq? (cadr signal) 'no-value))
            (list 'return (location-get (lookup-object name env2))))
           (else signal)))))
    ((return)
     (if (eq? (cadr stmt) 'no-value)
         (list 'return 'no-value)
         (list 'return
               (eval-expr-typed (cadr stmt) env *return-type*))))
    ((accept-stmt) (execute-accept-stmt stmt env))
    ((select-stmt) (execute-select-stmt stmt env))
    ((delay-stmt) (resume-suspended-tasks!) 'normal)
    ((abort-stmt)
     (for-each
      (lambda (expr)
        (let ((task (task-value-from-value (eval-expr expr env))))
          (if task
              (begin
                (task-value-set-done! task #t)
                (set! *suspended-tasks* (remove-eq task *suspended-tasks*))))))
      (cadr stmt))
     'normal)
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
         (let ((signal (execute-body body block-env)))
           (finalize-controlled-in-frame! frame)
           signal))))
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
    (set! *main-program-name* name)
    (if (not (null? params))
        (ada-internal-error "the main subprogram cannot have parameters"))
    (exec-declarations decls env)
    (let ((signal (execute-statements body env)))
      (cond ((eq? signal 'normal) (if #f #f))
            ((and (pair? signal) (eq? (car signal) 'return))
             (if #f #f))
            (else (ada-internal-error "invalid control signal at program level"))))
    (finalize-controlled-objects!)))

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
(define *package-aliases* '())
(define *separate-units* '())

(define (find-separate-unit name)
  (let ((entry (assq name *separate-units*)))
    (and entry (cdr entry))))

(define (separate-unit-decl body)
  (if (and (pair? body) (memq (car body) '(program subprogram-unit))
           (pair? (caddr body)))
      (caddr body)
      body))

(define (separate-unit-name body)
  (let ((decl (separate-unit-decl body)))
    (and (pair? decl) (cadr decl))))
(define *generic-package-templates* '())

(define (find-generic-package-template name)
  (let ((entry (assq name *generic-package-templates*)))
    (and entry (cdr entry))))

(define (register-generic-package-template! name formals unit)
  (let ((template (vector 'generic-package name formals unit #f #f #f)))
    (set! *generic-package-templates*
          (cons (cons name template) *generic-package-templates*))
    template))

(define (find-package-frame name)
  (let ((entry (assq name *package-frames*)))
    (and entry (cdr entry))))

(define (register-package-frame! name frame)
  (set! *package-frames* (cons (cons name frame) *package-frames*)))

(define (remove-qualified-bindings! frame prefix)
  (let ((text (string-append (symbol->string prefix) ".")))
    (let loop ((namespace 0))
      (when (< namespace 3)
        (frame-set-slot!
         frame namespace
         (let loop ((s (frame-slot frame namespace)) (acc '()))
           (cond ((null? s) (reverse acc))
                 ((and (symbol? (caar s))
                       (string-prefix? text (symbol->string (caar s))))
                  (loop (cdr s) acc))
                 (else (loop (cdr s) (cons (car s) acc))))))
        (loop (+ namespace 1))))))

(define (mirror-package! package-name frame env)
  (let loop ((namespace 0))
    (when (< namespace 3)
      (for-each
       (lambda (entry)
         (when (and (= namespace 1)
                    (not (assq (cdr entry) *type-qualified-names*)))
           (set! *type-qualified-names*
                 (cons (cons (cdr entry)
                             (symbol->string
                              (symbol-append package-name "." (car entry))))
                       *type-qualified-names*)))
         (import-visible-binding!
          (car env) namespace
          (symbol-append package-name "." (car entry))
          (cdr entry) frame))
       (reverse (frame-slot frame namespace)))
      (loop (+ namespace 1)))))

(define (package-parent-name name)
  (let ((text (symbol->string name)))
    (let loop ((i (- (string-length text) 1)))
      (cond ((< i 0) #f)
            ((char=? (string-ref text i) #\.)
             (string->symbol (substring text 0 i)))
            (else (loop (- i 1)))))))

(define (package-scope-env frame name env)
  (let ((parent (package-parent-name name)))
    (if parent
        (let ((parent-frame (find-package-frame parent)))
          (if parent-frame
              (cons frame (cons parent-frame env))
              (cons frame env)))
        (cons frame env))))

(define (run-package-spec! unit env)
  (let* ((name (cadr unit))
         (decls (caddr unit))
         (contexts (cadddr unit))
         (frame (make-frame))
         (penv (package-scope-env frame name env)))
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
         (penv (package-scope-env frame name env)))
    (apply-use-clauses! contexts frame env)
    (let ((saved *private-scope*))
      (set! *private-scope* #t)
      (exec-declarations decls penv)
      (set! *private-scope* saved))
    (mirror-package! name frame env)
    (let ((signal (execute-body stmts penv)))
      (when (not (eq? signal 'normal))
        (ada-internal-error "invalid control signal in package body")))))

(define (visible-procedure-binding value)
  (if (overload-set? value)
      (let ((visible
             (let loop ((ps (overload-set-procs value)) (acc '()))
               (cond ((null? ps) (reverse acc))
                     ((procedure-hidden? (car ps)) (loop (cdr ps) acc))
                     (else (loop (cdr ps) (cons (car ps) acc)))))))
        (cond ((null? visible) #f)
              ((null? (cdr visible)) (car visible))
              (else (make-overload-set visible))))
      (and (not (procedure-hidden? value)) value)))

(define (import-visible-binding! target-frame namespace name value source-frame
                                 . combine-builtins)
  (if (hidden-name? source-frame namespace name)
      #f
      (let ((visible (if (= namespace 2)
                         (visible-procedure-binding value)
                         value)))
        (when visible
          (if (and (pair? combine-builtins) (car combine-builtins)
                   (= namespace 2)
                   (builtin? visible))
              (let ((entry (assq name (frame-slot target-frame namespace))))
                (if (and entry
                         (or (builtin? (cdr entry))
                             (overload-set? (cdr entry))))
                    (let* ((old (cdr entry))
                           (procs (append
                                   (if (overload-set? old)
                                       (overload-set-procs old)
                                       (list old))
                                   (list visible))))
                      (define-in-frame! target-frame namespace name
                                        (make-overload-set procs)))
                    (define-in-frame! target-frame namespace name visible)))
              (define-in-frame! target-frame namespace name visible))))))

(define (import-package! package-name target-frame env)
  (let ((source-frame (find-package-frame package-name)))
    (cond
      ((not source-frame)
       (if (not (or (string-prefix? "ada." (symbol->string package-name))
                    (eq? package-name 'system)
                    (eq? package-name 'ada)))
           (ada-internal-error
            (string-append "use of unknown package "
                           (symbol->string package-name)))))
      (else
       (let loop ((namespace 0))
         (when (< namespace 3)
           (for-each
            (lambda (entry)
              (import-visible-binding! target-frame namespace
                                      (car entry) (cdr entry)
                                      source-frame #t))
            (reverse (frame-slot source-frame namespace)))
           (loop (+ namespace 1))))))))

(define (apply-use-clauses! clauses target-frame env)
  (for-each
   (lambda (clause)
     (when (eq? (car clause) 'use-clause)
       (import-package! (cadr clause) target-frame env)))
   clauses))

(define (activate-all-package-tasks!)
  (for-each (lambda (entry) (activate-tasks-in-frame! (cdr entry)))
            *package-frames*))

(define (order-package-specs specs)
  (let ((table (map (lambda (spec) (cons (cadr spec) spec)) specs)))
    (let loop ((remaining specs) (visited '()) (result '()))
      (if (null? remaining)
          (reverse result)
          (let dfs ((spec (car remaining))
                    (visited visited)
                    (result result))
            (if (memq (cadr spec) visited)
                (loop (cdr remaining) visited result)
                (let* ((contexts (cadddr spec))
                       (deps (let dep-loop ((cs contexts))
                               (cond ((null? cs) '())
                                     ((eq? (car (car cs)) 'with-clause)
                                      (cons (cadr (car cs))
                                            (dep-loop (cdr cs))))
                                     (else (dep-loop (cdr cs))))))
                       (visited (cons (cadr spec) visited)))
                  (let dep-run ((ds deps) (visited visited) (result result))
                    (if (null? ds)
                        (loop (cdr remaining) visited (cons spec result))
                        (let ((dep (assq (car ds) table)))
                          (if dep
                              (let dfs2 ((s (cdr dep)) (v visited) (r result))
                                (if (memq (cadr s) v)
                                    (dep-run (cdr ds) v r)
                                    (let ((cv (cons (cadr s) v)))
                                      (dep-run (cdr ds) cv (cons s r)))))
                              (dep-run (cdr ds) visited result))))))))))))

(define (interpret-units units)
  (set! *package-frames* '())
  (set! *package-aliases* '())
  (set! *separate-units* '())
  (set! *type-qualified-names* '())
  (set! *record-type-envs* '())
  (set! *record-specialized-from* '())
  (set! *tag-registry* '())
  (set! *string-lower-bounds* (make-hash-table eq? hash-by-identity))
  (set! *string-upper-bounds* (make-hash-table eq? hash-by-identity))
  (set! *user-operator-defined?* #f)
  (set! *derived-type-parents* '())
  (set! *generic-formal-type-names* '())
  (set! *tagged-type-parents* '())
  (set! *type-interfaces* '())
  (set! *interface-types* '())
  (set! *constrained-record-types* '())
  (set! *type-default-values* '())
  (set! *type-default-component-values* '())
  (set! *modular-types* '())
  (set! *generic-package-templates* '())
  (set! *task-bodies* '())
  (set! *activated-tasks* '())
  (set! *controlled-objects* '())
  (set! *suspended-tasks* '())
  (set! *protected-bodies* '())
  (set! *hidden-procedures* '())
  (set! *builtin-bounded-max* '())
  (set! *anonymous-type-counter* 0)
  (set! *component-default-override* #f)
  (set! *private-scope* #f)
  (set! *current-exception* #f)
  (set! *current-stmt* #f)
  (set! *return-type* #f)
  (set! *call-stack* '())
  (set! *statement-call* #f)
  (set! *standard-input-buffer* "")
  (set! *standard-input-offset* 0)
  (set! *standard-input-pending-newline* #f)
  (set! *current-input-file* #f)
  (set! *text-files* '())
  (set! *random-reset-count* 0)
  (set! *complex-type-registry* '())
  (let ((env (make-global-environment))
        (specs '())
        (bodies '())
        (subprograms '())
        (main #f))
    (for-each
     (lambda (unit)
       (case (car unit)
         ((separate-unit)
          (let ((body (caddr unit)))
            (set! *separate-units*
                  (cons (cons (separate-unit-name body) body)
                        *separate-units*))))
         ((package-spec) (set! specs (cons unit specs)))
         ((package-body) (set! bodies (cons unit bodies)))
         ((subprogram-unit) (set! subprograms (cons unit subprograms)))
         ((program)
          (if main
              (ada-internal-error "multiple main subprograms")
              (set! main unit)))
         (else (ada-internal-error "unknown compilation unit"))))
     units)
    (when (not main)
      (ada-internal-error "no main procedure or function"))
    (for-each (lambda (u) (run-package-spec! u env))
              (order-package-specs (reverse specs)))
    (for-each (lambda (u) (run-package-body! u env)) (reverse bodies))
    (for-each (lambda (u) (exec-declaration (caddr u) env))
              (reverse subprograms))
    (activate-all-package-tasks!)
    (let* ((m (program-main main))
           (params (cadddr m))
           (decls (cadr (cddddr m)))
           (body (caddr (cddddr m)))
           (main-frame (make-frame))
           (main-env (cons main-frame env)))
      (if (not (null? params))
          (ada-internal-error "the main subprogram cannot have parameters"))
      (set! *main-program-name* (cadr (program-main main)))
      (apply-use-clauses! (cadr main) main-frame env)
      (exec-declarations decls main-env)
      (activate-tasks-in-frame! main-frame)
      (set! *return-type* #f)
      (let ((signal (execute-body body main-env)))
        (cond ((eq? signal 'normal) (if #f #f))
              ((and (pair? signal) (eq? (car signal) 'return))
               (if #f #f))
              (else (ada-internal-error
                     "invalid control signal at program level"))))
      (finalize-controlled-in-frame! main-frame)
      (finalize-controlled-objects!))))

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
