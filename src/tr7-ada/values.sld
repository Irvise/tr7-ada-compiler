;;; Shared locations, type names, procedure/builtin descriptors and overload sets.
(define-library (tr7-ada values)
  (export
    make-location

    location-type
    location-mutable?
    location-get
    location-set!
    location-force-set!
    location-identity
    location-accessibility
    current-accessibility-level
    set-accessibility-level!
    make-cell
    type-tag
    type-name
    make-overload-set
    overload-set?
    overload-set-procs
    procedure-value?
    procedure-name
    procedure-params
    procedure-return
    procedure-decls
    procedure-body
    procedure-env
    procedure-set-env!
    procedure-forward?
    mark-primitive!
    procedure-primitive?
    procedure-primitive-type
    primitive-procedures-of-type
    register-derived-procedure!
    propagate-completion!
    procedure-complete!
    make-procedure
    builtin-dispatch-kind
    builtin
    builtin?
    builtin-name
    builtin-function
    builtin-kind
    builtin-data
    same-builtin-data?
    register-builtin-bounded-max!
    builtin-bounded-max
    same-procedure-binding?
    find-raw-entry
    raise-encoding-error!
    bounded-as-text
    bounded-set-text!
    bounded-text
    bounded-max
    bounded-value?
    make-bounded-value
    predefined-exception
    raise-constraint!
    raise-program-error!
    raise-argument-error!
    raise-assertion!
    make-exception-object
    make-scope-instance-marker
    scope-instance-marker?
    scope-instance-marker-same?
    exception-object?
    exception-object-name
    ada-exception-condition?
    min-integer
    max-integer
    symbol-append
    boolean-value?
    exact-integer-value?
    flonum-value?
    number-value?
    any
    iota)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) ada-internal-error caddr string-suffix?)
          (only (tr7-ada state) *argument-error* *builtin-bounded-max* *derived-procedures* *encoding-error* *predefined-exceptions* *primitive-procedures* state-set-builtin-bounded-max! state-set-derived-procedures! state-set-primitive-procedures!)
          )
  (begin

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

(define (raise-assertion! message)
  (raise (list 'ada-exception
               (predefined-exception 'assertion_error)
               message)))

(define (make-scope-instance-marker parent decl)
  (vector 'scope-instance parent decl))
(define (scope-instance-marker? value)
  (and (vector? value)
       (= (vector-length value) 3)
       (eq? (vector-ref value 0) 'scope-instance)))
(define (scope-instance-marker-same? a b)
  (cond ((eq? a b) #t)
        ((and (scope-instance-marker? a) (scope-instance-marker? b))
         (and (eq? (vector-ref a 2) (vector-ref b 2))
              (scope-instance-marker-same? (vector-ref a 1)
                                           (vector-ref b 1))))
        (else #f)))
(define (make-exception-object name) (vector 'exception name))
(define (exception-object? value)
  (and (vector? value) (eq? (vector-ref value 0) 'exception)))
(define (exception-object-name value) (vector-ref value 1))
(define (ada-exception-condition? value)
  (and (pair? value) (eq? (car value) 'ada-exception)))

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

(define *declaration-accessibility-level* 0)
(define (current-accessibility-level) *declaration-accessibility-level*)
(define (set-accessibility-level! level)
  (set! *declaration-accessibility-level* level))

(define (make-location type mutable? getter setter . extra)
  (let ((identity (and (pair? extra) (car extra)))
        (accessibility (and (pair? extra)
                            (pair? (cdr extra))
                            (cadr extra))))
    (if (or identity accessibility)
        (vector 'loc type mutable? getter setter identity accessibility)
        (vector 'loc type mutable? getter setter))))
(define (location-identity loc)
  (if (and (vector? loc) (> (vector-length loc) 5)
           (vector-ref loc 5))
      (vector-ref loc 5)
      loc))
(define (location-accessibility loc)
  (if (and (vector? loc) (> (vector-length loc) 6))
      (vector-ref loc 6)
      #f))

(define (location-type l) (vector-ref l 1))
(define (location-mutable? l) (vector-ref l 2))
(define (location-get l) ((vector-ref l 3)))
(define (location-set! l value)
  (if (not (location-mutable? l))
      (ada-internal-error "attempt to modify a constant")
      ((vector-ref l 4) value)))
(define (location-force-set! l value)
  ((vector-ref l 4) value))

(define (make-cell type mutable? value)
  (let ((box (vector value)))
    (make-location type mutable?
                   (lambda () (vector-ref box 0))
                   (lambda (v) (vector-set! box 0 v))
                   #f
                   (current-accessibility-level))))

(define (type-tag t) (car t))
(define (type-name t) (cadr t))

(define (make-overload-set procs) (vector 'overload procs))
(define (overload-set? v)
  (and (vector? v) (eq? (vector-ref v 0) 'overload)))
(define (overload-set-procs v) (vector-ref v 1))


(define (procedure-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'proc)))
(define (procedure-name v) (vector-ref v 1))
(define (procedure-params v) (vector-ref v 2))
(define (procedure-return v) (vector-ref v 3))
(define (procedure-decls v) (vector-ref v 4))
(define (procedure-body v) (vector-ref v 5))
(define (procedure-env v) (vector-ref v 6))
(define (procedure-set-env! v env) (vector-set! v 6 env))
(define (procedure-forward? v)
  (and (procedure-value? v)
       (null? (procedure-decls v))
       (null? (procedure-body v))))

(define (mark-primitive! proc type-name)
  (unless (assq proc *primitive-procedures*)
    (state-set-primitive-procedures! (cons (cons proc type-name) *primitive-procedures*))))

(define (procedure-primitive? proc)
  (and (assq proc *primitive-procedures*) #t))

(define (procedure-primitive-type proc)
  (let ((entry (assq proc *primitive-procedures*)))
    (and entry (cdr entry))))

(define (primitive-procedures-of-type type-name op-name)
  (let loop ((entries *primitive-procedures*) (acc '()))
    (cond ((null? entries) (reverse acc))
          ((and (eq? (cdr (car entries)) type-name)
                (procedure-value? (car (car entries)))
                (eq? (procedure-name (car (car entries))) op-name))
           (loop (cdr entries) (cons (car (car entries)) acc)))
          (else (loop (cdr entries) acc)))))

(define (register-derived-procedure! original derived)
  (let ((entry (assq original *derived-procedures*)))
    (if entry
        (set-cdr! entry (cons derived (cdr entry)))
        (state-set-derived-procedures! (cons (cons original (list derived)) *derived-procedures*)))))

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

(define (builtin-dispatch-kind name data)
  (cond
    ((and (pair? data) (eq? (car data) 'named)) 'named)
    ((and (pair? data) (eq? (car data) 'calendar-split)) 'calendar-split)
    ((and (pair? data) (eq? (car data) 'text-io-get-line)) 'text-io-get-line)
    ((and (pair? data) (eq? (car data) 'math)) 'math)
    ((and (pair? data) (eq? (car data) 'complex)) 'complex)
    ((and (pair? data) (eq? (car data) 'complex-math)) 'complex-math)
    ((and (pair? data) (eq? (car data) 'random)
          (string-suffix? ".uniform" name))
     'random-uniform)
    ((member name '("ada.integer_text_io.get" "integer_io.get"
                    "ada.float_text_io.get" "float_io.get"
                    "fixed_io.get" "decimal_io.get" "modular_io.get" "enumeration_io.get"))
     'get)
    ((member name '("integer_io.put" "modular_io.put" "float_io.put"
                    "fixed_io.put" "decimal_io.put"
                    "enumeration_io.put"))
     'put)
    ((string=? name "ada.strings.fixed.find_token") 'find-token)
    ((string=? name "bounded.find_token") 'bounded-find-token)
    ((string=? name "ada.strings.unbounded.find_token")
     'unbounded-find-token)
    ((string=? name "ada.text_io.get")
     'text-io-get-line)
    ((string=? name "ada.text_io.get_line") 'get-line)
    ((string=? name "complex_io.put") 'complex-io-put)
    ((string=? name "complex_io.get") 'complex-io-get)
    ((string=? name "ada.environment_variables.iterate") 'env-iterate)
    ((string=? name "wide_text_io.get") 'wide-get)
    ((string=? name "ada.real_time.split") 'real-time-split)
    ((string=? name "ada.synchronous_task_control.set_true") 'stc-set-true)
    ((string=? name "ada.synchronous_task_control.set_false") 'stc-set-false)
    ((string=? name "ada.synchronous_task_control.suspend_until_true")
     'stc-suspend)
    (else 'generic)))

(define (builtin name fn . data)
  (let ((payload (if (null? data) #f (car data))))
    (vector 'builtin name fn
            (builtin-dispatch-kind name payload)
            payload)))
(define (builtin? v) (and (vector? v) (eq? (vector-ref v 0) 'builtin)))
(define (builtin-name v) (vector-ref v 1))
(define (builtin-function v) (vector-ref v 2))
(define (builtin-kind v) (vector-ref v 3))
(define (builtin-data v)
  (if (>= (vector-length v) 5) (vector-ref v 4) #f))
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

(define (register-builtin-bounded-max! proc max)
  (state-set-builtin-bounded-max! (cons (cons proc max) *builtin-bounded-max*)))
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


(define (raise-encoding-error! message)
  (raise (list 'ada-exception *encoding-error* message)))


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
))
