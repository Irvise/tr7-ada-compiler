;;; Predefined global environment setup plus numeric/complex package handlers.
(define-library (tr7-ada interpreter-environment)
  (export actual-package-name
          container-comparator-symbol
          container-function-value-closure
          container-hash-function-closure
          execute-complex-builtin
          execute-complex-math-builtin
          execute-math-builtin
          generic-actual-function-procedure
          install-generic-elementary-functions-package!
          make-global-environment
          queue-actual-package-name
          resolve-generic-float-actual)
  (import (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (tr7-ada util)
          (tr7-ada state)
          (tr7-ada exact-numbers)
          (tr7-ada numeric-support)
          (tr7-ada values)
          (tr7-ada types)
          (tr7-ada env)
          (tr7-ada simple-packages)
          (tr7-ada numerics)
          (tr7-ada text-io)
          (tr7-ada utf-encoding)
          (tr7-ada strings)
          (tr7-ada formatting)
          (tr7-ada runtime-values)
          (tr7-ada representations)
          (tr7-ada attributes)
          (tr7-ada controlled)
          (tr7-ada unchecked)
          (tr7-ada tasking)
          (tr7-ada containers)
          (tr7-ada names)
          (tr7-ada package-runtime)
          (tr7-ada checks)
          (tr7-ada evaluator-attributes)
          (tr7-ada evaluator-lvalues)
          (tr7-ada evaluator-types)
          (tr7-ada evaluator-defaults)
          (tr7-ada evaluator-operators)
          (tr7-ada evaluator-calls)
          (tr7-ada evaluator-statements)
          (tr7-ada evaluator-expressions)
          (tr7-ada evaluator-declarations)
          )
  (begin

(define (make-builtins) '())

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
               (if (numeric-real? re) (asan-flonum re) (complex-re re))
               (if (numeric-real? im) (asan-flonum im) (complex-im im)))))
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
                 (numeric-real? value))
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
      ((+ -)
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

(define (container-comparator-symbol expr)
  (cond ((and (pair? expr) (eq? (car expr) 'string))
         (string->symbol (cadr expr)))
        ((and (pair? expr) (eq? (car expr) 'name)) (cadr expr))
        (else '<)))

(define (generic-actual-function-procedure spec env)
  (and spec
       (let* ((expr (generic-actual-expression spec))
              (name (cond ((and (pair? expr) (eq? (car expr) 'name))
                           (cadr expr))
                          ((and (pair? expr) (eq? (car expr) 'select))
                           (dotted-name expr))
                          (else #f))))
         (and name
              (let ((proc (lookup-proc name env)))
                (cond ((procedure-value? proc) proc)
                      ((overload-set? proc)
                       (and (pair? (overload-set-procs proc))
                            (car (overload-set-procs proc))))
                      (else #f)))))))

(define (container-function-value-closure proc key-type env)
  (lambda (a b)
    (eval-procedure-call
     proc
     (list (list 'pos (list 'pref-location (make-cell key-type #f a)))
           (list 'pos (list 'pref-location (make-cell key-type #f b))))
     env)))

(define (container-hash-function-closure proc key-type env)
  (lambda (value)
    (eval-procedure-call
     proc
     (list (list 'pos (list 'pref-location (make-cell key-type #f value))))
     env)))

(define (queue-actual-package-name spec)
  (and spec
       (let ((expr (generic-actual-expression spec)))
         (cond ((and (pair? expr) (eq? (car expr) 'name)) (cadr expr))
               ((and (pair? expr) (eq? (car expr) 'select))
                (dotted-name expr))
               ((symbol? spec) spec)
               (else #f)))))

(define (call-container-procedure-on-location proc location env)
  (eval-procedure-call
   proc (list (list 'pos (list 'pref-location location))) env))

(define (call-container-procedure-on-key-element proc key-location element-location env)
  (eval-procedure-call
   proc (list (list 'pos (list 'pref-location key-location))
              (list 'pos (list 'pref-location element-location)))
   env))

(define (container-current-task-hook) *current-task*)

(define (make-global-environment)
  (set-container-hooks! eval-expr eval-lvalue default-value
                        call-container-procedure-on-location
                        call-container-procedure-on-key-element
                        eval-expr-typed
                        container-current-task-hook)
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
    (define-type! 'float (make-scalar-float-type 'float #f #f 6) env)
    (define-type! 'short_float
                 (make-scalar-float-type 'short_float #f #f 6) env)
    (define-type! 'long_float
                 (make-scalar-float-type 'long_float #f #f 15) env)
    (define-type! 'long_long_float
                 (make-scalar-float-type 'long_long_float #f #f 15) env)
    (define-type! 'duration (make-scalar-type 'duration 'float -1.0e9 1.0e9) env)
    (define-type! 'boolean (make-scalar-type 'boolean 'boolean #f #t) env)
    (define-type! 'character
                 (make-scalar-type 'character 'character
                                   (integer->char 0) (integer->char 255)) env)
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
    (install-calendar-formatting-package! env)
    (install-calendar-time-zones-package! env)
    (install-calendar-arithmetic-package! env)
    (install-real-time-package! env)
    (install-synchronous-task-control-package! env)
    (install-dynamic-priorities-package! env)
    (install-tags-package! env)
    (install-exceptions-package! env)
    ;; Ada.Assertions is installed after the predefined exception objects
    ;; are created below.
    (install-task-identification-package! env)
    (install-strings-package! env)
    (install-unbounded-package! env)
    (install-editing-package! env)
    (install-text-io-package! env)
    (install-unbounded-io-package! env)
    (install-wide-text-io-package! env)
    (install-text-io-child-packages! env)
    (install-wide-strings-package! env)
    (install-wide-wide-package! env)
    (install-utf-encoding-package! env)
    (install-characters-handling! env)
    (install-numerics-package! env)
    (install-elementary-functions-package! env)
    (install-predefined-complex-packages! env)
    (install-float-random-package! env)
    (let ((address-type (make-scalar-type 'address 'integer 0 2305843009213693951))
          (integer-type (lookup-type 'integer env))
          (frame (make-frame)))
      (define-type! 'address address-type env)
      (define-object! 'null_address
                      (make-cell address-type #f 0) env)
      (define-type! 'address address-type (list frame))
      (define-object! 'null_address
                      (make-cell address-type #f 0) (list frame))
      (define-object! 'min_int
                      (make-cell integer-type #f min-integer) (list frame))
      (define-object! 'max_int
                      (make-cell integer-type #f max-integer) (list frame))
      (define-object! 'storage_unit
                      (make-cell integer-type #f 8) (list frame))
      (define-object! 'word_size
                      (make-cell integer-type #f 64) (list frame))
      (define-object! 'max_binary_modulus
                      (make-cell integer-type #f 4294967296) (list frame))
      (define-object! 'max_nonbinary_modulus
                      (make-cell integer-type #f 4294967295) (list frame))
      (define-object! 'max_digits
                      (make-cell integer-type #f 18) (list frame))
      (define-object! 'max_mantissa
                      (make-cell integer-type #f 127) (list frame))
      (define-object! 'fine_delta
                      (make-cell (lookup-type 'float env) #f 1.0e-6)
                      (list frame))
      (define-object! 'tick
                      (make-cell (lookup-type 'duration env) #f 0.001)
                      (list frame))
      (let ((priority-type
             (make-scalar-type 'system.priority 'integer 0 30))
            (interrupt-priority-type
             (make-scalar-type 'system.interrupt_priority 'integer 31 31)))
        (define-type! 'priority priority-type (list frame))
        (define-type! 'interrupt_priority interrupt-priority-type (list frame))
        (define-object! 'default_priority
                        (make-cell priority-type #f 15) (list frame)))
      (register-package-frame! 'system frame)
      (mirror-package! 'system frame env))
    (install-extra-modular-packages! env)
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
       (let ((object (make-exception-object name))
             (text-frame (find-package-frame 'ada.text_io)))
         (set! *predefined-exceptions*
               (cons (cons name object) *predefined-exceptions*))
         (define-object! name (make-cell #f #f object) env)
         (when (and text-frame
                    (memq name '(status_error mode_error name_error use_error
                                 device_error end_error data_error
                                 layout_error)))
           (define-object! name (make-cell #f #f object)
                           (list text-frame)))))
     '(constraint_error program_error storage_error tasking_error
       assertion_error capacity_error
       status_error mode_error name_error use_error device_error end_error
       data_error layout_error))
    (define-object! 'ada.containers.capacity_error
                    (make-cell #f #f (predefined-exception 'capacity_error))
                    env)
    (let ((cframe (find-package-frame 'ada.containers)))
      (when cframe
        (define-object! 'capacity_error
                        (make-cell #f #f
                                   (predefined-exception 'capacity_error))
                        (list cframe))))
    (install-assertions-package! env)
    (install-directories-package! env)
    (install-command-line-package! env)
    (install-environment-variables-package! env)
    (let ((text-frame (find-package-frame 'ada.text_io)))
      (when text-frame
        (mirror-package! 'ada.text_io text-frame env)
        (mirror-package! 'text_io text-frame env)))
    (set! *layout-error* (predefined-exception 'layout_error))
    (set! *data-error* (predefined-exception 'data_error))
    (define-object! 'ada.text_io.layout_error
                    (make-cell #f #f (predefined-exception 'layout_error))
                    env)
    env))

))
