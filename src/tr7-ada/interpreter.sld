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
  (export interpret-units set-trace! call-stack)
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
          (tr7-ada tasking)
          (tr7-ada containers)
          (tr7-ada names)
          (tr7-ada checks))
  (begin

;; ---------------------------------------------------------------------------
;;; Small helpers
;; ---------------------------------------------------------------------------


(define (box-value? value)
  (and (pair? value)
       (eq? (car value) 'box)
       (null? (cdr value))))

(define (set-trace! value) (set! *trace?* value))
(define (call-stack) *call-stack*)


(define (trace-line label name depth)
  (display (make-string (* 2 depth) #\space))
  (display label)
  (display " ")
  (display name)
  (newline))

;; ---------------------------------------------------------------------------
;;; Random number generator values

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
                    spec
                    (make-field-default spec env type)))
              (make-field-default #f env type))))
    (list (car field) type default)))

(define (concrete-record-fields type env)
  ;; Assumes discriminant names are already bound in env. Returns resolved
  ;; components in declaration order.
  (let* ((env (record-env-with-declaration type env))
         (fixed (map (lambda (field) (resolve-record-field field env))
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

;; ---------------------------------------------------------------------------
;;; Constructors / images
;; ---------------------------------------------------------------------------

(define (make-builtins) '())

;; ---------------------------------------------------------------------------
;;; Global environment
;; ---------------------------------------------------------------------------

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

(define (frame-lookup-type frame name)
  (let ((entry (frame-lookup-entry frame 1 name)))
    (and entry (cdr entry))))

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

(define (complex-io-data-error!)
  (raise (list 'ada-exception *data-error*
               "invalid complex numeric input")))

(define (make-complex-io-source-vector read unread position)
  (vector read unread position))

(define (complex-io-source-read src) ((vector-ref src 0)))
(define (complex-io-source-unread src) ((vector-ref src 1)))
(define (complex-io-source-position src) ((vector-ref src 2)))

(define (make-complex-io-file-source file)
  (make-complex-io-source-vector
   (lambda () (text-file-input-char file))
   (lambda () (text-file-unread-char file))
   (lambda () #f)))

(define (make-complex-io-string-source string)
  (let ((index 0)
        (length (string-length string)))
    (make-complex-io-source-vector
     (lambda ()
       (if (< index length)
           (let ((ch (string-ref string index)))
             (set! index (+ index 1))
             ch)
           #f))
     (lambda ()
       (when (> index 0)
         (set! index (- index 1))))
     (lambda () index))))

(define (complex-io-skip-whitespace src)
  (let loop ()
    (let ((ch (complex-io-source-read src)))
      (cond ((not ch) #f)
            ((char-whitespace? ch) (loop))
            (else (complex-io-source-unread src) #t)))))

(define (complex-io-delimiter? ch)
  (or (char-whitespace? ch)
      (char=? ch #\,)
      (char=? ch #\()
      (char=? ch #\))))

(define (complex-io-read-token src)
  (let loop ((chars '()))
    (let ((ch (complex-io-source-read src)))
      (cond
        ((not ch)
         (if (null? chars) #f (list->string (reverse chars))))
        ((complex-io-delimiter? ch)
         (complex-io-source-unread src)
         (if (null? chars) "" (list->string (reverse chars))))
        (else (loop (cons ch chars)))))))

(define (complex-io-parse-real token)
  (and (string? token)
       (> (string-length token) 0)
       (let* ((len (string-length token))
              (normalized
               (if (char=? (string-ref token (- len 1)) #\.)
                   (string-append token "0")
                   token))
              (value (string->number normalized)))
         (and (real? value) value))))

(define (complex-io-parse-complex src)
  (complex-io-skip-whitespace src)
  (let* ((first-char (complex-io-source-read src))
         (parenthesized? (and first-char (char=? first-char #\()))
         (_ (cond ((not first-char) (complex-io-data-error!))
                  (parenthesized? #f)
                  (else (complex-io-source-unread src)))))
    (when parenthesized?
      (complex-io-skip-whitespace src))
    (let* ((tok1 (complex-io-read-token src))
           (re (complex-io-parse-real tok1)))
      (when (not re) (complex-io-data-error!))
      (complex-io-skip-whitespace src)
      (let ((separator (complex-io-source-read src)))
        (cond ((not separator) (complex-io-data-error!))
              ((char=? separator #\,) #f)
              (else (complex-io-source-unread src))))
      (complex-io-skip-whitespace src)
      (let* ((tok2 (complex-io-read-token src))
             (im (complex-io-parse-real tok2)))
        (when (not im) (complex-io-data-error!))
        (let ((token-end (complex-io-source-position src)))
          (if parenthesized?
              (begin
                (complex-io-skip-whitespace src)
                (let ((close (complex-io-source-read src)))
                  (if (and close (char=? close #\)))
                      (list re im (complex-io-source-position src))
                      (begin
                        (when close (complex-io-source-unread src))
                        (complex-io-data-error!)))))
              (list re im token-end)))))))

(define (complex-io-put-image re im fore aft exp)
  (string-append "("
                 (render-floating-image re fore aft exp)
                 ","
                 (render-floating-image im fore aft exp)
                 ")"))

(define (execute-complex-io-put proc args env)
  (let* ((data (builtin-data proc))
         (frame (list-ref data 2))
         (entries (evaluate-raw-args args env))
         (named-file (find-raw-entry entries 'file))
         (named-to (find-raw-entry entries 'to))
         (named-item (find-raw-entry entries 'item))
         (pos0 (find-raw-entry entries 0))
         (pos1 (find-raw-entry entries 1))
         (mode (cond (named-file 'file)
                     (named-to 'to)
                     ((and pos0 (text-file? (cdr pos0))) 'file)
                     ((and pos0 (string? (cdr pos0))) 'to)
                     (else 'default-file)))
         (item-entry (or named-item
                         (if (eq? mode 'default-file) pos0 pos1)))
         (target (cond ((eq? mode 'to) (cdr (or named-to pos0)))
                       ((eq? mode 'file)
                        (and (or named-file
                                 (and pos0 (text-file? (cdr pos0)) pos0))
                             (cdr (or named-file
                                      (and pos0 (text-file? (cdr pos0)) pos0)))))
                       (else #f))))
    (when (not item-entry)
      (ada-internal-error "Complex_IO.Put needs an Item"))
    (let* ((item (cdr item-entry))
           (_ (when (not (complex-value? item))
                (ada-internal-error "Complex_IO.Put needs a Complex item")))
           (re (complex-re item))
           (im (complex-im item))
           (param-base (cond ((eq? mode 'to) 2)
                             ((eq? mode 'file) 2)
                             (else 1)))
           (aft (numeric-param entries 'aft param-base
                               (io-frame-default frame 'default_aft 5)))
           (exp (numeric-param entries 'exp (+ param-base 1)
                               (io-frame-default frame 'default_exp 3))))
      (if (eq? mode 'to)
          (let* ((base (complex-io-put-image re im 1 aft exp))
                 (target-length (string-length target))
                 (padding (max 0 (- target-length (string-length base)))))
            (if (> (string-length base) target-length)
                (raise (list 'ada-exception *layout-error*
                             "Complex_IO.Put target string is too short")))
            (let ((image
                   (string-append
                    "("
                    (render-floating-image re 1 aft exp)
                    ","
                    (make-string padding #\space)
                    (render-floating-image im 1 aft exp)
                    ")")))
              (write-put-target! target image)))
          (let* ((fore (numeric-param entries 'fore param-base
                                      (io-frame-default frame 'default_fore 2)))
                 (image (complex-io-put-image re im fore aft exp)))
            (write-put-target! target image))))))

(define (stc-object-argument args)
  (when (not (= (length args) 1))
    (ada-internal-error "Suspension_Object operation needs one argument"))
  (assoc-value-expr (car args)))

(define (execute-stc-set-true args env)
  (let* ((obj (eval-expr (stc-object-argument args) env))
         (waiting-location (record-field-location obj 'waiting))
         (waiting (location-get waiting-location)))
    (if (and waiting (task-value? waiting))
        (begin
          (location-set! waiting-location #f)
          (resume-task-now! waiting))
        (location-set! (record-field-location obj 'state) #t))
    #f))

(define (execute-stc-set-false args env)
  (let ((obj (eval-expr (stc-object-argument args) env)))
    (location-set! (record-field-location obj 'state) #f)
    #f))

(define (execute-stc-suspend args env)
  (let* ((obj (eval-expr (stc-object-argument args) env))
         (state-location (record-field-location obj 'state))
         (waiting-location (record-field-location obj 'waiting)))
    (cond
      ((location-get state-location)
       (location-set! state-location #f)
       #f)
      ((location-get waiting-location)
       (raise-program-error!
        "Suspend_Until_True already has a waiting task"))
      ((not *current-task*)
       (raise-program-error!
        "Suspend_Until_True would block the environment task"))
      (else
       (location-set! waiting-location *current-task*)
       (yield-current-task! #t)
       (location-set! waiting-location #f)
       (location-set! state-location #f)
       #f))))

(define (calendar-split-named-arg-expr args name)
  (let loop ((as args))
    (cond ((null? as) #f)
          ((and (eq? (caar as) 'named)
                (eq? (cadr (car as)) name))
           (assoc-value-expr (car as)))
          (else (loop (cdr as))))))

(define (calendar-split-positional-count args)
  (let loop ((as args) (n 0))
    (if (null? as)
        n
        (loop (cdr as) (if (eq? (caar as) 'pos) (+ n 1) n)))))

(define (calendar-split-positional-boolean-target? args position env)
  (let ((entry (list-ref args position)))
    (and entry
         (eq? (car entry) 'pos)
         (let ((location
                (guard (e (#t #f))
                  (eval-lvalue (cadr entry) env))))
           (and location
                (let ((type (location-type location)))
                  (and (pair? type)
                       (eq? (type-name type) 'boolean))))))))

(define (calendar-split-set-out! args name position value env)
  (let ((expr (assoc-arg-expr args name position)))
    (when expr
      (location-set! (eval-lvalue expr env) value))))

(define (execute-calendar-split proc args env)
  (let* ((variant (cadr (builtin-data proc)))
         (default-tz
          (lambda (expr)
            (if expr
                (let ((value (eval-expr expr env)))
                  (if (number? value) value 0))
                0))))
    (cond
      ((eq? variant 'calendar)
       (let* ((date-expr (assoc-arg-expr args 'date 0))
              (date (eval-expr date-expr env))
              (values (calendar-split-time-values date 0))
              (year (list-ref values 0))
              (month (list-ref values 1))
              (day (list-ref values 2))
              (seconds (list-ref values 7)))
         (calendar-split-set-out! args 'year 1 year env)
         (calendar-split-set-out! args 'month 2 month env)
         (calendar-split-set-out! args 'day 3 day env)
         (calendar-split-set-out! args 'seconds 4 seconds env)))
      ((eq? variant 'formatting-seconds)
       (let* ((seconds-expr (assoc-arg-expr args 'seconds 0))
              (seconds (eval-expr seconds-expr env))
              (values (calendar-split-day-duration-values seconds)))
         (calendar-split-set-out! args 'hour 1 (list-ref values 0) env)
         (calendar-split-set-out! args 'minute 2 (list-ref values 1) env)
         (calendar-split-set-out! args 'second 3 (list-ref values 2) env)
         (calendar-split-set-out! args 'sub_second 4 (list-ref values 3) env)))
      ((eq? variant 'formatting)
       (let* ((positional-count (calendar-split-positional-count args))
              (named-seconds (calendar-split-named-arg-expr args 'seconds))
              (named-dateish
               (or (calendar-split-named-arg-expr args 'date)
                   (calendar-split-named-arg-expr args 'year)
                   (calendar-split-named-arg-expr args 'month)
                   (calendar-split-named-arg-expr args 'day)))
              (named-hms
               (or (calendar-split-named-arg-expr args 'hour)
                   (calendar-split-named-arg-expr args 'minute)
                   (calendar-split-named-arg-expr args 'second)
                   (calendar-split-named-arg-expr args 'sub_second)))
              (first-assoc (and (pair? args) (car args)))
              (first-expr (and first-assoc (assoc-value-expr first-assoc)))
              (first-type
               (and first-expr
                    (guard (e (#t #f))
                      (infer-expression-type first-expr env))))
              (duration-form?
               (cond
                 (named-dateish #f)
                 (named-seconds #t)
                 ((and (pair? first-type)
                       (eq? (type-name first-type) 'ada.calendar.time))
                  #f)
                 ((and (pair? first-type)
                       (or (eq? (type-name first-type) 'duration)
                           (eq? (type-name first-type)
                                'ada.calendar.day_duration)))
                  #t)
                 ((and first-expr
                       (eq? (caar args) 'pos))
                  (let ((value (guard (e (#t #f))
                                 (eval-expr first-expr env))))
                    (and (number? value) (< value 100000.0))))
                 (else #f)))
              (day-seconds-form?
               (or named-seconds
                   (and (not named-hms) (<= positional-count 7))))
              (date-expr (assoc-arg-expr args 'date 0))
              (date (and (not duration-form?)
                         (eval-expr date-expr env))))
         (cond
           (duration-form?
            (let* ((seconds-expr (assoc-arg-expr args 'seconds 0))
                   (seconds (eval-expr seconds-expr env))
                   (values (calendar-split-day-duration-values seconds)))
              (calendar-split-set-out! args 'hour 1 (list-ref values 0) env)
              (calendar-split-set-out! args 'minute 2 (list-ref values 1) env)
              (calendar-split-set-out! args 'second 3 (list-ref values 2) env)
              (calendar-split-set-out!
               args 'sub_second 4 (list-ref values 3) env)))
           (day-seconds-form?
            (let* ((tz-expr (assoc-arg-expr args 'time_zone 6))
                   (tz (default-tz tz-expr))
                   (values (calendar-split-time-values date tz))
                   (year (list-ref values 0))
                   (month (list-ref values 1))
                   (day (list-ref values 2))
                   (seconds (list-ref values 7)))
              (calendar-split-set-out! args 'year 1 year env)
              (calendar-split-set-out! args 'month 2 month env)
              (calendar-split-set-out! args 'day 3 day env)
              (calendar-split-set-out! args 'seconds 4 seconds env)
              (calendar-split-set-out! args 'leap_second 5 #f env)))
           (else
            (let* ((named-leap
                    (calendar-split-named-arg-expr args 'leap_second))
                   (has-leap?
                    (or named-leap
                        (>= positional-count 10)
                        (and (= positional-count 9)
                             (calendar-split-positional-boolean-target?
                              args 8 env))))
                   (tz-position (if has-leap? 9 8))
                   (tz-expr (assoc-arg-expr args 'time_zone tz-position))
                   (tz (default-tz tz-expr))
                   (values (calendar-split-time-values date tz)))
              (calendar-split-set-out! args 'year 1 (list-ref values 0) env)
              (calendar-split-set-out! args 'month 2 (list-ref values 1) env)
              (calendar-split-set-out! args 'day 3 (list-ref values 2) env)
              (calendar-split-set-out! args 'hour 4 (list-ref values 3) env)
              (calendar-split-set-out! args 'minute 5 (list-ref values 4) env)
              (calendar-split-set-out! args 'second 6 (list-ref values 5) env)
              (calendar-split-set-out!
               args 'sub_second 7 (list-ref values 6) env)
              (when has-leap?
                (calendar-split-set-out!
                 args 'leap_second 8 #f env)))))))
      ((eq? variant 'arithmetic-difference)
       (let* ((left-expr (assoc-arg-expr args 'left 0))
              (right-expr (assoc-arg-expr args 'right 1))
              (left (eval-expr left-expr env))
              (right (eval-expr right-expr env))
              (values (calendar-arithmetic-difference-values left right)))
         (calendar-split-set-out! args 'days 2 (list-ref values 0) env)
         (calendar-split-set-out! args 'seconds 3 (list-ref values 1) env)
         (calendar-split-set-out!
          args 'leap_seconds 4 (list-ref values 2) env))))
    #f))

(define (execute-real-time-split args env)
  (let* ((time-expr (assoc-arg-expr args 't 0))
         (sc-expr (assoc-arg-expr args 'sc 1))
         (ts-expr (assoc-arg-expr args 'ts 2))
         (time (eval-expr time-expr env))
         (unit 1000000000)
         (q (quotient time unit))
         (r (remainder time unit))
         (sc (if (< r 0) (- q 1) q))
         (ts (if (< r 0) (+ r unit) r)))
    (location-set! (eval-lvalue sc-expr env) sc)
    (location-set! (eval-lvalue ts-expr env) ts)
    #f))

(define (execute-environment-variables-iterate args env)
  (when (not (= (length args) 1))
    (ada-internal-error "Environment_Variables.Iterate needs one Process"))
  (let* ((value (eval-expr (assoc-value-expr (car args)) env))
         (proc (cond ((access-value? value)
                      (when (null-access? value)
                        (raise-constraint!
                         "Environment_Variables.Iterate has null Process"))
                      (location-get (access-value-cell value)))
                     ((or (procedure-value? value) (builtin? value)) value)
                     (else
                      (ada-internal-error
                       "Environment_Variables.Iterate needs a procedure")))))
    (for-each
     (lambda (entry)
       (call-procedure-with-values proc (list (car entry) (cdr entry)) env))
     (environment-variables-list))
    #f))

(define (execute-complex-io-get proc args env)
  (let* ((data (builtin-data proc))
         (complex-type (cadr data))
         (raw-first (and (pair? args)
                         (assoc-value-expr (car args))))
         (first-value (and raw-first (eval-expr raw-first env)))
         (explicit-file? (and first-value (text-file? first-value)))
         (explicit-source? (and first-value (string? first-value)))
         (item-expr (assoc-arg-expr
                     args 'item
                     (cond ((or explicit-file? explicit-source?) 1)
                           (else 0))))
         (item-location (eval-lvalue item-expr env))
         (last-expr (if explicit-source?
                        (assoc-arg-expr args 'last 2)
                        #f))
         (source
          (cond
            (explicit-source?
             (make-complex-io-string-source first-value))
            (explicit-file?
             (make-complex-io-file-source first-value))
            (else
             (make-complex-io-file-source *current-input-file*))))
         (parsed (complex-io-parse-complex source))
         (re (car parsed))
         (im (cadr parsed))
         (end-position (caddr parsed)))
    (location-set! item-location
                   (make-complex-value complex-type re im))
    (when last-expr
      (let ((lower (string-lower-bound first-value))
            (last-location (eval-lvalue last-expr env)))
        (location-set!
         last-location
         (+ lower (- end-position 1)))))
    #f))

(define (install-generic-complex-io-package! name frame env package-name)
  (let* ((resolved (or (expand-package-alias package-name) package-name))
         (source-frame (find-package-frame resolved))
         (complex-type (and source-frame
                            (frame-lookup-type source-frame 'complex)))
         (integer-type (lookup-type 'integer env)))
    (when (not complex-type)
      (ada-internal-error "Complex_IO needs a Complex_Types instance"))
    (let* ((real-type (complex-type-real-type complex-type))
           (digits (or (scalar-digits real-type) 6)))
      (define-object! 'default_fore
                      (make-cell integer-type #t 2) (list frame))
      (define-object! 'default_aft
                      (make-cell integer-type #t (max 0 (- digits 1)))
                      (list frame))
      (define-object! 'default_exp
                      (make-cell integer-type #t 3) (list frame)))
    (define-proc!
     'put
     (builtin "complex_io.put"
              (lambda (args) #f)
              (list 'complex-io complex-type frame))
     (list frame))
    (define-proc!
     'get
     (builtin "complex_io.get"
              (lambda (args) #f)
              (list 'complex-io complex-type frame))
     (list frame))
    (register-package-frame! name frame)
    (mirror-package! name frame env)))

(define (install-extra-modular-packages! env)
  (let ((se-frame (make-frame))
        (stream-frame (make-frame))
        (containers-frame (make-frame)))
    (let ((se-type
           (make-scalar-type 'system.storage_elements.storage_element
                             'integer 0 255)))
      (define-type! 'storage_element se-type (list se-frame))
      (set! *modular-types*
            (cons (cons 'system.storage_elements.storage_element 256)
                  *modular-types*))
      (register-package-frame! 'system.storage_elements se-frame)
      (mirror-package! 'system.storage_elements se-frame env))
    (let ((stream-type
           (make-scalar-type 'ada.streams.stream_element 'integer 0 255)))
      (define-type! 'stream_element stream-type (list stream-frame))
      (set! *modular-types*
            (cons (cons 'ada.streams.stream_element 256)
                  *modular-types*))
      (register-package-frame! 'ada.streams stream-frame)
      (mirror-package! 'ada.streams stream-frame env))
    (let ((count-type
           (make-scalar-type 'ada.containers.count_type 'integer
                             0 4294967295))
          (hash-type
           (make-scalar-type 'ada.containers.hash_type 'integer
                             0 4294967295)))
      (define-type! 'count_type count-type (list containers-frame))
      (define-type! 'hash_type hash-type (list containers-frame))
      (set! *modular-types*
            (cons (cons 'ada.containers.hash_type 4294967296)
                  *modular-types*))
      (register-package-frame! 'ada.containers containers-frame)
      (mirror-package! 'ada.containers containers-frame env))))

(define (install-wide-text-io-package! env)
  (let* ((text-frame (find-package-frame 'ada.text_io))
         (frame (make-frame)))
    (let loop ((namespace 0))
      (when (< namespace 3)
        (for-each
         (lambda (entry)
           (define-in-frame! frame namespace (car entry) (cdr entry)))
         (reverse (frame-slot text-frame namespace)))
        (loop (+ namespace 1))))
    (define-proc!
     'get
     (builtin "wide_text_io.get" (lambda (args) #f))
     (list frame))
    (register-package-frame! 'ada.wide_text_io frame)
    (mirror-package! 'ada.wide_text_io frame env)))

(define (call-container-procedure-on-location proc location env)
  (eval-procedure-call
   proc (list (list 'pos (list 'pref-location location))) env))

(define (call-container-procedure-on-key-element proc key-location element-location env)
  (eval-procedure-call
   proc (list (list 'pos (list 'pref-location key-location))
              (list 'pos (list 'pref-location element-location)))
   env))

(define (container-current-task-hook) *current-task*)
(define (container-queue-yield-hook) (yield-current-task! #t))
(define (container-queue-wake-hook task) (resume-task-now! task))

(define (make-global-environment)
  (set-container-evaluators! eval-expr eval-lvalue default-value
                             call-container-procedure-on-location
                             call-container-procedure-on-key-element
                             eval-expr-typed
                             container-current-task-hook
                             container-queue-yield-hook
                             container-queue-wake-hook)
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

;; ---------------------------------------------------------------------------
;;; Type resolution
;; ---------------------------------------------------------------------------


(define (numeric-get-target-value proc item-location value)
  (let* ((data (and proc (builtin-data proc)))
         (kind (and (pair? data) (cadr data)))
         (type (location-type item-location)))
    (if (and (eq? kind 'modular)
             (scalar-type? type)
             (or (not (exact-integer-value? value))
                 (and (scalar-low type)
                      (< value (scalar-low type)))
                 (and (scalar-high type)
                      (> value (scalar-high type)))))
        (raise (list 'ada-exception *data-error*
                     "modular input outside base range"))
        (numeric-target-value item-location value))))

(define (execute-numeric-get proc args env)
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
                          (numeric-get-target-value proc item-location value)))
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
                          (numeric-get-target-value proc item-location value)))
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
              ((integer modular)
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

(define (execute-wide-text-get args env)
  (let* ((raw-first (and (pair? args) (assoc-value-expr (car args))))
         (first-value (and raw-first (eval-expr raw-first env)))
         (explicit-file? (and first-value (text-file? first-value)))
         (file (if explicit-file? first-value *current-input-file*))
         (target-expr (if explicit-file?
                          (and (pair? (cdr args))
                               (assoc-value-expr (cadr args)))
                          raw-first))
         (location (eval-lvalue target-expr env))
         (target (location-get location)))
    (if (string? target)
        (let loop ((i 0))
          (when (< i (string-length target))
            (let ((ch (text-file-input-char file)))
              (if ch
                  (begin (string-set! target i ch) (loop (+ i 1)))
                  (raise (list 'ada-exception
                               (predefined-exception 'end_error)
                               "Wide_Text_IO.Get: end of file"))))))
        (let ((ch (text-file-input-char file)))
          (if ch
              (location-set! location ch)
              (raise (list 'ada-exception
                           (predefined-exception 'end_error)
                           "Wide_Text_IO.Get: end of file")))))
    (text-file-sync-position! file)
    #f))

(define (text-io-arg-positional-expressions args)
  (let loop ((as args) (acc '()))
    (cond ((null? as) (reverse acc))
          ((eq? (caar as) 'pos)
           (loop (cdr as) (cons (cadr (car as)) acc)))
          (else (loop (cdr as) acc)))))

(define (text-io-expression-type-name expr env)
  (let ((type (guard (e (#t #f))
                (infer-expression-type expr env))))
    (and (pair? type) (type-name type))))

(define (text-io-single-file-expression? expr env)
  (let ((name (text-io-expression-type-name expr env)))
    (or (memq name '(ada.text_io.file_type file_type text_io.file_type))
        (let ((value (guard (e (#t #f)) (eval-expr expr env))))
          (text-file? value)))))

(define (text-io-make-line-value data line)
  (let ((kind (cadr data)))
    (if (eq? kind 'unbounded)
        (make-unbounded (string-copy line))
        (let* ((max (caddr data))
               (type (cadddr data)))
          (when (> (string-length line) max)
            (raise (list 'ada-exception
                         *strings-length-error*
                         "Get_Line: bounded string overflow")))
          (make-bounded-value max (string-copy line))))))

(define (execute-text-io-get-line proc args env)
  (let* ((data (builtin-data proc))
         (named-file (calendar-split-named-arg-expr args 'file))
         (named-item (calendar-split-named-arg-expr args 'item))
         (positional (text-io-arg-positional-expressions args))
         (count (length positional))
         (file-expr #f)
         (item-expr #f))
    (cond
      ((>= count 2)
       (set! file-expr (car positional))
       (set! item-expr (cadr positional)))
      ((= count 1)
       (cond
         (named-file
          (set! file-expr named-file)
          (set! item-expr (car positional)))
         (named-item
          (set! item-expr named-item)
          (set! file-expr (car positional)))
         ((text-io-single-file-expression? (car positional) env)
          (set! file-expr (car positional)))
         (else
          (set! item-expr (car positional)))))
      (else
       (set! file-expr named-file)
       (set! item-expr named-item)))
    (when named-file (set! file-expr named-file))
    (when named-item (set! item-expr named-item))
    (let* ((file (if file-expr
                     (eval-expr file-expr env)
                     *current-input-file*))
           (line (text-io-read-line! file))
           (value (text-io-make-line-value data line)))
      (if item-expr
          (begin
            (location-set! (eval-lvalue item-expr env) value)
            #f)
          value))))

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
         (_ (when (and (text-file? file)
                       (eq? (text-file-kind file) 'file)
                       (not (= (text-file-mode file) 0)))
              (raise (list 'ada-exception
                           (predefined-exception 'mode_error)
                           "Get_Line requires a file of mode In_File"))))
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
     (let* ((name (or (cadr index) 'integer))
            (it (lookup-type name env)))
       (cond
         ((and it (scalar-type? it)
               (or (not (equal? (scalar-low it) (scalar-base-low it)))
                   (not (equal? (scalar-high it) (scalar-base-high it)))))
          (list name (scalar-low it) #f))
         ((and it (enum-type? it) (>= (length it) 5))
          (list name (make-enum-value it (enum-low it)) #f))
         (else (list name #f #f)))))
    ((eq? (car index) 'index-attribute-range)
     (let ((value (eval-expr (cadr index) env)))
       (if (and (pair? value) (eq? (car value) 'range))
           (list 'integer (cadr value) (caddr value) #t)
           (ada-internal-error "invalid array index attribute range"))))
    ((eq? (car index) 'index-range)
     (let* ((name (or (cadr index) 'integer))
            (it (lookup-type name env))
            (low (eval-expr (caddr index) env))
            (high (eval-expr (cadddr index) env)))
       (when it
         (cond
           ((scalar-type? it)
            (set! low (coerce-integral-exact low))
            (set! high (coerce-integral-exact high))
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
       (list name low high #t)))
    (else
     (let ((it (lookup-type (cadr index) env)))
       (cond
         ((and it (scalar-type? it))
          (list (cadr index) (scalar-low it) (scalar-high it) #t))
         ((and it (enum-type? it))
          (list (cadr index)
                (make-enum-value it (enum-low it))
                (make-enum-value it (enum-high it)) #t))
         (else (ada-internal-error "invalid array index type")))))))

(define (specialize-record-type-with-constraints base constraints env)
  (let* ((discs (record-discriminants base))
         (decl-env (let ((entry (assq base *record-type-envs*)))
                     (and entry (cdr entry))))
         (env2 (extend-env
                (if decl-env
                    (append env decl-env)
                    env)))
         (named-constraints
          (let loop ((cs constraints) (acc '()))
            (cond ((null? cs) (reverse acc))
                  ((and (pair? (car cs))
                        (eq? (caar cs) 'named-constraint))
                   (loop (cdr cs) (cons (car cs) acc)))
                  (else (loop (cdr cs) acc)))))
         (positional-constraints
          (let loop ((cs constraints) (acc '()))
            (cond ((null? cs) (reverse acc))
                  ((and (pair? (car cs))
                        (eq? (caar cs) 'named-constraint))
                   (loop (cdr cs) acc))
                  (else (loop (cdr cs) (cons (car cs) acc)))))))
    (if (> (length positional-constraints) (length discs))
        (ada-internal-error "too many discriminant constraints"))
    (let loop ((ds discs) (pos-index 0) (bindings '()))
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
                 (named (let find ((cs named-constraints))
                          (cond ((null? cs) #f)
                                ((eq? (cadr (car cs)) name) (car cs))
                                (else (find (cdr cs))))))
                 (positional
                  (and (< pos-index (length positional-constraints))
                       (list-ref positional-constraints pos-index)))
                 (constraint-expr
                  (if named
                      (caddr named)
                      positional))
                 (value
                  (require-type
                   type
                   (if constraint-expr
                       (eval-expr-typed constraint-expr env2 type)
                       (if (caddr d)
                           (eval-expr-typed (caddr d) env2 type)
                           (raise-constraint!
                            "discriminated record needs discriminant values")))
                   "discriminant constraint")))
            (define-object! name (make-cell type #f value) env2)
            (loop (cdr ds)
                  (if (and positional (not named))
                      (+ pos-index 1)
                      pos-index)
                  (cons (list name type value) bindings)))))))

(define (constrain-range-type base low high)
  (cond
    ((scalar-type? base)
     (let* ((low (if (and low (number? low)
                          (eq? (scalar-base base) 'integer)
                          (not (exact-integer? low)))
                     (let ((v (exact low))) (if (integer? v) v low))
                     low))
            (high (if (and high (number? high)
                           (eq? (scalar-base base) 'integer)
                           (not (exact-integer-value? high)))
                      (let ((v (exact high))) (if (integer? v) v high))
                      high))
            (low (if (and low (eq? (scalar-base base) 'integer)
                          (exact-rational? low))
                     (coerce-integral-exact low)
                     low))
            (high (if (and high (eq? (scalar-base base) 'integer)
                           (exact-rational? high))
                      (coerce-integral-exact high)
                      high))
            (low (if (and low (exact-rational? low)
                          (eq? (scalar-base base) 'float))
                     (exact-rational->flonum low)
                     low))
            (high (if (and high (exact-rational? high)
                           (eq? (scalar-base base) 'float))
                      (exact-rational->flonum high)
                      high))
            (base-low (scalar-base-low base))
            (base-high (scalar-base-high base)))
       (if (or (and base-low (number-value? low) (< low base-low))
               (and base-high (number-value? high) (> high base-high))
               (and (scalar-low base) (number-value? low)
                    (< low (scalar-low base)))
               (and (scalar-high base) (number-value? high)
                    (> high (scalar-high base))))
           (raise-constraint! "subtype range is outside the base type"))
       (let ((result
              (if (eq? (scalar-base base) 'float)
                  (make-scalar-float-full
                   (symbol-append (type-name base) "-range")
                   low high base-low base-high
                   (scalar-digits base) (scalar-base-digits base)
                   (scalar-delta base) (scalar-base-delta base))
                  (make-scalar-type-constrained
                   (symbol-append (type-name base) "-range")
                   (scalar-base base) low high base-low base-high))))
         (let ((base-default (type-default-value (type-name base))))
           (when base-default
             (set! *type-default-values*
                   (cons (cons (type-name result) base-default)
                         *type-default-values*))))
         (record-subtype-base! result base)
         (let ((preds (static-predicates-for base)))
           (when (pair? preds)
             (set! *static-predicates*
                   (cons (cons result preds) *static-predicates*))))
         result)))
    ((enum-type? base)
     (let* ((literal-index
             (lambda (v)
               (cond
                 ((enum-value? v) (enum-value-index v))
                 ((char? v)
                  (let loop ((ls (enum-literals base)) (i 0))
                    (cond ((null? ls) #f)
                          ((and (char? (car ls)) (char=? (car ls) v)) i)
                          (else (loop (cdr ls) (+ i 1))))))
                 ((symbol? v)
                  (let loop ((ls (enum-literals base)) (i 0))
                    (cond ((null? ls) #f)
                          ((and (symbol? (car ls)) (eq? (car ls) v)) i)
                          (else (loop (cdr ls) (+ i 1))))))
                 (else #f))))
            (li (literal-index low))
            (hi (literal-index high)))
       (if (and li hi)
           (begin
             (if (or (< li (enum-low base)) (> hi (enum-high base)))
                 (raise-constraint! "subtype range is outside the base type"))
             (let ((result
                    (make-enum-subtype
                     (symbol-append (type-name base) "-range")
                     (enum-literals base) li hi (enum-base-name base))))
               (record-subtype-base! result base)
               (let ((preds (static-predicates-for base)))
                 (when (pair? preds)
                   (set! *static-predicates*
                         (cons (cons result preds) *static-predicates*))))
               result))
           (ada-internal-error
            "enumeration range bounds must be enumeration values"))))
    (else
     (ada-internal-error "range constraints require a discrete type"))))

(define (resolve-task-discriminants discriminants env)
  (map (lambda (d)
         (let* ((name (car d))
                (dtype (resolve-type-spec (cadr d) env))
                (default
                 (and (>= (length d) 3) (caddr d)
                      (eval-expr-typed (caddr d) env dtype))))
           (list name dtype default)))
       discriminants))

(define (specialize-task-type-with-constraints base constraints env)
  (let* ((discs (task-type-discriminants base))
         (named-constraints
          (let loop ((cs constraints) (acc '()))
            (cond ((null? cs) (reverse acc))
                  ((and (pair? (car cs))
                        (eq? (caar cs) 'named-constraint))
                   (loop (cdr cs) (cons (car cs) acc)))
                  (else (loop (cdr cs) acc)))))
         (positional-constraints
          (let loop ((cs constraints) (acc '()))
            (cond ((null? cs) (reverse acc))
                  ((and (pair? (car cs))
                        (eq? (caar cs) 'named-constraint))
                   (loop (cdr cs) acc))
                  (else (loop (cdr cs) (cons (car cs) acc)))))))
    (if (> (length positional-constraints) (length discs))
        (raise-constraint! "too many task discriminant constraints"))
    (let loop ((ds discs) (pos-index 0) (bindings '()))
      (if (null? ds)
          (make-task-type
           (task-type-name base) (task-type-entries base) discs
           (reverse (map (lambda (b) (cons (car b) (caddr b)))
                         bindings)))
          (let* ((d (car ds))
                 (name (car d))
                 (dtype (cadr d))
                 (named (let find ((cs named-constraints))
                          (cond ((null? cs) #f)
                                ((eq? (cadr (car cs)) name) (car cs))
                                (else (find (cdr cs))))))
                 (positional
                  (and (< pos-index (length positional-constraints))
                       (list-ref positional-constraints pos-index)))
                 (constraint-expr (if named (caddr named) positional))
                 (value
                  (cond
                    (constraint-expr
                     (eval-expr-typed constraint-expr env dtype))
                    ((caddr d) (caddr d))
                    (else
                     (raise-constraint!
                      "task discriminants need values")))))
            (loop (cdr ds)
                  (if (and positional (not named))
                      (+ pos-index 1)
                      pos-index)
                  (cons (list name dtype value) bindings)))))))

(define (install-task-discriminants! task-type frame)
  (let ((scope (list frame)))
    (for-each
     (lambda (entry)
       (let* ((name (car entry))
              (dtype (cadr entry))
              (constraint (assq name (task-type-constraints task-type)))
              (value (if constraint (cdr constraint) (caddr entry))))
         (when (or constraint value)
           (define-object! name (make-cell dtype #t value) scope))))
     (task-type-discriminants task-type))))

(define (type-assoc-eq key alist)
  (let loop ((rest alist))
    (cond ((null? rest) #f)
          ((eq? (caar rest) key) (car rest))
          (else (loop (cdr rest))))))

(define (register-access-type-level! type)
  (when (and type (access-type? type))
    (let ((entry (type-assoc-eq type *access-type-levels*)))
      (if entry
          (set-cdr! entry (current-accessibility-level))
          (set! *access-type-levels*
                (cons (cons type (current-accessibility-level))
                      *access-type-levels*))))))

(define (register-access-type-owner! type frame)
  (when (and type (access-type? type) frame)
    (let ((entry (type-assoc-eq type *access-type-owners*)))
      (if entry
          (set-cdr! entry frame)
          (set! *access-type-owners*
                (cons (cons type frame) *access-type-owners*))))))

(define (access-type-owner-frame type)
  (let ((entry (and type (type-assoc-eq type *access-type-owners*))))
    (and entry (cdr entry))))

(define (register-controlled-allocation! cell type owner env)
  (when (and cell owner)
    (set! *controlled-allocations*
          (cons (list cell type owner env) *controlled-allocations*))))

(define (unregister-controlled-allocation! cell)
  (set! *controlled-allocations*
        (let loop ((entries *controlled-allocations*) (keep '()))
          (cond ((null? entries) (reverse keep))
                ((eq? (car (car entries)) cell)
                 (loop (cdr entries) keep))
                (else
                 (loop (cdr entries) (cons (car entries) keep)))))))

(define (access-type-accessibility-level type)
  (let ((entry (type-assoc-eq type *access-type-levels*)))
    (if entry
        (cdr entry)
        (let ((name (and type (type-name type))))
          (and name
               (let loop ((rest *access-type-levels*))
                 (cond ((null? rest) #f)
                       ((eq? (type-name (caar rest)) name)
                        (cdar rest))
                       (else (loop (cdr rest))))))))))

(define (subtype-ultimate-base type)
  (let loop ((t type) (depth 0))
    (if (> depth 64)
        t
        (let ((entry (type-assoc-eq t *type-base-descriptors*)))
          (if entry
              (loop (cdr entry) (+ depth 1))
              t)))))

(define (record-subtype-base! desc base)
  (unless (eq? desc base)
    (set! *type-base-descriptors*
          (cons (cons desc (subtype-ultimate-base base))
                *type-base-descriptors*))))

(define (static-predicates-for type)
  (let ((entry (type-assoc-eq type *static-predicates*)))
    (and entry (cdr entry))))

(define (make-static-predicate expr env name type kind)
  (vector 'static-predicate expr env name type kind))

(define (predicate-kind pred)
  (if (>= (vector-length pred) 6) (vector-ref pred 5) 'static))

(define (evaluate-static-predicate pred value)
  (let* ((expr (vector-ref pred 1))
         (env (vector-ref pred 2))
         (name (vector-ref pred 3))
         (type (vector-ref pred 4))
         (frame (make-frame))
         (cell (make-cell type #f value)))
    (define-object! name cell (list frame))
    (let ((result (eval-expr expr (cons frame env))))
      (if (boolean-value? result) result #t))))

(define (value-satisfies-static-predicates? type value)
  (let ((preds (static-predicates-for type)))
    (if (not (pair? preds))
        #t
        (let loop ((ps preds))
          (cond ((null? ps) #t)
                ((evaluate-static-predicate (car ps) value) (loop (cdr ps)))
                (else #f))))))

(define (install-static-predicates! desc base aspects env name)
  (when (and desc (not (eq? desc base)))
    (record-subtype-base! desc base))
  (when desc
    (let* ((inherited (or (static-predicates-for base) '()))
           (static-aspect (assq 'static_predicate aspects))
           (dynamic-aspect (assq 'dynamic_predicate aspects))
           (own (append
                 (if static-aspect
                     (list (make-static-predicate
                            (cdr static-aspect) env name desc 'static))
                     '())
                 (if dynamic-aspect
                     (list (make-static-predicate
                            (cdr dynamic-aspect) env name desc 'dynamic))
                     '())))
           (preds (append inherited own)))
      (when (pair? preds)
        (let ((existing (type-assoc-eq desc *static-predicates*)))
          (if existing
              (set-cdr! existing preds)
              (set! *static-predicates*
                    (cons (cons desc preds) *static-predicates*))))))))

(define (value-satisfies-enabled-predicates? type value)
  (let ((preds (static-predicates-for type)))
    (if (not (pair? preds))
        #t
        (let loop ((ps preds))
          (cond
            ((null? ps) #t)
            ((let* ((pred (car ps))
                    (kind (predicate-kind pred))
                    (policy (if (eq? kind 'dynamic)
                                *dynamic-predicate-policy*
                                *static-predicate-policy*)))
               (or (not (eq? policy 'check))
                   (evaluate-static-predicate pred value)))
             (loop (cdr ps)))
            (else #f))))))

(define (check-runtime-predicates! type value where)
  (when (and (not *suppress-predicate-checks*)
             (pair? (static-predicates-for type)))
    (unless (value-satisfies-enabled-predicates? type value)
      (raise-assertion!
       (string-append where ": subtype predicate failed for "
                      (symbol->string (type-name type)))))))

(set-runtime-predicate-checker! check-runtime-predicates!)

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
       (if (or (private-type? base)
               (and (access-type? base)
                    (private-type? (access-type-designated base))))
           (let ((placeholder (make-private-type base-name)))
             (set! *deferred-constrained-types*
                   (cons (list placeholder spec env base)
                         *deferred-constrained-types*))
             placeholder)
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
            (let ((low (car bounds))
                  (high (cadr bounds)))
              (when (and (number? low) (number? high) (<= low high)
                         (or (< low 1) (> high max-integer)))
                (raise-constraint!
                 "string index constraint is outside Positive"))
              (make-string-type (type-name base) low high))))
         ((task-type? base)
          (specialize-task-type-with-constraints base constraints env))
         ((record-type? base)
          (specialize-record-type-with-constraints base constraints env))
         ((protected-type? base)
          (specialize-protected-type-with-constraints base constraints env))
         ((and (container-vector-type? base)
               (container-vector-type-bounded? base))
          (let* ((capacity-constraint
                  (let loop ((cs constraints))
                    (cond
                      ((null? cs) #f)
                      ((and (pair? (car cs))
                            (eq? (car (car cs)) 'named-constraint)
                            (eq? (cadr (car cs)) 'capacity))
                       (car cs))
                      (else (loop (cdr cs))))))
                 (constraint
                  (or capacity-constraint
                      (if (= (length constraints) 1)
                          (car constraints)
                          (ada-internal-error
                           "bounded container needs a Capacity constraint"))))
                 (expr (if (and (pair? constraint)
                                (eq? (car constraint) 'named-constraint))
                           (caddr constraint)
                           constraint))
                 (capacity (eval-expr expr env)))
            (if (or (not (exact-integer-value? capacity))
                    (< capacity 0))
                (raise-constraint! "invalid bounded container capacity")
                (make-container-vector-type
                 (type-name base)
                 (container-vector-type-element base)
                 (container-vector-type-index base)
                 (container-vector-type-eq base)
                 (container-vector-type-first base)
                 capacity))))
         ((and (access-type? base)
               (string-type? (access-type-designated base)))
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
                            (ada-internal-error "invalid string range")))))
                 (designated (access-type-designated base)))
            (make-access-type
             (type-name base)
             (make-string-type (type-name designated)
                               (car bounds) (cadr bounds)))))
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
                            (let ((index-type
                                   (and (symbol? (car base-dim))
                                        (lookup-type (car base-dim) env))))
                              (when (and index-type
                                         (not (dim-null-range?
                                               (car bounds) (cadr bounds)))
                                         (not (and
                                               (bound-in-index-subtype?
                                                (car bounds) index-type)
                                               (bound-in-index-subtype?
                                                (cadr bounds) index-type))))
                                (raise-constraint!
                                 "array index constraint outside index subtype")))
                            (list (car base-dim) (car bounds) (cadr bounds) #t)))
                        constraints (array-type-dims designated))))
              (let* ((array-desc
                      (make-array-type-dims
                       (type-name designated) (array-index-name designated)
                       (cadr (car new-dims)) (caddr (car new-dims))
                       (array-element-type designated)
                       (array-base-name designated) new-dims))
                     (result
                      (if (access-type? base)
                          (make-access-type (type-name base) array-desc)
                          array-desc)))
                (set! *array-subtype-descriptors*
                      (cons array-desc *array-subtype-descriptors*))
                result))))))))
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
    ((base-type-ref)
     (let ((base (lookup-type (cadr spec) env)))
       (if (not base)
           (ada-internal-error
            (string-append "undeclared base type "
                           (symbol->string (cadr spec))))
           (subtype-ultimate-base base))))
    ((class-wide-ref)
     (let ((base (lookup-type (cadr spec) env)))
       (if (not base)
           (ada-internal-error
            (string-append "undeclared class-wide type "
                           (symbol->string (cadr spec)))))
       (make-class-wide-type (symbol-append (type-name base) "-class")
                             base)))
    ((not-null-spec)
     (let ((inner (resolve-type-spec (cadr spec) env)))
       (if (access-type? inner)
           (make-access-type (type-name inner)
                             (access-type-designated inner) #t)
           inner)))
    ((access-spec)
     (make-access-type (fresh-anonymous-type-name)
                       (resolve-type-spec (cadr spec) env)))
    (else (ada-internal-error "invalid type specification"))))

;; ---------------------------------------------------------------------------
;;; Value defaulting and aggregate construction
;; ---------------------------------------------------------------------------

(define (finalize-deferred-constrained-types! base)
  (for-each
   (lambda (entry)
     (let ((placeholder (car entry))
           (spec (cadr entry))
           (env (caddr entry))
           (captured (cadddr entry)))
       (when (or (eq? captured base)
                 (and (access-type? captured)
                      (eq? (access-type-designated captured) base)))
         (let ((resolved (resolve-type-spec spec env)))
           (unless (private-type? resolved)
             (set-car! placeholder (car resolved))
             (set-cdr! placeholder (cdr resolved))
             (for-each
              (lambda (copy-entry)
                (when (eq? (cdr copy-entry) placeholder)
                  (set-car! (car copy-entry) (car resolved))
                  (set-cdr! (car copy-entry) (cdr resolved))))
              *private-subtype-copies*))))))
   *deferred-constrained-types*))

(define (field-default-marker? field)
  (and (>= (length field) 3)
       (vector? (caddr field))
       (eq? (vector-ref (caddr field) 0) 'field-default)))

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
              (require-type
               type
               (coerce-array-assignment
                type (eval-expr-typed expr env type) env)
               "record component default")
              (default-value type)))
        default)))

(define (default-value type)
  (case (type-tag type)
    ((scalar)
     (or (type-default-value (type-name type))
     (case (scalar-base type)
       ((integer) (if (exact-integer-value? (scalar-low type))
                      (scalar-low type) 0))
       ((float)
        (if (scalar-delta type)
            (let ((low (scalar-low type))
                  (high (scalar-high type)))
              (if (and (flonum-value? low)
                       (or (< 0.0 low)
                           (and high (flonum-value? high) (> 0.0 high))))
                  low
                  0.0))
            (if (flonum-value? (scalar-low type))
                (scalar-low type) 0.0)))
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
    ((exception-id)
     (let ((default (type-default-value (type-name type))))
       (if default default (make-exception-object 'null_id))))
    ((task-id)
     (let ((default (type-default-value (type-name type))))
       (if default default (make-task-value #f))))
    ((protected-type) (make-protected-object type))
    ((task-type)
     (let* ((value (make-task-value type))
            (entry (assq (type-name type) *task-type-priorities*)))
       (task-value-set-priority!
        value (if entry (cdr entry) (current-priority)))
       value))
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
       (if (any (lambda (d) (dim-unbounded? d)) dims)
           (ada-internal-error "unconstrained array requires a constraint"))
       (let* ((low (array-low type))
              (high (array-high type))
              (n (dims-length dims)))
         (when (> n 5000000)
           (raise (list 'ada-exception
                        (predefined-exception 'storage_error)
                        "array allocation exceeds implementation limit")))
         (let ((elems (make-vector n)))
         (let ((component-default
                (type-default-component-value (type-name type))))
           (let loop ((i 0))
             (when (< i n)
               (vector-set! elems i
                              (if component-default
                                  component-default
                                  (default-value (array-element-type type))))
               (loop (+ i 1))))
           (make-array-value-dims type dims elems))))))
    ((record)
     (let ((fields
            (if (discriminated-record-type? type)
                (let* ((decl-entry (let loop ((all *record-type-envs*))
                                     (cond ((null? all) #f)
                                           ((eq? (caar all) type) (car all))
                                           ((eq? (type-name (caar all))
                                                 (type-name type))
                                            (car all))
                                           (else (loop (cdr all))))))
                       (env2 (extend-env (if decl-entry (cdr decl-entry) '())))
                       (entries
                        (map (lambda (d)
                               (let* ((name (car d))
                                      (dtype (resolve-type-spec (cadr d) env2))
                                      (value
                                       (if (caddr d)
                                           (eval-expr-typed (caddr d) env2 dtype)
                                           (default-value dtype))))
                                 (define-object!
                                  name (make-cell dtype #t value) env2)
                                 (list name dtype value)))
                             (record-discriminants type))))
                  (append entries (concrete-record-fields type env2)))
                (record-fields type))))
       (make-record-value
        type
        (map (lambda (field)
               (let ((value
                      (if (>= (length field) 3)
                          (field-default-value field)
                          (default-value (cadr field)))))
                 (cons (car field)
                       (make-cell
                        (cadr field) #t
                        (if (and (pair? (cadr field))
                                 (memq (type-tag (cadr field))
                                       '(scalar enum string)))
                            (require-type (cadr field) value
                                          "record component")
                            value)))))
             fields))))
    ((container-vector)
     (let ((cap (container-vector-type-capacity type)))
       (tree-initialize-container!
        (make-container-vector-value
         type (make-container-storage
               (if (and (number? cap) (>= cap 0)) cap 0)
               (make-vector 0))))))
    ((container-cursor)
     (make-container-cursor-value type #f -1))
    (else (ada-internal-error (string-append "cannot default this type: " (display-to-string type))))))


(define (default-component-value type env)
  (let ((value (if *component-default-override*
                   (copy-value *component-default-override*)
                   (default-value type))))
    (if (controlled-contains? type)
        (let ((location
               (make-location
                type #t (lambda () value)
                (lambda (new-value) (set! value new-value)))))
          (controlled-tree-operation! 'initialize type location env)
          (location-get location))
        value)))

(define (eval-array-component expr env elem-type)
  (let* ((value (eval-expr-typed expr env elem-type))
         (value (if (and (not (box-expression? value))
                         (pair? elem-type)
                         (or (scalar-type? elem-type)
                             (enum-type? elem-type)))
                    (require-type elem-type value "array component")
                    value))
         (value (if (and (not (box-expression? value))
                         (pair? elem-type)
                         (or (array-type? elem-type)
                             (record-type? elem-type)))
                    (require-type
                     elem-type
                     (coerce-record-assignment
                      elem-type
                      (coerce-array-assignment elem-type value env))
                     "array component")
                    value)))
    (if (and (string-type? elem-type) (string? value))
        (let ((copy (copy-value value)))
          (register-string-bound-for-type! elem-type copy)
          copy)
        value)))

(define (eval-array-index-choice index-expr env)
  (if (and *aggregate-choice-cache* (pair? index-expr))
      (let ((entry (assq index-expr *aggregate-choice-cache*)))
        (if entry
            (cdr entry)
            (let ((value (index-choice-value index-expr env)))
              (set! *aggregate-choice-cache*
                    (cons (cons index-expr value)
                          *aggregate-choice-cache*))
              value)))
      (index-choice-value index-expr env)))

(define (eval-aggregate-assoc-expression expr env type)
  ;; Association expressions consumed while elaborating a discriminated
  ;; record aggregate's discriminants are visibly evaluated once, then reused
  ;; when the remaining record components are elaborated (RM 4.3.3).
  (if (and *aggregate-choice-cache* (pair? expr))
      (let ((entry (assq expr *aggregate-choice-cache*)))
        (if entry
            (cdr entry)
            (let ((value (eval-expr-typed expr env type)))
              (set! *aggregate-choice-cache*
                    (cons (cons expr value) *aggregate-choice-cache*))
              value)))
      (eval-expr-typed expr env type)))

(define (call-with-aggregate-choice-cache thunk)
  (let ((saved *aggregate-choice-cache*))
    (set! *aggregate-choice-cache* '())
    (guard (e (#t (set! *aggregate-choice-cache* saved) (raise e)))
      (let ((result (thunk)))
        (set! *aggregate-choice-cache* saved)
        result))))

(define (call-with-shared-aggregate-choice-cache thunk)
  ;; Bound inference and the subsequent top-level aggregate evaluation share
  ;; one cache so choice expressions with side effects are evaluated only once.
  (if *aggregate-choice-cache*
      (thunk)
      (call-with-aggregate-choice-cache thunk)))

(define (call-with-current-aggregate-cache thunk)
  (if *share-next-aggregate-cache*
      (begin
        (set! *share-next-aggregate-cache* #f)
        (call-with-shared-aggregate-choice-cache thunk))
      (call-with-aggregate-choice-cache thunk)))

(define (precheck-row-bounds! value-expr env)
  (when (aggregate-expression? value-expr)
    (for-each
     (lambda (assoc)
       (when (eq? (car assoc) 'named)
         (let ((index-expr (cadr assoc)))
           (when (pair? index-expr)
             (eval-array-index-choice index-expr env)))))
     (cadr value-expr))))

(define (eval-array-dim assocs dims elem-type env . origin-arg)
  (let* ((origin-dims (if (pair? origin-arg) (car origin-arg) dims))
         (dim (car dims))
         (rest (cdr dims))
         (origin-rest (if (and (pair? origin-dims) (pair? (cdr origin-dims)))
                          (cdr origin-dims)
                          rest))
         (count (dim-count dim))
         (sub-total (if (null? rest) 1 (dims-length rest)))
         (total (* count sub-total)))
    (if (null? rest)
        (let ((elems (make-vector count #f))
              (used (make-vector count #f))
              (next 0))
          (for-each
           (lambda (assoc)
             (case (car assoc)
               ((pos)
                (let ((value (eval-array-component (cadr assoc) env elem-type)))
                  (when (>= next count)
                    (raise-constraint! "too many array aggregate components"))
                  (vector-set! elems next value)
                  (vector-set! used next #t)
                  (set! next (+ next 1))))
               ((named)
                (let* ((index-expr (cadr assoc))
                       (index (eval-array-index-choice index-expr env)))
                  (define (put-index! i)
                    (let* ((position (discrete-position i))
                           (offset (- position
                                      (discrete-position (cadr dim)))))
                      (if (or (< offset 0) (>= offset count))
                          (raise-constraint!
                           "array aggregate index out of range"))
                      (let ((value (eval-array-component
                                    (caddr assoc) env elem-type)))
                        (vector-set! elems offset value))
                      (vector-set! used offset #t)))
                  (when (and (pair? index) (eq? (car index) 'range)
                             (cadr dim) (caddr dim))
                    (when (or (< (comparison-value (cadr index))
                                 (comparison-value (cadr dim)))
                              (> (comparison-value (caddr index))
                                 (comparison-value (caddr dim)))
                              (and (dim-null-range? (cadr dim) (caddr dim))
                                   (dim-null-range? (cadr index)
                                                    (caddr index))
                                   (not (and
                                         (= (comparison-value
                                             (cadr index))
                                            (comparison-value (cadr dim)))
                                         (= (comparison-value
                                             (caddr index))
                                            (comparison-value
                                             (caddr dim)))))))
                      (raise-constraint!
                       "array aggregate index range outside bounds")))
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
                                 (eval-array-component
                                  (caddr assoc) env elem-type)))
                           (vector-set! elems offset component)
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
                (let ()
                  (define (put-choice! i)
                    (let* ((position (discrete-position i))
                           (offset (- position
                                      (discrete-position (cadr dim)))))
                      (if (or (< offset 0) (>= offset count))
                          (raise-constraint!
                           "array aggregate index out of range"))
                      (let ((value (eval-array-component
                                    (caddr assoc) env elem-type)))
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
                (let loop ((i 0))
                  (when (< i count)
                    (unless (vector-ref used i)
                      (let ((value (eval-array-component
                                    (cadr assoc) env elem-type)))
                        (vector-set! elems i value))
                      (vector-set! used i #t))
                    (loop (+ i 1)))))
               (else (ada-internal-error "invalid array aggregate"))))
           assocs)
          (let loop ((i 0))
            (when (< i count)
              (if (not (vector-ref used i))
                  (raise-constraint!
                            "missing array aggregate component")
                  (let ((value (vector-ref elems i)))
                    (when (box-expression? value)
                      (vector-set! elems i
                                   (default-component-value
                                    elem-type env)))))
              (loop (+ i 1))))
          elems)
        (let ((slots (make-vector count #f))
              (flat '())
              (others-expr #f)
              (others-row? #f)
              (nested? #f)
              (next 0))
          (define (set-row! i row)
            (let* ((position (discrete-position i))
                   (low (discrete-position (cadr dim))))
              (if (or (< position low) (>= position (+ low count)))
                  (raise-constraint! "array aggregate row index out of range"))
              (set! nested? #t)
              (vector-set! slots (- position low) row)))
          (define (string-row-value expr)
            (let* ((text (cadr expr))
                   (n (string-length text))
                   (result (make-vector n #\space)))
              (if (not (= n sub-total))
                  (raise-constraint!
                   "wrong number of array aggregate components"))
              (let loop ((i 0))
                (when (< i n)
                  (vector-set! result i (string-ref text i))
                  (loop (+ i 1))))
              result))
          (define (row-expression? expr)
            (or (aggregate-expression? expr)
                (and (pair? expr) (eq? (car expr) 'string)
                     (scalar-type? elem-type)
                     (eq? (scalar-base elem-type) 'character))))
          (define (row-value value-expr)
            (cond
              ((aggregate-expression? value-expr)
               (eval-array-dim (cadr value-expr) rest elem-type env
                               origin-rest))
              ((and (pair? value-expr) (eq? (car value-expr) 'string)
                    (scalar-type? elem-type)
                    (eq? (scalar-base elem-type) 'character))
               (string-row-value value-expr))
              (else #f)))
          (define (positional-row-expression? expr)
            (and (aggregate-expression? expr)
                 (let ((as (cadr expr)))
                   (and (pair? as)
                        (let loop ((xs as))
                          (cond ((null? xs) #t)
                                ((eq? (caar xs) 'pos) (loop (cdr xs)))
                                (else #f)))))))
          (define (check-positional-row-bounds! value-expr)
            (when (positional-row-expression? value-expr)
              (let ((row-dims (infer-array-dimensions
                               origin-rest (cadr value-expr) env)))
                (for-each
                 (lambda (rd td)
                   (when (and (cadr rd) (caddr rd)
                              (cadr td) (caddr td)
                              (or (not (= (comparison-value (cadr rd))
                                          (comparison-value (cadr td))))
                                  (not (= (comparison-value (caddr rd))
                                          (comparison-value (caddr td))))))
                     (raise-constraint!
                      "subaggregate bounds do not match")))
                 row-dims rest))))
          (define (put-row! i value-expr)
            (check-positional-row-bounds! value-expr)
            (let ((row (row-value value-expr)))
              (if (not row)
                  (raise-constraint!
                   "multi-dimensional named aggregate needs a row aggregate"))
              (set-row! i row)))
          (for-each
           (lambda (assoc)
             (case (car assoc)
               ((pos)
                (let ((value-expr (cadr assoc)))
                  (check-positional-row-bounds! value-expr)
                  (let ((row (row-value value-expr)))
                  (if row
                      (begin
                        (set-row! (+ (discrete-position (cadr dim)) next)
                                  row)
                        (set! next (+ next 1)))
                      (set! flat
                            (cons (eval-array-component
                                   value-expr env elem-type)
                                  flat))))))
               ((others)
                (let ((value-expr (cadr assoc)))
                  (if (row-expression? value-expr)
                      (begin
                        (set! nested? #t)
                        (set! others-row? #t))
                      (set! others-row? #f))
                  (set! others-expr value-expr)))
               ((named)
                (let* ((index-expr (cadr assoc))
                       (value-expr (caddr assoc))
                       (index (eval-array-index-choice index-expr env)))
                  (when (and (pair? index) (eq? (car index) 'range)
                             (cadr dim) (caddr dim))
                    (when (or (< (comparison-value (cadr index))
                                 (comparison-value (cadr dim)))
                              (> (comparison-value (caddr index))
                                 (comparison-value (caddr dim))))
                      (raise-constraint!
                       "array aggregate index range outside bounds")))
                  (precheck-row-bounds! value-expr env)
                  (cond
                    ((and (pair? index) (eq? (car index) 'range))
                     (let loop ((i (discrete-position (cadr index))))
                       (when (<= i (discrete-position (caddr index)))
                         (put-row! i value-expr)
                         (loop (+ i 1)))))
                    (else (put-row! index value-expr)))))
               ((choices)
                (let ((value-expr (caddr assoc)))
                  (for-each
                   (lambda (choice)
                     (let ((choice-value (eval-expr choice env)))
                       (if (and (pair? choice-value)
                                (eq? (car choice-value) 'range))
                           (let loop ((i (discrete-position (cadr choice-value))))
                             (when (<= i (discrete-position (caddr choice-value)))
                               (put-row! i value-expr)
                               (loop (+ i 1))))
                           (put-row! choice-value value-expr))))
                   (cadr assoc))))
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
             (when others-expr
               (let loop ((i 0))
                 (when (< i count)
                   (unless (vector-ref slots i)
                     (if others-row?
                         (vector-set! slots i (row-value others-expr))
                         (let ((row (make-vector sub-total)))
                           (let loop2 ((j 0))
                             (when (< j sub-total)
                               (vector-set!
                                row j
                                (eval-array-component
                                 others-expr env elem-type))
                               (loop2 (+ j 1))))
                           (vector-set! slots i row))))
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

(define (record-declaration-env-for type)
  (let ((entry (or (assq type *record-type-envs*)
                   (let loop ((all *record-type-envs*))
                     (cond ((null? all) #f)
                           ((eq? (type-name (caar all)) (type-name type))
                            (car all))
                           (else (loop (cdr all))))))))
    (and entry (cdr entry))))

(define (record-env-with-declaration type env)
  (let ((decl-env (record-declaration-env-for type)))
    (if decl-env (append env decl-env) env)))

(define (concrete-record-type-for-aggregate type assocs env)
  (let* ((discs (record-discriminants type))
         (constraints (record-constraints type))
         (env2 (extend-env (record-env-with-declaration type env)))
         (others-expr
          (let loop ((as assocs))
            (cond
              ((null? as) #f)
              ((eq? (car (car as)) 'others) (cadr (car as)))
              (else (loop (cdr as))))))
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
                          (named (eval-aggregate-assoc-expression
                                  named env2 dtype))
                          (pos (eval-aggregate-assoc-expression
                                pos env2 dtype))
                          (constrained (cdr constrained))
                          ((caddr d)
                           (eval-expr-typed (caddr d) env2 dtype))
                          (others-expr
                           (eval-expr-typed others-expr env2 dtype))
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

(define (eval-string-index-value index-expr env)
  (if (symbol? index-expr)
      (eval-expr (list 'name index-expr) env)
      (eval-expr index-expr env)))

(define (eval-string-aggregate assocs type env)
  (let* ((positional?
          (and (pair? assocs)
               (let loop ((as assocs))
                 (or (null? as)
                     (and (eq? (caar as) 'pos)
                          (loop (cdr as)))))))
         (named?
          (any (lambda (assoc) (eq? (car assoc) 'named)) assocs))
         (inferred
          (and named? (not (string-high type))
               (let loop ((as assocs) (min-low #f) (max-high #f))
                 (cond
                   ((null? as) (list (or min-low 1) max-high))
                   ((eq? (car (car as)) 'named)
                    (let ((index (eval-string-index-value
                                  (cadr (car as)) env)))
                      (let* ((low (if (and (pair? index)
                                           (eq? (car index) 'range))
                                      (cadr index)
                                      index))
                             (high (if (and (pair? index)
                                            (eq? (car index) 'range))
                                       (caddr index)
                                       index))
                             (min-low (if (and min-low (number? min-low)
                                               (number? low)
                                               (< low min-low))
                                          low
                                          (or min-low low)))
                             (max-high (if (and max-high (number? max-high)
                                                (number? high)
                                                (> high max-high))
                                           high
                                           (or max-high high))))
                        (loop (cdr as) min-low max-high))))
                   (else (loop (cdr as) min-low max-high))))))
         (low (cond
                ((and inferred (car inferred)) (car inferred))
                ((string-low type) (string-low type))
                (else 1)))
         (high (or (string-high type)
                   (and positional?
                        (+ low (length assocs) -1))
                   (and inferred (cadr inferred)))))
    (if (not high)
        (raise-constraint! "unconstrained string aggregate needs a bound"))
    (let* ((n (max 0 (+ (- high low) 1)))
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
                   (index (eval-string-index-value index-expr env))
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
      (let ((result (list->string (vector->list chars))))
        (if (not (and (= low 1) (= high (+ low n -1))))
            (begin
              (register-string-lower-bound! result low)
              (register-string-upper-bound! result high)))
        result))))

(define (aggregate-assoc-value-expr assoc)
  (case (car assoc)
    ((pos) (cadr assoc))
    ((named choices) (if (>= (length assoc) 3)
                         (caddr assoc)
                         #f))
    ((others) (cadr assoc))
    (else #f)))

(define (choice-bounds choice env)
  (let ((value (if (symbol? choice)
                   (eval-expr (list 'name choice) env)
                   (eval-expr choice env))))
    (if (and (pair? value) (eq? (car value) 'range))
        (list (cadr value) (caddr value))
        (list value value))))

(define (index-type-range-descriptor type)
  (cond
    ((enum-type? type)
     (list 'range
           (make-enum-value type (enum-low type))
           (make-enum-value type (enum-high type))))
    ((scalar-type? type)
     (list 'range (scalar-low type) (scalar-high type)))
    (else #f)))

(define (index-choice-value index-expr env)
  (if (and (symbol? index-expr)
           (lookup-type index-expr env)
           (not (lookup-object index-expr env)))
      (let ((range (index-type-range-descriptor
                    (lookup-type index-expr env))))
        (or range (eval-expr (list 'name index-expr) env)))
      (if (symbol? index-expr)
          (eval-expr (list 'name index-expr) env)
          (eval-expr index-expr env))))

(define (advance-dimension-bound index-type bound offset)
  (cond
    ((and index-type (enum-type? index-type) (enum-value? bound))
     (make-enum-value index-type
                      (+ (enum-value-index bound) offset)))
    ((and (number-value? bound)) (+ bound offset))
    ((and index-type (scalar-type? index-type)
          (boolean-value? bound))
     (if (or bound (<= offset 0)) bound #t))
    (else bound)))

(define (infer-assoc-bounds assoc env)
  (case (car assoc)
    ((named)
     (let* ((index-expr (cadr assoc))
            (index (eval-array-index-choice index-expr env)))
       (cond
         ((and (pair? index) (eq? (car index) 'range))
          (list (cadr index) (caddr index)))
         ((and (pair? index) (eq? (car index) 'choices))
          (let loop ((cs (cadr index)) (lo #f) (hi #f))
            (cond
              ((null? cs) (list lo hi))
              (else
               (let* ((b (choice-bounds (car cs) env))
                      (lo (if (or (not lo) (< (comparison-value (car b)) (comparison-value lo)))
                              (car b) lo))
                      (hi (if (or (not hi) (> (comparison-value (cadr b)) (comparison-value hi)))
                              (cadr b) hi)))
                 (loop (cdr cs) lo hi))))))
         (else (list index index)))))
    ((choices)
     (let ((choices (cadr assoc)))
       (let loop ((cs choices) (lo #f) (hi #f))
         (cond
           ((null? cs) (list lo hi))
           (else
            (let* ((b (choice-bounds (car cs) env))
                   (lo (if (or (not lo) (< (comparison-value (car b)) (comparison-value lo)))
                           (car b) lo))
                   (hi (if (or (not hi) (> (comparison-value (cadr b)) (comparison-value hi)))
                           (cadr b) hi)))
              (loop (cdr cs) lo hi)))))))
    (else #f)))

(define (infer-array-dimensions dims assocs env . original-arg)
  (let* ((original-dims (if (pair? original-arg) (car original-arg) dims)))
    (if (null? dims)
        '()
        (let* ((dim (car dims))
               (rest (cdr dims))
               (original-rest (if (pair? original-dims)
                                  (cdr original-dims)
                                  rest))
               (existing-low (cadr dim))
               (existing-high (caddr dim))
               (existing-bounded (dim-bounded? dim))
               (inferred
                (if existing-bounded
                    (list existing-low existing-high)
                    (let loop ((as assocs) (lo 'none) (hi 'none) (positions 0))
                      (cond
                        ((null? as)
                         (if (> positions 0)
                             (let* ((index-type
                                     (and (symbol? (car dim))
                                          (lookup-type (car dim) env)))
                                    (default-low
                                     (cond
                                       ((and index-type
                                             (scalar-type? index-type)
                                             (or (scalar-low index-type)
                                                 (eq? (scalar-base index-type)
                                                      'boolean)))
                                        (scalar-low index-type))
                                       ((and index-type (enum-type? index-type))
                                        (make-enum-value
                                         index-type (enum-low index-type)))
                                       (else 1)))
                                    (low (if (eq? lo 'none)
                                             default-low
                                             lo))
                                    (high (if (eq? hi 'none)
                                              (advance-dimension-bound
                                               index-type low (- positions 1))
                                              hi)))
                               (list low high))
                             (if (eq? lo 'none)
                                 #f
                                 (list lo (if (eq? hi 'none) lo hi)))))
                        (else
                         (let ((assoc (car as)))
                           (case (car assoc)
                             ((pos)
                              (loop (cdr as) lo hi (+ positions 1)))
                             ((named choices)
                              (let ((b (infer-assoc-bounds assoc env)))
                                (if b
                                    (let* ((blo (car b))
                                           (bhi (cadr b))
                                           (lo (if (or (eq? lo 'none)
                                                       (< (comparison-value blo)
                                                          (comparison-value lo)))
                                                   blo lo))
                                           (hi (if (or (eq? hi 'none)
                                                       (> (comparison-value bhi)
                                                          (comparison-value hi)))
                                                   bhi hi)))
                                      (loop (cdr as) lo hi (+ positions 1)))
                                    (loop (cdr as) lo hi positions))))
                             (else (loop (cdr as) lo hi positions)))))))))
               (low (if existing-bounded
                        existing-low
                        (if inferred (car inferred) existing-low)))
               (high (if existing-bounded
                         existing-high
                         (if inferred (cadr inferred) existing-high)))
               (result-bounded?
                (or existing-bounded (and inferred #t)))
               (rest-dims
                (if (null? rest)
                    '()
                    (let ((nested
                           (let find ((as assocs))
                             (cond
                               ((null? as) #f)
                               ((and (pair? (car as))
                                     (let ((v (aggregate-assoc-value-expr
                                               (car as))))
                                       (and (pair? v)
                                            (memq (car v)
                                                  '(aggregate string)))))
                                (aggregate-assoc-value-expr (car as)))
                               (else (find (cdr as)))))))
                      (cond
                        ((not nested) rest)
                        ((eq? (car nested) 'string)
                         (let* ((d (car rest))
                                (low (if (dim-bounded? d)
                                         (cadr d)
                                         (or (cadr d) 1)))
                                (high (+ low (string-length (cadr nested)) -1)))
                           (list (list (car d) low high #t))))
                        (else
                         (let ((nested-assocs (cadr nested)))
                           (if (and (any (lambda (assoc)
                                           (memq (car assoc)
                                                 '(named choices)))
                                         nested-assocs)
                                    (not (any (lambda (assoc)
                                                (eq? (car assoc) 'others))
                                              nested-assocs)))
                               (let ((probe-dims
                                      (map (lambda (d)
                                             (list (car d) #f #f))
                                           original-rest)))
                                 (infer-array-dimensions
                                  probe-dims nested-assocs env original-rest))
                               (infer-array-dimensions
                                original-rest nested-assocs env
                                original-rest)))))))))
          (cons (if result-bounded?
                    (list (car dim) low high #t)
                    (list (car dim) low high))
                rest-dims)))))

(define (inferred-aggregate-array-type type assocs env)
  (let* ((base-dims (array-type-dims type))
         (probe-dims (map (lambda (d) (list (car d) #f #f)) base-dims))
         (dims (infer-array-dimensions probe-dims assocs env base-dims)))
    (if (any (lambda (d) (dim-unbounded? d)) dims)
        type
        (begin
          (validate-array-dim-bounds! dims env)
          (let ((result
                 (make-array-type-dims
                  (type-name type)
                  (array-index-name type)
                  (cadr (car dims)) (caddr (car dims))
                  (array-element-type type)
                  (array-base-name type)
                  dims)))
            (set! *aggregate-base-dims*
                  (cons (cons result base-dims) *aggregate-base-dims*))
            result)))))

(define (eval-aggregate assocs type env)
  (cond
    ((string-type? type)
     (eval-string-aggregate assocs type env))
    ((array-type? type)
     (call-with-current-aggregate-cache
      (lambda ()
        (let* ((base-dims (array-type-dims type))
               (unconstrained-dims?
                (any (lambda (d) (dim-unbounded? d))
                     base-dims))
               (named-bounds?
                (and (not unconstrained-dims?)
                     (not (any (lambda (a) (eq? (car a) 'others)) assocs))
                     (any (lambda (a) (memq (car a) '(named choices))) assocs)))
               (probe-dims
                (if named-bounds?
                    (map (lambda (d) (list (car d) #f #f)) base-dims)
                    base-dims))
               (dims (if (or unconstrained-dims? named-bounds?)
                         (infer-array-dimensions probe-dims assocs env base-dims)
                         base-dims)))
          (if (any (lambda (d) (dim-unbounded? d)) dims)
              (ada-internal-error
               (string-append "unconstrained array aggregate needs a constraint: "
                              (symbol->string (type-name type)) " "
                              (display-to-string (array-type-dims type)))))
          (when (or unconstrained-dims? named-bounds?)
            (validate-array-dim-bounds! dims env))
          (when (and named-bounds?
                     (not (memq type *array-subtype-descriptors*)))
            (let loop ((ds dims) (bs base-dims))
              (when (and (pair? ds) (pair? bs))
                (let* ((d (car ds)) (bd (car bs))
                       (low (cadr d)) (high (caddr d))
                       (blow (cadr bd)) (bhigh (caddr bd)))
                  (when (and blow bhigh)
                    (if (dim-null-range? blow bhigh)
                        (unless (dim-null-range? low high)
                          (raise-constraint!
                           "array aggregate bounds outside type"))
                        (unless (and (>= (comparison-value low)
                                         (comparison-value blow))
                                     (<= (comparison-value high)
                                         (comparison-value bhigh)))
                          (raise-constraint!
                           "array aggregate bounds outside type"))))
                  (loop (cdr ds) (cdr bs))))))
          (let ((saved *component-default-override*))
            (set! *component-default-override*
                  (type-default-component-value (type-name type)))
            (let* ((origin-entry (assq type *aggregate-base-dims*))
                   (origin-dims (if origin-entry (cdr origin-entry) base-dims))
                   (elems (eval-array-dim assocs dims
                                          (array-element-type type) env
                                          origin-dims)))
              (set! *component-default-override* saved)
              (make-array-value-dims type dims elems)))))))
    ((record-type? type)
     (if (discriminated-record-type? type)
         (call-with-current-aggregate-cache
          (lambda ()
            (let ((concrete
                   (concrete-record-type-for-aggregate type assocs env))
                  (saved-share *share-next-aggregate-cache*))
              (set! *share-next-aggregate-cache* #t)
              (guard (e (#t
                         (set! *share-next-aggregate-cache* saved-share)
                         (raise e)))
                (let ((result (eval-aggregate assocs concrete env)))
                  (set! *share-next-aggregate-cache* saved-share)
                  result)))))
     (call-with-current-aggregate-cache
      (lambda ()
     (let* ((fields (record-fields type))
            (n (length fields))
            (provided (make-vector n #f))
            (has-others?
             (let loop ((as assocs))
               (cond ((null? as) #f)
                     ((eq? (car (car as)) 'others) #t)
                     (else (loop (cdr as)))))))
       (let ((positional 0))
         (for-each
          (lambda (assoc)
            (case (car assoc)
              ((pos)
               (when (< positional n)
                 (vector-set! provided positional #t))
               (set! positional (+ positional 1)))
              ((named)
               (let ((name (cadr assoc)))
                 (let loop ((fs fields) (i 0))
                   (cond ((null? fs) #t)
                         ((eq? (car (car fs)) name)
                          (vector-set! provided i #t))
                         (else (loop (cdr fs) (+ i 1)))))))
              ((choices)
               (for-each
                (lambda (choice)
                  (when (and (pair? choice)
                             (eq? (car choice) 'name)
                             (symbol? (cadr choice)))
                    (let ((name (cadr choice)))
                      (let loop ((fs fields) (i 0))
                        (cond ((null? fs) #t)
                              ((eq? (caar fs) name)
                               (vector-set! provided i #t))
                              (else (loop (cdr fs) (+ i 1))))))))
                (cadr assoc)))
              ((others)
               (let loop ((i 0))
                 (when (< i n)
                   (vector-set! provided i #t)
                   (loop (+ i 1)))))
              (else #t)))
          assocs))
       (when has-others?
         (let loop ((i 0))
           (when (< i n)
             (vector-set! provided i #t)
             (loop (+ i 1)))))
       (let* ((cells
               (let loop ((fs fields) (i 0) (acc '()))
                 (if (null? fs)
                     (reverse acc)
                     (let* ((field (car fs))
                            (value
                             (if (vector-ref provided i)
                                 #f
                                 (if (>= (length field) 3)
                                     (field-default-value field)
                                     (default-value (cadr field))))))
                       (loop (cdr fs) (+ i 1)
                             (cons (cons (car field)
                                         (make-cell (cadr field) #t value))
                                   acc))))))
              (used (make-vector n #f))
              (next 0))
       (for-each
        (lambda (assoc)
          (case (car assoc)
      ((pos)
             (if (>= next n)
                 (ada-internal-error "too many record aggregate components"))
             (let* ((field (list-ref fields next))
                    (value
                     (if (field-default-marker? field)
                         (eval-expr-typed (cadr assoc) env (cadr field))
                         (eval-aggregate-assoc-expression
                          (cadr assoc) env (cadr field)))))
               (if (box-expression? value)
                   (location-set!
                    (cdr (list-ref cells next))
                    (if (>= (length field) 3)
                        (field-default-value field)
                        (default-value (cadr field))))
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
                      (value
                       (if (field-default-marker? field)
                           (eval-expr-typed (caddr assoc) env (cadr field))
                           (eval-aggregate-assoc-expression
                            (caddr assoc) env (cadr field)))))
                 (if (box-expression? value)
                     (location-set!
                      (cdr cell)
                      (if (>= (length field) 3)
                          (field-default-value field)
                          (default-value (cadr field))))
                     (location-set! (cdr cell) value))
                 (vector-set! used index #t))))
            ((choices)
             (for-each
              (lambda (choice)
                (when (and (pair? choice)
                           (eq? (car choice) 'name)
                           (symbol? (cadr choice)))
                  (let ((name (cadr choice)))
                    (let loop ((fs fields) (i 0))
                      (cond
                        ((null? fs)
                         (ada-internal-error
                          (string-append "unknown record component "
                                         (symbol->string name))))
                        ((eq? (caar fs) name)
                         (let* ((field (list-ref fields i))
                                (cell (list-ref cells i))
                                (value
                                 (if (field-default-marker? field)
                                     (eval-expr-typed
                                      (caddr assoc) env (cadr field))
                                     (eval-aggregate-assoc-expression
                                      (caddr assoc) env (cadr field)))))
                           (if (box-expression? value)
                               (location-set!
                                (cdr cell)
                                (if (>= (length field) 3)
                                    (field-default-value field)
                                    (default-value (cadr field))))
                               (location-set! (cdr cell) value))
                           (vector-set! used i #t)))
                        (else (loop (cdr fs) (+ i 1))))))))
              (cadr assoc)))
            ((others)
             (let loop ((i 0))
               (when (< i n)
                 (if (vector-ref used i)
                     (loop (+ i 1))
                     (begin
                       (let* ((field (list-ref fields i))
                              (value (eval-expr-typed
                                      (cadr assoc) env (cadr field))))
                         (if (box-expression? value)
                             (location-set!
                              (cdr (list-ref cells i))
                              (if (>= (length field) 3)
                                  (field-default-value field)
                                  (default-value (cadr field))))
                             (location-set!
                              (cdr (list-ref cells i)) value)))
                       (loop (+ i 1)))))))
            (else (ada-internal-error "invalid record aggregate"))))
        assocs)
       (for-each
        (lambda (field cell)
          (let ((field-type (cadr field))
                (value (location-get (cdr cell))))
            (when (and (pair? field-type)
                       (memq (type-tag field-type)
                             '(scalar enum string)))
              (let ((checked (require-type field-type value
                                           "record component")))
                (if (string-type? field-type)
                    (let ((copy (copy-value checked)))
                      (register-string-bound-for-type! field-type copy)
                      (location-set! (cdr cell) copy))
                    (location-set! (cdr cell) checked))))))
        fields cells)
       (make-record-value type cells)))))))
    (else (ada-internal-error "aggregate requires an array or record type"))))

;; ---------------------------------------------------------------------------
;;; Expression evaluation
;; ---------------------------------------------------------------------------

(define (operator-rename-to-predefined? proc)
  (and (procedure-value? proc)
       (pair? (procedure-body proc))
       (eq? (car (procedure-body proc)) 'rename)
       (let ((target (cadr (procedure-body proc))))
         (and (pair? target) (eq? (car target) 'operator)))))

(define (operator-candidates proc arity)
  (let ((procs (cond ((overload-set? proc) (overload-set-procs proc))
                     ((procedure-value? proc) (list proc))
                     ((builtin? proc) (list proc))
                     (else '()))))
    (let loop ((ps procs) (acc '()))
      (cond ((null? ps) (reverse acc))
            ((builtin? (car ps)) (loop (cdr ps) (cons (car ps) acc)))
            ((operator-rename-to-predefined? (car ps))
             (loop (cdr ps) acc))
            ((= (length (procedure-params (car ps))) arity)
             (loop (cdr ps) (cons (car ps) acc)))
            (else (loop (cdr ps) acc))))))

(define (operator-match? proc values expected)
  (if (builtin? proc)
      (not (and (member (builtin-name proc)
                        '("ada.calendar.+" "ada.calendar.-"
                          "ada.calendar.arithmetic.+"
                          "ada.calendar.arithmetic.-"))
                (not (= (length values) 2))))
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
  (let* ((values
          (if (and expected
                   (= (length operands) 1)
                   (scalar-type? expected))
              (list (eval-expr-typed (car operands) env expected))
              (map (lambda (e) (eval-expr e env)) operands)))
         (proc (lookup-proc op env))
         (chosen (and proc (select-operator proc values expected))))
    (if chosen
        (let ((saved-expected *expected-apply-type*))
          (set! *expected-apply-type* expected)
          (guard (e (#t (set! *expected-apply-type* saved-expected) (raise e)))
            (let ((result (call-procedure-with-values chosen values env)))
              (set! *expected-apply-type* saved-expected)
              result)))
        (case (length values)
          ((1)
           (let* ((operand-expr (car operands))
                  (value (car values))
                  (modulus
                   (and (memq op '(+ - abs not))
                        (or (modulus-for-type expected)
                            (modulus-for-type
                             (guard (e (#t #f))
                               (infer-expression-type
                                operand-expr env))))))
                  (result
                   (if (and (eq? op 'not) modulus
                            (exact-integer-value? value))
                       (modulo (- modulus 1 value) modulus)
                       (eval-unary op value))))
             (if (and modulus (exact-integer-value? result))
                 (modulo result modulus)
                 result)))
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
                             (record-value-fields ancestor-value)))
           (base-type (and (record-value? ancestor-value)
                           (record-value-type ancestor-value)))
           (base-count
            (if (and (pair? base-type) (record-type? base-type)
                     (pair? (record-fields base-type)))
                (length (record-fields base-type))
                (if base-fields (length base-fields) 0))))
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
      (let ((positional-extension 0))
      (for-each
       (lambda (assoc)
         (case (car assoc)
           ((pos)
            (let ((i (+ base-count positional-extension)))
              (when (>= i (length fields))
                (ada-internal-error "unknown extension component"))
              (set! positional-extension (+ positional-extension 1))
              (let* ((field (list-ref fields i))
                     (value (eval-expr-typed (cadr assoc) env
                                             (cadr field))))
                (unless (box-expression? value)
                  (location-set! (cdr (list-ref cells i)) value))
                (vector-set! used i #t))))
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
      (make-record-value type cells)))))

(define (delta-index-position value)
  (if (exact-integer-value? value)
      value
      (discrete-position value)))

(define (delta-value-offsets raw low env)
  (define (add-bounds bounds acc)
    (let ((lo (car bounds))
          (hi (cadr bounds)))
      (let loop ((p (delta-index-position lo)) (acc acc))
        (if (> p (delta-index-position hi))
            acc
            (loop (+ p 1) (cons (- p (delta-index-position low)) acc))))))
  (cond
    ((and (pair? raw) (eq? (car raw) 'range))
     (add-bounds (list (cadr raw) (caddr raw)) '()))
    ((and (pair? raw) (eq? (car raw) 'choices))
     (let loop ((cs (cadr raw)) (acc '()))
       (if (null? cs)
           acc
           (loop (cdr cs) (add-bounds (choice-bounds (car cs) env) acc)))))
    (else (add-bounds (list raw raw) '()))))

(define (delta-choice-offsets choice env low)
  (let ((raw
         (if (symbol? choice)
             (eval-expr (list 'name choice) env)
             (eval-expr choice env))))
    (delta-value-offsets raw low env)))

(define (eval-delta-aggregate base-expr assocs expected env)
  (let* ((base (eval-expr-typed base-expr env (if expected expected #f)))
         (result (copy-value base)))
    (cond
      ((record-value? result)
       (let* ((fields (record-value-fields result))
              (used (make-hash-table eq? hash-by-identity)))
         (for-each
          (lambda (assoc)
            (case (car assoc)
              ((named)
               (let ((name (cadr assoc)))
                 (if (not (symbol? name))
                     (ada-internal-error
                      "record delta aggregate requires component names"))
                 (let loop ((fs fields))
                   (cond
                     ((null? fs)
                      (ada-internal-error
                       (string-append "unknown record component "
                                      (symbol->string name))))
                     ((eq? (caar fs) name)
                      (let* ((cell (cdar fs))
                             (ftype (location-type cell))
                             (v (eval-expr-typed (caddr assoc) env ftype))
                             (v (coerce-record-assignment
                                 ftype
                                 (coerce-array-assignment ftype v env))))
                        (location-set!
                         cell
                         (require-type ftype v "delta aggregate component"))
                        (hash-table-set! used name #t)))
                     (else (loop (cdr fs)))))))
              ((choices)
               (for-each
                (lambda (choice)
                  (when (and (pair? choice) (eq? (car choice) 'name)
                             (symbol? (cadr choice)))
                    (let ((name (cadr choice)))
                      (let loop ((fs fields))
                        (cond
                          ((null? fs)
                           (ada-internal-error
                            (string-append "unknown record component "
                                           (symbol->string name))))
                          ((eq? (caar fs) name)
                           (let* ((cell (cdar fs))
                                  (ftype (location-type cell))
                                  (v (eval-expr-typed (caddr assoc) env ftype))
                                  (v (coerce-record-assignment
                                      ftype
                                      (coerce-array-assignment ftype v env))))
                             (location-set!
                              cell
                              (require-type ftype v
                                            "delta aggregate component"))
                             (hash-table-set! used name #t)))
                          (else (loop (cdr fs))))))))
                (cadr assoc)))
              ((others)
               (for-each
                (lambda (entry)
                  (unless (hash-table-ref/default used (car entry) #f)
                    (let* ((cell (cdr entry))
                           (ftype (location-type cell))
                           (v (eval-expr-typed (cadr assoc) env ftype))
                           (v (coerce-record-assignment
                               ftype
                               (coerce-array-assignment ftype v env))))
                      (location-set!
                       cell
                       (require-type ftype v "delta aggregate component")))))
                fields))
              (else
               (ada-internal-error
                "invalid association in record delta aggregate"))))
          assocs)
         result))
      ((or (array-value? result) (string? result))
       (let* ((text? (string? result))
              (dims (if text?
                        (list (list 'string
                                    (string-lower-bound result)
                                    (+ (string-lower-bound result)
                                       (string-length result) -1)))
                        (array-value-dims result)))
              (low (cadr (car dims)))
              (high (caddr (car dims)))
              (count (max 0 (+ (- (delta-index-position high)
                                  (delta-index-position low)) 1)))
              (used (make-vector count #f))
              (elem-type (if text?
                             (lookup-type 'character env)
                             (array-element-type
                              (array-value-type result))))
              (elements (if text?
                            result
                            (array-value-elems result))))
         (unless (= (length dims) 1)
           (ada-internal-error
            "delta aggregate for multidimensional arrays is not supported"))
         (define (check-offset offset context)
           (unless (and (exact-integer? offset) (>= offset 0)
                        (< offset count))
             (raise-constraint!
              (string-append "delta aggregate index out of range: "
                             context)))
           offset)
         (define (put-offset! offset expr)
           (let* ((idx (check-offset offset "component"))
                  (v (eval-expr-typed expr env elem-type)))
             (if text?
                 (let ((ch (require-type elem-type v
                                         "delta aggregate component")))
                   (if (not (char? ch))
                       (ada-internal-error
                        "string delta aggregate requires a character")
                       (string-set! elements idx ch)))
                 (vector-set! elements idx
                              (require-type elem-type v
                                            "delta aggregate component")))
             (vector-set! used idx #t)))
         (for-each
          (lambda (assoc)
            (case (car assoc)
              ((named)
               (let ((idx-val (eval-array-index-choice (cadr assoc) env)))
                 (for-each
                  (lambda (offset) (put-offset! offset (caddr assoc)))
                  (delta-value-offsets idx-val low env))))
              ((choices)
               (for-each
                (lambda (choice)
                  (for-each
                   (lambda (offset) (put-offset! offset (caddr assoc)))
                   (delta-choice-offsets choice env low)))
                (cadr assoc)))
              ((others)
               (let loop ((offset 0))
                 (when (< offset count)
                   (unless (vector-ref used offset)
                     (put-offset! offset (cadr assoc)))
                   (loop (+ offset 1)))))
              (else
               (ada-internal-error
                "invalid association in array delta aggregate"))))
          assocs)
         result))
      (else
       (ada-internal-error
        "delta aggregate requires an array, string or record value")))))

(define (fixed-scalar-type? type)
  (and (scalar-type? type)
       (eq? (scalar-base type) 'float)
       (scalar-delta type)))

(define (fixed-operand-value expr env type)
  (if (and (pair? expr)
           (eq? (car expr) 'binary)
           (memq (cadr expr) '(+ - * /))
           (fixed-scalar-type? type))
      (eval-expr-typed expr env type)
      (eval-expr expr env)))

(define (eval-fixed-binary op left-expr right-expr env type)
  (let ((left (fixed-operand-value left-expr env type))
        (right (fixed-operand-value right-expr env type)))
    (if (not (and (numeric-real? left) (numeric-real? right)))
        (ada-internal-error "fixed-point arithmetic requires numeric operands"))
    (let* ((lf (asan-flonum left))
           (rf (asan-flonum right))
           (result
            (case op
              ((+) (+ lf rf))
              ((-) (- lf rf))
              ((*) (* lf rf))
              ((/)
               (if (= rf 0.0)
                   (raise-constraint! "fixed-point division by zero")
                   (/ lf rf)))
              (else (ada-internal-error "unsupported fixed-point operator")))))
      (require-type type result "fixed-point arithmetic"))))

(define (dim-null-range? low high)
  (and low high
       (let ((lv (comparison-value low))
             (hv (comparison-value high)))
         (and lv hv (> lv hv)))))

(define (validate-array-dim-bounds! dims env)
  (for-each
   (lambda (d)
     (let* ((low (cadr d))
            (high (caddr d))
            (name (car d))
            (index-type (and (symbol? name) (lookup-type name env))))
       (when (and index-type low high
                  (cond
                    ((scalar-type? index-type)
                     (and (number-value? low) (number-value? high)))
                    ((enum-type? index-type)
                     (and (enum-value? low) (enum-value? high)))
                    (else #f)))
         (unless (dim-null-range? low high)
           (unless (and (bound-in-index-subtype? low index-type)
                        (bound-in-index-subtype? high index-type))
             (raise-constraint!
              "array bound outside index subtype"))))))
   dims))

(define (constrained-access-subtype? type env)
  (and (access-type? type)
       (let ((designated (access-type-designated type)))
         (or
          (let ((base (lookup-type (type-name type) env)))
            (and (access-type? base)
                 (not (equal? (access-type-designated base) designated))))
          (let loop ((parent-name (derived-type-parent (type-name type))))
            (and parent-name
                 (let ((parent (lookup-type parent-name env)))
                   (and (access-type? parent)
                        (or (not (equal? (access-type-designated parent)
                                         designated))
                            (loop (derived-type-parent parent-name)))))))))))

(define (coerce-allocator-array-result expected value env exact-bounds?)
  (let* ((target-dims (array-type-dims expected))
         (source-dims (array-value-dims value)))
    (unless (= (length target-dims) (length source-dims))
      (raise-constraint! "allocator array rank mismatch"))
    (if (not (any (lambda (d) (dim-unbounded? d))
                  target-dims))
        (begin
          (for-each
           (lambda (td sd)
             (if exact-bounds?
                 (unless (and (= (comparison-value (cadr td))
                                 (comparison-value (cadr sd)))
                              (= (comparison-value (caddr td))
                                 (comparison-value (caddr sd))))
                   (raise-constraint!
                    "allocator array bounds mismatch"))
                 (unless (= (dim-count td) (dim-count sd))
                   (raise-constraint!
                    "allocator array length mismatch"))))
           target-dims source-dims)
          (make-array-value-dims expected target-dims
                                 (array-value-elems value)))
        (begin
          (validate-array-dim-bounds! source-dims env)
          value))))

(define (range-bound-declared-type expr env)
  (cond
    ((and (pair? expr) (eq? (car expr) 'apply))
     (let ((base (cadr expr)))
       (if (and (pair? base) (eq? (car base) 'name))
           (lookup-type (cadr base) env)
           #f)))
    ((and (pair? expr) (eq? (car expr) 'qualified))
     (guard (e (#t #f)) (infer-expression-type expr env)))
    ((and (pair? expr)
          (memq (car expr) '(name select char)))
     (guard (e (#t #f)) (infer-expression-type expr env)))
    (else #f)))

(define (case-selector-type expr value env)
  (or (guard (e (#t #f))
        (infer-expression-type expr env))
      (equality-value-dynamic-type value)))

(define (case-choice-expected-type type)
  (if (and (pair? type) (scalar-type? type))
      (let ((base (scalar-base type)))
        (if (eq? base 'boolean)
            (make-scalar-type (type-name type) 'boolean #f #t)
            (make-scalar-type (type-name type) base #f #f)))
      type))

(define (case-choice-expression expr type env)
  (if (and (pair? type)
           (or (enum-type? type) (scalar-type? type)))
      (eval-expr-typed expr env (case-choice-expected-type type))
      (eval-expr expr env)))

(define (case-subtype-mark-type expr env)
  (and (pair? expr)
       (eq? (car expr) 'name)
       (symbol? (cadr expr))
       (let ((name (cadr expr)))
         (and (not (lookup-object name env))
              (not (lookup-proc name env))
              (lookup-type name env)))))

(define (case-range-matches? value low high)
  (let ((v (comparison-value value))
        (lo (comparison-value low))
        (hi (comparison-value high)))
    (and (number? v) (number? lo) (number? hi)
         (<= lo v) (<= v hi))))

(define (case-parsed-choice-matches? choice value selector-type env)
  (case (car choice)
    ((choice)
     (let ((expr (cadr choice)))
       (let ((subtype (case-subtype-mark-type expr env)))
         (if subtype
             (type-accepts? subtype value)
             (let ((item (case-choice-expression expr selector-type env)))
               (if (and (pair? item) (eq? (car item) 'range))
                   (case-range-matches? value (cadr item) (caddr item))
                   (value-equal? value item)))))))
    ((range-choice)
     (let ((low (case-choice-expression (cadr choice) selector-type env))
           (high (case-choice-expression (caddr choice) selector-type env)))
       (case-range-matches? value low high)))
    (else #f)))

(define (array-membership-bounds-match? target value)
  (let ((td (array-type-dims target))
        (vd (array-value-dims value)))
    (and (array-value? value)
         (= (length td) (length vd))
         (let loop ((td td) (vd vd))
           (cond ((null? td) #t)
                 ((and (cadr (car td)) (caddr (car td)))
                  (and (value-equal? (cadr (car td)) (cadr (car vd)))
                       (value-equal? (caddr (car td)) (caddr (car vd)))
                       (loop (cdr td) (cdr vd))))
                 (else (loop (cdr td) (cdr vd))))))))

(define (membership-belongs? item value env)
  (cond
    ((array-type? item)
     (and (array-value? value)
          (array-membership-bounds-match? item value)
          (type-accepts? item value)
          (value-satisfies-static-predicates? item value)))
    ((or (scalar-type? item) (enum-type? item)
         (string-type? item) (record-type? item) (access-type? item)
         (task-type? item) (protected-type? item)
         (class-wide-type? item))
     (and (type-accepts? item value)
          (value-satisfies-static-predicates? item value)))
    (else (value-equal? value item))))

(define (membership-type-descriptor? item)
  (and (pair? item)
       (or (scalar-type? item) (enum-type? item)
           (string-type? item) (array-type? item)
           (record-type? item) (access-type? item)
           (task-type? item) (protected-type? item)
           (class-wide-type? item))))

(define (membership-primitive-equality-type? tested-type value tested-names)
  (or (and (pair? tested-type)
           (or (record-type? tested-type)
               (class-wide-type? tested-type)))
      (record-value? value)
      (let loop ((ns tested-names))
        (cond ((null? ns) #f)
              ((memq (car ns) *limited-types*) #t)
              (else (loop (cdr ns)))))))

(define (membership-choice-equal? value item tested-type tested-names env)
  (if (membership-primitive-equality-type? tested-type value tested-names)
      (let ((proc (find-user-equality-procedure
                   '= tested-names value item env)))
        (if proc
            (if (call-procedure-with-values proc (list value item) env)
                #t #f)
            (if (predefined-equality? value item env) #t #f)))
      (if (predefined-equality? value item env) #t #f)))

(define (overloaded-callable-proc expr env)
  (let ((base (cond ((and (pair? expr) (eq? (car expr) 'apply))
                     (cadr expr))
                    ((and (pair? expr) (eq? (car expr) 'name))
                     expr)
                    (else #f))))
    (and base
         (let ((full (dotted-name base)))
           (and full (lookup-proc full env))))))

(define (overload-distinct-return-types proc)
  (let loop ((ps (if (overload-set? proc)
                     (overload-set-procs proc)
                     '()))
             (acc '()))
    (if (null? ps)
        (reverse acc)
        (let ((p (car ps)))
          (if (and (procedure-value? p)
                   (not (builtin? p))
                   (procedure-return p)
                   (not (let scan ((a acc))
                          (cond ((null? a) #f)
                                ((eq? (type-name (car a))
                                      (type-name (procedure-return p)))
                                 #t)
                                (else (scan (cdr a)))))))
              (loop (cdr ps) (cons (procedure-return p) acc))
              (loop (cdr ps) acc))))))

(define (enum-choice-expression-compatible? choice type)
  (and (enum-type? type)
       (let ((lits (enum-literals type)))
         (define (literal-ref? e)
           (and (pair? e) (eq? (car e) 'name)
                (symbol? (cadr e)) (memq (cadr e) lits)))
         (cond
           ((and (pair? choice) (eq? (car choice) 'range))
            (and (literal-ref? (cadr choice))
                 (literal-ref? (caddr choice))))
           ((literal-ref? choice) #t)
           (else #f)))))

(define (resolve-overloaded-membership-type value-expr choices env)
  (let* ((proc (overloaded-callable-proc value-expr env))
         (types (and proc (overload-distinct-return-types proc))))
    (and (pair? types)
         (let ((matches
                (let loop ((ts types) (acc '()))
                  (cond ((null? ts) (reverse acc))
                        ((and (enum-type? (car ts))
                              (let check ((cs choices))
                                (cond ((null? cs) #t)
                                      ((enum-choice-expression-compatible?
                                        (car cs) (car ts))
                                       (check (cdr cs)))
                                      (else #f))))
                         (loop (cdr ts) (cons (car ts) acc)))
                        (else (loop (cdr ts) acc))))))
           (if (= (length matches) 1) (car matches) #f)))))

(define (membership-item-match? value item tested-type tested-names env)
  (cond
    ((and (pair? item) (eq? (car item) 'range))
     (let ((low (cadr item)) (high (caddr item)))
       (and (>= (discrete-compare value low) 0)
            (<= (discrete-compare value high) 0))))
    ((membership-type-descriptor? item)
     (membership-belongs? item value env))
    (else
     (membership-choice-equal? value item tested-type tested-names env))))

(define (check-null-string-index-bounds! expected text env)
  (when (and (array-type? expected)
             (string? text)
             (= (string-length text) 0)
             (character-array-type? expected))
    (let* ((dims (array-type-dims expected))
           (index-name (and (pair? dims) (caar dims)))
           (index-type (and (symbol? index-name)
                            (guard (e (#t #f))
                              (lookup-type index-name env)))))
      (when (and index-type
                 (scalar-type? index-type)
                 (modulus-for-type index-type))
        (raise-constraint!
         "null string literal with modular index subtype")))))

(define (fortran-array-offsets dims)
  (let* ((counts (map dim-count dims))
         (strides
          (let loop ((cs (reverse counts)) (stride 1) (acc '()))
            (if (null? cs)
                acc
                (loop (cdr cs) (* stride (car cs)) (cons stride acc)))))
         (tuples
          (let build ((cs counts))
            (if (null? cs)
                '(())
                (let ((c (car cs))
                      (rests (build (cdr cs))))
                  (let loop ((rs rests) (acc '()))
                    (if (null? rs)
                        (reverse acc)
                        (let p-loop ((p 0) (a acc))
                          (if (= p c)
                              (loop (cdr rs) a)
                              (p-loop (+ p 1)
                                      (cons (cons p (car rs)) a)))))))))))
    (map (lambda (pos)
           (let loop ((ps pos) (ss strides) (off 0))
             (if (null? ps)
                 off
                 (loop (cdr ps) (cdr ss)
                       (+ off (* (car ps) (car ss)))))))
         tuples)))

(define (array-canonical-offsets array)
  (let ((elems (array-value-elems array)))
    (if (memq (type-name (array-value-type array))
              *fortran-array-types*)
        (fortran-array-offsets (array-value-dims array))
        (iota (vector-length elems)))))

(define (access-designated-compatible-with-type? designated expected)
  (or (not expected)
      (eq? (type-name designated) (type-name expected))
      (and (string-type? designated) (string-type? expected))
      (and (character-array-type? designated)
           (character-array-type? expected))
      (and (record-type? designated) (class-wide-type? expected)
           (record-is-covered? designated
                               (type-name (class-wide-base expected))))))

(define (resolve-select-access-overload expr expected env)
  (let* ((prefix (cadr expr))
         (base (cond ((and (pair? prefix) (eq? (car prefix) 'apply))
                      (cadr prefix))
                     ((and (pair? prefix) (eq? (car prefix) 'name))
                      prefix)
                     (else #f)))
         (full (and base (dotted-name base)))
         (proc (and full (lookup-proc full env)))
         (procs (cond ((overload-set? proc) (overload-set-procs proc))
                      ((procedure-value? proc) (list proc))
                      (else '()))))
    (let ((eligible
           (let loop ((ps procs) (acc '()))
             (cond
               ((null? ps) (reverse acc))
               ((and (procedure-value? (car ps))
                     (let ((ret (procedure-return (car ps))))
                       (and ret (access-type? ret)
                            (let ((d (access-type-designated ret)))
                              (and d
                                   (access-designated-compatible-with-type?
                                    d expected))))))
                (loop (cdr ps) (cons (car ps) acc)))
               (else (loop (cdr ps) acc))))))
      (let* ((explicit (let loop ((ps eligible) (acc '()))
                         (cond ((null? ps) (reverse acc))
                               ((derived-procedure? (car ps))
                                (loop (cdr ps) acc))
                               (else (loop (cdr ps) (cons (car ps) acc))))))
             (chosen (cond ((not (null? explicit)) (car explicit))
                           ((not (null? eligible)) (car eligible))
                           (else #f))))
        (if chosen
            (cons chosen
                  (if (and (pair? prefix) (eq? (car prefix) 'apply))
                      (caddr prefix)
                      '()))
            #f)))))

(define (eval-expr expr env) (eval-expr-typed expr env #f))

(define (eval-expr-typed expr env expected)
  (cond
    ((and (pair? expr) (eq? (car expr) 'target-name))
     (if *assignment-target-location*
         (location-get *assignment-target-location*)
         (ada-internal-error "target name '@' outside an assignment")))
    ((and (pair? expr) (eq? (car expr) 'pref-location))
     (location-get (cadr expr)))
    ((and (pair? expr) (eq? (car expr) 'pref-access))
     (cadr expr))
    ((exact-integer-value? expr)
     (if (and expected (scalar-type? expected))
         (case (scalar-base expected)
           ((float) (require-type expected (inexact expr) "literal"))
           ((integer) (require-type expected expr "literal"))
           (else expr))
         expr))
    ((flonum-value? expr) expr)
    ((string? expr)
     (if (and expected (character-array-type? expected))
         (begin
           (check-null-string-index-bounds! expected expr env)
           (string->character-array expected expr))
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
       ((int)
        (let ((n (cadr expr)))
          (if (and expected (scalar-type? expected))
              (case (scalar-base expected)
                ((float) (require-type expected (inexact n) "literal"))
                ((integer) (require-type expected n "literal"))
                (else n))
              n)))
       ((real)
        (let ((x (cadr expr)))
          (if (and expected (scalar-type? expected)
                   (eq? (scalar-base expected) 'float))
              (require-type expected (asan-flonum x) "literal")
              x)))
       ((string)
        (let ((text (cadr expr)))
          (if (and expected (character-array-type? expected))
              (begin
                (check-null-string-index-bounds! expected text env)
                (string->character-array expected text))
              text)))
       ((bool)
        (cadr expr))
       ((null-literal) (null-access))
       ((new)
        (call-with-shared-aggregate-choice-cache
         (lambda ()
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
                                  (not (array-type? declared-type))
                                  (not (string-type? declared-type)))))
                    expected-designated
                    declared-type))
               (type
                (if (and (array-type? declared-type)
                         (any (lambda (d)
                                (dim-unbounded? d))
                              (array-type-dims declared-type))
                         init
                         (aggregate-expression? init))
                    (let* ((base-dims (array-type-dims declared-type))
                           (dims (infer-array-dimensions
                                  base-dims (cadr init) env)))
                      (when (any (lambda (d)
                                   (dim-unbounded? d))
                                 dims)
                        (raise-constraint!
                         "allocator aggregate needs array bounds"))
                      (validate-array-dim-bounds! dims env)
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
               (_constraint-check
                (when (and expected-designated
                           (record-type? expected-designated)
                           (pair? (record-constraints expected-designated)))
                  (let ((expected-constraints
                         (record-constraints expected-designated))
                        (declared-constraints
                         (and (record-type? declared-type)
                              (record-constraints declared-type))))
                    (when (and (pair? declared-constraints)
                               (not (equal? expected-constraints
                                            declared-constraints)))
                      (raise-constraint!
                       "allocator result subtype constraint mismatch")))))
               (raw-value
                (if init
                    (let ((saved-share *share-next-aggregate-cache*))
                      (set! *share-next-aggregate-cache*
                            (and (aggregate-expression? init) #t))
                      (guard (e (#t
                                 (set! *share-next-aggregate-cache*
                                       saved-share)
                                 (raise e)))
                        (let ((result
                               (copy-value (eval-expr-typed init env type))))
                          (set! *share-next-aggregate-cache* saved-share)
                          result)))
                    (default-value type)))
               (_allocator-bounds-check
                (when (and (array-type? declared-type)
                           (aggregate-expression? init)
                           (not (any (lambda (d) (dim-unbounded? d))
                                     (array-type-dims declared-type)))
                           (array-value? raw-value))
                  (let ((td (array-type-dims declared-type))
                        (vd (array-value-dims raw-value)))
                    (when (or (not (= (length td) (length vd)))
                              (let loop ((ts td) (ss vd))
                                (cond
                                  ((null? ts) #f)
                                  ((or (not (= (comparison-value (cadr (car ts)))
                                               (comparison-value (cadr (car ss)))))
                                       (not (= (comparison-value (caddr (car ts)))
                                               (comparison-value (caddr (car ss))))))
                                   #t)
                                  (else (loop (cdr ts) (cdr ss))))))
                      (raise-constraint!
                       "allocator aggregate bounds mismatch")))))
               (value
                (if (and expected-designated
                         (array-type? expected-designated)
                         (array-value? raw-value))
                    (coerce-allocator-array-result
                     expected-designated raw-value env
                     (or (not init)
                         (and expected
                              (constrained-access-subtype?
                               expected env))))
                    raw-value))
               (cell (make-cell type #t value)))
          (when (controlled-contains? type)
            (controlled-tree-operation!
             (if init 'adjust 'initialize) type cell env)
            (register-controlled-allocation!
             cell type
             (or (access-type-owner-frame access-type) (car env))
             env))
          (let* ((expected-level
                  (and expected (access-type? expected)
                       (access-type-accessibility-level expected)))
                 (allocation-level
                  (cond
                    (expected-level expected-level)
                    ((and expected (access-type? expected))
                     (+ (current-accessibility-level) 1))
                    (else (current-accessibility-level))))
                 (result (make-access-value
                          access-type cell allocation-level)))
            (when (task-type? type)
              (start-task! value))
            result)))))
       ((name)
        (let* ((name (cadr expr))
               (location (lookup-object name env))
               (base-expected
                (and expected (enum-type? expected)
                     (enum-base-name expected)))
               (literal-entry
                (and expected
                     (cond
                       ((enum-type? expected)
                        (let loop ((lits (enum-literals expected)) (i 0))
                          (cond
                            ((null? lits) #f)
                            ((and (symbol? (car lits))
                                  (eq? (car lits) name))
                             (cons #t (make-enum-value expected i)))
                            (else (loop (cdr lits) (+ i 1))))))
                       ((and (scalar-type? expected)
                             (eq? (scalar-base expected) 'boolean)
                             (memq name '(true false)))
                        (cons #t (eq? name 'true)))
                       (else #f))))
               (literal-value (and literal-entry (cdr literal-entry)))
               (literal-found? (and literal-entry #t)))
           (cond
             ((and location
                   (or (not literal-found?)
                       (let ((value (location-get location)))
                         (and (enum-value? value)
                              (eq? (enum-base-name
                                    (enum-value-type value))
                                   base-expected)))))
              (location-get location))
             (literal-found? literal-value)
             (location (location-get location))
             ((and expected (lookup-proc name env))
              (nullary-function-call
               (select-overload-for-expected
                (lookup-proc name env) expected)
               env))
             (else (eval-name name env)))))
       ((select)
        (or (and expected (enum-type? expected)
                 (symbol? (caddr expr))
                 (let loop ((lits (enum-literals expected)) (i 0))
                   (cond
                     ((null? lits) #f)
                     ((and (symbol? (car lits))
                           (eq? (car lits) (caddr expr)))
                      (make-enum-value expected i))
                     (else (loop (cdr lits) (+ i 1))))))
            (let ((resolved
                   (and (eq? (caddr expr) 'all)
                        (resolve-select-access-overload
                         expr expected env))))
              (if resolved
                  (let ((value (eval-procedure-call
                                (car resolved) (cdr resolved) env)))
                    (if (access-value? value)
                        (dereference-access value)
                        (eval-select expr env)))
                  (eval-select expr env)))))
       ((apply)
        (let ((saved *expected-apply-type*))
          (set! *expected-apply-type* expected)
          (guard (e (#t (set! *expected-apply-type* saved) (raise e)))
            (let ((result (eval-apply expr env)))
              (set! *expected-apply-type* saved)
              result))))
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
             (let ((value (eval-aggregate (cadr inner) type env)))
               (if (and (array-type? type)
                        (not (any (lambda (d) (dim-unbounded? d))
                                  (array-type-dims type))))
                   (let ((td (array-type-dims type))
                         (vd (array-value-dims value)))
                     (if (or (not (= (length td) (length vd)))
                             (let loop ((ts td) (ss vd))
                               (cond
                                 ((null? ts) #f)
                                 ((or (not (= (comparison-value (cadr (car ts)))
                                              (comparison-value (cadr (car ss)))))
                                      (not (= (comparison-value (caddr (car ts)))
                                              (comparison-value (caddr (car ss))))))
                                  #t)
                                 (else (loop (cdr ts) (cdr ss))))))
                         (raise-constraint!
                          "qualified aggregate bounds mismatch")
                         value))
                   value)))
            ((and (pair? inner) (eq? (car inner) 'null-record-aggregate))
             (make-record-value type '()))
            ((and (pair? inner) (eq? (car inner) 'extension-aggregate))
             (eval-extension-aggregate (cadr inner) (caddr inner)
                                       type env))
            ((and (pair? inner) (eq? (car inner) 'name)
                  (scalar-type? type)
                  (eq? (scalar-base type) 'boolean)
                  (memq (cadr inner) '(true false)))
             (eq? (cadr inner) 'true))
            ((and (pair? inner) (eq? (car inner) 'name)
                  (enum-type? type))
             (let loop ((lits (enum-literals type)) (i 0))
               (cond
                 ((null? lits)
                  (eval-conversion type (list (list 'pos inner)) env #t))
                 ((and (symbol? (car lits)) (eq? (car lits) (cadr inner)))
                  (make-enum-value type i))
                 (else (loop (cdr lits) (+ i 1))))))
            (else
             (convert-value type
                            (eval-expr-typed inner env type)
                            env #t)))))
       ((operator-call)
        (eval-operator-call (cadr expr) (caddr expr) env expected))
       ((unary)
        (let ((op (cadr expr))
              (operand-expr (caddr expr)))
          (cond
            ((and (eq? op 'not)
                  (or (modulus-for-type expected)
                      (let ((inferred (guard (e (#t #f))
                                       (infer-expression-type
                                        operand-expr env))))
                        (modulus-for-type inferred))))
             (let* ((modulus (or (modulus-for-type expected)
                                 (modulus-for-type
                                  (infer-expression-type operand-expr env))))
                    (operand (if expected
                                 (eval-expr-typed operand-expr env expected)
                                 (eval-expr operand-expr env))))
               (if (exact-integer-value? operand)
                   (modulo (- modulus 1 operand) modulus)
                   (eval-unary 'not operand))))
            ((eq? op 'not)
              (let* ((target (or expected (lookup-type 'boolean env)))
                     (operand (eval-expr-typed operand-expr env target))
                     (proc (lookup-proc 'not env))
                     (user-procs
                      (let ((ps (cond ((overload-set? proc)
                                       (overload-set-procs proc))
                                      ((procedure-value? proc) (list proc))
                                      (else '()))))
                        (let loop ((rest ps) (acc '()))
                          (cond ((null? rest) (reverse acc))
                                ((and (procedure-value? (car rest))
                                      (not (builtin? (car rest))))
                                 (loop (cdr rest) (cons (car rest) acc)))
                                (else (loop (cdr rest) acc))))))
                     (chosen
                      (and (pair? user-procs)
                           (select-operator
                            (make-overload-set user-procs)
                            (list operand) target))))
                (if chosen
                    (eval-procedure-call
                     chosen (list (list 'pos operand-expr)) env)
                    (eval-unary 'not operand))))
            (else
             (let* ((value (eval-expr operand-expr env))
                    (result (eval-unary op value))
                    (modulus
                     (or (and expected (modulus-for-type expected))
                         (and (memq op '(+ - abs))
                              (guard (e (#t #f))
                                (modulus-for-type
                                 (infer-expression-type
                                  operand-expr env)))))))
               (if (and modulus (exact-integer-value? result))
                   (modulo result modulus)
                   result))))))
       ((binary)
        (let* ((op (cadr expr))
               (result
                (if (and expected (fixed-scalar-type? expected)
                         (memq op '(+ - * /)))
                    (eval-fixed-binary op (caddr expr) (cadddr expr)
                                       env expected)
                    (eval-binary op (caddr expr) (cadddr expr)
                                 env expected)))
               (modulus
                (and (not (and expected
                               (scalar-type? expected)
                               (not (modulus-for-type expected))))
                     (or (and expected (modulus-for-type expected))
                         (and (memq op '(+ - * / ** mod rem))
                              (guard (e (#t #f))
                                (binary-modular-modulus
                                 #f (caddr expr) (cadddr expr) env)))))))
          (if (and modulus (exact-integer-value? result))
              (modulo result modulus)
              result)))
       ((membership)
        (let* ((choices (cadddr expr))
               (negated (caddr expr))
               (value-expr (cadr expr)))
          (if (aggregate-expression? value-expr)
              (let* ((items (map (lambda (choice) (eval-expr choice env))
                                 choices))
                     (target-type
                      (let loop ((rest items))
                        (cond ((null? rest) #f)
                              ((membership-type-descriptor? (car rest))
                               (car rest))
                              (else (loop (cdr rest))))))
                     (value
                      (if (and target-type (array-type? target-type))
                          (eval-expr-typed
                           value-expr env
                           (aggregate-type-for
                            (cadr value-expr)
                            (make-array-value-dims
                             target-type (array-type-dims target-type)
                             (make-vector 0))
                            env))
                          (eval-expr value-expr env)))
                     (tested-type
                      (guard (e (#t #f))
                        (infer-expression-type value-expr env)))
                     (tested-names (equality-type-names value-expr value env))
                     (found
                      (any (lambda (item)
                             (membership-item-match?
                              value item tested-type tested-names env))
                           items)))
                (if negated (if found #f #t) found))
              (let ((resolved-type
                     (resolve-overloaded-membership-type
                      value-expr choices env)))
                (if resolved-type
                    (let* ((value (eval-expr-typed value-expr env
                                                   resolved-type))
                           (tested-type resolved-type)
                           (tested-names
                            (equality-type-names value-expr value env))
                           (choice-type
                            (case-choice-expected-type resolved-type)))
                      (let loop ((cs choices))
                        (cond
                          ((null? cs) (if negated #t #f))
                          (else
                           (let* ((choice (car cs))
                                  (item
                                   (if (and (pair? choice)
                                            (eq? (car choice) 'range))
                                       (list 'range
                                             (eval-expr-typed (cadr choice)
                                                              env choice-type)
                                             (eval-expr-typed (caddr choice)
                                                              env choice-type))
                                       (eval-expr-typed choice env
                                                        choice-type))))
                             (if (membership-item-match?
                                  value item tested-type tested-names env)
                                 (if negated #f #t)
                                 (loop (cdr cs))))))))
                    (let* ((value (eval-expr value-expr env))
                           (tested-type
                            (or (guard (e (#t #f))
                                  (infer-expression-type value-expr env))
                                (equality-value-dynamic-type value)))
                           (tested-names
                            (equality-type-names value-expr value env)))
                      (let loop ((cs choices))
                        (cond
                          ((null? cs) (if negated #t #f))
                          (else
                           (let* ((choice (car cs))
                                  (item
                                   (cond
                                     ((and (pair? choice)
                                           (eq? (car choice) 'range)
                                           (pair? tested-type)
                                           (or (scalar-type? tested-type)
                                               (enum-type? tested-type)))
                                      (if (exact-rational? value)
                                          (list 'range
                                                (eval-expr (cadr choice) env)
                                                (eval-expr (caddr choice) env))
                                          (let ((choice-type
                                                 (case-choice-expected-type
                                                  tested-type)))
                                            (list 'range
                                                  (eval-expr-typed
                                                   (cadr choice)
                                                   env choice-type)
                                                  (eval-expr-typed
                                                   (caddr choice)
                                                   env choice-type)))))
                                     (else (eval-expr choice env)))))
                             (if (membership-item-match?
                                  value item tested-type tested-names env)
                                 (if negated #f #t)
                                 (loop (cdr cs)))))))))))))
       ((raise-expr)
        (let ((value (eval-expr (cadr expr) env))
              (message (and (caddr expr) (eval-expr (caddr expr) env))))
          (if (not (exception-object? value))
              (ada-internal-error "raise expression requires an exception"))
          (raise (list 'ada-exception value message))))
       ((case-expr)
        (let* ((selector-expr (cadr expr))
               (value (eval-expr selector-expr env))
               (selector-type (case-selector-type selector-expr value env))
               (alternatives (caddr expr)))
          (let loop ((alts alternatives))
            (if (null? alts)
                (raise-constraint!
                 "case expression has no matching alternative")
                (let* ((alt (car alts))
                       (choices (car alt))
                       (body (cadr alt)))
                  (if (or (and (pair? choices)
                               (eq? (caar choices) 'others-choice))
                          (any (lambda (choice)
                                 (and (not (eq? (car choice) 'others-choice))
                                      (case-parsed-choice-matches?
                                       choice value selector-type env)))
                               choices))
                      (eval-expr-typed body env expected)
                      (loop (cdr alts))))))))
       ((quantified)
        (let* ((quantifier (cadr expr))
               (var (caddr expr))
               (mode (cadddr expr))
               (reverse? (car (cddddr expr)))
               (domain (cadr (cddddr expr)))
               (predicate (caddr (cddddr expr)))
               (all? (eq? quantifier 'all))
               (bool-type (lookup-type 'boolean env)))
          (define (loop-var-type value)
            (cond ((enum-value? value) (enum-value-type value))
                  ((boolean-value? value) (lookup-type 'boolean env))
                  ((char? value) (lookup-type 'character env))
                  (else (lookup-type 'integer env))))
          (define (run-predicate var-type value)
            (let* ((frame (make-frame))
                   (cell (make-cell var-type #f value)))
              (define-object! var cell (list frame))
              (let ((result (eval-expr-typed predicate
                                             (cons frame env)
                                             bool-type)))
                (if (not (boolean-value? result))
                    (ada-internal-error
                     "quantified expression predicate is not Boolean"))
                result)))
          (cond
            ((eq? mode 'in)
             (let ((range (eval-expr domain env)))
               (call-with-values
                (lambda () (range->bounds range))
                (lambda (raw-low raw-high)
                  (let* ((var-type (loop-var-type raw-low))
                         (valid (<= (discrete-compare raw-low raw-high) 0))
                         (start (if reverse? raw-high raw-low))
                         (end (if reverse? raw-low raw-high)))
                    (if (not valid)
                        all?
                        (let loop ((value start))
                          (let ((r (run-predicate var-type value)))
                            (cond
                              ((and all? (not r)) #f)
                              ((and (not all?) r) #t)
                              ((= (discrete-compare value end) 0) all?)
                              (else
                               (loop (if reverse?
                                         (discrete-prev value)
                                         (discrete-next value)))))))))))))
            ((eq? mode 'of)
             (let ((sequence (eval-expr domain env)))
               (cond
                 ((array-value? sequence)
                  (let* ((elems (array-value-elems sequence))
                         (elem-type
                          (array-element-type (array-value-type sequence)))
                         (offsets (array-canonical-offsets sequence))
                         (ordered (if reverse?
                                      (reverse offsets)
                                      offsets)))
                    (let loop ((rest ordered))
                      (if (null? rest)
                          all?
                          (let ((r (run-predicate elem-type
                                                  (vector-ref elems (car rest)))))
                            (cond
                              ((and all? (not r)) #f)
                              ((and (not all?) r) #t)
                              (else (loop (cdr rest)))))))))
                 ((string? sequence)
                  (let* ((n (string-length sequence))
                         (char-type (lookup-type 'character env)))
                    (let loop ((i (if reverse? (- n 1) 0)))
                      (if (or (and reverse? (< i 0))
                              (and (not reverse?) (>= i n)))
                          all?
                          (let ((r (run-predicate char-type
                                                  (string-ref sequence i))))
                            (cond
                              ((and all? (not r)) #f)
                              ((and (not all?) r) #t)
                              (else (loop (+ i (if reverse? -1 1))))))))))
                 (else
                  (ada-internal-error
                   "quantified expression requires an array or string")))))
            (else (ada-internal-error "invalid quantified expression mode")))))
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
       ((delta-aggregate)
        (eval-delta-aggregate (cadr expr) (caddr expr) expected env))
       ((aggregate)
        (if expected
            (eval-aggregate (cadr expr) expected env)
            (ada-internal-error
             (string-append "aggregate requires a known type in "
                            (display-to-string *current-stmt*)))))
       ((typed-range)
        (let* ((type-name (cadr expr))
               (type (or (lookup-type type-name env)
                         (ada-internal-error
                          (string-append "undeclared type "
                                         (symbol->string type-name)))))
               (low-expr (caddr expr))
               (high-expr (cadddr expr))
               (typed-literal?
                (or (enum-type? type)
                    (and (scalar-type? type)
                         (memq (scalar-base type)
                               '(boolean character)))))
               (low (if typed-literal?
                        (eval-expr-typed low-expr env type)
                        (eval-expr low-expr env)))
               (high (if typed-literal?
                         (eval-expr-typed high-expr env type)
                         (eval-expr high-expr env))))
          (if (and (<= (discrete-compare low high) 0)
                   (or (not (type-accepts? type low))
                       (not (type-accepts? type high))))
              (raise-constraint! "typed range bounds outside subtype"))
          (list 'range low high type)))
       ((range)
        (let* ((low-expr (cadr expr))
               (high-expr (caddr expr))
               (hi-type (range-bound-declared-type high-expr env))
               (lo-type (range-bound-declared-type low-expr env))
               (expected-type
                (cond
                  ((and hi-type (enum-type? hi-type)) hi-type)
                  ((and lo-type (enum-type? lo-type)) lo-type)
                  ((and hi-type (scalar-type? hi-type)) hi-type)
                  ((and lo-type (scalar-type? lo-type)) lo-type)
                  (else #f)))
               (low (if expected-type
                        (eval-expr-typed low-expr env expected-type)
                        (eval-expr low-expr env)))
               (high (if expected-type
                         (eval-expr-typed high-expr env expected-type)
                         (eval-expr high-expr env))))
          (list 'range low high)))
       (else (ada-internal-error (string-append "unknown expression: " (display-to-string expr))))))))

(define (procedure-callable-nullary? proc)
  (and (procedure-value? proc)
       (procedure-return proc)
       (let loop ((ps (procedure-params proc)))
         (or (null? ps)
             (and (cadddr (car ps)) (loop (cdr ps)))))))

(define (select-overload-for-expected proc expected)
  (if (and expected (overload-set? proc))
      (let ((matches
             (let loop ((ps (overload-set-procs proc)) (acc '()))
               (cond
                 ((null? ps) (reverse acc))
                 ((and (procedure-value? (car ps))
                       (let ((ret (procedure-return (car ps))))
                         (and ret
                              (eq? (type-name ret)
                                   (type-name expected)))))
                  (loop (cdr ps) (cons (car ps) acc)))
                 (else (loop (cdr ps) acc))))))
        (if (= (length matches) 1)
            (car matches)
            proc))
      proc))

(define (nullary-function-call proc env)
  (cond
    ((builtin? proc)
     (eval-procedure-call proc '() env))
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


(define (prefixed-prefix-info prefix-value env . expr-arg)
  (cond
    ((container-vector-value? prefix-value)
     (let ((type (container-vector-value-type prefix-value)))
       (and (container-vector-type? type)
            (assq (type-name type) *tagged-type-parents*)
            (list #f type))))
    ((container-cursor-value? prefix-value)
     (let ((type (container-cursor-value-type prefix-value)))
       (and (container-cursor-type? type)
            (assq (type-name type) *tagged-type-parents*)
            (list #f type))))
    ((record-value? prefix-value)
     (let ((type (record-value-type prefix-value)))
       (and (record-type? type)
            (assq (type-name type) *tagged-type-parents*)
            (list #f type))))
    ((access-value? prefix-value)
     (let* ((stored-access-type (access-value-type prefix-value))
            (location-access-type
             (and (pair? expr-arg)
                  (let ((loc (and (location-of-object (car expr-arg) env))))
                    (and loc (location-type loc)))))
            (access-type
             (or stored-access-type
                 (and (access-type? location-access-type)
                      location-access-type)))
            (designated (and access-type
                             (access-type-designated access-type)))
            (value (if (null-access? prefix-value)
                       #f
                       (location-get (access-value-cell prefix-value))))
            (type (cond
                    ((and (record-value? value)
                          (record-type? (record-value-type value)))
                     (record-value-type value))
                    ((record-type? designated) designated)
                    ((class-wide-type? designated)
                     (class-wide-base designated))
                    ((access-type? location-access-type)
                     (let ((ld (access-type-designated
                                location-access-type)))
                       (cond ((record-type? ld) ld)
                             ((class-wide-type? ld)
                              (class-wide-base ld))
                             (else #f))))
                    (else #f))))
       (and type
            (record-type? type)
            (assq (type-name type) *tagged-type-parents*)
            (list #t type))))
    (else #f)))

(define (prefixed-param-base-name param)
  (let ((type (caddr param)))
    (cond
      ((access-type? type)
       (let ((designated (access-type-designated type)))
         (cond
           ((class-wide-type? designated)
            (type-name (class-wide-base designated)))
           ((record-type? designated) (type-name designated))
           (else #f))))
      ((class-wide-type? type)
       (type-name (class-wide-base type)))
      ((record-type? type) (type-name type))
      ((container-vector-type? type) (type-name type))
      ((container-cursor-type? type) (type-name type))
      (else #f))))

(define (prefixed-param-compatible? prefix-type param)
  (let ((base (prefixed-param-base-name param)))
    (and base
         (record-is-covered? prefix-type base)
         (tagged-distance prefix-type base))))

(define (prefixed-same-remaining-profile? q p)
  (let ((qp (procedure-params q))
        (pp (procedure-params p)))
    (and (= (length qp) (length pp))
         (let loop ((qs (cdr qp)) (ps (cdr pp)))
           (cond
             ((null? qs) #t)
             ((eq? (type-name (caddr (car qs)))
                   (type-name (caddr (car ps))))
              (loop (cdr qs) (cdr ps)))
             (else #f)))
         (let ((qr (procedure-return q))
               (pr (procedure-return p)))
           (or (and (not qr) (not pr))
               (and qr pr (eq? (type-name qr) (type-name pr))))))))

(define (prefixed-shadowed? candidate candidates prefix-type)
  (let ((distance (prefixed-param-compatible? prefix-type
                                              (car (procedure-params candidate)))))
    (let loop ((ps candidates))
      (cond
        ((null? ps) #f)
        ((eq? (car ps) candidate) (loop (cdr ps)))
        ((and (prefixed-same-remaining-profile? (car ps) candidate)
              (let ((other-distance
                     (prefixed-param-compatible? prefix-type
                                                 (car (procedure-params (car ps))))))
                (and other-distance distance
                     (< other-distance distance))))
         #t)
        (else (loop (cdr ps)))))))

(define (prefixed-candidate-procedures suffix prefix-type env)
  (let loop ((ps (all-procedures-named suffix env)) (acc '()))
    (cond
      ((null? ps) (reverse acc))
      ((or (not (procedure-value? (car ps)))
           (derived-procedure? (car ps))
           (null? (procedure-params (car ps)))
           (memq (car ps) acc)
           (not (prefixed-param-compatible?
                 prefix-type (car (procedure-params (car ps))))))
       (loop (cdr ps) acc))
      (else (loop (cdr ps) (cons (car ps) acc))))))

(define (prefixed-record-location prefix-expr value env)
  (or (location-of-object prefix-expr env)
      (let ((current value))
        (make-location
         (record-value-type value) #t
         (lambda () current)
         (lambda (new-value) (set! current new-value))))))

(define (prefixed-view-call prefix-expr prefix-value suffix args env)
  (let ((info (prefixed-prefix-info prefix-value env prefix-expr)))
    (and info
         (let* ((is-access? (car info))
                (prefix-type (cadr info))
                (all-candidates
                 (prefixed-candidate-procedures suffix prefix-type env)))
           (and (pair? all-candidates)
                (let* ((candidates
                        (let loop ((ps all-candidates) (acc '()))
                          (cond
                            ((null? ps) (reverse acc))
                            ((prefixed-shadowed? (car ps)
                                                 all-candidates prefix-type)
                             (loop (cdr ps) acc))
                            (else (loop (cdr ps) (cons (car ps) acc))))))
                       (first-kind
                        (if (access-type?
                             (caddr (car (procedure-params (car candidates)))))
                            'access
                            'object)))
                  (when (and is-access? (null-access? prefix-value))
                    (raise-constraint! "dereference of null access"))
                  (let* ((prefix-node
                          (if (eq? first-kind 'access)
                              (if is-access?
                                  (list 'pref-access prefix-value)
                                  (list 'pref-access
                                        (make-access-value
                                         (make-access-type
                                          (fresh-anonymous-type-name)
                                          prefix-type)
                                         (prefixed-record-location
                                          prefix-expr prefix-value env))))
                              (list 'pref-location
                                    (if is-access?
                                        (access-value-cell prefix-value)
                                        (prefixed-record-location
                                         prefix-expr prefix-value env)))))
                         (full-args
                          (cons (list 'pos prefix-node) args))
                         (chosen
                          (select-overload
                           (make-overload-set candidates)
                           full-args env)))
                    (cons 'prefixed
                          (eval-procedure-call chosen full-args env)))))))))

(define (split-last-dotted-symbol name)
  (let* ((text (symbol->string name))
         (length (string-length text)))
    (let loop ((i (- length 1)))
      (cond
        ((< i 0) #f)
        ((char=? (string-ref text i) #\.)
         (cons (string->symbol (substring text 0 i))
               (string->symbol (substring text (+ i 1) length))))
        (else (loop (- i 1)))))))

(define (dotted-symbol-to-expression name)
  (let ((text (symbol->string name)))
    (let loop ((start 0) (parts '()))
      (let ((dot (let scan ((i start))
                   (cond ((>= i (string-length text)) #f)
                         ((char=? (string-ref text i) #\.) i)
                         (else (scan (+ i 1)))))))
        (if dot
            (loop (+ dot 1)
                  (cons (string->symbol (substring text start dot)) parts))
            (let ((all (reverse (cons (string->symbol
                                       (substring text start
                                                  (string-length text)))
                                      parts))))
              (let build ((ps all))
                (if (null? (cdr ps))
                    (list 'name (car ps))
                    (list 'select (build (reverse (cdr (reverse ps))))
                          (car (reverse ps)))))))))))

(define (prefixed-view-bound-procedure target-name env . signature-arg)
  (let ((parts (and (symbol? target-name)
                    (split-last-dotted-symbol target-name))))
    (and parts
         (let* ((base-name (car parts))
                (suffix (cdr parts))
                (prefix-expr (dotted-symbol-to-expression base-name))
                (prefix-value (guard (e (#t 'failed))
                                (eval-expr prefix-expr env))))
           (and (not (eq? prefix-value 'failed))
                (let* ((info (prefixed-prefix-info prefix-value env prefix-expr))
                       (is-access? (and info (car info)))
                       (prefix-type (and info (cadr info)))
                       (all-candidates
                        (and info
                             (prefixed-candidate-procedures
                              suffix prefix-type env))))
                  (and (pair? all-candidates)
                       (let* ((candidates
                               (let loop ((ps all-candidates) (acc '()))
                                 (cond
                                   ((null? ps) (reverse acc))
                                   ((prefixed-shadowed? (car ps)
                                                        all-candidates
                                                        prefix-type)
                                    (loop (cdr ps) acc))
                                   (else (loop (cdr ps)
                                               (cons (car ps) acc))))))
                              (signature (and (pair? signature-arg)
                                              (car signature-arg)))
                              (matching
                               (if signature
                                   (let ((want-params (car signature))
                                         (want-ret (cadr signature)))
                                     (let loop ((ps candidates) (acc '()))
                                       (cond
                                         ((null? ps) (reverse acc))
                                         (else
                                          (let* ((proc (car ps))
                                                 (params
                                                  (procedure-params proc))
                                                 (ret (procedure-return proc))
                                                 (ok-len
                                                  (= (length params)
                                                     (+ 1 (length
                                                           want-params))))
                                                 (ok-ret
                                                  (if want-ret
                                                      (and ret
                                                           (eq? (type-name ret)
                                                                (type-name
                                                                 want-ret)))
                                                      (not ret))))
                                            (if (and ok-len ok-ret)
                                                (loop (cdr ps)
                                                      (cons proc acc))
                                                (loop (cdr ps) acc)))))))
                                   candidates))
                              (target (and (pair? matching)
                                           (car matching))))
                         (and target
                              (begin
                                (when (and is-access?
                                           (null-access? prefix-value))
                                  (raise-constraint!
                                   "dereference of null access"))
                              (let* ((first-param
                                      (car (procedure-params target)))
                                     (first-kind
                                      (if (access-type? (caddr first-param))
                                          'access 'object))
                                     (record-location
                                      (if is-access?
                                          (access-value-cell prefix-value)
                                          (prefixed-record-location
                                           prefix-expr prefix-value env)))
                                     (prefix-node
                                      (if (eq? first-kind 'access)
                                          (if is-access?
                                              (list 'pref-access prefix-value)
                                              (list 'pref-access
                                                    (make-access-value
                                                     (make-access-type
                                                      (fresh-anonymous-type-name)
                                                      prefix-type)
                                                     record-location)))
                                          (list 'pref-location
                                                record-location)))
                                     (wrapper-params
                                      (if signature
                                          (car signature)
                                          (cdr (procedure-params target))))
                                     (wrapper-ret
                                      (if signature
                                          (cadr signature)
                                          (procedure-return target))))
                                (make-procedure
                                 suffix wrapper-params wrapper-ret '()
                                 (list 'prefixed-view-bound
                                       target prefix-node)
                                 env))))))))))))

(define (prefixed-suffix-field? prefix-value suffix)
  (let ((value (cond
                 ((record-value? prefix-value) prefix-value)
                 ((and (access-value? prefix-value)
                       (not (null-access? prefix-value)))
                  (location-get (access-value-cell prefix-value)))
                 (else #f))))
    (and (record-value? value)
         (assq suffix (record-value-fields value))
         #t)))

(define (implicit-dereference-discriminant-for-type type)
  (and (pair? type) (record-type? type)
       (let ((entry (assq (type-name type)
                          *implicit-dereference-discriminants*)))
         (and entry (cdr entry)))))

(define (record-implicit-dereference-location value)
  (let* ((type (and (record-value? value) (record-value-type value)))
         (dname (and type
                     (implicit-dereference-discriminant-for-type type))))
    (if (not dname)
        #f
        (let* ((entry (assq dname (record-value-fields value)))
               (access (and entry (location-get (cdr entry)))))
          (if (not (access-value? access))
              (ada-internal-error
               "implicit dereference discriminant is not an access value")
              (if (null-access? access)
                  (raise-constraint! "dereference of null access")
                  (access-value-cell access)))))))

(define (procedure-may-return-implicit-deref? proc)
  (let ((procs (cond ((procedure-value? proc) (list proc))
                     ((overload-set? proc) (overload-set-procs proc))
                     (else '()))))
    (any (lambda (p)
           (and (procedure-value? p)
                (let ((ret (procedure-return p)))
                  (and ret
                       (record-type? ret)
                       (implicit-dereference-discriminant-for-type ret)
                       #t))))
         procs)))

(define (select-base-with-implicit-deref base member)
  (if (and (record-value? base)
           (not (assq member (record-value-fields base)))
           (implicit-dereference-discriminant-for-type
            (record-value-type base)))
      (let ((loc (record-implicit-dereference-location base)))
        (location-get loc))
      base))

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
             (let* ((raw-base (guard (e ((ada-exception-condition? e)
                                        (raise e))
                                       (#t 'failed))
                                (eval-expr (cadr expr) env)))
                    (base (if (record-value? raw-base)
                              (select-base-with-implicit-deref
                               raw-base (caddr expr))
                              raw-base)))
               (if (or (eq? base 'failed)
                       (procedure-value? base)
                       (builtin? base)
                       (overload-set? base)
                       (task-value? base)
                       (task-type? base))
                   (let* ((suffix (symbol-last-suffix full))
                          (location (and suffix (lookup-object suffix env)))
                          (proc (and suffix (not location)
                                     (lookup-proc suffix env))))
                     (cond
                       (location (location-get location))
                       (proc (nullary-function-call proc env))
                       (else
                        (ada-internal-error
                         (string-append "cannot resolve expanded name "
                                        (symbol->string full))))))
                   (let ((prefixed
                          (and (pair? expr)
                               (eq? (car expr) 'select)
                               (not (prefixed-suffix-field?
                                     base (caddr expr)))
                               (prefixed-view-call
                                (cadr expr) base (caddr expr) '() env))))
                     (if prefixed
                         (cdr prefixed)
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
                                            (symbol->string
                                             (caddr expr)))))))))))))
        (let* ((prefix-expr (cadr expr))
               (raw-base (eval-expr prefix-expr env))
               (base (if (record-value? raw-base)
                         (select-base-with-implicit-deref
                          raw-base (caddr expr))
                         raw-base))
               (prefixed
                (and (pair? expr)
                     (eq? (car expr) 'select)
                     (not (prefixed-suffix-field? base (caddr expr)))
                     (prefixed-view-call
                      prefix-expr base (caddr expr) '() env))))
          (if prefixed
              (cdr prefixed)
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
                 (ada-internal-error
                  "selection requires a record value"))))))))

(define (task-accept-matches? stmt env entry-name call-index)
  (let ((accept-name (list-ref stmt 1))
        (accept-index (list-ref stmt 2)))
    (and (eq? accept-name entry-name)
         (if accept-index
             (let ((value (eval-expr accept-index env)))
               (or (not call-index) (equal? value call-index)))
             #t))))

(define (yield-current-task! . waiting-arg)
  (let ((waiting? (and (pair? waiting-arg) (car waiting-arg))))
    (call/cc
     (lambda (k)
       (task-value-set-resume! *current-task* k)
       (task-value-set-waiting! *current-task* (if waiting? #t #f))
       (if (not (memq *current-task* *suspended-tasks*))
           (set! *suspended-tasks* (cons *current-task* *suspended-tasks*)))
       (*task-return* 'yielded)))))

(define (task-body-entry-for-type type)
  (let loop ((name (and (pair? type) (type-name type))))
    (cond
      ((not (symbol? name)) #f)
      ((assq name *task-bodies*) => (lambda (entry) entry))
      (else (let ((parent (derived-type-parent name)))
              (and parent (loop parent)))))))

(define (start-task! task)
  (if (or (task-value-done? task) (task-value-resume task))
      task
      (let* ((type (task-value-type task))
             (body-entry (task-body-entry-for-type type))
             (body-info (and body-entry (cdr body-entry)))
             (decls (and body-info (vector-ref body-info 0)))
             (body (and body-info (vector-ref body-info 1)))
             (saved-task *current-task*)
             (saved-entry *current-task-entry*)
             (saved-return *task-return*)
             (parent-active (current-active-priority))
             (task-base (task-value-priority task))
             (activation-active (if (> task-base parent-active)
                                    task-base parent-active))
             (saved-active (current-active-priority)))
        (if (not body)
            (ada-internal-error "task body is not defined"))
        (let ((result
               (call/cc
                (lambda (caller)
                  (set! *task-return* caller)
                  (set! *current-task* task)
                  (set! *current-task-entry* (list #f #f '() #f))
                  (let* ((frame (make-frame))
                         (task-env (cons frame (vector-ref body-info 2))))
                    (task-value-set-frame! task frame)
                    (install-task-discriminants! type frame)
                    (set-active-priority! activation-active)
                    (exec-declarations decls task-env)
                    (when (assq (type-name type) *task-type-priorities*)
                      (activate-tasks-in-frame! frame))
                    (set-active-priority! #f)
                    (let ((signal (execute-body body task-env)))
                      (when (eq? signal 'normal)
                        (task-value-set-done! task #t))
                      ((*task-return*) 'done)))))))
          (set-active-priority! saved-active)
          (set! *current-task* saved-task)
          (set! *current-task-entry* saved-entry)
          (set! *task-return* saved-return)
          result))))

(define (resume-suspended-tasks! . exclude)
  (let ((tasks (reverse *suspended-tasks*))
        (excluded '())
        (saved-task *current-task*)
        (saved-entry *current-task-entry*)
        (saved-return *task-return*))
    (set! *suspended-tasks* '())
    (for-each
     (lambda (task)
       (if (memq task exclude)
           (set! excluded (cons task excluded))
           (let ((resume (task-value-resume task)))
             (when (and resume (not (task-value-done? task)))
               (task-value-set-resume! task #f)
               (task-value-set-waiting! task #f)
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
    (set! *current-task-entry* saved-entry)
    (set! *task-return* saved-return)))

(define (resume-task-now! task)
  (set! *suspended-tasks* (remove-eq task *suspended-tasks*))
  (let ((resume (task-value-resume task))
        (saved-task *current-task*)
        (saved-return *task-return*)
        (saved-entry *current-task-entry*))
    (when (and resume (not (task-value-done? task)))
      (task-value-set-resume! task #f)
      (task-value-set-waiting! task #f)
      (set! *current-task* task)
      (set! *current-task-entry* (list #f #f '() #f))
      (call/cc
       (lambda (caller)
         (set! *task-return* caller)
         (resume 'resume)))
      (set! *current-task* saved-task)
      (set! *task-return* saved-return)
      (set! *current-task-entry* saved-entry))))

(define (drain-runnable-tasks!)
  (let loop ()
    (let ((task
           (let find ((tasks (reverse *suspended-tasks*)))
             (cond
               ((null? tasks) #f)
               ((and (not (task-value-done? (car tasks)))
                     (not (task-value-waiting? (car tasks)))
                     (task-value-resume (car tasks)))
                (car tasks))
               (else (find (cdr tasks)))))))
      (when task
        (set! *suspended-tasks* (remove-eq task *suspended-tasks*))
        (let ((resume (task-value-resume task))
              (saved-task *current-task*)
              (saved-return *task-return*)
              (saved-entry *current-task-entry*))
          (task-value-set-resume! task #f)
          (task-value-set-waiting! task #f)
          (set! *current-task* task)
          (set! *current-task-entry* (list #f #f '() #f))
          (call/cc
           (lambda (caller)
             (set! *task-return* caller)
             (resume 'resume)))
          (set! *current-task* saved-task)
          (set! *task-return* saved-return)
          (set! *current-task-entry* saved-entry))
        (loop)))))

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
         (ceiling-entry (assq key *protected-ceilings*))
         (_ (when (and ceiling-entry
                       (> (current-active-priority) (cdr ceiling-entry)))
              (raise-program-error!
               "protected operation ceiling priority exceeded")))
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
                (begin (yield-current-task! #t) (loop))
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

(define (package-qualified-select? base-expr)
  (and (pair? base-expr)
       (eq? (car base-expr) 'select)
       (let ((prefix (dotted-name (cadr base-expr))))
         (and (symbol? prefix) (find-package-frame prefix) #t))))

(define (protected-application-info base-expr env)
  (and (pair? base-expr)
       (eq? (car base-expr) 'select)
       (not (package-qualified-select? base-expr))
       (let ((value (guard (e (#t #f))
                      (eval-expr (cadr base-expr) env))))
         (let ((value (if (access-value? value)
                          (dereference-access value)
                          value)))
           (and (protected-value? value)
                (list value (caddr base-expr)))))))

(define (check-task-entry-family-bounds type entry-name index env)
  (when index
    (let ((entry
           (let loop ((entries (task-type-entries type)))
             (cond
               ((null? entries) #f)
               ((and (pair? (car entries))
                     (eq? (cadr (car entries)) entry-name))
                (car entries))
               (else (loop (cdr entries)))))))
      (when (and entry (>= (length entry) 3))
        (let ((family (caddr entry)))
          (when (and (pair? family) (eq? (car family) 'range))
            (let ((low (eval-expr (cadr family) env))
                  (high (eval-expr (caddr family) env)))
              (when (or (compare-values index low <)
                        (compare-values index high >))
                (raise-constraint!
                 "entry family index is out of range")))))))))

(define (call-task-entry task entry-name index args caller-env)
  (let* ((type (task-value-type task))
         (body-entry (task-body-entry-for-type type))
         (body-info (and body-entry (cdr body-entry)))
         (decls (and body-info (vector-ref body-info 0)))
         (body (and body-info (vector-ref body-info 1))))
    (if (not body)
        (ada-internal-error "task body is not defined"))
    (check-task-entry-family-bounds type entry-name index caller-env)
    (if (task-value-done? task)
        (raise (list 'ada-exception
                     (predefined-exception 'tasking_error)
                     "entry call on terminated task")))
    (set! *suspended-tasks* (remove-eq task *suspended-tasks*))
    (let ((saved-task *current-task*)
          (saved-entry *current-task-entry*)
          (saved-return *task-return*)
          (caller-priority (current-active-priority)))
      (let ((result
             (call/cc
              (lambda (caller)
                (set! *task-return* caller)
                (set! *current-task* task)
                (set! *current-task-entry*
                      (list entry-name index args caller-env caller-priority))
                (let ((resume (task-value-resume task)))
                  (task-value-set-waiting! task #f)
                  (if resume
                      (begin
                        (task-value-set-resume! task #f)
                        (resume 'resume))
                      (let* ((frame (make-frame))
                             (task-env (cons frame (vector-ref body-info 2))))
                        (task-value-set-frame! task frame)
                        (install-task-discriminants! type frame)
                        (exec-declarations decls task-env)
                        (let ((signal (execute-body body task-env)))
                          (task-value-set-done! task #t)
                          (if (not (or (eq? signal 'normal)
                                       (and (pair? signal)
                                            (eq? (car signal) 'return)
                                            (eq? (cadr signal) 'no-value))))
                              (ada-internal-error
                               "invalid control signal in task body"))
                          ((*task-return*) 'done)))))))))
        (if (and (task-value-waiting? task)
                 (task-wait-info task))
            (if saved-task
                (call/cc
                 (lambda (resume-call)
                   (add-pending-call!
                    task
                    (list entry-name index args caller-env resume-call
                          saved-task saved-entry saved-return
                          caller-priority))
                   (set! *current-task* saved-task)
                   (set! *current-task-entry* saved-entry)
                   (set! *task-return* saved-return)
                   (*task-return* 'blocked)))
                (ada-internal-error
                 "entry call blocked while no caller task is active"))
            (begin
              (resume-suspended-tasks! task)
              (set! *current-task* saved-task)
              (set! *current-task-entry* saved-entry)
              (set! *task-return* saved-return)
              result))))))

(define (task-wait-info task)
  (let ((entry (assq task *task-waits*)))
    (and entry (cdr entry))))

(define (clear-task-wait! task)
  (set! *task-waits*
        (let loop ((es *task-waits*) (acc '()))
          (cond ((null? es) (reverse acc))
                ((eq? (caar es) task) (loop (cdr es) acc))
                (else (loop (cdr es) (cons (car es) acc)))))))

(define (set-task-wait! task info)
  (clear-task-wait! task)
  (set! *task-waits* (cons (cons task info) *task-waits*)))

(define (remove-pending-call-entry! task)
  (set! *task-pending-calls*
        (let loop ((es *task-pending-calls*) (acc '()))
          (cond ((null? es) (reverse acc))
                ((eq? (caar es) task) (loop (cdr es) acc))
                (else (loop (cdr es) (cons (car es) acc)))))))

(define (add-pending-call! task record)
  (let ((entry (assq task *task-pending-calls*)))
    (if entry
        (set-cdr! entry (append (cdr entry) (list record)))
        (set! *task-pending-calls*
              (cons (cons task (list record)) *task-pending-calls*)))))

(define (pending-call-matches? pending name index env)
  (let ((pname (car pending))
        (pidx (cadr pending)))
    (and (eq? pname name)
         (if index
             (let ((value (eval-expr index env)))
               (or (not pidx) (equal? value pidx)))
             #t))))

(define (take-pending-call task name index env)
  (let ((entry (and task (assq task *task-pending-calls*))))
    (if (not entry)
        #f
        (let loop ((cs (cdr entry)) (prefix '()))
          (cond
            ((null? cs) #f)
            ((pending-call-matches? (car cs) name index env)
             (let ((remaining (append (reverse prefix) (cdr cs))))
               (if (null? remaining)
                   (remove-pending-call-entry! task)
                   (set-cdr! entry remaining))
               (car cs)))
            (else (loop (cdr cs) (cons (car cs) prefix))))))))

(define (pending-call-available? task name index env)
  (let ((entry (and task (assq task *task-pending-calls*))))
    (and entry
         (any (lambda (pending)
                (pending-call-matches? pending name index env))
              (cdr entry)))))

(define (run-accept-with-priority stmt env args caller-env caller-priority)
  (let* ((own-active (current-active-priority))
         (saved-active own-active)
         (rendezvous-priority
          (if (and caller-priority (> caller-priority own-active))
              caller-priority
              own-active)))
    (set-active-priority! rendezvous-priority)
    (guard (e (#t (set-active-priority! saved-active) (raise e)))
      (let ((signal (accept-bind-and-run stmt env args caller-env)))
        (set-active-priority! saved-active)
        signal))))

(define (accept-bind-and-run stmt env args caller-env)
  (let* ((raw-params (list-ref stmt 3))
         (params
          (map (lambda (p)
                 (list (car p) (cadr p)
                       (resolve-type-spec (caddr p) env)
                       (cadddr p)))
               raw-params))
         (proc (make-procedure (list-ref stmt 1) params #f '() '() env))
         (accept-frame (make-frame)))
    (let ((copy-outs (bind-arguments! proc args caller-env accept-frame)))
      (let ((signal (execute-body (list-ref stmt 4)
                                  (cons accept-frame env))))
        (perform-argument-copy-outs! copy-outs)
        (if (and (pair? signal) (eq? (car signal) 'return)
                 (eq? (cadr signal) 'no-value))
            'normal
            signal)))))

(define (resume-pending-call pending)
  (let ((resume-call (list-ref pending 4))
        (caller-task (list-ref pending 5))
        (caller-entry (list-ref pending 6))
        (saved-task *current-task*)
        (saved-entry *current-task-entry*)
        (saved-return *task-return*))
    (call/cc
     (lambda (back)
       (set! *current-task* caller-task)
       (set! *current-task-entry* caller-entry)
       (set! *task-return* back)
       (resume-call 'accepted)))
    (set! *current-task* saved-task)
    (set! *current-task-entry* saved-entry)
    (set! *task-return* saved-return)))

(define (execute-accept-stmt stmt env)
  (if (not *current-task-entry*)
      (ada-internal-error "accept outside a task entry call"))
  (let ((name (list-ref stmt 1))
        (index (list-ref stmt 2)))
    (let loop ()
      (let ((call-name (car *current-task-entry*))
            (call-index (cadr *current-task-entry*))
            (args (caddr *current-task-entry*))
            (caller-env (cadddr *current-task-entry*)))
        (cond
          ((not call-name)
           (let ((pending
                  (and *current-task*
                       (take-pending-call *current-task*
                                          name index env))))
             (if pending
                 (begin
                   (clear-task-wait! *current-task*)
                   (let ((signal
                          (run-accept-with-priority
                           stmt env (list-ref pending 2)
                           (list-ref pending 3)
                           (and (>= (length pending) 9)
                                (list-ref pending 8)))))
                     (resume-pending-call pending)
                     (yield-current-task! #f)
                     signal))
                 (begin
                   (set-task-wait! *current-task*
                                   (list 'accept name index))
                   (yield-current-task! #t)
                   (loop)))))
          ((not (and (eq? name call-name)
                     (if index
                         (let ((value (eval-expr index env)))
                           (or (not call-index)
                               (equal? value call-index)))
                         #t)))
           (set-task-wait! *current-task*
                           (list 'accept name index))
           (yield-current-task! #t)
           (loop))
          (else
           (clear-task-wait! *current-task*)
           (let ((caller-priority
                  (and (>= (length *current-task-entry*) 5)
                       (list-ref *current-task-entry* 4))))
             (let ((signal
                    (run-accept-with-priority
                     stmt env args caller-env caller-priority)))
               (yield-current-task! #f)
               signal))))))))

(define (activate-task! task)
  (if (not (memq task *activated-tasks*))
      (begin
        (set! *activated-tasks* (cons task *activated-tasks*))
        (let* ((type (task-value-type task))
               (body-entry (task-body-entry-for-type type)))
          (when body-entry
            (start-task! task))))))

(define (activate-tasks-in-frame! frame)
  (for-each
   (lambda (entry)
     (let* ((location (cdr entry))
            (value (location-get location)))
       (when (and (task-value? value)
                  (let ((type (task-value-type value)))
                    (and (pair? type) (task-type? type))))
         (activate-task! value))))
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
                      (let ((entry (frame-lookup-entry (car frames) 2 name)))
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
          (let ((formal-location
                 (if (location-mutable? location)
                     location
                     ;; Finalize may update a constant controlled object.
                     (make-location
                      (location-type location) #t
                      (lambda () (location-get location))
                      (lambda (v) (location-force-set! location v))))))
            (define-object! (car (car params)) formal-location (list frame))))
        (set! *call-stack* (cons (procedure-name proc) saved-stack))
        (exec-declarations (procedure-decls proc) call-env)
        (set! *return-type* (procedure-return proc))
        (let ((signal (execute-body (procedure-body proc) call-env)))
          (set! *return-type* saved-return)
          (set! *call-stack* saved-stack)
          (if (not (eq? signal 'normal))
              (ada-internal-error "invalid control signal in controlled op")))))))

(define (controlled-operation-call-eligible? operation type)
  (and (controlled-type? type)
       (or (not (eq? operation 'adjust))
           (adjustable-controlled-type? type))))

(define (controlled-tree-operation-body! operation type location env)
  (let ((value (location-get location))
        (finalizing? (eq? operation 'finalize)))
    (cond
      ((and (record-type? type) (record-value? value))
       (let* ((failed? #f)
              (run-finalize!
               (lambda (thunk)
                 (guard (e (#t (set! failed? #t)))
                   (thunk))))
              (operate-components!
               (lambda ()
                 (for-each
                  (lambda (field)
                    (let* ((name (car field))
                           (ftype (cadr field))
                           (entry (assq name (record-value-fields value))))
                      (when entry
                        (if finalizing?
                            (run-finalize!
                             (lambda ()
                               (controlled-tree-operation!
                                operation ftype (cdr entry) env)))
                            (controlled-tree-operation!
                             operation ftype (cdr entry) env)))))
                  (if finalizing?
                      (reverse (record-fields type))
                      (record-fields type))))))
         ;; Ada finalization finalizes the object before its components, with
         ;; components/array elements in reverse order. Initialization and
         ;; adjustment run component operations in declaration/index order first.
         (if finalizing?
             (begin
               (when (controlled-operation-call-eligible? operation type)
                 (run-finalize!
                  (lambda ()
                    (call-primitive-on-location! operation type location env))))
               (operate-components!)
               (when failed?
                 (raise-program-error!
                  "exception raised during controlled finalization")))
             (begin
               (operate-components!)
               (when (controlled-operation-call-eligible? operation type)
                 (call-primitive-on-location! operation type location env))))))
      ((and (array-type? type) (array-value? value))
       (let* ((elems (array-value-elems value))
              (elem-type (array-element-type type))
              (n (vector-length elems))
              (failed? #f)
              (run-finalize!
               (lambda (thunk)
                 (guard (e (#t (set! failed? #t)))
                   (thunk))))
              (operate-index!
               (lambda (i)
                 (let ((element-location
                        (make-location
                         elem-type #t
                         (lambda () (vector-ref elems i))
                         (lambda (v) (vector-set! elems i v)))))
                   (if finalizing?
                       (run-finalize!
                        (lambda ()
                          (controlled-tree-operation! operation elem-type
                                                      element-location env)))
                       (controlled-tree-operation! operation elem-type
                                                   element-location env))))))
         (if finalizing?
             (begin
               (let loop ((i (- n 1)))
                 (when (>= i 0)
                   (operate-index! i)
                   (loop (- i 1))))
               (when failed?
                 (raise-program-error!
                  "exception raised during controlled finalization")))
             (let loop ((i 0))
               (when (< i n)
                 (operate-index! i)
                 (loop (+ i 1))))))))))

(define (controlled-tree-operation! operation type location env)
  (if (eq? operation 'adjust)
      (guard (e ((ada-exception-condition? e)
                 (raise-program-error!
                  "exception raised during controlled Adjust"))
                (else (raise e)))
        (controlled-tree-operation-body! operation type location env))
      (controlled-tree-operation-body! operation type location env)))

(define (finalize-controlled-objects!)
  (let ((failed? #f))
    (for-each
     (lambda (entry)
       (guard (e (#t (set! failed? #t)))
         (let* ((type (car entry))
                (name (cadr entry))
                (env (caddr entry))
                (location (lookup-object name env)))
           (when location
             (controlled-tree-operation! 'finalize type location env)))))
     *controlled-objects*)
    (for-each
     (lambda (entry)
       (guard (e (#t (set! failed? #t)))
         (controlled-tree-operation! 'finalize (cadr entry) (car entry)
                                     (cadddr entry))))
     *controlled-allocations*)
    (set! *controlled-objects* '())
    (set! *controlled-allocations* '())
    (when failed?
      (raise-program-error! "exception raised during controlled finalization"))))

(define (finalize-controlled-allocations-in-frame! frame)
  (let ((failed? #f))
    (let ((remaining
           (let loop ((entries *controlled-allocations*) (keep '()))
             (cond
               ((null? entries) (reverse keep))
               ((eq? (caddr (car entries)) frame)
                (let* ((entry (car entries))
                       (cell (car entry))
                       (type (cadr entry))
                       (env (cadddr entry)))
                  (guard (e (#t (set! failed? #t)))
                    (controlled-tree-operation! 'finalize type cell env)))
                (loop (cdr entries) keep))
               (else (loop (cdr entries) (cons (car entries) keep)))))))
      (set! *controlled-allocations* remaining))
    (when failed?
      (raise-program-error! "exception raised during controlled finalization"))))

(define (finalize-controlled-in-frame! frame)
  (let ((failed? #f))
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
                    (guard (e (#t (set! failed? #t)))
                      (controlled-tree-operation! 'finalize type location env))))
                (loop (cdr entries) keep))
               (else (loop (cdr entries) (cons (car entries) keep)))))))
      (set! *controlled-objects* remaining))
    (guard (e (#t (set! failed? #t)))
      (finalize-controlled-allocations-in-frame! frame))
    (when failed?
      (raise-program-error! "exception raised during controlled finalization"))))

(define (find-select-alt alts tag)
  (let loop ((as alts))
    (cond ((null? as) #f)
          ((and (pair? (car as))
                (eq? (car (car as)) tag))
           (car as))
          (else (loop (cdr as))))))

(define (execute-select-stmt stmt env)
  (let* ((alts (cadr stmt))
         (call-name (and *current-task-entry*
                         (car *current-task-entry*)))
         (call-index (and *current-task-entry*
                          (cadr *current-task-entry*))))
    (let ((ready
           (let loop ((as alts))
             (cond
               ((null? as) #f)
               ((and (pair? (car as))
                     (eq? (car (car as)) 'accept-stmt))
                (let ((alt (car as)))
                  (if (or (and call-name
                               (task-accept-matches? alt env
                                                     call-name call-index))
                          (and (not call-name)
                               *current-task*
                               (pending-call-available?
                                *current-task*
                                (list-ref alt 1)
                                (list-ref alt 2) env)))
                      alt
                      (loop (cdr as)))))
               (else (loop (cdr as)))))))
      (cond
        (ready
         (let ((signal (execute-accept-stmt ready env)))
           (if (eq? signal 'normal)
               (let ((tail (and (>= (length ready) 6)
                                (list-ref ready 5))))
                 (if (and (pair? tail) (pair? (car tail)))
                     (execute-statements tail env)
                     'normal))
               signal)))
        (else
         (let ((else-alt (find-select-alt alts 'else-alt))
               (delay-alt (find-select-alt alts 'delay-alt))
               (terminate? (and (find-select-alt alts 'terminate-alt) #t)))
           (cond
             (else-alt
              (execute-statements (cadr else-alt) env))
             (delay-alt
              (let ((tail (if (>= (length delay-alt) 3)
                              (caddr delay-alt)
                              '())))
                (if (and (pair? tail) (pair? (car tail)))
                    (execute-statements tail env)
                    'normal)))
             ((or terminate? call-name (null? alts))
              (if *current-task*
                  (begin
                    (set-task-wait! *current-task* '(select))
                    (yield-current-task! #t)
                    (execute-select-stmt stmt env))
                  'normal))
             (else 'normal))))))))

(define (task-entry-call-info base-expr args env)
  (guard (e (#t #f))
  (cond
    ((and (pair? base-expr) (eq? (car base-expr) 'select))
     (and (not (package-qualified-select? base-expr))
          (let ((task (task-value-from-value
                       (eval-expr (cadr base-expr) env))))
            (and task (list task (caddr base-expr) #f args)))))
    ((and (pair? base-expr) (eq? (car base-expr) 'apply)
          (pair? (cadr base-expr))
          (eq? (car (cadr base-expr)) 'select)
          (not (package-qualified-select? (cadr base-expr))))
     (let* ((inner (cadr base-expr))
            (task (task-value-from-value (eval-expr (cadr inner) env)))
            (index-values (eval-positional-values (caddr base-expr) env)))
       (and task
            (list task (caddr inner) (and (pair? index-values)
                                          (car index-values))
                  args))))
    (else #f))))

(define (operator-call-symbol? value)
  (and (symbol? value)
       (memq value '(+ - * / ** & mod rem = /= < <= > >=
                      and or xor not abs))))

(define (operator-call-arg-expressions args arity)
  (let ((slots (make-vector arity #f))
        (positional 0)
        (named-position 0))
    (for-each
     (lambda (assoc)
       (case (car assoc)
         ((pos)
          (when (< positional arity)
            (vector-set! slots positional (cadr assoc)))
          (set! positional (+ positional 1)))
         ((named)
          (let* ((name (cadr assoc))
                 (expr (caddr assoc))
                 (index (cond ((eq? name 'left) 0)
                              ((eq? name 'right)
                               (if (= arity 2) 1 0))
                              ((< named-position arity) named-position)
                              (else #f))))
            (when index
              (vector-set! slots index expr))
            (set! named-position (+ named-position 1))))
         (else (ada-internal-error "unsupported operator argument"))))
     args)
    (let loop ((i 0) (acc '()))
      (if (>= i arity)
          (reverse acc)
          (loop (+ i 1)
                (cons (or (vector-ref slots i)
                          (ada-internal-error "missing operator argument"))
                      acc))))))

(define (standard-operator-symbol base-expr)
  (and (pair? base-expr)
       (eq? (car base-expr) 'select)
       (let ((prefix (cadr base-expr)))
         (and (pair? prefix)
              (eq? (car prefix) 'name)
              (eq? (cadr prefix) 'standard)
              (operator-call-symbol? (caddr base-expr))
              (caddr base-expr)))))

(define (eval-standard-operator op args env)
  (let* ((exprs (operator-call-arg-expressions args (length args))))
    (case (length exprs)
      ((1)
       (let ((value (eval-expr (car exprs) env)))
         (eval-unary op value)))
      ((2)
       (let* ((operands (binary-operands (car exprs) (cadr exprs) env))
              (left (car operands))
              (right (cadr operands)))
         (case op
           ((=) (if (predefined-equality? left right env) #t #f))
           ((/=) (if (predefined-equality? left right env) #f #t))
           ((<) (compare-values left right <))
           ((<=) (compare-values left right <=))
           ((>) (compare-values left right >))
           ((>=) (compare-values left right >=))
           ((+) (arith-add left right))
           ((-) (if (and (character-set-value? left)
                         (character-set-value? right))
                    (character-set-binary 'difference left right)
                    (arith-sub left right)))
           ((*) (arith-mul left right))
           ((/) (arith-div left right))
           ((**) (arith-pow left right))
           ((mod) (arith-mod left right))
           ((rem) (arith-rem left right))
           ((&) (concat-values left right))
           ((and)
            (cond ((and (boolean-value? left) (boolean-value? right))
                   (and left right))
                  ((and (boolean-array? left) (boolean-array? right))
                   (boolean-array-map left right (lambda (a b) (and a b))))
                  (else (ada-internal-error "standard and operands"))))
           ((or)
            (cond ((and (boolean-value? left) (boolean-value? right))
                   (or left right))
                  ((and (boolean-array? left) (boolean-array? right))
                   (boolean-array-map left right (lambda (a b) (or a b))))
                  (else (ada-internal-error "standard or operands"))))
           ((xor)
            (cond ((and (boolean-value? left) (boolean-value? right))
                   (if (eq? left right) #f #t))
                  ((and (boolean-array? left) (boolean-array? right))
                   (boolean-array-map left right
                                      (lambda (a b) (if (eq? a b) #f #t))))
                  (else (ada-internal-error "standard xor operands"))))
           (else (ada-internal-error "unsupported standard operator")))))
      (else (ada-internal-error "unsupported standard operator arity")))))

(define (eval-operator-apply op args env expected)
  (let* ((all-named-or-pos
          (not (any (lambda (a) (not (memq (car a) '(pos named)))) args)))
         (arity (length args)))
    (if (not all-named-or-pos)
        (ada-internal-error "invalid operator call")
        (let ((exprs (operator-call-arg-expressions args arity)))
          (case arity
            ((1) (eval-operator-call op exprs env expected))
            ((2) (eval-binary op (car exprs) (cadr exprs) env expected))
            (else (ada-internal-error "unsupported operator arity")))))))

(define (result-index-range-expr? expr)
  (and (pair? expr)
       (memq (car expr) '(range typed-range))))

(define (index-value-compatible-with-type? value type)
  (cond
    ((not (pair? type)) #t)
    ((enum-type? type)
     (and (enum-value? value)
          (eq? (enum-base-name (enum-value-type value))
               (enum-base-name type))))
    ((scalar-type? type)
     (case (scalar-base type)
       ((integer) (exact-integer-value? value))
       ((float) (or (flonum-value? value) (exact-rational? value)))
       ((character) (char? value))
       ((boolean) (boolean-value? value))
       (else #t)))
    (else #t)))

(define (index-expr-type-compatible? expr index-type env)
  (let ((value (maybe-eval-for-overload expr env)))
    (if (and (pair? value) (eq? (car value) 'unknown))
        (let ((inferred (guard (e (#t #f))
                          (infer-expression-type expr env))))
          (or (not inferred)
              (not (pair? index-type))
              (eq? (type-name inferred) (type-name index-type))
              (and (scalar-type? inferred) (scalar-type? index-type)
                   (eq? (scalar-base inferred) (scalar-base index-type)))
              (and (enum-type? inferred) (enum-type? index-type)
                   (eq? (enum-base-name inferred)
                        (enum-base-name index-type)))))
        (index-value-compatible-with-type? value index-type))))

(define (index-type-match-score expr index-type env)
  (if (not index-expr-type-compatible? expr index-type env)
      #f
      (let ((value (maybe-eval-for-overload expr env)))
        (cond
          ((and (pair? value) (eq? (car value) 'unknown)) 50)
          ((and (scalar-type? index-type)
                (exact-integer-value? value)
                (eq? (scalar-base index-type) 'integer)) 100)
          ((and (enum-type? index-type) (enum-value? value)) 100)
          ((and (scalar-type? index-type) (char? value)
                (eq? (scalar-base index-type) 'character)) 100)
          (else 50)))))

(define (overload-result-type-compatible? expected actual)
  (or (not (pair? expected))
      (not (pair? actual))
      (eq? (type-name expected) (type-name actual))
      (and (scalar-type? expected) (scalar-type? actual)
           (eq? (scalar-base expected) (scalar-base actual)))
      (and (enum-type? expected) (enum-type? actual)
           (eq? (enum-base-name expected) (enum-base-name actual)))
      (and (array-type? expected) (array-type? actual)
           (= (array-type-rank expected) (array-type-rank actual))
           (overload-result-type-compatible?
            (array-element-type expected)
            (array-element-type actual)))))

(define (result-index-score proc args expected env)
  (if (not (procedure-value? proc))
      #f
      (let ((ret (procedure-return proc))
            (params (procedure-params proc))
            (effective-expected (or expected *expected-indexed-element-type*)))
        (and (null? params)
         (pair? ret)
         (array-type? ret)
         (pair? args)
         (let* ((dims (array-type-dims ret))
                (rank (length dims))
                (range-args
                 (let loop ((as args) (acc '()))
                   (cond ((null? as) (reverse acc))
                         ((and (eq? (car (car as)) 'pos)
                               (result-index-range-expr?
                                (cadr (car as))))
                          (loop (cdr as) (cons (cadr (car as)) acc)))
                         (else (loop (cdr as) acc))))))
           (cond
             ((not (all-pos? args)) #f)
             ((and (pair? range-args)
                   (not (and (= (length args) 1)
                             (= rank 1))))
              #f)
             ((and (null? range-args) (not (= (length args) rank)))
              #f)
             ((and (pair? range-args)
                   (not (result-plan-range-compatible?
                         (car range-args)
                         (car dims) env)))
              #f)
             (else
              (let* ((component-type
                      (if (pair? range-args)
                          (if (and (pair? effective-expected)
                                   (not (array-type? effective-expected)))
                              (array-element-type ret)
                              ret)
                          (array-element-type ret)))
                     (expected-ok?
                      (overload-result-type-compatible?
                       effective-expected component-type)))
                (and expected-ok?
                     (if (pair? range-args)
                         (+ 200 (result-range-score
                                 (car range-args) (car dims) env))
                         (let loop ((as args) (ds dims) (score 0))
                           (if (or (null? as) (null? ds))
                               (if (and (null? as) (null? ds))
                                   (+ 100 score)
                                   #f)
                               (let* ((expr (cadr (car as)))
                                      (dim (car ds))
                                      (index-name (car dim))
                                      (index-type
                                       (and (symbol? index-name)
                                            (lookup-type index-name env)))
                                      (s (if index-type
                                             (index-type-match-score
                                              expr index-type env)
                                             50)))
                                 (if s
                                     (loop (cdr as) (cdr ds) (+ score s))
                                     #f))))))))))))))

(define (matching-procedure-overloads procs args)
  (let loop ((ps procs) (acc '()))
    (cond ((null? ps) (reverse acc))
          ((and (procedure-value? (car ps))
                (procedure-call-arity-matches? (car ps) args))
           (loop (cdr ps) (cons (car ps) acc)))
          (else (loop (cdr ps) acc)))))

(define (all-pos? args)
  (let loop ((as args))
    (cond ((null? as) #t)
          ((eq? (car (car as)) 'pos) (loop (cdr as)))
          (else #f))))

(define (result-plan-range-compatible? expr dim env)
  (let* ((index-name (car dim))
         (index-type (and (symbol? index-name)
                          (lookup-type index-name env)))
         (bounds (if (and (pair? expr) (memq (car expr) '(range typed-range)))
                     (if (eq? (car expr) 'typed-range)
                         (list (caddr expr) (cadddr expr))
                         (list (cadr expr) (caddr expr)))
                     '())))
    (or (not index-type)
        (and (pair? bounds)
             (index-expr-type-compatible? (car bounds) index-type env)
             (index-expr-type-compatible? (cadr bounds) index-type env)))))

(define (result-range-score expr dim env)
  (let ((index-name (car dim))
        (bounds (if (eq? (car expr) 'typed-range)
                    (list (caddr expr) (cadddr expr))
                    (list (cadr expr) (caddr expr)))))
    (let ((index-type (and (symbol? index-name)
                           (lookup-type index-name env))))
      (if index-type
          (let ((a (index-type-match-score (car bounds) index-type env))
                (b (index-type-match-score (cadr bounds) index-type env)))
            (if (and a b) (+ a b) 0))
          0))))

(define (select-result-index-overload procs args expected env)
  (let loop ((ps procs) (best #f) (best-score -1))
    (cond
      ((null? ps) best)
      (else
       (let ((score (result-index-score (car ps) args expected env)))
         (if (and score (>= score best-score))
             (loop (cdr ps) (car ps) score)
             (loop (cdr ps) best best-score)))))))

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
              ((container-vector-value? value)
               (let ((values (eval-positional-values args env)))
                 (if (not (= (length values) 1))
                     (ada-internal-error "vector indexing needs one index")
                     (container-vector-index-value value (car values)))))
              ((access-value? value)
               (call-object (dereference-access value)))
              ((vector? value) (eval-procedure-call value args env))
              (else
               (ada-internal-error "value is not callable"))))))
    (let* ((location (and full (lookup-object full env)))
           (full-proc (and full (lookup-proc full env)))
           (full-type (and full (not location) (not full-proc)
                           (lookup-type full env)))
           (operator (and full (not location) (not full-proc) (not full-type)
                          (dotted-operator-suffix full))))
      (cond
        ((standard-operator-symbol base-expr)
         (eval-standard-operator (standard-operator-symbol base-expr)
                                 args env))
        ((and (pair? base-expr) (eq? (car base-expr) 'name)
              (operator-call-symbol? (cadr base-expr))
              (pair? args)
              (not (any (lambda (a) (not (memq (car a) '(pos named)))) args)))
         (eval-operator-apply (cadr base-expr) args env
                              *expected-apply-type*))
        ((and location
              (or (not full-proc)
                  (let ((value (location-get location)))
                    (or (array-value? value)
                        (string? value)
                        (container-vector-value? value)))))
         (call-object (location-get location)))
        ((and full-proc (pair? args))
         (let* ((selected
                 (select-overload-for-expected
                  full-proc *expected-apply-type*))
                (indexed-result
                 (and (overload-set? full-proc)
                      (null? (matching-procedure-overloads
                              (overload-set-procs full-proc) args))
                      (select-result-index-overload
                       (overload-set-procs full-proc)
                       args *expected-apply-type* env))))
           (cond
             ((and (procedure-value? selected)
                   (null? (procedure-params selected)))
              (call-object
               (eval-procedure-call selected '() env)))
             (indexed-result
              (call-object
               (eval-procedure-call indexed-result '() env)))
             (else
              (eval-procedure-call selected args env)))))
        (full-proc
         (eval-procedure-call
          (select-overload-for-expected full-proc *expected-apply-type*)
          args env))
        (full-type
         (eval-conversion full-type args env))
        ((and operator
              (not (any (lambda (a) (not (memq (car a) '(pos named)))) args)))
         (let* ((op operator)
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
                 (let ((proc (lookup-proc name env)))
                   (if (and (procedure-value? proc)
                            (null? (procedure-params proc))
                            (pair? args))
                       (call-object
                        (eval-procedure-call proc '() env))
                       (eval-procedure-call proc args env))))
                ((lookup-type name env)
                 (eval-conversion (lookup-type name env) args env))
                ((memq name '(+ - * / ** & mod rem = /= < <= > >=
                              and or xor not abs))
                 (let ((exprs
                        (map (lambda (a)
                               (if (eq? (car a) 'named)
                                   (caddr a)
                                   (cadr a)))
                             args)))
                   (case (length exprs)
                     ((1) (eval-unary name (eval-expr (car exprs) env)))
                     ((2) (eval-binary name (car exprs) (cadr exprs) env))
                     (else
                      (ada-internal-error "unsupported operator arity")))))
                (else
                 (call-object (eval-name name env))))))
           ((and (pair? base-expr) (eq? (car base-expr) 'select))
            (let* ((prefix-expr (cadr base-expr))
                   (base-object (eval-expr prefix-expr env))
                   (prefixed
                    (and (not (task-value? base-object))
                         (not (prefixed-suffix-field?
                               base-object (caddr base-expr)))
                         (prefixed-view-call
                          prefix-expr base-object (caddr base-expr)
                          args env))))
              (cond
                ((task-value? base-object)
                 (call-task-entry base-object (caddr base-expr) args env))
                (prefixed (cdr prefixed))
                (else
              (let ((base (eval-expr base-expr env)))
              (cond
                ((array-value? base) (eval-index base args env))
                ((string? base) (eval-string-index base args env))
                ((access-value? base) (call-object base))
                ((record-value? base)
                 (ada-internal-error "record indexing is not supported"))
                ((or (vector? base) (builtin? base))
                 (eval-procedure-call base args env))
                (else (ada-internal-error "value is not callable"))))))))
           (else
            (let ((value
                   (if (and (pair? base-expr)
                            (eq? (car base-expr) 'apply)
                            *expected-apply-type*)
                       (let ((saved *expected-indexed-element-type*))
                         (set! *expected-indexed-element-type*
                               *expected-apply-type*)
                         (guard (e (#t
                                    (set! *expected-indexed-element-type*
                                          saved)
                                    (raise e)))
                           (let ((v (eval-expr base-expr env)))
                             (set! *expected-indexed-element-type* saved)
                             v)))
                       (eval-expr base-expr env))))
              (call-object value))))))))))))

(define (eval-positional-values args env)
  (map (lambda (assoc)
         (case (car assoc)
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
              ((< high low)
               (let ((result ""))
                 (register-string-lower-bound! result low)
                 (register-string-upper-bound! result high)
                 result))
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

(define (bound-in-index-subtype? value index-type)
  (cond
    ((scalar-type? index-type)
     (let ((low (scalar-low index-type))
           (high (scalar-high index-type)))
       (and (or (not low)
                (>= (comparison-value value) (comparison-value low)))
            (or (not high)
                (<= (comparison-value value) (comparison-value high))))))
    ((enum-type? index-type)
     (and (enum-value? value)
          (>= (enum-value-index value) (enum-low index-type))
          (<= (enum-value-index value) (enum-high index-type))))
    (else #t)))

(define (array-conversion-dims target-dims source-dims env strict)
  (if (not (= (length target-dims) (length source-dims)))
      (raise-constraint! "array conversion rank mismatch"))
  (let loop ((ts target-dims) (ss source-dims) (acc '()))
    (if (null? ts)
        (reverse acc)
        (let* ((td (car ts))
               (sd (car ss))
               (name (car td))
               (tlow (cadr td))
               (thigh (caddr td))
               (slow (cadr sd))
               (shigh (caddr sd)))
          (cond
            ((and tlow thigh)
             (if strict
                 (if (or (not (= (comparison-value slow)
                                 (comparison-value tlow)))
                         (not (= (comparison-value shigh)
                                 (comparison-value thigh))))
                     (raise-constraint! "array bounds do not match subtype")
                     (loop (cdr ts) (cdr ss)
                           (cons (list name tlow thigh) acc)))
                 (if (not (= (dim-count td) (dim-count sd)))
                     (raise-constraint!
                      "array conversion dimension length mismatch")
                     (loop (cdr ts) (cdr ss)
                           (cons (list name tlow thigh) acc)))))
            (else
             (let ((index-type (and (symbol? name)
                                    (lookup-type name env))))
               (when (and index-type
                          (not (dim-null-range? slow shigh))
                          (not (and (bound-in-index-subtype? slow index-type)
                                    (bound-in-index-subtype? shigh index-type))))
                 (raise-constraint!
                  "array conversion bound outside index subtype")))
             (if strict
                 (loop (cdr ts) (cdr ss)
                       (cons (list name tlow thigh) acc))
                 (loop (cdr ts) (cdr ss)
                       (cons (list name slow shigh) acc)))))))))

(define (access-conversion-ok? designated-type value env)
  (if (or (not designated-type) (null-access? value))
      #t
      (let ((designated-value (location-get (access-value-cell value))))
        (or (procedure-value? designated-value)
            (designated-subtype-accepts? designated-type designated-value)))))

(define (convert-value type value env strict)
      (cond
        ((and (scalar-type? type) (eq? (scalar-base type) 'integer))
         (cond ((exact-integer-value? value)
                (require-type type value "conversion"))
               ((or (flonum-value? value) (exact-rational? value))
                (let ((low (scalar-low type))
                      (high (scalar-high type)))
                  (when (or (and low (> 0 (numeric-compare value low)))
                            (and high (< 0 (numeric-compare value high))))
                    (raise-constraint! "integer conversion out of range"))
                  (let ((fv (asan-flonum value)))
                    (when (or (> fv 1.0e18) (< fv -1.0e18))
                      (raise-constraint! "integer conversion out of range"))
                    (let ((rounded
                           (if (>= fv 0.0)
                               (exact (floor (+ fv 0.5)))
                               (exact (ceiling (- fv 0.5))))))
                      (require-type type rounded "conversion")))))
               (else (ada-internal-error "cannot convert to integer"))))
        ((and (scalar-type? type) (eq? (scalar-base type) 'float))
         (cond
           ((not (numeric-real? value))
            (ada-internal-error "cannot convert to float"))
           (else (require-type type (asan-flonum value) "conversion"))))
        ((and (scalar-type? type) (eq? (scalar-base type) 'character))
         (if (char? value)
             (require-type type value "conversion")
             (ada-internal-error "cannot convert to character")))
        ((and (scalar-type? type) (eq? (scalar-base type) 'boolean))
         (require-type type value "conversion"))
        ((enum-type? type)
         (let ((result
                (cond ((enum-value? value)
                       (let ((index (enum-value-index value)))
                         (if (or (< index (enum-low type))
                                 (> index (enum-high type)))
                             (raise-constraint!
                              "enumeration value outside target subtype")
                             (make-enum-value type index))))
                      ((char? value)
                       (let ((converted (enum-char-value type value)))
                         (if (or (< (enum-value-index converted)
                                    (enum-low type))
                                 (> (enum-value-index converted)
                                    (enum-high type)))
                             (raise-constraint!
                              "enumeration value outside target subtype")
                             converted)))
                      (else
                       (ada-internal-error
                        "cannot convert to enumeration type")))))
           (check-runtime-predicates! type result "conversion")
           result))
        ((class-wide-type? type)
         (let ((base (class-wide-base type)))
           (cond
             ((record-value? value)
              (let ((tag (record-value-tag value)))
                (if (record-is-covered? tag (type-name base))
                    (if (and (pair? tag) (record-type? tag))
                        (let ((result
                               (make-record-value-with-constrained
                                tag (record-value-fields value)
                                (record-value-constrained? value))))
                          (record-value-set-tag! result tag)
                          result)
                        value)
                    (raise-constraint!
                     "class-wide conversion tag not covered by target type"))))
             ((task-value? value)
              (if (record-is-covered? (task-value-type value)
                                      (type-name base))
                  value
                  (raise-constraint!
                   "class-wide conversion tag not covered by target type")))
             (else
              (if (type-accepts? type value)
                  value
                  (raise-constraint!
                   "class-wide conversion value mismatch"))))))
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
               (when (and (assq (type-name type) *tagged-type-parents*)
                          (not (record-descendant-of?
                                (record-value-tag value)
                                (type-name type))))
                 (raise-constraint!
                  "tagged conversion tag not covered by target type"))
               (if (not (type-accepts? type result))
                   (raise-constraint!
                    "record conversion constraint mismatch")
                   (begin
                     (check-runtime-predicates! type result "conversion")
                     result)))))
        ((access-type? type)
         (if (not (access-value? value))
             (ada-internal-error "cannot convert to access type")
             (let ((operand-level (access-value-level value))
                   (target-level (access-type-accessibility-level type)))
               (when (and operand-level target-level
                          (> operand-level target-level))
                 (raise-program-error! "accessibility check failed"))
               (if (null-access? value)
                   (make-access-value type #f)
                   (if (not (access-conversion-ok?
                             (access-type-designated type) value env))
                       (raise-constraint!
                        "access conversion constraint mismatch")
                       (let ((result
                              (make-access-value type (access-value-cell value)
                                                 operand-level)))
                         (check-runtime-predicates! type result "conversion")
                         result))))))
        ((array-type? type)
         (if (not (array-value? value))
             (ada-internal-error "cannot convert to array type")
             (let ((dims (array-conversion-dims
                          (array-type-dims type)
                          (array-value-dims value)
                          env strict)))
               (let ((result
                      (make-array-value-dims type dims
                                             (array-value-elems value))))
                 (check-runtime-predicates! type result "conversion")
                 result))))
        ((string-type? type)
         (cond
           ((string? value)
            (let ((low (string-low type))
                  (high (string-high type)))
              (if (and low high
                       (not (= (string-length value)
                               (max 0 (+ (- high low) 1)))))
                  (raise-constraint! "string conversion length mismatch")
                  (let ((result (string-copy value)))
                    (register-string-lower-bound!
                     result (or low (string-lower-bound value)))
                    (check-runtime-predicates! type result "conversion")
                    result))))
           ((char? value)
            (let ((result (string value)))
              (register-string-lower-bound! result 1)
              (check-runtime-predicates! type result "conversion")
              result))
           (else (ada-internal-error "cannot convert to string type"))))
        ((task-type? type)
         (if (not (task-value? value))
             (ada-internal-error "cannot convert to task type")
             (let ((result (make-task-value type)))
               (task-value-set-resume! result (task-value-resume value))
               (task-value-set-done! result (task-value-done? value))
               (task-value-set-frame! result (task-value-frame value))
               (task-value-set-waiting! result (task-value-waiting? value))
               result)))
        (else (ada-internal-error "unsupported type conversion")))
)

(define (eval-conversion type args env . strict-arg)
  (let ((strict (and (pair? strict-arg) (car strict-arg))))
    (let ((values (eval-positional-values args env)))
      (if (not (= (length values) 1))
          (ada-internal-error "type conversion takes one argument"))
      (convert-value type (car values) env strict))))

(define (eval-args-values args env)
  (map (lambda (assoc)
         (cond
           ((eq? (car assoc) 'pos) (eval-expr (cadr assoc) env))
           ((eq? (car assoc) 'named) (eval-expr (caddr assoc) env))
           (else (ada-internal-error (string-append "invalid argument association " (display-to-string assoc))))))
       args))

(define (procedure-call-arity-matches? proc args)
  (let* ((params (procedure-params proc))
         (n (length params))
         (slots (make-vector n #f))
         (positional 0)
         (ok #t))
    (for-each
     (lambda (assoc)
       (when ok
         (case (car assoc)
           ((named)
            (let loop ((ps params) (i 0))
              (cond ((null? ps) (set! ok #f))
                    ((eq? (caar ps) (cadr assoc))
                     (vector-set! slots i #t))
                    (else (loop (cdr ps) (+ i 1))))))
           ((pos)
            (if (>= positional n)
                (set! ok #f)
                (begin
                  (vector-set! slots positional #t)
                  (set! positional (+ positional 1)))))
           (else (set! ok #f)))))
     args)
    (and ok
         (let loop ((ps params) (i 0))
           (or (null? ps)
               (and (or (vector-ref slots i)
                        (cadddr (car ps)))
                    (loop (cdr ps) (+ i 1))))))))

(define (matching-overloads proc args)
  (let loop ((ps (overload-set-procs proc)) (acc '()))
    (cond ((null? ps) (reverse acc))
          ((procedure-call-arity-matches? (car ps) args)
           (loop (cdr ps) (cons (car ps) acc)))
          (else (loop (cdr ps) acc)))))

(define (maybe-eval-for-overload expr env)
  (guard (e (#t (list 'unknown)))
    (eval-expr expr env)))

(define (conditional-expression? expr)
  (and (pair? expr) (memq (car expr) '(if-expr case-expr))))

(define (overload-types-compatible? actual expected)
  (and (pair? actual) (pair? expected)
       (or (eq? (type-name actual) (type-name expected))
           (and (scalar-type? actual) (scalar-type? expected)
                (eq? (scalar-base actual) (scalar-base expected)))
           (and (enum-type? actual) (enum-type? expected)
                (eq? (enum-base-name actual) (enum-base-name expected))))))

(define (enum-literal-in-type? name type)
  (and (enum-type? type)
       (let loop ((lits (enum-literals type)))
         (cond ((null? lits) #f)
               ((and (symbol? (car lits)) (eq? (car lits) name)) #t)
               (else (loop (cdr lits)))))))

(define (expression-compatible-with-type? expr type env)
  (cond
    ((not (pair? expr))
     (and type (type-accepts? type expr)))
    ((eq? (car expr) 'name)
     (let ((name (cadr expr))
           (loc (lookup-object (cadr expr) env)))
       (cond
         ((enum-type? type)
          (or (enum-literal-in-type? name type)
              (and loc (overload-types-compatible?
                        (location-type loc) type))))
         (loc
          (overload-types-compatible? (location-type loc) type))
         (else
          (let ((inferred (guard (e (#t #f))
                            (infer-expression-type expr env))))
            (and inferred
                 (overload-types-compatible? inferred type)))))))
    ((eq? (car expr) 'if-expr)
     (and (expression-compatible-with-type? (caddr expr) type env)
          (expression-compatible-with-type? (cadddr expr) type env)))
    ((eq? (car expr) 'case-expr)
     (let ((alts (caddr expr)))
       (and (pair? alts)
            (let loop ((rest alts))
              (cond ((null? rest) #t)
                    ((expression-compatible-with-type?
                      (cadr (car rest)) type env)
                     (loop (cdr rest)))
                    (else #f))))))
    ((eq? (car expr) 'qualified)
     (let ((inferred (guard (e (#t #f))
                       (infer-expression-type expr env))))
       (and inferred (overload-types-compatible? inferred type))))
    (else
     (let ((inferred (guard (e (#t #f))
                       (infer-expression-type expr env))))
       (or (and inferred
                (overload-types-compatible? inferred type))
           (and (scalar-type? type)
                (eq? (scalar-base type) 'integer)
                (eq? (car expr) 'int)))))))

(define (conditional-expression-compatible-with-type? expr type env)
  (and (conditional-expression? expr)
       (expression-compatible-with-type? expr type env)))

(define (overload-type-match? proc arg-asts env)
  (let loop ((ps (procedure-params proc)) (as arg-asts))
    (cond ((null? as) #t)
          ((null? ps) #f)
          ((not (eq? (caar as) 'pos)) #t)
          (else
           (let ((arg-expr (car (cdar as)))
                 (param-type (caddr (car ps))))
             (if (conditional-expression? arg-expr)
                 (and (conditional-expression-compatible-with-type?
                       arg-expr param-type env)
                      (loop (cdr ps) (cdr as)))
                 (let ((value (maybe-eval-for-overload arg-expr env)))
                   (if (and (pair? value) (eq? (car value) 'unknown))
                       (loop (cdr ps) (cdr as))
                       (and (type-accepts? param-type value)
                            (loop (cdr ps) (cdr as)))))))))))

(define (tagged-distance type base-name)
  (let loop ((name (type-name type)) (distance 0) (seen '()))
    (cond ((eq? name base-name) distance)
          ((memq name seen) #f)
          ((tagged-type-parent name)
           (loop (tagged-type-parent name) (+ distance 1)
                 (cons name seen)))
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
    ((and (scalar-type? param)
          (eq? (scalar-base param) 'integer)
          (exact-integer-value? value)) 12)
    ((and (scalar-type? param)
          (eq? (scalar-base param) 'float)
          (or (flonum-value? value) (exact-rational? value))) 12)
    ((and (scalar-type? param) (numeric-real? value)) 4)
    ((and (string-type? param) (string? value)) 5)
    ((and (string-type? param) (char? value)) 1)
    ((and (array-type? param) (array-value? value)) 4)
    (else 0)))

(define (overload-static-type-bonus param expr env)
  (let ((type (guard (e (#t #f))
                (infer-expression-type expr env))))
    (if (and type param
             (not (class-wide-type? type))
             (not (class-wide-type? (caddr param))))
        (let ((expected (type-name (caddr param)))
              (actual (type-name type)))
          (cond
            ((eq? expected actual) 100)
            ((type-name-compatible? expected actual) 50)
            (else 0)))
        0)))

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
               (let ((expr (caddr (car as)))
                     (value
                      (maybe-eval-for-overload (caddr (car as)) env)))
                 (if (and (pair? value) (eq? (car value) 'unknown))
                     (loop (cdr as) pos
                           (+ score
                              (if (derived-procedure? proc) 0
                                  (overload-static-type-bonus
                                   entry expr env))))
                     (loop (cdr as) pos
                           (+ score
                              (if (derived-procedure? proc) 0
                                  (overload-static-type-bonus
                                   entry expr env))
                              (overload-argument-score
                               (caddr entry) value)))))
               (loop (cdr as) pos (- score 1000)))))
        ((eq? (caar as) 'pos)
         (let ((param (if (< pos (length params))
                          (list-ref params pos)
                          #f))
               (expr (car (cdar as))))
           (if (and param (conditional-expression? expr))
               (loop (cdr as) (+ pos 1)
                     (+ score
                        (if (conditional-expression-compatible-with-type?
                             expr (caddr param) env)
                            300
                            0)))
               (let ((value (maybe-eval-for-overload expr env)))
                 (loop (cdr as) (+ pos 1)
                       (if (or (not param)
                               (and (pair? value)
                                    (eq? (car value) 'unknown)))
                           (if param
                               (+ score
                                  (overload-static-type-bonus param expr env))
                               score)
                           (+ score
                              (overload-static-type-bonus param expr env)
                              (overload-argument-score
                               (caddr param) value))))))))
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
       (let* ((tagged-dispatch?
               (any (lambda (p)
                      (any (lambda (param)
                             (let ((pt (caddr param)))
                               (or (record-type? pt)
                                   (class-wide-type? pt))))
                           (procedure-params p)))
                    complete))
              (explicit
               (let loop ((ps complete) (acc '()))
                 (cond ((null? ps) (reverse acc))
                       ((derived-procedure? (car ps))
                        (loop (cdr ps) acc))
                       (else (loop (cdr ps) (cons (car ps) acc))))))
              (candidates
               (if (or tagged-dispatch? (null? explicit))
                   complete
                   explicit))
              (scored (map (lambda (p)
                             (cons (overload-score p args env) p))
                           candidates))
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
       (not (operator-call-symbol? name))
       (not (let ((suffix (symbol-last-suffix name)))
              (and suffix (operator-call-symbol? suffix))))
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
       (let ((entry (frame-lookup-entry (car frames) 2 name)))
         (if entry
             (let ((value (cdr entry)))
               (loop (cdr frames)
                     (let add ((xs (if (overload-set? value)
                                       (overload-set-procs value)
                                       (list value)))
                               (acc acc))
                       (if (null? xs)
                           acc
                           (add (cdr xs) (cons (car xs) acc))))))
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

(define (find-builtin-with-prefix procs prefix)
  (let loop ((ps procs))
    (cond ((null? ps) #f)
          ((and (builtin? (car ps))
                (string-prefix? prefix (builtin-name (car ps))))
           (car ps))
          (else (loop (cdr ps))))))

(define (find-text-io-base-builtin procs)
  (let loop ((ps procs))
    (cond ((null? ps) #f)
          ((and (builtin? (car ps))
                (string-prefix? "ada.text_io." (builtin-name (car ps)))
                (not (string-prefix? "ada.text_io.unbounded_io."
                                     (builtin-name (car ps))))
                (not (string-prefix? "ada.text_io.bounded_io."
                                     (builtin-name (car ps)))))
           (car ps))
          (else (loop (cdr ps))))))

(define (find-bounded-io-get-line procs max)
  (let loop ((ps procs))
    (cond ((null? ps) #f)
          ((and (builtin? (car ps))
                (string=? (builtin-name (car ps))
                          "ada.text_io.bounded_io.get_line")
                (equal? (list-ref (builtin-data (car ps)) 2) max))
           (car ps))
          (else (loop (cdr ps))))))

(define (choose-builtin-overload procs args env)
  (let* ((first-ast (and (pair? args) (assoc-value-expr (car args))))
         (first (and first-ast (maybe-eval-for-overload first-ast env)))
         (arg-types
          (map (lambda (assoc)
                 (let ((expr (assoc-value-expr assoc)))
                   (and expr
                        (let ((type (guard (e (#t #f))
                                      (infer-expression-type expr env))))
                          (and (pair? type) type)))))
               args))
         (base-names (map (lambda (type) (and type (type-name type)))
                          arg-types))
         (expected-name (and (pair? *expected-apply-type*)
                             (type-name *expected-apply-type*)))
         (has-unbounded?
          (or (memq 'unbounded_string base-names)
              (eq? expected-name 'unbounded_string)))
         (has-bounded?
          (or (memq 'bounded_string base-names)
              (eq? expected-name 'bounded_string)))
         (bounded-max-value
          (let loop ((types arg-types))
            (cond ((null? types)
                   (and (eq? expected-name 'bounded_string)
                        (caddr *expected-apply-type*)))
                  ((and (pair? (car types))
                        (eq? (type-name (car types)) 'bounded_string))
                   (caddr (car types)))
                  (else (loop (cdr types)))))))
    (let* ((filtered-procs
            (if (or has-unbounded? has-bounded?)
                procs
                (let ((filtered
                       (let loop ((ps procs) (acc '()))
                         (cond
                           ((null? ps) (reverse acc))
                           ((and (builtin? (car ps))
                                 (or (string-prefix?
                                      "ada.text_io.unbounded_io."
                                      (builtin-name (car ps)))
                                     (string-prefix?
                                      "ada.text_io.bounded_io."
                                      (builtin-name (car ps)))))
                            (loop (cdr ps) acc))
                           (else (loop (cdr ps) (cons (car ps) acc)))))))
                  (if (null? filtered) procs filtered))))
           (procs filtered-procs))
    (cond
      ((and has-unbounded?
            (find-builtin-with-prefix procs "ada.text_io.unbounded_io."))
       (find-builtin-with-prefix procs "ada.text_io.unbounded_io."))
      ((and has-bounded?
            (find-builtin-with-prefix procs "ada.text_io.bounded_io."))
       (or (find-bounded-io-get-line procs bounded-max-value)
           (find-builtin-with-prefix procs "ada.text_io.bounded_io.")))
      ((and (memq 'unbounded_string base-names)
            (find-builtin-with-prefix procs "ada.strings.unbounded."))
       (find-builtin-with-prefix procs "ada.strings.unbounded."))
      ((and (or (memq 'ada.text_io.file_type base-names)
                (memq 'file_type base-names)
                (text-file? first))
            (find-text-io-base-builtin procs))
       (find-text-io-base-builtin procs))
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
      (else (car procs))))))

(define (eval-named-builtin-entries args env)
  (let loop ((as args) (position 0) (entries '()) (types '()))
    (if (null? as)
        (values (reverse entries) (reverse types))
        (let* ((assoc (car as))
               (named? (eq? (car assoc) 'named))
               (key (if named? (cadr assoc) position))
               (expr (if named? (caddr assoc) (cadr assoc)))
               (value (eval-expr expr env))
               (type (guard (e (#t #f)) (infer-expression-type expr env))))
          (loop (cdr as)
                (if named? position (+ position 1))
                (cons (cons key value) entries)
                (cons (cons key type) types))))))

(define (eval-procedure-call proc args env)
  (cond
    ((builtin? proc)
     (let ((saved-statement-call *statement-call*)
           (kind (builtin-kind proc)))
       (cond
         ((eq? kind 'math)
          (set! *statement-call* #f)
          (let ((result (execute-math-builtin proc args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'complex)
          (set! *statement-call* #f)
          (let ((result (execute-complex-builtin proc args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'complex-math)
          (set! *statement-call* #f)
          (let ((result (execute-complex-math-builtin proc args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'get)
          (set! *statement-call* #f)
          (let ((result (execute-numeric-get proc args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'put)
          (set! *statement-call* #f)
          (let ((result (execute-numeric-put proc args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((and (eq? kind 'random-uniform) (= (length args) 2))
          (set! *statement-call* #f)
          (let* ((gen-expr (assoc-arg-expr args 'gen 0))
                 (result-expr (assoc-arg-expr args 'result 1))
                 (gen (eval-expr gen-expr env))
                 (target (eval-lvalue result-expr env))
                 (value ((builtin-function proc) (list gen))))
            (location-set! target value)
            (set! *statement-call* saved-statement-call)
            #f))
         ((eq? kind 'find-token)
          (set! *statement-call* #f)
          (let ((result (execute-find-token args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'bounded-find-token)
          (set! *statement-call* #f)
          (let ((result (execute-bounded-find-token args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'unbounded-find-token)
          (set! *statement-call* #f)
          (let ((result (execute-unbounded-find-token args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'get-line)
          (set! *statement-call* #f)
          (let ((result (execute-get-line args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'complex-io-put)
          (set! *statement-call* #f)
          (let ((result (execute-complex-io-put proc args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'complex-io-get)
          (set! *statement-call* #f)
          (let ((result (execute-complex-io-get proc args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'env-iterate)
          (set! *statement-call* #f)
          (let ((result (execute-environment-variables-iterate args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'wide-get)
          (set! *statement-call* #f)
          (let ((result (execute-wide-text-get args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'real-time-split)
          (set! *statement-call* #f)
          (let ((result (execute-real-time-split args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'calendar-split)
          (set! *statement-call* #f)
          (let ((result (execute-calendar-split proc args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'stc-set-true)
          (set! *statement-call* #f)
          (let ((result (execute-stc-set-true args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'stc-set-false)
          (set! *statement-call* #f)
          (let ((result (execute-stc-set-false args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'stc-suspend)
          (set! *statement-call* #f)
          (let ((result (execute-stc-suspend args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'text-io-get-line)
          (set! *statement-call* #f)
          (let ((result (execute-text-io-get-line proc args env)))
            (set! *statement-call* saved-statement-call)
            result))
         ((eq? kind 'named)
          (set! *statement-call* #f)
          (call-with-values
           (lambda () (eval-named-builtin-entries args env))
           (lambda (entries types)
             (let ((result
                    ((builtin-function proc)
                     entries types env *expected-apply-type*)))
               (set! *statement-call* saved-statement-call)
               result))))
         (else
          (set! *statement-call* #f)
          (let ((values (eval-args-values args env)))
            (set! *statement-call* saved-statement-call)
            ((builtin-function proc) values))))))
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
                  (let loop ((ps (append (if (overload-set? proc)
                                             (overload-set-procs proc)
                                             (list proc))
                                         all))
                             (acc '()))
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
       (let ((saved-statement-call *statement-call*)
             (container-op?
              (and (pair? (procedure-body chosen))
                   (eq? (car (procedure-body chosen)) 'container-op))))
         (unless container-op?
           (set! *statement-call* #f))
         (let ((result (call-closure chosen args env)))
           (set! *statement-call* saved-statement-call)
           result))))
    (else (ada-internal-error "attempt to call a non-procedure"))))

;; ---------------------------------------------------------------------------
;;; Attributes
;; ---------------------------------------------------------------------------

(define (type-representation-entry name)
  (let ((entry (assq name *type-representations*)))
    (and entry (cdr entry))))

(define (type-representation-get name key)
  (let ((entry (type-representation-get-entry name key)))
    (and entry (cdr entry))))

(define (type-representation-get-entry name key)
  (let ((entry (assq name *type-representations*)))
    (and entry (assq key (cdr entry)))))

(define (set-type-representation! name key value)
  (let* ((entry (assq name *type-representations*))
         (alist (if entry (cdr entry) '()))
         (new-alist
          (cons (cons key value)
                (let loop ((as alist) (acc '()))
                  (cond ((null? as) (reverse acc))
                        ((eq? (caar as) key) (loop (cdr as) acc))
                        (else (loop (cdr as) (cons (car as) acc))))))))
    (if entry
        (set-cdr! entry new-alist)
        (set! *type-representations*
              (cons (cons name new-alist) *type-representations*)))))

(define (inherit-type-representations! source target)
  (let ((entry (assq source *type-representations*)))
    (when entry
      (for-each (lambda (pair)
                  (set-type-representation! target (car pair) (cdr pair)))
                (cdr entry)))))

(define (integer-range-size-bits low high)
  (if (and (exact-integer-value? low) (exact-integer-value? high))
      (let ((span (+ 1 (- high low))))
        (if (<= span 1)
            1
            (let loop ((capacity 2) (bits 1))
              (if (>= capacity span)
                  bits
                  (loop (* capacity 2) (+ bits 1))))))
      32))

(define (record-layout-at-mod type)
  (or (type-representation-get (type-name type) 'record_at_mod)
      8))

(define (record-layout-explicit-entry type field)
  (let ((layout (type-representation-get (type-name type) 'record_layout)))
    (if (not (list? layout))
        #f
        (let loop ((entries layout))
          (cond ((null? entries) #f)
                ((memq field (car (car entries))) (car entries))
                (else (loop (cdr entries))))))))

(define (record-layout-infos type)
  ;; Each info is (name type position first-bit last-bit abs-start width).
  (let* ((name (type-name type))
         (packed (type-representation-get name 'packed))
         (at-mod (record-layout-at-mod type))
         (fields (record-fields type)))
    (let loop ((fs fields) (cursor 0) (acc '()))
      (if (null? fs)
          (reverse acc)
          (let* ((field (car fs))
                 (fname (car field))
                 (ftype (cadr field))
                 (entry (record-layout-explicit-entry type fname)))
            (if entry
                (let* ((offset (cadr entry))
                       (low (caddr entry))
                       (high (cadddr entry))
                       (start (+ (* offset at-mod) low))
                       (width (max 0 (+ (- high low) 1)))
                       (end (+ start width)))
                  (loop (cdr fs) (max cursor end)
                        (cons (list fname ftype offset low high start width)
                              acc)))
                (let* ((bits (type-size-bits ftype))
                       (width (if packed bits (max bits 8)))
                       (align-bits
                        (if packed
                            1
                            (* 8 (max 1 (type-alignment-bytes ftype)))))
                       (start
                        (if packed
                            cursor
                            (* align-bits
                               (quotient (+ cursor align-bits -1)
                                         align-bits))))
                       (position (quotient start 8))
                       (first-bit (modulo start 8))
                       (last-bit (+ first-bit (max 0 (- width 1))))
                       (end (+ start width)))
                  (loop (cdr fs) (max cursor end)
                        (cons (list fname ftype position first-bit last-bit
                                    start width)
                              acc)))))))))

(define (record-layout-info-for-field type field)
  (let loop ((infos (record-layout-infos type)))
    (cond ((null? infos) #f)
          ((eq? (car (car infos)) field) (car infos))
          (else (loop (cdr infos))))))

(define (next-word-factor bits)
  (let loop ((factor 1))
    (if (or (>= factor bits) (>= factor 64))
        factor
        (loop (* factor 2)))))

(define (type-component-size-bits type)
  (or (type-representation-get (type-name type) 'component_size)
      (let ((element-bits (type-size-bits (array-element-type type))))
        (if (type-representation-get (type-name type) 'packed)
            (next-word-factor element-bits)
            element-bits))))

(define (type-size-bits type)
  (or (type-representation-get (type-name type) 'size)
      (case (type-tag type)
        ((scalar)
         (case (scalar-base type)
           ((integer)
            (if (memq (type-name type)
                      '(integer natural positive short_integer long_integer))
                32
                (integer-range-size-bits (scalar-low type)
                                         (scalar-high type))))
           ((float) 64)
           ((character) 8)
           ((boolean) 1)
           (else 32)))
        ((enum) 8)
        ((string) 8)
        ((array)
         (* (type-component-size-bits type)
            (max 1 (dims-length (array-type-dims type)))))
        ((access) 64)
        ((class-wide) 64)
        ((record)
         (if (discriminated-record-type? type)
             32
             (let ((infos (record-layout-infos type)))
               (if (null? infos)
                   0
                   (apply max
                          (map (lambda (info)
                                 (+ (list-ref info 5) (list-ref info 6)))
                               infos))))))
        ((private) 0)
        (else 0))))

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
          (else (numeric-compare x y)))))

(define (scalar-domain-values type)
  (let ((low (scalar-low type))
        (high (scalar-high type)))
    (cond
      ((and (exact-integer-value? low) (exact-integer-value? high))
       (let ((count (+ (- high low) 1)))
         (cond ((<= count 0) '())
               ((> count 4096) #f)
               (else
                (let loop ((v low) (acc '()))
                  (if (> v high)
                      (reverse acc)
                      (loop (+ v 1) (cons v acc))))))))
      ((and (char? low) (char? high))
       (let ((lo (char->integer low)) (hi (char->integer high)))
         (if (> (- hi lo) 4096)
             #f
             (let loop ((i lo) (acc '()))
               (if (> i hi)
                   (reverse acc)
                   (loop (+ i 1)
                         (cons (integer->char i) acc)))))))
      ((and (boolean? low) (boolean? high))
       (if low (if high '(#t) #f)
           (if high '(#f #t) '(#f))))
      (else #f))))

(define (enum-domain-values type)
  (let loop ((i (enum-low type)) (acc '()))
    (if (> i (enum-high type))
        (reverse acc)
        (loop (+ i 1) (cons (make-enum-value type i) acc)))))

(define (static-predicate-candidates pred)
  (let* ((expr (vector-ref pred 1))
         (env (vector-ref pred 2))
         (name (vector-ref pred 3)))
    (define (eval-safe e)
      (guard (x (#t 'eval-fail)) (eval-expr e env)))
    (define (target-name? e)
      (and (pair? e) (eq? (car e) 'name) (eq? (cadr e) name)))
    (define (discrete-value? v)
      (or (number-value? v) (char? v) (boolean-value? v)
          (enum-value? v)))
    (define (expand-range low high)
      (if (not (and (discrete-value? low) (discrete-value? high)))
          '()
          (if (> (discrete-compare low high) 0)
              '()
              (let ((span (- (discrete-position high)
                             (discrete-position low))))
                (if (or (not (number? span)) (> span 4096))
                    '()
                    (let loop ((v low) (n 0) (acc '()))
                      (if (> n span)
                          (reverse acc)
                          (loop (discrete-next v) (+ n 1)
                                (cons v acc)))))))))
    (define (choice-values choice)
      (cond
        ((and (pair? choice) (eq? (car choice) 'range))
         (expand-range (eval-safe (cadr choice))
                       (eval-safe (caddr choice))))
        ((and (pair? choice) (eq? (car choice) 'name)
              (symbol? (cadr choice))
              (eq? (cadr choice) name))
         '())
        (else
         (let ((v (eval-safe choice)))
           (cond
             ((discrete-value? v) (list v))
             ((and (pair? v) (enum-type? v))
              (if (<= (- (enum-high v) (enum-low v)) 4096)
                  (enum-domain-values v)
                  '()))
             ((and (pair? v) (scalar-type? v))
              (let ((vals (scalar-domain-values v)))
                (if vals vals '())))
             (else '()))))))
    (cond
      ((and (pair? expr) (eq? (car expr) 'binary)
            (eq? (cadr expr) '=)
            (or (target-name? (caddr expr))
                (target-name? (cadddr expr))))
       (let* ((other (if (target-name? (caddr expr))
                         (cadddr expr)
                         (caddr expr)))
              (v (eval-safe other)))
         (if (discrete-value? v) (list v) '())))
      ((and (pair? expr) (eq? (car expr) 'membership)
            (target-name? (cadr expr)))
       (let loop ((cs (cadddr expr)) (acc '()))
         (if (null? cs)
             acc
             (loop (cdr cs)
                   (append acc (choice-values (car cs)))))))
      (else '()))))

(define (discrete-sort-dedupe values)
  (define (insert v sorted)
    (cond ((null? sorted) (list v))
          ((value-equal? v (car sorted)) sorted)
          ((< (discrete-compare v (car sorted)) 0)
           (cons v sorted))
          (else (cons (car sorted) (insert v (cdr sorted))))))
  (let loop ((xs values) (acc '()))
    (if (null? xs)
        acc
        (loop (cdr xs) (insert (car xs) acc)))))

(define (static-predicate-loop-values type)
  (let ((preds (static-predicates-for type)))
    (if (not (pair? preds))
        #f
        (let* ((domain (cond ((enum-type? type) (enum-domain-values type))
                             ((scalar-type? type) (scalar-domain-values type))
                             (else #f)))
               (candidates
                (if domain
                    domain
                    (apply append
                           (map static-predicate-candidates preds))))
               (filtered
                (let loop ((vs candidates) (acc '()))
                  (if (null? vs)
                      (reverse acc)
                      (let ((v (car vs)))
                        (if (and (type-accepts? type v)
                                 (value-satisfies-static-predicates? type v))
                            (loop (cdr vs) (cons v acc))
                            (loop (cdr vs) acc)))))))
          (discrete-sort-dedupe filtered)))))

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

(define (sole-procedure-value value)
  (cond ((procedure-value? value) value)
        ((builtin? value) value)
        ((and (overload-set? value)
              (pair? (overload-set-procs value))
              (null? (cdr (overload-set-procs value))))
         (car (overload-set-procs value)))
        (else #f)))

(define (current-task-has-entry? name)
  (and *current-task*
       (let* ((type (task-value-type *current-task*))
              (entries (and (pair? type)
                            (task-type? type)
                            (task-type-entries type))))
         (let loop ((es (if (list? entries) entries '())))
           (cond
             ((null? es) #f)
             ((and (pair? (car es))
                   (>= (length (car es)) 2)
                   (eq? (cadr (car es)) name))
              #t)
             (else (loop (cdr es))))))))

(define (parse-ada-integer-value text)
  (let ((s (let loop ((start 0) (end (string-length text)))
             (cond ((and (< start end)
                         (char=? (string-ref text start) #\space))
                    (loop (+ start 1) end))
                   ((and (< start end)
                         (char=? (string-ref text (- end 1)) #\space))
                    (loop start (- end 1)))
                   (else (substring text start end))))))
    (define (bad!) (raise-constraint! "invalid integer value"))
    (define (digit-value c base)
      (let* ((dc (char-downcase c))
             (code (char->integer dc))
             (value (cond ((<= (char->integer #\0) code
                               (char->integer #\9))
                           (- code (char->integer #\0)))
                          ((<= (char->integer #\a) code
                               (char->integer #\f))
                           (+ 10 (- code (char->integer #\a))))
                          (else #f))))
        (and value (< value base) value)))
    (define n (string-length s))
    (define (read-numeral start base)
      (let ((first (and (< start n) (digit-value (string-ref s start) base))))
        (unless first (bad!))
        (let loop ((p (+ start 1)) (value first) (underscore? #f))
          (if (>= p n)
              (if underscore? (bad!) (values value p))
              (let ((c (string-ref s p)))
                (cond
                  ((char=? c #\_)
                   (if underscore? (bad!) (loop (+ p 1) value #t)))
                  ((digit-value c base)
                   => (lambda (d)
                        (loop (+ p 1) (+ (* value base) d) #f)))
                  (else
                   (if underscore? (bad!) (values value p)))))))))
    (define (integer-power base exp)
      (let loop ((e exp) (acc 1))
        (if (= e 0) acc (loop (- e 1) (* acc base)))))
    (define (read-exponent start base)
      (if (and (< start n)
               (memv (char-downcase (string-ref s start)) '(#\e)))
          (let ((p (+ start 1)))
            (when (and (< p n)
                       (memv (string-ref s p) '(#\+ #\-)))
              (if (char=? (string-ref s p) #\-)
                  (bad!)
                  (set! p (+ p 1))))
            (let-values (((exp end) (read-numeral p 10)))
              (values exp end)))
          (values 0 start)))
    (if (= n 0) (bad!)
        (let* ((neg? (char=? (string-ref s 0) #\-))
               (pos0 (if (or (char=? (string-ref s 0) #\-)
                             (char=? (string-ref s 0) #\+))
                         1 0)))
          (when (>= pos0 n) (bad!))
          (let-values (((first end) (read-numeral pos0 10)))
            (cond
              ((and (< end n)
                    (memv (string-ref s end) '(#\# #\:)))
               (let* ((delim (string-ref s end))
                      (base first))
                 (unless (and (>= base 2) (<= base 16)) (bad!))
                 (let-values (((digits p) (read-numeral (+ end 1) base)))
                   (unless (and (< p n) (char=? (string-ref s p) delim))
                     (bad!))
                   (let-values (((exp last) (read-exponent (+ p 1) base)))
                     (unless (= last n) (bad!))
                     (let ((value (* digits (integer-power base exp))))
                       (if neg? (- value) value))))))
              (else
               (let-values (((exp last) (read-exponent end 10)))
                 (unless (= last n) (bad!))
                 (let ((value (* first (integer-power 10 exp))))
                   (if neg? (- value) value))))))))))

(define (floating-scalar-type? type)
  (and (scalar-type? type)
       (eq? (scalar-base type) 'float)
       (not (scalar-delta type))
       (not (eq? (type-name type) 'duration))))

(define (floating-effective-digits type)
  (let ((digits (or (scalar-digits type) 6)))
    (max 1 (min 15 digits))))

(define (floating-exponent-fraction value)
  (let ((v (asan-flonum value)))
    (if (= v 0.0)
        (cons 0 0.0)
        (let* ((e (+ 1 (flonum-binary-exponent (abs v))))
               (fraction (* v (expt 2.0 (- e)))))
          (cons e fraction)))))

(define (floating-rounding-away value)
  (let ((v (asan-flonum value)))
    (asan-flonum
     (if (>= v 0.0)
         (floor (+ v 0.5))
         (ceiling (- v 0.5))))))

(define (floating-adjacent value towards)
  (let ((x (asan-flonum value))
        (y (asan-flonum towards)))
    (cond
      ((= x y) x)
      ((= x 0.0)
       (if (> y 0.0) 4.9406564584124654e-324
           -4.9406564584124654e-324))
      ((< x y) (+ x (flonum-ulp x)))
      (else (- x (flonum-ulp x))))))

(define (floating-leading-part value count)
  (let ((x (asan-flonum value))
        (n (exact count)))
    (cond ((= x 0.0) x)
          ((<= n 0) (if (< x 0.0) -0.0 0.0))
          ((>= n 53) x)
          (else
           (let* ((exp (car (floating-exponent-fraction x)))
                  (step (expt 2.0 (- exp n))))
             (* (asan-flonum (truncate (/ x step))) step))))))

(define (attribute-arg-values arg-exprs env)
  (map (lambda (assoc) (eval-expr (cadr assoc) env)) arg-exprs))

(define (type-alignment-bytes type)
  (or (type-representation-get (type-name type) 'alignment)
      (case (type-tag type)
        ((scalar)
         (case (scalar-base type)
           ((integer)
            (if (memq (type-name type)
                      '(integer natural positive short_integer long_integer))
                4
                (let* ((bits
                        (or (type-representation-get (type-name type) 'size)
                            (integer-range-size-bits
                             (scalar-low type) (scalar-high type)))))
                  (cond ((<= bits 8) 1)
                        ((<= bits 16) 2)
                        ((<= bits 32) 4)
                        (else 8)))))
           ((float) 8)
           ((character) 1)
           ((boolean) 1)
           (else 4)))
        ((enum) 1)
        ((string) 1)
        ((array) (type-alignment-bytes (array-element-type type)))
        ((access class-wide) 8)
        ((record)
         (let loop ((fields (record-fields type)) (best 1))
           (if (null? fields)
               best
               (loop (cdr fields)
                     (max best
                          (type-alignment-bytes (cadr (car fields))))))))
        (else 1))))

(define (attribute-prefix-type base-expr base0 env)
  (cond
    ((and (pair? base0) (symbol? (car base0))) base0)
    (else
     (let ((location (guard (e (#t #f))
                       (location-of-object base-expr env))))
       (or (and location (location-type location))
           (guard (e (#t #f))
             (infer-expression-type base-expr env)))))))

(define (record-component-layout-entry base-expr env)
  (if (and (pair? base-expr) (eq? (car base-expr) 'select))
      (let* ((prefix (cadr base-expr))
             (component (caddr base-expr))
             (prefix-type
              (or (let ((location (guard (e (#t #f))
                                  (location-of-object prefix env))))
                    (and location (location-type location)))
                  (guard (e (#t #f))
                    (let ((value (eval-expr prefix env)))
                      (and (pair? value) (record-type? value) value)))
                  (guard (e (#t #f))
                    (infer-expression-type prefix env))))
             (record-type
              (cond ((and (pair? prefix-type) (record-type? prefix-type))
                     prefix-type)
                    ((record-value? prefix-type)
                     (record-value-type prefix-type))
                    (else #f))))
        (and record-type
             (let ((info (record-layout-info-for-field record-type component)))
               (and info
                    (list (list component)
                          (list-ref info 2)
                          (list-ref info 3)
                          (list-ref info 4)
                          (list-ref info 5)
                          (list-ref info 6))))))
      #f))

(define (indexed-array-component-bits base-expr env)
  (if (and (pair? base-expr) (eq? (car base-expr) 'apply))
      (let ((array-type
             (guard (e (#t #f))
               (infer-expression-type (cadr base-expr) env))))
        (if (and (pair? array-type) (array-type? array-type))
            (let ((bits (type-component-size-bits array-type))
                  (align-bits
                   (* 8 (max 1 (type-alignment-bytes
                                (array-element-type array-type))))))
              (* align-bits
                 (quotient (+ bits align-bits -1) align-bits)))
            #f))
      #f))

(define (attribute-object-name base-expr)
  (and (pair? base-expr) (eq? (car base-expr) 'name)
       (symbol? (cadr base-expr))
       (cadr base-expr)))

(define (eval-attribute expr env)
  (let* ((base-expr (cadr expr))
         (attr (caddr expr))
         (arg-exprs (cadddr expr))
         (base0 (eval-attribute-base base-expr env
                                     (memq attr '(access unchecked_access))))
         (base (if (and (access-value? base0)
                        (memq attr '(length first last range)))
                   (dereference-access base0)
                   base0)))
    (case attr
      ((class)
       (let* ((base-type
               (cond
                 ((class-wide-type? base0) base0)
                 ((and (pair? base0)
                       (or (record-type? base0) (task-type? base0)
                           (private-type? base0)))
                  (make-class-wide-type
                   (symbol-append (type-name base0) "-class")
                   base0))
                 (else base0))))
         (if (null? arg-exprs)
             base-type
             (if (class-wide-type? base-type)
                 (convert-value
                  base-type
                  (eval-expr (cadr (car arg-exprs)) env)
                  env #f)
                 (ada-internal-error
                  "'Class prefix is not a tagged type")))))
      ((identity) base)
      ((valid)
       (let ((location (guard (e (#t #f))
                        (location-of-object base-expr env))))
         (if location
             (let ((value (location-get location)))
               (if (and (type-accepts? (location-type location) base)
                        (value-satisfies-static-predicates?
                         (location-type location) value))
                   #t #f))
             #t)))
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
           (let ((rep (type-representation-get (type-name base)
                                               'external_tag)))
             (if rep rep (tag-name-for-type base)))
           (ada-internal-error "'External_Tag requires a tagged type")))
      ((image)
       (let ((value (attribute-argument base arg-exprs env)))
         (if (and (char? value)
                  (pair? base0)
                  (scalar-type? base0)
                  (eq? (scalar-base base0) 'character)
                  (let ((high (scalar-base-high base0)))
                    (and (char? high)
                         (> (char->integer high) 255))))
             (ada-wide-character-image value)
             (ada-image value #f))))
      ((wide_image wide_wide_image)
       (let ((value (attribute-argument base arg-exprs env)))
         (if (char? value)
             (ada-wide-character-image value)
             (ada-internal-error "'Wide_Image requires a character"))))
      ((length)
       (let ((dimension (attribute-dimension arg-exprs env)))
         (cond ((string? base) (string-length base))
               ((string-type? base)
                (if (string-high base)
                    (max 0 (+ (- (string-high base)
                                 (or (string-low base) 1)) 1))
                    (ada-internal-error
                     "'Length is not defined for this string type")))
               ((array-value? base)
                (dim-count (dimension-at (array-value-dims base) dimension)))
               ((array-type? base)
                (dim-count (dimension-at (array-type-dims base) dimension)))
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
             ((and (scalar-type? base) (eq? (scalar-base base) 'float))
              (or (scalar-low base) -1.0e38))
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
             ((and (scalar-type? base) (eq? (scalar-base base) 'float))
              (or (scalar-high base) 1.0e38))
             ((and (scalar-type? base) (scalar-high base)) (scalar-high base))
             (else (ada-internal-error "'Last is not defined for this value")))))
      ((range)
       (let ((dimension (attribute-dimension arg-exprs env)))
         (cond ((string? base)
                (list 'range (string-lower-bound base)
                      (string-upper-bound base)))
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
             ((and (scalar-type? base) (eq? (scalar-base base) 'float))
              (list 'range (or (scalar-low base) -1.0e38)
                    (or (scalar-high base) 1.0e38)))
             ((and (scalar-type? base) (scalar-low base))
              (list 'range (scalar-low base) (scalar-high base)))
             (else (ada-internal-error "'Range is not defined for this value")))))
      ((count)
       (if (and (pair? base) (eq? (car base) 'task-entry-reference))
           (let* ((entry-name (cadr base))
                  (entry (and *current-task*
                              (assq *current-task* *task-pending-calls*)))
                  (pending
                   (let loop ((cs (if entry (cdr entry) '())) (n 0))
                     (cond
                       ((null? cs) n)
                       ((and (pair? (car cs))
                             (eq? (car (car cs)) entry-name))
                        (loop (cdr cs) (+ n 1)))
                       (else (loop (cdr cs) n)))))
                  (active
                   (if (and *current-task-entry*
                            (eq? (car *current-task-entry*) entry-name))
                       1 0)))
             (+ pending active))
           (ada-internal-error "'Count requires an entry name")))
      ((base)
       (let ((base-type
              (cond
                ((enum-type? base)
                 (make-enum-type (enum-base-name base) (enum-literals base)))
                ((scalar-type? base)
                 (if (eq? (scalar-base base) 'float)
                     (make-scalar-float-full
                      (type-name base)
                      (scalar-base-low base) (scalar-base-high base)
                      (scalar-base-low base) (scalar-base-high base)
                      (scalar-base-digits base) (scalar-base-digits base)
                      (scalar-base-delta base) (scalar-base-delta base))
                     (make-scalar-type-constrained
                      (type-name base) (scalar-base base)
                      (scalar-base-low base) (scalar-base-high base)
                      (scalar-base-low base) (scalar-base-high base))))
                ((or (array-type? base) (record-type? base) (string-type? base))
                 base)
                (else (ada-internal-error "'Base requires a type")))))
         ;; T'Base(X) is a view conversion to the base subtype.
         (if (null? arg-exprs)
             base-type
             (convert-value base-type
                            (eval-expr (cadr (car arg-exprs)) env)
                            env #t))))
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
            (parse-ada-integer-value text))
           ((and (scalar-type? base) (eq? (scalar-base base) 'character))
            (let* ((high (scalar-base-high base))
                   (max-code (if (char? high)
                                 (char->integer high)
                                 255)))
              (ada-character-value text max-code (> max-code 255))))
           ((and (scalar-type? base) (eq? (scalar-base base) 'boolean))
            (cond ((string-ci=? text "true") #t)
                  ((string-ci=? text "false") #f)
                  (else (raise-constraint! "invalid Boolean value"))))
           ((and (scalar-type? base) (eq? (scalar-base base) 'float))
            (let ((n (string->number (string-trim-whitespace text))))
              (if (number-value? n) (inexact n)
                  (raise-constraint! "invalid float value"))))
           (else (ada-internal-error "unsupported 'Value")))))
      ((wide_value wide_wide_value)
       (let ((text (attribute-argument base arg-exprs env))
             (high (and (pair? base) (scalar-type? base)
                        (scalar-base-high base))))
         (if (string? text)
             (ada-character-value
              text
              (if (char? high) (char->integer high) 65535)
              #t)
             (ada-internal-error "'Wide_Value requires a wide string"))))
      ((machine_emax) 1024)
      ((machine_emin) -1021)
      ((model_emin) -1021)
      ((machine_mantissa) 53)
      ((model_mantissa) 53)
      ((mantissa)
       (if (floating-scalar-type? base)
           (+ 1 (exact (ceiling
                        (* (floating-effective-digits base)
                           (/ (log 10.0) (log 2.0))))))
           (ada-internal-error "'Mantissa requires a floating type")))
      ((model_epsilon) 2.220446049250313e-16)
      ((model_small) 2.2250738585072014e-308)
      ((safe_first) -1.7976931348623157e308)
      ((safe_last) 1.7976931348623157e308)
      ((denorm) #t)
      ((machine_overflows) #f)
      ((machine_radix) 2)
      ((signed_zeros)
       (and (scalar-type? base) (eq? (scalar-base base) 'float)))
      ((machine_rounds)
       (if (and (scalar-type? base)
                (eq? (scalar-base base) 'float)
                (scalar-delta base))
           #f
           #t))
      ((exponent)
       (car (floating-exponent-fraction
             (attribute-argument base arg-exprs env))))
      ((fraction)
       (cdr (floating-exponent-fraction
             (attribute-argument base arg-exprs env))))
      ((compose)
       (let ((values (attribute-arg-values arg-exprs env)))
         (if (not (= (length values) 2))
             (ada-internal-error "'Compose requires two arguments"))
         (* (asan-flonum (car values))
            (expt 2.0 (asan-flonum (cadr values))))))
      ((scaling)
       (let ((values (attribute-arg-values arg-exprs env)))
         (if (not (= (length values) 2))
             (ada-internal-error "'Scaling requires two arguments"))
         (* (asan-flonum (car values))
            (expt 2.0 (asan-flonum (cadr values))))))
      ((floor)
       (asan-flonum (floor (asan-flonum
                            (attribute-argument base arg-exprs env)))))
      ((ceiling)
       (asan-flonum (ceiling (asan-flonum
                              (attribute-argument base arg-exprs env)))))
      ((rounding)
       (floating-rounding-away (attribute-argument base arg-exprs env)))
      ((unbiased_rounding)
       (asan-flonum
        (round (asan-flonum (attribute-argument base arg-exprs env)))))
      ((remainder)
       (let ((values (attribute-arg-values arg-exprs env)))
         (if (not (= (length values) 2))
             (ada-internal-error "'Remainder requires two arguments"))
         (let ((x (asan-flonum (car values)))
               (y (asan-flonum (cadr values))))
           (asan-flonum (- x (* y (truncate (/ x y))))))))
      ((adjacent)
       (let ((values (attribute-arg-values arg-exprs env)))
         (if (not (= (length values) 2))
             (ada-internal-error "'Adjacent requires two arguments"))
         (floating-adjacent (car values) (cadr values))))
      ((leading_part)
       (let ((values (attribute-arg-values arg-exprs env)))
         (if (not (= (length values) 2))
             (ada-internal-error "'Leading_Part requires two arguments"))
         (floating-leading-part (car values) (cadr values))))
      ((copy_sign)
       (let ((values (attribute-arg-values arg-exprs env)))
         (if (not (= (length values) 2))
             (ada-internal-error "'Copy_Sign requires two arguments"))
         (let ((x (asan-flonum (car values)))
               (y (asan-flonum (cadr values))))
           (if (< y 0.0) (- (abs x)) (abs x)))))
      ((machine_rounding)
       (asan-flonum (round (asan-flonum
                            (attribute-argument base arg-exprs env)))))
      ((machine)
       (if (and (scalar-type? base) (eq? (scalar-base base) 'float))
           (asan-flonum (attribute-argument base arg-exprs env))
           (ada-internal-error "'Machine requires a floating type")))
      ((truncation)
       (let ((value (attribute-argument base arg-exprs env)))
         (cond
           ((exact-integer-value? value) value)
           (else (exact (truncate (asan-flonum value)))))))
      ((modulus)
       (let ((modulus (modulus-for-type base)))
         (if modulus modulus
             (ada-internal-error "'Modulus requires a modular type"))))
      ((delta) (asan-flonum-if-number (or (scalar-delta base) 0.0)))
      ((small)
       (let* ((type (attribute-prefix-type base-expr base0 env))
              (rep (and type
                        (type-representation-get (type-name type) 'small))))
         (asan-flonum-if-number
          (or rep (scalar-small-delta base) 0.0))))
      ((fore) (if (scalar-type? base)
                  (decimal-fore (scalar-low base) (scalar-high base))
                  0))
      ((aft) (if (scalar-type? base)
                 (decimal-aft (scalar-delta base))
                 0))
      ((digits)
       (cond
         ((floating-scalar-type? base)
          (floating-effective-digits base))
         ((and (scalar-type? base) (eq? (scalar-base base) 'float))
          (or (scalar-digits base) 6))
         (else
          (ada-internal-error "'Digits requires a floating type"))))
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
             (integer-type-width (scalar-low base) (scalar-high base)))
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
       (let ((type (attribute-prefix-type base-expr base0 env))
             (type-prefix? (and (pair? base0) (symbol? (car base0))))
             (object-name (attribute-object-name base-expr))
             (indexed-bits (indexed-array-component-bits base-expr env)))
         (cond
           (indexed-bits indexed-bits)
           ((and object-name
                 (not type-prefix?)
                 (type-representation-get object-name 'size))
            => (lambda (entry) (cdr entry)))
           (type
            (let ((bits (type-size-bits type)))
              (if type-prefix?
                  bits
                  (let ((align-bits
                         (* 8 (max 1 (type-alignment-bytes type)))))
                    (* align-bits
                       (quotient (+ bits align-bits -1) align-bits))))))
           (else (value-size-bits base)))))
      ((component_size)
       (let ((type (attribute-prefix-type base-expr base0 env)))
         (if (and type (array-type? type))
             (type-component-size-bits type)
             (ada-internal-error "'Component_Size requires an array type"))))
      ((callable)
       (when (and (access-value? base0) (null-access? base0))
         (raise-constraint! "'Callable applied to null access"))
       (let ((task (task-value-from-value base)))
         (cond
           (task (not (task-value-done? task)))
           ((procedure-value? base) #t)
           (else #f))))
      ((terminated)
       (when (and (access-value? base0) (null-access? base0))
         (raise-constraint! "'Terminated applied to null access"))
       (let ((task (task-value-from-value base)))
         (and task (task-value-done? task) #t)))
      ((constrained)
       (cond
         ((record-value? base) (record-value-constrained? base))
         ((array-type? base)
          (not (any (lambda (d) (dim-unbounded? d))
                    (array-type-dims base))))
         ((record-type? base)
          (or (not (discriminated-record-type? base))
              (pair? (record-constraints base))))
         ((string-type? base) (and (string-high base) #t))
         (else #t)))
      ((alignment)
       (let ((object-name (attribute-object-name base-expr)))
         (or (and object-name
                  (not (and (pair? base0) (symbol? (car base0))))
                  (type-representation-get object-name 'alignment))
             (let ((type (attribute-prefix-type base-expr base0 env)))
               (if type (type-alignment-bytes type) 1)))))
      ((storage_size)
       (let* ((type (attribute-prefix-type base-expr base0 env))
              (value (and type
                          (type-representation-get (type-name type)
                                                   'storage_size))))
         (if value value 0)))
      ((access unchecked_access)
       (let ((object-location
              (guard (e (#t #f))
                (location-of-object base-expr env))))
         (if object-location
             (make-access-value #f object-location (location-accessibility object-location))
             (let* ((raw base0))
               (if (and (pair? raw)
                        (eq? (car raw) 'protected-operation-access))
                   (let* ((obj (cadr raw))
                          (op-name (caddr raw))
                          (info (protected-operation-info
                                 (type-name (protected-value-type obj))
                                 op-name))
                          (op-proc (and info (cadr info)))
                          (wrapper
                           (make-procedure
                            op-name
                            (and op-proc (procedure-params op-proc))
                            (and op-proc (procedure-return op-proc))
                            '()
                            (list 'protected-operation-access obj op-name)
                            env)))
                     (make-access-value
                      (make-access-type (fresh-anonymous-type-name) #f)
                      (make-cell #f #t wrapper)))
                   (let ((value (or (sole-procedure-value raw) raw)))
                     (if (not (or (procedure-value? value) (builtin? value)))
                         (ada-internal-error "'Access requires a subprogram"))
                     (make-access-value
                      (make-access-type (fresh-anonymous-type-name) #f)
                      (make-cell #f #t value))))))))
      ((address)
       (let* ((object-name (attribute-object-name base-expr))
              (rep (and object-name
                        (type-representation-get object-name 'address))))
         (if rep
             rep
             (let ((location (guard (e (#t #f))
                              (location-of-object base-expr env))))
               (if location (object-address-value location) 0)))))
      ((position)
       (let ((entry (record-component-layout-entry base-expr env)))
         (if entry (cadr entry) 0)))
      ((first_bit)
       (let ((entry (record-component-layout-entry base-expr env)))
         (if entry (caddr entry) 0)))
      ((last_bit)
       (let ((entry (record-component-layout-entry base-expr env)))
         (if entry (cadddr entry)
             (max 0 (- (value-size-bits base) 1)))))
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
                (let* ((type (enum-value-type value))
                       (new-index (+ (enum-value-index value) 1)))
                  (if (> new-index (- (length (enum-literals type)) 1))
                      (raise-constraint! "'Succ out of range")
                      (make-enum-value type new-index))))
               ((exact-integer-value? value) (+ value 1))
               ((and (scalar-type? base)
                     (eq? (scalar-base base) 'float))
                (let* ((v (asan-flonum value))
                       (step (if (scalar-delta base)
                                 (asan-flonum (scalar-small-delta base))
                                 (flonum-ulp v)))
                       (result (+ v step)))
                  (if (scalar-delta base)
                      (require-type base result "'Succ")
                      result)))
               (else (ada-internal-error "'Succ is not defined for this value")))))
      ((min max)
       (let* ((args (map (lambda (a) (eval-expr (cadr a) env)) arg-exprs))
              (x (car args))
              (y (cadr args))
              (cmp (discrete-compare x y)))
         (if (or (and (eq? attr 'min) (<= cmp 0))
                 (and (eq? attr 'max) (>= cmp 0)))
             x
             y)))
      ((pred)
       (let ((value (attribute-argument base arg-exprs env)))
         (cond ((boolean-value? value) (if value #f (ada-internal-error "no predecessor for False")))
               ((char? value) (integer->char (- (char->integer value) 1)))
               ((enum-value? value)
                (let* ((type (enum-value-type value))
                       (new-index (- (enum-value-index value) 1)))
                  (if (< new-index 0)
                      (raise-constraint! "'Pred out of range")
                      (make-enum-value type new-index))))
               ((exact-integer-value? value) (- value 1))
               ((and (scalar-type? base)
                     (eq? (scalar-base base) 'float))
                (let* ((v (asan-flonum value))
                       (step (if (scalar-delta base)
                                 (asan-flonum (scalar-small-delta base))
                                 (flonum-ulp v)))
                       (result (- v step)))
                  (if (scalar-delta base)
                      (require-type base result "'Pred")
                      result)))
               (else (ada-internal-error "'Pred is not defined for this value")))))
      (else (ada-internal-error "unsupported attribute")))))

(define (eval-attribute-base base-expr env . options)
  (let ((skip-nullary-call? (and (pair? options) (car options))))
  (cond
    ((and (pair? base-expr) (eq? (car base-expr) 'name))
     (let* ((name (cadr base-expr))
            (location (lookup-object name env))
            (proc (lookup-proc name env))
            (type (lookup-type name env)))
       (cond (location (location-get location))
             ((and (not skip-nullary-call?)
                   proc
                   (procedure-value? proc)
                   (null? (procedure-params proc)))
              (call-closure proc '() env))
             (proc proc)
             (type type)
             ((current-task-has-entry? name)
              (list 'task-entry-reference name))
             (else (ada-internal-error
                    (string-append "unknown attribute prefix "
                                   (symbol->string name)))))))
    ((and (pair? base-expr) (eq? (car base-expr) 'select))
     (let ((full (dotted-name base-expr)))
       (if full
           (let ((type (lookup-type full env))
                 (proc (lookup-proc full env))
                 (location (lookup-object full env)))
             (cond
               (location (location-get location))
               (proc proc)
               (type type)
               (else
                (let ((base (guard (e (#t 'failed))
                              (eval-expr (cadr base-expr) env))))
                  (if (and (not (eq? base 'failed))
                           (protected-value? base)
                           (symbol? (caddr base-expr))
                           (protected-operation-info
                            (type-name (protected-value-type base))
                            (caddr base-expr)))
                      (list 'protected-operation-access
                            base (caddr base-expr))
                      (eval-expr base-expr env))))))
           (eval-expr base-expr env))))
    (else (eval-expr base-expr env)))))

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

(define (modulus-for-type type)
  (and type
       (scalar-type? type)
       (let ((entry (assq (type-name type) *modular-types*)))
         (and entry (cdr entry)))))

(define (binary-modular-modulus expected left-expr right-expr env)
  (or (modulus-for-type expected)
      (let ((type (guard (e (#t #f))
                    (infer-expression-type left-expr env))))
        (modulus-for-type type))
      (let ((type (guard (e (#t #f))
                    (infer-expression-type right-expr env))))
        (modulus-for-type type))))

(define (bitwise-integer-op op a b)
  (let loop ((x a) (y b) (place 1) (acc 0))
    (if (and (= x 0) (= y 0))
        acc
        (let* ((xb (modulo x 2))
               (yb (modulo y 2))
               (bit
                (case op
                  ((and) (if (and (= xb 1) (= yb 1)) 1 0))
                  ((or) (if (or (= xb 1) (= yb 1)) 1 0))
                  ((xor) (if (not (= xb yb)) 1 0))
                  (else 0))))
          (loop (quotient x 2) (quotient y 2)
                (* place 2)
                (+ acc (* bit place)))))))

(define (eval-unary op value)
  (if (and (memq op '(+ - abs))
           (or (complex-value? value) (imaginary-value? value)))
      (complex-unary-op op value)
      (case op
        ((-) (cond ((and (exact-rational? value)
                         (exact-rational-zero? value))
                    (string->number "-0.0"))
                   ((exact-rational? value) (exact-rational-neg value))
                   ((and (flonum-value? value) (= value 0.0))
                    (string->number "-0.0"))
                   ((number-value? value) (- value))
                   (else (ada-internal-error "unary - requires a number"))))
        ((+) value)
        ((not)
         (cond ((character-set-value? value) (character-set-complement value))
               ((boolean-value? value) (not value))
               ((boolean-array? value) (boolean-array-not value))
               (else (ada-internal-error "not requires a boolean or Boolean array"))))
        ((abs) (cond ((exact-rational? value)
                      (exact-rational-abs value))
                     ((number-value? value) (abs value))
                     (else (ada-internal-error "abs requires a number"))))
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


(define (infer-aggregate-dims assocs env . rank-arg)
  (let* ((rank (and (pair? rank-arg) (car rank-arg)))
         (nested-array? (or (not rank) (> rank 1)))
         (others? (any (lambda (assoc) (eq? (car assoc) 'others)) assocs))
         (first-nested
          (and nested-array?
               (let loop ((rest assocs))
                 (cond ((null? rest) #f)
                       ((let ((expr (assoc-value-expr (car rest))))
                          (or (aggregate-expression? expr)
                              (and (pair? expr)
                                   (eq? (car expr) 'string))))
                        (assoc-value-expr (car rest)))
                       (else (loop (cdr rest)))))))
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
              (if (and (pair? first-nested)
                       (eq? (car first-nested) 'string))
                  (list (list 'index 1
                              (string-length (cadr first-nested))))
                  (infer-aggregate-dims (cadr first-nested) env
                                        (and rank (> rank 1) (- rank 1))))))))

(define (aggregate-type-for assocs value env)
  (let ((base (value-type-descriptor value)))
    (if (array-type? base)
        (let ((others? (any (lambda (assoc) (eq? (car assoc) 'others)) assocs))
              (nonpos? (any (lambda (assoc)
                              (not (eq? (car assoc) 'pos)))
                            assocs)))
          (cond
            ((and nonpos? (not others?))
             (inferred-aggregate-array-type base assocs env))
            ((or others? nonpos?) base)
            (else
             (let ((dims (infer-aggregate-dims
                          assocs env (length (array-type-dims base)))))
               (if (= (length dims) 1)
                   (make-array-type-base
                    (type-name base) (array-index-name base)
                    1 (caddr (car dims)) (array-element-type base)
                    (array-base-name base))
                   (make-array-type-dims
                    (type-name base) (array-index-name base)
                    1 (caddr (car dims))
                    (array-element-type base) (array-base-name base)
                    dims))))))
        base)))

(define (boolean-literal-ast expr)
  (and (pair? expr) (eq? (car expr) 'name)
       (let ((name (cadr expr)))
         (cond ((eq? name 'true) 'true)
               ((eq? name 'false) 'false)
               (else #f)))))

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
    (else
     (let ((left (eval-expr left-expr env)))
       (cond
         ((and (boolean-value? left)
               (boolean-literal-ast right-expr))
          (list left (eq? (boolean-literal-ast right-expr) 'true)))
         (else
          (let ((right (eval-expr right-expr env)))
            (if (and (boolean-value? right)
                     (boolean-literal-ast left-expr))
                (list (eq? (boolean-literal-ast left-expr) 'true) right)
                (list left right)))))))))

(define (infer-binary-operator-type op left-expr right-expr env)
  (and (symbol? op)
       (memq op '(+ - * / ** & mod rem = /= < <= > >= and or xor))
       (let ((proc (guard (e (#t #f)) (lookup-proc op env))))
         (and proc
              (let* ((candidates (operator-candidates proc 2))
                     (left-type (guard (e (#t #f))
                                  (infer-expression-type left-expr env)))
                     (right-type (guard (e (#t #f))
                                   (infer-expression-type right-expr env))))
                (let loop ((ps candidates))
                  (cond
                    ((null? ps) #f)
                    ((and (procedure-value? (car ps))
                          (let* ((params (procedure-params (car ps)))
                                 (p1 (and (pair? params)
                                          (caddr (car params))))
                                 (p2 (and (pair? params)
                                          (pair? (cdr params))
                                          (caddr (cadr params)))))
                            (and p1 p2
                                 (or (not left-type)
                                     (type-name-compatible?
                                      (type-name p1) (type-name left-type))
                                     (literal-integer-matches-scalar?
                                      left-expr p1 op))
                                 (or (not right-type)
                                     (type-name-compatible?
                                      (type-name p2) (type-name right-type))
                                     (literal-integer-matches-scalar?
                                      right-expr p2 op)))))
                     (procedure-return (car ps)))
                    (else (loop (cdr ps))))))))))

(define (infer-unary-operator-type op arg-expr env)
  (and (symbol? op)
       (memq op '(+ - abs not))
       (let ((proc (guard (e (#t #f)) (lookup-proc op env)))
             (arg-type (guard (e (#t #f))
                         (infer-expression-type arg-expr env))))
         (and proc
              (let loop ((ps (operator-candidates proc 1)))
                (cond
                  ((null? ps) #f)
                  ((and (procedure-value? (car ps))
                        (let* ((params (procedure-params (car ps)))
                               (p1 (and (pair? params)
                                        (caddr (car params)))))
                          (and p1
                               (or (not arg-type)
                                   (type-name-compatible?
                                    (type-name p1) (type-name arg-type))))))
                   (procedure-return (car ps)))
                  (else (loop (cdr ps)))))))))

(define (infer-overload-return proc arg-types)
  (let ((matched
         (let loop ((ps (overload-set-procs proc)))
           (cond
             ((null? ps) #f)
             ((and (procedure-value? (car ps))
                   (= (length (procedure-params (car ps))) (length arg-types))
                   (let check ((params (procedure-params (car ps)))
                               (types arg-types))
                     (cond ((null? params) #t)
                           ((not (car types)) (check (cdr params) (cdr types)))
                           ((eq? (type-name (caddr (car params)))
                                 (type-name (car types)))
                            (check (cdr params) (cdr types)))
                           (else #f))))
              (procedure-return (car ps)))
             (else (loop (cdr ps)))))))
    (or matched
        (let loop ((ps (overload-set-procs proc)))
          (cond ((null? ps) #f)
                ((procedure-return (car ps))
                 (procedure-return (car ps)))
                (else (loop (cdr ps))))))))

(define (infer-arg-association-type assoc env)
  (let ((arg-expr (case (car assoc)
                    ((pos) (cadr assoc))
                    ((named) (caddr assoc))
                    (else #f))))
    (and arg-expr
         (guard (e (#t #f))
           (infer-expression-type arg-expr env)))))

(define (infer-apply-expression-type expr env)
  (let* ((base (cadr expr))
         (args (caddr expr))
         (dotted-base (and (pair? base) (dotted-name base)))
         (dotted-type (and dotted-base
                           (lookup-type dotted-base env)))
         (base-suffix (and (symbol? dotted-base)
                           (or (symbol-last-suffix dotted-base)
                               dotted-base))))
    (cond
      (dotted-type dotted-type)
      ((memq base-suffix
             '(to_bounded_string to_bounded_wide_string
               to_bounded_wide_wide_string))
       (lookup-type 'bounded_string env))
      ((memq base-suffix
             '(to_unbounded_string to_unbounded_wide_string
               to_unbounded_wide_wide_string))
       (lookup-type 'unbounded_string env))
      ((and (pair? base) (eq? (car base) 'name))
       (let* ((name (cadr base))
              (type (lookup-type name env)))
         (cond
           (type type)
           (else
            (let ((proc (lookup-proc name env)))
              (cond
                ((procedure-value? proc) (procedure-return proc))
                ((overload-set? proc)
                 (infer-overload-return
                  proc
                  (map (lambda (assoc)
                         (infer-arg-association-type assoc env))
                       args)))
                (else
                 (let ((location (lookup-object name env)))
                   (and location
                        (let ((type (location-type location)))
                          (cond
                            ((array-type? type)
                             (array-element-type type))
                            ((string-type? type)
                             (lookup-type 'character env))
                            (else #f))))))))))))
      (else
       (let ((base-type
              (guard (e (#t #f))
                (infer-expression-type base env))))
         (cond
           ((array-type? base-type)
            (array-element-type base-type))
           ((string-type? base-type)
            (lookup-type 'character env))
           (else #f)))))))


(define (infer-expression-type expr env)
  (cond
    ((and (pair? expr) (eq? (car expr) 'int))
     (lookup-type 'integer env))
    ((and (pair? expr) (eq? (car expr) 'real))
     (or (lookup-type 'float env)
         (make-scalar-type 'float 'float #f #f)))
    ((and (pair? expr) (eq? (car expr) 'string))
     (lookup-type 'string env))
    ((and (pair? expr) (eq? (car expr) 'char))
     (lookup-type 'character env))
    ((and (pair? expr) (eq? (car expr) 'pref-location))
     (location-type (cadr expr)))
    ((and (pair? expr) (eq? (car expr) 'pref-access))
     (access-value-type (cadr expr)))
    ((and (pair? expr) (eq? (car expr) 'name))
     (let ((loc (lookup-object (cadr expr) env)))
       (and loc (location-type loc))))
    ((and (pair? expr) (eq? (car expr) 'apply))
     (infer-apply-expression-type expr env))
    ((and (pair? expr) (eq? (car expr) 'attr))
     (let ((attr (caddr expr)))
       (case attr
         ((class)
          (guard (e (#t #f))
            (let ((base0 (eval-attribute-base (cadr expr) env)))
              (cond
                ((class-wide-type? base0) base0)
                ((and (pair? base0)
                      (or (record-type? base0) (task-type? base0)
                          (private-type? base0)))
                 (make-class-wide-type
                  (symbol-append (type-name base0) "-class") base0))
                (else #f)))))
         ((pos) (lookup-type 'integer env))
         ((length size) (lookup-type 'integer env))
         ((image) (lookup-type 'string env))
         ((identity) (lookup-type 'ada.exceptions.exception_id env))
         (else #f))))
    ((and (pair? expr) (eq? (car expr) 'operator-call))
     (let ((args (caddr expr)))
       (or (and (pair? args)
                (infer-unary-operator-type (cadr expr)
                                           (car args) env))
           (infer-expression-type (car args) env))))
    ((and (pair? expr) (eq? (car expr) 'unary))
     (infer-expression-type (caddr expr) env))
    ((and (pair? expr) (eq? (car expr) 'quantified))
     (lookup-type 'boolean env))
    ((and (pair? expr) (eq? (car expr) 'binary))
     (or (infer-binary-operator-type (cadr expr)
                                     (caddr expr) (cadddr expr) env)
         (infer-expression-type (caddr expr) env)))
    ((and (pair? expr) (eq? (car expr) 'qualified))
     (guard (e (#t #f))
       (let ((mark (cadr expr)))
         (cond
           ((and (pair? mark) (eq? (car mark) 'name))
            (lookup-type (cadr mark) env))
           ((and (pair? mark) (eq? (car mark) 'select)
                 (dotted-name mark))
            (lookup-type (dotted-name mark) env))
           (else (eval-attribute-base mark env))))))
    ((and (pair? expr) (eq? (car expr) 'select))
     (let* ((full (dotted-name expr))
            (location (and full (lookup-object full env))))
       (or (and location (location-type location))
           (let ((type (infer-expression-type (cadr expr) env))
                 (member (caddr expr)))
             (cond
               ((record-type? type)
                (let ((field (assq member (record-fields type))))
                  (and field (cadr field))))
               ((access-type? type)
                (let ((designated (access-type-designated type)))
                  (and (record-type? designated)
                       (let ((field (assq member (record-fields designated))))
                         (and field (cadr field))))))
               (else #f))))))
    (else #f)))

(define (literal-integer-expression? expr)
  (and (pair? expr) (eq? (car expr) 'int)))

(define (literal-integer-matches-scalar? expr param op)
  (and (literal-integer-expression? expr)
       (scalar-type? param)
       (memq (scalar-base param) '(integer float))
       (not (and (eq? op '**) (eq? (scalar-base param) 'float)))))

(define (user-binary-operator op left-expr right-expr env . expected-arg)
  (let ((expected (and (pair? expected-arg) (car expected-arg))))
    (if (or (not (memq op '(+ - * / ** abs mod rem & and or xor
                           = /= < <= > >=)))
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
                           ((and (procedure-value? (car ps))
                                 (let ((p1 (caddr (car (procedure-params (car ps)))))
                                       (p2 (caddr (cadr (procedure-params (car ps)))))
                                       (ret (procedure-return (car ps))))
                                   (and (or (not expected)
                                            (and ret
                                                 (type-name-compatible?
                                                  (type-name expected)
                                                  (type-name ret))))
                                        (or (not left-type)
                                            (type-name-compatible?
                                             (type-name p1) (type-name left-type))
                                            (literal-integer-matches-scalar?
                                             left-expr p1 op))
                                        (or (not right-type)
                                            (type-name-compatible?
                                             (type-name p2) (type-name right-type))
                                            (literal-integer-matches-scalar?
                                             right-expr p2 op)))))
                            (loop (cdr ps) (cons (car ps) acc)))
                           (else (loop (cdr ps) acc))))))
                 (if (null? matching)
                     #f
                     (let ((chosen
                            (let ((complete
                                   (let loop ((ps matching) (acc '()))
                                     (cond ((null? ps) (reverse acc))
                                           ((procedure-forward? (car ps))
                                            (loop (cdr ps) acc))
                                           (else
                                            (loop (cdr ps)
                                                  (cons (car ps) acc)))))))
                              (if (null? complete)
                                  (car matching)
                                  (choose-complete-procedure complete)))))
                       (list 'operator-result
                             (eval-procedure-call
                              chosen
                              (list (list 'pos left-expr)
                                    (list 'pos right-expr))
                              env))))))))))

(define (expected-array-index-low type env)
  (let* ((dims (array-type-dims type))
         (d (car dims))
         (low (cadr d))
         (index-type (and (symbol? (car d))
                          (lookup-type (car d) env))))
    (cond
      ((and low) low)
      ((and index-type (scalar-type? index-type) (scalar-low index-type))
       (scalar-low index-type))
      ((and index-type (enum-type? index-type))
       (make-enum-value index-type (enum-low index-type)))
      (else 1))))

(define (concat-operand-value expr expected env)
  (cond
    ((string-type? expected)
     (if (aggregate-expression? expr)
         (eval-expr-typed expr env expected)
         (eval-expr expr env)))
    ((array-type? expected)
     (cond
       ((aggregate-expression? expr)
        (eval-expr-typed expr env expected))
       ((and (pair? expr) (eq? (car expr) 'string))
        (let ((value (eval-expr-typed expr env #f)))
          (if (and (string? value) (character-array-type? expected))
              (string->character-array expected value)
              value)))
       (else
        (let ((value (eval-expr-typed expr env expected)))
          (if (and (string? value) (character-array-type? expected))
              (string->character-array expected value)
              value)))))
    (else (eval-expr expr env))))

(define (concat-array-expected expected left right env)
  (let* ((elem-type (array-element-type expected))
         (array-operand? (lambda (value)
                           (and (array-value? value)
                                (not (type-accepts? elem-type value)))))
         (left-array? (array-operand? left))
         (right-array? (array-operand? right))
         (lelems (if left-array?
                     (array-value-elems left)
                     (vector left)))
         (relems (if right-array?
                     (array-value-elems right)
                     (vector right)))
         (lcount (vector-length lelems))
         (rcount (vector-length relems))
         (total (+ lcount rcount))
         (dims0 (array-type-dims expected))
         (expected-bounded
          (and (pair? dims0) (dim-bounded? (car dims0))))
         (preferred-low (expected-array-index-low expected env))
         (low (cond
                (expected-bounded preferred-low)
                (left-array?
                 (if (> lcount 0)
                     (array-value-low left)
                     (if right-array?
                         (array-value-low right)
                         preferred-low)))
                (else preferred-low)))
         (index-type (let ((d (car dims0)))
                       (and (symbol? (car d))
                            (lookup-type (car d) env))))
         (high (if (and (= total 0) left-array? right-array?)
                   (array-value-high right)
                   (advance-dimension-bound index-type low (- total 1))))
         (dims (list (list (array-index-name expected) low high #t)))
         (result-type
          (make-array-type-dims
           (type-name expected) (array-index-name expected)
           low high elem-type (array-base-name expected) dims))
         (result (make-vector total)))
    (let loop ((i 0))
      (when (< i lcount)
        (vector-set! result i (vector-ref lelems i))
        (loop (+ i 1))))
    (let loop ((i 0))
      (when (< i rcount)
        (vector-set! result (+ lcount i) (vector-ref relems i))
        (loop (+ i 1))))
    (make-array-value-dims result-type dims result)))

(define (eval-concat-expected expected left-expr right-expr env)
  (let ((left (concat-operand-value left-expr expected env))
        (right (concat-operand-value right-expr expected env)))
    (if (string-type? expected)
        (concat-values left right)
        (concat-array-expected expected left right env))))

;; ---------------------------------------------------------------------------
;;; Predefined and user-defined equality for composite types
;; ---------------------------------------------------------------------------

(define (procedure-completed-value? proc)
  (and (procedure-value? proc)
       (not (procedure-forward? proc))))

(define (primitive-equality-procedure type-name)
  (let* ((all (primitive-procedures-of-type type-name '=))
         (complete (let loop ((ps all) (acc '()))
                     (cond ((null? ps) (reverse acc))
                           ((procedure-completed-value? (car ps))
                            (loop (cdr ps) (cons (car ps) acc)))
                           (else (loop (cdr ps) acc))))))
    (if (null? complete)
        #f
        (let ((explicit (let loop ((ps complete) (acc '()))
                          (cond ((null? ps) (reverse acc))
                                ((not (derived-procedure? (car ps)))
                                 (loop (cdr ps) (cons (car ps) acc)))
                                (else (loop (cdr ps) acc))))))
          (car (if (null? explicit) complete explicit))))))

(define (call-procedure-with-values proc values env)
  (let* ((temp-frame (make-frame))
         (names
          (let loop ((vs values) (i 0) (acc '()))
            (if (null? vs)
                (reverse acc)
                (let ((sym (string->symbol
                            (string-append " __eqtmp" (number->string i)))))
                  (define-object! sym (make-cell #f #f (car vs))
                                  (list temp-frame))
                  (loop (cdr vs) (+ i 1) (cons sym acc)))))))
    (eval-procedure-call
     proc
     (map (lambda (sym) (list 'pos (list 'name sym))) names)
     (cons temp-frame env))))

(define (equality-value-dynamic-type value)
  (cond
    ((record-value? value) (record-value-type value))
    ((array-value? value) (array-value-type value))
    ((enum-value? value) (enum-value-type value))
    ((access-value? value) (access-value-type value))
    ((imaginary-value? value) (imaginary-value-type value))
    ((random-generator? value) (random-generator-type value))
    ((random-state? value) (random-state-type value))
    (else #f)))

(define (equality-type-names expr value env)
  (let* ((dynamic (equality-value-dynamic-type value))
         (static (guard (e (#t #f))
                   (infer-expression-type expr env)))
         (names '()))
    (for-each
     (lambda (type)
       (when (and (pair? type) (symbol? (type-name type)))
         (unless (memq (type-name type) names)
           (set! names (cons (type-name type) names)))))
     (list dynamic static))
    names))

(define (equality-candidate-procedures op type-names env)
  (let ((result '()))
    (define (add procs)
      (for-each
       (lambda (proc)
         (when (and (procedure-value? proc)
                    (not (builtin? proc))
                    (not (operator-rename-to-predefined? proc))
                    (not (procedure-forward? proc))
                    (= (length (procedure-params proc)) 2)
                    (not (memq proc result)))
           (set! result (cons proc result))))
       procs))
    (for-each
     (lambda (type-name)
       (add (primitive-procedures-of-type type-name op))
       (when (eq? op '/=)
         (add (primitive-procedures-of-type type-name '=))))
     type-names)
    (let ((visible (guard (e (#t #f)) (lookup-proc op env))))
      (when visible
        (add (cond ((overload-set? visible) (overload-set-procs visible))
                   ((procedure-value? visible) (list visible))
                   (else '())))))
    (when (eq? op '/=)
      (let ((visible (guard (e (#t #f)) (lookup-proc '= env))))
        (when visible
          (add (cond ((overload-set? visible) (overload-set-procs visible))
                     ((procedure-value? visible) (list visible))
                     (else '()))))))
    result))

(define (equality-procedure-applicable? proc left right type-names)
  (and (procedure-value? proc)
       (= (length (procedure-params proc)) 2)
       (let ((p1 (caddr (car (procedure-params proc))))
             (p2 (caddr (cadr (procedure-params proc)))))
         (and (type-accepts? p1 left)
              (type-accepts? p2 right)
              (or (null? type-names)
                  (let ((n1 (type-name p1))
                        (n2 (type-name p2)))
                    (or (and (memq n1 type-names)
                             (memq n2 type-names))
                        (and (class-wide-type? p1)
                             (class-wide-type? p2)))))))))

(define (equality-type-name-score proc type-names)
  (let ((p1 (caddr (car (procedure-params proc))))
        (p2 (caddr (cadr (procedure-params proc)))))
    (+ (if (memq (type-name p1) type-names) 100 0)
       (if (memq (type-name p2) type-names) 100 0)
       (if (procedure-primitive? proc) 20 0)
       (if (not (derived-procedure? proc)) 5 0))))

(define (find-user-equality-procedure op type-names left right env)
  (let* ((candidates (equality-candidate-procedures op type-names env))
         (matching
          (let loop ((ps candidates) (acc '()))
            (cond ((null? ps) (reverse acc))
                  ((and (eq? (procedure-name (car ps)) op)
                        (equality-procedure-applicable?
                         (car ps) left right type-names))
                   (loop (cdr ps) (cons (car ps) acc)))
                  (else (loop (cdr ps) acc)))))
         (scored (map (lambda (p)
                        (cons (equality-type-name-score p type-names) p))
                      matching))
         (best (and (pair? scored) (apply max (map car scored)))))
    (let loop ((ss scored))
      (cond ((null? ss) #f)
            ((= (car (car ss)) best) (cdar ss))
            (else (loop (cdr ss)))))))

(define (record-component-type type field-name)
  (let ((field (assq field-name (record-fields type))))
    (and field
         (>= (length field) 2)
         (cadr field))))

(define (component-predefined-equality type a b env)
  (if (and (pair? type)
           (or (record-type? type) (class-wide-type? type)))
      (let* ((target-type
              (if (class-wide-type? type)
                  (and (record-value? a) (record-value-type a))
                  type))
             (proc (and target-type
                        (primitive-equality-procedure
                         (type-name target-type)))))
        (if proc
            (call-procedure-with-values proc (list a b) env)
            (predefined-equality? a b env)))
      (predefined-equality? a b env)))

(define (predefined-equality? a b env)
  (cond
    ((and (record-value? a) (record-value? b))
     (let* ((type (record-value-type a))
            (fields (record-value-fields a)))
       (let loop ((fs fields))
         (cond
           ((null? fs) #t)
           (else
            (let* ((name (caar fs))
                   (other (assq name (record-value-fields b))))
              (if (not other)
                  (loop (cdr fs))
                  (let ((ftype (record-component-type type name))
                        (va (location-get (cdar fs)))
                        (vb (location-get (cdr other))))
                    (if (component-predefined-equality ftype va vb env)
                        (loop (cdr fs))
                        #f)))))))))
    ((and (array-value? a) (array-value? b))
     (let* ((ea (array-value-elems a))
            (eb (array-value-elems b))
            (da (array-value-dims a))
            (db (array-value-dims b))
            (n (vector-length ea))
            (elem-type (array-element-type (array-value-type a))))
       (and (= (length da) (length db))
            (= n (vector-length eb))
            (or (= n 0)
                (let shape ((da da) (db db))
                  (cond ((null? da) #t)
                        ((not (= (dim-count (car da)) (dim-count (car db)))) #f)
                        (else (shape (cdr da) (cdr db))))))
            (let loop ((i 0))
              (cond ((>= i n) #t)
                    ((component-predefined-equality
                      elem-type (vector-ref ea i) (vector-ref eb i) env)
                     (loop (+ i 1)))
                    (else #f))))))
    (else (value-equal? a b))))

(define (eval-equality-operator op left-expr right-expr env)
  (let* ((operands (binary-operands left-expr right-expr env))
         (left0 (car operands))
         (right0 (cadr operands))
         (left (cond
                 ((and (char? left0) (enum-value? right0))
                  (enum-char-value (enum-value-type right0) left0))
                 ((and (string? left0) (array-value? right0)
                       (character-array-type?
                        (array-value-type right0)))
                  (string->character-array
                   (array-value-type right0) left0))
                 (else left0)))
         (right (cond
                  ((and (enum-value? left0) (char? right0))
                   (enum-char-value (enum-value-type left0) right0))
                  ((and (array-value? left0) (string? right0)
                        (character-array-type?
                         (array-value-type left0)))
                   (string->character-array
                    (array-value-type left0) right0))
                  (else right0)))
         (left-types (equality-type-names left-expr left env))
         (right-types (equality-type-names right-expr right env))
         (type-names
          (let loop ((ns (append left-types right-types)) (acc '()))
            (cond ((null? ns) (reverse acc))
                  ((memq (car ns) acc) (loop (cdr ns) acc))
                  (else (loop (cdr ns) (cons (car ns) acc)))))))
    (if (eq? op '=)
        (let ((proc (find-user-equality-procedure
                     '= type-names left right env)))
          (if proc
              (if (call-procedure-with-values proc (list left right) env)
                  #t #f)
              (if (predefined-equality? left right env) #t #f)))
        (let ((neq-proc (find-user-equality-procedure
                         '/= type-names left right env)))
          (if neq-proc
              (if (call-procedure-with-values neq-proc
                                              (list left right) env)
                  #t #f)
              (let ((eq-proc (find-user-equality-procedure
                              '= type-names left right env)))
                (if eq-proc
                    (if (call-procedure-with-values eq-proc
                                                    (list left right) env)
                        #f #t)
                    (if (predefined-equality? left right env) #f #t))))))))

(define (eval-binary-default op left-expr right-expr env . expected-arg)
  (let ((expected (and (pair? expected-arg) (car expected-arg))))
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
    ((= /=)
     (eval-equality-operator op left-expr right-expr env))
    (else
     (let ((user (user-binary-operator op left-expr right-expr env
                                       expected)))
       (if user
           (cadr user)
     (if (and (eq? op '&) expected (container-vector-type? expected))
         (container-concat-values expected
                                  (eval-expr left-expr env)
                                  (eval-expr right-expr env))
     (if (and (eq? op '&) expected
              (or (array-type? expected) (string-type? expected)))
         (eval-concat-expected expected left-expr right-expr env)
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
       (let ((set-result (if (memq op '(- and or xor))
                             (container-set-binary-op op left right)
                             #f)))
         (if set-result
             set-result
             (case op
         ((+) (arith-add left right))
         ((-) (if (and (character-set-value? left)
                       (character-set-value? right))
                  (character-set-binary 'difference left right)
                  (arith-sub left right)))
         ((*)
          (cond ((and (numeric-real? left)
                      (not (numeric-real? right))
                      (not (complex-value? right))
                      (not (imaginary-value? right)))
                 (replicate-value left right))
                ((and (not (numeric-real? left))
                      (numeric-real? right)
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
          (let ((mod (and (exact-integer-value? left)
                          (exact-integer-value? right)
                          (binary-modular-modulus
                           expected left-expr right-expr env))))
            (if mod
                (modulo (bitwise-integer-op 'and left right) mod)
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
                                 (display-to-string right))))))))
         ((or)
          (let ((mod (and (exact-integer-value? left)
                          (exact-integer-value? right)
                          (binary-modular-modulus
                           expected left-expr right-expr env))))
            (if mod
                (modulo (bitwise-integer-op 'or left right) mod)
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
                                 (display-to-string right))))))))
         ((xor)
          (let ((mod (and (exact-integer-value? left)
                          (exact-integer-value? right)
                          (binary-modular-modulus
                           expected left-expr right-expr env))))
            (if mod
                (modulo (bitwise-integer-op 'xor left right) mod)
                (cond ((and (character-set-value? left)
                            (character-set-value? right))
                       (character-set-binary 'xor left right))
                      ((and (boolean-value? left) (boolean-value? right))
                       (if (eq? left right) #f #t))
                      ((and (boolean-array? left) (boolean-array? right))
                       (boolean-array-map left right
                                          (lambda (a b) (if (eq? a b) #f #t))))
                      (else (ada-internal-error "xor requires booleans"))))))
         (else (ada-internal-error "unknown binary operator"))))))))))))))

(define (inferred-fixed-type expr env)
  (let ((type (guard (e (#t #f))
                 (infer-expression-type expr env))))
    (and (fixed-scalar-type? type) type)))

(define (matching-fixed-comparison-type left-expr right-expr env)
  (let ((left-type (inferred-fixed-type left-expr env))
        (right-type (inferred-fixed-type right-expr env)))
    (and left-type right-type
         (eq? (type-name left-type) (type-name right-type))
         left-type)))

(define (calendar-operator-proc op left-expr right-expr env expected)
  (let ((expected-name (and (pair? expected) (type-name expected))))
    (if (and expected-name
             (scalar-type? expected)
             (not (memq expected-name
                        '(ada.calendar.time duration
                          ada.calendar.arithmetic.day_count
                          ada.calendar.arithmetic.leap_seconds_count)))
             (not (eq? (scalar-base expected) 'boolean)))
        #f
  (let* ((left-type (guard (e (#t #f))
                      (infer-expression-type left-expr env)))
         (right-type (guard (e (#t #f))
                       (infer-expression-type right-expr env)))
         (left-name (and (pair? left-type) (type-name left-type)))
         (right-name (and (pair? right-type) (type-name right-type)))
         (time? (lambda (name) (eq? name 'ada.calendar.time)))
         (day-count? (lambda (name)
                       (eq? name 'ada.calendar.arithmetic.day_count)))
         (package-proc
          (lambda (package-name)
            (let* ((frame (find-package-frame package-name))
                   (entry (and frame (frame-lookup-entry frame 2 op))))
              (and entry (cdr entry))))))
    (and (memq op '(+ -))
         (cond
           ((or (day-count? left-name) (day-count? right-name))
            (package-proc 'ada.calendar.arithmetic))
           ((or (time? left-name) (time? right-name))
            (if (and (eq? op '-)
                     (time? left-name) (time? right-name)
                     (pair? expected)
                     (eq? (type-name expected)
                          'ada.calendar.arithmetic.day_count))
                (package-proc 'ada.calendar.arithmetic)
                (package-proc 'ada.calendar)))
           (else #f)))))))

(define (eval-binary op left-expr right-expr env . expected-arg)
  (let* ((expected (and (pair? expected-arg) (car expected-arg)))
         (calendar-proc (and (memq op '(+ -))
                             (calendar-operator-proc
                              op left-expr right-expr env expected))))
    (if calendar-proc
        (eval-procedure-call
         calendar-proc
         (list (list 'pos left-expr) (list 'pos right-expr))
         env)
        (if (and (memq op '(< <= > >= = /=))
                 (not (and expected (eq? (type-name expected) 'boolean))))
            (let ((fixed-type
                   (matching-fixed-comparison-type left-expr right-expr env)))
              (if fixed-type
                  (let ((left (eval-expr-typed left-expr env fixed-type))
                        (right (eval-expr-typed right-expr env fixed-type)))
                    (case op
                      ((=) (if (value-equal? left right) #t #f))
                      ((/=) (if (value-equal? left right) #f #t))
                      ((<) (compare-values left right <))
                      ((>) (compare-values left right >))
                      ((<=) (compare-values left right <=))
                      ((>=) (compare-values left right >=))
                      (else (ada-internal-error "unknown comparison operator"))))
                  (eval-binary-default op left-expr right-expr env expected)))
            (eval-binary-default op left-expr right-expr env expected)))))

(define (numeric-pair a b)
  (and (numeric-real? a) (numeric-real? b)))

(define (complex-operand? value)
  (or (complex-value? value) (imaginary-value? value)))

(define (arith-add a b)
  (cond ((or (complex-operand? a) (complex-operand? b))
         (complex-binary-op '+ (complex-safe-number a) (complex-safe-number b)))
        ((and (exact-integer-value? a) (exact-integer-value? b)) (+ a b))
        ((and (exact-rational-operand? a) (exact-rational-operand? b))
         (exact-rational-add (as-exact-rational a) (as-exact-rational b)))
        ((numeric-pair a b) (+ (asan-flonum a) (asan-flonum b)))
        (else (ada-internal-error "+ requires numbers"))))
(define (arith-sub a b)
  (cond ((or (complex-operand? a) (complex-operand? b))
         (complex-binary-op '- (complex-safe-number a) (complex-safe-number b)))
        ((and (exact-integer-value? a) (exact-integer-value? b)) (- a b))
        ((and (exact-rational-operand? a) (exact-rational-operand? b))
         (exact-rational-sub (as-exact-rational a) (as-exact-rational b)))
        ((numeric-pair a b) (- (asan-flonum a) (asan-flonum b)))
        (else (ada-internal-error "- requires numbers"))))
(define (arith-mul a b)
  (cond ((or (complex-operand? a) (complex-operand? b))
         (complex-binary-op '* (complex-safe-number a) (complex-safe-number b)))
        ((and (exact-integer-value? a) (exact-integer-value? b)) (* a b))
        ((and (exact-rational-operand? a) (exact-rational-operand? b))
         (exact-rational-mul (as-exact-rational a) (as-exact-rational b)))
        ((numeric-pair a b) (* (asan-flonum a) (asan-flonum b)))
        (else (ada-internal-error "* requires numbers"))))
(define (arith-div a b)
  (cond ((or (complex-operand? a) (complex-operand? b))
         (complex-binary-op '/ (complex-safe-number a) (complex-safe-number b)))
        ((and (exact-integer-value? a) (exact-integer-value? b))
         (if (= b 0)
             (raise-constraint! "division by zero")
             (quotient a b)))
        ((and (exact-rational-operand? a) (exact-rational-operand? b))
         (let ((br (as-exact-rational b)))
           (if (exact-rational-zero? br)
               (raise-constraint! "division by zero")
               (exact-rational-div (as-exact-rational a) br))))
        ((numeric-pair a b)
         (let ((fb (asan-flonum b)))
           (if (= fb 0.0)
               (raise-constraint! "division by zero")
               (/ (asan-flonum a) fb))))
        (else (ada-internal-error "/ requires numbers"))))
(define (arith-pow a b)
  (cond ((or (complex-operand? a) (complex-operand? b))
         (complex-binary-op '** (complex-safe-number a) (complex-safe-number b)))
        ((and (exact-integer-value? a) (exact-integer-value? b) (>= b 0))
         (expt a b))
        ((and (exact-integer-value? a) (exact-integer-value? b) (< b 0))
         (raise-constraint! "negative exponent for integer base"))
        ((and (exact-rational-operand? a) (exact-integer-value? b))
         (let ((ar (as-exact-rational a)))
           (if (and (< b 0) (exact-rational-zero? ar))
               (raise-constraint! "zero ** negative exponent")
               (exact-rational-pow ar b))))
        ((and (numeric-real? a) (numeric-real? b))
         (let ((fa (asan-flonum a))
               (fb (asan-flonum b)))
           (cond
             ((and (exact-integer-value? b) (< fa 0.0))
              (if (= fa 0.0)
                  (raise-constraint! "zero ** negative exponent")
                  (expt fa b)))
             ((or (flonum-value? a) (flonum-value? b)
                  (exact-rational? a) (exact-rational? b))
              (math-pow fa fb))
             (else (expt fa fb)))))
        (else (ada-internal-error "** requires numbers"))))
(define (arith-mod a b)
  (if (and (exact-integer-value? a) (exact-integer-value? b))
      (if (= b 0) (raise-constraint! "mod by zero") (modulo a b))
      (ada-internal-error "mod requires integers")))
(define (arith-rem a b)
  (if (and (exact-integer-value? a) (exact-integer-value? b))
      (if (= b 0) (raise-constraint! "rem by zero") (remainder a b))
      (ada-internal-error "rem requires integers")))

(define (concat-arrays a b . preferred-low-arg)
  (let* ((preferred-low (and (pair? preferred-low-arg)
                             (car preferred-low-arg)))
         (a-array (array-value? a))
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
         (index-name (if type (array-index-name type) 'integer))
         (base-name (if type (array-base-name type) 'anonymous))
         (type-low (let ((dims (and type (array-type-dims type))))
                     (and (pair? dims) (cadr (car dims)))))
         (index-low (or preferred-low type-low 1))
         (left-nonnull (and a-array (> a-count 0)))
         (right-nonnull (and b-array (> b-count 0)))
         (low (cond
                ((not a-array) index-low)
                (left-nonnull (array-value-low a))
                (b-array (array-value-low b))
                (else index-low)))
         (high (if (and (= total 0) a-array b-array)
                   (array-value-high b)
                   (if (and (number? low)) (+ low (- total 1)) total)))
         (result-type
          (make-array-type-base
           (if type (type-name type) (fresh-anonymous-type-name))
           index-name low high elem-type base-name))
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
    (make-array-value result-type low high result)))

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

(define (string-concat-preserving-bounds a b . chars?)
  (let* ((sa (cond ((string? a) a) ((char? a) (string a)) (else "")))
         (sb (cond ((string? b) b) ((char? b) (string b)) (else "")))
         (na (string-length sa))
         (nb (string-length sb))
         (total (+ na nb))
         (result (string-append sa sb))
         (low (cond
                ((> na 0)
                 (if (string? a) (string-lower-bound a) 1))
                ((> nb 0)
                 (if (string? b) (string-lower-bound b) 1))
                ((string? b) (string-lower-bound b))
                ((string? a) (string-lower-bound a))
                (else 1)))
         (high (if (= total 0)
                   (cond
                     ((string? b) (string-upper-bound b))
                     ((string? a) (string-upper-bound a))
                     (else (+ low -1)))
                   (+ low total -1))))
    (register-string-lower-bound! result low)
    (register-string-upper-bound! result high)
    result))

(define (concat-values a b . low-arg)
  (let ((preferred-low (and (pair? low-arg) (car low-arg))))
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
    ((and (string? a) (string? b))
     (string-concat-preserving-bounds a b))
        ((and (string? a) (char? b))
         (string-concat-preserving-bounds a b))
        ((and (char? a) (string? b))
         (string-concat-preserving-bounds a b))
        ((and (char? a) (char? b))
         (string-concat-preserving-bounds (string a) (string b)))
        ((and (array-value? a) (array-value? b))
         (concat-arrays a b preferred-low))
        ((and (array-value? a) (not (array-value? b)))
         (concat-arrays a b preferred-low))
        ((and (not (array-value? a)) (array-value? b))
         (concat-arrays a b preferred-low))
        ((and (not (array-value? a)) (not (array-value? b)))
         (concat-arrays a b preferred-low))
        (else (ada-internal-error "& requires strings, characters or arrays")))))

;; ---------------------------------------------------------------------------
;;; Lvalues
;; ---------------------------------------------------------------------------

(define (copy-string-with-bounds s)
  (let ((copy (string-copy s)))
    (register-string-lower-bound! copy (string-lower-bound s))
    (register-string-upper-bound! copy (string-upper-bound s))
    copy))

(define (location-of-object expr env)
  "Return the location of EXPR if it denotes an existing object, else #f."
  (cond
    ((and (pair? expr) (eq? (car expr) 'name))
     (lookup-object (cadr expr) env))
    ((and (pair? expr) (eq? (car expr) 'select))
     (let ((full (dotted-name expr)))
       (or (and full (lookup-object full env))
           (let ((base-location
                  (guard (e (#t #f))
                    (location-of-object (cadr expr) env))))
             (cond
               ((and base-location
                     (record-value? (location-get base-location)))
                (let* ((field (record-field-location
                               (location-get base-location)
                               (caddr expr)))
                       (mutable (location-mutable? base-location)))
                  (make-location
                   (location-type field) mutable
                   (lambda () (location-get field))
                   (lambda (v) (location-set! field v))
                   (list 'field (location-identity base-location)
                         (caddr expr)))))
               ((and base-location
                     (access-value? (location-get base-location)))
                #f)
               (else
                (let ((suffix (and full (symbol-last-suffix full))))
                  (or (and suffix (lookup-object suffix env))
                      (and suffix
                           (guard (e (#t #f))
                             (let ((base (eval-expr (cadr expr) env)))
                               (and (record-value? base)
                                    (record-field-location
                                     base (caddr expr))))))))))))))
    ((and (pair? expr) (eq? (car expr) 'apply))
     (let* ((base-expr (cadr expr))
            (args (caddr expr))
            (full (and (pair? base-expr)
                       (memq (car base-expr) '(name select))
                       (dotted-name base-expr)))
            (callable (and full
                           (not (lookup-object full env))
                           (procedure-may-return-implicit-deref?
                            (lookup-proc full env)))))
       (if callable
           (let ((call-value (eval-expr expr env)))
             (and (record-value? call-value)
                  (record-implicit-dereference-location call-value)))
           (guard (e (#t #f))
             (let* ((base (eval-expr base-expr env))
                    (base-location (location-of-object base-expr env)))
               (and base-location
              (let ((values (eval-positional-values args env))
                    (mutable (location-mutable? base-location))
                    (nested? (and (pair? base-expr)
                                  (eq? (car base-expr) 'apply))))
                (cond
                  ((array-value? base)
                   (let ((inner (array-lvalue base values mutable)))
                     (if base-location
                         (make-location
                          (location-type inner) mutable
                          (lambda ()
                            (let ((current (location-get base-location)))
                              (if (array-value? current)
                                  (location-get
                                   (array-lvalue current values mutable))
                                  (location-get inner))))
                          (lambda (v)
                            (let* ((current (location-get base-location))
                                   (copy (copy-value current))
                                   (loc (array-lvalue copy values mutable)))
                              (location-set! loc v)
                              (location-set! base-location copy)))
                          (list 'index (location-identity base-location)
                                values))
                         inner)))
                  ((string? base)
                   (if (not (= (length values) 1))
                       #f
                       (let* ((index (car values))
                              (base-type (and base-location
                                              (location-type base-location)))
                              (inner (string-lvalue base index mutable env
                                                    base-type)))
                         (if base-location
                             (make-location
                              (location-type inner) mutable
                              (lambda ()
                                (let ((current (location-get base-location)))
                                  (if (string? current)
                                      (location-get
                                       (string-lvalue current index
                                                      mutable env base-type))
                                      (location-get inner))))
                              (lambda (v)
                                (let* ((current (location-get base-location))
                                       (copy (copy-string-with-bounds current))
                                       (loc (string-lvalue copy index
                                                           mutable env
                                                           base-type)))
                                  (location-set! loc v)
                                  (location-set! base-location copy)))
                              (list 'string-index
                                    (location-identity base-location)
                                    index))
                             inner))))
                  (else #f)))))))))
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
          (if (and (not (= count 0))
                   (or (< slice-low low) (> slice-high high)))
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

(define (string-lvalue base index mutable env . type-arg)
  (let* ((string-type (and (pair? type-arg) (car type-arg)))
         (string-name (and (pair? string-type)
                           (string-type? string-type)
                           (type-name string-type)))
         (char-type
          (cond
            ((memq string-name
                   '(wide_string wide_character_sequence
                     wide_fixed wide_bounded))
             (lookup-type 'wide_character env))
            ((memq string-name
                   '(wide_wide_string wide_wide_character_sequence
                     wide_wide_fixed wide_wide_bounded))
             (lookup-type 'wide_wide_character env))
            (else (lookup-type 'character env))))
         (lb (string-lower-bound base))
         (last (+ lb (string-length base) -1)))
    (if (and (pair? index) (eq? (car index) 'range))
        (let* ((slice-low (cadr index))
               (slice-high (caddr index))
               (count (max 0 (+ (- slice-high slice-low) 1))))
          (if (and (not (= count 0))
                   (or (< slice-low lb) (> slice-high last)))
              (raise-constraint! "string slice out of range"))
          (make-location
           (make-string-type (or string-name 'string)
                             slice-low (+ slice-low count -1))
           mutable
           (lambda ()
             (let ((result
                    (if (= count 0)
                        ""
                        (substring base (- slice-low lb)
                                   (+ (- slice-low lb) count)))))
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

(define (lvalue-record-return-type type)
  (cond
    ((record-type? type) type)
    ((access-type? type)
     (let ((designated (access-type-designated type)))
       (and (record-type? designated) designated)))
    (else #f)))

(define (lvalue-field-type-for-proc proc field-name)
  (let* ((ret (and (procedure-value? proc) (procedure-return proc)))
         (rtype (and ret (lvalue-record-return-type ret)))
         (field (and rtype (assq field-name (record-fields rtype)))))
    (and field (pair? (cdr field)) (cadr field))))

(define (rhs-compatible-with-field-type? field-type rhs env)
  (cond
    ((not rhs) #t)
    ((and (pair? rhs) (eq? (car rhs) 'new))
     (and (access-type? field-type)
          (let ((designated (access-type-designated field-type))
                (allocated (guard (e (#t #f))
                             (resolve-type-spec (cadr rhs) env))))
            (and designated allocated
                 (or (eq? (type-name designated) (type-name allocated))
                     (and (scalar-type? designated) (scalar-type? allocated)
                          (eq? (scalar-base designated)
                               (scalar-base allocated)))
                     (and (record-type? designated) (record-type? allocated)
                          (record-same-components? designated allocated)))))))
    (else
     (let ((rhs-type (guard (e (#t #f))
                       (infer-expression-type rhs env))))
       (if (not rhs-type)
           #t
           (overload-result-type-compatible? field-type rhs-type))))))

(define (select-lvalue-field-overload base-expr field-name rhs env)
  (let* ((full (and (pair? base-expr)
                    (or (eq? (car base-expr) 'name)
                        (eq? (car base-expr) 'select))
                    (dotted-name base-expr)))
         (proc (and full (lookup-proc full env))))
    (and (overload-set? proc)
         (let loop ((ps (overload-set-procs proc)) (acc '()))
           (cond
             ((null? ps)
              (cond ((null? acc) #f)
                    ((null? (cdr acc)) (car acc))
                    (else #f)))
             (else
              (let ((ftype (lvalue-field-type-for-proc (car ps) field-name)))
                (if (and ftype
                         (rhs-compatible-with-field-type? ftype rhs env))
                    (loop (cdr ps) (cons (car ps) acc))
                    (loop (cdr ps) acc)))))))))

(define (eval-lvalue expr env)
  (cond
    ((and (pair? expr) (eq? (car expr) 'pref-location))
     (cadr expr))
    ((and (pair? expr) (eq? (car expr) 'pref-access))
     (let ((value (cadr expr)))
       (make-location (access-value-type value) #t
                      (lambda () value)
                      (lambda (new-value) (set! value new-value)))))
    ((and (pair? expr) (eq? (car expr) 'name))
     (let ((location (lookup-object (cadr expr) env)))
       (or location
           (ada-internal-error
            (string-append "assignment to undeclared "
                           (symbol->string (cadr expr)))))))
    ((and (pair? expr) (eq? (car expr) 'qualified))
     (let* ((mark (cadr expr))
            (type (eval-attribute-base mark env))
            (inner (caddr expr))
            (inner-location
             (and (pair? inner)
                  (memq (car inner) '(name select))
                  (guard (e (#t #f)) (eval-lvalue inner env)))))
       (if inner-location
           (make-location
            type (location-mutable? inner-location)
            (lambda ()
              (require-type type (location-get inner-location)
                            "qualified expression"))
            (lambda (value)
              (let ((checked
                     (require-type type value "qualified expression")))
                (location-set! inner-location
                               (require-type (location-type inner-location)
                                             checked
                                             "qualified expression")))))
           (let ((value (copy-value (eval-expr-typed inner env type))))
             (make-location type #t
                            (lambda () value)
                            (lambda (new-value)
                              (set! value new-value)))))))
    ((and (pair? expr) (eq? (car expr) 'attr)
          (eq? (caddr expr) 'class)
          (pair? (cadddr expr)))
     (let* ((mark (cadr expr))
            (base0 (eval-attribute-base mark env))
            (cw (cond
                  ((class-wide-type? base0) base0)
                  ((and (pair? base0)
                        (or (record-type? base0) (task-type? base0)
                            (private-type? base0)))
                   (make-class-wide-type
                    (symbol-append (type-name base0) "-class") base0))
                  (else #f)))
            (args (cadddr expr))
            (arg-expr (and (= (length args) 1)
                           (eq? (caar args) 'pos)
                           (car (cdar args))))
            (source (and arg-expr
                         (guard (e (#t #f)) (eval-lvalue arg-expr env)))))
       (if (and cw source)
           (let ((base (class-wide-base cw)))
             (define (check-classwide-value! v)
               (when (and (record-value? v)
                          (not (record-is-covered?
                                (record-value-tag v)
                                (type-name base))))
                 (raise-constraint!
                  "class-wide view conversion tag not covered")))
             (make-location
              cw (location-mutable? source)
              (lambda ()
                (let ((value (location-get source)))
                  (check-classwide-value! value)
                  (convert-value cw value env #f)))
              (lambda (value)
                (let ((source-value (location-get source)))
                  (check-classwide-value! source-value)
                  (check-classwide-value! value)
                  (location-set! source value)))))
           (ada-internal-error "class-wide conversion is not assignable"))))
    ((and (pair? expr) (eq? (car expr) 'select))
     (or (location-of-object expr env)
         (let* ((base-expr (cadr expr))
                (selected (and (pair? base-expr)
                               (eq? (car base-expr) 'apply)
                               (select-lvalue-field-overload
                                (cadr base-expr) (caddr expr)
                                *assignment-rhs-expr* env)))
                (raw-base (if selected
                              (eval-procedure-call
                               selected (caddr base-expr) env)
                              (eval-expr base-expr env)))
                (base (if (record-value? raw-base)
                          (select-base-with-implicit-deref
                           raw-base (caddr expr))
                          raw-base)))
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
       (cond
         ((and (= (length arg-exprs) 1)
               (or (scalar-type? type) (enum-type? type)))
          (let ((source (eval-lvalue (car arg-exprs) env)))
            (make-location
             type (location-mutable? source)
             (lambda ()
               (require-type type (location-get source) "view conversion"))
             (lambda (value)
               (let ((checked (require-type type value "view conversion")))
                 (location-set! source
                                (require-type (location-type source)
                                              checked
                                              "view conversion")))))))
         ((and (= (length arg-exprs) 1)
               (or (array-type? type) (string-type? type)))
          (let ((source (eval-lvalue (car arg-exprs) env)))
            (make-location
             type (location-mutable? source)
             (lambda ()
               (convert-value type (location-get source) env #f))
             (lambda (value)
               (let ((converted (convert-value type value env #f)))
                 (location-set! source
                                (convert-value (location-type source)
                                               converted env #f)))))))
         ((and (= (length arg-exprs) 1)
               (access-type? type))
          (let ((source (eval-lvalue (car arg-exprs) env)))
            (make-location
             type (location-mutable? source)
             (lambda ()
               (convert-value type (location-get source) env #f))
             (lambda (value)
               (let ((converted (convert-value type value env #f)))
                 (location-set! source
                                (convert-value (location-type source)
                                               converted env #f)))))))
         ((or (not (record-type? type)) (not (= (length arg-exprs) 1)))
           (let ((value (eval-conversion type (caddr expr) env)))
             (ada-internal-error
              (string-append "conversion target is not assignable: "
                             (display-to-string value)))))
         (else
           (let ((source (eval-lvalue (car arg-exprs) env)))
             (define (check-tag! value)
               (when (and (assq (type-name type) *tagged-type-parents*)
                          (not (record-descendant-of?
                                (record-value-tag value)
                                (type-name type))))
                 (raise-constraint!
                  "tagged conversion view tag not covered by target type")))
             (make-location
              type (location-mutable? source)
              (lambda ()
                (let ((value (location-get source)))
                  (if (record-value? value)
                      (begin
                        (check-tag! value)
                        (let ((result
                               (make-record-value-with-constrained
                                type (record-value-fields value)
                                (record-type-constrained? type))))
                          (record-value-set-tag! result (record-value-tag value))
                          result))
                      value)))
              (lambda (value)
                (let ((source-value (location-get source)))
                  (if (and (record-value? source-value) (record-value? value))
                      (begin
                        (check-tag! source-value)
                        (for-each
                         (lambda (entry)
                           (let ((target (assq (car entry)
                                               (record-value-fields source-value))))
                             (when target
                               (location-set! (cdr target)
                                              (copy-value
                                               (location-get (cdr entry)))))))
                         (record-value-fields value)))
                      (begin
                        (if (and (pair? source-value) (record-value? source-value))
                            (check-tag! source-value)
                            #f)
                        (location-set! source value)))))))))))
    ((and (pair? expr) (eq? (car expr) 'apply))
     (or (location-of-object expr env)
         (let ((possible (guard (e (#t 'failed)) (eval-expr expr env))))
           (if (and (not (eq? possible 'failed))
                    (container-reference-value? possible))
               (container-reference-location possible)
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
                        (mutable (if (access-value? raw-base)
                                     #t
                                     (if base-location
                                         (location-mutable? base-location)
                                         #t)))
                        (index (car values)))
                   (cond
                     ((container-vector-value? base)
                      (container-vector-index-location base index))
                     ((array-value? base)
                (let ((inner (array-lvalue base values mutable)))
                  (if (and base-location
                           (not (access-value? raw-base)))
                      (make-location
                       (location-type inner) mutable
                       (lambda ()
                         (let ((current (location-get base-location)))
                           (if (array-value? current)
                               (location-get
                                (array-lvalue current values mutable))
                               (location-get inner))))
                       (lambda (v)
                         (let* ((current (location-get base-location))
                                (copy (copy-value current))
                                (loc (array-lvalue copy values mutable)))
                           (location-set! loc v)
                           (location-set! base-location copy))))
                      inner)))
               ((string? base) (string-lvalue base index mutable env))
               (else
                (ada-internal-error
                 (string-append "indexed target is not an array: "
                                (display-to-string base) " expr="
                                (display-to-string expr)))))))))))
    (else (ada-internal-error
           (string-append "invalid assignment target: "
                          (display-to-string expr))))))

;; ---------------------------------------------------------------------------
;;; Subprograms and calls
;; ---------------------------------------------------------------------------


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

(define (conforming-subtype? formal actual)
  (and (pair? formal) (pair? actual)
       (let ((fb (subtype-ultimate-base formal))
             (ab (subtype-ultimate-base actual)))
         (or (eq? fb ab)
             (and (pair? fb) (pair? ab)
                  (eq? (type-name fb) (type-name ab)))))))

(define (formal-subprogram-profile-matches? formal proc env)
  (and (procedure-value? proc)
       (let* ((formal-params (cadddr formal))
              (formal-ret (car (cddddr formal)))
              (actual-params (procedure-params proc))
              (actual-ret (procedure-return proc))
              (params-match?
               (and (= (length formal-params) (length actual-params))
                    (let loop ((fs formal-params) (ps actual-params))
                      (cond
                        ((null? fs) #t)
                        ((and (pair? (car fs)) (>= (length (car fs)) 3)
                              (pair? (car ps)))
                         (let* ((formal-type
                                 (resolve-type-spec (caddr (car fs)) env))
                                (actual-type (caddr (car ps))))
                           (if (and (eq? (cadr (car fs)) (cadr (car ps)))
                                    (conforming-subtype?
                                     formal-type actual-type))
                               (loop (cdr fs) (cdr ps))
                               #f)))
                        (else #f)))))
              (ret-match?
               (if formal-ret
                   (let ((formal-type (resolve-type-spec formal-ret env)))
                     (and actual-ret
                          (conforming-subtype? formal-type actual-ret)))
                   (not actual-ret))))
         (and params-match? ret-match?))))

(define (resolve-generic-actual-subprogram expr env)
  (let* ((name (generic-actual-subprogram-name expr))
         (suffix (and name (symbol-last-suffix name)))
         (prefixed (and name
                        (prefixed-view-bound-procedure name env))))
    (or prefixed
        (and name (lookup-proc name env))
        (and suffix (lookup-proc suffix env))
        (ada-internal-error
         (string-append "generic subprogram actual not found: "
                        (if name (symbol->string name) "<invalid>"))))))

(define (select-formal-subprogram-actual proc formal env)
  (cond
    ((builtin? proc) proc)
    ((procedure-value? proc)
     (and (formal-subprogram-profile-matches? formal proc env) proc))
    ((overload-set? proc)
     (let loop ((ps (overload-set-procs proc)))
       (cond
         ((null? ps) #f)
         ((and (procedure-value? (car ps))
               (formal-subprogram-profile-matches? formal (car ps) env))
          (car ps))
         (else (loop (cdr ps))))))
    (else #f)))

(define (generic-type-actual-spec spec)
  (cond
    ((and (pair? spec) (eq? (car spec) 'type-ref)) spec)
    ((and (pair? spec) (eq? (car spec) 'generic-actual))
     (let* ((expr (caddr spec))
            (name (cond ((and (pair? expr) (eq? (car expr) 'name))
                         (cadr expr))
                        ((and (pair? expr) (memq (car expr) '(name select)))
                         (dotted-name expr))
                        (else #f))))
       (if name (list 'type-ref name) spec)))
    ((and (pair? spec) (eq? (car spec) 'generic-actual-value))
     (let* ((expr (cadr spec))
            (name (cond ((and (pair? expr) (eq? (car expr) 'name))
                         (cadr expr))
                        ((and (pair? expr) (memq (car expr) '(name select)))
                         (dotted-name expr))
                        (else #f))))
       (if name (list 'type-ref name) spec)))
    (else spec)))

(define (subprogram-instance-from-formals target formals actual-specs env name)
  (let* ((expanded (expand-generic-formals formals))
         (n (length expanded))
         (slots (make-vector n #f)))
    (if (> (length actual-specs) n)
        (ada-internal-error "too many generic actuals"))
    (let loop ((as actual-specs) (pos 0))
      (when (pair? as)
        (let ((spec (car as)))
          (if (and (pair? spec)
                   (eq? (car spec) 'generic-actual)
                   (symbol? (cadr spec)))
              (let find ((i 0))
                (if (>= i n)
                    (ada-internal-error
                     (string-append "unknown generic formal parameter '"
                                    (symbol->string (cadr spec)) "'"))
                    (if (eq? (cadr (list-ref expanded i)) (cadr spec))
                        (begin
                          (vector-set! slots i spec)
                          (loop (cdr as) pos))
                        (find (+ i 1)))))
              (let place ((p pos))
                (cond
                  ((>= p n)
                   (ada-internal-error "too many generic actuals"))
                  ((vector-ref slots p)
                   (place (+ p 1)))
                  (else
                   (vector-set! slots p spec)
                   (loop (cdr as) (+ p 1)))))))))
    (let check ((i 0))
      (if (< i n)
          (let* ((formal (list-ref expanded i))
                 (spec (vector-ref slots i))
                 (default (or (and (eq? (car formal) 'object)
                                   (>= (length formal) 5)
                                   (list-ref formal 4))
                              (and (eq? (car formal) 'subprogram)
                                   (>= (length formal) 6)
                                   (list-ref formal 5)))))
            (if (or spec default)
                (check (+ i 1))
                (ada-internal-error "generic actual count mismatch")))))
    (let* ((clone-env (extend-env (procedure-env target)))
           (subst '()))
      (let loop ((i 0))
        (when (< i n)
          (let* ((formal (list-ref expanded i))
                 (spec (vector-ref slots i))
                 (tag (car formal)))
            (cond
              ((eq? tag 'type)
               (let* ((fname (cadr formal))
                      (actual-type
                       (resolve-type-spec
                        (generic-type-actual-spec spec) env)))
                 (define-type! fname actual-type clone-env)
                 (set! subst (cons (cons fname actual-type) subst))))
              ((eq? tag 'object)
               (let* ((oname (cadr formal))
                      (mode (caddr formal))
                      (type-spec (cadddr formal))
                      (default (and (>= (length formal) 5)
                                    (list-ref formal 4)))
                      (type (resolve-type-spec type-spec clone-env))
                      (missing? (not spec))
                      (actual-expr
                       (if missing?
                           default
                           (generic-actual-expression spec))))
                 (if (memq mode '(out in-out))
                     (define-object! oname (eval-lvalue actual-expr env)
                                     clone-env)
                     (let ((value
                            (copy-value
                             (require-type
                              type
                              (eval-expr-typed
                               actual-expr (if missing? clone-env env) type)
                              (symbol->string oname)))))
                       (when (record-value? value)
                         (record-value-set-constrained! value #t))
                       (register-string-bound-for-type! type value)
                       (define-object! oname
                                       (make-cell type #f value)
                                       clone-env)))))
              ((eq? tag 'subprogram)
               (let* ((default (and (>= (length formal) 6)
                                    (list-ref formal 5)))
                      (expr (cond
                              (spec (generic-actual-expression spec))
                              ((eq? default 'box)
                               (list 'name (cadr formal)))
                              (default (list 'name default))
                              (else (ada-internal-error
                                     "missing generic subprogram actual"))))
                      (raw-proc (resolve-generic-actual-subprogram expr env))
                      (proc (or (select-formal-subprogram-actual
                                 raw-proc formal clone-env)
                                (ada-internal-error
                                 (string-append
                                  "generic actual subprogram for '"
                                  (symbol->string (cadr formal))
                                  "' does not match formal profile"))))
                      (pname (cadr formal))
                      (formal-params (and (>= (length formal) 4)
                                          (list-ref formal 3)))
                      (formal-ret (and (>= (length formal) 5)
                                       (list-ref formal 4)))
                      (resolved-params
                       (if (list? formal-params)
                           (resolve-params formal-params clone-env)
                           '()))
                      (resolved-ret
                       (and formal-ret
                            (resolve-type-spec formal-ret clone-env)))
                      (wrapper
                       (make-procedure pname resolved-params resolved-ret '()
                                       (list 'rename proc) clone-env)))
                 (define-proc! pname wrapper clone-env)))
              (else #t)))
          (loop (+ i 1))))
      (let* ((params (procedure-params target))
             (ret (procedure-return target))
             (proc (make-procedure
                    name
                    (map (lambda (p)
                           (list (car p) (cadr p)
                                 (substitute-type (caddr p) subst)
                                 (cadddr p)))
                         params)
                    (and ret (substitute-type ret subst))
                    (procedure-decls target)
                    (procedure-body target)
                    clone-env)))
        (define-proc! name proc env)))))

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

(define (type-mentions-base? type base-name)
  (cond
    ((not (pair? type)) #f)
    ((eq? (type-name type) base-name) #t)
    ((access-type? type)
     (let ((designated (access-type-designated type)))
       (and designated (type-mentions-base? designated base-name))))
    (else #f)))

(define (derive-type-mentioning type base-name descriptor)
  (cond
    ((not (pair? type)) type)
    ((eq? (type-name type) base-name) descriptor)
    ((access-type? type)
     (let ((designated (access-type-designated type)))
       (if (and designated (type-mentions-base? designated base-name))
           (make-access-type
            (type-name type)
            (derive-type-mentioning designated base-name descriptor)
            (access-type-null-excluding? type))
           type)))
    (else type)))

(define (derive-subprogram proc base param-descriptor ret-descriptor)
  (if (not (procedure-value? proc))
      proc
      (let* ((params (procedure-params proc))
             (ret (procedure-return proc))
             (base-name (type-name base))
             (mentions
              (or (and ret (type-mentions-base? ret base-name))
                  (let loop ((ps params))
                    (cond ((null? ps) #f)
                          ((type-mentions-base? (caddr (car ps)) base-name) #t)
                          (else (loop (cdr ps))))))))
        (if (not mentions)
            #f
            (make-procedure
             (procedure-name proc)
             (map (lambda (p)
                    (list (car p) (cadr p)
                          (derive-type-mentioning
                           (caddr p) base-name param-descriptor)
                          (cadddr p)))
                  params)
             (if (and ret (type-mentions-base? ret base-name))
                 (derive-type-mentioning ret base-name ret-descriptor)
                 ret)
             (procedure-decls proc)
             (procedure-body proc)
             (procedure-env proc))))))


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

(define (compatible-rename-target target params ret)
  (cond
    ((not target) #f)
    ((builtin? target) target)
    ((procedure-value? target)
     (and (procedure-profile-matches? target params ret) target))
    ((overload-set? target)
     (let ((matching
            (let loop ((ps (overload-set-procs target)) (acc '()))
              (cond ((null? ps) (reverse acc))
                    ((or (builtin? (car ps))
                         (and (procedure-value? (car ps))
                              (procedure-profile-matches?
                               (car ps) params ret)))
                     (loop (cdr ps) (cons (car ps) acc)))
                    (else (loop (cdr ps) acc))))))
       (cond ((null? matching) #f)
             ((null? (cdr matching)) (car matching))
             (else (make-overload-set matching)))))
    (else #f)))

(define (predefined-scalar-type-name? name)
  (memq name '(integer natural positive short_integer long_integer
               float short_float long_float duration boolean character
               wide_character wide_wide_character string wide_string
               wide_wide_string)))

(define (operator-primitive-type name params ret)
  (and (memq name '(= /= < <= > >= + - * / ** & and or xor not abs mod rem))
       (let loop ((ps params))
         (cond
           ((null? ps)
            (and ret
                 (let ((n (and (pair? ret) (type-name ret))))
                   (and n (symbol? n)
                        (not (predefined-scalar-type-name? n))
                        n))))
           (else
            (let* ((type (caddr (car ps)))
                   (n (and (pair? type) (type-name type))))
              (if (and n (symbol? n)
                       (not (predefined-scalar-type-name? n)))
                  n
                  (loop (cdr ps)))))))))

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
         (let* ((type-spec (caddr p))
                (resolved (resolve-type-spec type-spec env))
                (resolved
                 (if (and (pair? type-spec)
                          (memq (car type-spec)
                                '(access-spec not-null-spec))
                          (access-type? resolved)
                          (let* ((designated
                                  (access-type-designated resolved)))
                            (and designated
                                 (let ((name (type-name designated)))
                                   (and (symbol? name)
                                        (assq name *tagged-type-parents*))))))
                     (make-access-type
                      (type-name resolved)
                      (access-type-designated resolved) #t)
                     resolved)))
           (list (car p) (cadr p) resolved (cadddr p))))
       params))

(define (array-bounds-exact-match? formal-dims actual-dims)
  (cond
    ((or (null? formal-dims) (null? actual-dims))
     (and (null? formal-dims) (null? actual-dims)))
    ((dim-unbounded? (car formal-dims))
     (array-bounds-exact-match? (cdr formal-dims) (cdr actual-dims)))
    ((not (value-equal? (cadr (car formal-dims))
                        (cadr (car actual-dims))))
     #f)
    ((not (value-equal? (caddr (car formal-dims))
                        (caddr (car actual-dims))))
     #f)
    (else (array-bounds-exact-match? (cdr formal-dims)
                                     (cdr actual-dims)))))

(define (formal-composite-actual-compatible? type value)
  (cond
    ((array-type? type)
     (and (array-value? value)
          (array-bounds-exact-match? (array-type-dims type)
                                     (array-value-dims value))
          (type-accepts? type value)))
    ((record-type? type)
     (and (record-value? value)
          (type-accepts? type value)))
    (else #t)))

(define (perform-argument-copy-outs! copy-outs)
  (for-each
   (lambda (entry)
     (let ((location (car entry))
           (actual-type (cadr entry))
           (formal-cell (caddr entry))
           (name (cadddr entry)))
       (location-set! location
                      (require-type actual-type
                                    (location-get formal-cell)
                                    "out parameter"))))
   copy-outs))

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
    (let loop ((index 0) (copy-outs '()))
      (if (>= index n)
          (reverse copy-outs)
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
                  (make-cell type (if (eq? mode 'in) #f #t)
                             (register-string-bound-for-type!
                              type
                              (require-type
                               type
                               (coerce-record-assignment
                                type
                                (coerce-array-assignment
                                 type
                                 (eval-expr-typed default
                                                  (procedure-env proc) type)
                                 (procedure-env proc)))
                               (symbol->string name))))
                  (list frame))
                 (ada-internal-error
                  (string-append "missing argument for "
                                 (symbol->string name))))
             (loop (+ index 1) copy-outs))
            ((memq mode '(out in-out))
             (let ((location (eval-lvalue arg caller-env)))
               (if (or (scalar-type? type) (enum-type? type)
                       (access-type? type))
                   (let* ((formal-cell
                           (make-cell
                            type #t
                            (if (eq? mode 'in-out)
                                (require-type type (location-get location)
                                              (symbol->string name))
                                (default-value type)))))
                     (define-object! name formal-cell (list frame))
                     (loop (+ index 1)
                           (cons (list location (location-type location)
                                       formal-cell name)
                                 copy-outs)))
                   (let* ((actual-type (location-type location))
                          ;; A distinct descriptor preserves the actual
                          ;; constraints without applying its subtype
                          ;; predicates inside the subprogram body.
                          (view-type (append actual-type '()))
                          (formal-location
                           (make-location
                            view-type #t
                            (lambda () (location-get location))
                            (lambda (v) (location-set! location v))
                            (location-identity location)
                            (location-accessibility location))))
                     (when (not (formal-composite-actual-compatible?
                                 type (location-get location)))
                       (raise-constraint!
                        "actual parameter subtype constraints mismatch"))
                     (define-object! name formal-location (list frame))
                     ;; Out/in-out composite actuals alias storage but are
                     ;; checked against the actual subtype on return.
                     (loop (+ index 1)
                           (cons (list location actual-type
                                       formal-location name)
                                 copy-outs))))))
            (else
             (let* ((raw (eval-expr-typed arg caller-env type))
                    (raw (if (container-reference-value? raw)
                             (location-get (container-reference-location raw))
                             raw))
                    (value (copy-value
                            (require-type type raw
                                          (symbol->string name)))))
               (when (record-value? value)
                 (record-value-set-constrained! value #t))
               (register-string-bound-for-type! type value)
               (define-object! name (make-cell type (if (eq? mode 'in) #f #t) value)
                               (list frame))
               (loop (+ index 1) copy-outs)))))))))

(define (invoke-function-value proc value)
  (cond
    ((builtin? proc) ((builtin-function proc) (list value)))
    ((procedure-value? proc)
     (call-closure proc (list (list 'pos value)) '()))
    (else
     (ada-internal-error "mapping function value is not callable"))))

(set! *invoke-mapping-function* invoke-function-value)

(define (find-completed-derived-original proc)
  (let* ((name (procedure-name proc))
         (arity (length (procedure-params proc)))
         (all (append
               (let ((visible (lookup-proc name (procedure-env proc))))
                 (cond ((overload-set? visible)
                        (overload-set-procs visible))
                       ((procedure-value? visible) (list visible))
                       (else '())))
               (all-procedures-named name (procedure-env proc)))))
    (let loop ((ps all))
      (cond
        ((null? ps) #f)
        ((and (procedure-value? (car ps))
              (not (eq? (car ps) proc))
              (not (procedure-forward? (car ps)))
              (not (derived-procedure? (car ps)))
              (= (length (procedure-params (car ps))) arity))
         (car ps))
        (else (loop (cdr ps)))))))

(define (call-container-op-with-blocking op info arg-asts caller-env)
  (let loop ()
    (let ((result
           (guard (e ((and (pair? e) (eq? (car e) 'container-queue-block))
                      (yield-current-task! #t)
                      (loop)))
             (execute-container-op op info arg-asts caller-env))))
      (let ((wakes (container-take-pending-wakes!)))
        (for-each
         (lambda (task)
           (when (and task (task-value? task) (not (task-value-done? task)))
             (resume-task-now! task)))
         wakes))
      result)))

(define (call-closure proc arg-asts caller-env)
  (if (and (pair? (procedure-body proc))
           (eq? (car (procedure-body proc)) 'container-op))
      (call-container-op-with-blocking
       (cadr (procedure-body proc))
       (caddr (procedure-body proc))
       arg-asts caller-env)
      (call-closure-general proc arg-asts caller-env)))

(define (call-closure-general proc arg-asts caller-env)
  (if (and (pair? (procedure-body proc))
           (eq? (car (procedure-body proc)) 'unchecked-deallocate))
      (if (or (null? arg-asts) (not (eq? (caar arg-asts) 'pos)))
          (ada-internal-error "Unchecked_Deallocation needs an access object")
          (let* ((body (procedure-body proc))
                 (designated-type (and (pair? (cdr body)) (cadr body)))
                 (location (eval-lvalue (cadr (car arg-asts)) caller-env))
                 (value (location-get location)))
            (unless (access-value? value)
              (ada-internal-error
               "Unchecked_Deallocation requires an access object"))
            (when (not (null-access? value))
              (let ((cell (access-value-cell value)))
                (when (and designated-type
                           (controlled-contains? designated-type))
                  (unregister-controlled-allocation! cell)
                  (controlled-tree-operation!
                   'finalize designated-type cell caller-env))))
            (location-set! location (null-access))))
  (if (and (pair? (procedure-body proc))
           (eq? (car (procedure-body proc)) 'prefixed-view-bound))
      (let* ((target (cadr (procedure-body proc)))
             (prefix-node (caddr (procedure-body proc)))
             (full-args (cons (list 'pos prefix-node) arg-asts)))
        (eval-procedure-call target full-args caller-env))
  (if (and (pair? (procedure-body proc))
           (eq? (car (procedure-body proc)) 'protected-operation-access))
      (call-protected-operation (cadr (procedure-body proc))
                                (caddr (procedure-body proc))
                                arg-asts caller-env)
  (begin
  (when (procedure-forward? proc)
    (let ((real (and (derived-procedure? proc)
                     (find-completed-derived-original proc))))
      (if real
          (set! proc real)
          (raise-program-error!
           (string-append "call of unelaborated subprogram "
                          (symbol->string (procedure-name proc)))))))
  (if (and (pair? (procedure-body proc))
           (eq? (car (procedure-body proc)) 'object-rename))
      (eval-name (cadr (procedure-body proc)) caller-env)
  (if (and (pair? (procedure-body proc))
           (eq? (car (procedure-body proc)) 'rename))
      (let ((target (cadr (procedure-body proc))))
        (cond
          ((and (pair? target)
                (eq? (car target) 'task-entry-rename))
           (let* ((location (lookup-object (cadr target) caller-env))
                  (task-value (and location (location-get location)))
                  (task (and (task-value? task-value)
                             (task-value-from-value task-value))))
             (if (not task)
                 (ada-internal-error "task entry rename target not found")
                 (call-task-entry task (caddr target) #f
                                  arg-asts caller-env))))
          ((and (pair? target) (eq? (car target) 'operator))
           (let ((op (cadr target)))
             (cond
               ((= (length arg-asts) 1)
                (let ((expected
                       (and *expected-apply-type*
                            (scalar-type? *expected-apply-type*)
                            *expected-apply-type*)))
                  (eval-unary
                   op
                   (if expected
                       (eval-expr-typed (cadr (car arg-asts))
                                        caller-env expected)
                       (eval-expr (cadr (car arg-asts)) caller-env)))))
               ((= (length arg-asts) 2)
                (eval-binary op (cadr (car arg-asts))
                             (cadr (cadr arg-asts)) caller-env))
               (else
                (ada-internal-error "operator rename arity")))))
          (else
           (if (pair? (procedure-params proc))
               (let* ((frame (make-frame))
                      (copy-outs
                       (bind-arguments! proc arg-asts caller-env frame))
                      (call-env (cons frame (procedure-env proc)))
                      (forward-args
                       (map (lambda (p)
                              (list 'pos (list 'name (car p))))
                            (procedure-params proc)))
                      (result (eval-procedure-call target forward-args
                                                   call-env)))
                 (perform-argument-copy-outs! copy-outs)
                 result)
               (eval-procedure-call target arg-asts caller-env)))))
  (let ((frame (make-frame))
        (saved-return-type *return-type*)
        (saved-stack *call-stack*)
        (saved-target *assignment-target-location*))
    (when *trace?*
      (trace-line "CALL" (procedure-name proc) (length saved-stack)))
    (set! *call-stack* (cons (procedure-name proc) saved-stack))
    (let ((copy-outs (bind-arguments! proc arg-asts caller-env frame)))
    ;; A target name in the caller's assignment RHS is not visible in the
    ;; callee's body.
    (set! *assignment-target-location* #f)
    (let ((call-env (cons frame (procedure-env proc)))
          (saved-accessibility (current-accessibility-level)))
      (set-accessibility-level! (+ saved-accessibility 1))
      (let ((signal
             (guard (e (#t
                        (set-accessibility-level! saved-accessibility)
                        (set! *return-type* saved-return-type)
                        (set! *call-stack* saved-stack)
                        (set! *assignment-target-location* saved-target)
                        (finalize-controlled-in-frame! frame)
                        (raise e)))
               (exec-declarations (procedure-decls proc) call-env)
               (set! *return-type* (procedure-return proc))
               (execute-body (procedure-body proc) call-env))))
        (set-accessibility-level! saved-accessibility)
        (set! *return-type* saved-return-type)
        (set! *call-stack* saved-stack)
        (set! *assignment-target-location* saved-target)
        (when *trace?*
          (trace-line "RET " (procedure-name proc) (length saved-stack)))
        (let ((result
        (cond
          ((eq? signal 'normal)
           (if (procedure-return proc)
               (raise-program-error!
                (string-append "function "
                               (symbol->string (procedure-name proc))
                               " returned without a value"))
               (if #f #f)))
          ((and (pair? signal) (eq? (car signal) 'return))
           (if (procedure-return proc)
               (if (eq? (cadr signal) 'no-value)
                   (raise-program-error!
                    (string-append "function "
                                   (symbol->string (procedure-name proc))
                                   " returned without a value"))
                   (require-type (procedure-return proc) (cadr signal)
                                 "function result"))
               (if (eq? (cadr signal) 'no-value)
                   (if #f #f)
                   (ada-internal-error "procedure returned a value"))))
          (else (ada-internal-error "invalid control signal in procedure")))))
          (perform-argument-copy-outs! copy-outs)
          (finalize-controlled-in-frame! frame)
          result))))))))))))

;; ---------------------------------------------------------------------------
;;; Declarations
;; ---------------------------------------------------------------------------

(define (register-string-bound-for-type! type value)
  (when (and (string? value) (string-type? type) (string-high type))
    (register-string-lower-bound! value (or (string-low type) 1))
    (register-string-upper-bound! value (string-high type)))
  value)

(define (record-type-has-explicit-defaults? type)
  (and (record-type? type)
       (let loop ((fields (record-fields type)))
         (cond ((null? fields) #f)
               ((and (>= (length (car fields)) 3)
                     (let ((d (caddr (car fields))))
                       (or (not (vector? d))
                           (vector-ref d 1))))
                #t)
               (else (loop (cdr fields)))))))

(define (eval-object-init init type env name)
  (let ((value (if init
                   (copy-value (eval-expr-typed init env type))
                   (default-value type))))
    ;; Predicate checks are not performed on default initialization except
    ;; when the type has explicit component default expressions.
    (if (or init (record-type-has-explicit-defaults? type))
        (require-type type
                      (coerce-record-assignment
                       type
                       (coerce-array-assignment type value env))
                      (symbol->string name))
        (let ((saved *suppress-predicate-checks*))
          (set! *suppress-predicate-checks* #t)
          (guard (e (#t (set! *suppress-predicate-checks* saved) (raise e)))
            (let ((result
                   (require-type type
                                 (coerce-record-assignment
                                  type
                                  (coerce-array-assignment type value env))
                                 (symbol->string name))))
              (set! *suppress-predicate-checks* saved)
              result))))))

(define (value-declared-type value)
  (cond ((exact-integer-value? value) (make-scalar-type 'integer 'integer min-integer max-integer))
        ((or (flonum-value? value) (exact-rational? value))
         (make-scalar-type 'float 'float #f #f))
        ((string? value) (make-string-type 'string 1 #f))
        ((char? value) (make-scalar-type 'character 'character #f #f))
        ((boolean-value? value) (make-scalar-type 'boolean 'boolean #f #t))
        ((enum-value? value) (enum-value-type value))
    ((access-value? value) (access-value-type value))
        ((array-value? value) (array-value-type value))
        ((record-value? value) (record-value-type value))
        ((container-vector-value? value) (container-vector-value-type value))
        ((container-cursor-value? value) (container-cursor-value-type value))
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

(define (enum-type-codes type)
  (or (type-representation-get (type-name type) 'enum_codes)
      (let loop ((i 0) (n (length (enum-literals type))) (acc '()))
        (if (= i n) (reverse acc)
            (loop (+ i 1) n (cons i acc))))))

(define (enum-value-code type value)
  (let* ((codes (enum-type-codes type))
         (index (enum-value-index value)))
    (if (and (>= index 0) (< index (length codes)))
        (list-ref codes index)
        index)))

(define (enum-value-from-code type code)
  (let ((codes (enum-type-codes type)))
    (let loop ((cs codes) (i 0))
      (cond
        ((null? cs)
         (let ((lits (enum-literals type)))
           (if (and (exact-integer-value? code)
                    (>= code 0) (< code (length lits)))
               (make-enum-value type code)
               (make-enum-value type 0))))
        ((and (number? (car cs)) (number? code)
              (= (comparison-value (car cs)) (comparison-value code)))
         (make-enum-value type i))
        (else (loop (cdr cs) (+ i 1)))))))

(define (bits->unsigned value bits)
  (if (<= bits 0)
      0
      (let ((modulus (expt 2 bits)))
        (modulo (if (exact-integer-value? value)
                    value
                    (exact (round (asan-flonum value))))
                modulus))))

(define (signed-from-bits value bits target-type)
  (if (and (exact-integer-value? value)
           (scalar-type? target-type)
           (eq? (scalar-base target-type) 'integer)
           (scalar-low target-type)
           (number? (scalar-low target-type))
           (< (scalar-low target-type) 0)
           (> bits 0)
           (>= value (expt 2 (- bits 1))))
      (- value (expt 2 bits))
      value))

(define (scalar-bit-pattern type value)
  (let* ((bits (type-size-bits type))
         (base (and (pair? type) (scalar-type? type) (scalar-base type))))
    (cond
      ((eq? base 'boolean) (if value 1 0))
      ((eq? base 'character) (char->integer value))
      ((eq? base 'float)
       (bits->unsigned (if (number? value)
                           (exact (round (asan-flonum value)))
                           0)
                       bits))
      ((number? value) (bits->unsigned value bits))
      ((char? value) (char->integer value))
      ((boolean-value? value) (if value 1 0))
      (else 0))))

(define (value->bit-pattern type value)
  (cond
    ((not (pair? type)) 0)
    ((enum-type? type)
     (bits->unsigned (if (enum-value? value)
                         (enum-value-code type value)
                         (if (number? value)
                             value
                             (enum-value-code (enum-value-type value) value)))
                     (type-size-bits type)))
    ((scalar-type? type) (scalar-bit-pattern type value))
    ((record-type? type)
     (if (record-value? value)
         (let loop ((infos (record-layout-infos type)) (pattern 0))
           (if (null? infos)
               pattern
               (let* ((info (car infos))
                      (fname (car info))
                      (ftype (cadr info))
                      (start (list-ref info 5))
                      (width (list-ref info 6))
                      (entry (assq fname (record-value-fields value)))
                      (fvalue (if entry (location-get (cdr entry))
                                  (default-value ftype)))
                      (fpattern (bits->unsigned
                                 (value->bit-pattern ftype fvalue)
                                 width)))
                 (loop (cdr infos)
                       (+ pattern
                          (* fpattern (expt 2 start)))))))
         0))
    ((array-type? type)
     (if (array-value? value)
         (let ((elem-type (array-element-type type))
               (comp-bits (type-component-size-bits type))
               (elems (array-value-elems value)))
           (let loop ((i 0) (pattern 0))
             (if (>= i (vector-length elems))
                 pattern
                 (let ((ep (bits->unsigned
                            (value->bit-pattern elem-type (vector-ref elems i))
                            comp-bits)))
                   (loop (+ i 1)
                         (+ pattern (* ep (expt 2 (* i comp-bits)))))))))
         (if (string? value)
             (let ((comp-bits (type-component-size-bits type)))
               (let loop ((i 0) (pattern 0))
                 (if (>= i (string-length value))
                     pattern
                     (loop (+ i 1)
                           (+ pattern
                              (* (char->integer
                                  (string-ref value i))
                                 (expt 2 (* i comp-bits))))))))
             0)))
    ((string-type? type)
     (if (string? value)
         (let loop ((i 0) (pattern 0))
           (if (>= i (string-length value))
               pattern
               (loop (+ i 1)
                     (+ pattern
                        (* (char->integer (string-ref value i))
                           (expt 2 (* i 8)))))))
         0))
    (else 0)))

(define (bit-pattern->value type pattern . width-opt)
  (let* ((natural-width (type-size-bits type))
         (width (if (pair? width-opt) (car width-opt) natural-width))
         (raw (bits->unsigned pattern width)))
    (cond
      ((not (pair? type)) raw)
      ((enum-type? type)
       (enum-value-from-code type raw))
      ((scalar-type? type)
       (case (scalar-base type)
         ((boolean) (not (= raw 0)))
         ((character) (integer->char raw))
         ((integer)
          (if (and (number? (scalar-low type))
                   (< (scalar-low type) 0))
              (signed-from-bits raw width type)
              raw))
         ((float) (asan-flonum raw))
         (else raw)))
      ((string-type? type)
       (let ((n (if (>= width 0) (quotient width 8) 0)))
         (let loop ((i 0) (chars '()))
           (if (>= i n)
               (list->string (reverse chars))
               (loop (+ i 1)
                     (cons (integer->char
                            (bits->unsigned
                             (quotient pattern (expt 2 (* i 8)))
                             8))
                           chars))))))
      ((array-type? type)
       (let* ((elem-type (array-element-type type))
              (dims (array-type-dims type))
              (n (max 1 (dims-length dims)))
              (comp-bits (type-component-size-bits type))
              (low (if (pair? dims) (cadr (car dims)) 1))
              (high (if (pair? dims) (caddr (car dims)) n))
              (elems (make-vector n)))
         (let loop ((i 0))
           (when (< i n)
             (let* ((shift (* i comp-bits))
                    (ep (quotient pattern (expt 2 shift)))
                    (elem (bit-pattern->value elem-type ep comp-bits)))
               (vector-set! elems i elem))
             (loop (+ i 1))))
         (make-array-value-dims
          (make-array-type-dims (type-name type)
                                (array-index-name type) low high
                                elem-type (array-base-name type)
                                dims)
          dims elems)))
      ((record-type? type)
       (let ((infos (record-layout-infos type)))
         (let loop ((rest infos) (cells '()))
           (if (null? rest)
               (make-record-value type (reverse cells))
               (let* ((info (car rest))
                      (fname (car info))
                      (ftype (cadr info))
                      (start (list-ref info 5))
                      (fwidth (list-ref info 6))
                      (segment (quotient pattern (expt 2 start)))
                      (fvalue (bit-pattern->value ftype segment fwidth)))
                 (loop (cdr rest)
                       (cons (cons fname (make-cell ftype #t fvalue))
                             cells)))))))
      ((access-type? type) raw)
      (else raw))))

(define (unchecked-convert-value source-type target-type value)
  (cond
    ((and (pair? target-type) (enum-type? target-type))
     (let* ((source-bits
             (if (and (pair? source-type)
                      (or (record-type? source-type)
                          (array-type? source-type)))
                 (type-size-bits source-type)
                 (type-size-bits target-type)))
            (pattern (if (and (pair? source-type)
                              (or (record-type? source-type)
                                  (array-type? source-type)))
                         (value->bit-pattern source-type value)
                         (cond
                           ((enum-value? value)
                            (if (and (pair? source-type)
                                     (enum-type? source-type))
                                (enum-value-code source-type value)
                                (enum-value-code (enum-value-type value)
                                                 value)))
                           ((number? value)
                            (if (exact-integer-value? value) value
                                (exact (round (asan-flonum value)))))
                           ((char? value) (char->integer value))
                           ((boolean-value? value) (if value 1 0))
                           (else
                            (ada-internal-error
                             "Unchecked_Conversion cannot convert value to enum")))))
            (code (bits->unsigned pattern (type-size-bits target-type))))
       (enum-value-from-code target-type code)))
    ((and (pair? source-type) (enum-type? source-type)
          (enum-value? value)
          (pair? target-type) (scalar-type? target-type))
     (let* ((bits (type-size-bits target-type))
            (code (enum-value-code source-type value))
            (unsigned (bits->unsigned code bits)))
       (case (scalar-base target-type)
         ((boolean) (not (= unsigned 0)))
         ((character) (integer->char unsigned))
         ((integer)
          (if (and (number? (scalar-low target-type))
                   (< (scalar-low target-type) 0))
              (signed-from-bits unsigned bits target-type)
              unsigned))
         ((float) (asan-flonum unsigned))
         (else unsigned))))
    ((and (pair? source-type)
          (or (record-type? source-type)
              (array-type? source-type))
          (pair? target-type)
          (or (scalar-type? target-type)
              (record-type? target-type)
              (array-type? target-type)))
     (let ((pattern (value->bit-pattern source-type value)))
       (if (scalar-type? target-type)
           (let* ((bits (type-size-bits target-type))
                  (unsigned (bits->unsigned pattern bits)))
             (case (scalar-base target-type)
               ((boolean) (not (= unsigned 0)))
               ((character) (integer->char unsigned))
               ((integer)
                (if (and (number? (scalar-low target-type))
                         (< (scalar-low target-type) 0))
                    (signed-from-bits unsigned bits target-type)
                    unsigned))
               ((float) (asan-flonum unsigned))
               (else unsigned)))
           (bit-pattern->value target-type pattern))))
    ((and (pair? target-type)
          (or (record-type? target-type)
              (array-type? target-type)
              (string-type? target-type)))
     (let* ((source-width
             (if (and (pair? source-type)
                      (scalar-type? source-type))
                 (type-size-bits source-type)
                 (type-size-bits target-type)))
            (pattern
             (cond
               ((record-value? value)
                (value->bit-pattern (record-value-type value) value))
               ((array-value? value)
                (value->bit-pattern (array-value-type value) value))
               ((string? value) (value->bit-pattern source-type value))
               ((boolean-value? value) (if value 1 0))
               ((char? value) (char->integer value))
               ((number? value) (bits->unsigned value source-width))
               (else 0))))
       (bit-pattern->value target-type pattern)))
    ((and (number? value) (pair? target-type) (scalar-type? target-type))
     (let* ((bits (type-size-bits target-type))
            (unsigned (bits->unsigned value bits)))
       (case (scalar-base target-type)
         ((boolean) (not (= unsigned 0)))
         ((character) (integer->char unsigned))
         ((integer)
          (if (and (number? (scalar-low target-type))
                   (< (scalar-low target-type) 0))
              (signed-from-bits unsigned bits target-type)
              unsigned))
         ((float) (asan-flonum unsigned))
         (else unsigned))))
    (else value)))

(define (rep-attr-numeric-category attr)
  (case attr
    ((small) 'real)
    ((size storage_size component_size alignment) 'integer)
    (else #f)))

(define (rep-category-type category env)
  (let ((name (if (eq? category 'real) 'float 'integer)))
    (or (lookup-type name env)
        (if (eq? category 'real)
            (make-scalar-type 'float 'float #f #f)
            (make-scalar-type 'integer 'integer #f #f)))))

(define (type-matches-rep-category? type category)
  (and (scalar-type? type)
       (eq? (scalar-base type)
            (if (eq? category 'real) 'float 'integer))))

(define (select-overload-for-rep-category proc category)
  (let ((procs (cond ((overload-set? proc) (overload-set-procs proc))
                     ((procedure-value? proc) (list proc))
                     (else '()))))
    (let ((matching
           (let loop ((ps procs) (acc '()))
             (cond ((null? ps) (reverse acc))
                   ((and (procedure-value? (car ps))
                         (type-matches-rep-category?
                          (procedure-return (car ps)) category))
                    (loop (cdr ps) (cons (car ps) acc)))
                   (else (loop (cdr ps) acc))))))
      (cond ((null? matching) proc)
            ((null? (cdr matching)) (car matching))
            (else
             (let ((complete
                    (let loop ((ps matching) (acc '()))
                      (cond ((null? ps) (reverse acc))
                            ((procedure-forward? (car ps)) (loop (cdr ps) acc))
                            (else (loop (cdr ps) (cons (car ps) acc)))))))
               (choose-complete-procedure
                (if (null? complete) matching complete))))))))

(define (eval-representation-attribute-expression attr expr env)
  (let ((category (rep-attr-numeric-category attr)))
    (if (not category)
        (eval-expr expr env)
        (cond
          ((and (pair? expr) (eq? (car expr) 'operator-call))
           (eval-operator-call (cadr expr) (caddr expr) env
                               (rep-category-type category env)))
          ((and (pair? expr) (eq? (car expr) 'apply))
           (let* ((base-expr (cadr expr))
                  (args (caddr expr))
                  (full (dotted-name base-expr))
                  (proc (and full (lookup-proc full env))))
             (if proc
                 (let ((selected
                        (select-overload-for-rep-category proc category)))
                   (if (and (procedure-value? selected)
                            (not (procedure-forward? selected)))
                       (eval-procedure-call selected args env)
                       (eval-expr expr env)))
                 (eval-expr expr env))))
          (else (eval-expr expr env))))))

(define (aggregate-initializer-expression? expr)
  (and (pair? expr)
       (case (car expr)
         ((aggregate extension-aggregate null-record-aggregate) #t)
         ((qualified) (aggregate-initializer-expression? (caddr expr)))
         (else #f))))

(define (procedure-returns-controlled? proc)
  (cond
    ((procedure-value? proc)
     (let ((ret (procedure-return proc)))
       (and ret (controlled-contains? ret))))
    ((overload-set? proc)
     (any procedure-returns-controlled? (overload-set-procs proc)))
    (else #f)))

(define (function-result-initializer-expression? expr env)
  (and (pair? expr)
       (or (memq (car expr) '(apply operator-call))
           (and (eq? (car expr) 'qualified)
                (function-result-initializer-expression? (caddr expr) env))
           (and (eq? (car expr) 'name)
                (let ((proc (guard (e (#t #f))
                              (lookup-proc (cadr expr) env))))
                  (and proc (procedure-returns-controlled? proc)))))))

(define (controlled-initializer-operation init env)
  (cond
    ((not init) 'initialize)
    ((aggregate-initializer-expression? init) #f)
    ((function-result-initializer-expression? init env) #f)
    (else 'adjust)))

(define (exec-declaration decl env)
  (case (car decl)
    ((protected-type-decl)
     (let* ((name (cadr decl))
            (discriminants (caddr decl))
            (ops (map (lambda (op)
                        (resolve-protected-operation op env))
                      (cadddr decl)))
            (components (car (cddddr decl)))
            (ceiling-expr (and (>= (length decl) 6) (list-ref decl 5)))
            (_ (when ceiling-expr
                 (set! *protected-ceilings*
                       (cons (cons name (eval-expr ceiling-expr env))
                             *protected-ceilings*))))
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
            (ceiling-expr (and (>= (length decl) 6) (list-ref decl 5)))
            (_ (when ceiling-expr
                 (set! *protected-ceilings*
                       (cons (cons name (eval-expr ceiling-expr env))
                             *protected-ceilings*))))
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
            (init (car (cddddr decl))))
       (if (and (pair? init) (eq? (car init) 'renames))
           (let ((target (eval-lvalue (cadr init) env)))
             (for-each (lambda (name)
                         (define-object! name target env))
                       names))
       (for-each
        (lambda (name)
          ;; Each named object re-elaborates its subtype indication and
          ;; initialization expression (RM 3.3.1).
          (let* ((declared-type
                  (if type-spec (resolve-type-spec type-spec env) #f))
                 (raw-value
                  (if (and constant (not init) declared-type)
                      #f
                      (if declared-type
                          (eval-object-init init declared-type env name)
                          (if init
                              (eval-expr init env)
                              (ada-internal-error
                               "named number needs an initial value")))))
                 (type (if (and constant (not init) declared-type)
                           declared-type
                           (or declared-type
                               (value-declared-type raw-value))))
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
              (let ((operation (controlled-initializer-operation init env)))
                (when operation
                  (let ((location (lookup-object name env)))
                    (controlled-tree-operation!
                     operation object-type location env)))))))
        names))))
    ((exception-decl)
     (for-each
      (lambda (name)
        (define-object! name
                        (make-cell #f #f (make-exception-object name))
                        env))
      (cadr decl)))
    ((type-decl)
     (let* ((name (cadr decl))
            (raw-def (caddr decl))
            (limited? (and (pair? raw-def)
                           (eq? (car raw-def) 'limited-def)))
            (def (if limited? (cadr raw-def) raw-def))
            (descriptor
             (case (car def)
               ((range-def)
                (let ((low (coerce-integral-exact
                            (eval-expr (cadr def) env)))
                      (high (coerce-integral-exact
                             (eval-expr (caddr def) env))))
                  (if (and (exact-integer-value? low) (exact-integer-value? high))
                      (make-scalar-type name 'integer low high)
                      (if (and (char? low) (char? high))
                          (make-scalar-type name 'character low high)
                          (ada-internal-error "range bounds must be scalars")))))
               ((mod-def)
                (let* ((mod-expr (cadr def))
                       (formal-mod?
                        (and (pair? mod-expr) (eq? (car mod-expr) 'box)))
                       (modulus (if formal-mod?
                                    65536
                                    (eval-expr mod-expr env))))
                  (when (not formal-mod?)
                    (set! *modular-types*
                          (cons (cons name modulus) *modular-types*)))
                  (make-scalar-type name 'integer 0 (- modulus 1))))
               ((access-def)
                (make-access-type name (resolve-type-spec (cadr def) env)))
               ((access-subprogram-def)
                (make-access-type name #f))
               ((private-def) (make-private-type name))
               ((fixed-def)
                (let* ((raw-delta (eval-expr (cadr def) env))
                       (delta (if (box-value? raw-delta)
                                  #f
                                  (asan-flonum-if-number raw-delta)))
                       (raw-digits (and (caddr def)
                                        (eval-expr (caddr def) env)))
                       (digits (if (box-value? raw-digits) #f raw-digits))
                       (low (if (cadddr def)
                                (asan-flonum-if-number
                                 (eval-expr (cadddr def) env))
                                #f))
                       (high (if (car (cddddr def))
                                 (asan-flonum-if-number
                                  (eval-expr (car (cddddr def)) env))
                                 #f)))
                  (make-fixed-type name low high digits delta delta)))
               ((float-def)
                (let* ((raw-digits (eval-expr (cadr def) env))
                       (digits (if (box-value? raw-digits) #f raw-digits))
                       (low (if (caddr def)
                                (asan-flonum-if-number
                                 (eval-expr (caddr def) env))
                                #f))
                       (high (if (cadddr def)
                                 (asan-flonum-if-number
                                  (eval-expr (cadddr def) env))
                                 #f)))
                  (make-scalar-float-type name low high digits)))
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
                (let ((discs (if (>= (length def) 2) (cadr def) '())))
                  (if (null? discs)
                      (make-record-type name '())
                      (make-discriminated-record-type
                       name '() discs #f))))
               ((null-tagged-record-def)
                (mark-tagged-type! name #f)
                (let ((discs (if (>= (length def) 2) (cadr def) '())))
                  (if (null? discs)
                      (make-record-type name '())
                      (make-discriminated-record-type
                       name '() discs #f))))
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
                       (extension-variants
                        (if (>= (length def) 5) (list-ref def 4) #f))
                       (extension-discriminants
                        (if (>= (length def) 6) (list-ref def 5) '()))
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
                    (let* ((fields (append (record-fields base) resolved))
                           (discs (if (null? extension-discriminants)
                                      (record-discriminants base)
                                      extension-discriminants)))
                      (cond
                        ((and (record-type-constrained? base)
                              (null? extension-discriminants))
                         (make-specialized-record-type
                          name fields (record-constraints base)))
                        ((pair? discs)
                         (make-record-full
                          name fields discs
                          (or extension-variants (record-variants base)) '()))
                        (else
                         (make-record-type name fields)))))))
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
                       (digits (let ((d (and (caddr def)
                                             (eval-expr (caddr def) env))))
                                 (if (box-value? d) #f d)))
                       (low (and (car (cddddr def))
                                 (eval-expr (car (cddddr def)) env)))
                       (high (and (cadr (cddddr def))
                                  (eval-expr (cadr (cddddr def)) env)))
                       (low (if (and low (number? low)
                                     (not (exact-integer? low))
                                     (scalar-type? base)
                                     (eq? (scalar-base base) 'integer))
                                (let ((v (exact low)))
                                  (if (integer? v) v low))
                                low))
                       (high (if (and high (number? high)
                                      (not (exact-integer? high))
                                      (scalar-type? base)
                                      (eq? (scalar-base base) 'integer))
                                 (let ((v (exact high)))
                                   (if (integer? v) v high))
                                 high))
                       (low (if (and low (scalar-type? base)
                                     (eq? (scalar-base base) 'integer)
                                     (exact-rational? low))
                                (coerce-integral-exact low) low))
                       (high (if (and high (scalar-type? base)
                                      (eq? (scalar-base base) 'integer)
                                      (exact-rational? high))
                                 (coerce-integral-exact high) high))
                       (low (if (and low (scalar-type? base)
                                     (eq? (scalar-base base) 'float))
                                (asan-flonum-if-number low) low))
                       (high (if (and high (scalar-type? base)
                                      (eq? (scalar-base base) 'float))
                                 (asan-flonum-if-number high) high))
                       (delta (let ((d (and (cadddr def)
                                            (eval-expr (cadddr def) env))))
                                (cond ((box-value? d) #f)
                                      ((exact-rational? d)
                                       (exact-rational->flonum d))
                                      (else d)))))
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
                          (or delta (scalar-delta base))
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
                      (map (lambda (d)
                             (if (dim-bounded? d)
                                 (list name (cadr d) (caddr d) #t)
                                 (list name (cadr d) (caddr d))))
                           (array-type-dims base))))
                    ((record)
                     (let ((desc
                            (cond
                              ((record-type-constrained? base)
                               (set! *constrained-record-types*
                                     (cons name *constrained-record-types*))
                               (make-specialized-record-type
                                name (record-fields base)
                                (record-constraints base)))
                              ((discriminated-record-type? base)
                               (make-record-full
                                name (record-fields base)
                                (record-discriminants base)
                                (record-variants base) '()))
                              (else
                               (make-record-type name (record-fields base))))))
                       (inherit-type-representations! (type-name base) name)
                       desc))
                    ((string) (make-string-type name (string-low base)
                                                (string-high base)))
                    ((access) (make-access-type
                               name (access-type-designated base)))
                    ((task-type) (make-task-type
                                  name (task-type-entries base)))
                    (else base))))
               (else (ada-internal-error "unsupported type definition")))))
       (let ((existing (lookup-type name env)))
         (if (and existing (private-type? existing))
             (begin
               (set-car! existing (car descriptor))
               (set-cdr! existing (cdr descriptor))
               (for-each
                (lambda (entry)
                  (when (eq? (cdr entry) existing)
                    (set-car! (car entry) (car descriptor))
                    (set-cdr! (car entry) (cdr descriptor))))
                *private-subtype-copies*)
               (set! descriptor existing)
               (finalize-deferred-constrained-types! existing))
             (define-type! name descriptor env)))
       (when (and (pair? descriptor) (eq? (type-tag descriptor) 'record)
                  (not (assq descriptor *record-type-envs*)))
         (set! *record-type-envs*
               (cons (cons descriptor
                           (record-declaration-env def env))
                     *record-type-envs*)))
       (let ((descriptor-limited?
              (or limited?
                  (and (array-type? descriptor)
                       (let ((elem (array-element-type descriptor)))
                         (and (pair? elem)
                              (symbol? (type-name elem))
                              (memq (type-name elem) *limited-types*))))
                  (and (eq? (car def) 'derived-def)
                       (let* ((spec (cadr def))
                              (base-spec
                               (if (and (pair? spec)
                                        (eq? (car spec) 'range-type))
                                   (list 'type-ref (cadr spec))
                                   spec))
                              (base (guard (e (#t #f))
                                      (resolve-type-spec base-spec env))))
                         (and base
                              (symbol? (type-name base))
                              (memq (type-name base) *limited-types*)))))))
         (when descriptor-limited?
           (unless (memq name *limited-types*)
             (set! *limited-types* (cons name *limited-types*)))))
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
              (record-derived-type-parent! (type-name descriptor)
                                           (type-name base))
              (when (and (not (private-type? base))
                         (not (record-type? base)))
                (derive-primitive-subprograms!
                 base
                 (if range-constrained base descriptor)
                 (if range-constrained base descriptor)
                 env))))))
       (when (and (eq? (car def) 'derived-def)
                  (scalar-type? descriptor)
                  (eq? (scalar-base descriptor) 'boolean)
                  (not (assq 'true (frame-slot (car env) 0))))
         (define-object! 'false (make-cell descriptor #f #f) env)
         (define-object! 'true (make-cell descriptor #f #t) env))
       (if (enum-type? descriptor)
           (let loop ((literals (enum-literals descriptor)) (i 0))
             (when (pair? literals)
               (when (symbol? (car literals))
                 (define-object! (car literals)
                                 (make-cell descriptor #f
                                            (make-enum-value descriptor i))
                                 env))
               (loop (cdr literals) (+ i 1)))))
       (when (access-type? descriptor)
         (register-access-type-level! descriptor)
         (register-access-type-owner! descriptor (car env)))
       (let ((aspects (if (>= (length decl) 4) (cadddr decl) '())))
         (let ((convention (assq 'convention aspects)))
           (when (and (array-type? descriptor)
                      convention
                      (let ((v (cdr convention)))
                        (and (pair? v)
                             (eq? (car v) 'name)
                             (eq? (cadr v) 'fortran))))
             (unless (memq name *fortran-array-types*)
               (set! *fortran-array-types*
                     (cons name *fortran-array-types*)))))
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
                         *type-default-component-values*))))
         (let ((predicate-aspect (or (assq 'static_predicate aspects)
                                     (assq 'dynamic_predicate aspects))))
           (when predicate-aspect
             (install-static-predicates! descriptor descriptor
                                          aspects env name)))
         (let ((deref-aspect (assq 'implicit_dereference aspects)))
           (when deref-aspect
             (let* ((raw (cdr deref-aspect))
                    (field (cond ((and (pair? raw) (eq? (car raw) 'name))
                                  (cadr raw))
                                 ((symbol? raw) raw)
                                 (else #f))))
               (when field
                 (set! *implicit-dereference-discriminants*
                       (cons (cons name field)
                             *implicit-dereference-discriminants*)))))))))
    ((subtype-decl)
     (let* ((name (cadr decl))
            (base (resolve-type-spec (caddr decl) env))
            (low-expr (cadddr decl))
            (high-expr (car (cddddr decl)))
            (digits-expr (cadr (cddddr decl)))
            (delta-expr (caddr (cddddr decl)))
            (aspects (if (>= (length decl) 8) (list-ref decl 7) '()))
            (low (if low-expr (eval-expr low-expr env)
                     (if (scalar-type? base) (scalar-low base) #f)))
            (high (if high-expr (eval-expr high-expr env)
                      (if (scalar-type? base) (scalar-high base) #f)))
            (low (if (and low (scalar-type? base)
                          (eq? (scalar-base base) 'integer)
                          (exact-rational? low))
                     (coerce-integral-exact low) low))
            (high (if (and high (scalar-type? base)
                           (eq? (scalar-base base) 'integer)
                           (exact-rational? high))
                      (coerce-integral-exact high) high))
            (low (if (and low (scalar-type? base)
                          (eq? (scalar-base base) 'float))
                     (asan-flonum-if-number low) low))
            (high (if (and high (scalar-type? base)
                           (eq? (scalar-base base) 'float))
                      (asan-flonum-if-number high) high))
            (digits (if digits-expr
                        (let ((d (eval-expr digits-expr env)))
                          (if (box-value? d) #f d))
                        #f))
            (delta (if delta-expr
                       (let ((d (eval-expr delta-expr env)))
                         (if (box-value? d)
                             #f
                             (asan-flonum-if-number d)))
                       #f)))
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
                            (or digits (scalar-digits base))
                            (scalar-base-digits base)
                            (or delta (scalar-delta base))
                            (scalar-base-delta base))
                           env)
              (define-type! name
                           (make-scalar-type-constrained
                            name (scalar-base base) low high
                            (scalar-base-low base) (scalar-base-high base))
                           env)))
         ((array-type? base)
          (let ((desc
                 (make-array-type-dims
                  (array-base-name base)
                  (array-index-name base)
                  (or low (array-low base))
                  (or high (array-high base))
                  (array-element-type base)
                  (array-base-name base)
                  (array-type-dims base))))
            (set! *array-subtype-descriptors*
                  (cons desc *array-subtype-descriptors*))
            (define-type! name desc env)))
         ((string-type? base)
          (define-type! name
                       (make-string-type name
                                         (or low (string-low base) 1)
                                         (or high (string-high base)))
                       env))
         ((access-type? base)
          (let ((desc (make-access-type (type-name base)
                                        (access-type-designated base))))
            (define-type! name desc env)
            (let ((owner (access-type-owner-frame base)))
              (when owner
                (register-access-type-owner! desc owner)))))
         (else
          ;; Only keep a distinct descriptor when this subtype adds its own
          ;; predicate; otherwise preserve the base descriptor identity (which
          ;; carries tagged/specialized record mappings).
          (if (or (assq 'static_predicate aspects)
                  (assq 'dynamic_predicate aspects))
              (let ((copy (append base '())))
                (when (private-type? base)
                  (set! *private-subtype-copies*
                        (cons (cons copy base) *private-subtype-copies*)))
                (define-type! name copy env))
              (define-type! name base env))))
       (let ((desc (guard (e (#t #f)) (lookup-type name env))))
         (when desc
           (install-static-predicates! desc base aspects env name)
           (when (access-type? desc)
             (register-access-type-level! desc))))
       (let ((base-default (type-default-value (type-name base))))
         (when (and base-default (not (type-default-value name)))
           (set! *type-default-values*
                 (cons (cons name base-default) *type-default-values*))))))
    ((subprogram-instantiation)
     (let* ((name (cadr decl))
            (target-name (cadddr decl))
            (suffix (or (symbol-last-suffix target-name) target-name)))
       (cond
        ((eq? suffix 'unchecked_conversion)
         (let* ((actual-specs (car (cddddr decl)))
                (source-type (resolve-type-spec (car actual-specs) env))
                (target-type (resolve-type-spec (cadr actual-specs) env))
                (converter
                 (builtin
                  (string-append "unchecked_conversion."
                                 (symbol->string name))
                  (lambda (args)
                    (unchecked-convert-value source-type target-type
                                             (car args))))))
           (define-proc! name converter env)))
        ((eq? suffix 'unchecked_deallocation)
         (let* ((actual-specs (car (cddddr decl)))
                (find-named
                 (lambda (wanted)
                   (let loop ((as actual-specs))
                     (cond ((null? as) #f)
                           ((and (pair? (car as))
                                 (eq? (car (car as)) 'generic-actual)
                                 (eq? (cadr (car as)) wanted))
                            (car as))
                           (else (loop (cdr as)))))))
                (object-spec
                 (or (find-named 'object)
                     (and (pair? actual-specs) (car actual-specs))))
                (name-spec
                 (or (find-named 'name)
                     (and (pair? actual-specs)
                          (pair? (cdr actual-specs))
                          (cadr actual-specs))))
                (access-type
                 (if name-spec
                     (resolve-type-spec
                      (generic-type-actual-spec name-spec) env)
                     (make-access-type
                      (fresh-anonymous-type-name) #f)))
                (designated-type
                 (if object-spec
                     (resolve-type-spec
                      (generic-type-actual-spec object-spec) env)
                     (access-type-designated access-type))))
           (unless (access-type? access-type)
             (ada-internal-error
              "Unchecked_Deallocation Name actual must be an access type"))
           (define-proc!
            name
            (make-procedure
             name
             (list (list 'x 'in-out access-type #f))
             #f '() (list 'unchecked-deallocate designated-type) env)
            env)))
        ((memq suffix '(equal_case_insensitive less_case_insensitive))
           (define-proc!
            name
            (builtin (string-append "case_insensitive."
                                    (symbol->string suffix))
                     (lambda (args)
                       (if (eq? suffix 'equal_case_insensitive)
                           (equal-case-insensitive (car args) (cadr args))
                           (less-case-insensitive (car args) (cadr args)))))
            env))
        (else
           (let* ((actual-specs (car (cddddr decl)))
                  (generic-formals
                   (let ((entry (or (assq target-name *generic-subprogram-formals*)
                                    (let ((suffix (symbol-last-suffix target-name)))
                                      (and suffix
                                           (assq suffix
                                                 *generic-subprogram-formals*))))))
                     (and entry (cdr entry))))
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
                                              (symbol->string target-name))))))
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
                 (if generic-formals
                     (let loop ((ps (overload-set-procs target))
                                (fallback #f))
                       (cond ((null? ps)
                              (if fallback
                                  (set! target fallback)
                                  (ada-internal-error
                                   "no generic template found")))
                             ((and (procedure-value? (car ps))
                                   (not (procedure-forward? (car ps))))
                              (set! target (car ps)))
                             ((and (not fallback)
                                   (procedure-value? (car ps)))
                              (loop (cdr ps) (car ps)))
                             (else (loop (cdr ps) fallback))))
                     (ada-internal-error "no generic template found"))
                 (set! target (car templates)))))
       (if generic-formals
           (subprogram-instance-from-formals target generic-formals
                                             actual-specs env name)
           (subprogram-instance
            target
            (map (lambda (spec) (resolve-type-spec spec env)) type-specs)
            env name object-bindings)))))))
    ((subprogram-rename)
     (let* ((name (cadr decl))
            (params (resolve-params (cadddr decl) env))
            (ret (let ((r (car (cddddr decl))))
                   (if r (resolve-type-spec r env) #f)))
            (target-name (list-ref decl 5))
            (prefixed
             (and (symbol? target-name)
                  (prefixed-view-bound-procedure
                   target-name env (list params ret))))
            (target (or (compatible-rename-target
                         (lookup-proc target-name env) params ret)
                        (let ((op (dotted-operator-suffix target-name)))
                          (and op (list 'operator op)))
                        (let ((suffix (symbol-last-suffix target-name)))
                          (and suffix
                               (compatible-rename-target
                                (lookup-proc suffix env) params ret)))
                        (and (lookup-object target-name env)
                             (list 'object-rename target-name))
                        (let* ((prefix (and (symbol? target-name)
                                            (package-parent-name target-name)))
                               (suffix (and prefix
                                            (symbol-last-suffix target-name)))
                               (location (and prefix (lookup-object prefix env))))
                          (and location
                               (task-value? (location-get location))
                               (list 'task-entry-rename prefix suffix)))
                        (and (not prefixed)
                             (ada-internal-error
                              (string-append "renamed subprogram not found: "
                                             (symbol->string target-name)))))))
       (let ((new-proc
              (if prefixed
                  (make-procedure
                   name params ret '()
                   (procedure-body prefixed) env)
                  (make-procedure
                   name params ret '()
                   (if (and (pair? target)
                            (eq? (car target) 'object-rename))
                       target
                       (list 'rename target))
                   env))))
         (let ((primitive-type
                (or (primitive-override-type name params ret env)
                    (operator-primitive-type name params ret))))
           (when primitive-type
             (mark-primitive! new-proc primitive-type)))
         (define-proc! name new-proc env))))
    ((subprogram)
     (let* ((name (cadr decl))
            (params (resolve-params (cadddr decl) env))
            (ret (let ((r (car (cddddr decl))))
                   (if r (resolve-type-spec r env) #f)))
            (decls (cadr (cddddr decl)))
            (body (caddr (cddddr decl)))
            (existing (lookup-proc-local name env))
            (primitive-type (or (primitive-override-type name params ret env)
                                (operator-primitive-type name params ret))))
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
                (or (primitive-override-type name params ret env)
                    (operator-primitive-type name params ret))))
           (when primitive-type
             (mark-primitive! new-proc primitive-type))
           (define-proc! name new-proc env)))))
    ((private-part)
     (let ((saved *private-scope*))
       (set! *private-scope* #t)
       (exec-declarations (cadr decl) env)
       (set! *private-scope* saved)))
    ((priority-pragma)
     (let ((value (eval-expr (cadr decl) env)))
       (set-current-priority! value)))
    ((assertion-policy-decl)
     (for-each
      (lambda (entry)
        (let ((key (car entry))
              (value (cdr entry)))
          (case key
            ((all)
             (set! *static-predicate-policy* value)
             (set! *dynamic-predicate-policy* value)
             (set! *assert-check-policy* value))
            ((assert)
             (set! *assert-check-policy* value))
            ((static_predicate)
             (set! *static-predicate-policy* value))
            ((dynamic_predicate)
             (set! *dynamic-predicate-policy* value))
            ((predicate)
             (set! *static-predicate-policy* value)
             (set! *dynamic-predicate-policy* value))
            (else #f))))
      (cadr decl)))
    ((incomplete-type-decl)
     (define-type! (cadr decl) (make-private-type (cadr decl)) env))
    ((extension-private-def)
     (define-type! (cadr decl) (make-private-type (cadr decl)) env))
    ((generic-object-decl generic-subprogram-decl generic-package-decl)
     (if #f #f))
    ((task-type-decl)
     (let* ((progenitors (if (>= (length decl) 4) (cadddr decl) '()))
            (raw-discs (if (>= (length decl) 5) (list-ref decl 4) '()))
            (priority-expr (if (>= (length decl) 6) (list-ref decl 5) #f))
            (discriminants (resolve-task-discriminants raw-discs env))
            (interfaces
             (apply append
                    (map (lambda (p)
                           (let ((pt (resolve-type-spec p env)))
                             (cons (type-name pt)
                                   (or (interfaces-of (type-name pt)) '()))))
                         progenitors))))
       (register-type-interfaces! (cadr decl) interfaces)
       (when priority-expr
         (set! *task-type-priorities*
               (cons (cons (cadr decl) (eval-expr priority-expr env))
                     *task-type-priorities*)))
       (define-type! (cadr decl)
                     (make-task-type (cadr decl) (caddr decl)
                                     discriminants '()) env)))
    ((task-decl)
     (let* ((raw-discs (if (>= (length decl) 4) (cadddr decl) '()))
            (priority-expr (if (>= (length decl) 5) (list-ref decl 4) #f))
            (discriminants (resolve-task-discriminants raw-discs env))
            (type (make-task-type (cadr decl) (caddr decl)
                                  discriminants '()))
            (task (make-task-value type)))
       (when priority-expr
         (set! *task-type-priorities*
               (cons (cons (cadr decl) (eval-expr priority-expr env))
                     *task-type-priorities*)))
       (task-value-set-priority!
        task (if priority-expr (eval-expr priority-expr env)
                 (current-priority)))
       (define-object! (cadr decl)
                       (make-cell type #t task)
                       env)))
    ((task-body-decl)
     (let* ((name (cadr decl))
            (info (vector (caddr decl) (cadddr decl) env)))
       (set! *task-bodies* (cons (cons name info) *task-bodies*))
       (let ((type (lookup-type name env)))
         ;; Entryless task types without discriminants or a priority keep the
         ;; historical eager body execution; all others run on activation so
         ;; their actual discriminants and activation priority are available.
         (when (and type (task-type? type)
                    (null? (task-type-entries type))
                    (null? (task-type-discriminants type))
                    (not (assq name *task-type-priorities*)))
           (let ((task-env (cons (make-frame) env)))
             (exec-declarations (caddr decl) task-env)
             (execute-body (cadddr decl) task-env))))))
    ((generic-declaration)
     (let* ((formals (cadr decl))
            (unit (caddr decl)))
       (exec-declarations formals env)
       (cond
         ((eq? (car unit) 'package-spec)
          (register-generic-package-template! (cadr unit) formals unit))
         ((eq? (car unit) 'generic-rename)
          (let* ((name (caddr unit))
                 (target-name (cadddr unit))
                 (target (or (lookup-proc target-name env)
                             (let ((suffix (symbol-last-suffix target-name)))
                               (and suffix (lookup-proc suffix env)))
                             (ada-internal-error
                              (string-append
                               "generic renamed subprogram not found: "
                               (symbol->string target-name)))))
                 (target-formals
                  (let ((entry (or (assq target-name
                                         *generic-subprogram-formals*)
                                   (let ((suffix (symbol-last-suffix
                                                  target-name)))
                                     (and suffix
                                          (assq suffix
                                                *generic-subprogram-formals*))))))
                    (and entry (cdr entry)))))
            (define-proc! name target env)
            (set! *generic-subprogram-formals*
                  (cons (cons name target-formals)
                        *generic-subprogram-formals*))))
         (else
          (exec-declaration unit env)
          (if (memq (car unit)
                    '(subprogram subprogram-forward subprogram-rename))
              (let* ((registered-formals
                      (if (and (null? formals)
                               (eq? (car unit) 'subprogram-rename)
                               (>= (length unit) 6))
                          (let* ((target-name (list-ref unit 5))
                                 (entry (or (assq target-name
                                                  *generic-subprogram-formals*)
                                            (let ((suffix
                                                   (symbol-last-suffix
                                                    target-name)))
                                              (and suffix
                                                   (assq suffix
                                                         *generic-subprogram-formals*))))))
                            (if entry (cdr entry) formals))
                          formals)))
                (set! *generic-subprogram-formals*
                      (cons (cons (cadr unit) registered-formals)
                            *generic-subprogram-formals*))))))))
    ((package-instantiation)
     (let* ((name (cadr decl))
            (target (caddr decl))
            (resolved (or (expand-package-alias target) target))
            (actual-specs (cadddr decl)))
       (cond
        ((eq? (symbol-last-suffix resolved) 'generic_bounded_length)
         (let* ((frame (make-frame))
                (max (bounded-length-actual actual-specs env))
                (wide-kind
                 (cond
                   ((memq resolved
                          '(ada.strings.wide_wide_bounded.generic_bounded_length
                            wide_wide_bounded.generic_bounded_length))
                    'wide-wide)
                   ((memq resolved
                          '(ada.strings.wide_bounded.generic_bounded_length
                            wide_bounded.generic_bounded_length))
                    'wide)
                   (else #f))))
           (install-bounded-package! name max frame env wide-kind)))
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
        ((or (eq? resolved 'ada.text_io.complex_io)
             (eq? resolved 'complex_io)
             (eq? (symbol-last-suffix resolved) 'complex_io))
         (let* ((frame (make-frame))
                (package-name (actual-package-name actual-specs env)))
           (install-generic-complex-io-package!
            name frame env package-name)))
        ((or (eq? resolved 'ada.text_io.bounded_io)
             (eq? resolved 'bounded_io)
             (eq? (symbol-last-suffix resolved) 'bounded_io))
         (let* ((frame (make-frame))
                (package-name (actual-package-name actual-specs env)))
           (install-bounded-io-package! name frame env package-name)))
        ((or (eq? resolved 'generic_sorting)
             (eq? (symbol-last-suffix resolved) 'generic_sorting))
         (let* ((frame (make-frame))
                (parent-name (package-parent-name resolved))
                (parent-resolved (or (expand-package-alias parent-name)
                                     parent-name))
                (less-spec (container-actual-spec actual-specs '< 0))
                (less-expr (and less-spec (generic-actual-expression less-spec)))
                (comparator (container-comparator-symbol less-expr)))
           (install-vector-sorting-package!
            name frame env parent-resolved comparator)))
        ((or (eq? resolved 'ada.containers.ordered_sets.generic_keys)
             (eq? (symbol-last-suffix resolved) 'generic_keys))
         (let* ((frame (make-frame))
                (parent-name (package-parent-name resolved))
                (parent-resolved (or (expand-package-alias parent-name)
                                     parent-name))
                (key-spec (container-actual-spec actual-specs 'key_type 0))
                (key-fn-spec (container-actual-spec actual-specs 'key 1))
                (less-spec (container-actual-spec actual-specs '< 2))
                (eq-spec (container-actual-spec actual-specs '= 3))
                (key-type (resolve-type-spec
                           (generic-type-actual-spec key-spec) env))
                (key-proc (or (generic-actual-function-procedure key-fn-spec env)
                              (ada-internal-error
                               "Generic_Keys needs a Key function actual")))
                (key-fn
                 (lambda (value)
                   (eval-procedure-call
                    key-proc
                    (list (list 'pos
                                (list 'pref-location
                                      (make-cell #f #f value))))
                    env)))
                (less-comparator
                 (if less-spec
                     (container-comparator-symbol
                      (generic-actual-expression less-spec))
                     '<))
                (eq-comparator
                 (if eq-spec
                     (container-comparator-symbol
                      (generic-actual-expression eq-spec))
                     '=)))
           (install-generic-keys-package!
            name frame env parent-resolved key-type key-fn
            less-comparator eq-comparator)))
        ((or (eq? resolved 'ada.containers.synchronized_queue_interfaces)
             (eq? (symbol-last-suffix resolved) 'synchronized_queue_interfaces))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-queue-interface-package! name frame env element-type)))
        ((or (eq? resolved 'ada.containers.unbounded_synchronized_queues)
             (eq? (symbol-last-suffix resolved) 'unbounded_synchronized_queues))
         (let* ((frame (make-frame))
                (iface-spec (container-actual-spec actual-specs 'queue_interfaces 0))
                (iface-name (queue-actual-package-name iface-spec)))
           (install-queue-package!
            name frame env iface-name #f #f #f #f #f #f)))
        ((or (eq? resolved 'ada.containers.bounded_synchronized_queues)
             (eq? (symbol-last-suffix resolved) 'bounded_synchronized_queues))
         (let* ((frame (make-frame))
                (iface-spec (container-actual-spec actual-specs 'queue_interfaces 0))
                (iface-name (queue-actual-package-name iface-spec))
                (cap-spec (container-actual-spec actual-specs 'default_capacity 1))
                (capacity (and cap-spec
                               (eval-expr (generic-actual-expression cap-spec) env))))
           (install-queue-package!
            name frame env iface-name #t capacity #f #f #f #f)))
        ((or (eq? resolved 'ada.containers.unbounded_priority_queues)
             (eq? (symbol-last-suffix resolved) 'unbounded_priority_queues))
         (let* ((frame (make-frame))
                (iface-spec (container-actual-spec actual-specs 'queue_interfaces 0))
                (iface-name (queue-actual-package-name iface-spec))
                (priority-spec (container-actual-spec actual-specs 'queue_priority 1))
                (get-prio-spec (container-actual-spec actual-specs 'get_priority 2))
                (before-spec (container-actual-spec actual-specs 'before 3))
                (priority-type (and priority-spec
                                    (resolve-type-spec
                                     (generic-type-actual-spec priority-spec) env)))
                (get-proc (and get-prio-spec
                               (generic-actual-function-procedure
                                get-prio-spec env)))
                (element-type (queue-interface-element-type iface-name))
                (priority-fn (and get-proc
                                  (container-hash-function-closure
                                   get-proc (or element-type #f) env)))
                (before (if before-spec
                            (container-comparator-symbol
                             (generic-actual-expression before-spec))
                            '<)))
           (install-queue-package!
            name frame env iface-name #f #f #t priority-type
            priority-fn before)))
        ((or (eq? resolved 'ada.containers.bounded_priority_queues)
             (eq? (symbol-last-suffix resolved) 'bounded_priority_queues))
         (let* ((frame (make-frame))
                (iface-spec (container-actual-spec actual-specs 'queue_interfaces 0))
                (iface-name (queue-actual-package-name iface-spec))
                (priority-spec (container-actual-spec actual-specs 'queue_priority 1))
                (get-prio-spec (container-actual-spec actual-specs 'get_priority 2))
                (before-spec (container-actual-spec actual-specs 'before 3))
                (cap-spec (container-actual-spec actual-specs 'default_capacity 4))
                (capacity (and cap-spec
                               (eval-expr (generic-actual-expression cap-spec) env)))
                (priority-type (and priority-spec
                                    (resolve-type-spec
                                     (generic-type-actual-spec priority-spec) env)))
                (get-proc (and get-prio-spec
                               (generic-actual-function-procedure
                                get-prio-spec env)))
                (element-type (queue-interface-element-type iface-name))
                (priority-fn (and get-proc
                                  (container-hash-function-closure
                                   get-proc (or element-type #f) env)))
                (before (if before-spec
                            (container-comparator-symbol
                             (generic-actual-expression before-spec))
                            '<)))
           (install-queue-package!
            name frame env iface-name #t capacity #t priority-type
            priority-fn before)))
        ((or (eq? resolved 'ada.containers.indefinite_hashed_sets)
             (eq? (symbol-last-suffix resolved) 'indefinite_hashed_sets))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (hash-spec (container-actual-spec actual-specs 'hash 1))
                (eq-spec (container-actual-spec actual-specs 'equivalent_elements 2))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (hash-proc (and hash-spec
                                (generic-actual-function-procedure hash-spec env)))
                (eq-proc (and eq-spec
                              (generic-actual-function-procedure eq-spec env)))
                (hash-fn (if hash-proc
                             (container-hash-function-closure
                              hash-proc element-type env)
                             (lambda (v) 0)))
                (eq-comparator
                 (cond
                   (eq-proc
                    (container-function-value-closure
                     eq-proc element-type env))
                   (eq-spec
                    (container-comparator-symbol
                     (generic-actual-expression eq-spec)))
                   (else '=))))
           (install-hashed-sets-package!
            name frame env element-type eq-comparator hash-fn)))
        ((or (eq? resolved 'ada.containers.bounded_hashed_sets)
             (eq? (symbol-last-suffix resolved) 'bounded_hashed_sets))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (hash-spec (container-actual-spec actual-specs 'hash 1))
                (eq-spec (container-actual-spec actual-specs 'equivalent_elements 2))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (hash-proc (and hash-spec
                                (generic-actual-function-procedure hash-spec env)))
                (eq-proc (and eq-spec
                              (generic-actual-function-procedure eq-spec env)))
                (hash-fn (if hash-proc
                             (container-hash-function-closure
                              hash-proc element-type env)
                             (lambda (v) 0)))
                (eq-comparator
                 (cond
                   (eq-proc
                    (container-function-value-closure
                     eq-proc element-type env))
                   (eq-spec
                    (container-comparator-symbol
                     (generic-actual-expression eq-spec)))
                   (else '=))))
           (install-bounded-hashed-sets-package!
            name frame env element-type eq-comparator hash-fn)))
        ((or (eq? resolved 'ada.containers.hashed_sets)
             (eq? (symbol-last-suffix resolved) 'hashed_sets))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (hash-spec (container-actual-spec actual-specs 'hash 1))
                (eq-spec (container-actual-spec actual-specs 'equivalent_elements 2))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (hash-proc (and hash-spec
                                (generic-actual-function-procedure hash-spec env)))
                (eq-proc (and eq-spec
                              (generic-actual-function-procedure eq-spec env)))
                (hash-fn (if hash-proc
                             (container-hash-function-closure
                              hash-proc element-type env)
                             (lambda (v) 0)))
                (eq-comparator
                 (cond
                   (eq-proc
                    (container-function-value-closure
                     eq-proc element-type env))
                   (eq-spec
                    (container-comparator-symbol
                     (generic-actual-expression eq-spec)))
                   (else '=))))
           (install-hashed-sets-package!
            name frame env element-type eq-comparator hash-fn)))
        ((or (eq? resolved 'ada.containers.indefinite_ordered_sets)
             (eq? (symbol-last-suffix resolved) 'indefinite_ordered_sets))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (less-spec (container-actual-spec actual-specs '< 1))
                (eq-spec (container-actual-spec actual-specs '= 2))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (less-comparator
                 (if less-spec
                     (container-comparator-symbol
                      (generic-actual-expression less-spec))
                     '<))
                (eq-comparator
                 (if eq-spec
                     (container-comparator-symbol
                      (generic-actual-expression eq-spec))
                     '=)))
           (install-ordered-sets-package!
            name frame env element-type less-comparator eq-comparator)))
        ((or (eq? resolved 'ada.containers.bounded_ordered_sets)
             (eq? (symbol-last-suffix resolved) 'bounded_ordered_sets))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (less-spec (container-actual-spec actual-specs '< 1))
                (eq-spec (container-actual-spec actual-specs '= 2))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (less-comparator
                 (if less-spec
                     (container-comparator-symbol
                      (generic-actual-expression less-spec))
                     '<))
                (eq-comparator
                 (if eq-spec
                     (container-comparator-symbol
                      (generic-actual-expression eq-spec))
                     '=)))
           (install-bounded-sets-package!
            name frame env element-type less-comparator eq-comparator)))
        ((or (eq? resolved 'ada.containers.ordered_sets)
             (eq? (symbol-last-suffix resolved) 'ordered_sets))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (less-spec (container-actual-spec actual-specs '< 1))
                (eq-spec (container-actual-spec actual-specs '= 2))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (less-comparator
                 (if less-spec
                     (container-comparator-symbol
                      (generic-actual-expression less-spec))
                     '<))
                (eq-comparator
                 (if eq-spec
                     (container-comparator-symbol
                      (generic-actual-expression eq-spec))
                     '=)))
           (install-ordered-sets-package!
            name frame env element-type less-comparator eq-comparator)))
        ((or (eq? resolved 'ada.containers.bounded_doubly_linked_lists)
             (eq? (symbol-last-suffix resolved) 'bounded_doubly_linked_lists))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-bounded-list-package! name frame env element-type)))
        ((or (eq? resolved 'ada.containers.indefinite_doubly_linked_lists)
             (eq? (symbol-last-suffix resolved) 'indefinite_doubly_linked_lists))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-list-package! name frame env element-type)))
        ((or (eq? resolved 'ada.containers.doubly_linked_lists)
             (eq? (symbol-last-suffix resolved) 'doubly_linked_lists))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-list-package! name frame env element-type)))
        ((or (eq? resolved 'ada.containers.bounded_ordered_maps)
             (eq? (symbol-last-suffix resolved) 'bounded_ordered_maps))
         (let* ((frame (make-frame))
                (key-spec (container-actual-spec actual-specs 'key_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (less-spec (container-actual-spec actual-specs '< 2))
                (eq-spec (container-actual-spec actual-specs '= 3))
                (key-type (resolve-type-spec
                           (generic-type-actual-spec key-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (less-comparator
                 (if less-spec
                     (container-comparator-symbol
                      (generic-actual-expression less-spec))
                     '<))
                (eq-comparator
                 (if eq-spec
                     (container-comparator-symbol
                      (generic-actual-expression eq-spec))
                     '=)))
           (install-bounded-maps-package!
            name frame env key-type element-type
            less-comparator eq-comparator)))
        ((or (eq? resolved 'ada.containers.bounded_hashed_maps)
             (eq? (symbol-last-suffix resolved) 'bounded_hashed_maps))
         (let* ((frame (make-frame))
                (key-spec (container-actual-spec actual-specs 'key_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (hash-spec (container-actual-spec actual-specs 'hash 2))
                (eq-spec (container-actual-spec actual-specs 'equivalent_keys 3))
                (key-type (resolve-type-spec
                           (generic-type-actual-spec key-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (hash-proc (and hash-spec
                                (generic-actual-function-procedure
                                 hash-spec env)))
                (eq-proc (and eq-spec
                              (generic-actual-function-procedure eq-spec env)))
                (hash-fn (if hash-proc
                             (container-hash-function-closure
                              hash-proc key-type env)
                             (lambda (v) 0)))
                (eq-comparator
                 (cond
                   (eq-proc
                    (container-function-value-closure
                     eq-proc key-type env))
                   (eq-spec
                    (container-comparator-symbol
                     (generic-actual-expression eq-spec)))
                   (else '=))))
           (install-bounded-hashed-maps-package!
            name frame env key-type element-type
            eq-comparator hash-fn)))
        ((or (eq? resolved 'ada.containers.indefinite_hashed_maps)
             (eq? (symbol-last-suffix resolved) 'indefinite_hashed_maps))
         (let* ((frame (make-frame))
                (key-spec (container-actual-spec actual-specs 'key_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (hash-spec (container-actual-spec actual-specs 'hash 2))
                (eq-spec (container-actual-spec actual-specs 'equivalent_keys 3))
                (key-type (resolve-type-spec
                           (generic-type-actual-spec key-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (hash-proc (and hash-spec
                                (generic-actual-function-procedure
                                 hash-spec env)))
                (eq-proc (and eq-spec
                              (generic-actual-function-procedure eq-spec env)))
                (hash-fn (if hash-proc
                             (container-hash-function-closure
                              hash-proc key-type env)
                             (lambda (v) 0)))
                (eq-comparator
                 (cond
                   (eq-proc
                    (container-function-value-closure
                     eq-proc key-type env))
                   (eq-spec
                    (container-comparator-symbol
                     (generic-actual-expression eq-spec)))
                   (else '=))))
           (install-hashed-maps-package!
            name frame env key-type element-type
            eq-comparator hash-fn)))
        ((or (eq? resolved 'ada.containers.hashed_maps)
             (eq? (symbol-last-suffix resolved) 'hashed_maps))
         (let* ((frame (make-frame))
                (key-spec (container-actual-spec actual-specs 'key_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (hash-spec (container-actual-spec actual-specs 'hash 2))
                (eq-spec (container-actual-spec actual-specs 'equivalent_keys 3))
                (key-type (resolve-type-spec
                           (generic-type-actual-spec key-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (hash-proc (and hash-spec
                                (generic-actual-function-procedure
                                 hash-spec env)))
                (eq-proc (and eq-spec
                              (generic-actual-function-procedure eq-spec env)))
                (hash-fn (if hash-proc
                             (container-hash-function-closure
                              hash-proc key-type env)
                             (lambda (v) 0)))
                (eq-comparator
                 (cond
                   (eq-proc
                    (container-function-value-closure
                     eq-proc key-type env))
                   (eq-spec
                    (container-comparator-symbol
                     (generic-actual-expression eq-spec)))
                   (else '=))))
           (install-hashed-maps-package!
            name frame env key-type element-type
            eq-comparator hash-fn)))
        ((or (eq? resolved 'ada.containers.bounded_vectors)
             (eq? (symbol-last-suffix resolved) 'bounded_vectors))
         (let* ((frame (make-frame))
                (index-spec (container-actual-spec actual-specs 'index_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (index-type (resolve-type-spec
                             (generic-type-actual-spec index-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-bounded-vectors-package!
            name frame env index-type element-type)))
        ((or (eq? resolved 'ada.containers.indefinite_ordered_maps)
             (eq? (symbol-last-suffix resolved) 'indefinite_ordered_maps))
         (let* ((frame (make-frame))
                (key-spec (container-actual-spec actual-specs 'key_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (less-spec (container-actual-spec actual-specs '< 2))
                (eq-spec (container-actual-spec actual-specs '= 3))
                (key-type (resolve-type-spec
                           (generic-type-actual-spec key-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (less-comparator
                 (if less-spec
                     (container-comparator-symbol
                      (generic-actual-expression less-spec))
                     '<))
                (eq-comparator
                 (if eq-spec
                     (container-comparator-symbol
                      (generic-actual-expression eq-spec))
                     '=)))
           (install-ordered-maps-package!
            name frame env key-type element-type
            less-comparator eq-comparator)))
        ((or (eq? resolved 'ada.containers.ordered_maps)
             (eq? (symbol-last-suffix resolved) 'ordered_maps))
         (let* ((frame (make-frame))
                (key-spec (container-actual-spec actual-specs 'key_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (less-spec (container-actual-spec actual-specs '< 2))
                (eq-spec (container-actual-spec actual-specs '= 3))
                (key-type (resolve-type-spec
                           (generic-type-actual-spec key-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env))
                (less-comparator
                 (if less-spec
                     (container-comparator-symbol
                      (generic-actual-expression less-spec))
                     '<))
                (eq-comparator
                 (if eq-spec
                     (container-comparator-symbol
                      (generic-actual-expression eq-spec))
                     '=)))
           (install-ordered-maps-package!
            name frame env key-type element-type
            less-comparator eq-comparator)))
        ((or (eq? resolved 'ada.containers.indefinite_multiway_trees)
             (eq? (symbol-last-suffix resolved) 'indefinite_multiway_trees))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-tree-package! name frame env element-type #f)))
        ((or (eq? resolved 'ada.containers.bounded_multiway_trees)
             (eq? (symbol-last-suffix resolved) 'bounded_multiway_trees))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-tree-package! name frame env element-type #t)))
        ((or (eq? resolved 'ada.containers.multiway_trees)
             (eq? (symbol-last-suffix resolved) 'multiway_trees))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-tree-package! name frame env element-type #f)))
        ((or (eq? resolved 'ada.containers.indefinite_holders)
             (eq? (symbol-last-suffix resolved) 'indefinite_holders))
         (let* ((frame (make-frame))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-holder-package! name frame env element-type)))
        ((or (eq? resolved 'ada.containers.indefinite_vectors)
             (eq? (symbol-last-suffix resolved) 'indefinite_vectors))
         (let* ((frame (make-frame))
                (index-spec (container-actual-spec actual-specs 'index_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (index-type (resolve-type-spec
                             (generic-type-actual-spec index-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-vectors-package! name frame env index-type element-type)))
        ((or (eq? resolved 'ada.containers.vectors)
             (eq? (symbol-last-suffix resolved) 'vectors))
         (let* ((frame (make-frame))
                (index-spec (container-actual-spec actual-specs 'index_type 0))
                (element-spec (container-actual-spec actual-specs 'element_type 1))
                (index-type (resolve-type-spec
                             (generic-type-actual-spec index-spec) env))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-vectors-package! name frame env index-type element-type)))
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
               '(enumeration_io integer_io modular_io float_io fixed_io decimal_io))
         (let* ((frame (make-frame))
                (suffix (symbol-last-suffix resolved))
                (actual (car actual-specs))
                (type (resolve-type-spec actual env)))
           (install-numeric-io-package! suffix type frame env)
           (register-package-frame! name frame)
           (mirror-package! name frame env)))
        (else
     (let* ((template
             (or (find-generic-package-template target)
                 (let ((suffix (symbol-last-suffix target)))
                   (and suffix (find-generic-package-template suffix)))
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
          (case (car formal)
            ((type)
             (define-in-frame! formal-frame 1 (cadr formal)
                               (resolve-type-spec
                                (generic-type-actual-spec actual-spec)
                                env)))
            ((subprogram)
             (let* ((expr (generic-actual-expression actual-spec))
                    (proc (resolve-generic-actual-subprogram expr env))
                    (profile-env (cons formal-frame env))
                    (matches?
                     (if (overload-set? proc)
                         (any (lambda (candidate)
                                (formal-subprogram-profile-matches?
                                 formal candidate profile-env))
                              (overload-set-procs proc))
                         (formal-subprogram-profile-matches?
                          formal proc profile-env))))
               (if (not matches?)
                   (ada-internal-error
                    (string-append
                     "generic actual subprogram '"
                     (symbol->string (cadr formal))
                     "' does not match formal profile")))
               (define-proc! (cadr formal) proc (list formal-frame))))
            ((package)
             (let* ((expr (generic-actual-expression actual-spec))
                    (pkg-name (generic-actual-subprogram-name expr))
                    (resolved (and pkg-name (expand-package-alias pkg-name)))
                    (pkg-name (or resolved pkg-name))
                    (pkg-frame (and pkg-name (find-package-frame pkg-name))))
               (if (not pkg-frame)
                   (ada-internal-error
                    (string-append "generic package actual not found: "
                                   (if pkg-name
                                       (symbol->string pkg-name)
                                       "<invalid>")))
                   (begin
                     (let* ((formal-target (caddr formal))
                            (origin-entry
                             (and pkg-name
                                  (assq pkg-name *package-instance-origins*)))
                            (origin (if origin-entry
                                        (cdr origin-entry)
                                        #f)))
                       (when (and (symbol? formal-target)
                                  (not (equal?
                                        (or origin pkg-name)
                                        formal-target)))
                         (ada-internal-error
                          (string-append
                           "generic formal package actual '"
                           (symbol->string pkg-name)
                           "' is not an instance of '"
                           (symbol->string formal-target) "'"))))
                     (mirror-package! (cadr formal) pkg-frame
                                      (list formal-frame))))))
            (else
             (let* ((name (cadr formal))
                    (mode (caddr formal))
                    (type (resolve-type-spec (cadddr formal)
                                             (cons formal-frame env)))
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
                     (register-string-bound-for-type! type value)
                     (define-object! name
                                     (make-cell type
                                                (if (eq? mode 'in) #f #t)
                                                value)
                                     (list formal-frame))))))))
        formals actual-specs)
       (register-package-frame! name frame)
       (apply-use-clauses! (cadddr spec) frame env)
       (exec-declarations (caddr spec) penv)
       (when body-decls
         (let ((body-env
                (let ((captured (vector-ref template 6)))
                  (if captured
                      (cons frame
                            (cons formal-frame
                                  (append captured env)))
                      penv))))
           (exec-declarations body-decls body-env)
           (let ((signal (execute-body body-stmts body-env)))
             (when (not (eq? signal 'normal))
               (ada-internal-error
                "invalid control signal in generic package body")))))
       (set! *package-instance-origins*
             (cons (cons name target) *package-instance-origins*))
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
            (template (find-generic-package-template name)))
       (if template
           (begin
             (vector-set! template 4 decls)
             (vector-set! template 5 stmts)
             (vector-set! template 6 env))
           (let* ((frame (or (find-package-frame name)
                             (ada-internal-error "package body without spec")))
                  (penv (package-scope-env frame name env)))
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
            (type-desc (guard (e (#t #f)) (lookup-type name env)))
            (target-type (or (and type-desc (type-name type-desc))
                             (symbol-last-suffix name)
                             name))
            (operators '(= /= < <= > >= + - * / ** & and or xor not abs mod rem)))
       (when frame
         (for-each
          (lambda (entry)
            (when (memq (car entry) operators)
              (let* ((value (cdr entry))
                     (procs (if (overload-set? value)
                                (overload-set-procs value)
                                (list value)))
                     (matching
                      (let loop ((ps procs) (acc '()))
                        (cond ((null? ps) (reverse acc))
                              ((or (builtin? (car ps))
                                   (and (procedure-value? (car ps))
                                        (let ((ptype
                                               (procedure-primitive-type
                                                (car ps))))
                                          (and ptype
                                               (eq? ptype target-type)))))
                               (loop (cdr ps) (cons (car ps) acc)))
                              (else (loop (cdr ps) acc))))))
                (when (pair? matching)
                  (let ((binding (if (null? (cdr matching))
                                     (car matching)
                                     (make-overload-set matching))))
                    (import-visible-binding! (car env) 2 (car entry)
                                             binding frame))))))
          (reverse (frame-slot frame 2))))))
    ((use-all-type-clause)
     (let* ((name (cadr decl))
            (pkg (package-parent-name name))
            (pkg (or (and pkg (expand-package-alias pkg)) pkg))
            (frame (and pkg (find-package-frame pkg)))
            (type-desc (guard (e (#t #f)) (lookup-type name env)))
            (target-type (or (and type-desc (type-name type-desc))
                             (symbol-last-suffix name)
                             name))
            (operators '(= /= < <= > >= + - * / ** & and or xor not abs mod rem)))
       (when (and frame type-desc (enum-type? type-desc))
         (for-each
          (lambda (literal)
            (when (symbol? literal)
              (let ((entry (assq literal (frame-slot frame 0))))
                (when entry
                  (import-visible-binding! (car env) 0 literal
                                           (cdr entry) frame)))))
          (enum-literals type-desc)))
       (when frame
         (for-each
          (lambda (entry)
            (when (memq (car entry) operators)
              (let* ((value (cdr entry))
                     (procs (if (overload-set? value)
                                (overload-set-procs value)
                                (list value)))
                     (matching
                      (let loop ((ps procs) (acc '()))
                        (cond ((null? ps) (reverse acc))
                              ((or (builtin? (car ps))
                                   (and (procedure-value? (car ps))
                                        (let ((ptype
                                               (procedure-primitive-type
                                                (car ps))))
                                          (and ptype
                                               (eq? ptype target-type)))))
                               (loop (cdr ps) (cons (car ps) acc)))
                              (else (loop (cdr ps) acc))))))
                (when (pair? matching)
                  (let ((binding (if (null? (cdr matching))
                                     (car matching)
                                     (make-overload-set matching))))
                    (import-visible-binding! (car env) 2 (car entry)
                                             binding frame))))))
          (reverse (frame-slot frame 2))))))
    ((representation-attribute)
     (let* ((target (cadr decl))
            (attr (caddr decl))
            (expr (cadddr decl))
            (type (lookup-type target env))
            (value (eval-representation-attribute-expression
                    attr expr env)))
       (if type
           (begin
             (set-type-representation! (type-name type) attr value)
             (set-type-representation! target attr value))
           (when (lookup-object target env)
             (set-type-representation! target attr value)))
       #f))
    ((representation-use)
     (let* ((target (cadr decl))
            (expr (caddr decl))
            (type (lookup-type target env)))
       (when type
         (let ((codes
                (if (and (pair? type) (enum-type? type)
                         (pair? expr) (eq? (car expr) 'aggregate))
                    (let* ((literals (enum-literals type))
                           (n (length literals))
                           (codes (let loop ((i 0) (acc '()))
                                    (if (= i n) (reverse acc)
                                        (loop (+ i 1) (cons i acc))))))
                      (for-each
                       (lambda (assoc)
                         (let* ((shape (car assoc))
                                (key (if (eq? shape 'named)
                                         (cadr assoc)
                                         #f))
                                (value-expr (if (eq? shape 'named)
                                                (caddr assoc)
                                                (cadr assoc))))
                           (when (and (pair? key) (eq? (car key) 'name))
                             (set! key (cadr key)))
                           (when (symbol? key)
                             (let loop ((ls literals) (i 0))
                               (cond ((null? ls) #f)
                                     ((eq? (car ls) key)
                                      (set-car! (list-tail codes i)
                                                (eval-expr value-expr env)))
                                     (else (loop (cdr ls) (+ i 1))))))))
                       (cadr expr))
                      codes)
                    (list 'enum_representation expr))))
           (set-type-representation! (type-name type) 'enum_representation expr)
           (set-type-representation! target 'enum_representation expr)
           (when (and (pair? type) (enum-type? type))
             (set-type-representation! (type-name type) 'enum_codes codes)
             (set-type-representation! target 'enum_codes codes))))
       #f))
    ((representation-record)
     (let* ((target (cadr decl))
            (at-mod-expr (caddr decl))
            (components (cadddr decl))
            (type (lookup-type target env)))
       (when type
         (let ((at-mod (and at-mod-expr (eval-expr at-mod-expr env)))
               (layout
                (map (lambda (component)
                       (let ((names (car component))
                             (offset-expr (cadr component))
                             (low-expr (caddr component))
                             (high-expr (cadddr component)))
                         (list names
                               (eval-expr offset-expr env)
                               (eval-expr low-expr env)
                               (eval-expr high-expr env))))
                     components)))
           (set-type-representation! (type-name type) 'record_layout layout)
           (set-type-representation! target 'record_layout layout)
           (when at-mod
             (set-type-representation! (type-name type)
                                       'record_at_mod at-mod)
             (set-type-representation! target 'record_at_mod at-mod))))
       #f))
    ((pragma-pack)
     (for-each
      (lambda (target)
        (let ((type (lookup-type target env)))
          (when type
            (set-type-representation! (type-name type) 'packed #t)
            (set-type-representation! target 'packed #t))))
      (cadr decl))
     #f)
    ((with-clause) (if #f #f))
    (else (ada-internal-error "unknown declaration"))))

(define (exec-declarations decls env)
  (for-each (lambda (d) (exec-declaration d env)) decls)
  env)

;; ---------------------------------------------------------------------------
;;; Statements
;; ---------------------------------------------------------------------------

(define (label-name-matches? actual requested)
  (or (eq? actual requested)
      (let ((suffix (symbol-last-suffix requested)))
        (and suffix (eq? actual suffix)))))

(define (find-label-index label stmts)
  (let loop ((rest stmts) (index 0))
    (cond
      ((null? rest) #f)
      ((label-name-matches? (statement-label (car rest)) label) index)
      (else (loop (cdr rest) (+ index 1))))))

(define (execute-statements stmts env)
  (let loop ((rest stmts))
    (if (null? rest)
        'normal
        (let ((signal (execute-statement (car rest) env)))
          (cond
            ((eq? signal 'normal) (loop (cdr rest)))
            ((and (pair? signal) (eq? (car signal) 'goto))
             (let ((index (find-label-index (cadr signal) stmts)))
               (if index
                   (loop (list-tail stmts index))
                   signal)))
            (else signal))))))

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

(define (ast-has-target-name? expr)
  (cond ((not (pair? expr)) #f)
        ((eq? (car expr) 'target-name) #t)
        (else
         (let loop ((xs expr))
           (cond ((not (pair? xs))
                  (ast-has-target-name? xs))
                 ((ast-has-target-name? (car xs)) #t)
                 (else (loop (cdr xs))))))))

(define (eval-assignment-source type expr env)
  (if (and (array-type? type)
           (aggregate-expression? expr)
           (let ((assocs (cadr expr)))
             (and (any (lambda (assoc)
                         (memq (car assoc) '(named choices)))
                       assocs)
                  (not (any (lambda (assoc)
                              (eq? (car assoc) 'others))
                            assocs)))))
      (call-with-shared-aggregate-choice-cache
       (lambda ()
         (let* ((inferred (inferred-aggregate-array-type type (cadr expr) env))
                (saved-share *share-next-aggregate-cache*))
           (set! *share-next-aggregate-cache* #t)
           (guard (e (#t
                      (set! *share-next-aggregate-cache* saved-share)
                      (raise e)))
             (let ((result (eval-aggregate (cadr expr) inferred env)))
               (set! *share-next-aggregate-cache* saved-share)
               result)))))
      (eval-expr-typed expr env type)))

(define (coerce-array-assignment type value env)
  (if (and (array-type? type) (array-value? value))
      (let* ((target-dims (array-type-dims type))
             (source-dims (array-value-dims value)))
        (cond
          ((not (= (length target-dims) (length source-dims)))
           (raise-constraint! "array assignment rank mismatch"))
          ((any (lambda (d) (dim-unbounded? d))
                target-dims)
           value)
          ((= (length target-dims) 1)
           (let* ((target-dim (car target-dims))
                  (source-dim (car source-dims))
                  (index-type (and (symbol? (car target-dim))
                                   (lookup-type (car target-dim) env))))
             (when (and index-type
                        (not (dim-null-range?
                              (cadr source-dim) (caddr source-dim)))
                        (not (and (bound-in-index-subtype?
                                   (cadr source-dim) index-type)
                                  (bound-in-index-subtype?
                                   (caddr source-dim) index-type))))
               (raise-constraint!
                "array assignment bound outside index subtype"))
             (if (not (= (dim-count target-dim)
                         (dim-count source-dim)))
                 (raise-constraint! "array assignment length mismatch")
                 (make-array-value-dims
                  type target-dims (array-value-elems value)))))
          (else
           (let loop ((ts target-dims) (ss source-dims))
             (cond
               ((null? ts)
                (make-array-value-dims
                 type target-dims (array-value-elems value)))
               ((let* ((td (car ts))
                       (sd (car ss))
                       (it (and (symbol? (car td))
                                (lookup-type (car td) env))))
                  (and it
                       (not (dim-null-range? (cadr sd) (caddr sd)))
                       (not (and (bound-in-index-subtype?
                                  (cadr sd) it)
                                 (bound-in-index-subtype?
                                  (caddr sd) it)))))
                (raise-constraint!
                 "array assignment bound outside index subtype"))
               ((not (= (dim-count (car ts)) (dim-count (car ss))))
                (raise-constraint! "array assignment length mismatch"))
               (else (loop (cdr ts) (cdr ss))))))))
      value))

(define (access-designated-assignment-target? expr env)
  (and (pair? expr)
       (eq? (car expr) 'select)
       (eq? (caddr expr) 'all)
       (let ((base (guard (e (#t #f)) (eval-expr (cadr expr) env))))
         (and (access-value? base) #t))))

(define (check-record-discriminant-assignment! type value target
                                               access-target?)
  (let ((old (location-get target)))
    (when (and (record-value? old) (record-value? value)
               (or access-target?
                   (record-value-constrained? old)))
      (let* ((discs (record-discriminants type))
             (old-type (record-value-type old))
             (discs (if (pair? discs) discs
                        (record-discriminants old-type))))
        (for-each
         (lambda (disc)
           (let* ((name (car disc))
                  (old-entry (assq name (record-value-fields old)))
                  (new-entry (assq name (record-value-fields value))))
             (when (and old-entry new-entry
                        (not (value-equal? (location-get (cdr old-entry))
                                           (location-get (cdr new-entry)))))
               (raise-constraint!
                "cannot change discriminant component by assignment"))))
         discs)))))

(define (effective-assignment-type type value)
  (cond
    ((and (array-type? type)
          (any (lambda (d) (dim-unbounded? d))
               (array-type-dims type))
          (array-value? value)
          (= (length (array-type-dims type))
             (length (array-value-dims value))))
     (let ((dims (array-value-dims value)))
       (make-array-type-dims
        (type-name type)
        (array-index-name type)
        (cadr (car dims)) (caddr (car dims))
        (array-element-type type)
        (array-base-name type)
        dims)))
    ((and (string-type? type)
          (not (string-high type))
          (string? value))
     (make-string-type (type-name type)
                       (string-lower-bound value)
                       (string-upper-bound value)))
    (else type)))

(define (execute-container-iterator-for var iterator reverse? body env)
  (let ((cursors (container-vector-iterator-cursors iterator reverse?))
        (cursor-type (container-vector-iterator-cursor-type iterator))
        (token (container-iterator-begin! iterator)))
    (guard (e (#t (container-iterator-end! token) (raise e)))
      (let ((result
             (let loop ((cs cursors))
               (if (null? cs)
                   'normal
                   (let* ((frame (make-frame))
                          (current (car cs))
                          (location
                           (make-location cursor-type #f
                                          (lambda () current)
                                          (lambda (v) (set! current v)))))
                     (define-object! var location (list frame))
                     (let ((signal (execute-statements body (cons frame env))))
                       (cond
                         ((eq? signal 'normal) (loop (cdr cs)))
                         ((and (pair? signal) (eq? (car signal) 'exit)
                               (or (not (cadr signal)) (eq? (cadr signal) #f)))
                          'normal)
                         (else signal))))))))
        (container-iterator-end! token)
        result))))

(define (execute-statement stmt env)
  (set! *current-stmt* stmt)
  (case (car stmt)
    ((assign)
     (let* ((rhs-expr (caddr stmt))
            (saved-rhs-hint *assignment-rhs-expr*)
            (target
             (begin
               (set! *assignment-rhs-expr* rhs-expr)
               (if (and (pair? (cadr stmt)) (eq? (car (cadr stmt)) 'name))
                   (let ((loc (eval-lvalue (cadr stmt) env)))
                     (set! *assignment-rhs-expr* saved-rhs-hint)
                     loc)
                   (guard (e (#t
                              (set! *assignment-rhs-expr* saved-rhs-hint)
                              (raise e)))
                     (let ((loc (eval-lvalue (cadr stmt) env)))
                       (set! *assignment-rhs-expr* saved-rhs-hint)
                       loc)))))
            (nominal-type (location-type target))
            (old-value (location-get target)))
       (if (and (scalar-type? nominal-type)
                (not (assq (type-name nominal-type) *modular-types*))
                (not (controlled-contains? nominal-type)))
           (let* ((type (effective-assignment-type nominal-type old-value))
                  (value
                   (if (ast-has-target-name? rhs-expr)
                       (let ((saved-target *assignment-target-location*))
                         (set! *assignment-target-location* target)
                         (guard (e (#t
                                    (set! *assignment-target-location*
                                          saved-target)
                                    (raise e)))
                           (let ((result
                                  (eval-assignment-source
                                   type rhs-expr env)))
                             (set! *assignment-target-location* saved-target)
                             result)))
                       (eval-assignment-source type rhs-expr env))))
             (location-set! target
                            (require-type type value "assignment"))
             'normal)
           (let* ((_ (container-check-assignment-tamper! old-value))
                  (type (effective-assignment-type nominal-type old-value))
                  (value
                   (if (ast-has-target-name? rhs-expr)
                       (let ((saved-target *assignment-target-location*))
                         (set! *assignment-target-location* target)
                         (guard (e (#t
                                    (set! *assignment-target-location*
                                          saved-target)
                                    (raise e)))
                           (let ((result
                                  (eval-assignment-source
                                   type rhs-expr env)))
                             (set! *assignment-target-location* saved-target)
                             result)))
                       (eval-assignment-source type rhs-expr env)))
                  (value (let ((entry (and (scalar-type? type)
                                           (assq (type-name type) *modular-types*))))
                           (if (and entry (exact-integer-value? value))
                               (modulo value (cdr entry))
                               value)))
                  (coerced
                   (container-preserve-assignment!
                    old-value
                    (copy-value
                     (coerce-record-assignment
                      type
                      (coerce-array-assignment
                       type
                       (require-type type value "assignment")
                       env))))))
             (check-record-discriminant-assignment!
              type coerced target
              (access-designated-assignment-target? (cadr stmt) env))
             (if (controlled-contains? type)
                 (controlled-tree-operation! 'finalize type target env))
             (location-set! target
                            (register-string-bound-for-type! type coerced))
             (when (controlled-contains? type)
               (controlled-tree-operation! 'adjust type target env))
             'normal))))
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
     (let* ((selector-expr (cadr stmt))
            (value (eval-expr selector-expr env))
            (selector-type (case-selector-type selector-expr value env))
            (alternatives (caddr stmt)))
       (let loop ((alts alternatives))
         (if (null? alts)
             (raise-constraint! "case has no matching alternative")
             (let* ((alt (car alts))
                    (choices (car alt))
                    (body (cadr alt)))
               (if (or (and (pair? choices) (eq? (caar choices) 'others-choice))
                       (any (lambda (choice)
                              (and (not (eq? (car choice) 'others-choice))
                                   (case-parsed-choice-matches?
                                    choice value selector-type env)))
                            choices))
                   (execute-statements body env)
                   (loop (cdr alts))))))))
    ((for)
     (let* ((var (cadr stmt))
            (reverse? (caddr stmt))
            (range-spec (cadddr stmt))
            (body (car (cddddr stmt)))
            (range (eval-expr range-spec env))
            (range-type (if (or (scalar-type? range) (enum-type? range))
                            range
                            #f)))
       (if (container-iterator? range)
           (execute-container-iterator-for var range reverse? body env)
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
                 (valid (<= (discrete-compare raw-low raw-high) 0))
                 (static-values
                  (if range-type
                      (static-predicate-loop-values range-type)
                      #f)))
            (define-object! var
                            (make-location var-type #f
                                           (lambda () (location-get cell))
                                           (lambda (v) (location-set! cell v)))
                            (list frame))
            (if (not valid)
                'normal
                (let ((loop-env (cons frame env)))
                  (if (and (not range-type)
                           (not reverse?)
                           (exact-integer-value? low)
                           (exact-integer-value? high))
                      (let loop ((value low))
                        (if (> value high)
                            'normal
                            (begin
                              (location-set! cell value)
                              (let ((signal
                                     (execute-statements body loop-env)))
                                (cond
                                  ((eq? signal 'normal)
                                   (loop (+ value 1)))
                                  ((and (pair? signal)
                                        (eq? (car signal) 'exit)
                                        (or (not (cadr signal))
                                            (eq? (cadr signal) #f)))
                                   'normal)
                                  (else signal))))))
                      (let ()
                        (define (past-end? value)
                          (if reverse?
                              (<= (discrete-compare value high) 0)
                              (>= (discrete-compare value high) 0)))
                        (define (next-value value)
                          (if reverse?
                              (discrete-prev value)
                              (discrete-next value)))
                        (define (run-one value)
                          (location-set! cell value)
                          (execute-statements body loop-env))
                        (define (run-candidates values)
                          (if (null? values)
                              'normal
                              (let ((signal (run-one (car values))))
                                (cond
                                  ((eq? signal 'normal)
                                   (run-candidates (cdr values)))
                                  ((and (pair? signal)
                                        (eq? (car signal) 'exit)
                                        (or (not (cadr signal))
                                            (eq? (cadr signal) #f)))
                                   'normal)
                                  (else signal)))))
                        (if static-values
                            (run-candidates
                             (if reverse?
                                 (reverse static-values)
                                 static-values))
                            (let loop ((value low))
                              (if (and range-type
                                       (not (value-satisfies-static-predicates?
                                             range-type value)))
                                  (if (past-end? value)
                                      'normal
                                      (loop (next-value value)))
                                  (let ((signal (run-one value)))
                                    (cond
                                      ((eq? signal 'normal)
                                       (if (past-end? value)
                                           'normal
                                           (loop (next-value value))))
                                      ((and (pair? signal)
                                            (eq? (car signal) 'exit)
                                            (or (not (cadr signal))
                                                (eq? (cadr signal) #f)))
                                       'normal)
                                      (else signal))))))))))))))))
    ((for-of)
     (let* ((var (cadr stmt))
            (reverse? (caddr stmt))
            (sequence (eval-expr (cadddr stmt) env))
            (body (car (cddddr stmt))))
       (define (run-indexed n elem-type getter setter)
         (let loop ((i (if reverse? (- n 1) 0)))
           (if (or (and reverse? (< i 0))
                   (and (not reverse?) (>= i n)))
               'normal
               (let* ((frame (make-frame))
                      (location
                       (make-location elem-type #t
                                      (lambda () (getter i))
                                      (lambda (v) (setter i v)))))
                 (define-object! var location (list frame))
                 (let ((signal (execute-statements body
                                                   (cons frame env))))
                   (cond
                     ((eq? signal 'normal)
                      (loop (+ i (if reverse? -1 1))))
                     ((and (pair? signal) (eq? (car signal) 'exit)
                           (or (not (cadr signal))
                               (eq? (cadr signal) #f)))
                      'normal)
                     (else signal)))))))
       (cond
         ((container-vector-value? sequence)
          (let ((token (container-for-of-begin! sequence))
                (locations (container-vector-for-of-locations
                            sequence reverse?)))
            (guard (e (#t (container-for-of-end! token) (raise e)))
              (let ((result
                     (let loop ((rest locations))
                       (if (null? rest)
                           'normal
                           (let* ((frame (make-frame))
                                  (location (car rest)))
                             (define-object! var location (list frame))
                             (let ((signal (execute-statements body
                                                               (cons frame env))))
                               (cond
                                 ((eq? signal 'normal) (loop (cdr rest)))
                                 ((and (pair? signal) (eq? (car signal) 'exit)
                                       (or (not (cadr signal))
                                           (eq? (cadr signal) #f)))
                                  'normal)
                                 (else signal))))))))
                (container-for-of-end! token)
                result))))
         ((array-value? sequence)
          (let* ((elems (array-value-elems sequence))
                 (elem-type (array-element-type (array-value-type sequence)))
                 (offsets (array-canonical-offsets sequence))
                 (ordered (if reverse?
                              (reverse offsets)
                              offsets)))
            (let loop ((rest ordered))
              (if (null? rest)
                  'normal
                  (let* ((index (car rest))
                         (frame (make-frame))
                         (location
                          (make-location elem-type #t
                                         (lambda ()
                                           (vector-ref elems index))
                                         (lambda (v)
                                           (vector-set! elems index v)))))
                    (define-object! var location (list frame))
                    (let ((signal (execute-statements body
                                                      (cons frame env))))
                      (cond
                        ((eq? signal 'normal) (loop (cdr rest)))
                        ((and (pair? signal) (eq? (car signal) 'exit)
                              (or (not (cadr signal))
                                  (eq? (cadr signal) #f)))
                         'normal)
                        (else signal))))))))
         ((string? sequence)
          (let ((n (string-length sequence))
                (char-type (lookup-type 'character env)))
            (run-indexed n char-type
                         (lambda (i) (string-ref sequence i))
                         (lambda (i v) (string-set! sequence i v)))))
         (else
          (ada-internal-error "for .. of requires an array or string")))))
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
         (let* ((return-type *return-type*)
                (value (eval-expr-typed (cadr stmt) env return-type))
                (value (if return-type
                           (require-type return-type value "return statement")
                           value))
                (value
                 (if (and return-type (controlled-contains? return-type))
                     ;; Build and adjust the function result before local
                     ;; blocks/frames are finalized.
                     (let* ((copy (copy-value value))
                            (tmp (make-cell return-type #t copy)))
                       (controlled-tree-operation! 'adjust return-type tmp env)
                       (location-get tmp))
                     value)))
           (list 'return value))))
    ((accept-stmt) (execute-accept-stmt stmt env))
    ((select-stmt) (execute-select-stmt stmt env))
    ((delay-stmt)
     (if *current-task*
         (begin
           (clear-task-wait! *current-task*)
           (yield-current-task! #t))
         (resume-suspended-tasks!))
     'normal)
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
    ((labeled)
     (let* ((label (cadr stmt))
            (target (caddr stmt)))
       (if (and (pair? target) (eq? (car target) 'block))
           (let ((frame (make-frame))
                 (decls (cadr target))
                 (body (caddr target))
                 (saved-level (current-accessibility-level)))
             (set-accessibility-level! (+ saved-level 1))
             (let ((block-env (cons frame env)))
               (let ((signal
                      (guard (e (#t
                                 (set-accessibility-level! saved-level)
                                 (finalize-controlled-in-frame! frame)
                                 (raise e)))
                        (exec-declarations decls block-env)
                        (mirror-package! label frame block-env)
                        (execute-body body block-env))))
                 (set-accessibility-level! saved-level)
                 (finalize-controlled-in-frame! frame)
                 signal)))
           (let ((signal (execute-statement target env)))
             (if (and (pair? target)
                      (memq (car target) '(for for-of while loop))
                      (pair? signal)
                      (eq? (car signal) 'exit)
                      (eq? (cadr signal) label))
                 'normal
                 signal)))))
    ((goto)
     (list 'goto (cadr stmt)))
    ((null-stmt) 'normal)
    ((pragma-assert)
     (when (eq? *assert-check-policy* 'check)
       (let ((condition (eval-expr (cadr stmt) env)))
         (unless (boolean-value? condition)
           (ada-internal-error "Assert condition is not Boolean"))
         (unless condition
           (let* ((message-expr (and (pair? (cddr stmt)) (caddr stmt)))
                  (message (if message-expr
                               (let ((value (eval-expr message-expr env)))
                                 (if (string? value)
                                     value
                                     "Assertion failed"))
                               "Assertion failed")))
             (raise-assertion! message)))))
     'normal)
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
           (body (caddr stmt))
           (saved-level (current-accessibility-level)))
       (set-accessibility-level! (+ saved-level 1))
       (let ((block-env (cons frame env)))
         (let ((signal
                (guard (e (#t
                           (set-accessibility-level! saved-level)
                           (finalize-controlled-in-frame! frame)
                           (raise e)))
                  (exec-declarations decls block-env)
                  (activate-tasks-in-frame! frame)
                  (execute-body body block-env))))
           (set-accessibility-level! saved-level)
           (drain-runnable-tasks!)
           (finalize-controlled-in-frame! frame)
           signal))))
    (else (ada-internal-error "unknown statement"))))

;; ---------------------------------------------------------------------------
;;; Program execution and checking
;; ---------------------------------------------------------------------------

;;; Multi-unit programs and packages
;; ---------------------------------------------------------------------------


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

(define (find-generic-package-template name)
  (let ((entry (assq name *generic-package-templates*)))
    (and entry (cdr entry))))

(define (register-generic-package-template! name formals unit)
  (let ((template (vector 'generic-package name formals unit #f #f #f)))
    (set! *generic-package-templates*
          (cons (cons name template) *generic-package-templates*))
    template))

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
         (template (find-generic-package-template name)))
    (if template
        (begin
          (vector-set! template 4 decls)
          (vector-set! template 5 stmts))
        (let* ((frame (or (find-package-frame name)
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
              (ada-internal-error
               "invalid control signal in package body")))))))

(define (activate-all-package-tasks!)
  (for-each (lambda (entry) (activate-tasks-in-frame! (cdr entry)))
            *package-frames*))


(define (package-unit-contexts unit)
  (if (eq? (car unit) 'package-body)
      (if (>= (length unit) 5) (list-ref unit 4) '())
      (if (>= (length unit) 4) (cadddr unit) '())))

(define (order-package-units specs bodies)
  (let ((spec-table (map (lambda (u) (cons (cadr u) u)) specs))
        (body-table (map (lambda (u) (cons (cadr u) u)) bodies))
        (done-specs '())
        (done-bodies '())
        (visiting-specs '())
        (visiting-bodies '())
        (result '()))
    (define (remove-name name xs)
      (let loop ((rest xs) (acc '()))
        (cond ((null? rest) acc)
              ((eq? (car rest) name) (loop (cdr rest) acc))
              (else (loop (cdr rest) (cons (car rest) acc))))))
    (define (emit-spec spec)
      (let ((name (cadr spec)))
        (unless (or (memq name done-specs)
                    (memq name visiting-specs))
          (set! visiting-specs (cons name visiting-specs))
          (for-each
           (lambda (clause)
             (case (car clause)
               ((with-clause)
                (let ((dep (assq (cadr clause) spec-table)))
                  (when dep (emit-spec (cdr dep)))))
               ((elaborate-clause)
                (let* ((dep-name (caddr clause))
                       (dep-spec (assq dep-name spec-table))
                       (dep-body (assq dep-name body-table)))
                  (when dep-spec (emit-spec (cdr dep-spec)))
                  (when dep-body (emit-body (cdr dep-body)))))
               (else #t)))
           (package-unit-contexts spec))
          (set! visiting-specs (remove-name name visiting-specs))
          (set! done-specs (cons name done-specs))
          (set! result (cons (list 'spec spec) result)))))
    (define (emit-body body)
      (let ((name (cadr body)))
        (unless (or (memq name done-bodies)
                    (memq name visiting-bodies))
          (set! visiting-bodies (cons name visiting-bodies))
          (let ((own-spec (assq name spec-table)))
            (when own-spec (emit-spec (cdr own-spec))))
          (for-each
           (lambda (clause)
             (case (car clause)
               ((with-clause)
                (let* ((dep-name (cadr clause))
                       (dep-spec (assq dep-name spec-table))
                       (dep-body (assq dep-name body-table)))
                  (when dep-spec (emit-spec (cdr dep-spec)))
                  (when dep-body (emit-body (cdr dep-body)))))
               ((elaborate-clause)
                (let* ((dep-name (caddr clause))
                       (dep-spec (assq dep-name spec-table))
                       (dep-body (assq dep-name body-table)))
                  (when dep-spec (emit-spec (cdr dep-spec)))
                  (when dep-body (emit-body (cdr dep-body)))))
               (else #t)))
           (package-unit-contexts body))
          (set! visiting-bodies (remove-name name visiting-bodies))
          (set! done-bodies (cons name done-bodies))
          (set! result (cons (list 'body body) result)))))
    (for-each emit-spec specs)
    (for-each emit-body bodies)
    (reverse result)))

(define (interpret-units units)
  (static-check-units units)
  (set! *package-frames* '())
  (set! *package-aliases* '())
  (set! *separate-units* '())
  (set! *type-qualified-names* '())
  (set! *record-type-envs* '())
  (set! *record-specialized-from* '())
  (set! *tag-registry* '())
  (set! *aggregate-base-dims* '())
  (set! *fortran-array-types* '())
  (set! *array-subtype-descriptors* '())
  (set! *static-predicates* '())
  (set! *private-subtype-copies* '())
  (set! *type-base-descriptors* '())
  (set! *implicit-dereference-discriminants* '())
  (set! *access-type-levels* '())
  (set! *access-type-owners* '())
  (set! *controlled-allocations* '())
  (set! *aggregate-choice-cache* #f)
  (set! *string-lower-bounds* (make-hash-table eq? hash-by-identity))
  (set! *string-upper-bounds* (make-hash-table eq? hash-by-identity))
  (set! *dotted-name-cache* (make-hash-table eq? hash-by-identity))
  (set! *user-operator-defined?* #f)
  (reset-object-identity!)
  (set! *deferred-constrained-types* '())
  (set! *derived-type-parents* '())
  (set! *generic-formal-type-names* '())
  (set! *tagged-type-parents* '())
  (set! *type-interfaces* '())
  (set! *interface-types* '())
  (set! *constrained-record-types* '())
  (set! *type-default-values* '())
  (set! *type-representations* '())
  (set! *type-default-component-values* '())
  (set! *modular-types* '())
  (set! *limited-types* '())
  (set! *generic-package-templates* '())
  (set! *generic-subprogram-formals* '())
  (set! *package-instance-origins* '())
  (set! *task-bodies* '())
  (set! *task-type-priorities* '())
  (set! *protected-ceilings* '())
  (set! *activated-tasks* '())
  (set! *task-waits* '())
  (set! *task-pending-calls* '())
  (set! *expected-indexed-element-type* #f)
  (set! *expected-apply-type* #f)
  (set! *static-predicate-policy* 'ignore)
  (set! *dynamic-predicate-policy* 'ignore)
  (set! *assert-check-policy* 'ignore)
  (set! *suppress-predicate-checks* #f)
  (set! *share-next-aggregate-cache* #f)
  (set! *assignment-rhs-expr* #f)
  (set! *assignment-target-location* #f)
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
    (for-each
     (lambda (entry)
       (if (eq? (car entry) 'spec)
           (run-package-spec! (cadr entry) env)
           (run-package-body! (cadr entry) env)))
     (order-package-units (reverse specs) (reverse bodies)))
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
      (set-accessibility-level! 1)
      (exec-declarations decls main-env)
      (activate-tasks-in-frame! main-frame)
      (set! *return-type* #f)
      (let ((signal (execute-body body main-env)))
        (cond ((eq? signal 'normal) (if #f #f))
              ((and (pair? signal) (eq? (car signal) 'return))
               (if #f #f))
              (else (ada-internal-error
                     "invalid control signal at program level"))))
      (drain-runnable-tasks!)
      (finalize-controlled-in-frame! main-frame)
      (finalize-controlled-objects!)
      (set-accessibility-level! 0))))

)) ;; end library
