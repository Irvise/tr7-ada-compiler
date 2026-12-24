;;; Evaluator-facing lvalue resolution and implicit-dereference helpers,
;;; using evaluator hooks to avoid import cycles with expression evaluation.
(define-library (tr7-ada evaluator-lvalues)
  (export array-index-offset eval-lvalue location-of-object
          set-evaluator-lvalues-hooks!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error cadddr caddr display-to-string package-parent-name)
          (only (tr7-ada state) *assignment-rhs-expr* *tagged-type-parents*)
          (only (tr7-ada values) exact-integer-value? location-get location-identity location-mutable? location-set! location-type make-location overload-set-procs overload-set? procedure-return procedure-value? raise-constraint! raise-program-error! symbol-append type-name)
          (only (tr7-ada types) access-type-designated access-type? access-value-cell access-value-type access-value? array-base-name array-element-type array-index-name array-type? array-value-dims array-value-elems array-value-high array-value-low array-value-total array-value-type array-value? class-wide-base class-wide-type? container-vector-value? dereference-access discrete-position enum-type? make-array-type-base make-array-value make-class-wide-type make-record-value-with-constrained make-string-type private-type? record-field-location record-fields record-type-constrained? record-type? record-value-fields record-value-set-tag! record-value-tag record-value? scalar-base scalar-type? string-type? task-type?)
          (only (tr7-ada env) lookup-object lookup-proc lookup-type symbol-last-suffix)
          (only (tr7-ada strings) register-string-lower-bound! register-string-upper-bound! string-lower-bound string-upper-bound)
          (only (tr7-ada runtime-values) copy-value record-descendant-of? record-is-covered? record-same-components? require-type)
          (only (tr7-ada containers) container-reference-location container-reference-value? container-vector-index-location)
          (only (tr7-ada names) dotted-name)
          (only (tr7-ada hooks) hook-invoke hook-set! make-hook)
          (only (tr7-ada evaluator-attributes) eval-attribute-base)
          (only (tr7-ada evaluator-types) subtype-ultimate-base)
          )
  (begin

(define *convert-value-hook* (make-hook "evaluator-lvalues convert-value"))
(define *eval-conversion-hook* (make-hook "evaluator-lvalues eval-conversion"))
(define *eval-expr-hook* (make-hook "evaluator-lvalues eval-expr"))
(define *eval-expr-typed-hook* (make-hook "evaluator-lvalues eval-expr-typed"))
(define *eval-positional-values-hook* (make-hook "evaluator-lvalues eval-positional-values"))
(define *eval-procedure-call-hook* (make-hook "evaluator-lvalues eval-procedure-call"))
(define *infer-expression-type-hook* (make-hook "evaluator-lvalues infer-expression-type"))
(define *overload-result-type-compatible?-hook* (make-hook "evaluator-lvalues overload-result-type-compatible?"))
(define *procedure-may-return-implicit-deref?-hook* (make-hook "evaluator-lvalues procedure-may-return-implicit-deref?"))
(define *record-implicit-dereference-location-hook* (make-hook "evaluator-lvalues record-implicit-dereference-location"))
(define *resolve-type-spec-hook* (make-hook "evaluator-lvalues resolve-type-spec"))
(define *select-base-with-implicit-deref-hook* (make-hook "evaluator-lvalues select-base-with-implicit-deref"))

(define (convert-value type value env strict) (hook-invoke *convert-value-hook* type value env strict))
(define (eval-conversion type args env . strict-arg)
  (apply hook-invoke *eval-conversion-hook* type args env strict-arg))
(define (eval-expr expr env) (hook-invoke *eval-expr-hook* expr env))
(define (eval-expr-typed expr env expected) (hook-invoke *eval-expr-typed-hook* expr env expected))
(define (eval-positional-values args env) (hook-invoke *eval-positional-values-hook* args env))
(define (eval-procedure-call proc args env) (hook-invoke *eval-procedure-call-hook* proc args env))
(define (infer-expression-type expr env) (hook-invoke *infer-expression-type-hook* expr env))
(define (overload-result-type-compatible? expected actual) (hook-invoke *overload-result-type-compatible?-hook* expected actual))
(define (procedure-may-return-implicit-deref? proc) (hook-invoke *procedure-may-return-implicit-deref?-hook* proc))
(define (record-implicit-dereference-location value) (hook-invoke *record-implicit-dereference-location-hook* value))
(define (resolve-type-spec spec env) (hook-invoke *resolve-type-spec-hook* spec env))
(define (select-base-with-implicit-deref base member) (hook-invoke *select-base-with-implicit-deref-hook* base member))

(define (set-evaluator-lvalues-hooks! convert-value eval-conversion eval-expr eval-expr-typed eval-positional-values eval-procedure-call infer-expression-type overload-result-type-compatible? procedure-may-return-implicit-deref? record-implicit-dereference-location resolve-type-spec select-base-with-implicit-deref)
  (hook-set! *convert-value-hook* convert-value)
  (hook-set! *eval-conversion-hook* eval-conversion)
  (hook-set! *eval-expr-hook* eval-expr)
  (hook-set! *eval-expr-typed-hook* eval-expr-typed)
  (hook-set! *eval-positional-values-hook* eval-positional-values)
  (hook-set! *eval-procedure-call-hook* eval-procedure-call)
  (hook-set! *infer-expression-type-hook* infer-expression-type)
  (hook-set! *overload-result-type-compatible?-hook* overload-result-type-compatible?)
  (hook-set! *procedure-may-return-implicit-deref?-hook* procedure-may-return-implicit-deref?)
  (hook-set! *record-implicit-dereference-location-hook* record-implicit-dereference-location)
  (hook-set! *resolve-type-spec-hook* resolve-type-spec)
  (hook-set! *select-base-with-implicit-deref-hook* select-base-with-implicit-deref))

(define (copy-string-with-bounds s)
  (let ((copy (string-copy s)))
    (register-string-lower-bound! copy (string-lower-bound s))
    (register-string-upper-bound! copy (string-upper-bound s))
    copy))
(define (eval-array-index-arguments args array env)
  (let loop ((as args) (ds (array-value-dims array)) (acc '()))
    (if (null? as)
        (reverse acc)
        (let* ((assoc (car as))
               (expr (and (pair? assoc) (eq? (car assoc) 'pos)
                          (cadr assoc)))
               (dim (and (pair? ds) (car ds)))
               (index-type (and expr dim (symbol? (car dim))
                                (lookup-type (car dim) env)))
               (next-ds (if (pair? ds) (cdr ds) '())))
          (cond
            ((not expr)
             (ada-internal-error "invalid index argument"))
            ((and index-type
                  (or (scalar-type? index-type) (enum-type? index-type))
                  (not (and (pair? expr)
                            (memq (car expr) '(range typed-range)))))
             (loop (cdr as) next-ds
                   (cons (eval-expr-typed expr env index-type) acc)))
            (else
             (loop (cdr as) next-ds
                   (cons (eval-expr expr env) acc))))))))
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
                           (not (and (pair? (cadr expr))
                                     (eq? (car (cadr expr)) 'apply)))
                           (not (and (pair? (cadr expr))
                                     (eq? (car (cadr expr)) 'name)
                                     (not (lookup-object
                                           (cadr (cadr expr)) env))))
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
             (let ((base-location (location-of-object base-expr env)))
               (and base-location
              (let ((base (location-get base-location))
                    (values (if (array-value? (location-get base-location))
                                (eval-array-index-arguments
                                 args (location-get base-location) env)
                                (eval-positional-values args env)))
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
               (low-pos (discrete-position low))
               (high-pos (discrete-position high))
               (slice-low (cadr first))
               (slice-high (caddr first))
               (slice-low-pos (discrete-position slice-low))
               (slice-high-pos (discrete-position slice-high))
               (count (max 0 (+ (- slice-high-pos slice-low-pos) 1)))
               (slice-type
                (make-array-type-base
                 (type-name type) (array-index-name type)
                 slice-low slice-high
                 (array-element-type type)
                 (array-base-name type))))
          (if (and (not (= count 0))
                   (or (< slice-low-pos low-pos)
                       (> slice-high-pos high-pos)))
              (raise-constraint! "array slice out of range"))
          (make-location
           slice-type mutable
           (lambda ()
             (let ((slice (make-vector count)))
               (let loop ((i 0))
                 (when (< i count)
                   (vector-set! slice i
                                (vector-ref elems (+ (- slice-low-pos low-pos) i)))
                   (loop (+ i 1))))
               (make-array-value slice-type slice-low slice-high slice)))
           (lambda (value)
             (if (not (array-value? value))
                 (raise-constraint! "array slice assignment needs an array"))
             (if (not (= (array-value-total value) count))
                 (raise-constraint! "array slice length mismatch"))
             (let loop ((i 0))
               (when (< i count)
                 (vector-set! elems (+ (- slice-low-pos low-pos) i)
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
     (let* ((name (cadr expr))
            (location (lookup-object name env)))
       (or location
           (let ((prefix (and (symbol? name) (package-parent-name name)))
                 (suffix (and (symbol? name) (symbol-last-suffix name))))
             (if (not (and prefix suffix))
                 (ada-internal-error
                  (string-append "assignment to undeclared "
                                 (symbol->string name)))
                 (let ((base-location (eval-lvalue (list 'name prefix) env)))
                   (if (not base-location)
                       (ada-internal-error
                        (string-append "assignment to undeclared "
                                       (symbol->string name)))
                       (let ((base (location-get base-location)))
                         (cond
                           ((access-value? base)
                            (let ((target (dereference-access base)))
                              (if (record-value? target)
                                  (record-field-location target suffix)
                                  (ada-internal-error
                                   "access target has no such component"))))
                           ((record-value? base)
                            (record-field-location base suffix))
                           (else
                            (ada-internal-error
                             "component selection is not assignable")))))))))))
    ((and (pair? expr) (eq? (car expr) 'qualified))
     (let* ((mark (cadr expr))
            (type (eval-attribute-base mark env))
            (inner (caddr expr))
            (inner-location
             (and (pair? inner)
                  (memq (car inner) '(name select))
                  (guard (e (#t #f)) (eval-lvalue inner env)))))
       (if inner-location
           (begin
             (let ((inferred (guard (e (#t #f))
                               (infer-expression-type inner env))))
               (when (and inferred
                          (let ((expected-base (subtype-ultimate-base type))
                                (actual-base (subtype-ultimate-base inferred)))
                            (not (or (eq? expected-base actual-base)
                                     (and (pair? expected-base)
                                          (pair? actual-base)
                                          (eq? (type-name expected-base)
                                               (type-name actual-base)))))))
                 (raise-program-error!
                  "qualified expression operand type does not match subtype mark")))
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
                                             "qualified expression"))))))
           (let ((value (copy-value (eval-expr-typed
                                     inner env (subtype-ultimate-base type)))))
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
                      (values (if (array-value? base)
                                  (eval-array-index-arguments args base env)
                                  (eval-positional-values args env))))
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

))
