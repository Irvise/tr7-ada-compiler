;;; Type resolution, subtype constraints, access-type ownership and static
;;; predicate helpers, using evaluator hooks to avoid import cycles.
(define-library (tr7-ada evaluator-types)
  (export access-type-accessibility-level access-type-owner-frame
          check-runtime-predicates! clear-derived-type-parent! derived-type-parent
          fresh-anonymous-type-name install-static-predicates!
          install-task-discriminants! record-derived-type-parent!
          register-access-type-level! register-access-type-owner!
          register-controlled-allocation! resolve-index-definition
          static-predicates-for
          resolve-task-discriminants resolve-type-spec subtype-ultimate-base
          type-default-component-value type-default-value
          type-name-compatible? unregister-controlled-allocation!
          value-satisfies-static-predicates? set-evaluator-types-hooks!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error cadddr caddr package-parent-name)
          (only (tr7-ada state) *access-type-levels* *access-type-owners* *anonymous-type-counter* *array-subtype-descriptors* *controlled-allocations* *deferred-constrained-types* *derived-type-parents* *dynamic-predicate-policy* *record-specialized-from* *record-type-envs* *static-predicate-policy* *static-predicates* *suppress-predicate-checks* *type-base-descriptors* *type-default-component-values* *type-default-values* *type-qualified-names* state-set-access-type-levels! state-set-access-type-owners! state-set-anonymous-type-counter! state-set-array-subtype-descriptors! state-set-controlled-allocations! state-set-deferred-constrained-types! state-set-derived-type-parents! state-set-record-specialized-from! state-set-static-predicates! state-set-type-base-descriptors! state-set-type-default-values! state-set-type-qualified-names!)
          (only (tr7-ada exact-numbers) exact-rational->flonum exact-rational?)
          (only (tr7-ada numeric-support) coerce-integral-exact)
          (only (tr7-ada values) boolean-value? current-accessibility-level exact-integer-value? location-type make-cell max-integer number-value? raise-assertion! raise-constraint! symbol-append type-name)
          (only (tr7-ada types) access-type-designated access-type? array-base-name array-element-type array-index-name array-type-dims array-type? container-vector-type-bounded? container-vector-type-element container-vector-type-eq container-vector-type-first container-vector-type-index container-vector-type? enum-base-name enum-high enum-literals enum-low enum-type? enum-value-index enum-value? make-access-type make-array-type-dims make-class-wide-type make-deferred-constraint-error deferred-constraint-error? make-container-vector-type make-enum-subtype make-enum-value make-private-type make-scalar-float-full make-scalar-type-constrained make-specialized-record-type make-string-type make-task-type private-type-discriminants private-type? protected-type? record-discriminants record-type? scalar-base scalar-base-delta scalar-base-digits scalar-base-high scalar-base-low scalar-delta scalar-digits scalar-high scalar-low scalar-type? string-type? task-type-constraints task-type-discriminants task-type-entries task-type-name task-type? record-fields)
          (only (tr7-ada env) define-object! lookup-object lookup-type make-frame symbol-last-suffix)
          (only (tr7-ada runtime-values) require-type)
          (only (tr7-ada hooks) hook-invoke hook-set! make-hook)
          )
  (begin

(define *bound-in-index-subtype?-hook* (make-hook "evaluator-types bound-in-index-subtype?"))
(define *concrete-record-fields-hook* (make-hook "evaluator-types concrete-record-fields"))
(define *dim-null-range?-hook* (make-hook "evaluator-types dim-null-range?"))
(define *eval-expr-hook* (make-hook "evaluator-types eval-expr"))
(define *eval-expr-typed-hook* (make-hook "evaluator-types eval-expr-typed"))
(define *extend-env-hook* (make-hook "evaluator-types extend-env"))
(define *specialize-protected-type-with-constraints-hook* (make-hook "evaluator-types specialize-protected-type-with-constraints"))

(define (bound-in-index-subtype? value index-type) (hook-invoke *bound-in-index-subtype?-hook* value index-type))
(define (concrete-record-fields type env) (hook-invoke *concrete-record-fields-hook* type env))
(define (dim-null-range? low high) (hook-invoke *dim-null-range?-hook* low high))
(define (eval-expr expr env) (hook-invoke *eval-expr-hook* expr env))
(define (eval-expr-typed expr env expected) (hook-invoke *eval-expr-typed-hook* expr env expected))
(define (extend-env env) (hook-invoke *extend-env-hook* env))
(define (specialize-protected-type-with-constraints base constraints env) (hook-invoke *specialize-protected-type-with-constraints-hook* base constraints env))

(define (set-evaluator-types-hooks! bound-in-index-subtype? concrete-record-fields dim-null-range? eval-expr eval-expr-typed extend-env specialize-protected-type-with-constraints)
  (hook-set! *bound-in-index-subtype?-hook* bound-in-index-subtype?)
  (hook-set! *concrete-record-fields-hook* concrete-record-fields)
  (hook-set! *dim-null-range?-hook* dim-null-range?)
  (hook-set! *eval-expr-hook* eval-expr)
  (hook-set! *eval-expr-typed-hook* eval-expr-typed)
  (hook-set! *extend-env-hook* extend-env)
  (hook-set! *specialize-protected-type-with-constraints-hook* specialize-protected-type-with-constraints))

(define (type-default-value name)
  (let ((entry (assq name *type-default-values*)))
    (and entry (cdr entry))))
(define (type-default-component-value name)
  (let ((entry (assq name *type-default-component-values*)))
    (and entry (cdr entry))))
(define (record-derived-type-parent! name parent-name)
  (state-set-derived-type-parents! (cons (cons name parent-name) *derived-type-parents*)))
(define (derived-type-parent name)
  (let ((entry (assq name *derived-type-parents*)))
    (and entry (cdr entry))))
(define (clear-derived-type-parent! name)
  (state-set-derived-type-parents!
   (let loop ((es *derived-type-parents*) (acc '()))
     (cond ((null? es) (reverse acc))
           ((eq? (caar es) name) (loop (cdr es) acc))
           (else (loop (cdr es) (cons (car es) acc)))))))
(define (type-name-compatible? expected actual)
  (or (eq? expected actual)
      (eq? expected (derived-type-parent actual))))
(define (fresh-anonymous-type-name)
  (state-set-anonymous-type-counter! (+ *anonymous-type-counter* 1))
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
     (let* ((declared
             (or (cadr index)
                 ;; NOTE'(A) .. D carries the index type inside the
                 ;; qualified bound, not in the index slot.
                 (let ((low (caddr index)))
                   (and (pair? low)
                        (eq? (car low) 'qualified)
                        (pair? (cadr low))
                        (eq? (car (cadr low)) 'name)
                        (cadr (cadr low))))))
            (name (or declared 'integer))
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
                       "array index range is outside its subtype"))
                  ;; Re-home the bounds on the declared index type; the
                  ;; literal may have been resolved through another
                  ;; overloaded enumeration type.
                  (set! low (make-enum-value it li))
                  (set! high (make-enum-value it hi)))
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
(define (check-private-discriminant-constraints base constraints env)
  (let* ((private-base (if (access-type? base)
                           (access-type-designated base)
                           base))
         (discs (and (private-type? private-base)
                     (private-type-discriminants private-base))))
    (when (pair? discs)
      (let ((temp-env (cons (make-frame) env)))
        (let loop ((cs constraints) (pos 0))
          (when (pair? cs)
            (let* ((constraint (car cs))
                   (named (and (pair? constraint)
                               (eq? (car constraint) 'named-constraint)))
                   (disc
                    (if named
                        (let find ((ds discs))
                          (cond ((null? ds) #f)
                                ((eq? (car (car ds)) (cadr constraint))
                                 (car ds))
                                (else (find (cdr ds)))))
                        (and (< pos (length discs))
                             (list-ref discs pos))))
                   (expr (if named (caddr constraint) constraint)))
              (if (not disc)
                  (ada-internal-error "invalid discriminant constraint")
                  (let* ((dname (car disc))
                         (dtype (cadr disc))
                         (value (require-type
                                 dtype (eval-expr expr temp-env)
                                 "discriminant constraint")))
                    (define-object! dname
                                    (make-cell dtype #f value)
                                    temp-env)))
              (loop (cdr cs) (if named pos (+ pos 1))))))))))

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
          (let* ((concrete
                  (guard (e ((and (pair? e) (eq? (car e) 'ada-exception))
                             (make-deferred-constraint-error
                              (type-name base))))
                    (concrete-record-fields base env2)))
                 (discriminant-fields
                  (reverse
                   (map (lambda (b)
                          (list (car b) (cadr b) (caddr b)))
                        bindings)))
                 (result
                  (if (deferred-constraint-error? concrete)
                      concrete
                      (make-specialized-record-type
                       (type-name base)
                       (append discriminant-fields concrete)
                       (reverse (map (lambda (b)
                                       (cons (car b) (caddr b)))
                                     bindings))))))
            (unless (assq result *record-specialized-from*)
              (state-set-record-specialized-from! (cons (cons result base) *record-specialized-from*)))
            (let ((entry (assq base *type-qualified-names*)))
              (when entry
                (state-set-type-qualified-names! (cons (cons result (cdr entry))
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
             (state-set-type-default-values! (cons (cons (type-name result) base-default)
                         *type-default-values*))))
         (record-subtype-base! result base)
         (let ((preds (static-predicates-for base)))
           (when (pair? preds)
             (state-set-static-predicates! (cons (cons result preds) *static-predicates*))))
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
           (let ((max-index (- (length (enum-literals base)) 1)))
             ;; A null range is an empty subset and only its bounds must lie in
             ;; the base type; a non-null range must also fit the parent.
             (if (or (< li 0) (> li max-index)
                     (< hi 0) (> hi max-index)
                     (and (<= li hi)
                          (or (< li (enum-low base))
                              (> hi (enum-high base)))))
                 (raise-constraint! "subtype range is outside the base type"))
             (let ((result
                    (make-enum-subtype
                     (symbol-append (type-name base) "-range")
                     (enum-literals base) li hi (enum-base-name base))))
               (record-subtype-base! result base)
               (let ((preds (static-predicates-for base)))
                 (when (pair? preds)
                   (state-set-static-predicates! (cons (cons result preds) *static-predicates*))))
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
          (state-set-access-type-levels! (cons (cons type (current-accessibility-level))
                      *access-type-levels*))))))
(define (register-access-type-owner! type frame)
  (when (and type (access-type? type) frame)
    (let ((entry (type-assoc-eq type *access-type-owners*)))
      (if entry
          (set-cdr! entry frame)
          (state-set-access-type-owners! (cons (cons type frame) *access-type-owners*))))))
(define (access-type-owner-frame type)
  (let ((entry (and type (type-assoc-eq type *access-type-owners*))))
    (and entry (cdr entry))))
(define (register-controlled-allocation! cell type owner env)
  (when (and cell owner)
    (state-set-controlled-allocations! (cons (list cell type owner env) *controlled-allocations*))))
(define (unregister-controlled-allocation! cell)
  (state-set-controlled-allocations! (let loop ((entries *controlled-allocations*) (keep '()))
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
    (state-set-type-base-descriptors! (cons (cons desc (subtype-ultimate-base base))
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
              (state-set-static-predicates! (cons (cons desc preds) *static-predicates*))))))))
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
(define (resolve-type-spec spec env)
  (case (car spec)
    ((type-ref)
     (let* ((name (cadr spec))
            (direct (lookup-type name env)))
       (or direct
           (let ((prefix (and (symbol? name) (package-parent-name name)))
                 (suffix (and (symbol? name) (symbol-last-suffix name))))
             (and prefix suffix
                  (let ((base
                         (or (let ((loc (lookup-object prefix env)))
                               (and loc (location-type loc)))
                             (guard (e (#t #f))
                               (resolve-type-spec (list 'type-ref prefix) env)))))
                    (and base (record-type? base)
                         (let ((field (assq suffix (record-fields base))))
                           (and field (cadr field)))))))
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
           (begin
             (check-private-discriminant-constraints base constraints env)
             (let ((placeholder
                    (if (access-type? base)
                        ;; Preserve the access type so objects still default
                        ;; to null while the designated full type is
                        ;; elaborated.
                        (make-access-type base-name
                                          (access-type-designated base))
                        (make-private-type base-name))))
               (state-set-deferred-constrained-types! (cons (list placeholder spec env base)
                           *deferred-constrained-types*))
               placeholder))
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
                        (cond
                          ((and (pair? v) (eq? (car v) 'range))
                           (list (cadr v) (caddr v)))
                          ((and (pair? v) (scalar-type? v))
                           (list (scalar-low v) (scalar-high v)))
                          (else
                           (ada-internal-error "invalid string range")))))))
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
                        (cond
                          ((and (pair? v) (eq? (car v) 'range))
                           (list (cadr v) (caddr v)))
                          ((and (pair? v) (scalar-type? v))
                           (list (scalar-low v) (scalar-high v)))
                          (else
                           (ada-internal-error "invalid string range"))))))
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
                (state-set-array-subtype-descriptors! (cons array-desc *array-subtype-descriptors*))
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

))
