;;; Expression evaluation facade, overloaded call/operator dispatch and hooks
;;; for declarations and predefined-package I/O handlers. Composes the
;;; expression family modules behind the existing public surface.
(define-library (tr7-ada evaluator-expressions)
  (export abort-task-expression!
          activate-tasks-in-frame!
          await-tasks-in-frame!
          all-procedures-named
          array-canonical-offsets
          bound-in-index-subtype?
          box-expression?
          call-protected-operation
          call-task-entry
          case-parsed-choice-matches?
          case-selector-type
          choose-complete-procedure
          clear-task-wait!
          convert-value
          defer-task-activation!
          derived-procedure?
          dim-null-range?
          drain-runnable-tasks!
          eval-condition
          eval-conversion
          eval-expr
          eval-expr-typed
          eval-name
          eval-operator-call
          eval-positional-values
          eval-procedure-call
          exec-declarations
          execute-accept-stmt
          execute-complex-builtin
          execute-complex-math-builtin
          execute-get-line
          execute-math-builtin
          execute-numeric-get
          execute-numeric-put
          execute-select-stmt
          expire-timed-entry-calls!
          execute-text-io-get-line
          execute-wide-text-get
          finalize-task-frame!
          fixed-scalar-type?
          operator-candidates
          operator-rename-to-predefined?
          overload-result-type-compatible?
          prefixed-view-bound-procedure
          procedure-may-return-implicit-deref?
          record-implicit-dereference-location
          register-task-owner!
          resume-suspended-tasks!
          resume-task-now!
          run-deferred-tasks!
          select-base-with-implicit-deref
          set-evaluator-expressions-hooks!
          task-completing?
          terminate-tasks-in-frame!
          validate-array-dim-bounds!
          yield-current-task!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error cadddr caddr cddddr display-to-string)
          (only (tr7-ada state) *assignment-target-location* *current-stmt* *current-task* *expected-apply-type* *expected-indexed-element-type* *share-next-aggregate-cache* *statement-call* state-set-expected-apply-type! state-set-expected-indexed-element-type! state-set-share-next-aggregate-cache! state-set-statement-call!)
          (only (tr7-ada exact-numbers) exact-rational?)
          (only (tr7-ada numeric-support) asan-flonum)
          (only (tr7-ada values) any boolean-value? builtin-function builtin-kind builtin? current-accessibility-level exact-integer-value? exception-object? flonum-value? location-get location-set! make-cell make-overload-set overload-set-procs overload-set? procedure-body procedure-name procedure-params procedure-primitive? procedure-return procedure-value? raise-constraint! raise-program-error! type-name)
          (only (tr7-ada types) access-type-designated access-type? access-value? array-base-name array-element-type array-index-name array-type-dims array-type? array-value-dims array-value-elems array-value-type array-value? character-array-type? class-wide-base class-wide-type? container-vector-value? deferred-constraint-error? dereference-access dim-unbounded? enum-base-name enum-char-value enum-literals enum-type? enum-value-type enum-value? make-access-type make-access-value make-array-type-dims make-array-value-dims make-enum-value make-record-value null-access private-type? protected-type? record-constraints record-type? record-value? scalar-base scalar-delta scalar-type? string->character-array string-type? task-type? task-value?)
          (only (tr7-ada env) define-object! lookup-object lookup-proc lookup-type make-frame nearest-name-kind)
          (only (tr7-ada strings) character-set-binary character-set-value?)
          (only (tr7-ada runtime-values) compare-values comparison-value controlled-contains? copy-value record-is-covered? require-type type-accepts?)
          (only (tr7-ada attributes) discrete-compare discrete-next discrete-prev range->bounds)
          (only (tr7-ada controlled) controlled-tree-operation!)
          (only (tr7-ada containers) container-vector-index-value)
          (only (tr7-ada names) dotted-name dotted-operator-suffix)
          (only (tr7-ada package-runtime) assoc-arg-expr execute-calendar-split execute-complex-io-get execute-complex-io-put execute-environment-variables-iterate execute-real-time-split execute-stc-set-false execute-stc-set-true execute-stc-suspend)
          (only (tr7-ada hooks) hook-invoke hook-set! make-hook)
          (only (tr7-ada evaluator-types) access-type-accessibility-level access-type-owner-frame fresh-anonymous-type-name register-controlled-allocation! resolve-type-spec subtype-ultimate-base)
          (only (tr7-ada evaluator-attributes) eval-attribute eval-attribute-base)
          (only (tr7-ada evaluator-lvalues) eval-lvalue)
          (only (tr7-ada evaluator-defaults) call-with-shared-aggregate-choice-cache default-value eval-aggregate infer-array-dimensions)
          (only (tr7-ada evaluator-operators) aggregate-context-type aggregate-expression? aggregate-type-for arith-add arith-div arith-mod arith-mul arith-pow arith-rem arith-sub binary-modular-modulus binary-operands boolean-array-map boolean-array? concat-values equality-type-names equality-value-dynamic-type eval-binary eval-unary infer-expression-type modulus-for-type predefined-equality? universal-numeric-expression?)
          (only (tr7-ada evaluator-calls) call-closure set-call-standard-operator-hook!)
          (only (tr7-ada evaluator-expression-aggregates) box-expression? eval-delta-aggregate eval-extension-aggregate eval-fixed-binary fixed-scalar-type? set-evaluator-expression-aggregates-hooks!)
          (only (tr7-ada evaluator-expression-bounds) array-canonical-offsets bound-in-index-subtype? check-null-string-index-bounds! coerce-allocator-array-result constrained-access-subtype? dim-null-range? validate-array-dim-bounds!)
          (only (tr7-ada evaluator-builtins) choose-builtin-overload eval-named-builtin-entries execute-bounded-find-token execute-find-token execute-unbounded-find-token set-evaluator-builtins-hooks!)
          (only (tr7-ada evaluator-conversions) convert-value eval-conversion)
          (only (tr7-ada evaluator-expression-indexing) eval-index eval-positional-values eval-string-index set-evaluator-expression-indexing-hooks!)
          (only (tr7-ada evaluator-membership) case-choice-expected-type case-parsed-choice-matches? case-selector-type membership-item-match? membership-type-descriptor? range-bound-declared-type resolve-overloaded-membership-type set-evaluator-membership-hooks!)
          (only (tr7-ada evaluator-expression-names) eval-name eval-select nullary-function-call prefixed-suffix-field? prefixed-view-bound-procedure prefixed-view-call procedure-may-return-implicit-deref? record-implicit-dereference-location select-base-with-implicit-deref select-overload-for-expected set-evaluator-expression-names-hooks!)
          (only (tr7-ada evaluator-overloads) all-procedures-named choose-complete-procedure derived-procedure? dispatch-augmentation-allowed? dispatch-candidates eval-operator-call matching-procedure-overloads operator-call-symbol? operator-candidates operator-rename-to-predefined? overload-result-type-compatible? select-expected-call-overload select-operator select-overload select-result-index-overload set-evaluator-overloads-hooks!)
          (only (tr7-ada evaluator-tasking) abort-task-expression! activate-tasks-in-frame! activate-tasks-in-value! await-tasks-in-frame! call-protected-operation call-task-entry clear-task-wait! current-task-for-name defer-task-activation! drain-runnable-tasks! execute-accept-stmt execute-select-stmt expire-timed-entry-calls! finalize-task-frame! protected-application-info register-task-owner! resume-suspended-tasks! resume-task-now! run-deferred-tasks! set-evaluator-tasking-hooks! task-completing? task-entry-call-info terminate-tasks-in-frame! yield-current-task!)
          )
  (begin

(define *exec-declarations-hook* (make-hook "evaluator-expressions exec-declarations"))
(define *execute-complex-builtin-hook* (make-hook "evaluator-expressions execute-complex-builtin"))
(define *execute-complex-math-builtin-hook* (make-hook "evaluator-expressions execute-complex-math-builtin"))
(define *execute-get-line-hook* (make-hook "evaluator-expressions execute-get-line"))
(define *execute-math-builtin-hook* (make-hook "evaluator-expressions execute-math-builtin"))
(define *execute-numeric-get-hook* (make-hook "evaluator-expressions execute-numeric-get"))
(define *execute-numeric-put-hook* (make-hook "evaluator-expressions execute-numeric-put"))
(define *execute-text-io-get-line-hook* (make-hook "evaluator-expressions execute-text-io-get-line"))
(define *execute-wide-text-get-hook* (make-hook "evaluator-expressions execute-wide-text-get"))
(define (exec-declarations decls env) (hook-invoke *exec-declarations-hook* decls env))
(define (execute-complex-builtin proc args env) (hook-invoke *execute-complex-builtin-hook* proc args env))
(define (execute-complex-math-builtin proc args env) (hook-invoke *execute-complex-math-builtin-hook* proc args env))
(define (execute-get-line args env) (hook-invoke *execute-get-line-hook* args env))
(define (execute-math-builtin proc args env) (hook-invoke *execute-math-builtin-hook* proc args env))
(define (execute-numeric-get proc args env) (hook-invoke *execute-numeric-get-hook* proc args env))
(define (execute-numeric-put proc args env) (hook-invoke *execute-numeric-put-hook* proc args env))
(define (execute-text-io-get-line proc args env) (hook-invoke *execute-text-io-get-line-hook* proc args env))
(define (execute-wide-text-get args env) (hook-invoke *execute-wide-text-get-hook* args env))
(define (set-evaluator-expressions-hooks! exec-declarations execute-complex-builtin execute-complex-math-builtin execute-get-line execute-math-builtin execute-numeric-get execute-numeric-put execute-text-io-get-line execute-wide-text-get)
  (hook-set! *exec-declarations-hook* exec-declarations)
  (hook-set! *execute-complex-builtin-hook* execute-complex-builtin)
  (hook-set! *execute-complex-math-builtin-hook* execute-complex-math-builtin)
  (hook-set! *execute-get-line-hook* execute-get-line)
  (hook-set! *execute-math-builtin-hook* execute-math-builtin)
  (hook-set! *execute-numeric-get-hook* execute-numeric-get)
  (hook-set! *execute-numeric-put-hook* execute-numeric-put)
  (hook-set! *execute-text-io-get-line-hook* execute-text-io-get-line)
  (hook-set! *execute-wide-text-get-hook* execute-wide-text-get))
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
(define (boolean-scalar-type? type)
  (and (pair? type)
       (scalar-type? type)
       (eq? (scalar-base type) 'boolean)))
(define (standard-boolean-type env)
  (let ((root (car (reverse env))))
    (and root (lookup-type 'boolean (list root)))))
(define (unique-boolean-types types)
  (let loop ((ts types) (acc '()))
    (cond
      ((null? ts) (reverse acc))
      ((and (boolean-scalar-type? (car ts))
            (not (let find ((as acc))
                   (cond ((null? as) #f)
                         ((eq? (type-name (car as))
                               (type-name (car ts)))
                          #t)
                         (else (find (cdr as)))))))
       (loop (cdr ts) (cons (car ts) acc)))
      (else (loop (cdr ts) acc)))))
(define (intersect-boolean-types left right)
  (let loop ((ls left) (acc '()))
    (if (null? ls)
        (reverse acc)
        (if (let check ((rs right))
              (cond ((null? rs) #f)
                    ((eq? (type-name (car ls)) (type-name (car rs))) #t)
                    (else (check (cdr rs)))))
            (loop (cdr ls) (cons (car ls) acc))
            (loop (cdr ls) acc)))))
(define (procedure-boolean-return-types proc)
  (let* ((procs (cond ((overload-set? proc) (overload-set-procs proc))
                      ((procedure-value? proc) (list proc))
                      (else '())))
         ;; Derived-type primitive cloning can duplicate a visible function
         ;; with a new Boolean return type.  Prefer explicit declarations when
         ;; both are present so they do not look like ambiguous overloads.
         (explicit (let loop ((ps procs) (acc '()))
                     (cond ((null? ps) (reverse acc))
                           ((and (procedure-value? (car ps))
                                 (not (derived-procedure? (car ps))))
                            (loop (cdr ps) (cons (car ps) acc)))
                           (else (loop (cdr ps) acc)))))
         (procs (if (pair? explicit) explicit procs)))
    (let loop ((ps procs) (acc '()))
      (cond
        ((null? ps) (reverse acc))
        ((and (procedure-value? (car ps))
              (boolean-scalar-type? (procedure-return (car ps))))
         (loop (cdr ps) (cons (procedure-return (car ps)) acc)))
        (else (loop (cdr ps) acc))))))
(define (boolean-candidate-types expr env)
  (guard (e (#t '()))
    (cond
      ((not (pair? expr))
       (if (and (boolean-value? expr) (standard-boolean-type env))
           (list (standard-boolean-type env))
           '()))
      ((eq? (car expr) 'name)
       (let* ((name (cadr expr))
              (loc (lookup-object name env))
              (loc-types
               (if (and loc (boolean-scalar-type? (location-type loc)))
                   (list (location-type loc))
                   '()))
              (proc (and (or (not loc)
                             (eq? (nearest-name-kind name env) 'proc))
                         (lookup-proc name env)))
              (proc-types (if proc (procedure-boolean-return-types proc) '())))
         (unique-boolean-types (append loc-types proc-types))))
      ((eq? (car expr) 'apply)
       (let ((base (cadr expr)))
         (if (and (pair? base) (eq? (car base) 'name))
             (let ((proc (lookup-proc (cadr base) env)))
               (unique-boolean-types
                (if proc (procedure-boolean-return-types proc) '())))
             '())))
      ((eq? (car expr) 'unary)
       (if (eq? (cadr expr) 'not)
           (let ((inner (boolean-candidate-types (caddr expr) env)))
             (if (null? inner)
                 (let ((bool (standard-boolean-type env)))
                   (if bool (list bool) '()))
                 inner))
           '()))
      ((eq? (car expr) 'operator-call)
       (if (eq? (cadr expr) 'not)
           (let ((inner (boolean-candidate-types (car (caddr expr)) env)))
             inner)
           '()))
      ((eq? (car expr) 'binary)
       (let ((op (cadr expr))
             (left (caddr expr))
             (right (cadddr expr)))
         (cond
           ((memq op '(and-then or-else and or xor))
            (let ((lt (boolean-candidate-types left env))
                  (rt (boolean-candidate-types right env)))
              (cond
                ((and (null? lt) (null? rt))
                 (let ((bool (standard-boolean-type env)))
                   (if bool (list bool) '())))
                ((null? lt) rt)
                ((null? rt) lt)
                (else (intersect-boolean-types lt rt)))))
           ((memq op '(= /= < <= > >=))
            (let ((bool (standard-boolean-type env)))
              (if bool (list bool) '())))
           (else '()))))
      ((memq (car expr) '(membership quantified))
       (let ((bool (standard-boolean-type env)))
         (if bool (list bool) '())))
      ((eq? (car expr) 'if-expr)
       (let ((then-types (boolean-candidate-types (caddr expr) env))
             (else-types (boolean-candidate-types (cadddr expr) env)))
         (cond ((and (pair? then-types) (pair? else-types))
                (intersect-boolean-types then-types else-types))
               ((pair? then-types) then-types)
               (else else-types))))
      ((eq? (car expr) 'case-expr)
       (let ((alts (caddr expr)))
         (let loop ((rest alts) (acc #f))
           (cond
             ((null? rest) (or acc '()))
             (else
              (let ((types (boolean-candidate-types (cadr (car rest)) env)))
                (loop (cdr rest)
                      (if (null? types) acc
                          (if (or (not acc) (null? acc))
                              types
                              (intersect-boolean-types acc types))))))))))
      ((eq? (car expr) 'qualified)
       (let* ((mark (cadr expr))
              (type (and (pair? mark) (eq? (car mark) 'name)
                         (lookup-type (cadr mark) env))))
         (if (boolean-scalar-type? type) (list type) '())))
      (else '()))))
(define (eval-condition expr env)
  (let* ((fallback (standard-boolean-type env))
         (candidates (boolean-candidate-types expr env))
         (expected
          (cond
            ((null? candidates) fallback)
            ((null? (cdr candidates)) (car candidates))
            (else
             (raise-program-error!
              "ambiguous Boolean condition (multiple Boolean types)"))))
         (value (if expected
                    (eval-expr-typed expr env expected)
                    (eval-expr expr env))))
    (if (not (boolean-value? value))
        (raise-program-error! "condition is not Boolean")
        value)))
(define *predefined-integer-subtype-names*
  '(natural positive count positive_count field number_base
    year_number month_number day_number hour_number minute_number
    second_number time_offset day_count leap_seconds_count
    ada.calendar.year_number ada.calendar.month_number
    ada.calendar.day_number ada.calendar.formatting.hour_number
    ada.calendar.formatting.minute_number
    ada.calendar.formatting.second_number ada.calendar.time_zones.time_offset
    ada.calendar.arithmetic.day_count
    ada.calendar.arithmetic.leap_seconds_count
    ada.containers.count_type ada.containers.hash_type
    system.name system.priority system.interrupt_priority))
(define *predefined-duration-subtype-names*
  '(day_duration second_duration
    ada.calendar.day_duration ada.calendar.formatting.second_duration))
(define (canonical-qualification-type-name type)
  (let ((name (and (pair? type) (type-name type))))
    (cond ((memq name *predefined-integer-subtype-names*) 'integer)
          ((memq name *predefined-duration-subtype-names*) 'duration)
          (else name))))
(define (qualification-types-compatible? expected actual)
  (let ((expected-base (subtype-ultimate-base expected))
        (actual-base (subtype-ultimate-base actual)))
    (or (eq? expected-base actual-base)
        (and (pair? expected-base) (pair? actual-base)
             (or (eq? (type-name expected-base)
                      (type-name actual-base))
                 (eq? (canonical-qualification-type-name expected-base)
                      (canonical-qualification-type-name actual-base))))
        (class-wide-type? expected-base)
        (class-wide-type? actual-base))))
(define (lookup-proc-can-return? name env expected)
  (and expected
       (let ((proc (guard (e (#t #f)) (lookup-proc name env))))
         (and proc
              (let ((procs (cond ((overload-set? proc)
                                  (overload-set-procs proc))
                                 ((procedure-value? proc) (list proc))
                                 (else '()))))
                (any (lambda (p)
                       (and (procedure-value? p)
                            (let ((ret (procedure-return p)))
                              (and ret
                                   (eq? (type-name ret)
                                        (type-name expected))))))
                     procs))))))
(define (callable-callee-shape expr)
  ;; Return (NAME . ARITY) for a name or apply expression whose callee is a
  ;; simple name, or #f.
  (cond
    ((and (pair? expr) (eq? (car expr) 'name) (symbol? (cadr expr)))
     (cons (cadr expr) 0))
    ((and (pair? expr) (eq? (car expr) 'apply)
          (pair? (cadr expr)) (eq? (car (cadr expr)) 'name)
          (symbol? (cadr (cadr expr))))
     (cons (cadr (cadr expr)) (length (caddr expr))))
    (else #f)))
(define (overloaded-callee-compatible? expr type env)
  ;; Return 'not-overloaded for a non-overloaded callee, #t when at least one
  ;; overload return type matches the qualification mark, #f when the callee
  ;; is overloaded but none returns a compatible type.
  (let ((shape (callable-callee-shape expr)))
    (if (not shape)
        'not-overloaded
        (let* ((proc (guard (e (#t #f))
                       (lookup-proc (car shape) env)))
               (procs (cond ((overload-set? proc) (overload-set-procs proc))
                            ((procedure-value? proc) (list proc))
                            (else '()))))
          (if (<= (length procs) 1)
              'not-overloaded
              (if (any (lambda (p)
                         (let ((ret (and (procedure-value? p)
                                         (procedure-return p))))
                           (and ret (qualification-types-compatible? type ret))))
                       procs)
                  #t
                  #f))))))
(define (char-literal-compatible? type)
  (or (enum-type? type)
      (and (scalar-type? type) (eq? (scalar-base type) 'character))))
(define (string-literal-compatible? type)
  (or (string-type? type)
      (and (array-type? type)
           (let ((elem (array-element-type type)))
             (and (scalar-type? elem)
                  (eq? (scalar-base elem) 'character))))))
(define (contextual-qualification-expression? inner)
  ;; Operators, aggregates and conditional expressions may be resolved
  ;; contextually against the subtype mark; their inferred type outside that
  ;; context is not necessarily the qualification operand type.
  (and (pair? inner)
       (memq (car inner)
             '(binary unary operator-call if-expr
               aggregate null-record-aggregate extension-aggregate))))
(define (fixed-scalar-type? type)
  (and (scalar-type? type) (scalar-delta type) #t))
(define (qualification-operand-compatible? inner type env)
  (cond
    ((universal-numeric-expression? inner) #t)
    ((contextual-qualification-expression? inner) #t)
    ((and (pair? inner) (eq? (car inner) 'string))
     (string-literal-compatible? type))
    ((and (pair? inner) (eq? (car inner) 'char))
     (char-literal-compatible? type))
    ((private-type? type) #t)
    (else
     (let ((overloaded (overloaded-callee-compatible? inner type env)))
       (cond
         ((eq? overloaded 'not-overloaded)
          (let ((inferred (guard (e (#t #f))
                            (infer-expression-type inner env))))
            (or (not inferred)
                (private-type? inferred)
                (and (or (fixed-scalar-type? type)
                         (fixed-scalar-type? inferred)))
                (qualification-types-compatible? type inferred))))
         (else overloaded))))))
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
    ((and (pair? expr) (eq? (car expr) 'pre-evaluated))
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
                         (not (deferred-constraint-error? declared-type))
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
                      (state-set-share-next-aggregate-cache! (and (aggregate-expression? init) #t))
                      (guard (e (#t
                                 (state-set-share-next-aggregate-cache! saved-share)
                                 (raise e)))
                        (let ((result
                               (copy-value (eval-expr-typed init env type))))
                          (state-set-share-next-aggregate-cache! saved-share)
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
            (when (or (task-type? type)
                      (record-value? value)
                      (array-value? value))
              (activate-tasks-in-value! value))
            result)))))
       ((name)
        (let* ((name (cadr expr))
               (current-task
                (and *current-task*
                     (not (eq? (nearest-name-kind name env) 'object))
                     (current-task-for-name name env)))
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
             (current-task current-task)
             ((and location
                   (not (eq? (nearest-name-kind name env) 'proc))
                   (or (not literal-found?)
                       (let ((value (location-get location)))
                         (and (enum-value? value)
                              (eq? (enum-base-name
                                    (enum-value-type value))
                                   base-expected))))
                   (let ((value (location-get location)))
                     (or (not (enum-value? value))
                         (not expected)
                         (and (enum-type? expected)
                              (eq? (enum-base-name
                                    (enum-value-type value))
                                   base-expected))
                         (not (lookup-proc name env)))))
              (location-get location))
             ((and literal-found?
                   (or (not (eq? (nearest-name-kind name env) 'proc))
                       (and expected (enum-type? expected)
                            (not (lookup-proc-can-return?
                                  name env expected)))))
              literal-value)
             ((and expected (lookup-proc name env)
                   (or (not location)
                       (and (not (eq? (nearest-name-kind name env) 'proc))
                            (let ((value (location-get location)))
                              (and (enum-value? value)
                                   (not (and (enum-type? expected)
                                             (eq? (enum-base-name
                                                   (enum-value-type value))
                                                  base-expected))))))))
              (nullary-function-call
               (select-overload-for-expected
                (lookup-proc name env) expected)
               env))
             ((and location (not (eq? (nearest-name-kind name env) 'proc)))
              (location-get location))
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
          (state-set-expected-apply-type! expected)
          (guard (e (#t (state-set-expected-apply-type! saved) (raise e)))
            (let ((result (eval-apply expr env)))
              (state-set-expected-apply-type! saved)
              result))))
       ((attr)
        (eval-attribute expr env))
       ((qualified)
        (let ((type (eval-attribute-base (cadr expr) env))
              (inner (caddr expr)))
          (if (not (or (scalar-type? type) (enum-type? type)
                       (array-type? type) (record-type? type)
                       (string-type? type) (access-type? type)
                       (task-type? type)))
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
             (when (not (qualification-operand-compatible? inner type env))
               (raise-program-error!
                "qualified expression operand type does not match subtype mark"))
             (convert-value type
                            (eval-expr-typed inner env
                                             (subtype-ultimate-base type))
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
              (let* ((boolean-target
                      (and (boolean-scalar-type? expected) expected))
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
                     (user-param-type
                      (let loop ((ps user-procs))
                        (cond ((null? ps) #f)
                              ((and (pair? (procedure-params (car ps)))
                                    (caddr (car (procedure-params (car ps)))))
                               (caddr (car (procedure-params (car ps)))))
                              (else (loop (cdr ps))))))
                     (operand
                      (cond
                        (boolean-target
                         (eval-expr-typed operand-expr env boolean-target))
                        ((pair? user-procs)
                         (if user-param-type
                             (eval-expr-typed operand-expr env user-param-type)
                             (eval-expr operand-expr env)))
                        (else
                         (eval-expr-typed
                          operand-expr env
                          (or (standard-boolean-type env)
                              (lookup-type 'boolean env))))))
                     (chosen
                      (and (pair? user-procs)
                           (select-operator
                            (make-overload-set user-procs)
                            (list operand) expected))))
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
                     (expected-type
                      (if (and target-type (record-type? target-type))
                          (aggregate-context-type target-type env)
                          target-type))
                     (value
                      (if (and expected-type (array-type? expected-type))
                          (eval-expr-typed
                           value-expr env
                           (aggregate-type-for
                            (cadr value-expr)
                            (make-array-value-dims
                             expected-type (array-type-dims expected-type)
                             (make-vector 0))
                            env))
                          (if expected-type
                              (eval-expr-typed value-expr env expected-type)
                              (eval-expr value-expr env))))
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
               (all? (eq? quantifier 'all)))
          (define (loop-var-type value)
            (cond ((enum-value? value) (enum-value-type value))
                  ((boolean-value? value) (lookup-type 'boolean env))
                  ((char? value) (lookup-type 'character env))
                  (else (lookup-type 'integer env))))
          (define (run-predicate var-type value)
            (let* ((frame (make-frame))
                   (cell (make-cell var-type #f value)))
              (define-object! var cell (list frame))
              (eval-condition predicate (cons frame env))))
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
        (let ((condition (eval-condition (cadr expr) env)))
          (if condition
              (eval-expr-typed (caddr expr) env expected)
              (eval-expr-typed (cadddr expr) env expected))))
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
              (not (any (lambda (a) (eq? (car a) 'named)) args))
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
         (let* ((expected *expected-apply-type*)
                (expected-call
                 (select-expected-call-overload
                  full-proc args expected env))
                (candidate-procs
                 (if (overload-set? full-proc)
                     (overload-set-procs full-proc)
                     (list full-proc)))
                (indexed-result
                 (and (or expected
                          (and (overload-set? full-proc)
                               (null? (matching-procedure-overloads
                                       (overload-set-procs full-proc) args))))
                      (select-result-index-overload
                       candidate-procs args expected env)))
                (selected
                 (or expected-call
                     (select-overload-for-expected full-proc expected))))
           (cond
             (expected-call
              (eval-procedure-call expected-call args env))
             ((and (not expected)
                   (overload-set? full-proc)
                   (null? (matching-procedure-overloads
                           (overload-set-procs full-proc) args))
                   indexed-result)
              (call-object
               (eval-procedure-call indexed-result '() env)))
             (indexed-result
              (call-object
               (eval-procedure-call indexed-result '() env)))
             ((and (procedure-value? selected)
                   (null? (procedure-params selected)))
              (call-object
               (eval-procedure-call selected '() env)))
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
                         (state-set-expected-indexed-element-type! *expected-apply-type*)
                         (guard (e (#t
                                    (state-set-expected-indexed-element-type! saved)
                                    (raise e)))
                           (let ((v (eval-expr base-expr env)))
                             (state-set-expected-indexed-element-type! saved)
                             v)))
                       (eval-expr base-expr env))))
              (call-object value))))))))))))
(define (eval-args-values args env)
  (map (lambda (assoc)
         (cond
           ((eq? (car assoc) 'pos) (eval-expr (cadr assoc) env))
           ((eq? (car assoc) 'named) (eval-expr (caddr assoc) env))
           (else (ada-internal-error (string-append "invalid argument association " (display-to-string assoc))))))
       args))
;; Statement-call context.  A call statement installs a fresh context pair
;; (claimed . statement-call); the first procedure call executed under it
;; claims it, and calls nested inside that call run with no statement context
;; so that only the outermost call performs in-out write-back.  Forwarding
;; steps of the same call (overload selection) keep the context.
(define (statement-call-context? value)
  (and (pair? value) (eq? (cdr value) 'statement-call)))
(define (call-with-statement-context forwarded? thunk)
  (let ((context *statement-call*)
        (result #f))
    (cond
      ((not (statement-call-context? context)) (thunk))
      (forwarded? (thunk))
      ((car context)
       ;; Already claimed: this call is nested inside the statement call.
       (dynamic-wind
         (lambda () (state-set-statement-call! #f))
         (lambda () (set! result (thunk)))
         (lambda () (state-set-statement-call! context)))
       result)
      (else
       ;; Outermost call of the call statement: claim the context for it.
       (set-car! context #t)
       (dynamic-wind
         (lambda () #f)
         (lambda () (set! result (thunk)))
         (lambda () (set-car! context #f)))
       result))))
(define (eval-procedure-call-core proc args env)
  (cond
    ((builtin? proc)
     (let ((saved-statement-call *statement-call*)
           (kind (builtin-kind proc)))
       (cond
         ((eq? kind 'math)
          (state-set-statement-call! #f)
          (let ((result (execute-math-builtin proc args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'complex)
          (state-set-statement-call! #f)
          (let ((result (execute-complex-builtin proc args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'complex-math)
          (state-set-statement-call! #f)
          (let ((result (execute-complex-math-builtin proc args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'get)
          (state-set-statement-call! #f)
          (let ((result (execute-numeric-get proc args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'put)
          (state-set-statement-call! #f)
          (let ((result (execute-numeric-put proc args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((and (eq? kind 'random-uniform) (= (length args) 2))
          (state-set-statement-call! #f)
          (let* ((gen-expr (assoc-arg-expr args 'gen 0))
                 (result-expr (assoc-arg-expr args 'result 1))
                 (gen (eval-expr gen-expr env))
                 (target (eval-lvalue result-expr env))
                 (value ((builtin-function proc) (list gen))))
            (location-set! target value)
            (state-set-statement-call! saved-statement-call)
            #f))
         ((eq? kind 'find-token)
          (state-set-statement-call! #f)
          (let ((result (execute-find-token args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'bounded-find-token)
          (state-set-statement-call! #f)
          (let ((result (execute-bounded-find-token args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'unbounded-find-token)
          (state-set-statement-call! #f)
          (let ((result (execute-unbounded-find-token args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'get-line)
          (state-set-statement-call! #f)
          (let ((result (execute-get-line args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'complex-io-put)
          (state-set-statement-call! #f)
          (let ((result (execute-complex-io-put proc args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'complex-io-get)
          (state-set-statement-call! #f)
          (let ((result (execute-complex-io-get proc args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'env-iterate)
          (state-set-statement-call! #f)
          (let ((result (execute-environment-variables-iterate args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'wide-get)
          (state-set-statement-call! #f)
          (let ((result (execute-wide-text-get args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'real-time-split)
          (state-set-statement-call! #f)
          (let ((result (execute-real-time-split args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'calendar-split)
          (state-set-statement-call! #f)
          (let ((result (execute-calendar-split proc args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'stc-set-true)
          (state-set-statement-call! #f)
          (let ((result (execute-stc-set-true args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'stc-set-false)
          (state-set-statement-call! #f)
          (let ((result (execute-stc-set-false args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'stc-suspend)
          (state-set-statement-call! #f)
          (let ((result (execute-stc-suspend args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'text-io-get-line)
          (state-set-statement-call! #f)
          (let ((result (execute-text-io-get-line proc args env)))
            (state-set-statement-call! saved-statement-call)
            result))
         ((eq? kind 'named)
          (state-set-statement-call! #f)
          (call-with-values
           (lambda () (eval-named-builtin-entries args env))
           (lambda (entries types)
             (let ((result
                    ((builtin-function proc)
                     entries types env *expected-apply-type*)))
               (state-set-statement-call! saved-statement-call)
               result))))
         (else
          (state-set-statement-call! #f)
          (let ((values (eval-args-values args env)))
            (state-set-statement-call! saved-statement-call)
            ((builtin-function proc) values))))))
    ((overload-set? proc)
     (if (let loop ((ps (overload-set-procs proc)))
           (cond ((null? ps) #t)
                 ((builtin? (car ps)) (loop (cdr ps)))
                 (else #f)))
         (eval-procedure-call
          (choose-builtin-overload (overload-set-procs proc) args env)
          args env #t)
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
       (eval-procedure-call (select-overload combined args env) args env #t))))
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
       (call-closure chosen args env)))
    (else (ada-internal-error "attempt to call a non-procedure"))))

(define (eval-procedure-call proc args env . forwarded)
  (call-with-statement-context
   (and (pair? forwarded) (car forwarded))
   (lambda () (eval-procedure-call-core proc args env))))


;; Install internal upward hooks between the facade core and family modules.
(set-evaluator-overloads-hooks! eval-expr)
(set-call-standard-operator-hook! eval-standard-operator)
(set-evaluator-expression-aggregates-hooks! eval-expr eval-expr-typed)
(set-evaluator-membership-hooks! eval-expr eval-expr-typed)
(set-evaluator-expression-indexing-hooks! eval-expr eval-expr-typed)
(set-evaluator-tasking-hooks! eval-expr exec-declarations)
(set-evaluator-expression-names-hooks! eval-expr eval-procedure-call)
(set-evaluator-builtins-hooks! eval-expr)

))
