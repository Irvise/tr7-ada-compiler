;;; Generic declaration, package/subprogram instantiation and package declaration handlers.
(define-library (tr7-ada evaluator-declaration-generics)
  (export exec-generics-declaration package-instance-origin record-package-origin! resolve-package-template-target set-evaluator-declaration-generics-hooks!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error cadddr caddr cddddr package-parent-name replace-dotted-first-component)
          (only (tr7-ada state) *generic-formal-type-names* *generic-subprogram-formals* *generic-subprogram-templates* *package-aliases* *package-instance-origins* *active-generic-type-bindings* state-set-active-generic-type-bindings! state-set-generic-subprogram-formals! state-set-generic-subprogram-templates! state-set-package-aliases! state-set-package-instance-origins!)
          (only (tr7-ada values) any builtin location-get make-cell make-procedure make-scope-instance-marker overload-set-procs overload-set? procedure-forward? procedure-params procedure-return procedure-value? raise-program-error! type-name)
          (only (tr7-ada types) access-type-designated access-type? make-access-type make-private-type record-value-set-constrained! record-value?)
          (only (tr7-ada env) apply-use-clauses! define-in-frame! define-object! define-proc! define-type! expand-package-alias find-package-frame frame-lookup-entry import-package! lookup-object lookup-proc lookup-proc-local lookup-type make-frame mirror-package! package-parent-name package-scope-env register-package-frame! remove-qualified-bindings! frame-slot symbol-last-suffix)
          (only (tr7-ada numerics) install-complex-types-package! install-discrete-random-package!)
          (only (tr7-ada element-io) install-element-io-package!)
          (only (tr7-ada text-io) install-numeric-io-package!)
          (only (tr7-ada utf-encoding) utf-filter)
          (only (tr7-ada strings) equal-case-insensitive less-case-insensitive)
          (only (tr7-ada formatting) install-bounded-io-package! install-bounded-package! install-decimal-output-instance!)
          (only (tr7-ada runtime-values) copy-value require-type)
          (only (tr7-ada unchecked) unchecked-convert-value)
          (only (tr7-ada containers) install-bounded-hashed-maps-package! install-bounded-hashed-sets-package! install-bounded-list-package! install-bounded-maps-package! install-bounded-sets-package! install-bounded-vectors-package! install-generic-keys-package! install-hashed-maps-package! install-hashed-sets-package! install-holder-package! install-list-package! install-ordered-maps-package! install-ordered-sets-package! install-queue-interface-package! install-queue-package! install-tree-package! install-vector-sorting-package! install-vectors-package! queue-interface-element-type)
          (only (tr7-ada names) container-actual-spec dotted-name expand-generic-formals generic-actual-expression unique-names)
          (only (tr7-ada package-runtime) install-generic-complex-elementary-package! install-generic-complex-io-package!)
          (only (tr7-ada hooks) hook-invoke hook-set! make-hook)
          (only (tr7-ada evaluator-types) fresh-anonymous-type-name resolve-type-spec)
          (only (tr7-ada evaluator-lvalues) eval-lvalue)
          (only (tr7-ada evaluator-calls) bounded-length-actual formal-subprogram-profile-matches? generic-type-actual-spec resolve-generic-actual-subprogram resolve-generic-formal-package-actual resolve-params subprogram-instance resolve-formal-subprogram-actual subprogram-instance-from-formals)
          (only (tr7-ada evaluator-statements) execute-body execute-body-with-prelude)
          (only (tr7-ada evaluator-expressions) activate-tasks-in-frame! eval-expr eval-expr-typed eval-procedure-call)
          )
  (begin

(define *actual-package-name-hook* (make-hook "evaluator-declaration-generics actual-package-name"))
(define (actual-package-name . args) (apply hook-invoke *actual-package-name-hook* args))
(define *container-comparator-symbol-hook* (make-hook "evaluator-declaration-generics container-comparator-symbol"))
(define (container-comparator-symbol . args) (apply hook-invoke *container-comparator-symbol-hook* args))
(define *container-function-value-closure-hook* (make-hook "evaluator-declaration-generics container-function-value-closure"))
(define (container-function-value-closure . args) (apply hook-invoke *container-function-value-closure-hook* args))
(define *container-hash-function-closure-hook* (make-hook "evaluator-declaration-generics container-hash-function-closure"))
(define (container-hash-function-closure . args) (apply hook-invoke *container-hash-function-closure-hook* args))
(define *find-generic-package-template-hook* (make-hook "evaluator-declaration-generics find-generic-package-template"))
(define (find-generic-package-template . args) (apply hook-invoke *find-generic-package-template-hook* args))
(define *generic-actual-function-procedure-hook* (make-hook "evaluator-declaration-generics generic-actual-function-procedure"))
(define (generic-actual-function-procedure . args) (apply hook-invoke *generic-actual-function-procedure-hook* args))
(define *install-generic-elementary-functions-package!-hook* (make-hook "evaluator-declaration-generics install-generic-elementary-functions-package!"))
(define (install-generic-elementary-functions-package! . args) (apply hook-invoke *install-generic-elementary-functions-package!-hook* args))
(define *queue-actual-package-name-hook* (make-hook "evaluator-declaration-generics queue-actual-package-name"))
(define (queue-actual-package-name . args) (apply hook-invoke *queue-actual-package-name-hook* args))
(define *register-generic-package-template!-hook* (make-hook "evaluator-declaration-generics register-generic-package-template!"))
(define (register-generic-package-template! . args) (apply hook-invoke *register-generic-package-template!-hook* args))
(define *resolve-discrete-random-actual-hook* (make-hook "evaluator-declaration-generics resolve-discrete-random-actual"))
(define (resolve-discrete-random-actual . args) (apply hook-invoke *resolve-discrete-random-actual-hook* args))
(define *resolve-generic-float-actual-hook* (make-hook "evaluator-declaration-generics resolve-generic-float-actual"))
(define (resolve-generic-float-actual . args) (apply hook-invoke *resolve-generic-float-actual-hook* args))
(define *exec-declaration-hook* (make-hook "evaluator-declaration-generics exec-declaration"))
(define (exec-declaration . args) (apply hook-invoke *exec-declaration-hook* args))
(define *exec-declarations-hook* (make-hook "evaluator-declaration-generics exec-declarations"))
(define (exec-declarations . args) (apply hook-invoke *exec-declarations-hook* args))
(define *register-string-bound-for-type!-hook* (make-hook "evaluator-declaration-generics register-string-bound-for-type!"))
(define (register-string-bound-for-type! . args) (apply hook-invoke *register-string-bound-for-type!-hook* args))

(define (set-evaluator-declaration-generics-hooks! actual-package-name container-comparator-symbol container-function-value-closure container-hash-function-closure find-generic-package-template generic-actual-function-procedure install-generic-elementary-functions-package! queue-actual-package-name register-generic-package-template! resolve-discrete-random-actual resolve-generic-float-actual exec-declaration exec-declarations register-string-bound-for-type!)
  (hook-set! *actual-package-name-hook* actual-package-name)
  (hook-set! *container-comparator-symbol-hook* container-comparator-symbol)
  (hook-set! *container-function-value-closure-hook* container-function-value-closure)
  (hook-set! *container-hash-function-closure-hook* container-hash-function-closure)
  (hook-set! *find-generic-package-template-hook* find-generic-package-template)
  (hook-set! *generic-actual-function-procedure-hook* generic-actual-function-procedure)
  (hook-set! *install-generic-elementary-functions-package!-hook* install-generic-elementary-functions-package!)
  (hook-set! *queue-actual-package-name-hook* queue-actual-package-name)
  (hook-set! *register-generic-package-template!-hook* register-generic-package-template!)
  (hook-set! *resolve-discrete-random-actual-hook* resolve-discrete-random-actual)
  (hook-set! *resolve-generic-float-actual-hook* resolve-generic-float-actual)
  (hook-set! *exec-declaration-hook* exec-declaration)
  (hook-set! *exec-declarations-hook* exec-declarations)
  (hook-set! *register-string-bound-for-type!-hook* register-string-bound-for-type!)
  #t)

(define (ada-operator-name? name)
  (memq name '(= /= < <= > >= + - * / ** & abs not and or xor mod rem)))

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

(define (package-instance-origin name)
  (let loop ((n name) (seen '()))
    (and (symbol? n)
         (not (memq n seen))
         (let ((entry (assq n *package-instance-origins*)))
           (if entry
               (let ((next (cdr entry)))
                 (or (loop next (cons n seen)) next))
               #f)))))

(define (package-ancestor-frames name)
  (let loop ((parent (package-parent-name name)) (acc '()))
    (if parent
        (let ((frame (find-package-frame parent)))
          (loop (package-parent-name parent)
                (if frame (append acc (list frame)) acc)))
        acc)))

(define (record-package-origin! name origin)
  (when (and (symbol? name) (symbol? origin))
    (state-set-package-instance-origins! (cons (cons name origin) *package-instance-origins*))))

(define (seed-qualified-formal-procedures! package-name source target)
  (for-each
   (lambda (entry)
     (define-in-frame!
      target 2
      (string->symbol
       (string-append (symbol->string package-name) "."
                      (symbol->string (car entry))))
      (cdr entry)))
   (reverse (frame-slot source 2))))

(define (with-generic-type-bindings bindings thunk)
  (let ((saved *active-generic-type-bindings*))
    (state-set-active-generic-type-bindings! (append bindings saved))
    (guard (e (#t (state-set-active-generic-type-bindings! saved) (raise e)))
      (let ((result (thunk)))
        (state-set-active-generic-type-bindings! saved)
        result))))
(define (resolve-package-template-target target)
  (if (not (symbol? target))
      target
      (let* ((text (symbol->string target))
             (dot (let loop ((i 0))
                    (cond ((>= i (string-length text)) #f)
                          ((char=? (string-ref text i) #\.) i)
                          (else (loop (+ i 1)))))))
        (if dot
            (let* ((prefix (string->symbol (substring text 0 dot)))
                   (alias (package-instance-origin prefix)))
              (if alias
                  (replace-dotted-first-component target alias)
                  target))
            target))))

(define (generic-package-template-key name)
  (and (symbol? name)
       (string->symbol
        (string-append "$generic-package-template:"
                       (symbol->string name)))))
(define (scoped-generic-package-template name env)
  (let ((loc (and (generic-package-template-key name)
                  (pair? env)
                  (guard (e (#t #f))
                    (lookup-object (generic-package-template-key name) env)))))
    (and loc (location-get loc))))
(define (package-member-generic-template target)
  (let* ((prefix (and (symbol? target) (package-parent-name target)))
         (suffix (and (symbol? target) (symbol-last-suffix target)))
         (frame (and prefix (find-package-frame prefix)))
         (entry (and frame suffix
                     (frame-lookup-entry
                      frame 0 (generic-package-template-key suffix)))))
    (and entry (location-get (cdr entry)))))

(define (find-generic-package-template-resolved target . env-arg)
  (let ((env (and (pair? env-arg) (car env-arg))))
    (or (scoped-generic-package-template target env)
        (package-member-generic-template target)
        (find-generic-package-template target)
        (let ((resolved (resolve-package-template-target target)))
          (and (not (eq? resolved target))
               (or (scoped-generic-package-template resolved env)
                   (find-generic-package-template resolved))))
        (let ((suffix (and (symbol? target)
                           (symbol-last-suffix target))))
          (and suffix
               (or (scoped-generic-package-template suffix env)
                   (find-generic-package-template suffix)))))))

(define (generic-template-visible-type-names decls)
  (let loop ((ds decls) (acc '()))
    (cond
      ((null? ds) (reverse acc))
      ((and (pair? (car ds)) (eq? (car (car ds)) 'private-part))
       (reverse acc))
      ((and (pair? (car ds)) (eq? (car (car ds)) 'type-decl)
            (symbol? (cadr (car ds))))
       (loop (cdr ds) (cons (cadr (car ds)) acc)))
      (else (loop (cdr ds) acc)))))

(define (install-placeholder-formal-package! formal env)
  (let* ((formal-name (cadr formal))
         (raw-target (caddr formal))
         (target (resolve-package-template-target raw-target))
         (template (find-generic-package-template-resolved raw-target env)))
    (if (not template)
        (ada-internal-error
         (string-append "unknown generic formal package target: "
                        (symbol->string raw-target)))
        (let* ((spec (vector-ref template 3))
               (decls (if (and (pair? spec) (>= (length spec) 3))
                          (caddr spec)
                          '()))
               (formals (vector-ref template 2))
               (type-names (unique-names
                            (append (generic-template-visible-type-names decls)
                                    (let loop ((fs formals) (acc '()))
                                      (cond ((null? fs) (reverse acc))
                                            ((and (pair? (car fs))
                                                  (eq? (car (car fs)) 'type-decl)
                                                  (symbol? (cadr (car fs))))
                                             (loop (cdr fs)
                                                   (cons (cadr (car fs)) acc)))
                                            (else (loop (cdr fs) acc)))))))
               (frame (make-frame)))
          (for-each
           (lambda (type-name)
             (define-type! type-name (make-private-type type-name)
                           (list frame)))
           type-names)
          (register-package-frame! formal-name frame)
          (mirror-package! formal-name frame env)
          (record-package-origin! formal-name
                                  (vector-ref template 1))
          frame))))

(define (exec-generics-declaration decl env)
  (case (car decl)
((generic-declaration)
     (let* ((formals (cadr decl))
            (unit (caddr decl))
            (genv (cons (make-frame) env)))
       ;; Generic formal declarations belong to the generic unit's own
       ;; declarative region; they must not hide declarations in the
       ;; enclosing region.
       (for-each
        (lambda (formal)
          (cond
            ((and (pair? formal) (eq? (car formal) 'generic-package-decl))
             (install-placeholder-formal-package! formal genv))
            ((and (pair? formal)
                  (memq (car formal)
                        '(use-clause use-type-clause use-all-type-clause)))
             #f)
            (else (exec-declaration formal genv))))
        formals)
       (for-each
        (lambda (formal)
          (when (and (pair? formal)
                     (eq? (car formal) 'use-clause))
            (import-package! (cadr formal) (car genv) genv)))
        formals)
       (cond
         ((eq? (car unit) 'package-spec)
          (let* ((name (cadr unit))
                 (top-level?
                  (and (symbol? name)
                       (eq? (find-package-frame name) (car env))))
                 (template
                  (if top-level?
                      (register-generic-package-template!
                       name formals unit)
                      ;; Local generic templates live only in their lexical
                      ;; scope object, so repeated elaboration cannot grow
                      ;; or pollute the global library-template registry.
                      (vector 'generic-package name formals unit #f #f #f #f))))
            (when (>= (vector-length template) 8)
              (vector-set! template 7 env))
            (define-object!
             (generic-package-template-key name)
             (make-cell #f #f template)
             env)))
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
            (state-set-generic-subprogram-formals! (cons (cons name target-formals)
                        *generic-subprogram-formals*))))
         (else
          (exec-declaration unit genv)
          (if (memq (car unit)
                    '(subprogram subprogram-forward subprogram-rename))
              (let* ((unit-name (cadr unit))
                     (binding (lookup-proc-local unit-name genv))
                     (registered-formals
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
                (when binding
                  (define-proc! unit-name binding env))
                (state-set-generic-subprogram-formals! (cons (cons unit-name registered-formals)
                            *generic-subprogram-formals*))
                (when binding
                  (state-set-generic-subprogram-templates!
                   (cons (cons unit-name binding)
                         *generic-subprogram-templates*)))))))))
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
        ((or (eq? resolved 'direct_io)
             (eq? resolved 'sequential_io)
             (eq? (symbol-last-suffix resolved) 'direct_io)
             (eq? (symbol-last-suffix resolved) 'sequential_io))
         (let* ((frame (make-frame))
                (suffix (or (symbol-last-suffix resolved) resolved))
                (element-spec (container-actual-spec actual-specs 'element_type 0))
                (element-type (resolve-type-spec
                               (generic-type-actual-spec element-spec) env)))
           (install-element-io-package!
            name
            (if (eq? suffix 'direct_io) 'direct 'sequential)
            element-type frame env)
           (register-package-frame! name frame)
           (mirror-package! name frame env)))
        ((memq (or (symbol-last-suffix resolved) resolved)
               '(enumeration_io integer_io modular_io float_io fixed_io decimal_io))
         (let* ((frame (make-frame))
                (suffix (or (symbol-last-suffix resolved) resolved))
                (actual (car actual-specs))
                (type (resolve-type-spec actual env)))
           (install-numeric-io-package! suffix type frame env)
           (register-package-frame! name frame)
           (mirror-package! name frame env)))
        (else
     (let* ((template
             (or (find-generic-package-template-resolved target env)
                 (ada-internal-error
                  (string-append "unknown generic package "
                                 (symbol->string target)))))
            (formals (expand-generic-formals (vector-ref template 2)))
            (spec (vector-ref template 3))
            (body-decls (vector-ref template 4))
            (body-stmts (vector-ref template 5))
            (decl-env (or (and (>= (vector-length template) 8)
                               (vector-ref template 7))
                          env))
            (formal-frame (make-frame))
            (frame (make-frame))
            (type-bindings '())
            (ancestor-frames (package-ancestor-frames name))
            (penv (cons frame (cons formal-frame
                                    (append ancestor-frames env)))))
       (when (and (not body-decls)
                  (let needs-body? ((ds (caddr spec)))
                    (cond
                      ((null? ds) #f)
                      ((and (pair? (car ds))
                            (memq (car (car ds))
                                  '(subprogram-forward task-type-decl
                                    protected-type-decl)))
                       #t)
                      (else (needs-body? (cdr ds))))))
         (raise-program-error!
          "generic package body is not elaborated"))
       (let* ((n (length formals))
              (slots (make-vector n #f)))
         (let loop ((as actual-specs) (pos 0))
           (when (pair? as)
             (let* ((spec (car as))
                    (named (and (pair? spec)
                                (eq? (car spec) 'generic-actual)
                                (symbol? (cadr spec))
                                (cadr spec))))
               (if named
                   (let find ((i 0))
                     (cond
                       ((>= i n)
                        (ada-internal-error
                         (string-append
                          "unknown generic formal parameter '"
                          (symbol->string named) "'")))
                       ((eq? (cadr (list-ref formals i)) named)
                        (vector-set! slots i spec)
                        (loop (cdr as) pos))
                       (else (find (+ i 1)))))
                   (let place ((p pos))
                     (cond
                       ((>= p n)
                        (ada-internal-error "too many generic actuals"))
                       ((vector-ref slots p) (place (+ p 1)))
                       (else
                        (vector-set! slots p spec)
                        (loop (cdr as) (+ p 1)))))))))
         (let loop ((i 0))
           (when (< i n)
             (let* ((formal (list-ref formals i))
                    (actual-spec (vector-ref slots i)))
               (case (car formal)
                 ((type)
                  (unless actual-spec
                    (ada-internal-error "generic package actual count mismatch"))
                  (let ((actual-type
                         (resolve-type-spec
                          (generic-type-actual-spec actual-spec)
                          env)))
                    (define-in-frame! formal-frame 1 (cadr formal)
                                      actual-type)
                    (when (pair? actual-type)
                      (set! type-bindings
                            (cons (cons (type-name actual-type) frame)
                                  type-bindings)))))
                 ((subprogram)
                  (let* ((default (and (>= (length formal) 6)
                                       (list-ref formal 5)))
                         (effective-spec
                          (or actual-spec
                              (and default
                                   (list 'generic-actual-value
                                         (cond
                                           ((and (eq? default 'box)
                                                 (ada-operator-name?
                                                  (cadr formal)))
                                            (list 'string
                                                  (symbol->string (cadr formal))))
                                           ((eq? default 'box)
                                            (list 'name (cadr formal)))
                                           ((pair? default) default)
                                           (else
                                            (list 'name default))))))))
                    (unless effective-spec
                      (ada-internal-error "generic package actual count mismatch"))
                    (let* ((expr (generic-actual-expression effective-spec))
                         (profile-env (cons formal-frame decl-env))
                         (resolution-env
                          (if (and (not actual-spec)
                                   default
                                   (not (eq? default 'box)))
                              decl-env
                              env))
                         (proc (or (resolve-formal-subprogram-actual
                                    expr formal resolution-env profile-env)
                                   (ada-internal-error
                                    (string-append
                               "generic actual subprogram not found: "
                               (let ((n (and (pair? expr)
                                             (memq (car expr) '(name select))
                                             (dotted-name expr))))
                                 (cond ((and n (symbol? n))
                                        (symbol->string n))
                                       ((pair? expr)
                                        (symbol->string (car expr)))
                                       (else "atom")))))))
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
                    (let* ((pname (cadr formal))
                           (formal-params (and (>= (length formal) 4)
                                               (list-ref formal 3)))
                           (formal-ret (and (>= (length formal) 5)
                                            (list-ref formal 4)))
                           (resolved-params
                            (if (list? formal-params)
                                (resolve-params formal-params profile-env)
                                '()))
                           (resolved-ret
                            (and formal-ret
                                 (resolve-type-spec formal-ret profile-env)))
                           ;; Calls inside the generic use the formal's
                           ;; parameter names, while the actual subprogram may
                           ;; have different names for the same profile.
                           ;; Keep the actual proc's parameter/result type
                           ;; views so generic formal scalar subtypes do not
                           ;; add constraints that the formal subprogram
                           ;; profile (or an attribute default) does not have.
                           (actual-params (and (procedure-value? proc)
                                               (procedure-params proc)))
                           (wrapper-params
                            (if (and (pair? actual-params)
                                     (= (length actual-params)
                                        (length resolved-params)))
                                (map (lambda (fp ap)
                                       (list (car fp) (cadr fp) (caddr ap)
                                             (cadddr fp)))
                                     resolved-params actual-params)
                                resolved-params))
                           (wrapper-ret
                            (or (and (procedure-value? proc)
                                     (procedure-return proc))
                                resolved-ret))
                           (wrapper
                            (make-procedure pname wrapper-params wrapper-ret
                                            '() (list 'rename proc)
                                            profile-env)))
                      (define-proc! pname wrapper (list formal-frame))
                      (define-proc! pname wrapper (list frame))))))
                 ((package)
                  (unless actual-spec
                    (ada-internal-error "generic package actual count mismatch"))
                  (let* ((resolved
                          (resolve-generic-formal-package-actual
                           formal actual-spec env))
                         (pkg-frame (cadr resolved)))
                    (mirror-package! (cadr formal) pkg-frame
                                     (list formal-frame))
                    (register-package-frame! (cadr formal) pkg-frame)
                    (record-package-origin!
                     (cadr formal)
                     (or (package-instance-origin (car resolved))
                         (car resolved)))))
                 (else
                  (let* ((name (cadr formal))
                         (mode (caddr formal))
                         (type (resolve-type-spec (cadddr formal)
                                                  (cons formal-frame env)))
                         (default (and (>= (length formal) 5)
                                       (list-ref formal 4)))
                         (missing? (not actual-spec))
                         (actual-expr
                          (if missing?
                              default
                              (generic-actual-expression actual-spec))))
                    (when missing?
                      (unless default
                        (ada-internal-error
                         "generic package actual count mismatch")))
                    (if (memq mode '(out in-out))
                        (define-object! name (eval-lvalue actual-expr env)
                                        (list formal-frame))
                        (let ((value
                               (copy-value
                                (require-type
                                 type
                                 (eval-expr-typed
                                  actual-expr
                                  (if missing?
                                      (cons formal-frame env)
                                      env)
                                  type)
                                 (symbol->string name)))))
                          (when (record-value? value)
                            (record-value-set-constrained! value #t))
                          (register-string-bound-for-type! type value)
                          (define-object! name
                                          (make-cell type
                                                     (if (eq? mode 'in) #f #t)
                                                     value)
                                          (list formal-frame))))))))
               (loop (+ i 1))))
       ;; Use clauses in the generic formal part are visible throughout the
       ;; instantiated package.
       (for-each
        (lambda (formal)
          (when (and (pair? formal)
                     (eq? (car formal) 'use-clause))
            (import-package! (cadr formal) frame env)))
        (vector-ref template 2))
       ;; Generic formal types are visible as declarations of each instance
       ;; (for qualified names such as Instance.Element_Type and to make
       ;; formal-package visible parts include the template formal part).
       (for-each
        (lambda (formal)
          (when (and (pair? formal) (eq? (car formal) 'type))
            (let* ((fname (cadr formal))
                   (entry (frame-lookup-entry formal-frame 1 fname)))
              (when entry
                (define-in-frame! frame 1 fname (cdr entry))))))
        formals)
       (define-object! '$package-name
                       (make-cell #f #f name) (list frame))
       (define-object! '$scope-instance
                       (make-cell #f #f
                                  (make-scope-instance-marker
                                   (let ((parent
                                          (lookup-object '$scope-instance env)))
                                     (and parent (location-get parent)))
                                   decl))
                       (list frame))
       (register-package-frame! name frame)
       (apply-use-clauses! (cadddr spec) frame env)
       (seed-qualified-formal-procedures! (vector-ref template 1)
                                          formal-frame formal-frame)
       (let* ((generic-name (vector-ref template 1))
              (aliased? (and (symbol? generic-name)
                             (not (eq? generic-name name)))))
         (when aliased?
           (state-set-package-aliases!
            (cons (cons generic-name name) *package-aliases*)))
         (with-generic-type-bindings
          type-bindings
          (lambda () (exec-declarations (caddr spec) penv)))
         (when aliased?
           (state-set-package-aliases!
            (let loop ((aliases *package-aliases*) (acc '()))
              (cond ((null? aliases) (reverse acc))
                    ((eq? (caar aliases) generic-name)
                     (loop (cdr aliases) acc))
                    (else (loop (cdr aliases) (cons (car aliases) acc))))))))
       ;; The generic's own package name is visible inside its body and
       ;; denotes the current instance.  Mirror the qualified bindings into
       ;; the instance's formal frame so it stays local to this instance.
       (mirror-package! (vector-ref template 1) frame (list formal-frame))
       (when body-decls
         (let ((body-env
                (let ((captured (or (vector-ref template 6) decl-env)))
                  (cons frame
                        (cons formal-frame
                              (append ancestor-frames captured))))))
           (with-generic-type-bindings
            type-bindings
            (lambda ()
              ;; Make each elaborated body declaration visible through
              ;; the generic package name before elaborating the next one
              ;; (a nested instantiation can reference an earlier body
              ;; declaration with an expanded name).
              (for-each
               (lambda (d)
                 (exec-declaration d body-env)
                 (mirror-package! (vector-ref template 1) frame
                                  (list formal-frame)))
               body-decls)
              (let ((signal
                     (execute-body-with-prelude
                      body-stmts body-env
                      (lambda () (activate-tasks-in-frame! frame)))))
                (when (not (eq? signal 'normal))
                  (ada-internal-error
                   "invalid control signal in generic package body")))))))
       (record-package-origin! name (vector-ref template 1))
       (mirror-package! name frame env)))))))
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
                 (make-procedure
                  name
                  (list (list 'x 'in source-type #f))
                  target-type '()
                  (list 'unchecked-conversion source-type target-type)
                  env)))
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
                   (if generic-formals
                       '()
                       (map (lambda (spec)
                              (cons (cadr spec)
                                    (eval-expr (caddr spec) env)))
                            object-specs)))
                  (template
                   (and (symbol? target-name)
                        (not (package-parent-name target-name))
                        (let ((entry (or (assq target-name
                                               *generic-subprogram-templates*)
                                         (let ((suffix (symbol-last-suffix
                                                        target-name)))
                                           (and suffix
                                                (assq suffix
                                                      *generic-subprogram-templates*))))))
                          (and entry (cdr entry)))))
                  (target (or template
                              (lookup-proc target-name env)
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
       (when (and (procedure-value? target)
                  (procedure-forward? target))
         (raise-program-error!
          "generic subprogram body is not elaborated"))
       (if generic-formals
           (subprogram-instance-from-formals target generic-formals
                                             actual-specs env name)
           (subprogram-instance
            target
            (map (lambda (spec) (resolve-type-spec spec env)) type-specs)
            env name object-bindings)))))))
((package-rename)
     (let* ((name (cadr decl))
            (target (caddr decl))
            (canonical-target (or (expand-package-alias target) target))
            (frame (find-package-frame target))
            (parent-location (lookup-object '$package-name env))
            (parent-name (and parent-location (location-get parent-location)))
            (canonical-name
             (if (and (symbol? parent-name) (not (eq? parent-name name)))
                 (string->symbol
                  (string-append (symbol->string parent-name) "."
                                 (symbol->string name)))
                 name)))
       (if (or frame
               (memq canonical-target
                     '(ada.strings.bounded ada.strings.wide_bounded
                       ada.strings.wide_wide_bounded
                       ada.strings.wide_unbounded
                       ada.strings.wide_wide_unbounded
                       ada.text_io.editing.decimal_output)))
           (begin
             (state-set-package-aliases!
              (cons (cons name canonical-target) *package-aliases*))
             (when frame
               (register-package-frame! canonical-name frame)
               (unless (eq? canonical-name name)
                 (register-package-frame! name frame))
               (record-package-origin! name
                                       (or (package-instance-origin canonical-target)
                                           canonical-target))
               (remove-qualified-bindings! (car env) canonical-name)
               (mirror-package! canonical-name frame env)))
           (ada-internal-error "renamed package not found"))))
((package-spec)
     (let* ((name (cadr decl))
            (decls (caddr decl))
            (contexts (cadddr decl))
            (frame (make-frame))
            (penv (package-scope-env frame name env))
            (parent-location (lookup-object '$package-name env))
            (parent-name (and parent-location (location-get parent-location)))
            (label-location (lookup-object '$block-label env))
            (label (and label-location (location-get label-location)))
            (canonical-name
             (if (symbol? parent-name)
                 (string->symbol
                  (string-append (symbol->string parent-name) "."
                                 (symbol->string name)))
                 name)))
       (define-object! '$package-name
                       (make-cell #f #f canonical-name) (list frame))
       (register-package-frame! canonical-name frame)
       (unless (eq? canonical-name name)
         (register-package-frame! name frame))
       (when (symbol? label)
         (register-package-frame!
          (string->symbol
           (string-append (symbol->string label) "."
                          (symbol->string canonical-name)))
          frame))
       (apply-use-clauses! contexts frame env)
       (define-object! '$scope-instance
                       (make-cell #f #f
                                  (make-scope-instance-marker
                                   (let ((parent
                                          (lookup-object '$scope-instance env)))
                                     (and parent (location-get parent)))
                                   decl))
                       (list frame))
       (exec-declarations decls penv)
       (mirror-package! name frame env)))
((package-body)
     (let* ((name (cadr decl))
            (decls (caddr decl))
            (stmts (cadddr decl))
            (contexts (car (cddddr decl)))
            (template (or (scoped-generic-package-template name env)
                          (find-generic-package-template name))))
       (if template
           (let ((context-frame (make-frame)))
             (apply-use-clauses! contexts context-frame env)
             (vector-set! template 4 decls)
             (vector-set! template 5 stmts)
             (vector-set! template 6 (cons context-frame env)))
           (let* ((frame (or (find-package-frame name)
                             (ada-internal-error "package body without spec")))
                  (context-frame (make-frame))
                  (base-env (package-scope-env frame name env))
                  (penv (cons frame (cons context-frame (cdr base-env)))))
             ;; Context use clauses of a package body are local to its body
             ;; and must not leak into the package specification view.
             (apply-use-clauses! contexts context-frame env)
             (exec-declarations decls penv)
             (mirror-package! name frame env)
             (let ((signal
                    (execute-body-with-prelude
                     stmts penv
                     (lambda () (activate-tasks-in-frame! frame)))))
               (when (not (eq? signal 'normal))
                 (ada-internal-error
                  "invalid control signal in package body")))))))
    (else (ada-internal-error "unexpected declaration tag in handler"))))

))
