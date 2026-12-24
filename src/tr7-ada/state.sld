;;; Mutable runtime state shared across interpreter modules.
(define-library (tr7-ada state)
  (export
    *return-type*
    *trace?*
    *call-stack*
    *current-exception*
    *current-stmt*
    *predefined-exceptions*
    *argument-error*
    *private-scope*
    *hidden-procedures*
    *main-program-name*
    *simulated-clock*
    *task-bodies*
    *activated-tasks*
    *controlled-objects*
    *controlled-allocations*
    *deferred-task-activations*
    *task-completing*
    *task-owner-frames*
    *access-type-owners*
    *current-task-entry*
    *suspended-tasks*
    *protected-bodies*
    *random-reset-count*
    *complex-type-registry*
    *current-task*
    *task-return*
    *builtin-bounded-max*
    *anonymous-type-counter*
    *derived-type-parents*
    *generic-formal-type-names*
    *tagged-type-parents*
    *type-interfaces*
    *interface-types*
    *constrained-record-types*
    *type-default-values*
    *type-representations*
    *modular-types*
    *limited-types*
    *type-qualified-names*
    *record-type-envs*
    *record-specialized-from*
    *tag-registry*
    *ada-tag-error*
    *string-lower-bounds*
    *string-upper-bounds*
    *translation-error*
    *picture-error*
    *layout-error*
    *data-error*
    *strings-length-error*
    *strings-index-error*
    *strings-pattern-error*
    *encoding-error*
    *text-files*
    *current-output-file*
    *current-error-file*
    *current-input-file*
    *standard-input-buffer*
    *standard-input-offset*
    *standard-input-pending-newline*
    *statement-call*
    *user-operator-defined?*
    *identity-mapping-templates*
    *type-default-component-values*
    *component-default-override*
    *dotted-name-cache*
    *derived-procedures*
    *primitive-procedures*
    *package-frames*
    *package-aliases*
    *separate-units*
    *generic-package-templates*
    *package-instance-origins*
    subprogram-instance-origin
    record-subprogram-origin!
    reset-subprogram-origins!
    reset-runtime-registries!
    *generic-subprogram-formals*
    *generic-subprogram-templates*
    *task-waits*
    *task-pending-calls*
    *task-exception-handlers*
    *active-generic-type-bindings*
    *completed-masters*
    *rendezvous-tasks*
    *pending-abort-tasks*
    *pending-completion-tasks*
    *select-force-delay-tasks*
    *select-entry-call-context*
    *activating-tasks*
    *open-text-output-files*
    *invoke-mapping-function*
    *aggregate-base-dims*
    *task-type-priorities*
    *protected-ceilings*
    *fortran-array-types*
    *array-subtype-descriptors*
    *static-predicates*
    *private-subtype-copies*
    *type-base-descriptors*
    *implicit-dereference-discriminants*
    *access-type-levels*
    *aggregate-choice-cache*
    *object-address-counter*
    *object-addresses*
    *expected-apply-type*
    *expected-indexed-element-type*
    *assignment-rhs-expr*
    *assignment-target-location*
    *deferred-constrained-types*
    *static-predicate-policy*
    *dynamic-predicate-policy*
    *assert-check-policy*
    *suppress-predicate-checks*
    *share-next-aggregate-cache*
    *exception-decl-cache*
    object-address-value
    reset-object-identity!
    state-set-return-type! state-set-trace-p! state-set-call-stack! state-set-current-exception! state-set-current-stmt! state-set-predefined-exceptions! state-set-argument-error! state-set-private-scope! state-set-hidden-procedures! state-set-main-program-name! state-set-simulated-clock! state-set-task-bodies! state-set-activated-tasks! state-set-controlled-objects! state-set-controlled-allocations! state-set-deferred-task-activations! state-set-task-completing! state-set-task-owner-frames! state-set-access-type-owners! state-set-current-task-entry! state-set-suspended-tasks! state-set-protected-bodies! state-set-random-reset-count! state-set-complex-type-registry! state-set-current-task! state-set-task-return! state-set-builtin-bounded-max! state-set-anonymous-type-counter! state-set-derived-type-parents! state-set-generic-formal-type-names! state-set-tagged-type-parents! state-set-type-interfaces! state-set-interface-types! state-set-constrained-record-types! state-set-type-default-values! state-set-type-representations! state-set-modular-types! state-set-limited-types! state-set-type-qualified-names! state-set-record-type-envs! state-set-record-specialized-from! state-set-tag-registry! state-set-ada-tag-error! state-set-string-lower-bounds! state-set-string-upper-bounds! state-set-translation-error! state-set-picture-error! state-set-layout-error! state-set-data-error! state-set-strings-length-error! state-set-strings-index-error! state-set-strings-pattern-error! state-set-encoding-error! state-set-text-files! state-set-current-output-file! state-set-current-error-file! state-set-current-input-file! state-set-standard-input-buffer! state-set-standard-input-offset! state-set-standard-input-pending-newline! state-set-statement-call! state-set-user-operator-defined-p! state-set-identity-mapping-templates! state-set-type-default-component-values! state-set-component-default-override! state-set-dotted-name-cache! state-set-derived-procedures! state-set-primitive-procedures! state-set-package-frames! state-set-package-aliases! state-set-separate-units! state-set-generic-package-templates! state-set-package-instance-origins! state-set-generic-subprogram-formals! state-set-generic-subprogram-templates! state-set-task-waits! state-set-task-pending-calls! state-set-task-exception-handlers! state-set-active-generic-type-bindings! state-set-completed-masters! state-set-rendezvous-tasks! state-set-pending-abort-tasks! state-set-pending-completion-tasks! state-set-select-force-delay-tasks! state-set-select-entry-call-context! state-set-activating-tasks! state-set-open-text-output-files! state-set-invoke-mapping-function! state-set-aggregate-base-dims! state-set-task-type-priorities! state-set-protected-ceilings! state-set-fortran-array-types! state-set-array-subtype-descriptors! state-set-static-predicates! state-set-private-subtype-copies! state-set-type-base-descriptors! state-set-implicit-dereference-discriminants! state-set-access-type-levels! state-set-aggregate-choice-cache! state-set-object-address-counter! state-set-object-addresses! state-set-expected-apply-type! state-set-expected-indexed-element-type! state-set-assignment-rhs-expr! state-set-assignment-target-location! state-set-deferred-constrained-types! state-set-static-predicate-policy! state-set-dynamic-predicate-policy! state-set-assert-check-policy! state-set-suppress-predicate-checks! state-set-share-next-aggregate-cache! state-set-exception-decl-cache!)
  (import
          (scheme base)
          (srfi 69)
          )
  (begin
    (define *return-type* #f)
    (define *trace?* #f)
    (define *call-stack* '())
    (define *current-exception* #f)
    (define *current-stmt* #f)
    (define *predefined-exceptions* '())
    (define *argument-error* #f)
    (define *private-scope* #f)
    (define *hidden-procedures* '())
    (define *main-program-name* #f)
    (define *simulated-clock* #f)
    (define *task-bodies* '())
    (define *activated-tasks* (make-hash-table eq?))
    (define *controlled-objects* '())
    (define *controlled-allocations* '())
    (define *deferred-task-activations* (make-hash-table eq?))
    (define *task-completing* (make-hash-table eq?))
    (define *task-owner-frames* (make-hash-table eq?))
    (define *access-type-owners* '())
    (define *current-task-entry* #f)
    (define *suspended-tasks* '())
    (define *protected-bodies* '())
    (define *random-reset-count* 0)
    (define *complex-type-registry* '())
    (define *current-task* #f)
    (define *task-return* #f)
    (define *builtin-bounded-max* '())
    (define *anonymous-type-counter* 0)
    (define *derived-type-parents* '())
    (define *generic-formal-type-names* '())
    (define *tagged-type-parents* '())
    (define *type-interfaces* '())
    (define *interface-types* '())
    (define *constrained-record-types* '())
    (define *type-default-values* '())
    (define *type-representations* '())
    (define *modular-types* '())
    (define *limited-types* '())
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
    (define *text-files* '())
    (define *current-output-file* #f)
    (define *current-error-file* #f)
    (define *current-input-file* #f)
    (define *standard-input-buffer* "")
    (define *standard-input-offset* 0)
    (define *standard-input-pending-newline* #f)
    (define *statement-call* #f)
    (define *user-operator-defined?* #f)
    (define *identity-mapping-templates* '())
    (define *type-default-component-values* '())
    (define *component-default-override* #f)
    (define *dotted-name-cache* (make-hash-table eq? hash-by-identity))
    (define *derived-procedures* '())
    (define *primitive-procedures* '())
    (define *package-frames* '())
    (define *package-aliases* '())
    (define *separate-units* '())
    (define *generic-package-templates* '())
    (define *package-instance-origins* '())
    (define *subprogram-instance-origins* '())
    (define *generic-subprogram-formals* '())
    (define *generic-subprogram-templates* '())
    (define *task-waits* (make-hash-table eq?))
    (define *task-pending-calls* (make-hash-table eq?))
    (define *task-exception-handlers* (make-hash-table eq?))
    (define *active-generic-type-bindings* '())
    (define *completed-masters* (make-hash-table eq?))
    (define *rendezvous-tasks* (make-hash-table eq?))
    (define *pending-abort-tasks* (make-hash-table eq?))
    (define *pending-completion-tasks* (make-hash-table eq?))
    (define *select-force-delay-tasks* (make-hash-table eq?))
    (define *select-entry-call-context* #f)
    (define *activating-tasks* (make-hash-table eq?))
    (define *open-text-output-files* '())
    (define *invoke-mapping-function* #f)
    (define *aggregate-base-dims* '())
    (define *task-type-priorities* '())
    (define *protected-ceilings* '())
    (define *fortran-array-types* '())
    (define *array-subtype-descriptors* '())
    (define *static-predicates* '())
    (define *private-subtype-copies* '())
    (define *type-base-descriptors* '())
    (define *implicit-dereference-discriminants* '())
    (define *access-type-levels* '())
    (define *aggregate-choice-cache* #f)
    (define *object-address-counter* 0)
    (define *object-addresses* (make-hash-table eq? hash-by-identity))
    (define *expected-apply-type* #f)
    (define *expected-indexed-element-type* #f)
    (define *assignment-rhs-expr* #f)
    (define *assignment-target-location* #f)
    (define *deferred-constrained-types* '())
    (define *static-predicate-policy* 'ignore)
    (define *dynamic-predicate-policy* 'ignore)
    (define *assert-check-policy* 'ignore)
    (define *suppress-predicate-checks* #f)
    (define *share-next-aggregate-cache* #f)
    (define *exception-decl-cache* (make-hash-table eq? hash-by-identity))

    (define (object-address-value location)
      (if (not location)
          0
          (let ((existing
                 (hash-table-ref/default *object-addresses* location #f)))
            (or existing
                (let ((address (+ *object-address-counter* 1)))
                  (set! *object-address-counter* address)
                  (hash-table-set! *object-addresses* location address)
                  address)))))

    (define (subprogram-instance-origin name)
      (let ((entry (and (symbol? name)
                        (assq name *subprogram-instance-origins*))))
        (and entry (cdr entry))))

    (define (record-subprogram-origin! name origin)
      (when (and (symbol? name) (symbol? origin))
        (set! *subprogram-instance-origins*
              (cons (cons name origin) *subprogram-instance-origins*))))

    (define (reset-subprogram-origins!)
      (set! *subprogram-instance-origins* '()))

    (define (reset-runtime-registries!)
      ;; Registries and caches that hold objects from one interpreted program.
      (set! *primitive-procedures* '())
      (set! *derived-procedures* '())
      (set! *identity-mapping-templates* '())
      (set! *current-task* #f)
      (set! *task-return* #f)
      (set! *current-task-entry* #f)
      (set! *generic-subprogram-templates* '())
      (set! *task-exception-handlers* (make-hash-table eq?))
      (set! *active-generic-type-bindings* '())
      (set! *completed-masters* (make-hash-table eq?))
      (set! *rendezvous-tasks* (make-hash-table eq?))
      (set! *pending-abort-tasks* (make-hash-table eq?))
      (set! *pending-completion-tasks* (make-hash-table eq?))
      (set! *select-force-delay-tasks* (make-hash-table eq?))
      (set! *select-entry-call-context* #f)
      (set! *activating-tasks* (make-hash-table eq?))
      (set! *open-text-output-files* '())
      (set! *task-bodies* '())
      (set! *activated-tasks* (make-hash-table eq?))
      (set! *suspended-tasks* '())
      (set! *task-waits* (make-hash-table eq?))
      (set! *task-pending-calls* (make-hash-table eq?))
      (set! *task-owner-frames* (make-hash-table eq?))
      (set! *task-completing* (make-hash-table eq?))
      (set! *deferred-task-activations* (make-hash-table eq?))
      (set! *protected-bodies* '())
      (set! *exception-decl-cache* (make-hash-table eq? hash-by-identity))
      (set! *simulated-clock* #f))

    (define (reset-object-identity!)
      (set! *object-address-counter* 0)
      (set! *object-addresses* (make-hash-table eq? hash-by-identity)))

    ;; Owner-module setters keep imported state bindings immutable for R7RS.
    (define (state-set-return-type! value) (set! *return-type* value))
    (define (state-set-trace-p! value) (set! *trace?* value))
    (define (state-set-call-stack! value) (set! *call-stack* value))
    (define (state-set-current-exception! value) (set! *current-exception* value))
    (define (state-set-current-stmt! value) (set! *current-stmt* value))
    (define (state-set-predefined-exceptions! value) (set! *predefined-exceptions* value))
    (define (state-set-argument-error! value) (set! *argument-error* value))
    (define (state-set-private-scope! value) (set! *private-scope* value))
    (define (state-set-hidden-procedures! value) (set! *hidden-procedures* value))
    (define (state-set-main-program-name! value) (set! *main-program-name* value))
    (define (state-set-simulated-clock! value) (set! *simulated-clock* value))
    (define (state-set-task-bodies! value) (set! *task-bodies* value))
    (define (state-set-activated-tasks! value) (set! *activated-tasks* value))
    (define (state-set-controlled-objects! value) (set! *controlled-objects* value))
    (define (state-set-controlled-allocations! value) (set! *controlled-allocations* value))
    (define (state-set-deferred-task-activations! value) (set! *deferred-task-activations* value))
    (define (state-set-task-completing! value) (set! *task-completing* value))
    (define (state-set-task-owner-frames! value) (set! *task-owner-frames* value))
    (define (state-set-access-type-owners! value) (set! *access-type-owners* value))
    (define (state-set-current-task-entry! value) (set! *current-task-entry* value))
    (define (state-set-suspended-tasks! value) (set! *suspended-tasks* value))
    (define (state-set-protected-bodies! value) (set! *protected-bodies* value))
    (define (state-set-random-reset-count! value) (set! *random-reset-count* value))
    (define (state-set-complex-type-registry! value) (set! *complex-type-registry* value))
    (define (state-set-current-task! value) (set! *current-task* value))
    (define (state-set-task-return! value) (set! *task-return* value))
    (define (state-set-builtin-bounded-max! value) (set! *builtin-bounded-max* value))
    (define (state-set-anonymous-type-counter! value) (set! *anonymous-type-counter* value))
    (define (state-set-derived-type-parents! value) (set! *derived-type-parents* value))
    (define (state-set-generic-formal-type-names! value) (set! *generic-formal-type-names* value))
    (define (state-set-tagged-type-parents! value) (set! *tagged-type-parents* value))
    (define (state-set-type-interfaces! value) (set! *type-interfaces* value))
    (define (state-set-interface-types! value) (set! *interface-types* value))
    (define (state-set-constrained-record-types! value) (set! *constrained-record-types* value))
    (define (state-set-type-default-values! value) (set! *type-default-values* value))
    (define (state-set-type-representations! value) (set! *type-representations* value))
    (define (state-set-modular-types! value) (set! *modular-types* value))
    (define (state-set-limited-types! value) (set! *limited-types* value))
    (define (state-set-type-qualified-names! value) (set! *type-qualified-names* value))
    (define (state-set-record-type-envs! value) (set! *record-type-envs* value))
    (define (state-set-record-specialized-from! value) (set! *record-specialized-from* value))
    (define (state-set-tag-registry! value) (set! *tag-registry* value))
    (define (state-set-ada-tag-error! value) (set! *ada-tag-error* value))
    (define (state-set-string-lower-bounds! value) (set! *string-lower-bounds* value))
    (define (state-set-string-upper-bounds! value) (set! *string-upper-bounds* value))
    (define (state-set-translation-error! value) (set! *translation-error* value))
    (define (state-set-picture-error! value) (set! *picture-error* value))
    (define (state-set-layout-error! value) (set! *layout-error* value))
    (define (state-set-data-error! value) (set! *data-error* value))
    (define (state-set-strings-length-error! value) (set! *strings-length-error* value))
    (define (state-set-strings-index-error! value) (set! *strings-index-error* value))
    (define (state-set-strings-pattern-error! value) (set! *strings-pattern-error* value))
    (define (state-set-encoding-error! value) (set! *encoding-error* value))
    (define (state-set-text-files! value) (set! *text-files* value))
    (define (state-set-current-output-file! value) (set! *current-output-file* value))
    (define (state-set-current-error-file! value) (set! *current-error-file* value))
    (define (state-set-current-input-file! value) (set! *current-input-file* value))
    (define (state-set-standard-input-buffer! value) (set! *standard-input-buffer* value))
    (define (state-set-standard-input-offset! value) (set! *standard-input-offset* value))
    (define (state-set-standard-input-pending-newline! value) (set! *standard-input-pending-newline* value))
    (define (state-set-statement-call! value) (set! *statement-call* value))
    (define (state-set-user-operator-defined-p! value) (set! *user-operator-defined?* value))
    (define (state-set-identity-mapping-templates! value) (set! *identity-mapping-templates* value))
    (define (state-set-type-default-component-values! value) (set! *type-default-component-values* value))
    (define (state-set-component-default-override! value) (set! *component-default-override* value))
    (define (state-set-dotted-name-cache! value) (set! *dotted-name-cache* value))
    (define (state-set-derived-procedures! value) (set! *derived-procedures* value))
    (define (state-set-primitive-procedures! value) (set! *primitive-procedures* value))
    (define (state-set-package-frames! value) (set! *package-frames* value))
    (define (state-set-package-aliases! value) (set! *package-aliases* value))
    (define (state-set-separate-units! value) (set! *separate-units* value))
    (define (state-set-generic-package-templates! value) (set! *generic-package-templates* value))
    (define (state-set-package-instance-origins! value) (set! *package-instance-origins* value))
    (define (state-set-generic-subprogram-formals! value) (set! *generic-subprogram-formals* value))
    (define (state-set-generic-subprogram-templates! value) (set! *generic-subprogram-templates* value))
    (define (state-set-task-waits! value) (set! *task-waits* value))
    (define (state-set-task-pending-calls! value) (set! *task-pending-calls* value))
    (define (state-set-task-exception-handlers! value) (set! *task-exception-handlers* value))
    (define (state-set-active-generic-type-bindings! value) (set! *active-generic-type-bindings* value))
    (define (state-set-completed-masters! value) (set! *completed-masters* value))
    (define (state-set-rendezvous-tasks! value) (set! *rendezvous-tasks* value))
    (define (state-set-pending-abort-tasks! value) (set! *pending-abort-tasks* value))
    (define (state-set-pending-completion-tasks! value) (set! *pending-completion-tasks* value))
    (define (state-set-select-force-delay-tasks! value) (set! *select-force-delay-tasks* value))
    (define (state-set-select-entry-call-context! value) (set! *select-entry-call-context* value))
    (define (state-set-activating-tasks! value) (set! *activating-tasks* value))
    (define (state-set-open-text-output-files! value) (set! *open-text-output-files* value))
    (define (state-set-invoke-mapping-function! value) (set! *invoke-mapping-function* value))
    (define (state-set-aggregate-base-dims! value) (set! *aggregate-base-dims* value))
    (define (state-set-task-type-priorities! value) (set! *task-type-priorities* value))
    (define (state-set-protected-ceilings! value) (set! *protected-ceilings* value))
    (define (state-set-fortran-array-types! value) (set! *fortran-array-types* value))
    (define (state-set-array-subtype-descriptors! value) (set! *array-subtype-descriptors* value))
    (define (state-set-static-predicates! value) (set! *static-predicates* value))
    (define (state-set-private-subtype-copies! value) (set! *private-subtype-copies* value))
    (define (state-set-type-base-descriptors! value) (set! *type-base-descriptors* value))
    (define (state-set-implicit-dereference-discriminants! value) (set! *implicit-dereference-discriminants* value))
    (define (state-set-access-type-levels! value) (set! *access-type-levels* value))
    (define (state-set-aggregate-choice-cache! value) (set! *aggregate-choice-cache* value))
    (define (state-set-object-address-counter! value) (set! *object-address-counter* value))
    (define (state-set-object-addresses! value) (set! *object-addresses* value))
    (define (state-set-expected-apply-type! value) (set! *expected-apply-type* value))
    (define (state-set-expected-indexed-element-type! value) (set! *expected-indexed-element-type* value))
    (define (state-set-assignment-rhs-expr! value) (set! *assignment-rhs-expr* value))
    (define (state-set-assignment-target-location! value) (set! *assignment-target-location* value))
    (define (state-set-deferred-constrained-types! value) (set! *deferred-constrained-types* value))
    (define (state-set-static-predicate-policy! value) (set! *static-predicate-policy* value))
    (define (state-set-dynamic-predicate-policy! value) (set! *dynamic-predicate-policy* value))
    (define (state-set-assert-check-policy! value) (set! *assert-check-policy* value))
    (define (state-set-suppress-predicate-checks! value) (set! *suppress-predicate-checks* value))
    (define (state-set-share-next-aggregate-cache! value) (set! *share-next-aggregate-cache* value))
    (define (state-set-exception-decl-cache! value) (set! *exception-decl-cache* value))
)
)
