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
    *task-bodies*
    *activated-tasks*
    *controlled-objects*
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
    *generic-subprogram-formals*
    *task-waits*
    *task-pending-calls*
    *invoke-mapping-function*)
  (import (scheme base)
          (srfi 69))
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
    (define *task-bodies* '())
    (define *activated-tasks* '())
    (define *controlled-objects* '())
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
    (define *generic-subprogram-formals* '())
    (define *task-waits* '())
    (define *task-pending-calls* '())
    (define *invoke-mapping-function* #f)
))
