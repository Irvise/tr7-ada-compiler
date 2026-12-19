;;; Parser: declarations facade.
(define-library (tr7-ada parser-declarations)
  (export paren-has-colon?
          parse-subprogram
          parse-generic-object-declaration
          parse-declarations
          parse-package-unit
          parse-generic-formal-package
          parse-generic-formal-subprogram
          parse-parameter-list
          parse-type-declaration)
  (import
          (scheme base)
          (only (tr7-ada parser-declaration-core) paren-has-colon? parse-declarations parse-package-unit parse-object-declaration parse-pragma-declaration parse-subprogram)
          (only (tr7-ada parser-declaration-generics) parse-generic-actual-part parse-generic-formal-package parse-generic-formal-subprogram parse-generic-object-declaration parse-parameter-list selected-name-follow-token)
          (only (tr7-ada parser-declaration-types) parse-aspect-specification parse-discriminant-list parse-field-declarations parse-interface-def parse-progenitors parse-record-fields parse-representation-clause parse-subtype-declaration parse-type-declaration parse-variant-part)
          (only (tr7-ada parser-declaration-tasking) parse-entry-declaration parse-protected-entry-body parse-protected-operation-list parse-protected-unit parse-task-items parse-task-unit)
          (only (tr7-ada parser-statements) set-parser-statements-hooks!)
          )
  (begin
    (set-parser-statements-hooks! paren-has-colon? parse-declarations parse-parameter-list)
))
