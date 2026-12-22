;;; Parser: declarations facade.
(define-library (tr7-ada parser-declarations)
  (export paren-has-colon?
          parse-subprogram
          parse-task-unit
          parse-generic-object-declaration
          parse-declarations
          parse-package-unit
          parse-generic-formal-package
          parse-generic-formal-subprogram
          parse-parameter-list
          parse-type-declaration)
  (import
          (scheme base)
          (only (tr7-ada parser-declaration-core) paren-has-colon? parse-declarations parse-package-unit parse-subprogram)
          (only (tr7-ada parser-declaration-generics) parse-generic-formal-package parse-generic-formal-subprogram parse-generic-object-declaration parse-parameter-list)
          (only (tr7-ada parser-declaration-types) parse-type-declaration)
          (only (tr7-ada parser-declaration-tasking) parse-task-unit)
          (only (tr7-ada parser-statements) set-parser-statements-hooks!)
          )
  (begin
    (set-parser-statements-hooks! paren-has-colon? parse-declarations parse-parameter-list)
))
