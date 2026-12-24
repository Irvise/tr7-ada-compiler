;;; Scope resolution pass facade over the scope core and walkers.
(define-library (tr7-ada checks-scope)
  (export run-scope-pass!
          static-check-use)
  (import
          (scheme base)
          (scheme char)
          (srfi 69)
          (only (tr7-ada util) cadddr caddr)
          (only (tr7-ada checks-core) collect-unit-object-names collect-unit-type-names set-access-type-names! set-known-object-names! set-known-type-names!)
          (only (tr7-ada checks-scope-core) *predefined-type-names* *predefined-value-names* call-with-private-view collect-decl-list-names collect-decl-type-categories collect-package-body-exports collect-package-derived-parents collect-package-exports collect-package-spec-uses collect-protected-exports collect-unit-access-type-names collect-unit-package-names decl-direct-value-names make-scope scope-add-exports scope-add-package scope-add-package-alias scope-add-type-categories scope-add-values scope-apply-contexts scope-apply-decl-uses scope-import-package scope-lookup-package scope-package-body-exports-transitive set-known-package-names! set-package-body-exports! set-package-derived-parents! set-package-exports! set-package-spec-contexts! set-package-spec-uses! set-private-type-names! set-protected-exports! set-qualified-type-categories! set-unit-contexts! set-unit-decl-exports! static-check-use unit-contexts-entry unit-decl-exports-entry package-spec-uses-entry package-spec-contexts-entry)
          (only (tr7-ada checks-scope-walkers) call-with-current-package call-with-task-scope generic-body-formals-entry initialize-task-maps! set-generic-body-formals! collect-package-spec-contexts find-package-exports-by-name scope-add-ancestor-packages scope-add-decl-packages scope-add-generic-formal-packages scope-package-body-contexts walk-scope-decl walk-scope-decls walk-scope-mode walk-scope-stmts)
          )
  (begin

(define (scope-unit-contexts unit)
  (case (car unit)
    ((program subprogram-unit) (if (>= (length unit) 2) (cadr unit) '()))
    ((package-spec)
     (if (>= (length unit) 4) (cadddr unit) '()))
    ((package-body)
     (if (>= (length unit) 5) (list-ref unit 4) '()))
    ((package-instantiation)
     (if (>= (length unit) 5) (list-ref unit 4) '()))
    ((package-rename)
     (if (>= (length unit) 4) (cadddr unit) '()))
    (else '())))

(define (top-unit-name unit)
  (case (car unit)
    ((program subprogram-unit)
     (let ((decl (caddr unit)))
       (if (and (pair? decl) (>= (length decl) 2)
                (symbol? (cadr decl)))
           (cadr decl)
           #f)))
    ((package-spec package-body package-instantiation package-rename)
     (if (and (>= (length unit) 2) (symbol? (cadr unit)))
         (cadr unit)
         #f))
    (else #f)))

(define (top-unit-decl-exports unit)
  (case (car unit)
    ((program subprogram-unit)
     (let* ((decl (caddr unit))
            (decls (if (and (pair? decl) (>= (length decl) 6))
                       (list-ref decl 5)
                       '())))
       (collect-decl-list-names decls)))
    ((package-spec package-body)
     (if (and (>= (length unit) 3) (list? (caddr unit)))
         (collect-decl-list-names (caddr unit))
         (cons '() '())))
    (else (cons '() '()))))

(define (collect-generic-subprogram-formals units)
  (let ((acc '()))
    (define (walk tree)
      (when (pair? tree)
        (when (and (symbol? (car tree))
                   (eq? (car tree) 'generic-declaration)
                   (>= (length tree) 3))
          (let* ((formals (cadr tree))
                 (inner (caddr tree)))
            (when (and (pair? inner)
                       (memq (car inner)
                             '(subprogram subprogram-forward subprogram-rename
                               package-spec))
                       (symbol? (cadr inner)))
              (let ((entry (assq (cadr inner) acc)))
                (if entry
                    (set-cdr! entry formals)
                    (set! acc (cons (cons (cadr inner) formals) acc)))))))
        (when (list? tree)
          (for-each walk tree))))
    (for-each walk units)
    acc))

(define (collect-unit-metadata units)
  (let loop ((us units) (contexts '()) (decl-exports '()))
    (if (null? us)
        (begin
          (set-unit-contexts! contexts)
          (set-unit-decl-exports! decl-exports))
        (let ((unit (car us)))
          (if (eq? (car unit) 'separate-unit)
              (loop (cdr us) contexts decl-exports)
              (let ((name (top-unit-name unit)))
                (if name
                    (loop (cdr us)
                          (cons (cons name (scope-unit-contexts unit)) contexts)
                          (cons (cons name (top-unit-decl-exports unit))
                                decl-exports))
                    (loop (cdr us) contexts decl-exports))))))))

(define (walk-scope-unit unit root)
  (let* ((contexts (scope-unit-contexts unit))
         (scope (scope-apply-contexts root contexts)))
    (case (car unit)
      ((program subprogram-unit)
       (let* ((decl (caddr unit))
              (scope (scope-add-values
                      scope (decl-direct-value-names decl)))
              (generic-entry
               (and (pair? decl)
                    (symbol? (cadr decl))
                    (generic-body-formals-entry (cadr decl))))
              (scope (if generic-entry
                         (scope-add-exports
                          scope
                          (collect-decl-list-names (cdr generic-entry)))
                         scope))
              (scope (if generic-entry
                         (scope-add-generic-formal-packages
                          scope (cdr generic-entry))
                         scope))
              (scope (if generic-entry
                         (scope-apply-decl-uses scope
                                                (cdr generic-entry))
                         scope)))
         (walk-scope-decl decl scope)))
      ((package-spec)
       (let* ((decls (caddr unit))
              (name (cadr unit))
              (scope (if (symbol? name)
                         (scope-add-values scope (list name))
                         scope))
              (scope (scope-add-ancestor-packages scope name))
              (scope (scope-add-decl-packages
                      scope (list (list 'package-spec name decls '())))))
         (call-with-current-package
          name
          (lambda ()
            (call-with-task-scope
             name (lambda () (walk-scope-decls decls scope)))))))
      ((package-instantiation)
       (let* ((name (cadr unit))
              (target (caddr unit))
              (actuals (cadddr unit))
              (exports (or (scope-lookup-package scope target)
                           (find-package-exports-by-name target)
                           (cons '() '())))
              (scope (if (symbol? name)
                         (scope-add-package scope name exports)
                         scope))
              (scope (if (symbol? name)
                         (scope-add-values scope (list name))
                         scope)))
         (walk-scope-mode actuals scope #t)))
      ((package-rename)
       (let* ((name (cadr unit))
              (target (caddr unit))
              (exports (or (scope-lookup-package scope target)
                           (find-package-exports-by-name target)
                           (cons '() '())))
              (scope (if (symbol? name)
                         (scope-add-package-alias scope name target exports)
                         scope)))
         (if (symbol? name)
             (scope-add-values scope (list name))
             scope)))
      ((package-body)
       (let* ((name (cadr unit))
              (decls (caddr unit))
              (stmts (cadddr unit))
              (contexts (if (>= (length unit) 5)
                            (list-ref unit 4) '()))
              (generic-entry (and (symbol? name)
                                  (generic-body-formals-entry name)))
              (scope (if generic-entry
                         (scope-add-exports
                          scope
                          (collect-decl-list-names (cdr generic-entry)))
                         scope))
              (scope (if generic-entry
                         (scope-add-generic-formal-packages
                          scope (cdr generic-entry))
                         scope))
              (scope (if generic-entry
                         (scope-apply-decl-uses scope
                                                (cdr generic-entry))
                         scope))
              (scope (scope-package-body-contexts scope name contexts))
              (scope (if (symbol? name)
                         (scope-add-values scope (list name))
                         scope))
              (spec (scope-package-body-exports-transitive scope name))
              (scope (if spec
                         (scope-add-exports scope spec)
                         scope))
              (spec-uses (and (symbol? name)
                              (package-spec-uses-entry name)))
              (scope (if spec-uses
                         (let loop ((us (cdr spec-uses)))
                           (if (null? us)
                               scope
                               (begin
                                 (set! scope
                                       (scope-import-package scope (car us)))
                                 (loop (cdr us)))))
                         scope)))
         (call-with-current-package
          name
          (lambda ()
            (call-with-private-view
             name
             (lambda ()
               (call-with-task-scope
                name
                (lambda ()
                  (walk-scope-stmts stmts
                                    (walk-scope-decls decls scope))))))))))
      ((separate-unit)
       (let* ((parent (cadr unit))
              (ctx-entry (and (symbol? parent)
                              (unit-contexts-entry parent)))
              (spec-entry (and (symbol? parent)
                               (package-spec-contexts-entry parent)))
              ;; A package body's contexts shadow the spec entry in
              ;; *unit-contexts*; a separate unit needs both.
              (parent-contexts (append (if spec-entry (cdr spec-entry) '())
                                       (if ctx-entry (cdr ctx-entry) '())))
              (scope (scope-apply-contexts root parent-contexts))
              (decl-entry (and (symbol? parent)
                               (unit-decl-exports-entry parent)))
              (scope (if decl-entry
                         (scope-add-exports scope (cdr decl-entry))
                         scope))
              (scope (if (symbol? parent)
                         (scope-add-values scope (list parent))
                         scope))
              (scope (if (symbol? parent)
                         (scope-import-package scope parent)
                         scope)))
         (call-with-current-package
          parent
          (lambda ()
            (call-with-private-view
             parent
             (lambda () (walk-scope-unit (caddr unit) scope)))))))
      (else #t))))

(define (run-scope-pass! units)
  (initialize-task-maps! units)
  (set-known-object-names! (collect-unit-object-names units))
  (set-known-type-names! (collect-unit-type-names units))
  (set-known-package-names! (collect-unit-package-names units))
  (set-access-type-names! (collect-unit-access-type-names units))
  (let ((exports
         (let loop ((ts units) (acc '()))
           (if (null? ts)
               acc
               (loop (cdr ts)
                     (collect-package-exports (car ts) acc))))))
    ;; Add exports for top-level package instantiations/renames using their
    ;; target generic/package exports. The global table is updated as each
    ;; entry is added so chained instantiations/renames resolve in order.
    (for-each
     (lambda (unit)
       (case (car unit)
         ((package-instantiation package-rename)
          (let* ((name (cadr unit))
                 (target (caddr unit))
                 (target-exports (find-package-exports-by-name target)))
            (when (and (symbol? name) target-exports
                       (not (assq name exports)))
              (set! exports (cons (cons name target-exports) exports))
              (set-package-exports! exports))))
         (else #t)))
     units)
    (set-package-exports! exports))
  (set-package-body-exports!
        (let loop ((ts units) (acc '()))
          (if (null? ts)
              acc
              (loop (cdr ts)
                    (collect-package-body-exports (car ts) acc)))))
  (set-package-spec-uses!
        (let loop ((ts units) (acc '()))
          (if (null? ts)
              acc
              (loop (cdr ts)
                    (collect-package-spec-uses (car ts) acc)))))
  (set-package-spec-contexts!
        (let loop ((ts units) (acc '()))
          (if (null? ts)
              acc
              (loop (cdr ts)
                    (collect-package-spec-contexts (car ts) acc)))))
  (set-package-derived-parents!
        (let loop ((ts units) (acc '()))
          (if (null? ts)
              acc
              (loop (cdr ts)
                    (collect-package-derived-parents (car ts) acc)))))
  (set-unit-contexts! '())
  (set-unit-decl-exports! '())
  (set-private-type-names! (make-hash-table eq? hash))
  (set-qualified-type-categories! (make-hash-table eq? hash))
  (set-generic-body-formals!
        (collect-generic-subprogram-formals units))
  (collect-unit-metadata units)
  (set-protected-exports!
        (let loop ((ts units) (acc '()))
          (if (null? ts)
              acc
              (loop (cdr ts)
                    (collect-protected-exports (car ts) acc)))))
  (let ((root (make-scope *predefined-value-names*
                          *predefined-type-names*)))
    (for-each (lambda (unit) (walk-scope-unit unit root)) units)
    #t))

))
