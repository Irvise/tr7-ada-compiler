;;; AST traversal walkers for declarations, statements, expressions and generic formals.
(define-library (tr7-ada checks-scope-walkers)
  (export generic-body-formals-entry
          initialize-task-maps!
          set-generic-body-formals!
          call-with-current-package
          collect-package-spec-contexts
          find-package-exports-by-name
          scope-add-ancestor-packages
          scope-add-decl-packages
          scope-add-generic-formal-packages
          scope-package-body-contexts
          walk-scope-decl
          walk-scope-decls
          walk-scope-mode
          walk-scope-stmts)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) cadddr caddr cddddr package-first-name package-parent-name replace-dotted-first-component)
          (only (tr7-ada checks-core) check-error dotted-symbol-suffix dotted-symbol? parameter-list-names)
          (only (tr7-ada checks-scope-core) *package-exports* *package-spec-contexts* *private-type-names* *qualified-type-categories* *protected-exports* call-with-private-view check-expression-category collect-decl-list-names collect-decl-list-public-names collect-decl-list-value-types collect-decl-type-categories derived-parent-package discriminant-names dotted-package-prefix expression-category list-drop list-head parameter-value-types scope-add-exports scope-add-package scope-add-package-alias scope-add-type-categories scope-add-value-types scope-add-values scope-apply-contexts scope-apply-decl-uses scope-has-type? scope-import-package scope-lookup-body-package scope-lookup-package scope-lookup-type-category scope-lookup-value-type scope-lookup-visible-package scope-package-body-exports-transitive scope-package-exports-transitive scope-push-value-frame scope-visible-name? type-def-category type-spec-category package-spec-contexts-entry package-spec-uses-entry)
          (srfi 69)
          )
  (begin

(define *current-package* #f)

(define (call-with-current-package pkg thunk)
  (let ((saved *current-package*)
        (result #f))
    (dynamic-wind
      (lambda () (set! *current-package* pkg))
      (lambda () (set! result (thunk)))
      (lambda () (set! *current-package* saved)))
    result))

(define (walk-scope tree scope)
  (walk-scope-mode tree scope #f))

(define (walk-scope-mode tree scope generic-actual?)
  (cond
    ((not (pair? tree)) #t)
    ((and (symbol? (car tree)) (eq? (car tree) 'choices))
     (for-each
      (lambda (choice)
        (unless (and (pair? choice)
                     (eq? (car choice) 'name)
                     (symbol? (cadr choice)))
          (walk-scope-mode choice scope generic-actual?)))
      (cadr tree))
     (walk-scope-mode (caddr tree) scope generic-actual?))
    ((and (symbol? (car tree))
          (eq? (car tree) 'quantified)
          (>= (length tree) 7))
     (let ((var (caddr tree))
           (domain (list-ref tree 5))
           (predicate (list-ref tree 6)))
       (walk-scope-mode domain scope generic-actual?)
       (walk-scope-mode predicate
                        (scope-add-values scope (list var))
                        generic-actual?)))
    ((and (symbol? (car tree))
          (eq? (car tree) 'name)
          (= (length tree) 2)
          (symbol? (cadr tree)))
     (let ((name (cadr tree)))
       (when (and (not (dotted-symbol? name))
                  (not (scope-visible-name? scope name)))
         (check-error
          (string-append "undeclared name '"
                         (symbol->string name) "'")))))
    ((and (symbol? (car tree))
          (eq? (car tree) 'select)
          (= (length tree) 3)
          (pair? (cadr tree))
          (eq? (car (cadr tree)) 'name)
          (= (length (cadr tree)) 2)
          (symbol? (cadr (cadr tree))))
     (let* ((base-name (cadr (cadr tree)))
            (member (caddr tree))
            (exports
             (and (scope-lookup-visible-package scope base-name)
                  (scope-package-exports-transitive scope base-name))))
       (walk-scope-mode (cadr tree) scope generic-actual?)
       (when (and exports (symbol? member))
         (let ((full (string->symbol
                      (string-append (symbol->string base-name) "."
                                     (symbol->string member)))))
           (when (and (not (memq member (car exports)))
                      (not (memq member (cdr exports)))
                      (not (memq member
                                 '(= /= < <= > >= + - * / ** & and or
                                   xor not abs mod rem)))
                      (not (assq full *package-exports*)))
             (check-error
              (string-append "undeclared member '"
                             (symbol->string member)
                             "' in package '"
                             (symbol->string base-name) "'")))))))
    ((and (symbol? (car tree))
          (memq (car tree) '(type-ref class-wide-ref base-type-ref)))
     (let ((name (if (>= (length tree) 2) (cadr tree) #f)))
       (cond
         ((and (symbol? name) (dotted-symbol? name)
               (not generic-actual?))
          (let* ((prefix (dotted-package-prefix name))
                 (exports (and prefix (scope-lookup-package scope prefix)))
                 (member (dotted-symbol-suffix name)))
            (when (and exports member)
              (when (and (not (memq member (cdr exports)))
                         (not (memq member (car exports)))
                         (not (assq name *package-exports*)))
                (check-error
                 (string-append "undeclared type/member '"
                                (symbol->string member)
                                "' in package '"
                                (symbol->string prefix) "'"))))))
         ((and (symbol? name) (not (dotted-symbol? name)))
          (if generic-actual?
              (when (not (scope-visible-name? scope name))
                (check-error
                 (string-append "undeclared name '"
                                (symbol->string name) "'")))
              (when (not (scope-has-type? scope name))
                (check-error
                 (string-append "undeclared type '"
                                (symbol->string name) "'"))))))
       (walk-scope-mode (cddr tree) scope generic-actual?)))
    ((and (symbol? (car tree))
          (memq (car tree) '(package-instantiation
                             subprogram-instantiation)))
     (let* ((head-len (if (eq? (car tree) 'package-instantiation) 3 4))
            (head (list-head tree head-len))
            (rest (list-drop tree head-len)))
       (for-each (lambda (x) (walk-scope-mode x scope #f)) head)
       (walk-scope-mode rest scope #t)))
    (else
     ;; ASTs may contain dotted pairs (for example aspect associations
     ;; like (pack . #t)); walk pairs and their tails instead of assuming a
     ;; proper list, which for-each requires.
     (let loop ((rest tree))
       (when (pair? rest)
         (walk-scope-mode (car rest) scope generic-actual?)
         (loop (cdr rest)))))))

(define (walk-param-decls params scope)
  (for-each
   (lambda (p)
     (when (and (pair? p) (>= (length p) 3))
       (walk-scope (list-ref p 2) scope)
       (when (and (>= (length p) 4) (list-ref p 3))
         (walk-scope (list-ref p 3) scope))))
   params))

(define (collect-package-spec-contexts tree acc)
  (cond
    ((not (pair? tree)) acc)
    ((and (symbol? (car tree))
          (eq? (car tree) 'package-spec)
          (>= (length tree) 4)
          (symbol? (cadr tree)))
     (let ((acc (cons (cons (cadr tree) (cadddr tree)) acc)))
       (collect-package-spec-contexts (cdr tree) acc)))
    ((symbol? (car tree))
     (collect-package-spec-contexts (cdr tree) acc))
    (else
     (collect-package-spec-contexts (car tree)
                                    (collect-package-spec-contexts (cdr tree) acc)))))

(define (scope-add-decl-packages scope decls)
  (let loop ((ds decls) (scope scope))
    (if (null? ds)
        scope
        (let ((d (car ds)))
          (cond
            ((not (pair? d)) (loop (cdr ds) scope))
            ((eq? (car d) 'private-part)
             (loop (cdr ds) (scope-add-decl-packages scope (cadr d))))
            ((and (eq? (car d) 'package-spec)
                  (>= (length d) 3)
                  (symbol? (cadr d))
                  (list? (caddr d)))
             (loop (cdr ds)
                   (scope-add-package
                    scope (cadr d)
                    (collect-decl-list-public-names (caddr d))
                    (collect-decl-list-names (caddr d)))))
            ((eq? (car d) 'generic-declaration)
             (let ((formals (if (>= (length d) 2) (cadr d) '()))
                   (unit (if (>= (length d) 3) (caddr d) #f)))
               (if (and (pair? unit)
                        (eq? (car unit) 'package-spec)
                        (>= (length unit) 3)
                        (symbol? (cadr unit))
                        (list? (caddr unit)))
                   (let* ((form-exp (collect-decl-list-names formals))
                          (spec-public (collect-decl-list-public-names (caddr unit)))
                          (spec-full (collect-decl-list-names (caddr unit)))
                          (exports
                           (cons (append (car form-exp) (car spec-public))
                                 (append (cdr form-exp) (cdr spec-public))))
                          (full-exports
                           (cons (append (car form-exp) (car spec-full))
                                 (append (cdr form-exp) (cdr spec-full)))))
                     (loop (cdr ds)
                           (scope-add-package scope (cadr unit)
                                              exports full-exports)))
                   (loop (cdr ds) scope))))
            ((and (eq? (car d) 'package-rename)
                  (>= (length d) 3)
                  (symbol? (cadr d)))
             (let ((exports (scope-lookup-package scope (caddr d))))
               (loop (cdr ds)
                     (if (symbol? (cadr d))
                         (scope-add-package-alias scope (cadr d) (caddr d)
                                                  (or exports (cons '() '())))
                         scope))))
            ((and (eq? (car d) 'package-instantiation)
                  (>= (length d) 3)
                  (symbol? (cadr d)))
             (let ((exports (scope-lookup-package scope (caddr d))))
               (loop (cdr ds)
                     (if exports
                         (scope-add-package scope (cadr d) exports)
                         scope))))
            (else (loop (cdr ds) scope)))))))

(define (scope-add-derived-parent-packages scope decls)
  (let loop ((ds decls) (scope scope))
    (if (null? ds)
        scope
        (let ((pkg (derived-parent-package (car ds))))
          (if pkg
              (loop (cdr ds) (scope-import-package scope pkg))
              (loop (cdr ds) scope))))))

(define (scope-add-ancestor-packages scope name)
  (let loop ((parent (and (symbol? name) (package-parent-name name)))
             (scope scope))
    (if (and parent (symbol? parent))
        (let ((exports (scope-lookup-package scope parent)))
          (loop (package-parent-name parent)
                (if exports
                    (scope-add-exports scope exports)
                    scope)))
        scope)))

(define (scope-add-ancestor-body-packages scope name)
  (let loop ((parent (and (symbol? name) (package-parent-name name)))
             (scope scope))
    (if (and parent (symbol? parent))
        (let ((exports (scope-lookup-body-package scope parent)))
          (loop (package-parent-name parent)
                (if exports
                    (scope-add-exports scope exports)
                    scope)))
        scope)))

(define (scope-package-body-contexts scope name contexts)
  (let* ((spec-contexts
          (let ((entry (and (symbol? name)
                            (package-spec-contexts-entry name))))
            (and entry (cdr entry))))
         (scope (scope-apply-contexts scope spec-contexts))
         (scope (scope-apply-contexts scope contexts)))
    (scope-add-ancestor-body-packages scope name)))

(define (looks-like-record-field? x)
  (and (pair? x)
       (symbol? (car x))
       (pair? (cdr x))
       (pair? (cadr x))
       (memq (car (cadr x))
             '(type-ref subtype-ref range-type range-type-expr constrained-array
               array-spec scalar-ref class-wide-ref base-type-ref
               access-spec not-null-spec access-def
               derived-def record-extension-def))))

(define (collect-record-component-names tree acc)
  (cond
    ((not (pair? tree)) acc)
    ((looks-like-record-field? tree)
     (collect-record-component-names
      (cdr tree) (cons (car tree) acc)))
    (else
     (collect-record-component-names
      (car tree)
      (collect-record-component-names (cdr tree) acc)))))

(define *task-entry-map* '())

(define *task-discriminant-map* '())

(define (collect-task-discriminant-map decls)
  (let loop ((ds decls) (acc '()))
    (if (null? ds)
        acc
        (let ((decl (car ds)))
          (if (and (pair? decl)
                   (memq (car decl) '(task-type-decl task-decl))
                   (symbol? (cadr decl)))
              (let* ((tag (car decl))
                     (discs (if (eq? tag 'task-type-decl)
                                (and (>= (length decl) 5) (list-ref decl 4))
                                (and (>= (length decl) 4) (list-ref decl 3)))))
                (loop (cdr ds)
                      (cons (cons (cadr decl) (discriminant-names discs))
                            acc)))
              (loop (cdr ds) acc))))))

(define *generic-body-formals* '())

(define (set-generic-body-formals! v) (set! *generic-body-formals* v))

(define (generic-body-formals-entry name) (assq name *generic-body-formals*))

(define (task-decl-entry-names decl)
  (let ((entries (and (>= (length decl) 3) (caddr decl))))
    (let loop ((es (if (list? entries) entries '())) (acc '()))
      (cond
        ((null? es) acc)
        ((and (pair? (car es))
              (eq? (car (car es)) 'entry-decl)
              (>= (length (car es)) 2)
              (symbol? (cadr (car es))))
         (loop (cdr es) (cons (cadr (car es)) acc)))
        (else (loop (cdr es) acc))))))

(define (collect-task-entry-map decls)
  (let loop ((ds decls) (acc '()))
    (if (null? ds)
        acc
        (loop (cdr ds)
              (if (and (pair? (car ds))
                       (memq (car (car ds)) '(task-decl task-type-decl))
                       (symbol? (cadr (car ds))))
                  (cons (cons (cadr (car ds))
                              (task-decl-entry-names (car ds)))
                        acc)
                  acc)))))

(define (task-decl-discriminant-names decl)
  (let* ((tag (car decl))
         (discs (if (eq? tag 'task-type-decl)
                    (and (>= (length decl) 5) (list-ref decl 4))
                    (and (>= (length decl) 4) (list-ref decl 3)))))
    (discriminant-names discs)))

(define (initialize-task-maps! units)
  ;; Task bodies may live in a different compilation unit (for example a
  ;; package body) from their task type declaration, so seed the maps from
  ;; the whole compilation before walking individual units.
  (let ((entries '())
        (discs '()))
    (define (walk tree)
      (cond
        ((not (pair? tree)) #f)
        ((and (symbol? (car tree))
              (memq (car tree) '(task-decl task-type-decl))
              (>= (length tree) 2)
              (symbol? (cadr tree)))
         (set! entries
               (cons (cons (cadr tree) (task-decl-entry-names tree))
                     entries))
         (set! discs
               (cons (cons (cadr tree)
                           (task-decl-discriminant-names tree))
                     discs))
         (walk (cdr tree)))
        (else
         (walk (car tree))
         (walk (cdr tree)))))
    (for-each walk units)
    (set! *task-entry-map* entries)
    (set! *task-discriminant-map* discs)))

(define (walk-scope-decls decls scope)
  (let ((saved-task-entry-map *task-entry-map*)
        (saved-task-discriminant-map *task-discriminant-map*)
        (walked-scope #f))
    (dynamic-wind
      (lambda ()
        (set! *task-entry-map*
              (append (collect-task-entry-map decls) *task-entry-map*))
        (set! *task-discriminant-map*
              (append (collect-task-discriminant-map decls)
                      *task-discriminant-map*)))
      (lambda ()
        (set! walked-scope
              (let* ((names (collect-decl-list-names decls))
                     (scope (scope-add-exports scope names))
                     (scope (scope-add-value-types
                             scope (collect-decl-list-value-types decls)))
                     (scope (scope-add-type-categories
                             scope (collect-decl-type-categories
                                    decls scope *current-package* '())))
                     (scope (scope-add-decl-packages scope decls))
                     (scope (scope-apply-decl-uses scope decls))
                     (scope (scope-add-derived-parent-packages scope decls)))
                (for-each (lambda (decl) (walk-scope-decl decl scope)) decls)
                scope)))
      (lambda ()
        (set! *task-entry-map* saved-task-entry-map)
        (set! *task-discriminant-map* saved-task-discriminant-map)))
    walked-scope))

(define (walk-scope-stmts stmts scope)
  (for-each (lambda (stmt) (walk-scope-stmt stmt scope)) stmts))

(define (find-package-exports-by-name name)
  (let ((entry (assq name *package-exports*)))
    (if entry
        (cdr entry)
        (let* ((suffix (and (symbol? name) (dotted-symbol-suffix name)))
               (entry (and suffix (assq suffix *package-exports*))))
          (and entry (cdr entry))))))

(define (resolve-formal-package-template-name target aliases)
  (let* ((first (package-first-name target))
         (alias (assq first aliases)))
    (if alias
        (replace-dotted-first-component target (cdr alias))
        target)))

(define (scope-add-generic-formal-packages scope formals)
  (let loop ((fs formals) (scope scope) (aliases '()))
    (if (null? fs)
        scope
        (let ((formal (car fs)))
          (if (and (pair? formal)
                   (eq? (car formal) 'generic-package-decl)
                   (symbol? (cadr formal)))
              (let* ((formal-name (cadr formal))
                     (raw-target (caddr formal))
                     (target (if (symbol? raw-target)
                                 (resolve-formal-package-template-name
                                  raw-target aliases)
                                 raw-target))
                     (exports
                      (or (and (symbol? target)
                               (let ((e (scope-package-exports-transitive
                                         scope target)))
                                 (if (or (pair? (car e)) (pair? (cdr e)))
                                     e
                                     (find-package-exports-by-name target))))
                          (cons '() '())))
                     (aliases (if (symbol? raw-target)
                                  (cons (cons formal-name target) aliases)
                                  aliases)))
                (loop (cdr fs)
                      (scope-add-package scope formal-name exports exports)
                      aliases))
              (loop (cdr fs) scope aliases))))))

(define (walk-scope-decl decl scope)
  (if (not (pair? decl))
      #t
      (case (car decl)
        ((subprogram)
         (let* ((params (if (>= (length decl) 4) (list-ref decl 3) '()))
                (ret (if (>= (length decl) 5) (list-ref decl 4) #f))
                (decls (if (>= (length decl) 6) (list-ref decl 5) '()))
                (body (if (>= (length decl) 7) (list-ref decl 6) '())))
           (walk-param-decls params scope)
           (when ret (walk-scope ret scope))
           (let* ((inner (scope-push-value-frame
                          scope
                          (parameter-list-names params)
                          (parameter-value-types params)))
                  (inner (if (>= (length decl) 2)
                             (scope-add-values inner (list (cadr decl)))
                             inner))
                  (inner (walk-scope-decls decls inner)))
             (walk-scope-stmts body inner))))
        ((subprogram-forward subprogram-rename)
         (when (>= (length decl) 4)
           (walk-param-decls (list-ref decl 3) scope))
         (when (and (>= (length decl) 5) (list-ref decl 4))
           (walk-scope (list-ref decl 4) scope)))
        ((generic-subprogram-decl)
         (when (>= (length decl) 4)
           (walk-param-decls (list-ref decl 3) scope))
         (when (and (>= (length decl) 5) (list-ref decl 4))
           (walk-scope (list-ref decl 4) scope)))
        ((entry-decl)
         (when (>= (length decl) 4)
           (walk-param-decls (list-ref decl 3) scope)))
        ((type-decl subtype-decl incomplete-type-decl extension-private-def)
         (let* ((def (if (and (not (eq? (car decl) 'extension-private-def))
                              (>= (length decl) 3))
                         (caddr decl)
                         (cdr decl)))
                (name (if (and (>= (length decl) 2) (symbol? (cadr decl)))
                          (cadr decl)
                          #f))
                (local (collect-record-component-names def '()))
                (inner (scope-add-values scope local)))
           (when (and name *current-package*)
             (let ((qualified (string->symbol
                               (string-append (symbol->string *current-package*)
                                              "."
                                              (symbol->string name)))))
               (unless (hash-table-ref/default *qualified-type-categories*
                                               qualified #f)
                 (hash-table-set! *qualified-type-categories* qualified
                                  (type-def-category def scope)))))
           (when (and name *current-package*
                      (or (and (pair? def) (eq? (car def) 'private-def))
                          (and (pair? def) (eq? (car def) 'extension-private-def))
                          (and (pair? def) (eq? (car def) 'limited-def)
                               (>= (length def) 2) (pair? (cadr def))
                               (or (eq? (car (cadr def)) 'private-def)
                                   (eq? (car (cadr def)) 'extension-private-def)))))
             (hash-table-set! *private-type-names*
                              (string->symbol
                               (string-append (symbol->string *current-package*)
                                              "."
                                              (symbol->string name)))
                              #t))
           (walk-scope (cdr decl) inner)))
        ((object-decl)
         (let ((type-spec (if (>= (length decl) 4) (list-ref decl 3) #f))
               (init (if (>= (length decl) 5) (list-ref decl 4) #f)))
           (when (and type-spec init)
             (check-expression-category
              type-spec init scope
              (string-append "object '"
                             (if (and (pair? (cadr decl))
                                      (symbol? (car (cadr decl))))
                                 (symbol->string (car (cadr decl)))
                                 "?")
                             "'")
              *current-package*))
           (walk-scope (cddr decl) scope)))

        ((generic-object-decl exception-decl exception-rename)
         (walk-scope (cddr decl) scope))
        ((use-clause use-type-clause use-all-type-clause) #t)
        ((package-spec)
         (let* ((name (if (>= (length decl) 2) (cadr decl) #f))
                (decls (if (>= (length decl) 3) (list-ref decl 2) '()))
                (contexts (if (>= (length decl) 4) (list-ref decl 3) '()))
                (new-pkg (if (and (symbol? name))
                             (if *current-package*
                                 (string->symbol
                                  (string-append (symbol->string *current-package*)
                                                 "."
                                                 (symbol->string name)))
                                 name)
                             *current-package*))
                (inner (scope-apply-contexts scope contexts)))
           (call-with-current-package
            new-pkg
            (lambda () (walk-scope-decls decls inner)))))
        ((package-body)
         (let* ((name (if (>= (length decl) 2) (cadr decl) #f))
                (decls (if (>= (length decl) 3) (list-ref decl 2) '()))
                (stmts (if (>= (length decl) 4) (list-ref decl 3) '()))
                (contexts (if (>= (length decl) 5) (list-ref decl 4) '()))
                (new-pkg (if (and (symbol? name))
                             (if *current-package*
                                 (string->symbol
                                  (string-append (symbol->string *current-package*)
                                                 "."
                                                 (symbol->string name)))
                                 name)
                             *current-package*))
                (inner (scope-package-body-contexts scope name contexts))
                (spec (and (symbol? name)
                           (let ((qualified
                                  (and (symbol? new-pkg)
                                       (scope-package-body-exports-transitive
                                        inner new-pkg))))
                             (if (and qualified
                                      (or (pair? (car qualified))
                                          (pair? (cdr qualified))))
                                 qualified
                                 (scope-package-body-exports-transitive
                                  inner name)))))
                (inner (if spec (scope-add-exports inner spec) inner))
                (spec-uses (and (symbol? name)
                                (package-spec-uses-entry name)))
                (inner (if spec-uses
                           (let loop ((us (cdr spec-uses)))
                             (if (null? us)
                                 inner
                                 (begin
                                   (set! inner
                                         (scope-import-package inner (car us)))
                                   (loop (cdr us)))))
                           inner)))
           (call-with-current-package
            new-pkg
            (lambda ()
              (call-with-private-view
               new-pkg
               (lambda ()
                 (let ((body-scope (walk-scope-decls decls inner)))
                   (walk-scope-stmts stmts body-scope))))))))
        ((private-part)
         (call-with-private-view
          *current-package*
          (lambda () (walk-scope-decls (cadr decl) scope))))
        ((generic-declaration)
         (let* ((formals (if (>= (length decl) 2) (cadr decl) '()))
                (unit (if (>= (length decl) 3) (caddr decl) #f))
                (inner (scope-add-exports
                        scope (collect-decl-list-names formals)))
                (inner (scope-add-generic-formal-packages inner formals))
                (inner (scope-apply-decl-uses inner formals)))
           (for-each (lambda (formal)
                       (walk-scope-decl formal inner))
                     formals)
           (if unit (walk-scope-decl unit inner))))
        ((task-type-decl)
         (let ((entries (if (>= (length decl) 3) (caddr decl) '()))
               (progenitors (if (>= (length decl) 4) (cadddr decl) '())))
           (for-each (lambda (entry) (walk-scope-decl entry scope))
                     (if (list? entries) entries '()))
           (for-each (lambda (p) (walk-scope p scope))
                     (if (list? progenitors) progenitors '()))))
        ((task-decl)
         (let ((entries (if (>= (length decl) 3) (caddr decl) '())))
           (for-each (lambda (entry) (walk-scope-decl entry scope))
                     (if (list? entries) entries '()))))
        ((task-body-decl)
         (let* ((name (if (>= (length decl) 2) (cadr decl) #f))
                (decls (if (>= (length decl) 3) (list-ref decl 2) '()))
                (body (if (>= (length decl) 4) (list-ref decl 3) '()))
                (entries (let ((entry (and (symbol? name)
                                           (assq name *task-entry-map*))))
                           (if entry (cdr entry) '())))
                (discs (let ((entry (and (symbol? name)
                                         (assq name *task-discriminant-map*))))
                         (if entry (cdr entry) '())))
                (inner (walk-scope-decls decls
                                         (scope-add-values
                                          (scope-add-values scope entries)
                                          discs))))
           (walk-scope-stmts body inner)))
        ((protected-type-decl protected-decl)
         (let* ((discs (if (>= (length decl) 3) (list-ref decl 2) '()))
                (ops (if (>= (length decl) 4) (list-ref decl 3) '()))
                (components (if (>= (length decl) 5) (list-ref decl 4) '()))
                (disc-names (discriminant-names discs))
                (inner (scope-add-values scope disc-names)))
           (for-each
            (lambda (disc)
              (when (and (pair? disc) (>= (length disc) 2))
                (walk-scope (list-ref disc 1) inner)
                (when (and (>= (length disc) 3) (list-ref disc 2))
                  (walk-scope (list-ref disc 2) inner))))
            (if (list? discs) discs '()))
           (for-each (lambda (op) (walk-scope-decl op inner))
                     (if (list? ops) ops '()))
           (walk-scope-decls (if (list? components) components '()) inner)))
        ((protected-body-decl)
         (let* ((name (if (>= (length decl) 2) (cadr decl) #f))
                (ops (if (>= (length decl) 3) (caddr decl) '()))
                (spec (and (symbol? name)
                           (assq name *protected-exports*)))
                (inner (if spec (scope-add-exports scope (cdr spec)) scope))
                (inner (scope-add-exports
                        inner
                        (collect-decl-list-names
                         (if (list? ops) ops '())))))
           (for-each (lambda (op) (walk-scope-decl op inner))
                     (if (list? ops) ops '()))))
        ((protected-entry-body)
         (let* ((params (if (>= (length decl) 4) (list-ref decl 3) '()))
                (cond-expr (if (>= (length decl) 5) (list-ref decl 4) #f))
                (decls (if (>= (length decl) 6) (list-ref decl 5) '()))
                (body (if (>= (length decl) 7) (list-ref decl 6) '())))
           (walk-param-decls params scope)
           (when cond-expr (walk-scope cond-expr scope))
           (let* ((inner (scope-push-value-frame
                          scope
                          (parameter-list-names params)
                          (parameter-value-types params)))
                  (inner (walk-scope-decls decls inner)))
             (walk-scope-stmts body inner))))
        ((package-instantiation subprogram-instantiation)
         (walk-scope decl scope))
        ((package-rename separate-body-stub
          separate-subprogram-stub)
         (walk-scope (cdr decl) scope))
        ((assertion-policy-decl) #t)
        (else
         (walk-scope (cdr decl) scope)))))

(define (walk-scope-stmt stmt scope)
  (if (not (pair? stmt))
      #t
      (case (car stmt)
        ((assign)
         (let ((target (cadr stmt))
               (value (caddr stmt)))
           (when (and (pair? target) (eq? (car target) 'name))
             (let ((type-spec (scope-lookup-value-type scope (cadr target))))
               (when type-spec
                 (check-expression-category
                  type-spec value scope
                  (string-append "assignment to '"
                                 (symbol->string (cadr target))
                                 "'")
                  *current-package*))))
           (walk-scope target scope)
           (walk-scope value scope)))
        ((labeled)
         (walk-scope-stmt (caddr stmt)
                          (scope-add-values scope (list (cadr stmt)))))
        ((goto) #t)
        ((exit)
         (when (caddr stmt) (walk-scope (caddr stmt) scope)))
        ((if)
         (for-each (lambda (branch)
                     (walk-scope (car branch) scope)
                     (walk-scope-stmts (cadr branch) scope))
                   (cadr stmt))
         (walk-scope-stmts (caddr stmt) scope))
        ((case)
         (let ((expr (cadr stmt)))
           (let ((cat (expression-category expr scope *current-package*)))
             (when (and cat
                        (not (memq cat '(integer discrete boolean
                                         character enum))))
               (check-error
                (string-append
                 "case expression is not a discrete type (category "
                 (if (symbol? cat) (symbol->string cat) "?")
                 ", selector "
                 (cond ((and (pair? expr) (eq? (car expr) 'name)
                             (symbol? (cadr expr)))
                        (symbol->string (cadr expr)))
                       ((and (pair? expr) (eq? (car expr) 'apply)
                             (pair? (cadr expr))
                             (eq? (car (cadr expr)) 'name)
                             (symbol? (cadr (cadr expr))))
                        (symbol->string (cadr (cadr expr))))
                       (else "?"))
                 ")")))))
         (walk-scope (cadr stmt) scope)
         (for-each (lambda (alt)
                     (walk-scope (car alt) scope)
                     (walk-scope-stmts (cadr alt) scope))
                   (caddr stmt)))
        ((for)
         (let* ((var (cadr stmt))
                (range (list-ref stmt 3))
                (body (list-ref stmt 4)))
           (walk-scope range scope)
           (walk-scope-stmts
            body (scope-add-values scope (list var)))))
        ((for-of)
         (let* ((var (cadr stmt))
                (sequence (cadddr stmt))
                (body (car (cddddr stmt))))
           (walk-scope sequence scope)
           (walk-scope-stmts
            body (scope-add-values scope (list var)))))
        ((while)
         (walk-scope (cadr stmt) scope)
         (walk-scope-stmts (caddr stmt) scope))
        ((loop)
         (walk-scope-stmts (cadr stmt) scope))
        ((block)
         (let* ((inner (walk-scope-decls (cadr stmt) scope)))
           (walk-scope-stmts (caddr stmt) inner)))
        ((accept-stmt)
         (let* ((params (if (>= (length stmt) 4) (list-ref stmt 3) '()))
                (body (if (>= (length stmt) 5) (list-ref stmt 4) '()))
                (accept-name (if (and (>= (length stmt) 2)
                                      (symbol? (cadr stmt)))
                                 (list (cadr stmt))
                                 '()))
                (inner (scope-add-value-types
                        (scope-add-values
                         (scope-add-values scope
                                           (append accept-name
                                                   (parameter-list-names params)))
                         accept-name)
                        (parameter-value-types params))))
           (walk-param-decls params scope)
           (walk-scope-stmts body inner)))
        ((exception-handlers)
         (for-each
          (lambda (handler)
            (let* ((param (if (and (>= (length handler) 3)
                                   (symbol? (caddr handler)))
                              (list (caddr handler))
                              '()))
                   (inner (scope-add-values scope param)))
              (walk-scope-stmts (cadr handler) inner)))
          (cadr stmt)))
        ((raise-stmt)
         (when (cadr stmt) (walk-scope (cadr stmt) scope))
         (when (caddr stmt) (walk-scope (caddr stmt) scope)))
        ((return)
         (if (not (eq? (cadr stmt) 'no-value))
             (walk-scope (cadr stmt) scope)))
        ((extended-return)
         (let* ((name (cadr stmt))
                (type (caddr stmt))
                (init (cadddr stmt))
                (body (car (cddddr stmt))))
           (walk-scope type scope)
           (let ((inner (scope-add-value-types
                         (scope-add-values scope (list name))
                         (list (cons name type)))))
             (when init (walk-scope init inner))
             (walk-scope-stmts body inner))))
        ((delay-stmt) (walk-scope (cadr stmt) scope))
        ((abort-stmt)
         (for-each (lambda (e) (walk-scope e scope)) (cadr stmt)))
        ((select-stmt)
         (for-each
          (lambda (alt)
            (let loop ((alt alt))
              (cond
                ((and (pair? alt) (eq? (car alt) 'guard-alt))
                 (walk-scope (cadr alt) scope)
                 (loop (caddr alt)))
                ((and (pair? alt) (eq? (car alt) 'accept-stmt))
                 (walk-scope-stmt alt scope)
                 (when (>= (length alt) 6)
                   (walk-scope-stmts (list-ref alt 5) scope)))
                ((and (pair? alt) (eq? (car alt) 'else-alt))
                 (walk-scope-stmts (cadr alt) scope))
                ((and (pair? alt) (eq? (car alt) 'delay-alt))
                 (walk-scope (cadr alt) scope)
                 (when (>= (length alt) 3)
                   (walk-scope-stmts (caddr alt) scope)))
                ((and (pair? alt) (eq? (car alt) 'entry-call-alt))
                 (walk-scope-stmt (cadr alt) scope)
                 (walk-scope-stmts (caddr alt) scope)))))
          (cadr stmt)))
        ((call-stmt) (walk-scope stmt scope))
        ((null-stmt) #t)
        (else (walk-scope stmt scope)))))

))
