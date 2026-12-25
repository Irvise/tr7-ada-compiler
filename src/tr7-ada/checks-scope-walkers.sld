;;; AST traversal walkers for declarations, statements, expressions and generic formals.
(define-library (tr7-ada checks-scope-walkers)
  (export generic-body-formals-entry
          initialize-task-maps!
          call-with-task-scope
          set-generic-body-formals!
          set-derived-type-parents!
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
          (only (tr7-ada checks-scope-core) *package-exports* *package-spec-contexts* *package-value-types* package-value-types-entry record-package-value-types! *private-type-names* *qualified-type-categories* *protected-exports* call-with-private-view check-expression-category collect-decl-list-names collect-decl-list-public-names collect-decl-list-value-types collect-decl-type-categories derived-parent-package discriminant-names dotted-package-prefix expression-category list-drop list-head parameter-value-types scope-add-exports scope-add-meta scope-add-package scope-add-package-alias scope-add-type-categories scope-add-value-types scope-add-values scope-apply-contexts scope-apply-decl-uses scope-has-type? scope-import-package scope-lookup-body-package scope-lookup-package scope-lookup-type-category scope-lookup-value-type scope-lookup-visible-package scope-package-body-exports-transitive scope-package-exports-transitive scope-push-value-frame scope-visible-name? type-def-category type-spec-category package-spec-contexts-entry package-spec-uses-entry)
          (srfi 69)
          )
  (begin

(define *current-package* #f)

(define (scope-category expr scope)
  (if *current-package*
      (expression-category expr scope *current-package*)
      (expression-category expr scope)))

(define (name-expr-symbol expr)
  (cond
    ((and (pair? expr) (eq? (car expr) 'name) (symbol? (cadr expr)))
     (cadr expr))
    ((and (pair? expr) (eq? (car expr) 'select))
     (let ((base (name-expr-symbol (cadr expr)))
           (member (caddr expr)))
       (and (symbol? base) (symbol? member)
            (string->symbol
             (string-append (symbol->string base) "."
                            (symbol->string member))))))
    (else #f)))

(define (type-spec-declared-name spec)
  (cond
    ((not (pair? spec)) #f)
    ((eq? (car spec) 'type-ref)
     (let ((name (cadr spec)))
       (cond ((symbol? name) name)
             ((pair? name) (name-expr-symbol name))
             (else #f))))
    ((memq (car spec) '(class-wide-ref base-type-ref))
     (let ((name (cadr spec)))
       (cond ((symbol? name) name)
             ((pair? name) (name-expr-symbol name))
             (else #f))))
    ((eq? (car spec) 'select)
     (name-expr-symbol spec))
    ((memq (car spec)
           '(range-type constrained-array not-null-spec access-spec))
     (let ((target (and (>= (length spec) 2) (cadr spec))))
       (cond ((symbol? target) target)
             ((pair? target) (type-spec-declared-name target))
             (else #f))))
    (else #f)))

(define (collect-subtype-parents decls)
  (let loop ((ds decls) (acc '()))
    (if (null? ds)
        acc
        (let* ((decl (car ds))
               (parent (and (pair? decl)
                            (eq? (car decl) 'subtype-decl)
                            (>= (length decl) 3)
                            (symbol? (cadr decl))
                            (type-spec-declared-name (caddr decl)))))
          (loop (cdr ds)
                (if parent (cons (cons (cadr decl) parent) acc) acc))))))

(define (derived-decl-parent decl)
  (and (pair? decl)
       (eq? (car decl) 'type-decl)
       (>= (length decl) 3)
       (symbol? (cadr decl))
       (let ((def (caddr decl)))
         (let ((def (if (and (pair? def) (eq? (car def) 'limited-def)
                             (pair? (cdr def)))
                        (cadr def)
                        def)))
           (and (pair? def)
                (eq? (car def) 'derived-def)
                (>= (length def) 2)
                (type-spec-declared-name (cadr def)))))))

(define *derived-type-parents* '())

(define (set-derived-type-parents! value)
  (set! *derived-type-parents* value))

(define (collect-derived-type-parents decls)
  (let loop ((ds decls) (acc '()))
    (if (null? ds)
        acc
        (let ((decl (car ds)))
          (let ((parent (derived-decl-parent decl)))
            (loop (cdr ds)
                  (if parent
                      (cons (cons (cadr decl) parent) acc)
                      acc)))))))

(define (lookup-derived-parent scope name)
  (let ((global (assq name *derived-type-parents*)))
    (or (and global (cdr global))
        (let loop ((frames scope))
          (and (pair? frames)
               (let* ((frame (car frames))
                      (meta (if (>= (length frame) 6)
                                (list-ref frame 5)
                                '()))
                      (entry (assq 'derived-parents meta)))
                 (if entry
                     (let ((found (assq name (cdr entry))))
                       (or (and found (cdr found))
                           (loop (cdr frames))))
                     (loop (cdr frames)))))))))

(define (derived-ancestor? scope name ancestor)
  (let loop ((n name) (depth 0))
    (cond
      ((not (symbol? n)) #f)
      ((eq? n ancestor) #t)
      ((> depth 64) #f)
      (else
       (let ((parent (lookup-derived-parent scope n)))
         (and parent (loop parent (+ depth 1))))))))

(define (lookup-subtype-parent scope name)
  (let loop ((frames scope))
    (and (pair? frames)
         (let* ((frame (car frames))
                (meta (if (>= (length frame) 6) (list-ref frame 5) '()))
                (entry (assq 'subtypes meta)))
           (if entry
               (let ((found (assq name (cdr entry))))
                 (or (and found (cdr found))
                     (loop (cdr frames))))
               (loop (cdr frames)))))))

(define *predefined-integer-subtype-names*
  '(natural positive count positive_count field number_base
    year_number month_number day_number hour_number minute_number
    second_number time_offset day_count leap_seconds_count))
(define *predefined-duration-subtype-names*
  '(day_duration second_duration))
(define (predefined-subtype-parent name)
  (cond ((memq name *predefined-integer-subtype-names*) 'integer)
        ((memq name *predefined-duration-subtype-names*) 'duration)
        (else #f)))
(define (ultimate-subtype-name scope name)
  (let loop ((n name) (depth 0))
    (if (> depth 64)
        n
        (let ((parent (or (lookup-subtype-parent scope n)
                          (predefined-subtype-parent n))))
          (if parent (loop parent (+ depth 1)) n)))))

(define (function-decl-return-spec decl)
  (and (pair? decl)
       (memq (car decl)
             '(subprogram subprogram-forward subprogram-rename
               generic-subprogram-decl))
       (>= (length decl) 5)
       (caddr decl)
       (symbol? (cadr decl))
       (list-ref decl 4)))

(define (collect-return-entries decls)
  (let loop ((ds decls) (acc '()))
    (if (null? ds)
        acc
        (let* ((decl (car ds))
               (spec (function-decl-return-spec decl)))
          (if spec
              (let* ((params (if (>= (length decl) 4)
                                 (list-ref decl 3)
                                 '()))
                     (arity (if (list? params) (length params) 0))
                     (ret-name (type-spec-declared-name spec)))
                (loop (cdr ds)
                      (if ret-name
                          (cons (list (cadr decl) arity ret-name spec) acc)
                          acc)))
              (loop (cdr ds) acc))))))

(define (callable-name-arity expr)
  (cond
    ((and (pair? expr) (eq? (car expr) 'name)
          (symbol? (cadr expr)))
     (cons (cadr expr) 0))
    ((and (pair? expr) (eq? (car expr) 'apply)
          (pair? (cadr expr)) (eq? (car (cadr expr)) 'name)
          (symbol? (cadr (cadr expr))))
     (cons (cadr (cadr expr)) (length (caddr expr))))
    (else #f)))

(define (scope-return-entries scope name arity)
  (let loop ((frames scope))
    (if (not (pair? frames))
        '()
        (let* ((frame (car frames))
               (meta (if (>= (length frame) 6) (list-ref frame 5) '()))
               (entry (assq 'returns meta)))
          (if entry
              (let ((named
                     (let filter ((es (cdr entry)) (acc '()))
                       (cond ((null? es) (reverse acc))
                             ((eq? (caar es) name)
                              (filter (cdr es) (cons (car es) acc)))
                             (else (filter (cdr es) acc))))))
                (if (pair? named)
                    (let filter ((es named) (acc '()))
                      (cond ((null? es) (reverse acc))
                            ((= (cadr (car es)) arity)
                             (filter (cdr es) (cons (car es) acc)))
                            (else (filter (cdr es) acc))))
                    (loop (cdr frames))))
              (loop (cdr frames)))))))

(define (check-condition-ambiguity! expr scope)
  (let ((call (callable-name-arity expr)))
    (when call
      (let* ((name (car call))
             (arity (cdr call))
             (entries (scope-return-entries scope name arity))
             (boolean-entries
              (let loop ((es entries) (acc '()))
                (cond ((null? es) acc)
                      ((let ((cat (guard (e (#t #f))
                                     (if *current-package*
                                         (type-spec-category
                                          (cadddr (car es)) scope
                                          *current-package*)
                                         (type-spec-category
                                          (cadddr (car es)) scope)))))
                         (eq? cat 'boolean))
                       (loop (cdr es) (cons (car es) acc)))
                      (else (loop (cdr es) acc)))))
             (return-names
              (let loop ((es boolean-entries) (names '()))
                (cond ((null? es) names)
                      ((memq (caddr (car es)) names)
                       (loop (cdr es) names))
                      (else
                       (loop (cdr es) (cons (caddr (car es)) names)))))))
        (when (> (length return-names) 1)
          (check-error
           (string-append "ambiguous expression '"
                          (symbol->string name)
                          "' in condition")))))))

(define (check-condition-expression expr scope)
  (check-condition-ambiguity! expr scope)
  ;; Names and calls may resolve through overload sets/homographs that the
  ;; lightweight scope tables cannot fully model; literal/operator shapes are
  ;; checked here and the evaluator still verifies the resulting value.
  (unless (and (pair? expr)
               (or (eq? (car expr) 'name)
                   (eq? (car expr) 'apply)
                   (eq? (car expr) 'select)))
    (let ((cat (scope-category expr scope)))
      (when (and cat (not (eq? cat 'boolean)))
        (check-error
         (string-append "condition is not Boolean (found "
                        (if (symbol? cat) (symbol->string cat) "?")
                        ")"))))))

(define (check-boolean-binop-operands expr scope)
  (for-each
   (lambda (operand)
     (let ((cat (scope-category operand scope)))
       (when (and cat (not (eq? cat 'boolean)))
         (check-error
          (string-append "operator '"
                         (symbol->string (cadr expr))
                         "' requires Boolean operands")))))
   (list (caddr expr) (cadddr expr))))

(define (callable-return-type-spec scope name arity)
  (let ((entries (scope-return-entries scope name arity)))
    (and (pair? entries)
         (let* ((specs (map (lambda (e) (cadddr e)) entries))
                (spec (car specs))
                (name0 (type-spec-declared-name spec)))
           (if (and name0
                    (let loop ((ss (cdr specs)))
                      (cond ((null? ss) #t)
                            ((eq? (type-spec-declared-name (car ss)) name0)
                             (loop (cdr ss)))
                            (else #f))))
               spec
               #f)))))
(define (expression-type-spec expr scope)
  (cond
    ((not (pair? expr)) #f)
    ((eq? (car expr) 'name)
     (or (scope-lookup-value-type scope (cadr expr))
         (callable-return-type-spec scope (cadr expr) 0)))
    ((eq? (car expr) 'apply)
     (let ((base (cadr expr)))
       (cond
         ((and (pair? base) (eq? (car base) 'name))
          (let ((value-spec (scope-lookup-value-type scope (cadr base)))
                (cat (let ((spec (scope-lookup-value-type scope (cadr base))))
                       (and spec
                            (guard (e (#t #f))
                              (if *current-package*
                                  (type-spec-category spec scope
                                                      *current-package*)
                                  (type-spec-category spec scope)))))))
            (if (and value-spec (memq cat '(array string)))
                #f
                (or value-spec
                    (callable-return-type-spec scope (cadr base)
                                               (length (caddr expr)))))))
         ((and (pair? base) (eq? (car base) 'select)
               (name-expr-symbol base))
          (scope-lookup-value-type scope (name-expr-symbol base)))
         (else #f))))
    ((eq? (car expr) 'qualified)
     (let ((name (name-expr-symbol (cadr expr))))
       (and name (list 'type-ref name))))
    (else #f)))

(define (current-or-ancestor-package? name)
  (and (symbol? name) (symbol? *current-package*)
       (let loop ((pkg *current-package*))
         (and (symbol? pkg)
              (let ((leaf (or (dotted-symbol-suffix pkg) pkg)))
                (or (eq? leaf name)
                    (loop (package-parent-name pkg))))))))

(define (check-qualified-expression expr scope)
  (let* ((mark-name (name-expr-symbol (cadr expr)))
         (inner-spec (expression-type-spec (caddr expr) scope))
         (actual-name (and inner-spec (type-spec-declared-name inner-spec)))
         (mark-cat (and mark-name
                        (guard (e (#t #f))
                          (if *current-package*
                              (type-spec-category
                               (list 'type-ref mark-name) scope
                               *current-package*)
                              (type-spec-category
                               (list 'type-ref mark-name) scope))))))
    (when (and mark-name actual-name
               (eq? (car inner-spec) 'type-ref)
               (memq mark-cat '(integer boolean character enum real))
               (not (eq? mark-name actual-name))
               (not (dotted-symbol? mark-name))
               (not (dotted-symbol? actual-name)))
      (unless (or (eq? (ultimate-subtype-name scope mark-name)
                       (ultimate-subtype-name scope actual-name))
                  (derived-ancestor? scope mark-name actual-name)
                  (derived-ancestor? scope actual-name mark-name))
        (check-error
         "qualified expression operand type does not match subtype mark")))))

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
          (eq? (car tree) 'binary)
          (>= (length tree) 4)
          (memq (cadr tree) '(and-then or-else)))
     (check-boolean-binop-operands tree scope)
     (walk-scope-mode (caddr tree) scope generic-actual?)
     (walk-scope-mode (cadddr tree) scope generic-actual?))
    ((and (symbol? (car tree))
          (eq? (car tree) 'if-expr)
          (>= (length tree) 4))
     (check-condition-expression (cadr tree) scope)
     (walk-scope-mode (cadr tree) scope generic-actual?)
     (walk-scope-mode (caddr tree) scope generic-actual?)
     (walk-scope-mode (cadddr tree) scope generic-actual?))
    ((and (symbol? (car tree))
          (eq? (car tree) 'qualified)
          (>= (length tree) 3))
     (check-qualified-expression tree scope)
     (walk-scope-mode (cadr tree) scope generic-actual?)
     (walk-scope-mode (caddr tree) scope generic-actual?))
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
                      (not (assq full *package-exports*))
                      (not (and (current-or-ancestor-package? base-name)
                                (scope-visible-name? scope member))))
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

;; Task declarations and their bodies may be in different compilation units
;; (a package spec and its body), but nested task types in different
;; subprograms/blocks of one package are distinct declarations.  The current
;; lexical scope key is the canonical package name symbol, or the declaration
;; AST node for a subprogram/block/task body.
(define *task-scope-key* #f)

(define (call-with-task-scope key thunk)
  (let ((saved *task-scope-key*))
    (set! *task-scope-key* key)
    (guard (e (#t (set! *task-scope-key* saved) (raise e)))
      (let ((result (thunk)))
        (set! *task-scope-key* saved)
        result))))

(define (task-qualified-name prefix name)
  (if (and (symbol? prefix) (symbol? name))
      (string->symbol
       (string-append (symbol->string prefix) "." (symbol->string name)))
      name))

(define (task-map-entry name map)
  (let loop ((ms map))
    (cond ((null? ms) #f)
          ((and (eq? (car (car ms)) *task-scope-key*)
                (eq? (cadr (car ms)) name))
           (car ms))
          (else (loop (cdr ms))))))

(define (task-map-value name map)
  (let ((entry (task-map-entry name map)))
    (and entry (caddr entry))))

(define (collect-task-discriminant-map decls)
  (let loop ((ds decls) (acc '()))
    (if (null? ds)
        acc
        (let ((decl (car ds)))
          (if (and (pair? decl)
                   (memq (car decl) '(task-type-decl task-decl))
                   (symbol? (cadr decl)))
              (loop (cdr ds)
                    (cons (list *task-scope-key*
                                (cadr decl)
                                (task-decl-discriminant-names decl))
                          acc))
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
                  (cons (list *task-scope-key*
                              (cadr (car ds))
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
  ;; package body) from the task type declaration, so seed the maps from
  ;; the whole compilation before walking individual units.  Keys include
  ;; the lexical scope (package, subprogram or block declaration AST), so
  ;; nested task types with the same simple name do not collide.
  (define (walk tree pkg-prefix scope-key acc)
    (cond
      ((not (pair? tree)) acc)
      ((and (symbol? (car tree))
            (memq (car tree) '(package-spec package-body))
            (>= (length tree) 2)
            (symbol? (cadr tree)))
       (let ((new-pkg (task-qualified-name pkg-prefix (cadr tree))))
         (walk (cdr tree) new-pkg new-pkg acc)))
      ((and (symbol? (car tree))
            (memq (car tree) '(subprogram subprogram-unit))
            (>= (length tree) 2))
       (walk (cdr tree) pkg-prefix tree acc))
      ((and (symbol? (car tree))
            (memq (car tree) '(task-decl task-type-decl))
            (>= (length tree) 2)
            (symbol? (cadr tree)))
       (let* ((record (list scope-key
                            (cadr tree)
                            (task-decl-entry-names tree)
                            (task-decl-discriminant-names tree)))
              (next-acc (cons record acc)))
         (if (pair? (cdr tree))
             (walk (cdr tree) pkg-prefix scope-key next-acc)
             next-acc)))
      ((and (symbol? (car tree))
            (memq (car tree) '(task-body-decl block))
            (pair? (cdr tree)))
       (walk (cdr tree) pkg-prefix tree acc))
      (else
       (let ((acc (if (pair? (car tree))
                      (walk (car tree) pkg-prefix scope-key acc)
                      acc)))
         (walk (cdr tree) pkg-prefix scope-key acc)))))
  (let ((records
         (let loop ((us units) (acc '()))
           (if (null? us)
               acc
               (loop (cdr us) (walk (car us) #f #f acc))))))
    ;; RECORDS is newest-first; fold oldest-first with CONS so later
    ;; declarations shadow earlier ones in the resulting alist.
    (let loop ((rs (reverse records)) (entries '()) (discs '()))
      (if (null? rs)
          (begin
            (set! *task-entry-map* entries)
            (set! *task-discriminant-map* discs))
          (let ((record (car rs)))
            (loop (cdr rs)
                  (cons (list (car record) (cadr record) (caddr record))
                        entries)
                  (cons (list (car record) (cadr record) (cadddr record))
                        discs)))))))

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
                     (scope (scope-add-type-categories
                             scope (collect-decl-type-categories
                                    decls scope *current-package* '())))
                     (scope (scope-add-decl-packages scope decls))
                     (scope (scope-apply-decl-uses scope decls))
                     (scope (scope-add-derived-parent-packages scope decls))
                     (scope (scope-add-meta
                             scope 'returns
                             (collect-return-entries decls)))
                     (scope (scope-add-meta
                             scope 'subtypes
                             (collect-subtype-parents decls)))
                     (derived-parents
                      (collect-derived-type-parents decls))
                     (_ (when (pair? derived-parents)
                          (set! *derived-type-parents*
                                (append derived-parents
                                        *derived-type-parents*))))
                     (scope (scope-add-meta
                             scope 'derived-parents derived-parents)))
                (let* ((all-bindings
                        (collect-decl-list-value-types decls))
                       (allowed
                        (map car all-bindings)))
                  (let loop ((rest decls) (current scope))
                    (if (null? rest)
                        current
                        (let* ((decl (car rest))
                               (bindings
                                (let filter
                                    ((bs (collect-decl-list-value-types
                                          (list decl)))
                                     (acc '()))
                                  (cond ((null? bs) (reverse acc))
                                        ((memq (caar bs) allowed)
                                         (filter (cdr bs) (cons (car bs) acc)))
                                        (else (filter (cdr bs) acc)))))
                               (current
                                (scope-add-value-types current bindings)))
                          (walk-scope-decl decl current)
                          (loop (cdr rest) current))))))))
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
           (call-with-task-scope
            decl
            (lambda ()
              (let* ((inner (scope-push-value-frame
                             scope
                             (parameter-list-names params)
                             (parameter-value-types params)))
                     (inner (if (>= (length decl) 2)
                                (scope-add-values inner (list (cadr decl)))
                                inner))
                     (inner (walk-scope-decls decls inner)))
                (walk-scope-stmts body inner))))))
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
           (record-package-value-types!
            new-pkg (collect-decl-list-value-types decls))
           (call-with-current-package
            new-pkg
            (lambda ()
              (call-with-task-scope
               new-pkg
               (lambda () (walk-scope-decls decls inner)))))))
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
                (spec-value-types
                 (or (package-value-types-entry new-pkg)
                     (and name (package-value-types-entry name))
                     '()))
                (inner (if (pair? spec-value-types)
                           (scope-add-value-types inner spec-value-types)
                           inner))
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
                 (call-with-task-scope
                  new-pkg
                  (lambda ()
                    (let ((body-scope (walk-scope-decls decls inner)))
                      (walk-scope-stmts stmts body-scope))))))))))
        ((private-part)
         (call-with-private-view
          *current-package*
          (lambda () (walk-scope-decls (cadr decl) scope))))
        ((generic-declaration)
         (let* ((formals (if (>= (length decl) 2) (cadr decl) '()))
                (unit (if (>= (length decl) 3) (caddr decl) #f))
                (inner (scope-add-exports
                        scope (collect-decl-list-names formals)))
                (inner (scope-add-value-types
                        inner (collect-decl-list-value-types formals)))
                (inner (scope-add-type-categories
                        inner (collect-decl-type-categories
                               formals inner *current-package* '())))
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
                (entries (or (and (symbol? name)
                                  (task-map-value name *task-entry-map*))
                             '()))
                (discs (or (and (symbol? name)
                                (task-map-value name *task-discriminant-map*))
                           '())))
           (call-with-task-scope
            decl
            (lambda ()
              (let ((inner (walk-scope-decls
                            decls
                            (scope-add-values
                             (scope-add-values scope entries)
                             discs))))
                (walk-scope-stmts body inner))))))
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
         (when (caddr stmt)
           (check-condition-expression (caddr stmt) scope)
           (walk-scope (caddr stmt) scope)))
        ((if)
         (for-each (lambda (branch)
                     (check-condition-expression (car branch) scope)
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
         (check-condition-expression (cadr stmt) scope)
         (walk-scope (cadr stmt) scope)
         (walk-scope-stmts (caddr stmt) scope))
        ((loop)
         (walk-scope-stmts (cadr stmt) scope))
        ((block)
         (call-with-task-scope
          stmt
          (lambda ()
            (let* ((inner (walk-scope-decls (cadr stmt) scope)))
              (walk-scope-stmts (caddr stmt) inner)))))
        ((accept-stmt)
         (let* ((params (if (>= (length stmt) 4) (list-ref stmt 3) '()))
                (body (if (>= (length stmt) 5) (list-ref stmt 4) '()))
                (accept-name (if (and (>= (length stmt) 2)
                                      (symbol? (cadr stmt)))
                                 (list (cadr stmt))
                                 '()))
                (_ (when (and (pair? accept-name)
                              (not (scope-visible-name? scope
                                                        (car accept-name))))
                     (check-error
                      (string-append "undeclared entry '"
                                     (symbol->string (car accept-name))
                                     "' in task body"))))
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
                 (check-condition-expression (cadr alt) scope)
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
