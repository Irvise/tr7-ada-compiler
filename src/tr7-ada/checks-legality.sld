;;; Declaration, type, statement and control-flow legality checks.
(define-library (tr7-ada checks-legality)
  (export reset-legality-state! program-main static-check-unit statement-label)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) cadddr caddr cddddr display-to-string string-prefix?)
          (only (tr7-ada values) any)
          (only (tr7-ada checks-core) access-type-name? add-declared-name check-error constant-decl-access? constant-object? declared-names dotted-symbol-suffix known-object-name? remove-names unwrap-limited-def)
          (only (tr7-ada checks-scope-core) *predefined-package-names* *predefined-type-names* *predefined-value-names*)
          (only (tr7-ada checks-scope) static-check-use)
          )
  (begin

(define *access-in-parameters* '())

(define (contains-return-statement? stmts)
  (let loop ((ss stmts))
    (cond
      ((null? ss) #f)
      (else
       (let ((stmt (car ss)))
         (cond
           ((and (pair? stmt) (eq? (car stmt) 'return)) #t)
           ((and (pair? stmt) (eq? (car stmt) 'extended-return)) #t)
           ((and (pair? stmt) (eq? (car stmt) 'labeled))
            (or (contains-return-statement? (list (caddr stmt)))
                (loop (cdr ss))))
           ((and (pair? stmt) (eq? (car stmt) 'if))
            (or (let ((branches (cadr stmt)))
                  (any (lambda (b)
                         (contains-return-statement? (cadr b)))
                       branches))
                (contains-return-statement? (caddr stmt))
                (loop (cdr ss))))
           ((and (pair? stmt) (eq? (car stmt) 'case))
            (or (any (lambda (alt)
                       (contains-return-statement? (cadr alt)))
                     (caddr stmt))
                (loop (cdr ss))))
           ((and (pair? stmt) (memq (car stmt) '(for for-of while loop)))
            (or (contains-return-statement?
                 (cond
                   ((eq? (car stmt) 'while) (caddr stmt))
                   ((eq? (car stmt) 'for-of)
                    (if (>= (length stmt) 5) (list-ref stmt 4) '()))
                   ((eq? (car stmt) 'loop)
                    (if (>= (length stmt) 2) (list-ref stmt 1) '()))
                   (else
                    (if (>= (length stmt) 5) (list-ref stmt 4) '()))))
                (loop (cdr ss))))
           ((and (pair? stmt) (eq? (car stmt) 'block))
            (or (contains-return-statement? (caddr stmt))
                (loop (cdr ss))))
           ((and (pair? stmt) (eq? (car stmt) 'exception-handlers))
            (or (any (lambda (h)
                       (contains-return-statement? (cadr h)))
                     (cadr stmt))
                (loop (cdr ss))))
           (else (loop (cdr ss)))))))))
(define (static-check-contexts contexts)
  (for-each
   (lambda (clause)
     (case (car clause)
       ((use-clause) (static-check-use (cadr clause)))
       (else #t)))
   contexts))

(define (static-check-unit unit)
  (case (car unit)
    ((program)
     (static-check-contexts (cadr unit))
     (static-check-decl (caddr unit) '()))
    ((subprogram-unit)
     (static-check-contexts (cadr unit))
     (static-check-decl (caddr unit) '()))
    ((package-spec)
     (static-check-contexts (cadddr unit))
     (static-check-decl-list (caddr unit) '()))
    ((package-body)
     (when (>= (length unit) 5)
       (static-check-contexts (list-ref unit 4)))
     (let ((constants (static-check-decl-list (caddr unit) '())))
       (static-check-statements (cadddr unit) '() constants '() #f)))
    ((package-instantiation)
     (when (>= (length unit) 5)
       (static-check-contexts (list-ref unit 4))))
    ((package-rename)
     (when (>= (length unit) 4)
       (static-check-contexts (cadddr unit))))
    ((separate-unit) (static-check-unit (caddr unit)))
    (else #t)))

(define *type-shadow-counter* 0)

(define (reset-legality-state!)
  (set! *type-shadow-counter* 0))

(define (normalize-profile-type spec bindings)
  (cond
    ((symbol? spec)
     (let ((entry (assq spec bindings)))
       (if entry (cdr entry) spec)))
    ((pair? spec)
     (map (lambda (part) (normalize-profile-type part bindings)) spec))
    (else spec)))

(define (subprogram-profile decl bindings)
  (if (and (pair? decl)
           (memq (car decl) '(subprogram subprogram-forward subprogram-rename generic-subprogram-decl))
           (>= (length decl) 5))
      (let ((name (cadr decl))
            (is-function (caddr decl))
            (params (cadddr decl))
            (ret (car (cddddr decl))))
        (list name is-function
              (map (lambda (p)
                     (if (and (pair? p) (>= (length p) 3))
                         (list (cadr p)
                               (normalize-profile-type (caddr p) bindings))
                         p))
                   params)
              (normalize-profile-type ret bindings)))
      #f))

(define (check-subprogram-profile decl profiles bindings)
  (let ((profile (subprogram-profile decl bindings)))
    (if (not profile)
        profiles
        (let ((existing (assoc profile profiles)))
          (cond
            ((not existing)
             (cons (cons profile
                         (if (eq? (car decl) 'subprogram-forward)
                             'forward
                             'declaration))
                   profiles))
            ((and (eq? (cdr existing) 'forward)
                  (eq? (car decl) 'subprogram))
             (map (lambda (entry)
                    (if (equal? (car entry) profile)
                        (cons (car entry) 'body)
                        entry))
                  profiles))
            (else
             (check-error
              (string-append "duplicate subprogram profile for '"
                             (symbol->string (car profile)) "'"))
             profiles))))))

(define (overloadable-declaration? decl)
  (and (pair? decl)
       (memq (car decl)
             '(subprogram subprogram-forward subprogram-rename
               generic-subprogram-decl entry-decl))))
(define (static-check-decl-list decls outer-constants)
  (let ((table
         (let loop ((ds decls) (table '()))
           (if (null? ds)
               table
               (let ((decl (car ds)))
                 (loop (cdr ds)
                       (let name-loop ((names (declared-names decl))
                                       (t table))
                         (if (null? names)
                             t
                             (let* ((name (car names))
                                    (entry (assq name t)))
                               (name-loop
                                (cdr names)
                                (if (and entry
                                         (overloadable-declaration? decl)
                                         (memq (cdr entry)
                                               '(subprogram subprogram-forward
                                                 subprogram-rename
                                                 generic-subprogram-decl
                                                 entry-decl)))
                                    t
                                    (if entry
                                        (add-declared-name t name)
                                        (cons (cons name (car decl)) t)))))))))))))
    (let loop ((ds decls) (constants outer-constants) (profiles '())
               (bindings '()))
      (if (null? ds)
          constants
          (let* ((decl (car ds))
                 (names (declared-names decl))
                 (next (remove-names names constants))
                 (next (if (constant-object? decl)
                           (append
                            (map (lambda (n)
                                   (cons n (constant-decl-access? decl)))
                                 names)
                            next)
                           next))
                 (profiles (check-subprogram-profile decl profiles bindings))
                 (bindings
                  (if (and (pair? decl)
                           (eq? (car decl) 'type-decl)
                           (symbol? (cadr decl)))
                      (begin
                        (set! *type-shadow-counter*
                              (+ *type-shadow-counter* 1))
                        (cons (cons (cadr decl)
                                    (list 'bound-type *type-shadow-counter*))
                              bindings))
                      bindings)))
            (static-check-decl decl constants)
            (loop (cdr ds) next profiles bindings))))))

(define (field-names fields)
  (let loop ((fs fields) (acc '()))
    (cond ((null? fs) acc)
          ((and (pair? (car fs)) (symbol? (caar fs)))
           (loop (cdr fs) (cons (caar fs) acc)))
          (else (loop (cdr fs) acc)))))

(define (check-unique-names names what)
  (let loop ((ns names) (seen '()))
    (cond ((null? ns) #t)
          ((memq (car ns) seen)
           (check-error
            (string-append "duplicate " what " '"
                           (symbol->string (car ns)) "'")))
          (else (loop (cdr ns) (cons (car ns) seen))))))

(define (parameter-names params)
  (let loop ((ps params) (acc '()))
    (cond ((null? ps) acc)
          ((and (pair? (car ps)) (symbol? (caar ps)))
           (loop (cdr ps) (cons (caar ps) acc)))
          (else (loop (cdr ps) acc)))))

(define (parameter-in-constants params)
  (let loop ((ps params) (acc '()))
    (cond ((null? ps) acc)
          ((and (pair? (car ps))
                (symbol? (caar ps))
                (eq? (cadr (car ps)) 'in))
           (loop (cdr ps) (cons (cons (caar ps) #f) acc)))
          (else (loop (cdr ps) acc)))))

(define (parameter-access-names params)
  (let loop ((ps params) (acc '()))
    (cond ((null? ps) acc)
          ((and (pair? (car ps))
                (symbol? (caar ps))
                (eq? (cadr (car ps)) 'in)
                (let ((spec (caddr (car ps))))
                  (or (and (pair? spec) (eq? (car spec) 'access-spec))
                      (and (pair? spec)
                           (eq? (car spec) 'type-ref)
                           (symbol? (cadr spec))
                           (access-type-name? (cadr spec))))))
           (loop (cdr ps) (cons (caar ps) acc)))
          (else (loop (cdr ps) acc)))))

(define (check-parameters params)
  (check-unique-names (parameter-names params) "parameter"))

(define (static-choice-literal-key expr)
  (cond
    ((and (pair? expr) (eq? (car expr) 'int)
          (integer? (cadr expr)))
     (cons 'int (cadr expr)))
    ((and (pair? expr) (eq? (car expr) 'char)
          (char? (cadr expr)))
     (cons 'char (char->integer (cadr expr))))
    ((and (pair? expr) (eq? (car expr) 'operator-call)
          (eq? (cadr expr) '-)
          (pair? (caddr expr))
          (null? (cdr (caddr expr))))
     (let ((key (static-choice-literal-key (car (caddr expr)))))
       (and key (eq? (car key) 'int)
            (cons 'int (- (cdr key))))))
    ((and (pair? expr) (eq? (car expr) 'name)
          (memq (cadr expr) '(true false)))
     (cons 'bool (if (eq? (cadr expr) 'true) 1 0)))
    (else #f)))

(define (case-choice-span choice)
  (cond
    ((and (pair? choice) (eq? (car choice) 'choice))
     (let ((key (static-choice-literal-key (cadr choice))))
       (and key (list (car key) (cdr key) (cdr key)))))
    ((and (pair? choice) (eq? (car choice) 'range-choice))
     (let ((low (static-choice-literal-key (cadr choice)))
           (high (static-choice-literal-key (caddr choice))))
       (and low high
            (eq? (car low) (car high))
            (list (car low) (cdr low) (cdr high)))))
    (else #f)))

(define (case-spans-overlap? a b)
  (and (eq? (car a) (car b))
       (<= (cadr a) (caddr b))
       (<= (cadr b) (caddr a))))

(define (check-case-alternatives alts)
  (let ((seen '()) (spans '()))
    (let loop ((as alts) (saw-others #f))
      (cond
        ((null? as) #t)
        (else
         (let* ((choices (car (car as)))
                (other? (any (lambda (choice)
                               (and (pair? choice)
                                    (eq? (car choice) 'others-choice)))
                             choices)))
           (for-each
            (lambda (choice)
              (unless (and (pair? choice)
                           (eq? (car choice) 'others-choice))
                (unless (and (eq? (car choice) 'choice)
                             (pair? (cadr choice))
                             (eq? (car (cadr choice)) 'name)
                             (not (memq (cadr (cadr choice)) '(true false))))
                  (when (member choice seen)
                    (check-error "duplicate case choice"))
                  (set! seen (cons choice seen)))
                (let ((span (case-choice-span choice)))
                  (when span
                    (when (any (lambda (old)
                                 (case-spans-overlap? span old))
                               spans)
                      (check-error "overlapping case choices"))
                    (set! spans (cons span spans))))))
            choices)
           (when (and saw-others other?)
             (check-error "case statement has multiple others alternatives"))
           (when (and other? (> (length choices) 1))
             (check-error "others must be the only choice in a case alternative"))
           (when (and other? (pair? (cdr as)))
             (check-error "others must be the last case alternative"))
           (loop (cdr as) (or saw-others other?))))))))

(define (check-exception-handlers handlers)
  (let ((seen '()))
    (let loop ((hs handlers))
      (cond
        ((null? hs) #t)
        (else
         (let* ((handler (car hs))
                (choices (car handler))
                (other? (memq 'others choices)))
           (when (and other? (> (length choices) 1))
             (check-error "others must be the only exception choice"))
           (when (and other? (pair? (cdr hs)))
             (check-error "others must be the last exception handler"))
           (for-each
            (lambda (choice)
              (unless (eq? choice 'others)
                (when (and (symbol? choice) (memq choice seen))
                  (check-error
                   (string-append "duplicate exception choice '"
                                  (symbol->string choice) "'")))
                (when (symbol? choice)
                  (set! seen (cons choice seen)))))
            choices)
           (loop (cdr hs))))))))

(define (static-check-type-def def)
  (set! def (unwrap-limited-def def))
  (case (car def)
    ((enum-def)
     (let ((literals (cadr def)))
       (let loop ((ls literals) (seen '()))
         (cond ((null? ls) #t)
               ((member (car ls) seen)
                (check-error
                 (string-append "duplicate enumeration literal '"
                                (display-to-string (car ls)) "'")))
               (else (loop (cdr ls) (cons (car ls) seen)))))))
    ((record-def)
     (let* ((fields (cadr def))
            (discriminants (caddr def))
            (names (append (field-names fields)
                           (field-names discriminants))))
       (check-unique-names names "record component")))
    ((record-extension-def)
     (let* ((fields (caddr def))
            (names (field-names fields)))
       (check-unique-names names "record component")))
    (else #t)))

(define (static-check-decl decl outer-constants)
  (case (car decl)
    ((type-decl)
     (static-check-type-def (caddr decl)))
    ((subprogram)
     (when (>= (length decl) 7)
       (let* ((params (list-ref decl 3))
              (saved-access *access-in-parameters*))
         (set! *access-in-parameters*
               (append (parameter-access-names params)
                       *access-in-parameters*))
         (guard (e (#t (set! *access-in-parameters* saved-access) (raise e)))
           (let* ((param-names (parameter-names params))
                  (base-constants (remove-names param-names outer-constants))
                  (constants
                   (static-check-decl-list
                    (list-ref decl 5) base-constants)))
             (check-parameters params)
             (when (and (caddr decl)
                        (not (contains-return-statement?
                              (list-ref decl 6))))
               (check-error
                (string-append "missing return statement in function '"
                               (symbol->string (cadr decl)) "'")))
             (static-check-statements
              (list-ref decl 6) '()
              (append (parameter-in-constants params)
                      (remove-names param-names constants))
              '()
              (if (caddr decl) 'function 'procedure)))
           (set! *access-in-parameters* saved-access)))))
    ((subprogram-forward subprogram-rename)
     (when (>= (length decl) 4)
       (check-parameters (list-ref decl 3))))
    ((generic-subprogram-decl)
     (when (>= (length decl) 4)
       (check-parameters (list-ref decl 3))))
    ((use-clause)
     (static-check-use (cadr decl)))
    ((package-spec)
     (if (>= (length decl) 3)
         (static-check-decl-list (list-ref decl 2) '())))
    ((package-body)
     (when (>= (length decl) 4)
       (let ((constants (static-check-decl-list (list-ref decl 2) '())))
         (static-check-statements (list-ref decl 3) '() constants '() #f))))
    ((private-part)
     (static-check-decl-list (cadr decl) outer-constants))
    ((generic-declaration)
     (when (>= (length decl) 3)
       (static-check-decl-list (cadr decl) '())
       (static-check-decl (caddr decl) outer-constants)))
    ((protected-body-decl)
     (static-check-decl-list (caddr decl) '()))
    ((protected-entry-body)
     (when (>= (length decl) 7)
       (let ((params (list-ref decl 3))
             (saved-access *access-in-parameters*))
         (set! *access-in-parameters*
               (append (parameter-access-names params)
                       *access-in-parameters*))
         (guard (e (#t (set! *access-in-parameters* saved-access) (raise e)))
           (check-parameters params)
           (let* ((base (remove-names (parameter-names params)
                                      outer-constants))
                  (constants
                   (static-check-decl-list (list-ref decl 5) base)))
             (static-check-statements
              (list-ref decl 6) '()
              (append (parameter-in-constants params)
                      (remove-names (parameter-names params) constants))
              '() 'procedure)))
         (set! *access-in-parameters* saved-access))))
    ((protected-type-decl protected-decl)
     (when (>= (length decl) 5)
       (when (>= (length decl) 3)
         (check-unique-names (field-names (list-ref decl 2))
                             "discriminant"))
       (static-check-decl-list (list-ref decl 4) '())))
    ((task-body-decl)
     (when (>= (length decl) 4)
       (let ((constants (static-check-decl-list (list-ref decl 2) '())))
         (static-check-statements (list-ref decl 3) '() constants '() #f))))
    ((entry-decl)
     (when (>= (length decl) 4)
       (check-parameters (list-ref decl 3))))
    (else #t)))

(define (statement-label stmt)
  (and (pair? stmt) (eq? (car stmt) 'labeled)
       (cadr stmt)))

(define (direct-statement-labels stmts)
  (let loop ((ss stmts) (labels '()))
    (cond ((null? ss) labels)
          ((statement-label (car ss))
           (loop (cdr ss) (cons (statement-label (car ss)) labels)))
          (else (loop (cdr ss) labels)))))

(define (static-check-statements stmts outer-labels constants
                                 loops return-context)
  (let ((direct (direct-statement-labels stmts)))
    (check-unique-names direct "label")
    (let ((labels (append direct outer-labels)))
      (for-each (lambda (stmt)
                  (static-check-statement stmt labels constants
                                          loops return-context))
                stmts))))

(define (static-check-loop stmt labels constants loops return-context)
  (case (car stmt)
    ((for)
     (when (>= (length stmt) 5)
       (let* ((var (cadr stmt))
              (body-constants
               (cons (cons var #f) (remove-names (list var) constants))))
         (static-check-statements (list-ref stmt 4) labels body-constants
                                  loops return-context))))
    ((for-of)
     (when (>= (length stmt) 5)
       (let* ((var (cadr stmt))
              (body-constants (remove-names (list var) constants)))
         (static-check-statements (list-ref stmt 4) labels body-constants
                                  loops return-context))))
    ((while)
     (static-check-statements (caddr stmt) labels constants
                              loops return-context))
    ((loop)
     (static-check-statements (cadr stmt) labels constants
                              loops return-context))
    (else #t)))

(define (immutable-assignment-target target constants)
  (define (check expr component?)
    (cond
      ((and (pair? expr) (eq? (car expr) 'name))
       (let* ((name (cadr expr))
              (entry (assq name constants)))
         (and entry
              (if (not component?)
                  name
                  (and (not (cdr entry))
                       (not (memq name *access-in-parameters*))
                       name)))))
      ((and (pair? expr)
            (eq? (car expr) 'select)
            (eq? (caddr expr) 'all))
       #f)
      ((and (pair? expr)
            (memq (car expr) '(select apply)))
       (check (cadr expr) #t))
      (else #f)))
  (check target #f))

(define *predefined-exception-names*
  '(constraint_error program_error storage_error tasking_error
    assertion_error capacity_error status_error mode_error name_error
    use_error device_error end_error data_error layout_error
    communication_error argument_error translation_error picture_error
    time_error unknown_zone_error encoding_error tag_error
    strings_length_error strings_index_error strings_pattern_error))

(define *predefined-mutable-object-names*
  '(default_width default_base default_fore default_aft default_exp
    default_priority max_image_width max_picture_length))

(define (predefined-assignment-target-not-variable? name)
  (and (symbol? name)
       (or (memq name '(true false))
           (and (not (known-object-name? name))
                (or (memq name *predefined-type-names*)
                    (memq name *predefined-exception-names*)
                    (memq name *predefined-package-names*)
                    (and (memq name *predefined-value-names*)
                         (not (memq name
                                    *predefined-mutable-object-names*))))))))

(define (select-base-name expr)
  (cond
    ((and (pair? expr) (eq? (car expr) 'name) (symbol? (cadr expr)))
     (cadr expr))
    ((and (pair? expr) (eq? (car expr) 'select)
          (symbol? (caddr expr)))
     (let ((base (select-base-name (cadr expr))))
       (and (symbol? base)
            (string->symbol
             (string-append (symbol->string base) "."
                            (symbol->string (caddr expr)))))))
    (else #f)))

(define (predefined-package-name? name)
  (and (symbol? name)
       (let ((text (symbol->string name)))
         (or (memq name *predefined-package-names*)
             (and (string-prefix? "ada." text) #t)
             (and (string-prefix? "system." text) #t)
             (and (string-prefix? "standard." text) #t)))))

(define (selected-assignment-member target)
  (and (pair? target)
       (eq? (car target) 'select)
       (symbol? (caddr target))
       (predefined-package-name? (select-base-name (cadr target)))
       (caddr target)))

(define (static-check-statement stmt labels constants loops return-context)
  (case (car stmt)
    ((assign)
     (let ((name (immutable-assignment-target (cadr stmt) constants)))
       (when name
         (check-error
          (string-append "assignment to constant '"
                         (symbol->string name) "'")))
       (let ((target (cadr stmt)))
         (cond
           ((and (pair? target) (eq? (car target) 'name))
            (let ((name (cadr target)))
              (cond
                ((predefined-assignment-target-not-variable? name)
                 (check-error
                  (string-append "assignment target '"
                                 (symbol->string name)
                                 "' is not a variable")))
                ((and (not (known-object-name? name))
                      (not (memq name *predefined-value-names*)))
                 (check-error
                  (string-append "undeclared assignment target '"
                                 (symbol->string name) "'"))))))
           ((selected-assignment-member target)
            (let ((member (selected-assignment-member target)))
              (when (predefined-assignment-target-not-variable? member)
                (check-error
                 (string-append "assignment target '"
                                (symbol->string member)
                                "' is not a variable")))))))
       (static-check-statement (cadr stmt) labels constants
                               loops return-context)
       (static-check-statement (caddr stmt) labels constants
                               loops return-context)))
    ((labeled)
     (let ((target (caddr stmt)))
       (if (and (pair? target)
                (memq (car target) '(for for-of while loop)))
           (static-check-loop target labels constants
                              (cons (cadr stmt) loops) return-context)
           (static-check-statement target labels constants
                                   loops return-context))))
    ((goto)
     (if (not (or (memq (cadr stmt) labels)
                  (let ((suffix (dotted-symbol-suffix (cadr stmt))))
                    (and suffix (memq suffix labels)))))
         (check-error
          (string-append "goto target '"
                         (symbol->string (cadr stmt))
                         "' is not declared in this subprogram"))))
    ((exit)
     (let ((name (cadr stmt)))
       (cond
         ((null? loops)
          (check-error "exit statement is not within a loop"))
         ((and name (not (memq name loops)))
          (check-error
           (string-append "exit target '"
                          (symbol->string name)
                          "' is not an enclosing loop"))))))
    ((return)
     (let ((expr (cadr stmt)))
       (cond
         ((eq? expr 'no-value)
          (when (eq? return-context 'function)
            (check-error "function return statement requires a value")))
         ((eq? return-context 'procedure)
          (check-error "procedure return statement cannot return a value")))))
    ((extended-return)
     (when (eq? return-context 'procedure)
       (check-error
        "extended return statement is only allowed in a function")))
    ((if)
     (for-each (lambda (branch)
                 (static-check-statements (cadr branch) labels constants
                                          loops return-context))
               (cadr stmt))
     (static-check-statements (caddr stmt) labels constants
                              loops return-context))
    ((case)
     (check-case-alternatives (caddr stmt))
     (for-each (lambda (alt)
                 (static-check-statements (cadr alt) labels constants
                                          loops return-context))
               (caddr stmt)))
    ((for for-of while loop)
     (static-check-loop stmt labels constants
                        (cons #f loops) return-context))
    ((block)
     (let ((block-constants
            (static-check-decl-list (cadr stmt) constants)))
       (static-check-statements (caddr stmt) labels block-constants
                                loops return-context)))
    ((accept-stmt)
     (when (>= (length stmt) 5)
       (let* ((params (list-ref stmt 3))
              (param-names (parameter-names params))
              (body-constants
               (append (parameter-in-constants params)
                       (remove-names param-names constants)))
              (saved-access *access-in-parameters*))
         (set! *access-in-parameters*
               (append (parameter-access-names params)
                       *access-in-parameters*))
         (guard (e (#t (set! *access-in-parameters* saved-access) (raise e)))
           (check-parameters params)
           (static-check-statements (list-ref stmt 4) labels body-constants
                                    loops 'procedure))
         (set! *access-in-parameters* saved-access))))
    ((select-stmt)
     (for-each
      (lambda (alt)
        (let loop ((alt alt))
          (cond
            ((and (pair? alt) (eq? (car alt) 'guard-alt))
             (loop (caddr alt)))
            ((and (pair? alt) (eq? (car alt) 'accept-stmt))
             (static-check-statement alt labels constants loops return-context)
             (when (>= (length alt) 6)
               (static-check-statements (list-ref alt 5) labels constants
                                        loops return-context)))
            ((and (pair? alt) (eq? (car alt) 'else-alt))
             (static-check-statements (cadr alt) labels constants
                                      loops return-context))
            ((and (pair? alt) (eq? (car alt) 'delay-alt))
             (when (>= (length alt) 3)
               (static-check-statements (caddr alt) labels constants
                                        loops return-context)))
            ((and (pair? alt) (eq? (car alt) 'entry-call-alt))
             (static-check-statement (cadr alt) labels constants
                                     loops return-context)
             (static-check-statements (caddr alt) labels constants
                                      loops return-context)))))
      (cadr stmt)))
    ((exception-handlers)
     (check-exception-handlers (cadr stmt))
     (for-each (lambda (handler)
                 (static-check-statements (cadr handler) labels constants
                                          loops return-context))
               (cadr stmt)))
    (else #t)))

(define (program-main program) (caddr program))

))
