;;; Parser: declaration core, orchestration and hooks.
(define-library (tr7-ada parser-declaration-core)
  (export paren-has-colon?
          parse-subprogram
          parse-object-declaration
          parse-pragma-declaration
          parse-declarations
          parse-package-unit
          set-parser-declaration-tasking-hooks!)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) append-reverse)
          (only (tr7-ada lexer) token-is-keyword? token-kind token-value)
          (only (tr7-ada parser-core) accept-defining-name! accept-keyword! accept-value! advance-token! expect-defining-name! expect-ident! expect-keyword! expect-value! operator-name? parse-error parse-selected-name parser-position peek-ident? peek-keyword? peek-kind? peek-token-n peek-value? set-parser-position!)
          (only (tr7-ada parser-expr) parse-expression parse-name parse-parenthesized parse-type-spec)
          (only (tr7-ada parser-statements) parse-exception-handlers parse-statements set-parser-statements-hooks!)
          (only (tr7-ada parser-declaration-generics) parse-generic-actual-part parse-generic-formal-package parse-generic-formal-subprogram parse-generic-object-declaration parse-parameter-list)
          (only (tr7-ada parser-declaration-types) parse-aspect-specification parse-representation-clause parse-subtype-declaration parse-type-declaration)
          (only (tr7-ada hooks) make-hook hook-set! hook-invoke)
          )
  (begin

(define *parse-task-unit-hook* (make-hook "parser-declarations parse-task-unit"))
(define (parse-task-unit . args) (apply hook-invoke *parse-task-unit-hook* args))
(define *parse-protected-unit-hook* (make-hook "parser-declarations parse-protected-unit"))
(define (parse-protected-unit . args) (apply hook-invoke *parse-protected-unit-hook* args))

(define (set-parser-declaration-tasking-hooks! parse-task-unit parse-protected-unit)
  (hook-set! *parse-task-unit-hook* parse-task-unit)
  (hook-set! *parse-protected-unit-hook* parse-protected-unit)
  #t)


(define (paren-has-colon?)
  (let loop ((i 1) (depth 0))
    (let ((tok (peek-token-n i)))
      (cond
        ((eq? (token-kind tok) 'eof) #f)
        ((and (eq? (token-kind tok) 'delim)
              (string=? (token-value tok) "(")) (loop (+ i 1) (+ depth 1)))
        ((and (eq? (token-kind tok) 'delim)
              (string=? (token-value tok) ")"))
         (if (= depth 0) #f (loop (+ i 1) (- depth 1))))
        ((and (= depth 0) (eq? (token-kind tok) 'delim)
              (string=? (token-value tok) ":")) #t)
        (else (loop (+ i 1) depth))))))

(define (parse-rename-target)
  ;; Ada allows an operator symbol (for example "+") as a rename target in
  ;; addition to a selected name.
  (let* ((tok (peek-token-n 0))
         (kind (token-kind tok))
         (value (token-value tok)))
    (cond
      ((eq? kind 'char)
       (advance-token!)
       (list 'char value))
      ((and (memq kind '(string keyword)) (operator-name? value))
       (advance-token!)
       (string->symbol
        (string-downcase
         (if (symbol? value) (symbol->string value) value))))
      (else
       (let ((name (parse-selected-name)))
         (if (peek-value? "(")
             (begin
               (advance-token!)
               (let ((index (parse-expression)))
                 (expect-value! ")")
                 (list 'entry-family-rename name index)))
             name))))))

(define (parse-subprogram)
  (let ((is-function (peek-keyword? 'function)))
    (if is-function (expect-keyword! 'function) (expect-keyword! 'procedure))
    (let* ((name (expect-defining-name!))
          (instantiation?
           (and (peek-keyword? 'is)
                (token-is-keyword? (peek-token-n 1) 'new)))
          (params (if (peek-value? "(") (parse-parameter-list) '()))
          (ret (if (and is-function (not instantiation?))
                   (begin (expect-keyword! 'return) (parse-type-spec))
                   #f)))
      (when (peek-keyword? 'with)
        (parse-aspect-specification))
      (cond
        (instantiation?
         (expect-keyword! 'is)
         (expect-keyword! 'new)
         (let ((target (parse-selected-name)))
           (let ((actuals (if (peek-value? "(")
                              (parse-generic-actual-part)
                              '())))
             (expect-value! ";")
             (list 'subprogram-instantiation
                   name is-function target actuals))))
        ((accept-value! ";")
         (list 'subprogram-forward name is-function params ret))
        ((accept-keyword! 'renames)
         (let ((target (parse-rename-target)))
           (expect-value! ";")
           (list 'subprogram-rename name is-function params ret target)))
        ((and (peek-keyword? 'is)
              (token-is-keyword? (peek-token-n 1) 'abstract))
         (advance-token!)
         (advance-token!)
         (expect-value! ";")
         (list 'subprogram-forward name is-function params ret))
        (else
            (expect-keyword! 'is)
            (if (accept-keyword! 'separate)
                (begin
                  (expect-value! ";")
                  (list 'separate-subprogram-stub name is-function params ret))
            (if (peek-value? "(")
                (let ((expr (parse-parenthesized)))
                  (expect-value! ";")
                  (list 'subprogram name is-function params ret '()
                        (list (list 'return expr))))
            (let* ((decls (parse-declarations))
                   (body0 (begin
                            (expect-keyword! 'begin)
                            (parse-statements '(end exception))))
                   (handlers (if (peek-keyword? 'exception)
                                 (parse-exception-handlers)
                                 '()))
                   (body (if (null? handlers)
                             body0
                             (append body0
                                     (list (list 'exception-handlers handlers))))))
              (expect-keyword! 'end)
              (let ((end-name (accept-defining-name!)))
                (when (and end-name (not (eq? end-name name)))
                  (parse-error "end name does not match subprogram name")))
              (expect-value! ";")
              (list 'subprogram name is-function params ret decls body)))))))))

(define (parse-object-declaration)
  (let ((names (let loop ((ns (list (expect-ident!))))
                 (if (peek-value? ",")
                     (begin (advance-token!) (loop (cons (expect-ident!) ns)))
                     (reverse ns)))))
    (expect-value! ":")
    (let* ((leading-aliased (accept-keyword! 'aliased))
          (is-constant (accept-keyword! 'constant)))
      (accept-keyword! 'aliased)
      (cond
        ((accept-keyword! 'exception)
         (if (accept-keyword! 'renames)
             (let ((target (parse-selected-name)))
               (expect-value! ";")
               (list 'exception-rename names (list 'name target)))
             (begin
               (expect-value! ";")
               (list 'exception-decl names))))
        ((and is-constant (peek-value? ":="))
         (advance-token!)
         (let ((init (parse-expression)))
           (expect-value! ";")
           (list 'object-decl names #t #f init)))
        (else
         (let ((ty (parse-type-spec)))
           (cond
             ((accept-keyword! 'renames)
              (let ((target (parse-name)))
                (expect-value! ";")
                (list 'object-decl names is-constant ty (list 'renames target))))
             (else
              (let ((init (if (accept-value! ":=")
                              (parse-expression)
                              #f)))
                (expect-value! ";")
                (list 'object-decl names is-constant ty init))))))))))

(define (parse-pragma-declaration)
  (expect-keyword! 'pragma)
  (let ((pname (expect-ident!)))
    (cond
      ((or (eq? pname 'priority) (eq? pname 'interrupt_priority))
       (expect-value! "(")
       (let ((expr (parse-expression)))
         (expect-value! ")")
         (expect-value! ";")
         (list 'priority-pragma expr)))
      ((eq? pname 'assertion_policy)
       (expect-value! "(")
       (let loop ((entries '()))
         (let ((name (expect-ident!)))
           (if (accept-value! "=>")
               (let ((value (expect-ident!)))
                 (if (accept-value! ",")
                     (loop (cons (cons name value) entries))
                     (begin
                       (expect-value! ")")
                       (expect-value! ";")
                       (list 'assertion-policy-decl
                             (reverse (cons (cons name value) entries))))))
               (begin
                 (expect-value! ")")
                 (expect-value! ";")
                 (list 'assertion-policy-decl
                       (list (cons 'all name))))))))
      ((eq? pname 'pack)
       (expect-value! "(")
       (let loop ((names '()))
         (let ((name (parse-selected-name)))
           (if (accept-value! ",")
               (loop (cons name names))
               (begin
                 (expect-value! ")")
                 (expect-value! ";")
                 (list 'pragma-pack (reverse (cons name names))))))))
      (else
       (let skip ()
         (if (peek-value? ";")
             (advance-token!)
             (begin (advance-token!) (skip))))
       #f))))

(define (parse-declarations)
  (let loop ((acc '()))
    (cond
      ((peek-keyword? 'begin) (reverse acc))
      ((peek-keyword? 'end) (reverse acc))
      ((peek-keyword? 'private) (reverse acc))
      ((peek-kind? 'eof) (reverse acc))
      ((peek-keyword? 'task) (loop (cons (parse-task-unit) acc)))
      ((peek-keyword? 'protected) (loop (cons (parse-protected-unit) acc)))
      ((peek-keyword? 'overriding)
       (advance-token!)
       (loop acc))
      ((peek-keyword? 'generic)
       (advance-token!)
       (let loop-formals ((formals '()))
         (cond
           ((peek-keyword? 'type)
            (loop-formals (cons (parse-type-declaration) formals)))
           ((and (peek-keyword? 'with)
                 (token-is-keyword? (peek-token-n 1) 'package))
            (loop-formals (cons (parse-generic-formal-package) formals)))
           ((peek-keyword? 'with)
            (loop-formals (cons (parse-generic-formal-subprogram) formals)))
           ((peek-keyword? 'use)
            (advance-token!)
            (let* ((all-qualified (accept-keyword! 'all))
                   (type-only (accept-keyword! 'type))
                   (clause-kind (cond ((and all-qualified type-only)
                                       'use-all-type-clause)
                                      (type-only 'use-type-clause)
                                      (else 'use-clause))))
              (let loop-names ((names '()))
                (let ((n (parse-selected-name)))
                  (if (accept-value! ",")
                      (loop-names (cons n names))
                      (begin
                        (expect-value! ";")
                        (let ((clauses
                               (map (lambda (name)
                                      (list clause-kind name))
                                    (reverse (cons n names)))))
                          (loop-formals
                           (append-reverse clauses formals)))))))))
           ((peek-ident?)
            (loop-formals (cons (parse-generic-object-declaration) formals)))
           ((or (peek-keyword? 'procedure) (peek-keyword? 'function))
            (let ((save (parser-position))
                  (is-function (peek-keyword? 'function)))
              (advance-token!)
              (let ((name (expect-defining-name!)))
                (if (accept-keyword! 'renames)
                    (let ((target (parse-rename-target)))
                      (expect-value! ";")
                      (loop (cons (list 'generic-declaration
                                        (reverse formals)
                                        (list 'generic-rename
                                              is-function name target))
                                  acc)))
                    (begin
                      (set-parser-position! save)
                      (let ((unit (parse-subprogram)))
                        (loop (cons (list 'generic-declaration
                                          (reverse formals) unit)
                                    acc))))))))
           (else
             (let ((unit
                    (cond
                      ((peek-keyword? 'package) (parse-package-unit))
                      ((peek-keyword? 'procedure) (parse-subprogram))
                      ((peek-keyword? 'function) (parse-subprogram))
                      (else
                       (parse-error
                        "generic formal part must be followed by a unit")))))
               (loop (cons (list 'generic-declaration
                                 (reverse formals) unit)
                           acc)))))))
      ((peek-keyword? 'procedure) (loop (cons (parse-subprogram) acc)))
      ((peek-keyword? 'function) (loop (cons (parse-subprogram) acc)))
      ((peek-keyword? 'type) (loop (cons (parse-type-declaration) acc)))
      ((peek-keyword? 'subtype) (loop (cons (parse-subtype-declaration) acc)))
      ((peek-keyword? 'package) (loop (cons (parse-package-unit) acc)))
      ((peek-keyword? 'pragma)
       (let ((decl (parse-pragma-declaration)))
         (loop (if decl (cons decl acc) acc))))
      ((peek-keyword? 'for)
       (loop (cons (parse-representation-clause) acc)))
      ((peek-keyword? 'use)
       (advance-token!)
       (let* ((all-qualified (accept-keyword! 'all))
              (type-only (accept-keyword! 'type))
              (clause-kind (cond ((and all-qualified type-only)
                                  'use-all-type-clause)
                                 (type-only 'use-type-clause)
                                 (else 'use-clause))))
         (let loop-names ((names '()))
           (let ((n (parse-selected-name)))
             (if (accept-value! ",")
                 (loop-names (cons n names))
                 (begin
                   (expect-value! ";")
                   (if (= (length names) 0)
                       (loop (cons (list clause-kind n) acc))
                       (loop (append
                              (map (lambda (name)
                                     (list clause-kind name))
                                   (reverse (cons n names)))
                              acc)))))))))
      ((peek-keyword? 'with)
       ;; Context clauses can appear inside a declarative part in nested
       ;; compilation units; accept and ignore them.
       (advance-token!)
       (parse-selected-name)
       (expect-value! ";")
       (loop acc))
      ((peek-ident?) (loop (cons (parse-object-declaration) acc)))
      (else (parse-error "unsupported declaration")))))

(define (parse-package-unit)
  (expect-keyword! 'package)
  (let ((is-body (accept-keyword! 'body)))
    (let ((name (parse-selected-name)))
      (if (and (not is-body) (accept-keyword! 'renames))
          (let ((target (parse-selected-name)))
            (expect-value! ";")
            (list 'package-rename name target))
      (begin
      (expect-keyword! 'is)
      (if (and is-body (accept-keyword! 'separate))
          (begin
            (expect-value! ";")
            (list 'separate-body-stub name))
      (if (and (not is-body) (accept-keyword! 'new))
          (let ((target (parse-selected-name)))
            (let ((actuals (if (peek-value? "(")
                               (parse-generic-actual-part)
                               '())))
              (expect-value! ";")
              (list 'package-instantiation name target actuals)))
      (let* ((public-part (parse-declarations))
             (private-part (if (and (not is-body) (accept-keyword! 'private))
                               (parse-declarations)
                               #f))
             (all (if private-part
                      (append public-part
                              (list (list 'private-part private-part)))
                      public-part)))
        (cond
          (is-body
           (let* ((stmts0
                   (if (accept-keyword! 'begin)
                       (parse-statements '(end exception))
                       '()))
                  (handlers
                   (if (peek-keyword? 'exception)
                       (parse-exception-handlers)
                       '()))
                  (stmts
                   (if (null? handlers)
                       stmts0
                       (append stmts0
                               (list (list 'exception-handlers
                                           handlers))))))
             (expect-keyword! 'end)
             (let ((end-name (if (peek-ident?) (parse-selected-name) #f)))
               (when (and end-name (not (eq? end-name name)))
                 (parse-error "end name does not match package name")))
             (expect-value! ";")
             (list 'package-body name all stmts '())))
          (else
           (expect-keyword! 'end)
           (let ((end-name (if (peek-ident?) (parse-selected-name) #f)))
             (when (and end-name (not (eq? end-name name)))
               (parse-error "end name does not match package name")))
           (expect-value! ";")
           (list 'package-spec name all '())))))))))))

(set-parser-statements-hooks! paren-has-colon? parse-declarations parse-parameter-list)

))
