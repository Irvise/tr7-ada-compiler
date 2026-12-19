;;; Parser: task and protected declaration helpers.
(define-library (tr7-ada parser-declaration-tasking)
  (export parse-entry-declaration
        parse-protected-entry-body
        parse-protected-operation-list
        parse-protected-unit
        parse-task-items
        parse-task-unit)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) ada-error)
          (only (tr7-ada lexer) token-is-keyword? token-is-value? token-kind token-value token=?)
          (only (tr7-ada parser-core) accept-defining-name! accept-ident! accept-keyword! accept-op! accept-value! advance-token! expect-any-name! expect-defining-name! expect-ident! expect-keyword! expect-value! parse-error parse-selected-name parser-position peek-ident? peek-keyword? peek-kind? peek-op? peek-token peek-token-n peek-value? set-parser-position!)
          (only (tr7-ada parser-expr) parse-case-choices parse-expression parse-index-definitions parse-name parse-parenthesized parse-range-expression parse-type-spec)
          (only (tr7-ada parser-declaration-core) parse-declarations parse-pragma-declaration parse-subprogram set-parser-declaration-tasking-hooks!)
          (only (tr7-ada parser-declaration-generics) parse-parameter-list)
          (only (tr7-ada parser-declaration-types) parse-discriminant-list parse-progenitors)
          (only (tr7-ada parser-statements) parse-exception-handlers parse-statements)
          )
  (begin

(define (parse-entry-declaration)
  (expect-keyword! 'entry)
  (let ((name (expect-ident!))
        (family #f))
    (when (peek-value? "(")
      (let ((save (parser-position)))
        (advance-token!)
        (let ((first (parse-range-expression)))
          (if (accept-value! ")")
              (set! family first)
              (set-parser-position! save)))))
    (let ((params (if (peek-value? "(") (parse-parameter-list) '())))
      (expect-value! ";")
      (list 'entry-decl name family params))))

(define (parse-protected-operation-list)
  (let loop ((ops '()) (priority #f))
    (cond
      ((peek-keyword? 'entry)
       (loop (cons (parse-entry-declaration) ops) priority))
      ((or (peek-keyword? 'procedure) (peek-keyword? 'function))
       (loop (cons (parse-subprogram) ops) priority))
      ((peek-keyword? 'pragma)
       (let ((decl (parse-pragma-declaration)))
         (if (and decl (eq? (car decl) 'priority-pragma))
             (loop ops (cadr decl))
             (loop ops priority))))
      (else (cons (reverse ops) priority)))))

(define (parse-task-items)
  (let loop ((entries '()) (priority #f))
    (cond
      ((peek-keyword? 'entry)
       (loop (cons (parse-entry-declaration) entries) priority))
      ((peek-keyword? 'pragma)
       (let ((decl (parse-pragma-declaration)))
         (if (and decl (eq? (car decl) 'priority-pragma))
             (loop entries (cadr decl))
             (loop entries priority))))
      (else (cons (reverse entries) priority)))))

(define (parse-protected-entry-body)
  (expect-keyword! 'entry)
  (let ((name (expect-ident!))
        (family #f))
    (when (peek-value? "(")
      (let ((save (parser-position)))
        (advance-token!)
        (let ((first (parse-range-expression)))
          (if (accept-value! ")")
              (set! family first)
              (set-parser-position! save)))))
    (let ((params (if (peek-value? "(") (parse-parameter-list) '())))
      (expect-keyword! 'when)
      (let ((condition (parse-expression)))
        (expect-keyword! 'is)
        (let* ((decls (parse-declarations))
               (body (begin
                       (expect-keyword! 'begin)
                       (parse-statements '(end exception))))
               (handlers (if (peek-keyword? 'exception)
                             (parse-exception-handlers)
                             '())))
          (expect-keyword! 'end)
          (accept-defining-name!)
          (expect-value! ";")
          (list 'protected-entry-body name family params condition decls
                (if (null? handlers)
                    body
                    (append body
                            (list (list 'exception-handlers handlers))))))))))

(define (parse-protected-unit)
  (expect-keyword! 'protected)
  (cond
    ((accept-keyword! 'body)
     (let ((name (expect-ident!)))
       (expect-keyword! 'is)
       (let loop ((items '()))
         (cond
           ((peek-keyword? 'entry)
            (loop (cons (parse-protected-entry-body) items)))
           ((or (peek-keyword? 'procedure) (peek-keyword? 'function))
            (loop (cons (parse-subprogram) items)))
           (else
            (expect-keyword! 'end)
            (accept-ident!)
            (expect-value! ";")
            (list 'protected-body-decl name (reverse items)))))))
    ((accept-keyword! 'type)
     (let ((name (expect-ident!))
           (discriminants
            (if (peek-value? "(")
                (parse-discriminant-list)
                '())))
       (if (accept-value! ";")
           (list 'protected-type-stub name discriminants)
           (begin
             (expect-keyword! 'is)
             (let* ((parsed (parse-protected-operation-list))
                   (ops (car parsed))
                   (priority (cdr parsed))
                   (components '()))
               (when (accept-keyword! 'private)
                 (set! components (parse-declarations)))
               (expect-keyword! 'end)
               (accept-ident!)
               (expect-value! ";")
               (list 'protected-type-decl name discriminants
                     ops components priority))))))
    (else
     (let ((name (expect-ident!))
           (discriminants
            (if (peek-value? "(")
                (parse-discriminant-list)
                '())))
       (if (accept-value! ";")
           (list 'protected-stub name discriminants)
           (begin
             (expect-keyword! 'is)
             (let* ((parsed (parse-protected-operation-list))
                    (ops (car parsed))
                    (priority (cdr parsed))
                    (components '()))
               (when (accept-keyword! 'private)
                 (set! components (parse-declarations)))
               (expect-keyword! 'end)
               (accept-ident!)
               (expect-value! ";")
               (list 'protected-decl name discriminants
                     ops components priority))))))))

(define (parse-task-unit)
  (expect-keyword! 'task)
  (cond
    ((accept-keyword! 'type)
     (let* ((name (expect-ident!))
            (discriminants
             (if (peek-value? "(")
                 (parse-discriminant-list)
                 '())))
       (if (accept-value! ";")
           (list 'task-type-decl name '() '() discriminants)
           (begin
             (expect-keyword! 'is)
             (let ((progenitors '()))
               (when (accept-keyword! 'new)
                 (set! progenitors
                       (cons (parse-type-spec) (parse-progenitors)))
                 (expect-keyword! 'with))
               (let* ((parsed (parse-task-items))
                      (entries (car parsed))
                      (priority (cdr parsed)))
                 (expect-keyword! 'end)
                 (accept-ident!)
                 (expect-value! ";")
                 (list 'task-type-decl name entries progenitors
                       discriminants priority)))))))
    ((accept-keyword! 'body)
     (let ((name (expect-ident!)))
       (expect-keyword! 'is)
       (let* ((decls (parse-declarations))
              (body (begin
                      (expect-keyword! 'begin)
                      (parse-statements '(end exception))))
              (handlers (if (peek-keyword? 'exception)
                            (parse-exception-handlers)
                            '())))
         (expect-keyword! 'end)
         (accept-ident!)
         (expect-value! ";")
         (list 'task-body-decl name decls
               (if (null? handlers)
                   body
                   (append body
                           (list (list 'exception-handlers handlers))))))))
    (else
     (let* ((name (expect-ident!))
            (discriminants
             (if (peek-value? "(")
                 (parse-discriminant-list)
                 '())))
       (if (accept-value! ";")
           (list 'task-decl name '() discriminants)
           (begin
             (expect-keyword! 'is)
             (let* ((parsed (parse-task-items))
                    (entries (car parsed))
                    (priority (cdr parsed)))
               (expect-keyword! 'end)
               (accept-ident!)
               (expect-value! ";")
               (list 'task-decl name entries discriminants priority))))))))

(set-parser-declaration-tasking-hooks! parse-task-unit parse-protected-unit)

))
