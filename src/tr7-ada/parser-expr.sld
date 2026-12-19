; Expression, aggregate and type-specification parsing.
(define-library (tr7-ada parser-expr)
  (export parse-name
        parse-expression parse-range-expression parse-and-expression
        parse-membership-choice parse-membership-choices
        parse-relation-expression parse-simple-expression
        parse-term-expression parse-factor-expression
        parse-unary-expression parse-optional-attribute-args
        parse-primary parse-case-expression parse-if-expression
        parse-parenthesized parse-aggregate-rest parse-association
        expr-name-of parse-argument-list parse-type-spec
        parse-index-definitions parse-index-constraints
        parse-index-definition parse-case-choices)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) caddr)
          (only (tr7-ada lexer) token-is-keyword? token-kind token-value token=?)
          (only (tr7-ada parser-core) accept-keyword! accept-op! accept-value! advance-token! expect-any-name! expect-ident! expect-keyword! expect-selected-component-name! expect-value! operator-name? parse-error parse-selected-name peek-ident? peek-keyword? peek-op? peek-token peek-token-n peek-value?)
          )
  (begin
(define (parse-name)
  (let ((name (expect-ident!)))
    (let loop ((base (list 'name name)))
      (cond
        ((peek-value? ".")
         (advance-token!)
         (if (eq? (token-kind (peek-token)) 'char)
             (list 'char (token-value (advance-token!)))
             (loop (list 'select base (expect-selected-component-name!)))))
        ((peek-value? "(")
         (loop (list 'apply base (parse-argument-list))))
        ((eq? (token-kind (peek-token)) 'tick)
         (advance-token!)
         (if (peek-value? "(")
             (loop (list 'qualified base (parse-parenthesized)))
             (let ((attr (expect-any-name!)))
               (loop (list 'attr base attr (parse-optional-attribute-args))))))
        (else base)))))

;; ---------------------------------------------------------------------------
;;; Parser: expressions
;; ---------------------------------------------------------------------------

(define (parse-expression) (parse-and-expression))

(define (range-type-name expr)
  (define (collect e)
    (cond ((and (pair? e) (eq? (car e) 'name))
           (symbol->string (cadr e)))
          ((and (pair? e) (eq? (car e) 'select))
           (let ((prefix (collect (cadr e))))
             (and prefix
                  (string-append prefix "." (symbol->string (caddr e))))))
          (else #f)))
  (let ((text (collect expr)))
    (and text (string->symbol text))))

(define (parse-range-expression)
  (let ((low (parse-expression)))
    (cond
      ((peek-value? "..")
       (advance-token!)
       (list 'range low (parse-expression)))
      ((and (pair? low) (peek-keyword? 'range)
            (range-type-name low))
       (let ((type-name (range-type-name low)))
         (advance-token!)
         (let ((first (parse-expression)))
           (expect-value! "..")
           (list 'typed-range type-name first (parse-expression)))))
      (else low))))

(define (parse-and-expression)
  (let ((left (parse-relation-expression)))
    (let loop ((l left))
      (cond
        ((peek-keyword? 'and)
         (advance-token!)
         (if (accept-keyword! 'then)
             (loop (list 'binary 'and-then l (parse-relation-expression)))
             (loop (list 'binary 'and l (parse-relation-expression)))))
        ((peek-keyword? 'or)
         (advance-token!)
         (if (accept-keyword! 'else)
             (loop (list 'binary 'or-else l (parse-relation-expression)))
             (loop (list 'binary 'or l (parse-relation-expression)))))
        ((peek-keyword? 'xor)
         (advance-token!)
         (loop (list 'binary 'xor l (parse-relation-expression))))
        (else l)))))

(define (parse-membership-choice)
  (let ((low (parse-simple-expression)))
    (if (peek-value? "..")
        (begin
          (advance-token!)
          (list 'range low (parse-simple-expression)))
        low)))

(define (parse-membership-choices)
  (let loop ((acc '()))
    (let ((choice (parse-membership-choice)))
      (if (peek-op? "|")
          (begin (advance-token!) (loop (cons choice acc)))
          (reverse (cons choice acc))))))

(define (parse-relation-expression)
  (let ((left (parse-simple-expression)))
    (let loop ((l left))
      (let ((tok (peek-token)))
        (cond
          ((peek-keyword? 'in)
           (advance-token!)
           (loop (list 'membership l #f (parse-membership-choices))))
          ((and (peek-keyword? 'not)
                (token-is-keyword? (peek-token-n 1) 'in))
           (advance-token!)
           (advance-token!)
           (loop (list 'membership l #t (parse-membership-choices))))
          ((and (eq? (token-kind tok) 'op)
                (member (token-value tok) '("=" "/=" "<" "<=" ">" ">=")))
           (let ((op (string->symbol (token-value (advance-token!)))))
             (loop (list 'binary op l (parse-simple-expression)))))
          (else l))))))

(define (parse-simple-expression)
  (let* ((unary-op (cond ((accept-op! "+") '+)
                        ((accept-op! "-") '-)
                        (else #f)))
         (base (parse-term-expression))
         (left (if unary-op
                   (list 'operator-call unary-op (list base))
                   base)))
    (let loop ((l left))
      (let ((tok (peek-token)))
        (if (or (token=? tok 'op "+") (token=? tok 'op "-")
                (token=? tok 'op "&"))
            (let ((op (string->symbol (token-value (advance-token!)))))
              (loop (list 'binary op l (parse-term-expression))))
            l)))))

(define (parse-term-expression)
  (let ((left (parse-factor-expression)))
    (let loop ((l left))
      (cond
        ((peek-op? "*")
         (advance-token!)
         (loop (list 'binary '* l (parse-factor-expression))))
        ((peek-op? "/")
         (advance-token!)
         (loop (list 'binary '/ l (parse-factor-expression))))
        ((peek-keyword? 'mod)
         (advance-token!)
         (loop (list 'binary 'mod l (parse-factor-expression))))
        ((peek-keyword? 'rem)
         (advance-token!)
         (loop (list 'binary 'rem l (parse-factor-expression))))
        (else l)))))

(define (parse-factor-expression)
  (let ((base (parse-unary-expression)))
    (if (peek-op? "**")
        (begin
          (advance-token!)
          (list 'binary '** base (parse-factor-expression)))
        base)))

(define (parse-unary-expression)
  (cond
    ((peek-op? "-")
     (advance-token!)
     (list 'operator-call '- (list (parse-factor-expression))))
    ((peek-op? "+")
     (advance-token!)
     (list 'operator-call '+ (list (parse-factor-expression))))
    ((peek-keyword? 'abs)
     (advance-token!)
     (list 'operator-call 'abs (list (parse-factor-expression))))
    ((peek-keyword? 'not)
     (advance-token!)
     (list 'unary 'not (parse-unary-expression)))
    (else (parse-primary))))

(define (parse-optional-attribute-args)
  (if (peek-value? "(") (parse-argument-list) '()))

(define (parse-primary)
  (let ((tok (peek-token)))
    (case (token-kind tok)
      ((op)
     (cond
       ((peek-op? "<>") (advance-token!) (list 'box))
       (else (parse-error "unexpected operator in expression"))))
    ((int) (advance-token!) (list 'int (token-value tok)))
      ((real) (advance-token!) (list 'real (token-value tok)))
      ((string)
       (advance-token!)
       (let ((value (token-value tok)))
         (if (and (operator-name? value) (peek-value? "("))
             (let loop ((base (list 'apply
                                    (list 'name (string->symbol
                                                 (string-downcase value)))
                                    (parse-argument-list))))
               (cond
                 ((peek-value? "(")
                  (loop (list 'apply base (parse-argument-list))))
                 ((peek-value? ".")
                  (advance-token!)
                  (if (eq? (token-kind (peek-token)) 'char)
                      (list 'char (token-value (advance-token!)))
                      (loop (list 'select base
                                  (expect-selected-component-name!)))))
                 (else base)))
             (list 'string value))))
      ((char) (advance-token!) (list 'char (token-value tok)))
      ((ident) (parse-name))
      ((keyword)
       (cond
         ((accept-keyword! 'null) (list 'null-literal))
         ((accept-keyword! 'case) (parse-case-expression))
         ((accept-keyword! 'raise)
          (let ((name (parse-name)))
            (let ((message (if (accept-keyword! 'with)
                               (parse-expression) #f)))
              (list 'raise-expr name message))))
         ((accept-keyword! 'if) (parse-if-expression))
         ((accept-keyword! 'new)
          (let ((type-spec (parse-type-spec)))
            (let ((init
                   (if (eq? (token-kind (peek-token)) 'tick)
                       (begin
                         (advance-token!)
                         (if (not (peek-value? "("))
                             (parse-error "expected '(' after allocation qualification"))
                         (parse-parenthesized))
                       #f)))
              (list 'new type-spec init))))
         (else (parse-error "expected an expression"))))
      ((delim)
       (cond
         ((peek-value? "@")
          (advance-token!)
          (list 'target-name))
         ((peek-value? "(")
          (parse-parenthesized))
         (else (parse-error "expected an expression"))))
      (else (parse-error "expected an expression")))))

(define (parse-case-expression)
  (let ((value (parse-expression)))
    (expect-keyword! 'is)
    (let loop ((alternatives '()))
      (expect-keyword! 'when)
      (let ((choices (parse-case-choices)))
        (expect-value! "=>")
        (let ((body (parse-expression)))
          (if (accept-value! ",")
              (loop (cons (list choices body) alternatives))
              (list 'case-expr value
                    (reverse (cons (list choices body) alternatives)))))))))

(define (parse-if-elsif-tail)
  (cond
    ((accept-keyword! 'elsif)
     (let ((condition (parse-expression)))
       (expect-keyword! 'then)
       (let ((then-value (parse-expression)))
         (list 'if-expr condition then-value
               (parse-if-elsif-tail)))))
    ((accept-keyword! 'else)
     (parse-expression))
    (else (list 'name 'true))))

(define (parse-if-expression)
  (let ((condition (parse-expression)))
    (expect-keyword! 'then)
    (let ((then-value (parse-expression)))
      (if (peek-keyword? 'elsif)
          (list 'if-expr condition then-value
                (parse-if-elsif-tail))
          (begin
            (expect-keyword! 'else)
            (let ((else-value (parse-expression)))
              (list 'if-expr condition then-value else-value)))))))

(define (parse-quantified-expression)
  (expect-keyword! 'for)
  (let* ((quantifier (cond ((accept-keyword! 'all) 'all)
                           ((accept-keyword! 'some) 'some)
                           (else (parse-error "expected all or some"))))
         (var (expect-ident!))
         (mode (cond ((accept-keyword! 'in) 'in)
                     ((accept-keyword! 'of) 'of)
                     (else (parse-error "expected in or of"))))
         (reverse? (accept-keyword! 'reverse))
         (domain (if (eq? mode 'in)
                     (parse-range-expression)
                     (parse-expression))))
    (expect-value! "=>")
    (let ((predicate (parse-expression)))
      (expect-value! ")")
      (list 'quantified quantifier var mode reverse? domain predicate))))

(define (parse-parenthesized)
  (expect-value! "(")
  (cond
    ((peek-keyword? 'for)
     (parse-quantified-expression))
    ((and (peek-keyword? 'null)
          (token-is-keyword? (peek-token-n 1) 'record))
     (advance-token!)
     (advance-token!)
     (expect-value! ")")
     (list 'null-record-aggregate))
    ((peek-value? ")")
     (advance-token!)
     (list 'aggregate '()))
    ((peek-keyword? 'others)
     (advance-token!)
     (expect-value! "=>")
     (let ((value (parse-expression)))
       (list 'aggregate
             (parse-aggregate-rest (list (list 'others value))))))
    (else
      (let* ((first (parse-range-expression))
             (tok (peek-token)))
        (cond
          ((peek-value? ")")
           (advance-token!)
           first)
          ((peek-keyword? 'with)
           (advance-token!)
           (cond
             ((accept-keyword! 'delta)
              (let ((first-assoc (parse-association)))
                (list 'delta-aggregate
                      first
                      (parse-aggregate-rest (list first-assoc)))))
             ((and (peek-keyword? 'null)
                   (token-is-keyword? (peek-token-n 1) 'record))
              (advance-token!)
              (advance-token!)
              (expect-value! ")")
              (list 'extension-aggregate first '()))
             (else
              (let ((first-assoc (parse-association)))
                (list 'extension-aggregate
                      first
                      (parse-aggregate-rest (list first-assoc)))))))
          ((peek-op? "|")
           (let loop ((choices (list first)))
             (if (accept-op! "|")
                 (loop (cons (parse-range-expression) choices))
                 (begin
                   (expect-value! "=>")
                   (let ((value (parse-expression)))
                     (list 'aggregate
                           (parse-aggregate-rest
                            (list (list 'choices (reverse choices) value)))))))))
          ((peek-value? "=>")
           (advance-token!)
           (let ((value (parse-expression)))
             (list 'aggregate
                   (parse-aggregate-rest
                    (list (list 'named
                               (or (expr-name-of first) first)
                               value))))))
          ((peek-value? ",")
           (list 'aggregate (parse-aggregate-rest (list (list 'pos first)))))
          (else
           (parse-error "expected ')', ',' or '=>' in aggregate")))))))

(define (parse-aggregate-rest acc)
  (let loop ((items acc))
    (cond
      ((peek-value? ")")
       (advance-token!)
       (reverse items))
      ((peek-value? ",")
       (advance-token!)
       (loop (cons (parse-association) items)))
      (else (parse-error "expected ',' or ')' in aggregate")))))

(define (parse-association)
  (if (peek-keyword? 'others)
      (begin
        (advance-token!)
        (expect-value! "=>")
        (list 'others (parse-expression)))
      (let ((e (parse-range-expression)))
        (cond
          ((peek-op? "|")
           (let loop ((choices (list e)))
             (if (accept-op! "|")
                 (loop (cons (parse-range-expression) choices))
                 (begin
                   (expect-value! "=>")
                   (list 'choices (reverse choices)
                         (parse-expression))))))
          ((peek-value? "=>")
           (advance-token!)
           (let ((name (expr-name-of e)))
             (list 'named (if name name e) (parse-expression))))
          (else (list 'pos e))))))

(define (expr-name-of e)
  (if (and (pair? e) (eq? (car e) 'name)) (cadr e) #f))

(define (parse-argument-list)
  (expect-value! "(")
  (if (peek-value? ")")
      (begin (advance-token!) '())
      (let loop ((acc '()))
        (let ((arg (parse-association)))
          (cond
            ((peek-value? ")")
             (advance-token!)
             (reverse (cons arg acc)))
            ((peek-value? ",")
             (advance-token!)
             (loop (cons arg acc)))
            (else (parse-error "expected ',' or ')' in argument list")))))))

;; ---------------------------------------------------------------------------
;;; Parser: type specifications
;; ---------------------------------------------------------------------------

(define (parse-type-spec)
  (cond
    ((peek-keyword? 'not)
     (advance-token!)
     (expect-keyword! 'null)
     (list 'not-null-spec (parse-type-spec)))
    ((peek-keyword? 'array)
     (advance-token!)
     (expect-value! "(")
     (let ((indices (parse-index-definitions)))
       (expect-value! ")")
       (expect-keyword! 'of)
       (accept-keyword! 'aliased)
       (let ((elem (parse-type-spec)))
         (list 'array-spec indices elem))))
    ((peek-keyword? 'access)
     (advance-token!)
     (accept-keyword! 'all)
     (accept-keyword! 'constant)
     (list 'access-spec (parse-type-spec)))
    (else
     (let ((name (parse-selected-name)))
       (cond
         ((peek-keyword? 'range)
          (advance-token!)
          (let ((low (parse-expression)))
            (if (peek-value? "..")
                (begin
                  (advance-token!)
                  (list 'range-type name low (parse-expression)))
                (list 'range-type-expr name low))))
         ((and (eq? (token-kind (peek-token)) 'tick)
               (eq? (token-value (peek-token-n 1)) 'class))
          (advance-token!)
          (advance-token!)
          (list 'class-wide-ref name))
         ((and (eq? (token-kind (peek-token)) 'tick)
               (eq? (token-kind (peek-token-n 1)) 'ident)
               (eq? (token-value (peek-token-n 1)) 'base))
          (advance-token!)
          (advance-token!)
          (list 'base-type-ref name))
         ((peek-value? "(")
          (list 'constrained-array name (parse-index-constraints)))
         (else (list 'type-ref name)))))))

(define (parse-index-definitions)
  (let loop ((acc '()))
    (let ((first (parse-index-definition)))
      (if (peek-value? ",")
          (begin (advance-token!) (loop (cons first acc)))
          (reverse (cons first acc))))))

(define (parse-index-constraints)
  (expect-value! "(")
  (let loop ((acc '()))
    (let* ((first (parse-range-expression))
           (constraint
            (if (peek-value? "=>")
                (begin
                  (advance-token!)
                  (list 'named-constraint
                        (or (expr-name-of first)
                            (parse-error "expected discriminant name"))
                        (parse-expression)))
                first)))
      (if (peek-value? ",")
          (begin (advance-token!) (loop (cons constraint acc)))
          (begin
            (expect-value! ")")
            (reverse (cons constraint acc)))))))

(define (expression-selected-name expr)
  (cond
    ((and (pair? expr) (eq? (car expr) 'name)) (cadr expr))
    ((and (pair? expr) (eq? (car expr) 'select))
     (let ((left (expression-selected-name (cadr expr))))
       (and left
            (string->symbol
             (string-append (symbol->string left) "."
                            (symbol->string (caddr expr)))))))
    (else #f)))

(define (parse-index-definition)
  (cond
    ((peek-keyword? 'range)
     (advance-token!)
     (if (peek-op? "<>")
         (begin (advance-token!) (list 'index-box #f))
         (let ((low (parse-expression)))
           (expect-value! "..")
           (list 'index-range #f low (parse-expression)))))
    ((and (peek-ident?)
          (token-is-keyword? (peek-token-n 1) 'range))
     (let ((ty (parse-selected-name)))
       (advance-token!)
       (if (peek-op? "<>")
           (begin (advance-token!) (list 'index-box ty))
           (let ((low (parse-expression)))
             (expect-value! "..")
             (list 'index-range ty low (parse-expression))))))
    (else
     (let ((low (parse-expression)))
       (cond
         ((peek-value? "..")
          (advance-token!)
          (list 'index-range #f low (parse-expression)))
         ((and (pair? low) (eq? (car low) 'name))
          (list 'index-type (cadr low)))
         ((and (pair? low)
               (eq? (car low) 'attr)
               (eq? (caddr low) 'range))
          (list 'index-attribute-range low))
         ((and (expression-selected-name low)
               (or (eq? (car low) 'name)
                   (eq? (car low) 'select)))
          (list 'index-type (expression-selected-name low)))
         (else (parse-error "invalid index definition")))))))

(define (parse-case-choices)
  (let loop ((acc '()))
    (cond
      ((peek-keyword? 'others)
       (advance-token!)
       (reverse (cons (list 'others-choice) acc)))
      (else
       (let* ((choice (parse-range-expression))
              (entry (if (and (pair? choice) (eq? (car choice) 'range))
                         (list 'range-choice (cadr choice) (caddr choice))
                         (list 'choice choice))))
         (if (peek-op? "|")
             (begin (advance-token!) (loop (cons entry acc)))
             (reverse (cons entry acc))))))))

))
