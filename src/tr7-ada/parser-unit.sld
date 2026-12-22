;;; Parser: compilation unit and source entry points facade.
(define-library (tr7-ada parser-unit)
  (export parse-source
          parse-source-units)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) ada-error cadddr caddr)
          (only (tr7-ada lexer) token-is-keyword? token-kind tokenize)
          (only (tr7-ada parser-core) accept-keyword! accept-value! advance-token! expect-ident! expect-value! initialize-parser! parse-error parse-selected-name peek-ident? peek-keyword? peek-token peek-token-n peek-value?)
          (only (tr7-ada parser-declarations) parse-generic-formal-package parse-generic-formal-subprogram parse-generic-object-declaration parse-package-unit parse-subprogram parse-type-declaration)
          )
  (begin

;; (append (reverse rev-head) tail) without copying TAIL.
(define (append-reverse rev-head tail)
  (if (null? rev-head)
      tail
      (append-reverse (cdr rev-head) (cons (car rev-head) tail))))

(define (parse-context-clauses)
  (let loop ((acc '()))
    (cond
      ((peek-keyword? 'with)
       (advance-token!)
       (let names ((entries '()))
         (let ((name (parse-selected-name)))
           (if (accept-value! ",")
               (names (cons (list 'with-clause name) entries))
               (begin
                 (expect-value! ";")
                 (loop (append-reverse
                        (cons (list 'with-clause name) entries)
                        acc)))))))
      ((peek-keyword? 'use)
       (advance-token!)
       (let loop-names ((names '()))
         (let ((name (parse-selected-name)))
           (if (accept-value! ",")
               (loop-names (cons name names))
               (begin
                 (expect-value! ";")
                 (let ((all (reverse (cons name names))))
                   (loop (append-reverse
                          (map (lambda (n) (list 'use-clause n)) all)
                          acc))))))))
      ((peek-keyword? 'pragma)
       (advance-token!)
       (let ((pname (expect-ident!)))
         (if (memq pname '(elaborate elaborate_all))
             (begin
               (expect-value! "(")
               (let ((target (parse-selected-name)))
                 (expect-value! ")")
                 (expect-value! ";")
                 (loop (cons (list 'elaborate-clause pname target) acc))))
             (begin
               (let skip ()
                 (if (peek-value? ";")
                     (advance-token!)
                     (begin (advance-token!) (skip))))
               (loop acc)))))
      (else (reverse acc)))))



(define (parse-compilation-unit . saved-contexts)
  (let ((contexts (if (pair? saved-contexts)
                      (car saved-contexts)
                      (parse-context-clauses))))
    (cond
      ((and (peek-keyword? 'private)
            (or (token-is-keyword? (peek-token-n 1) 'package)
                (token-is-keyword? (peek-token-n 1) 'procedure)
                (token-is-keyword? (peek-token-n 1) 'function)))
       (advance-token!)
       (parse-compilation-unit contexts))
      ((accept-keyword! 'separate)
       (expect-value! "(")
       (let ((parent (parse-selected-name)))
         (expect-value! ")")
         (let ((unit (parse-compilation-unit)))
           (list 'separate-unit parent unit))))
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
                           (append (reverse clauses) formals)))))))))
           ((peek-ident?)
            (loop-formals (cons (parse-generic-object-declaration) formals)))
           ((peek-keyword? 'package)
            (let ((unit (parse-package-unit)))
              (if (eq? (car unit) 'package-spec)
                  (list 'package-spec (cadr unit)
                        (list (list 'generic-declaration
                                    (reverse formals) unit))
                        contexts)
                  (parse-error
                   "generic compilation unit must be a package spec"))))
           ((or (peek-keyword? 'procedure) (peek-keyword? 'function))
            (let ((unit (parse-subprogram)))
              (list 'subprogram-unit contexts
                    (list 'generic-declaration
                          (reverse formals) unit))))
           (else
            (parse-error
             "generic formal part must be followed by a subprogram or package spec")))))
      ((or (peek-keyword? 'procedure) (peek-keyword? 'function))
       (let ((unit (parse-subprogram)))
         (case (car unit)
           ((subprogram)
            (let ((is-function (caddr unit))
                  (params (cadddr unit)))
              (if (and (not is-function) (null? params))
                  (list 'program contexts unit)
                  (list 'subprogram-unit contexts unit))))
           ((subprogram-forward subprogram-rename
             subprogram-instantiation separate-subprogram-stub)
            (list 'subprogram-unit contexts unit))
           (else
            (parse-error "a compilation unit needs a subprogram body")))))
      ((peek-keyword? 'package)
       (let ((unit (parse-package-unit)))
         (case (car unit)
           ((package-spec)
            (list 'package-spec (cadr unit) (caddr unit) contexts))
           ((package-instantiation)
            (list 'package-instantiation (cadr unit) (caddr unit)
                  (cadddr unit) contexts))
           ((package-rename)
            (list 'package-rename (cadr unit) (caddr unit) contexts))
           ((separate-body-stub)
            (list 'separate-body-stub (cadr unit) contexts))
           (else
            (list 'package-body (cadr unit) (caddr unit)
                  (cadddr unit) contexts)))))
      (else (parse-error "expected 'procedure', 'function' or 'package'")))))

(define (parse-source-units source)
  (initialize-parser! (list->vector (tokenize source)))
  (let loop ((units '()))
    (if (eq? (token-kind (peek-token)) 'eof)
        (reverse units)
        (loop (cons (parse-compilation-unit) units)))))

(define (parse-source source)
  (let ((units (parse-source-units source)))
    (if (not (= (length units) 1))
        (ada-error "expected exactly one compilation unit" #f #f))
    (car units)))

))
