;;; Name, generic-instantiation AST and helper utilities.
(define-library (tr7-ada names)
  (export
    unique-names
    substitute-type
    expand-generic-formals
    generic-actual-expression
    generic-actual-subprogram-name
    container-actual-spec
    dotted-name
    dotted-operator-suffix)
  (import
          (scheme base)
          (scheme char)
          (srfi 69)
          (only (tr7-ada util) cadddr caddr cddddr string-suffix?)
          (only (tr7-ada state) *dotted-name-cache*)
          (only (tr7-ada values) type-name)
          )
  (begin
(define (dotted-name expr)
  (cond
    ((and (pair? expr) (eq? (car expr) 'name)) (cadr expr))
    ((and (pair? expr) (eq? (car expr) 'select))
     (let ((cached (hash-table-ref/default *dotted-name-cache* expr #f)))
       (or cached
           (let* ((left (dotted-name (cadr expr)))
                  (result (and left
                               (string->symbol
                                (string-append (symbol->string left) "."
                                               (symbol->string (caddr expr)))))))
             (when result
               (hash-table-set! *dotted-name-cache* expr result))
             result))))
    (else #f)))

(define (dotted-operator-suffix name)
  (let ((text (symbol->string name)))
    (let loop ((ops '("=" "/=" "<" "<=" ">" ">=" "+" "-" "*" "/" "**" "&"
                      "and" "or" "xor" "not" "abs" "mod" "rem")))
      (cond ((null? ops) #f)
            ((string-suffix? (string-append "." (car ops)) text)
             (string->symbol (car ops)))
            (else (loop (cdr ops)))))))

(define (unique-names names)
  (let loop ((rest names) (acc '()))
    (cond ((null? rest) (reverse acc))
          ((memq (car rest) acc) (loop (cdr rest) acc))
          (else (loop (cdr rest) (cons (car rest) acc))))))

(define (substitute-type type subst)
  (let ((entry (and (pair? type) (assq (type-name type) subst))))
    (if entry (cdr entry) type)))

(define (expand-generic-formals formals)
  (let loop ((rest formals) (acc '()))
    (cond
      ((null? rest) (reverse acc))
      ((eq? (caar rest) 'type-decl)
       (loop (cdr rest)
             (cons (list 'type (car (cdar rest)) (caddr (car rest))) acc)))
      ((eq? (caar rest) 'generic-object-decl)
       (let* ((decl (car rest))
              (names (cadr decl))
              (mode (caddr decl))
              (type (cadddr decl))
              (default (and (>= (length decl) 5)
                            (list-ref decl 4))))
         (loop (cdr rest)
               (append (reverse
                        (map (lambda (n)
                               (list 'object n mode type default))
                             names))
                       acc))))
      ((eq? (caar rest) 'generic-subprogram-decl)
       (let ((decl (car rest)))
         (loop (cdr rest)
               (cons (list 'subprogram (cadr decl) (caddr decl)
                           (cadddr decl) (car (cddddr decl))
                           (and (>= (length decl) 6)
                                (list-ref decl 5)))
                     acc))))
      ((eq? (caar rest) 'generic-package-decl)
       (let ((decl (car rest)))
         (loop (cdr rest)
               (cons (list 'package (cadr decl) (caddr decl)
                           (cadddr decl))
                     acc))))
      (else (loop (cdr rest) acc)))))

(define (generic-actual-expression spec)
  (cond ((and (pair? spec) (eq? (car spec) 'type-ref))
         (list 'name (cadr spec)))
        ((and (pair? spec) (eq? (car spec) 'generic-actual))
         (caddr spec))
        ((and (pair? spec) (eq? (car spec) 'generic-actual-value))
         (cadr spec))
        (else spec)))

(define (generic-actual-subprogram-name expr)
  (cond
    ((symbol? expr) expr)
    ((and (pair? expr) (eq? (car expr) 'name)) (cadr expr))
    ((and (pair? expr) (memq (car expr) '(name select)))
     (dotted-name expr))
    (else #f)))

(define (container-actual-spec actuals name position)
  (or (let loop ((as actuals))
        (cond ((null? as) #f)
              ((and (pair? (car as))
                    (eq? (car (car as)) 'generic-actual)
                    (eq? (cadr (car as)) name))
               (car as))
              (else (loop (cdr as)))))
      (and (< position (length actuals))
           (list-ref actuals position))))
))
