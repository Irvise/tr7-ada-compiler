;;; Shared checker helpers and mutable analysis tables.
(define-library (tr7-ada checks-core)
  (export access-type-name? add-declared-name check-error
          collect-unit-object-names constant-decl-access? constant-object?
          declared-names dotted-symbol-suffix dotted-symbol?
          collect-unit-type-names known-object-name? known-type-name? parameter-list-names remove-names
          set-access-type-names! set-known-object-names! set-known-type-names! unwrap-limited-def)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) ada-error cadddr caddr)
          )
  (begin

(define (check-error message)
  (ada-error message #f #f))

(define (duplicate-error name)
  (check-error
   (string-append "duplicate declaration of '"
                  (symbol->string name) "'")))

(define (add-declared-name table name)
  (if (assq name table)
      (duplicate-error name)
      (cons (cons name #t) table)))

(define (constant-entry-name entry)
  (if (pair? entry) (car entry) entry))

(define (remove-names names constants)
  (let loop ((cs constants) (acc '()))
    (cond ((null? cs) (reverse acc))
          ((memq (constant-entry-name (car cs)) names)
           (loop (cdr cs) acc))
          (else (loop (cdr cs) (cons (car cs) acc))))))

(define (declared-names decl)
  (case (car decl)
    ((object-decl exception-decl exception-rename generic-object-decl)
     (cadr decl))
    ((type-decl subtype-decl package-spec package-rename
      package-instantiation task-decl task-type-decl
      protected-decl protected-type-decl protected-type-stub
      protected-stub generic-subprogram-decl generic-package-decl)
     (list (cadr decl)))
    (else '())))

(define (constant-object? decl)
  (or (and (eq? (car decl) 'object-decl)
           (>= (length decl) 3)
           (caddr decl))
      (and (eq? (car decl) 'generic-object-decl)
           (>= (length decl) 3)
           (eq? (caddr decl) 'in))))

(define (type-spec-access? spec)
  (and (pair? spec)
       (case (car spec)
         ((access-spec not-null-spec) #t)
         ((type-ref)
          (and (symbol? (cadr spec))
               (access-type-name? (cadr spec))))
         (else #f))))

(define (constant-decl-access? decl)
  (and (eq? (car decl) 'object-decl)
       (>= (length decl) 4)
       (caddr decl)
       (type-spec-access? (cadddr decl))))

(define (parameter-list-names params)
  (let loop ((ps params) (acc '()))
    (cond ((null? ps) acc)
          ((and (pair? (car ps)) (symbol? (caar ps)))
           (loop (cdr ps) (cons (caar ps) acc)))
          (else (loop (cdr ps) acc)))))

(define (collect-object-names tree acc)
  (cond
    ((not (pair? tree)) acc)
    ((symbol? (car tree))
     (let* ((tag (car tree))
            (acc
             (case tag
               ((object-decl generic-object-decl)
                (append (cadr tree) acc))
               ((subprogram subprogram-forward subprogram-rename
                 entry-decl accept-stmt protected-entry-body
                 generic-subprogram-decl)
                (if (>= (length tree) 4)
                    (append (parameter-list-names (list-ref tree 3)) acc)
                    acc))
               ((for for-of)
                (cons (cadr tree) acc))
               ((task-decl protected-decl)
                (cons (cadr tree) acc))
               (else acc))))
       (collect-object-names (cdr tree) acc)))
    (else
     (collect-object-names (car tree)
                           (collect-object-names (cdr tree) acc)))))

(define (collect-type-names tree acc)
  (cond
    ((not (pair? tree)) acc)
    ((symbol? (car tree))
     (let* ((tag (car tree))
            (acc
             (case tag
               ((type-decl subtype-decl incomplete-type-decl)
                (if (and (>= (length tree) 2) (symbol? (cadr tree)))
                    (cons (cadr tree) acc)
                    acc))
               (else acc))))
       (collect-type-names (cdr tree) acc)))
    (else
     (collect-type-names (car tree)
                         (collect-type-names (cdr tree) acc)))))

(define (collect-unit-type-names units)
  (let loop ((ts units) (acc '()))
    (if (null? ts)
        acc
        (loop (cdr ts) (collect-type-names (car ts) acc)))))

(define (collect-unit-object-names units)
  (let loop ((ts units) (acc '(true false)))
    (if (null? ts)
        acc
        (loop (cdr ts) (collect-object-names (car ts) acc)))))

(define (dotted-symbol? sym)
  (and (symbol? sym)
       (let ((text (symbol->string sym)))
         (let loop ((i 0))
           (and (< i (string-length text))
                (or (char=? (string-ref text i) #\.)
                    (loop (+ i 1))))))))

(define (unwrap-limited-def def)
  (if (and (pair? def) (eq? (car def) 'limited-def))
      (cadr def)
      def))

(define (dotted-symbol-suffix name)
  (if (and (symbol? name) (dotted-symbol? name))
      (let* ((text (symbol->string name))
             (len (string-length text)))
        (let loop ((i (- len 1)))
          (cond
            ((< i 0) #f)
            ((char=? (string-ref text i) #\.)
             (string->symbol (substring text (+ i 1) len)))
            (else (loop (- i 1))))))
      #f))

(define *access-type-names* '())
(define *known-object-names* '())
(define *known-type-names* '())

(define (set-access-type-names! names)
  (set! *access-type-names* names))

(define (access-type-name? name)
  (and (memq name *access-type-names*) #t))

(define (set-known-object-names! names)
  (set! *known-object-names* names))

(define (set-known-type-names! names)
  (set! *known-type-names* names))

(define (known-object-name? name)
  (and (memq name *known-object-names*) #t))

(define (known-type-name? name)
  (and (memq name *known-type-names*) #t))

))
