;;; Name lookup, nullary calls, prefixed views, implicit dereference and selected-name evaluation.
(define-library (tr7-ada evaluator-expression-names)
  (export eval-name
          eval-select
          nullary-function-call
          prefixed-suffix-field?
          prefixed-view-bound-procedure
          prefixed-view-call
          procedure-may-return-implicit-deref?
          record-implicit-dereference-location
          select-base-with-implicit-deref
          select-overload-for-expected
          set-evaluator-expression-names-hooks!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error cadddr caddr display-to-string package-parent-name)
          (only (tr7-ada state) *call-stack* *current-stmt* *implicit-dereference-discriminants* *tagged-type-parents* subprogram-instance-origin)
          (only (tr7-ada values) ada-exception-condition? any builtin? location-get location-type make-location make-overload-set make-procedure overload-set-procs overload-set? procedure-forward? procedure-params procedure-return procedure-value? raise-constraint! type-name)
          (only (tr7-ada types) access-type-designated access-type? access-value-cell access-value-type access-value? class-wide-base class-wide-type? container-cursor-type? container-cursor-value-type container-cursor-value? container-vector-type? container-vector-value-type container-vector-value? dereference-access make-access-type make-access-value null-access? protected-value? record-field-location record-type? record-value-fields record-value-type record-value? scalar-base scalar-type? string-type? task-type? task-value?)
          (only (tr7-ada env) direct-binding? frame-lookup-entry lookup-object lookup-proc lookup-type symbol-last-suffix)
          (only (tr7-ada runtime-values) record-is-covered?)
          (only (tr7-ada names) dotted-name)
          (only (tr7-ada hooks) hook-invoke hook-set! make-hook)
          (only (tr7-ada evaluator-types) derived-type-parent fresh-anonymous-type-name)
          (only (tr7-ada evaluator-lvalues) location-of-object)
          (only (tr7-ada evaluator-overloads) all-procedures-named choose-complete-procedure derived-procedure? select-overload tagged-distance)
          (only (tr7-ada evaluator-tasking) protected-select)
          )
  (begin

(define *eval-expr-hook* (make-hook "evaluator-expression-names eval-expr"))
(define (eval-expr expr env) (hook-invoke *eval-expr-hook* expr env))
(define *eval-procedure-call-hook* (make-hook "evaluator-expression-names eval-procedure-call"))
(define (eval-procedure-call proc args env) (hook-invoke *eval-procedure-call-hook* proc args env))

(define (set-evaluator-expression-names-hooks! eval-expr eval-procedure-call)
  (hook-set! *eval-expr-hook* eval-expr)
  (hook-set! *eval-procedure-call-hook* eval-procedure-call)
  #t)

(define (procedure-callable-nullary? proc)
  (and (procedure-value? proc)
       (procedure-return proc)
       (let loop ((ps (procedure-params proc)))
         (or (null? ps)
             (and (cadddr (car ps)) (loop (cdr ps)))))))
(define (select-overload-for-expected proc expected)
  (if (and expected (overload-set? proc))
      (let* ((procs (overload-set-procs proc))
             (exact-match
              (lambda (candidate)
                (and (procedure-value? candidate)
                     (let ((ret (procedure-return candidate)))
                       (and ret
                            (eq? (type-name ret)
                                 (type-name expected)))))))
             (base-match
              (lambda (candidate)
                (and (procedure-value? candidate)
                     (let ((ret (procedure-return candidate)))
                       (and ret
                            (or (and (scalar-type? expected)
                                     (scalar-type? ret)
                                     (eq? (scalar-base ret)
                                          (scalar-base expected)))
                                (and (string-type? expected)
                                     (string-type? ret)
                                     (not (derived-type-parent
                                           (type-name ret))))))))))
             (matches
              (let loop ((ps procs) (acc '()))
                (cond ((null? ps) (reverse acc))
                      ((exact-match (car ps)) (loop (cdr ps) (cons (car ps) acc)))
                      (else (loop (cdr ps) acc)))))
             (matches
              (if (pair? matches)
                  matches
                  (let loop ((ps procs) (acc '()))
                    (cond ((null? ps) (reverse acc))
                          ((base-match (car ps)) (loop (cdr ps) (cons (car ps) acc)))
                          (else (loop (cdr ps) acc)))))))
        (if (= (length matches) 1)
            (car matches)
            proc))
      proc))
(define (nullary-function-call proc env)
  (cond
    ((builtin? proc)
     (eval-procedure-call proc '() env))
    ((procedure-callable-nullary? proc)
     (eval-procedure-call proc '() env))
    ((overload-set? proc)
     (let* ((candidates
             (let loop ((ps (overload-set-procs proc)) (acc '()))
               (cond ((null? ps) (reverse acc))
                     ((procedure-callable-nullary? (car ps))
                      (loop (cdr ps) (cons (car ps) acc)))
                     (else (loop (cdr ps) acc)))))
            (complete
             (let loop ((ps candidates) (acc '()))
               (cond ((null? ps) (reverse acc))
                     ((procedure-forward? (car ps)) (loop (cdr ps) acc))
                     (else (loop (cdr ps) (cons (car ps) acc)))))))
       (cond ((null? candidates) proc)
             ((null? complete)
              (eval-procedure-call (car candidates) '() env))
             (else (eval-procedure-call (choose-complete-procedure complete)
                                        '() env)))))
    (else proc)))
(define *name-resolution-failed* (list 'name-resolution-failed))

(define (nearest-name-binding name env)
  (let loop ((frames env))
    (and (pair? frames)
         (let ((object (frame-lookup-entry (car frames) 0 name))
               (type (frame-lookup-entry (car frames) 1 name))
               (proc (frame-lookup-entry (car frames) 2 name)))
           (cond (object (cons 'object (cdr object)))
                 (type (cons 'type (cdr type)))
                 (proc (cons 'proc (cdr proc)))
                 (else (loop (cdr frames))))))))

(define (eval-name name env)
  (let ((nearest (and (symbol? name) (nearest-name-binding name env))))
    (if (and nearest (eq? (car nearest) 'proc))
        (nullary-function-call (lookup-proc name env) env)
  (let ((location (lookup-object name env)))
    (if location
        (location-get location)
        (let ((proc (lookup-proc name env)))
          (if proc
              (nullary-function-call proc env)
              (let ((type (lookup-type name env)))
                (if type
                    type
                    ;; A dotted object name may denote a nested record
                    ;; component (X.R.C) even though only X is bound.
                    (let ((resolved
                           (and (symbol? name)
                                (symbol-last-suffix name)
                                (let ((prefix (package-parent-name name))
                                      (suffix (symbol-last-suffix name)))
                                  (and prefix
                                       (guard (e ((ada-exception-condition? e) (raise e))
                                                 (#t *name-resolution-failed*))
                                         (cons #t
                                               (eval-select
                                                (list 'select
                                                      (list 'name prefix)
                                                      suffix)
                                                env))))))))
                      (cond
                        ((eq? resolved *name-resolution-failed*)
                         (ada-internal-error
                          (string-append
                           "undeclared identifier "
                           (symbol->string name)
                           " in " (display-to-string *current-stmt*))))
                        (resolved (cdr resolved))
                        (else
                         (ada-internal-error
                          (string-append
                           "undeclared identifier "
                           (symbol->string name)
                           " in " (display-to-string *current-stmt*)))))))))))))))
(define (prefixed-prefix-info prefix-value env . expr-arg)
  (cond
    ((container-vector-value? prefix-value)
     (let ((type (container-vector-value-type prefix-value)))
       (and (container-vector-type? type)
            (assq (type-name type) *tagged-type-parents*)
            (list #f type))))
    ((container-cursor-value? prefix-value)
     (let ((type (container-cursor-value-type prefix-value)))
       (and (container-cursor-type? type)
            (assq (type-name type) *tagged-type-parents*)
            (list #f type))))
    ((record-value? prefix-value)
     (let ((type (record-value-type prefix-value)))
       (and (record-type? type)
            (assq (type-name type) *tagged-type-parents*)
            (list #f type))))
    ((access-value? prefix-value)
     (let* ((stored-access-type (access-value-type prefix-value))
            (location-access-type
             (and (pair? expr-arg)
                  (let ((loc (and (location-of-object (car expr-arg) env))))
                    (and loc (location-type loc)))))
            (access-type
             (or stored-access-type
                 (and (access-type? location-access-type)
                      location-access-type)))
            (designated (and access-type
                             (access-type-designated access-type)))
            (value (if (null-access? prefix-value)
                       #f
                       (location-get (access-value-cell prefix-value))))
            (type (cond
                    ((and (record-value? value)
                          (record-type? (record-value-type value)))
                     (record-value-type value))
                    ((record-type? designated) designated)
                    ((class-wide-type? designated)
                     (class-wide-base designated))
                    ((access-type? location-access-type)
                     (let ((ld (access-type-designated
                                location-access-type)))
                       (cond ((record-type? ld) ld)
                             ((class-wide-type? ld)
                              (class-wide-base ld))
                             (else #f))))
                    (else #f))))
       (and type
            (record-type? type)
            (assq (type-name type) *tagged-type-parents*)
            (list #t type))))
    (else #f)))
(define (prefixed-param-base-name param)
  (let ((type (caddr param)))
    (cond
      ((access-type? type)
       (let ((designated (access-type-designated type)))
         (cond
           ((class-wide-type? designated)
            (type-name (class-wide-base designated)))
           ((record-type? designated) (type-name designated))
           (else #f))))
      ((class-wide-type? type)
       (type-name (class-wide-base type)))
      ((record-type? type) (type-name type))
      ((container-vector-type? type) (type-name type))
      ((container-cursor-type? type) (type-name type))
      (else #f))))
(define (prefixed-param-compatible? prefix-type param)
  (let ((base (prefixed-param-base-name param)))
    (and base
         (record-is-covered? prefix-type base)
         (tagged-distance prefix-type base))))
(define (prefixed-same-remaining-profile? q p)
  (let ((qp (procedure-params q))
        (pp (procedure-params p)))
    (and (= (length qp) (length pp))
         (let loop ((qs (cdr qp)) (ps (cdr pp)))
           (cond
             ((null? qs) #t)
             ((eq? (type-name (caddr (car qs)))
                   (type-name (caddr (car ps))))
              (loop (cdr qs) (cdr ps)))
             (else #f)))
         (let ((qr (procedure-return q))
               (pr (procedure-return p)))
           (or (and (not qr) (not pr))
               (and qr pr (eq? (type-name qr) (type-name pr))))))))
(define (prefixed-shadowed? candidate candidates prefix-type)
  (let ((distance (prefixed-param-compatible? prefix-type
                                              (car (procedure-params candidate)))))
    (let loop ((ps candidates))
      (cond
        ((null? ps) #f)
        ((eq? (car ps) candidate) (loop (cdr ps)))
        ((and (prefixed-same-remaining-profile? (car ps) candidate)
              (let ((other-distance
                     (prefixed-param-compatible? prefix-type
                                                 (car (procedure-params (car ps))))))
                (and other-distance distance
                     (< other-distance distance))))
         #t)
        (else (loop (cdr ps)))))))
(define (prefixed-candidate-procedures suffix prefix-type env)
  (let loop ((ps (all-procedures-named suffix env)) (acc '()))
    (cond
      ((null? ps) (reverse acc))
      ((or (not (procedure-value? (car ps)))
           (derived-procedure? (car ps))
           (null? (procedure-params (car ps)))
           (memq (car ps) acc)
           (not (prefixed-param-compatible?
                 prefix-type (car (procedure-params (car ps))))))
       (loop (cdr ps) acc))
      (else (loop (cdr ps) (cons (car ps) acc))))))
(define (prefixed-record-location prefix-expr value env)
  (or (location-of-object prefix-expr env)
      (let ((current value))
        (make-location
         (record-value-type value) #t
         (lambda () current)
         (lambda (new-value) (set! current new-value))))))
(define (prefixed-view-call prefix-expr prefix-value suffix args env)
  (let ((info (prefixed-prefix-info prefix-value env prefix-expr)))
    (and info
         (let* ((is-access? (car info))
                (prefix-type (cadr info))
                (all-candidates
                 (prefixed-candidate-procedures suffix prefix-type env)))
           (and (pair? all-candidates)
                (let* ((candidates
                        (let loop ((ps all-candidates) (acc '()))
                          (cond
                            ((null? ps) (reverse acc))
                            ((prefixed-shadowed? (car ps)
                                                 all-candidates prefix-type)
                             (loop (cdr ps) acc))
                            (else (loop (cdr ps) (cons (car ps) acc))))))
                       (first-kind
                        (if (access-type?
                             (caddr (car (procedure-params (car candidates)))))
                            'access
                            'object)))
                  (when (and is-access? (null-access? prefix-value))
                    (raise-constraint! "dereference of null access"))
                  (let* ((prefix-node
                          (if (eq? first-kind 'access)
                              (if is-access?
                                  (list 'pref-access prefix-value)
                                  (list 'pref-access
                                        (make-access-value
                                         (make-access-type
                                          (fresh-anonymous-type-name)
                                          prefix-type)
                                         (prefixed-record-location
                                          prefix-expr prefix-value env))))
                              (list 'pref-location
                                    (if is-access?
                                        (access-value-cell prefix-value)
                                        (prefixed-record-location
                                         prefix-expr prefix-value env)))))
                         (full-args
                          (cons (list 'pos prefix-node) args))
                         (chosen
                          (select-overload
                           (make-overload-set candidates)
                           full-args env)))
                    (cons 'prefixed
                          (eval-procedure-call chosen full-args env)))))))))
(define (split-last-dotted-symbol name)
  (let* ((text (symbol->string name))
         (length (string-length text)))
    (let loop ((i (- length 1)))
      (cond
        ((< i 0) #f)
        ((char=? (string-ref text i) #\.)
         (cons (string->symbol (substring text 0 i))
               (string->symbol (substring text (+ i 1) length))))
        (else (loop (- i 1)))))))
(define (dotted-symbol-to-expression name)
  (let ((text (symbol->string name)))
    (let loop ((start 0) (parts '()))
      (let ((dot (let scan ((i start))
                   (cond ((>= i (string-length text)) #f)
                         ((char=? (string-ref text i) #\.) i)
                         (else (scan (+ i 1)))))))
        (if dot
            (loop (+ dot 1)
                  (cons (string->symbol (substring text start dot)) parts))
            (let ((all (reverse (cons (string->symbol
                                       (substring text start
                                                  (string-length text)))
                                      parts))))
              (let build ((ps all))
                (if (null? (cdr ps))
                    (list 'name (car ps))
                    (list 'select (build (reverse (cdr (reverse ps))))
                          (car (reverse ps)))))))))))
(define (prefixed-view-bound-procedure target-name env . signature-arg)
  (let ((parts (and (symbol? target-name)
                    (split-last-dotted-symbol target-name))))
    (and parts
         (let* ((base-name (car parts))
                (suffix (cdr parts))
                (prefix-expr (dotted-symbol-to-expression base-name))
                (prefix-value (guard (e (#t 'failed))
                                (eval-expr prefix-expr env))))
           (and (not (eq? prefix-value 'failed))
                (let* ((info (prefixed-prefix-info prefix-value env prefix-expr))
                       (is-access? (and info (car info)))
                       (prefix-type (and info (cadr info)))
                       (all-candidates
                        (and info
                             (prefixed-candidate-procedures
                              suffix prefix-type env))))
                  (and (pair? all-candidates)
                       (let* ((candidates
                               (let loop ((ps all-candidates) (acc '()))
                                 (cond
                                   ((null? ps) (reverse acc))
                                   ((prefixed-shadowed? (car ps)
                                                        all-candidates
                                                        prefix-type)
                                    (loop (cdr ps) acc))
                                   (else (loop (cdr ps)
                                               (cons (car ps) acc))))))
                              (signature (and (pair? signature-arg)
                                              (car signature-arg)))
                              (matching
                               (if signature
                                   (let ((want-params (car signature))
                                         (want-ret (cadr signature)))
                                     (let loop ((ps candidates) (acc '()))
                                       (cond
                                         ((null? ps) (reverse acc))
                                         (else
                                          (let* ((proc (car ps))
                                                 (params
                                                  (procedure-params proc))
                                                 (ret (procedure-return proc))
                                                 (ok-len
                                                  (= (length params)
                                                     (+ 1 (length
                                                           want-params))))
                                                 (ok-ret
                                                  (if want-ret
                                                      (and ret
                                                           (eq? (type-name ret)
                                                                (type-name
                                                                 want-ret)))
                                                      (not ret))))
                                            (if (and ok-len ok-ret)
                                                (loop (cdr ps)
                                                      (cons proc acc))
                                                (loop (cdr ps) acc)))))))
                                   candidates))
                              (target (and (pair? matching)
                                           (car matching))))
                         (and target
                              (begin
                                (when (and is-access?
                                           (null-access? prefix-value))
                                  (raise-constraint!
                                   "dereference of null access"))
                              (let* ((first-param
                                      (car (procedure-params target)))
                                     (first-kind
                                      (if (access-type? (caddr first-param))
                                          'access 'object))
                                     (record-location
                                      (if is-access?
                                          (access-value-cell prefix-value)
                                          (prefixed-record-location
                                           prefix-expr prefix-value env)))
                                     (prefix-node
                                      (if (eq? first-kind 'access)
                                          (if is-access?
                                              (list 'pref-access prefix-value)
                                              (list 'pref-access
                                                    (make-access-value
                                                     (make-access-type
                                                      (fresh-anonymous-type-name)
                                                      prefix-type)
                                                     record-location)))
                                          (list 'pref-location
                                                record-location)))
                                     (wrapper-params
                                      (if signature
                                          (car signature)
                                          (cdr (procedure-params target))))
                                     (wrapper-ret
                                      (if signature
                                          (cadr signature)
                                          (procedure-return target))))
                                (make-procedure
                                 suffix wrapper-params wrapper-ret '()
                                 (list 'prefixed-view-bound
                                       target prefix-node)
                                 env))))))))))))
(define (prefixed-suffix-field? prefix-value suffix)
  (let ((value (cond
                 ((record-value? prefix-value) prefix-value)
                 ((and (access-value? prefix-value)
                       (not (null-access? prefix-value)))
                  (location-get (access-value-cell prefix-value)))
                 (else #f))))
    (and (record-value? value)
         (assq suffix (record-value-fields value))
         #t)))
(define (implicit-dereference-discriminant-for-type type)
  (and (pair? type) (record-type? type)
       (let ((entry (assq (type-name type)
                          *implicit-dereference-discriminants*)))
         (and entry (cdr entry)))))
(define (record-implicit-dereference-location value)
  (let* ((type (and (record-value? value) (record-value-type value)))
         (dname (and type
                     (implicit-dereference-discriminant-for-type type))))
    (if (not dname)
        #f
        (let* ((entry (assq dname (record-value-fields value)))
               (access (and entry (location-get (cdr entry)))))
          (if (not (access-value? access))
              (ada-internal-error
               "implicit dereference discriminant is not an access value")
              (if (null-access? access)
                  (raise-constraint! "dereference of null access")
                  (access-value-cell access)))))))
(define (procedure-may-return-implicit-deref? proc)
  (let ((procs (cond ((procedure-value? proc) (list proc))
                     ((overload-set? proc) (overload-set-procs proc))
                     (else '()))))
    (any (lambda (p)
           (and (procedure-value? p)
                (let ((ret (procedure-return p)))
                  (and ret
                       (record-type? ret)
                       (implicit-dereference-discriminant-for-type ret)
                       #t))))
         procs)))
(define (select-base-with-implicit-deref base member)
  (if (and (record-value? base)
           (not (assq member (record-value-fields base)))
           (implicit-dereference-discriminant-for-type
            (record-value-type base)))
      (let ((loc (record-implicit-dereference-location base)))
        (location-get loc))
      base))
(define (direct-frame-binding frame suffix)
  (let ((object (and (direct-binding? frame 0 suffix)
                     (frame-lookup-entry frame 0 suffix)))
        (type (and (direct-binding? frame 1 suffix)
                   (frame-lookup-entry frame 1 suffix)))
        (proc (and (direct-binding? frame 2 suffix)
                   (frame-lookup-entry frame 2 suffix))))
    (cond (object (cons 'object (cdr object)))
          (type (cons 'type (cdr type)))
          (proc (cons 'proc (cdr proc)))
          (else (cons 'missing #f)))))

(define (subprogram-frame-lookup prefix suffix env)
  ;; Find the nearest activation frame of subprogram PREFIX and look up
  ;; SUFFIX specifically among declarations directly made in that frame,
  ;; avoiding use-visible names and nearer homographs in nested subprograms.
  (let loop ((frames env))
    (if (not (pair? frames))
        'not-found
        (let ((entry (frame-lookup-entry (car frames) 0 '$subprogram-name)))
          (if entry
              (let ((name (location-get (cdr entry))))
                (if (or (eq? name prefix)
                        (eq? (subprogram-instance-origin name) prefix))
                    (direct-frame-binding (car frames) suffix)
                    (loop (cdr frames))))
              (loop (cdr frames)))))))
(define (own-expanded-name full env)
  ;; Inside a subprogram M, M.X denotes the declaration X of M when X is
  ;; visible, not a recursive call of a nullary M.
  (let* ((suffix (symbol-last-suffix full))
         (prefix (and suffix (package-parent-name full)))
         (on-stack?
          (lambda (name)
            (let loop ((stack *call-stack*))
              (cond ((null? stack) #f)
                    ((eq? name
                          (or (subprogram-instance-origin (car stack))
                              (car stack)))
                     #t)
                    (else (loop (cdr stack))))))))
    (and suffix
         (symbol? prefix)
         (on-stack? prefix)
         (let ((frame-location (subprogram-frame-lookup prefix suffix env)))
           (cond
             ((eq? frame-location 'not-found)
              (let ((location (lookup-object suffix env)))
                (cond
                  (location (cons #t (location-get location)))
                  ((lookup-proc suffix env)
                   (cons #t (nullary-function-call (lookup-proc suffix env) env)))
                  ((lookup-type suffix env)
                   (cons #t (lookup-type suffix env)))
                  (else #f))))
             ((eq? (car frame-location) 'object)
              (cons #t (location-get (cdr frame-location))))
             ((eq? (car frame-location) 'type)
              (cons #t (cdr frame-location)))
             ((eq? (car frame-location) 'proc)
              (cons #t (nullary-function-call (cdr frame-location) env)))
             (else (cons 'missing #f)))))))

(define (eval-select expr env)
  (let ((full (dotted-name expr)))
    (if full
        (let ((location (lookup-object full env)))
          (cond
            (location (location-get location))
            ((lookup-proc full env)
             (nullary-function-call (lookup-proc full env) env))
            ((lookup-type full env) (lookup-type full env))
            (else
             (let ((own (own-expanded-name full env)))
               (if own
                   (if (eq? (car own) 'missing)
                       (ada-internal-error
                        (string-append "cannot resolve expanded name "
                                       (symbol->string full)))
                       (cdr own))
             (let* ((raw-base (guard (e ((ada-exception-condition? e)
                                        (raise e))
                                       (#t 'failed))
                                (eval-expr (cadr expr) env)))
                    (base (if (record-value? raw-base)
                              (select-base-with-implicit-deref
                               raw-base (caddr expr))
                              raw-base)))
               (if (or (eq? base 'failed)
                       (procedure-value? base)
                       (builtin? base)
                       (overload-set? base)
                       (task-value? base)
                       (task-type? base))
                   (let* ((suffix (symbol-last-suffix full))
                          (location (and suffix (lookup-object suffix env)))
                          (proc (and suffix (not location)
                                     (lookup-proc suffix env))))
                     (cond
                       (location (location-get location))
                       (proc (nullary-function-call proc env))
                       (else
                        (ada-internal-error
                         (string-append "cannot resolve expanded name "
                                        (symbol->string full))))))
                   (let ((prefixed
                          (and (pair? expr)
                               (eq? (car expr) 'select)
                               (not (prefixed-suffix-field?
                                     base (caddr expr)))
                               (prefixed-view-call
                                (cadr expr) base (caddr expr) '() env))))
                     (if prefixed
                         (cdr prefixed)
                         (cond
                           ((protected-value? base)
                            (protected-select base (caddr expr) env))
                           ((access-value? base)
                            (let ((target (dereference-access base)))
                              (cond
                                ((eq? (caddr expr) 'all) target)
                                ((protected-value? target)
                                 (protected-select target (caddr expr) env))
                                ((record-value? target)
                                 (location-get
                                  (record-field-location target (caddr expr))))
                                (else
                                 (ada-internal-error
                                  "access target has no such component")))))
                           ((record-value? base)
                            (location-get
                             (record-field-location base (caddr expr))))
                           (else
                            (ada-internal-error
                             (string-append "cannot select component "
                                            (symbol->string
                                             (caddr expr)))))))))))))))
        (let* ((prefix-expr (cadr expr))
               (raw-base (eval-expr prefix-expr env))
               (base (if (record-value? raw-base)
                         (select-base-with-implicit-deref
                          raw-base (caddr expr))
                         raw-base))
               (prefixed
                (and (pair? expr)
                     (eq? (car expr) 'select)
                     (not (prefixed-suffix-field? base (caddr expr)))
                     (prefixed-view-call
                      prefix-expr base (caddr expr) '() env))))
          (if prefixed
              (cdr prefixed)
              (cond
                ((protected-value? base)
                 (protected-select base (caddr expr) env))
                ((access-value? base)
                 (let ((target (dereference-access base)))
                   (cond
                     ((eq? (caddr expr) 'all) target)
                     ((protected-value? target)
                      (protected-select target (caddr expr) env))
                     ((record-value? target)
                      (location-get
                       (record-field-location target (caddr expr))))
                     (else
                      (ada-internal-error
                       "access target has no such component")))))
                ((record-value? base)
                 (location-get (record-field-location base (caddr expr))))
                (else
                 (ada-internal-error
                  "selection requires a record value"))))))))

))
