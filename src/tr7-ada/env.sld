;;; Frames, namespaces, name lookup, package aliases and definition helpers.
(define-library (tr7-ada env)
  (export
    make-frame
    frame-slot
    frame-set-slot!
    frame-lookup-entry
    nearest-name-kind
    frame-lookup-type
    hide-procedure!
    procedure-hidden?
    mark-hidden!
    hidden-name?
    program-qualified-suffix
    symbol-last-suffix
    inherited-child-name
    expand-package-alias
    lookup-binding
    lookup-object
    lookup-type
    lookup-proc-local
    qualified-symbol?
    lookup-proc
    procedure-profile-matches?
    procedure-same-profile?
    define-in-frame!
    snapshot-env-frame
    direct-binding?
    define-object!
    define-type!
    define-proc!
    replace-proc!
    find-package-frame
    register-package-frame!
    remove-qualified-bindings!
    mirror-package!
    package-parent-name
    package-scope-env
    visible-procedure-binding
    import-visible-binding!
    import-package!
    apply-use-clauses!)
  (import
          (scheme base)
          (scheme char)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error caddr package-parent-name string-prefix?)
          (only (tr7-ada state) *hidden-procedures* *main-program-name* *package-aliases* *package-frames* *private-scope* *type-qualified-names* *user-operator-defined?* state-set-hidden-procedures! state-set-package-frames! state-set-type-qualified-names! state-set-user-operator-defined-p!)
          (only (tr7-ada values) builtin? location-get make-overload-set overload-set-procs overload-set? procedure-params procedure-return procedure-value? same-procedure-binding? symbol-append type-name)
          (only (tr7-ada types) access-type-designated access-type? profile-type-compatible?)
          )
  (begin

;; A frame is #(objects types procedures hidden caches... counts...).
;; The three name spaces remain alists for ordered iteration/mirroring, but
;; large frames get lazy O(1) hash indexes for lookups.  Counts are maintained
;; incrementally so lookup does not scan the alist just to pick the strategy.
(define frame-hash-threshold 12)
(define (make-frame)
  ;; Slots 0-2: objects/types/procedures; 3: hidden names; 4-6: lazy hash
  ;; indexes; 7-9: counts; 10: direct declarations as (NAMESPACE . NAME).
  (vector '() '() '() '() #f #f #f 0 0 0 '()))

(define (direct-binding? frame namespace name)
  (and (member (cons namespace name) (vector-ref frame 10)) #t))

(define (mark-direct-binding! frame namespace name)
  (let ((key (cons namespace name)))
    (unless (member key (vector-ref frame 10))
      (vector-set! frame 10 (cons key (vector-ref frame 10))))))
(define (frame-has-imported-bindings? frame)
  (let ((direct (vector-ref frame 10)))
    (let namespace-loop ((namespace 0))
      (if (> namespace 2)
          #f
          (let scan ((entries (vector-ref frame namespace)))
            (cond ((null? entries) (namespace-loop (+ namespace 1)))
                  ((member (cons namespace (caar entries)) direct)
                   (scan (cdr entries)))
                  (else #t)))))))

(define (snapshot-env-frame env)
  (if (not (pair? env))
      env
      (let ((frame (car env)))
        (if (not (frame-has-imported-bindings? frame))
            env
            (let ((copy (make-frame)))
              (vector-set! copy 0 (vector-ref frame 0))
              (vector-set! copy 1 (vector-ref frame 1))
              (vector-set! copy 2 (vector-ref frame 2))
              (vector-set! copy 3 (vector-ref frame 3))
              (vector-set! copy 7 (vector-ref frame 7))
              (vector-set! copy 8 (vector-ref frame 8))
              (vector-set! copy 9 (vector-ref frame 9))
              (vector-set! copy 10 (vector-ref frame 10))
              (cons copy (cdr env)))))))

(define (frame-slot frame index) (vector-ref frame index))
(define (frame-set-slot! frame index value . count-arg)
  (vector-set! frame index value)
  (when (< index 3)
    (vector-set! frame (+ 4 index) #f)
    (vector-set! frame (+ 7 index)
                 (if (pair? count-arg) (car count-arg) (length value)))))
(define (frame-index-for frame namespace slot)
  (let ((cached (vector-ref frame (+ 4 namespace))))
    (if cached
        cached
        (let ((table (make-hash-table eq?)))
          ;; Slot lists are newest-first, so the first entry seen for a name is
          ;; the newest one; keep it if a legacy duplicate remains in the alist.
          (for-each (lambda (entry)
                      (unless (hash-table-exists? table (car entry))
                        (hash-table-set! table (car entry) entry)))
                    slot)
          (vector-set! frame (+ 4 namespace) table)
          table))))
(define (frame-lookup-entry frame namespace name)
  (if (> (vector-ref frame (+ 7 namespace)) frame-hash-threshold)
      (let ((slot (frame-slot frame namespace)))
        (hash-table-ref/default (frame-index-for frame namespace slot)
                                name #f))
      (assq name (frame-slot frame namespace))))

(define (nearest-name-kind name env)
  ;; Kind of the nearest declaration of NAME across all namespaces.
  (let loop ((frames env))
    (and (pair? frames)
         (cond ((frame-lookup-entry (car frames) 0 name) 'object)
               ((frame-lookup-entry (car frames) 1 name) 'type)
               ((frame-lookup-entry (car frames) 2 name) 'proc)
               (else (loop (cdr frames)))))))

(define (frame-lookup-type frame name)
  (let ((entry (frame-lookup-entry frame 1 name)))
    (and entry (cdr entry))))

(define (hide-procedure! proc)
  (unless (memq proc *hidden-procedures*)
    (state-set-hidden-procedures! (cons proc *hidden-procedures*))))

(define (procedure-hidden? proc)
  (and (memq proc *hidden-procedures*) #t))

(define (mark-hidden! frame namespace name)
  (let* ((hidden (vector-ref frame 3))
         (entry (assv namespace hidden)))
    (if entry
        (unless (memq name (cdr entry))
          (set-cdr! entry (cons name (cdr entry))))
        (vector-set! frame 3
                     (cons (cons namespace (list name)) hidden)))))

(define (hidden-name? frame namespace name)
  (let ((entry (assv namespace (vector-ref frame 3))))
    (and entry (memq name (cdr entry)) #t)))


(define (program-qualified-suffix name)
  (and (symbol? name) *main-program-name*
       (let* ((prefix (string-append
                       (symbol->string *main-program-name*) "."))
              (text (symbol->string name)))
         (and (string-prefix? prefix text)
              (> (string-length text) (string-length prefix))
              (string->symbol
               (substring text (string-length prefix)
                          (string-length text)))))))

(define (symbol-last-suffix name)
  (and (symbol? name)
       (let* ((text (symbol->string name))
              (last (let loop ((i (- (string-length text) 1)))
                      (and (>= i 0)
                           (if (char=? (string-ref text i) #\.) i
                               (loop (- i 1)))))))
         (and last
              (< (+ last 1) (string-length text))
              (string->symbol
               (substring text (+ last 1) (string-length text)))))))

(define (inherited-child-name name)
  (and (symbol? name)
       (let* ((text (symbol->string name))
              (last (let loop ((i (- (string-length text) 1)))
                      (and (>= i 0)
                           (if (char=? (string-ref text i) #\.) i
                               (loop (- i 1))))))
              (prev (and last
                         (let loop ((i (- last 1)))
                           (and (>= i 0)
                                (if (char=? (string-ref text i) #\.) i
                                    (loop (- i 1))))))))
         (and prev
              (string->symbol
               (string-append (substring text 0 prev)
                              "." (substring text (+ last 1)
                                             (string-length text))))))))

(define (expand-package-alias name)
  (and (symbol? name)
       (let* ((text (symbol->string name))
              (dot (let loop ((i 0))
                     (cond ((>= i (string-length text)) #f)
                           ((char=? (string-ref text i) #\.) i)
                           (else (loop (+ i 1)))))))
         (if dot
             (let* ((prefix (string->symbol (substring text 0 dot)))
                    (entry (assq prefix *package-aliases*)))
               (and entry
                    (string->symbol
                     (string-append
                      (symbol->string (cdr entry))
                      (substring text dot (string-length text))))))
             (let ((entry (assq name *package-aliases*)))
               (and entry (cdr entry)))))))

(define (lookup-binding name env namespace)
  (let loop ((frames env))
    (if (null? frames)
        (let ((expanded (expand-package-alias name)))
          (if expanded
              (lookup-binding expanded env namespace)
              (let* ((text (and (symbol? name) (symbol->string name)))
                     (standard-short
                      (and text
                           (string-prefix? "standard." text)
                           (> (string-length text) 9)
                           (not (or (lookup-binding 'standard env 0)
                                    (lookup-binding 'standard env 1)
                                    (lookup-binding 'standard env 2)))
                           (string->symbol
                            (substring text 9 (string-length text))))))
                (if standard-short
                    ;; STANDARD.NAME bypasses local homographs and denotes
                    ;; the predefined Standard declaration in the root frame.
                    (let loop ((frames env))
                      (if (or (null? frames) (null? (cdr frames)))
                          (let ((entry (and (pair? frames)
                                            (frame-lookup-entry
                                             (car frames) namespace
                                             standard-short))))
                            (and entry (cdr entry)))
                          (loop (cdr frames))))
                    (let ((program-short (program-qualified-suffix name)))
                (if program-short
                    ;; An expanded name using the main program name denotes
                    ;; that program's declarative region, not the nearest
                    ;; local homograph.
                    (let* ((reversed (reverse env))
                           (root (and (pair? (cdr reversed))
                                      (cadr reversed)))
                           (entry (and root
                                       (frame-lookup-entry
                                        root namespace program-short))))
                      (and entry (cdr entry)))
                    (let ((short (inherited-child-name name)))
                      (and short (lookup-binding short env namespace)))))))))
        (let ((entry (frame-lookup-entry (car frames) namespace name)))
          (if entry
              (cdr entry)
              (loop (cdr frames)))))))

(define (lookup-object name env) (lookup-binding name env 0))
(define (lookup-type name env) (lookup-binding name env 1))
(define (lookup-proc-local name env)
  (lookup-binding name env 2))
(define (qualified-symbol? name)
  (and (symbol? name)
       (let ((text (symbol->string name)))
         (let loop ((i 0))
           (and (< i (string-length text))
                (or (char=? (string-ref text i) #\.)
                    (loop (+ i 1))))))))

(define (lookup-proc name env)
  (let ((qualified? (qualified-symbol? name)))
    (let loop ((frames env) (acc '()))
      (if (null? frames)
          (cond ((null? acc)
                 (let ((expanded (expand-package-alias name)))
                   (or (and expanded (lookup-proc expanded env))
                       (let ((short (or (program-qualified-suffix name)
                                        (inherited-child-name name))))
                         (and short (lookup-proc short env))))))
                ((null? (cdr acc)) (car acc))
                (else (make-overload-set acc)))
          (let ((entry (frame-lookup-entry (car frames) 2 name)))
            (if entry
                (let ((value (cdr entry)))
                  (if qualified?
                      value
                      (loop (cdr frames)
                            (let ((new (if (overload-set? value)
                                           (overload-set-procs value)
                                           (list value))))
                              (let add ((xs new) (acc acc))
                                (cond ((null? xs) acc)
                                      ((let loop ((ys acc))
                                         (cond ((null? ys) #f)
                                               ((same-procedure-binding?
                                                 (car xs) (car ys)) #t)
                                               (else (loop (cdr ys)))))
                                       (add (cdr xs) acc))
                                      (else
                                       (add (cdr xs)
                                            (cons (car xs) acc)))))))))
                (loop (cdr frames) acc)))))))

(define (anonymous-profile-type-name? name)
  (and (symbol? name)
       (string-prefix? "anonymous-" (symbol->string name))))

(define (same-profile-type? a b)
  (profile-type-compatible? a b))

(define (procedure-profile-matches? proc params ret)
  (and (= (length (procedure-params proc)) (length params))
       (let loop ((old (procedure-params proc)) (new params))
         (cond ((null? old) #t)
               ((same-profile-type? (caddr (car old))
                                    (caddr (car new)))
                (loop (cdr old) (cdr new)))
               (else #f)))
       (let ((old-ret (procedure-return proc)))
         (or (and (not old-ret) (not ret))
             (and old-ret ret
                  (same-profile-type? old-ret ret))))))

(define (procedure-same-profile? a b)
  (and (procedure-value? a) (procedure-value? b)
       (= (length (procedure-params a)) (length (procedure-params b)))
       (let ((ra (procedure-return a)) (rb (procedure-return b)))
         (or (and (not ra) (not rb))
             (and ra rb (same-profile-type? ra rb))))
       (let loop ((pa (procedure-params a)) (pb (procedure-params b)))
         (cond ((null? pa) #t)
               ((and (same-profile-type? (caddr (car pa))
                                         (caddr (car pb)))
                     (eq? (cadr (car pa)) (cadr (car pb))))
                (loop (cdr pa) (cdr pb)))
               (else #f)))))

(define (without-name name slot)
  (let loop ((s slot) (acc '()))
    (cond ((null? s) (reverse acc))
          ((eq? (caar s) name) (loop (cdr s) acc))
          (else (loop (cdr s) (cons (car s) acc))))))

(define *importing-binding?* #f)

(define (define-in-frame! frame namespace name value . preserve-arg)
  (unless (and (exact-integer? namespace)
               (<= 0 namespace)
               (< namespace 3))
    (ada-internal-error "define-in-frame!: namespace out of range"))
  (let* ((preserve? (and (pair? preserve-arg) (car preserve-arg)))
         (slot (frame-slot frame namespace))
         (entry (assq name slot))
         (index (vector-ref frame (+ 4 namespace)))
         (private-proc (and *private-scope* (= namespace 2))))
    (when (and *private-scope* (not entry))
      (mark-hidden! frame namespace name))
    (when private-proc
      (for-each hide-procedure!
                (if (overload-set? value)
                    (overload-set-procs value)
                    (list value))))
    (if (and entry
             (or (procedure-value? (cdr entry)) (overload-set? (cdr entry)))
             (or (procedure-value? value) (overload-set? value)))
        (let* ((existing (cdr entry))
               (new-procs (if (overload-set? value)
                              (overload-set-procs value)
                              (list value)))
               (old-procs (if (overload-set? existing)
                              (overload-set-procs existing)
                              (list existing)))
               (procs (append
                       (let loop ((ps old-procs) (acc '()))
                         (cond
                           ((null? ps) (reverse acc))
                           ((and (not preserve?)
                                 (not (and private-proc entry))
                                 (procedure-value? (car ps))
                                 (let same-new? ((ns new-procs))
                                   (cond ((null? ns) #f)
                                         ((and (procedure-value? (car ns))
                                               (procedure-same-profile?
                                                (car ps) (car ns)))
                                          #t)
                                         (else (same-new? (cdr ns))))))
                            (loop (cdr ps) acc))
                           (else (loop (cdr ps) (cons (car ps) acc)))))
                       new-procs))
               (combined (make-overload-set procs))
               (new-entry (cons name combined)))
          (vector-set! frame namespace
                       (cons new-entry (without-name name slot)))
          (when index
            (hash-table-set! index name new-entry))
          (unless *importing-binding?*
            (mark-direct-binding! frame namespace name))
          combined)
        (let ((new-entry (cons name value)))
          ;; A brand-new name can be prepended; an existing one is replaced.
          (vector-set! frame namespace
                       (if entry
                           (cons new-entry (without-name name slot))
                           (cons new-entry slot)))
          (unless entry
            (vector-set! frame (+ 7 namespace)
                         (+ 1 (vector-ref frame (+ 7 namespace)))))
          (when index
            (hash-table-set! index name new-entry))
          (unless *importing-binding?*
            (mark-direct-binding! frame namespace name))
          value))))

(define (define-object! name location env)
  (define-in-frame! (car env) 0 name location))
(define (define-type! name descriptor env)
  (define-in-frame! (car env) 1 name descriptor))
(define (define-proc! name closure env)
  (when (and (memq name '(= /= < <= > >= + - * / ** & and or xor not
                         abs mod rem))
             (or (procedure-value? closure) (overload-set? closure)))
    (state-set-user-operator-defined-p! #t))
  (define-in-frame! (car env) 2 name closure))


(define (package-frame-canonical-name frame)
  ;; Source package frames carry their canonical hierarchical name in a
  ;; private object binding.  Fall back to a registered name for predefined
  ;; or instantiated frames that predate the binding.
  (let ((entry (frame-lookup-entry frame 0 '$package-name)))
    (if entry
        (location-get (cdr entry))
        (let loop ((frames *package-frames*))
          (cond ((null? frames) #f)
                ((eq? (cdar frames) frame) (caar frames))
                (else (loop (cdr frames))))))))

(define (replace-proc! name closure env)
  ;; Replace a library-level subprogram binding (recompilation semantics)
  ;; instead of adding another overload.
  (let* ((frame (car env))
         (slot (frame-slot frame 2))
         (new-slot
          (let loop ((s slot) (acc '()))
            (cond ((null? s) (reverse acc))
                  ((eq? (caar s) name) (loop (cdr s) acc))
                  (else (loop (cdr s) (cons (car s) acc)))))))
    (frame-set-slot! frame 2 new-slot (length new-slot))
    (define-proc! name closure env)))

(define (find-package-frame name)
  (let* ((name (or (expand-package-alias name) name))
         (entry (assq name *package-frames*)))
    (if entry
        (cdr entry)
        ;; Resolve Parent.Child by resolving Parent to its frame and then
        ;; looking up the child under Parent's canonical hierarchical name.
        ;; This does not allow an unrelated package to match by leaf suffix.
        (let ((parent (package-parent-name name))
              (suffix (symbol-last-suffix name)))
          (and parent suffix
               (let* ((parent-frame (find-package-frame parent))
                      (parent-name (and parent-frame
                                        (package-frame-canonical-name
                                         parent-frame)))
                      (child-name
                       (and (symbol? parent-name)
                            (string->symbol
                             (string-append
                              (symbol->string parent-name) "."
                              (symbol->string suffix))))))
                 (and child-name
                      (let ((child-entry (assq child-name *package-frames*)))
                        (and child-entry (cdr child-entry))))))))))

(define (register-package-frame! name frame)
  (state-set-package-frames! (cons (cons name frame) *package-frames*)))

(define (remove-qualified-bindings! frame prefix)
  (let ((text (string-append (symbol->string prefix) ".")))
    (let loop ((namespace 0))
      (when (< namespace 3)
        (let ((new-slot
               (let loop ((s (frame-slot frame namespace)) (acc '()))
                 (cond ((null? s) (reverse acc))
                       ((and (symbol? (caar s))
                             (string-prefix? text (symbol->string (caar s))))
                        (loop (cdr s) acc))
                       (else (loop (cdr s) (cons (car s) acc)))))))
          (frame-set-slot! frame namespace new-slot (length new-slot)))
        (loop (+ namespace 1))))))

(define (mirror-package! package-name frame env)
  (let loop ((namespace 0))
    (when (< namespace 3)
      (for-each
       (lambda (entry)
         (when (and (= namespace 1)
                    (not (assq (cdr entry) *type-qualified-names*)))
           (state-set-type-qualified-names! (cons (cons (cdr entry)
                             (symbol->string
                              (symbol-append package-name "." (car entry))))
                       *type-qualified-names*)))
         (import-visible-binding!
          (car env) namespace
          (symbol-append package-name "." (car entry))
          (cdr entry) frame))
       (reverse (frame-slot frame namespace)))
      (loop (+ namespace 1)))))

(define (package-scope-env frame name env)
  (let loop ((parent (package-parent-name name)) (acc '()))
    (if parent
        (let ((parent-frame (find-package-frame parent)))
          (loop (package-parent-name parent)
                (if parent-frame
                    (append acc (list parent-frame))
                    acc)))
        (append (cons frame acc) env))))

(define (visible-procedure-binding value)
  (if (overload-set? value)
      (let ((visible
             (let loop ((ps (overload-set-procs value)) (acc '()))
               (cond ((null? ps) (reverse acc))
                     ((procedure-hidden? (car ps)) (loop (cdr ps) acc))
                     (else (loop (cdr ps) (cons (car ps) acc)))))))
        (cond ((null? visible) #f)
              ((null? (cdr visible)) (car visible))
              (else (make-overload-set visible))))
      (and (not (procedure-hidden? value)) value)))

(define (same-formal-parameter-names? a b)
  (let loop ((pa (procedure-params a)) (pb (procedure-params b)))
    (cond ((and (null? pa) (null? pb)) #t)
          ((or (null? pa) (null? pb)) #f)
          ((eq? (caar pa) (caar pb)) (loop (cdr pa) (cdr pb)))
          (else #f))))
(define (preserve-homograph-binding? visible old-procs)
  (let loop ((ps old-procs))
    (cond ((null? ps) #f)
          ((and (procedure-value? (car ps))
                (procedure-same-profile? visible (car ps))
                (not (same-formal-parameter-names? visible (car ps))))
           #t)
          (else (loop (cdr ps))))))
(define (direct-procedure-homograph? target-frame name visible)
  (and (procedure-value? visible)
       (direct-binding? target-frame 2 name)
       (let ((entry (frame-lookup-entry target-frame 2 name)))
         (and entry
              (let loop ((procs (if (overload-set? (cdr entry))
                                    (overload-set-procs (cdr entry))
                                    (list (cdr entry)))))
                (cond ((null? procs) #f)
                      ((and (procedure-value? (car procs))
                            (procedure-same-profile? visible (car procs)))
                       #t)
                      (else (loop (cdr procs)))))))))

(define (import-visible-binding-core! target-frame namespace name value source-frame
                                 . combine-builtins)
  (if (hidden-name? source-frame namespace name)
      #f
      (let ((visible (if (= namespace 2)
                         (visible-procedure-binding value)
                         value)))
        (when (and visible
                   (not (and (= namespace 2)
                             (direct-procedure-homograph?
                              target-frame name visible)))
                   (or (= namespace 2)
                       (not (direct-binding? target-frame
                                             namespace name))))
          (if (and (pair? combine-builtins) (car combine-builtins)
                   (= namespace 2)
                   (builtin? visible))
              (let ((entry (frame-lookup-entry target-frame namespace name)))
                (if (and entry
                         (or (builtin? (cdr entry))
                             (overload-set? (cdr entry))))
                    (let* ((old (cdr entry))
                           (procs (append
                                   (if (overload-set? old)
                                       (overload-set-procs old)
                                       (list old))
                                   (list visible))))
                      (define-in-frame! target-frame namespace name
                                        (make-overload-set procs)))
                    (define-in-frame! target-frame namespace name visible)))
              (let ((entry (frame-lookup-entry target-frame namespace name)))
                (if (and (pair? combine-builtins) (car combine-builtins)
                         (= namespace 2)
                         (procedure-value? visible)
                         entry
                         (or (procedure-value? (cdr entry))
                             (overload-set? (cdr entry)))
                         (let* ((old (cdr entry))
                                (old-procs (if (overload-set? old)
                                               (overload-set-procs old)
                                               (list old))))
                           (preserve-homograph-binding? visible old-procs)))
                    (let* ((old (cdr entry))
                           (old-procs (if (overload-set? old)
                                          (overload-set-procs old)
                                          (list old))))
                      (unless (let loop ((ps old-procs))
                                (cond ((null? ps) #f)
                                      ((same-procedure-binding? visible (car ps)) #t)
                                      (else (loop (cdr ps)))))
                        (define-in-frame! target-frame namespace name visible #t)))
                    (define-in-frame! target-frame namespace name visible))))))))

(define (import-visible-binding! target-frame namespace name value source-frame
                                  . combine-builtins)
  (let ((saved *importing-binding?*))
    (set! *importing-binding?* #t)
    (guard (e (#t (set! *importing-binding?* saved) (raise e)))
      (let ((result
             (apply import-visible-binding-core!
                    target-frame namespace name value source-frame
                    combine-builtins)))
        (set! *importing-binding?* saved)
        result))))

(define (import-package! package-name target-frame env)
  (let ((source-frame (find-package-frame package-name)))
    (cond
      ((not source-frame)
       (if (not (or (string-prefix? "ada." (symbol->string package-name))
                    (eq? package-name 'system)
                    (eq? package-name 'ada)))
           (ada-internal-error
            (string-append "use of unknown package "
                           (symbol->string package-name)))))
      (else
       (let loop ((namespace 0))
         (when (< namespace 3)
           (for-each
            (lambda (entry)
              (import-visible-binding! target-frame namespace
                                      (car entry) (cdr entry)
                                      source-frame #t))
            (reverse (frame-slot source-frame namespace)))
           (loop (+ namespace 1))))))))

(define (apply-use-clauses! clauses target-frame env)
  (for-each
   (lambda (clause)
     (when (eq? (car clause) 'use-clause)
       (import-package! (cadr clause) target-frame env)))
   clauses))

))
