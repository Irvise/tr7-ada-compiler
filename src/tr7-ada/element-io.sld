;;; Direct_IO and Sequential_IO predefined generic packages.
;;;
;;; Each instance gets its own frame holding File_Type, File_Mode, the eight
;;; standard IO exceptions and the file-management/element operations.  Files
;;; created by a program live in a per-run registry keyed by external name; a
;;; File_Type value is a record whose Entry component points at the registry
;;; entry, so closing a file keeps it available for a later Open by name.
(define-library (tr7-ada element-io)
  (export install-element-io-package! reset-element-io-registry!)
  (import
          (scheme base)
          (only (tr7-ada util) ada-internal-error caddr)
          (only (tr7-ada values) builtin location-get location-set! location-type
                make-cell make-procedure max-integer predefined-exception
                raise-constraint! symbol-append type-name)
          (only (tr7-ada types) access-value-cell access-value? array-type?
                array-type-dims dim-unbounded? enum-value-index
                make-access-type make-access-value make-enum-type make-enum-value
                make-record-type make-scalar-type null-access null-access?
                record-field-location record-value? string-high string-type?)
          (only (tr7-ada env) define-object! define-proc! define-type! lookup-type)
          (only (tr7-ada runtime-values) copy-value require-type)
          (only (tr7-ada evaluator-defaults) default-value)
          )
  (begin

;;; Per-run registry of files as (kind name entry) triples.
(define *element-io-files* '())

(define (reset-element-io-registry!)
  (set! *element-io-files* '()))

;;; Registry items are #(kind name entry).
(define (make-registry-item kind name entry)
  (vector 'element-io-registry kind name entry))
(define (registry-item-kind item) (vector-ref item 1))
(define (registry-item-name item) (vector-ref item 2))
(define (registry-item-entry item) (vector-ref item 3))

(define (registry-find kind name)
  (let loop ((files *element-io-files*))
    (cond ((null? files) #f)
          ((and (eq? (registry-item-kind (car files)) kind)
                (string=? (registry-item-name (car files)) name))
           (registry-item-entry (car files)))
          (else (loop (cdr files))))))

(define (registry-set! kind name entry)
  (set! *element-io-files*
        (cons (make-registry-item kind name entry)
              (let loop ((files *element-io-files*))
                (cond ((null? files) '())
                      ((and (eq? (registry-item-kind (car files)) kind)
                            (string=? (registry-item-name (car files)) name))
                       (cdr files))
                      (else (cons (car files) (loop (cdr files)))))))))

(define (registry-delete! kind name)
  (set! *element-io-files*
        (let loop ((files *element-io-files*) (acc '()))
          (cond ((null? files) (reverse acc))
                ((and (eq? (registry-item-kind (car files)) kind)
                      (string=? (registry-item-name (car files)) name))
                 (loop (cdr files) acc))
                (else (loop (cdr files) (cons (car files) acc)))))))

;;; Entry layout:
;;;   #(tag kind element-type name form mode open elements count index)
(define (make-element-file kind element-type name form mode open?)
  (vector 'element-io-file kind element-type name form mode open?
          (make-vector 0) 0 1))

(define (element-file? value)
  (and (vector? value) (eq? (vector-ref value 0) 'element-io-file)))

(define (element-file-element-type file) (vector-ref file 2))
(define (element-file-name file) (vector-ref file 3))
(define (element-file-form file) (vector-ref file 4))
(define (element-file-mode file) (vector-ref file 5))
(define (element-file-open? file) (vector-ref file 6))
(define (element-file-elements file) (vector-ref file 7))
(define (element-file-count file) (vector-ref file 8))
(define (element-file-index file) (vector-ref file 9))
(define (element-file-capacity file) (vector-length (vector-ref file 7)))
(define (element-file-set-form! file value) (vector-set! file 4 value))
(define (element-file-set-mode! file value) (vector-set! file 5 value))
(define (element-file-set-open! file value) (vector-set! file 6 value))
(define (element-file-set-elements! file value) (vector-set! file 7 value))
(define (element-file-set-count! file value) (vector-set! file 8 value))
(define (element-file-set-index! file value) (vector-set! file 9 value))

;;; File_Type is a record with one access component holding the entry.
(define (file-record-entry record)
  (let* ((location (record-field-location record 'entry))
         (access (location-get location)))
    (and (access-value? access)
         (not (null-access? access))
         (let ((cell (access-value-cell access)))
           (and cell (location-get cell))))))

(define (file-record-set-entry! record entry)
  (let ((location (record-field-location record 'entry)))
    (location-set!
     location
     (if entry
         (make-access-value (location-type location)
                            (make-cell (location-type location) #t entry))
         (null-access)))))

(define (raise-io-error name message)
  (raise (list 'ada-exception (predefined-exception name) message)))

(define (require-open-file file where)
  (let ((entry (and (record-value? file)
                    (guard (e (#t #f)) (file-record-entry file)))))
    (if (and entry (element-file? entry) (element-file-open? entry))
        entry
        (raise-io-error 'status_error
                        (string-append where ": file is not open")))))

;;; Element storage.
(define (element-file-ensure-capacity! file needed element-type)
  (let ((capacity (element-file-capacity file)))
    (when (> needed capacity)
      (let* ((new-capacity (let loop ((c (max 4 capacity)))
                             (if (>= c needed) c (loop (* c 2)))))
             (old (element-file-elements file))
             (new (make-vector new-capacity #f)))
        (let loop ((i 0))
          (when (< i capacity)
            (vector-set! new i (vector-ref old i))
            (loop (+ i 1))))
        (let loop ((i capacity))
          (when (< i new-capacity)
            (vector-set! new i (default-value element-type))
            (loop (+ i 1))))
        (element-file-set-elements! file new)))))

(define (element-file-element file index)
  (vector-ref (element-file-elements file) (- index 1)))

(define (element-file-set-element! file index value)
  (vector-set! (element-file-elements file) (- index 1) value))

;;; File management operations.
(define (element-io-create! kind element-type file mode name form)
  (unless (record-value? file)
    (ada-internal-error "Create: File is not a File_Type"))
  (let ((current (and (record-value? file)
                      (guard (e (#t #f)) (file-record-entry file)))))
    (when (and current (element-file-open? current))
      (raise-io-error 'status_error "Create: file is already open")))
  (let* ((name (if (string? name) name ""))
         (form (if (string? form) form ""))
         (mode-index (if mode (enum-value-index mode)
                                    (if (eq? kind 'direct) 1 2)))
         (existing (registry-find kind name)))
    (when (and existing (element-file-open? existing))
      (raise-io-error 'use_error
                      "Create: an open file has the same external name"))
    (let ((entry (make-element-file kind element-type name form mode-index #t)))
      (registry-set! kind name entry)
      (file-record-set-entry! file entry)
      #f)))

(define (element-io-open! kind element-type file mode name form)
  (unless (record-value? file)
    (ada-internal-error "Open: File is not a File_Type"))
  (let ((current (and (record-value? file)
                      (guard (e (#t #f)) (file-record-entry file)))))
    (when (and current (element-file-open? current))
      (raise-io-error 'status_error "Open: file is already open")))
  (let* ((name (if (string? name) name ""))
         (entry (registry-find kind name)))
    (when (not entry)
      (raise-io-error 'name_error "Open: no file with this external name"))
    (when (element-file-open? entry)
      (raise-io-error 'use_error "Open: file is already open"))
    (when (not (eq? (type-name (element-file-element-type entry))
                    (type-name element-type)))
      (raise-io-error 'use_error "Open: element type mismatch"))
    (element-file-set-form! entry (if (string? form) form ""))
    (let ((mode-index (if mode (enum-value-index mode) 0)))
      (element-file-set-mode! entry mode-index)
      ;; Sequential_IO opened for output starts a fresh file; Direct_IO keeps
      ;; the existing contents (matching the reference implementation).
      (when (and (eq? kind 'sequential) (= mode-index 2))
        (element-file-set-count! entry 0))
      (element-file-set-index! entry 1))
    (element-file-set-open! entry #t)
    (file-record-set-entry! file entry)
    #f))

(define (element-io-close! file)
  (let ((entry (require-open-file file "Close")))
    (element-file-set-open! entry #f)
    #f))

(define (element-io-delete! kind file)
  (let ((entry (require-open-file file "Delete")))
    (registry-delete! kind (element-file-name entry))
    (element-file-set-open! entry #f)
    (file-record-set-entry! file #f)
    #f))

(define (element-io-reset! kind file mode)
  (let* ((entry (require-open-file file "Reset"))
         (mode-index (if mode
                         (enum-value-index mode)
                         (element-file-mode entry))))
    (element-file-set-mode! entry mode-index)
    (element-file-set-index! entry 1)
    (when (and (eq? kind 'sequential) (= mode-index 2))
      (element-file-set-count! entry 0))
    #f))

(define (element-io-mode file mode-type)
  (make-enum-value mode-type
                   (element-file-mode (require-open-file file "Mode"))))

(define (element-io-name file)
  (let ((entry (require-open-file file "Name")))
    (or (element-file-name entry) "")))

(define (element-io-form file)
  (element-file-form (require-open-file file "Form")))

(define (element-io-is-open file)
  (let ((entry (and (record-value? file)
                    (guard (e (#t #f)) (file-record-entry file)))))
    (and entry (element-file-open? entry) #t)))

;;; Element operations.
(define (element-io-read! kind entry from)
  (when (= (element-file-mode entry) 2)
    (raise-io-error 'mode_error "Read: file is of mode Out_File"))
  (if (eq? kind 'sequential)
      (let ((index (element-file-index entry)))
        (when (> index (element-file-count entry))
          (raise-io-error 'end_error "Read: end of file"))
        (let ((value (element-file-element entry index)))
          (element-file-set-index! entry (+ index 1))
          value))
      (let ((from (if from from (element-file-index entry))))
        (when (or (< from 1) (> from (element-file-count entry)))
          (raise-io-error 'end_error "Read: index beyond size of file"))
        (let ((value (element-file-element entry from)))
          (element-file-set-index! entry (+ from 1))
          value))))

(define (element-io-write! kind element-type entry item to)
  (when (= (element-file-mode entry) 0)
    (raise-io-error 'mode_error "Write: file is of mode In_File"))
  (let ((item (copy-value item)))
    (if (eq? kind 'sequential)
        (let ((index (element-file-index entry)))
          (element-file-ensure-capacity! entry index element-type)
          (element-file-set-element! entry index item)
          (element-file-set-count! entry (max (element-file-count entry) index))
          (element-file-set-index! entry (+ index 1)))
        (let ((to (or to (element-file-index entry))))
          (when (< to 1)
            (raise-constraint! "Write: To must be positive"))
          (element-file-ensure-capacity! entry to element-type)
          (element-file-set-element! entry to item)
          (element-file-set-count! entry (max (element-file-count entry) to))
          (element-file-set-index! entry (+ to 1)))))
  #f)

(define (element-io-set-index! entry to)
  (if (not (and (exact-integer? to) (>= to 1)))
      (raise-constraint! "Set_Index: To must be positive")
      (begin
        (element-file-set-index! entry to)
        #f)))

;;; Named-parameter helpers.
(define (named-arg entries name position)
  (let ((entry (or (assv name entries) (assv position entries))))
    (and entry (cdr entry))))

(define (define-named-op! scope pkg op fn)
  (define-proc! op
                (builtin (string-append pkg "." (symbol->string op))
                         fn
                         (list 'named))
                scope))

;;; Write is a real procedure so that aggregates passed as Item are typed
;;; against Element_Type before evaluation.
(define (install-element-write! pkg kind element-type file-type from-type frame env)
  (let* ((helper-name '$write_element)
         (helper
          (builtin (string-append pkg ".$write_element")
                   (lambda (args)
                     (let ((file (car args))
                           (item (cadr args))
                           (to (and (pair? (cddr args)) (caddr args))))
                       (element-io-write!
                        kind element-type
                        (require-open-file file "Write")
                        (require-type element-type item "Write item")
                        to)))))
         (make-write
          (lambda (with-from?)
            (let* ((params
                    (if with-from?
                        (list (list 'file 'in-out file-type #f)
                              (list 'item 'in element-type #f)
                              (list 'from 'in from-type #f))
                        (list (list 'file 'in-out file-type #f)
                              (list 'item 'in element-type #f))))
                   (call-args
                    (if with-from?
                        (list (list 'pos (list 'name 'file))
                              (list 'pos (list 'name 'item))
                              (list 'pos (list 'name 'from)))
                        (list (list 'pos (list 'name 'file))
                              (list 'pos (list 'name 'item)))))
                   (body
                    (list
                     (list 'call-stmt
                           (list 'apply (list 'name helper-name) call-args)))))
              (make-procedure 'write params #f '() body (cons frame env))))))
    (define-proc! helper-name helper (list frame))
    (define-proc! 'write (make-write #f) (list frame))
    (when (eq? kind 'direct)
      (define-proc! 'write (make-write #t) (list frame)))))

;;; The Read procedure has an out parameter, so it is a real procedure whose
;;; synthesized body assigns the result of an internal reader to Item.  The
;;; ordinary out-parameter copy-out then writes the actual.
(define (install-element-read! pkg kind element-type file-type from-type frame env)
  (let* ((helper-name '$read_element)
         (helper
          (builtin (string-append pkg ".$read_element")
                   (lambda (args)
                     (let ((file (car args))
                           (from (and (pair? (cdr args)) (cadr args))))
                       (element-io-read! kind
                                         (require-open-file file "Read")
                                         from)))))
         (make-read
          (lambda (with-from?)
            (let* ((params
                    (if with-from?
                        (list (list 'file 'in-out file-type #f)
                              (list 'item 'out element-type #f)
                              (list 'from 'in from-type #f))
                        (list (list 'file 'in-out file-type #f)
                              (list 'item 'out element-type #f))))
                   (call-args
                    (if with-from?
                        (list (list 'pos (list 'name 'file))
                              (list 'pos (list 'name 'from)))
                        (list (list 'pos (list 'name 'file)))))
                   (body
                    (list
                     (list 'assign
                           (list 'name 'item)
                           (list 'apply (list 'name helper-name) call-args)))))
              (make-procedure 'read params #f '() body (cons frame env))))))
    (define-proc! helper-name helper (list frame))
    (define-proc! 'read (make-read #f) (list frame))
    (when (eq? kind 'direct)
      (define-proc! 'read (make-read #t) (list frame)))))

(define (definite-element-type? type)
  (cond ((string-type? type) (and (string-high type) #t))
        ((array-type? type)
         (let loop ((dims (array-type-dims type)))
           (cond ((null? dims) #t)
                 ((dim-unbounded? (car dims)) #f)
                 (else (loop (cdr dims))))))
        (else #t)))

(define (install-element-io-package! name kind element-type frame env)
  (unless (definite-element-type? element-type)
    (ada-internal-error "Direct_IO/Sequential_IO Element_Type must be definite"))
  (let* ((pkg (symbol->string name))
         (mode-type (make-enum-type (symbol-append name '.file_mode)
                                    '(in_file inout_file out_file)))
         (access-type (make-access-type (symbol-append name '.file_access) #f))
         (file-type (make-record-type (symbol-append name '.file_type)
                                      (list (list 'entry access-type))))
         (count-type (make-scalar-type (symbol-append name '.count)
                                       'integer 0 max-integer))
         (positive-count-type
          (make-scalar-type (symbol-append name '.positive_count)
                            'integer 1 max-integer))
         (scope (list frame)))
    (define-type! 'file_type file-type scope)
    (define-type! 'file_mode mode-type scope)
    (define-type! 'count count-type scope)
    (define-type! 'positive_count positive-count-type scope)
    (let loop ((literals '(in_file inout_file out_file)) (index 0))
      (when (pair? literals)
        (define-object! (car literals)
                        (make-cell mode-type #f
                                   (make-enum-value mode-type index))
                        scope)
        (loop (cdr literals) (+ index 1))))
    (for-each
     (lambda (exception-name)
       (define-object! exception-name
                       (make-cell #f #f (predefined-exception exception-name))
                       scope))
     '(status_error mode_error name_error use_error device_error
       end_error data_error layout_error))
    (define-named-op! scope pkg 'create
      (lambda (entries types env expected)
        (element-io-create! kind element-type
                            (named-arg entries 'file 0)
                            (named-arg entries 'mode 1)
                            (named-arg entries 'name 2)
                            (named-arg entries 'form 3))))
    (define-named-op! scope pkg 'open
      (lambda (entries types env expected)
        (element-io-open! kind element-type
                          (named-arg entries 'file 0)
                          (named-arg entries 'mode 1)
                          (named-arg entries 'name 2)
                          (named-arg entries 'form 3))))
    (define-named-op! scope pkg 'close
      (lambda (entries types env expected)
        (element-io-close! (named-arg entries 'file 0))))
    (define-named-op! scope pkg 'delete
      (lambda (entries types env expected)
        (element-io-delete! kind (named-arg entries 'file 0))))
    (define-named-op! scope pkg 'reset
      (lambda (entries types env expected)
        (element-io-reset! kind (named-arg entries 'file 0)
                           (named-arg entries 'mode 1))))
    (define-named-op! scope pkg 'mode
      (lambda (entries types env expected)
        (element-io-mode (named-arg entries 'file 0) mode-type)))
    (define-named-op! scope pkg 'name
      (lambda (entries types env expected)
        (element-io-name (named-arg entries 'file 0))))
    (define-named-op! scope pkg 'form
      (lambda (entries types env expected)
        (element-io-form (named-arg entries 'file 0))))
    (define-named-op! scope pkg 'is_open
      (lambda (entries types env expected)
        (element-io-is-open (named-arg entries 'file 0))))
    (define-named-op! scope pkg 'set_index
      (lambda (entries types env expected)
        (element-io-set-index!
         (require-open-file (named-arg entries 'file 0) "Set_Index")
         (named-arg entries 'to 1))))
    (define-named-op! scope pkg 'index
      (lambda (entries types env expected)
        (element-file-index
         (require-open-file (named-arg entries 'file 0) "Index"))))
    (define-named-op! scope pkg 'size
      (lambda (entries types env expected)
        (element-file-count
         (require-open-file (named-arg entries 'file 0) "Size"))))
    (define-named-op! scope pkg 'end_of_file
      (lambda (entries types env expected)
        (let ((entry (require-open-file (named-arg entries 'file 0)
                                        "End_Of_File")))
          (when (= (element-file-mode entry) 2)
            (raise-io-error 'mode_error
                            "End_Of_File: file is of mode Out_File"))
          (> (element-file-index entry) (element-file-count entry)))))
    (install-element-write! pkg kind element-type file-type
                            positive-count-type frame env)
    (install-element-read! pkg kind element-type file-type
                           positive-count-type frame env)))

))
