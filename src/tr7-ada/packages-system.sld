;;; System/environment predefined packages: Assertions, Command_Line, Directories, Environment_Variables.
(define-library (tr7-ada packages-system)
  (export install-directories-package! install-assertions-package!
          install-command-line-package!
          install-environment-variables-package! environment-variables-list)
  (import
          (scheme base)
          (scheme char)
          (scheme file)
          (scheme process-context)
          (only (tr7-ada util) ada-internal-error caddr)
          (only (tr7-ada values) builtin make-cell predefined-exception raise-assertion! raise-constraint!)
          (only (tr7-ada types) make-enum-type make-enum-value)
          (only (tr7-ada env) define-object! define-proc! define-type! make-frame mirror-package! register-package-frame!)
          )
  (begin

(define (install-assertions-package! env)
  (let* ((frame (make-frame))
         (assertion-error (predefined-exception 'assertion_error)))
    (define-object! 'assertion_error
                    (make-cell #f #f assertion-error)
                    (list frame))
    (define-proc!
     'assert
     (builtin "ada.assertions.assert"
              (lambda (args)
                (if (null? args)
                    (ada-internal-error "Assert needs a condition")
                    (if (car args)
                        #f
                        (raise-assertion!
                         (if (and (pair? (cdr args))
                                  (string? (cadr args)))
                             (cadr args)
                             "Assertion failed"))))))
     (list frame))
    (register-package-frame! 'ada.assertions frame)
    (mirror-package! 'ada.assertions frame env)))

(define (install-command-line-package! env)
  (let* ((frame (make-frame))
         (exit-status-type
          (make-enum-type 'ada.command_line.exit_status
                          '(success failure))))
    (define-type! 'exit_status exit-status-type (list frame))
    (define-object! 'success
                    (make-cell exit-status-type #f
                               (make-enum-value exit-status-type 0))
                    (list frame))
    (define-object! 'failure
                    (make-cell exit-status-type #f
                               (make-enum-value exit-status-type 1))
                    (list frame))
    (define-proc!
     'argument_count
     (builtin "ada.command_line.argument_count" (lambda (args) 0))
     (list frame))
    (define-proc!
     'argument
     (builtin "ada.command_line.argument"
              (lambda (args)
                (raise-constraint! "argument number out of range")))
     (list frame))
    (define-proc!
     'command_name
     (builtin "ada.command_line.command_name" (lambda (args) ""))
     (list frame))
    (define-proc!
     'set_exit_status
     (builtin "ada.command_line.set_exit_status" (lambda (args) #f))
     (list frame))
    (register-package-frame! 'ada.command_line frame)
    (mirror-package! 'ada.command_line frame env)))

(define (directory-name-error!)
  (raise (list 'ada-exception (predefined-exception 'name_error)
               "invalid directory name")))

(define (directory-use-error!)
  (raise (list 'ada-exception (predefined-exception 'use_error)
               "directory operation not permitted")))

(define (directory-starts-slash? s)
  (and (> (string-length s) 0)
       (char=? (string-ref s 0) #\/)))

(define (directory-simple-name? name)
  (and (string? name)
       (> (string-length name) 0)
       (let loop ((i 0))
         (cond ((>= i (string-length name)) #t)
               ((char=? (string-ref name i) #\/) #f)
               (else (loop (+ i 1)))))))

(define (directory-segments name)
  (let loop ((i 0) (start #f) (acc '()))
    (cond
      ((>= i (string-length name))
       (reverse (if start (cons (substring name start i) acc) acc)))
      ((char=? (string-ref name i) #\/)
       (loop (+ i 1) #f (if start (cons (substring name start i) acc) acc)))
      ((not start) (loop (+ i 1) i acc))
      (else (loop (+ i 1) start acc)))))

(define (directory-join-segments segments)
  (let loop ((ss segments) (out ""))
    (if (null? ss)
        out
        (loop (cdr ss)
              (if (string=? out "")
                  (car ss)
                  (string-append out "/" (car ss)))))))

(define (directory-but-last segments)
  (let loop ((ss segments) (acc '()))
    (cond ((or (null? ss) (null? (cdr ss))) (reverse acc))
          (else (loop (cdr ss) (cons (car ss) acc))))))

(define (directory-compose directory relative . ext-arg)
  (let ((extension (if (pair? ext-arg) (car ext-arg) "")))
    (when (or (not (string? relative)) (string=? relative "")
              (directory-starts-slash? relative))
      (directory-name-error!))
    (let* ((relative
            (if (and (string? extension) (> (string-length extension) 0))
                (string-append relative extension)
                relative))
           (directory (if (string? directory) directory "")))
      (cond
        ((string=? directory "") relative)
        ((string=? directory "/") (string-append "/" relative))
        ((directory-starts-slash? directory)
         (if (let ((n (string-length directory)))
               (char=? (string-ref directory (- n 1)) #\/))
             (string-append directory relative)
             (string-append directory "/" relative)))
        (else
         (if (let ((n (string-length directory)))
               (and (> n 0) (char=? (string-ref directory (- n 1)) #\/)))
             (string-append directory relative)
             (string-append directory "/" relative)))))))

(define (directory-initial name)
  (when (or (not (string? name)) (string=? name "")) (directory-name-error!))
  (if (directory-starts-slash? name)
      "/"
      (let ((segs (directory-segments name)))
        (if (null? segs) (directory-name-error!) (car segs)))))

(define (directory-relative-name name)
  (when (or (not (string? name)) (string=? name "")) (directory-name-error!))
  (cond
    ((directory-simple-name? name) (directory-name-error!))
    ((member name '("." ".." "/")) (directory-name-error!))
    ((directory-starts-slash? name)
     (let ((segs (directory-segments name)))
       (if (null? segs) (directory-name-error!)
           (directory-join-segments segs))))
    (else
     (let ((segs (directory-segments name)))
       (if (or (null? segs) (null? (cdr segs)))
           (directory-name-error!)
           (directory-join-segments (cdr segs)))))))

(define (directory-containing name)
  (when (or (not (string? name)) (string=? name "")) (directory-name-error!))
  (cond
    ((string=? name "/") (directory-use-error!))
    ((or (string=? name ".") (string=? name "..")
         (directory-simple-name? name))
     (directory-use-error!))
    ((directory-starts-slash? name)
     (let* ((segs (directory-segments name))
            (prefix (directory-but-last segs)))
       (if (null? prefix) "/" (string-append "/" (directory-join-segments prefix)))))
    (else
     (let* ((segs (directory-segments name))
            (prefix (directory-but-last segs)))
       (if (null? prefix) (directory-use-error!)
           (directory-join-segments prefix))))))

(define (directory-simple name)
  (when (or (not (string? name)) (string=? name "")) (directory-name-error!))
  (if (string=? name "/")
      "/"
      (let ((segs (directory-segments name)))
        (if (null? segs) (directory-name-error!)
            (let loop ((ss segs))
              (if (null? (cdr ss)) (car ss) (loop (cdr ss))))))))

(define (install-directories-package! env)
  (let* ((parent (make-frame))
         (child (make-frame))
         (case-kind-type
          (make-enum-type 'ada.directories.name_case_kind
                          '(unknown case_sensitive case_insensitive
                            case_preserving))))
    (define-type! 'name_case_kind case-kind-type (list parent))
    (define-object! 'unknown
                    (make-cell case-kind-type #f
                               (make-enum-value case-kind-type 0))
                    (list parent))
    (define-object! 'case_sensitive
                    (make-cell case-kind-type #f
                               (make-enum-value case-kind-type 1))
                    (list parent))
    (define-object! 'case_insensitive
                    (make-cell case-kind-type #f
                               (make-enum-value case-kind-type 2))
                    (list parent))
    (define-object! 'case_preserving
                    (make-cell case-kind-type #f
                               (make-enum-value case-kind-type 3))
                    (list parent))
    (define-proc!
     'current_directory
     (builtin "ada.directories.current_directory"
              (lambda (args) "/tmp"))
     (list parent))
    (define-proc!
     'full_name
     (builtin "ada.directories.full_name"
              (lambda (args)
                (let ((name (car args)))
                  (when (or (not (string? name)) (string=? name ""))
                    (directory-name-error!))
                  (if (directory-starts-slash? name)
                      name
                      (string-append "/tmp/" name)))))
     (list parent))
    (define-proc!
     'delete_file
     (builtin "ada.directories.delete_file"
              (lambda (args)
                (let ((name (car args)))
                  (if (and (string? name) (file-exists? name))
                      (begin (delete-file name) #f)
                      (directory-name-error!)))))
     (list parent))
    (define-proc!
     'name_case_equivalence
     (builtin "ada.directories.name_case_equivalence"
              (lambda (args)
                (let ((name (car args)))
                  (when (or (not (string? name)) (string=? name ""))
                    (directory-name-error!))
                  (make-enum-value case-kind-type 1))))
     (list parent))
    (for-each
     (lambda (entry)
       (define-proc!
        (car entry)
        (builtin (cadr entry) (caddr entry))
        (list parent))
       (define-proc!
        (car entry)
        (builtin (cadr entry) (caddr entry))
        (list child)))
     (list
      (list 'is_simple_name "ada.directories.is_simple_name"
            (lambda (args) (directory-simple-name? (car args))))
      (list 'is_root_directory_name "ada.directories.is_root_directory_name"
            (lambda (args) (string=? (car args) "/")))
      (list 'is_parent_directory_name "ada.directories.is_parent_directory_name"
            (lambda (args) (string=? (car args) "..")))
      (list 'is_current_directory_name "ada.directories.is_current_directory_name"
            (lambda (args) (string=? (car args) ".")))
      (list 'is_full_name "ada.directories.is_full_name"
            (lambda (args) (and (string? (car args))
                                (directory-starts-slash? (car args)))))
      (list 'is_relative_name "ada.directories.is_relative_name"
            (lambda (args)
              (and (string? (car args))
                   (> (string-length (car args)) 0)
                   (not (directory-starts-slash? (car args))))))
      (list 'simple_name "ada.directories.simple_name"
            (lambda (args) (directory-simple (car args))))
      (list 'containing_directory "ada.directories.containing_directory"
            (lambda (args) (directory-containing (car args))))
      (list 'initial_directory "ada.directories.initial_directory"
            (lambda (args) (directory-initial (car args))))
      (list 'relative_name "ada.directories.relative_name"
            (lambda (args) (directory-relative-name (car args))))
      (list 'compose "ada.directories.compose"
            (lambda (args)
              (directory-compose (car args) (cadr args)
                                 (if (and (pair? (cddr args))
                                          (string? (caddr args)))
                                     (caddr args)
                                     ""))))))
    (define-object! 'name_error
                    (make-cell #f #f (predefined-exception 'name_error))
                    (list parent))
    (define-object! 'use_error
                    (make-cell #f #f (predefined-exception 'use_error))
                    (list parent))
    (define-object! 'name_error
                    (make-cell #f #f (predefined-exception 'name_error))
                    (list child))
    (define-object! 'use_error
                    (make-cell #f #f (predefined-exception 'use_error))
                    (list child))
    (register-package-frame! 'ada.directories parent)
    (register-package-frame! 'ada.directories.hierarchical_file_names child)
    (mirror-package! 'ada.directories parent env)
    (mirror-package! 'ada.directories.hierarchical_file_names child env)))

(define *environment-variables* '())

(define (environment-variable-entry name)
  (let loop ((entries *environment-variables*))
    (cond ((null? entries) #f)
          ((string=? (caar entries) name) (car entries))
          (else (loop (cdr entries))))))

(define (environment-variable-remove name)
  (let loop ((entries *environment-variables*) (acc '()))
    (cond ((null? entries) (reverse acc))
          ((string=? (caar entries) name) (loop (cdr entries) acc))
          (else (loop (cdr entries) (cons (car entries) acc))))))

(define (environment-variables-list)
  (map (lambda (entry)
         (cons (substring (car entry) 0 (string-length (car entry)))
               (substring (cdr entry) 0 (string-length (cdr entry)))))
       *environment-variables*))

(define (install-environment-variables-package! env)
  (let ((frame (make-frame)))
    (set! *environment-variables*
          (map (lambda (entry)
                 (cons (substring (car entry) 0 (string-length (car entry)))
                       (substring (cdr entry) 0 (string-length (cdr entry)))))
               (get-environment-variables)))
    (define-proc!
     'exists
     (builtin "ada.environment_variables.exists"
              (lambda (args)
                (and (environment-variable-entry (car args)) #t)))
     (list frame))
    (define-proc!
     'value
     (builtin "ada.environment_variables.value"
              (lambda (args)
                (let ((entry (environment-variable-entry (car args))))
                  (cond
                    (entry (string-copy (cdr entry)))
                    ((>= (length args) 2)
                     (string-copy (cadr args)))
                    (else
                     (raise-constraint!
                      "environment variable does not exist"))))))
     (list frame))
    (define-proc!
     'set
     (builtin "ada.environment_variables.set"
              (lambda (args)
                (let ((name (string-copy (car args)))
                      (value (string-copy (cadr args))))
                  (set! *environment-variables*
                        (cons (cons name value)
                              (environment-variable-remove name)))
                  #f)))
     (list frame))
    (define-proc!
     'clear
     (builtin "ada.environment_variables.clear"
              (lambda (args)
                (if (null? args)
                    (set! *environment-variables* '())
                    (set! *environment-variables*
                          (environment-variable-remove (car args))))
                #f))
     (list frame))
    (define-proc!
     'iterate
     (builtin "ada.environment_variables.iterate"
              (lambda (args) #f))
     (list frame))
    (register-package-frame! 'ada.environment_variables frame)
    (mirror-package! 'ada.environment_variables frame env)))

))
