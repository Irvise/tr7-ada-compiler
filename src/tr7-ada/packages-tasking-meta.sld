;;; Tasking/runtime metadata packages: Synchronous_Task_Control, Dynamic_Priorities, Exceptions, Task_Identification, Tags.
(define-library (tr7-ada packages-tasking-meta)
  (export install-synchronous-task-control-package!
          install-dynamic-priorities-package! install-exceptions-package!
          current-priority set-current-priority! current-active-priority
          set-active-priority! install-task-identification-package!
          install-tags-package! make-tag tag-value? tag-value-name tag-type?
          tag-origin-name tag-name-for-type make-registered-tag
          lookup-tag-name raise-tag-error! mark-tagged-type!
          tagged-type-parent)
  (import
          (scheme base)
          (scheme char)
          (scheme file)
          (scheme process-context)
          (only (tr7-ada util) ada-internal-error caddr string-prefix?)
          (only (tr7-ada representations) type-representation-get)
          (only (tr7-ada state) *ada-tag-error* *current-task* *main-program-name* *record-specialized-from* *tag-registry* *tagged-type-parents* *type-default-values* *type-qualified-names* object-address-value state-set-ada-tag-error! state-set-tag-registry! state-set-tagged-type-parents! state-set-type-default-values!)
          (only (tr7-ada values) ada-exception-condition? builtin exception-object-name exception-object? location-get location-set! make-cell make-exception-object raise-program-error! type-name)
          (only (tr7-ada types) make-record-type make-task-value record-field-location task-value-priority task-value-set-priority! task-value?)
          (only (tr7-ada env) define-object! define-proc! define-type! lookup-type make-frame mirror-package! register-package-frame!)
          )
  (begin

(define (install-synchronous-task-control-package! env)
  (let* ((frame (make-frame))
         (boolean-type (lookup-type 'boolean env))
         (object-type
          (make-record-type 'ada.synchronous_task_control.suspension_object
                            (list (list 'state boolean-type)
                                  (list 'waiting boolean-type)))))
    (define-type! 'suspension_object object-type (list frame))
    (define-proc!
     'current_state
     (builtin "ada.synchronous_task_control.current_state"
              (lambda (args)
                (location-get
                 (record-field-location (car args) 'state))))
     (list frame))
    (define-proc!
     'set_true
     (builtin "ada.synchronous_task_control.set_true"
              (lambda (args)
                (location-set!
                 (record-field-location (car args) 'state) #t)
                #f))
     (list frame))
    (define-proc!
     'set_false
     (builtin "ada.synchronous_task_control.set_false"
              (lambda (args)
                (location-set!
                 (record-field-location (car args) 'state) #f)
                #f))
     (list frame))
    (define-proc!
     'suspend_until_true
     (builtin "ada.synchronous_task_control.suspend_until_true"
              (lambda (args)
                (let ((location
                       (record-field-location (car args) 'state)))
                  (cond
                    ((location-get location)
                     (location-set! location #f)
                     #f)
                    ((location-get
                      (record-field-location (car args) 'waiting))
                     (raise-program-error!
                      "Suspend_Until_True already has a waiting task"))
                    (else
                     (raise-program-error!
                      "Suspend_Until_True would block in single-task mode"))))))
     (list frame))
    (register-package-frame! 'ada.synchronous_task_control frame)
    (mirror-package! 'ada.synchronous_task_control frame env)))

(define *main-priority* 15)

(define *active-priority* #f)

(define (current-active-priority)
  (or *active-priority* (current-priority)))

(define (set-active-priority! priority)
  (set! *active-priority* priority))

(define (current-priority)
  (cond ((and *current-task* (task-value? *current-task*))
         (task-value-priority *current-task*))
        (else *main-priority*)))

(define (set-current-priority! priority)
  (cond ((and *current-task* (task-value? *current-task*))
         (task-value-set-priority! *current-task* priority))
        (else (set! *main-priority* priority))))

(define (install-dynamic-priorities-package! env)
  (let ((frame (make-frame)))
    (set! *main-priority* 15)
    (set! *active-priority* #f)
    (define-proc!
     'get_priority
     (builtin "ada.dynamic_priorities.get_priority"
              (lambda (args)
                (if (and (pair? args) (task-value? (car args)))
                    (task-value-priority (car args))
                    (current-priority))))
     (list frame))
    (define-proc!
     'set_priority
     (builtin "ada.dynamic_priorities.set_priority"
              (lambda (args)
                (let ((priority (car args))
                      (task (and (pair? (cdr args)) (cadr args))))
                  (cond ((and task (task-value? task))
                         (task-value-set-priority! task priority))
                        ((and *current-task* (task-value? *current-task*))
                         (task-value-set-priority! *current-task* priority))
                        (else (set! *main-priority* priority)))
                  #f)))
     (list frame))
    (register-package-frame! 'ada.dynamic_priorities frame)
    (mirror-package! 'ada.dynamic_priorities frame env)))

(define (exception-id-name value)
  (cond
    ((ada-exception-condition? value)
     (string-upcase
      (symbol->string (exception-object-name (cadr value)))))
    ((exception-object? value)
     (string-upcase
      (symbol->string (exception-object-name value))))
    (else "")))

(define (install-exceptions-package! env)
  (let* ((frame (make-frame))
         (occurrence-type (list 'exception-occurrence
                                'ada.exceptions.exception_occurrence))
         (exception-id-type (list 'exception-id
                                  'ada.exceptions.exception_id))
         (null-id (make-exception-object 'null_id)))
    (define-type! 'exception_occurrence occurrence-type (list frame))
    (define-type! 'exception_id exception-id-type (list frame))
    (define-object! 'null_id
                    (make-cell exception-id-type #f null-id)
                    (list frame))
    (state-set-type-default-values! (cons (cons 'ada.exceptions.exception_id null-id)
                *type-default-values*))
    (define-proc!
     'exception_name
     (builtin "ada.exceptions.exception_name"
              (lambda (args)
                (exception-id-name (car args))))
     (list frame))
    (define-proc!
     'exception_message
     (builtin "ada.exceptions.exception_message"
              (lambda (args)
                (let ((value (car args)))
                  (if (and (ada-exception-condition? value)
                           (caddr value)
                           (string? (caddr value)))
                      (caddr value)
                      ""))))
     (list frame))
    (define-proc!
     'exception_information
     (builtin "ada.exceptions.exception_information"
              (lambda (args)
                (let ((value (car args)))
                  (string-append
                   (exception-id-name value) ": "
                   (if (and (ada-exception-condition? value)
                            (caddr value) (string? (caddr value)))
                       (caddr value) "")))))
     (list frame))
    (define-proc!
     'reraise_occurrence
     (builtin "ada.exceptions.reraise_occurrence"
              (lambda (args)
                (let ((value (car args)))
                  (if (ada-exception-condition? value)
                      (raise value)
                      (ada-internal-error
                       "Reraise_Occurrence needs an exception occurrence")))))
     (list frame))
    (register-package-frame! 'ada.exceptions frame)
    (mirror-package! 'ada.exceptions frame env)))

(define (install-task-identification-package! env)
  (let* ((frame (make-frame))
         (task-id-type (list 'task-id 'ada.task_identification.task_id))
         (null-task (make-task-value #f)))
    (define-type! 'task_id task-id-type (list frame))
    (define-object! 'null_task_id
                    (make-cell task-id-type #f null-task)
                    (list frame))
    (state-set-type-default-values! (cons (cons 'ada.task_identification.task_id null-task)
                *type-default-values*))
    (define-proc!
     'image
     (builtin "ada.task_identification.image"
              (lambda (args)
                (let ((value (car args)))
                  (if (eq? value null-task)
                      "null task"
                      (string-append "task:" (number->string (object-address-value (make-cell #f #f value))))))))
     (list frame))
    (define-proc!
     'current_task
     (builtin "ada.task_identification.current_task"
              (lambda (args)
                (if *current-task* *current-task* null-task)))
     (list frame))
    (register-package-frame! 'ada.task_identification frame)
    (mirror-package! 'ada.task_identification frame env)))

(define (install-tags-package! env)
  (let ((frame (make-frame))
        (tag-type (list 'tag-type 'ada.tags.tag)))
    (define-type! 'tag tag-type (list frame))
    (let ((error (make-exception-object 'ada.tags.tag_error)))
      (state-set-ada-tag-error! error)
      (define-object! 'tag_error (make-cell #f #f error) (list frame)))
    (define-proc!
     'external_tag
     (builtin "ada.tags.external_tag"
              (lambda (args)
                (if (or (null? args) (not (tag-value? (car args))))
                    (ada-internal-error "External_Tag needs a tag")
                    (tag-external-name (car args)))))
     (list frame))
    (define-proc!
     'expanded_name
     (builtin "ada.tags.expanded_name"
              (lambda (args)
                (if (or (null? args) (not (tag-value? (car args))))
                    (ada-internal-error "Expanded_Name needs a tag")
                    (tag-expanded-name (car args)))))
     (list frame))
    (define-proc!
     'internal_tag
     (builtin "ada.tags.internal_tag"
              (lambda (args)
                (if (or (null? args) (not (string? (car args))))
                    (ada-internal-error "Internal_Tag needs a string")
                    (or (lookup-tag-name (car args))
                        (raise-tag-error!
                         (string-append "unknown tag "
                                        (car args)))))))
     (list frame))
    (define-proc!
     '=
     (builtin "ada.tags.="
              (lambda (args)
                (and (= (length args) 2)
                     (tag-value? (car args))
                     (tag-value? (cadr args))
                     (string=? (tag-external-name (car args))
                               (tag-external-name (cadr args))))))
     (list frame))
    (define-proc!
     '/=
     (builtin "ada.tags./="
              (lambda (args)
                (not (and (= (length args) 2)
                          (tag-value? (car args))
                          (tag-value? (cadr args))
                          (string=? (tag-external-name (car args))
                                    (tag-external-name (cadr args)))))))
     (list frame))
    (register-package-frame! 'ada.tags frame)
    (mirror-package! 'ada.tags frame env)))

(define (make-tag type name)
  (vector 'ada-tag type name))

(define (tag-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'ada-tag)))

(define (tag-value-name v) (vector-ref v 2))
(define (tag-value-type v) (vector-ref v 1))

(define (tag-external-name v)
  (let* ((type (tag-value-type v))
         (rep (and type
                   (type-representation-get (type-name type) 'external_tag))))
    (or rep (tag-value-name v))))

(define (tag-expanded-name v)
  (let ((type (tag-value-type v)))
    (if type
        (tag-name-for-type type)
        (tag-value-name v))))

(define (tag-type? t) (and (pair? t) (eq? (car t) 'tag-type)))

(define (tag-origin-name type)
  (let loop ((entries *record-specialized-from*))
    (cond
      ((null? entries) #f)
      ((eq? (car (car entries)) type)
       (let* ((base (cdr (car entries)))
              (entry (and base (assq base *type-qualified-names*))))
         (or (and entry (cdr entry))
             (and base (tag-origin-name base)))))
      (else (loop (cdr entries))))))

(define (tag-name-for-type type)
  (let* ((entry (and type (assq type *type-qualified-names*)))
         (same-name
          (and type
               (let loop ((all *type-qualified-names*) (best #f))
                 (cond
                   ((null? all) best)
                   ((eq? (type-name (car (car all))) (type-name type))
                    (let ((candidate (cdr (car all))))
                      (loop (cdr all)
                            (if (or (not best)
                                    (< (string-length candidate)
                                       (string-length best)))
                                candidate
                                best))))
                   (else (loop (cdr all) best))))))
         (qualified (if entry
                        (cdr entry)
                        (or (and type (tag-origin-name type))
                            same-name
                            (if type (symbol->string (type-name type))
                                "UNKNOWN"))))
         (main (and *main-program-name*
                    (symbol->string *main-program-name*)))
         (qualified
          (if (and main
                   (not (string-prefix?
                         (string-append main ".") qualified)))
              (string-append main "." qualified)
              qualified)))
    (string-upcase qualified)))

(define (tag-external-name-for-type type)
  (or (and type
           (type-representation-get (type-name type) 'external_tag))
      (tag-name-for-type type)))

(define (make-registered-tag type)
  (let* ((name (tag-external-name-for-type type))
         (existing (assoc name *tag-registry*)))
    (if existing
        (cdr existing)
        (let ((tag (make-tag type name)))
          (state-set-tag-registry! (cons (cons name tag) *tag-registry*))
          tag))))

(define (lookup-tag-name name)
  (let loop ((entries *tag-registry*))
    (cond ((null? entries) #f)
          ((string=? name (car (car entries))) (cdr (car entries)))
          (else (loop (cdr entries))))))

(define (raise-tag-error! message)
  (raise (list 'ada-exception *ada-tag-error* message)))

(define (mark-tagged-type! name parent-name)
  ;; Package-local types can share a bare type name with their parent type.
  ;; Never overwrite an inherited parent chain with a self-cycle.
  (unless (eq? name parent-name)
    (state-set-tagged-type-parents! (cons (cons name parent-name) *tagged-type-parents*))))

(define (tagged-type-parent name)
  (let ((entry (assq name *tagged-type-parents*)))
    (and entry (cdr entry))))

))
