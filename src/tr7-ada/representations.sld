;;; Type representation clauses and layout/size/alignment helpers.
(define-library (tr7-ada representations)
  (export
    type-representation-entry
    type-representation-get
    type-representation-get-entry
    set-type-representation!
    inherit-type-representations!
    integer-range-size-bits
    record-layout-at-mod
    record-layout-explicit-entry
    record-layout-infos
    record-layout-info-for-field
    next-word-factor
    type-component-size-bits
    type-size-bits
    value-size-bits
    type-alignment-bytes)
  (import
          (scheme base)
          (only (tr7-ada util) cadddr caddr)
          (only (tr7-ada state) *type-representations* state-set-type-representations!)
          (only (tr7-ada values) boolean-value? exact-integer-value? flonum-value? type-name type-tag)
          (only (tr7-ada types) access-value? array-element-type array-type-dims array-value-high array-value-low array-value-type array-value? dims-length discriminated-record-type? enum-value? record-fields record-value-type record-value? scalar-base scalar-high scalar-low)
          )
  (begin

(define (type-representation-entry name)
  (let ((entry (assq name *type-representations*)))
    (and entry (cdr entry))))

(define (type-representation-get name key)
  (let ((entry (type-representation-get-entry name key)))
    (and entry (cdr entry))))

(define (type-representation-get-entry name key)
  (let ((entry (assq name *type-representations*)))
    (and entry (assq key (cdr entry)))))

(define (set-type-representation! name key value)
  (let* ((entry (assq name *type-representations*))
         (alist (if entry (cdr entry) '()))
         (new-alist
          (cons (cons key value)
                (let loop ((as alist) (acc '()))
                  (cond ((null? as) (reverse acc))
                        ((eq? (caar as) key) (loop (cdr as) acc))
                        (else (loop (cdr as) (cons (car as) acc)))))))
         (new-entry (cons name new-alist)))
    (state-set-type-representations!
     (let loop ((entries *type-representations*) (acc '()))
       (cond ((null? entries) (reverse (cons new-entry acc)))
             ((eq? (caar entries) name)
              (append (reverse (cons new-entry acc)) (cdr entries)))
             (else (loop (cdr entries) (cons (car entries) acc))))))))

(define (inherit-type-representations! source target)
  (let ((entry (assq source *type-representations*)))
    (when entry
      (for-each (lambda (pair)
                  (set-type-representation! target (car pair) (cdr pair)))
                (cdr entry)))))

(define (integer-range-size-bits low high)
  (if (and (exact-integer-value? low) (exact-integer-value? high))
      (let ((span (+ 1 (- high low))))
        (if (<= span 1)
            1
            (let loop ((capacity 2) (bits 1))
              (if (>= capacity span)
                  bits
                  (loop (* capacity 2) (+ bits 1))))))
      32))

(define (record-layout-at-mod type)
  (or (type-representation-get (type-name type) 'record_at_mod)
      8))

(define (record-layout-explicit-entry type field)
  (let ((layout (type-representation-get (type-name type) 'record_layout)))
    (if (not (list? layout))
        #f
        (let loop ((entries layout))
          (cond ((null? entries) #f)
                ((memq field (car (car entries))) (car entries))
                (else (loop (cdr entries))))))))

(define (record-layout-infos type)
  ;; Each info is (name type position first-bit last-bit abs-start width).
  (let* ((name (type-name type))
         (packed (type-representation-get name 'packed))
         (at-mod (record-layout-at-mod type))
         (fields (record-fields type)))
    (let loop ((fs fields) (cursor 0) (acc '()))
      (if (null? fs)
          (reverse acc)
          (let* ((field (car fs))
                 (fname (car field))
                 (ftype (cadr field))
                 (entry (record-layout-explicit-entry type fname)))
            (if entry
                (let* ((offset (cadr entry))
                       (low (caddr entry))
                       (high (cadddr entry))
                       (start (+ (* offset at-mod) low))
                       (width (max 0 (+ (- high low) 1)))
                       (end (+ start width)))
                  (loop (cdr fs) (max cursor end)
                        (cons (list fname ftype offset low high start width)
                              acc)))
                (let* ((bits (type-size-bits ftype))
                       (width (if packed bits (max bits 8)))
                       (align-bits
                        (if packed
                            1
                            (* 8 (max 1 (type-alignment-bytes ftype)))))
                       (start
                        (if packed
                            cursor
                            (* align-bits
                               (quotient (+ cursor align-bits -1)
                                         align-bits))))
                       (position (quotient start 8))
                       (first-bit (modulo start 8))
                       (last-bit (+ first-bit (max 0 (- width 1))))
                       (end (+ start width)))
                  (loop (cdr fs) (max cursor end)
                        (cons (list fname ftype position first-bit last-bit
                                    start width)
                              acc)))))))))

(define (record-layout-info-for-field type field)
  (let loop ((infos (record-layout-infos type)))
    (cond ((null? infos) #f)
          ((eq? (car (car infos)) field) (car infos))
          (else (loop (cdr infos))))))

(define (next-word-factor bits)
  (let loop ((factor 1))
    (if (or (>= factor bits) (>= factor 64))
        factor
        (loop (* factor 2)))))

(define (type-component-size-bits type)
  (or (type-representation-get (type-name type) 'component_size)
      (let ((element-bits (type-size-bits (array-element-type type))))
        (if (type-representation-get (type-name type) 'packed)
            (next-word-factor element-bits)
            element-bits))))

(define (type-size-bits type)
  (or (type-representation-get (type-name type) 'size)
      (case (type-tag type)
        ((scalar)
         (case (scalar-base type)
           ((integer)
            (if (memq (type-name type)
                      '(integer natural positive short_integer long_integer))
                32
                (integer-range-size-bits (scalar-low type)
                                         (scalar-high type))))
           ((float) 64)
           ((character) 8)
           ((boolean) 1)
           (else 32)))
        ((enum) 8)
        ((string) 8)
        ((array)
         (* (type-component-size-bits type)
            (max 1 (dims-length (array-type-dims type)))))
        ((access) 64)
        ((class-wide) 64)
        ((record)
         (if (discriminated-record-type? type)
             32
             (let ((infos (record-layout-infos type)))
               (if (null? infos)
                   0
                   (apply max
                          (map (lambda (info)
                                 (+ (list-ref info 5) (list-ref info 6)))
                               infos))))))
        ((private) 0)
        (else 0))))

(define (value-size-bits value)
  (cond ((exact-integer-value? value) 32)
        ((flonum-value? value) 64)
        ((char? value) 8)
        ((boolean-value? value) 1)
        ((string? value) (* 8 (string-length value)))
        ((array-value? value)
         (* (type-size-bits (array-value-type value))
            (max 1 (+ (- (array-value-high value)
                         (array-value-low value)) 1))))
        ((record-value? value)
         (type-size-bits (record-value-type value)))
        ((enum-value? value) 8)
        ((access-value? value) 64)
        (else 0)))

(define (type-alignment-bytes type)
  (or (type-representation-get (type-name type) 'alignment)
      (case (type-tag type)
        ((scalar)
         (case (scalar-base type)
           ((integer)
            (if (memq (type-name type)
                      '(integer natural positive short_integer long_integer))
                4
                (let* ((bits
                        (or (type-representation-get (type-name type) 'size)
                            (integer-range-size-bits
                             (scalar-low type) (scalar-high type)))))
                  (cond ((<= bits 8) 1)
                        ((<= bits 16) 2)
                        ((<= bits 32) 4)
                        (else 8)))))
           ((float) 8)
           ((character) 1)
           ((boolean) 1)
           (else 4)))
        ((enum) 1)
        ((string) 1)
        ((array) (type-alignment-bytes (array-element-type type)))
        ((access class-wide) 8)
        ((record)
         (let loop ((fields (record-fields type)) (best 1))
           (if (null? fields)
               best
               (loop (cdr fields)
                     (max best
                          (type-alignment-bytes (cadr (car fields))))))))
        (else 1))))

))
