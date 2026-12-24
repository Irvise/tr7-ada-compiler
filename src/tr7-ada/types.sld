;;; Shared type descriptors, value descriptors and basic discrete helpers.
(define-library (tr7-ada types)
  (export
    scalar-type?
    enum-type?
    array-type?
    record-type?
    string-type?
    access-type?
    access-type-designated
    access-type-null-excluding?
    make-scalar-type
    make-scalar-type-constrained
    make-scalar-float-type
    make-scalar-float-type-base
    make-scalar-float-full
    make-fixed-type
    scalar-small-delta
    quantize-fixed-value
    make-field-default
    decimal-aft
    decimal-fore
    ada-integer-image
    justify-left
    ada-float-image
    *character-names*
    ada-character-image
    ada-wide-character-image
    ada-character-value
    ada-image
    display-value
    ada-integer-base-image
    pad-output-left
    value->string-for-output
    make-enum-type
    make-enum-subtype
    make-array-type
    make-array-type-base
    make-array-type-dims
    make-record-type
    make-discriminated-record-type
    make-specialized-record-type
    make-record-full
    make-deferred-constraint-error
    deferred-constraint-error?
    make-private-type
    private-type?
    private-type-discriminants
    make-string-type
    make-access-type
    make-task-type
    task-type?
    task-type-name
    task-type-entries
    task-type-discriminants
    task-type-constraints
    make-task-value
    make-task-value-like
    task-value?
    task-value-type
    task-value-identity
    task-value-resume
    task-value-done?
    task-value-frame
    task-value-set-resume!
    task-value-set-done!
    task-value-set-frame!
    task-value-waiting?
    task-value-set-waiting!
    task-value-priority
    task-value-set-priority!
    task-value-env
    task-value-set-env!
    task-value-pending-exception
    task-value-set-pending-exception!
    profile-type-compatible?
    make-protected-type
    protected-type?
    protected-type-discriminants
    protected-type-ops
    protected-type-components
    protected-type-env
    protected-type-bindings
    protected-type-template
    make-protected-value
    protected-value?
    protected-value-type
    protected-value-frame
    make-class-wide-type
    class-wide-type?
    class-wide-base
    scalar-base
    scalar-low
    scalar-high
    scalar-base-low
    scalar-base-high
    scalar-digits
    scalar-base-digits
    scalar-delta
    scalar-base-delta
    enum-literals
    enum-low
    enum-high
    enum-base-name
    array-low
    array-high
    array-element-type
    array-index-name
    array-base-name
    array-type-dims
    array-type-rank
    dims-length
    dims->type-dims
    record-fields
    record-discriminants
    record-variants
    record-constraints
    discriminated-record-type?
    string-low
    string-high
    make-enum-value
    enum-char-index
    enum-char-value
    enum-value?
    enum-value-type
    enum-value-index
    make-array-value
    make-array-value-dims
    array-value-dims
    array-value-total
    character-array-type?
    string->character-array
    coerce-value-to-type
    dim-count
    dim-bounded?
    dim-unbounded?
    integer-type-width
    array-value?
    array-value-type
    array-value-low
    array-value-high
    array-value-elems
    make-access-value
    access-value?
    access-value-type
    access-value-cell
    access-value-level
    null-access
    null-access?
    dereference-access
    access-designated-type
    record-type-constrained?
    make-record-value
    make-record-value-with-constrained
    record-value?
    record-value-type
    record-value-fields
    record-value-constrained?
    record-value-set-constrained!
    record-value-tag
    record-value-set-tag!
    record-field-location
    make-container-vector-type
    container-vector-type?
    container-vector-type-element
    container-vector-type-index
    container-vector-type-eq
    container-vector-type-first
    container-vector-type-capacity
    container-vector-type-bounded?
    make-container-vector-value
    container-vector-value?
    container-vector-value-type
    container-vector-storage
    container-entry-store?
    container-entry-store-clear!
    container-entry-store-count
    container-entry-store-delete-range!
    container-entry-store-enable-hash-index!
    container-entry-store-from-vector
    container-entry-store-hash-ref
    container-entry-store-insert!
    container-entry-store-map
    container-entry-store-entry-of-node
    container-entry-store-node-alive?
    container-entry-store-node-at
    container-entry-store-node-rank
    container-entry-store-ref
    container-entry-store-set!
    reset-entry-store-state!
    container-entry-store->vector
    container-items-lower-bound
    container-items-ref
    container-items-set!
    make-container-storage
    container-storage?
    container-storage-capacity
    container-storage-items
    container-storage-length
    container-storage-set-capacity!
    container-storage-set-items!
    container-storage-set-items-and-length!
    container-storage-set-length!
    container-storage-ensure-backing!
    container-storage-tampered?
    container-storage-set-tampered!
    make-container-cursor-type
    container-cursor-type?
    container-cursor-type-vector
    make-container-cursor-value
    container-cursor-value?
    container-cursor-value-type
    container-cursor-storage
    container-cursor-index
    container-cursor-node
    container-cursor-set-index!
    container-cursor-set-node!
    discrete-position)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error cadddr caddr cddddr display-to-string string-ci=?)
          (only (tr7-ada state) *constrained-record-types* *derived-type-parents* *type-base-descriptors* *type-representations*)
          (only (tr7-ada exact-numbers) exact-rational->flonum exact-rational?)
          (only (tr7-ada values) any boolean-value? exact-integer-value? flonum-value? location-get number-value? raise-constraint! type-name)
          )
  (begin

;; scalar:  (scalar name base low high)
;; enum:    (enum name (literal ...))
;; array:   (array name index-name low high element-type)
;; record:  (record name ((field type) ...))
;; string:  (string name low high)

(define (scalar-type? t) (and (pair? t) (eq? (car t) 'scalar)))
(define (enum-type? t) (and (pair? t) (eq? (car t) 'enum)))
(define (array-type? t) (and (pair? t) (eq? (car t) 'array)))
(define (record-type? t) (and (pair? t) (eq? (car t) 'record)))
(define (string-type? t) (and (pair? t) (eq? (car t) 'string)))
(define (access-type? t) (and (pair? t) (eq? (car t) 'access)))
(define (access-type-designated t) (caddr t))

(define (make-scalar-type name base low high)
  (list 'scalar name base low high low high #f #f #f #f))
(define (make-scalar-type-constrained name base low high base-low base-high)
  (list 'scalar name base low high base-low base-high #f #f #f #f))
(define (make-scalar-float-type name low high digits)
  (list 'scalar name 'float low high low high digits digits #f #f))
(define (make-scalar-float-type-base name low high digits base-digits
                                     delta base-delta)
  (list 'scalar name 'float low high low high digits base-digits
        delta base-delta))
(define (make-scalar-float-full name low high base-low base-high
                                digits base-digits delta base-delta)
  (list 'scalar name 'float low high base-low base-high
        digits base-digits delta base-delta))
(define (make-fixed-type name low high digits delta base-delta)
  (let* ((magnitude
          (and digits delta
               (* (inexact (- (expt 10 digits) 1)) (inexact delta))))
         (low (or low (and magnitude (- magnitude))))
         (high (or high magnitude)))
    (list 'scalar name 'float low high low high digits digits
          delta base-delta)))
(define (make-enum-type name literals) (list 'enum name literals))
(define (make-enum-subtype name literals low high base-name)
  (list 'enum name literals low high base-name))
(define (make-array-type name index-name low high elem)
  (list 'array name index-name low high elem name
        (list (list index-name low high))))
(define (make-array-type-base name index-name low high elem base-name)
  (list 'array name index-name low high elem base-name
        (list (list index-name low high))))
(define (make-array-type-dims name index-name low high elem base-name dims)
  (list 'array name index-name low high elem base-name dims))
(define (make-record-type name fields)
  (list 'record name fields '() #f '()))
(define (make-discriminated-record-type name fields discriminants variants)
  (list 'record name fields discriminants variants '()))
(define (make-specialized-record-type name fields constraints)
  (list 'record name fields '() #f constraints))
(define (make-record-full name fields discriminants variants constraints)
  (list 'record name fields discriminants variants constraints))
(define (make-deferred-constraint-error name)
  (list 'deferred-constraint-error name))
(define (deferred-constraint-error? t)
  (and (pair? t) (eq? (car t) 'deferred-constraint-error)))
(define (make-private-type name . discriminants)
  (list 'private name (if (pair? discriminants) (car discriminants) '())))
(define (private-type? t) (and (pair? t) (eq? (car t) 'private)))
(define (private-type-discriminants t)
  (if (and (pair? t) (eq? (car t) 'private) (>= (length t) 3))
      (caddr t)
      '()))
(define (make-string-type name low high) (list 'string name low high))
(define (make-access-type name designated . flag)
  (if (and (pair? flag) (car flag))
      (list 'access name designated #t)
      (list 'access name designated)))
(define (access-type-null-excluding? t)
  (and (>= (length t) 4) (list-ref t 3)))
(define (make-task-type name entries . optional)
  (list 'task-type name entries
        (if (pair? optional) (car optional) '())
        (if (and (pair? optional) (pair? (cdr optional)))
            (cadr optional) '())))
(define (task-type? t) (and (pair? t) (eq? (car t) 'task-type)))
(define (task-type-name t) (cadr t))
(define (task-type-entries t) (caddr t))
(define (task-type-discriminants t)
  (if (>= (length t) 4) (cadddr t) '()))
(define (task-type-constraints t)
  (if (>= (length t) 5) (car (cddddr t)) '()))
(define (make-task-value type)
  (vector 'task type (vector #f #f #f #f 15 #f #f)))
(define (make-task-value-like type value)
  ;; A conversion between a derived task type and its parent denotes the
  ;; same active task entity: share the canonical state vector while giving
  ;; the view the converted type descriptor.
  (if (eq? (task-value-type value) type)
      value
      (vector 'task type (vector-ref value 2))))
(define (task-value? v) (and (vector? v) (eq? (vector-ref v 0) 'task)))
(define (task-value-type v) (vector-ref v 1))
(define (task-value-identity v) (vector-ref v 2))
(define (task-value-resume v) (vector-ref (vector-ref v 2) 1))
(define (task-value-done? v) (vector-ref (vector-ref v 2) 2))
(define (task-value-frame v) (vector-ref (vector-ref v 2) 0))
(define (task-value-waiting? v) (vector-ref (vector-ref v 2) 3))
(define (task-value-set-resume! v k) (vector-set! (vector-ref v 2) 1 k))
(define (task-value-set-done! v flag) (vector-set! (vector-ref v 2) 2 flag))
(define (task-value-set-frame! v frame) (vector-set! (vector-ref v 2) 0 frame))
(define (task-value-set-waiting! v flag) (vector-set! (vector-ref v 2) 3 flag))
(define (task-value-priority v) (vector-ref (vector-ref v 2) 4))
(define (task-value-set-priority! v p) (vector-set! (vector-ref v 2) 4 p))
(define (task-value-env v) (vector-ref (vector-ref v 2) 5))
(define (task-value-set-env! v env) (vector-set! (vector-ref v 2) 5 env))
(define (task-value-pending-exception v) (vector-ref (vector-ref v 2) 6))
(define (task-value-set-pending-exception! v e) (vector-set! (vector-ref v 2) 6 e))

(define (profile-type-ultimate-base type)
  (let loop ((t type) (depth 0))
    (if (or (> depth 64) (not (pair? t)))
        t
        (let ((entry (let find ((es *type-base-descriptors*))
                       (cond ((null? es) #f)
                             ((eq? (caar es) t) (car es))
                             (else (find (cdr es)))))))
          (if entry
              (loop (cdr entry) (+ depth 1))
              t)))))

(define (anonymous-profile-type-name? name)
  (and (symbol? name)
       (let ((s (symbol->string name)))
         (and (>= (string-length s) 10)
              (string=? (substring s 0 10) "anonymous-")))))

(define (profile-type-compatible? a b)
  ;; Ada subprogram/entry profile matching compares the nominal identity of
  ;; each parameter type, ignoring subtype constraints but preserving derived
  ;; type distinctions.  Unconstrained subtypes map back to their ultimate
  ;; base descriptor; derived types keep their own identity.
  (cond
    ((not a) #t)
    ((not b) #t)
    ((eq? a b) #t)
    (else
     (let ((ba (profile-type-ultimate-base a))
           (bb (profile-type-ultimate-base b)))
       (or (eq? ba bb)
           (eq? (type-name ba) (type-name bb))
           (and (access-type? a) (access-type? b)
                (anonymous-profile-type-name? (type-name a))
                (anonymous-profile-type-name? (type-name b))
                (let ((da (access-type-designated a))
                      (db (access-type-designated b)))
                  (and da db (profile-type-compatible? da db)))))))))

(define (make-protected-type name discriminants ops components env
                            bindings template)
  (list 'protected-type name discriminants ops components env
        bindings template))
(define (protected-type? t)
  (and (pair? t) (eq? (car t) 'protected-type)))
(define (protected-type-discriminants t) (caddr t))
(define (protected-type-ops t) (cadddr t))
(define (protected-type-components t) (car (cddddr t)))
(define (protected-type-env t) (cadr (cddddr t)))
(define (protected-type-bindings t) (caddr (cddddr t)))
(define (protected-type-template t) (cadddr (cddddr t)))

(define (make-protected-value type frame)
  (vector 'protected-value type frame))
(define (protected-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'protected-value)))
(define (protected-value-type v) (vector-ref v 1))
(define (protected-value-frame v) (vector-ref v 2))

(define (make-class-wide-type name base) (list 'class-wide name base))
(define (class-wide-type? t) (and (pair? t) (eq? (car t) 'class-wide)))
(define (class-wide-base t) (caddr t))

(define (scalar-base t) (caddr t))
(define (scalar-low t) (cadddr t))
(define (scalar-high t) (car (cddddr t)))
(define (scalar-base-low t)
  (if (>= (length t) 7) (list-ref t 5) (scalar-low t)))
(define (scalar-base-high t)
  (if (>= (length t) 7) (list-ref t 6) (scalar-high t)))
(define (scalar-digits t)
  (if (>= (length t) 8) (list-ref t 7) #f))
(define (scalar-base-digits t)
  (if (>= (length t) 9) (list-ref t 8) (scalar-digits t)))
(define (scalar-delta t)
  (if (>= (length t) 10) (list-ref t 9) #f))
(define (scalar-base-delta t)
  (if (>= (length t) 11) (list-ref t 10) (scalar-delta t)))

(define (fixed-representation-small type)
  (let loop ((name (and (pair? type) (type-name type))) (depth 0))
    (and (symbol? name)
         (< depth 64)
         (let ((entry (assq name *type-representations*)))
           (let ((small (and entry (assq 'small (cdr entry)))))
             (or (and small
                      (let ((v (cdr small)))
                        (cond ((exact-rational? v)
                               (exact-rational->flonum v))
                              ((number? v) (inexact v))
                              (else #f))))
                 (let ((parent (assq name *derived-type-parents*)))
                   (and parent (loop (cdr parent) (+ depth 1))))))))))
(define (scalar-small-delta type)
  (let ((representation-small
         (and (scalar-type? type) (fixed-representation-small type)))
        (delta (and (scalar-type? type)
                    (or (scalar-base-delta type)
                        (scalar-delta type)))))
    (cond
      (representation-small representation-small)
      ((not delta) #f)
      ((scalar-digits type) (inexact delta))
      (else
       (let ((delta (inexact delta)))
         (let loop ((small 1.0))
           (cond ((> small delta) (loop (/ small 2.0)))
                 ((<= (* small 2.0) delta) (loop (* small 2.0)))
                 (else small))))))))

(define (quantize-fixed-value type value)
  (if (and (scalar-type? type)
           (eq? (scalar-base type) 'float)
           (scalar-delta type)
           (exact-rational? value))
      (quantize-fixed-value type (exact-rational->flonum value))
      (if (and (scalar-type? type)
               (eq? (scalar-base type) 'float)
               (scalar-delta type)
               (number-value? value))
          (let ((small (scalar-small-delta type)))
        (if (and small (> small 0.0))
            (let* ((raw (/ (inexact value) small))
                   (nearest (round raw))
                   (tolerance (* 1.0e-9 (max 1.0 (abs raw)))))
              (if (< (abs (- raw nearest)) tolerance)
                  (* small (inexact nearest))
                  (* small (inexact (truncate raw)))))
            (inexact value)))
          value)))
(define (enum-literals t) (caddr t))
(define (enum-low t)
  (if (>= (length t) 5) (list-ref t 3) 0))
(define (enum-high t)
  (if (>= (length t) 6) (list-ref t 4) (- (length (enum-literals t)) 1)))
(define (enum-base-name t)
  (if (>= (length t) 6) (list-ref t 5) (type-name t)))
(define (array-low t) (cadddr t))
(define (array-high t) (car (cddddr t)))
(define (array-element-type t) (cadr (cddddr t)))
(define (array-index-name t) (caddr t))
(define (array-base-name t)
  (if (>= (length t) 7) (list-ref t 6) (type-name t)))
(define (array-type-dims t)
  (if (and (>= (length t) 8) (list-ref t 7))
      (list-ref t 7)
      (list (list (array-index-name t) (array-low t) (array-high t)))))
(define (array-type-rank t) (length (array-type-dims t)))
(define (dims-length dims)
  (let loop ((dims dims) (n 1))
    (if (null? dims) n
        (let ((lo (discrete-position (cadr (car dims))))
              (hi (discrete-position (caddr (car dims)))))
          (loop (cdr dims) (* n (max 0 (+ (- hi lo) 1))))))))
(define (dims->type-dims name dims)
  (map (lambda (d)
         (if (dim-bounded? d)
             (list name (cadr d) (caddr d) #t)
             (list name (cadr d) (caddr d))))
       dims))
(define (record-fields t) (caddr t))
(define (record-discriminants t)
  (if (>= (length t) 4) (cadddr t) '()))
(define (record-variants t)
  (if (>= (length t) 5) (car (cddddr t)) #f))
(define (record-constraints t)
  (if (>= (length t) 6) (cadr (cddddr t)) '()))
(define (discriminated-record-type? t)
  (and (record-type? t) (pair? (record-discriminants t))))

(define (string-low t) (caddr t))
(define (string-high t) (cadddr t))

(define (make-enum-value type index)
  (vector 'enum type index))

(define (enum-char-index type character)
  (let loop ((literals (enum-literals type)) (index 0))
    (cond ((null? literals) #f)
          ((and (char? (car literals)) (char=? (car literals) character))
           index)
          (else (loop (cdr literals) (+ index 1))))))

(define (enum-char-value type character)
  (let ((index (enum-char-index type character)))
    (if index
        (make-enum-value type index)
        (ada-internal-error
         (string-append "character "
                        (string character)
                        " is not an enumeration literal of "
                        (symbol->string (type-name type)))))))

(define (enum-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'enum)))
(define (enum-value-type v) (vector-ref v 1))
(define (enum-value-index v) (vector-ref v 2))

(define (make-array-value type low high elems)
  (make-array-value-dims type (list (list 'index low high)) elems))
(define (make-array-value-dims type dims elems)
  (vector 'array type
          (cadr (car dims)) (caddr (car dims)) elems dims))
(define (dim-bounded? d)
  (and (pair? d)
       (or (and (>= (length d) 4) (list-ref d 3) #t)
           (and (cadr d) (caddr d) #t))))

(define (dim-unbounded? d)
  (not (dim-bounded? d)))

(define (array-value-dims v)
  (if (>= (vector-length v) 6)
      (vector-ref v 5)
      (list (list 'index (array-value-low v) (array-value-high v)))))
(define (array-value-total v)
  (vector-length (array-value-elems v)))

(define (character-array-type? type)
  (and (array-type? type)
       (let ((elem (array-element-type type)))
         (or (and (scalar-type? elem)
                  (eq? (scalar-base elem) 'character))
             (and (enum-type? elem)
                  (any (lambda (lit) (char? lit)) (enum-literals elem)))))))

(define (string->character-array type text)
  (let* ((dims (array-type-dims type))
         (n (string-length text))
         (elem-type (array-element-type type))
         (low (if (and (pair? dims)
                       (or (cadr (car dims))
                           (and (>= (length (car dims)) 4)
                                (list-ref (car dims) 3)
                                #t)))
                  (cadr (car dims))
                  1))
         (usable-dims
          (if (and (not (any (lambda (d) (dim-unbounded? d)) dims))
                   (= (dims-length dims) n))
              dims
              (list (list (array-index-name type) low
                          (+ low n -1)))))
         (elems (make-vector n)))
    (define (convert-char ch)
      (cond
        ((enum-type? elem-type)
         (let ((index (enum-char-index elem-type ch)))
           (if (and index
                    (>= index (enum-low elem-type))
                    (<= index (enum-high elem-type)))
               (make-enum-value elem-type index)
               (raise-constraint! "string literal not in component subtype"))))
        ((and (scalar-type? elem-type)
              (eq? (scalar-base elem-type) 'character))
         (if (and (or (not (scalar-low elem-type))
                      (>= (char->integer ch)
                          (char->integer (scalar-low elem-type))))
                  (or (not (scalar-high elem-type))
                      (<= (char->integer ch)
                          (char->integer (scalar-high elem-type)))))
             ch
             (raise-constraint! "string literal not in component subtype")))
        (else ch)))
    (let loop ((i 0))
      (when (< i n)
        (vector-set! elems i (convert-char (string-ref text i)))
        (loop (+ i 1))))
    (make-array-value-dims type usable-dims elems)))

(define (coerce-value-to-type type value)
  (let* ((value (if (and (scalar-type? type)
                         (eq? (scalar-base type) 'float)
                         (not (eq? (type-name type) 'ada.calendar.time))
                         (exact-rational? value))
                    (exact-rational->flonum value)
                    value))
         (value (quantize-fixed-value type value)))
    (cond
      ((and (character-array-type? type) (string? value))
       (string->character-array type value))
      (else value))))
(define (array-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'array)))
(define (array-value-type v) (vector-ref v 1))
(define (array-value-low v) (vector-ref v 2))
(define (array-value-high v) (vector-ref v 3))
(define (array-value-elems v) (vector-ref v 4))

(define (make-access-value type cell . level)
  (if (pair? level)
      (vector 'access type cell (car level))
      (vector 'access type cell)))
(define (access-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'access)))
(define (access-value-type v) (vector-ref v 1))
(define (access-value-cell v) (vector-ref v 2))
(define (access-value-level v)
  (if (> (vector-length v) 3) (vector-ref v 3) #f))
(define (null-access) (make-access-value #f #f))
(define (null-access? v)
  (and (access-value? v) (not (access-value-cell v))))
(define (dereference-access value)
  (if (null-access? value)
      (raise-constraint! "dereference of null access")
      (location-get (access-value-cell value))))
(define (access-designated-type v)
  (let ((type (access-value-type v)))
    (and type (access-type-designated type))))

(define (record-type-constrained? type)
  (or (pair? (record-constraints type))
      (and (memq (type-name type) *constrained-record-types*) #t)))

(define (make-record-value type fields)
  (vector 'record type fields (record-type-constrained? type) type))
(define (make-record-value-with-constrained type fields constrained?)
  (vector 'record type fields constrained? type))
(define (record-value? v)
  (and (vector? v) (eq? (vector-ref v 0) 'record)))
(define (record-value-type v) (vector-ref v 1))
(define (record-value-fields v) (vector-ref v 2))
(define (record-value-constrained? v)
  (and (>= (vector-length v) 4) (vector-ref v 3)))
(define (record-value-set-constrained! v flag)
  (if (>= (vector-length v) 4) (vector-set! v 3 flag)))
(define (record-value-tag v)
  (if (>= (vector-length v) 5) (vector-ref v 4) (record-value-type v)))
(define (record-value-set-tag! v type)
  (if (>= (vector-length v) 5) (vector-set! v 4 type)))
(define (record-field-location record field)
  (let ((entry (assq field (record-value-fields record))))
    (if entry
        (cdr entry)
        (raise-constraint! (string-append "no record component "
                                         (symbol->string field))))))

(define (make-container-vector-type name element-type index-type eq-proc first
                                   . capacity-arg)
  (list 'container-vector name element-type index-type eq-proc first
        (if (pair? capacity-arg) (car capacity-arg) #f)))
(define (container-vector-type? t)
  (and (pair? t) (eq? (car t) 'container-vector)))
(define (container-vector-type-element t) (caddr t))
(define (container-vector-type-index t) (cadddr t))
(define (container-vector-type-eq t) (list-ref t 4))
(define (container-vector-type-first t) (list-ref t 5))
(define (container-vector-type-capacity t)
  (and (>= (length t) 7) (list-ref t 6)))
(define (container-vector-type-bounded? t)
  (and (container-vector-type-capacity t) #t))
;; ---------------------------------------------------------------------------
;;; Container entry stores
;; ---------------------------------------------------------------------------
;; Container storage normally holds a dense vector of entries.  Maps and sets
;; need cheap insertion and deletion at arbitrary logical positions, so their
;; storage holds an order-statistic treap instead.  Both representations are
;; accessed through container-items-ref/set!; the treap keeps logical indices
;; stable and supports O(log n) index access, insertion and deletion.
;;
;; store: #(private-tag root count)
;; node:  #(entry-node entry left right size priority parent)
;;
;; Parent links give the logical index of a node (its rank) in O(log n),
;; which keeps cursor operations cheap when a hash index finds the node
;; directly.  Split and merge keep both the sizes and the parent links exact.

(define (make-entry-node entry left right priority)
  (vector 'entry-node entry left right
          (+ 1 (entry-node-size left) (entry-node-size right))
          priority #f))

(define (entry-node-entry n) (vector-ref n 1))

(define (entry-node-left n) (vector-ref n 2))

(define (entry-node-right n) (vector-ref n 3))

(define (entry-node-size n) (if n (vector-ref n 4) 0))

(define (entry-node-priority n) (vector-ref n 5))

(define (entry-node-parent n) (vector-ref n 6))

(define (entry-node-set-entry! n value) (vector-set! n 1 value))

(define (entry-node-set-parent! n value) (vector-set! n 6 value))

(define (entry-node-set-left! n value)
  (vector-set! n 2 value)
  (when value (entry-node-set-parent! value n)))

(define (entry-node-set-right! n value)
  (vector-set! n 3 value)
  (when value (entry-node-set-parent! value n)))

(define (entry-node-update-size! n)
  (vector-set! n 4
               (+ 1 (entry-node-size (entry-node-left n))
                  (entry-node-size (entry-node-right n)))))

(define (entry-node-rank n)
  (let loop ((node n) (rank (entry-node-size (entry-node-left n))))
    (let ((parent (entry-node-parent node)))
      (if (not parent)
          rank
          (if (eq? (entry-node-right parent) node)
              (loop parent
                    (+ rank 1 (entry-node-size (entry-node-left parent))))
              (loop parent rank))))))

;; Priorities only affect the treap shape, never the entry order.  A small
;; deterministic generator keeps runs reproducible without depending on a
;; random-number facility.
(define *entry-store-priority-state* 12345)

(define (entry-store-next-priority!)
  ;; Park-Miller: the product stays inside TR7's fixnum range.
  (let ((next (modulo (* *entry-store-priority-state* 48271)
                      2147483647)))
    (set! *entry-store-priority-state* next)
    next))

;; Split root into the first k entries and the rest.  Both results have no
;; parent; every node inside them keeps an exact parent link.
(define (entry-tree-split! root k)
  (if (not root)
      (cons #f #f)
      (let* ((left (entry-node-left root))
             (left-size (entry-node-size left)))
        (if (<= k left-size)
            (let* ((parts (entry-tree-split! left k))
                   (kept (car parts))
                   (moved (cdr parts)))
              (entry-node-set-left! root moved)
              (entry-node-update-size! root)
              (entry-node-set-parent! root #f)
              (cons kept root))
            (let* ((parts (entry-tree-split! (entry-node-right root)
                                             (- k left-size 1)))
                   (kept (car parts))
                   (moved (cdr parts)))
              (entry-node-set-right! root kept)
              (entry-node-update-size! root)
              (entry-node-set-parent! root #f)
              (cons root moved))))))

(define (entry-tree-merge! left right)
  (cond ((not left)
         (when right (entry-node-set-parent! right #f))
         right)
        ((not right)
         (entry-node-set-parent! left #f)
         left)
        ((< (entry-node-priority left) (entry-node-priority right))
         (entry-node-set-right!
          left (entry-tree-merge! (entry-node-right left) right))
         (entry-node-update-size! left)
         (entry-node-set-parent! left #f)
         left)
        (else
         (entry-node-set-left!
          right (entry-tree-merge! left (entry-node-left right)))
         (entry-node-update-size! right)
         (entry-node-set-parent! right #f)
         right)))

(define (entry-tree-ref root k)
  (let loop ((node root) (k k))
    (let* ((left (entry-node-left node))
           (left-size (entry-node-size left)))
      (cond ((< k left-size) (loop left k))
            ((= k left-size) (entry-node-entry node))
            (else (loop (entry-node-right node) (- k left-size 1)))))))

(define (entry-tree-node-ref root k)
  (let loop ((node root) (k k))
    (let* ((left (entry-node-left node))
           (left-size (entry-node-size left)))
      (cond ((< k left-size) (loop left k))
            ((= k left-size) node)
            (else (loop (entry-node-right node) (- k left-size 1)))))))

(define (entry-tree-set! root k value)
  (let loop ((node root) (k k))
    (let* ((left (entry-node-left node))
           (left-size (entry-node-size left)))
      (cond ((< k left-size) (loop left k))
            ((= k left-size) (entry-node-set-entry! node value))
            (else (loop (entry-node-right node) (- k left-size 1)))))))

(define (entry-tree-insert! root k entry)
  (let* ((parts (entry-tree-split! root k))
         (node (make-entry-node entry #f #f
                                (entry-store-next-priority!))))
    (entry-tree-merge! (entry-tree-merge! (car parts) node) (cdr parts))))

(define (entry-tree-delete-range! root k count)
  (if (<= count 0)
      root
      (let* ((before (entry-tree-split! root k))
             (removed (entry-tree-split! (cdr before) count)))
        (entry-tree-merge! (car before) (cdr removed)))))

(define (entry-tree->vector root n)
  (let ((out (make-vector n)))
    (let loop ((node root) (stack '()) (i 0))
      (cond ((or node (pair? stack))
             (if node
                 (loop (entry-node-left node) (cons node stack) i)
                 (let ((top (car stack)))
                   (vector-set! out i (entry-node-entry top))
                   (loop (entry-node-right top) (cdr stack) (+ i 1)))))
            (else out)))))

;; A private tag keeps entry stores distinct from ordinary vectors of the
;; same length that happen to contain similar symbols.
(define *container-entry-store-tag* (cons 'container-entry-store #f))

(define (container-entry-store? x)
  (and (vector? x) (>= (vector-length x) 3)
       (eq? (vector-ref x 0) *container-entry-store-tag*)))

(define (make-container-entry-store root count)
  (vector *container-entry-store-tag* root count #f))

(define (container-entry-store-count store) (vector-ref store 2))

(define (entry-node-tree-root node)
  (let loop ((n node))
    (let ((parent (entry-node-parent n)))
      (if parent (loop parent) n))))

(define (container-entry-store-node-at store i)
  (entry-tree-node-ref (vector-ref store 1) i))

(define (container-entry-store-entry-of-node node)
  (entry-node-entry node))

(define (container-entry-store-node-alive? store node)
  (and node
       (eq? (entry-node-tree-root node) (vector-ref store 1))))

(define (container-entry-store-node-rank store node)
  (and (container-entry-store-node-alive? store node)
       (entry-node-rank node)))

(define (container-entry-store-ref store i)
  (entry-tree-ref (vector-ref store 1) i))

(define (container-entry-store-hash-add! state hash node)
  (let ((buckets (vector-ref state 1)))
    (hash-table-set! buckets hash
                     (cons node (hash-table-ref/default buckets hash '())))))

(define (container-entry-store-hash-remove! state hash node)
  (let* ((buckets (vector-ref state 1))
         (bucket (hash-table-ref/default buckets hash '())))
    (if (null? bucket)
        #f
        (let ((remaining
               (let loop ((nodes bucket) (kept '()))
                 (cond ((null? nodes) (reverse kept))
                       ((eq? (car nodes) node)
                        (loop (cdr nodes) kept))
                       (else
                        (loop (cdr nodes)
                              (cons (car nodes) kept)))))))
          (if (null? remaining)
              (hash-table-delete! buckets hash)
              (hash-table-set! buckets hash remaining))))))

;; Attach a hash index to a store: entry-hash maps an entry to its hash
;; value.  The index follows every later insert, delete, replacement and
;; clear, so it never needs to be rebuilt by the map layer.
(define (container-entry-store-enable-hash-index! store entry-hash)
  (unless (vector-ref store 3)
    (let ((buckets (make-hash-table eqv?))
          (n (vector-ref store 2))
          (root (vector-ref store 1)))
      (let loop ((i 0))
        (when (< i n)
          (let* ((node (entry-tree-node-ref root i))
                 (hash (entry-hash (entry-node-entry node))))
            (hash-table-set! buckets hash
                             (cons node
                                   (hash-table-ref/default buckets hash '()))))
          (loop (+ i 1))))
      (vector-set! store 3 (vector entry-hash buckets)))))

(define (container-entry-store-hash-ref store hash entry-equal?)
  (let ((state (vector-ref store 3)))
    (and state
         (let ((bucket (hash-table-ref/default (vector-ref state 1) hash '())))
           (let loop ((nodes bucket))
             (cond ((null? nodes) #f)
                   ((entry-equal? (entry-node-entry (car nodes)))
                    (entry-node-rank (car nodes)))
                   (else (loop (cdr nodes)))))))))

(define (container-entry-store-set! store i value)
  (let ((state (vector-ref store 3))
        (root (vector-ref store 1)))
    (if (not state)
        (entry-tree-set! root i value)
        (let* ((node (entry-tree-node-ref root i))
               (hash-fn (vector-ref state 0))
               (old-hash (hash-fn (entry-node-entry node)))
               (new-hash (hash-fn value)))
          (entry-tree-set! root i value)
          (unless (eqv? old-hash new-hash)
            (container-entry-store-hash-remove! state old-hash node)
            (container-entry-store-hash-add! state new-hash node))))))

(define (container-entry-store-insert! store i entry)
  (let* ((root (entry-tree-insert! (vector-ref store 1) i entry))
         (node (entry-tree-node-ref root i))
         (state (vector-ref store 3)))
    (vector-set! store 1 root)
    (vector-set! store 2 (+ (vector-ref store 2) 1))
    (when state
      (container-entry-store-hash-add!
       state ((vector-ref state 0) entry) node))
    node))

(define (container-entry-store-delete-range! store i count)
  (let* ((n (vector-ref store 2))
         (i (max 0 (min i n)))
         (count (max 0 (min count (- n i))))
         (state (vector-ref store 3)))
    (when (> count 0)
      (when state
        (let ((hash-fn (vector-ref state 0))
              (root (vector-ref store 1)))
          (let loop ((k i))
            (when (< k (+ i count))
              (let* ((node (entry-tree-node-ref root k))
                     (hash (hash-fn (entry-node-entry node))))
                (container-entry-store-hash-remove! state hash node))
              (loop (+ k 1))))))
      (vector-set! store 1
                   (entry-tree-delete-range! (vector-ref store 1) i count))
      (vector-set! store 2 (- (vector-ref store 2) count)))))

(define (container-entry-store-clear! store)
  (vector-set! store 1 #f)
  (vector-set! store 2 0)
  (let ((state (vector-ref store 3)))
    (when state
      (vector-set! state 1 (make-hash-table eqv?)))))

(define (entry-tree-update-sizes! root)
  (let loop ((work (if root (list (cons 'visit root)) '())))
    (when (pair? work)
      (let ((task (car work))
            (rest (cdr work)))
        (if (eq? (car task) 'visit)
            (let* ((node (cdr task))
                   (left (entry-node-left node))
                   (right (entry-node-right node))
                   (more (cons (cons 'update node) rest))
                   (more (if right (cons (cons 'visit right) more) more))
                   (more (if left (cons (cons 'visit left) more) more)))
              (loop more))
            (begin
              (entry-node-update-size! (cdr task))
              (loop rest)))))))

(define (entry-tree-build-from-vector entries n)
  ;; Linear-time Cartesian-tree build from entries in sorted order.  Stack
  ;; nodes have increasing priority from bottom to top; each new node adopts
  ;; the popped suffix as its left subtree.
  (if (= n 0)
      #f
      (let loop ((i 0) (stack '()) (root #f))
        (if (>= i n)
            (begin
              (entry-tree-update-sizes! root)
              (when root (entry-node-set-parent! root #f))
              root)
            (let* ((node (make-entry-node (vector-ref entries i)
                                          #f #f
                                          (entry-store-next-priority!)))
                   (prio (entry-node-priority node)))
              (let pop ((st stack) (last #f))
                (if (and (pair? st)
                         (> (entry-node-priority (car st)) prio))
                    (pop (cdr st) (car st))
                    (begin
                      (if last (entry-node-set-left! node last))
                      (if (pair? st)
                          (begin
                            (entry-node-set-right! (car st) node)
                            (loop (+ i 1) (cons node st) root))
                          (begin
                            (entry-node-set-parent! node #f)
                            (loop (+ i 1) (cons node st) node)))))))))))

(define (container-entry-store->vector store)
  (entry-tree->vector (vector-ref store 1) (vector-ref store 2)))

(define (container-entry-store-from-vector items n)
  (let ((store (make-container-entry-store #f 0)))
    (when (> n 0)
      (vector-set! store 1 (entry-tree-build-from-vector items n))
      (vector-set! store 2 n))
    store))

(define (reset-entry-store-state!)
  (set! *entry-store-priority-state* 12345))

(define (container-entry-store-map store proc)
  (let* ((n (vector-ref store 2))
         (entries (entry-tree->vector (vector-ref store 1) n))
         (mapped (make-vector n)))
    (let loop ((i 0))
      (when (< i n)
        (vector-set! mapped i (proc (vector-ref entries i)))
        (loop (+ i 1))))
    (container-entry-store-from-vector mapped n)))

;; First index at which pred (monotonic over the entry order) is false.
(define (entry-tree-find-index root pred)
  (let loop ((node root) (base 0))
    (if (not node)
        base
        (let* ((left (entry-node-left node))
               (left-size (entry-node-size left)))
          (if (pred (entry-node-entry node))
              (loop (entry-node-right node) (+ base left-size 1))
              (loop left base))))))

(define (container-items-lower-bound items pred n)
  (if (container-entry-store? items)
      (entry-tree-find-index (vector-ref items 1) pred)
      (let loop ((lo 0) (hi n))
        (if (>= lo hi)
            lo
            (let ((mid (quotient (+ lo hi) 2)))
              (if (pred (vector-ref items mid))
                  (loop (+ mid 1) hi)
                  (loop lo mid)))))))

(define (container-items-ref items i)
  (if (container-entry-store? items)
      (container-entry-store-ref items i)
      (vector-ref items i)))

(define (container-items-set! items i value)
  (if (container-entry-store? items)
      (container-entry-store-set! items i value)
      (vector-set! items i value)))

(define (container-storage-item-count items)
  (if (container-entry-store? items)
      (container-entry-store-count items)
      (vector-length items)))

(define (make-container-storage capacity items)
  (vector 'container-storage capacity items #f
          (container-storage-item-count items)))
(define (container-storage? v)
  (and (vector? v) (>= (vector-length v) 3)
       (eq? (vector-ref v 0) 'container-storage)))
(define (container-storage-capacity v) (vector-ref v 1))
(define (container-storage-items v) (vector-ref v 2))
(define (container-storage-length v)
  (if (>= (vector-length v) 5)
      (vector-ref v 4)
      (vector-length (vector-ref v 2))))
(define (container-storage-set-capacity! v n) (vector-set! v 1 n))
(define (container-storage-set-items! v items)
  (vector-set! v 2 items)
  (if (>= (vector-length v) 5)
      (vector-set! v 4 (container-storage-item-count items))))
(define (container-storage-set-items-and-length! v items length)
  (vector-set! v 2 items)
  (if (>= (vector-length v) 5)
      (vector-set! v 4 length)))
(define (container-storage-set-length! v n)
  (if (>= (vector-length v) 5)
      (vector-set! v 4 n)))
(define (container-storage-ensure-backing! storage needed)
  ;; Grow the backing vector geometrically while preserving live entries.
  (let* ((items (container-storage-items storage))
         (cap (if (vector? items) (vector-length items) 0))
         (len (container-storage-length storage)))
    (when (> needed cap)
      (let* ((new-cap (max needed 4 (if (= cap 0) 1 (* cap 2))))
             (new (make-vector new-cap #f)))
        (let loop ((i 0))
          (when (< i len)
            (vector-set! new i (vector-ref items i))
            (loop (+ i 1))))
        (container-storage-set-items-and-length! storage new len)
        (when (> new-cap (container-storage-capacity storage))
          (container-storage-set-capacity! storage new-cap)))))
  storage)
(define (container-storage-tampered? v)
  (and (>= (vector-length v) 4) (vector-ref v 3)))
(define (container-storage-set-tampered! v flag)
  (if (>= (vector-length v) 4) (vector-set! v 3 flag)))
(define (make-container-vector-value type storage)
  (vector 'container-vector type storage))
(define (container-vector-value? v)
  (and (vector? v) (>= (vector-length v) 3)
       (eq? (vector-ref v 0) 'container-vector)))
(define (container-vector-value-type v) (vector-ref v 1))
(define (container-vector-storage v) (vector-ref v 2))
(define (make-container-cursor-type name vector-type)
  (list 'container-cursor name vector-type))
(define (container-cursor-type? t)
  (and (pair? t) (eq? (car t) 'container-cursor)))
(define (container-cursor-type-vector t) (caddr t))
(define (make-container-cursor-value type storage index . node-arg)
  (vector 'container-cursor type storage index
          (if (pair? node-arg) (car node-arg) #f)))
(define (container-cursor-value? v)
  (and (vector? v) (>= (vector-length v) 4)
       (eq? (vector-ref v 0) 'container-cursor)))
(define (container-cursor-value-type v) (vector-ref v 1))
(define (container-cursor-storage v) (vector-ref v 2))
(define (container-cursor-index v) (vector-ref v 3))
(define (container-cursor-node v)
  (and (>= (vector-length v) 5) (vector-ref v 4)))
(define (container-cursor-set-index! v index) (vector-set! v 3 index))
(define (container-cursor-set-node! v node)
  (if (>= (vector-length v) 5)
      (vector-set! v 4 node)))

;; ---------------------------------------------------------------------------
;;; Type checking
;; ---------------------------------------------------------------------------

(define (discrete-position value)
  (cond ((enum-value? value) (enum-value-index value))
        ((exact-integer-value? value) value)
        ((char? value) (char->integer value))
        ((boolean? value) (if value 1 0))
        (else value)))


(define (ada-integer-image n)
  (string-append (if (>= n 0) " " "") (number->string n)))

(define (justify-left s width)
  (if (>= (string-length s) width)
      s
      (string-append s (make-string (- width (string-length s)) #\space))))

(define (ada-float-image x)
  (if (= x 0.0)
      " 0.00000E+00"
      (let ((negative? (< x 0.0))
            (ax (abs x)))
        (let loop ((m ax) (e 0))
          (cond ((>= m 10.0) (loop (/ m 10.0) (+ e 1)))
                ((< m 1.0) (loop (* m 10.0) (- e 1)))
                (else
                 (let* ((scaled
                         (exact (floor (+ (* m 100000) 0.5))))
                        (scaled (if (>= scaled 1000000)
                                    (begin (set! e (+ e 1)) 100000)
                                    scaled))
                        (digits (number->string scaled))
                        (digits (string-append
                                 (make-string (max 0 (- 6 (string-length digits)))
                                              #\0)
                                 digits))
                        (mantissa (string-append (substring digits 0 1)
                                                 "."
                                                 (substring digits 1 6)))
                        (expstr (number->string (abs e)))
                        (expstr (if (< (string-length expstr) 2)
                                    (string-append "0" expstr)
                                    expstr))
                        (sign (if negative? "-" " ")))
                   (string-append sign mantissa "E"
                                  (if (>= e 0) "+" "-")
                                  expstr))))))))

(define *character-names*
  '#("NUL" "SOH" "STX" "ETX" "EOT" "ENQ" "ACK" "BEL"
     "BS" "HT" "LF" "VT" "FF" "CR" "SO" "SI"
     "DLE" "DC1" "DC2" "DC3" "DC4" "NAK" "SYN" "ETB"
     "CAN" "EM" "SUB" "ESC" "FS" "GS" "RS" "US"))

(define *character-names-128*
  '#("RESERVED_128" "RESERVED_129" "BPH" "NBH" "RESERVED_132" "NEL"
     "SSA" "ESA" "HTS" "HTJ" "VTS" "PLD" "PLU" "RI" "SS2" "SS3"
     "DCS" "PU1" "PU2" "STS" "CCH" "MW" "SPA" "EPA" "SOS"
     "RESERVED_153" "SCI" "CSI" "ST" "OSC" "PM" "APC"))

(define (character-name-for-code code)
  (cond
    ((< code 32) (vector-ref *character-names* code))
    ((= code 127) "DEL")
    ((and (>= code 128) (<= code 159))
     (vector-ref *character-names-128* (- code 128)))
    (else #f)))

(define (graphic-character? c)
  (let ((code (char->integer c)))
    (or (and (>= code 32) (<= code 126))
        (and (>= code 160) (<= code 255)))))

(define (ada-character-image c)
  (let* ((code (char->integer c))
         (name (character-name-for-code code)))
    ;; Graphic characters (including space) are quoted; only non-graphic
    ;; positions use their Ada name.
    (if (and name (not (graphic-character? c)))
        name
        (string-append "'" (string c) "'"))))

(define (ada-wide-character-image c)
  (let* ((code (char->integer c))
         (name (and (< code 160) (character-name-for-code code))))
    (if name
        name
        (if (< code 256)
            (string-append "'" (string c) "'")
            (let* ((digits
                    (let loop ((n code) (acc '()))
                      (if (= n 0)
                          acc
                          (loop (quotient n 16)
                                (cons (string-ref "0123456789ABCDEF"
                                                  (remainder n 16))
                                      acc)))))
                   (hex (list->string digits))
                   (hex (string-append
                         (make-string (max 0 (- 8 (string-length hex))) #\0)
                         hex)))
              (string-append "Hex_" hex))))))

(define (ada-character-value text max-code allow-hex)
  (define (check-code code)
    (if (and (exact-integer? code) (>= code 0) (<= code max-code))
        (integer->char code)
        (raise-constraint! "invalid character value")))
  (let ((s (let loop ((start 0) (end (string-length text)))
             (cond ((and (< start end)
                         (char=? (string-ref text start) #\space))
                    (loop (+ start 1) end))
                   ((and (< start end)
                         (char=? (string-ref text (- end 1)) #\space))
                    (loop start (- end 1)))
                   (else (substring text start end))))))
    (cond
      ((and (= (string-length s) 3)
            (char=? (string-ref s 0) #\')
            (char=? (string-ref s 2) #\'))
       (let ((c (string-ref s 1)))
         (if (<= (char->integer c) max-code)
             c
             (raise-constraint! "invalid character value"))))
      ((let loop ((code 0))
         (cond ((> code 159) #f)
               ((let ((name (character-name-for-code code)))
                  (and name (string-ci=? s name)
                       (check-code code))))
               (else (loop (+ code 1))))))
      ((and allow-hex
            (= (string-length s) 12)
            (string-ci=? (substring s 0 4) "HEX_"))
       (let ((digits (substring s 4 12)))
         (let loop ((i 0) (value 0))
           (if (= i (string-length digits))
               (check-code value)
               (let* ((c (char-downcase (string-ref digits i)))
                      (code (char->integer c))
                      (d (cond ((<= (char->integer #\0) code
                                    (char->integer #\9))
                                (- code (char->integer #\0)))
                               ((<= (char->integer #\a) code
                                    (char->integer #\f))
                                (+ 10 (- code (char->integer #\a))))
                               (else #f))))
                 (if d
                     (loop (+ i 1) (+ (* value 16) d))
                     (raise-constraint! "invalid character value")))))))
      (else (raise-constraint! "invalid character value")))))

(define (ada-image value type-name)
  (cond
    ((exact-integer-value? value) (ada-integer-image value))
    ((exact-rational? value)
     (ada-float-image (exact-rational->flonum value)))
    ((flonum-value? value) (ada-float-image value))
    ((boolean-value? value) (if value "TRUE" "FALSE"))
    ((char? value) (ada-character-image value))
    ((enum-value? value)
     (let* ((index (enum-value-index value))
            (literal (list-ref (enum-literals (enum-value-type value)) index)))
       (if (char? literal)
           (ada-character-image literal)
           (string-upcase (symbol->string literal)))))
    (else (ada-internal-error "no 'Image for this value"))))

;; ---------------------------------------------------------------------------
;;; Built-in packages
;; ---------------------------------------------------------------------------

(define (display-value value)
  (cond
    ((string? value) (display value))
    ((char? value) (display value))
    ((exact-integer-value? value) (display (ada-integer-image value)))
    ((exact-rational? value)
     (display (ada-float-image (exact-rational->flonum value))))
    ((flonum-value? value) (display (ada-float-image value)))
    ((boolean-value? value) (display (if value "TRUE" "FALSE")))
    ((enum-value? value)
     (display (ada-image value (enum-value-type value))))
    (else (display value))))

(define (ada-integer-base-image n base)
  (if (= base 10)
      (if (exact-integer-value? n)
          (number->string n)
          (number->string (round n)))
      (let* ((value (if (exact-integer-value? n) n (round n)))
             (negative (< value 0))
             (digits (string-upcase
                      (number->string (if negative (- value) value) base)))
             (text (string-append (number->string base) "#" digits "#")))
        (if negative (string-append "-" text) text))))

(define (pad-output-left text width)
  (if (>= (string-length text) width)
      text
      (string-append (make-string (- width (string-length text)) #\space)
                     text)))

(define (value->string-for-output value)
  (cond
    ((string? value) value)
    ((char? value) (string value))
    ((exact-integer-value? value) (ada-integer-image value))
    ((exact-rational? value)
     (ada-float-image (exact-rational->flonum value)))
    ((flonum-value? value) (ada-float-image value))
    ((boolean-value? value) (if value "TRUE" "FALSE"))
    ((enum-value? value) (ada-image value (enum-value-type value)))
    (else (display-to-string value))))


(define (decimal-fore low high)
  (let ((magnitude (max (abs (or low 0)) (abs (or high 0)))))
    (let loop ((value magnitude) (digits 1))
      (if (< value 10)
          ;; One column is always reserved for the sign (a space or '-').
          (+ digits 1)
          (loop (/ value 10) (+ digits 1))))))

(define (decimal-aft delta)
  (if (not delta)
      0
      (let loop ((value (/ 1.0 delta)) (digits 0))
        (if (<= value 1.0)
            (max 1 digits)
            (loop (/ value 10.0) (+ digits 1))))))


(define (make-field-default expr env type)
  (vector 'field-default expr env type))

(define (dim-count d)
  (max 0 (+ (- (discrete-position (caddr d))
               (discrete-position (cadr d))) 1)))

(define (integer-type-width low high)
  (if (and (number? low) (number? high) (> low high))
      0
      (max (string-length (ada-integer-image (or low 0)))
           (string-length (ada-integer-image (or high 0))))))

))
