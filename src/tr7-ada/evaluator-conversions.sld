;;; Value and type conversions, array conversion dimensions and allocator checks.
(define-library (tr7-ada evaluator-conversions)
  (export convert-value
          eval-conversion)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (only (tr7-ada util) ada-internal-error caddr)
          (only (tr7-ada state) *tagged-type-parents*)
          (only (tr7-ada exact-numbers) exact-rational? numeric-compare)
          (only (tr7-ada numeric-support) asan-flonum numeric-real?)
          (only (tr7-ada values) exact-integer-value? flonum-value? location-get location-type make-cell procedure-value? raise-constraint! raise-program-error! type-name)
          (only (tr7-ada types) access-type-designated access-type? access-value-cell access-value-level access-value? array-type-dims array-type? array-value-dims array-value-elems array-value? class-wide-base class-wide-type? dim-count enum-char-value enum-high enum-low enum-type? enum-value-index enum-value? make-access-value make-array-value-dims make-enum-value make-record-value make-record-value-with-constrained make-task-value null-access? record-type? record-value-constrained? record-value-fields record-value-set-tag! record-value-tag record-value? scalar-base scalar-high scalar-low scalar-type? string-high string-low string-type? task-type? task-value-done? task-value-frame task-value-resume task-value-set-done! task-value-set-frame! task-value-set-resume! task-value-set-waiting! task-value-type task-value-waiting? task-value?)
          (only (tr7-ada env) lookup-type)
          (only (tr7-ada strings) register-string-lower-bound! string-lower-bound)
          (only (tr7-ada runtime-values) comparison-value designated-subtype-accepts? record-descendant-of? record-is-covered? require-type type-accepts?)
          (only (tr7-ada evaluator-types) access-type-accessibility-level check-runtime-predicates!)
          (only (tr7-ada evaluator-expression-bounds) bound-in-index-subtype? dim-null-range?)
          (only (tr7-ada evaluator-expression-indexing) eval-positional-values)
          )
  (begin

(define (array-conversion-dims target-dims source-dims env strict)
  (if (not (= (length target-dims) (length source-dims)))
      (raise-constraint! "array conversion rank mismatch"))
  (let loop ((ts target-dims) (ss source-dims) (acc '()))
    (if (null? ts)
        (reverse acc)
        (let* ((td (car ts))
               (sd (car ss))
               (name (car td))
               (tlow (cadr td))
               (thigh (caddr td))
               (slow (cadr sd))
               (shigh (caddr sd)))
          (cond
            ((and tlow thigh)
             (if strict
                 (if (or (not (= (comparison-value slow)
                                 (comparison-value tlow)))
                         (not (= (comparison-value shigh)
                                 (comparison-value thigh))))
                     (raise-constraint! "array bounds do not match subtype")
                     (loop (cdr ts) (cdr ss)
                           (cons (list name tlow thigh) acc)))
                 (if (not (= (dim-count td) (dim-count sd)))
                     (raise-constraint!
                      "array conversion dimension length mismatch")
                     (loop (cdr ts) (cdr ss)
                           (cons (list name tlow thigh) acc)))))
            (else
             (let ((index-type (and (symbol? name)
                                    (lookup-type name env))))
               (when (and index-type
                          (not (dim-null-range? slow shigh))
                          (not (and (bound-in-index-subtype? slow index-type)
                                    (bound-in-index-subtype? shigh index-type))))
                 (raise-constraint!
                  "array conversion bound outside index subtype")))
             (if strict
                 (loop (cdr ts) (cdr ss)
                       (cons (list name tlow thigh) acc))
                 (loop (cdr ts) (cdr ss)
                       (cons (list name slow shigh) acc)))))))))
(define (access-conversion-ok? designated-type value env)
  (if (or (not designated-type) (null-access? value))
      #t
      (let ((designated-value (location-get (access-value-cell value))))
        (or (procedure-value? designated-value)
            (designated-subtype-accepts? designated-type designated-value)))))
(define (convert-value type value env strict)
      (cond
        ((and (scalar-type? type) (eq? (scalar-base type) 'integer))
         (cond ((exact-integer-value? value)
                (require-type type value "conversion"))
               ((or (flonum-value? value) (exact-rational? value))
                (let ((low (scalar-low type))
                      (high (scalar-high type)))
                  (when (or (and low (> 0 (numeric-compare value low)))
                            (and high (< 0 (numeric-compare value high))))
                    (raise-constraint! "integer conversion out of range"))
                  (let ((fv (asan-flonum value)))
                    (when (or (> fv 1.0e18) (< fv -1.0e18))
                      (raise-constraint! "integer conversion out of range"))
                    (let ((rounded
                           (if (>= fv 0.0)
                               (exact (floor (+ fv 0.5)))
                               (exact (ceiling (- fv 0.5))))))
                      (require-type type rounded "conversion")))))
               (else (ada-internal-error "cannot convert to integer"))))
        ((and (scalar-type? type) (eq? (scalar-base type) 'float))
         (cond
           ((not (numeric-real? value))
            (ada-internal-error "cannot convert to float"))
           (else (require-type type (asan-flonum value) "conversion"))))
        ((and (scalar-type? type) (eq? (scalar-base type) 'character))
         (if (char? value)
             (require-type type value "conversion")
             (ada-internal-error "cannot convert to character")))
        ((and (scalar-type? type) (eq? (scalar-base type) 'boolean))
         (require-type type value "conversion"))
        ((enum-type? type)
         (let ((result
                (cond ((enum-value? value)
                       (let ((index (enum-value-index value)))
                         (if (or (< index (enum-low type))
                                 (> index (enum-high type)))
                             (raise-constraint!
                              "enumeration value outside target subtype")
                             (make-enum-value type index))))
                      ((char? value)
                       (let ((converted (enum-char-value type value)))
                         (if (or (< (enum-value-index converted)
                                    (enum-low type))
                                 (> (enum-value-index converted)
                                    (enum-high type)))
                             (raise-constraint!
                              "enumeration value outside target subtype")
                             converted)))
                      (else
                       (ada-internal-error
                        "cannot convert to enumeration type")))))
           (check-runtime-predicates! type result "conversion")
           result))
        ((class-wide-type? type)
         (let ((base (class-wide-base type)))
           (cond
             ((record-value? value)
              (let ((tag (record-value-tag value)))
                (if (record-is-covered? tag (type-name base))
                    (if (and (pair? tag) (record-type? tag))
                        (let ((result
                               (make-record-value-with-constrained
                                tag (record-value-fields value)
                                (record-value-constrained? value))))
                          (record-value-set-tag! result tag)
                          result)
                        value)
                    (raise-constraint!
                     "class-wide conversion tag not covered by target type"))))
             ((task-value? value)
              (if (record-is-covered? (task-value-type value)
                                      (type-name base))
                  value
                  (raise-constraint!
                   "class-wide conversion tag not covered by target type")))
             (else
              (if (type-accepts? type value)
                  value
                  (raise-constraint!
                   "class-wide conversion value mismatch"))))))
        ((record-type? type)
         (if (not (record-value? value))
             (ada-internal-error "cannot convert to record type")
             (let ((result
                    (make-record-value
                     type
                     (map (lambda (entry)
                            (cons (car entry)
                                  (make-cell (location-type (cdr entry)) #t
                                             (location-get (cdr entry)))))
                          (record-value-fields value)))))
               (record-value-set-tag! result (record-value-tag value))
               (when (and (assq (type-name type) *tagged-type-parents*)
                          (not (record-descendant-of?
                                (record-value-tag value)
                                (type-name type))))
                 (raise-constraint!
                  "tagged conversion tag not covered by target type"))
               (if (not (type-accepts? type result))
                   (raise-constraint!
                    "record conversion constraint mismatch")
                   (begin
                     (check-runtime-predicates! type result "conversion")
                     result)))))
        ((access-type? type)
         (if (not (access-value? value))
             (ada-internal-error "cannot convert to access type")
             (let ((operand-level (access-value-level value))
                   (target-level (access-type-accessibility-level type)))
               (when (and operand-level target-level
                          (> operand-level target-level))
                 (raise-program-error! "accessibility check failed"))
               (if (null-access? value)
                   (make-access-value type #f)
                   (if (not (access-conversion-ok?
                             (access-type-designated type) value env))
                       (raise-constraint!
                        "access conversion constraint mismatch")
                       (let ((result
                              (make-access-value type (access-value-cell value)
                                                 operand-level)))
                         (check-runtime-predicates! type result "conversion")
                         result))))))
        ((array-type? type)
         (if (not (array-value? value))
             (ada-internal-error "cannot convert to array type")
             (let ((dims (array-conversion-dims
                          (array-type-dims type)
                          (array-value-dims value)
                          env strict)))
               (let ((result
                      (make-array-value-dims type dims
                                             (array-value-elems value))))
                 (check-runtime-predicates! type result "conversion")
                 result))))
        ((string-type? type)
         (cond
           ((string? value)
            (let ((low (string-low type))
                  (high (string-high type)))
              (if (and low high
                       (not (= (string-length value)
                               (max 0 (+ (- high low) 1)))))
                  (raise-constraint! "string conversion length mismatch")
                  (let ((result (string-copy value)))
                    (register-string-lower-bound!
                     result (or low (string-lower-bound value)))
                    (check-runtime-predicates! type result "conversion")
                    result))))
           ((char? value)
            (let ((result (string value)))
              (register-string-lower-bound! result 1)
              (check-runtime-predicates! type result "conversion")
              result))
           (else (ada-internal-error "cannot convert to string type"))))
        ((task-type? type)
         (if (not (task-value? value))
             (ada-internal-error "cannot convert to task type")
             (let ((result (make-task-value type)))
               (task-value-set-resume! result (task-value-resume value))
               (task-value-set-done! result (task-value-done? value))
               (task-value-set-frame! result (task-value-frame value))
               (task-value-set-waiting! result (task-value-waiting? value))
               result)))
        (else (ada-internal-error "unsupported type conversion")))
)
(define (eval-conversion type args env . strict-arg)
  (let ((strict (and (pair? strict-arg) (car strict-arg))))
    (let ((values (eval-positional-values args env)))
      (if (not (= (length values) 1))
          (ada-internal-error "type conversion takes one argument"))
      (convert-value type (car values) env strict))))

))
