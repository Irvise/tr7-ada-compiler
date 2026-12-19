;;; Expression-level array bounds validation, index-subtype checks and array canonical/Fortran offset helpers.
(define-library (tr7-ada evaluator-expression-bounds)
  (export array-canonical-offsets
          bound-in-index-subtype?
          check-null-string-index-bounds!
          coerce-allocator-array-result
          constrained-access-subtype?
          dim-null-range?
          validate-array-dim-bounds!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (scheme inexact)
          (srfi 69)
          (only (tr7-ada util) caddr)
          (only (tr7-ada state) *fortran-array-types*)
          (only (tr7-ada values) any iota number-value? raise-constraint! type-name)
          (only (tr7-ada types) access-type-designated access-type? array-type-dims array-type? array-value-dims array-value-elems array-value-type character-array-type? dim-count dim-unbounded? enum-high enum-low enum-type? enum-value-index enum-value? make-array-value-dims scalar-high scalar-low scalar-type?)
          (only (tr7-ada env) lookup-type)
          (only (tr7-ada runtime-values) comparison-value)
          (only (tr7-ada evaluator-types) derived-type-parent)
          (only (tr7-ada evaluator-operators) modulus-for-type)
          )
  (begin

(define (dim-null-range? low high)
  (and low high
       (let ((lv (comparison-value low))
             (hv (comparison-value high)))
         (and lv hv (> lv hv)))))
(define (validate-array-dim-bounds! dims env)
  (for-each
   (lambda (d)
     (let* ((low (cadr d))
            (high (caddr d))
            (name (car d))
            (index-type (and (symbol? name) (lookup-type name env))))
       (when (and index-type low high
                  (cond
                    ((scalar-type? index-type)
                     (and (number-value? low) (number-value? high)))
                    ((enum-type? index-type)
                     (and (enum-value? low) (enum-value? high)))
                    (else #f)))
         (unless (dim-null-range? low high)
           (unless (and (bound-in-index-subtype? low index-type)
                        (bound-in-index-subtype? high index-type))
             (raise-constraint!
              "array bound outside index subtype"))))))
   dims))
(define (constrained-access-subtype? type env)
  (and (access-type? type)
       (let ((designated (access-type-designated type)))
         (or
          (let ((base (lookup-type (type-name type) env)))
            (and (access-type? base)
                 (not (equal? (access-type-designated base) designated))))
          (let loop ((parent-name (derived-type-parent (type-name type))))
            (and parent-name
                 (let ((parent (lookup-type parent-name env)))
                   (and (access-type? parent)
                        (or (not (equal? (access-type-designated parent)
                                         designated))
                            (loop (derived-type-parent parent-name)))))))))))
(define (coerce-allocator-array-result expected value env exact-bounds?)
  (let* ((target-dims (array-type-dims expected))
         (source-dims (array-value-dims value)))
    (unless (= (length target-dims) (length source-dims))
      (raise-constraint! "allocator array rank mismatch"))
    (if (not (any (lambda (d) (dim-unbounded? d))
                  target-dims))
        (begin
          (for-each
           (lambda (td sd)
             (if exact-bounds?
                 (unless (and (= (comparison-value (cadr td))
                                 (comparison-value (cadr sd)))
                              (= (comparison-value (caddr td))
                                 (comparison-value (caddr sd))))
                   (raise-constraint!
                    "allocator array bounds mismatch"))
                 (unless (= (dim-count td) (dim-count sd))
                   (raise-constraint!
                    "allocator array length mismatch"))))
           target-dims source-dims)
          (make-array-value-dims expected target-dims
                                 (array-value-elems value)))
        (begin
          (validate-array-dim-bounds! source-dims env)
          value))))
(define (check-null-string-index-bounds! expected text env)
  (when (and (array-type? expected)
             (string? text)
             (= (string-length text) 0)
             (character-array-type? expected))
    (let* ((dims (array-type-dims expected))
           (index-name (and (pair? dims) (caar dims)))
           (index-type (and (symbol? index-name)
                            (guard (e (#t #f))
                              (lookup-type index-name env)))))
      (when (and index-type
                 (scalar-type? index-type)
                 (modulus-for-type index-type))
        (raise-constraint!
         "null string literal with modular index subtype")))))
(define (fortran-array-offsets dims)
  (let* ((counts (map dim-count dims))
         (strides
          (let loop ((cs (reverse counts)) (stride 1) (acc '()))
            (if (null? cs)
                acc
                (loop (cdr cs) (* stride (car cs)) (cons stride acc)))))
         (tuples
          (let build ((cs counts))
            (if (null? cs)
                '(())
                (let ((c (car cs))
                      (rests (build (cdr cs))))
                  (let loop ((rs rests) (acc '()))
                    (if (null? rs)
                        (reverse acc)
                        (let p-loop ((p 0) (a acc))
                          (if (= p c)
                              (loop (cdr rs) a)
                              (p-loop (+ p 1)
                                      (cons (cons p (car rs)) a)))))))))))
    (map (lambda (pos)
           (let loop ((ps pos) (ss strides) (off 0))
             (if (null? ps)
                 off
                 (loop (cdr ps) (cdr ss)
                       (+ off (* (car ps) (car ss)))))))
         tuples)))
(define (array-canonical-offsets array)
  (let ((elems (array-value-elems array)))
    (if (memq (type-name (array-value-type array))
              *fortran-array-types*)
        (fortran-array-offsets (array-value-dims array))
        (iota (vector-length elems)))))
(define (bound-in-index-subtype? value index-type)
  (cond
    ((scalar-type? index-type)
     (let ((low (scalar-low index-type))
           (high (scalar-high index-type)))
       (and (or (not low)
                (>= (comparison-value value) (comparison-value low)))
            (or (not high)
                (<= (comparison-value value) (comparison-value high))))))
    ((enum-type? index-type)
     (and (enum-value? value)
          (>= (enum-value-index value) (enum-low index-type))
          (<= (enum-value-index value) (enum-high index-type))))
    (else #t)))

))
