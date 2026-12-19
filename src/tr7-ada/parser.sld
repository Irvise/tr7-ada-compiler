;; Facade preserving the public parser API.
(define-library (tr7-ada parser)
  (export parse-source parse-source-units)
  (import
          (scheme base)
          (rename (tr7-ada parser-unit)
                  (parse-source unit-parse-source)
                  (parse-source-units unit-parse-source-units))
          )
  (begin
    (define (parse-source-units source)
      (unit-parse-source-units source))
    (define (parse-source source)
      (unit-parse-source source))))
