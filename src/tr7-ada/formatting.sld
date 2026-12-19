;;; formatting facade re-exporting focused family modules.
(define-library (tr7-ada formatting)
  (export bounded-replicate-text
          bounded-trim-sets
          bounded-truncate
          decimal-image-render
          decimal-image-string
          decimal-round-split
          decimal-valid-picture-value?
          install-bounded-io-package!
          install-bounded-package!
          install-decimal-output-instance!
          install-unbounded-io-package!)
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (only (tr7-ada formatting-decimal) decimal-image-render decimal-image-string decimal-round-split decimal-valid-picture-value? install-decimal-output-instance!)
          (only (tr7-ada formatting-bounded) bounded-replicate-text bounded-trim-sets bounded-truncate install-bounded-io-package! install-bounded-package! install-unbounded-io-package!)
          )
  (begin))
