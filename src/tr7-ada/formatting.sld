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
  (import (scheme base)
          (scheme char)
          (scheme write)
          (tr7-ada util)
          (tr7-ada state)
          (tr7-ada exact-numbers)
          (tr7-ada values)
          (tr7-ada types)
          (tr7-ada env)
          (tr7-ada text-io)
          (tr7-ada strings)
          (tr7-ada formatting-decimal)
          (tr7-ada formatting-bounded)
          )
  (begin))
