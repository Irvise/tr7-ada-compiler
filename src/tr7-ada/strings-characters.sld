;;; strings-characters facade re-exporting focused family modules.
(define-library (tr7-ada strings-characters)
  (export *latin1-names*
          editing-bracket-ok?
          editing-uppercase-string
          editing-valid-picture?
          install-characters-handling!
          install-editing-package!
          install-wide-strings-package!
          install-wide-wide-package!
          latin1-basic-char
          latin1-lower-char
          latin1-upper-char
          make-picture
          picture-value-flag
          picture-value-string
          picture-value?
          string-char-position
          string-index-char
          wide-wide-classification
          wide-wide-lower-char
          wide-wide-map-string
          wide-wide-upper-char)
  (import (scheme base)
          (scheme char)
          (scheme write)
          (srfi 69)
          (tr7-ada util)
          (tr7-ada state)
          (tr7-ada values)
          (tr7-ada types)
          (tr7-ada env)
          (tr7-ada strings-core)
          (tr7-ada strings-editing)
          (tr7-ada strings-wide)
          (tr7-ada strings-latin1)
          )
  (begin))
