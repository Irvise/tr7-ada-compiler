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
  (import
          (scheme base)
          (scheme char)
          (scheme write)
          (srfi 69)
          (only (tr7-ada strings-editing) editing-bracket-ok? editing-uppercase-string editing-valid-picture? install-editing-package! make-picture picture-value-flag picture-value-string picture-value? string-char-position string-index-char)
          (only (tr7-ada strings-wide) install-wide-strings-package! install-wide-wide-package! wide-wide-classification wide-wide-lower-char wide-wide-map-string wide-wide-upper-char)
          (only (tr7-ada strings-latin1) *latin1-names* install-characters-handling! latin1-basic-char latin1-lower-char latin1-upper-char)
          )
  (begin))
