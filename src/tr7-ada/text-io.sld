;;; text-io facade re-exporting focused family modules.
(define-library (tr7-ada text-io)
  (export ada-parse-number
          count-newlines
          fixed-type-aft-default
          fixed-type-fore-default
          format-fixed-render
          format-scientific-render
          host-file-lines
          host-write-text-file
          input-offset-for-line
          install-numeric-io-package!
          install-text-io-child-packages!
          install-text-io-package!
          join-lines
          make-text-file
          numeric-target-value
          pad-output-zero
          parse-numeric-string-token
          positive-integer-digits
          render-floating-image
          scale-power10
          scientific-parts
          text-file-buffer
          text-file-col
          text-file-flush!
          text-file-input-char
          text-file-input-offset
          text-file-input-text
          text-file-kind
          text-file-line
          text-file-line-length
          text-file-lines
          text-file-mode
          text-file-name
          text-file-new-line!
          text-file-open?
          text-file-page
          text-file-page-length
          text-file-position
          text-file-put!
          text-file-read-token
          text-file-set-buffer!
          text-file-set-col!
          text-file-set-input-offset!
          text-file-set-input-text!
          text-file-set-kind!
          text-file-set-line!
          text-file-set-line-length!
          text-file-set-lines!
          text-file-set-mode!
          text-file-set-name!
          text-file-set-open!
          text-file-set-page!
          text-file-set-page-length!
          text-file-set-position!
          text-file-sync-position!
          text-file-unread-char
          text-file?
          text-input-number
          text-io-new-line-args
          text-io-output-newline!
          text-io-output-text!
          text-io-read-line!)
  (import (scheme base)
          (scheme char)
          (scheme write)
          (scheme file)
          (tr7-ada util)
          (tr7-ada state)
          (tr7-ada values)
          (tr7-ada types)
          (tr7-ada env)
          (tr7-ada text-io-model)
          (tr7-ada text-io-packages)
          (tr7-ada text-io-numeric)
          )
  (begin))
