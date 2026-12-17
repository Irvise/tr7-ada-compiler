;;; Lightweight predefined packages facade.
(define-library (tr7-ada simple-packages)
  (export
    install-calendar-package!
    install-calendar-formatting-package!
    install-calendar-time-zones-package!
    install-calendar-arithmetic-package!
    calendar-split-time-values
    calendar-split-day-duration-values
    calendar-arithmetic-difference-values
    install-real-time-package!
    install-synchronous-task-control-package!
    install-dynamic-priorities-package!
    install-exceptions-package!
    install-directories-package!
    current-priority
    set-current-priority!
    current-active-priority
    set-active-priority!
    install-assertions-package!
    install-command-line-package!
    install-environment-variables-package!
    environment-variables-list
    install-task-identification-package!
    install-tags-package!
    make-tag
    tag-value?
    tag-value-name
    tag-type?
    tag-origin-name
    tag-name-for-type
    make-registered-tag
    lookup-tag-name
    raise-tag-error!
    mark-tagged-type!
    tagged-type-parent)
  (import (scheme base)
          (tr7-ada packages-time)
          (tr7-ada packages-system)
          (tr7-ada packages-tasking-meta))
  (begin))
