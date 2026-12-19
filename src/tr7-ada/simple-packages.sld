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
  (import
          (scheme base)
          (only (tr7-ada packages-time) calendar-arithmetic-difference-values calendar-split-day-duration-values calendar-split-time-values install-calendar-arithmetic-package! install-calendar-formatting-package! install-calendar-package! install-calendar-time-zones-package! install-real-time-package!)
          (only (tr7-ada packages-system) environment-variables-list install-assertions-package! install-command-line-package! install-directories-package! install-environment-variables-package!)
          (only (tr7-ada packages-tasking-meta) current-active-priority current-priority install-dynamic-priorities-package! install-exceptions-package! install-synchronous-task-control-package! install-tags-package! install-task-identification-package! lookup-tag-name make-registered-tag make-tag mark-tagged-type! raise-tag-error! set-active-priority! set-current-priority! tag-name-for-type tag-origin-name tag-type? tag-value-name tag-value? tagged-type-parent)
          )
  (begin))
