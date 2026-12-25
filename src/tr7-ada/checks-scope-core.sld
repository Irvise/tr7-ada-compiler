;;; Scope data model, name/export collection, package visibility and import/use resolution helpers.
(define-library (tr7-ada checks-scope-core)
  (export *known-package-names*
          *package-body-exports*
          *package-derived-parents*
          *package-exports*
          *private-type-names*
          *qualified-type-categories*
          *package-spec-contexts*
          *package-spec-uses*
          *generic-subprogram-returns*
          *predefined-package-names*
          *package-value-types*
          *predefined-type-names*
          *predefined-value-names*
          *protected-exports*
          *unit-contexts*
          *unit-decl-exports*
          check-expression-category
          call-with-private-view
          collect-decl-list-names
          collect-decl-list-public-names
          collect-decl-list-value-types
          collect-package-body-exports
          collect-package-derived-parents
          collect-package-exports
          collect-package-spec-uses
          collect-protected-exports
          collect-unit-access-type-names
          collect-unit-package-names
          decl-direct-value-names
          derived-parent-package
          discriminant-names
          dotted-package-prefix
          expression-category
          list-drop
          list-head
          make-scope
          parameter-value-types
          scope-add-exports
          scope-add-package
          scope-add-package-alias
          scope-add-meta
          scope-add-type-categories
          scope-add-value-types
          scope-add-values
          scope-apply-contexts
          scope-apply-decl-uses
          scope-has-type?
          scope-import-package
          scope-lookup-body-package
          collect-decl-type-categories
          scope-lookup-package
          scope-lookup-type-category
          type-def-category
          type-spec-category
          scope-lookup-meta
          scope-lookup-value-type
          scope-lookup-visible-package
          scope-package-body-exports-transitive
          scope-package-exports-transitive
          set-known-package-names!
          set-package-body-exports!
          set-package-derived-parents!
          set-package-exports!
          set-package-spec-contexts!
          set-package-spec-uses!
          set-private-type-names!
          set-protected-exports!
          set-qualified-type-categories!
          set-generic-subprogram-returns!
          record-package-value-types!
          set-package-value-types!
          package-value-types-entry
          set-unit-contexts!
          set-unit-decl-exports!
          unit-contexts-entry
          unit-decl-exports-entry
          package-spec-contexts-entry
          package-spec-uses-entry
          scope-push-value-frame
          scope-visible-name?
          static-check-use)
  (import
          (scheme base)
          (scheme char)
          (only (tr7-ada util) append-reverse cadddr caddr cddddr package-first-name package-parent-name string-prefix?)
          (only (tr7-ada character-names) *latin1-names*)
          (only (tr7-ada checks-core) check-error dotted-symbol? dotted-symbol-suffix known-object-name? unwrap-limited-def)
          (srfi 69)
          )
  (begin

(define (concat-segments segments)
  ;; Join SEGMENTS, which hold their pieces newest-first, into one list.
  (let loop ((segs (reverse segments)) (acc '()))
    (if (null? segs)
        acc
        (loop (cdr segs) (append (car segs) acc)))))

(define *known-package-names* '())

(define *generic-subprogram-returns* '())

(define (set-generic-subprogram-returns! value)
  (set! *generic-subprogram-returns* value))

(define *package-value-types* '())

(define (set-package-value-types! value)
  (set! *package-value-types* value))

(define (record-package-value-types! name bindings)
  (when (and (symbol? name) (pair? bindings))
    (set! *package-value-types*
          (cons (cons name bindings)
                (let loop ((es *package-value-types*) (acc '()))
                  (cond ((null? es) (reverse acc))
                        ((eq? (caar es) name) (loop (cdr es) acc))
                        (else (loop (cdr es) (cons (car es) acc)))))))))

(define (package-value-types-entry name)
  (let ((entry (assq name *package-value-types*)))
    (and entry (cdr entry))))

(define *predefined-package-names*
  '(ada system standard interfaces ascii
    calendar formatting time_zones arithmetic real_time synchronous_task_control dynamic_priorities tags exceptions assertions finalization text_io integer_text_io
    directories hierarchical_file_names wide_text_io
    containers vectors indefinite_vectors doubly_linked_lists indefinite_doubly_linked_lists bounded_doubly_linked_lists indefinite_holders indefinite_multiway_trees indefinite_ordered_maps indefinite_hashed_maps indefinite_ordered_sets indefinite_hashed_sets multiway_trees bounded_multiway_trees ordered_maps hashed_maps bounded_ordered_maps bounded_hashed_maps bounded_vectors bounded_ordered_sets hashed_sets bounded_hashed_sets ordered_sets synchronized_queue_interfaces unbounded_synchronized_queues bounded_synchronized_queues unbounded_priority_queues bounded_priority_queues generic_keys
    command_line environment_variables complex_io bounded_io unbounded_io
    float_text_io editing strings maps fixed unbounded latin_1 handling
    characters conversions numerics float_random discrete_random
    elementary_functions long_elementary_functions
    long_long_elementary_functions complex_types complex_elementary_functions
    wide_maps wide_fixed wide_unbounded wide_wide_maps wide_wide_fixed
    wide_characters wide_wide_characters))

(define (collect-package-names tree acc)
  (cond
    ((not (pair? tree)) acc)
    ((symbol? (car tree))
     (let* ((tag (car tree))
            (acc
             (case tag
               ((package-spec package-body package-rename package-instantiation
                 generic-package-decl)
                (cons (cadr tree) acc))
               (else acc))))
       (collect-package-names (cdr tree) acc)))
    (else
     (collect-package-names (car tree)
                            (collect-package-names (cdr tree) acc)))))

(define (collect-unit-package-names units)
  (let loop ((ts units) (acc '()))
    (if (null? ts)
        acc
        (loop (cdr ts) (collect-package-names (car ts) acc)))))

(define (package-visible? name)
  (or (memq name *predefined-package-names*)
      (memq name *known-package-names*)
      (memq (package-first-name name) *known-package-names*)
      (string-prefix? "ada." (symbol->string name))
      (string-prefix? "system." (symbol->string name))
      (string-prefix? "standard." (symbol->string name))))

(define (known-package-name? name)
  (or (memq name *known-package-names*)
      (memq name *predefined-package-names*)
      (and (symbol? name) (assq name *package-exports*))
      (and (symbol? name)
           (memq (package-first-name name) '(ada system))
           (let ((suffix (dotted-symbol-suffix name)))
             (and suffix (memq suffix *predefined-package-names*))))))

(define (package-name-contains? outer inner)
  ;; True when INNER is OUTER or a child unit of OUTER.
  (and (symbol? outer) (symbol? inner)
       (or (eq? outer inner)
           (string-prefix? (string-append (symbol->string outer) ".")
                           (symbol->string inner)))))

(define (scope-package-alias-target scope name)
  (let loop ((frames scope))
    (and (pair? frames)
         (let ((entry (and (symbol? name) (assq name (caddr (car frames))))))
           (cond ((not entry) (loop (cdr frames)))
                 ((>= (length entry) 4) (list-ref entry 3))
                 ;; A non-alias package of the same name shadows outer aliases.
                 (else #f))))))

(define (scope-expand-package-name scope name)
  (if (not (symbol? name))
      name
      (let loop ((name name) (fuel 8))
        (if (= fuel 0)
            name
            (let* ((first (package-first-name name))
                   (target (scope-package-alias-target scope first)))
              (if (not target)
                  name
                  (loop (if (eq? first name)
                            target
                            (string->symbol
                             (string-append
                              (symbol->string target)
                              (substring
                               (symbol->string name)
                               (string-length (symbol->string first))))))
                        (- fuel 1))))))))

(define (scope-package-visible? scope name0)
  ;; A package is visible when it was declared in this scope, named by a with
  ;; clause, or is a prefix of a with'ed child package (which records it as a
  ;; value).
  (let ((name (scope-expand-package-name scope name0)))
  (or (let loop ((frames scope))
        (and (pair? frames)
             (let ((frame (car frames)))
               (or (assq name (caddr frame))
                   (let member ((names (append (car frame) (cadr frame))))
                     (and (pair? names)
                          (or (package-name-contains? name (car names))
                              (member (cdr names)))))
                   (loop (cdr frames))))))
      (and (known-package-name? name)
           (scope-visible-name? scope name)))))

(define (check-use-type-visible scope selected)
  (cond
    ((not (symbol? selected)) #t)
    ((not (dotted-symbol? selected))
     (cond
       ((scope-has-type? scope selected) #t)
       ((or (scope-package-visible? scope selected)
            (memq selected *known-package-names*)
            (memq selected *predefined-package-names*))
        (check-error
         (string-append "use type selects package, not type '"
                        (symbol->string selected) "'")))
       ((or (known-object-name? selected)
            (and (scope-has-value? scope selected)
                 (not (memq selected *predefined-value-names*))))
        (check-error
         (string-append "use type selects object, not type '"
                        (symbol->string selected) "'")))
       (else
        (check-error
         (string-append "use type selects undeclared type '"
                        (symbol->string selected) "'")))))
    (else
     (let ((parent (package-parent-name selected))
           (suffix (dotted-symbol-suffix selected)))
       (when parent
         (unless (scope-package-visible? scope parent)
           (check-error
            (string-append "use of undeclared package '"
                           (symbol->string parent) "'")))
         (cond
           ((and suffix (known-package-name? selected))
            (check-error
             (string-append "use type selects package, not type '"
                            (symbol->string selected) "'")))
           (else
            (let ((exports (scope-lookup-package scope parent)))
              (cond
                (exports
                 (cond
                   ((memq suffix (cdr exports)) #t)
                   ((memq suffix (car exports))
                    (check-error
                     (string-append "use type selects object, not type '"
                                    (symbol->string selected) "'")))
                   (else
                    (check-error
                     (string-append "use type selects undeclared type '"
                                    (symbol->string selected) "'")))))
                ((predefined-package-type? parent suffix) #t)
                ((and (predefined-package? parent)
                      (assoc parent *predefined-package-types*))
                 (check-error
                  (string-append "use type selects undeclared type '"
                                 (symbol->string selected) "'")))
                ((not (known-package-name?
                       (scope-expand-package-name scope parent)))
                 (check-error
                  (string-append "use of undeclared package '"
                                 (symbol->string parent) "'")))
                ;; Generic instances and packages without static scope
                ;; exports keep the historical permissive behavior.
                (else #t))))))))))

(define (predefined-package? name)
  (let ((first (package-first-name name)))
    (or (eq? first 'ada)
        (eq? first 'system))))

(define (static-check-use name)
  (when (and (symbol? name) (not (package-visible? name)))
    (check-error
     (string-append "use of undeclared package '"
                    (symbol->string name) "'"))))

(define (predefined-package-type? package type)
  (let ((entry (assoc package *predefined-package-types*)))
    (and entry (memq type (cdr entry)))))

(define *predefined-type-names*
  '(integer natural positive short_integer long_integer long_long_integer
    float short_float long_float long_long_float duration boolean character
    wide_character wide_wide_character string wide_string wide_wide_string
    address file_type file_mode type_set count count_type hash_type positive_count field number_base time time_span seconds_count vector cursor
    suspension_object priority interrupt_priority name_case_kind list empty_list map empty_map set empty_set reference_type constant_reference_type tag exception_occurrence unbounded_string bounded_string character_set
    character_sequence character_mapping direction trim_end generator state
    uniformly_distributed complex imaginary result_subtype picture
    decimal_output state_type storage_offset stream_access wide_bounded_string
    year_number month_number day_number day_duration hour_number minute_number
    second_number second_duration day_name time_offset
    day_count leap_seconds_count
    wide_wide_bounded_string bounded_wide_string bounded_wide_wide_string
    unbounded_wide_string unbounded_wide_wide_string character_mapping_function
    wide_character_mapping_function wide_wide_character_mapping_function
    character_range character_ranges wide_character_range wide_character_ranges
    wide_wide_character_range wide_wide_character_ranges iso_646 utf_string utf_8_string
    utf_16_string utf_16_wide_string utf_16be_string utf_16le_string
    wide_character_set wide_character_sequence wide_character_mapping
    wide_wide_character_set wide_wide_character_sequence
    wide_wide_character_mapping controlled limited_controlled
    encoding membership is_control is_letter is_lower is_upper is_digit
    is_decimal_digit is_hexadecimal_digit is_alphanumeric is_special
    is_line_terminator is_mark is_other_format is_punctuation_connector
    is_space is_graphic compose_from_cartesian set_re set_im modulus
    argument_error re im impdef null_unbounded_wide_string
    compose_from_polar conjugate sqrt log exp ** sin cos tan cot arcsin
    arccos arctan arccot sinh cosh tanh coth arcsinh arccosh arctanh
    arccoth argument to_unbounded_wide_string to_wide_string
    null_unbounded_wide_string abs min_int max_int storage_unit word_size
    max_binary_modulus max_nonbinary_modulus))

(define (collect-access-type-names tree acc)
  (cond
    ((not (pair? tree)) acc)
    ((symbol? (car tree))
     (let* ((tag (car tree))
            (acc
             (if (and (eq? tag 'type-decl)
                      (>= (length tree) 3)
                      (pair? (caddr tree))
                      (eq? (car (caddr tree)) 'access-def))
                 (cons (cadr tree) acc)
                 acc)))
       (collect-access-type-names (cdr tree) acc)))
    (else
     (collect-access-type-names
      (car tree)
      (collect-access-type-names (cdr tree) acc)))))

(define (collect-unit-access-type-names units)
  (let loop ((ts units) (acc '()))
    (if (null? ts)
        acc
        (loop (cdr ts)
              (collect-access-type-names (car ts) acc)))))

(define (list-head items count)
  (let loop ((xs items) (n count) (acc '()))
    (if (or (= n 0) (null? xs))
        (reverse acc)
        (loop (cdr xs) (- n 1) (cons (car xs) acc)))))

(define *predefined-value-names*
  '(
    * ** & *generic-instance* + - / /= < <= =
    > >= abs ada ascii address and append append_file argument_error assert assertion_error max_digits
    max_mantissa max_int min_int storage_unit word_size mod not rem
    backward blank_when_zero bom_16 bom_16be bom_16le bom_8 boolean both
    bounded_slice bounded_string bounded_wide_string calendar capacity_error center character character_mapping
    character_mapping_function character_range character_ranges character_sequence character_set characters clock close task_id task_identification
    clear col communication_error complex complex_elementary_functions complex_type complex_types constraint_error control_set
    suspension_object default_priority get_priority set_priority
    current_directory is_simple_name is_root_directory_name is_parent_directory_name
    is_current_directory_name is_full_name is_relative_name simple_name containing_directory
    initial_directory relative_name compose full_name delete_file name_case_equivalence
    name_case_kind unknown case_sensitive case_insensitive case_preserving set_true set_false current_state suspend_until_true mode type_set lower_case upper_case
    append prepend first last first_element last_element first_index last_index empty_vector no_element no_index
    capacity reserve_capacity is_empty element replace_element insert delete delete_first delete_last
    reverse_elements contains find reverse_find find_index reverse_find_index has_element to_cursor to_index next previous
    copy query_element update_element reverse_iterate insert_vector set_length insert_space append_vector swap to_vector
    assign move is_sorted sort merge include exclude key equivalent_keys floor ceiling first_key last_key
    replace constant_reference reference inserted union intersection difference symmetric_difference
    equivalent_sets overlap is_subset equivalent_elements default_modulus
    enqueue dequeue current_use peak_use dequeue_only_high_priority
    to_holder empty_holder holder reference_preserving_key update_element_preserving_key
    append_child prepend_child insert_child child_count first_child last_child parent
    first_child_element last_child_element is_root is_leaf next_sibling previous_sibling
    subtree_node_count depth child_depth equal_subtree find_in_subtree ancestor_find
    iterate_subtree iterate_children reverse_iterate_children delete_children
    delete_subtree delete_leaf copy_subtree splice_children splice_subtree
    root node_count empty_tree no_element
    time_span time_span_first time_span_last time_span_zero time_span_unit time_first time_last to_duration to_time_span nanoseconds microseconds milliseconds split
    exists iterate set
    controlled convert count create current_error current_input current_output data_error
    day decode default_aft default_base default_exp default_fore default_width delete
    device_error direction duration e editing element elementary_functions encode
    encoding encoding_error end_error end_of_file end_of_page equal_case_insensitive error exception_information
    exception_message exception_name exception_occurrence exceptions expanded_name external_tag false file_mode
    file_type finalization find_token fixed float float_random float_type forward
    generator get get_line graphic_set handling head i identity
    image imaginary in_file inout_file index index_non_blank insert inside integer
    read write size set_index end_of_line flush tick
    interfaces internal_tag is_basic is_character is_in is_iso_646 is_open is_string
    is_subset iso_646 j latin_1 layout_error left length less_case_insensitive
    limited_controlled line line_length long_float long_integer lower_case_map maps max_image_width
    max_length max_picture_length membership mode_error month move name_error natural
    new_line new_page name form not null_address null_bounded_string null_bounded_wide_string null_set null_unbounded_string
    numerics open or out_file outside overwrite page page_length
    pi pic_string picture picture_error positive positive_count prepend program_error
    put put_line random replace_element replace_slice replicate reraise_occurrence reset
    restore result_subtype right save seconds set_col set_error set_input
    set_line set_line_length set_output set_page_length short_float short_integer skip_line skip_page
    slice space standard standard_error standard_input standard_output state status_error
    storage_error string strings system tag tag_error tags tail
    tasking_error text_io time time_error time_of hour minute second sub_second
    seconds_of day_of_week local_image local_time_offset utc_time_offset
    unknown_zone_error leap_second difference days leap_seconds
    monday tuesday wednesday thursday friday saturday sunday
    type_set to_basic to_bounded_string to_bounded_wide_string to_character
    to_domain to_iso_646 to_lower to_mapping to_picture to_range to_ranges to_sequence
    to_set to_string to_unbounded_string to_upper to_wide_character to_wide_string to_wide_wide_character to_wide_wide_string
    translate translation_error trim trim_end true unbounded unbounded_slice unbounded_string
    uniform uniformly_distributed upper_case_map use_error utf_16 utf_16_string utf_16_wide_string utf_16be
    utf_16be_string utf_16le utf_16le_string utf_8 utf_8_string utf_string valid value
    wide_character wide_character_mapping wide_character_mapping_function wide_character_sequence wide_character_set wide_fixed wide_maps wide_space
    wide_string wide_wide_character wide_wide_character_mapping wide_wide_character_mapping_function wide_wide_character_sequence wide_wide_character_set wide_wide_fixed wide_wide_maps
    wide_wide_space wide_wide_string xor year))

(define *predefined-package-types*
  '(
    (ada.calendar day_duration day_number month_number time year_number)
    (ada.calendar.arithmetic day_count leap_seconds_count)
    (ada.calendar.formatting day_name hour_number minute_number second_duration second_number)
    (ada.calendar.time_zones time_offset)
    (ada.characters.conversions wide_wide_character wide_wide_character_mapping wide_wide_character_mapping_function wide_wide_character_range wide_wide_character_ranges wide_wide_character_sequence wide_wide_character_set wide_wide_string)
    (ada.command_line exit_status)
    (ada.containers count_type hash_type stream_element)
    (ada.directories name_case_kind)
    (ada.directories.hierarchical_file_names name_case_kind)
    (ada.exceptions exception_id exception_occurrence)
    (ada.numerics.float_random generator state uniformly_distributed)
    (ada.real_time seconds_count time time_span)
    (ada.streams count_type hash_type storage_element stream_element)
    (system address interrupt_priority priority storage_element)
    (ada.strings character_mapping character_mapping_function character_range character_ranges character_sequence character_set direction membership trim_end)
    (ada.strings.bounded character_mapping character_mapping_function character_range character_ranges character_sequence character_set direction membership trim_end)
    (ada.strings.fixed character_mapping character_mapping_function character_range character_ranges character_sequence character_set direction membership trim_end)
    (ada.strings.maps character_mapping character_mapping_function character_range character_ranges character_sequence character_set direction membership trim_end)
    (ada.strings.maps.constants character_mapping character_mapping_function character_range character_ranges character_sequence character_set direction membership trim_end)
    (ada.strings.unbounded unbounded_string)
    (ada.strings.utf_encoding encoding utf_16_string utf_16_wide_string utf_16be_string utf_16le_string utf_8_string utf_string)
    (ada.strings.utf_encoding.conversions encoding utf_16_string utf_16_wide_string utf_16be_string utf_16le_string utf_8_string utf_string)
    (ada.strings.utf_encoding.strings encoding utf_16_string utf_16_wide_string utf_16be_string utf_16le_string utf_8_string utf_string)
    (ada.strings.wide_fixed wide_character wide_character_mapping wide_character_mapping_function wide_character_range wide_character_ranges wide_character_sequence wide_character_set wide_string)
    (ada.strings.wide_maps wide_character wide_character_mapping wide_character_mapping_function wide_character_range wide_character_ranges wide_character_sequence wide_character_set wide_string)
    (ada.strings.wide_maps.wide_constants wide_character wide_character_mapping wide_character_mapping_function wide_character_range wide_character_ranges wide_character_sequence wide_character_set wide_string)
    (ada.strings.wide_unbounded unbounded_string)
    (ada.strings.wide_wide_fixed wide_wide_character wide_wide_character_mapping wide_wide_character_mapping_function wide_wide_character_range wide_wide_character_ranges wide_wide_character_sequence wide_wide_character_set wide_wide_string)
    (ada.strings.wide_wide_maps wide_wide_character wide_wide_character_mapping wide_wide_character_mapping_function wide_wide_character_range wide_wide_character_ranges wide_wide_character_sequence wide_wide_character_set wide_wide_string)
    (ada.strings.wide_wide_unbounded unbounded_string)
    (ada.synchronous_task_control suspension_object)
    (ada.tags tag)
    (ada.task_identification task_id)
    (ada.text_io count field file_mode file_type positive_count type_set)
    (ada.text_io.editing picture)
    (ada.wide_characters.handling wide_character wide_character_mapping wide_character_mapping_function wide_character_range wide_character_ranges wide_character_sequence wide_character_set wide_string)
    (ada.wide_wide_characters.handling wide_wide_character wide_wide_character_mapping wide_wide_character_mapping_function wide_wide_character_range wide_wide_character_ranges wide_wide_character_sequence wide_wide_character_set wide_wide_string)
    (editing picture)
    (fixed character_mapping character_mapping_function character_range character_ranges character_sequence character_set direction membership trim_end)
    (float_random generator state uniformly_distributed)
    (maps character_mapping character_mapping_function character_range character_ranges character_sequence character_set direction membership trim_end)
    (system.storage_elements integer_address storage_offset storage_count storage_element storage_array)
    (text_io count file_mode file_type positive_count)
    (unbounded unbounded_string)
    (wide_fixed wide_character wide_character_mapping wide_character_mapping_function wide_character_range wide_character_ranges wide_character_sequence wide_character_set wide_string)
    (wide_maps wide_character wide_character_mapping wide_character_mapping_function wide_character_range wide_character_ranges wide_character_sequence wide_character_set wide_string)
    (wide_wide_fixed wide_wide_character wide_wide_character_mapping wide_wide_character_mapping_function wide_wide_character_range wide_wide_character_ranges wide_wide_character_sequence wide_wide_character_set wide_wide_string)
    (wide_wide_maps wide_wide_character wide_wide_character_mapping wide_wide_character_mapping_function wide_wide_character_range wide_wide_character_ranges wide_wide_character_sequence wide_wide_character_set wide_wide_string)
    ))

(define *package-exports* '())

(define (latin1-package-exports)
  (cons (map car *latin1-names*) '()))

;; Packages supplied by the runtime whose exports are not represented by a
;; parsed unit.  They feed the same (values . types) lookup as source packages.
(define *predefined-package-values*
  (list (cons 'ascii (latin1-package-exports))
        (cons 'standard.ascii (latin1-package-exports))))

(define *private-type-names* (make-hash-table eq? hash))
(define *qualified-type-categories* (make-hash-table eq? hash))
(define *qualified-full-type-categories* (make-hash-table eq? hash))

;; Packages whose private part is visible at the current point. A private
;; type's full view is only usable inside its own package's private part or
;; body, so category lookups select between the partial and full views using
;; this stack.
(define *private-visible-packages* '())

;; During category collection, an owner package whose own declarations are
;; being resolved through their full view.
(define *category-owner-context* #f)

(define (call-with-private-view pkg thunk)
  (if (not (symbol? pkg))
      (thunk)
      (let ((saved *private-visible-packages*)
            (result #f))
        (dynamic-wind
          (lambda ()
            (set! *private-visible-packages* (cons pkg saved)))
          (lambda () (set! result (thunk)))
          (lambda ()
            (set! *private-visible-packages* saved)))
        result)))

(define (private-view-visible? owner)
  ;; A child unit of P sees P's private part, so an enclosing private view of
  ;; P.Q also exposes P.
  (let loop ((packages *private-visible-packages*))
    (and (pair? packages)
         (or (package-name-contains? owner (car packages))
             (loop (cdr packages))))))

(define (select-type-category partial full owner)
  (if (or (and *category-owner-context*
               (eq? owner *category-owner-context*))
          (not owner)
          (private-view-visible? owner))
      full
      partial))

(define (call-with-category-context owner visible thunk)
  (let ((saved-owner *category-owner-context*)
        (saved-visible *private-visible-packages*)
        (result #f))
    (dynamic-wind
      (lambda ()
        (set! *category-owner-context* owner)
        (set! *private-visible-packages* visible))
      (lambda () (set! result (thunk)))
      (lambda ()
        (set! *category-owner-context* saved-owner)
        (set! *private-visible-packages* saved-visible)))
    result))

(define *package-body-exports* '())

(define *package-spec-uses* '())

(define *package-derived-parents* '())

(define *package-spec-contexts* '())

(define *unit-contexts* '())

(define *unit-decl-exports* '())

(define *protected-exports* '())

(define (set-known-package-names! v) (set! *known-package-names* v))
(define (set-package-exports! v) (set! *package-exports* v))
(define (set-package-body-exports! v) (set! *package-body-exports* v))
(define (set-package-spec-uses! v) (set! *package-spec-uses* v))
(define (set-package-spec-contexts! v) (set! *package-spec-contexts* v))
(define (set-package-derived-parents! v) (set! *package-derived-parents* v))
(define (set-unit-contexts! v) (set! *unit-contexts* v))
(define (set-unit-decl-exports! v) (set! *unit-decl-exports* v))
(define (set-private-type-names! v) (set! *private-type-names* v))
(define (set-qualified-type-categories! v)
  (set! *qualified-type-categories* v)
  (set! *qualified-full-type-categories* (make-hash-table eq? hash)))
(define (set-protected-exports! v) (set! *protected-exports* v))

(define (unit-contexts-entry name) (assq name *unit-contexts*))
(define (unit-decl-exports-entry name) (assq name *unit-decl-exports*))
(define (package-spec-uses-entry name) (assq name *package-spec-uses*))
(define (package-spec-contexts-entry name)
  (assq name *package-spec-contexts*))

;; A scope frame is (VALUES TYPES PACKAGES BINDINGS CATEGORIES META).
(define frame-size 6)
(define frame-values-slot 0)
(define frame-types-slot 1)
(define frame-packages-slot 2)
(define frame-bindings-slot 3)
(define frame-categories-slot 4)
(define frame-meta-slot 5)

(define (make-scope-frame values types packages bindings categories meta)
  (list values types packages bindings categories meta))

(define (check-scope-frame frame)
  (unless (and (list? frame) (= (length frame) frame-size))
    (check-error "invalid scope frame"))
  frame)

(define (frame-replace frame index value)
  (check-scope-frame frame)
  (unless (and (integer? index) (>= index 0) (< index frame-size))
    (check-error "scope frame index out of range"))
  (let loop ((i 0) (fs frame) (acc '()))
    (if (null? fs)
        (reverse acc)
        (loop (+ i 1) (cdr fs)
              (cons (if (= i index) value (car fs)) acc)))))

(define (frame-meta frame)
  (list-ref (check-scope-frame frame) frame-meta-slot))

(define (make-scope values types)
  (list (make-scope-frame values types '() '() '() '())))

(define (scope-push-value-frame scope names bindings)
  (cons (make-scope-frame names '() '() bindings '() '())
        (map check-scope-frame scope)))

(define (scope-add-values scope names)
  (if (null? names)
      scope
      (let ((frame (car scope)))
        (cons (frame-replace frame 0 (append names (car frame)))
              (cdr scope)))))

(define (scope-add-types scope names)
  (if (null? names)
      scope
      (let ((frame (car scope)))
        (cons (frame-replace frame 1 (append names (cadr frame)))
              (cdr scope)))))

(define (scope-add-package scope name exports . full-arg)
  (if (not (symbol? name))
      scope
      (let* ((frame (car scope))
             (full (if (pair? full-arg) (car full-arg) exports))
             (packages (caddr frame))
             (packages
              (if (assq name packages)
                  (cons (list name exports full)
                        (filter-package name packages))
                  (cons (list name exports full) packages))))
        (cons (frame-replace frame 2 packages)
              (cdr scope)))))

(define (filter-package name packages)
  (if (null? packages)
      '()
      (if (eq? (caar packages) name)
          (filter-package name (cdr packages))
          (cons (car packages) (filter-package name (cdr packages))))))

(define (scope-add-package-alias scope name target exports)
  ;; Like scope-add-package, but remembers that NAME denotes TARGET so
  ;; qualified names such as Alias.Child.Member can be resolved.
  (if (not (symbol? name))
      scope
      (let* ((frame (car scope))
             (entry (list name exports exports target))
             (packages (cons entry (filter-package name (caddr frame)))))
        (cons (frame-replace frame 2 packages)
              (cdr scope)))))

(define (scope-has-value? scope name)
  (let loop ((frames scope))
    (and (pair? frames)
         (or (memq name (caar frames))
             (loop (cdr frames))))))

(define (scope-has-type? scope name)
  (let loop ((frames scope))
    (and (pair? frames)
         (or (memq name (cadr (car frames)))
             (loop (cdr frames))))))

(define (scope-visible-name? scope name)
  (or (scope-has-value? scope name)
      (scope-has-type? scope name)))

(define (scope-add-exports scope exports)
  (scope-add-types (scope-add-values scope (car exports)) (cdr exports)))

(define (scope-add-value-types scope bindings)
  (if (null? bindings)
      scope
      (let ((frame (car scope)))
        (cons (frame-replace frame 3 (append bindings (cadddr frame)))
              (cdr scope)))))

(define (scope-lookup-value-type scope name)
  (let loop ((frames scope))
    (and (pair? frames)
         (or (let ((entry (assq name (cadddr (car frames)))))
               (and entry (cdr entry)))
             (loop (cdr frames))))))

(define (scope-add-meta scope key values)
  (if (null? values)
      scope
      (let* ((frame (car scope))
             (meta (frame-meta frame))
             (entry (assq key meta))
             (new-meta
              (cons (cons key (append values (if entry (cdr entry) '())))
                    (let loop ((es meta) (acc '()))
                      (cond ((null? es) (reverse acc))
                            ((eq? (caar es) key) (loop (cdr es) acc))
                            (else (loop (cdr es) (cons (car es) acc))))))))
        (cons (frame-replace frame 5 new-meta) (cdr scope)))))

(define (scope-lookup-meta scope key)
  (let loop ((frames scope))
    (and (pair? frames)
         (or (let ((entry (assq key (frame-meta (car frames)))))
               (and entry (cdr entry)))
             (loop (cdr frames))))))

(define (scope-add-type-categories scope bindings)
  (if (null? bindings)
      scope
      (let ((frame (car scope)))
        (cons (frame-replace frame 4 (append bindings (list-ref frame 4)))
              (cdr scope)))))

(define (category-entry-partial entry) (cadr entry))
(define (category-entry-full entry) (caddr entry))
(define (category-entry-owner entry) (cadddr entry))

(define (scope-lookup-type-category scope name)
  (let loop ((frames scope))
    (and (pair? frames)
         (let ((categories (list-ref (car frames) 4)))
           (let ((entry
                  (or (and *category-owner-context*
                           (let find ((es categories))
                             (and (pair? es)
                                  (if (and (eq? (caar es) name)
                                           (eq? (category-entry-owner (car es))
                                                *category-owner-context*))
                                      (car es)
                                      (find (cdr es))))))
                      (assq name categories))))
             (if entry
                 (select-type-category (category-entry-partial entry)
                                       (category-entry-full entry)
                                       (category-entry-owner entry))
                 (loop (cdr frames))))))))

(define (decl-typed-names decl names type-spec)
  (if (and (list? names) type-spec)
      (map (lambda (n) (cons n type-spec)) names)
      '()))

(define (generic-actual-payload actual)
  (if (and (pair? actual) (eq? (car actual) 'generic-actual))
      (caddr actual)
      actual))

(define (instantiation-formal-type-bindings formals actuals)
  (let loop ((fs formals) (as actuals) (index 0) (acc '()))
    (cond
      ((null? fs) acc)
      ((and (pair? (car fs)) (eq? (car (car fs)) 'type-decl)
            (symbol? (cadr (car fs))))
       (let* ((formal-name (cadr (car fs)))
              (named (let find ((xs actuals))
                       (cond ((null? xs) #f)
                             ((and (pair? (car xs))
                                   (eq? (car (car xs)) 'generic-actual)
                                   (eq? (cadr (car xs)) formal-name))
                              (car xs))
                             (else (find (cdr xs))))))
              (actual (cond
                        (named (generic-actual-payload named))
                        ((< index (length actuals))
                         (generic-actual-payload (list-ref actuals index)))
                        (else #f))))
         (loop (cdr fs)
               (if (or named (null? as)) as (cdr as))
               (+ index 1)
               (if actual (cons (cons formal-name actual) acc) acc))))
      (else
       (loop (cdr fs) (if (null? as) as (cdr as)) (+ index 1) acc)))))

(define (substitute-type-spec spec bindings)
  (cond
    ((and (pair? spec)
          (memq (car spec) '(type-ref subtype-ref scalar-ref class-wide-ref))
          (symbol? (cadr spec))
          (assq (cadr spec) bindings))
     (let ((actual (cdr (assq (cadr spec) bindings))))
       (if (and (pair? actual) (eq? (car actual) 'type-ref))
           actual
           (list (car spec) actual))))
    ((symbol? spec)
     (let ((entry (assq spec bindings)))
       (if entry (cdr entry) spec)))
    ((pair? spec)
     (map (lambda (part) (substitute-type-spec part bindings)) spec))
    (else spec)))

(define (instantiation-return-type-spec name target actuals)
  (let ((entry (assq target *generic-subprogram-returns*)))
    (if (not entry)
        #f
        (let ((return-spec (cadr entry))
              (formals (caddr entry)))
          (if (not return-spec)
              #f
              (substitute-type-spec
               return-spec
               (instantiation-formal-type-bindings formals actuals)))))))

(define (decl-direct-value-types decl)
  (cond
    ((and (pair? decl)
          (eq? (car decl) 'object-decl)
          (>= (length decl) 4))
     (decl-typed-names decl (cadr decl) (list-ref decl 3)))
    ((and (pair? decl)
          (eq? (car decl) 'generic-object-decl)
          (>= (length decl) 4))
     (decl-typed-names decl (cadr decl) (list-ref decl 3)))
    ;; A function call without arguments is parsed as its name, so record the
    ;; return type of functions as the value type of the name.
    ((and (pair? decl)
          (memq (car decl) '(subprogram generic-subprogram-decl))
          (>= (length decl) 5)
          (caddr decl)
          (list-ref decl 4)
          (symbol? (cadr decl)))
     (list (cons (cadr decl) (list-ref decl 4))))
    ((and (pair? decl)
          (eq? (car decl) 'subprogram-instantiation)
          (>= (length decl) 5)
          (caddr decl)
          (symbol? (cadr decl)))
     (let ((return-spec
            (instantiation-return-type-spec (cadr decl) (cadddr decl)
                                            (car (cddddr decl)))))
       (if return-spec
           (list (cons (cadr decl) return-spec))
           '())))
    ((and (pair? decl)
          (eq? (car decl) 'generic-declaration)
          (>= (length decl) 2))
     ;; Formal parameters of a generic unit are visible in its body.
     (append (collect-decl-list-value-types (cadr decl))
             (if (>= (length decl) 3)
                 (decl-direct-value-types (caddr decl))
                 '())))
    (else '())))

(define (drop-ambiguous-value-types bindings)
  ;; An overloaded subprogram has several possible return types; recording one
  ;; of them would give a bogus category to its name.  Count every name first
  ;; and remove all bindings whose name occurs more than once, while preserving
  ;; all other bindings.
  (let ((counts (make-hash-table eq? hash)))
    (for-each
     (lambda (binding)
       (let ((name (car binding)))
         (hash-table-set! counts name
                          (+ 1 (hash-table-ref/default counts name 0)))))
     bindings)
    (let loop ((bs bindings) (acc '()))
      (cond
        ((null? bs) (reverse acc))
        ((> (hash-table-ref/default counts (caar bs) 0) 1)
         (loop (cdr bs) acc))
        (else (loop (cdr bs) (cons (car bs) acc)))))))

(define (collect-decl-list-value-types decls)
  (let loop ((ds decls) (segments '()))
    (cond
      ((null? ds) (drop-ambiguous-value-types (concat-segments segments)))
      ((and (pair? (car ds)) (eq? (caar ds) 'private-part))
       (loop (cdr ds)
             (cons (collect-decl-list-value-types (cadr (car ds)))
                   segments)))
      (else
       (loop (cdr ds)
             (cons (decl-direct-value-types (car ds)) segments))))))

(define (parameter-value-types params)
  (let loop ((ps params) (acc '()))
    (cond
      ((null? ps) acc)
      ((and (pair? (car ps)) (>= (length (car ps)) 3)
            (symbol? (caar ps)))
       (loop (cdr ps) (cons (cons (caar ps) (caddr (car ps))) acc)))
      (else (loop (cdr ps) acc)))))

(define (predefined-type-category name)
  (cond
    ((memq name '(integer natural positive short_integer long_integer
                  long_long_integer))
     'integer)
    ((memq name '(float short_float long_float long_long_float duration))
     'real)
    ((eq? name 'boolean) 'boolean)
    ((memq name '(character wide_character wide_wide_character)) 'character)
    ((memq name '(string wide_string wide_wide_string)) 'string)
    (else #f)))

(define (type-name-of-type-spec spec)
  (and (pair? spec) (eq? (car spec) 'type-ref)
       (symbol? (cadr spec)) (cadr spec)))

(define (qualified-type-category name pkg)
  (and (symbol? name)
       (dotted-symbol? name)
       (let ((prefix (dotted-package-prefix name)))
         (and prefix
              (select-type-category
               (hash-table-ref/default *qualified-type-categories* name #f)
               (hash-table-ref/default *qualified-full-type-categories* name #f)
               prefix)))))

(define (package-qualified-name pkg name)
  (if (symbol? pkg)
      (string->symbol
       (string-append (symbol->string pkg) "." (symbol->string name)))
      name))

(define (type-spec-category spec scope . pkg-arg)
  (let ((name (type-name-of-type-spec spec))
        (pkg (if (pair? pkg-arg) (car pkg-arg) #f)))
    (and name
         (or (and (not (dotted-symbol? name))
                  (or (scope-lookup-type-category scope name)
                      (and pkg
                           (qualified-type-category
                            (package-qualified-name pkg name) pkg))))
             (qualified-type-category name pkg)
             (predefined-type-category name)))))

(define (type-def-category def scope . pkg-arg)
  (if (not (pair? def))
      #f
      (case (car def)
        ((limited-def)
         (and (>= (length def) 2)
              (apply type-def-category (cadr def) scope pkg-arg)))
        ((range-def mod-def generic-range-def) 'integer)
        ((float-def fixed-def) 'real)
        ((derived-def)
         (let* ((base (and (>= (length def) 2) (cadr def)))
                (base (let loop ((spec base))
                        (if (and (pair? spec)
                                 (memq (car spec)
                                       '(range-type constrained-array)))
                            (loop (cadr spec))
                            spec)))
                (base-cat (cond
                            ((symbol? base)
                             (or (scope-lookup-type-category scope base)
                                 (predefined-type-category base)))
                            ((and (pair? base)
                                  (memq (car base)
                                        '(type-ref class-wide-ref base-type-ref)))
                             (apply type-spec-category base scope pkg-arg))
                            (else #f)))
                (digits (and (>= (length def) 3) (list-ref def 2)))
                (delta (and (>= (length def) 4) (list-ref def 3))))
           (cond
             (base-cat base-cat)
             ((or (and (pair? digits) (not (eq? digits #f)))
                  (and (pair? delta) (not (eq? delta #f)))) 'real)
             (else #f))))
        ((enum-def generic-enum-def) 'enum)
        ((array-def constrained-array) 'array)
        ((record-def record-extension-def) 'record)
        ((access-def) 'access)
        ((private-def extension-private-def) 'private)
        ((subtype-decl) #f)
        (else #f))))

;; Type-category entries are (NAME PARTIAL FULL OWNER). PARTIAL is the view
;; visible outside OWNER's private part; FULL is the view visible inside it.

;; Record shape: (NAME KIND DEF OWNER PRIVATE-STACK), KIND is 'type or
;; 'subtype and PRIVATE-STACK lists the packages whose private part encloses
;; the declaration.
(define (gather-type-records decls pkg private-stack acc)
  (cond
    ((null? decls) acc)
    ((and (pair? (car decls)) (eq? (caar decls) 'private-part))
     (gather-type-records
      (cdr decls) pkg private-stack
      (gather-type-records (cadr (car decls)) pkg
                           (cons pkg private-stack) acc)))
    ((and (pair? (car decls)) (eq? (caar decls) 'package-spec))
     (let* ((pkg-decl (car decls))
            (name (and (>= (length pkg-decl) 2) (cadr pkg-decl)))
            (sub-decls (and (>= (length pkg-decl) 3) (list-ref pkg-decl 2)))
            (new-pkg (if (and (symbol? name))
                         (if pkg
                             (string->symbol
                              (string-append (symbol->string pkg)
                                             "."
                                             (symbol->string name)))
                             name)
                         pkg)))
       (gather-type-records
        (cdr decls) pkg private-stack
        (gather-type-records (if (list? sub-decls) sub-decls '())
                             new-pkg private-stack acc))))
    ((and (pair? (car decls))
          (eq? (caar decls) 'generic-declaration))
     (let* ((decl (car decls))
            (formals (if (>= (length decl) 2) (cadr decl) '()))
            (discrete-formals
             (let loop ((fs (if (list? formals) formals '())) (acc '()))
               (cond ((null? fs) (reverse acc))
                     ((and (pair? (car fs))
                           (eq? (car (car fs)) 'type-decl)
                           (>= (length (car fs)) 3)
                           (symbol? (cadr (car fs)))
                           (pair? (caddr (car fs)))
                           (memq (car (caddr (car fs)))
                                 '(generic-range-def generic-enum-def)))
                      (loop (cdr fs) (cons (car fs) acc)))
                     (else (loop (cdr fs) acc)))))
            (unit (if (>= (length decl) 3) (caddr decl) #f))
            (acc (gather-type-records
                  discrete-formals
                  pkg private-stack acc))
            (acc (if (pair? unit)
                     (gather-type-records (list unit) pkg private-stack acc)
                     acc)))
       (gather-type-records (cdr decls) pkg private-stack acc)))
    ((and (pair? (car decls))
          (memq (caar decls) '(type-decl subtype-decl)))
     (let* ((decl (car decls))
            (name (and (>= (length decl) 2) (cadr decl)))
            (def (and (>= (length decl) 3) (list-ref decl 2))))
       (gather-type-records
        (cdr decls) pkg private-stack
        (if (symbol? name)
            (cons (list name
                        (if (eq? (car decl) 'subtype-decl) 'subtype 'type)
                        def pkg private-stack)
                  acc)
            acc))))
    (else (gather-type-records (cdr decls) pkg private-stack acc))))

(define (make-category-scope entries scope)
  (cons (make-scope-frame '() '() '() '() entries '())
        (map check-scope-frame scope)))

(define (record-qualified-category entry)
  (let ((owner (category-entry-owner entry)))
    (when owner
      (let ((qualified (package-qualified-name owner (car entry))))
        (hash-table-set! *qualified-full-type-categories* qualified
                         (category-entry-full entry))
        (unless (hash-table-ref/default *qualified-type-categories*
                                       qualified #f)
          (hash-table-set! *qualified-type-categories* qualified
                           (category-entry-partial entry)))))))

(define (resolve-type-records records scope pkg)
  (let ((table '())
        (entries '())
        (deps '()))
    (define (table-ref name owner)
      (let ((entry (assoc (cons name owner) table)))
        (and entry (cdr entry))))
    (define (table-set! name owner value)
      (set! table (cons (cons (cons name owner) value) table)))
    (for-each
     (lambda (record)
       (let* ((name (car record))
              (kind (cadr record))
              (def (caddr record))
              (owner (cadddr record))
              (stack (car (cddddr record)))
              (context (or owner pkg))
              (prev (table-ref name owner))
              (partial-cat
               (call-with-category-context
                #f stack
                (lambda ()
                  (if (eq? kind 'subtype)
                      (type-spec-category def
                                          (make-category-scope entries scope)
                                          context)
                      (type-def-category def
                                         (make-category-scope entries scope)
                                         context)))))
              (full-cat
               (call-with-category-context
                owner stack
                (lambda ()
                  (if (eq? kind 'subtype)
                      (type-spec-category def
                                          (make-category-scope entries scope)
                                          context)
                      (type-def-category def
                                         (make-category-scope entries scope)
                                         context)))))
              (partial (if prev (category-entry-partial prev) partial-cat))
              (entry (list name partial full-cat owner)))
         (table-set! name owner entry)
         (set! entries (cons entry entries))
         (record-qualified-category entry)
         (when (eq? kind 'subtype)
           (set! deps (cons (list entry def stack) deps)))))
     records)
    ;; Subtype categories can depend on a private type completed later in
    ;; the same declarative region; iterate until they stop changing.
    (let loop ((changed? #t))
      (when changed?
        (let ((any #f))
          (for-each
           (lambda (dep)
             (let* ((entry (car dep))
                    (spec (cadr dep))
                    (stack (caddr dep))
                    (owner (category-entry-owner entry))
                    (cat
                     (call-with-category-context
                      owner stack
                      (lambda ()
                        (type-spec-category
                         spec (make-category-scope entries scope) owner)))))
               (when (and cat (not (eq? cat (category-entry-full entry))))
                 (set-car! (cddr entry) cat)
                 (record-qualified-category entry)
                 (set! any #t))))
           deps)
          (loop any))))
    ;; Record the qualified views in source order: the first declaration
    ;; fixes the partial view and the last one the full view.
    (for-each
     (lambda (entry)
       (let ((owner (category-entry-owner entry)))
         (when owner
           (let ((qualified (package-qualified-name owner (car entry))))
             (hash-table-set! *qualified-full-type-categories* qualified
                              (category-entry-full entry))
             (unless (hash-table-ref/default *qualified-type-categories*
                                            qualified #f)
               (hash-table-set! *qualified-type-categories* qualified
                                (category-entry-partial entry)))))))
     (reverse entries))
    entries))

(define (collect-decl-type-categories decls scope pkg acc)
  (let* ((records (reverse (gather-type-records decls pkg '() '())))
         (entries (resolve-type-records records scope pkg)))
    (append entries acc)))



(define (scope-value-type-categories scope name pkg-arg)
  (let loop ((frames scope) (categories '()))
    (cond
      ((null? frames) categories)
      (else
       (let* ((frame (car frames))
              (categories
               (let scan ((entries (cadddr frame))
                          (categories categories))
                 (cond
                   ((null? entries) categories)
                   ((eq? (caar entries) name)
                    (let ((category
                           (apply type-spec-category
                                  (cdar entries) scope pkg-arg)))
                      (scan (cdr entries)
                            (if (and category
                                     (not (memq category categories)))
                                (cons category categories)
                                categories))))
                   (else (scan (cdr entries) categories))))))
         (loop (cdr frames) categories))))))

(define (visible-value-type-category scope name pkg-arg)
  (let ((categories (scope-value-type-categories scope name pkg-arg)))
    (and (= (length categories) 1) (car categories))))

(define (expression-category expr scope . pkg-arg)
  (if (not (pair? expr))
      #f
      (case (car expr)
        ((int) 'integer)
        ((real) 'real)
        ((char) 'character)
        ((string) 'string)
        ((name)
         (let ((name (cadr expr)))
           (cond
             ((memq name '(true false)) 'boolean)
             (else
              (visible-value-type-category scope name pkg-arg)))))
        ((binary)
         (let ((op (cadr expr)))
           (cond
             ((memq op '(= /= < <= > >= and-then or-else)) 'boolean)
             ((memq op '(and or xor))
              (let ((left (apply expression-category (caddr expr) scope pkg-arg))
                    (right (apply expression-category (cadddr expr) scope pkg-arg)))
                (if (or (eq? left 'boolean) (eq? right 'boolean))
                    'boolean
                    #f)))
             (else #f))))
        ((unary)
         (if (eq? (cadr expr) 'not)
             (let ((cat (apply expression-category (caddr expr) scope pkg-arg)))
               (if (or (not cat) (eq? cat 'boolean)) 'boolean cat))
             (apply expression-category (caddr expr) scope pkg-arg)))
        ((quantified membership) 'boolean)
        ((if-expr)
         (let ((then-cat (apply expression-category (caddr expr) scope pkg-arg))
               (else-cat (apply expression-category (cadddr expr) scope pkg-arg)))
           (and then-cat (eq? then-cat else-cat) then-cat)))
        ((apply)
         (let* ((callee (cadr expr))
                (args (caddr expr))
                (range-arg?
                 (let loop ((as args))
                   (and (pair? as)
                        (let ((e (if (eq? (car (car as)) 'named)
                                     (caddr (car as))
                                     (cadr (car as)))))
                          (or (and (pair? e)
                                   (memq (car e) '(range typed-range)))
                              (loop (cdr as))))))))
           (and (pair? callee)
                (eq? (car callee) 'name)
                (symbol? (cadr callee))
                (let* ((name (cadr callee))
                       (category
                        (visible-value-type-category scope name pkg-arg)))
                  (cond
                    ((not category) #f)
                    ;; An object followed by arguments is being indexed or
                    ;; sliced; a range keeps the array/string type.
                    ((known-object-name? name)
                     (cond (range-arg? category)
                           ((eq? category 'string) 'character)
                           (else #f)))
                    (else category))))))
        (else #f))))

(define (structural-category? category)
  (memq category '(array record access task protected composite)))

(define (check-expression-category type-spec expr scope label . pkg-arg)
  (let ((declared (apply type-spec-category type-spec scope pkg-arg))
        (actual (apply expression-category expr scope pkg-arg)))
    (when (and declared actual
               (not (eq? declared actual))
               (not (eq? declared 'enum))
               (not (eq? actual 'enum))
               ;; Structural categories describe aggregates whose exact
               ;; type is not tracked; a scalar initialized from one (or
               ;; vice versa) is left to the evaluator.
               (not (structural-category? declared))
               (not (structural-category? actual)))
      (check-error
       (string-append
        "incompatible expression type for " label
        " (expected "
        (if (symbol? declared) (symbol->string declared) "?")
        ", found "
        (if (symbol? actual) (symbol->string actual) "?")
        ")")))))

(define (scope-lookup-package scope name0)
  (let ((name (scope-expand-package-name scope name0)))
  (let loop ((frames scope))
    (cond
      ((null? frames)
       (let ((entry (and (symbol? name)
                         (or (assq name *package-exports*)
                             (assq name *predefined-package-values*)))))
         (and entry (cdr entry))))
      (else
       (let ((entry (and (symbol? name)
                         (assq name (caddr (car frames))))))
         (if entry
             (cadr entry)
             (loop (cdr frames)))))))))

(define (scope-lookup-visible-package scope name0)
  ;; In Ada, a local object or type declaration hides an outer package of
  ;; the same name, so `P.Component` denotes a selected component rather
  ;; than a package member in that shadowing scope.
  (let ((name (scope-expand-package-name scope name0)))
  (let loop ((frames scope))
    (cond
      ((null? frames)
       (let ((entry (and (symbol? name)
                         (or (assq name *package-exports*)
                             (assq name *predefined-package-values*)))))
         (and entry (cdr entry))))
      (else
       (let ((frame (car frames)))
         (cond
           ((and (symbol? name) (assq name (caddr frame)))
            => cadr)
           ((or (memq name (car frame))
                (memq name (cadr frame)))
            #f)
           (else (loop (cdr frames))))))))))

(define (scope-lookup-body-package scope name)
  (let loop ((frames scope))
    (cond
      ((null? frames)
       (let ((entry (and (symbol? name) (assq name *package-body-exports*))))
         (and entry (cdr entry))))
      (else
       (let ((entry (and (symbol? name)
                         (assq name (caddr (car frames))))))
         (if entry
             (caddr entry)
             (loop (cdr frames))))))))

(define (type-def-enum-literals def)
  (set! def (unwrap-limited-def def))
  (if (not (and (pair? def) (pair? (cdr def))))
      '()
      (cond
        ((eq? (car def) 'enum-def)
         (let loop ((xs (let ((lits (cadr def)))
                          (if (list? lits) lits (list lits))))
                     (acc '()))
           (cond
             ((null? xs) (reverse acc))
             ((symbol? (car xs)) (loop (cdr xs) (cons (car xs) acc)))
             (else (loop (cdr xs) acc)))))
        ((eq? (car def) 'derived-def)
         (let ((base (cadr def)))
           (let loop ((spec base))
             (cond
               ((and (pair? spec) (eq? (car spec) 'range-type))
                (loop (cadr spec)))
               ((and (pair? spec) (eq? (car spec) 'type-ref))
                (let ((name (cadr spec)))
                  (cond
                    ((eq? name 'boolean) '(false true))
                    (else '()))))
               ((eq? spec 'boolean) '(false true))
               (else '())))))
        (else '()))))

(define (decl-direct-value-names decl)
  (if (not (pair? decl))
      '()
      (case (car decl)
        ((object-decl generic-object-decl exception-decl exception-rename)
         (if (list? (cadr decl)) (cadr decl) '()))
        ((subprogram subprogram-forward subprogram-rename
          subprogram-instantiation entry-decl task-decl task-type-decl
          task-body-decl protected-decl protected-type-decl
          protected-type-stub protected-stub protected-body-decl
          protected-entry-body generic-subprogram-decl generic-package-decl
          package-spec package-body package-rename package-instantiation
          separate-body-stub separate-subprogram-stub)
         (if (and (>= (length decl) 2) (symbol? (cadr decl)))
             (list (cadr decl))
             '()))
        ((type-decl subtype-decl incomplete-type-decl extension-private-def)
         (if (and (>= (length decl) 3)
                  (not (eq? (car decl) 'extension-private-def)))
             (type-def-enum-literals (caddr decl))
             '()))
        ((generic-declaration)
         (let* ((formals (if (>= (length decl) 2) (cadr decl) '()))
                (unit (if (>= (length decl) 3) (caddr decl) #f))
                (form-exp (collect-decl-list-names formals)))
           (append
            (if (and (pair? unit) (>= (length unit) 2)
                     (symbol? (cadr unit)))
                (list (cadr unit))
                '())
            (car form-exp))))
        (else '()))))

(define (decl-direct-type-names decl)
  (if (not (pair? decl))
      '()
      (case (car decl)
        ((type-decl subtype-decl incomplete-type-decl
          task-type-decl task-type-stub
          protected-type-decl protected-type-stub)
         (if (and (>= (length decl) 2) (symbol? (cadr decl)))
             (list (cadr decl))
             '()))
        ((generic-declaration)
         (let ((formals (if (>= (length decl) 2) (cadr decl) '())))
           (cdr (collect-decl-list-names formals))))
        (else '()))))

(define (collect-decl-list-names decls)
  (let loop ((ds decls) (val-segments '()) (type-segments '()))
    (cond
      ((null? ds)
       (cons (concat-segments val-segments)
             (concat-segments type-segments)))
      ((and (pair? (car ds)) (eq? (caar ds) 'private-part))
       (let ((sub (collect-decl-list-names (cadr (car ds)))))
         (loop (cdr ds)
               (cons (car sub) val-segments)
               (cons (cdr sub) type-segments))))
      (else
       (loop (cdr ds)
             (cons (decl-direct-value-names (car ds)) val-segments)
             (cons (decl-direct-type-names (car ds)) type-segments))))))

(define (collect-private-subprogram-names decls)
  (let loop ((ds decls) (segments '()))
    (cond
      ((null? ds) (concat-segments segments))
      ((not (pair? (car ds))) (loop (cdr ds) segments))
      ((eq? (caar ds) 'private-part)
       (loop (cdr ds) (cons (collect-private-subprogram-names
                             (cadr (car ds)))
                           segments)))
      ((memq (caar ds)
             '(subprogram subprogram-forward subprogram-rename
               subprogram-instantiation entry-decl generic-subprogram-decl))
       (loop (cdr ds)
             (cons (decl-direct-value-names (car ds)) segments)))
      (else (loop (cdr ds) segments)))))

(define (collect-decl-list-public-names decls)
  (let loop ((ds decls) (val-segments '()) (type-segments '()))
    (cond
      ((null? ds)
       (cons (concat-segments val-segments)
             (concat-segments type-segments)))
      ((and (pair? (car ds)) (eq? (caar ds) 'private-part))
       (loop (cdr ds)
             (cons (collect-private-subprogram-names (cadr (car ds)))
                   val-segments)
             type-segments))
      (else
       (loop (cdr ds)
             (cons (decl-direct-value-names (car ds)) val-segments)
             (cons (decl-direct-type-names (car ds)) type-segments))))))

(define (collect-package-exports-mode tree public? acc)
  (cond
    ((not (pair? tree)) acc)
    ((symbol? (car tree))
     (let* ((tag (car tree))
            (decl-names (if public?
                            collect-decl-list-public-names
                            collect-decl-list-names)))
       (if (eq? tag 'generic-declaration)
           (let* ((formals (if (>= (length tree) 2) (cadr tree) '()))
                  (unit (if (>= (length tree) 3) (caddr tree) #f))
                  (rest-acc
                   (collect-package-exports-mode (cdr tree) public? acc)))
             (if (and (pair? unit)
                      (eq? (car unit) 'package-spec)
                      (>= (length unit) 3)
                      (symbol? (cadr unit))
                      (list? (caddr unit)))
                 (let* ((form-exp (collect-decl-list-names formals))
                        (spec-exp (decl-names (caddr unit)))
                        (exports
                         (cons (append (car form-exp) (car spec-exp))
                               (append (cdr form-exp) (cdr spec-exp)))))
                   (cons (cons (cadr unit) exports) rest-acc))
                 rest-acc))
           (let* ((acc
                   (if (and (eq? tag 'package-spec)
                            (>= (length tree) 3)
                            (symbol? (cadr tree))
                            (list? (caddr tree)))
                       (cons (cons (cadr tree)
                                   (decl-names (caddr tree)))
                             acc)
                       acc)))
             (collect-package-exports-mode (cdr tree) public? acc)))))
    (else
     (collect-package-exports-mode
      (car tree) public?
      (collect-package-exports-mode (cdr tree) public? acc)))))

(define (collect-qualified-package-exports tree public? acc)
  (let walk ((tree tree) (prefix #f) (acc acc))
    (cond
      ((not (pair? tree)) acc)
      ((and (symbol? (car tree))
            (eq? (car tree) 'package-spec)
            (>= (length tree) 3)
            (symbol? (cadr tree))
            (list? (caddr tree)))
       (let* ((name (cadr tree))
              (full (if prefix
                        (string->symbol
                         (string-append (symbol->string prefix) "."
                                        (symbol->string name)))
                        name))
              (exports ((if public?
                            collect-decl-list-public-names
                            collect-decl-list-names)
                        (caddr tree)))
              (acc (if prefix
                       (cons (cons full exports) acc)
                       acc)))
         (walk (cdr tree) full acc)))
      ((symbol? (car tree))
       (walk (cdr tree) prefix acc))
      (else
       (let* ((acc (walk (car tree) prefix acc))
              (acc (walk (cdr tree) prefix acc)))
         acc)))))
(define (collect-package-exports tree acc)
  (collect-qualified-package-exports
   tree #t (collect-package-exports-mode tree #t acc)))

(define (collect-package-body-exports tree acc)
  (collect-qualified-package-exports
   tree #f (collect-package-exports-mode tree #f acc)))

(define (discriminant-names eqs)
  (let loop ((ds (if (list? eqs) eqs '())) (acc '()))
    (cond
      ((null? ds) acc)
      ((and (pair? (car ds)) (symbol? (caar ds)))
       (loop (cdr ds) (cons (caar ds) acc)))
      (else (loop (cdr ds) acc)))))

(define (collect-protected-exports tree acc)
  (cond
    ((not (pair? tree)) acc)
    ((symbol? (car tree))
     (let* ((tag (car tree))
            (acc
             (if (and (memq tag '(protected-type-decl protected-decl))
                      (>= (length tree) 5)
                      (symbol? (cadr tree)))
                 (let* ((discs (if (>= (length tree) 3)
                                   (list-ref tree 2) '()))
                        (ops (if (>= (length tree) 4)
                                 (list-ref tree 3) '()))
                        (components (if (>= (length tree) 5)
                                        (list-ref tree 4) '()))
                        (comp (collect-decl-list-names components))
                        (op-exp (collect-decl-list-names ops))
                        (exports
                         (cons (append (discriminant-names discs)
                                       (car comp) (car op-exp))
                               (append (cdr comp) (cdr op-exp)))))
                   (cons (cons (cadr tree) exports) acc))
                 acc)))
       (collect-protected-exports (cdr tree) acc)))
    (else
     (collect-protected-exports (car tree)
                                (collect-protected-exports (cdr tree) acc)))))

(define (collect-package-spec-uses tree acc)
  (cond
    ((not (pair? tree)) acc)
    ((and (symbol? (car tree))
          (eq? (car tree) 'package-spec)
          (>= (length tree) 3)
          (symbol? (cadr tree))
          (list? (caddr tree)))
     (let* ((name (cadr tree))
            (uses
             (let loop ((ds (caddr tree)) (us '()))
               (cond
                 ((null? ds) (reverse us))
                 ((and (pair? (car ds))
                       (eq? (caar ds) 'private-part))
                  (loop (cdr ds)
                        (append-reverse (map cadr
                                             (decl-use-clauses
                                              (cadr (car ds))))
                                        us)))
                 ((and (pair? (car ds))
                       (eq? (caar ds) 'use-clause))
                  (loop (cdr ds) (cons (cadr (car ds)) us)))
                 (else (loop (cdr ds) us)))))
            (acc (cons (cons name uses) acc)))
       (collect-package-spec-uses (cdr tree) acc)))
    ((not (pair? tree)) acc)
    ((symbol? (car tree))
     (collect-package-spec-uses (cdr tree) acc))
    (else
     (collect-package-spec-uses (car tree)
                                (collect-package-spec-uses (cdr tree) acc)))))

(define (collect-package-derived-parents tree acc)
  (cond
    ((not (pair? tree)) acc)
    ((and (symbol? (car tree))
          (eq? (car tree) 'package-spec)
          (>= (length tree) 3)
          (symbol? (cadr tree))
          (list? (caddr tree)))
     (let* ((name (cadr tree))
            (parents
             (let loop ((ds (caddr tree)) (ps '()))
               (cond
                 ((null? ds) (reverse ps))
                 ((and (pair? (car ds))
                       (eq? (caar ds) 'private-part))
                  (let inner ((sub (cadr (car ds))) (ps ps))
                    (if (null? sub)
                        (loop (cdr ds) ps)
                        (let ((p (and (pair? (car sub))
                                      (derived-parent-package (car sub)))))
                          (inner (cdr sub)
                                 (if p (cons p ps) ps))))))
                 (else
                  (let ((p (and (pair? (car ds))
                                (derived-parent-package (car ds)))))
                    (if p (loop (cdr ds) (cons p ps))
                        (loop (cdr ds) ps))))))))
       (collect-package-derived-parents (cdr tree)
                                         (cons (cons name parents) acc))))
    ((symbol? (car tree))
     (collect-package-derived-parents (cdr tree) acc))
    (else
     (collect-package-derived-parents
      (car tree)
      (collect-package-derived-parents (cdr tree) acc)))))

(define (scope-package-exports-transitive-with scope name lookup)
  (let loop ((names (list name)) (seen '())
             (val-segments '()) (type-segments '()))
    (if (null? names)
        (cons (concat-segments val-segments)
              (concat-segments type-segments))
        (let ((n (car names)))
          (if (or (not (symbol? n)) (memq n seen))
              (loop (cdr names) seen val-segments type-segments)
              (let* ((exports (lookup scope n))
                     (parents (let ((entry (assq n *package-derived-parents*)))
                                (and entry (cdr entry))))
                     (val-segments (if exports
                                       (cons (car exports) val-segments)
                                       val-segments))
                     (type-segments (if exports
                                        (cons (cdr exports) type-segments)
                                        type-segments))
                     (more (append (if (list? parents) parents '())
                                   (cdr names))))
                (loop more (cons n seen)
                      val-segments type-segments)))))))

(define (scope-package-exports-transitive scope name)
  (scope-package-exports-transitive-with scope name scope-lookup-package))

(define (scope-package-body-exports-transitive scope name)
  (scope-package-exports-transitive-with scope name scope-lookup-body-package))

(define (scope-import-package scope name)
  (let ((exports (scope-package-exports-transitive scope name)))
    (if (or (pair? (car exports)) (pair? (cdr exports)))
        (scope-add-exports scope exports)
        scope)))

(define (scope-apply-context scope clause)
  (if (not (pair? clause))
      scope
      (case (car clause)
        ((with-clause)
         (let ((name (cadr clause)))
           (if (symbol? name)
               (let ((first (package-first-name name)))
                 (scope-add-values scope
                                   (if (eq? first name)
                                       (list name)
                                       (list name first))))
               scope)))
        ((use-clause) (scope-import-package scope (cadr clause)))
        ((use-all-type-clause)
         (check-use-type-visible scope (cadr clause))
         (let* ((name (cadr clause))
                (parent (and (symbol? name) (package-parent-name name))))
           (if parent
               (scope-import-package scope parent)
               scope)))
        ((use-type-clause)
         (check-use-type-visible scope (cadr clause))
         scope)
        (else scope))))

(define (scope-apply-contexts scope contexts)
  (for-each (lambda (clause)
              (set! scope (scope-apply-context scope clause)))
            contexts)
  scope)

(define (decl-use-clauses decls)
  (let loop ((ds decls) (acc '()))
    (cond
      ((null? ds) (reverse acc))
      ((not (pair? (car ds))) (loop (cdr ds) acc))
      ((eq? (caar ds) 'private-part)
       (let ((sub (decl-use-clauses (cadr (car ds)))))
         (loop (cdr ds) (append-reverse sub acc))))
      ((memq (caar ds) '(use-clause use-type-clause use-all-type-clause))
       (loop (cdr ds) (cons (car ds) acc)))
      (else (loop (cdr ds) acc)))))

(define (scope-apply-decl-uses scope decls)
  (for-each (lambda (clause)
              (set! scope (scope-apply-context scope clause)))
            (decl-use-clauses decls))
  scope)

(define (list-drop items count)
  (let loop ((xs items) (n count))
    (if (or (= n 0) (null? xs))
        xs
        (loop (cdr xs) (- n 1)))))

(define (dotted-package-prefix name)
  (if (and (symbol? name) (dotted-symbol? name))
      (let* ((text (symbol->string name))
             (len (string-length text)))
        (let loop ((i (- len 1)))
          (cond
            ((< i 0) #f)
            ((char=? (string-ref text i) #\.)
             (string->symbol (substring text 0 i)))
            (else (loop (- i 1))))))
      #f))

(define (derived-parent-package decl)
  (if (and (pair? decl) (eq? (car decl) 'type-decl)
           (>= (length decl) 3))
      (let ((def (caddr decl)))
        (if (and (pair? def)
                 (memq (car def)
                       '(derived-def record-extension-def)))
            (let ((base (cadr def)))
              (if (and (pair? base)
                       (memq (car base) '(type-ref class-wide-ref base-type-ref))
                       (symbol? (cadr base)))
                  (dotted-package-prefix (cadr base))
                  #f))
            #f))
      #f))

))
