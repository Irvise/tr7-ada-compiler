;;; Lexical, use-clause and package scope resolution pass.
(define-library (tr7-ada checks-scope)
  (export run-scope-pass! static-check-use static-check-use-type)
  (import (scheme base)
          (scheme char)
          (tr7-ada util)
          (tr7-ada values)
          (tr7-ada checks-core)
          )
  (begin

(define *known-package-names* '())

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
      (string-prefix? "system." (symbol->string name))))

(define (static-check-use name)
  (when (and (symbol? name) (not (package-visible? name)))
    (check-error
     (string-append "use of undeclared package '"
                    (symbol->string name) "'"))))

(define (static-check-use-type selected)
  (let ((parent (and (symbol? selected) (package-parent-name selected))))
    (when parent
      (static-check-use parent))))

(define *predefined-type-names*
  '(integer natural positive short_integer long_integer long_long_integer
    float short_float long_float long_long_float duration boolean character
    wide_character wide_wide_character string wide_string wide_wide_string
    address file_type file_mode count count_type hash_type positive_count field number_base time time_span seconds_count vector cursor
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
    name_case_kind unknown case_sensitive case_insensitive case_preserving set_true set_false current_state suspend_until_true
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
    image imaginary in_file index index_non_blank insert inside integer
    interfaces internal_tag is_basic is_character is_in is_iso_646 is_open is_string
    is_subset iso_646 j latin_1 layout_error left length less_case_insensitive
    limited_controlled line line_length long_float long_integer lower_case_map maps max_image_width
    max_length max_picture_length membership mode_error month move name_error natural
    new_line new_page not null_address null_bounded_string null_bounded_wide_string null_set null_unbounded_string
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
    to_basic to_bounded_string to_bounded_wide_string to_character
    to_domain to_iso_646 to_lower to_mapping to_picture to_range to_ranges to_sequence
    to_set to_string to_unbounded_string to_upper to_wide_character to_wide_string to_wide_wide_character to_wide_wide_string
    translate translation_error trim trim_end true unbounded unbounded_slice unbounded_string
    uniform uniformly_distributed upper_case_map use_error utf_16 utf_16_string utf_16_wide_string utf_16be
    utf_16be_string utf_16le utf_16le_string utf_8 utf_8_string utf_string valid value
    wide_character wide_character_mapping wide_character_mapping_function wide_character_sequence wide_character_set wide_fixed wide_maps wide_space
    wide_string wide_wide_character wide_wide_character_mapping wide_wide_character_mapping_function wide_wide_character_sequence wide_wide_character_set wide_wide_fixed wide_wide_maps
    wide_wide_space wide_wide_string xor year))

(define *package-exports* '())

(define *package-body-exports* '())

(define *package-spec-uses* '())

(define *package-derived-parents* '())

(define *package-spec-contexts* '())

(define *unit-contexts* '())

(define *unit-decl-exports* '())

(define *protected-exports* '())

(define (make-scope values types)
  (list (list values types '() '())))

(define (scope-push-value-frame scope names bindings)
  (cons (list names '() '() bindings) scope))

(define (scope-add-values scope names)
  (if (null? names)
      scope
      (let ((frame (car scope)))
        (cons (list (append names (car frame))
                    (cadr frame)
                    (caddr frame)
                    (cadddr frame))
              (cdr scope)))))

(define (scope-add-types scope names)
  (if (null? names)
      scope
      (let ((frame (car scope)))
        (cons (list (car frame)
                    (append names (cadr frame))
                    (caddr frame)
                    (cadddr frame))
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
        (cons (list (car frame) (cadr frame) packages (cadddr frame))
              (cdr scope)))))

(define (filter-package name packages)
  (if (null? packages)
      '()
      (if (eq? (caar packages) name)
          (filter-package name (cdr packages))
          (cons (car packages) (filter-package name (cdr packages))))))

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
        (cons (list (car frame) (cadr frame) (caddr frame)
                    (append bindings (cadddr frame)))
              (cdr scope)))))

(define (scope-lookup-value-type scope name)
  (let loop ((frames scope))
    (and (pair? frames)
         (or (let ((entry (assq name (cadddr (car frames)))))
               (and entry (cdr entry)))
             (loop (cdr frames))))))

(define (decl-direct-value-types decl)
  (if (and (pair? decl)
           (eq? (car decl) 'object-decl)
           (>= (length decl) 4)
           (list? (cadr decl)))
      (let ((names (cadr decl))
            (type-spec (list-ref decl 3)))
        (map (lambda (n) (cons n type-spec)) names))
      '()))

(define (collect-decl-list-value-types decls)
  (let loop ((ds decls) (acc '()))
    (cond
      ((null? ds) acc)
      ((and (pair? (car ds)) (eq? (caar ds) 'private-part))
       (loop (cdr ds)
             (append (collect-decl-list-value-types (cadr (car ds)))
                     acc)))
      (else
       (loop (cdr ds)
             (append (decl-direct-value-types (car ds)) acc))))))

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
                  long_long_integer float short_float long_float
                  long_long_float duration))
     'numeric)
    ((eq? name 'boolean) 'boolean)
    ((memq name '(character wide_character wide_wide_character)) 'character)
    ((memq name '(string wide_string wide_wide_string)) 'string)
    (else #f)))

(define (type-spec-category spec)
  (if (and (pair? spec)
           (eq? (car spec) 'type-ref)
           (symbol? (cadr spec))
           (not (dotted-symbol? (cadr spec))))
      (predefined-type-category (cadr spec))
      #f))

(define (expression-category expr scope)
  (if (not (pair? expr))
      #f
      (case (car expr)
        ((int real) 'numeric)
        ((char) 'character)
        ((string) 'string)
        ((name)
         (let ((name (cadr expr)))
           (cond
             ((memq name '(true false)) 'boolean)
             (else
              (let ((type-spec (scope-lookup-value-type scope name)))
                (and type-spec (type-spec-category type-spec)))))))
        (else #f))))

(define (check-expression-category type-spec expr scope label)
  (let ((declared (type-spec-category type-spec))
        (actual (expression-category expr scope)))
    (when (and declared actual (not (eq? declared actual)))
      (check-error
       (string-append "incompatible expression type for "
                      label)))))

(define (scope-lookup-package scope name)
  (let loop ((frames scope))
    (cond
      ((null? frames)
       (let ((entry (and (symbol? name) (assq name *package-exports*))))
         (and entry (cdr entry))))
      (else
       (let ((entry (and (symbol? name)
                         (assq name (caddr (car frames))))))
         (if entry
             (cadr entry)
             (loop (cdr frames))))))))

(define (scope-lookup-visible-package scope name)
  ;; In Ada, a local object or type declaration hides an outer package of
  ;; the same name, so `P.Component` denotes a selected component rather
  ;; than a package member in that shadowing scope.
  (let loop ((frames scope))
    (cond
      ((null? frames)
       (let ((entry (and (symbol? name) (assq name *package-exports*))))
         (and entry (cdr entry))))
      (else
       (let ((frame (car frames)))
         (cond
           ((and (symbol? name) (assq name (caddr frame)))
            => cadr)
           ((or (memq name (car frame))
                (memq name (cadr frame)))
            #f)
           (else (loop (cdr frames)))))))))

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
        ((object-decl generic-object-decl exception-decl)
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
  (let loop ((ds decls) (vals '()) (types '()))
    (cond
      ((null? ds) (cons vals types))
      ((and (pair? (car ds)) (eq? (caar ds) 'private-part))
       (let ((sub (collect-decl-list-names (cadr (car ds)))))
         (loop (cdr ds)
               (append (car sub) vals)
               (append (cdr sub) types))))
      (else
       (loop (cdr ds)
             (append (decl-direct-value-names (car ds)) vals)
             (append (decl-direct-type-names (car ds)) types))))))

(define (collect-private-subprogram-names decls)
  (let loop ((ds decls) (vals '()))
    (cond
      ((null? ds) vals)
      ((not (pair? (car ds))) (loop (cdr ds) vals))
      ((eq? (caar ds) 'private-part)
       (loop (cdr ds) (append (collect-private-subprogram-names
                               (cadr (car ds))) vals)))
      ((memq (caar ds)
             '(subprogram subprogram-forward subprogram-rename
               subprogram-instantiation entry-decl generic-subprogram-decl))
       (loop (cdr ds)
             (append (decl-direct-value-names (car ds)) vals)))
      (else (loop (cdr ds) vals)))))

(define (collect-decl-list-public-names decls)
  (let loop ((ds decls) (vals '()) (types '()))
    (cond
      ((null? ds) (cons vals types))
      ((and (pair? (car ds)) (eq? (caar ds) 'private-part))
       (loop (cdr ds)
             (append (collect-private-subprogram-names (cadr (car ds)))
                     vals)
             types))
      (else
       (loop (cdr ds)
             (append (decl-direct-value-names (car ds)) vals)
             (append (decl-direct-type-names (car ds)) types))))))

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

(define (collect-package-exports tree acc)
  (collect-package-exports-mode tree #t acc))

(define (collect-package-body-exports tree acc)
  (collect-package-exports-mode tree #f acc))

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
                        (append (reverse (map cadr
                                              (decl-use-clauses
                                               (cadr (car ds)))))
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
  (let loop ((names (list name)) (seen '()) (vals '()) (types '()))
    (if (null? names)
        (cons vals types)
        (let ((n (car names)))
          (if (or (not (symbol? n)) (memq n seen))
              (loop (cdr names) seen vals types)
              (let* ((exports (lookup scope n))
                     (parents (let ((entry (assq n *package-derived-parents*)))
                                (and entry (cdr entry))))
                     (vals (if exports (append (car exports) vals) vals))
                     (types (if exports (append (cdr exports) types) types))
                     (more (append (if (list? parents) parents '())
                                   (cdr names))))
                (loop more (cons n seen) vals types)))))))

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
         (let* ((name (cadr clause))
                (parent (and (symbol? name) (package-parent-name name))))
           (if parent
               (scope-import-package scope parent)
               scope)))
        ((use-type-clause) scope)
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
         (loop (cdr ds) (append (reverse sub) acc))))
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

(define (walk-scope tree scope)
  (walk-scope-mode tree scope #f))

(define (walk-scope-mode tree scope generic-actual?)
  (cond
    ((not (pair? tree)) #t)
    ((and (symbol? (car tree)) (eq? (car tree) 'choices))
     (for-each
      (lambda (choice)
        (unless (and (pair? choice)
                     (eq? (car choice) 'name)
                     (symbol? (cadr choice)))
          (walk-scope-mode choice scope generic-actual?)))
      (cadr tree))
     (walk-scope-mode (caddr tree) scope generic-actual?))
    ((and (symbol? (car tree))
          (eq? (car tree) 'quantified)
          (>= (length tree) 7))
     (let ((var (caddr tree))
           (domain (list-ref tree 5))
           (predicate (list-ref tree 6)))
       (walk-scope-mode domain scope generic-actual?)
       (walk-scope-mode predicate
                        (scope-add-values scope (list var))
                        generic-actual?)))
    ((and (symbol? (car tree))
          (eq? (car tree) 'name)
          (= (length tree) 2)
          (symbol? (cadr tree)))
     (let ((name (cadr tree)))
       (when (and (not (dotted-symbol? name))
                  (not (scope-visible-name? scope name)))
         (check-error
          (string-append "undeclared name '"
                         (symbol->string name) "'")))))
    ((and (symbol? (car tree))
          (eq? (car tree) 'select)
          (= (length tree) 3)
          (pair? (cadr tree))
          (eq? (car (cadr tree)) 'name)
          (= (length (cadr tree)) 2)
          (symbol? (cadr (cadr tree))))
     (let* ((base-name (cadr (cadr tree)))
            (member (caddr tree))
            (exports
             (and (scope-lookup-visible-package scope base-name)
                  (scope-package-exports-transitive scope base-name))))
       (walk-scope-mode (cadr tree) scope generic-actual?)
       (when (and exports (symbol? member))
         (let ((full (string->symbol
                      (string-append (symbol->string base-name) "."
                                     (symbol->string member)))))
           (when (and (not (memq member (car exports)))
                      (not (memq member (cdr exports)))
                      (not (memq member
                                 '(= /= < <= > >= + - * / ** & and or
                                   xor not abs mod rem)))
                      (not (assq full *package-exports*)))
             (check-error
              (string-append "undeclared member '"
                             (symbol->string member)
                             "' in package '"
                             (symbol->string base-name) "'")))))))
    ((and (symbol? (car tree))
          (memq (car tree) '(type-ref class-wide-ref base-type-ref)))
     (let ((name (if (>= (length tree) 2) (cadr tree) #f)))
       (cond
         ((and (symbol? name) (dotted-symbol? name)
               (not generic-actual?))
          (let* ((prefix (dotted-package-prefix name))
                 (exports (and prefix (scope-lookup-package scope prefix)))
                 (member (dotted-symbol-suffix name)))
            (when (and exports member)
              (when (and (not (memq member (cdr exports)))
                         (not (memq member (car exports)))
                         (not (assq name *package-exports*)))
                (check-error
                 (string-append "undeclared type/member '"
                                (symbol->string member)
                                "' in package '"
                                (symbol->string prefix) "'"))))))
         ((and (symbol? name) (not (dotted-symbol? name)))
          (if generic-actual?
              (when (not (scope-visible-name? scope name))
                (check-error
                 (string-append "undeclared name '"
                                (symbol->string name) "'")))
              (when (not (scope-has-type? scope name))
                (check-error
                 (string-append "undeclared type '"
                                (symbol->string name) "'"))))))
       (walk-scope-mode (cddr tree) scope generic-actual?)))
    ((and (symbol? (car tree))
          (memq (car tree) '(package-instantiation
                             subprogram-instantiation)))
     (let* ((head-len (if (eq? (car tree) 'package-instantiation) 3 4))
            (head (list-head tree head-len))
            (rest (list-drop tree head-len)))
       (for-each (lambda (x) (walk-scope-mode x scope #f)) head)
       (walk-scope-mode rest scope #t)))
    (else
     (for-each (lambda (x) (walk-scope-mode x scope generic-actual?))
               tree))))

(define (walk-param-decls params scope)
  (for-each
   (lambda (p)
     (when (and (pair? p) (>= (length p) 3))
       (walk-scope (list-ref p 2) scope)
       (when (and (>= (length p) 4) (list-ref p 3))
         (walk-scope (list-ref p 3) scope))))
   params))

(define (collect-package-spec-contexts tree acc)
  (cond
    ((not (pair? tree)) acc)
    ((and (symbol? (car tree))
          (eq? (car tree) 'package-spec)
          (>= (length tree) 4)
          (symbol? (cadr tree)))
     (let ((acc (cons (cons (cadr tree) (cadddr tree)) acc)))
       (collect-package-spec-contexts (cdr tree) acc)))
    ((symbol? (car tree))
     (collect-package-spec-contexts (cdr tree) acc))
    (else
     (collect-package-spec-contexts (car tree)
                                    (collect-package-spec-contexts (cdr tree) acc)))))

(define (scope-add-decl-packages scope decls)
  (let loop ((ds decls) (scope scope))
    (if (null? ds)
        scope
        (let ((d (car ds)))
          (cond
            ((not (pair? d)) (loop (cdr ds) scope))
            ((eq? (car d) 'private-part)
             (loop (cdr ds) (scope-add-decl-packages scope (cadr d))))
            ((and (eq? (car d) 'package-spec)
                  (>= (length d) 3)
                  (symbol? (cadr d))
                  (list? (caddr d)))
             (loop (cdr ds)
                   (scope-add-package
                    scope (cadr d)
                    (collect-decl-list-public-names (caddr d))
                    (collect-decl-list-names (caddr d)))))
            ((eq? (car d) 'generic-declaration)
             (let ((formals (if (>= (length d) 2) (cadr d) '()))
                   (unit (if (>= (length d) 3) (caddr d) #f)))
               (if (and (pair? unit)
                        (eq? (car unit) 'package-spec)
                        (>= (length unit) 3)
                        (symbol? (cadr unit))
                        (list? (caddr unit)))
                   (let* ((form-exp (collect-decl-list-names formals))
                          (spec-public (collect-decl-list-public-names (caddr unit)))
                          (spec-full (collect-decl-list-names (caddr unit)))
                          (exports
                           (cons (append (car form-exp) (car spec-public))
                                 (append (cdr form-exp) (cdr spec-public))))
                          (full-exports
                           (cons (append (car form-exp) (car spec-full))
                                 (append (cdr form-exp) (cdr spec-full)))))
                     (loop (cdr ds)
                           (scope-add-package scope (cadr unit)
                                              exports full-exports)))
                   (loop (cdr ds) scope))))
            ((and (eq? (car d) 'package-rename)
                  (>= (length d) 3)
                  (symbol? (cadr d)))
             (let ((exports (scope-lookup-package scope (caddr d))))
               (loop (cdr ds)
                     (if exports
                         (scope-add-package scope (cadr d) exports)
                         scope))))
            ((and (eq? (car d) 'package-instantiation)
                  (>= (length d) 3)
                  (symbol? (cadr d)))
             (let ((exports (scope-lookup-package scope (caddr d))))
               (loop (cdr ds)
                     (if exports
                         (scope-add-package scope (cadr d) exports)
                         scope))))
            (else (loop (cdr ds) scope)))))))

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

(define (scope-add-derived-parent-packages scope decls)
  (let loop ((ds decls) (scope scope))
    (if (null? ds)
        scope
        (let ((pkg (derived-parent-package (car ds))))
          (if pkg
              (loop (cdr ds) (scope-import-package scope pkg))
              (loop (cdr ds) scope))))))

(define (scope-add-ancestor-packages scope name)
  (let loop ((parent (and (symbol? name) (package-parent-name name)))
             (scope scope))
    (if (and parent (symbol? parent))
        (let ((exports (scope-lookup-package scope parent)))
          (loop (package-parent-name parent)
                (if exports
                    (scope-add-exports scope exports)
                    scope)))
        scope)))

(define (scope-add-ancestor-body-packages scope name)
  (let loop ((parent (and (symbol? name) (package-parent-name name)))
             (scope scope))
    (if (and parent (symbol? parent))
        (let ((exports (scope-lookup-body-package scope parent)))
          (loop (package-parent-name parent)
                (if exports
                    (scope-add-exports scope exports)
                    scope)))
        scope)))

(define (scope-package-body-contexts scope name contexts)
  (let* ((spec-contexts
          (let ((entry (and (symbol? name)
                            (assq name *package-spec-contexts*))))
            (and entry (cdr entry))))
         (scope (scope-apply-contexts scope spec-contexts))
         (scope (scope-apply-contexts scope contexts)))
    (scope-add-ancestor-body-packages scope name)))

(define (looks-like-record-field? x)
  (and (pair? x)
       (symbol? (car x))
       (pair? (cdr x))
       (pair? (cadr x))
       (memq (car (cadr x))
             '(type-ref subtype-ref range-type range-type-expr constrained-array
               array-spec scalar-ref class-wide-ref base-type-ref
               access-spec not-null-spec access-def
               derived-def record-extension-def))))

(define (collect-record-component-names tree acc)
  (cond
    ((not (pair? tree)) acc)
    ((looks-like-record-field? tree)
     (collect-record-component-names
      (cdr tree) (cons (car tree) acc)))
    (else
     (collect-record-component-names
      (car tree)
      (collect-record-component-names (cdr tree) acc)))))

(define *task-entry-map* '())

(define *task-discriminant-map* '())

(define (collect-task-discriminant-map decls)
  (let loop ((ds decls) (acc '()))
    (if (null? ds)
        acc
        (let ((decl (car ds)))
          (if (and (pair? decl)
                   (memq (car decl) '(task-type-decl task-decl))
                   (symbol? (cadr decl)))
              (let* ((tag (car decl))
                     (discs (if (eq? tag 'task-type-decl)
                                (and (>= (length decl) 5) (list-ref decl 4))
                                (and (>= (length decl) 4) (list-ref decl 3)))))
                (loop (cdr ds)
                      (cons (cons (cadr decl) (discriminant-names discs))
                            acc)))
              (loop (cdr ds) acc))))))

(define *generic-body-formals* '())

(define (task-decl-entry-names decl)
  (let ((entries (and (>= (length decl) 3) (caddr decl))))
    (let loop ((es (if (list? entries) entries '())) (acc '()))
      (cond
        ((null? es) acc)
        ((and (pair? (car es))
              (eq? (car (car es)) 'entry-decl)
              (>= (length (car es)) 2)
              (symbol? (cadr (car es))))
         (loop (cdr es) (cons (cadr (car es)) acc)))
        (else (loop (cdr es) acc))))))

(define (collect-task-entry-map decls)
  (let loop ((ds decls) (acc '()))
    (if (null? ds)
        acc
        (loop (cdr ds)
              (if (and (pair? (car ds))
                       (eq? (car (car ds)) 'task-decl)
                       (symbol? (cadr (car ds))))
                  (cons (cons (cadr (car ds))
                              (task-decl-entry-names (car ds)))
                        acc)
                  acc)))))

(define (walk-scope-decls decls scope)
  (let ((saved-task-entry-map *task-entry-map*)
        (saved-task-discriminant-map *task-discriminant-map*))
    (set! *task-entry-map*
          (append (collect-task-entry-map decls) *task-entry-map*))
    (set! *task-discriminant-map*
          (append (collect-task-discriminant-map decls)
                  *task-discriminant-map*))
    (let* ((names (collect-decl-list-names decls))
           (scope (scope-add-exports scope names))
           (scope (scope-add-value-types
                   scope (collect-decl-list-value-types decls)))
           (scope (scope-add-decl-packages scope decls))
           (scope (scope-apply-decl-uses scope decls))
           (scope (scope-add-derived-parent-packages scope decls)))
      (for-each (lambda (decl) (walk-scope-decl decl scope)) decls)
      (set! *task-entry-map* saved-task-entry-map)
      (set! *task-discriminant-map* saved-task-discriminant-map)
      scope)))

(define (walk-scope-stmts stmts scope)
  (for-each (lambda (stmt) (walk-scope-stmt stmt scope)) stmts))

(define (find-package-exports-by-name name)
  (let ((entry (assq name *package-exports*)))
    (if entry
        (cdr entry)
        (let* ((suffix (and (symbol? name) (dotted-symbol-suffix name)))
               (entry (and suffix (assq suffix *package-exports*))))
          (and entry (cdr entry))))))

(define (resolve-formal-package-template-name target aliases)
  (let* ((first (package-first-name target))
         (alias (assq first aliases)))
    (if alias
        (replace-dotted-first-component target (cdr alias))
        target)))

(define (scope-add-generic-formal-packages scope formals)
  (let loop ((fs formals) (scope scope) (aliases '()))
    (if (null? fs)
        scope
        (let ((formal (car fs)))
          (if (and (pair? formal)
                   (eq? (car formal) 'generic-package-decl)
                   (symbol? (cadr formal)))
              (let* ((formal-name (cadr formal))
                     (raw-target (caddr formal))
                     (target (if (symbol? raw-target)
                                 (resolve-formal-package-template-name
                                  raw-target aliases)
                                 raw-target))
                     (exports
                      (or (and (symbol? target)
                               (let ((e (scope-package-exports-transitive
                                         scope target)))
                                 (if (or (pair? (car e)) (pair? (cdr e)))
                                     e
                                     (find-package-exports-by-name target))))
                          (cons '() '())))
                     (aliases (if (symbol? raw-target)
                                  (cons (cons formal-name target) aliases)
                                  aliases)))
                (loop (cdr fs)
                      (scope-add-package scope formal-name exports exports)
                      aliases))
              (loop (cdr fs) scope aliases))))))

(define (walk-scope-decl decl scope)
  (if (not (pair? decl))
      #t
      (case (car decl)
        ((subprogram)
         (let* ((params (if (>= (length decl) 4) (list-ref decl 3) '()))
                (ret (if (>= (length decl) 5) (list-ref decl 4) #f))
                (decls (if (>= (length decl) 6) (list-ref decl 5) '()))
                (body (if (>= (length decl) 7) (list-ref decl 6) '())))
           (walk-param-decls params scope)
           (when ret (walk-scope ret scope))
           (let* ((inner (scope-push-value-frame
                          scope
                          (parameter-list-names params)
                          (parameter-value-types params)))
                  (inner (if (>= (length decl) 2)
                             (scope-add-values inner (list (cadr decl)))
                             inner))
                  (inner (walk-scope-decls decls inner)))
             (walk-scope-stmts body inner))))
        ((subprogram-forward subprogram-rename)
         (when (>= (length decl) 4)
           (walk-param-decls (list-ref decl 3) scope))
         (when (and (>= (length decl) 5) (list-ref decl 4))
           (walk-scope (list-ref decl 4) scope)))
        ((generic-subprogram-decl)
         (when (>= (length decl) 4)
           (walk-param-decls (list-ref decl 3) scope))
         (when (and (>= (length decl) 5) (list-ref decl 4))
           (walk-scope (list-ref decl 4) scope)))
        ((entry-decl)
         (when (>= (length decl) 4)
           (walk-param-decls (list-ref decl 3) scope)))
        ((type-decl subtype-decl incomplete-type-decl extension-private-def)
         (let* ((def (if (and (not (eq? (car decl) 'extension-private-def))
                              (>= (length decl) 3))
                         (caddr decl)
                         (cdr decl)))
                (local (collect-record-component-names def '()))
                (inner (scope-add-values scope local)))
           (walk-scope (cdr decl) inner)))
        ((object-decl)
         (let ((type-spec (if (>= (length decl) 4) (list-ref decl 3) #f))
               (init (if (>= (length decl) 5) (list-ref decl 4) #f)))
           (when (and type-spec init)
             (check-expression-category
              type-spec init scope
              (string-append "object '"
                             (if (and (pair? (cadr decl))
                                      (symbol? (car (cadr decl))))
                                 (symbol->string (car (cadr decl)))
                                 "?")
                             "'")))
           (walk-scope (cddr decl) scope)))
        ((generic-object-decl exception-decl)
         (walk-scope (cddr decl) scope))
        ((use-clause use-type-clause use-all-type-clause) #t)
        ((package-spec)
         (let* ((decls (if (>= (length decl) 3) (list-ref decl 2) '()))
                (contexts (if (>= (length decl) 4) (list-ref decl 3) '()))
                (inner (scope-apply-contexts scope contexts)))
           (walk-scope-decls decls inner)))
        ((package-body)
         (let* ((name (if (>= (length decl) 2) (cadr decl) #f))
                (decls (if (>= (length decl) 3) (list-ref decl 2) '()))
                (stmts (if (>= (length decl) 4) (list-ref decl 3) '()))
                (contexts (if (>= (length decl) 5) (list-ref decl 4) '()))
                (inner (scope-package-body-contexts scope name contexts))
                (spec (and (symbol? name)
                           (scope-package-body-exports-transitive inner name)))
                (inner (if spec (scope-add-exports inner spec) inner)))
           (let ((body-scope (walk-scope-decls decls inner)))
             (walk-scope-stmts stmts body-scope))))
        ((private-part)
         (walk-scope-decls (cadr decl) scope))
        ((generic-declaration)
         (let* ((formals (if (>= (length decl) 2) (cadr decl) '()))
                (unit (if (>= (length decl) 3) (caddr decl) #f))
                (inner (scope-add-exports
                        scope (collect-decl-list-names formals)))
                (inner (scope-add-generic-formal-packages inner formals))
                (inner (scope-apply-decl-uses inner formals)))
           (for-each (lambda (formal)
                       (walk-scope-decl formal inner))
                     formals)
           (if unit (walk-scope-decl unit inner))))
        ((task-type-decl)
         (let ((entries (if (>= (length decl) 3) (caddr decl) '()))
               (progenitors (if (>= (length decl) 4) (cadddr decl) '())))
           (for-each (lambda (entry) (walk-scope-decl entry scope))
                     (if (list? entries) entries '()))
           (for-each (lambda (p) (walk-scope p scope))
                     (if (list? progenitors) progenitors '()))))
        ((task-decl)
         (let ((entries (if (>= (length decl) 3) (caddr decl) '())))
           (for-each (lambda (entry) (walk-scope-decl entry scope))
                     (if (list? entries) entries '()))))
        ((task-body-decl)
         (let* ((name (if (>= (length decl) 2) (cadr decl) #f))
                (decls (if (>= (length decl) 3) (list-ref decl 2) '()))
                (body (if (>= (length decl) 4) (list-ref decl 3) '()))
                (entries (let ((entry (and (symbol? name)
                                           (assq name *task-entry-map*))))
                           (if entry (cdr entry) '())))
                (discs (let ((entry (and (symbol? name)
                                         (assq name *task-discriminant-map*))))
                         (if entry (cdr entry) '())))
                (inner (walk-scope-decls decls
                                         (scope-add-values
                                          (scope-add-values scope entries)
                                          discs))))
           (walk-scope-stmts body inner)))
        ((protected-type-decl protected-decl)
         (let* ((discs (if (>= (length decl) 3) (list-ref decl 2) '()))
                (ops (if (>= (length decl) 4) (list-ref decl 3) '()))
                (components (if (>= (length decl) 5) (list-ref decl 4) '()))
                (disc-names (discriminant-names discs))
                (inner (scope-add-values scope disc-names)))
           (for-each
            (lambda (disc)
              (when (and (pair? disc) (>= (length disc) 2))
                (walk-scope (list-ref disc 1) inner)
                (when (and (>= (length disc) 3) (list-ref disc 2))
                  (walk-scope (list-ref disc 2) inner))))
            (if (list? discs) discs '()))
           (for-each (lambda (op) (walk-scope-decl op inner))
                     (if (list? ops) ops '()))
           (walk-scope-decls (if (list? components) components '()) inner)))
        ((protected-body-decl)
         (let* ((name (if (>= (length decl) 2) (cadr decl) #f))
                (ops (if (>= (length decl) 3) (caddr decl) '()))
                (spec (and (symbol? name)
                           (assq name *protected-exports*)))
                (inner (if spec (scope-add-exports scope (cdr spec)) scope))
                (inner (scope-add-exports
                        inner
                        (collect-decl-list-names
                         (if (list? ops) ops '())))))
           (for-each (lambda (op) (walk-scope-decl op inner))
                     (if (list? ops) ops '()))))
        ((protected-entry-body)
         (let* ((params (if (>= (length decl) 4) (list-ref decl 3) '()))
                (cond-expr (if (>= (length decl) 5) (list-ref decl 4) #f))
                (decls (if (>= (length decl) 6) (list-ref decl 5) '()))
                (body (if (>= (length decl) 7) (list-ref decl 6) '())))
           (walk-param-decls params scope)
           (when cond-expr (walk-scope cond-expr scope))
           (let* ((inner (scope-push-value-frame
                          scope
                          (parameter-list-names params)
                          (parameter-value-types params)))
                  (inner (walk-scope-decls decls inner)))
             (walk-scope-stmts body inner))))
        ((package-instantiation subprogram-instantiation)
         (walk-scope decl scope))
        ((package-rename separate-body-stub
          separate-subprogram-stub)
         (walk-scope (cdr decl) scope))
        (else
         (walk-scope (cdr decl) scope)))))

(define (walk-scope-stmt stmt scope)
  (if (not (pair? stmt))
      #t
      (case (car stmt)
        ((assign)
         (let ((target (cadr stmt))
               (value (caddr stmt)))
           (when (and (pair? target) (eq? (car target) 'name))
             (let ((type-spec (scope-lookup-value-type scope (cadr target))))
               (when type-spec
                 (check-expression-category
                  type-spec value scope
                  (string-append "assignment to '"
                                 (symbol->string (cadr target))
                                 "'")))))
           (walk-scope target scope)
           (walk-scope value scope)))
        ((labeled)
         (walk-scope-stmt (caddr stmt)
                          (scope-add-values scope (list (cadr stmt)))))
        ((goto) #t)
        ((exit)
         (when (caddr stmt) (walk-scope (caddr stmt) scope)))
        ((if)
         (for-each (lambda (branch)
                     (walk-scope (car branch) scope)
                     (walk-scope-stmts (cadr branch) scope))
                   (cadr stmt))
         (walk-scope-stmts (caddr stmt) scope))
        ((case)
         (walk-scope (cadr stmt) scope)
         (for-each (lambda (alt)
                     (walk-scope (car alt) scope)
                     (walk-scope-stmts (cadr alt) scope))
                   (caddr stmt)))
        ((for)
         (let* ((var (cadr stmt))
                (range (list-ref stmt 3))
                (body (list-ref stmt 4)))
           (walk-scope range scope)
           (walk-scope-stmts
            body (scope-add-values scope (list var)))))
        ((for-of)
         (let* ((var (cadr stmt))
                (sequence (cadddr stmt))
                (body (car (cddddr stmt))))
           (walk-scope sequence scope)
           (walk-scope-stmts
            body (scope-add-values scope (list var)))))
        ((while)
         (walk-scope (cadr stmt) scope)
         (walk-scope-stmts (caddr stmt) scope))
        ((loop)
         (walk-scope-stmts (cadr stmt) scope))
        ((block)
         (let* ((inner (walk-scope-decls (cadr stmt) scope)))
           (walk-scope-stmts (caddr stmt) inner)))
        ((accept-stmt)
         (let* ((params (if (>= (length stmt) 4) (list-ref stmt 3) '()))
                (body (if (>= (length stmt) 5) (list-ref stmt 4) '()))
                (accept-name (if (and (>= (length stmt) 2)
                                      (symbol? (cadr stmt)))
                                 (list (cadr stmt))
                                 '()))
                (inner (scope-add-value-types
                        (scope-add-values
                         (scope-add-values scope
                                           (append accept-name
                                                   (parameter-list-names params)))
                         accept-name)
                        (parameter-value-types params))))
           (walk-param-decls params scope)
           (walk-scope-stmts body inner)))
        ((exception-handlers)
         (for-each
          (lambda (handler)
            (let* ((param (if (and (>= (length handler) 3)
                                   (symbol? (caddr handler)))
                              (list (caddr handler))
                              '()))
                   (inner (scope-add-values scope param)))
              (walk-scope-stmts (cadr handler) inner)))
          (cadr stmt)))
        ((raise-stmt)
         (when (cadr stmt) (walk-scope (cadr stmt) scope))
         (when (caddr stmt) (walk-scope (caddr stmt) scope)))
        ((return)
         (if (not (eq? (cadr stmt) 'no-value))
             (walk-scope (cadr stmt) scope)))
        ((extended-return)
         (let* ((name (cadr stmt))
                (type (caddr stmt))
                (init (cadddr stmt))
                (body (car (cddddr stmt))))
           (walk-scope type scope)
           (let ((inner (scope-add-value-types
                         (scope-add-values scope (list name))
                         (list (cons name type)))))
             (when init (walk-scope init inner))
             (walk-scope-stmts body inner))))
        ((delay-stmt) (walk-scope (cadr stmt) scope))
        ((abort-stmt)
         (for-each (lambda (e) (walk-scope e scope)) (cadr stmt)))
        ((select-stmt)
         (for-each
          (lambda (alt)
            (cond
              ((and (pair? alt) (eq? (car alt) 'accept-stmt))
               (walk-scope-stmt alt scope)
               (when (>= (length alt) 6)
                 (walk-scope-stmts (list-ref alt 5) scope)))
              ((and (pair? alt) (eq? (car alt) 'else-alt))
               (walk-scope-stmts (cadr alt) scope))
              ((and (pair? alt) (eq? (car alt) 'delay-alt))
               (walk-scope (cadr alt) scope)
               (when (>= (length alt) 3)
                 (walk-scope-stmts (caddr alt) scope)))))
          (cadr stmt)))
        ((call-stmt) (walk-scope stmt scope))
        ((null-stmt) #t)
        (else (walk-scope stmt scope)))))

(define (scope-unit-contexts unit)
  (case (car unit)
    ((program subprogram-unit) (if (>= (length unit) 2) (cadr unit) '()))
    ((package-spec)
     (if (>= (length unit) 4) (cadddr unit) '()))
    ((package-body)
     (if (>= (length unit) 5) (list-ref unit 4) '()))
    ((package-instantiation)
     (if (>= (length unit) 5) (list-ref unit 4) '()))
    ((package-rename)
     (if (>= (length unit) 4) (cadddr unit) '()))
    (else '())))

(define (top-unit-name unit)
  (case (car unit)
    ((program subprogram-unit)
     (let ((decl (caddr unit)))
       (if (and (pair? decl) (>= (length decl) 2)
                (symbol? (cadr decl)))
           (cadr decl)
           #f)))
    ((package-spec package-body package-instantiation package-rename)
     (if (and (>= (length unit) 2) (symbol? (cadr unit)))
         (cadr unit)
         #f))
    (else #f)))

(define (top-unit-decl-exports unit)
  (case (car unit)
    ((program subprogram-unit)
     (let* ((decl (caddr unit))
            (decls (if (and (pair? decl) (>= (length decl) 6))
                       (list-ref decl 5)
                       '())))
       (collect-decl-list-names decls)))
    ((package-spec package-body)
     (if (and (>= (length unit) 3) (list? (caddr unit)))
         (collect-decl-list-names (caddr unit))
         (cons '() '())))
    (else (cons '() '()))))

(define (collect-generic-subprogram-formals units)
  (let ((acc '()))
    (define (walk tree)
      (when (pair? tree)
        (when (and (symbol? (car tree))
                   (eq? (car tree) 'generic-declaration)
                   (>= (length tree) 3))
          (let* ((formals (cadr tree))
                 (inner (caddr tree)))
            (when (and (pair? inner)
                       (memq (car inner)
                             '(subprogram subprogram-forward subprogram-rename
                               package-spec))
                       (symbol? (cadr inner)))
              (let ((entry (assq (cadr inner) acc)))
                (if entry
                    (set-cdr! entry formals)
                    (set! acc (cons (cons (cadr inner) formals) acc)))))))
        (for-each walk tree)))
    (for-each walk units)
    acc))

(define (collect-unit-metadata units)
  (for-each
   (lambda (unit)
     (if (not (eq? (car unit) 'separate-unit))
         (let ((name (top-unit-name unit)))
           (if name
               (begin
                 (set! *unit-contexts*
                       (cons (cons name (scope-unit-contexts unit))
                             *unit-contexts*))
                 (set! *unit-decl-exports*
                       (cons (cons name (top-unit-decl-exports unit))
                             *unit-decl-exports*)))))))
   units))

(define (walk-scope-unit unit root)
  (let* ((contexts (scope-unit-contexts unit))
         (scope (scope-apply-contexts root contexts)))
    (case (car unit)
      ((program subprogram-unit)
       (let* ((decl (caddr unit))
              (scope (scope-add-values
                      scope (decl-direct-value-names decl)))
              (generic-entry
               (and (pair? decl)
                    (symbol? (cadr decl))
                    (assq (cadr decl) *generic-body-formals*)))
              (scope (if generic-entry
                         (scope-add-exports
                          scope
                          (collect-decl-list-names (cdr generic-entry)))
                         scope))
              (scope (if generic-entry
                         (scope-add-generic-formal-packages
                          scope (cdr generic-entry))
                         scope))
              (scope (if generic-entry
                         (scope-apply-decl-uses scope
                                                (cdr generic-entry))
                         scope)))
         (walk-scope-decl decl scope)))
      ((package-spec)
       (let* ((decls (caddr unit))
              (name (cadr unit))
              (scope (if (symbol? name)
                         (scope-add-values scope (list name))
                         scope))
              (scope (scope-add-ancestor-packages scope name))
              (scope (scope-add-decl-packages
                      scope (list (list 'package-spec name decls '())))))
         (walk-scope-decls decls scope)))
      ((package-instantiation)
       (let* ((name (cadr unit))
              (target (caddr unit))
              (actuals (cadddr unit))
              (exports (or (scope-lookup-package scope target)
                           (find-package-exports-by-name target)
                           (cons '() '())))
              (scope (if (symbol? name)
                         (scope-add-package scope name exports)
                         scope))
              (scope (if (symbol? name)
                         (scope-add-values scope (list name))
                         scope)))
         (walk-scope-mode actuals scope #t)))
      ((package-rename)
       (let* ((name (cadr unit))
              (target (caddr unit))
              (exports (or (scope-lookup-package scope target)
                           (find-package-exports-by-name target)
                           (cons '() '())))
              (scope (if (symbol? name)
                         (scope-add-package scope name exports)
                         scope)))
         (if (symbol? name)
             (scope-add-values scope (list name))
             scope)))
      ((package-body)
       (let* ((name (cadr unit))
              (decls (caddr unit))
              (stmts (cadddr unit))
              (contexts (if (>= (length unit) 5)
                            (list-ref unit 4) '()))
              (generic-entry (and (symbol? name)
                                  (assq name *generic-body-formals*)))
              (scope (if generic-entry
                         (scope-add-exports
                          scope
                          (collect-decl-list-names (cdr generic-entry)))
                         scope))
              (scope (if generic-entry
                         (scope-add-generic-formal-packages
                          scope (cdr generic-entry))
                         scope))
              (scope (if generic-entry
                         (scope-apply-decl-uses scope
                                                (cdr generic-entry))
                         scope))
              (scope (scope-package-body-contexts scope name contexts))
              (scope (if (symbol? name)
                         (scope-add-values scope (list name))
                         scope))
              (spec (scope-package-body-exports-transitive scope name))
              (scope (if spec
                         (scope-add-exports scope spec)
                         scope))
              (spec-uses (and (symbol? name)
                              (assq name *package-spec-uses*)))
              (scope (if spec-uses
                         (let loop ((us (cdr spec-uses)))
                           (if (null? us)
                               scope
                               (begin
                                 (set! scope
                                       (scope-import-package scope (car us)))
                                 (loop (cdr us)))))
                         scope))
              (inner (walk-scope-decls decls scope)))
         (walk-scope-stmts stmts inner)))
      ((separate-unit)
       (let* ((parent (cadr unit))
              (ctx-entry (and (symbol? parent)
                              (assq parent *unit-contexts*)))
              (parent-contexts (and ctx-entry (cdr ctx-entry)))
              (scope (scope-apply-contexts root parent-contexts))
              (decl-entry (and (symbol? parent)
                               (assq parent *unit-decl-exports*)))
              (scope (if decl-entry
                         (scope-add-exports scope (cdr decl-entry))
                         scope))
              (scope (if (symbol? parent)
                         (scope-add-values scope (list parent))
                         scope))
              (scope (if (symbol? parent)
                         (scope-import-package scope parent)
                         scope)))
         (walk-scope-unit (caddr unit) scope)))
      (else #t))))

(define (run-scope-pass! units)
  (set-known-object-names! (collect-unit-object-names units))
  (set! *known-package-names* (collect-unit-package-names units))
  (set-access-type-names! (collect-unit-access-type-names units))
  (set! *package-exports*
        (let loop ((ts units) (acc '()))
          (if (null? ts)
              acc
              (loop (cdr ts)
                    (collect-package-exports (car ts) acc)))))
  ;; Add exports for top-level package instantiations/renames using their
  ;; target generic/package exports.
  (for-each
   (lambda (unit)
     (case (car unit)
       ((package-instantiation package-rename)
        (let* ((name (cadr unit))
               (target (caddr unit))
               (exports (find-package-exports-by-name target)))
          (when (and (symbol? name) exports
                     (not (assq name *package-exports*)))
            (set! *package-exports*
                  (cons (cons name exports) *package-exports*)))))
       (else #t)))
   units)
  (set! *package-body-exports*
        (let loop ((ts units) (acc '()))
          (if (null? ts)
              acc
              (loop (cdr ts)
                    (collect-package-body-exports (car ts) acc)))))
  (set! *package-spec-uses*
        (let loop ((ts units) (acc '()))
          (if (null? ts)
              acc
              (loop (cdr ts)
                    (collect-package-spec-uses (car ts) acc)))))
  (set! *package-spec-contexts*
        (let loop ((ts units) (acc '()))
          (if (null? ts)
              acc
              (loop (cdr ts)
                    (collect-package-spec-contexts (car ts) acc)))))
  (set! *package-derived-parents*
        (let loop ((ts units) (acc '()))
          (if (null? ts)
              acc
              (loop (cdr ts)
                    (collect-package-derived-parents (car ts) acc)))))
  (set! *unit-contexts* '())
  (set! *unit-decl-exports* '())
  (set! *generic-body-formals*
        (collect-generic-subprogram-formals units))
  (collect-unit-metadata units)
  (set! *protected-exports*
        (let loop ((ts units) (acc '()))
          (if (null? ts)
              acc
              (loop (cdr ts)
                    (collect-protected-exports (car ts) acc)))))
  (let ((root (make-scope *predefined-value-names*
                          *predefined-type-names*)))
    (for-each (lambda (unit) (walk-scope-unit unit root)) units)
    #t))

))
