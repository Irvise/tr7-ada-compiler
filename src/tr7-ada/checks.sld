;;; Static legality checks over the parsed compilation-unit AST.
(define-library (tr7-ada checks)
  (export static-check-units)
  (import (scheme base)
          (scheme char)
          (tr7-ada util)
          (tr7-ada values))
  (begin

(define (check-error message)
  (ada-error message #f #f))

(define (duplicate-error name)
  (check-error
   (string-append "duplicate declaration of '"
                  (symbol->string name) "'")))

(define (add-declared-name table name)
  (if (assq name table)
      (duplicate-error name)
      (cons (cons name #t) table)))

(define (constant-entry-name entry)
  (if (pair? entry) (car entry) entry))

(define (remove-names names constants)
  (let loop ((cs constants) (acc '()))
    (cond ((null? cs) (reverse acc))
          ((memq (constant-entry-name (car cs)) names)
           (loop (cdr cs) acc))
          (else (loop (cdr cs) (cons (car cs) acc))))))

(define (declared-names decl)
  (case (car decl)
    ((object-decl exception-decl generic-object-decl)
     (cadr decl))
    ((type-decl subtype-decl package-spec package-rename
      package-instantiation task-decl task-type-decl
      protected-decl protected-type-decl protected-type-stub
      protected-stub generic-subprogram-decl generic-package-decl)
     (list (cadr decl)))
    (else '())))

(define (constant-object? decl)
  (or (and (eq? (car decl) 'object-decl)
           (>= (length decl) 3)
           (caddr decl))
      (and (eq? (car decl) 'generic-object-decl)
           (>= (length decl) 3)
           (eq? (caddr decl) 'in))))

(define *known-object-names* '())
(define *access-in-parameters* '())
(define *access-type-names* '())

(define (type-spec-access? spec)
  (and (pair? spec)
       (case (car spec)
         ((access-spec not-null-spec) #t)
         ((type-ref)
          (and (symbol? (cadr spec))
               (memq (cadr spec) *access-type-names*)))
         (else #f))))

(define (constant-decl-access? decl)
  (and (eq? (car decl) 'object-decl)
       (>= (length decl) 4)
       (caddr decl)
       (type-spec-access? (cadddr decl))))


(define (parameter-list-names params)
  (let loop ((ps params) (acc '()))
    (cond ((null? ps) acc)
          ((and (pair? (car ps)) (symbol? (caar ps)))
           (loop (cdr ps) (cons (caar ps) acc)))
          (else (loop (cdr ps) acc)))))

(define (collect-object-names tree acc)
  (cond
    ((not (pair? tree)) acc)
    ((symbol? (car tree))
     (let* ((tag (car tree))
            (acc
             (case tag
               ((object-decl generic-object-decl)
                (append (cadr tree) acc))
               ((subprogram subprogram-forward subprogram-rename
                 entry-decl accept-stmt protected-entry-body
                 generic-subprogram-decl)
                (if (>= (length tree) 4)
                    (append (parameter-list-names (list-ref tree 3)) acc)
                    acc))
               ((for for-of)
                (cons (cadr tree) acc))
               ((task-decl protected-decl)
                (cons (cadr tree) acc))
               (else acc))))
       (collect-object-names (cdr tree) acc)))
    (else
     (collect-object-names (car tree)
                           (collect-object-names (cdr tree) acc)))))

(define (collect-unit-object-names units)
  (let loop ((ts units) (acc '(true false)))
    (if (null? ts)
        acc
        (loop (cdr ts) (collect-object-names (car ts) acc)))))

(define *known-package-names* '())
(define *predefined-package-names*
  '(ada system standard interfaces ascii
    calendar real_time synchronous_task_control dynamic_priorities tags exceptions assertions finalization text_io integer_text_io
    directories hierarchical_file_names wide_text_io
    containers vectors indefinite_vectors doubly_linked_lists indefinite_doubly_linked_lists bounded_doubly_linked_lists indefinite_holders indefinite_multiway_trees multiway_trees bounded_multiway_trees ordered_maps hashed_maps bounded_ordered_maps bounded_hashed_maps bounded_vectors bounded_ordered_sets hashed_sets bounded_hashed_sets ordered_sets synchronized_queue_interfaces unbounded_synchronized_queues bounded_synchronized_queues unbounded_priority_queues bounded_priority_queues generic_keys
    command_line environment_variables complex_io
    float_text_io editing strings maps fixed unbounded latin_1 handling
    characters conversions numerics float_random discrete_random
    elementary_functions complex_types complex_elementary_functions
    wide_maps wide_fixed wide_unbounded wide_wide_maps wide_wide_fixed
    wide_characters wide_wide_characters))

(define (collect-package-names tree acc)
  (cond
    ((not (pair? tree)) acc)
    ((symbol? (car tree))
     (let* ((tag (car tree))
            (acc
             (case tag
               ((package-spec package-body package-rename package-instantiation)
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

(define (package-parent-name name)
  (let* ((text (symbol->string name))
         (last (let loop ((i (- (string-length text) 1)))
                 (and (>= i 0)
                      (if (char=? (string-ref text i) #\.) i
                          (loop (- i 1)))))))
    (and last (> last 0)
         (string->symbol
          (substring text 0 last)))))

(define (package-first-name name)
  (let* ((text (symbol->string name))
         (dot (let loop ((i 0))
                (cond ((>= i (string-length text)) #f)
                      ((char=? (string-ref text i) #\.) i)
                      (else (loop (+ i 1)))))))
    (string->symbol (if dot (substring text 0 dot) text))))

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

(define (static-check-contexts contexts)
  (for-each
   (lambda (clause)
     (case (car clause)
       ((use-clause) (static-check-use (cadr clause)))
       ((use-type-clause use-all-type-clause)
        (static-check-use-type (cadr clause)))
       (else #t)))
   contexts))

(define (static-check-unit unit)
  (case (car unit)
    ((program)
     (static-check-contexts (cadr unit))
     (static-check-decl (caddr unit) '()))
    ((subprogram-unit)
     (static-check-contexts (cadr unit))
     (static-check-decl (caddr unit) '()))
    ((package-spec)
     (static-check-contexts (cadddr unit))
     (static-check-decl-list (caddr unit) '()))
    ((package-body)
     (when (>= (length unit) 5)
       (static-check-contexts (list-ref unit 4)))
     (let ((constants (static-check-decl-list (caddr unit) '())))
       (static-check-statements (cadddr unit) '() constants '() #f)))
    ((separate-unit) (static-check-unit (caddr unit)))
    (else #t)))

(define *known-type-names* '())
(define *predefined-type-names*
  '(integer natural positive short_integer long_integer long_long_integer
    float short_float long_float long_long_float duration boolean character
    wide_character wide_wide_character string wide_string wide_wide_string
    address file_type file_mode count count_type hash_type positive_count field number_base time time_span seconds_count vector cursor
    suspension_object priority interrupt_priority name_case_kind list empty_list map empty_map set empty_set reference_type constant_reference_type tag exception_occurrence unbounded_string bounded_string character_set
    character_sequence character_mapping direction trim_end generator state
    uniformly_distributed complex imaginary result_subtype picture
    decimal_output state_type storage_offset stream_access wide_bounded_string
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

(define (collect-type-names tree acc)
  (cond
    ((not (pair? tree)) acc)
    ((symbol? (car tree))
     (let* ((tag (car tree))
            (acc
             (case tag
               ((type-decl subtype-decl incomplete-type-decl
                 task-type-decl task-type-stub protected-type-decl
                 protected-type-stub)
                (cons (cadr tree) acc))
               (else acc))))
       (collect-type-names (cdr tree) acc)))
    (else
     (collect-type-names (car tree)
                         (collect-type-names (cdr tree) acc)))))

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

(define (collect-unit-type-names units)
  (let loop ((ts units) (acc '()))
    (if (null? ts)
        acc
        (loop (cdr ts) (collect-type-names (car ts) acc)))))

(define (dotted-symbol? sym)
  (and (symbol? sym)
       (let ((text (symbol->string sym)))
         (let loop ((i 0))
           (and (< i (string-length text))
                (or (char=? (string-ref text i) #\.)
                    (loop (+ i 1))))))))

(define (type-visible? name)
  (or (memq name *known-type-names*)
      (memq name *predefined-type-names*)))

(define (list-head items count)
  (let loop ((xs items) (n count) (acc '()))
    (if (or (= n 0) (null? xs))
        (reverse acc)
        (loop (cdr xs) (- n 1) (cons (car xs) acc)))))

(define (check-type-references tree)
  (cond
    ((not (pair? tree)) #t)
    ((and (symbol? (car tree))
          (memq (car tree) '(package-instantiation subprogram-instantiation)))
     (for-each check-type-references
               (list-head tree (if (eq? (car tree) 'package-instantiation)
                                   3 4))))
    ((and (symbol? (car tree))
          (eq? (car tree) 'type-ref))
     (let ((name (cadr tree)))
       (when (and (symbol? name)
                  (not (dotted-symbol? name))
                  (not (type-visible? name)))
         (check-error
          (string-append "undeclared type '"
                         (symbol->string name) "'"))))
     (for-each check-type-references (cdr tree)))
    ((and (symbol? (car tree))
          (memq (car tree) '(class-wide-ref base-type-ref)))
     (let ((name (cadr tree)))
       (when (and (symbol? name)
                  (not (dotted-symbol? name))
                  (not (type-visible? name)))
         (check-error
          (string-append "undeclared type '"
                         (symbol->string name) "'"))))
     (for-each check-type-references (cdr tree)))
    (else
     (for-each check-type-references tree))))

(define *known-value-names* '())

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
    tasking_error text_io time time_of to_basic to_bounded_string to_bounded_wide_string to_character
    to_domain to_iso_646 to_lower to_mapping to_picture to_range to_ranges to_sequence
    to_set to_string to_unbounded_string to_upper to_wide_character to_wide_string to_wide_wide_character to_wide_wide_string
    translate translation_error trim trim_end true unbounded unbounded_slice unbounded_string
    uniform uniformly_distributed upper_case_map use_error utf_16 utf_16_string utf_16_wide_string utf_16be
    utf_16be_string utf_16le utf_16le_string utf_8 utf_8_string utf_string valid value
    wide_character wide_character_mapping wide_character_mapping_function wide_character_sequence wide_character_set wide_fixed wide_maps wide_space
    wide_string wide_wide_character wide_wide_character_mapping wide_wide_character_mapping_function wide_wide_character_sequence wide_wide_character_set wide_wide_fixed wide_wide_maps
    wide_wide_space wide_wide_string xor year))

(define (collect-value-names tree acc)
  (cond
    ((not (pair? tree)) acc)
    ((symbol? (car tree))
     (let* ((tag (car tree))
            (acc
             (case tag
               ((object-decl generic-object-decl exception-decl)
                (append (cadr tree) acc))
               ((type-decl subtype-decl incomplete-type-decl
                 task-type-decl task-type-stub protected-type-decl
                 protected-type-stub package-spec package-body
                 package-rename package-instantiation
                 subprogram subprogram-forward subprogram-rename
                 subprogram-instantiation separate-subprogram-stub
                 entry-decl task-decl task-body-decl
                 protected-decl protected-body-decl
                 protected-entry-body generic-subprogram-decl)
                (let* ((acc (if (>= (length tree) 2)
                                (cons (cadr tree) acc)
                                acc))
                       (has-params?
                        (memq tag '(subprogram subprogram-forward
                                    subprogram-rename entry-decl
                                    protected-entry-body
                                    generic-subprogram-decl)))
                       (acc (if (and has-params? (>= (length tree) 4))
                                (append (parameter-list-names
                                         (list-ref tree 3))
                                        acc)
                                acc))
                       (acc (if (and (memq tag '(protected-type-decl
                                                 protected-decl))
                                     (>= (length tree) 3)
                                     (list? (list-ref tree 2)))
                                (let loop ((ds (list-ref tree 2)) (a acc))
                                  (cond ((null? ds) a)
                                        ((and (pair? (car ds))
                                              (symbol? (caar ds)))
                                         (loop (cdr ds)
                                               (cons (caar ds) a)))
                                        (else (loop (cdr ds) a))))
                                acc))
                       (acc (if (memq tag '(task-type-decl task-decl))
                                (let ((ds (if (eq? tag 'task-type-decl)
                                              (and (>= (length tree) 5)
                                                   (list-ref tree 4))
                                              (and (>= (length tree) 4)
                                                   (list-ref tree 3)))))
                                  (let loop ((ds (if (list? ds) ds '()))
                                             (a acc))
                                    (cond ((null? ds) a)
                                          ((and (pair? (car ds))
                                                (symbol? (caar ds)))
                                           (loop (cdr ds)
                                                 (cons (caar ds) a)))
                                          (else (loop (cdr ds) a)))))
                                acc)))
                  acc))
               ((accept-stmt)
                (let* ((acc (if (>= (length tree) 2)
                                (cons (cadr tree) acc)
                                acc))
                       (acc (if (>= (length tree) 4)
                                (append (parameter-list-names
                                         (list-ref tree 3))
                                        acc)
                                acc)))
                  acc))
               ((extended-return)
                (if (>= (length tree) 2) (cons (cadr tree) acc) acc))
               ((for for-of)
                (if (>= (length tree) 2) (cons (cadr tree) acc) acc))
               ((enum-def)
                (let* ((lits (cadr tree))
                       (ls (if (list? lits) lits (list lits))))
                  (let loop ((xs ls) (a acc))
                    (cond ((null? xs) a)
                          ((symbol? (car xs))
                           (loop (cdr xs) (cons (car xs) a)))
                          (else (loop (cdr xs) a))))))
               ((record-def)
                (let ((fields (cadr tree))
                      (discs (caddr tree)))
                  (let loop ((fs (append fields discs)) (a acc))
                    (cond ((null? fs) a)
                          ((and (pair? (car fs))
                                (symbol? (caar fs)))
                           (loop (cdr fs) (cons (caar fs) a)))
                          (else (loop (cdr fs) a))))))
               ((exception-handlers)
                (let loop ((hs (cadr tree)) (a acc))
                  (cond ((null? hs) a)
                        ((and (pair? (car hs))
                              (>= (length (car hs)) 3)
                              (symbol? (caddr (car hs))))
                         (loop (cdr hs) (cons (caddr (car hs)) a)))
                        (else (loop (cdr hs) a)))))
               (else acc))))
       (collect-value-names (cdr tree) acc)))
    (else
     (collect-value-names (car tree)
                          (collect-value-names (cdr tree) acc)))))

(define (collect-unit-value-names units)
  (let loop ((ts units) (acc '()))
    (if (null? ts)
        acc
        (loop (cdr ts) (collect-value-names (car ts) acc)))))

(define (check-value-references tree)
  (cond
    ((not (pair? tree)) #t)
    ((and (symbol? (car tree))
          (eq? (car tree) 'name)
          (= (length tree) 2)
          (symbol? (cadr tree)))
     (let ((name (cadr tree)))
       (when (and (symbol? name)
                  (not (dotted-symbol? name))
                  (not (memq name *known-value-names*)))
         (check-error
          (string-append "undeclared name '"
                         (symbol->string name) "'")))))
    (else
     (for-each check-value-references tree))))

;; ---------------------------------------------------------------------------
;;; Strict lexical and package-use scope resolution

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

(define (scope-lookup-package-local scope name)
  (let loop ((frames scope))
    (and (pair? frames)
         (let ((entry (and (symbol? name)
                           (assq name (caddr (car frames))))))
           (if entry
               (cadr entry)
               (loop (cdr frames)))))))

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

(define (unwrap-limited-def def)
  (if (and (pair? def) (eq? (car def) 'limited-def))
      (cadr def)
      def))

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

(define (dotted-symbol-suffix name)
  (if (and (symbol? name) (dotted-symbol? name))
      (let* ((text (symbol->string name))
             (len (string-length text)))
        (let loop ((i (- len 1)))
          (cond
            ((< i 0) #f)
            ((char=? (string-ref text i) #\.)
             (string->symbol (substring text (+ i 1) len)))
            (else (loop (- i 1))))))
      #f))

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
             '(type-ref subtype-ref range-type constrained-array
               array-spec scalar-ref class-wide-ref base-type-ref access-def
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
                        scope (collect-decl-list-names formals))))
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
    (else '())))

(define (top-unit-name unit)
  (case (car unit)
    ((program subprogram-unit)
     (let ((decl (caddr unit)))
       (if (and (pair? decl) (>= (length decl) 2)
                (symbol? (cadr decl)))
           (cadr decl)
           #f)))
    ((package-spec package-body)
     (if (and (>= (length unit) 2) (symbol? (cadr unit)))
         (cadr unit)
         #f))
    (else #f)))

(define (top-unit-contexts unit)
  (case (car unit)
    ((program subprogram-unit)
     (if (>= (length unit) 2) (cadr unit) '()))
    ((package-spec)
     (if (>= (length unit) 4) (cadddr unit) '()))
    ((package-body)
     (if (>= (length unit) 5) (list-ref unit 4) '()))
    (else '())))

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
  (let loop ((us units) (acc '()))
    (if (null? us)
        acc
        (let* ((unit (car us))
               (decl (and (>= (length unit) 3) (caddr unit)))
               (inner (and (pair? decl)
                           (eq? (car decl) 'generic-declaration)
                           (>= (length decl) 3)
                           (caddr decl))))
          (if (and (pair? inner)
                   (memq (car inner)
                         '(subprogram subprogram-forward subprogram-rename))
                   (symbol? (cadr inner)))
              (loop (cdr us)
                    (cons (cons (cadr inner) (cadr decl)) acc))
              (loop (cdr us) acc))))))

(define (collect-unit-metadata units)
  (for-each
   (lambda (unit)
     (if (not (eq? (car unit) 'separate-unit))
         (let ((name (top-unit-name unit)))
           (if name
               (begin
                 (set! *unit-contexts*
                       (cons (cons name (top-unit-contexts unit))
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
      ((package-body)
       (let* ((name (cadr unit))
              (decls (caddr unit))
              (stmts (cadddr unit))
              (contexts (if (>= (length unit) 5)
                            (list-ref unit 4) '()))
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

(define (static-check-units units)
  (set! *known-object-names* (collect-unit-object-names units))
  (set! *known-package-names* (collect-unit-package-names units))
  (set! *known-type-names* (collect-unit-type-names units))
  (set! *access-type-names* (collect-unit-access-type-names units))
  (set! *known-value-names*
        (append (collect-unit-value-names units)
                *predefined-value-names*
                *predefined-type-names*))
  (set! *package-exports*
        (let loop ((ts units) (acc '()))
          (if (null? ts)
              acc
              (loop (cdr ts)
                    (collect-package-exports (car ts) acc)))))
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
    (for-each (lambda (unit) (walk-scope-unit unit root)) units))
  (for-each static-check-unit units))

(define (subprogram-profile decl)
  (if (and (pair? decl)
           (memq (car decl) '(subprogram subprogram-forward subprogram-rename))
           (>= (length decl) 5))
      (let ((name (cadr decl))
            (is-function (caddr decl))
            (params (cadddr decl))
            (ret (car (cddddr decl))))
        (list name is-function
              (map (lambda (p)
                     (if (and (pair? p) (>= (length p) 3))
                         (list (cadr p) (caddr p))
                         p))
                   params)
              ret))
      #f))

(define (check-subprogram-profile decl profiles)
  (let ((profile (subprogram-profile decl)))
    (if (not profile)
        profiles
        (let ((existing (assoc profile profiles)))
          (cond
            ((not existing)
             (cons (cons profile
                         (if (eq? (car decl) 'subprogram-forward)
                             'forward
                             'declaration))
                   profiles))
            ((and (eq? (cdr existing) 'forward)
                  (eq? (car decl) 'subprogram))
             (map (lambda (entry)
                    (if (equal? (car entry) profile)
                        (cons (car entry) 'body)
                        entry))
                  profiles))
            (else
             (check-error
              (string-append "duplicate subprogram profile for '"
                             (symbol->string (car profile)) "'"))
             profiles))))))

(define (static-check-decl-list decls outer-constants)
  (let ((table
         (let loop ((ds decls) (table '()))
           (if (null? ds)
               table
               (loop (cdr ds)
                     (let name-loop ((names (declared-names (car ds)))
                                     (t table))
                       (if (null? names)
                           t
                           (name-loop (cdr names)
                                      (add-declared-name t (car names))))))))))
    (let loop ((ds decls) (constants outer-constants) (profiles '()))
      (if (null? ds)
          constants
          (let* ((decl (car ds))
                 (names (declared-names decl))
                 (next (remove-names names constants))
                 (next (if (constant-object? decl)
                           (append
                            (map (lambda (n)
                                   (cons n (constant-decl-access? decl)))
                                 names)
                            next)
                           next))
                 (profiles (check-subprogram-profile decl profiles)))
            (static-check-decl decl constants)
            (loop (cdr ds) next profiles))))))

(define (field-names fields)
  (let loop ((fs fields) (acc '()))
    (cond ((null? fs) acc)
          ((and (pair? (car fs)) (symbol? (caar fs)))
           (loop (cdr fs) (cons (caar fs) acc)))
          (else (loop (cdr fs) acc)))))

(define (check-unique-names names what)
  (let loop ((ns names) (seen '()))
    (cond ((null? ns) #t)
          ((memq (car ns) seen)
           (check-error
            (string-append "duplicate " what " '"
                           (symbol->string (car ns)) "'")))
          (else (loop (cdr ns) (cons (car ns) seen))))))

(define (parameter-names params)
  (let loop ((ps params) (acc '()))
    (cond ((null? ps) acc)
          ((and (pair? (car ps)) (symbol? (caar ps)))
           (loop (cdr ps) (cons (caar ps) acc)))
          (else (loop (cdr ps) acc)))))

(define (parameter-in-constants params)
  (let loop ((ps params) (acc '()))
    (cond ((null? ps) acc)
          ((and (pair? (car ps))
                (symbol? (caar ps))
                (eq? (cadr (car ps)) 'in))
           (loop (cdr ps) (cons (cons (caar ps) #f) acc)))
          (else (loop (cdr ps) acc)))))

(define (parameter-access-names params)
  (let loop ((ps params) (acc '()))
    (cond ((null? ps) acc)
          ((and (pair? (car ps))
                (symbol? (caar ps))
                (eq? (cadr (car ps)) 'in)
                (let ((spec (caddr (car ps))))
                  (or (and (pair? spec) (eq? (car spec) 'access-spec))
                      (and (pair? spec)
                           (eq? (car spec) 'type-ref)
                           (symbol? (cadr spec))
                           (memq (cadr spec) *access-type-names*)))))
           (loop (cdr ps) (cons (caar ps) acc)))
          (else (loop (cdr ps) acc)))))

(define (check-parameters params)
  (check-unique-names (parameter-names params) "parameter"))

(define (static-choice-literal-key expr)
  (cond
    ((and (pair? expr) (eq? (car expr) 'int)
          (integer? (cadr expr)))
     (cons 'int (cadr expr)))
    ((and (pair? expr) (eq? (car expr) 'char)
          (char? (cadr expr)))
     (cons 'char (char->integer (cadr expr))))
    ((and (pair? expr) (eq? (car expr) 'operator-call)
          (eq? (cadr expr) '-)
          (pair? (caddr expr))
          (null? (cdr (caddr expr))))
     (let ((key (static-choice-literal-key (car (caddr expr)))))
       (and key (eq? (car key) 'int)
            (cons 'int (- (cdr key))))))
    ((and (pair? expr) (eq? (car expr) 'name)
          (memq (cadr expr) '(true false)))
     (cons 'bool (if (eq? (cadr expr) 'true) 1 0)))
    (else #f)))

(define (case-choice-span choice)
  (cond
    ((and (pair? choice) (eq? (car choice) 'choice))
     (let ((key (static-choice-literal-key (cadr choice))))
       (and key (list (car key) (cdr key) (cdr key)))))
    ((and (pair? choice) (eq? (car choice) 'range-choice))
     (let ((low (static-choice-literal-key (cadr choice)))
           (high (static-choice-literal-key (caddr choice))))
       (and low high
            (eq? (car low) (car high))
            (list (car low) (cdr low) (cdr high)))))
    (else #f)))

(define (case-spans-overlap? a b)
  (and (eq? (car a) (car b))
       (<= (cadr a) (caddr b))
       (<= (cadr b) (caddr a))))

(define (check-case-alternatives alts)
  (let ((seen '()) (spans '()))
    (let loop ((as alts) (saw-others #f))
      (cond
        ((null? as) #t)
        (else
         (let* ((choices (car (car as)))
                (other? (any (lambda (choice)
                               (and (pair? choice)
                                    (eq? (car choice) 'others-choice)))
                             choices)))
           (for-each
            (lambda (choice)
              (unless (and (pair? choice)
                           (eq? (car choice) 'others-choice))
                (unless (and (eq? (car choice) 'choice)
                             (pair? (cadr choice))
                             (eq? (car (cadr choice)) 'name)
                             (not (memq (cadr (cadr choice)) '(true false))))
                  (when (member choice seen)
                    (check-error "duplicate case choice"))
                  (set! seen (cons choice seen)))
                (let ((span (case-choice-span choice)))
                  (when span
                    (when (any (lambda (old)
                                 (case-spans-overlap? span old))
                               spans)
                      (check-error "overlapping case choices"))
                    (set! spans (cons span spans))))))
            choices)
           (when (and saw-others #t)
             (check-error "case statement has multiple others alternatives"))
           (when (and other? (> (length choices) 1))
             (check-error "others must be the only choice in a case alternative"))
           (when (and other? (pair? (cdr as)))
             (check-error "others must be the last case alternative"))
           (loop (cdr as) (and other? #t))))))))

(define (check-exception-handlers handlers)
  (let ((seen '()))
    (let loop ((hs handlers))
      (cond
        ((null? hs) #t)
        (else
         (let* ((handler (car hs))
                (choices (car handler))
                (other? (memq 'others choices)))
           (when (and other? (> (length choices) 1))
             (check-error "others must be the only exception choice"))
           (when (and other? (pair? (cdr hs)))
             (check-error "others must be the last exception handler"))
           (for-each
            (lambda (choice)
              (unless (eq? choice 'others)
                (when (and (symbol? choice) (memq choice seen))
                  (check-error
                   (string-append "duplicate exception choice '"
                                  (symbol->string choice) "'")))
                (when (symbol? choice)
                  (set! seen (cons choice seen)))))
            choices)
           (loop (cdr hs))))))))

(define (static-check-type-def def)
  (set! def (unwrap-limited-def def))
  (case (car def)
    ((enum-def)
     (let ((literals (cadr def)))
       (let loop ((ls literals) (seen '()))
         (cond ((null? ls) #t)
               ((member (car ls) seen)
                (check-error
                 (string-append "duplicate enumeration literal '"
                                (display-to-string (car ls)) "'")))
               (else (loop (cdr ls) (cons (car ls) seen)))))))
    ((record-def)
     (let* ((fields (cadr def))
            (discriminants (caddr def))
            (names (append (field-names fields)
                           (field-names discriminants))))
       (check-unique-names names "record component")))
    ((record-extension-def)
     (let* ((fields (caddr def))
            (names (field-names fields)))
       (check-unique-names names "record component")))
    (else #t)))

(define (static-check-decl decl outer-constants)
  (case (car decl)
    ((type-decl)
     (static-check-type-def (caddr decl)))
    ((subprogram)
     (when (>= (length decl) 7)
       (let* ((params (list-ref decl 3))
              (saved-access *access-in-parameters*))
         (set! *access-in-parameters*
               (append (parameter-access-names params)
                       *access-in-parameters*))
         (guard (e (#t (set! *access-in-parameters* saved-access) (raise e)))
           (let* ((param-names (parameter-names params))
                  (base-constants (remove-names param-names outer-constants))
                  (constants
                   (static-check-decl-list
                    (list-ref decl 5) base-constants)))
             (check-parameters params)
             (static-check-statements
              (list-ref decl 6) '()
              (append (parameter-in-constants params)
                      (remove-names param-names constants))
              '()
              (if (caddr decl) 'function 'procedure)))
           (set! *access-in-parameters* saved-access)))))
    ((subprogram-forward subprogram-rename)
     (when (>= (length decl) 4)
       (check-parameters (list-ref decl 3))))
    ((generic-subprogram-decl)
     (when (>= (length decl) 4)
       (check-parameters (list-ref decl 3))))
    ((use-clause)
     (static-check-use (cadr decl)))
    ((use-type-clause use-all-type-clause)
     (static-check-use-type (cadr decl)))
    ((package-spec)
     (if (>= (length decl) 3)
         (static-check-decl-list (list-ref decl 2) '())))
    ((package-body)
     (when (>= (length decl) 4)
       (let ((constants (static-check-decl-list (list-ref decl 2) '())))
         (static-check-statements (list-ref decl 3) '() constants '() #f))))
    ((private-part)
     (static-check-decl-list (cadr decl) outer-constants))
    ((generic-declaration)
     (when (>= (length decl) 3)
       (static-check-decl-list (cadr decl) '())
       (static-check-decl (caddr decl) outer-constants)))
    ((protected-body-decl)
     (static-check-decl-list (caddr decl) '()))
    ((protected-entry-body)
     (when (>= (length decl) 7)
       (let ((params (list-ref decl 3)))
         (check-parameters params)
         (let* ((base (remove-names (parameter-names params)
                                    outer-constants))
                (constants
                 (static-check-decl-list (list-ref decl 5) base)))
           (static-check-statements
            (list-ref decl 6) '()
            (append (parameter-in-constants params)
                    (remove-names (parameter-names params) constants))
            '() 'procedure)))))
    ((protected-type-decl protected-decl)
     (when (>= (length decl) 5)
       (when (>= (length decl) 3)
         (check-unique-names (field-names (list-ref decl 2))
                             "discriminant"))
       (static-check-decl-list (list-ref decl 4) '())))
    ((task-body-decl)
     (when (>= (length decl) 4)
       (let ((constants (static-check-decl-list (list-ref decl 2) '())))
         (static-check-statements (list-ref decl 3) '() constants '() #f))))
    ((entry-decl)
     (when (>= (length decl) 4)
       (check-parameters (list-ref decl 3))))
    (else #t)))

(define (statement-label stmt)
  (and (pair? stmt) (eq? (car stmt) 'labeled)
       (cadr stmt)))

(define (direct-statement-labels stmts)
  (let loop ((ss stmts) (labels '()))
    (cond ((null? ss) labels)
          ((statement-label (car ss))
           (loop (cdr ss) (cons (statement-label (car ss)) labels)))
          (else (loop (cdr ss) labels)))))

(define (static-check-statements stmts outer-labels constants
                                 loops return-context)
  (let ((direct (direct-statement-labels stmts)))
    (check-unique-names direct "label")
    (let ((labels (append direct outer-labels)))
      (for-each (lambda (stmt)
                  (static-check-statement stmt labels constants
                                          loops return-context))
                stmts))))

(define (static-check-loop stmt labels constants loops return-context)
  (case (car stmt)
    ((for)
     (when (>= (length stmt) 5)
       (let* ((var (cadr stmt))
              (body-constants
               (cons (cons var #f) (remove-names (list var) constants))))
         (static-check-statements (list-ref stmt 4) labels body-constants
                                  loops return-context))))
    ((for-of)
     (when (>= (length stmt) 5)
       (let* ((var (cadr stmt))
              (body-constants (remove-names (list var) constants)))
         (static-check-statements (list-ref stmt 4) labels body-constants
                                  loops return-context))))
    ((while)
     (static-check-statements (caddr stmt) labels constants
                              loops return-context))
    ((loop)
     (static-check-statements (cadr stmt) labels constants
                              loops return-context))
    (else #t)))

(define (immutable-assignment-target target constants)
  (define (check expr component?)
    (cond
      ((and (pair? expr) (eq? (car expr) 'name))
       (let* ((name (cadr expr))
              (entry (assq name constants)))
         (and entry
              (if (not component?)
                  name
                  (and (not (cdr entry))
                       (not (memq name *access-in-parameters*))
                       name)))))
      ((and (pair? expr)
            (eq? (car expr) 'select)
            (eq? (caddr expr) 'all))
       #f)
      ((and (pair? expr)
            (memq (car expr) '(select apply)))
       (check (cadr expr) #t))
      (else #f)))
  (check target #f))

(define (static-check-statement stmt labels constants loops return-context)
  (case (car stmt)
    ((assign)
     (let ((name (immutable-assignment-target (cadr stmt) constants)))
       (when name
         (check-error
          (string-append "assignment to constant '"
                         (symbol->string name) "'")))
       (let ((target (cadr stmt)))
         (when (and (pair? target) (eq? (car target) 'name)
                    (not (memq (cadr target) *known-object-names*)))
           (check-error
            (string-append "undeclared assignment target '"
                           (symbol->string (cadr target)) "'"))))
       (static-check-statement (cadr stmt) labels constants
                               loops return-context)
       (static-check-statement (caddr stmt) labels constants
                               loops return-context)))
    ((labeled)
     (let ((target (caddr stmt)))
       (if (and (pair? target)
                (memq (car target) '(for for-of while loop)))
           (static-check-loop target labels constants
                              (cons (cadr stmt) loops) return-context)
           (static-check-statement target labels constants
                                   loops return-context))))
    ((goto)
     (if (not (or (memq (cadr stmt) labels)
                  (let ((suffix (dotted-symbol-suffix (cadr stmt))))
                    (and suffix (memq suffix labels)))))
         (check-error
          (string-append "goto target '"
                         (symbol->string (cadr stmt))
                         "' is not declared in this subprogram"))))
    ((exit)
     (let ((name (cadr stmt)))
       (cond
         ((null? loops)
          (check-error "exit statement is not within a loop"))
         ((and name (not (memq name loops)))
          (check-error
           (string-append "exit target '"
                          (symbol->string name)
                          "' is not an enclosing loop"))))))
    ((return)
     (let ((expr (cadr stmt)))
       (cond
         ((eq? expr 'no-value)
          (when (eq? return-context 'function)
            (check-error "function return statement requires a value")))
         ((eq? return-context 'procedure)
          (check-error "procedure return statement cannot return a value")))))
    ((extended-return)
     (when (eq? return-context 'procedure)
       (check-error
        "extended return statement is only allowed in a function")))
    ((if)
     (for-each (lambda (branch)
                 (static-check-statements (cadr branch) labels constants
                                          loops return-context))
               (cadr stmt))
     (static-check-statements (caddr stmt) labels constants
                              loops return-context))
    ((case)
     (check-case-alternatives (caddr stmt))
     (for-each (lambda (alt)
                 (static-check-statements (cadr alt) labels constants
                                          loops return-context))
               (caddr stmt)))
    ((for for-of while loop)
     (static-check-loop stmt labels constants
                        (cons #f loops) return-context))
    ((block)
     (let ((block-constants
            (static-check-decl-list (cadr stmt) constants)))
       (static-check-statements (caddr stmt) labels block-constants
                                loops return-context)))
    ((accept-stmt)
     (when (>= (length stmt) 5)
       (let* ((params (list-ref stmt 3))
              (param-names (parameter-names params))
              (body-constants
               (append (parameter-in-constants params)
                       (remove-names param-names constants))))
         (check-parameters params)
         (static-check-statements (list-ref stmt 4) labels body-constants
                                  loops 'procedure))))
    ((select-stmt)
     (for-each
      (lambda (alt)
        (cond
          ((and (pair? alt) (eq? (car alt) 'accept-stmt))
           (static-check-statement alt labels constants loops return-context)
           (when (>= (length alt) 6)
             (static-check-statements (list-ref alt 5) labels constants
                                      loops return-context)))
          ((and (pair? alt) (eq? (car alt) 'else-alt))
           (static-check-statements (cadr alt) labels constants
                                    loops return-context))
          ((and (pair? alt) (eq? (car alt) 'delay-alt))
           (when (>= (length alt) 3)
             (static-check-statements (caddr alt) labels constants
                                      loops return-context)))))
      (cadr stmt)))
    ((exception-handlers)
     (check-exception-handlers (cadr stmt))
     (for-each (lambda (handler)
                 (static-check-statements (cadr handler) labels constants
                                          loops return-context))
               (cadr stmt)))
    (else #t)))

))
