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

(define (remove-names names constants)
  (let loop ((cs constants) (acc '()))
    (cond ((null? cs) (reverse acc))
          ((memq (car cs) names) (loop (cdr cs) acc))
          (else (loop (cdr cs) (cons (car cs) acc))))))

(define (declared-names decl)
  (case (car decl)
    ((object-decl exception-decl generic-object-decl)
     (cadr decl))
    ((type-decl subtype-decl package-spec package-rename
      package-instantiation task-decl task-type-decl
      protected-decl protected-type-decl protected-type-stub
      protected-stub generic-subprogram-decl)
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
  '(ada system standard interfaces
    calendar tags exceptions finalization text_io integer_text_io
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
       ((use-type-clause)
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
    address file_type file_mode count positive_count field number_base time
    tag exception_occurrence unbounded_string bounded_string character_set
    character_sequence character_mapping direction trim_end generator state
    uniformly_distributed complex imaginary result_subtype picture
    decimal_output state_type storage_offset stream_access wide_bounded_string
    wide_wide_bounded_string bounded_wide_string bounded_wide_wide_string
    unbounded_wide_string unbounded_wide_wide_string character_mapping_function
    wide_character_mapping_function wide_wide_character_mapping_function
    character_range character_ranges iso_646 utf_string utf_8_string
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
    null_unbounded_wide_string abs))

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
          (eq? (car tree) 'class-wide-ref))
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
    * *generic-instance* + - /= < <= =
    > >= ada address and append append_file argument_error
    backward blank_when_zero bom_16 bom_16be bom_16le bom_8 boolean both
    bounded_slice bounded_string bounded_wide_string calendar capacity_error center character character_mapping
    character_mapping_function character_range character_ranges character_sequence character_set characters clock close
    col communication_error complex complex_elementary_functions complex_type complex_types constraint_error control_set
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

(define (static-check-units units)
  (set! *known-object-names* (collect-unit-object-names units))
  (set! *known-package-names* (collect-unit-package-names units))
  (set! *known-type-names* (collect-unit-type-names units))
  (set! *known-value-names*
        (append (collect-unit-value-names units)
                *predefined-value-names*
                *predefined-type-names*))
  (for-each check-type-references units)
  (for-each check-value-references units)
  (for-each static-check-unit units))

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
    (let loop ((ds decls) (constants outer-constants))
      (if (null? ds)
          constants
          (let* ((decl (car ds))
                 (names (declared-names decl))
                 (next (remove-names names constants))
                 (next (if (constant-object? decl)
                           (append names next)
                           next)))
            (static-check-decl decl constants)
            (loop (cdr ds) next))))))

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
          (null? (cddr (caddr expr))))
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
                (when (member choice seen)
                  (check-error "duplicate case choice"))
                (set! seen (cons choice seen))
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
              (param-names (parameter-names params))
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
          (if (caddr decl) 'function 'procedure)))))
    ((subprogram-forward subprogram-rename)
     (when (>= (length decl) 4)
       (check-parameters (list-ref decl 3))))
    ((generic-subprogram-decl)
     (when (>= (length decl) 4)
       (check-parameters (list-ref decl 3))))
    ((use-clause)
     (static-check-use (cadr decl)))
    ((use-type-clause)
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
              (body-constants (cons var (remove-names (list var) constants))))
         (static-check-statements (list-ref stmt 4) labels body-constants
                                  loops return-context))))
    ((for-of)
     (when (>= (length stmt) 4)
       (let* ((var (cadr stmt))
              (body-constants (cons var (remove-names (list var) constants))))
         (static-check-statements (list-ref stmt 3) labels body-constants
                                  loops return-context))))
    ((while)
     (static-check-statements (caddr stmt) labels constants
                              loops return-context))
    ((loop)
     (static-check-statements (cadr stmt) labels constants
                              loops return-context))
    (else #t)))

(define (immutable-assignment-target target constants)
  (cond
    ((and (pair? target) (eq? (car target) 'name))
     (and (memq (cadr target) constants) (cadr target)))
    ((and (pair? target)
          (memq (car target) '(select apply)))
     (immutable-assignment-target (cadr target) constants))
    (else #f)))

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
     (if (not (memq (cadr stmt) labels))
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
    ((exception-handlers)
     (check-exception-handlers (cadr stmt))
     (for-each (lambda (handler)
                 (static-check-statements (cadr handler) labels constants
                                          loops return-context))
               (cadr stmt)))
    (else #t)))

))
