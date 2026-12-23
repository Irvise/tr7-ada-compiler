# Status and verification

The product is a partial Ada 2022 compiler/interpreter in pure R7RS Scheme
on TR7. The counts below are from a clean verification of the current tree.

## Reproduce

```sh
make host
make test
make acats
make acats-guile   # ACATS through Guile
make guile-smoke   # differential corpus through Guile
```

`make test` runs every program under GNAT and under `tr7-ada` in isolated
parallel jobs, comparing stdout and exit status. GNAT is used only as an
oracle. The harnesses default to `min(nproc, 8)` workers; set `JOBS=N` to
override (`make JOBS=4 test acats`).

Latest result:

```
351 passed, 0 failed, 0 skipped, 0 timed out
```

Latest Guile smoke result (differential corpus through Guile):

```
351 passed, 0 failed, 0 timed out
```

Latest full curated ACATS rerun (TR7 and Guile):

```
1113 passed, 0 failed, 0 skipped
```

ACATS also runs through Guile via `make acats-guile`, so the same pure-R7RS
source is exercised on a second host.

Ada 83 ACATS subset (`make acats-ada83-guile`, 71 legacy `a*` tests plus
397 extended entries from `tests/acats/ada83.txt`):

```
468 passed, 0 failed, 0 skipped, 0 timed out
```


Covered by the differential suite:

| Test | Exercises |
| ---- | --------- |
| `hello` | context clauses, `Put_Line` |
| `factorial` | recursion, functions, `if`, `for`, `'Image` |
| `features` | arrays, records, enums, strings, slices, `case`, reverse loops, `in out`, nested calls |
| `numeric` | floats, conversions, `mod`/`rem`, booleans, chars, `'Pos`/`'Val`/`'Succ`/`'Pred`, defaults, named arguments, subtype attributes |
| `loops` | `while`, plain `loop`/`exit`, `declare` blocks, constants, array element assignment |
| `exit_labels` | named loop labels, `exit` of inner/outer loops, function returns |
| `parameter_modes` | `in`/`out`/`in out` parameter copying and aliasing semantics |
| `aliased_parameter` | `aliased` formal parameters on functions and procedures |
| `case_ranges` | disjoint integer case choice ranges and alternatives |
| `scoped_names` | nested subprogram/block lexical scopes, shadowing and parameter visibility |
| `limited_record` | limited record and limited null record type definitions |
| `attributes_width_length` | integer Width null/derived ranges and constrained/string-null subtype Length |
| `system_constants` | System Min_Int/Max_Int/Storage_Unit package constants |
| `access_all_aliased` | `access all` types and `aliased` array/record components |
| `extended_return_constant` | extended return statements with constant result objects |
| `string_aggregate_bounds` | inferred bounds of string aggregates, null slices and concatenation bound preservation |
| `unconstrained_array_aggregate` | inferred multidimensional unconstrained array aggregate bounds and choices |
| `index_attribute_range` | array index constraints/definitions using `A'Range` and anonymous arrays |
| `default_value_subtype` | Default_Value inheritance to constrained subtypes and Constraint_Error on invalid default initialization |
| `generic_subprogram_named` | generic subprogram formal types/objects with positional and named actuals, enum char-literal ranges |
| `enum_pred_bounds` | Constraint_Error for Succ/Pred beyond enumeration base bounds |
| `enum_overload_default` | expected-type disambiguation of overloaded enumeration literals in defaults |
| `enum_shadow` | local object shadowing an enumeration literal in a typed context |
| `file_mode_errors` | Text_IO Mode_Error enforcement for append-file reads and in-file writes |
| `object_rename` | object renames aliasing scalar and indexed-component objects |
| `derived_expanded` | expanded operators/literals for derived Boolean and derived-array primitive subprograms |
| `expanded_construct` | expanded names inside generic packages, subprograms and package bodies |
| `variant_absent_component` | Constraint_Error selecting an absent variant record component |
| `slice_lvalue_chain` | indexed record-array field lvalues and chained string-slice indexing lvalues |
| `operator_result_indexing` | indexing function results and string-literal operator results |
| `null_access_attributes` | Constraint_Error for callable/terminated/first/length on null access values |
| `null_access_indexing` | Constraint_Error when indexing, slicing or calling null access results |
| `generic_defaults_bounds` | generic object defaults, index-subtype array bounds and string-literal matrix rows |
| `operator_precedence` | unary `not` precedence and overloaded operator dispatch including false Boolean results |
| `unconstrained_string_rows` | named string-literal rows in unconstrained multidimensional character arrays |
| `conversion_constraints` | subtype range checks on conversions and qualified expressions, bounded array conversions and Boolean overload resolution |
| `deferred_private_subtype` | constrained subtypes of private record types and ignored representation clauses |
| `operator_unary_float` | unary adding operator precedence, user unary `not`, and numeric literal conversion in operator overloads |
| `null_excluding_access` | null-excluding access parameters, including controlling access parameters |
| `extension_aggregate_positional` | positional extension aggregate associations for tagged record extensions |
| `negative_integer_exponent` | Constraint_Error for negative runtime exponent on integer base and unqualified System constants |
| `real_power_negative_base` | floating-point exponentiation with negative base and integer exponent |
| `allocator_discriminant_defaults` | `new T` default initialization for unconstrained and constrained discriminated records |
| `named_discriminant_allocator` | named discriminant constraints, allocator subtype checks and index-subtype validation |
| `array_sliding_discriminant_assign` | array assignment sliding, aggregate choice bounds, and immutable record discriminants |
| `allocator_array_constraints` | constrained array allocator sliding, aggregate index-subtype bounds, and null-range aggregate bounds |
| `aggregate_eval_bounds` | per-component aggregate evaluation, string component bounds, unconstrained variable bounds, and aggregate choice sliding |
| `access_subprogram` | access-to-subprogram default null, `.all`/implicit calls, null dereference, and protected operation `'Access` |
| `task_discriminants` | task type discriminants on standalone, array, record, parameter, and function-returned tasks |
| `aggregate_concat_context` | expected array/character-array context for concatenation operands and result bounds |
| `prefixed_views` | tagged object/access prefixed subprogram calls, renames, and generic actuals |
| `modular_bitwise` | modular bitwise operations, wrapping arithmetic, unary operators, and modular loops |
| `aggregate_box_defaults` | per-component box default initialization in array aggregates and defaulted subprogram parameters |
| `composite_equality` | predefined/user-defined primitive equality for records, arrays, private full views, membership equality, `use all type`, and `Standard` operator qualification |
| `context_arrays_identity` | Boolean-index constrained array aggregates, discriminated variant components, address/exception identity equality, and generic foundation contexts |
| `concat_conditional_arrays` | array concat bounds for null/non-null and array-of-array operands, conditional expressions with `elsif`, Boolean array `not`, and string literal component subtype checks |
| `case_loops` | typed discrete ranges, overloaded enumeration/derived-Boolean case and loop choices, enum character-literal ranges, and subtype range checks before loop entry |
| `case_choice_bounds` | case choices outside nonstatic selector subtype bounds, subtype-mark choices, null choice ranges/subranges, and typed subtype ranges |
| `record_aggregate_choices` | mixed positional/named record aggregates, field choices, and per-component expression evaluation counts |
| `function_result_overloads` | overload resolution for indexing and slicing nullary function results by dimension, index type and component type |
| `record_component_discriminants` | nested constrained record component discriminant checks, including discriminant-dependent component subtypes |
| `fixed_small_delta` | fixed-point subtype `'Small` inheritance from the base type, membership ranges and assignment precision |
| `allocator_overloads` | context-directed overloaded allocators, procedure arguments, and lvalue field selection on overloaded function results |
| `discriminant_null_bounds` | discriminant-dependent constrained array components with null index ranges outside the index subtype |
| `function_fallthrough` | catchable `Program_Error` at the point of call when a function reaches its end without a return statement |
| `parameter_copy_subtypes` | copied scalar/enum/access parameters, subtype conversion view lvalues, out/in-out range checks before/after calls, and copy-out suppression on exceptions |
| `attribute_value_trim` | scalar `'Value` parsing with leading/trailing whitespace in `'Image`-formatted values |
| `derived_task_entry_rename` | inherited task bodies for derived task types and procedure renames of task entries |
| `generic_no_formals` | instantiating a generic procedure declared with no generic formal part |
| `renamed_default` | renamed subprogram calls using the rename declaration's parameter defaults |
| `generic_formal_defaults` | generic formal subprogram calls using the formal declaration's parameter defaults |
| `parameter_composite_bounds` | pre-call constrained array bound and discriminated record constraint checks for OUT/IN OUT composite parameters |
| `array_view_conversion` | assignable array type-conversion views and pre-call conversion bound checks for array parameters |
| `access_subtype_parameters` | access type-conversion lvalue views and exact designated array/string bound checks before and after calls |
| `access_in_parameter_components` | assignment through `.all`, array elements, and record components of `IN` access parameters |
| `array_slice_parameters` | writable array-slice locations passed to `IN OUT` and `OUT` parameters |
| `operator_call_selected` | postfix `.all` selection on string-operator function call results |
| `parameter_default_checks` | string/character type inference for operator overload resolution and constrained array component checks in defaults |
| `block_label_expanded` | expanded names rooted at a labeled declare block |
| `nested_generic_package_env` | package-qualified nested generic package template lookup and captured body declaration environments |
| `null_array_assignment` | array assignment with null constrained dimensions whose bounds lie outside the index subtype |
| `qualified_record_aggregate_env` | qualified discriminated-record aggregates resolving discriminant/field subtypes in the record declaration environment |
| `exact_universal_real` | exact arbitrary-precision rational arithmetic for static and cascaded universal-real expressions, based real literals, and high-precision membership ranges |
| `scalar_conversion_bounds` | float/Duration subtype bounds, catchable range checks on real-to-modular/integer conversions, and round-half-away-from-zero semantics |
| `attributes_min_max` | scalar subtype `'Min`/`'Max` attributes over integers, modular types, and characters |
| `exact_named_float_constants` | exact named-number arithmetic starting from `Ada.Numerics.Pi` |
| `quantified_expressions` | `for all`/`for some` quantified expressions over ranges and arrays, ordering, short-circuit evaluation, empty domains, and exception propagation |
| `for_of_reverse` | reverse array component iteration and writable array component iterator variables |
| `fortran_array_iteration` | canonical column-major array component iteration for `Convention => Fortran` arrays |
| `null_string_slices` | null string slices and aggregates with bounds outside the target index range |
| `generic_toplevel_spec` | generic formal subprogram defaults (`is <>`) and generic package declaration/body parsing in local scopes |
| `aggregate_named_bounds_slide` | named array aggregates whose inferred bounds slide to a constrained target subtype |
| `qualified_constrained_array_bounds` | strict bounds checks for qualified aggregates of constrained array subtypes |
| `classwide_conversion` | class-wide conversions preserving tags and rejecting uncovered tags with Constraint_Error |
| `membership_overloaded_choices` | overloaded membership values and choice sets resolved by consistent enumeration type |
| `overloaded_distinct_record_extensions` | overload resolution between distinct record extensions with identical component layouts |
| `qualified_expr_as_name` | qualified expressions as selectable/indexable names and lvalue/object-renaming targets |
| `extension_aggregate_null_and_abstract` | null-record extension aggregates and abstract private type extensions |
| `classwide_view_conversion` | class-wide view conversions with dynamic-tag dispatch and tag coverage checks |
| `view_conversion_assignment` | assignment through parent/child view conversions preserving extension fields and rejecting invalid tags |
| `static_predicate_iteration` | static predicate subtype loops, inherited predicates, `'Base` element types, membership checks, and modular predicates |
| `float_fixed_attributes` | `'Machine`, `'Truncation`, `'Succ`/`'Pred`, `'Small`, and `'Machine_Rounds` for floating and fixed subtypes |
| `implicit_dereference` | `Implicit_Dereference` discriminants, generalized-reference assignment, component renaming/view access, and null-reference Constraint_Error |
| `conditional_expression_overload` | conditional and case expression overload resolution with ambiguous enumeration literals |
| `accessibility_conversion` | runtime accessibility checks on general access conversions of access parameters, named access values, `'Access`, and allocators |
| `multiple_object_elaboration` | per-object subtype indication and initializer elaboration, discriminant aggregate evaluation once, `'Modulus`, and dynamic predicate/`pragma Assert` checks |
| `shadow_package_name` | a subprogram parameter hiding a package name during selected-component resolution |
| `target_names` | Ada 2022 assignment target names `@` for scalar, record-component and array-element targets |
| `target_name_scopes` | target name `@` stays scoped to the caller's assignment RHS and is rejected inside called subprograms |
| `assertion_policies` | separate `Static_Predicate` and `Dynamic_Predicate` assertion policies |
| `assertion_message` | `pragma Assert` message expression preserved as `Assertion_Error` message |
| `task_entry_return` | simple `return` in accepted task entries and protected entry bodies completes that body |
| `command_line` | `Ada.Command_Line` argument count/argument range checks, command name and exit status |
| `unchecked_deallocation_test` | named generic actuals and controlled designated-object finalization for `Ada.Unchecked_Deallocation` |
| `complex_io` | `Ada.Text_IO.Complex_IO` string/file `Put` and `Get`, `Layout_Error`, and `Data_Error` handling |
| `environment_variables` | `Ada.Environment_Variables` existence/value/default queries, set/clear, and callback iteration |
| `modular_io_test` | `Ada.Text_IO.Modular_IO` base/width formatting, file/string input, and modular range `Data_Error` |
| `complex_power_signed_zeros` | floating `'Signed_Zeros` attribute and complex `"**"` with complex/named exponent operands |
| `real_time_ops` | `Ada.Real_Time` time/span arithmetic, comparisons, conversions, `Split`, `Time_Of`, and monotonic `Clock` |
| `calendar_formatting` | `Ada.Calendar.Formatting`: `Time_Of`/`Seconds_Of`, `Value`/`Image` for Time and Duration with fraction/time-zone support, date/time component queries, `Day_Of_Week`/`Day_Name`, `Local_Image`, `Time_Error`/range checks, plus `Ada.Calendar` date/time normalization and arithmetic |
| `calendar_split` | `Ada.Calendar.Split`, `Ada.Calendar.Formatting.Split` overloads, and `Ada.Calendar.Time_Zones.Time_Offset` declarations; fixed UTC local-offset model |
| `calendar_arithmetic` | `Ada.Calendar.Arithmetic`: `Difference` with day/second outputs, `Day_Count`/`Leap_Seconds_Count` types, and `+`/`-` Time/Day_Count operators (zero leap-second accounting) |
| `text_io_unbounded_bounded_io` | `Ada.Text_IO.Unbounded_IO` and generic `Ada.Text_IO.Bounded_IO`: `Put`/`Put_Line`, `Get_Line` return and out-parameter forms, named arguments, and bounded overflow `Length_Error` |
| `float_attributes_long_functions` | floating model/machine attributes (`Digits`, `Mantissa`, `Model_Mantissa`, `Machine_Mantissa`, `Model_Epsilon`, `Model_Small`, `Safe_First`/`Last`, `Exponent`/`Fraction`/`Compose`/`Scaling`, rounding/remainder/adjacent/leading-part/copy-sign) and `Ada.Numerics.Long_Elementary_Functions`/`Long_Long_Elementary_Functions` |
| `representation_pack` | representation attribute clauses (`Size`, `Alignment`, `Storage_Size`), `pragma Pack`, type `Component_Size`, object `Size` alignment rounding, record component `Position`/`First_Bit`/`Last_Bit`, `Small` and `External_Tag` overrides, indexed-array component sizes, and parsed enum/record representation clauses |
| `representation_layout` | record component layout queries, fixed-point `Small` override, tagged `External_Tag` override, and array component-size layout |
| `unchecked_conversion_ops` | `Ada.Unchecked_Conversion` for scalar/enumeration/modular conversions, enumeration representation codes, and packed character-array/scalar bit-pattern conversion |
| `record_array_bit_layout` | default and explicit record field layouts (`Position`/`First_Bit`/`Last_Bit`/record `Size`), nested record and non-character packed-array `Unchecked_Conversion` bit-pattern round-trips |
| `controlled_finalization_order` | controlled record/array finalization order (object before components, reverse component/index order), aggregate initialization, and finalization during exception unwinding from blocks and procedures |
| `controlled_initialization` | controlled object initialization semantics: default `Initialize`, copy `Adjust`, aggregate initializers without bogus adjustment, and single adjustment of function-result initializers |
| `controlled_allocator_finalization` | named access-type allocation master ownership, retained allocator finalization at access-type scope exit, `Unchecked_Deallocation` cleanup, and exception-unwind finalization |
| `discriminated_controlled_extension` | discriminants on derived controlled/tagged type extensions, inherited primitive controlled operations, same-named package-local parent/derived type chains, and discriminated controlled finalization order |
| `controlled_exception_semantics` | nullary subprogram `'Access`, exception propagation from `Initialize`, `Program_Error` mapping for `Adjust`/`Finalize`, and continued finalization after component finalization failures |
| `negative_zero_complex_sqrt` | negative-zero preservation through real conversion/operator handling and branch selection in complex `Sqrt` |
| `synchronous_task_control` | `Ada.Synchronous_Task_Control` suspension state, `Set_True`/`Set_False`, `Suspend_Until_True`, and task wakeup |
| `containers_vectors`, `containers_vectors_refs`, `containers_vectors_extra` | `Ada.Containers.Vectors` operations, references, indexing, iterators/for-of, `Generic_Sorting`, callbacks, resizing/move/swap, and `&` concatenation |
| `containers_lists` | `Ada.Containers.Doubly_Linked_Lists` operations, cursors, splice/swap-links, callbacks, and `Generic_Sorting` |
| `containers_indefinite_doubly_linked_lists` | `Ada.Containers.Indefinite_Doubly_Linked_Lists` and `Generic_Sorting`: indefinite elements such as `String`, cursors, insert/delete/swap-links/splice, references/indexing, callbacks, iterators/for-of, sorting, copy/move/assign, and tampering checks |
| `containers_ordered_maps` | `Ada.Containers.Ordered_Maps` keyed operations, ordered cursors, floor/ceiling/find, references/indexing, iteration/for-of, copy/move/assign, and tampering checks |
| `containers_indefinite_ordered_maps` | `Ada.Containers.Indefinite_Ordered_Maps`: indefinite element values such as `String`, ordered keyed operations, references/indexing, iterators/for-of, copy/move/assign, and tampering checks |
| `containers_hashed_maps` | `Ada.Containers.Hashed_Maps` keyed operations with actual `Hash`/`Equivalent_Keys` callbacks and hash-ordered storage, capacity/reserve, references/indexing, iteration/for-of, copy/move/assign, equivalent-key cursor forms, and tampering checks |
| `containers_indefinite_hashed_maps` | `Ada.Containers.Indefinite_Hashed_Maps`: indefinite element values such as `String`, `Hash`/`Equivalent_Keys` callbacks, references/indexing, iterators/for-of, copy/move/assign, capacity/reserve, and tampering checks |
| `containers_ordered_sets` | `Ada.Containers.Ordered_Sets` and `Generic_Keys`: ordered elements, set algebra/operators, references/indexing, iteration/for-of, copy/move/assign, key-preserving updates, and tampering checks |
| `containers_indefinite_ordered_sets` | `Ada.Containers.Indefinite_Ordered_Sets` with `Generic_Keys`: indefinite ordered set elements, sorting/ordering, set algebra/operators, references/indexing, iterators/for-of, copy/move/assign, and tampering checks |
| `containers_indefinite_hashed_sets` | `Ada.Containers.Indefinite_Hashed_Sets` with `Generic_Keys`: indefinite elements, actual `Hash`/`Equivalent_Elements` callbacks, references/indexing, iterators/for-of, set algebra/operators, copy/move/assign, capacity/reserve, and tampering checks |
| `containers_multiway_trees` | `Ada.Containers.Multiway_Trees`, `Bounded_Multiway_Trees`, and `Indefinite_Multiway_Trees`: rooted multiway trees, child append/prepend/insert, sibling/parent traversal, find/contains/subtree queries, copy/splice/delete/swap, references/indexing, iterators/for-of, `Assign`/`Move`/`Copy`, tampering checks, indefinite string/record elements, bounded `Capacity` and `Capacity_Error` |
| `containers_indefinite_vectors` | `Ada.Containers.Indefinite_Vectors` and `Generic_Sorting`: indefinite elements such as `String`, cursors/indexing, references, callbacks, for-in/for-of iterators, sorting/merge, copy/move/assign, resizing/insert-space, `To_Vector`, `&` concatenation, and tampering checks |
| `containers_indefinite_holders` | `Ada.Containers.Indefinite_Holders`: indefinite `Holder`, `To_Holder`, `Element`, `Is_Empty`, `Clear`, `Replace_Element`, `Query_Element`/`Update_Element`, `Assign`/`Move`/`Copy`, references/indexing, and tampering checks |
| `containers_queues` | `Synchronized_Queue_Interfaces`, `Unbounded_Synchronized_Queues`, `Bounded_Synchronized_Queues`, `Unbounded_Priority_Queues`, and `Bounded_Priority_Queues`: enqueue/dequeue, blocking wakeups, FIFO/priority ordering, `Dequeue_Only_High_Priority`, and use/peak accounting |
| `containers_bounded` | `Ada.Containers.Bounded_Vectors`, `Bounded_Doubly_Linked_Lists`, `Bounded_Ordered_Sets`, `Bounded_Hashed_Sets`, `Bounded_Ordered_Maps`, and `Bounded_Hashed_Maps` plus `Hashed_Sets` with `Capacity`/`Modulus` discriminants, bounded storage, `Capacity_Error` on growth limits, references/indexing/iterators, hash/equivalence callbacks, and capacity-aware merge/copy/splice |
| `dynamic_priorities`, `priority_pragma`, `priority_inheritance` | `System.Priority`/`Interrupt_Priority`/`Default_Priority`, `Ada.Dynamic_Priorities`, `pragma Priority`/`Interrupt_Priority`, task activation/rendezvous priority inheritance, and protected ceiling checks |
| `directories_names` | `Ada.Directories.Hierarchical_File_Names` path decomposition/composition/predicates, plus `Full_Name`, `Delete_File`, and `Name_Case_Equivalence` |
| `wide_text_io` | `Ada.Wide_Text_IO` wide-character and wide-string file I/O |
| `delta_aggregates` | Ada 2022 record, array and string delta aggregates |
| `base_conversion` | `T'Base(X)` view conversions and predicate-aware membership after ignored assertion policy |
| `controlled_return` | controlled function result adjustment before local finalization and returned access-valued components surviving finalization |
| `derived_discriminant_constraint` | derived discriminant and access-array constraint checks during derived subtype elaboration |
| `generic_default_subprogram` | generic subprogram formal `is <>` defaults resolved from visible matching subprograms |
| `generic_default_overload` | `is <>` defaults resolved by formal profile among overloaded visible subprograms |
| `generic_attribute_actual` | attribute expressions such as `Integer'Width` as generic actuals |
| `integer_value_image` | Ada integer literal exponents, based literals, `'Value` validation and integer `'Image` |
| `character_attributes` | full 256-position Character bounds, character names/HEX forms and Wide_Character Image/Value |
| `const_access_lvalue` | assignments through constant access-to-variable values and designated record components |
| `return_exception` | return subtype conversion errors caught by local exception handlers |
| `select_goto_flow` | select accept/delay alternative trailing statements, `goto` out of select, entry `'Count`, and nested block task activation/completion |
| `variant_others_null` | discriminated record variant `when others => null` alternatives |
| `forward_completion` | subprogram forward declaration completed by a body in the same declarative part |
| `goto_labels` | Ada 83 labels (`<<label>>` and identifier labels), forward/backward `goto`, loops, and block exit |
| `nested` | nested functions, captured variables, mutual recursion, forward declarations |
| `alias` | `in out` aliasing of an array element |
| `control` | `elsif`, `and then`/`or else`, `New_Line`, array updates |
| `literals` | based literals, doubled-quote strings, apostrophe character |
| `aggregates` | `others` array and record aggregates |
| `enumloop` | enumeration ranges with and without `reverse` |
| `strmut` | string element assignment |
| `text_io_put` | `Ada.Integer_Text_IO.Put` width matching GNAT |
| `if_expression` | Ada conditional expressions |
| `pkg-demo` | package spec/body, package state, qualified names, package subprograms |
| `pkg-use` | `use Pkg;` unqualified visibility |
| `pkg-multi` | two dependent packages, body completion through a forward declaration |
| `pkg-var` | assignment to a package-qualified variable |
| `pkg-contextuse` | `with`/`use` context clauses on a package body |
| `pkg-nesteduse` | `use` inside a `declare` block |
| `tests/regressions/*` | bare return/false expressions, record `others`, aggregate arguments, named array aggregates, empty strings, enum subtypes, Boolean/Character ranges, returns inside `for ... of`, private-type initialization from a visible function |
| `tests/cases/*` | based literals, case ranges, exponent precedence, and the feature cases listed below |
| `exceptions`, `exception_reraise`, `catch_constraint`, `catch_index` | user exceptions, messages, handlers, re-raise, nested blocks, catchable constraint/index errors |
| `for_of`, `record_defaults`, `character_enum`, `character_enum_compare`, `qualified_expression`, `membership`, `derived_enum_conversion` | Ada 2012 array iteration, record defaults, character enums, qualified expressions, membership tests, derived enum conversions |
| ACATS `c34005a` | unconstrained array types, array subtype/object constraints, slices, array concatenation, package-local arrays |
| `access_discriminants` | access types, allocators, implicit dereference, discriminated records with variant parts, private full views |
| `derived_returns` | derived subprogram defaults, subprogram renaming, extended return statements |
| `operator_names` | operator-symbol declarations, unary/binary operator calls, generic scalar instantiation |
| `generic_package` | generic package spec instantiation, formal scalar/enumeration types, dependent subtypes |
| `generic_subprogram_formal` | generic package formal subprograms with named/positional procedure/function actuals |
| `generic_formal_object` | generic formal object modes/values and formal scalar ranges |
| `generic_formal_package` | generic package formal package (`with package P is new G (<>);`) with qualified package access |
| `tagged_dispatch` | tagged records, type extensions, extension aggregates, class-wide values |
| `array_defaults` | Default_Value/Default_Component_Value, box defaults and choice aggregates |
| `task_entry` | task declarations/bodies, entries, accept statements and in-out parameters |
| `select_family` | select alternatives, entry families, accept/terminate, task coroutine resumption |
| `select_else` | task activation up to first blocking point and select `else` branch |
| `task_completion` | task body continuation after rendezvous and master completion before program exit |
| `task_accept_scope` | accept parameter child scope and shadowing of task-local objects |
| `tasking_error` | catchable Tasking_Error on entry call to terminated task |
| `task_family_range` | entry family index bounds check raising Constraint_Error |
| `nested_rendezvous` | nested task entry call from inside an accept body with task context restoration |
| `entry_queue` | pending entry-call queue when target blocks at a different accept, later rendezvous and caller resumption |
| `multi_entry_queue` | multiple pending callers queued on the same entry and resumed in order |
| `select_pending_queue` | queued entry calls consumed by later selective-accept alternatives |
| `controlled_finalize` | Ada.Finalization, controlled package objects and finalization |
| `controlled_assignment` | controlled Initialize/Adjust/Finalize on declaration and assignment |
| `controlled_scope` | per-scope controlled finalization at block exit |
| `controlled_initialization` | controlled initializers: default initialization, copy adjustment, aggregate initialization, and function-result initialization |
| `controlled_finalization_order` | controlled finalization order for records/arrays, and finalization on block/procedure exception unwinding |
| `controlled_allocator_finalization` | controlled allocations finalized at access-type master exit, deallocation, and exception unwinding |
| `discriminated_controlled_extension` | discriminated controlled extensions and package-local same-name derived controlled types |
| `controlled_exception_semantics` | controlled operation exception handling and nullary access-to-procedure values |
| `negative_zero_complex_sqrt` | negative-zero complex square-root branch selection |
| `controlled_protected_finalization` | task-local controlled finalization on completion/abort (ignoring finalization exceptions) and controlled component finalization inside protected objects |
| ACATS `c761007` | asynchronous select semantics, deferred nested task activation, task master completion/termination, and task-local/protected controlled finalization |
| ACATS `cc70a01` | generic formal package visible declarations, package-scoped use clauses inside generic bodies, and formal-package exports to generic package declarations/bodies |
| ACATS `cc70b01` | `use` clauses in generic formal parts, formal-package visibility in generic subprogram specs/bodies, and formal-package actual-instance/template matching during instantiation |
| ACATS `cc70b02`, `cc70002` | formal-package actual parts with explicit formal type/object/subprogram actuals and generic-formal-part use clauses |
| ACATS `cc70c01`, `cc70001` | formal packages passed as actuals to nested generic instances, child generic templates/instances, and library-level package instantiations/renames |
| `abstract_dispatch` | abstract tagged types, abstract primitives, overrides and derived dispatch |
| `interface_dispatch` | interface declarations, multiple inheritance and class-wide interface dispatch |
| `named_exception_handler` | named exception choice parameters, `Ada.Exceptions` name/message queries |
| `maps_ranges` | `Character_Range`/`Character_Ranges`, `To_Ranges`, `To_Domain` and `To_Range` |
| `mapping_function` | `Character_Mapping_Function` with Fixed/Unbounded Index, Count and Translate |
| `case_insensitive` | case-insensitive equality/ordering for String, Bounded_String and Unbounded_String |
| `utf_encoding` | UTF-8/UTF-16 BOM constants, Encode, Decode, Encoding and Convert |
| `text_io_files_more` | host-backed Create/Open/Append/Close/Delete, Put_Line, Put, New_Line, Get_Line and Skip_Line |
| `text_io_streams` | Standard_Output/Set_Output, Integer_Text_IO, Float_Text_IO and Enumeration_IO |
| `text_io_numeric_get`, `text_io_stdin` | numeric Get from files and Standard_Input |
| ACATS `cxaa001`–`cxaa010` | Text_IO Reset, line/page/column formatting, and Integer_IO/Fixed_IO/Float_IO/Decimal_IO on append files |
| `machine_rounding` | `S'Machine_Rounding` on float types |
| `numerics_random` | `Ada.Numerics.Float_Random` and `Discrete_Random`: reset, save/restore, state Image/Value, bounded ranges and default initialization |
| `numerics_elementary` | `Ada.Numerics` constants/exceptions, `Elementary_Functions` and generic instances: algebraic, trigonometric, inverse, hyperbolic functions, cycle parameters and errors |
| `numerics_complex` | `Complex_Types` and `Complex_Elementary_Functions` plus generic instances: complex/imaginary arithmetic, polar/cartesian, component updates and complex elementary functions |
| `wide_strings_ops`, `characters_handling` | wide fixed/bounded string operations, character classification and conversion |
| `task_interface` | task interfaces, interface-derived tasks, Callable/Terminated and abort |
| Child units | child package specs/bodies, parent visibility, access-to-subprogram (ACATS `c3a0011`) |
| Separate units | separate package/subprogram bodies, elaboration-time `Program_Error` (ACATS `c3a0012`) |
| Protected objects | protected types/objects, discriminants, procedures, functions, entries and barriers (`protected_objects`, `protected_discriminants`) |
| Predefined library | `Ada.Calendar`/`Ada.Calendar.Formatting` (time zones, `Day_Name`, `Image`/`Value`, date/time components, `Split`), `Ada.Calendar.Time_Zones` (fixed UTC local offset), `Ada.Calendar.Arithmetic` (days and seconds, zero leap-second accounting), `Ada.Command_Line`, `Ada.Environment_Variables`, `Ada.Tags`, `Ada.Characters.Latin_1`, `Ada.Characters.Handling`, `Ada.Strings.Fixed/Maps/Bounded/Unbounded`, `Ada.Strings.Wide_Maps/Wide_Fixed/Wide_Bounded/Wide_Unbounded` (partial), wide-wide maps and fixed, `Ada.Text_IO.Editing` pictures and `Decimal_Output`, plus host-backed `Ada.Text_IO` files, standard streams, page/line/column formatting, Integer_IO/Float_IO/Fixed_IO/Decimal_IO/Enumeration_IO, `Ada.Text_IO.Unbounded_IO`/`Bounded_IO`, `Ada.Text_IO.Complex_IO`, `Ada.Numerics.Float_Random`/`Discrete_Random`, `Elementary_Functions`/`Long_Elementary_Functions`/`Long_Long_Elementary_Functions`/`Generic_Elementary_Functions`, floating scalar/model attributes, representation attribute clauses and `pragma Pack`, and `Complex_Types`/`Complex_Elementary_Functions` with generic forms |
| `fixed_semantics` | fixed-point `Delta`/`Small`, decimal default bounds, conversion quantization, truncation/range checks |
| `fixed_arithmetic` | typed fixed-point arithmetic, nested expressions, converted operands, float conversion and fixed comparisons |
| `errors/*` | constant components, character/float subtype violations, string length changes, uncaught `raise`, loop-variable and `in`-parameter assignment, undeclared names/types/use packages, duplicate declarations/subprogram profiles/parameters/record components/enum literals/case choices/exception choices, overlapping case ranges, target-name misuse, negative integer exponents, undeclared or out-of-scope value/type names/package value and type members, access to private package members, obvious literal category mismatches in declarations/assignments, assignment to constants and generic `in` formal objects, generic formal-package actual/instance mismatches, and generic formal-subprogram profile mismatches, misplaced `others`, unresolved `goto`, `exit` outside a loop/unknown label, illegal `return` forms, missing returns in functions, `case` on user float/fixed types, subtype aliases of private types initialized with literals, integer/real literal mismatches, and `use type` naming objects/packages/unknown simple names must fail |

## Not yet verified

Full tasking/rendezvous semantics, real protected-entry queuing, advanced
generic contracts, true separate compilation, full controlled/tagged edge
cases, broader standard file/device semantics and many predefined library
packages are not implemented. See `docs/compiler.md` and the performance
review/checkpoint notes in `docs/performance.md`.

ACATS is vendored as `third_party/acats`. `make acats` runs the expected-pass
list in `tests/acats/passing.txt`; the current bootstrap passes 1113 official
tests covering derived types, scalar/wide-character handling, string and
editing packages, host-backed Text_IO, controlled/tagged/tasking/protected
objects, generics, aggregates, access types, tasking, and predefined numerics.
See `tests/acats/README.md` for the workflow.
