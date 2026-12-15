(ns cclojure.prims
  "Functions implemented directly by the C runtime.

  Each entry maps a Clojure symbol to:
    :arities  {argc c-fn}  fixed arities; c-fn is either a function name
                           (called with the arguments) or a template whose
                           `%1`, `%2` ... placeholders are replaced by the arguments.
    :varargs  c-fn         variadic form, called as c-fn(argc, argv)
    :fold     c-fn         binary c-fn applied left to right for argc > 2

  A primitive used as a value (e.g. `(map inc xs)`) gets a generated wrapper
  function object in the output program."
  (:refer-clojure :exclude [methods]))

(def prims
  {;; arithmetic
   '+ {:arities {2 "rt_add"} :varargs "rt_add_n" :fold "rt_add"}
   '- {:arities {1 "rt_neg" 2 "rt_sub"} :varargs "rt_sub_n" :fold "rt_sub"}
   '* {:arities {2 "rt_mul"} :varargs "rt_mul_n" :fold "rt_mul"}
   '/ {:arities {2 "rt_div"} :varargs "rt_div_n" :fold "rt_div"}
   '+' {:arities {2 "rt_add"} :varargs "rt_add_n" :fold "rt_add"}
   '-' {:arities {1 "rt_neg" 2 "rt_sub"} :varargs "rt_sub_n" :fold "rt_sub"}
   '*' {:arities {2 "rt_mul"} :varargs "rt_mul_n" :fold "rt_mul"}
   'unchecked-add {:arities {2 "rt_add"}}
   'unchecked-subtract {:arities {2 "rt_sub"}}
   'unchecked-multiply {:arities {2 "rt_mul"}}
   'unchecked-inc {:arities {1 "rt_inc"}}
   'unchecked-inc-int {:arities {1 "rt_inc"}}
   'unchecked-dec {:arities {1 "rt_dec"}}
   'unchecked-negate {:arities {1 "rt_neg"}}
   'inc {:arities {1 "rt_inc"}}
   'dec {:arities {1 "rt_dec"}}
   'inc' {:arities {1 "rt_inc"}}
   'dec' {:arities {1 "rt_dec"}}
   '< {:arities {2 "rt_lt"} :varargs "rt_lt_n"}
   '> {:arities {2 "rt_gt"} :varargs "rt_gt_n"}
   '<= {:arities {2 "rt_lte"} :varargs "rt_lte_n"}
   '>= {:arities {2 "rt_gte"} :varargs "rt_gte_n"}
   '== {:arities {2 "rt_numeq"} :varargs "rt_numeq_n"}
   'max {:arities {} :varargs "rt_max_n"}
   'min {:arities {} :varargs "rt_min_n"}
   'quot {:arities {2 "rt_quot"}}
   'rem {:arities {2 "rt_rem"}}
   'mod {:arities {2 "rt_mod"}}
   'zero? {:arities {1 "rt_zero_p"}}
   'pos? {:arities {1 "rt_pos_p"}}
   'neg? {:arities {1 "rt_neg_p"}}
   'even? {:arities {1 "rt_even_p"}}
   'odd? {:arities {1 "rt_odd_p"}}
   'abs {:arities {1 "rt_abs"}}
   'number? {:arities {1 "rt_number_p"}}
   'integer? {:arities {1 "rt_integer_p"}}
   'int? {:arities {1 "rt_integer_p"}}
   'nat-int? {:arities {1 "BOOL(rt_type(%1) == T_LONG && rt_numcmp(%1, FIX(0)) >= 0)"}}
   'pos-int? {:arities {1 "BOOL(rt_type(%1) == T_LONG && rt_numcmp(%1, FIX(0)) > 0)"}}
   'neg-int? {:arities {1 "BOOL(rt_type(%1) == T_LONG && rt_numcmp(%1, FIX(0)) < 0)"}}
   'double? {:arities {1 "rt_double_p"}}
   'float? {:arities {1 "rt_double_p"}}
   'ratio? {:arities {1 "rt_ratio_p"}}
   'rational? {:arities {1 "rt_rational_p"}}
   'NaN? {:arities {1 "rt_nan_p"}}
   'long {:arities {1 "rt_cast_long"}}
   'int {:arities {1 "rt_cast_int"}}
   'short {:arities {1 "rt_cast_short"}}
   'byte {:arities {1 "rt_cast_byte"}}
   'bigint {:arities {1 "rt_to_long"}}
   'biginteger {:arities {1 "rt_to_long"}}
   'unchecked-int {:arities {1 "rt_unchecked_int"}}
   'unchecked-short {:arities {1 "rt_unchecked_short"}}
   'unchecked-byte {:arities {1 "rt_unchecked_byte"}}
   'unchecked-char {:arities {1 "rt_unchecked_char"}}
   'unchecked-float {:arities {1 "rt_to_dbl"}}
   'unchecked-double {:arities {1 "rt_to_dbl"}}
   'unchecked-long {:arities {1 "rt_to_long"}}
   'double {:arities {1 "rt_to_dbl"}}
   'float {:arities {1 "rt_cast_float"}}
   'num {:arities {1 "%1"}}
   'numerator {:arities {1 "rt_numerator"}}
   'denominator {:arities {1 "rt_denominator"}}
   'bit-and {:arities {2 "rt_bit_and"} :fold "rt_bit_and"}
   'bit-or {:arities {2 "rt_bit_or"} :fold "rt_bit_or"}
   'bit-xor {:arities {2 "rt_bit_xor"} :fold "rt_bit_xor"}
   'bit-not {:arities {1 "rt_bit_not"}}
   'bit-shift-left {:arities {2 "rt_bit_shl"}}
   'bit-shift-right {:arities {2 "rt_bit_shr"}}
   'unsigned-bit-shift-right {:arities {2 "rt_ubit_shr"}}
   'bit-test {:arities {2 "rt_bit_test"}}
   'rand {:arities {0 "rt_rand0()" 1 "rt_rand1"}}
   'rand-int {:arities {1 "rt_rand_int"}}
   'parse-long {:arities {1 "rt_parse_long"}}
   'parse-double {:arities {1 "rt_parse_double"}}

   ;; java.lang statics
   'Math/sqrt {:arities {1 "rt_math1(FIX(0), %1)"}}
   'Math/floor {:arities {1 "rt_math1(FIX(1), %1)"}}
   'Math/ceil {:arities {1 "rt_math1(FIX(2), %1)"}}
   'Math/sin {:arities {1 "rt_math1(FIX(3), %1)"}}
   'Math/cos {:arities {1 "rt_math1(FIX(4), %1)"}}
   'Math/tan {:arities {1 "rt_math1(FIX(5), %1)"}}
   'Math/exp {:arities {1 "rt_math1(FIX(6), %1)"}}
   'Math/log {:arities {1 "rt_math1(FIX(7), %1)"}}
   'Math/log10 {:arities {1 "rt_math1(FIX(8), %1)"}}
   'Math/atan {:arities {1 "rt_math1(FIX(10), %1)"}}
   'Math/asin {:arities {1 "rt_math1(FIX(11), %1)"}}
   'Math/acos {:arities {1 "rt_math1(FIX(12), %1)"}}
   'Math/cbrt {:arities {1 "rt_math1(FIX(13), %1)"}}
   'Math/rint {:arities {1 "rt_math1(FIX(14), %1)"}}
   'Math/signum {:arities {1 "rt_math1(FIX(15), %1)"}}
   'Math/abs {:arities {1 "rt_abs"}}
   'Math/pow {:arities {2 "rt_math_pow"}}
   'Math/atan2 {:arities {2 "rt_math_atan2"}}
   'Math/round {:arities {1 "rt_math_round"}}
   'Math/max {:arities {2 "rt_max_n(2, (V[]){%1, %2})"}}
   'Math/min {:arities {2 "rt_min_n(2, (V[]){%1, %2})"}}
   'Math/random {:arities {0 "rt_rand0()"}}
   'Math/floorDiv {:arities {2 "rt_floor_div(%1, %2)"}}
   'Math/floorMod {:arities {2 "rt_mod"}}
   'Long/parseLong {:arities {1 "rt_parse_int_strict"}}
   'Integer/parseInt {:arities {1 "rt_parse_int_strict"}}
   'Long/valueOf {:arities {1 "rt_parse_int_strict"}}
   'Integer/valueOf {:arities {1 "rt_parse_int_strict"}}
   'Double/parseDouble {:arities {1 "rt_parse_double_strict"}}
   'Double/valueOf {:arities {1 "rt_parse_double_strict"}}
   'Double/isNaN {:arities {1 "rt_nan_p"}}
   'Character/isDigit {:arities {1 "rt_char_is(FIX(0), %1)"}}
   'Character/isLetter {:arities {1 "rt_char_is(FIX(1), %1)"}}
   'Character/isWhitespace {:arities {1 "rt_char_is(FIX(2), %1)"}}
   'Character/isUpperCase {:arities {1 "rt_char_is(FIX(3), %1)"}}
   'Character/isLowerCase {:arities {1 "rt_char_is(FIX(4), %1)"}}
   'Character/isLetterOrDigit {:arities {1 "rt_char_is(FIX(5), %1)"}}
   'Character/toUpperCase {:arities {1 "rt_first(rt_str_upper(rt_str_n(1, (V[]){%1})))"}}
   'Character/toLowerCase {:arities {1 "rt_first(rt_str_lower(rt_str_n(1, (V[]){%1})))"}}
   'String/valueOf {:arities {1 "rt_str_n(1, (V[]){%1})"}}
   'System/currentTimeMillis {:arities {0 "rt_current_time_millis()"}}
   'System/nanoTime {:arities {0 "rt_nano_time()"}}
   'System/exit {:arities {1 "rt_system_exit"}}
   'System/getenv {:arities {1 "rt_getenv"}}
   'add-shutdown-hook* {:arities {1 "rt_add_shutdown_hook"}}
   'remove-shutdown-hook* {:arities {1 "rt_remove_shutdown_hook"}}
   'start-time-ms* {:arities {0 "rt_start_time_ms()"}}
   'heap-stats* {:arities {1 "rt_heap_stats"}}
   'Thread/sleep {:arities {1 "rt_sleep"}}

   ;; equality / predicates
   '= {:arities {1 "((void)%1, TRUE_V)" 2 "rt_eq"} :varargs "rt_eq_n"}
   'not= {:arities {2 "rt_not(rt_eq(%1, %2))"} :varargs "rt_not_eq_n"}
   'identical? {:arities {2 "rt_identical"}}
   'not {:arities {1 "rt_not"}}
   'nil? {:arities {1 "rt_nil_p"}}
   'some? {:arities {1 "rt_some_p"}}
   'true? {:arities {1 "rt_true_p"}}
   'false? {:arities {1 "rt_false_p"}}
   'hash {:arities {1 "rt_hash"}}
   'compare {:arities {2 "rt_compare"}}
   'string? {:arities {1 "rt_string_p"}}
   'keyword? {:arities {1 "rt_keyword_p"}}
   'symbol? {:arities {1 "rt_symbol_p"}}
   'char? {:arities {1 "rt_char_p"}}
   'boolean? {:arities {1 "rt_boolean_p"}}
   'fn? {:arities {1 "rt_fn_p"}}
   'ifn? {:arities {1 "rt_ifn_p"}}
   'map? {:arities {1 "rt_map_p"}}
   'vector? {:arities {1 "rt_vector_p"}}
   'list? {:arities {1 "rt_list_p"}}
   'seq? {:arities {1 "rt_seq_p"}}
   'set? {:arities {1 "rt_set_p"}}
   'coll? {:arities {1 "rt_coll_p"}}
   'sequential? {:arities {1 "rt_sequential_p"}}
   'associative? {:arities {1 "rt_associative_p"}}
   'counted? {:arities {1 "rt_counted_p"}}
   'seqable? {:arities {1 "rt_seqable_p"}}
   'reversible? {:arities {1 "rt_vector_p"}}
   'type {:arities {1 "rt_type_of"}}
   'class {:arities {1 "rt_type_of"}}

   ;; sequences & collections
   'seq {:arities {1 "rt_seq"}}
   'first {:arities {1 "rt_first"}}
   'rest {:arities {1 "rt_rest"}}
   'next {:arities {1 "rt_next"}}
   'second {:arities {1 "rt_second"}}
   'ffirst {:arities {1 "rt_first(rt_first(%1))"}}
   'fnext {:arities {1 "rt_second"}}
   'nfirst {:arities {1 "rt_next(rt_first(%1))"}}
   'nnext {:arities {1 "rt_next(rt_next(%1))"}}
   'cons {:arities {2 "rt_cons"}}
   'count {:arities {1 "rt_count"}}
   'nth {:arities {2 "rt_nth2" 3 "rt_nth3"}}
   'empty? {:arities {1 "rt_empty_p"}}
   'not-empty {:arities {1 "rt_not_empty"}}
   'conj {:arities {0 "rt_conj_n(0, NULL)" 1 "rt_conj1" 2 "rt_conj"} :varargs "rt_conj_n" :fold "rt_conj"}
   'list {:arities {} :varargs "rt_list_n"}
   'vector {:arities {} :varargs "rt_vector_n"}
   'vec {:arities {1 "rt_vec"}}
   'hash-map {:arities {} :varargs "rt_hash_map_n"}
   'array-map {:arities {} :varargs "rt_hash_map_n"}
   'hash-set {:arities {} :varargs "rt_hash_set_n"}
   'set {:arities {1 "rt_set"}}
   'get {:arities {2 "rt_get2" 3 "rt_get3"}}
   'assoc {:arities {3 "rt_assoc"} :varargs "rt_assoc_n"}
   'dissoc {:arities {1 "%1" 2 "rt_dissoc"} :varargs "rt_dissoc_n" :fold "rt_dissoc"}
   'disj {:arities {1 "%1" 2 "rt_disj"} :varargs "rt_disj_n" :fold "rt_disj"}
   'contains? {:arities {2 "rt_contains_p"}}
   'find {:arities {2 "rt_find"}}
   'keys {:arities {1 "rt_keys"}}
   'vals {:arities {1 "rt_vals"}}
   'key {:arities {1 "rt_key"}}
   'val {:arities {1 "rt_val"}}
   'peek {:arities {1 "rt_peek"}}
   'pop {:arities {1 "rt_pop"}}
   'subvec {:arities {2 "rt_subvec2" 3 "rt_subvec3"}}
   'empty {:arities {1 "rt_empty"}}
   'rseq {:arities {1 "rt_rseq"}}
   'sort {:arities {1 "rt_sort1" 2 "rt_sort2"}}
   'shuffle {:arities {1 "rt_shuffle"}}
   'apply {:arities {} :varargs "rt_apply_n"}
   'lazy-seq* {:arities {1 "rt_make_lazy"}}
   'delay* {:arities {1 "rt_make_delay"}}
   'force {:arities {1 "rt_force"}}
   'realized? {:arities {1 "rt_realized_p"}}
   'deref {:arities {1 "rt_deref" 3 "rt_deref_timeout"}}
   'reduced {:arities {1 "rt_reduced"}}
   'reduced? {:arities {1 "rt_reduced_p"}}
   'unreduced {:arities {1 "rt_unreduced"}}
   'ensure-reduced {:arities {1 "(TRUTHY(rt_reduced_p(%1)) ? %1 : rt_reduced(%1))"}}
   'reduce3* {:arities {3 "rt_reduce3"}}
   'reduce2* {:arities {2 "rt_reduce2"}}
   'reduce-kv {:arities {3 "rt_reduce_kv"}}
   'to-array {:arities {1 "rt_into_array"}}
   'object-array {:arities {1 "rt_object_array"}}
   'into-array {:arities {1 "rt_into_array"}}
   'aget {:arities {2 "rt_aget"}}
   'aset {:arities {3 "rt_aset"}}
   'alength {:arities {1 "rt_alength"}}
   'aclone {:arities {1 "rt_aclone"}}
   'aset-boolean {:arities {3 "rt_aset"}}
   'aset-byte {:arities {3 "rt_aset(%1, %2, rt_cast_byte(%3))"}}
   'aset-short {:arities {3 "rt_aset(%1, %2, rt_cast_short(%3))"}}
   'aset-char {:arities {3 "rt_aset(%1, %2, rt_cast_char(%3))"}}
   'aset-int {:arities {3 "rt_aset(%1, %2, rt_cast_int(%3))"}}
   'aset-long {:arities {3 "rt_aset"}}
   'aset-float {:arities {3 "rt_aset(%1, %2, rt_cast_float(%3))"}}
   'aset-double {:arities {3 "rt_aset"}}
   'boolean-array {:arities {1 "rt_parr1(FIX(0), %1)" 2 "rt_parr2(FIX(0), %1, %2)"}}
   'byte-array {:arities {1 "rt_parr1(FIX(1), %1)" 2 "rt_parr2(FIX(1), %1, %2)"}}
   'short-array {:arities {1 "rt_parr1(FIX(2), %1)" 2 "rt_parr2(FIX(2), %1, %2)"}}
   'char-array {:arities {1 "rt_parr1(FIX(3), %1)" 2 "rt_parr2(FIX(3), %1, %2)"}}
   'int-array {:arities {1 "rt_parr1(FIX(4), %1)" 2 "rt_parr2(FIX(4), %1, %2)"}}
   'long-array {:arities {1 "rt_parr1(FIX(5), %1)" 2 "rt_parr2(FIX(5), %1, %2)"}}
   'float-array {:arities {1 "rt_parr1(FIX(6), %1)" 2 "rt_parr2(FIX(6), %1, %2)"}}
   'double-array {:arities {1 "rt_parr1(FIX(7), %1)" 2 "rt_parr2(FIX(7), %1, %2)"}}
   'booleans {:arities {1 "%1"}}
   'bytes {:arities {1 "%1"}}
   'shorts {:arities {1 "%1"}}
   'chars {:arities {1 "%1"}}
   'ints {:arities {1 "%1"}}
   'longs {:arities {1 "%1"}}
   'floats {:arities {1 "%1"}}
   'doubles {:arities {1 "%1"}}
   'bytes? {:arities {1 "rt_bytes_p"}}
   'array-kind* {:arities {1 "rt_parr_kind"}}
   'System/arraycopy {:arities {5 "rt_arraycopy"}}
   'java.util.Arrays/copyOf {:arities {2 "rt_arrays_copy_of"}}
   'java.util.Arrays/copyOfRange {:arities {3 "rt_arrays_copy_of_range"}}
   'java.util.Arrays/fill {:arities {2 "rt_arrays_fill2" 4 "rt_arrays_fill4"}}
   'java.util.Arrays/equals {:arities {2 "rt_arrays_equals"}}
   'map-entry {:arities {2 "rt_map_entry"}}
   'clojure.lang.MapEntry/create {:arities {2 "rt_map_entry"}}

   ;; atoms
   'atom {:arities {1 "rt_atom"}}
   'reset! {:arities {2 "rt_reset"}}
   'swap! {:arities {} :varargs "rt_swap_n"}
   'swap-vals! {:arities {} :varargs "rt_swap_vals_n"}
   'reset-vals! {:arities {2 "rt_reset_vals"}}
   'compare-and-set! {:arities {3 "rt_cas"}}
   'set-validator! {:arities {2 "rt_set_validator"}}
   'volatile! {:arities {1 "rt_volatile"}}
   'vreset! {:arities {2 "rt_vreset"}}
   'atom? {:arities {1 "rt_atom_p"}}

   ;; records, types and protocols (proto.c)
   'make-type* {:arities {3 "rt_make_type"}}
   'new* {:arities {} :varargs "rt_new_n"}
   'map->record* {:arities {2 "rt_map_to_record"}}
   'record? {:arities {1 "rt_record_p"}}
   'instance-of* {:arities {2 "rt_instance_of"}}
   'field* {:arities {2 "rt_field"}}
   'reify* {:arities {2 "rt_reify"}}
   'make-protocol* {:arities {2 "rt_make_protocol"}}
   'extend* {:arities {3 "rt_extend"}}
   'protocol-fn* {:arities {3 "rt_protocol_fn"}}
   'satisfies? {:arities {2 "rt_satisfies_p"}}
   'extends?* {:arities {2 "rt_extends_p"}}
   'builtin-protocol* {:arities {1 "rt_builtin_protocol"}}

   ;; concurrency (thread.c)
   'future-call {:arities {1 "rt_future_call"}}
   'future? {:arities {1 "rt_future_p"}}
   'future-done? {:arities {1 "rt_future_done_p"}}
   'future-cancel {:arities {1 "rt_future_cancel"}}
   'future-cancelled? {:arities {1 "rt_future_cancelled_p"}}
   'promise {:arities {0 "rt_promise()"}}
   'deliver {:arities {2 "rt_deliver"}}
   'agent {:arities {1 "rt_agent"}}
   'send {:arities {} :varargs "rt_send_n"}
   'send-off {:arities {} :varargs "rt_send_n"}
   'await {:arities {} :varargs "rt_await_n"}
   'agent-error {:arities {1 "rt_agent_error"}}
   'restart-agent {:arities {2 "rt_restart_agent"}}
   'ref {:arities {1 "rt_ref"}}
   'ref-set {:arities {2 "rt_ref_set"}}
   'alter {:arities {} :varargs "rt_alter_n"}
   'commute {:arities {} :varargs "rt_alter_n"}
   'ensure {:arities {1 "rt_ensure"}}
   'sync* {:arities {1 "rt_sync_call"}}
   'push-thread-bindings {:arities {1 "rt_push_bindings"}}
   'pop-thread-bindings {:arities {0 "rt_pop_bindings()"}}
   'get-thread-bindings {:arities {0 "rt_get_thread_bindings()"}}
   'thread-new* {:arities {1 "rt_thread_new" 2 "rt_thread_new2"}}
   'thread-interrupt* {:arities {1 "rt_thread_interrupt"}}
   'thread-interrupted?* {:arities {1 "rt_thread_interrupted_p"}}
   'thread-id* {:arities {1 "rt_thread_id"}}
   'thread-daemon?* {:arities {1 "rt_thread_daemon_p"}}
   'thread-state* {:arities {1 "rt_thread_state"}}
   'thread-name* {:arities {1 "rt_thread_name"}}
   'thread-locals* {:arities {0 "rt_thread_locals()"}}
   'set-thread-locals!* {:arities {1 "rt_set_thread_locals"}}
   'all-threads* {:arities {0 "rt_all_threads()"}}
   'Thread/interrupted {:arities {0 "rt_thread_interrupted()"}}
   'monitor-wait* {:arities {1 "rt_monitor_wait(%1, NIL)" 2 "rt_monitor_wait"}}
   'monitor-notify* {:arities {1 "rt_monitor_notify"}}
   'monitor-notify-all* {:arities {1 "rt_monitor_notify_all"}}
   'thread-start* {:arities {1 "rt_thread_start"}}
   'thread-join* {:arities {1 "rt_thread_join1" 2 "rt_thread_join2"}}
   'thread-alive?* {:arities {1 "rt_thread_alive_p"}}
   'thread-set-daemon* {:arities {2 "rt_thread_set_daemon"}}
   'Thread/currentThread {:arities {0 "rt_current_thread()"}}
   'Runtime/getRuntime {:arities {0 "(NIL)"}}
   'shutdown-agents {:arities {0 "(NIL)"}}
   'available-processors* {:arities {1 "((void)(%1), rt_available_processors())"}}

   ;; exceptions
   'ex-info {:arities {2 "rt_ex_info" 3 "rt_ex_info3"}}
   'ex-message {:arities {1 "rt_ex_message"}}
   'ex-data {:arities {1 "rt_ex_data"}}
   'ex-cause {:arities {1 "rt_ex_cause"}}
   'exception-instance?* {:arities {2 "rt_exc_instance_p"}}
   'make-exception* {:arities {3 "rt_make_exception3"}}
   'exception-class* {:arities {1 "rt_exc_class"}}

   ;; strings, symbols, keywords
   'str {:arities {0 "rt_str_n(0, NULL)"} :varargs "rt_str_n"}
   'subs {:arities {2 "rt_subs2" 3 "rt_subs3"}}
   'format {:arities {} :varargs "rt_format_n"}
   'keyword {:arities {1 "rt_keyword1" 2 "rt_keyword2"}}
   'symbol {:arities {1 "rt_symbol1" 2 "rt_symbol2"}}
   'name {:arities {1 "rt_name"}}
   'namespace {:arities {1 "rt_namespace"}}
   'gensym {:arities {0 "rt_gensym0()" 1 "rt_gensym1"}}
   'char {:arities {1 "rt_cast_char"}}
   'char-code* {:arities {1 "rt_char_code"}}
   're-pattern {:arities {1 "rt_re_pattern"}}
   're-find {:arities {1 "rt_re_find_m" 2 "rt_re_find"}}
   're-matcher {:arities {2 "rt_re_matcher"}}
   'host-object* {:arities {2 "rt_hobj_new"}}
   'host-class* {:arities {1 "rt_hobj_class"}}
   'host-payload* {:arities {1 "rt_hobj_payload"}}
   'register-host-class!* {:arities {2 "rt_hobj_register"}}
   'host-class-opt* {:arities {2 "rt_hobj_opt"}}
   're-groups {:arities {1 "rt_re_groups"}}
   'Pattern/compile {:arities {1 "rt_re_pattern" 2 "rt_re_pattern2"}}
   ;; java.util.UUID
   'uuid? {:arities {1 "rt_uuid_p"}}
   'random-uuid {:arities {0 "rt_random_uuid()"}}
   'parse-uuid {:arities {1 "rt_parse_uuid"}}
   'uuid* {:arities {2 "rt_uuid"}}
   'uuid-msb* {:arities {1 "rt_uuid_msb"}}
   'uuid-lsb* {:arities {1 "rt_uuid_lsb"}}
   'UUID/randomUUID {:arities {0 "rt_random_uuid()"}}
   'UUID/fromString {:arities {1 "rt_uuid_from_string"}}
   'UUID/nameUUIDFromBytes {:arities {1 "rt_name_uuid"}}
   ;; java.security, javax.crypto (crypto.c)
   'crypto-digest* {:arities {2 "rt_crypto_digest"}}
   'crypto-hmac* {:arities {3 "rt_crypto_hmac"}}
   'crypto-equal?* {:arities {2 "rt_crypto_equal"}}
   'crypto-pbkdf2* {:arities {5 "rt_crypto_pbkdf2"}}
   'crypto-aes-gcm* {:arities {5 "rt_crypto_aes_gcm"}}
   'crypto-random-bytes* {:arities {1 "rt_crypto_random_bytes"}}
   'crypto-random-long* {:arities {0 "rt_crypto_random_long()"}}
   'crypto-generate-key* {:arities {2 "rt_crypto_generate_key"}}
   'Pattern/quote {:arities {1 "rt_re_quote"}}
   'Matcher/quoteReplacement {:arities {1 "rt_re_quote_replacement"}}
   'pattern?* {:arities {1 "rt_pattern_p"}}
   'matcher?* {:arities {1 "rt_matcher_p"}}
   'pattern-flags* {:arities {1 "rt_re_flags"}}
   're-split* {:arities {3 "rt_re_split"}}
   're-replace-all* {:arities {3 "rt_re_replace_all"}}
   're-replace-first* {:arities {3 "rt_re_replace_first"}}
   'matcher-find* {:arities {1 "rt_matcher_find1" 2 "rt_matcher_find2"}}
   'matcher-matches* {:arities {1 "rt_matcher_matches"}}
   'matcher-looking-at* {:arities {1 "rt_matcher_looking_at"}}
   'matcher-group* {:arities {1 "rt_matcher_group1" 2 "rt_matcher_group2"}}
   'matcher-start* {:arities {1 "rt_matcher_start1" 2 "rt_matcher_start2"}}
   'matcher-end* {:arities {1 "rt_matcher_end1" 2 "rt_matcher_end2"}}
   'matcher-group-count* {:arities {1 "rt_matcher_group_count"}}
   'matcher-region* {:arities {3 "rt_matcher_region"}}
   'matcher-region-start* {:arities {1 "rt_matcher_region_start"}}
   'matcher-region-end* {:arities {1 "rt_matcher_region_end"}}
   'matcher-reset* {:arities {1 "rt_matcher_reset1" 2 "rt_matcher_reset2"}}
   'matcher-pattern* {:arities {1 "rt_matcher_pattern"}}
   're-matches {:arities {2 "rt_re_matches"}}
   're-seq {:arities {2 "rt_re_seq"}}
   'clojure.string/upper-case {:arities {1 "rt_str_upper"}}
   'string-builder* {:arities {0 "rt_sb_new(NIL)" 1 "rt_sb_new"}}
   'string-builder?* {:arities {1 "rt_sb_p"}}
   'sb-append* {:arities {2 "rt_sb_append"}}
   'sb-set-length* {:arities {2 "rt_sb_set_length"}}

   ;; C interop (cclojure.c): pointers and C memory
   'cclojure.c/malloc {:arities {1 "rt_c_malloc"}}
   'cclojure.c/free {:arities {1 "rt_c_free"}}
   'cclojure.c/string {:arities {1 "rt_c_string_at1" 2 "rt_c_string_at2"}}
   'cclojure.c/null? {:arities {1 "rt_c_null_p"}}
   'cclojure.c/pointer? {:arities {1 "rt_c_pointer_p"}}
   'cclojure.c/address {:arities {1 "rt_c_address"}}
   'cclojure.c/offset {:arities {2 "rt_c_offset"}}
   'cclojure.c/peek {:arities {2 "rt_c_peek(%1, %2, NULL)" 3 "rt_c_peek"}}
   'cclojure.c/poke! {:arities {3 "rt_c_poke(%1, %2, FIX(0), %3)" 4 "rt_c_poke"}}
   'cclojure.c/errno {:arities {0 "rt_c_errno()"}}
   'cclojure.c/release {:arities {1 "rt_c_release"}}
   'clojure.string/lower-case {:arities {1 "rt_str_lower"}}
   'clojure.string/capitalize {:arities {1 "rt_str_capitalize"}}
   'clojure.string/trim {:arities {1 "rt_str_trim"}}
   'clojure.string/triml {:arities {1 "rt_str_triml"}}
   'clojure.string/trimr {:arities {1 "rt_str_trimr"}}
   'clojure.string/trim-newline {:arities {1 "rt_str_trim_newline"}}
   'clojure.string/blank? {:arities {1 "rt_str_blank_p"}}
   'clojure.string/starts-with? {:arities {2 "rt_str_starts_with"}}
   'clojure.string/ends-with? {:arities {2 "rt_str_ends_with"}}
   'clojure.string/includes? {:arities {2 "rt_str_includes"}}
   'clojure.string/index-of {:arities {2 "rt_str_index_of2" 3 "rt_str_index_of3"}}
   'clojure.string/last-index-of {:arities {2 "rt_str_last_index_of"}}
   'clojure.string/join {:arities {1 "rt_str_join1" 2 "rt_str_join2"}}
   'clojure.string/split {:arities {2 "rt_str_split2" 3 "rt_str_split3"}}
   'clojure.string/split-lines {:arities {1 "rt_str_split_lines"}}
   'clojure.string/replace {:arities {3 "rt_str_replace"}}
   'clojure.string/replace-first {:arities {3 "rt_str_replace_first"}}
   'clojure.string/reverse {:arities {1 "rt_str_reverse"}}
   'clojure.string/escape {:arities {2 "rt_str_escape"}}

   ;; output / io
   'println {:arities {} :varargs "rt_println_n"}
   'print {:arities {} :varargs "rt_print_n"}
   'prn {:arities {} :varargs "rt_prn_n"}
   'pr {:arities {} :varargs "rt_pr_n"}
   'newline {:arities {0 "rt_newline()"}}
   'flush {:arities {0 "rt_flush()"}}
   'pr-str {:arities {} :varargs "rt_pr_str_n"}
   'prn-str {:arities {} :varargs "rt_prn_str_n"}
   'print-str {:arities {} :varargs "rt_print_str_n"}
   'println-str {:arities {} :varargs "rt_println_str_n"}
   'eprintln* {:arities {} :varargs "rt_print_err_n"}
   'push-out! {:arities {0 "rt_push_out()"}}
   ;; streams (io.c)
   'stdin* {:arities {0 "rt_stdin()"}}
   'open-file* {:arities {2 "rt_io_open"}}
   'fd-stream* {:arities {3 "rt_io_fd_stream" 5 "rt_io_fd_stream5"}}
   'stream-closed?* {:arities {1 "rt_io_closed_p"}}
   'bytes-input-stream* {:arities {3 "rt_io_bytes_in"}}
   'sink* {:arities {2 "rt_io_sink"}}
   'sink-bytes* {:arities {1 "rt_io_sink_bytes"}}
   'sink-size* {:arities {1 "rt_io_sink_size"}}
   'sink-reset!* {:arities {1 "rt_io_sink_reset"}}
   'string-reader* {:arities {1 "rt_io_string_reader"}}
   'string-writer* {:arities {0 "rt_io_sink(FIX(64), TRUE_V)"}}
   'reader* {:arities {2 "rt_io_reader"}}
   'writer* {:arities {2 "rt_io_writer"}}
   'buffered-stream* {:arities {1 "rt_io_buffered"}}
   'pushback-reader* {:arities {1 "rt_io_pushback"}}
   'fn-stream* {:arities {3 "rt_io_fn_stream"}}
   'stream-kind* {:arities {1 "rt_io_kind"}}
   'stream-fd* {:arities {1 "rt_io_fd"}}
   'read-byte* {:arities {1 "rt_io_read_byte"}}
   'read-bytes* {:arities {4 "rt_io_read"}}
   'write-byte* {:arities {2 "rt_io_write_byte"}}
   'write-bytes* {:arities {4 "rt_io_write"}}
   'available* {:arities {1 "rt_io_available"}}
   'flush* {:arities {1 "rt_io_flush"}}
   'close* {:arities {1 "rt_io_close"}}
   'read-char* {:arities {1 "rt_io_read_char"}}
   'unread-char* {:arities {2 "rt_io_unread_char"}}
   'read-line* {:arities {1 "rt_io_read_line"}}
   'write-str* {:arities {2 "rt_io_write_str"}}
   'file* {:arities {1 "rt_file_new"}}
   'write* {:arities {2 "rt_io_write_any" 4 "rt_io_write_any4"}}
   'read* {:arities {1 "rt_io_read_any" 4 "rt_io_read"}}
   'read-all-bytes* {:arities {1 "rt_io_read_all"}}
   'string-bytes* {:arities {1 "rt_str_get_bytes(%1, NIL)" 2 "rt_str_get_bytes"}}
   'bytes->string* {:arities {1 "rt_bytes_to_str(%1, NIL)" 2 "rt_bytes_to_str"}}
   'file?* {:arities {1 "rt_file_p"}}
   'file-path* {:arities {1 "rt_file_path"}}
   'pop-out! {:arities {0 "rt_pop_out()"}}
   'read-line {:arities {0 "rt_read_line()"}}
   'slurp {:arities {1 "rt_slurp"}}
   'spit {:arities {2 "rt_spit" 4 "(TRUTHY(rt_get2(rt_hash_map_n(2, (V[]){%3, %4}), rt_keyword(NULL, \"append\"))) ? rt_spit_append(%1, %2) : rt_spit(%1, %2))"}}
   'spit-append* {:arities {2 "rt_spit_append"}}
   'nano-time* {:arities {0 "rt_nano_time()"}}
   'command-line-args* {:arities {0 "rt_command_line()"}}})

(def static-fields
  "Java static fields usable as values."
  {'Math/PI Math/PI
   'Math/E Math/E
   'Long/MAX_VALUE Long/MAX_VALUE
   'Long/MIN_VALUE Long/MIN_VALUE
   'Integer/MAX_VALUE (long Integer/MAX_VALUE)
   'Integer/MIN_VALUE (long Integer/MIN_VALUE)
   'Double/MAX_VALUE Double/MAX_VALUE
   'Double/MIN_VALUE Double/MIN_VALUE
   'Double/POSITIVE_INFINITY Double/POSITIVE_INFINITY
   'Double/NEGATIVE_INFINITY Double/NEGATIVE_INFINITY
   'Double/NaN Double/NaN
   'Pattern/UNIX_LINES 1
   'Pattern/CASE_INSENSITIVE 2
   'Pattern/COMMENTS 4
   'Pattern/MULTILINE 8
   'Pattern/LITERAL 16
   'Pattern/DOTALL 32
   'Pattern/UNICODE_CASE 64
   'Pattern/CANON_EQ 128
   'Pattern/UNICODE_CHARACTER_CLASS 256})

(def methods
  "Java instance methods, mapped to the clojure function that implements them
  (the target object becomes the first argument)."
  {'.toUpperCase 'clojure.string/upper-case
   '.getMostSignificantBits 'uuid-msb*
   '.getLeastSignificantBits 'uuid-lsb*
   '.toLowerCase 'clojure.string/lower-case
   '.trim 'clojure.string/trim
   '.length 'count
   '.charAt 'nth
   '.substring 'subs
   '.indexOf 'clojure.string/index-of
   '.lastIndexOf 'clojure.string/last-index-of
   '.contains 'clojure.string/includes?
   '.startsWith 'clojure.string/starts-with?
   '.endsWith 'clojure.string/ends-with?
   '.isEmpty 'empty?
   '.equals '=
   '.toString 'str
   '.hashCode 'hash
   '.getMessage 'ex-message
   '.getCause 'ex-cause
   '.getData 'ex-data
   '.split 'method-split*
   '.matcher 're-matcher
   '.find 'matcher-find*
   '.group 'matcher-group*
   '.end 'matcher-end*
   '.matches 'method-matches*
   '.lookingAt 'matcher-looking-at*
   '.groupCount 'matcher-group-count*
   '.region 'matcher-region*
   '.regionStart 'matcher-region-start*
   '.regionEnd 'matcher-region-end*
   '.pattern 'method-pattern*
   '.flags 'pattern-flags*
   '.replaceAll 'method-replace-all*
   '.replaceFirst 'method-replace-first*
   '.replace 'clojure.string/replace
   '.concat 'str
   '.getName 'name
   '.deref 'deref
   '.start 'method-start*
   '.join 'thread-join*
   '.isAlive 'thread-alive?*
   '.setDaemon 'thread-set-daemon*
   '.interrupt 'thread-interrupt*
   '.isInterrupted 'thread-interrupted?*
   '.getId 'thread-id*
   '.threadId 'thread-id*
   '.isDaemon 'thread-daemon?*
   '.availableProcessors 'available-processors*
   '.reset 'method-reset*
   '.append 'sb-append*
   '.close 'close*
   '.write 'write*
   '.read 'read*
   '.readAllBytes 'read-all-bytes*
   '.getBytes 'string-bytes*
   '.toByteArray 'sink-bytes*
   '.flush 'flush*
   '.readLine 'read-line*
   '.wait 'monitor-wait*
   '.notify 'monitor-notify*
   '.notifyAll 'monitor-notify-all*
   '.setLength 'sb-set-length*
   '.get 'get
   '.count 'count
   '.nth 'nth
   '.seq 'seq
   '.first 'first
   '.next 'next
   '.more 'rest
   '.intValue 'long
   '.longValue 'long
   '.doubleValue 'double})

(def exception-classes
  {"Exception" "java.lang.Exception"
   "RuntimeException" "java.lang.RuntimeException"
   "IllegalArgumentException" "java.lang.IllegalArgumentException"
   "IllegalStateException" "java.lang.IllegalStateException"
   "ArithmeticException" "java.lang.ArithmeticException"
   "UnsupportedOperationException" "java.lang.UnsupportedOperationException"
   "IndexOutOfBoundsException" "java.lang.IndexOutOfBoundsException"
   "NullPointerException" "java.lang.NullPointerException"
   "ClassCastException" "java.lang.ClassCastException"
   "NumberFormatException" "java.lang.NumberFormatException"
   "Throwable" "java.lang.Throwable"
   "Error" "java.lang.Error"
   "AssertionError" "java.lang.AssertionError"
   "StackOverflowError" "java.lang.StackOverflowError"
   "IOException" "java.io.IOException"
   "FileNotFoundException" "java.io.FileNotFoundException"
   "ExceptionInfo" "clojure.lang.ExceptionInfo"})
