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
   '+' {:arities {2 "rt_add_p"} :varargs "rt_add_p_n" :fold "rt_add_p"}
   '-' {:arities {1 "rt_neg_p_" 2 "rt_sub_p"} :varargs "rt_sub_p_n" :fold "rt_sub_p"}
   '*' {:arities {2 "rt_mul_p"} :varargs "rt_mul_p_n" :fold "rt_mul_p"}
   'unchecked-add {:arities {2 "rt_wrap_add(%1, %2)"}}
   'unchecked-subtract {:arities {2 "rt_wrap_sub(%1, %2)"}}
   'unchecked-multiply {:arities {2 "rt_wrap_mul(%1, %2)"}}
   'unchecked-inc {:arities {1 "rt_wrap_add(%1, FIX(1))"}}
   'unchecked-dec {:arities {1 "rt_wrap_sub(%1, FIX(1))"}}
   'unchecked-negate {:arities {1 "rt_wrap_sub(FIX(0), %1)"}}
   ;; on ints: wrap around at 32 bits
   'unchecked-add-int {:arities {2 "rt_unchecked_int(rt_wrap_add(%1, %2))"}}
   'unchecked-subtract-int {:arities {2 "rt_unchecked_int(rt_wrap_sub(%1, %2))"}}
   'unchecked-multiply-int {:arities {2 "rt_unchecked_int(rt_wrap_mul(%1, %2))"}}
   'unchecked-inc-int {:arities {1 "rt_unchecked_int(rt_wrap_add(%1, FIX(1)))"}}
   'unchecked-dec-int {:arities {1 "rt_unchecked_int(rt_wrap_sub(%1, FIX(1)))"}}
   'unchecked-negate-int {:arities {1 "rt_unchecked_int(rt_wrap_sub(FIX(0), %1))"}}
   'inc {:arities {1 "rt_inc"}}
   'dec {:arities {1 "rt_dec"}}
   'inc' {:arities {1 "rt_add_p(%1, FIX(1))"}}
   'dec' {:arities {1 "rt_sub_p(%1, FIX(1))"}}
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
   'int? {:arities {1 "rt_int_p"}}
   'nat-int? {:arities {1 "BOOL(rt_type(%1) == T_LONG && rt_numcmp(%1, FIX(0)) >= 0)"}}
   'pos-int? {:arities {1 "BOOL(rt_type(%1) == T_LONG && rt_numcmp(%1, FIX(0)) > 0)"}}
   'neg-int? {:arities {1 "BOOL(rt_type(%1) == T_LONG && rt_numcmp(%1, FIX(0)) < 0)"}}
   'double? {:arities {1 "rt_double_p"}}
   'float? {:arities {1 "rt_double_p"}}
   'ratio? {:arities {1 "rt_ratio_p"}}
   'list-files* {:arities {1 "rt_file_list"}}
   'rational? {:arities {1 "rt_rational_p"}}
   'NaN? {:arities {1 "rt_nan_p"}}
   'long {:arities {1 "rt_cast_long"}}
   'int {:arities {1 "rt_cast_int"}}
   'short {:arities {1 "rt_cast_short"}}
   'byte {:arities {1 "rt_cast_byte"}}
   'bigint {:arities {1 "rt_bigint"}}
   'biginteger {:arities {1 "rt_biginteger"}}
   'bigdec {:arities {1 "rt_bigdec"}}
   'rationalize {:arities {1 "rt_rationalize"}}
   'decimal? {:arities {1 "rt_decimal_p"}}
   'bigint?* {:arities {1 "rt_big_p(FIX(BIG_INT), %1)"}}
   'biginteger?* {:arities {1 "rt_big_p(FIX(BIG_JAVA), %1)"}}
   'new-decimal* {:arities {1 "rt_new_decimal(%1, NIL)" 2 "rt_new_decimal"}}
   'new-biginteger* {:arities {1 "rt_new_biginteger(%1, NIL)" 2 "rt_new_biginteger"}}
   'BigDecimal/valueOf {:arities {1 "rt_decimal_value_of(%1, NIL)" 2 "rt_decimal_value_of"}}
   'BigInteger/valueOf {:arities {1 "rt_biginteger"}}
   ;; BigInteger's and BigDecimal's methods
   'num-add* {:arities {2 "rt_bn(BN_ADD, %1, %2, NIL, NIL)" 3 "rt_bn(BN_ADD, %1, %2, %3, NIL)"}}
   'num-subtract* {:arities {2 "rt_bn(BN_SUB, %1, %2, NIL, NIL)" 3 "rt_bn(BN_SUB, %1, %2, %3, NIL)"}}
   'num-multiply* {:arities {2 "rt_bn(BN_MUL, %1, %2, NIL, NIL)" 3 "rt_bn(BN_MUL, %1, %2, %3, NIL)"}}
   'num-divide* {:arities {2 "rt_bn(BN_DIV, %1, %2, NIL, NIL)" 3 "rt_bn(BN_DIV, %1, %2, %3, NIL)" 4 "rt_bn(BN_DIV, %1, %2, %3, %4)"}}
   'num-remainder* {:arities {2 "rt_bn(BN_REM, %1, %2, NIL, NIL)" 3 "rt_bn(BN_REM, %1, %2, %3, NIL)"}}
   'num-divide-integral* {:arities {2 "rt_bn(BN_QUOT, %1, %2, NIL, NIL)" 3 "rt_bn(BN_QUOT, %1, %2, %3, NIL)"}}
   'num-mod* {:arities {2 "rt_bn(BN_MOD, %1, %2, NIL, NIL)"}}
   'num-gcd* {:arities {2 "rt_bn(BN_GCD, %1, %2, NIL, NIL)"}}
   'num-and* {:arities {2 "rt_bn(BN_AND, %1, %2, NIL, NIL)"}}
   'num-or* {:arities {2 "rt_bn(BN_OR, %1, %2, NIL, NIL)"}}
   'num-xor* {:arities {2 "rt_bn(BN_XOR, %1, %2, NIL, NIL)"}}
   'num-not* {:arities {1 "rt_bn(BN_NOT, %1, NIL, NIL, NIL)"}}
   'num-mod-pow* {:arities {3 "rt_bn(BN_MODPOW, %1, %2, %3, NIL)"}}
   'num-mod-inverse* {:arities {2 "rt_bn(BN_MODINV, %1, %2, NIL, NIL)"}}
   'num-shift-left* {:arities {2 "rt_bn(BN_SHL, %1, %2, NIL, NIL)"}}
   'num-shift-right* {:arities {2 "rt_bn(BN_SHR, %1, %2, NIL, NIL)"}}
   'num-bit-length* {:arities {1 "rt_bn(BN_BITLEN, %1, NIL, NIL, NIL)"}}
   'num-bit-count* {:arities {1 "rt_bn(BN_BITCOUNT, %1, NIL, NIL, NIL)"}}
   'num-test-bit* {:arities {2 "rt_bn(BN_TESTBIT, %1, %2, NIL, NIL)"}}
   'num-pow* {:arities {2 "rt_bn(BN_POW, %1, %2, NIL, NIL)"}}
   'num-negate* {:arities {1 "rt_bn(BN_NEG, %1, NIL, NIL, NIL)"}}
   'num-abs* {:arities {1 "rt_bn(BN_ABS, %1, NIL, NIL, NIL)"}}
   'num-signum* {:arities {1 "rt_bn(BN_SIGNUM, %1, NIL, NIL, NIL)"}}
   'num-scale* {:arities {1 "rt_bn(BN_SCALE, %1, NIL, NIL, NIL)"}}
   'num-precision* {:arities {1 "rt_bn(BN_PRECISION, %1, NIL, NIL, NIL)"}}
   'num-unscaled* {:arities {1 "rt_bn(BN_UNSCALED, %1, NIL, NIL, NIL)"}}
   'num-set-scale* {:arities {2 "rt_bn(BN_SETSCALE, %1, %2, NIL, NIL)" 3 "rt_bn(BN_SETSCALE, %1, %2, %3, NIL)"}}
   'num-strip-zeros* {:arities {1 "rt_bn(BN_STRIP, %1, NIL, NIL, NIL)"}}
   'num-plain-string* {:arities {1 "rt_bn(BN_PLAIN, %1, NIL, NIL, NIL)"}}
   'num-point-left* {:arities {2 "rt_bn(BN_POINTLEFT, %1, %2, NIL, NIL)"}}
   'num-point-right* {:arities {2 "rt_bn(BN_POINTRIGHT, %1, %2, NIL, NIL)"}}
   'num-scale-ten* {:arities {2 "rt_bn(BN_SCALE10, %1, %2, NIL, NIL)"}}
   'num-round* {:arities {2 "rt_bn(BN_ROUND, %1, %2, NIL, NIL)"}}
   'num-to-biginteger* {:arities {1 "rt_bn(BN_TOBIG, %1, NIL, NIL, NIL)"}}
   ;; (.toString x), (.toString biginteger radix)
   'method-to-string* {:arities {1 "rt_str_n(1, (V[]){%1})" 2 "rt_bn(BN_TEXT, %1, %2, NIL, NIL)"}}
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
   'StrictMath/log {:arities {1 "rt_strict_log"}}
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
   'Math/sinh {:arities {1 "rt_math2(FIX(0), %1)"}}
   'Math/cosh {:arities {1 "rt_math2(FIX(1), %1)"}}
   'Math/tanh {:arities {1 "rt_math2(FIX(2), %1)"}}
   'Math/toRadians {:arities {1 "rt_math2(FIX(3), %1)"}}
   'Math/toDegrees {:arities {1 "rt_math2(FIX(4), %1)"}}
   'Math/nextUp {:arities {1 "rt_math2(FIX(5), %1)"}}
   'Math/nextDown {:arities {1 "rt_math2(FIX(6), %1)"}}
   'Math/ulp {:arities {1 "rt_math2(FIX(7), %1)"}}
   'Math/hypot {:arities {2 "rt_math_hypot"}}
   'Math/scalb {:arities {2 "rt_math_scalb"}}
   'Math/getExponent {:arities {1 "rt_math_exponent"}}
   'Double/isInfinite {:arities {1 "rt_infinite_p"}}
   'Double/isFinite {:arities {1 "rt_finite_p"}}
   'Double/doubleToLongBits {:arities {1 "rt_double_bits"}}
   'Double/longBitsToDouble {:arities {1 "rt_bits_double"}}
   'Float/floatToIntBits {:arities {1 "rt_float_bits"}}
   'Float/intBitsToFloat {:arities {1 "rt_bits_float"}}
   'Long/compare {:arities {2 "rt_long_compare"}}
   'Integer/compare {:arities {2 "rt_long_compare"}}
   'Long/numberOfLeadingZeros {:arities {1 "rt_int_bits(FIX(0), FIX(64), %1)"}}
   'Long/numberOfTrailingZeros {:arities {1 "rt_int_bits(FIX(1), FIX(64), %1)"}}
   'Long/bitCount {:arities {1 "rt_int_bits(FIX(2), FIX(64), %1)"}}
   'Long/toHexString {:arities {1 "rt_int_digits(FIX(4), FIX(64), %1)"}}
   'Long/toOctalString {:arities {1 "rt_int_digits(FIX(3), FIX(64), %1)"}}
   'Long/toBinaryString {:arities {1 "rt_int_digits(FIX(1), FIX(64), %1)"}}
   'Integer/numberOfLeadingZeros {:arities {1 "rt_int_bits(FIX(0), FIX(32), %1)"}}
   'Integer/numberOfTrailingZeros {:arities {1 "rt_int_bits(FIX(1), FIX(32), %1)"}}
   'Integer/bitCount {:arities {1 "rt_int_bits(FIX(2), FIX(32), %1)"}}
   'Integer/toHexString {:arities {1 "rt_int_digits(FIX(4), FIX(32), %1)"}}
   'Integer/toOctalString {:arities {1 "rt_int_digits(FIX(3), FIX(32), %1)"}}
   'Integer/toBinaryString {:arities {1 "rt_int_digits(FIX(1), FIX(32), %1)"}}
   'Character/getType {:arities {1 "rt_char_type"}}
   'Character/isSpaceChar {:arities {1 "rt_char_space_p"}}
   'Character/isISOControl {:arities {1 "rt_char_control_p"}}
   'Character/digit {:arities {2 "rt_char_digit"}}
   ;; (bytes-get* b i n little?), (bytes-put* b i n little? x): n-byte integers
   'bytes-get* {:arities {4 "rt_bytes_get"}}
   'bytes-put* {:arities {5 "rt_bytes_put"}}
   'utf8-error* {:arities {1 "rt_utf8_error"}}
   'code-point->string* {:arities {1 "rt_code_point_str"}}
   'region-matches* {:arities {5 "rt_str_region_matches"}}
   'chars->string* {:arities {3 "rt_chars_str"}}
   'System/identityHashCode {:arities {1 "rt_identity_hash"}}
   'base64-encode* {:arities {3 "rt_base64_encode"}}
   'base64-decode* {:arities {2 "rt_base64_decode"}}
   'Long/parseLong {:arities {1 "rt_parse_radix(%1, FIX(10), FIX(64))" 2 "rt_parse_radix(%1, %2, FIX(64))"}}
   'Integer/parseInt {:arities {1 "rt_parse_radix(%1, FIX(10), FIX(32))" 2 "rt_parse_radix(%1, %2, FIX(32))"}}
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
   'Character/toUpperCase {:arities {1 "rt_char_case(%1, TRUE_V)"}}
   'Character/toLowerCase {:arities {1 "rt_char_case(%1, FALSE_V)"}}
   'String/valueOf {:arities {1 "rt_str_n(1, (V[]){%1})"}}
   'System/currentTimeMillis {:arities {0 "rt_current_time_millis()"}}
   'System/nanoTime {:arities {0 "rt_nano_time()"}}
   'System/exit {:arities {1 "rt_system_exit"}}
   'System/getenv {:arities {0 "rt_getenv_all()" 1 "rt_getenv"}}
   'system-property* {:arities {1 "rt_system_property"}}
   'add-shutdown-hook* {:arities {1 "rt_add_shutdown_hook"}}
   'remove-shutdown-hook* {:arities {1 "rt_remove_shutdown_hook"}}
   'start-time-ms* {:arities {0 "rt_start_time_ms()"}}
   'heap-stats* {:arities {1 "rt_heap_stats"}}
   'Thread/sleep {:arities {1 "rt_sleep" 2 "rt_sleep2"}}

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
   'reversible? {:arities {1 "rt_reversible_p"}}
   'sorted? {:arities {1 "rt_sorted_p"}}
   'indexed? {:arities {1 "rt_indexed_p"}}
   'class? {:arities {1 "rt_class_p"}}
   'exception-class?* {:arities {1 "rt_exc_class_p"}}
   'meta {:arities {1 "rt_meta"}}
   'with-meta {:arities {2 "rt_with_meta"}}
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
   'nth {:arities {2 "rt_nth_fast" 3 "rt_nth3"}}
   'empty? {:arities {1 "rt_empty_p"}}
   'not-empty {:arities {1 "rt_not_empty"}}
   'conj {:arities {0 "rt_conj_n(0, NULL)" 1 "rt_conj1" 2 "rt_conj"} :varargs "rt_conj_n" :fold "rt_conj"}
   'list {:arities {} :varargs "rt_list_n"}
   'vector {:arities {} :varargs "rt_vector_n"}
   'vec {:arities {1 "rt_vec"}}
   'hash-map {:arities {} :varargs "rt_hash_map_fn"}
   'array-map {:arities {} :varargs "rt_array_map_n"}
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
   'transient {:arities {1 "rt_transient"}}
   'transient?* {:arities {1 "rt_transient_p"}}
   'editable?* {:arities {1 "rt_editable_p"}}
   'persistent! {:arities {1 "rt_persistent"}}
   'conj! {:arities {0 "rt_transient(rt_vec_from_array(0, NULL))" 1 "rt_conj_b1" 2 "rt_conj_b"}}
   'assoc! {:arities {3 "rt_assoc_b"} :varargs "rt_assoc_b_n"}
   'dissoc! {:arities {2 "rt_dissoc_b"} :varargs "rt_dissoc_b_n" :fold "rt_dissoc_b"}
   'disj! {:arities {1 "%1" 2 "rt_disj_b"} :varargs "rt_disj_b_n" :fold "rt_disj_b"}
   'pop! {:arities {1 "rt_pop_b"}}
   'subvec {:arities {2 "rt_subvec2" 3 "rt_subvec3"}}
   'empty {:arities {1 "rt_empty"}}
   'rseq {:arities {1 "rt_rseq"}}
   'sort {:arities {1 "rt_sort1" 2 "rt_sort2"}}
   'shuffle {:arities {1 "rt_shuffle"}}
   'apply {:arities {} :varargs "rt_apply_n"}
   'lazy-seq* {:arities {1 "rt_make_lazy"}}
   'chunked-seq? {:arities {1 "rt_chunked_seq_p"}}
   'chunk-first {:arities {1 "rt_chunk_first"}}
   'chunk-rest {:arities {1 "rt_chunk_rest"}}
   'chunk-next {:arities {1 "rt_chunk_next"}}
   'chunk-buffer {:arities {1 "rt_chunk_buffer"}}
   'chunk-append {:arities {2 "rt_chunk_append"}}
   'chunk {:arities {1 "rt_chunk"}}
   'chunk-cons {:arities {2 "rt_chunk_cons"}}
   'range-chunk* {:arities {3 "rt_range_chunk"}}
   'chunk-nth* {:arities {2 "rt_chunk_nth"}}
   'delay? {:arities {1 "BOOL(rt_type(%1) == T_DELAY)"}}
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
   'into-array {:arities {1 "rt_into_array" 2 "rt_into_array(%2)"}}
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
   'map-entry? {:arities {1 "rt_map_entry_p"}}

   ;; atoms
   'atom {:arities {1 "rt_atom"}}
   'reset! {:arities {2 "rt_reset"}}
   'swap! {:arities {} :varargs "rt_swap_n"}
   'swap-vals! {:arities {} :varargs "rt_swap_vals_n"}
   'reset-vals! {:arities {2 "rt_reset_vals"}}
   'compare-and-set! {:arities {3 "rt_cas"}}
   'set-validator! {:arities {2 "rt_set_validator"}}
   'add-watch {:arities {3 "rt_add_watch"}}
   'remove-watch {:arities {2 "rt_remove_watch"}}
   'volatile! {:arities {1 "rt_volatile"}}
   'vreset! {:arities {2 "rt_vreset"}}
   'atom? {:arities {1 "rt_atom_p"}}
   'volatile? {:arities {1 "rt_volatile_p"}}
   'var? {:arities {1 "rt_var_p"}}
   'var-get {:arities {1 "rt_deref"}}

   ;; records, types and protocols (proto.c)
   'make-type* {:arities {3 "rt_make_type"}}
   'new* {:arities {} :varargs "rt_new_n"}
   'map->record* {:arities {2 "rt_map_to_record"}}
   'record? {:arities {1 "rt_record_p"}}
   'class-instance?* {:arities {2 "rt_class_instance_p"}}
   'instance-of* {:arities {2 "rt_instance_of"}}
   'field* {:arities {2 "rt_field"}}
   'reify* {:arities {3 "rt_reify"}}
   'reify-type* {:arities {2 "rt_reify_type"}}
   'implement* {:arities {3 "rt_implement"}}
   'field-at* {:arities {2 "rt_field_at"}}
   'set-field-at* {:arities {3 "rt_set_field_at"}}
   'has-imethod?* {:arities {2 "rt_has_imethod_p"}}
   'local-var* {:arities {1 "rt_local_var"}}
   'find-var* {:arities {1 "rt_find_var"}}
   'ns-publics* {:arities {1 "rt_ns_publics"}}
   'all-ns* {:arities {0 "rt_all_ns()"}}
   'set-field* {:arities {3 "rt_set_field"}}
   'var-set-root* {:arities {2 "rt_var_set_root"}}
   'var-thread-bound?* {:arities {1 "rt_var_thread_bound_p"}}
   'var-sym* {:arities {1 "rt_var_sym"}}
   'coll-hash* {:arities {1 "rt_coll_hash"}}
   'equals* {:arities {2 "rt_host_equals"}}
   'map-equiv* {:arities {2 "BOOL(rt_map_equiv(%1, %2))"}}
   'set-equiv* {:arities {2 "BOOL(rt_set_equiv(%1, %2))"}}
   'hash-ordered-coll {:arities {1 "rt_hash_ordered"}}
   'hash-unordered-coll {:arities {1 "rt_hash_unordered"}}
   'mix-collection-hash {:arities {2 "rt_mix_collection_hash"}}
   'hash-combine {:arities {2 "rt_hash_combine"}}
   'java-hash* {:arities {1 "rt_java_hash"}}
   'tnode* {:arities {4 "rt_tnode"}}
   'tn-k* {:arities {1 "(((Array *)(%1))->items[0])"}}
   'tn-v* {:arities {1 "(((Array *)(%1))->items[1])"}}
   'tn-l* {:arities {1 "(((Array *)(%1))->items[2])"}}
   'tn-r* {:arities {1 "(((Array *)(%1))->items[3])"}}
   'tn-h* {:arities {1 "rt_tn_h(%1)"}}
   'next-method* {:arities {1 "rt_next_method"}}
   'imethod-call* {:arities {3 "rt_imethod_call"}}
   'sorted-seq* {:arities {2 "rt_sorted_seq"}}
   'sorted-seq-from* {:arities {3 "rt_sorted_seq_from"}}
   'sorted-entry-key* {:arities {2 "rt_sorted_entry_key"}}
   'sorted-comparator* {:arities {1 "rt_sorted_comparator"}}
   'make-protocol* {:arities {2 "rt_make_protocol"}}
   'extend* {:arities {3 "rt_extend"}}
   'protocol-fn* {:arities {3 "rt_protocol_fn"}}
   'satisfies? {:arities {2 "rt_satisfies_p"}}
   'extends?* {:arities {2 "rt_extends_p"}}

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
   'monitor-held?* {:arities {1 "rt_monitor_held_p"}}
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
   'exception-fields* {:arities {1 "rt_exc_fields"}}
   'set-exception-fields!* {:arities {2 "rt_set_exc_fields"}}
   'exception-class* {:arities {1 "rt_exc_class"}}
   'exception-trace* {:arities {1 "rt_exc_trace"}}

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
   'print-table* {:arities {1 "rt_print_table"}}
   'print-method* {:arities {2 "rt_print_method"}}
   'print-builtin* {:arities {2 "rt_print_builtin"}}
   'edn-read-string* {:arities {2 "rt_edn_read_string"}}
   'edn-read* {:arities {2 "rt_edn_read"}}
   'inst-new* {:arities {0 "rt_inst(rt_current_time_millis())" 1 "rt_inst"}}
   'inst-pr* {:arities {1 "rt_inst_pr"}}
   'inst-str* {:arities {1 "rt_inst_str"}}
   'host-object* {:arities {2 "rt_hobj_new"}}
   'host-class* {:arities {1 "rt_hobj_class"}}
   'host-payload* {:arities {1 "rt_hobj_payload"}}
   'host-reset!* {:arities {2 "rt_hobj_reset"}}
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
   'crypto-blowfish-key* {:arities {1 "rt_crypto_blowfish_key"}}
   'crypto-blowfish* {:arities {3 "rt_crypto_blowfish"}}
   'crypto-modpow* {:arities {3 "rt_crypto_modpow"}}
   'crypto-prime* {:arities {1 "rt_crypto_prime"}}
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
   'cclojure.c/handle {:arities {1 "rt_c_handle"}}
   'cclojure.c/handle-value {:arities {1 "rt_c_handle_value"}}
   'cclojure.c/handle? {:arities {1 "rt_c_handle_p"}}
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
   'last-index-of-2* {:arities {2 "rt_str_last_index_of"}}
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
   'read* {:arities {1 "rt_io_read_any" 2 "rt_io_read2" 4 "rt_io_read"}}
   'read-all-bytes* {:arities {1 "rt_io_read_all"}}
   'string-bytes* {:arities {1 "rt_str_get_bytes(%1, NIL)" 2 "rt_str_get_bytes"}}
   'bytes->string* {:arities {1 "rt_bytes_to_str(%1, NIL)" 2 "rt_bytes_to_str"}}
   'file?* {:arities {1 "rt_file_p"}}
   'file-path* {:arities {1 "rt_file_path"}}
   'file-stat* {:arities {2 "rt_file_stat"}}
   'file-set-modified* {:arities {2 "rt_file_set_modified"}}
   'file-change* {:arities {2 "rt_file_change"}}
   'file-rename* {:arities {2 "rt_file_rename"}}
   'file-real* {:arities {1 "rt_file_real"}}
   'file-temp* {:arities {4 "rt_file_temp"}}
   'file-delete-on-exit* {:arities {1 "rt_file_delete_on_exit"}}
   'raf-open* {:arities {2 "rt_raf_open"}}
   'raf-seek* {:arities {2 "rt_raf_seek"}}
   'raf-pointer* {:arities {1 "rt_raf_pointer"}}
   'method-set-length* {:arities {2 "rt_method_set_length"}}
   'exe-dir* {:arities {0 "rt_exe_dir()"}}
   'sh* {:arities {4 "rt_sh"}}
   'method-length* {:arities {1 "rt_method_length"}}
   'pop-out! {:arities {0 "rt_pop_out()"}}
   'read-line {:arities {0 "rt_read_line()"}}
   'slurp* {:arities {1 "rt_slurp"}}
   'spit* {:arities {2 "rt_spit"}}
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
   ;; the classes of the primitive types, as (class x) would name them
   'Integer/TYPE 'int 'Long/TYPE 'long 'Byte/TYPE 'byte 'Short/TYPE 'short 'Float/TYPE 'float
   'Double/TYPE 'double 'Boolean/TYPE 'boolean 'Character/TYPE 'char 'Void/TYPE 'void
   'Integer/MIN_VALUE (long Integer/MIN_VALUE)
   'Double/MAX_VALUE Double/MAX_VALUE
   'Double/MIN_VALUE Double/MIN_VALUE
   'Double/POSITIVE_INFINITY Double/POSITIVE_INFINITY
   'Double/NEGATIVE_INFINITY Double/NEGATIVE_INFINITY
   'Double/NaN Double/NaN
   'Double/MIN_NORMAL Double/MIN_NORMAL
   'File/separator "/"
   'File/pathSeparator ":"
   'BigDecimal/ZERO 0M
   'BigDecimal/ONE 1M
   'BigDecimal/TEN 10M
   'BigInteger/ZERO (biginteger 0)
   'BigInteger/ONE (biginteger 1)
   'BigInteger/TWO (biginteger 2)
   'BigInteger/TEN (biginteger 10)
   ;; a RoundingMode is a symbol, a MathContext [precision mode]
   'RoundingMode/UP 'UP
   'RoundingMode/DOWN 'DOWN
   'RoundingMode/CEILING 'CEILING
   'RoundingMode/FLOOR 'FLOOR
   'RoundingMode/HALF_UP 'HALF_UP
   'RoundingMode/HALF_DOWN 'HALF_DOWN
   'RoundingMode/HALF_EVEN 'HALF_EVEN
   'RoundingMode/UNNECESSARY 'UNNECESSARY
   'MathContext/UNLIMITED '[0 HALF_UP]
   'MathContext/DECIMAL32 '[7 HALF_EVEN]
   'MathContext/DECIMAL64 '[16 HALF_EVEN]
   'MathContext/DECIMAL128 '[34 HALF_EVEN]
   'Pattern/UNIX_LINES 1
   'Pattern/CASE_INSENSITIVE 2
   'Pattern/COMMENTS 4
   'Pattern/MULTILINE 8
   'Pattern/LITERAL 16
   'Pattern/DOTALL 32
   'Pattern/UNICODE_CASE 64
   'Pattern/CANON_EQ 128
   'Pattern/UNICODE_CHARACTER_CLASS 256})

(def static-fns
  "Java static methods that are functions of the prelude."
  {'System/getProperty 'get-property*
   'Character/valueOf 'identity
   'Integer/toString 'long-to-string*
   'Long/toString 'long-to-string*
   'System/console 'system-console*
   'clojure.lang.RT/aset 'aset
   'clojure.lang.Numbers/unchecked_inc 'unchecked-inc
   'clojure.lang.Numbers/unchecked_dec 'unchecked-dec
   'File/createTempFile 'create-temp-file*
   'Files/createTempDirectory 'create-temp-dir*
   'Files/readAllBytes 'read-file-bytes*
   'Thread/startVirtualThread 'start-virtual-thread*})

(def methods
  "Java instance methods, mapped to the clojure function that implements them
  (the target object becomes the first argument)."
  {'.toUpperCase 'upper-case-in*
   '.getMostSignificantBits 'uuid-msb*
   '.getLeastSignificantBits 'uuid-lsb*
   '.toLowerCase 'lower-case-in*
   '.equalsIgnoreCase 'equals-ignore-case*
   '.trim 'clojure.string/trim
   '.length 'method-length*
   '.exists 'file-exists?*
   '.isFile 'file-file?*
   '.isDirectory 'file-directory?*
   '.isAbsolute 'file-absolute?*
   '.canRead 'file-readable?*
   '.canWrite 'file-writable?*
   '.canExecute 'file-executable?*
   '.lastModified 'file-modified*
   '.setLastModified 'file-set-modified*
   '.delete 'file-delete*
   '.deleteOnExit 'file-delete-on-exit*
   '.mkdir 'file-mkdir*
   '.mkdirs 'file-mkdirs*
   '.createNewFile 'file-create*
   '.renameTo 'file-rename*
   '.list 'file-names*
   '.listFiles 'file-children*
   '.getPath 'file-path*
   '.getParent 'file-parent*
   '.getParentFile 'file-parent-file*
   '.getAbsolutePath 'file-absolute-path*
   '.getAbsoluteFile 'file-absolute*
   '.getCanonicalPath 'file-canonical-path*
   '.getCanonicalFile 'file-canonical*
   '.toFile 'identity
   '.toPath 'identity
   '.charAt 'nth
   '.substring 'subs
   '.indexOf 'method-index-of*
   '.lastIndexOf 'method-last-index-of*
   '.contains 'clojure.string/includes?
   '.startsWith 'method-starts-with*
   '.endsWith 'method-ends-with*
   '.isEmpty 'empty?
   '.equals '=
   '.toString 'method-to-string*
   '.hashCode 'java-hash*
   '.getMessage 'ex-message
   '.getCause 'ex-cause
   '.getStackTrace 'stack-trace*
   '.relativize 'file-relativize*
   '.readPassword 'console-read-password*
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
   '.getTime 'inst-ms
   '.setDaemon 'thread-set-daemon*
   '.interrupt 'thread-interrupt*
   '.isInterrupted 'thread-interrupted?*
   '.getId 'thread-id*
   '.threadId 'thread-id*
   '.isDaemon 'thread-daemon?*
   '.availableProcessors 'available-processors*
   '.addShutdownHook 'runtime-add-hook*
   '.removeShutdownHook 'runtime-remove-hook*
   '.reset 'method-reset*
   '.append 'sb-append*
   '.close 'close*
   '.write 'write*
   '.read 'read*
   '.readAllBytes 'read-all-bytes*
   '.getBytes 'string-bytes*
   '.toByteArray 'sink-bytes*
   '.size 'method-size*
   '.flush 'flush*
   '.readLine 'read-line*
   '.wait 'monitor-wait*
   '.notify 'monitor-notify*
   '.notifyAll 'monitor-notify-all*
   '.setLength 'method-set-length*
   '.deleteCharAt 'sb-delete-char-at*
   '.println 'writer-println*
   '.get 'get
   '.count 'count
   '.nth 'nth
   '.seq 'seq
   '.first 'first
   '.next 'next-method*
   '.more 'rest
   '.intValue 'unchecked-int
   '.longValue 'unchecked-long
   '.doubleValue 'double
   '.add 'num-add*
   '.subtract 'num-subtract*
   '.multiply 'num-multiply*
   '.divide 'num-divide*
   '.remainder 'num-remainder*
   '.divideToIntegralValue 'num-divide-integral*
   '.mod 'num-mod*
   '.gcd 'num-gcd*
   '.and 'num-and*
   '.or 'num-or*
   '.xor 'num-xor*
   '.not 'num-not*
   '.modPow 'num-mod-pow*
   '.modInverse 'num-mod-inverse*
   '.shiftLeft 'num-shift-left*
   '.shiftRight 'num-shift-right*
   '.bitLength 'num-bit-length*
   '.bitCount 'num-bit-count*
   '.testBit 'num-test-bit*
   '.pow 'num-pow*
   '.negate 'num-negate*
   '.abs 'num-abs*
   '.signum 'num-signum*
   '.scale 'num-scale*
   '.precision 'num-precision*
   '.unscaledValue 'num-unscaled*
   '.setScale 'num-set-scale*
   '.stripTrailingZeros 'num-strip-zeros*
   '.toPlainString 'num-plain-string*
   '.movePointLeft 'num-point-left*
   '.movePointRight 'num-point-right*
   '.scaleByPowerOfTen 'num-scale-ten*
   '.round 'num-round*
   '.toBigInteger 'num-to-biginteger*
   '.divideAndRemainder 'num-divide-and-remainder*
   '.toBigIntegerExact 'num-to-biginteger-exact*
   '.longValueExact 'num-long-value-exact*
   '.intValueExact 'num-int-value-exact*
   '.getSimpleName 'class-simple-name*
   '.toCharArray 'char-array
   '.compareTo 'compare})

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
