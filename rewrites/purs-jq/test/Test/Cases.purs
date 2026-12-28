module Test.Cases
  ( Expect(..)
  , TestCase
  , ok
  , okMany
  , expectErr
  , casesPart1
  ) where

data Expect
  = ExpectOutputs (Array String)
  | ExpectError

type TestCase =
  { name :: String
  , query :: String
  , input :: String
  , expect :: Expect
  , jq17Skip :: Boolean -- true only for features removed in jq 1.7 (e.g. leaf_paths) or jq-invalid-json tests
  }

ok :: String -> String -> String -> String -> TestCase
ok name query input out = { name, query, input, expect: ExpectOutputs [ out ], jq17Skip: false }

okMany :: String -> String -> String -> Array String -> TestCase
okMany name query input outs = { name, query, input, expect: ExpectOutputs outs, jq17Skip: false }

expectErr :: String -> String -> String -> TestCase
expectErr name query input = { name, query, input, expect: ExpectError, jq17Skip: false }

casesPart1 :: Array TestCase
casesPart1 =
  -- 1. JSON Parser & Serializer (30 cases)
  [ ok "json_null" "." "null" "null"
  , ok "json_true" "." "true" "true"
  , ok "json_false" "." "false" "false"
  , ok "json_zero" "." "0" "0"
  , ok "json_int" "." "42" "42"
  , ok "json_neg_int" "." "-123456789" "-123456789"
  , ok "json_float" "." "3.14159" "3.14159"
  , { name: "json_sci_pos", query: ".", input: "1.5e2", expect: ExpectOutputs [ "150" ], jq17Skip: true }
  , ok "json_sci_pos_arith" ". + 0" "1.5e2" "150"
  , ok "json_sci_neg" "." "1.25e-2" "0.0125"
  , ok "json_safe_int_max" "." "9007199254740991" "9007199254740991"
  , ok "json_safe_int_min" "." "-9007199254740991" "-9007199254740991"
  , ok "json_empty_str" "." "\"\"" "\"\""
  , ok "json_escapes" "." "\"a\\\"b\\\\c\\/d\\be\\ff\\ng\\rh\\ti\"" "\"a\\\"b\\\\c/d\\be\\ff\\ng\\rh\\ti\""
  , ok "json_ctrl_escape" "." "\"\\u0000\\u0001\\u001f\"" "\"\\u0000\\u0001\\u001f\""
  , ok "json_unicode_bmp" "." "\"\\u0041\\u00e9\\u4e2d\\u6587\"" "\"Aé中文\""
  , ok "json_surrogate_pair" "." "\"\\uD83D\\uDE00\\uD83C\\uDF89\"" "\"😀🎉\""
  , ok "json_empty_arr" "." "[]" "[]"
  , ok "json_empty_obj" "." "{}" "{}"
  , ok "json_nested" "." "{\"a\":[1,true,null,\"x\",{\"b\":2}]}" "{\"a\":[1,true,null,\"x\",{\"b\":2}]}"
  , ok "json_dup_keys" "." "{\"a\":1,\"b\":2,\"a\":3}" "{\"a\":3,\"b\":2}"
  , ok "json_key_order" "." "{\"z\":1,\"a\":2,\"m\":3}" "{\"z\":1,\"a\":2,\"m\":3}"
  , ok "json_whitespace" "." " \t\n\r { \n \"k\" : [ 1 , 2 ] } \r\n " "{\"k\":[1,2]}"
  , { name: "json_err_empty", query: ".", input: "", expect: ExpectError, jq17Skip: true }
  , { name: "json_err_leading_zero", query: ".", input: "01", expect: ExpectError, jq17Skip: true }
  , expectErr "json_err_trailing_comma_arr" "." "[1,]"
  , expectErr "json_err_trailing_comma_obj" "." "{\"a\":1,}"
  , expectErr "json_err_unterm_str" "." "\"abc"
  , expectErr "json_err_bad_escape" "." "\"\\x20\""
  , expectErr "json_err_bad_hex" "." "\"\\u123g\""
  , { name: "json_err_trailing_junk", query: ".", input: "1 2", expect: ExpectError, jq17Skip: true }

  -- 2. Identity, Field Access, Indexing, Slicing, Iteration, Optional `?` (38 cases)
  , ok "field_basic" ".foo" "{\"foo\":42,\"bar\":1}" "42"
  , ok "field_missing" ".baz" "{\"foo\":42}" "null"
  , ok "field_nested" ".a.b.c" "{\"a\":{\"b\":{\"c\":99}}}" "99"
  , ok "field_on_null" ".a.b" "null" "null"
  , ok "field_quoted" ".\"a b\"" "{\"a b\":7}" "7"
  , ok "field_interp" ".\"\\(.k)\"" "{\"k\":\"foo\",\"foo\":123}" "123"
  , ok "field_kw_if" ".if" "{\"if\":1}" "1"
  , ok "field_kw_null" ".null" "{\"null\":2}" "2"
  , ok "field_kw_and" ".and" "{\"and\":3}" "3"
  , ok "field_kw_type" ".type" "{\"type\":\"ok\"}" "\"ok\""
  , ok "idx_pos" ".[1]" "[10,20,30]" "20"
  , ok "idx_neg" ".[-1]" "[10,20,30]" "30"
  , ok "idx_neg2" ".[-2]" "[10,20,30]" "20"
  , ok "idx_oob" ".[5]" "[10,20,30]" "null"
  , ok "idx_neg_oob" ".[-5]" "[10,20,30]" "null"
  , ok "idx_null" ".[0]" "null" "null"
  , ok "idx_str_key" ".[\"a\"]" "{\"a\":5}" "5"
  , ok "idx_ctx_outer" ".a[.i]" "{\"a\":[10,20,30],\"i\":1}" "20"
  , ok "idx_ctx_nested" ".a[.i][.j]" "{\"a\":[[1,2],[3,4]],\"i\":1,\"j\":0}" "3"
  , ok "idx_arr_lit" "[10,20,30][.i]" "{\"i\":2}" "30"
  , ok "idx_subarr" ".[[1,2]]" "[0,1,2,1,2,3]" "[1,3]"
  , expectErr "idx_substr_err" ".[\"ab\"]" "\"xabyab\""
  , ok "slice_basic" ".[1:3]" "[0,1,2,3,4]" "[1,2]"
  , ok "slice_from_start" ".[:2]" "[0,1,2,3,4]" "[0,1]"
  , ok "slice_to_end" ".[2:]" "[0,1,2,3,4]" "[2,3,4]"
  , ok "slice_neg" ".[-3:-1]" "[0,1,2,3,4]" "[2,3]"
  , ok "slice_oob" ".[1:100]" "[0,1,2]" "[1,2]"
  , ok "slice_neg_oob" ".[-100:2]" "[0,1,2]" "[0,1]"
  , ok "slice_empty_inv" ".[3:1]" "[0,1,2,3,4]" "[]"
  , ok "slice_ctx_outer" ".a[0:.n]" "{\"a\":[10,20,30],\"n\":2}" "[10,20]"
  , ok "slice_str" ".[1:4]" "\"abcdef\"" "\"bcd\""
  , ok "slice_str_unicode" ".[1:5]" "\"héllo😀world\"" "\"éllo\""
  , ok "slice_null" ".[1:3]" "null" "null"
  , okMany "each_arr" ".[]" "[1,2,3]" [ "1", "2", "3" ]
  , okMany "each_obj" ".[]" "{\"b\":2,\"a\":1}" [ "2", "1" ]
  , okMany "each_empty" ".[]" "[]" []
  , ok "opt_field_map" "map(.a?)" "[1,{\"a\":2},{\"b\":3}]" "[2,null]"
  , okMany "opt_chain_first" ".a?.b" "1" []
  , expectErr "opt_chain_second_err" ".a.b?" "1"
  , okMany "opt_group" "(.a.b)?" "1" []
  , expectErr "opt_idx_first_err" ".a[0]?" "1"
  , okMany "opt_idx_second" ".a[0]?" "{\"a\":1}" []
  , okMany "opt_each_prim" ".[]?" "42" []

  -- 3. Pipes, Comma, Array/Object Construction, Comments (24 cases)
  , ok "pipe_chain" ".a | .b | . + 1" "{\"a\":{\"b\":41}}" "42"
  , okMany "comma_basic" "1, 2, 3" "null" [ "1", "2", "3" ]
  , okMany "comma_pipe" "(1, 2) | (. + 1, . * 10)" "null" [ "2", "10", "3", "20" ]
  , okMany "pipe_comma_prec" "1, 2 | . + 10" "null" [ "11", "12" ]
  , ok "arr_empty" "[]" "null" "[]"
  , ok "arr_vals" "[1, 2, 3]" "null" "[1,2,3]"
  , ok "arr_from_pipe" "[.[] | . * 2]" "[1,2,3,4]" "[2,4,6,8]"
  , ok "arr_from_empty" "[empty]" "null" "[]"
  , ok "arr_nested" "[[1,2],[3,4]]" "null" "[[1,2],[3,4]]"
  , ok "obj_empty" "{}" "null" "{}"
  , ok "obj_basic" "{a: 1, b: 2}" "null" "{\"a\":1,\"b\":2}"
  , ok "obj_shorthand" "{a, b}" "{\"a\":1,\"b\":2,\"c\":3}" "{\"a\":1,\"b\":2}"
  , ok "obj_var_shorthand" "10 as $x | 20 as $y | {$x, $y}" "null" "{\"x\":10,\"y\":20}"
  , ok "obj_quoted_key" "{\"a-b\": 1, \"c\": 2}" "null" "{\"a-b\":1,\"c\":2}"
  , ok "obj_kw_key" "{if: 1, null: 2, true: 3}" "null" "{\"if\":1,\"null\":2,\"true\":3}"
  , ok "obj_dyn_key" "{(.k): .v}" "{\"k\":\"hello\",\"v\":42}" "{\"hello\":42}"
  , ok "obj_interp_key" "{\"k_\\(.k)\": .v}" "{\"k\":\"x\",\"v\":9}" "{\"k_x\":9}"
  , okMany "obj_cartesian" "{a: (1, 2), b: (10, 20)}" "null"
      [ "{\"a\":1,\"b\":10}", "{\"a\":1,\"b\":20}", "{\"a\":2,\"b\":10}", "{\"a\":2,\"b\":20}" ]
  , okMany "obj_dyn_cartesian" "{(\"a\",\"b\"): (1,2)}" "null"
      [ "{\"a\":1}", "{\"a\":2}", "{\"b\":1}", "{\"b\":2}" ]
  , ok "obj_dup_key" "{a: 1, b: 2, a: 3}" "null" "{\"a\":3,\"b\":2}"
  , ok "obj_trailing_comma" "{a: 1, b: 2,}" "null" "{\"a\":1,\"b\":2}"
  , ok "dot_decimal" ".5 + .25" "null" "0.75"
  , ok "comments" "# header comment\n . + 1 # inline\n + 2" "39" "42"
  , ok "assign_comma_prec" "[.a = 1, .b = 2]" "{}" "[{\"a\":1},{\"b\":2}]"

  -- 4. Arithmetic, String/Array/Object Ops, Comparisons (38 cases)
  , ok "add_num" "1 + 2" "null" "3"
  , ok "add_null_l" "null + 5" "null" "5"
  , ok "add_null_r" "5 + null" "null" "5"
  , ok "add_str" "\"foo\" + \"bar\"" "null" "\"foobar\""
  , ok "add_arr" "[1,2] + [3,4]" "null" "[1,2,3,4]"
  , ok "add_obj" "{\"a\":1,\"b\":2} + {\"b\":3,\"c\":4}" "null" "{\"a\":1,\"b\":3,\"c\":4}"
  , ok "sub_num" "10 - 3 - 2" "null" "5"
  , ok "sub_arr" "[1,2,3,2,1,4] - [2,4]" "null" "[1,3,1]"
  , ok "neg_num" "-5" "null" "-5"
  , ok "neg_field" "-.a" "{\"a\":7}" "-7"
  , ok "neg_double" "--5" "null" "5"
  , ok "neg_mul" "-2 * 3" "null" "-6"
  , ok "mul_num" "6 * 7" "null" "42"
  , ok "mul_str_r" "\"ab\" * 3" "null" "\"ababab\""
  , ok "mul_str_l" "3 * \"ab\"" "null" "\"ababab\""
  , ok "mul_str_zero" "\"ab\" * 0" "null" "\"\""
  , ok "mul_str_neg" "\"ab\" * -1" "null" "null"
  , ok "mul_str_frac" "\"ab\" * 2.9" "null" "\"abab\""
  , ok "mul_obj_deep" "{\"a\":{\"x\":1,\"y\":2},\"b\":3} * {\"a\":{\"y\":9,\"z\":4},\"c\":5}" "null" "{\"a\":{\"x\":1,\"y\":9,\"z\":4},\"b\":3,\"c\":5}"
  , ok "div_num" "7 / 2" "null" "3.5"
  , ok "div_chain" "100 / 10 / 2" "null" "5"
  , ok "div_str" "\"a,b,c\" / \",\"" "null" "[\"a\",\"b\",\"c\"]"
  , expectErr "div_zero" "1 / 0" "null"
  , ok "mod_pos" "10 % 3" "null" "1"
  , ok "mod_neg" "-7 % 3" "null" "-1"
  , ok "mod_neg_rhs" "7 % -3" "null" "1"
  , expectErr "mod_zero" "5 % 0" "null"
  , ok "prec_arith" "1 + 2 * 3 - 4 / 2" "null" "5"
  , okMany "binop_order_add" "(1, 2) + (10, 20)" "null" [ "11", "12", "21", "22" ]
  , okMany "binop_order_sub" "(10, 20) - (1, 2)" "null" [ "9", "19", "8", "18" ]
  , ok "cmp_eq_obj_order" "{\"a\":1,\"b\":2} == {\"b\":2,\"a\":1}" "null" "true"
  , ok "cmp_ne_obj" "{\"a\":1,\"b\":2} != {\"a\":1,\"b\":3}" "null" "true"
  , ok "cmp_eq_num" "1 == 1.0 and 0 == -0" "null" "true"
  , ok "cmp_nan" "[nan == nan, nan != nan]" "null" "[false,true]"
  , ok "cmp_type_order" "[null < false, false < true, true < -999, 999 < \"\", \"z\" < [], [9] < {}]" "null" "[true,true,true,true,true,true]"
  , ok "cmp_obj_vals" "{\"a\":1,\"b\":2} < {\"a\":1,\"b\":3}" "null" "true"
  , ok "cmp_obj_keys" "{\"b\":1} < {\"a\":99}" "null" "false"
  , ok "cmp_obj_len" "{\"a\":1} < {\"a\":1,\"b\":0}" "null" "true"

  -- 5. Booleans, If/Elif/Else, Alternative `//`, Try/Catch (26 cases)
  , ok "truthy_values" "[null, false, true, 0, \"\", [], {}] | map(if . then 1 else 0 end)" "null" "[0,0,1,1,1,1,1]"
  , ok "not_values" "[null, false, true, 0, \"\"] | map(not)" "null" "[true,true,false,false,false]"
  , okMany "and_multi" "(true, false) and (true, false)" "null" [ "true", "false", "false" ]
  , okMany "or_multi" "(true, false) or (true, false)" "null" [ "true", "true", "false" ]
  , ok "and_short_circuit" "false and error(\"boom\")" "null" "false"
  , ok "or_short_circuit" "true or error(\"boom\")" "null" "true"
  , ok "if_then_else" "if . > 0 then \"pos\" else \"nonpos\" end" "5" "\"pos\""
  , ok "if_elif" "map(if . < 0 then \"neg\" elif . == 0 then \"zero\" else \"pos\" end)" "[-2,0,3]" "[\"neg\",\"zero\",\"pos\"]"
  , ok "if_no_else_true" "if . > 0 then . + 1 end" "5" "6"
  , ok "if_no_else_false" "if . > 0 then . + 1 end" "-5" "-5"
  , okMany "if_multi_cond" "if (true, false) then \"T\" else \"F\" end" "null" [ "\"T\"", "\"F\"" ]
  , okMany "if_empty_cond" "if empty then 1 else 2 end" "null" []
  , ok "alt_false" "false // 42" "null" "42"
  , ok "alt_null" "null // 42" "null" "42"
  , ok "alt_zero" "0 // 42" "null" "0"
  , ok "alt_empty_str" "\"\" // 42" "null" "\"\""
  , ok "alt_empty_stream" "empty // 42" "null" "42"
  , ok "alt_falsy_stream" "(false, null) // 42" "null" "42"
  , okMany "alt_mixed_stream" "(false, 2, null, 3) // 99" "null" [ "2", "3" ]
  , ok "alt_chain" "false // null // 7 // 8" "null" "7"
  , ok "alt_rhs_false" "null // false" "null" "false"
  , okMany "try_fork_unwind" "try (1, error(\"e\"), 2) catch ." "null" [ "1", "\"e\"" ]
  , ok "try_catch_expr" "try error(\"a\") catch . + \"!\"" "null" "\"a!\""
  , ok "try_catch_obj" "try error({code: 404}) catch .code" "null" "404"
  , ok "try_div_zero" "try (1 / 0) catch \"div0\"" "null" "\"div0\""
  , ok "try_nested" "try (try error(\"a\") catch error(\"b\")) catch ." "null" "\"b\""
  , ok "try_in_arr" "[1, 2, (try error(\"x\") catch 3), 4]" "null" "[1,2,3,4]"
  , ok "try_unwind_collect" "try [1, error(\"x\")] catch ." "null" "\"x\""
  , ok "try_unwind_reduce" "try (reduce (1, 2) as $x (0; if $x == 2 then error(\"stop\") else . + $x end)) catch ." "null" "\"stop\""
  , ok "try_reduce_in_arr" "[1, (try (reduce (1, 2) as $x (0; error(\"e\"))) catch 99), 2]" "null" "[1,99,2]"
  ]
