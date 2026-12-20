let provided =
  [ "caml_make_vect"; "caml_make_unboxed_float64_vect"; "caml_make_unboxed_int64_vect";
    "caml_fresh_oo_id"; "caml_make_untagged_int_vect"; "caml_make_unboxed_nativeint_vect";
    "caml_make_unboxed_int32_vect"; "caml_make_unboxed_float32_vect";
    "caml_make_untagged_int16_vect"; "caml_make_untagged_int8_vect";
    "caml_make_unboxed_vec128_vect" ]

type operation = Inline | Compare | Copy | Arity | Raising | External

let operation = function
  | "caml_compare" | "caml_equal" | "caml_notequal" | "caml_lessthan"
  | "caml_lessequal" | "caml_greaterthan" | "caml_greaterequal" -> Compare
  | "caml_obj_dup" | "caml_obj_with_tag" | "caml_update_dummy" | "caml_weak_get_copy" -> Copy
  | "caml_is_last_arg" -> Arity
  | "caml_int_of_string" | "caml_int32_of_string_unboxed" | "caml_int64_of_string_unboxed"
  | "caml_int32_of_string" | "caml_int64_of_string" | "caml_nativeint_of_string"
  | "caml_sys_is_regular_file" | "caml_ba_set_1" | "caml_ba_dim"
  | "caml_lex_engine" | "caml_new_lex_engine" | "caml_set_parser_trace"
  | "caml_nativeint_of_string_unboxed" | "caml_float_of_string" | "caml_create_bytes"
  | "caml_with_async_exns" | "caml_array_make" | "caml_ml_mutex_lock"
  | "caml_ml_mutex_unlock" | "caml_ml_gc_ramp_up" | "caml_ba_blit" | "caml_sys_getenv"
  | "caml_floatarray_create" | "caml_floatarray_make_unboxed" | "caml_array_create_float"
  | "caml_ba_create" | "caml_ba_get_1" | "caml_sys_open" | "caml_hash_exn" -> Raising
  | name -> if List.mem name provided then Inline else External

let padded =
  [ "$int8_array", 8, 16, "caml_make_untagged_int8_vect";
    "$int16_array", 4, 12, "caml_make_untagged_int16_vect";
    "$int32_array", 2, 2, "caml_make_unboxed_int32_vect";
    "$float32_array", 2, 4, "caml_make_unboxed_float32_vect" ]

let pad_of ty =
  if ty = "$float32_array" then "f32.reinterpret_i32", "i32.reinterpret_f32" else "", ""

let block = "$block", Wasox_wasm.Array (Ref "eq")
let bytes = "$bytes", Wasox_wasm.Array I8

let groups =
  let open Wasox_wasm in
  [ [block]; [bytes]; ["$bigarray", Struct [I32; Ref "$block"; Ref "array"]];
    ["$float", Struct [F64]]; ["$float_array", Array F64];
    ["$large", Struct [I64]]; ["$apply1", Func ([Eqref; Eqref], [Eqref; Eqref])];
    [ "$int32", Struct [I32]; "$int64", Struct [I64]; "$nativeint", Struct [I64];
      "$float32", Struct [F32]; "$mixed", Sub (false, None, [I32]); "$vec128", Struct [V128];
      "$float32_array", Array F32; "$int_array", Array I64; "$int64_array", Array I64;
      "$int32_array", Array I32; "$int16_array", Array I32; "$int8_array", Array I32;
      "$nativeint_array", Array I64; "$vec128_array", Array V128;
      "$closure", Sub (false, None, [Ref "$apply1"]);
      "$pap", Sub (true, Some "$closure", [Ref "$apply1"; Ref "$closure"; Ref "$block"]) ] ]

let types = Wasox_wasm.print_groups groups

let exceptions =
  [ "Out_of_memory"; "Sys_error"; "Failure"; "Invalid_argument"; "End_of_file";
    "Division_by_zero"; "Not_found"; "Match_failure"; "Stack_overflow"; "Sys_blocked_io";
    "Assert_failure"; "Undefined_recursive_module"; "Out_of_fibers" ]

let environment () =
  let open Wasox_wasm in
  let groups =
    [ [block]; [bytes]; ["$null", Struct []];
      ["$wasox_copy", Func ([Ref "eq"; I32; Eqref], [Eqref])];
      ["$wasox_arity", Func ([Ref "eq"], [I32])] ]
  in
  let globals =
    ("$null", Some "null", Ref "eq", false, [New "$null"]) ::
    List.mapi (fun i name ->
        "$" ^ name, Some ("caml_exn_" ^ name), Ref "eq", false,
        [I32_const 248; Op "ref.i31"; Array_fixed ("$bytes", 0);
         I32_const (-1 - i); Op "ref.i31"; Array_fixed ("$block", 3)]) exceptions
  in
  let registration kind =
    func ~export:("wasox_register_" ^ kind) ("$" ^ kind) ["$f", Ref ("$wasox_" ^ kind)] [] []
  in
  encode ~groups ~globals ~tags:["$exn", Some "ocaml_exception", [Ref "eq"]]
    [registration "copy"; registration "arity"]

let integers =
  let open Wasox_wasm in
  [ func "$box_int" ["$x", I64] [Eqref]
      [ Get "$x"; I64_const 0x40000000L; Op "i64.add"; I64_const 0x80000000L;
        Op "i64.lt_u"; If (Some Eqref); Get "$x"; Op "i32.wrap_i64"; Op "ref.i31";
        Else; Get "$x"; New "$large"; End ];
    func "$unbox_int" ["$x", Eqref] [I64]
      [ Get "$x"; Test "i31"; If (Some I64); Get "$x"; Cast "i31"; Op "i31.get_s";
         Op "i64.extend_i32_s"; Else; Get "$x"; Cast "$large"; Field ("$large", 0); End ] ]

let funcs =
  let b = Buffer.create 512 in
  List.iter (Wasox_wasm.print_func b) integers;
  Buffer.contents b ^
  {|  (func $is_int (param $x eqref) (result i32)
    (i32.or (ref.test (ref i31) (local.get $x)) (ref.test (ref $large) (local.get $x))))
  (func $untag_immediate (param $x (ref eq)) (result i64)
    (if (call $is_int (local.get $x)) (then (return_call $unbox_int (local.get $x))))
    (i64.const 1))
  (func $public_method (param $table (ref $block)) (param $key i64) (result (ref eq))
    (local $lo i32) (local $hi i32) (local $mid i32)
    (local.set $hi (i31.get_u (ref.cast (ref i31) (array.get $block (local.get $table) (i32.const 1)))))
    (loop $search
      (if (i32.lt_u (local.get $lo) (local.get $hi))
        (then
          (local.set $mid (i32.shr_u (i32.add (local.get $lo) (local.get $hi)) (i32.const 1)))
          (if (i64.lt_s (call $unbox_int (array.get $block (local.get $table)
                (i32.add (i32.const 4) (i32.mul (local.get $mid) (i32.const 2))))) (local.get $key))
            (then (local.set $lo (i32.add (local.get $mid) (i32.const 1))))
            (else (local.set $hi (local.get $mid))))
          (br $search))))
    (array.get $block (local.get $table) (i32.add (i32.const 3) (i32.mul (local.get $lo) (i32.const 2)))))
  (func $phys_equal (param $a eqref) (param $b eqref) (result i32)
    (if (result i32) (ref.eq (local.get $a) (local.get $b))
      (then (i32.const 1))
      (else
        (if (result i32)
          (i32.and (ref.test (ref $large) (local.get $a)) (ref.test (ref $large) (local.get $b)))
          (then
            (i64.eq (struct.get $large 0 (ref.cast (ref $large) (local.get $a)))
                    (struct.get $large 0 (ref.cast (ref $large) (local.get $b)))))
          (else (i32.const 0))))))
  (func $get_tag (param $x eqref) (result i32)
    (if (ref.test (ref $block) (local.get $x))
      (then
        (return
          (i31.get_u
            (ref.cast (ref i31)
              (array.get $block (ref.cast (ref $block) (local.get $x)) (i32.const 0)))))))
    (if (ref.test (ref $mixed) (local.get $x))
      (then (return (struct.get $mixed 0 (ref.cast (ref $mixed) (local.get $x))))))
    (if (ref.test (ref $float) (local.get $x)) (then (return (i32.const 253))))
    (if (ref.test (ref $bytes) (local.get $x)) (then (return (i32.const 252))))
    (if (ref.test (ref $closure) (local.get $x)) (then (return (i32.const 247))))
|}
  ^ String.concat ""
      (List.map
         (fun (ty, _, zero, _) ->
           Printf.sprintf
             {|    (if (ref.test (ref %s) (local.get $x))
      (then
        (return
          (if (result i32)
            (i32.eq (array.len (ref.cast (ref %s) (local.get $x))) (i32.const 1))
            (then (i32.const 0))
            (else (i32.add (i32.const %d) (call %s_pad (ref.cast (ref %s) (local.get $x)))))))))
|}
             ty ty zero ty ty)
         padded)
  ^ {|    (if (ref.test (ref array) (local.get $x))
      (then (if (i32.eqz (array.len (ref.cast (ref array) (local.get $x))))
        (then (return (i32.const 0))))))
    (if (ref.test (ref $float_array) (local.get $x)) (then (return (i32.const 254))))
    (if (ref.test (ref $int64_array) (local.get $x)) (then (return (i32.const 1))))
    (if (ref.test (ref $nativeint_array) (local.get $x)) (then (return (i32.const 9))))
    (if (ref.test (ref $vec128_array) (local.get $x)) (then (return (i32.const 6))))
    (if (ref.test (ref $int_array) (local.get $x)) (then (return (i32.const 10))))
    (i32.const 255))
  (func $array_length (param $x eqref) (result i64)
    (if (ref.test (ref $block) (local.get $x))
      (then
        (return
          (i64.extend_i32_u
            (i32.sub (array.len (ref.cast (ref $block) (local.get $x))) (i32.const 1))))))
|}
  ^ String.concat ""
      (List.map
         (fun (ty, width, _, _) ->
           Printf.sprintf
             {|    (if (ref.test (ref %s) (local.get $x))
      (then
        (return
          (i64.extend_i32_u
            (i32.div_u
              (i32.sub (array.len (ref.cast (ref %s) (local.get $x))) (i32.const 1))
              (i32.const %d))))))
|}
             ty ty width)
         padded)
  ^ {|    (i64.extend_i32_u (array.len (ref.cast (ref array) (local.get $x)))))
  (func $caml_make_vect (param $len eqref) (param $init eqref) (result eqref)
    (local $n i32) (local $a (ref $block))
    (local.set $n (i32.wrap_i64 (call $unbox_int (local.get $len))))
    (if (ref.test (ref $float) (local.get $init))
      (then
        (return
          (array.new $float_array
            (struct.get $float 0 (ref.cast (ref $float) (local.get $init)))
            (local.get $n)))))
    (local.set $a
      (array.new $block (ref.as_non_null (local.get $init)) (i32.add (local.get $n) (i32.const 1))))
    (array.set $block (local.get $a) (i32.const 0) (ref.i31 (i32.const 0)))
    (local.get $a))
  (func $caml_make_unboxed_float64_vect (param $len eqref) (result eqref)
    (array.new_default $float_array (i32.wrap_i64 (call $unbox_int (local.get $len)))))
  (func $caml_make_unboxed_int64_vect (param $len eqref) (result eqref)
    (array.new_default $int64_array (i32.wrap_i64 (call $unbox_int (local.get $len)))))
  (func $caml_make_untagged_int_vect (param $len eqref) (result eqref)
    (array.new_default $int_array (i32.wrap_i64 (call $unbox_int (local.get $len)))))
  (func $caml_make_unboxed_nativeint_vect (param $len eqref) (result eqref)
    (array.new_default $nativeint_array (i32.wrap_i64 (call $unbox_int (local.get $len)))))
  (func $caml_make_unboxed_vec128_vect (param $len eqref) (result eqref)
    (array.new_default $vec128_array (i32.wrap_i64 (call $unbox_int (local.get $len)))))
|}
  ^ String.concat ""
      (List.map
         (fun (ty, width, _, make) ->
           let to_elt, of_elt = pad_of ty in
           Printf.sprintf
             {|  (func %s_pad (param $a (ref %s)) (result i32)
    (array.get %s (local.get $a) (i32.sub (array.len (local.get $a)) (i32.const 1)))
    %s)
  (func %s_length (param $a (ref %s)) (result i32)
    (i32.sub (i32.sub (array.len (local.get $a)) (i32.const 1)) (call %s_pad (local.get $a))))
  (func $%s (param $len eqref) (result eqref)
    (local $n i32) (local $p i32) (local $a (ref %s))
    (local.set $n (i32.wrap_i64 (call $unbox_int (local.get $len))))
    (local.set $p (i32.and (i32.sub (i32.const 0) (local.get $n)) (i32.const %d)))
    (local.set $a
      (array.new_default %s (i32.add (i32.add (local.get $n) (local.get $p)) (i32.const 1))))
    (local.get $a) (i32.add (local.get $n) (local.get $p)) (local.get $p) %s
    (array.set %s)
    (local.get $a))
|}
             ty ty ty of_elt ty ty ty make ty (width - 1) ty to_elt ty)
         padded)
  ^ {|

  (func $closure_deleted (type $apply1) (unreachable))
  (global $oo_id (mut i32) (i32.const 0))
  (func $caml_fresh_oo_id (param eqref) (result eqref)
    (global.set $oo_id (i32.add (global.get $oo_id) (i32.const 1)))
    (ref.i31 (global.get $oo_id)))
|}

let literal s =
  Printf.sprintf "(array.new_fixed $bytes %d%s)" (String.length s)
    (String.concat "" (List.init (String.length s)
       (fun i -> Printf.sprintf " (i32.const %d)" (Char.code s.[i]))))

let emit () =
  let fragment file =
    print_string (In_channel.with_open_bin ("runtime/" ^ file ^ ".wat") In_channel.input_all)
  in
  print_endline "(module";
  print_string types;
  fragment "imports";
  let math params ops =
    List.iter (fun name ->
        let symbol = if String.starts_with ~prefix:"caml_" name
          then String.sub name 5 (String.length name - 5) else name in
        Printf.printf "  (import \"js\" \"%s\" (func $%s (param %s) (result f64)))\n  (export \"%s\" (func $%s))\n"
          symbol symbol params name symbol) ops
  in
  math "f64" ["acos"; "atan"; "ceil"; "cosh"; "exp"; "floor"; "log"; "log10"; "sinh"; "tan"; "tanh";
              "caml_acosh"; "caml_asinh"; "caml_atanh"; "caml_cbrt"; "caml_erf"; "caml_erfc";
              "caml_exp2"; "caml_expm1"; "caml_log1p"; "caml_log2"; "caml_round"; "caml_trunc"];
  math "f64 f64" ["caml_nextafter"; "caml_hypot"];
  math "f64 f64 f64" ["caml_fma"];
  math "f64 i64" ["caml_ldexp_float_unboxed"];
  print_string funcs;
  List.iteri (fun i name ->
      Printf.printf {|  (global $%s (export "caml_exn_%s") (ref eq)
    (array.new_fixed $block 3 (ref.i31 (i32.const 248)) %s (ref.i31 (i32.const %d))))
|} name name (literal name) (-1 - i))
    exceptions;
  List.iter (fun (id, message) ->
      Printf.printf "  (global $%s (ref $bytes) %s)\n" id (literal message))
    [ "uncaught", "Printexc.handle_uncaught_exception"; "at_exit", "Pervasives.do_at_exit";
       "bad_copy", "Obj.dup"; "bad_block", "Obj.new_block"; "functional", "compare: functional value";
       "compare_mixed", "compare: mixed block value"; "hash_mixed", "hash: mixed block value";
      "bad_number", "int_of_string"; "bad_int64", "Int64.of_string";
      "bad_int32", "Int32.of_string"; "bad_nativeint", "Nativeint.of_string";
      "bad_float", "float_of_string";
      "already_resumed", "Effect.Continuation_already_resumed"; "unhandled", "Effect.Unhandled";
      "bad_length", "Bytes.create"; "bad_index", "index out of bounds";
      "bad_ba", "Bigarray.create"; "bad_format", "format_int"; "bad_array", "Array.make";
      "bad_floatarray", "Float.Array.create";
       "bad_fd", "Bad file descriptor";
       "bad_lock", "Mutex.lock: Resource deadlock avoided";
       "bad_unlock", "Mutex.unlock: Operation not permitted";
       "bad_blit", "Bigarray.blit: dimension mismatch";
       "empty_token", "lexing: empty token"; "parser_trace", "parser tracing is unavailable";
      "bad_flags", "open: unsupported flags"; "no_spawn", "Domain.spawn is not supported";
      "unsupported_value", "output_value: unsupported value"; "bad_value", "input_value: ill-formed message";
      "bad_digest", "Blake2" ];
  fragment "core";
  fragment "system";
  fragment "parsing";
  fragment "callbacks";
  fragment "effects";
  fragment "objects";
  print_endline "  (func $clone_array (param $a (ref array)) (result (ref eq))
    (local $n i32) (local $b (ref array))
    (local.set $n (array.len (local.get $a)))";
  List.iter (fun ty ->
      Printf.printf {|    (if (ref.test (ref %s) (local.get $a))
      (then
        (local.set $b (array.new_default %s (local.get $n)))
        (array.copy %s %s (ref.cast (ref %s) (local.get $b)) (i32.const 0)
          (ref.cast (ref %s) (local.get $a)) (i32.const 0) (local.get $n))
        (return (local.get $b))))
|} ty ty ty ty ty ty)
    (["$bytes"; "$float_array"; "$int_array"; "$int64_array"; "$nativeint_array"; "$vec128_array"]
     @ List.map (fun (ty, _, _, _) -> ty) padded);
  print_endline "    (call $invalid (global.get $bad_copy)) (unreachable))";
  fragment "compare";
  List.iter (fun (name, predicate) ->
      Printf.printf {|  (func (export "caml_%s") (param (ref eq) (ref eq)) (result i32)
    (local $order i32)
    (local.set $order (call $order (local.get 0) (local.get 1) (i32.const 0)))
    (if (i32.eq (local.get $order) (i32.const 2)) (then (return (i32.const %d))))
    (i32.%s (local.get $order) (i32.const 0)))
|} name (if name = "notequal" then 1 else 0) predicate)
    ["equal", "eq"; "notequal", "ne"; "lessthan", "lt_s"; "lessequal", "le_s";
     "greaterthan", "gt_s"; "greaterequal", "ge_s"];
  fragment "hash";
  fragment "bytes";
  List.iter (fun (name,op) ->
      Printf.printf {|  (func (export "caml_bytes_%s") (export "caml_string_%s")
      (param (ref eq) (ref eq)) (result (ref eq))
    (ref.i31 (i32.%s_s (call $bytes_order
      (ref.cast (ref $bytes) (local.get 0)) (ref.cast (ref $bytes) (local.get 1))) (i32.const 0))))
|} name name op)
    ["lessequal", "le"; "lessthan", "lt"; "greaterequal", "ge"; "greaterthan", "gt"];
  fragment "channels";
  fragment "marshal";
  fragment "blake2";
  print_endline ")"
