type value =
  | I32 | I64 | F32 | F64 | V128 | I8 | Eqref | Ref of string | Nullable of string
  | Mutable of value

type shape =
  | Func of value list * value list
  | Struct of value list
  | Array of value
  | Sub of bool * string option * value list

type instr =
  | Wat of string
  | Op of string
  | I32_const of int
  | I64_const of int64
  | Get of string | Set of string
  | Global_get of string | Global_set of string
  | Call of string | Tail of string | Ref_func of string | Tail_ref of string
  | Results of { exn : string; values : string list; check : instr list }
  | Block of string | Loop of string | If of value option | Else | End | Br of string
  | New of string | Field of string * int | Cast of string | Test of string
  | Array_fixed of string * int | Array_new of string | Array_get of string | Copy of string
  | Null | Throw of string | Br_on_null of int
  | Ref_null of string | Tee of string | Call_ref of string | Call_indirect of string
  | Block_result of string * value | Try of (string option * string) list
  | Br_if of string | Br_table of string list * string
  | Cast_fail of string * string * string
  | Set_field of string * int | Array_op of int * string
  | Float32 of int32 | Float64 of int64 | Vector of int64 * int64
  | Memory of string * int

type func =
  { name : string;
    export : string option;
    params : (string * value) list;
    results : value list;
    locals : (string * value) list;
    body : instr list
  }

let func ?export ?(locals = []) name params results body =
  { name; export; params; results; locals; body }

let lower_results f =
  let lower = function
    | Results { exn; values; check } -> Set exn :: List.map (fun n -> Set n) values @ check
    | i -> [i]
  in
  { f with body = List.concat_map lower f.body }

let rec value_name = function
  | I32 -> "i32" | I64 -> "i64" | F32 -> "f32" | F64 -> "f64" | V128 -> "v128"
  | I8 -> "i8" | Eqref -> "eqref"
  | Ref n -> "(ref " ^ n ^ ")" | Nullable n -> "(ref null " ^ n ^ ")"
  | Mutable t -> "(mut " ^ value_name t ^ ")"

let print_groups groups =
  let b = Buffer.create 1024 in
  let put fmt = Printf.bprintf b fmt in
  let fields kind = List.iter (fun t -> put " (%s %s)" kind (value_name t)) in
  let struct_ ts = put "(struct"; fields "field" ts; put ")" in
  List.iter (fun group ->
      let rec_ = List.length group > 1 in
      if rec_ then put "  (rec\n";
      List.iter (fun (n, desc) ->
          put "  (type %s " n;
          (match desc with
          | Func (ps, rs) -> put "(func"; fields "param" ps; fields "result" rs; put ")"
          | Array v -> put "(array (mut %s))" (value_name v)
          | Struct ts -> struct_ ts
          | Sub (final, parent, ts) ->
            put "(sub%s " (if final then " final" else "");
            Option.iter (put "%s ") parent;
            struct_ ts; put ")");
          put ")\n") group;
      if rec_ then put "  )\n") groups;
  Buffer.contents b

let wat = function
  | Results _ -> invalid_arg "unlowered call results"
  | Wat text -> text
  | Op name -> name
  | I32_const n -> Printf.sprintf "i32.const %d" n
  | I64_const n -> Printf.sprintf "i64.const %Ld" n
  | Get x -> "local.get " ^ x | Set x -> "local.set " ^ x
  | Global_get x -> "global.get " ^ x | Global_set x -> "global.set " ^ x
  | Call f -> "call " ^ f | Tail f -> "return_call " ^ f
  | Ref_func f -> "ref.func " ^ f | Tail_ref t -> "return_call_ref " ^ t
  | Block l -> "block " ^ l | Loop l -> "loop " ^ l | Br l -> "br " ^ l
  | If None -> "if" | If (Some t) -> "if (result " ^ value_name t ^ ")"
  | Else -> "else" | End -> "end"
  | New t -> "struct.new " ^ t
  | Field (t, i) -> Printf.sprintf "struct.get %s %d" t i
  | Cast t -> "ref.cast (ref " ^ t ^ ")" | Test t -> "ref.test (ref " ^ t ^ ")"
  | Array_fixed (t, n) -> Printf.sprintf "array.new_fixed %s %d" t n
  | Array_new t -> "array.new " ^ t | Array_get t -> "array.get " ^ t
  | Copy t -> "array.copy " ^ t ^ " " ^ t
  | Null -> "ref.null eq" | Throw t -> "throw " ^ t
  | Br_on_null i -> Printf.sprintf "br_on_null %d" i
  | Ref_null t -> "ref.null " ^ t
  | Tee x -> "local.tee " ^ x
  | Call_ref n -> "call_ref " ^ n
  | Call_indirect n -> "call_indirect (type " ^ n ^ ")"
  | Block_result (n, t) -> Printf.sprintf "block %s (result %s)" n (value_name t)
  | Try catches ->
    "try_table" ^ String.concat "" (List.map (function
        | None, l -> " (catch_all " ^ l ^ ")"
        | Some t, l -> Printf.sprintf " (catch %s %s)" t l) catches)
  | Br_if l -> "br_if " ^ l
  | Br_table (ls, l) -> "br_table " ^ String.concat " " (ls @ [l])
  | Cast_fail (l, a, b) -> Printf.sprintf "br_on_cast_fail %s (ref %s) (ref %s)" l a b
  | Set_field (t, i) -> Printf.sprintf "struct.set %s %d" t i
  | Array_op (n, t) ->
    List.assoc n [7,"array.new_default";12,"array.get_s";13,"array.get_u";
                  14,"array.set";16,"array.fill"] ^ " " ^ t
  | Float32 n -> Printf.sprintf "f32.const %h" (Int32.float_of_bits n)
  | Float64 n -> Printf.sprintf "f64.const %h" (Int64.float_of_bits n)
  | Vector (a, b) -> Printf.sprintf "v128.const i64x2 %Ld %Ld" a b
  | Memory (op, 0) -> op
  | Memory (op, offset) -> Printf.sprintf "%s offset=%d" op offset

let print_func b f =
  Printf.bprintf b "  (func %s" f.name;
  Option.iter (Printf.bprintf b " (export \"%s\")") f.export;
  let binding kind (x, t) = Printf.bprintf b " (%s %s %s)" kind x (value_name t) in
  List.iter (binding "param") f.params;
  List.iter (fun t -> Printf.bprintf b " (result %s)" (value_name t)) f.results;
  List.iter (binding "local") f.locals;
  List.iter (fun i -> Printf.bprintf b "\n    %s" (wat i)) f.body;
  Buffer.add_string b ")\n"

let byte = Buffer.add_uint8

let rec uint b n =
  if n < 0 then invalid_arg "negative Wasm index";
  if n < 128 then byte b n
  else (byte b (128 lor (n land 127)); uint b (n lsr 7))

let rec signed b n =
  let low = Int64.to_int n land 127 and next = Int64.shift_right n 7 in
  if (next = 0L && low < 64) || (next = -1L && low >= 64) then byte b low
  else (byte b (128 lor low); signed b next)

let string b s = uint b (String.length s); Buffer.add_string b s
let vec write b items = uint b (List.length items); List.iter (write b) items

let sized b write =
  let buf = Buffer.create 128 in
  write buf;
  uint b (Buffer.length buf);
  Buffer.add_buffer b buf

let index names =
  let ids = Hashtbl.create 16 in
  List.iteri (fun i n ->
      if Hashtbl.mem ids n then invalid_arg ("duplicate Wasm name " ^ n);
      Hashtbl.add ids n i) names;
  fun n -> match Hashtbl.find_opt ids n with
  | Some i -> i
  | None -> invalid_arg ("unknown Wasm name " ^ n)

let heap types b = function
  | "func" -> byte b 0x70
  | "extern" -> byte b 0x6f
  | "eq" -> byte b 0x6d
  | "i31" -> byte b 0x6c
  | "array" -> byte b 0x6a
  | n -> signed b (Int64.of_int (types n))

let value types b = function
  | I32 -> byte b 0x7f | I64 -> byte b 0x7e | F32 -> byte b 0x7d
  | F64 -> byte b 0x7c | V128 -> byte b 0x7b | I8 -> byte b 0x78
  | Eqref -> byte b 0x6d
  | Ref n -> byte b 0x64; heap types b n
  | Nullable n -> byte b 0x63; heap types b n
  | Mutable _ -> invalid_arg "mutability outside a Wasm field"

let shape types b (_, desc) =
  let field b = function
    | Mutable t -> value types b t; byte b 1
    | v -> value types b v; byte b 0
  in
  let struct_ fields = byte b 0x5f; vec field b fields in
  match desc with
  | Func (ps, rs) -> byte b 0x60; vec (value types) b ps; vec (value types) b rs
  | Array v -> byte b 0x5e; value types b v; byte b 1
  | Struct fields -> struct_ fields
  | Sub (final, parent, fields) ->
    byte b (if final then 0x4f else 0x50);
    vec (fun b n -> uint b (types n)) b (Option.to_list parent);
    struct_ fields

let opcodes =
  let numbered start names = List.mapi (fun i n -> n, start + i) names in
  let prefixed prefix = List.map (fun n -> prefix ^ "." ^ n) in
  let compare = ["eq"; "ne"; "lt_s"; "lt_u"; "gt_s"; "gt_u"; "le_s"; "le_u"; "ge_s"; "ge_u"] in
  let integer = ["clz"; "ctz"; "popcnt"; "add"; "sub"; "mul"; "div_s"; "div_u"; "rem_s"; "rem_u";
                 "and"; "or"; "xor"; "shl"; "shr_s"; "shr_u"; "rotl"; "rotr"] in
  let float = ["abs"; "neg"; "ceil"; "floor"; "trunc"; "nearest"; "sqrt"; "add"; "sub"; "mul"; "div";
               "min"; "max"; "copysign"] in
  let float_compare = ["eq"; "ne"; "lt"; "gt"; "le"; "ge"] in
  [ "unreachable", 0x00; "nop", 0x01; "return", 0x0f; "drop", 0x1a; "select", 0x1b;
    "ref.is_null", 0xd1; "ref.eq", 0xd3; "ref.as_non_null", 0xd4 ]
  @ numbered 0x45 ("i32.eqz" :: prefixed "i32" compare @ "i64.eqz" :: prefixed "i64" compare
                   @ prefixed "f32" float_compare @ prefixed "f64" float_compare
                   @ prefixed "i32" integer @ prefixed "i64" integer
                   @ prefixed "f32" float @ prefixed "f64" float)
  @ numbered 0xa7
    [ "i32.wrap_i64"; "i32.trunc_f32_s"; "i32.trunc_f32_u"; "i32.trunc_f64_s"; "i32.trunc_f64_u";
      "i64.extend_i32_s"; "i64.extend_i32_u"; "i64.trunc_f32_s"; "i64.trunc_f32_u";
      "i64.trunc_f64_s"; "i64.trunc_f64_u"; "f32.convert_i32_s"; "f32.convert_i32_u";
      "f32.convert_i64_s"; "f32.convert_i64_u"; "f32.demote_f64"; "f64.convert_i32_s";
      "f64.convert_i32_u"; "f64.convert_i64_s"; "f64.convert_i64_u"; "f64.promote_f32";
      "i32.reinterpret_f32"; "i64.reinterpret_f64"; "f32.reinterpret_i32"; "f64.reinterpret_i64";
      "i32.extend8_s"; "i32.extend16_s"; "i64.extend8_s"; "i64.extend16_s"; "i64.extend32_s" ]

let memory_ops =
  List.mapi (fun i (n, align) -> n, (0x28 + i, align))
    [ "i32.load", 2; "i64.load", 3; "f32.load", 2; "f64.load", 3; "i32.load8_s", 0; "i32.load8_u", 0;
      "i32.load16_s", 1; "i32.load16_u", 1; "i64.load8_s", 0; "i64.load8_u", 0; "i64.load16_s", 1;
      "i64.load16_u", 1; "i64.load32_s", 2; "i64.load32_u", 2; "i32.store", 2; "i64.store", 3;
      "f32.store", 2; "f64.store", 3; "i32.store8", 0; "i32.store16", 1; "i64.store8", 0;
      "i64.store16", 1; "i64.store32", 2 ]

let saturating =
  List.mapi (fun i n -> n, i)
    [ "i32.trunc_sat_f32_s"; "i32.trunc_sat_f32_u"; "i32.trunc_sat_f64_s"; "i32.trunc_sat_f64_u";
      "i64.trunc_sat_f32_s"; "i64.trunc_sat_f32_u"; "i64.trunc_sat_f64_s"; "i64.trunc_sat_f64_u" ]
  @ ["memory.copy", 10; "memory.fill", 11]

let instructions ~types ~funcs ~globals ~tags ~locals b body =
  let labels = ref [] in
  let gc n = byte b 0xfb; uint b n in
  let indexed op idx = byte b op; uint b idx in
  let enter op label = labels := label :: !labels; byte b op in
  let depth l =
    match int_of_string_opt l with
    | Some i -> i
    | None ->
      (match List.find_index (String.equal l) !labels with
       | Some i -> i | None -> invalid_arg ("unknown Wasm label " ^ l))
  in
  List.iter (function
      | Results _ -> invalid_arg "unlowered call results"
      | Wat text -> invalid_arg ("unencoded instruction: " ^ text)
      | Op "ref.i31" -> gc 0x1c
      | Op "i31.get_s" -> gc 0x1d
      | Op "i31.get_u" -> gc 0x1e
      | Op "array.len" -> gc 0x0f
      | Op "any.convert_extern" -> gc 0x1a
      | Op "extern.convert_any" -> gc 0x1b
      | Op "memory.size" -> indexed 0x3f 0
      | Op "memory.grow" -> indexed 0x40 0
      | Memory (op, offset) ->
        let code, align = List.assoc op memory_ops in
        indexed code align; uint b offset
      | Op name ->
        (match List.assoc_opt name opcodes, List.assoc_opt name saturating with
         | Some code, _ -> byte b code
         | _, Some code ->
           indexed 0xfc code;
           if code = 10 then byte b 0;
           if code >= 10 then byte b 0
         | _ -> invalid_arg ("unsupported Wasm operation " ^ name))
      | I32_const n -> byte b 0x41; signed b (Int64.of_int n)
      | I64_const n -> byte b 0x42; signed b n
      | Float32 n -> byte b 0x43; Buffer.add_int32_le b n
      | Float64 n -> byte b 0x44; Buffer.add_int64_le b n
      | Vector (x, y) -> indexed 0xfd 12; Buffer.add_int64_le b x; Buffer.add_int64_le b y
      | Get x -> indexed 0x20 (locals x) | Set x -> indexed 0x21 (locals x)
      | Tee x -> indexed 0x22 (locals x)
      | Global_get x -> indexed 0x23 (globals x) | Global_set x -> indexed 0x24 (globals x)
      | Call f -> indexed 0x10 (funcs f) | Tail f -> indexed 0x12 (funcs f)
      | Tail_ref t -> indexed 0x15 (types t) | Ref_func f -> indexed 0xd2 (funcs f)
      | Call_ref t -> indexed 0x14 (types t)
      | Call_indirect t -> indexed 0x11 (types t); byte b 0
      | Block l -> enter 0x02 l; byte b 0x40 | Loop l -> enter 0x03 l; byte b 0x40
      | Block_result (l, t) -> enter 0x02 l; value types b t
      | Try catches ->
        byte b 0x1f; byte b 0x40;
        vec (fun b (tag, l) ->
            (match tag with Some t -> indexed 0 (tags t) | None -> byte b 2);
            uint b (depth l)) b catches;
        labels := "" :: !labels
      | If result -> enter 0x04 ""; (match result with None -> byte b 0x40 | Some t -> value types b t)
      | Else -> byte b 0x05
      | End -> labels := List.tl !labels; byte b 0x0b
      | Br l -> indexed 0x0c (depth l)
      | Br_if l -> indexed 0x0d (depth l)
      | Br_table (ls, l) -> byte b 0x0e; vec (fun b n -> uint b (depth n)) b ls; uint b (depth l)
      | Cast_fail (l, a, c) ->
        gc 0x19; byte b 0; uint b (depth l); heap types b a; heap types b c
      | New t -> gc 0; uint b (types t)
      | Field (t, i) -> gc 2; uint b (types t); uint b i
      | Set_field (t, i) -> gc 5; uint b (types t); uint b i
      | Array_op (n, t) -> gc n; uint b (types t)
      | Array_new t -> gc 6; uint b (types t)
      | Array_fixed (t, n) -> gc 8; uint b (types t); uint b n
      | Array_get t -> gc 0x0b; uint b (types t)
      | Copy t -> gc 0x11; uint b (types t); uint b (types t)
      | Test t -> gc 0x14; heap types b t
      | Cast t -> gc 0x16; heap types b t
      | Null -> byte b 0xd0; heap types b "eq"
      | Ref_null t -> byte b 0xd0; heap types b t
      | Throw t -> indexed 0x08 (tags t)
      | Br_on_null i -> indexed 0xd5 i)
    body;
  if !labels <> [] then invalid_arg "unclosed Wasm block";
  byte b 0x0b

type import =
  | Function of value list * value list
  | Global of value
  | Tag of value list

type kind = Fn | Var | Exn

let kind = function Function _ -> Fn | Global _ -> Var | Tag _ -> Exn

type unit_ =
  { groups : (string * shape) list list;
    imports : (string * string * string * import) list;
    globals : (string * value * bool * instr list) list;
    tags : (string * value list) list;
    functions : func list;
    exports : (string * kind * string) list;
    memory : int;
    data : (int * string) list;
    table : (int * string list) list
  }

let reachable ?(external_call = ignore) ~roots functions =
  let marked = Hashtbl.create 16 in
  let defs = Hashtbl.create 16 in
  List.iter (fun f -> Hashtbl.add defs f.name f) functions;
  let rec visit n =
    if not (Hashtbl.mem marked n) then (
      Hashtbl.add marked n ();
      match Hashtbl.find_opt defs n with
      | None -> external_call n
      | Some f ->
        List.iter (function Call n | Tail n | Ref_func n -> visit n | _ -> ()) f.body)
  in
  List.iter visit roots;
  let used = Hashtbl.mem marked in
  List.filter (fun f -> used f.name) functions, used

let used_groups ?(globals = []) ?(tags = []) groups imports functions =
  let marked = Hashtbl.create 16 in
  let use t = Hashtbl.replace marked t () in
  let rec ty = function Ref t | Nullable t -> use t | Mutable t -> ty t | _ -> () in
  let signature ps rs = List.iter ty ps; List.iter ty rs in
  List.iter (fun (_, _, desc) -> match desc with
      | Function (ps, rs) -> signature ps rs
      | Tag ps -> List.iter ty ps
      | Global t -> ty t) imports;
  let body = List.iter (function
           | New t | Field (t, _) | Cast t | Test t | Array_fixed (t, _) | Array_new t
           | Array_get t | Copy t | Tail_ref t | Call_ref t | Call_indirect t | Set_field (t, _)
           | Array_op (_, t) | Ref_null t -> use t
           | Cast_fail (_, a, b) -> use a; use b
           | If (Some t) | Block_result (_, t) -> ty t
           | _ -> ()) in
  List.iter (fun (_, t, _, init) -> ty t; body init) globals;
  List.iter (fun (_, ts) -> List.iter ty ts) tags;
  List.iter (fun f ->
      signature (List.map snd (f.params @ f.locals)) f.results;
      body f.body) functions;
  List.fold_right (fun group acc ->
      if not (List.exists (fun (n, _) -> Hashtbl.mem marked n) group) then acc
      else (
        List.iter (fun (_, def) -> match def with
            | Func (ps, rs) -> signature ps rs
            | Struct fields -> List.iter ty fields
            | Array t -> ty t
            | Sub (_, parent, fields) -> Option.iter use parent; List.iter ty fields) group;
        group :: acc)) groups []

let encode_unit {groups; imports; globals; tags; functions; exports; memory; data; table} =
  let b = Buffer.create 512 in
  Buffer.add_string b "\000asm\001\000\000\000";
  let section id put items =
    if items <> [] then (byte b id; sized b (fun s -> vec put s items))
  in
  let named = List.concat groups in
  let types = index (List.map fst named) in
  let signatures = ref (List.map snd named) in
  let signature ps rs =
    let desc = Func (ps, rs) in
    match List.find_index ((=) desc) !signatures with
    | Some i -> i
    | None ->
      let i = List.length !signatures in
      signatures := !signatures @ [desc]; i
  in
  let imported k = List.filter_map (fun (_, _, name, desc) ->
      if kind desc = k then Some name else None) imports in
  let funcs = index (imported Fn
                      @ List.map (fun f -> f.name) functions) in
  let global_ids = index (imported Var @ List.map (fun (n, _, _, _) -> n) globals) in
  let tag_ids = index (imported Exn @ List.map fst tags) in
  let tag b i = byte b 0; uint b i in
  let import (m, n, _, desc) =
    let write = match desc with
      | Function (ps, rs) -> let i = signature ps rs in fun b -> byte b 0; uint b i
      | Global (Mutable t) -> fun b -> byte b 3; value types b t; byte b 1
      | Global t -> fun b -> byte b 3; value types b t; byte b 0
      | Tag ps -> let i = signature ps [] in fun b -> byte b 4; tag b i
    in
    fun b -> string b m; string b n; write b
  in
  let imports = List.map import imports in
  let sigs = List.map (fun f -> signature (List.map snd f.params) f.results) functions in
  let tag_sigs = List.map (fun (_, ps) -> signature ps []) tags in
  let extra = List.map (fun desc -> ["", desc]) (List.drop (List.length named) !signatures) in
  section 1 (fun b -> function
      | [t] -> shape types b t
      | group -> byte b 0x4e; vec (shape types) b group) (groups @ extra);
  section 2 (fun b write -> write b) imports;
  section 3 uint sigs;
  let offset b n = byte b 0x41; signed b (Int64.of_int n); byte b 0x0b in
  if table <> [] then
    section 4 (fun b n -> byte b 0x70; byte b 1; uint b n; uint b n)
      [List.fold_left (fun m (o, fs) -> max m (o + List.length fs)) 0 table];
  if memory > 0 then section 5 (fun b () -> byte b 0; uint b memory) [()];
  section 13 tag tag_sigs;
  let expr = instructions ~types ~funcs ~globals:global_ids ~tags:tag_ids in
  section 6 (fun b (_, t, mut, init) ->
      value types b t; byte b (Bool.to_int mut); expr ~locals:(index []) b init) globals;
  section 7 (fun b export -> export b)
    (List.map (fun (n, k, sym) b ->
         let code, lookup = match k with Fn -> 0, funcs | Var -> 3, global_ids | Exn -> 4, tag_ids in
         string b n; byte b code; uint b (lookup sym)) exports
     @ if memory > 0 then [fun b -> string b "memory"; byte b 2; uint b 0] else []);
  let declared = List.concat_map (fun f ->
      List.filter_map (function Ref_func n -> Some (funcs n) | _ -> None) f.body) functions
      |> List.sort_uniq compare in
  section 9 (fun b segment -> segment b)
    (List.map (fun (o, fs) b -> byte b 0; offset b o; vec (fun b f -> uint b (funcs f)) b fs) table
     @ if declared = [] then [] else [fun b -> byte b 3; byte b 0; vec uint b declared]);
  section 10 (fun b f ->
      sized b (fun b ->
          vec (fun b (_, t) -> byte b 1; value types b t) b f.locals;
          let locals = index (List.map fst (f.params @ f.locals)) in
          expr ~locals b f.body)) functions;
  section 11 (fun b (o, bytes) -> byte b 0; offset b o; string b bytes) data;
  Buffer.contents b

let encode ?(groups = []) ?(imports = []) ?(globals = []) ?(tags = []) functions =
  let export k id name = Option.map (fun n -> n, k, id) name in
  let exports =
    List.filter_map (fun f -> export Fn f.name f.export) functions
    @ List.filter_map (fun (n, e, _, _, _) -> export Var n e) globals
    @ List.filter_map (fun (n, e, _) -> export Exn n e) tags
  in
  encode_unit { groups; imports = List.map (fun (m,n,d) -> m,n,"$" ^ n,d) imports;
                globals = List.map (fun (n,_,t,m,i) -> n,t,m,i) globals;
                tags = List.map (fun (n,_,ts) -> n,ts) tags; functions; exports;
                memory = 0; data = []; table = [] }
