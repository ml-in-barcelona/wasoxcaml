type value =
  | I32 | I64 | F32 | F64 | V128 | I8 | Eqref | Ref of string | Nullable of string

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

let value_name = function
  | I32 -> "i32" | I64 -> "i64" | F32 -> "f32" | F64 -> "f64" | V128 -> "v128"
  | I8 -> "i8" | Eqref -> "eqref"
  | Ref n -> "(ref " ^ n ^ ")" | Nullable n -> "(ref null " ^ n ^ ")"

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
  | "eq" -> byte b 0x6d
  | "i31" -> byte b 0x6c
  | n -> signed b (Int64.of_int (types n))

let value types b = function
  | I32 -> byte b 0x7f | I64 -> byte b 0x7e | F32 -> byte b 0x7d
  | F64 -> byte b 0x7c | V128 -> byte b 0x7b | I8 -> byte b 0x78
  | Eqref -> byte b 0x6d
  | Ref n -> byte b 0x64; heap types b n
  | Nullable n -> byte b 0x63; heap types b n

let shape types b (_, desc) =
  let field b v = value types b v; byte b 0 in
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
  [ "unreachable", 0x00; "return", 0x0f; "drop", 0x1a;
    "i32.eqz", 0x45; "i32.eq", 0x46; "i64.eq", 0x51; "i64.ne", 0x52;
    "i64.lt_s", 0x53; "i64.lt_u", 0x54; "i64.gt_s", 0x55; "i64.gt_u", 0x56;
    "i64.le_s", 0x57; "i64.le_u", 0x58; "i64.ge_s", 0x59; "i64.ge_u", 0x5a;
    "i32.add", 0x6a; "i64.add", 0x7c; "i64.sub", 0x7d; "i64.mul", 0x7e;
    "i64.div_s", 0x7f; "i64.div_u", 0x80; "i64.rem_s", 0x81; "i64.rem_u", 0x82;
    "i64.and", 0x83; "i64.or", 0x84; "i64.xor", 0x85;
    "i64.shl", 0x86; "i64.shr_s", 0x87; "i64.shr_u", 0x88;
    "f64.add", 0xa0; "f64.sub", 0xa1; "f64.mul", 0xa2; "f64.div", 0xa3;
    "i32.wrap_i64", 0xa7; "i64.extend_i32_s", 0xac; "i64.extend_i32_u", 0xad;
    "f64.convert_i64_s", 0xb9; "i64.reinterpret_f64", 0xbd; "f64.reinterpret_i64", 0xbf;
    "ref.is_null", 0xd1; "ref.as_non_null", 0xd4 ]

let instructions ~types ~funcs ~globals ~tags ~locals b body =
  let labels = ref [] in
  let gc n = byte b 0xfb; uint b n in
  let indexed op idx = byte b op; uint b idx in
  let enter op label = labels := label :: !labels; byte b op in
  List.iter (function
      | Results _ -> invalid_arg "unlowered call results"
      | Wat text -> invalid_arg ("unencoded instruction: " ^ text)
      | Op "ref.i31" -> gc 0x1c
      | Op "i31.get_s" -> gc 0x1d
      | Op "array.len" -> gc 0x0f
      | Op name -> byte b (List.assoc name opcodes)
      | I32_const n -> byte b 0x41; signed b (Int64.of_int n)
      | I64_const n -> byte b 0x42; signed b n
      | Get x -> indexed 0x20 (locals x) | Set x -> indexed 0x21 (locals x)
      | Global_get x -> indexed 0x23 (globals x) | Global_set x -> indexed 0x24 (globals x)
      | Call f -> indexed 0x10 (funcs f) | Tail f -> indexed 0x12 (funcs f)
      | Tail_ref t -> indexed 0x15 (types t) | Ref_func f -> indexed 0xd2 (funcs f)
      | Block l -> enter 0x02 l; byte b 0x40 | Loop l -> enter 0x03 l; byte b 0x40
      | If result -> enter 0x04 ""; (match result with None -> byte b 0x40 | Some t -> value types b t)
      | Else -> byte b 0x05
      | End -> labels := List.tl !labels; byte b 0x0b
      | Br l -> indexed 0x0c (Option.get (List.find_index (String.equal l) !labels))
      | New t -> gc 0; uint b (types t)
      | Field (t, i) -> gc 2; uint b (types t); uint b i
      | Array_new t -> gc 6; uint b (types t)
      | Array_fixed (t, n) -> gc 8; uint b (types t); uint b n
      | Array_get t -> gc 0x0b; uint b (types t)
      | Copy t -> gc 0x11; uint b (types t); uint b (types t)
      | Test t -> gc 0x14; heap types b t
      | Cast t -> gc 0x16; heap types b t
      | Null -> byte b 0xd0; heap types b "eq"
      | Throw t -> indexed 0x08 (tags t)
      | Br_on_null i -> indexed 0xd5 i)
    body;
  if !labels <> [] then invalid_arg "unclosed Wasm block";
  byte b 0x0b

type import =
  | Function of value list * value list
  | Global of value
  | Tag of value list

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

let used_groups groups imports functions =
  let marked = Hashtbl.create 16 in
  let use t = Hashtbl.replace marked t () in
  let ty = function Ref t | Nullable t -> use t | _ -> () in
  let signature ps rs = List.iter ty ps; List.iter ty rs in
  List.iter (fun (_, _, desc) -> match desc with
      | Function (ps, rs) -> signature ps rs
      | Tag ps -> List.iter ty ps
      | Global t -> ty t) imports;
  List.iter (fun f ->
      signature (List.map snd (f.params @ f.locals)) f.results;
      List.iter (function
          | New t | Field (t, _) | Cast t | Test t | Array_fixed (t, _) | Array_new t
          | Array_get t | Copy t | Tail_ref t -> use t
          | If (Some t) -> ty t
          | _ -> ()) f.body) functions;
  List.fold_right (fun group acc ->
      if not (List.exists (fun (n, _) -> Hashtbl.mem marked n) group) then acc
      else (
        List.iter (fun (_, def) -> match def with
            | Func (ps, rs) -> signature ps rs
            | Struct fields -> List.iter ty fields
            | Array t -> ty t
            | Sub (_, parent, fields) -> Option.iter use parent; List.iter ty fields) group;
        group :: acc)) groups []

let encode ?(groups = []) ?(imports = []) ?(globals = []) ?(tags = []) functions =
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
  let imported select = List.filter_map (fun (_, name, desc) ->
      if select desc then Some ("$" ^ name) else None) imports in
  let funcs = index (imported (function Function _ -> true | _ -> false)
                     @ List.map (fun f -> f.name) functions) in
  let global_ids = index (imported (function Global _ -> true | _ -> false)
                          @ List.map (fun (n, _, _, _, _) -> n) globals) in
  let tag_ids = index (imported (function Tag _ -> true | _ -> false)
                       @ List.map (fun (n, _, _) -> n) tags) in
  let tag b i = byte b 0; uint b i in
  let import (m, n, desc) =
    let write = match desc with
      | Function (ps, rs) -> let i = signature ps rs in fun b -> byte b 0; uint b i
      | Global t -> fun b -> byte b 3; value types b t; byte b 0
      | Tag ps -> let i = signature ps [] in fun b -> byte b 4; tag b i
    in
    fun b -> string b m; string b n; write b
  in
  let imports = List.map import imports in
  let sigs = List.map (fun f -> signature (List.map snd f.params) f.results) functions in
  let tag_sigs = List.map (fun (_, _, ps) -> signature ps []) tags in
  let extra = List.map (fun desc -> ["", desc]) (List.drop (List.length named) !signatures) in
  section 1 (fun b -> function
      | [t] -> shape types b t
      | group -> byte b 0x4e; vec (shape types) b group) (groups @ extra);
  section 2 (fun b write -> write b) imports;
  section 3 uint sigs;
  section 13 tag tag_sigs;
  let expr = instructions ~types ~funcs ~globals:global_ids ~tags:tag_ids in
  section 6 (fun b (_, _, t, mut, init) ->
      value types b t; byte b (Bool.to_int mut); expr ~locals:(index []) b init) globals;
  let export kind id name = Option.map (fun n -> n, kind, id) name in
  section 7 (fun b (n, kind, id) -> string b n; byte b kind; uint b id)
    (List.filter_map (fun f -> export 0 (funcs f.name) f.export) functions
     @ List.filter_map (fun (n, e, _, _, _) -> export 3 (global_ids n) e) globals
     @ List.filter_map (fun (n, e, _) -> export 4 (tag_ids n) e) tags);
  let declared = List.concat_map (fun f ->
      List.filter_map (function Ref_func n -> Some (funcs n) | _ -> None) f.body) functions
      |> List.sort_uniq compare in
  if declared <> [] then section 9 (fun b ids -> byte b 3; byte b 0; vec uint b ids) [declared];
  section 10 (fun b f ->
      sized b (fun b ->
          vec (fun b (_, t) -> byte b 1; value types b t) b f.locals;
          let locals = index (List.map fst (f.params @ f.locals)) in
          expr ~locals b f.body)) functions;
  Buffer.contents b
