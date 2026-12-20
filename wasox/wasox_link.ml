open Wasox_wasm

exception Needs_runtime

module Checksum = Digest.BLAKE128

let hosts =
  [ "js", "wasox_js_arg", Function ([], [I64]);
    "js", "wasox_js_print_i64", Function ([I64], []) ]

let host_call = function
  | "$wasox_print_float" -> [Op "i64.reinterpret_f64"; Call "$wasox_js_print_i64"; I32_const 0; Op "ref.i31"]
  | "$wasox_print_int" -> [Call "$wasox_js_print_i64"; I32_const 0; Op "ref.i31"]
  | "$wasox_arg" -> [Op "drop"; Call "$wasox_js_arg"]
  | name -> [Call name]

let close functions f =
  let closed name =
    List.exists (fun f -> f.name = name && not (List.mem (Get "$closure") f.body)) functions
  in
  let rec lower = function
    | Results { values; _ } :: rest ->
      Op "drop" :: List.map (fun n -> Set n) values @ lower rest
    | I64_const 0L :: Call "$box_int" :: Op "ref.as_non_null" :: Call "$wasox_arg" :: rest ->
      Call "$wasox_js_arg" :: lower rest
    | Global_get _ :: ((Call n | Tail n) as call) :: rest when closed n ->
      Null :: call :: lower rest
    | Call n :: rest -> host_call n @ lower rest
    | i :: rest -> i :: lower rest
    | [] -> []
  in
  let body = lower f.body in
  let locals = List.filter (fun (n, _) -> List.mem (Set n) body || List.mem (Get n) body) f.locals in
  { f with body; locals }

let startup module_name body =
  let rec allocations acc = function
    | Ref_func _ :: Ref_func _ :: New _ :: Global_set g :: rest
    | Ref_func _ :: New _ :: Global_set g :: rest -> allocations (g :: acc) rest
    | rest -> acc, rest
  in
  let closures, body = allocations [] body in
  let rec fields n = function
    | Op "ref.as_non_null" :: Global_get g :: rest when n > 0 && List.mem g closures ->
      fields (n - 1) rest
    | Op "ref.i31" :: I32_const _ :: rest when n = 0 -> List.rev rest
    | _ -> raise Needs_runtime
  in
  match List.rev body with
  | Op "return" :: Null :: Global_get m :: Global_set g :: Array_fixed ("$block", n) :: rest
    when m = module_name && g = m -> fields (n - 1) rest
  | _ -> raise Needs_runtime

let write_function b f =
  let write_type = value (fun _ -> raise Needs_runtime) in
  string b f.name;
  string b (Option.value f.export ~default:"");
  vec write_type b (List.map snd f.params);
  vec write_type b f.results;
  vec write_type b (List.map snd f.locals);
  let local = index (List.map fst (f.params @ f.locals)) in
  let named opcode n = byte b opcode; string b n in
  vec (fun b -> function
      | Op "ref.i31" -> byte b 0xfb
      | Op name ->
        (match List.assoc_opt name opcodes with
         | Some code -> byte b code
         | None -> raise Needs_runtime)
      | I32_const n -> byte b 0x41; Buffer.add_int32_le b (Int32.of_int n)
      | I64_const n -> byte b 0x42; Buffer.add_int64_le b n
      | Get n -> byte b 0x20; uint b (local n)
      | Set n -> byte b 0x21; uint b (local n)
      | Call n -> named 0x10 n | Tail n -> named 0x12 n
      | Block n -> named 0x02 n | Loop n -> named 0x03 n | Br n -> named 0x0c n
      | If None -> byte b 0x04 | Else -> byte b 0x05 | End -> byte b 0x0b
      | Null -> byte b 0xd0
      | _ -> raise Needs_runtime) b f.body

let standalone ~module_name functions =
  try
    let init = List.find (fun f -> f.name = "$init") functions in
    let start = func ~export:"_initialize" "$initialize" [] [] ~locals:init.locals
        (startup module_name init.body) in
    let roots = List.filter_map (fun f -> Option.map (fun _ -> f.name) f.export) functions in
    let functions = List.map (close functions) (start :: functions) in
    let external_call name =
      if not (List.exists (fun (_, n, _) -> "$" ^ n = name) hosts) then raise Needs_runtime
    in
    let functions, _ = reachable ~external_call ~roots:("$initialize" :: roots) functions in
    let link = Buffer.create 256 in
    string link "wasox.link";
    byte link 1;
    vec write_function link functions;
    Some (Buffer.contents link)
  with Needs_runtime -> None

let with_metadata wasm link =
  let b = Buffer.create (String.length wasm + String.length link + 24) in
  Buffer.add_string b wasm;
  byte b 0;
  uint b (String.length link + Checksum.hash_length);
  Buffer.add_string b link;
  Buffer.add_string b (Checksum.string (Buffer.contents b));
  Buffer.contents b

let invalid () = invalid_arg "incompatible wasox.link section; rebuild the unit"

let read_functions data =
  let pos = ref 0 in
  let take n =
    let i = !pos in
    if n > String.length data - i then invalid ();
    pos := i + n; i
  in
  let byte () = Char.code data.[take 1] in
  let rec uint shift =
    if shift > 28 then invalid ();
    let n = byte () in
    ((n land 127) lsl shift) lor (if n < 128 then 0 else uint (shift + 7))
  in
  let string () = let n = uint 0 in String.sub data (take n) n in
  let vec read =
    let n = uint 0 in
    if n > String.length data - !pos then invalid ();
    List.init n (fun _ -> read ())
  in
  let ty () = match byte () with
    | 0x7f -> I32 | 0x7e -> I64 | 0x7d -> F32 | 0x7c -> F64 | 0x7b -> V128 | 0x6d -> Eqref
    | _ -> invalid ()
  in
  let read () =
    let name = string () in
    let export = match string () with "" -> None | s -> Some s in
    let bindings offset = List.mapi (fun i t -> string_of_int (i + offset), t) (vec ty) in
    let params = bindings 0 in
    let results = vec ty in
    let locals = bindings (List.length params) in
    let local () = string_of_int (uint 0) in
    let instruction () = match byte () with
      | 0xfb -> Op "ref.i31"
      | 0x41 -> I32_const (Int32.to_int (String.get_int32_le data (take 4)))
      | 0x42 -> I64_const (String.get_int64_le data (take 8))
      | 0x20 -> Get (local ()) | 0x21 -> Set (local ())
      | 0x10 -> Call (string ()) | 0x12 -> Tail (string ())
      | 0x02 -> Block (string ()) | 0x03 -> Loop (string ()) | 0x0c -> Br (string ())
      | 0x04 -> If None | 0x05 -> Else | 0x0b -> End | 0xd0 -> Null
      | n -> match List.find_opt (fun (_, code) -> code = n) opcodes with
        | Some (name, _) -> Op name
        | None -> invalid ()
    in
    func ?export ~locals name params results (vec instruction)
  in
  if byte () <> 1 then invalid ();
  let functions = vec read in
  if !pos <> String.length data then invalid ();
  functions

let private_results functions =
  let fixed = Hashtbl.create 16 in
  List.iter (fun f ->
      List.iter (function
          | Tail n -> Hashtbl.replace fixed n (); Hashtbl.replace fixed f.name ()
          | _ -> ()) f.body) functions;
  let private_ f = f.export = None && not (Hashtbl.mem fixed f.name) in
  let single = List.filter_map (fun f ->
      match f.results with
      | [_; Eqref] when private_ f -> Some f.name
      | _ -> None) functions in
  List.map (fun f ->
      let narrow = List.mem f.name single in
      let rec lower = function
        | Call n :: Op "drop" :: rest when List.mem n single -> Call n :: lower rest
        | Null :: Op "return" :: rest when narrow -> Op "return" :: lower rest
        | i :: rest -> i :: lower rest
        | [] -> []
      in
      let results = if narrow then [List.hd f.results] else f.results in
      { f with results; body = lower f.body }) functions

let link ~size keep wasm =
  let length = String.length wasm - Checksum.hash_length in
  let offset = String.length wasm - size in
  if size <= Checksum.hash_length || offset < 8 ||
     not (Checksum.equal (Checksum.substring wasm 0 length) (String.sub wasm length Checksum.hash_length))
  then invalid ();
  let functions = read_functions (String.sub wasm offset (length - offset)) in
  let keep = "_initialize" :: keep in
  let roots = List.map (fun n ->
      match List.find_opt (fun f -> f.export = Some n) functions with
      | Some f -> f.name
      | None -> invalid ()) keep in
  let live, used = reachable ~roots functions in
  let imports = List.filter (fun (_, n, _) -> used ("$" ^ n)) hosts in
  let select f =
    if Option.fold ~none:false ~some:(fun n -> List.mem n keep) f.export then f
    else { f with export = None }
  in
  encode ~imports (private_results (List.map select live))
