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

let startup body =
  let rec allocations acc = function
    | Ref_func a :: Ref_func b :: New t :: Global_set g :: rest ->
      allocations ((g, [Ref_func a; Ref_func b; New t]) :: acc) rest
    | Ref_func a :: New t :: Global_set g :: rest ->
      allocations ((g, [Ref_func a; New t]) :: acc) rest
    | rest -> acc, rest
  in
  let closures, body = allocations [] body in
  let rec fields acc n = function
    | Op "ref.as_non_null" :: Global_get g :: rest when n > 0 && List.mem_assoc g closures ->
      fields (Global_get g :: Op "ref.as_non_null" :: acc) (n - 1) rest
    | Op "ref.i31" :: I32_const tag :: rest when n = 0 ->
      I32_const tag :: Op "ref.i31" :: acc, List.rev rest
    | _ -> raise Needs_runtime
  in
  match List.rev body with
  | Op "return" :: (Null | Ref_null "eq") :: Global_get m :: Global_set g
    :: (Array_fixed (_, n) as array) :: rest when g = m ->
    let block, effects = fields [array] (n - 1) rest in
    m, List.rev_append closures [m,block], effects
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
    let name, _, body = startup init.body in
    if name <> module_name then raise Needs_runtime;
    let start = func ~export:"_initialize" "$initialize" [] [] ~locals:init.locals
        body in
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

let unit_metadata =
  let b = Buffer.create 16 in
  string b "wasox.link";
  byte b 2;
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

let metadata ~size wasm =
  let length = String.length wasm - Checksum.hash_length in
  let offset = String.length wasm - size in
  if size <= Checksum.hash_length || offset < 8 ||
     not (Checksum.equal (Checksum.substring wasm 0 length) (String.sub wasm length Checksum.hash_length))
  then invalid ();
  let payload = String.sub wasm offset (length - offset) in
  match payload.[0] with
  | '\001' -> Some (read_functions payload)
  | '\002' when String.length payload = 1 -> None
  | _ -> invalid ()

let link_closed keep functions =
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

let describe =
  let fields kind ts =
    String.concat "" (List.map (fun t -> " (" ^ kind ^ " " ^ value_name t ^ ")") ts)
  in
  function
  | Function (ps,rs) -> "(func" ^ fields "param" ps ^ fields "result" rs ^ ")"
  | Global t -> "(global " ^ value_name t ^ ")"
  | Tag ps -> "(tag" ^ fields "param" ps ^ ")"

let references resolve = List.map (function
    | Call n -> Call (resolve n)
    | Tail n -> Tail (resolve n)
    | Ref_func n -> Ref_func (resolve n)
    | Global_get n -> Global_get (resolve n)
    | Global_set n -> Global_set (resolve n)
    | Throw n -> Throw (resolve n)
    | Try catches ->
      Try (List.map (fun (t,l) -> Option.map resolve t,l) catches)
    | i -> i)

let combine ~runtime keep inputs =
  let pool = Wasox_decode.pool () in
  let symbols = Hashtbl.create 64 and types = Hashtbl.create 64 in
  let dependencies = Hashtbl.create 64 and imports = Hashtbl.create 32 in
  let load namespace prefix (file,bytes) =
    let u =
      try Wasox_decode.read pool ~prefix bytes
      with Invalid_argument msg -> invalid_arg (file ^ ": " ^ msg)
    in
    let define id ty body =
      Hashtbl.add types id ty;
      Hashtbl.add dependencies id body
    in
    List.iter (fun f -> define f.name (Function (List.map snd f.params, f.results)) f.body)
      u.functions;
    List.iter (fun (id,t,mut,init) ->
        define id (Global (if mut then Mutable t else t)) init) u.globals;
    List.iter (fun (id,params) -> define id (Tag params) []) u.tags;
    List.iter (fun (m,n,id,desc) ->
        Hashtbl.add types id desc;
        Hashtbl.add imports id (file,m,n,desc)) u.imports;
    List.iter (fun (name,_,id) ->
        match Hashtbl.find_opt symbols (namespace,name) with
        | None -> Hashtbl.add symbols (namespace,name) (file,id)
        | Some (other,_) ->
          invalid_arg (Printf.sprintf "duplicate definition %s.%s in %s and %s"
                         namespace name other file)) u.exports;
    u
  in
  let units = List.mapi (fun i -> load "OCaml" (Printf.sprintf "u%d." i)) inputs in
  let stores = Hashtbl.create 8 and closed = Hashtbl.create 32 in
  let analyze u =
    List.iter (fun f ->
        match List.rev f.params with
        | (x,Eqref) :: _ when not (List.mem (Get x) f.body) ->
          Hashtbl.add closed f.name ()
        | _ -> ()) u.functions;
    List.iter (fun (n,k,id) ->
        if k = Fn && String.ends_with ~suffix:".init" n then
          match Hashtbl.find_opt dependencies id with
          | Some [Call init; Op "drop"; Op "drop"]
          | Some [Call init; Set "0"; Op "drop"; Get "0"; Br_on_null 0; Throw _]
            when Hashtbl.mem dependencies init ->
            (try
               let _, assignments, effects = startup (Hashtbl.find dependencies init) in
               if effects = [] && List.for_all (fun (g,_) -> Hashtbl.mem dependencies g) assignments
               then (
                 Hashtbl.add stores id assignments;
                 Hashtbl.replace dependencies id [];
                 List.iter (fun (g,body) ->
                     Hashtbl.replace dependencies g (body @ Hashtbl.find dependencies g))
                   assignments)
             with Needs_runtime -> ())
          | _ -> ()) u.exports
  in
  List.iter analyze units;
  let unused_argument id =
    match Hashtbl.find_opt imports id with
    | Some (_,m,n,_) ->
      (match Hashtbl.find_opt symbols (m,n) with
       | Some (_,target) -> Hashtbl.mem closed target
       | None -> false)
    | None -> Hashtbl.mem closed id
  in
  let rec trim = function
    | Global_get _ :: ((Call f | Tail f) as call) :: rest when unused_argument f ->
      Null :: call :: trim rest
    | i :: rest -> i :: trim rest
    | [] -> []
  in
  List.iter (fun u -> List.iter (fun f ->
      if not (Hashtbl.mem stores f.name) then Hashtbl.replace dependencies f.name (trim f.body))
      u.functions) units;
  let library file =
    let path = Filename.concat runtime file in
    load "env" file (path,In_channel.with_open_bin path In_channel.input_all)
  in
  let stubs = library "stubs.wasm" in
  let support = library "runtime.wasm" in
  let all = stubs :: support :: units in
  let marked = Hashtbl.create 64 and aliases = Hashtbl.create 32 in
  let required = Hashtbl.create 16 in
  let rec visit id =
    if not (Hashtbl.mem marked id) then (
      Hashtbl.add marked id ();
      match Hashtbl.find_opt imports id with
      | None ->
        ignore (references (fun n -> visit n; n) (Hashtbl.find dependencies id))
      | Some (_, "js", _, _) -> ()
      | Some (file,m,n,expected) ->
        let target = require file m n expected in
        Hashtbl.add aliases id target)
  and require file m n expected =
    let error detail =
      invalid_arg (Printf.sprintf "%s requires %s.%s %s: %s" file m n (describe expected) detail)
    in
    match Hashtbl.find_opt symbols (m,n) with
    | None -> error "unresolved import"
    | Some (provider,id) ->
      let actual = Hashtbl.find types id in
      if actual <> expected then error (provider ^ " provides " ^ describe actual);
      if m = "env" && provider <> Filename.concat runtime "stubs.wasm" then
        Hashtbl.replace required n ();
      visit id;
      id
  in
  let roots = List.map (fun name ->
      match Hashtbl.find_opt symbols ("OCaml",name) with
      | None -> invalid_arg ("unknown export: " ^ name)
      | Some (_,id) -> visit id; name,kind (Hashtbl.find types id),id) keep in
  let start suffix =
    List.concat_map (fun u ->
        List.filter_map (fun (n,_,_) ->
            if String.ends_with ~suffix n then
              Some (Call (require "startup" "OCaml" n (Function ([],[]))))
            else None) u.exports) units
  in
  let inits = start ".init" in
  if inits = [] then invalid_arg "no unit initializers";
  let needs action =
    Hashtbl.fold (fun n () yes -> yes || Wasox_runtime.operation n = action) required false
  in
  let registrations =
    (if needs Copy then start ".register_copy" else [])
    @ (if needs Arity then start ".register_arity" else [])
  in
  let calls = registrations @ inits in
  let init = func "$initialize" [] [] in
  let startup =
    if List.exists (Hashtbl.mem required)
        ["ocaml_exception"; "caml_sys_exit"; "caml_unix_exit"; "unix_exit"] then
      let main = require "startup" "env" "caml_main" (Function ([Ref "func"],[])) in
      [func "$start" [] [Ref "eq"] (calls @ [I32_const 0; Op "ref.i31"]);
       init [Ref_func "$start"; Call main]]
    else [init calls]
  in
  let live = Hashtbl.mem marked in
  let rec resolve id =
    match Hashtbl.find_opt aliases id with
    | Some target ->
      Hashtbl.remove aliases id;
      let target = resolve target in
      if id = target then invalid_arg "cyclic Wasm imports";
      Hashtbl.add aliases id target;
      target
    | None -> id
  in
  let imports = List.concat_map (fun u ->
      List.filter (fun (m,_,id,_) -> m = "js" && live id) u.imports) all in
  let globals = List.concat_map (fun u ->
      List.filter_map (fun (id,t,mut,init) ->
          if live id then Some (id,t,mut,references resolve init) else None) u.globals) all in
  let tags = List.concat_map (fun u -> List.filter (fun (id,_) -> live id) u.tags) all in
  let functions = List.concat_map (fun u ->
       List.filter_map (fun f ->
           if not (live f.name) then None else
           let body = match Hashtbl.find_opt stores f.name with
             | Some assignments -> List.concat_map (fun (g,code) ->
                 if live g then code @ [Global_set g] else []) assignments
             | None -> Hashtbl.find dependencies f.name
           in
           Some {f with body = references resolve body})
        u.functions) all @ List.map (fun f -> {f with body = references resolve f.body}) startup in
  let exports = ("_initialize",Fn,"$initialize") ::
                List.map (fun (n,k,id) -> n,k,resolve id) roots in
  let groups = used_groups ~globals ~tags (List.rev pool.groups)
      (List.map (fun (m,n,_,d) -> m,n,d) imports) functions in
  let code = encode_unit {groups;imports;globals;tags;functions;exports} in
  code, List.sort compare (List.of_seq (Hashtbl.to_seq_keys required))

let link ~runtime keep inputs =
  let units = List.map (fun (file,size,bytes) ->
      let info =
        if size = 0 then None
        else try metadata ~size bytes with Invalid_argument msg -> invalid_arg (file ^ ": " ^ msg)
      in
      (file,bytes),info) inputs
  in
  match units with
  | [_,Some functions] when List.for_all (fun n ->
      List.exists (fun f -> f.export = Some n) functions) keep ->
    link_closed keep functions, []
  | _ -> combine ~runtime keep (List.map fst units)
