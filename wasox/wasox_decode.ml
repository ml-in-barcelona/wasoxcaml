open Wasox_wasm

type pool =
  { interned : (shape list, string list) Hashtbl.t;
    mutable groups : (string * shape) list list }

let pool () = { interned = Hashtbl.create 32; groups = [] }

let map_shape name =
  let rec ty = function
    | Ref t -> Ref (name t) | Nullable t -> Nullable (name t)
    | Mutable t -> Mutable (ty t)
    | v -> v
  in
  function
  | Func (ps, rs) -> Func (List.map ty ps, List.map ty rs)
  | Struct ts -> Struct (List.map ty ts)
  | Array t -> Array (ty t)
  | Sub (final, parent, ts) -> Sub (final, Option.map name parent, List.map ty ts)

let intern pool shapes =
  match Hashtbl.find_opt pool.interned shapes with
  | Some names -> names
  | None ->
    let group = Hashtbl.length pool.interned in
    let names = List.mapi (fun i _ -> Printf.sprintf "$t%d.%d" group i) shapes in
    let resolve t = match int_of_string_opt t with Some i -> List.nth names i | None -> t in
    pool.groups <- List.combine names (List.map (map_shape resolve) shapes) :: pool.groups;
    Hashtbl.add pool.interned shapes names;
    names

let read pool ~prefix bytes =
  let pos = ref 0 in
  let bad msg = invalid_arg (Printf.sprintf "Wasm byte %d: %s; rebuild the unit" !pos msg) in
  let take n =
    let i = !pos in
    if n < 0 || n > String.length bytes - i then bad "truncated input";
    pos := i + n; i
  in
  let byte () = Char.code bytes.[take 1] in
  let expect n = if byte () <> n then bad "unexpected encoding" in
  let rec leb signed shift =
    if shift > 63 then bad "invalid integer";
    let n = byte () in
    if n < 128 then Int64.of_int (if signed && n >= 64 then n - 128 else n)
    else Int64.logor (Int64.of_int (n land 127)) (Int64.shift_left (leb signed (shift + 7)) 7)
  in
  let uint () = Int64.to_int (leb false 0) in
  let num () = string_of_int (uint ()) in
  let ident k i = prefix ^ k ^ string_of_int i in
  let symbol k = ident k (uint ()) in
  let string () = let n = uint () in String.sub bytes (take n) n in
  let vec read =
    let n = uint () in
    if n > String.length bytes - !pos then bad "invalid vector";
    List.init n (fun _ -> read ())
  in
  let limit () =
    let n = uint () in
    if n > String.length bytes - !pos then bad "truncated section";
    !pos + n
  in
  let types = Hashtbl.create 32 and signatures = Hashtbl.create 16 in
  let type_name i =
    match Hashtbl.find_opt types i with
    | Some name -> name
    | None -> string_of_int (i - Hashtbl.length types)
  in
  let idx () = type_name (uint ()) in
  let heap () =
    match Int64.to_int (leb true 0) with
    | -16 -> "func" | -17 -> "extern" | -19 -> "eq" | -20 -> "i31" | -22 -> "array"
    | n when n >= 0 -> type_name n
    | _ -> bad "heap type"
  in
  let value = function
    | 0x7f -> I32 | 0x7e -> I64 | 0x7d -> F32 | 0x7c -> F64 | 0x7b -> V128
    | 0x78 -> I8 | 0x6d -> Eqref | 0x6f -> Nullable "extern"
    | 0x64 -> Ref (heap ())
    | 0x63 -> (match heap () with "eq" -> Eqref | t -> Nullable t)
    | _ -> bad "value type"
  in
  let ty () = value (byte ()) in
  let field () = let t = ty () in match byte () with
    | 0 -> t | 1 -> Mutable t | _ -> bad "mutability"
  in
  let shape = function
    | 0x60 -> let ps = vec ty in Func (ps, vec ty)
    | 0x5e -> let t = ty () in expect 1; Array t
    | 0x5f -> Struct (vec field)
    | (0x4f | 0x50) as code ->
      let parent = match vec idx with [] -> None | [t] -> Some t | _ -> bad "supertypes" in
      expect 0x5f; Sub (code = 0x4f, parent, vec field)
    | _ -> bad "type declaration"
  in
  let group () =
    let shapes = match byte () with
      | 0x4e -> vec (fun () -> shape (byte ()))
      | code -> [shape code]
    in
    let names = intern pool shapes in
    let resolve t = match int_of_string_opt t with Some i -> List.nth names i | None -> t in
    List.iter2 (fun n desc ->
        let i = Hashtbl.length types in
        Hashtbl.add types i n;
        match map_shape resolve desc with
        | Func (ps,rs) -> Hashtbl.add signatures i (ps,rs)
        | _ -> ()) names shapes
  in
  let signature () =
    match Hashtbl.find_opt signatures (uint ()) with
    | Some s -> s | None -> bad "function signature"
  in
  let tag () = expect 0; fst (signature ()) in
  let f = ref 0 and g = ref 0 and t = ref 0 in
  let next k count = let n = ident k !count in incr count; n in
  let import () =
    let m = string () in
    let n = string () in
    match byte () with
    | 0 -> let ps,rs = signature () in m,n,next "f" f,Function (ps,rs)
    | 3 -> m,n,next "g" g,Global (field ())
    | 4 -> m,n,next "t" t,Tag (tag ())
    | _ -> bad "import kind"
  in
  let export () =
    let n = string () in
    match byte () with
    | 0 -> Some (n,Fn,symbol "f") | 3 -> Some (n,Var,symbol "g") | 4 -> Some (n,Exn,symbol "t")
    | 1 | 2 -> ignore (uint ()); None
    | _ -> bad "export kind"
  in
  let op table code = match List.find_opt (fun (_,c) -> c = code) table with
    | Some (s,_) -> Op s | None -> bad (Printf.sprintf "unsupported opcode 0x%x" code)
  in
  let gc () = match uint () with
    | 0 -> New (idx ())
    | 2 -> let n = idx () in Field (n, uint ())
    | 5 -> let n = idx () in Set_field (n, uint ())
    | 6 -> Array_new (idx ())
    | 8 -> let n = idx () in Array_fixed (n, uint ())
    | 11 -> Array_get (idx ())
    | (7 | 12 | 13 | 14 | 16) as code -> Array_op (code, idx ())
    | 15 -> Op "array.len"
    | 17 -> let n = idx () in if idx () <> n then bad "array.copy"; Copy n
    | 20 -> Test (heap ()) | 22 -> Cast (heap ())
    | 25 -> expect 0; let l = num () in let a = heap () in Cast_fail (l,a,heap ())
    | 26 -> Op "any.convert_extern" | 27 -> Op "extern.convert_any"
    | 28 -> Op "ref.i31" | 29 -> Op "i31.get_s" | 30 -> Op "i31.get_u"
    | _ -> bad "GC instruction"
  in
  let catch () =
    let tag = match byte () with 0 -> Some (symbol "t") | 2 -> None | _ -> bad "catch" in
    tag, num ()
  in
  let result () = match byte () with 0x40 -> None | c -> Some (value c) in
  let i64 () = String.get_int64_le bytes (take 8) in
  let instruction = function
    | 0x02 -> (match result () with Some t -> Block_result ("",t) | None -> Block "")
    | 0x03 -> expect 0x40; Loop ""
    | 0x04 -> If (result ()) | 0x05 -> Else | 0x08 -> Throw (symbol "t")
    | 0x0b -> End | 0x0c -> Br (num ()) | 0x0d -> Br_if (num ())
    | 0x0e -> let ls = vec num in Br_table (ls,num ())
    | 0x10 -> Call (symbol "f") | 0x12 -> Tail (symbol "f")
    | 0x14 -> Call_ref (idx ()) | 0x15 -> Tail_ref (idx ())
    | 0x1f -> expect 0x40; Try (vec catch)
    | 0x20 -> Get (num ()) | 0x21 -> Set (num ()) | 0x22 -> Tee (num ())
    | 0x23 -> Global_get (symbol "g") | 0x24 -> Global_set (symbol "g")
    | 0x41 -> I32_const (Int64.to_int (leb true 0)) | 0x42 -> I64_const (leb true 0)
    | 0x43 -> Float32 (String.get_int32_le bytes (take 4)) | 0x44 -> Float64 (i64 ())
    | 0xd0 -> Ref_null (heap ()) | 0xd2 -> Ref_func (symbol "f")
    | 0xd5 -> Br_on_null (uint ())
    | 0xfb -> gc ()
    | 0xfc ->
      (match op saturating (uint ()) with
       | Op "memory.copy" as i -> expect 0; expect 0; i
       | Op "memory.fill" as i -> expect 0; i
       | i -> i)
    | 0x11 -> let t = idx () in if uint () <> 0 then bad "unexpected encoding"; Call_indirect t
    | 0xfd -> expect 12; let a = i64 () in Vector (a, i64 ())
    | 0x3f -> expect 0; Op "memory.size" | 0x40 -> expect 0; Op "memory.grow"
    | code when List.exists (fun (_, (c, _)) -> c = code) memory_ops ->
      let name, _ = List.find (fun (_, (c, _)) -> c = code) memory_ops in
      ignore (uint ());
      Memory (name, uint ())
    | code -> op opcodes code
  in
  let rec expr depth acc =
    match instruction (byte ()) with
    | End when depth = 0 -> List.rev acc
    | i ->
      let depth = match i with
        | If _ | Block _ | Block_result _ | Loop _ | Try _ -> depth + 1
        | End -> depth - 1 | _ -> depth
      in expr depth (i :: acc)
  in
  let global () =
    let ty, mut = match field () with Mutable t -> t,true | t -> t,false in
    next "g" g,ty,mut,expr 0 []
  in
  let sigs = ref [] in
  let code () =
    let stop = limit () in
    let ps,rs = match !sigs with
      | s :: rest -> sigs := rest; s | [] -> bad "extra function"
    in
    let params = List.mapi (fun i t -> string_of_int i,t) ps in
    let offset = ref (List.length ps) in
    let locals = vec (fun () ->
        let n = uint () in
        if n > 50000 - !offset then bad "too many locals";
        let t = ty () in
        List.init n (fun _ -> let i = !offset in incr offset; string_of_int i,t))
      |> List.concat in
    let body = expr 0 [] in
    if !pos <> stop then bad "function size";
    func ~locals (next "f" f) params rs body
  in
  let unit_ = ref {groups=[]; imports=[]; globals=[]; tags=[]; functions=[]; exports=[];
                   memory=0; data=[]; table=[]} in
  let offset () =
    expect 0x41;
    let n = Int64.to_int (leb true 0) in
    expect 0x0b; n
  in
  let segment () = match byte () with
    | 0 -> let o = offset () in Some (o, vec (fun () -> symbol "f"))
    | 3 -> expect 0; ignore (vec uint); None
    | _ -> bad "element segment"
  in
  let data () = match byte () with
    | 0 -> let o = offset () in let n = uint () in o, String.sub bytes (take n) n
    | _ -> bad "data segment"
  in
  if String.sub bytes (take 8) 8 <> "\000asm\001\000\000\000" then bad "header";
  while !pos < String.length bytes do
    let id = byte () in
    let stop = limit () in
    (match id with
     | 0 -> pos := stop
     | 1 -> ignore (vec group)
     | 2 -> unit_ := {!unit_ with imports = vec import}
     | 3 -> sigs := vec signature
     | 13 -> unit_ := {!unit_ with tags = vec (fun () -> next "t" t,tag ())}
     | 6 -> unit_ := {!unit_ with globals = vec global}
     | 4 | 12 -> pos := stop
     | 5 ->
       expect 1;
       let pages = match byte () with 0 -> uint () | 1 -> let n = uint () in ignore (uint ()); n | _ -> bad "limits" in
       unit_ := {!unit_ with memory = pages}
     | 11 -> unit_ := {!unit_ with data = vec data}
     | 7 -> unit_ := {!unit_ with exports = List.filter_map Fun.id (vec export)}
     | 9 -> unit_ := {!unit_ with table = List.filter_map Fun.id (vec segment)}
     | 10 -> unit_ := {!unit_ with functions = vec code}
     | _ -> bad (Printf.sprintf "unsupported section %d" id));
    if !pos <> stop then bad "section size"
  done;
  if !sigs <> [] then bad "missing code";
  !unit_
