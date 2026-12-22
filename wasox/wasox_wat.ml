open Wasox_wasm

type token = A of string | S of token list

let bad s = invalid_arg ("unsupported Wasox WAT: " ^ s)

let parse text =
  let len = String.length text in
  let rec scan i tokens stack =
    if i = len then
      match tokens, stack with [S (A "module" :: items)], [] -> items | _ -> bad "module"
    else match text.[i] with
      | ' ' | '\n' | '\t' | '\r' -> scan (i + 1) tokens stack
      | '(' -> scan (i + 1) [] (tokens :: stack)
      | ')' ->
        (match stack with
         | [] -> bad "unexpected )"
         | parent :: stack -> scan (i + 1) (S (List.rev tokens) :: parent) stack)
      | '"' ->
        let j = match String.index_from_opt text (i + 1) '"' with
          | Some j -> j | None -> bad "unterminated name" in
        scan (j + 1) (A (String.sub text (i + 1) (j - i - 1)) :: tokens) stack
      | _ ->
        let rec stop j =
          if j = len then j else match text.[j] with
            | '(' | ')' | ' ' | '\n' | '\t' | '\r' -> j
            | _ -> stop (j + 1)
        in
        let j = stop (i + 1) in
        scan j (A (String.sub text i (j - i)) :: tokens) stack
  in
  scan 0 [] []

let rec ty = function
  | A "i32" -> I32 | A "i64" -> I64 | A "f32" -> F32 | A "f64" -> F64
  | A "eqref" -> Eqref | A "externref" -> Nullable "extern"
  | A "i8" -> I8 | A "v128" -> V128
  | S [A "ref"; A n] -> Ref n | S [A "ref"; A "null"; A n] -> Nullable n
  | S [A "mut"; t] -> Mutable (ty t)
  | _ -> bad "type"

let bindings ts =
  let rec go params results locals = function
    | S (A "param" :: ts) :: xs -> go (add ts params) results locals xs
    | S (A "local" :: ts) :: xs -> go params results (add ts locals) xs
    | S (A "result" :: ts) :: xs -> go params (List.rev_append (List.map ty ts) results) locals xs
    | rest -> List.rev params, List.rev results, List.rev locals, rest
  and add ts acc = match ts with
    | [A n; t] when String.starts_with ~prefix:"$" n -> (n, ty t) :: acc
    | _ -> List.fold_left (fun acc t -> ("", ty t) :: acc) acc ts
  in
  go [] [] [] ts

let signature ts =
  match bindings ts with
  | ps, rs, [], [] -> List.map snd ps, rs
  | _ -> bad "signature"

let type_def = function
  | S [A "type"; A n; S body] ->
    let fields = List.map (function S [A "field"; t] -> ty t | _ -> bad n) in
    let desc = match body with
      | A "struct" :: fs -> Struct (fields fs)
      | A "func" :: ts -> let ps, rs = signature ts in Func (ps, rs)
      | [A "array"; S [A "mut"; t]] -> Array (ty t)
      | A "sub" :: rest ->
        let final, rest = match rest with A "final" :: ts -> true, ts | ts -> false, ts in
        let parent, rest = match rest with A n :: ts -> Some n, ts | ts -> None, ts in
        (match rest with
         | [S (A "struct" :: fs)] -> Sub (final, parent, fields fs)
         | _ -> bad n)
      | _ -> bad n
    in
    n, desc
  | _ -> bad "type declaration"

let result = function
  | S [A "result"; t] :: rest -> Some (ty t), rest
  | rest -> None, rest

let catches ts =
  let rec go acc = function
    | S [A "catch"; A t; A l] :: rest -> go ((Some t, l) :: acc) rest
    | S [A "catch_all"; A l] :: rest -> go ((None, l) :: acc) rest
    | rest -> Try (List.rev acc), rest
  in
  go [] ts

let instruction op ts =
  let one f = match ts with A n :: rest -> f n, rest | _ -> bad op in
  let two f = match ts with A a :: A b :: rest -> f a b, rest | _ -> bad op in
  let ref_ f = match ts with S [A "ref"; A t] :: rest -> f t, rest | _ -> bad op in
  match op with
  | "local.get" -> one (fun x -> Get x) | "local.set" -> one (fun x -> Set x)
  | "local.tee" -> one (fun x -> Tee x)
  | "global.get" -> one (fun x -> Global_get x) | "global.set" -> one (fun x -> Global_set x)
  | "call" -> one (fun x -> Call x) | "return_call" -> one (fun x -> Tail x)
  | "call_ref" -> one (fun x -> Call_ref x) | "return_call_ref" -> one (fun x -> Tail_ref x)
  | "ref.func" -> one (fun x -> Ref_func x) | "ref.null" -> one (fun x -> Ref_null x)
  | "ref.cast" -> ref_ (fun x -> Cast x) | "ref.test" -> ref_ (fun x -> Test x)
  | "struct.new" -> one (fun x -> New x)
  | "struct.get" -> two (fun t i -> Field (t, int_of_string i))
  | "struct.set" -> two (fun t i -> Set_field (t, int_of_string i))
  | "array.new_fixed" -> two (fun t i -> Array_fixed (t, int_of_string i))
  | "array.new" -> one (fun t -> Array_new t) | "array.get" -> one (fun t -> Array_get t)
  | "array.copy" -> two (fun a b -> if a = b then Copy a else bad op)
  | "array.new_default" -> one (fun t -> Array_op (7, t))
  | "array.get_s" -> one (fun t -> Array_op (12, t))
  | "array.get_u" -> one (fun t -> Array_op (13, t))
  | "array.set" -> one (fun t -> Array_op (14, t)) | "array.fill" -> one (fun t -> Array_op (16, t))
  | "i32.const" -> one (fun n -> I32_const (Int32.to_int (Int32.of_string n)))
  | "i64.const" -> one (fun n -> I64_const (Int64.of_string n))
  | "f32.const" -> one (fun n -> Float32 (Int32.bits_of_float (float_of_string n)))
  | "f64.const" -> one (fun n -> Float64 (Int64.bits_of_float (float_of_string n)))
  | "v128.const" ->
    (match ts with
     | A "i64x2" :: A x :: A y :: rest -> Vector (Int64.of_string x, Int64.of_string y), rest
     | _ -> bad op)
  | "block" ->
    (match ts with
     | A l :: ts -> let t, rest = result ts in
       (match t with None -> Block l | Some t -> Block_result (l, t)), rest
     | _ -> bad op)
  | "loop" -> one (fun l -> Loop l)
  | "if" -> let t, rest = result ts in If t, rest
  | "else" -> Else, ts | "end" -> End, ts
  | "br" -> one (fun l -> Br l) | "br_if" -> one (fun l -> Br_if l)
  | "br_on_null" -> one (fun n -> Br_on_null (int_of_string n))
  | "br_on_cast_fail" ->
    (match ts with
     | A l :: S [A "ref"; A a] :: S [A "ref"; A b] :: rest -> Cast_fail (l, a, b), rest
     | _ -> bad op)
  | "br_table" ->
    let rec labels acc = function
      | A n :: ts when String.starts_with ~prefix:"$" n -> labels (n :: acc) ts
      | ts -> match acc with d :: ls -> Br_table (List.rev ls, d), ts | [] -> bad op
    in labels [] ts
  | "try_table" -> catches ts | "throw" -> one (fun t -> Throw t)
  | op when List.mem_assoc op memory_ops ->
    (match ts with
     | A o :: rest when String.starts_with ~prefix:"offset=" o ->
       Memory (op, int_of_string (String.sub o 7 (String.length o - 7))), rest
     | _ -> Memory (op, 0), ts)
  | _ -> Op op, ts

let instructions ts =
  let rec emit acc = function
    | [] -> acc
    | A op :: ts -> let i, rest = instruction op ts in emit (i :: acc) rest
    | S (A op :: args) :: ts ->
      let i, args = instruction op args in
      let acc = match i with
        | Block _ | Block_result _ | Loop _ | Try _ -> End :: emit (i :: acc) args
        | If _ ->
          let rec condition acc = function
            | S (A "then" :: yes) :: rest ->
              let acc = emit (i :: acc) yes in
              (match rest with [] -> acc | [S (A "else" :: no)] -> emit (Else :: acc) no
               | _ -> bad "else")
            | x :: xs -> condition (emit acc [x]) xs
            | [] -> bad "if"
          in End :: condition acc args
        | _ -> i :: emit acc args
      in
      emit acc ts
    | _ -> bad "instruction"
  in
  List.rev (emit [] ts)

let read text =
  let groups = ref [] and imports = ref [] and globals = ref [] and tags = ref [] in
  let functions = ref [] and exports = ref [] and memory = ref 0 in
  let rec header k n = function
    | S [A "export"; A e] :: rest -> exports := (e,k,n) :: !exports; header k n rest
    | rest -> n, rest
  in
  let declaration k = function
    | A n :: rest when String.starts_with ~prefix:"$" n -> header k n rest
    | S [A "export"; A e] :: _ as ts -> header k ("$" ^ e) ts
    | _ -> bad "unnamed declaration"
  in
  let add = function
    | S (A "rec" :: ts) -> groups := List.map type_def ts :: !groups
    | S (A "type" :: _) as t -> groups := [type_def t] :: !groups
    | S [A "import"; A m; A name; S (A k :: A id :: ts)] ->
      let desc = match k, ts with
        | "func", _ -> let ps,rs = signature ts in Function (ps,rs)
        | "tag", _ -> Tag (fst (signature ts))
        | "global", [t] -> Global (ty t)
        | _ -> bad name
      in imports := (m,name,id,desc) :: !imports
    | S (A "global" :: ts) ->
      let n, ts = declaration Var ts in
      (match ts with
       | t :: init ->
         let t, mut = match ty t with Mutable v -> v, true | v -> v, false in
         globals := (n,t,mut,instructions init) :: !globals
       | [] -> bad n)
    | S (A "tag" :: ts) ->
      let n, ts = declaration Exn ts in
      tags := (n, fst (signature ts)) :: !tags
    | S [A "export"; A name; S [A "tag"; A id]] ->
      exports := (name,Exn,id) :: !exports
    | S [A "export"; A name; S [A "func"; A id]] ->
      exports := (name,Fn,id) :: !exports
    | S (A "func" :: ts) ->
      let n, ts = declaration Fn ts in
      let explicit, ts = match ts with
        | S [A "type"; A t] :: rest -> Some t, rest
        | _ -> None, ts
      in
      let ps, rs, locals, code = bindings ts in
      let ps, rs = match explicit with
        | None -> ps, rs
        | Some t ->
          (match List.assoc_opt t (List.concat !groups) with
           | Some (Func (p,r)) when ps = [] && rs = [] -> List.map (fun v -> "",v) p, r
           | Some (Func (p,r)) when p = List.map snd ps && r = rs -> ps, rs
           | _ -> bad n)
      in
      let name offset i (x,t) = (if x = "" then string_of_int (offset + i) else x),t in
      let locals = List.mapi (name (List.length ps)) locals in
      functions := func ~locals n (List.mapi (name 0) ps) rs (instructions code) :: !functions
    | S (A "elem" :: A "declare" :: A "func" :: _) -> ()
    | S [A "memory"; A pages] -> memory := int_of_string pages
    | _ -> bad "module field"
  in
  List.iter add (parse text);
  { groups = List.rev !groups; imports = List.rev !imports;
    globals = List.rev !globals; tags = List.rev !tags;
    functions = List.rev !functions; exports = List.rev !exports; memory = !memory; data = []; table = [] }
