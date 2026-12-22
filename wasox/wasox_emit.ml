open! Flambda.Import
module K = Flambda_kind
module P = Flambda_primitive
module W = Wasox_wasm

let unsupported fmt = Misc.fatal_errorf ("Wasoxcaml: unsupported " ^^ fmt)

type repr =
  | Ref
  | Int
  | F64
  | F32
  | I32
  | I64
  | V128

let value : repr -> W.value = function
  | Ref -> Eqref
  | Int | I64 -> I64
  | F64 -> F64
  | F32 -> F32
  | I32 -> I32
  | V128 -> V128

let wasm_type r = W.value_name (value r)

let repr_of_naked (n : K.Naked_number_kind.t) =
  match n with
  | Naked_immediate -> Int
  | Naked_float -> F64
  | Naked_float32 -> F32
  | Naked_int8 | Naked_int16 | Naked_int32 -> I32
  | Naked_int64 | Naked_nativeint -> I64
  | Naked_vec128 -> V128
  | Naked_vec256 | Naked_vec512 | Naked_mask ->
    unsupported "vectors wider than 128 bits"

let repr_of_kind (k : K.t) =
  match k with
  | Value -> Some Ref
  | Naked_number n -> Some (repr_of_naked n)
  | Region | Rec_info -> None

let repr_of_kind_ws (k : K.With_subkind.t) =
  match K.With_subkind.kind k with
  | Value -> (
    match K.With_subkind.nullable k with
    | Nullable -> Some Ref
    | Non_nullable -> (
      match K.With_subkind.non_null_value_subkind k with
      | Tagged_immediate -> Some Int
      | _ -> Some Ref))
  | kind -> repr_of_kind kind

let repr_opts_of_arity arity = List.map repr_of_kind_ws (Flambda_arity.unarize arity)

let reprs_of_arity arity = List.filter_map Fun.id (repr_opts_of_arity arity)

let sig_repr (k : K.With_subkind.t) =
  match K.With_subkind.kind k, K.With_subkind.nullable k with
  | Value, Non_nullable when K.With_subkind.non_null_value_subkind k = Boxed_float -> Some F64
  | _ -> repr_of_kind_ws k

let sig_repr_opts arity = List.map sig_repr (Flambda_arity.unarize arity)

let sig_reprs arity = List.filter_map Fun.id (sig_repr_opts arity)

let repr_of_standard_int (k : K.Standard_int.t) =
  match k with
  | Tagged_immediate | Naked_immediate -> Int
  | Naked_int8 | Naked_int16 | Naked_int32 -> I32
  | Naked_int64 | Naked_nativeint -> I64

let repr_of_standard_int_or_float (k : K.Standard_int_or_float.t) =
  match k with
  | Tagged_immediate | Naked_immediate -> Int
  | Naked_int8 | Naked_int16 | Naked_int32 -> I32
  | Naked_int64 | Naked_nativeint -> I64
  | Naked_float -> F64
  | Naked_float32 -> F32

let repr_of_flat (e : K.flat_suffix_element) =
  match e with
  | Naked_float -> F64
  | Naked_float32 -> F32
  | Naked_int8 | Naked_int16 | Naked_int32 -> I32
  | Naked_int64 | Naked_nativeint -> I64
  | Naked_immediate -> Int
  | Naked_vec128 -> V128
  | Naked_vec256 | Naked_vec512 | Naked_mask ->
    unsupported "vectors wider than 128 bits"

type func_sig =
  { fname : string;
    params : repr list;
    results : repr list
  }

let buf_types = Buffer.create 1024

let buf_imports = Buffer.create 1024

let buf_globals = Buffer.create 1024

let buf_funcs = Buffer.create 65536

let definitions = ref []
let type_groups = ref []
let unit_globals = ref []
let unit_imports = ref []
let direct = ref true

let drop_unread_tees (f : W.func) =
  let read = Hashtbl.create 64 and wats = ref [] in
  let rec scan = function
    | W.Get x -> Hashtbl.replace read x ()
    | Wat s -> wats := s :: !wats
    | Results { check; _ } -> List.iter scan check
    | _ -> ()
  in
  List.iter scan f.body;
  let in_wat x =
    List.exists (fun s ->
        let n = String.length x and m = String.length s in
        let rec at i = i + n <= m && (String.sub s i n = x || at (i + 1)) in
        at 0) !wats
  in
  let rec keep = function
    | W.Tee x when not (Hashtbl.mem read x || in_wat x) -> None
    | Results r -> Some (W.Results { r with check = List.filter_map keep r.check })
    | i -> Some i
  in
  { f with body = List.filter_map keep f.body }

let share_locals (f : W.func) =
  let open W in
  let code = (lower_results f).body in
  let words = function
    | Wat s -> String.split_on_char ' ' s |> List.filter (( <> ) "")
    | _ -> []
  in
  let opens = function
    | Block _ | Loop _ | If _ | Block_result _ | Try _ -> 1
    | Wat _ as i ->
      List.length (List.filter (fun w -> List.mem w ["block"; "loop"; "if"; "try_table"]) (words i))
    | _ -> 0
  in
  let closes = function
    | End -> 1
    | Wat _ as i -> List.length (List.filter (( = ) "end") (words i))
    | _ -> 0
  in
  let in_wat x =
    List.exists (function
        | Wat s ->
          let n = String.length x and m = String.length s in
          let rec at i = i + n <= m && (String.sub s i n = x || at (i + 1)) in
          at 0
        | _ -> false) code
  in
  let candidates =
    List.filter (fun (x, t) -> t <> Eqref && not (in_wat x)) f.locals
  in
  let first = Hashtbl.create 64 and last = Hashtbl.create 64 and read_first = Hashtbl.create 16 in
  let loops = ref [] and stack = ref [] in
  List.iteri (fun pos i ->
      (match i with
       | Get x | Set x | Tee x ->
         if not (Hashtbl.mem first x) then (
           Hashtbl.add first x pos;
           (match i with Get _ -> Hashtbl.replace read_first x () | _ -> ()));
         Hashtbl.replace last x pos
       | _ -> ());
      for _ = 1 to closes i do
        match !stack with
        | (start, is_loop) :: rest ->
          if is_loop then loops := (start, pos) :: !loops;
          stack := rest
        | [] -> raise Exit
      done;
      let n = opens i in
      for _ = 1 to n do
        stack := (pos, (match i with Loop _ -> true | Wat _ -> List.mem "loop" (words i) | _ -> false)) :: !stack
      done) code;
  if !stack <> [] then raise Exit;
  let ranges = List.filter_map (fun (x, t) ->
      match Hashtbl.find_opt first x with
      | Some a when not (Hashtbl.mem read_first x) -> Some (x, t, ref a, ref (Hashtbl.find last x))
      | _ -> None) candidates
  in
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter (fun (ls, le) ->
        List.iter (fun (_, _, a, b) ->
            if !a <= le && !b >= ls && not (!a > ls && !b < le) then (
              let a' = min !a ls and b' = max !b le in
              if a' <> !a || b' <> !b then (a := a'; b := b'; changed := true))) ranges) !loops
  done;
  let sorted = List.sort (fun (_, _, a, _) (_, _, b, _) -> compare !a !b) ranges in
  let slots = ref [] and rename = Hashtbl.create 64 in
  List.iter (fun (x, t, a, b) ->
      match List.find_opt (fun (_, t', e) -> t' = t && !e < !a) !slots with
      | Some (y, _, e) -> Hashtbl.add rename x y; e := !b
      | None -> slots := (x, t, ref !b) :: !slots) sorted;
  let name x = Option.value (Hashtbl.find_opt rename x) ~default:x in
  let rec map = function
    | Get x -> Get (name x) | Set x -> Set (name x) | Tee x -> Tee (name x)
    | Results r -> Results { r with values = List.map name r.values; check = List.map map r.check }
    | i -> i
  in
  { f with body = List.map map f.body; locals = List.filter (fun (x, _) -> not (Hashtbl.mem rename x)) f.locals }

let share_locals f = try share_locals f with Exit -> f

let define f =
  let f = share_locals (drop_unread_tees f) in
  definitions := f :: !definitions;
  W.print_func buf_funcs (W.lower_results f)

let define_type name desc =
  let group = [name, desc] in
  type_groups := group :: !type_groups;
  Buffer.add_string buf_types (W.print_groups [group])

let mixed_types : (string, string list) Hashtbl.t = Hashtbl.create 16

let imports : (string, unit) Hashtbl.t = Hashtbl.create 16

let globals : (string, unit) Hashtbl.t = Hashtbl.create 16

let code_sigs : func_sig Code_id.Map.t ref = ref Code_id.Map.empty
let tail_callers = ref Code_id.Set.empty
let effect_handlers = ref Code_id.Set.empty

type closure_layout =
  { cty : string;
    arity : int option;
    vfields : (string * (int * repr)) list;
    ffields : (string * int) list
  }

type slot_info =
  { s_arity : int option;
    s_vslots : Value_slot.Set.t;
    s_fslots : Function_slot.Set.t
  }

let code_metas : Code_metadata.t Code_id.Map.t ref = ref Code_id.Map.empty

let slot_infos : slot_info Function_slot.Map.t ref = ref Function_slot.Map.empty

let closure_layouts : closure_layout Function_slot.Map.t ref =
  ref Function_slot.Map.empty

let on_demand : (string, unit) Hashtbl.t = Hashtbl.create 16

let all_code = ref Flambda2_cmx.Exported_code.empty

let exported_code = ref Code_id.Set.empty

let foreign_layouts : (string, (int, string list) Hashtbl.t) Hashtbl.t =
  Hashtbl.create 4

let dummy_conts : (int * K.Mixed_block_shape.t) Continuation.Map.t ref =
  ref Continuation.Map.empty

let reset () =
  List.iter Buffer.clear [buf_types; buf_imports; buf_globals; buf_funcs];
  definitions := [];
  type_groups := [];
  unit_globals := [];
  unit_imports := [];
  direct := true;
  Hashtbl.reset mixed_types;
  Hashtbl.reset imports;
  Hashtbl.reset globals;
  code_sigs := Code_id.Map.empty;
  tail_callers := Code_id.Set.empty;
  effect_handlers := Code_id.Set.empty;
  code_metas := Code_id.Map.empty;
  slot_infos := Function_slot.Map.empty;
  closure_layouts := Function_slot.Map.empty;
  dummy_conts := Continuation.Map.empty;
  Hashtbl.reset on_demand;
  Hashtbl.reset foreign_layouts

let sanitize s =
  String.map
    (fun c ->
      match c with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.' -> c
      | _ -> '_')
    s

let current_unit = ref None

let symbol_global s =
  let name = "$" ^ sanitize (Linkage_name.to_string (Symbol.linkage_name s)) in
  if not (Hashtbl.mem globals name)
  then (
    Hashtbl.add globals name ();
    if Symbol.is_predefined_exception s
       || not (Compilation_unit.equal (Symbol.compilation_unit s) (Option.get !current_unit))
    then direct := false
    else unit_globals := (name, Some (Linkage_name.to_string (Symbol.linkage_name s)),
                          W.Eqref, true, [W.Null]) :: !unit_globals;
    if Symbol.is_predefined_exception s
    then
      Printf.bprintf buf_imports "  (import \"env\" \"%s\" (global %s (ref eq)))\n"
        (Linkage_name.to_string (Symbol.linkage_name s)) name
    else if
      not (Compilation_unit.equal (Symbol.compilation_unit s) (Option.get !current_unit))
    then
      Printf.bprintf buf_imports "  (import \"OCaml\" \"%s\" (global %s (mut eqref)))\n"
        (Linkage_name.to_string (Symbol.linkage_name s)) name
    else
      Printf.bprintf buf_globals "  (global %s (export \"%s\") (mut eqref) (ref.null eq))\n"
        name (Linkage_name.to_string (Symbol.linkage_name s)));
  name

let code_name code_id =
  "$" ^ sanitize (Linkage_name.to_string (Code_id.linkage_name code_id))

let is_local_unit cu = Compilation_unit.equal cu (Option.get !current_unit)

let code_meta code_id =
  match Code_id.Map.find_opt code_id !code_metas with
  | Some m -> m
  | None -> (
    match Flambda2_cmx.Exported_code.find !all_code code_id with
    | Some c -> Code_or_metadata.code_metadata c
    | None -> unsupported "code %a without metadata" Code_id.print code_id)

let code_sig code_id =
  match Code_id.Map.find_opt code_id !code_sigs with
  | Some sg -> sg
  | None when Code_id.in_compilation_unit code_id (Option.get !current_unit) ->
    unsupported "calls to deleted code %a" Code_id.print code_id
  | None ->
    direct := false;
    let m = code_meta code_id in
    let sg =
      { fname = code_name code_id;
        params = sig_reprs (Code_metadata.params_arity m);
        results = sig_reprs (Code_metadata.result_arity m)
      }
    in
    let param r = " (param " ^ wasm_type r ^ ")" and result r = " (result " ^ wasm_type r ^ ")" in
    Printf.bprintf buf_imports "  (import \"OCaml\" \"%s\" (func %s%s (param eqref)%s (result eqref)))\n"
      (Linkage_name.to_string (Code_id.linkage_name code_id)) sg.fname
      (String.concat "" (List.map param sg.params))
      (String.concat "" (List.map result sg.results));
    code_sigs := Code_id.Map.add code_id sg !code_sigs;
    sg

let mixed_type (shape : K.Mixed_block_shape.t) =
  let kinds = K.Mixed_block_shape.field_kinds shape in
  let letter (k : K.t) =
    match repr_of_kind k with
    | Some Ref -> "v"
    | Some Int -> "n"
    | Some F64 -> "f"
    | Some F32 -> "s"
    | Some I32 -> "w"
    | Some I64 -> "l"
    | Some V128 -> "x"
    | None -> unsupported "mixed block field"
  in
  let name = "$mixed_" ^ String.concat "" (Array.to_list (Array.map letter kinds)) in
  if not (Hashtbl.mem mixed_types name)
  then (
    let tys = Array.to_list kinds |> List.map (fun k -> wasm_type (Option.get (repr_of_kind k))) in
    Hashtbl.add mixed_types name tys;
    let fields = String.concat "" (List.map (Printf.sprintf " (field (mut %s))") tys) in
    Printf.bprintf buf_types
      "  (type %s (sub final $mixed (struct (field i32)%s)))\n" name fields);
  name

let c_call_name a =
  match Apply_expr.call_kind a, Apply_expr.callee a with
  | C_call _, Some c -> (
    match Simple.must_be_symbol c with
    | Some (s, _) -> Some (Linkage_name.to_string (Symbol.linkage_name s))
    | None -> None)
  | _ -> None

let dummy_shape d e =
  let mixed = ref Variable.Map.empty in
  let rec go e =
    match Expr.descr e with
    | Let l ->
      Let.pattern_match l ~f:(fun bp ~body ->
          (match Let.defining_expr l with
          | Prim (Variadic (Make_block (Mixed (tag, shape), _, _), _), _) ->
            mixed :=
              Variable.Map.add
                (Bound_var.var (Bound_pattern.must_be_singleton bp))
                (Tag.to_int (Tag.Scannable.to_tag tag), shape)
                !mixed
          | _ -> ());
          go body)
    | Let_cont (Non_recursive { handler; _ }) ->
      Non_recursive_let_cont_handler.pattern_match handler ~f:(fun _ ~body ->
          match go body with
          | Some _ as r -> r
          | None ->
            Continuation_handler.pattern_match
              (Non_recursive_let_cont_handler.handler handler)
              ~f:(fun _ ~handler -> go handler))
    | Apply a -> (
      match c_call_name a, Apply_expr.args a with
      | Some "caml_update_dummy", [ d'; x ] when Simple.equal d' (Simple.var d) ->
        Option.bind (Simple.must_be_var x) (fun (x, _) -> Variable.Map.find_opt x !mixed)
      | _ -> None)
    | Let_cont (Recursive _) | Apply_cont _ | Switch _ | Invalid _ -> None
  in
  go e

type cont_target =
  | Label of
      { label : string;
        params : (string * repr) option list;
        exclusive : bool;
        inline : (fenv * Flambda.Expr.t) option
      }
  | Dispatch of
      { label : string;
        params : (string * repr) option list;
        which : string;
        index : int
      }
  | Return_cont
  | Exn_cont

and fenv =
  { vars : (string * repr) Variable.Map.t;
    conts : cont_target Continuation.Map.t;
    my_closure : Variable.t option;
    loop : int;
    results : repr list;
    result_opts : repr option list
  }

type fstate =
  { mutable locals : (string * repr) list;
    mutable body : W.instr list;
    self : (string * string list) option;
    mutable addends : Simple.t Continuation.Map.t;
    mutable accumulating : bool;
    mutable scratch : (repr * string) list;
    mutable once : Variable.t list;
    mutable dying : (Variable.t * int) list;
    mutable clear : string list;
    mutable keep_ref : bool;
    mutable boxes : (string * string) list;
    library_init : Symbol.t option
  }

let state ?library_init ?self () =
  { locals = []; body = []; library_init; self;
    addends = Continuation.Map.empty; accumulating = false; scratch = []; once = []; dying = []; clear = []; keep_ref = false; boxes = [] }

let bindings = List.rev_map (fun (n, r) -> n, value r)

let fresh_counter = ref 0

let fresh_local st prefix repr =
  incr fresh_counter;
  let name = Printf.sprintf "$%s%d" prefix !fresh_counter in
  st.locals <- (name, repr) :: st.locals;
  name

let fresh_label prefix =
  incr fresh_counter;
  Printf.sprintf "$%s%d" prefix !fresh_counter

let emit st i =
  (match i with W.Wat _ -> direct := false | _ -> ());
  st.body <- i :: st.body

let ins st fmt = Printf.ksprintf (fun s -> emit st (Wat s)) fmt

let op st name =
  if not (List.mem_assoc name W.opcodes) then direct := false;
  emit st (Op name)

let null_value st =
  if not (Hashtbl.mem globals "$null")
  then (
    Hashtbl.add globals "$null" ();
    Printf.bprintf buf_imports "  (import \"env\" \"null\" (global $null (ref eq)))\n");
  ins st "global.get $null"

let bind_var st env v repr =
  let name = fresh_local st (sanitize (Variable.name v)) repr in
  name, { env with vars = Variable.Map.add v (name, repr) env.vars }

let norm63 st =
  emit st (I64_const 1L);
  op st "i64.shl";
  emit st (I64_const 1L);
  op st "i64.shr_s"

let scratch st repr =
  match List.assoc_opt repr st.scratch with
  | Some x -> x
  | None ->
    let x = fresh_local st "scratch" repr in
    st.scratch <- (repr, x) :: st.scratch;
    x

let unbox_int st =
  let x = scratch st Ref in
  List.iter (emit st)
    [ W.Tee x; Test "i31"; If (Some W.I64); Get x; Cast "i31"; Op "i31.get_s"; Op "i64.extend_i32_s";
      Else; Get x; Cast "$large"; Field ("$large", 0); End ]

let box_int st =
  match st.body with
  | W.I64_const c :: rest when Int64.add c 0x40000000L >= 0L && Int64.add c 0x40000000L < 0x80000000L ->
    st.body <- W.Op "ref.i31" :: W.I32_const (Int64.to_int c) :: rest
  | _ ->
    let x = scratch st Int in
    List.iter (emit st)
      [ W.Tee x; I64_const 0x40000000L; Op "i64.add"; I64_const 0x80000000L; Op "i64.lt_u";
        If (Some W.Eqref); Get x; Op "i32.wrap_i64"; Op "ref.i31"; Else; Get x; New "$large"; End ]

let coerce st ~from ~to_ =
  match from, to_ with
  | a, b when a = b -> ()
  | Ref, Int -> unbox_int st
  | Int, Ref -> box_int st
  | I64, Int -> norm63 st
  | Int, I64 -> ()
  | F64, Ref -> emit st (New "$float")
  | Ref, F64 -> emit st (Cast "$float"); emit st (Field ("$float", 0))
  | _ -> Misc.fatal_error "Wasoxcaml: impossible coercion"

let const_repr (c : Reg_width_const.t) =
  match Reg_width_const.descr c with
  | Tagged_immediate _ | Naked_immediate _ -> Int
  | Naked_float _ -> F64
  | Naked_float32 _ -> F32
  | Naked_int8 _ | Naked_int16 _ | Naked_int32 _ -> I32
  | Naked_int64 _ | Naked_nativeint _ -> I64
  | Null -> Ref
  | Naked_vec128 _ -> V128
  | Poison (kind, _) -> Option.get (repr_of_kind kind)
  | Naked_vec256 _ | Naked_vec512 _ | Naked_mask _ ->
    unsupported "constant %a" Reg_width_const.print c

let push_dummy st r =
  match r with
  | Ref -> emit st Null
  | Int | I64 -> emit st (I64_const 0L)
  | F64 -> ins st "f64.const 0"
  | F32 -> ins st "f32.const 0"
  | I32 -> emit st (I32_const 0)
  | V128 -> ins st "v128.const i64x2 0 0"

let push_const st (c : Reg_width_const.t) =
  match Reg_width_const.descr c with
  | Tagged_immediate i | Naked_immediate i ->
    emit st (I64_const (Target_ocaml_int.to_int64 i))
  | Naked_float f ->
    emit st (I64_const (Numeric_types.Float_by_bit_pattern.to_bits f));
    op st "f64.reinterpret_i64"
  | Naked_float32 f ->
    ins st "i32.const %ld" (Numeric_types.Float32_by_bit_pattern.to_bits f);
    ins st "f32.reinterpret_i32"
  | Naked_int8 i -> ins st "i32.const %d" (Numeric_types.Int8.to_int i)
  | Naked_int16 i -> ins st "i32.const %d" (Numeric_types.Int16.to_int i)
  | Naked_int32 i -> ins st "i32.const %ld" i
  | Naked_int64 i -> emit st (I64_const i)
  | Naked_nativeint i -> emit st (I64_const (Targetint_32_64.to_int64 i))
  | Poison (Value, _) -> ins st "(ref.i31 (i32.const 0))"
  | Poison _ -> push_dummy st (const_repr c)
  | Null -> null_value st
  | _ -> unsupported "constant %a" Reg_width_const.print c

let simple_repr env s =
  Simple.pattern_match' s
    ~var:(fun v ~coercion:_ ->
      match Variable.Map.find_opt v env.vars with
      | Some (_, r) -> r
      | None when Option.equal Variable.equal (Some v) env.my_closure -> Ref
      | None -> Misc.fatal_errorf "Wasoxcaml: unbound %a" Variable.print v)
    ~symbol:(fun _ ~coercion:_ -> Ref)
    ~const:const_repr

let push_simple_raw st env s =
  Simple.pattern_match' s
    ~var:(fun v ~coercion:_ ->
      match Variable.Map.find_opt v env.vars with
      | Some (name, r) ->
        (match st.body with
         | W.Set x :: rest when x = name -> st.body <- W.Tee name :: rest
         | _ -> emit st (Get name));
        if List.mem (v, env.loop) st.dying && not (List.mem name st.clear)
        then st.clear <- name :: st.clear;
        r
      | None -> (
        match env.my_closure with
        | Some c when Variable.equal c v ->
          emit st (Get "$closure");
          Ref
        | _ -> Misc.fatal_errorf "Wasoxcaml: unbound %a" Variable.print v))
    ~symbol:(fun sym ~coercion:_ ->
      emit st (Global_get (symbol_global sym));
      Ref)
    ~const:(fun c ->
      push_const st c;
      const_repr c)

let small_immediate s =
  Simple.pattern_match' s
    ~var:(fun _ ~coercion:_ -> false)
    ~symbol:(fun _ ~coercion:_ -> false)
    ~const:(fun c ->
      match Reg_width_const.descr c with
      | Tagged_immediate i ->
        let i = Target_ocaml_int.to_int64 i in
        Int64.add i 0x40000000L >= 0L && Int64.add i 0x40000000L < 0x80000000L
      | _ -> false)

let push_simple st env s repr =
  let from = push_simple_raw st env s in
  match from, repr, st.body with
  | F64, Ref, W.Get x :: rest when List.mem_assoc x st.boxes ->
    let b = List.assoc x st.boxes in
    st.body <- rest;
    List.iter (emit st)
      W.[Get b; Op "ref.is_null"; If (Some Eqref); Get x; New "$float"; Tee b; Else; Get b; End]
  | _ -> coerce st ~from ~to_:repr

let unit_value st = emit st (I32_const 0); emit st (Op "ref.i31")

let bool_of_i32 st = op st "i64.extend_i32_u"

let array_type (k : P.Array_kind.t) =
  match k with
  | Immediates | Gc_ignorable_values | Values -> "$block", Ref, 1
  | Naked_floats -> "$float_array", F64, 0
  | Naked_float32s -> "$float32_array", F32, 0
  | Naked_ints -> "$int_array", Int, 0
  | Naked_int64s -> "$int64_array", I64, 0
  | Naked_nativeints -> "$nativeint_array", I64, 0
  | Naked_int32s -> "$int32_array", I32, 0
  | Naked_int16s -> "$int16_array", I32, 0
  | Naked_int8s -> "$int8_array", I32, 0
  | Naked_vec128s -> "$vec128_array", V128, 0
  | Naked_vec256s | Naked_vec512s | Naked_masks | Unboxed_product _ ->
    unsupported "array kind %a" P.Array_kind.print k

let padded_width ty =
  List.find_map
    (fun (t, width, _, _) -> if t = ty then Some width else None)
    Wasox_runtime.padded

let push_padded_array st ty elt n push =
  match padded_width ty with
  | None ->
    push ();
    ins st "array.new_fixed %s %d" ty n
  | Some width ->
    let p = (width - (n mod width)) mod width in
    push ();
    let zero, marker =
      match (elt : repr) with
      | F32 ->
        "f32.const 0", Printf.sprintf "(f32.reinterpret_i32 (i32.const %d))" p
      | _ -> "i32.const 0", Printf.sprintf "(i32.const %d)" p
    in
    for _ = 1 to p do ins st "%s" zero done;
    ins st "%s" marker;
    ins st "array.new_fixed %s %d" ty (n + p + 1)

let load_repr (k : P.Array_load_kind.t) =
  match k with
  | Immediates -> Int
  | Gc_ignorable_values | Values -> Ref
  | Naked_floats -> F64
  | Naked_float32s -> F32
  | Naked_ints -> Int
  | Naked_int64s | Naked_nativeints -> I64
  | Naked_int8s | Naked_int16s | Naked_int32s -> I32
  | Naked_vec128s -> V128
  | Naked_vec256s | Naked_vec512s | Naked_masks ->
    unsupported "array load kind %a" P.Array_load_kind.print k

let set_repr (k : P.Array_set_kind.t) =
  match k with
  | Immediates -> Int
  | Gc_ignorable_values | Values _ -> Ref
  | Naked_floats -> F64
  | Naked_float32s -> F32
  | Naked_ints -> Int
  | Naked_int64s | Naked_nativeints -> I64
  | Naked_int8s | Naked_int16s | Naked_int32s -> I32
  | Naked_vec128s -> V128
  | Naked_vec256s | Naked_vec512s | Naked_masks ->
    unsupported "array set kind %a" P.Array_set_kind.print k

let push_index st env idx offset =
  push_simple st env idx Int;
  ins st "i32.wrap_i64";
  if offset <> 0 then (ins st "i32.const %d" offset; ins st "i32.add")

let field_access (kind : P.Block_access_kind.t) field =
  let field = Target_ocaml_int.to_int field in
  match kind with
  | Values { field_kind; _ } ->
    let r : repr =
      match field_kind with Immediate -> Int | Any_value -> Ref
    in
    `Array ("$block", field + 1, r)
  | Naked_floats _ -> `Array ("$float_array", field, F64)
  | Mixed { shape; field_kind; _ } ->
    let r : repr =
      match field_kind with
      | Value_prefix Immediate -> Int
      | Value_prefix Any_value -> Ref
      | Flat_suffix e -> repr_of_flat e
    in
    let slot = match field_kind with Value_prefix _ -> Ref | Flat_suffix _ -> r in
    `Struct (mixed_type shape, field + 1, r, slot)

let int_binop st (k : K.Standard_int.t) (arith : P.binary_int_arith_op) =
  let r = repr_of_standard_int k in
  let t = match r with I32 -> "i32" | _ -> "i64" in
  let name =
    match arith with
    | Add -> "add"
    | Sub -> "sub"
    | Mul -> "mul"
    | Div Signed -> "div_s"
    | Div Unsigned -> "div_u"
    | Mod Signed -> "rem_s"
    | Mod Unsigned -> "rem_u"
    | And -> "and"
    | Or -> "or"
    | Xor -> "xor"
  in
  (match k, arith with
  | (Naked_int32 | Naked_int64 | Naked_nativeint), Div Signed ->
    let divisor = fresh_local st "divisor" r and dividend = fresh_local st "dividend" r in
    emit st (Set divisor);
    emit st (Set dividend);
    ins st "(if (result %s) (%s.eq (local.get %s) (%s.const -1)) \
            (then (%s.sub (%s.const 0) (local.get %s))) \
            (else (%s.div_s (local.get %s) (local.get %s))))"
      t t divisor t t t dividend t dividend divisor
  | _ -> op st (t ^ "." ^ name));
  (match k, arith with
  | (Tagged_immediate | Naked_immediate), (Add | Sub | Mul | Div _ | Mod _) ->
    norm63 st
  | Naked_int8, _ -> ins st "i32.extend8_s"
  | Naked_int16, _ -> ins st "i32.extend16_s"
  | _ -> ());
  r

let int_shift st env (k : K.Standard_int.t) (op : P.int_shift_op) a b =
  let r = repr_of_standard_int k in
  match r with
  | I32 ->
    push_simple st env a I32;
    push_simple st env b Int;
    ins st "i32.wrap_i64";
    ins st "i32.%s"
      (match op with Lsl -> "shl" | Lsr -> "shr_u" | Asr -> "shr_s");
    (match k with
    | Naked_int8 -> ins st "i32.extend8_s"
    | Naked_int16 -> ins st "i32.extend16_s"
    | _ -> ());
    I32
  | _ ->
    push_simple st env a r;
    (match r, op with
    | Int, Lsr ->
      ins st "i64.const 0x7fffffffffffffff";
      ins st "i64.and"
    | _ -> ());
    push_simple st env b Int;
    ins st "i64.%s"
      (match op with Lsl -> "shl" | Lsr -> "shr_u" | Asr -> "shr_s");
    if r = Int then norm63 st;
    r

let comparison_suffix (c : P.signed_or_unsigned P.comparison) =
  match c with
  | Eq -> "eq"
  | Neq -> "ne"
  | Lt Signed -> "lt_s"
  | Lt Unsigned -> "lt_u"
  | Gt Signed -> "gt_s"
  | Gt Unsigned -> "gt_u"
  | Le Signed -> "le_s"
  | Le Unsigned -> "le_u"
  | Ge Signed -> "ge_s"
  | Ge Unsigned -> "ge_u"

let int_comp st env (k : K.Standard_int.t)
    (behaviour : P.signed_or_unsigned P.comparison_behaviour) a b =
  let r = repr_of_standard_int k in
  let t = match r with I32 -> "i32" | _ -> "i64" in
  let push x = push_simple st env x r in
  match behaviour with
  | Yielding_bool c ->
    push a;
    push b;
    op st (t ^ "." ^ comparison_suffix c);
    bool_of_i32 st;
    Int
  | Yielding_int_like_compare_functions s ->
    let gt, lt =
      match s with Signed -> "gt_s", "lt_s" | Unsigned -> "gt_u", "lt_u"
    in
    push a;
    push b;
    ins st "%s.%s" t gt;
    push a;
    push b;
    ins st "%s.%s" t lt;
    ins st "i32.sub";
    ins st "i64.extend_i32_s";
    Int

let float_comp st env (w : P.float_bitwidth)
    (behaviour : unit P.comparison_behaviour) a b =
  let r, t = match w with Float64 -> F64, "f64" | Float32 -> F32, "f32" in
  let push x = push_simple st env x r in
  match behaviour with
  | Yielding_bool c ->
    push a;
    push b;
    ins st "%s.%s" t
      (match c with
      | Eq -> "eq"
      | Neq -> "ne"
      | Lt () -> "lt"
      | Gt () -> "gt"
      | Le () -> "le"
      | Ge () -> "ge");
    bool_of_i32 st;
    Int
  | Yielding_int_like_compare_functions () ->
    let op o = push a; push b; ins st "%s.%s" t o in
    let self x = push x; push x; ins st "%s.eq" t in
    op "gt";
    op "lt";
    ins st "i32.sub";
    self a;
    ins st "i32.add";
    self b;
    ins st "i32.sub";
    ins st "i64.extend_i32_s";
    Int

let num_conv st (src : K.Standard_int_or_float.t)
    (dst : K.Standard_int_or_float.t) =
  let rs = repr_of_standard_int_or_float src in
  let rd = repr_of_standard_int_or_float dst in
  (match rs, rd with
  | (Int | I64), (Int | I64) -> if rd = Int && rs = I64 then norm63 st
  | (Int | I64), I32 -> ins st "i32.wrap_i64"
  | I32, (Int | I64) -> ins st "i64.extend_i32_s"
  | I32, I32 -> ()
  | (Int | I64), F64 -> op st "f64.convert_i64_s"
  | (Int | I64), F32 -> ins st "f32.convert_i64_s"
  | I32, F64 -> ins st "f64.convert_i32_s"
  | I32, F32 -> ins st "f32.convert_i32_s"
  | F64, (Int | I64) ->
    ins st "i64.trunc_sat_f64_s";
    if rd = Int then norm63 st
  | F32, (Int | I64) ->
    ins st "i64.trunc_sat_f32_s";
    if rd = Int then norm63 st
  | F64, I32 -> ins st "i32.trunc_sat_f64_s"
  | F32, I32 -> ins st "i32.trunc_sat_f32_s"
  | F64, F32 -> ins st "f32.demote_f64"
  | F32, F64 -> ins st "f64.promote_f32"
  | F64, F64 | F32, F32 -> ()
  | (Ref | V128), _ | _, (Ref | V128) ->
    Misc.fatal_error "Wasoxcaml: bad conversion");
  (match dst with
  | Naked_int8 -> ins st "i32.extend8_s"
  | Naked_int16 -> ins st "i32.extend16_s"
  | _ -> ());
  rd

let pending_symbols = ref Symbol.Set.empty
let forward_fields : (Symbol.t * int * Symbol.t) list ref = ref []

let once name f =
  if not (Hashtbl.mem on_demand name)
  then (
    Hashtbl.add on_demand name ();
    f ())

let box_type (b : K.Boxable_number.t) =
  match b with
  | Naked_float -> "$float", F64
  | Naked_float32 -> "$float32", F32
  | Naked_int32 -> "$int32", I32
  | Naked_int64 -> "$int64", I64
  | Naked_nativeint -> "$nativeint", I64
  | Naked_vec128 -> "$vec128", V128
  | Naked_vec256 | Naked_vec512 | Naked_mask ->
    unsupported "boxed vectors wider than 128 bits"

let box st (ty, _) = emit st (New ty)

let unbox st (ty, _) =
  emit st (Cast ty);
  emit st (Field (ty, 0))

let uniform_box : repr -> _ = function
  | Ref | Int -> assert false
  | F64 -> box_type Naked_float
  | F32 -> box_type Naked_float32
  | I32 -> box_type Naked_int32
  | I64 -> box_type Naked_int64
  | V128 -> box_type Naked_vec128

let to_uniform st r =
  match r with
  | Ref -> ()
  | Int -> box_int st
  | _ -> box st (uniform_box r)

let of_uniform st r =
  match r with
  | Ref -> ()
  | Int -> unbox_int st
  | _ -> unbox st (uniform_box r)

let non_null st r = if r = Ref then op st "ref.as_non_null"

let repeat n s = String.concat "" (List.init n (fun _ -> s))

let closure_type n =
  if n = 1
  then "$closure"
  else
    let cl = Printf.sprintf "$closure_%d" n in
    once cl (fun () ->
        let fn = Printf.sprintf "$fun_%d" n in
        define_type fn (Func (List.init (n + 1) (fun _ -> Eqref), [Eqref; Eqref]));
        define_type cl (Sub (false, Some "$closure", [Ref "$apply1"; Ref fn])));
    cl

let uniform_arity code_id =
  let m = code_meta code_id in
  let pa = Code_metadata.params_arity m in
  if Code_metadata.is_tupled m
  then 1
  else if List.exists (function _ :: _ :: _ -> true | _ -> false)
      (Flambda_arity.unarize_per_parameter pa)
  then unsupported "closures over functions with unboxed product parameters"
  else
    match reprs_of_arity pa with
    | [] -> unsupported "closures over functions without parameters"
    | l -> List.length l

let value_slot_repr vs =
  match repr_of_kind (Value_slot.kind vs) with
  | Some Ref when Value_slot.is_always_immediate vs -> Int
  | Some r -> r
  | None -> unsupported "value slot %a" Value_slot.print vs

let record_set closures names soc =
  let funs =
    Function_slot.Lmap.bindings
      (Function_declarations.funs_in_order (Set_of_closures.function_decls soc))
  in
  let vslots = Value_slot.Map.keys (Set_of_closures.value_slots soc) in
  let fslots =
    if List.length funs > 1
    then Function_slot.Set.of_list (List.map fst funs)
    else Function_slot.Set.empty
  in
  List.iter
    (fun (fs, (decl : Function_declarations.code_id_in_function_declaration)) ->
      let arity =
        match decl with
        | Deleted _ -> None
        | Code_id { code_id; _ } -> Some (uniform_arity code_id)
      in
      let info =
        match Function_slot.Map.find_opt fs !slot_infos with
        | None -> { s_arity = arity; s_vslots = vslots; s_fslots = fslots }
        | Some i ->
          let s_arity =
            match i.s_arity, arity with
            | None, a | a, None -> a
            | Some a, Some b when a = b -> Some a
            | Some _, Some _ ->
              unsupported "function slot %a with two arities" Function_slot.print fs
          in
          { s_arity;
            s_vslots = Value_slot.Set.union i.s_vslots vslots;
            s_fslots = Function_slot.Set.union i.s_fslots fslots
          }
      in
      slot_infos := Function_slot.Map.add fs info !slot_infos)
    funs;
  List.fold_left2 (fun known name (_, decl) ->
      match (decl : Function_declarations.code_id_in_function_declaration) with
      | Code_id {code_id; _} -> Simple.Map.add name code_id known
      | Deleted _ -> known) closures names funs

let slot_key cu stamp = Compilation_unit.full_path_as_string cu ^ "/" ^ string_of_int stamp

let vkey v = slot_key (Value_slot.get_compilation_unit v) (Value_slot.stamp v)

let fkey f = slot_key (Function_slot.get_compilation_unit f) (Function_slot.stamp f)

let repr_codes = [ Ref, "v"; Int, "n"; F64, "f"; F32, "s"; I32, "w"; I64, "l"; V128, "x" ]

let add_layout fs arity vs fs_keys =
  let base, super =
    match arity with
    | None | Some 1 -> 1, "$closure"
    | Some n -> 2, closure_type n
  in
  let nv = List.length vs in
  let vfields = List.mapi (fun j (k, r) -> k, (base + j, r)) vs in
  let ffields = List.mapi (fun j k -> k, base + nv + j) fs_keys in
  let cu = Function_slot.get_compilation_unit fs in
  let cty =
    Printf.sprintf "$clos_%s%s_%d"
      (if is_local_unit cu then "" else sanitize (Compilation_unit.full_path_as_string cu) ^ ".")
      (sanitize (Function_slot.name fs)) (Function_slot.stamp fs)
  in
  let fields =
    W.Ref "$apply1" ::
    (if base = 2 then [W.Ref (Printf.sprintf "$fun_%d" (Option.get arity))] else [])
    @ List.map (fun (_, r) -> value r) vs
  in
  if fs_keys = [] then define_type cty (Sub (true, Some super, fields))
  else (
    direct := false;
    Printf.bprintf buf_types "  (type %s (sub final %s (struct%s%s)))\n"
      cty super
      (String.concat "" (List.map (fun t -> Printf.sprintf " (field %s)" (W.value_name t)) fields))
      (repeat (List.length fs_keys) " (field (mut eqref))"));
  let l = { cty; arity; vfields; ffields } in
  closure_layouts := Function_slot.Map.add fs l !closure_layouts;
  l

let foreign_layout fs =
  let cu = Function_slot.get_compilation_unit fs in
  let file = Compilation_unit.base_filename cu in
  let tbl =
    match Hashtbl.find_opt foreign_layouts file with
    | Some t -> t
    | None ->
      let t = Hashtbl.create 16 in
      (match Load_path.find_normalized (file ^ ".cmx") with
      | exception Not_found -> ()
      | cmx ->
        let layouts = Filename.chop_extension cmx ^ ".wasox" in
        let ic =
          try open_in_bin layouts
          with Sys_error _ ->
            Misc.fatal_errorf "Wasoxcaml: %s has no %s; compile it with wasox" cmx layouts
        in
        (try
           while true do
             match String.split_on_char ' ' (input_line ic) with
             | stamp :: rest -> Hashtbl.replace t (int_of_string stamp) rest
             | [] -> ()
           done
         with End_of_file -> ());
        close_in ic);
      Hashtbl.add foreign_layouts file t;
      t
  in
  match Hashtbl.find_opt tbl (Function_slot.stamp fs) with
  | None -> None
  | Some [] -> Misc.fatal_error "Wasoxcaml: bad .wasox file"
  | Some (arity :: fields) ->
    let arity = match int_of_string arity with 0 -> None | n -> Some n in
    let vs, fs_keys = List.partition (fun f -> String.contains f ':') fields in
    let vs =
      List.map
        (fun v ->
          match String.split_on_char ':' v with
          | [ k; c ] -> k, fst (List.find (fun (_, c') -> c = c') repr_codes)
          | _ -> Misc.fatal_error "Wasoxcaml: bad .wasox file")
        vs
    in
    Some (add_layout fs arity vs fs_keys)

let layout_closures () =
  Function_slot.Map.iter
    (fun fs i ->
      let foreign =
        if is_local_unit (Function_slot.get_compilation_unit fs) then None else foreign_layout fs
      in
      match foreign with
      | Some l ->
        if l.arity <> i.s_arity && i.s_arity <> None
           || Value_slot.Set.exists (fun v -> not (List.mem_assoc (vkey v) l.vfields)) i.s_vslots
        then unsupported "function slot %a with a layout unlike its unit's" Function_slot.print fs
      | None ->
        ignore
          (add_layout fs i.s_arity
             (List.map (fun v -> vkey v, value_slot_repr v) (Value_slot.Set.elements i.s_vslots))
             (List.map fkey (Function_slot.Set.elements i.s_fslots))))
    !slot_infos

let write_layouts file =
  let oc = open_out_bin file in
  Function_slot.Map.iter
    (fun fs l ->
      if is_local_unit (Function_slot.get_compilation_unit fs)
      then
        Printf.fprintf oc "%d %d%s%s\n" (Function_slot.stamp fs)
          (Option.value l.arity ~default:0)
          (String.concat ""
             (List.map (fun (k, (_, r)) -> " " ^ k ^ ":" ^ List.assoc r repr_codes) l.vfields))
          (String.concat "" (List.map (fun (k, _) -> " " ^ k) l.ffields)))
    !closure_layouts;
  close_out oc

let closure_layout fs =
  match Function_slot.Map.find_opt fs !closure_layouts with
  | Some l -> l
  | None -> (
    match
      if is_local_unit (Function_slot.get_compilation_unit fs) then None else foreign_layout fs
    with
    | Some l -> l
    | None -> unsupported "function slot %a without a layout" Function_slot.print fs)

let curry_function n =
  let name = Printf.sprintf "$curry_%d" n in
  once name (fun () ->
      let cl = closure_type n in
      let open W in
      let args = List.init n (fun i -> [Get "$args"; I32_const i; Array_get "$block"]) in
      define (func name ["$x", Eqref; "$c", Eqref] [Eqref; Eqref]
        ~locals:["$p", Ref "$pap"; "$f", Nullable "$closure";
                 "$args", Nullable "$block"; "$len", I32]
        ([ Get "$c"; Test "$pap"; If None;
           Get "$c"; Cast "$pap"; Set "$p";
           Get "$p"; Field ("$pap", 1); Set "$f";
           Get "$p"; Field ("$pap", 2); Op "array.len"; Set "$len";
           Get "$x"; Op "ref.as_non_null"; Get "$len"; I32_const 1; Op "i32.add";
           Array_new "$block"; Set "$args";
           Get "$args"; I32_const 0; Get "$p"; Field ("$pap", 2); I32_const 0;
           Get "$len"; Copy "$block"; Else;
           Get "$c"; Cast "$closure"; Set "$f";
           Get "$x"; Op "ref.as_non_null"; Array_fixed ("$block", 1); Set "$args"; End;
           Get "$args"; Op "array.len"; I32_const n; Op "i32.eq"; If None ]
         @ List.concat args
         @ [ Get "$f"; Get "$f"; Cast cl; Field (cl, 1); Tail_ref (Printf.sprintf "$fun_%d" n);
             End; Ref_func name; Get "$f"; Op "ref.as_non_null"; Get "$args";
             Op "ref.as_non_null"; New "$pap"; Null ])));
  name

let apply_function m =
  let name = Printf.sprintf "$caml_apply_%d" m in
  once name (fun () ->
      let cl = closure_type m in
      let b = buf_funcs in
      Printf.bprintf b "  (func %s%s (param $f eqref) (result eqref eqref)\n" name
        (String.concat "" (List.init m (fun i -> Printf.sprintf " (param $a%d eqref)" i)));
      Printf.bprintf b "    (local $e eqref)\n";
      Printf.bprintf b
        "    (if (ref.test (ref %s) (local.get $f))\n\
        \      (then\n\
        \        (return_call_ref $fun_%d%s (local.get $f)\n\
        \          (struct.get %s 1 (ref.cast (ref %s) (local.get $f))))))\n"
        cl m
        (String.concat "" (List.init m (fun i -> Printf.sprintf " (local.get $a%d)" i)))
        cl cl;
      for i = 0 to m - 1 do
        Printf.bprintf b
          "    (%s $apply1 (local.get $a%d) (local.get $f)\n\
          \      (struct.get $closure 0 (ref.cast (ref $closure) (local.get $f))))\n"
          (if i = m - 1 then "return_call_ref" else "call_ref") i;
        if i < m - 1
        then
          Printf.bprintf b
            "    (local.set $e)\n\
            \    (local.set $f)\n\
            \    (if (i32.eqz (ref.is_null (local.get $e)))\n\
            \      (then (return (ref.null eq) (local.get $e))))\n"
      done;
      Printf.bprintf b "  )\n");
  name

let uniform_entry code_id =
  let name = code_name code_id ^ ".u" in
  once name (fun () ->
      let sg = code_sig code_id in
      let n = uniform_arity code_id in
      let tupled = Code_metadata.is_tupled (code_meta code_id) in
      let r =
        match sg.results with
        | [ r ] -> r
        | _ -> unsupported "closures over functions with %d results" (List.length sg.results)
      in
      let st = state () in
      let params = List.init n (fun i -> Printf.sprintf "$a%d" i, W.Eqref) @ ["$c", W.Eqref] in
      List.iteri
        (fun i pr ->
          if tupled
          then (
             emit st (Get "$a0");
             emit st (Cast "$block");
             emit st (I32_const (i + 1));
             emit st (Array_get "$block"))
           else emit st (Get (Printf.sprintf "$a%d" i));
          of_uniform st pr)
        sg.params;
      emit st (Get "$c");
      if r = Ref then emit st (Tail sg.fname)
      else (
        emit st (Call sg.fname);
        let e = fresh_local st "e" Ref in
        emit st (Set e);
        to_uniform st r;
        emit st (Get e));
      define (W.func name params [Eqref; Eqref] ~locals:(bindings st.locals) (List.rev st.body)));
  name

let byte_access (width : P.string_accessor_width) =
  match width with
  | Eight -> 1, Int
  | Sixteen -> 2, Int
  | Thirty_two -> 4, I32
  | Sixty_four -> 8, I64
  | _ -> unsupported "byte access width"

let primitive st env (p : P.t) : repr option =
  let cell a i =
    push_simple st env a Ref;
    ins st "ref.cast (ref $block)";
    push_index st env i 1
  in
  match p with
  | Nullary (Invalid _) ->
    ins st "unreachable";
    Some Ref
  | Nullary (Poll | Cpu_relax | Enter_inlined_apply _) -> None
  | Nullary Domain_index -> emit st (I64_const 0L); Some Int
  | Nullary ((Dls_get | Tls_get) as op) ->
    let name = if op = Dls_get then "dls" else "tls" in
    if not (Hashtbl.mem imports name) then (
      Hashtbl.add imports name ();
      Printf.bprintf buf_imports "  (import \"env\" \"wasox_%s\" (global $%s (mut (ref eq))))\n" name name);
    ins st "global.get $%s" name;
    Some Ref
  | Nullary _ -> unsupported "primitive %a" P.print p
  | Unary (Untag_immediate, x) when simple_repr env x = Ref ->
    push_simple st env x Ref;
    ins st "ref.as_non_null call $untag_immediate";
    Some Int
  | Unary (Untag_immediate, x) | Unary (Tag_immediate, x) ->
    push_simple st env x Int;
    Some Int
  | Unary (Opaque_identity _, x) -> Some (push_simple_raw st env x)
  | Unary ((Duplicate_array _ | Obj_dup _), x) ->
    if not (Hashtbl.mem imports "caml_obj_dup") then (
      Hashtbl.add imports "caml_obj_dup" ();
      Buffer.add_string buf_imports
        "  (import \"env\" \"caml_obj_dup\" (func $caml_obj_dup (param (ref eq)) (result (ref eq))))\n");
    push_simple st env x Ref;
    non_null st Ref;
    ins st "call $caml_obj_dup";
    Some Ref
  | Unary (String_length _, x) ->
    push_simple st env x Ref;
    ins st "ref.cast (ref $bytes)";
    ins st "array.len";
    ins st "i64.extend_i32_u";
    Some Int
  | Unary (Unbox_number Naked_float, x) when simple_repr env x = F64 ->
    push_simple st env x F64;
    Some F64
  | Unary (Unbox_number b, x) ->
    let (_, r) as bt = box_type b in
    push_simple st env x Ref;
    unbox st bt;
    Some r
  | Unary (Box_number (b, _), x) ->
    let (_, r) as bt = box_type b in
    push_simple st env x r;
    box st bt;
    Some Ref
  | Unary (Block_load { kind; field; _ }, x) -> (
    push_simple st env x Ref;
    match field_access kind field with
    | `Array (ty, i, r) ->
      ins st "ref.cast (ref %s)" ty;
      ins st "i32.const %d" i;
      ins st "array.get %s" ty;
      if r = Int && ty = "$block" then (if st.keep_ref then Some Ref else (unbox_int st; Some r))
      else Some r
    | `Struct (ty, i, r, slot) ->
      ins st "ref.cast (ref %s)" ty;
      ins st "struct.get %s %d" ty i;
      coerce st ~from:slot ~to_:r;
      Some r)
  | Unary (Project_value_slot { project_from; value_slot }, x) ->
    let l = closure_layout project_from in
    let i, r =
      match List.assoc_opt (vkey value_slot) l.vfields with
      | Some f -> f
      | None -> Misc.fatal_errorf "Wasoxcaml: no value slot %a" Value_slot.print value_slot
    in
    push_simple st env x Ref;
    ins st "ref.cast (ref %s)" l.cty;
    ins st "struct.get %s %d" l.cty i;
    Some r
  | Unary (Project_function_slot { move_from; move_to }, x)
    when Function_slot.equal move_from move_to ->
    push_simple st env x Ref;
    Some Ref
  | Unary (Project_function_slot { move_from; move_to }, x) ->
    let l = closure_layout move_from in
    push_simple st env x Ref;
    ins st "ref.cast (ref %s)" l.cty;
    ins st "struct.get %s %d" l.cty (List.assoc (fkey move_to) l.ffields);
    Some Ref
  | Unary (Is_null, x) ->
    push_simple st env x Ref;
    null_value st;
    ins st "ref.eq";
    bool_of_i32 st;
    Some Int
  | Unary (Is_int _, x) -> (
    match simple_repr env x with
    | Int ->
      ins st "i64.const 1";
      Some Int
    | _ ->
      push_simple st env x Ref;
      let y = scratch st Ref in
      List.iter (emit st) [ W.Tee y; Test "i31"; Get y; Test "$large"; Op "i32.or" ];
      bool_of_i32 st;
      Some Int)
  | Unary (Get_tag, x) ->
    push_simple st env x Ref;
    ins st "call $get_tag";
    ins st "i64.extend_i32_u";
    Some Int
  | Unary (Bigarray_length {dimension}, x) ->
    push_simple st env x Ref;
    ins st "ref.cast (ref $bigarray)";
    ins st "struct.get $bigarray 1";
    ins st "i32.const %d array.get $block call $unbox_int" dimension;
    Some Int
  | Unary (Array_length (Array_kind Naked_floats), x) ->
    push_simple st env x Ref;
    let y = scratch st Ref in
    List.iter (emit st)
      [ W.Tee y; Test "$float_array"; If (Some W.I64); Get y; Cast "$float_array"; Op "array.len";
        Op "i64.extend_i32_u"; Else; Get y; Call "$array_length"; End ];
    Some Int
  | Unary (Array_length Float_array_opt_dynamic, x) ->
    push_simple st env x Ref;
    ins st "call $array_length";
    Some Int
  | Unary (Array_length (Array_kind k), x) ->
    let ty, _, off = array_type k in
    push_simple st env x Ref;
    ins st "ref.cast (ref %s)" ty;
    if padded_width ty <> None then ins st "call %s_length" ty
    else ins st "array.len";
    if off <> 0 then (ins st "i32.const %d" off; ins st "i32.sub");
    ins st "i64.extend_i32_u";
    Some Int
  | Unary (Int_arith (k, Not), x) ->
    let r = repr_of_standard_int k in
    push_simple st env x r;
    (match r with
    | I32 -> ins st "i32.const -1"; ins st "i32.xor"
    | _ -> ins st "i64.const -1"; ins st "i64.xor");
    Some r
  | Unary (Int_arith (kind, Swap_byte_endianness), x) ->
    let r = repr_of_standard_int kind in
    let t = wasm_type r in
    let n = match kind with
      | Tagged_immediate -> 2
      | Naked_int32 -> 4
      | Naked_int64 | Naked_nativeint -> 8
      | _ -> unsupported "primitive %a" P.print p
    in
    for i = 0 to n - 1 do
      if i > 0 then ins st "%s.const 8 %s.shl" t t;
      push_simple st env x r;
      if i > 0 then ins st "%s.const %d %s.shr_u" t (8 * i) t;
      ins st "%s.const 255 %s.and" t t;
      if i > 0 then ins st "%s.or" t
    done;
    Some r
  | Unary (Float_arith (w, op), x) ->
    let r, t = match w with Float64 -> F64, "f64" | Float32 -> F32, "f32" in
    push_simple st env x r;
    ins st "%s.%s" t (match op with Abs -> "abs" | Neg -> "neg");
    Some r
  | Unary (Num_conv { src; dst }, x) ->
    push_simple st env x (repr_of_standard_int_or_float src);
    Some (num_conv st src dst)
  | Unary (Boolean_not _, x) ->
    push_simple st env x Int;
    ins st "i64.const 1";
    ins st "i64.xor";
    Some Int
  | Unary ((End_region _ | End_try_region _), _) -> None
  | Unary (Reinterpret_64_bit_word w, x) -> (
    match w with
    | Unboxed_int64_as_unboxed_float64 ->
      push_simple st env x I64;
      ins st "f64.reinterpret_i64";
      Some F64
    | Unboxed_float64_as_unboxed_int64 ->
      push_simple st env x F64;
      ins st "i64.reinterpret_f64";
      Some I64
    | Tagged_int63_as_unboxed_int64 | Unboxed_int64_as_tagged_int63 ->
      unsupported "primitive %a" P.print p)
  | Unary (Is_boxed_float, x) ->
    push_simple st env x Ref;
    ins st "ref.test (ref $float)";
    bool_of_i32 st;
    Some Int
  | Unary (Is_flat_float_array, x) ->
    push_simple st env x Ref;
    ins st "ref.test (ref $float_array)";
    bool_of_i32 st;
    Some Int
  | Unary (Make_lazy { lazy_tag; _ }, x) ->
    ins st "(ref.i31 (i32.const %d))" (Tag.to_int (P.Lazy_block_tag.to_tag lazy_tag));
    push_simple st env x Ref;
    non_null st Ref;
    ins st "array.new_fixed $block 2";
    Some Ref
  | Unary _ -> unsupported "primitive %a" P.print p
  | Binary (Block_set { kind; field; _ }, x, v) -> (
    push_simple st env x Ref;
    match field_access kind field with
    | `Array (ty, i, r) ->
      ins st "ref.cast (ref %s)" ty;
      ins st "i32.const %d" i;
      push_simple st env v (if ty = "$block" then Ref else r);
      if ty = "$block" then non_null st Ref;
      ins st "array.set %s" ty;
      unit_value st;
      Some Ref
    | `Struct (ty, i, _, slot) ->
      ins st "ref.cast (ref %s)" ty;
      push_simple st env v slot;
      ins st "struct.set %s %d" ty i;
      unit_value st;
      Some Ref)
  | Binary (Read_offset (kind, _), x, i) when repr_of_kind_ws kind = Some I64 ->
    if not (Hashtbl.mem imports "wasox_read_offset_i64") then (
      Hashtbl.add imports "wasox_read_offset_i64" ();
      Buffer.add_string buf_imports
        "  (import \"env\" \"wasox_read_offset_i64\" (func $read_offset_i64 (param eqref i64) (result i64)))\n");
    push_simple st env x Ref;
    push_simple st env i I64;
    ins st "call $read_offset_i64";
    Some I64
  | Ternary (Write_offset (_, kind, _), x, i, v) when repr_of_kind_ws kind = Some I64 ->
    if not (Hashtbl.mem imports "wasox_write_offset_i64") then (
      Hashtbl.add imports "wasox_write_offset_i64" ();
      Buffer.add_string buf_imports
        "  (import \"env\" \"wasox_write_offset_i64\" (func $write_offset_i64 (param eqref i64 i64)))\n");
    push_simple st env x Ref;
    push_simple st env i I64;
    push_simple st env v I64;
    ins st "call $write_offset_i64";
    unit_value st;
    Some Ref
  | Binary (Bigarray_load (_, Int64, C), a, i) ->
    push_simple st env a Ref;
    ins st "ref.cast (ref $bigarray) struct.get $bigarray 2 ref.cast (ref $int64_array)";
    push_index st env i 0;
    ins st "array.get $int64_array";
    Some I64
  | Binary (Array_load (ak, lk, _), a, i) ->
    let ty, elt, off = array_type ak in
    let r = load_repr lk in
    push_simple st env a Ref;
    ins st "ref.cast (ref %s)" ty;
    push_index st env i off;
    ins st "array.get %s" ty;
    if st.keep_ref && elt = Ref && r = Int then Some Ref
    else (coerce st ~from:elt ~to_:r; Some r)
  | Binary (String_or_bigstring_load ((String | Bytes), width), s, i) ->
    let n, r = byte_access width in
    let t = wasm_type r in
    for j = n - 1 downto 0 do
      if j < n - 1 then ins st "%s.const 8 %s.shl" t t;
      push_simple st env s Ref;
      ins st "ref.cast (ref $bytes)";
      push_index st env i j;
      ins st "array.get_u $bytes";
      if r <> I32 then ins st "i64.extend_i32_u";
      if j < n - 1 then ins st "%s.or" t
    done;
    Some r
  | Binary (Atomic_load (Field_index, _), a, i) ->
    cell a i;
    ins st "array.get $block";
    Some Ref
  | Binary (Phys_equal c, a, b) ->
    (match simple_repr env a, simple_repr env b with
    | Int, Int ->
      push_simple st env a Int;
      push_simple st env b Int;
      ins st "i64.eq"
    | _ when small_immediate a || small_immediate b ->
      push_simple st env a Ref;
      push_simple st env b Ref;
      op st "ref.eq"
    | _ ->
      push_simple st env a Ref;
      push_simple st env b Ref;
      ins st "call $phys_equal");
    (match c with Eq -> () | Neq -> ins st "i32.eqz");
    bool_of_i32 st;
    Some Int
  | Binary (Int_arith (k, op), a, b) ->
    let r = repr_of_standard_int k in
    push_simple st env a r;
    push_simple st env b r;
    Some (int_binop st k op)
  | Binary (Int_shift (k, op), a, b) -> Some (int_shift st env k op a b)
  | Binary (Int_comp (k, behaviour), a, b) ->
    Some (int_comp st env k behaviour a b)
  | Binary (Float_arith (w, arith), a, b) ->
    let r, t = match w with Float64 -> F64, "f64" | Float32 -> F32, "f32" in
    push_simple st env a r;
    push_simple st env b r;
    op st (t ^ "." ^
      (match arith with Add -> "add" | Sub -> "sub" | Mul -> "mul" | Div -> "div"));
    Some r
  | Binary (Float_comp (w, behaviour), a, b) ->
    Some (float_comp st env w behaviour a b)
  | Binary _ -> unsupported "primitive %a" P.print p
  | Ternary (Array_set (ak, sk), a, i, v) ->
    let ty, elt, off = array_type ak in
    push_simple st env a Ref;
    ins st "ref.cast (ref %s)" ty;
    push_index st env i off;
    let r = set_repr sk in
    push_simple st env v r;
    coerce st ~from:r ~to_:elt;
    non_null st elt;
    ins st "array.set %s" ty;
    unit_value st;
    Some Ref
  | Ternary (Bigarray_set (_, Int64, C), a, i, x) ->
    push_simple st env a Ref;
    ins st "ref.cast (ref $bigarray) struct.get $bigarray 2 ref.cast (ref $int64_array)";
    push_index st env i 0;
    push_simple st env x I64;
    ins st "array.set $int64_array";
    unit_value st;
    Some Ref
  | Ternary (Bytes_or_bigstring_set (Bytes, width), s, i, x) ->
    let n, _ = byte_access width in
    let r = if n = 8 then I64 else I32 in
    let t = wasm_type r in
    for j = 0 to n - 1 do
      push_simple st env s Ref;
      ins st "ref.cast (ref $bytes)";
      push_index st env i j;
      push_simple st env x r;
      if j > 0 then ins st "%s.const %d %s.shr_u" t (8 * j) t;
      if r <> I32 then ins st "i32.wrap_i64";
      ins st "array.set $bytes"
    done;
    unit_value st;
    Some Ref
  | Ternary (Atomic_int_arith (Field_index, arith), a, i, operand) ->
    let old = fresh_local st "old" Int in
    cell a i;
    ins st "array.get $block call $unbox_int local.set %s" old;
    cell a i;
    emit st (Get old);
    push_simple st env operand Int;
    ignore (int_binop st Tagged_immediate
      (match arith with Fetch_add | Add -> Add | Sub -> Sub | And -> And | Or -> Or | Xor -> Xor));
    ins st "call $box_int ref.as_non_null array.set $block";
    if arith = Fetch_add then (emit st (Get old); Some Int)
    else (unit_value st; Some Ref)
  | Ternary (Atomic_set (Field_index, _, _), a, i, replacement) ->
    cell a i;
    push_simple st env replacement Ref;
    non_null st Ref;
    ins st "array.set $block";
    unit_value st;
    Some Ref
  | Ternary (Atomic_exchange (Field_index, _, _), a, i, replacement) ->
    cell a i;
    ins st "array.get $block";
    cell a i;
    push_simple st env replacement Ref;
    non_null st Ref;
    ins st "array.set $block";
    Some Ref
  | Quaternary (Atomic_compare_exchange { offset_units = Field_index; _ }, a, i, expected, replacement) ->
    let old = fresh_local st "old" Ref in
    cell a i;
    ins st "array.get $block local.tee %s" old;
    push_simple st env expected Ref;
    ins st "call $phys_equal if";
    cell a i;
    push_simple st env replacement Ref;
    non_null st Ref;
    ins st "array.set $block end";
    emit st (Get old);
    Some Ref
  | Quaternary (Atomic_compare_and_set (Field_index, _, _), a, i, expected, replacement) ->
    cell a i;
    ins st "array.get $block";
    push_simple st env expected Ref;
    ins st "call $phys_equal";
    ins st "if (result i64)";
    cell a i;
    push_simple st env replacement Ref;
    non_null st Ref;
    ins st "array.set $block";
    ins st "i64.const 1";
    ins st "else";
    ins st "i64.const 0";
    ins st "end";
    Some Int
  | Ternary _ | Quaternary _ -> unsupported "primitive %a" P.print p
  | Variadic ((Begin_region _ | Begin_try_region _), _) -> None
  | Variadic (Make_block (Values (tag, _), _, _), fields) ->
    ins st "(ref.i31 (i32.const %d))" (Tag.to_int (Tag.Scannable.to_tag tag));
    List.iter (fun f -> push_simple st env f Ref; non_null st Ref) fields;
    ins st "array.new_fixed $block %d" (List.length fields + 1);
    Some Ref
  | Variadic (Make_block (Naked_floats, _, _), fields) ->
    List.iter (fun f -> push_simple st env f F64) fields;
    ins st "array.new_fixed $float_array %d" (List.length fields);
    Some Ref
  | Variadic (Make_block (Mixed (tag, shape), _, _), fields) ->
    let ty = mixed_type shape in
    let kinds = K.Mixed_block_shape.field_kinds shape in
    ins st "i32.const %d" (Tag.to_int (Tag.Scannable.to_tag tag));
    List.iteri
      (fun i f -> push_simple st env f (Option.get (repr_of_kind kinds.(i))))
      fields;
    ins st "struct.new %s" ty;
    Some Ref
  | Variadic (Make_array (ak, _, _), elts) ->
    let ty, elt, off = array_type ak in
    if off = 1 then ins st "(ref.i31 (i32.const 0))";
    push_padded_array st ty elt (List.length elts + off) (fun () ->
        List.iter (fun e -> push_simple st env e elt; non_null st elt) elts);
    Some Ref

let set_params st env args params =
  let pairs =
    List.filter_map
      (fun (arg, param) ->
        match param with
        | None -> None
        | Some ((name, r) as p) ->
          let same =
            Simple.pattern_match' arg
              ~var:(fun v ~coercion:_ -> Variable.Map.find_opt v env.vars = Some (name, r))
              ~symbol:(fun _ ~coercion:_ -> false) ~const:(fun _ -> false)
          in
          if same then None else Some (arg, p))
      (List.combine args params)
  in
  List.iter (fun (arg, (_, r)) -> push_simple st env arg r) pairs;
  List.iter (fun (_, (name, _)) -> emit st (Set name)) (List.rev pairs)

let import_ocaml_exception () =
  if not (Hashtbl.mem imports "ocaml_exception")
  then (
    Hashtbl.add imports "ocaml_exception" ();
    Printf.bprintf buf_imports
      "  (import \"env\" \"ocaml_exception\" (tag $ocaml_exception (param (ref eq))))\n")

let raising_import ?(post = "") fname param_types results =
  let w = fname ^ ".exn" ^ String.map (fun c -> if c = ' ' then '.' else c) post in
  if not (Hashtbl.mem imports w)
  then (
    Hashtbl.add imports w ();
    import_ocaml_exception ();
    if not (Hashtbl.mem imports "javascript_exception")
    then (
      Hashtbl.add imports "javascript_exception" ();
      Printf.bprintf buf_imports
        "  (import \"env\" \"javascript_exception\" (tag $javascript_exception (param externref)))\n\
        \  (import \"env\" \"caml_wrap_exception\" (func $caml_wrap_exception.js (param externref) (result (ref eq))))\n");
    let st = state () in
    ins st "  (func %s%s%s (result eqref) (local $e eqref)" w
      (String.concat "" (List.map (fun t -> " (param " ^ t ^ ")") param_types))
      (String.concat "" (List.map (fun r -> " (result " ^ wasm_type r ^ ")") results));
    ins st "block $o (result (ref eq))";
    ins st "block $j (result externref)";
    ins st "try_table (catch $ocaml_exception $o) (catch $javascript_exception $j)";
    List.iteri (fun i _ -> ins st "local.get %d" i) param_types;
    ins st "call %s%s" fname post;
    ins st "ref.null eq";
    ins st "return";
    ins st "end";
    ins st "unreachable";
    ins st "end";
    ins st "call $caml_wrap_exception.js";
    ins st "end";
    ins st "local.set $e";
    List.iter (push_dummy st) results;
    ins st "local.get $e)";
    List.iter (fun i -> Printf.bprintf buf_funcs "%s\n" (W.wat i)) (List.rev st.body));
  w

let push_args st env args reprs =
  List.iter2
    (fun x r -> Option.iter (fun r -> push_simple st env x r) r)
    args reprs

let apply_cont st env ac =
  let k = Apply_cont.continuation ac in
  let args = Apply_cont.args ac in
  match Continuation.Map.find_opt k env.conts with
  | Some (Label { label; params }) ->
    if List.length args <> List.length params
    then Misc.fatal_errorf "Wasoxcaml: arity mismatch on %a" Continuation.print k;
    set_params st env args params;
    emit st (Br label)
  | Some (Dispatch { label; params; which; index }) ->
    if List.length args <> List.length params
    then Misc.fatal_errorf "Wasoxcaml: arity mismatch on %a" Continuation.print k;
    set_params st env args params;
    ins st "i32.const %d" index;
    ins st "local.set %s" which;
    ins st "br %s" label
  | Some Return_cont ->
    push_args st env args env.result_opts;
    emit st Null;
    op st "return"
  | Some Exn_cont -> (
    direct := false;
    match args with
    | [ bucket ] ->
      List.iter (push_dummy st) env.results;
      push_simple st env bucket Ref;
      ins st "return"
    | _ -> Misc.fatal_errorf "Wasoxcaml: extra arguments to %a" Continuation.print k)
  | None -> Misc.fatal_errorf "Wasoxcaml: unknown continuation %a" Continuation.print k

let bind_params st env params =
  List.fold_left
    (fun (acc, env) bp ->
      match repr_of_kind_ws (Bound_parameter.kind bp) with
      | None -> None :: acc, env
      | Some r ->
        let name, env = bind_var st env (Bound_parameter.var bp) r in
        Some (name, r) :: acc, env)
    ([], env)
    (Bound_parameters.to_list params)
  |> fun (acc, env) -> List.rev acc, env

let additive_return env params handler =
  match Bound_parameters.vars params, Expr.descr handler with
  | [arg], Let l ->
    Let.pattern_match l ~f:(fun bp ~body ->
        match Let.defining_expr l, Expr.descr body with
        | Prim (Binary (Int_arith (Tagged_immediate, Add), x, y), _), Apply_cont ac
          when Continuation.Map.find_opt (Apply_cont.continuation ac) env.conts = Some Return_cont ->
          let sum = Bound_var.var (Bound_pattern.must_be_singleton bp) in
          let is_arg s = Simple.equal s (Simple.var arg) in
          (match Apply_cont.args ac with
           | [result] when Simple.equal result (Simple.var sum) && is_arg x <> is_arg y ->
             Some (if is_arg x then y else x)
           | _ -> None)
        | _ -> None)
  | _ -> None

let accumulate_returns st =
  let rec rewrite = function
    | W.Null :: Op "return" :: rest ->
      emit st (Get "$sum");
      ignore (int_binop st Tagged_immediate Add);
      emit st Null;
      op st "return";
      rewrite rest
    | i :: rest -> emit st i; rewrite rest
    | [] -> ()
  in
  let body = List.rev st.body in
  st.locals <- ("$sum", Int) :: st.locals;
  st.body <- [Loop "$recur"];
  rewrite body;
  emit st End;
  op st "unreachable"

let release_unused_continuation (f : W.func) =
  let open W in
  match f.params with
  | [_; k, Eqref; _; _] ->
    let body = (lower_results f).body in
    let rec escapes = function
      | Get x :: Tail "$wasox_reperform" :: rest when x = k -> escapes rest
      | Get x :: Set y :: rest when x = k && not (List.mem (Get y) body) -> escapes rest
      | Get x :: Op "drop" :: rest when x = k -> escapes rest
      | (Get x | Set x | Tee x) :: _ when x = k -> true
      | _ :: rest -> escapes rest
      | [] -> false
    in
    if escapes body then f else
    let release = function
      | Tail "$wasox_reperform" as i -> [i]
      | (Op "return" | Tail _ | Tail_ref _) as i ->
        once "$wasox_discard" (fun () ->
            Buffer.add_string buf_imports
              "  (import \"env\" \"wasox_discard\" (func $wasox_discard (param eqref)))\n");
        [Get k; Call "$wasox_discard"; i]
      | i -> [i]
    in
    {f with body = List.concat_map release body}
  | _ -> f

let rec expr st env e =
  (match Expr.descr e with
   | Apply_cont ac
     when (match Continuation.Map.find_opt (Apply_cont.continuation ac) env.conts with
           | Some (Return_cont | Exn_cont) -> true
           | _ -> false) -> ()
   | _ -> List.iter (fun n -> emit st Null; emit st (Set n)) st.clear);
  st.clear <- [];
  match Expr.descr e with
  | Let l -> let_expr st env l
  | Let_cont lc -> let_cont st env lc
  | Apply a -> apply st env a
  | Apply_cont ac -> goto st env ac
  | Switch s -> switch st env s
  | Invalid _ -> ins st "unreachable"

and let_expr st env l =
  Let.pattern_match' l ~f:(fun bound ~num_occurrences_of_bound_vars ~body ->
      let used n v =
        match Variable.Map.find_opt v num_occurrences_of_bound_vars with
        | Some { Num_occurrences.By_name_mode.normal; phantom = Zero } -> normal = n
        | _ -> false
      in
      let unused = used Num_occurrences.Zero in
      match Bound_pattern.name_mode bound with
      | Phantom | In_types -> expr st env body
      | Normal ->
        let env =
          match bound, Let.defining_expr l with
          | Singleton v, Simple s
            when Simple.pattern_match' s
                   ~var:(fun x ~coercion:_ -> Variable.Map.mem x env.vars)
                   ~symbol:(fun _ ~coercion:_ -> false) ~const:(fun _ -> false) ->
            let x = Simple.pattern_match' s ~var:(fun x ~coercion:_ -> x)
                ~symbol:(fun _ ~coercion:_ -> assert false) ~const:(fun _ -> assert false) in
            { env with vars = Variable.Map.add (Bound_var.var v) (Variable.Map.find x env.vars) env.vars }
          | Singleton v, Simple s ->
            let r = push_simple_raw st env s in
            let name, env = bind_var st env (Bound_var.var v) r in
            emit st (Set name);
            env
          | Singleton v, Prim (p, _) -> (
            st.keep_ref <- used One (Bound_var.var v);
            let r = primitive st env p in
            st.keep_ref <- false;
            match r with
            | None -> env
            | Some _ when unused (Bound_var.var v) ->
              (match st.body with
               | W.Op "ref.i31" :: I32_const _ :: rest -> st.body <- rest
               | _ -> op st "drop");
              env
            | Some r ->
              let name, env = bind_var st env (Bound_var.var v) r in
              emit st (Set name);
              if used One (Bound_var.var v) then (
                st.once <- Bound_var.var v :: st.once;
                if r = Ref then st.dying <- (Bound_var.var v, env.loop) :: st.dying);
              env)
          | Singleton _, Rec_info _ -> env
          | Set_of_closures vars, Set_of_closures (soc, _) ->
            let env, names =
              List.fold_left_map
                (fun env v ->
                  let name, env = bind_var st env (Bound_var.var v) Ref in
                  env, name)
                env vars
            in
            alloc_closures st env soc
              (List.map
                 (fun n -> (fun () -> ins st "local.set %s" n), fun () -> ins st "local.get %s" n)
                 names);
            env
          | Static bound_static, Static_consts consts ->
            static_consts st env bound_static consts
          | _ -> Misc.fatal_errorf "Wasoxcaml: bad let %a" Let.print l
        in
        expr st env body)

and static_consts st env bound_static consts =
  pending_symbols := Bound_static.symbols_being_defined bound_static;
  Static_const_group.match_against_bound_static consts bound_static ~init:()
    ~code:(fun () code_id code -> emit_code code_id code)
    ~deleted_code:(fun () _ -> ())
    ~set_of_closures:(fun () ~closure_symbols soc ->
      alloc_closures ~static:true st env soc
        (List.map
           (fun (_, sym) ->
             let g = symbol_global sym in
             ( (fun () ->
                  emit st (Global_set g);
                 pending_symbols := Symbol.Set.remove sym !pending_symbols),
                fun () -> emit st (Global_get g) ))
           (Function_slot.Lmap.bindings closure_symbols)))
    ~block_like:(fun () sym const -> static_block st env sym const);
  List.iter
    (fun (sym, i, field) ->
      ins st "global.get %s" (symbol_global sym);
      ins st "ref.cast (ref $block)";
      ins st "i32.const %d" i;
      ins st "global.get %s" (symbol_global field);
      ins st "ref.as_non_null";
      ins st "array.set $block")
    (List.rev !forward_fields);
  forward_fields := [];
  pending_symbols := Symbol.Set.empty;
  env

and alloc_closures ?(static = false) st env soc targets =
  let funs =
    Function_slot.Lmap.bindings
      (Function_declarations.funs_in_order (Set_of_closures.function_decls soc))
  in
  let value_slots =
    Value_slot.Map.fold
      (fun v x m -> Misc.Stdlib.String.Map.add (vkey v) x m)
      (Set_of_closures.value_slots soc) Misc.Stdlib.String.Map.empty
  in
  let closures = List.combine funs targets in
  List.iter
    (fun ((fs, (decl : Function_declarations.code_id_in_function_declaration)), (store, _)) ->
      let l = closure_layout fs in
      if static then emit st (Block_result ("$static", Eqref));
      (match decl, l.arity with
      | Deleted _, (None | Some 1) | Code_id _, None -> ins st "ref.func $closure_deleted"
      | Deleted _, Some _ -> unsupported "deleted code in a closure of arity above 1"
      | Code_id { code_id; _ }, Some 1 -> emit st (Ref_func (uniform_entry code_id))
      | Code_id { code_id; _ }, Some n ->
        emit st (Ref_func (curry_function n));
        emit st (Ref_func (uniform_entry code_id)));
      List.iter
        (fun (v, (_, r)) ->
          match Misc.Stdlib.String.Map.find_opt v value_slots with
          | Some x when Option.fold ~none:false ~some:(fun (s, _) -> Symbol.Set.mem s !pending_symbols)
                          (Simple.must_be_symbol x) ->
            unsupported "a closure that captures a symbol defined later in its static group"
          | Some x -> push_simple st env x r
          | None -> push_dummy st r)
        l.vfields;
      List.iter (fun _ -> ins st "ref.null eq") l.ffields;
      emit st (New l.cty);
      if static then emit st End;
      store ())
    closures;
  List.iter
    (fun ((fs, _), (_, load)) ->
      let l = closure_layout fs in
      List.iter
        (fun (g, i) ->
          match List.find_opt (fun ((h, _), _) -> String.equal g (fkey h)) closures with
          | Some (_, (_, load_g)) ->
            load ();
            ins st "ref.cast (ref %s)" l.cty;
            load_g ();
            ins st "struct.set %s %d" l.cty i
          | None -> ())
        l.ffields)
    closures

and static_block st env sym (const : Static_const.t) =
  let begin_static () = emit st (Block_result ("$static", Eqref)) in
  let set () =
    emit st End;
    emit st (Global_set (symbol_global sym));
    pending_symbols := Symbol.Set.remove sym !pending_symbols
  in
  let push_field i f =
    match Simple.must_be_symbol (Simple.With_debuginfo.simple f) with
    | Some (s, _) when Symbol.Set.mem s !pending_symbols ->
      forward_fields := (sym, i + 1, s) :: !forward_fields;
      ins st "(ref.i31 (i32.const 0))"
    | _ ->
      push_simple st env (Simple.With_debuginfo.simple f) Ref;
      non_null st Ref
  in
  let or_var : 'a. 'a Or_variable.t -> repr -> ('a -> unit) -> unit =
   fun x r push ->
    match x with
    | Const c -> push c
    | Var (v, _) -> push_simple st env (Simple.var v) r
  in
  let projection i =
    Printf.sprintf "%s.field%d" (symbol_global sym) (i + 1)
  in
  let project =
    match st.library_init, const with
    | Some name, Block (_, _, _, fields) when Symbol.equal sym name ->
      let ready f =
        match Simple.must_be_symbol (Simple.With_debuginfo.simple f) with
        | Some (s, _) -> not (Symbol.Set.mem s !pending_symbols)
        | None -> true
      in
      List.for_all ready fields
    | _ -> false
  in
  (match const with
   | Block (_, _, _, fields) when project ->
     List.iteri (fun i field ->
         let g = projection i in
         Printf.bprintf buf_globals "  (global %s (mut eqref) (ref.null eq))\n" g;
         begin_static ();
         push_field i field;
         emit st End;
         emit st (Global_set g)) fields
   | _ -> ());
  begin_static ();
  match const with
  | Block (tag, _, _, fields) ->
    emit st (I32_const (Tag.to_int (Tag.Scannable.to_tag tag)));
    emit st (Op "ref.i31");
    List.iteri (fun i f ->
        if project then (emit st (Global_get (projection i)); non_null st Ref)
        else push_field i f) fields;
    emit st (Array_fixed ("$block", List.length fields + 1));
    set ()
  | Boxed_float x ->
    or_var x F64 (fun f ->
        ins st "i64.const %Ld" (Numeric_types.Float_by_bit_pattern.to_bits f);
        ins st "f64.reinterpret_i64");
    ins st "struct.new $float";
    set ()
  | Boxed_int64 x ->
    or_var x I64 (fun i -> ins st "i64.const %Ld" i);
    box st (box_type Naked_int64);
    set ()
  | Boxed_nativeint x ->
    or_var x I64 (fun i -> ins st "i64.const %Ld" (Targetint_32_64.to_int64 i));
    box st (box_type Naked_nativeint);
    set ()
  | Boxed_int32 x ->
    or_var x I32 (fun i -> ins st "i32.const %ld" i);
    box st (box_type Naked_int32);
    set ()
  | Immutable_string s ->
    let length = String.length s in
    let chunk offset n =
      for i = offset to offset + n - 1 do
        ins st "i32.const %d" (Char.code s.[i])
      done;
      ins st "array.new_fixed $bytes %d" n
    in
    if length <= 10000 then chunk 0 length
    else (
      let dst = fresh_local st "literal" Ref in
      ins st "i32.const %d array.new_default $bytes local.set %s" length dst;
      for i = 0 to (length - 1) / 10000 do
        let offset = i * 10000 in
        let n = min 10000 (length - offset) in
        ins st "local.get %s ref.cast (ref $bytes) i32.const %d" dst offset;
        chunk offset n;
        ins st "i32.const 0 i32.const %d array.copy $bytes $bytes" n
      done;
      emit st (Get dst));
    set ()
  | Immutable_float_block fs | Immutable_float_array fs ->
    List.iter
      (fun x ->
        or_var x F64 (fun f ->
            ins st "i64.const %Ld" (Numeric_types.Float_by_bit_pattern.to_bits f);
            ins st "f64.reinterpret_i64"))
      fs;
    ins st "array.new_fixed $float_array %d" (List.length fs);
    set ()
  | Immutable_value_array fields ->
    ins st "(ref.i31 (i32.const 0))";
    List.iteri push_field fields;
    ins st "array.new_fixed $block %d" (List.length fields + 1);
    set ()
  | Empty_array k ->
    let typed (ak : P.Array_kind.t) =
      let ty, elt, _ = array_type ak in
      push_padded_array st ty elt 0 ignore
    in
    (match k with
    | Values_or_immediates_or_naked_floats | Unboxed_products ->
      ins st "(ref.i31 (i32.const 0))";
      ins st "array.new_fixed $block 1"
    | Naked_float32s -> typed Naked_float32s
    | Naked_ints -> typed Naked_ints
    | Naked_int8s -> typed Naked_int8s
    | Naked_int16s -> typed Naked_int16s
    | Naked_int32s -> typed Naked_int32s
    | Naked_int64s -> typed Naked_int64s
    | Naked_nativeints -> typed Naked_nativeints
    | Naked_vec128s -> typed Naked_vec128s
    | Naked_vec256s -> typed Naked_vec256s
    | Naked_vec512s -> typed Naked_vec512s
    | Naked_masks -> typed Naked_masks);
    set ()
  | _ -> unsupported "static constant %a" Static_const.print const

and register_code code_id code =
  Function_params_and_body.pattern_match (Code0.params_and_body code)
    ~f:(fun
        ~return_continuation:_
        ~exn_continuation:_
        params
        ~body:_
        ~my_closure:_
        ~is_my_closure_used:_
        ~my_alloc_mode:_
        ~my_depth:_
        ~free_names_of_body:_
      ->
      let params =
        List.filter_map
          (fun bp -> sig_repr (Bound_parameter.kind bp))
          (Bound_parameters.to_list params)
      in
      let results =
        sig_reprs (Code_metadata.result_arity (Code0.code_metadata code))
      in
      code_sigs :=
        Code_id.Map.add code_id
          { fname = code_name code_id; params; results }
          !code_sigs)

and emit_code code_id code =
  let sg = Code_id.Map.find code_id !code_sigs in
  let result_opts = sig_repr_opts (Code_metadata.result_arity (Code0.code_metadata code)) in
  let unboxed = List.filter_map Fun.id result_opts in
  let boxed = sg.results = [Ref] && unboxed <> [Ref] && List.length unboxed = 1 in
  Function_params_and_body.pattern_match (Code0.params_and_body code)
    ~f:(fun
        ~return_continuation
        ~exn_continuation
        params
        ~body
        ~my_closure
        ~is_my_closure_used:_
        ~my_alloc_mode:_
        ~my_depth:_
        ~free_names_of_body:_
      ->
      let env =
        { vars = Variable.Map.empty;
          conts =
            Continuation.Map.empty
            |> Continuation.Map.add return_continuation Return_cont
            |> Continuation.Map.add
                 exn_continuation
                 Exn_cont;
          my_closure = Some my_closure;
          loop = 0;
          results = sg.results;
          result_opts = List.map (function Some _ when boxed -> Some Ref | r -> r) result_opts
        }
      in
      let param_names = ref [] and lazy_boxes = ref [] in
      let env =
        List.fold_left
          (fun env bp ->
            match sig_repr (Bound_parameter.kind bp) with
            | None -> env
            | Some r ->
              incr fresh_counter;
              let name = Printf.sprintf "$p%d" !fresh_counter in
              param_names := (name, r) :: !param_names;
              if r <> Option.get (repr_of_kind_ws (Bound_parameter.kind bp)) then lazy_boxes := name :: !lazy_boxes;
              { env with
                vars = Variable.Map.add (Bound_parameter.var bp) (name, r) env.vars
              })
          env
          (Bound_parameters.to_list params)
      in
      let params = bindings !param_names @ ["$closure", W.Eqref] in
      let self =
        if sg.results = [Int] && not (Code_id.Set.mem code_id !tail_callers)
        then Some (sg.fname, List.rev_map fst params)
        else None
      in
      let st = state ?self () in
      st.boxes <- List.map (fun n -> n, fresh_local st "box" Ref) !lazy_boxes;
      expr st env body;
      if st.accumulating then accumulate_returns st;
      let export =
        if Code_id.Set.mem code_id !exported_code
        then Some (Linkage_name.to_string (Code_id.linkage_name code_id))
        else None
      in
      let export =
        match export with
        | Some name when boxed ->
          let r = List.hd unboxed in
          let w = state () in
          List.iter (fun (n, _) -> emit w (Get n)) params;
          List.iter (emit w) W.[Call sg.fname; Set "$e"; Get "$e"; Op "ref.is_null"; Op "i32.eqz"; If None];
          push_dummy w r;
          List.iter (emit w) W.[Get "$e"; Op "return"; End];
          of_uniform w r;
          emit w Null;
          define (W.func ~export:name (code_name code_id) params [value r; Eqref]
            ~locals:(("$e", W.Eqref) :: bindings w.locals) (List.rev w.body));
          None
        | _ -> export
      in
      let f = W.func ?export sg.fname params
          (List.map value sg.results @ [Eqref]) ~locals:(bindings st.locals)
          (List.rev st.body) in
      define (if Code_id.Set.mem code_id !effect_handlers then release_unused_continuation f else f))

and let_cont st env (lc : Flambda.Let_cont_expr.t) =
  match lc with
  | Non_recursive { handler; num_free_occurrences; is_applied_with_traps } ->
    Non_recursive_let_cont_handler.pattern_match handler ~f:(fun k ~body ->
        let h = Non_recursive_let_cont_handler.handler handler in
        Continuation_handler.pattern_match' h ~f:(fun params ~num_occurrences_of_params ~handler:hbody ->
            if Option.is_some st.self then
              Option.iter (fun x -> st.addends <- Continuation.Map.add k x st.addends)
                (additive_return env params hbody);
            (match Expr.descr body, Bound_parameters.vars params with
            | Apply a, [ d ] when c_call_name a = Some "caml_alloc_dummy_mixed" ->
              Option.iter
                (fun s -> dummy_conts := Continuation.Map.add k s !dummy_conts)
                (dummy_shape d hbody)
            | _ -> ());
            let ps, henv = bind_params st env params in
            Variable.Map.iter
              (fun v (o : Num_occurrences.By_name_mode.t) ->
                match Variable.Map.find_opt v henv.vars, o with
                | Some (_, Ref), { normal = One; _ } -> st.dying <- (v, env.loop) :: st.dying
                | _ -> ())
              num_occurrences_of_params;
            let label = fresh_label "k" in
            let inline =
              num_free_occurrences = Known One && not is_applied_with_traps
              && not (Continuation_handler.is_exn_handler h)
            in
            let env' =
              { env with
                conts =
                  Continuation.Map.add k
                    (Label { label; params = ps; exclusive = true;
                             inline = (if inline then Some (henv, hbody) else None) })
                    env.conts
              }
            in
            if inline then expr st env' body
            else (
              emit st (Block label);
              expr st env' body;
              emit st End;
              expr st henv hbody)))
  | Recursive handlers ->
    Recursive_let_cont_handlers.pattern_match handlers
      ~f:(fun ~invariant_params ~body conts ->
        match Continuation.Lmap.bindings (Continuation_handlers.to_map conts) with
        | [ (k, h) ] ->
          Continuation_handler.pattern_match h ~f:(fun params ~handler:hbody ->
              let all = Bound_parameters.append invariant_params params in
              let ps, henv = bind_params st env all in
              let entry = fresh_label "entry" in
              let loop = fresh_label "loop" in
              let env_body =
                { env with
                  conts = Continuation.Map.add k (Label { label = entry; params = ps; exclusive = true; inline = None }) env.conts
                }
              in
              let henv =
                { henv with
                  loop = (incr fresh_counter; !fresh_counter);
                  conts = Continuation.Map.add k (Label { label = loop; params = ps; exclusive = false; inline = None }) henv.conts
                }
              in
              emit st (Block entry);
              expr st env_body body;
              emit st End;
              emit st (Loop loop);
              expr st henv hbody;
              emit st End;
              op st "unreachable")
        | handlers ->
          let inv_ps, inv_env = bind_params st env invariant_params in
          let which = fresh_local st "which" I32 in
          let start = fresh_label "start" in
          let loop = fresh_label "loop" in
          let opened =
            List.mapi
              (fun index (k, h) ->
                Continuation_handler.pattern_match h ~f:(fun params ~handler ->
                    let ps, henv = bind_params st inv_env params in
                    k, index, inv_ps @ ps, henv, handler))
              handlers
          in
          let loop_id = incr fresh_counter; !fresh_counter in
          let with_conts label env =
            { env with
              loop = (if label = loop then loop_id else env.loop);
              conts =
                List.fold_left
                  (fun conts (k, index, params, _, _) ->
                    Continuation.Map.add k (Dispatch { label; params; which; index }) conts)
                  env.conts opened
            }
          in
          ins st "block %s" start;
          expr st (with_conts start env) body;
          ins st "end";
          ins st "loop %s" loop;
          let labels = List.map (fun _ -> fresh_label "h") opened in
          List.iter (fun l -> ins st "block %s" l) (List.rev labels);
          ins st "local.get %s" which;
          ins st "br_table %s %s" (String.concat " " labels) (List.nth labels (List.length labels - 1));
          List.iter
            (fun (_, _, _, henv, hbody) ->
              ins st "end";
              expr st (with_conts loop henv) hbody)
            opened;
          ins st "end";
          ins st "unreachable")

and apply st env a =
  let args = Apply_expr.args a in
  let callee = Apply_expr.callee a in
  let call_instr, result_reprs, ocaml, uniform_result =
    match Apply_expr.call_kind a with
    | Function { function_call = Direct code_id } ->
      let sg = code_sig code_id in
      let present =
        List.combine args (repr_opts_of_arity (Apply_expr.args_arity a))
        |> List.filter_map (fun (x, r) -> Option.map (fun _ -> x) r)
      in
      if List.length present <> List.length sg.params
      then Misc.fatal_errorf "Wasoxcaml: arity mismatch calling %a" Code_id.print code_id;
      List.iter2 (fun x r -> push_simple st env x r) present sg.params;
      (match callee with
      | Some c -> push_simple st env c Ref
      | None -> emit st Null);
      W.Call sg.fname, sg.results, true, None
    | Function { function_call = (Indirect_unknown_arity | Indirect_known_arity _) as fc } ->
      let callee =
        match callee with
        | Some c -> c
        | None -> Misc.fatal_error "Wasoxcaml: indirect call without callee"
      in
      let arg_opts = repr_opts_of_arity (Apply_expr.args_arity a) in
      let m = List.length (List.filter Option.is_some arg_opts) in
      let r =
        match reprs_of_arity (Apply_expr.return_arity a) with
        | [ r ] -> r
        | l -> unsupported "indirect calls with %d results" (List.length l)
      in
      List.iter2
        (fun x ro ->
          Option.iter
            (fun r ->
              push_simple st env x r;
              to_uniform st r)
            ro)
        args arg_opts;
      push_simple st env callee Ref;
      let instr =
        match fc, m with
        | _, 0 -> unsupported "indirect calls without arguments"
        | _, 1 ->
          push_simple st env callee Ref;
          ins st "ref.cast (ref $closure)";
          ins st "struct.get $closure 0";
          "call_ref $apply1"
        | Indirect_known_arity _, m ->
          let cl = closure_type m in
          push_simple st env callee Ref;
          ins st "ref.cast (ref %s)" cl;
          ins st "struct.get %s 1" cl;
          Printf.sprintf "call_ref $fun_%d" m
        | _, m -> "call " ^ apply_function m
      in
      W.Wat instr, [ Ref ], true, Some r
    | C_call { needs_caml_c_call; _ } ->
      let name =
        match callee with
        | Some c -> (
          match Simple.must_be_symbol c with
          | Some (s, _) -> Linkage_name.to_string (Symbol.linkage_name s)
          | None -> Misc.fatal_error "Wasoxcaml: C call to a non-symbol")
        | None -> Misc.fatal_error "Wasoxcaml: C call without callee"
      in
      let params = reprs_of_arity (Apply_expr.args_arity a) in
      let results = reprs_of_arity (Apply_expr.return_arity a) in
      let operation = Wasox_runtime.operation name in
      let i32_result = operation = Compare in
      let dummy =
        match name, Apply_expr.continuation a with
        | "caml_alloc_dummy_mixed", Return k -> Continuation.Map.find_opt k !dummy_conts
        | _ -> None
      in
      (match dummy with
      | Some (tag, shape) ->
        let ty = mixed_type shape in
        let zero = function
          | "eqref" -> "(ref.null eq)"
          | "v128" -> "(v128.const i64x2 0 0)"
          | t -> Printf.sprintf "(%s.const 0)" t
        in
        ( W.Wat (Printf.sprintf "(struct.new %s (i32.const %d)%s)" ty tag
            (String.concat "" (List.map (fun t -> " " ^ zero t) (Hashtbl.find mixed_types ty)))),
          results, false, None )
      | None ->
      List.iter2
        (fun x r ->
          Option.iter (fun r -> push_simple st env x r; non_null st r) r)
        args (repr_opts_of_arity (Apply_expr.args_arity a));
      let fname = "$" ^ sanitize name in
      let import_type r = if r = Ref then "(ref eq)" else wasm_type r in
      if not (operation = Inline || Hashtbl.mem imports name)
      then (
        Hashtbl.add imports name ();
        Printf.bprintf buf_imports "  (import \"env\" \"%s\" (func %s%s%s))\n" name
          fname
          (String.concat ""
             (List.map (fun r -> " (param " ^ import_type r ^ ")") params))
          (String.concat ""
             (List.map
                (fun r -> " (result " ^ (if i32_result then "i32" else import_type r) ^ ")")
                results)));
      let post =
        match i32_result, results with
        | true, [ Ref ] -> " ref.i31"
        | true, [ Int ] -> " i64.extend_i32_s"
        | _ -> ""
      in
      let may_raise =
        match operation with
        | Inline -> false
        | Compare | Raising | Copy -> true
        | Arity | External -> needs_caml_c_call
      in
      (match name, params, results with
       | "wasox_arg", [Ref], [(Int | I64)]
       | "wasox_print_int", [(Int | I64)], [Ref]
       | "wasox_print_float", [F64], [Ref] when not may_raise ->
         let ty r = if r = Ref then W.Ref "eq" else value r in
         if not (List.mem_assoc name !unit_imports)
         then unit_imports := (name, W.Function (List.map ty params, List.map ty results)) :: !unit_imports
       | _ -> direct := false);
      if may_raise
      then W.Call (raising_import ~post fname (List.map import_type params) results), results, true, None
      else (if post = "" then W.Call fname else W.Wat ("call " ^ fname ^ post)), results, false, None)
    | Method { kind; obj } ->
      let meth = Option.get callee in
      let args = match kind, args with
        | Cached, _ :: _ :: rest -> rest
        | Cached, _ -> Misc.fatal_error "Wasoxcaml: missing method cache"
        | (Self | Public), args -> args
      in
      let method_ = fresh_local st "method" Ref in
      push_simple st env obj Ref;
      ins st "ref.cast (ref $block) i32.const 1 array.get $block ref.cast (ref $block)";
      push_simple st env meth Int;
      (match kind with
       | Self -> ins st "i32.wrap_i64 i32.const 1 i32.add array.get $block"
       | Public | Cached -> ins st "call $public_method");
      emit st (Set method_);
      List.iter (fun x -> push_simple st env x Ref) (obj :: args);
      emit st (Get method_);
      let call =
        if args = [] then (
          emit st (Get method_);
          ins st "ref.cast (ref $closure) struct.get $closure 0";
          "call_ref $apply1")
        else "call " ^ apply_function (1 + List.length args)
      in
      W.Wat call, [Ref], true, Some Ref
    | Effect action ->
      direct := false;
      let name, operands = match action with
        | Perform { eff } -> "perform", [eff]
        | Reperform { eff; cont; _ } -> "reperform", [eff; cont]
        | With_stack { valuec; exnc; effc; f; arg } ->
          "with_stack", [valuec; exnc; effc; f; arg]
        | With_stack_preemptible { valuec; exnc; effc; handle_tick; f; arg } ->
          "with_stack_preemptible", [valuec; exnc; effc; handle_tick; f; arg]
        | Continue { cont; value } -> "continue", [cont; value]
        | Discontinue { cont; exn } | Discontinue_with_backtrace { cont; exn; _ } ->
          "discontinue", [cont; exn]
      in
      let name = "wasox_" ^ name in
      if not (Hashtbl.mem imports name) then (
        Hashtbl.add imports name ();
        Printf.bprintf buf_imports "  (import \"env\" \"%s\" (func $%s%s (result eqref eqref)))\n"
          name name (repeat (List.length operands) " (param eqref)"));
      List.iter (fun v -> push_simple st env v Ref) operands;
      W.Call ("$" ^ name), [Ref], true, None
  in
  let exn_k = Apply_expr.exn_continuation a in
  let is_target k target =
    match Continuation.Map.find_opt k env.conts, target with
    | Some Return_cont, `Return | Some Exn_cont, `Exn -> true
    | _ -> false
  in
  let recurrence k =
    match st.self, call_instr, Continuation.Map.find_opt k st.addends with
    | Some (self, params), W.Call f, Some addend
      when self = f && is_target (Exn_continuation.exn_handler exn_k) `Exn &&
           Exn_continuation.extra_args exn_k = [] ->
      st.accumulating <- true;
      emit st (Get "$sum");
      push_simple st env addend Int;
      op st "i64.add";
      emit st (Set "$sum");
      List.iter (fun n -> emit st (Set n)) params;
      List.iter (fun (_, b) -> emit st Null; emit st (Set b)) st.boxes;
      emit st (Br "$recur");
      true
    | _ -> false
  in
  match Apply_expr.continuation a with
  | Return k when recurrence k -> ()
  | Return k
    when ocaml && is_target k `Return
         && (match uniform_result with None | Some (Ref | Int) -> true | Some _ -> false)
         && result_reprs = env.results
         && is_target (Exn_continuation.exn_handler exn_k) `Exn
         && Exn_continuation.extra_args exn_k = [] ->
    (match call_instr with
     | Call f -> emit st (Tail f)
     | _ -> ins st "return_%s" (W.wat call_instr))
  | cont ->
    emit st call_instr;
    let exn = if ocaml then Some (fresh_local st "e" Ref) else None in
    let exclusive =
      match cont, uniform_result with
      | _, Some r when r <> Ref -> None
      | Return k, _ -> (
        match Continuation.Map.find_opt k env.conts with
        | Some (Label { exclusive = true; params; _ }) ->
          let ps = List.filter_map Fun.id params in
          if List.map snd ps = result_reprs then Some ps else None
        | _ -> None)
      | _ -> None
    in
    let temps =
      match exclusive with
      | Some ps -> ps
      | None -> List.map (fun r -> fresh_local st "r" r, r) result_reprs
    in
    let values = List.rev_map fst temps in
    (match exn with
     | None -> List.iter (fun n -> emit st (Set n)) values
     | Some exn ->
       let check = state () in
       exn_branch check env exn_k exn;
       st.locals <- check.locals @ st.locals;
       emit st (Results { exn; values; check = List.rev check.body }));
    let temps =
      match uniform_result, temps with
      | Some r, [ (n, Ref) ] when r <> Ref ->
        let t = fresh_local st "r" r in
        ins st "local.get %s" n;
        of_uniform st r;
        ins st "local.set %s" t;
        [ (t, r) ]
      | _ -> temps
    in
    let push_temp (n, r) to_ =
      emit st (Get n);
      coerce st ~from:r ~to_
    in
    match cont with
    | Never_returns -> ins st "unreachable"
    | Return k -> (
      match Continuation.Map.find_opt k env.conts with
      | Some Return_cont ->
        List.iter2 push_temp temps env.results;
        emit st Null;
        op st "return"
      | Some (Label { label; params; inline; _ }) -> (
        if exclusive = None then (
          let params = List.filter_map Fun.id params in
          List.iter2 (fun t (_, r) -> push_temp t r) temps params;
          List.iter (fun (n, _) -> emit st (Set n)) (List.rev params));
        match inline with
        | Some (henv, handler) -> expr st henv handler
        | None -> emit st (Br label))
      | Some (Dispatch { label; params; which; index }) ->
        let params = List.filter_map Fun.id params in
        List.iter2 (fun t (_, r) -> push_temp t r) temps params;
        List.iter (fun (n, _) -> ins st "local.set %s" n) (List.rev params);
        ins st "i32.const %d" index;
        ins st "local.set %s" which;
        ins st "br %s" label
      | Some Exn_cont | None -> Misc.fatal_error "Wasoxcaml: bad call continuation")

and exn_branch st env exn_k e =
  let handler = Exn_continuation.exn_handler exn_k in
  let extra = List.map fst (Exn_continuation.extra_args exn_k) in
  emit st (Get e);
  op st "ref.is_null";
  op st "i32.eqz";
  emit st (If None);
  (match Continuation.Map.find_opt handler env.conts with
  | Some (Label { label; params = Some (p, Ref) :: rest })
    when List.length extra = List.length rest ->
    set_params st env extra rest;
    ins st "local.get %s" e;
    ins st "local.set %s" p;
    ins st "br %s" label
  | Some Exn_cont when extra = [] ->
    List.iter (push_dummy st) env.results;
    emit st (Get e);
    op st "return"
  | _ -> Misc.fatal_errorf "Wasoxcaml: bad exception continuation %a" Continuation.print handler);
  emit st End

and goto st env ac =
  match Continuation.Map.find_opt (Apply_cont.continuation ac) env.conts with
  | Some (Label { params; inline = Some (henv, handler); _ }) ->
    set_params st env (Apply_cont.args ac) params;
    expr st henv handler
  | _ -> apply_cont st env ac

and switch st env s =
  let scrutinee = Switch_expr.scrutinee s in
  let arms = Target_ocaml_int.Map.bindings (Switch_expr.arms s) in
  let arms = List.map (fun (i, a) -> Target_ocaml_int.to_int i, Switch_arm.action a) arms in
  match arms with
  | [ (_, a) ] -> goto st env a
  | [ (0, a0); (1, a1) ] ->
    let local =
      Simple.pattern_match' scrutinee
        ~var:(fun v ~coercion:_ ->
          if List.exists (Variable.equal v) st.once
          then Option.map fst (Variable.Map.find_opt v env.vars) else None)
        ~symbol:(fun _ ~coercion:_ -> None) ~const:(fun _ -> None)
    in
    (match st.body, local with
     | W.Set x :: Op "i64.extend_i32_u" :: rest, Some y when x = y ->
       st.body <- rest
     | _ ->
       push_simple st env scrutinee Int;
       op st "i32.wrap_i64");
    emit st (If None);
    goto st env a1;
    emit st Else;
    goto st env a0;
    emit st End;
    op st "unreachable"
  | _ ->
    let max = List.fold_left (fun m (i, _) -> max m i) 0 arms in
    let labels = List.map (fun (i, a) -> i, fresh_label "arm", a) arms in
    let invalid = fresh_label "invalid" in
    let target i =
      match List.find_opt (fun (j, _, _) -> i = j) labels with
      | Some (_, l, _) -> l
      | None -> invalid
    in
    ins st "block %s" invalid;
    List.iter (fun (_, l, _) -> ins st "block %s" l) (List.rev labels);
    push_simple st env scrutinee Int;
    ins st "i32.wrap_i64";
    ins st "br_table %s %s"
      (String.concat " " (List.init (max + 1) target))
      invalid;
    List.iter
      (fun (_, _, a) ->
        ins st "end";
        goto st env a)
      labels;
    ins st "end";
    ins st "unreachable"

let rec collect ?caller ?(closures = Simple.Map.empty) e =
  let walk e = collect ?caller ~closures e in
  match Expr.descr e with
  | Let l ->
    Let.pattern_match l ~f:(fun bound ~body ->
        let closures = match bound, Let.defining_expr l with
        | Set_of_closures vars, Set_of_closures (soc, _) ->
          record_set closures (List.map (fun v -> Simple.var (Bound_var.var v)) vars) soc
        | Static bindings, Static_consts group ->
          let codes = Static_const_group.pieces_of_code' group in
          List.iter (fun code ->
              let id = Code0.code_id code in
              code_metas := Code_id.Map.add id (Code0.code_metadata code) !code_metas;
              register_code id code) codes;
          let closures =
            Static_const_group.match_against_bound_static group bindings ~init:closures
              ~code:(fun m _ _ -> m) ~deleted_code:(fun m _ -> m)
              ~block_like:(fun m _ _ -> m)
              ~set_of_closures:(fun m ~closure_symbols soc ->
                let names = List.map (fun (_, s) -> Simple.symbol s)
                    (Function_slot.Lmap.bindings closure_symbols) in
                record_set m names soc)
          in
          List.iter (fun code ->
              Function_params_and_body.pattern_match (Code0.params_and_body code)
                ~f:(fun ~return_continuation ~exn_continuation _ ~body ~my_closure:_
                        ~is_my_closure_used:_ ~my_alloc_mode:_ ~my_depth:_ ~free_names_of_body:_ ->
                  let caller = Code0.code_id code, return_continuation, exn_continuation in
                  collect ~closures ~caller body)) codes;
          closures
        | _ -> closures
        in
        collect ?caller ~closures body)
  | Let_cont (Non_recursive { handler; _ }) ->
    Non_recursive_let_cont_handler.pattern_match handler ~f:(fun _ ~body ->
        walk body;
        Continuation_handler.pattern_match
          (Non_recursive_let_cont_handler.handler handler)
          ~f:(fun _ ~handler -> walk handler))
  | Let_cont (Recursive handlers) ->
    Recursive_let_cont_handlers.pattern_match handlers
      ~f:(fun ~invariant_params:_ ~body conts ->
        walk body;
        Continuation.Lmap.iter
          (fun _ h ->
            Continuation_handler.pattern_match h ~f:(fun _ ~handler -> walk handler))
          (Continuation_handlers.to_map conts))
  | Apply a ->
    (match Apply_expr.call_kind a with
     | Effect (With_stack {effc; _}) ->
       Option.iter (fun id -> effect_handlers := Code_id.Set.add id !effect_handlers)
         (Simple.Map.find_opt effc closures)
     | _ -> ());
    (match caller, Apply_expr.call_kind a, Apply_expr.continuation a with
    | Some (id,ret,_), (Function _ | C_call _), Return k when Continuation.equal ret k ->
      tail_callers := Code_id.Set.add id !tail_callers
    | _ -> ());
    (match caller, Apply_expr.call_kind a, Apply_expr.continuation a with
    | Some (id,ret,exn), Function {function_call = Indirect_unknown_arity | Indirect_known_arity _}, Return k
      when Continuation.equal ret k &&
           Continuation.equal exn (Exn_continuation.exn_handler (Apply_expr.exn_continuation a)) ->
      let sg = Code_id.Map.find id !code_sigs in
      if sg.results = [Int] || sg.results = [F64] then
        code_sigs := Code_id.Map.add id {sg with fname = sg.fname ^ ".boxed"; results = [Ref]} !code_sigs
    | _ -> ())
  | Apply_cont _ | Switch _ | Invalid _ -> ()

let registrations unit_name =
  let mixed = List.sort compare (Hashtbl.fold (fun n tys acc -> (n, tys) :: acc) mixed_types []) in
  let arities =
    Hashtbl.fold
      (fun n () acc ->
        if String.starts_with ~prefix:"$closure_" n
        then
          match int_of_string_opt (String.sub n 9 (String.length n - 9)) with
          | Some k when k >= 2 -> (n, k) :: acc
          | _ -> acc
        else acc)
      on_demand []
    |> List.sort compare
  in
  let h = Buffer.create 256 and b = Buffer.create 1024 in
  if mixed <> []
  then (
    direct := false;
    Buffer.add_string h
      "  (type $wasox_copy (func (param (ref eq)) (param i32) (param eqref) (result eqref)))\n\
      \  (import \"env\" \"wasox_register_copy\" (func $wasox_register_copy (param (ref $wasox_copy))))\n";
    Buffer.add_string b
      "  (elem declare func $copy_mixed)\n\
      \  (func $copy_mixed (type $wasox_copy) (param $v (ref eq)) (param $tag i32) (param $d eqref) (result eqref)\n";
    List.iteri
      (fun i (ty, _) -> Printf.bprintf b "    (local $s%d (ref %s)) (local $d%d (ref %s))\n" i ty i ty)
      mixed;
    List.iteri
      (fun i (ty, tys) ->
        let get j = Printf.sprintf "(struct.get %s %d (local.get $s%d))" ty (j + 1) i in
        Printf.bprintf b
          "    (drop (block $f%d (result (ref eq))\n\
          \      (local.set $s%d (br_on_cast_fail $f%d (ref eq) (ref %s) (local.get $v)))\n\
          \      (if (ref.is_null (local.get $d))\n\
          \        (then (return (struct.new %s (local.get $tag)%s))))\n\
          \      (local.set $d%d (ref.cast (ref %s) (local.get $d)))\n"
          i i i ty ty
          (String.concat "" (List.mapi (fun j _ -> " " ^ get j) tys))
          i ty;
        List.iteri
          (fun j _ -> Printf.bprintf b "      (struct.set %s %d (local.get $d%d) %s)\n" ty (j + 1) i (get j))
          tys;
        Printf.bprintf b "      (return (local.get $d%d))))\n" i)
      mixed;
    Buffer.add_string b "    (ref.null eq))\n";
    Printf.bprintf b
      "  (func (export \"%s.register_copy\") (call $wasox_register_copy (ref.func $copy_mixed)))\n"
      unit_name);
  if arities <> []
  then (
    define_type "$wasox_arity" (Func ([Ref "eq"], [I32]));
    unit_imports := ("wasox_register_arity", W.Function ([Ref "$wasox_arity"], [])) :: !unit_imports;
    Buffer.add_string h
      "  (import \"env\" \"wasox_register_arity\" (func $wasox_register_arity (param (ref $wasox_arity))))\n";
    Buffer.add_string b "  (elem declare func $closure_arity)\n";
    let check (cl, k) = W.[Get "$v"; Test cl; If None; I32_const k; Op "return"; End] in
    define (W.func "$closure_arity" ["$v", Ref "eq"] [I32]
              (List.concat_map check arities @ [I32_const 0]));
    define (W.func ~export:(unit_name ^ ".register_arity") "$register_arity" [] []
              [Ref_func "$closure_arity"; Call "$wasox_register_arity"]));
  Buffer.contents h, Buffer.contents b

let unit ?binary ?(library = false) ~output ~layouts ~code ~reachable flambda_unit =
  reset ();
  current_unit := Some (Symbol.compilation_unit (Flambda_unit.module_symbol flambda_unit));
  all_code := code;
  exported_code := Name_occurrences.code_ids reachable;
  collect (Flambda_unit.body flambda_unit);
  layout_closures ();
  write_layouts layouts;
  let library_init = if library then Some (Flambda_unit.module_symbol flambda_unit) else None in
  let st = state ?library_init () in
  let env =
    { vars = Variable.Map.empty;
      conts =
        Continuation.Map.empty
        |> Continuation.Map.add (Flambda_unit.return_continuation flambda_unit) Return_cont
        |> Continuation.Map.add (Flambda_unit.exn_continuation flambda_unit) Exn_cont;
      my_closure = None;
      loop = 0;
      results = [Ref];
      result_opts = [Some Ref]
    }
  in
  expr st env (Flambda_unit.body flambda_unit);
  let unit_name = Linkage_name.to_string (Symbol.linkage_name (Flambda_unit.module_symbol flambda_unit)) in
  define (W.func "$init" [] [Eqref; Eqref] ~locals:(bindings st.locals) (List.rev st.body));
  let code = List.rev !definitions in
  let reg_decls, reg_funcs = registrations unit_name in
  let standalone =
    if !direct then Wasox_link.standalone ~module_name:("$" ^ sanitize unit_name) code
    else None
  in
  let export = unit_name ^ ".init" in
  if Option.is_some standalone then
    define (W.func ~export "$initialize" [] [] [Call "$init"; Op "drop"; Op "drop"])
  else (
    import_ocaml_exception ();
    define (W.func ~export "$initialize" [] [] ~locals:["$e", Eqref]
              [Call "$init"; Set "$e"; Op "drop"; Get "$e"; Br_on_null 0; Throw "$ocaml_exception"]));
  let text =
    String.concat "" ["(module\n"; Wasox_runtime.types; Buffer.contents buf_types;
                      Buffer.contents buf_imports; reg_decls; Buffer.contents buf_globals;
                      Wasox_runtime.funcs; Buffer.contents buf_funcs; reg_funcs; ")\n"]
  in
  Out_channel.with_open_bin output (fun oc -> output_string oc text);
  match binary, standalone with
  | Some file, Some metadata ->
    let functions = Wasox_runtime.integers @ List.rev_map W.lower_results !definitions in
    let roots = List.filter_map (fun f -> Option.map (fun _ -> f.W.name) f.W.export) functions in
    let functions, used = W.reachable ~roots functions in
    let imports = List.filter_map (fun (name, desc) ->
        if used ("$" ^ name) then Some ("env", name, desc) else None) (List.rev !unit_imports) in
    let groups = W.used_groups (Wasox_runtime.groups @ List.rev !type_groups) imports functions in
    let raw = W.encode ~groups ~imports ~globals:(List.rev !unit_globals) functions in
    let bytes = Wasox_link.with_metadata raw metadata in
    Out_channel.with_open_bin file (fun oc -> output_string oc bytes)
  | Some file, None ->
    let raw = W.encode_unit (Wasox_wat.read text) in
    let bytes = Wasox_link.with_metadata raw Wasox_link.unit_metadata in
    Out_channel.with_open_bin file (fun oc -> output_string oc bytes)
  | None, _ -> ()
