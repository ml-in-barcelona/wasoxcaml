open! Flambda.Import
module K = Flambda_kind
module P = Flambda_primitive

let dbg = Debuginfo.none
let width = Target_system.Machine_width.Sixty_four
let int n = Simple.const_int (Target_ocaml_int.of_int width n)
let float f = Simple.const (Reg_width_const.naked_float (Numeric_types.Float_by_bit_pattern.create f))
let ti = K.With_subkind.tagged_immediate
let nf = K.With_subkind.naked_float
let value = K.With_subkind.any_value

let param name kind =
  let v = Variable.create name (K.With_subkind.kind kind) in
  Simple.var v, Bound_parameter.create v kind Flambda_debug_uid.none

let prim name p k =
  let v = Variable.create name (P.result_kind' p) in
  Expr.create_let
    (Let.create
       (Bound_pattern.singleton (Bound_var.create v Flambda_debug_uid.none Name_mode.normal))
       (Named.create_prim p dbg) ~body:(k (Simple.var v)) ~free_names_of_body:Unknown)

let ac ?trap_action k args = Apply_cont.create ?trap_action k ~args ~dbg
let goto ?trap_action k args = Expr.create_apply_cont (ac ?trap_action k args)

let switch c arms =
  Expr.create_switch
    (Switch.create ~condition_dbg:dbg ~scrutinee:c
       ~arms:
         (Target_ocaml_int.Map.of_list
            (List.mapi (fun i a -> Target_ocaml_int.of_int width i, Switch_arm.from_apply_cont a) arms)))

let if_ c ~then_ ~else_ = switch c [ else_; then_ ]

let handler ?(is_exn_handler = false) params body =
  Continuation_handler.create (Bound_parameters.create params) ~handler:body
    ~free_names_of_handler:Unknown ~is_exn_handler ~is_cold:false

let let_cont ?is_exn_handler k params h ~body =
  Let_cont.create_non_recursive k (handler ?is_exn_handler params h) ~body ~free_names_of_body:Unknown

let rec_group ?(inv = []) hs ~body =
  Let_cont.create_recursive ~invariant_params:(Bound_parameters.create inv)
    (Continuation.Lmap.of_list (List.map (fun (k, ps, h) -> k, handler ps h) hs))
    ~body ~free_names_of_handlers:Unknown

let iop op a b = P.Binary (Int_arith (Tagged_immediate, op), a, b)
let lt a b = P.Binary (Int_comp (Tagged_immediate, Yielding_bool (Lt Signed)), a, b)
let fop op a b = P.Binary (Float_arith (Float64, op), a, b)
let region = ref None
let box x = P.Unary (Box_number (Naked_float, Alloc_mode.For_allocations.heap ~alloc_region:(Option.get !region)), x)
let unbox x = P.Unary (Unbox_number Naked_float, x)
let trunc x = P.Unary (Num_conv { src = Naked_float; dst = Tagged_immediate }, x)
let conts n = List.init n (fun _ -> Continuation.create ())

let two kexit =
  let[@warning "-8"] [ ev; od ] = conts 2 in
  let n0, pn0 = param "n" ti and a0, pa0 = param "acc" ti in
  let n1, pn1 = param "n" ti and a1, pa1 = param "acc" ti in
  rec_group ~body:(goto ev [ int 25; int 1 ])
    [ ( ev, [ pn0; pa0 ],
        prim "c" (lt n0 (int 1)) (fun c ->
            prim "m" (iop Sub n0 (int 1)) (fun m ->
                prim "a" (iop Add a0 (int 2)) (fun a ->
                    if_ c ~then_:(ac kexit [ a0 ]) ~else_:(ac od [ m; a ])))) );
      ( od, [ pn1; pa1 ],
        prim "m" (iop Sub n1 (int 1)) (fun m ->
            prim "a" (iop Mul a1 (int 3)) (fun a ->
                prim "a" (iop And a (int 0xfffff)) (fun a -> goto ev [ m; a ]))) ) ]

let two_ref () =
  let rec ev n acc = if n < 1 then acc else od (n - 1) (acc + 2)
  and od n acc = ev (n - 1) (acc * 3 land 0xfffff) in
  ev 25 1

let three kexit =
  let[@warning "-8"] [ k0; k1; k2 ] = conts 3 in
  let step, pstep = param "step" ti in
  let i0, pi0 = param "i" ti and a0, pa0 = param "acc" ti in
  let i1, pi1 = param "i" ti and a1, pa1 = param "acc" ti in
  let i2, pi2 = param "i" ti and a2, pa2 = param "acc" ti in
  rec_group ~inv:[ pstep ] ~body:(goto k0 [ int 1; int 0; int 0 ])
    [ ( k0, [ pi0; pa0 ],
        prim "c" (lt i0 (int 20)) (fun c ->
            if_ c ~then_:(ac k1 [ step; i0; a0 ]) ~else_:(ac kexit [ a0 ])) );
      ( k1, [ pi1; pa1 ],
        prim "a" (iop Add a1 i1) (fun a ->
            prim "j" (iop Add i1 step) (fun j ->
                prim "c" (lt j (int 10)) (fun c ->
                    if_ c ~then_:(ac k0 [ step; j; a ]) ~else_:(ac k2 [ step; j; a ])))) );
      ( k2, [ pi2; pa2 ],
        prim "a" (iop Mul a2 (int 3)) (fun a ->
            prim "j" (iop Add i2 (int 1)) (fun j -> goto k0 [ step; j; a ])) ) ]

let three_ref () =
  let step = 1 in
  let rec k0 i acc = if i < 20 then k1 i acc else acc
  and k1 i acc =
    let a = acc + i and j = i + step in
    if j < 10 then k0 j a else k2 j a
  and k2 i acc = k0 (i + 1) (acc * 3) in
  k0 0 0

let five kexit =
  let ks = conts 5 in
  let hs =
    List.mapi
      (fun k kc ->
        let i, pi = param "i" ti and acc, pacc = param "acc" ti in
        let next =
          prim "a" (iop Mul acc (int (k + 2))) (fun a ->
              prim "a" (iop Add a i) (fun a ->
                  prim "a" (iop And a (int 0xffff)) (fun a ->
                      prim "s" (iop And a (int 3)) (fun s ->
                          prim "j" (iop Add i (int 1)) (fun j ->
                              switch s
                                (List.init 4 (fun s -> ac (List.nth ks ((k + 1 + s) mod 5)) [ j; a ])))))))
        in
        let body =
          if k > 0 then next
          else
            let kgo = Continuation.create () in
            let_cont kgo [] next
              ~body:(prim "c" (lt i (int 60)) (fun c -> if_ c ~then_:(ac kgo []) ~else_:(ac kexit [ acc ])))
        in
        kc, [ pi; pacc ], body)
      ks
  in
  rec_group hs ~body:(goto (List.hd ks) [ int 0; int 1 ])

let five_ref () =
  let rec go k i acc =
    if k = 0 && not (i < 60) then acc
    else
      let a = ((acc * (k + 2)) + i) land 0xffff in
      go ((k + 1 + (a land 3)) mod 5) (i + 1) a
  in
  go 0 0 1

let kinds kexit =
  let[@warning "-8"] [ f0; f1 ] = conts 2 in
  let i0, pi0 = param "i" ti and x0, px0 = param "x" nf and v0, pv0 = param "v" value in
  let x1, px1 = param "x" nf and i1, pi1 = param "i" ti and v1, pv1 = param "v" value in
  rec_group ~body:(prim "b" (box (float 0.75)) (fun b -> goto f0 [ int 10; float 1.0; b ]))
    [ ( f0, [ pi0; px0; pv0 ],
        prim "c" (lt i0 (int 1)) (fun c ->
            let kdone = Continuation.create () and kmore = Continuation.create () in
            let_cont kdone []
              (prim "y" (unbox v0) (fun y ->
                   prim "s" (fop Add x0 y) (fun s -> prim "r" (trunc s) (fun r -> goto kexit [ r ]))))
              ~body:
                (let_cont kmore []
                   (prim "x" (fop Add x0 (float 0.5)) (fun x -> goto f1 [ x; i0; v0 ]))
                   ~body:(if_ c ~then_:(ac kdone []) ~else_:(ac kmore [])))) );
      ( f1, [ px1; pi1; pv1 ],
        prim "y" (unbox v1) (fun y ->
            prim "y" (fop Add y x1) (fun y ->
                prim "v" (box y) (fun v ->
                    prim "x" (fop Mul x1 (float 1.25)) (fun x ->
                        prim "j" (iop Sub i1 (int 1)) (fun j -> goto f0 [ j; x; v ]))))) ) ]

let kinds_ref () =
  let rec f0 i x v = if i < 1 then int_of_float (x +. v) else f1 (x +. 0.5) i v
  and f1 x i v = f0 (i - 1) (x *. 1.25) (v +. x) in
  f0 10 1.0 0.75

let entry kexit =
  let[@warning "-8"] [ k0; k1; k2 ] = conts 3 in
  let n0, pn0 = param "n" ti and a0, pa0 = param "acc" ti in
  let n1, pn1 = param "n" ti and a1, pa1 = param "acc" ti in
  let n2, pn2 = param "n" ti and a2, pa2 = param "acc" ti in
  rec_group ~body:(goto k2 [ int 10; int 5 ])
    [ ( k0, [ pn0; pa0 ],
        prim "c" (lt n0 (int 1)) (fun c ->
            prim "a" (iop Add a0 n0) (fun a ->
                if_ c ~then_:(ac kexit [ a0 ]) ~else_:(ac k1 [ n0; a ]))) );
      ( k1, [ pn1; pa1 ],
        prim "m" (iop Sub n1 (int 1)) (fun m ->
            prim "a" (iop Mul a1 (int 2)) (fun a ->
                prim "a" (iop And a (int 0xffff)) (fun a -> goto k2 [ m; a ]))) );
      k2, [ pn2; pa2 ], prim "a" (iop Add a2 (int 1)) (fun a -> goto k0 [ n2; a ]) ]

let entry_ref () =
  let rec k0 n acc = if n < 1 then acc else k1 n (acc + n)
  and k1 n acc = k2 (n - 1) (acc * 2 land 0xffff)
  and k2 n acc = k0 n (acc + 1) in
  k2 10 5

let exits kexit =
  let outer = Continuation.create () in
  let r, pr = param "round" ti and t, pt = param "total" ti in
  let ka = Continuation.create () and kb = Continuation.create () in
  let[@warning "-8"] [ g0; g1 ] = conts 2 in
  let n0, pn0 = param "n" ti and a0, pa0 = param "acc" ti in
  let n1, pn1 = param "n" ti and a1, pa1 = param "acc" ti in
  let x, px = param "x" ti and y, py = param "y" ti and z, pz = param "z" ti in
  let group =
    rec_group ~body:(goto g0 [ r; int 1 ])
      [ ( g0, [ pn0; pa0 ],
          prim "c" (lt n0 (int 1)) (fun c ->
              prim "p" (iop And r (int 1)) (fun p ->
                  let k = Continuation.create () in
                  let_cont k [] (if_ p ~then_:(ac ka [ a0; n0 ]) ~else_:(ac kb [ a0 ]))
                    ~body:(if_ c ~then_:(ac k []) ~else_:(ac g1 [ n0; a0 ])))) );
        ( g1, [ pn1; pa1 ],
          prim "m" (iop Sub n1 (int 1)) (fun m ->
              prim "a" (iop Mul a1 (int 3)) (fun a -> goto g0 [ m; a ])) ) ]
  in
  let round_body =
    prim "c" (lt r (int 4)) (fun c ->
        let kgo = Continuation.create () in
        let_cont kgo []
          (let_cont ka [ px; py ]
             (prim "s" (iop Mul x (int 1000)) (fun s ->
                  prim "s" (iop Add s y) (fun s ->
                      prim "t" (iop Add t s) (fun t ->
                          prim "q" (iop Add r (int 1)) (fun q -> goto outer [ q; t ])))))
             ~body:
               (let_cont kb [ pz ]
                  (prim "t" (iop Add t z) (fun t ->
                       prim "t" (iop Add t (int 7)) (fun t ->
                           prim "q" (iop Add r (int 1)) (fun q -> goto outer [ q; t ]))))
                  ~body:group))
          ~body:(if_ c ~then_:(ac kgo []) ~else_:(ac kexit [ t ])))
  in
  rec_group [ outer, [ pr; pt ], round_body ] ~body:(goto outer [ int 0; int 0 ])

let exits_ref () =
  let rec outer round total =
    if not (round < 4) then total
    else
      let rec g0 n acc =
        if n < 1 then if round land 1 = 1 then outer (round + 1) (total + (acc * 1000) + n)
          else outer (round + 1) (total + acc + 7)
        else g1 n acc
      and g1 n acc = g0 (n - 1) (acc * 3) in
      g0 round 1
  in
  outer 0 0

let exn kexit =
  let kexn = Continuation.create () in
  let[@warning "-8"] [ e0; e1 ] = conts 2 in
  let i0, pi0 = param "i" ti and a0, pa0 = param "acc" ti in
  let i1, pi1 = param "i" ti and a1, pa1 = param "acc" ti in
  let b, pb = param "bucket" value in
  let group =
    rec_group ~body:(goto ~trap_action:(Push { exn_handler = kexn }) e0 [ int 0; int 1 ])
      [ ( e0, [ pi0; pa0 ],
          prim "c" (lt i0 (int 100)) (fun c ->
              if_ c ~then_:(ac e1 [ i0; a0 ])
                ~else_:(ac ~trap_action:(Pop { exn_handler = kexn; raise_kind = None }) kexit [ int (-1) ])) );
        ( e1, [ pi1; pa1 ],
          prim "c" (lt i1 (int 5)) (fun c ->
              prim "a" (iop Mul a1 (int 2)) (fun a ->
                  prim "a" (iop Add a (int 1)) (fun a ->
                      prim "j" (iop Add i1 (int 1)) (fun j ->
                          if_ c ~then_:(ac e0 [ j; a ])
                            ~else_:
                              (ac ~trap_action:(Pop { exn_handler = kexn; raise_kind = Some Regular }) kexn
                                 [ a1 ]))))) ) ]
  in
  let_cont ~is_exn_handler:true kexn [ pb ]
    (prim "r" (iop Add b (int 1000)) (fun r -> goto kexit [ r ]))
    ~body:group

let exn_ref () =
  let rec e0 i acc = if i < 100 then e1 i acc else -1
  and e1 i acc = if i < 5 then e0 (i + 1) ((acc * 2) + 1) else acc + 1000 in
  e0 0 1

let nested kexit =
  let[@warning "-8"] [ o0; o1; i0; i1 ] = conts 4 in
  let n0, pn0 = param "n" ti and a0, pa0 = param "acc" ti in
  let n1, pn1 = param "n" ti and a1, pa1 = param "acc" ti in
  let m0, pm0 = param "m" ti and b0, pb0 = param "a" ti in
  let m1, pm1 = param "m" ti and b1, pb1 = param "a" ti in
  let inner =
    rec_group ~body:(goto i0 [ n1; a1 ])
      [ ( i0, [ pm0; pb0 ],
          prim "c" (lt m0 (int 1)) (fun c ->
              prim "p" (iop Sub n1 (int 1)) (fun p ->
                  prim "s" (iop Add b0 m0) (fun s ->
                      if_ c ~then_:(ac o0 [ p; b0 ]) ~else_:(ac i1 [ m0; s ])))) );
        ( i1, [ pm1; pb1 ],
          prim "m" (iop Sub m1 (int 1)) (fun m ->
              prim "a" (iop Mul b1 (int 3)) (fun a ->
                  prim "a" (iop And a (int 0xffff)) (fun a -> goto i0 [ m; a ]))) ) ]
  in
  rec_group ~body:(goto o0 [ int 6; int 1 ])
    [ ( o0, [ pn0; pa0 ],
        prim "c" (lt n0 (int 1)) (fun c -> if_ c ~then_:(ac kexit [ a0 ]) ~else_:(ac o1 [ n0; a0 ])) );
      o1, [ pn1; pa1 ], inner ]

let nested_ref () =
  let rec o0 n acc = if n < 1 then acc else o1 n acc
  and o1 n acc =
    let rec i0 m a = if m < 1 then o0 (n - 1) a else i1 m (a + m)
    and i1 m a = i0 (m - 1) (a * 3 land 0xffff) in
    i0 n acc
  in
  o0 6 1

let swap kexit =
  let[@warning "-8"] [ s0; s1 ] = conts 2 in
  let a0, pa0 = param "a" ti and b0, pb0 = param "b" ti and n0, pn0 = param "n" ti in
  let a1, pa1 = param "a" ti and b1, pb1 = param "b" ti and n1, pn1 = param "n" ti in
  rec_group ~body:(goto s0 [ int 1; int 2; int 30 ])
    [ ( s0, [ pa0; pb0; pn0 ],
        prim "c" (lt n0 (int 1)) (fun c ->
            prim "m" (iop Sub n0 (int 1)) (fun m ->
                prim "s" (iop Add a0 b0) (fun s ->
                    prim "s" (iop And s (int 0xfffff)) (fun s ->
                        prim "p" (iop And n0 (int 1)) (fun p ->
                            let k = Continuation.create () in
                            let_cont k [] (switch p [ ac s0 [ b0; a0; m ]; ac s1 [ b0; s; m ] ])
                              ~body:(if_ c ~then_:(ac kexit [ a0 ]) ~else_:(ac k []))))))) );
      s1, [ pa1; pb1; pn1 ], goto s0 [ b1; a1; n1 ] ]

let swap_ref () =
  let rec s0 a b n =
    if n < 1 then a
    else if n land 1 = 0 then s0 b a (n - 1)
    else s1 b ((a + b) land 0xfffff) (n - 1)
  and s1 a b n = s0 b a n in
  s0 1 2 30

let print = ref None

let callret kexit =
  let[@warning "-8"] [ c0; c1; c2 ] = conts 3 in
  let n0, pn0 = param "n" ti and a0, pa0 = param "acc" ti in
  let _, pr = param "r" value in
  let n2, pn2 = param "n" ti and a2, pa2 = param "acc" ti in
  let call = Option.get !print in
  rec_group
    ~body:
      (Expr.create_apply
         (Apply_expr.with_args
            (Apply_expr.with_continuation call (Return c1))
            [ Simple.untagged_const_int (Target_ocaml_int.of_int width 7) ]
            ~args_arity:(Apply_expr.args_arity call)))
    [ ( c0, [ pn0; pa0 ],
        prim "c" (lt n0 (int 1)) (fun c ->
            prim "m" (iop Sub n0 (int 1)) (fun m ->
                if_ c ~then_:(ac kexit [ a0 ]) ~else_:(ac c2 [ m; a0 ]))) );
      c1, [ pr ], goto c2 [ int 10; int 1 ];
      ( c2, [ pn2; pa2 ],
        prim "a" (iop Mul a2 (int 3)) (fun a ->
            prim "a" (iop Add a n2) (fun a ->
                prim "a" (iop And a (int 0xffff)) (fun a -> goto c0 [ n2; a ]))) ) ]

let callret_ref () =
  let rec c0 n acc = if n < 1 then acc else c2 (n - 1) acc
  and c2 n acc = c0 n (((acc * 3) + n) land 0xffff) in
  "7\n" ^ string_of_int (c2 10 1)

let statics kexit =
  let cu = Unit_info.modname (Option.get (Env.get_current_unit ())) in
  let a = Symbol.create cu (Linkage_name.of_string "fl_a")
  and b = Symbol.create cu (Linkage_name.of_string "fl_b") in
  let block fields =
    Static_const_or_code.create_static_const
      (Static_const.block Tag.Scannable.zero Immutable Value_only
         (List.map (fun s -> Simple.With_debuginfo.create s dbg) fields))
  in
  let load x i k =
    prim "f"
      (P.Unary
         ( Block_load
             { kind = Values { tag = Unknown; size = Unknown; field_kind = Any_value };
               mut = Immutable;
               field = Target_ocaml_int.of_int width i },
           x ))
      k
  in
  Expr.create_let
    (Let.create
       (Bound_pattern.static
          (Bound_static.create [ Bound_static.Pattern.block_like a; Bound_static.Pattern.block_like b ]))
       (Named.create_static_consts
          (Static_const_group.create [ block [ Simple.symbol b ]; block [ Simple.symbol a; int 7 ] ]))
       ~body:
         (load (Simple.symbol a) 0 (fun x ->
              load x 1 (fun y ->
                  load (Simple.symbol b) 0 (fun z ->
                      load z 0 (fun w ->
                          load w 1 (fun v -> prim "s" (iop Add y v) (fun s -> goto kexit [ s ])))))))
       ~free_names_of_body:Unknown)

let cases =
  let i f () = string_of_int (f ()) in
  [ "two", two, i two_ref; "three", three, i three_ref; "five", five, i five_ref;
    "kinds", kinds, i kinds_ref; "entry", entry, i entry_ref; "exits", exits, i exits_ref;
    "exn", exn, i exn_ref; "nested", nested, i nested_ref; "swap", swap, i swap_ref;
    "callret", callret, callret_ref; "statics", statics, (fun () -> "14") ]

let rec find_apply e =
  match Expr.descr e with
  | Let l -> Let.pattern_match l ~f:(fun _ ~body -> find_apply body)
  | Apply a -> Some a
  | _ -> None

let rec plug case e =
  match Expr.descr e with
  | Let l ->
    Let.pattern_match l ~f:(fun bp ~body ->
        Expr.create_let
          (Let.create bp (Let.defining_expr l) ~body:(plug case body) ~free_names_of_body:Unknown))
  | Let_cont (Non_recursive { handler; _ }) ->
    let h = Non_recursive_let_cont_handler.handler handler in
    Continuation_handler.pattern_match h ~f:(fun _ ~handler ->
        Option.iter (fun a -> print := Some a) (find_apply handler));
    Non_recursive_let_cont_handler.pattern_match handler ~f:(fun k ~body ->
        Let_cont.create_non_recursive k (Non_recursive_let_cont_handler.handler handler)
          ~body:(plug case body) ~free_names_of_body:Unknown)
  | Apply_cont a -> case (Apply_cont.continuation a)
  | _ -> Misc.fatal_error "fl: unexpected frame"

let () =
  Clflags.set_target Native;
  Compmisc.init_path ();
  let frame = Sys.argv.(1) and out = Sys.argv.(2) in
  Env.set_current_unit (Flambda2_parser.Parse_flambda.make_unit_info ~filename:frame);
  List.iter
    (fun (name, case, reference) ->
      match Flambda2_parser.Parse_flambda.parse frame with
      | Error (Parsing_error (msg, loc)) -> Location.print_report Format.err_formatter (Location.error ~loc msg); exit 2
      | Error (Lexing_error (_, loc)) -> Location.print_report Format.err_formatter (Location.error ~loc "lexing error"); exit 2
      | Ok u ->
        region := Some (Flambda_unit.toplevel_my_alloc_region u);
        let body = plug case (Flambda_unit.body u) in
        let u = Flambda_unit.create_from_metadata_and_body (Flambda_unit.metadata u) body in
        if Sys.getenv_opt "WASOX_DUMP" <> None then Format.eprintf "%s:@.%a@." name Flambda_unit.print u;
        Wasox_emit.unit ~output:(Filename.concat out (name ^ ".wat"))
          ~binary:(Filename.concat out (name ^ ".raw.wasm"))
          ~layouts:(Filename.concat out (name ^ ".wasox")) ~code:Flambda2_cmx.Exported_code.empty
          ~reachable:Name_occurrences.empty u;
        Out_channel.with_open_text (Filename.concat out (name ^ ".expected")) (fun oc ->
            Printf.fprintf oc "%s\n" (reference ()));
        print_endline name)
    cases
