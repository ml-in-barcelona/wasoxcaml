external magic : 'a -> 'b = "%identity"
external raise : exn -> 'a = "%raise"
external obj_tag : 'a -> int = "caml_obj_tag"
external dup : 'a -> 'a = "caml_obj_dup"
external with_tag : int -> 'a -> 'a = "caml_obj_with_tag"
external obj_block : int -> int -> 'a = "caml_obj_block"
external size : 'a -> int = "%obj_size"
external field : 'a -> int -> 'b = "%obj_field"
external set_field : 'a -> int -> 'b -> unit = "%obj_set_field"
external hash : int -> int -> int -> 'a -> int = "caml_hash_exn"
external i32 : int -> int32 = "%int32_of_int"
external i64 : int -> int64 = "%int64_of_int"
external native : int -> nativeint = "%nativeint_of_int"
external compare : 'a -> 'a -> int = "%compare"
external equal : 'a -> 'a -> bool = "%equal"
external notequal : 'a -> 'a -> bool = "%notequal"
external lessthan : 'a -> 'a -> bool = "%lessthan"
external lessequal : 'a -> 'a -> bool = "%lessequal"
external greaterthan : 'a -> 'a -> bool = "%greaterthan"
external greaterequal : 'a -> 'a -> bool = "%greaterequal"
external string_length : string -> int = "%string_length"
external register : string -> 'a -> unit = "caml_register_named_value"
external to_forcing : 'a -> int = "caml_lazy_update_to_forcing"
external to_forward : 'a -> unit = "caml_lazy_update_to_forward"
type m = { id : int; mutable f : float# }
type fr = { x : float; y : float }
type h = { a : int; b : string; c : int option }
let[@inline never] force (l : 'a lazy_t) : 'a =
  let t = obj_tag l in
  if t = 250 then field l 0
  else if t = 246 then (
    if to_forcing l = 0 then (
      let f : unit -> 'a = field l 0 in
      set_field l 0 0;
      let v = f () in
      set_field l 0 v;
      to_forward l;
      v)
    else raise Not_found)
  else magic l
let[@inline never] adder k = fun x -> x + k
let[@inline never] add2 k = fun x y -> x + y * k
let () =
  let n = arg () in
  register "Printexc.handle_uncaught_exception" (fun e _ ->
      match e with
      | Invalid_argument s -> print_int (string_length s)
      | _ -> print_int (-1));
  let f = adder n and g = add2 n in
  print_int (obj_tag f);
  print_int (obj_tag g);
  print_int (obj_tag (g 1));
  print_int ((dup f) 5);
  print_int ((dup g) 5 6);
  let m = { id = n; f = #2.5 } in
  print_int (obj_tag m);
  print_int (try compare m { id = n; f = #1.5 } with Invalid_argument _ -> 42);
  print_int (obj_tag { x = 1.5; y = float_of_int n });
  let s = Some (n, n) in
  let s' = dup s in
  print_int (obj_tag s');
  print_int (match s' with Some (a, _) -> a | None -> 0);
  let t = with_tag 3 s in
  print_int (obj_tag t);
  print_int (size t);
  let b = obj_block 5 n in
  print_int (obj_tag b);
  print_int (size b);
  print_int (hash 10 100 0 { a = n; b = "hello"; c = Some 7 });
  print_int (hash 10 100 0 (n, "x"));
  print_int (hash 10 100 0 (float_of_int n));
  print_int (hash 10 100 0 (i32 (n - 7)));
  print_int (hash 10 100 0 (i64 (n - 7)));
  print_int (hash 10 100 0 (native (n - 7)));
  print_int (compare (Some (i32 n)) (Some (i32 7)));
  print_int (compare (Some (i64 n)) (Some (i64 7)));
  print_int (compare (Some (native n)) (Some (native (n - 1))));
  let cnt = { c = 0 } in
  let l = lazy (cnt.c <- cnt.c + 1; n * 3) in
  print_int (obj_tag l);
  print_int (force l);
  print_int (obj_tag l);
  print_int (force l);
  print_int cnt.c;
  print_int (force (magic 4 : int lazy_t));
  let x = float_of_int n in
  let fl = lazy x in
  print_int (obj_tag fl);
  print_float (force fl);
  let t1 = (n, "abc", Some 1.5) and t2 = (n, "abd", None) in
  print_int (compare t1 t2);
  print_int (compare t2 t1);
  print_int (compare t1 t1);
  print_int (compare "abc" "abd");
  print_int (compare 2.5 x);
  let b v = print_int (if v then 1 else 0) in
  b (equal t1 (n, "abc", Some 1.5));
  b (notequal t1 t2);
  b (lessthan t1 t2);
  b (lessequal t2 t1);
  b (greaterthan t2 t1);
  b (greaterequal t1 t1);
  let _ = compare f (adder n) in ()
