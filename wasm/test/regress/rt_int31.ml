external swap16 : int -> int = "%bswap16"
external swap_native : nativeint -> nativeint = "%bswap_native"
external word_size : unit -> int = "%word_size"
external int_size : unit -> int = "%int_size"
external max_wosize : unit -> int = "%max_wosize"

let id = Sys.opaque_identity

let check name b =
  print_string (if b then "ok " else "WRONG ");
  print_endline name

(* [Stdlib.max_int] is not visible when the library was built without folding *)
let max_int = -1 lsr 1
let min_int = max_int + 1
let size = int_size ()

let[@inline always] unary name f =
  let[@inline always] same x = f x = f (id x) in
  check name
    (same min_int && same (min_int + 1) && same (-0x1235) && same (-1)
     && same 0 && same 1 && same 0x1234 && same (max_int - 1) && same max_int)

let[@inline always] binary name f =
  let[@inline always] row x =
    let[@inline always] same y = f x y = f (id x) (id y) in
    same min_int && same (min_int + 1) && same (-7) && same (-1)
    && same 1 && same 3 && same 0x12345 && same (max_int - 1) && same max_int
  in
  check name
    (row min_int && row (min_int + 1) && row (-0x1235) && row (-1) && row 0
     && row 1 && row 0x1234567 && row (max_int - 1) && row max_int)

let[@inline always] shift name f =
  let[@inline always] row x =
    let[@inline always] same y = f x y = f (id x) (id y) in
    same 0 && same 1 && same 8 && same 30 && same (size - 2)
    && same (size - 1) && same size
  in
  check name
    (row min_int && row (min_int + 1) && row (-0x1235) && row (-1) && row 0
     && row 1 && row 0x1234567 && row (max_int - 1) && row max_int)

let () =
  unary "neg" (fun x -> -x);
  unary "succ" succ;
  unary "pred" pred;
  unary "abs" abs;
  unary "lnot" lnot;
  unary "bswap16" swap16;
  unary "float_of_int" (fun x -> int_of_float (float_of_int x));
  unary "Int32.of_int" (fun x -> Int32.to_int (Int32.of_int x));
  unary "Int64.of_int" (fun x -> Int64.to_int (Int64.of_int x));
  unary "Nativeint.of_int" (fun x -> Nativeint.to_int (Nativeint.of_int x));
  binary "add" ( + );
  binary "sub" ( - );
  binary "mul" ( * );
  binary "div" ( / );
  binary "mod" (fun x y -> x mod y);
  binary "land" ( land );
  binary "lor" ( lor );
  binary "lxor" ( lxor );
  binary "eq" (fun x y -> Bool.to_int (x = y));
  binary "ne" (fun x y -> Bool.to_int (x <> y));
  binary "lt" (fun x y -> Bool.to_int (x < y));
  binary "le" (fun x y -> Bool.to_int (x <= y));
  binary "gt" (fun x y -> Bool.to_int (x > y));
  binary "ge" (fun x y -> Bool.to_int (x >= y));
  binary "compare" (fun (x : int) y -> compare x y);
  shift "lsl" ( lsl );
  shift "lsr" ( lsr );
  shift "asr" ( asr )

let () =
  check "max_int + 1" (max_int + 1 = min_int && min_int < 0);
  check "min_int - 1" (min_int - 1 = max_int);
  check "neg min_int" (-min_int = min_int);
  check "min_int / -1" (min_int / -1 = min_int && min_int mod -1 = 0);
  check "max_int * 2" (max_int * 2 = -2);
  check "1 lsl" (1 lsl (size - 1) = min_int && 1 lsl size = 0);
  check "-1 lsr" (-1 lsr (size - 1) = 1 && -1 lsr size = 0);
  check "Stdlib.max_int"
    (max_int = Stdlib.max_int && min_int = Stdlib.min_int);
  check "x + literal max_int"
    (1 + 0x3FFF_FFFF_FFFF_FFFF = id 1 + 0x3FFF_FFFF_FFFF_FFFF);
  check "max_int text" (string_of_int max_int = string_of_int (id max_int));
  let[@inline always] raises f =
    match f () with _ -> false | exception Division_by_zero -> true
  in
  check "division by zero"
    (raises (fun () -> max_int / 0) && raises (fun () -> min_int mod 0)
     && raises (fun () -> max_int / id 0)
     && raises (fun () -> 1 / (1 lsl size)))

let nmax = Nativeint.shift_right_logical (-1n) 1
let nmin = Nativeint.add nmax 1n

let[@inline always] nunary name f =
  let[@inline always] same x = f x = f (id x) in
  check name
    (same nmin && same (Nativeint.add nmin 1n) && same (-0x1234n)
     && same (-1n) && same 0n && same 1n && same 0x12345678n
     && same (Nativeint.sub nmax 1n) && same nmax)

let[@inline always] nbinary name f =
  let[@inline always] row x =
    let[@inline always] same y = f x y = f (id x) (id y) in
    same nmin && same (-7n) && same (-1n) && same 1n && same 0x12345n
    && same nmax
  in
  check name
    (row nmin && row (-0x1234n) && row (-1n) && row 0n && row 1n
     && row 0x12345678n && row nmax)

let[@inline always] nshift name f =
  let[@inline always] row x =
    let[@inline always] same y = f x y = f (id x) (id y) in
    same 0 && same 1 && same 8 && same 30 && same size
  in
  check name
    (row nmin && row (-0x1234n) && row (-1n) && row 0n && row 1n
     && row 0x12345678n && row nmax)

let () =
  let open Nativeint in
  let[@inline always] bool b = if b then 1n else 0n in
  nunary "nativeint neg" neg;
  nunary "nativeint bswap" swap_native;
  nunary "nativeint to_int" (fun x -> of_int (to_int x));
  nunary "nativeint to_int32" (fun x -> of_int32 (to_int32 x));
  nunary "nativeint to_int64"
    (fun x -> Int64.to_nativeint (Int64.of_nativeint x));
  nbinary "nativeint add" add;
  nbinary "nativeint sub" sub;
  nbinary "nativeint mul" mul;
  nbinary "nativeint div" div;
  nbinary "nativeint rem" rem;
  nbinary "nativeint logand" logand;
  nbinary "nativeint logor" logor;
  nbinary "nativeint logxor" logxor;
  nbinary "nativeint eq" (fun x y -> bool (x = y));
  nbinary "nativeint lt" (fun x y -> bool (x < y));
  nbinary "nativeint ge" (fun x y -> bool (x >= y));
  nbinary "nativeint compare"
    (fun (x : nativeint) y -> of_int (Stdlib.compare x y));
  nshift "nativeint lsl" shift_left;
  nshift "nativeint lsr" shift_right_logical;
  nshift "nativeint asr" shift_right;
  check "nativeint max_int" (nmax = max_int && add nmax 1n = min_int);
  check "nativeint lsr size" (shift_right_logical (-1n) (size - 1) = 1n);
  check "nativeint min_int / -1" (div nmin (-1n) = nmin)

let () =
  let[@inline always] same name x =
    check name (Int64.to_int x = Int64.to_int (id x))
  in
  same "int64 to_int" 0x1_7FFF_FFFFL;
  same "int64 to_int min" Int64.min_int;
  same "int64 to_int max" Int64.max_int;
  let[@inline always] same32 name x =
    check name (Int32.to_int x = Int32.to_int (id x))
  in
  same32 "int32 to_int min" 0x8000_0000l;
  same32 "int32 to_int max" 0x7FFF_FFFFl;
  check "int64 to_int32"
    (Int64.to_int32 0x1_8000_0001L = Int64.to_int32 (id 0x1_8000_0001L));
  check "int64 shifts"
    (Int64.shift_left 3L 40 = Int64.shift_left (id 3L) (id 40)
     && Int64.shift_right (-3L) 63 = Int64.shift_right (id (-3L)) (id 63)
     && Int64.shift_right_logical (-3L) 33
        = Int64.shift_right_logical (id (-3L)) (id 33))

let () =
  let[@inline always] same x = int_of_float x = int_of_float (id x) in
  let top = -2. *. float_of_int (min_int / 2) in
  check "int_of_float"
    (same 1.9 && same (-1.9) && same (-0.) && same (float_of_int min_int)
     && same (top /. 2.) && same (-.top /. 2.));
  check "int_of_float wraps" (same 1e9 && same 3e9 && same (-5e9) && same 1e18)

let () =
  check "word_size" (word_size () = Sys.word_size);
  check "int_size" (int_size () = Sys.int_size);
  check "max_wosize" (max_wosize () = Sys.max_array_length);
  check "sizes" (word_size () = size + 1);
  print_endline (if word_size () >= 32 then "word" else "no word")

type pair = { big : int; small : int }

let () =
  let big = 0x1234567890 in
  let a = id [| max_int; min_int; big; 5 |] in
  let b = Array.make 4 0 in
  for i = 0 to 3 do b.(3 - i) <- a.(i) done;
  check "array copy" (b.(0) = 5 && b.(1) = big && b.(2) = min_int && b.(3) = max_int);
  check "array load arith" (a.(0) - 1 = max_int - 1 && a.(2) + 1 = big + 1);
  check "array load phys" (a.(2) == id big);
  let p = id { big; small = 3 } in
  let q = id { big = p.small; small = p.big } in
  check "field copy" (q.small = big && q.big = 3 && p.big - 1 = big - 1)

type t = A | B | C of int

let[@inline never] is_b (x : t) = x == B

let () =
  let big = 0x1234567890 in
  check "phys const" (is_b (id B) && not (is_b (id A)) && not (is_b (Obj.magic (id (big + 1))))
                      && not (is_b (id (C 1))));
  check "is_int large" (Obj.is_int (Obj.repr (id big)) && Obj.is_int (Obj.repr (id min_int))
                        && not (Obj.is_int (Obj.repr (id [| big |]))));
  check "float array length" (Array.length (id [| 1.; 2.; 3. |]) = 3
                              && Array.length (id ([||] : float array)) = 0)
