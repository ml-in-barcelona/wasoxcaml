let id = Sys.opaque_identity
let show name i = print_string name; print_char ' '; print_int i; print_newline ()
let check name b = print_string name; print_string (if b then " ok" else " WRONG"); print_newline ()

external swap16 : int -> int = "%bswap16"
external swap32 : int32 -> int32 = "%bswap_int32"
external swap64 : int64 -> int64 = "%bswap_int64"

let () =
  check "int32 neg" (Int32.neg (id 5l) = -5l);
  check "int64 neg" (Int64.neg (id 5L) = -5L);
  check "nativeint neg" (Nativeint.neg (id 5n) = -5n);
  check "int32 min / -1" (Int32.equal (Int32.div (id Int32.min_int) (id (-1l))) Int32.min_int);
  check "int64 min / -1" (Int64.equal (Int64.div (id Int64.min_int) (id (-1L))) Int64.min_int);
  check "nativeint min / -1"
    (Nativeint.equal (Nativeint.div (id Nativeint.min_int) (id (-1n))) Nativeint.min_int);
  check "int32 min rem -1" (Int32.equal (Int32.rem (id Int32.min_int) (id (-1l))) 0l);
  check "int32 div" (Int32.equal (Int32.div (id (-7l)) (id 2l)) (-3l));
  check "int64 rem" (Int64.equal (Int64.rem (id (-7L)) (id 2L)) (-1L));
  check "int64 lsr" (Int64.equal (Int64.shift_right_logical (id (-1L)) 60) 15L);
  check "int32 lsr" (Int32.equal (Int32.shift_right_logical (id (-1l)) 28) 15l)

let cmp32 (a : int32) b = compare a b
let cmp64 (a : int64) b = compare a b
let cmpn (a : nativeint) b = compare a b

let () =
  show "cmp32 lt" (cmp32 (id (-1l)) 1l);
  show "cmp32 eq" (cmp32 (id 7l) 7l);
  show "cmp32 extremes" (cmp32 (id Int32.max_int) Int32.min_int);
  show "cmp64 gt" (cmp64 (id 0x1_0000_0000L) 1L);
  show "cmp64 extremes" (cmp64 (id Int64.min_int) Int64.max_int);
  show "cmpn" (cmpn (id 3n) 4n);
  check "lt 32" ((id (-1l) : int32) < 0l);
  check "ge 64" ((id 0x7000_0000_0000L : int64) >= 0x6fff_ffff_ffffL);
  check "ne" ((id 1n : nativeint) <> 2n)

let () =
  show "swap16" (swap16 (id 0x1234));
  check "swap32" (Int32.equal (swap32 (id 0x1234_5678l)) 0x7856_3412l);
  check "swap64" (Int64.equal (swap64 (id 0x0102_0304_0506_0708L)) 0x0807_0605_0403_0201L)

let () =
  match Int32.div (id 1l) (id 0l) with
  | _ -> print_endline "WRONG"
  | exception Division_by_zero -> print_endline "int32 division by zero"

let () =
  match Int64.rem (id 1L) (id 0L) with
  | _ -> print_endline "WRONG"
  | exception Division_by_zero -> print_endline "int64 division by zero"

let () =
  match id 1 / id 0 with
  | _ -> print_endline "WRONG"
  | exception Division_by_zero -> print_endline "int division by zero"

let () =
  print_endline (String.concat " "
    [ string_of_int (id 0); string_of_int (id (-1073741824)); string_of_int (id 1073741823);
      Int64.to_string (id Int64.min_int); Int64.to_string (id Int64.max_int);
      Int32.to_string (id Int32.min_int); Nativeint.to_string (id (-10n));
      Printf.sprintf "%d|%5d|%-4d|%x|%+d" (id 42) (id (-3)) (id 7) (id 255) (id 9) ])
