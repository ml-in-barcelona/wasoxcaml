let id = Sys.opaque_identity
let show name i = print_string name; print_char ' '; print_int i; print_newline ()
let check name b = print_string name; print_string (if b then " ok" else " WRONG"); print_newline ()

let () =
  show "neg" (-(id 5));
  show "neg neg" (-(id (-7)));
  show "neg zero" (-(id 0));
  show "lsr" (id (-1) lsr (Sys.int_size - 3));
  show "lsr const" (id 1024 lsr 3);
  show "asr" (id (-1024) asr 3);
  show "lsl" (id 3 lsl 4);
  show "div" (id (-7) / id 2);
  show "mod" (id (-7) mod id 2);
  show "land" (id (-7) land 0xff);
  show "lxor" (id (-7) lxor 12);
  show "lnot" (lnot (id 12))

let () =
  check "lsr positive" (id (-1) lsr 1 > 0);
  check "max_int lsr" (id (-1) lsr 1 = max_int);
  check "max_int" (max_int > 0 && max_int + 1 = min_int);
  check "min_int" (min_int < 0 && min_int - 1 = max_int);
  check "max_int opaque" (id max_int + id 1 = id min_int);
  check "max_int - 1" (max_int - 1 < max_int && max_int - 1 > 0);
  check "max_int / 2" (max_int / 2 > 1000 && max_int / 2 * 2 + 1 = max_int);
  check "max_int lsr 1" (max_int lsr 1 = max_int / 2);
  check "max_int land" (max_int land 0xff = 0xff);
  check "compare max_int" (compare max_int 3 = 1 && compare min_int 3 = -1);
  check "min_int neg" (-min_int = min_int);
  check "min_int div" (id min_int / id (-1) = min_int);
  check "int_size" (1 lsl (Sys.int_size - 1) = min_int);
  check "word_size" (Sys.word_size = Sys.int_size + 1);
  check "max_string_length" (Sys.max_string_length > 1_000_000);
  check "max_array_length" (Sys.max_array_length > 1_000_000)

let () =
  let n = ref 0 in
  for i = max_int - 2 to max_int do incr n; if i < 0 then print_string "overflow" done;
  show "for up" !n;
  let n = ref 0 in
  for i = min_int + 2 downto min_int do incr n; if i > 0 then print_string "overflow" done;
  show "for down" !n;
  for _ = id 3 to id 2 do print_string "never" done;
  let n = ref 0 in
  let bound = ref 4 in
  for i = 0 to !bound do bound := 0; n := !n + i done;
  show "for bound" !n

let () =
  check "nativeint max" (Nativeint.add Nativeint.max_int 1n = Nativeint.min_int);
  check "nativeint size" (Nativeint.size = Sys.word_size);
  check "nativeint lsr"
    (Nativeint.shift_right_logical (id (-1n)) 1 = Nativeint.max_int);
  check "int32 to int" (Int32.to_int (id 5l) = 5);
  check "int64 to int" (Int64.to_int (id 0x1_0000_0005L) land 0xff = 5)

let () =
  let a = [| 1; 2; 3 |] in
  let probe i = match a.(id i) with v -> string_of_int v | exception Invalid_argument _ -> "out" in
  print_endline (String.concat " " (List.map probe [ -1; 0; 2; 3; min_int; max_int ]));
  check "min < max" (id min_int < id max_int);
  check "-1 < 0" (id (-1) < id 0);
  check "compare extremes" (compare (id min_int) (id max_int) = -1)
