external digest : int -> string -> string -> int -> int -> string = "caml_blake2_string"
external length : string -> int = "%string_length"
type chan
external open_out : int -> chan = "caml_ml_open_descriptor_out"
external output : chan -> string -> int -> int -> unit = "caml_ml_output"
external flush : chan -> unit = "caml_ml_flush"
let () =
  let c = open_out 1 in
  let s = digest 32 "" "hello" 0 5 in
  print_int (length s);
  output c s 0 (length s);
  output c (digest 16 "" "" 0 0) 0 16;
  let message =
    "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\
     0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdefXX"
  in
  output c (digest 64 "key" message 1 129) 0 64;
  flush c
