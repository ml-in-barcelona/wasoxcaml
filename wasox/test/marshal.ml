external encode : 'a -> 'b list -> string = "caml_output_value_to_string"
external decode : string -> int -> 'a = "caml_input_value_from_bytes"
external length : string -> int = "%string_length"
type chan
external open_out : int -> chan = "caml_ml_open_descriptor_out"
external output : chan -> string -> int -> int -> unit = "caml_ml_output"
external flush : chan -> unit = "caml_ml_flush"
let () =
  let s = encode (23, 19) [] in
  let a, b = decode s 0 in
  print_int (length s); print_int (a + b);
  let t = encode (-1, 256, 65536) [] in
  let x, y, z = decode t 0 in
  print_int (x + y + z);
  let c = open_out 1 in
  output c s 0 (length s); output c t 0 (length t); flush c
