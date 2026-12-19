type chan
external open_out : int -> chan = "caml_ml_open_descriptor_out"
external output : chan -> string -> int -> int -> unit = "caml_ml_output"
external flush : chan -> unit = "caml_ml_flush"
external int_of_string : string -> int = "caml_int_of_string"
external raise : exn -> 'a = "%raise"
let () =
  let c = open_out 1 in
  output c ".A\000é!" 1 3;
  output c ".A\000é!" 4 2;
  flush c;
  print_int (try int_of_string "2x" with Failure _ -> int_of_string "-0x2a");
  raise Not_found
