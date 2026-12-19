type chan
external open_out : int -> chan = "caml_ml_open_descriptor_out"
external output : chan -> string -> int -> int -> unit = "caml_ml_output"
external flush : chan -> unit = "caml_ml_flush"
let () = let c = open_out 1 in output c "ABCD!" 0 4; flush c
