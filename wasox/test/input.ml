type chan
external open_file : string -> 'a list -> int -> int = "caml_sys_open"
external open_in : int -> chan = "caml_ml_open_descriptor_in"
external input : chan -> bytes -> int -> int -> int = "caml_ml_input"
external close : chan -> unit = "caml_ml_close_channel"
external create : int -> bytes = "caml_create_bytes"
external fill : bytes -> int -> int -> char -> unit = "caml_fill_bytes"
external equal : bytes -> bytes -> bool = "caml_bytes_equal" [@@noalloc]
let () =
  try
    let c = open_in (open_file (if arg () = 0 then "sample.txt" else "missing.txt") [] 0) in
    let b = create 3 in
    let n = input c b 0 3 in
    let expected = create 3 in
    fill expected 0 3 'Z';
    print_int n; print_int (if equal b expected then 1 else 0); close c
  with Sys_error _ -> print_int 99
