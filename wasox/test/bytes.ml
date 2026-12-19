external create : int -> bytes = "caml_create_bytes"
external fill : bytes -> int -> int -> char -> unit = "caml_fill_bytes"
external equal : bytes -> bytes -> bool = "caml_bytes_equal" [@@noalloc]
let () =
  let a = create 3 and b = create 3 in
  fill a 0 3 'Z'; print_int (if equal a b then 0 else 1);
  fill b 0 3 'Z'; print_int (if equal a b then 1 else 0)
