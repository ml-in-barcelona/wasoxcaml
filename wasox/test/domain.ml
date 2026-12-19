external domain_id : unit -> int = "caml_ml_domain_id" [@@noalloc]
let () = print_int (domain_id ())
