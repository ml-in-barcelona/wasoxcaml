external dup : 'a -> 'a = "caml_obj_dup"
let () =
  let copy = dup A.value in
  A.change ();
  A.read copy;
  A.read A.value
