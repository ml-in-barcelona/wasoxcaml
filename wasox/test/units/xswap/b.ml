let () =
  let n = arg () in
  let two = A.adder #2.0 and three = A.adder #3.0 in
  let acc = { A.c = 0. } in
  for i = 1 to n do (if i < 4 then two else three) acc (float_of_int i) done;
  print_float acc.A.c;
  let f = { A.c = A.scaler 2 } in
  let s = { A.c = 0 } in
  for i = 1 to n do
    if i = 4 then f.A.c <- A.scaler 10;
    s.A.c <- s.A.c + f.A.c i
  done;
  print_int s.A.c
