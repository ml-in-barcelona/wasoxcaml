let id = Sys.opaque_identity

exception Stop of int * string

let sum_up first last =
  let total = ref 0 in
  for i = first to last do
    total := (!total + i) land 0xFFFFF
  done;
  !total

let sum_down first last =
  let total = ref 0 and steps = ref 0 in
  for i = first downto last do
    incr steps;
    total := (!total * 3 + i) land 0xFFFFF
  done;
  (!total, !steps)

let collatz n =
  let n = ref n and steps = ref 0 in
  while !n <> 1 do
    n := if !n land 1 = 0 then !n / 2 else (3 * !n) + 1;
    incr steps
  done;
  !steps

let count_while limit =
  let i = ref 0 and tests = ref 0 in
  while
    incr tests;
    !i < limit
  do
    incr i
  done;
  (!i, !tests)

let find p limit =
  let seen = ref 0 in
  try
    for i = 0 to limit do
      seen := i;
      if p i then raise Exit
    done;
    -1
  with Exit -> !seen

let stop_at n limit =
  let seen = ref 0 in
  match
    for i = 0 to limit do
      incr seen;
      if i = n then raise (Stop (i, string_of_int i))
    done
  with
  | () -> Printf.sprintf "none after %d" !seen
  | exception Stop (i, s) -> Printf.sprintf "%d %s after %d" i s !seen

let escapes n =
  for i = 0 to n do
    if i = 2500 then failwith "escaped"
  done;
  "finished"

let out_of_bounds a n =
  let last = ref 0 in
  try
    for i = 0 to n do
      last := i + a.(i)
    done;
    !last
  with Invalid_argument _ -> - !last

let handled_inside n =
  let caught = ref 0 in
  for i = 1 to n do
    try if i mod 3 = 0 then raise Not_found with Not_found -> incr caught
  done;
  !caught

let nested n m =
  let total = ref 0 in
  for i = 1 to n do
    let row = ref 0 in
    let j = ref m in
    while !j > 0 do
      row := !row + (i land 3);
      if !row > 5000 then row := 0;
      decr j
    done;
    for k = m downto 1 do
      row := (!row + k) land 0xFFFF
    done;
    total := (!total + !row) land 0xFFFFF
  done;
  !total

let nested_exit n =
  let visited = ref 0 in
  let result =
    try
      for i = 0 to n do
        for j = 0 to n do
          incr visited;
          if i * j = 3_000_000 then raise (Stop (i, string_of_int j))
        done
      done;
      "none"
    with Stop (i, s) -> Printf.sprintf "%d %s" i s
  in
  (result, !visited)

let captured n k =
  let closures = ref [] in
  for i = 0 to n do
    if i mod 1000 = 999 then closures := (fun x -> (x * k) + i) :: !closures
  done;
  List.map (fun f -> f 2) !closures

let outer_value n =
  let s = id "xy" in
  for _ = 1 to n do
    print_string (id s)
  done;
  print_newline ()

let floats n =
  let x = ref 0. in
  for i = 1 to n do
    x := !x +. (float_of_int i *. 0.5)
  done;
  !x

let rec recursive depth n =
  let total = ref 0 in
  for i = 1 to n do
    total := (!total + i) land 0xFFFF
  done;
  while !total land 7 <> 0 do
    incr total
  done;
  if depth = 0 then !total else !total lxor recursive (depth - 1) n

let top = ref 0

let () =
  for i = 1 to 3500 do
    top := !top + (i land 1)
  done;
  while !top < 5000 do
    incr top
  done;
  Printf.printf "top %d\n" !top

let () =
  List.iter
    (fun n ->
      let down, steps = sum_down (id n) (id 1) in
      let i, tests = count_while (id n) in
      Printf.printf "%d: %d %d %d, %d %d, %d, %g\n" n (sum_up 1 (id n)) down
        steps i tests (handled_inside n) (floats n))
    [ -1; 0; 1; 2; 999; 1000; 1001; 1999; 2000; 2001; 5000 ];
  Printf.printf "%d %d\n"
    (sum_up (id (-1500)) (id 1499))
    (fst (sum_down (id 700) (id (-2300))));
  Printf.printf "%d %d\n" (collatz 27) (collatz 6171);
  let edge = 0x3FFF_FFFF in
  let highest = ref 0 and lowest = ref 0 in
  for i = id (edge - 2500) to id (edge - 1) do highest := i done;
  for i = id (-edge + 2500) downto id (-edge) do lowest := i done;
  Printf.printf "edges %d %d\n" !highest !lowest

let () =
  Printf.printf "%d %d %d\n"
    (find (fun i -> i = 0) 5000)
    (find (fun i -> i * 3 = 12_000) 5000)
    (find (fun _ -> false) 5000);
  List.iter
    (fun n -> print_endline (stop_at n 3000))
    [ 0; 999; 1000; 2999; 3000; 3001 ];
  List.iter
    (fun n -> print_endline (try escapes (id n) with Failure s -> s))
    [ 10; 2499; 2500; 9000 ];
  let a = Array.init 2100 (fun i -> i) in
  Printf.printf "%d %d\n" (out_of_bounds a 2099) (out_of_bounds a 2100);
  Printf.printf "%d\n" (nested 1200 1100);
  let result, visited = nested_exit 2100 in
  Printf.printf "%s after %d\n" result visited;
  List.iter (Printf.printf "%d ") (captured 3500 7);
  Printf.printf "\n%d\n" (recursive 20 1500);
  outer_value 3
