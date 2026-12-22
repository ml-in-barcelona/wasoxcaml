let[@inline never] adder (k : float#) = fun (acc : float r) (v : float) -> acc.c <- acc.c +. v *. box k
let[@inline never] scaler (k : int) = fun x -> x * k
