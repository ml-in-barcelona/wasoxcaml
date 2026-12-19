type t = { mutable x : float#; id : int }
let value = { x = #1.25; id = arg () }
let read v = print_float (box v.x); print_int v.id
let change () = value.x <- #9.5
