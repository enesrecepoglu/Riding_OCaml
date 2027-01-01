let () = print_endline "Hello, World!"
let _ = print_endline "Hello from calc"
let x = 2;;
x = 1;;(*Notice in output x is still 2*)
let x = 1;; (*x will be 1 not 2. it seems 
like variable can mutate but it's not 
it's just nested scopes as following:
let x = 2 in
  (let x = 1 in x)
  so since we stop substitute x = 2 in inner scope
  because it's already substituted as 1. So we 
  ignored 2 totally.
  consider reallocating for x *)
let _ = print_endline (string_of_int x);;
let m y = y + 1;;
(*requires: [n >= 0]*)
let rec fac n = 
  if n = 0 then 1
  else n * fac( n - 1);;
let _ = print_endline (string_of_int (fac 5));;
let rec pow x y =
  if y = 0 then 1
  else x * pow x (y - 1);;

let _ = 
  print_string "Power of 2 raised to 2 is ";
  print_endline (string_of_int (pow 2 3))

let rec even n = 
  n = 0 || odd ( n - 1)
  and odd n = 
    n <> 0 && even (n  - 1);;


print_endline (string_of_bool (even 11));;

let print (x : 'a) =  x;;
print 3;;
let rec fib n =
  if n = 1 then 1
  else if n = 0 then 0 
  else ((fib ( n - 1 )) + (fib ( n - 2)));;

let rec fib_t n a b = 
  if n = 1 then b
  else if n = 0 then a
  else fib_t (n -1) b (a+b);;
  
let fib_tr n = fib_t n 0 1;;
print_endline @@ string_of_int @@ (fib_tr 4);;

(** [sum lst] is the sum of the elements of [lst].*)
let rec sum (lst : int list) : int = 3;;
print_endline "----"

let rec gcd a b = 
  let r = a mod b in
  if r = 0 then b
  else gcd b r;;

let x = 7 in 
  let y = 
    let x = 2 in 
    x + 1
in x + y;;