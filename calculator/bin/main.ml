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

let rec power x y acc =
  if y = 0 then acc
  else power x (y - 1) (acc * x);;

let pow_tr x y = power x y 1;;
let ( ** ) x i = pow_tr x i;;

let sum_tr n m = 
  let rec sum n m acc  =
  if n > m then acc
  else sum (n+1) m (n+acc) 
  in
  sum n m 0;;


let rec sum n m =
  if n > m then 0
  else n + sum (n + 1) m


let gcd a b = 
  let r = a mod b in 
  if r = 0 then b 
  else gcd b r;;

(*
Source - https://stackoverflow.com/a/13709543
Posted by asm, modified by community. See post 'Timeline' for change history
Retrieved 2026-12-22, License - CC BY-SA 3.0
*)

let empty (_ : string) : int = 0
let add d k v = 
  fun k' -> if k = k' then v else d k'

let dict1 = add empty "x" 1;;
let dict2 = add dict1 "y" 1;;
let dict3 = add dict1 "x" 3;;
let dict4 = add dict1 "y" 4;;














let empty ( _ :string) : int = 0;;
let add dict key value =
  fun key' -> 
    if key' = key then value
    else dict key


let find (dict: string -> int) key = dict key;;

let isvowel (c: char) = 
  c = 'a' || c = 'e' || c = 'i' || c = 'o' || c = 'u';;

let addtoten a b = 
  a + b = 10;;

let sum_if_true func first second = 
  (if func first then first else 0) +
  (if func second then second else 0);;

let even x = 
  x mod 2 = 0;; 
  (*% is valid in Base, if u using stdlib
    use mod *)

let my_favorite_language languages =
  match languages with
  | first :: the_rest -> first
  | [] -> "Ocaml" (* liek defualt case*);;

let rec sum lst = 
  match lst with 
  | [] -> 0
  | hd :: tl -> hd + sum tl;;

let rec index lst elem fi =
  match lst with
  | [] -> -1
  | hd :: tl ->
    if hd = elem then fi
    else index tl elem (fi+1);;
let my_index lst elem = index lst elem 0;;



let index lst elem =
  let rec loop i = function
    | [] -> -1
    | hd :: tl ->
      if hd = elem then i
      else loop (i + 1) tl
  in
  loop 0 lst

let sum_tl lst =
  let rec sum_tr lst foo =
    match lst with
    | [] -> foo
    | hd :: tl -> sum_tr tl (foo+hd)
  in 
  sum_tr lst 0;;


let rec remove_sequential_duplicates list = 
  match list with
  | [] -> []
  | first :: second :: tl ->
    if first = second then
      remove_sequential_duplicates (second :: tl)
    else first :: remove_sequential_duplicates (second :: tl);;

let rec remove_sequential_duplicates list = 
  match list with
  | [] -> []
  | [x] -> [x]
  | first :: second :: tl ->
    if first = second then
      remove_sequential_duplicates (second :: tl)
    else first :: remove_sequential_duplicates (second :: tl);; 

let divide x y = 
  if y = 0 then None else Some (x / y);


(*open Base;;*)
let downcase_extension filename = 
  match String.rsplit2 filename ~on:'.' with
  | None -> filename
  | Some (base, ext) -> 
    base ^ "." ^ String.lowercase_ascii ext;;

type point2d = {x : float; y : float};;

let numbers = [|1; 2; 3; 4|];;
numbers.(2) <- 4;;



let languages = "OCaml,Perl,C++,C";;
let dashed_languages = 
  let languages_list = String.split languages ~on:',' in
  String.concat ~sep:"-" languages_list;;


let area_of_ring inner_radius outer_radius = 
  let pi = Float.pi in 
  let area_of_circle r =  pi *. r *. r in
  area_of_circle outer_radius -. area_of_circle inner_radius;;

let (ints, strings) = List.unzip [(1,"one"); (2, "two"); (3, "three")];;

open Base;;
let upcase_first_entry line = 
  let (first :: rest) = String.split ~on:',' line in
  String.concat ~sep:"," (String.uppercase first :: rest);;

(*updated version of upcase_first_entry*)

let upcase_first_entry line = 
  match String.split ~on:',' line with
  | [] -> assert false (*String.split returns at least one element*)
  | first :: rest -> String.concat ~sep:"," (String.uppercase first :: rest);;

let transforms = [String.uppercase_ascii; String.lowercase_ascii];;
List.map transforms (fun f -> f "Hello, World");

let rec find_first_repeat list : 'a option = 
  match a' with 
  | [] | [_] -> None
  | x :: y :: tl ->
    if x = y then Some x else find_first_repeat (y :: tl)

let rec is_even x = 
  if x = 0 then true else is_odd( x - 1)
and is_odd x = 
  if x = 0 then false else is_even ( x - 1);;

List.map is_even [1;0;20;2;3;5;7];;

List.map ((+) 3) [1;4;5;6];;


open Stdio;;
let path = "/usr/bin/:/usr/local/bin:/sbin:/usr/bin";;
String.split ~on:':' path
|> List.dedup_and_sort ~compare:String.compare
|> List.iter ~f:print_endline;;

let split_path = String.split ~on:':' path in
let deduped_path = List.dedup_and_sort ~compare:String.compare split_path in
List.iter ~f:print_endline deduped_path;;

let some_or_zero = function 
  | Some x -> x
  | None -> 0 ;;
  (*function has a built-in pattern matching 
    for arguments so there's no need to pass argument 
    if we use function keyword*)

List.map some_or_zero [Some 3; None; Some 4];;

(*equivalant to the function version*)
let some_or_zero num_opt = 
  match num_opt with
  | Some x -> x
  | None -> 0;;



let some_or_default defualt = function
  | Some x -> x 
  | None -> defualt;;

some_or_default 3 (Some 6);; (*output 6 because there's Some matching,
                             if there's any Some argu. default will be printed*)

List.map (some_or_default 100) [Some 3; None; Some 4];;

let concat ?sep x y =
  let sep = match sep with
    | None -> ""
    | Some s -> s in x ^ sep ^ y;;

let rec list_print (lst: 'a list) =
  match lst with
  | [] -> ()
  | hd :: tl -> 
    print_endline hd;
    list_print tl;;
let rec list_print printf lst =
  match lst with 
  (*we can replace it with print_endline "---" to seperate lists because both return () unit value*)
  | [] -> () 
  | hd :: tl ->
    printf hd;
    list_print printf tl;;

let printing_int_list lst = 
  list_print (fun x -> print_endline (string_of_int x)) lst;;