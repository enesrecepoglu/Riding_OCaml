let () = print_endline "Hello, World!"

let rec fib i  =
  match i with
  | 0 -> 0
  | 1 -> 1
  | j -> fib (j - 1) + fib (j - 2)


let rec fib_func = function
  | 0 -> 0
  | 1 -> 1
  | j -> fib_func (j - 1) + fib_func (j - 2)


let rec fib i =
  match i with
  | (0 | 1) -> i
  | i -> fib (i - 1) + fib (i - 2)
(*or*)
let rec fib = function
  | (0 | 1) as i -> i
  | i -> fib (i - 1) + fib (i - 2)


let rec fib = function
    | i when i < 2 -> i
    | i -> fib (i - 1) + fib (i - 2)


let is_uppercase l = 
  match l with
  | 'A' ..'Z' -> true
  | l -> false;;
(*or*)
let is_uppercase = function
  'A'.. 'Z' -> true
  | _ -> false;;

let is_odd i = 
  match i mod 2 with
  | 0 -> false
  | _ -> true


(*
let _ as s = "abc" in s ^ "def";; -> evaluated to abcdef


(fun (1 | 2) as i -> i + 1) 2;;
*)

(*A -> C
  B -> A
  C -> D
  D -> B
*)
let encrypted_letter l = 
  match l with
  | 'A' -> 'C'
  | 'B' -> 'A'
  | 'C' -> 'D'
  | 'D' -> 'B'
  | _ -> raise (Invalid_argument "not_from_listed_letters")


let split s = 
  let rec spliting i lst = 
    if i < 0 then lst else spliting (i -1) (s.[i] :: lst) 
  in spliting (String.length s - 1) [];;
let encrypted_str str =
  let splitted = split str in
    let rec encrypt splitted lst =
      match splitted with
      | [] -> lst
      | hd :: tl -> 
        encrypt tl (encrypted_letter hd :: lst)
      in encrypt splitted [];;

let encrypted_str str =
  let splitted = split str in
  let rec encrypt splitted lst =
    match splitted with
    | [] -> List.rev lst
    | hd :: tl ->
      encrypt tl (encrypted_letter hd :: lst)
  in
  encrypt splitted []

let string_of_chars (chars : char list) : string =
  chars |> List.to_seq |> String.of_seq
let s = string_of_chars ['h'; 'e'; 'l'; 'l'; 'o']

let encrypted str1 str2 =
  string_of_chars (encrypted_str str1) = str2


let encrypted_letter l = 
  match l with
  | 'A' .. 'X' -> Char.chr ((Char.code l) + 2)
  | 'Y' -> 'A'
  | 'Z' -> 'B'
  | _ -> raise (Invalid_argument "not_from_listed_letters")

let t = 1, "Hello"
let x, y =  t
let fst (x,_) = x
let snd (_, y) = y

let triple = 1, "Hello", 2.7
let fst3 (x, _, _) = x;;
fst3 triple;;

(*A sily example for a tuple but it should be record*)
let jason = ("Jason", 6.25,"611-304-4252", 50.0)
let name_of_entry (name, _, _, _) = name

let rec mem lst x =
  match lst with
  | [] -> false
  | hd :: tl -> hd = x || mem tl x

let rec map func lst = 
  match lst with
  | [] -> []
  | hd :: tl -> func hd :: map func tl;;

map (fun x -> (x mod 2) = 0) [1;2;3;4;5;6]

(** [get_value key1 lst] memics the dict function to get associated value with a key.
    It takes 2 arguments: 
    [key1] which we want to find its value.
    [lst] list of tuples *)
let rec get_value key1 lst = 
  match lst with
  | [] -> raise Not_found
  | (key2, value) :: tl -> 
    if key1 = key2 then value
    else get_value key1 tl