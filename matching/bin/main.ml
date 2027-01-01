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

let entry = [("name","Jason");
              ("height","6'3''")]

let rev_lst lst = 
  let rec rev acc lst = 
    match lst with
    | [] -> acc
    | hd :: tl -> rev (hd :: acc) tl (*passing lst in this call is big fault and causing a crash*)
  in rev [] lst




let rec rev acc lst = 
    match lst with
    | [] -> acc
    | hd :: tl -> rev (hd :: acc) tl

let rec rev_map func acc lst =
  match lst with
  | [] -> acc
  | hd :: tl -> rev_map func ((func hd) :: acc) tl

let map func lst = rev [] (rev_map func [] lst)
let f(x, y, z, w) = x + w

(*
let f [x; y] [z; w] = [x; z]*)

let rec find_salary name lst =
  match lst with
  | [] -> raise Not_found
  | (hd_name, phone, salary) :: tl ->
    if hd_name = name then salary
    else find_salary name tl 

let db = 
  ["John","x3456", 50.1; 
    "Jane","x1234",107.3;
    "Joan", "unlisted", 12.7]

let rec select salary lst return_lst =
  match lst with
  | [] -> return_lst
  | (name, phone, hd_salary) :: tl ->
    if hd_salary < salary then select salary lst ((name, phone, hd_salary) :: return_lst)
    else select salary tl return_lst;;

let select predic lst =
  let rec loop acc lst = 
    match lst with
    | [] -> acc
    | hd :: tl -> 
      if predic hd then loop (hd :: acc) tl
      else loop acc tl
    in loop [] lst

let rec evens lst =
  match lst with
  | [] -> [] (*-> nil case*)
  | _ :: [] -> [] (*1 element case*)
  | _ :: x :: tl -> x :: evens tl

let count_true lst =
  let rec loop acc lst = 
    match lst with
    | [] -> acc
    | hd :: tl -> 
      if hd = true then 1 + loop acc tl
      else loop acc tl
    in loop 0 lst

(*tail recursion version*)
let count_true lst =
  let rec loop acc lst = 
    match lst with
    | [] -> acc
    | hd :: tl -> 
      if hd = true then loop (1 + acc) tl
      else loop acc tl
    in loop 0 lst

let reverse lst =
  let rec loop aux lst =  
    match lst with
    | [] -> aux
    | hd :: tl -> loop (hd :: aux) tl
  in loop [] lst

let palindrome list = 
  (rev_lst list) = list


let drop_last lst =
  let rec loop aux lst = 
    match lst with
    | [] -> aux
    | [x] -> [] (*case of last element*)
    | hd :: tl -> hd :: loop aux tl
  in loop [] lst 
(*tail recursive*)
let drop_last lst =
  let rec loop aux lst = 
    match lst with
    | [] -> aux
    | [x] -> [] (*case of last element*)
    | hd :: tl -> loop (hd :: aux) tl
  in loop [] lst 

let rec member elem lst =
  match lst with
  | [] -> false
  | hd :: tl -> 
    if hd = elem then true
    else member elem tl
  



let rec make_set lst =
    match lst with
    | [] -> []
    | hd :: tl ->
      if member hd tl then make_set tl
      else hd :: make_set tl

(*tail recursion but gives reversed output*)
let make_set lst =
  let rec loop aux lst = 
    match lst with
    | [] -> aux
    | hd :: tl ->
      if member hd aux then loop aux tl
      else loop (hd :: aux) tl
    in loop [] lst



let rec drop_value lst to_drop = 
  match lst with
  | [] -> []
  | hd :: tl ->
    let new_tl = drop_value tl to_drop in
    if hd = to_drop then new_tl else hd :: new_tl;;

let drop_value lst to_drop = 
  let rec loop lst acc = 
    match lst with
    | [] -> List.rev acc
    | hd :: tl ->
      if hd = to_drop then loop tl acc 
      else loop tl (hd :: acc)
    in loop lst []

