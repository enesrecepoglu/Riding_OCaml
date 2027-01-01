let x = 
  match not true with
  | true -> "Nope"
  | false -> "yep"

let y = 
  match 42 with 
  | foo -> foo  (*it's like match 42 with any value*)

let z = 
  match [] with
  | [] -> "empty"
  | _ -> "not empty"

let z = 
  match [1;2] with
  | [] -> "empty"
  | _ -> "not empty"

let teams =
  match ["Tottenham"; "Hotspur"] with
  | [] -> "list is empty"
  | "Tottenham" :: _ -> "My favourite Team"
  | _ :: _ -> "Not my favourite Team"



let empty lst =
  match lst with
  | [] -> true
  | hd :: tl -> false 

let empty lst =
  match lst with
  | [] -> true
  | _ -> false 

let rec sum lst =
  match lst with
  | [] -> 0
  | hd :: tl -> hd + sum tl 

let sum_tl lst = 
  let rec sum_rec lst acc = 
    match lst with
    | [] -> acc
    | hd :: tl -> sum_rec tl (acc+hd)
  in sum_rec lst 0 

let rec length lst =
  match lst with
  | [] -> 0
  | hd :: tl -> 1 + length tl
(*tail recursion version*)
let length lst =
  let rec len_tl lst acc = 
    match lst with
    | [] -> acc
    | hd :: tl -> len_tl tl (acc+1)
  in len_tl lst 0 

let rec append lst1 lst2 = 
  match lst1 with 
  | [] -> lst2
  | hd :: tl -> hd :: (append tl lst2) 


let reverse lst = 
  let rec reverse_tl lst rev_lst =
    match lst with
    | [] -> rev_lst
    | hd :: tl -> reverse_tl tl (hd :: rev_lst)
  in reverse_tl lst [] 


let rev_append lst1 lst2 = 
  let rec append_tl lst1 lst2 =
    match lst1 with
    | [] -> lst2
    | hd :: tl -> append_tl tl (hd :: lst2)
  in append_tl lst1 lst2

let append lst1 lst2 =
                              (*[1;2;3]  []*)
  let reversed_lst1 = rev_append lst1 [] in
  rev_append reversed_lst1 lst2 
             (*[3;2;1]    [4;5;6]*)

       (*lst1   lst2*)
(*append [1;2;3] [4;5;6]*)

let bad_empty lst = 
  match lst with
  | [] -> true 
  | _ -> false

let rec map lst =
  match lst with
  | [] -> []
  | hd :: tl -> string_of_int hd :: map tl