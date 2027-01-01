
let rec sum lst =
  match lst with
  | [] -> 0
  | hd :: tl -> hd + sum tl;;

let sum_tl lst =
  let rec loop lst acc = 
    match lst with
    | [] -> acc
    | hd :: tl -> loop tl (hd + acc) 
  in loop lst 0;;

open Core;;
let rec sum_if lst = 
  if List.is_empty lst then 0
  else (List.hd_exn lst) + (sum_if ( List.tl_exn lst));;

let plus_one_match x =
  match x with
  | 0 -> 1
  | 1 -> 2
  | 2 -> 3
  | 4 -> 5
  | 5 -> 6
  | _ -> x + 1;;

let plus_one_if x = 
  if      x = 0 then 1
  else if x = 1 then 2
  else if x = 2 then 3
  else if x = 3 then 4
  else if x = 4 then 5
  else if x = 5 then 6
  else x + 1;; 

#require "core_bench";;
open Core_bench;;

[Bench.Test.create ~name:"plus_one_match" (fun () -> plus_one_match 10);
  Bench.Test.create ~name:"plus_one_if" (fun () -> plus_one_if 10)]
|> Bench.bench;;

let numbers = List.range 0 1000 in
  [Bench.Test.create ~name:"sum_if" (fun () -> sum_if numbers);
    Bench.Test.create ~name:"sum" (fun () -> sum numbers);
    Bench.Test.create ~name:"sum_tl" (fun () -> sum_tl numbers)]
  |> Bench.bench;;