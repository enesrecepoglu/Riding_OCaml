open Core
open Core_bench

let rec sum = function
  | [] -> 0
  | hd :: tl -> hd + sum tl

let rec sum_loop lst acc =
  match lst with
  | [] -> acc
  | hd :: tl -> sum_loop tl (hd + acc)

let sum_tl lst = sum_loop lst 0

let rec sum_if lst =
  if List.is_empty lst then 0
  else List.hd_exn lst + sum_if (List.tl_exn lst)

let plus_one_match x =
  match x with
  | 0 -> 1
  | 1 -> 2
  | 2 -> 3
  | 4 -> 5
  | 5 -> 6
  | _ -> x + 1

let plus_one_if x =
  if x = 0 then 1
  else if x = 1 then 2
  else if x = 2 then 3
  else if x = 3 then 4
  else if x = 4 then 5
  else if x = 5 then 6
  else x + 1

let () =
  let numbers = List.range 0 1000 in
  Command_unix.run
    (Bench.make_command
       [ Bench.Test.create ~name:"plus_one_match" (fun () -> plus_one_match 10)
       ; Bench.Test.create ~name:"plus_one_if" (fun () -> plus_one_if 10)
       ; Bench.Test.create ~name:"sum_if" (fun () -> sum_if numbers)
       ; Bench.Test.create ~name:"sum" (fun () -> sum numbers)
       ; Bench.Test.create ~name:"sum_tl" (fun () -> sum_tl numbers)
       ])
