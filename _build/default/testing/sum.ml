(*let sum lst = 
 let rec sum_tl lst acc =
  match lst with
  | [] -> acc
  | hd :: tl -> sum_tl tl (acc + hd)
 in sum_tl lst 0 *)

let rec sum lst = 
  match lst with
  | [] -> 1
  | hd :: tl -> hd + sum tl 