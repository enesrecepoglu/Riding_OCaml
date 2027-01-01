open Base
open Stdio

(*let reverse_lst = 
  List.fold ~init:[] ~f:(fun acc hd -> hd :: acc) [1;2;3;4];;*)

let list = List.map ~f:String.length ["Hello";"world"]
(*How List.map2_exn works?
  It takes 2 lists and function then It pairs up the i-th element of the 1st. list with the i-th element of the 2nd list, 
  applies ~f to each pair
*)

(*It will apply Int.max function for each pair of elements at i-th index. it will produce
similar behevior for the following line: 

      [Int.max 1 3; Int.max 2 2;Int.max 3 1] -> which is valid syntax in OCaml btw.*)                                       
let mp_lst = List.map2_exn ~f:Int.max [1;2;3] [3;2;1]


                        (*it sums [1 + 3; 2 + 2; 3 + 1 ]*)
let sum_by_index = List.map2_exn ~f: (+) [1;2;3] [3;2;1]



let max_width header rows =
    let length lst = List.map ~f:String.length lst in
      List.fold rows
        ~init:(length header)
        ~f:(fun acc rows ->
            List.map2_exn ~f:Int.max acc (length rows))
(*String.make makes [n] sequences of chars. so it takes [n] and [c]*)
let render_separator widths =
  let pieces = List.map widths
      ~f:(fun w -> String.make w '-')
  in
  "|-" ^ String.concat ~sep:"-+-" pieces ^ "-|"

let pad str length = 
  str ^ String.make (length - String.length str) ' '

let render_row row widths = 
  let padded =  List.map2_exn row widths ~f:pad in
  "| " ^ String.concat ~sep:" | " padded ^ " |"


let render_table header rows = 
  let widths = max_width header rows in
  String.concat ~sep:"\n"
    (render_row header widths 
      :: render_separator widths 
      :: List.map rows ~f:(fun row -> render_row row widths));;