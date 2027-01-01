open Base
open Stdio


let max_widths header rows =
  let lengths l = List.map ~f:String.length l in
  List.fold rows ~init:(lengths header) ~f:(fun acc row ->
    List.map2_exn ~f:Int.max acc (lengths row))

let render_separator widths =
  let pieces = List.map widths ~f:(fun w -> String.make w '-') in
  "|-" ^ String.concat ~sep:"-+-" pieces ^ "-|"

let pad s length =
  s ^ String.make (length - String.length s) ' '

let render_row row widths =
  let padded = List.map2_exn row widths ~f:pad in
  "| " ^ String.concat ~sep:" | " padded ^ " |"

let render_table header rows =
  let widths = max_widths header rows in
  String.concat ~sep:"\n"
    (render_row header widths
     :: render_separator widths
     :: List.map rows ~f:(fun row -> render_row row widths))

let () = 
  Stdio.print_endline
    (render_table
    ["language";"architect";"first release"]
    [
      ["Lisp";"John McCarthy"; "1958"] ;
      ["C";"Dennis Ritchie"; "1969"] ;
      ["ML";"Robin Milner"; "1973"] ;
      ["OCaml";"Xavier Leroy"; "1996"] ;
    ])

(*
  [["Lisp";"John McCarthy"; "1958"] ;
      ["C";"Dennis Ritchie"; "1969"] ;
      ["ML";"Robin Milner"; "1973"] ;
      ["OCaml";"Xavier Leroy"; "1996"]]

*)    
let first lst = 
  match lst with
  | [] -> None
  | x :: _ -> Some x
let max lst =
  let rec loop lst current_max =
    match lst with
    | [] -> current_max
    | hd :: tl ->
      if hd > current_max then loop tl hd
      else loop tl current_max
    in 
    match lst with
      | [] -> None
      | x :: _ -> Some (loop lst x)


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

let max_widths header rows =
   let length lst = List.map ~f:String.length lst in
   List.fold rows
    ~init: (length header)
    ~f: (fun acc row ->
        List.map2_exn ~f:Int.max acc (length row));;




let extensions filenames = 
  List.filter_map filenames ~f:(
    fun fname ->
      match String.rsplit2 ~on:'.' fname with
      | None | Some ("",_) | Some (_,"") -> None
      | Some (_, ext) -> Some ext)
  |> List.dedup_and_sort ~compare:String.compare


  (**Notice that since we're using [Base], we can use [%] instead of [mod]
  but if we don't use [Base], we have to use [mod]. 
    [find] return first occurence of the predicate or the function in the [list] *)
let first_even = List.find ~f:(fun x -> x % 2 = 0) [1;6;4;9;10];;

(**[List.filter] is similar to [find], It takes a [predicate] or [function] to test  
  and [list] to test against. It [tests] or [filters] the list against the predicate and return
  a [list] *)
let filtered_list = List.filter ~f:(fun x -> x % 2 = 0) [1;6;4;9;10];;


(**[List.partition_tf] in [Base] is same as [List.partition] in stdlib.
  It takes a predicate and list but return [2 lists], 
  the [1st.list] of element for which predicate was [true] and
  the [2nd.list] of element for which predicate was [false]. So it partitions
  the list into 2 lists :)
*)
let partitioned_list = List.partition_tf ~f:(fun x -> x % 2 = 0) [1;6;4;9;10]

let is_ocaml_source filename = 
  match String.rsplit2 filename ~on:'.' with
  | Some (_,("ml" | "mli")) -> true
  | _ -> false

let (ml_files, other_files) = 
      List.partition_tf ["foo.c";"bar.mli";"baz.mli";"mo.py"] 
        ~f:is_ocaml_source

let rec remove_sequential_duplicates lst =
  match lst with 
  | [] -> []
  | [x] -> [x]
  | frst :: sec :: tl ->
    if frst = sec then remove_sequential_duplicates (sec :: tl)
    else frst :: remove_sequential_duplicates (sec :: tl)