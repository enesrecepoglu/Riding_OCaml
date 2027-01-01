open Base
open Stdio

let max_width header rows =
    let length lst = List.map ~f:String.length lst in
      List.fold rows
        ~init:(length header)
        ~f:(fun acc rows ->
            List.map2_exn ~f:Int.max acc (length rows))

