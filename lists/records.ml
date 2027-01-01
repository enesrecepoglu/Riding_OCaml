
type student = {
  name : string;
  year : int;
}
let rbg = {
  name  = "Omar Marmoush";
  year = 1999;
}

let name_with_year std = 
  match std with
  | {name; year} -> name ^ " " ^ "who was born in " ^ string_of_int year;;