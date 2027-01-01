type time = int  * int * string

let t : time = (10, 10, "am")

type point = float * float

let p : point = (3., 4.14)

(*variants have "or meaning" for example TNormal or TFire or TWater *)
type ptype = TNormal | TFire | TWater

(*but records have "and meaning" for example name field and hp field and ptype field *)
type mon = {
    name : string;
    hp : int;
    ptype : ptype;
}

let cham = {
    name = "Chamander";
    hp = 39;
    ptype = TFire}
(*
match cham with
    {name = n; hp = h; ptype = t} -> h

match cham with
    {name; hp; ptype} -> hp;;
*)

(*Stack data type from type alpha 'a*)
type 'a stack = {
    lst : 'a list;
}

let empty = {lst = []}


let push stk elem = {lst = elem :: stk.lst}
let pop stk = 
    match stk.lst with 
    | [] -> None
    | hd :: tl -> Some (hd, {lst = tl})
