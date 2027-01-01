type time = int  * int * string

let t : time = (10, 10, "am")

type point = float * float

let p : point = (3., 4.14)

type ptype = TNormal | TFire | TWater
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
type 'a stack = {
    lst : 'a list;
}

let empty = {lst = []}


let push stk elem = {lst = elem :: stk.lst}
let pop stk = 
    match stk.lst with 
    | [] -> None
    | hd :: tl -> Some (hd, {lst = tl})