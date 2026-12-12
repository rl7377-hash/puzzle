(*******************************)
(* Puzzle AST -> Z3 formulas   *)
(*******************************)

(* Encoding
   - "Each runners has a different places" gives every runner x one Z3 int
     variable, named x_places (A_places, B_places, ...)
   - a value is stored as its position in its group, counting from 1
     ("1" -> 1 for places, "Red" -> 1 and "Blue" -> 2 for teams)
   - Z3 identifies variables by name, so var "A" "places" always gives back
     the same variable. that's why there is no env here, unlike A4 *)

open Syntax
open Formula
(* careful: Formula shadows OCaml's not, inside this file not builds a formula *)


(******************************)
(* Looking things up in decls *)
(******************************)

(* find_group decls group_name == Some (members, ordered)
     if decls contains Group (group_name, members, ordered)
   find_group decls group_name == None
     otherwise *)
let rec find_group (decls : decl list) (group_name : name) : (name list * bool) option =
  match decls with
  | [] -> None
  | Group (k, ms, ordered) :: rest ->
      if k = group_name then Some (ms, ordered) else find_group rest group_name
  | _ :: rest -> find_group rest group_name

(* members p "runners" == ["A"; "B"; "C"; "D"; "E"; "F"] *)
let members (p : puzzle) (group_name : name) : name list =
  match find_group p.decls group_name with
  | Some (ms, _) -> ms
  | None -> failwith ("unknown group: " ^ group_name)

(* position v ms 1 == Some i  if v is the i-th element of ms (counting from 1)
   position v ms 1 == None    if v is not in ms *)
let rec position (v : name) (ms : name list) (i : int) : int option =
  match ms with
  | [] -> None
  | m :: rest -> if m = v then Some i else position v rest (i + 1)

(* value_info p v == (group_name, i)  where v is the i-th member of group_name
   value_info p "3" == ("places", 3)
   value names are unique across groups, so the first match is the only one *)
let value_info (p : puzzle) (v : name) : name * int =
  let rec go (decls : decl list) =
    match decls with
    | [] -> failwith ("unknown value: " ^ v)
    | Group (k, ms, _) :: rest ->
        (match position v ms 1 with
         | Some i -> (k, i)
         | None -> go rest)
    | _ :: rest -> go rest
  in
  go p.decls

(* the one group declared "in order", Before and NextTo compare positions in it *)
let ordered_group (p : puzzle) : name =
  let rec go (decls : decl list) =
    match decls with
    | [] -> failwith "no group is declared in order"
    | Group (k, _, true) :: _ -> k
    | _ :: rest -> go rest
  in
  go p.decls

(* x's Z3 variable for group_name, var "A" "places" == A_places *)
let var (x : name) (group_name : name) : integer = int_const (x ^ "_" ^ group_name)

(* every unordered pair, pairs [a; b; c] == [(a, b); (a, c); (b, c)]
   used for "different": each pair of owners gets a not-equal constraint *)
let rec pairs (l : 'a list) : ('a * 'a) list =
  match l with
  | [] -> []
  | x :: rest -> List.map (fun y -> (x, y)) rest @ pairs rest


(**************************************)
(* Declarations -> base constraints   *)
(**************************************)

(* a Group alone creates nothing, Each and Capacity are where the constraints come from *)
let translate_decl (p : puzzle) (d : decl) : formula list =
  match d with
  | Group _ -> []
  | Each (owner_group, value_group, different) ->
      failwith "todo: Each"
      (* 1. range: for every x in members p owner_group,
              int 1 <=. var x value_group   and   var x value_group <=. int n
            where n is the number of members of value_group
         2. if different: for every (x, y) in pairs (members p owner_group),
              not (var x value_group =. var y value_group)
         return all of them in one list (List.map / List.concat_map / @) *)
  | Capacity (value_group, n, owner_group) ->
      failwith "todo: Capacity (later, needs a counting helper in formula.ml)"


(**************************)
(* Clues -> formulas      *)
(**************************)

(* one case per keyword. the connectives (Not, And, Or, If) recurse on their
   sub-clues first, same shape as Op (e1, op, e2) in A4's eval_exp *)
let rec translate_clue (p : puzzle) (c : clue) : formula =
  match c with
  | Has (x, v) ->
      (* worked example: "F has 1" -> F_places = 1 *)
      let (group_name, i) = value_info p v in
      var x group_name =. int i
  | Before (x, y) -> failwith "todo: Before"
      (* x's position in the ordered group is smaller than y's *)
  | NextTo (x, y) -> failwith "todo: NextTo"
      (* positions differ by exactly one: x = y + 1 or y = x + 1 *)
  | Same (x, y, group_name) -> failwith "todo: Same"
      (* x and y got the same value from group_name *)
  | Not s -> failwith "todo: Not"
  | And (s, t) -> failwith "todo: And"
  | Or (s, t) -> failwith "todo: Or"
  | If (s, t) -> failwith "todo: If"


(**********************************************)
(* The whole puzzle: F = declarations /\ clues *)
(**********************************************)

let base (p : puzzle) : formula list =
  List.concat_map (translate_decl p) p.decls @ List.map (translate_clue p) p.clues
