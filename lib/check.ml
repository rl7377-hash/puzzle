(* Checking a puzzle before it is translated *)

(* a bad puzzle is rejected with a message, never guessed.
   this runs BEFORE translate, so translate can assume names exist,
   values are unique, and there is at most one ordered group *)

open Syntax

exception Bad_puzzle of string
let reject (msg : string) = raise (Bad_puzzle msg)


(* Helpers *)
(* same as in translate.ml *)
let ordered_group (p : puzzle) : name =
  let rec go (decls : decl list) =
    match decls with
    | [] -> reject ("no group is declared in order, but an ordered clue is used")
    | Group (k, _, true) :: _ -> k
    | _ :: rest -> go rest
  in
  go p.decls

(* all groups as (group_name, members, ordered) *)
let rec groups (decls : decl list) : (name * name list * bool) list =
  match decls with
  | [] -> []
  | Group (g, ms, ordered) :: rest -> (g, ms, ordered) :: groups rest
  | _ :: rest -> groups rest

(* is group_name declared? *)
let is_group (p : puzzle) (group_name : name) : bool =
  List.exists (fun (g, _, _) -> g = group_name) (groups p.decls)

(* has_var p x group_name == true  if x gets a value from group_name,
   i.e. there is an  Each (owner, group_name, _)  with x a member of owner *)
let has_var (p : puzzle) (x : name) (group_name : name) : bool =
  List.exists
    (fun d ->
       match d with
       | Each (owner, value_group, _) ->
           value_group = group_name && List.mem x (Translate.members p owner)
       | _ -> false)
    p.decls

(* every name appearing in any group, with repeats *)
let all_names (p : puzzle) : name list =
  List.concat_map (fun (_, ms, _) -> ms) (groups p.decls)

(* the group a value belongs to, if any: group_of p "3" == Some "places" *)
let group_of (p : puzzle) (v : name) : name option =
  match List.find_opt (fun (_, ms, _) -> List.mem v ms) (groups p.decls) with
  | Some (g, _, _) -> Some g
  | None -> None


(* Declarations *)

let check_decls (p : puzzle) : unit =
  (*reject if duplicate names*)
  let decls = p.decls in
  let rec has_duplicate (l: name list) : name option =
    match l with
    | [] -> None
    | hd :: tl -> if List.mem hd tl then Some hd else has_duplicate tl
  in
  (match has_duplicate (all_names p) with
    | Some x -> reject ("name used twice: " ^ x)
    | None -> ());
  (*reject if more than one group is ordered*)
  let rec number_ordered (l: (name * name list * bool) list) (n: int) : (int)=
  match l with
    | [] -> n
    | (_, _, ordered) :: tl -> 
      if (ordered) then number_ordered tl (n + 1)
      else number_ordered tl (n) in 
      if number_ordered (groups decls) 0 > 1 then reject ("multiple ordered groups");

  let ec_check (d: decl) : unit =
  match d with
  | Group (_, _,_) -> ()
  | Each (x, y, _) -> if not (is_group p x) then reject ("unknown group: " ^ x); 
  if not (is_group p y) then reject ("unknown group:" ^ y)
  | Capacity (x, _, y) -> if not (is_group p x) then reject ("unknown group: " ^ x); 
  if not (is_group p y) then reject ("unknown group:" ^ y) in
  List.iter (ec_check) (decls)


(* Clues and questions *)
(* reject if the name in the clue is not specified in the declarations *)
let rec check_clue (p : puzzle) (c : clue) : unit =
  match c with
  (*1 group_var, 1 value, check if value v exists, check if var x gets a value from v's group*)
  | Has (x, v) ->
      (match group_of p v with
       | None -> reject ("unknown value: " ^ v)
       | Some g ->
           if not (has_var p x g) then
             reject (x ^ " does not get a value from " ^ g))
  (*2 group_vars*)
  (*check if both group_vars get a value from the ordered group*)
  | Before (x, y) -> 
    (match (has_var p x (ordered_group p), has_var p y (ordered_group p)) with
       | false, _ -> reject ("unknown value: " ^ x)
       | _, false -> reject ("unknown value: " ^ y)
       | true, true -> ())
      (* there must be an ordered group g, and both x and y get a value from g *)
  | NextTo (x, y) -> 
    (match (has_var p x (ordered_group p), has_var p y (ordered_group p)) with
       | false, _ -> reject ("unknown value: " ^ x)
       | _, false -> reject ("unknown value: " ^ y)
       | true, true -> ())   
      (* same as Before *)
  | Same (x, y, group_name) -> 
    (match (has_var p x (group_name), has_var p y (group_name)) with
       | false, _ -> reject ("unknown value: " ^ x)
       | _, false -> reject ("unknown value: " ^ y)
       | true, true -> ())  
      (* group_name declared, x and y both get a value from it *)
  | Not s -> check_clue p s
  | And (s, t) | Or (s, t) | If (s, t) -> check_clue p (s); check_clue p (t)
      (* recurse; one case covers all three (or-pattern) *)

let rec check_question (p : puzzle) (q : question) : unit =
  match q with
    | Exists | Unique | Answer -> ()
    | Can s -> check_clue p s
    | Must s -> check_clue p s
    | Assume (x, q2) -> check_clue p x; check_question p q2 
  (* Exists, Unique, Answer: nothing to check
     Can s, Must s: check the clue
     Assume (x, q2): check x and q2 *)


(* The whole puzzle *)

let check_puzzle (p : puzzle) : unit =
  check_decls p;
  List.iter (check_clue p) p.clues;
  List.iter (check_question p) p.qs
