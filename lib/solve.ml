(* Questions -> Z3 checks -> answers *)

(* F = base p, the declaration and clue formulas from translate.ml.
   every question is answered with one or two calls to check:
     check fs == Satisfiable m   some table makes all of fs true, m is that table
     check fs == Unsatisfiable   no table does *)

open Syntax
open Formula
open Translate

(* an answer table: who got which value, e.g. [("A", "places", "2"); ...] *)
type table = (name * name * name) list

(* every question gets a yes/no plus example tables:
     Exists / Answer : the table found (if any)
     Can             : a table where S holds (if yes)
     Must            : a counterexample table where S fails (if no)
     Unique          : two different tables (if no) *)
type answer = { yes : bool; examples : table list }


(* Reading a Z3 model back into a table *)

(* all the variables of the puzzle, as (thing, value_group) pairs,
   one per owner of every Each declaration *)
let all_vars (p : puzzle) : (name * name) list =
  let rec go (decls : decl list) =
    match decls with
    | [] -> []
    | Each (owner_group, value_group, _) :: rest ->
        List.map (fun x -> (x, value_group)) (members p owner_group) @ go rest
    | _ :: rest -> go rest
  in
  go p.decls

(* the position Z3 chose for x in value_group, e.g. 2 *)
let value_at (m : model) (x : name) (value_group : name) : int =
  match value_of_int m (var x value_group) with
  | Some i -> i
  | None -> failwith ("no value for " ^ x)

(* the model as a table, positions turned back into names: 2 -> "2", 1 -> "Red" *)
let table_of_model (p : puzzle) (m : model) : table =
  List.map
    (fun (x, value_group) ->
       let i = value_at m x value_group in
       (x, value_group, List.nth (members p value_group) (i - 1)))
    (all_vars p)

(* stop if Z3 gives up, which shouldn't happen for finite puzzles *)
let unknown () = failwith "Z3 returned unknown"


(* Answering *)

(* block p m: the formula "not this exact table".
   true for every table except the one in m. used by Unique to ask
   "is there a SECOND answer?" *)
let block (p : puzzle) (m : model) : formula =
  let m_constraints =
    List.map (fun (x, value_group) -> var x value_group =. int (value_at m x value_group))
      (all_vars p) in 
    not (ands m_constraints)
  (* for every (x, value_group) in all_vars p:
  add the constraint that:
       var x value_group =. int (value_at m x value_group)
     ands them together ("exactly this table"), then negate *)

(* answer p f q: answer question q given the puzzle's formulas f *)
let rec answer (p : puzzle) (f : formula list) (q : question) : answer =
  match q with
  | Exists ->
      (* is there any table at all? *)
      (match check f with
       | Satisfiable m -> { yes = true; examples = [ table_of_model p m ] }
       | Unsatisfiable -> { yes = false; examples = [] }
       | Unknown -> unknown ())
  | Answer -> 
    (match check f with
       | Satisfiable m -> { yes = true; examples = [ table_of_model p m ] }
       | Unsatisfiable -> { yes = false; examples = [] }
       | Unknown -> unknown ())
      (* "What is an examplea answer?" same check as Exists *)
  | Can s -> 
    (match check ((translate_clue p s) :: f) with
        | Satisfiable m -> { yes = true; examples = [ table_of_model p m ] }
        | Unsatisfiable -> { yes = false; examples = [] }
        | Unknown -> unknown ())
      (* add S to f. a solution means yes, and it is the example *)
  | Must s -> 
    (match check (not (translate_clue p s) :: f) with
        | Satisfiable m -> { yes = false; examples = [table_of_model p m] }
        | Unsatisfiable -> { yes = true; examples = [] }
        | Unknown -> unknown ())
      (* add (not S) to f. NO solution means yes.
         a solution means no, and it is the counterexample.
         if f itself has no solution, Must is "yes" for every S
         (no table lacks S), and that is what this returns *)
  | Unique -> 
    (match check f with
       | Satisfiable m -> 
        (match check (block p m :: f) with
          | Satisfiable m2 -> { yes = false; examples = [table_of_model p m; table_of_model p m2] }
          | Unsatisfiable -> { yes = true; examples = [table_of_model p m] }
          | Unknown -> unknown ())
       | Unsatisfiable -> { yes = false; examples = [] }
       | Unknown -> unknown ())
      (* 1. get one solution m from f   (none -> not unique: no answer at all)
         2. check f @ [block p m]
            no solution  -> yes, unique
            solution m2  -> no, examples are both tables *)
  | Assume (x, q2) ->
      answer p ((translate_clue p x) :: f) (q2)
      (* "If X, Q?": answer q2 with X added to f *)

