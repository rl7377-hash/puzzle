(* The abstract syntax tree of a puzzle:
     decl      Group, Each, Capacity
     clue      Has, Before, NextTo, Same, Not, And, Or, If
     question  Exists, Can, Must, Unique, Assume, Answer
     puzzle    a record holding the three lists
*)
(*AST holds OCaml types, not formula.mli types, Z3 formula will use formula.mli*)
type name = string

type decl = 
  | Group of name * name list * bool (* group name, members, ordered? *)
  | Each of name * name * bool (* owner group, value group, different? *)
  | Capacity of name * int * name (* value group, exactly n, owner group *)


type clue =
  | Has of name * name      (*who, which value*)
  | Before of name * name     (*X is before Y*) 
  | NextTo of name * name       (*X is next to Y*)
  | Same of name * name * name (*X and Y are on the same Z*)
  | Not of clue                 (*not S*)
  | And of clue * clue          (*S and T*)
  | Or of clue * clue           (*S or T*)
  | If of clue * clue           (*if S then T*)

type question =
  | Exists                      (*Is there an answer?*)
  | Can of clue                 (*Can S? (where S is a clue)*)
  | Must of clue                (*Must S?*)
  | Unique                      (*Is there only one answer?*)
  | Answer                      (*What is an answer?*)
  | Assume of clue * question   (* If X, Q? *)

type puzzle = {decls: decl list; clues: clue list; qs: question list}
