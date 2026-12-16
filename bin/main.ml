(* runs every example puzzle: check it, translate it, answer each question.
   puzzles that fail the check are reported as rejected *)

open Solve

let print_table (t : table) : unit =
  List.iter (fun (x, _, v) -> Printf.printf "    %s = %s\n" x v) t

let run (label : string) (p : Syntax.puzzle) : unit =
  Printf.printf "== %s\n" label;
  match Check.check_puzzle p with
  | exception Check.Bad_puzzle msg -> Printf.printf "  rejected: %s\n" msg
  | () -> (*if no problems*)
      let f = Translate.base p in (*translate a puzzle into a formula list*)
      List.iter
        (fun q ->
           let a = answer p f q in
           Printf.printf "  %s\n" (if a.yes then "yes" else "no");
           List.iteri
             (fun i t -> Printf.printf "  example %d:\n" (i + 1); print_table t)
             a.examples)
        p.qs
      (*for every question, answer the question (answer p f q), print the answer a*,
      a has form a = {yes; examples}*)

let () =
  run "runners" Examples.runners;
  run "seating" Examples.seating;
  run "bad_name" Examples.bad_name;
  run "two_ordered" Examples.two_ordered;
  run "duplicate_value" Examples.duplicate_value
