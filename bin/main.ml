(* Step 2 check: translate the Runners puzzle, print the formulas,
   and ask Z3 for one solution of  F = declarations /\ clues. *)

open Formula

let () =
  let p = Examples.runners in
  let f = Translate.base p in
  print_endline "--- formulas ---";
  List.iter (fun g -> print_endline (to_string g)) f;
  print_endline "--- Z3 ---";
  match check f with
  | Satisfiable m ->
      print_endline "satisfiable, one solution:";
      List.iter
        (fun x ->
           match value_of_int m (Translate.var x "places") with
           | Some v -> Printf.printf "  %s = %d\n" x v
           | None   -> ())
        (Translate.members p "runners")
  | Unsatisfiable -> print_endline "unsatisfiable (wrong for Runners!)"
  | Unknown       -> print_endline "unknown"
