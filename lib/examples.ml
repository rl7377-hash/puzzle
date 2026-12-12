open Syntax

(* The runners are A, B, C, D, E, F.
   The places are 1, 2, 3, 4, 5, 6, in order.
   Each runner has a different place.
   E is before A.  A is before C.  B is before D.
   D is next to E.  F does not have 1.
   Must B have 1?                                   (answer: yes) *)

let runners : puzzle = {
  decls = [
    Group ("runners", ["A"; "B"; "C"; "D"; "E"; "F"], false);
    Group ("places", ["1"; "2"; "3"; "4"; "5"; "6"], true);
    Each ("runners", "places", true);
  ];
  clues = [
    Before ("E", "A");
    Before ("A", "C");
    Before ("B", "D");
    NextTo ("D", "E");
    Not (Has ("F", "1"));
  ];
  qs = [
    Must (Has ("B", "1"));
  ];
}
