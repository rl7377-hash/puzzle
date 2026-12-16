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

(* 
The students are Ann, Bo, Cal, Dee, Eli, Fay.
The seats are 1, 2, 3, 4, 5, 6, in order.
Each student sits in a different seat.

Ann sits to the left of Bo.
Cal sits next to Dee.
Eli does not sit in 1.
Bo does not sit next to Cal.
Fay sits to the right of Ann. 

Must Ann sit in 1?
If Cal sits in 3, must Ann sit in 1?
What is an answer?*)

let seating : puzzle = {
  decls = [
    Group ("students", ["Ann"; "Bo"; "Cal"; "Dee"; "Eli"; "Fay"], false);
    Group ("positions", ["1"; "2"; "3"; "4"; "5"; "6"], true);
    Each ("students", "positions", true)
  ];
  clues = [
    Before ("Ann", "Bo");
    NextTo ("Cal", "Dee");
    Not (Has ("Eli", "1"));
    Not (NextTo ("Bo", "Cal"));
    Not (Before ("Fay", "Ann"))
  ];
  qs = [
    Must (Has ("Ann", "1"));
    Assume (Has ("Cal", "3"), Must (Has("Ann","1")));
    Answer
  ]
}


(* Bad puzzles: the checker must reject these *)

(* "Z" is not a runner *)
let bad_name : puzzle = { runners with clues = [ Before ("E", "Z") ] }

(* two groups declared in order *)
let two_ordered : puzzle =
  { runners with decls = Group ("days", ["Mon"; "Tue"], true) :: runners.decls }

(* "1" appears in two groups *)
let duplicate_value : puzzle =
  { runners with decls = Group ("lanes", ["1"; "2"], false) :: runners.decls }
