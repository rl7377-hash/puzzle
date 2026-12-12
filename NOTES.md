# Notes (decisions, bugs, lessons) -- raw material for the report and debrief

## Setup (step 0)
- Reused lib/formula.ml(.mli) from the fw assignment: one hidden Z3 context,
  separate OCaml types for formula / integer so type errors catch encoding mistakes.
- Root `dune` keeps warnings non-fatal while stubs exist.

## Decisions so far
- Scope: assignment puzzles (sequencing, matching, grouping, scheduling).
  Out: grid puzzles (WhoHas), Count, shared value pools.
- Value names unique across lists; at most one `in order` list.
- Questions: Exists, Can, Must, Unique, Assume (If X, ...?), Answer (What is an answer?).
- Testing: known-answer puzzles (brute-force checker dropped: same misunderstanding
  would be shared; known answers catch the same encoding bugs for less code).

## Step 1 (Syntax.ml, examples.ml)
- AST holds plain OCaml values (int, string); Z3 terms (Formula.integer) only appear in Translate.
- `Each` refers to the plural Group names ("runners", "places") so Translate can look them up directly;
  the parser maps "Each runner ..." to "runners".
- Bug caught by hand: wrote 7 places for 6 runners -- types can't catch this, known-answer tests can.
- OCaml syntax lesson: `,` builds tuples, `;` separates list elements and record fields.
