(** Building and solving formulas with Z3.

    Z3's OCaml API threads a [context] -- the workspace that owns every
    expression and remembers the symbols created in it -- through every
    single constructor, and it gives every expression the same type
    [Z3.Expr.expr], whether it denotes a boolean, an integer or a
    bitvector.  Both of those things get in the way when you are trying to
    see the logic.

    This module fixes one context, hides it, and splits [Z3.Expr.expr]
    into three abstract types so that the type checker can tell you when
    you have combined terms that do not fit together.  It is the only
    module in this project that mentions Z3; everything else -- the packet
    model, the equivalence checker, the repair engine -- is written
    against the interface below. *)

(** {1 Terms}

    Three sorts of term, one per kind of value we need to talk about.
    The types are abstract, so the constructors in this module are the
    only way to build a term: every value of these types is a well-formed
    Z3 expression of the right sort. *)

(** A boolean-valued term: a formula that is either true or false. *)
type formula

(** An integer-valued term.  We use these for port numbers, where all we
    need is ordering and equality. *)
type integer

(** A 32-bit-bitvector-valued term.  We use these for IPv4 addresses,
    where matching a CIDR range means masking off low bits, so we need
    the address to be a word of bits rather than a number. *)
type bits

(** {1 Variables and literals}

    A {i variable} stands for an unknown value; the solver's job is to
    find one that makes your formulas true.  A {i literal} is a known,
    concrete value written into the formula.

    Z3 identifies variables by name, so [int_const "dst_port"] denotes the
    same variable every time you call it, even across separate calls to
    {!check}. *)

val bool_const : string -> formula
val int_const  : string -> integer
val bits_const : string -> bits

(** The literal [true]. *)
val tru : formula

(** The literal [false]. *)
val fls : formula

(** [int n] is the integer literal [n]. *)
val int : int -> integer

(** [bits n] is the 32-bit literal [n], read as an unsigned word.  (OCaml's
    [int32] is signed, so e.g. the address 255.255.255.0 arrives here as a
    negative OCaml number; this function reinterprets the same 32 bits as
    unsigned, which is what address arithmetic wants.) *)
val bits : int32 -> bits

(** {1 Connectives} *)

(** Negation. *)
val not : formula -> formula

(** [ands [f1; ...; fn]] is the n-ary conjunction f1 /\ ... /\ fn.  The
    empty conjunction [ands []] is true. *)
val ands : formula list -> formula

(** [ors [f1; ...; fn]] is the n-ary disjunction f1 \/ ... \/ fn.  The
    empty disjunction [ors []] is false. *)
val ors : formula list -> formula

(** [ite c t e] is "if [c] then [t] else [e]" as a formula: it is
    equivalent to (c -> t) /\ (~c -> e).  Note that this is a formula, not
    an OCaml [if]: nothing is evaluated or chosen when you build it, both
    branches are handed to the solver. *)
val ite : formula -> formula -> formula -> formula

(** {2 Infix connectives}

    Mind the precedence.  OCaml derives an operator's precedence and
    associativity from its first character, and everything beginning with
    '&', '|', '=', '<' or '>' shares one level and associates to the
    LEFT.  So every operator below -- the connectives {i and} the
    comparisons of the next section -- binds equally tightly:

    {v
     p &&& q ||| r        parses as   (p &&& q) ||| r     (looks right)
     p ||| q &&& r        parses as   (p ||| q) &&& r     (NOT what you read)
     p ==> q ==> r        parses as   (p ==> q) ==> r     (implication is not
                                                           right-associative here)
     x <. int 5 &&& b     parses as   ((x <. int 5) &&& b) ... and then fails
                                       to type check, because the next token
                                       belongs to the same level
    v}

    Parenthesize whenever you mix them.  For anything longer than a
    couple of terms, {!ands} and {!ors} are easier to read and cannot be
    misgrouped. *)

(** Conjunction, [f /\ g]. *)
val ( &&& ) : formula -> formula -> formula

(** Disjunction, [f \/ g]. *)
val ( ||| ) : formula -> formula -> formula

(** Implication, [f -> g]. *)
val ( ==> ) : formula -> formula -> formula

(** Bi-implication, [f <-> g]: true when [f] and [g] have the same truth
    value. *)
val ( <=> ) : formula -> formula -> formula

(** {1 Arithmetic}

    Note that [+.] here is integer addition on {i terms}, not OCaml's
    float addition: [x +. int 3] builds the term "x + 3", which the
    solver reasons about symbolically.  It shares the precedence level
    of the operators above, so parenthesize it when mixing. *)

(** [x +. y] is the term denoting the sum of [x] and [y]. *)
val ( +. ) : integer -> integer -> integer

(** {1 Comparisons and bitvector operations}

    These are the bridge from terms back to formulas: they take integer
    or bitvector terms and produce something the solver can be asked
    about. *)

val ( =. )  : integer -> integer -> formula
val ( <. )  : integer -> integer -> formula
val ( <=. ) : integer -> integer -> formula
val ( >. )  : integer -> integer -> formula
val ( >=. ) : integer -> integer -> formula

(** [ite_int c t e] is the integer term "if [c] then [t] else [e]"
    (added for the puzzle project, used for counting). *)
val ite_int : formula -> integer -> integer -> integer

(** [sum [x1; ...; xn]] is x1 + ... + xn; [sum []] is 0
    (added for the puzzle project). *)
val sum : integer list -> integer

(** [distinct [x1; ...; xn]] holds when no two of the terms are equal
    (added for the puzzle project). *)
val distinct : integer list -> formula

(** [bits_and x y] is the bitwise AND of two 32-bit words. *)
val bits_and : bits -> bits -> bits

(** [bits_eq x y] holds when two 32-bit words are equal. *)
val bits_eq : bits -> bits -> formula

(** {1 Printing} *)

(** The formula in SMT-LIB notation, e.g. ["(or p (not q))"].  Useful for
    debugging.  Beware that [ors []] and [ands []] print as a nullary
    ["or"] and ["and"] rather than as ["false"] and ["true"], even though
    that is what they mean. *)
val to_string : formula -> string

(** {1 Solving} *)

(** A structure, in the sense of the notes: an assignment of a value to
    every variable. *)
type model

(** What Z3 reports about a set of formulas.  [Unknown] is possible in
    general -- Z3 may give up, or hit a resource limit -- though it does
    not arise for the small, decidable problems in this assignment. *)
type result =
  | Satisfiable of model
  | Unsatisfiable
  | Unknown

(** [check fs] asks Z3 whether all the formulas in [fs] can hold at once,
    and if so returns a model that makes them all true.

    Each call is an independent question: a fresh solver is built for the
    formulas you pass, so nothing carries over from an earlier call.  If
    you want to rule out an answer you have already seen, add a formula
    that excludes it and ask again. *)
val check : formula list -> result

(** [satisfies m f] is the judgement m |= f of the notes: it evaluates [f]
    under the assignment [m].  Any variable that [m] left unconstrained is
    given an arbitrary value, so the answer is always a definite [true] or
    [false]. *)
val satisfies : model -> formula -> bool

(** {2 Reading values out of a model}

    After {!check} returns [Satisfiable m], these recover the concrete
    values [m] assigns -- the counterexample the solver found.

    [value_of_int] and [value_of_bits] complete the model: if the solver
    never had to pin the variable down, Z3 invents a value, which is what
    you want when printing one concrete offending packet.  [value_of_bool]
    does {i not} complete the model: it returns [None] precisely when the
    solver did not need to commit, i.e. when both [true] and [false]
    would do.  That distinction carries real information -- "this
    counterexample works for either protocol" -- so it is worth keeping.

    All three return [None] if the term cannot be evaluated at all, which
    should not happen for a term built from this module's constructors. *)

val value_of_bool : model -> formula -> bool option
val value_of_int  : model -> integer -> int option
val value_of_bits : model -> bits -> int32 option
