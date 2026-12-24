%{
open AST

(* Match MakeTerm.parse_sum_term: a bare type variable in sum position is a
   Variant, every other typ a BadEntry. (Header must be OCaml.) *)
let sumterm_of_typ (t : typ) : sumterm =
  match t with
  | TypVar name -> Variant (name, None)
  | t -> BadEntry t

(* `+ A + B`: since sumTerm derives typ, the tail can reduce to a whole SumTyp
   that sumterm_of_typ wraps as one BadEntry, giving Sum([BadEntry(Sum …)])
   where MakeTerm has a flat Sum. A genuine parenthesized inner sum is a
   ParenTyp, so it is left alone. *)
let splice_sumterm (s : sumterm) : sumtype =
  match s with
  | BadEntry (SumTyp inner) -> inner
  (* Only a bare inner sum has entries to give; anything else is one entry. *)
  | s -> [s]

(* Entries anywhere in a sum list can carry a nested SumTyp, not just the
   heads: in `+A +B +C(Int)` the tail reduces to one sumTerm. *)
let flatten_sumterms (l : sumterm list) : sumtype =
  List.concat_map l ~f:splice_sumterm

(* Whether a type contains an unparenthesized form looser than `:` in the
   editor (leading `+`, bare `+` sums, `poly`, `rec`, or `⧖`) at its edge
   before a second `:` in mpat. Checking the left side too rejects forms like
   `+A -> Int : Bool`, where MakeTerm and Menhir disagree. *)
let rec open_for_colon = function
  | PolyType (_, _)
  | RecType (_, _)
  | SumTyp _
  | BinHoleTyp (_, _) -> true
  | ArrowType (t1, t2)
  | ProdExtension (t1, t2)
  | ProdProjection (t1, t2) -> open_for_colon t1 || open_for_colon t2
  | ParenTyp _
  | IntType
  | SIntType
  | StringType
  | FloatType
  | BoolType
  | NatType
  | VoidType
  | UnknownType _
  | TupleType _
  | ArrayType _
  | TypVar _
  | InvalidTyp _
  | ProofOfType _
  | LabelType _
  | ExplicitNonlabelType
  | TupLabelType (_, _)
  | IndicationTyp _
  | Sig _ -> false
%}



%token CONCAVE_HOLE
%token T_TYP
%token P_PAT
%token TP_TPAT
%token E_EXP
%token TILDE
%token NAMED_FUN
%token POLY
%token REC
%token UNDEF
%token THEOREM
%token FORALL
%token PROOF_OBJECT
%token PROOF_OF
%token <string> PROJECTOR_INVOKE
%token <string> LIVELIT_IDENT
%token MOD_SEMI
%token TYP
%token TYP_FUN
%token FIX
%token WILD
%token QUESTION
%token AT_SYMBOL
%token TYP_AP_SYMBOL
%token CONS
%token TEST
%token HINT
%token HINT_TEST
%token PAUSE
%token DEBUG
%token HIDE
%token EVAL
%token <string> IDENT
%token <string> CONSTRUCTOR_IDENT
%token <string> STRING
%token <string> QUOTED_LABEL
/* Face-shaped invalid tiles from Lexer.invalid_face / AST.invalid_token_examples */
%token <string> INVALID
%token TRUE 
%token FALSE
%token <Bigint.t> INT
%token <float> FLOAT
%token LET
%token USE
%token MODULE
%token FUN
%token CASE
%token OPEN_SQUARE_BRACKET
%token CLOSE_SQUARE_BRACKET
%token OPEN_PAREN
%token CLOSE_PAREN
%token OPEN_TRIPLE_CURLY
%token CLOSE_TRIPLE_CURLY
%token OPEN_CURLY
%token CLOSE_CURLY
%token DASH_ARROW
%token EQUAL_ARROW
%token SINGLE_EQUAL
%token TURNSTILE
%token TUPLE_EXTENSION
%token DOT

(* Poly ops *)
%token DOUBLE_EQUAL
%token NOT_EQUAL

(* String ops *)
%token STRING_CONCAT

(* Int ops *)
%token PLUS
%token MINUS
%token POWER
%token TIMES
%token DIVIDE
%token LESS_THAN
%token PIPELINE
%token LESS_THAN_EQUAL
%token GREATER_THAN
%token GREATER_THAN_EQUAL
(* Float ops *)
%token DOUBLE_EQUAL_FLOAT
%token NOT_EQUAL_FLOAT
%token PLUS_FLOAT
%token MINUS_FLOAT
%token DIVIDE_FLOAT
%token POWER_FLOAT
%token TIMES_FLOAT
%token LESS_THAN_FLOAT
%token LESS_THAN_EQUAL_FLOAT
%token GREATER_THAN_FLOAT
%token GREATER_THAN_EQUAL_FLOAT
(*logical ops*)
%token L_AND
%token L_OR
%token L_NOT
(*bitwise ops*)
%token COMMA
%token COLON
%token EOF
%token IN
%token UNIT
%token END

(* type tokens *)
%token INT_TYPE
%token SINT_TYPE
%token NAT_TYPE
%token FLOAT_TYPE
%token BOOL_TYPE
%token STRING_TYPE
%token VOID_TYPE
%token UNKNOWN
%token INTERNAL

%token IF
%token THEN
%token ELSE

%token SEMI_COLON



(* Precedences *)



/* Structural mixfix forms - loosest binding (bodies include flat sequences) */
%nonassoc LET_EXP
%nonassoc BINDER_BODY
%right SUM_TYP
%nonassoc IF_EXP

/* Flat sequences - tighter than structural forms */
%right SEMI_COLON

/* Concave grout (the `⧖` operator-hole marker): the editor molds it at
   Precedence.concave_grout in every sort — looser than every binary
   operator, tighter than `;` and the structural forms (let/fun/if/case
   bodies absorb it). Type arrows and sums are tighter than the hole
   (a sum's terms cannot contain one), and binder bodies absorb it, as
   in the editor; Test_Menhir's ConcaveMarker group pins each case.
   BINDER_BODY: the arrow-bodied binders (fun/fix/typfun, poly/rec)
   absorb a following hole into the body, like let/if; they carry this
   level instead of DASH_ARROW's, which frees the arrow token to sit
   TIGHTER than the hole so a type arrow reduces first
   (`(Int -> Bool) ⧖ String`, Precedence.type_arrow < concave_grout).
   PAT_ASC: a pattern ascription (`p : T`, including fun parameters)
   reduces LOOSER than the hole, so a `⧖` after the annotation extends
   the TYPE, which is how the editor molds it: typing
   `let x : Int y` leaves `y` a type. The editor molds a literal on the
   right (`x : Int ⧖ 1`) as a pattern instead; patOnlyAtom covers
   those, and its first set is disjoint from typ's, so no conflict.
   EXP_ASC: an expression ascription, whose type takes in the tokens of
   type_goes_on but not a hole: the editor molds a literal there as an
   expression, and `1 : Int ⧖ y` already reloads as typed. PAT_ASC also lets a type-level `->` or `...` shift instead
   of closing the ascription early; the COLON token is declared later,
   tighter than binops, so `a ++ b:T` still attaches to `b`. */
%nonassoc PAT_ASC EXP_ASC
%left CONCAVE_HOLE
/* Type-level `...` is stratified above typ_inner so it stays looser than `->`
   (Precedence: ProdExtension=ap, Arrow=type_arrow). %prec cannot express it:
   TUPLE_EXTENSION also carries exp-level PLUS precedence. */
%right DASH_ARROW

%right L_OR
%right L_AND


%left GREATER_THAN LESS_THAN DOUBLE_EQUAL NOT_EQUAL LESS_THAN_EQUAL GREATER_THAN_EQUAL NOT_EQUAL_FLOAT LESS_THAN_FLOAT LESS_THAN_EQUAL_FLOAT GREATER_THAN_FLOAT GREATER_THAN_EQUAL_FLOAT DOUBLE_EQUAL_FLOAT PIPELINE
%right STRING_CONCAT AT_SYMBOL
%right  CONS

%left PLUS MINUS PLUS_FLOAT MINUS_FLOAT TUPLE_EXTENSION
%left DIVIDE TIMES TIMES_FLOAT DIVIDE_FLOAT L_NOT

%right POWER POWER_FLOAT
/* COLON token: tighter than binops so `a ++ b:T` ⇒ `a ++ (b:T)`. */
%left COLON
%nonassoc UMINUS   /* Unary minus (prefix) */
%nonassoc TYP_AP_SYMBOL

%left OPEN_PAREN CLOSE_PAREN UNIT
%left DOT

%left TILDE
%token SLASH_TILDE

/* The lexer never makes this token. A production that asks for it is one
   Menhir can start but not finish, so the parser gives up there. */
%token GIVE_UP




%type <AST.exp> exp
%type <AST.sumtype> sumTyp

%start <AST.exp> program

%%

program:
    | e = exp; EOF {e}

%inline polyOp:
    | DOUBLE_EQUAL { PolyOp(Equals) }
    | NOT_EQUAL { PolyOp(NotEquals) }

%inline intOp:
    | MINUS { IntOp(Minus) }
    | PLUS { IntOp(Plus) }
    | TIMES { IntOp(Times) }
    | POWER { IntOp(Power) }
    | DIVIDE { IntOp(Divide) }
    | LESS_THAN { IntOp(LessThan) }
    | LESS_THAN_EQUAL { IntOp(LessThanOrEqual) }
    | GREATER_THAN { IntOp(GreaterThan) }
    | GREATER_THAN_EQUAL { IntOp(GreaterThanOrEqual) }


%inline floatOp:
    | PLUS_FLOAT { FloatOp(Plus) }
    | MINUS_FLOAT { FloatOp(Minus) }
    | TIMES_FLOAT { FloatOp(Times) }
    | POWER_FLOAT { FloatOp(Power) }
    | DIVIDE_FLOAT { FloatOp(Divide) }
    | LESS_THAN_FLOAT { FloatOp(LessThan) }
    | LESS_THAN_EQUAL_FLOAT { FloatOp(LessThanOrEqual) }
    | GREATER_THAN_FLOAT { FloatOp(GreaterThan) }
    | GREATER_THAN_EQUAL_FLOAT { FloatOp(GreaterThanOrEqual) }
    | DOUBLE_EQUAL_FLOAT { FloatOp(Equals) }
    | NOT_EQUAL_FLOAT { FloatOp(NotEquals) }

%inline boolOp:
    | L_AND { BoolOp(And) }
    | L_OR { BoolOp(Or) }

%inline stringOp:
    | STRING_CONCAT { StringOp(Concat) }

%inline binOp:
    | p = polyOp { p }
    | i = intOp { i }
    | f = floatOp { f }
    | b = boolOp { b }
    | s = stringOp { s }

binExp:
    | e1 = exp; b = binOp; e2 = exp { BinExp (e1, b, e2) }
    | e1 = exp; CONCAVE_HOLE; e2 = exp { BinHole (e1, e2) }

(* The keywords the lexer makes of the base types' names, `Unknown` and
   `Internal`. As in the editor, each is an ordinary name where an
   expression, pattern or module binder stands. *)
%inline baseTypName:
    | INT_TYPE { "Int" }
    | SINT_TYPE { "SInt" }
    | NAT_TYPE { "Nat" }
    | FLOAT_TYPE { "Float" }
    | BOOL_TYPE { "Bool" }
    | STRING_TYPE { "String" }
    | VOID_TYPE { "Void" }
    | UNKNOWN { "Unknown" }
    | INTERNAL { "Internal" }

(* The same keywords as types. The editor has no base type called `Unknown`
   or `Internal`, so alone each is a type variable. *)
%inline baseTyp:
    | INT_TYPE { IntType }
    | SINT_TYPE { SIntType }
    | NAT_TYPE { NatType }
    | FLOAT_TYPE { FloatType }
    | BOOL_TYPE { BoolType }
    | STRING_TYPE { StringType }
    | VOID_TYPE { VoidType }
    | UNKNOWN { TypVar("Unknown") }
    | INTERNAL { TypVar("Internal") }

label:
    | l = IDENT { l }
    | l = QUOTED_LABEL { l }
    (* Ill-sorted labels appear in error-demo slides: (1="hello") *)
    | i = INT { Bigint.to_string(i) }

tupTypeEntry:
    | t = typ {t}
    | l = label; SINGLE_EQUAL; t = typ { TupLabelType(LabelType(l), t) }
    | WILD; SINGLE_EQUAL; t = typ { TupLabelType(ExplicitNonlabelType, t) }

%inline tupleType:
    | OPEN_PAREN; hd = tupTypeEntry; COMMA; types = separated_list(COMMA, tupTypeEntry); CLOSE_PAREN { ParenTyp(TupleType(hd :: types)) }


/* Applied constructors must stay explicit — `A(T)` is not a Menhir typ. */
%inline appliedVariant:
    | i = CONSTRUCTOR_IDENT; OPEN_PAREN; hd = tupTypeEntry; COMMA; types = separated_list(COMMA, tupTypeEntry); CLOSE_PAREN  { Variant(i, Some(TupleType(hd :: types))) }
    /* One labeled argument is a one-field tuple, written bare in the parens. */
    | i = CONSTRUCTOR_IDENT; t = labeledSingletonTyp { Variant(i, Some(t)) }
    | i = CONSTRUCTOR_IDENT; OPEN_PAREN; t = typ; CLOSE_PAREN;  { Variant(i, Some(t)) }

%inline sumTerm:
    | v = appliedVariant { v }
    /* Bare typ: TypVar → Variant (incl. CONSTRUCTOR_IDENT / IDENT); else BadEntry.
       Covers `+?`, `+(())`, `+Int`, etc. the way MakeTerm does. A hole after
       an entry ends the sum: sums are tighter than concave grout. */
    | t = typ_no_hole { sumterm_of_typ t }


(* Head of a no-lead sum: constructor forms, applied or not, and the atomic
   types MakeTerm also accepts there (`? + A`, `` `a` + b ``), classified as
   sumterm_of_typ would. The printer emits these bare whenever the sum carries
   a single id, as evaluator-built and generated sums do. Compound heads
   (arrows, sums) are left out: a no-lead head never needs one, since the
   printer parenthesizes them. *)
noLeadSumHead:
    | c = CONSTRUCTOR_IDENT { Variant(c, None) }
    | c = CONSTRUCTOR_IDENT; OPEN_PAREN; t = typ; CLOSE_PAREN { Variant(c, Some(t)) }
    | c = CONSTRUCTOR_IDENT; OPEN_PAREN; hd = tupTypeEntry; COMMA; types = separated_list(COMMA, tupTypeEntry); CLOSE_PAREN { Variant(c, Some(TupleType(hd :: types))) }
    | c = CONSTRUCTOR_IDENT; t = labeledSingletonTyp { Variant(c, Some(t)) }
    | c = IDENT { Variant(c, None) }
    | t = typAtom { BadEntry(t) }

(* A labeled one-field tuple type, `(l=t)` or `(_=t)`. Every position that
   reads a parenthesized type reads this too; a constructor's argument takes
   it bare. *)
%inline labeledSingletonTyp:
    | OPEN_PAREN; l = label; SINGLE_EQUAL; t = typ; CLOSE_PAREN { TupleType([TupLabelType(LabelType(l), t)]) }
    | OPEN_PAREN; WILD; SINGLE_EQUAL; t = typ; CLOSE_PAREN { TupleType([TupLabelType(ExplicitNonlabelType, t)]) }

(* A list type. Its brackets enclose the element as parens do, so what
   parens read bare, brackets do too: a comma makes the element a tuple type
   (`[Int, String]` is a list of pairs) and a labeled entry a one-field one
   (`[a=Int]`). MakeTerm reads them so, and the printer writes them so. *)
%inline listTyp:
    | OPEN_SQUARE_BRACKET; t = typ; CLOSE_SQUARE_BRACKET { ArrayType(t) }
    | OPEN_SQUARE_BRACKET; hd = tupTypeEntry; COMMA; types = separated_nonempty_list(COMMA, tupTypeEntry); CLOSE_SQUARE_BRACKET { ArrayType(TupleType(hd :: types)) }
    | OPEN_SQUARE_BRACKET; l = label; SINGLE_EQUAL; t = typ; CLOSE_SQUARE_BRACKET { ArrayType(TupleType([TupLabelType(LabelType(l), t)])) }
    | OPEN_SQUARE_BRACKET; WILD; SINGLE_EQUAL; t = typ; CLOSE_SQUARE_BRACKET { ArrayType(TupleType([TupLabelType(ExplicitNonlabelType, t)])) }

(* Atomic types: shared by typ_inner and noLeadSumHead so the two meet in
   one reduce/reduce state (on PLUS, inside a leading-plus sum, where either
   reduction flattens to the same Sum) rather than one per atom. A fun
   parameter's ascription (ascTyp) reads the same atoms. *)
typAtom:
    | T_TYP; s = STRING { InvalidTyp(s) }
    /* Looser than any operator, so invalid_operand below takes one after it. */
    | s = INVALID { InvalidTyp(s) } %prec BINDER_BODY
    | t = baseTyp { t }
    | UNKNOWN; INTERNAL { UnknownType(Internal) }
    | QUESTION { UnknownType(EmptyHole) }
    | WILD { ExplicitNonlabelType }
    | l = QUOTED_LABEL { LabelType(l) }
    | UNIT { TupleType([]) }
    | OPEN_PAREN; t = typ; CLOSE_PAREN { ParenTyp(t) }
    | t = labeledSingletonTyp { ParenTyp(t) }
    | t = listTyp { t }

// A sum with its leading plus. One without is read from its first variant
// (noLeadSumHead above, used in typ_inner).
sumTyp:
    | PLUS; s = sumTerm; { splice_sumterm s } %prec SUM_TYP
    | PLUS; s = sumTerm; t = sumTyp { splice_sumterm s @ flatten_sumterms t } 
    | PLUS; sumTerm; pat_op; GIVE_UP { [] }
    
/* Concave grout is the loosest type operator, as in the editor, so a
   chain of holes sits outside everything else: sums, arrows and `...`
   (Test_Menhir's ConcaveMarker group). */
typ:
    | t = typ_no_hole { t }
    | t1 = typ; CONCAVE_HOLE; t2 = typ_no_hole { BinHoleTyp(t1, t2) }

/* ProdExtension (`...`) looser than arrow/projection/sum. */
typ_no_hole:
    | t1 = typ_inner; TUPLE_EXTENSION; t2 = typ_no_hole { ProdExtension(t1, t2) }
    | t = typ_inner { t }

(* A type with no infix operator or sum at its top. `outer` is what a binder's
   body takes. *)
%inline typ_operand(outer):
    | t = typAtom { t }
    | c = CONSTRUCTOR_IDENT { TypVar(c) }
    | c = IDENT { TypVar(c) }
    | PROJECTOR_INVOKE; OPEN_PAREN; t = typ; CLOSE_PAREN; { t }
    | PROOF_OF; e = exp; END { ProofOfType(e) }
    | POLY; a = tpat; DASH_ARROW; t = outer { PolyType(a, t) } %prec BINDER_BODY
    | REC; c=tpat; DASH_ARROW; t = outer { RecType(c, t) } %prec BINDER_BODY
    | t = tupleType { t }
    | OPEN_TRIPLE_CURLY; t = typ; CLOSE_TRIPLE_CURLY { IndicationTyp(t) }
    | OPEN_CURLY; items = separated_list(MOD_SEMI, sigItem); CLOSE_CURLY { Sig(items) }
    | t = invalid_operand(typ_op) { t }

(* An invalid token before an infix operator. In an ascription, and in a
   module's type member, the editor reads the token as an expression, and with
   the operator that makes a hole of several pieces, or ends the ascription:
   `x : ^o^ -> C`. The same goes for a hole, `let x : ^o^ ⧖ C`, where the
   editor does not read `C` as a type. Menhir gives up, as in type_goes_on
   below. Where something encloses the type, as in `(^o^ -> C)` or
   `type t = ^o^ -> C in x`, the editor does take the token as an operand.
   Menhir gives up there too: telling those apart would take a second copy of
   the type grammar, and giving up is only slower. The token last, or in its own
   parentheses, reads the same everywhere: `A -> ^o^`, `(^o^) -> C`. *)
%inline invalid_operand(op):
    | INVALID; op; GIVE_UP { UnknownType(EmptyHole) }
%inline typ_op:
    | DASH_ARROW | DOT | TUPLE_EXTENSION { () }
%inline plus_or_hole:
    | PLUS | CONCAVE_HOLE { () }

(* A later entry of a no-lead sum. `+` is tighter than `->`, `...` and `.`, so
   an entry holds none of them bare: `A + B -> C` is `(A + B) -> C`. *)
noLeadSumTerm:
    | v = appliedVariant { v }
    | t = typ_operand(typ_body) { sumterm_of_typ t }
    | t = invalid_operand(plus_or_hole) { BadEntry t }

(* The body every typ_inner variant shares; `self` is the variant itself, so
   recursive positions stay in the same variant, and `outer` is the variant's
   whole type, `...` and holes included, which a binder's body takes. *)
%inline typ_core(self, outer):
    | t = typ_operand(outer) { t }
    | t1 = self; DASH_ARROW; t2 = self { ArrowType(t1, t2) }
    | t1 = self; DOT; t2 = self { ProdProjection(t1, t2) }

typ_inner:
    | t = typ_core(typ_inner, typ_body) { t }
    | s = sumTyp; { SumTyp(s) }
    | t = invalid_operand(plus_or_hole) { t }
    (* Sums without the leading plus: `Nil + Cons(Int, T)`. The head is its own
       nonterminal, restricted to constructor forms and atoms, so LR tells it
       from a plain typ on the PLUS lookahead. A general `sumTerm PLUS …` head
       would not work: sumTerm derives `typ`, hence also a leading-plus sum,
       which the sumTyp rules would then swallow whole. *)
    | h = noLeadSumHead; PLUS; rest = separated_nonempty_list(PLUS, noLeadSumTerm) { SumTyp(h :: rest) }

(* An expression ascription's type: typ without a top-level sum.
   MakeTerm ends an expression ascription before `+` (`x : SInt + 1` is
   `(x : SInt) + 1`, and `x : A ... B + C` is `(x : A ... B) + C`), so the
   sum reading must not be on offer here, after `...` either. Nor with a
   leading plus: `x : + A` is `(x : ?) + A`. *)
exp_asc_typ:
    | t1 = exp_asc_typ_inner; TUPLE_EXTENSION; t2 = exp_asc_typ { ProdExtension(t1, t2) }
    | t = exp_asc_typ_inner { t }

(* A binder's body there takes in a following hole, as any binder's does:
   `x : rec t -> t ⧖ u` is all one type. *)
exp_asc_body:
    | t = exp_asc_typ { t }
    | t1 = exp_asc_body; CONCAVE_HOLE; t2 = exp_asc_typ { BinHoleTyp(t1, t2) }
    | t = invalid_operand(CONCAVE_HOLE) { t }
    | exp_asc_body; exp_op; GIVE_UP { UnknownType(EmptyHole) }

(* A binder's body, and a sum with a leading plus, are looser than any operator
   that can follow the ascription, so the editor reads that operator inside
   them, in a hole: `x : poly t -> t + 1`, `let x : + A :: y`. Menhir gives up,
   as in type_goes_on below. *)
typ_body:
    | t = typ { t } %prec BINDER_BODY
    | typ; pat_op; GIVE_UP { UnknownType(EmptyHole) }

(* The operators that can follow an ascription in a pattern, and in an
   expression. *)
pat_op:
    | CONS | COLON { () }
exp_op:
    | binOp | CONS | COLON | AT_SYMBOL | PIPELINE | SEMI_COLON { () }

(* What the editor reads as more of the type after a bare ascription, though an
   expression could go on with it: `x : A(1)`, `x : A()`, `x : A@<B>`, and
   `x : A - 1`, whose `-` may become an arrow. That type has a hole in it that
   the AST cannot say, and `(x : A)(1)` would be wrong, so Menhir gives up.
   Every other operator ends the type, as in the editor. *)
type_goes_on:
    | OPEN_PAREN | UNIT | TYP_AP_SYMBOL | MINUS { () }

exp_asc_typ_inner:
    | t = typ_core(exp_asc_typ_inner, exp_asc_body) { t }

tupPatEntry:
    | p = pat {p}
    | l = label; SINGLE_EQUAL; p = pat { TupLabelPat(LabelPat(l), p) }
    | WILD; SINGLE_EQUAL; p = pat { TupLabelPat(ExplicitNonlabelPat, p) }

nonAscriptingPat:
    | OPEN_TRIPLE_CURLY; p = pat; CLOSE_TRIPLE_CURLY { IndicationPat(p) }
    (* Trigger unwrap lives HERE (single home): every pat route,
       including fun params and ap heads/args, passes through. *)
    | PROJECTOR_INVOKE; OPEN_PAREN; p = pat; CLOSE_PAREN; { p }
    | OPEN_PAREN; p = pat; CLOSE_PAREN { ParenPat(p) }
    | OPEN_PAREN; l = label; SINGLE_EQUAL; p = pat; CLOSE_PAREN { ParenPat(TuplePat([TupLabelPat(LabelPat(l), p)])) }
    | OPEN_PAREN; WILD; SINGLE_EQUAL; p = pat; CLOSE_PAREN { ParenPat(TuplePat([TupLabelPat(ExplicitNonlabelPat, p)])) }
    | OPEN_PAREN; p = tupPatEntry; COMMA; pats = separated_list(COMMA, tupPatEntry); CLOSE_PAREN { ParenPat(TuplePat(p :: pats)) }
    |  P_PAT; s = STRING { InvalidPat(s) }
    | s = INVALID { InvalidPat(s) }
    | WILD { WildPat }
    | UNIT { TuplePat([]) }
    | QUESTION { EmptyHolePat }
    /* Standalone quoted label — MakeTerm accepts `a` as Label in pat sort. */
    | l = QUOTED_LABEL { LabelPat(l) }
    | OPEN_SQUARE_BRACKET; l = separated_list(COMMA, pat); CLOSE_SQUARE_BRACKET; { ListPat(l) }
    | c = CONSTRUCTOR_IDENT { ConstructorPat(c, None)}
    | c = CONSTRUCTOR_IDENT; TILDE; t = typ;  { AscPat(ConstructorPat(c, None), t) }
    (* Base-type keywords are ordinary constructors in pat position too
       (JSON's Int/Float/Bool/String cases; `let (x : Int) ⧖ Bool` is a
       pattern-level hole beside a constructor pattern) — MakeTerm
       parity, as in exp. *)
    | n = baseTypName { ConstructorPat(n, None) }
    | p = IDENT { VarPat(p) }
    | i = INT { AtomPat (Int i) }
    | f = FLOAT { AtomPat (Float f) }
    | s = STRING { AtomPat (String s)}
    | TRUE {AtomPat (Bool true)}
    | FALSE {AtomPat (Bool false)}
    | f = pat; OPEN_PAREN; a = pat; CLOSE_PAREN { ApPat(f, a) }
    | f = pat; UNIT { ApPat(f, TuplePat([])) }
    (* Multi-argument constructor patterns, labels allowed:
       Down(x, y), Some(value=v, count=c) — mirror of the exp side. *)
    | f = pat; OPEN_PAREN; a = tupPatEntry; COMMA; tl = separated_nonempty_list(COMMA, tupPatEntry); CLOSE_PAREN { ApPat(f, TuplePat(a :: tl)) }
    (* One labeled argument, as the printer writes it: `A(x=p)`, `A(_=p)`. *)
    | f = pat; OPEN_PAREN; l = label; SINGLE_EQUAL; a = pat; CLOSE_PAREN { ApPat(f, TuplePat([TupLabelPat(LabelPat(l), a)])) }
    | f = pat; OPEN_PAREN; WILD; SINGLE_EQUAL; a = pat; CLOSE_PAREN { ApPat(f, TuplePat([TupLabelPat(ExplicitNonlabelPat, a)])) }

(* One fun parameter, optionally ascribed. The ascription binds to the
   ELEMENT (MakeTerm parity: fun a, b : T -> e ascribes only b). Bare
   cons chains are legal params in Hazel (fun x :: y -> ...). *)
funAscElem:
    | p = funHoleChain; { p }
    (* Labeled parameter: fun label=l, value=v -> ... *)
    | l = label; SINGLE_EQUAL; p = funAscElem; { TupLabelPat(LabelPat(l), p) }

(* Concave grout between parameters (`fun x ⧖ y -> e`): looser than
   cons, as in `pat`, and left-nested like the other sorts' chains. A
   hole right after an ascription goes into the type instead (PAT_ASC),
   unless the parameter is parenthesized: `fun (x : Int) ⧖ y -> e`. *)
funHoleChain:
    | p = funAscAtom; { p }
    | p = funHoleChain; CONCAVE_HOLE; q = funAscAtom; { BinHolePat(p, q) }

funAscAtom:
    | p = funConsPat; { p }
    | p = funConsElem; COLON; t = ascTyp; CONCAVE_HOLE; q = patOnlyAtom; { BinHolePat(AscPat(p, t), q) }

(* KNOWN CONFLICT FAMILIES: 10 shift/reduce states and 9 reduce/reduce
   states, all resolved by menhir's defaults and pinned by the
   MenhirParser/MenhirFuzz/MenhirCorpus differential suites.
   1. Fun parameters. After `FUN nonAscriptingPat`, CONS, COLON and
      CONCAVE_HOLE could continue at the parameter level or inside a
      generic `pat`; menhir keeps them parameter-level (MakeTerm parity).
      OPEN_PAREN and UNIT go the same way: the r/r between funApElem and
      `pat` takes funApElem, which never reduces back to `pat`. So an
      application form that funApElem lacks is a parse error in a parameter,
      even though `pat` has it.
   2. `->`, `.` and `...` after a type inside a leading-plus sum or an
      expression ascription, which could end there. Shift goes on with the
      type, which is MakeTerm parity.
   3. PLUS (and OPEN_PAREN) after `C~T`, where T could head a sum without
      a leading plus. Shift continues the sum.
   4. r/r on PLUS (and OPEN_PAREN) after an atom or a constructor inside a
      leading-plus sum, which could head a sum without one. Menhir takes the
      head (noLeadSumHead comes first in the grammar), and splice_sumterm
      puts its entries in the sum around it.
   Adding grammar rules? Rerun the three suites; do not trust silence. *)
(* A parameter an argument can follow: `fun (_:(`z`))([]) -> e`. The forms are
   spelled out here because a parameter never reduces back to `pat`. Only a
   parenthesized ascription is one of them: after a bare one, as in
   `fun x : T(y) ->`, MakeTerm reads the argument as part of the type. *)
funApElem:
    | p = nonAscriptingPat; { p }
    | OPEN_PAREN; p1 = pat; COLON; t1 = typ; CLOSE_PAREN { ParenPat(AscPat(p1, t1)) }
    | f = funApElem; OPEN_PAREN; a = pat; CLOSE_PAREN { ApPat(f, a) }
    | f = funApElem; UNIT { ApPat(f, TuplePat([])) }
    | f = funApElem; OPEN_PAREN; a = tupPatEntry; COMMA; tl = separated_nonempty_list(COMMA, tupPatEntry); CLOSE_PAREN { ApPat(f, TuplePat(a :: tl)) }
    | f = funApElem; OPEN_PAREN; l = label; SINGLE_EQUAL; a = pat; CLOSE_PAREN { ApPat(f, TuplePat([TupLabelPat(LabelPat(l), a)])) }
    | f = funApElem; OPEN_PAREN; WILD; SINGLE_EQUAL; a = pat; CLOSE_PAREN { ApPat(f, TuplePat([TupLabelPat(ExplicitNonlabelPat, a)])) }

(* Ascription binds tighter than cons, so it attaches to the cons element:
   `fun p : T :: q ->` is ConsPat(AscPat(p,T), q), as MakeTerm reads it.
   Left-recursive because asc is left-associative. *)
funConsElem:
    | p = funApElem; { p }
    | p = funConsElem; COLON; t = ascTyp; { AscPat(p, t) } %prec PAT_ASC

funConsPat:
    | p = funConsElem; { p }
    | p = funConsElem; CONS; rest = funConsPat; { ConsPat(p, rest) }

funPat:
    | p = funHoleChain; { p }
    (* A lone labeled parameter is a one-field tuple: `fun a=x -> e` *)
    | l = label; SINGLE_EQUAL; p = funAscElem; { TuplePat([TupLabelPat(LabelPat(l), p)]) }
    (* Multi-parameter sugar: fun a, b -> e binds a tuple pattern *)
    | p = funAscElem; COMMA; ps = separated_nonempty_list(COMMA, funAscElem);
      { TuplePat(p :: ps) }

pat:
    | p1 = pat; COLON; t1 = typ;  { AscPat(p1, t1) } %prec PAT_ASC
    | pat; COLON; typ; type_goes_on; GIVE_UP { EmptyHolePat }
    | p1 = pat; COLON; t1 = typ; CONCAVE_HOLE; q = patOnlyAtom { BinHolePat(AscPat(p1, t1), q) }
    (* | p1 = pat; AS; p2 = pat; { AsPat(p1, p2) } *)
    | p1 = pat; CONS; p2 = pat { ConsPat(p1, p2) } 
    | p1 = pat; CONCAVE_HOLE; p2 = pat { BinHolePat(p1, p2) }
    | p = nonAscriptingPat; { p }

(* Right neighbours of a hole after a pattern ascription that the
   editor molds as patterns, not types (`let x : Int ⧖ 1`): literals,
   which cannot start a type. Base-type keywords (`Int`, `Bool`) can,
   so they stay types here; see Test_TextRoundtrip.EditedGrout. *)
patOnlyAtom:
    | i = INT { AtomPat (Int i) }
    | f = FLOAT { AtomPat (Float f) }
    | s = STRING { AtomPat (String s)}
    | TRUE {AtomPat (Bool true)}
    | FALSE {AtomPat (Bool false)}

rul:
    | TURNSTILE; p = pat; EQUAL_ARROW; e = exp; { (p, e) }
    (* Bare tuple rule pattern: | Var(x), Var(y) => ... *)
    | TURNSTILE; p1 = pat; COMMA; ps = separated_nonempty_list(COMMA, pat); EQUAL_ARROW; e = exp; { (TuplePat(p1 :: ps), e) }

case:
    | CASE; e = exp; l = list(rul); END; { CaseExp(e, l) }

(* Types legal in a fun-parameter ascription without parentheses: no
   top-level arrow, so the -> after the ascription always closes the fun.
   Arrow-typed ascriptions need parens: fun f : (A -> B) -> ...
   NB the fun-ascription rules share their start with a generic `pat`;
   see KNOWN CONFLICT FAMILIES item 1 for how that is resolved. *)
ascTyp:
    | PROJECTOR_INVOKE; OPEN_PAREN; t = ascTyp; CLOSE_PAREN; { t }
    (* Binder types in ascription position: fun f : poly c -> (c -> c) -> …
       — the poly body is an ascTyp so the NEXT arrow stays the fun's. *)
    | POLY; a = tpat; DASH_ARROW; t = ascTyp { PolyType(a, t) } %prec BINDER_BODY
    | REC; c = tpat; DASH_ARROW; t = ascTyp { RecType(c, t) } %prec BINDER_BODY
    | c = CONSTRUCTOR_IDENT { TypVar(c) }
    | c = IDENT { TypVar(c) }
    | t = typAtom { t }
    | t = tupleType { t }
    | t1 = ascTyp; CONCAVE_HOLE; t2 = ascTyp { BinHoleTyp(t1, t2) }
    | t = invalid_operand(CONCAVE_HOLE) { t }
    | POLY; tpat; DASH_ARROW; ascTyp; pat_op; GIVE_UP { UnknownType(EmptyHole) }
    | REC; tpat; DASH_ARROW; ascTyp; pat_op; GIVE_UP { UnknownType(EmptyHole) }

(* A fun body takes in a following `;`, as in Hazel: `fun x -> 1; 2` is
   Fun(x, Seq(1, 2)). Module members aren't affected: the lexer emits
   MOD_SEMI between them, which no exp production consumes. *)
funExp: 
    | FUN; p = funPat; DASH_ARROW; e1 = exp; { Fun (p, e1, None) } %prec BINDER_BODY
    | NAMED_FUN; name = IDENT; p = funPat; DASH_ARROW; e1 = exp { Fun (p, e1, Some(name)) } %prec BINDER_BODY
    | FORALL; p = funPat; DASH_ARROW; e1 = exp; { ForallExp(p, e1) } %prec BINDER_BODY


%inline ifExp:
    | IF; e1 = exp; THEN; e2 = exp; ELSE; e3 = exp { If (e1, e2, e3) } %prec IF_EXP

filterAction:
    | PAUSE { Pause }
    | DEBUG { Debug }
    | HIDE { Hide }
    | EVAL { Eval }

tpat:
    | TP_TPAT; s = STRING {InvalidTPat(s)}
    | p = PROJECTOR_INVOKE {InvalidTPat(p)}
    | s = INVALID {InvalidTPat(s)}
    | QUESTION {EmptyHoleTPat}
    | v = IDENT {VarTPat v}
    | v = CONSTRUCTOR_IDENT {VarTPat v}
    | t1 = tpat; CONCAVE_HOLE; t2 = tpat {BinHoleTPat(t1, t2)}

unExp:
    | MINUS; e = exp {UnOp(Int(Minus), e)} %prec UMINUS
    | L_NOT; e = exp {UnOp(Bool(Not), e)}

tupExpEntry:
    | e = exp {e}
    | l = label; SINGLE_EQUAL; e = exp {TupLabel(Label(l), e)}
    | WILD; SINGLE_EQUAL; e = exp {TupLabel(ExplicitNonlabel, e)}

exp:
    | b = binExp { b }
    | i = INT { Atom (Int i) }
    | f = FLOAT { Atom (Float f) }
    | v = IDENT { Var v }
    | l = LIVELIT_IDENT { LivelitName l }
    (* Base-type keywords are ordinary constructors in exp position
       (HTML's Int/Float/Bool/String nodes) — MakeTerm parity. *)
    | n = baseTypName { Constructor(n, None) }
    | c = CONSTRUCTOR_IDENT { Constructor(c, None)}
    | l = QUOTED_LABEL { Label(l) }
    | c = CONSTRUCTOR_IDENT; SLASH_TILDE; { Constructor(c, Some(None)) }
    | c = CONSTRUCTOR_IDENT; TILDE; t = typ;  { Constructor(c, Some(Some(t))) }
    | e = exp; COLON; t = exp_asc_typ { Asc(e, t) } %prec EXP_ASC
    | exp; COLON; exp_asc_typ; type_goes_on; GIVE_UP { EmptyHole }
    | PROJECTOR_INVOKE; OPEN_PAREN; e = exp; CLOSE_PAREN; { e }
    | s = STRING { Atom (String s)}
    | OPEN_TRIPLE_CURLY; e = exp; CLOSE_TRIPLE_CURLY { IndicationExp(e) }
    | OPEN_PAREN; e = exp; CLOSE_PAREN { ParenExp(e) }
    | OPEN_PAREN; e = tupExpEntry; COMMA; l = separated_list(COMMA, tupExpEntry); CLOSE_PAREN { ParenExp(TupleExp(e :: l)) }
    | OPEN_PAREN; l = label; SINGLE_EQUAL; e = exp; CLOSE_PAREN { ParenExp(TupleExp([TupLabel(Label(l), e)])) }
    | OPEN_PAREN; WILD; SINGLE_EQUAL; e = exp; CLOSE_PAREN { ParenExp(TupleExp([TupLabel(ExplicitNonlabel, e)])) }
    | UNIT { TupleExp([]) }
    | c = case { c }
    | OPEN_SQUARE_BRACKET; e = separated_list(COMMA, exp); CLOSE_SQUARE_BRACKET { ListExp(e) }
    | f = exp; OPEN_PAREN; a = exp; CLOSE_PAREN { ApExp(f, a) }
    | f = exp; OPEN_PAREN; a = tupExpEntry; COMMA; tl = separated_nonempty_list(COMMA, tupExpEntry); CLOSE_PAREN { ApExp(f, TupleExp(a :: tl)) }
    | e1 = exp; PIPELINE; e2 = exp { PipelineExp(e1, e2) }
    | f = exp; UNIT { ApExp(f, TupleExp([])) }
    | f = exp; OPEN_PAREN; l = label; SINGLE_EQUAL; e = exp; CLOSE_PAREN { ApExp(f, TupleExp([TupLabel(Label(l), e)])) }
    | f = exp; OPEN_PAREN; WILD; SINGLE_EQUAL; e = exp; CLOSE_PAREN { ApExp(f, TupleExp([TupLabel(ExplicitNonlabel, e)])) }
    | LET; i = pat; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { Let (i, e1, e2) } %prec LET_EXP
    | THEOREM; i = pat; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { Theorem(i, e1, e2) } %prec LET_EXP
    | USE; t = typ; IN; e = exp { Use(t, e) } %prec LET_EXP
    (* Bare tuples at a let: `let a, b = e in` / `let x = e1, e2 in` *)
    | LET; p = bareTuplePat; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { Let (p, e1, e2) } %prec LET_EXP
    | LET; i = pat; SINGLE_EQUAL; e1 = bareTupleExp; IN; e2 = exp { Let (i, e1, e2) } %prec LET_EXP
    | LET; p = bareTuplePat; SINGLE_EQUAL; e1 = bareTupleExp; IN; e2 = exp { Let (p, e1, e2) } %prec LET_EXP
    | MODULE; mp = mpat; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { ModuleExp(mp, e1, e2) } %prec LET_EXP
    | i = ifExp { i }
    | TRUE { Atom (Bool true) }
    | f = funExp {f}
    | FALSE { Atom (Bool false) }
    | FIX;  p = funPat; DASH_ARROW; e = exp { FixF(p, e) } %prec BINDER_BODY
    | TYP_FUN; t = tpat; DASH_ARROW; e = exp {TypFun(t, e)} %prec BINDER_BODY
    | QUESTION { EmptyHole }
    | a = filterAction; cond = exp; IN; body = exp { Filter(a, cond, body)} %prec LET_EXP
    | TEST; e = exp; END { Test(e) }
    (* HINT_TEST: see open_hints in the lexer. *)
    | HINT; hint = exp; HINT_TEST; e = exp; END { HintedTest(e, hint) }
    | PROOF_OBJECT; e = exp; END { ProofObject(e) }
    | e1 = exp; AT_SYMBOL; e2 = exp { ListConcat(e1, e2) }
    | e1 = exp; CONS; e2 = exp { Cons(e1, e2) }
    | e1 = exp; SEMI_COLON; e2 = exp { Seq(e1, e2) }
    |  E_EXP; s = STRING; { InvalidExp(s) }
    | s = INVALID { InvalidExp(s) }
    |  WILD {Deferral}
    | e = exp; TYP_AP_SYMBOL; ty = typ; GREATER_THAN; {TypAp(e, ty)}
    | TYP; tp = tpat; SINGLE_EQUAL; ty = typ; IN; e = exp {TyAlias(tp, ty, e)} %prec LET_EXP
    | LESS_THAN; LESS_THAN; e = exp; QUESTION; s = QUOTED_LABEL; GREATER_THAN; GREATER_THAN {DynamicErrorHole(e, s)}
    | UNDEF; {Undefined}
    | u = unExp { u }
    | e1 = exp; TUPLE_EXTENSION; e2 = exp { TupleExtension(e1, e2) } %prec PLUS
    | e1 = exp; DOT; e2 = exp { Dot(e1, e2) }
    | OPEN_CURLY; items = separated_list(MOD_SEMI, modItem); CLOSE_CURLY { Module(items) }

/* The bare tuples of a let or member, shared by both. Inlined, so the
   automaton is the same as with the productions spelled out. */
%inline bareTuplePat:
    | p1 = pat; COMMA; ps = separated_nonempty_list(COMMA, pat) { TuplePat(p1 :: ps) }

%inline bareTupleExp:
    | e1 = tupExpEntry; COMMA; es = separated_nonempty_list(COMMA, tupExpEntry) { TupleExp(e1 :: es) }

(* A module binder, MakeTerm's MPat sort: a name of either case (base-type
   keywords included), a hole, or an ascription. MakeTerm reads `_` there as
   an invalid token. *)
mpat:
    | i = IDENT { VarMPat(i) }
    | c = CONSTRUCTOR_IDENT { VarMPat(c) }
    | n = baseTypName { VarMPat(n) }
    | QUESTION { EmptyHoleMPat }
    | WILD { InvalidMPat("_") }
    | s = INVALID { InvalidMPat(s) }
    /* Left-recursive on purpose: `M : A : B` is Asc(Asc(M, A), B), as in
       MakeTerm. Reject a second `:` after a type with an unparenthesized
       form looser than `:` in the editor. */
    | mp = mpat; COLON; t = typ {
        match mp with
        | AscMPat(_, t1) when open_for_colon t1 ->
            raise Stdlib.Parsing.Parse_error
        | AscMPat _
        | VarMPat _
        | InvalidMPat _
        | EmptyHoleMPat -> AscMPat(mp, t)
      }

modItem:
    | LET; i = pat; SINGLE_EQUAL; e = exp { ModItemLet(i, e) }
    (* Bare tuples, as at an expression let *)
    | LET; p = bareTuplePat; SINGLE_EQUAL; e = exp { ModItemLet(p, e) }
    | LET; i = pat; SINGLE_EQUAL; e = bareTupleExp { ModItemLet(i, e) }
    | LET; p = bareTuplePat; SINGLE_EQUAL; e = bareTupleExp { ModItemLet(p, e) }
    | MODULE; mp = mpat; SINGLE_EQUAL; e = exp { ModItemModule(mp, e) }
    | TYP; tp = tpat; SINGLE_EQUAL; ty = typ { ModItemType(tp, ty) }
    | e = exp { ModItemExp(e) }

sigItem:
    | LET; p = pat { SigItemLet(p) }
    | TYP; tp = tpat; SINGLE_EQUAL; ty = typ { SigItemType(tp, ty) }

