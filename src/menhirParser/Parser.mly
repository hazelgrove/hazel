%{
open AST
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
%token <string> PROJECTOR_INVOKE
%token <string> LIVELIT_IDENT
%token MOD_SEMI
%token TYP
%token TYP_FUN
%token FIX
%token WILD
%token ANY_EXP
%token ANY_VALUE
%token QUESTION
%token AT_SYMBOL
%token TYP_AP_SYMBOL
%token CONS
%token TEST
%token HINT
%token PAUSE
%token DEBUG
%token HIDE
%token EVAL
%token <string> IDENT
%token <string> CONSTRUCTOR_IDENT
%token <string> STRING
%token <string> QUOTED_LABEL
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
%token STANDARD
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

(* Prover forms *)
%token IMPLIES
%token FORALL
%token EXISTS
%token THEOREM
%token EXPLORE
%token PROOF
%token ASSUME
%token GENERALIZE
%token WITNESS
%token OBTAIN
%token HAVE
%token REVERT
%token INDUCTION
%token CASES
%token ALIAS
%token REWRITE
%token REWRITELEFT
%token ALGEBRA
%token WITH
%token AT
%token INDEX
%token DO



(* Precedences *)



/* Structural mixfix forms - loosest binding (bodies include flat sequences) */
%nonassoc LET_EXP
%nonassoc BINDER_BODY
%right SUM_TYP
%nonassoc IF_EXP

/* Proof prefix forms (`forall p =>`, `assume h = e =>`, `revert e =>`,
   `generalize e =>`) bind at Precedence.fun_, which is looser than the
   proof-sequence `;` (Precedence.semi) — so `assume h = e => a; b` puts the
   whole sequence in the body, matching the segment parser. */
%nonassoc PROOF_PRE

/* Flat sequences - tighter than structural forms */
%right SEMI_COLON

/* Module item expression reduction: higher than SEMI_COLON so that inside
   module bodies, the parser reduces exp to modItemExp rather than shifting
   ';' for Seq. This only affects the modItemExp production. */
%nonassoc MOD_ITEM_EXP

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
   (Expression ascription keeps COLON's level: the editor molds a
   literal there as an expression, and `1 : Int ⧖ y` already reloads
   as typed.) */
%nonassoc PAT_ASC
%left CONCAVE_HOLE
%right DASH_ARROW

/* Material implication: right-associative, one level looser than `||`
   (Precedence.impl = 34 vs Precedence.or_ = 33), so `a == b ==> c == d`
   is `(a == b) ==> (c == d)` and `a ==> b ==> c` is `a ==> (b ==> c)`. */
%right IMPLIES

%right L_OR
%right L_AND


%left GREATER_THAN LESS_THAN DOUBLE_EQUAL NOT_EQUAL LESS_THAN_EQUAL GREATER_THAN_EQUAL NOT_EQUAL_FLOAT LESS_THAN_FLOAT LESS_THAN_EQUAL_FLOAT GREATER_THAN_FLOAT GREATER_THAN_EQUAL_FLOAT DOUBLE_EQUAL_FLOAT PIPELINE
%right STRING_CONCAT AT_SYMBOL
%right  CONS

%left PLUS MINUS PLUS_FLOAT MINUS_FLOAT TUPLE_EXTENSION
%left DIVIDE TIMES TIMES_FLOAT DIVIDE_FLOAT L_NOT STANDARD

%right POWER POWER_FLOAT
%nonassoc UMINUS   /* Unary minus (prefix) */
%left COLON



%nonassoc TYP_AP_SYMBOL

%left OPEN_PAREN CLOSE_PAREN
%left DOT

%left TILDE
%token SLASH_TILDE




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
    | IMPLIES { BoolOp(Implies) }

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

(* Proof keywords are tokens so that proof syntax can see them, but anywhere
   a name goes they are ordinary names, as in the editor. Each needs an arm
   here and an entry in the lexer's prover_keywords. `theorem`, `forall` and
   `exists` stay reserved: they open expression forms, so as names they would clash
   with those forms on `(`, and the editor reserves them too. *)
name:
    | i = IDENT { i }
    | PROOF { "proof" }
    | ASSUME { "assume" }
    | GENERALIZE { "generalize" }
    | WITNESS { "witness" }
    | OBTAIN { "obtain" }
    | HAVE { "have" }
    | REVERT { "revert" }
    | CASES { "cases" }
    | INDUCTION { "induction" }
    | ALIAS { "alias" }
    | REWRITE { "rewrite" }
    | REWRITELEFT { "rewriteleft" }
    | ALGEBRA { "algebra" }
    | WITH { "with" }
    | AT { "at" }
    | INDEX { "index" }
    | DO { "do" }

label:
    | l = name { l }
    | l = QUOTED_LABEL { l }
    (* Ill-sorted labels appear in error-demo slides: (1="hello") *)
    | i = INT { Bigint.to_string(i) }

tupTypeEntry:
    | t = typ {t}
    | l = label; SINGLE_EQUAL; t = typ { TupLabelType(LabelType(l), t) }
    | WILD; SINGLE_EQUAL; t = typ { TupLabelType(ExplicitNonlabel, t) }

%inline tupleType:
    | OPEN_PAREN; hd = tupTypeEntry; COMMA; types = separated_list(COMMA, tupTypeEntry); CLOSE_PAREN { ParenTyp(TupleType(hd :: types)) }


%inline sumTerm:
    | i = CONSTRUCTOR_IDENT; OPEN_PAREN; hd = tupTypeEntry; COMMA; types = separated_list(COMMA, tupTypeEntry); CLOSE_PAREN  { Variant(i, Some(TupleType(hd :: types))) }
    | i = CONSTRUCTOR_IDENT; OPEN_PAREN; t = typ; CLOSE_PAREN;  { Variant(i, Some(t)) }
    | i = CONSTRUCTOR_IDENT { Variant(i, None) }
    | QUESTION { BadEntry(UnknownType(EmptyHole)) }


// We don't support sum types without the leading plus in the parser syntax
sumTyp:
    | PLUS; s = sumTerm; { [s] } %prec SUM_TYP
    | PLUS; s = sumTerm; t = sumTyp { [s] @ t } 
    
typ:
    | c = CONSTRUCTOR_IDENT { TypVar(c) }
    | c = name { TypVar(c) }
    | T_TYP; s = STRING { InvalidTyp(s) }
    | PROJECTOR_INVOKE; OPEN_PAREN; t = typ; CLOSE_PAREN; { t }
    | INT_TYPE { IntType }
    | SINT_TYPE { SIntType }
    | NAT_TYPE { NatType }
    | FLOAT_TYPE { FloatType }
    | BOOL_TYPE { BoolType }
    | STRING_TYPE { StringType }
    | VOID_TYPE { VoidType }
    | UNKNOWN; INTERNAL { UnknownType(Internal) }
    | QUESTION { UnknownType(EmptyHole) }
    | UNIT { TupleType([]) }
    | POLY; a = tpat; DASH_ARROW; t = typ { PolyType(a, t) } %prec BINDER_BODY
    | t = tupleType { t }
    | OPEN_SQUARE_BRACKET; t = typ; CLOSE_SQUARE_BRACKET { ArrayType(t) }
    | t1 = typ; DASH_ARROW; t2 = typ { ArrowType(t1, t2) }
    | t1 = typ; CONCAVE_HOLE; t2 = typ { BinHoleTyp(t1, t2) }
    | s = sumTyp; { SumTyp(s) }
    (* Sums WITHOUT the leading plus: `Nil + Cons(Int, T)`. The bare-
       constructor head is spelled out so LR can distinguish it from
       TypVar by the PLUS lookahead. *)
    | c = CONSTRUCTOR_IDENT; PLUS; rest = separated_nonempty_list(PLUS, sumTerm) { SumTyp([Variant(c, None)] @ rest) }
    (* General no-lead head (covers Ctor(args) + … ; the bare-ctor head
       above stays explicit so LR distinguishes it from TypVar). *)
    | s1 = sumTerm; PLUS; rest = separated_nonempty_list(PLUS, sumTerm) { SumTyp([s1] @ rest) }
    | REC; c=tpat; DASH_ARROW; t = typ { RecType(c, t) } %prec BINDER_BODY
    | OPEN_TRIPLE_CURLY; t = typ; CLOSE_TRIPLE_CURLY { IndicationTyp(t) }
    | OPEN_PAREN; t = typ; CLOSE_PAREN { ParenTyp(t) }
    | OPEN_PAREN; l = label; SINGLE_EQUAL; t = typ; CLOSE_PAREN { ParenTyp(TupleType([TupLabelType(LabelType(l), t)])) }
    | OPEN_PAREN; WILD; SINGLE_EQUAL; t = typ; CLOSE_PAREN { ParenTyp(TupleType([TupLabelType(ExplicitNonlabel, t)])) }
    | t1 = typ; TUPLE_EXTENSION; t2 = typ { ProdExtension(t1, t2) } %prec TYP_AP_SYMBOL
    | t1 = typ; DOT; t2 = typ { ProdProjection(t1, t2) }
    | OPEN_CURLY; items = separated_list(MOD_SEMI, sigItem); CLOSE_CURLY { Sig(items) }

tupPatEntry:
    | p = pat {p}
    | l = label; SINGLE_EQUAL; p = pat { TupLabelPat(LabelPat(l), p) }

nonAscriptingPat:
    | OPEN_TRIPLE_CURLY; p = pat; CLOSE_TRIPLE_CURLY { IndicationPat(p) }
    (* Trigger unwrap lives HERE (single home): every pat route,
       including fun params and ap heads/args, passes through. *)
    | PROJECTOR_INVOKE; OPEN_PAREN; p = pat; CLOSE_PAREN; { p }
    | OPEN_PAREN; p = pat; CLOSE_PAREN { ParenPat(p) }
    | OPEN_PAREN; l = label; SINGLE_EQUAL; p = pat; CLOSE_PAREN { ParenPat(TuplePat([TupLabelPat(LabelPat(l), p)])) }
    | OPEN_PAREN; WILD; SINGLE_EQUAL; p = pat; CLOSE_PAREN { ParenPat(TuplePat([TupLabelPat(ExplicitNonlabel, p)])) }
    | OPEN_PAREN; p = tupPatEntry; COMMA; pats = separated_list(COMMA, tupPatEntry); CLOSE_PAREN { ParenPat(TuplePat(p :: pats)) }
    |  P_PAT; s = STRING { InvalidPat(s) }
    | WILD { WildPat }
    | UNIT { TuplePat([]) }
    | QUESTION { EmptyHolePat }
    | OPEN_SQUARE_BRACKET; l = separated_list(COMMA, pat); CLOSE_SQUARE_BRACKET; { ListPat(l) }
    | c = CONSTRUCTOR_IDENT { ConstructorPat(c, None)}
    | c = CONSTRUCTOR_IDENT; TILDE; t = typ;  { AscPat(ConstructorPat(c, None), t) }
    (* Base-type keywords are ordinary constructors in pat position too
       (JSON's Int/Float/Bool/String cases; `let (x : Int) ⧖ Bool` is a
       pattern-level hole beside a constructor pattern) — MakeTerm
       parity, as in exp. *)
    | INT_TYPE { ConstructorPat("Int", None) }
    | SINT_TYPE { ConstructorPat("SInt", None) }
    | NAT_TYPE { ConstructorPat("Nat", None) }
    | FLOAT_TYPE { ConstructorPat("Float", None) }
    | BOOL_TYPE { ConstructorPat("Bool", None) }
    | STRING_TYPE { ConstructorPat("String", None) }
    | p = name { VarPat(p) }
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
    | p = funConsPat; COLON; t = ascTyp; { AscPat(p, t) } %prec PAT_ASC
    | p = funConsPat; COLON; t = ascTyp; CONCAVE_HOLE; q = patOnlyAtom; { BinHolePat(AscPat(p, t), q) }
    (* Ascribed unit parameter: fun () : T -> e. UNIT lives at the funPat
       level (not nonAscriptingPat), so without this the ascribed form is
       a parse error the editor parser accepts. *)
    | UNIT; COLON; t = ascTyp; { AscPat(TuplePat([]), t) } %prec PAT_ASC
    | UNIT; COLON; t = ascTyp; CONCAVE_HOLE; q = patOnlyAtom; { BinHolePat(AscPat(TuplePat([]), t), q) }

(* KNOWN CONFLICT FAMILIES: 58 shift/reduce states and 3 reduce/reduce
   states, all resolved by menhir's defaults and pinned by the
   MenhirParser/MenhirFuzz/MenhirCorpus differential suites.
   1. Fun parameters (3 states). After `FUN nonAscriptingPat` or a
      parameter-level `p +`, PLUS/CONS/COLON/CONCAVE_HOLE reduce to
      funAddPat/funConsPat rather than to a generic `pat` (r/r: those
      come first in the grammar), so all four stay parameter-level.
      After `FUN UNIT`, COLON shifts into the ascribed-unit parameter
      (s/r). MakeTerm parity.
   2. 52 s/r states on UNIT after a complete exp or pat: `()` could be
      a nullary application of what came before. Shift continues the
      inner exp, which is MakeTerm parity. The `exp ⧖ exp` and
      `pat ⧖ pat` productions add one each.
   3. 4 s/r states on PLUS (and OPEN_PAREN) after `C~T`, where T could
      head a sum without a leading plus. Shift continues the sum.
   4. One r/r state between the two no-leading-plus sum productions
      (bare-ctor head vs general head): identical semantic actions,
      either wins.
   Adding grammar rules? Rerun the three suites; do not trust silence. *)
funConsPat:
    | p = funAddPat; { p }
    | p = funAddPat; CONS; rest = funConsPat; { ConsPat(p, rest) }

(* `+` binds tighter than `::` and associates left, as in `pat`. *)
funAddPat:
    | p = nonAscriptingPat; { p }
    | p = funAddPat; PLUS; q = nonAscriptingPat; { AddPat(p, q) }

funPat:
    | p = funAscElem; { p }
    (* Multi-parameter sugar: fun a, b -> e binds a tuple pattern *)
    | p = funAscElem; COMMA; ps = separated_nonempty_list(COMMA, funAscElem);
      { TuplePat(p :: ps) }

pat:
    | p1 = pat; COLON; t1 = typ;  { AscPat(p1, t1) } %prec PAT_ASC
    | p1 = pat; COLON; t1 = typ; CONCAVE_HOLE; q = patOnlyAtom { BinHolePat(AscPat(p1, t1), q) }
    | p1 = pat; STANDARD; h = pat;  { StandardPat(p1, h) }
    (* | p1 = pat; AS; p2 = pat; { AsPat(p1, p2) } *)
    | p1 = pat; CONS; p2 = pat { ConsPat(p1, p2) } 
    | p1 = pat; CONCAVE_HOLE; p2 = pat { BinHolePat(p1, p2) }
    | p1 = pat; PLUS; p2 = pat { AddPat(p1, p2) }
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
    | c = name { TypVar(c) }
    | INT_TYPE { IntType }
    | SINT_TYPE { SIntType }
    | NAT_TYPE { NatType }
    | FLOAT_TYPE { FloatType }
    | BOOL_TYPE { BoolType }
    | STRING_TYPE { StringType }
    | UNIT { TupleType([]) }
    | QUESTION { UnknownType(EmptyHole) }
    | t = tupleType { t }
    | OPEN_SQUARE_BRACKET; t = typ; CLOSE_SQUARE_BRACKET { ArrayType(t) }
    | OPEN_PAREN; t = typ; CLOSE_PAREN { ParenTyp(t) }
    | t1 = ascTyp; CONCAVE_HOLE; t2 = ascTyp { BinHoleTyp(t1, t2) }

(* NB fun bodies DO swallow `;` (Hazel: fun x -> 1; 2 is
   Fun(x, Seq(1, 2))). Module member boundaries are safe regardless:
   the lexer emits MOD_SEMI for member separators, which no exp
   production consumes. *)
funExp: 
    | FUN; p = funPat; DASH_ARROW; e1 = exp; { Fun (p, e1, None) } %prec BINDER_BODY
    | NAMED_FUN; n = name; p = funPat; DASH_ARROW; e1 = exp { Fun (p, e1, Some(n)) } %prec BINDER_BODY

forallExp:
    | FORALL; p = funPat; DASH_ARROW; e = exp; { ForallExp (p, e) }

existsExp:
    | EXISTS; p = funPat; DASH_ARROW; e = exp; { ExistsExp (p, e) }

(* Proof case: `| <pat> => <proof>`, the PRul analogue of `rul`. *)
prul:
    | TURNSTILE; p = pat; EQUAL_ARROW; pf = proof; { (p, pf) }

proof:
    | QUESTION { EmptyHoleProof }
    | pf1 = proof; SEMI_COLON; pf2 = proof { ProofSeq(pf1, pf2) }
    | OPEN_PAREN; pf = proof; CLOSE_PAREN { ParenProof(pf) }
    | FORALL; p = pat; EQUAL_ARROW; pf = proof { ProofForall(p, pf) } %prec PROOF_PRE
    | ASSUME; x = name; SINGLE_EQUAL; e = exp; EQUAL_ARROW; pf = proof { ProofAssumeNamed(VarPat(x), e, pf) } %prec PROOF_PRE
    | ALIAS; x = pat; SINGLE_EQUAL; e = exp; EQUAL_ARROW; pf = proof { ProofAlias(x, e, pf) } %prec PROOF_PRE
    | GENERALIZE; e = exp; EQUAL_ARROW; pf = proof { ProofGeneralize(e, pf) } %prec PROOF_PRE
    | WITNESS; e = exp; EQUAL_ARROW; pf = proof { ProofWitness(e, pf) } %prec PROOF_PRE
    | OBTAIN; x = pat; WITH; h = name; SINGLE_EQUAL; e = exp; EQUAL_ARROW; pf = proof { ProofObtain(x, VarPat(h), e, pf) } %prec PROOF_PRE
    | HAVE; x = name; SINGLE_EQUAL; e = exp; PROOF; sub = proof; EQUAL_ARROW; pf = proof { ProofHaveNamed(VarPat(x), e, sub, pf) } %prec PROOF_PRE
    | REVERT; e = exp; EQUAL_ARROW; pf = proof { ProofRevert(e, pf) } %prec PROOF_PRE
    | REVERT; e = exp; WITH; v = exp; SINGLE_EQUAL; i = exp; EQUAL_ARROW; pf = proof { ProofRevertWith(e, v, i, pf) } %prec PROOF_PRE
    | REWRITE; eq = exp; END { ProofAxiom(eq) }
    | REWRITELEFT; eq = exp; END { ProofAxiomRev(eq) }
    | REWRITE; eq = exp; WITH; v = exp; SINGLE_EQUAL; i = exp; END { ProofAxiomWith(eq, v, i) }
    | REWRITELEFT; eq = exp; WITH; v = exp; SINGLE_EQUAL; i = exp; END { ProofAxiomRevWith(eq, v, i) }
    | ALGEBRA; e = exp; END { ProofAlgebrite(e) }
    | x = IDENT {
        match x with
        | "step" -> ProofEval
        | "evaluate" -> ProofEvaluate
        | _ -> failwith ("Parse error: not a proof step: " ^ x) }
    | AT; sel = exp; DO; pf = proof; END { ProofFocus(None, sel, pf) }
    | AT; sel = exp; INDEX; n = INT; DO; pf = proof; END { ProofFocus(Some(Bigint.to_int_exn n), sel, pf) }
    | CASES; e = exp; cases = list(prul); END { ProofCases(e, cases) }
    | INDUCTION; e = exp; cases = list(prul); END { ProofInduction(e, cases) }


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
    | QUESTION {EmptyHoleTPat}
    | v = name {VarTPat v}
    | v = CONSTRUCTOR_IDENT {VarTPat v}
    | t1 = tpat; CONCAVE_HOLE; t2 = tpat {BinHoleTPat(t1, t2)}

unExp:
    | MINUS; e = exp {UnOp(Int(Minus), e)} %prec UMINUS
    | L_NOT; e = exp {UnOp(Bool(Not), e)}
    | STANDARD; e = exp {Standard(e)}

tupExpEntry:
    | e = exp {e}
    | l = label; SINGLE_EQUAL; e = exp {TupLabel(Label(l), e)}
    | WILD; SINGLE_EQUAL; e = exp {TupLabel(ExplicitNonlabel, e)}

exp:
    | b = binExp { b }
    | i = INT { Atom (Int i) }
    | f = FLOAT { Atom (Float f) }
    | v = name { Var v }
    | l = LIVELIT_IDENT { LivelitName l }
    (* Base-type keywords are ordinary constructors in exp position
       (HTML's Int/Float/Bool/String nodes) — MakeTerm parity. *)
    | INT_TYPE { Constructor("Int", None) }
    | SINT_TYPE { Constructor("SInt", None) }
    | NAT_TYPE { Constructor("Nat", None) }
    | FLOAT_TYPE { Constructor("Float", None) }
    | BOOL_TYPE { Constructor("Bool", None) }
    | STRING_TYPE { Constructor("String", None) }
    | c = CONSTRUCTOR_IDENT { Constructor(c, None)}
    | l = QUOTED_LABEL { Label(l) }
    | c = CONSTRUCTOR_IDENT; SLASH_TILDE; { Constructor(c, Some(None)) }
    | c = CONSTRUCTOR_IDENT; TILDE; t = typ;  { Constructor(c, Some(Some(t))) }
    | e = exp; COLON; t = typ { Asc(e, t) }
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
    | LET; i = pat; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { Let (i, e1, e2) } %prec LET_EXP
    | USE; t = typ; IN; e = exp { Use(t, e) } %prec LET_EXP
    (* Bare tuples at a let: `let a, b = e in` / `let x = e1, e2 in` *)
    | LET; p = bareTuplePat; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { Let (p, e1, e2) } %prec LET_EXP
    | LET; i = pat; SINGLE_EQUAL; e1 = bareTupleExp; IN; e2 = exp { Let (i, e1, e2) } %prec LET_EXP
    | LET; p = bareTuplePat; SINGLE_EQUAL; e1 = bareTupleExp; IN; e2 = exp { Let (p, e1, e2) } %prec LET_EXP
    | MODULE; i = name; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { ModuleExp(VarPat(i), e1, e2) } %prec LET_EXP
    | MODULE; c = CONSTRUCTOR_IDENT; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { ModuleExp(VarPat(c), e1, e2) } %prec LET_EXP
    | MODULE; i = name; COLON; t = typ; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { ModuleExp(AscPat(VarPat(i), t), e1, e2) } %prec LET_EXP
    | MODULE; c = CONSTRUCTOR_IDENT; COLON; t = typ; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { ModuleExp(AscPat(VarPat(c), t), e1, e2) } %prec LET_EXP
    | i = ifExp { i }
    | TRUE { Atom (Bool true) }
    | f = funExp {f}
    | f = forallExp {f}
    | e = existsExp {e}
    | THEOREM; p = pat; SINGLE_EQUAL; e1 = exp; PROOF; pf = proof; IN; e2 = exp { Theorem (p, e1, pf, e2) } %prec LET_EXP
    | FALSE { Atom (Bool false) }
    | FIX;  p = funPat; DASH_ARROW; e = exp { FixF(p, e) } %prec BINDER_BODY
    | TYP_FUN; t = tpat; DASH_ARROW; e = exp {TypFun(t, e)} %prec BINDER_BODY
    | QUESTION { EmptyHole }
    | a = filterAction; cond = exp; IN; body = exp { Filter(a, cond, body)} %prec LET_EXP
    | TEST; e = exp; END { Test(e) }
    | EXPLORE; e = exp; END { Explore(e, None) }
    | EXPLORE; e = exp; PROOF; pf = proof; END { Explore(e, Some(pf)) }
    | HINT; h = STRING; TEST; e = exp; END { HintedTest(e, Atom(Language.Atom.String(h))) }
    | e1 = exp; AT_SYMBOL; e2 = exp { ListConcat(e1, e2) }
    | e1 = exp; CONS; e2 = exp { Cons(e1, e2) }
    | e1 = exp; SEMI_COLON; e2 = exp { Seq(e1, e2) }
    |  E_EXP; s = STRING; { InvalidExp(s) }
    |  WILD {Deferral}
    |  ANY_EXP { Wildcard(AnyExp) }
    |  ANY_VALUE { Wildcard(AnyValue) }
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

/* Inside module bodies, semicolons are item separators, not Seq operators.
   MOD_ITEM_EXP precedence is higher than SEMI_COLON, so when the parser
   has a complete exp and sees ';', it reduces (treating ';' as a separator)
   rather than shifting (which would try to parse Seq). */
modItemExp:
    | e = exp { e } %prec MOD_ITEM_EXP

modItem:
    | LET; i = pat; SINGLE_EQUAL; e = modItemExp { ModItemLet(i, e) }
    (* Bare tuples, as at an expression let *)
    | LET; p = bareTuplePat; SINGLE_EQUAL; e = modItemExp { ModItemLet(p, e) }
    | LET; i = pat; SINGLE_EQUAL; e = bareTupleExp { ModItemLet(i, e) }
    | LET; p = bareTuplePat; SINGLE_EQUAL; e = bareTupleExp { ModItemLet(p, e) }
    | MODULE; i = name; SINGLE_EQUAL; e = modItemExp { ModItemModule(VarPat(i), e) }
    | MODULE; c = CONSTRUCTOR_IDENT; SINGLE_EQUAL; e = modItemExp { ModItemModule(VarPat(c), e) }
    | MODULE; i = name; COLON; t = typ; SINGLE_EQUAL; e = modItemExp { ModItemModule(AscPat(VarPat(i), t), e) }
    | MODULE; c = CONSTRUCTOR_IDENT; COLON; t = typ; SINGLE_EQUAL; e = modItemExp { ModItemModule(AscPat(VarPat(c), t), e) }
    | TYP; tp = tpat; SINGLE_EQUAL; ty = typ { ModItemType(tp, ty) }
    | e = modItemExp { ModItemExp(e) }

sigItem:
    | LET; p = pat { SigItemLet(p) }
    | TYP; tp = tpat; SINGLE_EQUAL; ty = typ { SigItemType(tp, ty) }

