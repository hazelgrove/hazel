%{
open AST

let exp_label = function
  | LabelName l -> Label l
  | NonLabel -> ExplicitNonlabel
  | LabelHole -> EmptyHole
  | IllSortedLabel t -> InvalidExp t

let pat_label = function
  | LabelName l -> LabelPat l
  | NonLabel -> ExplicitNonlabelPat
  | LabelHole -> EmptyHolePat
  | IllSortedLabel t -> InvalidPat t

let typ_label = function
  | LabelName l -> LabelType l
  | NonLabel -> ExplicitNonlabelType
  | LabelHole -> UnknownType(EmptyHole)
  | IllSortedLabel t -> InvalidTyp t

(* GIVING UP. The parser reads a text as the editor does, or it gives up and
   the editor's own parser takes over, which is only slower. Some texts the
   editor reads as something the AST cannot say, or as the grammar could say
   only with a second copy of its rules. There the grammar reads the plain way,
   and the action looks at the operands and gives up. Test_ParserAgreement
   holds the two parsers to this on random texts. *)
let give_up () = raise Stdlib.Parsing.Parse_error

(* Before a pattern's dot the editor has an expression. The common
   prefix is read as a pattern until the dot decides its sort. *)
let rec qualifier = function
  | VarPat x -> Var x
  | ConstructorPat (c, None) -> Constructor (c, None)
  | ParenPat p -> ParenExp (qualifier p)
  | AscPat (p,t) -> Asc (qualifier p,t)
  | AtomPat a -> Atom a
  | EmptyHolePat -> EmptyHole
  | TuplePat [] -> TupleExp []
  | ApPat (fn,arg) -> ApExp (qualifier fn,qualifier arg)
  | QualifiedPat (e, LabelPat l) -> Dot(e,Label l)
  | TypeParamsPat (f, VarTPat t) -> TypAp (qualifier f, TypVar t)
  | IndicationPat p -> IndicationExp (qualifier p)
  | _ -> give_up ()

(* Match MakeTerm.parse_sum_term: a name in sum position is a Variant, applied
   or not, every other typ a BadEntry. The arguments are then the entries of a
   tuple. (Header must be OCaml.) *)
let sumterm_of_typ (t : typ) : sumterm =
  (* The lexer gives derivation type names the token of a constructor. *)
  let is_free name = Option.is_none (Language.BaseAtom.typ_term_of name) in
  match t with
  | TypVar name when is_free name -> Variant (name, None)
  | TypParamAp (TypVar name, TypTuple ts) when is_free name ->
      Variant (name, Some (TupleType ts))
  | TypParamAp (TypVar name, t) when is_free name -> Variant (name, Some t)
  | t -> BadEntry t

(* A sum with a leading plus, from what follows the plus: one entry, or a sum
   without the plus, which this then is. A parenthesized sum is a ParenTyp, so
   it stays one entry. *)
let led_by_plus t =
  match sumterm_of_typ t with
  | BadEntry (SumTyp _ as sum) -> sum
  (* Only a bare inner sum has entries to give; anything else is one entry. *)
  | entry -> SumTyp [entry]

(* Whether a type contains an unparenthesized form looser than `:` in the
   editor (leading `+`, bare `+` sums, `poly`, `abs`, `rec`, or `⧖`) at its edge
   before a second `:` in mpat. Checking the left side too rejects forms like
   `+A -> Int : Bool`, where MakeTerm and Menhir disagree. *)
let rec open_for_colon = function
  | PolyType (_, _)
  | TypAbsType (_, _)
  | RecType (_, _)
  | SumTyp _
  | BinHoleTyp (_, _) -> true
  | ArrowType (t1, t2)
  | ProdExtension (t1, t2)
  | ModuleProjection (t1, t2)
  | ProdProjection (t1, t2) -> open_for_colon t1 || open_for_colon t2
  | PathLiteral _ | PathAsc _ -> false
  | PathInst (t, _)
  | TypParamAp (t, _) -> open_for_colon t
  | TypTuple _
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
  | LabelType _
  | ExplicitNonlabelType
  | TupLabelType (_, _)
  | IndicationTyp _
  | Sig _ -> false

(* What stands at a type's right end, where an operator after it would meet
   it. *)
type typ_end =
  | InvalidToken
  | OtherTyp

let rec typ_end = function
  | InvalidTyp _ -> InvalidToken
  | ArrowType (_, t) | ProdExtension (_, t) | ProdProjection (_, t) | ModuleProjection (_, t)
  | BinHoleTyp (_, t) | PolyType (_, t) | TypAbsType (_, t) | RecType (_, t) ->
      typ_end t
  | SumTyp entries -> (
      match List.last entries with
      | Some (BadEntry t) -> typ_end t
      | Some (Variant _) | None -> OtherTyp)
  | ParenTyp _ | IntType | SIntType | StringType | FloatType | BoolType
  | NatType | VoidType | UnknownType _ | TupleType _ | ArrayType _ | TypVar _
  | PathLiteral _ | PathInst _ | PathAsc _
  | TypParamAp (_, _) | TypTuple _ | LabelType _ | ExplicitNonlabelType | TupLabelType (_, _)
  | IndicationTyp _ | Sig _ -> OtherTyp

(* A type left of an infix operator. The editor reads an invalid token there as
   an expression, not a type (`x : ^o^ -> C`). *)
let left_typ t =
  match typ_end t with
  | InvalidToken -> give_up ()
  | OtherTyp -> t

(* Types around a `⧖`, likewise. *)
let hole_typ t1 t2 = BinHoleTyp (left_typ t1, left_typ t2)

(* After `.` the editor reads only the first word of `Unknown Internal`. *)
let rec typ_proj_rhs = function
  | UnknownType Internal -> give_up ()
  | IndicationTyp t ->
      ignore (typ_proj_rhs t : typ);
      IndicationTyp t
  | ( ParenTyp _ | IntType | SIntType | StringType | FloatType | BoolType
    | NatType | VoidType | SumTyp _ | UnknownType EmptyHole | TupleType _
    | ArrayType _ | ArrowType (_, _) | BinHoleTyp (_, _) | TypVar _
    | PathLiteral _ | PathInst _ | PathAsc _
    | InvalidTyp _ | TypParamAp (_, _) | TypTuple _ | PolyType (_, _)
    | TypAbsType (_, _) | RecType (_, _) | LabelType _
    | ExplicitNonlabelType | TupLabelType (_, _) | ProdProjection (_, _) | ModuleProjection (_, _)
    | ProdExtension (_, _) | Sig _ ) as t -> t

(* MakeTerm recognizes literal paths only inside call arguments, propagating
   through parentheses, tuples and labels. Reject literals elsewhere so Menhir
   falls back to the editor instead of producing Path(Literal). *)
let rec has_stray_path_literal ~in_arg = function
  | PathLiteral _ -> not in_arg
  | ParenTyp t | IndicationTyp t -> has_stray_path_literal ~in_arg t
  | TupleType ts | TypTuple ts ->
      List.exists ts ~f:(has_stray_path_literal ~in_arg)
  | TupLabelType (l, t) ->
      has_stray_path_literal ~in_arg:false l
      || has_stray_path_literal ~in_arg t
  | TypParamAp (f, arg) ->
      has_stray_path_literal ~in_arg:false f
      || has_stray_path_literal ~in_arg:true arg
  | ArrayType t | PolyType (_, t) | TypAbsType (_, t) | RecType (_, t) ->
      has_stray_path_literal ~in_arg:false t
  | ArrowType (a, b) | ProdExtension (a, b) | ModuleProjection (a, b)
  | ProdProjection (a, b) | PathInst (a, b) | PathAsc (a, b)
  | BinHoleTyp (a, b) ->
      has_stray_path_literal ~in_arg:false a
      || has_stray_path_literal ~in_arg:false b
  | SumTyp entries ->
      List.exists entries ~f:(function
        | Variant (_, Some t) -> has_stray_path_literal ~in_arg:true t
        | Variant (_, None) -> false
        | BadEntry t -> has_stray_path_literal ~in_arg:false t)
  (* Signature items check their own types at their own rules. *)
  | Sig _
  | IntType | SIntType | StringType | FloatType | BoolType | NatType
  | VoidType | UnknownType _ | TypVar _ | InvalidTyp _ | LabelType _
  | ExplicitNonlabelType -> false

let check_typ t =
  if has_stray_path_literal ~in_arg:false t then give_up () else t

(* A sum with no leading `+`. *)
let sum_of head rest =
  let entries = head :: rest in
  List.iter (List.drop_last_exn entries) ~f:(function
    | BadEntry t -> ignore (left_typ t : typ)
    | Variant (_, _) -> ());
  SumTyp entries

(* Whether an operand of a pattern, or the end of its type, is an invalid
   token. *)
let rec has_invalid = function
  | InvalidPat _ -> true
  | ConsPat (p1, p2) -> has_invalid p1 || has_invalid p2
  (* hole_pat already checked both sides. Only the two patOnlyAtom rules
     build a hole directly, with an unchecked ascription and a literal. *)
  | BinHolePat ((AscPat _ as p), AtomPat _) -> has_invalid p
  | BinHolePat _ -> false
  | TypeParamsPat (p, _) | ApPat (p, _) -> has_invalid p
  | AscPat (p, t) -> (
      match typ_end t with
      | InvalidToken -> true
      | OtherTyp -> has_invalid p)
  | ParenPat _ | EmptyHolePat | WildPat | AtomPat _ | VarPat _
  | QualifiedPat _ | ConstructorPat (_, _) | TuplePat _ | ListPat _ | TupLabelPat (_, _)
  | LabelPat _ | IndicationPat _ | ExplicitNonlabelPat -> false

(* Patterns around a `⧖`. The editor reads an invalid token next to one as an
   expression. *)
let hole_pat p1 p2 =
  if has_invalid p1 || has_invalid p2 then give_up ()
  else BinHolePat (p1, p2)

(* So for a binder, and there an explicit hole too: loading takes the `?` of
   `poly ? ⧖ x -> t` for the grout beside it and drops it. *)
let has_hole_or_invalid = function
  | InvalidTPat _ | EmptyHoleTPat -> true
  | BinHoleTPat _ -> false (* hole_tpat checked both operands *)
  | VarTPat _ | ParamTPat _ | TupleTPat _ | ParenTPat _ -> false

let hole_tpat t1 t2 =
  if has_hole_or_invalid t1 || has_hole_or_invalid t2 then give_up ()
  else BinHoleTPat (t1, t2)

(* A pattern left of `::` or `:`. After an ascription to a type that is looser
   than those, the editor reads them inside the type: `x : rec t -> t :: y`. *)
let left_pat = function
  | AscPat (_, t) as p -> if open_for_colon t then give_up () else p
  | ( ConsPat (_, _) | TypeParamsPat (_, _) | ApPat (_, _) | BinHolePat (_, _) | InvalidPat _
    | ParenPat _ | EmptyHolePat | WildPat | AtomPat _ | VarPat _
    | QualifiedPat _ | ConstructorPat (_, _) | TuplePat _ | ListPat _ | TupLabelPat (_, _)
    | LabelPat _ | IndicationPat _ | ExplicitNonlabelPat ) as p -> p

(* What stands at an expression's right end, likewise. *)
type exp_end =
  | Ascription of typ
  | BodyAfterIn (* of `let`, and of every other form with an `in` *)
  | OtherExp

let rec exp_end = function
  | Asc (_, t) -> Ascription t
  | Let (_, _, _) | Theorem (_, _, _) | Use (_, _) | TyAlias (_, _, _)
  | ModuleExp (_, _, _) | Filter (_, _, _) -> BodyAfterIn
  | BinExp (_, _, e) | BinHole (_, e) | UnOp (_, e) | Cons (_, e)
  | ListConcat (_, e) | PipelineExp (_, e) | TupleExtension (_, e) | Seq (_, e)
  | Dot (_, e) | If (_, _, e) | Fun (_, e, _) | ForallExp (_, e) | FixF (_, e)
  | TypFun (_, e) | TupLabel (_, e) -> exp_end e
  | ParenExp _ | Atom _ | Var _ | LivelitName _ | Constructor (_, _)
  | ListExp _ | TupleExp _ | CaseExp (_, _) | Label _
  | ExplicitNonlabel | ApExp (_, _) | EmptyHole | BuiltinFun _ | Undefined
  | Test _ | HintedTest (_, _) | Deferral | TypAp (_, _)
  | InvalidExp _ | DynamicErrorHole (_, _) | IndicationExp _ | Module _ -> OtherExp

(* An expression left of an infix operator: as left_pat. *)
let left_exp e =
  match exp_end e with
  | Ascription t when open_for_colon t -> give_up ()
  | Ascription _ | BodyAfterIn | OtherExp -> e

(* An expression before an argument. After a bare ascription the editor reads
   that as more of the type: `x : A@<B>`, `x : A(1)`. *)
let after_asc e =
  match exp_end e with
  | Ascription _ -> give_up ()
  | BodyAfterIn | OtherExp -> e

(* Expressions around a `⧖`. After a bare ascription the editor reads what
   follows as a type, `1 : Int ⧖ y`. *)
let hole_exp e1 e2 =
  match exp_end e1 with
  | Ascription _ -> give_up ()
  | BodyAfterIn | OtherExp -> BinHole (e1, e2)

(* The entries of a list or tuple. A body after `in` takes in the comma after
   it: `[let x = 1 in x, 2]` holds one element. *)
let entries es =
  List.iter (List.drop_last es |> Option.value ~default:[]) ~f:(fun e ->
      match exp_end e with
      | BodyAfterIn -> give_up ()
      | Ascription _ | OtherExp -> ());
  es

(* An expression as a module's member. The editor reads a member that starts
   with `let`, `type` or `module` as a definition, `in` or not. *)
let mod_exp e =
  match e with
  | Let (_, _, _) | TyAlias (_, _, _) | ModuleExp (_, _, _) -> give_up ()
  | Asc (_, _) | ParenExp _ | Atom _ | Var _ | LivelitName _ | Constructor (_, _)
  | ListExp _ | TupleExp _ | BinExp (_, _, _) | UnOp (_, _)
  | Theorem (_, _, _) | Fun (_, _, _) | ForallExp (_, _)
  | CaseExp (_, _) | Label _ | ExplicitNonlabel | TupLabel (_, _) | Dot (_, _)
  | ApExp (_, _) | PipelineExp (_, _) | FixF (_, _) | EmptyHole
  | BinHole (_, _) | Filter (_, _, _) | BuiltinFun _ | Undefined | Seq (_, _)
  | Test _ | HintedTest (_, _) | Deferral | TypFun (_, _) | Cons (_, _)
  | ListConcat (_, _) | If (_, _, _) | InvalidExp _ | TypAp (_, _)
  | DynamicErrorHole (_, _) | Use (_, _) | IndicationExp _
  | TupleExtension (_, _) | Module _ -> ModItemExp e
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
%token <string> PROJECTOR_INVOKE
%token <string> LIVELIT_IDENT
%token MOD_SEMI
%token TYP
%token TYP_FUN
%token TYP_ABS
%token FIX
%token WILD
%token QUESTION
%token AT_SYMBOL
%token TYP_AP_SYMBOL
%token CONS
%token TEST
%token HINT
%token HINT_TEST
%token ERROR_HOLE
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
%token DOT DOUBLE_DOT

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
%nonassoc IF_EXP

/* Flat sequences - tighter than structural forms */
%right SEMI_COLON

/* Concave grout (the `⧖` operator-hole marker): the editor molds it at
   Precedence.concave_grout in every sort — looser than every binary
   operator, tighter than `;` and the structural forms (let/fun/if/case
   bodies absorb it). Type arrows and sums are tighter than the hole
   (a sum's terms cannot contain one), and binder bodies absorb it, as
   in the editor; Test_Menhir's ConcaveMarker group pins each case.
   BINDER_BODY: the arrow-bodied binders (fun/fix/typfun, poly/abs/rec)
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
   An expression ascription's type does not take in a hole: hole_exp gives up
   on `1 : Int ⧖ y`. PAT_ASC also lets a type-level `->` or `...` shift instead of
   closing the ascription early; the COLON token is declared later, tighter
   than binops, so `a ++ b:T` still attaches to `b`.
   TYP_END: likewise, where a type could end, after a leading plus or in an
   expression ascription, a type operator goes on with it. */
%nonassoc PAT_ASC TYP_END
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

%left OPEN_PAREN UNIT
%left DOT

%token SLASH_TILDE

%type <AST.exp> exp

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
    | e1 = exp; b = binOp; e2 = exp { BinExp (left_exp e1, b, e2) }

/* Identifiers in expression, pattern, and expression/pattern-label positions:
   type-position-only keywords (`abs`, `poly`, `rec`) lex as their own tokens
   for type syntax, so they are also accepted as ordinary names here for
   MakeTerm parity (avoiding SLOW PARSE fallback). */
expIdent:
    | i = IDENT { i }
    | TYP_ABS { "abs" }
    | POLY { "poly" }
    | REC { "rec" }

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
    | l = IDENT { LabelName l }
    | l = CONSTRUCTOR_IDENT { LabelName l }
    | l = QUOTED_LABEL { LabelName l }
    | WILD { NonLabel }
    | QUESTION { LabelHole }
    (* Ill-sorted labels appear in error-demo slides: (1="hello") *)
    | i = INT {
        let literal = Bigint.to_string i in
        (* The editor keeps the spelling, such as `007`. *)
        if $endofs(i) - $startofs(i) <> String.length literal then give_up ();
        IllSortedLabel literal
      }

/* The keywords of types only are names here, as in expIdent. */
expLabel:
    | l = label { l }
    | TYP_ABS { LabelName "abs" }
    | POLY { LabelName "poly" }
    | REC { LabelName "rec" }

tupTypeEntry:
    | t = typ {t}
    | l = pathLiteral { l }
    | l = label; SINGLE_EQUAL; t = pathLiteral { TupLabelType(typ_label(l), t) }
    | l = label; SINGLE_EQUAL; t = typ { TupLabelType(typ_label(l), t) }

%inline tupleType:
    | OPEN_PAREN; hd = tupTypeEntry; COMMA; types = separated_nonempty_list(COMMA, tupTypeEntry); CLOSE_PAREN { ParenTyp(TupleType(hd :: types)) }


(* What a type function is applied to between the parentheses, as
   MakeTerm.typ_args reads it: one type (a bare `_` defers it), a labeled
   argument, which is a tuple of one label, or several of these. *)
%inline typArgs:
    | t = typ { t }
    | l = label; SINGLE_EQUAL; t = typ { TupleType([TupLabelType(typ_label(l), t)]) }
    | hd = tupTypeEntry; COMMA; ts = separated_nonempty_list(COMMA, tupTypeEntry) { TypTuple(hd :: ts) }

(* A labeled one-field tuple type, `(l=t)` or `(_=t)`. Every position that
   reads a parenthesized type reads this too; a constructor's argument takes
   it bare. *)
%inline labeledSingletonTyp:
    | OPEN_PAREN; l = label; SINGLE_EQUAL; t = typ; CLOSE_PAREN { TupleType([TupLabelType(typ_label(l), t)]) }

(* A list type. Its brackets enclose the element as parens do, so what
   parens read bare, brackets do too: a comma makes the element a tuple type
   (`[Int, String]` is a list of pairs) and a labeled entry a one-field one
   (`[a=Int]`). MakeTerm reads them so, and the printer writes them so. *)
%inline listTyp:
    | OPEN_SQUARE_BRACKET; t = typ; CLOSE_SQUARE_BRACKET { ArrayType(t) }
    | OPEN_SQUARE_BRACKET; hd = tupTypeEntry; COMMA; types = separated_nonempty_list(COMMA, tupTypeEntry); CLOSE_SQUARE_BRACKET { ArrayType(TupleType(hd :: types)) }
    | OPEN_SQUARE_BRACKET; l = label; SINGLE_EQUAL; t = typ; CLOSE_SQUARE_BRACKET { ArrayType(TupleType([TupLabelType(typ_label(l), t)])) }

(* Atomic types: the same as a type, as the head of a sum with no leading plus,
   and in a fun parameter's ascription (ascTyp). *)
typAtom:
    | T_TYP; s = STRING { InvalidTyp(s) }
    | s = INVALID { InvalidTyp(s) }
    | t = baseTyp { t }
    | UNKNOWN; INTERNAL { UnknownType(Internal) }
    | QUESTION { UnknownType(EmptyHole) }
    (* A deferred slot of a type application, `T(String, _)`. Anywhere else
       Conversion makes it an invalid type, as MakeTerm does. *)
    | WILD { ExplicitNonlabelType }
    | l = QUOTED_LABEL { LabelType(l) }
    | UNIT { TupleType([]) }
    | OPEN_PAREN; t = typ; CLOSE_PAREN { ParenTyp(t) }
    | OPEN_PAREN; p = typ; COLON; s = typ; CLOSE_PAREN { PathAsc(p,s) }
    | t = labeledSingletonTyp { ParenTyp(t) }
    | t = listTyp { t }

/* Concave grout is the loosest type operator, as in the editor, so a
   chain of holes sits outside everything else: sums, arrows and `...`
   (Test_Menhir's ConcaveMarker group). */
typ:
    | t = typ_no_hole { t }
    | t1 = typ; CONCAVE_HOLE; t2 = typ_no_hole { hole_typ t1 t2 }

/* ProdExtension (`...`) looser than arrow/projection/sum. */
typ_no_hole:
    | t1 = typ_inner; TUPLE_EXTENSION; t2 = typ_no_hole { ProdExtension(left_typ t1, t2) }
    | t = typ_inner { t } %prec TYP_END

(* A type with no infix operator, sum or binder at its top. *)
%inline typ_operand:
    | t = typAtom { t }
    | c = CONSTRUCTOR_IDENT { TypVar(c) }
    | c = IDENT { TypVar(c) }
    | PROJECTOR_INVOKE; OPEN_PAREN; t = typ; CLOSE_PAREN; { t }
    | t = tupleType { t }
    | OPEN_TRIPLE_CURLY; t = typ; CLOSE_TRIPLE_CURLY { IndicationTyp(t) }
    | OPEN_CURLY; items = separated_list(MOD_SEMI, sigItem); CLOSE_CURLY { Sig(items) }

(* Module paths and type projections bind more tightly than application.
   `A -> M.T(Int)` is `A -> ((M.T)(Int))`. *)
typ_proj:
    | t = typ_operand { t }
    | t1 = typ_proj; DOT; t2 = typ_operand { ModuleProjection(left_typ t1, typ_proj_rhs t2) }
    | t1 = typ_proj; DOUBLE_DOT; t2 = typ_operand { ProdProjection(left_typ t1, typ_proj_rhs t2) }
    | t = typ_proj; OPEN_PAREN; arg = pathOrType; CLOSE_PAREN { TypParamAp(left_typ t, arg) }
    | p = typ_proj; TYP_AP_SYMBOL; a = typArgs; GREATER_THAN { PathInst(left_typ p, a) }
    (* At the close of @<...> the token >. ends the instantiation and
       projects. In an expression inside the argument it still compares. *)
    | p = typ_proj; TYP_AP_SYMBOL; a = typArgs; GREATER_THAN_FLOAT; t = typ_operand
        { ModuleProjection(PathInst(left_typ p, a), typ_proj_rhs t) }
    (* In F@<A>..x the lexer has taken the first projection dot into >. *)
    | p = typ_proj; TYP_AP_SYMBOL; a = typArgs; _gt = GREATER_THAN_FLOAT; _dot = DOT; t = typ_operand
        { if $endofs(_gt) <> $startofs(_dot) then give_up ();
          ProdProjection(PathInst(left_typ p, a), typ_proj_rhs t) }

(* A value call in a module path and a type application share parentheses.
   Only a value path can include constants and explicit signature views. *)
%inline pathOrType:
    | a = typArgs { a }
    | l = pathLiteral { l }
    | l = label; SINGLE_EQUAL; t = pathLiteral { TupleType([TupLabelType(typ_label(l), t)]) }

pathLiteral:
    | OPEN_PAREN; l = pathLiteral; CLOSE_PAREN { ParenTyp(l) }
    | i = INT { PathLiteral (Int i) }
    | f = FLOAT { PathLiteral (Float f) }
    | s = STRING { PathLiteral (String s) }
    | TRUE { PathLiteral (Bool true) }
    | FALSE { PathLiteral (Bool false) }

(* A binder type. `body` is the type sort its body is of. *)
%inline binderTyp(body):
    | POLY; a = polyTpat; DASH_ARROW; t = body { PolyType(a, t) } %prec BINDER_BODY
    | TYP_ABS; a = polyTpat; DASH_ARROW; t = body { TypAbsType(a, t) } %prec BINDER_BODY
    | REC; c = tpat; DASH_ARROW; t = body { RecType(c, t) } %prec BINDER_BODY

(* The entries of a no-lead sum: constructor forms, applied or not, and the
   other types MakeTerm accepts there (`? + A`, `` `a` + b ``), classified by
   sumterm_of_typ. `+` is tighter than `->` and `...`, so an entry holds neither
   of them bare: `A + B -> C` is `(A + B) -> C`. A binder's body takes in every
   `+` after it, so a binder is the last entry. Inline the entry so after
   a constructor's `~`, PLUS shifts into the sum before TYP_END can reduce
   a plain type or end the sum. *)
%inline noLeadSumTerm:
    | t = typ_proj { sumterm_of_typ t }

noLeadSumRest:
    | v = noLeadSumTerm { [v] } %prec TYP_END
    | v = noLeadSumTerm; PLUS; rest = noLeadSumRest { v :: rest }
    | t = binderTyp(typ) { [BadEntry t] }

(* The body every typ_inner variant shares; `self` is the variant itself, so
   recursive positions stay in the same variant, and `outer` is the variant's
   whole type, `...` and holes included, which a binder's body takes. *)
%inline typ_core(self, outer):
    | t = typ_proj { t } %prec TYP_END
    | t = binderTyp(outer) { t }
    | t1 = self; DASH_ARROW; t2 = self { ArrowType(left_typ t1, t2) }

typ_inner:
    | t = typ_core(typ_inner, typ) { t }
    (* A leading plus. What follows is one entry, or a sum without it, whose
       entries are then this one's: `+ A + B -> C` is `+ ((A + B) -> C)`. *)
    | PLUS; t = typ_no_hole { led_by_plus t }
    (* Sums without the leading plus: `Nil + Cons(Int, T)`. LR tells the head
       from a plain typ on the PLUS lookahead. *)
    | h = noLeadSumTerm; PLUS; rest = noLeadSumRest { sum_of h rest }

(* An expression ascription's type: typ without a top-level sum.
   MakeTerm ends an expression ascription before `+` (`x : SInt + 1` is
   `(x : SInt) + 1`, and `x : A ... B + C` is `(x : A ... B) + C`), so the
   sum reading must not be on offer here, after `...` either. Nor with a
   leading plus: `x : + A` is `(x : ?) + A`. *)
exp_asc_typ:
    | t1 = exp_asc_typ_inner; TUPLE_EXTENSION; t2 = exp_asc_typ { ProdExtension(left_typ t1, t2) }
    | t = exp_asc_typ_inner { t } %prec TYP_END

(* A binder's body there takes in a following hole, as any binder's does:
   `x : rec t -> t ⧖ u` is all one type. *)
exp_asc_body:
    | t = exp_asc_typ { t }
    | t1 = exp_asc_body; CONCAVE_HOLE; t2 = exp_asc_typ { hole_typ t1 t2 }

exp_asc_typ_inner:
    | t = typ_core(exp_asc_typ_inner, exp_asc_body) { t }

tupPatEntry:
    | p = pat {p}
    | l = expLabel; SINGLE_EQUAL; p = pat { TupLabelPat(pat_label(l), p) }

nonAscriptingPat:
    | OPEN_TRIPLE_CURLY; p = pat; CLOSE_TRIPLE_CURLY { IndicationPat(p) }
    (* Trigger unwrap lives HERE (single home): every pat route,
       including fun params and ap heads/args, passes through. *)
    | PROJECTOR_INVOKE; OPEN_PAREN; p = pat; CLOSE_PAREN; { p }
    | OPEN_PAREN; p = pat; CLOSE_PAREN { ParenPat(p) }
    | OPEN_PAREN; l = expLabel; SINGLE_EQUAL; p = pat; CLOSE_PAREN { ParenPat(TuplePat([TupLabelPat(pat_label(l), p)])) }
    | OPEN_PAREN; p = tupPatEntry; COMMA; pats = separated_nonempty_list(COMMA, tupPatEntry); CLOSE_PAREN { ParenPat(TuplePat(p :: pats)) }
    |  P_PAT; s = STRING { InvalidPat(s) }
    | s = INVALID { InvalidPat(s) }
    | WILD { WildPat }
    | UNIT { TuplePat([]) }
    | QUESTION { EmptyHolePat }
    /* Standalone quoted label — MakeTerm accepts `a` as Label in pat sort. */
    | l = QUOTED_LABEL { LabelPat(l) }
    | OPEN_SQUARE_BRACKET; l = separated_list(COMMA, pat); CLOSE_SQUARE_BRACKET; { ListPat(l) }
    | c = CONSTRUCTOR_IDENT { ConstructorPat(c, None)}
    | c = CONSTRUCTOR_IDENT; TILDE; t = typ_no_hole;  { AscPat(ConstructorPat(c, None), check_typ t) }
    (* Base-type keywords are ordinary constructors in pat position too
       (JSON's Int/Float/Bool/String cases; `let (x : Int) ⧖ Bool` is a
       pattern-level hole beside a constructor pattern) — MakeTerm
       parity, as in exp. *)
    | n = baseTypName { ConstructorPat(n, None) }
    | p = expIdent { VarPat(p) }
    | i = INT { AtomPat (Int i) }
    | f = FLOAT { AtomPat (Float f) }
    | s = STRING { AtomPat (String s)}
    | TRUE {AtomPat (Bool true)}
    | FALSE {AtomPat (Bool false)}

(* A pattern an argument can follow. After a bare ascription the editor reads
   the argument as more of the type, so there is no reading of `x : T(y)`. *)
appliedPat:
    | p = nonAscriptingPat { p }
    | f = appliedPat; p = patArgs { ApPat(f, p) }
    | p = appliedPat; DOT; name = expLabel { QualifiedPat(qualifier p, pat_label name) }
    | f = appliedPat; TYP_AP_SYMBOL; tp = polyTpat; GREATER_THAN { TypeParamsPat(f, tp) }

%inline patArgs:
    | OPEN_PAREN; a = pat; CLOSE_PAREN { a }
    | UNIT { TuplePat([]) }
    (* Several arguments, labels allowed: `Down(x, y)`, `Some(value=v, count=c)`,
       as for expressions. *)
    | OPEN_PAREN; a = tupPatEntry; COMMA; tl = separated_nonempty_list(COMMA, tupPatEntry); CLOSE_PAREN { TuplePat(a :: tl) }
    (* One labeled argument, as the printer writes it: `A(x=p)`, `A(_=p)`. *)
    | OPEN_PAREN; l = expLabel; SINGLE_EQUAL; a = pat; CLOSE_PAREN { TuplePat([TupLabelPat(pat_label(l), a)]) }

(* Patterns have no operators: a minus is part of the literal, as in the editor
   (MakeTerm.pat_term). No argument can follow: the editor reads `-5(x)` as a
   minus before `5(x)`, a hole that the AST cannot say. *)
negativePat:
    | MINUS; i = INT { AtomPat (Int (Bigint.neg i)) }
    | MINUS; f = FLOAT { AtomPat (Float (Float.neg f)) }

(* One fun parameter, optionally ascribed. The ascription binds to the
   ELEMENT (MakeTerm parity: fun a, b : T -> e ascribes only b). Bare
   cons chains are legal params in Hazel (fun x :: y -> ...). *)
funAscElem:
    | p = funHoleChain; { p }
    (* Labeled parameter: fun label=l, value=v -> ... *)
    | l = expLabel; SINGLE_EQUAL; p = funHoleChain; { TupLabelPat(pat_label(l), p) }

(* Concave grout between parameters (`fun x ⧖ y -> e`): looser than
   cons, as in `pat`, and left-nested like the other sorts' chains. A
   hole right after an ascription goes into the type instead (PAT_ASC),
   unless the parameter is parenthesized: `fun (x : Int) ⧖ y -> e`. *)
funHoleChain:
    | p = funAscAtom; { p }
    | p = funHoleChain; CONCAVE_HOLE; q = funAscAtom; { hole_pat p q }

funAscAtom:
    | p = funConsPat; { p }
    | p = funConsElem; COLON; t = ascTyp; CONCAVE_HOLE; q = patOnlyAtom; { BinHolePat(AscPat(left_pat p, check_typ t), q) }

(* Ascription binds tighter than cons, so it attaches to the cons element:
   `fun p : T :: q ->` is ConsPat(AscPat(p,T), q), as MakeTerm reads it.
   Left-recursive because asc is left-associative. *)
funConsElem:
    | p = appliedPat; { p }
    | p = negativePat; { p }
    | p = funConsElem; COLON; t = ascTyp; { AscPat(left_pat p, check_typ t) } %prec PAT_ASC

funConsPat:
    | p = funConsElem; { p }
    | p = funConsElem; CONS; rest = funConsPat; { ConsPat(left_pat p, rest) }

funPat:
    | p = funHoleChain; { p }
    (* A lone labeled parameter is a one-field tuple: `fun a=x -> e` *)
    | l = expLabel; SINGLE_EQUAL; p = funHoleChain; { TuplePat([TupLabelPat(pat_label(l), p)]) }
    (* Multi-parameter sugar: fun a, b -> e binds a tuple pattern *)
    | p = funAscElem; COMMA; ps = separated_nonempty_list(COMMA, funAscElem);
      { TuplePat(p :: ps) }

pat:
    | p1 = pat; COLON; t1 = typ;  { AscPat(left_pat p1, check_typ t1) } %prec PAT_ASC
    | p1 = pat; COLON; t1 = typ; CONCAVE_HOLE; q = patOnlyAtom { BinHolePat(AscPat(left_pat p1, check_typ t1), q) }
    (* | p1 = pat; AS; p2 = pat; { AsPat(p1, p2) } *)
    | p1 = pat; CONS; p2 = pat { ConsPat(left_pat p1, p2) }
    | p1 = pat; CONCAVE_HOLE; p2 = pat { hole_pat p1 p2 }
    | p = appliedPat; { p }
    | p = negativePat; { p }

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
    | TURNSTILE; p1 = tupPatEntry; COMMA; ps = separated_nonempty_list(COMMA, tupPatEntry); EQUAL_ARROW; e = exp; { (TuplePat(p1 :: ps), e) }
    | TURNSTILE; l = expLabel; SINGLE_EQUAL; p = pat; EQUAL_ARROW; e = exp; { (TuplePat([TupLabelPat(pat_label(l), p)]), e) }

case:
    | CASE; e = exp; l = list(rul); END; { CaseExp(e, l) }

(* Types legal in a fun-parameter ascription without parentheses: no
   top-level arrow, so the -> after the ascription always closes the fun.
   Arrow-typed ascriptions need parens: fun f : (A -> B) -> ... *)
ascTyp:
    | t = typ_proj { t }
    (* Binder types in ascription position: fun f : poly c -> (c -> c) -> …
       — the poly body is an ascTyp so the NEXT arrow stays the fun's. *)
    | t = binderTyp(ascTyp) { t }
    | t1 = ascTyp; CONCAVE_HOLE; t2 = ascTyp { hole_typ t1 t2 }

(* A fun body takes in a following `;`, as in Hazel: `fun x -> 1; 2` is
   Fun(x, Seq(1, 2)). Module members aren't affected: the lexer emits
   MOD_SEMI between them, which no exp production consumes. *)
funExp: 
    | FUN; p = funPat; DASH_ARROW; e1 = exp; { Fun (p, e1, None) } %prec BINDER_BODY
    | NAMED_FUN; name = expIdent; p = funPat; DASH_ARROW; e1 = exp { Fun (p, e1, Some(name)) } %prec BINDER_BODY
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
    | v = IDENT; OPEN_PAREN; ps = separated_nonempty_list(COMMA, tpat); CLOSE_PAREN {ParamTPat(v, ps)}
    | v = CONSTRUCTOR_IDENT; OPEN_PAREN; ps = separated_nonempty_list(COMMA, tpat); CLOSE_PAREN {ParamTPat(v, ps)}
    | v = IDENT {VarTPat v}
    | v = CONSTRUCTOR_IDENT {VarTPat v}
    | t1 = tpat; CONCAVE_HOLE; t2 = tpat { hole_tpat t1 t2 }
    | OPEN_PAREN; t = tpat; CLOSE_PAREN {ParenTPat(t)}

(* `poly a, b -> t`, `abs a, b -> t` and `typfun a, b -> e` allow a comma-separated list of
   binders directly, with optional parens around the list (`poly (a, b) -> t`).
   A single tpat collapses to a bare tpat; two or more become a `TupleTPat`. *)
polyTpat:
    | t = tpat { t }
    | t = tpat; COMMA; ts = separated_nonempty_list(COMMA, tpat) { TupleTPat(t :: ts) }
    | t = parenTpats { t }

(* A binder list in parentheses, `(a, b)`, or in several, `((a, b))`. *)
parenTpats:
    | OPEN_PAREN; t = tpat; COMMA; ts = separated_nonempty_list(COMMA, tpat); CLOSE_PAREN { ParenTPat(TupleTPat(t :: ts)) }
    | OPEN_PAREN; t = parenTpats; CLOSE_PAREN { ParenTPat(t) }

unExp:
    | MINUS; e = exp {UnOp(Int(Minus), e)} %prec UMINUS
    | L_NOT; e = exp {UnOp(Bool(Not), e)}

tupExpEntry:
    | e = exp {e}
    | l = expLabel; SINGLE_EQUAL; e = exp {TupLabel(exp_label(l), e)}

exp:
    | b = binExp { b }
    | PROJECTOR_INVOKE; OPEN_PAREN; e = exp; CLOSE_PAREN { e }
    | e1 = exp; CONCAVE_HOLE; e2 = exp { hole_exp e1 e2 }
    | i = INT { Atom (Int i) }
    | f = FLOAT { Atom (Float f) }
    | v = expIdent { Var v }
    | l = LIVELIT_IDENT { LivelitName l }
    (* Base-type keywords are ordinary constructors in exp position
       (HTML's Int/Float/Bool/String nodes) — MakeTerm parity. *)
    | n = baseTypName { Constructor(n, None) }
    | c = CONSTRUCTOR_IDENT { Constructor(c, None)}
    | l = QUOTED_LABEL { Label(l) }
    | c = CONSTRUCTOR_IDENT; SLASH_TILDE; { Constructor(c, Some(None)) }
    | c = CONSTRUCTOR_IDENT; TILDE; t = typ_no_hole;  { Constructor(c, Some(Some(check_typ t))) }
    | e = exp; COLON; t = exp_asc_typ { Asc(left_exp e, check_typ t) }
    | s = STRING { Atom (String s)}
    | OPEN_TRIPLE_CURLY; e = exp; CLOSE_TRIPLE_CURLY { IndicationExp(e) }
    | OPEN_PAREN; e = exp; CLOSE_PAREN { ParenExp(e) }
    | OPEN_PAREN; e = tupExpEntry; COMMA; l = separated_nonempty_list(COMMA, tupExpEntry); CLOSE_PAREN { ParenExp(TupleExp(entries (e :: l))) }
    | OPEN_PAREN; l = expLabel; SINGLE_EQUAL; e = exp; CLOSE_PAREN { ParenExp(TupleExp([TupLabel(exp_label(l), e)])) }
    | UNIT { TupleExp([]) }
    | c = case { c }
    | OPEN_SQUARE_BRACKET; e = separated_list(COMMA, exp); CLOSE_SQUARE_BRACKET { ListExp(entries e) }
    | f = exp; OPEN_PAREN; a = exp; CLOSE_PAREN { ApExp(after_asc f, a) }
    | f = exp; OPEN_PAREN; a = tupExpEntry; COMMA; tl = separated_nonempty_list(COMMA, tupExpEntry); CLOSE_PAREN { ApExp(after_asc f, TupleExp(entries (a :: tl))) }
    | e1 = exp; PIPELINE; e2 = exp { PipelineExp(left_exp e1, e2) }
    | f = exp; UNIT { ApExp(after_asc f, TupleExp([])) }
    | f = exp; OPEN_PAREN; l = expLabel; SINGLE_EQUAL; e = exp; CLOSE_PAREN { ApExp(after_asc f, TupleExp([TupLabel(exp_label(l), e)])) }
    | LET; i = pat; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { Let (i, e1, e2) } %prec LET_EXP
    | THEOREM; i = pat; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { Theorem(i, e1, e2) } %prec LET_EXP
    | USE; t = typ; IN; e = exp { Use(check_typ t, e) } %prec LET_EXP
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
    | TYP_FUN; t = polyTpat; DASH_ARROW; e = exp {TypFun(t, e)} %prec BINDER_BODY
    | QUESTION { EmptyHole }
    | a = filterAction; cond = exp; IN; body = exp { Filter(a, cond, body)} %prec LET_EXP
    | TEST; e = exp; END { Test(e) }
    (* HINT_TEST: see open_hints in the lexer. *)
    | HINT; hint = exp; HINT_TEST; e = exp; END { HintedTest(e, hint) }
    | e1 = exp; AT_SYMBOL; e2 = exp { ListConcat(left_exp e1, e2) }
    | e1 = exp; CONS; e2 = exp { Cons(left_exp e1, e2) }
    | e1 = exp; SEMI_COLON; e2 = exp { Seq(left_exp e1, e2) }
    |  E_EXP; s = STRING; { InvalidExp(s) }
    | s = INVALID { InvalidExp(s) }
    |  WILD {Deferral}
    | e = exp; TYP_AP_SYMBOL; ty = typArgs; GREATER_THAN; { TypAp(after_asc e, check_typ ty) }
    | e = exp; TYP_AP_SYMBOL; ty = typArgs; GREATER_THAN_FLOAT; label = exp
        { Dot(TypAp(after_asc e, check_typ ty), label) } %prec DOT
    | TYP; tp = tpat; SINGLE_EQUAL; ty = typ; IN; e = exp {TyAlias(tp, check_typ ty, e)} %prec LET_EXP
    | ERROR_HOLE; e = exp; QUESTION; s = QUOTED_LABEL; GREATER_THAN; GREATER_THAN {
        (* Conversion runs after the parser's fallback handler. Only pass it
           names that decode to an error. *)
        match Language.InvalidOperationError.t_of_sexp (Sexp.Atom s) with
        | exception Sexplib.Conv.Of_sexp_error _ -> give_up ()
        | _ -> DynamicErrorHole (e, s)
      }
    | UNDEF; {Undefined}
    | u = unExp { u }
    | e1 = exp; TUPLE_EXTENSION; e2 = exp { TupleExtension(left_exp e1, e2) } %prec PLUS
    | e1 = exp; DOT; e2 = exp { Dot(e1, e2) }
    | OPEN_CURLY; items = separated_list(MOD_SEMI, modItem); CLOSE_CURLY { Module(items) }

/* The bare tuples of a let or member, shared by both. Inlined, so the
   automaton is the same as with the productions spelled out. */
%inline bareTuplePat:
    | p1 = pat; COMMA; ps = separated_nonempty_list(COMMA, pat) { TuplePat(p1 :: ps) }

%inline bareTupleExp:
    | e1 = tupExpEntry; COMMA; es = separated_nonempty_list(COMMA, tupExpEntry) { TupleExp(entries (e1 :: es)) }

(* A module binder, MakeTerm's MPat sort: a name of either case (base-type
   keywords included), a hole, or an ascription. MakeTerm reads `_` there as
   an invalid token. *)
appliedMPat:
    | i = expIdent { VarMPat(i) }
    | c = CONSTRUCTOR_IDENT { VarMPat(c) }
    | n = baseTypName { VarMPat(n) }
    | QUESTION { EmptyHoleMPat }
    | WILD { InvalidMPat("_") }
    | s = INVALID { InvalidMPat(s) }
    | mp = appliedMPat; p = patArgs { ArgumentsMPat(mp, p) }
    | mp = appliedMPat; TYP_AP_SYMBOL; tp = polyTpat; GREATER_THAN { TypeParamsMPat(mp, tp) }

mpat:
    | mp = appliedMPat { mp }
    /* Left-recursive on purpose: `M : A : B` is Asc(Asc(M, A), B), as in
       MakeTerm. Reject a second `:` after a type with an unparenthesized
       form looser than `:` in the editor. */
    | mp = mpat; COLON; t = typ {
        let t = check_typ t in
        match mp with
        | AscMPat (_, t1) when open_for_colon t1 -> give_up ()
        | ArgumentsMPat _ | TypeParamsMPat _
        | AscMPat _ | VarMPat _ | InvalidMPat _ | EmptyHoleMPat -> AscMPat(mp, t)
      }

modItem:
    | LET; i = pat; SINGLE_EQUAL; e = exp { ModItemLet(i, e) }
    (* Bare tuples, as at an expression let *)
    | LET; p = bareTuplePat; SINGLE_EQUAL; e = exp { ModItemLet(p, e) }
    | LET; i = pat; SINGLE_EQUAL; e = bareTupleExp { ModItemLet(i, e) }
    | LET; p = bareTuplePat; SINGLE_EQUAL; e = bareTupleExp { ModItemLet(p, e) }
    | MODULE; mp = mpat; SINGLE_EQUAL; e = exp { ModItemModule(mp, e) }
    | TYP; tp = tpat; SINGLE_EQUAL; ty = typ { ModItemType(tp, check_typ ty) }
    | e = exp { mod_exp e }

sigItem:
    | QUESTION { SigItemHole }
    | LET; p = pat { SigItemLet p }
    | TYP; tp = tpat; SINGLE_EQUAL; ty = typ { SigItemType(tp, check_typ ty) }
    | TYP; tp = tpat { SigItemTypeAbstract(tp) }
    | MODULE; mp = mpat {
        (* Here a gap can separate signature items, as in {module M:A ⧖ ()}.
           Leave the next item to the editor. *)
        match mp with
        | AscMPat (_, BinHoleTyp _) -> give_up ()
        | _ -> SigItemModule(mp)
      }

