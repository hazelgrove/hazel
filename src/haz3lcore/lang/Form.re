open Util;
open Sort;
open Poly;
module P = Precedence;

/* The editor-side form layer. Form identities (FormId.t: atomic
 * token classes + compound families) and their labels live
 * language-side in Language.FormId, included below so Form.family,
 * Form.label_of, the bare constructors, etc. resolve; Form.t =
 * FormId.t. This module adds everything mold-dependent: per-family
 * definition rows (mold + expansion behavior), classification of
 * tokens and labels to forms at a sort (classify_label,
 * remold_candidates, mold_of), and delimiter-expansion behavior for
 * typing (Expansion). To add a form, add a constructor in FormId and
 * follow the errors: each family needs a label in
 * FormId.label_of_family and its rows in `rows_of`; if the label is
 * already spelled by another family, order their competition in
 * `same_label_rank`. */
include Language.FormId;

/* When you complete a token corresponding to a delimiter of a
 * compound form, that token might be 'expanded', which is to say,
 * converted from a monotile to a incomplete polytile aka shard
 * representing a part of specific form. All leading delimiters
 * of all forms trigger expansion, but not all trailing
 * delimiters, for example ambiguous trailing delimiters like
 * `in` or `>`. Thus we designate certain delimiters as expanding
 * on a per-form basis. Expanding delimiters should be globally
 * unique, and indeed it would probably be better if we dispensed
 * with this explicit classification and instead derived this
 * information from the grammar. Currently all forms fall into two
 * classes: Either only the leading delimiter triggers expansion,
 * or the leading and trailing delimiters trigger expansion */
[@deriving (show({ with_path: false }), sexp, yojson)]
type expansion =
  | Non /* Non-expandind: Placeholder for atomic forms */
  | L /* Leading-only: All keyword forms and some special cases */
  | LT; /* Leading and trailing: Used for parethesis-like things */

[@deriving (show({ with_path: false }), sexp, yojson)]
type expansions = list((Token.t, (FormLabel.t, Direction.t)));

/* Sort-aware expansions include the form's sort for filtering */
[@deriving (show({ with_path: false }), sexp, yojson)]
type sorted_expansions = list((Token.t, Sort.t, FormLabel.t, Direction.t));

/* A label, a mold, and expansion behavior together determine a form. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type def = {
  label: FormLabel.t,
  mold: Mold.t,
  expansion,
};

/* A definition row states only mold and expansion; its label is
 * joined from FormId.label_of_family at table build (defs_of_rows),
 * so every delimiter spelling has exactly one textual home. */
type row = (expansion, Mold.t);

let mk = (expansion, mold): row => (expansion, mold);

let op = Mold.mk_op(_, []);

let mk_infix = (sort: Sort.t, ~l=?, ~r=?, prec) =>
  mk(Non, Mold.mk_bin(prec, sort, ~l?, ~r?, []));

let mk_prefix = (sort: Sort.t, prec) =>
  mk(Non, Mold.mk_pre(prec, sort, []));

let mk_pre_c = (exp, prec, sort: Sort.t, inner_sorts: list(Sort.t)) =>
  mk(exp, Mold.mk_pre(prec, sort, inner_sorts));

// Prefix form where the body (right operand) has a different sort than out
let mk_pre_c' =
    (exp, prec, sort: Sort.t, inner_sorts: list(Sort.t), body_sort: Sort.t) =>
  mk(exp, Mold.mk_pre'(prec, sort, inner_sorts, body_sort));

let mk_op_c = (exp, sort: Sort.t, inner_sorts: list(Sort.t)) =>
  mk(exp, Mold.mk_op(sort, inner_sorts));

let mk_post_c = (exp, prec, sort: Sort.t, child_sorts: list(Sort.t)) =>
  mk(exp, Mold.mk_post(prec, sort, child_sorts));

let mk_parens = (sort: Sort.t) => mk_op_c(LT, sort, [sort]);

/* The definition rows of each family: every mold the family's label
 * takes, one row per out sort. All rows of a family share its outer-nib shape-role,
 * and (out sort -> mold) is a function on them (machine-checked in
 * test/Test_FormId.re). Rows at distinct out sorts never compete when
 * the requested sort matches a row, and competition between families
 * spelling the same label is ordered by `same_label_rank` below.
 * Within each language layer (non-Drv vs Drv), row order DOES matter
 * for multi-token families with multiple rows in that layer: when no
 * row matches the requested sort (in particular Sort.Any on misplaced
 * tiles), `fallback_mold_of_family` picks the first row in the
 * requested layer (cross-layer order is immaterial). */
let rows_of: family => list(row) =
  fun
  | TypeArrow => [
      mk_infix(Typ, P.type_arrow),
      mk_infix(Drv(Typ), P.type_arrow),
    ]
  | CellJoin => [
      mk_infix(Exp, P.semi),
      mk_infix(Mod, P.mod_seq),
      mk_infix(Sig, P.mod_seq),
    ]
  | Plus => [
      mk_infix(Exp, P.plus),
      mk_infix(Typ, P.type_plus),
      mk_infix(Drv(Exp), P.plus),
      mk_infix(Drv(Typ), P.type_plus),
    ]
  | Minus => [mk_infix(Exp, P.plus), mk_infix(Drv(Exp), P.plus)]
  | Times => [
      mk_infix(Exp, P.mult),
      mk_infix(Drv(Exp), P.mult),
      mk_infix(Drv(Typ), P.type_prod),
    ]
  | Power => [mk_infix(Exp, P.power)]
  | FPower => [mk_infix(Exp, P.power)]
  | Divide => [mk_infix(Exp, P.mult)]
  | Equals => [mk_infix(Exp, P.eqs), mk_infix(Drv(Exp), P.eqs)]
  | StringConcat => [mk_infix(Exp, P.concat)]
  | Lt => [mk_infix(Exp, P.eqs), mk_infix(Drv(Exp), P.eqs)]
  | Gt => [mk_infix(Exp, P.eqs), mk_infix(Drv(Exp), P.eqs)]
  | NotEquals => [mk_infix(Exp, P.eqs)]
  | Gte => [mk_infix(Exp, P.eqs)]
  | Lte => [
      mk_infix(Exp, P.eqs),
      /* derivation Ana judgment */
      mk(L, Mold.mk_bin'(P.ann, Drv(Exp), Drv(Exp), [], Drv(Typ))),
    ]
  | FPlus => [mk_infix(Exp, P.plus)]
  | FMinus => [mk_infix(Exp, P.plus)]
  | FTimes => [mk_infix(Exp, P.mult)]
  | FDivide => [mk_infix(Exp, P.mult)]
  | FEquals => [mk_infix(Exp, P.eqs)]
  | FLt => [mk_infix(Exp, P.eqs)]
  | FGt => [mk_infix(Exp, P.eqs)]
  | FNotEquals => [mk_infix(Exp, P.eqs)]
  | FGte => [mk_infix(Exp, P.eqs)]
  | FLte => [mk_infix(Exp, P.eqs)]
  | LogicalAnd => [mk_infix(Exp, P.and_)]
  | LogicalOrLegacy => [mk_infix(Exp, P.or_), mk_infix(Drv(Exp), P.or_)]
  | LogicalOr => [mk_infix(Exp, P.or_)]
  | ListConcat => [mk_infix(Exp, P.concat), mk_infix(Drv(Exp), P.plus)]
  | Cons => [
      mk_infix(Exp, P.cons),
      mk_infix(Pat, P.cons),
      mk(L, Mold.mk_bin'(P.cons, Drv(Exp), Drv(Exp), [], Drv(Exp))),
    ]
  | TypeAsc => [
      mk_infix(Pat, ~l=Pat, ~r=Typ, P.asc),
      mk_infix(Exp, ~l=Exp, ~r=Typ, P.asc),
      /* derivation HasType judgment */
      mk(L, Mold.mk_bin'(P.ann, Drv(Exp), Drv(Exp), [], Drv(Typ))),
      /* derivation Cast */
      mk(L, Mold.mk_bin'(P.asc, Drv(Pat), Drv(Pat), [], Drv(Typ))),
      mk_infix(MPat, ~l=MPat, ~r=Typ, P.asc),
    ]
  | TupleLabeled => [
      mk_infix(Exp, ~l=Label, P.lab),
      mk_infix(Pat, ~l=Label, P.lab),
      mk_infix(Typ, ~l=Label, P.lab),
    ]
  | Dot => [
      mk_infix(Exp, ~r=Label, P.dot),
      mk_infix(Pat, ~l=Exp, ~r=Label, P.dot),
      mk_infix(Typ, ~r=Label, P.type_dot),
      mk_infix(Drv(Exp), P.dot),
    ]
  | DoubleDot => [mk_infix(Typ, ~r=Label, P.type_dot)]
  | TupleExtension => [mk_infix(Exp, P.plus), mk_infix(Typ, P.ap)]
  | Not => [mk_prefix(Exp, P.not_), mk_pre_c(L, P.neg, Drv(Exp), [])]
  | SumSingle => [mk_prefix(Typ, P.or_)]
  | UnaryMinus => [
      mk_prefix(Exp, P.neg),
      /* negative literal patterns */
      mk_prefix(Pat, P.neg),
      mk_pre_c(L, P.neg, Drv(Exp), []),
    ]
  | Comma => [
      mk_infix(Exp, P.comma),
      mk_infix(Pat, P.comma),
      mk_infix(Typ, P.comma),
      /* multi-binder tpats: `poly a, b -> …`, `type T(a, b) = …` */
      mk_infix(TPat, P.comma),
      mk_infix(Drv(Exp), P.comma),
      mk_infix(Drv(Pat), P.comma),
    ]
  | ListLit => [
      mk_op_c(LT, Exp, [Exp]),
      mk_op_c(LT, Pat, [Pat]),
      mk_op_c(LT, Typ, [Typ]),
      mk_op_c(LT, Drv(Exp), [Drv(Exp)]),
    ]
  | Parens => [
      mk_parens(Exp),
      mk_parens(Pat),
      mk_parens(Typ),
      mk_parens(TPat), // HACk (Issue #1913)
      mk_parens(Drv(Prop)),
      mk_parens(Drv(Exp)),
      mk_parens(Drv(Pat)),
      mk_parens(Drv(Typ)),
    ]
  | ApEmpty => [
      mk_post_c(LT, P.ap, Exp, []),
      mk_post_c(LT, P.ap, Pat, []),
      mk_post_c(LT, P.ap, MPat, []),
      mk_post_c(LT, P.ap, Drv(Exp), []),
    ]
  | Ap => [
      mk_post_c(LT, P.ap, Exp, [Exp]),
      mk_post_c(LT, P.ap, Pat, [Pat]),
      mk_post_c(LT, P.ap, MPat, [Pat]),
      mk_post_c(LT, P.type_sum_ap, Typ, [Typ]),
      /* parameterized alias head: `type T(a, b) = …` */
      mk_post_c(LT, P.ap, TPat, [TPat]),
      mk_post_c(LT, P.ap, Drv(Exp), [Drv(Exp)]),
      mk_post_c(LT, P.ap, Drv(Pat), [Drv(Pat)]),
    ]
  | ApExpTyp => [
      mk_post_c(L, P.ap, Exp, [Typ]),
      mk_post_c(L, P.type_sum_ap, Typ, [Typ]),
      mk_post_c(L, P.ap, Pat, [TPat]),
      mk_post_c(L, P.ap, MPat, [TPat]),
    ]
  | Case => [mk_op_c(L, Exp, [Rul]), mk_op_c(L, Drv(Exp), [Drv(Exp)])]
  | Test => [mk_op_c(L, Exp, [Exp])]
  | HintedTest => [mk_op_c(L, Exp, [Exp, Exp])]
  | Fun => [
      mk_pre_c(L, P.fun_, Exp, [Pat]),
      mk_pre_c(L, P.fun_, Drv(Exp), [Drv(Pat)]),
    ]
  | Fix => [
      mk_pre_c(L, P.fun_, Exp, [Pat]),
      mk_pre_c(L, P.fun_, Drv(Exp), [Drv(Pat)]),
    ]
  /* `typfun a -> e`: value-level type abstraction (System F's big-Lambda).
     `abs a -> t`: type-level type function, e.g. the alias body in
     `type Option = abs a -> + None + Some(a)`. */
  | TypFun => [mk_pre_c(L, P.fun_, Exp, [TPat])]
  | TypAbs => [mk_pre_c(L, P.fun_, Typ, [TPat])]
  | Poly => [mk_pre_c(L, P.fun_, Typ, [TPat])]
  | Forall => [mk_pre_c(L, P.fun_, Exp, [Pat])]
  | Rec => [
      mk_pre_c(L, P.fun_, Typ, [TPat]),
      mk_pre_c(L, P.fun_, Drv(Typ), [Drv(TPat)]),
    ]
  | Rule => [
      mk(L, Mold.mk_bin'(P.rule_sep, Rul, Exp, [Pat], Exp)),
      mk(
        L,
        Mold.mk_bin'(
          P.rule_sep,
          Drv(Exp),
          Drv(Exp),
          [Drv(Pat)],
          Drv(Exp),
        ),
      ),
    ]
  | Pipeline => [mk_infix(Exp, P.eqs)] // in OCaml, pipeline precedence is in same class as '=', '<', etc.
  | FilterHide => [mk_pre_c(L, P.let_, Exp, [Exp])]
  | FilterEval => [mk_pre_c(L, P.let_, Exp, [Exp])]
  | FilterPause => [mk_pre_c(L, P.let_, Exp, [Exp])]
  | FilterDebug => [mk_pre_c(L, P.let_, Exp, [Exp])]
  | Use => [mk_pre_c(L, P.let_, Exp, [Typ])]
  | OfProp => [mk_op_c(L, Exp, [Drv(Exp)])]
  | OfCtx => [mk_op_c(L, Exp, [Drv(Exp)])]
  | OfJdmt => [mk_op_c(L, Exp, [Drv(Exp)])]
  | OfAlfaExp => [mk_op_c(L, Exp, [Drv(Exp)])]
  | OfAlfaTyp => [mk_op_c(L, Exp, [Drv(Typ)])]
  | OfAlfaPat => [mk_op_c(L, Exp, [Drv(Pat)])]
  | OfAlfaTPat => [mk_op_c(L, Exp, [Drv(TPat)])]
  | Subst => [
      mk_pre_c(Non, P.fun_, Drv(Exp), [Drv(Exp), Drv(Pat)]),
      mk_pre_c(Non, P.fun_, Drv(Typ), [Drv(Typ), Drv(TPat)]),
    ]
  | Glb => [mk_op_c(Non, Drv(Typ), [Drv(Typ), Drv(Typ)])]
  | Val => [mk_op_c(L, Drv(Exp), [Drv(Exp)])]
  | Eval => [mk_infix(Drv(Exp), P.min)]
  | Entail => [mk_infix(Drv(Exp), P.min)]
  | UnaryEntail => [mk_pre_c(L, P.min, Drv(Exp), [])]
  | Consistent => [
      mk(L, Mold.mk_pre'(P.fun_, Drv(Exp), [Drv(Typ)], Drv(Typ))),
    ]
  | MatchedArrow => [
      mk(L, Mold.mk_pre'(P.fun_, Drv(Exp), [Drv(Typ)], Drv(Typ))),
    ]
  | MatchedProd => [
      mk(L, Mold.mk_pre'(P.fun_, Drv(Exp), [Drv(Typ)], Drv(Typ))),
    ]
  | MatchedSum => [
      mk(L, Mold.mk_pre'(P.fun_, Drv(Exp), [Drv(Typ)], Drv(Typ))),
    ]
  | Valid => [mk_op_c(L, Drv(Exp), [Drv(Typ)])]
  | Syn => [mk(L, Mold.mk_bin'(P.ann, Drv(Exp), Drv(Exp), [], Drv(Typ)))]
  | And => [mk_infix(Drv(Exp), P.and_)]
  | Impl => [mk_infix(Drv(Exp), P.impl)]
  | If => [
      mk_pre_c(L, P.if_, Drv(Exp), [Drv(Exp), Drv(Exp)]),
      mk_pre_c(L, P.if_, Exp, [Exp, Exp]),
    ]
  | Let => [
      mk_pre_c(L, P.let_, Drv(Exp), [Drv(Pat), Drv(Exp)]),
      mk_pre_c(L, P.let_, Exp, [Pat, Exp]),
    ]
  | Theorem => [mk_pre_c(L, P.let_, Exp, [Hyp, Exp])]
  | TypeAlias => [mk_pre_c(L, P.let_, Exp, [TPat, Typ])]
  | ModBody => [mk_op_c(LT, Exp, [Mod]), mk_op_c(LT, Typ, [Sig])]
  | ModLet => [mk_pre_c'(L, P.let_, Mod, [Pat], Exp)]
  | ModType => [
      mk_pre_c'(L, P.let_, Mod, [TPat], Typ),
      mk_pre_c'(L, P.let_, Sig, [TPat], Typ),
    ]
  | ModuleExp => [mk_pre_c'(L, P.let_, Exp, [MPat, Exp], Exp)]
  | ModuleMod => [mk_pre_c'(L, P.let_, Mod, [MPat], Exp)]
  | SigLet => [mk_pre_c'(L, P.let_, Sig, [], Pat)]
  | SigTypeAbstract => [mk_pre_c'(L, P.let_, Sig, [], TPat)]
  | SigModule => [mk_pre_c'(L, P.let_, Sig, [], MPat)];

/* Join a family's rows with its label (FormId.label_of_family, the
 * label's single home). Failfast: a mold whose child count disagrees
 * with the label's delimiter count would be a malformed form. */
let defs_of_rows = (fam: family): list(def) => {
  let label = label_of_family(fam);
  rows_of(fam)
  |> List.map(~f=((expansion, mold): row) => {
       if (List.length(mold.in_) + 1 != List.length(label)) {
         failwith(
           "Form.defs_of_rows: arity of a "
           ++ show_family(fam)
           ++ " mold disagrees with its label",
         );
       };
       {
         label,
         mold,
         expansion,
       };
     });
};

/* Priority between families that share a label. Four labels each
 * belong to two families — ["(", ")"] to Parens/Ap, ["-"] to
 * Minus/UnaryMinus, ["+"] to Plus/SumSingle, ["|-"] to
 * Entail/UnaryEntail. Where both families have a row at the same out
 * sort, classify_label stores the lower-ranked family and remold
 * offers candidates in rank order (ties keep family declaration
 * order); the intended orders are pinned in
 * Test_FormId.check_same_label_order. NOTE(andrew): parens below aps
 * at Drv sorts is load-bearing — a Drv `(...)` group classifies as
 * Ap, and explicit parenthesization there goes through parens_form
 * instead. */
let same_label_rank = (fam: family, out: Sort.t): int =>
  switch (fam, out) {
  /* ["(",")"]: Parens over Ap, flipped at Drv sorts */
  | (Parens, Drv(_)) => 2
  | (Ap, _) => 1
  | (Parens, _) => 0
  /* ["-"]: bin Minus over prefix UnaryMinus, flipped at Drv(Exp) */
  | (Minus, Exp) => 0
  | (UnaryMinus, _) => 1
  | (Minus, _) => 2
  /* ["+"]: bin Plus over prefix SumSingle (the sum-type case
   * separator, reached by remold shape-fitting) */
  | (Plus, _) => 0
  | (SumSingle, _) => 1
  /* ["|-"]: bin Entail over prefix UnaryEntail */
  | (Entail, _) => 0
  | (UnaryEntail, _) => 1
  | _ => 0
  };

/* The flat form table: every family's rows, in family declaration
 * order. This order is immaterial (see same_label_rank); consumers
 * needing candidate order go through compound_defs. */
let forms: list((family, def)) =
  List.concat_map(
    ~f=fam => defs_of_rows(fam) |> List.map(~f=def => (fam, def)),
    all_of_family,
  );

/* Prefixes of the grammar's operator delimiters, the operators included */
let (is_operator_prefix, max_op_prefix_bytes): (Token.t => bool, int) = {
  let prefixes =
    delims
    |> List.filter(~f=Token.is_potential_operator)
    |> List.concat_map(~f=Token.prefixes);
  let max_bytes =
    List.fold(prefixes, ~init=0, ~f=(acc, t) => max(acc, String.length(t)));
  let tbl = Hash_set.of_list((module String), prefixes);
  (t => Hash_set.mem(tbl, t), max_bytes);
};

/* The symbols that can begin an operand: `-` of a negative number, `!`, `+` of
 * a sum type, and the turnstile `|-` of a derivation, which adds nothing to
 * the lexing rule below, as it has a `-` in it. */
let prefix_operators: list(Token.t) =
  forms
  |> List.filter_map(~f=((_, { label, mold, _ }: def)) =>
       switch (label) {
       | [t] when Mold.is_prefix_op(mold) && Token.is_potential_operator(t) =>
         Some(t)
       | _ => None
       }
     )
  |> Token.sort_uniq;

let max_prefix_op_bytes: int =
  List.fold(prefix_operators, ~init=0, ~f=(acc, op) =>
    max(acc, String.length(op))
  );

let at_lt_prefix_after_first: bool =
  List.exists(prefix_operators, ~f=op =>
    String.is_substring("<", ~substring=op)
  );

let ascii_table = (f: string => bool): array(bool) =>
  Array.init(128, ~f=i => f(String.of_char(Char.of_int_exn(i))));

let ascii_is_op = ascii_table(Token.is_potential_operator);
let ascii_is_name_start = ascii_table(Token.is_potential_operand);
let ascii_is_name_cont =
  ascii_table(s => Token.is_potential_operand("a" ++ s));
let ascii_is_dot_cont =
  ascii_table(s => Token.is_potential_operand("0." ++ s));

let is_ascii_byte = (s: string): bool =>
  String.length(s) == 1 && Char.to_int(s.[0]) < 128;

let grapheme_is_op = (c: string): bool =>
  is_ascii_byte(c)
    ? ascii_is_op[Char.to_int(c.[0])] : Token.is_potential_operator(c);

let grapheme_is_name_start = (c: string): bool =>
  is_ascii_byte(c)
    ? ascii_is_name_start[Char.to_int(c.[0])] : Token.is_potential_operand(c);

let grapheme_is_name_cont = (c: string): bool =>
  is_ascii_byte(c)
    ? ascii_is_name_cont[Char.to_int(c.[0])]
    : Token.is_potential_operand("a" ++ c);

let grapheme_is_dot_cont = (c: string): bool =>
  is_ascii_byte(c)
    ? ascii_is_dot_cont[Char.to_int(c.[0])]
    : Token.is_potential_operand("0." ++ c);

let grapheme_is_digit = (c: string): bool =>
  String.length(c) == 1 && Char.is_digit(c.[0]);

let grapheme_is_digit_or_us = (c: string): bool =>
  String.length(c) == 1 && (Char.is_digit(c.[0]) || Char.equal(c.[0], '_'));

let grapheme_starts_dot_number = (c: string): bool =>
  String.length(c) >= 1
  && Char.equal(c.[0], '.')
  && (String.length(c) == 1 || Token.is_potential_operand("0" ++ c));

let keep_tail = (max_len: int, s: string): string => {
  let len = String.length(s);
  len <= max_len ? s : String.sub(s, ~pos=len - max_len, ~len=max_len);
};

type op_run_state = {
  starts_gt: bool,
  has_sep: bool,
  has_at_lt: bool,
  has_prefix_after_first: bool,
  rest_tail: string,
  last_is_at: bool,
};

type run_state =
  | Empty
  | Op(op_run_state)
  | Digits
  | DotNumber
  | Name
  | SinglePair(string)
  | Closed;

/* Could this string be one token? Character classes decide, except for a
 * run of two or more operator characters, which is one token iff:
 * - it contains no separator (`,` `;` join nothing), and
 * - it spells an operator or the start of one (so `-` grows into `->`),
 *   or else none of the prefix_operators is in it after its first character:
 *   those can start the next operand, so `+-1`, `!!b` and `=+A` split, while
 *   an unknown run like `===` or `@@@` stays one token rather than splitting
 *   into operators with holes between them (except around type application
 *   brackets).
 * Read from left to right, except that a negative exponent needs
 * the complete word on each side of the minus. See tokens_of_run. */
let token_work = ref(0);

let with_tokens_of_run_work = (f: unit => 'a): ('a, int) => {
  let saved = token_work^;
  token_work := 0;
  Exn.protect(
    ~f=
      () => {
        let res = f();
        (res, token_work^);
      },
    ~finally=() => token_work := saved,
  );
};

let is_potential_token = (t: Token.t): bool => {
  token_work := token_work^ + String.length(t);
  if (Token.is_potential_operator(t)) {
    let operand_may_start_after_first = () => {
      let (_, rest) = Token.split_nth(t, 1);
      List.exists(prefix_operators, ~f=op =>
        String.is_substring(rest, ~substring=op)
      );
    };
    /* Type application's `@<` and `>` act as brackets (`>` closes one),
       so a run around them never clumps: `f@<A>@<B>` keeps `>` `@<`. */
    let bracket_like = () =>
      Char.equal(t.[0], '>') || String.is_substring(t, ~substring="@<");
    Token.length(t) == 1
    || !String.contains(t, ',')
    && !String.contains(t, ';')
    && (
      is_operator_prefix(t)
      || !bracket_like()
      && !operand_may_start_after_first()
    );
  } else {
    Token.is_empty_tuple(t)
    || Token.is_empty_list(t)
    || Token.is_empty_module(t)
    || Token.is_implicit_hole_marker(t)
    || Token.is_concave_hole_marker(t)
    || Token.is_potential_operand(t)
    || Token.is_string_or_comment(t);
  };
};

/* Wait for the whole word after the minus. In 1e-5a the 5 belongs
   to 5a, so the minus remains subtraction. */
let join_exponents = reversed => {
  let rec go = (words, rest) =>
    switch (rest) {
    | [digits, "-", mantissa, ...before] =>
      let number = mantissa ++ "-" ++ digits;
      Token.has_negative_exponent(number)
        ? go([number, ...words], before)
        : go(["-", digits, ...words], [mantissa, ...before]);
    | [word, ...before] => go([word, ...words], before)
    | [] => words
    };
  go([], reversed);
};

/* What symbols and words that touch come apart into, typed from left to right:
 * `=>>` is one token, `+++` is `++` `+`, and `||-1` is `||` `-` `1`. Typed in
 * another order, Settle cuts them like this too.
 *
 * Uses a single-pass state machine matching [is_potential_token] so long runs
 * take linear time rather than re-scanning each prefix. */
let is_ascii_name_run = (s: string, len: int): bool => {
  let rec go = i =>
    i >= len
    || {
      let b = Char.to_int(String.unsafe_get(s, i));
      b < 128 && ascii_is_name_cont[b] && go(i + 1);
    };
  go(0);
};

let code_tokens = (run: string): list(Token.t) => {
  let len = String.length(run);
  if (len == 0) {
    [];
  } else if (len == 1 || is_ascii_name_run(run, len)) {
    token_work := token_work^ + len;
    [run];
  } else {
    let buf = Stdlib.Buffer.create(min(len, 64));
    let tokens = ref([]);
    let state = ref(Empty);
    let flush = () =>
      if (Stdlib.Buffer.length(buf) > 0) {
        tokens := [Stdlib.Buffer.contents(buf), ...tokens^];
        Stdlib.Buffer.clear(buf);
      };
    let start = (c: string) => {
      Stdlib.Buffer.add_string(buf, c);
      state :=
        (
          if (grapheme_is_op(c)) {
            Op({
              starts_gt: String.equal(c, ">"),
              has_sep: String.equal(c, ",") || String.equal(c, ";"),
              has_at_lt: false,
              has_prefix_after_first: false,
              rest_tail: "",
              last_is_at: String.equal(c, "@"),
            });
          } else if (grapheme_is_digit(c)) {
            Digits;
          } else if (grapheme_is_name_start(c)) {
            Name;
          } else if (String.equal(c, "(")) {
            SinglePair(")");
          } else if (String.equal(c, "[")) {
            SinglePair("]");
          } else if (String.equal(c, "{")) {
            SinglePair("}");
          } else if (String.length(c) >= 1
                     && (
                       Char.equal(c.[0], '"')
                       || Char.equal(c.[0], '#')
                       || Char.equal(c.[0], '`')
                     )) {
            SinglePair(String.of_char(c.[0]));
          } else {
            Closed;
          }
        );
    };
    let restart = (c: string) => {
      flush();
      start(c);
    };
    List.iter(
      Token.to_list(run),
      ~f=c => {
        token_work := token_work^ + String.length(c);
        switch (state^) {
        | Empty => start(c)
        | Op(st) =>
          /* The opening bracket of a type application stays whole even
             when its first character had joined the preceding operator. */
          if (String.equal(c, "<")
              && Stdlib.Buffer.length(buf) > 1
              && st.last_is_at) {
            tokens :=
              [
                Stdlib.Buffer.sub(buf, 0, Stdlib.Buffer.length(buf) - 1),
                ...tokens^,
              ];
            Stdlib.Buffer.clear(buf);
            Stdlib.Buffer.add_string(buf, "@<");
            state :=
              Op({
                starts_gt: false,
                has_sep: false,
                has_at_lt: true,
                has_prefix_after_first: at_lt_prefix_after_first,
                rest_tail: keep_tail(max_prefix_op_bytes, "<"),
                last_is_at: false,
              });
          } else if (grapheme_is_op(c)) {
            let has_sep =
              st.has_sep || String.equal(c, ",") || String.equal(c, ";");
            let has_at_lt =
              st.has_at_lt || st.last_is_at && String.equal(c, "<");
            let rest_tail_full = st.rest_tail ++ c;
            let has_prefix_after_first =
              st.has_prefix_after_first
              || List.exists(prefix_operators, ~f=op =>
                   String.is_suffix(rest_tail_full, ~suffix=op)
                 );
            let can_extend =
              !has_sep
              && (
                Stdlib.Buffer.length(buf)
                + String.length(c) <= max_op_prefix_bytes
                && is_operator_prefix(Stdlib.Buffer.contents(buf) ++ c)
                || !st.starts_gt
                && !has_at_lt
                && !has_prefix_after_first
              );
            if (can_extend) {
              Stdlib.Buffer.add_string(buf, c);
              state :=
                Op({
                  starts_gt: st.starts_gt,
                  has_sep,
                  has_at_lt,
                  has_prefix_after_first,
                  rest_tail: keep_tail(max_prefix_op_bytes, rest_tail_full),
                  last_is_at: String.equal(c, "@"),
                });
            } else {
              restart(c);
            };
          } else {
            restart(c);
          }
        | Digits =>
          if (grapheme_is_digit_or_us(c)) {
            Stdlib.Buffer.add_string(buf, c);
          } else if (grapheme_starts_dot_number(c)) {
            Stdlib.Buffer.add_string(buf, c);
            state := DotNumber;
          } else if (grapheme_is_name_cont(c)) {
            Stdlib.Buffer.add_string(buf, c);
            state := Name;
          } else {
            restart(c);
          }
        | DotNumber =>
          if (grapheme_is_dot_cont(c)) {
            Stdlib.Buffer.add_string(buf, c);
          } else {
            restart(c);
          }
        | Name =>
          if (grapheme_is_name_cont(c)) {
            Stdlib.Buffer.add_string(buf, c);
          } else {
            restart(c);
          }
        | SinglePair(expected) =>
          if (String.equal(c, expected)) {
            Stdlib.Buffer.add_string(buf, c);
            state := Closed;
          } else {
            restart(c);
          }
        | Closed => restart(c)
        };
      },
    );
    flush();
    join_exponents(tokens^);
  };
};

/* A hash starts a line or a nested block. Let the reader decide how
   much it consumes, even when deleting a quote exposes a new hash. */
let tokens_of_run = run =>
  if (!Language.QuotedText.has_hash(run)) {
    code_tokens(run);
  } else {
    let buf = Lexing.from_string(run);
    let rec split = (start, rev) =>
      switch (Stdlib.String.index_from_opt(run, start, '#')) {
      | None =>
        List.rev_append(rev, code_tokens(String.drop_prefix(run, start)))
      | Some(pos) =>
        let code = String.sub(run, ~pos=start, ~len=pos - start);
        buf.lex_curr_pos = pos;
        let comment = Language.QuotedText.next(buf);
        token_work := token_work^ + String.length(comment);
        split(
          buf.lex_curr_pos,
          [comment, ...List.rev_append(code_tokens(code), rev)],
        );
      };
    split(0, []);
  };

/* Text exposed by cutting a comment can contain any number of tokens.
   Keep the same quoted texts whole as the file reader does. */
let exposed_tokens = parts =>
  List.concat_map(parts, ~f=part =>
    Token.is_string_or_comment(part)
      ? [part] : tokens_of_run(Token.in_code(part))
  );

/* These are tokens that have proven annoying as TyDi suggestions.
 * This category is doubly nominative in that it has proven hard
 * to derive automatically; typically these are annoying bacause
 * they have a prefix that occurs more commonly */
let annoying_delims = ["|>", "||", "::", "!=", "!=.", "**."];
let is_annoying_delim = t =>
  List.mem(annoying_delims, t, ~equal=String.equal);

/* Returns a list of all strings which are proper prefixes of
 * a non-leading alphanumeric concave delimiter of a compount form.
 * These are assigned a special backup infix-op mode, so that
 * when you're entering e.g. the `in` in a let, you don't get
 * disruptive switching between a convex variable and concaved
 * delimiter */
let infix_delimiter_ops_prefixes: list(Token.t) =
  forms
  |> List.filter_map(~f=((_, form: def)) => {
       switch ((form.mold.nibs |> snd).shape) {
       /* Only NON-leading delimiters contribute prefixes. A
          non-leading delimiter (the `in` of a let) is typed in infix
          position, where the backup infix mold smooths entry. A
          leading delimiter (`let`, `case`) is typed in operand
          position, where an infix mold can't help — and including
          its prefixes made ordinary short variables that happen to
          prefix a keyword (`l`, `c`) mold as operators in broken
          buffers. Leading-delimiter prefixes are handled by
          CanonicalCompletion instead (its leading witnesses, gated
          on the context expecting the delimiter). */
       | _ when List.length(form.label) >= 2 => List.tl(form.label)
       | _ => None
       }
     })
  |> List.concat
  |> List.filter(~f=Token.is_potential_operand)
  |> List.dedup_and_sort(~compare=Poly.compare)
  |> List.concat_map(~f=Token.prefixes);

/* Symbolic analogue: proper prefixes of non-leading symbolic delimiters
 * of compound forms (`-` en route to `->`, `=` en route to `=>`), so
 * that e.g. the `-` of a nascent `fun x ->` holds an infix mold rather
 * than molding as unary minus and drawing junction grout. Stricter than
 * the alphanumeric set above: leading delimiters and the complete
 * tokens themselves are excluded, since complete symbolic operators
 * have real molds that must govern. */
let symbolic_delim_prefixes: list(Token.t) =
  forms
  |> List.filter_map(~f=((_, { label, _ }: def)) =>
       List.length(label) >= 2 ? List.tl(label) : None
     )
  |> List.concat
  |> List.filter(~f=Token.is_potential_operator)
  |> Token.sort_uniq
  |> List.concat_map(~f=t =>
       List.filter(Token.prefixes(t), ~f=p => !Token.equal(p, t))
     );

/* Hot predicate: runs per atomic-form candidate on every molding query
   (so, superlinearly during text parsing), so membership is a hash set
   rather than a List.mem scan with polymorphic compare. The table is
   closure-private, built once at module init — NOT inlined into a
   Hash_set.mem(..., _) partial application, whose desugaring would
   rebuild it on every call. */
let is_infix_delimiter_op_prefix: Token.t => bool = {
  let tbl =
    Hash_set.of_list(
      (module String),
      infix_delimiter_ops_prefixes @ symbolic_delim_prefixes,
    );
  t => Hash_set.mem(tbl, t);
};

/* A lexeme the printer writes back as an operator tile: a hole that
   records one (MakeTerm.lone_op) prints it between or before its
   operands (ExpToSegment), where any other lexeme is dropped. */
let is_op_lexeme = (t: Token.t): bool =>
  Token.is_potential_operator(t) || is_infix_delimiter_op_prefix(t);

/* Backup molds handed to delimiter prefixes in operator position. Mold
   identity, not token, is what tells a backup-molded `-` (pending `->`)
   from real infix minus or a labeled-tuple `=`. */
let infix_delimiter_prefix_molds: list(Mold.t) = [
  Mold.mk_bin(Precedence.concave_grout, Exp, []),
  Mold.mk_bin(Precedence.concave_grout, Pat, []),
  Mold.mk_bin(Precedence.concave_grout, Typ, []),
  Mold.mk_bin(Precedence.concave_grout, TPat, []),
  Mold.mk_bin(Precedence.concave_grout, Drv(Exp), []),
  Mold.mk_bin(Precedence.concave_grout, Drv(Pat), []),
  Mold.mk_bin(Precedence.concave_grout, Drv(Typ), []),
  Mold.mk_bin(Precedence.concave_grout, Drv(TPat), []),
];
let concave_hole_molds =
  infix_delimiter_prefix_molds
  @ [
    Mold.mk_bin(Precedence.concave_grout, Mod, []),
    Mold.mk_bin(Precedence.concave_grout, Sig, []),
  ];
let is_infix_delimiter_prefix_mold = (m: Mold.t): bool =>
  List.mem(infix_delimiter_prefix_molds, m, ~equal=Mold.equal);

/* Tokens that appear both as single-token labels and in other forms labels.
 * These have special put-down behavior to make sure we can actually enter
 * the single-delimiter variant during left-to-right entry */
let amiguous_polymorphs: list(Token.t) = {
  let single_token_labels =
    forms
    |> List.filter_map(~f=((_, { label, _ })) =>
         switch (label) {
         | [token] => Some(token)
         | _ => None
         }
       )
    |> Token.sort_uniq;
  let appears_in_other_forms = (target_token: Token.t): bool => {
    forms
    |> List.exists(~f=((_, { label, _ })) =>
         switch (label) {
         | [token] when String.equal(token, target_token) => false
         | label => List.mem(label, target_token, ~equal=Poly.equal)
         }
       );
  };
  single_token_labels |> List.filter(~f=appears_in_other_forms);
};

let is_ambiguous_polymorph: Token.t => bool = {
  let tbl = Hash_set.of_list((module String), amiguous_polymorphs);
  t => Hash_set.mem(tbl, t);
};

let get_atomic_form: atomic_form => (Token.t => bool, list(Mold.t)) =
  fun
  | Var => (Token.is_var, [op(Exp), op(Pat), op(Hyp)])
  | InfixDelimiterPrefix => (
      is_infix_delimiter_op_prefix,
      infix_delimiter_prefix_molds,
    )
  | ExplicitHole => (
      Token.is_explicit_hole,
      [
        op(Exp),
        op(Pat),
        op(Typ),
        op(TPat),
        op(Drv(Typ)),
        op(Label),
        op(MPat),
        op(Mod),
        op(Sig),
        op(Hyp),
      ],
    )
  | ImplicitHoleMarker => (
      Token.is_implicit_hole_marker,
      [
        op(Exp),
        op(Pat),
        op(Typ),
        op(TPat),
        op(Drv(Typ)),
        op(Label),
        op(MPat),
        op(Mod),
        op(Sig),
        op(Hyp),
      ],
    )
  /* the concave-grout marker is an OPERATOR hole: it molds as a bin
     at grout precedence, so the typing parse of `1 ⧖ 2` needs no
     extra grout and stripping the tile leaves exactly the concave
     grout it stands for. Those are the delimiter-prefix backup molds;
     Piece.is_infix_delimiter_op_prefix also checks the token, so a
     `⧖` tile is not mistaken for a pending delimiter. */
  | ConcaveHoleMarker => (Token.is_concave_hole_marker, concave_hole_molds)
  | LLMHole => (
      Token.is_llm_hole,
      [op(Exp), op(Pat), op(Typ), op(TPat), op(Label), op(MPat)],
    )
  | Wild => (
      Token.is_wild,
      [op(Pat), op(Typ), op(Drv(Exp)), op(Label), op(MPat)],
    )
  | String => (Token.is_string, [op(Exp), op(Pat)])
  | QuotedLabel => (
      Token.is_quoted_label,
      [op(Exp), op(Pat), op(Typ), op(Label)],
    )
  | IntLit => (
      Token.is_int,
      [op(Exp), op(Pat), op(Drv(Exp)), op(Drv(Typ))],
    )
  | FloatLit => (Token.is_float, [op(Exp), op(Pat)])
  | LivelitName => (Token.is_livelit, [op(Exp), op(Pat)])
  | ProjectorInvoke => (
      Token.is_projector_invoke,
      [op(Exp), op(Pat), op(Typ), op(TPat)],
    )
  | BoolLit => (Token.is_bool, [op(Exp), op(Pat), op(Drv(Exp))])
  | UndefinedLit => (Token.is_undefined, [op(Exp), op(Pat)])
  | EmptyList => (Token.is_empty_list, [op(Exp), op(Pat), op(Drv(Exp))])
  | EmptyTuple => (
      Token.is_empty_tuple,
      [op(Exp), op(Pat), op(Typ), op(Drv(Exp))],
    )
  | EmptyModule => (Token.is_empty_module, [op(Exp), op(Typ)])
  | Deferral => (Token.is_wild, [op(Exp)])
  | TyVar => (Token.is_typ_var, [op(Typ)])
  | TyVarP => (Token.is_typ_var, [op(TPat)])
  | Ctr => (Token.is_ctr, [op(Exp), op(Pat)])
  | MPatName => ((t => Token.is_var(t) || Token.is_ctr(t)), [op(MPat)])
  | LabelName => (Token.is_label_name, [op(Label)])
  | Type => (Token.is_base_typ, [op(Typ)])
  | DrvVar => (
      Token.is_typ_var,
      [op(Drv(Exp)), op(Drv(Pat)), op(Drv(Typ)), op(Drv(TPat))],
    );

module Expansion = {
  /* Sort-agnostic expansion info (for backward compatibility) */
  let expanding_of = ({ expansion, label, _ }: def): option(expansions) =>
    switch (expansion, label) {
    | (L, [hd, ..._]) => Some([(hd, (label, Direction.Left))])
    | (LT, [hd, ..._]) =>
      Some([(hd, (label, Left)), (List.last_exn(label), (label, Right))])
    | _ => None
    };

  /* Sort-aware expansion info - uses nib sorts for context matching.
     Leading delimiters use left nib sort (the context you're in when typing).
     Trailing delimiters use right nib sort.

     Note: This uses nib sort rather than mold.out because the nib sort
     reflects what context you're typing in, not what the form produces.
     For example, Rule ["|", "=>"] has out=Rul but left nib=Exp, since
     you type | after an expression (the previous rule body).

     Limitation: Ascriptions (expr : Type) have Typ right nib even though
     they produce Exp. This causes issues for forms like | that can follow
     ascribed expressions. See Insert.re for the special case handling. */
  let sorted_expanding_of =
      ({ expansion, label, mold }: def): option(sorted_expansions) => {
    let (l_nib, r_nib) = mold.nibs;
    switch (expansion, label) {
    | (L, [hd, ..._]) => Some([(hd, l_nib.sort, label, Direction.Left)])
    | (LT, [hd, ..._]) =>
      Some([
        (hd, l_nib.sort, label, Left),
        (List.last_exn(label), r_nib.sort, label, Right),
      ])
    | _ => None
    };
  };

  /* Sort-agnostic expansions (kept for is_leading) */
  let expansions: expansions =
    List.filter_map(~f=((_, form: def)) => expanding_of(form), forms)
    |> List.concat
    |> List.dedup_and_sort(~compare=Poly.compare);

  /* Sort-aware expansions */
  let sorted_expansions: sorted_expansions =
    List.filter_map(
      ~f=((_, form: def)) => sorted_expanding_of(form),
      forms,
    )
    |> List.concat;

  /* Those of a token, in order. Every token typed or pasted asks. */
  let expansions_of: Token.t => sorted_expansions = {
    /* Hashtbl.of_alist_multi prepends per key, so reverse first to keep order. */
    let tbl =
      List.rev(sorted_expansions)
      |> List.map(~f=((tok, _, _, _) as expansion) => (tok, expansion))
      |> Hashtbl.of_alist_multi((module String));
    t => Hashtbl.find_multi(tbl, t);
  };

  /* The one of them in a specific sort context, if there is one. */
  let in_sort =
      (sort: Sort.t, expansions: sorted_expansions)
      : option((FormLabel.t, Direction.t)) =>
    expansions
    |> List.find(~f=((_, s, _, _)) => s == sort)
    |> Option.map(~f=((_, _, lbl, dir)) => (lbl, dir));

  /* Try to get expansion for a token in a specific sort context.
     Returns None if no expansion exists for this sort. */
  let try_get =
      (sort: Sort.t, t: Token.t): option((FormLabel.t, Direction.t)) =>
    in_sort(sort, expansions_of(t));

  /* Get expansion for a token in a specific sort context.
     Returns monotile if no expansion exists for this sort.
     Exception: Rul context is permissive - falls back to any expansion.
     This is because Rul (case rules) contains Exp/Pat operands but has no
     direct forms for things like parens. Other sorts remain strict. */
  let choose =
      (expansions: sorted_expansions, sort: Sort.t, t: Token.t)
      : (FormLabel.t, Direction.t) =>
    switch (in_sort(sort, expansions)) {
    | Some(expansion) => expansion
    | None =>
      switch (sort) {
      | Rul =>
        /* Rul context: fall back to any expansion since rules contain
           Exp/Pat operands but have no direct operand forms. */
        switch (List.hd(expansions)) {
        | Some((_, _, lbl, dir)) => (lbl, dir)
        | None => ([t], Right)
        }
      | _ => ([t], Right)
      }
    };
  let get = (sort, t) => choose(expansions_of(t), sort, t);

  /* Where a token is typed. */
  type place = {
    /* What the tile before it goes on with */
    local: Sort.t,
    /* What it is all inside of */
    parent: Sort.t,
    /* Whether there is a `case` for a `|` to be a rule of */
    in_case: Lazy.t(bool),
  };

  let at_root = sort => {
    local: sort,
    parent: sort,
    in_case: lazy(false),
  };

  /* Try the local sort, then its parent, then the expression the token
     would open on its own. A module or signature only starts a member
     where the local sort says so, after `{` or `;`. Inside a member,
     falling back to the signature would take the `let` of `let x = 1 in x`
     for a declaration just because the closing brace is already there.
     The separator itself belongs to the enclosing body. */
  let effective_sort =
      (~expansions, { local, parent, _ }: place, t: Token.t): Sort.t => {
    let in_body = parent == Mod || parent == Sig;
    if (String.equal(t, ";") && in_body) {
      parent;
    } else {
      switch (expansions) {
      | [] => parent
      /* A derivation type variable already has a reading here. Closing
         the surrounding quotation must not promote it to a derivation
         expression opener (matched_prod, matched_sum, ...). */
      | expansions
          when
            local == Drv(Typ)
            && parent == Drv(Exp)
            && Option.is_none(in_sort(Exp, expansions))
            && Token.is_typ_var(t) => local
      | [_, ..._] as expansions =>
        (in_body ? [local, Exp] : [local, parent, Exp])
        |> List.find(~f=sort => Option.is_some(in_sort(sort, expansions)))
        |> Option.value(~default=parent)
      };
    };
  };

  /* The label of the form that a typed token opens, or is by itself, its sort,
     and the direction to expand it in: rightwards for leading delimiters,
     leftwards for trailing ones. Typing asks it (Insert), and so does paste of
     what was parsed otherwise (FastParse.as_typed). */
  let typed = (place: place, t: Token.t): (Sort.t, FormLabel.t, Direction.t) => {
    let expansions = expansions_of(t);
    let sort = effective_sort(~expansions, place, t);
    let (label, d) =
      switch (t) {
      | "|" when Lazy.force(place.in_case) =>
        /* SPECIAL CASE: Case rule delimiter.
           Inside a case, always expand | to Rule form regardless of local sort.

           Why this is needed: The Rule form's left nib is Exp (it expects an
           expression). But rule bodies can have type ascriptions like
           `expr : Type`, which means Relatives.sort returns Typ even though
           semantically we have an expression. Sort-specific expansion would
           fail to find | for Typ.

           This bypasses `get` entirely for | inside case expressions, forcing
           the Rule form label. A more principled fix might register | for
           multiple sorts (Exp, Typ, etc.). */
        (label_of(Compound(Rule)), Direction.Left)
      | "|" =>
        /* Outside case: | has no meaning, don't expand */
        ([t], Left)
      | _ => choose(expansions, sort, t)
      };
    (sort, label, d);
  };

  /* Whether the token is a leading delimiter in any sort. Asked on every
     shard insertion, so the answers are tabulated once (see
     is_infix_delimiter_op_prefix). */
  let is_leading: Token.t => bool = {
    let tbl =
      expansions
      |> List.filter_map(~f=((t, (_, d): (FormLabel.t, Direction.t))) =>
           switch (d) {
           | Left => Some(t)
           | Right => None
           }
         )
      |> Hash_set.of_list((module String));
    t => Hash_set.mem(tbl, t);
  };

  let is_taken = (~is_next: bool, t: Token.t): bool =>
    is_next || !is_ambiguous_polymorph(t) && !is_leading(t);
};

/* FormId lookup/classification layer (property-tested in
 * test/Test_FormId.re). */

let atomic_defs: list((atomic_form, (Token.t => bool, list(Mold.t)))) =
  List.map(~f=a => (a, get_atomic_form(a)), all_of_atomic_form);

/* Atomic candidates for a token, in atomic_form declaration order
 * (classification/remolding priority): (form, mold) pairs. The
 * InfixDelimiterPrefix class carries the TokInfix shape-role; all
 * other classes are token-and-sort determined and collapse to Tok. */
let atomic_candidates_uncached = (t: Token.t): list((t, Mold.t)) =>
  List.concat_map(
    ~f=
      ((a, (pred, molds))) =>
        pred(t)
          ? List.map(
              ~f=
                (m: Mold.t) =>
                  a == InfixDelimiterPrefix
                    ? (TokInfix(t), m) : (Tok(t), m),
              molds,
            )
          : [],
    atomic_defs,
  );

/* Memoized per token: accessors derive Tok molds on every read, and
 * the predicate scan above is the expensive part. Cleared when full:
 * typing a token makes each of its prefixes a token too, so the tokens
 * seen in a session grow without bound, far beyond those in the program.
 * Plain Hashtbl rather than Core.Memo.general(~cache_size_bound):
 * bounded Core.Memo updates a Hash_queue LRU list on every hit, which
 * is measurably slower here because mold_of calls this on every Tok read. */
let candidates_bound = 10_000;
let atomic_candidates_tbl: Hashtbl.t(Token.t, list((t, Mold.t))) =
  Hashtbl.create(~size=1024, (module String));
let base_candidates_tbl: Hashtbl.t(Token.t, list((t, Mold.t))) =
  Hashtbl.create(~size=1024, (module String));
/* Share the bound on misses. Hits on the path through mold_of are a
   single lookup, without another call for each token. */
let remember = (tbl, t, candidates) => {
  if (Hashtbl.length(tbl) >= candidates_bound) {
    Hashtbl.clear(tbl);
  };
  Hashtbl.set(tbl, ~key=t, ~data=candidates);
  candidates;
};
let atomic_candidates = (t: Token.t): list((t, Mold.t)) =>
  switch (Hashtbl.find(atomic_candidates_tbl, t)) {
  | Some(c) => c
  | None => remember(atomic_candidates_tbl, t, atomic_candidates_uncached(t))
  };

let remembered_tokens = () => (
  Hashtbl.length(atomic_candidates_tbl),
  Hashtbl.length(base_candidates_tbl),
);

/* label => (family, mold) pairs in candidate order: same_label_rank
 * first (stable, so ties keep declaration order), memoized. */
let compound_defs: FormLabel.t => list((family, Mold.t)) = {
  let tbl: Hashtbl.t(FormLabel.t, list((family, Mold.t))) =
    Hashtbl.Poly.create(~size=256, ());
  List.iter(
    ~f=
      ((fam, { label, mold, _ }: def)) => {
        let prev = Option.value(Hashtbl.find(tbl, label), ~default=[]);
        Hashtbl.set(tbl, ~key=label, ~data=prev @ [(fam, mold)]);
      },
    forms,
  );
  Hashtbl.map_inplace(tbl, ~f=rows =>
    List.stable_sort(
      ~compare=
        ((f1, m1: Mold.t), (f2, m2: Mold.t)) =>
          compare(same_label_rank(f1, m1.out), same_label_rank(f2, m2.out)),
      rows,
    )
  );
  label => Option.value(Hashtbl.find(tbl, label), ~default=[]);
};

/* Whether there is a compound form with this label where the sort is wanted. A
 * module member and the scrutinee of a case can be expressions. */
let is_compound = (label: FormLabel.t, sort: Sort.t): bool =>
  List.exists(compound_defs(label), ~f=((_, mold)) =>
    Sort.equal(mold.out, sort)
    || Sort.equal(mold.out, Exp)
    && (Sort.equal(sort, Mod) || Sort.equal(sort, Rul))
  );

/* An operator with no meaning here can be hiding a leading delimiter.
   In a derivation's case, `+|` can still give its bar to a rule, even
   though the following `=>` can also stand on its own. */
let hides_opener = {
  let openers =
    List.filter_map(forms, ~f=((_, { label, _ }: def)) =>
      switch (label) {
      | [first, _, ..._] when Token.is_potential_operator(first) =>
        Some(first)
      | []
      | [_, ..._] => None
      }
    )
    |> Token.sort_uniq;
  (place: Expansion.place, token) =>
    String.length(token) > 1
    && Token.is_potential_operator(token)
    && List.exists(openers, ~f=first =>
         String.length(first) < String.length(token)
         && String.is_suffix(token, ~suffix=first)
         && {
           let (_, label, side) = Expansion.typed(place, first);
           side == Left && List.length(label) > 1;
         }
       )
    && !is_compound([token], place.parent);
};

/* Candidate order breaks ties among junction-fitting molds during
 * remolding and picks the classified form, so the InfixDelimiterPrefix
 * backups go LAST: a symbolic prefix like `-` is also a real operator
 * (Minus/UnaryMinus), and the backup must not shadow it. The other
 * atomic classes stay ahead of compounds — they are forms in their own
 * right, and e.g. `()` must keep classifying as the empty-tuple operand
 * rather than as postfix ApEmpty. */
let base_candidates: FormLabel.t => list((t, Mold.t)) = {
  let compounds = label =>
    compound_defs(label) |> List.map(~f=((fam, m)) => (Compound(fam), m));
  let of_token = (t: Token.t) => {
    let is_backup = ((id, _): (t, Mold.t)) =>
      switch (id) {
      | TokInfix(_) => true
      | Compound(_)
      | Tok(_) => false
      };
    let (backups, atomics) =
      List.partition_tf(~f=is_backup, atomic_candidates(t));
    atomics @ compounds([t]) @ backups;
  };
  /* Memoized as atomic_candidates is: remolding asks for every tile. */
  label =>
    switch (label) {
    | [t] =>
      switch (Hashtbl.find(base_candidates_tbl, t)) {
      | Some(c) => c
      | None => remember(base_candidates_tbl, t, of_token(t))
      }
    | [_, _, ..._]
    | [] => compounds(label)
    };
};

/* Every defined mold of a label, in candidate order */
let base_molds = (label: FormLabel.t): list(Mold.t) =>
  base_candidates(label) |> List.map(~f=snd);

/* Rows, labels, and (family, out-sort) molds are built once at
 * startup; accessors below are single table lookups. defs_tbl groups
 * the flat table by family (rows in defs_of_rows order). */
let defs_tbl: Hashtbl.t(family, list(def)) = {
  let tbl = Hashtbl.Poly.create(~size=128, ());
  List.iter(
    ~f=
      f =>
        Hashtbl.set(
          tbl,
          ~key=f,
          ~data=
            forms |> List.filter(~f=((g, _)) => g == f) |> List.map(~f=snd),
        ),
    all_of_family,
  );
  tbl;
};
let defs_of = (fam: family): list(def) => Hashtbl.find_exn(defs_tbl, fam);

let unmolded_mold = (label: FormLabel.t, sort: Sort.t): Mold.t =>
  switch (label) {
  | [t]
      when Token.is_potential_operator(t) && !Token.is_potential_operand(t) =>
    Mold.mk_bin(Precedence.max, sort, [])
  | _ => Mold.mk_op(sort, [])
  };

/* Fallback mold for a compound family asked for at a sort it has no row
 * at (in practice stored sort Sort.Any, from classify_label on a
 * misplaced compound). A multi-token family keeps one of its OWN rows,
 * preferring the first declared row in the requested language layer
 * (non-Drv for non-Drv / Sort.Any requests — e.g. Exp for If, Let, Ap,
 * ListLit, Rul for Rule — and Drv only when the request is Drv, falling
 * back to the first row only if the family has no row in that layer,
 * e.g. Drv-only multi-token forms). That way a tile with children never
 * wears a childless mold: a childless fallback has no inner sorts,
 * which made MakeTerm and Segment.remold_tile index past `in_` and
 * raise Invalid_argument("List.nth_exn ...") (formerly Failure("nth") —
 * e.g. a case rule in a module member parsed at Mod root). The sort
 * mismatch is for statics to report, not for the mold to erase. A
 * single-token family gets the Any-fallback. */
let fallback_mold_of_family = (fam: family, ~want_drv: bool): Mold.t => {
  let label = label_of_family(fam);
  switch (label, defs_of(fam)) {
  | ([_, _, ..._], [first, ..._] as defs) =>
    /* Stay in the requested language layer: never pick a Drv row for a
     * non-Drv / Sort.Any fallback when a non-Drv row exists (e.g. If
     * and Let declare Drv(Exp) before Exp), and pick a Drv row when
     * the request is Drv. */
    switch (
      List.find(defs, ~f=(d: def) =>
        Bool.equal(Sort.is_drv(d.mold.out), want_drv)
      )
    ) {
    | Some(d) => d.mold
    | None => first.mold
    }
  /* a multi-token family with no rows would bring back the childless
   * mold (and the List.nth_exn crash); every such family has rows */
  | ([_, _, ..._], []) =>
    failwith(
      "Form.fallback_mold_of_family: multi-token family without rows: "
      ++ show_family(fam),
    )
  | ([] | [_], _) => unmolded_mold(label, Sort.Any)
  };
};

let family_mold_tbl: Hashtbl.t((family, Sort.t), Mold.t) = {
  let tbl = Hashtbl.Poly.create(~size=512, ());
  List.iter(
    ~f=
      f => {
        List.iter(
          ~f=
            (def: def) =>
              if (!Hashtbl.mem(tbl, (f, def.mold.out))) {
                Hashtbl.set(tbl, ~key=(f, def.mold.out), ~data=def.mold);
              },
          defs_of(f),
        );
        /* Cache the Sort.Any fallback (the stored sort for misplaced
         * compounds) at startup so Tile.mold is a single table lookup
         * and row-less multi-token families fail at startup. */
        if (!Hashtbl.mem(tbl, (f, Sort.Any))) {
          let any_mold =
            f == Parens
              ? Mold.mk_op(Sort.Any, [Sort.Any])
              : fallback_mold_of_family(f, ~want_drv=false);
          Hashtbl.set(tbl, ~key=(f, Sort.Any), ~data=any_mold);
        };
      },
    all_of_family,
  );
  tbl;
};

/* The mold of a form at the tile's stored sort. By case:
 * - Compound with a family row whose out sort matches the requested
 *   sort: that row (preferred via family_mold_tbl lookup).
 * - Compound, no row matching the requested sort (in particular
 *   sort=Any always: no form has out=Any; cached in family_mold_tbl
 *   under (fam, Any) at startup):
 *   - Parens: wraps one child at the requested sort.
 *   - multi-token family: falls back to the first declared row in the
 *     requested language layer (non-Drv for non-Drv / Sort.Any requests
 *     — e.g. Exp for If, Let, Ap, ListLit, Rul for Rule — and Drv only
 *     when the request is Drv; first row if the family has no row in
 *     that layer), so a tile with children never wears a childless
 *     mold. That row's out sort is kept, so the mold's out can differ
 *     from the tile's stored sort (callers testing `mold.out` see the
 *     row's sort, not Any).
 *   - single-token family: the Any-fallback.
 * - Tok: the first atomic-candidate mold with that out sort
 *   (atomic_form declaration order), else the fallback at the stored
 *   sort (editor-classified fallbacks store Any; printer-built leaves
 *   store a concrete sort).
 * - TokInfix: the InfixDelimiterPrefix bin, uniformly at any sort. */
let mold_of = (f: t, sort: Sort.t): Mold.t =>
  switch (f) {
  | Compound(fam) =>
    /* Prefer the row whose out sort matches the requested sort; when no
     * row matches, fall back to the first row in the requested layer
     * (cached under Sort.Any for non-Drv sorts). */
    switch (Hashtbl.find(family_mold_tbl, (fam, sort))) {
    | Some(mold) => mold
    /* parens wrap one child at every sort, but the family table only
     * registers rows at the grammar's declared sorts (plus Any); the
     * childless fallback would crash parenthesize at unregistered
     * sorts (Test_MakeTerm parenthesize-at-Any regression) */
    | None when fam == Parens => Mold.mk_op(sort, [sort])
    | None =>
      if (Sort.is_drv(sort)) {
        fallback_mold_of_family(fam, ~want_drv=true);
      } else {
        /* Non-Drv fallback matches the cached Sort.Any entry */
        Hashtbl.find_exn(
          family_mold_tbl,
          (fam, Sort.Any),
        );
      }
    }
  | Tok(t) =>
    switch (
      List.find(
        ~f=((_, m): (t, Mold.t)) => m.out == sort,
        atomic_candidates(t),
      )
    ) {
    | Some((_, m)) => m
    | None => unmolded_mold([t], sort)
    }
  | TokInfix(_) => Mold.mk_bin(Precedence.concave_grout, sort, [])
  };

/* Classify a label at a sort: the (form, sort) pair to store on the
 * tile, chosen so that mold_of(form, sort) yields the classified
 * mold. First base candidate whose mold fits the sort (candidate
 * order — so TokInfix only wins for tokens with no form of their own
 * at that sort: var-shaped prefixes lose to the Var class, symbolic
 * prefixes like `-` to their operator forms); no fit => the first
 * compound (or Tok) with stored sort Any. */
let classify_label = (sort: Sort.t, label: FormLabel.t): (t, Sort.t) => {
  let fits = ((_, m): (t, Mold.t)): bool => m.out == sort;
  switch (List.find(~f=fits, base_candidates(label))) {
  | Some((id, _)) => (id, sort)
  | None =>
    switch (compound_defs(label)) {
    | [(fam, _), ..._] => (Compound(fam), Sort.Any)
    | [] =>
      switch (label) {
      /* head token; unregistered multi-token labels don't arise from
       * the grammar */
      | [t, ..._] => (Tok(t), Sort.Any)
      | [] => (Tok(Token.empty), Sort.Any)
      }
    }
  };
};

/* The (form, sort) stamped on a tile that explicitly parenthesizes a
 * segment (Segment.parenthesize). classify_label can't be used for
 * this: parenthesization must always produce the Parens form, and at
 * Drv(Exp)/Drv(Pat) classify_label finds the Ap form first (see
 * same_label_rank). At a sort with no grouping form the same
 * fallback applies even if the sort has an application form. */
let parens_form = (sort: Sort.t): (t, Sort.t) =>
  switch (sort) {
  | Exp
  | Pat
  | Typ
  | TPat
  | Drv(Prop)
  | Drv(Exp)
  | Drv(Pat)
  | Drv(Typ) => (Compound(Parens), sort)
  | _ => (Compound(Parens), Sort.Any)
  };

let remold_candidates =
    (label: FormLabel.t, sort: Sort.t): list((t, Sort.t)) =>
  base_candidates(label)
  |> List.filter(~f=((_, m): (t, Mold.t)) => m.out == sort)
  |> List.map(~f=((id, _)) => (id, sort));
