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
 * takes, one row per out sort (exception: Dot's duplicate Typ row,
 * see below). All rows of a family share its outer-nib shape-role,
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
      mk_infix(Typ, ~r=Label, P.type_dot),
      /* deliberately duplicated Typ row: `.` is offered twice as a
       * remold candidate at Typ (two historically distinct forms
       * whose molds coincide) */
      mk_infix(Typ, ~r=Label, P.type_dot),
      mk_infix(Drv(Exp), P.dot),
    ]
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
      mk_post_c(LT, P.ap, Drv(Exp), []),
    ]
  | Ap => [
      mk_post_c(LT, P.ap, Exp, [Exp]),
      mk_post_c(LT, P.ap, Pat, [Pat]),
      mk_post_c(LT, P.type_sum_ap, Typ, [Typ]),
      /* parameterized alias head: `type T(a, b) = …` */
      mk_post_c(LT, P.ap, TPat, [TPat]),
      mk_post_c(LT, P.ap, Drv(Exp), [Drv(Exp)]),
      mk_post_c(LT, P.ap, Drv(Pat), [Drv(Pat)]),
    ]
  | ApExpTyp => [mk_post_c(L, P.ap, Exp, [Typ])]
  | Case => [mk_op_c(L, Exp, [Rul]), mk_op_c(L, Drv(Exp), [Drv(Exp)])]
  | Test => [mk_op_c(L, Exp, [Exp])]
  | ProofOf => [mk_op_c(L, Typ, [Exp])]
  | ProofObject => [mk_op_c(L, Exp, [Exp])]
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
  | Theorem => [mk_pre_c(L, P.let_, Exp, [Pat, Exp])]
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

/* These are tokens that have proven annoying as TyDi suggestions.
 * This category is doubly nominative in that it has proven hard
 * to derive automatically; typically these are annoying bacause
 * they have a prefix that occurs more commonly */
let annoying_delims = ["|>", "||", "::", "!=", "!=.", "**."];
let is_annoying_delim = t =>
  List.mem(annoying_delims, t, ~equal=String.equal);

/* Words that continue a form, like `then` and `else`. */
let infix_delimiter_words: list(Token.t) =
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
  |> List.dedup_and_sort(~compare=Poly.compare);

/* Including the complete words. While typing, all of these can
   take the backup infix mold between operands. */
let infix_delimiter_ops_prefixes: list(Token.t) =
  List.concat_map(infix_delimiter_words, ~f=Token.prefixes);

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

/* Proper prefixes of any delimiter of a multi-delimiter form (leading or
   trailing). CanonicalCompletion only records a witness prefix (typed_len)
   for a token that strictly prefixes a missing shard of such a form. */
let is_compound_delimiter_prefix: Token.t => bool = {
  let tbl =
    forms
    |> List.filter_map(~f=((_, { label, _ }: def)) =>
         List.length(label) >= 2 ? Some(label) : None
       )
    |> List.concat
    |> List.concat_map(~f=t =>
         List.filter(Token.prefixes(t), ~f=p => !Token.equal(p, t))
       )
    |> Hash_set.of_list((module String));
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
  | Var => (Token.is_var, [op(Exp), op(Pat)])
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
        op(Mod),
        op(Sig),
        op(MPat),
        op(Drv(Typ)),
        op(Label),
      ],
    )
  | ImplicitHoleMarker => (
      Token.is_implicit_hole_marker,
      [
        op(Exp),
        op(Pat),
        op(Typ),
        op(TPat),
        op(Mod),
        op(Sig),
        op(MPat),
        op(Drv(Typ)),
        op(Label),
      ],
    )
  /* the concave-grout marker is an OPERATOR hole: it molds as a bin
     at grout precedence, so the typing parse of `1 ⧖ 2` needs no
     extra grout and stripping the tile leaves exactly the concave
     grout it stands for. Those are the delimiter-prefix backup molds;
     Piece.is_infix_delimiter_op_prefix also checks the token, so a
     `⧖` tile is not mistaken for a pending delimiter. */
  | ConcaveHoleMarker => (
      Token.is_concave_hole_marker,
      infix_delimiter_prefix_molds,
    )
  | LLMHole => (
      Token.is_llm_hole,
      [op(Exp), op(Pat), op(Typ), op(TPat), op(Label)],
    )
  | Wild => (Token.is_wild, [op(Pat), op(Typ), op(Drv(Exp)), op(Label)])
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
  let get = (sort: Sort.t, t: Token.t): (FormLabel.t, Direction.t) => {
    let expansions = expansions_of(t);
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
  };

  /* Where a token is typed. */
  type place = {
    /* What the tile before it goes on with */
    local: Sort.t,
    /* What it is all inside of */
    parent: Sort.t,
    /* Whether there is a `case` for a `|` to be a rule of */
    in_case: Lazy.t(bool),
  };

  /* The sort that decides: the first that expands the token of the local one,
     the parent's, and Exp. As in remolding, what has no form in its place is
     the expression it would be on its own: bare expressions are module items,
     and read as expressions between the braces of a signature and the brackets
     of a type too, closed already or not.
     Special case: a semicolon with a Mod or Sig parent prefers that (for ModSeq
     or SigSeq over CellJoin). */
  let effective_sort = ({ local, parent, _ }: place, t: Token.t): Sort.t =>
    if (String.equal(t, ";") && (parent == Sort.Mod || parent == Sort.Sig)) {
      parent;
    } else {
      switch (expansions_of(t)) {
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
        /* The scrutinee and what stands between rules are expressions,
           even directly in a module: `case let x = 1 in x | _ => 2 end`. */
        (
          Sort.equal(local, Rul)
            ? [local, Exp, parent] : [local, parent, Exp]
        )
        |> List.find(~f=sort => Option.is_some(in_sort(sort, expansions)))
        |> Option.value(~default=parent)
      };
    };

  /* The label of the form that a typed token opens, or is by itself, its sort,
     and the direction to expand it in: rightwards for leading delimiters,
     leftwards for trailing ones. Typing asks it (Insert), and so does paste of
     what was parsed otherwise (FastParse.as_typed). */
  let typed = (place: place, t: Token.t): (Sort.t, FormLabel.t, Direction.t) => {
    let sort = effective_sort(place, t);
    let (label, d) =
      switch (t) {
      | _ when Token.is_string_delim(t) || Token.is_quoted_label_delim(t) =>
        /* Special case for constructing string/label literals. */
        ([t ++ t], Direction.Left)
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
        (label_of(Compound(Rule)), Left)
      | "|" =>
        /* Outside case: | has no meaning, don't expand */
        ([t], Left)
      | _ => get(sort, t)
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
};

/* FormId lookup/classification layer (property-tested in
 * test/Test_FormId.re). */

let atomic_defs: list((atomic_form, (Token.t => bool, list(Mold.t)))) =
  List.map(~f=a => (a, get_atomic_form(a)), all_of_atomic_form);
/* The classes of free-text token t as an atom of mold m: Var and IntLit
 * share a mold, so this, not the mold, tells a variable from a literal,
 * a constructor or a wildcard in the same position. */
let atomic_classes = (t: Token.t, m: Mold.t): list(atomic_form) =>
  List.filter_map(
    ~f=
      ((a, (pred, molds))) =>
        pred(t) && List.mem(molds, m, ~equal=Mold.equal) ? Some(a) : None,
    atomic_defs,
  );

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
let atomic_candidates_bound = 10_000;
let atomic_candidates_tbl: Hashtbl.t(Token.t, list((t, Mold.t))) =
  Hashtbl.create(~size=1024, (module String));
let atomic_candidates = (t: Token.t): list((t, Mold.t)) =>
  switch (Hashtbl.find(atomic_candidates_tbl, t)) {
  | Some(c) => c
  | None =>
    let c = atomic_candidates_uncached(t);
    if (Hashtbl.length(atomic_candidates_tbl) >= atomic_candidates_bound) {
      Hashtbl.clear(atomic_candidates_tbl);
    };
    Hashtbl.set(atomic_candidates_tbl, ~key=t, ~data=c);
    c;
  };

let remembered_tokens = () => Hashtbl.length(atomic_candidates_tbl);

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
 * module's member can be an expression. */
let is_compound = (label: FormLabel.t, sort: Sort.t): bool =>
  List.exists(compound_defs(label), ~f=((_, mold)) =>
    Sort.equal(mold.out, sort)
    || Sort.equal(mold.out, Exp)
    && Sort.equal(sort, Mod)
  );
let is_hole_label = (t: string) =>
  String.equal(t, " ")
  || Token.is_explicit_hole(t)
  || Token.is_implicit_hole_marker(t)
  || Token.is_concave_hole_marker(t)
  || Token.is_llm_hole(t);

/* A form only a member level holds: every compound row of [label] is
 * Mod or Sig sorted (`let =`, `type =`, `module =`, a sig's `let` and
 * `module`). Only the compound rows: a one-token label (a sig's `let`)
 * also spells that token's atomic molds, a variable's. */
let is_member_label = (label: FormLabel.t): bool =>
  switch (compound_defs(label)) {
  | [] => false
  | rows =>
    List.for_all(~f=((_, m: Mold.t)) => Sort.is_member_list(m.out), rows)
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
  let tbl: Hashtbl.t(Token.t, list((t, Mold.t))) =
    Hashtbl.create(~size=1024, (module String));
  label =>
    switch (label) {
    | [t] => Hashtbl.find_or_add(tbl, t, ~default=() => of_token(t))
    | [_, _, ..._]
    | [] => compounds(label)
    };
};

/* Every defined mold of a label, in candidate order */
let base_molds = (label: FormLabel.t): list(Mold.t) =>
  base_candidates(label) |> List.map(~f=snd);

let family_index: family => int =
  fun
  | TypeArrow => 0
  | CellJoin => 1
  | Plus => 2
  | Minus => 3
  | Times => 4
  | Power => 5
  | FPower => 6
  | Divide => 7
  | Equals => 8
  | StringConcat => 9
  | Lt => 10
  | Gt => 11
  | NotEquals => 12
  | Gte => 13
  | Lte => 14
  | FPlus => 15
  | FMinus => 16
  | FTimes => 17
  | FDivide => 18
  | FEquals => 19
  | FLt => 20
  | FGt => 21
  | FNotEquals => 22
  | FGte => 23
  | FLte => 24
  | LogicalAnd => 25
  | LogicalOrLegacy => 26
  | LogicalOr => 27
  | ListConcat => 28
  | Cons => 29
  | TypeAsc => 30
  | TupleLabeled => 31
  | Dot => 32
  | TupleExtension => 33
  | Not => 34
  | SumSingle => 35
  | UnaryMinus => 36
  | Comma => 37
  | ListLit => 38
  | Parens => 39
  | ApEmpty => 40
  | Ap => 41
  | ApExpTyp => 42
  | Case => 43
  | Test => 44
  | ProofOf => 45
  | ProofObject => 46
  | HintedTest => 47
  | Fun => 48
  | Fix => 49
  | TypFun => 50
  | TypAbs => 51
  | Poly => 52
  | Forall => 53
  | Rec => 54
  | Rule => 55
  | Pipeline => 56
  | FilterHide => 57
  | FilterEval => 58
  | FilterPause => 59
  | FilterDebug => 60
  | Use => 61
  | OfProp => 62
  | OfCtx => 63
  | OfJdmt => 64
  | OfAlfaExp => 65
  | OfAlfaTyp => 66
  | OfAlfaPat => 67
  | OfAlfaTPat => 68
  | Subst => 69
  | Glb => 70
  | Val => 71
  | Eval => 72
  | Entail => 73
  | UnaryEntail => 74
  | Consistent => 75
  | MatchedArrow => 76
  | MatchedProd => 77
  | MatchedSum => 78
  | Valid => 79
  | Syn => 80
  | And => 81
  | Impl => 82
  | If => 83
  | Let => 84
  | Theorem => 85
  | TypeAlias => 86
  | ModBody => 87
  | ModLet => 88
  | ModType => 89
  | ModuleExp => 90
  | ModuleMod => 91
  | SigLet => 92
  | SigModule => 93;

let family_count = List.length(all_of_family);

let sort_index: Sort.t => int =
  fun
  | Any => 0
  | Pat => 1
  | Typ => 2
  | TPat => 3
  | Rul => 4
  | Exp => 5
  | Mod => 6
  | Sig => 7
  | MPat => 8
  | Label => 9
  | Drv(Jdmt) => 10
  | Drv(Ctx) => 11
  | Drv(Prop) => 12
  | Drv(Exp) => 13
  | Drv(Pat) => 14
  | Drv(Typ) => 15
  | Drv(TPat) => 16;

let sort_count = List.length(Sort.all);

/* Rows, labels, and (family, out-sort) molds are built once at
 * startup; accessors below are direct array lookups indexed by
 * family_index / sort_index. */
let family_arity_tbl: array(int) = {
  let arr = Array.create(~len=family_count, -1);
  List.iter(
    all_of_family,
    ~f=f => {
      let i = family_index(f);
      assert(arr[i] == (-1));
      arr[i] = List.length(label_of_family(f));
    },
  );
  arr;
};
let arity_of_family = (fam: family): int => family_arity_tbl[family_index(
                                                                fam,
                                                              )];

let family_ends_with_in_tbl: array(bool) = {
  let arr = Array.create(~len=family_count, false);
  List.iter(all_of_family, ~f=f =>
    arr[family_index(f)] =
      Option.equal(String.equal, List.last(label_of_family(f)), Some("in"))
  );
  arr;
};
let ends_with_in_family = (fam: family): bool => family_ends_with_in_tbl[family_index(
                                                                    fam,
                                                                    )];

let defs_tbl: array(list(def)) = {
  let arr = Array.create(~len=family_count, []);
  List.iter(all_of_family, ~f=f => arr[family_index(f)] = defs_of_rows(f));
  arr;
};
let defs_of = (fam: family): list(def) => defs_tbl[family_index(fam)];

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

let op_molds: array(Mold.t) = {
  let seen = Array.create(~len=sort_count, false);
  let arr = Array.create(~len=sort_count, Mold.mk_op(Sort.Any, []));
  List.iter(
    Sort.all,
    ~f=s => {
      let i = sort_index(s);
      assert(!seen[i]);
      seen[i] = true;
      arr[i] = Mold.mk_op(s, []);
    },
  );
  arr;
};

let tok_infix_molds: array(Mold.t) = {
  let arr =
    Array.create(
      ~len=sort_count,
      Mold.mk_bin(Precedence.concave_grout, Sort.Any, []),
    );
  List.iter(Sort.all, ~f=s =>
    arr[sort_index(s)] = Mold.mk_bin(Precedence.concave_grout, s, [])
  );
  arr;
};

/* Every atomic_form except ConcaveHoleMarker and InfixDelimiterPrefix
 * only carries op(out) molds. Checked at startup so the Tok fast path
 * in mold_of cannot drift if a new atomic_form is added. */
let () =
  List.iter(atomic_defs, ~f=((a, (_, molds))) =>
    switch (a) {
    | ConcaveHoleMarker
    | InfixDelimiterPrefix => ()
    | Var
    | DrvVar
    | ExplicitHole
    | ImplicitHoleMarker
    | LLMHole
    | Wild
    | String
    | QuotedLabel
    | IntLit
    | FloatLit
    | BoolLit
    | LivelitName
    | ProjectorInvoke
    | UndefinedLit
    | EmptyList
    | EmptyTuple
    | EmptyModule
    | Deferral
    | TyVar
    | TyVarP
    | Ctr
    | MPatName
    | LabelName
    | Type =>
      List.iter(molds, ~f=(m: Mold.t) =>
        if (!Mold.equal(m, op(m.out))) {
          failwith(
            "Form: atomic_form " ++ show_atomic_form(a) ++ " has non-op mold",
          );
        }
      )
    }
  );

/* First bytes that can start a Tok with a non-op mold: ASCII operator
 * chars, any non-ASCII UTF-8 lead byte (Unicode operators and the
 * concave hole marker `⧖`), or any InfixDelimiterPrefix start byte. */
let tok_op_first_byte: array(bool) =
  Array.init(256, ~f=b =>
    b >= 128
    || Token.is_potential_operator(String.make(1, Char.of_int_exn(b)))
  );

let tok_special_first_byte: array(bool) = {
  let arr = Array.copy(tok_op_first_byte);
  List.iter(infix_delimiter_ops_prefixes @ symbolic_delim_prefixes, ~f=p =>
    if (String.length(p) > 0) {
      arr[Char.to_int(p.[0])] = true;
    }
  );
  arr;
};

let family_mold_tbl: array(Mold.t) = {
  let arr =
    Array.create(~len=family_count * sort_count, Mold.mk_op(Sort.Any, []));
  List.iter(
    all_of_family,
    ~f=f => {
      let base = family_index(f) * sort_count;
      let defs = defs_of(f);
      let fallback_non_drv =
        f == Parens
          ? Mold.mk_op(Sort.Any, [Sort.Any])
          : fallback_mold_of_family(f, ~want_drv=false);
      let fallback_drv =
        f == Parens
          ? Mold.mk_op(Sort.Any, [Sort.Any])
          : fallback_mold_of_family(f, ~want_drv=true);
      List.iter(
        Sort.all,
        ~f=s => {
          let mold =
            switch (
              List.find(defs, ~f=(d: def) => Sort.equal(d.mold.out, s))
            ) {
            | Some(d) => d.mold
            | None when f == Parens => Mold.mk_op(s, [s])
            | None => Sort.is_drv(s) ? fallback_drv : fallback_non_drv
            };
          arr[base + sort_index(s)] = mold;
        },
      );
    },
  );
  arr;
};

/* The mold of a form at the tile's stored sort. By case:
 * - Compound with a family row whose out sort matches the requested
 *   sort: that row.
 * - Compound, no row matching the requested sort (in particular
 *   sort=Any always: no form has out=Any):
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
 *   All (family, sort) answers are precomputed in family_mold_tbl.
 * - Tok: the first atomic-candidate mold with that out sort
 *   (atomic_form declaration order), else the fallback at the stored
 *   sort (editor-classified fallbacks store Any; printer-built leaves
 *   store a concrete sort). Fast-paths tokens that cannot match
 *   ConcaveHoleMarker, InfixDelimiterPrefix, or potential operators.
 * - TokInfix: the InfixDelimiterPrefix bin, uniformly at any sort. */
let mold_of = (f: t, sort: Sort.t): Mold.t =>
  switch (f) {
  | Compound(fam) => family_mold_tbl[family_index(fam)
                                     * sort_count
                                     + sort_index(sort)]
  | Tok(t) =>
    let is_plain_op =
      if (String.length(t) == 0) {
        false;
      } else {
        let b = Char.to_int(t.[0]);
        !tok_special_first_byte[b]
        || !tok_op_first_byte[b]
        && !is_infix_delimiter_op_prefix(t);
      };
    if (is_plain_op) {
      op_molds[sort_index(sort)];
    } else {
      switch (
        List.find(
          ~f=((_, m): (t, Mold.t)) => m.out == sort,
          atomic_candidates(t),
        )
      ) {
      | Some((_, m)) => m
      | None => unmolded_mold([t], sort)
      };
    };
  | TokInfix(_) => tok_infix_molds[sort_index(sort)]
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
 * same_label_rank). Sorts with no registered paren row (Rul, Mod,
 * Sig, MPat, Any, remaining Drv) do fall back to classify_label:
 * (Parens, Any) with the op fallback mold. */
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
  | _ => classify_label(sort, Token.tuple_lbl)
  };

let remold_candidates =
    (label: FormLabel.t, sort: Sort.t): list((t, Sort.t)) =>
  base_candidates(label)
  |> List.filter(~f=((_, m): (t, Mold.t)) => m.out == sort)
  |> List.map(~f=((id, _)) => (id, sort));

/* Like remold_candidates, but compound forms only: a single token never
   resolves to an atomic form (a variable) here. */
let compound_remold_candidates = (label: FormLabel.t, sort: Sort.t): list(t) =>
  compound_defs(label)
  |> List.filter_map(~f=((fam, m): (family, Mold.t)) =>
       Sort.equal(m.out, sort) ? Some(Compound(fam)) : None
     );
