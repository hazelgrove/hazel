open Util;
open PrettySegment;
open Base;
open Poly;
let mk_space = Secondary.mk_space;
let mk_newline = Secondary.mk_newline;
open Language;

/* Convert a list of Secondary.t to a Segment.t */
let secondary_to_segment = (secondaries: list(Secondary.t)): Segment.t =>
  List.map(~f=s => Piece.Secondary(s), secondaries);

module Settings = {
  /* How to handle secondary (whitespace/comments) in output */
  type secondary_handling =
    | PreserveExact /* Use exactly what's stored in term annotations (for round-tripping) */
    | AutoFormat; /* Generate heuristically (original behavior) */

  /* How to handle parenthesization during output.
     See plans/secondary-in-terms-v2.md for detailed analysis. */
  type parenthesization =
    | Defensive /* Add parens based on precedence to ensure correct re-parsing (original behavior) */
    | Structural; /* Only emit parens that exist in term structure (for round-tripping) */

  /* How to format labels (backtick quoting).
     Note: Neither option gives perfect round-tripping because the original
     quoting information is lost during parsing. Labels like `a` (quoted but
     unnecessary) become just "a" in the term, so we can't know to re-quote them. */
  type label_format =
    | QuoteWhenNecessary /* Only add backticks for non-identifiers (original behavior) */
    | AlwaysQuote; /* Always add backticks to labels */

  type t = {
    secondary: secondary_handling,
    parenthesization,
    label_format,
    inline: bool, /* Only applies when secondary = AutoFormat */
    fold_case_clauses: bool,
    fold_fn_bodies: [
      | `Fold
      | `Text
      | `NoFold
    ],
    project_tables: bool,
    hide_fixpoints: bool,
    show_filters: bool,
    show_ascriptions: bool,
    show_unknown_as_hole: bool,
    /* Emit recorded surface spellings of literals/labels (007, 1e3, `a`).
       On for code display and roundtripping; off for result views, where
       values print canonically (evaluation copies drop lexemes anyway,
       so keeping them would render results inconsistently). Hole and
       unknown-operator lexemes are always emitted. */
    use_literal_lexemes: bool,
    /* Emit lexeme-less EmptyHole as an explicit "?" TILE instead of Grout —
       used by FastParse so a source `?` lands as the tile the typing parser
       would make, keeping explicit `?` holes distinct from Grout
       (whose text serialization is the `¿` marker). A recorded hole
       lexeme still wins: it is the source spelling. */
    hole_tiles: bool,
    /* Show the quantifiers and type abstractions that implicit
       quantification inserts (ImplicitQuantification); off removes them,
       showing types and terms as written. */
    show_implicit_quantifiers: bool,
    /* Put `…` for what lies deep in a type that written out is far longer than
       what is held of it (Typ.cut_to_show). On where a term is shown to
       somebody. Never on where the segment goes into a program, as with the `…`
       in it that is another program. */
    cut_types: bool,
  };

  /* For showing a term. */
  let of_core = (~inline, ~fold_fn_bodies=?, settings: CoreSettings.t) => {
    secondary: AutoFormat,
    use_literal_lexemes: false,
    parenthesization: Defensive,
    label_format: QuoteWhenNecessary,
    inline,
    show_ascriptions: settings.evaluation.show_ascriptions,
    fold_case_clauses: !settings.evaluation.show_case_clauses,
    project_tables: settings.evaluation.project_tables,
    fold_fn_bodies:
      fold_fn_bodies
      |> Option.value(
           ~default=settings.evaluation.show_fn_bodies ? `NoFold : `Fold,
         ),
    hide_fixpoints: !settings.evaluation.show_fixpoints,
    show_filters: settings.evaluation.show_stepper_filters,
    show_unknown_as_hole: true,
    hole_tiles: false,
    show_implicit_quantifiers: settings.show_implicit_quantifiers,
    cut_types: true,
  };

  /* For a term that goes into a program. */
  let editable = (~inline) => {
    {
      secondary: AutoFormat,
      use_literal_lexemes: true,
      parenthesization: Defensive,
      label_format: QuoteWhenNecessary,
      inline,
      fold_case_clauses: false,
      project_tables: false,
      fold_fn_bodies: `NoFold,
      show_ascriptions: true,
      hide_fixpoints: false,
      show_filters: true,
      show_unknown_as_hole: true,
      hole_tiles: false,
      show_implicit_quantifiers: true,
      cut_types: false,
    };
  };
};

/* Wrap segment content with secondary from a term's annotation.
   With PreserveExact: always emit stored secondary (even if empty).
   With AutoFormat: return content unchanged (heuristic spacing applies elsewhere). */
let wrap_with_secondary =
    (
      ~secondary: Settings.secondary_handling,
      term: IdTagged.t('a),
      content: Segment.t,
    )
    : Segment.t =>
  switch (secondary) {
  | PreserveExact =>
    let (before, after) = term.annotation.secondary;
    /* Always emit stored secondary, even if empty ([] @ content @ [] = content) */
    secondary_to_segment(before) @ content @ secondary_to_segment(after);
  | AutoFormat => content
  };

/* Lexeme validation: annotations may carry the surface spelling of
   single-token terms (IdTag.lexeme). Use it verbatim only when it still
   denotes the term's value — terms rebuilt with stale annotations must
   never misprint. */
let hole_lexeme = (ann: IdTagged.IdTag.t): option(string) =>
  switch (ann.lexeme) {
  | Some(l)
      when
        Token.is_explicit_hole(l)
        || Token.is_llm_hole(l)
        || Token.is_implicit_hole_marker(l) =>
    Some(l)
  | _ => None
  };

let op_lexeme = (ann: IdTagged.IdTag.t): option(string) =>
  switch (ann.lexeme) {
  | Some(l)
      when
        Token.is_potential_operator(l)
        || Form.is_infix_delimiter_op_prefix(l) =>
    Some(l)
  | _ => None
  };

/* Reconstruct an unknown-op tile from its lexeme, mirroring insertion
   molding: a DEFINED token stranded in an unparseable position keeps
   its defined bin mold (the : of `? : ? t ?` keeps Cast's mold);
   operand-shaped keyword prefixes get the concave-grout bin mold of
   the host sort (TokInfix); truly unknown ops the Any-sorted
   max-precedence fallback (Tok at Any). */
/* Insertion-time sort context is unrecorded, so approximate: host
   sort, then Exp, then the undefined-token fallbacks. Residual sort
   drift is absorbed by equiv_mod_grout(~mold_sorts=false). */
let op_form_with =
    (~shape_filter, ~fallback: (Form.t, Sort.t), sort, op): (Form.t, Sort.t) => {
  let cands =
    Form.base_candidates([op])
    |> List.filter(~f=((_, m): (Form.t, Mold.t)) => shape_filter(m));
  let at_sort = srt =>
    List.filter(~f=((_, m): (Form.t, Mold.t)) => m.out == srt, cands);
  switch (at_sort(sort), at_sort(Sort.Exp)) {
  | ([(f, m), ..._], _)
  | ([], [(f, m), ..._]) => (f, m.out)
  | ([], []) => fallback
  };
};

let op_form = (sort, op): (Form.t, Sort.t) =>
  op_form_with(
    ~shape_filter=Mold.is_infix_op,
    ~fallback=
      Form.is_infix_delimiter_op_prefix(op)
        ? (Form.TokInfix(op), sort) : (Form.Tok(op), Sort.Any),
    sort,
    op,
  );

/* Stranded prefix op (the unary - of `? : - ?` on the typ side) */
let pre_op_form = (sort, op): (Form.t, Sort.t) =>
  op_form_with(
    ~shape_filter=Mold.is_prefix_op,
    /* no (form, sort) spells a fallback PREFIX mold; Tok at Any is
       the unmolded stand-in */
    ~fallback=(Form.Tok(op), Sort.Any),
    sort,
    op,
  );

let op_tile_of = (id, (form, sort): (Form.t, Sort.t)): Piece.t =>
  Tile({
    id,
    form,
    sort,
    shards: [0],
    children: [],
  });

let op_tile = (id, sort, op): Piece.t => op_tile_of(id, op_form(sort, op));

let pre_op_tile = (id, sort, op): Piece.t =>
  op_tile_of(id, pre_op_form(sort, op));

/* The precedence at which the i-th operand of a MultiHole is
   parenthesized: that of the operator printed next to it. A hole
   carrying an operator lexeme (an unknown infix op, or a defined or
   prefix op stranded at a foreign sort; see any_to_pretty) prints with
   that op's tile, so its operands bind at the tile mold's nibs; every
   other hole prints concave grout (`⧖`) between its operands. */
let hole_operand_precedence =
    (ann: IdTagged.IdTag.t, sort: Sort.t, xs: list('a))
    : (int => Precedence.t) => {
  /* Atoms sit at Precedence.max and never need parens, so an op molded
     there (an unknown op, Form.unmolded_mold) or with no operand slot (a
     fallback mold) wraps every compound operand but no atom */
  let nib_precedence = (nib: Nib.t): Precedence.t =>
    switch (nib.shape) {
    | Concave(p) => Int.max(p, Precedence.max + 1)
    | Convex => Precedence.max + 1
    };
  let nibs = ((form, sort)) => Form.mold_of(form, sort).nibs;
  switch (op_lexeme(ann), xs) {
  | (Some(op), [_]) =>
    let (_, r) = nibs(pre_op_form(sort, op));
    (_ => nib_precedence(r));
  | (Some(op), [_, _]) =>
    let (l, r) = nibs(op_form(sort, op));
    (i => nib_precedence(i == 0 ? l : r));
  | _ => (_ => Precedence.concave_grout)
  };
};

let quoted_label_lexeme =
    (~settings: Settings.t, ann: IdTagged.IdTag.t, label: string): string =>
  switch (settings.use_literal_lexemes ? ann.lexeme : None) {
  | Some(l)
      when
        Token.is_quoted_label(l)
        && Token.strip_quotes(~quote=Token.label_delim, l) == label => l
  | _ => Token.label_quote(label)
  };

let atom_lexeme =
    (~settings: Settings.t, ann: IdTagged.IdTag.t, c: Atom.t): string => {
  let canonical = Atom.to_literal(c);
  switch (settings.use_literal_lexemes ? ann.lexeme : None) {
  | Some(l) =>
    let valid =
      switch (c) {
      | Int(i) =>
        Token.is_int(l)
        && Option.exists(Bigint.of_string_opt(l), ~f=v =>
             Bigint.to_string(v) == Bigint.to_string(i)
           )
      | Float(f) =>
        Token.is_float(l)
        && Option.exists(float_of_string_opt(l), ~f=v =>
             FloatUtil.same(v, f)
           )
      | _ => false
      };
    valid ? l : canonical;
  | None => canonical
  };
};

// Use Precedence.re to work out where your construct goes here.
let rec external_precedence = (exp: Exp.t): Precedence.t => {
  switch (Exp.term_of(exp)) {
  // Forms which we are about to strip, so we just look inside
  | Closure(_, x)
  | DynamicErrorHole(x, _) => external_precedence(x)

  // Binary operations are handled in Precedence.re
  | BinOp(op, _, _) => Precedence.of_bin_op(op)

  // Indivisible forms never need parentheses around them
  | Var(_)
  | Invalid(_)
  | Atom(Bool(_) | Int(_) | SInt(_) | Float(_) | String(_) | Nat(_))
  | DrvQuote(_)
  | EmptyHole
  | Deferral(_)
  | BuiltinFun(_)
  | Undefined
  | LabelLit(_)
  | Constructor(_)
  | LivelitName(_) => Precedence.max

  // Same goes for forms which are already surrounded
  | Parens(_)
  | Projector(_)
  | ListLit(_)
  | Test(_)
  | HintedTest(_)
  | ProofObject(_)
  | Module(_)
  | Match(_) => Precedence.max

  | Asc(_) => Precedence.asc
  | Ap(Forward, _, _)
  | DeferredAp(_)
  | TypAp(_) => Precedence.ap
  | UnOp(Bool(Not), _) => Precedence.not_
  | UnOp(Int(Minus) | Nat(Minus) | Float(Minus) | SInt(Minus), _) => Precedence.neg
  | Cons(_) => Precedence.cons
  | Ap(Reverse, _, _) => Precedence.eqs
  | ListConcat(_) => Precedence.concat
  | If(_) => Precedence.if_
  | TypFun(_)
  | Fun(_)
  | FixF(_)
  | Forall(_) => Precedence.fun_
  | Tuple([]) => Precedence.max // the atomic () token (#2296)
  | Tuple(_) => Precedence.comma
  | Seq(_) => Precedence.semi
  | TupleExtension(_, _) => Precedence.plus
  | Dot(_) => Precedence.dot

  // Top-level things
  | Filter(_)
  | TyAlias(_)
  | Use(_)
  | Let(_)
  | Theorem(_) => Precedence.let_

  // Matt: I think multiholes are min because we don't know the precedence of the `⟩?⟨`s
  | MultiHole(_) => Precedence.min
  | ModuleExp(_) => Precedence.let_
  };
};

let external_precedence_pat = (dp: Pat.t) =>
  switch (DHPat.term_of(dp)) {
  // Indivisible forms never need parentheses around them
  | EmptyHole
  | Wild
  | Invalid(_)
  | Var(_)
  | Atom(Bool(_) | Int(_) | SInt(_) | Float(_) | String(_) | Nat(_))
  | Constructor(_)
  | LabelLit(_) => Precedence.max

  // Same goes for forms which are already surrounded
  | ListLit(_)
  | Parens(_)
  | Projector(_) => Precedence.max

  // Other forms
  | Cons(_) => Precedence.cons
  | Ap(_) => Precedence.ap
  | Asc(_) => Precedence.asc
  | Tuple([]) => Precedence.max // the atomic () token (#2296)
  | Tuple(_) => Precedence.comma

  // Matt: I think multiholes are min because we don't know the precedence of the `⟩?⟨`s
  | MultiHole(_) => Precedence.min
  };

let external_precedence_typ = (tp: Typ.t) =>
  switch (Typ.term_of(tp)) {
  // Indivisible forms never need parentheses around them
  | Unknown(Hole(Invalid(_)))
  | Unknown(Internal)
  | Unknown(SynSwitch)
  | Unknown(Hole(EmptyHole))
  | Var(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Deferral
  | Label(_) => Precedence.max
  | ProdProjection(_) => Precedence.type_dot
  | ProdExtension(_) => Precedence.ap
  | TypParamAp(_) => Precedence.type_sum_ap
  | TypTuple(_) => Precedence.comma
  // Same goes for forms which are already surrounded
  | Parens(_)
  | Projector(_)
  | ProofOf(_)
  | Sig(_)
  | List(_) => Precedence.max

  // Other forms
  | Prod([]) => Precedence.max // the atomic () unit-type token (#2296)
  | Prod(_) => Precedence.comma
  | Arrow(_, _) => Precedence.type_arrow
  /* Empty sum prints as the atomic token Void. */
  | Sum([]) => Precedence.max
  /* Deliberately looser than any operator, so that a sum is in parentheses
     wherever it is an operand: `+ A -> B` is a sum of an arrow, and `A + B -> C`
     is no better to read. Between delimiters, as in `[A + B]`, it is bare. */
  | Sum(_) => Precedence.mod_seq
  | Rec(_, _)
  | Poly(_, _)
  | TypAbs(_, _) => Precedence.fun_

  // Matt: I think multiholes are min because we don't know the precedence of the `⟩?⟨`s
  | Unknown(Hole(MultiHole(_))) => Precedence.min
  };

/* Conditional parenthesization helpers.
   With Defensive: add parens based on precedence comparison (original behavior).
   With Structural: never add parens here; only explicit Parens nodes in the term are emitted. */
let paren_at =
    (
      ~parenthesization: Settings.parenthesization,
      internal_precedence: Precedence.t,
      exp: Exp.t,
    )
    : Exp.t =>
  switch (parenthesization) {
  | Structural => exp
  | Defensive =>
    external_precedence(exp) >= internal_precedence
      ? Exp.fresh(Parens(exp)) : exp
  };

let paren_assoc_at =
    (
      ~parenthesization: Settings.parenthesization,
      internal_precedence: Precedence.t,
      exp: Exp.t,
    )
    : Exp.t =>
  switch (parenthesization) {
  | Structural => exp
  | Defensive =>
    external_precedence(exp) > internal_precedence
      ? Exp.fresh(Parens(exp)) : exp
  };

let paren_pat_at =
    (
      ~parenthesization: Settings.parenthesization,
      internal_precedence: Precedence.t,
      pat: Pat.t,
    )
    : Pat.t =>
  switch (parenthesization) {
  | Structural => pat
  | Defensive =>
    external_precedence_pat(pat) >= internal_precedence
      ? Pat.fresh(Parens(pat)) : pat
  };

let paren_pat_assoc_at =
    (
      ~parenthesization: Settings.parenthesization,
      internal_precedence: Precedence.t,
      pat: Pat.t,
    )
    : Pat.t =>
  switch (parenthesization) {
  | Structural => pat
  | Defensive =>
    external_precedence_pat(pat) > internal_precedence
      ? Pat.fresh(Parens(pat)) : pat
  };

let paren_typ_at =
    (
      ~parenthesization: Settings.parenthesization,
      internal_precedence: Precedence.t,
      typ: Typ.t,
    )
    : Typ.t =>
  switch (parenthesization) {
  | Structural => typ
  | Defensive =>
    external_precedence_typ(typ) >= internal_precedence
      ? Typ.fresh(Parens(typ)) : typ
  };

let paren_typ_assoc_at =
    (
      ~parenthesization: Settings.parenthesization,
      internal_precedence: Precedence.t,
      typ: Typ.t,
    )
    : Typ.t =>
  switch (parenthesization) {
  | Structural => typ
  | Defensive =>
    external_precedence_typ(typ) > internal_precedence
      ? Typ.fresh(Parens(typ)) : typ
  };

/* An annotation with nothing after it that could be read as more of the type.
   It reads bare, but for a `+` right after the `:` and for a hole between two
   types, which would end it. */
let paren_last_typ = (~parenthesization, t: Typ.t): Typ.t =>
  paren_typ_at(
    ~parenthesization,
    Equality.has_leading_plus(t) ? Precedence.asc : Precedence.min,
    t,
  );

let paren_any_at =
    (
      ~parenthesization: Settings.parenthesization,
      internal_precedence: Precedence.t,
      any: Any.t,
    )
    : Any.t =>
  switch (any) {
  | Exp(e) => Exp(paren_at(~parenthesization, internal_precedence, e))
  | Pat(p) => Pat(paren_pat_at(~parenthesization, internal_precedence, p))
  | Typ(t) => Typ(paren_typ_at(~parenthesization, internal_precedence, t))
  /* Sorts this pass keeps no precedence table for (external_precedence
     covers only Exp, Pat and Typ), so their operands are left as is */
  | TPat(_)
  | Rul(_)
  | Drv(_)
  | Mod(_)
  | Sig(_)
  | MPat(_)
  | Label(_)
  | Any(_) => any
  };

/* Whether `exp` is a float whatever is around it. Statics reads a unary minus
   as a float's negation when its operand is a float, so `-exp` then reads back
   as it was. A variable or an application may be a float too, but that depends
   on types the printer does not have: they count as not. */
let rec is_float_by_form = (exp: Exp.t): bool =>
  switch (Exp.term_of(exp)) {
  | Atom(Float(_)) => true
  | Parens(e)
  | Projector(_, e) => is_float_by_form(e)
  | UnOp(op, _) =>
    switch (Operators.semantics_of_un_op(op)) {
    | Defined(_, out, _) => Atom.equal_cls(Atom.cls_of_kind(out), Float)
    | Undefined(_) => false
    }
  | BinOp(op, _, _) =>
    switch (Operators.semantics_of_bin_op(op)) {
    | Defined(_, _, out, _) => Atom.equal_cls(Atom.cls_of_kind(out), Float)
    | DefinedPoly(_)
    | Undefined(_) => false
    }
  | Atom(Bool(_) | Int(_) | SInt(_) | Nat(_) | String(_))
  | Var(_)
  | Ap(_)
  | DeferredAp(_)
  | TypAp(_)
  | Closure(_)
  | DynamicErrorHole(_)
  | Invalid(_)
  | DrvQuote(_)
  | EmptyHole
  | Deferral(_)
  | BuiltinFun(_)
  | Undefined
  | LabelLit(_)
  | Constructor(_)
  | LivelitName(_)
  | ListLit(_)
  | Test(_)
  | HintedTest(_)
  | ProofObject(_)
  | Module(_)
  | Match(_)
  | Asc(_)
  | Cons(_)
  | ListConcat(_)
  | If(_)
  | TypFun(_)
  | Fun(_)
  | FixF(_)
  | Forall(_)
  | Tuple(_)
  | Seq(_)
  | TupleExtension(_)
  | Dot(_)
  | Filter(_)
  | TyAlias(_)
  | Use(_)
  | Let(_)
  | Theorem(_)
  | MultiHole(_)
  | ModuleExp(_) => false
  };

let rec parenthesize =
        (
          ~parenthesization: Settings.parenthesization,
          ~show_filters: bool,
          ~show_ascriptions: bool,
          ~already_paren=false,
          exp: Exp.t,
        )
        : Exp.t => {
  let parenthesize =
    parenthesize(~parenthesization, ~show_filters, ~show_ascriptions);
  let parenthesize_pat =
    parenthesize_pat(~parenthesization, ~show_filters, ~show_ascriptions);
  let parenthesize_typ =
    parenthesize_typ(~parenthesization, ~show_filters, ~show_ascriptions);
  let parenthesize_label =
    parenthesize_label(~parenthesization, ~show_filters, ~show_ascriptions);
  let parenthesize_entry = f =>
    parenthesize_entry(
      ~parenthesization,
      ~show_filters,
      ~show_ascriptions,
      f,
    );
  let paren_at = paren_at(~parenthesization);
  let paren_assoc_at = paren_assoc_at(~parenthesization);
  let paren_pat_at = paren_pat_at(~parenthesization);
  let paren_typ_at = paren_typ_at(~parenthesization);
  /* For tuples: with Structural, don't auto-wrap in parens */
  let should_auto_wrap_tuple = parenthesization == Defensive;
  /* Menhir reads a tuple, also one of a single labeled entry (`a=1`), only
     inside parens, so one takes its own unless a parent (parens, an
     application's argument) already encloses it. */
  let enclosed = inner =>
    already_paren || !should_auto_wrap_tuple
      ? inner : Parens(inner) |> Exp.fresh;
  let (term, rewrap) = Exp.unwrap(exp);
  switch (term) {
  // Indivisible forms dont' change
  | Var(_)
  | Invalid(_)
  | Atom(_)
  | DrvQuote(_)
  | EmptyHole
  | LivelitName(_)
  //| Constructor(_) // Not indivisible because of the type annotation!
  | Deferral(_)
  | BuiltinFun(_)
  | Tuple([])
  | LabelLit(_)
  | Undefined => exp

  /* any_to_segment removes these before parenthesizing. */
  | Closure(_, x)
  | DynamicErrorHole(x, _) => parenthesize(~already_paren, x)
  | Filter(Filter({ pat, act }), x) =>
    Filter(
      Filter({
        pat: parenthesize(pat),
        act,
      }),
      parenthesize(x),
    )
    |> rewrap
  | Filter(Residue(_), x) => x |> parenthesize(~already_paren)
  // Other forms
  | Constructor(c, t) =>
    Constructor(
      c,
      Option.map(~f=Option.map(~f=paren_typ_at(Precedence.asc)), t),
    )
    |> rewrap
  | Fun(p, e, typ, n) =>
    Fun(
      parenthesize_pat(p) |> paren_pat_at(Precedence.min),
      parenthesize(e) |> paren_assoc_at(Precedence.fun_),
      typ, // this typ is currently never output
      n,
    )
    |> rewrap
  | Forall(p, e) =>
    Forall(
      parenthesize_pat(p) |> paren_pat_at(Precedence.min),
      parenthesize(e) |> paren_assoc_at(Precedence.fun_),
    )
    |> rewrap
  | TypFun(tp, e, n) =>
    TypFun(tp, parenthesize(e) |> paren_assoc_at(Precedence.fun_), n)
    |> rewrap
  | Tuple([Unlabeled(e)]) =>
    // Single-element tuples are printed as (_ = e)
    let inner =
      Tuple([
        Labeled(
          IdTagged.IdTag.mk_internal(IdTagged.ids(exp)),
          Label.temp(ExplicitNonlabel),
          parenthesize(e) |> paren_at(Precedence.comma),
        ),
      ])
      |> rewrap;

    enclosed(inner);
  | Tuple([Labeled(eq, l, e)]) =>
    /* A singleton tuple has no comma: its `=` is its only tile, so it draws
       the tuple's id, as MakeTerm gives it (list_element). Otherwise a mark
       on the tuple, as from a failed cast, has nowhere to be drawn. */
    let inner =
      Tuple([
        Labeled(
          {
            ...eq,
            ids: IdTagged.ids(exp),
          },
          parenthesize_label(l),
          parenthesize(e) |> paren_at(Precedence.comma),
        ),
      ])
      |> rewrap;

    enclosed(inner);
  | Tuple(es) =>
    let inner =
      Tuple(
        es
        |> List.map(
             ~f=
               parenthesize_entry(e =>
                 parenthesize(e) |> paren_at(Precedence.comma)
               ),
           ),
      )
      |> rewrap;

    enclosed(inner);
  | Dot(e, l) =>
    Dot(
      parenthesize(e) |> paren_assoc_at(Precedence.ap),
      parenthesize_label(l),
    )
    |> rewrap
  | TupleExtension(l, r) =>
    TupleExtension(
      parenthesize(l) |> paren_at(Precedence.dot),
      parenthesize(r) |> paren_assoc_at(Precedence.dot),
    )
    |> rewrap
  | ListLit((es, ty)) =>
    ListLit((
      es
      |> List.map(~f=parenthesize)
      |> List.map(~f=paren_at(Precedence.comma)),
      ty,
    ))
    |> rewrap
  | Let(p, e1, e2) =>
    Let(
      parenthesize_pat(p) |> paren_pat_at(Precedence.min),
      parenthesize(e1) |> paren_at(Precedence.min),
      parenthesize(e2) |> paren_assoc_at(Precedence.let_),
    )
    |> rewrap
  | Theorem(p, thm, e) =>
    Theorem(
      parenthesize_pat(p) |> paren_pat_at(Precedence.min),
      parenthesize(thm) |> paren_at(Precedence.min),
      parenthesize(e) |> paren_assoc_at(Precedence.let_),
    )
    |> rewrap
  | ProofObject(t) =>
    ProofObject(parenthesize(t) |> paren_at(Precedence.min)) |> rewrap
  | FixF(p, e, c) =>
    FixF(
      parenthesize_pat(p) |> paren_pat_at(Precedence.min),
      parenthesize(e) |> paren_assoc_at(Precedence.fun_),
      c // TODO: Parenthesize through closure
    )
    |> rewrap
  | TyAlias(tp, t, e) =>
    TyAlias(
      tp,
      parenthesize_typ(t) |> paren_typ_at(Precedence.min),
      parenthesize(e) |> paren_assoc_at(Precedence.let_),
    )
    |> rewrap
  | Use(t, e) =>
    Use(
      parenthesize_typ(t) |> paren_typ_at(Precedence.min),
      parenthesize(e) |> paren_assoc_at(Precedence.let_),
    )
    |> rewrap
  | Ap(Forward, e1, e2) =>
    Ap(
      Forward,
      parenthesize(e1) |> paren_assoc_at(Precedence.ap),
      parenthesize(~already_paren=true, e2) |> paren_at(Precedence.min),
    )
    |> rewrap
  | Ap(Reverse, e1, e2) =>
    Ap(
      Reverse,
      parenthesize(e1) |> paren_at(Precedence.eqs), // Associativity is backwards because e2 goes before e1
      parenthesize(e2) |> paren_assoc_at(Precedence.eqs),
    )
    |> rewrap
  | TypAp(e, tp) =>
    TypAp(
      parenthesize(e) |> paren_assoc_at(Precedence.ap),
      parenthesize_typ(tp) |> paren_typ_at(Precedence.min),
    )
    |> rewrap
  | DeferredAp(e, es) =>
    DeferredAp(
      parenthesize(e) |> paren_assoc_at(Precedence.ap),
      es
      |> List.map(
           ~f=
             parenthesize_entry(e =>
               parenthesize(e) |> paren_at(Precedence.comma)
             ),
         ),
    )
    |> rewrap
  | If(e1, e2, e3) =>
    If(
      parenthesize(e1) |> paren_at(Precedence.min),
      parenthesize(e2) |> paren_at(Precedence.min),
      parenthesize(e3) |> paren_assoc_at(Precedence.if_),
    )
    |> rewrap
  | Seq(e1, e2) =>
    Seq(
      parenthesize(e1) |> paren_at(Precedence.semi), // tempting to make this one assoc too
      parenthesize(e2) |> paren_assoc_at(Precedence.semi),
    )
    |> rewrap
  /* As a constructor's cast to its own type (StaticsBase.ascribe_constructor). */
  | Asc(e, t) when show_ascriptions && Ascriptions.says_nothing_new(e, t) =>
    parenthesize(e)
  | Asc(e, t) when show_ascriptions =>
    Asc(
      parenthesize(e) |> paren_assoc_at(Precedence.asc),
      parenthesize_typ(t) |> paren_typ_at(Precedence.asc),
    )
    |> rewrap
  | Asc(e, _) => parenthesize(~already_paren, e) // skip ascription if not showing
  | Test(e) => Test(parenthesize(e) |> paren_at(Precedence.min)) |> rewrap
  | HintedTest(e, hint) =>
    HintedTest(
      parenthesize(e) |> paren_at(Precedence.min),
      parenthesize(hint),
    )
    |> rewrap
  | Parens(e) => Parens(parenthesize(~already_paren=true, e)) |> rewrap
  | Projector(data, e) =>
    Projector(data, parenthesize(e) |> paren_at(Precedence.min)) |> rewrap
  | Cons(e1, e2, ty) =>
    Cons(
      parenthesize(e1) |> paren_at(Precedence.cons),
      parenthesize(e2) |> paren_assoc_at(Precedence.cons),
      ty,
    )
    |> rewrap
  | ListConcat(e1, e2, ty) =>
    ListConcat(
      parenthesize(e1) |> paren_at(Precedence.concat),
      parenthesize(e2) |> paren_assoc_at(Precedence.concat),
      ty,
    )
    |> rewrap
  | UnOp(Bool(Not), e) =>
    UnOp(Bool(Not), parenthesize(e) |> paren_at(Precedence.not_)) |> rewrap
  | UnOp(Float(Minus), e) =>
    let e = parenthesize(e);
    if (is_float_by_form(e)) {
      UnOp(Float(Minus), e |> paren_at(Precedence.neg)) |> rewrap;
    } else {
      /* MakeTerm reads a unary - as Int(Minus), and Statics may leave it so
         here. -0.0 -. e is -. e bit for bit; 0.0 -. 0.0 would give 0.0, not
         -0.0 */
      let zero = Exp.fresh(Atom(Float(-0.0)));
      BinOp(
        Float(Minus),
        parenthesize(zero) |> paren_assoc_at(Precedence.plus),
        e |> paren_at(Precedence.plus),
      )
      |> rewrap;
    };
  | UnOp((Int(Minus) | Nat(Minus) | SInt(Minus)) as op, e) =>
    UnOp(op, parenthesize(e) |> paren_assoc_at(Precedence.neg)) |> rewrap
  | BinOp(op, e1, e2) =>
    (
      switch (Precedence.of_bin_op(op) |> Precedence.associativity) {
      | Some(Left)
      | None =>
        BinOp(
          op,
          parenthesize(e1) |> paren_assoc_at(Precedence.of_bin_op(op)),
          parenthesize(e2) |> paren_at(Precedence.of_bin_op(op)),
        )
      | Some(Right) =>
        BinOp(
          op,
          parenthesize(e1) |> paren_at(Precedence.of_bin_op(op)),
          parenthesize(e2) |> paren_assoc_at(Precedence.of_bin_op(op)),
        )
      }
    )
    |> rewrap
  | Match(e, rs) =>
    Match(
      parenthesize(e) |> paren_at(Precedence.min),
      rs
      |> List.map(~f=((p, e)) =>
           (
             parenthesize_pat(p) |> paren_pat_at(Precedence.min),
             parenthesize(e) |> paren_assoc_at(Precedence.rule_sep),
           )
         ),
    )
    |> rewrap
  | MultiHole(xs) =>
    MultiHole(
      parenthesize_hole_items(
        ~parenthesization,
        ~show_ascriptions,
        ~show_filters,
        hole_operand_precedence(exp.annotation, Sort.Exp, xs),
        xs,
      ),
    )
    |> rewrap
  | Module(items) =>
    Module(
      List.map(
        items,
        ~f=
          parenthesize_mod_item(
            ~parenthesization,
            ~show_filters,
            ~show_ascriptions,
          ),
      ),
    )
    |> rewrap
  | ModuleExp(mp, def, body) =>
    ModuleExp(
      parenthesize_mpat(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        mp,
      ),
      parenthesize(def),
      parenthesize(body) |> paren_assoc_at(Precedence.let_),
    )
    |> rewrap
  };
}
and parenthesize_mod_item =
    (
      ~parenthesization: Settings.parenthesization,
      ~show_filters: bool,
      ~show_ascriptions: bool,
      item: Mod.t,
    )
    : Mod.t => {
  let parenthesize =
    parenthesize(~parenthesization, ~show_filters, ~show_ascriptions);
  /* Lexer.semi_token splits items at every semicolon whose nearest open
     delimiter is the module's brace. Words like `in` and `end` do not
     shield a sequence. Look after parenthesizing, so brackets already
     supplied by precedence or by the form itself stop the search. */
  let rec exposed = (e: Exp.t): bool =>
    switch (e.term) {
    | Seq(_) => true
    | MultiHole(xs) => List.exists(xs, ~f=exposed_operand)
    | If(cond, yes, no) => exposed(cond) || exposed(yes) || exposed(no)
    | Match(scrutinee, rules) =>
      exposed(scrutinee)
      || List.exists(rules, ~f=((p, rhs)) =>
           exposed_pat(p) || exposed(rhs)
         )
    | Filter(Filter({ pat, _ }), body) => exposed(pat) || exposed(body)
    | Let(p, l, r)
    | Theorem(p, l, r) => exposed_pat(p) || exposed(l) || exposed(r)
    | ModuleExp(mp, l, r) => exposed_mpat(mp) || exposed(l) || exposed(r)
    | HintedTest(l, r)
    | Ap(Reverse, l, r)
    | Cons(l, r, _)
    | ListConcat(l, r, _)
    | BinOp(_, l, r)
    | TupleExtension(l, r) => exposed(l) || exposed(r)
    | Asc(body, t) => exposed(body) || exposed_type(t)
    | Use(t, body)
    | TyAlias(_, t, body) => exposed_type(t) || exposed(body)
    | Fun(p, body, _, _)
    | FixF(p, body, _)
    | Forall(p, body) => exposed_pat(p) || exposed(body)
    | TypFun(_, body, _)
    | Filter(Residue(_), body)
    | DynamicErrorHole(body, _)
    | Closure(_, body)
    | ProofObject(body)
    | Test(body)
    | Dot(body, _)
    | Ap(Forward, body, _)
    | DeferredAp(body, _)
    | UnOp(_, body) => exposed(body)
    | TypAp(f, t) => exposed(f) || exposed_type(t)
    | Projector(_)
    | Invalid(_)
    | EmptyHole
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | Constructor(_)
    | Tuple(_)
    | LabelLit(_)
    | LivelitName(_)
    | Var(_)
    | Parens(_)
    | BuiltinFun(_)
    | Module(_) => false
    }
  /* An annotation can contain a sequence inside `proof_of ... end`. */
  and exposed_pat = (p: Pat.t) =>
    switch (p.term) {
    | MultiHole(xs) => List.exists(xs, ~f=exposed_operand)
    | Asc(p, t) => exposed_pat(p) || exposed_type(t)
    | Cons(l, r) => exposed_pat(l) || exposed_pat(r)
    | Ap(f, _) => exposed_pat(f)
    | _ => false
    }
  and exposed_mpat = (mp: MPat.t) =>
    switch (mp.term) {
    | Asc(mp, t) => exposed_mpat(mp) || exposed_type(t)
    | _ => false
    }
  and exposed_type = (t: Typ.t) =>
    switch (t.term) {
    | Unknown(Hole(MultiHole(xs))) => List.exists(xs, ~f=exposed_operand)
    | ProofOf(e) => exposed(e)
    | TypParamAp(f, _) => exposed_type(f)
    | Sum(entries) =>
      List.exists(
        entries,
        ~f=
          fun
          | ConstructorMap.Variant(_) => false
          | BadEntry(t) => exposed_type(t),
      )
    | Parens(_)
    | Projector(_)
    | List(_)
    | Sig(_) => false
    | _ => List.exists(TermBase.typ_parts(t), ~f=exposed_type)
    }
  and exposed_operand = (operand: Any.t) =>
    switch (operand) {
    | Exp(e) => exposed(e)
    | Pat(p) => exposed_pat(p)
    | Typ(t) => exposed_type(t)
    | _ => false
    };
  /* Parser.mod_exp also rejects definitions and ascriptions as bare items. */
  let needs_parens = (~at_start, e: Exp.t) =>
    switch (e.term) {
    | Let(_)
    | ModuleExp(_)
    | TyAlias(_)
    | Asc(_) when at_start => true
    | _ => exposed(e)
    };
  let payload = (~at_start=false, e: Exp.t): Exp.t => {
    let e = parenthesize(e);
    switch (parenthesization) {
    | Structural => e
    | Defensive => needs_parens(~at_start, e) ? Exp.fresh(Parens(e)) : e
    };
  };
  let term: Mod.term =
    switch (item.term) {
    | ModLet(p, e) =>
      ModLet(
        parenthesize_pat(
          ~parenthesization,
          ~show_filters,
          ~show_ascriptions,
          p,
        )
        |> paren_pat_at(~parenthesization, Precedence.min),
        payload(e),
      )
    | ModuleMod(mp, e) =>
      ModuleMod(
        parenthesize_mpat(
          ~parenthesization,
          ~show_filters,
          ~show_ascriptions,
          mp,
        ),
        payload(e),
      )
    | ModExp(e) => ModExp(payload(~at_start=true, e))
    | ModType(tp, t) =>
      ModType(
        tp,
        parenthesize_typ(
          ~parenthesization,
          ~show_filters,
          ~show_ascriptions,
          t,
        ),
      )
    | MultiHole(xs) =>
      MultiHole(
        List.map(
          ~f=
            parenthesize_any(
              ~parenthesization,
              ~show_ascriptions,
              ~show_filters,
            ),
          xs,
        ),
      )
    | Invalid(_)
    | EmptyHole => item.term
    };
  {
    ...item,
    term,
  };
}
and parenthesize_pat =
    (
      ~parenthesization: Settings.parenthesization,
      ~show_filters: bool,
      ~show_ascriptions: bool,
      ~already_paren=false,
      ~in_signature=false,
      pat: Pat.t,
    )
    : Pat.t => {
  let parenthesize_pat =
    parenthesize_pat(~parenthesization, ~show_filters, ~show_ascriptions);
  let parenthesize_typ =
    parenthesize_typ(~parenthesization, ~show_filters, ~show_ascriptions);
  let parenthesize_label =
    parenthesize_label(~parenthesization, ~show_filters, ~show_ascriptions);
  let parenthesize_entry = f =>
    parenthesize_entry(
      ~parenthesization,
      ~show_filters,
      ~show_ascriptions,
      f,
    );
  let paren_pat_at = paren_pat_at(~parenthesization);
  let paren_pat_assoc_at = paren_pat_assoc_at(~parenthesization);
  let paren_typ_assoc_at = paren_typ_assoc_at(~parenthesization);
  let should_auto_wrap_tuple = parenthesization == Defensive;
  /* As for expressions. */
  let enclosed = inner =>
    already_paren || !should_auto_wrap_tuple
      ? inner : Parens(inner) |> Pat.fresh;
  let (term, rewrap) = Pat.unwrap(pat);
  switch (term) {
  // Indivisible forms dont' change
  | Var(_)
  | Invalid(_)
  | Atom(_)
  | EmptyHole
  | Constructor(_)
  | Tuple([]) => pat

  // Other forms
  | Wild => pat
  | Parens(p) => Parens(parenthesize_pat(~already_paren=true, p)) |> rewrap
  | Projector(data, p) =>
    Projector(data, parenthesize_pat(p) |> paren_pat_at(Precedence.min))
    |> rewrap
  | Cons(p1, p2) =>
    Cons(
      parenthesize_pat(p1) |> paren_pat_at(Precedence.cons),
      parenthesize_pat(p2) |> paren_pat_assoc_at(Precedence.cons),
    )
    |> rewrap
  /* A singleton tuple's `=` draws the tuple's id, as in parenthesize */
  | Tuple([Unlabeled(p)]) =>
    let inner =
      Tuple([
        Labeled(
          IdTagged.IdTag.mk_internal(IdTagged.ids(pat)),
          Label.temp(ExplicitNonlabel),
          parenthesize_pat(p) |> paren_pat_at(Precedence.comma),
        ),
      ])
      |> rewrap;
    enclosed(inner);
  | Tuple([Labeled(eq, l, p)]) =>
    let inner =
      Tuple([
        Labeled(
          {
            ...eq,
            ids: IdTagged.ids(pat),
          },
          parenthesize_label(l),
          parenthesize_pat(p) |> paren_pat_at(Precedence.comma),
        ),
      ])
      |> rewrap;
    enclosed(inner);
  | Tuple(ps) =>
    let inner =
      Tuple(
        ps
        |> List.map(
             ~f=
               parenthesize_entry(p =>
                 parenthesize_pat(p) |> paren_pat_at(Precedence.comma)
               ),
           ),
      )
      |> rewrap;
    enclosed(inner);
  | LabelLit(_) => pat
  | ListLit(ps) =>
    ListLit(
      ps
      |> List.map(~f=parenthesize_pat)
      |> List.map(~f=paren_pat_at(Precedence.comma)),
    )
    |> rewrap
  | Ap(p1, p2) =>
    Ap(
      parenthesize_pat(p1) |> paren_pat_assoc_at(Precedence.ap),
      parenthesize_pat(~already_paren=true, p2)
      |> paren_pat_at(Precedence.min),
    )
    |> rewrap
  | MultiHole(xs) =>
    MultiHole(
      parenthesize_hole_items(
        ~parenthesization,
        ~show_ascriptions,
        ~show_filters,
        hole_operand_precedence(pat.annotation, Sort.Pat, xs),
        xs,
      ),
    )
    |> rewrap
  | Asc(p, t) when show_ascriptions =>
    /* A parameter's annotation must leave the function's arrow free, so what
       is looser than a type application takes parentheses. A signature's `let`
       has no arrow after it. */
    let t = parenthesize_typ(t);
    Asc(
      parenthesize_pat(p) |> paren_pat_assoc_at(Precedence.asc),
      in_signature
        ? paren_last_typ(~parenthesization, t)
        : paren_typ_assoc_at(Precedence.type_sum_ap, t),
    )
    |> rewrap;
  | Asc(p, _) => parenthesize_pat(~already_paren, p) // skip ascription if not showing
  };
}

and parenthesize_typ =
    (
      ~parenthesization: Settings.parenthesization,
      ~show_filters: bool,
      ~show_ascriptions: bool,
      ~already_paren=false,
      typ: Typ.t,
    )
    : Typ.t => {
  let parenthesize_typ =
    parenthesize_typ(~parenthesization, ~show_filters, ~show_ascriptions);
  let parenthesize_label =
    parenthesize_label(~parenthesization, ~show_filters, ~show_ascriptions);
  let parenthesize_entry = f =>
    parenthesize_entry(
      ~parenthesization,
      ~show_filters,
      ~show_ascriptions,
      f,
    );
  let paren_typ_at = paren_typ_at(~parenthesization);
  let paren_typ_assoc_at = paren_typ_assoc_at(~parenthesization);
  let paren_at = paren_at(~parenthesization);
  let should_auto_wrap_tuple = parenthesization == Defensive;
  /* As for expressions. */
  let enclosed = inner =>
    already_paren || !should_auto_wrap_tuple
      ? inner : Parens(inner) |> Typ.fresh;
  let (term, rewrap) = Typ.unwrap(typ);
  switch (term) {
  // Indivisible forms dont' change
  | Var(_)
  | Unknown(Hole(Invalid(_)))
  | Unknown(Internal)
  | Unknown(SynSwitch)
  | Unknown(Hole(EmptyHole))
  | Atom(_)
  | DrvQuoteTy(_)
  | Deferral => typ

  // Other forms
  /* The content is already enclosed, so it isn't wrapped again: a sum,
     which is wrapped wherever it is an operand, would gain a layer on each
     print. */
  | Parens(t) => Parens(parenthesize_typ(~already_paren=true, t)) |> rewrap
  | Projector(data, t) =>
    Projector(data, parenthesize_typ(t) |> paren_typ_at(Precedence.min))
    |> rewrap
  /* A tuple or labeled element keeps parens of its own, `[(Int, String)]`:
     both parsers read it bare too, but bare it looks like a list of two
     types. */
  | List(t) =>
    List(parenthesize_typ(t) |> paren_typ_at(Precedence.min)) |> rewrap
  | Prod([]) => typ
  | Prod([Unlabeled(t)]) =>
    // Single-element tuples are printed as (_ = t)
    let inner =
      Prod([
        Labeled(
          IdTagged.IdTag.mk_internal(IdTagged.ids(typ)),
          Label.temp(ExplicitNonlabel),
          parenthesize_typ(t) |> paren_typ_at(Precedence.comma),
        ),
      ])
      |> rewrap;

    enclosed(inner);
  | Prod([Labeled(eq, l, t)]) =>
    /* A singleton tuple's `=` draws the tuple's id, as in parenthesize */
    let inner =
      Prod([
        Labeled(
          {
            ...eq,
            ids: IdTagged.ids(typ),
          },
          parenthesize_label(l),
          parenthesize_typ(t) |> paren_typ_at(Precedence.comma),
        ),
      ])
      |> rewrap;
    enclosed(inner);
  | Prod(ts) =>
    let inner =
      Prod(
        ts
        |> List.map(
             ~f=
               parenthesize_entry(t =>
                 parenthesize_typ(t) |> paren_typ_at(Precedence.comma)
               ),
           ),
      )
      |> rewrap;
    enclosed(inner);
  | Label(_) => typ
  | ProdProjection(t, l) =>
    ProdProjection(
      parenthesize_typ(t) |> paren_typ_assoc_at(Precedence.type_sum_ap),
      parenthesize_label(l),
    )
    |> rewrap
  | ProdExtension(t1, t2) =>
    /* Both parsers group extensions to the right. */
    ProdExtension(
      parenthesize_typ(t1) |> paren_typ_at(Precedence.ap),
      parenthesize_typ(t2) |> paren_typ_assoc_at(Precedence.ap),
    )
    |> rewrap
  | Rec(tp, t) =>
    Rec(tp, parenthesize_typ(t) |> paren_typ_assoc_at(Precedence.fun_))
    |> rewrap
  | Poly(tp, t) =>
    Poly(tp, parenthesize_typ(t) |> paren_typ_assoc_at(Precedence.fun_))
    |> rewrap
  | ProofOf(e) =>
    ProofOf(
      parenthesize(~parenthesization, ~show_ascriptions, ~show_filters, e)
      |> paren_at(Precedence.min),
    )
    |> rewrap
  | Arrow(t1, t2) =>
    Arrow(
      parenthesize_typ(t1) |> paren_typ_at(Precedence.type_arrow),
      parenthesize_typ(t2) |> paren_typ_assoc_at(Precedence.type_arrow),
    )
    |> rewrap
  | TypAbs(tp, t) =>
    TypAbs(tp, parenthesize_typ(t) |> paren_typ_assoc_at(Precedence.fun_))
    |> rewrap
  | TypParamAp(t1, t2) =>
    /* `T(_)` provides the argument's parens, except that a single tuple
       argument keeps its own: `T((a, b))`, as `T(a, b)` is a two-argument
       application. */
    let tuple_arg = Option.is_some(Typ.tuple_elements(t2));
    let t2 =
      parenthesize_typ(~already_paren=true, t2)
      |> paren_typ_at(Precedence.min);
    TypParamAp(
      parenthesize_typ(t1) |> paren_typ_assoc_at(Precedence.type_sum_ap),
      tuple_arg ? Parens(t2) |> Typ.fresh : t2,
    )
    |> rewrap;
  | TypTuple(ts) =>
    /* A tuple of one label is written bare, `T(a=Int, b)`: it reads as that
       tuple without parentheses of its own (MakeTerm.typ_args). */
    TypTuple(
      List.map(
        ~f=
          t =>
            switch (Typ.entry_of_arg(t)) {
            | Labeled(_) => parenthesize_typ(~already_paren=true, t)
            | Unlabeled(_) =>
              parenthesize_typ(t) |> paren_typ_at(Precedence.comma)
            },
        ts,
      ),
    )
    |> rewrap
  | Sum(ts) =>
    Sum(
      List.map(
        ts,
        ~f=
          fun
          /* A payload is printed as its constructor's argument, in the
             application's parentheses */
          | ConstructorMap.Variant(c, ann, payload) =>
            ConstructorMap.Variant(
              c,
              ann,
              Option.map(payload, ~f=t =>
                parenthesize_typ(~already_paren=true, t)
                |> paren_typ_at(Precedence.min)
              ),
            )
          /* An entry that is no constructor is an operand of the `+` */
          | BadEntry(t) =>
            BadEntry(
              parenthesize_typ(t) |> paren_typ_at(Precedence.type_plus),
            ),
      ),
    )
    |> rewrap
  /* The `?` in place of an ill-kinded type (Typ.ill_kinded) prints as the
     `?` it is, and not as the type it holds. A stranded prefix op is a
     multihole of the same shape, which has the op for a lexeme. */
  | Unknown(Hole(MultiHole([Typ(_)])))
      when Option.is_none(op_lexeme(typ.annotation)) =>
    Unknown(Internal) |> rewrap
  | Unknown(Hole(MultiHole(xs))) =>
    Unknown(
      Hole(
        MultiHole(
          parenthesize_hole_items(
            ~parenthesization,
            ~show_ascriptions,
            ~show_filters,
            hole_operand_precedence(typ.annotation, Sort.Typ, xs),
            xs,
          ),
        ),
      ),
    )
    |> rewrap
  | Sig(items) =>
    Sig(
      List.map(items, ~f=(item: Sig.t) =>
        switch (item.term) {
        /* No delimiter ends the pattern, and grout between signature items
           separates them, so a pattern at grout level or looser takes
           parens (`{ let x y }` would read as two items). */
        | SigLet(p) =>
          let p =
            parenthesize_pat(
              ~parenthesization,
              ~show_filters,
              ~show_ascriptions,
              ~in_signature=true,
              p,
            )
            |> paren_pat_at(~parenthesization, Precedence.concave_grout);
          {
            ...item,
            term: (SigLet(p): Sig.term),
          };
        | SigType(tp, t) => {
            ...item,
            term: (SigType(tp, parenthesize_typ(t)): Sig.term),
          }
        | SigModule(mp) =>
          let mp =
            parenthesize_mpat(
              ~parenthesization,
              ~show_filters,
              ~show_ascriptions,
              mp,
            );
          {
            ...item,
            term: (SigModule(mp): Sig.term),
          };
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => item
        }
      ),
    )
    |> rewrap
  };
}

and parenthesize_mpat =
    (
      ~parenthesization: Settings.parenthesization,
      ~show_filters: bool,
      ~show_ascriptions: bool,
      mp: MPat.t,
    )
    : MPat.t => {
  let (term, rewrap: MPat.term => MPat.t) = IdTagged.unwrap(mp);
  switch (term) {
  | Var(_)
  | Invalid(_)
  | EmptyHole => mp
  | MultiHole(xs) =>
    MultiHole(
      List.map(
        ~f=
          parenthesize_any(
            ~parenthesization,
            ~show_ascriptions,
            ~show_filters,
          ),
        xs,
      ),
    )
    |> rewrap
  | Asc(inner, t) =>
    let t =
      parenthesize_typ(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        t,
      );
    let inner =
      parenthesize_mpat(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        inner,
      );
    Asc(
      switch (inner.term) {
      /* Bare, a type looser than `:` would take in the next one. */
      | Asc(m, first) => {
          ...inner,
          term:
            Asc(m, paren_typ_at(~parenthesization, Precedence.asc, first)),
        }
      | Var(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => inner
      },
      paren_last_typ(~parenthesization, t),
    )
    |> rewrap;
  };
}
and parenthesize_tpat =
    (
      ~parenthesization: Settings.parenthesization,
      ~show_filters: bool,
      ~show_ascriptions: bool,
      tpat: TPat.t,
    )
    : TPat.t => {
  let (term, rewrap: TPat.term => TPat.t) = IdTagged.unwrap(tpat);
  switch (term) {
  // Indivisible forms dont' change
  | Var(_)
  | Param(_)
  | Tuple(_)
  | Parens(_)
  | Invalid(_)
  | EmptyHole => tpat

  // Other forms
  | MultiHole(xs) =>
    MultiHole(
      parenthesize_hole_items(
        ~parenthesization,
        ~show_ascriptions,
        ~show_filters,
        _ => Precedence.concave_grout,
        xs,
      ),
    )
    |> rewrap
  };
}

and parenthesize_rul =
    (
      ~parenthesization: Settings.parenthesization,
      ~show_ascriptions: bool,
      ~show_filters: bool,
      rul: Rul.t,
    )
    : Rul.t => {
  let (term, rewrap: Rul.term => Rul.t) = IdTagged.unwrap(rul);
  switch (term) {
  // Indivisible forms dont' change
  | Invalid(_) => rul

  // Other forms
  | Rules(e, ps) =>
    Rules(
      parenthesize(~parenthesization, ~show_ascriptions, ~show_filters, e),
      List.map(
        ~f=
          ((p, e)) =>
            (
              parenthesize_pat(
                ~parenthesization,
                ~show_ascriptions,
                ~show_filters,
                p,
              ),
              parenthesize(
                ~parenthesization,
                ~show_ascriptions,
                ~show_filters,
                e,
              ),
            ),
        ps,
      ),
    )
    |> rewrap
  | MultiHole(xs) =>
    MultiHole(
      parenthesize_hole_items(
        ~parenthesization,
        ~show_ascriptions,
        ~show_filters,
        _ => Precedence.concave_grout,
        xs,
      ),
    )
    |> rewrap
  };
}

/* A MultiHole's items are the operands of the operator it prints
   between them (concave grout, the `⧖` marker, or the operator lexeme it
   carries; see hole_operand_precedence), so each is parenthesized like
   the operand of a binary operator at that precedence. Otherwise e.g.
   the parens of `(if a then b else c) ⧖ d` are dropped and the text
   reparses with the hole inside the else branch (#2953). */
and parenthesize_hole_items =
    (
      ~parenthesization: Settings.parenthesization,
      ~show_filters: bool,
      ~show_ascriptions: bool,
      operand_precedence: int => Precedence.t,
      xs: list(Any.t),
    )
    : list(Any.t) =>
  List.mapi(xs, ~f=(i, x) =>
    parenthesize_any(~parenthesization, ~show_ascriptions, ~show_filters, x)
    |> paren_any_at(~parenthesization, operand_precedence(i))
  )
and parenthesize_any =
    (
      ~parenthesization: Settings.parenthesization,
      ~already_paren=false,
      ~show_filters: bool,
      ~show_ascriptions: bool,
      any: Any.t,
    )
    : Any.t =>
  switch (any) {
  | Exp(e) =>
    Exp(
      parenthesize(
        ~parenthesization,
        ~already_paren,
        ~show_ascriptions,
        ~show_filters,
        e,
      ),
    )
  | Pat(p) =>
    Pat(
      parenthesize_pat(
        ~parenthesization,
        ~already_paren,
        ~show_ascriptions,
        ~show_filters,
        p,
      ),
    )
  | Typ(t) =>
    Typ(
      parenthesize_typ(
        ~parenthesization,
        ~already_paren,
        ~show_ascriptions,
        ~show_filters,
        t,
      ),
    )
  | TPat(tp) =>
    TPat(
      parenthesize_tpat(
        ~parenthesization,
        ~show_ascriptions,
        ~show_filters,
        tp,
      ),
    )
  | Rul(r) =>
    Rul(
      parenthesize_rul(
        ~parenthesization,
        ~show_ascriptions,
        ~show_filters,
        r,
      ),
    )
  | Mod(item) =>
    Mod(
      parenthesize_mod_item(
        ~parenthesization,
        ~show_ascriptions,
        ~show_filters,
        item,
      ),
    )
  | MPat(mp) =>
    MPat(
      parenthesize_mpat(
        ~parenthesization,
        ~show_ascriptions,
        ~show_filters,
        mp,
      ),
    )
  /* Parenthesization for Drv, Sig, and Any is not yet defined.
     Pretty-printing produces the term as-is; this is sound (never adds
     invalid parens) but may omit disambiguating parens in nested contexts. */
  | Drv(_) => any
  | Sig(_) => any
  | Label(l) =>
    Label(
      parenthesize_label(
        ~parenthesization,
        ~show_ascriptions,
        ~show_filters,
        l,
      ),
    )
  | Any(_) => any
  }
/* A label's own parts are only a malformed one's kids */
and parenthesize_label =
    (
      ~parenthesization: Settings.parenthesization,
      ~show_filters: bool,
      ~show_ascriptions: bool,
      l: Label.t,
    )
    : Label.t =>
  switch (l.term) {
  | Invalid(_)
  | EmptyHole
  | Label(_)
  | ExplicitNonlabel => l
  | MultiHole(kids) => {
      ...l,
      term:
        MultiHole(
          List.map(
            kids,
            ~f=
              parenthesize_any(
                ~parenthesization,
                ~show_ascriptions,
                ~show_filters,
              ),
          ),
        ),
    }
  }
/* An entry with its label parenthesized and its value by [f] */
and parenthesize_entry
    :
        'v.
        (
          ~parenthesization: Settings.parenthesization,
          ~show_filters: bool,
          ~show_ascriptions: bool,
          'v => 'v,
          TupleEntry.t('v)
        ) =>
        TupleEntry.t('v)
       =
    (~parenthesization, ~show_filters, ~show_ascriptions, f, entry) =>
  switch (entry) {
  | Labeled(eq, l, v) =>
    Labeled(
      eq,
      parenthesize_label(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        l,
      ),
      f(v),
    )
  | Unlabeled(v) => Unlabeled(f(v))
  };

/* [left_sort] is the sort of the form that [s1] opens. */
let should_add_space = (~left_sort: Sort.t=Sort.Exp, s1, s2) =>
  switch () {
  | _ when String.is_suffix(s1, ~suffix="(") => false
  | _ when String.is_suffix(s1, ~suffix="[") => false
  | _ when String.is_prefix(s2, ~prefix=")") => false
  | _ when String.is_prefix(s2, ~prefix="]") => false
  | _ when String.is_prefix(s2, ~prefix=",") => false
  | _ when String.is_prefix(s2, ~prefix=";") => false
  | _ when String.is_prefix(s2, ~prefix=":") => false
  | _ when String.is_suffix(s1, ~suffix="::") => true
  | _ when String.is_suffix(s1, ~suffix=":") =>
    String.is_prefix(s2, ~prefix="$") || String.is_prefix(s2, ~prefix="!")
  | _ when String.is_suffix(s1, ~suffix=" ") => false
  | _ when String.is_prefix(s2, ~prefix=" ") => false
  | _ when String.is_suffix(s1, ~suffix="\n") => false
  | _ when String.is_prefix(s2, ~prefix="\n") => false
  | _
      when
        String.is_suffix(s1, ~suffix="PROJECTOR")
        && String.is_prefix(s2, ~prefix="(") =>
    false
  | _
      when
        String.is_suffix(s1, ~suffix=")")
        && String.is_prefix(s2, ~prefix="(") =>
    false
  | _
      when
        Token.is_potential_operand(s1)
        && !Token.is_keyword_for_sort(left_sort, s1)
        && String.is_prefix(s2, ~prefix="(") =>
    false
  | _ when String.is_suffix(s1, ~suffix="…") =>
    /* Hack case for probe projector abbreviations */
    false
  | _
      when
        String.equal(s1, ".")
        && (
          Token.is_quoted_label(s2) || Token.is_var(s2) || Token.is_ctr(s2)
        ) =>
    false
  | _
      when
        String.equal(s2, ".")
        && (
          Token.is_quoted_label(s1)
          || Token.is_var(s1)
          || Token.is_ctr(s1)
          || String.is_suffix(s1, ~suffix=")")
        ) =>
    false
  | _ => true
  };

let text_to_pretty = (id, sort, str): pretty => {
  let (form, sort) = Form.classify_label(sort, [str]);
  p_just([
    Tile({
      id,
      form,
      sort,
      shards: [0],
      children: [],
    }),
  ]);
};

/* A module item, signature item or module binder hole:
   the editor molds it at Mod, Sig or MPat and, with no form there, as an
   expression (remold_mod's Exp fallback; remold_mpat keeps the Exp mold it
   was inserted with), so `{ ? }` and `module ? = 1` keep an Exp `?` rather
   than an Any one. */
let module_token_to_pretty = (sort: Sort.t, id, str): pretty => {
  let (form, sort) =
    switch (Form.classify_label(sort, [str])) {
    | (_, Sort.Any) => Form.classify_label(Sort.Exp, [str])
    | fs => fs
    };
  p_just([
    Tile({
      id,
      form,
      sort,
      shards: [0],
      children: [],
    }),
  ]);
};

/* A function's pattern, ascribed with the type of its argument if it has one:
   there is no other way to write that type. */
let argument_pat = (~settings: Settings.t, p: Pat.t, t: option(Typ.t)): Pat.t =>
  switch (t) {
  | None => p
  | Some(t) =>
    Pat.fresh(Asc(p, Exp.replace_all_ids_typ(t)))
    |> parenthesize_pat(
         ~parenthesization=settings.parenthesization,
         ~show_ascriptions=settings.show_ascriptions,
         ~show_filters=settings.show_filters,
       )
  };

/* A variable, or a cut label, keeps its sort even if its name is no token of the language:
   Abbreviate writes cut values as such variables (`0.33…`), and at Sort.Any,
   where classify_label puts them, they would look like errors. */
let var_to_pretty = (id, sort, name): pretty =>
  p_just([
    Tile({
      id,
      form: Form.Tok(name),
      sort,
      shards: [0],
      children: [],
    }),
  ]);

/* Invalid tokens reprint with the (form, sort) the editor leaves on
   them: sort-matched if defined, else the token's first base candidate
   (a wrong-sort literal keeps it), else the undefined-token fallback. */
let invalid_to_pretty = (id, sort, str): pretty => {
  let (form, sort) =
    switch (Form.remold_candidates([str], sort)) {
    | [fs, ..._] => fs
    | [] =>
      switch (Form.base_candidates([str])) {
      | [(form, m), ..._] => (form, m.out)
      | [] => Form.classify_label(sort, [str])
      }
    };
  p_just([
    Tile({
      id,
      form,
      sort,
      shards: [0],
      children: [],
    }),
  ]);
};

/* Settings-aware form builder: the family member at the given out
   sort (the printer always targets a specific registered row).
   PreserveExact: no heuristic spacing (children already have stored secondary)
   AutoFormat: add spaces based on heuristics */
let mk_form =
    (
      ~secondary: Settings.secondary_handling,
      ~sort: Sort.t,
      fam: Form.family,
      id,
      children,
    )
    : Piece.t => {
  let form: Form.def =
    switch (
      List.find(~f=(d: Form.def) => d.mold.out == sort, Form.defs_of(fam))
    ) {
    | Some(d) => d
    | None =>
      failwith(
        "ExpToSegment.mk_form: no "
        ++ Form.show_family(fam)
        ++ " row at "
        ++ Sort.to_string(sort),
      )
    };
  assert(List.length(children) == List.length(form.mold.in_));
  // Add whitespaces only in AutoFormat mode
  let children =
    switch (secondary) {
    | PreserveExact =>
      /* In PreserveExact mode, children already have stored secondary wrapped */
      children
    | AutoFormat =>
      Aba.map_abas(
        ((l, child, r)) => {
          let lspace =
            should_add_space(
              ~left_sort=sort,
              l,
              child |> Segment.first_string,
            );
          let rspace = should_add_space(child |> Segment.last_string, r);
          (lspace ? [Secondary(mk_space(Id.mk()))] : [])
          @ (rspace ? child @ [Secondary(mk_space(Id.mk()))] : child);
        },
        Aba.mk(form.label, children),
      )
      |> Aba.get_bs
    };
  Tile({
    id,
    form: Form.Compound(fam),
    sort,
    shards: List.range(0, List.length(children) + 1),
    children,
  });
};

/* Save standard list concatenation before we shadow @ */
let list_append = (@);

/* Settings-aware segment concatenation.
   PreserveExact: no heuristic spacing (rely on stored secondary)
   AutoFormat: add spaces based on heuristics */
let concat_segment =
    (
      ~secondary: Settings.secondary_handling,
      seg1: Segment.t,
      seg2: Segment.t,
    )
    : Segment.t =>
  switch (secondary) {
  | PreserveExact => list_append(seg1, seg2)
  | AutoFormat =>
    switch (seg1, seg2) {
    | ([], _) => seg2
    | (_, []) => seg1
    | _ =>
      if (should_add_space(
            Segment.last_string(seg1),
            Segment.first_string(seg2),
          )) {
        list_append(
          seg1,
          list_append([Secondary(mk_space(Id.mk()))], seg2),
        );
      } else {
        list_append(seg1, seg2);
      }
    }
  };

/* Default @ uses AutoFormat for backward compatibility */
let (@) = (seg1: Segment.t, seg2: Segment.t): Segment.t =>
  concat_segment(~secondary=AutoFormat, seg1, seg2);

let fold_if = (condition, pieces) =>
  if (condition) {
    let syntax =
      mk_form(
        ~secondary=AutoFormat,
        ~sort=Sort.Exp,
        Parens,
        Id.mk(),
        [pieces],
      );
    switch (MakeTerm.for_projection([syntax])) {
    | None => failwith("ExpToSegment.fold_if")
    | Some(any) => [ProjectorInit.init_or_noop(Fold, syntax, any)]
    };
  } else {
    pieces;
  };

/* Statics calls a recursive function `f+`, and applying it to a type makes that
   `f+@<Int>`: the name without the `+`. */
let without_fixpoint_mark = (name: string): string => {
  let (name, type_arguments) =
    switch (String.substr_index(name, ~pattern="@<")) {
    | Some(i) => (String.prefix(name, i), String.drop_prefix(name, i))
    | None => (name, "")
    };
  String.chop_suffix_if_exists(name, ~suffix="+") ++ type_arguments;
};

let hide_matching_fixpoint = (e: Exp.t): Exp.t =>
  switch (e.term) {
  | Let(p, { term: FixF(bound, def, _), _ }, body)
      when
        Pat.fast_equal(
          StaticsBase.without_inserted_casts(p),
          StaticsBase.without_inserted_casts(bound),
        ) => {
      ...e,
      term: Let(p, def, body),
    }
  /* Other expressions, including explicit fixpoints with a different binder. */
  | _ => e
  };

let fold_fun_if = (condition, f_name: string, pieces, exp) =>
  switch (condition) {
  | `Fold =>
    let syntax =
      mk_form(
        ~secondary=AutoFormat,
        ~sort=Sort.Exp,
        Parens,
        Id.mk(),
        [pieces],
      );
    let str =
      FoldProj.sexp_of_t({
        text: f_name,
        expanded: false,
        always_render: true,
      })
      |> Sexplib.Sexp.to_string;
    [ProjectorInit.init_or_noop_from_str(Fold, syntax, Exp(exp), str)];
  | `Text =>
    let name =
      if (String.length(f_name) >= 2) {
        let len = String.length(f_name);
        let end_idx =
          if (len >= 3 && Char.equal(f_name.[len - 2], '+')) {
            len - 3;
          } else {
            len - 2;
          };
        String.sub(f_name, ~pos=1, ~len=max(0, end_idx));
      } else {
        "";
      };
    text_to_pretty(Id.mk(), Sort.Exp, name);
  | `NoFold => pieces
  };

let project_table_if = (should_project, pieces) =>
  if (should_project) {
    switch (MakeTerm.for_projection([pieces])) {
    | None => [pieces]
    | Some(any) => [ProjectorInit.init_or_noop(Table, pieces, any)]
    };
  } else {
    [pieces];
  };

let rec drv_exp_to_pretty =
        (~settings: Settings.t, syntax: Drv.Exp.t, ~sort: DrvSort.t): pretty => {
  let mk_form = (~sort=Sort.Drv(Exp), fam, id, children) =>
    mk_form(~secondary=settings.secondary, ~sort, fam, id, children);
  let go = (~inline=settings.inline, ~sort) =>
    drv_exp_to_pretty(
      ~settings={
        ...settings,
        inline,
      },
      ~sort,
    );
  let try_newline = () =>
    settings.inline ? [] : [Secondary(mk_newline(Id.mk()))];
  let id = syntax |> Drv.Exp.rep_id;
  let content =
    switch (syntax |> Drv.Exp.term_of) {
    | Hole(h) => drv_type_hole_to_pretty(~settings, h)
    | Quote(e) => text_to_pretty(id, Sort.Drv(sort), e)
    | Parens(e) =>
      let+ e = go(e, ~sort);
      [mk_form(Parens, id, [e])];
    /* [Tuple] is an intermediate form produced during parsing; it should be
       collapsed into a parenthesised [Pair] before reaching the pretty printer,
       so hitting it here indicates a bug somewhere upstream. */
    | Tuple(_) => text_to_pretty(id, Sort.Drv(sort), "[Tuple]")
    | Cons(e1, e2) =>
      let+ e1 = go(e1, ~sort=Prop)
      and+ e2 = go(e2, ~sort=Ctx);
      e1 @ [mk_form(Cons, id, [])] @ e2;
    | Concat(e1, e2) =>
      let+ e1 = go(e1, ~sort=Ctx)
      and+ e2 = go(e2, ~sort=Ctx);
      e1 @ [mk_form(ListConcat, id, [])] @ e2;
    | And(l, r) =>
      let+ l = go(l, ~sort=Prop)
      and+ r = go(r, ~sort=Prop);
      l @ [mk_form(And, id, [])] @ r;
    | Or(l, r) =>
      let+ l = go(l, ~sort=Prop)
      and+ r = go(r, ~sort=Prop);
      l @ [mk_form(LogicalOrLegacy, id, [])] @ r;
    | Impl(l, { term: Falsity, _ }) =>
      let+ l = go(l, ~sort=Prop);
      [mk_form(Not, id, [])] @ l;
    | Impl(l, r) =>
      let+ l = go(l, ~sort=Prop)
      and+ r = go(r, ~sort=Prop);
      l @ [mk_form(Impl, id, [])] @ r;
    | Truth => text_to_pretty(id, Sort.Drv(Prop), "Truth")
    | Falsity => text_to_pretty(id, Sort.Drv(Prop), "Falsity")
    | Ctx([]) => text_to_pretty(id, Sort.Drv(Ctx), Token.empty_list)
    | Ctx([x, ...xs]) =>
      let* x = go(x, ~sort=Prop)
      and* xs = xs |> List.map(~f=go(~sort=Prop)) |> all;
      let ids =
        syntax
        |> IdTagged.ids
        |> List.tl_exn
        |> PadIds.pad_ids(~base=id, List.length(xs));
      let map2_safe = (f, l1, l2) =>
        List.length(l1) == List.length(l2)
          ? List.map2_exn(l1, l2, ~f) : raise(Invalid_argument("map2_safe"));
      [
        mk_form(
          ListLit,
          id,
          [
            x
            @ List.concat(
                map2_safe(
                  (id, x) => [mk_form(Comma, id, [])] @ x,
                  ids,
                  xs,
                ),
              ),
          ],
        ),
      ];
    | Val(v) =>
      let+ v = go(v, ~sort=Exp);
      [mk_form(Val, id, [v])];
    | Eval(l, r) =>
      let+ l = go(l, ~sort=Exp)
      and+ r = go(r, ~sort=Exp);
      l @ [mk_form(Eval, id, [])] @ r;
    | Entail({ term: Ctx([]), _ }, r) =>
      let+ r = go(r, ~sort=Prop);
      [mk_form(UnaryEntail, id, [])] @ r;
    | Entail(l, r) =>
      let+ l = go(l, ~sort=Ctx)
      and+ r = go(r, ~sort=Prop);
      l @ [mk_form(Entail, id, [])] @ r;
    | Consistent(l, r) =>
      let+ l = drv_typ_to_pretty(~settings, l)
      and+ r = drv_typ_to_pretty(~settings, r);
      [mk_form(Consistent, id, [l])] @ r;
    | MatchedArrow(l, r) =>
      let+ l = drv_typ_to_pretty(~settings, l)
      and+ r = drv_typ_to_pretty(~settings, r);
      [mk_form(MatchedArrow, id, [l])] @ r;
    | MatchedProd(l, r) =>
      let+ l = drv_typ_to_pretty(~settings, l)
      and+ r = drv_typ_to_pretty(~settings, r);
      [mk_form(MatchedProd, id, [l])] @ r;
    | MatchedSum(l, r) =>
      let+ l = drv_typ_to_pretty(~settings, l)
      and+ r = drv_typ_to_pretty(~settings, r);
      [mk_form(MatchedSum, id, [l])] @ r;
    | Type(t) =>
      let+ t = drv_typ_to_pretty(~settings, t);
      [mk_form(Valid, id, [t])];
    | HasType(e, t) =>
      let+ e = go(e, ~sort=Exp)
      and+ t = drv_typ_to_pretty(~settings, t);
      e @ [mk_form(TypeAsc, id, [])] @ t;
    | Syn(e, t) =>
      let+ e = go(e, ~sort=Exp)
      and+ t = drv_typ_to_pretty(~settings, t);
      e @ [mk_form(Syn, id, [])] @ t;
    | Ana(e, t) =>
      let+ e = go(e, ~sort=Exp)
      and+ t = drv_typ_to_pretty(~settings, t);
      e @ [mk_form(Lte, id, [])] @ t;
    | Var(x) => text_to_pretty(id, Sort.Drv(sort), x)
    | NumLit(n) => text_to_pretty(id, Sort.Drv(Exp), Bigint.to_string(n))
    | Neg(e) =>
      let+ e = go(e, ~sort=Exp);
      [mk_form(UnaryMinus, id, [])] @ e;
    | BinOp(op, l, r) =>
      let+ l = go(l, ~sort=Exp)
      and+ r = go(r, ~sort=Exp);
      let cls: Form.family =
        switch (op) {
        | Plus => Plus
        | Minus => Minus
        | Times => Times
        | Eq => Equals
        | Gt => Gt
        | Lt => Lt
        };
      l @ [mk_form(cls, id, [])] @ r;
    | True => text_to_pretty(id, Sort.Drv(Exp), "True")
    | False => text_to_pretty(id, Sort.Drv(Exp), "False")
    | If(c, t, f) =>
      let+ c = go(c, ~sort=Exp)
      and+ t = go(t, ~sort=Exp)
      and+ f = go(f, ~sort=Exp);
      [mk_form(If, id, [c, t])] @ f;
    | Let(p, e1, e2) =>
      let+ p = drv_pat_to_pretty(~settings, p)
      and+ e1 = go(e1, ~sort=Exp)
      and+ e2 = go(e2, ~sort=Exp);
      [mk_form(Let, id, [p, e1])] @ e2;
    | Fix(p, e) =>
      let+ p = drv_pat_to_pretty(~settings, p)
      and+ e = go(e, ~sort=Exp);
      [mk_form(Fix, id, [p])] @ e;
    | Fun(p, e) =>
      let+ p = drv_pat_to_pretty(~settings, p)
      and+ e = go(e, ~sort=Exp);
      [mk_form(Fun, id, [p])] @ e;
    | Ap(l, r) =>
      let+ l = go(l, ~sort=Exp)
      and+ r = go(r, ~sort=Exp);
      l @ [mk_form(Ap, id, [r])];
    | Pair(l, r) =>
      let+ l = go(l, ~sort=Exp)
      and+ r = go(r, ~sort=Exp);
      [mk_form(Parens, id, [l @ [mk_form(Comma, id, [])] @ r])];
    | Triv => text_to_pretty(id, Sort.Drv(Exp), Token.empty_tuple)
    | PrjL(e) =>
      let+ e = go(e, ~sort=Exp);
      e
      @ [mk_form(Dot, Id.invalid, [])]
      @ text_to_pretty(id, Sort.Drv(Exp), "fst");
    | PrjR(e) =>
      let+ e = go(e, ~sort=Exp);
      e
      @ [mk_form(Dot, Id.invalid, [])]
      @ text_to_pretty(id, Sort.Drv(Exp), "snd");
    | InjL(e) =>
      let+ e = go(e, ~sort=Exp);
      text_to_pretty(Id.invalid, Sort.Drv(Exp), "L")
      @ [mk_form(Ap, id, [e])];
    | InjR(e) =>
      let+ e = go(e, ~sort=Exp);
      text_to_pretty(Id.invalid, Sort.Drv(Exp), "R")
      @ [mk_form(Ap, id, [e])];
    | Case(e, x, e1, y, e2) =>
      /* ID order: [case_end_id] @ rule_ids (outer first, then adopted).
         IMPORTANT: Each Rule tile must have its OWN distinct id, not the
         same as the outer Case, otherwise Segment.reassemble will group
         all shards with the same id into one Aba match, producing
         out-of-order combined_shards and an assertion failure. */
      let+ e = go(e, ~sort=Exp)
      and+ x = drv_pat_to_pretty(~settings, x)
      and+ e1 = go(e1, ~sort=Exp)
      and+ y = drv_pat_to_pretty(~settings, y)
      and+ e2 = go(e2, ~sort=Exp);
      let all_ids = IdTagged.ids(syntax);
      let rule_ids =
        PadIds.pad_ids(
          ~forbidden=[id],
          ~base=id,
          2,
          switch (all_ids) {
          | [_, ...rest] => rest
          | [] => []
          },
        );
      let (rule1_id, rule2_id) =
        switch (rule_ids) {
        | [a, b, ..._] => (a, b)
        | [a] => (a, Id.mk())
        | [] => (Id.mk(), Id.mk())
        };
      [
        mk_form(
          Case,
          id,
          [
            e
            @ try_newline()
            @ [mk_form(Rule, rule1_id, [x])]
            @ e1
            @ try_newline()
            @ [mk_form(Rule, rule2_id, [y])]
            @ e2
            @ try_newline(),
          ],
        ),
      ];
    | Roll(e) =>
      let+ e = go(e, ~sort=Exp);
      text_to_pretty(Id.invalid, Sort.Drv(Exp), "roll")
      @ [mk_form(Ap, id, [e])];
    | Unroll(e) =>
      let+ e = go(e, ~sort=Exp);
      text_to_pretty(Id.invalid, Sort.Drv(Exp), "unroll")
      @ [mk_form(Ap, id, [e])];
    | ExpHole => text_to_pretty(id, Sort.Drv(Exp), Token.wild)
    };
  wrap_with_secondary(~secondary=settings.secondary, syntax, content);
}
and drv_pat_to_pretty = (~settings: Settings.t, syntax: Drv.Pat.t): pretty => {
  let mk_form = (~sort=Sort.Drv(Pat), fam, id, children) =>
    mk_form(~secondary=settings.secondary, ~sort, fam, id, children);
  let go = (~inline=settings.inline) =>
    drv_pat_to_pretty(
      ~settings={
        ...settings,
        inline,
      },
    );
  let id = syntax |> Drv.Pat.rep_id;
  let content =
    switch (syntax |> Drv.Pat.term_of) {
    | Hole(h) => drv_type_hole_to_pretty(~settings, h)
    | Quote(e) => text_to_pretty(id, Sort.Drv(Pat), e)
    | Parens(e) =>
      let+ e = go(e);
      [mk_form(Parens, id, [e])];
    | Var(s) => text_to_pretty(id, Sort.Drv(Pat), s)
    | Cast(e, t) =>
      let+ e = go(e)
      and+ t = drv_typ_to_pretty(~settings, t);
      e @ [mk_form(TypeAsc, id, [])] @ t;
    | Pair(l, r) =>
      let+ l = go(l)
      and+ r = go(r);
      [mk_form(Parens, id, [l @ [mk_form(Comma, id, [])] @ r])];
    | InjL(p) =>
      let+ p = go(p);
      text_to_pretty(id, Sort.Drv(Pat), "L") @ [mk_form(Ap, id, [p])];
    | InjR(p) =>
      let+ p = go(p);
      text_to_pretty(id, Sort.Drv(Pat), "R") @ [mk_form(Ap, id, [p])];
    };
  wrap_with_secondary(~secondary=settings.secondary, syntax, content);
}
and drv_typ_to_pretty = (~settings: Settings.t, syntax: Drv.Typ.t): pretty => {
  let mk_form = (~sort=Sort.Drv(Typ), fam, id, children) =>
    mk_form(~secondary=settings.secondary, ~sort, fam, id, children);
  let go = (~inline=settings.inline) =>
    drv_typ_to_pretty(
      ~settings={
        ...settings,
        inline,
      },
    );
  let id = syntax |> Drv.Typ.rep_id;
  let content =
    switch (syntax |> Drv.Typ.term_of) {
    | Hole(h) => drv_type_hole_to_pretty(~settings, h)
    | Quote(e) => text_to_pretty(id, Sort.Drv(Exp), e)
    | Parens(e) =>
      let+ e = go(e);
      [mk_form(Parens, id, [e])];
    | Num => text_to_pretty(id, Sort.Drv(Typ), "Num")
    | Bool => text_to_pretty(id, Sort.Drv(Typ), "Bool")
    | Arrow(l, r) =>
      let+ l = go(l)
      and+ r = go(r);
      l @ [mk_form(TypeArrow, id, [])] @ r;
    | Prod(l, r) =>
      let+ l = go(l)
      and+ r = go(r);
      l @ [mk_form(Times, id, [])] @ r;
    | Unit => text_to_pretty(id, Sort.Drv(Typ), "Unit")
    | Sum(l, r) =>
      let+ l = go(l)
      and+ r = go(r);
      l @ [mk_form(Plus, id, [])] @ r;
    | Var(s) => text_to_pretty(id, Sort.Drv(Typ), s)
    | Rec(l, r) =>
      let+ l = drv_tpat_to_pretty(~settings, l)
      and+ r = go(r);
      [mk_form(Rec, id, [l])] @ r;
    | TypHole => text_to_pretty(id, Sort.Drv(Typ), Token.explicit_hole)
    };
  wrap_with_secondary(~secondary=settings.secondary, syntax, content);
}
and drv_tpat_to_pretty = (~settings: Settings.t, syntax: Drv.TPat.t): pretty => {
  let id = syntax |> Drv.TPat.rep_id;
  let content =
    switch (syntax |> Drv.TPat.term_of) {
    | Hole(h) => drv_type_hole_to_pretty(~settings, h)
    | Quote(e) => text_to_pretty(id, Sort.Drv(Exp), e)
    | Var(s) => text_to_pretty(id, Sort.Drv(TPat), s)
    };
  wrap_with_secondary(~secondary=settings.secondary, syntax, content);
}
and drv_type_hole_to_pretty =
    (~settings: Settings.t, syntax: DrvTermBase.type_hole): pretty => {
  let id = Id.invalid;
  switch (syntax) {
  | AbbrNotVar =>
    text_to_pretty(id, Sort.Drv(Typ), "Error: Abbreviation not a variable")
  | AbbrNotFound =>
    text_to_pretty(id, Sort.Drv(Typ), "Error: Abbreviation not found")
  | AbbrNotDrvTerm =>
    text_to_pretty(id, Sort.Drv(Typ), "Error: Abbreviation not a drv term")
  | Invalid(s) => text_to_pretty(id, Sort.Drv(Typ), "Error: " ++ s)
  | EmptyHole => text_to_pretty(id, Sort.Drv(Typ), Token.space)
  | MultiHole(tm) =>
    let+ tm =
      tm |> List.map(~f=drv_to_pretty(~settings, ~sort=DrvSort.Exp)) |> all;
    List.concat(
      List.intersperse(tm, ~sep=[Grout(Grout.mk(~id, Concave))]),
    );
  };
}
and drv_to_pretty = (~settings: Settings.t, drv: Drv.Any.t, ~sort): pretty => {
  let res =
    switch (drv) {
    | Exp(e) => drv_exp_to_pretty(~settings, e, ~sort)
    | Pat(p) => drv_pat_to_pretty(~settings, p)
    | Typ(t) => drv_typ_to_pretty(~settings, t)
    | TPat(tp) => drv_tpat_to_pretty(~settings, tp)
    };
  res;
};

let rec drv_formula_to_pretty
        : type a. (RuleFormula.t(a), DrvSort.t) => pretty =
        (formula, sort) => {
  let mk_form = (~sort=Sort.Drv(Exp), fam, id, children) =>
    mk_form(~secondary=Settings.AutoFormat, ~sort, fam, id, children);
  let go = drv_formula_to_pretty;
  let id = List.hd_exn(formula.annotation.ids);
  let mk_jdmt_binop = (op, l, r, sort_l, sort_r) => {
    let+ l = go(l, sort_l)
    and+ r = go(r, sort_r);
    let (form, sort) = Form.classify_label(Sort.Drv(Exp), [op]);
    l
    @ [
      Tile({
        id,
        /* ops with no registered Drv form ("=", "≯", "≮", "≠",
         * "∈", "⊆") classify to Any-sorted fallbacks whose derived
         * molds are operator-shaped; these segments only feed
         * read-only ExplainThis displays */
        form,
        sort,
        shards: [0],
        children: [],
      }),
    ]
    @ r;
  };
  switch (formula.term) {
  | LookUpExp(x)
  | LookUpPat(x)
  | LookUpTyp(x)
  | LookUpTPat(x) => text_to_pretty(id, Sort.Drv(sort), x)
  | UnboxCtx(e) => go(e, sort)
  | UnboxNumLit(e) => go(e, sort)
  | UnboxExpVar(e) => go(e, sort)
  | UnboxPatVar(p) => go(p, sort)
  | UnboxTypVar(t) => go(t, sort)
  | UnboxTPatVar(tp) => go(tp, sort)
  | ExpVar(x) => go(x, Exp)
  | HasType(e, t) =>
    let+ e = go(e, Exp)
    and+ t = go(t, Typ);
    [mk_form(Parens, id, [e @ [mk_form(TypeAsc, id, [])] @ t])];
  | Type(t) =>
    let+ t = go(t, Typ);
    [mk_form(Valid, id, [t])];
  | Fix(p, e) =>
    let+ p = go(p, Pat)
    and+ e = go(e, Exp);
    [mk_form(Fix, id, [p])] @ e;
  | Subst(e, x, e') =>
    let+ e = go(e, Exp)
    and+ x = go(x, Pat)
    and+ e' = go(e', Exp);
    [mk_form(Subst, id, [e, x])] @ e';
  | Ctx(ctx) => go(ctx, Ctx)
  | Cons(e, ctx) =>
    let+ e = go(e, Prop)
    and+ ctx = go(ctx, Ctx);
    e @ [mk_form(Cons, id, [])] @ ctx;
  | Neg(n) =>
    let+ n = go(n, Exp);
    [mk_form(UnaryMinus, id, [])] @ n;
  | Plus(l, r) =>
    let+ l = go(l, Exp)
    and+ r = go(r, Exp);
    l @ [mk_form(Plus, id, [])] @ r;
  | Minus(l, r) =>
    let+ l = go(l, Exp)
    and+ r = go(r, Exp);
    l @ [mk_form(Minus, id, [])] @ r;
  | Times(l, r) =>
    let+ l = go(l, Exp)
    and+ r = go(r, Exp);
    l @ [mk_form(Times, id, [])] @ r;
  | TypVar(x) => go(x, Typ)
  | Rec(tp, t) =>
    let+ tp = go(tp, TPat)
    and+ t = go(t, Typ);
    [mk_form(~sort=Sort.Drv(Typ), Rec, id, [tp])] @ t;
  | Glb(l, r) =>
    let+ l = go(l, Typ)
    and+ r = go(r, Typ);
    [mk_form(~sort=Sort.Drv(Typ), Glb, id, [l, r])];
  | SubstTy(t, x, t') =>
    let+ t = go(t, Typ)
    and+ x = go(x, TPat)
    and+ t' = go(t', Typ);
    [mk_form(~sort=Sort.Drv(Typ), Subst, id, [t, x])] @ t';
  | Ignore(_) => []
  | Gt(l, r) => mk_jdmt_binop(">", l, r, Exp, Exp)
  | Lt(l, r) => mk_jdmt_binop("<", l, r, Exp, Exp)
  | Eq(l, r) => mk_jdmt_binop("=", l, r, Exp, Exp)
  | NotGt(l, r) => mk_jdmt_binop("≯", l, r, Exp, Exp)
  | NotLt(l, r) => mk_jdmt_binop("≮", l, r, Exp, Exp)
  | NotEq(l, r) => mk_jdmt_binop("≠", l, r, Exp, Exp)
  | Mem(p, ctx) => mk_jdmt_binop("∈", p, ctx, Prop, Ctx)
  | Subset(l, r) => mk_jdmt_binop("⊆", l, r, Ctx, Ctx)
  | EqExp(l, r) => mk_jdmt_binop("=", l, r, Exp, Exp)
  | EqCtx(l, r) => mk_jdmt_binop("=", l, r, Ctx, Ctx)
  | EqTyp(l, r) => mk_jdmt_binop("=", l, r, Typ, Typ)
  };
};

let join_with_grout = (~secondary, ids, xs: list(Segment.t)): Segment.t => {
  let (@) = concat_segment(~secondary);
  switch (xs) {
  | [] => []
  | [first, ...rest] =>
    /* The separators keep the hole's ids, like commas in a tuple. */
    let ids = PadIds.pad_ids(List.length(rest), ids);
    first
    @ List.concat(
        List.map2_exn(ids, rest, ~f=(id, x) =>
          [Grout(Grout.mk(~id, Concave)), ...x]
        ),
      );
  };
};

/* A member, signature item or module binder hole keeps its source spelling,
   else a `?` tile (hole_tiles), else grout */
let item_hole_to_pretty =
    (~settings: Settings.t, sort: Sort.t, item: IdTagged.t('a)): pretty => {
  let id = item |> IdTagged.rep_id;
  let seg =
    switch (hole_lexeme(item.annotation)) {
    | Some(tok) => module_token_to_pretty(sort, id, tok)
    | None when settings.hole_tiles => module_token_to_pretty(sort, id, "?")
    | None => [Grout(Grout.mk(~id, Convex))]
    };
  p_just(wrap_with_secondary(~secondary=settings.secondary, item, seg));
};

/* Assumes parentheses have already been added as necessary. */
let rec exp_to_pretty = (~settings: Settings.t, exp: Exp.t): pretty => {
  let go = (~inline=settings.inline) =>
    exp_to_pretty(
      ~settings={
        ...settings,
        inline,
      },
    );
  let wrap = wrap_with_secondary(~secondary=settings.secondary);
  /* Use settings-aware concatenation and form building */
  let (@) = concat_segment(~secondary=settings.secondary);
  let mk_form = (~sort=Sort.Exp, fam, id, children) =>
    mk_form(~secondary=settings.secondary, ~sort, fam, id, children);
  let entry_to_pretty = tuple_entry_to_pretty(~settings, ~sort=Sort.Exp, ~go);
  switch (exp |> Exp.term_of) {
  /* Runtime-only wrappers; parenthesize should already have removed these.
     Strip rather than fail so printing can't abort. */
  | DynamicErrorHole(e, _)
  | Filter(Residue(_), e) => go(e)
  | Filter(Filter({ pat, act }), e) =>
    let id = exp |> Exp.rep_id;
    let* p = go(pat);
    let+ e = go(e);
    wrap(
      exp,
      settings.show_filters
        ? {
          let form: Form.family =
            switch (act) {
            | (Step, One) => FilterPause
            | (Step, All) => FilterDebug
            | (Eval, One) => FilterHide
            | (Eval, All) => FilterEval
            };
          [mk_form(form, id, [p])] @ e;
        }
        : e,
    );
  // Forms which should be removed by substitute_closures
  | Closure(_, e) =>
    let+ e = go(e);
    wrap(exp, text_to_pretty(exp |> Exp.rep_id, Sort.Exp, "<closure>") @ e);
  // Other cases
  | Invalid(x) =>
    wrap(exp, invalid_to_pretty(exp |> Exp.rep_id, Sort.Exp, x))
  | EmptyHole =>
    let id = exp |> Exp.rep_id;
    let seg =
      switch (hole_lexeme(exp.annotation)) {
      | Some(tok) => text_to_pretty(id, Sort.Exp, tok)
      | None =>
        settings.hole_tiles
          ? text_to_pretty(id, Sort.Exp, "?")
          : p_just([Grout(Grout.mk(~id, Convex))])
      };
    wrap(exp, seg);
  | Undefined =>
    wrap(exp, text_to_pretty(exp |> Exp.rep_id, Sort.Exp, Token.undefined))
  | Atom(c) =>
    wrap(
      exp,
      text_to_pretty(
        exp |> Exp.rep_id,
        Sort.Exp,
        atom_lexeme(~settings, exp.annotation, c),
      ),
    )
  | DrvQuote(d, sort) =>
    let+ d = drv_to_pretty(~settings, d, ~sort);
    let form: Form.family =
      switch (sort) {
      | Jdmt => OfJdmt
      | Ctx => OfCtx
      | Prop => OfProp
      | Exp => OfAlfaExp
      | Pat => OfAlfaPat
      | Typ => OfAlfaTyp
      | TPat => OfAlfaTPat
      };
    [mk_form(form, exp |> Exp.rep_id, [d])];
  // TODO: Make sure types are correct
  | Constructor(c, _t) =>
    // let id = Id.mk();
    let+ e = text_to_pretty(exp |> Exp.rep_id, Sort.Exp, c);
    // and+ t = typ_to_pretty(~settings: Settings.t, t);
    wrap(exp, e);
  // @ [mk_form("typeasc", id, [])]
  // @ (t |> fold_if(settings.fold_cast_types));
  | ListLit(([], _)) =>
    wrap(exp, text_to_pretty(exp |> Exp.rep_id, Sort.Exp, Token.empty_list))
  | Deferral(_) =>
    wrap(exp, text_to_pretty(exp |> Exp.rep_id, Sort.Exp, Token.wild))
  | ListLit(([x, ...xs], _)) =>
    /* ID order: [bracket_id] @ comma_ids (outer first, then adopted).
       IMPORTANT: Must align with MakeTerm.exp_term ListLit case,
       which produces IDs in this order during absorption. */
    let* x = go(x)
    and* xs = xs |> List.map(~f=go) |> all;
    let (id, ids) = (
      IdTagged.ids(exp) |> List.hd_exn,
      IdTagged.ids(exp)
      |> List.tl_exn
      |> PadIds.pad_ids(
           ~base=IdTagged.ids(exp) |> List.hd_exn,
           List.length(xs),
         ),
    );
    let form = (x, xs) =>
      mk_form(
        ListLit,
        id,
        [
          x
          @ List.concat(
              List.map2_exn(ids, xs, ~f=(id, x) =>
                [mk_form(Comma, id, [])] @ x
              ),
            ),
        ],
      );
    wrap(
      exp,
      p_just(form(x, xs) |> project_table_if(settings.project_tables)),
    );
  // TODO: Add optional newlines
  | Var(v) => wrap(exp, var_to_pretty(exp |> Exp.rep_id, Sort.Exp, v))
  | BinOp(op, l, r) =>
    // TODO: Add optional newlines
    let id = exp |> Exp.rep_id;
    let+ l = go(l)
    and+ r = go(r);
    let (form, sort) =
      Form.classify_label(Sort.Exp, [Form.bin_op_to_string(op)]);
    wrap(
      exp,
      l
      @ [
        Tile({
          id,
          form,
          sort,
          shards: [0],
          children: [],
        }),
      ]
      @ r,
    );
  | TupleExtension(l, r) =>
    // TODO: Add optional newlines
    let id = exp |> Exp.rep_id;
    let+ l = go(l)
    and+ r = go(r);
    wrap(
      exp,
      l
      @ [
        Tile({
          id,
          form: Form.Compound(TupleExtension),
          sort: Sort.Exp,
          shards: [0],
          children: [],
        }),
      ]
      @ r,
    );
  | MultiHole([x]) when Option.is_some(op_lexeme(exp.annotation)) =>
    /* Stranded prefix op (see MakeTerm's Pre captures) */
    let op = Option.value_exn(op_lexeme(exp.annotation));
    let+ x = any_to_pretty(~settings, x);
    wrap(exp, [pre_op_tile(exp |> Exp.rep_id, Sort.Exp, op), ...x]);
  | MultiHole([l, r]) when Option.is_some(op_lexeme(exp.annotation)) =>
    /* Unknown infix operator (see MakeTerm's exp Bin fallthrough) */
    let op = Option.value_exn(op_lexeme(exp.annotation));
    let id = exp |> Exp.rep_id;
    let+ l = any_to_pretty(~settings, l)
    and+ r = any_to_pretty(~settings, r);
    wrap(exp, l @ [op_tile(id, Sort.Exp, op)] @ r);
  | MultiHole(es) =>
    // TODO: Add optional newlines
    let+ es = es |> List.map(~f=any_to_pretty(~settings)) |> all;
    let seg =
      join_with_grout(~secondary=settings.secondary, IdTagged.ids(exp), es);
    wrap(exp, seg);
  | Parens({ term: Fun(p, e, t, _), _ } as inner_exp) =>
    // TODO: Add optional newlines
    let id = inner_exp |> Exp.rep_id;
    let+ p =
      pat_to_pretty(~settings: Settings.t, argument_pat(~settings, p, t))
    and+ e = go(e);
    let name = Exp.get_fn_name(exp) |> Option.value(~default="anon fun");
    let name = settings.hide_fixpoints ? without_fixpoint_mark(name) : name;
    let name = "<" ++ name ++ ">";
    let fun_form = [mk_form(Fun, id, [p])] @ e;
    wrap(
      exp,
      [mk_form(Parens, exp |> Exp.rep_id, [fun_form])]
      |> fold_fun_if(settings.fold_fn_bodies, name, _, inner_exp),
    );
  | Parens({ term: FixF(p, e, _), _ } as inner_exp) =>
    let id = inner_exp |> Exp.rep_id;
    let+ p = pat_to_pretty(~settings: Settings.t, p)
    and+ e = go(e);
    let name =
      "<" ++ (Exp.get_fn_name(exp) |> Option.value(~default="fun")) ++ ">";
    let fix_form = [mk_form(Fix, id, [p])] @ e;
    wrap(
      exp,
      [mk_form(Parens, exp |> Exp.rep_id, [fix_form])]
      |> fold_fun_if(settings.fold_fn_bodies, name, _, inner_exp),
    );
  | LivelitName(s) =>
    wrap(exp, text_to_pretty(exp |> Exp.rep_id, Sort.Exp, "^" ++ s))
  | Fun(p, e, t, _) =>
    // TODO: Add optional newlines
    let id = exp |> Exp.rep_id;
    let+ p =
      pat_to_pretty(~settings: Settings.t, argument_pat(~settings, p, t))
    and+ e = go(e);
    let name = Exp.get_fn_name(exp) |> Option.value(~default="anon fun");
    let name = settings.hide_fixpoints ? without_fixpoint_mark(name) : name;
    let name = "<" ++ name ++ ">";
    wrap(
      exp,
      [mk_form(Fun, id, [p])]
      @ e
      |> fold_fun_if(settings.fold_fn_bodies, name, _, exp),
    );
  | Forall(p, e) =>
    let id = exp |> Exp.rep_id;
    let+ p = pat_to_pretty(~settings: Settings.t, p)
    and+ e = go(e);
    wrap(exp, [mk_form(Forall, id, [p])] @ e);
  | TypFun(tp, e, _) =>
    // TODO: Add optional newlines
    let id = {
      let id = exp |> Exp.rep_id;
      ImplicitQuantification.is_implicit_tpat(tp) && !Id.is_implicit(id)
        ? Id.derive_implicit(~salt="implicit-typfun", TPat.rep_id(tp)) : id;
    };
    let+ tp = tpat_to_pretty(~settings: Settings.t, tp)
    and+ e = go(e);
    let name = Exp.get_fn_name(exp) |> Option.value(~default="anon typfun");
    let name = settings.hide_fixpoints ? without_fixpoint_mark(name) : name;
    let name = "<" ++ name ++ ">";
    wrap(
      exp,
      [mk_form(TypFun, id, [tp])]
      @ e
      |> fold_fun_if(settings.fold_fn_bodies, name, _, exp),
    );
  | Tuple([]) =>
    wrap(exp, text_to_pretty(exp |> Exp.rep_id, Sort.Exp, Token.empty_tuple))
  | Tuple([x, ...xs]) =>
    // TODO: Add optional newlines
    let+ x = entry_to_pretty(x)
    and+ xs = xs |> List.map(~f=entry_to_pretty) |> all;
    let ids = IdTagged.ids(exp) |> PadIds.pad_ids(List.length(xs));
    wrap(
      exp,
      x
      @ List.concat(
          List.map2_exn(ids, xs, ~f=(id, x) =>
            [mk_form(Comma, id, [])] @ x
          ),
        ),
    );
  | LabelLit(l) =>
    wrap(
      exp,
      label_to_pretty(
        ~label_format=settings.label_format,
        ~label_only_position=false,
        ~lexeme=settings.use_literal_lexemes ? exp.annotation.lexeme : None,
        Sort.Exp,
        Token.label_quote(l),
        exp |> Exp.rep_id,
      ),
    )
  | Dot(e, l) =>
    let* e = go(e);
    wrap(
      exp,
      e @ [mk_form(Dot, exp |> Exp.rep_id, [])] @ label_to_seg(~settings, l),
    );
  | Let(p, e1, e2) =>
    // TODO: Add optional newlines
    let id = exp |> Exp.rep_id;
    let+ p = pat_to_pretty(~settings: Settings.t, p)
    and+ e1 = go(e1)
    and+ e2 = go(e2);
    let e2 = settings.inline ? e2 : [Secondary(mk_newline(Id.mk()))] @ e2;
    wrap(exp, [mk_form(Let, id, [p, e1])] @ e2);
  | Theorem(p, thm, e) =>
    // TODO: Add optional newlines
    let id = exp |> Exp.rep_id;
    let+ p = pat_to_pretty(~settings: Settings.t, p)
    and+ thm = go(thm)
    and+ e = go(e);
    let e = settings.inline ? e : [Secondary(mk_newline(Id.mk()))] @ e;
    wrap(exp, [mk_form(Theorem, id, [p, thm])] @ e);
  | ProofObject(t) =>
    let id = exp |> Exp.rep_id;
    let+ t = exp_to_pretty(~settings: Settings.t, t);
    wrap(exp, [mk_form(ProofObject, id, [t])]);
  | FixF(p, e, _) =>
    // TODO: Add optional newlines
    let id = exp |> Exp.rep_id;
    let+ p = pat_to_pretty(~settings: Settings.t, p)
    and+ e = go(e);
    let name =
      "<" ++ (Exp.get_fn_name(exp) |> Option.value(~default="fun")) ++ ">";
    wrap(
      exp,
      [mk_form(Fix, id, [p])]
      @ e
      |> fold_fun_if(settings.fold_fn_bodies, name, _, exp),
    );
  | TyAlias(tp, t, e) =>
    // TODO: Add optional newlines
    let id = exp |> Exp.rep_id;
    let+ tp = tpat_to_pretty(~settings: Settings.t, tp)
    and+ t = typ_to_pretty(~settings: Settings.t, t)
    and+ e = go(e);
    let e = settings.inline ? e : [Secondary(mk_newline(Id.mk()))] @ e;
    wrap(exp, [mk_form(TypeAlias, id, [tp, t])] @ e);
  | Use(t, e) =>
    let id = exp |> Exp.rep_id;
    let+ t = typ_to_pretty(~settings: Settings.t, t)
    and+ e = go(e);
    let e = settings.inline ? e : [Secondary(mk_newline(Id.mk()))] @ e;
    wrap(exp, [mk_form(Use, id, [t])] @ e);
  | Ap(Forward, e1, { term: Tuple([]), _ } as arg)
      when Id.is_nullary_ap_flag(IdTagged.ids(arg)) =>
    /* f() — the flag id marks the empty argument tuple as coming from
       the single-token nullary-ap form (see MakeTerm.exp_term), not
       from a literal () argument */
    let id = exp |> Exp.rep_id;
    let+ e1 = go(e1);
    wrap(exp, e1 @ [mk_form(ApEmpty, id, [])]);
  | Ap(Forward, e1, e2) =>
    let id = exp |> Exp.rep_id;
    let+ e1 = go(e1)
    and+ e2 = go(e2);
    wrap(exp, e1 @ [mk_form(Ap, id, [e2])]);
  | Ap(Reverse, e1, e2) =>
    // TODO: Add optional newlines
    let id = exp |> Exp.rep_id;
    let+ e1 = go(e1)
    and+ e2 = go(e2);
    wrap(
      exp,
      e2
      @ (settings.inline ? [] : [Secondary(mk_newline(Id.mk()))])
      @ [
        Tile({
          id,
          form: Form.Compound(Pipeline),
          sort: Sort.Exp,
          shards: [0],
          children: [],
        }),
      ]
      @ e1,
    );
  | TypAp(e, t) =>
    // TODO: Add optional newlines
    let id = exp |> Exp.rep_id;
    let+ e = go(e)
    and+ tp = typ_to_pretty(~settings: Settings.t, t);
    wrap(exp, e @ [mk_form(ApExpTyp, id, [tp])]);
  | DeferredAp(e, es) =>
    // TODO: Add optional newlines
    let+ e = go(e)
    and+ es = es |> List.map(~f=entry_to_pretty) |> all;
    /* ids = [ap tile, comma tiles...]: n args have n-1 commas, so pad
       the tail to n-1 and use it directly (padding to n and dropping
       the head would mint a fresh id for the first comma) */
    let (id, comma_ids) = (
      IdTagged.ids(exp) |> List.hd_exn,
      IdTagged.ids(exp)
      |> List.tl_exn
      |> PadIds.pad_ids(
           ~base=IdTagged.ids(exp) |> List.hd_exn,
           List.length(es) - 1,
         ),
    );
    wrap(
      exp,
      e
      @ [
        mk_form(
          Ap,
          id,
          [
            (es |> List.hd_exn)
            @ List.concat(
                List.map2_exn(comma_ids, es |> List.tl_exn, ~f=(id, e) =>
                  [mk_form(Comma, id, [])] @ e
                ),
              ),
          ],
        ),
      ],
    );
  | If(e1, e2, e3) =>
    let id = exp |> Exp.rep_id;
    let+ e1 = go(e1)
    and+ e2 = go(e2)
    and+ e3 = go(e3);
    let e2 =
      settings.inline
        ? e2
        : [Secondary(mk_newline(Id.mk()))]
          @ e2
          @ [Secondary(mk_newline(Id.mk()))];
    let e3 = settings.inline ? e3 : [Secondary(mk_newline(Id.mk()))] @ e3;
    wrap(exp, [mk_form(If, id, [e1, e2])] @ e3);
  | Seq(e1, e2) =>
    // TODO: Make newline optional
    let id = exp |> Exp.rep_id;
    let+ e1 = go(e1)
    and+ e2 = go(e2);
    let e2 = settings.inline ? e2 : [Secondary(mk_newline(Id.mk()))] @ e2;
    wrap(exp, e1 @ [mk_form(CellJoin, id, [])] @ e2);
  | Test(e) =>
    let id = exp |> Exp.rep_id;
    let+ e = go(e);
    wrap(exp, [mk_form(Test, id, [e])]);
  | HintedTest(e, hint) =>
    let id = exp |> Exp.rep_id;
    let* hint = go(hint)
    and* e = go(e);
    /* A `test` in the open would be read as the hint's own. */
    let is_test = (
      fun
      | Piece.Tile({ form: Compound(Test), _ }) => true
      | Piece.Tile(_)
      | Piece.Grout(_)
      | Piece.Secondary(_)
      | Piece.Projector(_) => false
    );
    let hint =
      settings.parenthesization == Defensive && List.exists(hint, ~f=is_test)
        ? [mk_form(Parens, Id.mk(), [hint])] : hint;
    wrap(exp, [mk_form(HintedTest, id, [hint, e])]);
  | Parens(e) =>
    // TODO: Add optional newlines
    let id = exp |> Exp.rep_id;
    let+ e = go(e);
    wrap(exp, [mk_form(Parens, id, [e])]);
  | Projector({ kind, model }, e) =>
    let id = exp |> Exp.rep_id;
    let+ inner_seg = go(e);
    let syntax = Segment.parenthesize(inner_seg);
    wrap(
      exp,
      [Piece.Projector(ProjectorCore.mk(~id, kind, syntax, model))],
    );
  | Cons(e1, e2, _) =>
    // TODO: Add optional newlines
    let id = exp |> Exp.rep_id;
    let+ e1 = go(e1)
    and+ e2 = go(e2);
    wrap(exp, e1 @ [mk_form(Cons, id, [])] @ e2);
  | ListConcat(e1, e2, _) =>
    // TODO: Add optional newlines
    let id = exp |> Exp.rep_id;
    let+ e1 = go(e1)
    and+ e2 = go(e2);
    wrap(exp, e1 @ [mk_form(ListConcat, id, [])] @ e2);
  | UnOp(Bool(Not), e) =>
    let id = exp |> Exp.rep_id;
    let+ e = go(e);
    wrap(exp, [mk_form(Not, id, [])] @ e);
  | UnOp(Int(Minus) | Nat(Minus) | Float(Minus) | SInt(Minus), e) =>
    let id = exp |> Exp.rep_id;
    let+ e = go(e);
    wrap(exp, [mk_form(UnaryMinus, id, [])] @ e);
  /* TODO: this isn't actually correct because we could the builtin
     could have been overriden in this scope; worth fixing when we fix
     closures. */
  | BuiltinFun(f) =>
    wrap(exp, text_to_pretty(exp |> Exp.rep_id, Sort.Exp, f))
  | Asc(e, t) =>
    let id = exp |> Exp.rep_id;
    let+ e = go(e)
    and+ t = typ_to_pretty(~settings: Settings.t, t);
    wrap(exp, e @ [mk_form(TypeAsc, id, [])] @ t);
  | Match(e, rs) =>
    /* ID order: [case_end_id] @ rule_ids (outer first, then adopted).
       IMPORTANT: Must align with MakeTerm.exp_term Match case,
       which produces IDs in this order during absorption. The
       rule IDs must be distinct from each other AND from the case
       ID — see pad_ids for the deduplication behavior. */
    let+ e = go(e)
    and+ (rs: list((Segment.t, Segment.t))) = {
      rs
      |> List.map(~f=((p, e)) =>
           (pat_to_pretty(~settings: Settings.t, p), go(e))
         )
      |> List.map(~f=((x, y)) => (x, y))
      |> all;
    };
    let all_exp_ids = IdTagged.ids(exp);
    let case_id = all_exp_ids |> List.hd_exn;
    let (id, ids) = (
      case_id,
      all_exp_ids
      |> List.tl_exn
      |> PadIds.pad_ids(
           ~forbidden=[case_id],
           ~base=case_id,
           List.length(rs),
         ),
    );
    wrap(
      exp,
      [
        mk_form(
          Case,
          id,
          [
            e
            @ (
              List.map2_exn(ids, rs, ~f=(id, (p, e)) =>
                (settings.inline ? [] : [Secondary(mk_newline(Id.mk()))])
                @ [mk_form(~sort=Sort.Rul, Rule, id, [p])]
                @ (e |> fold_if(settings.fold_case_clauses))
              )
              |> List.concat
            )
            @ (settings.inline ? [] : [Secondary(mk_newline(Id.mk()))]),
          ],
        ),
      ],
    );
  | Module([]) =>
    /* Empty module: {} - output as atomic token like empty tuple () */
    wrap(
      exp,
      text_to_pretty(exp |> Exp.rep_id, Sort.Exp, Token.empty_module),
    )
  | Module(items) =>
    /* Non-empty module: { item1; item2; ... } */
    let id = exp |> Exp.rep_id;
    let wrap_item = wrap_with_secondary(~secondary=settings.secondary);
    let+ items_pretty =
      items
      |> List.map(~f=(item: Mod.t) =>
           switch (item.term) {
           | ModLet(p, e) =>
             let+ p = pat_to_pretty(~settings, p)
             and+ e = exp_to_pretty(~settings, e);
             wrap_item(
               item,
               [mk_form(~sort=Sort.Mod, ModLet, item |> Mod.rep_id, [p])]
               @ e,
             );
           | ModType(tp, t) =>
             let+ tp = tpat_to_pretty(~settings, tp)
             and+ t = typ_to_pretty(~settings, t);
             wrap_item(
               item,
               [mk_form(~sort=Sort.Mod, ModType, item |> Mod.rep_id, [tp])]
               @ t,
             );
           | ModExp(e) =>
             /* No wrap_item: a bare-expression item's ModExp wrapper shares
                its rep id (hence its secondary) with the inner exp, whose own
                wrap already emits it — wrapping both duplicates the runs,
                growing whitespace on every roundtrip. */
             exp_to_pretty(~settings, e)
           | EmptyHole => item_hole_to_pretty(~settings, Sort.Mod, item)
           | Invalid(s) =>
             p_just(
               wrap_item(
                 item,
                 text_to_pretty(item |> Mod.rep_id, Sort.Mod, s),
               ),
             )
           | ModuleMod(mp, e) =>
             let mp_seg = mpat_to_seg(~settings, mp);
             let+ e = exp_to_pretty(~settings, e);
             wrap_item(
               item,
               [
                 mk_form(
                   ~sort=Sort.Mod,
                   ModuleMod,
                   item |> Mod.rep_id,
                   [mp_seg],
                 ),
               ]
               @ e,
             );
           | MultiHole(es) =>
             let+ es = es |> List.map(~f=any_to_pretty(~settings)) |> all;
             wrap_item(item, List.concat(es));
           }
         )
      |> all;
    /* Join items with semicolons and wrap in braces */
    let ids =
      IdTagged.ids(exp)
      |> List.tl_exn
      |> PadIds.pad_ids(
           ~base=IdTagged.ids(exp) |> List.hd_exn,
           List.length(items) - 1,
         );
    let body =
      switch (items_pretty) {
      | [] => []
      | [first, ...rest] =>
        first
        @ List.concat(
            List.map2_exn(ids, rest, ~f=(semi_id, item) =>
              [mk_form(~sort=Sort.Mod, CellJoin, semi_id, [])] @ item
            ),
          )
      };
    wrap(exp, [mk_form(ModBody, id, [body])]);
  | ModuleExp(mp, def, body) =>
    let id = exp |> Exp.rep_id;
    let mp_seg = mpat_to_seg(~settings, mp);
    let+ def = go(def)
    and+ body = go(body);
    let body =
      settings.inline ? body : [Secondary(mk_newline(Id.mk()))] @ body;
    wrap(exp, [mk_form(ModuleExp, id, [mp_seg, def])] @ body);
  };
}
and mpat_to_seg = (~settings: Settings.t, mp: MPat.t): Segment.t => {
  let wrap = wrap_with_secondary(~secondary=settings.secondary);
  switch (mp.term) {
  | Var(name) =>
    wrap(mp, text_to_pretty(mp |> MPat.rep_id, Sort.MPat, name))
  | Asc(inner, typ) =>
    let inner_seg = mpat_to_seg(~settings, inner);
    let typ_seg = typ_to_pretty(~settings, typ);
    wrap(
      mp,
      inner_seg
      @ [
        Tile({
          /* the Asc term's rep id IS the colon tile id from parsing;
             a fresh id here would churn identity on every print */
          id: MPat.rep_id(mp),
          form: Form.Compound(TypeAsc),
          sort: Sort.MPat,
          shards: [0],
          children: [],
        }),
      ]
      @ typ_seg,
    );
  | EmptyHole => item_hole_to_pretty(~settings, Sort.MPat, mp)
  | Invalid(tok) =>
    wrap(mp, invalid_to_pretty(MPat.rep_id(mp), Sort.MPat, tok))
  /* A lone expression kid was inside tiles the term does not keep (`(M)`,
     `-M`). Bare, `M` would read back as a binder; in parentheses it reads
     back as the same term. */
  | MultiHole([Exp(_) as x]) =>
    let+ x = any_to_pretty(~settings, x);
    wrap(
      mp,
      [
        mk_form(
          ~secondary=settings.secondary,
          ~sort=Sort.Exp,
          Parens,
          MPat.rep_id(mp),
          [x],
        ),
      ],
    );
  | MultiHole(xs) =>
    let+ xs = xs |> List.map(~f=any_to_pretty(~settings)) |> all;
    wrap(
      mp,
      join_with_grout(~secondary=settings.secondary, IdTagged.ids(mp), xs),
    );
  };
}
/* A labeled entry's annotation is its `=` tile's */
and tuple_entry_to_pretty
    :
        'v.
        (
          ~settings: Settings.t,
          ~sort: Sort.t,
          ~go: 'v => pretty,
          TupleEntry.t('v)
        ) =>
        pretty
       =
    (~settings, ~sort, ~go, entry) =>
  switch (entry) {
  | Unlabeled(v) => go(v)
  | Labeled(eq, l, v) =>
    let* v = go(v);
    wrap_with_secondary(
      ~secondary=settings.secondary,
      {
        term: (),
        annotation: eq,
      },
      List.concat([
        label_to_seg(~settings, l),
        [
          Tile({
            id: IdTagged.IdTag.rep_id(eq),
            form: Form.Compound(TupleLabeled),
            sort,
            shards: [0],
            children: [],
          }),
        ],
        switch (settings.secondary) {
        | AutoFormat =>
          let first = Segment.first_string(v);
          if (Token.begins_with_potential_operator(first)
              && !String.is_prefix(first, ~prefix="…")) {
            [Secondary(mk_space(Id.mk())), ...v];
          } else {
            v;
          };
        | PreserveExact => v
        },
      ]),
    );
  }
and pat_to_pretty = (~settings: Settings.t, pat: Pat.t): pretty => {
  let go = pat_to_pretty(~settings: Settings.t);
  let wrap = wrap_with_secondary(~secondary=settings.secondary);
  /* Use settings-aware concatenation and form building */
  let (@) = concat_segment(~secondary=settings.secondary);
  let mk_form = (~sort=Sort.Pat, fam, id, children) =>
    mk_form(~secondary=settings.secondary, ~sort, fam, id, children);
  switch (pat |> Pat.term_of) {
  | Invalid(t) =>
    wrap(pat, invalid_to_pretty(pat |> Pat.rep_id, Sort.Pat, t))
  | EmptyHole =>
    let id = pat |> Pat.rep_id;
    let seg =
      switch (hole_lexeme(pat.annotation)) {
      | Some(tok) => text_to_pretty(id, Sort.Pat, tok)
      | None =>
        settings.hole_tiles
          ? text_to_pretty(id, Sort.Pat, "?")
          : p_just([Grout(Grout.mk(~id, Convex))])
      };
    wrap(pat, seg);
  | Wild =>
    wrap(pat, text_to_pretty(pat |> Pat.rep_id, Sort.Pat, Token.wild))
  | Var(v) => wrap(pat, var_to_pretty(pat |> Pat.rep_id, Sort.Pat, v))
  | Atom(c) =>
    wrap(
      pat,
      text_to_pretty(
        pat |> Pat.rep_id,
        Sort.Pat,
        atom_lexeme(~settings, pat.annotation, c),
      ),
    )
  | Constructor(c, _) =>
    wrap(pat, text_to_pretty(pat |> Pat.rep_id, Sort.Pat, c))
  | ListLit([]) =>
    wrap(pat, text_to_pretty(pat |> Pat.rep_id, Sort.Pat, Token.empty_list))
  | ListLit([x, ...xs]) =>
    /* ID order: [bracket_id] @ comma_ids (outer first, then adopted).
       IMPORTANT: Must align with MakeTerm.pat_term ListLit case,
       which produces IDs in this order during absorption. */
    let* x = go(x)
    and* xs = xs |> List.map(~f=go) |> all;
    let (id, ids) = (
      IdTagged.ids(pat) |> List.hd_exn,
      IdTagged.ids(pat)
      |> List.tl_exn
      |> PadIds.pad_ids(
           ~base=IdTagged.ids(pat) |> List.hd_exn,
           List.length(xs),
         ),
    );
    wrap(
      pat,
      p_just([
        mk_form(
          ListLit,
          id,
          [
            x
            @ List.concat(
                List.map2_exn(ids, xs, ~f=(id, x) =>
                  [mk_form(Comma, id, [])] @ x
                ),
              ),
          ],
        ),
      ]),
    );
  | Cons(p1, p2) =>
    let id = pat |> Pat.rep_id;
    let+ p1 = go(p1)
    and+ p2 = go(p2);
    wrap(pat, p1 @ [mk_form(Cons, id, [])] @ p2);
  | Tuple([]) =>
    wrap(pat, text_to_pretty(pat |> Pat.rep_id, Sort.Pat, Token.empty_tuple))
  | Tuple([x, ...xs]) =>
    let entry_to_pretty =
      tuple_entry_to_pretty(~settings, ~sort=Sort.Pat, ~go);
    let+ x = entry_to_pretty(x)
    and+ xs = xs |> List.map(~f=entry_to_pretty) |> all;
    let ids = IdTagged.ids(pat) |> PadIds.pad_ids(List.length(xs));
    wrap(
      pat,
      x
      @ List.concat(
          List.map2_exn(ids, xs, ~f=(id, x) =>
            [mk_form(Comma, id, [])] @ x
          ),
        ),
    );
  | LabelLit(l) =>
    wrap(
      pat,
      text_to_pretty(
        pat |> Pat.rep_id,
        Sort.Pat,
        quoted_label_lexeme(~settings, pat.annotation, l),
      ),
    )
  | Parens(p) =>
    let id = pat |> Pat.rep_id;
    let+ p = go(p);
    wrap(pat, [mk_form(Parens, id, [p])]);
  | Projector({ kind, model }, p) =>
    let id = pat |> Pat.rep_id;
    let+ inner_seg = go(p);
    let syntax = Segment.parenthesize(inner_seg);
    wrap(
      pat,
      [Piece.Projector(ProjectorCore.mk(~id, kind, syntax, model))],
    );
  | MultiHole([x]) when Option.is_some(op_lexeme(pat.annotation)) =>
    /* Stranded prefix op (see MakeTerm's Pre captures) */
    let op = Option.value_exn(op_lexeme(pat.annotation));
    let+ x = any_to_pretty(~settings, x);
    wrap(pat, [pre_op_tile(pat |> Pat.rep_id, Sort.Pat, op), ...x]);
  | MultiHole([l, r]) when Option.is_some(op_lexeme(pat.annotation)) =>
    /* Unknown infix operator in pattern position (see MakeTerm's pat
       Bin fallthrough) */
    let op = Option.value_exn(op_lexeme(pat.annotation));
    let id = pat |> Pat.rep_id;
    let+ l = any_to_pretty(~settings, l)
    and+ r = any_to_pretty(~settings, r);
    wrap(pat, l @ [op_tile(id, Sort.Pat, op)] @ r);
  | MultiHole(es) =>
    let+ es = es |> List.map(~f=any_to_pretty(~settings: Settings.t)) |> all;
    /* Use IDs from the term for grout pieces, like Tuple uses for commas. */
    let num_grouts = max(0, List.length(es) - 1);
    let ids = IdTagged.ids(pat) |> PadIds.pad_ids(num_grouts);
    let seg =
      switch (es) {
      | [] => []
      | [first, ...rest] =>
        first
        @ List.concat(
            List.map2_exn(ids, rest, ~f=(id, e) =>
              [Grout(Grout.mk(~id, Concave)), ...e]
            ),
          )
      };
    wrap(pat, seg);
  | Ap(p1, { term: Tuple([]), _ } as arg)
      when Id.is_nullary_ap_flag(IdTagged.ids(arg)) =>
    /* C() in patterns — see the exp Ap case */
    let id = pat |> Pat.rep_id;
    let+ p1 = go(p1);
    wrap(pat, p1 @ [mk_form(ApEmpty, id, [])]);
  | Ap(p1, p2) =>
    let id = pat |> Pat.rep_id;
    let+ p1 = go(p1)
    and+ p2 = go(p2);
    wrap(pat, p1 @ [mk_form(Ap, id, [p2])]);
  | Asc(p, t) =>
    let id = pat |> Pat.rep_id;
    let+ p = go(p)
    and+ t = typ_to_pretty(~settings: Settings.t, t);
    wrap(pat, p @ [mk_form(TypeAsc, id, [])] @ t);
  };
}
and typ_to_pretty = (~settings: Settings.t, typ: Typ.t): pretty => {
  let go = typ_to_pretty(~settings: Settings.t);
  let wrap = wrap_with_secondary(~secondary=settings.secondary);
  /* Use settings-aware concatenation and form building */
  let (@) = concat_segment(~secondary=settings.secondary);
  let mk_form = (~sort=Sort.Typ, fam, id, children) =>
    mk_form(~secondary=settings.secondary, ~sort, fam, id, children);
  /* Wrap a segment with secondary from a variant annotation */
  let wrap_variant_secondary =
      (ann: ConstructorMap.variant_ann, seg: Segment.t): Segment.t =>
    switch (settings.secondary) {
    | PreserveExact =>
      let (before, after) = ann.secondary;
      secondary_to_segment(before) @ seg @ secondary_to_segment(after);
    | AutoFormat => seg
    };
  let go_constructor: ConstructorMap.variant(Typ.t) => pretty =
    fun
    | Variant(c, ann, None) => {
        let+ seg =
          text_to_pretty(
            Option.value_or_thunk(List.hd(ann.ids), ~default=Id.mk),
            Sort.Typ,
            c,
          );
        wrap_variant_secondary(ann, seg);
      }
    | Variant(c, ann, Some(x)) => {
        /* MakeTerm.parse_sum_term builds ids as ids_ctr @ ids_ap:
           hd is the constructor tile, nth 1 the ap tile */
        let+ constructor =
          text_to_pretty(
            Option.value_or_thunk(List.hd(ann.ids), ~default=Id.mk),
            Sort.Typ,
            c,
          );
        wrap_variant_secondary(
          ann,
          constructor
          @ [
            mk_form(
              Ap,
              Option.value_or_thunk(List.nth(ann.ids, 1), ~default=Id.mk),
              [go(x)],
            ),
          ],
        );
      }
    | BadEntry(x) => go(x);
  switch (typ |> Typ.term_of) {
  | Unknown(Hole(Invalid(s))) =>
    wrap(typ, invalid_to_pretty(typ |> Typ.rep_id, Sort.Typ, s))
  | Deferral =>
    wrap(typ, text_to_pretty(typ |> Typ.rep_id, Sort.Typ, Token.wild))
  | Unknown(Internal)
  | Unknown(SynSwitch)
  | Unknown(Hole(EmptyHole)) =>
    wrap(
      typ,
      switch (hole_lexeme(typ.annotation)) {
      | Some(tok) => text_to_pretty(typ |> Typ.rep_id, Sort.Typ, tok)
      | None =>
        if (settings.show_unknown_as_hole && !settings.hole_tiles) {
          let id = typ |> Typ.rep_id;
          p_just([Grout(Grout.mk(~id, Convex))]);
        } else {
          text_to_pretty(typ |> Typ.rep_id, Sort.Typ, "?");
        }
      },
    )
  | Unknown(Hole(MultiHole([x])))
      when Option.is_some(op_lexeme(typ.annotation)) =>
    /* Stranded prefix op (see MakeTerm's Pre captures) */
    let op = Option.value_exn(op_lexeme(typ.annotation));
    let+ x = any_to_pretty(~settings, x);
    wrap(typ, [pre_op_tile(typ |> Typ.rep_id, Sort.Typ, op), ...x]);
  | Unknown(Hole(MultiHole([l, r])))
      when Option.is_some(op_lexeme(typ.annotation)) =>
    /* Unknown infix operator in type position (see MakeTerm's typ Bin
       fallthrough) */
    let op = Option.value_exn(op_lexeme(typ.annotation));
    let id = typ |> Typ.rep_id;
    let+ l = any_to_pretty(~settings, l)
    and+ r = any_to_pretty(~settings, r);
    wrap(typ, l @ [op_tile(id, Sort.Typ, op)] @ r);
  | Unknown(Hole(MultiHole(es))) =>
    let+ es = es |> List.map(~f=any_to_pretty(~settings: Settings.t)) |> all;
    /* Use IDs from the term for grout pieces, like Tuple uses for commas. */
    let ids =
      IdTagged.ids(typ) |> PadIds.pad_ids(PadIds.necessary_ids(typ));
    let seg =
      switch (es) {
      | [] => []
      | [first, ...rest] =>
        first
        @ List.concat(
            List.map2_exn(ids, rest, ~f=(id, e) =>
              [Grout(Grout.mk(~id, Concave)), ...e]
            ),
          )
      };
    wrap(typ, seg);
  | Var(v) =>
    wrap(typ, text_to_pretty(typ |> Typ.rep_id, Sort.Typ, TyVar.written(v)))
  | Atom(a) =>
    wrap(
      typ,
      text_to_pretty(typ |> Typ.rep_id, Sort.Typ, BaseAtom.atom_token(a)),
    )
  | DrvQuoteTy(d) =>
    wrap(
      typ,
      text_to_pretty(typ |> Typ.rep_id, Sort.Typ, DrvSort.to_string(d)),
    )
  | List(t) =>
    let id = typ |> Typ.rep_id;
    let+ t = go(t);
    wrap(typ, [mk_form(ListLit, id, [t])]);
  | Prod([]) =>
    wrap(typ, text_to_pretty(typ |> Typ.rep_id, Sort.Typ, Token.empty_tuple))
  | Prod([t, ...ts]) =>
    let entry_to_pretty =
      tuple_entry_to_pretty(~settings, ~sort=Sort.Typ, ~go);
    let+ t = entry_to_pretty(t)
    and+ ts = ts |> List.map(~f=entry_to_pretty) |> all;
    wrap(
      typ,
      t
      @ List.concat(
          List.map2_exn(
            IdTagged.ids(typ) |> PadIds.pad_ids(PadIds.necessary_ids(typ)),
            ts,
            ~f=(id, t) =>
            [mk_form(Comma, id, [])] @ t
          ),
        ),
    );
  | Label(l) =>
    wrap(
      typ,
      text_to_pretty(
        typ |> Typ.rep_id,
        Sort.Typ,
        quoted_label_lexeme(~settings, typ.annotation, l),
      ),
    )
  | ProdProjection(t, l) =>
    let+ t = go(t);
    wrap(
      typ,
      t @ [mk_form(Dot, typ |> Typ.rep_id, [])] @ label_to_seg(~settings, l),
    );
  | ProdExtension(t1, t2) =>
    let+ t1 = go(t1)
    and+ t2 = go(t2);
    wrap(typ, t1 @ [mk_form(TupleExtension, typ |> Typ.rep_id, [])] @ t2);
  | Parens(t) =>
    let id = typ |> Typ.rep_id;
    let+ t = go(t);
    wrap(typ, [mk_form(Parens, id, [t])]);
  | Projector({ kind, model }, t) =>
    let id = typ |> Typ.rep_id;
    let+ inner_seg = go(t);
    let syntax = Segment.parenthesize(inner_seg);
    wrap(
      typ,
      [Piece.Projector(ProjectorCore.mk(~id, kind, syntax, model))],
    );
  | Rec(tp, t) =>
    let id = typ |> Typ.rep_id;
    let+ tp = tpat_to_pretty(~settings: Settings.t, tp)
    and+ t = go(t);
    wrap(typ, [mk_form(Rec, id, [tp])] @ t);
  | Poly(tp, t) =>
    let id = {
      let id = typ |> Typ.rep_id;
      ImplicitQuantification.is_implicit_tpat(tp) && !Id.is_implicit(id)
        ? Id.derive_implicit(~salt="implicit-poly", TPat.rep_id(tp)) : id;
    };
    let+ tp = tpat_to_pretty(~settings: Settings.t, tp)
    and+ t = go(t);
    wrap(typ, [mk_form(Poly, id, [tp])] @ t);
  | ProofOf(e) =>
    let id = typ |> Typ.rep_id;
    let+ e = exp_to_pretty(~settings, e);
    wrap(typ, [mk_form(ProofOf, id, [e])]);
  | Arrow(t1, t2) =>
    let id = typ |> Typ.rep_id;
    let+ t1 = go(t1)
    and+ t2 = go(t2);
    wrap(typ, t1 @ [mk_form(TypeArrow, id, [])] @ t2);
  | TypAbs(tp, t) =>
    let id = typ |> Typ.rep_id;
    let+ tp = tpat_to_pretty(~settings: Settings.t, tp)
    and+ t = go(t);
    wrap(typ, [mk_form(TypAbs, id, [tp])] @ t);
  | TypParamAp(t1, t2) =>
    let id = typ |> Typ.rep_id;
    let+ t1 = go(t1)
    and+ t2 = go(t2);
    wrap(typ, t1 @ [mk_form(Ap, id, [t2])]);
  | TypTuple([]) => wrap(typ, [])
  | TypTuple([t, ...ts]) =>
    /* The bare argument list of `T(a, b)`: its parens are the enclosing
       application's. */
    let+ t = go(t)
    and+ ts = ts |> List.map(~f=go) |> all;
    wrap(
      typ,
      t
      @ List.concat(
          List.map2_exn(
            IdTagged.ids(typ) |> PadIds.pad_ids(List.length(ts)),
            ts,
            ~f=(id, t) =>
            [mk_form(Comma, id, [])] @ t
          ),
        ),
    );
  | Sum([]) =>
    wrap(
      typ,
      text_to_pretty(typ |> Typ.rep_id, Sort.Typ, BaseAtom.void_token),
    )
  | Sum([t]) =>
    let id = typ |> Typ.rep_id;
    let+ t = go_constructor(t);
    wrap(typ, [mk_form(SumSingle, id, [])] @ t);
  | Sum([t, ...ts]) =>
    let n = PadIds.necessary_ids(typ);
    let has_leading =
      ConstructorMap.has_leading_plus(~ids=IdTagged.ids(typ), [t, ...ts]);
    /* The entries after the first, each behind its plus. Not List.concat,
       which would put no space before a plus. */
    let plus_entries = (ids, ts) =>
      List.fold_right(List.zip_exn(ids, ts), ~init=[], ~f=((id, t), rest) =>
        [mk_form(Plus, id, [])] @ t @ rest
      );
    let+ t = go_constructor(t)
    and+ ts = ts |> List.map(~f=go_constructor) |> all;
    if (has_leading) {
      let ids = IdTagged.ids(typ) |> PadIds.pad_ids(n);
      let id = List.hd_exn(ids);
      let ids = List.tl_exn(ids);
      wrap(typ, [mk_form(SumSingle, id, [])] @ t @ plus_entries(ids, ts));
    } else {
      let ids = IdTagged.ids(typ) |> PadIds.pad_ids(n - 1);
      wrap(typ, t @ plus_entries(ids, ts));
    };
  | Sig([]) =>
    /* Empty sig: {} */
    wrap(
      typ,
      text_to_pretty(typ |> Typ.rep_id, Sort.Typ, Token.empty_module),
    )
  | Sig(items) =>
    /* Non-empty sig: { let x : Int; type T = Bool; ... } */
    let ids =
      IdTagged.ids(typ) |> PadIds.pad_ids(PadIds.necessary_ids(typ));
    let id = List.hd_exn(ids);
    let ids = List.tl_exn(ids);
    let+ items_pretty =
      items |> List.map(~f=sig_to_pretty(~settings)) |> all;
    /* Join items with semicolons and wrap in braces */
    let body =
      switch (items_pretty) {
      | [] => []
      | [first, ...rest] =>
        first
        @ List.concat(
            List.map2_exn(ids, rest, ~f=(semi_id, item) =>
              [mk_form(~sort=Sort.Sig, CellJoin, semi_id, [])] @ item
            ),
          )
      };
    wrap(typ, [mk_form(ModBody, id, [body])]);
  };
}
and tpat_to_pretty = (~settings: Settings.t, tpat: TPat.t): pretty => {
  let wrap = wrap_with_secondary(~secondary=settings.secondary);
  /* Use settings-aware concatenation and form building */
  let (@) = concat_segment(~secondary=settings.secondary);
  switch (tpat |> IdTagged.term_of) {
  | Invalid(t) =>
    wrap(tpat, invalid_to_pretty(tpat |> TPat.rep_id, Sort.TPat, t))
  | EmptyHole =>
    let id = tpat |> TPat.rep_id;
    let seg =
      switch (hole_lexeme(tpat.annotation)) {
      | Some(tok) => text_to_pretty(id, Sort.TPat, tok)
      | None when settings.hole_tiles => text_to_pretty(id, Sort.TPat, "?")
      | None => p_just([Grout(Grout.mk(~id, Convex))])
      };
    wrap(tpat, seg);
  | MultiHole([x]) when Option.is_some(op_lexeme(tpat.annotation)) =>
    /* Stranded prefix op (see MakeTerm's Pre captures) */
    let op = Option.value_exn(op_lexeme(tpat.annotation));
    let+ x = any_to_pretty(~settings, x);
    wrap(tpat, [pre_op_tile(tpat |> TPat.rep_id, Sort.TPat, op), ...x]);
  | MultiHole([l, r]) when Option.is_some(op_lexeme(tpat.annotation)) =>
    /* Unknown infix operator in type-pattern position (see MakeTerm's
       tpat Bin fallthrough) */
    let op = Option.value_exn(op_lexeme(tpat.annotation));
    let id = tpat |> TPat.rep_id;
    let+ l = any_to_pretty(~settings, l)
    and+ r = any_to_pretty(~settings, r);
    wrap(tpat, l @ [op_tile(id, Sort.TPat, op)] @ r);
  | MultiHole(xs) =>
    let+ xs = xs |> List.map(~f=any_to_pretty(~settings: Settings.t)) |> all;
    /* Use IDs from the term for grout pieces, like Tuple uses for commas.
       For N elements, we need N-1 grout pieces (one between each pair). */
    let num_grouts = max(0, List.length(xs) - 1);
    let ids = IdTagged.ids(tpat) |> PadIds.pad_ids(num_grouts);
    let seg =
      switch (xs) {
      | [] => []
      | [first, ...rest] =>
        first
        @ List.concat(
            List.map2_exn(ids, rest, ~f=(id, x) =>
              [Grout(Grout.mk(~id, Concave)), ...x]
            ),
          )
      };
    wrap(tpat, seg);
  | Var(v) =>
    wrap(
      tpat,
      text_to_pretty(tpat |> TPat.rep_id, Sort.TPat, TyVar.written(v)),
    )
  | Param(head, params) =>
    let app_id = tpat |> TPat.rep_id;
    let mk_form = mk_form(~secondary=settings.secondary, ~sort=Sort.TPat);
    let+ head = tpat_to_pretty(~settings: Settings.t, head)
    and+ params =
      params |> List.map(~f=tpat_to_pretty(~settings: Settings.t)) |> all;
    let params =
      switch (params) {
      | [] => []
      | [first, ...rest] =>
        first
        @ List.concat(
            List.map2_exn(
              /* the first id is the application's (`app_id`) */
              (
                switch (IdTagged.ids(tpat)) {
                | [_, ...comma_ids] => comma_ids
                | [] => []
                }
              )
              |> PadIds.pad_ids(List.length(rest)),
              rest,
              ~f=(comma_id, param) =>
              [mk_form(Comma, comma_id, [])] @ param
            ),
          )
      };
    wrap(tpat, head @ [mk_form(Ap, app_id, [params])]);
  | Tuple(tps) =>
    /* a binder list `a, b, c` */
    let mk_form = mk_form(~secondary=settings.secondary, ~sort=Sort.TPat);
    let+ tps =
      tps |> List.map(~f=tpat_to_pretty(~settings: Settings.t)) |> all;
    let seg =
      switch (tps) {
      | [] => []
      | [first, ...rest] =>
        first
        @ List.concat(
            List.map2_exn(
              IdTagged.ids(tpat) |> PadIds.pad_ids(List.length(rest)),
              rest,
              ~f=(comma_id, tp) =>
              [mk_form(Comma, comma_id, [])] @ tp
            ),
          )
      };
    wrap(tpat, seg);
  | Parens(inner) =>
    let id = tpat |> TPat.rep_id;
    let mk_form = mk_form(~secondary=settings.secondary, ~sort=Sort.TPat);
    let+ inner = tpat_to_pretty(~settings: Settings.t, inner);
    wrap(tpat, [mk_form(Parens, id, [inner])]);
  };
}
and mod_to_pretty = (~settings: Settings.t, item: Mod.t): pretty => {
  let wrap_item = wrap_with_secondary(~secondary=settings.secondary);
  let mk_form = (~sort=Sort.Mod, fam, id, children) =>
    mk_form(~secondary=settings.secondary, ~sort, fam, id, children);
  switch (item.term) {
  | ModLet(p, e) =>
    let+ p = pat_to_pretty(~settings, p)
    and+ e = exp_to_pretty(~settings, e);
    wrap_item(item, [mk_form(ModLet, item |> Mod.rep_id, [p])] @ e);
  | ModType(tp, t) =>
    let+ tp = tpat_to_pretty(~settings, tp)
    and+ t = typ_to_pretty(~settings, t);
    wrap_item(item, [mk_form(ModType, item |> Mod.rep_id, [tp])] @ t);
  | ModExp(e) =>
    /* No wrap_item: ModExp shares its rep id (hence secondary) with the
       inner exp; see the Module case in exp_to_pretty. */
    exp_to_pretty(~settings, e)
  | ModuleMod(mp, e) =>
    let mp_seg = mpat_to_seg(~settings, mp);
    let+ e = exp_to_pretty(~settings, e);
    wrap_item(
      item,
      [mk_form(ModuleMod, item |> Mod.rep_id, [mp_seg])] @ e,
    );
  | EmptyHole => item_hole_to_pretty(~settings, Sort.Mod, item)
  | Invalid(s) =>
    p_just(
      wrap_item(item, invalid_to_pretty(item |> Mod.rep_id, Sort.Mod, s)),
    )
  | MultiHole(_) =>
    p_just(
      wrap_item(item, text_to_pretty(item |> Mod.rep_id, Sort.Mod, "?")),
    )
  };
}
and sig_to_pretty = (~settings: Settings.t, item: Sig.t): pretty => {
  let (@) = concat_segment(~secondary=settings.secondary);
  let wrap_item = wrap_with_secondary(~secondary=settings.secondary);
  let mk_form = (~sort=Sort.Sig, fam, id, children) =>
    mk_form(~secondary=settings.secondary, ~sort, fam, id, children);
  switch (item.term) {
  | SigLet(p) =>
    let+ p = pat_to_pretty(~settings, p);
    wrap_item(item, [mk_form(SigLet, item |> Sig.rep_id, [])] @ p);
  | SigType(tp, t) =>
    let+ tp = tpat_to_pretty(~settings, tp)
    and+ t = typ_to_pretty(~settings, t);
    wrap_item(item, [mk_form(ModType, item |> Sig.rep_id, [tp])] @ t);
  | SigModule(mp) =>
    p_just(
      wrap_item(
        item,
        [mk_form(SigModule, item |> Sig.rep_id, [])]
        @ mpat_to_seg(~settings, mp),
      ),
    )
  | EmptyHole => item_hole_to_pretty(~settings, Sort.Sig, item)
  | Invalid(s) =>
    p_just(
      wrap_item(item, invalid_to_pretty(item |> Sig.rep_id, Sort.Sig, s)),
    )
  | MultiHole(es) =>
    let+ es = es |> List.map(~f=any_to_pretty(~settings)) |> all;
    wrap_item(item, List.concat(es));
  };
}
and mpat_to_pretty = (~settings: Settings.t, mp: MPat.t): pretty => {
  p_just(mpat_to_seg(~settings, mp));
}
and label_to_seg = (~settings: Settings.t, l: Label.t): Segment.t => {
  let wrap = wrap_with_secondary(~secondary=settings.secondary);
  let id = l |> Label.rep_id;
  let content =
    switch (l.term) {
    /* Abbreviate cut this name: one that is written in code has the backticks
       it needs in its recorded spelling */
    | Label(name)
        when
          l.annotation.lexeme == Some(name)
          && Token.quote_label_when_necessary(name) != name =>
      var_to_pretty(id, Sort.Label, name)
    | Label(name) =>
      label_to_pretty(
        ~label_format=settings.label_format,
        ~label_only_position=true,
        ~lexeme=settings.use_literal_lexemes ? l.annotation.lexeme : None,
        Sort.Label,
        name,
        id,
      )
    | ExplicitNonlabel => text_to_pretty(id, Sort.Label, Token.wild)
    | Invalid(t) => invalid_to_pretty(id, Sort.Label, t)
    | EmptyHole =>
      switch (hole_lexeme(l.annotation)) {
      | Some(tok) => text_to_pretty(id, Sort.Label, tok)
      | None =>
        settings.hole_tiles
          ? text_to_pretty(id, Sort.Label, "?")
          : p_just([Grout(Grout.mk(~id, Convex))])
      }
    /* as an expression's MultiHole: concave grout between the terms, on
       the label's own ids */
    | MultiHole(kids) =>
      let kids = List.map(~f=any_to_pretty(~settings), kids);
      let ids =
        Label.ids(l) |> PadIds.pad_ids(max(0, List.length(kids) - 1));
      switch (kids) {
      | [] => []
      | [first, ...rest] =>
        first
        @ List.concat(
            List.map2_exn(ids, rest, ~f=(id, kid) =>
              [Grout(Grout.mk(~id, Concave)), ...kid]
            ),
          )
      };
    };
  wrap(l, content);
}
and any_to_pretty = (~settings: Settings.t, any: Any.t): pretty => {
  switch (any) {
  | Exp(e) => exp_to_pretty(~settings: Settings.t, e)
  | Pat(p) => pat_to_pretty(~settings: Settings.t, p)
  | Typ(t) => typ_to_pretty(~settings: Settings.t, t)
  | TPat(tp) => tpat_to_pretty(~settings: Settings.t, tp)
  | Drv(d) => drv_to_pretty(~settings: Settings.t, d, ~sort=Jdmt)
  | Mod(m) => mod_to_pretty(~settings, m)
  | Sig(s) => sig_to_pretty(~settings, s)
  | MPat(mp) => mpat_to_pretty(~settings, mp)
  | Label(l) => p_just(label_to_seg(~settings, l))
  | Rul(r) => rul_to_pretty(~settings, r)
  | Any(_) =>
    let id = any |> Any.rep_id;
    p_just([Grout(Grout.mk(~id, Convex))]);
  };
}
and rul_to_pretty = (~settings: Settings.t, rul: Rul.t): pretty => {
  let wrap = wrap_with_secondary(~secondary=settings.secondary);
  let (@) = concat_segment(~secondary=settings.secondary);
  let mk_form = mk_form(~secondary=settings.secondary, ~sort=Sort.Rul);
  let rep_id =
    Option.value_or_thunk(List.hd(IdTagged.ids(rul)), ~default=Id.mk);
  switch (rul |> IdTagged.term_of) {
  | Invalid(t) => wrap(rul, invalid_to_pretty(rep_id, Sort.Rul, t))
  | MultiHole(es) =>
    let+ es = es |> List.map(~f=any_to_pretty(~settings)) |> all;
    let num_grouts = max(0, List.length(es) - 1);
    let ids = IdTagged.ids(rul) |> PadIds.pad_ids(num_grouts);
    let seg =
      switch (es) {
      | [] => []
      | [first, ...rest] =>
        first
        @ List.concat(
            List.map2_exn(ids, rest, ~f=(id, e) =>
              [Grout(Grout.mk(~id, Concave)), ...e]
            ),
          )
      };
    wrap(rul, seg);
  | Rules(scrut, rules) =>
    /* A case-less rule chain (scrutinee followed by | p => e clauses),
       reachable as a MultiHole kid */
    let+ scrut = exp_to_pretty(~settings, scrut)
    and+ rs =
      rules
      |> List.map(~f=((p, e)) =>
           (pat_to_pretty(~settings, p), exp_to_pretty(~settings, e))
         )
      |> all;
    let ids = IdTagged.ids(rul) |> PadIds.pad_ids(List.length(rs));
    wrap(
      rul,
      scrut
      @ (
        List.map2_exn(ids, rs, ~f=(id, (p, e)) =>
          [mk_form(Rule, id, [p])] @ e
        )
        |> List.concat
      ),
    );
  };
}
and label_to_pretty =
    (
      ~label_format: Settings.label_format,
      ~label_only_position,
      ~lexeme: option(string)=None,
      sort: Sort.t,
      label: string,
      id: Uuidm.t,
    )
    : pretty => {
  /* A recorded lexeme (the token as typed, e.g. unnecessarily-backticked
     `a`) wins when it still denotes this label */
  let lexeme =
    switch (lexeme) {
    | Some(l)
        when
          Token.is_quoted_label(l)
          && (
            Token.strip_quotes(~quote=Token.label_delim, l) == label
            || l == label
          ) =>
      Some(l)
    | _ => None
    };
  text_to_pretty(
    id,
    sort,
    switch (lexeme) {
    | Some(l) => l
    | None =>
      if (label_only_position) {
        switch (label_format) {
        | QuoteWhenNecessary => Token.quote_label_when_necessary(label)
        | AlwaysQuote => Token.label_quote(label)
        };
      } else {
        label;
      }
    },
  );
};

/* === Shard-provenance stripping (canonical-completion roundtrip) ===
   Terms parsed from canonically completed segments record, per completed
   tile, the shard indices physically present in the visible segment
   (IdTag.incomplete). Printing emits complete tiles; this pass truncates
   them back to their original shards, splicing the dropped shards'
   children into the parent segment (no regrout here — consumers parse
   or measure the result, re-deriving grout). Applies in all print
   modes: the completion is a semantic device, not user-typed syntax.
   Limitations: masks on Drv terms are not collected (drv has its own
   traversal machinery), and projector-internal syntax is left alone. */

let collect_shard_masks =
    (any: Any.t): Id.Map.t(IdTagged.IdTag.incomplete_mask) => {
  let acc = ref(Id.Map.empty);
  let record = (ann: IdTagged.IdTag.t) =>
    List.iter(
      ~f=((id, mask)) => acc := Id.Map.set(acc^, ~key=id, ~data=mask),
      ann.incomplete,
    );
  let f = (continue, t: IdTagged.t(_)) => {
    record(t.annotation);
    continue(t);
  };
  let _ =
    Any.map_term(
      ~f_exp=f,
      ~f_pat=f,
      /* A list or cast holds a whole type, one object at many of them. */
      ~f_typ=TypWalk.once_in_term(f),
      ~f_tpat=f,
      ~f_rul=f,
      ~f_mod=f,
      ~f_sig=f,
      ~f_mpat=f,
      ~f_label=f,
      any,
    );
  acc^;
};

let rec strip_synthesized_shards =
        (masks: Id.Map.t(IdTagged.IdTag.incomplete_mask), seg: Segment.t)
        : Segment.t =>
  seg
  |> List.concat_map(~f=(p: Piece.t) =>
       switch (p) {
       | Tile(t) =>
         let children =
           List.map(~f=strip_synthesized_shards(masks), t.children);
         let rec is_subsequence = (xs: list(int), ys: list(int)) =>
           switch (xs, ys) {
           | ([], _) => true
           | (_, []) => false
           | ([x, ...xs'], [y, ...ys']) =>
             x == y ? is_subsequence(xs', ys') : is_subsequence(xs, ys')
           };
         switch (Id.Map.find(masks, t.id)) {
         | Some({ present: [], _ }) =>
           /* Fully synthetic tile (e.g. the case/end wrapped around an
              orphaned rule chain): drop it, splice out all children */
           List.concat(children)
         | Some({ present: orig, prefixes })
             when orig != t.shards && is_subsequence(orig, t.shards) =>
           /* General mask (prefix = trailing completion, suffix = leading,
              subsequence = middle): keep the originally-present shards.
              The printed tile is complete, so child i sits between shards
              i and i+1 (shard j sits between children j-1 and j); children
              between consecutive kept shards merge into the truncated
              tile's child slots, and children outside the kept span splice
              out on the matching side. A dropped shard recorded as
              PARTIALLY TYPED re-emits its original prefix token at its
              boundary (`i` where the completed `in` sat). Plain list ops
              throughout — the file-level @ is AutoFormat concat, which
              would insert heuristic spaces. */
           let tok = (j: int): list(Piece.t) =>
             switch (
               List.find(
                 ~f=(sp: IdTagged.IdTag.shard_prefix) => sp.shard == j,
                 prefixes,
               )
             ) {
             | None => []
             | Some(sp) =>
               [
                 Piece.Tile({
                   id: sp.token_id,
                   form:
                     Form.TokInfix(
                       String.sub(Tile.token(t, j), ~pos=0, ~len=sp.len),
                     ),
                   sort: Sort.Exp,
                   shards: [0],
                   children: [],
                 }),
               ]
               @ (
                 switch (sp.debris) {
                 | Some(id) => [Piece.Grout(Grout.mk(~id, Concave))]
                 | None => []
                 }
               )
             };
           let child = i => List.nth_exn(children, i);
           /* children a..b-1 with prefix tokens at interior dropped-
              shard boundaries; ~end_tok also emits the token for
              shard b (used past the last kept shard) */
           let span = (~end_tok, a: int, b: int): list(Piece.t) =>
             List.init(b - a, ~f=k => a + k)
             |> List.concat_map(~f=i =>
                  child(i) @ (i + 1 < b || end_tok ? tok(i + 1) : [])
                );
           let first = List.hd_exn(orig);
           let last = List.last_exn(orig);
           let before =
             List.range(0, first)
             |> List.concat_map(~f=i => tok(i) @ child(i));
           let after = span(~end_tok=true, last, List.length(children));
           let rec kept_slots = m =>
             switch (m) {
             | [a, b, ...rest] => [
                 span(~end_tok=false, a, b),
                 ...kept_slots([b, ...rest]),
               ]
             | _ => []
             };
           List.concat([
             before,
             [
               Piece.Tile({
                 ...t,
                 shards: orig,
                 children: kept_slots(orig),
               }),
             ],
             after,
           ]);
         | _ => [
             Piece.Tile({
               ...t,
               children,
             }),
           ]
         };
       | p => [p]
       }
     );

let strip_if_incomplete = (any: Any.t, seg: Segment.t): Segment.t => {
  let masks = collect_shard_masks(any);
  Id.Map.is_empty(masks) ? seg : seg |> strip_synthesized_shards(masks);
};

/* Display segments must never contain two tile pieces claiming the same
   (id, shard): Segment.reassemble (run by PrettySegment.format during
   drawer layout, and by editor init on result views) groups tile pieces
   BY ID, and duplicated complete tiles make it die with
   "Tile.reassemble: out-of-order shards [0,1,2,0,1,2,...]" — the study
   tile-shard crash ("Exception during Calculate"; see
   test/Test_ShardCrashRepro.re and the study's bug dossier).

   Printed VALUES can legitimately embed the same source subterm more than
   once (shared substructure in captured probe samples, stale worker
   results displayed against a newer program, adoption/absorption paths —
   cf. the pad_ids HACK note above, which only de-dupes ids WITHIN one
   term's id list, not across sibling subterms). The printer is not the
   place to enforce evaluator invariants: after printing, freshen every
   tile whose (id, shard) was already emitted, keeping the FIRST
   occurrence's id so sample→source linking still works.

   Keying on (id, shard) repeats — not bare id repeats — means a logical
   tile legitimately split across pieces (distinct shard indices) is never
   touched; only true duplicates are freshened. */
let uniquify_repeated_tiles = (seg: Segment.t): Segment.t => {
  let seen: Hash_set.t((Id.t, int)) = Hash_set.Poly.create();
  let rec go_seg = (seg: Segment.t): Segment.t => List.map(~f=go_piece, seg)
  and go_piece = (p: Piece.t): Piece.t =>
    switch (p) {
    | Tile(t) =>
      let dup =
        List.exists(~f=i => Hash_set.mem(seen, (t.id, i)), t.shards);
      let id = dup ? Id.is_implicit(t.id) ? Id.mk_implicit() : Id.mk() : t.id;
      List.iter(~f=i => Hash_set.add(seen, (id, i)), t.shards);
      Tile({
        ...t,
        id,
        children: List.map(~f=go_seg, t.children),
      });
    | Projector(pr) =>
      Projector({
        ...pr,
        syntax: go_piece(pr.syntax),
      })
    | Grout(_)
    | Secondary(_) => p
    };
  go_seg(seg);
};

let any_to_segment =
    (~already_paren=false, ~settings: Settings.t, any: Any.t): Segment.t => {
  /* Remove transparent wrappers before deciding precedence, so the
     parent sees the child that will actually be printed. */
  let hidden_asc = !settings.show_ascriptions;
  let f_exp = (continue: Exp.t => Exp.t, e: Exp.t) => {
    let e = continue(e);
    switch (e.term) {
    | Closure(_, x)
    | DynamicErrorHole(x, _)
    | Filter(Residue(_), x) => x
    | Filter(Filter(_), x) when !settings.show_filters => x
    | Asc(x, _) when hidden_asc => x
    /* The fixpoint added by elaboration binds the same pattern, possibly
       with a cast inserted by cast_param. Compare before adding parens. */
    | Let(_) when settings.hide_fixpoints => hide_matching_fixpoint(e)
    | Asc(_)
    | Filter(Filter(_), _)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | Constructor(_)
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | Fun(_)
    | TypFun(_)
    | Let(_)
    | Theorem(_)
    | ProofObject(_)
    | Forall(_)
    | FixF(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Parens(_)
    | Projector(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Module(_)
    | ModuleExp(_) => e
    };
  };
  let f_pat = (continue: Pat.t => Pat.t, p: Pat.t) => {
    let p = continue(p);
    switch (p.term) {
    | Asc(x, _) when hidden_asc => x
    /* every other form prints as itself */
    | _ => p
    };
  };
  let any =
    settings.show_implicit_quantifiers
      ? any : ImplicitQuantification.strip_any(any);
  let any =
    /* Cut before anything else goes through the term, as all of that does so
       place by place. */
    (settings.cut_types ? Any.with_types_cut(any) : any)
    |> Any.written_apart
    |> Any.map_term(~f_exp, ~f_pat)
    |> parenthesize_any(
         ~parenthesization=settings.parenthesization,
         ~already_paren,
         ~show_filters=settings.show_filters,
         ~show_ascriptions=settings.show_ascriptions,
       );
  let p = any_to_pretty(~settings, any);
  p
  |> PrettySegment.select
  |> strip_if_incomplete(any)
  |> uniquify_repeated_tiles;
};

let exp_to_segment =
    (~already_paren=false, ~settings: Settings.t, exp: Exp.t): Segment.t =>
  any_to_segment(~already_paren, ~settings, Exp(exp));
