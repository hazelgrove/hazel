open Util;
open PrettySegment;
open Base;
open Poly;
let mk_space = Secondary.mk_space;
let mk_newline = Secondary.mk_newline;
let secondary_text = Secondary.get_string;
let is_linebreak = Secondary.is_linebreak;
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
  | Some(l) when Form.is_op_lexeme(l) => Some(l)
  | _ => None
  };

/* The form and sort of the tile an operator hole's lexeme prints as,
   mirroring insertion molding: a defined token stranded in an
   unparseable position keeps its defined mold (the : of `? : ? t ?`
   keeps Cast's mold). Insertion-time sort context is unrecorded, so
   approximate: the host sort, then Exp, then the caller's fallback for
   a token no form has. Residual sort drift is absorbed by
   equiv_mod_grout(~mold_sorts=false). */
let op_form_with =
    (~shape_filter, ~fallback: (Form.t, Sort.t), sort, op): (Form.t, Sort.t) => {
  let cands =
    Form.base_candidates([op])
    |> List.filter(~f=((_, m): (Form.t, Mold.t)) => shape_filter(m));
  let at_sort = srt =>
    List.filter(
      ~f=((_, m): (Form.t, Mold.t)) => Sort.equal(m.out, srt),
      cands,
    );
  switch (at_sort(sort), at_sort(Sort.Exp)) {
  | ([(f, m), ..._], _)
  | ([], [(f, m), ..._]) => (f, m.out)
  | ([], []) =>
    /* A stranded item prefix lives on a hole of the expression
       it qualifies. Only the item sort has a mold for it. */
    switch (at_sort(Sort.Mod)) {
    | [(Compound(Private | Readonly) as form, m), ..._] => (form, m.out)
    | _ => fallback
    }
  };
};

/* The fallbacks for an infix operator no form has: an operand-shaped
   keyword prefix gets the concave-grout bin mold of the host sort
   (TokInfix); a truly unknown operator the Any-sorted max-precedence
   one (Tok at Any). */
let infix_op_form = (sort, op): (Form.t, Sort.t) =>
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

let op_tile = (id, sort, op): Piece.t =>
  op_tile_of(id, infix_op_form(sort, op));

let pre_op_tile = (id, sort, op): Piece.t =>
  op_tile_of(id, pre_op_form(sort, op));

/* The precedence of the tile an infix operator prints as (op_tile). */
let operator_precedence = (sort: Sort.t, op: Token.t): Precedence.t => {
  let (form, sort) = infix_op_form(sort, op);
  switch (Form.mold_of(form, sort).nibs) {
  | ({ shape: Concave(p), _ }, _) => p
  /* never an infix operator's: see infix_op_form */
  | ({ shape: Convex, _ }, _) => Precedence.max
  };
};

/* As above, for a prefix operator (pre_op_tile). */
let prefix_operator_precedence = (sort: Sort.t, op: Token.t): Precedence.t => {
  let (form, sort) = pre_op_form(sort, op);
  switch (Form.mold_of(form, sort).nibs) {
  | (_, { shape: Concave(p), _ }) => p
  | (_, { shape: Convex, _ }) => Precedence.max
  };
};

/* The sort at which the reader took a hole's operator, which is that of the
   pieces around it: `? ** Int + a` in a type has an expression's hole with a
   type's `+`, and `rec t -> 1 - 2 + 3` a type's with an expression's. */
let operator_sort = (sort: Sort.t, pieces: list(Any.t)): Sort.t => {
  let all = is_sort => List.for_all(pieces, ~f=is_sort);
  if (all(piece => Option.is_some(Any.is_typ(piece)))) {
    Typ;
  } else if (all(piece => Option.is_some(Any.is_exp(piece)))) {
    Exp;
  } else {
    sort;
  };
};

/* A stranded application keeps its argument in parens, or as a unit
   for an empty argument list (MakeTerm.kids_of_unsorted). */
let is_postfix_piece = (piece: Any.t) =>
  switch (piece) {
  | Exp({ term: Parens(_) | Tuple([]), annotation })
  | Pat({ term: Parens(_) | Tuple([]), annotation })
  | Typ({ term: Parens(_) | Prod([]), annotation })
  | TPat({ term: Parens(_), annotation }) =>
    IdTagged.IdTag.is_hole_parens(annotation)
  /* No other piece can stand for postfix parentheses. */
  | _ => false
  };

let is_hole_application = pieces =>
  switch (pieces) {
  | [_, arg] => is_postfix_piece(arg)
  | _ => false
  };

/* Whether a hole's operator is an expression's also between types: it ends a
   type before it (`x:a == y`). */
let operator_ends_type = (ann: IdTagged.IdTag.t): bool =>
  Option.exists(op_lexeme(ann), ~f=op =>
    Sort.equal(snd(infix_op_form(Sort.Typ, op)), Sort.Exp)
  );

/* Whether a hole's pieces would be items of their own in a module or a
   signature: those with a `;` or only grout between them. */
let reads_as_items = (ann: IdTagged.IdTag.t, pieces: list(Any.t)): bool =>
  List.length(pieces) > 1
  && (
    switch (op_lexeme(ann)) {
    | Some(op) => String.equal(op, ";")
    | None => !is_hole_application(pieces)
    }
  );

/* The precedence of what joins a hole's pieces: a postfix `(…)`, the operator
   its lexeme prints as, or grout. */
let hole_precedence =
    (sort: Sort.t, ann: IdTagged.IdTag.t, pieces: list(Any.t)): Precedence.t =>
  switch (op_lexeme(ann), pieces) {
  | (_, [_, Typ(_)]) when is_hole_application(pieces) => Precedence.type_sum_ap
  | _ when is_hole_application(pieces) => Precedence.ap
  | (Some(op), [_]) =>
    prefix_operator_precedence(operator_sort(sort, pieces), op)
  | (Some(op), _) => operator_precedence(operator_sort(sort, pieces), op)
  | (None, _) => Precedence.concave_grout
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

/* The loosest operator a text leaves open on each side, which an operator
   beside it competes with for the operand between them. None where nothing is
   open: at an atom or a delimiter, before a prefix (`fun x -> …`) and after a
   postfix (`f(…)`). */
/* Inspect only the edge a neighbour needs. The last operand also
   determines whether more text would be taken into an ascription. */
type ending =
  | InType
  | ClosingAngle
  | OtherEnd;
type sides = {
  open_at: Direction.t => option(Precedence.t),
  last_token: unit => ending,
};
let closed = {
  open_at: _ => None,
  last_token: () => OtherEnd,
};
let infix = p => {
  ...closed,
  open_at: _ => Some(p),
};
let prefix = p => {
  ...closed,
  open_at:
    fun
    | Left => None
    | Right => Some(p),
};
let postfix = p => {
  ...closed,
  open_at:
    fun
    | Left => Some(p)
    | Right => None,
};
let holes_searched = ref(0);
let looser = (a: option(Precedence.t), b: option(Precedence.t)) =>
  Option.merge(a, b, ~f=Int.max);

/* How often a type was searched for what its end leaves open (before_type), for
   the test that a chain of arrows prints in linear time. */
let types_searched = ref(0);

/* Use Precedence.re to work out where your construct goes here. Read off terms
   that have their parens already: whatever is left bare inside one binds at
   least as tightly as its own operator, except in a hole. */
let rec sides = (piece: Any.t): sides => {
  let ending = (last: Any.t, edges) => {
    ...edges,
    last_token: () =>
      switch (last) {
      | Typ(_) => InType
      | _ => sides(last).last_token()
      },
  };
  switch (piece) {
  /* A negative literal groups as a negation in either sort: `(-5)(x)`,
     `fun (-5)(x) -> 1`. At zero only the retained spelling carries the minus. */
  | Exp({ term: Atom(a), _ })
  | Pat({ term: Atom(a), _ }) when Atom.is_negative(a) =>
    prefix(Precedence.neg)
  | Exp({ term: Atom(Int(n)), annotation })
  | Pat({ term: Atom(Int(n)), annotation })
      when
        Option.exists(annotation.lexeme, ~f=String.is_prefix(~prefix="-"))
        && Bigint.(n == zero) =>
    prefix(Precedence.neg)
  | Exp(e) =>
    switch (e.term) {
    // Forms which we are about to strip, so we just look inside
    | Closure(_, e)
    | DynamicErrorHole(e, _) => sides(Exp(e))

    | BinOp(op, _, r) => ending(Exp(r), infix(Precedence.of_bin_op(op)))
    | Cons(_, r, _) => ending(Exp(r), infix(Precedence.cons))
    | ListConcat(_, r, _) => ending(Exp(r), infix(Precedence.concat))
    | TupleExtension(_, r) => ending(Exp(r), infix(Precedence.plus))
    /* A malformed field can be a whole expression. Its body would
       take a following comma in `[x.eval y in z, ()]`. */
    | Dot(_, { term: MultiHole(_), _ } as label) =>
      before_operand(Precedence.dot, Label(label))
    | Dot(_) => infix(Precedence.dot)
    | Asc(_, t) => ending(Typ(t), before_type(Precedence.asc, t))
    | Seq(_, r) => ending(Exp(r), infix(Precedence.semi))
    | Ap(Reverse, r, _) => ending(Exp(r), infix(Precedence.eqs))
    | Tuple([]) => closed
    | Tuple(es) =>
      ending(
        Exp(TupleEntry.value(List.last_exn(es))),
        infix(List.length(es) == 1 ? Precedence.lab : Precedence.comma),
      )
    | TypAp(_) => {
        ...postfix(Precedence.ap),
        last_token: () => ClosingAngle,
      }
    | Ap(Forward, _, _)
    | DeferredAp(_) => postfix(Precedence.ap)

    | UnOp(Bool(Not), r) => ending(Exp(r), prefix(Precedence.not_))
    | UnOp(Int(Minus) | Nat(Minus) | Float(Minus) | SInt(Minus), r) =>
      ending(Exp(r), prefix(Precedence.neg))
    | If(_, _, r) => ending(Exp(r), prefix(Precedence.if_))
    | Fun(_, r, _, _)
    | TypFun(_, r, _)
    | FixF(_, r, _)
    | Forall(_, r) => ending(Exp(r), prefix(Precedence.fun_))
    | Filter(_, r)
    | TyAlias(_, _, r)
    | Use(_, r)
    | Let(_, _, r)
    | Theorem(_, _, r)
    | ModuleExp(_, _, r) => ending(Exp(r), prefix(Precedence.let_))

    // Indivisible, or already surrounded
    | Atom(_)
    | Var(_)
    | Invalid(_)
    | DrvQuote(_)
    | EmptyHole
    | Deferral(_)
    | BuiltinFun(_)
    | Undefined
    | LabelLit(_)
    | Constructor(_)
    | LivelitName(_)
    | Parens(_)
    | Projector(_)
    | ListLit(_)
    | Test(_)
    | HintedTest(_)
    | ProofObject(_)
    | Module(_)
    | Match(_) => closed

    | MultiHole(pieces) => hole_sides(Sort.Exp, e.annotation, pieces)
    }
  | Pat(p) =>
    switch (p.term) {
    | Cons(_, r) => ending(Pat(r), infix(Precedence.cons))
    | Asc(_, t) => ending(Typ(t), before_type(Precedence.asc, t))
    | Tuple([]) => closed
    | Tuple(ps) =>
      ending(
        Pat(TupleEntry.value(List.last_exn(ps))),
        infix(List.length(ps) == 1 ? Precedence.lab : Precedence.comma),
      )
    | TypeParams(_) => {
        ...postfix(Precedence.ap),
        last_token: () => ClosingAngle,
      }
    | Ap(_) => postfix(Precedence.ap)
    | Atom(_)
    | EmptyHole
    | Wild
    | Invalid(_)
    | Var(_)
    | Constructor(_)
    | LabelLit(_)
    | ListLit(_)
    | Parens(_)
    | Projector(_) => closed
    | MultiHole(pieces) => hole_sides(Sort.Pat, p.annotation, pieces)
    }
  | Typ(t) =>
    switch (t.term) {
    | ProdProjection(_) => infix(Precedence.type_dot)
    | ProdExtension(_, t) => before_type(Precedence.ap, t)
    | Prod([]) => closed
    | Prod([_]) => infix(Precedence.lab)
    | Prod(_) => infix(Precedence.comma)
    | Arrow(_, t) => before_type(Precedence.type_arrow, t)
    | Sum([]) => closed // the atomic token Void
    | Sum(variants)
        when ConstructorMap.has_leading_plus(~ids=t.annotation.ids, variants) =>
      prefix(Precedence.or_)
    | Sum(_) => infix(Precedence.type_plus)
    | TypTuple([]) => closed
    | TypTuple(_) => infix(Precedence.comma)
    | Path(Instantiate(_)) => {
        ...postfix(Precedence.type_sum_ap),
        last_token: () => ClosingAngle,
      }
    | Path(Narrow(_, t)) => before_type(Precedence.asc, t)
    | Path(Literal(_)) => closed
    | TypParamAp(_) => postfix(Precedence.type_sum_ap)
    | Rec(_)
    | Poly(_)
    | TypAbs(_) => prefix(Precedence.fun_)
    | Unknown(Hole(Invalid(_) | EmptyHole) | Internal | SynSwitch)
    | Deferral
    | TypeMember(_)
    | Var(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Parens(_)
    | Projector(_)
    | ProofOf(_)
    | List(_)
    | Sig(_) => closed
    | Unknown(Hole(MultiHole(pieces))) =>
      hole_sides(Sort.Typ, t.annotation, pieces)
    }
  | TPat(tp) =>
    switch (tp.term) {
    | Param(_) => postfix(Precedence.ap)
    | Tuple(_) => infix(Precedence.comma)
    | Parens(_)
    | Var(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole([]) => closed
    /* prints in parens: see tpat_to_pretty */
    | MultiHole([_]) when Option.is_none(op_lexeme(tp.annotation)) => closed
    | MultiHole(pieces) => hole_sides(Sort.TPat, tp.annotation, pieces)
    }
  | Label(l) =>
    switch (l.term) {
    | Label(_)
    | ExplicitNonlabel
    | Invalid(_)
    | EmptyHole => closed
    | MultiHole(pieces) => hole_sides(Sort.Label, l.annotation, pieces)
    }
  /* Sorts this pass keeps no precedence for, so their operands are left as is */
  | Rul(_)
  | Drv(_)
  | Mod(_)
  | Sig(_)
  | MPat(_)
  | Any(_) => closed
  };
}
/* An ascription, extension, arrow or projection can leave a looser
   operator open inside the operand on its right. */
and before_type = (operator, t) => before_operand(operator, Typ(t))
and before_operand = (operator: Precedence.t, operand: Any.t): sides => {
  ...closed,
  open_at:
    fun
    | Left => Some(operator)
    | Right => {
        switch (operand) {
        | Typ(_) => incr(types_searched)
        | _ => ()
        };
        looser(Some(operator), sides(operand).open_at(Right));
      },
}
/* On either side a hole's outer piece may leave a looser operator open than its
   own: a prefix form takes in what comes after, a postfix form what comes
   before. */
and hole_sides =
    (sort: Sort.t, ann: IdTagged.IdTag.t, pieces: list(Any.t)): sides => {
  incr(holes_searched);
  let own = Some(hole_precedence(sort, ann, pieces));
  let last = lazy(sides(List.last_exn(pieces)));
  let open_at = (side: Direction.t) =>
    switch (op_lexeme(ann), pieces, side) {
    | (_, [], _) => None
    | (None, [piece], _) => sides(piece).open_at(side)
    | (Some(_), [_], Left) => None
    | (_, [first, ..._], Left) => looser(own, sides(first).open_at(Left))
    | (_, _, Right) when is_hole_application(pieces) => None
    | (_, [_, ..._], Right) =>
      looser(own, Lazy.force(last).open_at(Right))
    };
  let last_token = () =>
    switch (sort, List.last(pieces)) {
    | (Exp | Pat, Some(Typ(_))) => InType
    | (Exp | Pat, Some(Exp(_) | Pat(_))) => Lazy.force(last).last_token()
    | _ => OtherEnd
    };
  {
    open_at,
    last_token,
  };
};

/* The loosest operator open on either side. */
let external_precedence = (piece: Any.t): Precedence.t => {
  let open_at = sides(piece).open_at;
  Option.value(
    looser(open_at(Left), open_at(Right)),
    ~default=Precedence.max,
  );
};
/* As an operand every sum takes parens: Menhir reads none bare. So does a
   binder in a tuple, for whoever reads it: `((poly t -> t), Int)`. */
let external_precedence_typ = (typ: Typ.t): Precedence.t =>
  switch (typ.term) {
  | Sum([_, ..._]) => Precedence.min
  | Rec(_)
  | Poly(_)
  | TypAbs(_) => Precedence.let_
  /* the table has the others */
  | _ => external_precedence(Typ(typ))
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
    external_precedence(Exp(exp)) >= internal_precedence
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
    external_precedence(Exp(exp)) > internal_precedence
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
    external_precedence(Pat(pat)) >= internal_precedence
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
    external_precedence(Pat(pat)) > internal_precedence
      ? Pat.fresh(Parens(pat)) : pat
  };

/* A function's parameter. One ascribed a type that would take in the function's
   arrow gets parens, `fun (x : fun y -> y) -> x`. */
let paren_param =
    (~parenthesization: Settings.parenthesization, pat: Pat.t): Pat.t =>
  switch (parenthesization, pat.term) {
  | (Defensive, Asc(_, t))
      when
        Option.exists(sides(Typ(t)).open_at(Right), ~f=p =>
          p > Precedence.asc
        ) =>
    Pat.fresh(Parens(pat))
  /* no other pattern ends in a type of its own */
  | _ => pat
  };

/* Whether a type that ends an ascription has terms that parentheses around it
   would make types: an operator that is an expression's only ends the type
   before it, but a binder takes it in, so `1 : rec t -> t + Int` has two
   expressions after the `->`. Outside a binder that is so where the `:` cannot
   take the hole's first piece from it: `x : Int !: 1`, `1 : fun x -> 1`. */
let rec holds_terms = (~in_binder=false, typ: Typ.t): bool => {
  let go = holds_terms(~in_binder);
  switch (typ.term) {
  | Unknown(Hole(MultiHole(pieces))) =>
    (
      in_binder
      || !operator_ends_type(typ.annotation)
      && Option.for_all(sides(Typ(typ)).open_at(Left), ~f=p =>
           p < Precedence.asc
         )
    )
    && List.exists(pieces, ~f=piece =>
         switch (piece) {
         /* an operand not yet typed (`1 : !!! Int`), of any sort */
         | Exp({ term: EmptyHole, _ }) => false
         | Exp(_)
         | Pat(_) => true
         | Typ(t) => go(t)
         | TPat(_)
         | Rul(_)
         | Drv(_)
         | Mod(_)
         | Sig(_)
         | MPat(_)
         | Label(_)
         | Any(_) => false
         }
       )
  | Rec(_, t)
  | Poly(_, t)
  | TypAbs(_, t) => holds_terms(~in_binder=true, t)
  /* a label's own pieces are no ascribed type's */
  | ProdProjection(t, _) => go(t)
  /* the arguments are in parentheses */
  | Path(Instantiate(t, _))
  | TypParamAp(t, _) => go(t)
  | Path(Narrow(_)) => true
  | Path(Literal(_)) => false
  | Arrow(l, r)
  | ProdExtension(l, r) => go(l) || go(r)
  | Prod(ts) => List.exists(ts, ~f=t => go(TupleEntry.value(t)))
  /* A sum's entries print as they are. */
  | Sum(_)
  | Unknown(Hole(Invalid(_) | EmptyHole) | Internal | SynSwitch)
  | TypeMember(_)
  | Var(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Deferral
  /* What is in brackets is a type's. */
  | Parens(_)
  | TypTuple(_)
  | Projector(_)
  | ProofOf(_)
  | List(_)
  | Sig(_) => false
  };
};

/* [is_last]: whether the type can be the last of an ascription (holds_terms) */
let paren_typ_at =
    (
      ~parenthesization: Settings.parenthesization,
      ~is_last=false,
      internal_precedence: Precedence.t,
      typ: Typ.t,
    )
    : Typ.t =>
  switch (parenthesization) {
  | Structural => typ
  | Defensive =>
    external_precedence_typ(typ) >= internal_precedence
    && !(is_last && holds_terms(typ))
      ? Typ.fresh(Parens(typ)) : typ
  };

/* The type of a `type` item. No delimiter ends it, so `{ type t = (a  b) }`
   keeps its parens. */
let paren_item_typ =
    (~parenthesization: Settings.parenthesization, typ: Typ.t) =>
  switch (parenthesization, typ.term) {
  | (Defensive, Unknown(Hole(MultiHole(pieces))))
      when reads_as_items(typ.annotation, pieces) =>
    Typ.fresh(Parens(typ))
  /* The item's own `+`s: nothing beside them could take one. */
  | (_, Sum(_)) => typ
  /* what `paren_typ_at` does at any place that is a type's own */
  | _ => paren_typ_at(~parenthesization, Precedence.min, typ)
  };

let paren_typ_assoc_at =
    (
      ~parenthesization: Settings.parenthesization,
      ~is_last=false,
      internal_precedence: Precedence.t,
      typ: Typ.t,
    )
    : Typ.t =>
  switch (parenthesization) {
  | Structural => typ
  | Defensive =>
    external_precedence_typ(typ) > internal_precedence
    && !(is_last && holds_terms(typ))
      ? Typ.fresh(Parens(typ)) : typ
  };

/* Whether a piece reads the same bare after one that ends in a type.
   A following expression can start with syntax molded as a type.
   In `x:a b(c) + 1` the left operand of `+` still holds the type pieces
   of `b(c)`. Closing the ascription would make them expressions. */
let rec starts_in_type = (piece: Any.t): bool =>
  switch (piece) {
  | Typ(_) => true
  | Exp(e) =>
    switch (e.term) {
    | BinOp(_, l, _)
    | Cons(l, _, _)
    | ListConcat(l, _, _)
    | TupleExtension(l, _)
    | Dot(l, _)
    | Asc(l, _)
    | Ap(Forward, l, _)
    | Ap(Reverse, _, l)
    | TypAp(l, _)
    | DeferredAp(l, _)
    | Seq(l, _) => starts_in_type(Exp(l))
    | MultiHole([first, ..._]) => starts_in_type(first)
    /* A list molded at type sort keeps its body as a single type
       inside an expression hole (MakeTerm.exp_term). */
    | ListLit(([{ term: MultiHole([Typ(_)]), _ }], _)) => true
    /* A literal is no type, so it reads the same after one (`x:Int  2`). */
    | Atom(Int(_) | SInt(_) | Nat(_) | Float(_) | String(_)) =>
      external_precedence(Exp(e)) == Precedence.max
    /* Nor do these start with anything a type could go on with. */
    | Atom(Bool(_))
    | Undefined
    | LivelitName(_)
    | DrvQuote(_)
    | ProofObject(_)
    | Test(_)
    | HintedTest(_)
    | Match(_)
    | If(_)
    | Fun(_)
    | TypFun(_)
    | FixF(_)
    | Let(_)
    | Theorem(_)
    | Forall(_)
    | TyAlias(_)
    | Use(_)
    | Filter(_)
    | ModuleExp(_) => true
    | MultiHole([])
    | ListLit(_)
    | Invalid(_)
    | EmptyHole
    | Deferral(_)
    | Constructor(_)
    | LabelLit(_)
    | Var(_)
    | Parens(_)
    | Projector(_)
    | BuiltinFun(_)
    | Module(_)
    | UnOp(_)
    | Tuple(_)
    | DynamicErrorHole(_)
    | Closure(_) => false
    }
  | Label({ term: MultiHole([first, ..._]), _ }) => starts_in_type(first)
  | Label({
      term:
        MultiHole([]) | Label(_) | ExplicitNonlabel | Invalid(_) | EmptyHole,
      _,
    })
  | Pat(_)
  | TPat(_)
  | Rul(_)
  | Drv(_)
  | Mod(_)
  | Sig(_)
  | MPat(_)
  | Any(_) => false
  };

/* Parens around a piece, whatever binds in it. A type binder's are a hole
   around it (see tpat_to_pretty). Sorts without parens stay as they are. */
let enclose = (piece: Any.t): Any.t =>
  switch (piece) {
  | Exp(e) => Exp(Exp.fresh(Parens(e)))
  | Pat(p) => Pat(Pat.fresh(Parens(p)))
  | Typ(t) => Typ(Typ.fresh(Parens(t)))
  | TPat(t) => TPat(TPat.fresh(MultiHole([TPat(t)])))
  | Rul(_)
  | Drv(_)
  | Mod(_)
  | Sig(_)
  | MPat(_)
  | Label(_)
  | Any(_) => piece
  };

/* A hole's pieces are operands of the operator printed between them. One takes
   parens where it leaves an operator open that binds looser than the one beside
   it, or as tightly on the side the two don't associate to. Any other reads the
   same bare, and has to stay bare: parens after grout would read as a call
   (`x  a  fun y -> y`), and what is in them reads at the sort around the hole,
   where the piece did not (`y !!! z` in `fun x !!! y !!! z -> 1` is an
   expression, `(y !!! z)` a pattern). */
let paren_juxtaposed =
    (
      ~parenthesization: Settings.parenthesization,
      ~sort: Sort.t,
      ann: IdTagged.IdTag.t,
      pieces: list(Any.t),
    )
    : list(Any.t) => {
  let operator = hole_precedence(sort, ann, pieces);
  let reads_bare = (side: Direction.t, open_: option(Precedence.t)) =>
    switch (side, open_) {
    | (_, None) => true
    | (Right, Some(p)) =>
      Precedence.right_takes_operand(~left=operator, ~right=p)
    | (Left, Some(p)) =>
      !Precedence.right_takes_operand(~left=p, ~right=operator)
    };
  let after_operator = i =>
    i > 0 || List.length(pieces) == 1 && Option.is_some(op_lexeme(ann));
  let last = List.length(pieces) - 1;
  let operand = (i, piece) => {
    let edges = sides(piece);
    let open_at = edges.open_at;
    (!after_operator(i) || reads_bare(Right, open_at(Left)))
    && (i == last || reads_bare(Left, open_at(Right)))
      ? (piece, edges) : (enclose(piece), closed);
  };
  /* Parens after grout read as a call, so without an operator only the first
     piece can take them. */
  let can_enclose = i => i == 0 || Option.is_some(op_lexeme(ann));
  let rec close_types = (i, pieces) =>
    switch (pieces) {
    /* A piece ending in a type would take in the pieces after it
       (`x:[Bool]  [1, 2]` reads `[1, 2]` into the type). A type is a piece of a
       term's hole only where it follows a type (the `y` of
       `fun x : Int  y -> 1`): parens would give it a term to follow. */
    | [(piece, edges), (next, _) as pair, ...rest] => [
        can_enclose(i)
        && edges.last_token() == InType
        && !starts_in_type(next)
          ? enclose(piece) : piece,
        ...close_types(i + 1, [pair, ...rest]),
      ]
    | [(piece, _)] => [piece]
    | [] => []
    };
  switch (parenthesization) {
  | Structural => pieces
  | Defensive =>
    let pieces = List.mapi(pieces, ~f=operand);
    /* In a type binder a `:` is no ascription, and no type goes on after it. */
    operator_ends_type(ann) || Sort.equal(sort, TPat)
      ? List.map(pieces, ~f=fst) : close_types(0, pieces);
  };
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
  let parenthesize_tpat =
    parenthesize_tpat(~parenthesization, ~show_filters, ~show_ascriptions);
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
      parenthesize_pat(p) |> paren_param(~parenthesization),
      parenthesize(e) |> paren_assoc_at(Precedence.fun_),
      typ, // argument_pat groups the elaborated type with the pattern at print time
      n,
    )
    |> rewrap
  | Forall(p, e) =>
    Forall(
      parenthesize_pat(p) |> paren_param(~parenthesization),
      parenthesize(e) |> paren_assoc_at(Precedence.fun_),
    )
    |> rewrap
  | TypFun(tp, e, n) =>
    TypFun(
      parenthesize_tpat(tp),
      parenthesize(e) |> paren_assoc_at(Precedence.fun_),
      n,
    )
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
          parenthesize_label(~beside=Precedence.lab, l),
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
      parenthesize(e) |> paren_at(Precedence.dot),
      parenthesize_label(~beside=Precedence.dot, l),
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
      parenthesize_pat(p) |> paren_param(~parenthesization),
      parenthesize(e) |> paren_assoc_at(Precedence.fun_),
      c // TODO: Parenthesize through closure
    )
    |> rewrap
  | TyAlias(tp, t, e) =>
    TyAlias(
      parenthesize_tpat(tp),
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
    let e2 =
      parenthesize(~already_paren=true, e2) |> paren_at(Precedence.min);
    /* A bare `_` among the arguments would make this a partial application,
       which is a DeferredAp: `f((_))` is not `f(_)`. */
    let reads_as_deferred =
      Exp.is_deferral(e2)
      || (
        switch (e2.term) {
        | Tuple(es) =>
          List.exists(es, ~f=e => Exp.is_deferral(TupleEntry.value(e)))
        /* any other argument is one, and is no `_` */
        | _ => false
        }
      );
    Ap(
      Forward,
      parenthesize(e1) |> paren_assoc_at(Precedence.ap),
      parenthesization == Defensive && reads_as_deferred
        ? Exp.fresh(Parens(e2)) : e2,
    )
    |> rewrap;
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
  | Asc(e, t) when show_ascriptions =>
    Asc(
      parenthesize(e) |> paren_assoc_at(Precedence.asc),
      parenthesize_typ(t) |> paren_typ_at(~is_last=true, Precedence.asc),
    )
    |> rewrap
  | Asc(e, _) => parenthesize(~already_paren, e) // skip ascription if not showing
  | Test(e) => Test(parenthesize(e) |> paren_at(Precedence.min)) |> rewrap
  | HintedTest(e, hint) =>
    /* Hints are strings. In any other a `test` can stand, which would be read
       as the hint's own unless there are parens around it. */
    let hint = parenthesize(hint);
    HintedTest(
      parenthesize(e) |> paren_at(Precedence.min),
      switch (hint.term) {
      | Atom(_)
      | EmptyHole
      | Parens(_) => hint
      | _ => parenthesization == Defensive ? Exp.fresh(Parens(hint)) : hint
      },
    )
    |> rewrap;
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
  | UnOp((Float(Minus) | Int(Minus) | Nat(Minus) | SInt(Minus)) as op, e) =>
    UnOp(op, parenthesize(e) |> paren_at(Precedence.neg)) |> rewrap
  | BinOp(op, e1, e2) =>
    /* Dot and extension already enclose type applications by precedence.
       Equality also needs the boundary: dropping a space would make >=. */
    let left = parenthesize(e1);
    let left =
      switch (parenthesization, op) {
      | (Defensive, Poly(Equals) | Float(Equals))
          when sides(Exp(left)).last_token() == ClosingAngle =>
        Exp.fresh(Parens(left))
      | _ => left
      };
    (
      switch (Precedence.of_bin_op(op) |> Precedence.associativity) {
      | Some(Left)
      | None =>
        BinOp(
          op,
          left |> paren_assoc_at(Precedence.of_bin_op(op)),
          parenthesize(e2) |> paren_at(Precedence.of_bin_op(op)),
        )
      | Some(Right) =>
        BinOp(
          op,
          left |> paren_at(Precedence.of_bin_op(op)),
          parenthesize(e2) |> paren_assoc_at(Precedence.of_bin_op(op)),
        )
      }
    )
    |> rewrap;
  | Match(e, rs) =>
    Match(
      parenthesize(e) |> paren_at(Precedence.min),
      rs
      |> List.map(~f=((p, e)) =>
           (
             parenthesize_pat(p) |> paren_pat_at(Precedence.min),
             parenthesize(e) |> paren_assoc_at(Precedence.case_),
           )
         ),
    )
    |> rewrap
  /* A lone type in an expression hole is one the reader found between
     brackets (`[1, 2]` in a type hole reads its comma as a tuple type's),
     where it reads back bare. */
  | MultiHole([Typ(t)]) when Option.is_none(op_lexeme(exp.annotation)) =>
    MultiHole([Typ(parenthesize_typ(~already_paren=true, t))]) |> rewrap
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
      )
      |> paren_juxtaposed(~parenthesization, ~sort=Sort.Exp, exp.annotation),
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
      parenthesize(def) |> paren_at(Precedence.min),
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
  /* An item ends at a `;`, and among items `let`, `type` and `module`
     open an item, not an expression's `… in` form. So a
     definition takes parens when it opens with one of those, or when its
     last part is a sequence that nothing closes (`fun x -> a; b`). Any
     other reads the same without them (`let f = fun x -> x`). */
  let rec needs_parens = (~at_start, e: Exp.t): bool =>
    switch (e.term) {
    | Seq(_) => true
    | Let(_, _, body)
    | Theorem(_, _, body)
    | TyAlias(_, _, body)
    | ModuleExp(_, _, body) =>
      at_start || needs_parens(~at_start=false, body)
    | Fun(_, body, _, _)
    | FixF(_, body, _)
    | TypFun(_, body, _)
    | Forall(_, body)
    | Use(_, body)
    | Filter(_, body)
    | If(_, _, body)
    | DynamicErrorHole(body, _) => needs_parens(~at_start=false, body)
    | MultiHole(pieces) when reads_as_items(e.annotation, pieces) => true
    /* If a hole's last piece stays bare, a `;` inside it still ends the item. */
    | MultiHole(pieces) =>
      switch (List.last(pieces)) {
      | Some(Exp(e)) => needs_parens(~at_start=false, e)
      | Some(
          Pat(_) | Typ(_) | TPat(_) | Rul(_) | Drv(_) | Mod(_) | Sig(_) |
          MPat(_) |
          Label(_) |
          Any(_),
        )
      | None => false
      }
    /* A term that has left the type would be an item of its own. */
    | Asc(_, t) => holds_terms(t)
    /* Atomic or delimited forms and operators whose trailing operand
       has already been parenthesized at a tighter precedence. */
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
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | ProofObject(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | Test(_)
    | HintedTest(_)
    | Closure(_)
    | Parens(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Module(_) => false
    };
  let payload = (e: Exp.t): Exp.t => {
    let e = parenthesize(e);
    switch (parenthesization) {
    | Structural => e
    | Defensive =>
      needs_parens(~at_start=true, e) ? Exp.fresh(Parens(e)) : e
    };
  };
  let binder = p =>
    parenthesize_pat(~parenthesization, ~show_filters, ~show_ascriptions, p)
    |> paren_pat_at(~parenthesization, Precedence.min);
  let term: Mod.term =
    switch (item.term) {
    | ModLet(q, p, e) => ModLet(q, binder(p), payload(e))
    | ModRenamed(labels, p, e) => ModRenamed(labels, binder(p), payload(e))
    | ModVal(x, e) => ModVal(x, payload(e))
    | ModuleMod(q, mp, e) =>
      ModuleMod(
        q,
        parenthesize_mpat(
          ~parenthesization,
          ~show_filters,
          ~show_ascriptions,
          mp,
        ),
        payload(e),
      )
    /* With the outer equals missing, `module M:S {let x=1} in e`
       can have a bare keyword and a labeled expression as one item.
       Parens around either make the keyword start a new binding. */
    | ModExp(
        {
          term:
            MultiHole([
              Exp({ term: Var("let" | "module" | "type"), _ }) as word,
              Exp(rhs),
            ]),
          _,
        } as e,
      )
        when Option.is_none(op_lexeme(e.annotation)) =>
      ModExp({
        ...e,
        term:
          MultiHole([word, Exp(parenthesize(~already_paren=true, rhs))]),
      })
    | ModExp(e) => ModExp(payload(e))
    | ModType(q, tp, t) =>
      ModType(
        q,
        parenthesize_tpat(
          ~parenthesization,
          ~show_filters,
          ~show_ascriptions,
          tp,
        ),
        parenthesize_typ(
          ~parenthesization,
          ~show_filters,
          ~show_ascriptions,
          t,
        )
        |> paren_item_typ(~parenthesization),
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
  let paren_typ_at = paren_typ_at(~parenthesization);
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
          parenthesize_label(~beside=Precedence.lab, l),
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
  | TypeParams(fn, tp) =>
    TypeParams(
      parenthesize_pat(fn) |> paren_pat_assoc_at(Precedence.ap),
      tp,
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
      List.map(
        ~f=
          parenthesize_any(
            ~parenthesization,
            ~show_ascriptions,
            ~show_filters,
          ),
        xs,
      )
      |> paren_juxtaposed(~parenthesization, ~sort=Sort.Pat, pat.annotation),
    )
    |> rewrap
  | Asc(p, t) when show_ascriptions =>
    /* A parameter annotation must leave the function's arrow free.
       Menhir's ascTyp admits names, base types and delimited types
       directly. Other types can capture the arrow or need grouping. */
    let t = parenthesize_typ(t);
    Asc(
      parenthesize_pat(p) |> paren_pat_assoc_at(Precedence.asc),
      switch (t.term) {
      | Parens(_)
      | Atom(_)
      | Var(_)
      | List(_)
      | Prod([])
      | Unknown(Hole(EmptyHole)) => t
      | Unknown(_)
      | DrvQuoteTy(_)
      | Deferral
      | Label(_)
      | TypeMember(_)
      | Path(_)
      | Projector(_)
      | ProofOf(_)
      | Prod(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | Arrow(_)
      | Sum(_)
      | Rec(_)
      | Poly(_)
      | TypAbs(_)
      | TypParamAp(_)
      | TypTuple(_)
      | Sig(_) => paren_typ_at(~is_last=true, Precedence.max, t)
      },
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
  let parenthesize_tpat =
    parenthesize_tpat(~parenthesization, ~show_filters, ~show_ascriptions);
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
  /* What comes before a type's operator. A term there ends the ascription it is
     in, and with it the type, however tight its operator (`1 : a !!! 1 -> b`). */
  let left_operand = t => {
    let t = parenthesize_typ(t);
    switch (t.term) {
    | Unknown(Hole(MultiHole(pieces)))
        when
          parenthesization == Defensive
          && !List.for_all(pieces, ~f=p => Option.is_some(Any.is_typ(p))) =>
      Typ.fresh(Parens(t))
    /* no other type has a term outside of delimiters */
    | _ => paren_typ_at(Precedence.type_arrow, t)
    };
  };
  /* A binder takes in all that comes after it. */
  let binder_body = t =>
    holds_terms(~in_binder=true, t)
      ? t : paren_typ_assoc_at(Precedence.type_binder, t);
  let (term, rewrap) = Typ.unwrap(typ);
  switch (term) {
  // Indivisible forms dont' change
  | Path(Instantiate(p, t)) =>
    Path(Instantiate(parenthesize_typ(p), parenthesize_typ(t))) |> rewrap
  | Path(Narrow(p, t)) =>
    Path(Narrow(parenthesize_typ(p), parenthesize_typ(t))) |> rewrap
  | Path(Literal(_))
  | TypeMember(_)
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
          parenthesize_label(~beside=Precedence.lab, l),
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
    /* Left-associative: `a.b.T` is `(a.b).T`, so the path on the left
       needs no parentheses. */
    ProdProjection(
      /* The parsers disagree about arrows. What binds tighter, a projection
         or a constructor's argument, reads the same bare. */
      left_operand(t),
      parenthesize_label(~beside=Precedence.type_dot, l),
    )
    |> rewrap
  | ProdExtension(t1, t2) =>
    /* Both parsers group extensions to the right. An arrow binds more
       tightly, so A ... B -> C already ends in the arrow. */
    ProdExtension(
      left_operand(t1),
      parenthesize_typ(t2)
      |> paren_typ_assoc_at(~is_last=true, Precedence.type_arrow),
    )
    |> rewrap
  | Rec(tp, t) =>
    Rec(parenthesize_tpat(tp), binder_body(parenthesize_typ(t))) |> rewrap
  | Poly(tp, t) =>
    Poly(parenthesize_tpat(tp), binder_body(parenthesize_typ(t))) |> rewrap
  | ProofOf(e) =>
    ProofOf(
      parenthesize(~parenthesization, ~show_ascriptions, ~show_filters, e)
      |> paren_at(Precedence.min),
    )
    |> rewrap
  | Arrow(t1, t2) =>
    let t2 = parenthesize_typ(t2);
    Arrow(
      left_operand(t1),
      switch (t2.term) {
      /* Of `A -> B -> C`, only the C is asked whether it can end an arrow: the
         `B -> C` ends as it does, and has no other operator open. To ask each
         arrow of a chain would go through all that follow it. */
      | Arrow(_) => t2
      /* any other type is asked itself */
      | _ => paren_typ_assoc_at(~is_last=true, Precedence.type_arrow, t2)
      },
    )
    |> rewrap;
  | TypAbs(tp, t) =>
    TypAbs(parenthesize_tpat(tp), binder_body(parenthesize_typ(t)))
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
          List.map(
            ~f=
              parenthesize_any(
                ~parenthesization,
                ~show_ascriptions,
                ~show_filters,
              ),
            xs,
          )
          |> paren_juxtaposed(
               ~parenthesization,
               ~sort=Sort.Typ,
               typ.annotation,
             ),
        ),
      ),
    )
    |> rewrap
  | Sig(s) =>
    let item =
      parenthesize_sig_item(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
      );
    Sig(
      switch (s) {
      | Open(items) => Open(List.map(items, ~f=item))
      | Closed(items) => Closed(ClosedSig.map(item, items))
      },
    )
    |> rewrap;
  };
}

and parenthesize_sig_item =
    (
      ~parenthesization: Settings.parenthesization,
      ~show_filters: bool,
      ~show_ascriptions: bool,
      item: Sig.t,
    )
    : Sig.t => {
  /* The type of a `let` or a `module`: what the item says, not one that
     elaboration added. It ends where the item does, as that of a `type`. */
  let item_typ = t =>
    parenthesize_typ(~parenthesization, ~show_filters, ~show_ascriptions, t)
    |> paren_item_typ(~parenthesization);
  switch (item.term) {
  /* No delimiter ends the pattern, and grout between signature items
     separates them, so a pattern at grout level or looser takes
     parens (`{ let x y }` would read as two items). */
  | SigLet(q, p) =>
    let parenthesize_pat =
      parenthesize_pat(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions=true,
      );
    let p: Pat.t =
      switch (p.term) {
      | Asc(named, t) => {
          ...p,
          term:
            Asc(
              parenthesize_pat(named)
              |> paren_pat_assoc_at(~parenthesization, Precedence.asc),
              item_typ(t),
            ),
        }
      /* no other pattern ends in a type of its own */
      | _ =>
        parenthesize_pat(p)
        |> paren_pat_at(~parenthesization, Precedence.concave_grout)
      };
    {
      ...item,
      term: (SigLet(q, p): Sig.term),
    };
  | SigModule(q, mp) =>
    let parenthesize_mpat =
      parenthesize_mpat(~parenthesization, ~show_filters, ~show_ascriptions);
    let mp: MPat.t =
      switch (mp.term) {
      | Asc(named, t) => {
          ...mp,
          term: Asc(parenthesize_mpat(named), item_typ(t)),
        }
      /* no other binder ends in a type */
      | _ => parenthesize_mpat(mp)
      };
    {
      ...item,
      term: (SigModule(q, mp): Sig.term),
    };
  | SigType(q, tp, t) =>
    let t = Option.map(t, ~f=item_typ);
    {
      ...item,
      term: (
        SigType(
          q,
          parenthesize_tpat(
            ~parenthesization,
            ~show_filters,
            ~show_ascriptions,
            tp,
          ),
          t,
        ): Sig.term
      ),
    };
  | MultiHole(xs) =>
    /* An expression by itself (MakeTerm's hosted_exp) ends where the item does:
       a tuple keeps its commas bare. */
    let already_paren =
      List.length(xs) == 1 && Option.is_none(op_lexeme(item.annotation));
    let xs =
      List.map(
        ~f=
          parenthesize_any(
            ~parenthesization,
            ~already_paren,
            ~show_ascriptions,
            ~show_filters,
          ),
        xs,
      )
      |> paren_juxtaposed(~parenthesization, ~sort=Sort.Sig, item.annotation);
    {
      ...item,
      term: (MultiHole(xs): Sig.term),
    };
  | Invalid(_)
  | EmptyHole => item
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
  | Arguments(inner, p) =>
    Arguments(
      parenthesize_mpat(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        inner,
      ),
      parenthesize_pat(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        ~already_paren=true,
        p,
      ),
    )
    |> rewrap
  | TypeParams(inner, tp) =>
    TypeParams(
      parenthesize_mpat(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        inner,
      ),
      parenthesize_tpat(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        tp,
      ),
    )
    |> rewrap
  /* A labeled type needs parentheses here. Closed types such as Int
     already stand on their own. */
  | Asc(inner, t) =>
    let t =
      parenthesize_typ(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        t,
      );
    Asc(
      parenthesize_mpat(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        inner,
      ),
      paren_typ_assoc_at(~parenthesization, Precedence.max, t),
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
  let parenthesize_tpat =
    parenthesize_tpat(~parenthesization, ~show_filters, ~show_ascriptions);
  let (term, rewrap: TPat.term => TPat.t) = IdTagged.unwrap(tpat);
  switch (term) {
  // Indivisible forms dont' change
  | Var(_)
  | Invalid(_)
  | EmptyHole => tpat

  // Other forms
  | Param(head, params) =>
    Param(parenthesize_tpat(head), List.map(~f=parenthesize_tpat, params))
    |> rewrap
  | Tuple(tps) => Tuple(List.map(~f=parenthesize_tpat, tps)) |> rewrap
  | Parens(tp) => Parens(parenthesize_tpat(tp)) |> rewrap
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
      )
      |> paren_juxtaposed(~parenthesization, ~sort=Sort.TPat, tpat.annotation),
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
      List.map(
        ~f=
          parenthesize_any(
            ~parenthesization,
            ~show_ascriptions,
            ~show_filters,
          ),
        xs,
      )
      |> paren_juxtaposed(~parenthesization, ~sort=Sort.Rul, rul.annotation),
    )
    |> rewrap
  };
}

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
  /* Parenthesization for Drv and Any is not yet defined.
     Pretty-printing produces the term as-is; this is sound (never adds
     invalid parens) but may omit disambiguating parens in nested contexts. */
  | Drv(_) => any
  | Sig(item) =>
    Sig(
      parenthesize_sig_item(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        item,
      ),
    )
  | Label(l) =>
    Label(
      parenthesize_label(
        ~beside=Precedence.min, // it is a hole's piece
        ~parenthesization,
        ~show_ascriptions,
        ~show_filters,
        l,
      ),
    )
  | Any(_) => any
  }
/* A label's own parts are only a malformed one's kids. They are an operand of
   the `.` or `=` beside the label, whose precedence [beside] is, and a name
   there would read as the label: if a step removes the parens from `t.(x)`,
   printing `t.x` would turn the variable into one. A literal is none. */
and parenthesize_label =
    (
      ~beside: Precedence.t,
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
  | MultiHole(kids) =>
    let kids =
      List.map(
        kids,
        ~f=
          parenthesize_any(
            ~parenthesization,
            ~show_ascriptions,
            ~show_filters,
          ),
      )
      |> paren_juxtaposed(~parenthesization, ~sort=Sort.Label, l.annotation);
    {
      ...l,
      term:
        MultiHole(
          switch (parenthesization, kids) {
          | (Defensive, [kid]) =>
            let edges = sides(kid);
            let open_at = edges.open_at;
            switch (open_at(Left), open_at(Right), kid) {
            /* A literal spelled as a name would become a label. A negative
               literal after a dot needs its minus inside the parentheses. */
            | (
                None,
                right,
                Exp({ term: Atom(a), _ }) | Pat({ term: Atom(a), _ }),
              )
                when
                  Token.is_label_name(Atom.to_literal(a))
                  || beside != Precedence.lab
                  && Option.is_some(right) => [
                enclose(kid),
              ]
            | (
                None,
                None,
                Exp({ term: Parens(_) | Tuple([]) | Atom(_), _ }) |
                Pat({ term: Parens(_) | Tuple([]) | Atom(_), _ }) |
                Typ({ term: Parens(_) | Prod([]), _ }),
              ) => kids
            /* After a type dot only an atomic operand can stand alone.
               Prefix types (rec, poly, abs and leading plus) have no
               competing left edge but still need the parentheses. */
            | (None, Some(_), Typ(_)) when beside == Precedence.type_dot => [
                enclose(kid),
              ]
            /* a name: bare, it would be the label */
            | (None, None, _) => [enclose(kid)]
            /* A prefix such as `use T in` can take the next comma
               into its body, as in [x.(use T in y), z]. */
            | (None, Some(p), _)
                when beside == Precedence.dot && p >= Precedence.if_ => [
                enclose(kid),
              ]
            /* Only the side facing the dot or equals sign competes with it.
               In x.a !!! -1 the minus on the far side cannot take the dot. */
            | (left, right, _) =>
              let facing = beside == Precedence.lab ? right : left;
              Option.exists(facing, ~f=p => p >= beside)
              || beside == Precedence.lab
              && edges.last_token() == ClosingAngle
                ? [enclose(kid)] : kids;
            };
          | (Defensive | Structural, _) => kids
          },
        ),
    };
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
        ~beside=Precedence.lab,
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        l,
      ),
      f(v),
    )
  | Unlabeled(v) => Unlabeled(f(v))
  };

/* Whether two tokens side by side would read as one operator and what is left
   (`1 !: -2`, `1: -2`). `…` is no token of a program: Abbreviate writes it. */
let run_together = (s1, s2) =>
  Token.is_potential_operator(s1)
  && Token.begins_with_potential_operator(s2)
  && !String.is_prefix(s2, ~prefix="…");

/* [left_sort] is the sort of the form that [s1] opens. */
let should_add_space = (~left_sort: Sort.t=Sort.Exp, s1, s2) =>
  switch () {
  | _ when String.is_suffix(s1, ~suffix="(") => false
  | _ when String.is_suffix(s1, ~suffix="[") => false
  | _ when String.is_prefix(s2, ~prefix=")") => false
  | _ when String.is_prefix(s2, ~prefix="]") => false
  | _ when String.is_prefix(s2, ~prefix=",") => false
  | _ when String.is_prefix(s2, ~prefix=";") => false
  | _ when run_together(s1, s2) => true
  | _ when String.is_prefix(s2, ~prefix=":") => false
  | _ when String.equal(s1, ":") => false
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
          /* a module or signature literal projected: `{ let x = 1 }.x` */
          || String.is_suffix(s1, ~suffix="}")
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
    |> paren_param(~parenthesization=settings.parenthesization)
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
   (a wrong-sort literal keeps it), else the undefined-token fallback.
   A token that can't be a label is remolded with what is around the label
   (Segment.remold_label_uni), so it has its form at [around] first. */
let invalid_to_pretty = (~around=?, id, sort, str): pretty => {
  let candidates = Form.remold_candidates([str]);
  let (form, sort) =
    switch (
      candidates(sort) @ Option.value_map(around, ~default=[], ~f=candidates)
    ) {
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

/* A child between two delimiters, spaced from them. */
let pad_child =
    (~left_sort: Sort.t, l: Token.t, child: Segment.t, r: Token.t): Segment.t => {
  let lspace = should_add_space(~left_sort, l, child |> Segment.first_string);
  let rspace = should_add_space(child |> Segment.last_string, r);
  (lspace ? [Secondary(mk_space(Id.mk()))] : [])
  @ (rspace ? child @ [Secondary(mk_space(Id.mk()))] : child);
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
    | AutoFormat when sort == Typ && fam == ApExpTyp => children
    | AutoFormat =>
      Aba.map_abas(
        ((l, child, r)) => pad_child(~left_sort=sort, l, child, r),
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
      ~in_type=false,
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
      let left = Segment.last_string(seg1);
      let right = Segment.first_string(seg2);
      /* Keep paths in types compact, including after a type argument. */
      if (should_add_space(left, right)
          && !(
               in_type
               && (
                 String.equal(right, "@<")
                 || String.equal(left, ">")
                 && (String.equal(right, ".") || String.equal(right, "("))
               )
             )) {
        list_append(
          seg1,
          list_append([Secondary(mk_space(Id.mk()))], seg2),
        );
      } else {
        list_append(seg1, seg2);
      };
    }
  };

/* As above, for what is written without a space (`a=1`, `-x`), except where the
   two would read as one operator (`f@<a> =x`, `- -x`). */
let concat_tight =
    (
      ~secondary: Settings.secondary_handling,
      seg1: Segment.t,
      seg2: Segment.t,
    )
    : Segment.t =>
  run_together(Segment.last_string(seg1), Segment.first_string(seg2))
    ? concat_segment(~secondary, seg1, seg2) : list_append(seg1, seg2);

/* A labeled element, `a=1`, of any sort. */
let labeled_segment =
    (~secondary, sort: Sort.t, id: Id.t, label: Segment.t, body: Segment.t)
    : Segment.t => {
  let equals =
    Piece.Tile({
      id,
      form: Form.Compound(TupleLabeled),
      sort,
      shards: [0],
      children: [],
    });
  concat_tight(~secondary, concat_tight(~secondary, label, [equals]), body);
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
    | Quote(e) => text_to_pretty(id, Sort.Drv(Typ), e)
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
    | Quote(e) => text_to_pretty(id, Sort.Drv(TPat), e)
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

/* The tile of a parenthesized operand, as the postfix `(…)` that follows an
   operand with no grout between (`A(Int)`), at the same sort. */
let postfix_parens = (t: Tile.t): Tile.t =>
  Form.remold_candidates(Tile.label(t), t.sort)
  |> List.map(~f=((form, sort)) =>
       {
         ...t,
         form,
         sort,
       }
     )
  |> List.find(~f=t =>
       switch (fst(Tile.shapes(t))) {
       | Concave(_) => true
       | Convex => false
       }
     )
  /* a sort with no postfix parens */
  |> Option.value(~default=t);

/* A hole's pieces with grout between them, except before the parens
   MakeTerm keeps for a postfix `(…)` (MakeTerm.hole_parens_annotation):
   those follow their head with nothing between, as typed (`1(?`), and
   print as the paren tile they came from, under its id. */
let join_hole_pieces =
    (
      ~secondary,
      term_ids: list(Id.t),
      pieces: list(Any.t),
      segs: list(Segment.t),
    )
    : Segment.t => {
  /* One grout id between each pair of pieces, from the hole's own ids. */
  let ids = PadIds.pad_ids(max(0, List.length(segs) - 1), term_ids);
  let spaced = concat_segment(~in_type=false, ~secondary);
  switch (pieces, segs) {
  | ([_, ...pieces], [first, ...segs]) =>
    /* Each suffix determines how its left neighbour joins it. Build
       from the right so spacing and append only walk that neighbour,
       even for a long flat chain of pieces. */
    let (join, suffix) =
      List.fold_right(
        List.zip_exn(ids, List.zip_exn(pieces, segs)),
        ~init=(List.append, []),
        ~f=((id, (piece, seg)), (join, suffix)) =>
        if (is_postfix_piece(piece)) {
          let parens_id = Any.rep_id(piece);
          let seg =
            List.map(seg, ~f=(p: Piece.t) =>
              switch (p) {
              | Tile(t) when Id.equal(t.id, parens_id) =>
                Piece.Tile({
                  ...postfix_parens(t),
                  id,
                })
              /* any other piece is not those parens */
              | _ => p
              }
            );
          (List.append, join(seg, suffix));
        } else {
          (spaced, [Grout(Grout.mk(~id, Concave)), ...join(seg, suffix)]);
        }
      );
    join(first, suffix);
  /* no pieces: there is a segment for each */
  | _ => []
  };
};

/* A negative literal in a pattern, as the minus and the literal it was read
   from (MakeTerm.adopt_literal), each with its own id. None for any other
   atom. */
let negative_pat =
    (~settings: Settings.t, ann: IdTagged.IdTag.t, c: Atom.t)
    : option(Segment.t) => {
  let digits_of = String.chop_prefix(~prefix="-");
  /* The pieces before the digits are the first of those after the atom, up
     to where the rest of the lexeme is a number. */
  let rec split_inside = (inside, after: list(Secondary.t), spelled) =>
    Token.is_int(spelled) || Token.is_float(spelled)
      ? Some((List.rev(inside), after, spelled))
      : (
        switch (after) {
        | [] => None
        | [w, ...after] =>
          String.chop_prefix(~prefix=secondary_text(w.content), spelled)
          |> Option.bind(~f=split_inside([w, ...inside], after))
        }
      );
  let (before, after) = ann.secondary;
  let (inside, after, spelled) =
    Option.bind(ann.lexeme, ~f=digits_of)
    |> Option.bind(~f=split_inside([], after))
    |> Option.value_map(
         ~default=([], after, ann.lexeme), ~f=((inside, after, digits)) =>
         (inside, after, Some("-" ++ digits))
       );
  let text =
    atom_lexeme(
      ~settings,
      {
        ...ann,
        lexeme: spelled,
      },
      c,
    );
  switch (c, digits_of(text)) {
  | (Int(_) | SInt(_) | Float(_), Some(digits)) =>
    let (minus_id, digits_id) =
      switch (PadIds.pad_ids(2, ann.ids)) {
      | [minus_id, digits_id, ..._] => (minus_id, digits_id)
      | [_]
      | [] => (Id.mk(), Id.mk())
      };
    let minus =
      mk_form(
        ~secondary=settings.secondary,
        ~sort=Sort.Pat,
        UnaryMinus,
        minus_id,
        [],
      );
    let digits = text_to_pretty(digits_id, Sort.Pat, digits);
    Some(
      switch (settings.secondary) {
      | AutoFormat => [minus, ...digits]
      | PreserveExact =>
        List.concat([
          secondary_to_segment(before),
          [minus],
          secondary_to_segment(inside),
          digits,
          secondary_to_segment(after),
        ])
      },
    );
  | (Int(_) | SInt(_) | Float(_), None)
  | (Bool(_) | String(_) | Nat(_), _) => None
  };
};

/* A hole's printed pieces, whatever its sort: around the operator the hole
   is made of when it has one (MakeTerm.lone_op: a stranded prefix
   operator, or an infix one no form reads there), else side by side. */
let hole_pieces =
    (
      ~secondary,
      sort: Sort.t,
      rep_id: Id.t,
      ann: IdTagged.IdTag.t,
      pieces: list(Any.t),
      segs: list(Segment.t),
    )
    : Segment.t => {
  let (@) = concat_segment(~secondary);
  switch (op_lexeme(ann), segs) {
  | (Some(op), [x]) =>
    let prefix = [pre_op_tile(rep_id, sort, op)];
    /* A prefix word needs the usual item spacing. */
    Token.is_potential_operand(op)
      ? prefix @ x : concat_tight(~secondary, prefix, x);
  /* the operator between each two pieces: `x, y, z` */
  | (Some(op), [first, ...rest]) =>
    first
    @ List.fold_right(
        List.zip_exn(PadIds.pad_ids(List.length(rest), ann.ids), rest),
        ~init=[],
        ~f=((id, piece), after) =>
        [op_tile(id, sort, op)] @ piece @ after
      )
  /* A binder's lone piece may come from inside a lost tile (`(a !!! b)`
     or `(M)`). Restore those parens unless the reader keeps the expression
     whole by its own delimiters, as with `proof_object x end`. Evaluation
     can give the hole and its expression different ids. */
  | (None, [x]) when sort == TPat || sort == MPat =>
    let needs_parens =
      switch (pieces) {
      | [Exp(_)] => !MakeTerm.hosts_expression(~host=sort, x)
      /* A module binder only loses a pair of expression parens. */
      | _ => sort == TPat
      };
    if (needs_parens) {
      let sort = sort == MPat ? Sort.Exp : TPat;
      [mk_form(~secondary, ~sort, Parens, rep_id, [x])];
    } else {
      x;
    };
  | (None, _)
  | (Some(_), []) => join_hole_pieces(~secondary, ann.ids, pieces, segs)
  };
};

/* MakeTerm.modified_item_ids keeps the gap between the two prefixes
   with the modifier. The final operand owns the trailing secondary. */
let item_forms =
    (
      ~settings: Settings.t,
      sort,
      item: IdTagged.t('a),
      q: Grammar.modifier,
      family,
      kids,
      body,
    ) => {
  let form = mk_form(~secondary=settings.secondary, ~sort);
  let wrap = wrap_with_secondary(~secondary=settings.secondary, item);
  let (@) = concat_segment(~secondary=settings.secondary);
  let ids = IdTagged.ids(item);
  let declaration = id => [form(family, id, kids)] @ body;
  switch (q) {
  | Plain => wrap(declaration(List.hd_exn(ids)))
  | Private
  | Readonly =>
    let ids = PadIds.item_ids(q, ids);
    wrap([form(q == Private ? Private : Readonly, List.hd_exn(ids), [])])
    @ declaration(List.last_exn(ids));
  };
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
  | MultiHole(pieces) =>
    // TODO: Add optional newlines
    let+ segs = pieces |> List.map(~f=any_to_pretty(~settings)) |> all;
    wrap(
      exp,
      hole_pieces(
        ~secondary=settings.secondary,
        Sort.Exp,
        exp |> Exp.rep_id,
        exp.annotation,
        pieces,
        segs,
      ),
    );
  | Parens({ term: Fun(p, e, t, _), _ } as inner_exp) =>
    // TODO: Add optional newlines
    let id = inner_exp |> Exp.rep_id;
    let+ p =
      pat_to_pretty(~settings: Settings.t, argument_pat(~settings, p, t))
    and+ e = go(e);
    let name = Exp.get_fn_name(exp) |> Option.value(~default="anon fun");
    let name = settings.hide_fixpoints ? without_fixpoint_mark(name) : name;
    let name = "<" ++ name ++ ">";
    let fun_form = wrap(inner_exp, [mk_form(Fun, id, [p])] @ e);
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
    let fix_form = wrap(inner_exp, [mk_form(Fix, id, [p])] @ e);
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
      e
      @ [mk_form(Dot, exp |> Exp.rep_id, [])]
      @ label_to_seg(~settings, ~around=Sort.Exp, l),
    );
  /* Elaboration turns `module M = e in body` into a `let` binding the
     variable `M`, which `let M` can't write: it reads as a constructor. */
  | Let(p, e1, e2) =>
    switch (MPat.of_pat(p)) {
    | Some(m) =>
      exp_to_pretty(
        ~settings,
        {
          ...exp,
          term: ModuleExp(m, e1, e2),
        },
      )
    | None =>
      // TODO: Add optional newlines
      let id = exp |> Exp.rep_id;
      let+ p = pat_to_pretty(~settings: Settings.t, p)
      and+ e1 = go(e1)
      and+ e2 = go(e2);
      let e2 = settings.inline ? e2 : [Secondary(mk_newline(Id.mk()))] @ e2;
      wrap(exp, [mk_form(Let, id, [p, e1])] @ e2);
    }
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
    wrap(exp, [mk_form(HintedTest, id, [hint, e])]);
  | Parens(e) =>
    // TODO: Add optional newlines
    let id = exp |> Exp.rep_id;
    let+ e = go(e);
    wrap(exp, [mk_form(Parens, id, [e])]);
  | Projector({ kind, model }, e) =>
    let id = exp |> Exp.rep_id;
    /* A list that is shown as a table already is not made one again, but a
       table in it is. */
    let unprojected = (seg: Segment.t): Segment.t =>
      switch (kind, e.term) {
      | (Table, ListLit(_)) =>
        List.map(seg, ~f=(p: Piece.t) =>
          switch (p) {
          | Projector({ kind: Table, syntax, _ }) => syntax
          | Projector(_)
          | Tile(_)
          | Grout(_)
          | Secondary(_) => p
          }
        )
      /* Only a list becomes a table where it is printed (project_table_if). */
      | _ => seg
      };
    let+ inner_seg = go(e);
    let syntax = Segment.parenthesize(unprojected(inner_seg));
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
  | UnOp(Int(Minus) | Nat(Minus) | Float(Minus) | SInt(Minus), operand) =>
    let id = exp |> Exp.rep_id;
    let+ e = go(operand);
    /* A negated literal is written as a negative literal prints, `-5`:
       the reader takes either text as the negation, so a negative result
       reads back to something that prints the same. Not before a literal
       that is itself negative, whose `-` would join this one (`--5` is
       one unknown operator before a `5`). */
    let is_literal =
      switch (operand.term) {
      | Atom(Bool(_) | String(_)) => false
      | Atom(a) => !Atom.is_negative(a)
      /* Only numeric atoms have a signed spelling. Any other expression,
         including a future prefix form, may start with an operator that
         would merge with the minus, so keep the normal separator. */
      | _ => false
      };
    wrap(
      exp,
      is_literal
        ? concat_tight(
            ~secondary=settings.secondary,
            [mk_form(UnaryMinus, id, [])],
            e,
          )
        : [mk_form(UnaryMinus, id, [])] @ e,
    );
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
    let+ items_pretty =
      Exp.module_items_as_written(items)
      |> List.map(~f=mod_to_pretty(~settings))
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
  let (@) = concat_segment(~secondary=settings.secondary);
  let wrap = wrap_with_secondary(~secondary=settings.secondary);
  let post = (inner, form, children) =>
    mpat_to_seg(~settings, inner)
    @ [
      mk_form(
        ~secondary=settings.secondary,
        ~sort=Sort.MPat,
        form,
        MPat.rep_id(mp),
        children,
      ),
    ];
  switch (mp.term) {
  | TypeParams(inner, tp) =>
    wrap(mp, post(inner, ApExpTyp, [tpat_to_pretty(~settings, tp)]))
  | Arguments(inner, p) when Id.is_nullary_ap_flag(IdTagged.ids(p)) =>
    wrap(mp, post(inner, ApEmpty, []))
  | Arguments(inner, p) =>
    wrap(mp, post(inner, Ap, [pat_to_pretty(~settings, p)]))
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
          /* the Asc term's rep id is the colon tile id from parsing;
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
  | MultiHole(pieces) =>
    let+ segs = pieces |> List.map(~f=any_to_pretty(~settings)) |> all;
    wrap(
      mp,
      hole_pieces(
        ~secondary=settings.secondary,
        Sort.MPat,
        mp |> MPat.rep_id,
        mp.annotation,
        pieces,
        segs,
      ),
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
      labeled_segment(
        ~secondary=settings.secondary,
        sort,
        IdTagged.IdTag.rep_id(eq),
        label_to_seg(~settings, ~around=sort, l),
        v,
      ),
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
    switch (negative_pat(~settings, pat.annotation, c)) {
    | Some(seg) => seg
    | None =>
      wrap(
        pat,
        text_to_pretty(
          pat |> Pat.rep_id,
          Sort.Pat,
          atom_lexeme(~settings, pat.annotation, c),
        ),
      )
    }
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
  | MultiHole(pieces) =>
    let (piece_settings, pieces) =
      switch (settings.secondary, op_lexeme(pat.annotation), pieces) {
      /* The operand in `- - 0` is a 0 that only its spelling gives a minus.
         Bare, it would read as one literal with the hole's. */
      | (AutoFormat, Some("-"), [Pat({ term: Atom(Int(n)), annotation })])
          when
            Bigint.(n == zero)
            && Option.is_none(negative_pat(~settings, annotation, Int(n))) => (
          {
            ...settings,
            use_literal_lexemes: true,
          },
          [
            (
              Pat({
                term: Atom(Int(n)),
                annotation: {
                  ...annotation,
                  lexeme: Some("-0"),
                },
              }): Any.t
            ),
          ],
        )
      /* any other operand is no literal after a minus */
      | _ => (settings, pieces)
      };
    let+ segs =
      pieces |> List.map(~f=any_to_pretty(~settings=piece_settings)) |> all;
    wrap(
      pat,
      hole_pieces(
        ~secondary=settings.secondary,
        Sort.Pat,
        pat |> Pat.rep_id,
        pat.annotation,
        pieces,
        segs,
      ),
    );
  | TypeParams(fn, tp) =>
    let+ fn = go(fn)
    and+ tp = tpat_to_pretty(~settings, tp);
    wrap(pat, fn @ [mk_form(ApExpTyp, Pat.rep_id(pat), [tp])]);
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
  let (@) = concat_segment(~in_type=true, ~secondary=settings.secondary);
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
  | Unknown(Hole(MultiHole(pieces))) =>
    let+ segs =
      pieces |> List.map(~f=any_to_pretty(~settings: Settings.t)) |> all;
    wrap(
      typ,
      hole_pieces(
        ~secondary=settings.secondary,
        Sort.Typ,
        typ |> Typ.rep_id,
        typ.annotation,
        pieces,
        segs,
      ),
    );
  | Var(v) =>
    wrap(typ, text_to_pretty(typ |> Typ.rep_id, Sort.Typ, TyVar.written(v)))
  /* A sibling member reads as its path in the signature. */
  | Path(Literal(a)) =>
    wrap(
      typ,
      text_to_pretty(Typ.rep_id(typ), Sort.Typ, Atom.to_literal(a)),
    )
  | Path(Instantiate(p, t)) =>
    let+ p = go(p)
    and+ t = go(t);
    wrap(typ, p @ [mk_form(ApExpTyp, Typ.rep_id(typ), [t])]);
  | Path(Narrow(p, t)) =>
    let+ p = go(p)
    and+ t = go(t);
    wrap(typ, p @ [mk_form(~sort=Exp, TypeAsc, Typ.rep_id(typ), [])] @ t);
  | TypeMember(r) =>
    go(
      IdTagged.fast_copy(
        Typ.rep_id(typ),
        Typ.member_as_written(r) |> Typ.replace_temp,
      ),
    )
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
      t
      @ [mk_form(Dot, typ |> Typ.rep_id, [])]
      @ label_to_seg(~settings, ~around=Sort.Typ, l),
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
  | TypParamAp(t1, { term: TypTuple([]), _ }) =>
    let+ t1 = go(t1);
    wrap(typ, t1 @ [mk_form(ApEmpty, Typ.rep_id(typ), [])]);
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
  | Sig(s) when List.is_empty(Sig.items(s)) =>
    /* Empty sig: {} */
    wrap(
      typ,
      text_to_pretty(typ |> Typ.rep_id, Sort.Typ, Token.empty_module),
    )
  | Sig(s) =>
    /* Non-empty sig: { let x : Int; type T = Bool; ... } */
    let ids =
      IdTagged.ids(typ) |> PadIds.pad_ids(PadIds.necessary_ids(typ));
    let id = List.hd_exn(ids);
    let ids = List.tl_exn(ids);
    let+ items_pretty =
      Sig.items(s) |> List.map(~f=sig_to_pretty(~settings)) |> all;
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
  | MultiHole(pieces) =>
    let+ segs =
      pieces |> List.map(~f=any_to_pretty(~settings: Settings.t)) |> all;
    wrap(
      tpat,
      hole_pieces(
        ~secondary=settings.secondary,
        Sort.TPat,
        tpat |> TPat.rep_id,
        tpat.annotation,
        pieces,
        segs,
      ),
    );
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
/* One item of a module's body, or one stranded inside a hole. */
and mod_to_pretty = (~settings: Settings.t, item: Mod.t): pretty => {
  let wrap_item = wrap_with_secondary(~secondary=settings.secondary);
  let item = Mod.module_item_as_written(item);
  switch (item.term) {
  | ModRenamed(labels, p, e) =>
    mod_to_pretty(
      ~settings,
      {
        ...item,
        term: Mod.renamed_as_written(labels, p, e),
      },
    )
  | ModLet(q, p, e) =>
    let+ p = pat_to_pretty(~settings, p)
    and+ e = exp_to_pretty(~settings, e);
    item_forms(~settings, Sort.Mod, item, q, ModLet, [p], e);
  | ModType(q, tp, t) =>
    let+ tp = tpat_to_pretty(~settings, tp)
    and+ t = typ_to_pretty(~settings, t);
    item_forms(~settings, Sort.Mod, item, q, ModType, [tp], t);
  | ModExp(e) =>
    /* No wrap_item: a bare-expression item shares its rep id with the
       expression it holds (Mod.of_exp), so the expression's own wrap writes
       the item's secondary. */
    exp_to_pretty(~settings, e)
  | ModuleMod(q, mp, e) =>
    let mp_seg = mpat_to_seg(~settings, mp);
    let+ e = exp_to_pretty(~settings, e);
    item_forms(~settings, Sort.Mod, item, q, ModuleMod, [mp_seg], e);
  /* An evaluated binding (dynamics only) displays as the item it came from. */
  | ModVal(x, e) =>
    let+ p = pat_to_pretty(~settings, Pat.fresh(Var(x)))
    and+ e = exp_to_pretty(~settings, e);
    item_forms(~settings, Sort.Mod, item, Plain, ModLet, [p], e);
  | EmptyHole => item_hole_to_pretty(~settings, Sort.Mod, item)
  | Invalid(s) =>
    p_just(
      wrap_item(item, invalid_to_pretty(item |> Mod.rep_id, Sort.Mod, s)),
    )
  | MultiHole(pieces) =>
    let+ segs = pieces |> List.map(~f=any_to_pretty(~settings)) |> all;
    wrap_item(
      item,
      hole_pieces(
        ~secondary=settings.secondary,
        Sort.Mod,
        item |> Mod.rep_id,
        item.annotation,
        pieces,
        segs,
      ),
    );
  };
}
/* One item of a signature, or one stranded inside a hole. */
and sig_to_pretty = (~settings: Settings.t, item: Sig.t): pretty => {
  let wrap_item = wrap_with_secondary(~secondary=settings.secondary);
  switch (item.term) {
  | SigLet(q, p) =>
    let+ p = pat_to_pretty(~settings, p);
    item_forms(~settings, Sort.Sig, item, q, SigLet, [], p);
  | SigType(q, tp, Some(t)) =>
    let+ tp = tpat_to_pretty(~settings, tp)
    and+ t = typ_to_pretty(~settings, t);
    item_forms(~settings, Sort.Sig, item, q, ModType, [tp], t);
  | SigModule(q, mp) =>
    p_just(
      item_forms(
        ~settings,
        Sort.Sig,
        item,
        q,
        SigModule,
        [],
        mpat_to_seg(~settings, mp),
      ),
    )
  | SigType(q, tp, None) =>
    let+ tp = tpat_to_pretty(~settings, tp);
    item_forms(~settings, Sort.Sig, item, q, SigTypeAbstract, [], tp);
  | EmptyHole => item_hole_to_pretty(~settings, Sort.Sig, item)
  | Invalid(s) =>
    p_just(
      wrap_item(item, invalid_to_pretty(item |> Sig.rep_id, Sort.Sig, s)),
    )
  | MultiHole(pieces) =>
    let+ segs = pieces |> List.map(~f=any_to_pretty(~settings)) |> all;
    wrap_item(
      item,
      hole_pieces(
        ~secondary=settings.secondary,
        Sort.Sig,
        item |> Sig.rep_id,
        item.annotation,
        pieces,
        segs,
      ),
    );
  };
}
and mpat_to_pretty = (~settings: Settings.t, mp: MPat.t): pretty => {
  p_just(mpat_to_seg(~settings, mp));
}
/* [around] is the sort of what the label is part of. */
and label_to_seg =
    (~settings: Settings.t, ~around: option(Sort.t)=?, l: Label.t): Segment.t => {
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
    | Invalid(t) => invalid_to_pretty(~around?, id, Sort.Label, t)
    | EmptyHole =>
      switch (hole_lexeme(l.annotation)) {
      | Some(tok) => text_to_pretty(id, Sort.Label, tok)
      | None =>
        settings.hole_tiles
          ? text_to_pretty(id, Sort.Label, "?")
          : p_just([Grout(Grout.mk(~id, Convex))])
      }
    | MultiHole(pieces) =>
      hole_pieces(
        ~secondary=settings.secondary,
        Sort.Label,
        id,
        l.annotation,
        pieces,
        List.map(~f=any_to_pretty(~settings), pieces),
      )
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
  | MultiHole(pieces) =>
    let+ segs = pieces |> List.map(~f=any_to_pretty(~settings)) |> all;
    wrap(
      rul,
      hole_pieces(
        ~secondary=settings.secondary,
        Sort.Rul,
        rep_id,
        rul.annotation,
        pieces,
        segs,
      ),
    );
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

let iter_annotations =
    (
      ~f_any=(continue: Any.t => Any.t, a: Any.t) => continue(a),
      record: IdTagged.IdTag.t => unit,
      any: Any.t,
    )
    : unit => {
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
      ~f_any,
      any,
    );
  ();
};

/* Collect masks and look for pieces of holes in the same walk. The root
   accounts for one Any. A nested Any can also be the type inside
   Typ.ill_kinded, so we conservatively remold those prints too. */
let shard_masks_and_pieces =
    (any: Any.t): (Id.Map.t(IdTagged.IdTag.incomplete_mask), bool) => {
  let acc = ref(Id.Map.empty);
  let count = ref(0);
  iter_annotations(
    ~f_any=
      (continue, a) => {
        incr(count);
        continue(a);
      },
    ann =>
      List.iter(ann.incomplete, ~f=((id, mask)) =>
        acc := Id.Map.set(acc^, ~key=id, ~data=mask)
      ),
    any,
  );
  (acc^, count^ > 1);
};

let collect_shard_masks =
    (any: Any.t): Id.Map.t(IdTagged.IdTag.incomplete_mask) =>
  fst(shard_masks_and_pieces(any));

/* The holes someone wrote. Any other is implied by the text around it, even
   where the settings print it as a `?` too. */
let collect_written_holes = (any: Any.t): Id.Set.t => {
  let acc = ref(Id.Set.empty);
  iter_annotations(
    ann =>
      if (Option.is_some(hole_lexeme(ann))) {
        List.iter(ann.ids, ~f=id => acc := Id.Set.add(acc^, id));
      },
    any,
  );
  acc^;
};

let collect_ids = (any: Any.t): Id.Set.t => {
  let acc = ref(Id.Set.empty);
  iter_annotations(
    ann => List.iter(ann.ids, ~f=id => acc := Id.Set.add(acc^, id)),
    any,
  );
  acc^;
};

/* [after] behind the pieces [before] (reversed), spaced as if printed side by
   side. For where a delimiter between the two was taken out. */
let append_spaced =
    (
      ~secondary: Settings.secondary_handling,
      before: Segment.t,
      after: Segment.t,
    )
    : Segment.t =>
  switch (before, after) {
  | ([last, ..._], [_, ..._]) =>
    switch (concat_segment(~secondary, [last], after)) {
    | [_, ...after] => List.rev_append(after, before)
    | [] => before
    }
  | ([], _)
  | (_, []) => List.rev_append(after, before)
  };

/* The tiles in a segment that lack their first delimiter, at any depth. */
let rec unopened = (seg: Segment.t): list(Tile.t) =>
  List.concat_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      let inside = List.concat_map(t.children, ~f=unopened);
      Tile.has_end(Left, t) ? inside : [t, ...inside];
    | Grout(_)
    | Secondary(_)
    | Projector(_) => []
    }
  );

/* Parentheses the printer put around a part come off again if they would pair
   with a delimiter that is there. The part can lack a first or last delimiter
   itself (`(1 : (a > b, c)` closes the type and not the tuple), or a form in it
   can lack one that stands outside (`(module M = { let x = 1 in x); 2 }`
   crosses the braces). One that is missing altogether inside a form is no
   matter: the last `)` of `(1 + [2 + (3]) * 4` closes the first `(`.
   [written] are the ids of the term as it was before any were added. */
let drop_crossed_parens =
    (~secondary: Settings.secondary_handling, ~written: Id.Set.t, seg)
    : Segment.t => {
  /* An unfinished definition with an equals sign needs grouping in a module, or
     it turns into a declaration. Its missing `in` cannot take the closing
     paren. */
  let is_unclosed = (t: Tile.t) =>
    !Tile.has_end(Right, t)
    && !(Tile.is_definition_form(t) && Tile.r_shard(t) == 1);
  let is_open = (p: Piece.t) =>
    switch (p) {
    | Tile(t) => !Tile.has_end(Left, t) || is_unclosed(t)
    | Grout(_)
    | Secondary(_)
    | Projector(_) => false
    };
  /* Those a delimiter further right could close: none inside a form that ends
     in a closing one, as a list does. `module M = { … in` ends in none. */
  let rec unclosed = (seg: Segment.t): list(Tile.t) =>
    List.concat_map(seg, ~f=(p: Piece.t) =>
      switch (p) {
      | Tile(t) =>
        let inside =
          switch (snd(Tile.shapes(t))) {
          | Convex => []
          | Concave(_) => List.concat_map(t.children, ~f=unclosed)
          };
        is_unclosed(t) ? [t, ...inside] : inside;
      | Grout(_)
      | Secondary(_)
      | Projector(_) => []
      }
    );
  let all_unopened = unopened(seg);
  let crosses = (child: Segment.t) =>
    !List.is_empty(all_unopened)
    && {
      let inside = unopened(child);
      let outside =
        List.filter(all_unopened, ~f=t =>
          !List.exists(inside, ~f=t' => Id.equal(t.id, t'.id))
        );
      List.exists(unclosed(child), ~f=t =>
        List.exists(outside, ~f=t' => Poly.equal(t.form, t'.form))
      );
    };
  let rec go = (seg: Segment.t): Segment.t =>
    List.fold_left(
      seg, ~init=([], false), ~f=((before, dropped), p: Piece.t) =>
      switch (p) {
      | Tile(t) =>
        let children = List.map(t.children, ~f=go);
        switch (t.form, children) {
        | (Compound(Parens), [child])
            when
              !Id.Set.mem(written, t.id)
              && (List.exists(child, ~f=is_open) || crosses(child)) => (
            append_spaced(~secondary, before, child),
            true,
          )
        | _ =>
          let p =
            Piece.Tile({
              ...t,
              children,
            });
          (
            dropped
              ? append_spaced(~secondary, before, [p]) : [p, ...before],
            false,
          );
        };
      | Grout(_)
      | Secondary(_)
      | Projector(_) => (
          dropped ? append_spaced(~secondary, before, [p]) : [p, ...before],
          false,
        )
      }
    )
    |> fst
    |> List.rev;
  go(seg);
};

/* `Segment.remold` overlooks grout, which an edit leaves where it was. What is
   printed is where it belongs, so while `remold` runs a projector stands for a
   missing operand and an operator of no form for a missing operator. */
let heeding_grout =
    (remold: Segment.t => Segment.t, seg: Segment.t): Segment.t => {
  let grout = ref(Id.Map.empty);
  let stand_in = (p: Piece.t): Piece.t =>
    switch (p) {
    | Grout(g) =>
      /* Elaboration may give several pieces the same id (including
         Id.invalid). Only the stand-in should turn back into grout. */
      let id = Id.mk();
      grout := Id.Map.set(grout^, ~key=id, ~data=g);
      switch (g.shape) {
      | Convex => Projector(ProjectorCore.mk(~id, Fold, p, ""))
      | Concave => op_tile_of(id, (Form.Tok("!!!"), Sort.Any))
      };
    | Tile(_)
    | Secondary(_)
    | Projector(_) => p
    };
  let restore = (p: Piece.t): Piece.t =>
    switch (Id.Map.find(grout^, Piece.id(p))) {
    | Some(g) => Grout(g)
    | None => p
    };
  /* Most texts have none, and nothing to stand in for. */
  Segment.exists_deep(~f=Piece.is_grout, seg)
    ? seg
      |> Segment.map_deep(List.map(~f=stand_in))
      |> remold
      |> Segment.map_deep(List.map(~f=restore))
    : remold(seg);
};

/* The mold of a tile depends on the text around it, which a term's node does
   not know, where a hole has pieces or a tile lacks its last delimiter, so that
   all that follows is its child. There the molds are read off the finished
   text, as the editor does: the `->` of `1 : (a > b -> c` is a type's, and that
   of `1 -> 2` no form's. Each run once, outermost first, as the sort of a child
   follows from its tile. */
let remold_printed = (sort, seg) => Segment.remold_deep(seg, sort);

/* Takes the delimiters a term was read as missing out of its print, and with
   them what was printed only for their sake: the hole of an operand that is
   not there, and under AutoFormat, where all whitespace is the printer's, the
   space and line breaks beside them.

   Walks a run of pieces with an accumulator: a program is one long run, and
   a stack frame per piece would overflow on a long one. */
let rec strip_synthesized_shards =
        (
          ~secondary: Settings.secondary_handling,
          ~written_holes: Id.Set.t,
          masks: Id.Map.t(IdTagged.IdTag.incomplete_mask),
          seg: Segment.t,
        )
        : Segment.t => {
  /* Plain list append, not the file's, which spaces what it joins: what is
     to be spaced here goes through append_spaced. */
  let (@) = list_append;
  /* A form missing a delimiter still has a hole for each operand that
     delimiter would introduce (`let y` is `let y = ? in ?`). Such a hole
     is printed only where its delimiter is, or it reads back as part of the
     operand before it: `let y ? ?` makes `y ? ?` the pattern. A hole the
     user typed stays. */
  let is_implied_hole = (p: Piece.t): bool =>
    switch (p) {
    | Grout({ shape: Convex, _ }) => true
    | Tile({ form: Tok(t), id, _ }) =>
      Token.is_explicit_hole(t) && !Id.Set.mem(written_holes, id)
    | Tile({ form: TokInfix(_) | Compound(_), _ })
    | Grout({ shape: Concave, _ })
    | Secondary(_)
    | Projector(_) => false
    };
  let (is_exact, spaced) =
    switch (secondary) {
    | PreserveExact => (true, List.append)
    | AutoFormat => (
        false,
        ((l, r) => List.rev(append_spaced(~secondary, List.rev(l), r))):
          (Segment.t, Segment.t) => Segment.t,
      )
    };
  let trim = (seg: Segment.t): Segment.t => {
    let trim_start = List.drop_while(~f=Piece.is_secondary);
    is_exact ? seg : seg |> trim_start |> List.rev |> trim_start |> List.rev;
  };
  /* An operand someone wrote, or what is left of one that is implied: the
     user's own whitespace and comments (the space of ` )`). */
  let operand = (seg: Segment.t): Segment.t =>
    switch (List.filter(seg, ~f=p => !Piece.is_secondary(p))) {
    | [p] when is_implied_hole(p) =>
      is_exact ? List.filter(seg, ~f=Piece.is_secondary) : []
    /* an operand someone wrote, or nothing */
    | _ => trim(seg)
    };
  /* A line break tells what comes before a missing delimiter from what comes
     after (CanonicalCompletion, PARTITION), so before one, there is none. */
  let on_one_line = (seg: Segment.t): Segment.t =>
    is_exact
      ? seg
      : List.map(seg, ~f=(p: Piece.t) =>
          switch (p) {
          | Secondary(w) when is_linebreak(w) =>
            Piece.Secondary(mk_space(w.id))
          | Secondary(_)
          | Tile(_)
          | Grout(_)
          | Projector(_) => p
          }
        );
  /* What follows a form whose last delimiter is missing: the form's last
     operand, if it takes one there, or else another piece of the hole that
     the form is in. Either starts the next line, or it would be read before
     that delimiter: `if true` and `1` below it is an `else`, `if true 1` a
     `then`. A line that would go on with the form for all that is kept from it
     by a blank one: `+ 2`, a `(2)`, which an operand before it would be applied
     to, or the `i` of a missing `in`. */
  let after_missing_end =
      (
        acc: Segment.t,
        ~form: Tile.t,
        ~takes_operand: bool,
        ~has_prefix: bool,
        rest: Segment.t,
      ) => {
    let (space, next) = List.split_while(rest, ~f=Piece.is_secondary);
    let goes_on = (next: Segment.t): bool =>
      switch (next) {
      /* the `;` after an item of a module or a signature ends the item */
      | [Tile({ sort: Mod | Sig, _ } as t), ..._] when Tile.is_semi(t) =>
        false
      | _ when CanonicalCompletion.continuation_line([form], next) => true
      | [Tile(t), ..._] =>
        List.exists(Form.base_molds(Tile.label(t)), ~f=mold =>
          !Nib.Shape.equal(fst(mold.nibs).shape, Convex)
        )
      | [Grout(_) | Secondary(_) | Projector(_), ..._]
      | [] => false
      };
    let on_next_line = (next: Segment.t) => {
      let newlines =
        List.init(goes_on(next) ? 2 : 1, ~f=_ =>
          Piece.Secondary(mk_newline(Id.mk()))
        );
      (newlines @ acc, next);
    };
    switch (next) {
    | [p, ...rest] when takes_operand && is_implied_hole(p) =>
      is_exact
        ? (List.rev_append(space, acc), rest)
        : (
          switch (List.split_while(rest, ~f=Piece.is_secondary)) {
          | (space, []) => (acc, space)
          | (_, rest) when goes_on(rest) => on_next_line(rest)
          | (_, [p, ...rest]) => (
              switch (append_spaced(~secondary, acc, [p])) {
              | [_, ...acc] => acc
              | [] => acc
              },
              [p, ...rest],
            )
          }
        )
    /* the user's own whitespace, or that after a delimiter's prefix */
    | _ when is_exact || has_prefix => (acc, rest)
    /* the space before the next delimiter around the form: `debug (x in 1` */
    | [] => (acc, rest)
    | [_, ..._] when takes_operand => on_next_line(next)
    | [Grout({ shape: Concave, _ }) as g, ...rest] => (
        /* the hole ends the line: before the operand, it would indent it */
        [Piece.Secondary(mk_newline(Id.mk())), g, ...acc],
        List.drop_while(rest, ~f=Piece.is_secondary),
      )
    /* the form is the operand of what follows, which cannot start a line but
       goes on the one before (CanonicalCompletion, PARTITION) */
    | [
        Grout({ shape: Convex, _ }) | Tile(_) | Projector(_) | Secondary(_),
        ..._,
      ] => (
        acc,
        rest,
      )
    };
  };
  let rec go = (acc: Segment.t, seg: Segment.t): Segment.t =>
    switch (seg) {
    | [] => List.rev(acc)
    | [Tile(t), ...rest] =>
      let children =
        List.map(
          ~f=strip_synthesized_shards(~secondary, ~written_holes, masks),
          t.children,
        );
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
        go(
          List.fold_left(children, ~init=acc, ~f=(acc, child) =>
            is_exact
              ? List.rev_append(child, acc)
              : append_spaced(~secondary, acc, trim(child))
          ),
          rest,
        )
      | Some({ present: orig, prefixes })
          when orig != t.shards && is_subsequence(orig, t.shards) =>
        /* General mask (prefix = trailing completion, suffix = leading,
           subsequence = middle): keep the originally-present shards.
           The printed tile is complete, so child i sits between shards
           i and i+1 (shard j sits between children j-1 and j); children
           between consecutive kept shards merge into the truncated
           tile's child slots, and children outside the kept span splice
           out on the matching side. A dropped shard recorded as
           partially typed re-emits its original prefix token at its
           boundary (`i` where the completed `in` sat). */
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
        let present = j => List.mem(orig, j, ~equal=Int.equal);
        let last_shard = List.length(t.shards) - 1;
        /* Child i, between shards i and i+1: as printed between the two,
           else as what is left of it. */
        let child = i => {
          let c = List.nth_exn(children, i);
          present(i) && present(i + 1)
            ? c : present(i) ? trim(c) : operand(c);
        };
        let join = List.fold_left(~f=spaced, ~init=[]);
        /* children a..b-1 with prefix tokens at interior dropped-
           shard boundaries; ~end_tok also emits the token for
           shard b (used past the last kept shard) */
        let span = (~end_tok, a: int, b: int): list(Piece.t) =>
          List.range(a, b)
          |> List.concat_map(~f=i =>
               [child(i), i + 1 < b || end_tok ? tok(i + 1) : []]
             )
          |> join;
        /* spaced from the delimiters on both sides, as mk_form does */
        let slot = (a: int, b: int): list(Piece.t) =>
          is_exact || b == a + 1
            ? span(~end_tok=false, a, b)
            : pad_child(
                ~left_sort=Tile.mold(t).out,
                Tile.token(t, a),
                span(~end_tok=false, a, b),
                Tile.token(t, b),
              );
        let first = List.hd_exn(orig);
        let last = List.last_exn(orig);
        let before =
          List.range(0, first)
          |> List.concat_map(~f=i => [tok(i), child(i)])
          |> join
          |> on_one_line;
        let after =
          span(~end_tok=true, last, List.length(children)) |> on_one_line;
        let rec kept_slots = m =>
          switch (m) {
          | [a, b, ...rest] => [slot(a, b), ...kept_slots([b, ...rest])]
          | [_]
          | [] => []
          };
        let kept_tile = {
          ...t,
          shards: orig,
          children: kept_slots(orig),
        };
        let emitted = join([before, [Piece.Tile(kept_tile)], after]);
        let acc =
          if (is_exact || first == 0) {
            List.rev_append(emitted, acc);
          } else if (Tile.has_label(t, Token.tuple_lbl)
                     && !List.is_empty(acc)) {
            /* Start the partition where the reader supplied the opening
               paren. On one line the closer can also take the preceding
               operand or function: x) and y) on successive lines. */
            List.rev_append(
              emitted,
              [
                Piece.Secondary(mk_newline(Id.mk())),
                ...List.drop_while(acc, ~f=Piece.is_secondary),
              ],
            );
          } else {
            append_spaced(~secondary, acc, emitted);
          };
        let (acc, rest) =
          present(last_shard)
            ? (acc, rest)
            : after_missing_end(
                acc,
                ~form=kept_tile,
                ~takes_operand=
                  switch (snd(Tile.shapes(t))) {
                  | Concave(_) => true
                  | Convex => false
                  },
                ~has_prefix=!List.is_empty(tok(last_shard)),
                rest,
              );
        go(acc, rest);
      /* no mask, or one that drops nothing: the tile prints whole */
      | None
      | Some({ present: [_, ..._], _ }) =>
        go(
          [
            Piece.Tile({
              ...t,
              children,
            }),
            ...acc,
          ],
          rest,
        )
      };
    | [Grout(_) as p, ...rest]
    | [Secondary(_) as p, ...rest]
    | [Projector(_) as p, ...rest] => go([p, ...acc], rest)
    };
  go([], seg);
};

let sort_of_any: Any.t => Sort.t =
  fun
  | Exp(_) => Exp
  | Pat(_) => Pat
  | Typ(_) => Typ
  | TPat(_) => TPat
  | Rul(_) => Rul
  | Mod(_) => Mod
  | Sig(_) => Sig
  | MPat(_) => MPat
  | Label(_) => Label
  /* a derivation prints with the molds it has */
  | Drv(_)
  | Any(_) => Any;

/* What printing decides last, from the text as a whole. Without [written] all
   parentheses count as the term's own. */
let finish =
    (
      ~settings: Settings.t,
      ~written: option(Any.t)=?,
      any: Any.t,
      seg: Segment.t,
    )
    : Segment.t => {
  let (masks, has_pieces) = shard_masks_and_pieces(any);
  let seg =
    if (Id.Map.is_empty(masks)) {
      seg;
    } else {
      let seg =
        strip_synthesized_shards(
          ~secondary=settings.secondary,
          ~written_holes=collect_written_holes(any),
          masks,
          seg,
        );
      switch (written) {
      | None => seg
      | Some(written) =>
        drop_crossed_parens(
          ~secondary=settings.secondary,
          ~written=collect_ids(written),
          seg,
        )
      };
    };
  let sort = sort_of_any(any);
  if (Id.Map.is_empty(masks)) {
    /* An operator that does not fit where it stands, such as one that is a
       whole term, needs grout for MakeTerm to read it. Run regrout inside
       heeding_grout so printed (concave, convex) grout pairs in a hole
       holding an empty hole or unknown type are not cancelled out. */
    heeding_grout(
      seg =>
        (has_pieces ? remold_printed(sort, seg) : seg)
        |> Segment.regrout((Nib.Shape.concave(), Nib.Shape.concave())),
      seg,
    );
  } else {
    /* CanonicalCompletion reads such a text, and adds that itself. */
    heeding_grout(
      remold_printed(sort),
      seg,
    );
  };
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
  /* Most tiles are complete. Hash the id just once for all their shards. */
  let seen = Hashtbl.create((module Id.Key));
  let rec go_seg = (seg: Segment.t): Segment.t => List.map(~f=go_piece, seg)
  and go_piece = (p: Piece.t): Piece.t =>
    switch (p) {
    | Tile(t) =>
      let id =
        switch (Hashtbl.add(seen, ~key=t.id, ~data=t.shards)) {
        | `Ok => t.id
        | `Duplicate =>
          let previous = Hashtbl.find_exn(seen, t.id);
          if (List.exists(t.shards, ~f=List.mem(previous, ~equal=Int.equal))) {
            let id = Id.is_implicit(t.id) ? Id.mk_implicit() : Id.mk();
            Hashtbl.set(seen, ~key=id, ~data=t.shards);
            id;
          } else {
            Hashtbl.set(
              seen,
              ~key=t.id,
              ~data=List.append(t.shards, previous),
            );
            t.id;
          };
        };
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

let in_scope_everywhere = Builtins.ctx_init(Some(Int));

/* Without the casts of constructors that say nothing new, as one to its own type
   (StaticsBase.ascribe_constructor) does. The types are compared before they are
   called by the names in scope. */
let unless_idle = (~show_implicit, continue, e: Exp.t): Exp.t => {
  /* A cast can tell us the constructor's type argument when that
     argument will be hidden. Compare what will remain visible. */
  let visible = (inner: Exp.t) =>
    switch (inner.term) {
    | TypAp(fn, _)
        when !show_implicit && ImplicitQuantification.is_implicit_typap(inner) => fn
    | _ => inner
    };
  switch (e.term) {
  | Asc(inner, t) when Ascriptions.says_nothing_new(visible(inner), t) =>
    continue(inner)
  /* Any other form is shown. */
  | _ => continue(e)
  };
};
let any_without_idle_casts = (~settings: Settings.t, any: Any.t): Any.t =>
  settings.show_ascriptions
    ? Any.map_term(
        ~f_exp=unless_idle(~show_implicit=settings.show_implicit_quantifiers),
        any,
      )
    : any;

/* A probe may try several short prefixes. Complete data has no binders to
   rename, types to cut, wrappers to hide, missing shards or grout to repair.
   Inspect it once instead of rebuilding the tree in each of those passes.
   Always let the regular printer parenthesize it and assign distinct ids. */
let rec complete_data = (e: Exp.t) =>
  List.is_empty(e.annotation.incomplete)
  && (
    switch (e.term) {
    | Atom(_)
    | Var(_) => true
    | Constructor(c, None) => Token.is_ctr(c)
    | Ap(Forward, f, x) => complete_data(f) && complete_data(x)
    | Parens(x) => complete_data(x)
    | ListLit((xs, { term: Unknown(_), annotation })) =>
      List.is_empty(annotation.incomplete)
      && List.for_all(xs, ~f=complete_data)
    | Tuple(xs) =>
      List.for_all(
        xs,
        ~f=
          fun
          | Grammar.Unlabeled(x) => complete_data(x)
          | Labeled(eq, { term: Label(_), annotation }, x) =>
            List.is_empty(eq.incomplete)
            && List.is_empty(annotation.incomplete)
            && complete_data(x)
          /* Other labels can contain holes or pieces. */
          | Labeled(_) => false,
      )
    /* All other syntax goes through the full preparation and repair. */
    | _ => false
    }
  );

let displayed_by =
    (~called: Any.t => Any.t, ~settings: Settings.t, any: Any.t): Any.t => {
  /* Remove transparent wrappers before deciding precedence, so the
     parent sees the child that will actually be printed. */
  let hidden_asc = !settings.show_ascriptions;
  /* The fixpoint added by elaboration binds the same pattern, possibly
     with a cast inserted by cast_param. Compare before adding parens. */
  let shown_def = (p: Pat.t, def: Exp.t): Exp.t =>
    switch (def.term) {
    | FixF(bound, body, _)
        when
          settings.hide_fixpoints
          && Pat.fast_equal(
               StaticsBase.without_inserted_casts(p),
               StaticsBase.without_inserted_casts(bound),
             ) => body
    | _ => def
    };
  /* A capitalized variable parameter cannot be written as `fun X`:
     it would be a constructor pattern. Put the parameter back on
     the module name. MPat.of_pat prints that binder as a module. */
  let shown_binding = (p: Pat.t, def) => {
    let def = shown_def(p, def);
    let rec header = (name: Pat.t, fn: Exp.t) => {
      let at = (term: Pat.term): Pat.t => {
        term,
        annotation: fn.annotation,
      };
      switch (fn.term) {
      | TypFun(tp, body, _) => header(at(TypeParams(name, tp)), body)
      | Fun(arg, body, ty, _) =>
        let arg =
          switch (ty) {
          | None => arg
          | Some(t) =>
            IdTagged.fresh_deterministic(
              Exp.rep_id(fn),
              Asc(arg, t): Pat.term,
            )
          };
        let name = at(Ap(name, arg));
        switch (header(name, body)) {
        | None when List.exists(Pat.bound_vars(arg), ~f=Token.is_ctr) =>
          Some((name, body))
        | more => more
        };
      /* A normal function can be written out as it stands. */
      | _ => None
      };
    };
    switch (p.term) {
    | Var(x) when Token.is_ctr(x) || MPat.names_module(p) =>
      Option.value(header(p, def), ~default=(p, def))
    | _ => (p, def)
    };
  };
  let f_exp = (continue: Exp.t => Exp.t, e: Exp.t) => {
    let e = continue(e);
    switch (e.term) {
    | Closure(_, x)
    | DynamicErrorHole(x, _)
    | Filter(Residue(_), x) => x
    | Filter(Filter(_), x) when !settings.show_filters => x
    | Asc(x, _) when hidden_asc => x
    | Fun(p, body, Some(_), name) when hidden_asc => {
        ...e,
        term: Fun(p, body, None, name),
      }
    /* A bare minus reads as integer negation until statics. Where the
       operand cannot settle it, subtract from negative zero to preserve
       the sign even for 0.0. */
    | UnOp(Float(Minus), x) when !is_float_by_form(x) =>
      let zero = IdTagged.FreshGrammar.Exp.(un_op(Int(Minus), float(0.0)));
      {
        ...e,
        term: BinOp(Float(Minus), zero, x),
      };
    | Let(p, def, body) =>
      let (p, def) = shown_binding(p, def);
      {
        ...e,
        term: Let(p, def, body),
      };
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
  let f_mod = (continue: Mod.t => Mod.t, item: Mod.t) => {
    let item = continue(item);
    let term: Mod.term =
      switch (item.term) {
      | ModLet(q, p, def) =>
        let (p, def) = shown_binding(p, def);
        ModLet(q, p, def);
      | ModRenamed(labels, p, def) =>
        ModRenamed(labels, p, shown_def(p, def))
      | ModuleMod(_)
      | ModType(_)
      | ModExp(_)
      | ModVal(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => item.term
      };
    {
      ...item,
      term,
    };
  };
  let rec f_sig = (continue: Sig.t => Sig.t, item: Sig.t) =>
    switch (item.term) {
    /* The types its pattern ascribes are the item's own (see
       parenthesize_sig_item), so f_pat is not for that pattern. What is in
       these types is as in any other. */
    | SigLet(_) =>
      Sig.map_term(
        ~f_exp=(_, e) => Exp.map_term(~f_exp, ~f_pat, ~f_mod, ~f_sig, e),
        ~f_typ=(_, t) => Typ.map_term(~f_exp, ~f_pat, ~f_mod, ~f_sig, t),
        item,
      )
    | SigModule(_)
    | SigType(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => continue(item)
    };
  /* Even a hidden quantifier binds the names printed in its body.
     In particular an alias in Option(X) can stand for such a name.
     Cut types before visiting the term place by place. */
  any
  |> any_without_idle_casts(~settings)
  |> called
  |> (
    any =>
      settings.show_implicit_quantifiers
        ? any : ImplicitQuantification.strip_any(any)
  )
  |> (any => settings.cut_types ? Any.with_types_cut(any) : any)
  |> Any.written_apart
  |> Any.map_term(~f_exp, ~f_pat, ~f_mod, ~f_sig);
};
let displayed = (~settings, any) =>
  displayed_by(~called=Naming.any(in_scope_everywhere), ~settings, any);
let segment_of_any =
    (~called, ~already_paren=false, ~settings: Settings.t, any: Any.t)
    : Segment.t => {
  let ready =
    switch (any) {
    | Exp(x)
        when
          settings.inline
          && settings.secondary == AutoFormat
          && !settings.project_tables =>
      complete_data(x)
    /* Only closed data expressions get the shortcut. */
    | _ => false
    };
  let written = ready ? any : displayed_by(~called, ~settings, any);
  let any =
    parenthesize_any(
      ~parenthesization=settings.parenthesization,
      ~already_paren,
      ~show_filters=settings.show_filters,
      ~show_ascriptions=settings.show_ascriptions,
      written,
    );
  let seg = any_to_pretty(~settings, any) |> PrettySegment.select;
  uniquify_repeated_tiles(
    ready ? seg : finish(~settings, ~written, any, seg),
  );
};

let any_to_segment =
    (~already_paren=false, ~settings: Settings.t, ~ctx: Ctx.t, any: Any.t)
    : Segment.t =>
  segment_of_any(~already_paren, ~settings, ~called=Naming.any(ctx), any);

let read_exp_to_segment = (~settings: Settings.t, exp: Exp.t): Segment.t =>
  segment_of_any(~settings, ~called=Fn.id, Exp(exp));

let exp_to_segment =
    (~already_paren=false, ~settings: Settings.t, ~ctx: Ctx.t, exp: Exp.t)
    : Segment.t =>
  any_to_segment(~already_paren, ~settings, ~ctx, Exp(exp));
