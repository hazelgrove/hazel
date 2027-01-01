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
    | Structural /* Only emit parens that exist in term structure (for round-tripping) */
    | Tuples; /* As Structural, and those that a tuple lacks: without them it is none */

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
       values print canonically (a computed value has no lexeme, so
       using the ones that copied values keep would render results
       inconsistently). Hole and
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
    /* Share the printed suffix of a chain when nothing follows it. */
    let content =
      List.is_empty(after) ? content : content @ secondary_to_segment(after);
    secondary_to_segment(before) @ content;
  | AutoFormat => content
  };

let after_name_to_segment =
    (~secondary: Settings.secondary_handling, after_name): Segment.t =>
  switch (secondary) {
  | PreserveExact => secondary_to_segment(after_name)
  | AutoFormat => []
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
  | ([], []) => fallback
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
let operator_precedence = ((form, sort): (Form.t, Sort.t)): Precedence.t => {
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

/* A stranded application keeps its argument in parens, or as a unit
   for an empty argument list (MakeTerm.kids_of_unsorted). */
let is_postfix_piece = (piece: Any.t) =>
  switch (piece) {
  | Exp({ term: Parens(_) | Tuple([]), annotation })
  | Pat({ term: Parens(_) | Tuple([]), annotation })
  | TPat({ term: Parens(_), annotation }) =>
    IdTagged.IdTag.is_hole_parens(annotation)
  | Typ(t) =>
    switch (Grammar.written(t)) {
    | { term: Parens(_) | Prod([]), annotation } =>
      IdTagged.IdTag.is_hole_parens(annotation)
    /* Only parentheses and the empty product can carry hole parentheses. */
    | _ => false
    }
  /* No other piece can stand for postfix parentheses. */
  | _ => false
  };

let is_hole_application = pieces =>
  switch (pieces) {
  | [_, arg] => is_postfix_piece(arg)
  | _ => false
  };

/* The sort at which a hole's operator was read: that of the operand before it,
   which can be another than the hole's. In `1 + a:() el 1:Int` the `+` is an
   expression's in a type's hole, in `1:(a + b:Int)` it is a type's in an
   expression's. */
let operator_sort = (sort: Sort.t, pieces: list(Any.t)): Sort.t =>
  switch (pieces) {
  | [Exp(_), _, ..._] => Exp
  | [Pat(_), _, ..._] => Pat
  | [Typ(_), _, ..._] => Typ
  /* the hole's own sort is all that is known */
  | _ => sort
  };

/* Only shared infix forms need disambiguation by their operands. A
   stranded delimiter (`1:a -> 1(z)`) keeps the printed fallback mold. The start
   of a keyword has a form at every sort, so where the operands have an
   operator of that name, it is that one: the `-` of `2 - 1:? el x` is a minus
   in a type's hole, and not the start of `->`. */
let hole_infix = (sort, pieces, op) => {
  let host = infix_op_form(sort, op);
  let inferred = operator_sort(sort, pieces);
  switch (host) {
  | (Tok(_), _) => host
  | _ when Sort.equal(inferred, sort) => host
  | (TokInfix(_), _) =>
    switch (infix_op_form(inferred, op)) {
    | (TokInfix(_) | Tok(_), _) => host
    | operator => operator
    }
  | _ => infix_op_form(inferred, op)
  };
};

/* Whether a hole's operator is a term's also between types: it ends a type
   before it (`x:a == y`). */
let operator_ends_type =
    (~before_term=false, ann: IdTagged.IdTag.t, pieces: list(Any.t)): bool =>
  Option.exists(op_lexeme(ann), ~f=op =>
    switch (hole_infix(Sort.Typ, pieces, op)) {
    /* the start of a keyword, which has a form at every sort */
    | (TokInfix(_), _) => false
    | (form, sort) =>
      (Sort.equal(sort, Exp) || Sort.equal(sort, Pat))
      /* `:` ends the type on its left, but still reads a type on its
         right. Parens there could start another type parameter. */
      && (
        !before_term
        || !Sort.equal(snd(Form.mold_of(form, sort).nibs).sort, Typ)
      )
    }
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
  | (Some(op), [_]) => prefix_operator_precedence(sort, op)
  | (Some(op), _) => operator_precedence(hole_infix(sort, pieces, op))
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
    (
      ~settings: Settings.t,
      ~as_literal=false,
      ann: IdTagged.IdTag.t,
      c: Atom.t,
    )
    : string => {
  /* In patterns, PreserveExact prints, and expressions where the builtin name
     is shadowed, `infinity`/`neg_infinity` cannot stand for the float value:
     spell it as an overflowing float literal instead. */
  let canonical =
    switch (as_literal, c) {
    | (true, Float(f)) when Float.is_inf(f) =>
      Float.ieee_negative(f) ? "-1e309" : "1e309"
    | (false, _)
    | (true, Int(_) | SInt(_) | Nat(_) | Float(_) | Bool(_) | String(_)) =>
      Atom.to_literal(c)
    };
  switch (settings.use_literal_lexemes ? ann.lexeme : None) {
  | Some(l) =>
    let valid =
      switch (c) {
      | Int(i) => Option.exists(Token.int_value(l), ~f=Bigint.equal(i))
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
type sides = {
  open_at: Direction.t => option(Precedence.t),
  ends_in_type: unit => bool,
};
let closed = {
  open_at: _ => None,
  ends_in_type: () => false,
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

/* Type visits in before_type and holds_other_sort, for the work tests. */
let types_searched = ref(0);

/* Whether a token ends the type it stands in, as a number does: it has a form
   in an expression and none in a type, so what follows it is no type's either
   (the `=` of `1 : rec t -> 2.5 = ?`). */
let token_ends_type = (token: Token.t): bool =>
  List.is_empty(Form.remold_candidates([token], Typ))
  && !List.is_empty(Form.remold_candidates([token], Exp));

/* Whether what follows a type is read as part of it: not after such a token. */
let rec stays_type = (typ: Typ.t): bool =>
  switch (Typ.written_term(typ)) {
  | Unknown(Hole(Invalid(token))) => !token_ends_type(token)
  | Unknown(Hole(MultiHole(pieces))) =>
    switch (List.last(pieces)) {
    | Some(Typ(t)) => stays_type(t)
    | Some(
        Exp(_) | Pat(_) | TPat(_) | Rul(_) | Drv(_) | Mod(_) | Sig(_) | Hyp(_) |
        MPat(_) |
        Label(_) |
        Any(_),
      )
    | None => true
    }
  | Arrow(_, t)
  | ProdExtension(_, t)
  | Rec(_, t)
  | Poly(_, t)
  | TypAbs(_, t) => stays_type(t)
  | Unknown(Hole(EmptyHole) | Erased(_) | Dynamic | Internal | SynSwitch)
  | Var(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Deferral
  | Parens(_)
  | Projector(_)
  | List(_)
  | Prod(_)
  | Path(_)
  | ProdProjection(_)
  | Sum(_)
  | TypParamAp(_)
  | TypTuple(_)
  | TypeMember(_)
  | Sig(_) => true
  };

/* Use Precedence.re to work out where your construct goes here. Read off terms
   that have their parens already: whatever is left bare inside one binds at
   least as tightly as its own operator, except in a hole. */
let rec sides = (piece: Any.t): sides => {
  let ending = (last: Any.t, edges) => {
    ...edges,
    ends_in_type: () =>
      switch (last) {
      | Typ(t) => stays_type(t)
      | _ => sides(last).ends_in_type()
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
  /* A negative number cut by Abbreviate, `-1.2…e19`, is held as a name. */
  | Exp({ term: Var(s), _ })
  | Pat({ term: Var(s), _ }) when String.is_prefix(s, ~prefix="-") =>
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
    | Dot(_, l) => before_field(Precedence.dot, l)
    | Asc(_, t) => ending(Typ(t), before_type(Precedence.asc, t))
    | Seq(_, r) => ending(Exp(r), infix(Precedence.semi))
    | Ap(Reverse, r, _) => ending(Exp(r), infix(Precedence.eqs))
    | Tuple([]) => closed
    | Tuple(es) =>
      /* Whatever it ends in: it has parens before another piece. */
      infix(List.length(es) == 1 ? Precedence.lab : Precedence.comma)
    | Ap(Forward, _, _)
    | TypAp(_)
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
    | Module(_)
    | Match(_) => closed

    | MultiHole(pieces) => hole_sides(Sort.Exp, e.annotation, pieces)
    }
  | Pat(p) =>
    switch (p.term) {
    | Qualified(_, l) => before_field(Precedence.dot, l)
    | Cons(_, r) => ending(Pat(r), infix(Precedence.cons))
    | Asc(_, t) => ending(Typ(t), before_type(Precedence.asc, t))
    | Tuple([]) => closed
    | Tuple(ps) =>
      infix(List.length(ps) == 1 ? Precedence.lab : Precedence.comma)
    | TypeParams(_)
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
    switch (Typ.written_term(t)) {
    | Path(Literal(_) | Hidden(_) | This) => closed
    | Path(Call(_) | Instantiate(_)) => postfix(Precedence.type_dot)
    | Path(Narrow(_, t)) => before_type(Precedence.asc, t)
    | Path(Select(_, _, l))
    | ProdProjection(_, l) => before_field(Precedence.type_dot, l)
    | ProdExtension(_, t) => before_type(Precedence.ap, t)
    | Prod([]) => closed
    | Prod([_]) => infix(Precedence.lab)
    | Prod(_) => infix(Precedence.comma)
    | Arrow(_, t) => before_type(Precedence.type_arrow, t)
    | Sum([]) => closed // the atomic token Void
    | Sum(variants)
        when ConstructorMap.has_leading_plus(~ids=Typ.ids(t), variants) =>
      prefix(Precedence.or_)
    | Sum(_) => infix(Precedence.type_plus)
    | TypTuple([]) => closed
    | TypTuple(_) => infix(Precedence.comma)
    | TypParamAp(_) => postfix(Precedence.type_sum_ap)
    | Rec(_)
    | Poly(_)
    | TypAbs(_) => prefix(Precedence.fun_)
    | Unknown(
        Hole(Invalid(_) | EmptyHole) | Erased(_) | Dynamic | Internal |
        SynSwitch,
      )
    | Deferral
    | TypeMember(_)
    | Var(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Parens(_)
    | Projector(_)
    | List(_)
    | Sig(_) => closed
    | Unknown(Hole(MultiHole(pieces))) =>
      hole_sides(Sort.Typ, Grammar.written(t).annotation, pieces)
    }
  | TPat(tp) =>
    switch (tp.term) {
    | Nonrec(_) => prefix(Precedence.fun_)
    | Param(_) => postfix(Precedence.ap)
    | Tuple(_) => infix(Precedence.comma)
    | Parens(_)
    | Var(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole([]) => closed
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
  | Hyp(_)
  | MPat(_)
  | Any(_) => closed
  };
}
/* An ascription, extension or arrow can leave a looser operator
   open inside its type. */
and before_type = (operator: Precedence.t, t: Typ.t): sides => {
  ...closed,
  open_at:
    fun
    | Left => Some(operator)
    | Right => {
        incr(types_searched);
        looser(Some(operator), sides(Typ(t)).open_at(Right));
      },
}
/* So can the hole in place of a field: `(x.a === -1)(y)`. */
and before_field = (operator: Precedence.t, l: Label.t): sides => {
  ...closed,
  open_at:
    fun
    | Left => Some(operator)
    | Right => looser(Some(operator), sides(Label(l)).open_at(Right)),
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
  let ends_in_type = () =>
    switch (sort, List.last(pieces)) {
    | (Exp | Pat, Some(Typ(t))) => stays_type(t)
    | (Exp | Pat, Some(Exp(_) | Pat(_))) => Lazy.force(last).ends_in_type()
    | _ => false
    };
  {
    open_at,
    ends_in_type,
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
/* Whether a type holds a piece that was read as an expression or a pattern,
   the sort around the type, as `1()` is in `x:1()`. In parens the reader takes
   everything for a type, and there `1()` is two pieces. So such a type gets
   only the parens that its grouping needs. A binder's body goes on after a token
   that ends the type, `rec t -> 2.5`, and in parens it would not. */
let rec holds_other_sort = (~in_binder=false, typ: Typ.t): bool => {
  incr(types_searched);
  let holds = holds_other_sort(~in_binder);
  switch (Typ.written_term(typ)) {
  | Unknown(Hole(Invalid(token))) => in_binder && token_ends_type(token)
  | Unknown(Hole(MultiHole(pieces))) =>
    List.exists(
      pieces,
      ~f=
        fun
        | Exp(_)
        | Pat(_) => true
        | Typ(t) => holds(t)
        | TPat(_)
        | Rul(_)
        | Drv(_)
        | Mod(_)
        | Sig(_)
        | Hyp(_)
        | MPat(_)
        | Label(_)
        | Any(_) => false,
    )
  | Rec(_, t)
  | Poly(_, t)
  | TypAbs(_, t) => holds_other_sort(~in_binder=true, t)
  | Prod(entries) =>
    List.exists(entries, ~f=entry => holds(TupleEntry.value(entry)))
  | Path(Literal(_) | Hidden(_) | This) => false
  | Path(Call(t1, t2) | Instantiate(t1, t2) | Narrow(t1, t2)) =>
    holds(t1) || holds(t2)
  | Path(Select(t, _, _))
  | ProdProjection(t, _)
  | TypParamAp(t, _) => holds(t)
  | Arrow(t1, t2)
  | ProdExtension(t1, t2) => holds(t1) || holds(t2)
  | Sum(variants) =>
    List.exists(
      variants,
      ~f=
        fun
        | ConstructorMap.BadEntry(t) => holds(t)
        | Variant(_) => false,
    )
  /* Atomic, or in brackets of its own, which the outer ones don't change */
  | Unknown(Hole(EmptyHole) | Erased(_) | Dynamic | Internal | SynSwitch)
  | Deferral
  | Var(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Parens(_)
  | Projector(_)
  | List(_)
  | TypTuple(_)
  | TypeMember(_)
  | Sig(_) => false
  };
};

/* Deliberately looser than any operator, so that a sum is in parentheses
   wherever it is an operand: `+ A -> B` is a sum of an arrow, and `A + B -> C`
   is no better to read. Between delimiters, as in `[A + B]`, it is bare. So is a
   binder, but for whoever reads it not in a tuple: `((poly t -> t), Int)`. */
let external_precedence_typ = (typ: Typ.t): Precedence.t =>
  switch (Typ.written_term(typ)) {
  | _ when holds_other_sort(typ) => external_precedence(Typ(typ))
  | Sum([_, ..._]) => Precedence.mod_seq
  | Rec(_)
  | Poly(_)
  | TypAbs(_) => Precedence.fun_
  /* the table has the others */
  | _ => external_precedence(Typ(typ))
  };

/* Conditional parenthesization helpers.
   With Defensive: add parens based on precedence comparison (original behavior).
   With Structural or Tuples: never add parens here; only explicit Parens nodes in the term are emitted. */
let paren_at =
    (
      ~parenthesization: Settings.parenthesization,
      internal_precedence: Precedence.t,
      exp: Exp.t,
    )
    : Exp.t =>
  switch (parenthesization) {
  | Structural
  | Tuples => exp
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
  | Structural
  | Tuples => exp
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
  | Structural
  | Tuples => pat
  | Defensive =>
    if (external_precedence(Pat(pat)) < internal_precedence) {
      pat;
    } else {
      switch (pat.term) {
      /* When only the type crosses the boundary, close it there. Around
         the pattern, parens would also change how a trailing term reads
         (the body of the function in `{ let x : fun y -> y : z }`). */
      | Asc(p, t) when Precedence.asc < internal_precedence => {
          ...pat,
          term: Asc(p, Typ.fresh(Parens(t))),
        }
      | _ => Pat.fresh(Parens(pat))
      };
    }
  };

let paren_pat_assoc_at =
    (
      ~parenthesization: Settings.parenthesization,
      internal_precedence: Precedence.t,
      pat: Pat.t,
    )
    : Pat.t =>
  switch (parenthesization) {
  | Structural
  | Tuples => pat
  | Defensive =>
    external_precedence(Pat(pat)) > internal_precedence
      ? Pat.fresh(Parens(pat)) : pat
  };

/* A function's parameter. One ascribed a type that would take in the function's
   arrow gets parens, `fun (x : fun y -> y) -> x`: around the type alone they
   would change how its terms read. */
let paren_param =
    (~parenthesization: Settings.parenthesization, pat: Pat.t): Pat.t =>
  switch (parenthesization) {
  | Defensive when external_precedence(Pat(pat)) >= Precedence.fun_ =>
    Pat.fresh(Parens(pat))
  | Defensive
  | Structural
  | Tuples => pat
  };

let paren_typ_at =
    (
      ~parenthesization: Settings.parenthesization,
      internal_precedence: Precedence.t,
      typ: Typ.t,
    )
    : Typ.t =>
  switch (parenthesization) {
  | Structural
  | Tuples => typ
  | Defensive =>
    external_precedence_typ(typ) >= internal_precedence
      ? Typ.fresh(Parens(typ)) : typ
  };

/* The hole made of pieces that a type is, or that its last part is: the `a ; b`
   of `poly t -> a ; b`. */
let rec last_pieces = (typ: Typ.t): option((IdTagged.IdTag.t, list(Any.t))) =>
  switch (Typ.written_term(typ)) {
  | Unknown(Hole(MultiHole(pieces))) =>
    Some((Grammar.written(typ).annotation, pieces))
  | Rec(_, t)
  | Poly(_, t)
  | TypAbs(_, t)
  | Arrow(_, t)
  | ProdExtension(_, t) => last_pieces(t)
  /* no other type ends in one that takes no parentheses */
  | _ => None
  };

/* Whether a type ends in what would be items of its own in a module or a
   signature. */
let ends_in_items = (typ: Typ.t): bool =>
  Option.exists(last_pieces(typ), ~f=((ann, pieces)) =>
    reads_as_items(ann, pieces)
  );

/* Parens around a piece, whatever binds in it. Sorts without parens stay as
   they are. */
let enclose = (piece: Any.t): Any.t =>
  switch (piece) {
  | Exp(e) => Exp(Exp.fresh(Parens(e)))
  | Pat(p) => Pat(Pat.fresh(Parens(p)))
  | Typ(t) => Typ(Typ.fresh(Parens(t)))
  | TPat(t) => TPat(TPat.fresh(Parens(t)))
  | Rul(_)
  | Drv(_)
  | Mod(_)
  | Sig(_)
  | Hyp(_)
  | MPat(_)
  | Label(_)
  | Any(_) => piece
  };

/* A type with parens around what would be items at the end of the hole that it
   ends in. In parens as a whole `1 = (Int  a.b)` would be a labeled tuple. */
let rec paren_last_piece = (typ: Typ.t): Typ.t => {
  let at = (term: Typ.term) =>
    Grammar.typ({
      ...Grammar.written(typ),
      term,
    });
  switch (Typ.written_term(typ)) {
  | Unknown(Hole(MultiHole(pieces))) =>
    let close = (piece: Any.t) =>
      switch (piece) {
      | Exp({ term: MultiHole(inner), annotation })
          when reads_as_items(annotation, inner) =>
        enclose(piece)
      | Typ(t) =>
        switch (Grammar.written(t)) {
        | { term: Unknown(Hole(MultiHole(inner))), annotation }
            when reads_as_items(annotation, inner) =>
          enclose(piece)
        /* Only a multi-hole that reads as items needs this enclosure. */
        | _ => piece
        }
      /* any other piece ends no item, or not here */
      | _ => piece
      };
    let last = List.length(pieces) - 1;
    at(
      Unknown(
        Hole(
          MultiHole(
            List.mapi(pieces, ~f=(i, p) => i == last ? close(p) : p),
          ),
        ),
      ),
    );
  | Rec(p, t) => at(Rec(p, paren_last_piece(t)))
  | Poly(p, t) => at(Poly(p, paren_last_piece(t)))
  | TypAbs(p, t) => at(TypAbs(p, paren_last_piece(t)))
  | Arrow(l, t) => at(Arrow(l, paren_last_piece(t)))
  | ProdExtension(l, t) => at(ProdExtension(l, paren_last_piece(t)))
  /* as last_pieces: no other type ends in such a hole */
  | _ => typ
  };
};

/* Whether a piece is a type, or a hole with one among its pieces: the `a.b` of
   `(:: a.b)`, which a type's parentheses hold. */
let rec has_type_piece = (piece: Any.t): bool =>
  switch (piece) {
  | Typ(_) => true
  | Exp({ term: MultiHole(pieces), _ }) =>
    List.exists(pieces, ~f=has_type_piece)
  | Exp({ term: Parens(e), _ }) => has_type_piece(Exp(e))
  /* A type in any other term is where that term has one, in parentheses or
     not. */
  | _ => false
  };

/* Whether an operator that no type has ends a type before some of its pieces
   that are types. Where no delimiter closes the type, they would be read as
   terms. */
let rec is_cut_short = (typ: Typ.t): bool =>
  switch (Typ.written_term(typ)) {
  | Unknown(Hole(MultiHole(pieces))) =>
    operator_ends_type(
      ~before_term=true,
      Grammar.written(typ).annotation,
      pieces,
    )
    && List.exists(List.drop(pieces, 1), ~f=has_type_piece)
    || List.exists(pieces, ~f=piece =>
         Option.exists(Any.is_typ(piece), ~f=is_cut_short)
       )
  | Rec(_, t)
  | Poly(_, t)
  | TypAbs(_, t)
  | Arrow(_, t)
  | ProdExtension(_, t) => is_cut_short(t)
  /* as last_pieces: no other type ends in one that takes no parentheses */
  | _ => false
  };

/* Whether the `=` of a `type` item, its only other delimiter, is missing */
let lacks_equals = (item: IdTagged.t(_)): bool =>
  !List.is_empty(item.annotation.incomplete);

/* The type of a `type` item. No delimiter ends it, so `{ type t = (a  b) }`
   and `{ type t = (:: a.b) }` keep their parens. [lacks_equals]: the `=` of a
   `type` item is still to be typed. After the binder alone, as in
   `{ type t x:Bool`, parens would read as its parameters. */
let paren_item_typ =
    (
      ~parenthesization: Settings.parenthesization,
      ~lacks_equals: bool,
      typ: Typ.t,
    ) =>
  switch (parenthesization) {
  | Defensive when ends_in_items(typ) || !lacks_equals && is_cut_short(typ) =>
    Typ.fresh(Parens(typ))
  | Defensive => paren_last_piece(typ)
  | Structural
  | Tuples => typ
  };

/* The type that a form of an expression closes with `closer`. Pieces are safe at
   its end only where that delimiter is written, and is not what joins them:
   `type t = (a : a)` that lacks its `in`, and `f @< (a > b) >`. */
let paren_closed_typ =
    (
      ~parenthesization: Settings.parenthesization,
      ~closer: string,
      form: IdTagged.IdTag.t,
      typ: Typ.t,
    )
    : Typ.t =>
  switch (parenthesization, last_pieces(typ)) {
  | (Defensive, Some((ann, _)))
      when !List.is_empty(form.incomplete) || op_lexeme(ann) == Some(closer) =>
    Typ.fresh(Parens(typ))
  /* the delimiter is where the type ends */
  | _ => paren_typ_at(~parenthesization, Precedence.min, typ)
  };

let paren_typ_assoc_at =
    (
      ~parenthesization: Settings.parenthesization,
      internal_precedence: Precedence.t,
      typ: Typ.t,
    )
    : Typ.t =>
  switch (parenthesization) {
  | Structural
  | Tuples => typ
  | Defensive =>
    external_precedence_typ(typ) > internal_precedence
      ? Typ.fresh(Parens(typ)) : typ
  };

/* An annotation with nothing after it that could be read as more of the type.
   It reads bare, but for a `+` right after the `:` and for a hole between two
   types, which would end it. */
let paren_last_typ = (~parenthesization, t: Typ.t): Typ.t => {
  let ends_early =
    switch (Typ.written_term(t)) {
    | Unknown(Hole(MultiHole(_))) => true
    | _ => Equality.has_leading_plus(t)
    };
  paren_typ_at(
    ~parenthesization,
    ends_early ? Precedence.asc : Precedence.min,
    t,
  );
};

/* A type on one side of an operator: only what it leaves open towards the
   operator competes with it. [parens] is for a type that reads the same in
   parens, and may ask for more of them than the grouping needs. */
let paren_typ_beside =
    (
      ~parenthesization: Settings.parenthesization,
      ~side: Direction.t,
      ~parens: Typ.t => Typ.t,
      operator: Precedence.t,
      typ: Typ.t,
    )
    : Typ.t =>
  switch (parenthesization) {
  | Defensive when holds_other_sort(typ) =>
    let loses_operand = p =>
      switch (side) {
      /* A type's operators bind more tightly than what a term leaves open. */
      | Left => true
      | Right => !Precedence.right_takes_operand(~left=operator, ~right=p)
      };
    Option.exists(
      sides(Typ(typ)).open_at(Direction.toggle(side)),
      ~f=loses_operand,
    )
      ? Typ.fresh(Parens(typ)) : typ;
  | Defensive
  | Structural
  | Tuples => parens(typ)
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
    /* In x:a() + 1 the unit following the type belongs to the left
       operand of +. Closing the ascription changes its reading. */
    | Tuple([]) => true
    /* A list molded at type sort keeps its body as a single type
       inside an expression hole (MakeTerm.exp_term). */
    | ListLit(([{ term: MultiHole([Typ(_)]), _ }], _)) => true
    /* So do the braces of a signature. */
    | Module([{ term: ModExp({ term: MultiHole([Sig(_)]), _ }), _ }, ..._]) =>
      true
    /* A literal is no type, so it reads the same after one (`x:Int  2`). */
    | Atom(Int(_) | SInt(_) | Nat(_) | Float(_) | String(_)) =>
      external_precedence(Exp(e)) == Precedence.max
    /* Nor do these start with anything a type could go on with. */
    | Atom(Bool(_))
    | Undefined
    | LivelitName(_)
    | DrvQuote(_)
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
    /* A token with no mold in either sort can be recovered as
       an invalid expression in a label even after an ascription.
       Closing that ascription can turn a type's = into a tuple. */
    | Invalid(_) => true
    | MultiHole([])
    | ListLit(_)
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
  | Pat(p) =>
    /* As for an expression */
    switch (p.term) {
    | Cons(l, _)
    | Asc(l, _)
    | TypeParams(l, _)
    | Ap(l, _) => starts_in_type(Pat(l))
    | Qualified(e, _) => starts_in_type(Exp(e))
    | MultiHole([first, ..._]) => starts_in_type(first)
    | Tuple([]) => true
    | ListLit([{ term: MultiHole([Typ(_)]), _ }]) => true
    | Atom(Bool(_)) => true
    | Atom(Int(_) | SInt(_) | Nat(_) | Float(_) | String(_)) =>
      external_precedence(Pat(p)) == Precedence.max
    /* `undefined` and a livelit's name, which only an expression has */
    | Invalid(t) => Token.is_undefined(t) || Token.is_livelit(t)
    | MultiHole([])
    | ListLit(_)
    | Tuple(_)
    | EmptyHole
    | Wild
    | Var(_)
    | Constructor(_)
    | LabelLit(_)
    | Parens(_)
    | Projector(_) => false
    }
  | Label({ term: MultiHole([first, ..._]), _ }) => starts_in_type(first)
  | Label({
      term:
        MultiHole([]) | Label(_) | ExplicitNonlabel | Invalid(_) | EmptyHole,
      _,
    })
  | TPat(_)
  | Rul(_)
  | Drv(_)
  | Mod(_)
  | Sig(_)
  | Hyp(_)
  | MPat(_)
  | Any(_) => false
  };

/* Does this operand keep its grouping beside the operator? */
let reads_bare = (operator, side: Direction.t, open_: option(Precedence.t)) =>
  switch (side, open_) {
  | (_, None) => true
  | (Right, Some(p)) =>
    Precedence.right_takes_operand(~left=operator, ~right=p)
  | (Left, Some(p)) =>
    !Precedence.right_takes_operand(~left=p, ~right=operator)
  };

/* A hole's pieces are operands of the operator printed between them. One takes
   parens where it leaves an operator open that binds looser than the one beside
   it, or as tightly on the side the two don't associate to. Any other reads the
   same bare, and has to stay bare: parens after grout would read as a call
   (`x  a  fun y -> y`), and what is in them reads at the sort around the hole,
   where the piece did not (`y === z` in `fun x === y === z -> 1` is an
   expression, `(y === z)` a pattern). */
let paren_juxtaposed =
    (
      ~parenthesization: Settings.parenthesization,
      ~sort: Sort.t,
      ~operator=?,
      ann: IdTagged.IdTag.t,
      pieces: list(Any.t),
    )
    : list(Any.t) => {
  let operator =
    Option.value_or_thunk(operator, ~default=() =>
      hole_precedence(sort, ann, pieces)
    );
  let after_operator = i =>
    i > 0 || List.length(pieces) == 1 && Option.is_some(op_lexeme(ann));
  let last = List.length(pieces) - 1;
  /* A `+` ends a type that stands in an expression (MakeTerm), so a sum there
     was in parens, alone or among the pieces of a type: the `(A + a)` of
     `x:u t(A + a)` and of `x:u t(A + a) Int`. */
  let rec ends_at_plus = (piece: Any.t) =>
    switch (piece) {
    /* `Void`, the sum of nothing, has no `+`. */
    | Typ(ty) =>
      switch (Typ.written_term(ty)) {
      | Sum(variants) => !List.is_empty(variants)
      | Unknown(Hole(MultiHole(pieces))) =>
        List.exists(pieces, ~f=ends_at_plus)
      | Rec(_, t)
      | Poly(_, t)
      | TypAbs(_, t) => ends_at_plus(Typ(t))
      /* Other forms cannot expose a trailing plus here. */
      | _ => false
      }
    /* no other piece has a type's `+` outside parens */
    | _ => false
    };
  let operand = (i, piece: Any.t) => {
    let edges = sides(piece);
    let open_at = edges.open_at;
    /* In a type hole, an operand such as the 1 of `A === (1)`
       would be a term if the parentheses came off. */
    let loses_sort =
      switch (piece) {
      | Typ(ty) =>
        switch (Typ.written_term(ty)) {
        | Unknown(Hole(Invalid(token))) =>
          Sort.equal(sort, Typ)
          && after_operator(i)
          && token_ends_type(token)
        /* This ambiguity concerns invalid tokens that could parse as terms. */
        | _ => false
        }
      | _ => false
      };
    !(Sort.equal(sort, Exp) && ends_at_plus(piece))
    && !loses_sort
    && (!after_operator(i) || reads_bare(operator, Right, open_at(Left)))
    && (i == last || reads_bare(operator, Left, open_at(Right)))
      ? (piece, edges) : (enclose(piece), closed);
  };
  let rec close_types = (~after_type, pieces) =>
    switch (pieces) {
    /* A piece ending in a type would take in the pieces after it
       (`x:[Bool]  [1, 2]` reads `[1, 2]` into the type). A type is a piece of a
       term's hole only where it follows a type (the `y` of
       `fun x : Int  y -> 1`): parens would give it a term to follow.
       For the same reason, parentheses after that type piece
       would be read as a type application: `x : A B y : C f @< D >`. */
    | [(piece, edges), (next, _) as pair, ...rest] =>
      let ends = edges.ends_in_type();
      let close = !after_type && ends && !starts_in_type(next);
      [
        close ? enclose(piece) : piece,
        ...close_types(
             ~after_type=ends && !close || Option.is_some(Any.is_typ(piece)),
             [pair, ...rest],
           ),
      ];
    | [(piece, _)] => [piece]
    | [] => []
    };
  switch (parenthesization) {
  | Structural
  | Tuples => pieces
  | Defensive =>
    let operands = List.mapi(pieces, ~f=operand);
    /* In a type binder a `:` is no ascription, and no type goes on after it. */
    operator_ends_type(ann, pieces) || Sort.equal(sort, TPat)
      ? List.map(operands, ~f=fst) : close_types(~after_type=false, operands);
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

/* A gap joining expressions in an item binds with mod_gap. Putting
   parens around the run would make it bind as expression grout.
   In particular, the right piece of `{ 1 z=2` is the whole tuple,
   just as it is after a stranded keyword in `module M:S {let x=1} in e`. */
let item_gap = (e: Exp.t): bool =>
  switch (e.term) {
  | MultiHole([_, _, ..._] as pieces) =>
    Option.is_none(op_lexeme(e.annotation))
    /* A semicolon needs an enclosing expression. Within that
       expression the gap again has concave grout precedence. */
    && List.for_all(
         pieces,
         ~f=
           fun
           | Exp({ term: Seq(_) | Parens(_), _ }) => false
           | Exp(_) as p => !is_postfix_piece(p)
           | _ => false,
       )
  | _ => false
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
  Grammar.map_program(
    ~body_of=Grammar.program_body,
    (map_body, line) =>
      parenthesize_node(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        ~already_paren=already_paren && phys_equal(line, exp),
        map_body,
        line,
      ),
    exp,
  );
}
and parenthesize_node =
    (
      ~parenthesization,
      ~show_filters,
      ~show_ascriptions,
      ~already_paren,
      map_body,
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
  let should_auto_wrap_tuple = parenthesization != Structural;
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
      map_body(x),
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
      parenthesize(e) |> paren_assoc_at(Precedence.ap),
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
      List.map(es, ~f=e =>
        switch (e.term) {
        /* The whole body, read as one type: see starts_in_type. */
        | MultiHole([Typ(_)]) => parenthesize(e)
        | _ => parenthesize(e) |> paren_at(Precedence.comma)
        }
      ),
      ty,
    ))
    |> rewrap
  | Let(p, e1, e2) =>
    Let(
      parenthesize_pat(p) |> paren_pat_at(Precedence.min),
      parenthesize(e1) |> paren_at(Precedence.min),
      map_body(e2) |> paren_assoc_at(Precedence.let_),
    )
    |> rewrap
  | Theorem(name, thm, e) =>
    Theorem(
      parenthesize_hyp(~parenthesization, ~show_filters, name),
      parenthesize(thm) |> paren_at(Precedence.min),
      map_body(e) |> paren_assoc_at(Precedence.let_),
    )
    |> rewrap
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
      parenthesize_typ(t)
      |> paren_closed_typ(~parenthesization, ~closer="in", exp.annotation),
      map_body(e) |> paren_assoc_at(Precedence.let_),
    )
    |> rewrap
  | Use(t, e) =>
    Use(
      parenthesize_typ(t) |> paren_typ_at(Precedence.min),
      map_body(e) |> paren_assoc_at(Precedence.let_),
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
      parenthesize_typ(tp)
      |> paren_closed_typ(~parenthesization, ~closer=">", exp.annotation),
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
      map_body(e2) |> paren_assoc_at(Precedence.semi),
    )
    |> rewrap
  | Asc(e, t) when show_ascriptions =>
    Asc(
      parenthesize(e) |> paren_assoc_at(Precedence.asc),
      parenthesize_typ(t)
      |> paren_typ_beside(
           ~parenthesization,
           ~side=Right,
           ~parens=paren_typ_at(Precedence.asc),
           Precedence.asc,
         ),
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
    UnOp(Float(Minus), parenthesize(e) |> paren_at(Precedence.neg))
    |> rewrap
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
  /* A lone piece of another sort is in the parentheses that its hole is in. A
     type is one the reader found between brackets (`[1, 2]` in a type hole
     reads its comma as a tuple type's), where it reads back bare. */
  | MultiHole([piece]) when Option.is_none(op_lexeme(exp.annotation)) =>
    MultiHole([
      parenthesize_any(
        ~parenthesization,
        ~already_paren=already_paren || Option.is_some(Any.is_typ(piece)),
        ~show_ascriptions,
        ~show_filters,
        piece,
      ),
    ])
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
      parenthesize(def),
      map_body(body) |> paren_assoc_at(Precedence.let_),
    )
    |> rewrap
  };
}
/* [in_hole]: the item is a piece of an expression's hole, as in
   `{ let x = (1; type t = a; b }`. There a `;` ends no item, so the type can
   hold the `a; b`, and in parentheses would read otherwise. */
and parenthesize_mod_item =
    (
      ~parenthesization: Settings.parenthesization,
      ~in_hole=false,
      ~show_filters: bool,
      ~show_ascriptions: bool,
      item: Mod.t,
    )
    : Mod.t => {
  let parenthesize =
    parenthesize(~parenthesization, ~show_filters, ~show_ascriptions);
  let binder = p =>
    parenthesize_pat(~parenthesization, ~show_filters, ~show_ascriptions, p)
    |> paren_pat_at(~parenthesization, Precedence.min);
  let term: Mod.term =
    switch (item.term) {
    | ModLet(p, e) => ModLet(binder(p), parenthesize(e))
    | ModRenamed(labels, p, e) =>
      ModRenamed(labels, binder(p), parenthesize(e))
    | ModVal(x, e) => ModVal(x, parenthesize(e))
    | ModuleMod(mp, e) =>
      ModuleMod(
        parenthesize_mpat(
          ~parenthesization,
          ~show_filters,
          ~show_ascriptions,
          mp,
        ),
        parenthesize(e),
      )
    | ModExp({ term: MultiHole(xs), _ } as e) when item_gap(e) =>
      let pieces =
        List.map(
          xs,
          ~f=
            parenthesize_any(
              ~parenthesization,
              ~already_paren=true,
              ~show_ascriptions,
              ~show_filters,
            ),
        );
      ModExp({
        ...e,
        term:
          MultiHole(
            paren_juxtaposed(
              ~parenthesization,
              ~sort=Mod,
              ~operator=Precedence.mod_gap,
              e.annotation,
              pieces,
            ),
          ),
      });
    | ModExp(e) => ModExp(parenthesize(e))
    | ModType(tp, t) =>
      ModType(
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
        |> (
          in_hole
            ? Fn.id
            : paren_item_typ(
                ~parenthesization,
                ~lacks_equals=lacks_equals(item),
              )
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
        )
        |> paren_juxtaposed(
             ~parenthesization,
             ~sort=Sort.Mod,
             item.annotation,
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
  let should_auto_wrap_tuple = parenthesization != Structural;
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
  | Qualified(e, l) =>
    Qualified(
      parenthesize(~parenthesization, ~show_filters, ~show_ascriptions, e)
      |> paren_assoc_at(~parenthesization, Precedence.ap),
      parenthesize_label(~beside=Precedence.dot, l),
    )
    |> rewrap
  | Parens(p) =>
    Parens(parenthesize_pat(~already_paren=true, ~in_signature, p)) |> rewrap
  | Projector(data, p) =>
    Projector(data, parenthesize_pat(p) |> paren_pat_at(Precedence.min))
    |> rewrap
  | Cons(p1, p2) =>
    Cons(
      parenthesize_pat(p1) |> paren_pat_at(Precedence.cons),
      /* The tail of a list pattern still ends the signature item. */
      parenthesize_pat(~in_signature, p2)
      |> paren_pat_assoc_at(Precedence.cons),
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
      parenthesize_pieces(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        ~host=Pat,
        xs,
      )
      |> paren_juxtaposed(~parenthesization, ~sort=Sort.Pat, pat.annotation),
    )
    |> rewrap
  | Asc(p, t) when show_ascriptions =>
    /* A parameter's annotation must leave the function's arrow free, so what
       is looser than a type application takes parentheses. A signature's `let`
       has no arrow after it. */
    let t = parenthesize_typ(t);
    Asc(
      parenthesize_pat(p) |> paren_pat_assoc_at(Precedence.asc),
      paren_typ_beside(
        ~parenthesization,
        ~side=Right,
        ~parens=
          in_signature
            ? paren_last_typ(~parenthesization)
            : paren_typ_assoc_at(Precedence.type_sum_ap),
        Precedence.asc,
        t,
      )
      |> (
        in_signature
          ? paren_item_typ(~parenthesization, ~lacks_equals=false) : Fn.id
      ),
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
  let paren_typ_beside = paren_typ_beside(~parenthesization);
  let callee = t =>
    parenthesize_typ(t)
    |> paren_typ_beside(
         ~side=Left,
         ~parens=paren_typ_assoc_at(Precedence.type_sum_ap),
         Precedence.type_sum_ap,
       );
  let should_auto_wrap_tuple = parenthesization != Structural;
  /* A product item can hold an expression or pattern on the
     right of its label. Adding type parentheses to `a = 1 + 2` then
     changes the addition into a sum type. */
  let enclosed = (inner: Typ.t) =>
    already_paren || !should_auto_wrap_tuple || holds_other_sort(inner)
      ? inner : Parens(inner) |> Typ.fresh;
  let (term, rewrap) = Typ.unwrap_written(typ);
  switch (term) {
  // Indivisible forms dont' change
  | TypeMember(_)
  | Var(_)
  | Unknown(Hole(Invalid(_)))
  | Unknown(Dynamic)
  | Unknown(Erased(_) | Internal)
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
          IdTagged.IdTag.mk_internal(Typ.ids(typ)),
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
            ids: Typ.ids(typ),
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
  | Path(Literal(_) | Hidden(_) | This) => typ
  | Path(Call(f, x)) =>
    Path(
      Call(
        callee(f),
        parenthesize_typ(
          ~already_paren=Option.is_some(Typ.tuple_elements(x)),
          x,
        ),
      ),
    )
    |> rewrap
  | Path(Instantiate(p, t)) =>
    Path(Instantiate(callee(p), parenthesize_typ(t))) |> rewrap
  | Path(Narrow(p, t)) =>
    Path(Narrow(parenthesize_typ(p), parenthesize_typ(t)))
    |> rewrap
    |> enclosed
  | Path(Select(t, _, l))
  | ProdProjection(t, l) =>
    let t =
      parenthesize_typ(t)
      |> paren_typ_beside(
           ~side=Left,
           ~parens=paren_typ_assoc_at(Precedence.type_sum_ap),
           Precedence.type_dot,
         );
    let l = parenthesize_label(~beside=Precedence.type_dot, l);
    Typ.reproject(typ, t, l);
  | ProdExtension(t1, t2) =>
    /* Both parsers group extensions to the right. */
    ProdExtension(
      parenthesize_typ(t1)
      |> paren_typ_beside(
           ~side=Left,
           ~parens=paren_typ_at(Precedence.ap),
           Precedence.ap,
         ),
      parenthesize_typ(t2)
      |> paren_typ_beside(
           ~side=Right,
           ~parens=paren_typ_assoc_at(Precedence.ap),
           Precedence.ap,
         ),
    )
    |> rewrap
  | Rec(tp, t) =>
    Rec(
      parenthesize_tpat(tp),
      parenthesize_typ(t)
      |> paren_typ_beside(
           ~side=Right,
           ~parens=paren_typ_assoc_at(Precedence.fun_),
           Precedence.fun_,
         ),
    )
    |> rewrap
  | Poly(tp, t) =>
    Poly(
      parenthesize_tpat(tp),
      parenthesize_typ(t)
      |> paren_typ_beside(
           ~side=Right,
           ~parens=paren_typ_assoc_at(Precedence.fun_),
           Precedence.fun_,
         ),
    )
    |> rewrap
  | Arrow(t1, t2) =>
    let t2 = parenthesize_typ(t2);
    Arrow(
      parenthesize_typ(t1)
      |> paren_typ_beside(
           ~side=Left,
           ~parens=paren_typ_at(Precedence.type_arrow),
           Precedence.type_arrow,
         ),
      switch (Typ.written_term(t2)) {
      /* Of `A -> B -> C`, only the C is asked whether it can end an arrow: the
         `B -> C` ends as it does, and has no other operator open. To ask each
         arrow of a chain would go through all that follow it. */
      | Arrow(_) => t2
      /* any other type is asked itself */
      | _ =>
        paren_typ_beside(
          ~side=Right,
          ~parens=paren_typ_assoc_at(Precedence.type_arrow),
          Precedence.type_arrow,
          t2,
        )
      },
    )
    |> rewrap;
  | TypAbs(tp, t) =>
    TypAbs(
      parenthesize_tpat(tp),
      parenthesize_typ(t)
      |> paren_typ_beside(
           ~side=Right,
           ~parens=paren_typ_assoc_at(Precedence.fun_),
           Precedence.fun_,
         ),
    )
    |> rewrap
  | TypParamAp(t1, t2) =>
    /* `T(_)` provides the argument's parens, except that a single tuple
       argument keeps its own: `T((a, b))`, as `T(a, b)` is a two-argument
       application. */
    let tuple_arg = Option.is_some(Typ.tuple_elements(t2));
    let t2 =
      parenthesize_typ(~already_paren=true, t2)
      |> paren_typ_at(Precedence.min);
    TypParamAp(callee(t1), tuple_arg ? Parens(t2) |> Typ.fresh : t2)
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
  /* The operand of a leading `+`, which binds as loosely as [sides] says */
  | Sum([BadEntry(t)]) =>
    Sum([
      BadEntry(
        parenthesize_typ(t)
        |> paren_typ_beside(
             ~side=Right,
             ~parens=paren_typ_at(Precedence.type_plus),
             Precedence.or_,
           ),
      ),
    ])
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
      when Option.is_none(op_lexeme(Grammar.written(typ).annotation)) =>
    Unknown(Internal) |> rewrap
  | Unknown(Hole(MultiHole(xs))) =>
    Unknown(
      Hole(
        MultiHole(
          parenthesize_pieces(
            ~parenthesization,
            ~show_filters,
            ~show_ascriptions,
            ~host=Typ,
            xs,
          )
          |> paren_juxtaposed(
               ~parenthesization,
               ~sort=Sort.Typ,
               Grammar.written(typ).annotation,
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
  switch (item.term) {
  /* Only `;` and a missing operator end a signature item. Surrounding
     the whole pattern `x == b = 1` would make `b` a label. */
  | SigLet(p) =>
    let p =
      parenthesize_pat(
        ~parenthesization,
        ~show_filters,
        /* The type here is what the item says, not one that elaboration
           added. */
        ~show_ascriptions=true,
        ~already_paren=true,
        ~in_signature=true,
        p,
      );
    let p =
      switch (p.term) {
      | MultiHole(pieces) when reads_as_items(p.annotation, pieces) =>
        paren_pat_at(~parenthesization, Precedence.concave_grout, p)
      /* Only MultiHole can expose a missing operator between adjacent item-level pattern pieces. */
      | _ => p
      };
    {
      ...item,
      term: (SigLet(p): Sig.term),
    };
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
  | SigHole(xs, _) =>
    parenthesize_sig_item(
      ~parenthesization,
      ~show_filters,
      ~show_ascriptions,
      {
        ...item,
        term: Sig.hole(xs),
      },
    )
  | SigType(tp, t) =>
    let t =
      Option.map(t, ~f=t =>
        parenthesize_typ(
          ~parenthesization,
          ~show_filters,
          ~show_ascriptions,
          t,
        )
        |> paren_item_typ(
             ~parenthesization,
             ~lacks_equals=lacks_equals(item),
           )
      );
    {
      ...item,
      term: (
        SigType(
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
      |> paren_juxtaposed(~parenthesization, ~sort=Sort.Sig, item.annotation)
      |> List.map(~f=(piece: Any.t) =>
           switch (parenthesization, piece) {
           /* As a module's item does (item_exp_to_pretty): `1 : { (a  b) }` */
           | (Defensive, Exp({ term: MultiHole(pieces), annotation }))
               when reads_as_items(annotation, pieces) =>
             enclose(piece)
           /* any other piece is one item */
           | _ => piece
           }
         );
    {
      ...item,
      term: (MultiHole(xs): Sig.term),
    };
  | Invalid(_)
  | EmptyHole => item
  };
}

and parenthesize_hyp = (~parenthesization, ~show_filters, name: Hyp.t): Hyp.t =>
  switch (name.term) {
  | Var(_)
  | Invalid(_)
  | EmptyHole => name
  | MultiHole(kids) => {
      ...name,
      term:
        MultiHole(
          List.map(
            kids,
            ~f=
              parenthesize_any(
                ~parenthesization,
                ~show_filters,
                ~show_ascriptions=true,
              ),
          ),
        ),
    }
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
  let go =
    parenthesize_mpat(~parenthesization, ~show_filters, ~show_ascriptions);
  switch (term) {
  | Var(_)
  | Invalid(_)
  | EmptyHole => mp
  | Arguments(inner, p) =>
    Arguments(
      go(inner),
      parenthesize_pat(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        ~already_paren=true,
        p,
      ),
    )
    |> rewrap
  | TypeParams(inner, tp) => TypeParams(go(inner), tp) |> rewrap
  | MultiHole(xs) =>
    let pieces =
      parenthesize_pieces(
        ~parenthesization,
        ~show_ascriptions,
        ~show_filters,
        ~host=MPat,
        xs,
      )
      |> paren_juxtaposed(~parenthesization, ~sort=Sort.MPat, mp.annotation);
    /* An expression in place of a module name needs its own
       parentheses. Bare, the (M) in module (M)(X) would bind M. */
    let pieces =
      switch (parenthesization, pieces) {
      | (Defensive, [Exp({ term: Parens(_) | Tuple([]), _ })]) => pieces
      | (Defensive, [Exp(_) as piece])
          when Option.is_none(op_lexeme(mp.annotation)) => [
          enclose(piece),
        ]
      | _ => pieces
      };
    MultiHole(pieces) |> rewrap;
  | Asc(inner, t) =>
    let t =
      parenthesize_typ(
        ~parenthesization,
        ~show_filters,
        ~show_ascriptions,
        t,
      );
    let inner = go(inner);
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
      | Arguments(_)
      | TypeParams(_)
      | MultiHole(_) => inner
      },
      paren_typ_beside(
        ~parenthesization,
        ~side=Right,
        ~parens=paren_last_typ(~parenthesization),
        Precedence.asc,
        t,
      ),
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
  | Nonrec(tp) => Nonrec(parenthesize_tpat(tp)) |> rewrap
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

/* The pieces of a hole of [host]'s sort. Parentheses around part of an
   expression there would be read at that sort (`1 : (if a then b else (fun x ->
   c))`), so the expression prints only those it was read with and those of its
   tuples, which group nothing: the `a=1` of `fun x === (a=1).a -> 1`. An exact
   print adds none at all. */
and parenthesize_pieces =
    (
      ~parenthesization: Settings.parenthesization,
      ~show_filters: bool,
      ~show_ascriptions: bool,
      ~host: Sort.t,
      pieces: list(Any.t),
    )
    : list(Any.t) =>
  List.map(pieces, ~f=piece =>
    parenthesize_any(
      ~parenthesization=
        switch (parenthesization) {
        | Defensive
            when !Sort.equal(host, Exp) && Option.is_some(Any.is_exp(piece)) =>
          Tuples
        | Defensive
        | Structural
        | Tuples => parenthesization
        },
      ~show_filters,
      ~show_ascriptions,
      piece,
    )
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
        ~in_hole=true,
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
  | Hyp(h) => Hyp(parenthesize_hyp(~parenthesization, ~show_filters, h))
  | Any(_) => any
  }
/* A label's own parts are only a malformed one's kids. They are an operand of
   the `.` or `=` beside the label, whose precedence [beside] is, and a name
   there would read as the label: if a step removes the parens from `t.(x)`,
   printing `t.x` would turn the variable into one. */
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
            let open_at = sides(kid).open_at;
            switch (open_at(Left), open_at(Right), kid) {
            /* After a dot a prefix form takes in all that follows the field:
               `x.fun y -> y; z`. */
            | (None, Some(_), _) when beside != Precedence.lab => [
                enclose(kid),
              ]
            | (
                None,
                None,
                Exp({ term: Parens(_), _ }) | Pat({ term: Parens(_), _ }) |
                TPat({ term: Parens(_), _ }),
              ) => kids
            | (None, None, Typ(t)) =>
              switch (Typ.written_term(t)) {
              | Parens(_) => kids
              /* A child without its own parentheses needs an enclosure here. */
              | _ => [enclose(kid)]
              }
            /* bare, a name would be the label, and a literal a broken one */
            | (None, None, _) => [enclose(kid)]
            /* A prefix such as `use T in` can take the next comma
               into its body, as in [x.(use T in y), z]. */
            | (None, Some(p), _)
                when beside == Precedence.dot && p >= Precedence.if_ => [
                enclose(kid),
              ]
            /* Only the side facing the dot or equals sign competes with it.
               In x.a === -1 the minus on the far side cannot take the dot. */
            | (left, right, _) =>
              let facing = beside == Precedence.lab ? right : left;
              Option.exists(facing, ~f=p => p >= beside)
                ? [enclose(kid)] : kids;
            };
          | (Defensive | Structural | Tuples, _) => kids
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
   (`1 !: -2`, `1: -2`) */
let run_together = (s1, s2) =>
  Token.is_potential_operator(s1) && Token.begins_with_potential_operator(s2);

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
  | _
      when
        (String.equal(s1, ".") || String.equal(s1, ".."))
        && (
          Token.is_quoted_label(s2) || Token.is_var(s2) || Token.is_ctr(s2)
        ) =>
    false
  | _
      when
        (String.equal(s2, ".") || String.equal(s2, ".."))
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
  /* The offending operand can share its text with a postfix form:
     () in place of a module name must not print as a call on a hole. */
  let candidates = Form.remold_candidates([str]);
  let (form, sort) =
    switch (
      List.find(
        candidates(sort)
        @ Option.value_map(around, ~default=[], ~f=candidates),
        ~f=((form, sort)) =>
        switch (Form.mold_of(form, sort).nibs) {
        | ({ shape: Convex, _ }, { shape: Convex, _ }) => true
        | _ => false
        }
      )
    ) {
    | Some(fs) => fs
    | None =>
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

/* LivelitProj.Shape looks through parentheses and projectors. A livelit
   already retained inside just these wrappers has passed the check on
   the printed application. Parsing it again at each layer is quadratic. */
let rec checked_livelit = (seg: Segment.t) =>
  switch (seg) {
  | [Projector(p)] =>
    ProjectorCore.Kind.equal(p.kind, Livelit)
    || checked_livelit(Piece.unparenthesize(p.syntax))
  | [Tile({ form: Compound(Parens), children: [inner], _ })] =>
    checked_livelit(inner)
  /* Only those transparent wrappers preserve the checked application.
     All other syntax still needs the ordinary initialization check. */
  | _ => false
  };

/* What the check of a livelit application needs to read: its name and
   whether an argument is deferred. A livelit in its model is neither and
   has passed its own check, so a hole stands for it. Reading the nested
   models again at each layer is quadratic. */
let rec abridge_models = (piece: Piece.t): Piece.t =>
  switch (piece) {
  | Projector(p) =>
    ProjectorCore.Kind.equal(p.kind, Livelit)
      ? Piece.mk_grout(~id=p.id, Convex)
      : Projector({
          ...p,
          syntax: abridge_models(p.syntax),
        })
  | Tile(t) => Tile(Tile.map_children(List.map(~f=abridge_models), t))
  | Grout(_)
  | Secondary(_) => piece
  };

/* Elaboration can change the operand. Beside `-.` a slider's integer
   becomes a float. Check the syntax the projector will actually read. */
let project =
    (~id, kind: ProjectorCore.Kind.t, ~model, ~any: Any.t, inner: Segment.t)
    : Segment.t => {
  let syntax = Segment.parenthesize(inner);
  let keep = () =>
    Some(Piece.Projector(ProjectorCore.mk(~id, kind, syntax, model)));
  let check = read => {
    let any = Option.value(MakeTerm.for_projection(read), ~default=Any());
    ProjectorInit.init_from_str(~id, kind, syntax, any, model);
  };
  let piece =
    switch (kind) {
    /* Tables can show an error. CSV starts on [] but then loads rows.
       Folds accept every expression, pattern and type regardless of contents. */
    | Fold
    | Table
    | Csv => keep()
    | Livelit when checked_livelit(inner) => keep()
    /* Acceptance depends only on sort, not on the printed operand. */
    | Probe
    | Statics => ProjectorInit.init_from_str(~id, kind, syntax, any, model)
    /* Controls read the printed operand when drawn. */
    | Checkbox
    | Slider
    | SliderF
    | Card
    | TextArea
    | Keybinding
    | Color => check(inner)
    | Livelit => check(List.map(inner, ~f=abridge_models))
    };
  switch (piece) {
  | Some(p) => [p]
  | None => List.length(inner) == 1 ? inner : [syntax]
  };
};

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

/* Compare the patterns that remain visible. If all ascriptions
   disappear, the same fixpoint must be hidden on the first print
   as on the second, even for a partially annotated tuple. */
let without_matching = (~pattern, p, d: Exp.t) =>
  switch (d.term) {
  | FixF(bound, body, _) when Printed.equal.pat(pattern(p), pattern(bound)) => body
  | _ => d
  };

let let_definition = (f, e: Exp.t): Exp.t =>
  switch (e.term) {
  | Let(p, { term: FixF(_), _ } as d, body) => {
      ...e,
      term: Let(p, f(p, d), body),
    }
  | _ => e
  };

let hide_matching_fixpoint =
  let_definition(
    without_matching(~pattern=StaticsBase.without_inserted_casts),
  );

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
    /* Draw the function’s marks on the fold while its syntax is hidden. */
    [
      ProjectorInit.init_or_noop_from_str(
        ~id=Exp.rep_id(exp),
        Fold,
        syntax,
        Exp(exp),
        str,
      ),
    ];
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
  let spaced = concat_segment(~secondary);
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
    concat_tight(~secondary, [pre_op_tile(rep_id, sort, op)], x)
  /* the operator between each two pieces: `x, y, z` */
  | (Some(op), [first, ...rest]) =>
    first
    @ List.fold_right(
        List.zip_exn(PadIds.pad_ids(List.length(rest), ann.ids), rest),
        ~init=[],
        ~f=((id, piece), after) =>
        [op_tile(id, sort, op)] @ piece @ after
      )
  | (None, _)
  | (Some(_), []) =>
    /* In a derivation the grout itself separates the pieces. Adding
       heuristic spacing as well would print two spaces in [1/x] x. */
    let secondary = Sort.is_drv(sort) ? Settings.PreserveExact : secondary;
    join_hole_pieces(~secondary, ann.ids, pieces, segs);
  };
};

/* A second tile (the name in L(e), or fst after a dot) keeps
   its parsed id. For a term with just one id, derive the second
   so that a fresh print still gives it the same one. */
let drv_part_id = (syntax, part) =>
  switch (IdTagged.ids(syntax)) {
  | [_, id, ..._] => id
  | _ => Id.derive(~salt="drv-" ++ part, IdTagged.rep_id(syntax))
  };

let drv_bin_form = (op: DrvGrammar.op_bin): Form.family =>
  switch (op) {
  | Plus => Plus
  | Minus => Minus
  | Times => Times
  | Eq => Equals
  | Gt => Gt
  | Lt => Lt
  };

let drv_parens = (~secondary, ~sort, id, printed) => [
  mk_form(
    ~secondary,
    ~sort,
    Parens,
    Id.derive(~salt="drv-parens", id),
    [printed],
  ),
];

/* Once evaluation has removed source parentheses, an operand needs
   a new pair if it would bind differently beside its parent. Check the
   printed form because an implication can also print as a prefix `!`. */
let drv_group =
    (~settings: Settings.t, ~sort, ~tail=None, beside, id, edges, printed) => {
  /* The next operator can also bind inside the last operand. A new
     pair of parentheses closes both the form and that operand. */
  let right = looser(edges.open_at(Right), tail);
  let bare = (printed, right);
  switch (settings.parenthesization, beside) {
  | (Defensive, Some((outer, side))) =>
    let facing =
      switch (side) {
      | Direction.Left => right
      | Right => edges.open_at(Left)
      };
    /* A chain of type pluses is one editor node, but the derivation
       grammar only reads binary sums, even on the associative side. */
    let chain =
      sort == Sort.Drv(Typ)
      && outer == Precedence.type_plus
      && facing == Some(Precedence.type_plus);
    reads_bare(outer, side, facing) && !chain
      ? bare
      : (drv_parens(~secondary=settings.secondary, ~sort, id, printed), None);
  /* The other modes keep source grouping regardless of the parent. */
  | (Defensive, None)
  | (Structural, _)
  | (Tuples, _) => bare
  };
};

let drv_infix =
    (~settings: Settings.t, ~sort, beside, id, left, right, form, l, r) => {
  let (@) = concat_segment(~secondary=settings.secondary);
  let prec = operator_precedence((Form.Compound(form), sort));
  let+ (l, _) = left((prec, Direction.Left), l)
  and+ (r, tail) = right((prec, Direction.Right), r);
  let op = mk_form(~secondary=settings.secondary, ~sort, form, id, []);
  drv_group(~settings, ~sort, ~tail, beside, id, infix(prec), l @ [op] @ r);
};

let rec drv_exp_to_pretty = (~settings, e, ~sort) =>
  fst(drv_exp_operand(~settings, ~sort, e))
and drv_exp_operand =
    (~settings: Settings.t, ~beside=?, syntax: Drv.Exp.t, ~sort: DrvSort.t)
    : (pretty, option(Precedence.t)) => {
  let (@) = concat_segment(~secondary=settings.secondary);
  let wrap = wrap_with_secondary(~secondary=settings.secondary);
  let mk_form = (~sort=Sort.Drv(Exp), fam, id, children) =>
    mk_form(~secondary=settings.secondary, ~sort, fam, id, children);
  let operand = (~sort, beside, e) =>
    drv_exp_operand(~settings, ~sort, ~beside, e);
  let go = (~beside=?, ~sort, e) =>
    fst(drv_exp_operand(~settings, ~sort, ~beside?, e));
  let comma_operand = (~sort, side, e) =>
    go(~sort, ~beside=(Precedence.comma, side), e);
  let try_newline = () =>
    settings.secondary == PreserveExact || settings.inline
      ? [] : [Secondary(mk_newline(Id.mk()))];
  let id = syntax |> Drv.Exp.rep_id;
  let group = (~tail=None, edges, pieces) =>
    drv_group(
      ~settings,
      ~sort=Sort.Drv(Exp),
      ~tail,
      beside,
      id,
      edges,
      pieces,
    );
  let wrap_group = ((pieces, edge)) => (wrap(syntax, pieces), edge);
  let infix_form = (left, right, form, l, r) =>
    wrap_group(
      drv_infix(
        ~settings,
        ~sort=Sort.Drv(Exp),
        beside,
        id,
        left,
        right,
        form,
        l,
        r,
      ),
    );
  let binary = (sort, form, l, r) =>
    infix_form(operand(~sort), operand(~sort), form, l, r);
  let judgment = (form, e, t) =>
    infix_form(
      operand(~sort=Exp),
      (beside, t) => drv_typ_operand(~settings, ~beside, t),
      form,
      e,
      t,
    );
  let prj = (name, e) => {
    let+ e = go(~sort=Exp, ~beside=(Precedence.dot, Left), e);
    let name_id = drv_part_id(syntax, "name");
    e
    @ [mk_form(Dot, id, [])]
    @ wrap(syntax, text_to_pretty(name_id, Sort.Drv(Exp), name));
  };
  let ap_suffix = (arg: Drv.Exp.t): pretty =>
    switch (arg.term) {
    | Triv when Id.is_nullary_ap_flag(IdTagged.ids(arg)) =>
      p_just([mk_form(ApEmpty, id, [])])
    | _ =>
      let+ arg = go(arg, ~sort=Exp);
      [mk_form(Ap, id, [arg])];
    };
  let inj = (name, e) => {
    let+ e = ap_suffix(e);
    let head_id = drv_part_id(syntax, "name");
    wrap(
      syntax,
      text_to_pretty(head_id, Sort.Drv(Exp), name)
      @ after_name_to_segment(
          ~secondary=settings.secondary,
          syntax.annotation.after_name,
        )
      @ e,
    );
  };
  let with_commas = (ids, es) => {
    let ids =
      PadIds.pad_ids(~forbidden=[id], ~base=id, List.length(es) - 1, ids);
    let commas = List.map(ids, ~f=id => [mk_form(Comma, id, [])]);
    List.concat(ListUtil.interleave(es, commas));
  };
  let wrap_outer = p => (wrap(syntax, p), None);
  switch (syntax |> Drv.Exp.term_of) {
  | PrjL(e) => (prj("fst", e), None)
  | PrjR(e) => (prj("snd", e), None)
  | InjL(e) => (inj("L", e), None)
  | InjR(e) => (inj("R", e), None)
  | Roll(e) => (inj("roll", e), None)
  | Unroll(e) => (inj("unroll", e), None)
  | Hole(h) =>
    wrap_outer(
      drv_type_hole_to_pretty(~settings, Drv(Exp), id, syntax.annotation, h),
    )
  | Quote(e) => wrap_outer(text_to_pretty(id, Sort.Drv(sort), e))
  | Parens(e) =>
    let+ e = go(e, ~sort);
    wrap_outer([mk_form(Parens, id, [e])]);
  /* Commas that no parentheses or brackets enclose, as somebody wrote them:
     no form has them, but they are to print as they are. */
  | Tuple(es) =>
    let+ es = es |> List.map(~f=e => go(~sort, e)) |> all;
    wrap_outer(with_commas(IdTagged.ids(syntax), es));
  | Cons(p, ctx) =>
    infix_form(operand(~sort=Prop), operand(~sort=Ctx), Cons, p, ctx)
  | Concat(l, r) => binary(Ctx, ListConcat, l, r)
  | And(l, r) => binary(Prop, And, l, r)
  | Or(l, r) => binary(Prop, LogicalOrLegacy, l, r)
  | Impl(l, { term: Falsity, _ } as falsity) =>
    let+ (l, tail) = operand(~sort=Prop, (Precedence.impl, Left), l)
    and+ falsity = go(falsity, ~sort=Prop);
    /* `!l` is another way to write it, where the `!` takes all of `l`. */
    let negated = [mk_form(Not, id, [])] @ l;
    wrap_group(
      switch (Segment.skel(negated)) {
      | Pre(_) => group(~tail, prefix(Precedence.neg), negated)
      | Op(_)
      | Post(_)
      | Bin(_) =>
        group(
          infix(Precedence.impl),
          l @ [mk_form(Impl, id, [])] @ falsity,
        )
      },
    );
  | Impl(l, r) => binary(Prop, Impl, l, r)
  | Truth => wrap_outer(text_to_pretty(id, Sort.Drv(Prop), "Truth"))
  | Falsity => wrap_outer(text_to_pretty(id, Sort.Drv(Prop), "Falsity"))
  | Ctx([]) =>
    wrap_outer(text_to_pretty(id, Sort.Drv(Ctx), Token.empty_list))
  | Ctx([x, ...xs]) =>
    /* A single proposition has no comma competing for its type. */
    let+ x =
      List.is_empty(xs)
        ? go(~sort=Prop, x) : comma_operand(~sort=Prop, Left, x)
    and+ xs = xs |> List.map(~f=comma_operand(~sort=Prop, Right)) |> all;
    wrap_outer([
      mk_form(
        ListLit,
        id,
        [with_commas(List.tl_exn(IdTagged.ids(syntax)), [x, ...xs])],
      ),
    ]);
  | Val(v) =>
    let+ v = go(v, ~sort=Exp);
    wrap_outer([mk_form(Val, id, [v])]);
  | Eval(l, r) =>
    let+ l = go(l, ~sort=Exp)
    and+ r = go(r, ~sort=Exp);
    wrap_outer(l @ [mk_form(Eval, id, [])] @ r);
  | Entail({ term: Ctx([]), _ }, r) =>
    let+ r = go(r, ~sort=Prop);
    wrap_outer([mk_form(UnaryEntail, id, [])] @ r);
  | Entail(l, r) =>
    let+ l = go(l, ~sort=Ctx)
    and+ r = go(r, ~sort=Prop);
    wrap_outer(l @ [mk_form(Entail, id, [])] @ r);
  | Consistent(l, r) =>
    let+ l = drv_typ_to_pretty(~settings, l)
    and+ r = drv_typ_to_pretty(~settings, r);
    wrap_outer([mk_form(Consistent, id, [l])] @ r);
  | MatchedArrow(l, r) =>
    let+ l = drv_typ_to_pretty(~settings, l)
    and+ r = drv_typ_to_pretty(~settings, r);
    wrap_outer([mk_form(MatchedArrow, id, [l])] @ r);
  | MatchedProd(l, r) =>
    let+ l = drv_typ_to_pretty(~settings, l)
    and+ r = drv_typ_to_pretty(~settings, r);
    wrap_outer([mk_form(MatchedProd, id, [l])] @ r);
  | MatchedSum(l, r) =>
    let+ l = drv_typ_to_pretty(~settings, l)
    and+ r = drv_typ_to_pretty(~settings, r);
    wrap_outer([mk_form(MatchedSum, id, [l])] @ r);
  | Type(t) =>
    let+ t = drv_typ_to_pretty(~settings, t);
    wrap_outer([mk_form(Valid, id, [t])]);
  | HasType(e, t) => judgment(TypeAsc, e, t)
  | Syn(e, t) => judgment(Syn, e, t)
  | Ana(e, t) => judgment(Lte, e, t)
  | Var(x) => wrap_outer(text_to_pretty(id, Sort.Drv(sort), x))
  | NumLit(n) =>
    wrap_outer(
      text_to_pretty(
        id,
        Sort.Drv(Exp),
        atom_lexeme(~settings, syntax.annotation, Int(n)),
      ),
    )
  | Neg(e) =>
    let+ (e, tail) = operand(~sort=Exp, (Precedence.neg, Right), e);
    wrap_group(
      group(
        ~tail,
        prefix(Precedence.neg),
        [mk_form(UnaryMinus, id, [])] @ e,
      ),
    );
  | BinOp(op, l, r) => binary(Exp, drv_bin_form(op), l, r)
  | True => wrap_outer(text_to_pretty(id, Sort.Drv(Exp), "True"))
  | False => wrap_outer(text_to_pretty(id, Sort.Drv(Exp), "False"))
  | If(c, t, f) =>
    let+ c = go(c, ~sort=Exp)
    and+ t = go(t, ~sort=Exp)
    and+ (f, tail) = drv_exp_operand(~settings, ~sort=Exp, f);
    wrap_group(
      group(~tail, prefix(Precedence.if_), [mk_form(If, id, [c, t])] @ f),
    );
  | Let(p, e1, e2) =>
    let+ p = drv_pat_to_pretty(~settings, p)
    and+ e1 = go(e1, ~sort=Exp)
    and+ (e2, tail) = drv_exp_operand(~settings, ~sort=Exp, e2);
    wrap_group(
      group(
        ~tail,
        prefix(Precedence.let_),
        [mk_form(Let, id, [p, e1])] @ e2,
      ),
    );
  | Fix(p, e) =>
    let+ p = drv_pat_to_pretty(~settings, p)
    and+ (e, tail) = drv_exp_operand(~settings, ~sort=Exp, e);
    wrap_group(
      group(~tail, prefix(Precedence.fun_), [mk_form(Fix, id, [p])] @ e),
    );
  | Fun(p, e) =>
    let+ p = drv_pat_to_pretty(~settings, p)
    and+ (e, tail) = drv_exp_operand(~settings, ~sort=Exp, e);
    wrap_group(
      group(~tail, prefix(Precedence.fun_), [mk_form(Fun, id, [p])] @ e),
    );
  | Ap(l, r) =>
    let+ head = go(~sort=Exp, ~beside=(Precedence.ap, Left), l)
    and+ r = ap_suffix(r);
    /* Without its group, the variable in (L)(x) becomes an injection. */
    let head =
      settings.parenthesization == Defensive
      && Option.is_some(MakeTerm.drv_special_call(l.term))
        ? drv_parens(
            ~secondary=settings.secondary,
            ~sort=Drv(Exp),
            Drv.Exp.rep_id(l),
            head,
          )
        : head;
    wrap_outer(head @ r);
  | Pair(l, r) =>
    let+ l = comma_operand(~sort=Exp, Left, l)
    and+ r = comma_operand(~sort=Exp, Right, r);
    wrap_outer([
      mk_form(
        Parens,
        id,
        [l @ [mk_form(Comma, drv_part_id(syntax, "comma"), [])] @ r],
      ),
    ]);
  | Triv => wrap_outer(text_to_pretty(id, Sort.Drv(Exp), Token.empty_tuple))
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
    wrap_outer([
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
    ]);
  | ExpHole => wrap_outer(text_to_pretty(id, Sort.Drv(Exp), Token.wild))
  };
}
and drv_pat_to_pretty = (~settings: Settings.t, syntax: Drv.Pat.t): pretty => {
  let (@) = concat_segment(~secondary=settings.secondary);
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
  let inj = (name, p) => {
    let+ p = go(p);
    let head_id = drv_part_id(syntax, "name");
    text_to_pretty(head_id, Sort.Drv(Pat), name)
    @ after_name_to_segment(
        ~secondary=settings.secondary,
        syntax.annotation.after_name,
      )
    @ [mk_form(Ap, id, [p])];
  };
  let content =
    switch (syntax |> Drv.Pat.term_of) {
    | Hole(h) =>
      drv_type_hole_to_pretty(~settings, Drv(Pat), id, syntax.annotation, h)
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
      [
        mk_form(
          Parens,
          id,
          [l @ [mk_form(Comma, drv_part_id(syntax, "comma"), [])] @ r],
        ),
      ];
    | InjL(p) => inj("L", p)
    | InjR(p) => inj("R", p)
    };
  wrap_with_secondary(~secondary=settings.secondary, syntax, content);
}
and drv_typ_to_pretty = (~settings, t) => fst(drv_typ_operand(~settings, t))
and drv_typ_operand =
    (~settings: Settings.t, ~beside=?, syntax: Drv.Typ.t)
    : (pretty, option(Precedence.t)) => {
  let (@) = concat_segment(~secondary=settings.secondary);
  let mk_form = (~sort=Sort.Drv(Typ), fam, id, children) =>
    mk_form(~secondary=settings.secondary, ~sort, fam, id, children);
  let go = drv_typ_operand(~settings);
  let id = syntax |> Drv.Typ.rep_id;
  let operand = (beside, t) => go(~beside, t);
  let binary =
    drv_infix(~settings, ~sort=Sort.Drv(Typ), beside, id, operand, operand);
  let (content, edge) =
    switch (syntax |> Drv.Typ.term_of) {
    | Hole(h) => (
        drv_type_hole_to_pretty(
          ~settings,
          Drv(Typ),
          id,
          syntax.annotation,
          h,
        ),
        None,
      )
    | Quote(e) => (text_to_pretty(id, Sort.Drv(Typ), e), None)
    | Parens(e) =>
      let+ (e, _) = go(e);
      ([mk_form(Parens, id, [e])], None);
    | Num => (text_to_pretty(id, Sort.Drv(Typ), "Num"), None)
    | Bool => (text_to_pretty(id, Sort.Drv(Typ), "Bool"), None)
    | Arrow(l, r) => binary(TypeArrow, l, r)
    | Prod(l, r) => binary(Times, l, r)
    | Unit =>
      let one =
        settings.use_literal_lexemes && syntax.annotation.lexeme == Some("1");
      (text_to_pretty(id, Sort.Drv(Typ), one ? "1" : "Unit"), None);
    | Sum(l, r) => binary(Plus, l, r)
    | Var(s) => (text_to_pretty(id, Sort.Drv(Typ), s), None)
    | Rec(l, r) =>
      let+ l = drv_tpat_to_pretty(~settings, l)
      and+ (r, tail) = go(r);
      drv_group(
        ~settings,
        ~tail,
        ~sort=Sort.Drv(Typ),
        beside,
        id,
        prefix(Precedence.fun_),
        [mk_form(Rec, id, [l])] @ r,
      );
    | TypHole => (
        text_to_pretty(id, Sort.Drv(Typ), Token.explicit_hole),
        None,
      )
    };
  (
    wrap_with_secondary(~secondary=settings.secondary, syntax, content),
    edge,
  );
}
and drv_tpat_to_pretty = (~settings: Settings.t, syntax: Drv.TPat.t): pretty => {
  let id = syntax |> Drv.TPat.rep_id;
  let content =
    switch (syntax |> Drv.TPat.term_of) {
    | Hole(h) =>
      drv_type_hole_to_pretty(~settings, Drv(TPat), id, syntax.annotation, h)
    | Quote(e) => text_to_pretty(id, Sort.Drv(TPat), e)
    | Var(s) => text_to_pretty(id, Sort.Drv(TPat), s)
    };
  wrap_with_secondary(~secondary=settings.secondary, syntax, content);
}
and drv_type_hole_to_pretty =
    (
      ~settings: Settings.t,
      sort: Sort.t,
      id,
      ann: IdTagged.IdTag.t,
      syntax: DrvTermBase.type_hole,
    )
    : pretty => {
  switch (syntax) {
  | AbbrNotVar =>
    text_to_pretty(id, Sort.Drv(Typ), "Error: Abbreviation not a variable")
  | AbbrNotFound =>
    text_to_pretty(id, Sort.Drv(Typ), "Error: Abbreviation not found")
  | AbbrNotDrvTerm =>
    text_to_pretty(id, Sort.Drv(Typ), "Error: Abbreviation not a drv term")
  | Invalid(token) when ann.lexeme == Some(token) =>
    text_to_pretty(id, sort, token)
  | Invalid(s) => text_to_pretty(id, Sort.Drv(Typ), "Error: " ++ s)
  | EmptyHole =>
    switch (ann.lexeme) {
    | Some(token) => text_to_pretty(id, sort, token)
    | None => p_just([Grout(Grout.mk(~id, Convex))])
    }
  | MultiHole(pieces) =>
    /* The pieces of a derivation hole are still source, even in a result. */
    let settings = {
      ...settings,
      use_literal_lexemes: true,
    };
    let+ segs =
      pieces
      |> List.map(~f=drv_to_pretty(~settings, ~sort=DrvSort.Exp))
      |> all;
    hole_pieces(
      ~secondary=settings.secondary,
      sort,
      id,
      ann,
      List.map(pieces, ~f=d => Grammar.Drv(d)),
      segs,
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
  | Binds(_, x, t) =>
    let+ x = go(x, Exp)
    and+ t = go(t, Typ);
    [mk_form(Parens, id, [x @ [mk_form(TypeAsc, id, [])] @ t])];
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
  | SubstPair((e1, e2), (x, y), e') =>
    let+ e1 = go(e1, Exp)
    and+ e2 = go(e2, Exp)
    and+ x = go(x, Pat)
    and+ y = go(y, Pat)
    and+ e' = go(e', Exp);
    let pair = (~sort, l, r) => l @ [mk_form(~sort, Comma, id, [])] @ r;
    let values = pair(~sort=Drv(Exp), e1, e2);
    let vars = pair(~sort=Drv(Pat), x, y);
    [mk_form(Subst, id, [values, vars])] @ e';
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
      ~as_literal=true,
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

/* Lexer.semi_token splits a module item at any semicolon outside brackets.
   Keyword tiles such as `test ... end` do not shield their children.
   Projectors print as applications, so their arguments are already enclosed. */
let rec has_exposed_semi = (seg: Segment.t): bool =>
  List.exists(
    seg,
    ~f=
      fun
      | Piece.Tile(tile) =>
        Tile.is_semi(tile)
        || !List.is_empty(tile.children)
        && !Token.is_opening_bracket(Tile.token(tile, 0))
        && List.exists(tile.children, ~f=has_exposed_semi)
      | Piece.Projector(_)
      | Piece.Grout(_)
      | Piece.Secondary(_) => false,
  );

/* Whether an expression's print would be more than one item of a module: also
   pieces of a hole with only grout between them are items of their own. */
let reads_as_items_printed = (seg: Segment.t): bool =>
  has_exposed_semi(seg)
  || List.exists(
       seg,
       ~f=
         fun
         | Piece.Grout({ shape: Concave, _ }) => true
         | Piece.Grout({ shape: Convex, _ })
         | Piece.Tile(_)
         | Piece.Projector(_)
         | Piece.Secondary(_) => false,
     );

/* The name that an item of a module defines, as it is printed. The first `=` in it
   would end it, also that of an unknown operator: `{ let x === y = 1 }`. Of a
   module's this is its type, as no parentheses can stand around the name. */
let item_name =
    (~settings: Settings.t, sort: Sort.t, item: Id.t, seg: Segment.t)
    : Segment.t => {
  let starts_with_equals = (p: Piece.t) =>
    switch (p) {
    | Tile({ children: [], _ } as t) =>
      let token = Tile.token(t, Tile.l_shard(t));
      Token.is_potential_operator(token)
      && String.is_prefix(token, ~prefix="=");
    | Tile(_)
    | Grout(_)
    | Secondary(_)
    | Projector(_) => false
    };
  settings.parenthesization == Defensive
  && List.exists(seg, ~f=starts_with_equals)
    ? [
      mk_form(
        ~secondary=settings.secondary,
        ~sort,
        Parens,
        Id.derive(~salt="item-name-parens", item),
        [seg],
      ),
    ]
    : seg;
};

/* Precedence parentheses are in place. Grouping that depends on the
   printed tiles is decided here, for hints and module items. */
let rec exp_to_pretty = (~settings: Settings.t, exp: Exp.t): pretty => {
  /* Defensive printing puts parentheses between a semicolon and
     the next binding. Follow only those around program lines.
     Parens(Fun) and Parens(FixF) print the function themselves. */
  let body_of = (e: Exp.t) =>
    switch (e.term) {
    | Parens(body) when Option.is_some(Grammar.program_body(body)) =>
      Some(body)
    /* Ordinary parentheses print their own contents. Only the protective
       pair above adds a step to the body walk chosen by the grammar. */
    | _ => Grammar.program_body(e)
    };
  Grammar.map_program(~body_of, exp_to_pretty_node(~settings), exp);
}
and exp_to_pretty_node = (~settings: Settings.t, map_body, exp: Exp.t): pretty => {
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
    let+ e = map_body(e);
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
    /* WrittenNames records a literal for an infinity whose
       builtin name would be captured. */
    let as_literal =
      settings.secondary == PreserveExact
      || Option.is_some(exp.annotation.lexeme);
    wrap(
      exp,
      text_to_pretty(
        exp |> Exp.rep_id,
        Sort.Exp,
        atom_lexeme(~settings, ~as_literal, exp.annotation, c),
      ),
    );
  | DrvQuote(d, sort) =>
    /* A misplaced sign can be one operand of a larger expression.
       Its siblings are part of the same source quotation. */
    let settings =
      settings.use_literal_lexemes || !Drv.Any.contains_hole(d)
        ? settings
        : {
          ...settings,
          use_literal_lexemes: true,
        };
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
    wrap(exp, [mk_form(form, exp |> Exp.rep_id, [d])]);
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
    let id = IdTagged.ids(exp) |> List.hd_exn;
    let ids =
      IdTagged.ids(exp)
      |> List.tl_exn
      |> PadIds.pad_ids(~forbidden=[id], ~base=id, List.length(xs));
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
  | Let(p, e1, e2) =>
    switch (MPat.of_pat(p)) {
    | Some(m) =>
      exp_to_pretty_node(
        ~settings,
        map_body,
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
      and+ e2 = map_body(e2);
      let e2 = settings.inline ? e2 : [Secondary(mk_newline(Id.mk()))] @ e2;
      wrap(exp, [mk_form(Let, id, [p, e1])] @ e2);
    }
  | Theorem(name, thm, e) =>
    // TODO: Add optional newlines
    let id = exp |> Exp.rep_id;
    let+ p = hyp_to_pretty(~settings: Settings.t, name)
    and+ thm = go(thm)
    and+ e = map_body(e);
    let e = settings.inline ? e : [Secondary(mk_newline(Id.mk()))] @ e;
    wrap(exp, [mk_form(Theorem, id, [p, thm])] @ e);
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
    and+ e = map_body(e);
    let e = settings.inline ? e : [Secondary(mk_newline(Id.mk()))] @ e;
    wrap(exp, [mk_form(TypeAlias, id, [tp, t])] @ e);
  | Use(t, e) =>
    let id = exp |> Exp.rep_id;
    let+ t = typ_to_pretty(~settings: Settings.t, t)
    and+ e = map_body(e);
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
    let id = IdTagged.ids(exp) |> List.hd_exn;
    let comma_ids =
      IdTagged.ids(exp)
      |> List.tl_exn
      |> PadIds.pad_ids(~forbidden=[id], ~base=id, List.length(es) - 1);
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
    and+ e2 = map_body(e2);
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
    let+ e = map_body(e);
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
    /* Elaboration can promote an integer literal to a float. Print the
       slider for the value being shown. Both sliders have a unit model. */
    let kind =
      switch (kind, e.term) {
      | (Slider, Atom(Float(_))) => ProjectorKind.SliderF
      /* Any other projector must keep the kind that owns its serialized
         model. Only the promoted slider has a compatible replacement. */
      | _ => kind
      };
    wrap(
      exp,
      project(~id, kind, ~model, ~any=Exp(e), unprojected(inner_seg)),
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
      items |> List.map(~f=mod_to_pretty(~settings)) |> all;
    /* Join items with semicolons and wrap in braces */
    let brace_id = IdTagged.ids(exp) |> List.hd_exn;
    let ids =
      IdTagged.ids(exp)
      |> List.tl_exn
      |> PadIds.pad_ids(
           ~forbidden=[brace_id],
           ~base=brace_id,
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
    and+ body = map_body(body);
    let body =
      settings.inline ? body : [Secondary(mk_newline(Id.mk()))] @ body;
    wrap(exp, [mk_form(ModuleExp, id, [mp_seg, def])] @ body);
  };
}
and mpat_to_seg =
    (~settings: Settings.t, ~in_module=false, mp: MPat.t): Segment.t => {
  let wrap = wrap_with_secondary(~secondary=settings.secondary);
  let (@) = concat_segment(~secondary=settings.secondary);
  let head = (~right, inner: MPat.t) => {
    let render = mpat_to_seg(~settings, ~in_module);
    /* MPat has no parentheses. A suffix would bind to the last
       operand of a broken name, or a parameter to the ascribed type.
       Keep the visible id and outer spacing on the grouping fold. */
    let needs_fold =
      switch (inner.term) {
      | Asc(_) => Precedence.right_takes_operand(~left=Precedence.asc, ~right)
      | MultiHole(pieces) =>
        Option.exists(
          hole_sides(MPat, inner.annotation, pieces).open_at(Right), ~f=left =>
          Precedence.right_takes_operand(~left, ~right)
        )
      | Var(_)
      | Invalid(_)
      | EmptyHole
      | Arguments(_)
      | TypeParams(_) => false
      };
    if (needs_fold) {
      let syntax =
        Segment.parenthesize(
          ~sort=Exp,
          render(IdTagged.fast_copy(Id.mk(), inner)),
        );
      wrap(
        inner,
        [
          Projector(
            ProjectorCore.mk(~id=MPat.rep_id(inner), Fold, syntax, ""),
          ),
        ],
      );
    } else {
      render(inner);
    };
  };
  let post = (inner, form, children) => {
    wrap(
      mp,
      head(~right=Precedence.ap, inner)
      @ [
        mk_form(
          ~secondary=settings.secondary,
          ~sort=Sort.MPat,
          form,
          MPat.rep_id(mp),
          children,
        ),
      ],
    );
  };
  switch (mp.term) {
  | TypeParams(inner, tp) =>
    post(inner, ApExpTyp, [tpat_to_pretty(~settings, tp)])
  | Arguments(inner, p) when Id.is_nullary_ap_flag(IdTagged.ids(p)) =>
    post(inner, ApEmpty, [])
  | Arguments(inner, p) => post(inner, Ap, [pat_to_pretty(~settings, p)])
  | Var(name) =>
    wrap(mp, text_to_pretty(mp |> MPat.rep_id, Sort.MPat, name))
  | Asc(inner, typ) =>
    let inner_seg = head(~right=Precedence.asc, inner);
    let typ_seg = typ_to_pretty(~settings, typ);
    let typ_seg =
      in_module
        ? item_name(~settings, Sort.Typ, MPat.rep_id(mp), typ_seg) : typ_seg;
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
          atom_lexeme(~settings, ~as_literal=true, pat.annotation, c),
        ),
      )
    }
  | Qualified(e, l) =>
    let* e = exp_to_pretty(~settings, e);
    wrap(
      pat,
      e
      @ [mk_form(Dot, Pat.rep_id(pat), [])]
      @ label_to_seg(~settings, ~around=Sort.Pat, l),
    );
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
    let id = IdTagged.ids(pat) |> List.hd_exn;
    let ids =
      IdTagged.ids(pat)
      |> List.tl_exn
      |> PadIds.pad_ids(~forbidden=[id], ~base=id, List.length(xs));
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
    wrap(pat, project(~id, kind, ~model, ~any=Pat(p), inner_seg));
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
  let wrap = (ty, seg) =>
    wrap_with_secondary(
      ~secondary=settings.secondary,
      Grammar.written(ty),
      seg,
    );
  let (@) = concat_segment(~secondary=settings.secondary);
  /* The delimiter closing a type argument cannot join the next
     token in M@<A>.T or f@<A>(x). */
  let postfix = (t: Typ.t, left, right) =>
    switch (Typ.written_term(t)) {
    | Path(Instantiate(_)) => list_append(left, right)
    | _ => left @ right
    };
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
           folds prepend their ids. The visible head is first, the application last. */
        let+ constructor =
          text_to_pretty(
            Option.value_or_thunk(List.hd(ann.ids), ~default=Id.mk),
            Sort.Typ,
            c,
          );
        wrap_variant_secondary(
          ann,
          constructor
          @ (
            switch (settings.secondary) {
            | PreserveExact => secondary_to_segment(ann.before_argument)
            | AutoFormat => []
            }
          )
          @ [
            mk_form(
              Ap,
              Option.value_or_thunk(
                Option.bind(List.tl(ann.ids), ~f=List.last),
                ~default=Id.mk,
              ),
              [go(x)],
            ),
          ],
        );
      }
    | BadEntry(x) => go(x);
  switch (typ |> Typ.written_term) {
  | Unknown(Hole(Invalid(s))) =>
    wrap(typ, invalid_to_pretty(typ |> Typ.rep_id, Sort.Typ, s))
  | Deferral =>
    wrap(typ, text_to_pretty(typ |> Typ.rep_id, Sort.Typ, Token.wild))
  | Unknown(Erased(_) | Internal)
  | Unknown(SynSwitch)
  | Unknown(Hole(EmptyHole)) =>
    wrap(
      typ,
      switch (hole_lexeme(Grammar.written(typ).annotation)) {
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
        Grammar.written(typ).annotation,
        pieces,
        segs,
      ),
    );
  | Var(v) =>
    wrap(typ, text_to_pretty(typ |> Typ.rep_id, Sort.Typ, TyVar.written(v)))
  /* A sibling member reads as its path in the signature. */
  | TypeMember(r) => go(Typ.member_as_written(~id=Typ.rep_id(typ), r))
  | Unknown(Dynamic) =>
    wrap(
      typ,
      text_to_pretty(Typ.rep_id(typ), Sort.Typ, BaseAtom.dynamic_token),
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
            Typ.ids(typ) |> PadIds.pad_ids(PadIds.necessary_ids(typ)),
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
        quoted_label_lexeme(~settings, Grammar.written(typ).annotation, l),
      ),
    )
  | Path(Hidden({ name, _ })) =>
    wrap(
      typ,
      text_to_pretty(typ |> Typ.rep_id, Sort.Typ, TyVar.written(name)),
    )
  | Path(This) =>
    wrap(typ, text_to_pretty(typ |> Typ.rep_id, Sort.Typ, "this"))
  | Path(Literal(a)) =>
    /* MakeTerm.typ reads a literal argument as an expression atom.
       Its tile keeps that mold even in a type application. */
    wrap(
      typ,
      text_to_pretty(
        Typ.rep_id(typ),
        Sort.Exp,
        atom_lexeme(
          ~settings,
          ~as_literal=true,
          Grammar.written(typ).annotation,
          a,
        ),
      ),
    )
  | Path(Instantiate(p, t)) =>
    let+ p = go(p)
    and+ t = go(t);
    wrap(typ, list_append(p, [mk_form(ApExpTyp, Typ.rep_id(typ), [t])]));
  | Path(Narrow(p, t)) =>
    let+ p = go(p)
    and+ t = go(t);
    wrap(typ, p @ [mk_form(~sort=Exp, TypeAsc, Typ.rep_id(typ), [])] @ t);
  | Path(Select(t, _, l))
  | ProdProjection(t, l) =>
    let form: Form.family =
      switch (Typ.written_term(typ)) {
      | ProdProjection(_) => DoubleDot
      | _ => Dot
      };
    let+ prefix = go(t);
    wrap(
      typ,
      postfix(t, prefix, [mk_form(form, typ |> Typ.rep_id, [])])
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
    wrap(typ, project(~id, kind, ~model, ~any=Typ(t), inner_seg));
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
  | Path(Call(t1, t2))
  | TypParamAp(t1, t2) =>
    let id = typ |> Typ.rep_id;
    let+ prefix = go(t1)
    and+ t2 = go(t2);
    wrap(typ, postfix(t1, prefix, [mk_form(Ap, id, [t2])]));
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
            Typ.ids(typ) |> PadIds.pad_ids(List.length(ts)), ts, ~f=(id, t) =>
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
      ConstructorMap.has_leading_plus(~ids=Typ.ids(typ), [t, ...ts]);
    /* The entries after the first, each behind its plus. Not List.concat,
       which would put no space before a plus. */
    let plus_entries = (ids, ts) =>
      List.fold_right(List.zip_exn(ids, ts), ~init=[], ~f=((id, t), rest) =>
        [mk_form(Plus, id, [])] @ t @ rest
      );
    let+ t = go_constructor(t)
    and+ ts = ts |> List.map(~f=go_constructor) |> all;
    if (has_leading) {
      let ids = Typ.ids(typ) |> PadIds.pad_ids(n);
      let id = List.hd_exn(ids);
      let ids = List.tl_exn(ids);
      wrap(typ, [mk_form(SumSingle, id, [])] @ t @ plus_entries(ids, ts));
    } else {
      let ids = Typ.ids(typ) |> PadIds.pad_ids(n - 1);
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
    let ids = Typ.ids(typ) |> PadIds.pad_ids(PadIds.necessary_ids(typ));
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
  | Nonrec(tp) =>
    let mk_form = mk_form(~secondary=settings.secondary, ~sort=Sort.TPat);
    let+ inner = tpat_to_pretty(~settings, tp);
    wrap(tpat, [mk_form(Nonrec, TPat.rep_id(tpat), [])] @ inner);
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
              |> PadIds.pad_ids(
                   ~forbidden=[app_id],
                   ~base=app_id,
                   List.length(rest),
                 ),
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
and item_exp_to_pretty =
    (~settings: Settings.t, ~at_start=false, e: Exp.t): pretty => {
  let+ seg = exp_to_pretty(~settings, e);
  /* A bare binder starts a definition. A bare hole or invalid token
     belongs to the module item itself (MakeTerm.mod_term). In particular,
     an expression that became a hole cannot stand for a missing member. */
  let needs_item_parens =
    switch (e.term) {
    | Let(_)
    | ModuleExp(_)
    | TyAlias(_)
    | EmptyHole
    | Invalid(_) => at_start
    | _ => false
    };
  if (settings.parenthesization == Defensive
      && !(at_start && item_gap(e) && !has_exposed_semi(seg))
      && (needs_item_parens || reads_as_items_printed(seg))) {
    let id = Id.derive(~salt="module-item-parens", Exp.rep_id(e));
    [
      mk_form(
        ~secondary=settings.secondary,
        ~sort=Sort.Exp,
        Parens,
        id,
        [seg],
      ),
    ];
  } else {
    seg;
  };
}
/* One item of a module's body, or one stranded inside a hole. */
and mod_to_pretty = (~settings: Settings.t, item: Mod.t): pretty => {
  let wrap_item = wrap_with_secondary(~secondary=settings.secondary);
  let (@) = concat_segment(~secondary=settings.secondary);
  let mk_form = (~sort=Sort.Mod, fam, id, children) =>
    mk_form(~secondary=settings.secondary, ~sort, fam, id, children);
  let item = Mod.module_item_as_written(item);
  switch (item.term) {
  | ModVal(x, e) =>
    mod_to_pretty(
      ~settings,
      {
        ...item,
        term: ModLet(Pat.fresh(Var(x)), e),
      },
    )
  | ModRenamed(labels, p, e) =>
    mod_to_pretty(
      ~settings,
      {
        ...item,
        term: Mod.renamed_as_written(labels, p, e),
      },
    )
  | ModLet(p, e) =>
    let+ p = pat_to_pretty(~settings, p)
    and+ e = item_exp_to_pretty(~settings, e);
    let id = item |> Mod.rep_id;
    let p = item_name(~settings, Sort.Pat, id, p);
    wrap_item(item, [mk_form(ModLet, id, [p])] @ e);
  | ModType(tp, t) =>
    let+ tp = tpat_to_pretty(~settings, tp)
    and+ t = typ_to_pretty(~settings, t);
    let id = item |> Mod.rep_id;
    let tp = item_name(~settings, Sort.TPat, id, tp);
    wrap_item(item, [mk_form(ModType, id, [tp])] @ t);
  | ModExp(e) =>
    /* No wrap_item: a bare-expression item shares its rep id with the
       expression it holds (MakeTerm.mod_term reads both off the same
       tiles), so the expression's own wrap writes the item's secondary. */
    item_exp_to_pretty(~settings, ~at_start=true, e)
  | ModuleMod(mp, e) =>
    let id = item |> Mod.rep_id;
    let mp_seg = mpat_to_seg(~settings, ~in_module=true, mp);
    let+ e = item_exp_to_pretty(~settings, e);
    wrap_item(item, [mk_form(ModuleMod, id, [mp_seg])] @ e);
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
  let (@) = concat_segment(~secondary=settings.secondary);
  let mk_form = (~sort=Sort.Sig, fam, id, children) =>
    mk_form(~secondary=settings.secondary, ~sort, fam, id, children);
  switch (item.term) {
  | SigLet(p) =>
    let+ p = pat_to_pretty(~settings, p);
    wrap_item(item, [mk_form(SigLet, item |> Sig.rep_id, [])] @ p);
  | SigType(tp, Some(t)) =>
    let+ tp = tpat_to_pretty(~settings, tp)
    and+ t = typ_to_pretty(~settings, t);
    let id = item |> Sig.rep_id;
    let tp = item_name(~settings, Sort.TPat, id, tp);
    wrap_item(item, [mk_form(ModType, id, [tp])] @ t);
  | SigModule(mp) =>
    p_just(
      wrap_item(
        item,
        [mk_form(SigModule, item |> Sig.rep_id, [])]
        @ mpat_to_seg(~settings, mp),
      ),
    )
  | SigHole(xs, _) =>
    sig_to_pretty(
      ~settings,
      {
        ...item,
        term: Sig.hole(xs),
      },
    )
  | SigType(tp, None) =>
    let+ tp = tpat_to_pretty(~settings, tp);
    wrap_item(
      item,
      [mk_form(SigTypeAbstract, item |> Sig.rep_id, [])] @ tp,
    );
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
and hyp_to_pretty = (~settings: Settings.t, h: Hyp.t): pretty => {
  let id = Hyp.rep_id(h);
  let wrap = wrap_with_secondary(~secondary=settings.secondary, h);
  switch (h.term) {
  | Var(v) => wrap(text_to_pretty(id, Sort.Hyp, v))
  | Invalid(t) => wrap(invalid_to_pretty(id, Sort.Hyp, t))
  | EmptyHole =>
    wrap(
      switch (hole_lexeme(h.annotation)) {
      | Some(tok) => text_to_pretty(id, Sort.Hyp, tok)
      | None =>
        settings.hole_tiles
          ? text_to_pretty(id, Sort.Hyp, "?")
          : p_just([Grout(Grout.mk(~id, Convex))])
      },
    )
  /* The name shares a misplaced pattern's ids and holds its whitespace, by
     which a negative number finds its digits (negative_pat). */
  | MultiHole([Pat(p)]) when Id.equal(Pat.rep_id(p), id) =>
    pat_to_pretty(
      ~settings,
      {
        ...p,
        annotation: {
          ...p.annotation,
          secondary: h.annotation.secondary,
        },
      },
    )
  | MultiHole(pieces) =>
    wrap(
      hole_pieces(
        ~secondary=settings.secondary,
        Sort.Hyp,
        id,
        h.annotation,
        pieces,
        List.map(~f=any_to_pretty(~settings), pieces),
      ),
    )
  };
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
  | Hyp(h) => hyp_to_pretty(~settings, h)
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
  let (visit, finish) = Exp.pending_lines();
  let _ =
    Any.map_term(
      ~f_exp=
        (continue, e) => {
          record(e.annotation);
          visit(continue, e);
        },
      ~f_pat=f,
      /* A list or cast holds a whole type, one object at many of them. */
      ~f_typ=TypWalk.once_in_term(Grammar.map_written(f)),
      ~f_tpat=f,
      ~f_rul=f,
      ~f_mod=f,
      ~f_sig=f,
      ~f_mpat=f,
      ~f_hyp=f,
      ~f_label=f,
      ~f_any,
      any,
    );
  finish();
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

[@for_tests]
let collect_shard_masks =
    (any: Any.t): Id.Map.t(IdTagged.IdTag.incomplete_mask) =>
  fst(shard_masks_and_pieces(any));

/* An explicit hole and a line break before an operand, or after a bracket that
   was not closed (`let (`, with `(a` below), can all decide where a missing
   delimiter belongs, even under AutoFormat. */
let written_layout = (any: Any.t) => {
  let holes = ref(Id.Set.empty);
  let starts = ref(Id.Set.empty);
  let ends = ref(Id.Map.empty);
  iter_annotations(
    ann => {
      if (Option.is_some(hole_lexeme(ann))) {
        List.iter(ann.ids, ~f=id => holes := Id.Set.add(holes^, id));
      };
      if (List.exists(fst(ann.secondary), ~f=is_linebreak)) {
        List.iter(ann.ids, ~f=id => starts := Id.Set.add(starts^, id));
      };
      let breaks = List.count(snd(ann.secondary), ~f=is_linebreak);
      if (breaks > 0) {
        List.iter(ann.ids, ~f=id =>
          ends := Id.Map.set(ends^, ~key=id, ~data=breaks)
        );
      };
    },
    any,
  );
  (holes^, starts^, ends^);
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

/* A missing last delimiter would take a parenthesis after the tile. An
   unfinished definition with an equals sign needs grouping in a module, or it
   turns into a declaration, and its missing `in` cannot take one. */
let is_unclosed = (t: Tile.t): bool =>
  !Tile.has_end(Right, t)
  && !(Tile.is_definition_form(t) && Tile.r_shard(t) == 1);

/* Parentheses the printer put around a part come off again if they would pair
   with a delimiter that is there. The part can lack a first or last delimiter
   itself (`(1 : (a > b, c)` closes the type and not the tuple), or a form in it
   can lack one that stands outside (`(module M = { let x = 1 in x); 2 }`
   crosses the braces). One that is missing altogether inside a form is no
   matter: the last `)` of `(1 + [2 + (3]) * 4` closes the first `(`. */
let drop_crossed_parens =
    (~secondary: Settings.secondary_handling, ~added, seg): Segment.t => {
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
        switch (children) {
        | [child] when added(t) && crosses(child) => (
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
    (
      ~added=?,
      ~masks: Id.Map.t(IdTagged.IdTag.incomplete_mask)=Id.Map.empty,
      remold: Segment.t => Segment.t,
      seg: Segment.t,
    )
    : Segment.t => {
  let grout = ref(Id.Map.empty);
  let stand_in = (p: Piece.t, rest: Segment.t): Piece.t =>
    switch (p) {
    | Grout(g) =>
      /* Elaboration may give several pieces the same id (including
         Id.invalid). Only the stand-in should turn back into grout. */
      let id = Id.mk();
      grout := Id.Map.set(grout^, ~key=id, ~data=g);
      switch (g.shape) {
      | Convex => Projector(ProjectorCore.mk(~id, Fold, p, ""))
      /* A declaration, or an expression after a missing separator
         (module M : Int ()), starts a new item. A type stranded
         there still belongs to the preceding type's run (x : w SInt). */
      | Concave
          when
            Option.exists(
              List.find(rest, ~f=p => !Piece.is_secondary(p)), ~f=next =>
              Segment.starts_declaration(next)
              || (
                switch (next) {
                | Tile({ sort: Exp, _ }) =>
                  Option.exists(Id.Map.find(masks, g.id), ~f=mask =>
                    List.is_empty(mask.present)
                  )
                | _ => false
                }
              )
            ) =>
        op_tile_of(id, (Form.Compound(CellJoin), Sort.Sig))
      | Concave => op_tile_of(id, (Form.Tok("==="), Sort.Any))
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
  /* MakeTerm reads a prefix operator's operand at its right nib's sort.
     A pair added to group it must enclose that sort too. Leave the written
     pieces molded in context: in `1 : (f !!! x.a)` the added parentheses
     enclose expressions but the dot is still a type projection. */
  let restore_level =
    switch (added) {
    | None => List.map(~f=restore)
    | Some(added) =>
      List.folding_map(
        ~init=None,
        ~f=(operand, p) => {
          let p = restore(p);
          switch (p, operand) {
          | (Secondary(_), _) => (operand, p)
          /* A module name has no grouping form. The parentheses
             around its guest expression keep that expression's sort. */
          | (Tile(t), Some(sort))
              when added(t) && snd(Form.parens_form(sort)) != Any => (
              None,
              Piece.Tile({
                ...t,
                sort,
              }),
            )
          | (Tile(t), _) when Mold.is_prefix_op(Tile.mold(t)) => (
              Some(snd(Tile.nibs(t)).sort),
              p,
            )
          | _ => (None, p)
          };
        },
      )
    };
  /* Most texts have no grout, and nothing to stand in for. */
  let has_grout = Segment.exists_deep(~f=Piece.is_grout, seg);
  let seg =
    remold(
      has_grout
        ? Segment.map_deep(
            List.fold_right(~init=[], ~f=(p, rest) =>
              [stand_in(p, rest), ...rest]
            ),
            seg,
          )
        : seg,
    );
  has_grout || Option.is_some(added)
    ? Segment.map_deep(restore_level, seg) : seg;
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
          ~flattened_definition=false,
          ~on_one_line=false,
          ~secondary: Settings.secondary_handling,
          ~written: option(Id.Set.t),
          ~written_holes: Id.Set.t,
          ~line_starts: Id.Set.t,
          ~line_ends: Id.Map.t(int),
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
  let operand = (~after_delimiter, seg: Segment.t): Segment.t =>
    switch (List.filter(seg, ~f=p => !Piece.is_secondary(p))) {
    | [p] when is_implied_hole(p) =>
      is_exact ? List.filter(seg, ~f=Piece.is_secondary) : []
    /* `let x; y` is `let x = ?; y in ?`: the `;` implies the hole again */
    | [p, Tile(t), ..._]
        when
          after_delimiter
          && !is_exact
          && is_implied_hole(p)
          && !Nib.Shape.equal(fst(Tile.shapes(t)), Convex) =>
      List.drop_while(seg, ~f=p' => !Id.equal(Piece.id(p'), t.id))
    /* an operand someone wrote, or nothing */
    | _ => trim(seg)
    };
  /* A line break tells what comes before a missing delimiter from what comes
     after (CanonicalCompletion, PARTITION), so before one, on_one_line, there
     is none but that which an unclosed bracket needs. */
  let as_space = (p: Piece.t): Piece.t =>
    switch (p) {
    | Secondary(w) when is_linebreak(w) => Secondary(mk_space(w.id))
    | Secondary(_)
    | Tile(_)
    | Grout(_)
    | Projector(_) => p
    };
  let without_line_break = (seg: Segment.t): Segment.t =>
    switch (seg) {
    | [p, ...seg] => [as_space(p), ...seg]
    | [] => []
    };
  let seg = is_exact || !on_one_line ? seg : List.map(~f=as_space, seg);
  /* Whether a token can also be one that takes an operand on its left
     ([infix]), or one that does not. */
  let has_mold = (~sort=?, ~infix: bool, t: Tile.t): bool =>
    List.exists(Form.base_molds(Tile.label(t)), ~f=mold =>
      Option.for_all(sort, ~f=Sort.equal(mold.out))
      && Bool.equal(infix, !Nib.Shape.equal(fst(mold.nibs).shape, Convex))
    );
  /* the `;` after an item of a module or a signature ends the item */
  let ends_item = (t: Tile.t): bool =>
    Tile.is_semi(t) && List.mem([Sort.Mod, Sig], t.sort, ~equal=Sort.equal);
  let last_line =
    List.take_while(~f=(p: Piece.t) =>
      switch (p) {
      | Secondary(w) => !is_linebreak(w)
      | Tile(_)
      | Grout(_)
      | Projector(_) => true
      }
    );
  let ends_in_operand = (acc: Segment.t): bool =>
    List.find(acc, ~f=p => !Piece.is_secondary(p))
    |> Option.bind(~f=Piece.shapes)
    |> Option.exists(~f=((_, right)) => Nib.Shape.equal(right, Convex));
  /* Whether a line that starts with [next] would be read as more of the
     [unfinished] forms above it: `+ 2`, a `(2)`, which an operand before it
     would be applied to, or the `i` of a missing `in`. A blank line keeps it
     from them. */
  let goes_on = (unfinished: list(Tile.t), next: Segment.t): bool =>
    switch (next) {
    | [Tile(t), ..._] when ends_item(t) => false
    | _ when CanonicalCompletion.continuation_line(unfinished, next) => true
    | [Tile(t), ..._] => has_mold(~infix=true, t)
    | [Grout(_) | Secondary(_) | Projector(_), ..._]
    | [] => false
    };
  /* What would be read as the operand that is missing before it. */
  let could_fill = (acc: Segment.t, t: Tile.t): bool =>
    !ends_in_operand(acc)
    && Tile.has_end(Left, t)
    && (
      Nib.Shape.equal(fst(Tile.shapes(t)), Convex)
      || has_mold(~infix=false, t)
    );
  let newlines = (~on_one_line=on_one_line, ~blank, ()): Segment.t =>
    on_one_line
      ? [Secondary(mk_space(Id.mk()))]
      : List.init(blank ? 2 : 1, ~f=_ =>
          Piece.Secondary(mk_newline(Id.mk()))
        );
  /* The next piece of a hole goes on a line of its own. The operator hole
     between the two ends the line: before the piece, it would indent it. */
  let hole_ends_line = (acc: Segment.t, hole: Piece.t, rest: Segment.t) => (
    newlines(~blank=false, ()) @ [hole, ...acc],
    List.drop_while(rest, ~f=Piece.is_secondary),
  );
  /* Whether a form lacks its last delimiter. What would be inside of it stands
     after it. */
  let is_unfinished = (seg: Segment.t): bool =>
    List.exists(seg, ~f=(p: Piece.t) =>
      switch (p) {
      | Tile(t) => !Tile.has_end(Right, t)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false
      }
    );
  /* What follows a form that is read as ending here only for the line break:
     the next piece of a hole keeps it. */
  let after_unclear_end = (acc: Segment.t, rest: Segment.t) =>
    switch (List.drop_while(rest, ~f=Piece.is_secondary)) {
    | [Grout({ shape: Concave, _ }) as g, ...next] when !is_exact =>
      hole_ends_line(acc, g, next)
    | [Grout(_) | Tile(_) | Secondary(_) | Projector(_), ..._]
    | [] => (acc, rest)
    };
  let is_added = (t: Tile.t): bool =>
    Poly.equal(t.form, Compound(Parens))
    && Option.exists(written, ~f=written => !Id.Set.mem(written, t.id));
  let can_be_item = (acc: Segment.t): bool =>
    switch (List.find(acc, ~f=p => !Piece.is_secondary(p))) {
    | None => true
    | Some(Tile(t)) => Tile.is_semi(t)
    | Some(Grout(_) | Projector(_) | Secondary(_)) => false
    };
  /* Whether a piece, once the delimiters that its term lacks are out, lacks its
     first or last one, or leaves such a piece outside of those that it has.
     [is_item]: it stands where an item of a module can (see is_unclosed).
     A closing bracket without its opening one, right inside of a form, closes
     what is around the form: `1 * fun ) -> 1`. */
  let lacks_start = (p: Piece.t): bool =>
    switch (p) {
    | Tile(t) =>
      switch (Id.Map.find(masks, t.id)) {
      | Some({ present: [first, ..._], _ }) => first > 0
      | Some({ present: [], _ })
      | None => false
      }
    | Grout(_)
    | Secondary(_)
    | Projector(_) => false
    };
  let rec lacks_end = (~is_item: bool, p: Piece.t): bool =>
    switch (p) {
    | Tile(t) =>
      let any_lacks_end =
        List.exists(~f=List.exists(~f=lacks_end(~is_item)));
      List.exists(t.children, ~f=List.exists(~f=lacks_start))
      || (
        switch (Id.Map.find(masks, t.id)) {
        | None => is_added(t) && any_lacks_end(t.children)
        | Some({ present: [], _ }) => any_lacks_end(t.children)
        | Some({ present: [first, ..._] as shards, _ }) =>
          let t = {
            ...t,
            shards,
          };
          first > 0
          || (is_item ? is_unclosed(t) : !Tile.has_end(Right, t))
          || any_lacks_end(List.drop(t.children, List.last_exn(shards)));
        }
      );
    | Grout(_)
    | Secondary(_)
    | Projector(_) => false
    };
  /* Whether the user began a line with the first piece, which may stand in
     parentheses that are not theirs. */
  let rec starts_line = seg =>
    switch (
      Segment.next_content(~skip=Segment.skip_secondary_and_grout, seg, 0)
    ) {
    | Some((_, Tile({ children: [child, ..._], _ } as t)))
        when is_added(t) =>
      starts_line(child)
    | Some((_, p)) => Id.Set.mem(line_starts, Piece.id(p))
    | None => false
    };
  let can_clip = t =>
    CanonicalCompletion.clippable_sort(snd(Tile.nibs(t)).sort);
  /* What follows a form whose last delimiter is missing: the form's last
     operand, if it takes one there, or else another piece of the hole that
     the form is in. Usually it starts the next line, or it would be read before
     that delimiter: `if true` and `1` below it is an `else`, `if true 1` a
     `then`. */
  let after_missing_end =
      (
        acc: Segment.t,
        ~form: Tile.t,
        ~takes_operand: bool,
        ~after: Segment.t,
        ~has_prefix: bool,
        rest: Segment.t,
      ) => {
    let (space, next) = List.split_while(rest, ~f=Piece.is_secondary);
    let goes_on = goes_on([form]);
    let on_next_line = (~blank, next: Segment.t) => (
      newlines(~blank, ()) @ acc,
      next,
    );
    /* A rule continues even across a newline. A blank line before
       it ends the enclosing form; keep one only where it was written.
       In `test if a case b | x`, it would move the match outside
       the test. */
    let blank_after = id =>
      Option.exists(Id.Map.find(line_ends, id), ~f=n => n > 1);
    let begins_rule = (t: Tile.t) =>
      Tile.is_case_rule(t) && Tile.has_end(Left, t);
    switch (next) {
    | [p, ...rest] when takes_operand && is_implied_hole(p) =>
      is_exact
        ? (List.rev_append(space, acc), rest)
        : (
          switch (List.split_while(rest, ~f=Piece.is_secondary)) {
          | (space, []) => (acc, space)
          | (_, [Tile(t), ..._] as next) when begins_rule(t) =>
            on_next_line(
              ~blank=blank_after(Piece.id(p)) || blank_after(form.id),
              next,
            )
          | (_, rest) when goes_on(rest) => on_next_line(~blank=true, rest)
          | (_, [Grout({ shape: Concave, _ }) as g, ...rest]) =>
            hole_ends_line(acc, g, rest)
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
    | [Tile(t), ..._] when begins_rule(t) =>
      blank_after(form.id) ? on_next_line(~blank=true, next) : (acc, rest)
    /* the space before the next delimiter around the form: `debug (x in 1` */
    | [] => (acc, rest)
    /* The reader can end a pattern or type at a change of sort. Keep an
       unfinished operand on its original line so completion sees the whole
       run together, as in `fun A [x.a`. With several delimiters still to
       place after an operand, a break distinguishes their slots. */
    | [_, ..._]
        when
          can_clip(form)
          && (
            !ends_in_operand(acc)
            || takes_operand
            && Tile.r_shard(form)
            + 2 == Tile.arity(form)
          )
          && !starts_line(next)
          && !Id.Map.mem(line_ends, form.id)
          && List.exists(next, ~f=lacks_end(~is_item=false)) => (
        acc,
        without_line_break(rest),
      )
    /* A line can be the only thing that closes a nested brace.
       Conversely, adding one after an unfinished member can move its
       operand into the body of the enclosing definition. */
    | [_, ..._]
        when
          Tile.has_label_of(form, ModBody) && Id.Map.mem(line_ends, form.id) => (
        /* A visible operand at the end (even the printed ? of a
           missing name) can take a call on the next line. */
        newlines(
          ~on_one_line=false,
          ~blank=
            blank_after(form.id) || ends_in_operand(acc) && goes_on(next),
          (),
        )
        @ acc,
        next,
      )
    | [_, ..._]
        when
          takes_operand
          && !starts_line(next)
          && !Id.Map.mem(line_ends, form.id)
          && List.exists(after, ~f=(p: Piece.t) =>
               switch (p) {
               | Tile(t) =>
                 (Sort.equal(t.sort, Mod) || Sort.equal(t.sort, Sig))
                 && !Tile.has_end(Right, t)
               | _ => false
               }
             ) => (
        acc,
        List.concat_map(without_line_break(rest), ~f=p =>
          Id.Set.mem(line_starts, Piece.id(p))
            ? [Secondary(mk_newline(Id.mk())), p] : [p]
        ),
      )
    | [_, ..._] when takes_operand =>
      on_next_line(~blank=goes_on(next), next)
    | [Grout({ shape: Concave, _ }) as g, ...rest] =>
      hole_ends_line(acc, g, rest)
    | [Tile(t), ..._] when on_one_line && could_fill(acc, t) => (
        newlines(~on_one_line=false, ~blank=false, ()) @ acc,
        next,
      )
    /* An operator that the form's sort has too can continue the last child
       across a single newline, and so would the `;` after an item. Any other
       is already apart from it, as in `1:(a > b`. */
    | [Tile(t), ..._]
        when
          ends_item(t)
          || has_mold(~sort=form.sort, ~infix=true, t)
          && goes_on(next) =>
      on_next_line(~blank=true, next)
    | [
        Grout({ shape: Convex, _ }) | Tile(_) | Projector(_) | Secondary(_),
        ..._,
      ] => (
        acc,
        rest,
      )
    };
  };
  /* Parentheses after another piece, or after the operand that a missing
     delimiter ends, make a call of the two. */
  let follows_a_piece = (acc: Segment.t): bool =>
    switch (List.find(acc, ~f=p => !Piece.is_secondary(p))) {
    | Some(Grout({ shape: Concave, _ })) => true
    | Some(
        Grout({ shape: Convex, _ }) | Tile(_) | Projector(_) | Secondary(_),
      )
    | None => false
    };
  /* Those around an unfinished form go later (go), once its line is known. */
  let without_call = (rest: Segment.t): Segment.t =>
    switch (List.split_while(rest, ~f=Piece.is_secondary)) {
    | (space, [Tile({ children: [child], _ } as t), ...rest])
        when
          is_added(t)
          && List.exists(child, ~f=(p: Piece.t) =>
               switch (p) {
               | Tile(t) =>
                 Tile.is_comma(t) || Tile.has_label_of(t, TupleLabeled)
               | Grout({ shape: Concave, _ }) => true
               | Grout({ shape: Convex, _ })
               | Secondary(_)
               | Projector(_) => false
               }
             )
          && !List.exists(child, ~f=lacks_end(~is_item=false)) =>
      space @ (is_exact ? List.append(child, rest) : spaced(child, rest))
    | _ => rest
    };
  let rec go = (acc: Segment.t, seg: Segment.t): Segment.t =>
    switch (seg) {
    | [] => List.rev(acc)
    /* What follows the parentheses then follows what is in them. */
    | [Tile({ children: [child], _ } as t), ...rest]
        when
          is_added(t)
          && (
            follows_a_piece(acc)
            || List.exists(child, ~f=lacks_end(~is_item=can_be_item(acc)))
          ) =>
      let inside = is_exact ? List.append(child, rest) : spaced(child, rest);
      switch (acc) {
      | [last, ...before] => go(before, spaced([last], inside))
      | [] => go([], inside)
      };
    | [Tile(t), ...rest] =>
      let children = (~flattened_definition, ~is_outside) =>
        List.mapi(
          ~f=
            (i, child) => {
              let stripped =
                strip_synthesized_shards(
                  ~flattened_definition=flattened_definition && i == 1,
                  ~on_one_line=is_outside(i),
                  ~secondary,
                  ~written,
                  ~written_holes,
                  ~line_starts,
                  ~line_ends,
                  masks,
                  child,
                );
              /* Removing an opener can expose a word where a `(` needed
                 no space. Recheck the spacing against the delimiters
                 that stay, lest `theorem x ) = 1 in 2` print `theoremx)`. */
              is_exact
              || is_outside(i)
              || String.equal(
                   Segment.first_string(child),
                   Segment.first_string(stripped),
                 )
                ? stripped
                : pad_child(
                    ~left_sort=Tile.mold(t).out,
                    Tile.token(t, i),
                    stripped,
                    Tile.token(t, i + 1),
                  );
            },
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
      /* No `;` between two items: there is a hole again. */
      | Some({ present: [], _ }) when Tile.is_semi(t) =>
        go([Grout(Grout.mk(~id=t.id, Concave)), ...acc], rest)
      | Some({ present: [], _ }) =>
        /* Fully synthetic tile (e.g. the case/end wrapped around an
           orphaned rule chain): drop it, splice out all children */
        let acc =
          List.fold_left(
            children(~flattened_definition=false, ~is_outside=_ => false),
            ~init=acc,
            ~f=(acc, child) =>
            is_exact
              ? List.rev_append(child, acc)
              : append_spaced(~secondary, acc, trim(child))
          );
        let (acc, rest) = after_unclear_end(acc, rest);
        go(acc, rest);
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
        let first = List.hd_exn(orig);
        let last = List.last_exn(orig);
        let present = j => List.mem(orig, j, ~equal=Int.equal);
        let last_shard = List.length(t.shards) - 1;
        let rest = present(last_shard) ? rest : without_call(rest);
        let children =
          children(
            ~flattened_definition=
              Tile.is_definition_form(t) && !present(last_shard),
            ~is_outside=i =>
            i < first || i >= last
          );
        /* A nested definition loses its line break before the body when
           the outer definition lacks `in`. Keep the missing type in its
           slot or completion gives the body to the outer definition. */
        let keep_type =
          flattened_definition
          && !is_exact
          && Tile.has_label_of(t, TypeAlias)
          && !present(last_shard)
          && Option.exists(
               List.find(rest, ~f=p => !Piece.is_secondary(p)), ~f=p =>
               !is_implied_hole(p)
             );
        /* Child i, between shards i and i+1: as printed between the two,
           else as what is left of it. An implied hole has no spelling
           at a missing boundary, even if its first delimiter is present. */
        let child = i => {
          /* Parentheses that the printer put around an operand would, right
             after the one before it, make a call of the two. */
          let c = List.nth_exn(children, i);
          let c =
            switch (List.filter(c, ~f=p => !Piece.is_secondary(p))) {
            | [Tile({ children: [c], _ } as t)]
                when !present(i) && is_added(t) => c
            | _ => c
            };
          present(i) && present(i + 1)
            ? c
            : i == 1 && keep_type
                ? trim(c) : operand(~after_delimiter=i > first, c);
        };
        let join = List.fold_left(~f=spaced, ~init=[]);
        /* `let (`, a line break and `y in 1`: without the `=` only the break
           keeps the `y` out of the pattern's open parenthesis. */
        let after_child = i =>
          switch (tok(i + 1)) {
          | []
              when
                !is_exact
                && is_unfinished(child(i))
                && !List.is_empty(child(i + 1)) => [
              Piece.Secondary(mk_newline(Id.mk())),
            ]
          | prefix => prefix
          };
        /* children a..b-1 with prefix tokens at interior dropped-
           shard boundaries; ~end_tok also emits the token for
           shard b (used past the last kept shard) */
        let span = (~end_tok, a: int, b: int): list(Piece.t) =>
          List.range(a, b)
          |> List.concat_map(~f=i =>
               [
                 child(i),
                 end_tok ? tok(i + 1) : i + 1 < b ? after_child(i) : [],
               ]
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
        let before =
          List.range(0, first)
          |> List.concat_map(~f=i => [tok(i), child(i)])
          |> join;
        let after = span(~end_tok=true, last, List.length(children));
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
        /* Where the form is read around one before its first delimiter that
           lacks its closing one, or all that would follow it, a blank line has
           ended that one: `case`, `)`. */
        let is_cut = (i, p: Piece.t): bool =>
          switch (p) {
          | Tile(t) =>
            !Tile.has_end(Right, t)
            && (
              i == 0
              || Nib.Shape.equal(snd(Tile.mold(t).nibs).shape, Convex)
            )
          | Grout(_)
          | Secondary(_)
          | Projector(_) => false
          };
        let before =
          !is_exact && List.existsi(last_line(List.rev(before)), ~f=is_cut)
            ? before @ newlines(~blank=true, ()) : before;
        let emitted = join([before, [Piece.Tile(kept_tile)], after]);
        let acc =
          if (is_exact || first == 0) {
            List.rev_append(emitted, acc);
          } else if (Token.is_opening_bracket(Tile.token(t, 0))
                     && !List.is_empty(acc)) {
            /* Start the partition where the reader supplied the opening
               delimiter. On one line the closer can also take the preceding
               operand or function: x) and y) on successive lines. A line that
               starts with the closer goes on with an unfinished form above. */
            let above = List.drop_while(acc, ~f=Piece.is_secondary);
            let unfinished = Segment.incomplete_tiles(last_line(above));
            let on_next_line = above => {
              let blank =
                !List.is_empty(unfinished) && goes_on(unfinished, emitted);
              List.rev_append(emitted, newlines(~blank, ()) @ above);
            };
            switch (above) {
            /* A definition at the start of a line keeps a closer below
               from taking what came before it (CanonicalCompletion). */
            | [prefix, ...earlier] when is_compound_prefix(prefix) =>
              let earlier = List.drop_while(earlier, ~f=Piece.is_secondary);
              let earlier =
                List.exists(earlier, ~f=Piece.is_content)
                  ? newlines(~blank=false, ()) @ earlier : earlier;
              on_next_line([prefix, ...earlier]);
            /* A pending operator or a junction at the end of a type
               already bounds the span of the closer. */
            | [Tile(last), ..._]
                when Tile.is_complete(last) && !ends_in_operand(above) =>
              append_spaced(~secondary, above, emitted)
            | [Tile(_), Grout({ shape: Concave, _ }), ..._]
                when
                  List.is_empty(before)
                  && List.exists(unfinished, ~f=can_clip) =>
              append_spaced(~secondary, above, emitted)
            | _ => on_next_line(above)
            };
          } else {
            append_spaced(~secondary, acc, emitted);
          };
        let takes_operand =
          switch (snd(Tile.shapes(t))) {
          | Concave(_) => true
          | Convex => false
          };
        /* A closing bracket around an unfinished form needs its line break
           (`use a b)`). A final operand belongs on the same line as its form
           or it would be read apart from it (`if x else 1`, with `x]` below). */
        let closes_unfinished = first > 0 && is_unfinished(before);
        let (acc, rest) =
          present(last_shard)
            ? closes_unfinished
                ? after_unclear_end(acc, rest)
                : (
                  acc,
                  !is_exact && takes_operand
                    ? without_line_break(rest) : rest,
                )
            : after_missing_end(
                acc,
                ~form=kept_tile,
                ~after,
                ~takes_operand,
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
              children:
                children(~flattened_definition=false, ~is_outside=_ => false),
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
  | Hyp(_) => Hyp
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
  let ids = lazy(Option.map(written, ~f=collect_ids));
  let added = (t: Tile.t) =>
    t.form == Compound(Parens)
    && Option.exists(Lazy.force(ids), ~f=ids => !Id.Set.mem(ids, t.id));
  let (masks, has_pieces) = shard_masks_and_pieces(any);
  let seg =
    if (Id.Map.is_empty(masks)) {
      seg;
    } else {
      let written = Lazy.force(ids);
      let (written_holes, line_starts, line_ends) = written_layout(any);
      let seg =
        strip_synthesized_shards(
          ~secondary=settings.secondary,
          ~written,
          ~written_holes,
          ~line_starts,
          ~line_ends,
          masks,
          seg,
        );
      switch (written) {
      | None => seg
      | Some(_) =>
        drop_crossed_parens(~secondary=settings.secondary, ~added, seg)
      };
    };
  let sort = sort_of_any(any);
  let regrout = Segment.regrout((Nib.Shape.concave(), Nib.Shape.concave()));
  if (Id.Map.is_empty(masks)) {
    /* An operator that does not fit where it stands, such as one that is a
       whole term, needs grout for MakeTerm to read it. Run regrout inside
       heeding_grout so printed (concave, convex) grout pairs in a hole
       holding an empty hole or unknown type are not cancelled out. */
    heeding_grout(
      ~added=?has_pieces ? Some(added) : None,
      seg => (has_pieces ? remold_printed(sort, seg) : seg) |> regrout,
      seg,
    );
  } else {
    /* An unfinished text keeps the molds that it has when it is typed, and
       between two operands the grout. By that CanonicalCompletion tells where
       a missing delimiter goes: the `in` of `let x = 1 x`. A hole that a
       completed form had goes with its delimiter (`if 2 then type u = a ; x`),
       and one that would stand for a missing operand is not added: nobody wrote
       it, and as a `?` it would join the word before it (`typfun`). */
    let printed = ref(Id.Set.empty);
    let _: Segment.t =
      Segment.map_deep(
        List.map(~f=(p: Piece.t) => {
          switch (p) {
          | Grout({ shape: Convex, id, _ }) =>
            printed := Id.Set.add(printed^, id)
          /* Regrouting can turn this into a hole for an operand, with the
             same id. */
          | Grout({ shape: Concave, _ })
          | Tile(_)
          | Secondary(_)
          | Projector(_) => ()
          };
          p;
        }),
        seg,
      );
    seg
    |> heeding_grout(~masks, remold_printed(sort))
    |> regrout
    |> Segment.map_deep(
         List.filter(~f=(p: Piece.t) =>
           switch (p) {
           | Grout({ shape: Convex, id, _ }) => Id.Set.mem(printed^, id)
           | Grout({ shape: Concave, _ })
           | Tile(_)
           | Secondary(_)
           | Projector(_) => true
           }
         ),
       );
  };
};

/* Printed as text, an unfinished term has no holes that nobody wrote (finish).
   An editor needs one wherever an operand is missing: Skel.mk fails without.
   That includes what a projector stands for, such as the folded body of a
   function, which regrouting leaves alone. */
let rec with_operand_holes = (seg: Segment.t): Segment.t =>
  seg
  |> heeding_grout(
       Segment.regrout((Nib.Shape.concave(), Nib.Shape.concave())),
     )
  |> Segment.map_deep(
       List.map(~f=(p: Piece.t) =>
         switch (p) {
         | Projector(pr) =>
           Piece.Projector({
             ...pr,
             syntax: piece_with_operand_holes(pr.syntax),
           })
         | Grout(_)
         | Secondary(_)
         | Tile(_) => p
         }
       ),
     )
and piece_with_operand_holes = (p: Piece.t): Piece.t =>
  switch (p) {
  | Tile(t) => Tile(Tile.map_children(with_operand_holes, t))
  | Projector(pr) =>
    Projector({
      ...pr,
      syntax: piece_with_operand_holes(pr.syntax),
    })
  | Grout(_)
  | Secondary(_) => p
  };

/* No id may stand twice in a displayed segment. Reassembly groups the pieces
   of a tile by id, and decorations and the cursor look up holes and projectors
   by id, too. A single evaluation of `let x = [1] in ^^probe((x,x))` already
   shares ids between the two copies in the sample, and a recursive function
   can be shown inside itself: every copy needs ids of its own even when the
   answer is current. So freshen every piece whose id was already emitted, and
   keep the first occurrence's id for links to source and for marks.

   Two things may share an id. A logical tile can be split across pieces with
   increasing shard indices, all of the same form. A function's fold has
   the id of the `fun` that it hides (fold_fun_if): the two
   are renewed together, so that the one still leads to the other. */
let uniquify_repeated_pieces = (seg: Segment.t): Segment.t => {
  /* Only tiles have shards.
     Most tiles are complete. Hash the id just once for all their shards. */
  let seen: Hashtbl.t(Id.t, option(Tile.t)) =
    Hashtbl.create((module Id.Key));
  let renew = (~is_folded=false, ~tile=?, id) =>
    switch (Hashtbl.add(seen, ~key=id, ~data=tile)) {
    | `Ok => id
    | `Duplicate =>
      switch (Hashtbl.find_exn(seen, id), tile) {
      | (None, _) when is_folded =>
        Hashtbl.set(seen, ~key=id, ~data=tile);
        id;
      /* Reassembly concatenates shards in display order. Even disjoint
         pieces cannot share an id if the closer precedes the opener. */
      | (Some(previous), Some(current))
          when
            Form.equal(previous.form, current.form)
            && Tile.r_shard(previous) < Tile.l_shard(current) =>
        Hashtbl.set(seen, ~key=id, ~data=tile);
        id;
      | _ =>
        let id = Id.is_implicit(id) ? Id.mk_implicit() : Id.mk();
        Hashtbl.set(seen, ~key=id, ~data=tile);
        id;
      }
    };
  /* ~fold: the id of the projector around the piece, before and now */
  let rec go_seg = (~fold, seg: Segment.t): Segment.t =>
    List.map(~f=go_piece(~fold), seg)
  and go_piece = (~fold, p: Piece.t): Piece.t =>
    switch (p) {
    | Tile(t) =>
      let (is_folded, id) =
        switch (fold) {
        | Some((before, now))
            when Id.equal(t.id, before) && Tile.is_function(t) => (
            true,
            now,
          )
        | Some(_)
        | None => (false, t.id)
        };
      Tile({
        ...t,
        id: renew(~is_folded, ~tile=t, id),
        children: List.map(~f=go_seg(~fold), t.children),
      });
    | Projector(pr) =>
      let id = renew(pr.id);
      Projector({
        ...pr,
        id,
        syntax:
          go_piece(
            ~fold=
              ProjectorCore.Kind.equal(pr.kind, Fold)
                ? Some((pr.id, id)) : fold,
            pr.syntax,
          ),
      });
    | Grout(g) =>
      Grout({
        ...g,
        id: renew(g.id),
      })
    | Secondary(w) =>
      Secondary({
        ...w,
        id: renew(w.id),
      })
    };
  go_seg(~fold=None, seg);
};

/* A rule can repeat a metavariable, even across children of one tile.
   Separate occurrences once per display, after joining all its parts. */
let drv_to_segment = (~settings, syntax, ~sort) =>
  drv_to_pretty(~settings, syntax, ~sort) |> uniquify_repeated_pieces;

let drv_formula_to_segment = (formula, sort) =>
  drv_formula_to_pretty(formula, sort) |> uniquify_repeated_pieces;

let in_scope_everywhere = Builtins.ctx_init(Some(Int));
let context_at = (id, info_map) =>
  Option.value(
    Statics.Map.ctx_of(id, info_map),
    ~default=in_scope_everywhere,
  );

/* A result stands at the last expression of the program. Definitions
   within a subexpression have ended there, even when their value is
   what the program returned. Use the actual binders recorded by statics. */
let rec result_context = (program: Exp.t, info_map) =>
  switch (program.term) {
  | Let(_, _, body)
  | ModuleExp(_, _, body)
  | TyAlias(_, _, body)
  | Theorem(_, _, body)
  | Use(_, body)
  | Seq(_, body) => result_context(body, info_map)
  | _ => context_at(Exp.rep_id(program), info_map)
  };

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
/* Whether a literal has a spelling of its own that does not print: its value is
   printed instead. */
let hides_spelling = (~settings: Settings.t, ann: IdTagged.IdTag.t) =>
  !settings.use_literal_lexemes && Option.is_some(ann.lexeme);

/* A probe may try several short prefixes. Complete data has no binders to
   rename, types to cut, wrappers to hide, missing shards or grout to repair.
   Inspect it once instead of rebuilding the tree in each of those passes.
   Always let the regular printer parenthesize it and assign distinct ids. */
let rec complete_data = (~settings: Settings.t, e: Exp.t) => {
  let complete_data = complete_data(~settings);
  List.is_empty(e.annotation.incomplete)
  && (
    switch (e.term) {
    /* A spelling that does not print has to be taken off first. */
    | Atom(_) => !hides_spelling(~settings, e.annotation)
    | Var(_) => true
    | Constructor(c, None) => Token.is_ctr(c)
    | Ap(Forward, f, x) => complete_data(f) && complete_data(x)
    | Parens(x) => complete_data(x)
    | ListLit((xs, ty)) =>
      Typ.written_unknown(ty)
      && List.is_empty(Grammar.written(ty).annotation.incomplete)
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
};

let displayed_by = (~ctx, ~settings: Settings.t, any: Any.t): Any.t => {
  /* Remove transparent wrappers before deciding precedence, so the
     parent sees the child that will actually be printed. */
  let hidden_asc = !settings.show_ascriptions;
  let pattern =
    hidden_asc
      ? Pat.map_term(
          ~f_pat=
            (go, p) =>
              switch (go(p)) {
              | { term: Asc(p, _), _ } => p
              | p => p
              },
          _,
        )
      : StaticsBase.without_inserted_casts;
  let shown_def =
    settings.hide_fixpoints ? without_matching(~pattern) : ((_, d) => d);
  /* Likewise a literal's own spelling, when it is the value that is printed:
     a `-0` shown as `0` groups as `0` does. */
  let without_spelling = (ann: IdTagged.IdTag.t): IdTagged.IdTag.t => {
    ...ann,
    lexeme: None,
  };
  let f_exp = (continue: Exp.t => Exp.t, e: Exp.t) => {
    let e = continue(e);
    switch (e.term) {
    | Closure(_, x)
    | DynamicErrorHole(x, _)
    | Filter(Residue(_), x) => x
    | Filter(Filter(_), x) when !settings.show_filters => x
    | Asc(x, t) when hidden_asc || Ascriptions.says_nothing_new(x, t) => x
    /* A negative overflow literal is read as the negation of a
       positive one. Keep the literal on that second print too. */
    | Atom(Float(f)) when Float.is_inf(f) => e
    | Atom(_) when hides_spelling(~settings, e.annotation) => {
        ...e,
        annotation: without_spelling(e.annotation),
      }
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
    | Let(_)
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
  let f_pat = (~hide, continue: Pat.t => Pat.t, p: Pat.t) => {
    let p = continue(p);
    switch (p.term) {
    | Asc(x, _) when hide => x
    | Atom(_) when hides_spelling(~settings, p.annotation) => {
        ...p,
        annotation: without_spelling(p.annotation),
      }
    /* every other form prints as itself */
    | _ => p
    };
  };
  let f_mod = (continue: Mod.t => Mod.t, item: Mod.t) => {
    let item = continue(item);
    let term: Mod.term =
      switch (item.term) {
      | ModLet(p, def) => ModLet(p, shown_def(p, def))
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
  /* Hiding the ascription in a misplaced pattern would turn `t : Int`
     into a valid theorem name and lose the tile carrying the error. */
  let name_pat = f_pat(~hide=false);
  let f_pat = f_pat(~hide=hidden_asc);
  let rec f_hyp = (_, h) =>
    Hyp.map_term(~f_pat=name_pat, ~f_exp=inner_exp, ~f_typ=inner_typ, h)
  and inner_exp = (_, e) =>
    inner(Grammar.Exp(e)) |> Any.is_exp |> Option.value_exn
  and inner_typ = (_, t) =>
    inner(Grammar.Typ(t)) |> Any.is_typ |> Option.value_exn
  and inner = (any: Any.t) =>
    TermBase.map_program(~f_exp, ~f_pat, ~f_sig, ~f_hyp, any)
  and f_sig = (continue: Sig.t => Sig.t, item: Sig.t) =>
    switch (item.term) {
    /* The types its pattern ascribes are the item's own (see
       parenthesize_sig_item), so f_pat is not for that pattern. What is in
       these types is as in any other. */
    | SigLet(_) => Sig.map_term(~f_exp=inner_exp, ~f_typ=inner_typ, item)
    | SigHole(_)
    | SigModule(_)
    | SigType(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => continue(item)
    };
  /* Compare a definition with its fixpoint before choosing spellings.
     A capital module name can never be the name we print in a fix. */
  let prepare = any => {
    let f_exp = (go, e: Exp.t) => {
      /* Probes can hold a closure where the result is already
         substituted. Its body means what it did in that environment. */
      let e =
        switch (e.term) {
        | Closure(_)
        | FixF(_, _, Some(_)) => Substitution.in_exp(Environment.empty, e)
        | _ => e
        };
      let e =
        settings.show_ascriptions
          ? unless_idle(
              ~show_implicit=settings.show_implicit_quantifiers,
              go,
              e,
            )
          : go(e);
      let_definition(shown_def, e);
    };
    TermBase.map_program(~f_exp, ~f_mod, any);
  };
  /* Even a hidden quantifier binds the names printed in its body.
     In particular an alias in Option(X) can stand for such a name.
     Cut types before visiting the term place by place. */
  any
  |> prepare
  |> Naming.any(ctx)
  |> (any => settings.cut_types ? Any.with_types_cut(any) : any)
  |> ImplicitQuantification.as_written(
       ~ctx,
       ~show_ascriptions=settings.show_ascriptions,
       ~show_implicit_quantifiers=settings.show_implicit_quantifiers,
     )
  |> TermBase.map_program(~f_exp, ~f_pat, ~f_sig, ~f_hyp);
};
[@for_tests]
let displayed = (~ctx=in_scope_everywhere, ~settings, any) =>
  displayed_by(~ctx, ~settings, any);
let segment_of_any =
    (~ctx, ~already_paren=false, ~settings: Settings.t, any: Any.t): Segment.t => {
  let ready =
    switch (any) {
    | Exp(x)
        when
          settings.inline
          && (settings.secondary == AutoFormat || Option.is_none(ctx))
          && !settings.project_tables =>
      complete_data(~settings, x)
    /* Only closed data expressions get the shortcut. */
    | _ => false
    };
  let written =
    switch (ctx) {
    | None => any
    | Some(ctx) => ready ? any : displayed_by(~ctx, ~settings, any)
    };
  let any =
    parenthesize_any(
      ~parenthesization=settings.parenthesization,
      ~already_paren,
      ~show_filters=settings.show_filters,
      ~show_ascriptions=settings.show_ascriptions,
      written,
    );
  let seg = any_to_pretty(~settings, any) |> PrettySegment.select;
  uniquify_repeated_pieces(
    ready ? seg : finish(~settings, ~written, any, seg),
  );
};

let any_to_segment =
    (~already_paren=false, ~settings: Settings.t, ~ctx: Ctx.t, any: Any.t)
    : Segment.t =>
  segment_of_any(~already_paren, ~settings, ~ctx=Some(ctx), any);

/* Menhir has just read this term. Its types and binders are already
   written as they should appear, with no inserted casts or quantifiers.
   Keep the structural parentheses and the repairs for missing pieces. */
let read_exp_to_segment = (exp: Exp.t): Segment.t => {
  let settings =
    Settings.{
      ...editable(~inline=true),
      secondary: PreserveExact,
      parenthesization: Structural,
      /* a source `?` lands as the explicit hole TILE; `¿` (the
         MarkerParse marker, lexed like ?) becomes Grout in zip */
      hole_tiles: true,
      show_implicit_quantifiers: true,
    };
  segment_of_any(~settings, ~ctx=None, Exp(exp));
};

let exp_to_segment =
    (~already_paren=false, ~settings: Settings.t, ~ctx: Ctx.t, exp: Exp.t)
    : Segment.t =>
  any_to_segment(~already_paren, ~settings, ~ctx, Exp(exp));
