/* Labeled tuple statics shared by the Exp and Pat tuple cases. */

module Map = StaticsBase.Map;
module Info = StaticsBase.Info;

/* The first label a tuple has of each name. A later one of the name repeats it.
   The first has the label's place in the tuple, so the later ones are marked. */
type first_labels = String.Map.t(Label.t);
let no_labels: first_labels = String.Map.empty;
let first_labels = (entries: list(TupleEntry.t('e))): first_labels =>
  List.fold(entries, ~init=no_labels, ~f=(first, entry) =>
    switch (entry) {
    | Grammar.Labeled(_, { term: Label(name), _ } as l, _) =>
      Core.Map.mem(first, name)
        ? first : Core.Map.set(first, ~key=name, ~data=l)
    | Labeled(
        _,
        { term: ExplicitNonlabel | EmptyHole | Invalid(_) | MultiHole(_), _ },
        _,
      )
    | Unlabeled(_) => first
    }
  );
/* Told by the label itself, as the labels of a type may have no ids of their
   own */
let is_repeated = (first: first_labels, l: Label.t): bool =>
  Label.name(l)
  |> Option.bind(~f=Core.Map.find(first))
  |> Option.exists(~f=l' => !phys_equal(l, l'));
/* How many of the entries repeat no label */
let count_distinct = (entries: list(TupleEntry.t('e))): int => {
  let first = first_labels(entries);
  List.count(entries, ~f=entry =>
    switch (entry) {
    | Labeled(_, l, _) => !is_repeated(first, l)
    | Unlabeled(_) => true
    }
  );
};

/* The labels a tuple may have, in the order of its type, and as a set, as each
   of its entries is looked up */
type expected_labels = {
  names: list(string),
  set: String.Set.t,
};
let expected_labels = (names: list(string)): expected_labels => {
  names,
  set: String.Set.of_list(names),
};

/* The errors on a tuple entry's label, one at most: that the analyzed type
   lacks it, or else that it repeats one of the tuple's `first_labels`. The
   tuple's own marks say what that does to its shape. */
let check_label =
    (
      ~expected_labels: option(expected_labels),
      ~first_labels: first_labels,
      l: Label.t,
    )
    : list(Mark.t) =>
  switch (l.term) {
  | Label(name) =>
    switch (expected_labels) {
    | Some({ names, set }) when !Set.mem(set, name) => [
        InvalidLabel(name, names),
      ]
    | Some(_)
    | None =>
      is_repeated(first_labels, l)
        ? [DuplicateLabel(name, Label(name) |> Typ.temp)] : []
    }
  | ExplicitNonlabel
  | EmptyHole
  | Invalid(_)
  | MultiHole(_) => []
  };

/* The known labels of the product [ana], if it is one, and how many of
   its entries are open (Typ.is_open_entry) */
let product_labels = (ctx: Ctx.t, ana: Typ.t): option((list(string), int)) =>
  switch (MatchedTyp.head(ctx, ana).term) {
  | Prod(ts) =>
    let names =
      List.filter_map(
        ~f=t => Typ.match_tup_label(t) |> Option.map(~f=fst),
        ts,
      );
    let open_entries = List.count(ts, ~f=Typ.is_open_entry);
    Some((names, open_entries));
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Deferral
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => None
  };

/* The known labels of the product [ana], if it is one */
let labels_of_ana = (ctx: Ctx.t, ana: Typ.t): option(list(string)) =>
  product_labels(ctx, ana) |> Option.map(~f=fst);

let asks_for_labels = (ctx: Ctx.t, ana: Typ.t): bool =>
  switch (Typ.tuple_type(MatchedTyp.head(ctx, ana))) {
  | Entries(entries) =>
    List.exists(entries, ~f=entry =>
      switch (entry) {
      | Labeled(_) => !TupleEntry.label_unknown(entry)
      | Unlabeled(_) => false
      }
    )
  | MayBeTuple
  | NoTuple => false
  };

/* Whether no tuple is of type `ty`. A type not known yet may still turn out
   to be a tuple type. */
let is_no_tuple = (ctx: Ctx.t, ty: Typ.t): bool => {
  let head = MatchedTyp.head(ctx, ty);
  switch (head.term) {
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | TypAbs(_)
  | TypTuple(_)
  | Deferral
  | Label(_)
  | Poly(_)
  | ProofOf(_) => true
  /* An application that is still one is of a type variable, or of a recursive
     type with no unrolling. */
  | TypParamAp(_) => Option.is_none(Typ.recursive_head(head))
  | Prod(_)
  | Unknown(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
  };
};

/* What the value of a tuple's only entry is expected to be, whatever the
   entry's label: the field of a tuple type of one field, or [ana] itself
   where no tuple is expected, as (1) is just 1. */
let sole_value_type = (ctx: Ctx.t, ana: Typ.t): option(Typ.t) =>
  switch (MatchedTyp.head(ctx, ana).term) {
  | Prod([field]) => Some(TupleEntry.value(field))
  | Prod([])
  | Prod([_, _, ..._]) => None
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Deferral
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => is_no_tuple(ctx, ana) ? Some(ana) : None
  };

/* The field of a tuple type with one labeled field, and its label and type.
   None for a recursive type, and for a recursive family at its arguments, also
   where it unrolls to such a tuple: `type R = (x=R)` would take a label more
   without end, and a value of unknown type is not known to be in as many of
   them as the type it is cast to. */
let sole_labeled_field =
    (ctx: Ctx.t, ana: Typ.t)
    : option((TupleEntry.t(Typ.t), LabeledTuple.label, Typ.t)) =>
  switch (Typ.tuple_type(Typ.weak_head_normalize(ctx, ana))) {
  | Entries([entry]) =>
    Typ.match_tup_label(entry)
    |> Option.map(~f=((label, ty)) => (entry, label, ty))
  | Entries([] | [_, _, ..._])
  | MayBeTuple
  | NoTuple => None
  };

/* Whether a tuple whose only entry is of type `entry` has the wrong label for
   a tuple type whose only field is of type `field`, as (a=1) has for (b=Int).
   It is not the value of that field with its label left out, as (a=1) is for
   (b=(a=Int)): no tuple is of type `field`. */
let mislabels_sole_field =
    (ctx: Ctx.t, ~field: Typ.t, entry: TupleEntry.t(Typ.t)): bool =>
  Option.is_some(Typ.match_tup_label(entry)) && is_no_tuple(ctx, field);

/* The parts of `e` that give its value, and so are expected to be of the type
   that `e` is: the branches of an if or a case, the end of a let. */
let value_positions = (e: Exp.t): list(Exp.t) =>
  switch (e.term) {
  | If(_, e1, e2) => [e1, e2]
  | Match(_, rules) => List.map(~f=snd, rules)
  | Parens(e)
  | Projector(_, e)
  | Let(_, _, e)
  | Theorem(_, _, e)
  | TyAlias(_, _, e)
  | Use(_, e)
  | Seq(_, e)
  | Filter(_, e)
  | ModuleExp(_, _, e) => [e]
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | Test(_)
  | HintedTest(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | TupleExtension(_)
  | Asc(_)
  | Module(_) => []
  };

/* The entries of a tuple literal */
let literal_entries = (e: Exp.t): option(list(TupleEntry.t(Exp.t))) =>
  switch (e.term) {
  | Tuple(entries) => Some(entries)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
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
  | Filter(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Module(_)
  | ModuleExp(_)
  | Parens(_)
  | Projector(_) => None
  };

/* The entries of `e` if it is a tuple literal with labels of its own. Where a
   tuple type of one label is expected, such a literal must have that label. Any
   other expression whose value is not of the type is put into the tuple
   instead, whatever labels its value has:

     let y : (c=(a=Int, b=Int)) = (a=1, b=2) in y                    error
     let x = (a=1, b=2) in let y : (c=(a=Int, b=Int)) = x in y       (c=x)

   Labels are inferred for literals where a type is expected. This is not stable
   under giving the value a name, as constructor inference for sum types is not
   either.

   An entry has a label of its own only if it has a name: `(1, 2)` has none, and
   neither has `(_=1)`, whose `_` says so. A label that is still a hole may yet
   be filled with `_`. */
let has_own_label = (entries: list(TupleEntry.t('e))): bool =>
  List.exists(entries, ~f=entry =>
    Option.is_some(TupleEntry.known_label_name(entry))
  );
let labeled_literal = (e: Exp.t): option(list(TupleEntry.t(Exp.t))) =>
  literal_entries(Exp.strip_wrappers(e)) |> Option.filter(~f=has_own_label);

/* The same for patterns: `(b=x)` is not for a type (a=(b=Int)), and `x` and
   `(x, y)` are put into a tuple of one label. A pattern that repeats a label is
   wrong by itself. */
let labeled_pattern = (p: Pat.t): option(list(TupleEntry.t(Pat.t))) =>
  switch (Pat.strip_wrappers(p).term) {
  | Tuple(entries) =>
    Option.some_if(
      has_own_label(entries)
      && count_distinct(entries) == List.length(entries),
      entries,
    )
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Var(_)
  | Parens(_)
  | Projector(_)
  | Ap(_)
  | LabelLit(_)
  | Asc(_) => None
  };

/* A literal in a branch is as much written where the type is expected as one
   that is the whole expression. */
let rec gives_labeled_literal = (e: Exp.t): bool =>
  Option.is_some(labeled_literal(e))
  || List.exists(value_positions(e), ~f=gives_labeled_literal);

/* The labels that are missing around a literal with these entries for it to be
   of type `ana`, outermost first, and the type expected within them: `c` and `d`
   for (a=1, b=2) where (c=(d=(a=Int, b=Int))) is expected. No labels if the
   literal is to be read against `ana` itself. None if labels around it would not
   help: where no tuple is expected within them, or none with the label of the
   literal's one entry. In (b=(x=1, y=2)) for (a=(x=Int, y=Int)), b is written
   for a. */
let rec labels_missing_around =
        (ctx: Ctx.t, ana: Typ.t, entries: list(TupleEntry.t('e)))
        : option((list(LabeledTuple.label), Typ.t)) => {
  let is_only_entry_for = field =>
    switch (entries) {
    | [entry] =>
      TupleEntry.may_line_up(
        Typ.label_claim(field),
        TupleEntry.term_claim(entry),
      )
    | []
    | [_, _, ..._] => false
    };
  switch (sole_labeled_field(ctx, ana)) {
  | Some((field, _, _)) when is_only_entry_for(field) => Some(([], ana))
  | Some((_, label, ty)) =>
    labels_missing_around(ctx, ty, entries)
    |> Option.map(~f=((labels, ty)) => ([label, ...labels], ty))
  | None =>
    let may_be_read =
      switch (Typ.tuple_type(MatchedTyp.head(ctx, ana)), entries) {
      | (NoTuple, _) => false
      | (MayBeTuple, _) => true
      | (Entries(fields), [_]) => List.exists(fields, ~f=is_only_entry_for)
      | (Entries(_), [] | [_, _, ..._]) => true
      };
    may_be_read ? Some(([], ana)) : None;
  };
};

/* The labels a tuple with these entries, analyzed against [ana], may have,
   if they are known. An open entry of [ana] may take a label [ana] lacks:
   while the tuple has no more such labels than [ana] has open entries, this
   is None and the tuple's type says whether they fit. None too when [ana] is
   not a product, except that a single entry may have no label where no tuple
   is expected. */
let expected_labels_of_ana =
    (ctx: Ctx.t, ana: Typ.t, entries: list(TupleEntry.t('e)))
    : option(expected_labels) =>
  switch (product_labels(ctx, ana), entries) {
  | (Some((names, open_entries)), _) =>
    let expected = expected_labels(names);
    let lacked =
      List.filter_map(entries, ~f=TupleEntry.known_label_name)
      |> List.count(~f=l => !Set.mem(expected.set, l));
    open_entries > 0 && lacked <= open_entries ? None : Some(expected);
  | (None, [_]) =>
    is_no_tuple(ctx, ana) ? Some(expected_labels([])) : None
  | (None, [] | [_, _, ..._]) => None
  };

/* Why a tuple of type `syn` does not fit the tuple type `ana`, when their
   shapes differ: their sizes and, if the tuple has labels, the labels it is
   missing. A label it should not have is not said here: it is marked on its
   own label. None when either is not a tuple, or is the empty one, or their
   sizes agree and no label is missing: the types say more. No label is
   missing when either has a label hole, as it could be any of them. The
   tuple's size is `written_size` if it is given, as syn leaves out repeated
   labels. */
let shape_mismatch_message =
    (~written_size=?, ctx: Ctx.t, ~ana: Typ.t, ~syn: Typ.t): option(string) => {
  let labels = (ty: Typ.t) =>
    switch (MatchedTyp.head(ctx, ty).term) {
    | Prod([_, ..._] as tys) =>
      Some((
        List.map(tys, ~f=t => Typ.match_tup_label(t) |> Option.map(~f=fst)),
        List.exists(tys, ~f=TupleEntry.label_unknown),
      ))
    | Prod([])
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Deferral
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Sig(_) => None
    };
  switch (labels(ana), labels(syn)) {
  | (Some((expected, ana_has_hole)), Some((actual, syn_has_hole))) =>
    let expected_names = List.filter_opt(expected);
    let actual_names = List.filter_opt(actual);
    let not_in = (names, name) =>
      !List.mem(names, name, ~equal=String.equal);
    let missing =
      List.is_empty(actual_names) || ana_has_hole || syn_has_hole
        ? [] : List.filter(expected_names, ~f=not_in(actual_names));
    let expected_size = List.length(expected);
    let actual_size =
      Option.value(written_size, ~default=List.length(actual));
    let size = n => Printf.sprintf("%d element%s", n, n == 1 ? "" : "s");
    let quoted = names =>
      String.concat(
        ~sep=", ",
        List.map(names, ~f=Token.quote_label_when_necessary),
      );
    let sizes =
      expected_size == actual_size
        ? None
        : Some(
            Printf.sprintf(
              "Expecting a tuple of %s but got %s",
              size(expected_size),
              size(actual_size),
            ),
          );
    let labels = names =>
      (List.length(names) == 1 ? "label " : "labels ") ++ quoted(names);
    let missing_labels =
      List.is_empty(missing) ? None : Some("missing " ++ labels(missing));
    switch (sizes, missing_labels) {
    | (None, None) => None
    | (Some(sizes), None) => Some(sizes)
    | (Some(sizes), Some(missing_labels)) =>
      Some(sizes ++ "; " ++ missing_labels)
    | (None, Some(missing_labels)) =>
      Some(
        String.capitalize(missing_labels)
        ++ "; expecting "
        ++ labels(expected_names),
      )
    };
  | _ => None
  };
};

/* Whether the labels a tuple repeats say all there is to say about why it
   does not fit `ana`: ana is a tuple type of a size the tuple has, counting
   all of its entries, as many as are `written`, or only some or none of those
   that repeat a label, which leaves out all but the `distinct` ones its type
   has. A tuple of any other size is the wrong size whatever its labels
   are. */
let repeats_explain_misfit =
    (ctx: Ctx.t, ~ana: Typ.t, ~written: int, ~distinct: int): bool =>
  distinct < written
  && (
    switch (MatchedTyp.head(ctx, ana).term) {
    | Prod(tys) =>
      let expected = List.length(tys);
      distinct <= expected && expected <= written;
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Deferral
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_) => false
    }
  );

type partial_application = {
  placed: list((TupleEntry.t(Typ.t), TupleEntry.t(Exp.t))),
  left: Typ.t,
  is_labeled_alone: bool,
  is_out_of_order: bool,
};

let expected_input = (ctx: Ctx.t, ana: Typ.t): Typ.t =>
  MatchedTyp.arrow_tolerant(ctx, ana) |> fst |> MatchedTyp.head(ctx);

/* Whether a function's arguments of the type have no labels. An open entry may
   have one, and says nothing if they are all open. */
let is_without_labels = (input: Typ.t): bool =>
  switch (Typ.tuple_type(input)) {
  | NoTuple => true
  | MayBeTuple => false
  | Entries(entries) =>
    List.for_all(entries, ~f=entry =>
      switch (TupleEntry.label_status(entry)) {
      | NoLabel => true
      | Named(_)
      | UnknownLabel => false
      }
    )
    && !List.for_all(entries, ~f=Typ.is_open_entry)
  };

let partial_application =
    (
      ctx: Ctx.t,
      ~ana: Typ.t,
      fields: list(TupleEntry.t(Typ.t)),
      written: list(TupleEntry.t(Exp.t)),
    )
    : partial_application => {
  /* The arguments in the order of the fields, with the labels they are inferred
     to have, and in each its index and the argument as written */
  let by_field =
    List.mapi(written, ~f=(i, arg) => TupleEntry.map(_ => (i, arg), arg))
    |> Typ.align_entries(fields)
    |> List.zip_exn(fields);
  let index = ((_, placed)) => fst(TupleEntry.value(placed));
  let as_written = ((_, placed)) => snd(TupleEntry.value(placed));
  let is_left = x => Exp.is_deferral(TupleEntry.value(as_written(x)));
  let in_order_written =
    List.sort(by_field, ~compare=(x, y) =>
      Int.compare(index(x), index(y))
    );
  let left = List.filter(in_order_written, ~f=is_left);
  /* The function puts them in its own order if their names say it. */
  let has_order_of_names =
    TupleEntry.in_order_of_names(
      ~place=Typ.label_claim,
      ~entry=TupleEntry.term_claim,
      fields,
      List.map(by_field, ~f=snd),
    )
    |> Option.is_some;
  let placed = has_order_of_names ? in_order_written : by_field;
  /* Whether arguments that come for these without labels are placed as they are
     written: they go to the deferrals in the order these are placed. */
  let come_in_order = left =>
    List.is_sorted(left, ~compare=(x, y) =>
      Int.compare(index(x), index(y))
    );
  let keep_labels =
    !is_without_labels(expected_input(ctx, ana))
    || !come_in_order(List.filter(placed, ~f=is_left));

  /* Names are placed first, and the others around them. So a label in the rest
     may move an argument, unless those without a name are all of the rest and
     nothing else, which is then placed as at once, or every parameter is `?`. */
  let is_named = ((field, _) as x) =>
    switch (
      TupleEntry.known_label_name(field),
      TupleEntry.known_label_name(as_written(x)),
    ) {
    | (Some(name), Some(name')) => String.equal(name, name')
    | (Some(_) | None, _) => false
    };
  let moves_none =
    List.for_all(fields, ~f=Typ.is_open_entry)
    || List.for_all(by_field, ~f=x => !Bool.equal(is_named(x), is_left(x)));
  /* If only one deferral has no label, it may have its parameter's: that name
     moves nothing. */
  let has_no_label = x =>
    switch (as_written(x)) {
    | Grammar.Unlabeled(_) => true
    | Labeled(_) => false
    };
  let keep_names = moves_none || List.count(left, ~f=has_no_label) <= 1;
  let field_left = ((field, placed) as x) => {
    let typed = entry => TupleEntry.map(_ => TupleEntry.value(field), entry);
    Typ.closed_if(
      !moves_none,
      if (!keep_labels) {
        Unlabeled(TupleEntry.value(field));
      } else if (keep_names) {
        switch (placed) {
        | Grammar.Labeled(_) => typed(placed)
        | Unlabeled(_) => field
        };
      } else {
        typed(as_written(x));
      },
    );
  };
  let has_name_left = x =>
    Option.is_some(TupleEntry.known_label_name(field_left(x)));
  let is_labeled_alone =
    switch (left) {
    | [x] => has_name_left(x)
    | []
    | [_, _, ..._] => false
    };
  /* A deferral has no inferred label if the type of the rest says it: what
     comes without one then is not to get it here. */
  let is_told_by_rest = x =>
    keep_labels && keep_names && is_left(x) && !is_labeled_alone;
  {
    placed:
      List.map(
        placed,
        ~f=((field, inferred) as x) => {
          let arg = as_written(x);
          (
            field,
            is_told_by_rest(x)
              ? arg : TupleEntry.map(_ => TupleEntry.value(arg), inferred),
          );
        },
      ),
    left:
      switch (left) {
      /* a single one without a label is a value by itself */
      | [(field, _)] when !is_labeled_alone => TupleEntry.value(field)
      | []
      | [_, ..._] => Prod(List.map(left, ~f=field_left)) |> Typ.temp
      },
    is_labeled_alone,
    is_out_of_order:
      !
        come_in_order(
          List.filter(placed, ~f=x => is_left(x) && !has_name_left(x)),
        ),
  };
};

let elab_partial_application =
    (
      ctx: Ctx.t,
      ~ana: Typ.t,
      ~annotation: IdTagged.IdTag.t,
      ~ty_out: Typ.t,
      { left, is_labeled_alone, _ }: partial_application,
      fn: Exp.t,
      args: list(TupleEntry.t(Exp.t)),
    )
    : Exp.t => {
  let ap = (args): Exp.t => {
    term: DeferredAp(fn, args),
    annotation,
  };
  if (is_labeled_alone) {
    let ap =
      List.map(
        args,
        ~f=
          TupleEntry.map((arg: Exp.t) =>
            Exp.is_deferral(arg)
              ? {
                ...arg,
                term: (Deferral(InApLabeled): Exp.term),
              }
              : arg
          ),
      )
      |> ap;
    /* What it is applied to there may come without the label: only a cast puts
       it into the tuple. */
    let input = expected_input(ctx, ana);
    switch (Typ.tuple_type(input)) {
    | MayBeTuple when !Typ.is_syn_switch(input) =>
      StaticsBase.cast(ctx, ap, Arrow(left, ty_out) |> Typ.temp)
    | MayBeTuple
    | Entries(_)
    | NoTuple => ap
    };
  } else {
    ap(args);
  };
};

/* Match a tuple's entries with the tuple type `ana` it is expected to be:
   each entry in the order it was matched in, with the label it is inferred to
   have, if any, and the entries' expected types in that order.

   An entry whose label ana does not have (it is not among expected_labels),
   or that repeats an earlier entry's where ana is a tuple type, is marked on
   its label (check_label) and expects nothing. If the tuple fits ana once
   those entries are left out, the rest are matched without them, so each is
   still checked against its own type, though the tuple is still too long. If
   they fit by position with their labels set aside, where no label is
   expected, their labels are all that is wrong with the tuple, and the third
   result says so. A single entry's label, unexpected or malformed, is always
   all that is wrong: its mark says which label is expected, if any. */
let match_entries =
    (
      ctx: Ctx.t,
      ~expected_labels: option(expected_labels),
      ana: Typ.t,
      entries: list(TupleEntry.t('e)),
    )
    : (
        list((option(string), TupleEntry.t('e))),
        list(TupleEntry.t(Typ.t)),
        bool,
      ) => {
  let first_labels =
    Option.is_some(product_labels(ctx, ana))
      ? first_labels(entries) : no_labels;
  let unexpected = (entry: TupleEntry.t('e)) =>
    switch (entry) {
    | Labeled(_, l, _) =>
      !List.is_empty(check_label(~expected_labels, ~first_labels, l))
    | Unlabeled(_) => false
    };
  /* What an entry is matched by. A repeated label is matched like one that
     ana does not have, so that it takes no other entry's place: as a name no
     label has. */
  let claim = (entry: TupleEntry.t('e)): TupleEntry.claim =>
    switch (entry) {
    | Labeled(eq, l, _) when is_repeated(first_labels, l) =>
      Written(eq, Label.temp(Label("")))
    | Labeled(_)
    | Unlabeled(_) => TupleEntry.term_claim(entry)
    };
  let nothing_expected = Grammar.Unlabeled(Unknown(Internal) |> Typ.temp);
  /* An unlabeled entry matched to a labeled field records the label it is
     inferred to have. */
  let match_with_ana = entries => {
    let (entries, tys) = MatchedTyp.prod_strict(ctx, entries, claim, ana);
    let unnamed = List.map(~f=entry => (None: option(string), entry));
    switch (tys) {
    | None => (unnamed(entries), None)
    | Some(fields) => (
        List.map2_exn(fields, entries, ~f=(field, entry) =>
          (
            Typ.match_tup_label(field)
            |> Option.bind(~f=((name, _)) =>
                 TupleEntry.inferred_label(name, entry)
               ),
            entry,
          )
        ),
        tys,
      )
    };
  };
  /* Its own error, if not one check_label sees */
  let malformed = (entry: TupleEntry.t('e)) =>
    switch (entry) {
    | Labeled(_, { term: Invalid(_) | MultiHole(_), _ }, _) => true
    | Labeled(_, { term: Label(_) | ExplicitNonlabel | EmptyHole, _ }, _)
    | Unlabeled(_) => false
    };
  let sole_value_type =
    switch (entries) {
    | [entry] when unexpected(entry) || malformed(entry) =>
      sole_value_type(ctx, ana)
    | [_]
    | []
    | [_, _, ..._] => None
    };
  let (matched, tys, fits_without_unexpected) =
    switch (sole_value_type, List.exists(entries, ~f=unexpected)) {
    | (Some(ty), _) => (
        List.map(entries, ~f=entry => (None, entry)),
        Some([Grammar.Unlabeled(ty)]),
        true,
      )
    | (None, false) =>
      let (matched, tys) = match_with_ana(entries);
      (matched, tys, false);
    | (None, true) =>
      switch (
        match_with_ana(List.filter(entries, ~f=entry => !unexpected(entry)))
      ) {
      | (matched, Some(matched_tys)) =>
        /* Back in the written order, the matched entries in the order
           they were matched in. */
        let (matched, tys, _) =
          List.fold(
            entries,
            ~init=([], [], List.zip_exn(matched, matched_tys)),
            ~f=((acc, tys, rest), entry) =>
            switch (unexpected(entry), rest) {
            | (true, _) => (
                [(None, entry), ...acc],
                [nothing_expected, ...tys],
                rest,
              )
            | (false, [(entry', ty), ...rest]) => (
                [entry', ...acc],
                [ty, ...tys],
                rest,
              )
            | (false, []) =>
              failwith(
                "match_entries: fewer entries matched than were expected",
              )
            }
          );
        /* Each unexpected label is marked on its own, but the tuple still
           has more entries than expected, which is marked on it. */
        (List.rev(matched), Some(List.rev(tys)), false);
      | (_, None) =>
        /* Matched as written, as in (a=1, 2) against (Int, Int). If each
           unexpected entry lands where no label is expected, and the others
           fit, its label is all that is wrong with it: its value is checked
           against its place's type. */
        let (matched, tys) = match_with_ana(entries);
        let fits =
          Option.exists(
            tys,
            ~f=
              List.for_all2_exn(matched, ~f=((_, entry), ty) =>
                Typ.entry_may_fit(
                  ~label_is_marked=unexpected(entry),
                  ty,
                  entry,
                )
              ),
          );
        /* If not, an unexpected entry still expects nothing. */
        let tys =
          fits
            ? tys
            : Option.map(tys, ~f=tys =>
                List.map2_exn(matched, tys, ~f=((_, entry), ty) =>
                  unexpected(entry) ? nothing_expected : ty
                )
              );
        (matched, tys, fits);
      }
    };
  let tys =
    Option.value(tys, ~default=List.map(matched, ~f=_ => nothing_expected));
  (matched, tys, fits_without_unexpected);
};

/* Apply inferred_label to an info record and update the map if needed.
   Works for both exp and pat by taking updater functions. */
let apply_inferred_label_exp =
    (~inferred_label: option(string), info: Info.exp, m: Map.t)
    : (Info.exp, Map.t) =>
  switch (inferred_label) {
  | Some(_) =>
    let info = {
      ...info,
      inferred_label,
    };
    let m = Map.add_info(Exp.info_ids(info.user_term), InfoExp(info), m);
    (info, m);
  | None => (info, m)
  };

let apply_inferred_label_pat =
    (~inferred_label: option(string), info: Info.pat, m: Map.t)
    : (Info.pat, Map.t) =>
  switch (inferred_label) {
  | Some(_) =>
    let info = {
      ...info,
      inferred_label,
    };
    let m = Map.add_info(Pat.info_ids(info.user_term), InfoPat(info), m);
    (info, m);
  | None => (info, m)
  };
