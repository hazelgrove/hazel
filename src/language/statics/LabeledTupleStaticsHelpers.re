/* Labeled tuple statics shared by the Exp and Pat tuple cases. */

module Map = StaticsBase.Map;
module Info = StaticsBase.Info;

/* The first label a tuple has of each name. A later one of the name repeats it.
   The first has the label's place in the tuple, so the later ones are marked. */
type first_labels = String.Map.t(Label.t);
let no_labels: first_labels = String.Map.empty;
let first_of_labels = (labels: list(Label.t)): first_labels =>
  List.fold(labels, ~init=no_labels, ~f=(first, l) =>
    switch (Label.name(l)) {
    | Some(name) when !Core.Map.mem(first, name) =>
      Core.Map.set(first, ~key=name, ~data=l)
    | Some(_)
    | None => first
    }
  );
let first_labels = (entries: list(TupleEntry.t('e))): first_labels =>
  entries
  |> List.filter_map(~f=entry =>
       switch (entry) {
       | Grammar.Labeled(_, l, _) => Some(l)
       | Unlabeled(_) => None
       }
     )
  |> first_of_labels;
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
  | TypeMember(_)
  | Sig(_) => None
  };

/* The known labels of the product [ana], if it is one */
let labels_of_ana = (ctx: Ctx.t, ana: Typ.t): option(list(string)) =>
  product_labels(ctx, ana) |> Option.map(~f=fst);

/* As TypWalk has it, each type is looked at once, though `type F2 = F1 -> F1`
   has another many times: by its hash, as an application of a type function
   gives new objects. Nothing is kept for the first few, as most are small. */
let asks_for_labels = (ctx: Ctx.t, ana: Typ.t): bool => {
  let steps_to_keep = 50;
  let steps = ref(0);
  let found = lazy(Hashtbl.Poly.create());
  let rec go_in = (ctx: Ctx.t, ty: Typ.t): bool => {
    incr(steps);
    switch (steps^ > steps_to_keep ? TypHash.hash(ty) : None) {
    | Some(key) =>
      let found = Lazy.force(found);
      switch (Hashtbl.find(found, key)) {
      | Some(asks) => asks
      | None =>
        let asks = of_head(ctx, ty);
        Hashtbl.set(found, ~key, ~data=asks);
        asks;
      };
    | None => of_head(ctx, ty)
    };
  }
  and of_head = (ctx, ty) => {
    let go = go_in(ctx);
    /* Its variables are other types in it, also where it has a name of ctx. */
    let under = (tpat, body) => {
      let (ctx, _, body) = Typ.under_binder(ctx, tpat, body);
      go_in(ctx, body);
    };
    switch (Typ.weak_head_normalize(ctx, ty).term) {
    | Prod(entries) =>
      List.exists(entries, ~f=entry =>
        !Typ.is_open_entry(entry) || go(TupleEntry.value(entry))
      )
    | List(ty) => go(ty)
    | Arrow(ty_in, ty_out) => go(ty_in) || go(ty_out)
    | Rec(tpat, body)
    | Poly(tpat, body)
    | TypAbs(tpat, body) => under(tpat, body)
    | Sum(m) =>
      List.exists(
        m,
        ~f=
          fun
          | ConstructorMap.Variant(_, _, Some(ty)) => go(ty)
          | Variant(_, _, None)
          | BadEntry(_) => false,
      )
    /* What is left is of a recursive family, or of a type variable. */
    | TypParamAp(fn, arg) => go(fn) || go(arg)
    | TypTuple(args) => List.exists(args, ~f=go)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Deferral
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypeMember(_)
    | Sig(_) => false
    };
  };
  go_in(ctx, ana);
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
  | TypeMember(_)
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
  | TypeMember(_)
  | Sig(_) => is_no_tuple(ctx, ana) ? Some(ana) : None
  };

/* How often one recursive type is unrolled on the way through the labels around
   a value, before they are taken to have no end */
let max_unrollings = 16;

/* The field of a tuple type with one labeled field, and its label and type.
   A recursive type is what it unrolls to here too. None for one that is
   nothing but labels, as `type R = (x=R)` and its unrolling are: a value would
   take a label more without end. */
let sole_labeled_field = {
  let field = (ctx, ty) =>
    switch (Typ.tuple_type(MatchedTyp.head(ctx, ty))) {
    | Entries([entry]) =>
      Typ.match_tup_label(entry)
      |> Option.map(~f=((label, ty)) => (entry, label, ty))
    | Entries([] | [_, _, ..._])
    | MayBeTuple
    | NoTuple => None
    };
  /* Whether the labels around a value of [ty] end. Other recursive types within
     one another do, however many, as there are only so many in a type. Without
     end, one of them comes again and again, perhaps at other arguments, which
     may grow, so that only the type without them is the same. [unrolled] are
     these, one for each time. */
  let rec ends = (~unrolled, ctx, ty) =>
    switch (field(ctx, ty)) {
    | None => true
    | Some((_, _, inner)) =>
      switch (Typ.recursive_head(Typ.weak_head_normalize(ctx, ty))) {
      | None => ends(~unrolled, ctx, inner)
      | Some(head) =>
        List.count(unrolled, ~f=Typ.fast_equal(head)) < max_unrollings
        && ends(~unrolled=[head, ...unrolled], ctx, inner)
      }
    };
  (ctx: Ctx.t, ana: Typ.t) => (
    switch (field(ctx, ana)) {
    | Some((_, _, inner)) as found when ends(~unrolled=[], ctx, inner) => found
    | Some(_)
    | None => None
    }:
      option((TupleEntry.t(Typ.t), LabeledTuple.label, Typ.t))
  );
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
   be filled with `_`. A literal that repeats a label is wrong by itself. */
let has_own_labels = (entries: list(TupleEntry.t('e))): bool =>
  List.exists(entries, ~f=entry =>
    Option.is_some(TupleEntry.known_label_name(entry))
  )
  && count_distinct(entries) == List.length(entries);
let labeled_literal = (e: Exp.t): option(list(TupleEntry.t(Exp.t))) =>
  literal_entries(Exp.strip_wrappers(e)) |> Option.filter(~f=has_own_labels);

/* The same for patterns: `(b=x)` is not for a type (a=(b=Int)), and `x` and
   `(x, y)` are put into a tuple of one label. */
let labeled_pattern = (p: Pat.t): option(list(TupleEntry.t(Pat.t))) =>
  switch (Pat.strip_wrappers(p).term) {
  | Tuple(entries) => Option.some_if(has_own_labels(entries), entries)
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

/* Whether e is a constructor or its (full or partial) application, which is
   never a tuple, though it synthesizes ? where only the type inside a label
   declares the constructor (or declares it with a different arity). A
   capitalized name whose newest binding is a variable, such as a module's, is
   not a constructor. */
let is_constructed_exp = (ctx: Ctx.t, e: Exp.t): bool => {
  let name =
    switch (Exp.strip_wrappers(e).term) {
    | Constructor(name, _) => Some(name)
    | Ap(_, fn, _)
    | DeferredAp(fn, _) => Exp.ctr_name(fn)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | Fun(_)
    | TypFun(_)
    | Tuple(_)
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
    | TypAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(_)
    | Closure(_)
    | Parens(_)
    | Projector(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | Module(_)
    | ModuleExp(_) => None
    };
  switch (Option.map(name, ~f=Ctx.lookup_value(ctx))) {
  | Some(Some(Constructor(_)) | None) => true
  | Some(Some(Variable(_)))
  | None => false
  };
};

/* The same for a pattern, where a capitalized name is always a
   constructor's */
let is_constructed_pat = (p: Pat.t): bool =>
  switch (Pat.strip_wrappers(p).term) {
  | Constructor(_) => true
  | Ap(fn, _) => Option.is_some(Pat.ctr_name(fn))
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Cons(_)
  | Var(_)
  | Tuple(_)
  | LabelLit(_)
  | Parens(_)
  | Projector(_)
  | Asc(_) => false
  };

let type_of_unlabeled = (e: Exp.t, ty: Typ.t): TupleEntry.t(Typ.t) => {
  let is_hole =
    switch (Exp.strip_wrappers(e).term) {
    | EmptyHole => true
    /* anything else is written */
    | _ => false
    };
  Typ.closed_if(!is_hole, Unlabeled(ty));
};

/* A module that is written out has labels of its own too, or no member at all:
   its members are what the signature is compared with. */
let is_module_literal = (e: Exp.t): bool =>
  switch (Exp.strip_wrappers(e).term) {
  | Module(_) => true
  | Tuple(_)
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
  | ModuleExp(_)
  | Parens(_)
  | Projector(_) => false
  };

/* A literal in a branch is as much written where the type is expected as one
   that is the whole expression. */
let rec gives_labeled_literal = (e: Exp.t): bool =>
  Option.is_some(labeled_literal(e))
  || is_module_literal(e)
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

/* A join may take labels around the whole value. Its branches have
   their own facts. A literal with its own labels must be read as written.
   Keep the missing labels for statics to mark the offending entries. */
let literal_type = (ctx, ~joined, ana, entries) =>
  switch (labels_missing_around(ctx, ana, entries)) {
  | Some(([l, ...ls], inner)) when !joined && has_own_labels(entries) =>
    Error((l, ls, inner))
  | Some((_, ty)) => Ok(Some(ty))
  | None => Ok(None)
  };

/* Only a refused lift needs a special mark. Mismatches of individual
   entries are reported by match_entries when the literal is checked. */
let refused_labels = (ctx, ana, e) =>
  literal_entries(Exp.strip_wrappers(e))
  |> Option.bind(~f=entries =>
       literal_type(ctx, ~joined=false, ana, entries)
       |> Result.error
       |> Option.map(~f=missing => (entries, missing))
     );

let match_literal = (ctx, ~joined, ana, entries) => {
  open Util.OptUtil.Syntax;
  let* ty =
    literal_type(ctx, ~joined, ana, entries) |> Result.ok |> Option.join;
  let (entries, fields) =
    MatchedTyp.prod_strict(ctx, entries, TupleEntry.term_claim, ty);
  let* fields = fields;
  Option.some_if(
    List.for_all2_exn(
      fields,
      entries,
      ~f=Typ.entry_may_fit(~label_is_marked=false),
    ),
    (entries, fields),
  );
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

/* A piece of a message the cursor inspector also shows: joined to text in
   ErrorPrint, rendered with label styling in CursorInspector. */
type message_part =
  | Text(string)
  | Label(LabeledTuple.label);

let named_labels_parts =
    (names: list(LabeledTuple.label)): list(message_part) => [
  Text(List.length(names) == 1 ? "label " : "labels "),
  ...List.intersperse(
       List.map(names, ~f=name => Label(name)),
       ~sep=Text(", "),
     ),
];

/* Why a tuple of type `syn` does not fit the tuple type `ana`, when their
   shapes differ: their sizes and, if the tuple has labels, the labels it is
   missing. A label it should not have is not said here: it is marked on its
   own label. None when either is not a tuple, or is the empty one, or their
   sizes agree and no label is missing: the types say more. No label is
   missing when either has a label hole, as it could be any of them. The
   tuple's size is `written_size` if it is given, as syn leaves out repeated
   labels. */
let shape_mismatch_message =
    (~written_size=?, ctx: Ctx.t, ~ana: Typ.t, ~syn: Typ.t)
    : option(list(message_part)) => {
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
    | Sig(_)
    | TypeMember(_) => None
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
    switch (sizes, missing) {
    | (None, []) => None
    | (Some(sizes), []) => Some([Text(sizes)])
    | (Some(sizes), [_, ..._]) =>
      Some([Text(sizes ++ "; missing "), ...named_labels_parts(missing)])
    | (None, [_, ..._]) =>
      Some(
        [Text("Missing "), ...named_labels_parts(missing)]
        @ [Text("; expecting "), ...named_labels_parts(expected_names)],
      )
    };
  | _ => None
  };
};

/* The labels written anywhere in a type */
let labels_in = (ty: Typ.t): list(LabeledTuple.label) => {
  let names = ref([]);
  TypWalk.each(
    ty =>
      switch (Typ.term_of(ty)) {
      | Prod(entries) =>
        List.iter(entries, ~f=entry =>
          switch (TupleEntry.known_label_name(entry)) {
          | Some(name) when !List.mem(names^, name, ~equal=String.equal) =>
            names := [name, ...names^]
          | Some(_)
          | None => ()
          }
        )
      | _ => ()
      },
    ty,
  );
  List.rev(names^);
};

let hidden_label_message =
    (ctx: Ctx.t, ~ana: option(Typ.t)=?, tys: list(Typ.t))
    : option(list(message_part)) => {
  let all = Option.to_list(ana) @ tys;
  let meet = tys =>
    switch (tys) {
    | [] => true
    | [first, ...rest] =>
      Option.is_some(Typ.meet_all(~empty=first, ctx, rest))
    };
  /* Normalized, so that an alias is read as what it stands for. */
  let shown = ty => Typ.as_shown(Typ.normalize(ctx, ty));
  if (meet(all) || !meet(List.map(all, ~f=shown))) {
    None;
  } else {
    let labels = ty => labels_in(Typ.normalize(ctx, ty));
    let diff = (xs, ys) =>
      List.filter(xs, ~f=x => !List.mem(ys, x, ~equal=String.equal));
    let in_any = tys =>
      List.stable_dedup(
        List.concat_map(tys, ~f=labels),
        ~compare=String.compare,
      );
    let expected = Option.value_map(ana, ~default=[], ~f=labels);
    let actual = in_any(tys);
    let missing =
      switch (ana) {
      | Some(_) => diff(expected, actual)
      /* No type is the expected one: a label that only some have */
      | None =>
        diff(
          actual,
          List.filter(actual, ~f=name =>
            List.for_all(tys, ~f=ty =>
              List.mem(labels(ty), name, ~equal=String.equal)
            )
          ),
        )
      };
    let unexpected = Option.is_some(ana) ? diff(actual, expected) : [];
    Some(
      switch (missing, unexpected) {
      | ([_, ..._], _) => [
          Text("missing "),
          ...named_labels_parts(missing),
        ]
      | ([], [_, ..._]) =>
        [Text("unexpected "), ...named_labels_parts(unexpected)]
        @ (
          List.is_empty(expected)
            ? [Text("; no labels were expected")]
            : [Text("; expecting "), ...named_labels_parts(expected)]
        )
      /* The same labels, at different places */
      | ([], []) => [Text("missing "), ...named_labels_parts(in_any(all))]
      },
    );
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
    | TypeMember(_)
    | Sig(_) => false
    }
  );

type partial_application = {
  placed: list((TupleEntry.t(Typ.t), TupleEntry.t(Exp.t))),
  left: Typ.t,
  takes: option(Typ.t),
};

/* Whether the only argument left, if `is_only`, or all of them, are expected
   without labels. An open entry may have one. */
let expects_no_labels = (ctx: Ctx.t, ~ana: Typ.t, ~is_only: bool): bool => {
  let (input, _) = MatchedTyp.arrow_tolerant(ctx, ana);
  switch (Typ.tuple_type(MatchedTyp.head(ctx, input))) {
  | NoTuple => true
  | MayBeTuple => false
  | Entries([] | [_, _, ..._]) when is_only => true
  | Entries(entries) =>
    List.for_all(entries, ~f=entry =>
      switch (TupleEntry.label_status(entry)) {
      | NoLabel => !Typ.is_open_entry(entry)
      | Named(_)
      | UnknownLabel => false
      }
    )
  };
};

let partial_application =
    (
      ctx: Ctx.t,
      ~ana: Typ.t,
      fields: list(TupleEntry.t(Typ.t)),
      written: list(TupleEntry.t(Exp.t)),
    )
    : partial_application => {
  let number = arg => Exp.deferral_number(TupleEntry.value(arg));
  let numbered = Exp.number_deferrals(written);
  let is_only = List.count(numbered, ~f=x => Option.is_some(number(x))) == 1;
  /* The only argument left is a value by itself, unless it has a name, or is
     written with `_` and the function's only one: f(_=_) takes (_=1), as f
     does. */
  let is_unnamed = entry =>
    is_only && Option.is_none(TupleEntry.known_label_name(entry));
  let bare = entry =>
    is_unnamed(entry)
    && !TupleEntry.label_unknown(entry)
    && List.length(fields) > 1
      ? Grammar.Unlabeled(TupleEntry.value(entry)) : entry;
  let placed =
    Typ.align_entries(fields, numbered)
    |> List.map2_exn(fields, ~f=(field, arg) =>
         (
           field,
           switch (number(arg), field, arg) {
           | (None, _, _) => arg
           /* The hole shows, also as the program runs, that the name is not
              known yet. */
           | (Some(_), Labeled(eq, l, _), Unlabeled(d))
               when
                 TupleEntry.label_unknown(field) && List.length(fields) > 1 =>
             Grammar.Labeled(eq, l, d)
           /* A `_` where the field has a name stays, and misfits. */
           | (Some(_), _, _) =>
             Option.is_none(TupleEntry.known_label_name(field))
               ? bare(arg) : arg
           },
         )
       );
  let waits =
    List.exists(placed, ~f=((_, arg)) => TupleEntry.label_unknown(arg));
  let left =
    List.filter(placed, ~f=((_, arg)) => Option.is_some(number(arg)))
    |> List.sort(~compare=((_, x), (_, y)) =>
         Option.compare(Int.compare, number(x), number(y))
       );
  let type_left = (~with_labels) => {
    let entry = ((field, arg)) =>
      switch (arg) {
      | _ when !with_labels => Grammar.Unlabeled(TupleEntry.value(field))
      | Grammar.Labeled(eq, l, _) =>
        bare(Grammar.Labeled(eq, l, TupleEntry.value(field)))
      | Unlabeled(_) when is_unnamed(field) =>
        Unlabeled(TupleEntry.value(field))
      | Unlabeled(_) => field
      };
    switch (List.map(left, ~f=entry)) {
    | [Unlabeled(ty)] => ty
    | entries => Prod(entries) |> Typ.temp
    };
  };
  let with_labels = !expects_no_labels(ctx, ~ana, ~is_only);
  {
    placed,
    left: waits ? Unknown(Internal) |> Typ.temp : type_left(~with_labels),
    takes:
      waits ? None : Some(type_left(~with_labels=with_labels || is_only)),
  };
};

let ascribe_partial_application =
    (ctx: Ctx.t, ~ty_out: Typ.t, { left, takes, _ }, d: Exp.t): list(Exp.t) => {
  let from = (ty: Typ.t) => Arrow(ty, ty_out) |> Typ.temp;
  switch (takes) {
  | None => []
  | Some(takes) =>
    let own =
      asks_for_labels(ctx, takes)
        ? [
          IdTagged.derived(
            ~salt="partial-application-type",
            Exp.rep_id(d),
            Asc(
              d,
              StaticsBase.embedded_typ(ctx, from(takes)) |> Typ.all_ids_temp,
            ): Exp.term,
          ),
        ]
        : [];
    StaticsBase.(
      add_cast(ascribe(ctx, Some(from(left)), _, from(takes)), d, own)
    );
  };
};

/* Only an unnamed entry can take a label from its field. */
let infer_labels = (entries, fields) =>
  List.map2_exn(fields, entries, ~f=(field, entry) =>
    (
      Typ.match_tup_label(field)
      |> Option.bind(~f=((name, _)) =>
           TupleEntry.inferred_label(name, entry)
         ),
      entry,
    )
  );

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
  /* Only recovery needs to give repeated labels a separate claim. */
  let match_with_ana = entries => {
    let (entries, tys) = MatchedTyp.prod_strict(ctx, entries, claim, ana);
    switch (tys) {
    | None => (List.map(entries, ~f=entry => (None, entry)), None)
    | Some(fields) => (infer_labels(entries, fields), tys)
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
    Option.value_or_thunk(tys, ~default=() => {
      List.map(matched, ~f=snd)
      |> TupleEntry.paths
      |> List.map(~f=part =>
           Grammar.Unlabeled(Typ.part_of_unknown(part, ana))
         )
    });
  (matched, tys, fits_without_unexpected);
};

/* Record the label inferred for an entry, in its info and in the map. */
let apply_inferred_label_exp =
    (~inferred_label: option(string), info: Info.exp, m: Map.t)
    : (Info.exp, Map.t) =>
  switch (inferred_label) {
  | Some(_) =>
    let labeled = (info: Info.exp) => {
      ...info,
      inferred_label,
    };
    /* An entry that was lifted into a tuple of one label is recorded as
       written, with its marks, which `info`, of the tuple, does not have. */
    (
      labeled(info),
      Map.update_exp(~default=info, Exp.rep_id(info.user_term), labeled, m),
    );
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
