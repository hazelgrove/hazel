/* Computed types (TyBase at IdTag annotations) and the algorithms statics
   and the evaluator run on them. A written type becomes one through
   Typ.compute. */

open Util;
open OptUtil.Syntax;

include TermBase.Ty;

let term_of: t => term = IdTagged.term_of;

let fresh = (term: term): t => {
  term,
  annotation: IdTagged.IdTag.fresh(),
};
/* temp assigns Id.invalid rather than a random id, which is much faster;
   most types are made and thrown away shortly after. */
let temp = (term: term): t => {
  term,
  annotation: IdTagged.IdTag.temp(),
};
let rewrap = (ty: t, term: term): t => {
  ...ty,
  term,
};

let unknown = (p: TyBase.provenance): t => temp(Unknown(p));
let atom = (cls: Atom.cls): t => temp(Atom(cls));
let arrow = (t1: t, t2: t): t => temp(Arrow(t1, t2));
let list = (t: t): t => temp(List(t));
let prod = (ts: list(t)): t =>
  temp(Prod(List.map(~f=t => TyBase.Unlabeled(t), ts)));
let var = (x: TypVar.t): t => temp(Var(x));
let binder = (x: TypVar.t): binder => {
  term: Some(x),
  annotation: IdTagged.IdTag.fresh(),
};

[@deriving (show({with_path: false}), sexp, yojson)]
type source = {
  id: Id.t,
  ty: t,
};

let add_source = (ids, tys) =>
  List.map2_exn(ids, tys, ~f=(id, ty) =>
    {
      id,
      ty,
    }
  );

/* Strip location information from a list of sources */
let of_source = List.map(~f=(source: source) => source.ty);

/* How type provenance information should be collated when
   meeting unknown types. This probably requires more thought,
   but right now TypeHole strictly predominates over Internal
   which strictly predominates over SynSwitch. */
let meet_type_provenance =
    (p1: TyBase.provenance, p2: TyBase.provenance): TyBase.provenance =>
  switch (p1, p2) {
  | (Hole(h1), Hole(h2)) when TyBase.equal_hole(h1, h2) => Hole(h1)
  | (Hole(EmptyHole), Hole(EmptyHole) | SynSwitch)
  | (SynSwitch, Hole(EmptyHole)) => Hole(EmptyHole)
  | (SynSwitch, Internal)
  | (Internal, SynSwitch) => SynSwitch
  | (Internal | Hole(_), _)
  | (_, Hole(_)) => Internal
  | (SynSwitch, SynSwitch) => SynSwitch
  };

let value: entry => t = TyBase.entry_value;
let label_name: entry => option(LabelName.t) = TyBase.entry_label;
let map_entry: (t => t, entry) => entry = TyBase.map_entry;

/* A product entry that is labeled or may be: its label if known, and its
   type. An unknown entry or one with an unknown label may be labeled. */
let match_tup_optional_label =
    (entry: entry): option((option(LabelName.t), t)) =>
  switch (entry) {
  | Labeled(_, l, t) => Some((l.term, t))
  | Unlabeled({term: Unknown(_), _} as t) => Some((None, t))
  | Unlabeled(_) => None
  };
/* A product entry's label and type, if it is labeled */
let match_tup_label = (entry: entry): option((LabelName.t, t)) =>
  switch (match_tup_optional_label(entry)) {
  | Some((Some(name), t')) => Some((name, t'))
  | _ => None
  };
/* match_tup_label in the shape LabeledTuple's helpers take */
let get_label = (entry: entry): option((LabelName.t, entry)) =>
  match_tup_label(entry) |> Option.map(~f=((name, _)) => (name, entry));

/* A product entry labeled by statics rather than written by the user */
let labeled_entry = (name: LabelName.t, ty: t): entry =>
  Labeled(
    IdTagged.IdTag.temp(),
    {
      term: Some(name),
      annotation: IdTagged.IdTag.temp(),
    },
    ty,
  );

let find_entry = (name: LabelName.t, entries: list(entry)): option(t) =>
  LabeledTuple.find_label(get_label, entries, name) |> Option.map(~f=value);

let rec is_arrow = (ty: t) =>
  switch (ty.term) {
  | Arrow(_) => true
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Label(_)
  | Prod(_)
  | Var(_)
  | Sum(_)
  | Poly(_)
  | ProofOf(_)
  | Rec(_) => false
  }
and has_fun = (ty: t) =>
  switch (ty.term) {
  | Arrow(_)
  | Poly(_)
  | ProofOf(_) => true
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Var(_) => false
  | List(t)
  | Rec(_, t) => has_fun(t)
  | Sum(sm) =>
    List.exists(
      ~f=
        fun
        | ConstructorMap.Variant(_, _, Some(t)) => has_fun(t)
        | _ => false,
      sm,
    )
  | Prod(tys) => List.exists(~f=entry => has_fun(value(entry)), tys)
  };

let is_void = (ty: t) =>
  switch (ty.term) {
  | Sum(ctrs)
  | Rec(_, {term: Sum(ctrs), _}) => ConstructorMap.is_empty(ctrs)
  | _ => false
  };

let rec free_vars = (~bound=[], ty: t): list(TypVar.t) =>
  switch (ty.term) {
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | ProofOf(_) => []
  | Var(v) => List.mem(bound, v, ~equal=TypVar.equal) ? [] : [v]
  | List(ty) => free_vars(~bound, ty)
  | Arrow(t1, t2) => free_vars(~bound, t1) @ free_vars(~bound, t2)
  | Sum(sm) => ConstructorMap.free_variables(free_vars(~bound), sm)
  | Prod(tys) =>
    List.concat_map(~f=entry => free_vars(~bound, value(entry)), tys)
  | Rec(x, ty)
  | Poly(x, ty) => free_vars(~bound=Option.to_list(x.term) @ bound, ty)
  };

let var_count = ref(0);
let fresh_var = (var_name: TypVar.t): TypVar.t => {
  let x = var_count^;
  var_count := x + 1;
  TypVar.numbered(var_name, x);
};

/* Number of Unknown constructors in type AST */
let rec count_unknowns = (ty: t): int =>
  switch (ty.term) {
  | Unknown(_) => 1
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | ProofOf(_)
  | Label(_) => 0
  | Arrow(t1, t2) => count_unknowns(t1) + count_unknowns(t2)
  | Prod(tys) =>
    List.fold(tys, ~init=0, ~f=(acc, entry) =>
      acc + count_unknowns(value(entry))
    )
  | Sum(sm) =>
    List.fold(sm, ~init=0, ~f=(acc, variant) =>
      switch (variant) {
      | ConstructorMap.BadEntry(_) => acc
      | Variant(_, _, ty) =>
        acc + Option.value_map(ty, ~default=0, ~f=count_unknowns)
      }
    )
  | Rec(_, ty)
  | List(ty)
  | Poly(_, ty) => count_unknowns(ty)
  };

let contains_unknown = (ty: t): bool => count_unknowns(ty) > 0;

/* Capture-avoiding substitution of `s` for `x` in `ty`.

   When recursing under a type binder `Poly(b, body)` or `Rec(b, body)`
   whose name occurs free in `s`, naive substitution would let occurrences of
   that name introduced by substituting `s` be captured by the binder. To
   avoid this, we alpha-rename the clashing binder to a fresh name (via
   `fresh_var`) before recursing. The inner subst used for renaming is itself
   capture-avoiding, so repeated collisions are handled naturally. */
let rec subst = (s: t, x: TypVar.t, ty: t): t => {
  let avoid_capture = (b: binder, body: t): (binder, t) =>
    switch (b.term) {
    | Some(name) when List.mem(free_vars(s), name, ~equal=TypVar.equal) =>
      let fresh = fresh_var(name);
      (binder(fresh), subst(var(fresh), name, body));
    | _ => (b, body)
    };
  let under = (b: binder, body: t, rebuild: (binder, t) => term): term =>
    switch (b.term) {
    | Some(y) when TypVar.equal(x, y) => rebuild(b, body)
    | _ =>
      let (b, body) = avoid_capture(b, body);
      rebuild(b, subst(s, x, body));
    };
  switch (ty.term) {
  | Atom(_)
  | Label(_)
  | Unknown(_)
  | ProofOf(_)
  | DrvQuoteTy(_) => ty
  | Var(y) => TypVar.equal(x, y) ? s : ty
  | Arrow(ty1, ty2) =>
    rewrap(ty, Arrow(subst(s, x, ty1), subst(s, x, ty2)))
  | Prod(tys) =>
    rewrap(ty, Prod(List.map(~f=map_entry(subst(s, x)), tys)))
  | Sum(sm) =>
    rewrap(
      ty,
      Sum(ConstructorMap.map_variant_args(Option.map(~f=subst(s, x)), sm)),
    )
  | List(t) => rewrap(ty, List(subst(s, x, t)))
  | Poly(b, body) => rewrap(ty, under(b, body, (b, t) => Poly(b, t)))
  | Rec(b, body) => rewrap(ty, under(b, body, (b, t) => Rec(b, t)))
  };
};

/* A recursive type whose body, under any binders, is one of its own bound
   variables: `rec x -> x`, `rec x -> rec y -> x`. It has no unrolling and
   stands for no type. Some(binder) when [ty] is one, with [binder] the
   binder its body refers to: the innermost of that name, so the inner one
   in `rec x -> rec x -> x`. */
let non_contractive = (ty: t): option(binder) => {
  let rec go = (bound: list((TypVar.t, binder)), ty: t): option(binder) =>
    switch (ty.term) {
    | Rec(b, body) =>
      let named = b.term |> Option.map(~f=x => (x, b)) |> Option.to_list;
      go(named @ bound, body);
    | Var(x) => List.Assoc.find(bound, x, ~equal=TypVar.equal)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_)
    | Label(_)
    | Poly(_)
    | ProofOf(_) => None
    };
  go([], ty);
};

/* Unroll a recursive type until its head is not a Rec; None when it is
   non-contractive. */
let rec unroll = (ty: t): option(t) =>
  switch (ty.term) {
  | Rec(_) when Option.is_some(non_contractive(ty)) => None
  | Rec(b, body) =>
    let* body = unroll(body);
    switch (b.term) {
    | None => Some(body)
    | Some(x) => Some(subst(rewrap(ty, Rec(b, body)), x, body))
    };
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | Label(_)
  | Poly(_)
  | ProofOf(_) => Some(ty)
  };

/* Type Equality: This coincides with alpha equivalence for normalized types.
   Other types may be equivalent but this will not detect so if they are not normalized. */
let fast_equal = Equality.semantic.ty;
let equal = Equality.syntactic.ty;

/**
 * Removes duplicate labels from a given list of types inside a tuple.
 *
 * For each label in the list of duplicate labels, keeps only the first occurrence,
 * replacing its type with Unknown(Internal), and removes all subsequent occurrences.
 */
let remove_duplicate_labels =
    (~duplicate_labels: list(LabelName.t), tys: list(entry)): list(entry) => {
  let (_, rev_deduplicated) =
    List.fold(
      tys,
      ~init=([], []),
      ~f=((seen_duplicates, rev_deduplicated_types), ty) => {
        let is_duplicate = l =>
          List.mem(duplicate_labels, l, ~equal=LabelName.equal);
        switch (match_tup_label(ty)) {
        | Some((l, _))
            when
              is_duplicate(l)
              && List.mem(seen_duplicates, l, ~equal=LabelName.equal) => (
            seen_duplicates,
            rev_deduplicated_types,
          )
        | Some((l, _)) when is_duplicate(l) => (
            [l, ...seen_duplicates],
            [
              labeled_entry(l, unknown(Internal)),
              ...rev_deduplicated_types,
            ],
          )
        | Some(_)
        | None => (seen_duplicates, [ty, ...rev_deduplicated_types])
        };
      },
    );
  List.rev(rev_deduplicated);
};

let dedup_labels = (tys: list(entry)): list(entry) => {
  let duplicate_labels = LabeledTuple.get_duplicate_labels(get_label, tys);
  List.is_empty(duplicate_labels)
    ? tys : remove_duplicate_labels(~duplicate_labels, tys);
};

/* The product of [tys1] extended by [tys2]. Entries without a well-formed
   label, such as a hole label, are kept whole and in place. */
let product_extension = (tys1: list(entry), tys2: list(entry)): term => {
  let keyed = (entry: entry) => (label_name(entry), entry);
  Prod(
    LabeledTuple.extension(
      List.map(~f=keyed, tys1),
      List.map(~f=keyed, tys2),
    )
    |> List.map(~f=snd),
  );
};

let rec weak_head_normalize = (~rec_counter=0, ctx: Ctx.t, ty: t): t => {
  if (rec_counter > 1000) {
    failwith("weak_head_normalize exceeded 1000 recursive calls");
  };
  switch (ty.term) {
  | Var(x) =>
    switch (Ctx.lookup_alias(ctx, x)) {
    | Some(ty) => weak_head_normalize(~rec_counter=rec_counter + 1, ctx, ty)
    | None => ty
    }
  | Prod(ts) =>
    let ts' = dedup_labels(ts);
    phys_equal(ts', ts) ? ty : rewrap(ty, Prod(ts'));
  | _ => ty
  };
};

/* Expands the aliases [expand] picks (all, by default) and drops repeated
   labels. */
let rec normalize = (~rec_counter=0, ~expand=_ => true, ctx: Ctx.t, ty: t): t => {
  if (rec_counter > 1000) {
    failwith("normalize exceeded 1000 recursive calls");
  };
  let normalize = normalize(~rec_counter=rec_counter + 1, ~expand);
  switch (ty.term) {
  | Var(x) when expand(x) =>
    switch (Ctx.lookup_alias(ctx, x)) {
    | Some(ty) => normalize(ctx, ty)
    | None => ty
    }
  | Var(_)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | ProofOf(_) => ty
  | List(t) => rewrap(ty, List(normalize(ctx, t)))
  | Arrow(t1, t2) =>
    rewrap(ty, Arrow(normalize(ctx, t1), normalize(ctx, t2)))
  | Prod(ts) =>
    rewrap(
      ty,
      Prod(dedup_labels(List.map(~f=map_entry(normalize(ctx)), ts))),
    )
  | Sum(ts) =>
    rewrap(
      ty,
      Sum(
        ConstructorMap.map_variant_args(Option.map(~f=normalize(ctx)), ts),
      ),
    )
  | Rec(b, body) =>
    rewrap(ty, Rec(b, normalize(Ctx.extend_dummy_tvar(ctx, b.term), body)))
  | Poly(b, body) =>
    rewrap(
      ty,
      Poly(b, normalize(Ctx.extend_dummy_tvar(ctx, b.term), body)),
    )
  };
};

/* [has_fun] with lazy alias resolution: resolves Var heads on demand
   instead of pre-normalizing the whole type. Rec binders shadow their
   name, so bound occurrences don't re-expand through the outer context. */
let has_fun_up_to_aliases = (ctx: Ctx.t, ty: t): bool => {
  let rec go = (~depth, ctx: Ctx.t, ty: t): bool =>
    depth > 256
      ? false
      : (
        switch (ty.term) {
        | Arrow(_)
        | Poly(_)
        | ProofOf(_) => true
        | Var(x) =>
          switch (Ctx.lookup_alias(ctx, x)) {
          | Some(t) => go(~depth=depth + 1, ctx, t)
          | None => false
          }
        | Unknown(_)
        | Atom(_)
        | DrvQuoteTy(_)
        | Label(_) => false
        | List(t) => go(~depth=depth + 1, ctx, t)
        | Rec(b, t) =>
          go(~depth=depth + 1, Ctx.extend_dummy_tvar(ctx, b.term), t)
        | Sum(sm) =>
          List.exists(
            ~f=
              fun
              | ConstructorMap.Variant(_, _, Some(t)) =>
                go(~depth=depth + 1, ctx, t)
              | _ => false,
            sm,
          )
        | Prod(tys) =>
          List.exists(
            ~f=entry => go(~depth=depth + 1, ctx, value(entry)),
            tys,
          )
        }
      );
  go(~depth=0, ctx, ty);
};

/* Equality up to alias expansion, WITHOUT deep normalization: the decision
   procedure for `fast_equal(normalize(ctx, a), normalize(ctx, b))` that
   expands alias heads lazily, only where the comparison actually reaches
   them (peel one layer on demand; a compact alias meeting itself or its own
   expansion never unrolls the body). Rec/Poly binders shadow their name via
   a dummy tvar exactly as normalize does.
   Two conservative divergences from the normalize-then-compare original,
   both returning false where it might have said true (callers use the
   result to decide ascription-wrapping/marks, where a false negative is
   safe): alpha-differing binders are not renamed, and comparisons deeper
   than the recursion cap report unequal rather than failing. */
let equal_up_to_aliases = (ctx: Ctx.t, a: t, b: t): bool => {
  let rec go = (~depth, ctx: Ctx.t, a: t, b: t): bool =>
    if (depth > 256) {
      false;
    } else if (phys_equal(a, b) || fast_equal(a, b)) {
      true;
    } else {
      let go = go(~depth=depth + 1);
      let a = weak_head_normalize(ctx, a);
      let b = weak_head_normalize(ctx, b);
      switch (a.term, b.term) {
      | (Var(n1), Var(n2)) => TypVar.equal(n1, n2) /* both unresolvable in ctx */
      | (List(x), List(y)) => go(ctx, x, y)
      | (Arrow(x1, y1), Arrow(x2, y2)) =>
        go(ctx, x1, x2) && go(ctx, y1, y2)
      | (Prod(xs), Prod(ys)) =>
        List.length(xs) == List.length(ys)
        && List.for_all2_exn(xs, ys, ~f=(x, y) =>
             Option.equal(LabelName.equal, label_name(x), label_name(y))
             && go(ctx, value(x), value(y))
           )
      | (Sum(xs), Sum(ys)) => ConstructorMap.equal(go(ctx), xs, ys)
      | (Rec(b1, x), Rec(b2, y))
      | (Poly(b1, x), Poly(b2, y)) =>
        switch (b1.term, b2.term) {
        | (Some(n1), Some(n2)) when TypVar.equal(n1, n2) =>
          go(Ctx.extend_dummy_tvar(ctx, b1.term), x, y)
        | _ => fast_equal(a, b)
        }
      /* Atoms, Unknowns, Labels, and anything alias-free: fast_equal
         already said false above, and heads are now alias-resolved, so
         differing constructors are genuinely unequal. */
      | _ => false
      };
    };
  go(~depth=0, ctx, a, b);
};

/* A type alias's definition: Recursive(`rec name -> def`) when it mentions
   its own name, and Plain otherwise (Typ.recursive_def) */
[@deriving show({with_path: false})]
type alias_def =
  | Plain
  | Recursive(t);

/* One binder to compare the bodies of two binding forms under, [body1]
   bound by [b1] and [body2] by [b2], with each body renamed to it. Its
   name must not be free in either form, or renaming would capture that
   free variable: the second binder, else the first, else a fresh name. */
let shared_binder =
    (b1: binder, body1: t, b2: binder, body2: t): (binder, t, t) => {
  let free = (b: binder, body) =>
    lazy(free_vars(~bound=Option.to_list(b.term), body));
  let (free1, free2) = (free(b1, body1), free(b2, body2));
  let free_in = (x, free) =>
    List.mem(Lazy.force(free), x, ~equal=TypVar.equal);
  let rename = (x, b: binder, body) =>
    switch (b.term) {
    | Some(y) => subst(var(x), y, body)
    | None => body
    };
  switch (b1.term, b2.term) {
  | (Some(x1), Some(x2)) when TypVar.equal(x1, x2) => (b1, body1, body2) /* no renaming needed */
  | (_, Some(x2)) when !free_in(x2, free1) => (
      b2,
      rename(x2, b1, body1),
      body2,
    )
  | (Some(x1), _) when !free_in(x1, free2) => (
      b1,
      body1,
      rename(x1, b2, body2),
    )
  | (Some(x), _)
  | (None, Some(x)) =>
    /* Source names may contain `_α`, so a generated name is checked. */
    let rec fresh = () => {
      let x' = fresh_var(x);
      free_in(x', free1) || free_in(x', free2) ? fresh() : x';
    };
    let fresh_name = fresh();
    (
      binder(fresh_name),
      rename(fresh_name, b1, body1),
      rename(fresh_name, b2, body2),
    );
  | (None, None) => (b2, body1, body2)
  };
};

/* The meet of two product labels; an unknown label meets any label */
let meet_label = (l1: TyBase.label(_), l2: TyBase.label(_)) =>
  switch (l1.term, l2.term) {
  | (Some(n1), Some(_)) when String.is_empty(LabelName.to_string(n1)) =>
    Some(l2)
  | (Some(n1), Some(n2)) =>
    LabeledTuple.match_labels(n1, n2) ? Some(l1) : None
  | (None, _) => Some(l2)
  | (_, None) => Some(l1)
  };

/* Lattice meet on types. This was called 'join' in the 2019 Hazelnut live paper,
   but we're now calling it 'meet' to clarify that Unknown represents the top
   (least precise) element in the precision ordering: specific types dominate Unknown.

   [seen] holds the (recursive type, other type) pairs being met through an
   unrolling on the way here. */
let rec meet =
        (~seen: list((t, t))=[], ctx: Ctx.t, ty1: t, ty2: t): option(t) => {
  let meet' = meet(~seen, ctx);
  /* [ty_rec] against [ty] through [ty_rec]'s unrolling, which [meet_unrolled]
     meets in [ty_rec]'s position. A pair already in [seen] is consistent: the
     only way back to it is through heads that matched (Amadio and Cardelli),
     and the recursive type is its meet. The result is [ty_rec] itself when
     the meet is exactly its unrolling. */
  let through_unrolling =
      (
        ty_rec: t,
        ty: t,
        meet_unrolled: (~seen: list((t, t)), t) => option(t),
      )
      : option(t) =>
    if (List.exists(seen, ~f=((r, o)) => equal(r, ty_rec) && equal(o, ty))) {
      Some(ty_rec);
    } else {
      let* ty_rec' = unroll(ty_rec);
      let+ ty_meet = meet_unrolled(~seen=[(ty_rec, ty), ...seen], ty_rec');
      equal(ty_rec', ty_meet) ? ty_rec : ty_meet;
    };
  /* entries meet in place: products are not reordered by label here */
  let meet_entry = (e1: entry, e2: entry): option(entry) =>
    switch (e1, e2) {
    | (Labeled(eq, l1, t1), Labeled(_, l2, t2)) =>
      let* l = meet_label(l1, l2);
      let+ t = meet'(t1, t2);
      TyBase.Labeled(eq, l, t);
    | (Unlabeled(t1), Unlabeled(t2)) =>
      let+ t = meet'(t1, t2);
      TyBase.Unlabeled(t);
    | (Unlabeled({term: Unknown(_), _}), Labeled(_) as e)
    | (Labeled(_) as e, Unlabeled({term: Unknown(_), _})) => Some(e)
    | (Labeled(_), Unlabeled(_))
    | (Unlabeled(_), Labeled(_)) => None
    };
  switch (ty1.term, ty2.term) {
  | (Unknown(p1), Unknown(p2)) =>
    Some(unknown(meet_type_provenance(p1, p2)))
  | (Unknown(_), _) => Some(ty2)
  | (_, Unknown(_)) => Some(ty1)
  | (Var(n1), Var(n2)) =>
    if (TypVar.equal(n1, n2)) {
      Some(ty1);
    } else {
      let ty1' = Ctx.lookup_alias(ctx, n1);
      let ty2' = Ctx.lookup_alias(ctx, n2);
      switch (ty1', ty2') {
      | (Some(ty1), Some(ty2)) => meet'(ty1, ty2)
      | (Some(ty1), None) => meet'(ty1, ty2)
      | (None, Some(ty2)) => meet'(ty1, ty2)
      | (None, None) => None
      };
    }
  | (Var(name), _) =>
    let* ty_name = Ctx.lookup_alias(ctx, name);
    let+ ty_meet = meet'(ty_name, ty2);
    equal(ty_name, ty_meet) ? ty1 : ty_meet;
  | (_, Var(name)) =>
    let* ty_name = Ctx.lookup_alias(ctx, name);
    let+ ty_meet = meet'(ty_name, ty1);
    equal(ty_name, ty_meet) ? ty2 : ty_meet;
  /* Note: Ordering of Unknown, Var, and Rec above is load-bearing! */
  | (Rec(b1, body1), Rec(b2, body2)) =>
    let (b, body1, body2) = shared_binder(b1, body1, b2, body2);
    let+ ty_body =
      meet(~seen, Ctx.extend_dummy_tvar(ctx, b.term), body1, body2);
    temp(Rec(b, ty_body));
  /* A recursive type meets a structural one through its unrolling; a
     non-contractive type has no unrolling and meets nothing. */
  | (Rec(_), _) =>
    through_unrolling(ty1, ty2, (~seen, ty1') => meet(~seen, ctx, ty1', ty2))
  | (_, Rec(_)) =>
    through_unrolling(ty2, ty1, (~seen, ty2') => meet(~seen, ctx, ty1, ty2'))
  | (Poly(b1, body1), Poly(b2, body2)) =>
    let (b, body1, body2) = shared_binder(b1, body1, b2, body2);
    let+ ty_body =
      meet(~seen, Ctx.extend_dummy_tvar(ctx, b.term), body1, body2);
    temp(Poly(b, ty_body));
  | (Poly(_), _) => None
  | (Atom(c1), Atom(c2)) when Atom.equal_cls(c1, c2) => Some(ty1)
  | (Atom(_), _) => None
  | (DrvQuoteTy(d1), DrvQuoteTy(d2)) when DrvSort.equal(d1, d2) => Some(ty1)
  | (DrvQuoteTy(_), _) => None
  | (Label(_), Label(l2)) when String.is_empty(LabelName.to_string(l2)) =>
    Some(ty1)
  | (Label(l1), Label(_)) when String.is_empty(LabelName.to_string(l1)) =>
    Some(ty2)
  | (Label(name1), Label(name2))
      when LabeledTuple.match_labels(name1, name2) =>
    Some(ty1)
  | (Label(_), _) => None
  | (Arrow(ty1, ty2), Arrow(ty1', ty2')) =>
    let* ty1 = meet'(ty1, ty1');
    let+ ty2 = meet'(ty2, ty2');
    arrow(ty1, ty2);
  | (Arrow(_), _) => None
  | (Prod(tys1), Prod(tys2)) =>
    let (tys1, tys2) = (dedup_labels(tys1), dedup_labels(tys2));
    if (List.length(tys1) != List.length(tys2)) {
      None;
    } else {
      let* tys = ListUtil.map2_opt(meet_entry, tys1, tys2);
      let+ tys = OptUtil.sequence(tys);
      temp(Prod(tys));
    };
  | (Prod(_), _) => None
  | (Sum(sm1), Sum(sm2)) =>
    let+ sm' = ConstructorMap.meet(equal, meet(~seen, ctx), sm1, sm2);
    temp(Sum(sm'));
  | (Sum(_), _) => None
  | (List(ty1), List(ty2)) =>
    let+ ty = meet'(ty1, ty2);
    list(ty);
  | (List(_), _) => None
  | (ProofOf(e1), ProofOf(e2)) =>
    Equality.semantic.exp(e1, e2) ? Some(ty1) : None
  | (ProofOf(_), _) => None
  };
};

/* REQUIRES NORMALIZED TYPES
   Remove synswitches from t1 by matching against t2 */
let rec match_synswitch = (t1: t, t2: t) =>
  switch (t1.term, t2.term) {
  | (Unknown(SynSwitch), _) => t2
  // These cases can't have a synswitch inside
  | (Unknown(_), _)
  | (Atom(_), _)
  | (DrvQuoteTy(_), _)
  | (Label(_), _)
  | (Var(_), _)
  | (Rec(_), _)
  | (ProofOf(_), _) => t1
  // These might
  | (List(ty1), List(ty2)) => rewrap(t1, List(match_synswitch(ty1, ty2)))
  | (List(_), _) => t1
  | (Arrow(ty1, ty2), Arrow(ty1', ty2')) =>
    rewrap(
      t1,
      Arrow(match_synswitch(ty1, ty1'), match_synswitch(ty2, ty2')),
    )
  | (Arrow(_), _) => t1
  | (Prod(tys1), Prod(tys2)) when List.length(tys1) == List.length(tys2) =>
    /* an unknown label takes t2's */
    let match_entry = (e1: entry, e2: entry): entry =>
      switch (e1, e2) {
      | (Labeled(eq, {term: None, _}, ty1), Labeled(_, l2, ty2)) =>
        Labeled(eq, l2, match_synswitch(ty1, ty2))
      | (Labeled(eq, l1, ty1), Labeled(_, _, ty2)) =>
        Labeled(eq, l1, match_synswitch(ty1, ty2))
      | (Unlabeled(ty1), Unlabeled(ty2)) =>
        Unlabeled(match_synswitch(ty1, ty2))
      | (Unlabeled({term: Unknown(SynSwitch), _}), Labeled(_)) => e2
      | (Unlabeled(_), Labeled(_))
      | (Labeled(_), Unlabeled(_)) => e1
      };
    rewrap(t1, Prod(List.map2_exn(tys1, tys2, ~f=match_entry)));
  | (Prod(_), _) => t1
  | (Sum(sm1), Sum(sm2)) =>
    rewrap(
      t1,
      Sum(ConstructorMap.match_synswitch(match_synswitch, equal, sm1, sm2)),
    )
  | (Sum(_), _) => t1
  // HACK[Matt]: The only possible poly is `Poly Syn -> Syn`
  | (Poly(_), Poly(_)) => t2
  | (Poly(_), _) => t1
  };

let meet_all = (~empty: t, ctx: Ctx.t, ts: list(t)): option(t) =>
  List.fold_left(
    ~f=(acc, ty) => OptUtil.and_then(meet(ctx, ty), acc),
    ~init=Some(empty),
    ts,
  );

let is_consistent = (ctx: Ctx.t, ty1: t, ty2: t): bool =>
  Option.is_some(meet(ctx, ty1, ty2));

/* Whether [ty1] is at least as precise as [ty2] */
let is_more_precise = (ctx: Ctx.t, ty1: t, ty2: t): bool =>
  switch (meet(ctx, ty1, ty2)) {
  | None => false
  | Some(met) => fast_equal(met, ty1)
  };

let get_sum_constructors = (ctx: Ctx.t, ty: t): option(sum_map) => {
  let ty = weak_head_normalize(ctx, ty);
  switch (ty.term) {
  | Sum(sm) => Some(sm)
  | Rec(_) =>
    /* Unrolled so that the constructor types do not mention the rec
       parameter. */
    switch (unroll(ty)) {
    | Some({term: Sum(sm), _}) => Some(sm)
    | Some(_)
    | None => None
    }
  | _ => None
  };
};

let is_syn = (ty: t): bool =>
  switch (ty.term) {
  | Unknown(SynSwitch) => true
  | _ => false
  };

let is_ana_atom = (ty: t): option(Atom.cls) =>
  switch (ty.term) {
  | Atom(a) => Some(a)
  | _ => None
  };

let rec is_syn_plus = (ty: t): bool =>
  switch (ty.term) {
  | Unknown(SynSwitch) => true
  | Arrow(t1, t2) => is_syn(t1) && is_syn_plus(t2)
  | Poly(_, t) => is_syn(t)
  | _ => false
  };

let rec is_arrow_like = (ty: t): bool =>
  switch (ty.term) {
  | Unknown(_)
  | Arrow(_, _) => true
  | Poly(_, t) => is_arrow_like(t)
  | _ => false
  };

/* Does the type require parentheses when on the left of an arrow for printing? */
let needs_parens = (ty: t): bool =>
  switch (ty.term) {
  | Unknown(_)
  | Atom(_)
  | Label(_)
  | DrvQuoteTy(_)
  | List(_) /* is already wrapped in [] */
  | ProofOf(_)
  | Var(_) => false
  | Rec(_, _)
  | Poly(_, _)
  | Arrow(_, _)
  | Prod(_)
  | Sum(_) => true /* disambiguate between (A + B) -> C and A + (B -> C) */
  };

let pretty_print_binder = (b: binder): string =>
  switch (b.term) {
  | Some(x) => TypVar.to_string(x)
  | None => "?"
  };

/* Essentially recreates web/view/Type.re's view_ty but with string output */
let rec pretty_print = (ty: t): string =>
  switch (ty.term) {
  | Unknown(_) => "?"
  | Atom(Int) => "Int"
  | Atom(Float) => "Float"
  | Atom(Bool) => "Bool"
  | Atom(String) => "String"
  | Atom(Nat) => "Nat"
  | Atom(SInt) => "SInt"
  | DrvQuoteTy(d) => DrvSort.to_string(d)
  | Var(tvar) => TypVar.to_string(tvar)
  | List(t) => "[" ++ pretty_print(t) ++ "]"
  | Arrow(t1, t2) => paren_pretty_print(t1) ++ " -> " ++ pretty_print(t2)
  | Sum([]) => "+?"
  | Sum([t0]) => "+" ++ ctr_pretty_print(t0)
  | Sum([t0, ...ts]) =>
    List.fold(ts, ~init=ctr_pretty_print(t0), ~f=(acc, t) =>
      acc ++ " + " ++ ctr_pretty_print(t)
    )
  | Prod([]) => "()"
  | Prod([t0, ...ts]) =>
    "("
    ++ List.fold(ts, ~init=pretty_print_entry(t0), ~f=(acc, t) =>
         acc ++ ", " ++ pretty_print_entry(t)
       )
    ++ ")"
  | Label(name) => LabelName.to_string(name)
  | Rec(b, t) =>
    "rec " ++ pretty_print_binder(b) ++ " -> " ++ pretty_print(t)
  | Poly(b, t) =>
    "poly " ++ pretty_print_binder(b) ++ " -> " ++ pretty_print(t)
  | ProofOf(_e) => "yes <e> indeed"
  }
and ctr_pretty_print =
  fun
  | ConstructorMap.Variant(ctr, _, None) => Constructor.to_string(ctr)
  | ConstructorMap.Variant(ctr, _, Some(t)) =>
    Constructor.to_string(ctr) ++ "(" ++ pretty_print(t) ++ ")"
  | ConstructorMap.BadEntry(_) => "?"
and paren_pretty_print = ty =>
  needs_parens(ty) ? "(" ++ pretty_print(ty) ++ ")" : pretty_print(ty)
and pretty_print_entry = (entry: entry): string =>
  switch (entry) {
  | Labeled(_, {term: Some(name), _}, t) =>
    LabelName.to_string(name) ++ "=" ++ pretty_print(t)
  | Labeled(_, {term: None, _}, t) => "?=" ++ pretty_print(t)
  | Unlabeled(t) => pretty_print(t)
  };

/* [ty] with every id replaced by a temporary one */
let all_ids_temp = (ty: t): t =>
  TyBase.map_ann(_ => IdTagged.IdTag.temp(), ty);

/* [ty] with each temporary id replaced by a fresh one */
let replace_temp = (ty: t): t =>
  TyBase.map_ann(
    (ann: IdTagged.IdTag.t) =>
      List.equal(Id.equal, ann.ids, [Id.invalid])
        ? {
          ...ann,
          ids: [Id.mk()],
        }
        : ann,
    ty,
  );
