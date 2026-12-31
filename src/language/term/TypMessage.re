open Util;
open OptUtil.Syntax;
open TypSyntax;
open TypSubstitution;
open TypBinding;
open TypDisplay;
open TypHead;
open TypNormal;
open TypMeet;

/* Does the type require parentheses when on the left of an arrow for printing? */
let rec needs_parens = (ty: t): bool =>
  switch (written_term(ty)) {
  | Parens(ty)
  | Projector(_, ty) => needs_parens(ty)
  | Unknown(_)
  | Atom(_)
  | Deferral
  | Label(_)
  | DrvQuoteTy(_)
  | List(_) /* is already wrapped in [] */
  | Var(_)
  | TypeMember(_) => false
  | Path(_)
  | ProdProjection(_, _)
  | ProdExtension(_, _)
  | Rec(_, _)
  | Poly(_, _)
  | TypAbs(_, _)
  | TypParamAp(_, _)
  | TypTuple(_) /* TypTuple is the bare argument bundle in `T(a, b)`; if
                   it ever appears outside a TypParamAp position we wrap so
                   downstream readers don't conflate it with a tuple. */
  | Arrow(_, _)
  | Prod(_)
  | Sum(_) => true /* disambiguate between (A + B) -> C and A + (B -> C) */
  | Sig(_) => false /* already wrapped in {} */
  };

let rec pretty_print_tvar = (tv: TPat.t): string =>
  switch (IdTagged.term_of(tv)) {
  | Var(x) => TyVar.written(x)
  | Nonrec(inner) => "nonrec " ++ pretty_print_tvar(inner)
  | Param(head, params) =>
    pretty_print_tvar(head)
    ++ "("
    ++ String.concat(~sep=", ", List.map(~f=pretty_print_tvar, params))
    ++ ")"
  | Tuple(tps) =>
    String.concat(~sep=", ", List.map(~f=pretty_print_tvar, tps))
  | Parens(inner) => "(" ++ pretty_print_tvar(inner) ++ ")"
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => "?"
  };

/* [ty] printed with each type variable as written. */
let rec print_written = (ty: t): string =>
  switch (written_term(ty)) {
  | Parens(ty)
  | Projector(_, ty) => print_written(ty)
  | Unknown(Dynamic) => BaseAtom.dynamic_token
  | Unknown(_) => "?"
  | Atom(Int) => "Int"
  | Atom(Float) => "Float"
  | Atom(Bool) => "Bool"
  | Atom(String) => "String"
  | DrvQuoteTy(d) => DrvSort.to_string(d)
  | Atom(Nat) => "Nat"
  | Atom(SInt) => "SInt"
  | Deferral => "_"
  | Var(tvar) => TyVar.written(tvar)
  | TypAbs(tv, t) =>
    "abs " ++ pretty_print_tvar(tv) ++ " -> " ++ print_written(t)
  | Path(Call(t1, t2))
  | TypParamAp(t1, t2) =>
    /* A single tuple argument has its own parentheses, `T((a, b))`, and several
       arguments have none, `T(a, b)`. */
    print_head(t1) ++ "(" ++ print_written(t2) ++ ")"
  | TypTuple(ts) => String.concat(~sep=", ", List.map(~f=print_written, ts))
  | TypeMember(member) => print_written(member_as_written(member))
  | List(t) => "[" ++ print_written(t) ++ "]"
  | Arrow(t1, t2) => paren_pretty_print(t1) ++ " -> " ++ print_written(t2)
  | Sum(sm) =>
    switch (sm) {
    | [] => "+?"
    | [t0] => "+" ++ ctr_pretty_print(t0)
    | [t0, ...ts] =>
      List.fold_left(
        ~f=(acc, t) => acc ++ " + " ++ ctr_pretty_print(t),
        ~init=ctr_pretty_print(t0),
        ts,
      )
    }
  | Prod([]) => "()"
  | Prod([t0, ...ts]) =>
    "("
    ++ List.fold(ts, ~init=print_written_entry(t0), ~f=(acc, t) =>
         acc ++ ", " ++ print_written_entry(t)
       )
    ++ ")"
  | Path(Literal(a)) => Atom.to_literal(a)
  | Path(Hidden({ name, _ })) => TyVar.written(name)
  | Path(This) => "this"
  | Path(Instantiate(p, t)) =>
    print_head(p) ++ "@<" ++ print_written(t) ++ ">"
  | Path(Narrow(p, t)) =>
    "(" ++ print_written(p) ++ " : " ++ print_written(t) ++ ")"
  | Path(Select(t, _, label)) =>
    print_head(t) ++ "." ++ print_written_label(label)
  | ProdProjection(t, label) =>
    print_head(t) ++ ".." ++ print_written_label(label)
  | ProdExtension(t, label) =>
    print_written(t) ++ " + " ++ print_written(label)
  | Label(name) => name
  | Rec(tv, t) =>
    "rec " ++ pretty_print_tvar(tv) ++ " -> " ++ print_written(t)
  | Poly(tv, t) =>
    "poly " ++ pretty_print_tvar(tv) ++ " -> " ++ print_written(t)
  | Sig(s) =>
    let sig_item_str = (item: Sig.t) =>
      switch (item.term) {
      | SigHole(_) => "?"
      | SigLet(p) => "let " ++ signature_pattern(p)
      | SigType(tp, t) =>
        "type "
        ++ pretty_print_tvar(tp)
        ++ Option.value_map(t, ~default="", ~f=t => " = " ++ print_written(t))
      | SigModule(mp) => "module " ++ signature_pattern(MPat.to_pat(mp))
      | EmptyHole => "?"
      | Invalid(s) => s
      | MultiHole(_) => "?"
      };
    "{ "
    ++ String.concat(~sep="; ", List.map(~f=sig_item_str, Sig.items(s)))
    ++ " }";
  }
/* In a let or module declaration with two annotations, the inner type
   is the head of a postfix form and may need parentheses. */
and signature_pattern = (~print_type=print_written, pat: Pat.t) =>
  switch (Pat.strip_wrappers(pat).term) {
  | Var(x) => x
  | Asc(inner, t) =>
    signature_pattern(~print_type=print_head, inner)
    ++ " : "
    ++ print_type(t)
  /* Only a variable declares a field. */
  | _ => "?"
  }
and ctr_pretty_print =
  fun
  | ConstructorMap.Variant(ctr, _, None) => ctr
  | ConstructorMap.Variant(ctr, _, Some(t)) =>
    ctr ++ "(" ++ print_written(t) ++ ")"
  | ConstructorMap.BadEntry(_) => "?"
and paren_pretty_print = typ =>
  if (needs_parens(typ)) {
    "(" ++ print_written(typ) ++ ")";
  } else {
    print_written(typ);
  }
/* The head [ty] of a postfix form, `T(a)` or `T.l`: another postfix form or
   a type in its own brackets as is, any other compound type in parentheses,
   as `(abs a -> a)(Int)` is not `abs a -> a(Int)`. */
and print_head = (ty: t): string =>
  switch (written_term(ty)) {
  | Parens(ty)
  | Projector(_, ty) => print_head(ty)
  | TypParamAp(_)
  | Path(_)
  | ProdProjection(_)
  | Prod(_) => print_written(ty)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Deferral
  | Label(_)
  | Rec(_)
  | Poly(_)
  | ProdExtension(_)
  | TypAbs(_)
  | TypTuple(_)
  | Sig(_)
  | TypeMember(_) => paren_pretty_print(ty)
  }
and print_written_label = (l: Label.t): string =>
  switch (l.term) {
  | Label(name) => name
  | ExplicitNonlabel => "_"
  | Invalid(s) => s
  | EmptyHole
  | MultiHole(_) => "?"
  }
and print_written_entry = (entry: TupleEntry.t(t)): string =>
  switch (entry) {
  | Labeled(_, l, t) => print_written_label(l) ++ "=" ++ print_written(t)
  /* `(?)` takes no label, and `?` may. */
  | Unlabeled(t)
      when
        written_unknown(strip_wrappers(t))
        && TupleEntry.type_is_closed(entry) => "(?)"
  | Unlabeled(t) => print_written(t)
  };

let pretty_print = (ty: t): string =>
  print_written(written_apart(cut_to_show(ty)));

let pretty_print_short = (ty: t): string =>
  is_written_within(max_shown, ty) ? pretty_print(ty) : "…";

/* How many parts [ty] is written with, one in two places counted twice, which a
   float has room for. */
let written_size: t => float = {
  /* VALID for good: it depends on the type alone. */
  let table = ObjectTable.create();
  let rec go = ty =>
    ObjectTable.find_or_add(table, ty, () =>
      List.sum((module Float), parts(ty), ~f=go) +. 1.
    );
  go;
};
let written_binders = (tp: TPat.t): list(string) =>
  List.map(TPat.tyvars_of(tp), ~f=TyVar.written);

/* There is no first branch in a common type or in a comparison.
   Show the declarations other items use first, and peers by name.
   A sibling can occur under another signature or in a call. Only
   references bound by this signature constrain its order. */
let item_root = item => Option.map(Sig.member_of_item(item), ~f=Sig.key);
let ordered_signature = s => {
  module Table = Stdlib.Hashtbl;
  let uses = Table.create(8);
  let items = ClosedSig.items(s);
  List.iter(items, ~f=item =>
    Option.iter(Sig.typ_of_item(item), ~f=ty =>
      if (needs_owner(ty)) {
        ignore(
          map_member_refs(
            ty,
            ~f=(r, t) => {
              Table.add(uses, r.root, item_root(item));
              t;
            },
          ),
        );
      }
    )
  );
  /* The length of the longest chain using a member. Count each
     once, stopping also on a cycle in a malformed signature. */
  let ranks = Table.create(8);
  let rec rank = key =>
    switch (Table.find_opt(ranks, key)) {
    | Some(n) => n
    | None =>
      Table.add(ranks, key, 0);
      let n =
        List.fold(Table.find_all(uses, key), ~init=0, ~f=(n, user) =>
          Option.value_map(user, ~default=n, ~f=x => max(n, 1 + rank(x)))
        );
      Table.replace(ranks, key, n);
      n;
    };
  let key = item =>
    switch (item_root(item)) {
    /* Names are the visible key. Resolve a tie in keyword order
       (let or module before type). Leave incomplete items last. */
    | Some(ValueRoot(x) as root) => (- rank(root), x, 0)
    | Some(TypeRoot(x) as root) => (- rank(root), x, 1)
    | None => (1, "", 0)
    };
  ClosedSig.stable_sort(s, ~compare=(a, b) =>
    Poly.compare(key(a), key(b))
  );
};

/* Also for a comparison that failed before the two types could
   meet. Written (open) signatures still use their source order. */
let contains_signature = somewhere(written_sig);
let in_message_order = ty =>
  !contains_signature(ty)
    ? ty
    : map_term(
        ~f_typ=
          TypWalk.once((go, t) => {
            let t: t = go(t);
            switch (written_term(t)) {
            | Sig(Closed(s)) =>
              with_term(t, Sig(Closed(ordered_signature(s))))
            | _ => t
            };
          }),
        ty,
      );

/* [met], the meet of [a] and [b], by the names that both were written by. [args]:
   what the arguments of names have been found to share. As in
   normal_forms.in_names, names inside those arguments keep their own
   arguments as written. An unused argument can name the type itself. */
let rec shared_names_with = (~args, ctx: Ctx.t, ~met: t, a: t, b: t): t => {
  /* Without how a token was spelled, which `::` does not keep. */
  let written = ty => all_ids_temp(strip_wrappers(ty));
  if (written_unknown(a)
      || written_unknown(b)
      || equal_with_annotations(written(a), written(b))) {
    met;
  } else {
    /* A normal form has the names of all its parts. */
    let (a, b) = (normalize(ctx, a), normalize(ctx, b));
    let ty = together(~visits=TypWalk.visits(), ~args, ctx, a, b);
    /* The first is quicker, and does not see one type unfolded differently. */
    let is_met = ty =>
      equal_up_to_aliases(ctx, ty, met)
      || is_more_precise(ctx, ty, met)
      && is_more_precise(ctx, met, ty);
    is_met(ty)
      ? ty
      : with_shared(
          ~args,
          ctx,
          a,
          b,
          written_shorter(ctx, a, b)
          |> Option.filter(~f=is_met)
          |> Option.value_or_thunk(~default=() => normalize(ctx, met)),
        );
  };
}
/* Of two normal forms, the one that says all that both say; if both do, the one
   written shorter, then the first by its text, whichever came first. */
and written_shorter = (ctx: Ctx.t, a: t, b: t): option(t) => {
  let key = x => (written_size(x), pretty_print(x));
  let says_all = (x, y) => is_more_precise(ctx, x, y);
  switch (says_all(a, b), says_all(b, a)) {
  | (true, true) => Some(Poly.compare(key(b), key(a)) < 0 ? b : a)
  | (true, false) => Some(a)
  | (false, true) => Some(b)
  | (false, false) => None
  };
}
/* Two normal forms, part by part. */
and together = (~visits, ~args, ctx: Ctx.t, a: t, b: t): t => {
  let (a, b) = (strip_wrappers(a), strip_wrappers(b));
  let shorter = lazy(fast_equal(a, b) ? None : written_shorter(ctx, a, b));
  let find = () =>
    switch (written_term(a), written_term(b)) {
    | (Unknown(Dynamic), Unknown(_)) => a
    | (Unknown(_), _) => b
    | (_, Unknown(_)) => a
    /* One can be unfolded further, its parts elsewhere than in the other. */
    | (Rec(_), _)
    | (_, Rec(_)) when Option.is_some(Lazy.force(shorter)) =>
      Option.value(Lazy.force(shorter), ~default=a)
    | (Rec(tp, _) | Poly(tp, _), Rec(tp', _) | Poly(tp', _))
        when Poly.compare(written_binders(tp'), written_binders(tp)) < 0 =>
      together(~visits, ~args, ctx, b, a)
    | (Rec(tp, x) | Poly(tp, x), Rec(tp', y) | Poly(tp', y)) =>
      /* The binder of [a], whatever is called like it around it. */
      let (_, tp, x) = under_binder(ctx, tp, x);
      switch (shared_binders(ctx, tp', y, tp, x)) {
      | Some((shared, y, x)) =>
        let xs = TPat.tyvars_of(shared);
        let visits = TypWalk.under(xs, visits);
        let args = Option.map(args, ~f=TypWalk.under(xs));
        let body = together(~visits, ~args, bind_apart(ctx, shared), x, y);
        let (term, rewrap) = unwrap_written(a);
        switch (term) {
        | Rec(_) => rewrap(Rec(shared, body))
        /* The only other form with a binder here. */
        | _ => rewrap(Poly(shared, body))
        };
      | None => a
      };
    | (Sig(Closed(xs)), Sig(Closed(ys))) =>
      let others = Sig.members(ClosedSig.items(ys));
      let join = item =>
        switch (corresponding(others, item)) {
        | Some((x, Some(y))) =>
          let ty = together(~visits, ~args, ctx, x, y);
          Sig.map_typ(_ => ty, item);
        | Some((_, None))
        | None => item
        };
      let common = ClosedSig.map(join, xs);
      let agree =
        List.equal(
          (x, y) =>
            Option.equal(
              Grammar.equal_member_root,
              item_root(x),
              item_root(y),
            ),
          ClosedSig.items(xs),
          ClosedSig.items(ys),
        );
      with_term(
        a,
        Sig(Closed(agree ? common : ordered_signature(common))),
      );
    /* In any other form by order; shared_names_with finds what does not fit. */
    | _ =>
      let others = ref(parts(b));
      let part = x =>
        switch (others^) {
        | [y, ...rest] =>
          others := rest;
          together(~visits, ~args, ctx, x, y);
        | [] => x
        };
      TypWalk.map_parts(part, a);
    };
  let named = () => with_shared(~args, ctx, a, b, find());
  phys_equal(a, b) ? a : TypWalk.visit_pair(visits, a, b, named);
}
/* [ty] by the names in the lists of both, or in the only list; if none is in
   both, by two that disagree: of the last of each list, which stay however many
   types meet, the first two by where their paths start. */
and with_shared = (~args, ctx: Ctx.t, a: t, b: t, ty: t): t => {
  let called = (name, args): IdTagged.IdTag.called => {
    name,
    args,
  };
  let same_name = (x: IdTagged.IdTag.called, y: IdTagged.IdTag.called) => {
    let arg = (x, y) =>
      switch (args) {
      | None =>
        /* Stop at the written arguments. The meet alone takes the first
           of two equal types, so reversing a list could change its name. */
        let+ met = meet(ctx, x, y);
        Option.value(written_shorter(ctx, x, y), ~default=met);
      | Some(visits) =>
        TypWalk.visit_pair(visits, x, y, () =>
          meet(ctx, x, y)
          |> Option.map(~f=met =>
               shared_names_with(~args=None, ctx, ~met, x, y)
             )
        )
      };
    if (!fast_equal(x.name, y.name)) {
      None;
    } else {
      switch (List.map2(x.args, y.args, ~f=arg)) {
      | Ok(args) => Option.all(args) |> Option.map(~f=called(x.name))
      | Unequal_lengths => None
      };
    };
  };
  let last = (names: IdTagged.IdTag.names): list(t) =>
    switch (names) {
    | Names(names) =>
      List.last(names)
      |> Option.map(~f=({ name, _ }: IdTagged.IdTag.called) => name)
      |> Option.to_list
    | Disagree(names) => names
    };
  /* Compare paths as written. A hash depends on which labels were
     interned first, and two paths need not even have one. Only equally
     spelled paths need their binding sites to tell them apart. */
  let key = path => (
    print_written(path),
    long_path_root(path),
    switch (written_term(path)) {
    | TypeMember(r) => Some(r)
    | _ => None
    },
  );
  let compare = (x, y) => Poly.compare(key(x), key(y));
  let names: IdTagged.IdTag.names =
    switch (IdTagged.names(a), IdTagged.names(b)) {
    | (Names([]), names)
    | (names, Names([])) => names
    | (xs, ys) =>
      switch (
        List.filter_map(IdTagged.called(a), ~f=x =>
          List.find_map(IdTagged.called(b), ~f=same_name(x))
        )
      ) {
      | [_, ..._] as both => Names(both)
      | [] =>
        let names = List.dedup_and_sort(last(xs) @ last(ys), ~compare);
        Disagree(List.take(names, 2));
      }
    };
  IdTagged.with_names(names, ty);
};

let shared_names = (ctx, ~met, a, b) =>
  shared_names_with(~args=Some(TypWalk.visits()), ctx, ~met, a, b);

/* RULE (the page, §6, branches). The entry of z has the join of the two. Its name
   is made from theirs, so that the same two are the same z. */
let joining = (ctx, ~of_branches, ~without, ~known): joining => {
  let made = Hashtbl.Poly.create();
  let place = x =>
    switch (TyVar.site(x)) {
    | Some(Binder(id) | PathRoot(id)) => id
    | Some(Builtin)
    | None => Part.impossible("a thing that ended without a place")
    };
  /* What two were joined to is joined to one of the next branch. */
  let of_branches = x =>
    of_branches(x)
    || Hashtbl.exists(made, ~f=(z: Grammar.hidden(_)) =>
         TyVar.equal(z.name, x)
       );
  let rec joining = {
    of_branches,
    with_a_hole: without(of_branches),
    of_two: (h, k) =>
      Hashtbl.find_or_add(
        made,
        (place(h.name), place(k.name)),
        ~default=() => {
          let typ =
            meet(~joining, ctx, h.typ, k.typ) |> Option.value(~default=h.typ);
          (
            {
              name:
                TyVar.at(
                  TyVar.written(h.name),
                  Binder(
                    Id.derive(
                      ~salt="branches:" ++ Id.to_string(place(h.name)),
                      place(k.name),
                    ),
                  ),
                ),
              typ,
              known: known(~joining, ctx, typ, h.known, k.known),
            }:
              Grammar.hidden(IdTagged.IdTag.t)
          );
        },
      ),
  };
  joining;
};
let meet_all = (~joining=?, ~empty: t, ctx: Ctx.t, ts: list(t)): option(t) => {
  let with_ = (~joining=?, acc, ty) => {
    let* acc = acc;
    let+ met = meet(~joining?, ctx, ty, acc);
    shared_names(ctx, ~met, ty, acc);
  };
  switch (ts) {
  | [] => Some(empty)
  /* [empty] is a `?`, but no branch has it. */
  | [first, ...rest] =>
    List.fold_left(
      ~f=with_(~joining?),
      ~init=with_(Some(empty), first),
      rest,
    )
  };
};

let called_as = (ctx: Ctx.t, a: t, b: t): t =>
  is_more_precise(ctx, a, b) ? shared_names(ctx, ~met=a, a, b) : a;

let as_shown = (ty: t): t =>
  map_term(
    ~f_typ=
      TypWalk.once((continue, ty) => {
        let ty = continue(ty);
        switch (written_term(ty)) {
        | Parens(inner) when Option.is_some(TupleEntry.type_unknown(inner)) => inner
        | _ => ty
        };
      }),
    ty,
  );

/* Ask the meet itself which entries correspond. Only when the types meet
   as shown can we let a closed entry take a name to see the other faults.
   A closed entry may already have taken a type from an earlier list element. */
let mismatched_labels = (ctx, tys) =>
  if (all_consistent(ctx, tys)
      || !all_consistent(ctx, List.map(tys, ~f=as_shown))) {
    (String.Set.empty, String.Set.empty);
  } else {
    let earlier = ref(String.Set.empty);
    let later = ref(String.Set.empty);
    let on_misfit = (next, previous) => {
      /* A name on the opposite side of a closed entry is refused. Let
         this diagnostic meet continue so later elements see the other slots. */
      let claim = (opposite, entry: TupleEntry.claim, other) =>
        switch (entry, TupleEntry.claimed_name(other)) {
        | (Closed, Some(name)) =>
          opposite := Set.add(opposite^, name);
          TupleEntry.Open;
        | (Closed, None)
        | (Open | Written(_), _) => entry
        };
      List.length(next) != List.length(previous)
        ? TupleEntry.Misfit
        : TupleEntry.line_up_all(
            List.map2_exn(next, previous, ~f=claim(earlier)),
            List.map2_exn(previous, next, ~f=claim(later)),
          );
    };
    ignore(all_consistent_with(~on_misfit, ctx, tys));
    (earlier^, later^);
  };

/* Every id in a type: its nodes', labels' and `=` tiles', and the
   variant_ann ids on Sum constructors. */
let all_ids = (ty: t): list(Id.t) => {
  let ids = ref([]);
  let _ =
    Grammar.map_typ_annotation(
      (t: IdTagged.IdTag.t) => {
        ids := t.ids @ ids^;
        t;
      },
      ty: t,
    );
  /* The annotations of a sum's variants are not terms', wherever the sum is:
     also inside a malformed label, a hole or a signature. */
  let _: t =
    map_term(
      ~f_typ=
        (continue, t) => {
          switch (written_term(t)) {
          | Sum(variants) =>
            List.iter(
              ~f=
                fun
                | ConstructorMap.Variant(_, ann, _) => ids := ann.ids @ ids^
                | BadEntry(_) => (),
              variants,
            )
          /* Only a sum has variants. */
          | _ => ()
          };
          continue(t);
        },
      ty,
    );
  ids^;
};

/* Every id in one constructor variant. */
let variant_all_ids = (v: ConstructorMap.variant(t)): list(Id.t) =>
  switch (v) {
  | Variant(_, ann, Some(t)) => ann.ids @ all_ids(t)
  | Variant(_, ann, None) => ann.ids
  | BadEntry(t) => all_ids(t)
  };

let rec diff =
        (
          ~ctx: option(Ctx.t)=?,
          ~expanded_aliases: list(TyVar.t)=[],
          ty: t,
          ty': t,
        )
        : list(Id.t) => {
  let get_ids = () => all_ids(ty');
  let expand = name =>
    if (List.mem(expanded_aliases, name, ~equal=TyVar.equal)) {
      None;
    } else {
      ctx |> Option.map(~f=Ctx.lookup_alias(_, name)) |> Option.join;
    };
  /* Whether [ty] can stand for a type made of parts: a compound type, an
     abstract type variable, an unknown, or an alias that expands to one. */
  let rec may_have_parts = (~seen=expanded_aliases, ty: t): bool => {
    let ty = strip_wrappers(ty);
    switch (written_term(ty)) {
    | Unknown(_)
    | TypeMember(_) => true
    | Var(name) =>
      if (List.mem(seen, name, ~equal=TyVar.equal)) {
        true;
      } else {
        switch (ctx |> Option.bind(~f=Ctx.lookup_alias(_, name))) {
        | None => true
        | Some(expanded) =>
          switch (written_term(expanded)) {
          | Unknown(Hole(Invalid(_))) => true
          | _ => may_have_parts(~seen=[name, ...seen], expanded)
          }
        };
      }
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Deferral
    | Sig(_) => false
    | List(_)
    | Arrow(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Rec(_)
    | Poly(_)
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Parens(_)
    | Projector(_)
    | Prod(_)
    | Sum(_) => !List.is_empty(parts(ty))
    };
  };
  /* A tagged view has already written its projections. Its static
     counterpart still has the selection that opened to a type. */
  let printed = t => written_term(WrittenNames.projection(t));
  switch (printed(ty), printed(ty')) {
  | (Parens(t1), _) => diff(~ctx?, ~expanded_aliases, t1, ty')
  | (_, Projector(_, t2)) => diff(~ctx?, ~expanded_aliases, ty, t2)
  | (Projector(_, t1), _) => diff(~ctx?, ~expanded_aliases, t1, ty')
  /* Parens carry no meaning of their own, so they take the verdict of the
     node they wrap: marked when that node is itself replaced, unmarked when
     it merely contains something that changed. `(Int, ?)` vs `(Int, String)`
     leaves the parens alone -- still the same tuple, one component differs --
     while `?` vs `(a=Int)` marks them, the tuple being wholly new. */
  | (_, Parens(t2)) =>
    let inner = diff(~ctx?, ~expanded_aliases, ty, t2);
    let wrapped_replaced =
      ids(t2) |> List.exists(~f=id => List.mem(inner, id, ~equal=Id.equal));
    wrapped_replaced ? ids(ty') @ inner : inner;
  /* Runtime knowing less than statics is not something runtime supplied:
     `?` on the right is unmarked whatever stands on the left. */
  | (_, Unknown(_)) => []
  | (Unknown(_), _) => get_ids()
  | (Atom(c1), Atom(c2)) when Atom.equal_cls(c1, c2) => []
  | (Atom(_), _) => get_ids()
  | (DrvQuoteTy(d1), DrvQuoteTy(d2)) when DrvSort.equal(d1, d2) => []
  | (DrvQuoteTy(_), _) => get_ids()
  | (Label(l1), Label(l2)) when String.equal(l1, l2) => []
  | (Label(_), _) => get_ids()
  | (Deferral, Deferral) => []
  | (Deferral, _) => get_ids()
  | (TypeMember(r1), TypeMember(r2)) when Grammar.equal_member_ref(r1, r2) =>
    []
  | (TypeMember(_), _) => get_ids()
  | (Var(v1), Var(v2)) when TyVar.equal(v1, v2) => []
  /* What is cut is made of parts. Whether it differs from a compound type, an
     abstract type variable, or an alias for one is not known; an atom or other
     partless type definitely differs. */
  | (Var(cut), _) when TyVar.equal(cut, cut_mark) =>
    may_have_parts(ty') ? [] : get_ids()
  | (_, Var(cut)) when TyVar.equal(cut, cut_mark) =>
    may_have_parts(ty) ? [] : get_ids()
  | (Var(name), _) =>
    switch (expand(name)) {
    | Some(expanded) =>
      diff(
        ~ctx?,
        ~expanded_aliases=[name, ...expanded_aliases],
        expanded,
        ty',
      )
    | None => get_ids()
    }
  /* An alias prints as one token carrying the Var node's own ids, so the
     expansion decides only WHETHER it differs; the ids returned are the
     Var's, and the verdict is all-or-nothing. */
  | (_, Var(name)) =>
    switch (expand(name)) {
    | Some(expanded) =>
      List.is_empty(
        diff(
          ~ctx?,
          ~expanded_aliases=[name, ...expanded_aliases],
          ty,
          expanded,
        ),
      )
        ? [] : get_ids()
    | None => get_ids()
    }
  | (Rec(tp1, t1), Rec(tp2, t2)) when Equality.syntactic.tpat(tp1, tp2) =>
    diff(~ctx?, t1, t2)
  | (Rec(_), _) => get_ids()
  | (Poly(tp1, t1), Poly(tp2, t2)) when Equality.syntactic.tpat(tp1, tp2) =>
    diff(~ctx?, t1, t2)
  | (Poly(_), _) => get_ids()
  | (TypAbs(tp1, t1), TypAbs(tp2, t2))
      when Equality.syntactic.tpat(tp1, tp2) =>
    diff(~ctx?, t1, t2)
  /* A type of another form differs as a whole. */
  | (TypAbs(_), _) => get_ids()
  | (Path(Literal(a)), Path(Literal(b))) when Atom.equal(a, b) => []
  | (Path(Call(t1a, t1b)), Path(Call(t2a, t2b)))
  | (Path(Instantiate(t1a, t1b)), Path(Instantiate(t2a, t2b)))
  | (Path(Narrow(t1a, t1b)), Path(Narrow(t2a, t2b)))
  | (TypParamAp(t1a, t1b), TypParamAp(t2a, t2b)) =>
    diff(~ctx?, t1a, t2a) @ diff(~ctx?, t1b, t2b)
  /* A type of another form differs as a whole. */
  | (TypParamAp(_), _) => get_ids()
  | (TypTuple(tys1), TypTuple(tys2))
      when List.length(tys1) == List.length(tys2) =>
    List.map2_exn(tys1, tys2, ~f=diff(~ctx?)) |> List.concat
  /* A type of another form, or a tuple of another width, differs as a whole. */
  | (TypTuple(_), _) => get_ids()
  | (Arrow(t1a, t1b), Arrow(t2a, t2b)) =>
    diff(~ctx?, t1a, t2a) @ diff(~ctx?, t1b, t2b)
  | (Arrow(_), _) => get_ids()
  | (Prod(tys1), Prod(tys2)) when List.length(tys1) == List.length(tys2) =>
    List.map2_exn(
      tys1,
      tys2,
      ~f=(e1, e2) => {
        let same_label =
          Option.equal(
            String.equal,
            TupleEntry.known_label_name(e1),
            TupleEntry.known_label_name(e2),
          );
        let values_diff = () =>
          diff(~ctx?, TupleEntry.value(e1), TupleEntry.value(e2));
        /* As with a printed `?` above, a printed entry knowing less than
           statics is not marked: its label is unknown, or it is `?` */
        let printed_knows_less =
          switch (TupleEntry.label_status(e2), e2) {
          | (UnknownLabel, _) => true
          | (Named(_) | NoLabel, Unlabeled(v)) =>
            Option.is_some(entry_unknown(v))
          | (Named(_) | NoLabel, Labeled(_)) => false
          };
        if (printed_knows_less || same_label) {
          values_diff();
        } else {
          switch (e2) {
          | Grammar.Labeled(_, l, _) => Label.ids(l) @ values_diff()
          /* The printed entry dropped a label: it has no label to mark, so
             the whole entry is */
          | Unlabeled(v) => all_ids(v)
          };
        };
      },
    )
    |> List.concat
  | (Prod(_), _) => get_ids()
  | (List(t1), List(t2)) => diff(~ctx?, t1, t2)
  | (List(_), _) => get_ids()
  /* As with a printed `?`, a printed unknown label is not marked */
  | (Path(Select(t1, TypeStep, l1)), Path(Select(t2, TypeStep, l2)))
  | (Path(Select(t1, ModuleStep, l1)), Path(Select(t2, ModuleStep, l2)))
  | (ProdProjection(t1, l1), ProdProjection(t2, l2)) =>
    diff(~ctx?, t1, t2)
    @ (
      switch (Label.status(l1), Label.status(l2)) {
      | (Named(_) | NoLabel | UnknownLabel, UnknownLabel)
      | (NoLabel, NoLabel) => []
      | (Named(n1), Named(n2)) when String.equal(n1, n2) => []
      | (Named(_) | NoLabel | UnknownLabel, Named(_) | NoLabel) =>
        Label.ids(l2)
      }
    )
  | (Path(_), _)
  | (ProdProjection(_, _), _) => get_ids()
  | (ProdExtension(t1, t2), ProdExtension(t1', t2')) =>
    diff(~ctx?, t1, t1') @ diff(~ctx?, t2, t2')
  | (ProdExtension(_, _), _) => get_ids()
  | (Sum(sm1), Sum(sm2)) =>
    let (inter, left, right) =
      ConstructorMap.venn_regions(
        ConstructorMap.same_constructor(fast_equal),
        sm1,
        sm2,
      );
    if (!List.is_empty(left)) {
      /* A constructor missing on the right makes the whole Sum different. */
      get_ids();
    } else {
      let matched_ids =
        List.concat_map(
          ~f=
            ((v1, v2)) =>
              switch (v1, v2) {
              | (
                  ConstructorMap.Variant(_, _, Some(t1)),
                  ConstructorMap.Variant(_, _, Some(t2)),
                ) =>
                diff(~ctx?, t1, t2)
              | (
                  ConstructorMap.Variant(_, _, None),
                  ConstructorMap.Variant(_, _, None),
                ) =>
                []
              | (ConstructorMap.BadEntry(t1), ConstructorMap.BadEntry(t2)) =>
                diff(~ctx?, t1, t2)
              | (_, v2) => variant_all_ids(v2)
              },
          inter,
        );
      let right_ids = List.concat_map(~f=variant_all_ids, right);
      matched_ids @ right_ids;
    };
  | (Sum(_), _) => get_ids()
  | (Sig(before), Sig(after)) =>
    /* Pair repeated members in order within their namespace. A type
       can change from hidden to defined or back at the same slot. */
    module Index = Stdlib.Hashtbl;
    let field = (m: Sig.member) =>
      switch (m) {
      | Val(name, ty) => (Grammar.ValueRoot(name), `Defined(ty))
      | TypeManifest(name, ty) => (Grammar.TypeRoot(name), `Defined(ty))
      | TypeAbstract(name, params) => (
          Grammar.TypeRoot(name),
          `Hidden(List.length(params)),
        )
      };
    let known = Index.create(8);
    List.iter(
      List.rev(Sig.members(Sig.items(before))),
      ~f=m => {
        let (key, shown) = field(m);
        Index.add(known, key, shown);
      },
    );
    List.concat_map(Sig.items(after), ~f=item =>
      switch (Sig.member_of_item(item)) {
      | None => []
      | Some(member) =>
        let (key, shown) = field(member);
        let previous = Index.find_opt(known, key);
        Index.remove(known, key);
        switch (previous, shown) {
        | (Some(`Defined(ty)), `Defined(t)) => diff(~ctx?, ty, t)
        | (Some(`Hidden(n)), `Hidden(m)) when n == m => []
        | _ =>
          all_ids(
            Grammar.typ({
              annotation: item.annotation,
              term: Sig(Open([item])),
            }),
          )
        };
      }
    );
  | (Sig(_), _) => get_ids()
  };
};
