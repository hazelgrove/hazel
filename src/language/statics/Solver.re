open Util;

type unknown = {
  id: Id.t,
  ctx: Ctx.t,
};

/* The type of a tuple literal may still change when it is checked again.
   A list or a branch gives the meet of its parts, which may include one. */
type source =
  | Literal
  | Together
  | Value;

type fact =
  | Fits({
      ctx: Ctx.t,
      expected: Typ.t,
      given: Typ.t,
      source,
    })
  | Alike(Ctx.t, list((source, Typ.t)));

type origin =
  | InType
  | Supplied
  | PartOfUnknown
  | Expected
  | Joined
  | FromLiteral;

type answer =
  | Found(Typ.t)
  | Waits
  | Nothing
  | Clash(Typ.t, Typ.t)
  | Endless
  | OutOfScope(Typ.t);

/* What is known of unknowns that are the same type. [ctx] is that of the
   outermost of their uses. */
type cell = {
  ctx: Ctx.t,
  is: state,
  /* It is also given what is not known yet, */
  waits: bool,
  /* or that is expected of it, which matters where what it is given is not
     all. */
  is_told_later: bool,
}
and state =
  | Free
  | Bound(Typ.t)
  | Failed(answer)
  | SameAs(Id.t);

/* The unknowns, or parts of them, that are in [ty]. */
let opens = (ty: Typ.t): list((Id.t, list(Grammar.type_part))) =>
  if (!Typ.is_open(ty)) {
    [];
  } else {
    let found = ref([]);
    let note = (ty: Typ.t) => {
      switch (ty.term) {
      | Unknown(Open(id, path)) => found := [(id, path), ...found^]
      /* Any other form has them in its parts. */
      | _ => ()
      };
    };
    TypWalk.each(note, ty);
    List.rev(found^);
  };

/* [ty] with [f] of the unknowns in it, where that is some type, also in the
   arguments of the names that its parts are called by. */
let replace_opens =
    (f: (Id.t, list(Grammar.type_part)) => option(Typ.t), ty: Typ.t): Typ.t =>
  if (!Typ.is_open(ty)) {
    ty;
  } else {
    /* Share this table between names and bodies. An argument often
       occurs in both, including at every level of a nested type. */
    let visits = TypWalk.visits_keeping(~after=0);
    let rec go = (ty: Typ.t): Typ.t =>
      !Typ.is_open(ty)
        ? ty
        : TypWalk.visit(visits, ty, () =>
            switch (ty.term) {
            | Unknown(Open(id, path)) =>
              Option.value(f(id, path), ~default=ty)
            /* An entry of a tuple that is a `?` stands in parentheses, which say
               that it has no label (TupleEntry.close_type_if). What is found
               for it needs none. */
            | Parens({ term: Unknown(Open(id, path)), _ }) =>
              switch (f(id, path)) {
              | Some(found) when !Typ.is_unknown(found) => found
              | Some(found) => {
                  ...ty,
                  term: Parens(found),
                }
              | None => ty
              }
            /* Any other form has them in its parts. */
            | _ => TypWalk.map_parts(go, Typ.map_names(~f=go, ty))
            }
          );
    go(ty);
  };

/* The part of [ty] that a rule takes when it comes to it, or None if that depends
   on more than [ty], as with the labels that a tuple is written with. */
let part_of = (ctx: Ctx.t, ty: Typ.t, part: Grammar.type_part): option(Typ.t) =>
  if (Typ.is_unknown(ty)) {
    Some(Typ.part_of_unknown(part, ty));
  } else {
    switch (part) {
    | Param => Some(fst(MatchedTyp.arrow_tolerant(ctx, ty)))
    | Result => Some(snd(MatchedTyp.arrow_tolerant(ctx, ty)))
    | Element => Some(MatchedTyp.list_tolerant(ctx, ty))
    | Entry(_) =>
      switch (MatchedTyp.head(ctx, ty).term) {
      | Prod(entries) =>
        List.zip_exn(TupleEntry.paths(entries), entries)
        |> List.Assoc.find(_, part, ~equal=Poly.equal)
        |> Option.map(~f=TupleEntry.value)
      /* Only products have positional entries. */
      | _ => None
      }
    | Field(name) =>
      switch (MatchedTyp.head(ctx, ty).term) {
      | Prod(entries) => Typ.project_type(entries, name)
      /* A module's member or a column can mean the type around it. */
      | _ => None
      }
    | Argument(owner, i) =>
      ConstructorStaticsHelpers.args_of_owner(ctx, ~owner, ty)
      |> Option.bind(~f=List.nth(_, i))
    | Other => None
    };
  };

let is_bound = (ctx: Ctx.t, x: TyVar.t): bool =>
  Option.is_some(Ctx.newest_tvar_or_var(ctx, x));

/* [ty], of [inner], where [outer] is in scope, or None if it has a type variable
   in it that is not. */
let taken_out = (~inner: Ctx.t, ~outer: Ctx.t, ty: Typ.t): option(Typ.t) => {
  let left = ty =>
    List.filter(Typ.free_vars(ty), ~f=x => !is_bound(outer, x));
  switch (left(ty)) {
  | [] => Some(ty)
  | [_, ..._] =>
    /* Like a module exporting a type, but with no siblings to refer to.
       An abstract variable, even one exposed by expansion, cannot leave. */
    let ty =
      ModuleHelpers.exported_type(
        ~inner,
        ~outer,
        ~siblings=Ctx.TyVarMap.empty,
        ty,
      );
    List.is_empty(left(ty)) ? Some(ty) : None;
  };
};

let solve =
    (~settle: bool, unknowns: list(unknown), facts: list(fact))
    : list(answer) => {
  let cells =
    ref(
      List.fold(
        unknowns, ~init=Id.Map.empty, ~f=(cells, { id, ctx }: unknown) =>
        Id.Map.set(
          cells,
          ~key=id,
          ~data={
            ctx,
            is: Free,
            waits: false,
            is_told_later: false,
          },
        )
      ),
    );
  let set = (id, cell) => cells := Id.Map.set(cells^, ~key=id, ~data=cell);
  /* The unknown that stands for [id], if it is one that is solved here and not
     in a definition around. */
  let rec find = (id: Id.t): option((Id.t, cell)) =>
    switch (Id.Map.find(cells^, id)) {
    | Some({ is: SameAs(id), _ }) => find(id)
    | Some({ is: Free | Bound(_) | Failed(_), _ } as cell) =>
      Some((id, cell))
    | None => None
    };
  /* Whether [id] is in what [ty] is, as far as that is known. A part of it can
     be: `id(fun x -> true)` is given a function that takes what [id] takes. */
  let rec is_in = (id: Id.t, ty: Typ.t): bool =>
    List.exists(opens(ty), ~f=((other, path)) =>
      switch (List.is_empty(path) ? find(other) : None) {
      | None => false
      | Some((other, cell)) =>
        Id.equal(id, other)
        || (
          switch (cell.is) {
          | Bound(ty) => is_in(id, ty)
          | Free
          | Failed(_)
          | SameAs(_) => false
          }
        )
      }
    );
  /* What is known of an unknown, or of a part of it. A rule that takes one apart
     has only the part, and what that is should not wait for another walk. It is
     read where [outer] is in scope, which a module that it names may not be; what
     cannot be said there is left as it is, for [met] to say so. */
  let known = (~outer: Ctx.t, id: Id.t, path): option(Typ.t) =>
    switch (find(id)) {
    | Some((_, { is: Bound(ty), ctx, _ })) =>
      List.fold(path, ~init=Some(ty), ~f=(ty, part) =>
        Option.bind(ty, ~f=part_of(ctx, _, part))
      )
      |> Option.map(~f=ty =>
           Option.value(taken_out(~inner=ctx, ~outer, ty), ~default=ty)
         )
    | Some((_, { is: Free | Failed(_) | SameAs(_), _ }))
    | None => None
    };
  let set_state = (id, cell, is) =>
    set(
      id,
      {
        ...cell,
        is,
      },
    );
  let set_waits = (id, cell) =>
    set(
      id,
      {
        ...cell,
        waits: true,
      },
    );
  let set_told_later = (id, cell) =>
    set(
      id,
      {
        ...cell,
        is_told_later: true,
      },
    );
  /* Record applications before the meet unfolds them. Arguments,
     list elements and branches all use these same comparisons. */
  let named = ref([]);
  let note = (into, ctx, a: Typ.t, b) => {
    let applied =
      switch (a.term) {
      | TypParamAp(_) => true
      /* Any other form is an application only if one was expanded to it,
         which its names say. */
      | _ => !List.is_empty(IdTagged.called(a))
      };
    if (applied && Typ.is_open(a)) {
      into := [(ctx, a, b), ...into^];
    };
  };
  let record = (into, ctx, a, b) => {
    note(into, ctx, a, b);
    note(into, ctx, b, a);
  };
  let on_pair = record(named);
  /* An unknown is [ty], of [ctx]: what it already is met with that, or the
     answer why it is not. */
  let met = (ctx: Ctx.t, id: Id.t, cell: cell, ty: Typ.t) =>
    switch (taken_out(~inner=ctx, ~outer=cell.ctx, ty)) {
    | None => Error(OutOfScope(ty))
    | Some(ty) when is_in(id, ty) => Error(Endless)
    | Some(ty) =>
      switch (cell.is) {
      | Bound(before) =>
        switch (Typ.meet_parts(~on_pair, cell.ctx, before, ty)) {
        | None => Error(Clash(before, ty))
        | Some(met) => Ok(met)
        }
      | Free
      | Failed(_)
      | SameAs(_) => Ok((ty, []))
      }
    };

  /* First, what each unknown is given, in the order of the facts, and whether that
     is given to it or to a type that it is a part of. */
  let unknown_type = Unknown(Internal) |> Typ.temp;
  let is_unsought = (ty: Typ.t) => Typ.is_unknown(ty) && !Typ.is_open(ty);
  let parts = (~on_pair=?, ctx, ty1, ty2) =>
    Typ.is_open(ty1) || Typ.is_open(ty2)
      ? Typ.unknown_parts(~on_pair?, ctx, ty1, ty2) : [];
  let comparisons =
    List.map(
      facts,
      ~f=fact => {
        /* A name is evidence in a join only if that join succeeds,
           just like a part of its type. */
        let hints = ref([]);
        let compared =
          switch (fact) {
          | Fits({ ctx, expected, given, _ }) =>
            parts(~on_pair, ctx, expected, given)
          | Alike(ctx, entries) =>
            /* A failed meet supplies no particular sibling's type.
               Compare against all the settled types together. */
            let (open_, closed) =
              List.partition_tf(List.map(entries, ~f=snd), ~f=Typ.is_open);
            let all =
              switch (closed) {
              | [] => open_
              | _ =>
                switch (Typ.meet_all(~empty=unknown_type, ctx, closed)) {
                | None => []
                | Some(ty) => [ty, ...open_]
                }
              };
            switch (all) {
            | [] => []
            | [first, ...rest] =>
              List.folding_map(rest, ~init=first, ~f=(before, ty) =>
                (
                  Typ.meet(ctx, before, ty) |> Option.value(~default=before),
                  parts(~on_pair=record(hints), ctx, before, ty),
                )
              )
              |> List.concat
            };
          };
        (fact, compared, hints^);
      },
    );
  /* A concrete type on either side of a join can give a literal
     its labels, just like a type expected of the literal. */
  let labels = (ctx, expected: Typ.t, given: Typ.t) =>
    switch (given.term) {
    | Unknown(Open(id, []))
        when
          !Typ.is_open(expected)
          && LabeledTupleStaticsHelpers.asks_for_labels(ctx, expected) => [
        (id, ([], (Expected, (ctx, expected)))),
      ]
    /* Only an open argument can receive labels. */
    | _ => []
    };
  /* Keep the path where each expression was checked. In particular the
     type of a tuple entry may be given by a different argument. */
  let given_to =
    List.concat_map(
      comparisons,
      ~f=
        fun
        | (Alike(_), _, _) => []
        | (Fits({ ctx, expected, source, _ }), compared, _) => {
            let direct = Typ.is_unknown(MatchedTyp.head(ctx, expected));
            List.concat_map(
              compared,
              ~f=((ctx, expected: Typ.t, given: Typ.t)) => {
                let offer = (id, path, origin, ty) => (
                  id,
                  (path, (origin, (ctx, ty))),
                );
                switch (expected.term) {
                | Unknown(Open(id, path)) =>
                  let origin =
                    switch (source) {
                    | Literal => FromLiteral
                    | Together => Joined
                    | Value => direct ? Supplied : InType
                    };
                  [offer(id, path, origin, given)];
                /* Only an open expected type takes evidence directly. */
                | _ =>
                  switch (labels(ctx, expected, given), given.term) {
                  | ([_, ..._] as offers, _) => offers
                  | ([], Unknown(_)) =>
                    List.filter_map(opens(expected), ~f=((id, path)) =>
                      List.is_empty(path)
                        ? Some(offer(id, path, PartOfUnknown, given)) : None
                    )
                  /* Only unknowns can receive an offer here. */
                  | _ => []
                  }
                };
              },
            );
          },
    )
    |> Id.Map.of_alist_multi;
  let is_value = origin =>
    Poly.equal(origin, Supplied) || Poly.equal(origin, InType);
  /* The facts about a part and the facts about each of its children. */
  let level = offers => {
    let (here, below) =
      List.partition_map(
        offers,
        ~f=
          fun
          | ([], given) => First(given)
          | ([part, ...rest], given) => Second((part, (rest, given))),
      );
    (here, Map.Poly.of_alist_multi(below));
  };
  /* Follow the original entry through the same arrangement as statics.
     For [(u,1),t] with t = (x=p,y=0), the facts at Entry(0,2) say that
     u is a value. It cannot take labels inside it, even though a tuple
     literal with the same type could. */
  let rec fits_all = (resolve, ctx, offers, ty) => {
    let (here, below) = level(offers);
    /* All literals at this path share the facts about their children.
       Check each child just once against a given field type. */
    let checked = ref(Map.Poly.empty);
    let child = (part, expected, given) =>
      switch (Map.find(below, part)) {
      | None => Typ.is_consistent(ctx, expected, given)
      | Some(offers) =>
        let seen = Map.find_multi(checked^, part);
        List.mem(seen, expected, ~equal=Typ.equal)
        || {
          checked := Map.add_multi(checked^, ~key=part, ~data=expected);
          fits_all(resolve, ctx, offers, expected);
        };
      };
    let rec fits = (~origin, expected, given) => {
      let literal =
        switch (origin) {
        | Joined
        | FromLiteral => true
        | InType
        | Supplied
        | PartOfUnknown
        | Expected => false
        };
      /* A list can already have type [?] because its elements disagree.
         Check the elements before accepting a more specific type. */
      Typ.is_unknown(expected)
      || (
        switch (Typ.strip_wrappers(given).term) {
        | Prod(entries) when literal =>
          let entries =
            List.map2_exn(
              TupleEntry.paths(entries), entries, ~f=(part, entry) =>
              TupleEntry.map(ty => (part, ty), entry)
            );
          LabeledTupleStaticsHelpers.match_literal(ctx, expected, entries)
          |> Option.exists(~f=((entries, fields)) =>
               List.for_all2_exn(
                 entries,
                 fields,
                 ~f=(entry, field) => {
                   let (part, given) = TupleEntry.value(entry);
                   child(part, TupleEntry.value(field), given);
                 },
               )
             );
        /* Only a literal can be arranged. A value with labels of its
           own must fit the outer tuple as it stands. */
        | term =>
          switch (
            LabeledTupleStaticsHelpers.sole_labeled_field(ctx, expected)
          ) {
          | Some((_, _, inner)) =>
            Typ.is_consistent(ctx, expected, given)
            || (
              switch (Typ.tuple_type(MatchedTyp.head(ctx, given))) {
              | Entries(es) when LabeledTupleStaticsHelpers.has_labels(es) =>
                false
              | _ => fits(~origin, inner, given)
              }
            )
          | None =>
            switch (term) {
            | List(elem) when literal =>
              Option.exists(MatchedTyp.list_strict(ctx, expected), ~f=ty =>
                child(Grammar.Element, ty, elem)
              )
            /* Only a list literal has elements still to check. Other
               values must fit with the labels they already have. */
            | _ => Typ.is_consistent(ctx, expected, given)
            }
          }
        }
      );
    };
    List.for_all(here, ~f=((origin, (inner, other))) =>
      Option.exists(
        taken_out(~inner, ~outer=ctx, resolve(inner, other)),
        ~f=fits(~origin, ty),
      )
    );
  };
  /* In [Some((1,2)), Some(p)] the field order of p is evidence
     about both payloads. But in [Some(p), Some(q), Some((1,2))]
     neither p nor q can choose alone. Read the argument values of
     the open uses, leaving literals open, and compare all of them
     before offering any field order to the literals. */
  let values = ref(Id.Map.empty);
  let rec value = (outer, id, path) =>
    switch (path, find(id)) {
    | ([], Some((_, { ctx, _ }))) =>
      let ty =
        switch (Id.Map.find(values^, id)) {
        | Some(ty) => ty
        | None =>
          /* A cycle is not evidence of an order. */
          values := Id.Map.set(values^, ~key=id, ~data=None);
          let supplied =
            List.filter_map(
              Id.Map.find_multi(given_to, id),
              ~f=
                fun
                | ([], (origin, (inner, ty))) when is_value(origin) =>
                  taken_out(
                    ~inner,
                    ~outer=ctx,
                    replace_opens(value(inner), ty),
                  )
                | _ => None,
            );
          let ty =
            List.is_empty(supplied)
              ? None
              : Typ.meet_all(~empty=unknown_type, ctx, supplied)
                |> Option.filter(
                     ~f=LabeledTupleStaticsHelpers.asks_for_labels(ctx),
                   );
          values := Id.Map.set(values^, ~key=id, ~data=ty);
          ty;
        };
      Option.bind(ty, ~f=taken_out(~inner=ctx, ~outer));
    /* Only a whole argument of this definition has values here. */
    | _ => None
    };
  let given_to =
    List.fold(facts, ~init=given_to, ~f=(offers, fact) =>
      switch (fact) {
      | Fits(_) => offers
      | Alike(ctx, entries) =>
        let given =
          List.filter_map(
            entries,
            ~f=
              fun
              | (Value, ty) => Some(replace_opens(value(ctx), ty))
              | (Literal | Together, _) => None,
          );
        switch (Typ.meet_all(~empty=unknown_type, ctx, given)) {
        | Some(ty) when LabeledTupleStaticsHelpers.asks_for_labels(ctx, ty) =>
          let proposed =
            List.concat_map(entries, ~f=((_, other)) =>
              List.concat_map(parts(ctx, ty, other), ~f=((ctx, a, b)) =>
                labels(ctx, a, b)
              )
            );
          /* A label from a neighbour can fill in a literal, or name
             a scalar. It cannot hide the literal's own fields. */
          if (List.for_all(proposed, ~f=((id, (_, (_, (ctx, ty))))) =>
                fits_all(
                  (_, ty) => ty,
                  ctx,
                  Id.Map.find_multi(given_to, id),
                  ty,
                )
              )) {
            List.fold(proposed, ~init=offers, ~f=(offers, (key, data)) =>
              Id.Map.add_multi(offers, ~key, ~data)
            );
          } else {
            offers;
          };
        | Some(_)
        | None => offers
        };
      }
    );
  /* In id(Some((b=2,a=1))) the expectation first meets the open
     result of id. It can also come from another argument: in
     f(Some((1,2)), p) for f : (Option(a), a) -> a, p gives its
     labels to the payload. Only pass on label expectations, never
     a binding: the inner use still gets its own say. */
  let rec forward =
          (seen, offers, (id, (path, (origin, (inner, expected))))) => {
    let gives_labels =
      Poly.equal(origin, Expected)
      || is_value(origin)
      && List.is_empty(path)
      && !Typ.is_open(expected)
      && LabeledTupleStaticsHelpers.asks_for_labels(inner, expected);
    if (!gives_labels || Id.Set.mem(seen, id)) {
      offers;
    } else {
      let seen = Id.Set.add(seen, id);
      List.fold(
        Id.Map.find_multi(given_to, id),
        ~init=offers,
        ~f=(offers, (path, (source, (ctx, ty)))) =>
        if (List.is_empty(path) && is_value(source) && Typ.is_open(ty)) {
          let expected = taken_out(~inner, ~outer=ctx, expected);
          let compared =
            Option.value_map(expected, ~default=[], ~f=expected =>
              parts(ctx, expected, ty)
            );
          List.fold(compared, ~init=offers, ~f=(offers, (ctx, a, b)) =>
            List.fold(
              labels(ctx, a, b),
              ~init=offers,
              ~f=(offers, (key, data) as offer) =>
              Id.Set.mem(seen, key)
                ? offers
                : forward(seen, Id.Map.add_multi(offers, ~key, ~data), offer)
            )
          );
        } else {
          offers;
        }
      );
    };
  };
  let given_to =
    Id.Map.fold(given_to, ~init=given_to, ~f=(~key, ~data, offers) =>
      List.fold(data, ~init=offers, ~f=(offers, value) =>
        forward(Id.Set.empty, offers, (key, value))
      )
    );
  let preferred = givens => {
    let of_kind = (xs, kind) =>
      List.filter(xs, ~f=((origin, _)) => Poly.equal(origin, kind));
    let joined = of_kind(givens, Joined);
    let labeled = ((_, (ctx, ty))) =>
      LabeledTupleStaticsHelpers.asks_for_labels(ctx, ty);
    let tuple = !List.is_empty(joined) && List.exists(givens, ~f=labeled);
    /* A value typed ? says less than a tuple literal, even if
       supplied by a parameter of a callback. It can fill what the
       literal leaves unknown, but cannot erase its shape. */
    let has_shape =
      List.exists(givens, ~f=((origin, (_, ty))) =>
        Poly.equal(origin, FromLiteral) && !Typ.is_unknown(ty)
      );
    let types =
      List.filter(givens, ~f=((origin, (_, ty: Typ.t))) =>
        !(has_shape && is_unsought(ty))
        && (
          switch (origin) {
          /* A parameter without any argument of its own, as in
             f(None, (1,2)), cannot outrank the tuple literal. */
          | InType =>
            switch (ty.term) {
            | Unknown(Open(id, [])) => Id.Map.mem(given_to, id)
            /* All other types carry evidence of their own. */
            | _ => true
            }
          | Supplied => true
          | Joined => !tuple
          /* A part of an unknown has no type yet to outrank a literal. */
          | PartOfUnknown
          | Expected
          | FromLiteral => false
          }
        )
      );
    /* In each([(1,true)], fun (x=a,y=b) -> b) the pattern supplies
       the field order but needs the types of the entries. Arrange the
       literals as statics will, before reading their projections. A
       variable with a tuple type cannot be rearranged this way. */
    let types =
      List.map(types, ~f=((origin, (ctx, ty)) as given) =>
        if (Poly.equal(origin, InType)
            && Typ.is_open(ty)
            && !Typ.is_unknown(ty)) {
          let literal = ((source, (inner, actual))) =>
            if (!Poly.equal(source, FromLiteral) || Typ.is_open(actual)) {
              None;
            } else {
              Option.bind(taken_out(~inner, ~outer=ctx, actual), ~f=actual =>
                switch (Typ.strip_wrappers(actual).term) {
                | Prod(_) when Typ.is_consistent(ctx, ty, actual) =>
                  Some(actual)
                | Prod(entries) =>
                  LabeledTupleStaticsHelpers.match_literal(ctx, ty, entries)
                  |> Option.map(~f=((matched, fields)) =>
                       Typ.temp(
                         Prod(
                           TupleEntry.with_values(
                             fields,
                             List.map(matched, ~f=TupleEntry.value),
                           ),
                         ),
                       )
                     )
                /* Only tuples have fields to line up. */
                | _ => None
                }
              );
            };
          let parts = List.filter_map(givens, ~f=literal);
          switch (parts) {
          | [] => given
          | _ =>
            Typ.meet_all(~empty=ty, ctx, [ty, ...parts])
            |> Option.value_map(~default=given, ~f=typ =>
                 (origin, (ctx, typ))
               )
          };
        } else {
          given;
        }
      );
    let single = ((_, (ctx, ty))) =>
      Option.is_some(LabeledTupleStaticsHelpers.sole_labeled_field(ctx, ty));
    let parameters = of_kind(types, InType);

    /* A parameter can ask for a field around even a variable. A failed
       meet already has a mark on the list or branches. */
    List.find(
      [
        List.exists(parameters, ~f=single) ? parameters : [],
        List.is_empty(parameters) ? List.filter(types, ~f=single) : [],
        /* A label may be inferred around a scalar. A supplied ?
           is already an answer and might hide a labeled tuple. */
        List.is_empty(parameters)
        && !List.exists(types, ~f=((_, (_, ty))) => Typ.is_unknown(ty))
          ? List.filter(of_kind(givens, Expected), ~f=single) : [],
        types,
        of_kind(givens, Expected),
        List.exists(joined, ~f=((_, (_, ty))) => Typ.is_unknown(ty))
          ? joined : [],
        givens,
      ],
      ~f=xs =>
      !List.is_empty(xs)
    )
    |> Option.value(~default=[]);
  };
  /* Start with what statics found for the literal. At each part use what
     the expressions checked there say together, if they agree. If they
     don't, the list or branch keeps its original meet (possibly ?). */
  let rec at_path = (id, resolve, ctx, offers) => {
    let (here, below) = level(offers);
    /* Meet a part once, in the scope of the use. On disagreement
       (e.g. [p,true]) leave the enclosing meet as statics found it. */
    let children =
      below
      |> Map.filter_map(~f=offers => {
           let choices = at_path(id, resolve, ctx, offers);
           /* Resolve before choosing: id(p) can supply labels to
              another literal and id(false) can supply Bool. */
           let resolved =
             List.map(choices, ~f=((origin, (ctx, ty))) =>
               (origin, (ctx, resolve(ctx, ty)))
             );
           let met =
             List.map(preferred(resolved), ~f=((_, (inner, ty))) =>
               taken_out(~inner, ~outer=ctx, ty)
             )
             |> Option.all
             |> Option.bind(~f=Typ.meet_all(~empty=unknown_type, ctx))
             /* A nested call can also settle an unlabelled part,
                as in id([id(false)]). Check either proposal against
                every alternative before refining the enclosing type. */
             |> Option.filter(~f=fits_all(resolve, ctx, offers));
           /* In id([id(3),true]) the first meet was Bool only while
              id(3) was open. Let statics check the list again. */
           if (Option.is_none(met)
               && List.exists(choices, ~f=((_, (_, ty))) =>
                    Typ.is_open(ty)
                  )) {
             Option.iter(find(id), ~f=((id, cell)) => set_waits(id, cell));
           };
           met;
         });
    let child = (part, original) =>
      Map.find(children, part) |> Option.value(~default=original);
    let refine = ((origin, (ctx, ty: Typ.t)) as given) =>
      switch (origin) {
      | InType
      | Supplied
      | PartOfUnknown
      | Expected => given
      | FromLiteral
      | Joined =>
        let ty =
          switch (Typ.strip_wrappers(ty).term) {
          | List(elem) => Typ.temp(List(child(Grammar.Element, elem)))
          | Prod(fields) =>
            Typ.temp(
              Prod(
                List.map2_exn(
                  TupleEntry.paths(fields), fields, ~f=(part, field) =>
                  TupleEntry.map(child(part), field)
                ),
              ),
            )
          /* Only list and tuple literals take their types from parts. */
          | _ => ty
          };
        (origin, (ctx, ty));
      };
    if (Map.is_empty(children)) {
      here;
    } else {
      let refined = List.map(here, ~f=refine);
      /* A failed branch meet has no shape to refine. Its alternatives
         at this same path can now agree, e.g. ((1,2),3) and (p,4). */
      let alternatives =
        List.filter_map(
          refined,
          ~f=
            fun
            | (FromLiteral, (_, ty)) => Some(ty)
            | (Joined | InType | Supplied | Expected | PartOfUnknown, _) =>
              None,
        );
      List.map(
        refined,
        ~f=
          fun
          | (Joined, (ctx, ty)) when Typ.is_unknown(ty) => (
              Joined,
              (
                ctx,
                Typ.meet_all(~empty=ty, ctx, alternatives)
                |> Option.value(~default=ty),
              ),
            )
          /* Only a failed meet needs the types of the other alternatives. */
          | given => given,
      );
    };
  };
  /* A use may be given what another one makes, `pair(id(1), true)`. That one is
     what its own arguments say, and an error if they do not agree with what is
     beside is that of the use around. So it is found before. */
  let visited = ref(Id.Map.empty);
  let rec give = (id: Id.t): unit =>
    if (Id.Map.mem(cells^, id) && !Id.Map.mem(visited^, id)) {
      visited := Id.Map.set(visited^, ~key=id, ~data=());
      let resolve = (outer, given) => {
        List.iter(opens(given), ~f=((other, _)) => give(other));
        replace_opens(known(~outer), given);
      };
      let ctx = Id.Map.find_exn(cells^, id).ctx;
      List.iter(
        at_path(id, resolve, ctx, Id.Map.find_multi(given_to, id))
        |> preferred,
        ~f=((origin, (ctx, given))) => {
          let given = resolve(ctx, given);
          switch (find(id), given.term) {
          /* The parts of a `?` are `?`. If the whole has just become
             known, wait for its parts before committing to a literal. */
          | (Some((id, cell)), _)
              when
                Poly.equal(origin, PartOfUnknown) && !Typ.is_unknown(given) =>
            set_waits(id, cell)
          | (Some((id, cell)), Unknown(Open(other, path)))
              when Option.is_some(find(other)) =>
            /* One that is not given anything is told below. */
            let is_untold =
              switch (find(other)) {
              | Some((_, { is: Free, waits, _ })) =>
                List.is_empty(path) && !waits
              | Some((_, { is: Bound(_) | Failed(_) | SameAs(_), _ }))
              | None => false
              };
            if (!is_untold) {
              set_waits(id, cell);
            };
          /* Every other type contributes to the meet of a live cell. */
          | (Some((id, { is: Free | Bound(_), _ } as cell)), _) =>
            switch (met(ctx, id, cell, given)) {
            | Ok((ty, _)) => set_state(id, cell, Bound(ty))
            /* As in tell, an incompatible expectation is discarded.
               Two expectations for a literal are not two arguments. */
            | Error(Clash(_)) when Poly.equal(origin, Expected) => ()
            | Error(answer) => set_state(id, cell, Failed(answer))
            }
          /* A failed or absent cell cannot take further evidence.
             find follows SameAs links before returning a cell. */
          | (Some((_, { is: Failed(_) | SameAs(_), _ })) | None, _) => ()
          };
        },
      );
    };
  List.iter(unknowns, ~f=({ id, _ }: unknown) => give(id));

  /* Then what is expected, and what a type that is given has a part of from
     what is given beside it. It is left aside where it does not agree with what
     is known. */
  let rec tell = (ctx: Ctx.t, id: Id.t, ty: Typ.t): unit => {
    let ty =
      switch (ty.term) {
      | Unknown(Open(other, [_, ..._] as path)) =>
        Option.value(known(~outer=ctx, other, path), ~default=ty)
      /* Any other type is what it says. */
      | _ => ty
      };
    switch (find(id)) {
    | None
    | Some((_, { is: Failed(_) | SameAs(_), _ })) => ()
    /* A given ? is already an answer. Uses of the result (including
       pattern variables) cannot specialize the argument it came from. */
    | Some((_, { is: Bound(given), _ })) when is_unsought(given) => ()
    | Some((id, { is: Free | Bound(_), _ } as cell)) =>
      switch (ty.term) {
      | Unknown(Open(other, [])) when Option.is_some(find(other)) =>
        unify(id, other)
      | Unknown(Open(other, _)) when Option.is_some(find(other)) =>
        set_told_later(id, cell)
      /* Any other type is what it says. */
      | _ =>
        switch (met(ctx, id, cell, ty)) {
        | Error(_) => ()
        | Ok((ty, parts)) =>
          /* A written ? inside an argument is already an answer,
             even in a list or tuple literal. A missing element type
             in [] is internal and can still take the expectation.
             In both cases pass on equations for open parts. */
          let supplied =
            List.exists(parts, ~f=((_, given: Typ.t, _)) =>
              switch (given.term) {
              | Unknown(Hole(_)) => true
              | _ => false
              }
            );
          if (!supplied) {
            set_state(id, cell, Bound(ty));
          };
          List.iter(parts, ~f=((ctx, part1, part2)) =>
            agree(ctx, part1, part2)
          );
        }
      }
    };
  }
  and unify = (id1, id2) =>
    switch (find(id1), find(id2)) {
    | (Some((id1, cell1)), Some((id2, cell2))) when !Id.equal(id1, id2) =>
      /* The outer of the two is kept, or else the first. */
      let ((id, cell), (other, cell_other)) =
        cell2.ctx.size < cell1.ctx.size
          ? ((id2, cell2), (id1, cell1)) : ((id1, cell1), (id2, cell2));
      let join = () => {
        set_state(other, cell_other, SameAs(id));
        set(
          id,
          {
            ...cell,
            waits: cell.waits || cell_other.waits,
            is_told_later: cell.is_told_later || cell_other.is_told_later,
          },
        );
      };
      switch (cell.is, cell_other.is) {
      | (Failed(_) | SameAs(_), _)
      | (_, Failed(_) | SameAs(_)) => ()
      | (Bound(ty), Free) => is_in(other, ty) ? () : join()
      | (Free, Free) => join()
      | (Free, Bound(ty)) =>
        if (!is_in(id, ty)) {
          join();
          tell(cell_other.ctx, id, ty);
        }
      /* Each was given its own. */
      | (Bound(ty), Bound(ty_other)) =>
        tell(cell_other.ctx, id, ty_other);
        tell(cell.ctx, other, ty);
      };
    | (_, _) => ()
    }
  /* Of two parts that are the same type, one is a `?`. */
  and agree = (ctx, part1: Typ.t, part2: Typ.t) =>
    switch (part1.term, part2.term) {
    | (Unknown(Open(id, [])), _) when Option.is_some(find(id)) =>
      tell(ctx, id, part2)
    | (_, Unknown(Open(id, []))) when Option.is_some(find(id)) =>
      tell(ctx, id, part1)
    /* Neither is an unknown of this definition. */
    | _ => ()
    };
  /* A join first learns what the values say together. In [None, ?,
     Some(3)] that is Option(Int). Only then can a sibling of type ?
     supply any remaining parts, before uses of the result tell them
     what is expected (as in a case on if b then u else None). */
  List.iter(comparisons, ~f=((fact, compared, hints)) =>
    switch (fact) {
    | Alike(ctx, entries) =>
      /* Once the uses have been given their arguments the siblings
         may disagree. Then none of them sets another use's type. */
      let met =
        List.map(entries, ~f=((_, ty)) =>
          replace_opens(known(~outer=ctx), ty)
        )
        |> Typ.meet_all(~empty=unknown_type, ctx);
      let compared =
        switch (met) {
        | None => []
        | Some(_) =>
          named := hints @ named^;
          compared;
        };
      let (unknown, known) =
        List.partition_tf(compared, ~f=((_, a, b)) =>
          is_unsought(a) || is_unsought(b)
        );
      List.iter(known, ~f=((ctx, a, b)) => agree(ctx, a, b));
      List.iter(
        unknown,
        ~f=((ctx, a, b)) => {
          let (given, ty) = is_unsought(a) ? (a, b) : (b, a);
          List.iter(opens(ty), ~f=((id, path)) =>
            switch (find(id)) {
            | Some((_, { is: Free, _ })) when List.is_empty(path) =>
              tell(ctx, id, given)
            /* A known part or projection already has its own source. */
            | Some(_)
            | None => ()
            }
          );
        },
      );
    | Fits({ source, _ }) =>
      List.iter(compared, ~f=((ctx, part1, part2)) =>
        if (!is_unsought(part1) && !is_unsought(part2)) {
          switch (source, part1.term) {
          | (Literal | Together, Unknown(Open(_, []))) => ()
          /* Only a literal's whole type is provisional here. */
          | (Literal | Together | Value, _) => agree(ctx, part1, part2)
          };
        }
      )
    }
  );

  /* A name is a hint only where the structure gave no answer.
     In particular Q(Int) and Q(Bool) can be the very same type. */
  let hint = ((ctx, x: Typ.t, y)) =>
    switch (x.term) {
    | Unknown(Open(id, [])) when !is_unsought(y) =>
      switch (find(id)) {
      | Some((_, { is: Free, _ })) => tell(ctx, id, y)
      | Some((_, { is: Bound(_) | Failed(_) | SameAs(_), _ }))
      | None => ()
      }
    /* Only a bare open unknown can take a hint directly. */
    | _ => ()
    };
  if (!List.is_empty(named^)
      && Id.Map.exists(cells^, ~f=cell => Poly.equal(cell.is, Free))) {
    List.iter(List.rev(named^), ~f=((ctx, a, b)) =>
      List.iter(
        ConstructorStaticsHelpers.shared_arguments(ctx, a, b), ~f=((x, y)) =>
        List.iter(parts(ctx, x, y), ~f=hint)
      )
    );
  };

  /* What [ty], of [ctx], is with the unknowns that are found in it. */
  let rec filled = (~within=[], ctx: Ctx.t, ty: Typ.t): Typ.t =>
    replace_opens(
      (id, path) =>
        switch (find(id)) {
        | None => None
        | Some((id, _)) =>
          /* What it is of itself is said nowhere else. */
          switch (
            List.mem(within, id, ~equal=Id.equal)
              ? None : known(~outer=ctx, id, path)
          ) {
          | Some(ty) => Some(filled(~within=[id, ...within], ctx, ty))
          | None => settle ? Some(unknown_type) : None
          }
        },
      ty,
    );
  /* [ty] with nothing in it that is looked for here. A name can have an argument
     that is in no part of the type. */
  let closed = (ty: Typ.t): Typ.t =>
    replace_opens(
      (id, _) => Option.map(find(id), ~f=_ => unknown_type),
      ty,
    );
  let is_waiting = ty =>
    List.exists(opens(ty), ~f=((id, _)) => Option.is_some(find(id)));
  List.map(unknowns, ~f=({ id, ctx }: unknown) =>
    switch (find(id)) {
    | None
    | Some((_, { is: SameAs(_), _ })) => Nothing
    /* An error shows its types. */
    | Some((_, { is: Failed(answer), ctx, _ })) =>
      switch (answer) {
      | Clash(ty1, ty2) =>
        Clash(closed(filled(ctx, ty1)), closed(filled(ctx, ty2)))
      | OutOfScope(ty) => OutOfScope(closed(filled(ctx, ty)))
      | Found(_)
      | Waits
      | Nothing
      | Endless => answer
      }
    | Some((_, { is: Free, waits, is_told_later, _ })) =>
      (waits || is_told_later) && !settle ? Waits : Nothing
    | Some((id, { is: Bound(ty), ctx: outer, waits, is_told_later })) =>
      let ty = filled(~within=[id], outer, ty);
      if (is_waiting(ty)
          || !settle
          && (waits || is_told_later && Typ.has_unknown(ty))) {
        Waits;
      } else {
        switch (taken_out(~inner=outer, ~outer=ctx, ty)) {
        | Some(ty) => Found(closed(ty))
        | None => OutOfScope(closed(ty))
        };
      };
    }
  );
};
