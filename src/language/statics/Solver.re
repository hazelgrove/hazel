open Util;

type unknown = {
  id: Id.t,
  ctx: Ctx.t,
};

/* The type of a tuple literal may still change when it is checked again.
   A list or a branch gives the meet of its parts, which may include one. */
type source =
  | Literal(Id.t)
  | Together
  | Value;

type fact =
  | Fits({
      ctx: Ctx.t,
      expected: Typ.t,
      given: Typ.t,
      source,
    })
  | Alike(Ctx.t, Typ.t, Typ.t);

type origin =
  | InType
  | Supplied
  | PartOfUnknown
  | Expected
  | Joined
  | FromLiteral(Id.t);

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
    let f_typ = (continue, ty: Typ.t) => {
      switch (ty.term) {
      | Unknown(Open(id, path)) => found := [(id, path), ...found^]
      /* Any other form has them in its parts. */
      | _ => ()
      };
      continue(ty);
    };
    ignore(Typ.map_term(~f_typ, ty): Typ.t);
    List.rev(found^);
  };

/* [ty] with [f] of the unknowns in it, where that is some type, also in the
   arguments of the names that its parts are called by. */
let replace_opens =
    (f: (Id.t, list(Grammar.type_part)) => option(Typ.t), ty: Typ.t): Typ.t => {
  let rec go = (ty: Typ.t): Typ.t =>
    !Typ.is_open(ty)
      ? ty
      : Typ.map_term(
          ~f_typ=
            (continue, ty: Typ.t) =>
              switch (ty.term) {
              | Unknown(Open(id, path)) =>
                Option.value(f(id, path), ~default=ty)
              /* Any other form has them in its parts. */
              | _ => continue(Typ.map_names(~f=go, ty))
              },
          ty,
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
    | Entry(i, n) =>
      switch (MatchedTyp.head(ctx, ty).term) {
      | Prod(entries) when List.length(entries) == n =>
        List.map(
          entries,
          ~f=
            fun
            | Unlabeled(ty) => Some(ty)
            | Labeled(_) => None,
        )
        |> Option.all
        |> Option.bind(~f=List.nth(_, i))
      /* It has not these entries. */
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
  | xs =>
    List.exists(xs, ~f=x => Ctx.is_abstract(inner, x) || !is_bound(inner, x))
      ? None : Some(Typ.leave_scope(~inner, ~outer, ty))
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
     has only the part, and what that is should not wait for another walk. */
  let known = (id: Id.t, path): option(Typ.t) =>
    switch (find(id)) {
    | Some((_, { is: Bound(ty), ctx, _ })) =>
      List.fold(path, ~init=Some(ty), ~f=(ty, part) =>
        Option.bind(ty, ~f=part_of(ctx, _, part))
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
  /* An unknown is [ty], of [ctx]: what it already is met with that, or the
     answer why it is not. */
  let met = (ctx: Ctx.t, id: Id.t, cell: cell, ty: Typ.t) =>
    switch (taken_out(~inner=ctx, ~outer=cell.ctx, ty)) {
    | None => Error(OutOfScope(ty))
    | Some(ty) when is_in(id, ty) => Error(Endless)
    | Some(ty) =>
      switch (cell.is) {
      | Bound(before) =>
        switch (Typ.meet_parts(cell.ctx, before, ty)) {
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
  let parts = (ctx, ty1, ty2) =>
    Typ.is_open(ty1) || Typ.is_open(ty2)
      ? Option.value_map(Typ.meet_parts(ctx, ty1, ty2), ~default=[], ~f=snd)
      : [];
  /* The two passes below ask for the same parts. Compare the types
     once, preserving the order of facts for both passes. */
  let facts =
    List.map(
      facts,
      ~f=fact => {
        let compared =
          switch (fact) {
          | Fits({ ctx, expected, given, _ }) => parts(ctx, expected, given)
          | Alike(ctx, a, b) => parts(ctx, a, b)
          };
        (fact, compared);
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
        (id, (Expected, (ctx, expected))),
      ]
    | _ => []
    };
  /* Keep each literal's own type until all the facts are in. Its
     labels cannot settle another literal. */
  let given_to =
    List.concat_map(
      facts,
      ~f=
        fun
        | (Alike(_), compared) =>
          List.concat_map(compared, ~f=((ctx, a, b)) =>
            labels(ctx, a, b) @ labels(ctx, b, a)
          )
        | (Fits({ ctx, expected, source, _ }), compared) => {
            let direct = Typ.is_unknown(MatchedTyp.head(ctx, expected));
            List.concat_map(
              compared,
              ~f=((ctx, expected: Typ.t, given: Typ.t)) => {
                let offer = (id, origin, ty) => (id, (origin, (ctx, ty)));
                switch (expected.term) {
                /* The tuple's entries have their own facts. Counting them
                   again here would lose which ones were literals. */
                | Unknown(Open(id, [])) =>
                  switch (source) {
                  | Literal(_) when !direct => []
                  | Literal(site) => [offer(id, FromLiteral(site), given)]
                  | Together => [offer(id, Joined, given)]
                  | Value => [offer(id, direct ? Supplied : InType, given)]
                  }
                /* A type among the elements can say more than the meet of the
                   elements as written. Only a list has just that one part. */
                | Unknown(Open(id, [Element, ..._] as path))
                    when
                      Poly.equal(source, Value)
                      && List.for_all(path, ~f=p =>
                           Poly.equal(p, Grammar.Element)
                         )
                      && (
                        Typ.is_unknown(given)
                        && Typ.is_open(given)
                        || Option.is_some(
                             LabeledTupleStaticsHelpers.labels_of_ana(
                               ctx,
                               given,
                             ),
                           )
                      ) =>
                  let list =
                    List.fold(path, ~init=given, ~f=(ty, _) =>
                      Typ.temp(List(ty))
                    );
                  [offer(id, Supplied, list)];
                | _ =>
                  switch (labels(ctx, expected, given), given.term) {
                  | ([_, ..._] as offers, _) => offers
                  /* A type that has it is expected of an expression of unknown type. */
                  | ([], Unknown(_)) =>
                    List.filter_map(opens(expected), ~f=((id, path)) =>
                      List.is_empty(path)
                        ? Some(offer(id, PartOfUnknown, given)) : None
                    )
                  | _ => []
                  }
                };
              },
            );
          },
    )
    |> Id.Map.of_alist_multi;
  let preferred = givens => {
    let of_kind = f => List.filter(givens, ~f=((origin, _)) => f(origin));
    let types =
      of_kind(
        fun
        | Supplied
        | InType
        | PartOfUnknown => true
        | _ => false,
      );
    let joined = of_kind(Poly.equal(Joined));
    let expected = of_kind(Poly.equal(Expected));
    let singleton = ((_, (ctx, ty))) =>
      Option.is_some(LabeledTupleStaticsHelpers.sole_labeled_field(ctx, ty));
    let in_type = of_kind(Poly.equal(InType));
    /* Where a field is expected, even a variable may be its value.
       The next walk will say whether it is lifted. */
    if (List.exists(in_type, ~f=singleton)) {
      in_type;
    } else if (List.is_empty(in_type) && List.exists(expected, ~f=singleton)) {
      expected;
    } else if (!List.is_empty(types)) {
      let single = List.filter(types, ~f=singleton);
      if (List.is_empty(in_type) && !List.is_empty(single)) {
        single;
      } else if (!List.is_empty(joined)
                 && !
                      List.exists(givens, ~f=((_, (ctx, ty))) =>
                        LabeledTupleStaticsHelpers.asks_for_labels(ctx, ty)
                      )) {
        /* No tuple to read again. Keep ordinary conflicts between
           arguments, as in pair([1], booleans), at the use. */
        givens;
      } else {
        types;
      };
    } else if (!List.is_empty(expected)) {
      expected;
    } else if (List.exists(joined, ~f=((_, (_, ty))) => Typ.is_unknown(ty))) {
      /* An unsuccessful meet has its own mark on the list or branches. */
      joined;
    } else {
      /* A successful meet of literals is still from literals. */
      givens;
    };
  };
  /* A use may be given what another one makes, `pair(id(1), true)`. That one is
     what its own arguments say, and an error if they do not agree with what is
     beside is that of the use around. So it is found before. */
  let visited = ref(Id.Map.empty);
  let rec give = (id: Id.t): unit =>
    if (Id.Map.mem(cells^, id) && !Id.Map.mem(visited^, id)) {
      visited := Id.Map.set(visited^, ~key=id, ~data=());
      List.iter(
        preferred(Id.Map.find_multi(given_to, id)),
        ~f=((origin, (ctx, given))) => {
          List.iter(opens(given), ~f=((other, _)) => give(other));
          let given = replace_opens(known, given);
          switch (find(id), given.term) {
          /* The parts of a `?` are `?`. What else is found to be given says what
             its parts are in the next walk. */
          | _
              when
                Poly.equal(origin, PartOfUnknown) && !Typ.is_unknown(given) =>
            ()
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
          | (Some((id, { is: Free | Bound(_), _ } as cell)), _) =>
            switch (met(ctx, id, cell, given)) {
            | Ok((ty, _)) => set_state(id, cell, Bound(ty))
            | Error(answer) => set_state(id, cell, Failed(answer))
            }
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
        Option.value(known(other, path), ~default=ty)
      /* Any other type is what it says. */
      | _ => ty
      };
    switch (find(id)) {
    | None
    | Some((_, { is: Failed(_) | SameAs(_), _ })) => ()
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
          set_state(id, cell, Bound(ty));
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
  List.iter(facts, ~f=((fact, compared)) => {
    List.iter(compared, ~f=((ctx, part1, part2)) =>
      if (!is_unsought(part1) && !is_unsought(part2)) {
        switch (fact, part1.term) {
        | (
            Fits({ source: Literal(_) | Together, _ }),
            Unknown(Open(_, [])),
          ) =>
          ()
        | _ => agree(ctx, part1, part2)
        };
      }
    )
  });

  /* A parameter unused in the body of a type function is invisible
     to structural comparison. A name beside it may still supply the
     argument. Only ask about parameters left free by the comparison. */
  let named = (ctx, ty, other) =>
    if (Typ.is_open(ty) && !Typ.is_open(other)) {
      let (head, args) = Typ.head_and_args(ty);
      Option.iter(
        Typ.var_of(head),
        ~f=owner => {
          let args = List.concat_map(args, ~f=TypDeferral.slots);
          List.iteri(args, ~f=(i, arg) =>
            switch (arg.term) {
            | Unknown(Open(id, [])) =>
              switch (find(id)) {
              | Some((_, { is: Free, _ })) =>
                Option.iter(
                  part_of(ctx, other, Argument(owner, i)),
                  ~f=tell(ctx, id),
                )
              | _ => ()
              }
            | _ => ()
            }
          );
        },
      );
    };
  List.iter(
    facts,
    ~f=
      fun
      | (Alike(ctx, a, b), _) => {
          named(ctx, a, b);
          named(ctx, b, a);
        }
      | _ => (),
  );
  /* What [ty] is with the unknowns that are found in it. */
  let rec filled = (~within=[], ty: Typ.t): Typ.t =>
    replace_opens(
      (id, path) =>
        switch (find(id)) {
        | None => None
        | Some((id, _)) =>
          /* What it is of itself is said nowhere else. */
          switch (
            List.mem(within, id, ~equal=Id.equal) ? None : known(id, path)
          ) {
          | Some(ty) => Some(filled(~within=[id, ...within], ty))
          | None => settle ? Some(unknown_type) : None
          }
        },
      ty,
    );
  let is_waiting = ty =>
    List.exists(opens(ty), ~f=((id, _)) => Option.is_some(find(id)));
  List.map(unknowns, ~f=({ id, ctx }: unknown) =>
    switch (find(id)) {
    | None
    | Some((_, { is: SameAs(_), _ })) => Nothing
    | Some((_, { is: Failed(answer), _ })) => answer
    | Some((_, { is: Free, waits, is_told_later, _ })) =>
      (waits || is_told_later) && !settle ? Waits : Nothing
    | Some((id, { is: Bound(ty), ctx: outer, waits, is_told_later })) =>
      let ty = filled(~within=[id], ty);
      if (is_waiting(ty)
          || !settle
          && (waits || is_told_later && Typ.has_unknown(ty))) {
        Waits;
      } else {
        switch (taken_out(~inner=outer, ~outer=ctx, ty)) {
        | Some(ty) =>
          /* A name can have an argument that is in no part of the type. */
          Found(
            replace_opens(
              (id, _) => Option.map(find(id), ~f=_ => unknown_type),
              ty,
            ),
          )
        | None => OutOfScope(ty)
        };
      };
    }
  );
};
