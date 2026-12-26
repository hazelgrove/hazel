open Util;

type unknown = {
  id: Id.t,
  ctx: Ctx.t,
};

type fact =
  | Fits({
      ctx: Ctx.t,
      expected: Typ.t,
      given: Typ.t,
    })
  | Alike(Ctx.t, Typ.t, Typ.t);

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
  /* It is also compared with a part of an unknown. */
  waits: bool,
}
and state =
  | Free
  | Bound(Typ.t)
  | Failed(answer)
  | SameAs(Id.t);

/* The unknowns, or parts of them, that are in [ty]. */
let opens = (ty: Typ.t): list((Id.t, list(string))) =>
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

let replace_opens =
    (f: (Id.t, list(string)) => option(Typ.t), ty: Typ.t): Typ.t =>
  !Typ.is_open(ty)
    ? ty
    : Typ.map_term(
        ~f_typ=
          (continue, ty: Typ.t) =>
            switch (ty.term) {
            | Unknown(Open(id, path)) =>
              Option.value(f(id, path), ~default=ty)
            /* Any other form has them in its parts. */
            | _ => continue(ty)
            },
        ty,
      );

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
  /* An unknown is [ty], of [ctx]. What does not agree with what is known is an
     answer of its own where it [counts], and left aside where not. */
  let rec bind = (~counts: bool, ctx: Ctx.t, id: Id.t, ty: Typ.t): unit =>
    switch (find(id)) {
    | None
    | Some((_, { is: Failed(_) | SameAs(_), _ })) => ()
    | Some((id, { is: (Free | Bound(_)) as is, _ } as cell)) =>
      let fail = answer =>
        if (counts) {
          set(
            id,
            {
              ...cell,
              is: Failed(answer),
            },
          );
        };
      switch (ty.term) {
      | Unknown(Open(other, [])) when Option.is_some(find(other)) =>
        unify(~counts, id, other)
      | Unknown(Open(other, _)) when Option.is_some(find(other)) =>
        set(
          id,
          {
            ...cell,
            waits: true,
          },
        )
      /* Any other type is what it says. */
      | _ =>
        switch (taken_out(~inner=ctx, ~outer=cell.ctx, ty)) {
        | None => fail(OutOfScope(ty))
        | Some(ty) when is_in(id, ty) => fail(Endless)
        | Some(ty) =>
          switch (is) {
          | Bound(before) =>
            switch (Typ.meet_parts(cell.ctx, before, ty)) {
            | None => fail(Clash(before, ty))
            | Some((met, parts)) =>
              set(
                id,
                {
                  ...cell,
                  is: Bound(met),
                },
              );
              List.iter(parts, ~f=((ctx, part1, part2)) =>
                agree(~counts, ctx, part1, part2)
              );
            }
          | Free
          | Failed(_)
          | SameAs(_) =>
            set(
              id,
              {
                ...cell,
                is: Bound(ty),
              },
            )
          }
        }
      };
    }
  and unify = (~counts, id1, id2) =>
    switch (find(id1), find(id2)) {
    | (Some((id1, cell1)), Some((id2, cell2))) when !Id.equal(id1, id2) =>
      /* The outer of the two is kept, or else the first. */
      let ((id, cell), (other, cell_other)) =
        cell2.ctx.size < cell1.ctx.size
          ? ((id2, cell2), (id1, cell1)) : ((id1, cell1), (id2, cell2));
      let join = () => {
        set(
          other,
          {
            ...cell_other,
            is: SameAs(id),
          },
        );
        set(
          id,
          {
            ...cell,
            waits: cell.waits || cell_other.waits,
          },
        );
      };
      switch (cell.is, cell_other.is) {
      | (Failed(_) | SameAs(_), _)
      | (_, Failed(_) | SameAs(_)) => ()
      | (Bound(ty), Free) when is_in(other, ty) =>
        counts
          ? set(
              id,
              {
                ...cell,
                is: Failed(Endless),
              },
            )
          : ()
      | (_, Free) => join()
      | (_, Bound(ty)) =>
        join();
        bind(~counts, cell_other.ctx, id, ty);
      };
    | (_, _) => ()
    }
  /* Of two parts that are the same type, one is a `?`. */
  and agree = (~counts, ctx, part1: Typ.t, part2: Typ.t) =>
    switch (part1.term, part2.term) {
    | (Unknown(Open(id, [])), _) when Option.is_some(find(id)) =>
      bind(~counts, ctx, id, part2)
    | (_, Unknown(Open(id, []))) when Option.is_some(find(id)) =>
      bind(~counts, ctx, id, part1)
    /* Neither is an unknown of this definition. */
    | _ => ()
    };

  let unknown_type = Unknown(Internal) |> Typ.temp;
  let is_unsought = (ty: Typ.t) => Typ.is_unknown(ty) && !Typ.is_open(ty);
  let parts = (ctx, ty1, ty2) =>
    Typ.is_open(ty1) || Typ.is_open(ty2)
      ? Option.value_map(Typ.meet_parts(ctx, ty1, ty2), ~default=[], ~f=snd)
      : [];
  /* First what is given. */
  List.iter(
    facts,
    ~f=
      fun
      | Fits({ ctx, expected, given }) =>
        List.iter(
          parts(ctx, expected, given), ~f=((ctx, expected: Typ.t, given)) =>
          switch (expected.term) {
          | Unknown(Open(id, [])) => bind(~counts=true, ctx, id, given)
          /* What is expected of an expression of unknown type is unknown. */
          | _ when is_unsought(given) =>
            List.iter(opens(expected), ~f=((id, path)) =>
              if (List.is_empty(path)) {
                bind(~counts=true, ctx, id, unknown_type);
              }
            )
          /* An unknown that is given to a known type is told of it below. */
          | _ => ()
          }
        )
      | Alike(_) => (),
  );
  /* Then what is expected. */
  List.iter(
    facts,
    ~f=fact => {
      let (ctx, ty1, ty2) =
        switch (fact) {
        | Fits({ ctx, expected, given }) => (ctx, expected, given)
        | Alike(ctx, ty1, ty2) => (ctx, ty1, ty2)
        };
      List.iter(parts(ctx, ty1, ty2), ~f=((ctx, part1, part2)) =>
        if (!is_unsought(part1) && !is_unsought(part2)) {
          agree(~counts=false, ctx, part1, part2);
        }
      );
    },
  );

  /* What [ty] is with the unknowns that are found in it. */
  let rec filled = (ty: Typ.t): Typ.t =>
    replace_opens(
      (id, path) =>
        switch (find(id)) {
        | None => None
        | Some((_, { is: Bound(ty), _ })) when List.is_empty(path) =>
          Some(filled(ty))
        | Some(_) => settle ? Some(unknown_type) : None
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
    | Some((_, { is: Free, waits, _ })) => waits && !settle ? Waits : Nothing
    | Some((_, { is: Bound(ty), ctx: outer, waits })) =>
      let ty = filled(ty);
      if (is_waiting(ty) || waits && !settle && Typ.has_unknown(ty)) {
        Waits;
      } else {
        switch (taken_out(~inner=outer, ~outer=ctx, ty)) {
        | Some(ty) => Found(ty)
        | None => OutOfScope(ty)
        };
      };
    }
  );
};
