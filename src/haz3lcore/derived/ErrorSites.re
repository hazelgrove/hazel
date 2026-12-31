open Language;

/* The witness belongs to the whole form. For static coverage, point to
   the pattern, or the case keyword when no single row is responsible.
   A runtime failure has a value instead and stays on its application. */
let coverage_site = (~info_map: Statics.Map.t, id: Id.t) =>
  switch (Statics.Map.lookup(id, info_map)) {
  | Some(info) =>
    switch (Mark.highest(Info.marks_of(info)), Info.any_of(info)) {
    | (Some(InexhaustiveMatch(_, Pat(_))), Some(term)) =>
      switch (term) {
      | Exp({ term: Fun(p, _, _, _) | Let(p, _, _), _ }) =>
        `Binder(Pat.rep_id(p))
      | Mod(item) =>
        Mod.binder(item)
        |> Option.value_map(~default=`Whole, ~f=p => `Binder(Pat.rep_id(p)))
      | Exp({ term: Match(_), _ }) => `Header
      | _ => `Whole
      }
    | _ => `Whole
    }
  | None => `Whole
  };

let case_header = (~info_map, ~measured: Measured.t, id) =>
  switch (coverage_site(~info_map, id)) {
  | `Header =>
    Id.Map.find(measured.tiles, id)
    |> Option.bind(~f=shards => List.Assoc.find(shards, 0, ~equal=Int.equal))
  | `Whole
  | `Binder(_) => None
  };

/* ERRORSITES.re — where the editor shows what statics marked.

   The mark belongs to the term at fault. An implicit type abstraction
   can be hidden even when its body is visible, as for a failed cast of
   a polymorphic function. Draw its mark on the body, before falling back
   to the enclosing projector for syntax folded away altogether.

   Parentheses
   around a tuple are drawn as part of it, and a projection's label is drawn by
   its projection (`.b` as one postfix operator). */
let located =
    (
      ~coverage=false,
      ~info_map: Statics.Map.t,
      ~measured: Measured.t,
      id: Id.t,
    )
    : option(Id.t) => {
  let is_measured = id =>
    Option.is_some(Measured.find_opt_by_id(id, measured));
  let rec on_body = e => {
    open Util.OptUtil.Syntax;
    let* body = ImplicitQuantification.split_implicit_typfun(e);
    List.find_map(Exp.value_path(body), ~f=v =>
      is_measured(Exp.rep_id(v)) ? Some(Exp.rep_id(v)) : on_body(v)
    );
  };
  if (is_measured(id)) {
    if (!coverage) {
      Some(id);
    } else {
      switch (coverage_site(~info_map, id)) {
      | `Binder(p) when is_measured(p) => Some(p)
      | _ => Some(id)
      };
    };
  } else {
    let body =
      Option.bind(Statics.Map.lookup_exp(id, info_map), ~f=info =>
        on_body(info.user_term)
      );
    switch (body) {
    | Some(_) as site => site
    | None =>
      List.find(Statics.Map.ancestors_of(id, info_map), ~f=is_measured)
    };
  };
};

/* The parentheses directly around the tuple or tuple type `id`, which are
   part of its syntax as the user sees it, so are drawn as part of its mark. */
let enclosing_parens = (~info_map: Statics.Map.t, id: Id.t): option(Id.t) =>
  switch (Statics.Map.ancestors_of(id, info_map)) {
  | [parent, ..._] =>
    switch (Statics.Map.lookup(parent, info_map)) {
    | Some(
        InfoExp({
          user_term: { term: Parens({ term: Tuple(_), _ } as tuple), _ },
          _,
        }),
      )
        when Id.equal(Exp.rep_id(tuple), id) =>
      Some(parent)
    | Some(
        InfoPat({
          user_term: { term: Parens({ term: Tuple(_), _ } as tuple), _ },
          _,
        }),
      )
        when Id.equal(Pat.rep_id(tuple), id) =>
      Some(parent)
    | Some(
        InfoTyp({
          user_term: { term: Parens({ term: Prod(_), _ } as tuple), _ },
          _,
        }),
      )
        when Id.equal(Typ.rep_id(tuple), id) =>
      Some(parent)
    | Some(
        InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoDrv(_) | InfoTPat(_) |
        InfoMod(_) |
        InfoSig(_) |
        InfoHyp(_) |
        InfoMPat(_) |
        InfoLabel(_) |
        Secondary(_),
      )
    | None => None
    }
  | [] => None
  };

let is_projection_label = (id: Id.t, label: Label.t): bool =>
  Id.equal(Label.rep_id(label), id)
  || (
    switch (label.term) {
    | MultiHole(tms) =>
      List.exists(tms, ~f=tm => Id.equal(Any.rep_id(tm), id))
    | Label(_)
    | Invalid(_)
    | EmptyHole
    | ExplicitNonlabel => false
    }
  );

/* The projection directly around the label `id`: a projection's dot and label
   are drawn together as one postfix operator, so a mark on the label (or on a
   term standing where a label belongs, inside a MultiHole label) is drawn by
   its enclosing projection. */
let enclosing_projection = (~info_map: Statics.Map.t, id: Id.t): option(Id.t) => {
  let projection_at = parent =>
    switch (Statics.Map.lookup(parent, info_map)) {
    | Some(
        InfoExp({ user_term: { term: Dot(_, label), _ }, _ }) |
        InfoTyp({
          user_term:
            {
              term: ProdProjection(_, label) | Path(Select(_, _, label)),
              _,
            },
          _,
        }),
      )
        when is_projection_label(id, label) =>
      Some(parent)
    | Some(
        InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoDrv(_) | InfoTPat(_) |
        InfoMod(_) |
        InfoSig(_) |
        InfoHyp(_) |
        InfoMPat(_) |
        InfoLabel(_) |
        Secondary(_),
      )
    | None => None
    };
  switch (Statics.Map.ancestors_of(id, info_map)) {
  | [parent, ...rest] =>
    switch (projection_at(parent)) {
    | Some(_) as found => found
    | None =>
      /* A MultiHole label shares its ids with its child terms, so their
         ancestors begin with the MultiHole id before the enclosing Dot. */
      switch (rest) {
      | [grandparent, ..._] => projection_at(grandparent)
      | [] => None
      }
    }
  | [] => None
  };
};

/* The terms whose syntax draws the marks on `ids`, each once. */
let drawn =
    (
      ~coverage=true,
      ~info_map: Statics.Map.t,
      ~measured: Measured.t,
      ids: list(Id.t),
    )
    : list(Id.t) =>
  List.concat_map(ids, ~f=id =>
    switch (located(~coverage, ~info_map, ~measured, id)) {
    | Some(shown) when Id.equal(shown, id) =>
      switch (enclosing_projection(~info_map, id)) {
      | Some(proj)
          when Option.is_some(Measured.find_opt_by_id(proj, measured)) => [
          proj,
        ]
      | Some(_)
      | None => [shown] @ Option.to_list(enclosing_parens(~info_map, id))
      }
    | Some(shown) => [shown]
    | None => []
    }
  )
  |> List.dedup_and_sort(~compare=Id.compare);
