open Language;

/* ERRORSITES.re — where the editor shows what statics marked.

   Statics marks the term where an error arises. The editor shows the mark
   there, with three exceptions: syntax a projector folds away has no position
   of its own, the parentheses around a tuple are drawn as part of it, and a
   projection's label is drawn by its enclosing projection (`.b` as one postfix
   operator). */

/* `id`, or failing that its nearest ancestor with a position: the projector
   that folds it away. None if neither it nor any ancestor has one, as for a
   term in another editor's part of a spliced statics map. */
let located =
    (~info_map: Statics.Map.t, ~measured: Measured.t, id: Id.t): option(Id.t) => {
  let is_measured = id =>
    Option.is_some(Measured.find_opt_by_id(id, measured));
  is_measured(id)
    ? Some(id)
    : List.find(Statics.Map.ancestors_of(id, info_map), ~f=is_measured);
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
        InfoTyp({ user_term: { term: ProdProjection(_, label), _ }, _ }),
      )
        when is_projection_label(id, label) =>
      Some(parent)
    | Some(
        InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoDrv(_) | InfoTPat(_) |
        InfoMod(_) |
        InfoSig(_) |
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
    (~info_map: Statics.Map.t, ~measured: Measured.t, ids: list(Id.t))
    : list(Id.t) =>
  List.concat_map(ids, ~f=id =>
    switch (located(~info_map, ~measured, id)) {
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
