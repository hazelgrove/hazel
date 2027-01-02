open Language;

/* ERRORSITES.re — where the editor shows what statics marked.

   The mark belongs to the term at fault. An implicit type abstraction
   can be hidden even when its body is visible, as for a failed cast of
   a polymorphic function. Draw its mark on the body, before falling back
   to the enclosing projector for syntax folded away altogether.

   A mark is drawn on more, or on another term, in two cases: the parentheses
   around a tuple are drawn as part of it, and a projection's label is drawn by
   its projection (`.b` as one postfix operator). */
let locate = (~info_map, ~is_measured, id) => {
  let rec on_body = e => {
    open Util.OptUtil.Syntax;
    let* body = ImplicitQuantification.split_implicit_typfun(e);
    List.find_map(Exp.value_path(body), ~f=v =>
      is_measured(Exp.rep_id(v)) ? Some(Exp.rep_id(v)) : on_body(v)
    );
  };
  if (is_measured(id)) {
    Some(id);
  } else {
    let body =
      Option.bind(Statics.Map.lookup_exp(id, info_map), ~f=info =>
        on_body(info.user_term)
      );
    switch (body) {
    | Some(_) as site => site
    | None =>
      Option.bind(
        Statics.Map.lookup(id, info_map),
        ~f=Info.find_ancestor(~f=is_measured),
      )
    };
  };
};

let located = (~info_map, ~measured, id) =>
  locate(~info_map, ~is_measured=Measured.has_id(measured), id);

/* The parentheses directly around the tuple or tuple type `id`, which are
   part of its syntax as the user sees it, so are drawn as part of its mark. */
let enclosing_parens = (~info_map: Statics.Map.t, id: Id.t): option(Id.t) =>
  switch (
    Option.bind(Statics.Map.lookup(id, info_map), ~f=Info.parent_id_of)
  ) {
  | Some(parent) =>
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
  | None => None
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
  switch (
    Option.value_map(
      Statics.Map.lookup(id, info_map),
      ~default=[],
      ~f=Info.first_ancestors(~n=2),
    )
  ) {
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
let sites = (~info_map, ~is_measured, ids) =>
  List.concat_map(ids, ~f=id =>
    switch (locate(~info_map, ~is_measured, id)) {
    | Some(shown) when Id.equal(shown, id) =>
      switch (enclosing_projection(~info_map, id)) {
      | Some(proj) when is_measured(proj) => [proj]
      | Some(_)
      | None => [shown] @ Option.to_list(enclosing_parens(~info_map, id))
      }
    | Some(shown) => [shown]
    | None => []
    }
  )
  |> List.dedup_and_sort(~compare=Id.compare);

/* A key can hide an id inside a fold, expose an implicit body or
   reveal a projection. The answers to these exact membership questions
   are the only layout inputs to sites. Never retain the layout itself. */
let drawings = Util.PhysMemo.create();
let drawn = (~info_map, ~measured, ids) =>
  switch (ids) {
  | [] => []
  | _ =>
    let slot =
      Util.PhysMemo.find_or_add(drawings, ids, ~compute=() => ref(None));
    switch (slot^) {
    | Some((info, questions, shown))
        when
          phys_equal(info, info_map)
          && List.for_all(questions, ~f=((id, answer)) =>
               Bool.equal(Measured.has_id(measured, id), answer)
             ) => shown
    | _ =>
      let questions = ref([]);
      let is_measured = id => {
        let answer = Measured.has_id(measured, id);
        questions := [(id, answer), ...questions^];
        answer;
      };
      let shown = sites(~info_map, ~is_measured, ids);
      slot := Some((info_map, questions^, shown));
      shown;
    };
  };

/* The marks on `ids` that the projector `id` folds away: shown at it, but
   on syntax it hides. */
let folded_into =
    (~info_map: Statics.Map.t, ~measured: Measured.t, id: Id.t, ids)
    : list(Id.t) =>
  List.filter(ids, ~f=error =>
    !Id.equal(error, id)
    && Option.equal(
         Id.equal,
         located(~info_map, ~measured, error),
         Some(id),
       )
  );
