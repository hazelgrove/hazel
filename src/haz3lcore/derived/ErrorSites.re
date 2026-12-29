open Language;

/* ERRORSITES.re — where the editor shows what statics marked.

   The mark belongs to the term at fault. An implicit type abstraction
   can be hidden even when its body is visible, as for a failed cast of
   a polymorphic function. Draw its mark on the body, before falling back
   to the enclosing projector for syntax folded away altogether. */
let located =
    (~info_map: Statics.Map.t, ~measured: Measured.t, id: Id.t): option(Id.t) => {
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
    Some(id);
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
        InfoMPat(_) |
        InfoLabel(_) |
        Secondary(_),
      )
    | None => None
    }
  | [] => None
  };

/* The terms whose syntax draws the marks on `ids`, each once. */
let drawn =
    (~info_map: Statics.Map.t, ~measured: Measured.t, ids: list(Id.t))
    : list(Id.t) =>
  List.concat_map(ids, ~f=id =>
    switch (located(~info_map, ~measured, id)) {
    | Some(shown) when Id.equal(shown, id) =>
      [shown] @ Option.to_list(enclosing_parens(~info_map, id))
    | Some(shown) => [shown]
    | None => []
    }
  )
  |> List.dedup_and_sort(~compare=Id.compare);
