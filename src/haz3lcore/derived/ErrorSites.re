open Language;

/* ERRORSITES.re — where the editor shows what statics marked.

   The mark belongs to the term at fault. An implicit type abstraction
   can be hidden even when its body is visible, as for a failed cast of
   a polymorphic function. Draw its mark on the body, before falling back
   to the enclosing projector for syntax folded away altogether.

   A mark is drawn on more, or on another term, in two cases: the parentheses
   around a tuple are drawn as part of it, and a projection's label is drawn by
   its projection (`.b` as one postfix operator). */
let visible = (measured, id) =>
  TypingWork.incremental()
    ? Measured.has_id(id, measured)
    : Option.is_some(Measured.find_opt_by_id(id, measured));

let located_by = (~info_map, ~is_measured, id) => {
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
      Option.bind(Statics.Map.lookup(id, info_map), ~f=info =>
        Info.find_ancestor(~f=is_measured, info)
      )
    };
  };
};

let located = (~info_map, ~measured, id) =>
  located_by(~info_map, ~is_measured=visible(measured), id);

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
    | Some(InfoTyp({ user_term, _ })) =>
      switch (Typ.written_term(user_term)) {
      | Parens(tuple) when Id.equal(Typ.rep_id(tuple), id) =>
        switch (Typ.written_tuple(tuple)) {
        | Entries(_) => Some(parent)
        | MayBeTuple
        | NoTuple => None
        }
      /* Only the immediate enclosing parentheses can own this tuple. */
      | _ => None
      }
    | Some(
        InfoExp(_) | InfoPat(_) | InfoDrv(_) | InfoTPat(_) | InfoMod(_) |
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
    Statics.Map.lookup(parent, info_map)
    |> Option.bind(~f=Info.projection_label)
    |> Option.exists(~f=is_projection_label(id));
  /* A MultiHole label can put its id before the enclosing dot.
     Neither case needs the rest of the path to the root. */
  Option.bind(
    Statics.Map.lookup(id, info_map),
    ~f=Info.find_ancestor(~within=2, ~f=projection_at),
  );
};

/* The terms whose syntax draws the marks on `ids`, each once. */
let sites = (~info_map, ~is_measured, ids) =>
  List.concat_map(ids, ~f=id =>
    switch (located_by(~info_map, ~is_measured, id)) {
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

/* A key can leave the previous warnings on screen. Keep the sites,
   never their coordinates. A fold or deletion can hide any id that
   was consulted, even the projection around a still visible label.
   Recheck both visible and hidden ids on the next frame. */
let drawn = {
  let cache = Util.PhysMemo.create();
  (~info_map, ~measured, ids) => {
    let shown = visible(measured);
    if (List.is_empty(ids) || !TypingWork.incremental()) {
      sites(~info_map, ~is_measured=shown, ids);
    } else {
      let slot =
        Util.PhysMemo.find_or_add(cache, ids, ~compute=() => ref(None));
      switch (slot^) {
      | Some((map, needed, result))
          when
            phys_equal(map, info_map)
            && List.for_all(needed, ~f=((id, was)) =>
                 Bool.equal(shown(id), was)
               ) => result
      | _ =>
        let needed = ref([]);
        let is_measured = id => {
          let found = shown(id);
          needed := [(id, found), ...needed^];
          found;
        };
        let result = sites(~info_map, ~is_measured, ids);
        slot := Some((info_map, needed^, result));
        result;
      };
    };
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
