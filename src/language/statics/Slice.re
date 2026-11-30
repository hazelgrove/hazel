// Public surface of the slicing calculus.

exception Focus_not_found(Id.t);
exception Wrong_focus_sort;
exception Incompatible_query(Typ.t);

let gap = Typ.gap;
let is_gap = Typ.is_gap;

type result = {
  omitted: Id.Set.t,
  gamma: Ctx.t,
  psi: Typ.t,
  ana: Typ.t,
};

type direction = [
  | `Syn
  | `Ana
];

let nothing = (~psi=gap, ~ana=gap, ()): result => {
  omitted: Id.Set.empty,
  gamma: Ctx.empty,
  psi,
  ana,
};

let descent = (info_map: StaticsBase.Map.t, focus: Id.t): list(Id.t) =>
  switch (StaticsBase.Map.lookup(focus, info_map)) {
  | None => []
  | Some(info) =>
    switch (List.rev(Info.ancestors_of(info))) {
    | [] => [focus]
    | [_root, ...below] => below @ [focus]
    }
  };

let rec has_duplicate_labels = (ty: Typ.t): bool =>
  switch (Typ.term_of(ty)) {
  | Prod(items)
  | TypTuple(items) =>
    LabeledTuple.get_duplicate_labels(Typ.match_tup_label, items) != []
    || List.exists(has_duplicate_labels, items)
  | _ => List.exists(has_duplicate_labels, Typ.children(ty))
  };

let rec focus_annotation_aliases = (ctx: Ctx.t, p: Pat.t): Ctx.t =>
  switch (Pat.term_of(p)) {
  | Parens(inner)
  | Projector(_, inner) => focus_annotation_aliases(ctx, inner)
  | Asc(_, ann) => SliceSyn.alias_shapes(ctx, ann)
  | _ => SliceGamma.empty
  };

let slice =
    (
      ~info_map: StaticsBase.Map.t,
      ~root_exp: Exp.t,
      ~focus: option(Id.t)=None,
      ~direction: direction=`Syn,
      query: Typ.t,
    )
    : result => {
  let root_id = Exp.rep_id(root_exp);
  let focus_id = Option.value(~default=root_id, focus);
  let focus_info =
    switch (StaticsBase.Map.lookup(focus_id, info_map)) {
    | None => raise(Focus_not_found(focus_id))
    | Some(info) => info
    };
  switch (focus_info) {
  | Info.InfoExp({ctx, ty, ana, elab_syn_ty, _}) =>
    let asks = (actual: Typ.t) =>
      Typ.is_askable(ctx, actual, query)
      || Typ.is_askable(ctx, Typ.weak_head_normalize(ctx, actual), query)
      || Typ.is_askable(ctx, SliceSyn.qualify_members(ctx, actual), query);
    let askable = (actual: Typ.t) => !Typ.is_gap(actual) && asks(actual);
    if (has_duplicate_labels(query)
        || !asks(ty)
        && !List.exists(askable, [elab_syn_ty, ana])) {
      raise(Incompatible_query(query));
    };
    let env: SliceSyn.env = {
      info_map,
      focus: focus_id,
      keep_focus: direction == `Ana,
      pat_demand: None,
      ascription_supplies: false,
    };
    let descent = focus_id == root_id ? [] : descent(info_map, focus_id);
    let r =
      switch (direction) {
      | `Syn => SliceSyn.focused(env, root_exp, descent, query)
      | `Ana =>
        descent == []
          ? SliceSyn.syn(env, root_exp, query)
          : SliceSyn.focused_ana(env, root_exp, descent, query)
      };
    {
      omitted: r.omitted,
      gamma:
        SliceGamma.join(ctx, r.gamma, SliceSyn.alias_shapes(ctx, query)),
      psi: r.psi,
      ana: direction == `Ana ? query : gap,
    };
  | Info.InfoPat({ctx, ty, elab_syn_ty, ancestors, user_term, _}) =>
    let binder =
      List.find_opt(
        id => StaticsBase.Map.lookup_exp(id, info_map) != None,
        ancestors,
      );
    switch (direction) {
    | `Syn =>
      switch (Typ.term_of(elab_syn_ty)) {
      | Unknown(_) => raise(Wrong_focus_sort)
      | _ => ()
      };
      if (!Typ.is_askable(ctx, elab_syn_ty, query)
          && !Typ.is_askable(ctx, ty, query)) {
        raise(Incompatible_query(query));
      };
      switch (binder) {
      | None => {
          ...nothing(),
          omitted: SliceSyn.omit_exp(root_exp),
        }
      | Some(binder) =>
        let env: SliceSyn.env = {
          info_map,
          focus: binder,
          keep_focus: false,
          pat_demand: None,
          ascription_supplies: false,
        };
        let r =
          SliceSyn.focused_syn_pat(
            env,
            root_exp,
            binder == root_id ? [] : descent(info_map, binder),
            ~pat_focus=focus_id,
            query,
          );
        {
          omitted: r.omitted,
          gamma:
            SliceGamma.join(ctx, r.gamma, SliceSyn.alias_shapes(ctx, query)),
          psi: r.psi,
          ana: gap,
        };
      };
    | `Ana =>
      if (!Typ.is_askable(ctx, ty, query)) {
        raise(Incompatible_query(query));
      };
      switch (binder) {
      | None => nothing(~ana=query, ())
      | Some(binder) =>
        let env: SliceSyn.env = {
          info_map,
          focus: binder,
          keep_focus: true,
          pat_demand: Some((focus_id, query)),
          ascription_supplies: false,
        };
        let r =
          SliceSyn.focused_ana_pat(
            env,
            root_exp,
            binder == root_id ? [] : descent(info_map, binder),
            ~pat_focus=focus_id,
            ~pat_focus_var=
              switch (Pat.term_of(user_term)) {
              | Var(x) => Some(x)
              | _ => None
              },
            query,
          );
        {
          omitted: r.omitted,
          gamma:
            SliceGamma.join(
              ctx,
              r.gamma,
              SliceGamma.join(
                ctx,
                SliceSyn.alias_shapes(ctx, query),
                focus_annotation_aliases(ctx, user_term),
              ),
            ),
          psi: r.psi,
          ana: query,
        };
      };
    };
  | _ =>
    switch (direction) {
    | `Syn => raise(Wrong_focus_sort)
    | `Ana => nothing(~ana=query, ())
    }
  };
};

let focus_shell_ids = (info_map: StaticsBase.Map.t, focus: Id.t): Id.Set.t => {
  let rec go = ancestors =>
    switch (ancestors) {
    | [] => Id.Set.empty
    | [id, ...rest] =>
      switch (StaticsBase.Map.lookup_exp(id, info_map)) {
      | Some({user_term, _}) =>
        switch (Exp.term_of(user_term)) {
        | Parens(_)
        | Asc(_, _) =>
          List.fold_left(
            (acc, id) => Id.Set.add(id, acc),
            go(rest),
            IdTagged.ids(user_term),
          )
        | _ => Id.Set.empty
        }
      | None => Id.Set.empty
      }
    };
  switch (StaticsBase.Map.lookup_exp(focus, info_map)) {
  | Some({ancestors, _}) => go(ancestors)
  | None => Id.Set.empty
  };
};

let atom_queries = (ty: Typ.t, target: Id.t): option((Typ.t, Typ.t)) => {
  let gaps = t => List.map(_ => gap, Typ.children(t));
  let rec go = (t: Typ.t): option((Typ.t, Typ.t)) =>
    switch (Typ.term_of(t)) {
    | Parens(inner) when Typ.rep_id(t) != target => go(inner)
    | _ when Typ.rep_id(t) == target =>
      Typ.rebuild(t, gaps(t)) |> Option.map(shell => (shell, gap))
    | term =>
      let kids = Typ.children(t);
      let name_of_payload = i =>
        switch (term) {
        | Sum(_) when i mod 2 == 1 => Some(i - 1)
        | _ => None
        };
      let rec find = (i, rest) =>
        switch (rest) {
        | [] => None
        | [kid, ...rest] =>
          switch (go(kid)) {
          | None => find(i + 1, rest)
          | Some((with_atom, without_atom)) =>
            let fill = child =>
              Typ.rebuild(
                t,
                List.mapi(
                  (j, kj) =>
                    j == i
                      ? child : name_of_payload(i) == Some(j) ? kj : gap,
                  kids,
                ),
              );
            switch (fill(with_atom), fill(without_atom)) {
            | (Some(a), Some(b)) => Some((a, b))
            | _ => None
            };
          }
        };
      find(0, kids);
    };
  go(ty);
};

let kept_ids = (info_map: StaticsBase.Map.t, omitted: Id.Set.t): Id.Set.t =>
  Id.Map.fold(
    (id, info, acc) =>
      id == Info.id_of(info)
      && !
           List.exists(
             a => Id.Set.mem(a, omitted),
             [id, ...Info.ancestors_of(info)],
           )
        ? Id.Set.add(id, acc) : acc,
    info_map,
    Id.Set.empty,
  );

let is_relay = (info: Info.t): bool =>
  switch (info) {
  | InfoExp({user_term, _}) =>
    switch (Exp.term_of(user_term)) {
    | Var(_)
    | Parens(_)
    | Projector(_) => true
    | _ => false
    }
  | InfoPat({user_term, _}) =>
    switch (Pat.term_of(user_term)) {
    | Var(_)
    | Parens(_)
    | Projector(_) => true
    | _ => false
    }
  | InfoTyp({user_term, _}) =>
    switch (Typ.term_of(user_term)) {
    | Parens(_)
    | Projector(_) => true
    | _ => false
    }
  | _ => true
  };

let flow =
    (info_map: StaticsBase.Map.t, ~source: Id.t, ~binder: Id.t): direction => {
  let chain = id =>
    switch (StaticsBase.Map.lookup(id, info_map)) {
    | Some(info) => [id, ...Info.ancestors_of(info)]
    | None => [id]
    };
  let from_source = chain(source);
  let to_binder = chain(binder);
  let under = (path, id) => List.mem(id, path);
  let meeting = List.find_opt(under(to_binder), from_source);
  switch (Option.bind(meeting, id => StaticsBase.Map.lookup(id, info_map))) {
  | Some(InfoPat({user_term, _})) =>
    switch (Pat.term_of(user_term)) {
    | Asc(inner, _) when under(to_binder, Pat.rep_id(inner)) => `Ana
    | _ => `Syn
    }
  | Some(InfoExp({user_term, _})) =>
    switch (Exp.term_of(user_term)) {
    | Asc(body, _) when under(to_binder, Exp.rep_id(body)) => `Ana
    | Let(p, def, _)
        when
          under(from_source, Pat.rep_id(p))
          && under(to_binder, Exp.rep_id(def)) => `Ana
    | Ap(_, f, arg)
        when
          under(from_source, Exp.rep_id(f))
          && under(to_binder, Exp.rep_id(arg)) => `Ana
    | _ => `Syn
    }
  | _ => `Syn
  };
};

let source =
    (
      ~info_map: StaticsBase.Map.t,
      ~root_exp: Exp.t,
      ~focus: Id.t,
      ty: Typ.t,
      target: Id.t,
    )
    : option((Id.t, direction)) =>
  switch (atom_queries(ty, target)) {
  | None => None
  | Some((with_atom, without_atom)) =>
    let kept = query =>
      switch (
        slice(
          ~info_map,
          ~root_exp,
          ~focus=Some(focus),
          ~direction=`Ana,
          query,
        )
      ) {
      | {omitted, _} => Some(kept_ids(info_map, omitted))
      | exception (Incompatible_query(_) | Wrong_focus_sort) => None
      };
    switch (kept(with_atom), kept(without_atom)) {
    | (Some(needed), Some(base)) =>
      let candidates =
        Id.Set.diff(needed, base)
        |> Id.Set.elements
        |> List.filter_map(id =>
             switch (StaticsBase.Map.lookup(id, info_map)) {
             | Some(info) when !is_relay(info) => Some((id, info))
             | _ => None
             }
           );
      let encloses = (outer, (_, inner)) =>
        List.mem(outer, Info.ancestors_of(inner));
      let leaves =
        List.filter(
          ((id, _)) => !List.exists(encloses(id), candidates),
          candidates,
        );
      let depth = ((_, info)) => List.length(Info.ancestors_of(info));
      List.fold_left(
        (best, leaf) =>
          switch (best) {
          | Some(b) when depth(b) >= depth(leaf) => best
          | _ => Some(leaf)
          },
        None,
        leaves,
      )
      |> Option.map(((id, _)) =>
           (id, flow(info_map, ~source=id, ~binder=focus))
         );
    | _ => None
    };
  };
