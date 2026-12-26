/* Auto-probe placement (AutoProbe.t): picks the anchor(s) for the current
 * mode — Caret: the enclosing top-level def (+ function-sugar params), All:
 * the program root — and reconciles them onto the zipper as multi-probes.
 * Driven by Editor.calculate. */
open Language;

/* Walk ancestors outermost-to-innermost, picking the def of the
 * enclosing Let / first component of a Seq / the bare expression at the cursor
 * (types aren't probeable); fall back to the cursor's own piece. Modules are
 * walked into, so a member's def is picked as a top-level one is. A Test
 * target is rewritten to its body (unwrap_test) to probe the boolean
 * condition. */
let local_toplevel_def_body_id =
    (~statics: PageStatics.t, ~id: Id.t): option(Id.t) => {
  open Language;

  let unwrap_test = (id: Id.t): Id.t =>
    switch (PageStatics.lookup(id, statics)) {
    | Some(
        InfoExp({
          user_term: { term: Test(body) | HintedTest(body, _), _ },
          _,
        }),
      ) =>
      IdTagged.rep_id(body)
    | _ => id
    };

  let probe_for_piece = (id: Id.t): option(Id.t) =>
    switch (PageStatics.lookup(id, statics)) {
    | Some(
        InfoExp({
          user_term: { term: Let(_, def, _) | ModuleExp(_, def, _), _ },
          _,
        }),
      ) =>
      Some(IdTagged.rep_id(def))
    | Some(InfoExp({ user_term: { term: Seq(e1, _), _ }, _ })) =>
      Some(IdTagged.rep_id(e1))
    | Some(InfoExp({ user_term: { term: TyAlias(_), _ }, _ })) => None
    | Some(InfoExp({ user_term, _ })) => Some(IdTagged.rep_id(user_term))
    | Some(
        InfoMod({
          user_term:
            {
              term:
                ModLet(_, def) | ModRenamed(_, _, def) | ModuleMod(_, def),
              _,
            },
          _,
        }),
      ) =>
      Some(IdTagged.rep_id(def))
    | Some(
        InfoMod({
          user_term:
            {
              term:
                ModType(_) | ModExp(_) | ModVal(_) | Invalid(_) | EmptyHole |
                MultiHole(_),
              _,
            },
          _,
        }) |
        InfoPat(_) |
        InfoTyp(_) |
        InfoTPat(_) |
        InfoDrv(_) |
        InfoSig(_) |
        InfoMPat(_) |
        InfoLabel(_) |
        Secondary(_),
      )
    | None => None
    };

  /* a definition with items of its own, which the walk goes into */
  let holds_items = (def: Exp.t): bool =>
    switch (def.term) {
    | Module(_) => true
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | ListLit(_)
    | Fun(_)
    | TypFun(_)
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
    | Let(_)
    | Theorem(_)
    | ProofObject(_)
    | Forall(_)
    | FixF(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(_)
    | Parens(_)
    | Projector(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | ModuleExp(_)
    | Var(_)
    | Constructor(_)
    | Closure(_)
    | DrvQuote(_)
    | LivelitName(_) => false
    };

  let find_target = (starting_id: Id.t, ancestors: list(Id.t)): option(Id.t) => {
    let ancestors = Array.of_list(ancestors);
    let rec walk = (idx: int): option(Id.t) =>
      if (idx < 0) {
        None;
      } else {
        let anc_id = ancestors[idx];
        let child_id = idx == 0 ? starting_id : ancestors[idx - 1];
        /* the item after this one, or the items a definition holds */
        let into = (def: Exp.t, body: Exp.t) =>
          Id.equal(child_id, IdTagged.rep_id(body))
          || Id.equal(child_id, IdTagged.rep_id(def))
          && holds_items(def);
        switch (PageStatics.lookup(anc_id, statics)) {
        | Some(
            InfoExp({
              user_term:
                { term: Let(_, def, body) | ModuleExp(_, def, body), _ },
              _,
            }),
          ) =>
          into(def, body) ? walk(idx - 1) : Some(IdTagged.rep_id(def))
        | Some(InfoExp({ user_term: { term: Module(_), _ }, _ })) =>
          walk(idx - 1)
        | Some(
            InfoMod({
              user_term:
                {
                  term:
                    ModLet(_, def) | ModRenamed(_, _, def) |
                    ModuleMod(_, def),
                  _,
                },
              _,
            }),
          ) =>
          Id.equal(child_id, IdTagged.rep_id(def)) && holds_items(def)
            ? walk(idx - 1) : Some(IdTagged.rep_id(def))
        | Some(InfoMod({ user_term: { term: ModType(_), _ }, _ })) => None
        | Some(InfoExp({ user_term: { term: Seq(e1, e2), _ }, _ })) =>
          let e1_id = IdTagged.rep_id(e1);
          let e2_id = IdTagged.rep_id(e2);
          if (Id.equal(child_id, e1_id) || Id.equal(child_id, e2_id)) {
            walk(idx - 1);
          } else {
            Some(e1_id);
          };
        | Some(
            InfoExp({ user_term: { term: Theorem(_, def, body), _ }, _ }),
          ) =>
          Id.equal(child_id, IdTagged.rep_id(body))
            ? walk(idx - 1) : Some(IdTagged.rep_id(def))
        /* directives over the rest, which the walk goes on in */
        | Some(
            InfoExp({
              user_term: { term: TyAlias(_, _, body) | Use(_, body), _ },
              _,
            }),
          )
        | Some(InfoExp({ user_term: { term: Filter(_, body), _ }, _ })) =>
          if (Id.equal(child_id, IdTagged.rep_id(body))) {
            walk(idx - 1);
          } else {
            None;
          }
        /* a form without items after it: the expression at the cursor */
        | Some(
            InfoExp({
              user_term:
                {
                  term:
                    Invalid(_) | EmptyHole | MultiHole(_) | DynamicErrorHole(_) |
                    Deferral(_) |
                    Undefined |
                    Atom(_) |
                    ListLit(_) |
                    Fun(_) |
                    TypFun(_) |
                    Tuple(_) |
                    LabelLit(_) |
                    Dot(_) |
                    ProofObject(_) |
                    Forall(_) |
                    FixF(_) |
                    Ap(_) |
                    TypAp(_) |
                    DeferredAp(_) |
                    If(_) |
                    Test(_) |
                    HintedTest(_) |
                    Parens(_) |
                    Projector(_) |
                    Cons(_) |
                    ListConcat(_) |
                    UnOp(_) |
                    BinOp(_) |
                    BuiltinFun(_) |
                    Match(_) |
                    TupleExtension(_) |
                    Asc(_) |
                    Var(_) |
                    Constructor(_) |
                    Closure(_) |
                    DrvQuote(_) |
                    LivelitName(_),
                  _,
                },
              _,
            }) |
            InfoMod({
              user_term:
                {
                  term:
                    ModExp(_) | ModVal(_) | Invalid(_) | EmptyHole |
                    MultiHole(_),
                  _,
                },
              _,
            }) |
            InfoPat(_) |
            InfoTyp(_) |
            InfoTPat(_) |
            InfoDrv(_) |
            InfoSig(_) |
            InfoMPat(_) |
            InfoLabel(_) |
            Secondary(_),
          )
        | None => Some(anc_id)
        };
      };
    walk(Array.length(ancestors) - 1);
  };

  /* WORKAROUND: function-sugar reuses the surface Let's id, so it appears twice
   * in `ancestors`; the positional walk would then misread a cursor in the let
   * body as being in the def. Dedup adjacent ids. Remove once fixed in statics. */
  let dedup_adjacent = ids =>
    List.remove_consecutive_duplicates(~equal=Id.equal, ids);

  switch (PageStatics.lookup(id, statics)) {
  | Some(info) =>
    let ancestors = dedup_adjacent(Info.ancestors_of(info));
    let target =
      switch (find_target(id, ancestors)) {
      | Some(_) as result => result
      | None => probe_for_piece(id)
      };
    Option.map(~f=unwrap_test, target);
  | None => None
  };
};

let toplevel_def_body_id = (~statics, ~id) =>
  PageStatics.resolve(
    statics,
    ~local=() => local_toplevel_def_body_id(~statics, ~id),
    ~remote=r => Id.Map.find(r.toplevel, id),
  );

let clear_autoprobe =
    (~syntax: CachedSyntax.t, ~info_map: PageStatics.t, z: Zipper.t): Zipper.t =>
  switch (z.refractors.autoprobe_target) {
  | [] => z
  | old_ids =>
    z
    |> ProbePerform.changing_probes(~syntax, ~info_map, z =>
         List.fold(old_ids, ~init=z, ~f=(z, old_id) =>
           ProbePerform.rm_multi(~drill=false, ~info_map, old_id, z)
         )
       )
    |> Zipper.update_refractors(_, r =>
         {
           ...r,
           autoprobe_target: [],
           autoprobe_all: false,
         }
       )
  };

/* Pick the id to base autoprobe placement on: (1) Indicated.index for the usual
 * cursor-on-tile case; (2) left-bias fallback past secondaries (keeps the probe
 * sticky after a trailing space); (3) the enclosing tile (cursor on a blank line). */
let current_toplevel_def =
    (info_map: PageStatics.t, z: Zipper.t): option(Id.t) => {
  let try_id = id => toplevel_def_body_id(~statics=info_map, ~id);

  let from_indicated = () => Option.bind(Indicated.index(z), ~f=try_id);

  let from_left = () => {
    let (l_sibs, _) = ZipperBase.sibs_with_sel(z);
    /* trim right-end secondaries, then take the last piece (nearest non-secondary on the left). */
    let trimmed = Segment.trim_secondary(Right, l_sibs);
    Option.bind(List.last(trimmed), ~f=last => try_id(Piece.id(last)));
  };

  let from_right = () => {
    let (_, r_sibs) = ZipperBase.sibs_with_sel(z);
    let trimmed = Segment.trim_secondary(Left, r_sibs);
    Option.bind(List.hd(trimmed), ~f=first => try_id(Piece.id(first)));
  };

  let from_ancestor = () =>
    Option.bind(List.hd(z.relatives.ancestors), ~f=((ancestor, _)) =>
      try_id(ancestor.id)
    );

  [from_indicated, from_right, from_left, from_ancestor]
  |> List.find_map(~f=f => f());
};

/* Program root id: the single `All`-mode anchor (expands to one probe per row).
 * Memoized on physical identity of `syntax.segment`, since Segment.skel parses
 * the whole program and update_autoprobe calls this every All-mode frame. */
let root_id_segment: ref(option(Segment.t)) = ref(None);
let root_id_result: ref(option(Id.t)) = ref(None);

let program_root_id = (syntax: CachedSyntax.t): option(Id.t) => {
  let stable =
    Option.exists(root_id_segment^, ~f=seg =>
      phys_equal(seg, syntax.segment)
    );
  if (stable) {
    root_id_result^;
  } else {
    let result =
      switch (syntax.segment) {
      | [] => None
      | seg =>
        switch (Segment.root_id(Segment.skel(seg), seg)) {
        | id => Some(id)
        | exception _ => None
        }
      };
    root_id_segment := Some(syntax.segment);
    root_id_result := result;
    result;
  };
};

/* Caret: anchor on the top-level def the cursor is in (reconstitutes on crossing
 * into another def). All: anchor on the program root (constant). Off: unreached
 * (Editor.calculate clears instead); empty anchors here for totality. */
let update_autoprobe =
    (
      ~mode: AutoProbe.t,
      ~syntax: CachedSyntax.t,
      ~info_map: PageStatics.t,
      ~has_focus: Id.t => bool,
      z: Zipper.t,
    )
    : Zipper.t => {
  /* drill=false so the anchor itself is multi-probed (expanded by row), not drilled into subterms. */
  let (current_anchors, add_new) =
    switch (mode) {
    | Off => ([], ((~request as _, z) => z))
    | All =>
      switch (program_root_id(syntax)) {
      | None => ([], ((~request as _, z) => z))
      | Some(root_id) => (
          [root_id],
          (
            (~request, z) =>
              ProbePerform.add_multi(
                root_id,
                ~drill=false,
                ~request,
                ~syntax,
                ~info_map,
                z,
              )
          ),
        )
      }
    | Caret =>
      let current_def = current_toplevel_def(info_map, z);
      /* Function-sugar: also anchor the param patterns so params are probed on the header line(s). */
      let current_params =
        Option.value_map(current_def, ~default=[], ~f=def_id =>
          ProbePerform.function_sugar_param_anchors(info_map, def_id)
        );
      let anchors = Option.to_list(current_def) @ current_params;
      /* def body carries cursor following (only into a ⊖: re-anchoring is automatic); the param anchors are added without it, keeping focus on the body's first sample. */
      let add = (~request, z) =>
        switch (current_def) {
        | None => z
        | Some(def_id) =>
          let z =
            ProbePerform.add_multi(
              def_id,
              ~drill=false,
              ~request,
              ~syntax,
              ~info_map,
              z,
            );
          List.fold_left(current_params, ~init=z, ~f=(z, param_id) =>
            ProbePerform.add_multi(
              param_id,
              ~drill=false,
              ~request=None,
              ~syntax,
              ~info_map,
              z,
            )
          );
        };
      (anchors, add);
    };
  let prev_anchors = z.refractors.autoprobe_target;
  let is_all = AutoProbe.equal(mode, All);
  let same_mode = Bool.equal(z.refractors.autoprobe_all, is_all);
  /* An edit changed the anchor of the same code, rather than the caret or the
     mode choosing other code (a definition's anchor lies in the program's):
     the old anchor is gone, or lies in the new one. This can be long after the
     edit, when statics are refreshed, so its lines only join the
     edit's request (ProbePerform.new_lines_join_request). */
  let same_code =
    switch (prev_anchors, current_anchors) {
    | ([_, ..._], [_, ..._]) when !same_mode => false
    | ([prev, ..._], [current, ..._]) =>
      switch (PageStatics.lookup(prev, info_map)) {
      | None => true
      | Some(info) =>
        List.mem(Info.ancestors_of(info), current, ~equal=Id.equal)
      }
    | ([], _)
    | (_, []) => false
    };
  /* Anchors can be removed from multis.ids while autoprobe_target still lists
     them (RemoveAll, or Cmd+E on a term that is an anchor); without this check
     the same-anchors short-circuit would be a permanent no-op. Self-heal. */
  let anchors_intact =
    List.for_all(
      ~f=id => Id.Map.mem(z.refractors.multis.ids, id),
      current_anchors,
    );
  let set_anchors =
    Zipper.update_refractors(_, r =>
      {
        ...r,
        autoprobe_target: current_anchors,
        autoprobe_all: is_all,
      }
    );
  if (List.equal(Id.equal, current_anchors, prev_anchors) && anchors_intact) {
    /* the caret's definition can be the whole program */
    same_mode
      ? z : set_anchors(z);
  } else {
    /* The old anchors go without ProbePerform.changing_probes or rm_multi: the
       user removes no probe here, so the focus, the pin (THE LIFE OF A PIN in
       ProbeFocus.re) and each line's own state stay. */
    let without_prev =
      Zipper.update_refractors(z, r =>
        {
          ...r,
          multis: {
            ...r.multis,
            ids:
              Id.Map.filter_keys(r.multis.ids, ~f=id =>
                !List.mem(prev_anchors, id, ~equal=Id.equal)
              ),
          },
        }
      );
    /* A click on a sample brings the caret to its probe: the focus is where
       the user has just put it. */
    let at_focus = Option.exists(Indicated.index(z), ~f=has_focus);
    add_new(
      ~request=same_code || at_focus ? None : Some(Fill_gap),
      without_prev,
    )
    |> set_anchors;
  };
};
