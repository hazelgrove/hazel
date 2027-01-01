/* Auto-probe placement (AutoProbe.t): picks the anchor(s) for the current
 * mode — Caret: the enclosing top-level def (+ function-sugar params), All:
 * the program root — and reconciles them onto the zipper as multi-probes.
 * Driven by Editor.calculate. */
open Language;

/* Walk ancestors outermost-to-innermost, picking the def of the
 * enclosing Let / first component of a Seq / the bare expression at the cursor
 * (types aren't probeable); fall back to the cursor's own piece. A Test target
 * is rewritten to its body (unwrap_test) to probe the boolean condition. */
let toplevel_def_body_id = (~statics: Statics.Map.t, ~id: Id.t): option(Id.t) => {
  open Language;

  let unwrap_test = (id: Id.t): Id.t =>
    switch (Statics.Map.lookup(id, statics)) {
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
    switch (Statics.Map.lookup(id, statics)) {
    | Some(
        InfoExp({
          user_term: { term: Let(_, def, _) | ModuleExp(_, def, _), _ },
          _,
        }),
      ) =>
      Some(IdTagged.rep_id(def))
    | Some(InfoMod({ user_term, _ })) =>
      switch (Mod.def(user_term)) {
      | Some(Exp(def)) => Some(Exp.rep_id(def))
      | _ => None
      }
    | Some(InfoExp({ user_term: { term: Seq(e1, _), _ }, _ })) =>
      Some(IdTagged.rep_id(e1))
    | Some(InfoExp({ user_term: { term: TyAlias(_), _ }, _ })) => None
    | Some(InfoExp({ user_term, _ })) => Some(IdTagged.rep_id(user_term))
    | _ => None
    };

  /* A module's items are separate definitions, like a chain of lets. */
  let rec module_literal = (e: Exp.t) =>
    switch (e.term) {
    | Module(_) => true
    | Parens(inner)
    | Projector(_, inner)
    | Asc(inner, _) => module_literal(inner)
    | _ => false
    };

  let find_target = (starting_id: Id.t, ancestors: list(Id.t)): option(Id.t) => {
    let len = List.length(ancestors);
    let rec walk = (idx: int): option(Id.t) =>
      if (idx < 0) {
        None;
      } else {
        let anc_id = List.nth_exn(ancestors, idx);
        let child_id =
          if (idx == 0) {
            starting_id;
          } else {
            List.nth_exn(ancestors, idx - 1);
          };
        switch (Statics.Map.lookup(anc_id, statics)) {
        | Some(InfoExp({ user_term, _ })) when module_literal(user_term) =>
          walk(idx - 1)
        | Some(
            InfoExp({
              user_term:
                { term: Let(_, def, body) | ModuleExp(_, def, body), _ },
              _,
            }),
          ) =>
          if (Id.equal(child_id, Exp.rep_id(body))
              || Id.equal(child_id, Exp.rep_id(def))
              && module_literal(def)) {
            walk(idx - 1);
          } else {
            Some(Exp.rep_id(def));
          }
        | Some(InfoMod({ user_term, _ })) =>
          switch (Mod.def(user_term)) {
          | Some(Exp(def))
              when
                Id.equal(child_id, Exp.rep_id(def)) && module_literal(def) =>
            walk(idx - 1)
          | Some(Exp(def)) => Some(Exp.rep_id(def))
          | _ => None
          }
        | Some(InfoExp({ user_term: { term: Seq(e1, e2), _ }, _ })) =>
          let e1_id = IdTagged.rep_id(e1);
          let e2_id = IdTagged.rep_id(e2);
          if (Id.equal(child_id, e1_id) || Id.equal(child_id, e2_id)) {
            walk(idx - 1);
          } else {
            Some(e1_id);
          };
        | Some(InfoExp({ user_term: { term: TyAlias(_, _, body), _ }, _ })) =>
          if (Id.equal(child_id, IdTagged.rep_id(body))) {
            walk(idx - 1);
          } else {
            None;
          }
        | _ => Some(anc_id)
        };
      };
    walk(len - 1);
  };

  /* WORKAROUND: function-sugar reuses the surface Let's id, so it appears twice
   * in `ancestors`; the positional walk would then misread a cursor in the let
   * body as being in the def. Dedup adjacent ids. Remove once fixed in statics. */
  let rec dedup_adjacent = (ids: list(Id.t)): list(Id.t) =>
    switch (ids) {
    | []
    | [_] => ids
    | [x, y, ...rest] =>
      Id.equal(x, y)
        ? dedup_adjacent([y, ...rest])
        : [x, ...dedup_adjacent([y, ...rest])]
    };

  switch (Statics.Map.lookup(id, statics)) {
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

let clear_autoprobe =
    (~syntax: CachedSyntax.t, ~info_map: Statics.Map.t, z: Zipper.t): Zipper.t =>
  switch (z.refractors.autoprobe_target) {
  | [] => z
  | old_ids =>
    /* Skip the cursor reset: this isn't an edit, so the stale probes render one
     * more frame; resetting now would flash them a reset color. editor_effects
     * resets once they're gone from the syntax cache. */
    List.fold_left(
      ~f=
        (z, old_id) =>
          ProbePerform.rm_multi(
            ~drill=false,
            ~reset=false,
            ~syntax,
            ~info_map,
            old_id,
            z,
          ),
      ~init=z,
      old_ids,
    )
    |> Zipper.update_refractors(_, r =>
         {
           ...r,
           autoprobe_target: [],
         }
       )
  };

/* Pick the id to base autoprobe placement on: (1) Indicated.index for the usual
 * cursor-on-tile case; (2) left-bias fallback past secondaries (keeps the probe
 * sticky after a trailing space); (3) the enclosing tile (cursor on a blank line). */
let current_toplevel_def =
    (info_map: Statics.Map.t, z: Zipper.t): option(Id.t) => {
  let try_id = id => toplevel_def_body_id(~statics=info_map, ~id);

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

  /* An indicated type can have no probe. Falling back to the braces there
     would probe the whole module while editing a type declaration. */
  switch (Indicated.index(z)) {
  | Some(id) when Id.Map.mem(info_map, id) => try_id(id)
  | _ => [from_right, from_left, from_ancestor] |> List.find_map(~f=f => f())
  };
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
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  /* drill=false so the anchor itself is multi-probed (expanded by row), not drilled into subterms. */
  let (current_anchors, add_new) =
    switch (mode) {
    | Off => ([], (z => z))
    | All =>
      switch (program_root_id(syntax)) {
      | None => ([], (z => z))
      | Some(root_id) => (
          [root_id],
          (
            z =>
              ProbePerform.add_multi(
                root_id,
                ~drill=false,
                ~set_pending_cursor=ProbePerform.auto_focus(z),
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
      /* def body carries cursor following (gated on auto_focus); the param anchor is added without it, keeping focus on the body's first sample. */
      let add = z =>
        switch (current_def) {
        | None => z
        | Some(def_id) =>
          let z =
            ProbePerform.add_multi(
              def_id,
              ~drill=false,
              ~set_pending_cursor=ProbePerform.auto_focus(z),
              ~syntax,
              ~info_map,
              z,
            );
          List.fold_left(current_params, ~init=z, ~f=(z, param_id) =>
            ProbePerform.add_multi(
              param_id,
              ~drill=false,
              ~set_pending_cursor=false,
              ~syntax,
              ~info_map,
              z,
            )
          );
        };
      (anchors, add);
    };
  let prev_anchors = z.refractors.autoprobe_target;
  /* Anchors can be removed from multis.ids while autoprobe_target still lists
     them (RemoveAll, or Cmd+E on a term that is an anchor); without this check
     the same-anchors short-circuit would be a permanent no-op. Self-heal. */
  let anchors_intact =
    List.for_all(
      ~f=id => Id.Map.mem(z.refractors.multis.ids, id),
      current_anchors,
    );
  if (List.equal(Id.equal, current_anchors, prev_anchors) && anchors_intact) {
    z;
  } else {
    /* drill=false to match how they were added. */
    let z =
      List.fold_left(
        ~f=
          (z, old_id) =>
            ProbePerform.rm_multi(
              ~drill=false,
              ~syntax,
              ~info_map,
              old_id,
              z,
            ),
        ~init=z,
        prev_anchors,
      );

    /* Regenerate ephemerals: rm_multi(~drill=false) drops only the anchor id, not its expanded ephemerals; without this they'd persist a frame when transitioning to no-def. */
    let z = ProbePerform.add_ids_from_multi_term(~syntax, ~info_map, z);

    let z = add_new(z);
    Zipper.update_refractors(z, r =>
      {
        ...r,
        autoprobe_target: current_anchors,
      }
    );
  };
};

let program_exp = (syntax: CachedSyntax.t): option(Exp.t) =>
  switch (
    Option.bind(program_root_id(syntax), ~f=id =>
      Id.Map.find(syntax.terms, id)
    )
  ) {
  | Some(Exp(e)) => Some(e)
  | _ => None
  };

/* the rest of the program's top level after a let, type alias, module
   let, use, theorem or `;` statement */
let top_level_rest = (e: Exp.t): option(Exp.t) =>
  switch (e.term) {
  | Let(_, _, body)
  | TyAlias(_, _, body)
  | ModuleExp(_, _, body)
  | Use(_, body)
  | Theorem(_, _, body)
  | Seq(_, body) => Some(body)
  | _ => None
  };

/* the program's last expression */
let tail_id = (syntax: CachedSyntax.t): option(Id.t) => {
  let rec tail_of = (e: Exp.t): Exp.t =>
    switch (top_level_rest(e)) {
    | Some(body) => tail_of(body)
    | None => e
    };
  Option.map(program_exp(syntax), ~f=e => Exp.rep_id(tail_of(e)));
};

/* the ⇓ toggle: one probe on the last expression, an open drawer with no
   marks on the code. it follows the expression as it changes; a previous
   anchor the auto-probe still holds goes back to a plain probe */
let update_tail =
    (
      ~on: bool,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  let target = on ? tail_id(syntax) : None;
  let prev = z.refractors.tail_target;
  /* its entry keeps the drawer's own state (a menu, a rich view) */
  let placed =
    switch (target) {
    | Some(id) =>
      Id.Map.mem(z.refractors.multis.ephemerals, id)
      || List.Assoc.mem(z.refractors.manuals, ~equal=Id.equal, id)
    | None => true
    };
  if (Option.equal(Id.equal, target, prev) && placed) {
    z;
  } else {
    let z =
      Zipper.update_refractors(z, r =>
        {
          ...r,
          tail_target: target,
        }
      )
      |> ProbePerform.add_ids_from_multi_term(~syntax, ~info_map);
    Zipper.update_ephemerals(
      eph => {
        let eph =
          switch (prev) {
          | Some(old)
              when
                !Option.equal(Id.equal, Some(old), target)
                && Id.Map.mem(eph, old) =>
            Id.Map.set(eph, ~key=old, ~data=Refractors.mk_entry(Probe))
          | _ => eph
          };
        switch (target) {
        | Some(id) when Id.Map.mem(eph, id) =>
          Id.Map.set(
            eph,
            ~key=id,
            ~data=Refractors.mk_entry(~model=ProbeProj.tail_model, Probe),
          )
        | _ => eph
        };
      },
      z,
    );
  };
};

/* the theorems along a program's top level, in order */
let theorems_of_exp = (e: Exp.t): list(Id.t) => {
  let rec go = (acc, e: Exp.t) => {
    let acc =
      switch (e.term) {
      | Theorem(_) => [Exp.rep_id(e), ...acc]
      | _ => acc
      };
    switch (top_level_rest(e)) {
    | Some(body) => go(acc, body)
    | None => List.rev(acc)
    };
  };
  go([], e);
};

let theorem_ids = (syntax: CachedSyntax.t): list(Id.t) =>
  Option.value_map(program_exp(syntax), ~default=[], ~f=theorems_of_exp);

/* where an editor shows proofs: none, under each of its theorems, or
   (a theorem's cell, which holds its statement) under its root */
type proofs =
  | NoProofs
  | Theorems
  | ProofOf(Id.t);

/* a proof drawer per theorem; an entry stays while its theorem does */
let update_proofs =
    (~proofs: proofs, ~syntax: CachedSyntax.t, z: Zipper.t): Zipper.t => {
  /* (anchor, model) */
  let wanted =
    switch (proofs) {
    | NoProofs => []
    | Theorems =>
      List.map(theorem_ids(syntax), ~f=id => (id, ProofProj.model_string()))
    | ProofOf(thm) =>
      switch (program_root_id(syntax)) {
      | Some(root) => [(root, ProofProj.model_string(~theorem=thm, ()))]
      | None => []
      }
    };
  let proofs =
    List.fold(wanted, ~init=Id.Map.empty, ~f=(m, (id, model)) =>
      Id.Map.set(m, ~key=id, ~data=Refractors.mk_entry(~model, Proof))
    );
  Id.Map.equal(
    (a: Refractors.entry, b: Refractors.entry) =>
      String.equal(a.model, b.model),
    proofs,
    z.refractors.proofs,
  )
    ? z
    : Zipper.update_refractors(z, r =>
        {
          ...r,
          proofs,
        }
      );
};
