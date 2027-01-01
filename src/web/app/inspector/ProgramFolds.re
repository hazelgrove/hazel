/* Program folds for joint slicing: fold the omitted terms of a slice away in the editor. */

open Poly;
open Haz3lcore;
open Language;

type result = {
  model: CodeEditable.Model.t,
  changed: bool,
};

let is_fold = (kind: ProjectorCore.Kind.t) =>
  ProjectorCore.Kind.equal(kind, ProjectorCore.Kind.Fold);

let with_zipper = (zipper: Zipper.t, model: CodeEditable.Model.t) => {
  let editor = Editor.Model.mk(zipper, ~root=model.editor.root);
  {
    ...model,
    editor: {
      ...editor,
      syntax: CachedSyntax.mark_old(editor.syntax),
    },
    context_menu: None,
  };
};

let rec strip_folds = (piece: Piece.t): Segment.t =>
  switch (piece) {
  | Piece.Projector({ kind, syntax, _ }) when is_fold(kind) =>
    Piece.unparenthesize(syntax) |> List.concat_map(~f=strip_folds)
  | _ => [piece]
  };

let remove_all = (model: CodeEditable.Model.t): result => {
  let changed = ref(false);
  let remove = (piece: Piece.t): Segment.t =>
    switch (piece) {
    | Piece.Projector({ kind, _ }) when is_fold(kind) =>
      changed := true;
      strip_folds(piece);
    | _ => [piece]
    };
  let zipper = ZipperBase.MapPiece.go(remove, model.editor.state.zipper);
  {
    model: with_zipper(zipper, model),
    changed: changed^,
  };
};

let is_folded_piece = (piece: Piece.t): bool =>
  switch (piece) {
  | Piece.Projector({ kind, _ }) => is_fold(kind)
  | _ => false
  };

let is_filler_piece = (piece: Piece.t): bool =>
  switch (piece) {
  | Piece.Secondary(_)
  | Piece.Grout(_) => true
  | _ => false
  };

let has_label = (label: list(string), piece: Piece.t): bool =>
  switch (piece) {
  | Piece.Tile(t) => Tile.label(t) == label
  | _ => false
  };

let all_folded = (seg: Segment.t): bool =>
  List.for_all(seg, ~f=p => is_filler_piece(p) || is_folded_piece(p));

let group_is_folded = (group: Segment.t): bool =>
  switch (group) {
  | [] => false
  | [head, ...rest] =>
    let children_folded =
      switch (head) {
      | Piece.Tile(t) => List.for_all(t.children, ~f=all_folded)
      | _ => true
      };
    let folds_in_group =
      List.exists(rest, ~f=is_folded_piece)
      || (
        switch (head) {
        | Piece.Tile(t) =>
          List.exists(t.children, ~f=List.exists(~f=is_folded_piece))
        | _ => false
        }
      );
    children_folded && all_folded(rest) && folds_in_group;
  };

let split_into_groups =
    (starts_group: Piece.t => bool, seg: Segment.t)
    : (Segment.t, list(Segment.t)) => {
  let close = (groups, current) =>
    List.is_empty(current) ? groups : groups @ [List.rev(current)];
  let rec go = (prefix, groups, current, seg) =>
    switch (seg) {
    | [] => (prefix, close(groups, current))
    | [piece, ...rest] =>
      if (starts_group(piece)) {
        go(prefix, close(groups, current), [piece], rest);
      } else if (List.is_empty(current)) {
        go(prefix @ [piece], groups, [], rest);
      } else {
        go(prefix, groups, [piece, ...current], rest);
      }
    };
  go([], [], [], seg);
};

let rec deep_ids = (seg: Segment.t): list(Id.t) =>
  List.concat_map(seg, ~f=(piece: Piece.t) =>
    switch (piece) {
    | Tile(t) => [Piece.id(piece), ...deep_ids(List.concat(t.children))]
    | Projector(p) => [Piece.id(piece), ...deep_ids([p.syntax])]
    | Grout(_)
    | Secondary(_) => [Piece.id(piece)]
    }
  );

let folded_suffix_start = (~keep: Id.Set.t, groups: list(Segment.t)): int => {
  let total = List.length(groups);
  let collapsible = group =>
    group_is_folded(group)
    && !List.exists(deep_ids(group), ~f=id => Id.Set.mem(keep, id));
  let rec go = (i, start) =>
    i < 0
      ? start : collapsible(List.nth_exn(groups, i)) ? go(i - 1, i) : start;
  go(total - 1, total);
};

let fold_tail_groups =
    (
      ~keep: Id.Set.t,
      ~sort: Sort.t,
      starts_group: Piece.t => bool,
      seg: Segment.t,
    )
    : Segment.t => {
  let (prefix, groups) = split_into_groups(starts_group, seg);
  let start = folded_suffix_start(~keep, groups);
  if (List.length(groups) - start < 2) {
    seg;
  } else {
    let head = List.filteri(groups, ~f=(i, _) => i < start) |> List.concat;
    let tail = List.filteri(groups, ~f=(i, _) => i >= start) |> List.concat;
    let (opener, tail) =
      switch (tail) {
      | [Piece.Tile(t) as opener, ...rest] when Tile.label(t) == ["|", "=>"] => (
          [opener],
          rest,
        )
      | _ => ([], tail)
      };
    let (lead, tail) = Segment.take_while_secondary(tail);
    let (trail, core) = Segment.take_while_secondary(List.rev(tail));
    let core = List.rev(core);
    let trail = List.rev(trail);
    let core =
      switch (core) {
      | [Piece.Tile(t), ..._] when Tile.label(t) == ["|", "=>"] => [
          Piece.mk_grout(Convex),
          ...core,
        ]
      | _ => core
      };
    switch (
      ProjectorInit.init(
        ProjectorCore.Kind.Fold,
        Segment.parenthesize(~sort, core),
        Grammar.Any(),
      )
    ) {
    | Some(folded) => prefix @ head @ opener @ lead @ [folded] @ trail
    | None => seg
    | exception _ => seg
    };
  };
};

let fold_tails_piece = (~keep: Id.Set.t, piece: Piece.t): Segment.t =>
  switch (piece) {
  | Piece.Tile(t) when Tile.label(t) == ["case", "end"] => [
      Piece.Tile({
        ...t,
        children:
          List.map(
            t.children,
            ~f=
              fold_tail_groups(
                ~keep,
                ~sort=Sort.Rul,
                has_label(["|", "=>"]),
              ),
          ),
      }),
    ]
  | Piece.Tile(t) when Tile.label(t) == ["[", "]"] => [
      Piece.Tile({
        ...t,
        children:
          List.map(
            t.children,
            ~f=fold_tail_groups(~keep, ~sort=Sort.Exp, has_label([","])),
          ),
      }),
    ]
  | _ => [piece]
  };

let fold_tails = (~keep: Id.Set.t, zipper: Zipper.t): Zipper.t =>
  ZipperBase.MapPiece.go(fold_tails_piece(~keep), zipper);

let foldable = (sort: Sort.t, seg: Segment.t): bool =>
  switch (ProjectorPerform.init_as(~sort, ProjectorCore.Kind.Fold, seg)) {
  | Some(_) => true
  | None => false
  | exception _ => false
  };

let zipper_contains = (ids: Id.Set.t, z: Zipper.t): bool => {
  let hit = List.exists(~f=Id.Set.mem(ids));
  let (left, right) = z.relatives.siblings;
  hit(Segment.ids(z.selection.content))
  || hit(Segment.ids(left))
  && hit(Segment.ids(right))
  || Option.exists(Indicated.index(z), ~f=Id.Set.mem(ids))
  || List.exists(z.relatives.ancestors, ~f=((ancestor, _)) =>
       Id.Set.mem(ids, ancestor.Ancestor.id)
     );
};

let labeled_values = (any: Any.t): list((list(Id.t), Id.t)) => {
  let of_entries = (rep, entries) =>
    List.filter_map(
      entries,
      ~f=
        fun
        | Grammar.Labeled(eq: IdTagged.IdTag.t, _, value) =>
          Some((eq.ids, rep(value)))
        | Unlabeled(_) => None,
    );
  switch (any) {
  | Exp({ term: Tuple(entries), _ }) => of_entries(Exp.rep_id, entries)
  | Pat({ term: Tuple(entries), _ }) => of_entries(Pat.rep_id, entries)
  | Typ({ term: Prod(entries), _ }) => of_entries(Typ.rep_id, entries)
  | _ => []
  };
};

let labels_shown_value = (terms: TermMap.t, omitted: Id.Set.t, id: Id.t): bool =>
  Id.Map.find(terms, id)
  |> Option.value_map(~default=[], ~f=labeled_values)
  |> List.exists(~f=((eq, value)) =>
       List.mem(eq, id, ~equal=Id.equal) && !Id.Set.mem(omitted, value)
     );

let entry_around = (label_sign: Piece.t, seg: Segment.t): Segment.t => {
  let is_comma = has_label([","]);
  let (before, from_sign) =
    List.split_while(seg, ~f=p =>
      !Id.equal(Piece.id(p), Piece.id(label_sign))
    );
  let before =
    List.rev(List.take_while(List.rev(before), ~f=p => !is_comma(p)));
  let entry = before @ List.take_while(from_sign, ~f=p => !is_comma(p));
  let (_, entry) = Segment.take_while_secondary(entry);
  let (_, entry) = Segment.take_while_secondary(List.rev(entry));
  List.rev(entry);
};

let apply_folds =
    (~keep=Id.Set.empty, ~omitted: Id.Set.t, model: CodeEditable.Model.t)
    : result =>
  if (Id.Set.is_empty(omitted)) {
    {
      model,
      changed: false,
    };
  } else {
    let syntax = model.editor.syntax;
    let has_segment = i =>
      Option.is_some(TermData.segment(i, syntax.term_data));
    let candidates =
      Id.Set.fold(
        omitted,
        ~init=[],
        ~f=(targets, term_id) => {
          let id =
            switch (Id.Map.find(syntax.terms, term_id)) {
            | _ when has_segment(term_id) => term_id
            | Some(term) =>
              Any.ids(term)
              |> List.find(~f=has_segment)
              |> Option.value(~default=term_id)
            | None => term_id
            };
          let segment =
            switch (
              TermData.segment(id, syntax.term_data),
              TermData.root_piece(id, syntax.term_data),
            ) {
            | (Some(seg), Some(root)) when has_label(["="], root) =>
              labels_shown_value(syntax.terms, omitted, id)
                ? None : Some(entry_around(root, seg))
            | (seg, _) => seg
            };
          switch (segment, Id.Map.find(syntax.term_data, id)) {
          | (Some(seg), Some({ root_piece, sort, _ }))
              when
                foldable(sort, seg)
                && List.exists(seg, ~f=p =>
                     Id.equal(Piece.id(p), Piece.id(root_piece))
                   ) => [
              (id, Piece.id(root_piece), sort, seg),
              ...targets,
            ]
          | _ => targets
          };
        },
      )
      |> List.stable_sort(~compare=((_, _, _, a), (_, _, _, b)) =>
           Int.compare(List.length(b), List.length(a))
         );
    let (entries, covered) =
      List.fold(
        candidates,
        ~init=([], Id.Set.empty),
        ~f=((targets, covered), (term_id, root_id, sort, seg)) =>
        Id.Set.mem(covered, root_id)
          ? (targets, covered)
          : (
            [(term_id, root_id, sort, seg), ...targets],
            List.fold(seg, ~init=covered, ~f=(acc, p) =>
              Id.Set.add(acc, Piece.id(p))
            ),
          )
      );
    let at_cursor =
      List.filter(entries, ~f=((_, _, _, seg)) =>
        zipper_contains(
          Id.Set.of_list(Segment.ids(seg)),
          model.editor.state.zipper,
        )
      )
      |> List.max_elt(~compare=((_, _, _, a), (_, _, _, b)) =>
           Int.compare(List.length(deep_ids(a)), List.length(deep_ids(b)))
         );
    let is_entry = root_id =>
      TermData.root_piece(root_id, syntax.term_data)
      |> Option.exists(~f=has_label(["="]));
    let before_folded_entry =
      switch (at_cursor) {
      | Some((_, root_id, _, [first, ..._])) when is_entry(root_id) =>
        Move.jump_to_side_of_id(
          Left,
          model.editor.state.zipper,
          Piece.id(first),
        )
      | _ => None
      };
    let start =
      Option.value(before_folded_entry, ~default=model.editor.state.zipper);
    let fold_cursor_target = (z: Zipper.t): option(Zipper.t) => {
      open Util.OptUtil.Syntax;
      let* (term_id, _, _, _) = at_cursor;
      let* selected =
        Select.term(
          ~defs_exclude_bodies=false,
          ~case_rules=false,
          syntax.term_data,
          term_id,
          z,
        );
      switch (
        ProjectorPerform.go(
          syntax.term_data,
          Action.SetIndicated(Specific(ProjectorCore.Kind.Fold)),
          selected,
          syntax.projector_list,
          [],
          ~elaborated=model.statics.elaborated,
          ~root=model.editor.root,
        )
      ) {
      | Ok(folded) =>
        Some({
          ...folded,
          refractors: z.refractors,
        })
      | Error(_) => None
      };
    };
    let cursor_folded =
      Option.is_some(before_folded_entry) ? None : fold_cursor_target(start);
    let entries =
      switch (at_cursor, cursor_folded) {
      | (Some((_, cursor_root, _, _)), Some(_)) =>
        List.filter(entries, ~f=((_, root_id, _, _)) =>
          !Id.equal(root_id, cursor_root)
        )
      | _ => entries
      };
    let targets =
      List.fold(
        entries, ~init=Id.Map.empty, ~f=(acc, (_, root_id, sort, seg)) =>
        Id.Map.set(acc, ~key=root_id, ~data=(sort, seg))
      );
    let changed = ref(false);
    let add_piece = (piece: Piece.t): Segment.t =>
      switch (Id.Map.find(targets, Piece.id(piece))) {
      | Some((sort, seg)) =>
        switch (ProjectorPerform.init_as(~sort, ProjectorCore.Kind.Fold, seg)) {
        | Some(projected) =>
          changed := true;
          [projected];
        | None => [piece]
        }
      | None => Id.Set.mem(covered, Piece.id(piece)) ? [] : [piece]
      };
    let zipper =
      switch (cursor_folded) {
      | Some(z) =>
        changed := true;
        z;
      | None => start
      };
    let zipper =
      fold_tails(~keep, ZipperBase.MapPiece.go(add_piece, zipper));
    {
      model: with_zipper(zipper, model),
      changed: changed^,
    };
  };

let immediate_children = (any: Any.t): list(Id.t) => {
  let root = Any.rep_id(any);
  let found = ref([]);
  let visit = (rep, continue, x) =>
    if (Id.equal(rep(x), root)) {
      continue(x);
    } else {
      found := [rep(x), ...found^];
      x;
    };
  let _ =
    Any.map_term(
      ~f_exp=visit(Exp.rep_id),
      ~f_pat=visit(Pat.rep_id),
      ~f_typ=visit(Typ.rep_id),
      ~f_tpat=visit(TPat.rep_id),
      any,
    );
  List.rev(found^);
};

let fold_cycle =
    (~info_map: Statics.Map.t, id: Id.t, model: CodeEditable.Model.t): result => {
  let opened = ref(false);
  let folded = ref(Id.Set.empty);
  let open_fold = (piece: Piece.t): Segment.t =>
    switch (piece) {
    | Piece.Projector({ kind, _ }) when is_fold(kind) =>
      let inner = strip_folds(piece);
      let ids = [Piece.id(piece), ...Segment.ids(inner)];
      if (List.mem(ids, id, ~equal=Id.equal)) {
        opened := true;
        inner;
      } else {
        folded := List.fold(ids, ~init=folded^, ~f=Id.Set.add);
        [piece];
      };
    | _ => [piece]
    };
  let unfolded = ZipperBase.MapPiece.go(open_fold, model.editor.state.zipper);
  if (opened^) {
    {
      model: with_zipper(unfolded, model),
      changed: true,
    };
  } else {
    let children =
      Statics.Map.lookup(id, info_map)
      |> Option.to_list
      |> List.filter_map(~f=Info.any_of)
      |> List.concat_map(~f=immediate_children)
      |> List.filter(~f=child => !Id.Set.mem(folded^, child));
    apply_folds(
      ~omitted=
        Id.Set.of_list(
          List.is_empty(children) && !Id.Set.mem(folded^, id)
            ? [id] : children,
        ),
      model,
    );
  };
};

let root_exp = (model: CodeEditable.Model.t): option(Exp.t) =>
  switch (
    model.editor.state.zipper
    |> Zipper.unselect_and_zip
    |> MakeTerm.for_projection
  ) {
  | Some(Exp(exp)) => Some(exp)
  | _ => None
  };

let apply_type_slice =
    (~info_map: Statics.Map.t, model: CodeEditable.Model.t): result => {
  let z = model.editor.state.zipper;
  if (! JointSlicing.fold_mode^ || Option.is_none(root_exp(model))) {
    {
      model,
      changed: false,
    };
  } else {
    let whole_variant = id =>
      switch (Statics.Map.lookup(id, info_map)) {
      | Some(InfoTyp(t) as info)
          when
            Id.equal(id, Info.id_of(info))
            && Info.typ_is_constructor_expected(t) =>
        IdTagged.ids(t.user_term)
      | _ => [id]
      };
    let omitted =
      JointSlicing.omitted(z, info_map)
      |> Id.Set.to_list
      |> List.concat_map(~f=whole_variant)
      |> Id.Set.of_list;
    apply_folds(~omitted, model);
  };
};
