open ProjectorBase;
open Util;
open OptUtil.Syntax;

/* Projection logic is based on selection and parenthesization.
 * If there is no current selection, we select the currently indicated
 * term. In this case, it is assured that the syntax to be projected
 * is both a term in isolation and a subterm of the containing term.
 * However, if there is already a selection, it could be that the
 * selection is a term in isolation, but NOT a subterm of the containing
 * term. An example of this is `1+2`, where the full syntax is `1+2*3`.
 * In these cases, we project anyway, under the logic that projection is
 * (a kind of) parenthesization. That is, it changes the semantics of the
 * program precisely when parenthesization would. Note that in some cases
 * this can result in not static but syntactic errors; for example, if we
 * project `x:Int` within `x:Int->Bool`. Again, this is done under the
 * logic of doing the same thing parenthesis-wrapping would do, for the
 * purposes of predictability. Similarly, when we unproject something, the
 * surrounding lexical context may have changed, so even if the projected
 * syntax was a subterm of the surrounding term when projected, it will
 * not necessarily be when it is unprojected; for example, if the projected
 * syntax is rooted at an infix expression, and after projection a
 * neighboring infix operation was added which binds tighter. Again,
 * this is the same as would happen if unparenthesizing a subterm. */

/* Get the root term ID from a segment, if it's a well-formed term */
let seg_root_id = (seg: Base.segment): option(Id.t) =>
  try(Some(Segment.root_id(Segment.skel(seg), seg))) {
  | _ => None
  };

/* Initialize a projector on a segment. For projectors with
 * elaborate_syntax=true, if the raw syntax doesn't pass init,
 * validates against the elaborated form but stores the original
 * syntax. The elaborated expression is used at view time instead. */
let init =
    (
      kind: ProjectorCore.Kind.t,
      seg: Base.segment,
      ~elaborated: Language.Exp.t,
    )
    : option(syntax) => {
  let (module P) = ProjectorInit.to_module(kind);
  let orig_piece = Segment.parenthesize(seg);
  let any = MakeTerm.for_projection(seg);

  /* Try raw syntax first; for elaborate_syntax projectors, fall back to the
     elaborated form keyed by the term's id. */
  switch (Option.bind(any, ~f=ProjectorInit.init(kind, orig_piece, _)), any) {
  | (Some(_) as result, _) => result
  | (None, Some(Exp(exp))) when P.elaborate_syntax =>
    let* elab_exp =
      Language.Exp.find_by_id(Language.Exp.rep_id(exp), elaborated);
    let+ model_str = P.init(Exp(elab_exp));
    Base.Projector(ProjectorCore.mk(kind, orig_piece, model_str));
  | (None, _) => None
  };
};

/* Migrate a refractor from one ID to another (if present) */
let migrate_refractor = (from_id: Id.t, to_id: Id.t, z: Zipper.t): Zipper.t =>
  switch (List.Assoc.find(z.refractors.manuals, from_id, ~equal=Id.equal)) {
  | None => z
  | Some(entry) =>
    z
    |> ZipperBase.update_manuals(
         List.Assoc.remove(_, from_id, ~equal=Id.equal),
       )
    |> ZipperBase.add_manual(~model=entry.model, to_id, entry.kind)
  };

/* A projector stands for the same code, but it is an operand, whatever it
 * shows: what follows the `x : Int` of `x : Int -> Bool` is no type's any
 * more, nor what follows one again after an `x : Int` that is no longer
 * projected. So these are edits, to settle (Settle). */
let replace_with =
    (piece: Base.piece, focus: Direction.t, z: Zipper.t): Zipper.t =>
  Zipper.replace_selected(focus, [piece], z);

let remove = (piece: Base.piece, focus: Direction.t, z: Zipper.t): Zipper.t => {
  let seg = Piece.unparenthesize(piece);
  /* If it's a convex tile, unselect; otherwise, leave selection to guarantee you can toggle */
  switch (seg) {
  | [piece] => replace_with(piece, Right, z)
  | _ => Zipper.replace_and_select(focus, seg, z)
  };
};

let update_piece =
    (f: Base.projector => Base.projector, id: Id.t, piece: Base.piece)
    : Base.segment =>
  switch (piece) {
  | Projector(pr) when Id.equal(pr.id, id) => [Base.Projector(f(pr))]
  | x => [x]
  };

let restore_refractor = (pr: Base.projector, underlying_seg, z) =>
  switch (seg_root_id(underlying_seg)) {
  | Some(term_id) => migrate_refractor(pr.id, term_id, z)
  | None => z
  };

/* A preview has no editor of its own. Descend through its storage
   parentheses, settling each edited child before putting it back.
   The visible caret stays at the start of the outermost piece. */
let rec unfold = (~settle, path, z: Zipper.t): option(Zipper.t) => {
  let* id = List.hd(path);
  let inside = List.tl_exn(path);
  let* z = Move.jump_to_side_of_id(Left, z, id);
  let* z = Zipper.select(Right, z);
  switch (z.selection.content) {
  | [Projector({ kind: Fold, _ } as pr)] when Id.equal(pr.id, id) =>
    switch (inside) {
    | [] =>
      let seg = Piece.unparenthesize(pr.syntax);
      Some(
        Zipper.replace_selected(Left, seg, restore_refractor(pr, seg, z)),
      );
    | _ =>
      let was = {
        ...Zipper.unzip([pr.syntax]),
        refractors: z.refractors,
      };
      let* child = unfold(~settle, inside, was);
      let child = settle(~was, child, ~root=fst(Piece.sort(pr.syntax)));
      switch (Zipper.zip(child)) {
      | [syntax] =>
        Some(
          replace_with(
            Projector({
              ...pr,
              syntax,
            }),
            Left,
            {
              ...z,
              refractors: child.refractors,
            },
          ),
        )
      | _ => None
      };
    }
  | _ => None
  };
};

/* Changes only what is inside a projector, its model or its syntax. Nothing
 * around it looks there, so nothing is put together or taken apart. */
let update =
    (f: Base.projector => Base.projector, id: Id.t, z: ZipperBase.t)
    : ZipperBase.t =>
  ZipperBase.MapPiece.fast_local_seg(update_piece(f, id), id, z);

/* Inner offsets count graphemes in the quoted token. Native selections
 * count UTF-16 units in the text area. */
let string_range = (z: Zipper.t) => {
  let candidate =
    switch (z.caret, z.selection.content, z.selection.anchor_caret) {
    | (Inner(idx), [], _) =>
      Option.map(Zipper.generalized_neighbor(Right, z), ~f=piece =>
        (piece, idx, idx)
      )
    | (Inner(focus), [piece], Inner(anchor))
        when !z.selection.smart_rounded =>
      Some((piece, min(focus, anchor), max(focus, anchor)))
    | _ => None
    };
  switch (candidate) {
  | Some((Tile({ form: Tok(token), _ } as tile), start, finish))
      when Token.is_string(token) =>
    let start = Zipper.Caret.inner_grapheme_offset(start);
    let finish = Zipper.Caret.inner_grapheme_offset(finish);
    if (start > 0 && finish < Token.length(token)) {
      let* term = MakeTerm.for_projection([Tile(tile)]);
      let* _ = TextAreaProj.string_of(term);
      Some((tile, token, start, finish));
    } else {
      None;
    };
  | _ => None
  };
};

let can_newline_in_string = (z: Zipper.t) =>
  Option.is_some(string_range(z));

let insert_text_in_string = (~parts=?, z: Zipper.t, text: string, ~elaborated) => {
  let* (tile, token, start, finish) = string_range(z);
  /* Snap an endpoint inside an existing \n escape after the escape. */
  let snap = ((prefix, suffix)) =>
    if (String.is_suffix(prefix, ~suffix="\\")
        && String.is_prefix(suffix, ~prefix="n")) {
      (
        prefix ++ "n",
        String.sub(suffix, ~pos=1, ~len=String.length(suffix) - 1),
      );
    } else {
      (prefix, suffix);
    };
  /* A mark can share the opening quote's grapheme. Split before
     removing either ASCII quote so the selection stays aligned. */
  let (left, right) =
    switch (parts) {
    | None =>
      let split = idx => snap(Token.split_nth(token, idx));
      (fst(split(start)), snd(split(finish)));
    | Some((left, right)) =>
      /* A cut through one quote leaves only the opposite endpoint
         inside the original token. Recover its missing neighbor. */
      let n = String.length(token);
      let l = String.length(left);
      let r = String.length(right);
      (
        fst(snap((left, String.drop_prefix(token, l)))),
        snd(snap((String.prefix(token, n - r), right))),
      );
    };
  let prefix = String.drop_prefix(left, 1);
  let suffix = String.drop_suffix(right, 1);
  let inserted = StringUtil.escape_linebreaks(text);
  let source = prefix ++ inserted ++ suffix;
  let token = Token.string_quote(source);
  /* Until general escaping lands, some text (quotes and literal backslash-n)
   * cannot round-trip through this representation. Refuse a lossy paste. */
  let expected =
    StringUtil.unescape_linebreaks(prefix)
    ++ text
    ++ StringUtil.unescape_linebreaks(suffix);
  let* () =
    Token.is_string(token)
    && String.equal(StringUtil.unescape_linebreaks(source), expected)
      ? Some() : None;
  let offset =
    HazelString.utf16_length(
      StringUtil.unescape_linebreaks(prefix ++ inserted),
    );
  let* piece =
    init(
      TextArea,
      [
        Tile({
          ...tile,
          form: Tok(token),
        }),
      ],
      ~elaborated,
    );
  switch (piece) {
  | Projector(pr) =>
    let z = Zipper.unselect(z);
    let* z = Move.jump_to_side_of_id(Left, z, tile.id);
    let+ z = Zipper.select(Right, z);
    let z = migrate_refractor(tile.id, pr.id, z);
    (replace_with(piece, Left, z), pr.id, offset);
  | _ => None
  };
};

let newline_in_string = (z, ~elaborated) =>
  can_newline_in_string(z)
    ? insert_text_in_string(z, "\n", ~elaborated) : None;

/* One action updates the string, removes the projector, and restores its
 * inner caret, so joining is a single undo step. Resolve by projector ID even
 * if the code caret has moved since the textarea received focus. */
let join_text_lines = (z: Zipper.t, id: Id.t, start, finish, d) => {
  let* z = Move.jump_to_side_of_id(Left, z, id);
  switch (Zipper.generalized_neighbor(Right, z)) {
  | Some(Projector(pr))
      when Id.equal(pr.id, id) && ProjectorCore.Kind.equal(pr.kind, TextArea) =>
    let seg = Piece.unparenthesize(pr.syntax);
    let* any = MakeTerm.for_projection(seg);
    let* text = TextAreaProj.string_of(any);
    let* (joined, caret) =
      TextAreaProj.joined_string(text, start, finish, d);
    switch (seg) {
    | [Tile(tile)] =>
      let* z = Zipper.select(Right, z);
      let piece =
        Base.Tile({
          ...tile,
          form: Tok(Token.string_quote(joined)),
        });
      let z = migrate_refractor(pr.id, tile.id, z);
      let z = replace_with(piece, Left, z);
      Some(Zipper.Caret.set(Inner(caret), z));
    | _ => None
    };
  | _ => None
  };
};

/* The order refractor actions index into. */
let refractor_list = (z: ZipperBase.t): list(Id.t) =>
  List.map(~f=fst, z.refractors.manuals)
  @ List.map(~f=fst, Id.Map.to_alist(z.refractors.multis.ephemerals));

/* The model that SetModel(idx, kind, _) would replace, resolved as `go`
 * resolves it. */
let model_at =
    (
      ~projector_list: list(Id.t),
      ~projectors: Id.Map.t(Base.projector),
      z: ZipperBase.t,
      kind: ProjectorCore.Kind.t,
      idx: int,
    )
    : option(string) =>
  if (ProjectorCore.Kind.is_refractor(kind)) {
    let* id = List.nth(refractor_list(z), idx);
    switch (List.Assoc.find(z.refractors.manuals, ~equal=Id.equal, id)) {
    | Some(entry) => Some(entry.model)
    | None =>
      Id.Map.find(z.refractors.multis.ephemerals, id)
      |> Option.map(~f=(entry: Refractors.entry) => entry.model)
    };
  } else {
    let* id = List.nth(projector_list, idx);
    let+ pr = Id.Map.find(projectors, id);
    pr.model;
  };

let go =
    (
      ~settle,
      term_data: TermData.t,
      a: Action.project,
      z: Zipper.t,
      projector_list: list(Id.t),
      refractor_list: list(Id.t),
      ~elaborated: Language.Exp.t,
      ~root,
    )
    : result(ZipperBase.t, Action.Failure.t) => {
  /* Indices are baked into view closures at render time and can be stale
   * by the time the action runs, so resolve via nth_opt: an out-of-range
   * index drops the action (Cant_project) rather than raising mid-update. */
  let projector_idx_to_id = (idx: int): option(Id.t) =>
    List.nth(projector_list, idx);
  let refractor_idx_to_id = (idx: int): option(Id.t) =>
    List.nth(refractor_list, idx);
  let idx_to_id = (kind: ProjectorCore.Kind.t, idx: int): option(Id.t) =>
    ProjectorCore.Kind.is_refractor(kind)
      ? refractor_idx_to_id(idx) : projector_idx_to_id(idx);

  let select_term =
    Select.current_term(
      term_data,
      ~defs_exclude_bodies=false,
      ~case_rules=false,
    );

  let setup_selection = (z: Zipper.t): option((Direction.t, Zipper.t)) =>
    Selection.is_empty(z.selection)
      ? switch (select_term(z), Indicated.direction(z)) {
        | (Some(z), Some(d)) => Some((Direction.toggle(d), z))
        | _ => None
        }
      : Some((z.selection.focus, z));

  let set_indicated =
      (z: Zipper.t, kind: ProjectorCore.Kind.t): option(Zipper.t) => {
    /* If not projected, project. If already same kind, remove. If other kind, change.
     * Also migrate any refractor on the term to/from the projector. */
    let* (focus, z) = setup_selection(z);
    switch (z.selection.content) {
    | [Projector(pr)] when ProjectorCore.Kind.equal(pr.kind, kind) =>
      /* Remove projector: restore original syntax */
      let restore_syntax = pr.syntax;
      let underlying_seg = Piece.unparenthesize(restore_syntax);
      let z = restore_refractor(pr, underlying_seg, z);
      Some(remove(restore_syntax, focus, z));
    | [Projector(pr)] =>
      /* Switch projector kind: migrate refractor to new projector */
      let+ piece = init(kind, Piece.unparenthesize(pr.syntax), ~elaborated);
      let z =
        switch (piece) {
        | Projector(new_pr) => migrate_refractor(pr.id, new_pr.id, z)
        | _ => z
        };
      replace_with(piece, focus, z);
    | seg =>
      /* Add projector: migrate refractor from term to projector. A
         projector stands for a whole term, so a selection that isn't one,
         like a `let ... in` header without its body, doesn't project:
         the code around it would expect the missing part. */
      let* term_id = seg_root_id(seg);
      let+ piece = init(kind, seg, ~elaborated);
      let z =
        switch (piece) {
        | Projector(new_pr) => migrate_refractor(term_id, new_pr.id, z)
        | _ => z
        };
      replace_with(piece, focus, z);
    };
  };

  let remove_indicated = (z: Zipper.t): option(Zipper.t) => {
    let* (focus, z) = setup_selection(z);
    switch (z.selection.content) {
    | [Projector(pr)] =>
      let restore_syntax = pr.syntax;
      let underlying_seg = Piece.unparenthesize(restore_syntax);
      let z = restore_refractor(pr, underlying_seg, z);
      Some(remove(restore_syntax, focus, z));
    | _ => None
    };
  };

  switch (a) {
  | JoinTextLines(idx, start, finish, d) =>
    let result = {
      let* id = projector_idx_to_id(idx);
      let+ z = join_text_lines(z, id, start, finish, d);
      FocusEffect.schedule_editor_if_missing(id);
      z;
    };
    switch (result) {
    | Some(z) => Ok(z)
    | None => Error(Cant_project)
    };
  | NewlineInString =>
    switch (newline_in_string(z, ~elaborated)) {
    | Some((z, id, offset)) =>
      FocusEffect.schedule_textarea(id, offset);
      Ok(z);
    | None => Error(Cant_project)
    }
  | SetIndicated(Specific(kind)) =>
    switch (set_indicated(z, kind)) {
    | Some(z) => Ok(z)
    | None => Error(Cant_project)
    }
  | SetIndicated(ChooseLivelit) =>
    switch (
      List.filter_map(
        ~f=set_indicated(z),
        ProjectorCore.Kind.livelit_projectors,
      )
    ) {
    | [hd, ..._] => Ok(hd)
    | [] => Error(Cant_project)
    }
  | Unfold(path) =>
    switch (unfold(~settle, path, z)) {
    | Some(z) => Ok(z)
    | None => Error(Cant_project)
    }
  | RemoveIndicated =>
    switch (remove_indicated(z)) {
    | Some(z) => Ok(z)
    | None => Error(Cant_project)
    }
  | SetSyntax(idx, kind, seg) =>
    switch (idx_to_id(kind, idx)) {
    | None => Error(Cant_project)
    | Some(id) =>
      Util.AgentPulse.projector_commit := true;
      /* Trim padding added by lift_syntax(~inline=false), then wrap.
       * Only refractors (which sit on ordinary source syntax, with no
       * storage wrapper) drop an existing paren layer first. A syntax
       * projector's stored syntax gets an extra wrapper that mk_info
       * removes, so its value keeps its own parens: stripping a card
       * tuple's here would leave its next view a bare comma sequence. */
      let is_refractor = ProjectorCore.Kind.is_refractor(kind);
      let trimmed_seg =
        seg |> Segment.trim_secondary(Right) |> Segment.trim_secondary(Left);
      let parenthesized_piece =
        Segment.parenthesize(
          is_refractor ? Segment.unparenthesize(trimmed_seg) : trimmed_seg,
        );
      if (is_refractor) {
        let parenthesized_seg = [parenthesized_piece];
        let manual_model =
          List.Assoc.find(z.refractors.manuals, id, ~equal=Id.equal)
          |> Option.map(~f=(pr: Refractors.entry) => pr.model);
        let is_ephemeral = Id.Map.mem(z.refractors.multis.ephemerals, id);
        let do_replace = () => {
          let* (l, r) = TermData.extremes_shards(id, term_data);
          let+ z = Select.shard_range(l, r, z);
          Zipper.replace_and_select(Right, parenthesized_seg, z);
        };
        if (is_ephemeral && Option.is_none(manual_model)) {
          /* Ephemeral refractor: replace syntax only, auto system re-detects */
          switch (do_replace()) {
          | Some(z) => Ok(z)
          | None => Error(Cant_project)
          };
        } else {
          /* Manual or fallback: replace and re-register */
          let new_id =
            MakeTerm.from_zip_for_sem(
              Zipper.unzip(~direction=Right, parenthesized_seg),
              ~root,
            ).
              term
            |> Language.Exp.rep_id;
          switch (do_replace()) {
          | Some(z) =>
            let z =
              Zipper.update_manuals(
                List.filter(~f=((mid, _)) => !Id.equal(mid, id)),
                z,
              );
            Ok(ZipperBase.add_manual(~model=?manual_model, new_id, kind, z));
          | None => Error(Cant_project)
          };
        };
      } else {
        Ok(
          update(
            p =>
              {
                ...p,
                syntax: parenthesized_piece,
              },
            id,
            z,
          ),
        );
      };
    }
  | SetModel(idx, kind, new_model) =>
    switch (idx_to_id(kind, idx)) {
    | None => Error(Cant_project)
    | Some(id) =>
      Ok(
        if (ProjectorCore.Kind.is_refractor(kind)) {
          /* Refractor model lives in either `manuals` (user-placed) or
           * `multis.ephemerals` (auto-rebuilt from `multis.ids`).
           * Zipper.update_refractor handles both stores. */
          Zipper.update_refractor(
            id,
            fun
            | Some(entry: Refractors.entry) =>
              Some({
                ...entry,
                model: new_model,
              })
            | None => None,
            z,
          );
        } else {
          update(
            pr =>
              {
                ...pr,
                model: new_model,
              },
            id,
            z,
          );
        },
      )
    }
  | Focus(idx, kind, d) =>
    switch (idx_to_id(kind, idx)) {
    | None => Error(Cant_project)
    | Some(id) =>
      switch (d) {
      | None =>
        let (module P) = ProjectorInit.to_module(kind);
        switch (P.focusable.pointer) {
        | Some(focus) => focus(id)
        | None => ()
        };
        let z = Option.value(~default=z, Move.jump_to_tile(z, id));
        /* Sample focus follows the newly focused probe, if it is one that
           chooses it (a click's later Capture overrides with the specific
           sample) */
        Ok(
          Refractors.chooses_focus(id, z.refractors)
            ? Zipper.update_refractors(z, r =>
                {
                  ...r,
                  pending_probe_cursor: Some([id]),
                }
              )
            : z,
        );
      | Some(Right) =>
        let (module P) = ProjectorInit.to_module(kind);
        switch (P.focusable.keyboard) {
        | Some(focus) => focus(id, Right)
        | None => ()
        };
        Ok(z);
      | Some(Left) =>
        let (module P) = ProjectorInit.to_module(kind);
        switch (P.focusable.keyboard) {
        | Some(focus) => focus(id, Left)
        | None => ()
        };
        Ok(z);
      }
    }
  | Escape(idx, d) =>
    switch (
      Option.bind(projector_idx_to_id(idx), ~f=id =>
        Move.jump_to_side_of_id(d, z, id)
      )
    ) {
    | Some(z) => Ok(z)
    | None => Error(Cant_project)
    }
  | EscapeToLineEnd(idx, kind) =>
    switch (
      Option.bind(idx_to_id(kind, idx), ~f=id =>
        Move.jump_to_side_of_id(Right, z, id)
      )
    ) {
    | Some(z) => Ok(Option.value(~default=z, Move.to_linebreak(Right, z)))
    | None => Error(Cant_project)
    }
  | SampleFocus(a) => Ok(SampleFocusPerform.go(z, a))
  };
};

/* --- Agent tools: path-resolved syntax projectors (after Select.term) ---
   Placement/removal calls migrate_refractor: wrapping or stripping a projector
   changes the id at that location, and probe/statics overlays are keyed by id,
   so they must be re-keyed to survive. */

let with_selection_after_term =
    (
      ~term_data: TermData.t,
      id: Id.t,
      z: Zipper.t,
      f: (Direction.t, Zipper.t) => option(Zipper.t),
    )
    : option(Zipper.t) => {
  let* z =
    Select.term(
      term_data,
      ~defs_exclude_bodies=false,
      ~case_rules=false,
      id,
      z,
    );
  let* (focus, z) =
    Selection.is_empty(z.selection) ? None : Some((z.selection.focus, z));
  f(focus, z);
};

/** Place [kind] on the term at [id]. If already that kind, leave unchanged. */
let try_place_syntax_projector =
    (
      ~term_data: TermData.t,
      ~elaborated: Language.Exp.t,
      id: Id.t,
      kind: ProjectorCore.Kind.t,
      z: Zipper.t,
    )
    : option(Zipper.t) => {
  with_selection_after_term(~term_data, id, z, (focus, z) =>
    switch (z.selection.content) {
    | [Projector(pr)] when ProjectorCore.Kind.equal(pr.kind, kind) =>
      Some(z)
    | [Projector(pr)] =>
      let* piece = init(kind, Piece.unparenthesize(pr.syntax), ~elaborated);
      let z =
        switch (piece) {
        | Projector(new_pr) => migrate_refractor(pr.id, new_pr.id, z)
        | _ => z
        };
      Some(replace_with(piece, focus, z));
    | seg =>
      let* piece = init(kind, seg, ~elaborated);
      let z =
        switch (seg_root_id(seg), piece) {
        | (Some(term_id), Projector(new_pr)) =>
          migrate_refractor(term_id, new_pr.id, z)
        | _ => z
        };
      Some(replace_with(piece, focus, z));
    }
  );
};

/** Toggle [kind] on the term at [id] (same as editor menu: same kind removes). */
let try_toggle_syntax_projector =
    (
      ~term_data: TermData.t,
      ~elaborated: Language.Exp.t,
      id: Id.t,
      kind: ProjectorCore.Kind.t,
      z: Zipper.t,
    )
    : option(Zipper.t) => {
  with_selection_after_term(~term_data, id, z, (focus, z) =>
    switch (z.selection.content) {
    | [Projector(pr)] when ProjectorCore.Kind.equal(pr.kind, kind) =>
      let underlying_seg = Piece.unparenthesize(pr.syntax);
      let z = restore_refractor(pr, underlying_seg, z);
      Some(remove(pr.syntax, focus, z));
    | [Projector(pr)] =>
      let* piece = init(kind, Piece.unparenthesize(pr.syntax), ~elaborated);
      let z =
        switch (piece) {
        | Projector(new_pr) => migrate_refractor(pr.id, new_pr.id, z)
        | _ => z
        };
      Some(replace_with(piece, focus, z));
    | seg =>
      let* piece = init(kind, seg, ~elaborated);
      let z =
        switch (seg_root_id(seg), piece) {
        | (Some(term_id), Projector(new_pr)) =>
          migrate_refractor(term_id, new_pr.id, z)
        | _ => z
        };
      Some(replace_with(piece, focus, z));
    }
  );
};

/** Remove a syntax projector on the term at [id], if the selection is a projector. */
let try_remove_syntax_projector =
    (~term_data: TermData.t, id: Id.t, z: Zipper.t): option(Zipper.t) => {
  with_selection_after_term(~term_data, id, z, (focus, z) =>
    switch (z.selection.content) {
    | [Projector(pr)] =>
      let underlying_seg = Piece.unparenthesize(pr.syntax);
      let z = restore_refractor(pr, underlying_seg, z);
      Some(remove(pr.syntax, focus, z));
    | _ => None
    }
  );
};

/** Re-validate projectors after an edit: strip any whose underlying syntax no
    longer parses ([MakeTerm.for_projection]) or whose kind no longer
    initializes ([ProjectorInit.init]), migrating probe/statics overlays to the
    exposed term id. */
let revalidate_projectors_in_segment =
    (z: Zipper.t, seg: Base.segment): (Zipper.t, Base.segment, bool) => {
  let rec go_seg =
          (z: Zipper.t, seg: Base.segment): (Zipper.t, Base.segment, bool) => {
    List.fold_left(
      ~f=
        ((z, acc, any_ch), p) => {
          let (z'', parts, p_ch) = go_piece(z, p);
          (z'', acc @ parts, any_ch || p_ch);
        },
      ~init=(z, [], false),
      seg,
    );
  }
  and go_piece =
      (z: Zipper.t, piece: Base.piece): (Zipper.t, Base.segment, bool) =>
    switch (piece) {
    | Tile(t) =>
      let (z', children, ch) =
        List.fold_left(
          ~f=
            ((z, rev_chs, any_ch), c) => {
              let (z'', c', c_ch) = go_seg(z, c);
              (z'', [c', ...rev_chs], any_ch || c_ch);
            },
          ~init=(z, [], false),
          t.children,
        );
      let children = List.rev(children);
      (
        z',
        [
          Tile({
            ...t,
            children,
          }),
        ],
        ch,
      );
    | Grout(_)
    | Secondary(_) => (z, [piece], false)
    | Projector(pr) =>
      let inner0 = Piece.unparenthesize(pr.syntax);
      let (z1, inner_seg, inner_ch) = go_seg(z, inner0);
      switch (MakeTerm.for_projection(inner_seg)) {
      | None =>
        let z2 =
          switch (seg_root_id(inner_seg)) {
          | Some(tid) => migrate_refractor(pr.id, tid, z1)
          | None => z1
          };
        (z2, inner_seg, true);
      | Some(any) =>
        switch (
          ProjectorInit.init(pr.kind, Segment.parenthesize(inner_seg), any)
        ) {
        | None =>
          let z2 =
            switch (seg_root_id(inner_seg)) {
            | Some(tid) => migrate_refractor(pr.id, tid, z1)
            | None => z1
            };
          (z2, inner_seg, true);
        | Some(syn) => inner_ch ? (z1, [syn], true) : (z1, [piece], false)
        }
      };
    };

  go_seg(z, seg);
};
