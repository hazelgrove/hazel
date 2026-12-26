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
      ~placement=ProjectorCore.Placement.Inline,
      ~show_syntax=false,
      seg: Base.segment,
      ~elaborated: Language.Exp.t,
    )
    : option(Base.piece) => {
  let (module P) = ProjectorInit.to_module(kind);
  let any = MakeTerm.for_projection(seg);

  /* Try raw syntax first; for elaborate_syntax projectors, fall back to the
     elaborated form keyed by the term's id. */
  switch (
    Option.bind(
      any,
      ~f=ProjectorInit.init(kind, seg, ~placement, ~show_syntax, _),
    ),
    any,
  ) {
  | (Some(_) as result, _) => result
  | (None, Some(Exp(exp))) when P.elaborate_syntax =>
    let* elab_exp =
      Language.Exp.find_by_id(Language.Exp.rep_id(exp), elaborated);
    let+ (model_str, override) = P.init(Exp(elab_exp), seg);
    let syntax = ProjectorInit.resolve_override(seg, override);
    Base.Projector(ProjectorCore.mk(~placement, kind, syntax, model_str));
  | (None, _) => None
  };
};

/* Migrate a refractor from one ID to another (if present) */
let migrate_refractor = (from_id: Id.t, to_id: Id.t, z: Zipper.t): Zipper.t =>
  ZipperBase.update_manuals(
    List.map(~f=((id, entry)) =>
      if (Id.equal(id, from_id)) {
        (to_id, entry);
      } else {
        (id, entry);
      }
    ),
    z,
  );

let replace_selection_and_unselect =
    (piece: Base.piece, focus: Direction.t, z: Zipper.t): Zipper.t =>
  z
  |> Zipper.replace_selection(focus, [piece])
  |> Zipper.directional_unselect(focus);

let remove = (seg: Base.segment, focus: Direction.t, z: Zipper.t): Zipper.t =>
  /* If it's a convex tile, unselect; otherwise, leave selection to guarantee you can toggle */
  switch (seg) {
  | [piece] => replace_selection_and_unselect(piece, Right, z)
  | _ => Zipper.replace_selection(focus, seg, z)
  };

let unsplice_segment = (seg: Base.segment): Base.segment => {
  let rec go = (seg: Base.segment): Base.segment =>
    List.concat_map(seg, ~f=(p: Base.piece) =>
      switch (p) {
      | Splice(s) => go(s.content)
      | Tile(t) => [
          Tile({
            ...t,
            children: List.map(~f=go, t.children),
          }),
        ]
      | Projector(_)
      | Grout(_)
      | Secondary(_) => [p]
      }
    );
  go(Segment.close_splices(seg));
};

let term_to_segment =
    (~original_syntax: Base.segment, ~preserve_splices: bool, term) =>
  ExpToSegment.any_to_projector_segment(
    ~settings={
      ...
        ExpToSegment.Settings.of_core(
          ~inline=true,
          Language.CoreSettings.off,
        ),
      show_unknown_as_hole: false,
    },
    ~original_syntax,
    ~preserve_splices,
    term,
  );

/* Wire up the cyclic-dependency injection points (see the comments at
 * the registries for why they exist). This module sits above both
 * ExpToSegment and ProjectorInit, so it can hand each the pieces of
 * the other it needs. Runs as a module-initialization side effect at
 * program startup. */
ExpToSegment.ProjectorHooks.register({
  init_or_noop: ProjectorInit.init_or_noop,
  init_or_noop_from_str: ProjectorInit.init_or_noop_from_str,
});
ProjectorInit.term_printer :=
  (
    (~original_syntax, term) =>
      term_to_segment(~original_syntax, ~preserve_splices=true, term)
  );

let update_piece =
    (f: Base.projector => Base.projector, id: Id.t, piece: Base.piece)
    : Base.segment =>
  switch (piece) {
  | Projector(pr) when Id.equal(pr.id, id) => [Base.Projector(f(pr))]
  | x => [x]
  };

let update =
    (f: Base.projector => Base.projector, id: Id.t, z: ZipperBase.t)
    : ZipperBase.t =>
  ZipperBase.MapPiece.fast_local_seg(update_piece(f, id), id, z);

let inside_projector = (id: Id.t, z: Zipper.t): bool =>
  List.exists(z.relatives.ancestors, ~f=((ancestor, _)) =>
    switch (ancestor) {
    | Ancestor.Projector({ id: projector_id, _ }) =>
      Id.equal(projector_id, id)
    | _ => false
    }
  );

let containing_projector = (z: Zipper.t): option(Id.t) =>
  List.find_map(z.relatives.ancestors, ~f=((ancestor, _)) =>
    switch (ancestor) {
    | Ancestor.Projector({ id, _ }) => Some(id)
    | _ => None
    }
  );

let update_from_root =
    (f: Base.projector => Base.projector, id: Id.t, z: Zipper.t): Zipper.t => {
  let segment =
    Zipper.unselect_and_zip(z)
    |> ZipperBase.MapPiece.of_segment(update_piece(f, id));
  {
    ...Zipper.unzip(segment),
    refractors: z.refractors,
  };
};

let rec find_projector =
        (id: Id.t, seg: Base.segment): option(Base.projector) =>
  List.find_map(seg, ~f=(p: Base.piece) =>
    switch (p) {
    | Projector(pr) when Id.equal(pr.id, id) => Some(pr)
    | Projector(pr) => find_projector(id, pr.syntax)
    | Splice(s) => find_projector(id, s.content)
    | Tile(t) => List.find_map(t.children, ~f=find_projector(id))
    | _ => None
    }
  );

/* [~replacement], when given, takes the projector's place instead of its
   own syntax (Unproject). */
let remove_from_root =
    (~replacement: option(Base.segment)=?, id: Id.t, z: Zipper.t)
    : option(Zipper.t) => {
  let segment = Zipper.unselect_and_zip(z);
  let* pr = find_projector(id, segment);
  let z =
    switch (seg_root_id(pr.syntax)) {
    | Some(term_id) => migrate_refractor(pr.id, term_id, z)
    | None => z
    };
  let segment =
    ZipperBase.MapPiece.of_segment(
      fun
      | Projector(pr') when Id.equal(pr'.id, id) =>
        switch (replacement) {
        | Some(seg) => seg
        | None => unsplice_segment(pr'.syntax)
        }
      | p => [p],
      segment,
    );
  Some({
    ...Zipper.unzip(segment),
    refractors: z.refractors,
  });
};

/* The syntax a projector shows when its eye opens, as the editor in its
   pane. Written on one long line -- a model of many fields, say -- it
   would run past the pane's right edge, so a line wider than this is laid
   out again by the pretty printer, which only moves whitespace: ids, and
   so the model's splices, are kept. A layout that already fits, as written
   by hand, is left alone. */
let pane_widest = 80;
let laid_out_for_pane = (syntax: Base.segment): Base.segment => {
  let widest =
    /* Base's printer, not Printer's, which reaches this module through
       Triggers. A nested projector counts as its syntax: near enough. */
    Base.segment_to_string(
      ~holes="?",
      ~refractor_seg_to_seg=(r, seg) => (r, seg),
      ~projector_to_segment=(pr: Base.projector) => pr.syntax,
      syntax,
    )
    |> String.split(~on='\n')
    |> List.fold(~init=0, ~f=(w, line) => max(w, String.length(line)));
  widest > pane_widest ? PrettySegment.prettify(syntax) : syntax;
};

/* The syntax as the pane's editor holds it. Its cells stay splices --
   a livelit finds its model's splices by id when it commits -- and
   Measured measures a splice nested in the pane inline, as it is drawn. */
let pane_syntax = (syntax: Base.segment): Base.segment =>
  laid_out_for_pane(syntax);

/* Contextual text edits are separate from parsing literal source. Inner
 * offsets count graphemes after the quote; native selections count UTF-16. */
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
    let body = Token.strip_quotes(token);
    if (start >= 0 && finish <= Token.length(body)) {
      let* term = MakeTerm.for_projection([Tile(tile)]);
      let* _ = TextAreaProj.string_of(term);
      Some((tile, body, start, finish));
    } else {
      None;
    };
  | _ => None
  };
};

let can_newline_in_string = (z: Zipper.t) =>
  Option.is_some(string_range(z));

let insert_text_in_string = (z: Zipper.t, text: string, ~elaborated) => {
  let* (tile, body, start, finish) = string_range(z);
  /* Snap an endpoint inside an existing \n escape after the escape. */
  let split = idx => {
    let (prefix, suffix) = Token.split_nth(body, idx);
    if (String.is_suffix(prefix, ~suffix="\\")
        && String.is_prefix(suffix, ~prefix="n")) {
      (
        prefix ++ "n",
        String.sub(suffix, ~pos=1, ~len=String.length(suffix) - 1),
      );
    } else {
      (prefix, suffix);
    };
  };
  let prefix = fst(split(start));
  let suffix = snd(split(finish));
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
    (replace_selection_and_unselect(piece, Left, z), pr.id, offset);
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
    let seg = Segment.unparenthesize(pr.syntax);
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
      let z = replace_selection_and_unselect(piece, Left, z);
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
        | _ =>
          switch (Indicated.for_index(z)) {
          | Some({ piece: Projector(_), side, _ }) =>
            let focus = Direction.toggle(side);
            let+ z = Select.local(focus, z);
            (focus, z);
          | _ => None
          }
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
      let z =
        switch (seg_root_id(pr.syntax)) {
        | Some(term_id) => migrate_refractor(pr.id, term_id, z)
        | None => z
        };
      Some(remove(unsplice_segment(pr.syntax), focus, z));
    | [Projector(pr)] =>
      /* Switch projector kind: migrate refractor to new projector */
      let+ piece = init(kind, unsplice_segment(pr.syntax), ~elaborated);
      let z =
        switch (piece) {
        | Projector(new_pr) => migrate_refractor(pr.id, new_pr.id, z)
        | _ => z
        };
      replace_selection_and_unselect(piece, focus, z);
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
      replace_selection_and_unselect(piece, focus, z);
    };
  };

  let remove_indicated = (z: Zipper.t): option(Zipper.t) => {
    let* (focus, z) = setup_selection(z);
    switch (z.selection.content) {
    | [Projector(pr)] =>
      /* Migrate refractor back to underlying term */
      let z =
        switch (seg_root_id(pr.syntax)) {
        | Some(term_id) => migrate_refractor(pr.id, term_id, z)
        | None => z
        };
      Some(remove(unsplice_segment(pr.syntax), focus, z));
    | _ => None
    };
  };

  /* The indicated projector, if any. Unlike remove_indicated this doesn't
   * disturb the selection: placement is a display-only change, so the caret
   * should stay exactly where it was. */
  let indicated_projector = (z: Zipper.t): option(Base.projector) =>
    switch (Indicated.for_index(z)) {
    | Some({ piece: Projector(pr), _ }) => Some(pr)
    | _ =>
      switch (z.selection.content) {
      | [Projector(pr)] => Some(pr)
      | _ => None
      }
    };

  let toggle_placement = (z: Zipper.t): option(Zipper.t) => {
    let+ pr = indicated_projector(z);
    update(ProjectorCore.toggle_placement, pr.id, z);
  };

  switch (a) {
  | TogglePlacement =>
    switch (toggle_placement(z)) {
    | Some(z) => Ok(z)
    | None => Error(Cant_project)
    }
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
  /* Show or hide a projector's own syntax: shown, it is held as one splice
     (ProjectorInit.spliced), which is how its sub-editor can edit it,
     as the pane holds it (pane_syntax); hidden, the splice comes
     off, and the syntax keeps whatever layout it had in the pane. */
  | ToggleSyntax(idx) =>
    switch (projector_idx_to_id(idx)) {
    | Some(id) =>
      let f = pr => {
        let pr = ProjectorCore.toggle_show_syntax(pr);
        {
          ...pr,
          syntax:
            pr.show_syntax
              ? ProjectorInit.spliced(pane_syntax(pr.syntax))
              : ProjectorInit.unspliced(pr.syntax),
        };
      };
      /* With the caret in the syntax being hidden, update cannot find the
         projector among the caret's siblings, and a walk out of it is
         confined to the splice. As for SetSyntax: rebuild from the root,
         which resets the caret, and park it at the projector's right. */
      if (inside_projector(id, z)) {
        let z = update_from_root(f, id, z);
        Ok(Option.value(~default=z, Move.jump_to_side_of_id(Right, z, id)));
      } else {
        Ok(update(f, id, z));
      };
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
  /* A livelit turned back into code from its own head line: by index, as
     the caret may be anywhere while the line is typed in. */
  | Unproject(idx, seg) =>
    switch (projector_idx_to_id(idx)) {
    | Some(id) =>
      switch (remove_from_root(~replacement=seg, id, z)) {
      | Some(z) => Ok(z)
      | None => Error(Cant_project)
      }
    | None => Error(Cant_project)
    }
  | RemoveIndicated =>
    let removed_from_root = {
      let indicated_projector =
        switch (Indicated.for_index(z)) {
        | Some({ piece: Projector({ id, _ }), _ }) => Some(id)
        | _ => None
        };
      let projector_id =
        switch (containing_projector(z)) {
        | Some(_) as id => id
        | None => indicated_projector
        };
      switch (projector_id) {
      | Some(id) => remove_from_root(id, z)
      | None => None
      };
    };
    switch (removed_from_root) {
    | Some(z) => Ok(z)
    | None =>
      switch (remove_indicated(z)) {
      | Some(z) => Ok(z)
      | None => Error(Cant_project)
      }
    };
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
      /* A refractor's single convex piece needs no parenthesization;
       * wrapping it anyway would leave a visible paren layer behind on
       * unprojection. */
      let parenthesized_piece =
        switch (
          is_refractor ? Segment.unparenthesize(trimmed_seg) : trimmed_seg
        ) {
        | [piece] when is_refractor && Piece.is_convex(piece) => piece
        | inner => Segment.parenthesize(inner)
        };
      if (is_refractor) {
        let parenthesized_seg = [parenthesized_piece];
        let manual_model =
          List.Assoc.find(z.refractors.manuals, id, ~equal=Id.equal)
          |> Option.map(~f=(pr: Refractors.entry) => pr.model);
        let is_ephemeral = Id.Map.mem(z.refractors.multis.ephemerals, id);
        /* don't unselect/remold here — the normal update cycle handles that */
        let do_replace = () => {
          let* (l, r) = TermData.extremes_shards(id, term_data);
          let+ z = Select.shard_range(l, r, z);
          Zipper.replace_selection(Right, parenthesized_seg, z);
        };
        if (is_ephemeral && Option.is_none(manual_model)) {
          switch (do_replace()) {
          | Some(z) => Ok(z)
          | None => Error(Cant_project)
          };
        } else {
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
        /* A projector keeps its own paren layer, or its absence. A
           livelit's use, `^flag(true)`, is two pieces, so the
           parenthesizing above wrapped its first commit, and from then on
           its syntax read `(^flag(false))` where the author wrote none.
           Syntax that stood bare in its place may stand bare again; one
           that came in parens keeps them. */
        let f = (p: Base.projector) => {
          let bare = Poly.equal(Segment.unparenthesize(p.syntax), p.syntax);
          {
            ...p,
            syntax: bare ? trimmed_seg : [parenthesized_piece],
          };
        };
        if (inside_projector(id, z)) {
          /* The caret is inside the projector (e.g. in one of its
           * splices — SetSyntax may be dispatched from a context-menu
           * action contributed there). The new syntax may not contain
           * the caret's splice, so rebuild from the root (which resets
           * the caret) and park the caret at the projector's edge. */
          let z = update_from_root(f, id, z);
          Ok(
            Option.value(~default=z, Move.jump_to_side_of_id(Right, z, id)),
          );
        } else {
          Ok(update(f, id, z));
        };
      };
    }
  | SetTerm(idx, term, preserve_splices) =>
    switch (projector_idx_to_id(idx)) {
    | None => Error(Cant_project)
    | Some(id) =>
      /* While a projector shows its syntax, that syntax is one splice
         around the use. Regenerating through it re-attached that splice
         by id, with the OLD use inside, so a commit to a livelit with
         cells came back unchanged. Regenerate the use against the
         unspliced syntax instead -- what a commit with the syntax hidden
         does, re-attaching only the cells -- and splice the result again,
         as showing the syntax does (pane_syntax: the regenerated use is
         one line, with its cells as splices). */
      let f = (p: Base.projector) =>
        if (p.show_syntax) {
          let term: Language.Any.t =
            switch (term) {
            | Exp({ term: Splice(inner), _ }) => Exp(inner)
            | other => other
            };
          {
            ...p,
            syntax:
              ProjectorInit.spliced(
                pane_syntax(
                  term_to_segment(
                    ~original_syntax=ProjectorInit.unspliced(p.syntax),
                    ~preserve_splices,
                    term,
                  ),
                ),
              ),
          };
        } else {
          {
            ...p,
            syntax:
              term_to_segment(
                ~original_syntax=p.syntax,
                ~preserve_splices,
                term,
              ),
          };
        };
      Ok(
        inside_projector(id, z)
          ? update_from_root(f, id, z) : update(f, id, z),
      );
    }
  | SetModel(idx, kind, new_model)
  | SetModelQuiet(idx, kind, new_model) =>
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
        let z = Option.value(~default=z, Move.jump_to_id_indicated(z, id));
        /* pending_probe_cursor so sample focus follows the newly focused probe
           (a click's later Capture overrides with the specific sample) */
        let z =
          Zipper.update_refractors(z, r =>
            {
              ...r,
              pending_probe_cursor: Some([id]),
            }
          );
        Ok(z);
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
      let* piece =
        init(kind, Segment.unparenthesize(pr.syntax), ~elaborated);
      let z =
        switch (piece) {
        | Projector(new_pr) => migrate_refractor(pr.id, new_pr.id, z)
        | _ => z
        };
      Some(replace_selection_and_unselect(piece, focus, z));
    | seg =>
      let* piece = init(kind, seg, ~elaborated);
      let z =
        switch (seg_root_id(seg), piece) {
        | (Some(term_id), Projector(new_pr)) =>
          migrate_refractor(term_id, new_pr.id, z)
        | _ => z
        };
      Some(replace_selection_and_unselect(piece, focus, z));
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
      let underlying_seg = Segment.unparenthesize(pr.syntax);
      let z =
        switch (seg_root_id(underlying_seg)) {
        | Some(term_id) => migrate_refractor(pr.id, term_id, z)
        | None => z
        };
      Some(remove(pr.syntax, focus, z));
    | [Projector(pr)] =>
      let* piece =
        init(kind, Segment.unparenthesize(pr.syntax), ~elaborated);
      let z =
        switch (piece) {
        | Projector(new_pr) => migrate_refractor(pr.id, new_pr.id, z)
        | _ => z
        };
      Some(replace_selection_and_unselect(piece, focus, z));
    | seg =>
      let* piece = init(kind, seg, ~elaborated);
      let z =
        switch (seg_root_id(seg), piece) {
        | (Some(term_id), Projector(new_pr)) =>
          migrate_refractor(term_id, new_pr.id, z)
        | _ => z
        };
      Some(replace_selection_and_unselect(piece, focus, z));
    }
  );
};

/** Remove a syntax projector on the term at [id], if the selection is a projector. */
let try_remove_syntax_projector =
    (~term_data: TermData.t, id: Id.t, z: Zipper.t): option(Zipper.t) => {
  with_selection_after_term(~term_data, id, z, (focus, z) =>
    switch (z.selection.content) {
    | [Projector(pr)] =>
      let underlying_seg = Segment.unparenthesize(pr.syntax);
      let z =
        switch (seg_root_id(underlying_seg)) {
        | Some(term_id) => migrate_refractor(pr.id, term_id, z)
        | None => z
        };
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
    | Splice(s) =>
      let (z', content, ch) = go_seg(z, s.content);
      (
        z',
        [
          Splice({
            ...s,
            content,
          }),
        ],
        ch,
      );
    | Projector(pr) =>
      let inner0 = Segment.unparenthesize(pr.syntax);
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
          ProjectorInit.init(
            pr.kind,
            [Segment.parenthesize(inner_seg)],
            any,
          )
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
