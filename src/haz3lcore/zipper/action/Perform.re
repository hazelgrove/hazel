open Util;
open Poly;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type state = {
  zipper: Zipper.t,
  col_target: option(int),
};

let return = (error: Action.Failure.t, z: option(Zipper.t)) =>
  Result.of_option(~error, z);

/* Put_down splices complete shard pieces without lexing, so it can
   create bare glom junctions the lexer could never produce (dropping
   `in` after `end` gives end|in). Insert the space the lexer would
   have forced, on both sides of the drop. */
let space_put_down_boundary = (z: Zipper.t): Zipper.t => {
  let needs = (l: Piece.t, r: Piece.t) =>
    switch (SpaceNormalize.last_token(l), SpaceNormalize.first_token(r)) {
    | (Some(a), Some(b)) => SpaceNormalize.needs_space(a, b)
    | _ => false
    };
  let (pre, suf) = z.relatives.siblings;
  /* The drop may have REASSEMBLED into its tile, making the junction
     interior (def-child `end` vs the tile's own `in` shard) —
     normalize_piece fixes child<->shard junctions; grout/holes have
     no token so hole-adjacent layouts are untouched. */
  let pre =
    switch (List.rev(pre)) {
    | [last, ...rest] =>
      let last = SpaceNormalize.normalize_piece(last);
      switch (rest) {
      | [prev, ...rest'] when needs(prev, last) =>
        List.rev([last, SpaceNormalize.space(), prev, ...rest'])
      | _ => List.rev([last, ...rest])
      };
    | [] => pre
    };
  /* right junction: the dropped shard abutting following material
     (dropping `then` before `false` gave then|false, which re-lexes
     as one token). The space lands at the head of the suffix, so the
     caret stays against the dropped shard. */
  let suf =
    switch (List.rev(pre), suf) {
    | ([last, ..._], [first, ..._])
        when needs(SpaceNormalize.normalize_piece(last), first) => [
        SpaceNormalize.space(),
        ...suf,
      ]
    | _ => suf
    };
  {
    ...z,
    relatives: {
      ...z.relatives,
      siblings: (pre, suf),
    },
  };
};

let text_in_string = (~elaborated, z: Zipper.t, text: string) =>
  ProjectorPerform.insert_text_in_string(z, text, ~elaborated)
  |> Option.map(~f=((z, id, offset)) => {
       FocusEffect.schedule_textarea(id, offset);
       z;
     });

/* An Inner caret in the leading spaces of a continuation comment line. */
let comment_indent_prefix = (z: Zipper.t) =>
  switch (z.caret, z.selection.content, Zipper.neighbor_token(Right, z)) {
  | (Inner(idx), [], Some(token)) when Token.is_comment(token) =>
    let (prefix, suffix) = Token.split_nth(token, idx + 1);
    switch (List.rev(String.split(prefix, ~on='\n'))) {
    | [spaces, ...[_, ..._] as previous]
        when String.for_all(spaces, ~f=c => Char.equal(c, ' ')) =>
      Some((String.concat(~sep="\n", List.rev(previous)), spaces, suffix))
    | _ => None
    };
  | _ => None
  };

/* Caret sits at its line's leading-whitespace boundary: everything
   left of it at its level, up to a linebreak (or buffer start), is
   spaces. True at first-content and inside the indentation run. */
let at_line_leading_whitespace = (z: Zipper.t): bool =>
  Option.is_some(comment_indent_prefix(z))
  || z.caret == Outer
  && List.is_empty(z.selection.content)
  && {
    let rec all_white = (ps: list(Piece.t)) =>
      switch (ps) {
      | [] => List.is_empty(z.relatives.ancestors)
      | [Piece.Secondary(s), ...rest] =>
        Secondary.is_space(s) ? all_white(rest) : Secondary.is_linebreak(s)
      | _ => false
      };
    all_white(List.rev(fst(z.relatives.siblings)));
  };

/* Backspace inverts enter: when the caret sits at first-content (or a
   blank line's position) with [linebreak ++ spaces*] immediately left
   of it at its own level, return (space count, linebreak id) — one
   keystroke then removes the whole indentation AND its linebreak.
   The consumer gates on the run being no wider than the line's
   AUTO-INDENT level: spaces the user typed beyond the indent are
   real material, deleted one per press. */
let indent_join_run = (z: Zipper.t): option((int, Id.t)) =>
  if (z.caret != Outer || !List.is_empty(z.selection.content)) {
    None;
  } else {
    let right_is_space =
      switch (z.relatives.siblings) {
      | (_, [Piece.Secondary(w), ..._]) => Secondary.is_space(w)
      | _ => false
      };
    if (right_is_space) {
      None; /* inside the run: normal char-delete */
    } else {
      let rec scan = (n, ps: list(Piece.t)) =>
        switch (ps) {
        | [Piece.Secondary(s), ...rest] when Secondary.is_space(s) =>
          scan(n + 1, rest)
        | [Piece.Secondary(s), ..._] when Secondary.is_linebreak(s) =>
          Some((n, s.id))
        | _ => None
        };
      scan(0, List.rev(fst(z.relatives.siblings)));
    };
  };

/* Last linebreak (textual order) within a segment, deep */
let rec last_lb_in_seg = (seg: Segment.t): option(Id.t) =>
  List.fold_left(
    ~f=
      (acc, p: Piece.t) =>
        switch (p) {
        | Secondary(w) when Secondary.is_linebreak(w) => Some(w.id)
        | Tile(t) =>
          switch (
            List.fold_left(
              ~f=
                (a, ch) =>
                  switch (last_lb_in_seg(ch)) {
                  | Some(id) => Some(id)
                  | None => a
                  },
              ~init=None,
              t.children,
            )
          ) {
          | Some(id) => Some(id)
          | None => acc
          }
        | _ => acc
        },
    ~init=None,
    seg,
  );

let rec all_lbs_in_seg = (seg: Segment.t): list(Id.t) =>
  List.concat_map(
    ~f=
      (p: Piece.t) =>
        switch (p) {
        | Secondary(w) when Secondary.is_linebreak(w) => [w.id]
        | Tile(t) => List.concat_map(~f=all_lbs_in_seg, t.children)
        | _ => []
        },
    seg,
  );

/* Linebreak governing the caret's line: nearest textually-preceding
   linebreak (current level, then ancestor left segments outward);
   None = the buffer's first line. */
let governing_lb = (z: Zipper.t): option(Id.t) =>
  switch (last_lb_in_seg(fst(z.relatives.siblings))) {
  | Some(id) => Some(id)
  | None =>
    List.find_map(
      z.relatives.ancestors, ~f=((_, sibs): Ancestors.generation) =>
      last_lb_in_seg(fst(sibs))
    )
  };

/* Indent/dedent one level (2 spaces) for the caret's line, or every
   line intersecting the selection; dedent clamps at column 0. */
let adjust_indent = (d: Direction.t, z: Zipper.t): Zipper.t => {
  let first_line_lb = governing_lb(z);
  let affected =
    Option.to_list(first_line_lb)
    @ all_lbs_in_seg(z.selection.content)
    |> Id.Set.of_list;
  let line0 = Option.is_none(first_line_lb);
  let indent = d == Direction.Right;
  let adjust_run = (seg: Segment.t): Segment.t =>
    if (indent) {
      [
        Piece.secondary(Secondary.mk_space(Id.mk())),
        Piece.secondary(Secondary.mk_space(Id.mk())),
        ...seg,
      ];
    } else {
      let rec drop = (k, sg: Segment.t) =>
        switch (sg) {
        | [Piece.Secondary(w), ...rest] when k > 0 && Secondary.is_space(w) =>
          drop(k - 1, rest)
        | _ => sg
        };
      drop(2, seg);
    };
  let rec level = (seg: Segment.t): Segment.t =>
    switch (seg) {
    | [] => []
    | [Piece.Secondary(w) as p, ...rest]
        when Secondary.is_linebreak(w) && Id.Set.mem(affected, w.id) => [
        p,
        ...level(adjust_run(rest)),
      ]
    | [p, ...rest] => [p, ...level(rest)]
    };
  CaretPreserving.transform(z, seg =>
    (line0 ? adjust_run(seg) : seg) |> Segment.map_deep(level)
  );
};

/* Internal comment lines have no standalone newline pieces. When an indent
   action intersects one, transform both kinds of line and restore the two
   endpoints by their rendered row and column. Line counts and IDs stay stable. */
let adjust_indent_with_comments = (~syntax: CachedSyntax.t, d, z: Zipper.t) => {
  let measured = CachedSyntax.measured(syntax);
  let focus = Zipper.Caret.point(measured, z);
  let anchor =
    Zipper.selection_anchor_point(measured, z)
    |> Option.value(~default=focus);
  let first = min(focus.row, anchor.row);
  let last = max(focus.row, anchor.row);
  let affected = row => row >= first && row <= last;
  let rec contains_comment = seg =>
    List.exists(
      ~f=
        (p: Piece.t) =>
          switch (p) {
          | Secondary(w) when Secondary.is_comment(w) =>
            let m = Measured.find_w(w, measured);
            m.last.row > m.origin.row
            && m.last.row >= first
            && m.origin.row <= last;
          | Tile(t) => List.exists(t.children, ~f=contains_comment)
          | Secondary(_)
          | Grout(_)
          | Projector(_)
          | Splice(_) => false
          },
      seg,
    );
  let has_comment = contains_comment(CachedSyntax.segment(syntax));
  if (!has_comment) {
    adjust_indent(d, z);
  } else {
    let deltas = ref(IntMap.empty);
    let record = (row, delta) => deltas := IntMap.add(row, delta, deltas^);
    let step = n => d == Direction.Right ? n + 2 : max(0, n - 2);
    let adjust_run = (row, seg) => {
      let (spaces, rest) = Segment.split_space_run(seg);
      let n = List.length(spaces);
      let k = step(n);
      record(row, k - n);
      Indentation.make_indent_spaces(k) @ rest;
    };
    let rec level = (seg: Segment.t): Segment.t =>
      switch (seg) {
      | [] => []
      | [Piece.Secondary(w) as p, ...rest] when Secondary.is_linebreak(w) =>
        let row = Measured.find_w(w, measured).last.row;
        [p, ...level(affected(row) ? adjust_run(row, rest) : rest)];
      | [Piece.Secondary(w), ...rest] when Secondary.is_comment(w) =>
        let text = Secondary.get_string(w.content);
        let m = Measured.find_w(w, measured);
        let last = List.length(String.split(text, ~on='\n')) - 1;
        let text =
          Token.map_continuation_indents(
            text,
            ~f=(i, line) => {
              let row = m.last.row - (last - i);
              let n = Token.leading_spaces(line);
              if (affected(row)) {
                let k = step(n);
                record(row, k - n);
                k;
              } else {
                n;
              };
            },
          );
        [
          Piece.Secondary({
            ...w,
            content: Comment(text),
          }),
          ...level(rest),
        ];
      | [p, ...rest] => [p, ...level(rest)]
      };
    let segment = Zipper.unselect_and_zip(z);
    let segment =
      (affected(0) ? adjust_run(0, segment) : segment)
      |> Segment.map_deep(level);
    let measured =
      Measured.of_segment(segment, syntax.shape_map, syntax.refractor_rows);
    let shift = (p: Point.t): Point.t => {
      ...p,
      col:
        max(
          0,
          p.col
          + (IntMap.find_opt(p.row, deltas^) |> Option.value(~default=0)),
        ),
    };
    let had_selection = z.selection.content != [];
    let z = {
      ...Zipper.unzip(~direction=Left, segment),
      refractors: z.refractors,
    };
    let z =
      Move.to_point(~measured, ~goal=shift(anchor), z)
      |> Option.value(~default=z);
    had_selection
      ? Select.to_point(~chunkiness=ByChar, ~measured, ~goal=shift(focus), z)
        |> Option.value(~default=z)
      : z;
  };
};

/* Whole-buffer re-indentation (the Format(Indent) action; also runs
 * before spacing normalization in Format(Spacing)). Lives here, not in
 * Indentation.re: PrettySegment depends on Indentation, and Zipper's
 * dependency cone reaches PrettySegment through ProbeProj. */
let reindent_zipper = (z: Zipper.t): Zipper.t => {
  let indent_map = Indentation.level_map(Zipper.unselect_and_zip(z));
  ZipperBase.MapSegment.go(
    Indentation.fix_indentation_in_segment(indent_map),
    z,
  )
  |> LocalReformat.follow_comments(~before=z);
};

let rec go_unguarded =
        (
          ~settings: Language.CoreSettings.t,
          ~statics: CachedStatics.t,
          ~syntax: CachedSyntax.t,
          ~root,
          a: Action.t,
          { zipper: z, col_target }: state,
        )
        : Action.Result.t(Zipper.t) => {
  /* Splice switcheroo: when the caret is inside a splice, swap that
   * splice's cached data into main_splice so geometry-dependent actions
   * (point/vertical movement, drag selection, hole goals) resolve in
   * the splice's own coordinate frame. The term_data/projectors/splices
   * fields on [syntax] are global and unaffected by the swap.
   * [syntax_main] keeps the unswapped main frame for the Point cases
   * below, which arrive from the main editor in main coordinates. */
  let syntax_main = syntax;
  let syntax =
    switch (Zipper.splice_context(z)) {
    | Some(id) =>
      switch (CachedSyntax.splice_opt(id, syntax)) {
      | Some(splice) => {
          ...syntax,
          main_splice: splice,
        }
      | None => syntax
      }
    | None => syntax
    };
  let maybe_reassoc = Reassociate.go;
  /* Paste is a rare bulk edit that can leave incomplete delimiter forms
     anywhere in the pasted region, so it gets the thorough (full-relatives)
     reassociation guard rather than the cheap caret-local one. */
  let maybe_reassoc_thorough = Reassociate.go_thorough;
  switch (a) {
  | Introduce =>
    Select.current_term(
      syntax.term_data,
      ~defs_exclude_bodies=false,
      ~case_rules=false,
      z,
    )
    |> Option.bind(
         ~f=Introduce.introduce(Indicated.ci_of(z, statics.info_map)),
       )
    |> return(CantIntroduce)
  /* A linebreak never splits a string or label: an expression string
     becomes a text projector; anything else refuses the edit. */
  | Paste(clipboard)
      when
        String.contains(clipboard, '\n') && Zipper.within_string_or_label(z) =>
    String.substr_replace_all(clipboard, ~pattern="\r\n", ~with_="\n")
    |> text_in_string(~elaborated=statics.elaborated, z)
    |> return(CantPaste)
  | Insert(char)
      when String.contains(char, '\n') && Zipper.within_string_or_label(z) =>
    text_in_string(~elaborated=statics.elaborated, z, char)
    |> return(Cant_insert)
  | Paste(clipboard) =>
    let clipboard = Unicode.nfc_outside_strings(clipboard);
    /* A char-level selection (one starting or ending inside a token) holds
       whole pieces, but only part of them is selected: split off and keep
       the unselected characters first, as typing over it does
       (Insert.go), so every paste path below sees a token-aligned caret
       and never replaces the unselected rest of a token. */
    let z =
      Zipper.has_char_selection(z)
        ? Zipper.normalize_and_destroy_selection(z) : z;
    /* pasted material can complete enclosing tiles (the completion
       trigger) AND carries its source indentation (the region
       trigger re-indents the pasted lines themselves) */
    let before = LocalReformat.snapshot(~enabled=settings.auto_reindent, z);
    let before_pieces =
      LocalReformat.snapshot_pieces(~enabled=settings.auto_reindent, z);
    let comment_pieces =
      LocalReformat.snapshot_pieces(
        ~enabled=
          String.contains(clipboard, '#')
          && String.contains(clipboard, '\n')
          && Zipper.equal_caret(z.caret, Outer),
        z,
      );
    let finish = z =>
      z
      |> LocalReformat.follow_pasted_comments(~before_pieces=comment_pieces)
      |> maybe_reassoc_thorough
      |> LocalReformat.go(~before)
      |> LocalReformat.go_region(~before_pieces);
    switch (Parser.try_segment_paste(clipboard, z, ~root)) {
    | Some(z) => Ok(finish(z))
    | None =>
      /* console-visible paste telemetry (dev): which parser ran and why */
      let n = string_of_int(String.length(clipboard)) ++ " chars";
      switch (Parser.fast_paste(clipboard, z, ~root)) {
      | Ok(z) =>
        print_endline("FastParse paste (" ++ n ++ "): linear path");
        Ok(finish(z));
      | Error(why) =>
        print_endline("FastParse paste fallback (" ++ n ++ "): " ++ why);
        (
          Parser.can_splice_paste(clipboard, z, ~root)
            ? Parser.splice_paste(clipboard, z, ~root)
            : Parser.to_zipper(~root, ~zipper_init=z, clipboard)
        )
        |> Option.map(~f=finish)
        |> return(CantPaste);
      };
    };
  | Cut =>
    /* System clipboard handling is done in Page.view handlers.
       Deletion can COMPLETE a tile (removing junk between split
       shards lets reassembly merge them), so the completion trigger
       applies; ordinary un-settling deletions leave it silent. */
    LocalReformat.around(~enabled=settings.auto_reindent, z, z =>
      Destruct.go(Local(Left, ByChar), z, ~root)
    )
    |> return(Cant_destruct)
  | Copy =>
    /* System clipboard handling itself is done in Page.view handlers.
     * This doesn't change state but is included here for logging purposes */
    Ok(z)
  | Reparse =>
    /* This serializes the current editor to text, resets the current
       editor, and then deserializes. It is intended as a (tactical)
       nuclear option for weird missing-shard states */
    Parser.to_zipper(
      ~root,
      ~zipper_init=Zipper.init(),
      Printer.of_zipper(~holes="", z),
    )
    |> return(CantReparse)
  | Format(Preferred) =>
    switch (settings.format_shortcut) {
    | Language.CoreSettings.FormatShortcut.Nothing => Ok(z)
    | Language.CoreSettings.FormatShortcut.Indent =>
      go_unguarded(
        ~settings,
        ~statics,
        ~syntax,
        ~root,
        Action.Format(Indent),
        {
          zipper: z,
          col_target,
        },
      )
    | Language.CoreSettings.FormatShortcut.Spaces =>
      go_unguarded(
        ~settings,
        ~statics,
        ~syntax,
        ~root,
        Action.Format(Spacing),
        {
          zipper: z,
          col_target,
        },
      )
    | Language.CoreSettings.FormatShortcut.Breaks =>
      go_unguarded(
        ~settings,
        ~statics,
        ~syntax,
        ~root,
        Action.Format(Pretty),
        {
          zipper: z,
          col_target,
        },
      )
    }
  | Format(Spacing) =>
    /* Re-indent, then canonicalize within-line spacing. Linebreaks
       and comments untouched; caret restored as in Format(Pretty). */
    let z = reindent_zipper(z);
    Some(
      CaretPreserving.transform(z, SpaceNormalize.go(~canonicalize=true)),
    )
    |> return(CantReparse);
  | Format(Pretty) =>
    /* SpaceNormalize first: a no-op on parsed buffers (they can't
       contain bare glom junctions) but repairs the glom junctions in
       synthesized segments (agent/structural edits) so prettify is
       safe to run on them. */
    let f = seg => seg |> SpaceNormalize.go |> PrettySegment.prettify;
    Some(
      CaretPreserving.transform(z, f)
      |> LocalReformat.keep_inner_caret(~before=z),
    )
    |> return(CantReparse);
  | Buffer(a) =>
    /* accepting a TyDi suggestion inserts delimiter text like typing
       it, but via a separate path from the Insert arm */
    LocalReformat.around_res(~enabled=settings.auto_reindent, z, z =>
      Buffer.go(~ci=Indicated.ci_for_completion(z, statics.info_map), a, z)
    )
  | Project(a) =>
    ProjectorPerform.go(
      syntax.term_data,
      a,
      z,
      syntax.projector_list,
      ProjectorPerform.refractor_list(z),
      ~elaborated=statics.elaborated,
      ~root,
    )
  | Move(SplicePoint(splice_id, goal)) =>
    switch (CachedSyntax.splice_opt(splice_id, syntax)) {
    | None => Error(Cant_move)
    | Some(splice) =>
      Move.to_splice_point(
        ~measured=splice.measured,
        ~projectors=syntax.projectors,
        ~splice_id,
        ~goal,
        z,
      )
      |> return(Cant_move)
    }
  | Move(Vertical(d, _) as move) when Zipper.splice_context(z) != None =>
    /* Vertical movement inside a splice: within the splice's own rows
     * it behaves normally (against the swapped, splice-local measured).
     * At the top/bottom row it moves to the previous/next splice of the
     * same projector — for a vlist, the row above/below — landing on
     * that splice's nearest row at the current column target; with no
     * neighboring splice it exits the projector and continues in the
     * enclosing frame. A selection is dropped first, as Move.go does:
     * leaving with one would carry the selected code out of the splice. */
    let z = Selection.is_empty(z.selection) ? z : Move.pre_unselect(move, z);
    let measured = CachedSyntax.measured(syntax);
    let cur = Zipper.Caret.point(measured, z);
    let col = Option.value(col_target, ~default=cur.col);
    let leaving =
      switch (d) {
      | Up => cur.row <= 0
      | Down => cur.row >= Measured.last_row(measured)
      };
    /* Empty map: refractor_rows is keyed by main-frame ids, and the
       drawer rows it reserves are laid out in the main frame, so
       nothing it names is in a splice-local measured map. */
    let vertical_in = (measured, z) =>
      Move.vertical(
        ~measured,
        ~refractor_rows=Id.Map.empty,
        ~col_target=col,
        d,
        z,
      );
    /* There may be no way on before the last row: beside a projector of
       several rows, with nothing below it. */
    switch (leaving ? None : vertical_in(measured, z)) {
    | Some(z) => Ok(z)
    | None =>
      let exit_d: Util.Direction.t = d == Up ? Left : Right;
      let around =
        List.filter_map(z.relatives.ancestors, ~f=((a, _)) =>
          Option.map(Ancestor.is_splice(a), ~f=s => s.id)
        );
      /* the way out is from the splice's edge, also when the caret is in a
         form or a token there */
      let z = d == Up ? Move.to_start(z) : Move.to_end(z);
      switch (Move.exit_current_splice(exit_d, z)) {
      | None => Error(Cant_move)
      | Some(z) =>
        switch (Zipper.splice_context(z)) {
        | Some(next_id) =>
          switch (CachedSyntax.splice_opt(next_id, syntax)) {
          | None => Ok(z)
          | Some(next) when List.mem(around, next_id, ~equal=Id.equal) =>
            /* Exited the projector into the splice that holds it: on from
             * the projector's edge, as in the main frame below. */
            Ok(vertical_in(next.measured, z) |> Option.value(~default=z))
          | Some(next) =>
            let row = d == Down ? 0 : Measured.last_row(next.measured);
            Move.to_point(
              ~measured=next.measured,
              ~goal=
                Point.{
                  row,
                  col,
                },
              z,
            )
            |> return(Cant_move);
          }
        | None =>
          /* Exited the projector: continue vertically in the main
           * frame (the caret sits at the projector's edge, whose
           * measurement spans its full placeholder). If there is no
           * line beyond the projector, the exit position itself is
           * the landing spot. */
          Ok(
            Move.vertical(
              ~measured=CachedSyntax.measured(syntax_main),
              ~refractor_rows=syntax_main.refractor_rows,
              ~col_target=col,
              d,
              z,
            )
            |> Option.value(~default=z),
          )
        }
      };
    };
  | Move(Point(goal, _)) when Zipper.splice_context(z) != None =>
    /* Point actions arrive from the main editor in main-frame
     * coordinates (sub-editors emit SplicePoint instead): a click
     * outside the splice exits it, then resolves the point against
     * the main measured. */
    Move.to_point(
      ~measured=CachedSyntax.measured(syntax_main),
      ~goal,
      Move.to_top(z),
    )
    |> return(Cant_move)
  | AdjustIndent(d, gate) =>
    if (gate == Action.AtBoundary && !at_line_leading_whitespace(z)) {
      /* a held shift during ordinary corrections must not dedent:
         fall through to plain backspace */
      go_unguarded(
        ~settings,
        ~statics,
        ~syntax,
        ~root,
        Action.Destruct(Local(Left, ByChar)),
        {
          zipper: z,
          col_target,
        },
      );
    } else {
      /* [syntax] is the splice's own there */
      Ok(
        Zipper.in_splice(adjust_indent_with_comments(~syntax, d), z),
      );
    }
  | Move(Goal(BindingSiteOfIndicatedVar))
      when Zipper.splice_context(z) != None =>
    /* what is bound outside a splice is found there */
    Indicated.ci_of(z, statics.info_map)
    |> Option.bind(~f=Language.Info.get_binding_site)
    |> Option.bind(
         ~f=Move.jump_to_id_anywhere(~projectors=syntax.projectors, z),
       )
    |> return(Cant_move)
  | Move(Goal(TileId(id))) =>
    Move.jump_to_id_anywhere(~projectors=syntax.projectors, z, id)
    |> return(Cant_move)
  | Move(d) =>
    Move.go(
      ~statics=statics.info_map,
      ~problem_ids=
        Sequence.append(
          /* A mark on syntax a projector folds away is reached at the
             projector. */
          Sequence.filter_map(
            Sequence.of_list(statics.error_ids @ statics.warning_ids),
            ~f=
              ErrorSites.located(
                ~info_map=statics.info_map,
                ~measured=CachedSyntax.measured(syntax),
              ),
          ),
          Sequence.filter_map(
            Sequence.of_list(Segment.holes(CachedSyntax.segment(syntax))),
            ~f=(g: Grout.t) =>
            g.shape == Convex ? Some(g.id) : None
          ),
        ),
      ~col_target=Option.value(col_target, ~default=0),
      ~measured=CachedSyntax.measured(syntax),
      ~refractor_rows=syntax.refractor_rows,
      d,
      z,
    )
    |> Option.map(~f=z' =>
         !settings.indentation_ux
           ? z'
           : (
             switch (d) {
             | Local(dir, ByChar) => Move.skip_indent(dir, z')
             | Vertical(_, ByChar)
             | Line(Left) => Move.skip_indent(Direction.Right, z')
             | _ => z'
             }
           )
       )
    |> return(Cant_move)
  | Unselect(Some(d)) => Ok(Zipper.directional_unselect(d, z))
  | Unselect(None) =>
    /* at the selection's end, which may be inside a token */
    Ok(
      Selection.is_empty(z.selection)
        ? z : Move.pre_unselect(Line(Right), z),
    )
  | Select(Resize(Local(d, ByToken))) =>
    Select.local(d, z) |> return(Cant_select)
  | Select(Resize(Local(d, ByChar))) =>
    Select.local_by_char(d, z) |> return(Cant_select)
  | Select(Resize(Local(d, BySmart))) =>
    Select.local_smart(d, z) |> return(Cant_select)
  | Select(Resize(Vertical(d, chunkiness))) =>
    Select.vertical(
      ~col_target=Option.value(col_target, ~default=0),
      ~measured=CachedSyntax.measured(syntax),
      ~refractor_rows=syntax.refractor_rows,
      ~chunkiness,
      d,
      z,
    )
    |> return(Cant_select)
  | Select(Resize(Start)) => Ok(Select.to_start(z))
  | Select(Resize(End)) => Ok(Select.to_end(z))
  | Select(Resize(Line(d))) =>
    Select.to_linebreak(d, z) |> return(Cant_select)
  | Select(Resize(Point(goal, _))) when Zipper.splice_context(z) != None =>
    /* Shift-click/drag from inside a splice to the main editor:
     * selections across the splice boundary are not supported, so exit
     * the splice and land the caret at the point instead. */
    Move.to_point(
      ~measured=CachedSyntax.measured(syntax_main),
      ~goal,
      Move.to_top(z),
    )
    |> return(Cant_select)
  | Select(Resize(Point(goal, override))) =>
    /* Mouse drag obeys the "Character-level mouse" setting by default
     * (off → smart, on → char). The drag handler may pass an explicit
     * `Some(chunkiness)` to override — e.g. Alt+drag on Mac (Ctrl+drag
     * on PC) selects the opposite chunkiness. */
    let chunkiness: Action.chunkiness =
      Option.value(
        override,
        ~default=settings.selection_chunkiness ? ByChar : BySmart,
      );
    Select.to_point(
      ~chunkiness,
      ~measured=CachedSyntax.measured(syntax),
      ~goal,
      z,
    )
    |> return(Cant_select);
  | Select(Resize(SplicePoint(splice_id, goal))) =>
    switch (CachedSyntax.splice_opt(splice_id, syntax)) {
    | None => Error(Cant_select)
    | Some(splice) when Zipper.splice_context(z) == Some(splice_id) =>
      /* Drag within the splice the caret is already in: resolve against
       * the splice's own frame, with the same chunkiness as a drag in
       * the editor (smart unless "Character-level mouse" is on), so a
       * drag over a revealed livelit model selects whole tiles too.
       * local_smart steps the zipper, which cannot leave the splice;
       * only the goal comparison reads the layout, the splice's own.
       * (SplicePoint carries no override, so Alt/Ctrl+drag is not
       * honoured here.) */
      Select.to_point(
        ~chunkiness=settings.selection_chunkiness ? ByChar : BySmart,
        ~measured=splice.measured,
        ~goal,
        z,
      )
      |> return(Cant_select)
    | Some(splice) =>
      /* Drag/shift-click that starts outside this splice: land the caret
       * at the point instead. Selections across splice boundaries are
       * not yet supported. */
      Move.to_splice_point(
        ~measured=splice.measured,
        ~projectors=syntax.projectors,
        ~splice_id,
        ~goal,
        z,
      )
      |> return(Cant_select)
    }
  | Select(Resize(Goal(_))) => failwith("Select not implemented for goals")
  | Select(All) => Ok(Select.all(z))
  | Select(PointToPoint((p1, p2))) =>
    /* Precise range selection from two exact points — always char-level
     * regardless of the smart-selection setting. Smart rounding would
     * overshoot the intended endpoints. */
    z
    |> Move.to_point(~measured=CachedSyntax.measured(syntax), ~goal=p1)
    |> Option.bind(~f=z =>
         Select.to_point(
           ~chunkiness=ByChar,
           ~measured=CachedSyntax.measured(syntax),
           ~goal=p2,
           z,
         )
       )
    |> return(Cant_select)
  | Select(Term(Current)) =>
    Select.select_enclosing_term(
      syntax.term_data,
      CachedSyntax.measured(syntax),
      statics.info_map,
      z,
    )
    |> return(Cant_select)
  | Select(Smart(n)) =>
    Select.smart(syntax.term_data, statics.info_map, n, z)
    |> return(Cant_select)
  | Select(Term(Id(id, d))) =>
    switch (
      Select.term(
        ~defs_exclude_bodies=false,
        ~case_rules=false,
        syntax.term_data,
        id,
        z,
      )
    ) {
    | Some(z) => Ok(d == Right ? z : Zipper.toggle_focus(z))
    | None => Error(Cant_select)
    }
  | Select(Tile(Current)) => Select.current_tile(z) |> return(Cant_select)
  | Select(Tile(Id(id, d))) =>
    switch (Select.tile(id, z)) {
    | Some(z) => Ok(d == Right ? z : Zipper.toggle_focus(z))
    | None => Error(Cant_select)
    }
  | Select(ToggleFocus) => Ok(Zipper.toggle_focus(z))
  | Select(SetFocus(d)) => Ok(Zipper.set_focus(z, d))
  | Destruct(d) =>
    /* see Cut: fires only on completion-by-deletion */
    let join =
      switch (d) {
      | Local(Left, ByChar) when settings.indentation_ux =>
        switch (indent_join_run(z)) {
        | Some((n, lb_id)) =>
          /* width gate: see indent_join_run */
          let level =
            Indentation.level_of(
              ~target_id=lb_id,
              Zipper.unselect_and_zip(z),
            );
          n <= level ? Some(n) : None;
        | None => None
        }
      | _ => None
      };
    switch (join) {
    | Some(_) =>
      /* indentation + linebreak go in one action (one undo step).
         Adaptive: destruct's own whitespace cleanup can consume more
         than one piece per call, so re-inspect the left neighbor each
         step instead of counting. */
      let left_neighbor = (z: Zipper.t) =>
        switch (fst(z.relatives.siblings) |> List.rev) {
        | [Piece.Secondary(w), ..._] =>
          Secondary.is_space(w)
            ? `Space : Secondary.is_linebreak(w) ? `Linebreak : `Other
        | _ => `Other
        };
      let rec del_run = (~fuel=10000, z) =>
        fuel <= 0
          ? Some(z)
          : (
            switch (left_neighbor(z)) {
            | `Space =>
              Option.bind(
                Destruct.go(d, z, ~root),
                ~f=del_run(~fuel=fuel - 1),
              )
            | `Linebreak => Destruct.go(d, z, ~root)
            | `Other => Some(z)
            }
          );
      LocalReformat.around(~enabled=settings.auto_reindent, z, z =>
        del_run(z) |> Option.map(~f=maybe_reassoc)
      )
      |> return(Cant_destruct);
    | None =>
      let comment_join =
        switch (d, settings.indentation_ux, comment_indent_prefix(z)) {
        | (Local(Left, ByChar), true, Some((prefix, spaces, suffix))) =>
          let indent =
            if (String.contains(prefix, '\n')) {
              Token.leading_spaces(
                List.last_exn(String.split(prefix, ~on='\n')),
              );
            } else {
              switch (Zipper.generalized_neighbor(Right, z)) {
              | Some(p) =>
                Measured.find_p(p, CachedSyntax.measured(syntax)).origin.col
              | None => 0
              };
            };
          if (String.length(spaces) <= indent) {
            Insert.replace_shard_inplace(Right, prefix ++ suffix, z, ~root)
            |> Option.map(
                 ~f=Zipper.Caret.set(Inner(Token.length(prefix) - 1)),
               );
          } else {
            None;
          };
        | _ => None
        };
      switch (comment_join) {
      | Some(z) => Ok(z)
      | None =>
        LocalReformat.around(~enabled=settings.auto_reindent, z, z =>
          Destruct.go(d, z, ~root) |> Option.map(~f=maybe_reassoc)
        )
        |> return(Cant_destruct)
      };
    };
  | Insert(char) =>
    LocalReformat.around(~enabled=settings.auto_reindent, z, z =>
      z
      |> Insert.go(char, ~ci=Indicated.ci_of(z, statics.info_map), ~root)
      |> Option.map(~f=maybe_reassoc)
    )
    |> return(Cant_insert)
  | ApplyCompletion(Next) =>
    switch (
      CompletionQuery.chip_at_caret(z)
      |> Option.bind(_, ~f=CompletionQuery.tab_text(z))
    ) {
    | None => Error(Cant_put_down)
    | Some(text) =>
      /* Parse the short completion with its leading hole as a marker TILE:
         ordinary regrouting would move an implicit hole ahead of the user's
         spaces. Restore protected holes and the new marker after all shards
         have landed, leaving any pre-existing literal marker tiles alone. */
      let old_markers = ref([]);
      let _ =
        ZipperBase.MapPiece.go(
          p => {
            switch (p) {
            | Tile({ id, form: Tok(marker), _ })
                when marker == Token.implicit_hole_marker =>
              old_markers := [id, ...old_markers^]
            | _ => ()
            };
            [p];
          },
          z,
        );
      /* Preserve the positions of existing operand holes and their spaces
         on both sides of the caret while the parser reassembles the tile. */
      let protect_right = CompletionQuery.accepts_right_hole(z);
      let protect =
        List.map(
          ~f=
            fun
            | Piece.Grout({ id, shape: Convex }) =>
              Piece.Tile({
                id,
                form: Tok(Token.implicit_hole_marker),
                sort: Exp,
                shards: [0],
                children: [],
              })
            | p => p,
        );
      LocalReformat.around(
        ~enabled=settings.auto_reindent,
        z,
        z => {
          let (l, r) = z.relatives.siblings;
          let z = {
            ...z,
            relatives: {
              ...z.relatives,
              siblings: (protect(l), protect_right ? protect(r) : r),
            },
          };
          Parser.to_zipper(~root, ~zipper_init=z, text)
          |> Option.map(
               ~f=
                 ZipperBase.MapPiece.go(p =>
                   switch (p) {
                   | Tile({ id, form: Tok(marker), _ })
                       when
                         String.equal(marker, Token.implicit_hole_marker)
                         && !List.mem(old_markers^, id, ~equal=Id.equal) => [
                       Piece.Grout({
                         id,
                         shape: Convex,
                       }),
                     ]
                   | p => [p]
                   }
                 ),
             );
        },
      )
      |> return(Cant_put_down);
    }
  | ApplyCompletion(All) => Ok(Materialize.all(z, ~root))
  | ApplyCompletion(One(id)) =>
    Materialize.one(z, ~root, id)
    |> Result.of_option(~error=Action.Failure.Cant_put_down)
  | Put_down =>
    LocalReformat.around(~enabled=settings.auto_reindent, z, z =>
      Zipper.put_down(z, ~root)
      |> Option.map(~f=space_put_down_boundary)
      |> Option.map(~f=maybe_reassoc)
    )
    |> return(Cant_put_down)
  | Probe(a) => Ok(ProbePerform.go(~statics, ~syntax, a, z))
  | Format(Indent) => Ok(reindent_zipper(z))
  | ToggleLineComment =>
    /* uncommenting can restore delimiters that complete enclosing
       forms; the comment-out direction leaves the trigger silent */
    LocalReformat.around(~enabled=settings.auto_reindent, z, z =>
      Comment.go(z, ~root)
    )
    |> return(Cant_destruct)
  | Structural(a) =>
    /* the editor's statics stand in for the tool's initial pass when they
       describe this very program (CachedStatics.for_zipper); the new
       program's statics are computed once and offered to the editor */
    let run =
      switch (CachedStatics.for_zipper(~settings, z, statics)) {
      | Some(initial) when initial.info_map != Language.Id.Map.empty =>
        CompositionGo.Public.go_with_editor_statics(~settings, ~initial)
      | _ => CompositionGo.Public.go
      };
    /* agent edits funnel pasted code through introduce with indentation
       stripped; re-indent new lines like user Paste */
    let before = LocalReformat.snapshot(~enabled=settings.auto_reindent, z);
    let before_pieces =
      LocalReformat.snapshot_pieces(~enabled=settings.auto_reindent, z);
    switch (run(~syntax, ~z, ~a)) {
    | Ok(z) =>
      Ok(
        z
        |> LocalReformat.go(~before)
        |> LocalReformat.go_region(~before_pieces),
      )
    | Error(_) as e => e
    };
  };
};

/* A livelit's model, revealed as syntax under its GUI (the eye), is
   read-only: it is selected and navigated as any code, but changed only
   through the GUI, whose commits rewrite it (ProjectorPerform.SetTerm).
   Text edits to a model -- its splice refs especially -- can only break or
   re-point what the livelit's own update keeps consistent. The caret is in
   the model when the innermost splice around it is the revealed syntax
   itself, the splice directly under a livelit showing its syntax; a cell
   of the GUI is a splice nested deeper, and stays editable. */
let in_revealed_model = (z: Zipper.t): bool => {
  let rec innermost_splice = (ancestors: Ancestors.t) =>
    switch (ancestors) {
    | [] => false
    | [(Ancestor.Splice(_), _), (Ancestor.Projector(pa), _), ..._] =>
      pa.show_syntax && pa.kind == Language.ProjectorKind.Livelit
    | [(Ancestor.Splice(_), _), ..._] => false
    | [_, ...rest] => innermost_splice(rest)
    };
  innermost_splice(z.relatives.ancestors);
};

/* The edits refused there: everything Action.is_edit counts but projector
   actions (the GUI's own commits, the eye) and probes, which change no
   text. */
let changes_text = (a: Action.t): bool =>
  switch (a) {
  | Project(_)
  | Probe(_) => false
  | a => Action.is_edit(a)
  };

let go =
    (
      ~settings: Language.CoreSettings.t,
      ~statics: CachedStatics.t,
      ~syntax: CachedSyntax.t,
      ~root,
      a: Action.t,
      state: state,
    )
    : Action.Result.t(Zipper.t) =>
  changes_text(a) && in_revealed_model(state.zipper)
    ? Error(
        Composition_action_failure(
          "a livelit's model is read-only while its syntax is shown: change it with the livelit",
        ),
      )
    : go_unguarded(~settings, ~statics, ~syntax, ~root, a, state);
