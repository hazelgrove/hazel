open Util;
open Poly;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type state = {
  zipper: Zipper.t,
  col_target: option(int),
};

/* What settling and layout still need from the edit. */
type edit_origin =
  | Ordinary
  | Deletion(option(Id.t))
  | CachedPaste(Segment.t);

let edited = z => (z, Ordinary);
let ok = z => Ok(edited(z));
let return = (error: Action.Failure.t, z: option(Zipper.t)) =>
  switch (z) {
  | Some(z) => ok(z)
  | None => Error(error)
  };

let adjacent_tile = (d, rs) =>
  Option.bind(Relatives.neighbor(~skip_gaps=true, d, rs), ~f=Piece.is_tile);

let shard_token = t => Tile.token(t, Tile.l_shard(t));

/* When trailing padding separates an inserted delimiter from a
   word, operator or closing bracket on the right (including across gaps,
   which Settle.recut joins symbols across), place that space ahead of
   typing so letters or symbols never merge into the neighbor. */
let has_merging_right_token = (z: Zipper.t): bool =>
  Option.exists(
    adjacent_tile(Right, z.relatives),
    ~f=t => {
      let tok = shard_token(t);
      Token.is_wordish(tok)
      || Token.is_potential_operator(tok)
      || Token.is_closing_bracket(tok);
    },
  );

let prepend_right_space = (z: Zipper.t): (Id.t, Zipper.t) => {
  let id = Id.mk();
  (
    id,
    Zipper.update_siblings(
      ((l, r)) => (l, [Piece.secondary(Secondary.mk_space(id)), ...r]),
      z,
    ),
  );
};

/* Put down the missing delimiter as text. Find what touches it before
   typing can make a neighbor part of the same word or form. */
let put_down = (z: Zipper.t, ~root) => {
  open OptUtil.Syntax;
  let* target = z.caret == Outer ? Zipper.missing_shards_hd(z) : None;
  /* Keep the target chosen by Tab, and put back the selected text
     before looking at either side of the insertion. */
  let z = Move.unselect_at_focus(z);
  let token = t => Tile.token(t, Tile.l_shard(t));
  /* A gap has no text. Relatives.pop also sees a surrounding delimiter. */
  let rec pad = (d, rs) =>
    switch (Relatives.pop(d, rs)) {
    | Some((p, rest)) when Piece.is_gap(p) => pad(d, rest)
    | Some((Tile(t), _)) =>
      let (l, r) = d == Left ? (t, target) : (target, t);
      /* Empty brackets are meant to join, including braces. */
      !Token.is_opening_bracket(token(l))
      && SpaceNormalize.needs_space(
           ~sort_prev=l.sort,
           ~sort_next=r.sort,
           token(l),
           token(r),
         );
    | Some((Grout(_) | Secondary(_) | Projector(_), _))
    | None => false
    };
  let space = d => pad(d, z.relatives) ? " " : "";
  /* The fallback for a missing shard must also keep the delimiter
     out of a line comment, even across a zero-width hole. */
  let before = Option.is_some(Zipper.in_comment(z)) ? "\n" : space(Left);
  let after = space(Right);
  let pre_space = after == " " && has_merging_right_token(z);
  let z = pre_space ? snd(prepend_right_space(z)) : z;
  let keys =
    Token.to_list(before ++ shard_token(target) ++ (pre_space ? "" : after));
  let* z = Settle.type_text(keys, z, ~root);
  /* A blank inserted before the next word goes after the caret. */
  after == "" || pre_space ? Some(z) : Zipper.move(Left, z);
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
  || Zipper.in_leading_whitespace(z);

/* Backspace joins a visible line at its first content. Extra
   spaces typed by the user still go one at a time. */
let indent_join_run = (~program, ~new_member, z: Zipper.t) =>
  !Zipper.right_sibling_is_space(z)
  && Option.exists(Destruct.indentation(~program, ~new_member, z), ~f=snd);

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

/* Indent/dedent one level (2 spaces) for the caret's line, or every
   line intersecting the selection; dedent clamps at column 0. */
let adjust_indent = (d: Direction.t, z: Zipper.t): Zipper.t => {
  let first_line_lb = LocalReformat.governing_lb(z);
  let affected =
    Option.to_list(first_line_lb)
    @ all_lbs_in_seg(z.selection.content)
    |> Id.Set.of_list;
  let line0 = Option.is_none(first_line_lb);
  let indent = d == Direction.Right;
  /* The gap inside the single token {} has no piece at all. Give it
     the ordinary operand hole before indenting so the caret stays
     between the spaces and the hole. */
  let z =
    switch (z.relatives) {
    | { siblings: ([], []), ancestors: [] }
        when indent && Selection.is_empty(z.selection) =>
      Zipper.regrout(Left, z)
    | _ => z
    };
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
  let measured = syntax.measured;
  let focus = Zipper.Caret.point(measured, z);
  let anchor =
    Zipper.selection_anchor_point(measured, z)
    |> Option.value(~default=focus);
  let first = min(focus.row, anchor.row);
  let last = max(focus.row, anchor.row);
  let affected = row => row >= first && row <= last;
  let has_comment =
    Segment.exists_deep(
      ~f=
        (p: Piece.t) =>
          switch (p) {
          | Secondary(w) when Secondary.is_comment(w) =>
            let m = Measured.find_w(w, measured);
            m.last.row > m.origin.row
            && m.last.row >= first
            && m.origin.row <= last;
          | Tile(_)
          | Secondary(_)
          | Grout(_)
          | Projector(_) => false
          },
      syntax.segment,
    );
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
        [Piece.mk_secondary(w.id, text), ...level(rest)];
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
      clamped_comments: z.clamped_comments,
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
let reindent_zipper = (~root=Sort.Exp, z: Zipper.t): Zipper.t => {
  let before = Zipper.unselect_and_zip(z);
  let indent_map = Indentation.level_map(~root, before);
  ZipperBase.MapSegment.go(
    Indentation.fix_indentation_in_segment(indent_map),
    z,
  )
  |> LocalReformat.follow_comments(~before);
};

/* When formatting replaces the whitespace separating the caret from a
   keyword, keep the next letter on the other side of the remaining blank. */
let keep_keyword_space = (~before: Zipper.t, z: Zipper.t) => {
  let beside = (z, d, f) =>
    Option.exists(Zipper.generalized_neighbor(d, z), ~f);
  let keyword = (z, d) =>
    Option.exists(Zipper.neighbor_token(d, z), ~f=Language.Token.is_keyword);
  let across = d => {
    let other = Direction.toggle(d);
    if (beside(before, d, Piece.is_whitespace)
        && keyword(z, d)
        && beside(z, other, Piece.is_whitespace)) {
      Zipper.move(other, z)
      |> Option.map(~f=moved
           /* One separator between two keywords has no safe interior.
              Keep a space on the caret's original side as well. */
           =>
             keyword(moved, other)
               ? Zipper.replace_selected(
                   other,
                   [Piece.Secondary(Secondary.mk_space(Id.mk()))],
                   z,
                 )
               : moved
           );
    } else {
      None;
    };
  };
  if (before.caret == Outer
      && z.caret == Outer
      && Selection.is_empty(before.selection)
      && Selection.is_empty(z.selection)) {
    List.find_map([Direction.Left, Right], ~f=across)
    |> Option.value(~default=z);
  } else {
    z;
  };
};

/* The action that `a` stands for where the caret is, and what it acts on */
let resolve =
    (~settings: Language.CoreSettings.t, ~root, a: Action.t, z: Zipper.t)
    : (Action.t, Zipper.t) =>
  switch (a) {
  | Format(Preferred) => (
      switch (settings.format_shortcut) {
      | Nothing => Copy
      | Indent => Format(Indent)
      | Spaces => Format(Spacing)
      | Breaks => Format(Pretty)
      },
      z,
    )
  /* a held shift during ordinary corrections must not dedent:
     fall through to plain backspace */
  | AdjustIndent(_, AtBoundary) when !at_line_leading_whitespace(z) => (
      Destruct(Local(Left, ByChar)),
      z,
    )
  /* What the assistant suggests is text for the place of the caret, as text
     pasted there: it can go on with a word, or be a form's next delimiter. */
  | Buffer(Accept) when z.selection.mode == Buffer(Parsed) => (
      Paste(
        Printer.of_segment(~holes="", ~concave_holes="", z.selection.content),
      ),
      Buffer.buffer_clear(z),
    )
  | Paste(clipboard) =>
    let clipboard = StringUtil.unix_linebreaks(clipboard);
    /* Snapshot the kept characters only once. The comment indenter
       identifies pasted pieces by the ids absent from that snapshot. */
    let z =
      Zipper.has_char_selection(z)
      && !(
           String.contains(clipboard, '\n')
           && Zipper.within_string_or_label(z)
         )
        ? Zipper.normalize_and_destroy_selection(z, ~root) : z;
    (Paste(clipboard), z);
  | Reparse
  | Buffer(_)
  | Copy
  | Cut
  | Project(_)
  | Move(_)
  | Select(_)
  | Unselect
  | Destruct(_)
  | Insert(_)
  | Put_down
  | ApplyCompletion(_)
  | Introduce
  | Probe(_)
  | Format(_)
  | AdjustIndent(_)
  | ToggleLineComment
  | Structural(_) => (a, z)
  };

/* A walk across a module takes its tiles apart and puts them back
   together. Keep the parser's original pieces on the new
   caret path. Piece.equal ignores ids, so compare the entire piece. */
let keep_crossed = (terms, d: Action.move, z) =>
  switch (d) {
  | Point(_)
  | Start
  | End
  | Goal(Hole(_)) =>
    let keep = p =>
      switch (TermData.root_piece(Piece.id(p), terms)) {
      | Some(old) when phys_equal(old, p) || Poly.equal(old, p) => old
      | _ => p
      };
    Zipper.map_segments(ListUtil.map_keep(keep), z);
  | Goal(TileId(_) | NextProblem(_) | BindingSiteOfIndicatedVar)
  | Local(_)
  | Vertical(_)
  | Line(_) => z
  };

/* What `a` does to the code. An edit is not settled yet (Settle). */
let act =
    (
      ~has_hash,
      ~completion,
      ~program,
      ~settings: Language.CoreSettings.t,
      ~statics: CachedStatics.t,
      ~syntax: CachedSyntax.t,
      ~root,
      a: Action.t,
      { zipper: z, col_target }: state,
    )
    : Action.Result.t((Zipper.t, edit_origin)) => {
  /* Count the same automatic spaces that Enter put before a closing brace. */
  let new_member = settings.auto_reindent;
  let destruct = d =>
    Destruct.go(~program, ~new_member, d, z, ~root)
    |> Option.map(~f=((z, id)) => (z, Deletion(id)))
    |> Result.of_option(~error=Action.Failure.Cant_destruct);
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
    text_in_string(~elaborated=statics.elaborated, z, clipboard)
    |> return(CantPaste)
  | Insert(char)
      when String.contains(char, '\n') && Zipper.within_string_or_label(z) =>
    text_in_string(~elaborated=statics.elaborated, z, char)
    |> return(Cant_insert)
  | Paste(clipboard) =>
    let clipboard = Unicode.nfc_outside_strings(clipboard);
    let blocker =
      lazy(Parser.fast_paste_blocker(~has_hash, clipboard, z, ~root));
    switch (Parser.try_segment_paste(~blocker, clipboard, z, ~root)) {
    | Some((z, segment)) => Ok((z, CachedPaste(segment)))
    | None =>
      /* console-visible paste telemetry (dev): which parser ran and why */
      let n = string_of_int(String.length(clipboard)) ++ " chars";
      switch (Parser.fast_paste(~blocker, clipboard, z, ~root)) {
      | Ok(z) =>
        print_endline("FastParse paste (" ++ n ++ "): linear path");
        ok(z);
      | Error(why) =>
        print_endline("FastParse paste fallback (" ++ n ++ "): " ++ why);
        (
          Parser.can_splice_paste(~blocker, z)
            ? Parser.splice_paste(clipboard, z, ~root)
            /* Typed over what is selected, a bracket or a quote would go
               around it, which pasted text replaces. Read the first key
               before joining the two sides. Otherwise replacing the space in
               `hint a` starts by turning the keyword into `hinta`. */
            : Parser.to_zipper(
                ~root,
                ~zipper_init=
                  Selection.is_empty(z.selection)
                    ? z : Zipper.normalize_and_destroy_selection(z, ~root),
                clipboard,
              )
        )
        |> return(CantPaste);
      };
    };
  | Cut =>
    /* System clipboard handling is done in Page.view handlers. */
    destruct(Local(Left, ByChar))
  | Copy =>
    /* System clipboard handling itself is done in Page.view handlers.
     * This doesn't change state but is included here for logging purposes */
    ok(z)
  | Reparse =>
    /* This serializes the current editor to text, resets the current
       editor, and then deserializes. It is intended as a (tactical)
       nuclear option for weird missing-shard states */
    Parser.to_zipper(
      ~root,
      ~loading=true,
      ~zipper_init=Zipper.init(),
      Printer.of_zipper(~holes="", z),
    )
    |> return(CantReparse)
  /* `resolve` leaves none */
  | Format(Preferred) => ok(z)
  | Format((Indent | Spacing) as kind) =>
    /* Spacing can move the first unfinished opener. Check the final
       layout, including within-line spacing, against the original. */
    let render = z => {
      let indented = reindent_zipper(~root, z);
      if (kind == Indent) {
        indented;
      } else {
        CaretPreserving.transform(
          indented,
          SpaceNormalize.go_with_comments(~canonicalize=true),
        )
        |> LocalReformat.keep_inner_caret(~before=indented);
      };
    };
    PrettySegment.try_layout(~segment=MakeTerm.semantic_source, render, z)
    |> Option.map(~f=keep_keyword_space(~before=z))
    |> return(CantFormat);
  | Format(Pretty) =>
    /* SpaceNormalize first: a no-op on parsed buffers (they can't
       contain bare glom junctions) but repairs the glom junctions in
       synthesized segments (agent/structural edits) so prettify is
       safe to run on them. */
    CaretPreserving.try_transform(z, seg =>
      seg |> SpaceNormalize.go_with_comments |> PrettySegment.try_prettify
    )
    |> Option.map(~f=LocalReformat.keep_inner_caret(~before=z))
    |> Option.map(~f=keep_keyword_space(~before=z))
    |> return(CantFormat)
  | Buffer(a) =>
    Buffer.go(
      ~ci=Indicated.ci_for_completion(z, statics.info_map),
      a,
      z,
      ~root,
    )
    |> Result.map(~f=edited)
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
    |> Result.map(~f=edited)
  | AdjustIndent(d, _) => ok(adjust_indent_with_comments(~syntax, d, z))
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
                ~measured=syntax.measured,
              ),
          ),
          Sequence.filter_map(
            Sequence.of_list(Segment.holes(syntax.segment)), ~f=(g: Grout.t) =>
            g.shape == Convex ? Some(g.id) : None
          ),
        ),
      ~col_target=Option.value(col_target, ~default=0),
      ~measured=syntax.measured,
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
    |> Option.map(~f=keep_crossed(syntax.term_data, d))
    |> return(Cant_move)
  | Unselect => ok(Move.unselect_at_focus(z))
  /* A suggestion can shrink as it is accepted, but growing it would
     put the user's own code in the part that Clear discards. */
  | Select(Resize(Local(Left, _))) when z.selection.mode == Buffer(Parsed) =>
    ok(z)
  | Select(Resize(Local(d, size))) =>
    Select.local(size, d, z) |> return(Cant_select)
  | Select(Resize(Vertical(d, chunkiness))) =>
    Select.vertical(
      ~col_target=Option.value(col_target, ~default=0),
      ~measured=syntax.measured,
      ~refractor_rows=syntax.refractor_rows,
      ~chunkiness,
      d,
      z,
    )
    |> return(Cant_select)
  | Select(Resize(Start)) => ok(Select.to_start(z))
  | Select(Resize(End)) => ok(Select.to_end(z))
  | Select(Resize(Line(d))) =>
    Select.to_linebreak(d, z) |> return(Cant_select)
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
    Select.to_point(~chunkiness, ~measured=syntax.measured, ~goal, z)
    |> return(Cant_select);
  | Select(Resize(Goal(_))) => failwith("Select not implemented for goals")
  | Select(All) => ok(Select.all(z))
  | Select(PointToPoint((p1, p2))) =>
    /* Precise range selection from two exact points — always char-level
     * regardless of the smart-selection setting. Smart rounding would
     * overshoot the intended endpoints. Start from a bare caret, as a
     * click does, so offsets inside the previous range stay with their
     * own tokens when the walk to p1 begins. */
    z
    |> Move.unselect_at_focus
    |> Move.to_point(~measured=syntax.measured, ~goal=p1)
    |> Option.bind(~f=z =>
         Select.to_point(
           ~chunkiness=ByChar,
           ~measured=syntax.measured,
           ~goal=p2,
           z,
         )
       )
    |> return(Cant_select)
  | Select(Term(Current)) =>
    Select.select_enclosing_term(
      syntax.term_data,
      syntax.measured,
      statics.info_map,
      z,
    )
    |> return(Cant_select)
  | Select(Smart(clicks, side)) =>
    Select.smart(syntax.term_data, statics.info_map, ~side, clicks, z)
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
    | Some(z) => ok(d == Right ? z : Zipper.toggle_focus(z))
    | None => Error(Cant_select)
    }
  | Select(Tile(Current)) => Select.current_tile(z) |> return(Cant_select)
  | Select(Tile(Id(id, d))) =>
    switch (Select.tile(id, z)) {
    | Some(z) => ok(d == Right ? z : Zipper.toggle_focus(z))
    | None => Error(Cant_select)
    }
  | Select(ToggleFocus) => ok(Zipper.toggle_focus(z))
  | Select(SetFocus(d)) => ok(Zipper.focus_on(d, z))
  | Destruct(d) =>
    switch (d) {
    | Local(Left, ByChar)
        when
          settings.indentation_ux && indent_join_run(~program, ~new_member, z) =>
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
      let delete_space = z =>
        Destruct.go(~program, ~new_member, d, z, ~root) |> Option.map(~f=fst);
      let rec del_run = (~fuel=10000, z) =>
        fuel <= 0
          ? Some(z)
          : (
            switch (left_neighbor(z)) {
            | `Space =>
              Option.bind(delete_space(z), ~f=del_run(~fuel=fuel - 1))
            | `Linebreak => delete_space(z)
            | `Other => Some(z)
            }
          );
      del_run(z) |> return(Cant_destruct);
    | Local(_)
    | Line(_) =>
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
              | Some(p) => Measured.find_p(p, syntax.measured).origin.col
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
      | Some(z) => ok(z)
      | None => destruct(d)
      };
    }
  | Insert(char) =>
    z
    |> Insert.key(~auto_reindent=settings.auto_reindent, char, ~root)
    |> return(Cant_insert)
  | ApplyCompletion(Next) =>
    /* Keep the caret in front of an accepted member separator so
       the next key fills the inner definition's body. */
    let finish = (separator, result) =>
      (
        switch (separator) {
        | None => result
        | Some(token) =>
          result
          |> Option.bind(~f=z => Settle.type_text([token], z, ~root))
          |> Option.bind(~f=Move.by_char(Left))
        }
      )
      |> return(Cant_put_down);
    switch (completion) {
    | None => Error(Cant_put_down)
    | Some((z, partner, `Plain(text), separator)) =>
      Settle.type_text(~partner?, Token.to_list(text), z, ~root)
      |> finish(separator)
    | Some((
        z,
        partner,
        `ProtectHoles(text, after, protect_right),
        separator,
      )) =>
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
      let (mark, restore) =
        Zipper.hole_markers(
          ~protect=_ => true,
          ~added=id => !List.mem(old_markers^, id, ~equal=Id.equal),
          (),
        );
      let protect = List.map(~f=mark);
      let (l, r) = z.relatives.siblings;
      let pre_space = after == " " && has_merging_right_token(z);
      /* When a leading hole is being supplied at the caret, an immediate
         grout on the right is that left-side operand hole (not a trailing
         hole after the delimiter): leave it unprotected so its probe
         stays on the left side of the delimiter. */
      let has_leading_hole =
        String.is_substring(text, ~substring=Token.implicit_hole_marker);
      let r_protected =
        if (!protect_right) {
          r;
        } else {
          switch (r) {
          | [Piece.Grout(_) as g, ...rest] when has_leading_hole => [
              g,
              ...protect(rest),
            ]
          | [Piece.Grout(_) | Tile(_) | Secondary(_) | Projector(_), ..._]
          | [] => protect(r)
          };
        };
      let protected_z = {
        ...z,
        relatives: {
          ...z.relatives,
          siblings: (protect(l), r_protected),
        },
      };
      let (space_id, protected_z) =
        if (pre_space) {
          let (id, z) = prepend_right_space(protected_z);
          (Some(id), z);
        } else {
          (None, protected_z);
        };
      let type_part = (~partner=?, text, z) =>
        Settle.type_text(
          ~partner?,
          ~auto_indent=false,
          ~defer_triggers=true,
          Token.to_list(text),
          z,
          ~root,
        );
      /* A trigger reads the syntax immediately left of the caret.
         Restore the holes before it runs, and let it see the delimiter
         before stepping past or typing any padding that would hide it.
         Without padding Perform.settle already runs the trigger at the
         delimiter. */
      type_part(~partner?, text, Settle.step(~was=z, protected_z, ~root))
      |> Option.bind(~f=z => {
           let z = restore(z);
           switch (space_id) {
           | Some(id) =>
             Move.jump_to_side_of_id(Right, Settle.trigger(z, ~root), id)
           | None =>
             after == ""
               ? Some(z) : type_part(after, Settle.trigger(z, ~root))
           };
         })
      |> finish(separator);
    };
  | ApplyCompletion(All) => ok(Materialize.all(z, ~root))
  | ApplyCompletion(One(id)) =>
    Materialize.one(z, ~root, id) |> return(Cant_put_down)
  | Put_down => put_down(z, ~root) |> return(Cant_put_down)
  | Probe(a) => ok(ProbePerform.go(~statics, ~syntax, a, z))
  | ToggleLineComment => Comment.go(z, ~root) |> return(Cant_destruct)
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
    run(~syntax, ~z, ~a) |> Result.map(~f=edited);
  };
};

/* Ask once for the paste gate, indentation and reassociation. */
let writes_hash = (a: Action.t) =>
  switch (a) {
  /* One key can be a hash with marks on it, as in a keycap emoji. */
  | Insert(text)
  | Paste(text) => Language.QuotedText.has_hash(text)
  | _ => false /* Other commands change delimiters as pieces. */
  };

/* The indentation to give what `a` completed or put in, from what the code is
   before. That changes only whitespace, in which no form or sort can change. */
let reformat =
    (
      ~has_hash,
      ~root,
      ~origin,
      ~settings: Language.CoreSettings.t,
      a: Action.t,
      z: Zipper.t,
    )
    : (Zipper.t => Zipper.t) => {
  let pieces_before = () =>
    LocalReformat.snapshot_pieces(~enabled=settings.auto_reindent, z);
  /* Any edit can complete a form, a deletion too: removing junk between split
     shards lets them come together. */
  let completed = (~before_pieces=None, ()) =>
    LocalReformat.go(
      ~before_pieces,
      ~root,
      ~before=LocalReformat.snapshot(~enabled=settings.auto_reindent, z),
    );
  /* Check leading delimiters once, after the edit has settled. This
     also handles completion reformatting, sharing its indentation map. */
  let delimiters = (~before_pieces=None, edit) =>
    LeadingDelimiter.after_edit(
      ~before_pieces,
      ~root,
      ~enabled=settings.auto_reindent,
      ~edit,
      ~before=z,
    );
  switch (a) {
  /* Enter makes room before a closer that was already there.
     Its new line has the margin chosen by Insert. */
  | Insert("\n")
      when
        settings.auto_reindent
        && Zipper.neighbor_token(Right, z) == Some("}") =>
    completed()
  | Insert(_) => delimiters(Typing)
  | Cut
  | Destruct(_) => delimiters(Deletion)
  | Buffer(Accept)
  | ApplyCompletion(_)
  | Put_down => delimiters(Completion)
  | Buffer(_)
  | ToggleLineComment => completed()
  /* pasted material carries its source indentation (the region trigger
     re-indents the pasted lines themselves) */
  | Paste(clipboard) =>
    let before_pieces = pieces_before();
    let comments =
      has_hash
      && Option.is_none(Zipper.in_comment(z))
      && String.contains(clipboard, '\n')
      && Zipper.equal_caret(z.caret, Outer)
        ? switch (origin) {
          /* A copied hole already occupied one display column when
             Printer.copied aligned the comment on the clipboard. */
          | CachedPaste(before) => LocalReformat.follow_comments(~before)
          | Ordinary
          | Deletion(_) => LocalReformat.follow_pasted_comments(~before=z)
          }
        : Fn.id;
    let completed = delimiters(~before_pieces, Paste);
    (z => z |> comments |> completed);
  | Structural(_) => completed(~before_pieces=pieces_before(), ())
  | Introduce
  | Reparse
  | Copy
  | Format(_)
  | AdjustIndent(_)
  | Project(_)
  | Probe(_)
  | Move(_)
  | Select(_)
  | Unselect => Fn.id
  };
};

/* What `a` made of the settled `was`, settled */
let settle =
    (
      ~has_hash,
      ~neighbours,
      ~grout_id,
      ~statics: CachedStatics.t,
      ~was: Zipper.t,
      ~root,
      a: Action.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  let settle = Settle.go(~writes_hash=has_hash, ~was, ~root);
  let trigger = z =>
    Settle.trigger(~ci=Indicated.ci_of(was, statics.info_map), z, ~root);
  switch (a) {
  /* Layout keeps the code. Structural edits and comments settle before
     computing statics or reselecting lines. A selection can cut through
     a form that would be reassembled across one of its ends. */
  | ToggleLineComment
  | Structural(_) when neighbours => settle(z)
  | AdjustIndent(_)
  | Format(_)
  | ToggleLineComment
  | Structural(_) => z
  /* Pieces released from a suggestion are edits. Settle them now,
     before another action can read the code or dismiss the rest. */
  | Select(Resize(Local(Right, _)))
      when was.selection.mode == Buffer(Parsed) =>
    settle(z)
  | Paste(_) =>
    /* What is pasted stands before the caret now, and is settled in itself,
       whichever way it was read. */
    let z = settle(~settled=fst(z.relatives.siblings), z) |> trigger;
    /* A paste into an empty editor or over the whole program has no
       surviving tiles. Avoid taking the pasted program apart. */
    switch (was.relatives) {
    | { ancestors: [], siblings: ([] | [Grout(_)], [] | [Grout(_)]) } => z
    | _ => Reassociate.preserve_ids(~was, `Paste, z)
    };
  | _ when !Action.is_edit(a) => z
  | Reparse
  | Buffer(_)
  | Copy
  | Cut
  | Project(_)
  | Move(_)
  | Select(_)
  | Unselect
  | Destruct(_)
  | Insert(_)
  | Put_down
  | ApplyCompletion(_)
  | Introduce
  | Probe(_) =>
    /* New holes go where text will come next. That is after the caret, but
       not where the edit works from left to right through what is there:
       deletes forward, or splits or encloses it. */
    let d: Direction.t =
      switch (a, was.caret, was.selection.content) {
      /* Deleting from inside to the edge leaves the rest of the token
         behind the key. Put a new hole on the side just deleted. */
      | (Destruct(Local(d, ByChar | BySmart)), Inner(_), [])
          when z.caret == Outer => d
      /* Deleting a selection works like Cut in either direction. */
      | (Destruct(Local(Right, _)), _, [])
      | (Insert(_), Inner(_), []) => Left
      | (Insert(c), _, [_, ..._]) when Token.is_string_or_comment_delim(c) =>
        Left
      | _ => Right
      };
    let was =
      switch (a) {
      /* Tab preserves the selection by unselecting at its focus; Settle
         must not treat the kept selection as deleted. */
      | Put_down
      | ApplyCompletion(Next) => Move.unselect_at_focus(was)
      | Reparse
      | Buffer(_)
      | Paste(_)
      | Copy
      | Cut
      | Project(_)
      | Move(_)
      | Select(_)
      | Unselect
      | Destruct(_)
      | Insert(_)
      | ApplyCompletion(All | One(_))
      | Introduce
      | Probe(_)
      | Format(_)
      | AdjustIndent(_)
      | ToggleLineComment
      | Structural(_) => was
      };
    let z =
      Settle.go(
        ~writes_hash=has_hash,
        ~was,
        ~root,
        ~d,
        ~grout_id?,
        ~deleted=
          switch (a) {
          | Destruct(_)
          | Cut => true
          | Reparse
          | Buffer(_)
          | Paste(_)
          | Copy
          | Project(_)
          | Move(_)
          | Select(_)
          | Unselect
          | Insert(_)
          | Put_down
          | ApplyCompletion(_)
          | Introduce
          | Probe(_)
          | Format(_)
          | AdjustIndent(_)
          | ToggleLineComment
          | Structural(_) => false
          },
        /* The hole that is introduced, as in `B(?)`, is to be filled. */
        ~merge_tokens=a != Introduce,
        z,
      );
    switch (a) {
    | Insert(_)
    | Put_down
    | Destruct(_)
    | Cut
    | ApplyCompletion(Next) => trigger(z)
    /* A plan restores the caret beside an existing piece. Landing
       after a call there does not mean its close was typed there. */
    | ApplyCompletion(All | One(_))
    | Reparse
    | Buffer(_)
    | Paste(_)
    | Copy
    | Project(_)
    | Move(_)
    | Select(_)
    | Unselect
    | Introduce
    | Probe(_)
    | Format(_)
    | AdjustIndent(_)
    | ToggleLineComment
    | Structural(_) => z
    };
  };
};

/* Saved rows belong only to live multiline comments. Any replacement
   can remove one, even when no delimiter moves on this edit. */
let prune_comments = (a, z: Zipper.t) =>
  switch (z.clamped_comments) {
  | [] => z
  | _ when !Action.is_edit(a) => z
  | saved =>
    let live = Indentation.comment_columns(Zipper.unselect_and_zip(z));
    {
      ...z,
      clamped_comments:
        List.filter(saved, ~f=((id, _, _)) => Id.Map.mem(live, id)),
    };
  };

/* A missing operand can precede all of its whitespace, as in
   'if?  then'. Keep the gap's id and the user's spaces, and put the
   caret between them. Relatives.pop sees the enclosing delimiters. */
let room_for_operand = (z: Zipper.t) => {
  let (l, r) = z.relatives.siblings;
  let (gap, rest) =
    switch (r) {
    | [Grout({ shape: Convex, _ }) as g, ...rest] => ([g], rest)
    | [
        Grout({ shape: Concave, _ }) | Secondary(_) | Projector(_) | Tile(_),
        ..._,
      ]
    | [] => ([], r)
    };
  /* Even without an operand hole, a letter at the landing site must
     start a new token instead of joining a neighboring word or '?'.
     Look across empty gaps, which have zero width in source text. */
  let needs_blank = (d, rs) =>
    Option.exists(
      adjacent_tile(d, rs),
      ~f=t => {
        let text = shard_token(t);
        Token.is_potential_operand(text)
        || !List.is_empty(gap)
        && CompletionQuery.spaced_delimiter(text);
      },
    );
  let space = () => Piece.secondary(Secondary.mk_space(Id.mk()));
  if (z.caret != Outer) {
    z;
  } else {
    let (l, rest) =
      if (needs_blank(Left, z.relatives)) {
        switch (rest) {
        | [s, ...r] when Piece.is_space(s) => (l @ [s], r)
        | _ => (l @ [space()], rest)
        };
      } else {
        (l, rest);
      };
    let right = {
      ...z.relatives,
      siblings: (l, rest),
    };
    let rest = needs_blank(Right, right) ? [space(), ...rest] : rest;
    Zipper.update_siblings(_ => (l, gap @ rest), z);
  };
};

/* A pane bounds the operands of a command. Its result still belongs
   to the program: put the pieces back before repairing syntax. */
type scope = {
  anchor: Language.Id.t,
  view: Zipper.t,
  layout: CachedSyntax.t,
  sort: Sort.t,
  put: Zipper.t => Zipper.t,
  neighbours: bool,
};

/* Putting an unchanged zipper back must preserve structural sharing.
   Clearing or replacing text also clears the probes it owned. */
let restore = (~syntax, scope, a: Action.t, was: Zipper.t, changed: Zipper.t) =>
  switch (scope) {
  | None => changed
  | Some({ anchor, view, layout, put, _ }) =>
    let refractors =
      switch (a) {
      | Reparse
      | Probe(RemoveAll) =>
        ProbePerform.remove_in(~syntax, anchor, layout.segment, view).
          refractors
      | Probe(
          ToggleManual | ToggleAuto | ToggleStatics | ShowSteps(_) | HideSteps |
          StepInto(_) |
          Pin(_),
        )
      | Buffer(_)
      | Paste(_)
      | Copy
      | Cut
      | Project(_)
      | Move(_)
      | Select(_)
      | Unselect
      | Destruct(_)
      | Insert(_)
      | Put_down
      | ApplyCompletion(_)
      | Introduce
      | Format(_)
      | AdjustIndent(_)
      | ToggleLineComment
      | Structural(_) => changed.refractors
      };
    let z =
      phys_equal(view.relatives, changed.relatives)
      && Zipper.equal_caret(view.caret, changed.caret)
      && phys_equal(view.selection, changed.selection)
        ? was : put(changed);
    /* The rest of this line can belong to another pane, or to the
       enclosing module. Keep it outside a line note, as for a wrap. */
    let z =
      switch (a) {
      | ToggleLineComment =>
        switch (Relatives.neighbor(~skip_gaps=true, Right, z.relatives)) {
        | Some(p) when !Piece.is_linebreak(p) =>
          let padding = Segment.closing_padding(z.selection.content);
          {
            ...z,
            relatives: Relatives.prepend(Right, padding, z.relatives),
          };
        | _ => z
        }
      | _ => z
      };
    {
      ...z,
      refractors,
    };
  };

/* A key on a single visible token can retype it, for example when
   opening a quote. Give it the same grammar as typing. A line or a
   run of spaces still has to be taken from the bounded editor. */
let token_edit = (a: Action.t, z: Zipper.t) => {
  let touches = d =>
    z.caret != Outer
    || Option.exists(Zipper.generalized_neighbor(d, z), ~f=p =>
         !Piece.is_whitespace(p)
       );
  Selection.is_empty(z.selection)
  && (
    switch (a) {
    | Destruct(Local(d, _)) => touches(d)
    | Cut => touches(Left)
    | Destruct(Line(_))
    | Reparse
    | Buffer(_)
    | Paste(_)
    | Copy
    | Project(_)
    | Move(_)
    | Select(_)
    | Unselect
    | Insert(_)
    | Put_down
    | ApplyCompletion(_)
    | Introduce
    | Probe(_)
    | Format(_)
    | AdjustIndent(_)
    | ToggleLineComment
    | Structural(_) => false
    }
  );
};

let perform =
    (~scope=?, ~settings, ~statics, ~syntax, ~root, a: Action.t, state: state)
    : Action.Result.t(Zipper.t) => {
  switch (a) {
  /* An image can give us no text. Refuse it before resolve removes
     a selection that starts or ends inside a token. */
  | Paste("") => Error(CantPaste)
  | _ =>
    let (sort, layout, view) =
      switch (scope) {
      | None => (root, syntax, state.zipper)
      | Some({ sort, layout, view, _ }) =>
        /* Probe ranges and comment columns belong to the whole program.
           The indicated token and deletion range still come from the pane. */
        let layout =
          switch (a) {
          | Probe(_)
          | Destruct(_) => syntax
          | Reparse
          | Buffer(_)
          | Paste(_)
          | Copy
          | Cut
          | Project(_)
          | Move(_)
          | Select(_)
          | Unselect
          | Insert(_)
          | Put_down
          | ApplyCompletion(_)
          | Introduce
          | Format(_)
          | AdjustIndent(_)
          | ToggleLineComment
          | Structural(_) => layout
          };
        let view =
          Selection.is_buffer(state.zipper.selection)
            ? view : Zipper.clear_buffer(view);
        (sort, layout, view);
      };
    let (a, z) = resolve(~settings, ~root=sort, a, view);
    let (scope, sort, layout, z) =
      Option.is_some(scope) && token_edit(a, z)
        ? (None, root, syntax, state.zipper) : (scope, sort, layout, z);
    let has_hash = writes_hash(a);
    let (scope, sort, layout, z, has_hash) =
      if (List.is_empty(state.zipper.refractors.manuals)
          || !Selection.is_empty(z.selection)) {
        (scope, sort, layout, z, has_hash);
      } else {
        /* Manual targets and the hash seam belong to the whole program.
           Keep the pane only if no invocation needs to be written out. */
        let resolved = Option.is_some(scope) ? state.zipper : z;
        let opened =
          Reassociate.before_hash(~writes_hash=has_hash, a, resolved);
        phys_equal(opened, resolved)
          ? (scope, sort, layout, z, has_hash)
          : (None, root, syntax, opened, true);
      };
    let program = Option.is_some(scope) ? state.zipper : z;
    /* The offered separator leaves the caret immediately before it,
       ready for the body. Only a single delimiter needs a target search. */
    let completion =
      switch (a) {
      | ApplyCompletion(Next) => CompletionQuery.next_input(z)
      /* All other commands work without a caret offer. */
      | _ => None
      };
    act(
      ~has_hash,
      ~completion,
      ~program=(root, program),
      ~settings,
      ~statics,
      ~syntax=layout,
      ~root=sort,
      a,
      {
        ...state,
        zipper: z,
      },
    )
    |> Result.map(~f=((changed, origin)) => {
         let grout_id =
           switch (origin) {
           | Deletion(id) => id
           | Ordinary
           | CachedPaste(_) => None
           };

         restore(~syntax, scope, a, state.zipper, changed)
         |> settle(
              ~has_hash,
              ~neighbours=Option.exists(scope, ~f=s => s.neighbours),
              ~grout_id,
              ~statics,
              ~was=state.zipper,
              ~root,
              a,
            )
         |> reformat(~has_hash, ~root, ~settings, ~origin, a, program)
         |> prune_comments(a)
         |> (
           switch (completion) {
           | Some((_, _, _, None)) => (
               after =>
                 Option.value_map(
                   Move.after_completion(~was=program, after),
                   ~default=after,
                   ~f=room_for_operand,
                 )
             )
           | Some((_, _, _, Some(_)))
           | None => Fn.id
           }
         );
       });
  };
};

/* The page owns the undo stack. Keep just the most recent toggle or
   closing pair here, so a literal inverse can also recover ids and
   projector settings that cannot be encoded in the text. */
let go =
    (~scope=?, ~settings, ~statics, ~syntax, ~root, a: Action.t, state: state) => {
  let was = state.zipper;
  /* Advancing across an existing close is a move. Settling it as an
     insertion can remove unrelated holes and arm a spurious inverse. */
  let a =
    switch (a, was.caret, was.selection.content) {
    | (Insert((")" | "#") as c), Inner(i), []) =>
      switch (Siblings.neighbor(Right, was.relatives.siblings)) {
      | Some(Secondary({ content: Comment(t), _ }))
          when
            Token.is_block(t)
            && String.equal(
                 snd(Token.split_nth(t, i + 1)),
                 c == ")" ? ")#" : "#",
               ) =>
        Action.Move(Local(Right, ByChar))
      /* Only a closed block comment right before its closing delimiter steps
         over the close; any other neighbor leaves the command unchanged. */
      | _ => a
      }
    /* Only typing ")" or "#" at an inner caret with no selection can advance
       across a block close; every other command runs as given. */
    | _ => a
    };
  let apply = () =>
    perform(~scope?, ~settings, ~statics, ~syntax, ~root, a, state);
  switch (a, was.reversal) {
  | (ToggleLineComment, Some((`Toggle, before))) => Ok(before)
  | (Insert("("), Some((`Hash, before))) when was.caret == Inner(0) =>
    /* The # just took the suffix into a line note. Put down the
       complete block at that same gap so the released code keeps
       its holes, targets and renderer settings. */
    let paired = {
      open OptUtil.Syntax;
      let* z =
        perform(
          ~settings,
          ~statics,
          ~syntax,
          ~root,
          Paste("#()#"),
          {
            ...state,
            zipper: before,
          },
        )
        |> Result.ok;
      let* z = Zipper.move(Left, z);
      Zipper.neighbor_token(Right, z) == Some("#()#")
        ? Some({
            ...z,
            caret: Inner(1),
            reversal: None,
          })
        : None;
    };
    switch (paired) {
    | Some(z) => Ok(z)
    | None =>
      apply()
      |> Result.map(~f=(z: Zipper.t) =>
           {
             ...z,
             reversal: None,
           }
         )
    };
  /* Every other command or reversal state runs through perform before
     updating reversal. */
  | _ =>
    apply()
    |> Result.map(~f=(after: Zipper.t) => {
         let keep = (kind, before) => {
           ...after,
           reversal: Some((kind, before)),
         };
         let before = {
           ...was,
           reversal: None,
         };
         switch (a, was.reversal) {
         | (ToggleLineComment, _) => keep(`Toggle, before)
         | (Insert(")") | Paste(")"), _) => keep(`Paren, before)
         | (Insert("#") | Paste("#"), _)
             when
               after.caret == Inner(0)
               && Selection.is_empty(was.selection)
               && Option.exists(Zipper.caret_token(after), ~f=t =>
                    Token.is_comment(t) && !Token.is_block(t)
                  ) =>
           keep(`Hash, before)
         | (Insert("#") | Paste("#"), Some((`Paren, _))) =>
           keep(`Close, was)
         | (Insert("#") | Paste("#") | Paste(")#") | ApplyCompletion(_), _) =>
           keep(`Close, before)
         | (Destruct(_), Some((`Hash | `Close | `Half, original))) =>
           /* Compare the text the close covered. It has no markers for
              hidden holes, so deleting a hole alone must never count as
              deleting the close, even after pasting # over itself. */
           let source = z =>
             Printer.of_zipper(~holes="", ~concave_holes="", z);
           let written = source(after);
           let previous = source(original);
           let forget = {
             ...after,
             reversal: None,
           };
           /* Deleting a different copy of the same character after moving
              can also reproduce the old text. The seam must agree too. */
           let restore = z =>
             String.equal(source(was), written)
             || Reassociate.source_offset(z)
             != Reassociate.source_offset(after)
               ? forget : z;
           if (String.equal(previous, written)) {
             restore(original);
           } else {
             switch (original.reversal) {
             | Some((`Paren, z)) when String.equal(source(z), written) =>
               restore(z)
             /* Regardless of prior history, deleting one byte of a two-char
                close leaves one half pending. */
             | _ when String.length(written) == String.length(previous) + 1 =>
               keep(`Half, original)
             /* Any other remaining text no longer matches the pending inverse,
                so drop it. */
             | _ => forget
             };
           };
         | (Select(_) | Move(_) | Unselect, Some((`Close | `Hash, original))) =>
           keep(`Close, original)
         /* Any other command invalidates pending reversal; avoid allocating
            when it is already None. */
         | _ when Option.is_none(after.reversal) => after
         | _ => {
             ...after,
             reversal: None,
           }
         };
       })
  };
};
