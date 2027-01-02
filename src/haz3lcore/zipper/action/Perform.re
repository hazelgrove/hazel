open Util;
open Poly;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type state = {
  zipper: Zipper.t,
  col_target: option(int),
};

/* Only a deletion can pass an identity to the new hole at the caret. */
let edited = z => (z, None);
let ok = z => Ok(edited(z));
let return = (error: Action.Failure.t, z: option(Zipper.t)) =>
  switch (z) {
  | Some(z) => ok(z)
  | None => Error(error)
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
  let after = space(Right);
  let keys = Token.to_list(space(Left) ++ token(target) ++ after);
  let* z = Settle.type_text(keys, z, ~root);
  /* A blank inserted before the next word goes after the caret. */
  after == "" ? Some(z) : Zipper.move(Left, z);
};

let text_in_string = (~elaborated, ~parts=?, z: Zipper.t, text: string) =>
  ProjectorPerform.insert_text_in_string(~parts?, z, text, ~elaborated)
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

/* Backspace joins a visible line at its first content. Extra
   spaces typed by the user still go one at a time. */
let indent_join_run = (~program, z: Zipper.t) =>
  switch (snd(z.relatives.siblings)) {
  | [Piece.Secondary(w), ..._] when Secondary.is_space(w) => false
  | _ => Option.exists(Destruct.indentation(~program, z), ~f=snd)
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

let multiline_string = (text, z) =>
  String.contains(text, '\n') && Zipper.within_string_or_label(z);

/* Only a literal paste can leave the selected text in the token. It must use
   the two surviving fragments before the ordinary paste paths run. */
type resolved =
  | Ordinary(Action.t, Zipper.t)
  | LiteralPaste(string, Zipper.t, (string, string));

/* The action that `a` stands for where the caret is, and what it acts on */
let resolve =
    (~settings: Language.CoreSettings.t, ~root, a: Action.t, z: Zipper.t)
    : resolved =>
  switch (a) {
  | Format(Preferred) =>
    Ordinary(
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
  | AdjustIndent(_, AtBoundary) when !at_line_leading_whitespace(z) =>
    Ordinary(Destruct(Local(Left, ByChar)), z)
  /* What the assistant suggests is text for the place of the caret, as text
     pasted there: it can go on with a word, or be a form's next delimiter. */
  | Buffer(Accept) when z.selection.mode == Buffer(Parsed) =>
    Ordinary(
      Paste(
        Printer.of_segment(~holes="", ~concave_holes="", z.selection.content),
      ),
      Buffer.buffer_clear(z),
    )
  | Paste(clipboard) =>
    let clipboard = StringUtil.unix_linebreaks(clipboard);
    /* Snapshot the kept characters only once. The comment indenter
       identifies pasted pieces by the ids absent from that snapshot. */
    let (z, parts) =
      Zipper.has_char_selection(z) && !multiline_string(clipboard, z)
        ? Zipper.normalize_and_destroy_selection(
            z,
            ~replacement=clipboard,
            ~root,
          )
        : (z, None);
    switch (parts) {
    | Some(parts) => LiteralPaste(clipboard, z, parts)
    | None => Ordinary(Paste(clipboard), z)
    };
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
  | Structural(_) => Ordinary(a, z)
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

let normalize_paste = (z: Zipper.t, clipboard) =>
  switch (z.caret, Zipper.caret_token(z)) {
  | (Inner(_), Some(token)) when Token.is_string_or_comment(token) =>
    Token.nfc_outside_strings(~inside=token.[0], clipboard)
  | (Outer | Inner(_), _) => Token.nfc_outside_strings(clipboard)
  };

/* Typing a closing quote steps past the rest of its literal. If the paste
   can close it, read that rest after the clipboard, then put the caret
   back between them. */
let paste_text =
    (
      ~place=CaretPreserving.return_to_paste,
      clipboard,
      z: Zipper.t,
      parts,
      ~root,
    ) => {
  OptUtil.Syntax.(
    switch (z.caret, Zipper.caret_token(z)) {
    | (Inner(i), Some(token))
        when
          Token.is_string_or_comment(token)
          && String.contains(clipboard, token.[0]) =>
      let (before, after) =
        Option.value_or_thunk(parts, ~default=() =>
          Token.split_nth(token, i + 1)
        );
      let (_, closing) = Token.delims(token);
      let* zipper_init =
        Insert.replace_shard_inplace(Right, before ++ closing, z, ~root);
      let* pasted = Parser.to_zipper(~root, ~zipper_init, clipboard);
      /* The parser checks the last key to distinguish consecutive quotes. */
      let last = List.last_exn(Token.to_list(clipboard));
      let* finished =
        Parser.to_zipper(~root, ~zipper_init=pasted, ~last, after);
      place(pasted, finished);
    | _ =>
      switch (parts) {
      | Some(parts) =>
        Insert.insert_inside(~auto_indent=false, z, clipboard, parts, ~root)
      | None => Parser.to_zipper(~root, ~zipper_init=z, clipboard)
      }
    }
  );
};

/* Wrapping in the literal's own delimiter exposes the selection as code.
   Read it and the remaining literal just as a paste would. */
let split_literal = (char, z: Zipper.t, ~root) => {
  let middle = Insert.selected_text(char, z);
  let replacement = char ++ middle ++ char;
  let (z, parts) =
    Zipper.normalize_and_destroy_selection(z, ~replacement, ~root);
  /* A split leaves the caret at the end, just inside a closing hash. */
  let place = (_, finished) =>
    Token.is_comment_delim(char)
      ? Move.by_char(Left, finished) : Some(finished);
  paste_text(~place, replacement, z, parts, ~root);
};

/* What `a` does to the code. An edit is not settled yet (Settle). */
let act =
    (
      ~program,
      ~settings: Language.CoreSettings.t,
      ~statics: CachedStatics.t,
      ~syntax: CachedSyntax.t,
      ~root,
      a: Action.t,
      { zipper: z, col_target }: state,
    )
    : Action.Result.t((Zipper.t, option(Id.t))) => {
  let destruct = d =>
    Destruct.go(~program, d, z, ~root)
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
  | Paste(clipboard) when multiline_string(clipboard, z) =>
    text_in_string(~elaborated=statics.elaborated, z, clipboard)
    |> return(CantPaste)
  | Insert(char) when multiline_string(char, z) =>
    text_in_string(~elaborated=statics.elaborated, z, char)
    |> return(Cant_insert)
  | Paste(clipboard) =>
    let clipboard = normalize_paste(z, clipboard);
    switch (Parser.try_segment_paste(clipboard, z, ~root)) {
    | Some(z) => ok(z)
    | None =>
      /* console-visible paste telemetry (dev): which parser ran and why */
      let n = string_of_int(String.length(clipboard)) ++ " chars";
      switch (Parser.fast_paste(clipboard, z, ~root)) {
      | Ok(z) =>
        print_endline("FastParse paste (" ++ n ++ "): linear path");
        ok(z);
      | Error(why) =>
        print_endline("FastParse paste fallback (" ++ n ++ "): " ++ why);
        (
          Parser.can_splice_paste(clipboard, z, ~root)
            ? Parser.splice_paste(clipboard, z, ~root)
            /* Typed over what is selected, a bracket or a quote would go
               around it, which pasted text replaces. Read the first key
               before joining the two sides. Otherwise replacing the space in
               `hint a` starts by turning the keyword into `hinta`. */
            : {
              let (z, parts) =
                Selection.is_empty(z.selection)
                  ? (z, None)
                  : Zipper.normalize_and_destroy_selection(
                      z,
                      ~replacement=clipboard,
                      ~root,
                    );
              paste_text(clipboard, z, parts, ~root);
            }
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
      let indented = reindent_zipper(z);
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
  | Select(Resize(Local(d, ByToken))) =>
    Select.local(d, z) |> return(Cant_select)
  | Select(Resize(Local(d, ByChar))) =>
    Select.local_by_char(d, z) |> return(Cant_select)
  | Select(Resize(Local(d, BySmart))) =>
    Select.local_smart(d, z) |> return(Cant_select)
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
  | Select(SetFocus(d)) => ok(Zipper.set_focus(z, d))
  | Destruct(d) =>
    switch (d) {
    | Local(Left, ByChar)
        when settings.indentation_ux && indent_join_run(~program, z) =>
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
        Destruct.go(~program, d, z, ~root) |> Option.map(~f=fst);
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
    Insert.go(~split_literal, char, z, ~root) |> return(Cant_insert)
  | ApplyCompletion(Next) =>
    switch (CompletionQuery.next_input(z)) {
    | None => Error(Cant_put_down)
    | Some((z, `Plain(text))) =>
      Settle.type_text(Token.to_list(text), z, ~root)
      |> return(Cant_put_down)
    | Some((z, `ProtectHoles(text, after))) =>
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
      let (mark, restore) =
        Zipper.hole_markers(
          ~protect=_ => true,
          ~added=id => !List.mem(old_markers^, id, ~equal=Id.equal),
          (),
        );
      let protect = List.map(~f=mark);
      let (l, r) = z.relatives.siblings;
      let protected_z = {
        ...z,
        relatives: {
          ...z.relatives,
          siblings: (protect(l), protect_right ? protect(r) : r),
        },
      };
      let type_part = (text, z) =>
        Settle.type_text(
          ~auto_indent=false,
          ~defer_triggers=true,
          Token.to_list(text),
          z,
          ~root,
        );
      /* A trigger reads the syntax immediately left of the caret.
         Restore the holes before it runs, and let it see the delimiter
         before typing any padding that would hide it. Without padding
         Perform.settle already runs the trigger at the delimiter. */
      type_part(text, Settle.step(~was=z, protected_z, ~root))
      |> Option.bind(~f=z => {
           let z = restore(z);
           after == ""
             ? Some(z) : type_part(after, Settle.trigger(z, ~root));
         })
      |> return(Cant_put_down);
    }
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

/* The indentation to give what `a` completed or put in, from what the code is
   before. That changes only whitespace, in which no form or sort can change. */
let reformat =
    (~settings: Language.CoreSettings.t, a: Action.t, z: Zipper.t)
    : (Zipper.t => Zipper.t) => {
  let pieces_before = () =>
    LocalReformat.snapshot_pieces(~enabled=settings.auto_reindent, z);
  /* Any edit can complete a form, a deletion too: removing junk between split
     shards lets them come together. */
  let completed = () =>
    LocalReformat.go(
      ~before=LocalReformat.snapshot(~enabled=settings.auto_reindent, z),
    );
  switch (a) {
  | Insert(_)
  | Cut
  | Destruct(_)
  | Buffer(_)
  | ApplyCompletion(Next)
  | Put_down
  | ToggleLineComment => completed()
  /* pasted material carries its source indentation (the region trigger
     re-indents the pasted lines themselves) */
  | Paste(clipboard) =>
    let completed = completed();
    let before_pieces = pieces_before();
    let comment_pieces =
      LocalReformat.snapshot_pieces(
        ~enabled=
          String.contains(clipboard, '#')
          && String.contains(clipboard, '\n')
          && Zipper.equal_caret(z.caret, Outer),
        z,
      );
    (
      z =>
        z
        |> LocalReformat.follow_pasted_comments(
             ~before_pieces=comment_pieces,
           )
        |> completed
        |> LocalReformat.go_region(~before_pieces)
    );
  /* agent edits funnel pasted code through introduce with indentation
     stripped; re-indent new lines like user Paste */
  | Structural(_) =>
    let completed = completed();
    let before_pieces = pieces_before();
    (z => z |> completed |> LocalReformat.go_region(~before_pieces));
  | Introduce
  | Reparse
  | Copy
  | Format(_)
  | AdjustIndent(_)
  | ApplyCompletion(All | One(_))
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
      ~neighbours,
      ~grout_id,
      ~statics: CachedStatics.t,
      ~was: Zipper.t,
      ~root,
      a: Action.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  let trigger = z =>
    Settle.trigger(~ci=Indicated.ci_of(was, statics.info_map), z, ~root);
  switch (a) {
  /* Layout keeps the code. Structural edits and comments settle before
     computing statics or reselecting lines. A selection can cut through
     a form that would be reassembled across one of its ends. */
  | ToggleLineComment
  | Structural(_) when neighbours => Settle.go(~was, z, ~root)
  | AdjustIndent(_)
  | Format(_)
  | ToggleLineComment
  | Structural(_) => z
  /* Pieces released from a suggestion are edits. Settle them now,
     before another action can read the code or dismiss the rest. */
  | Select(Resize(Local(Right, _)))
      when was.selection.mode == Buffer(Parsed) =>
    Settle.go(~was, z, ~root)
  | Paste(_) =>
    /* What is pasted stands before the caret now, and is settled in itself,
       whichever way it was read. */
    let z =
      Settle.go(~was, ~settled=fst(z.relatives.siblings), z, ~root)
      |> trigger;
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
    let z =
      Settle.go(
        ~was,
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
        ~root,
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
          ToggleManual | ToggleAuto | ToggleStatics | StepInto(_) | Pin(_),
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

let go =
    (~scope=?, ~settings, ~statics, ~syntax, ~root, a: Action.t, state: state)
    : Action.Result.t(Zipper.t) => {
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
  let run = (~scope, a, z, edit) => {
    let program = Option.is_some(scope) ? state.zipper : z;
    let reformat = reformat(~settings, a, program);
    edit(program)
    |> Result.map(~f=((changed, grout_id)) =>
         restore(~syntax, scope, a, state.zipper, changed)
         |> settle(
              ~neighbours=Option.exists(scope, ~f=s => s.neighbours),
              ~grout_id,
              ~statics,
              ~was=state.zipper,
              ~root,
              a,
            )
         |> reformat
       );
  };
  switch (resolve(~settings, ~root=sort, a, view)) {
  | Ordinary(a, z) =>
    let (scope, sort, layout, z) =
      Option.is_some(scope) && token_edit(a, z)
        ? (None, root, syntax, state.zipper) : (scope, sort, layout, z);
    run(~scope, a, z, program =>
      act(
        ~program,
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
    );
  | LiteralPaste(clipboard, z, parts) =>
    run(~scope, Paste(clipboard), z, _ =>
      (
        multiline_string(clipboard, z)
          ? text_in_string(
              ~elaborated=statics.elaborated,
              ~parts,
              z,
              clipboard,
            )
          : paste_text(
              normalize_paste(z, clipboard),
              z,
              Some(parts),
              ~root=sort,
            )
      )
      |> return(CantPaste)
    )
  };
};
