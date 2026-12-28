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
  let needs_tok = (~sort_prev, ~sort_next, a, b) =>
    SpaceNormalize.needs_space(~sort_prev, ~sort_next, a, b);
  let last_tok = (p: Piece.t) =>
    switch (p) {
    | Piece.Tile(t) =>
      Option.map(SpaceNormalize.last_token(p), ~f=tok => (t.sort, tok))
    | Grout(_)
    | Secondary(_)
    | Projector(_) => None
    };
  let first_tok = (p: Piece.t) =>
    switch (p) {
    | Piece.Tile(t) =>
      Option.map(SpaceNormalize.first_token(p), ~f=tok => (t.sort, tok))
    | Grout(_)
    | Secondary(_)
    | Projector(_) => None
    };
  let pad_seg_right = (~sort_next, tok, seg: Segment.t): Segment.t =>
    switch (List.drop_while(List.rev(seg), ~f=Piece.is_gap)) {
    | [p, ..._] =>
      switch (last_tok(p)) {
      | Some((sort_prev, prev))
          when needs_tok(~sort_prev, ~sort_next, prev, tok) =>
        seg @ [SpaceNormalize.space()]
      | _ => seg
      }
    | [] => seg
    };
  let rec next_token_right =
          (suf: Segment.t, ancestors: Ancestors.t)
          : option((Sort.t, Token.t)) =>
    switch (List.drop_while(suf, ~f=Piece.is_gap)) {
    | [Piece.Tile(_) as p, ..._] => first_tok(p)
    | [Piece.Grout(_) | Piece.Secondary(_) | Piece.Projector(_), ..._] => None
    | [] =>
      switch (ancestors) {
      | [] => None
      | [(a, (_, a_suf)), ...outer] =>
        switch (snd(a.shards)) {
        | [s, ..._] => Some((a.sort, List.nth_exn(Ancestor.label(a), s)))
        | [] => next_token_right(a_suf, outer)
        }
      }
    };
  let (pre, suf) = z.relatives.siblings;
  let ancestors = z.relatives.ancestors;
  /* The drop may have reassembled into a tile in `pre` (making its
     child<->shard junction interior, repaired by normalize_piece), or
     been absorbed into the innermost ancestor (making `pre` empty and
     moving preceding siblings into the ancestor's last left child, or
     its left siblings when the drop opened that ancestor). */
  let (pre, ancestors, dropped_right) =
    switch (List.rev(pre)) {
    | [last, ...rest] =>
      let last = SpaceNormalize.normalize_piece(last);
      let pre =
        switch (first_tok(last), List.drop_while(rest, ~f=Piece.is_gap)) {
        | (Some((sort_next, tok)), [prev, ..._]) =>
          switch (last_tok(prev)) {
          | Some((sort_prev, prev_tok))
              when needs_tok(~sort_prev, ~sort_next, prev_tok, tok) =>
            List.rev([last, SpaceNormalize.space(), ...rest])
          | _ => List.rev([last, ...rest])
          }
        | _ => List.rev([last, ...rest])
        };
      (pre, ancestors, last_tok(last));
    | [] =>
      switch (ancestors) {
      | [(a, (a_pre, a_suf)), ...outer] =>
        switch (ListUtil.split_last_opt(fst(a.shards))) {
        | None => (pre, ancestors, None)
        | Some((init_shards, dropped_idx)) =>
          let dropped_tok = List.nth_exn(Ancestor.label(a), dropped_idx);
          let (a, a_pre) =
            switch (ListUtil.split_last_opt(fst(a.children))) {
            | Some((init_kids, last_child)) =>
              let last_child =
                if (List.for_all(last_child, ~f=Piece.is_gap)) {
                  switch (List.last(init_shards)) {
                  | Some(prev_idx)
                      when
                        needs_tok(
                          ~sort_prev=a.sort,
                          ~sort_next=a.sort,
                          List.nth_exn(Ancestor.label(a), prev_idx),
                          dropped_tok,
                        ) =>
                    last_child @ [SpaceNormalize.space()]
                  | _ => last_child
                  };
                } else {
                  pad_seg_right(~sort_next=a.sort, dropped_tok, last_child);
                };
              (
                {
                  ...a,
                  children: (init_kids @ [last_child], snd(a.children)),
                },
                a_pre,
              );
            | None =>
              /* The dropped shard opened `a`, so its left neighbor is at
                 the end of `a_pre`, or the enclosing ancestor's left shard
                 when `a_pre` has only gaps. */
              let a_pre =
                if (List.for_all(a_pre, ~f=Piece.is_gap)) {
                  switch (outer) {
                  | [(parent, _), ..._] =>
                    switch (List.last(fst(parent.shards))) {
                    | Some(parent_idx)
                        when
                          needs_tok(
                            ~sort_prev=parent.sort,
                            ~sort_next=a.sort,
                            List.nth_exn(Ancestor.label(parent), parent_idx),
                            dropped_tok,
                          ) =>
                      a_pre @ [SpaceNormalize.space()]
                    | _ => a_pre
                    }
                  | [] => a_pre
                  };
                } else {
                  pad_seg_right(~sort_next=a.sort, dropped_tok, a_pre);
                };
              (a, a_pre);
            };
          (
            pre,
            [(a, (a_pre, a_suf)), ...outer],
            Some((a.sort, dropped_tok)),
          );
        }
      | [] => (pre, ancestors, None)
      }
    };
  /* Right junction: the dropped shard abutting following material,
     skipping empty holes and reaching the enclosing ancestor's closing
     delimiter when the suffix has no token. The space lands at the head
     of the suffix, so the caret stays against the dropped shard. */
  let suf =
    switch (dropped_right, next_token_right(suf, ancestors)) {
    | (Some((sort_prev, a)), Some((sort_next, b)))
        when needs_tok(~sort_prev, ~sort_next, a, b) => [
        SpaceNormalize.space(),
        ...suf,
      ]
    | _ => suf
    };
  {
    ...z,
    relatives: {
      ancestors,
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
  let measured = syntax.measured;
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
          | Projector(_) => false
          },
      seg,
    );
  let has_comment = contains_comment(syntax.segment);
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

/* What `a` does to the code. An edit is not settled yet (Settle). */
let act =
    (
      ~settings: Language.CoreSettings.t,
      ~statics: CachedStatics.t,
      ~syntax: CachedSyntax.t,
      ~root,
      a: Action.t,
      { zipper: z, col_target }: state,
    )
    : Action.Result.t(Zipper.t) => {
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
    switch (Parser.try_segment_paste(clipboard, z, ~root)) {
    | Some(z) => Ok(z)
    | None =>
      /* console-visible paste telemetry (dev): which parser ran and why */
      let n = string_of_int(String.length(clipboard)) ++ " chars";
      switch (Parser.fast_paste(clipboard, z, ~root)) {
      | Ok(z) =>
        print_endline("FastParse paste (" ++ n ++ "): linear path");
        Ok(z);
      | Error(why) =>
        print_endline("FastParse paste fallback (" ++ n ++ "): " ++ why);
        (
          Parser.can_splice_paste(clipboard, z, ~root)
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
    Destruct.go(Local(Left, ByChar), z, ~root) |> return(Cant_destruct)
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
      ~loading=true,
      ~zipper_init=Zipper.init(),
      Printer.of_zipper(~holes="", z),
    )
    |> return(CantReparse)
  /* `resolve` leaves none */
  | Format(Preferred) => Ok(z)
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
    Buffer.go(
      ~ci=Indicated.ci_for_completion(z, statics.info_map),
      a,
      z,
      ~root,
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
  | AdjustIndent(d, _) => Ok(adjust_indent_with_comments(~syntax, d, z))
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
    |> return(Cant_move)
  | Unselect => Ok(Move.unselect_at_focus(z))
  /* A suggestion can shrink as it is accepted, but growing it would
     put the user's own code in the part that Clear discards. */
  | Select(Resize(Local(Left, _))) when z.selection.mode == Buffer(Parsed) =>
    Ok(z)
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
  | Select(Resize(Start)) => Ok(Select.to_start(z))
  | Select(Resize(End)) => Ok(Select.to_end(z))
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
  | Select(All) => Ok(Select.all(z))
  | Select(PointToPoint((p1, p2))) =>
    /* Precise range selection from two exact points — always char-level
     * regardless of the smart-selection setting. Smart rounding would
     * overshoot the intended endpoints. */
    z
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
      del_run(z) |> return(Cant_destruct);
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
      | Some(z) => Ok(z)
      | None => Destruct.go(d, z, ~root) |> return(Cant_destruct)
      };
    };
  | Insert(char) => z |> Insert.go(char, ~root) |> return(Cant_insert)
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
      Parser.to_zipper(~root, ~was=z, ~zipper_init=protected_z, text)
      |> Option.map(~f=restore)
      |> return(Cant_put_down);
    }
  | ApplyCompletion(All) => Ok(Materialize.all(z, ~root))
  | ApplyCompletion(One(id)) =>
    Materialize.one(z, ~root, id)
    |> Result.of_option(~error=Action.Failure.Cant_put_down)
  | Put_down => Zipper.put_down(z) |> return(Cant_put_down)
  | Probe(a) => Ok(ProbePerform.go(~statics, ~syntax, a, z))
  | Format(Indent) => Ok(reindent_zipper(z))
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
    run(~syntax, ~z, ~a);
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
  | AdjustIndent(_)
  | Format(_)
  | ToggleLineComment
  | Structural(_) => z
  /* Pieces released from a suggestion are edits. Settle them now,
     before another action can read the code or dismiss the rest. */
  | Select(Resize(Local(Right, _)))
      when was.selection.mode == Buffer(Parsed) =>
    Settle.go(~was, z, ~root)
  | _ when !Action.is_edit(a) => z
  | Put_down =>
    /* Give `then` its space before `1` while the caret is still after
       the word. Read the result as typed, including any empty pair. */
    Settle.go(~was, ~boundary=Space(space_put_down_boundary), z, ~root)
    |> trigger
  | Paste(_) =>
    /* What is pasted stands before the caret now, and is settled in itself,
       whichever way it was read. */
    Settle.go(~was, ~settled=fst(z.relatives.siblings), z, ~root) |> trigger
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
      | (Destruct(Local(Right, _)), _, _)
      | (Insert(_), Inner(_), []) => Left
      | (Insert(c), _, [_, ..._]) when Token.is_string_or_comment_delim(c) =>
        Left
      | _ => Right
      };
    let z =
      Settle.go(
        ~was,
        ~d,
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
        ~boundary=a == Introduce ? Keep : Merge,
        z,
        ~root,
      );
    switch (a) {
    | Insert(_)
    | Destruct(_)
    | Cut
    | ApplyCompletion(_) => trigger(z)
    | Reparse
    | Buffer(_)
    | Paste(_)
    | Copy
    | Project(_)
    | Move(_)
    | Select(_)
    | Unselect
    | Put_down
    | Introduce
    | Probe(_)
    | Format(_)
    | AdjustIndent(_)
    | ToggleLineComment
    | Structural(_) => z
    };
  };
};

let go =
    (~settings, ~statics, ~syntax, ~root, a: Action.t, state)
    : Action.Result.t(Zipper.t) => {
  let (a, z) = resolve(~settings, ~root, a, state.zipper);
  let reformat = reformat(~settings, a, z);
  act(
    ~settings,
    ~statics,
    ~syntax,
    ~root,
    a,
    {
      ...state,
      zipper: z,
    },
  )
  |> Result.map(~f=z' =>
       settle(~statics, ~was=state.zipper, ~root, a, z') |> reformat
     );
};
