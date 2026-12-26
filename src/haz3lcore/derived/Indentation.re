/* Computes indentation levels for linebreaks in a segment. Main entry
 * point is `level_map`: a map from linebreak IDs to indent (spaces).
 *
 * Continuation lines (content both before and after a linebreak inside
 * a child) are ambiguous at typing time — the next line could continue
 * the child or complete the form — so indentation is conservative while
 * typing and corrected on Format, when following content is known. */

open Poly;

/* spaces and concave grout: the walk reads past them */
let is_non_content = (p: Piece.t): bool =>
  switch (p) {
  | Grout({ shape: Concave, _ }) => true
  | Secondary(s) => Secondary.is_space(s)
  | Grout({ shape: Convex, _ })
  | Tile(_)
  | Projector(_) => false
  };

/* Remove non-contentful items (whitespace and concave grout) */
let trim_non_content: Segment.t => Segment.t =
  List.filter(~f=p => !is_non_content(p));

/* Context (effective_prev, next, effective_next) per piece, one pass;
 * the effective_* fields skip linebreaks. Convex grout counts as
 * content: a hole filling a branch must anchor the next line's indent
 * exactly as a literal would, else the incrementor/child rules re-fire
 * and every hole-bearing line drifts deeper. */
let compute_context =
    (seg: Segment.t)
    : list((option(Piece.t), option(Piece.t), option(Piece.t))) => {
  /* Find next non-linebreak piece by scanning ahead */
  let rec find_effective_next = (xs: list(Piece.t)): option(Piece.t) =>
    switch (xs) {
    | [] => None
    | [Secondary(s), ...rest] when Secondary.is_linebreak(s) =>
      find_effective_next(rest)
    | [x, ..._] => Some(x)
    };

  let rec go =
          (acc, xs: list(Piece.t), last_contentful: option(Piece.t))
          : list((option(Piece.t), option(Piece.t), option(Piece.t))) =>
    switch (xs) {
    | [] => List.rev(acc)
    | [x, ...rest] =>
      let effective_prev = last_contentful;
      let next = List.hd(rest);
      let effective_next = find_effective_next(rest);
      let new_last_contentful =
        switch (x) {
        | Secondary(s) when Secondary.is_linebreak(s) => last_contentful /* Skip linebreaks */
        | _ => Some(x) /* Update for contentful pieces (incl. grout) */
        };
      go(
        [(effective_prev, next, effective_next), ...acc],
        rest,
        new_last_contentful,
      );
    };
  go([], seg, None);
};

/* An incomplete tile that what follows it goes into. A tile whose first shard
 * is not its opener (a leftover `)` after its `(` was deleted, or a leftover
 * middle shard such as `then`, `else` or `in` after its opener was deleted) is
 * backwards-incomplete: it does not open a block, so what follows it must not
 * become its child. Nor does a case rule, see shallow_complete_segment. */
let opens_block = (t: Tile.t): bool =>
  !Tile.is_complete(t) && !Tile.is_case_rule(t) && Tile.l_shard(t) == 0;

/* [seg]'s first tile that opens a block, with all its shards, and what follows
   it, through [rest], for its last child. A tile that misses middle shards gets
   fewer children than its arity's. With the tile's id, if there is one: the
   walk completes each level's open tile as it reaches the level, and leaves
   [rest] as it is, so it knows which closers aren't typed */
let complete_first =
    (~rest as f: Segment.t => Segment.t=Fun.id, seg: Segment.t)
    : (Segment.t, option(Id.t)) => {
  let rec go = (acc, seg: Segment.t) =>
    switch (seg) {
    | [] => (List.rev(acc), None)
    | [Tile(t), ...rest] when opens_block(t) => (
        List.rev([
          Piece.Tile({
            ...t,
            shards: List.init(Tile.arity(t), ~f=i => i),
            children: t.children @ [f(rest)],
          }),
          ...acc,
        ]),
        Some(t.id),
      )
    | [(Tile(_) | Grout(_) | Secondary(_) | Projector(_)) as p, ...rest] =>
      go([p, ...acc], rest)
    };
  go([], seg);
};

/* This does not strictly 'complete' a segment but rather does a
 * rough version of it that suffices for indentation calculation.
 * Tail-recursive in segment length (recursion depth is bounded by
 * the number of incomplete tiles, not the number of pieces).
 *
 * EXCEPTION: Case rules are NOT completed. Unlike let bindings where
 * swallowing subsequent content as body makes sense, case rules are
 * fundamentally sibling-oriented - they don't nest into each other.
 * Completing an incomplete `|` by swallowing everything after it as
 * body content produces wrong indentation for what should be siblings.
 */
let rec shallow_complete_segment = (seg: Segment.t): Segment.t => {
  let (completed, open_tile) =
    complete_first(~rest=shallow_complete_segment, seg);
  ignore(open_tile);
  completed;
};

/* [seg] split at its first blank line after an incomplete tile (a line of
   spaces and concave grout is blank), one linebreak on each side. A
   member list whose `}` isn't typed reads on through blank lines, which
   part its members, as the layout partition reads it */
let incomplete_subseg_before_blank_line =
    (seg: Segment.t): option((Segment.t, Segment.t)) => {
  let rec blank = (seg: Segment.t) =>
    switch (seg) {
    | [p, ...rest] when is_non_content(p) => blank(rest)
    | [p, ..._] => Piece.is_linebreak(p)
    | [] => false
    };
  let rec go = (first: option(Tile.t), acc, seg: Segment.t) =>
    switch (seg, first) {
    | ([], _) => None
    | ([p, ...rest], Some(t))
        when
          Piece.is_linebreak(p)
          && blank(rest)
          && !MemberLines.opens_members(t) =>
      Some((List.rev([p, ...acc]), rest))
    | ([Tile(t) as p, ...rest], None) when !Tile.is_complete(t) =>
      go(Some(t), [p, ...acc], rest)
    | ([(Tile(_) | Grout(_) | Secondary(_) | Projector(_)) as p, ...rest], _) =>
      go(first, [p, ...acc], rest)
    };
  go(None, [], seg);
};

/* When a segment is incomplete, we try to complete it before calculating
 * indentation. This is necessarily a heuristic process. One obvious way
 * would be to consider dropping the missing shards at the cursor, but making
 * this calcuation cursor-sensitive (and hence active on movement) is
 * potentially expensive and janky. Thus we use a different indication
 * of user intent: leaving a blank line. In effect, this attempts to
 * completes the segment in the specific case where all incomplete tiles
 * in the segment are found before a blank line (two consecutive linebreaks).
 * There are many cases where this won't apply, but it is sufficient to
 * ensure non-janky left-to-right entry of a new definition seperated
 * from the rest of the existing below bidelimited context by an empty line,
 * assuming that the below bidelimited context doesn't contain incomplete
 * tiles at the top level.
 * Returns the open tile completed at this level, if any, and whether a
 * blank line ends its body. */
let complete_segment = (seg: Segment.t): (Segment.t, option(Id.t), bool) =>
  if (List.for_all(~f=Piece.is_complete, seg)) {
    (seg, None, false);
  } else {
    switch (incomplete_subseg_before_blank_line(seg)) {
    | None =>
      let (seg, open_tile) = complete_first(seg);
      (seg, open_tile, false);
    | Some((before, after)) =>
      let (before, open_tile) = complete_first(before);
      (before @ after, open_tile, true);
    };
  };

/* An incomplete case rule is just the `|` without the `=>`.
 * This has shards [0] instead of [0, 1]. */
let is_incomplete_case_rule = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) when Tile.is_case_rule(t) => t.shards == [0]
  | _ => false
  };

/* Check if a segment has any contentful pieces (not just whitespace/grout) */
let has_content = (seg: Segment.t): bool =>
  List.exists(
    ~f=
      fun
      | Piece.Secondary(s) =>
        !Secondary.is_space(s) && !Secondary.is_linebreak(s)
      | Piece.Grout(_) => false
      | _ => true,
    seg,
  );

/* A complete case rule with a non-empty body. After such a rule,
 * we expect the next rule at the same level, not more body content. */
let is_complete_case_rule_with_body = (p: Piece.t): bool =>
  switch (p) {
  | Tile({ shards, children, _ } as t) when Tile.is_case_rule(t) =>
    /* Complete = has both shards [0, 1] */
    shards == [0, 1]
    /* Body is children[1], check if it has content */
    && List.length(children) >= 2
    && has_content(List.nth_exn(children, 1))
  | _ => false
  };

/* Module members: `;`-separated ModLets have no `in` to exempt them from
   the incrementor rule, so without a reset each member's body indent
   compounds diagonally. A linebreak after a module semicolon returns to
   member level (one step inside the braces). The Exp `;` (Seq) shares the
   label but not the sort, and keeps its level as before. */
let is_module_semi = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) when Tile.is_semi(t) => Tile.mold(t).out == Sort.Mod
  | _ => false
  };

/* a `{`'s member list: a module's members, or a signature's */
let is_member_body = (t: Tile.t): bool =>
  List.exists(~f=MemberLines.at_members, Tile.mold(t).in_);

/* Linebreaks following these tiles should increment the indent. Basically
 * any non-infix-operator tiles which are concave on the right, except
 * for definition forms */
let is_incrementor = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) =>
    switch (Tile.shapes(t)) {
    | _ when Tile.ends_with_in(t) => false
    | (_, Concave(_)) when Tile.is_multidelimiter(t) => true
    | _ => false
    }
  | _ => false
  };

/* one step of indentation: completion reads members where this puts them */
let tab = MemberLines.indent_step;

/* Exception for short-circuit lookup of single linebreak's indentation */
exception Found_indent(int);

/* The walk consumes the canonical completion's partitioner — the same
   layout-intent reading that decides what the surfaced completion
   absorbs — so indent suggestions agree with the completion about
   which lines belong to an unclosed construct. [line]: the level of
   [seg]'s first line, when it starts mid-line.

   Lines with content partition by their actual layout; a contentless
   line is no evidence (~absorb_empty_lines): the fresh line Enter just
   made stays inside the open construct, where typing will land.

   Within a partition the walk keeps its shallow absorb-reading rather
   than the completed geometry: an owed closer's position is flexible,
   so it is not a wall for next-line typing.

   A member list partitions alike, as completion reads each member
   level: an unfinished member, or an unclosed module, ends at its
   member line. */
let partitions = (~line=None, seg: Segment.t): list(Segment.t) =>
  CanonicalCompletion.partition_segment(~absorb_empty_lines=true, ~line, seg)
  |> List.map(~f=fst);

/* [closer]: a typed closer ends [seg] (its tile's next shard), so its last
   line goes back to the tile's level; else that line is a fresh one, at
   the end of a partition or of an open tile's body.

   Adds each linebreak's level in [seg] to [into]. The walk only ever
   `set`s into the accumulator and never reads it, so threading it down
   through the children is the same as merging each child's map back up.
   Keep it that way: a lookup in [into] would see a different map under
   the two shapes. */
let rec go =
        (
          ~not_top,
          ~members=false,
          ~closer: bool,
          ~line: option(int)=None,
          ~target_id: option(Id.t)=?,
          ~into=Id.Map.empty,
          base: int,
          seg: Segment.t,
        )
        : Id.Map.t(int) =>
  switch (
    members && !List.for_all(~f=Piece.is_complete, seg)
      ? partitions(~line, seg) : [seg]
  ) {
  | [part] =>
    walk(~not_top, ~members, ~closer, ~line, ~target_id?, ~into, base, part)
  | parts =>
    /* only the last part ends where the list does */
    let last = List.length(parts) - 1;
    List.foldi(parts, ~init=into, ~f=(i, into, part) =>
      walk(
        ~not_top,
        ~members,
        ~closer=closer && i == last,
        ~line=i == 0 ? line : None,
        ~target_id?,
        ~into,
        base,
        part,
      )
    );
  }
/* one partition's lines */
and walk =
    (
      ~not_top,
      ~members,
      ~closer,
      ~line,
      ~target_id: option(Id.t)=?,
      ~into,
      base: int,
      seg: Segment.t,
    )
    : Id.Map.t(int) => {
  let (completed, open_tile, blank_end) = complete_segment(seg);
  let complete_trimmed_seg = trim_non_content(completed);
  let context = compute_context(complete_trimmed_seg);
  /* Mark pieces whose immediate predecessor (in the trimmed segment)
     is a linebreak: a run of linebreaks must share one indent, not
     staircase (each one's EFFECTIVE prev is still the incrementor) */
  let prev_is_lb = {
    let is_lb = (pc: Piece.t) =>
      switch (pc) {
      | Secondary(w) => Secondary.is_linebreak(w)
      | _ => false
      };
    let rec mark = (acc, flag, xs) =>
      switch (xs) {
      | [] => List.rev(acc)
      | [x, ...rest] => mark([flag, ...acc], is_lb(x), rest)
      };
    mark([], false, complete_trimmed_seg);
  };
  /* stack-safe zip (List.combine is not tail-recursive) */
  let context =
    List.rev(
      List.rev_map2_exn(context, prev_is_lb, ~f=(ctx, lb) => (ctx, lb)),
    );
  let step =
      (
        ~missing_semi: bool,
        (level: int, map: Id.Map.t(int)),
        p: Piece.t,
        ctx,
        line_level: int,
      ) => {
    let ((prev, next, effective_next), prev_is_lb) = ctx;
    switch (p) {
    | Secondary(w) when Secondary.is_linebreak(w) =>
      let indent =
        switch (prev, next) {
        | (_, Some(next)) when Piece.is_comma(next) => base + tab
        | (Some(prev), _) when Piece.is_comma(prev) => base + tab
        /* module members: reset to member level, one step inside
           the braces (their `;` has no `in` to exempt it); a
           module-rooted editor's top level has no braces */
        | (Some(prev), _) when is_module_semi(prev) =>
          not_top ? MemberLines.member_level(base) : base
        | _ when missing_semi =>
          not_top ? MemberLines.member_level(base) : base
        /* Incomplete case rules (just `|`) shouldn't increment.
         * An incomplete `|` is Concave on right, so would match
         * is_incrementor without this check. */
        | (Some(prev), _) when is_incomplete_case_rule(prev) => base
        /* After a complete case rule WITH a body, we expect the next
         * rule at the same level. Don't indent for "next rule" position. */
        | (Some(prev), _) when is_complete_case_rule_with_body(prev) => base
        /* only the FIRST linebreak after an incrementor takes
           the +2; consecutive linebreaks inherit its level */
        | (Some(prev), _) when is_incrementor(prev) =>
          prev_is_lb ? level : level + tab
        | (None, _) when not_top => base + tab
        /* Check effective_next (skipping linebreaks) for case rule */
        | _
            when
              Option.map(~f=Piece.is_case_rule, effective_next) == Some(true) => base
        | (_, Some(next)) when Piece.is_case_rule(next) => base
        /* a fresh line past a member list's last member is the next
           member's; only the `}` line goes back to the braces, and a
           list whose `}` isn't typed has none */
        | (_, None) =>
          members && !closer ? MemberLines.member_level(base) : base
        | _ when members && Option.is_none(effective_next) =>
          MemberLines.member_level(base)
        /* If next is linebreak but eff_next is None, effectively at end */
        | _ when Option.is_none(effective_next) => base
        | (_, Some(p)) when Piece.is_infix_delimiter_op_prefix(p) =>
          /* Special case for kw prefixes */
          base
        /* Continuation lines in children: with content before and
         * after the linebreak, use child indentation. Only fires
         * after Format (at typing time next is unknown). max, not
         * base + tab: an incrementor earlier in the child (fun ->)
         * may have raised the running level, which sibling lines
         * must inherit. */
        | (_, Some(_)) when not_top => max(level, base + tab)
        | (_, Some(_)) => level
        };
      switch (target_id) {
      | Some(id) when Id.equal(w.id, id) => raise(Found_indent(indent))
      | Some(_) => (indent, map) /* target mode: skip map add */
      | None => (indent, Id.Map.set(map, ~key=w.id, ~data=indent))
      };
    | Secondary(_)
    | Grout(_)
    | Projector(_) => (level, map)
    | Tile(t) =>
      let members = is_member_body(t);
      let line =
        Some(members ? MemberLines.member_level(line_level) : line_level);
      /* a typed shard closes each child but an open tile's last, which
         ends where this level does, or at a blank line */
      let open_ =
        switch (open_tile) {
        | Some(id) => Id.equal(id, t.id)
        | None => false
        };
      let last = List.length(t.children) - 1;
      /* the open tile's last child closes only where this level does */
      let closes_with_level = closer && !blank_end;
      let child = (~into=Id.Map.empty, j, c) =>
        go(
          ~not_top=true,
          ~members,
          ~closer=!open_ || j < last || closes_with_level,
          ~line,
          ~target_id?,
          ~into,
          level,
          c,
        );
      switch (target_id) {
      | Some(_) =>
        /* target mode: just recurse, don't accumulate */
        List.iteri(~f=(j, c) => ignore(child(j, c)), t.children);
        (level, map);
      | None =>
        let map =
          List.foldi(t.children, ~init=map, ~f=(j, into, c) =>
            child(~into, j, c)
          );
        (level, map);
      };
    };
  };
  /* A concave grout between members is a missing `;` (is_member_sep), which
     leads back to member level as the `;` does. The grout is on either side of
     the linebreak, [after] it or before ([gap]); in an editor whose root is a
     module, whose top level is not known to be one here, the member head that
     follows tells */
  let missing_semi = (~gap: bool, after: Segment.t) => {
    let rec go = (gap, ps: Segment.t) =>
      switch (ps) {
      | [Grout({ shape: Concave, _ }), ...ps] => go(true, ps)
      | [Secondary(s), ...ps] when Secondary.is_space(s) => go(gap, ps)
      | [p, ..._] =>
        gap
        && !Piece.is_linebreak(p)
        && (members || MemberLines.is_member_head(p))
      | [] => false
      };
    go(gap, after);
  };
  /* the pieces read, each with its context; the spaces between give each
     line's level, as completion reads levels: its indentation, or [line]
     on a first line begun mid-line */
  let rec read = (~gap=false, acc, line_level, run, ctxs, ps: Segment.t) =>
    switch (ps, ctxs) {
    | ([p, ...ps], _) when is_non_content(p) =>
      let run = run && Piece.is_space(p);
      let gap = gap || Piece.is_grout(p);
      read(~gap, acc, run ? line_level + 1 : line_level, run, ctxs, ps);
    | ([p, ...ps], [ctx, ...ctxs]) =>
      let lb = Piece.is_linebreak(p);
      let missing_semi = lb && missing_semi(~gap, ps);
      read(
        step(~missing_semi, acc, p, ctx, line_level),
        lb ? 0 : line_level,
        lb,
        ctxs,
        ps,
      );
    | ([_, ..._], []) =>
      failwith("Indentation.walk: a content piece without its context")
    | ([], _) => acc
    };
  let (_, map) =
    read(
      /* a member started on the `{` line sits at member level, as one
         on a line of its own does */
      (members ? MemberLines.member_level(base) : base, into),
      Option.value(line, ~default=0),
      Option.is_none(line),
      context,
      completed,
    );
  map;
};

let level_map = (seg: Segment.t): Id.Map.t(int) =>
  seg
  |> partitions
  |> List.fold_left(
       ~f=(into, part) => go(~not_top=false, ~closer=false, ~into, 0, part),
       ~init=Id.Map.empty,
     );

/* Look up indentation for a single linebreak by ID.
 * Uses exception-based short-circuit for efficiency. */
let level_of = (~target_id: Id.t, seg: Segment.t): int =>
  try(
    {
      seg
      |> partitions
      |> List.iter(~f=part =>
           ignore(go(~not_top=false, ~closer=false, ~target_id, 0, part))
         );
      0;
    }
  ) {
  /* Not found, default to 0 */

  | Found_indent(level) => level
  };

/* === Helper functions for user-managed indentation === */

/* Drop trailing space pieces from a segment (spaces at the end, before linebreak) */
let drop_trailing_spaces = (seg: Segment.t): Segment.t => {
  let rec drop_trailing = (rev_seg: Segment.t): Segment.t =>
    switch (rev_seg) {
    | [Piece.Secondary(s), ...rest] when Secondary.is_space(s) =>
      drop_trailing(rest)
    | _ => rev_seg
    };
  seg |> List.rev |> drop_trailing |> List.rev;
};

/* Strip trailing spaces before each linebreak in a segment.
   Also processes tile children recursively. */
let strip_trailing_whitespace = (seg: Segment.t): Segment.t => {
  let level = (seg: Segment.t): Segment.t => {
    let rec go = (acc: Segment.t, seg: Segment.t): Segment.t =>
      switch (seg) {
      | [] => List.rev(acc)
      | [Piece.Secondary(w) as p, ...rest] when Secondary.is_linebreak(w) =>
        /* Before emitting linebreak, strip trailing spaces from accumulated */
        let acc_stripped = drop_trailing_spaces(List.rev(acc));
        go([p, ...List.rev(acc_stripped)], rest);
      | [p, ...rest] => go([p, ...acc], rest)
      };
    go([], seg);
  };
  Segment.map_deep(level, seg);
};

/* Create space pieces for a given indent level */
let make_indent_spaces = (indent_level: int): Segment.t =>
  List.init(indent_level, ~f=_ =>
    Piece.Secondary(Secondary.mk_space(Id.mk()))
  );

/* For each linebreak (recursively), remove following spaces and insert
   the count the indent map assigns; a blank line gets none, as its
   spaces would be trailing whitespace. */
let fix_leading_indentation =
    (indent_map: Id.Map.t(int), seg: Segment.t): Segment.t =>
  Segment.map_indents(seg, ~f=(~blank, w, _) =>
    make_indent_spaces(
      blank ? 0 : Id.Map.find(indent_map, w.id) |> Option.value(~default=0),
    )
  );

/* === Multiline comments follow their first row ===
   A multiline comment stores its continuation rows at absolute columns,
   so whatever moves the row its opening `#` sits on must move the rest
   of the comment by the same amount. Comments are matched by id. */

let is_multiline_comment = (w: Secondary.t): bool =>
  Secondary.is_comment(w)
  && String.contains(Secondary.get_string(w.content), '\n');

/* Walk pieces in textual order tracking the column; at each multiline
   comment, on_comment(w, col) gives the text to continue from. `restart`
   resets the column (once) at the first piece it accepts. Grout and
   projectors count as one column: callers only compare walks. */
let walk_columns =
    (
      ~restart: Piece.t => bool=_ => false,
      ~on_comment: (Secondary.t, int) => string,
      seg: Segment.t,
    )
    : unit => {
  let col = ref(0);
  let restarted = ref(false);
  let rec go_seg = (seg: Segment.t) => List.iter(seg, ~f=go_piece)
  and go_piece = (p: Piece.t) => {
    if (! restarted^ && restart(p)) {
      restarted := true;
      col := 0;
    };
    switch (p) {
    | Secondary(w) when Secondary.is_linebreak(w) => col := 0
    | Secondary(w) when is_multiline_comment(w) =>
      let text = on_comment(w, col^);
      col := Token.columns(List.last_exn(String.split(text, ~on='\n')));
    | Secondary(w) => col := col^ + Secondary.columns(w)
    | Grout(_)
    | Projector(_) => col := col^ + 1
    | Tile(t) =>
      List.iteri(
        t.shards,
        ~f=(i, shard) => {
          col := col^ + Token.columns(Tile.token(t, shard));
          switch (List.nth(t.children, i)) {
          | Some(child) => go_seg(child)
          | None => ()
          };
        },
      )
    };
  };
  go_seg(seg);
};

/* Column of each multiline comment's opening `#` */
let comment_columns =
    (~restart: option(Piece.t => bool)=?, seg: Segment.t): Id.Map.t(int) => {
  let cols = ref(Id.Map.empty);
  walk_columns(
    ~restart?,
    seg,
    ~on_comment=(w, col) => {
      cols := Id.Map.set(cols^, ~key=w.id, ~data=col);
      Secondary.get_string(w.content);
    },
  );
  cols^;
};

/* New text for each multiline comment whose `#` sits at a different
   column than in `before`. Later rows see earlier comments already moved,
   so a comment opening on another's continuation row moves with it. */
let realigned_comments =
    (~before: Id.Map.t(int), seg: Segment.t): Id.Map.t(string) => {
  let texts = ref(Id.Map.empty);
  walk_columns(
    seg,
    ~on_comment=(w, col) => {
      let text = Secondary.get_string(w.content);
      switch (Id.Map.find(before, w.id)) {
      | Some(old) when old != col =>
        let text = Token.shift_continuation_rows(col - old, text);
        texts := Id.Map.set(texts^, ~key=w.id, ~data=text);
        text;
      | _ => text
      };
    },
  );
  texts^;
};

let set_comment_texts = (texts: Id.Map.t(string), seg: Segment.t): Segment.t =>
  Id.Map.is_empty(texts)
    ? seg
    : Segment.map_deep(
        List.map(~f=(p: Piece.t) =>
          switch (p) {
          | Secondary(w) =>
            switch (Id.Map.find(texts, w.id)) {
            | Some(text) =>
              Piece.Secondary({
                ...w,
                content: Comment(text),
              })
            | None => p
            }
          | Tile(_)
          | Grout(_)
          | Projector(_) => p
          }
        ),
        seg,
      );

/* Move each multiline comment's continuation rows by how far its `#`
   moved since `before` (columns from comment_columns) */
let follow_comments = (~before: Id.Map.t(int), seg: Segment.t): Segment.t =>
  Id.Map.is_empty(before)
    ? seg : set_comment_texts(realigned_comments(~before, seg), seg);

/* Fix indentation in a segment using the provided indent map.
   Also strips trailing spaces before linebreaks. */
let fix_indentation_in_segment =
    (indent_map: Id.Map.t(int), seg: Segment.t): Segment.t =>
  seg |> strip_trailing_whitespace |> fix_leading_indentation(indent_map);

/* Whole-buffer re-indentation (the Format(Indent) action; also runs
 * before spacing normalization in Format(Spacing)). Rewrites only the
 * leading space runs after linebreaks — never linebreaks themselves.
 * TODO(andrew): once the pretty printer is fixed (it incorporates
 * level_map but has remaining issues), rip out the Format Action.t in
 * favor of an indentation-incorporating PrettyPrint as the single
 * reformat action; related cleanup: the Format/PrettyPrint menu +
 * keybinding split. */
let reindent_segment = (seg: Segment.t): Segment.t =>
  fix_indentation_in_segment(level_map(seg), seg)
  |> follow_comments(~before=comment_columns(seg));
