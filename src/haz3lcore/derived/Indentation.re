/* Computes indentation levels for linebreaks in a segment. Main entry
 * point is `level_map`: a map from linebreak IDs to indent (spaces).
 *
 * Continuation lines (content both before and after a linebreak inside
 * a child) are ambiguous at typing time — the next line could continue
 * the child or complete the form — so indentation is conservative while
 * typing and corrected on Format, when following content is known. */

open Poly;
/* Remove non-contentful items (whitespace and concave grout) */
let trim_non_content: Segment.t => Segment.t =
  List.filter_map(
    ~f=
      fun
      | Piece.Grout({shape: Concave, _}) => None
      | Secondary(s) when Secondary.is_space(s) => None
      | p => Some(p),
  );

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
      let next =
        switch (rest) {
        | [] => None
        | [n, ..._] => Some(n)
        };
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

/* This does not strictly 'complete' a segment but rather does a
 * rough version of it that suffices for indentation calculation.
 * Tail-recursive in segment length (recursion depth is bounded by
 * the number of incomplete tiles, not the number of pieces).
 *
 * EXCEPTION: Case rules are NOT completed. Unlike let bindings where
 * swallowing subsequent content as body makes sense, case rules are
 * fundamentally sibling-oriented - they don't nest into each other.
 * Completing an incomplete `|` by swallowing everything after it as
 * body content produces wrong indentation for what should be siblings. */
let rec shallow_complete_segment = (seg: Segment.t): Segment.t => {
  let rec go = (acc, seg: Segment.t): Segment.t =>
    switch (seg) {
    | [] => List.rev(acc)
    | [Tile(t), ...rest] when !Tile.is_complete(t) && !Tile.is_case_rule(t) =>
      List.rev([
        Piece.Tile({
          ...t,
          shards: List.init(Tile.arity(t), ~f=i => i),
          children: t.children @ [shallow_complete_segment(rest)],
          /* Note: Potentially wrong number of children */
        }),
        ...acc,
      ])
    | [p, ...rest] => go([p, ...acc], rest)
    };
  go([], seg);
};

/* Find the shortest prefix of the segment containing all incomplete tiles
 * followed by two consecutive linebreaks (aka a blank line) */
let incomplete_subseg_before_blank_line =
    (seg: Segment.t): option((Segment.t, Segment.t)) => {
  let rec find_split_point =
          (seg: Segment.t, acc: Segment.t, incomplete_before: bool)
          : option((Segment.t, Segment.t)) => {
    switch (seg) {
    | [] => None
    | [Secondary(w1) as p, Secondary(w2), ...rest]
        when Secondary.is_linebreak(w1) && Secondary.is_linebreak(w2) =>
      let incomplete_before = incomplete_before || !Piece.is_complete(p);
      if (incomplete_before) {
        /* Note: Leaves one linebreak in and one out (empty line) */
        Some((
          List.rev([Piece.Secondary(w1), ...acc]),
          [Secondary(w2), ...rest],
        ));
      } else {
        find_split_point(
          rest,
          [Secondary(w2), Secondary(w1), ...acc],
          incomplete_before,
        );
      };
    | [p, ...rest] =>
      find_split_point(
        rest,
        [p, ...acc],
        incomplete_before || !Piece.is_complete(p),
      )
    };
  };
  find_split_point(seg, [], false);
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
 * tiles at the top level. */
let complete_segment = (seg: Segment.t): Segment.t => {
  switch (incomplete_subseg_before_blank_line(seg)) {
  | None => shallow_complete_segment(seg)
  | Some((before, after)) => shallow_complete_segment(before) @ after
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
  | Tile({shards, children, _} as t) when Tile.is_case_rule(t) =>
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

/* Check if piece is convex grout (hole for missing expression/pattern) */
let is_convex_grout = (p: Piece.t): bool =>
  switch (p) {
  | Grout({shape: Convex, _}) => true
  | _ => false
  };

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

/* Exception for short-circuit lookup of single linebreak's indentation */
exception Found_indent(int);

/* Adds each linebreak's level in `seg` to `into`. `go` only ever `set`s into
   the accumulator and never reads it, so threading it down through the
   children is the same as merging each child's map back up. Keep it that way:
   a lookup in `into` would see a different map under the two shapes. */
let rec go =
        (
          ~not_top,
          ~target_id: option(Id.t)=?,
          ~into=Id.Map.empty,
          base: int,
          seg: Segment.t,
        )
        : Id.Map.t(int) => {
  let complete_trimmed_seg = complete_segment(trim_non_content(seg));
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
  /* a case's rules: a fresh last line goes to rule level, for the next `|` */
  let has_case_rule =
    List.exists(complete_trimmed_seg, ~f=Piece.is_case_rule);
  let (_, map) =
    List.fold2_exn(
      ~f=
        ((level: int, map: Id.Map.t(int)), p: Piece.t, ctx) => {
          let ((prev, next, effective_next), prev_is_lb) = ctx;
          switch (p) {
          | Secondary(w) when Secondary.is_linebreak(w) =>
            let indent =
              switch (prev, next) {
              | (_, Some(next)) when Piece.is_comma(next) => base + 2
              | (Some(prev), _) when Piece.is_comma(prev) => base + 2
              /* module members: reset to member level, one step inside
                 the braces (their `;` has no `in` to exempt it) */
              | (Some(prev), _) when is_module_semi(prev) => base + 2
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
                prev_is_lb ? level : level + 2
              | (None, _) when not_top => base + 2
              /* Check effective_next (skipping linebreaks) for case rule */
              | _
                  when
                    Option.map(~f=Piece.is_case_rule, effective_next)
                    == Some(true) => base
              | (_, Some(next)) when Piece.is_case_rule(next) => base
              | (_, None) => base
              /* A blank line at the end of a child, above the line its
                 closer starts (Enter on the child's last line): it is
                 inside the child, so it gets child level, not the
                 closer's. */
              | (_, Some(Piece.Secondary(w)))
                  when
                    not_top
                    && !has_case_rule
                    && Secondary.is_linebreak(w)
                    && effective_next == None =>
                max(level, base + 2)
              /* If next is linebreak but eff_next is None, effectively at end */
              | _ when effective_next == None => base
              | (_, Some(p)) when Piece.is_infix_delimiter_op_prefix(p) =>
                /* Special case for kw prefixes */
                base
              /* Continuation lines in children: with content before and
               * after the linebreak, use child indentation. Only fires
               * after Format (at typing time next is unknown). max, not
               * base + 2: an incrementor earlier in the child (fun ->)
               * may have raised the running level, which sibling lines
               * must inherit. */
              | (_, Some(_)) when not_top => max(level, base + 2)
              | (_, Some(_)) => level
              };
            switch (target_id) {
            | Some(id) when Id.equal(w.id, id) =>
              raise(Found_indent(indent))
            | Some(_) => (indent, map) /* target mode: skip map add */
            | None => (indent, Id.Map.set(map, ~key=w.id, ~data=indent))
            };
          | Secondary(_)
          | Grout(_)
          | Projector(_) => (level, map)
          | Tile(t) =>
            switch (target_id) {
            | Some(_) =>
              /* target mode: just recurse, don't accumulate */
              List.iter(
                ~f=
                  child =>
                    ignore(go(~not_top=true, ~target_id?, level, child)),
                t.children,
              );
              (level, map);
            | None =>
              let map =
                List.fold_left(
                  ~f=(into, child) => go(~not_top=true, ~into, level, child),
                  ~init=map,
                  t.children,
                );
              (level, map);
            }
          };
        },
      ~init=(base, into),
      complete_trimmed_seg,
      context,
    );
  map;
};

/* The walk consumes the canonical completion's partitioner — the same
   layout-intent reading that decides what the surfaced completion
   absorbs — so indent suggestions agree with the completion about
   which lines belong to an unclosed construct. Lines with content
   partition by their actual layout; a contentless line is no evidence
   (~absorb_empty_lines): the fresh line Enter just made stays inside
   the open construct, where typing will land. Within a partition the
   walk keeps its shallow absorb-reading rather than the completed
   geometry: an owed closer's position is flexible, so it is not a
   wall for next-line typing. */
let partitions = (seg: Segment.t): list(Segment.t) =>
  CanonicalCompletion.partition_segment(~absorb_empty_lines=true, seg)
  |> List.map(~f=fst);

let level_map = (seg: Segment.t): Id.Map.t(int) =>
  seg
  |> partitions
  |> List.fold_left(
       ~f=(into, part) => go(~not_top=false, ~into, 0, part),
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
           ignore(go(~not_top=false, ~target_id, 0, part))
         );
      0;
    }
  ) {
  /* Not found, default to 0 */

  | Found_indent(level) => level
  };

/* === Helper functions for user-managed indentation === */

/* Drop leading space pieces from a segment */
let drop_leading_spaces = (seg: Segment.t): Segment.t =>
  snd(Segment.split_space_run(seg));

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

/* For each linebreak (recursively), remove following spaces and insert
   the count the indent map assigns. */
let fix_leading_indentation =
    (indent_map: Id.Map.t(int), seg: Segment.t): Segment.t => {
  let rec level = (seg: Segment.t): Segment.t =>
    switch (seg) {
    | [] => []
    | [Piece.Secondary(w), ...rest] when Secondary.is_linebreak(w) =>
      let indent = Id.Map.find(indent_map, w.id) |> Option.value(~default=0);
      let rest_without_leading_spaces = drop_leading_spaces(rest);
      let spaces =
        List.init(indent, ~f=_ =>
          Piece.Secondary(Secondary.mk_space(Id.mk()))
        );
      [Piece.Secondary(w), ...spaces] @ level(rest_without_leading_spaces);
    | [p, ...rest] => [p, ...level(rest)]
    };
  Segment.map_deep(level, seg);
};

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
      col := Token.columns(Util.ListUtil.last(String.split(text, ~on='\n')));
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

/* Create space pieces for a given indent level */
let make_indent_spaces = (indent_level: int): Segment.t =>
  List.init(indent_level, ~f=_ =>
    Piece.Secondary(Secondary.mk_space(Id.mk()))
  );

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
