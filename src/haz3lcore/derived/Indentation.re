/* Computes indentation levels for linebreaks in a segment. Main entry
 * point is `level_map`: a map from linebreak IDs to indent (spaces).
 *
 * Continuation lines (content both before and after a linebreak inside
 * a child) are ambiguous at typing time — the next line could continue
 * the child or complete the form — so indentation is conservative while
 * typing and corrected on Format, when following content is known. */

open Poly;
/* Remove non-contentful items (whitespace and concave grout) */
let trim_non_content = (~members, seg: Segment.t) =>
  List.filter_map(
    seg,
    ~f=
      fun
      | Piece.Grout({ shape: Concave, _ }) when !members => None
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

/* Until the arrow is present, a leading bar may still become `|>`.
   Shallow completion synthesizes arrows, so remember which are pending. */
let is_rule_delimiter = (~pending=Id.Set.empty, t: Tile.t) =>
  Tile.is_case_rule(t) && Tile.is_complete(t) && !Id.Set.mem(pending, t.id);

/* A case rule belongs to the nearest enclosing case, so it ends the
 * pending child of any other open tile before it, along with the
 * linebreaks and spaces just before it (a typed leading delimiter starts
 * a line at its tile's level). Splits what follows an open tile into
 * (its pending child, the rest at the tile's own level). An open case
 * met first owns the rules after it, so there is no split. */
let split_at_rule = (rest: Segment.t): (Segment.t, Segment.t) => {
  let rec back_off = (acc: Segment.t, after: Segment.t) =>
    switch (acc) {
    | [] => ([], after)
    | [Piece.Secondary({ content: Whitespace(s), _ }) as p, ...acc]
        when String.equal(s, Token.space) || String.equal(s, Token.linebreak) =>
      back_off(acc, [p, ...after])
    /* Comments stay in the open tile's pending child (matching where
       Enter placed them while typing it), along with any other content. */
    | [Piece.Secondary({ content: Whitespace(_) | Comment(_), _ }), ..._]
    | [Piece.Tile(_), ..._]
    | [Piece.Grout(_), ..._]
    | [Piece.Projector(_), ..._] => (List.rev(acc), after)
    };
  let rec scan = (acc: Segment.t, xs: Segment.t) =>
    switch (xs) {
    | [] => (rest, [])
    | [p, ..._] when Segment.is_open_case(p) => (rest, [])
    | [Tile(t), ..._] when is_rule_delimiter(t) => back_off(acc, xs)
    | [(Tile(_) | Secondary(_) | Grout(_) | Projector(_)) as p, ...xs] =>
      scan([p, ...acc], xs)
    };
  scan([], rest);
};

/* Peel off the single final linebreak of a trimmed segment (if any).
   When a child is followed by a typed shard of its enclosing tile
   (`not_top && !pending_close`), that final linebreak starts the typed
   shard's line and belongs to the enclosing tile, not to any unfinished
   inner tile's pending child. Blank lines above it stay in the prefix,
   so a blank line just above a typed closer stays inside the block. */
let split_trailing_linebreak = (seg: Segment.t): (Segment.t, Segment.t) =>
  switch (List.rev(seg)) {
  | [Piece.Secondary({ content: Whitespace(s), _ }) as p, ...rest]
      when String.equal(s, Token.linebreak) => (
      List.rev(rest),
      [p],
    )
  | []
  | [Piece.Secondary({ content: Whitespace(_) | Comment(_), _ }), ..._]
  | [Piece.Tile(_), ..._]
  | [Piece.Grout(_), ..._]
  | [Piece.Projector(_), ..._] => (seg, [])
  };

/* This does not strictly 'complete' a segment but rather does a
 * rough version of it that suffices for indentation calculation.
 * Tail-recursive in segment length (recursion depth is bounded by
 * the number of incomplete tiles, not the number of pieces).
 *
 * Pending delimiters come last: an incomplete tile's missing shards
 * are placed at the END of what follows it, so everything after its
 * last typed shard becomes that shard's child (the block the user is
 * typing in), never a later child behind a delimiter not yet typed.
 * The one thing that ends that child early is a case rule of an
 * enclosing case (`split_at_rule`). `~completed` collects the ids of the
 * tiles completed this way; the last child of each has no typed closer
 * after it (see `go`).
 *
 * Only tiles that still have their opening shard (first shard 0) are
 * completed. A tile whose first shard is not its opener (a leftover `)` after
 * its `(` was deleted, or a leftover middle shard such as `then`, `else` or
 * `in` after its opener was deleted) is backwards-incomplete: it does not open
 * a block, so what follows it must not become its child. */
let shallow_complete_segment' =
    (~completed: ref(list(Id.t)), seg: Segment.t): Segment.t => {
  let rec go = (~seek_rule, acc, seg: Segment.t): Segment.t =>
    switch (seg) {
    | [] => List.rev(acc)
    /* Missing middle shards (e.g. `let x in`) don't open a new child,
       and backwards-incomplete tiles (missing opener) don't either. */
    | [Tile(t), ...rest]
        when
          !Tile.has_end(Right, t)
          && Tile.l_shard(t) == 0
          /* Unfinished members still end at the separator or closing brace. */
          && t.sort != Mod
          && t.sort != Sig =>
      completed := [t.id, ...completed^];
      /* Once split_at_rule has found the boundary, no nested opener
         can encounter a rule before it, unless it opens a new case.
         Scanning each nested suffix again would be quadratic. */
      let is_case = Tile.is_case(t);
      let (child, after) =
        seek_rule && !is_case ? split_at_rule(rest) : (rest, []);
      let child = go(~seek_rule=is_case, [], child);
      go(
        ~seek_rule,
        [
          Piece.Tile({
            ...t,
            shards: List.range(0, Tile.arity(t)),
            children: t.children @ [child],
            /* Note: Potentially wrong number of children */
          }),
          ...acc,
        ],
        after,
      );
    | [(Tile(_) | Grout(_) | Secondary(_) | Projector(_)) as p, ...rest] =>
      go(~seek_rule, [p, ...acc], rest)
    };
  go(~seek_rule=true, [], seg);
};

let shallow_complete_segment = (seg: Segment.t): Segment.t =>
  shallow_complete_segment'(~completed=ref([]), seg);

/* An incomplete case rule is just the `|` without the `=>`.
 * This has shards [0] instead of [0, 1]. */
let is_incomplete_case_rule = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) when Tile.is_case_rule(t) => t.shards == [0]
  | _ => false
  };

/* After a member, return to its own level. The operator gap of
   a missing semicolon can be on either side of the line break. */
let member_boundary = (prev, next) => {
  let gap =
    fun
    | Piece.Grout({ shape: Concave, _ }) => true
    | _ => false;
  Option.exists(prev, ~f=p => Piece.is_semi(p) || gap(p))
  || Option.exists(next, ~f=gap);
};

/* Linebreaks following these tiles should increment the indent. Basically
 * any non-infix-operator tiles which are concave on the right, except
 * for definition forms */
let is_incrementor = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) =>
    switch (Tile.shapes(t)) {
    | _ when Tile.ends_with_in(t) => false
    /* A leftover delimiter such as `->` after deleting `fun` opens no block. */
    | (_, Concave(_)) when Tile.is_multidelimiter(t) =>
      Tile.has_end(Left, t)
    | _ => false
    }
  | _ => false
  };

/* Exception for short-circuit lookup of single linebreak's indentation */
exception Found_indent(int);

/* Use the partitioner's starting level. Only a member body inherits
   the indentation of its opening line. Elsewhere the child starts at
   the spaces on its own first row. */
let first_row_limit = (start, part: Segment.t): int => {
  let (spaces, rest) = Segment.split_space_run(part);
  let rec first =
    fun
    | [] => Int.max_value
    | [p, ..._] when Piece.is_linebreak(p) => Int.max_value
    | [Piece.Tile(t), ..._] when !Tile.is_complete(t) =>
      CanonicalCompletion.opening_indent(start, List.length(spaces), t)
    | [_, ...rest] => first(rest);
  first(rest);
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
/* Adds each linebreak's level in `seg` to `into`.

   `~pending_close`: no typed shard follows `seg` (it is the last child
   of a tile completed by the indentation walk), so its trailing lines are
   inside the block, not the line of a closer. `~pending`: ids of tiles
   completed by an enclosing call, whose last child is such a segment.

   `go` only ever `set`s into the accumulator and never reads it, so
   threading it down through the children is the same as merging each
   child's map back up. Keep it that way: a lookup in `into` would see a
   different map under the two shapes. */
let rec go =
        (
          ~not_top,
          ~new_member=false,
          ~root: Sort.t,
          ~pending_close=false,
          ~pending=Id.Set.empty,
          ~opening_indent=(_, level) => level,
          ~ignore_indent=?,
          ~target_id: option(Id.t)=?,
          ~into=Id.Map.empty,
          base: int,
          seg: Segment.t,
        )
        : Id.Map.t(int) => {
  /* Only the last partition of a real child can meet its typed
     closer. A blank line ending any earlier partition still belongs
     to the open block above it. Read layout before trimming spaces. */
  let members = root == Mod || root == Sig;
  /* Keep open forms for the partition. Shallow completion will indent
     a new line inside one, but leave a flush sibling out. */
  let first =
    members && not_top ? Some(CanonicalCompletion.member_level(base)) : None;
  let indent = (~more=false, into, line) => {
    let parts =
      CanonicalCompletion.partition_segment(
        ~absorb_empty_lines=true,
        ~first?,
        ~ignore_indent?,
        line,
      );
    let last = List.length(parts) - 1;
    List.foldi(
      parts,
      ~init=(into, None),
      ~f=(i, (into, boundary), (part, incomplete)) => {
        let opening = List.hd(incomplete);
        let (into, next) =
          go_part(
            ~boundary,
            ~first=opening,
            ~not_top,
            ~members,
            ~new_member,
            ~pending_close=pending_close || not_top && (more || i < last),
            ~pending,
            ~opening_indent,
            ~ignore_indent?,
            ~target_id?,
            ~into,
            base,
            part,
          );

        (into, Option.map(next, ~f=min(first_row_limit(first, part))));
      },
    )
    |> fst;
  };
  members && List.exists(seg, ~f=p => !Piece.is_complete(p))
    /* Only the last member can meet the enclosing brace. */
    ? {
      let lines = CanonicalCompletion.member_lines(~sort=root, seg);
      let last = List.length(lines) - 1;
      List.foldi(lines, ~init=into, ~f=(i, into, line) =>
        indent(~more=i < last, into, line)
      );
    }
    : indent(into, seg);
}
and go_part =
    (
      ~boundary,
      ~first: option(Tile.t),
      ~not_top,
      ~new_member,
      ~members,
      ~pending_close,
      ~pending,
      ~opening_indent,
      ~ignore_indent=?,
      ~target_id=?,
      ~into,
      base,
      seg,
    ) => {
  /* A flush sibling must stay no deeper than the first unfinished
     tile after indentation. Shallow completion preserves its id. */
  let next_boundary = ref(None);
  let completed = ref([]);
  let trimmed = trim_non_content(~members, seg);
  let complete_trimmed_seg =
    if (not_top && !pending_close) {
      let (prefix, trailing_lb) = split_trailing_linebreak(trimmed);
      shallow_complete_segment'(~completed, prefix) @ trailing_lb;
    } else {
      shallow_complete_segment'(~completed, trimmed);
    };
  let pending = List.fold_left(~f=Id.Set.add, ~init=pending, completed^);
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
  let (_, map) =
    List.fold2_exn(
      ~f=
        ((level: int, map: Id.Map.t(int)), p: Piece.t, ctx) => {
          let ((prev, next, effective_next), prev_is_lb) = ctx;
          switch (p) {
          | Secondary(w) when Secondary.is_linebreak(w) =>
            let indent =
              switch (prev, next) {
              /* The last line of a child whose next shard is typed:
                 this linebreak starts that shard's line, at the
                 enclosing tile's level regardless of what precedes it
                 (even an unfinished inner incrementor or any future
                 piece kind); `prev` is a fixed `option`. */
              | (None | Some(_), None)
                  when not_top && !pending_close && !(members && new_member) => base
              | (_, Some(next)) when Piece.is_comma(next) => base + 2
              | (Some(prev), _) when Piece.is_comma(prev) => base + 2
              | _ when members && member_boundary(prev, effective_next) =>
                not_top ? base + 2 : base
              /* Only the linebreak directly before a rule sets its margin.
                 Looking through blank lines here would take Enter out of
                 the previous arm before the user types anything. */
              | (None | Some(_), Some(Tile(t)))
                  when is_rule_delimiter(~pending, t) => base
              /* Incomplete case rules (just `|`) shouldn't increment.
               * An incomplete `|` is Concave on right, so would match
               * is_incrementor without this check. */
              | (Some(prev), _) when is_incomplete_case_rule(prev) => base
              /* only the FIRST linebreak after an incrementor takes
                 the +2; consecutive linebreaks inherit its level */
              | (Some(prev), _) when is_incrementor(prev) =>
                prev_is_lb ? level : level + 2
              | (None, _) when not_top => base + 2
              /* Blank lines before a rule and a bar without its arrow
                 keep the running level, even for a one-line arm. */
              | (None | Some(_), Some(_))
                  when Option.exists(effective_next, ~f=Piece.is_case_rule) => level
              /* Enter makes room for another member. Formatting a
                 closing brace itself still brings it back to base. */
              | _
                  when
                    members
                    && not_top
                    && (new_member || Option.is_some(next))
                    && Option.is_none(effective_next) =>
                base + 2
              /* The last line of a child. With its closer typed, this
                 is the closer's line, at the tile's level (a typed
                 leading delimiter dedents its line). With the closer
                 pending, the line is still inside the block: keep the
                 block's level, as Enter on any other line of it does. */
              | (_, None) => pending_close ? level : base
              /* A blank line at the end of a child, above the line its
                 closer starts on: inside the block too, regardless of
                 what precedes it or any future piece kind; this rule
                 depends only on `effective_next` (`next` is always
                 `Some` here since `(_, None)` matched above). */
              | (None | Some(_), Some(_)) when Option.is_none(effective_next) =>
                not_top || pending_close ? level : base
              | (_, Some(p)) when Piece.is_infix_delimiter_op_prefix(p) =>
                /* Backspacing a keyword resumes the running level. A
                   prefix after an indented body stays inside it, while
                   en after flush case rules stays with those rules. */
                Option.exists(ignore_indent, ~f=lost => lost(w.id))
                  ? level : base
              /* Continuation lines in children: with content before and
               * after the linebreak, use child indentation. Only fires
               * after Format (at typing time next is unknown). max, not
               * base + 2: an incrementor earlier in the child (fun ->)
               * may have raised the running level, which sibling lines
               * must inherit. */
              | (_, Some(_)) when not_top => max(level, base + 2)
              | (_, Some(_)) => level
              };
            let indent =
              switch (prev, effective_next, boundary) {
              | (None, None, Some(_)) => base /* The closing shard owns the line. */
              | (None, Some(_), Some(limit)) => min(indent, limit)
              | _ => indent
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
            switch (first) {
            | Some(tile)
                when
                  Option.is_none(next_boundary^) && Id.equal(tile.id, t.id) =>
              /* A blank line separates the parts regardless of depth. */
              let blank =
                Option.exists(List.last(trimmed), ~f=Piece.is_linebreak);
              next_boundary := Some(blank ? base + 2 : level);
            | _ => ()
            };
            /* Local edits leave the opener where the user put it. */
            let opening = opening_indent(t.id, level);
            /* An inline member has its own level even on the brace line. */
            let opening =
              members && not_top
                ? max(opening, CanonicalCompletion.member_level(base))
                : opening;
            let last_child = List.length(t.children) - 1;
            let map =
              List.foldi(
                t.children,
                ~init=map,
                ~f=(i, into, child) => {
                  let root =
                    Mold.child_sort(
                      Tile.mold(t),
                      List.nth_exn(t.shards, i),
                    );
                  go(
                    ~not_top=true,
                    ~root,
                    ~pending_close=
                      i == last_child && Id.Set.mem(pending, t.id),
                    ~pending,
                    ~opening_indent,
                    ~ignore_indent?,
                    ~new_member,
                    ~target_id?,
                    ~into,
                    opening,
                    child,
                  );
                },
              );
            (level, map);
          };
        },
      ~init=(
        members && not_top ? CanonicalCompletion.member_level(base) : base,
        into,
      ),
      complete_trimmed_seg,
      context,
    );
  (map, next_boundary^);
};

let level_map =
    (~root=Sort.Exp, ~ignore_indent=?, ~opening_indent=?, seg: Segment.t)
    : Id.Map.t(int) =>
  go(~not_top=false, ~root, ~ignore_indent?, ~opening_indent?, 0, seg);

/* === Helper functions for user-managed indentation === */

/* Strip trailing spaces before each linebreak in a segment.
   Also processes tile children recursively. */
let strip_trailing_whitespace = (seg: Segment.t): Segment.t => {
  let level = (seg: Segment.t): Segment.t => {
    let rec go = (acc: Segment.t, seg: Segment.t): Segment.t =>
      switch (seg) {
      | [] => List.rev(acc)
      | [Piece.Secondary(w) as p, ...rest] when Secondary.is_linebreak(w) =>
        /* acc is already reversed, with any trailing spaces at its head. */
        go([p, ...List.drop_while(acc, ~f=Piece.is_space)], rest)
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
   the count the indent map assigns. */
let fix_leading_indentation =
    (indent_map: Id.Map.t(int), seg: Segment.t): Segment.t =>
  Segment.map_indents(seg, ~f=(w, _) =>
    make_indent_spaces(
      Id.Map.find(indent_map, w.id) |> Option.value(~default=0),
    )
  );

/* === Multiline comments follow their first row ===
   A multiline comment stores its continuation rows at absolute columns,
   so whatever moves the row its opening `#` sits on must move the rest
   of the comment by the same amount. Comments are matched by id. */

let is_multiline_comment = (w: Secondary.t): bool =>
  Secondary.is_comment(w)
  && String.contains(Secondary.get_string(w.content), '\n');

/* Visit each piece once, interleaving the shards of a tile with its
   children. Both comment columns and leading delimiters need this order. */
let iter_layout = (~piece, ~shard, seg) => {
  let rec walk = (seg: Segment.t) =>
    List.iter(
      seg,
      ~f=p => {
        piece(p);
        switch (p) {
        | Tile(t) =>
          List.iteri(
            t.shards,
            ~f=(i, index) => {
              shard(t, index);
              Option.iter(List.nth(t.children, i), ~f=walk);
            },
          )
        | Grout(_)
        | Projector(_)
        | Secondary(_) => ()
        };
      },
    );
  walk(seg);
};

/* Local edits leave opening lines where the user placed them. Collect
   their margins in the same walk that observes each line's first token. */
let opening_indents = (~local=true, ~line=(_, _) => (), seg) => {
  let indent = ref(0);
  let leading = ref(true);
  let openings = ref(Id.Map.empty);
  let open_lb = ref(None);
  let see = k => {
    leading := false;
    switch (open_lb^) {
    | Some(id) =>
      line(id, k);
      open_lb := None;
    | None => ()
    };
  };
  let piece = (p: Piece.t) =>
    switch (p) {
    | Secondary(w) when Secondary.is_linebreak(w) =>
      see(None);
      open_lb := Some(w.id);
      leading := true;
      indent := 0;
    | Secondary(w) when Secondary.is_space(w) =>
      if (leading^) {
        incr(indent);
      }
    | Grout(_) => ()
    | Tile(t) =>
      if (local && Tile.is_multidelimiter(t)) {
        openings := Id.Map.set(openings^, ~key=t.id, ~data=indent^);
      }
    | Secondary({ content: Comment(text), _ }) =>
      /* An opener after the closing # is on the comment's last row. */
      Option.iter(String.rsplit2(text, ~on='\n'), ~f=((_, row)) =>
        indent := Token.leading_spaces(row)
      );
      see(None);
    | Secondary({ content: Whitespace(_), _ })
    | Projector(_) => see(None)
    };
  iter_layout(
    ~piece,
    ~shard=
      (t, index) =>
        if (leading^) {
          see(Some((t, index)));
        },
    seg,
  );
  see(None);
  (id, level) => Id.Map.find(openings^, id) |> Option.value(~default=level);
};

/* Look up indentation for a single linebreak by ID.
 * Uses exception-based short-circuit for efficiency. */
let level_of =
    (
      ~root=Sort.Exp,
      ~new_member=false,
      ~local,
      ~target_id: Id.t,
      seg: Segment.t,
    )
    : int =>
  try({
    let opening_indent = local ? Some(opening_indents(seg)) : None;
    ignore(
      go(
        ~not_top=false,
        ~root,
        ~new_member,
        ~opening_indent?,
        ~target_id,
        0,
        seg,
      ),
    );
    0;
  }) {
  /* Not found, default to 0 */

  | Found_indent(level) => level
  };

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
  let piece = (p: Piece.t) => {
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
    | Tile(_) => ()
    };
  };
  iter_layout(
    ~piece,
    ~shard=(t, i) => col := col^ + Token.columns(Tile.token(t, i)),
    seg,
  );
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
    (
      ~shift: (Id.t, int, string) => string=(_, delta, text) =>
                                              Token.shift_continuation_rows(
                                                delta,
                                                text,
                                              ),
      ~before: Id.Map.t(int),
      seg: Segment.t,
    )
    : Id.Map.t(string) => {
  let texts = ref(Id.Map.empty);
  walk_columns(
    seg,
    ~on_comment=(w, col) => {
      let text = Secondary.get_string(w.content);
      switch (Id.Map.find(before, w.id)) {
      | Some(old) when old != col =>
        let text = shift(w.id, col - old, text);
        texts := Id.Map.set(texts^, ~key=w.id, ~data=text);
        text;
      | _ => text
      };
    },
  );
  texts^;
};

let set_comment_texts = (texts: Id.Map.t(string), seg: Segment.t): Segment.t =>
  List.map(seg, ~f=(p: Piece.t) =>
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
  );

/* Move each multiline comment's continuation rows by how far its `#`
   moved since `before` (columns from comment_columns) */
let follow_comments = (~before: Id.Map.t(int), seg: Segment.t): Segment.t => {
  let texts = realigned_comments(~before, seg);
  Id.Map.is_empty(texts)
    ? seg : Segment.map_deep(set_comment_texts(texts), seg);
};

/* Fix indentation in a segment using the provided indent map.
   Also strips trailing spaces before linebreaks. */
let fix_indentation_in_segment =
    (indent_map: Id.Map.t(int), seg: Segment.t): Segment.t =>
  seg |> fix_leading_indentation(indent_map) |> strip_trailing_whitespace;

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
