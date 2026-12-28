/* Where completion's layout reading ends an unfinished member: the
   partition by layout (blank lines, indentation) completion reads, and the
   member-line rule over it. At a member level an unfinished member ends
   before its MEMBER LINE, the next line at-or-left of its first that
   doesn't continue it. Completion cuts its units there (and synthesizes
   the member's `;`); ItemSpans' Read levels cut the parse and the layout
   there too, so an open form stays in its member. Lines are read by
   level, as Indentation reads them: a line's indentation, and on a
   module's `{` line the module's member level, so a member started there
   reads as one on a line of its own. A segment starting mid-line is given
   its line's level as [~line]. Pure piece structure. */

open Util;

/* a sort whose level is a member list: a module's body, or a
   signature's */
let at_members: Sort.t => bool = Sort.is_member_list;

/* A member head is a tile of a member form, whatever sort it was read at: the
   form tells the variable `let` from a sig's `let`, which have one label. A
   projector is not one, even over a member: its syntax is a parenthesized term
   (ProjectorPerform.init), a convex atom in the piece structure, so it holds an
   operand's place, never a member's head */
let is_member_head = (p: Piece.t): bool =>
  switch (p) {
  | Tile({ form: Compound(_), _ } as t) =>
    Form.is_member_label(Tile.label(t))
  | Tile({ form: Tok(_) | TokInfix(_), _ })
  | Grout(_)
  | Secondary(_)
  | Projector(_) => false
  };

/* A missing operator before a declaration is a missing member separator,
   even on a more indented line. Typing in the previous value can have
   opened the expression form instead. Keep a written "in", and never
   squeeze extra shards into a signature's single-word head. */
let recover_heads = (~sort, seg: Segment.t): Segment.t => {
  /* Most levels have no such gap. Only copy one that needs a repair. */
  let pieces = lazy(Array.of_list(seg));
  let rec scan = (gap, i, ps: Segment.t) =>
    switch (ps) {
    | [] => ()
    | [Secondary(_), ...ps] => scan(gap, i + 1, ps)
    | [Grout({ shape: Concave, _ }), ...ps] => scan(true, i + 1, ps)
    | [Tile(t), ...ps]
        when
          gap
          && Tile.is_definition_form(t)
          && Tile.has_end(Left, t)
          && !Tile.has_end(Right, t) =>
      switch (Form.Expansion.try_get(sort, Tile.token(t, 0))) {
      | Some((label, _))
          when
            Form.is_member_label(label)
            && Tile.r_shard(t) < List.length(label) =>
        let (form, sort) = Form.classify_label(sort, label);
        Lazy.force(pieces)[i] =
          Piece.Tile({
            ...t,
            form,
            sort,
          });
      | _ => ()
      };
      scan(false, i + 1, ps);
    | [_, ...ps] => scan(false, i + 1, ps)
    };
  if (at_members(sort)) {
    scan(false, 0, seg);
  };
  Lazy.is_val(pieces)
    ? Segment.remold(Array.to_list(Lazy.force(pieces)), sort) : seg;
};

/* ---- line levels ---- */

/* the spaces of one step of indentation, as Indentation gives them */
let indent_step = 2;

/* the member level of a module whose `{` is on a line at [level]: where
   Enter indents the module's own-line members */
let member_level = (level: int): int => level + indent_step;

/* the level that the first line of a tile's child of that sort has, the tile
   on a line at [level]: a member list's is its members' */
let child_level = (sort: Sort.t, level: int): int =>
  at_members(sort) ? member_level(level) : level;

/* Concave grout is boundary debris from a missing separator or operator
   (sanitation drops it); leading-space and line-start readers skip it so
   indentation and continuation checks agree before and after regrout. */
let is_concave_grout = (p: Piece.t): bool =>
  switch (p) {
  | Grout({ shape: Concave, _ }) => true
  | Grout({ shape: Convex, _ })
  | Tile(_)
  | Secondary(_)
  | Projector(_) => false
  };

/* the spaces from [arr]'s piece [j] on */
let spaces_from = (arr: array(Piece.t), j: int): int => {
  let rec go = (k, n) =>
    if (k >= Array.length(arr)) {
      n;
    } else if (Piece.is_space(arr[k])) {
      go(k + 1, n + 1);
    } else if (is_concave_grout(arr[k])) {
      go(k + 1, n);
    } else {
      n;
    };
  go(j, 0);
};

/* the level of the line holding [arr]'s piece [i] ([Array.length(arr)]:
   its end), of a segment that is [arr] from [from] on: the indentation
   after its last linebreak before [i], else its first line's, [line] when
   it starts mid-line, else its leading spaces. Only the segment's own
   linebreaks start its lines: one inside a tile is the tile's, as
   Indentation reads levels */
let level_at =
    (~line: option(int), ~from=0, arr: array(Piece.t), i: int): int => {
  let rec back = j =>
    j < from ? None : Piece.is_linebreak(arr[j]) ? Some(j) : back(j - 1);
  switch (back(i - 1), line) {
  | (Some(j), _) => spaces_from(arr, j + 1)
  | (None, Some(l)) => l
  | (None, None) => spaces_from(arr, from)
  };
};

/* the same, read piece by piece: a line's level so far, and whether only its
   indentation was read yet */
let line_start = (line: option(int)): (int, bool) =>
  switch (line) {
  | Some(level) => (level, false)
  | None => (0, true)
  };
let line_step = ((level, run): (int, bool), p: Piece.t): (int, bool) =>
  Piece.is_linebreak(p)
    ? (0, true)
    : run && Piece.is_space(p)
        ? (level + 1, true)
        : run && is_concave_grout(p) ? (level, true) : (level, false);

/* the level of the line [seg] ends on, where what follows it starts:
   [seg] is cut after a separator or before a linebreak, so what follows
   starts past that line's indentation */
let line_after = (~line: option(int), seg: Segment.t): option(int) =>
  Some(fst(List.fold_left(~f=line_step, ~init=line_start(line), seg)));

/* Leading spaces of a line, skipping any concave grout at the line's start
   (boundary debris from a missing separator or operator, as in member_line_sort). */
let count_leading_spaces = (seg: Segment.t): int => {
  let rec go = n =>
    fun
    | [Piece.Secondary(s), ...rest] when Secondary.is_space(s) =>
      go(n + 1, rest)
    | [Piece.Grout({ shape: Concave, _ }), ...rest] => go(n, rest)
    | [
        Piece.Secondary(_) | Grout({ shape: Convex, _ }) | Tile(_) |
        Projector(_),
        ..._,
      ]
    | [] => n;
  go(0, seg);
};

/* A line opening with [head] continues the line above: (a) a NAKED rule
   tile (healthy rules live inside their case tile), or (c) a concave-LEFT
   piece — an infix or postfix operator, a comma, a stranded closer shard —
   which requires a left operand from the previous line, so it cannot start
   anything new (`+ 2` under an unclosed paren is a continuation, whatever
   its indent). A projector is convex. Grout and secondary never
   continue, for each caller its own reason: [lead] skips secondary and
   concave grout as boundary debris, so what reaches here is convex;
   [continuation_line] skips spaces and concave grout, so a comment or a
   convex hole can open its line, and neither is evidence that the line
   continues */
let continues = (head: Piece.t): bool =>
  switch (head) {
  | Tile(t) =>
    Tile.is_case_rule(t)
    || (
      switch (Tile.shapes(t)) {
      | (Concave(_), _) => true
      | (Convex, _) => false
      }
    )
  | Grout(_)
  | Secondary(_)
  | Projector(_) => false
  };

/* Single-pass partitioning; returns (subsegment, its incomplete tiles)
 * pairs. Splits (only after an incomplete tile) on: (1) a blank line
 * (two consecutive linebreaks); (2) with ~use_indent_heuristic, a
 * linebreak followed by content indented <= the first incomplete
 * tile's indent — read as intent to start something new. Indentation
 * calculation must disable (2): indentation uses completion,
 * completion uses indentation. */
/* Continuation lines: the indent heuristic reads same-indent as
   "not mine", but broken multiline forms put their own material at
   the head indent. Evidence-gated exceptions (neither can occur in
   healthy code): a line whose first content piece [continues] the
   line above ((a) and (c) there), or is (b) a bare token
   proper-prefixing a delimiter some incomplete tile of this partition
   still expects (`en` under a case missing its end, `els` under an if
   missing its else) continues the partition. */
let continuation_line = (incomplete_acc: list(Tile.t), rest: Segment.t): bool => {
  /* skips spaces and concave grout (boundary debris): a linebreak IS the
     line's first content here */
  let first_content = (sg: Segment.t) =>
    Segment.next_content(
      ~skip=p => Piece.is_space(p) || is_concave_grout(p),
      sg,
      0,
    )
    |> Option.map(~f=snd);
  /* (b) a bare token proper-prefixing a delimiter an incomplete tile
     still expects */
  let prefixes_missing = (t: Tile.t): bool =>
    List.exists(incomplete_acc, ~f=(it: Tile.t) =>
      Tile.missing_shard_indices(it)
      |> List.exists(~f=i => Tile.begins_token(t, Tile.token(it, i)))
    );
  switch (first_content(rest)) {
  | Some(head) when continues(head) => true
  | Some(Tile(t)) => prefixes_missing(t)
  | Some(Grout(_) | Secondary(_) | Projector(_))
  | None => false
  };
};

/* Does this line (the pieces up to its linebreak) carry any user
   content? Spaces and grout are not content; comments are. Used by
   ~absorb_empty_lines: a contentless line is no evidence of intent,
   so the relative-indent heuristic has nothing to read there. */
let line_has_content = (rest: Segment.t): bool => {
  let rec scan = (sg: Segment.t) =>
    switch (sg) {
    | [] => false
    | [Piece.Secondary(w), ..._] when Secondary.is_linebreak(w) => false
    | [Piece.Secondary(w), ...tl] when Secondary.is_space(w) => scan(tl)
    | [Piece.Grout(_), ...tl] => scan(tl)
    | [_, ..._] => true
    };
  scan(rest);
};

let opens_members = Tile.opens_members;

/* a member list's closer that is a tile by itself, its `{` elsewhere or gone */
let closes_members = (t: Tile.t): bool =>
  !Tile.has_end(Left, t)
  && at_members(fst(Mold.nibs(~index=Tile.l_shard(t), Tile.mold(t))).sort);

/* does the next line with content begin with a rule? */
let starts_rule = (seg: Segment.t): bool =>
  switch (
    Segment.next_content(
      ~skip=
        p =>
          Piece.is_linebreak(p) || Piece.is_space(p) || Piece.is_grout(p),
      seg,
      0,
    )
  ) {
  | Some((_, Tile(t))) => Tile.is_case_rule(t)
  | Some((_, Grout(_) | Secondary(_) | Projector(_)))
  | None => false
  };

/* a `case` whose rules may go on below */
let is_open_case = (t: Tile.t): bool =>
  Tile.is_case(t) && Tile.has_end(Left, t) && !Tile.has_end(Right, t);

/* [line]: the level of [seg]'s first line, when it starts mid-line */
let partition_segment =
    (
      ~use_indent_heuristic=true,
      ~absorb_empty_lines=false,
      ~keep_trailing_linebreak=false,
      ~line: option(int)=None,
      seg: Segment.t,
    )
    : list((Segment.t, list(Tile.t))) => {
  /* [parts], the partitions before, last one first, keeps the recursion a tail
     call: each line of a paste can be a partition. */
  let rec go =
          (
            parts: list((Segment.t, list(Tile.t))),
            seg: Segment.t,
            acc: Segment.t,
            incomplete_acc: list(Tile.t),
            incomplete_before: bool,
            line_indent: int, /* spaces since last linebreak */
            past_indent: bool, /* have we seen non-space on this line? */
            incomplete_indent: option(int),
          ) /* indent of first incomplete tile */
          : list((Segment.t, list(Tile.t))) => {
    switch (seg) {
    | [] => List.rev([(List.rev(acc), List.rev(incomplete_acc)), ...parts])

    /* Heuristic 1: blank line (two consecutive linebreaks), except before a
       rule that an unclosed `case` takes, and in a member list (an unclosed
       `{`, whatever before or after it is open too: at an expression level its
       `module` lacks the `in`), whose members blank lines part; the indent rule
       still ends it */
    | [Secondary(w1), Secondary(w2), ...rest]
        when
          Secondary.is_linebreak(w1)
          && Secondary.is_linebreak(w2)
          && incomplete_before
          && (
            List.exists(~f=opens_members, incomplete_acc)
            || List.exists(~f=is_open_case, incomplete_acc)
            && starts_rule(rest)
          ) =>
      go(
        parts,
        [Secondary(w2), ...rest],
        [Secondary(w1), ...acc],
        incomplete_acc,
        incomplete_before,
        0,
        false,
        incomplete_indent,
      )
    | [Secondary(w1), Secondary(w2), ...rest]
        when Secondary.is_linebreak(w1) && Secondary.is_linebreak(w2) =>
      if (incomplete_before) {
        let current = List.rev([Piece.Secondary(w1), ...acc]);
        let current_incomplete = List.rev(incomplete_acc);
        go(
          [(current, current_incomplete), ...parts],
          rest,
          [Secondary(w2)],
          [],
          false,
          0,
          false,
          None,
        );
      } else {
        go(
          parts,
          rest,
          [Secondary(w2), Secondary(w1), ...acc],
          incomplete_acc,
          false,
          0,
          false,
          incomplete_indent,
        );
      }

    /* Heuristic 2: relative indent */
    | [Secondary(w), ...rest]
        when
          use_indent_heuristic
          && Secondary.is_linebreak(w)
          && !(keep_trailing_linebreak && List.is_empty(rest)) =>
      let spaces_after = count_leading_spaces(rest);
      switch (incomplete_indent) {
      | Some(inc_ind)
          when
            incomplete_before
            && spaces_after <= inc_ind
            && (!absorb_empty_lines || line_has_content(rest))
            && !continuation_line(incomplete_acc, rest) =>
        let current = List.rev(acc);
        let current_incomplete = List.rev(incomplete_acc);
        go(
          [(current, current_incomplete), ...parts],
          rest,
          [Secondary(w)],
          [],
          false,
          0,
          false,
          None,
        );
      | _ =>
        go(
          parts,
          rest,
          [Secondary(w), ...acc],
          incomplete_acc,
          incomplete_before,
          0,
          false,
          incomplete_indent,
        )
      };

    | [Secondary(s) as p, ...rest] when Secondary.is_space(s) && !past_indent =>
      go(
        parts,
        rest,
        [p, ...acc],
        incomplete_acc,
        incomplete_before,
        line_indent + 1,
        false,
        incomplete_indent,
      )

    | [Grout({ shape: Concave, _ }) as p, ...rest] when !past_indent =>
      go(
        parts,
        rest,
        [p, ...acc],
        incomplete_acc,
        incomplete_before,
        line_indent,
        false,
        incomplete_indent,
      )

    | [Secondary(_) as p, ...rest] =>
      go(
        parts,
        rest,
        [p, ...acc],
        incomplete_acc,
        incomplete_before,
        line_indent,
        past_indent,
        incomplete_indent,
      )

    | [Piece.Tile(t) as p, ...rest] when !Tile.is_complete(t) =>
      let new_incomplete_indent =
        switch (incomplete_indent) {
        | None => Some(line_indent)
        | some => some
        };
      go(
        parts,
        rest,
        [p, ...acc],
        [t, ...incomplete_acc],
        true,
        line_indent,
        true,
        new_incomplete_indent,
      );

    | [p, ...rest] =>
      go(
        parts,
        rest,
        [p, ...acc],
        incomplete_acc,
        incomplete_before,
        line_indent,
        true,
        incomplete_indent,
      )
    };
  };
  switch (line) {
  | Some(l) => go([], seg, [], [], false, l, true, None)
  | None => go([], seg, [], [], false, 0, false, None)
  };
};

/* what follows a part of a level: its first content, and the
   indentation of that content's line */
type follows = {
  indent: int,
  head: Piece.t,
};

/* two that completion reads alike. The editor makes the tile that holds the
   caret anew on every key */
let same_follows = (a: option(follows), b: option(follows)): bool => {
  let same_head = (a: Piece.t, b: Piece.t) =>
    phys_equal(a, b)
    || Bool.equal(is_member_head(a), is_member_head(b))
    && Bool.equal(continues(a), continues(b))
    && Option.equal(
         ((l, _), (l', _)) => Nib.Shape.equal(l, l'),
         Piece.shapes(a),
         Piece.shapes(b),
       );
  switch (a, b) {
  | (None, None) => true
  | (Some(a), Some(b)) => a.indent == b.indent && same_head(a.head, b.head)
  | (None, Some(_))
  | (Some(_), None) => false
  };
};

/* a partition's first content after its boundary, and its line's
   indentation. Concave grout there is boundary debris (sanitation drops
   it) */
let lead = (seg: Segment.t): option(follows) => {
  let rec go = (indent, past, ps: Segment.t) =>
    switch (ps) {
    | [] => None
    | [p, ...ps] when Piece.is_linebreak(p) => go(0, false, ps)
    | [p, ...ps] when Piece.is_space(p) =>
      go(past ? indent : indent + 1, past, ps)
    | [Piece.Grout({ shape: Concave, _ }), ...ps] => go(indent, past, ps)
    | [Piece.Secondary(_), ...ps] => go(indent, true, ps)
    | [head, ..._] =>
      Some({
        indent,
        head,
      })
    };
  go(0, false, seg);
};

/* a member level's separators: a `;`, or a concave grout (a missing `;`) */
let is_member_sep = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) => Tile.is_semi(t)
  | Grout({ shape: Concave, _ }) => true
  | Grout({ shape: Convex, _ })
  | Secondary(_)
  | Projector(_) => false
  };

/* a separator that did end the member before it. A `;` that an unfinished form
   reached, as in `let a = (1;`, is read as an expression's */
let ends_member = (p: Piece.t): bool =>
  is_member_sep(p)
  && (
    switch (p) {
    | Tile(t) => at_members(Tile.mold(t).out)
    | Grout(_)
    | Secondary(_)
    | Projector(_) => true
    }
  );

/* does a member end before the line that [after] starts: at the `;` last on the
   line above, or for a missing one at its grout, which stands anywhere between
   that line's content and the next ([gap]: before [after]), across blank lines
   too. [before]: the last content above. The rule by which Format
   takes a line back to its level; completion reads the same separators
   (member_at) */
let ends_at_line =
    (~members, ~before: option(Piece.t), ~gap, after: Segment.t): bool => {
  let rec missing = (gap, ps: Segment.t) =>
    switch (ps) {
    | [Grout({ shape: Concave, _ }), ...ps] => missing(true, ps)
    | [p, ...ps] when Piece.is_space(p) || Piece.is_linebreak(p) =>
      missing(gap, ps)
    | [_, ..._] => gap
    | [] => false
    };
  Option.exists(before, ~f=ends_member) || members && missing(gap, after);
};

/* the member holding piece [i] of a member level, which starts at or
   after [floor]: its first content's index, and the level of the line
   that content is on */
let member_at =
    (~line: option(int)=None, ~floor=0, arr: array(Piece.t), i: int)
    : (int, int) => {
  let rec start = j =>
    j <= floor || is_member_sep(arr[j - 1]) ? j : start(j - 1);
  let rec content = j =>
    j < i && Piece.is_secondary(arr[j]) ? content(j + 1) : j;
  let c = content(start(i));
  (c, level_at(~line, ~from=floor, arr, c));
};

/* For each partition that ends a member, the next member's lead.
   After the last partition this can come from [follows].
   A member starts no earlier than the boundary that ended the one before
   it, so a part cut there reads it alike */
let member_ends =
    (
      ~line: option(int)=None,
      ~sort: Sort.t,
      ~follows: option(follows),
      seg: Segment.t,
      parts: list((Segment.t, list(Tile.t))),
    )
    : list(option(follows)) => {
  let arr = Array.of_list(seg);
  let rec index = (id, j, ps: Segment.t) =>
    switch (ps) {
    | [] => None
    | [p, ...ps] =>
      Id.equal(Piece.id(p), id) ? Some(j) : index(id, j + 1, ps)
    };
  let rec go = (floor, offset, parts) =>
    switch (parts) {
    | [] => []
    | [(sub, inc), ...rest] =>
      let next =
        switch (List.find_map(~f=((nxt, _)) => lead(nxt), rest)) {
        | Some(_) as f => f
        | None => follows
        };
      let ends =
        switch (at_members(sort), next, inc) {
        | (true, Some(f), [first, ..._]) =>
          let first: Tile.t = first;
          Option.bind(
            index(first.id, offset, sub),
            ~f=i => {
              let (_, indent) = member_at(~line, ~floor, arr, i);
              f.indent <= indent && !continues(f.head) ? Some(f) : None;
            },
          );
        | _ => None
        };
      let offset' = offset + List.length(sub);
      [ends, ...go(Option.is_none(ends) ? floor : offset', offset', rest)];
    };
  go(0, 0, parts);
};

/* a level's unit: an item, or a part of one cut where a member ends,
   with what follows it */
type unit_ = (Segment.t, option(follows));

/* a member-level item cut where completion ends a member: the guess at a
   member's end, from layout, so an unfinished member's unit stops at the
   next member line instead of running on through every `;` its open form
   reaches. Each part but the last carries what follows it. [line]: the level
   of [item]'s first line, when it starts mid-line */
let member_parts =
    (~line: option(int)=None, ~sort: Sort.t, item: Segment.t): list(unit_) =>
  switch (Segment.incomplete_tiles(item)) {
  | [] => [(item, None)]
  | _ =>
    let parts = partition_segment(~line, item);
    let ends = member_ends(~line, ~sort, ~follows=None, item, parts);
    let rec go = (acc, parts, ends) =>
      switch (parts, ends) {
      | ([(sub, _), ...parts], [Some(_) as next, ...ends])
          when !List.is_empty(parts) => [
          (acc @ sub, next),
          ...go([], parts, ends),
        ]
      | ([(sub, _), ...parts], [_, ...ends]) when !List.is_empty(parts) =>
        go(acc @ sub, parts, ends)
      | (parts, _) => [(acc @ List.concat_map(~f=fst, parts), None)]
      };
    go([], parts, ends);
  };

/* ---- typing at a member line ---- */

/* The member level that holds what comes after [pre]: that of a `{` in [pre]
   that is not closed, else [pre]'s own, at [sort] and starting at [line]. Its
   sort, where in [pre] it starts, and the level of the line it starts on */
let holding_level =
    (~sort: Sort.t, ~line: unit => option(int), pre: array(Piece.t))
    : option((Sort.t, int, option(int))) => {
  let rec opener = k =>
    k < 0
      ? None
      : (
        switch (pre[k]) {
        | Tile(t) when opens_members(t) => Some((k, t))
        | Tile(t) when closes_members(t) => None
        | Tile(_)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => opener(k - 1)
        }
      );
  switch (opener(Array.length(pre) - 1)) {
  | Some((k, t)) =>
    Some((
      snd(Mold.nibs(~index=Tile.r_shard(t), Tile.mold(t))).sort,
      k + 1,
      Some(member_level(level_at(~line=line(), pre, k))),
    ))
  | None => at_members(sort) ? Some((sort, 0, line())) : None
  };
};

/* The member level whose member line the caret after [pre] starts, if it
   does: [pre] is the caret's level's pieces before it, that level at
   [sort] starting at [line]. The caret has only indentation before it on
   its line, at-or-left of the first line of the member above, which a `;` or
   a let chain's `in` doesn't end (the `in` takes the line). A member above
   that wants more, as `let q = 1 +` does, ends there, as completion reads it.
   The member level is [pre]'s own, or an unclosed `{`'s members in it. A
   member head typed there starts a member, as after the member's `;`, so
   its sort is the member level's */
let member_line_sort =
    (~sort: Sort.t, ~line: unit => option(int), pre: Segment.t)
    : option(Sort.t) => {
  let arr = Array.of_list(pre);
  /* the caret's line before it: indentation, and the grout a missing `;`
     leaves */
  let rec indent_from = (j, n) =>
    j > 0 && (Piece.is_space(arr[j - 1]) || Piece.is_grout(arr[j - 1]))
      ? indent_from(j - 1, Piece.is_space(arr[j - 1]) ? n + 1 : n) : (j, n);
  let (b, indent) = indent_from(Array.length(arr), 0);
  let rec last = j =>
    j < 0
      ? None
      : Piece.is_secondary(arr[j]) || Piece.is_grout(arr[j])
          ? last(j - 1) : Some(j);
  switch (b > 0 && Piece.is_linebreak(arr[b - 1]) ? last(b - 2) : None) {
  | None => None
  | Some(j) when ends_member(arr[j]) || Segment.is_in_tile(arr[j]) => None
  | Some(j) =>
    switch (holding_level(~sort, ~line, arr)) {
    | Some((sort, from, line)) =>
      let (_, first) = member_at(~line, ~floor=from, arr, j);
      indent <= first ? Some(sort) : None;
    | None => None
    }
  };
};
