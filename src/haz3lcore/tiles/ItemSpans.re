open Util;

/* top-level item slices: each ends with an `…in` tile or top-level `;`
   (the rest is the tail). Per-item completion's unit
   (CanonicalCompletion.complete_items). See the distinction in ItemSpans.rei */
let completion_slices = (seg: Segment.t): list(Segment.t) => {
  let arr = Array.of_list(seg);
  let len = Array.length(arr);
  let slice = (a, b) => Array.to_list(Array.sub(arr, ~pos=a, ~len=b - a));
  let rec walk = (i, start, acc) =>
    if (i >= len) {
      start < len ? List.rev([slice(start, len), ...acc]) : List.rev(acc);
    } else if (Segment.is_in_tile(arr[i]) || Piece.is_semi(arr[i])) {
      walk(i + 1, i + 1, [slice(start, i + 1), ...acc]);
    } else {
      walk(i + 1, start, acc);
    };
  walk(0, 0, []);
};

type kind =
  /* let / type / module / theorem: an `…in` tile, or a member through its
     `;` */
  | Def
  /* a directive over what follows: `use M in`, or a filter `hide … in` */
  | Use
  /* `…;`, and a module body's last member without its `;` */
  | Stmt
  /* an expression level's last expression */
  | Tail;

type span = {
  /* the join key: a definition's or directive's head tile, a statement's
     `;`, else the item's first piece of content (an id derived from it for
     a last member that is a let chain, whose first item anchors there) */
  anchor: Id.t,
  kind,
  /* the slice [lo, hi). Slices partition the level; the trivia before an
     item is its slice's */
  lo: int,
  hi: int,
  /* the item without edge whitespace or its `;` */
  core: (int, int),
  /* its lines [lo, hi), None when it shares one: from its first line's
     start, with that line's indentation and the comment and blank lines above
     it, through the last linebreak after its end and what shares that line */
  lines: option((int, int)),
  /* From the first attached comment or blank line to just past the
     last inline comment, excluding the boundary space and indent. */
  attached: (int, int),
  /* the indentation of its first non-secondary piece */
  base_col: int,
  /* a module literal's brace tile, including the single token {} */
  body: option(Id.t),
  /* the index of the `;` that ends it, if one */
  sep: option(int),
};

/* where a member level's items end. Written: at its member `;`s that no
   open form before takes. Read also ends an unfinished member on its
   member line (MemberLines, where completion ends it) and recognizes
   a missing semicolon's grout when the parser reads it as a separator.
   Layout and outline use Read, parsing and completion use Written. */
[@deriving eq]
type ends =
  | Written
  | Read;

type owner =
  | Top
  /* a module literal's members: the child of this brace tile */
  | Members(Id.t)
  /* a module member that is a let chain: its core, under the member's
     anchor */
  | Chain(Id.t);

type level = {
  sort: Sort.t,
  owner,
  ends,
  /* a Read level whose unfinished member ended at its member line */
  cut: bool,
  seg: Segment.t,
  pieces: array(Piece.t),
  spans: array(span),
  /* the indentation of the line the level starts on */
  indent: int,
  /* the level of the line pieces[0] is on, when the level starts mid-line
     (MemberLines): past a module's `{`, the module's member level */
  line: option(int),
  /* the level starts / ends a line */
  bol: bool,
  eol: bool,
};

let is_ws = (p: Piece.t): bool =>
  switch (p) {
  | Secondary({ content: Whitespace(_), _ }) => true
  | Secondary({ content: Comment(_), _ })
  | Tile(_)
  | Grout(_)
  | Projector(_) => false
  };
let is_comment = (p: Piece.t): bool =>
  switch (p) {
  | Secondary(w) => Secondary.is_comment(w)
  | Tile(_)
  | Grout(_)
  | Projector(_) => false
  };

/* an `…in` item at an expression level: a definition or a directive.
   Callers pass only `…in` tiles (Segment.is_in_tile); a form not named
   here reads by its shape, so a new `… = … in` form is a definition */
let in_kind = (t: Tile.t): kind =>
  switch (t.form) {
  | Compound(Let | Theorem | TypeAlias | ModuleExp) => Def
  | Compound(Use | FilterHide | FilterEval | FilterPause | FilterDebug) => Use
  | Compound(_)
  | Tok(_)
  | TokInfix(_) => Tile.is_definition_form(t) ? Def : Use
  };

/* what heads a run that is a definition: at an expression level any
   let/type/module/theorem (a member form read there mid-edit included);
   at a Mod level a member's `let … =`, `type … =` or `module … =` (an
   `…in` there opens a statement). A form not named at an expression
   level reads by its shape, as in in_kind. ItemSpans reads only Exp and Mod
   levels (`build`'s callers); Sig bodies are not divided yet */
let def_head = (~sort: Sort.t, t: Tile.t): bool =>
  switch (sort, t.form) {
  | (Mod, Compound(ModLet | ModType | ModuleMod)) => true
  | (Mod, _) => false
  | (
      Exp,
      Compound(
        Let | Theorem | TypeAlias | ModuleExp | ModLet | ModType | ModuleMod |
        SigLet |
        SigModule,
      ),
    ) =>
    true
  | (Exp, Compound(_) | Tok(_) | TokInfix(_)) => Tile.is_definition_form(t)
  | (Drv(_) | Any | Pat | Typ | TPat | Rul | Sig | MPat | Label, _) => false
  };

/* the precedence of the operand a piece takes on its right, if any: its
   right nib's (Tile.nibs), the loosest when its last shard is missing */
let right_operand = (p: Piece.t): Precedence.t =>
  switch (p) {
  | Tile(t) =>
    let m = Tile.mold(t);
    if (Tile.r_shard(t) == List.length(m.in_)) {
      switch (snd(m.nibs).shape) {
      | Concave(prec) => prec
      | Convex => Precedence.max
      };
    } else {
      Precedence.min;
    };
  | Grout(_)
  | Secondary(_)
  | Projector(_) => Precedence.max
  };

/* A case stores the scrutinee and all arms in one segment. Keep the
   rule head with its body, like the head of a function. */
let rule_parts = (seg: Segment.t) =>
  List.group(seg, ~break=(_, p) =>
    switch (p) {
    | Piece.Tile(t) => Tile.is_case_rule(t)
    | Grout(_)
    | Secondary(_)
    | Projector(_) => false
    }
  );

let is_body_head = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) =>
    Tile.is_case_rule(t)
    || (
      switch (Tile.label(t)) {
      | ["fun", "->"]
      | ["typfun", "->"] => true
      | _ => false
      }
    )
  | Grout(_)
  | Secondary(_)
  | Projector(_) => false
  };

/* a brace whose child is a module's member list */
let module_body = (p: Piece.t): option(Tile.t) =>
  switch (p) {
  | Tile({ children: [_], _ } as t)
      when
        Tile.is_complete(t)
        && List.mem(Tile.mold(t).in_, Sort.Mod, ~equal=Sort.equal) =>
    Some(t)
  | Tile(_)
  | Grout(_)
  | Secondary(_)
  | Projector(_) => None
  };

/* ---- line indentation, for the layout: a line's leading spaces, also where a
   linebreak inside a tile starts it, which is the tile's own for completion
   (MemberLines.level_at). Projectors are opaque ---- */

/* the indentation after [seg]'s last linebreak, at any depth, if it has
   one: found from the end, so a multi-line tile costs its last line */
let rec last_line = (seg: Segment.t): option(int) => {
  let arr = Array.of_list(seg);
  let rec back = j =>
    j < 0
      ? None
      : (
        switch (arr[j]) {
        | Secondary(w) when Secondary.is_linebreak(w) =>
          Some(MemberLines.spaces_from(arr, j + 1))
        | Tile(t) =>
          switch (last_line_tile(t)) {
          | Some(_) as r => r
          | None => back(j - 1)
          }
        | Secondary(_)
        | Grout(_)
        | Projector(_) => back(j - 1)
        }
      );
  back(Array.length(arr) - 1);
}
and last_line_tile = (t: Tile.t): option(int) =>
  List.fold_right(
    ~f=
      (kid, found) =>
        switch (found) {
        | Some(_) => found
        | None => last_line(kid)
        },
    t.children,
    ~init=None,
  );

/* the indentation of the line holding [arr]'s piece [i]. [outer]: where
   [arr] starts (None: a program's start, whose leading spaces count);
   [known]: an earlier piece and its line's indentation, where the search
   may stop */
let indent_at =
    (
      ~outer: option(int),
      ~known: option((int, int))=?,
      arr: array(Piece.t),
      i: int,
    )
    : int => {
  let rec back = j =>
    if (j < 0) {
      switch (outer) {
      | Some(n) => n
      | None => MemberLines.spaces_from(arr, 0)
      };
    } else {
      switch (arr[j], known) {
      | (Secondary(w), _) when Secondary.is_linebreak(w) =>
        MemberLines.spaces_from(arr, j + 1)
      | (Tile(t), _) =>
        switch (last_line_tile(t), known) {
        | (Some(n), _) => n
        | (None, Some((k, n))) when j <= k => n
        | (None, _) => back(j - 1)
        }
      | (Secondary(_) | Grout(_) | Projector(_), Some((k, n))) when j <= k => n
      | (Secondary(_) | Grout(_) | Projector(_), Some(_) | None) =>
        back(j - 1)
      };
    };
  back(i - 1);
};

/* the indentation where child [c] of tile [t] (piece [h] of [arr])
   starts */
let kid_indent =
    (~outer: option(int), arr: array(Piece.t), h: int, t: Tile.t, c: int)
    : int => {
  let rec earlier = (k, kids) =>
    switch (kids) {
    | [] => indent_at(~outer, arr, h)
    | [kid, ...kids] =>
      switch (k < c ? last_line(kid) : None) {
      | Some(n) => n
      | None => earlier(k - 1, kids)
      }
    };
  earlier(List.length(t.children) - 1, List.rev(t.children));
};

/* ---- the cut rule ---- */

/* an item before trimming: its run [r_start, r_stop), with its trailing
   whitespace, and where its slice ends (after its `in` or separator) */
type raw = {
  r_start: int,
  r_stop: int,
  r_cut: int,
  r_kind: kind,
  r_head: option(int),
  /* the `;` (or a missing `;`'s grout) it ends with */
  r_semi: option(int),
};

/* An `…in` tile not in an operand's place ends a definition or directive
   (with its `in`: an unfinished `let x =` runs on); a `;` ends a
   statement unless a form before it in the item takes it into its right
   operand. At a Mod level an item ends only at a member `;` (or, with
   [grout], a concave grout: a missing `;`) or the range's end, never
   after an `in`. Total: any segment divides. Over [arr]'s pieces
   [from, until) */
let raw_spans =
    (~sort: Sort.t, ~grout=false, ~from=0, ~until=?, arr: array(Piece.t))
    : list(raw) => {
  let len = Option.value(until, ~default=Array.length(arr));
  let at_mod = Sort.equal(sort, Sort.Mod);
  let rec ws_end = i => i < len && is_ws(arr[i]) ? ws_end(i + 1) : i;
  let rec run_head = (i, stop) =>
    i >= stop
      ? None
      : (
        switch (arr[i]) {
        | Tile(t) => def_head(~sort, t) ? Some(i) : None
        | Grout(_)
        | Secondary(_)
        | Projector(_) => run_head(i + 1, stop)
        }
      );
  /* the loosest right operand among the run's pieces before [i], which a
     `;` at [i] falls into; read only at `;`s */
  let reach = ref(Precedence.max);
  let upto = ref(0);
  let reach_before = i => {
    while (upto^ < i) {
      reach := max(reach^, right_operand(arr[upto^]));
      incr(upto);
    };
    reach^;
  };
  let rec walk = (i, start, ~operand, acc) =>
    if (i >= len) {
      /* A part can end between a comment and the next member line.
         Without an operand since the separator the comment is trivia,
         even when another part follows in the same level. */
      let head = run_head(start, len);
      List.rev(
        operand
          ? [
            {
              r_start: start,
              r_stop: len,
              r_cut: len,
              r_kind: Option.is_some(head) ? Def : at_mod ? Stmt : Tail,
              r_head: head,
              r_semi: None,
            },
            ...acc,
          ]
          : acc,
      );
    } else {
      /* a statement or member ending with the separator at [i] */
      let ends_at = i => {
        let head = run_head(start, i);
        Some({
          r_start: start,
          r_stop: ws_end(i + 1),
          r_cut: i + 1,
          r_kind: Option.is_some(head) ? Def : Stmt,
          r_head: head,
          r_semi: Some(i),
        });
      };
      let ended =
        switch (arr[i]) {
        | Tile(t) as p when !at_mod && !operand && Segment.is_in_tile(p) =>
          let stop = ws_end(i + 1);
          Some({
            r_start: i,
            r_stop: stop,
            r_cut: i + 1,
            r_kind: in_kind(t),
            r_head: Some(i),
            r_semi: None,
          });
        | Tile(t) as p
            when
              Tile.is_semi(t)
              && (!at_mod || Sort.equal(t.sort, Sort.Mod))
              && reach_before(i) <= right_operand(p) =>
          ends_at(i)
        /* A Mod skel reads a concave grout as a member `;`. At a cut
           made by read_raws the unfinished form has already ended, so
           its right operand cannot take the separator into the core. */
        | Grout({ shape: Concave, _ })
            when
              at_mod
              && grout
              && (
                i
                + 1 == len
                && len < Array.length(arr)
                || reach_before(i) <= Precedence.mod_seq
              ) =>
          ends_at(i)
        | Tile(_)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => None
        };
      switch (ended) {
      | None =>
        walk(
          i + 1,
          start,
          ~operand=operand || !Piece.is_secondary(arr[i]),
          acc,
        )
      | Some(r) =>
        reach := Precedence.max;
        upto := r.r_stop;
        walk(r.r_stop, r.r_stop, ~operand=false, [r, ...acc]);
      };
    };
  /* An arm or a function body starts after its heads. */
  let rec after_heads = i => {
    let j = ws_end(i);
    j < len && is_body_head(arr[j]) ? after_heads(j + 1) : i;
  };
  let first =
    switch (at_mod ? from : after_heads(from)) {
    | i when i == from => from
    | i => ws_end(i)
    };
  upto := first;
  walk(first, first, ~operand=false, []);
};

/* ---- definitions ---- */

/* where a definition's body is: the last child of its `…in` head at [h],
   or the run [from, until) after its member head at [h] */
type site =
  | Kid(int, Tile.t)
  | Run(int, int, int);

/* the body of the definition headed at [h] whose core ends at [until] */
let site_at = (arr: array(Piece.t), h: int, until: int): option(site) =>
  switch (arr[h]) {
  | Tile(t) when Tile.is_complete(t) =>
    Some(Tile.ends_with_in(t) ? Kid(h, t) : Run(h, h + 1, until))
  | Tile(_)
  | Grout(_)
  | Secondary(_)
  | Projector(_) => None
  };

/* the only content piece among [arr]'s pieces [a, b), if one */
let only_content = (arr: array(Piece.t), a: int, b: int): option(int) => {
  let rec go = (i, found) =>
    i >= b
      ? found
      : Piece.is_secondary(arr[i])
          ? go(i + 1, found)
          : Option.is_none(found) ? go(i + 1, Some(i)) : None;
  go(a, None);
};
let only_content_seg = (seg: Segment.t): option((int, Piece.t)) => {
  let rec go = (i, ps: Segment.t, found) =>
    switch (ps) {
    | [] => found
    | [p, ...ps] when Piece.is_secondary(p) => go(i + 1, ps, found)
    | [p, ...ps] =>
      Option.is_none(found) ? go(i + 1, ps, Some((i, p))) : None
    };
  go(0, seg, None);
};

/* the piece of the segment holding site [s], and its index there, with
   [members] in its module literal's brace (at [m]) */
let brace = (t: Tile.t, members): Piece.t =>
  if (List.is_empty(members)) {
    let (form, sort) = Form.classify_label(Exp, [Token.empty_module]);
    Tile({
      ...t,
      form,
      sort,
      shards: [0],
      children: [],
    });
  } else {
    Tile({
      ...t,
      form: Compound(ModBody),
      sort: Exp,
      shards: [0, 1],
      children: [members],
    });
  };

let with_members = (s: site, (m, t), members) => {
  let brace' = brace(t, members);
  switch (s) {
  | Kid(h, t) =>
    let (init, kid) = ListUtil.split_last(t.children);
    (
      h,
      Piece.Tile({
        ...t,
        children: init @ [ListUtil.put_nth(m, brace', kid)],
      }),
    );
  | Run(_) => (m, brace')
  };
};

/* An empty literal has no level to visit, but can take new members. */
let literal = (~empty, p) =>
  switch (p) {
  | Piece.Tile(t)
      when
        empty
        && Tile.has_label(t, [Token.empty_module])
        && Sort.equal(Tile.mold(t).out, Exp) =>
    Some(t)
  | Tile(_)
  | Secondary(_)
  | Projector(_)
  | Grout(_) => module_body(p)
  };
let child_brace = (~empty, t: Tile.t) =>
  Option.bind(List.last(t.children), ~f=kid =>
    Option.bind(only_content_seg(kid), ~f=((m, p)) =>
      Option.map(~f=b => (m, b), literal(~empty, p))
    )
  );

/* a module literal's brace, and its index in the segment holding it: the
   head's last child, or the member level */
let brace_of =
    (~empty=false, arr: array(Piece.t), s: site): option((int, Tile.t)) =>
  switch (s) {
  | Kid(_, t) => child_brace(~empty, t)
  | Run(_, a, b) =>
    Option.bind(only_content(arr, a, b), ~f=m =>
      Option.map(~f=br => (m, br), literal(~empty, arr[m]))
    )
  };

/* a module member that is a let chain: its core [c0, c1) opens with an
   `…in` item, which the expression rule cuts */
let opens_chain = (arr: array(Piece.t), c0: int, c1: int): bool => {
  let rec content = i =>
    i < c1 && Piece.is_secondary(arr[i]) ? content(i + 1) : i;
  let i = content(c0);
  i < c1 && Segment.is_in_tile(arr[i]);
};

/* ---- levels ---- */

/* A gap between lines can start another member, even an expression
   like a test. The grout can be on either side of the line break. */
let inline_gap = (pieces, i) => {
  let rec line = (j, d) =>
    j < 0
    || j >= Array.length(pieces)
    || !Piece.is_secondary(pieces[j])
    || !Piece.is_linebreak(pieces[j])
    && line(j + d, d);
  Piece.is_grout(pieces[i]) && line(i - 1, -1) && line(i + 1, 1);
};

/* Skel gives grout in a module the precedence of a missing semicolon.
   When the pieces after a definition still have the sort of its body,
   the missing operator belongs inside the body instead. Group it there
   before recording term ranges. A stray hole or invalid token, and a
   following declaration, still start separate items. */
let group_gaps = (~absorb, pieces: array(Piece.t), skel: Skel.t): Skel.t =>
  switch (skel) {
  | Bin(first, (ops, middle), last)
      when List.for_all(ops, ~f=i => Piece.is_grout(pieces[i])) =>
    /* Keep each gap paired with its right operand. Split at every
       declaration, including one whose own body has a missing operator. */
    let join = (left, rest) =>
      switch (rest) {
      | [] => left
      | _ =>
        let (gaps, parts) = List.unzip(rest);
        let (inner, right) = ListUtil.split_last(parts);
        Skel.Bin(left, Aba.mk(gaps, inner), right);
      };
    let group = (part: Skel.t, rest) =>
      switch (part) {
      | Pre(header, body)
          when
            Sort.equal(fst(Piece.sort(pieces[Aba.first_a(header)])), Mod) =>
        let (_, sort) = Piece.nib_sorts(pieces[Aba.first_a(header)]);
        let (inside, rest) =
          List.split_while(rest, ~f=((gap, next)) =>
            inline_gap(pieces, gap)
            && (
              switch (pieces[Aba.first_a(Skel.root(next))]) {
              | Tile({ form: Tok(t), _ }) when Form.is_hole_label(t) => false
              | piece => Sort.equal(fst(Piece.sort(piece)), sort)
              }
            )
          );
        List.iter(inside, ~f=((gap, _)) => absorb(gap));
        (Skel.Pre(header, join(body, inside)), rest);
      | Op(_)
      | Pre(_)
      | Post(_)
      | Bin(_) => (part, rest)
      };
    let rec items = (acc, rest) =>
      switch (rest) {
      | [] => List.rev(acc)
      | [(gap, part), ...tail] =>
        let (item, rest) = group(part, tail);
        items([(gap, item), ...acc], rest);
      };
    let (head, rest) = group(first, List.zip_exn(ops, middle @ [last]));
    join(head, items([], rest));
  /* Only a definition followed by grout can lose part of its body. */
  | _ => skel
  };

let grouped_body = (pieces, skel) =>
  group_gaps(~absorb=ignore, pieces, skel);

/* A missing operator can occur in any of the definitions between two
   written semicolons. Join precisely the rows whose gap the parser
   absorbed, preserving all other boundaries and the last row's cut. */
let read_part = (arr, (from, until)) => {
  let rows = raw_spans(~sort=Mod, ~grout=true, ~from, ~until, arr);
  let may_join = (row: raw) =>
    Poly.equal(row.r_kind, Def)
    && Option.exists(row.r_semi, ~f=inline_gap(arr));
  if (!List.exists(rows, ~f=may_join)) {
    rows;
  } else {
    let last = List.last_exn(rows);
    let stop = Option.value(last.r_semi, ~default=until);
    let ps = Array.sub(arr, ~pos=from, ~len=stop - from);
    switch (Segment.skel(~sort=Mod, Array.to_list(ps))) {
    | exception Skel.Nonconvex_segment => rows
    | sk =>
      let inside = Array.create(~len=stop - from, false);
      ignore(group_gaps(~absorb=i => inside[i] = true, ps, sk));
      List.fold_right(rows, ~init=[], ~f=(r, acc) =>
        switch (r.r_semi, acc) {
        | (Some(i), [next, ...rest]) when i < stop && inside[i - from] => [
            {
              ...next,
              r_start: r.r_start,
              r_head: r.r_head,
              r_kind: r.r_kind,
            },
            ...rest,
          ]
        | _ => [r, ...acc]
        }
      );
    };
  };
};

/* a Read member level's raws: each Written item cut where completion
   ends an unfinished member (its units), then at the separators the
   parser sees, including missing semicolons. Also report whether a
   member line cut one. */
let read_raws =
    (~line: option(int), arr: array(Piece.t)): (list(raw), bool) => {
  let len = Array.length(arr);
  let written = Array.of_list(raw_spans(~sort=Mod, arr));
  let n = Array.length(written);
  let cut = ref(false);
  let parts =
    List.init(
      max(n, 1),
      ~f=k => {
        let lo = k == 0 ? 0 : written[k - 1].r_cut;
        let hi = k >= n - 1 ? len : written[k].r_cut;
        let slice = Array.to_list(Array.sub(arr, ~pos=lo, ~len=hi - lo));
        switch (
          List.is_empty(Segment.incomplete_tiles(slice))
            ? []
            : MemberLines.member_parts(
                ~line=
                  lo == 0
                    ? line : Some(MemberLines.level_at(~line, arr, lo)),
                ~sort=Mod,
                slice,
              )
        ) {
        | []
        | [_] => [(lo, hi)]
        | parts =>
          cut := true;
          /* Completion skips a missing separator at the start of a
             member line (MemberLines.lead). Here every piece must belong
             to a slice. End the preceding member at that same separator,
             or its grout would form an item all by itself. */
          let (_, _, ranges) =
            List.fold_right(
              parts,
              ~init=(hi, hi, []),
              ~f=((part, _), (at, stop, acc)) => {
                let prev = at - List.length(part);
                let start =
                  switch (
                    Segment.next_content(~skip=Piece.is_secondary, part, 0)
                  ) {
                  | Some((i, p))
                      when prev > lo && MemberLines.is_member_sep(p) =>
                    prev + i + 1
                  | _ => prev
                  };
                (prev, start, [(start, stop), ...acc]);
              },
            );
          ranges;
        };
      },
    )
    |> List.concat;
  (List.concat_map(parts, ~f=read_part(arr)), cut^);
};

/* the member separators of a member level's run: its `;`s and missing
   `;`s' grouts that no open form before them takes, as a Mod skel reads
   them */
let separators = (seg: Segment.t): list(Id.t) => {
  let arr = Array.of_list(seg);
  List.filter_map(
    ~f=(r: raw) => Option.map(~f=i => Piece.id(arr[i]), r.r_semi),
    raw_spans(~sort=Mod, ~grout=true, arr),
  );
};

/* [bol]/[eol]: the level starts/ends a line (a program does) */
let build =
    (
      ~ends=Written,
      ~line=None,
      ~sort: Sort.t,
      ~owner: owner,
      ~bol: bool,
      ~eol: bool,
      ~indent: option(int),
      seg: Segment.t,
    )
    : level => {
  let arr = Array.of_list(seg);
  let len = Array.length(arr);
  let (raws, cut) =
    !equal_ends(ends, Written) && Sort.equal(sort, Sort.Mod)
      /* Make the cuts on the same heads completion reads. The spans
         still index the original pieces for layout and the outline. */
      ? {
        let read = MemberLines.recover_heads(~sort, seg);
        read_raws(~line, phys_equal(read, seg) ? arr : Array.of_list(read));
      }
      : (raw_spans(~sort, arr), false);
  let raws = Array.of_list(raws);
  let first_content = (r: raw) => {
    let rec go = i =>
      i < r.r_stop && Piece.is_secondary(arr[i]) ? go(i + 1) : i;
    go(r.r_start);
  };
  /* At a Mod level the hole the parser leaves after a last `;`
     belongs to that member. */
  let hole_only = (r: raw) => {
    let rec go = (i, found) =>
      i >= r.r_stop
        ? found
        : (
          switch (arr[i]) {
          | Grout({ shape: Convex, _ }) when Option.is_none(found) =>
            go(i + 1, Some(i))
          | Secondary(_) => go(i + 1, found)
          | Grout(_)
          | Tile(_)
          | Projector(_) => None
          }
        );
    go(r.r_start, None);
  };
  let n = Array.length(raws);
  let (count, hole) =
    if (n > 0 && Sort.equal(sort, Sort.Mod)) {
      switch (hole_only(raws[n - 1])) {
      | Some(g) => (n - 1, Some(g))
      | None => (n, None)
      };
    } else {
      (n, None);
    };
  let line_start = i => i == 0 ? bol : Piece.is_linebreak(arr[i - 1]);
  let floor = ref(0);
  /* the last item head and its line's indentation */
  let known = ref(None);
  let spans =
    Array.init(
      count,
      ~f=k => {
        let r = raws[k];
        let last = k == count - 1;
        /* the core: the run without edge whitespace or `;` */
        let rec skip_ws = i =>
          i < r.r_stop && is_ws(arr[i]) ? skip_ws(i + 1) : i;
        let c0 = skip_ws(r.r_start);
        let rec back_ws = i =>
          i > c0 && is_ws(arr[i - 1]) ? back_ws(i - 1) : i;
        let c1 = {
          let e = back_ws(r.r_stop);
          /* its separator: a `;`, or a missing one's grout */
          back_ws(
            e > c0
            && (
              Piece.is_semi(arr[e - 1])
              || Option.equal(Int.equal, r.r_semi, Some(e - 1))
            )
              ? e - 1 : e,
          );
        };
        let f = first_content(r);
        let anchor =
          switch (r.r_kind, r.r_head, r.r_semi) {
          | (Def | Use, Some(h), _) => Piece.id(arr[h])
          | (_, _, Some(s)) => Piece.id(arr[s])
          /* a last member that is a let chain: its first piece anchors the
             chain's first item */
          | (Stmt, _, None)
              when Sort.equal(sort, Sort.Mod) && opens_chain(arr, c0, c1) =>
            Id.derive(~salt="chain", Piece.id(arr[f]))
          | (Def | Use, None, None)
          | (Stmt | Tail, _, None) => Piece.id(arr[f])
          };
        /* All comment lines and blank lines above, even when a blank
           separates a heading from the definition. Inline comments go
           with the preceding item. A function/rule head stays outside. */
        let rec above = i =>
          i > floor^ && Piece.is_secondary(arr[i - 1]) ? above(i - 1) : i;
        let start = above(f);
        let rec spaces = i =>
          i < f && Piece.is_space(arr[i]) ? spaces(i + 1) : i;
        let i = spaces(start);
        let lo =
          (!line_start(start) || k == 0 && Sort.equal(sort, Mod))
          && i < f
          && Piece.is_linebreak(arr[i])
            ? i + 1 : start;
        let leading = spaces(lo);
        let end_ =
          switch (hole) {
          | Some(g) when last => g + 1
          | Some(_)
          | None =>
            let rec back = i =>
              i > f && Piece.is_secondary(arr[i - 1]) ? back(i - 1) : i;
            back(r.r_stop);
          };
        let rec same_line = i =>
          i < len && (Piece.is_space(arr[i]) || is_comment(arr[i]))
            ? same_line(i + 1) : i;
        let s = same_line(end_);
        let edge = Option.value_map(r.r_semi, ~default=end_, ~f=k => k + 1);
        let rec trim = i =>
          i > edge && Piece.is_space(arr[i - 1]) ? trim(i - 1) : i;
        /* A trailing hole after a member separator belongs to layout,
           never to the member that happens to precede it. */
        let attached = (leading, trim(same_line(edge)));
        let hi = s < len && Piece.is_linebreak(arr[s]) ? s + 1 : s;
        floor := hi;
        let lines =
          line_start(lo)
          && (Piece.is_linebreak(arr[hi - 1]) || hi == len && eol)
            ? Some((lo, hi)) : None;
        /* The core can start with the preceding line's comment. */
        let base_col = indent_at(~outer=indent, ~known=?known^, arr, f);
        known := Some((f, base_col));
        let body =
          switch (r.r_kind, r.r_head) {
          | (Def, Some(h)) =>
            Option.bind(site_at(arr, h, c1), ~f=s =>
              Option.map(brace_of(~empty=true, arr, s), ~f=((_, b)) => b.id)
            )
          | (Def, None)
          | (Use | Stmt | Tail, _) => None
          };
        {
          anchor,
          kind: r.r_kind,
          lo: k == 0 ? 0 : raws[k - 1].r_cut,
          hi: last ? len : r.r_cut,
          core: (c0, c1),
          lines,
          attached,
          base_col,
          body,
          sep: r.r_semi,
        };
      },
    );
  {
    sort,
    owner,
    ends,
    cut,
    seg,
    pieces: arr,
    spans,
    indent:
      switch (indent) {
      | Some(n) => n
      | None => MemberLines.spaces_from(arr, 0)
      },
    line,
    bol,
    eol,
  };
};

/* Start from the parser's test for keeping the skeleton. A cut also
   depends on ids, sort, an "in", the indentation of the last line and
   the brace id of a module literal. MemberLines can
   also read token prefixes where a member is unfinished, so in that
   case always go back through [build]. Test_OutlinePaths compares
   against [rebuild] at every level after each generated edit. */
let same_for_spans = (p: Piece.t, q: Piece.t) => {
  let brace = t =>
    Option.map(child_brace(~empty=true, t), ~f=((_, b: Tile.t)) => b.id);
  phys_equal(p, q)
  || (
    switch (p, q) {
    | (Tile(a), Tile(b)) =>
      Id.equal(a.id, b.id)
      && Sort.equal(a.sort, b.sort)
      && Skel.alike(p, q)
      && Bool.equal(Tile.ends_with_in(a), Tile.ends_with_in(b))
      && Option.equal(Int.equal, last_line_tile(a), last_line_tile(b))
      && Option.equal(Id.equal, brace(a), brace(b))
    | (Tile(_) | Grout(_) | Secondary(_) | Projector(_), _) =>
      Piece.identical(p, q)
    }
  );
};

/* Levels by owner and indentation. The top level is keyed by its
   first piece too, so editors don't evict each other. */
type key =
  | KTop(ends, Sort.t, Id.t)
  | KMembers(ends, Id.t)
  | KChain(ends, Id.t);

let cache: Swept.t(key, level) = Swept.mk();
/* levels built, cumulative: observability for tests */
let built = ref(0);

let memo =
    (
      key: key,
      ~indent: option(int),
      ~line: option(int),
      ~bol: bool,
      ~eol: bool,
      seg: Segment.t,
      mk: unit => level,
    )
    : level => {
  let same_context = lv =>
    Option.for_all(indent, ~f=n => lv.indent == n)
    && Option.equal(Int.equal, lv.line, line)
    && Bool.equal(lv.bol, bol)
    && Bool.equal(lv.eol, eol);
  let can_reuse = lv =>
    switch (lv.sort, lv.ends) {
    | (Exp, _) => true
    | (Mod, Read) => List.for_all(seg, ~f=Piece.is_complete)
    | (Mod, Written)
    | (Drv(_) | Any | Pat | Typ | TPat | Rul | Sig | MPat | Label, _) => false
    };
  switch (Option.filter(Swept.find_opt(cache, key), ~f=same_context)) {
  | Some(lv) when Segment.ptr_eq(lv.seg, seg) => lv
  | Some(lv) when can_reuse(lv) && List.equal(same_for_spans, lv.seg, seg) =>
    let current = {
      ...lv,
      seg,
      pieces: Array.of_list(seg),
    };
    Swept.replace(cache, key, current);
    current;
  | _ =>
    incr(built);
    let lv = mk();
    Swept.replace(cache, key, lv);
    lv;
  };
};

/* the top level of a program rooted at [root] (Mod, else Exp); its
   member levels end their items as it does */
let top = (~ends=Written, ~root: Sort.t, seg: Segment.t): level => {
  Swept.next_pass(cache);
  let sort = Segment.root_sort(root);
  let first =
    switch (seg) {
    | [p, ..._] => Piece.id(p)
    | [] => Id.invalid
    };
  memo(
    KTop(ends, sort, first),
    ~indent=None,
    ~line=None,
    ~bol=true,
    ~eol=true,
    seg,
    () =>
    build(~ends, ~sort, ~owner=Top, ~bol=true, ~eol=true, ~indent=None, seg)
  );
};

/* the indentation [build] takes for a level inside [lv] */
let outer = (lv: level): option(int) =>
  switch (lv.owner) {
  | Top => None
  | Members(_)
  | Chain(_) => Some(lv.indent)
  };

let rebuild = (lv: level) =>
  build(
    ~ends=lv.ends,
    ~sort=lv.sort,
    ~owner=lv.owner,
    ~bol=lv.bol,
    ~eol=lv.eol,
    ~line=lv.line,
    ~indent=outer(lv),
    lv.seg,
  );

/* span [k]'s head tile and its index, when it is a definition or a
   directive */
let head = (lv: level, k: int): option((int, Tile.t)) => {
  let sp = lv.spans[k];
  let (c0, c1) = sp.core;
  let rec go = i =>
    i >= c1
      ? None
      : (
        switch (lv.pieces[i]) {
        | Tile(t) when Id.equal(t.id, sp.anchor) => Some((i, t))
        | Tile(_)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => go(i + 1)
        }
      );
  switch (sp.kind) {
  | Def
  | Use => go(c0)
  | Stmt
  | Tail => None
  };
};

/* span [k]'s definition body, if it is a definition */
let site_of = (lv: level, k: int): option(site) =>
  switch (lv.spans[k].kind, head(lv, k)) {
  | (Def, Some((h, _))) => site_at(lv.pieces, h, snd(lv.spans[k].core))
  | (Def, None)
  | (Use | Stmt | Tail, _) => None
  };

/* As for [brace_of], keep the path to the interior. A list or a
   case may follow a function head, so it need not be the only piece.
   Only split a complete pair of delimiters. */
type interior = {
  path: list((int, Tile.t)),
  content: Segment.t,
};
let collection_child = (p: Piece.t) =>
  switch (p) {
  | Tile({ form: Compound(ListLit | Case), children: [content], _ } as t)
      when Tile.is_complete(t) =>
    Some((t, content))
  /* Forms are open data. Only these two have elements or rules. */
  | Tile(_)
  | Secondary(_)
  | Grout(_)
  | Projector(_) => None
  };
let element = (p: Piece.t) =>
  switch (p) {
  | Tile({ form: Compound(Parens | Rule), children: [kid], _ } as t)
      when Tile.is_complete(t) =>
    Some((t, kid))
  | Tile(_)
  | Secondary(_)
  | Grout(_)
  | Projector(_) => None
  };
let collection = (lv: level, k: int): option(interior) => {
  let accept = (path, i, p) =>
    Option.map(collection_child(p), ~f=((t, content)) =>
      {
        path: path @ [(i, t)],
        content,
      }
    );
  if (k >= Array.length(lv.spans)) {
    None;
  } else {
    switch (site_of(lv, k)) {
    | Some(Kid(h, t)) =>
      List.find_mapi(List.last_exn(t.children), ~f=accept([(h, t)]))
    | Some(Run(_))
    | None =>
      let (lo, hi) = lv.spans[k].core;
      let rec seek = i =>
        if (i >= hi) {
          None;
        } else {
          switch (accept([], i, lv.pieces[i])) {
          | None => seek(i + 1)
          | Some(_) as found => found
          };
        };
      seek(lo);
    };
  };
};

/* the member level of a module literal's members, in a level starting at
   [line] whose site [s] holds the brace at [m]: its `{`'s line's level, a
   step in */
let members_line =
    (~line: option(int), arr: array(Piece.t), s: site, m: int): int =>
  MemberLines.member_level(
    switch (s) {
    | Kid(h, t) =>
      MemberLines.level_at(
        ~line=Some(MemberLines.level_at(~line, arr, h)),
        Array.of_list(List.last_exn(t.children)),
        m,
      )
    | Run(_) => MemberLines.level_at(~line, arr, m)
    },
  );

/* span [k]'s member level, if it is a module literal */
let members = (lv: level, k: int): option(level) =>
  switch (lv.spans[k].body) {
  | None => None
  | Some(_) =>
    let s = site_of(lv, k);
    switch (Option.bind(s, ~f=brace_of(lv.pieces)), s) {
    | (Some((m, brace)), Some(s)) =>
      let indent =
        switch (s) {
        | Kid(h, t) =>
          let c = List.length(t.children) - 1;
          indent_at(
            ~outer=Some(kid_indent(~outer=outer(lv), lv.pieces, h, t, c)),
            Array.of_list(List.last_exn(t.children)),
            m,
          );
        | Run(_) => indent_at(~outer=outer(lv), lv.pieces, m)
        };
      let seg = List.hd_exn(brace.children);
      let line = Some(members_line(~line=lv.line, lv.pieces, s, m));
      Some(
        memo(
          KMembers(lv.ends, brace.id),
          ~indent=Some(indent),
          ~line,
          ~bol=false,
          ~eol=false,
          seg,
          () =>
          build(
            ~ends=lv.ends,
            ~line,
            ~sort=Sort.Mod,
            ~owner=Members(brace.id),
            ~bol=false,
            ~eol=false,
            ~indent=Some(indent),
            seg,
          )
        ),
      );
    | _ => None
    };
  };

let sub = (lv: level, (lo, hi)): Segment.t =>
  hi == lo + 1
    ? [lv.pieces[lo]]
    : Array.to_list(Array.sub(lv.pieces, ~pos=lo, ~len=hi - lo));

let core = (lv: level, k) => sub(lv, lv.spans[k].core);

/* span [k]'s let chain, if it is a module member that is one (its core
   opens with an `…in` item): an expression level over its core, cut by the
   expression rule, its items in place of the one member */
let chain = (lv: level, k: int): option(level) => {
  let sp = lv.spans[k];
  let (c0, c1) = sp.core;
  let arr = lv.pieces;
  switch (lv.sort, sp.kind) {
  | (Mod, Stmt) when opens_chain(arr, c0, c1) =>
    let bol = c0 == 0 ? lv.bol : Piece.is_linebreak(arr[c0 - 1]);
    let eol = c1 == Array.length(arr) ? lv.eol : Piece.is_linebreak(arr[c1]);
    let indent = Some(sp.base_col);
    let seg = core(lv, k);
    let line = Some(MemberLines.level_at(~line=lv.line, arr, c0));
    Some(
      memo(KChain(lv.ends, sp.anchor), ~indent, ~line, ~bol, ~eol, seg, () =>
        build(
          ~ends=lv.ends,
          ~line,
          ~sort=Sort.Exp,
          ~owner=Chain(sp.anchor),
          ~bol,
          ~eol,
          ~indent,
          seg,
        )
      ),
    );
  | (_, Stmt | Def | Use | Tail) => None
  };
};

/* the level under span [k]: a module literal's members, or the items of a
   member that is a let chain */
let children = (lv: level, k: int): option(level) =>
  switch (members(lv, k)) {
  | Some(_) as members => members
  | None => chain(lv, k)
  };

/* span [k]'s pieces [lo, hi) */
let slice = (lv: level, k: int): Segment.t => {
  let sp = lv.spans[k];
  sub(lv, (sp.lo, sp.hi));
};

/* Keep a module definition's header, signature and brace, leaving its
   members to their own level. */
let without_members = (lv: level, k) => {
  let seg = slice(lv, k);
  switch (site_of(lv, k)) {
  | None => seg
  | Some(site) =>
    switch (brace_of(lv.pieces, site)) {
    | None => seg
    | Some(brace) =>
      let (i, p) = with_members(site, brace, []);
      ListUtil.put_nth(i - lv.spans[k].lo, p, seg);
    }
  };
};

/* A separator is a good join key for the parser, but the separator
   stays at the slot when a statement moves. Key editors and outline
   edits by a piece of the item itself. A test operand has its own
   outline row, so prefer another piece of the statement and fall back
   to a lone test. */
let item_id = (lv: level, sp: span) =>
  switch (sp.kind) {
  | Def
  | Use => sp.anchor
  | Stmt
  | Tail =>
    let (a, b) = sp.core;
    let is_test = (p: Piece.t) =>
      switch (p) {
      | Tile({ form: Compound(Test | HintedTest), _ }) => true
      | Tile(_)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false
      };
    let rec scan = (tests, i) =>
      if (i >= b) {
        switch (tests) {
        | [only] => only
        | []
        | [_, _, ..._] => sp.anchor
        };
      } else {
        let p = lv.pieces[i];
        if (Segment.skip_secondary_and_grout(p)) {
          scan(tests, i + 1);
        } else if (is_test(p)) {
          scan([Piece.id(p), ...tests], i + 1);
        } else {
          Piece.id(p);
        };
      };
    scan([], a);
  };

/* the level's partition, each slice keyed by default by its span's anchor; a level
   with no item (only trivia) is one slice, keyed by its first piece */
let keyed = (~key=(_, sp) => sp.anchor, lv: level): list((Id.t, Segment.t)) =>
  switch (lv.spans, lv.seg) {
  | ([||], []) => []
  | ([||], [p, ..._] as seg) => [(Piece.id(p), seg)]
  | (spans, _) =>
    List.init(Array.length(spans), ~f=k =>
      (key(lv, spans[k]), slice(lv, k))
    )
  };

let slices = (lv: level): list(Segment.t) => List.map(~f=snd, keyed(lv));

/* a lone module literal item, for a layer that redoes its members: its
   member slices, the item with a new member list in their place (the
   brace and the spine above it rebuilt, its other pieces its own), and the
   level of the members' first line, the item starting at [line] (see
   [level.line]). Unmemoized: the item is a slice, not a program */
let module_item =
    (~root: Sort.t, ~line=None, item: Segment.t)
    : option((list(Segment.t), Segment.t => Segment.t, option(int))) => {
  let lv =
    build(
      ~line,
      ~sort=Segment.root_sort(root),
      ~owner=Top,
      ~bol=true,
      ~eol=true,
      ~indent=None,
      item,
    );
  switch (lv.spans) {
  | [|{ body: Some(_), _ }|] =>
    Option.bind(site_of(lv, 0), ~f=s =>
      Option.map(
        ~f=
          ((m, brace: Tile.t)) => {
            let members =
              build(
                ~sort=Sort.Mod,
                ~owner=Members(brace.id),
                ~bol=false,
                ~eol=false,
                ~indent=Some(0),
                List.hd_exn(brace.children),
              );
            let put = (seg: Segment.t): Segment.t => {
              let (i, p) = with_members(s, (m, brace), seg);
              ListUtil.put_nth(i, p, item);
            };
            (
              slices(members),
              put,
              Some(members_line(~line, lv.pieces, s, m)),
            );
          },
        brace_of(lv.pieces, s),
      )
    )
  | _ => None
  };
};
