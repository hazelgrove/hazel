open Util;

/* A program's items by piece structure alone:
   the one division the per-item layers and the cells share. A level is the
   program's top level, a module literal's member list or a member that is
   a let chain, and on demand a definition's body; its spans are its items,
   whose slices partition it. Split down to definitions, never inside one.
   Pure: no parse, no statics. Levels are memoized on their pieces. */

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
  /* the item without edge whitespace or its `;`: what a cell holds */
  core: (int, int),
  /* its line slot [lo, hi), when that is whole lines (None: it shares a
     line): from its first line's start, with that line's indentation and
     the comment lines directly above it, through the last linebreak after
     its terminator (its `in` or `;`, or the hole the parser leaves after a
     module's last `;`) and what shares that line */
  lines: option((int, int)),
  /* a module literal's brace tile, whose child is the member level */
  body: option(Id.t),
  /* the index of the `;` that ends it, if one */
  sep: option(int),
};

/* where a member level's items end. Written: at its member `;`s that no
   open form before takes. Read: also where an unfinished member meets its
   member line (MemberLines, where completion ends it), so an open form
   stays in its member. The parse and the layout divide by Read; cells,
   outline edits and completion by Written. They differ only at a member
   level holding an unfinished member */
[@deriving eq]
type ends =
  | Written
  | Read;

type level = {
  sort: Sort.t,
  ends,
  /* a Read level whose unfinished member ended at its member line */
  cut: bool,
  seg: Segment.t,
  pieces: array(Piece.t),
  spans: array(span),
  /* the level of the line pieces[0] is on, when the level starts mid-line
     (MemberLines): past a module's `{`, the module's member level */
  line: option(int),
  /* the level starts / ends a line */
  bol: bool,
  eol: bool,
  /* where pieces[0] sits in the segment holding the level: 0 but for a
     let chain or a member's body run, which lie in their member level */
  offset: int,
};

let is_ws = (p: Piece.t): bool =>
  switch (p) {
  | Secondary({ content: Whitespace(_), _ }) => true
  | _ => false
  };
let is_comment = (p: Piece.t): bool =>
  switch (p) {
  | Secondary(w) => Secondary.is_comment(w)
  | _ => false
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
  | (Drv(_) | Any | Pat | Typ | TPat | Rul | Sig | MPat, _) => false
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

/* a function body shares its segment with its `fun x ->` head */
let is_fun_head = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) =>
    switch (Tile.label(t)) {
    | ["fun", "->"]
    | ["typfun", "->"] => true
    | _ => false
    }
  | _ => false
  };

/* a brace whose child is a module's member list */
let module_body = (p: Piece.t): option(Tile.t) =>
  switch (p) {
  | Tile({ children: [_], _ } as t)
      when
        Tile.is_complete(t)
        && List.mem(Tile.mold(t).in_, Sort.Mod, ~equal=Sort.equal) =>
    Some(t)
  | _ => None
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
   after an `in`. Total: any segment divides. [nested]: a definition's
   body, which has items only if it is divided. Over [arr]'s pieces
   [from, until) */
let raw_spans =
    (
      ~sort: Sort.t,
      ~nested: bool,
      ~grout=false,
      ~from=0,
      ~until=?,
      arr: array(Piece.t),
    )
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
        | _ => run_head(i + 1, stop)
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
      let rec content = j => j < len && (!is_ws(arr[j]) || content(j + 1));
      let head = run_head(start, len);
      let tail_ok = Option.is_some(head) || !nested || !List.is_empty(acc);
      List.rev(
        content(start) && tail_ok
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
      let next = (stop, r) => {
        reach := Precedence.max;
        upto := stop;
        walk(stop, stop, ~operand=false, [r, ...acc]);
      };
      /* a statement or member ending with the separator at [i] */
      let ends_at = i => {
        let head = run_head(start, i);
        next(
          ws_end(i + 1),
          {
            r_start: start,
            r_stop: ws_end(i + 1),
            r_cut: i + 1,
            r_kind: Option.is_some(head) ? Def : Stmt,
            r_head: head,
            r_semi: Some(i),
          },
        );
      };
      switch (arr[i]) {
      | Tile(t) as p when !at_mod && !operand && Segment.is_in_tile(p) =>
        let stop = ws_end(i + 1);
        next(
          stop,
          {
            r_start: i,
            r_stop: stop,
            r_cut: i + 1,
            r_kind: in_kind(t),
            r_head: Some(i),
            r_semi: None,
          },
        );
      | Tile(t) as p
          when
            Tile.is_semi(t)
            && (!at_mod || Sort.equal(t.sort, Sort.Mod))
            && reach_before(i) <= right_operand(p) =>
        ends_at(i)
      /* a Mod skel reads a concave grout as a member `;` */
      | Grout({ shape: Concave, _ })
          when at_mod && grout && reach_before(i) <= Precedence.mod_seq =>
        ends_at(i)
      | p =>
        walk(i + 1, start, ~operand=operand || !Piece.is_secondary(p), acc)
      };
    };
  /* a function body's items start after its heads */
  let rec after_heads = i => {
    let j = ws_end(i);
    j < len && is_fun_head(arr[j]) ? after_heads(j + 1) : i;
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
   or the run [from, until) after its member head; a statement is its own */
type site =
  | Kid(int, Tile.t)
  | Run(int, int);

/* the body of the definition headed at [h] whose core ends at [until] */
let site_at = (arr: array(Piece.t), h: int, until: int): option(site) =>
  switch (arr[h]) {
  | Tile(t) when Tile.is_complete(t) =>
    Some(Tile.ends_with_in(t) ? Kid(h, t) : Run(h + 1, until))
  | _ => None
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
let with_members =
    (s: site, (m, brace): (int, Tile.t), members: Segment.t)
    : (int, Piece.t) => {
  let brace' =
    Piece.Tile({
      ...brace,
      children: [members],
    });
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

/* a module literal's brace, and its index in the segment holding it: the
   head's last child, or the member level */
let brace_of = (arr: array(Piece.t), s: site): option((int, Tile.t)) =>
  switch (s) {
  | Kid(_, t) =>
    Option.bind(only_content_seg(List.last_exn(t.children)), ~f=((m, p)) =>
      Option.map(~f=b => (m, b), module_body(p))
    )
  | Run(a, b) =>
    Option.bind(only_content(arr, a, b), ~f=m =>
      Option.map(~f=br => (m, br), module_body(arr[m]))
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

/* a Read member level's raws: each Written item cut where completion
   ends an unfinished member (its units), each part divided as written;
   and whether a member line cut one */
let read_raws =
    (~nested: bool, ~line: option(int), arr: array(Piece.t))
    : (list(raw), bool) => {
  let len = Array.length(arr);
  let written = Array.of_list(raw_spans(~sort=Mod, ~nested, arr));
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
          List.rev(
            snd(
              List.fold_left(
                ~f=
                  ((at, acc), (part, _)) => {
                    let next = at + List.length(part);
                    (next, [(at, next), ...acc]);
                  },
                ~init=(lo, []),
                parts,
              ),
            ),
          );
        };
      },
    )
    |> List.concat;
  (
    List.concat_map(
      ~f=
        ((from, until)) =>
          raw_spans(~sort=Mod, ~nested, ~from, ~until, arr),
      parts,
    ),
    cut^,
  );
};

/* the member separators of a member level's run: its `;`s and missing
   `;`s' grouts that no open form before them takes, as a Mod skel reads
   them */
let separators = (seg: Segment.t): list(Id.t) => {
  let arr = Array.of_list(seg);
  List.filter_map(
    ~f=(r: raw) => Option.map(~f=i => Piece.id(arr[i]), r.r_semi),
    raw_spans(~sort=Mod, ~nested=false, ~grout=true, arr),
  );
};

/* [bol]/[eol]: the level starts/ends a line (a program does) */
let build =
    (
      ~ends=Written,
      ~line=None,
      ~sort: Sort.t,
      ~nested: bool,
      ~bol: bool,
      ~eol: bool,
      ~offset: int,
      seg: Segment.t,
    )
    : level => {
  let arr = Array.of_list(seg);
  let len = Array.length(arr);
  let (raws, cut) =
    !equal_ends(ends, Written) && Sort.equal(sort, Sort.Mod)
      ? read_raws(~nested, ~line, arr)
      : (raw_spans(~sort, ~nested, arr), false);
  let raws = Array.of_list(raws);
  let first_content = (r: raw) => {
    let rec go = i =>
      i < r.r_stop && Piece.is_secondary(arr[i]) ? go(i + 1) : i;
    go(r.r_start);
  };
  /* trailing comments are trivia of the item before; so, at a Mod level,
     is the hole the parser leaves after a last `;`, which then ends that
     member's terminator */
  let hole_only = (r: raw) => {
    let rec go = (i, found) =>
      i >= r.r_stop
        ? found
        : (
          switch (arr[i]) {
          | Grout({ shape: Convex, _ }) when Option.is_none(found) =>
            go(i + 1, Some(i))
          | Secondary(_) => go(i + 1, found)
          | _ => None
          }
        );
    go(r.r_start, None);
  };
  let n = Array.length(raws);
  let (count, hole) =
    if (n == 0) {
      (0, None);
    } else if (first_content(raws[n - 1]) >= raws[n - 1].r_stop) {
      (n - 1, None);
    } else if (Sort.equal(sort, Sort.Mod)) {
      switch (hole_only(raws[n - 1])) {
      | Some(_) when n == 1 => (0, None)
      | Some(g) => (n - 1, Some(g))
      | None => (n, None)
      };
    } else {
      (n, None);
    };
  let line_start = i => i == 0 ? bol : Piece.is_linebreak(arr[i - 1]);
  let floor = ref(0);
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
        /* the slot's start: its first line's, with the comment lines
           directly above */
        let rec back_spaces = i =>
          i > floor^ && Piece.is_space(arr[i - 1]) ? back_spaces(i - 1) : i;
        let i = back_spaces(f);
        let rec attach = lo =>
          if (lo <= floor^) {
            lo;
          } else {
            let rec back = (j, seen) =>
              j > floor^
              && (Piece.is_space(arr[j - 1]) || is_comment(arr[j - 1]))
                ? back(j - 1, seen || is_comment(arr[j - 1])) : (j, seen);
            let (j, seen) = back(lo - 1, false);
            seen && line_start(j) ? attach(j) : lo;
          };
        let lo = line_start(i) ? attach(i) : f;
        let term =
          switch (hole) {
          | Some(g) when last => g + 1
          | _ =>
            let rec back = i =>
              i > f && Piece.is_secondary(arr[i - 1]) ? back(i - 1) : i;
            back(r.r_stop);
          };
        /* what shares its last line, then whitespace through its last
           linebreak (the next line's indentation is the next item's) */
        let rec same_line = i =>
          i < len && (Piece.is_space(arr[i]) || is_comment(arr[i]))
            ? same_line(i + 1) : i;
        let s = same_line(term);
        let hi =
          if (s < len && Piece.is_linebreak(arr[s])) {
            let rec through = (i, at) =>
              i < len && is_ws(arr[i])
                ? through(i + 1, Piece.is_linebreak(arr[i]) ? i + 1 : at)
                : at;
            through(s, s + 1);
          } else {
            s;
          };
        floor := hi;
        let lines =
          line_start(lo)
          && (Piece.is_linebreak(arr[hi - 1]) || hi == len && eol)
            ? Some((lo, hi)) : None;
        let body =
          switch (r.r_kind, r.r_head) {
          | (Def, Some(h)) =>
            Option.bind(site_at(arr, h, c1), ~f=s =>
              Option.map(~f=((_, b: Tile.t)) => b.id, brace_of(arr, s))
            )
          /* a module on its own: the program, or a statement */
          | (Stmt | Tail, _) =>
            Option.map(
              ~f=((_, b: Tile.t)) => b.id,
              brace_of(arr, Run(c0, c1)),
            )
          | (Def, None)
          | (Use, _) => None
          };
        {
          anchor,
          kind: r.r_kind,
          lo: k == 0 ? 0 : raws[k - 1].r_cut,
          hi: last ? len : r.r_cut,
          core: (c0, c1),
          lines,
          body,
          sep: r.r_semi,
        };
      },
    );
  {
    sort,
    ends,
    cut,
    seg,
    pieces: arr,
    spans,
    line,
    bol,
    eol,
    offset,
  };
};

/* levels by owner, valid while their pieces are physically the same and
   their first line is at the same level. The top level is keyed by its first
   piece too, so editors don't evict each other */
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
      ~offset=0,
      ~line: option(int),
      ~bol: bool,
      ~eol: bool,
      seg: Segment.t,
      mk: unit => level,
    )
    : level =>
  switch (Swept.find_opt(cache, key)) {
  | Some(lv)
      when
        Segment.ptr_eq(lv.seg, seg)
        && lv.offset == offset
        && Option.equal(Int.equal, lv.line, line)
        && Bool.equal(lv.bol, bol)
        && Bool.equal(lv.eol, eol) => lv
  | _ =>
    incr(built);
    let lv = mk();
    Swept.replace(cache, key, lv);
    lv;
  };

/* the top level of a program rooted at [root] (Mod, else Exp); its
   member levels end their items as it does */
let top = (~ends=Written, ~root: Sort.t, seg: Segment.t): level => {
  Swept.next_pass(cache);
  let sort = Sort.equal(root, Sort.Mod) ? Sort.Mod : Sort.Exp;
  let first =
    switch (seg) {
    | [p, ..._] => Piece.id(p)
    | [] => Id.invalid
    };
  memo(KTop(ends, sort, first), ~line=None, ~bol=true, ~eol=true, seg, () =>
    build(~ends, ~sort, ~nested=false, ~bol=true, ~eol=true, ~offset=0, seg)
  );
};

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
        | _ => go(i + 1)
        }
      );
  switch (sp.kind) {
  | Def
  | Use => go(c0)
  | Stmt
  | Tail => None
  };
};

/* where span [k]'s definition body is, or its expression; none for a
   directive */
let site_of = (lv: level, k: int): option(site) =>
  switch (lv.spans[k].kind, head(lv, k)) {
  | (Def, Some((h, _))) => site_at(lv.pieces, h, snd(lv.spans[k].core))
  | (Stmt | Tail, _) =>
    let (c0, c1) = lv.spans[k].core;
    Some(Run(c0, c1));
  | (Def, None)
  | (Use, _) => None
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
      let seg = List.hd_exn(brace.children);
      let line = Some(members_line(~line=lv.line, lv.pieces, s, m));
      Some(
        memo(
          KMembers(lv.ends, brace.id), ~line, ~bol=false, ~eol=false, seg, () =>
          build(
            ~ends=lv.ends,
            ~line,
            ~sort=Sort.Mod,
            ~nested=false,
            ~bol=false,
            ~eol=false,
            ~offset=0,
            seg,
          )
        ),
      );
    | _ => None
    };
  };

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
    let seg = Array.to_list(Array.sub(arr, ~pos=c0, ~len=c1 - c0));
    let line = Some(MemberLines.level_at(~line=lv.line, arr, c0));
    Some(
      memo(KChain(lv.ends, sp.anchor), ~offset=c0, ~line, ~bol, ~eol, seg, () =>
        build(
          ~ends=lv.ends,
          ~line,
          ~sort=Sort.Exp,
          ~nested=false,
          ~bol,
          ~eol,
          ~offset=c0,
          seg,
        )
      ),
    );
  | (_, Stmt | Def | Use | Tail) => None
  };
};

/* span [k]'s pieces [lo, hi) */
let slice = (lv: level, k: int): Segment.t => {
  let sp = lv.spans[k];
  Array.to_list(Array.sub(lv.pieces, ~pos=sp.lo, ~len=sp.hi - sp.lo));
};

/* the level's partition, each slice keyed by its span's anchor; a level
   with no item (only trivia) is one slice, keyed by its first piece */
let keyed = (lv: level): list((Id.t, Segment.t)) =>
  switch (lv.spans, lv.seg) {
  | ([||], []) => []
  | ([||], [p, ..._] as seg) => [(Piece.id(p), seg)]
  | (spans, _) =>
    List.init(Array.length(spans), ~f=k => (spans[k].anchor, slice(lv, k)))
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
      ~sort=Sort.equal(root, Sort.Mod) ? Sort.Mod : Sort.Exp,
      ~nested=false,
      ~bol=true,
      ~eol=true,
      ~offset=0,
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
                ~nested=false,
                ~bol=false,
                ~eol=false,
                ~offset=0,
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

/* a lone module member that is a let chain, for a layer that redoes its
   items: the chain's slices, the member with new pieces for them (its
   trivia, `;` and what follows its own), and the level of the chain's
   first line, the member starting at [line]. Unmemoized */
let chain_item =
    (~line=None, item: Segment.t)
    : option((list(Segment.t), Segment.t => Segment.t, option(int))) => {
  let lv =
    build(
      ~line,
      ~sort=Sort.Mod,
      ~nested=false,
      ~bol=true,
      ~eol=true,
      ~offset=0,
      item,
    );
  switch (lv.spans) {
  | [|{ kind: Stmt, core: (c0, c1), _ }|]
      when opens_chain(lv.pieces, c0, c1) =>
    let sub = (a, b) =>
      Array.to_list(Array.sub(lv.pieces, ~pos=a, ~len=b - a));
    let chain =
      build(
        ~sort=Sort.Exp,
        ~nested=false,
        ~bol=false,
        ~eol=false,
        ~offset=c0,
        sub(c0, c1),
      );
    let (pre, post) = (sub(0, c0), sub(c1, Array.length(lv.pieces)));
    Some((
      slices(chain),
      (seg => pre @ seg @ post),
      Some(MemberLines.level_at(~line, lv.pieces, c0)),
    ));
  | _ => None
  };
};
