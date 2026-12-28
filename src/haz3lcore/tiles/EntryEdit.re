[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type place =
  | Before(Id.t)
  | After(Id.t)
  | Into(Id.t);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type op =
  | Move(place)
  | Duplicate
  | Delete;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type refusal =
  | Missing
  | NotSiblings
  | Result
  | InsideSelection
  | NoMemberForm
  | NotModule
  | AlreadyThere
  | Incomplete;
type change = {
  program: Segment.t,
  focus: option(Id.t),
};

open Util;
module S = ItemSpans;

let describe =
  fun
  | AlreadyThere => "Already in this position"
  | Missing => "That row no longer exists"
  | NotSiblings => "Choose rows in one block"
  | Result => "The result stays last"
  | InsideSelection => "A row cannot move inside itself"
  | NoMemberForm => "This definition has no module member form"
  | NotModule => "Choose a module literal"
  | Incomplete => "There is no separate item here";

exception Refuse(refusal);
let refuse = why => raise(Refuse(why));
let need = (why, value) =>
  switch (value) {
  | None => refuse(why)
  | Some(x) => x
  };

let space = SpaceNormalize.space;
let newline = () => Piece.Secondary(Secondary.mk_newline(Id.mk()));
let spaces = Indentation.make_indent_spaces;
let semi = sort => Piece.mk_tile(Form.classify_label(sort, [";"]), []);
let slice = (lv: S.level, a, b) =>
  Array.to_list(Array.sub(lv.pieces, ~pos=a, ~len=b - a));

/* Between a program and a module only the head and the edge of its last
   child change. The member grammar has no theorem or directive head. */
let head_forms: list((Form.t, Form.t)) = [
  (Compound(Let), Compound(ModLet)),
  (Compound(TypeAlias), Compound(ModType)),
  (Compound(ModuleExp), Compound(ModuleMod)),
];

let reform = (t: Tile.t, form: Form.t, sort: Sort.t, children): Piece.t =>
  Piece.Tile({
    ...t,
    form,
    sort,
    shards: List.mapi(~f=(i, _) => i, Form.label_of(form)),
    children,
  });

/* A plain separator is supplied only if render needs one. */
let spaced = (sort, gap) => List.is_empty(gap) ? [] : gap @ [semi(sort)];

let convert = (~sort, kind: S.kind, body: Segment.t, sep) =>
  switch (kind, body) {
  | (Stmt, _) => (
      body,
      spaced(sort, List.take_while(sep, ~f=Piece.is_whitespace)),
    )
  | (Def, [Tile(t), ...after]) when Tile.is_complete(t) =>
    let member = Sort.equal(sort, Mod);
    let (exp, mem) =
      need(
        NoMemberForm,
        List.find(head_forms, ~f=((a, b)) =>
          Poly.equal(t.form, member ? a : b)
        ),
      );
    switch (member, t.children, after) {
    | (true, [pat, def], []) =>
      /* The space separating the definition from "in" goes with the
         keyword. Any earlier spaces go before the member separator. */
      let (padding, rev) =
        List.split_while(List.rev(def), ~f=Piece.is_whitespace);
      let extra = List.rev(List.drop(padding, 1));
      let def = List.rev(rev);
      /* At member level an exposed expression separator would become
         a member separator when the program is loaded. */
      let def =
        if (List.exists(def, ~f=Piece.is_semi)) {
          let (gap, body) = Segment.split_space_run(def);
          gap @ [Segment.parenthesize(~sort=Exp, body)];
        } else {
          def;
        };
      ([reform(t, mem, Mod, [pat]), ...def], spaced(Mod, extra));
    | (false, [pat], _) =>
      let gap = List.take_while(sep, ~f=Piece.is_whitespace);
      ([reform(t, exp, Exp, [pat, after @ gap @ [space()]])], []);
    | _ => refuse(Incomplete) /* shards don't make a whole head */
    };
  | (Def, _) => refuse(Incomplete)
  | (Use, _) => refuse(NoMemberForm)
  | (Tail, _) => refuse(Result)
  };

/* A single boundary (newline and indent, or horizontal space) belongs to
   the place. Extra blank lines and comment lines travel with the next
   item, an inline comment with the item it follows. */
type item = {
  id: Id.t,
  sort: Sort.t,
  kind: S.kind,
  col: int,
  /* An arrival needs a new boundary. An existing boundary can be
     empty, as in two items written against the same semicolon. */
  gap: option(Segment.t),
  /* If the preceding separator is an operator hole, its position in
     this boundary. Reordering elsewhere must leave it exactly there. */
  hole: option((Id.t, int)),
  above: Segment.t,
  body: Segment.t,
  sep: Segment.t,
  trail: Segment.t,
};
type block = {
  items: list(item),
  prefix: Segment.t,
  suffix: Segment.t,
  finish: Segment.t => Segment.t,
  sort: Sort.t,
  terminated: bool,
};

let block = (~top=false, lv: S.level, finish) => {
  let arr = lv.pieces;
  let n = Array.length(arr);
  let start = ref(0);
  let skip = (f, i, stop) => {
    let rec go = i => i < stop && f(arr[i]) ? go(i + 1) : i;
    go(i);
  };
  let prefix = ref([]);
  let indent = ref([]);
  let items =
    Array.mapi(
      lv.spans,
      ~f=(k, sp: S.span) => {
        let (a, b) = sp.core;
        let h = skip(Piece.is_secondary, a, b);
        if (k == 0) {
          /* A lambda head is outside the items. */
          let rec back = i =>
            i > 0 && Piece.is_secondary(arr[i - 1]) ? back(i - 1) : i;
          start := back(h);
          prefix := slice(lv, 0, start^);
        };
        let rec trim = j =>
          j > h && Piece.is_secondary(arr[j - 1]) ? trim(j - 1) : j;
        /* A comment before the separator is the item's own: the separator
           may be dropped or stay behind when the item moves. */
        /* The hole standing in for a semicolon can be on the next
           line. Leave the heading of that line for the next item. */
        let end_ =
          switch (sp.sep) {
          | Some(j)
              when Piece.is_grout(arr[j]) && k + 1 < Array.length(lv.spans) =>
            let line = skip(p => !Piece.is_linebreak(p), trim(b), j);
            line < j ? line : b;
          | Some(_) => b
          | None => trim(b)
          };
        let stop = Option.value_map(sp.sep, ~default=end_, ~f=i => i + 1);
        let (next, last) = sp.attached;
        /* A bare member root has no opening brace. Its first newline
           is an attached blank line, not a boundary after the brace. */
        let next =
          k == 0 && top && Sort.equal(lv.sort, Mod)
            ? skip(Piece.is_space, start^, h) : next;
        /* Horizontal space belongs to a gap on one line. Before a
           line break it belongs to the preceding line. */
        let eol = skip(Piece.is_space, last, n);
        let last = eol < n && Piece.is_linebreak(arr[eol]) ? eol : last;
        /* The missing operator can follow the next line's indent.
           The separator belongs to this slot, the indent to the next. */
        let hole =
          if (start^ > 0 && Piece.is_grout(arr[start^ - 1])) {
            Some((Piece.id(arr[start^ - 1]), List.length(indent^)));
          } else {
            None;
          };
        let (gap, above) =
          switch (indent^) {
          | [lb, ...rest] when Piece.is_linebreak(lb) =>
            let (spaces, more) = Segment.split_space_run(rest);
            ([lb, ...spaces], more @ slice(lv, start^, h));
          | _ => (indent^ @ slice(lv, start^, next), slice(lv, next, h))
          };
        let sep =
          switch (sp.sep) {
          | Some(j)
              when Piece.is_grout(arr[j]) && k + 1 < Array.length(lv.spans) =>
            indent := slice(lv, end_, j);
            [arr[j]];
          | _ =>
            indent := [];
            slice(lv, end_, stop);
          };
        let item = {
          id: S.item_id(lv, sp),
          sort: lv.sort,
          kind: sp.kind,
          col: sp.base_col,
          gap: Some(gap),
          hole,
          above,
          body: slice(lv, h, end_),
          sep,
          trail: slice(lv, stop, last),
        };
        start := last;
        item;
      },
    )
    |> Array.to_list;
  {
    items,
    prefix: prefix^,
    suffix: slice(lv, start^, n),
    sort: lv.sort,
    finish,
    terminated:
      Option.exists(List.last(items), ~f=i => !List.is_empty(i.sep)),
  };
};

/* Moving or deleting an open last binding can leave the head before it
   without its operand. Give it the hole the editor would. */
let fill_end = (ps: Segment.t): Segment.t =>
  switch (Segment.end_hole(~id=Id.mk, ps)) {
  | None => ps
  | Some(hole) =>
    List.for_all(ps, ~f=Piece.is_secondary) ? [hole, ...ps] : ps @ [hole]
  };

/* What a member list without members keeps: its comments, if any */
let comments = (ps: Segment.t): Segment.t =>
  List.exists(ps, ~f=p => Piece.is_secondary(p) && !Piece.is_whitespace(p))
    ? List.filter(ps, ~f=Piece.is_secondary) : [];

let render = (~permutation=false, b, items) => {
  /* For a permutation keep every boundary in place, including a
     missing member separator. No detour through an empty block. */
  let slots = Array.of_list(b.items);

  let count = List.length(items);
  let first = List.hd(b.items);
  let written = i => Option.value(i.gap, ~default=[]);
  let first_gap = Option.value_map(first, ~default=[], ~f=written);
  let between =
    List.find_map(b.items, ~f=i =>
      Option.filter(i.gap, ~f=g => !List.is_empty(g))
    );
  let fresh_gap = col =>
    switch (between) {
    | Some(g) when List.exists(g, ~f=Piece.is_linebreak) => [
        newline(),
        ...spaces(col),
      ]
    | Some(_)
    | None => [space()]
    };
  let pending = ref([]);
  let pieces =
    List.concat_mapi(
      items,
      ~f=(k, i: item) => {
        let gap =
          permutation
            ? written(slots[k])
            : k == 0
                ? switch (first_gap, written(i)) {
                  /* When the first member leaves, the next line already
                     has its own indentation. Keep its pieces, including
                     the boundary before any attached blank lines. */
                  | ([a, ..._], [b, ..._])
                      when Piece.is_linebreak(a) && Piece.is_linebreak(b) =>
                    written(i)
                  | _ => first_gap
                  }
                : (
                  switch (i.gap) {
                  | Some(g)
                      when !Option.exists(first, ~f=f => Id.equal(f.id, i.id)) => g
                  | Some(_)
                  | None => fresh_gap(i.col)
                  }
                );
        /* The first newline is a boundary. If the item starts with
           another newline, its indentation comes after that one. */
        let (gap, above) =
          switch (gap) {
          | _ when permutation && phys_equal(slots[k], i) => (gap, i.above)
          | [lb, ...indent] when Piece.is_linebreak(lb) =>
            /* The slot keeps its column when a blank line moves.
               Its indentation can be in either [above] or [gap]. */
            let col = permutation ? slots[k].col : i.col;
            let above =
              col == i.col
                ? i.above
                : Indentation.shift(~keep_blank=true, col - i.col, i.above);
            let blank = Option.exists(List.hd(above), ~f=Piece.is_linebreak);
            (
              blank
                ? [lb] : List.is_empty(indent) ? [lb, ...spaces(col)] : gap,
              above,
            );
          | _ => (gap, i.above)
          };
        let term =
          Sort.equal(b.sort, Mod)
            ? k + 1 < count || b.terminated : Poly.equal(i.kind, Stmt);
        let sep =
          permutation && Sort.equal(b.sort, Mod)
            ? slots[k].sep
            : term ? List.is_empty(i.sep) ? [semi(b.sort)] : i.sep : [];
        /* At a missing semicolon the operator hole sits before the
           trailing comment, or just before the next member. Otherwise
           a trailing comment is read back as part of the definition. */
        let before = pending^;
        pending := [];
        let sep =
          switch (sep) {
          | [Grout(_)] when List.is_empty(i.trail) && k + 1 < count =>
            pending := sep;
            [];
          | _ => sep
          };
        let leading =
          switch (before, i.hole) {
          | ([p], Some((id, at))) when Id.equal(Piece.id(p), id) =>
            let (left, right) = List.split_n(gap @ above, at);
            left @ [p, ...right];
          | _ => gap @ above @ before
          };
        leading @ i.body @ sep @ i.trail;
      },
    );
  let ps = b.prefix @ pieces @ b.suffix;
  b.finish(
    if (Sort.equal(b.sort, Exp)) {
      fill_end(ps);
    } else if (List.is_empty(items)) {
      switch (comments(ps)) {
      | [] => []
      | kept => [Piece.mk_grout(Convex), ...kept]
      };
    } else {
      ps;
    },
  );
};

/* Only build a level for the containing segment. Segment.find_ctx gives
   the segment, but not its parent sort or a way to put the edits back. */
let locate = (~root, program, id) => {
  let rec search = (~top=false, sort, seg: Segment.t, finish) =>
    List.find_mapi(seg, ~f=(i, p) =>
      if (Id.equal(Piece.id(p), id)) {
        let rec part = (left, i, parts) =>
          switch (parts) {
          | [] => refuse(Missing)
          | [ps, ...rest] when i < List.length(ps) => (
              ps,
              i,
              (
                qs =>
                  finish(
                    List.concat(List.rev(left)) @ qs @ List.concat(rest),
                  )
              ),
            )
          | [ps, ...rest] => part([ps, ...left], i - List.length(ps), rest)
          };
        let (seg, i, finish) =
          switch (S.rule_parts(seg)) {
          | []
          | [_] => (seg, i, finish)
          | parts => part([], i, parts)
          };
        let lv = S.top(~ends=Read, ~root=sort, seg);
        let at =
          Array.find_mapi(lv.spans, ~f=(j, sp: S.span) =>
            i >= fst(sp.core) && i < snd(sp.core) ? Some(j) : None
          );
        let j = need(Incomplete, at);
        let inside = (a, b, inner) =>
          Some(
            block(inner, ps =>
              finish(
                slice(lv, 0, a) @ ps @ slice(lv, b, Array.length(lv.pieces)),
              )
            ),
          );
        /* A member head holds its pattern, but its value follows it
           in the same segment. As in Outline.nested, read local
           definitions in that expression, not in the member list. */
        switch (S.chain(lv, j), S.site_of(lv, j)) {
        | (Some(chain), _) =>
          let (a, b) = lv.spans[j].core;
          inside(a, b, chain);
        | (None, Some(Run(_, a, b)))
            when Sort.equal(sort, Mod) && i >= a && i < b =>
          inside(a, b, S.top(~root=Exp, ~ends=Read, slice(lv, a, b)))
        | (None, Some(Kid(_) | Run(_)) | None) =>
          Some(block(~top, lv, finish)) /* the head or an ordinary item */
        };
      } else {
        switch (p) {
        | Tile(t) =>
          let put = q => finish(ListUtil.put_nth(i, q, seg));
          switch (S.module_body(p), t.children) {
          | (Some(_), [kid]) => search(Mod, kid, ps => put(S.brace(t, ps)))
          | _ =>
            /* ordinary children are expression contexts for nested rows */
            List.find_mapi(t.children, ~f=(c, kid) =>
              search(Exp, kid, ps =>
                put(
                  Tile({
                    ...t,
                    children: ListUtil.put_nth(c, ps, t.children),
                  }),
                )
              )
            )
          };
        | Secondary(_)
        | Grout(_)
        | Projector(_) => None
        };
      }
    );
  need(Missing, search(~top=true, root, program, Fn.id));
};

let arrive = (sort, col, i: item) => {
  let (body, sep) =
    Sort.equal(sort, i.sort)
      ? (i.body, i.sep) : convert(~sort, i.kind, i.body, i.sep);
  let shift = ps =>
    col == i.col ? ps : Indentation.shift(~keep_blank=true, col - i.col, ps);
  {
    ...i,
    sort,
    col,
    gap: None,
    hole: None,
    above: shift(i.above),
    trail: shift(i.trail),
    body: shift(body),
    sep,
  };
};

let copy = (i: item) => {
  let (body, renaming) = Segment.IDs.replace(i.body);
  let id = need(Incomplete, Id.Map.find(renaming, i.id));
  {
    ...i,
    id,
    gap: None,
    hole: None,
    above: fst(Segment.IDs.replace(i.above)),
    body,
    sep: fst(Segment.IDs.replace(i.sep)),
    trail: fst(Segment.IDs.replace(i.trail)),
  };
};

let target = (b, id) =>
  need(Incomplete, List.findi(b.items, ~f=(_, i) => Id.equal(i.id, id)));

/* A list without a final semicolon has one fewer separator than
   members. Its last member takes the separator before it. Appending
   a member puts that separator after the previous last member. */
let transfer = (~from, to_) =>
  switch (List.last(from), List.last(to_)) {
  | (Some({ sep: [p, ..._] as sep, _ }), Some({ sep: [], _ } as last))
      when Piece.is_whitespace(p) =>
    List.drop_last_exn(to_)
    @ [
      {
        ...last,
        sep,
      },
    ]
  | _ => to_
  };

let insert = (b, k, col, taken) => {
  let (left, right) = List.split_n(b.items, k);
  let arrived = List.map(taken, ~f=arrive(b.sort, col));
  let left =
    Sort.equal(b.sort, Mod) && List.is_empty(right) && !b.terminated
      ? transfer(~from=arrived, left) : left;
  render(b, left @ arrived @ right);
};

let into = (b, k, i: item, taken) => {
  let lv = S.top(~root=b.sort, ~ends=Read, i.body);
  let site = need(NotModule, S.site_of(lv, 0));
  let (m, t) = need(NotModule, S.brace_of(~empty=true, lv.pieces, site));
  let members = Option.value(List.hd(t.children), ~default=[]);
  let inner = block(S.top(~root=Mod, ~ends=Read, members), Fn.id);
  let ps =
    switch (List.last(inner.items)) {
    | Some(last) => insert(inner, List.length(inner.items), last.col, taken)
    | None =>
      let col = i.col + MemberLines.indent_step;
      let gap = [newline(), ...spaces(col)];
      let rows =
        List.mapi(taken, ~f=(j, x) =>
          {
            ...arrive(Mod, col, x),
            gap: Some(j == 0 ? gap : [newline(), ...spaces(col)]),
          }
        );
      render(
        {
          ...inner,
          items: rows,
          prefix:
            comments(members)
            |> List.rev
            |> List.drop_while(~f=Piece.is_whitespace)
            |> List.rev,
          suffix: [newline(), ...spaces(i.col)],
        },
        rows,
      );
    };
  let (at, q) = S.with_members(site, (m, t), ps);
  let body = ListUtil.put_nth(at, q, i.body);
  render(
    b,
    ListUtil.put_nth(
      k,
      {
        ...i,
        body,
      },
      b.items,
    ),
  );
};

/* Completion can also have supplied ends to unrelated items. Keep the
   written slices where the edit left the entire completed slice alone.
   A written item may have become several rows, e.g. after a missing in. */
let keep_written = (~source, ~completed, ~touched, result) =>
  if (phys_equal(source, completed)) {
    result;
  } else {
    let key = ps => Piece.id(List.hd_exn(ps));
    /* A new delimiter can coalesce several written slices, or split
       one. Align at ends present in both versions, allowing a new
       leading space or hole in the following slice. */
    let cuts = ps =>
      S.completion_slices(ps)
      |> List.drop_last
      |> Option.value(~default=[])
      |> List.map(~f=xs => Piece.id(List.last_exn(xs)))
      |> Id.Set.of_list;
    let (written, read) = (cuts(source), cuts(completed));
    let parts = ps =>
      List.group(ps, ~break=(p, _) =>
        Id.Set.mem(written, Piece.id(p)) && Id.Set.mem(read, Piece.id(p))
      );
    let (raw, old) = (parts(source), parts(completed));
    if (List.length(raw) != List.length(old)) {
      refuse(Incomplete);
    };
    let originals =
      List.map2_exn(raw, old, ~f=(raw, old) => (key(old), (raw, old)))
      |> Id.Map.of_list;
    List.group(result, ~break=(_, p) => Id.Map.mem(originals, Piece.id(p)))
    |> List.concat_map(~f=ps =>
         switch (Id.Map.find(originals, key(ps))) {
         | Some((raw, old))
             when
               Segment.ptr_eq(old, ps)
               && !List.exists(Segment.IDs.all(raw), ~f=Id.Set.mem(touched)) => raw
         | _ => ps /* moved boundary or edited content */
         }
       );
  };
/* A stray closing shard late in a program can make completion wrap
   everything before it in an invisible opener. A permutation within
   the already closed prefix needs none of that repair. Use the same
   item cuts and open-end test as completion. */
let in_closed_prefix = (~root, source, ids, op) =>
  switch (op) {
  | Move(Before(d) | After(d)) =>
    let prefix =
      S.completion_slices(source)
      |> List.take_while(~f=ps =>
           Segment.deep_tile_complete(ps)
           && !CanonicalCompletion.has_open_end(~sort=root, ps)
         )
      |> List.concat_map(~f=ps => List.map(ps, ~f=Piece.id))
      |> Id.Set.of_list;
    Id.Set.is_subset(Id.Set.of_list([d, ...ids]), ~of_=prefix);
  | Move(Into(_))
  | Delete
  | Duplicate => false
  };

let compute = (~root, program, ids, op) =>
  try({
    let id = need(Missing, List.hd(ids));
    let source = program;
    /* The same per-item completion as MakeTerm.semantic_segment and Outline. */
    let completed =
      CanonicalCompletion.for_editor(~root, source).completed_seg;
    let program =
      /* A jump into a cell rebuilds its ancestors. A memoized completion
         with the original pointers still denotes the written pieces. */
      if (Segment.same_pieces(source, completed)
          || in_closed_prefix(~root, source, ids, op)) {
        source;
      } else {
        /* A signature has no outline entries. Completing a body must
           not write missing delimiters into the signature above it. */
        EditIdentity.restore(
          ~keep_children=
            t =>
              Tile.is_complete(t)
              && List.exists(Tile.mold(t).in_, ~f=Sort.equal(Sig)),
          source,
          SpaceNormalize.go(completed),
        );
      };
    let b = locate(~root, program, id);
    let selected = Id.Set.of_list(ids);
    let chose = (i: item) => Id.Set.mem(selected, i.id);
    let (taken, rest) = List.partition_tf(b.items, ~f=chose);
    /* The outline can name a declaration in the middle of an
       unfinished expression. Its containing block has no item at that
       id. This can happen even with a selection of one. */
    if (List.length(taken) != List.length(ids)) {
      /* The first id was located above. A later selection can have
         disappeared just as easily. Check the written ids once. */
      if (!
            Id.Set.is_subset(
              selected,
              ~of_=Id.Set.of_list(Segment.ids(source)),
            )) {
        refuse(Missing);
      };
      refuse(
        List.exists(taken, ~f=i => Id.equal(i.id, id))
          ? NotSiblings : Incomplete,
      );
    };
    List.iter(taken, ~f=i =>
      if (Poly.equal(i.kind, Tail)) {
        refuse(Result);
      }
    );

    let first = need(Missing, List.hd(taken));
    let before = program;
    let (program, focus) =
      switch (op) {
      | Delete =>
        /* Keep the caret near the cut even when many rows precede it. */
        let (before, after) = List.split_while(b.items, ~f=i => !chose(i));
        let next =
          switch (List.find(after, ~f=i => !chose(i))) {
          | Some(_) as found => found
          | None => List.last(before)
          };
        (render(b, rest), Option.map(next, ~f=i => i.id));
      | Duplicate =>
        let copies = List.map(taken, ~f=copy);
        let (k, _) = target(b, List.last_exn(taken).id);
        let (left, right) = List.split_n(b.items, k + 1);
        (
          render(b, left @ copies @ right),
          Option.map(List.hd(copies), ~f=i => i.id),
        );
      | Move(place) =>
        let dest =
          switch (place) {
          | Before(d)
          | After(d)
          | Into(d) => d
          };
        if (List.exists(taken, ~f=i =>
              Option.is_some(Segment.find_ctx(i.body, dest))
            )) {
          refuse(InsideSelection);
        };
        let local = List.findi(rest, ~f=(_, r) => Id.equal(r.id, dest));
        let (to_, k, there) =
          switch (local, place) {
          | (Some((k, there)), Before(_) | After(_)) => (b, k, there)
          | (Some(_), Into(_))
          | (None, Before(_) | After(_) | Into(_)) =>
            /* The destination might be an ancestor of the source. */
            let to_ = locate(~root, render(b, rest), dest);
            let (k, there) = target(to_, dest);
            (to_, k, there);
          };
        let taken =
          !phys_equal(b, to_) && Sort.equal(b.sort, Mod) && !b.terminated
            ? transfer(~from=rest, taken) : taken;
        let put = k =>
          if (phys_equal(b, to_)) {
            let (left, right) = List.split_n(rest, k);
            let order = left @ taken @ right;
            if (List.equal(
                  (a: item, b: item) => Id.equal(a.id, b.id),
                  b.items,
                  order,
                )) {
              refuse(AlreadyThere);
            };
            render(~permutation=true, b, order);
          } else {
            insert(to_, k, there.col, taken);
          };
        let out =
          switch (place) {
          | Before(_) => put(k)
          | After(_) when Poly.equal(there.kind, Tail) => refuse(Result)
          | After(_) => put(k + 1)
          | Into(_) => into(to_, k, there, taken)
          };
        (out, Some(first.id));
      };
    /* An expression block has its hole from [render]; a program that is a
       member list gets it here. */
    let touched =
      switch (op) {
      | Move(Before(d) | After(d) | Into(d)) => Id.Set.of_list([d, ...ids])
      | Delete
      | Duplicate => selected
      };
    let program =
      keep_written(~source, ~completed=before, ~touched, fill_end(program));
    Ok({
      program:
        switch (op) {
        | Move(_) =>
          Indentation.follow_comments(
            ~before=Indentation.comment_columns(source),
            program,
          )
        | Duplicate
        | Delete => program
        },
      focus,
    });
  }) {
  | Refuse(why) => Error(why)
  };

/* Like CachedStatics.offer, pass work across the action boundary without
   recording a source snapshot in the log. Keep at most one menu for one
   selection. A drag can visit arbitrarily many places. */
let previews = ref(None);
let matching = (~root, program, ids) =>
  switch (previews^) {
  | Some((r, source, selected, answers))
      when
        Sort.equal(root, r)
        && List.equal(Id.equal, ids, selected)
        && Segment.same_pieces(source, program) => answers
  | Some(_)
  | None => []
  };
let preview = (~root, program, ids, op) => {
  let answers = matching(~root, program, ids);
  switch (List.Assoc.find(answers, op, ~equal=equal_op)) {
  | Some(result) => result
  | None =>
    let result = compute(~root, program, ids, op);
    previews :=
      Some((root, program, ids, [(op, result), ...List.take(answers, 5)]));
    result;
  };
};
let apply = (~root, program, ids, op) => {
  let answers = matching(~root, program, ids);
  /* In particular a second duplicate after Undo needs new ids. */
  previews := None;
  Option.value_or_thunk(
    List.Assoc.find(answers, op, ~equal=equal_op), ~default=() =>
    compute(~root, program, ids, op)
  );
};
