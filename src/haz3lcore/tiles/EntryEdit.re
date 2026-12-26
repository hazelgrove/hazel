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
type refusal =
  | Missing
  | NotSiblings
  | Result
  | InsideSelection
  | NoMemberForm
  | NotModule
  | Incomplete;
type change = {
  program: Segment.t,
  focus: option(Id.t),
};

open Util;
module S = ItemSpans;

let describe =
  fun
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

let space = () => Piece.Secondary(Secondary.mk_space(Id.mk()));
let newline = () => Piece.Secondary(Secondary.mk_newline(Id.mk()));
let spaces = Indentation.make_indent_spaces;
let semi = sort => Piece.mk_tile(Form.classify_label(sort, [";"]), []);
let slice = (lv: S.level, a, b) =>
  Array.to_list(Array.sub(lv.pieces, ~pos=a, ~len=b - a));

/* As in Andrew Blinn's EntryEdit, change just the head and the edge of
   its last child. The member grammar has no theorem or directive head. */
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

let convert = (~sort, kind: S.kind, body: Segment.t) =>
  switch (kind, body) {
  | (Stmt, _) => body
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
      let def =
        List.rev(def) |> List.drop_while(~f=Piece.is_whitespace) |> List.rev;
      [reform(t, mem, Mod, [pat]), ...def];
    | (false, [pat], _) => [
        reform(t, exp, Exp, [pat, after @ [space()]]),
      ]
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
  gap: Segment.t,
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

let block = (lv: S.level, finish) => {
  let arr = lv.pieces;
  let n = Array.length(arr);
  let start = ref(0);
  let skip = (f, i, stop) => {
    let rec go = i => i < stop && f(arr[i]) ? go(i + 1) : i;
    go(i);
  };
  let prefix = ref([]);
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
        let end_ = trim(b);
        let stop = Option.value_map(sp.sep, ~default=end_, ~f=i => i + 1);
        let limit =
          k + 1 == Array.length(lv.spans) ? n : fst(lv.spans[k + 1].core);
        /* ItemSpans may count this comment in the following slice. */
        let through =
          skip(
            p => Piece.is_secondary(p) && !Piece.is_linebreak(p),
            stop,
            n,
          );
        let rec comment_end = i =>
          i > stop && Piece.is_space(arr[i - 1]) ? comment_end(i - 1) : i;
        let last = comment_end(through);
        let boundary = skip(Piece.is_space, start^, h);
        let next =
          boundary < h
          && Piece.is_linebreak(arr[boundary])
          && (k > 0 || start^ > 0 || Sort.equal(lv.sort, Mod))
            ? skip(Piece.is_space, boundary + 1, h) : boundary;
        let id =
          switch (sp.kind) {
          | Def
          | Use => sp.anchor
          | Stmt
          | Tail =>
            let j = skip(Segment.skip_secondary_and_grout, h, end_);
            j < end_ ? Piece.id(arr[j]) : sp.anchor;
          };
        let item = {
          id,
          sort: lv.sort,
          kind: sp.kind,
          col: sp.base_col,
          gap: slice(lv, start^, next),
          above: slice(lv, next, h),
          body: slice(lv, h, end_),
          sep: slice(lv, end_, stop),
          trail: slice(lv, stop, last),
        };
        start := max(last, min(limit, stop));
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
      List.exists(List.last(items) |> Option.to_list, ~f=i =>
        !List.is_empty(i.sep)
      ),
  };
};

let render = (b, items) => {
  let count = List.length(items);
  let first_gap =
    Option.value_map(List.hd(b.items), ~default=[], ~f=i => i.gap);
  let between =
    List.find_map(b.items, ~f=i =>
      List.is_empty(i.gap) ? None : Some(i.gap)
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
  let pieces =
    List.concat_mapi(
      items,
      ~f=(k, i: item) => {
        let gap =
          k == 0
            ? first_gap
            : List.is_empty(i.gap) || phys_equal(i.gap, first_gap)
                ? fresh_gap(i.col) : i.gap;
        let term =
          Sort.equal(b.sort, Mod)
            ? k + 1 < count || b.terminated : Poly.equal(i.kind, Stmt);
        let sep = term ? List.is_empty(i.sep) ? [semi(b.sort)] : i.sep : [];
        gap @ i.above @ i.body @ sep @ i.trail;
      },
    );
  b.finish(
    List.is_empty(items) && Sort.equal(b.sort, Mod)
      ? [] : b.prefix @ pieces @ b.suffix,
  );
};

let empty = (t: Tile.t) =>
  Tile.has_label(t, [Token.empty_module])
  && Sort.equal(Tile.mold(t).out, Exp);

let brace = (t: Tile.t, members): Piece.t =>
  if (List.is_empty(members)) {
    let (form, sort) = Form.classify_label(Exp, [Token.empty_module]);
    reform(t, form, sort, []);
  } else {
    reform(t, Compound(ModBody), Exp, [members]);
  };

/* Only build a level for the containing segment. Segment.find_ctx gives
   the segment, but not its parent sort or a way to put the edits back. */
let locate = (program, id) => {
  let rec search = (sort, seg: Segment.t, finish) =>
    List.find_mapi(seg, ~f=(i, p) =>
      if (Id.equal(Piece.id(p), id)) {
        let lv = S.top(~ends=Read, ~root=sort, seg);
        let at =
          Array.find_mapi(lv.spans, ~f=(j, sp: S.span) =>
            i >= fst(sp.core) && i < snd(sp.core) ? Some(j) : None
          );
        let j = need(Incomplete, at);
        let (lv, finish) =
          switch (S.chain(lv, j)) {
          | None => (lv, finish)
          | Some(chain) =>
            let (a, b) = lv.spans[j].core;
            (
              chain,
              (
                ps =>
                  finish(
                    slice(lv, 0, a)
                    @ ps
                    @ slice(lv, b, Array.length(lv.pieces)),
                  )
              ),
            );
          };
        Some(block(lv, finish));
      } else {
        switch (p) {
        | Tile(t) =>
          let put = q => finish(ListUtil.put_nth(i, q, seg));
          switch (S.module_body(p), t.children) {
          | (Some(_), [kid]) => search(Mod, kid, ps => put(brace(t, ps)))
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
  need(Missing, search(Exp, program, Fn.id));
};

let arrive = (sort, col, i: item) => {
  let same = Sort.equal(sort, i.sort);
  let shift = ps => col == i.col ? ps : Indentation.shift(col - i.col, ps);
  {
    ...i,
    sort,
    col,
    gap: [],
    above: shift(i.above),
    trail: shift(i.trail),
    body: shift(same ? i.body : convert(~sort, i.kind, i.body)),
    sep: same ? i.sep : [],
  };
};

let copy = (i: item) => {
  let body = Segment.IDs.replace(i.body);
  let id = Piece.id(need(Incomplete, List.hd(body)));
  {
    ...i,
    id,
    gap: [],
    above: Segment.IDs.replace(i.above),
    body,
    sep: Segment.IDs.replace(i.sep),
    trail: Segment.IDs.replace(i.trail),
  };
};

let target = (b, id) =>
  need(Incomplete, List.findi(b.items, ~f=(_, i) => Id.equal(i.id, id)));

let insert = (b, k, col, taken) => {
  let (left, right) = List.split_n(b.items, k);
  render(b, left @ List.map(taken, ~f=arrive(b.sort, col)) @ right);
};

let into = (b, k, i: item, taken) => {
  let rec replace = (ps: Segment.t) =>
    switch (ps) {
    | [p, ...rest] when Piece.is_secondary(p) => [p, ...replace(rest)]
    | [Tile(t) as p, ...rest] when List.for_all(rest, ~f=Piece.is_secondary) =>
      let members =
        switch (S.module_body(p), t.children) {
        | (Some(_), [kid]) => kid
        | (None, []) when empty(t) => []
        | _ => refuse(NotModule) /* aliases and signatures have no member list */
        };
      let inner = block(S.top(~root=Mod, ~ends=Read, members), Fn.id);
      let ps =
        switch (List.last(inner.items)) {
        | Some(last) =>
          insert(inner, List.length(inner.items), last.col, taken)
        | None =>
          let col = i.col + MemberLines.indent_step;
          let gap = [newline(), ...spaces(col)];
          let rows =
            List.mapi(taken, ~f=(j, x) =>
              {
                ...arrive(Mod, col, x),
                gap: j == 0 ? gap : [newline(), ...spaces(col)],
              }
            );
          render(
            {
              ...inner,
              items: rows,
              suffix: [newline(), ...spaces(i.col)],
            },
            rows,
          );
        };
      [brace(t, ps), ...rest];
    | _ => refuse(NotModule) /* only a literal can be opened */
    };
  let body =
    switch (i.body) {
    | [Tile({ children: [pat, def], _ } as t)] => [
        Piece.Tile({
          ...t,
          children: [pat, replace(def)],
        }),
      ]
    | [p, ...rest] => [p, ...replace(rest)]
    | [] => refuse(NotModule)
    };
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

let apply = (program, ids, op) =>
  try({
    let id = need(Missing, List.hd(ids));
    let b = locate(program, id);
    let selected = Id.Set.of_list(ids);
    let chose = (i: item) => Id.Set.mem(selected, i.id);
    let (taken, rest) = List.partition_tf(b.items, ~f=chose);
    if (List.length(taken) != List.length(ids)) {
      refuse(NotSiblings);
    };
    List.iter(
      taken,
      ~f=i => {
        if (Poly.equal(i.kind, Tail)) {
          refuse(Result);
        };
        if (Sort.equal(i.sort, Exp)
            && Poly.equal(i.kind, Def)
            && !List.exists(i.body, ~f=Segment.is_in_tile)) {
          refuse(Incomplete);
        };
      },
    );
    let first = List.hd_exn(taken);
    let (program, focus) =
      switch (op) {
      | Delete => (render(b, rest), Option.map(List.hd(rest), ~f=i => i.id))
      | Duplicate =>
        let copies = List.map(taken, ~f=copy);
        let (k, _) = target(b, List.last_exn(taken).id);
        let (left, right) = List.split_n(b.items, k + 1);
        (render(b, left @ copies @ right), Some(List.hd_exn(copies).id));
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
        let to_ = locate(render(b, rest), dest);
        let (k, there) = target(to_, dest);
        let out =
          switch (place) {
          | Before(_) => insert(to_, k, there.col, taken)
          | After(_) when Poly.equal(there.kind, Tail) => refuse(Result)
          | After(_) => insert(to_, k + 1, there.col, taken)
          | Into(_) => into(to_, k, there, taken)
          };
        (out, Some(first.id));
      };
    Ok({
      program,
      focus,
    });
  }) {
  | Refuse(why) => Error(why)
  };
