open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  siblings: Siblings.t,
  ancestors: Ancestors.t,
};

let push = (d: Direction.t, p: Piece.t, rs: t): t => {
  ...rs,
  siblings: Siblings.push(d, p, rs.siblings),
};

let prepend = (d: Direction.t, seg: Segment.t, rs: t): t => {
  let siblings = Siblings.prepend(d, seg, rs.siblings);
  {
    ...rs,
    siblings,
  };
};

let pop = (d: Direction.t, rs: t): option((Piece.t, t)) =>
  switch (Siblings.pop(d, rs.siblings)) {
  | Some((p, siblings)) =>
    Some((
      p,
      {
        ...rs,
        siblings,
      },
    ))
  | None =>
    switch (rs.ancestors) {
    | [] => None
    | [(ancestor, siblings), ...ancestors] =>
      open OptUtil.Syntax;
      let siblings' = Ancestor.disassemble(ancestor);
      let+ (p, siblings) =
        Siblings.(pop(d, concat([rs.siblings, siblings', siblings])));
      (
        p,
        {
          siblings,
          ancestors,
        },
      );
    }
  };

let zip = (~sel=Segment.empty, { siblings, ancestors }: t) =>
  Ancestors.zip(Siblings.zip(~sel, siblings), ancestors);

let local_missing_shards = ({ siblings, ancestors }: t): list(Tile.t) => {
  Siblings.local_missing_shards(siblings)
  @ Ancestors.local_missing_shards(ancestors);
};

let parent =
    (~sel=Segment.empty, { siblings: (l_sibs, r_sibs), ancestors }: t)
    : option(Piece.t) =>
  ancestors
  |> Ancestors.parent
  |> Option.map(~f=p => Base.Tile(Ancestor.zip(l_sibs @ sel @ r_sibs, p)));

/* The sort at the current insertion point */
let sort =
    (~root, ~skip_labels=false, { siblings: (pre, _), ancestors }: t)
    : Sort.t =>
  Segment.sort_after(
    ~skip_labels,
    Ancestors.sort(root, ancestors),
    List.rev(pre),
  );

/* Sort governing token boundaries: inside a derivation, a stray expression
 * operator like `/` does not leave the derivation's token rules (as in
 * `Segment.remold_template`). When `text` contains no derivation-only
 * operator, token cutting is identical in every sort, so return `Sort.Exp`
 * without walking `pre`. */
let token_sort = (~root, ~text=?, r: t): Sort.t =>
  switch (text) {
  | Some(text) when !Form.has_drv_only_operator(text) => Sort.Exp
  | _ =>
    let enclosing = Ancestors.sort(root, r.ancestors);
    if (Sort.is_drv(enclosing)) {
      enclosing;
    } else {
      let s = sort(~root, r);
      if (Sort.is_drv(s)) {
        s;
      } else {
        switch (Segment.last_unclosed(fst(r.siblings))) {
        | Some((_, t, _)) when Sort.is_drv(snd(Tile.nibs(t)).sort) =>
          snd(Tile.nibs(t)).sort
        | Some(_)
        | None => s
        };
      };
    };
  };

let remold = ({ siblings, ancestors }: t, root: Sort.t): t => {
  siblings: Siblings.remold(siblings, Ancestors.sort(root, ancestors)),
  ancestors,
};

let regrout = (~grout_id=?, d: Direction.t, { siblings, ancestors }: t): t => {
  /* Direction is side of grout caret will end up on */

  let ancestors = Ancestors.regrout(ancestors);
  let siblings = {
    let ((pre, s_l, trim_l), (trim_r, s_r, suf)) =
      Siblings.regrout(siblings);
    let (trim_l, trim_r) = {
      open Segment.Trim;
      let ((_, gs_l), (_, gs_r)) = (trim_l, trim_r);
      let (seg_l, seg_r) = (to_seg(trim_l), to_seg(trim_r));
      /* Same junction principle as Trim.regrout, straddling the caret:
       * if the neighboring shapes fit each other no grout belongs here,
       * else exactly one grout of the complementary shape does. Judging
       * kept grout against BOTH shapes matters because remold can change
       * a neighbor out from under a previously-fitting grout (#2446:
       * completing `use _ in` remolds a following infix `-` to prefix,
       * whose convex nib no longer admits the convex grout). */
      if (Nib.Shape.fits(s_l, s_r)) {
        switch (gs_l, gs_r) {
        | ([], []) => (seg_l, seg_r)
        | _ => (ws(trim_l), ws(trim_r))
        };
      } else {
        /* s_l and s_r are same-class here, so a grout fitting one fits
         * both, and at most one shape of grout fits. */
        let fits = g => Grout.fits_shape(g, s_l);
        let g_l = Option.map(ListUtil.split_last_opt(gs_l), ~f=snd);
        let g_r = List.hd(gs_r);
        switch (g_l, g_r) {
        | (Some(gl), Some(gr)) when fits(gl) && fits(gr) =>
          // note: assumes single grout invariant in un-caret-interrupted trim
          switch (d) {
          | Left => (ws(trim_l), seg_r)
          | Right => (seg_l, ws(trim_r))
          }
        | (Some(gl), _) when fits(gl) => (seg_l, ws(trim_r))
        | (_, Some(gr)) when fits(gr) => (ws(trim_l), seg_r)
        | _ =>
          /* A hole inheriting the deleted piece's id takes its place at
             the caret. Other new holes precede their run of whitespace. */
          let hole = Piece.Grout(Grout.mk_fits_shape(~id=?grout_id, s_l));
          switch (d, grout_id) {
          | (Left, _) => (ws(trim_l), [hole, ...ws(trim_r)])
          | (Right, Some(_)) => (ws(trim_l) @ [hole], ws(trim_r))
          | (Right, None) => ([hole, ...ws(trim_l)], ws(trim_r))
          };
        };
      };
    };
    (pre @ trim_l, trim_r @ suf);
  };
  {
    siblings,
    ancestors,
  };
};

/* Segment.set_free beside the caret and beside each form around it. None if
 * there is nothing to set free. */
let set_free = (~root: Sort.t, { siblings, ancestors }: t): option(t) => {
  let freed = ref(false);
  let set_free = (~opened, seg, sort) => {
    let seg' = Segment.set_free(~opened, seg, sort);
    if (!phys_equal(seg, seg')) {
      freed := true;
    };
    seg';
  };
  let opened =
    List.filter_map(ancestors, ~f=((a: Ancestor.t, _)) =>
      List.mem(fst(a.shards), 0, ~equal=Int.equal) ? Some(a.id) : None
    );
  let beside = ((pre, suf): Siblings.t, ancestors, right): Siblings.t => {
    let was_opened =
      List.filter_map(Segment.incomplete_tiles(pre), ~f=(t: Tile.t) =>
        Tile.has_end(Left, t) ? Some(t.id) : None
      );
    (
      set_free(~opened, pre, Ancestors.sort(root, ancestors)),
      set_free(~opened=was_opened @ opened, suf, right),
    );
  };
  let rec around = (ancestors: Ancestors.t): Ancestors.t =>
    switch (ancestors) {
    | [] => []
    | [(a, sibs), ...outer] => [
        (a, beside(sibs, outer, snd(Ancestor.nibs(a)).sort)),
        ...around(outer),
      ]
    };
  let right =
    sort(
      ~root,
      ~skip_labels=true,
      {
        siblings,
        ancestors,
      },
    );
  let rs = {
    siblings: beside(siblings, ancestors, right),
    ancestors: around(ancestors),
  };
  freed^ ? Some(rs) : None;
};

/* Move the shards of `a` that stand among the text inside it, and what is
 * beyond them, into `a`. None if there are none. */
let absorb =
    (a: Ancestor.t, sibs: Siblings.t): option((Ancestor.t, Siblings.t)) => {
  let flatten_match =
    Aba.fold_right(
      (t: Tile.t, kid, (shards, kids)) =>
        Aba.mk(t.shards @ shards, t.children @ [kid, ...kids]),
      (t: Tile.t) => Aba.mk(t.shards, t.children),
    );
  let (match_l, match_r) =
    sibs |> Siblings.split_by_matching(a.id) |> Tuple2.map(~f=Aba.trim);
  let (shards_l, shards_r) = a.shards;
  let (kids_l, kids_r) = a.children;
  let (shards_l, kids_l, l) =
    switch (match_l) {
    | None => (shards_l, kids_l, fst(sibs))
    | Some((outer_l, match_l, inner_l)) =>
      let (shards, kids) = flatten_match(match_l);
      (shards_l @ shards, kids_l @ [outer_l, ...kids], inner_l);
    };
  let (shards_r, kids_r, r) =
    switch (match_r) {
    | None => (shards_r, kids_r, snd(sibs))
    | Some((inner_r, match_r, outer_r)) =>
      let (shards, kids) = flatten_match(match_r);
      (shards @ shards_r, kids @ [outer_r, ...kids_r], inner_r);
    };
  switch (match_l, match_r) {
  | (None, None) => None
  | (Some(_), _)
  | (_, Some(_)) =>
    Some((
      {
        ...a,
        shards: (shards_l, shards_r),
        children: (kids_l, kids_r),
      },
      (l, r),
    ))
  };
};

let reassemble_parent = (rs: t): t =>
  switch (rs.ancestors) {
  | [] => rs
  | [(a, sibs), ...ancs] =>
    switch (absorb(a, rs.siblings)) {
    | None => rs
    | Some((a, siblings)) => {
        siblings,
        ancestors: [(a, sibs), ...ancs],
      }
    }
  };

/* Put together what belongs together around the caret. No molds or holes change:
 * after a move none has to, and what an edit changes is settled as the action
 * ends (Settle). */
let reassemble = (rs: t): t => {
  /* Each side is put together by now: what is left is a form with parts on
   * both sides, which is around the caret. */
  let around_caret = ((l, r): Siblings.t): option(Tile.t) =>
    switch (Segment.incomplete_tiles(r)) {
    /* Mostly so, and the left side can be the whole program. */
    | [] => None
    | [_, ..._] as on_right =>
      let on_left =
        Segment.incomplete_tiles(l)
        |> List.map(~f=(t: Tile.t) => t.id)
        |> Id.Set.of_list;
      List.find(on_right, ~f=t => Id.Set.mem(on_left, t.id));
    };
  let rec go = (rs: t): t =>
    switch (around_caret(rs.siblings)) {
    | None => rs
    | Some(t) =>
      switch (
        rs.siblings
        |> Siblings.split_by_matching(t.id)
        |> Tuple2.map(~f=Aba.trim)
      ) {
      | (None, _)
      | (_, None) => failwith("impossible")
      | (
          Some((outer_l, match_l, inner_l)),
          Some((inner_r, match_r, outer_r)),
        ) =>
        let rs =
          go({
            ...rs,
            siblings: (outer_l, outer_r),
          });
        let a = Ancestor.reassemble(match_l, match_r);
        {
          ancestors: [(a, rs.siblings), ...rs.ancestors],
          siblings: (inner_l, inner_r),
        };
      }
    };
  {
    ...rs,
    siblings: Siblings.reassemble(rs.siblings),
  }
  |> reassemble_parent
  |> go;
};

let tokens_before = ({ siblings: (pre, _), ancestors }: t): int =>
  List.sum((module Int), ancestors, ~f=((a: Ancestor.t, (pre, _))) =>
    Segment.count_tokens(pre)
    + List.length(fst(a.shards))
    + List.sum((module Int), fst(a.children), ~f=Segment.count_tokens)
  )
  + Segment.count_tokens(pre);

/* The molds of all of the program, which was `was` before the edit and had them
 * (Segment.settle). */
let settle =
    (
      ~is_probed: Id.t => bool=_ => false,
      ~was: Segment.t,
      ~settled: Segment.t=[],
      ~root: Sort.t,
      rs: t,
    )
    : t => {
  let (settled, read_again) =
    Segment.settle_reading(~is_probed, ~was, ~settled, zip(rs), root);
  if (read_again) {
    /* Forms around the caret can be others. */
    let siblings = Segment.split_tokens(tokens_before(rs), settled);
    reassemble({
      siblings,
      ancestors: [],
    });
  } else {
    let split_at_ancestor = (pre_len: int, id: Id.t, seg: Segment.t) =>
      switch (ListUtil.split_n(pre_len, seg)) {
      | (pre, [Piece.Tile(t), ...suf]) when Id.equal(t.id, id) => (
          pre,
          t,
          suf,
        )
      | (
          _,
          [] | [Piece.Tile(_) | Grout(_) | Secondary(_) | Projector(_), ..._],
        ) =>
        switch (List.split_while(seg, ~f=p => !Id.equal(Piece.id(p), id))) {
        | (pre, [Piece.Tile(t), ...suf]) => (pre, t, suf)
        | (_, [] | [Grout(_) | Secondary(_) | Projector(_), ..._]) =>
          failwith("Relatives.settle: settling keeps every piece")
        }
      };
    let (inside, ancestors) =
      List.fold_right(
        rs.ancestors,
        ~init=(settled, []),
        ~f=((a: Ancestor.t, (pre, _)), (seg, outer)) => {
          let (pre, { form, sort, children, _ }: Tile.t, suf) =
            split_at_ancestor(List.length(pre), a.id, seg);
          let (kids_l, kids) =
            ListUtil.split_n(List.length(fst(a.children)), children);
          let (inside, kids_r) = ListUtil.split_first(kids);
          let a = {
            ...a,
            form,
            sort,
            children: (kids_l, kids_r),
          };
          (inside, [(a, (pre, suf)), ...outer]);
        },
      );
    let siblings = {
      let (l, r) = rs.siblings;
      if (List.length(inside) == List.length(l) + List.length(r)) {
        ListUtil.split_n(List.length(l), inside);
      } else {
        let rec split = (acc, l, seg) =>
          switch (l, seg) {
          | ([], _) => (List.rev(acc), seg)
          | ([p, ...l'], [q, ...seg'])
              when
                Id.equal(Piece.id(p), Piece.id(q))
                && Segment.byte_length(p) == Segment.byte_length(q) =>
            split([q, ...acc], l', seg')
          | ([p, ...l'], seg) =>
            let rec drain = (need, acc, l, seg) =>
              switch (l, seg) {
              | (_, _) when need == 0 => split(acc, l, seg)
              | (_, [q, ...seg']) when need > 0 =>
                drain(need - Segment.byte_length(q), [q, ...acc], l, seg')
              | ([p, ...l'], seg) when need < 0 =>
                drain(need + Segment.byte_length(p), acc, l', seg)
              | (_, [])
              | ([], _) => (List.rev(acc), seg)
              | ([_, ..._], [_, ..._]) => (List.rev(acc), seg)
              };
            drain(Segment.byte_length(p), acc, l', seg);
          };
        split([], l, inside);
      };
    };
    {
      siblings,
      ancestors,
    };
  };
};
