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

/* The sort at the current insertion point, accounting for
 * infix operators with heterogeneous child sorts (e.g. type
 * annotation ':' in patterns). This looks at the right nib
 * of the last tile to the left, which determines what sort
 * should come next - the same logic used by Segment.remold.
 * As there, a tile that no sort has a form for has no say:
 * the `rec` of `1 : ^w^ rec t -> t` is a type's. But an item
 * of a module or a signature that starts with one is an
 * expression, as it is with the missing operand written: the
 * `type` of `{ !!! type t = Int }` and of `{ ? !!! type t = Int }`. */
let sort = (~root, { siblings: (pre, _), ancestors }: t): Sort.t => {
  let rec go = (~passed, before: Segment.t): Sort.t =>
    switch (before) {
    | [Tile(t), ...before] when Segment.is_unmolded(t) =>
      go(~passed=true, before)
    | [Grout(_) | Secondary(_) | Projector(_), ...before] =>
      go(~passed, before)
    | [Tile(_), ..._]
    | [] =>
      let sort =
        switch (before) {
        | [Tile(t), ..._] => snd(Tile.nibs(t)).sort
        | _ => Ancestors.sort(root, ancestors)
        };
      switch (sort) {
      | Mod
      | Sig when passed => Exp
      | _ => sort
      };
    };
  let local = go(~passed=false, List.rev(pre));
  /* A stray expression operator in an unfinished member pattern
     (`let a\n1 +`) does not open an expression slot there. */
  switch (local, Ancestors.sort(root, ancestors)) {
  | (Exp, Mod) =>
    switch (Segment.last_unclosed(pre)) {
    | Some((_, t, _)) when Sort.equal(t.sort, Mod) =>
      snd(Tile.nibs(t)).sort
    | _ => local
    }
  | _ => local
  };
};

/* the keywords the parent still owes between the caret's level and its
   next shard. Not those of forms further out: the parent has a shard on each
   side of the caret, so what stands between them cannot be a delimiter of a form
   around it: `th` in `if (th) else 2` begins no `then` */
let owed = (ancestors: Ancestors.t): list(Token.t) =>
  switch (ancestors) {
  | [(a: Ancestor.t, _), ..._] =>
    switch (List.last(fst(a.shards)), snd(a.shards)) {
    | (Some(l), [r, ..._]) => FormLabel.between(Ancestor.label(a), l, r)
    /* an ancestor has a shard on each side of the caret */
    | (None, _)
    | (_, []) => []
    }
  | [] => []
  };

let remold = ({ siblings, ancestors }: t, root: Sort.t): t => {
  siblings:
    Siblings.remold(
      ~owed=owed(ancestors),
      siblings,
      Ancestors.sort(root, ancestors),
    ),
  ancestors,
};

/* regrout's sibling half, which the sparse path runs on a caret window
   with true boundary shapes. For an Outer caret, d chooses the side of new grout. */
let regrout_siblings =
    (
      ~caret: CaretBase.t,
      d: Direction.t,
      ~l_shape: option(Nib.Shape.t)=?,
      ~r_shape: option(Nib.Shape.t)=?,
      ~skip_clean: option(Piece.t => bool)=?,
      siblings: Siblings.t,
    )
    : Siblings.t => {
  let ((pre, s_l, trim_l), (trim_r, s_r, suf)) =
    Siblings.regrout(~l_shape?, ~r_shape?, ~skip_clean?, siblings);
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
      let g_l = Option.map(~f=snd, ListUtil.split_last_opt(gs_l));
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
        // no fitting grout present: mint one on the caret's side
        switch (d) {
        | Left =>
          let trim = add_grout(s_r, strip_grout(trim_r));
          (ws(trim_l), to_seg(trim));
        | Right =>
          let trim = add_grout(s_l, strip_grout(trim_l));
          (to_seg(trim), ws(trim_r));
        }
      };
    };
  };
  /* Inner indexes the token immediately to the right. Keep any grout
     inserted before that token to the left of the caret, even when a
     rescan has just turned the token into a delimiter. */
  switch (caret, trim_r) {
  | (Inner(_), [Grout(_) as g, ...rest]) => (
      pre @ trim_l @ [g],
      rest @ suf,
    )
  | _ => (pre @ trim_l, trim_r @ suf)
  };
};

let regrout = (~caret, d: Direction.t, { siblings, ancestors }: t): t => {
  let ancestors = Ancestors.regrout(ancestors);
  let siblings = regrout_siblings(~caret, d, siblings);
  {
    siblings,
    ancestors,
  };
};

/* The molds of all of the program, which was `was` before the edit and had them
 * (Segment.settle). */
let settle =
    (~was: Segment.t, ~settled: Segment.t=[], ~root: Sort.t, rs: t): t => {
  let (inside, ancestors) =
    List.fold_right(
      rs.ancestors,
      ~init=(Segment.settle(~was, ~settled, zip(rs), root), []),
      ~f=((a: Ancestor.t, (pre, _)), (seg, outer)) =>
      switch (ListUtil.split_n(List.length(pre), seg)) {
      | (pre, [Piece.Tile({ form, sort, children, _ }), ...suf]) =>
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
      | (_, [] | [Grout(_) | Secondary(_) | Projector(_), ..._]) =>
        failwith("Relatives.settle: settling keeps every piece")
      }
    );
  {
    siblings: ListUtil.split_n(List.length(fst(rs.siblings)), inside),
    ancestors,
  };
};

/* Segment.set_free beside the caret and beside each form around it. None if
 * there is nothing to set free. */
let set_free = (~root: Sort.t, { siblings, ancestors }: t): option(t) => {
  let freed = ref(false);
  let set_free = (~before=[], ~opened, seg, sort) => {
    let seg' = Segment.set_free(~before, ~opened, seg, sort);
    if (!phys_equal(seg, seg')) {
      freed := true;
    };
    seg';
  };
  let opened =
    List.filter_map(ancestors, ~f=((a: Ancestor.t, _)) =>
      List.mem(fst(a.shards), 0, ~equal=Int.equal) ? Some(a.id) : None
    );
  let has_headless = (seg: Segment.t): bool =>
    List.exists(
      seg,
      ~f=
        fun
        | Piece.Tile(t) => !Tile.has_end(Left, t)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => false,
    );
  let beside = ((pre, suf): Siblings.t, ancestors): Siblings.t => {
    let pre' =
      has_headless(pre)
        ? set_free(~opened, pre, Ancestors.sort(root, ancestors)) : pre;
    let suf' =
      if (has_headless(suf)) {
        let was_opened =
          List.filter_map(Segment.incomplete_tiles(pre), ~f=(t: Tile.t) =>
            Tile.has_end(Left, t) ? Some(t.id) : None
          );
        set_free(
          ~before=pre,
          ~opened=was_opened @ opened,
          suf,
          sort(
            ~root,
            {
              siblings: (pre, suf),
              ancestors,
            },
          ),
        );
      } else {
        suf;
      };
    (pre', suf');
  };
  let rec around = (ancestors: Ancestors.t): Ancestors.t =>
    switch (ancestors) {
    | [] => []
    | [(a, sibs), ...outer] => [
        (a, beside(sibs, outer)),
        ...around(outer),
      ]
    };
  let rs = {
    siblings: beside(siblings, ancestors),
    ancestors: around(ancestors),
  };
  freed^ ? Some(rs) : None;
};

/* Move the shards of `a` that stand among the text inside it, and what is
 * beyond them, into `a`. None if there are none. */
let absorb =
    (a: Ancestor.t, sibs: Siblings.t): option((Ancestor.t, Siblings.t)) =>
  /* A complete parent has no shard among its children. Avoid
     splitting both sibling lists on every move within it. */
  if (Tile.is_complete(Ancestor.zip([], a))) {
    None;
  } else {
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
