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
 * the `rec` of `1 : ^w^ rec t -> t` is a type's. */
let sort = (~root, { siblings: (pre, _), ancestors }: t): Sort.t =>
  List.rev(pre)
  |> List.find_map(~f=p =>
       Piece.is_tile(p)
       |> Option.filter(~f=t => !Segment.is_unmolded(t))
       |> Option.map(~f=t => snd(Tile.nibs(t)).sort)
     )
  |> Option.value_or_thunk(~default=() => Ancestors.sort(root, ancestors));

let remold = ({ siblings, ancestors }: t, root: Sort.t): t => {
  siblings: Siblings.remold(siblings, Ancestors.sort(root, ancestors)),
  ancestors,
};

/* Remold what lies around the ancestors that changed since `was`: those that
 * a delimiter completed around the caret, or added to. The text beside such an
 * ancestor was molded as the unfinished form's child: typing `let ` before
 * `x = 1; x` in `{ x = 1; x }` reads `1; x` as a pattern until the `=` is found
 * to be the `let`'s. Outermost first, as an ancestor's mold gives what is
 * inside it its sort. What is outside the outermost change stays, and so does
 * what stood before that already, since text is molded from left to right. */
let remold_ancestors = (~was: t, { siblings, ancestors }: t, root: Sort.t): t => {
  let before_caret = fst(was.siblings);
  /* `before` is what stood in the generation's place */
  let remold_generation =
      (
        ~before: Segment.t,
        (a, (pre, suf)): Ancestors.generation,
        outer: Ancestors.t,
      )
      : Ancestors.generation => {
    let settled =
      List.zip_with_remainder(pre, before)
      |> fst
      |> List.take_while(~f=((p, q)) => phys_equal(p, q))
      |> List.map(~f=fst);
    let changed = List.drop(pre, List.length(settled));
    let (changed, rest) =
      Segment.remold_after(
        settled,
        changed @ [Piece.Tile(Ancestor.zip(Segment.empty, a)), ...suf],
        Ancestors.sort(root, outer),
      )
      |> ListUtil.split_n(List.length(changed));
    switch (rest) {
    | [Tile({ form, sort, children, _ }), ...suf] =>
      let (left, right) =
        ListUtil.split_n(List.length(fst(a.children)), children);
      (
        {
          ...a,
          form,
          sort,
          children:
            (left, List.drop(right, 1))
            |> Tuple2.map(~f=Segment.inner_regrout),
        },
        (settled @ changed, suf),
      );
    | []
    | [Grout(_) | Secondary(_) | Projector(_), ..._] =>
      failwith("remold_ancestors: remolding keeps every piece")
    };
  };
  let same = List.equal(phys_equal);
  let rec go = (~was: Ancestors.t, ~outer, ancestors: Ancestors.t) =>
    switch (was, ancestors) {
    | (_, []) => outer
    | (
        [(b, (pre_b, suf_b)), ...was],
        [(a, (pre, suf)) as gen, ...inner],
      )
        when Id.equal(a.id, b.id) && Poly.equal(a.shards, b.shards) =>
      let gen =
        same(pre, pre_b) && same(suf, suf_b)
          ? gen : remold_generation(~before=pre_b, gen, outer);
      let outer = [gen, ...outer];
      Mold.equal(Ancestor.mold(fst(gen)), Ancestor.mold(b))
        ? go(~was, ~outer, inner) : inside_changed(~outer, inner);
    | (_, [gen, ...inner]) =>
      let before =
        switch (was) {
        | [(_, (pre, _)), ..._] => pre
        | [] => before_caret
        };
      let gen = remold_generation(~before, gen, outer);
      inside_changed(~outer=[gen, ...outer], inner);
    }
  /* What stands there stood somewhere else, or has another sort now */
  and inside_changed = (~outer, ancestors) =>
    switch (ancestors) {
    | [] => outer
    | [gen, ...inner] =>
      let gen = remold_generation(~before=[], gen, outer);
      inside_changed(~outer=[gen, ...outer], inner);
    };
  {
    siblings,
    ancestors:
      go(~was=List.rev(was.ancestors), ~outer=[], List.rev(ancestors)),
  };
};

let regrout = (d: Direction.t, { siblings, ancestors }: t): t => {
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
    (pre @ trim_l, trim_r @ suf);
  };
  {
    siblings,
    ancestors,
  };
};

/* Mold and grout everything that changed since `was`, which was settled itself.
 * For who makes ancestors other than by `reassemble`. */
let settle = (~was: t, ~root, d: Direction.t, rs: t): t =>
  remold_ancestors(~was, rs, root) |> remold(_, root) |> regrout(d);

/* The children of `a`, with the sorts they are molded at. */
let known_children = (a: Ancestor.t) =>
  Tuple2.map2(a.shards, a.children, ~f=(shards, children) =>
    Segment.with_known_sorts({
      id: a.id,
      form: a.form,
      sort: a.sort,
      shards,
      children,
    })
  );

/* `a`, just put together, with `children` molded for their places in it
 * (Segment.settle_children). */
let settle_ancestor =
    (~since: Segment.since, a: Ancestor.t, (kids_l, kids_r)): Ancestor.t => {
  let settle = Segment.settle_children(~since, Ancestor.mold(a));
  let (shards_l, shards_r) = a.shards;
  {
    ...a,
    children: (settle(shards_l, kids_l), settle(shards_r, kids_r)),
  };
};

/* Move the shards of `a` that stand among the text inside it, and what is
 * beyond them, into `a`. None if there are none. What `a` and those shards
 * have in them already is settled; the text between them is not. */
let absorb =
    (~since: Segment.since, a: Ancestor.t, sibs: Siblings.t)
    : option((Ancestor.t, Siblings.t)) => {
  /* Each child with the sort it is molded at, if it has been settled */
  let known = Segment.with_known_sorts;
  let flatten_match =
    Aba.fold_right(
      (t: Tile.t, kid, (shards, kids)) =>
        Aba.mk(t.shards @ shards, known(t) @ [(kid, None), ...kids]),
      (t: Tile.t) => Aba.mk(t.shards, known(t)),
    );
  let (match_l, match_r) =
    sibs |> Siblings.split_by_matching(a.id) |> Tuple2.map(~f=Aba.trim);
  let (shards_l, shards_r) = a.shards;
  let (kids_l, kids_r) = known_children(a);
  let (shards_l, kids_l, l) =
    switch (match_l) {
    | None => (shards_l, kids_l, fst(sibs))
    | Some((outer_l, match_l, inner_l)) =>
      let (shards, kids) = flatten_match(match_l);
      (shards_l @ shards, kids_l @ [(outer_l, None), ...kids], inner_l);
    };
  let (shards_r, kids_r, r) =
    switch (match_r) {
    | None => (shards_r, kids_r, snd(sibs))
    | Some((inner_r, match_r, outer_r)) =>
      let (shards, kids) = flatten_match(match_r);
      (shards @ shards_r, kids @ [(outer_r, None), ...kids_r], inner_r);
    };
  switch (match_l, match_r) {
  | (None, None) => None
  | (Some(_), _)
  | (_, Some(_)) =>
    Some((
      settle_ancestor(
        ~since,
        {
          ...a,
          shards: (shards_l, shards_r),
        },
        (kids_l, kids_r),
      ),
      (l, r),
    ))
  };
};

let reassemble_parent = (~since, rs: t): t =>
  switch (rs.ancestors) {
  | [] => rs
  | [(a, sibs), ...ancs] =>
    switch (absorb(~since, a, rs.siblings)) {
    | None => rs
    | Some((a, siblings)) => {
        siblings,
        ancestors: [(a, sibs), ...ancs],
      }
    }
  };

let reassemble_siblings = (~since, rs: t) => {
  ...rs,
  siblings: Siblings.reassemble(~since, rs.siblings),
};

/* What happened to the code before its parts are put together. */
type edit =
  /* Nothing: the caret moved, or a selection grew. */
  | Same_code
  /* It was `was`, which was settled. */
  | Edited({
      was: t,
      root: Sort.t,
    });

/* Put together what belongs together around the caret. The one way to do so,
 * for a move as for an edit, and an edit cannot leave out what the code was:
 * any can take forms apart, or let others come together, and what is beside
 * and inside them has other molds then. The `->` of `let 1 typfun a in = t -> a`
 * is the `typfun`'s once the `in` is gone. Only the siblings stay as they are
 * molded; more may be put beside the caret before the caller settles them. */
let reassemble = (~edit: edit, rs: t): t => {
  let since: Segment.since =
    switch (edit) {
    | Same_code => Same_code
    | Edited({ was, _ }) => Edited(Siblings.zip(was.siblings))
    };
  let rec go = (rs: t): t =>
    switch (Segment.incomplete_tiles(snd(rs.siblings))) {
    | [] => rs
    | [t, ..._] =>
      switch (
        rs.siblings
        |> Siblings.split_by_matching(t.id)
        |> Tuple2.map(~f=Aba.trim)
      ) {
      | (_, None) => failwith("impossible")
      | (None, Some((inner_r, match_r, outer_r))) =>
        let { siblings: (pre, suf), ancestors } =
          go({
            ...rs,
            siblings: (fst(rs.siblings), outer_r),
          });
        let t = Tile.reassemble(match_r);
        let suf = Segment.concat([inner_r, [Tile.to_piece(t), ...suf]]);
        {
          siblings: (pre, suf),
          ancestors,
        };
      | (
          Some((outer_l, match_l, inner_l)),
          Some((inner_r, match_r, outer_r)),
        ) =>
        let rs =
          go({
            ...rs,
            siblings: (outer_l, outer_r),
          });
        /* Both sides are put together already. Only if their shards were
           remolded apart can the right side have other sorts inside it. */
        let a = Ancestor.reassemble(match_l, match_r);
        let known = match =>
          Segment.with_known_sorts(Tile.reassemble(match));
        let a =
          settle_ancestor(~since, a, (known(match_l), known(match_r)));
        let ancestors = [(a, rs.siblings), ...rs.ancestors];
        let siblings = (inner_l, inner_r);
        {
          ancestors,
          siblings,
        };
      }
    };
  let put =
    rs |> reassemble_siblings(~since) |> reassemble_parent(~since) |> go;
  switch (edit) {
  | Same_code => put
  | Edited({ was, _ }) when phys_equal(was.ancestors, put.ancestors) => put
  | Edited({ was, root }) => remold_ancestors(~was, put, root)
  };
};
