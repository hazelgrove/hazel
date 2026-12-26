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

/* Walk a segment in direction [d], looking for the first Splice piece
 * (in document order along [d]) for which [pred] returns true. Recurses
 * into Tile children, but does NOT recurse into nested Projector pieces.
 *
 * If found, returns:
 *   - [ancs]: ancestor frames to push onto the stack (innermost first),
 *     consisting of one Splice frame plus zero or more Tile frames
 *     describing the path from the outermost containing piece in [seg]
 *     down to the matched splice. The OUTERMOST frame's gen_sibs is
 *     stubbed to (Segment.empty, Segment.empty); the caller is expected
 *     to use the returned [outer_left]/[outer_right] for the surrounding
 *     Projector ancestor's [before]/[after] fields.
 *   - [splice_sibs]: siblings to seed inside the splice, with the caret
 *     at the entry edge for direction [d] (left edge for Right, right
 *     edge for Left).
 *   - [splice]: the matched splice piece.
 *   - [outer_left]/[outer_right]: pieces in [seg] adjacent to the
 *     outermost descent piece (in natural left-to-right order).
 *
 * Stateful predicates are supported: [pred] is invoked on splices in
 * document order along [d], including for splices that don't end up
 * being chosen (e.g. ones inside tile children we end up not descending
 * through because no match was found). */
let rec find_splice_descent_when =
        (
          ~sort: Sort.t=Sort.Any,
          d: Direction.t,
          pred: Base.splice => bool,
          seg: Segment.t,
        )
        : option(
            (Ancestors.t, Siblings.t, Base.splice, Segment.t, Segment.t),
          ) => {
  let pieces_in_d_order =
    switch (d) {
    | Right => seg
    | Left => List.rev(seg)
    };
  let split_at_current = (acc: list(Piece.t), rest: list(Piece.t)) =>
    /* [acc] holds pieces visited so far in scan order (newest first);
     * [rest] holds the remaining pieces in scan order. Compute the
     * (left, right) partition in seg's natural order. */
    switch (d) {
    | Right => (List.rev(acc), rest)
    | Left => (List.rev(rest), acc)
    };
  let splice_inner_sibs = (s: Base.splice): Siblings.t =>
    switch (d) {
    | Right => (Segment.empty, s.content)
    | Left => (s.content, Segment.empty)
    };
  let rec scan = (acc: list(Piece.t), rest: list(Piece.t)) =>
    switch (rest) {
    | [] => None
    | [Base.Splice(s) as p, ...rest_pieces] =>
      if (pred(s)) {
        let (before, after) = split_at_current(acc, rest_pieces);
        /* A splice reached through a tile has that tile's child sort. One
           directly in a projector's syntax has none from outside -- a
           livelit use showing its syntax holds all of it as one such
           splice -- so it takes its content's: as Any, `^a()` then a
           digit remolded `(` as a new operand and grouted it apart from
           `^a`, which no longer named a use (#2631). */
        let sort =
          switch (sort) {
          | Sort.Any =>
            switch (Segment.sort_of(Segment.skel(s.content), s.content)) {
            | sort => sort
            | exception _ => Sort.Any
            }
          | sort => sort
          };
        let splice_anc: Ancestor.splice_anc = {
          id: s.id,
          sort,
        };
        let ancs = [
          (Ancestor.Splice(splice_anc), (Segment.empty, Segment.empty)),
        ];
        Some((ancs, splice_inner_sibs(s), s, before, after));
      } else {
        /* The splice sought may be nested in this one: a livelit's cell,
           when the livelit shows its syntax and the whole use is one
           splice. Descend as into a tile's child, with this splice as a
           frame of its own; without it, a click in such a cell found no
           way in, and the cell ignored the keyboard. */
        switch (find_splice_descent_when(d, pred, s.content)) {
        | Some((sub_ancs, sub_sibs, sub_splice, inner_l, inner_r)) =>
          let (before, after) = split_at_current(acc, rest_pieces);
          let sub_ancs_fixed =
            switch (List.rev(sub_ancs)) {
            | [] => sub_ancs
            | [(outermost_anc, _), ...rest_rev] =>
              List.rev([(outermost_anc, (inner_l, inner_r)), ...rest_rev])
            };
          let sort =
            switch (sort) {
            | Sort.Any =>
              switch (Segment.sort_of(Segment.skel(s.content), s.content)) {
              | sort => sort
              | exception _ => Sort.Any
              }
            | sort => sort
            };
          let outer_frame = (
            Ancestor.Splice({
              id: s.id,
              sort,
            }),
            (Segment.empty, Segment.empty),
          );
          Some((
            sub_ancs_fixed @ [outer_frame],
            sub_sibs,
            sub_splice,
            before,
            after,
          ));
        | None => scan([p, ...acc], rest_pieces)
        };
      }
    | [Base.Tile(t) as p, ...rest_pieces] =>
      let n_kids = List.length(t.children);
      let kid_indices =
        switch (d) {
        | Right => List.range(0, n_kids)
        | Left => List.rev(List.range(0, n_kids))
        };
      let rec try_kids = idx_list =>
        switch (idx_list) {
        | [] => None
        | [i, ...rest_idx] =>
          let child = List.nth_exn(t.children, i);
          let child_sort =
            i < List.length(Tile.mold(t).in_)
              ? List.nth_exn(Tile.mold(t).in_, i) : Sort.Any;
          switch (find_splice_descent_when(~sort=child_sort, d, pred, child)) {
          | None => try_kids(rest_idx)
          | Some((sub_ancs, sub_sibs, sub_splice, child_l, child_r)) =>
            let (shards_l, shards_r) = ListUtil.split_n(i + 1, t.shards);
            let (kids_l, kids_after_active) =
              ListUtil.split_n(i, t.children);
            let kids_r =
              switch (kids_after_active) {
              | [] => []
              | [_active, ...rest_kids] => rest_kids
              };
            let tile_anc: Ancestor.tile_anc = {
              id: t.id,
              form: t.form,
              sort: t.sort,
              shards: (shards_l, shards_r),
              children: (kids_l, kids_r),
            };
            let (before, after) = split_at_current(acc, rest_pieces);
            /* Promote the recursive call's outermost frame to an
             * "interior" frame: assign it the proper gen_sibs (the
             * pieces in this tile's active child segment around the
             * descent path). Then add this tile's frame on top of it,
             * with stubbed gen_sibs of (empty, empty); our caller will
             * fix our outermost frame's gen_sibs in turn. */
            let sub_ancs_fixed =
              switch (List.rev(sub_ancs)) {
              | [] => sub_ancs
              | [(outermost_anc, _), ...rest_rev] =>
                List.rev([(outermost_anc, (child_l, child_r)), ...rest_rev])
              };
            let tile_frame = (
              Ancestor.Tile(tile_anc),
              (Segment.empty, Segment.empty),
            );
            let ancs = sub_ancs_fixed @ [tile_frame];
            Some((ancs, sub_sibs, sub_splice, before, after));
          };
        };
      switch (try_kids(kid_indices)) {
      | Some(_) as r => r
      | None => scan([p, ...acc], rest_pieces)
      };
    | [p, ...rest_pieces] => scan([p, ...acc], rest_pieces)
    };
  scan([], pieces_in_d_order);
};

/* Enter a projector from outside: pushes a Projector frame plus zero or
 * more Tile frames plus a Splice frame onto the ancestors stack, and
 * seeds the caret inside the leftmost splice (if moving right) or
 * rightmost splice (if moving left). Splices nested arbitrarily deep
 * inside tile children of [pr.syntax] are supported. Returns None if
 * the projector has no splices — in that case the caller should fall
 * back to treating the projector as an ordinary piece.
 *
 * [pred] restricts which splice to land in (e.g. entering a specific
 * splice by id); by default the first splice in direction [d]. */
let enter_projector =
    (
      ~pred: Base.splice => bool=_ => true,
      d: Direction.t,
      pr: Base.projector,
      outer_sibs: Siblings.t,
      ancestors: Ancestors.t,
    )
    : option(t) =>
  switch (find_splice_descent_when(d, pred, pr.syntax)) {
  | None => None
  | Some((descent_ancs, splice_sibs, _splice, outer_left, outer_right)) =>
    let proj_anc: Ancestor.proj_anc = {
      id: pr.id,
      kind: pr.kind,
      model: pr.model,
      before: outer_left,
      after: outer_right,
    };
    Some({
      siblings: splice_sibs,
      ancestors:
        descent_ancs
        @ [(Ancestor.Projector(proj_anc), outer_sibs), ...ancestors],
    });
  };

let exit_splice = (d: Direction.t, rs: t): option(t) => {
  switch (rs.ancestors) {
  | [(Ancestor.Splice(sp), splice_gen_sibs), ...rest_ancs] =>
    let zipped_splice =
      Piece.mk_splice(~id=sp.id, fst(rs.siblings) @ snd(rs.siblings));
    let splice_active_seg =
      fst(splice_gen_sibs) @ [zipped_splice, ...snd(splice_gen_sibs)];
    let rec walk_to_projector = (active_seg: Segment.t, ancs: Ancestors.t) =>
      switch (ancs) {
      | [(Ancestor.Tile(tile_anc), tile_gen_sibs), ...rest] =>
        let zipped_tile = Ancestor.zip(active_seg, Ancestor.Tile(tile_anc));
        let new_seg =
          fst(tile_gen_sibs) @ [zipped_tile, ...snd(tile_gen_sibs)];
        walk_to_projector(new_seg, rest);
      /* A splice the exited one is nested in -- a livelit showing its
         syntax holds its cells inside one -- is closed around them on the
         way up, as find_splice_descent_when opened it. */
      | [(Ancestor.Splice(outer), outer_gen_sibs), ...rest] =>
        let zipped = Piece.mk_splice(~id=outer.id, active_seg);
        let new_seg =
          fst(outer_gen_sibs) @ [zipped, ...snd(outer_gen_sibs)];
        walk_to_projector(new_seg, rest);
      | [(Ancestor.Projector(pr_anc), outer_sibs), ...rest] =>
        Some((active_seg, pr_anc, outer_sibs, rest))
      | _ => None
      };
    switch (walk_to_projector(splice_active_seg, rest_ancs)) {
    | None => None
    | Some((pr_active_subtree, pr_anc, outer_sibs, after_proj)) =>
      let pr_full_syntax = pr_anc.before @ pr_active_subtree @ pr_anc.after;
      let passed = ref(false);
      let pred = (s: Base.splice) =>
        if (passed^) {
          true;
        } else if (Id.equal(s.id, sp.id)) {
          passed := true;
          false;
        } else {
          false;
        };
      switch (find_splice_descent_when(d, pred, pr_full_syntax)) {
      | Some((descent_ancs, splice_sibs, _next, outer_l, outer_r)) =>
        let new_pr_anc: Ancestor.proj_anc = {
          ...pr_anc,
          before: outer_l,
          after: outer_r,
        };
        Some({
          siblings: splice_sibs,
          ancestors:
            descent_ancs
            @ [(Ancestor.Projector(new_pr_anc), outer_sibs), ...after_proj],
        });
      | None =>
        let projector_piece =
          Base.Projector(
            ProjectorCore.mk(
              ~id=pr_anc.id,
              pr_anc.kind,
              pr_full_syntax,
              pr_anc.model,
            ),
          );
        Some({
          siblings:
            Siblings.push(Direction.toggle(d), projector_piece, outer_sibs),
          ancestors: after_proj,
        });
      };
    };
  | _ => None
  };
};

/* A piece in direction [d]: a sibling, or else a shard of the tile around
 * the caret, whose frame is taken apart. The border of a splice or a
 * projector is never crossed here: Move enters and leaves them on purpose. */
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
    | []
    | [(Ancestor.Splice(_) | Ancestor.Projector(_), _), ..._] => None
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
  /* A splice's content is a program of its own, which has no parent. */
  switch (Ancestors.parent(ancestors)) {
  | Some(Tile(_) as p) => Some(Ancestor.zip(l_sibs @ sel @ r_sibs, p))
  | Some(Projector(_) | Splice(_))
  | None => None
  };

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
    | [Grout(_) | Secondary(_) | Projector(_) | Splice(_), ...before] =>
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
  go(~passed=false, List.rev(pre));
};

let remold = ({ siblings, ancestors }: t, root: Sort.t): t => {
  siblings: Siblings.remold(siblings, Ancestors.sort(root, ancestors)),
  ancestors,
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

/* The molds of all of the program, which was `was` before the edit and had them
 * (Segment.settle). */
let settle =
    (~was: Segment.t, ~settled: Segment.t=[], ~root: Sort.t, rs: t): t => {
  /* What is in the innermost splice around the caret is a program of its
     own, at the splice's sort; the frames from the splice out stay. */
  let (inner, around) =
    List.split_while(rs.ancestors, ~f=((a, _)) =>
      Option.is_none(Ancestor.is_splice(a))
    );
  let in_frame = {
    ...rs,
    ancestors: inner,
  };
  let (inside, ancestors) =
    List.fold_right(
      inner,
      ~init=(
        Segment.settle(
          ~was,
          ~settled,
          zip(in_frame),
          Ancestors.sort(root, around),
        ),
        [],
      ),
      ~f=((a: Ancestor.t, (pre, _)), (seg, outer)) =>
      switch (a, ListUtil.split_n(List.length(pre), seg)) {
      | (Tile(a), (pre, [Piece.Tile({ form, sort, children, _ }), ...suf])) =>
        let (kids_l, kids) =
          ListUtil.split_n(List.length(fst(a.children)), children);
        let (inside, kids_r) = ListUtil.split_first(kids);
        let a =
          Ancestor.Tile({
            ...a,
            form,
            sort,
            children: (kids_l, kids_r),
          });
        (inside, [(a, (pre, suf)), ...outer]);
      | (
          Tile(_) | Projector(_) | Splice(_),
          (
            _,
            [] | [Grout(_) | Secondary(_) | Projector(_) | Splice(_), ..._] |
            [Tile(_), ..._],
          ),
        ) =>
        failwith("Relatives.settle: settling keeps every piece")
      }
    );
  {
    siblings: ListUtil.split_n(List.length(fst(rs.siblings)), inside),
    ancestors: ancestors @ around,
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
      switch (a) {
      | Tile(a) =>
        List.mem(fst(a.shards), 0, ~equal=Int.equal) ? Some(a.id) : None
      | Projector(_)
      | Splice(_) => None
      }
    );
  let beside = ((pre, suf): Siblings.t, ancestors): Siblings.t => {
    let was_opened =
      List.filter_map(Segment.incomplete_tiles(pre), ~f=(t: Tile.t) =>
        Tile.has_end(Left, t) ? Some(t.id) : None
      );
    (
      set_free(~opened, pre, Ancestors.sort(root, ancestors)),
      set_free(
        ~opened=was_opened @ opened,
        suf,
        sort(
          ~root,
          {
            siblings: (pre, suf),
            ancestors,
          },
        ),
      ),
    );
  };
  /* Up to the innermost splice: what is outside it is a program apart. */
  let rec around = (ancestors: Ancestors.t): Ancestors.t =>
    switch (ancestors) {
    | [] => []
    | [(Ancestor.Splice(_) | Ancestor.Projector(_), _), ..._] => ancestors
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
    (a: Ancestor.tile_anc, sibs: Siblings.t)
    : option((Ancestor.t, Siblings.t)) => {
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
      Ancestor.Tile({
        ...a,
        shards: (shards_l, shards_r),
        children: (kids_l, kids_r),
      }),
      (l, r),
    ))
  };
};

let reassemble_parent = (rs: t): t =>
  switch (rs.ancestors) {
  | []
  | [(Ancestor.Splice(_) | Ancestor.Projector(_), _), ..._] => rs
  | [(Ancestor.Tile(a), sibs), ...ancs] =>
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
