open Util;
open Poly;

exception Empty_segment;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = Base.segment;

/* Structural equivalence for roundtrip properties: the canonical
   quotient. Tiles (ids, labels, molds, shards, children), secondary
   (ids + content), and projectors compare strictly; grout is dropped
   entirely — it is ephemeral by design (regrout re-derives placement
   and mints fresh ids), and nothing durable anchors to it. */
/* ~mold_sorts=false is the canonical quotient (see the sort-quotient
   decision in plans/completion-provenance.md): form identity is
   derived, spelling is retained. */
/* TEST-ONLY quotient (no src consumers): equivalence modulo grout,
 * used by the roundtrip fuzzer and print tests to compare parses.
 * Lives here because it is Segment structure through and through. */
let rec equiv_mod_grout = (~mold_sorts=true, a: t, b: t): bool => {
  let strip =
    List.filter(~f=(p: Piece.t) =>
      switch (p) {
      | Grout(_) => false
      | _ => true
      }
    );
  let (a, b) = (strip(a), strip(b));
  List.length(a) == List.length(b)
  && List.for_all2_exn(a, b, ~f=piece_equiv_mod_grout(~mold_sorts));
}
and piece_equiv_mod_grout = (~mold_sorts, a: Piece.t, b: Piece.t): bool =>
  switch (a, b) {
  | (Tile(ta), Tile(tb)) =>
    let mold_eq = (ma: Mold.t, mb: Mold.t) =>
      if (mold_sorts) {
        ma == mb;
      } else if (!Tile.is_complete(ta)) {
        true;
            /* incomplete-tile molds are edit-transient */
      } else {
        /* Shared-label forms swap under completion + reparse (orphan-)
           Parens vs the Ap args tile; prefix vs binary -), so any two
           DEFINED molds of the label are equivalent. Undefined tokens
           compare by nib shape — the Any fallback is not a defined
           mold, so a stranded : rebuilt with it still fails. */
        let base = Form.base_molds(Tile.label(ta));
        let shape_eq = () => {
          let (la, ra) = ma.nibs;
          let (lb, rb) = mb.nibs;
          Nib.Shape.equal(la.shape, lb.shape)
          && Nib.Shape.equal(ra.shape, rb.shape);
        };
        switch (base) {
        | [] => shape_eq()
        | _ =>
          List.mem(base, ma, ~equal=Mold.equal)
          && List.mem(base, mb, ~equal=Mold.equal)
          || shape_eq()
        };
      };
    Id.equal(ta.id, tb.id)
    && Tile.label(ta) == Tile.label(tb)
    && mold_eq(Tile.mold(ta), Tile.mold(tb))
    && ta.shards == tb.shards
    && List.length(ta.children) == List.length(tb.children)
    && List.for_all2_exn(
         ta.children,
         tb.children,
         ~f=equiv_mod_grout(~mold_sorts),
       );
  | (Secondary(wa), Secondary(wb)) =>
    Id.equal(wa.id, wb.id) && wa.content == wb.content
  | (Projector(pa), Projector(pb)) =>
    /* projector-internal syntax is regenerated from the term on print
       and is a declared exclusion of the roundtrip property domain —
       compare identity only until projector internals are
       fidelity-tracked */
    Id.equal(pa.id, pb.id) && pa.kind == pb.kind
  | _ => false
  };

let empty = [];
let cons = List.cons;
let concat = List.concat;
/* Stack-safe fold_right: segments can be tens of thousands of pieces
 * (e.g. a large list value in the result view), and under js_of_ocaml
 * stdlib List.fold_right's per-element recursion overflows the JS stack
 * (regrout_affix folds over the whole segment). */
let fold_right = (f, xs, acc) =>
  List.fold_left(~f=(acc, x) => f(x, acc), ~init=acc, List.rev(xs));
let rev = List.rev;

let incomplete_tiles =
  List.filter_map(
    ~f=
      fun
      | Piece.Tile(t) when !Tile.is_complete(t) => Some(t)
      | _ => None,
  );

/* Stack-safe accumulator traversal (preserves traversal order): segments can
 * be tens of thousands of pieces and stdlib concat/concat_map recursion
 * overflows the JS stack under js_of_ocaml; recursion here only descends
 * into children, so depth is bounded by term nesting. */
let rec incomplete_tiles_deep = (seg: t) =>
  List.rev(incomplete_tiles_deep_acc([], seg))
and incomplete_tiles_deep_acc = (acc, seg: t) =>
  List.fold_left(
    ~f=
      (acc, p) =>
        switch (p) {
        | Piece.Tile(t) =>
          let acc = !Tile.is_complete(t) ? [t, ...acc] : acc;
          List.fold_left(
            ~f=(acc, child) => incomplete_tiles_deep_acc(acc, child),
            ~init=acc,
            t.children,
          );
        | _ => acc
        },
    ~init=acc,
    seg,
  );

let incomplete_tiles_to_missing_shards = seg =>
  seg |> List.concat_map(~f=Tile.missing_shards);

let global_missing_shards = (seg: t) =>
  seg |> incomplete_tiles_deep |> incomplete_tiles_to_missing_shards;

/* [incomplete_tiles_deep] with a memo per top-level piece: a piece's own is
   context-free, and an edit leaves most pieces as they were */
let incomplete_tiles_memo: Expiring.t(Id.t, (Piece.t, list(Tile.t))) =
  Expiring.mk(~size=256, ~every=128, ~ttl=32);

let incomplete_tiles_incr = (seg: t): list(Tile.t) => {
  Expiring.tick(incomplete_tiles_memo);
  List.concat_map(
    seg,
    ~f=
      fun
      | Piece.Tile({ id, _ }) as p =>
        switch (Expiring.find_opt(incomplete_tiles_memo, id)) {
        | Some((p', tiles)) when phys_equal(p', p) => tiles
        | _ =>
          let tiles = incomplete_tiles_deep([p]);
          Expiring.replace(incomplete_tiles_memo, id, (p, tiles));
          tiles;
        }
      | Grout(_)
      | Secondary(_)
      | Projector(_) => [],
  );
};

let global_missing_shards_incr = (seg: t): list(Tile.t) =>
  seg |> incomplete_tiles_incr |> incomplete_tiles_to_missing_shards;

let tiles =
  List.filter_map(
    ~f=
      fun
      | Piece.Tile(t) => Some(t)
      | _ => None,
  );

let convex_grout =
  List.filter_map(
    ~f=
      fun
      | Piece.Grout(g) when g.shape == Convex => Some(g)
      | _ => None,
  );

let snoc = (tiles, tile) => tiles @ [tile];

let shape_affix =
    (d: Direction.t, affix: t, r: Nib.Shape.t)
    : (Aba.t(list(Secondary.t), Grout.t), Nib.Shape.t, t) => {
  let empty_wgw = Aba.mk([[]], []);
  let rec go = (affix: t, r: Nib.Shape.t) =>
    switch (affix) {
    | [] => (empty_wgw, r, [])
    | [p, ...tl] =>
      let (wgw, s, tl) = go(tl, r);
      let shape =
        switch (Piece.shapes(p)) {
        | Some(shapes) => shapes |> (d == Left ? Tuple2.swap : Fn.id) |> fst
        | None => s
        };
      switch (p) {
      | Secondary(w) =>
        let (wss, gs) = wgw;
        let (ws, wss) = ListUtil.split_first(wss);
        (([[w, ...ws], ...wss], gs), shape, tl);
      | Grout(g) => (Aba.cons([], g, wgw), shape, tl)
      | Projector(_) => (empty_wgw, shape, tl)
      | Tile(_) => (empty_wgw, shape, tl)
      };
    };
  go((d == Left ? List.rev : Fn.id)(affix), r);
};

/* The first tile of [seg] holding the placeholder operator mold of a
   mid-form keyword's proper prefix (`t` of `then`, `te` of `test`) as the
   first content of its line, where no open form before it, nor [owed],
   expects that keyword: with its operand form, so it starts something new
   as any variable there does, rather than continuing the line above. */
let fresh_line_prefix =
    (~owed: list(Token.t), seg: t): option((Id.t, Form.t, Sort.t)) => {
  /* an open form before [id] expects a keyword [tok] begins */
  let expected = (id, tok) => {
    let begins = dt =>
      Token.length(tok) < Token.length(dt)
      && String.sub(dt, ~pos=0, ~len=Token.length(tok)) == tok;
    let rec go = (ps: t) =>
      switch (ps) {
      | [] => false
      | [p, ..._] when Id.equal(Piece.id(p), id) => false
      | [Tile(t), ...ps] =>
        let r = Tile.r_shard(t);
        List.exists(
          ~f=i => i > r && begins(Tile.token(t, i)),
          Tile.missing_shard_indices(t),
        )
        || go(ps);
      | [_, ...ps] => go(ps)
      };
    List.exists(~f=begins, owed) || go(seg);
  };
  let rec go = (fresh, ps: t) =>
    switch (ps) {
    | [] => None
    | [p, ...ps] when Piece.is_linebreak(p) => go(true, ps)
    | [Secondary(_) as p, ...ps] when Piece.is_space(p) => go(fresh, ps)
    | [Grout(_), ...ps] => go(fresh, ps)
    | [Tile({ form: TokInfix(tok), id, sort, _ }), ..._]
        when
          fresh
          && Token.is_potential_operand(tok)
          && List.mem(
               Form.remold_candidates([tok], sort),
               (Form.Tok(tok), sort),
               ~equal=Poly.equal,
             )
          && !expected(id, tok) =>
      Some((id, Form.Tok(tok), sort))
    | [_, ...ps] => go(false, ps)
    };
  go(false, seg);
};

/* [t] heads a member of an enclosing member level in [parent_sorts]: a
   sig's `let` or `module`, whose one-token label also spells a variable.
   An operand below that level ends before it, as before the member's `;`,
   and the member level takes it. Only the operand loops a sig member's
   tail reaches check it: Pat (`let x`), Typ (`let x : Int`) and MPat
   (`module N : {}`). No sig form ends in a TPat or an Exp, and under a
   module the member labels (`let =`, `type =`, `module =`) already fail
   to remold at an operand sort. */
let heads_member_of = (parent_sorts: list(Sort.t), t: Tile.t): bool =>
  Form.is_member_label(Tile.label(t))
  && List.exists(
       ~f=
         ((_, m: Mold.t)) =>
           List.mem(parent_sorts, m.out, ~equal=Poly.equal),
       Form.compound_defs(Tile.label(t)),
     );

let rec remold = (~shape=Nib.Shape.concave(), seg: t, s: Sort.t) =>
  switch (s) {
  | Drv(_) => remold_template(s, shape, seg)
  | Any => seg
  | Typ => remold_typ(shape, seg)
  | Pat => remold_pat(shape, seg)
  | Exp => remold_exp(shape, seg)
  | Rul => remold_rul(shape, seg)
  | TPat => remold_tpat(shape, seg)
  | Mod => remold_mod(shape, seg)
  | Sig => remold_sig(shape, seg)
  | MPat => remold_mpat(shape, seg)
  }
/* A whole level, as [remold], with each fresh-line prefix in its operand
   form: a convex grout holds its place while the level is remolded, as a
   variable there would */
and remold_level = (~shape=?, ~owed: list(Token.t)=[], seg: t, s: Sort.t): t => {
  let rec go = (pinned: Id.Map.t(Tile.t)) => {
    let hold = (p: Piece.t) =>
      switch (p) {
      | Tile({ id, _ }) when Id.Map.mem(pinned, id) =>
        Piece.Grout({
          id,
          shape: Convex,
        })
      | p => p
      };
    let restore = (p: Piece.t) =>
      switch (p) {
      | Grout({ id, _ }) when Id.Map.mem(pinned, id) =>
        Piece.Tile(Id.Map.find_exn(pinned, id))
      | p => p
      };
    let r =
      Id.Map.is_empty(pinned)
        ? remold(~shape?, seg, s)
        : List.map(~f=restore, remold(~shape?, List.map(~f=hold, seg), s));
    let original = id =>
      List.find_map(
        ~f=
          fun
          | Piece.Tile(t) when Id.equal(t.id, id) => Some(t)
          | _ => None,
        seg,
      );
    switch (fresh_line_prefix(~owed, r)) {
    | Some((id, form, sort)) =>
      switch (original(id)) {
      | Some(t) =>
        let t =
          Form.equal(t.form, form) && Sort.equal(t.sort, sort)
            ? t
            : {
              ...t,
              form,
              sort,
            };
        go(Id.Map.set(pinned, ~key=id, ~data=t));
      | None =>
        /* remold keeps ids, so a prefix at [r]'s top is one at [seg]'s */
        failwith("Segment.remold_level: fresh-line prefix not in segment")
      }
    | None => r
    };
  };
  go(Id.Map.empty);
}
and remold_tile = (s: Sort.t, shape, t: Tile.t): option(Tile.t) => {
  open OptUtil.Syntax;
  /* No form for this label in s: an incomplete tile with its first shard
     takes a compound form of s spelled by its present shards. (A lone `=`
     must keep owing its `let`, not become the labeled-tuple `=`.) */
  let candidates =
    switch (Form.remold_candidates(Tile.label(t), s)) {
    | [] when !Tile.has_end(Left, t) => []
    | [] =>
      let shards = List.init(List.length(t.shards), ~f=Fn.id);
      Form.compound_remold_candidates(Tile.effective_label(t), s)
      |> List.map(~f=form =>
           {
             ...t,
             form,
             sort: s,
             shards,
           }
         );
    | forms =>
      forms
      /* A keyword stays a keyword: a compound tile whose label is a single
         token (`type`, `let`, `module`) is not remolded into the atomic
         operand that token also lexes as. */
      |> List.filter(~f=((form, _)) =>
           switch (t.form, form) {
           | (Form.Compound(_), Form.Tok(_)) => false
           | _ => true
           }
         )
      |> List.map(~f=((form, sort)) =>
           {
             ...t,
             form,
             sort,
           }
         )
    };
  let+ remolded =
    candidates
    |> (
      fun
      | [_] as ts => ts
      | ts =>
        ts
        |> List.filter(~f=t => Nib.Shape.fits(shape, fst(Tile.shapes(t))))
    )
    |> List.hd;
  let remolded_mold = Tile.mold(remolded);
  let orig_mold = Tile.mold(t);
  if (Mold.equal(remolded_mold, orig_mold)
      && Sort.equal(remolded.sort, t.sort)
      && Form.equal(remolded.form, t.form)) {
    /* same mold, sort and form ⟹ nothing to change: return the original
       tile, whose identity pointer-keyed layers and sparse regrout rely
       on. (Sorts can differ under one mold: Any shares its first row's.) */
    t;
  } else {
    let children =
      List.fold_right(
        ~f=
          ((l, child, r), children) => {
            let child =
              if (l
                  + 1 == r
                  && !
                       Sort.equal(
                         List.nth_exn(remolded_mold.in_, l),
                         List.nth_exn(orig_mold.in_, l),
                       )) {
                /* no ~owed: the child's next shard is present, so the
                   parent owes nothing between them */
                remold_level(
                  child,
                  List.nth_exn(remolded_mold.in_, l),
                );
              } else {
                child;
              };
            [child, ...children];
          },
        Aba.aba_triples(Aba.mk(remolded.shards, remolded.children)),
        ~init=[],
      );
    {
      ...remolded,
      children,
    };
  };
}
and subsort_of = (sort: Sort.t): list(Sort.t) =>
  switch (sort) {
  | Drv(drv) =>
    switch (drv) {
    | Jdmt
    | Ctx
    | Prop
    | Exp => [Drv(Pat), Drv(Typ), Drv(TPat), Exp, Pat, Typ]
    | Pat => [Drv(Typ), Typ, Pat]
    | Typ => [Drv(Pat)]
    | TPat => [Drv(Typ), Typ]
    }
  | _ => []
  }

and remold_template = (sort: Sort.t, shape, seg: t): t => {
  let remold = remold_template(sort);
  let subsort = subsort_of(sort);
  switch (seg) {
  | [] => []
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_)
    | Projector(_) => [hd, ...remold(shape, tl)]
    | Tile(t) =>
      switch (remold_tile(sort, shape, t)) {
      | None => [Tile(t), ...remold(snd(Tile.shapes(t)), tl)]
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort })
            when List.mem(subsort, sort, ~equal=Poly.equal) =>
          let (remolded, shape, rest) = remold_template_uni(sort, shape, tl);
          [Piece.Tile(t), ...remolded] @ remold(shape, rest);
        | _ => [Tile(t), ...remold(snd(Tile.shapes(t)), tl)]
        }
      }
    }
  };
}
and remold_template_uni = (sort: Sort.t, shape, seg: t): (t, Nib.Shape.t, t) => {
  let remold_uni = remold_template_uni(sort);
  let subsort = subsort_of(sort);
  switch (seg) {
  | [] => ([], shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_)
    | Projector(_) =>
      let (remolded, shape, rest) = remold_uni(shape, tl);
      ([hd, ...remolded], shape, rest);
    | Tile(t) =>
      switch (remold_tile(sort, shape, t)) {
      | None => ([], shape, seg)
      | Some(t) when !Tile.has_end(Right, t) =>
        let (_, r) = Tile.nibs(t);
        let remolded = remold(~shape=r.shape, tl, r.sort);
        let (_, shape, _) = shape_affix(Left, remolded, r.shape);
        ([Tile(t), ...remolded], shape, []);
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort })
            when List.mem(subsort, sort, ~equal=Poly.equal) =>
          let (remolded, shape, rest) = remold_template_uni(sort, shape, tl);
          let (remolded_rest, shape, rest) = remold_uni(shape, rest);
          ([Piece.Tile(t), ...remolded] @ remolded_rest, shape, rest);
        | _ =>
          let (remolded, shape, rest) =
            remold_uni(snd(Tile.shapes(t)), tl);
          ([Tile(t), ...remolded], shape, rest);
        }
      }
    }
  };
}
/* What follows t: while t still owes shards, its next child, remolded in
   that child's sort (`x : T` typed after a `let` still owed its `=` is a
   pattern whatever came before the `let`); otherwise more of the same sort. */
and remold_after = (t: Tile.t, tl: t, same_sort: (Nib.Shape.t, t) => t): t =>
  if (Tile.has_end(Right, t)) {
    [Tile(t), ...same_sort(snd(Tile.shapes(t)), tl)];
  } else {
    let (_, r) = Tile.nibs(t);
    [Tile(t), ...remold(~shape=r.shape, tl, r.sort)];
  }
and remold_typ = (shape, seg: t): t =>
  switch (seg) {
  | [] => []
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => [hd, ...remold_typ(shape, tl)]
    | Projector(p) => [hd, ...remold_typ(snd(ProjectorCore.shapes(p)), tl)]
    | Tile(t) =>
      switch (remold_tile(Typ, shape, t)) {
      | None => remold_after(t, tl, remold_typ)
      | Some(t) when !Tile.has_end(Right, t) =>
        let (_, r) = Tile.nibs(t);
        let remolded = remold(~shape=r.shape, tl, r.sort);
        [Tile(t), ...remolded];
      | Some(t) => [Tile(t), ...remold_typ(snd(Tile.shapes(t)), tl)]
      }
    }
  }
and remold_typ_uni = (shape, seg: t, parent_sorts): (t, Nib.Shape.t, t) =>
  switch (seg) {
  | [] => ([], shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) =>
      let (remolded, shape, rest) = remold_typ_uni(shape, tl, parent_sorts);
      ([hd, ...remolded], shape, rest);
    | Projector(p) =>
      let (remolded, shape, rest) =
        remold_typ_uni(snd(ProjectorCore.shapes(p)), tl, parent_sorts);
      ([hd, ...remolded], shape, rest);
    | Tile(t) when heads_member_of(parent_sorts, t) => ([], shape, seg)
    | Tile(t) =>
      /* If we encounter ; and Mod or Sig is a parent sort, return to let the parent
         handle it as ModSeq/SigSeq. This handles cases like `type T = Int;` where ;
         follows a Typ child of ModType or SigType. */
      switch (remold_tile(Typ, shape, t)) {
      | None
          when
            Tile.is_semi(t)
            && List.exists(
                 ~f=
                   fun
                   | Sort.Mod
                   | Sort.Sig => true
                   | _ => false,
                 parent_sorts,
               ) => (
          [],
          shape,
          seg,
        )
      | None => ([], shape, seg)
      | Some(t) when !Tile.has_end(Right, t) =>
        let (_, r) = Tile.nibs(t);
        let remolded = remold(~shape=r.shape, tl, r.sort);
        let (_, shape, _) = shape_affix(Left, remolded, r.shape);
        ([Tile(t), ...remolded], shape, []);
      | Some(t)
          when
            Tile.has_label_of(t, Comma)
            || Tile.has_label_of(t, Plus)
            && List.exists(~f=y => Sort.equal(Sort.Exp, y), parent_sorts) => (
          [],
          shape,
          seg,
        )
      | Some(t) =>
        let (remolded, shape, rest) =
          remold_typ_uni(snd(Tile.shapes(t)), tl, parent_sorts);
        ([Tile(t), ...remolded], shape, rest);
      }
    }
  }
and remold_pat_uni = (shape, seg: t, parent_sorts): (t, Nib.Shape.t, t) =>
  switch (seg) {
  | [] => ([], shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) =>
      let (remolded, shape, rest) = remold_pat_uni(shape, tl, parent_sorts);
      ([hd, ...remolded], shape, rest);
    | Projector(p) =>
      let (remolded, shape, rest) =
        remold_pat_uni(snd(ProjectorCore.shapes(p)), tl, parent_sorts);
      ([hd, ...remolded], shape, rest);
    | Tile(t) when heads_member_of(parent_sorts, t) => ([], shape, seg)
    | Tile(t) =>
      switch (remold_tile(Pat, shape, t)) {
      | None => ([], shape, seg)
      | Some(t) when !Tile.has_end(Right, t) =>
        let (_, r) = Tile.nibs(t);
        let remolded = remold(~shape=r.shape, tl, r.sort);
        let (_, shape, _) = shape_affix(Left, remolded, r.shape);
        ([Tile(t), ...remolded], shape, []);
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Typ }) =>
          let (remolded_typ, shape, rest) =
            remold_typ_uni(shape, tl, [Sort.Pat, ...parent_sorts]);
          let (remolded_pat, shape, rest) =
            remold_pat_uni(shape, rest, parent_sorts);
          ([Piece.Tile(t), ...remolded_typ] @ remolded_pat, shape, rest);
        | _ =>
          let (remolded, shape, rest) =
            remold_pat_uni(snd(Tile.shapes(t)), tl, parent_sorts);
          ([Tile(t), ...remolded], shape, rest);
        }
      }
    }
  }
and remold_pat = (shape, seg: t): t =>
  switch (seg) {
  | [] => []
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => [hd, ...remold_pat(shape, tl)]
    | Projector(p) => [hd, ...remold_pat(snd(ProjectorCore.shapes(p)), tl)]
    | Tile(t) =>
      switch (remold_tile(Pat, shape, t)) {
      | None => remold_after(t, tl, remold_pat)
      | Some(t) when !Tile.has_end(Right, t) =>
        let (_, r) = Tile.nibs(t);
        let remolded = remold(~shape=r.shape, tl, r.sort);
        [Tile(t), ...remolded];
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Typ }) =>
          let (remolded, shape, rest) =
            remold_typ_uni(shape, tl, [Sort.Pat]);
          [Piece.Tile(t), ...remolded] @ remold_pat(shape, rest);
        | _ => [Tile(t), ...remold_pat(snd(Tile.shapes(t)), tl)]
        }
      }
    }
  }
and remold_tpat_uni = (shape, seg: t, parent_sorts): (t, Nib.Shape.t, t) =>
  switch (seg) {
  | [] => ([], shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) =>
      let (remolded, shape, rest) = remold_tpat_uni(shape, tl, parent_sorts);
      ([hd, ...remolded], shape, rest);
    | Projector(p) =>
      let (remolded, shape, rest) =
        remold_tpat_uni(snd(ProjectorCore.shapes(p)), tl, parent_sorts);
      ([hd, ...remolded], shape, rest);
    | Tile(t) =>
      switch (remold_tile(TPat, shape, t)) {
      | None => ([], shape, seg)
      | Some(t) when !Tile.has_end(Right, t) =>
        let (_, r) = Tile.nibs(t);
        let remolded = remold(~shape=r.shape, tl, r.sort);
        let (_, shape, _) = shape_affix(Left, remolded, r.shape);
        ([Tile(t), ...remolded], shape, []);
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | _ =>
          let (remolded, shape, rest) =
            remold_tpat_uni(snd(Tile.shapes(t)), tl, parent_sorts);
          ([Tile(t), ...remolded], shape, rest);
        }
      }
    }
  }
and remold_tpat = (shape, seg: t): t =>
  switch (seg) {
  | [] => []
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => [hd, ...remold_tpat(shape, tl)]
    | Projector(p) => [
        hd,
        ...remold_tpat(snd(ProjectorCore.shapes(p)), tl),
      ]
    | Tile(t) =>
      switch (remold_tile(TPat, shape, t)) {
      | None => remold_after(t, tl, remold_tpat)
      | Some(t) when !Tile.has_end(Right, t) =>
        let (_, r) = Tile.nibs(t);
        let remolded = remold(~shape=r.shape, tl, r.sort);
        [Tile(t), ...remolded];
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Typ }) =>
          let (remolded, shape, rest) =
            remold_typ_uni(shape, tl, [Sort.TPat]);
          [Piece.Tile(t), ...remolded] @ remold_tpat(shape, rest);
        | _ => [Tile(t), ...remold_tpat(snd(Tile.shapes(t)), tl)]
        }
      }
    }
  }
and remold_exp_uni = (shape, seg: t, parent_sorts): (t, Nib.Shape.t, t) =>
  switch (seg) {
  | [] => ([], shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) =>
      let (remolded, shape, rest) = remold_exp_uni(shape, tl, parent_sorts);
      ([hd, ...remolded], shape, rest);
    | Projector(p) =>
      let (remolded, shape, rest) =
        remold_exp_uni(snd(ProjectorCore.shapes(p)), tl, parent_sorts);
      ([hd, ...remolded], shape, rest);
    | Tile(t) =>
      switch (remold_tile(Exp, shape, t)) {
      | None => ([], shape, seg)
      | Some(t) when !Tile.has_end(Right, t) =>
        let (_, r) = Tile.nibs(t);
        let remolded = remold(~shape=r.shape, tl, r.sort);
        let (_, shape, _) = shape_affix(Left, remolded, r.shape);
        ([Tile(t), ...remolded], shape, []);
      /* If we encounter ; and Mod is a parent sort, return to let Mod handle it as ModSeq.
         NOTE: This creates a grammatical ambiguity - we're prioritizing ModSeq over CellJoin
         when inside a module context. This may not always be desired if someone wants an
         expression-level sequence inside a module. Future consideration: may want to remove
         Exp-level semicolon entirely or find a more principled disambiguation approach. */
      | Some(t)
          when
            Tile.is_semi(t)
            && List.exists(~f=Sort.equal(Sort.Mod), parent_sorts) => (
          [],
          shape,
          seg,
        )
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: TPat }) =>
          let (remolded_tpat, shape, rest) =
            remold_tpat_uni(shape, tl, [Sort.Exp, ...parent_sorts]);
          let (remolded_exp, shape, rest) =
            remold_exp_uni(shape, rest, parent_sorts);
          ([Piece.Tile(t), ...remolded_tpat] @ remolded_exp, shape, rest);
        | (_, { shape, sort: Pat }) =>
          let (remolded_pat, shape, rest) =
            remold_pat_uni(shape, tl, [Sort.Exp, ...parent_sorts]);
          let (remolded_exp, shape, rest) =
            remold_exp_uni(shape, rest, parent_sorts);
          ([Piece.Tile(t), ...remolded_pat] @ remolded_exp, shape, rest);
        | (_, { shape, sort: Typ }) =>
          let (remolded_typ, shape, rest) =
            remold_typ_uni(shape, tl, [Sort.Exp, ...parent_sorts]);
          let (remolded_exp, shape, rest) =
            remold_exp_uni(shape, rest, parent_sorts);
          ([Piece.Tile(t), ...remolded_typ] @ remolded_exp, shape, rest);
        | (_, { shape, sort: Rul }) =>
          // TODO review short circuit
          ([Tile(t)], shape, tl)
        | (_, { shape, sort: Drv(_) as sort }) =>
          let (remolded_drv, shape, rest) =
            remold_template_uni(sort, shape, tl);
          let (remolded_exp, shape, rest) = remold_exp_uni(shape, rest, []);
          ([Piece.Tile(t), ...remolded_drv] @ remolded_exp, shape, rest);
        | _ =>
          let (remolded, shape, rest) =
            remold_exp_uni(snd(Tile.shapes(t)), tl, parent_sorts);
          ([Tile(t), ...remolded], shape, rest);
        }
      }
    }
  }
and remold_rul = (shape, seg: t): t =>
  switch (seg) {
  | [] => []
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => [hd, ...remold_rul(shape, tl)]
    | Projector(p) => [hd, ...remold_rul(snd(ProjectorCore.shapes(p)), tl)]
    | Tile(t) =>
      switch (remold_tile(Rul, shape, t)) {
      | Some(t) when !Tile.has_end(Right, t) =>
        let (_, r) = Tile.nibs(t);
        let remolded = remold(~shape=r.shape, tl, r.sort);
        [Tile(t), ...remolded];
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Exp }) =>
          let (remolded, shape, rest) =
            remold_exp_uni(shape, tl, [Sort.Rul]);
          [Piece.Tile(t), ...remolded] @ remold_rul(shape, rest);
        | (_, { shape, sort: Pat }) =>
          let (remolded, shape, rest) =
            remold_pat_uni(shape, tl, [Sort.Rul]);
          // TODO(d) continuing onto rule might not be right right...
          [Piece.Tile(t), ...remolded] @ remold_rul(shape, rest);
        | _ => failwith("remold_rul unexpected")
        }
      | None =>
        // TODO: not sure whether we should add Rul to parent_sorts here
        let (remolded, shape, rest) =
          remold_exp_uni(shape, [hd, ...tl], []);
        switch (remolded) {
        | [] => [Piece.Tile(t), ...remold_rul(shape, tl)]
        | [_, ..._] => remolded @ remold_rul(shape, rest)
        };
      }
    }
  }
and remold_exp = (shape, seg: t): t =>
  switch (seg) {
  | [] => []
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => [hd, ...remold_exp(shape, tl)]
    | Projector(p) => [hd, ...remold_exp(snd(ProjectorCore.shapes(p)), tl)]
    | Tile(t) =>
      switch (remold_tile(Exp, shape, t)) {
      | None => remold_after(t, tl, remold_exp)
      | Some(t) when !Tile.has_end(Right, t) =>
        let (_, r) = Tile.nibs(t);
        let remolded = remold(~shape=r.shape, tl, r.sort);
        [Tile(t), ...remolded];
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Pat }) =>
          let (remolded, shape, rest) = remold_pat_uni(shape, tl, [Exp]);
          [Piece.Tile(t), ...remolded] @ remold_exp(shape, rest);
        | (_, { shape, sort: TPat }) =>
          let (remolded, shape, rest) = remold_tpat_uni(shape, tl, [Exp]);
          [Piece.Tile(t), ...remolded] @ remold_exp(shape, rest);
        | (_, { shape, sort: Typ }) =>
          let (remolded, shape, rest) = remold_typ_uni(shape, tl, [Exp]);
          [Piece.Tile(t), ...remolded] @ remold_exp(shape, rest);
        | (_, { shape, sort: Rul }) => [Tile(t), ...remold_rul(shape, tl)]
        | (_, { shape, sort: Drv(_) as sort }) =>
          let (remolded, shape, rest) = remold_template_uni(sort, shape, tl);
          [Piece.Tile(t), ...remolded] @ remold_exp(shape, rest);
        | (_, { shape, sort: Mod }) =>
          let (remolded, shape, rest) =
            remold_mod_uni(shape, tl, [Sort.Exp]);
          [Piece.Tile(t), ...remolded] @ remold_exp(shape, rest);
        | _ => [Tile(t), ...remold_exp(snd(Tile.shapes(t)), tl)]
        }
      }
    }
  }
and remold_mod_uni = (shape, seg: t, parent_sorts): (t, Nib.Shape.t, t) =>
  switch (seg) {
  | [] => ([], shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) =>
      let (remolded, shape, rest) = remold_mod_uni(shape, tl, parent_sorts);
      ([hd, ...remolded], shape, rest);
    | Projector(p) =>
      let (remolded, shape, rest) =
        remold_mod_uni(snd(ProjectorCore.shapes(p)), tl, parent_sorts);
      ([hd, ...remolded], shape, rest);
    | Tile(t) =>
      switch (remold_tile(Mod, shape, t)) {
      | None => ([], shape, seg)
      | Some(t) when !Tile.has_end(Right, t) =>
        let (_, r) = Tile.nibs(t);
        let remolded = remold(~shape=r.shape, tl, r.sort);
        let (_, shape, _) = shape_affix(Left, remolded, r.shape);
        ([Tile(t), ...remolded], shape, []);
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Pat }) =>
          let (remolded_pat, shape, rest) =
            remold_pat_uni(shape, tl, [Sort.Mod, ...parent_sorts]);
          let (remolded_mod, shape, rest) =
            remold_mod_uni(shape, rest, parent_sorts);
          ([Piece.Tile(t), ...remolded_pat] @ remolded_mod, shape, rest);
        | (_, { shape, sort: TPat }) =>
          let (remolded_tpat, shape, rest) =
            remold_tpat_uni(shape, tl, [Sort.Mod, ...parent_sorts]);
          let (remolded_mod, shape, rest) =
            remold_mod_uni(shape, rest, parent_sorts);
          ([Piece.Tile(t), ...remolded_tpat] @ remolded_mod, shape, rest);
        | (_, { shape, sort: Typ }) =>
          let (remolded_typ, shape, rest) =
            remold_typ_uni(shape, tl, [Sort.Mod, ...parent_sorts]);
          let (remolded_mod, shape, rest) =
            remold_mod_uni(shape, rest, parent_sorts);
          ([Piece.Tile(t), ...remolded_typ] @ remolded_mod, shape, rest);
        | (_, { shape, sort: Exp }) =>
          let (remolded_exp, shape, rest) =
            remold_exp_uni(shape, tl, [Sort.Mod, ...parent_sorts]);
          let (remolded_mod, shape, rest) =
            remold_mod_uni(shape, rest, parent_sorts);
          ([Piece.Tile(t), ...remolded_exp] @ remolded_mod, shape, rest);
        | _ =>
          let (remolded, shape, rest) =
            remold_mod_uni(snd(Tile.shapes(t)), tl, parent_sorts);
          ([Tile(t), ...remolded], shape, rest);
        }
      }
    }
  }
and remold_mod = (shape, seg: t): t =>
  switch (seg) {
  | [] => []
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => [hd, ...remold_mod(shape, tl)]
    | Projector(p) => [hd, ...remold_mod(snd(ProjectorCore.shapes(p)), tl)]
    | Tile(t) =>
      switch (remold_tile(Mod, shape, t)) {
      | None =>
        /* No Mod form - try Exp since bare expressions are valid module items */
        switch (remold_tile(Exp, shape, t)) {
        | None => remold_after(t, tl, remold_mod)
        | Some(t) when !Tile.has_end(Right, t) =>
          remold_after(t, tl, remold_mod)
        | Some(t) =>
          let (remolded, shape, rest) =
            remold_exp_uni(snd(Tile.shapes(t)), tl, [Mod]);
          [Piece.Tile(t), ...remolded] @ remold_mod(shape, rest);
        }
      | Some(t) when !Tile.has_end(Right, t) =>
        let (_, r) = Tile.nibs(t);
        let remolded = remold(~shape=r.shape, tl, r.sort);
        [Tile(t), ...remolded];
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Pat }) =>
          let (remolded, shape, rest) = remold_pat_uni(shape, tl, [Mod]);
          [Piece.Tile(t), ...remolded] @ remold_mod(shape, rest);
        | (_, { shape, sort: TPat }) =>
          let (remolded, shape, rest) = remold_tpat_uni(shape, tl, [Mod]);
          [Piece.Tile(t), ...remolded] @ remold_mod(shape, rest);
        | (_, { shape, sort: Typ }) =>
          let (remolded, shape, rest) = remold_typ_uni(shape, tl, [Mod]);
          [Piece.Tile(t), ...remolded] @ remold_mod(shape, rest);
        | (_, { shape, sort: Exp }) =>
          let (remolded, shape, rest) = remold_exp_uni(shape, tl, [Mod]);
          [Piece.Tile(t), ...remolded] @ remold_mod(shape, rest);
        | _ => [Tile(t), ...remold_mod(snd(Tile.shapes(t)), tl)]
        }
      }
    }
  }
and remold_sig = (shape, seg: t): t =>
  switch (seg) {
  | [] => []
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => [hd, ...remold_sig(shape, tl)]
    | Projector(p) => [hd, ...remold_sig(snd(ProjectorCore.shapes(p)), tl)]
    | Tile(t) =>
      switch (remold_tile(Sig, shape, t)) {
      | None => remold_after(t, tl, remold_sig)
      | Some(t) when !Tile.has_end(Right, t) =>
        let (_, r) = Tile.nibs(t);
        let remolded = remold(~shape=r.shape, tl, r.sort);
        [Tile(t), ...remolded];
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Pat }) =>
          let (remolded, shape, rest) = remold_pat_uni(shape, tl, [Sig]);
          [Piece.Tile(t), ...remolded] @ remold_sig(shape, rest);
        | (_, { shape, sort: TPat }) =>
          let (remolded, shape, rest) = remold_tpat_uni(shape, tl, [Sig]);
          [Piece.Tile(t), ...remolded] @ remold_sig(shape, rest);
        | (_, { shape, sort: Typ }) =>
          let (remolded, shape, rest) = remold_typ_uni(shape, tl, [Sig]);
          [Piece.Tile(t), ...remolded] @ remold_sig(shape, rest);
        | (_, { shape, sort: MPat }) =>
          let (remolded, shape, rest) = remold_mpat_uni(shape, tl, [Sig]);
          [Piece.Tile(t), ...remolded] @ remold_sig(shape, rest);
        | _ => [Tile(t), ...remold_sig(snd(Tile.shapes(t)), tl)]
        }
      }
    }
  }
and remold_mpat_uni =
    (shape, seg: t, parent_sorts: list(Sort.t)): (t, Nib.Shape.t, t) =>
  switch (seg) {
  | [] => ([], shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) =>
      let (remolded, shape, rest) = remold_mpat_uni(shape, tl, parent_sorts);
      ([hd, ...remolded], shape, rest);
    | Projector(p) =>
      let (remolded, shape, rest) =
        remold_mpat_uni(snd(ProjectorCore.shapes(p)), tl, parent_sorts);
      ([hd, ...remolded], shape, rest);
    | Tile(t) when heads_member_of(parent_sorts, t) => ([], shape, seg)
    | Tile(t) =>
      switch (remold_tile(MPat, shape, t)) {
      | None => ([], shape, seg)
      | Some(t) when !Tile.has_end(Right, t) =>
        let (_, r) = Tile.nibs(t);
        let remolded = remold(~shape=r.shape, tl, r.sort);
        let (_, shape, _) = shape_affix(Left, remolded, r.shape);
        ([Tile(t), ...remolded], shape, []);
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Typ }) =>
          let (remolded_typ, shape, rest) =
            remold_typ_uni(shape, tl, [Sort.MPat, ...parent_sorts]);
          let (remolded_mpat, shape, rest) =
            remold_mpat_uni(shape, rest, parent_sorts);
          ([Piece.Tile(t), ...remolded_typ] @ remolded_mpat, shape, rest);
        | (
            _,
            {
              sort: Drv(_) | Any | Pat | TPat | Rul | Exp | Mod | Sig | MPat,
              _,
            },
          ) =>
          let (remolded, shape, rest) =
            remold_mpat_uni(snd(Tile.shapes(t)), tl, parent_sorts);
          ([Tile(t), ...remolded], shape, rest);
        }
      }
    }
  }
and remold_mpat = (shape, seg: t): t =>
  switch (seg) {
  | [] => []
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => [hd, ...remold_mpat(shape, tl)]
    | Projector(p) => [
        hd,
        ...remold_mpat(snd(ProjectorCore.shapes(p)), tl),
      ]
    | Tile(t) =>
      switch (remold_tile(MPat, shape, t)) {
      | None => remold_after(t, tl, remold_mpat)
      | Some(t) when !Tile.has_end(Right, t) =>
        let (_, r) = Tile.nibs(t);
        let remolded = remold(~shape=r.shape, tl, r.sort);
        [Tile(t), ...remolded];
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Typ }) =>
          let (remolded, shape, rest) =
            remold_typ_uni(shape, tl, [Sort.MPat]);
          [Piece.Tile(t), ...remolded] @ remold_mpat(shape, rest);
        | _ => [Tile(t), ...remold_mpat(snd(Tile.shapes(t)), tl)]
        }
      }
    }
  };

/* a tail is remolded within its level's walk; callers remold whole levels */
let remold = remold_level;

/* Note: This was previously memoized via Core.Memo.general(~cache_size_bound=10000, ...).
   The ~sort parameter (added for Mod/Sig grout precedence) broke the single-arg cache.
   Memoization is likely not a net win here anyway: the cache key is a full segment list
   (expensive structural comparison) and segments change on every edit, so hit rates
   are low. Revisit with profiling data if performance is a concern. */
let skel = (~sort=Sort.Exp, seg) => {
  seg
  |> List.mapi(~f=(i, p) => (i, p))
  |> List.filter(~f=((_, p)) => !Piece.is_secondary(p))
  |> Skel.mk(~sort);
};

module Trim = {
  type seg = t;
  type t = Aba.t(list(Secondary.t), Grout.t);

  let empty = Aba.mk([[]], []);

  let rev = Aba.rev(List.rev, Fn.id);

  let cons_w = (w: Secondary.t, (wss, gs)) => {
    // safe bc Aba always has at least one A element
    let (ws, wss) = ListUtil.split_first(wss);
    Aba.mk([[w, ...ws], ...wss], gs);
  };
  let cons_g = (g: Grout.t, (wss, gs)) =>
    Aba.mk([[], ...wss], [g, ...gs]);

  let ws = ((wss, gs): t): seg => {
    let extra = Option.to_list(Grout.redeem_space_from(gs));
    List.(map(concat(wss) @ extra, ~f=Piece.secondary));
  };

  /* Like ws, but keeps the result a trim (for re-adding grout). */
  let strip_grout = ((wss, gs): t): t => {
    let extra = Option.to_list(Grout.redeem_space_from(gs));
    Aba.mk([List.concat(wss) @ extra], []);
  };

  // postcond: result is either <ws> or <ws,g,ws'>
  let merge = ((wss, gs): t): t => {
    switch (Grout.merge(gs)) {
    | None => Aba.mk([List.concat(wss)], [])
    | Some(g) =>
      let (ws, wss) = ListUtil.split_first(wss);
      Aba.mk([ws, List.concat(wss)], [g]);
    };
  };

  let add_grout = (shape: Nib.Shape.t, (wss, gs): t): t =>
    cons_g(Grout.mk_fits_shape(shape), (wss, gs));

  // assumes grout in trim fit r but may not fit l
  let regrout = ((l, r): Nibs.shapes, trim: t): t =>
    if (Nib.Shape.fits(l, r)) {
      let (_, gs) = trim;
      let extra = Option.to_list(Grout.redeem_space_from(gs));
      Aba.mk([List.concat(trim |> fst) @ extra], []);
    } else {
      let (_, gs) as merged = merge(trim);
      switch (gs) {
      | [] => add_grout(l, merged)
      | [_, ..._] => merged
      };
    };

  let to_seg = (trim: t) =>
    trim
    |> Aba.join(List.map(~f=Piece.secondary), g => [Piece.Grout(g)])
    |> List.concat;
};

let rec regrout = ((l, r), seg) => {
  let (trim, r, tl) = regrout_affix(Direction.Right, seg, r);
  let trim = Trim.regrout((l, r), trim);
  Trim.to_seg(trim) @ tl;
}
and regrout_affix =
    (
      ~skip_clean: option(Piece.t => bool)=?,
      d: Direction.t,
      affix: t,
      r: Nib.Shape.t,
    )
    : (Trim.t, Nib.Shape.t, t) => {
  let (trim, s, affix) =
    fold_right(
      (p: Piece.t, (trim, r, tl)) => {
        switch (p) {
        | Secondary(w) => (Trim.cons_w(w, trim), r, tl)
        | Grout(g) => (Trim.(merge(cons_g(g, trim))), r, tl)
        | Projector(pr) =>
          let (l', r') =
            ProjectorCore.shapes(pr) |> (d == Left ? Tuple2.swap : Fn.id);
          let trim = Trim.regrout((r', r), trim);
          (Trim.empty, l', [p, ...Trim.to_seg(trim)] @ tl);
        | Tile(t) =>
          /* a tile the caller deems clean has unchanged innards: skip
             the child descent */
          let p =
            switch (skip_clean) {
            | Some(clean) when clean(p) => p
            | _ =>
              let children =
                List.map(
                  ~f=regrout(Nib.Shape.(concave(), concave())),
                  t.children,
                );
              Piece.Tile({
                ...t,
                children,
              });
            };
          let (l', r') = Tile.shapes(t) |> (d == Left ? Tuple2.swap : Fn.id);
          let trim = Trim.regrout((r', r), trim);
          (Trim.empty, l', [p, ...Trim.to_seg(trim)] @ tl);
        }
      },
      (d == Left ? List.rev : Fn.id)(affix),
      (Aba.mk([[]], []), r, empty),
    );
  d == Left ? (Trim.rev(trim), s, rev(affix)) : (trim, s, affix);
};

/* plain normal form of a trim run between shapes (l, r), mirroring
   Trim.regrout: no grout if they fit, else exactly one (of any shape) */
let run_normal = (l: Nib.Shape.t, r: Nib.Shape.t, n_grout: int): bool =>
  Nib.Shape.fits(l, r) ? n_grout == 0 : n_grout == 1;

/* a tile's deep staleness depends only on its record, which clean tiles
   keep across actions: memo by id, validated by === (so id collisions
   only miss). capped for long sessions */
let stale_memo: Stdlib.Hashtbl.t(Id.t, (Tile.t, bool)) =
  Stdlib.Hashtbl.create(4096);
let stale_memo_cap = 200_000;

/* does any run in this child segment, or below it, break plain normal
   form? child segments are concave-bounded on both sides */
let rec stale_in_seg = (seg: t): bool => {
  let conc = Nib.Shape.concave();
  let rec go = (bound, n_grout, ps: list(Piece.t)) =>
    switch (ps) {
    | [] => !run_normal(bound, conc, n_grout)
    | [Piece.Secondary(_), ...tl] => go(bound, n_grout, tl)
    | [Grout(_), ...tl] => go(bound, n_grout + 1, tl)
    | [Tile(t), ...tl] =>
      let (l, r) = Tile.shapes(t);
      !run_normal(bound, l, n_grout) || tile_deep_stale(t) || go(r, 0, tl);
    | [Projector(pr), ...tl] =>
      let (l, r) = ProjectorCore.shapes(pr);
      !run_normal(bound, l, n_grout) || go(r, 0, tl);
    };
  go(conc, 0, seg);
}
and tile_deep_stale = (t: Tile.t): bool =>
  switch (Stdlib.Hashtbl.find_opt(stale_memo, t.id)) {
  | Some((t', v)) when phys_equal(t', t) => v
  | _ =>
    let v = List.exists(~f=stale_in_seg, t.children);
    if (Stdlib.Hashtbl.length(stale_memo) > stale_memo_cap) {
      Stdlib.Hashtbl.reset(stale_memo);
    };
    Stdlib.Hashtbl.replace(stale_memo, t.id, (t, v));
    v;
  };

/* ids seeding the sparse-regrout dirty set with junction work the
   remold diff can't see: runs off plain normal form (where the caret
   left, or at splice seams) flag their grout, or their flanking solids
   if grout must be added; deep-stale tiles flag themselves. the
   caret-side run is skipped (the regrout window covers it) unless
   ~caret_shape bounds it, as for ancestor-level siblings */
let stale_affix_ids =
    (~caret_shape: option(Nib.Shape.t)=?, d: Direction.t, affix: t): Id.Set.t => {
  let conc = Nib.Shape.concave();
  let flag = (acc, ~gs, ~prev, ~next) =>
    switch (gs) {
    | [_, ..._] =>
      List.fold_left(~f=(acc, id) => Id.Set.add(acc, id), ~init=acc, gs)
    | [] =>
      let add = (o, acc) =>
        switch (o) {
        | Some(id) => Id.Set.add(acc, id)
        | None => acc
        };
      acc |> add(prev) |> add(next);
    };
  let close = (acc, bound, checking, gs, prev, ~l, ~next) =>
    checking && !run_normal(bound, l, List.length(gs))
      ? flag(acc, ~gs, ~prev, ~next) : acc;
  /* checking: validate the run on close (not suf's caret-side run) */
  let (checking0, bound0) =
    switch (d, caret_shape) {
    | (Direction.Left, _) => (true, conc)
    | (Right, Some(s)) => (true, s)
    | (Right, None) => (false, conc)
    };
  let rec go = (acc, bound, checking, gs, prev, ps: list(Piece.t)) =>
    switch (ps) {
    | [] =>
      switch (d, caret_shape) {
      | (Left, None) => acc /* caret-side run: the window handles it */
      | (Left, Some(s)) =>
        close(acc, bound, checking, gs, prev, ~l=s, ~next=None)
      | (Right, _) =>
        close(acc, bound, checking, gs, prev, ~l=conc, ~next=None)
      }
    | [p, ...tl] =>
      switch (p) {
      | Piece.Secondary(_) => go(acc, bound, checking, gs, prev, tl)
      | Grout(g) => go(acc, bound, checking, [g.id, ...gs], prev, tl)
      | Tile(t) =>
        let (l, r) = Tile.shapes(t);
        let acc =
          close(acc, bound, checking, gs, prev, ~l, ~next=Some(t.id));
        let acc = tile_deep_stale(t) ? Id.Set.add(acc, t.id) : acc;
        go(acc, r, true, [], Some(t.id), tl);
      | Projector(pr) =>
        let (l, r) = ProjectorCore.shapes(pr);
        let id = Piece.id(p);
        let acc = close(acc, bound, checking, gs, prev, ~l, ~next=Some(id));
        go(acc, r, true, [], Some(id), tl);
      }
    };
  go(Id.Set.empty, bound0, checking0, [], None, affix);
};

let split_by_matching = (id: Id.t): (t => Aba.t(t, Tile.t)) =>
  Aba.split(
    fun
    | Piece.Tile(t) when Id.equal(t.id, id) => Either.Second(t)
    | p => Either.First(p),
  );

let inner_regrout = (children: list(t)): list(t) =>
  List.map(~f=regrout((Nib.Shape.concave(), Nib.Shape.concave())), children);

let rec reassemble = (seg: t): t =>
  switch (incomplete_tiles(seg)) {
  | [] => seg
  | [t, ..._] =>
    switch (Aba.trim(split_by_matching(t.id, seg))) {
    | None => seg
    | Some((seg_l, match, seg_r)) =>
      let t = Tile.reassemble(match);
      let children = List.map(~f=reassemble, t.children);
      let children = inner_regrout(children);
      let p =
        Tile.to_piece({
          ...t,
          children,
        });
      seg_l @ [p, ...reassemble(seg_r)];
    }
  };

/* Label-based rescan: walk a segment left-to-right, and for each
 * standalone monotile whose token matches a missing shard of an
 * earlier incomplete tile, convert it into a committed shard of
 * that incomplete tile (giving it the incomplete tile's ID and label).
 *
 * This handles cases where delimiter association diverges from what
 * a full text reparse would produce — e.g., a standalone `->` that
 * should be associated with an earlier `fun` but wasn't during
 * initial left-to-right insertion.
 *
 * Call reassemble after to combine the newly-matched shards. */

/* Split multi-shard orphan tiles into individual singleton shards,
 * extracting children as flat segments between them. This allows
 * the main rescan to handle each shard independently for matching.
 * E.g. T([let,=,in],[1,2]) with child [1] becomes:
 *   T([let,=,in],[1]) ++ [1] ++ T([let,=,in],[2]) */
let presplit_orphans = (seg: t): t =>
  seg
  |> List.concat_map(
       ~f=
         fun
         | Piece.Tile(t)
             when !Tile.is_complete(t) && List.length(t.shards) > 1 => {
             let rec interleave = (shards, children) =>
               switch (shards) {
               | [] => []
               | [s] => [
                   Piece.Tile({
                     ...t,
                     shards: [s],
                     children: [],
                   }),
                 ]
               | [s, ...rest_s] =>
                 let singleton =
                   Piece.Tile({
                     ...t,
                     shards: [s],
                     children: [],
                   });
                 switch (children) {
                 | [c, ...rest_c] =>
                   [singleton, ...c] @ interleave(rest_s, rest_c)
                 | [] => [singleton, ...interleave(rest_s, [])]
                 };
               };
             interleave(t.shards, t.children);
           }
         | p => [p],
     );

/* also reports whether any token became a shard; if none did, callers
   can skip reassembly/remold/regrout and keep piece identity */
let rescan_converting = (seg: t): (t, bool) => {
  let has_incomplete =
    List.exists(
      ~f=
        p =>
          switch (p) {
          | Piece.Tile(t) => !Tile.is_complete(t)
          | _ => false
          },
      seg,
    );
  if (!has_incomplete) {
    (seg, false);
  } else {
    let any_converted = ref(false);
    /* Walk left-to-right with a STACK of expectation frames.
     * Each incomplete tile pushes a new frame with its missing shards.
     * Only the TOP frame is checked for matching.
     * When a match exhausts the top frame, pop to the previous one.
     *
     * Each frame tracks max_idx: the highest shard index matched so far.
     * A candidate match is only accepted if its shard index > max_idx,
     * enforcing that matches occur in label order (monotonicity). This
     * prevents e.g. `then` (idx 1) matching after `else` (idx 2) in
     * `if 1 else 2 then`. */
    let missing_entries = (t: Tile.t): list((Token.t, Tile.t)) =>
      Tile.right_missing_shards(t)
      |> List.filter_map(~f=(shard: Tile.t) =>
           switch (Tile.effective_label(shard)) {
           | [tok] => Some((tok, shard))
           | _ => None
           }
         );
    let shard_idx = (shard: Tile.t): int =>
      switch (shard.shards) {
      | [i] => i
      | _ => (-1)
      };
    /* frame = (entries, max_idx) where max_idx is the highest shard
     * index matched so far for this incomplete tile */
    let empty_frame = ([], (-1));
    let mk_frame = (t: Tile.t) => (missing_entries(t), Tile.r_shard(t));
    let rec go = (~frame=empty_frame, ~stack=[], seg: t): t =>
      switch (seg) {
      | [] => []
      | [hd, ...tl] =>
        switch (hd) {
        | Secondary(_)
        | Grout(_)
        | Projector(_) => [hd, ...go(~frame, ~stack, tl)]
        | Tile(t) =>
          let (entries, max_idx) = frame;
          if (List.length(t.shards) == 1) {
            /* Singleton tile (standalone monotile or orphaned shard):
             * try matching against the TOP frame first.
             * This handles both fresh standalone tokens (label length 1)
             * and orphaned shards from deleted forms (label length > 1),
             * enabling cross-form re-association (e.g. fix reusing fun's ->). */
            let tok = List.hd_exn(Tile.effective_label(t));
            switch (List.Assoc.find(entries, tok, ~equal=Poly.equal)) {
            | Some(target_shard) when shard_idx(target_shard) > max_idx =>
              let idx = shard_idx(target_shard);
              /* a presplit orphan re-matching its own tile's shard is
                 not a re-association: reassembly merges it straight back */
              if (!Id.equal(t.id, target_shard.id)) {
                any_converted := true;
              };
              let converted = Piece.Tile(target_shard);
              let entries =
                List.filter(~f=((k, _)) => !String.equal(k, tok), entries);
              /* If this frame is exhausted, pop to previous frame */
              let (frame, stack) =
                switch (entries, stack) {
                | ([], [prev, ...rest]) => (prev, rest)
                | _ => ((entries, max(max_idx, idx)), stack)
                };
              [converted, ...go(~frame, ~stack, tl)];
            | Some(_)
            | None =>
              if (!Tile.is_complete(t)) {
                /* Unmatched singleton incomplete tile: push its
                 * right-missing shards as a new frame */
                let new_frame = mk_frame(t);
                [hd, ...go(~frame=new_frame, ~stack=[frame, ...stack], tl)];
              } else {
                [hd, ...go(~frame, ~stack, tl)];
              }
            };
          } else if (!Tile.is_complete(t)) {
            /* Multi-shard incomplete tile: push new frame */
            let new_frame = mk_frame(t);
            [hd, ...go(~frame=new_frame, ~stack=[frame, ...stack], tl)];
          } else {
            [hd, ...go(~frame, ~stack, tl)];
          };
        }
      };
    let seg = go(seg);
    (seg, any_converted^);
  };
};

let rescan = (seg: t): t => fst(rescan_converting(seg));

let trim_f: (list(Base.piece) => list(Base.piece), Direction.t, t) => t =
    (trim_l, d, ps) => {
  switch (d) {
  | Left => ps |> trim_l
  | Right => ps |> List.rev |> trim_l |> List.rev
  };
};

let trim_secondary: (Direction.t, t) => t = (d, ps) => {
  /* Trims leading/trailing secondary */
  let rec trim_l = xs =>
    switch (xs) {
    | [] => []
    | [Piece.Secondary(_), ...xs] => trim_l(xs)
    | [_, ..._] => xs
    };
  trim_f(trim_l, d, ps);
};

let edge_shape_of = (d: Direction.t, ps: t): option(Nib.Shape.t) => {
  let trimmed = trim_secondary(d, ps);
  switch (d, List.hd(trimmed), List.last(trimmed)) {
  | (Right, _, Some(p)) => p |> Piece.shapes |> Option.map(~f=snd)
  | (Left, Some(p), _) => p |> Piece.shapes |> Option.map(~f=fst)
  | _ => None
  };
};

let edge_direction_of = (d: Direction.t, ps: t): option(Direction.t) =>
  Option.map(~f=Nib.Shape.absolute(d), edge_shape_of(d, ps));

let rec holes = (segment: t): list(Grout.t) =>
  List.concat_map(
    ~f=
      fun
      | Piece.Secondary(_)
      | Projector(_) => []
      | Tile(t) => List.concat_map(~f=holes, t.children)
      | Grout(g) => [g],
    segment,
  );

let rec ids = (s: t): list(Id.t) => List.concat_map(~f=ids_of_piece, s)
and ids_of_piece = (p: Piece.t): list(Id.t) =>
  switch (p) {
  | Tile(t) => [Piece.id(p), ...ids(List.concat(t.children))]
  | Grout(_)
  | Secondary(_)
  | Projector(_) => [Piece.id(p)]
  };

let first_string =
  fun
  | [] => "EMPTY"
  | [Piece.Secondary(w), ..._] => Secondary.get_string(w.content)
  | [Piece.Projector(_), ..._] => "PROJECTOR"
  | [Piece.Grout(_), ..._] => "?"
  | [Piece.Tile(t), ..._] => Tile.token(t, 0);

let last_string =
  fun
  | [] => "EMPTY"
  | xs =>
    switch (List.last_exn(xs)) {
    | Piece.Secondary(w) => Secondary.get_string(w.content)
    | Piece.Grout(_) => "?"
    | Piece.Projector(_) => "PROJECTOR"
    | Piece.Tile(t) => Tile.label(t) |> List.last_exn
    };

let sort_of = (skel: Skel.t, seg: t): Sort.t =>
  Skel.root(skel) |> Aba.first_a |> List.nth_exn(seg) |> Piece.sort |> fst;

let root_id = (skel: Skel.t, seg: t): Id.t =>
  skel |> Skel.root |> Util.Aba.first_a |> List.nth_exn(seg) |> Piece.id;

let rec deep_tile_complete = (seg: t): bool =>
  List.for_all(
    ~f=
      t =>
        Tile.is_complete(t)
        && List.for_all(~f=deep_tile_complete, t.children),
    tiles(seg),
  );

let mk_duo = (sort: Sort.t, seg: t): Piece.t =>
  Piece.mk_tile(Form.parens_form(sort), [seg]);

let parenthesize = (~sort: option(Sort.t)=?, seg: t): Piece.t => {
  /* If piece is anything other than a Tile, and override sort is not
   * specified, sort will be Any (see Piece.Sort) */
  let sort = Option.value(sort, ~default=sort_of(skel(seg), seg));
  mk_duo(sort, seg);
};

let unparenthesize = (seg: t): t =>
  switch (seg) {
  | [piece] => Piece.unparenthesize(piece)
  | _ => seg
  };

/* Split the leading run of space secondaries (not linebreaks) */
let split_space_run = (seg: t): (list(Piece.t), t) => {
  let rec go = (acc, seg: t) =>
    switch (seg) {
    | [p, ...rest] when Piece.is_space(p) => go([p, ...acc], rest)
    | _ => (List.rev(acc), seg)
    };
  go([], seg);
};

/* Deep search for the piece with the given id: its containing segment,
   its index within that segment, and the piece itself */
let rec find_ctx = (seg: t, id: Id.t): option((t, int, Piece.t)) => {
  let rec go = (i, ps: t): option((t, int, Piece.t)) =>
    switch (ps) {
    | [] => None
    | [p, ...rest] =>
      if (Id.equal(Piece.id(p), id)) {
        Some((seg, i, p));
      } else {
        let deeper =
          switch ((p: Piece.t)) {
          | Tile(t) => List.find_map(t.children, ~f=ch => find_ctx(ch, id))
          | _ => None
          };
        switch (deeper) {
        | Some(r) => Some(r)
        | None => go(i + 1, rest)
        };
      }
    };
  go(0, seg);
};

/* pointer-elementwise equality: caret moves rebuild the top-level list
   but reuse its pieces, so this cheaply tells moved from edited */
let ptr_eq = (a: t, b: t): bool => {
  let rec go = (xs, ys) =>
    switch (xs, ys) {
    | ([], []) => true
    | ([x, ...xs], [y, ...ys]) => phys_equal(x, y) && go(xs, ys)
    | _ => false
    };
  phys_equal(a, b) || go(a, b);
};

/* whether remolding [a] into [b] changed nothing: it keeps an unchanged
   tile's record, under a new piece, and every piece that is no tile */
let same_tiles = (a: t, b: t): bool => {
  let same = (p: Piece.t, q: Piece.t) =>
    switch (p, q) {
    | (Tile(t), Tile(u)) => phys_equal(t, u)
    | (Tile(_), Grout(_) | Secondary(_) | Projector(_))
    | (Grout(_) | Secondary(_) | Projector(_), Tile(_)) => false
    | (
        Grout(_) | Secondary(_) | Projector(_),
        Grout(_) | Secondary(_) | Projector(_),
      ) =>
      true
    };
  switch (List.for_all2(~f=same, a, b)) {
  | Ok(same) => same
  | Unequal_lengths => false
  };
};

/* the same program, ids included: [ptr_eq] but through the tiles above a
   caret, which every move re-zips as new objects. Walks only where the
   two don't share objects */
let rec same_program = (a: t, b: t): bool =>
  phys_equal(a, b)
  || (
    switch (a, b) {
    | ([], []) => true
    | ([x, ...xs], [y, ...ys]) =>
      same_program_piece(x, y) && same_program(xs, ys)
    | _ => false
    }
  )
and same_program_piece = (x: Piece.t, y: Piece.t): bool =>
  phys_equal(x, y)
  || (
    switch (x, y) {
    | (Tile(s), Tile(t)) =>
      Id.equal(s.id, t.id)
      && s.form == t.form
      && s.sort == t.sort
      && s.shards == t.shards
      && List.length(s.children) == List.length(t.children)
      && List.for_all2_exn(~f=same_program, s.children, t.children)
    | (Grout(g), Grout(h)) => g == h
    | (Secondary(w), Secondary(v)) => w == v
    /* conservative: a projector that isn't the same object counts as
       changed */
    | (Projector(_), Projector(_)) => false
    /* different kinds of piece */
    | (Tile(_) | Grout(_) | Secondary(_) | Projector(_), _) => false
    }
  );

/* Apply a segment-level transform top-down, recursing into the tile
   children of the transformed result. What [f] leaves alone comes back
   as the same objects, so identity-keyed caches still hit */
let rec map_deep = (f: t => t, seg: t): t => {
  let next = List.map(~f=map_deep_piece(f), f(seg));
  ptr_eq(seg, next) ? seg : next;
}
and map_deep_piece = (f: t => t, p: Piece.t): Piece.t =>
  switch (p) {
  | Tile(t) =>
    let children = List.map(~f=map_deep(f), t.children);
    List.for_all2_exn(~f=phys_equal, t.children, children)
      ? p
      : Piece.Tile({
          ...t,
          children,
        });
  | Grout(_)
  | Secondary(_)
  | Projector(_) => p
  };

/* what a positional scan may step over — the choice is load-bearing */
let skip_space = (p: Piece.t): bool => Piece.is_space(p);
let skip_secondary = (p: Piece.t): bool =>
  switch (p) {
  | Secondary(_) => true
  | _ => false
  };
let skip_secondary_and_grout = (p: Piece.t): bool =>
  switch (p) {
  | Secondary(_)
  | Grout(_) => true
  | _ => false
  };

/* First non-skipped piece at index >= i */
let next_content =
    (~skip: Piece.t => bool, seg: t, i: int): option((int, Piece.t)) => {
  let rec go = (j, ps: t) =>
    switch (ps) {
    | [] => None
    | [p, ...rest] => j < i || skip(p) ? go(j + 1, rest) : Some((j, p))
    };
  go(0, seg);
};

/* Last non-skipped piece at index < i */
let prev_content =
    (~skip: Piece.t => bool, seg: t, i: int): option((int, Piece.t)) => {
  let rec go = (j, best, ps: t) =>
    switch (ps) {
    | [] => best
    | [p, ...rest] =>
      j >= i ? best : go(j + 1, skip(p) ? best : Some((j, p)), rest)
    };
  go(0, None, seg);
};

let rec take_while_secondary = (seg: t): (t, t) =>
  switch (seg) {
  | [] => ([], [])
  | [Piece.Secondary(_) as p, ...rest] =>
    let (taken, remaining) = take_while_secondary(rest);
    ([p, ...taken], remaining);
  | rest => ([], rest)
  };

let padding_of = (seg: t): (t, t) => {
  let (left, rest) = take_while_secondary(seg);
  let (right, _) = take_while_secondary(List.rev(rest));
  (left, List.rev(right));
};

let is_padded = (seg: t): bool =>
  switch (padding_of(seg)) {
  | ([], []) => false
  | _ => true
  };

module IDs = {
  /* Assign new ids for every piece in segment */
  let rec replace = (seg: t): t => List.map(~f=replace_piece, seg)
  and replace_piece = (~id=?, p: Piece.t): Piece.t => {
    let id = Option.value(~default=Id.mk(), id);
    switch (p) {
    | Tile(t) =>
      Tile({
        ...t,
        children: List.map(~f=replace, t.children),
        id,
      })
    | Grout(grout) =>
      Grout({
        ...grout,
        id,
      })
    | Secondary(w) =>
      Secondary({
        ...w,
        id,
      })
    | Projector(p) =>
      /* Need to keep projector and contained piece id in-sync */
      let id = Id.mk();
      let syntax = replace_piece(~id, p.syntax);
      Projector({
        ...p,
        syntax,
        id,
      });
    };
  };

  /* Get all piece ids in the segment */
  let rec all = (seg: t): list(Id.t) => List.concat_map(~f=all_piece, seg)
  and all_piece = (p: Piece.t): list(Id.t) => {
    let id = Piece.id(p);
    switch (p) {
    | Tile(t) => [id, ...List.concat_map(~f=all, t.children)]
    | Grout(_)
    | Secondary(_) => [id]
    | Projector(p) => [id, ...all_piece(p.syntax)]
    };
  };
};

let to_string = Base.segment_to_string;

/* only with its `in`: an unfinished `let x =` runs on into what follows */
let is_in_tile = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) =>
    Tile.ends_with_in(t)
    && List.mem(t.shards, List.length(Tile.label(t)) - 1, ~equal=Int.equal)
  | _ => false
  };
/* top-level item slices: each ends with an `…in` tile or top-level `;`
   (the rest is the tail). Per-item completion's unit
   (CanonicalCompletion.complete_items). ItemSpans cuts at a subset of
   these (Test_ItemSpans) */
let top_items = (seg: t): list(t) => {
  let arr = Array.of_list(seg);
  let len = Array.length(arr);
  let slice = (a, b) => Array.to_list(Array.sub(arr, ~pos=a, ~len=b - a));
  let rec walk = (i, start, acc) =>
    if (i >= len) {
      start < len ? List.rev([slice(start, len), ...acc]) : List.rev(acc);
    } else if (is_in_tile(arr[i]) || Piece.is_semi(arr[i])) {
      walk(i + 1, i + 1, [slice(start, i + 1), ...acc]);
    } else {
      walk(i + 1, start, acc);
    };
  walk(0, 0, []);
};

/* [ptr_eq], but a secondary may be a new record equal to the old: the
   editor rewraps the whitespace an open tile reaches on every key */
let same_pieces = (a: t, b: t): bool => {
  let rec go = (xs, ys) =>
    switch (xs, ys) {
    | ([], []) => true
    | ([x, ...xs], [y, ...ys]) =>
      (phys_equal(x, y) || Piece.is_secondary(x) && x == y) && go(xs, ys)
    | _ => false
    };
  phys_equal(a, b) || go(a, b);
};

/* restore piece identity after a whole-segment rebuild: a rebuilt piece
   equal to [old]'s same-id piece becomes that old object. remold/regrout
   re-mint every piece, which would make pointer-keyed incremental layers
   O(program). also returns the unrestored (new or changed) ids: the
   dirty set for sparse regrout */
let restore_identity_dirty = (old: t, neu: t): (t, Id.Set.t) =>
  if (phys_equal(old, neu)) {
    (neu, Id.Set.empty);
  } else {
    let tbl = Hashtbl.create(~size=List.length(old) + 1, (module Id.Key));
    List.iter(~f=p => Hashtbl.set(tbl, ~key=Piece.id(p), ~data=p), old);
    let dirty = ref(Id.Set.empty);
    let restored =
      List.map(
        ~f=
          p =>
            switch (Hashtbl.find(tbl, Piece.id(p))) {
            | Some(o) when phys_equal(o, p) || Poly.equal(o, p) => o
            | _ =>
              dirty := Id.Set.add(dirty^, Piece.id(p));
              p;
            },
        neu,
      );
    (restored, dirty^);
  };

/* Secondary collection for outer secondary model.
   Collects (before, after) secondary runs for each term based on skeleton structure. */
module SecondaryCollection = {
  type secondary_runs = Language.IdTagged.IdTag.secondary_runs;
  type secondary_map = Id.Map.t(secondary_runs);

  /* a level as collection read it: its pieces, and its skel (Exp-sorted,
     as [skel]'s default) when it has one. Keyed by the level's first piece,
     so the parse after it can take them instead of again */
  type level = {
    l_seg: t,
    l_arr: array(Piece.t),
    l_skel: option(Skel.t),
  };
  type levels = Stdlib.Hashtbl.t(Id.t, level);

  /* a collection: where it records levels, and tiles whose children it
     leaves out (module bodies parsed per member, collected there) */
  type ctx = {
    levels,
    skip: Id.t => bool,
  };

  let record = (levels: levels, seg: t, arr: array(Piece.t), skel) =>
    switch (seg) {
    | [p, ..._] =>
      Stdlib.Hashtbl.replace(
        levels,
        Piece.id(p),
        {
          l_seg: seg,
          l_arr: arr,
          l_skel: skel,
        },
      )
    | [] => ()
    };

  /* Collect secondary pieces immediately before index `idx` in segment */
  let collect_before = (arr: array(Piece.t), idx: int): list(Secondary.t) => {
    /* Walk backwards from idx-1, collecting consecutive secondary pieces */
    let rec go = (i, acc) =>
      if (i < 0) {
        acc;
      } else {
        switch (arr[i]) {
        | Piece.Secondary(s) => go(i - 1, [s, ...acc])
        | Tile(_)
        | Grout(_)
        | Projector(_) => acc
        };
      };
    go(idx - 1, []);
  };

  /* Collect secondary pieces immediately after index `idx` in segment */
  let collect_after = (arr: array(Piece.t), idx: int): list(Secondary.t) => {
    let len = Array.length(arr);
    let rec go = (i, acc) =>
      if (i >= len) {
        List.rev(acc);
      } else {
        switch (arr[i]) {
        | Piece.Secondary(s) => go(i + 1, [s, ...acc])
        | Tile(_)
        | Grout(_)
        | Projector(_) => List.rev(acc)
        };
      };
    go(idx + 1, []);
  };

  /* Get the representative ID for a piece (used as the key in the map) */
  let piece_id = (arr: array(Piece.t), idx: int): option(Id.t) =>
    idx < 0 || idx >= Array.length(arr)
      ? None
      : (
        switch (arr[idx]) {
        | Piece.Tile(t) => Some(t.id)
        | Piece.Projector(p) => Some(p.id)
        | Piece.Grout(g) => Some(g.id)
        | Piece.Secondary(_) => None
        }
      );

  /* Collect secondary from a segment by directly walking through pieces.
     This handles segments with embedded Secondary pieces (like projector children)
     where skel() would throw Input_contains_secondary. */
  let rec collect_from_seg_direct =
          (ctx: ctx, arr: array(Piece.t), acc: secondary_map): secondary_map => {
    let acc = ref(acc);
    Array.iteri(
      ~f=
        (idx, piece: Piece.t) =>
          if (!Piece.is_secondary(piece)) {
            let before = collect_before(arr, idx);
            let after = collect_after(arr, idx);
            switch (piece) {
            | Piece.Tile({ id, children, _ }) =>
              /* Add secondary for this tile and recurse into children */
              acc :=
                List.fold_left(
                  ~f=
                    (acc, child_seg) =>
                      collect_from_seg(ctx, child_seg, acc),
                  ~init=Id.Map.set(acc^, ~key=id, ~data=(before, after)),
                  ctx.skip(id) ? [] : children,
                )
            | Piece.Projector({ id, syntax, _ }) =>
              /* Add secondary for projector and recurse into its content */
              let inner_seg = Piece.unparenthesize(syntax);
              acc :=
                collect_from_seg(
                  ctx,
                  inner_seg,
                  Id.Map.set(acc^, ~key=id, ~data=(before, after)),
                );
            | Piece.Grout({ id, _ }) =>
              acc := Id.Map.set(acc^, ~key=id, ~data=(before, after))
            | Piece.Secondary(_) => ()
            };
          },
      arr,
    );
    acc^;
  }

  /* Recursively collect secondary from a segment (for compound tile children).
     Falls back to direct collection when the segment contains Secondary pieces. */
  and collect_from_seg =
      (ctx: ctx, child_seg: t, acc: secondary_map): secondary_map => {
    let arr = Array.of_list(child_seg);
    switch (skel(child_seg)) {
    | sk =>
      record(ctx.levels, child_seg, arr, Some(sk));
      collect_from_skel(ctx, arr, sk, acc);
    | exception Skel.Nonconvex_segment =>
      record(ctx.levels, child_seg, arr, None);
      acc;
    | exception Skel.Input_contains_secondary =>
      /* Segment has embedded Secondary pieces, use direct collection */
      record(ctx.levels, child_seg, arr, None);
      collect_from_seg_direct(ctx, arr, acc);
    };
  }
  /* Recursively collect secondary for all terms in the skeleton.

     IMPORTANT: To avoid duplication, we use selective collection based on
     skeleton node type. The issue is that compound nodes (Bin, Pre, Post)
     have range boundaries that coincide with their children's boundaries.
     If both parent and child collect at the same position, we get duplicates.

     Solution - collect based on which boundaries are "owned" by this node:
     - Op (leaf): both before and after (no children to conflict with)
     - Bin: neither (before = left child's before, after = right child's after)
     - Pre: before only (after = operand's after)
     - Post: after only (before = operand's before)

     This ensures each piece of secondary is collected exactly once. */
  and collect_from_skel =
      (ctx: ctx, arr: array(Piece.t), skel: Skel.t, acc: secondary_map)
      : secondary_map => {
    let (start_idx, end_idx) = Skel.range(skel);

    /* Determine which boundaries this node "owns" based on skeleton type */
    let (collect_before_boundary, collect_after_boundary) =
      switch (skel) {
      | Skel.Op(_) => (true, true) /* Leaves own both boundaries */
      | Skel.Pre(_, _) => (true, false) /* Pre owns before (operator), not after (operand) */
      | Skel.Post(_, _) => (false, true) /* Post owns after (operator), not before (operand) */
      | Skel.Bin(_, _, _) => (false, false) /* Bin owns neither (both are operands) */
      };

    let before =
      collect_before_boundary ? collect_before(arr, start_idx) : [];
    let after = collect_after_boundary ? collect_after(arr, end_idx) : [];

    /* Add secondary for the root pieces of this skeleton node */
    let root = Skel.root(skel);
    let root_indices = Aba.get_as(root);
    let acc =
      switch (root_indices) {
      | [first_idx, ..._] =>
        switch (piece_id(arr, first_idx)) {
        | Some(id) => Id.Map.set(acc, ~key=id, ~data=(before, after))
        | None => acc
        }
      | [] => acc
      };

    /* Process children segments of compound tiles.
       For tiles like Let, Fun, etc., the children are in separate segments
       inside the tile's `children` field. We need to collect secondary from
       those segments too. */
    let acc =
      List.fold_left(
        ~f=
          (acc, idx) =>
            switch (
              idx < 0 || idx >= Array.length(arr) ? None : Some(arr[idx])
            ) {
            | Some(Piece.Tile({ id, children, _ })) when !ctx.skip(id) =>
              List.fold_left(
                ~f=(acc, child_seg) => collect_from_seg(ctx, child_seg, acc),
                ~init=acc,
                children,
              )
            | Some(Piece.Projector({ syntax, _ })) =>
              /* Projectors wrap their content in parentheses. Extract the inner
                 segment and recursively collect secondary from it. */
              let inner_seg = Piece.unparenthesize(syntax);
              collect_from_seg(ctx, inner_seg, acc);
            /* a skipped tile's children are left out */
            | Some(Piece.Tile(_))
            | None
            | Some(Piece.Grout(_) | Piece.Secondary(_)) => acc
            },
        ~init=acc,
        root_indices,
      );

    /* Process children of this skeleton node (operands between operators) */
    let children = Aba.get_bs(root);
    let acc =
      List.fold_left(
        ~f=(acc, child) => collect_from_skel(ctx, arr, child, acc),
        ~init=acc,
        children,
      );

    /* Process left/right sub-skeletons for Pre/Post/Bin */
    switch (skel) {
    | Skel.Op(_) => acc
    | Skel.Pre(_, right) => collect_from_skel(ctx, arr, right, acc)
    | Skel.Post(left, _) => collect_from_skel(ctx, arr, left, acc)
    | Skel.Bin(left, _, right) =>
      let acc = collect_from_skel(ctx, arr, left, acc);
      collect_from_skel(ctx, arr, right, acc);
    };
  };

  /* Main entry point: collect outer secondary for all terms in segment.
     [levels] receives every level read on the way; [skel] is the top
     level's, if the caller has it; [skip]'s tiles' children are left out */
  let collect =
      (
        ~levels: levels,
        ~skip: Id.t => bool=_ => false,
        ~skel as top=?,
        seg: t,
      )
      : secondary_map => {
    let ctx = {
      levels,
      skip,
    };
    let arr = Array.of_list(seg);
    switch (
      switch (top) {
      | Some(sk) => sk
      | None => skel(seg)
      }
    ) {
    | sk =>
      record(levels, seg, arr, Some(sk));
      collect_from_skel(ctx, arr, sk, Id.Map.empty);
    | exception Skel.Nonconvex_segment
    | exception Skel.Input_contains_secondary =>
      record(levels, seg, arr, None);
      Id.Map.empty;
    };
  };
};
