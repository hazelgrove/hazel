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

let tiles =
  List.filter_map(
    ~f=
      fun
      | Piece.Tile(t) => Some(t)
      | _ => None,
  );

/* [incomplete_tiles_deep] with a memo per top-level piece: a piece's own is
   context-free, and an edit leaves most pieces as they were */
let incomplete_tiles_memo: Swept.t(Id.t, (Piece.t, list(Tile.t))) =
  Swept.mk();

let incomplete_tiles_incr = (seg: t): list(Tile.t) => {
  Swept.next_pass(incomplete_tiles_memo);
  List.concat_map(
    seg,
    ~f=
      fun
      | Piece.Tile({ id, _ }) as p =>
        switch (Swept.find_opt(incomplete_tiles_memo, id)) {
        | Some((p', tiles)) when phys_equal(p', p) => tiles
        | _ =>
          let tiles = incomplete_tiles_deep([p]);
          Swept.replace(incomplete_tiles_memo, id, (p, tiles));
          tiles;
        }
      | Grout(_)
      | Secondary(_)
      | Projector(_) => [],
  );
};

let global_missing_shards_incr = (seg: t): list(Tile.t) =>
  seg |> incomplete_tiles_incr |> incomplete_tiles_to_missing_shards;

let convex_grout =
  List.filter_map(
    ~f=
      fun
      | Piece.Grout(g) when g.shape == Convex => Some(g)
      | _ => None,
  );

let snoc = (tiles, tile) => tiles @ [tile];

/* The shape at the caret's end of an affix on its [d] side; [r] is the shape
   at the other end, and the answer if no piece has one. */
let shape_affix = (d: Direction.t, affix: t, r: Nib.Shape.t): Nib.Shape.t =>
  List.fold(d == Left ? affix : List.rev(affix), ~init=r, ~f=(s, p) =>
    switch (Piece.shapes(p)) {
    | Some((l, r)) => d == Left ? r : l
    | None => s
    }
  );

/* The shape a label takes after this tile, when a label belongs on its right,
   as after `.` or a tuple's `=`. */
let label_on_right = (t: Tile.t): option(Nib.Shape.t) =>
  switch (Tile.nibs(t)) {
  | (_, { shape: Concave(_) as shape, sort: Label }) => Some(shape)
  | (_, { shape: Convex, sort: Label })
  | (
      _,
      {
        sort: Drv(_) | Any | Pat | Typ | TPat | Rul | Exp | Mod | Sig | MPat,
        _,
      },
    ) =>
    None
  };

/* Whether a labeled-tuple `=` takes an operand with `shape` to its left */
let label_fits_after = (shape: Nib.Shape.t): bool =>
  switch (shape) {
  | Concave(left) =>
    Precedence.right_takes_operand(~left, ~right=Precedence.lab)
  | Convex => false
  };

/* A tile that has no form at the sort of its segment stays as it is, unless it
   is molded as a label: only a dot or a labeled-tuple `=` makes it one, so it
   gets the form its text would have if it were typed there. For the sorts at
   which a label's text may have no form: names, `_`, quoted labels and holes all
   have one in expressions, patterns and types. */
let without_form = (sort: Sort.t, t: Tile.t): Tile.t =>
  if (Sort.equal(Tile.mold(t).out, Label)) {
    let (form, sort) = Form.classify_label(sort, Tile.label(t));
    {
      ...t,
      form,
      sort,
    };
  } else {
    t;
  };

/* The tiles of [seg] that are a mid-form keyword's proper prefix (`t` of
   `then`, `te` of `test`) as the first content of their line, where no open form
   before them, nor [owed], expects that keyword: those with the placeholder
   operator mold of such a prefix, and those already [pinned]. In
   [remold_level] they take their operand form, so they start something new as
   any variable there does, rather than continuing the line above. */
let fresh_line_prefixes =
    (~owed: list(Token.t), ~pinned: Id.Set.t, seg: t): Id.Set.t => {
  let is_prefix = (t: Tile.t) =>
    Id.Set.mem(pinned, t.id)
    || (
      switch (t.form) {
      | TokInfix(tok) =>
        Token.is_potential_operand(tok)
        && List.mem(
             Form.remold_candidates([tok], t.sort),
             (Form.Tok(tok), t.sort),
             ~equal=Poly.equal,
           )
      | Tok(_)
      | Compound(_) => false
      }
    );
  /* [expected]: the keywords that the forms so far wait for */
  let rec go = (~expected, found, fresh, ps: t) =>
    switch (ps) {
    | [] => found
    | [p, ...ps] when Piece.is_linebreak(p) =>
      go(~expected, found, true, ps)
    | [Secondary(_) as p, ...ps] when Piece.is_space(p) =>
      go(~expected, found, fresh, ps)
    | [Grout(_), ...ps] => go(~expected, found, fresh, ps)
    | [Tile(t), ...ps]
        when
          fresh
          && is_prefix(t)
          && !List.exists(~f=Tile.begins_token(t), expected) =>
      go(~expected, Id.Set.add(found, t.id), false, ps)
    | [Tile(t), ...ps] =>
      let r = Tile.r_shard(t);
      let missing =
        Tile.missing_shard_indices(t)
        |> List.filter(~f=i => i > r)
        |> List.map(~f=Tile.token(t));
      go(~expected=missing @ expected, found, false, ps);
    | [Secondary(_) | Projector(_), ...ps] => go(~expected, found, false, ps)
    };
  go(~expected=owed, Id.Set.empty, false, seg);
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

/* The [remold_*] functions go over a segment with [acc], what is already
   remolded, last piece first. Each recursion along the segment is a tail call:
   a segment can have tens of thousands of pieces, and a browser's stack does
   not take that many frames. A [_uni] function stops at the first tile its
   sort does not have, and also returns the shape there and the rest. */
let rec remold = (~shape=Nib.Shape.concave(), seg: t, s: Sort.t): t =>
  List.rev(remold_onto([], shape, seg, s))
and remold_onto = (acc: t, shape, seg: t, s: Sort.t): t =>
  switch (s) {
  | Drv(_) => remold_template(s, acc, shape, seg)
  | Any => List.rev_append(seg, acc)
  | Typ => remold_typ(acc, shape, seg)
  | Pat => remold_pat(acc, shape, seg)
  | Exp => remold_exp(acc, shape, seg)
  | Rul => remold_rul(acc, shape, seg)
  | TPat => remold_tpat(acc, shape, seg)
  | Mod => remold_mod(acc, shape, seg)
  | Sig => remold_sig(acc, shape, seg)
  | MPat => remold_mpat(acc, shape, seg)
  | Label =>
    let (acc, _, rest) = remold_label_uni(acc, shape, seg);
    List.rev_append(rest, acc);
  }
/* Remolding runs left to right, but a tuple label is only known to be one
   once the `=` after it is seen: look one piece ahead and mold the operand
   as a Label when a labeled-tuple `=` follows and takes the operand from
   what is to its left (`shape`), as in `(x = 1)` but not `(y + x = 1)`.
   Grout is looked past too: between an operand and an infix `=` it can
   only be left over from an edit, as in deleting `+ y` from `(x + y=1)`,
   and the regrout after this remold removes it. */
and remold_operand =
    (sort: Sort.t, shape: Nib.Shape.t, t: Tile.t, rest: t): option(Tile.t) => {
  let as_label =
    labels_operand(shape, rest) ? remold_tile(Label, shape, t) : None;
  switch (as_label) {
  | Some(_) => as_label
  | None => remold_tile(sort, shape, t)
  };
}
/* Whether an operand with `shape` to its left and `rest` to its right is a
   tuple label: a labeled-tuple `=` follows and takes it */
and labels_operand = (shape: Nib.Shape.t, rest: t): bool => {
  let rec precedes_tuple_label_eq =
    fun
    | [Piece.Secondary(_) | Piece.Grout(_), ...tl] =>
      precedes_tuple_label_eq(tl)
    | [Piece.Tile(t), ..._] => Tile.has_label_of(t, TupleLabeled)
    | [Piece.Projector(_), ..._]
    | [] => false;
  label_fits_after(shape) && precedes_tuple_label_eq(rest);
}
/* Whether a Label-molded tile in `seg` has lost what made it a label: a
   `.` before it or a labeled-tuple `=` after it, as when typing `>` turns
   the `=` of `| A =` into the rule's `=>`. `left` is the nib of the tile
   before, as remolding sees it. */
and has_stale_label = (~left: option(Nib.t)=None, seg: t): bool =>
  switch (seg) {
  | [] => false
  | [Secondary(_) | Grout(_), ...tl] => has_stale_label(~left, tl)
  | [Projector(p), ...tl] =>
    /* A projector has no sort of its own */
    has_stale_label(
      ~left=
        Some({
          shape: snd(ProjectorCore.shapes(p)),
          sort: Any,
        }),
      tl,
    )
  | [Tile(t), ...tl] =>
    let stale =
      Sort.equal(Tile.mold(t).out, Label)
      && (
        switch (left) {
        | Some({ sort: Label, shape: Concave(_) }) => false
        | Some({ shape, _ }) => !labels_operand(shape, tl)
        | None => !labels_operand(Nib.Shape.concave(), tl)
        }
      );
    stale || has_stale_label(~left=Some(snd(Tile.nibs(t))), tl);
  }
/* What [t], just remolded, has on its right when that is a label, and the
   shape after it. [acc] has [t] already. */
and remold_label_after = (acc: t, t: Tile.t, tl: t): (t, Nib.Shape.t, t) =>
  switch (label_on_right(t)) {
  | Some(shape) => remold_label_uni(acc, shape, tl)
  | None => (acc, snd(Tile.shapes(t)), tl)
  }
/* A label is a single operand: mold the first piece as a Label and hand
   back the rest. */
and remold_label_uni = (acc: t, shape, seg: t): (t, Nib.Shape.t, t) =>
  switch (seg) {
  | [] => (acc, shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    /* A concave grout before the label can only be left over from an
       edit, as in deleting `b +` from `e.b + a`; regrouting removes it */
    | Secondary(_)
    | Grout({ shape: Concave, _ }) =>
      remold_label_uni([hd, ...acc], shape, tl)
    | Grout({ shape: Convex, _ } as g) =>
      /* An empty label right before an operand is left over too, as in
         deleting `+` from `e. + a`, or, with an operator's hole between them,
         `)` from `(e.) a`: the operand is the label */
      let rec operand_follows = (
        fun
        | [Piece.Secondary(_) | Piece.Grout({ shape: Concave, _ }), ...tl] =>
          operand_follows(tl)
        | [Piece.Tile(t), ..._] =>
          Option.is_some(remold_tile(Label, shape, t))
        | [Piece.Grout({ shape: Convex, _ }) | Piece.Projector(_), ..._]
        | [] => false
      );
      operand_follows(tl)
        ? remold_label_uni([hd, ...acc], shape, tl)
        : ([hd, ...acc], snd(Grout.shapes(g)), tl);
    | Projector(_) => (acc, shape, seg)
    | Tile(t) =>
      switch (remold_tile(Label, shape, t)) {
      | Some(t) => ([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
      | None => (acc, shape, seg)
      }
    }
  }
/* After a tile with its right end missing, all the rest is its child. */
and remold_unclosed = (acc: t, t: Tile.t, tl: t): (t, Nib.Shape.t, t) => {
  let (_, r) = Tile.nibs(t);
  let remolded = remold(~shape=r.shape, tl, r.sort);
  let shape = shape_affix(Left, remolded, r.shape);
  (List.rev_append(remolded, [Tile(t), ...acc]), shape, []);
}
/* What follows a tile that still owes shards is its next child, and is
   remolded in that child's sort: `x : T` typed after a `let` that owes its `=`
   is a pattern, whatever came before the `let`. */
and remold_owed = (acc: t, t: Tile.t, tl: t): t => {
  let (_, r) = Tile.nibs(t);
  remold_onto([Tile(t), ...acc], r.shape, tl, r.sort);
}
/* A whole level, as [remold], with each fresh-line prefix in its operand
   form: the level is remolded with a variable in its place that begins no
   keyword, so that what is around it is molded as around any variable */
and remold_level = (~shape=?, ~owed: list(Token.t), seg: t, s: Sort.t): t => {
  let rec go = (pinned: Id.Set.t) => {
    let hold = (originals, p: Piece.t) =>
      switch (p) {
      | Tile(t) when Id.Set.mem(pinned, t.id) => (
          Id.Map.set(originals, ~key=t.id, ~data=t),
          Piece.Tile({
            ...t,
            form: Tok("x"),
          }),
        )
      | Tile(_)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => (originals, p)
      };
    let restore = (originals, p: Piece.t) =>
      switch (p) {
      | Tile({ id, sort, _ }) when Id.Map.mem(originals, id) =>
        let t: Tile.t = Id.Map.find_exn(originals, id);
        let form = Form.Tok(Tile.token(t, 0));
        Piece.Tile(
          Form.equal(t.form, form) && Sort.equal(t.sort, sort)
            ? t
            : {
              ...t,
              form,
              sort,
            },
        );
      | Tile(_)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => p
      };
    let r =
      if (Id.Set.is_empty(pinned)) {
        remold(~shape?, seg, s);
      } else {
        let (originals, held) =
          List.fold_map(~f=hold, ~init=Id.Map.empty, seg);
        List.map(~f=restore(originals), remold(~shape?, held, s));
      };
    /* Each pass decides anew: with one prefix an operand, the next may read as
       a prefix where it read as an operand, and a `let` below may be another
       form, which expects its `in`. What is before a prefix decides about it,
       so the first ones are settled first, and this ends. */
    let fresh = fresh_line_prefixes(~owed, ~pinned, r);
    Id.Set.equal(fresh, pinned) ? r : go(fresh);
  };
  go(Id.Set.empty);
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
      let shards = List.init(List.length(t.shards), ~f=Fun.id);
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
  /* An edit can take from a label what made it one without changing the sort
     of the child it is in: a labeled-tuple `=` becomes part of a shard (`| A =`
     of `| A =>`), or parentheses close between the label and its `=`. */
  let children =
    List.fold_right(
      ~f=
        ((l, child, r), children) => {
          let child =
            if (l
                + 1 == r
                && (
                  List.nth_exn(remolded_mold.in_, l)
                  != List.nth_exn(orig_mold.in_, l)
                  || has_stale_label(child)
                )) {
              /* the child's next shard is present, so [t] owes nothing
                 between them */
              remold_level(
                ~owed=[],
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
  /* Keep a tile when neither its mold nor any child changed. Even a
     same-sort child can need a remold (a stale label, above). */
  Tile.same_shape(remolded, t)
  && List.for_all2_exn(~f=phys_equal, children, t.children)
    ? t
    : {
      ...remolded,
      children,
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

and remold_template = (sort: Sort.t, acc: t, shape, seg: t): t => {
  let subsort = subsort_of(sort);
  switch (seg) {
  | [] => acc
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_template(sort, [hd, ...acc], shape, tl)
    | Projector(p) =>
      remold_template(sort, [hd, ...acc], snd(ProjectorCore.shapes(p)), tl)
    | Tile(t) =>
      switch (remold_tile(sort, shape, t)) {
      | None =>
        let t = without_form(sort, t);
        remold_template(sort, [Tile(t), ...acc], snd(Tile.shapes(t)), tl);
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: sort' })
            when List.mem(subsort, sort', ~equal=Poly.equal) =>
          let (acc, shape, rest) =
            remold_template_uni(sort', [Tile(t), ...acc], shape, tl);
          remold_template(sort, acc, shape, rest);
        | _ =>
          remold_template(
            sort,
            [Tile(t), ...acc],
            snd(Tile.shapes(t)),
            tl,
          )
        }
      }
    }
  };
}
and remold_template_uni =
    (sort: Sort.t, acc: t, shape, seg: t): (t, Nib.Shape.t, t) => {
  let subsort = subsort_of(sort);
  switch (seg) {
  | [] => (acc, shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_template_uni(sort, [hd, ...acc], shape, tl)
    | Projector(p) =>
      remold_template_uni(
        sort,
        [hd, ...acc],
        snd(ProjectorCore.shapes(p)),
        tl,
      )
    | Tile(t) =>
      switch (remold_tile(sort, shape, t)) {
      | None => (acc, shape, seg)
      | Some(t) when !Tile.has_end(Right, t) => remold_unclosed(acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: sort' })
            when List.mem(subsort, sort', ~equal=Poly.equal) =>
          let (acc, shape, rest) =
            remold_template_uni(sort', [Tile(t), ...acc], shape, tl);
          remold_template_uni(sort, acc, shape, rest);
        | _ =>
          remold_template_uni(
            sort,
            [Tile(t), ...acc],
            snd(Tile.shapes(t)),
            tl,
          )
        }
      }
    }
  };
}
and remold_typ = (acc: t, shape, seg: t): t =>
  switch (seg) {
  | [] => acc
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_typ([hd, ...acc], shape, tl)
    | Projector(p) =>
      remold_typ([hd, ...acc], snd(ProjectorCore.shapes(p)), tl)
    | Tile(t) =>
      switch (remold_operand(Typ, shape, t, tl)) {
      | None when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
      | None => remold_typ([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
      | Some(t) when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
      | Some(t) =>
        let (acc, shape, rest) =
          remold_label_after([Tile(t), ...acc], t, tl);
        remold_typ(acc, shape, rest);
      }
    }
  }
and remold_typ_uni =
    (acc: t, shape, seg: t, parent_sorts): (t, Nib.Shape.t, t) =>
  switch (seg) {
  | [] => (acc, shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_typ_uni([hd, ...acc], shape, tl, parent_sorts)
    | Projector(p) =>
      remold_typ_uni(
        [hd, ...acc],
        snd(ProjectorCore.shapes(p)),
        tl,
        parent_sorts,
      )
    | Tile(t) when heads_member_of(parent_sorts, t) => (acc, shape, seg)
    | Tile(t) =>
      /* What is no type is the parent's: the `;` of `type T = Int;` is a
         ModSeq or SigSeq */
      switch (remold_operand(Typ, shape, t, tl)) {
      | None => (acc, shape, seg)
      | Some(t) when !Tile.has_end(Right, t) => remold_unclosed(acc, t, tl)
      | Some(t)
          when
            Tile.has_label_of(t, Comma)
            || Tile.has_label_of(t, Plus)
            && List.exists(~f=y => Sort.equal(Sort.Exp, y), parent_sorts) => (
          acc,
          shape,
          seg,
        )
      | Some(t) =>
        let (acc, shape, rest) =
          remold_label_after([Tile(t), ...acc], t, tl);
        remold_typ_uni(acc, shape, rest, parent_sorts);
      }
    }
  }
and remold_pat_uni =
    (acc: t, shape, seg: t, parent_sorts): (t, Nib.Shape.t, t) =>
  switch (seg) {
  | [] => (acc, shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_pat_uni([hd, ...acc], shape, tl, parent_sorts)
    | Projector(p) =>
      remold_pat_uni(
        [hd, ...acc],
        snd(ProjectorCore.shapes(p)),
        tl,
        parent_sorts,
      )
    | Tile(t) when heads_member_of(parent_sorts, t) => (acc, shape, seg)
    | Tile(t) =>
      switch (remold_operand(Pat, shape, t, tl)) {
      | None => (acc, shape, seg)
      | Some(t) when !Tile.has_end(Right, t) => remold_unclosed(acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Typ }) =>
          let (acc, shape, rest) =
            remold_typ_uni(
              [Tile(t), ...acc],
              shape,
              tl,
              [Sort.Pat, ...parent_sorts],
            );
          remold_pat_uni(acc, shape, rest, parent_sorts);
        | _ =>
          remold_pat_uni(
            [Tile(t), ...acc],
            snd(Tile.shapes(t)),
            tl,
            parent_sorts,
          )
        }
      }
    }
  }
and remold_pat = (acc: t, shape, seg: t): t =>
  switch (seg) {
  | [] => acc
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_pat([hd, ...acc], shape, tl)
    | Projector(p) =>
      remold_pat([hd, ...acc], snd(ProjectorCore.shapes(p)), tl)
    | Tile(t) =>
      switch (remold_operand(Pat, shape, t, tl)) {
      | None when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
      | None => remold_pat([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
      | Some(t) when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Typ }) =>
          let (acc, shape, rest) =
            remold_typ_uni([Tile(t), ...acc], shape, tl, [Sort.Pat]);
          remold_pat(acc, shape, rest);
        | _ => remold_pat([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
        }
      }
    }
  }
and remold_tpat_uni =
    (acc: t, shape, seg: t, parent_sorts): (t, Nib.Shape.t, t) =>
  switch (seg) {
  | [] => (acc, shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_tpat_uni([hd, ...acc], shape, tl, parent_sorts)
    | Projector(p) =>
      remold_tpat_uni(
        [hd, ...acc],
        snd(ProjectorCore.shapes(p)),
        tl,
        parent_sorts,
      )
    | Tile(t) =>
      switch (remold_tile(TPat, shape, t)) {
      | None => (acc, shape, seg)
      | Some(t) when !Tile.has_end(Right, t) => remold_unclosed(acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | _ =>
          remold_tpat_uni(
            [Tile(t), ...acc],
            snd(Tile.shapes(t)),
            tl,
            parent_sorts,
          )
        }
      }
    }
  }
and remold_tpat = (acc: t, shape, seg: t): t =>
  switch (seg) {
  | [] => acc
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_tpat([hd, ...acc], shape, tl)
    | Projector(p) =>
      remold_tpat([hd, ...acc], snd(ProjectorCore.shapes(p)), tl)
    | Tile(t) =>
      switch (remold_tile(TPat, shape, t)) {
      | None when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
      | None =>
        let t = without_form(TPat, t);
        remold_tpat([Tile(t), ...acc], snd(Tile.shapes(t)), tl);
      | Some(t) when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Typ }) =>
          let (acc, shape, rest) =
            remold_typ_uni([Tile(t), ...acc], shape, tl, [Sort.TPat]);
          remold_tpat(acc, shape, rest);
        | _ => remold_tpat([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
        }
      }
    }
  }
and remold_exp_uni =
    (acc: t, shape, seg: t, parent_sorts): (t, Nib.Shape.t, t) =>
  switch (seg) {
  | [] => (acc, shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_exp_uni([hd, ...acc], shape, tl, parent_sorts)
    | Projector(p) =>
      remold_exp_uni(
        [hd, ...acc],
        snd(ProjectorCore.shapes(p)),
        tl,
        parent_sorts,
      )
    | Tile(t) =>
      switch (remold_operand(Exp, shape, t, tl)) {
      | None => (acc, shape, seg)
      | Some(t) when !Tile.has_end(Right, t) => remold_unclosed(acc, t, tl)
      /* If we encounter ; and Mod is a parent sort, return to let Mod handle it as ModSeq.
         NOTE: This creates a grammatical ambiguity - we're prioritizing ModSeq over CellJoin
         when inside a module context. This may not always be desired if someone wants an
         expression-level sequence inside a module. Future consideration: may want to remove
         Exp-level semicolon entirely or find a more principled disambiguation approach. */
      | Some(t)
          when
            Tile.is_semi(t)
            && List.exists(~f=Sort.equal(Sort.Mod), parent_sorts) => (
          acc,
          shape,
          seg,
        )
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: TPat }) =>
          let (acc, shape, rest) =
            remold_tpat_uni(
              [Tile(t), ...acc],
              shape,
              tl,
              [Sort.Exp, ...parent_sorts],
            );
          remold_exp_uni(acc, shape, rest, parent_sorts);
        | (_, { shape, sort: Pat }) =>
          let (acc, shape, rest) =
            remold_pat_uni(
              [Tile(t), ...acc],
              shape,
              tl,
              [Sort.Exp, ...parent_sorts],
            );
          remold_exp_uni(acc, shape, rest, parent_sorts);
        | (_, { shape, sort: Typ }) =>
          let (acc, shape, rest) =
            remold_typ_uni(
              [Tile(t), ...acc],
              shape,
              tl,
              [Sort.Exp, ...parent_sorts],
            );
          remold_exp_uni(acc, shape, rest, parent_sorts);
        | (_, { shape, sort: Rul }) =>
          // TODO review short circuit
          ([Tile(t), ...acc], shape, tl)
        | (_, { shape, sort: Drv(_) as sort }) =>
          let (acc, shape, rest) =
            remold_template_uni(sort, [Tile(t), ...acc], shape, tl);
          remold_exp_uni(acc, shape, rest, []);
        | (_, { shape: Concave(_) as shape, sort: Label }) =>
          let (acc, shape, rest) =
            remold_label_uni([Tile(t), ...acc], shape, tl);
          remold_exp_uni(acc, shape, rest, parent_sorts);
        | (_, { shape: Convex, sort: Label })
        | (_, { sort: Any | Exp | Mod | Sig | MPat, _ }) =>
          remold_exp_uni(
            [Tile(t), ...acc],
            snd(Tile.shapes(t)),
            tl,
            parent_sorts,
          )
        }
      }
    }
  }
and remold_rul = (acc: t, shape, seg: t): t =>
  switch (seg) {
  | [] => acc
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_rul([hd, ...acc], shape, tl)
    | Projector(p) =>
      remold_rul([hd, ...acc], snd(ProjectorCore.shapes(p)), tl)
    | Tile(t) =>
      switch (remold_tile(Rul, shape, t)) {
      | Some(t) when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Exp }) =>
          let (acc, shape, rest) =
            remold_exp_uni([Tile(t), ...acc], shape, tl, [Sort.Rul]);
          remold_rul(acc, shape, rest);
        | (_, { shape, sort: Pat }) =>
          let (acc, shape, rest) =
            remold_pat_uni([Tile(t), ...acc], shape, tl, [Sort.Rul]);
          // TODO(d) continuing onto rule might not be right right...
          remold_rul(acc, shape, rest);
        | _ => failwith("remold_rul unexpected")
        }
      | None =>
        // TODO: not sure whether we should add Rul to parent_sorts here
        switch (remold_exp_uni([], shape, seg, [])) {
        /* a member's `let` that still owes its `=`, below a `case` without its
           `end` */
        | ([], _, _) when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
        | ([], shape, _) => remold_rul([hd, ...acc], shape, tl)
        | ([_, ..._] as remolded, shape, rest) =>
          remold_rul(remolded @ acc, shape, rest)
        }
      }
    }
  }
and remold_exp = (acc: t, shape, seg: t): t =>
  switch (seg) {
  | [] => acc
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_exp([hd, ...acc], shape, tl)
    | Projector(p) =>
      remold_exp([hd, ...acc], snd(ProjectorCore.shapes(p)), tl)
    | Tile(t) =>
      switch (remold_operand(Exp, shape, t, tl)) {
      | None when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
      | None => remold_exp([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
      | Some(t) when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Pat }) =>
          let (acc, shape, rest) =
            remold_pat_uni([Tile(t), ...acc], shape, tl, [Exp]);
          remold_exp(acc, shape, rest);
        | (_, { shape, sort: TPat }) =>
          let (acc, shape, rest) =
            remold_tpat_uni([Tile(t), ...acc], shape, tl, [Exp]);
          remold_exp(acc, shape, rest);
        | (_, { shape, sort: Typ }) =>
          let (acc, shape, rest) =
            remold_typ_uni([Tile(t), ...acc], shape, tl, [Exp]);
          remold_exp(acc, shape, rest);
        | (_, { shape, sort: Rul }) =>
          remold_rul([Tile(t), ...acc], shape, tl)
        | (_, { shape, sort: Drv(_) as sort }) =>
          let (acc, shape, rest) =
            remold_template_uni(sort, [Tile(t), ...acc], shape, tl);
          remold_exp(acc, shape, rest);
        | (_, { shape, sort: Mod }) =>
          let (acc, shape, rest) =
            remold_mod_uni([Tile(t), ...acc], shape, tl, [Sort.Exp]);
          remold_exp(acc, shape, rest);
        | (_, { shape: Concave(_) as shape, sort: Label }) =>
          let (acc, shape, rest) =
            remold_label_uni([Tile(t), ...acc], shape, tl);
          remold_exp(acc, shape, rest);
        | (_, { shape: Convex, sort: Label })
        | (_, { sort: Any | Exp | Sig | MPat, _ }) =>
          remold_exp([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
        }
      }
    }
  }
and remold_mod_uni =
    (acc: t, shape, seg: t, parent_sorts): (t, Nib.Shape.t, t) =>
  switch (seg) {
  | [] => (acc, shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_mod_uni([hd, ...acc], shape, tl, parent_sorts)
    | Projector(p) =>
      remold_mod_uni(
        [hd, ...acc],
        snd(ProjectorCore.shapes(p)),
        tl,
        parent_sorts,
      )
    | Tile(t) =>
      switch (remold_tile(Mod, shape, t)) {
      | None => (acc, shape, seg)
      | Some(t) when !Tile.has_end(Right, t) => remold_unclosed(acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Pat }) =>
          let (acc, shape, rest) =
            remold_pat_uni(
              [Tile(t), ...acc],
              shape,
              tl,
              [Sort.Mod, ...parent_sorts],
            );
          remold_mod_uni(acc, shape, rest, parent_sorts);
        | (_, { shape, sort: TPat }) =>
          let (acc, shape, rest) =
            remold_tpat_uni(
              [Tile(t), ...acc],
              shape,
              tl,
              [Sort.Mod, ...parent_sorts],
            );
          remold_mod_uni(acc, shape, rest, parent_sorts);
        | (_, { shape, sort: Typ }) =>
          let (acc, shape, rest) =
            remold_typ_uni(
              [Tile(t), ...acc],
              shape,
              tl,
              [Sort.Mod, ...parent_sorts],
            );
          remold_mod_uni(acc, shape, rest, parent_sorts);
        | (_, { shape, sort: Exp }) =>
          let (acc, shape, rest) =
            remold_exp_uni(
              [Tile(t), ...acc],
              shape,
              tl,
              [Sort.Mod, ...parent_sorts],
            );
          remold_mod_uni(acc, shape, rest, parent_sorts);
        | _ =>
          remold_mod_uni(
            [Tile(t), ...acc],
            snd(Tile.shapes(t)),
            tl,
            parent_sorts,
          )
        }
      }
    }
  }
and remold_mod = (acc: t, shape, seg: t): t =>
  switch (seg) {
  | [] => acc
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_mod([hd, ...acc], shape, tl)
    | Projector(p) =>
      remold_mod([hd, ...acc], snd(ProjectorCore.shapes(p)), tl)
    | Tile(t) =>
      switch (remold_tile(Mod, shape, t)) {
      | None =>
        /* No Mod form - try Exp since bare expressions are valid module items */
        switch (remold_operand(Exp, shape, t, tl)) {
        | None when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
        | Some(t) when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
        | None => remold_mod([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
        | Some(_) =>
          /* From here on it is an expression, whose operators say what
             follows them: a type after `:` in `{ ? : Int }`, a label after
             `.` in `{ .a }`. */
          let (acc, shape, rest) = remold_exp_uni(acc, shape, seg, [Mod]);
          remold_mod(acc, shape, rest);
        }
      | Some(t) when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Pat }) =>
          let (acc, shape, rest) =
            remold_pat_uni([Tile(t), ...acc], shape, tl, [Mod]);
          remold_mod(acc, shape, rest);
        | (_, { shape, sort: TPat }) =>
          let (acc, shape, rest) =
            remold_tpat_uni([Tile(t), ...acc], shape, tl, [Mod]);
          remold_mod(acc, shape, rest);
        | (_, { shape, sort: Typ }) =>
          let (acc, shape, rest) =
            remold_typ_uni([Tile(t), ...acc], shape, tl, [Mod]);
          remold_mod(acc, shape, rest);
        | (_, { shape, sort: Exp }) =>
          let (acc, shape, rest) =
            remold_exp_uni([Tile(t), ...acc], shape, tl, [Mod]);
          remold_mod(acc, shape, rest);
        | _ => remold_mod([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
        }
      }
    }
  }
and remold_sig = (acc: t, shape, seg: t): t =>
  switch (seg) {
  | [] => acc
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_sig([hd, ...acc], shape, tl)
    | Projector(p) =>
      remold_sig([hd, ...acc], snd(ProjectorCore.shapes(p)), tl)
    | Tile(t) =>
      switch (remold_tile(Sig, shape, t)) {
      | None when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
      | None =>
        let t = without_form(Sig, t);
        remold_sig([Tile(t), ...acc], snd(Tile.shapes(t)), tl);
      | Some(t) when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Pat }) =>
          let (acc, shape, rest) =
            remold_pat_uni([Tile(t), ...acc], shape, tl, [Sig]);
          remold_sig(acc, shape, rest);
        | (_, { shape, sort: TPat }) =>
          let (acc, shape, rest) =
            remold_tpat_uni([Tile(t), ...acc], shape, tl, [Sig]);
          remold_sig(acc, shape, rest);
        | (_, { shape, sort: Typ }) =>
          let (acc, shape, rest) =
            remold_typ_uni([Tile(t), ...acc], shape, tl, [Sig]);
          remold_sig(acc, shape, rest);
        | (_, { shape, sort: MPat }) =>
          let (acc, shape, rest) =
            remold_mpat_uni([Tile(t), ...acc], shape, tl, [Sig]);
          remold_sig(acc, shape, rest);
        | (_, { sort: Drv(_) | Any | Rul | Exp | Mod | Sig | Label, _ }) =>
          remold_sig([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
        }
      }
    }
  }
and remold_mpat_uni =
    (acc: t, shape, seg: t, parent_sorts: list(Sort.t)): (t, Nib.Shape.t, t) =>
  switch (seg) {
  | [] => (acc, shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_mpat_uni([hd, ...acc], shape, tl, parent_sorts)
    | Projector(p) =>
      remold_mpat_uni(
        [hd, ...acc],
        snd(ProjectorCore.shapes(p)),
        tl,
        parent_sorts,
      )
    | Tile(t) when heads_member_of(parent_sorts, t) => (acc, shape, seg)
    | Tile(t) =>
      switch (remold_tile(MPat, shape, t)) {
      | None => (acc, shape, seg)
      | Some(t) when !Tile.has_end(Right, t) => remold_unclosed(acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Typ }) =>
          let (acc, shape, rest) =
            remold_typ_uni(
              [Tile(t), ...acc],
              shape,
              tl,
              [Sort.MPat, ...parent_sorts],
            );
          remold_mpat_uni(acc, shape, rest, parent_sorts);
        | (
            _,
            {
              sort:
                Drv(_) | Any | Pat | TPat | Rul | Exp | Mod | Sig | MPat |
                Label,
              _,
            },
          ) =>
          remold_mpat_uni(
            [Tile(t), ...acc],
            snd(Tile.shapes(t)),
            tl,
            parent_sorts,
          )
        }
      }
    }
  }
and remold_mpat = (acc: t, shape, seg: t): t =>
  switch (seg) {
  | [] => acc
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_mpat([hd, ...acc], shape, tl)
    | Projector(p) =>
      remold_mpat([hd, ...acc], snd(ProjectorCore.shapes(p)), tl)
    | Tile(t) =>
      switch (remold_tile(MPat, shape, t)) {
      | None when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
      | None =>
        let t = without_form(MPat, t);
        remold_mpat([Tile(t), ...acc], snd(Tile.shapes(t)), tl);
      | Some(t) when !Tile.has_end(Right, t) => remold_owed(acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Typ }) =>
          let (acc, shape, rest) =
            remold_typ_uni([Tile(t), ...acc], shape, tl, [Sort.MPat]);
          remold_mpat(acc, shape, rest);
        | _ => remold_mpat([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
        }
      }
    }
  };

/* a tail is remolded within its level's walk; callers remold whole levels */
let remold = remold_level;

let skels_built = ref(0);

/* Note: This was previously memoized via Core.Memo.general(~cache_size_bound=10000, ...).
   The ~sort parameter (added for Mod/Sig grout precedence) broke the single-arg cache.
   Memoization is likely not a net win here anyway: the cache key is a full segment list
   (expensive structural comparison) and segments change on every edit, so hit rates
   are low. Revisit with profiling data if performance is a concern. */
let skel = (~sort=Sort.Exp, seg) => {
  incr(skels_built);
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

  /* The sparse pass may skip precisely the junctions a whole
     regrout would keep. A remold can change the required shape
     without changing the number of grouts. */
  let fits = (l, r, gs) =>
    switch (gs) {
    | [] => Nib.Shape.fits(l, r)
    | [g] => Grout.fits_shape(g, l) && Grout.fits_shape(g, r)
    | [_, _, ..._] => false
    };

  let regrout = ((l, r): Nibs.shapes, trim: t): t =>
    if (Nib.Shape.fits(l, r)) {
      let (_, gs) = trim;
      let extra = Option.to_list(Grout.redeem_space_from(gs));
      Aba.mk([List.concat(trim |> fst) @ extra], []);
    } else {
      let (_, gs) as merged = merge(trim);
      /* A `+` starts a sum in a type and follows an operand in
         an expression. The old grout may no longer fit. */
      fits(l, r, gs) ? merged : add_grout(l, strip_grout(merged));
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

/* does any run in this child segment, or below it, break plain normal
   form? child segments are concave-bounded on both sides */
let rec stale_in_seg = (seg: t): bool => {
  let conc = Nib.Shape.concave();
  let rec go = (bound, gs, ps: list(Piece.t)) =>
    switch (ps) {
    | [] => !Trim.fits(bound, conc, gs)
    | [Piece.Secondary(_), ...tl] => go(bound, gs, tl)
    | [Grout(g), ...tl] => go(bound, [g, ...gs], tl)
    | [Tile(t), ...tl] =>
      let (l, r) = Tile.shapes(t);
      !Trim.fits(bound, l, gs) || tile_deep_stale(t) || go(r, [], tl);
    | [Projector(pr), ...tl] =>
      let (l, r) = ProjectorCore.shapes(pr);
      !Trim.fits(bound, l, gs) || go(r, [], tl);
    };
  go(conc, [], seg);
}
and tile_deep_stale = (t: Tile.t): bool =>
  List.exists(~f=stale_in_seg, t.children);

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
      List.fold_left(
        ~f=(acc, g: Grout.t) => Id.Set.add(acc, g.id),
        ~init=acc,
        gs,
      )
    | [] =>
      let add = (o, acc) =>
        switch (o) {
        | Some(id) => Id.Set.add(acc, id)
        | None => acc
        };
      acc |> add(prev) |> add(next);
    };
  let close = (acc, bound, checking, gs, prev, ~l, ~next) =>
    checking && !Trim.fits(bound, l, gs)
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
      | Grout(g) => go(acc, bound, checking, [g, ...gs], prev, tl)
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

let rec reassemble = (seg: t): t => {
  /* [done_]: the segments before [seg], last one first */
  let rec go = (done_: list(t), seg: t): t => {
    let finish = () => List.concat(List.rev([seg, ...done_]));
    switch (incomplete_tiles(seg)) {
    | [] => List.is_empty(done_) ? seg : finish()
    | [t, ..._] =>
      switch (Aba.trim(split_by_matching(t.id, seg))) {
      | None => finish()
      | Some((seg_l, match, seg_r)) =>
        let t = Tile.reassemble(match);
        let children = List.map(~f=reassemble, t.children);
        let children = inner_regrout(children);
        let p =
          Tile.to_piece({
            ...t,
            children,
          });
        go([[p], seg_l, ...done_], seg_r);
      }
    };
  };
  go([], seg);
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
    let rec go = (~frame=empty_frame, ~stack=[], acc: t, seg: t): t =>
      switch (seg) {
      | [] => List.rev(acc)
      | [hd, ...tl] =>
        switch (hd) {
        | Secondary(_)
        | Grout(_)
        | Projector(_) => go(~frame, ~stack, [hd, ...acc], tl)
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
              go(~frame, ~stack, [converted, ...acc], tl);
            | Some(_)
            | None =>
              if (!Tile.is_complete(t)) {
                /* Unmatched singleton incomplete tile: push its
                 * right-missing shards as a new frame */
                let new_frame = mk_frame(t);
                go(
                  ~frame=new_frame,
                  ~stack=[frame, ...stack],
                  [hd, ...acc],
                  tl,
                );
              } else {
                go(~frame, ~stack, [hd, ...acc], tl);
              }
            };
          } else if (!Tile.is_complete(t)) {
            /* Multi-shard incomplete tile: push new frame */
            let new_frame = mk_frame(t);
            go(
              ~frame=new_frame,
              ~stack=[frame, ...stack],
              [hd, ...acc],
              tl,
            );
          } else {
            go(~frame, ~stack, [hd, ...acc], tl);
          };
        }
      };
    let seg = go([], seg);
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

/* Sharing check: the same list, or the same objects element for element. */
let ptr_eq = (a: t, b: t): bool =>
  phys_equal(a, b)
  || List.length(a) == List.length(b)
  && List.for_all2_exn(a, b, ~f=phys_equal);

/* Apply a segment-level transform top-down, recursing into the tile
   children of the transformed result. Identity-preserving: a tile whose
   children all come back as the same objects is kept, and so is a segment
   whose pieces all do (see ZipperBase.MapPiece). */
let rec map_deep = (f: t => t, seg: t): t => {
  let out =
    f(seg)
    |> List.map(~f=(p: Piece.t) =>
         switch (p) {
         | Tile(t) =>
           let t' = Tile.map_children(map_deep(f), t);
           phys_equal(t', t) ? p : Piece.Tile(t');
         | Grout(_)
         | Projector(_)
         | Secondary(_) => p
         }
       );
  ptr_eq(out, seg) ? seg : out;
};

/* Replaces the run of spaces after each linebreak, in the tiles' children too.
   [blank]: the line has nothing else, and another follows in its level.
   Stack-safe along the segment, like [fold_right]. */
let map_indents = (~f: (~blank: bool, Secondary.t, t) => t, seg: t): t => {
  let rec level = (acc: t, seg: t): t =>
    switch (seg) {
    | [] => List.rev(acc)
    | [Piece.Secondary(w) as p, ...rest] when Secondary.is_linebreak(w) =>
      let (spaces, rest) = split_space_run(rest);
      let blank =
        switch (rest) {
        | [next, ..._] => Piece.is_linebreak(next)
        | [] => false
        };
      level(List.rev_append(f(~blank, w, spaces), [p, ...acc]), rest);
    | [p, ...rest] => level([p, ...acc], rest)
    };
  map_deep(level([]), seg);
};

/* Whether a segment has more than THAN pieces, its tiles' children and its
   projectors' syntax included. Stops counting there. */
let has_more_pieces = (~than: int, seg: t): bool => {
  let rec left = (n: int, seg: t): int =>
    switch (seg) {
    | [p, ...rest] when n >= 0 => left(left_after(n - 1, p), rest)
    | [_, ..._]
    | [] => n
    }
  and left_after = (n: int, p: Piece.t): int =>
    switch (p) {
    | Tile({ children, _ }) => List.fold_left(~f=left, ~init=n, children)
    | Projector({ syntax, _ }) => left_after(n, syntax)
    | Grout(_)
    | Secondary(_) => n
    };
  left(than, seg) < 0;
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

let take_while_secondary = (seg: t): (t, t) =>
  List.split_while(seg, ~f=skip_secondary);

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

/* the sort at which a program with the root sort ROOT is read: a module's
   members, or an expression. (A signature is no root.) */
let root_sort = (root: Sort.t): Sort.t => Sort.equal(root, Mod) ? Mod : Exp;

/* only with its `in`: an unfinished `let x =` runs on into what follows. And
   only an `in` that something follows: the word by itself is an operand */
let is_in_tile = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) =>
    Tile.ends_with_in(t)
    && List.mem(t.shards, List.length(Tile.label(t)) - 1, ~equal=Int.equal)
    && (
      switch (Tile.shapes(t)) {
      | (_, Concave(_)) => true
      | (_, Convex) => false
      }
    )
  | Grout(_)
  | Secondary(_)
  | Projector(_) => false
  };
/* top-level item slices: each ends with an `…in` tile or top-level `;`
   (the rest is the tail). Per-item completion's unit
   (CanonicalCompletion.complete_items). Why not ItemSpans': see there */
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

/* A closer can rewrap unchanged siblings as well as whitespace.
   Compare the rebuilt pieces including all IDs. Shared subtrees
   short-circuit in [compare]. */
let same_pieces = (a: t, b: t) =>
  phys_equal(a, b) || List.equal(Piece.identical, a, b);

/* restore piece identity after a whole-segment rebuild: a rebuilt piece
   equal to [old]'s same-id piece becomes that old object. remold/regrout
   re-mint every piece, which would make pointer-keyed incremental layers
   O(program). also returns the unrestored (new or changed) ids: the
   dirty set for sparse regrout */
let restore_identity_dirty = (old: t, neu: t): (t, Id.Set.t) =>
  if (same_pieces(old, neu)) {
    (old, Id.Set.empty);
  } else {
    let tbl = Hashtbl.create(~size=List.length(old) + 1, (module Id.Key));
    List.iter(~f=p => Hashtbl.set(tbl, ~key=Piece.id(p), ~data=p), old);
    let dirty = ref(Id.Set.empty);
    let restored =
      List.map(
        ~f=
          p =>
            switch (Hashtbl.find(tbl, Piece.id(p))) {
            | Some(o) when Piece.identical(o, p) => o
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
  type child =
    | Skip
    | Read
    | Known(Skel.t);
  type secondary_runs = Language.IdTagged.IdTag.secondary_runs;
  type secondary_map = Id.Map.t(secondary_runs);

  /* A segment as an array, since a skeleton names its pieces by index:
     List.nth for each of them would be quadratic. */
  type pieces = array(Piece.t);

  /* A segment as collection read it, for the parse after it to read again:
     its pieces, and its skeleton at sort Exp unless it is nonconvex. */
  type level = {
    seg: t,
    pieces,
    skel: option(Skel.t),
  };
  type levels = Stdlib.Hashtbl.t(Id.t, level);

  let read = (~known=?, levels: levels, seg: t): level => {
    let level = {
      seg,
      pieces: Array.of_list(seg),
      skel:
        switch (known) {
        | Some(_) => known
        | None =>
          switch (skel(seg)) {
          | skel => Some(skel)
          | exception Skel.Nonconvex_segment => None
          }
        },
    };
    switch (seg) {
    | [p, ..._] => Stdlib.Hashtbl.replace(levels, Piece.id(p), level)
    | [] => ()
    };
    level;
  };

  /* Collect secondary pieces immediately before index `idx` in segment */
  let collect_before = (seg: pieces, idx: int): list(Secondary.t) => {
    /* Walk backwards from idx-1, collecting consecutive secondary pieces */
    let rec go = (i, acc) =>
      if (i < 0) {
        acc;
      } else {
        switch (seg[i]) {
        | Secondary(s) => go(i - 1, [s, ...acc])
        | Tile(_)
        | Grout(_)
        | Projector(_) => acc
        };
      };
    go(idx - 1, []);
  };

  /* Collect secondary pieces immediately after index `idx` in segment */
  let collect_after = (seg: pieces, idx: int): list(Secondary.t) => {
    let len = Array.length(seg);
    let rec go = (i, acc) =>
      if (i >= len) {
        List.rev(acc);
      } else {
        switch (seg[i]) {
        | Secondary(s) => go(i + 1, [s, ...acc])
        | Tile(_)
        | Grout(_)
        | Projector(_) => List.rev(acc)
        };
      };
    go(idx + 1, []);
  };

  /* Recursively collect secondary from a segment (for compound tile children). */
  let rec collect_from_seg =
          (
            ~known=?,
            ~skip=?,
            ~child_read,
            levels: levels,
            child_seg: t,
            acc: secondary_map,
          )
          : secondary_map => {
    let level = read(~known?, levels, child_seg);
    switch (level.skel) {
    | Some(skel) =>
      collect_from_skel(~child_read, ~skip, levels, level.pieces, skel, acc)
    | None => acc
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

     This ensures each piece of secondary is collected exactly once.

     An owned boundary is at the node's own root, so there is no need to walk
     down the skeleton for its range. */
  and collect_from_skel =
      (
        ~child_read,
        ~skip,
        levels: levels,
        seg: pieces,
        skel: Skel.t,
        acc: secondary_map,
      )
      : secondary_map => {
    let root = Skel.root(skel);

    /* Determine which boundaries this node "owns" based on skeleton type */
    let (collect_before_boundary, collect_after_boundary) =
      switch (skel) {
      | Skel.Op(_) => (true, true) /* Leaves own both boundaries */
      | Skel.Pre(_, _) => (true, false) /* Pre owns before (operator), not after (operand) */
      | Skel.Post(_, _) => (false, true) /* Post owns after (operator), not before (operand) */
      | Skel.Bin(_, _, _) => (false, false) /* Bin owns neither (both are operands) */
      };

    let before =
      collect_before_boundary ? collect_before(seg, Aba.first_a(root)) : [];
    let after =
      collect_after_boundary ? collect_after(seg, Aba.last_a(root)) : [];

    /* Add secondary for the root pieces of this skeleton node */
    let acc =
      Id.Map.set(
        acc,
        ~key=Piece.id(seg[Aba.first_a(root)]),
        ~data=(before, after),
      );

    /* Process children segments of compound tiles.
       For tiles like Let, Fun, etc., the children are in separate segments
       inside the tile's `children` field. We need to collect secondary from
       those segments too. */
    let acc =
      List.fold_left(
        ~f=
          (acc, idx) =>
            switch (seg[idx]) {
            | Tile({ id, children, _ }) =>
              List.fold_left(
                ~f=
                  (acc, child_seg) =>
                    switch (child_read(id, child_seg)) {
                    | Skip => acc
                    | Read =>
                      collect_from_seg(~child_read, levels, child_seg, acc)
                    | Known(sk) =>
                      collect_from_seg(
                        ~known=sk,
                        ~child_read,
                        levels,
                        child_seg,
                        acc,
                      )
                    },
                ~init=acc,
                children,
              )
            | Projector({ syntax, _ }) =>
              /* Projectors wrap their content in parentheses. Extract the inner
                 segment and recursively collect secondary from it. */
              let inner_seg = Piece.unparenthesize(syntax);
              collect_from_seg(~child_read, levels, inner_seg, acc);
            | Grout(_)
            | Secondary(_) => acc
            },
        ~init=acc,
        Aba.get_as(root),
      );

    /* Process children of this skeleton node (operands between operators) */
    let children = Aba.get_bs(root);
    let acc =
      List.fold_left(
        ~f=
          (acc, child) =>
            collect_from_skel(~child_read, ~skip, levels, seg, child, acc),
        ~init=acc,
        children,
      );

    /* Process left/right sub-skeletons for Pre/Post/Bin */
    switch (skel) {
    | Skel.Op(_) => acc
    | Skel.Pre(([i], []), _)
        when Option.exists(skip, ~f=id => Id.equal(id, Piece.id(seg[i]))) =>
      /* The prefix still owns its leading trivia and its tile children.
         Only its right operand was read separately in this segment. */
      acc
    | Skel.Pre(_, right) =>
      collect_from_skel(~child_read, ~skip, levels, seg, right, acc)
    | Skel.Post(left, _) =>
      collect_from_skel(~child_read, ~skip, levels, seg, left, acc)
    | Skel.Bin(left, _, right) =>
      let acc = collect_from_skel(~child_read, ~skip, levels, seg, left, acc);
      collect_from_skel(~child_read, ~skip, levels, seg, right, acc);
    };
  };

  /* Main entry point: collect outer secondary for all terms in segment */
  let collect =
      (
        ~levels: levels,
        ~child_read=(_, _) => Read,
        ~parsed_operand=?,
        ~skel=?,
        seg: t,
      )
      : secondary_map =>
    collect_from_seg(
      ~known=?skel,
      ~skip=?parsed_operand,
      ~child_read,
      levels,
      seg,
      Id.Map.empty,
    );
};
