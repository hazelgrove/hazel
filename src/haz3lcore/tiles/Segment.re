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
    ta.id == tb.id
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
    wa.id == wb.id && wa.content == wb.content
  | (Projector(pa), Projector(pb)) =>
    /* projector-internal syntax is regenerated from the term on print
       and is a declared exclusion of the roundtrip property domain —
       compare identity only until projector internals are
       fidelity-tracked */
    pa.id == pb.id && pa.kind == pb.kind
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

/* A retained piece is scanned for each delimiter search. Incomplete
   tiles also have their missing shards rebuilt and searched. */
let incomplete_tiles =
  List.filter_map(~f=p => {
    TypingWork.add(4);
    switch (p) {
    | Piece.Tile(t) when !Tile.is_complete(t) =>
      TypingWork.add(20);
      Some(t);
    | _ => None
    };
  });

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

/* Whether no sort has a form for the tile (`===`, `^w^`). Such a tile has
   no say in which sort's run it sits in: the run goes on past it, so what
   follows `===` in a type is still read as a type, as what follows a `?`
   there is. A tile with a form at another sort ends the run instead: it
   is where that sort's run begins. */
let is_unmolded = (t: Tile.t): bool =>
  switch (t.form) {
  | Compound(_) => false
  | Tok(_)
  | TokInfix(_) => List.is_empty(Form.base_candidates(Tile.label(t)))
  };

/* Whether a tile molded as the start of a longer delimiter (the `-` of an
   `->` still being typed) is an infix operator of its own in an
   expression. After a type in an expression it is that operator, as `+`
   is: an ascription binds tighter, so `1 : Int - 2` subtracts, as Menhir
   reads it, and the `-` of an arrow becomes one once its `>` is typed. A
   word that starts a keyword (`th`, `in`) is no operator, and stays. The
   same goes for the sorts of derivations: `parent` is the sort around the
   run. */
let is_op_backup_of = (parent: Sort.t, t: Tile.t): bool =>
  switch (t.form) {
  | TokInfix(_) =>
    List.exists(
      Form.base_candidates(Tile.label(t)), ~f=((form, m: Mold.t)) =>
      Sort.equal(m.out, parent)
      && Mold.is_infix_op(m)
      && (
        switch (form) {
        | TokInfix(_) => false
        | Tok(_)
        | Compound(_) => true
        }
      )
    )
  | Tok(_)
  | Compound(_) => false
  };

/* Whether the infix operator `t`, molded as in a type, ends the type that stands
   before it in code of another sort: the `,` in `(1 : A, 2)` does, and in an
   expression the `+` in `1 : A + 2`, and `-`. */
let ends_a_type = (~in_exp: bool, t: Tile.t): bool =>
  Tile.has_label_of(t, Comma)
  || in_exp
  && (Tile.has_label_of(t, Plus) || is_op_backup_of(Exp, t));

/* The shape a label takes after this tile, when a label belongs on its right,
   as after `.` or a tuple's `=`. */
let label_on_right = (t: Tile.t): option(Nib.Shape.t) =>
  switch (Tile.nibs(t)) {
  | (_, { shape: Concave(_) as shape, sort: Label }) => Some(shape)
  | (_, { shape: Convex, sort: Label })
  | (
      _,
      {
        sort:
          Drv(_) | Any | Pat | Typ | TPat | Rul | Exp | Mod | Sig | Hyp | MPat,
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

/* Whether a tile can be a label, where a dot or a tuple's `=` makes it one. */
let can_be_label = (t: Tile.t): bool =>
  !List.is_empty(Form.remold_candidates(Tile.label(t), Label));

/* How many times a tile was remolded, for the performance budgets. */
let tiles_remolded = ref(0);
let pieces_searched = ref(0);

/* A declaration recovered after a missing separator also starts
   a new item on the same line. It cannot continue a type. */
let starts_declaration = (p: Piece.t) =>
  switch (p) {
  | Tile({
      form: Compound(SigLet | SigModule | SigTypeAbstract | ModType),
      sort: Sig,
      _,
    }) =>
    true
  | _ => false
  };

/* During a recovering parse a printed gap is still a marker tile.
   Both spellings start the next item at the same sort. */
let item_hole = (p: Piece.t) =>
  switch (p) {
  | Grout({ shape: Concave, _ }) => true
  | Tile({ form: Tok(token), _ }) => Token.is_concave_hole_marker(token)
  | _ => false
  };

/* A missing semicolon can sit on either side of the line break, with
   spaces and comments between them. Look only at the adjacent pieces. */
let starts_item = (~declarations, pieces: array(Piece.t), gap) => {
  let rec scan = (i, step) =>
    i >= 0
    && i < Array.length(pieces)
    && (
      declarations
      && step == 1
      && starts_declaration(pieces[i])
      || Piece.is_secondary(pieces[i])
      && (Piece.is_linebreak(pieces[i]) || scan(i + step, step))
    );
  item_hole(pieces[gap]) && (scan(gap - 1, -1) || scan(gap + 1, 1));
};

/* Only a line break implies a semicolon in the printed program.
   Remolding can restart at a declaration without supplying one. */
let is_item_gap = starts_item(~declarations=false);
let has_item_gap = (seg: t) =>
  List.exists(seg, ~f=item_hole)
  && {
    let pieces = Array.of_list(seg);
    Array.existsi(pieces, ~f=(i, _) => is_item_gap(pieces, i));
  };

/* The same test while reading from left to right, just before
   the first token on the next line. */
let after_item_gap = (place: Form.Expansion.place, before: t) => {
  let rec scan = (gap, line, ps: t) =>
    switch (ps) {
    | [Secondary(_) as p, ...ps] =>
      scan(gap, line || Piece.is_linebreak(p), ps)
    | [p, ...ps] when !gap && item_hole(p) => scan(true, line, ps)
    | _ => gap && line
    };
  (Sort.equal(place.parent, Mod) || Sort.equal(place.parent, Sig))
  && scan(false, false, before);
};

/* At module or signature sort, give each run of items between
   implicit semicolons the same start as after a written semicolon.
   Keep all the original pieces, including the gaps themselves. */
let map_item_lines = (seg: t, ~f) =>
  if (List.exists(seg, ~f=item_hole)
      && List.exists(seg, ~f=p =>
           Piece.is_linebreak(p) || starts_declaration(p)
         )) {
    let pieces = Array.of_list(seg);
    /* Past an opener with no partner the rest belongs to its child.
       A gap in the child cannot separate items of the parent. */
    let open_at =
      List.findi(seg, ~f=(_, p) =>
        switch (p) {
        | Tile(t) => !Tile.has_end(Right, t)
        | _ => false
        }
      )
      |> Option.value_map(~default=Array.length(pieces), ~f=fst);
    let split = (i, p) =>
      i < open_at && starts_item(~declarations=true, pieces, i)
        ? Either.Second(p) : Either.First(p);
    let (lines, gaps) = Util.Aba.split(Fn.id, List.mapi(seg, ~f=split));
    let (head, tail) = Util.ListUtil.split_first(lines);
    let rest =
      List.map2_exn(gaps, tail, ~f=(gap, line) => [gap, ...f(true, line)]);
    f(false, head) @ List.concat(rest);
  } else {
    f(false, seg);
  };

/* Whether `acc` (reversed) has a line break since the previous non-secondary
   piece, so a convex-left piece after a convex shape leaves a concave grout
   beside a line break (an implicit item separator) when regrouted. */
let rec after_linebreak = (acc: t): bool =>
  switch (acc) {
  | [Secondary(w), ...tl] =>
    Secondary.is_linebreak(w) || after_linebreak(tl)
  | [Grout(_) | Tile(_) | Projector(_), ..._]
  | [] => false
  };

let in_item_list = (parent_sorts: list(Sort.t)): bool =>
  List.exists(parent_sorts, ~f=s =>
    Sort.equal(s, Sort.Mod) || Sort.equal(s, Sort.Sig)
  );

/* A dot in a pattern changes the preceding application into an
   expression. In make(A).N.C(x) this includes A and the earlier dot,
   but not (x). Stop at the preceding dot, whose receiver is already an
   expression. The same boundary applies when an edit takes a dot away. */
let qualifier = (pre: t) => {
  let gap = (p: Piece.t) =>
    switch (p) {
    | Secondary(_)
    | Grout(_) => true
    | _ => false
    };
  let rec take = (pre: t, tail: t) =>
    switch (pre) {
    | [(Secondary(_) | Grout(_)) as p, ...rest] => take(rest, [p, ...tail])
    | [
        Tile({ form: Compound(Ap | ApEmpty | ApExpTyp), sort: Pat | Exp, _ }) as p,
        ...rest,
      ] =>
      take(rest, [p, ...tail])
    | [Tile({ sort: Label, _ }) as p, ...rest] =>
      switch (List.split_while(rest, ~f=gap)) {
      | (
          spaces,
          [
            Tile({ form: Compound(Dot), sort: Pat | Exp, _ }) as dot,
            ...prev,
          ],
        ) => (
          prev,
          Nib.Shape.Convex,
          [dot, ...List.rev_append(spaces, [p, ...tail])],
        )
      | _ => (rest, Nib.Shape.concave(), [p, ...tail])
      }
    | [Tile({ sort: Pat | Exp, _ } as t) as p, ...rest]
        when Tile.has_end(Right, t) && fst(Tile.shapes(t)) == Convex => (
        rest,
        Nib.Shape.concave(),
        [p, ...tail],
      )
    | _ => (pre, Nib.Shape.Convex, tail)
    };
  take(pre, []);
};

let skip_secondary_and_grout = (p: Piece.t): bool =>
  switch (p) {
  | Secondary(_)
  | Grout(_) => true
  | Tile(_)
  | Projector(_) => false
  };
/* The [remold_*] functions go over a segment with [acc], what is already
   remolded, last piece first. Each recursion along the segment is a tail call:
   a segment can have tens of thousands of pieces, and a browser's stack does
   not take that many frames. A [_uni] function stops at the first tile that
   another sort's run has, and also returns the shape there and the rest. */
let rec remold = (~shape=Nib.Shape.concave(), seg: t, s: Sort.t): t =>
  if (Sort.equal(s, Mod) || Sort.equal(s, Sig)) {
    /* The sort restarts, but there is still an operand on the
       left. If the next token can continue it, as in 1 followed
       by (2), that reading removes the gap when regrouted. */
    map_item_lines(seg, ~f=(after_gap, line) =>
      List.rev(
        remold_onto([], after_gap ? Nib.Shape.Convex : shape, line, s),
      )
    );
  } else {
    List.rev(remold_onto([], shape, seg, s));
  }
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
  | Hyp =>
    /* A fact name is one token. Keep a larger form together inside
       the hole, as the grammar does with a misplaced pattern. A hole after
       the name can be left over from the edit, as in typing `theorem` before
       a name; see remold_operand. */
    let (name, _, rest) = remold_one(Hyp, acc, shape, seg);
    List.for_all(rest, ~f=p => Piece.is_secondary(p) || Piece.is_grout(p))
      ? List.rev_append(rest, name) : remold_pat(acc, shape, seg);
  | Label =>
    let (acc, _, rest) = remold_one(s, acc, shape, seg);
    List.rev_append(rest, acc);
  }
/* Remolding runs left to right, but a tuple label is only known to be one
   once the `=` after it is seen: look one piece ahead and mold the operand
   as a Label when a labeled-tuple `=` follows and takes the operand from
   what is to its left (`shape`), as in `(x = 1)` but not `(y + x = 1)`.
   Grout is looked past too: between an operand and an infix `=` it can
   only be left over from an edit, as in deleting `+ y` from `(x + y=1)`,
   and the regrout after this remold removes it. This is all that a mold
   depends on after its tile: see `settle`. */
and remold_operand =
    (sort: Sort.t, shape: Nib.Shape.t, t: Tile.t, rest: t): option(Tile.t) => {
  let rec precedes_tuple_label_eq =
    fun
    | [Piece.Secondary(_) | Piece.Grout(_), ...tl] =>
      precedes_tuple_label_eq(tl)
    | [Piece.Tile(t), ..._] => Tile.has_label_of(t, TupleLabeled)
    | [Piece.Projector(_), ..._]
    | [] => false;
  let as_label =
    label_fits_after(shape) && precedes_tuple_label_eq(rest)
      ? remold_tile(Label, shape, t) : None;
  switch (as_label) {
  | Some(_) => as_label
  | None => remold_tile(sort, shape, t)
  };
}
/* What [t], just remolded, has on its right when that is a label, and the
   shape after it. [acc] has [t] already. */
and remold_label_after = (acc: t, t: Tile.t, tl: t): (t, Nib.Shape.t, t) =>
  switch (label_on_right(t)) {
  | Some(shape) => remold_one(Label, acc, shape, tl)
  | None => (acc, snd(Tile.shapes(t)), tl)
  }
/* A label or the operand of a stray prefix belongs to its own sort.
   After any further prefixes, take just one operand; remold_tighter takes
   what else belongs to it. A hole before it can be left over from the edit,
   as in typing a label after a dot. */
and remold_one = (sort: Sort.t, acc: t, shape, seg: t): (t, Nib.Shape.t, t) =>
  switch (seg) {
  | [(Secondary(_) | Grout(_)) as hd, ...tl] =>
    remold_one(sort, [hd, ...acc], shape, tl)
  | [Tile(t), ...tl] =>
    switch (remold_tile(sort, shape, t)) {
    | None => (acc, shape, seg)
    | Some(t) when !Nib.Shape.fits(shape, fst(Tile.shapes(t))) => (
        acc,
        shape,
        seg,
      )
    | Some(t) when !Tile.has_end(Right, t) => remold_unclosed(acc, t, tl)
    | Some(t) when Mold.is_prefix_op(Tile.mold(t)) =>
      let r = snd(Tile.nibs(t));
      remold_one(r.sort, [Tile(t), ...acc], r.shape, tl);
    | Some(t) => ([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
    }
  | [Projector(_), ..._]
  | [] => (acc, shape, seg)
  }
/* What binds tighter than a stray prefix of precedence `left` belongs to its
   operand, and so to the operand's sort: the `.a` of `!x.a` in a type, as in
   `!(x.a)`. `shape` is the operand's. A `:` stays with the sort around it,
   which can have one too, and knows where the type after it ends. */
and remold_tighter =
    (~left: Precedence.t, sort: Sort.t, acc: t, shape, seg: t)
    : (t, Nib.Shape.t, t) => {
  let is_between = (p: Piece.t) =>
    switch (p) {
    | Secondary(_)
    | Grout(_) => true
    | Tile(_)
    | Projector(_) => false
    };
  let takes_operand = (t: Tile.t) =>
    switch (fst(Tile.shapes(t))) {
    | Concave(right) => Precedence.right_takes_operand(~left, ~right)
    | Convex => false
    };
  switch (List.split_while(seg, ~f=is_between)) {
  | (between, [Tile(t), ...tl]) =>
    switch (remold_tile(sort, shape, t)) {
    | Some(t) when takes_operand(t) =>
      let taken = List.rev_append(between, acc);
      let r = snd(Tile.nibs(t));
      switch (r.shape) {
      | _ when !Tile.has_end(Right, t) => remold_unclosed(taken, t, tl)
      | Convex =>
        remold_tighter(~left, sort, [Tile(t), ...taken], Convex, tl)
      | Concave(_) when Sort.equal(r.sort, sort) || Sort.equal(r.sort, Label) =>
        let (acc, shape, rest) =
          remold_one(r.sort, [Tile(t), ...taken], r.shape, tl);
        remold_tighter(~left, sort, acc, shape, rest);
      | Concave(_) => (acc, shape, seg)
      };
    | Some(_)
    | None => (acc, shape, seg)
    }
  | (_, [Secondary(_) | Grout(_) | Projector(_), ..._] | []) => (
      acc,
      shape,
      seg,
    )
  };
}
/* After a tile with its right end missing, all the rest is its child. */
and remold_unclosed = (acc: t, t: Tile.t, tl: t): (t, Nib.Shape.t, t) => {
  let (_, r) = Tile.nibs(t);
  let remolded = remold(~shape=r.shape, tl, r.sort);
  let shape = shape_affix(Left, remolded, r.shape);
  (List.rev_append(remolded, [Tile(t), ...acc]), shape, []);
}
/* `t` with another form or sort, and those of its children whose sort that
   changes remolded. The others are molded for the form already: whoever puts
   one together sees to that (see settle). */
and with_form = (t: Tile.t, form: Form.t, sort: Sort.t): Tile.t => {
  let remolded = {
    ...t,
    form,
    sort,
  };
  let sort_in = (t: Tile.t) => Mold.child_sort(Tile.mold(t));
  {
    ...remolded,
    children:
      List.mapi(
        t.children,
        ~f=(i, child) => {
          let shard = List.nth_exn(t.shards, i);
          let expected = sort_in(remolded, shard);
          Sort.equal(sort_in(t, shard), expected)
            ? child : remold(child, expected);
        },
      ),
  };
}
and remold_tile = (s: Sort.t, shape, t: Tile.t): option(Tile.t) => {
  open OptUtil.Syntax;
  incr(tiles_remolded);
  let+ (form, sort) =
    switch (Form.remold_candidates(Tile.label(t), s)) {
    | [] => None
    | forms =>
      forms
      |> (
        fun
        | [_] as forms => forms
        | forms =>
          /* Shape picks among candidates (a prefix or an infix `-`, parens
             or an application). When none fits, regrouting adds a hole
             either way, so take the first, as for a lone candidate; the
             tile's old mold would make its sort depend on whether that hole
             is written. */
          switch (
            List.filter(forms, ~f=((form, sort)) =>
              Nib.Shape.fits(
                shape,
                fst(
                  Tile.shapes({
                    ...t,
                    form,
                    sort,
                  }),
                ),
              )
            )
          ) {
          | [] => forms
          | fitting => fitting
          }
      )
      |> List.hd
    };
  with_form(t, form, sort);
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

/* A tile where its sort has no form for it, in brackets that keep it there
   (the `>` of `1 : [a > b]`), is the expression it would be on its own,
   whatever it was molded as when typed. One that is no expression's either
   (`|`, or the `->` of `(1 : a) -> b`) gets the mold of a tile read there.
   So its mold depends on the text and not on the order of the keystrokes.
   In a derivation, IN_DRV, that is an expression of a derivation if it can be:
   a malformed part of one keeps no others (Any.drv_hole). */
and remold_stray = (~in_drv=false, shape, t: Tile.t): Tile.t =>
  switch (
    List.find_map(
      in_drv ? [Sort.Drv(Exp), Exp] : [Exp],
      ~f=remold_tile(_, shape, t),
    )
  ) {
  | Some(t) => t
  | None =>
    let (form, sort) = Form.classify_label(Exp, Tile.label(t));
    with_form(t, form, sort);
  }
/* An open form takes what follows as its child. A stray prefix still
   expects its operand at the sort of its right nib: the parentheses
   after `!` in a type enclose an expression. */
and remold_after_tile =
    (~item=Sort.TPat, s: Sort.t, acc: t, t: Tile.t, tl: t): t => {
  let r = snd(Tile.nibs(t));
  let acc = [Piece.Tile(t), ...acc];
  if (!Tile.has_end(Right, t)) {
    switch (s, r.sort) {
    | (Mod | Sig, TPat) => remold_tpat(~item=s, acc, r.shape, tl)
    | _ => remold_onto(acc, r.shape, tl, r.sort)
    };
  } else {
    let (acc, shape, rest) =
      switch (r.shape) {
      | Concave(left) when Mold.is_prefix_op(Tile.mold(t)) =>
        let (acc, shape, rest) = remold_one(r.sort, acc, r.shape, tl);
        remold_tighter(~left, r.sort, acc, shape, rest);
      | Concave(_)
      | Convex => (acc, r.shape, tl)
      };
    /* A stray operand does not end the surrounding type member.
       Its next semicolon still belongs to that module or signature. */
    switch (s) {
    | TPat => remold_tpat(~item, acc, shape, rest)
    | _ => remold_onto(acc, shape, rest, s)
    };
  };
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
      /* Such as a `let` typed after a derivation whose `end` is missing. */
      | None =>
        remold_after_tile(
          sort,
          acc,
          remold_stray(~in_drv=true, shape, t),
          tl,
        )
      | Some(t) when !Tile.has_end(Right, t) =>
        remold_after_tile(sort, acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: inner })
            when List.mem(subsort, inner, ~equal=Poly.equal) =>
          let (acc, shape, rest) =
            remold_template_uni(
              inner,
              [Tile(t), ...acc],
              shape,
              tl,
              [sort],
            );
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
    (sort: Sort.t, acc: t, shape, seg: t, parent_sorts): (t, Nib.Shape.t, t) => {
  let subsort = subsort_of(sort);
  switch (seg) {
  | [] => (acc, shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) =>
      remold_template_uni(sort, [hd, ...acc], shape, tl, parent_sorts)
    | Projector(p) =>
      remold_template_uni(
        sort,
        [hd, ...acc],
        snd(ProjectorCore.shapes(p)),
        tl,
        parent_sorts,
      )
    | Tile(t) =>
      switch (remold_tile(sort, shape, t)) {
      | None when is_unmolded(t) =>
        remold_template_uni(
          sort,
          [Tile(t), ...acc],
          snd(Tile.shapes(t)),
          tl,
          parent_sorts,
        )
      | None => (acc, shape, seg)
      | Some(t) when !Tile.has_end(Right, t) => remold_unclosed(acc, t, tl)
      /* As in remold_typ_uni: `of_alfa_exp 1 : Int - 2 end` subtracts. */
      | Some(t) when List.exists(parent_sorts, ~f=is_op_backup_of(_, t)) => (
          acc,
          Nib.Shape.Convex,
          seg,
        )
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: inner })
            when List.mem(subsort, inner, ~equal=Poly.equal) =>
          let (acc, shape, rest) =
            remold_template_uni(
              inner,
              [Tile(t), ...acc],
              shape,
              tl,
              [sort, ...parent_sorts],
            );
          remold_template_uni(sort, acc, shape, rest, parent_sorts);
        | _ =>
          remold_template_uni(
            sort,
            [Tile(t), ...acc],
            snd(Tile.shapes(t)),
            tl,
            parent_sorts,
          )
        }
      }
    }
  };
}
/* Only the first + of a sum can be a prefix. After either kind of
   +, read another as infix so regrouting supplies the missing entry. */
and remold_type_operand = (acc, shape, t, tl) => {
  let shape =
    if (Tile.has_label_of(t, Plus)) {
      switch (List.drop_while(acc, ~f=skip_secondary_and_grout)) {
      | [Tile({ sort: Typ, form: Compound(Plus | SumSingle), _ }), ..._] => Nib.Shape.Convex
      | _ => shape
      };
    } else {
      shape;
    };
  remold_operand(Typ, shape, t, tl);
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
      switch (remold_type_operand(acc, shape, t, tl)) {
      | None => remold_after_tile(Typ, acc, remold_stray(shape, t), tl)
      | Some(t) when !Tile.has_end(Right, t) =>
        remold_after_tile(Typ, acc, t, tl)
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
      if (shape == Nib.Shape.Convex
          && fst(ProjectorCore.shapes(p)) == Nib.Shape.Convex
          && after_linebreak(acc)
          && in_item_list(parent_sorts)) {
        (acc, shape, seg);
      } else {
        remold_typ_uni(
          [hd, ...acc],
          snd(ProjectorCore.shapes(p)),
          tl,
          parent_sorts,
        );
      }
    | Tile(t) =>
      switch (remold_type_operand(acc, shape, t, tl)) {
      | None when is_unmolded(t) =>
        remold_typ_uni(
          [Tile(t), ...acc],
          snd(Tile.shapes(t)),
          tl,
          parent_sorts,
        )
      /* Such as the `;` after `type T = Int` in a module, which the parent
         reads. */
      | None => (acc, shape, seg)
      /* In {module M : Int ()}, start a new operand as after a
         signature separator. Passing on Int's convex shape would
         make () a call on the annotation. */
      | Some(t)
          when
            parent_sorts == [Sort.MPat, Sig]
            && Tile.is_empty_tuple_shaped(t)
            && (
              shape == Convex
              || (
                /* The marker of a missing separator is still a tile
                   while loading. It becomes grout after this pass. */
                switch (List.drop_while(acc, ~f=Piece.is_secondary)) {
                | [prev, ..._] => item_hole(prev)
                | _ => false
                }
              )
            ) => (
          acc,
          Nib.Shape.concave(),
          seg,
        )
      /* A convex-left token on a new line after a convex type will leave an
         implicit item separator when regrouted; return to the enclosing
         module or signature now so molds match after regrouting. */
      | Some(t)
          when
            shape == Nib.Shape.Convex
            && fst(Tile.shapes(t)) == Nib.Shape.Convex
            && after_linebreak(acc)
            && in_item_list(parent_sorts) => (
          acc,
          shape,
          seg,
        )
      | Some(t) when !Tile.has_end(Right, t) => remold_unclosed(acc, t, tl)
      /* Only an annotation gives a comma back to the surrounding
         expression or pattern. */
      | Some(t)
          when
            parent_sorts != [Sort.Mod]
            && parent_sorts != [Sort.Sig]
            && ends_a_type(
                 ~in_exp=List.mem(parent_sorts, Sort.Exp, ~equal=Sort.equal),
                 t,
               ) => (
          acc,
          Nib.Shape.Convex,
          seg,
        )
      | Some(t) =>
        let (acc, shape, rest) =
          remold_label_after([Tile(t), ...acc], t, tl);
        remold_typ_uni(acc, shape, rest, parent_sorts);
      }
    }
  }
and remold_qualifier = (acc: t) => {
  let (before, shape, receiver) = qualifier(acc);
  remold_onto(before, shape, receiver, Exp);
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
      if (shape == Nib.Shape.Convex
          && fst(ProjectorCore.shapes(p)) == Nib.Shape.Convex
          && after_linebreak(acc)
          && in_item_list(parent_sorts)) {
        (acc, shape, seg);
      } else {
        remold_pat_uni(
          [hd, ...acc],
          snd(ProjectorCore.shapes(p)),
          tl,
          parent_sorts,
        );
      }
    | Tile(t) =>
      switch (remold_operand(Pat, shape, t, tl)) {
      | None when is_unmolded(t) =>
        remold_pat_uni(
          [Tile(t), ...acc],
          snd(Tile.shapes(t)),
          tl,
          parent_sorts,
        )
      | None => (acc, shape, seg)
      | Some(t)
          when
            shape == Nib.Shape.Convex
            && fst(Tile.shapes(t)) == Nib.Shape.Convex
            && after_linebreak(acc)
            && in_item_list(parent_sorts) => (
          acc,
          shape,
          seg,
        )
      | Some(t) when !Tile.has_end(Right, t) => remold_unclosed(acc, t, tl)
      | Some({ form: Compound(Dot), _ } as t) =>
        let (acc, shape, rest) =
          remold_label_after([Tile(t), ...remold_qualifier(acc)], t, tl);
        remold_pat_uni(acc, shape, rest, parent_sorts);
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
      | None => remold_after_tile(Pat, acc, remold_stray(shape, t), tl)
      | Some(t) when !Tile.has_end(Right, t) =>
        remold_after_tile(Pat, acc, t, tl)
      | Some({ form: Compound(Dot), _ } as t) =>
        let (acc, shape, rest) =
          remold_label_after([Tile(t), ...remold_qualifier(acc)], t, tl);
        remold_pat(acc, shape, rest);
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
and remold_tpat = (~item=Sort.TPat, acc: t, shape, seg: t): t =>
  switch (seg) {
  | [] => acc
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_tpat(~item, [hd, ...acc], shape, tl)
    | Projector(p) =>
      remold_tpat(~item, [hd, ...acc], snd(ProjectorCore.shapes(p)), tl)
    /* A semicolon ends even a type member whose definition is missing.
       Inside a nested opener, the enclosing item is out of reach. */
    | Tile(t) when !Sort.equal(item, TPat) && Tile.is_semi(t) =>
      remold_onto(acc, shape, seg, item)
    | Tile(t) =>
      switch (remold_tile(TPat, shape, t)) {
      | None =>
        remold_after_tile(~item, TPat, acc, remold_stray(shape, t), tl)
      | Some(t) when !Tile.has_end(Right, t) =>
        remold_after_tile(TPat, acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Typ }) =>
          let (acc, shape, rest) =
            remold_typ_uni([Tile(t), ...acc], shape, tl, [Sort.TPat]);
          remold_tpat(~item, acc, shape, rest);
        | _ =>
          remold_tpat(~item, [Tile(t), ...acc], snd(Tile.shapes(t)), tl)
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
      | None when is_unmolded(t) =>
        remold_exp_uni(
          [Tile(t), ...acc],
          snd(Tile.shapes(t)),
          tl,
          parent_sorts,
        )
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
            remold_template_uni(
              sort,
              [Tile(t), ...acc],
              shape,
              tl,
              [Exp, ...parent_sorts],
            );
          remold_exp_uni(acc, shape, rest, []);
        | (_, { shape: Concave(_) as shape, sort: Label }) =>
          let (acc, shape, rest) =
            remold_one(Label, [Tile(t), ...acc], shape, tl);
          remold_exp_uni(acc, shape, rest, parent_sorts);
        | (_, { shape: Convex, sort: Label })
        | (_, { sort: Exp | TPat | Mod | Sig | Hyp | MPat | Any, _ }) =>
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
      | Some(t) when !Tile.has_end(Right, t) =>
        remold_after_tile(Rul, acc, t, tl)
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
        | ([], _, _) =>
          /* Continue from the stray tile's own right nib, so that a `()`
             after it molds as what fits there. */
          remold_after_tile(Rul, acc, remold_stray(shape, t), tl)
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
      | None => remold_after_tile(Exp, acc, remold_stray(shape, t), tl)
      | Some(t) when !Tile.has_end(Right, t) =>
        remold_after_tile(Exp, acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Pat }) =>
          let (acc, shape, rest) =
            remold_pat_uni([Tile(t), ...acc], shape, tl, [Exp]);
          remold_exp(acc, shape, rest);
        | (_, { shape, sort: Typ }) =>
          let (acc, shape, rest) =
            remold_typ_uni([Tile(t), ...acc], shape, tl, [Exp]);
          remold_exp(acc, shape, rest);
        | (_, { shape, sort: Rul }) =>
          remold_rul([Tile(t), ...acc], shape, tl)
        | (_, { shape, sort: Drv(_) as sort }) =>
          let (acc, shape, rest) =
            remold_template_uni(sort, [Tile(t), ...acc], shape, tl, [Exp]);
          remold_exp(acc, shape, rest);
        | (_, { shape: Concave(_) as shape, sort: Label }) =>
          let (acc, shape, rest) =
            remold_one(Label, [Tile(t), ...acc], shape, tl);
          remold_exp(acc, shape, rest);
        | (_, { shape: Convex, sort: Label })
        | (_, { sort: Exp | TPat | Mod | Sig | Hyp | MPat | Any, _ }) =>
          remold_exp([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
        }
      }
    }
  }
/* A brace in the place of a type is the right hand side of a
   definition, even with its equals sign still missing. Like a written
   equals sign, it may follow the head and parameters of a type pattern. */
and has_type_definition = (seg: t) =>
  switch (seg) {
  | [Grout(_) | Secondary(_), ...rest] => has_type_definition(rest)
  | [Tile(t), ...rest] =>
    if (Tile.effective_label(t) == ["="] || t.form == Compound(ModBody)) {
      true;
    } else {
      Tile.is_complete(t)
      && !Tile.is_semi(t)
      && (t.sort == TPat || t.sort == Any || Tile.is_paren_shaped(t))
      && has_type_definition(rest);
    }
  | [Projector(_), ..._]
  | [] => false
  }
/* A hole is a whole item only between item boundaries. After
   a stray operator such as `->` it is still that operator's operand,
   just as it is before one. */
and remold_item = (sort, shape: Nib.Shape.t, t: Tile.t, tl: t) =>
  switch (t.form) {
  /* The word of a declaration still introduces a pattern if the
     enclosing signature is temporarily in expression position. Leave
     its delimiters to settle: an '=' can already follow the pattern. */
  | Compound(SigLet | SigModule | SigTypeAbstract) when sort == Sort.Mod =>
    Some(t)
  /* On the way out of a module, an unfinished definition in a
     signature is a whole declaration again. */
  | Compound(ModType)
      when sort == Sort.Sig && t.shards == [0] && has_type_definition(tl) =>
    Some({
      ...t,
      sort,
    })
  | Compound(ModLet | ModuleMod | ModType)
      when sort == Sort.Sig && t.shards == [0] =>
    let (form, sort) = Form.classify_label(Sig, [Tile.token(t, 0)]);
    Some({
      ...t,
      form,
      sort,
    });
  | Tok(token)
      when
        Token.is_explicit_hole(token) || Token.is_implicit_hole_marker(token) =>
    let rec ends = (
      fun
      | [Piece.Grout(_) | Piece.Secondary(_), ...tl] => ends(tl)
      | [Tile(t), ..._] => Tile.is_semi(t)
      | [Projector(_), ..._] => false
      | [] => true
    );
    switch (shape) {
    | Concave(p) when p == Precedence.min || p == Precedence.mod_seq =>
      ends(tl) ? remold_tile(sort, shape, t) : None
    | Convex
    | Concave(_) => None
    };
  | _ => remold_tile(sort, shape, t)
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
      switch (remold_item(Mod, shape, t, tl)) {
      | None =>
        /* No Mod form: an expression is an item too, and reads as it does
           anywhere else, from this tile on (the `x` of `{ fun x -> x }` is a
           pattern, the type after the `:` of `{ ^w^:T }` a type). The `;`
           between items has a Mod form, so it never comes here, and
           `remold_exp_uni` always takes this tile. */
        switch (remold_tile(Exp, shape, t)) {
        | None when !is_unmolded(t) =>
          remold_after_tile(Mod, acc, remold_stray(shape, t), tl)
        | None
        | Some(_) =>
          let (acc, shape, rest) = remold_exp_uni(acc, shape, seg, [Mod]);
          remold_mod(acc, shape, rest);
        }
      | Some(t) when !Tile.has_end(Right, t) =>
        remold_after_tile(Mod, acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Pat }) =>
          let (acc, shape, rest) =
            remold_pat_uni([Tile(t), ...acc], shape, tl, [Mod]);
          remold_mod(acc, shape, rest);
        | (_, { shape, sort: Typ }) =>
          let (acc, shape, rest) =
            remold_typ_uni([Tile(t), ...acc], shape, tl, [Mod]);
          remold_mod(acc, shape, rest);
        | (_, { shape, sort: Exp }) =>
          let (acc, shape, rest) =
            remold_exp_uni([Tile(t), ...acc], shape, tl, [Mod]);
          remold_mod(acc, shape, rest);
        | (
            _,
            {
              sort: Drv(_) | Rul | TPat | Mod | Sig | Hyp | MPat | Label | Any,
              _,
            },
          ) =>
          remold_mod([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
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
      switch (remold_item(Sig, shape, t, tl)) {
      | None =>
        /* Only a signature needs this: an expression in one (`{ f(x) }`),
           which has no place there but should not gain a hole. */
        remold_after_tile(Sig, acc, remold_stray(shape, t), tl)
      | Some(t) when !Tile.has_end(Right, t) =>
        remold_after_tile(Sig, acc, t, tl)
      | Some(t) =>
        switch (Tile.nibs(t)) {
        | (_, { shape, sort: Pat }) =>
          let (acc, shape, rest) =
            remold_pat_uni([Tile(t), ...acc], shape, tl, [Sig]);
          remold_sig(acc, shape, rest);
        | (_, { shape, sort: Typ }) =>
          let (acc, shape, rest) =
            remold_typ_uni([Tile(t), ...acc], shape, tl, [Sig]);
          remold_sig(acc, shape, rest);
        | (_, { shape, sort: MPat }) =>
          let (acc, shape, rest) =
            remold_mpat_uni([Tile(t), ...acc], shape, tl, [Sig]);
          remold_sig(acc, shape, rest);
        | (_, { shape, sort: TPat }) =>
          remold_tpat(~item=Sig, [Tile(t), ...acc], shape, tl)
        | (
            _,
            { sort: Drv(_) | Any | Rul | Exp | Mod | Sig | Hyp | Label, _ },
          ) =>
          remold_sig([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
        }
      }
    }
  }
/* Parentheses after a binder give it parameters. At the start
   of a module name, or after an annotation that ended its run, they
   are a new operand. Keep them intact even in an invalid header. */
and remold_mpat_tile = (shape, t) =>
  if (shape != Nib.Shape.Convex
      && (Tile.is_paren_shaped(t) || Tile.is_empty_tuple_shaped(t))) {
    None;
  } else {
    remold_tile(MPat, shape, t);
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
    | Tile(t) =>
      switch (remold_mpat_tile(shape, t)) {
      | None
          when
            is_unmolded(t)
            && (shape != Convex || fst(Tile.shapes(t)) != Convex) =>
        remold_mpat_uni(
          [hd, ...acc],
          snd(Tile.shapes(t)),
          tl,
          parent_sorts,
        )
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
                Drv(_) | Any | Pat | TPat | Rul | Exp | Mod | Sig | Hyp | MPat |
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
      switch (remold_mpat_tile(shape, t)) {
      | None =>
        /* Preserve a stray form in an unfinished module header. */
        remold_after_tile(MPat, acc, remold_stray(shape, t), tl)
      | Some(t) when !Tile.has_end(Right, t) =>
        remold_after_tile(MPat, acc, t, tl)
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

/* The segment with every tile molded again for its place, whether its sort
   changed or not. */
let rec remold_deep = (seg: t, sort: Sort.t): t =>
  remold(seg, sort)
  |> List.map(~f=(p: Piece.t) =>
       switch (p) {
       | Tile(t) when !List.is_empty(t.children) =>
         Piece.Tile({
           ...t,
           children:
             Tile.sorted_children(t)
             |> List.map(~f=((sort, child)) => remold_deep(child, sort)),
         })
       | Tile(_)
       | Grout(_)
       | Secondary(_)
       | Projector(_) => p
       }
     );

/* The prefix before the opener is in reverse order. */
let last_unclosed = (pre: t) => {
  let closed = (p: Piece.t) =>
    switch (p) {
    | Tile(t) => Tile.has_end(Right, t)
    | Grout(_)
    | Secondary(_)
    | Projector(_) => true
    };
  switch (List.split_while(List.rev(pre), ~f=closed)) {
  | (inside, [Tile(t), ...before]) => Some((before, t, List.rev(inside)))
  | (_, [Grout(_) | Secondary(_) | Projector(_), ..._] | []) => None
  };
};

/* `seg`, molded as what follows `pre` in something of sort `s`. `pre` is molded
   already, and `seg` does not change it (`settle` sees to that), but it says how `seg` starts:
   `Int` after `x :` is a type. Only its end does. All that follows a form
   without its end is inside the form, so what is before that says nothing. And
   a tile of sort `s` was molded as one of `s`'s own run and not of another
   sort's within it, so remolding can start at the last such tile. The
   exceptions are where the run of another sort does not end again, or has
   tiles of sort `s` in it too: after a rule, or a derivation's keyword.
   In a module or a rule the expressions are another sort's run, so there all of
   a member is remolded: 645 tiles for a `(` typed after 320 terms in
   `{x0 + x1 + … 1)}`, where a parenthesis has 4 (2888/F40). Starting inside
   that run would need its place in it, which only remolding knows. */
let remold_after = (pre: t, seg: t, s: Sort.t): t => {
  let (pre, shape, s) =
    switch (last_unclosed(pre)) {
    | Some((_, t, inside)) =>
      let { shape, sort }: Nib.t = snd(Tile.nibs(t));
      switch (t.sort, sort) {
      /* A `;` can still end a type member. Start at its keyword so
         remold_tpat knows which sort to return to. */
      | (Mod | Sig, TPat) => (
          [Piece.Tile(t), ...inside],
          Nib.Shape.concave(),
          t.sort,
        )
      | _ => (inside, shape, sort)
      };
    | None => (pre, Nib.Shape.concave(), s)
    };
  let rec restart = (i, found, ps: t) =>
    switch (ps) {
    | [] => found
    | [Grout(_) | Secondary(_) | Projector(_), ...ps] =>
      restart(i + 1, found, ps)
    | [Tile(t), ...ps] =>
      let found = Sort.equal(t.sort, s) ? i : found;
      let after = snd(Tile.nibs(t)).sort;
      switch (after) {
      | Rul => found
      | Drv(_) when !Sort.equal(after, s) => found
      | Drv(_)
      | Exp
      | Pat
      | Typ
      | TPat
      | Mod
      | Sig
      | Hyp
      | MPat
      | Label
      | Any => restart(i + 1, found, ps)
      };
    };
  let (before, from) = List.split_n(pre, restart(0, 0, pre));
  let shape = shape_affix(Left, before, shape);
  let remolded = remold(~shape, from @ seg, s);
  List.drop(remolded, List.length(from));
};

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

  /* The trim without its grout, which gives back the spaces it owes. */
  let secondaries = (trim: t): list(Secondary.t) =>
    trim |> Aba.join(Fn.id, Grout.owed_spaces) |> List.concat;

  let ws = (trim: t): seg =>
    List.map(secondaries(trim), ~f=Piece.secondary);

  /* Like ws, but keeps the result a trim (for re-adding grout). */
  let strip_grout = (trim: t): t =>
    switch (trim) {
    | (_, []) => trim
    | _ => Aba.mk([secondaries(trim)], [])
    };

  // postcond: result is either <ws> or <ws,g,ws'>
  let merge = ((wss, gs) as trim: t): t => {
    switch (Grout.merge(gs)) {
    | None => strip_grout(trim)
    | Some(g) =>
      let (ws, wss) = ListUtil.split_first(wss);
      Aba.mk([ws, List.concat(wss)], [g]);
    };
  };

  // grout in trim usually fits r but may not fit l; when one edit turned the
  // shapes on both its sides it fits neither (see below)
  let regrout = ((l, r): Nibs.shapes, trim: t): t =>
    if (Nib.Shape.fits(l, r)) {
      strip_grout(trim);
    } else {
      let (wss, gs) as merged = merge(trim);
      switch (gs) {
      | [] => cons_g(Grout.mk_fits_shape(l), merged)
      /* Two shapes that don't fit are alike, and one shape of grout fits
         between them. One edit can turn both, as when two operands beside
         each other become delimiters: the operator hole between them must
         become an operand's. The grout takes that shape and keeps its id.
         Skel.mk fails on shapes that don't fit. */
      | [g, ...rest] => (
          wss,
          [
            {
              ...g,
              shape: Grout.shape_fitting(l),
            },
            ...rest,
          ],
        )
      };
    };

  /* Between most pairs of tiles there is no grout. The trim is already
     one run of secondary, with no spaces to redeem or runs to join. */
  let to_seg = (trim: t) =>
    switch (trim) {
    | ([ws], []) => List.map(ws, ~f=Piece.secondary)
    | _ =>
      trim
      |> Aba.join(List.map(~f=Piece.secondary), g => [Piece.Grout(g)])
      |> List.concat
    };
};

/* `seg` itself if `made` has the same pieces: what no edit changed stays the same
   in memory, so that who looks for a change (`differences`, the caches) need not
   look into it. */
let shared = (seg: t, made: t): t =>
  List.equal(
    (p: Piece.t, q: Piece.t) =>
      phys_equal(p, q)
      || (
        switch (p, q) {
        | (Secondary(a), Secondary(b)) => phys_equal(a, b)
        | (Grout(a), Grout(b)) => phys_equal(a, b)
        | (Tile(_) | Projector(_) | Grout(_) | Secondary(_), _) => false
        }
      ),
    seg,
    made,
  )
    ? seg : made;

let rec regrout = (~deep=true, (l, r), seg) => {
  let (trim, r, tl) = regrout_affix(~deep, Direction.Right, seg, r);
  let trim = Trim.regrout((l, r), trim);
  shared(seg, Trim.to_seg(trim) @ tl);
}
and regrout_affix =
    (~deep=true, d: Direction.t, affix: t, r: Nib.Shape.t)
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
          let made =
            deep
              ? Tile.map_children(
                  regrout(Nib.Shape.(concave(), concave())),
                  t,
                )
              : t;
          let p = phys_equal(t, made) ? p : Piece.Tile(made);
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

let split_by_matching = (id: Id.t): (t => Aba.t(t, Tile.t)) =>
  Aba.split(
    fun
    | Piece.Tile(t) when t.id == id => Either.Second(t)
    | p => Either.First(p),
  );

let inner_regrout = (children: list(t)): list(t) =>
  List.map(~f=regrout((Nib.Shape.concave(), Nib.Shape.concave())), children);

/* Put the parts of each form together. What is newly inside one keeps the molds
   and holes that it had outside, until `settle` and `regrout`. */
let rec reassemble = (seg: t): t => {
  /* Bound each split by the last shard of its tile. Searching the entire
     remaining suffix for every sibling is quadratic, even for unmatched
     openers. A child has its own segment and its own shard positions. */
  let last_shard =
    List.foldi(seg, ~init=Id.Map.empty, ~f=(i, acc, p) =>
      switch (p) {
      | Piece.Tile(t) when !Tile.is_complete(t) =>
        Id.Map.set(acc, ~key=t.id, ~data=i)
      | Tile(_)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => acc
      }
    );
  let rec go = (acc, i, seg: t) =>
    switch (seg) {
    | [] => List.rev(acc)
    | [Tile(t), ..._] when !Tile.is_complete(t) =>
      let next = Id.Map.find_exn(last_shard, t.id) + 1;
      let (group, rest) = List.split_n(seg, next - i);
      let (_, match, _) =
        Option.value_exn(Aba.trim(split_by_matching(t.id, group)));
      let t = Tile.reassemble(match);
      let children = List.map(~f=reassemble, t.children);
      let p =
        Tile.to_piece({
          ...t,
          children,
        });
      go([p, ...acc], next, rest);
    | [p, ...rest] => go([p, ...acc], i + 1, rest)
    };
  Id.Map.is_empty(last_shard) ? seg : go([], 0, seg);
};

/* The sort of what comes after the tile, accounting for
 * infix operators with heterogeneous child sorts (e.g. type
 * annotation ':' in patterns): its right nib determines what
 * should come next - the same logic used by remold.
 * As there, a tile that no sort has a form for has no say:
 * the `rec` of `1 : ^w^ rec t -> t` is a type's. But an item
 * of a module or a signature that starts with one is an
 * expression, as it is with the missing operand written: the
 * `type` of `{ === type t = Int }` and of `{ ? === type t = Int }`.
 * None: the sort where the tile stands holds after it too, but for
 * `in_item`. */
let after_tile = (~skip_labels, t: Tile.t): option(Sort.t) =>
  if (is_unmolded(t)) {
    None;
  } else {
    /* A dot takes just one label. For the token after it, keep the
       surrounding sort across both the dot and its label. */
    let right = snd(Tile.nibs(t)).sort;
    skip_labels && Sort.equal(right, Label) ? None : Some(right);
  };
let in_item = (sort: Sort.t): Sort.t =>
  switch (sort) {
  | Mod
  | Sig => Exp
  | Drv(_)
  | Any
  | Pat
  | Typ
  | TPat
  | Rul
  | Exp
  | Hyp
  | MPat
  | Label => sort
  };

let next_sort = (sort, t) =>
  switch (after_tile(~skip_labels=true, t)) {
  | Some(sort) => sort
  | None => is_unmolded(t) ? in_item(sort) : sort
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

/* The forms that wait for a delimiter, the innermost first, with the shards
 * that they are missing: once `t` is passed, where `waiting` did before. A later
 * shard of a form ends the wait of what is inside: with the `else` the `if`'s,
 * the `end` in `if 1 of_alfa_exp a else a end` is not the derivation's, or the
 * two would cross. */
let waiting_after =
    (t: Tile.t, waiting: list((Id.t, list(Tile.t))))
    : list((Id.t, list(Tile.t))) => {
  let is_other = ((id, _)) => {
    incr(pieces_searched);
    !Id.equal(id, t.id);
  };
  let waiting =
    if (Tile.has_end(Left, t)) {
      waiting;
    } else {
      switch (List.drop_while(waiting, ~f=is_other)) {
      | [] => waiting
      | [_, ...around] => around
      };
    };
  Tile.has_end(Right, t)
    ? waiting : [(t.id, Tile.right_missing_shards(t)), ...waiting];
};

/* A module definition can still acquire an `in` after its right hand side. */
let can_take_in = (t: Tile.t) =>
  Sort.equal(t.sort, Mod) && Tile.is_multidelimiter(t);

let member_as_expression = (t: Tile.t): Tile.t => {
  let (form, sort) = Form.classify_label(Exp, Tile.label(t) @ ["in"]);
  {
    ...t,
    form,
    sort,
  };
};

let member_in = t => Tile.shard_of(member_as_expression(t), 2);

/* In a module an `in` that no form waits for makes the definition before it an
   expression: `let a = 1 in 2`. Of the pieces before it, the last one first, with
   their forms put together or not: that `in`, and the pieces with the expression.
   None if a written or implied `;` ended the definition, or a form in it is open. */
let take_in_before = (~has_first, before: t): option((Tile.t, t)) => {
  let rec convert = (id, passed, before) =>
    switch (before) {
    | [Piece.Tile(t), ...before] when Id.equal(t.id, id) =>
      let passed = [Piece.Tile(member_as_expression(t)), ...passed];
      Tile.has_end(Left, t)
        ? List.rev_append(passed, before) : convert(id, passed, before);
    | [p, ...before] => convert(id, [p, ...passed], before)
    | [] => List.rev(passed)
    };
  let rec line = (pieces: t) =>
    switch (pieces) {
    | [Secondary(_) as p, ...ps] => Piece.is_linebreak(p) || line(ps)
    | _ => false
    };
  /* `inside` is the form that is passed, from its last delimiter to its first. */
  let rec go = (~inside=None, passed, before) => {
    incr(pieces_searched);
    switch (before, inside) {
    | ([Piece.Tile(t) as p, ...before], Some(id)) =>
      let is_first = Id.equal(t.id, id) && Tile.has_end(Left, t);
      go(~inside=is_first ? None : inside, [p, ...passed], before);
    | ([Tile(t), ..._], None) when can_take_in(t) =>
      Some((
        member_in(t),
        List.rev_append(passed, convert(t.id, [], before)),
      ))
    | ([Tile(t), ..._], None)
        when !Tile.has_end(Right, t) || Tile.label(t) == [";"] =>
      None
    | ([Tile(t) as p, ...before], None) =>
      if (Tile.has_end(Left, t)) {
        go([p, ...passed], before);
      } else if (has_first(t.id)) {
        go(~inside=Some(t.id), [p, ...passed], before);
      } else {
        None;
      }
    | ([Grout({ shape: Concave, _ }), ...before], None)
        when line(passed) || line(before) =>
      None
    | ([(Grout(_) | Secondary(_) | Projector(_)) as p, ...before], _) =>
      go(~inside, [p, ...passed], before)
    | ([], _) => None
    };
  };
  go([], before);
};

let take_in = take_in_before(~has_first=_ => true);

let rescan_recording = (~joined, seg: t): t => {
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
    seg;
  } else {
    /* Walk left to right with the forms that wait for a delimiter after them,
     * the innermost first: each as the last tile passed of it, with the shards
     * that it is still missing. A token can only be one of the first form's.
     *
     * The shards of a form stay in label order: it waits only for those after
     * the last one passed, and none is taken before those of its own still to
     * come. So no `then` (idx 1) is taken after the `else` (idx 2) in
     * `if 1 else 2 then`, also when the `else` was passed inside another form,
     * as in `if a let x else = 1 in then`. And a form that waits for nothing
     * must not hide the one around it: `end` is the `test`'s in
     * `test let x in y end`. */
    let precedes_own = (shard: Tile.t, tl: t) =>
      List.for_all(
        tl,
        ~f=p => {
          incr(pieces_searched);
          switch (p) {
          | Piece.Tile(t) =>
            !Id.equal(t.id, shard.id)
            || Tile.l_shard(shard) < Tile.l_shard(t)
          | Grout(_)
          | Secondary(_)
          | Projector(_) => true
          };
        },
      );
    /* The shard of the first form that the token can be, if any. This handles
     * both fresh standalone tokens (label length 1) and orphaned shards from
     * deleted forms (label length > 1), as when `fix` reuses the `->` of a
     * `fun`. */
    let match_ = (waiting, t: Tile.t, tl): option(Tile.t) =>
      switch (waiting, t.shards) {
      | ([(_, missing), ..._], [_]) =>
        List.find(missing, ~f=shard =>
          Poly.equal(Tile.effective_label(shard), Tile.effective_label(t))
        )
        |> Option.filter(~f=(shard: Tile.t) =>
             Id.equal(shard.id, t.id) || precedes_own(shard, tl)
           )
      | ([], _)
      | (_, [] | [_, _, ..._]) => None
      };
    /* A spare `in` cannot pass a closer with no opener. Check that
       once per segment, only if a backward search meets a closer. Joining
       a later shard cannot introduce a first one. An id in the set still
       needs the ordinary search back to its actual left end. */
    let firsts =
      lazy({
        let ids = Hash_set.create((module Id.Key));
        List.iter(
          seg,
          ~f=piece => {
            incr(pieces_searched);
            switch (piece) {
            | Piece.Tile(t) when Tile.has_end(Left, t) =>
              Hash_set.add(ids, t.id)
            | _ => ()
            };
          },
        );
        ids;
      });
    let has_first = id => Hash_set.mem(Lazy.force(firsts), id);
    /* Only a match can change a piece. Comparing the two whole segments
       here would visit even the children of every complete tile. */
    let rec go = (waiting, acc: t, rest: t, changed) =>
      switch (rest) {
      | [] => changed ? List.rev(acc) : seg
      | [(Secondary(_) | Grout(_) | Projector(_)) as p, ...tl] =>
        go(waiting, [p, ...acc], tl, changed)
      | [Tile(t) as p, ...tl] =>
        let matched =
          switch (match_(waiting, t, tl)) {
          | Some(u) when !Poly.equal(t, u) => Some((u, acc))
          /* Retyping the opener of a definition in a module can
             leave its 'in' loose. As when typing 'in' last, change
             the item to an expression. An 'in' that still has an
             opener belongs to it. */
          | None
              when
                !Tile.has_end(Left, t)
                && Tile.effective_label(t) == ["in"]
                && !List.Assoc.mem(waiting, t.id, ~equal=Id.equal) =>
            take_in_before(~has_first, acc)
          | Some(_)
          | None => None
          };
        switch (matched) {
        | Some((u, acc)) =>
          joined(t, u);
          go(waiting_after(u, waiting), [Tile(u), ...acc], tl, true);
        | None => go(waiting_after(t, waiting), [p, ...acc], tl, changed)
        };
      };
    go([], [], seg, false);
  };
};

let rescan = (seg: t) => rescan_recording(~joined=(_, _) => (), seg);

/* Where the code after the delimiter `i` of `t` is typed. `in_case` is whether
   `t` itself stands in a `case`. */
let place_inside = (~in_case, t: Tile.t, i: int): Form.Expansion.place => {
  let sort = Mold.child_sort(Tile.mold(t), i);
  {
    local: sort,
    parent: sort,
    in_case: Tile.is_case(t) ? lazy(true) : in_case,
  };
};

let is_open_case = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) => Tile.is_case(t) && !Tile.has_end(Right, t)
  | Grout(_)
  | Secondary(_)
  | Projector(_) => false
  };

/* Whether a token typed at `place` opens the form that `t` is of, whose first
   delimiter it is. A complete expression is also a module member: with its `in`,
   a let does not open a ModLet. */
let opens_as_typed = (place: Form.Expansion.place, t: Tile.t): bool => {
  let (sort, label, _) = Form.Expansion.typed(place, Tile.token(t, 0));
  List.equal(String.equal, label, Tile.label(t))
  /* A signature's bare `type` took an equals sign after its pattern. */
  || sort == Sig
  && t.form == Compound(ModType)
  /* After a type, the parent can be what opens the member. Its
     final `in` decides this even when the `=` is missing. */
  || Sort.equal(sort, Mod)
  && Sort.equal(t.sort, Exp)
  && Tile.has_end(Right, t)
  && Form.is_compound(Tile.label(t), sort);
};

/* Whether a form that has all its delimiters is cut if it comes to stand at
   `place`, because one that ends earlier opens there. In a module the `=` of
   `let x =` is its last delimiter, and so takes the first half of the `==` in
   `let x == y = 1 in x`. */
let is_cut_at = (place: Form.Expansion.place, t: Tile.t): bool => {
  let (_, label, _) = Form.Expansion.typed(place, Tile.token(t, 0));
  let last = List.length(label) - 1;
  last > 0
  && Tile.is_complete(t)
  && List.length(label) < Tile.arity(t)
  && List.is_prefix(Tile.label(t), ~prefix=label, ~equal=String.equal)
  && List.exists(List.nth_exn(t.children, last - 1), ~f=p =>
       Option.exists(
         Piece.token_of(p),
         ~f=Token.operator_extends(~delimiter=List.nth_exn(label, last)),
       )
     );
};

/* How many tokens there are, with those inside of others, and gaps. */
let rec count_tokens = (seg: t): int =>
  List.sum((module Int), seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      List.length(t.shards)
      + List.sum((module Int), t.children, ~f=count_tokens)
    | Grout(_)
    | Secondary(_)
    | Projector(_) => 1
    }
  );

/* `seg` after its first `n` tokens and gaps, with the form that these are inside
   of, if any, taken apart. */
let split_tokens = (n: int, seg: t): (t, t) => {
  let rec go = (n, before: t, seg: t) =>
    switch (seg) {
    | [p, ...tl] when n > 0 =>
      let size = count_tokens([p]);
      switch (p) {
      | Tile(t) when size > n => go(n, before, Tile.disassemble(t) @ tl)
      | Tile(_)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => go(n - size, [p, ...before], tl)
      };
    | [_, ..._]
    | [] => (List.rev(before), seg)
    };
  go(n, [], seg);
};

/* Where a definition or a member of a module ends. What is after it is read as it
   was, whatever is typed before it, but for forms that are open around both. */
let ends_item = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) =>
    Tile.is_complete(t)
    && (
      Tile.is_definition_form(t)
      || List.equal(String.equal, Tile.label(t), [";"])
    )
  | Grout(_)
  | Secondary(_)
  | Projector(_) => false
  };

/* The sort of the place after `before`, reversed, in something of sort `sort`,
   read only as far back as needed: every key asks. */
let sort_after = (~skip_labels, sort: Sort.t, before: t): Sort.t => {
  /* `crossed`: over a tile that no sort has a form for. No frame for each, as
     there can be thousands. */
  let rec go = (~crossed, before: t): Sort.t => {
    let found = sort => crossed ? in_item(sort) : sort;
    switch (before) {
    | [] => found(sort)
    | [Tile(t), ...before] =>
      switch (after_tile(~skip_labels, t)) {
      | Some(sort) => found(sort)
      | None => go(~crossed=crossed || is_unmolded(t), before)
      }
    | [Grout(_) | Secondary(_) | Projector(_), ...before] =>
      go(~crossed, before)
    };
  };
  go(~crossed=false, before);
};

/* Those that come later in one form and open another: `test` */
let can_continue_or_open: Token.t => bool = {
  let later =
    List.concat_map(Form.forms, ~f=((_, { label, _ }: Form.def)) =>
      List.drop(label, 1)
    )
    |> String.Set.of_list;
  token => Set.mem(later, token) && Form.Expansion.is_leading(token);
};

/* Completion can recognize the former owner of a freed delimiter
   without adding a field to every tile. Its index distinguishes two
   delimiters from the same form. */
let freed_id = (t: Tile.t) =>
  Id.derive(~salt="freed-shard-" ++ Int.to_string(Tile.l_shard(t)), t.id);

/* The molded `seg` as typing its tokens at `place`, from left to right, would
   read them: a form that its first token does not open there is taken apart, that
   token opens the one it does open, and the forms find their delimiters again
   (the caller sees to it). With them go the sorts of the places after it. So what
   follows the first such token may have to be read again, once it is molded:
   given is the number of tokens up to it, which are not looked at anymore
   (`from`). None if there is no such form.
   Nor does a token open a form that one before it waits for, as `hint` does for
   the `test` of `test a end`; without the `hint`, it opens that one.
   A form allowed by `keep_forms` stays if its first token opens nothing here:
   what stands before it may change again, as in `cas a | b => c`.
   `waiting` are the forms unfinished before `seg` (waiting_after). Where `stops`
   holds and no form of `seg` is open, the rest is read as it was. */
let reopen_forms =
    (
      ~keep_forms: Tile.t => bool,
      ~from: Lazy.t(int),
      ~place: Form.Expansion.place,
      ~waiting: Lazy.t(list((Id.t, list(Tile.t)))),
      ~stops: Piece.t => bool,
      seg: t,
    )
    : option((int, t)) => {
  let first = ref(None);
  let is_waited_for = (waiting, t: Tile.t) =>
    can_continue_or_open(Tile.token(t, 0))
    && (
      switch (Lazy.force(waiting)) {
      | [(_, [shard, ..._]), ..._] =>
        Poly.equal(Tile.effective_label(shard), [Tile.token(t, 0)])
      | [(_, []), ..._]
      | [] => false
      }
    );
  let opens_one = (place, t: Tile.t) => {
    let (_, label, d) =
      Form.Expansion.typed(place, Tile.token(t, Tile.l_shard(t)));
    List.length(label) > 1 && Direction.equal(d, Left);
  };
  let has_opener = (waiting, t: Tile.t) =>
    List.exists(Lazy.force(waiting), ~f=((id, _)) => Id.equal(id, t.id));
  /* `seen` is what `acc` is made of. */
  let rec go =
          (
            ~is_open,
            seen: t,
            waiting,
            place: Form.Expansion.place,
            acc: t,
            seg: t,
          )
          : t =>
    switch (seg) {
    | [] => List.rev(acc)
    | [p, ..._] when !is_open && stops(p) => List.rev_append(acc, seg)
    | [(Grout(_) | Secondary(_) | Projector(_)) as p, ...tl] =>
      go(~is_open, [p, ...seen], waiting, place, [p, ...acc], tl)
    | [Tile(t) as p, ...tl] =>
      incr(pieces_searched);
      let place =
        after_item_gap(place, acc)
          ? {
            ...place,
            local: place.parent,
          }
          : place;
      let is_open = is_open || !Tile.has_end(Right, t);
      /* The rest is inside an open form even before its last delimiter
         arrives. A stray operator can change the local sort without
         ending that context, as in `of_jdmt 1 / val 1 end end`. */
      let place_after =
        Tile.has_end(Right, t)
          ? {
            ...place,
            local: next_sort(place.local, t),
          }
          : place_inside(~in_case=place.in_case, t, Tile.r_shard(t));
      let definition =
        t.form == Compound(SigTypeAbstract)
        && place.local == Sig
        && has_type_definition(tl);
      let stays =
        (
          Tile.has_end(Left, t)
            ? !is_waited_for(waiting, t)
              && (
                opens_as_typed(place, t)
                || keep_forms(t)
                && Tile.is_multidelimiter(t)
                && !opens_one(place, t)
                /* In a signature a declaration opens on its own.
                   The equals sign of the former definition is still
                   written and must be read in its pattern. */
                && !(
                     Sort.equal(place.local, Sig)
                     && Form.is_compound([Tile.token(t, 0)], Sig)
                   )
              )
            : !opens_one(place, t) || has_opener(waiting, t)
        )
        || count_tokens(seen) < Lazy.force(from);
      if (stays && !definition) {
        let waiting =
          Tile.is_complete(t)
            ? waiting : (lazy(waiting_after(t, Lazy.force(waiting))));
        go(~is_open, [p, ...seen], waiting, place_after, [p, ...acc], tl);
      } else {
        if (Option.is_none(first^)) {
          first := Some(count_tokens(seen) + 1);
        };
        let (sort, label, d) =
          definition
            ? (Sort.Sig, Form.label_of(Compound(ModType)), Direction.Left)
            : Form.Expansion.typed(place, Tile.token(t, Tile.l_shard(t)));
        let (form, sort) = Form.classify_label(sort, label);
        let opener = {
          ...t,
          form,
          sort,
          shards: [
            switch (d) {
            | Left => 0
            | Right => List.length(label) - 1
            },
          ],
          children: [],
        };
        let rest =
          List.map2_exn(
            List.tl_exn(t.shards),
            t.children,
            ~f=(shard, child) => {
              let (form, sort) =
                Form.classify_label(place.parent, [Tile.token(t, shard)]);
              child
              @ [
                Piece.Tile({
                  id: freed_id(Tile.shard_of(t, shard)),
                  form,
                  sort,
                  shards: [0],
                  children: [],
                }),
              ];
            },
          );
        go(
          ~is_open=true,
          [p, ...seen],
          waiting,
          place_after,
          List.rev_append([Piece.Tile(opener), ...List.concat(rest)], acc),
          tl,
        );
      };
    };
  let seg = go(~is_open=false, [], waiting, place, [], seg);
  Option.map(first^, ~f=n => (n, seg));
};

/* Only the new segment still has its spaces and holes. Count them in
   the suffix without consuming a tile of the old segment. */
let split_unchanged_suffix = (~before, seg) => {
  let rec same_end = (n, seg: t, was: t) =>
    switch (seg, was) {
    | ([p, ...seg], _) when skip_secondary_and_grout(p) =>
      same_end(n + 1, seg, was)
    | ([Tile(t), ...seg], [Tile(u), ...was]) when phys_equal(t, u) =>
      same_end(n + 1, seg, was)
    /* Stopping early for any other piece only sends more of the
       segment through the ordinary traversal, which handles every kind. */
    | _ => n
    };
  let n_same = same_end(0, List.rev(seg), List.rev(before));
  List.split_n(seg, List.length(seg) - n_same);
};

/* The id of a token that gets a form of its own: that of the form whose first
   it was, so that a form that is read again is the same. */
let own_id = (t: Tile.t): Id.t => Tile.has_end(Left, t) ? t.id : Id.mk();

/* A place among tokens and gaps: before the `index`-th, or so many characters
   into it. */
type run_place = {
  index: int,
  into: int,
};

/* What cut_runs makes */
type joined_runs = {
  tokens: t,
  caret: run_place,
  is_changed: bool,
};

/* The place `into` characters into these tokens, of which the first is the
   `index`-th */
let rec place_in = (index, into, words) =>
  switch (words) {
  | [word, ...words] when into >= Token.length(word) =>
    place_in(index + 1, into - Token.length(word), words)
  | [_, ..._]
  | [] => {
      index,
      into,
    }
  };

/* A run is bounded by whitespace, a quoted token, a projector or a probe.
   In a whole reading the forms have been taken apart. In unfinished code
   a form still together is also a boundary. */
let runs_cut = ref(0);
let cut_run = {
  let outside = Hashtbl.create((module String));
  let inside = Hashtbl.create((module String));
  (~sort=Sort.Exp, text) => {
    incr(runs_cut);
    let known = Sort.is_drv(sort) ? inside : outside;
    switch (Hashtbl.find(known, text)) {
    | Some(words) => words
    | None => Form.remember(known, text, Form.tokens_of_run(~sort, text))
    };
  };
};

/* A hole contributes just the spaces it stands for. A projector has
   no text that can join the surrounding tokens. */
let run_text = (p: Piece.t) =>
  switch (p) {
  | Grout(g) => Some(String.make(g.spaces, ' '))
  | Tile(_)
  | Secondary(_)
  | Projector(_) => Piece.token_of(p)
  };

/* A waiting delimiter can cut a word again: in `=>|` the bar must
   recover its id even though it was briefly part of the arrow.
   Count the same text on both sides of the cut. Spaces exposed by
   splitting a quote were part of a tile and are now secondary pieces.
   Skipping them would lend an earlier tile's id to a later one. */
let byte_length = p =>
  Option.value_map(run_text(p), ~default=0, ~f=String.length);

let original_at = (source: t) => {
  let rec skip = ((n, pieces)) =>
    switch (pieces) {
    | [Piece.Tile(t), ..._] when n == 0 => (Some(t), n, pieces)
    | [p, ...tl] when n >= 0 => skip((n - byte_length(p), tl))
    | [_, ..._]
    | [] => (None, n, pieces)
    };
  let cursor = ref((0, source));
  length => {
    let (tile, n, pieces) = skip(cursor^);
    cursor := (n + length, pieces);
    tile;
  };
};

let recut_run = (sort, run, words) => {
  let original = original_at(run);
  List.map(words, ~f=s =>
    switch (original(String.length(s))) {
    | Some(t) when String.equal(Tile.token(t, Tile.l_shard(t)), s) =>
      Piece.Tile(t)
    | old =>
      let id =
        Option.value_or_thunk(Option.map(old, ~f=own_id), ~default=Id.mk);
      /* Splitting a quoted token can expose whitespace or a comment.
         Give it the same representation as typing it outside the quotes. */
      if (Token.is_secondary(s)) {
        Piece.mk_secondary(id, s);
      } else {
        let (form, sort) = Form.classify_label(sort, [s]);
        Piece.Tile({
          id,
          form,
          sort,
          shards: [0],
          children: [],
        });
      };
    }
  );
};

/* Keep the caret on the same character when a run changes its cut. */
let recut_caret = (caret: run_place, start, stop, run, news) =>
  if (caret.index < start) {
    caret;
  } else if (caret.index >= stop) {
    {
      ...caret,
      index: caret.index - (stop - start) + List.length(news),
    };
  } else {
    let width = p =>
      Option.value_map(run_text(p), ~default=0, ~f=Token.length);
    let left = List.take(run, caret.index - start);
    place_in(
      start,
      List.sum((module Int), left, ~f=width) + caret.into,
      news,
    );
  };

let is_drv_only_piece = (p: Piece.t): bool =>
  switch (p) {
  | Piece.Tile({ shards: [i], _ } as t) =>
    switch (t.form) {
    | Form.Tok(tok)
    | Form.TokInfix(tok) => Form.is_drv_only_operator(tok)
    | Form.Compound(_) => Form.is_drv_only_operator(Tile.token(t, i))
    }
  | Piece.Tile(_)
  | Grout(_)
  | Secondary(_)
  | Projector(_) => false
  };

let cut_runs =
    (
      ~sort=Sort.Exp,
      ~track_sort=false,
      ~operators_only=false,
      ~is_probed,
      ~caret: run_place,
      tokens: t,
    )
    : joined_runs => {
  let free =
    fun
    | Piece.Tile({ shards: [i], _ } as t) => {
        let tok = Tile.token(t, i);
        (
          operators_only
            ? Token.is_potential_operator(tok)
            : !Token.is_string_or_comment(tok)
        )
        && !(Tile.has_end(Left, t) && is_probed(t.id));
      }
    | Grout(g) => g.spaces == 0 && !is_probed(g.id)
    | Tile(_)
    | Secondary(_)
    | Projector(_) => false;
  let word = t => Tile.token(t, Tile.l_shard(t));
  let next_sort_piece = (sort, p) =>
    switch (p) {
    | Piece.Tile(t) when !Tile.has_end(Right, t) => snd(Tile.nibs(t)).sort
    | Piece.Tile(t) when !Sort.is_drv(sort) => next_sort(sort, t)
    | Piece.Tile(_)
    | Grout(_)
    | Secondary(_)
    | Projector(_) => sort
    };
  let next_sort = (sort, seg) =>
    track_sort ? List.fold(seg, ~init=sort, ~f=next_sort_piece) : sort;
  let rec go = (sort, start, before, caret: run_place, changed, rest: t) =>
    switch (rest) {
    | [] => {
        tokens: changed ? List.rev(before) : tokens,
        caret,
        is_changed: changed,
      }
    | [Tile({ shards: [_], _ } as t) as p, ...tl]
        when
          switch (tl) {
          | [q, ..._] when free(q) => free(p)
          | []
          | [_, ..._] =>
            !Sort.is_drv(sort) && is_drv_only_piece(p) && free(p)
          } =>
      let (run, rest) = List.split_while(rest, ~f=free);
      let tiles = tiles(run);
      let olds = List.map(tiles, ~f=word);
      let news = cut_run(~sort, String.concat(olds));
      let stop = start + List.length(run);
      if (List.equal(String.equal, olds, news)) {
        go(
          next_sort(sort, run),
          stop,
          List.rev_append(run, before),
          caret,
          changed,
          rest,
        );
      } else {
        let pieces = recut_run(t.sort, run, news);
        go(
          next_sort(sort, pieces),
          start + List.length(news),
          List.rev_append(pieces, before),
          recut_caret(caret, start, stop, run, news),
          true,
          rest,
        );
      };
    | [p, ...rest] =>
      go(
        track_sort ? next_sort_piece(sort, p) : sort,
        start + 1,
        [p, ...before],
        caret,
        changed,
        rest,
      )
    };
  go(sort, 0, [], caret, false, tokens);
};

/* `seg` with the molds of its place, where `was` is the code before it was
   edited, which had them. Tiles are molded from left to right, each by the form
   and sort of those before it. So at each level the first that is not as it was
   is found, and what follows is remolded; and so is each child, of which
   nothing before is known if it stood elsewhere, or had another sort. One mold
   depends on what comes after it, up to the next tile: a tuple's label is one by
   its `=` (remold_operand). So what can be a label just before that place is
   remolded too. `settled` are pieces in `seg` that are new, but whose children
   have the molds of their place already, as those of pasted code. Where
   `keep_tokens` holds for `seg`, no token in it is read again: only the molds
   change. A new child or one whose sort changes is asked anew. */
let settle_reading =
    (
      ~is_probed: Id.t => bool=_ => false,
      ~was: t,
      ~settled: t=[],
      ~keep_tokens: t => bool=_ => false,
      ~joined=(_, _) => (),
      ~keep_forms=_ => true,
      seg: t,
      s: Sort.t,
    )
    : (t, bool) => {
  let read_again = ref(false);
  /* The current run can be read again even during completion. That
     does not make an already finished form inside it half of an edit. */
  let completing = keep_tokens(seg);
  let children = (t: Tile.t): list(((Id.t, int), (t, Sort.t))) =>
    List.map2_exn(
      List.drop_last_exn(t.shards), t.children, ~f=(shard, child) =>
      ((t.id, shard), (child, Mold.child_sort(Tile.mold(t), shard)))
    );
  /* The children that are settled, by what delimiter they follow */
  let known =
    lazy({
      let table = Hashtbl.Poly.create();
      let rec add = (seg: t) =>
        List.iter(
          seg,
          ~f=
            fun
            | Piece.Tile(t) =>
              List.iter(
                children(t),
                ~f=((key, (child, _) as data)) => {
                  Hashtbl.set(table, ~key, ~data);
                  add(child);
                },
              )
            | Grout(_)
            | Secondary(_)
            | Projector(_) => (),
        );
      List.iter(
        settled,
        ~f=
          fun
          | Piece.Tile(t) =>
            List.iter(children(t), ~f=((key, data)) =>
              Hashtbl.set(table, ~key, ~data)
            )
          | Grout(_)
          | Secondary(_)
          | Projector(_) => (),
      );
      add(was);
      table;
    });
  let molds_alike = (p: Piece.t, q: Piece.t) =>
    switch (p, q) {
    | (Tile(t), Tile(u)) =>
      phys_equal(t, u)
      || Id.equal(t.id, u.id)
      && List.equal(Int.equal, t.shards, u.shards)
      && (phys_equal(t.form, u.form) || Poly.equal(t.form, u.form))
      && Sort.equal(t.sort, u.sort)
    | (Projector(_), Projector(_)) => true
    | (Tile(_) | Projector(_) | Grout(_) | Secondary(_), _) => false
    };
  /* Whether all that was put in, taken out or changed at the start of `seg` is
     an operand: a letter in a name, a digit. No token opens or ends another form
     for that. */
  let only_an_operand = (~was: t, seg: t): bool => {
    let is_operand = (p: Piece.t) =>
      switch (p) {
      | Tile({ form: Tok(token), _ }) =>
        Token.is_potential_operand(token)
        && !Form.Expansion.is_leading(token)
      | Tile(_)
      | Projector(_)
      | Grout(_)
      | Secondary(_) => false
      };
    let next = List.drop_while(~f=skip_secondary_and_grout);
    let alike = (seg, was) =>
      switch (next(seg), next(was)) {
      | ([], []) => true
      | ([p, ..._], [q, ..._]) => molds_alike(p, q)
      | ([], [_, ..._])
      | ([_, ..._], []) => false
      };
    switch (next(seg), next(was)) {
    | ([p, ...seg'], [q, ...was']) when is_operand(p) && is_operand(q) =>
      alike(seg', was') || alike(seg', was) || alike(seg, was')
    | ([p, ...seg'], _) when is_operand(p) && alike(seg', was) => true
    | (_, [q, ...was']) when is_operand(q) => alike(seg, was')
    | _ => false
    };
  };
  /* `pre`, reversed, without the token at its end that can be a label, and
     that token with what follows it, if there is one. */
  let split_label = (pre: t): option((t, t)) =>
    switch (List.split_while(pre, ~f=skip_secondary_and_grout)) {
    | (gaps, [Tile(t) as p, ...pre]) when can_be_label(t) =>
      Some((pre, [p, ...List.rev(gaps)]))
    | (_, [Tile(_) | Projector(_) | Grout(_) | Secondary(_), ..._] | []) =>
      None
    };
  /* A pattern dot changes the sort of an operand to its left. Revisit
     the same receiver when the dot is introduced, removed, or separated
     from it by an edit. Before a further dot the previous selection can
     itself change sort. What precedes that selection stays an expression. */
  let rec to_dot = (seg: t) =>
    switch (seg) {
    | [Tile({ form: Compound(Dot), _ }), ..._] => true
    | [
        Secondary(_) | Grout(_) |
        Tile({
          form: Compound(Ap | ApEmpty | ApExpTyp | Parens) | Tok("()"),
          _,
        }),
        ...tl,
      ] =>
      to_dot(tl)
    | _ => false
    };
  let split_operand = (pre: t, before: t, seg: t) =>
    switch (List.split_while(pre, ~f=skip_secondary_and_grout)) {
    /* The token at the edit may itself be the preceding dot's label.
       Splitting A into A.C changes which dot finishes M.A.C. */
    | (
        gaps,
        [Tile({ form: Compound(Dot), sort: Pat | Exp, _ }) as dot, ...rest],
      ) =>
      Some((rest, [dot, ...List.rev(gaps)]))
    | _ when to_dot(before) || to_dot(seg) =>
      let (pre, _, receiver) = qualifier(pre);
      List.is_empty(receiver) ? None : Some((pre, receiver));
    | _ => split_label(pre)
    };
  let recut_operators = (should_cut, seg, s) =>
    if (!should_cut) {
      seg;
    } else {
      let res =
        cut_runs(
          ~sort=s,
          ~track_sort=true,
          ~operators_only=true,
          ~is_probed,
          ~caret={
            index: 0,
            into: 0,
          },
          seg,
        );
      res.is_changed ? res.tokens : seg;
    };
  let rec go =
          (
            ~was: option((t, Sort.t)),
            ~keep: bool,
            ~in_case: Lazy.t(bool),
            seg: t,
            s: Sort.t,
          )
          : t =>
    switch (was) {
    | Some((before, sort))
        when phys_equal(before, seg) && Sort.equal(sort, s) => seg
    | Some((before, sort)) when Sort.equal(sort, s) =>
      settle_from(
        ~keep,
        ~keep_forms=_ => true,
        ~in_case,
        [],
        List.filter(before, ~f=p => !skip_secondary_and_grout(p)),
        seg,
        s,
      )
    /* A change of sort, as from module to signature, changes what
       the same words open; crossing into or out of a derivation also
       changes how adjacent operator tokens cut (`|` `-` <-> `|-`).
       A new parent can be temporary: pasting `rec a->` before `rec->->`
       first puts the old rec in the new one's binder. Keep its partners
       until the whole edit is read. */
    | Some((_, sort)) =>
      let keep = keep && keep_tokens(seg);
      let seg =
        recut_operators(
          !keep && !Bool.equal(Sort.is_drv(sort), Sort.is_drv(s)),
          seg,
          s,
        );
      settle_from(
        ~keep,
        /* Completion reads no half of an edit: a finished form that opens
           nothing here is one all the same, as the `rec` of
           `1 : (a > (rec u -> a)`. */
        ~keep_forms=t => completing && Tile.is_complete(t),
        ~in_case,
        [],
        [],
        seg,
        s,
      );
    | None =>
      /* An implied opener can enclose complete forms: the missing
         parenthesis in `{let=1)` must not turn the item into a let-in.
         An unfinished opener, as in `module:a{let=`, can give the
         following words a new sort. */
      let keep =
        keep && (List.for_all(seg, ~f=Piece.is_complete) || keep_tokens(seg));
      let seg = recut_operators(!keep && Sort.is_drv(s), seg, s);
      settle_from(
        ~keep,
        ~keep_forms=Tile.is_complete,
        ~in_case,
        [],
        [],
        seg,
        s,
      );
    }
  /* `pre` is what stands before, reversed, molded as it was. What a token opens
     depends on the sort where it stands, so on what is around it and on what is
     before it: `poly` after `type t =`, `|` after `case x`. So from the
     first change on the tokens are read again, but for the first `from`. */
  and settle_from =
      (
        ~from=0,
        ~keep,
        ~keep_forms=_ => false,
        ~in_case,
        pre: t,
        before: t,
        seg: t,
        s: Sort.t,
      )
      : t => {
    /* `level` is what stands beside `t`, up to `t` at least. */
    let in_case_inside = (~level: Lazy.t(t), t: Tile.t) =>
      lazy(
        Tile.is_case(t)
        || Lazy.force(in_case)
        || List.take_while(Lazy.force(level), ~f=p =>
             !Id.equal(Piece.id(p), t.id)
           )
        |> List.exists(~f=is_open_case)
      );
    switch (seg, before) {
    | ([], []) => List.rev(pre)
    | ([], [_, ..._]) =>
      /* The `=` after a label can be what is gone. */
      switch (split_operand(pre, before, seg)) {
      | None => List.rev(pre)
      | Some((pre, label)) =>
        let pre = List.rev(pre);
        pre @ remold_after(pre, label, s);
      }
    | ([p, ...tl], _) when skip_secondary_and_grout(p) =>
      settle_from(~keep, ~keep_forms, ~in_case, [p, ...pre], before, tl, s)
    | ([p, ...tl], [q, ...before]) when molds_alike(p, q) =>
      let p =
        switch (p, q) {
        | (Tile(t), Tile(u)) when !phys_equal(t, u) =>
          let was = List.map(children(u), ~f=snd);
          let level = lazy(List.rev(pre));
          Piece.Tile({
            ...t,
            children:
              List.map2_exn(children(t), was, ~f=((_, (child, s)), was) =>
                go(
                  ~was=Some(was),
                  ~keep,
                  ~in_case=in_case_inside(~level, t),
                  child,
                  s,
                )
              ),
          });
        | (Tile(_) | Projector(_) | Grout(_) | Secondary(_), _) => p
        };
      settle_from(~keep, ~keep_forms, ~in_case, [p, ...pre], before, tl, s);
    | ([_, ..._], _) =>
      let level = lazy(List.rev_append(pre, seg));
      let inside = (~before_remold: Piece.t, p: Piece.t) =>
        switch (p) {
        | Tile({ children: [_, ..._], _ } as t) =>
          let known = Lazy.force(known);
          let old_sorts =
            switch (before_remold) {
            | Tile(t0)
                when List.length(t0.children) == List.length(t.children) =>
              Some(List.map(children(t0), ~f=((_, (_, s0))) => s0))
            | Tile(_)
            | Projector(_)
            | Grout(_)
            | Secondary(_) => None
            };
          Piece.Tile({
            ...t,
            children:
              List.mapi(
                children(t),
                ~f=(i, (key, (child, s))) => {
                  let child =
                    switch (old_sorts) {
                    | Some(ss) =>
                      recut_operators(
                        !keep
                        && !
                             Bool.equal(
                               Sort.is_drv(List.nth_exn(ss, i)),
                               Sort.is_drv(s),
                             ),
                        child,
                        s,
                      )
                    | None => child
                    };
                  let child =
                    go(
                      ~was=Hashtbl.find(known, key),
                      ~keep,
                      ~in_case=in_case_inside(~level, t),
                      child,
                      s,
                    );
                  Hashtbl.set(known, ~key, ~data=(child, s));
                  child;
                },
              ),
          });
        | Tile(_)
        | Projector(_)
        | Grout(_)
        | Secondary(_) => p
        };
      let (pre_rev, label) =
        split_operand(pre, before, seg) |> Option.value(~default=(pre, []));
      let pre = List.rev(pre_rev);
      let old = seg;
      let (changed, same) = split_unchanged_suffix(~before, seg);
      /* An enclosing delimiter can change what its children open.
         Settle the children at the sort of the remolded parent, so
         that a temporary sort cannot take their delimiters first. */
      let prefix_before = label @ changed;
      let (prefix, tail) =
        List.split_n(
          remold_after(pre, prefix_before @ same, s),
          List.length(prefix_before),
        );
      let seg =
        List.map2_exn(prefix_before, prefix, ~f=(p, q) =>
          inside(~before_remold=p, q)
        )
        @ List.map2_exn(same, tail, ~f=(p, q) =>
            switch (p, q) {
            | (Tile(t), Tile(u))
                when Poly.equal(t.form, u.form) && Sort.equal(t.sort, u.sort) => q
            | (Tile(_), Tile(_)) => inside(~before_remold=p, q)
            | (
                Grout(_) | Secondary(_) | Projector(_),
                Tile(_) | Grout(_) | Secondary(_) | Projector(_),
              )
            | (Tile(_), Grout(_) | Secondary(_) | Projector(_)) =>
              inside(~before_remold=p, q)
            }
          );
      /* Completion can move signature items into a module body. A
         single-token `let` or `module` then opens a definition, even
         if another item already has a supplied delimiter. */
      let changed_items = () =>
        s == Mod
        && List.exists(
             old,
             ~f=
               fun
               | Piece.Tile(t) =>
                 switch (Tile.label(t)) {
                 | [token] =>
                   Form.Expansion.is_leading(token)
                   && Form.is_compound([token], Sig)
                 | _ => false
                 }
               | _ => false,
           );
      if (keep && !changed_items() || only_an_operand(~was=before, old)) {
        pre @ seg;
      } else {
        /* From where the item with the change begins, to where it ends */
        let (item_rev, before_rev) =
          List.split_while(pre_rev, ~f=p => !ends_item(p));
        /* A form that is open around the item is its place, as it is where
           reopen_forms goes on past an opener: `@< ; - let` in a module. */
        let parent =
          List.find_map(before_rev, ~f=p =>
            switch (p) {
            | Tile(t) when !Tile.has_end(Right, t) =>
              Some(place_inside(~in_case, t, Tile.r_shard(t)).parent)
            | Tile(_)
            | Grout(_)
            | Secondary(_)
            | Projector(_) => None
            }
          )
          |> Option.value(~default=s);
        let place: Form.Expansion.place = {
          local: sort_after(~skip_labels=true, s, before_rev),
          parent,
          in_case:
            lazy(
              Lazy.force(in_case) || List.exists(before_rev, ~f=is_open_case)
            ),
        };
        let waiting =
          lazy(
            List.fold_right(
              tiles(before_rev), ~init=[], ~f=(t: Tile.t, waiting) =>
              Tile.is_complete(t) ? waiting : waiting_after(t, waiting)
            )
          );
        let stops = p =>
          ends_item(p) && List.exists(before, ~f=molds_alike(p));
        let n_before = lazy(count_tokens(before_rev));
        let from =
          lazy(
            max(from - Lazy.force(n_before), 0)
            |> max(List.is_empty(before) ? 0 : count_tokens(item_rev))
          );
        switch (
          reopen_forms(
            ~keep_forms,
            ~from,
            ~place,
            ~waiting,
            ~stops,
            List.rev_append(item_rev, seg),
          )
        ) {
        | None => pre @ seg
        | Some((n, item)) =>
          read_again := true;
          let seg =
            List.rev_append(before_rev, item)
            |> presplit_orphans
            |> rescan_recording(~joined)
            |> reassemble;
          let from = Lazy.force(n_before) + n;
          settle_from(~from, ~keep, ~keep_forms, ~in_case, [], [], seg, s);
        };
      };
    };
  };
  let seg =
    settle_from(
      ~keep=completing,
      ~keep_forms,
      ~in_case=lazy(false),
      [],
      List.filter(was, ~f=p => !skip_secondary_and_grout(p)),
      seg,
      s,
    );
  (seg, read_again^);
};
let settle = (~was, ~settled=?, ~keep_tokens=?, ~joined=?, seg, s) =>
  fst(settle_reading(~was, ~settled?, ~keep_tokens?, ~joined?, seg, s));

/* A delimiter whose form has lost its first token, and which is a form by
 * itself where it stands (the `=` of a label, the `->` in a type, `>`), is that
 * again, as reading the text anew makes it: the `=` that a `let` took is a
 * label's once the word is `letter`. Should the word be a `let` again, `rescan`
 * finds the `=` by its text. `opened` has the forms around that have their
 * first token, and `sort` is that of the place. The molds are to be right. */
let set_free = (~opened: list(Id.t), seg: t, sort: Sort.t): t => {
  let is_lost = (opened, t: Tile.t) =>
    !Tile.has_end(Left, t) && !List.mem(opened, t.id, ~equal=Id.equal);
  let freed = ref(false);
  let rec go = (opened, sort, acc: t, seg: t): t =>
    switch (seg) {
    | [] => List.rev(acc)
    | [Tile(t), ...tl] when is_lost(opened, t) =>
      let token = Tile.token(t, Tile.l_shard(t));
      if (Form.is_compound([token], sort)) {
        freed := true;
        let (form, own_sort) = Form.classify_label(sort, [token]);
        /* A later shard can acquire another opener and free a second
           delimiter at the same index. Give this release a fresh pair
           of ids, so both freed tokens can coexist. */
        let t = {
          ...t,
          id: Id.mk(),
        };
        let free: Tile.t = {
          id: List.is_empty(t.children) ? t.id : freed_id(t),
          form,
          sort: own_sort,
          shards: [0],
          children: [],
        };
        let rest =
          switch (t.shards, t.children) {
          | ([_, ...shards], [child, ...children]) =>
            child
            @ [
              Piece.Tile({
                ...t,
                shards,
                children,
              }),
            ]
          | (_, []) => []
          | ([], _) => raise(Tile.Empty_tile)
          };
        go(opened, next_sort(sort, free), [Tile(free), ...acc], rest @ tl);
      } else {
        go(opened, next_sort(sort, t), [Tile(t), ...acc], tl);
      };
    | [Tile(t) as p, ...tl] =>
      go(
        Tile.is_complete(t) ? opened : [t.id, ...opened],
        next_sort(sort, t),
        [p, ...acc],
        tl,
      )
    | [(Secondary(_) | Grout(_) | Projector(_)) as p, ...tl] =>
      go(opened, sort, [p, ...acc], tl)
    };
  if (List.exists(tiles(seg), ~f=is_lost(opened))) {
    let seg' = go(opened, sort, [], seg);
    freed^ ? seg' : seg;
  } else {
    seg;
  };
};

/* For who completes the program: a form that lost its first token, and has a
 * later one that is nothing by itself, takes back what `set_free` took from
 * between: with the `in`, the `=` in `le x = 1 in x` is a `let`'s. */
let take_back = (seg: t): t => {
  let owes = (t: Tile.t) =>
    Tile.l_shard(t) > 1
    && !
         List.exists(
           seg,
           ~f=
             fun
             | Piece.Tile(t') =>
               Id.equal(t'.id, t.id) && Tile.l_shard(t') < Tile.l_shard(t)
             | Secondary(_)
             | Grout(_)
             | Projector(_) => false,
         );
  let owed_by = (t: Tile.t) => Tile.shard_of(t, Tile.l_shard(t) - 1);
  /* From right to left, the innermost form first */
  let (_, seg', taken) =
    List.fold_right(
      seg, ~init=([], [], false), ~f=(p: Piece.t, (owed, acc, taken)) =>
      switch (p, owed) {
      | (Tile(t), [shard, ...owed])
          when
            Poly.equal(
              Tile.label(t),
              [Tile.token(shard, Tile.l_shard(shard))],
            )
            && Id.equal(t.id, freed_id(shard)) => (
          Tile.l_shard(shard) > 1 ? [owed_by(shard), ...owed] : owed,
          [Piece.Tile(shard), ...acc],
          true,
        )
      | (Tile(t), _) when owes(t) => (
          [owed_by(t), ...owed],
          [p, ...acc],
          taken,
        )
      | (Tile(_) | Secondary(_) | Grout(_) | Projector(_), _) => (
          owed,
          [p, ...acc],
          taken,
        )
      }
    );
  taken ? reassemble(seg') : seg;
};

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

/* Remolding looks past a hole, and regrouting takes one away that it sees no
   need for: `¿(x)` becomes `(x)`, and `x ⧖ ¿` just `x`. Whether that spared each
   hole of `before`, as one that was written has to stay. */
let keeps_holes = (~before: t, after: t): bool => {
  let kept =
    holes(after) |> List.map(~f=(g: Grout.t) => g.id) |> Id.Set.of_list;
  List.for_all(holes(before), ~f=g => Id.Set.mem(kept, g.id));
};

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
  | [Piece.Tile(t), ..._] => List.hd_exn(Tile.effective_label(t));

let last_string =
  fun
  | [] => "EMPTY"
  | xs =>
    switch (List.last_exn(xs)) {
    | Piece.Secondary(w) => Secondary.get_string(w.content)
    | Piece.Grout(_) => "?"
    | Piece.Projector(_) => "PROJECTOR"
    | Piece.Tile(t) => Tile.effective_label(t) |> List.last_exn
    };

let sort_of = (skel: Skel.t, seg: t): Sort.t =>
  Skel.root(skel) |> Aba.first_a |> List.nth_exn(seg) |> Piece.sort |> fst;

let root_id = (skel: Skel.t, seg: t): Id.t =>
  skel |> Skel.root |> Util.Aba.first_a |> List.nth_exn(seg) |> Piece.id;

/* Whether `f` holds of a piece, in the tiles' children too. */
let exists_deep = (~f: Piece.t => bool) => {
  let rec search = (pieces: t) =>
    switch (pieces) {
    | [] => false
    | [p, ...rest] =>
      f(p)
      || (
        switch (p) {
        | Tile({ children: [child], _ }) => search(child)
        | Tile(t) => List.exists(t.children, ~f=search)
        | Grout(_)
        | Projector(_)
        | Secondary(_) => false
        }
      )
      || search(rest)
    };
  search;
};

let deep_tile_complete = {
  let has_incomplete = exists_deep(~f=p => !Piece.is_complete(p));
  seg => !has_incomplete(seg);
};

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

let rec map_deep_with_sort = (f: (Sort.t, t) => t, sort: Sort.t, seg: t): t => {
  let out =
    f(sort, seg)
    |> List.map(~f=(p: Piece.t) =>
         switch (p) {
         | Tile(t) =>
           let t' = Tile.map_children_sorted(map_deep_with_sort(f), t);
           phys_equal(t', t) ? p : Piece.Tile(t');
         | Grout(_)
         | Projector(_)
         | Secondary(_) => p
         }
       );
  ptr_eq(out, seg) ? seg : out;
};

/* The segment, its holes owing no spaces (see Grout.t) */
let without_owed_spaces: t => t =
  map_deep(
    List.map(~f=(p: Piece.t) =>
      switch (p) {
      | Grout({ spaces, _ } as g) when spaces > 0 =>
        Piece.Grout({
          ...g,
          spaces: 0,
        })
      | Grout(_)
      | Tile(_)
      | Projector(_)
      | Secondary(_) => p
      }
    ),
  );

/* Replaces the run of spaces after each linebreak, in the tiles' children too.
   Stack-safe along the segment, like [fold_right]. */
let map_indents = (~f: (Secondary.t, t) => t, seg: t): t => {
  let rec level = (acc: t, seg: t): t =>
    switch (seg) {
    | [] => List.rev(acc)
    | [Piece.Secondary(w) as p, ...rest] when Secondary.is_linebreak(w) =>
      let (spaces, rest) = split_space_run(rest);
      level(List.rev_append(f(w, spaces), [p, ...acc]), rest);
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
      TypingWork.add(1);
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
      };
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
  let fresh = (~make=Id.mk, ~renaming, id) =>
    switch (Id.Map.find(renaming^, id)) {
    | Some(id) => id
    | None =>
      let new_id = make();
      renaming := Id.Map.set(renaming^, ~key=id, ~data=new_id);
      new_id;
    };

  /* A projector and its syntax can share an ID. Transform them together.
     Traverse right to left for replace, which sees a released shard's
     owner first. Keep unchanged pieces shared for a partial renaming. */
  let map_ids = (~on_tile, f, seg) => {
    let rec segment = (seg: t): t =>
      fold_right((p, rest) => [piece(p), ...rest], seg, []) |> shared(seg)
    and piece = (p: Piece.t): Piece.t => {
      let old = Piece.id(p);
      let id = f(old);
      let same = Id.equal(id, old);
      switch (p) {
      | Tile(t) =>
        on_tile(t, id);
        let next = Tile.map_children(segment, t);
        same && phys_equal(t, next)
          ? p
          : Tile({
              ...next,
              id,
            });
      | Grout(g) =>
        same
          ? p
          : Grout({
              ...g,
              id,
            })
      | Secondary(w) =>
        same
          ? p
          : Secondary({
              ...w,
              id,
            })
      | Projector(pr) =>
        let syntax = piece(pr.syntax);
        same && phys_equal(pr.syntax, syntax)
          ? p
          : Projector({
              ...pr,
              syntax,
              id,
            });
      };
    };
    segment(seg);
  };

  let map = (f, seg) => map_ids(~on_tile=(_, _) => (), f, seg);

  /* Assign new ids for every piece in segment, one new id for each old one:
     pieces that shared an id (the shards of an unfinished form, a projector
     and its syntax) still do. Also returns the renaming. */
  let replace =
      (~make=Id.mk, ~renaming=ref(Id.Map.empty), seg: t)
      : (t, Id.Map.t(Id.t)) => {
    /* Visit the owner before the delimiters it can take back. Only
       enter a derived id in renaming if that delimiter really exists. */
    let released = ref(Id.Map.empty);
    let fresh = id =>
      fresh(
        ~make=
          () =>
            Id.Map.find(released^, id)
            |> Option.value_or_thunk(~default=make),
        ~renaming,
        id,
      );
    let on_tile = (t: Tile.t, id) =>
      if (Tile.l_shard(t) > 1) {
        List.iter(Tile.left_missing_shards(t), ~f=shard =>
          released :=
            Id.Map.set(
              released^,
              ~key=freed_id(shard),
              ~data=
                freed_id({
                  ...shard,
                  id,
                }),
            )
        );
      };
    let seg = map_ids(~on_tile, fresh, seg);
    (seg, renaming^);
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

/* Secondary collection for outer secondary model.
   Collects (before, after) secondary runs for each term based on skeleton structure. */
module SecondaryCollection = {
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

  let read = (levels: levels, seg: t): level => {
    let level = {
      seg,
      pieces: Array.of_list(seg),
      skel:
        switch (skel(seg)) {
        | skel => Some(skel)
        | exception Skel.Nonconvex_segment => None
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
          (levels: levels, child_seg: t, acc: secondary_map): secondary_map => {
    let level = read(levels, child_seg);
    switch (level.skel) {
    | Some(skel) => collect_from_skel(levels, level.pieces, skel, acc)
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
      (levels: levels, seg: pieces, skel: Skel.t, acc: secondary_map)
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
            | Tile({ children, _ }) =>
              List.fold_left(
                ~f=
                  (acc, child_seg) =>
                    collect_from_seg(levels, child_seg, acc),
                ~init=acc,
                children,
              )
            | Projector({ syntax, _ }) =>
              /* Projectors wrap their content in parentheses. Extract the inner
                 segment and recursively collect secondary from it. */
              let inner_seg = Piece.unparenthesize(syntax);
              collect_from_seg(levels, inner_seg, acc);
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
        ~f=(acc, child) => collect_from_skel(levels, seg, child, acc),
        ~init=acc,
        children,
      );

    /* Process left/right sub-skeletons for Pre/Post/Bin */
    switch (skel) {
    | Skel.Op(_) => acc
    | Skel.Pre(_, right) => collect_from_skel(levels, seg, right, acc)
    | Skel.Post(left, _) => collect_from_skel(levels, seg, left, acc)
    | Skel.Bin(left, _, right) =>
      let acc = collect_from_skel(levels, seg, left, acc);
      collect_from_skel(levels, seg, right, acc);
    };
  };

  /* Main entry point: collect outer secondary for all terms in segment */
  let collect = (~levels: levels, seg: t): secondary_map =>
    collect_from_seg(levels, seg, Id.Map.empty);
};
