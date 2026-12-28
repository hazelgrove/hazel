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
    && (
      Tile.label(ta) == Tile.label(tb)
      /* After a missing member separator the editor can still be
         waiting for an in. The printed member has the same written
         delimiters but its form never expects that in. */
      || !mold_sorts
      && Tile.is_definition_form(ta)
      && Sort.equal(tb.sort, Mod)
      && Form.is_member_label(Tile.label(tb))
      && Tile.effective_label(ta) == Tile.label(tb)
    )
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

/* [incomplete_tiles_deep] with a memo per compound tile: a tile's own
   incomplete descendants are context-free, and an edit inside a top-level
   let or module body leaves almost all sibling compound tiles as they were. */
let incomplete_tiles_memo: Swept.t(Id.t, (Piece.t, list(Tile.t))) =
  Swept.mk();

let incomplete_tiles_incr = (seg: t): list(Tile.t) => {
  Swept.next_pass(incomplete_tiles_memo);
  let rec go = (acc, seg: t) =>
    List.fold_left(seg, ~init=acc, ~f=(acc, p) =>
      switch (p) {
      | Piece.Tile({ children: [], _ } as t) =>
        Tile.is_complete(t) ? acc : [t, ...acc]
      | Piece.Tile({ id, children, _ } as t) =>
        switch (Swept.find_opt(incomplete_tiles_memo, id)) {
        | Some((p', tiles)) when phys_equal(p', p) =>
          List.rev_append(tiles, acc)
        | _ =>
          let own = Tile.is_complete(t) ? [] : [t];
          let tiles = List.rev(List.fold_left(children, ~init=own, ~f=go));
          Swept.replace(incomplete_tiles_memo, id, (p, tiles));
          List.rev_append(tiles, acc);
        }
      | Grout(_)
      | Secondary(_)
      | Projector(_) => acc
      }
    );
  List.rev(go([], seg));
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

let end_hole = (~id: unit => Id.t, seg: t): option(Piece.t) =>
  switch (shape_affix(Left, seg, Nib.Shape.concave())) {
  | Convex => None
  | Concave(_) => Some(Piece.mk_grout(~id=id(), Convex))
  };

/* Whether no sort has a form for the tile (`!!!`, `^w^`). Such a tile has
   no say in which sort's run it sits in: the run goes on past it, so what
   follows `!!!` in a type is still read as a type, as what follows a `?`
   there is. A tile with a form at another sort ends the run instead: it
   is where that sort's run begins. */
let is_unmolded = (t: Tile.t): bool =>
  List.is_empty(Form.base_candidates(Tile.label(t)));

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

/* Whether a tile can be a label, where a dot or a tuple's `=` makes it one. */
let can_be_label = (t: Tile.t): bool =>
  !List.is_empty(Form.remold_candidates(Tile.label(t), Label));

/* A declaration keyword like `let` is no name where it has no form.
   Decide by its spelling even after remold_stray made it a token, so
   remolding the same pieces again gives the same result. */
let is_item_keyword = {
  /* Ask once per form, not once per token of a paste. */
  let words =
    List.filter_map(Form.forms, ~f=((_, def: Form.def)) =>
      switch (def.label) {
      | [word]
          when Token.is_keyword(word) && Form.is_member_label(def.label) =>
        Some(word)
      | _ => None
      }
    );
  (t: Tile.t) =>
    switch (Tile.label(t)) {
    | [word] => List.mem(words, word, ~equal=String.equal)
    | _ => false
    };
};

/* How many times a tile was remolded, for the performance budgets. */
let tiles_remolded = ref(0);
let pieces_searched = ref(0);

/* What remains open after a tile, even when only the following
   suffix is being remolded. */
let still_owed = (expected, t: Tile.t) =>
  Tile.has_end(Right, t)
    ? expected : List.drop(Tile.label(t), Tile.r_shard(t) + 1) @ expected;

/* The tiles of [seg] that are a mid-form keyword's proper prefix (`t` of
   `then`, `te` of `test`) as the first content of their line, where no open form
   before them, nor [owed], expects that keyword: those with the placeholder
   operator mold of such a prefix, and those already [pinned]. In
   [remold_level] they take their operand form, so they start something new as
   any variable there does, rather than continuing the line above. */
let fresh_line_prefixes =
    (~fresh, ~owed: list(Token.t), ~pinned: Id.Set.t, seg: t): Id.Set.t => {
  let is_prefix = (t: Tile.t) =>
    Id.Set.mem(pinned, t.id)
    || (
      switch (t.form) {
      | TokInfix(tok) =>
        Token.is_potential_operand(tok)
        /* A whole `then` still joins the pieces of a hole. Only a
           prefix like `th` starts a name on a line of its own. */
        && !List.mem(Form.infix_delimiter_words, tok, ~equal=Token.equal)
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
      go(~expected=still_owed(expected, t), found, false, ps)
    | [Secondary(_) | Projector(_), ...ps] => go(~expected, found, false, ps)
    };
  go(~expected=owed, Id.Set.empty, fresh, seg);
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

/* What follows the head of a member whose `=` is missing
   (Tile.open_member_name), split where the member's name ends: at the first
   `;`. But the `;` in a signature that the name leaves open is between that
   signature's own members (`module M : { let x : Int; let y : Int`). */
let split_member_name = (seg: t): (t, t) => {
  let opens_members = (p: Piece.t) =>
    switch (p) {
    | Tile(t) => Tile.opens_members(t)
    | Grout(_)
    | Secondary(_)
    | Projector(_) => false
    };
  let (name, rest) =
    List.split_while(seg, ~f=p => !Piece.is_semi(p) && !opens_members(p));
  switch (rest) {
  | [p, ..._] when opens_members(p) => (seg, [])
  | [_, ..._]
  | [] => (name, rest)
  };
};

/* The [remold_*] functions go over a segment with [acc], what is already
   remolded, last piece first. Each recursion along the segment is a tail call:
   a segment can have tens of thousands of pieces, and a browser's stack does
   not take that many frames. A [_uni] function stops at the first tile that
   another sort's run has, and also returns the shape there and the rest. */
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
  | Some(shape) => remold_label_uni(acc, shape, tl)
  | None => (acc, snd(Tile.shapes(t)), tl)
  }
/* A label is a single operand: mold the first piece as a Label and hand
   back the rest. As everywhere, a hole has no say: what is typed for the
   label of `e.` comes after the hole. */
and remold_label_uni = (acc: t, shape, seg: t): (t, Nib.Shape.t, t) =>
  switch (seg) {
  | [] => (acc, shape, [])
  | [hd, ...tl] =>
    switch (hd) {
    | Secondary(_)
    | Grout(_) => remold_label_uni([hd, ...acc], shape, tl)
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
/* `t` with another form or sort, and those of its children whose sort that
   changes remolded. The others are molded for the form already: whoever puts
   one together sees to that (see settle). */
and with_form = (t: Tile.t, form: Form.t, sort: Sort.t): Tile.t => {
  let remolded = {
    ...t,
    form,
    sort,
  };
  /* Settle has already visited children that the edit changed.
     Keep the tile itself for the incremental reader when it still fits. */
  if (Tile.same_shape(remolded, t)) {
    t;
  } else {
    let sort_in = (t: Tile.t) => Mold.child_sort(Tile.mold(t));
    {
      ...remolded,
      children:
        Aba.mk(t.shards, t.children)
        |> Aba.aba_triples
        |> List.map(~f=((l, child, r)) => {
             let expected = sort_in(remolded, l);
             Sort.equal(sort_in(t, l), expected)
               ? child
               : remold_level(
                   ~owed=FormLabel.between(Tile.label(remolded), l, r),
                   child,
                   expected,
                 );
           }),
    };
  };
}
/* A whole level, as [remold], with each fresh-line prefix in its operand
   form: the level is remolded with a variable in its place that begins no
   keyword, so that what is around it is molded as around any variable */
and remold_level =
    (~shape=?, ~fresh=false, ~owed: list(Token.t), seg: t, s: Sort.t): t => {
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
    let fresh = fresh_line_prefixes(~fresh, ~owed, ~pinned, r);
    Id.Set.equal(fresh, pinned) ? r : go(fresh);
  };
  go(Id.Set.empty);
}
and remold_tile = (s: Sort.t, shape, t: Tile.t): option(Tile.t) => {
  open OptUtil.Syntax;
  incr(tiles_remolded);
  /* Shape picks among candidates (a prefix or an infix `-`, parens or an
     application). When none fits, regrouting adds a hole either way, so take
     the first, as for a lone candidate; the tile's old mold would make its sort
     depend on whether that hole is written. */
  let pick = (t: Tile.t, forms: list((Form.t, Sort.t))): option(Tile.t) => {
    let fits = ((form, sort)) =>
      Nib.Shape.fits(
        shape,
        fst(
          Tile.shapes({
            ...t,
            form,
            sort,
          }),
        ),
      );
    let+ (form, sort) =
      switch (forms) {
      | [form] => Some(form)
      | _ => Option.first_some(List.find(forms, ~f=fits), List.hd(forms))
      };
    with_form(t, form, sort);
  };
  switch (
    is_item_keyword(t) ? [] : Form.remold_candidates(Tile.label(t), s)
  ) {
  /* No form for this label in s: a tile with its first shard takes a compound
     form of s spelled by its present shards. (A lone `=` must not become the
     labeled-tuple `=` of a `let` that has lost it.) */
  | [] when Tile.has_end(Left, t) =>
    Form.compound_remold_candidates(Tile.effective_label(t), s)
    |> List.map(~f=form => (form, s))
    |> pick({
         ...t,
         shards: List.init(List.length(t.shards), ~f=Fun.id),
       })
  | forms => pick(t, forms)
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

/* A tile where its sort has no form for it, in brackets that keep it there
   (the `>` of `1 : [a > b]`), is the expression it would be on its own,
   whatever it was molded as when typed. One that is no expression's either
   (`|`, or the `->` of `(1 : a) -> b`) gets the mold of a tile read there.
   So its mold depends on the text and not on the order of the keystrokes.
   In a derivation, IN_DRV, that is an expression of a derivation if it can be:
   a malformed part of one keeps no others (Any.drv_hole). */
and remold_stray = (~in_drv=false, ~in_module=false, shape, t: Tile.t): Tile.t =>
  switch (
    List.find_map(
      in_drv ? [Sort.Drv(Exp), Exp] : [Exp],
      ~f=remold_tile(_, shape, t),
    )
  ) {
  | Some(t) => t
  | None =>
    /* A signature's one-piece keyword may open a longer expression.
       Losing the braces around `module M : S` leaves the first shard
       of `module ... = ... in`, just as typing it here would. In a module
       body leave the keyword free to pair with its own equals sign. */
    let label = Tile.label(t);
    let label =
      switch (label) {
      | [word] when !in_module && is_item_keyword(t) =>
        fst(Form.Expansion.get(Exp, word))
      | _ => label
      };
    let (form, sort) = Form.classify_label(Exp, label);
    with_form(t, form, sort);
  }
/* What follows an unfinished form is its child, also after a stray one:
   `x - 1` in `fun x if y then x - 1 else 2` subtracts, and still does once the
   `->` is typed. Only a complete one leaves the rest to the sort around it. */
and remold_after_tile = (s: Sort.t, acc: t, t: Tile.t, tl: t): t => {
  let after: Nib.t =
    Tile.has_end(Right, t)
      ? {
        shape: snd(Tile.shapes(t)),
        sort: s,
      }
      : snd(Tile.nibs(t));
  remold_onto([Tile(t), ...acc], after.shape, tl, after.sort);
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
      remold_typ_uni(
        [hd, ...acc],
        snd(ProjectorCore.shapes(p)),
        tl,
        parent_sorts,
      )
    | Tile(t) when heads_member_of(parent_sorts, t) => (acc, shape, seg)
    | Tile(t) =>
      switch (remold_operand(Typ, shape, t, tl)) {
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
      | Some(t) when !Tile.has_end(Right, t) => remold_unclosed(acc, t, tl)
      /* An infix operator, so what comes before it is convex: a type, or
         the hole a missing one gets. */
      | Some(t)
          when
            Tile.has_label_of(t, Comma)
            || (Tile.has_label_of(t, Plus) || is_op_backup_of(Exp, t))
            && List.exists(~f=y => Sort.equal(Sort.Exp, y), parent_sorts) => (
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
      | None when is_unmolded(t) =>
        remold_pat_uni(
          [Tile(t), ...acc],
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
      | None => remold_after_tile(TPat, acc, remold_stray(shape, t), tl)
      | Some(t) when !Tile.has_end(Right, t) =>
        remold_after_tile(TPat, acc, t, tl)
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
            remold_label_uni([Tile(t), ...acc], shape, tl);
          remold_exp_uni(acc, shape, rest, parent_sorts);
        | (_, { shape: Convex, sort: Label })
        | (_, { sort: Exp | TPat | Mod | Sig | MPat | Any, _ }) =>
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
            remold_label_uni([Tile(t), ...acc], shape, tl);
          remold_exp(acc, shape, rest);
        | (_, { shape: Convex, sort: Label })
        | (_, { sort: Exp | TPat | Mod | Sig | MPat | Any, _ }) =>
          remold_exp([Tile(t), ...acc], snd(Tile.shapes(t)), tl)
        }
      }
    }
  }
/* The semicolon after an unfinished name belongs to the member
   list. In particular the let after a signature's "type T;" is
   another signature item, not an expression in T's pattern. */
and remold_member_name = (resume, acc, t: Tile.t, tail) => {
  let (name, rest) = split_member_name(tail);
  let acc = remold_after_tile(t.sort, acc, t, name);
  resume(acc, Nib.Shape.Convex, rest);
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
        /* No Mod form: an expression is an item too, and reads as it does
           anywhere else, from this tile on (the `x` of `{ fun x -> x }` is a
           pattern, the type after the `:` of `{ ^w^:T }` a type). The `;`
           between items has a Mod form, so it never comes here, and
           `remold_exp_uni` always takes this tile. */
        switch (remold_tile(Exp, shape, t)) {
        | None when !is_unmolded(t) =>
          remold_after_tile(
            Mod,
            acc,
            remold_stray(~in_module=true, shape, t),
            tl,
          )
        | None
        | Some(_) =>
          let (acc, shape, rest) = remold_exp_uni(acc, shape, seg, [Mod]);
          remold_mod(acc, shape, rest);
        }
      | Some(t) when Tile.open_member_name(t) =>
        remold_member_name(remold_mod, acc, t, tl)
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
            { sort: Drv(_) | Rul | TPat | Mod | Sig | MPat | Label | Any, _ },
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
      switch (remold_tile(Sig, shape, t)) {
      | None =>
        /* Only a signature needs this: an expression in one (`{ f(x) }`),
           which has no place there but should not gain a hole. */
        remold_after_tile(Sig, acc, remold_stray(shape, t), tl)
      | Some(t) when Tile.open_member_name(t) =>
        remold_member_name(remold_sig, acc, t, tl)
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
        | (
            _,
            { sort: Drv(_) | Any | Rul | Exp | TPat | Mod | Sig | Label, _ },
          ) =>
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
      | None =>
        /* Only a module's binder needs this: `module f(x) = 1 in 2`. */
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

/* a tail is remolded within its level's walk; callers remold whole levels */
let remold = (~shape=?, ~owed=[], seg, sort) =>
  remold_level(~shape?, ~owed, seg, sort);

/* What a child is molded against: its left delimiter gives its sort,
   the two around it tell which keywords are still missing. */
let child_contexts = (t: Tile.t) =>
  Aba.mk(t.shards, t.children)
  |> Aba.aba_triples
  |> List.map(~f=((l, child, r)) =>
       (
         (t.id, l),
         (
           child,
           Mold.child_sort(Tile.mold(t), l),
           FormLabel.between(Tile.label(t), l, r),
         ),
       )
     );

/* The segment with every tile molded again for its place, whether its sort
   changed or not. */
let rec remold_deep = (~owed=[], seg: t, sort: Sort.t): t =>
  remold(~owed, seg, sort)
  |> List.map(~f=(p: Piece.t) =>
       switch (p) {
       | Tile(t) when !List.is_empty(t.children) =>
         Piece.Tile({
           ...t,
           children:
             child_contexts(t)
             |> List.map(~f=((_, (child, sort, owed))) =>
                  remold_deep(~owed, child, sort)
                ),
         })
       | Tile(_)
       | Grout(_)
       | Secondary(_)
       | Projector(_) => p
       }
     );

let remold_deep = (seg, sort) => remold_deep(seg, sort);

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

/* The last member head in `pre` with a name that ends, in `pre` or in the `seg`
   after it. What follows that end is at member level again, also where the name left a
   form open (`let f(x; let y = 2`). With the head are what stands before it, in
   reverse order, and what follows it in `pre`. */
let last_ended_name = (pre: t, seg: t): option((t, Tile.t, t)) => {
  let rec go = (pre, after) =>
    switch (last_unclosed(pre)) {
    | None => None
    | Some((before, t, inside)) =>
      let after = inside @ after;
      Tile.open_member_name(t)
        ? List.is_empty(snd(split_member_name(after @ seg)))
            ? None : Some((before, t, after))
        : go(List.rev(before), [Piece.Tile(t), ...after]);
    };
  go(pre, []);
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
let remold_after = (~owed, pre: t, seg: t, s: Sort.t): t => {
  let owed_after = (~owed, outside: t) =>
    List.fold(outside, ~init=owed, ~f=(expected, p: Piece.t) =>
      switch (p) {
      | Tile(t) => still_owed(expected, t)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => expected
      }
    );
  let (pre, shape, s, owed) =
    switch (last_ended_name(pre, seg)) {
    /* Keep the head in the walk, which finds the end of its name. */
    | Some((outside, head, after)) => (
        [Piece.Tile(head), ...after],
        Nib.Shape.concave(),
        head.sort,
        owed_after(~owed, outside),
      )
    | None =>
      switch (last_unclosed(pre)) {
      | Some((outside, t, inside)) =>
        let { shape, sort }: Nib.t = snd(Tile.nibs(t));
        (
          inside,
          shape,
          sort,
          owed_after(~owed=still_owed(owed, t), outside),
        );
      | None => (pre, Nib.Shape.concave(), s, owed)
      }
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
      | MPat
      | Label
      | Any => restart(i + 1, found, ps)
      };
    };
  let (before, from) = List.split_n(pre, restart(0, 0, pre));
  let shape = shape_affix(Left, before, shape);
  /* Before the restart every tile in this run is closed. Only the
     indentation at its end still matters to a fresh-line prefix. */
  let rec line_start = ps =>
    switch (ps) {
    | [] => false
    | [p, ...rest] =>
      Piece.is_linebreak(p)
      || (Piece.is_space(p) || Piece.is_grout(p))
      && line_start(rest)
    };
  let fresh = line_start(List.rev(before));
  let remolded = remold_level(~shape, ~fresh, ~owed, from @ seg, s);
  List.drop(remolded, List.length(from));
};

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
      strip_grout(trim);
    } else {
      let (wss, gs) as merged = merge(trim);
      switch (gs) {
      | [] => add_grout(l, merged)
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

let rec regrout = (bounds, seg) => regrout_with(bounds, seg)
and inner_regrout = children =>
  List.map(~f=regrout(Nib.Shape.(concave(), concave())), children)
and regrout_with = (~skip_clean=?, (l, r), seg) => {
  let (trim, r, tl) = regrout_affix(~skip_clean?, Direction.Right, seg, r);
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
              let children = inner_regrout(t.children);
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

/* In bottom-up completion, every child is clean. */
let regrout_top = regrout_with(~skip_clean=_ => true);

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
   ~ancestor bounds it, as for ancestor-level siblings */
let stale_affix_ids =
    (~ancestor: option((Id.t, Nib.Shape.t))=?, d: Direction.t, affix: t)
    : Id.Set.t => {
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
    switch (d, ancestor) {
    | (Direction.Left, _) => (true, conc)
    | (Right, Some((_, s))) => (true, s)
    | (Right, None) => (false, conc)
    };
  let rec go = (acc, bound, checking, gs, prev, ps: list(Piece.t)) =>
    switch (ps) {
    | [] =>
      switch (d, ancestor) {
      | (Left, None) => acc /* caret-side run: the window handles it */
      | (Left, Some((id, s))) =>
        close(acc, bound, checking, gs, prev, ~l=s, ~next=Some(id))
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
  /* A missing hole at the very edge may have no other solid to flag. */
  let prev = d == Right ? Option.map(ancestor, ~f=fst) : None;
  go(Id.Set.empty, bound0, checking0, [], prev, affix);
};

let split_by_matching = (id: Id.t): (t => Aba.t(t, Tile.t)) =>
  Aba.split(
    fun
    | Piece.Tile(t) when Id.equal(t.id, id) => Either.Second(t)
    | p => Either.First(p),
  );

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

/* `seg` with the molds of its place, where `was` is the code before it was
   edited, which had them. Tiles are molded from left to right, each by the form
   and sort of those before it. So at each level the first that is not as it was
   is found, and what follows is remolded; and so is each child, of which
   nothing before is known if it stood elsewhere, or had another sort. Two molds
   depend on what comes after: a tuple's label is one by the `=` that is the
   next tile (remold_operand), and a form split by the caret or a selection is
   what all its delimiters make it. So one of these before that place is
   remolded too. `settled` are pieces in `seg` that are new, but whose children
   have the molds of their place already, as those of pasted code. */
let settle = (~was: t, ~settled: t=[], seg: t, s: Sort.t): t => {
  /* The children there were, by what delimiter they followed */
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
                child_contexts(t),
                ~f=((key, (child, _, _) as data)) => {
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
            List.iter(child_contexts(t), ~f=((key, data)) =>
              Hashtbl.set(table, ~key, ~data)
            )
          | Grout(_)
          | Secondary(_)
          | Projector(_) => (),
      );
      add(was);
      table;
    });
  /* What has no part in the molding of others. A line break and a comment have
     one: a mid-form keyword's prefix is a name where it starts its line
     (fresh_line_prefixes). */
  let is_gap = (p: Piece.t) => Piece.is_grout(p) || Piece.is_space(p);
  let molds_alike = (p: Piece.t, q: Piece.t) =>
    switch (p, q) {
    | (Tile(t), Tile(u)) =>
      phys_equal(t, u)
      || Id.equal(t.id, u.id)
      && List.equal(Int.equal, t.shards, u.shards)
      && (phys_equal(t.form, u.form) || Poly.equal(t.form, u.form))
      && Sort.equal(t.sort, u.sort)
    | (Secondary(_), Secondary(_)) =>
      Bool.equal(Piece.is_linebreak(p), Piece.is_linebreak(q))
    | (Projector(_), Projector(_)) => true
    | (Tile(_) | Projector(_) | Grout(_) | Secondary(_), _) => false
    };
  /* `pre`, reversed, without the token at its end that can be a label, and
     that token with what follows it, if there is one. Its `=` can be on a later
     line, so this looks past all that remold_operand does, and not only gaps. */
  let split_label = (pre: t): option((t, t)) =>
    switch (
      List.split_while(pre, ~f=p =>
        Piece.is_grout(p) || Piece.is_secondary(p)
      )
    ) {
    | (gaps, [Tile(t) as p, ...pre]) when can_be_label(t) =>
      Some((pre, [p, ...List.rev(gaps)]))
    | (_, [Tile(_) | Projector(_) | Grout(_) | Secondary(_), ..._] | []) =>
      None
    };
  /* The same from the first form that is unfinished in `pre` and has other
     delimiters after it than it had: with its `in` gone, a `let` can be a
     member, and with its `=` gone, a `;` in its name ends that name. */
  let split_changed_form = (pre: t, before: t, seg: t): option((t, t)) => {
    let shards_by_id = (ps: t) =>
      List.fold(ps, ~init=Id.Map.empty, ~f=(found, p: Piece.t) =>
        switch (p) {
        | Tile(t) when !Tile.is_complete(t) =>
          Id.Map.update(found, t.id, ~f=shards =>
            Option.value(shards, ~default=[]) @ t.shards
          )
        | Tile(_)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => found
        }
      );
    let had = lazy(shards_by_id(before));
    let has = lazy(shards_by_id(seg));
    let changed = (p: Piece.t) =>
      switch (p) {
      | Tile(t) =>
        !Tile.is_complete(t)
        && !
             Option.equal(
               List.equal(Int.equal),
               Id.Map.find(Lazy.force(had), t.id),
               Id.Map.find(Lazy.force(has), t.id),
             )
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false
      };
    switch (List.split_while(List.rev(pre), ~f=p => !changed(p))) {
    | (_, []) => None
    | (pre, stale) => Some((List.rev(pre), stale))
    };
  };
  /* What of `pre` to mold again because of what now comes after it */
  let split_stale = (pre: t, before: t, seg: t): option((t, t)) =>
    Option.first_some(
      split_changed_form(pre, before, seg),
      split_label(pre),
    );
  let rec go =
          (
            ~owed,
            ~was: option((t, Sort.t, list(Token.t))),
            seg: t,
            s: Sort.t,
          )
          : t =>
    switch (was) {
    | Some((before, sort, expected))
        when
          phys_equal(before, seg)
          && Sort.equal(sort, s)
          && List.equal(String.equal, owed, expected) => seg
    | Some((before, sort, expected))
        when Sort.equal(sort, s) && List.equal(String.equal, owed, expected) =>
      settle_from(~owed, [], List.filter(before, ~f=p => !is_gap(p)), seg, s)
    | Some(_)
    | None => settle_from(~owed, [], [], seg, s)
    }
  /* `pre` is what stands before, reversed, molded as it was */
  and settle_from = (~owed, pre: t, before: t, seg: t, s: Sort.t): t =>
    switch (seg, before) {
    | ([], []) => List.rev(pre)
    | ([], [_, ..._]) =>
      /* The `=` after a label can be what is gone. */
      switch (split_stale(pre, before, [])) {
      | None => List.rev(pre)
      | Some((pre, stale)) =>
        let pre = List.rev(pre);
        pre @ remold_after(~owed, pre, stale, s);
      }
    | ([p, ...tl], _) when is_gap(p) =>
      settle_from(~owed, [p, ...pre], before, tl, s)
    | ([p, ...tl], [q, ...before]) when molds_alike(p, q) =>
      let p =
        switch (p, q) {
        | (Tile(t), Tile(u)) when !phys_equal(t, u) =>
          let children =
            List.map2_exn(
              child_contexts(t),
              child_contexts(u),
              ~f=((_, (child, s, owed)), (_, was)) =>
              go(~owed, ~was=Some(was), child, s)
            );
          Piece.Tile({
            ...t,
            children,
          });
        | (Tile(_) | Projector(_) | Grout(_) | Secondary(_), _) => p
        };
      settle_from(~owed, [p, ...pre], before, tl, s);
    | ([_, ..._], _) =>
      let inside = (p: Piece.t) =>
        switch (p) {
        | Tile({ children: [_, ..._], _ } as t) =>
          let children =
            List.map(child_contexts(t), ~f=((key, (child, s, owed))) =>
              go(~owed, ~was=Hashtbl.find(Lazy.force(known), key), child, s)
            );
          Piece.Tile({
            ...t,
            children,
          });
        | Tile(_)
        | Projector(_)
        | Grout(_)
        | Secondary(_) => p
        };
      let (pre, stale) =
        split_stale(pre, before, seg) |> Option.value(~default=(pre, []));
      let pre = List.rev(pre);
      pre @ remold_after(~owed, pre, stale @ List.map(seg, ~f=inside), s);
    };
  go(~owed=[], ~was=Some((was, s, [])), seg, s);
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
let presplit_orphans = (seg: t): t => {
  let has_multishard_orphan =
    List.exists(
      seg,
      ~f=
        fun
        | Piece.Tile(t) => !Tile.is_complete(t) && List.length(t.shards) > 1
        | Grout(_)
        | Secondary(_)
        | Projector(_) => false,
    );
  if (!has_multishard_orphan) {
    seg;
  } else {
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
  };
};

/* A delimiter whose form has lost its first token, and which is a form by
 * itself where it stands (the `=` of a label, the `->` in a type, `>`), is that
 * again, as reading the text anew makes it: the `=` that a `let` took is a
 * label's once the word is `letter`. Should the word be a `let` again, `rescan`
 * finds the `=` by its text. `opened` has the forms around that have their
 * first token, and `sort` is that of the place. The molds are to be right. */
let set_free = (~before: t=[], ~opened: list(Id.t), seg: t, sort: Sort.t): t => {
  let is_lost = (opened, t: Tile.t) =>
    !Tile.has_end(Left, t) && !List.mem(opened, t.id, ~equal=Id.equal);
  let freed = ref(false);
  let next_sort = (sort, t: Tile.t) =>
    /* A dot takes just one label (remold_label_uni). Keep the surrounding
       sort across both, so the = after T.a can stand alone when module
       becomes modules. */
    if (is_unmolded(t)) {
      sort;
    } else {
      let right = snd(Tile.nibs(t)).sort;
      Sort.equal(right, Label) ? sort : right;
    };
  let rec go = (opened, sort, acc: t, seg: t): t =>
    switch (seg) {
    | [] => List.rev(acc)
    | [Tile(t), ...tl] when is_lost(opened, t) =>
      let token = Tile.token(t, Tile.l_shard(t));
      /* A member whose binding follows a deleted keyword still owns
         its = for completion. A name typed through that keyword
         (`letter`), or a keyword with no binding before the =, leaves
         an ordinary label instead. */
      let member =
        Sort.equal(t.sort, Mod)
        && List.exists(acc, ~f=p =>
             !Piece.is_secondary(p) && !Piece.is_grout(p)
           )
        && !
             Option.exists(
               List.last(before) |> Option.bind(_, ~f=Piece.token_of),
               ~f=word =>
               String.is_prefix(word, ~prefix=Tile.token(t, 0))
             );
      if (!member && Form.is_compound([token], sort)) {
        freed := true;
        let (form, own_sort) = Form.classify_label(sort, [token]);
        let free: Tile.t = {
          id: Id.mk(),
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
  let has_lost =
    List.exists(
      seg,
      ~f=
        fun
        | Piece.Tile(t) => is_lost(opened, t)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => false,
    );
  if (has_lost) {
    let seg' = go(opened, sort, [], seg);
    freed^ ? seg' : seg;
  } else {
    seg;
  };
};

/* For who completes the program: a form that lost its first token, and has a
 * later one that is nothing by itself, takes back what `set_free` took from
 * between: with the `in`, the `=` in `le x = 1 in x` is a `let`'s. */
let take_back = (~sort, seg: t): t => {
  /* A split opener may also leave two pieces of the very same tile,
     as when wrapping only the let in let x = 1 in x. They already
     have their id. Complete them together, just like a reclaimed =. */
  let incomplete = incomplete_tiles(seg);
  let owes = (t: Tile.t) =>
    Tile.l_shard(t) > 1
    && !
         List.exists(incomplete, ~f=(earlier: Tile.t) =>
           Id.equal(earlier.id, t.id)
           && Tile.l_shard(earlier) < Tile.l_shard(t)
         );
  let owed_by = (t: Tile.t): Tile.t => {
    ...t,
    shards: [Tile.l_shard(t) - 1],
    children: [],
  };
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
            ) => (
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
  if (List.contains_dup(incomplete, ~compare=(a: Tile.t, b: Tile.t) =>
        Id.compare(a.id, b.id)
      )) {
    reassemble(seg') |> remold(_, sort);
  } else {
    taken ? reassemble(seg') : seg;
  };
};

let rescan = (seg: t): t => {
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
    /* A later shard of a form ends the wait of what is inside: with the `else`
     * the `if`'s, the `end` in `if 1 of_alfa_exp a else a end` is not the
     * derivation's, or the two would cross. */
    let pass = (t: Tile.t, waiting) => {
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
    /* Only a match can change a piece. Comparing the two whole segments
       here would visit even the children of every complete tile. */
    let rec go = (waiting, acc: t, rest: t, changed) =>
      switch (rest) {
      | [] => changed ? List.rev(acc) : seg
      | [(Secondary(_) | Grout(_) | Projector(_)) as p, ...tl] =>
        go(waiting, [p, ...acc], tl, changed)
      | [Tile(t) as p, ...tl] =>
        switch (match_(waiting, t, tl)) {
        | Some(u) when !Poly.equal(t, u) =>
          go(pass(u, waiting), [Tile(u), ...acc], tl, true)
        | Some(_)
        | None => go(pass(t, waiting), [p, ...acc], tl, changed)
        }
      };
    go([], [], seg, false);
  };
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

let root_id_opt = (seg: t): option(Id.t) =>
  switch (root_id(skel(seg), seg)) {
  | id => Some(id)
  | exception Skel.Nonconvex_segment => None
  };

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
  /* Assign new ids for every piece in segment, one new id for each old one:
     pieces that shared an id (the shards of an unfinished form, a projector
     and its syntax) still do. Also returns the renaming. */
  let replace = (seg: t): (t, Id.Map.t(Id.t)) => {
    let renaming = ref(Id.Map.empty);
    let fresh = id =>
      switch (Id.Map.find(renaming^, id)) {
      | Some(id) => id
      | None =>
        let new_id = Id.mk();
        renaming := Id.Map.set(renaming^, ~key=id, ~data=new_id);
        new_id;
      };
    let rec segment = (seg: t): t => List.map(~f=piece, seg)
    and piece = (p: Piece.t): Piece.t =>
      switch (p) {
      | Tile(t) =>
        Tile({
          ...t,
          children: List.map(~f=segment, t.children),
          id: fresh(t.id),
        })
      | Grout(grout) =>
        Grout({
          ...grout,
          id: fresh(grout.id),
        })
      | Secondary(w) =>
        Secondary({
          ...w,
          id: fresh(w.id),
        })
      | Projector(p) =>
        Projector({
          ...p,
          syntax: piece(p.syntax),
          id: fresh(p.id),
        })
      };
    let seg = segment(seg);
    (seg, renaming^);
  };

  /* Unlike Segment.ids, descend into a projector's syntax too. */
  let rec collect = (acc, seg: t) =>
    List.fold(seg, ~init=acc, ~f=collect_piece)
  and collect_piece = (acc, p: Piece.t) => {
    let acc = [Piece.id(p), ...acc];
    switch (p) {
    | Tile(t) => List.fold(t.children, ~init=acc, ~f=collect)
    | Grout(_)
    | Secondary(_) => acc
    | Projector(p) => collect_piece(acc, p.syntax)
    };
  };
  let all = seg => List.rev(collect([], seg));
  let all_piece = p => all([p]);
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
    && (
      switch (t.shards) {
      | [] => false
      | [_, ..._] => Tile.has_end(Right, t)
      }
    )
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
  if (phys_equal(old, neu)) {
    (old, Id.Set.empty);
  } else {
    /* Fast path when old and neu carry the same piece ids in order
       (every settle and remold pass): restore identical pieces in one
       lockstep scan without hashing the segment. Fall back to the id
       table if pieces were added, removed, or reordered. */
    let fallback = () => {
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
    let rec lockstep = (acc, dirty, os, ns) =>
      if (phys_equal(os, ns)) {
        Id.Set.is_empty(dirty)
          ? (old, Id.Set.empty) : (List.rev_append(acc, os), dirty);
      } else {
        switch (os, ns) {
        | ([], []) =>
          Id.Set.is_empty(dirty)
            ? (old, Id.Set.empty) : (List.rev(acc), dirty)
        | ([o, ...os], [n, ...ns]) when Piece.identical(o, n) =>
          lockstep([o, ...acc], dirty, os, ns)
        | ([o, ...os], [n, ...ns])
            when Id.equal(Piece.id(o), Piece.id(n)) =>
          lockstep([n, ...acc], Id.Set.add(dirty, Piece.id(n)), os, ns)
        | ([_, ..._], [_, ..._])
        | ([], [_, ..._])
        | ([_, ..._], []) => fallback()
        };
      };
    lockstep([], Id.Set.empty, old, neu);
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
