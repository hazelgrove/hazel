open Util;
open OptUtil.Syntax;
open Poly;
include ZipperBase;

let init: unit => t = () => {
  selection: Selection.mk([]),
  relatives: {
    siblings: ([], [Grout(Grout.mk(Convex))]),
    ancestors: [],
  },
  caret: Outer,
  refractors: Refractor.init,
};

let zip = (z: t): Segment.t =>
  Relatives.zip(~sel=z.selection.content, z.relatives);

let unzip = (~direction: Direction.t=Right, seg: Segment.t): t => {
  selection: Selection.mk([]),
  relatives: {
    siblings:
      switch (direction) {
      | Right => (seg, [])
      | Left => ([], seg)
      },
    ancestors: [],
  },
  caret: Outer,
  refractors: Refractor.init,
};

/* caret-to-start via a single structural rebuild: preserves refractors and
   avoids Move.to_start's slow per-token walk (too slow for many editors). */
let caret_to_start = (z: t): t => {
  ...unzip(~direction=Left, zip(z)),
  refractors: z.refractors,
};

/* During completion and regrouting a protected operand hole must count
   as an operand in its own right. Keep its id through the substitution. */
let hole_markers = (~protect, ~added=?, ()) => {
  let holes = ref(Id.Map.empty);
  let mark = (p: Piece.t) =>
    switch (p) {
    | Grout({ shape: Convex, id, _ }) when protect(id) =>
      holes := Id.Map.set(holes^, ~key=id, ~data=p);
      Piece.Tile({
        id,
        form: Tok(Token.implicit_hole_marker),
        sort: Exp,
        shards: [0],
        children: [],
      });
    | Grout(_)
    | Tile(_)
    | Secondary(_)
    | Projector(_) => p
    };
  let restore = z =>
    Option.is_none(added) && Id.Map.is_empty(holes^)
      ? z
      : MapPiece.go(
          p =>
            switch (p) {
            | Tile({ id, form: Tok(marker), _ })
                when marker == Token.implicit_hole_marker =>
              switch (Id.Map.find(holes^, id)) {
              | Some(hole) => [hole]
              | None =>
                Option.exists(added, ~f=f => f(id))
                  ? [Piece.Grout(Grout.mk(~id, Convex))] : [p]
              }
            | Grout(_)
            | Tile(_)
            | Secondary(_)
            | Projector(_) => [p]
            },
          z,
        );
  (mark, restore);
};

let has_manual = (z: t, id) =>
  List.Assoc.mem(
    z.refractors.manuals,
    id,
    ~equal=(a, b) => {
      TypingWork.add(1);
      Id.equal(a, b);
    },
  );

/* The i in "let x = ^^probe() in x" briefly occupies the same operand
   position as the hole. Leave a missing operator between them until the
   rest of the delimiter arrives. */
let keep_probed_holes = (f, z: t) =>
  if (List.is_empty(z.refractors.manuals)) {
    f(z);
  } else {
    let (mark, restore) = hole_markers(~protect=has_manual(z), ());
    MapPiece.go(p => [mark(p)], z) |> f |> restore;
  };

let regrout = (~grout_id=?, d: Direction.t, z: t): t => {
  assert(Selection.is_empty(z.selection));
  keep_probed_holes(
    (z: t) =>
      {
        ...z,
        relatives: Relatives.regrout(~grout_id?, d, z.relatives),
      },
    z,
  );
};

let remold = (z: t, ~root): t => {
  assert(Selection.is_empty(z.selection));
  {
    ...z,
    relatives: Relatives.remold(z.relatives, root),
  };
};

let remold_regrout = (d: Direction.t, z: t, ~root): t =>
  z |> remold(~root) |> regrout(d);

/* A hole between the caret and the token that it is inside goes before it. */
let keep_inside = (z: t): t =>
  switch (z.caret, z.relatives.siblings) {
  | (Inner(_), (l, [Grout(_) as hole, ...r])) =>
    update_siblings(_ => (l @ [hole], r), z)
  | (Inner(_) | Outer, _) => z
  };

/* Finish an edit or a reassociation. Either can displace a delimiter,
 * and its new mold decides whether it can stand on its own. */
let settle = (~grout_id=?, ~was, ~settled=[], ~root, ~d: Direction.t, z: t): t => {
  let relatives = Relatives.settle(~was, ~settled, ~root, z.relatives);
  /* What can stand where the delimiter is, the molds say. */
  let relatives =
    switch (Relatives.set_free(~root, relatives)) {
    | None => relatives
    | Some(freed) =>
      Relatives.settle(~was=Relatives.zip(relatives), ~root, freed)
    };
  {
    ...z,
    relatives,
  }
  |> regrout(~grout_id?, Direction.toggle(d))
  |> keep_inside;
};

/* Rescan ancestor-level siblings: converts standalone monotiles that
 * match a parent ancestor's missing shards, giving them the parent's
 * ID, then absorbs them into the parent via reassemble_parent-style
 * logic. This handles delimiters (e.g. =) re-inserted via paste with
 * fresh IDs that don't match their ancestor tile. */
let rescan_parent_shards = (relatives: Relatives.t): Relatives.t => {
  /* Convert the monotiles of `sibs`, which stand inside `target`, that match
   * the shards it is missing there, by the same rules as beside the caret:
   * Segment.rescan, between the delimiters of `target`. Then absorb them into
   * it (Relatives.absorb). Returns the updated (target, sibs) or None if no
   * conversion happened. */
  let try_absorb =
      (sibs: Siblings.t, target: Ancestor.t)
      : option((Ancestor.t, Siblings.t)) =>
    switch (Ancestor.missing_middle_shards(target)) {
    | [] => None
    | [_, ..._] =>
      let delimiter = i =>
        Tile.split_shards(target.id, target.form, target.sort, [i])
        |> List.map(~f=Tile.to_piece);
      let (l, r) = sibs;
      let rescanned =
        Segment.rescan(
          delimiter(List.last_exn(fst(target.shards)))
          @ l
          @ r
          @ delimiter(List.hd_exn(snd(target.shards))),
        )
        |> List.tl_exn
        |> List.drop_last_exn
        |> ListUtil.split_n(List.length(l));
      rescanned == sibs ? None : Relatives.absorb(target, rescanned);
    };

  /* Walk ancestor chain: try to absorb converted shards from what stands
   * inside each ancestor into it, outermost first. */
  let rec go =
          (sibs: Siblings.t, ancestors: Ancestors.t)
          : option((Siblings.t, Ancestors.t)) =>
    switch (ancestors) {
    | [] => None
    | [(a, a_sibs), ...rest] =>
      let outer = go(a_sibs, rest);
      switch (try_absorb(sibs, a)) {
      | None =>
        Option.map(outer, ~f=((a_sibs, rest)) =>
          (sibs, [(a, a_sibs), ...rest])
        )
      | Some((a, sibs)) =>
        let (a_sibs, rest) = Option.value(outer, ~default=(a_sibs, rest));
        Some((sibs, [(a, a_sibs), ...rest]));
      };
    };
  switch (go(relatives.siblings, relatives.ancestors)) {
  | None => relatives
  | Some((siblings, ancestors)) => {
      siblings,
      ancestors,
    }
  };
};

let next_of = (a: Ancestor.t): Token.t =>
  List.nth_exn(Ancestor.label(a), List.hd_exn(snd(a.shards)));
/* The delimiter after the caret of the innermost form around it. */
let next_delimiter = (z: t): option(Token.t) =>
  Option.map(List.hd(z.relatives.ancestors), ~f=((a, _)) => next_of(a));

/* A nearer delimiter displaces the one the form had. Release it as
   the same kind of standalone token, then rescan. Each released closer
   may displace the next one out, as in f((a| b)) followed by ')'. */
let reopen_pair = (z: t): Relatives.t => {
  let rs = z.relatives;
  let rec release = (t: Tile.t, rs: Relatives.t): Relatives.t =>
    switch (rs.ancestors) {
    | [(a, outside), ...ancestors]
        when Tile.effective_label(t) == [next_of(a)] =>
      let (left, right) = Ancestor.disassemble(a);
      let right = [
        Piece.Tile({
          ...t,
          id: Id.mk(),
        }),
        ...List.tl_exn(right),
      ];
      let siblings = Siblings.concat([rs.siblings, (left, right), outside]);
      List.is_empty(List.tl_exn(snd(a.shards)))
        ? release(
            t,
            {
              siblings,
              ancestors,
            },
          )
        : {
          siblings,
          ancestors,
        };
    | _ => rs
    };
  switch (rs.ancestors) {
  | [] => rs
  | [(a, _), ..._] =>
    let tok = next_of(a);
    let matches = (
      fun
      | Piece.Tile(t) => Tile.effective_label(t) == [tok]
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false
    );
    let (l, r) = rs.siblings;
    switch (
      switch (z.caret, r) {
      | (Inner(_), [p, ..._]) when matches(p) => Some(p)
      | _ => List.find(l, ~f=matches)
      }
    ) {
    | Some(Tile(t))
        when List.is_empty(Siblings.local_missing_shards(rs.siblings)) =>
      release(t, rs)
    | _ => rs
    };
  };
};

/* Give each token beside the caret that a form there or around it waits for to
 * that form (the `->` that a `fun` lacks), and put together what belongs
 * together. Only after an edit, not as the caret moves. */
let rescan = (z: t): t => {
  let z = {
    ...z,
    relatives: reopen_pair(z),
  };
  let siblings =
    Siblings.rescan(z.relatives.siblings)
    |> Option.value(~default=z.relatives.siblings);
  {
    ...z,
    relatives:
      Relatives.reassemble({
        ...z.relatives,
        siblings,
      })
      |> rescan_parent_shards,
  };
};

/* What it shows is not in the code. */
let clear_buffer = (z: t): t =>
  switch (z.selection.mode) {
  | Buffer(mode) => {
      ...z,
      /* Parsed suggestions start at an outer caret. An offset in
         the discarded text cannot refer to the next real token. */
      caret: mode == Parsed ? Outer : z.caret,
      selection: Selection.empty,
    }
  | Normal => z
  };

let clear_unparsed_buffer = (z: t) =>
  switch (z.selection.mode) {
  | Buffer(Unparsed) => {
      ...z,
      selection: Selection.empty,
    }
  | Buffer(Parsed)
  | Normal => z
  };

/* Put a segment on one side of the caret. An inner offset belongs
   to the token on the right. Inserting on the left (e.g. expanding
   a livelit before a comment) does not select the inserted pieces. */
let put_segment = (~reassemble=true, side, seg, z: t): t => {
  let relatives = Relatives.prepend(side, seg, z.relatives);
  {
    ...z,
    selection: Selection.empty,
    relatives: reassemble ? Relatives.reassemble(relatives) : relatives,
  };
};

let unselect = (~erase_buffer=false, z: t): t => {
  /* NOTE(andrew): Erase buffer flag only applies to unparsed buffer,
   * that is, the buffer style that just contains a single flat token.
   * Erasing a buffer that contains arbitrary tiles would be more complex
   * as we can't just empty the selection without regrouting */
  let z = erase_buffer ? clear_unparsed_buffer(z) : z;
  put_segment(z.selection.focus, z.selection.content, z);
};

/* What Form.Expansion.typed asks about the place of the caret: the same as
   Segment.settle about the places in a form that it reads again. */
let place = (z: t, ~root): Form.Expansion.place => {
  let after_open_case = ((before, _): Siblings.t) =>
    List.exists(before, ~f=Segment.is_open_case);
  {
    local: Relatives.sort(~root, z.relatives),
    parent: Ancestors.sort(root, z.relatives.ancestors),
    in_case:
      lazy(
        after_open_case(z.relatives.siblings)
        || List.exists(z.relatives.ancestors, ~f=((a, siblings)) =>
             Form.has_label_of(a.form, Case) || after_open_case(siblings)
           )
      ),
  };
};

/* Typed tokens and the parts of tokens left by a selection have the
   same expansions. Rescan assigns their missing partners at the seam. */
let typed_piece = (~id, t: Token.t, z: t, ~root): Piece.t => {
  /* Extending a single name or number reads the growing token again. */
  TypingWork.add(String.length(t));
  if (Token.is_secondary(t)) {
    Piece.mk_secondary(id, t);
  } else {
    let (sort, label, delim_d) = Form.Expansion.typed(place(z, ~root), t);
    let (form, sort) = Form.classify_label(sort, label);
    let shard =
      Tile.split_shards(id, form, sort, List.mapi(~f=(i, _) => i, label))
      |> (Direction.equal(delim_d, Right) ? List.last_exn : List.hd_exn);
    Tile(shard);
  };
};

let destroy_selection = (z: t): t =>
  unselect({
    ...z,
    selection: Selection.empty,
  });

/* A copy of z with a fresh id for every piece, for content that will live
   alongside the original (ids must be unique across a slide's editors).
   The caret moves to the start; manual probes follow their pieces' new ids,
   and the derived refractor state is reset to be recomputed. A selection
   buffer is copied as content: see Editor.Model.refresh_ids. */
let refresh_ids = (z: t): t => {
  let (seg, fresh) = Segment.IDs.replace(zip(z));
  let manuals =
    List.filter_map(z.refractors.manuals, ~f=((id, entry)) =>
      Id.Map.find(fresh, id) |> Option.map(~f=id => (id, entry))
    );
  {
    ...unzip(~direction=Left, seg),
    refractors:
      Refractor.for_serialization({
        ...z.refractors,
        manuals,
      }),
  };
};

/* Inner offsets of a char selection's boundaries, in the frame of the first
 * and last selected pieces; `None` means that side reaches the piece's outer
 * boundary. smart_rounded reads as Outer: the anchor is displayed at its
 * piece's edge, so the intent is "whole starting token". */
let char_selection_offsets = (z: t): (option(int), option(int)) => {
  let inner = (c: CaretBase.t): option(int) =>
    switch (c) {
    | CaretBase.Inner(n) => Some(n)
    | CaretBase.Outer => None
    };
  let anchor: CaretBase.t =
    z.selection.smart_rounded ? Outer : z.selection.anchor_caret;
  switch (z.selection.focus) {
  | Right => (inner(anchor), inner(z.caret))
  | Left => (inner(z.caret), inner(anchor))
  };
};

/* Whether the selection has at least one boundary strictly inside a piece,
 * i.e. `selection.content` holds more than what is actually selected. */
let has_char_selection = (z: t): bool =>
  !Selection.is_empty(z.selection)
  && (
    switch (char_selection_offsets(z)) {
    | (None, None) => false
    | (Some(_), _)
    | (_, Some(_)) => true
    }
  );

/* An inner boundary is in the first or last token, even when selection
   has put its form back together. Expose just the ends that are cut. */
let selected_pieces = (z: t) => {
  let (left, right) = char_selection_offsets(z);
  let content =
    switch (left, z.selection.content) {
    | (Some(_), [p, ...rest]) => Piece.disassemble(p) @ rest
    | (None, content)
    | (Some(_), [] as content) => content
    };
  let content =
    switch (right, ListUtil.split_last_opt(content)) {
    | (Some(_), Some((rest, p))) => rest @ Piece.disassemble(p)
    | (None, _)
    | (Some(_), None) => content
    };
  (left, content, right);
};

/* Splitting a string/comment literal would strand its delimiters, so those
 * boundary tokens are kept whole; everything else splits on the offset. */
let splittable_token = (p: Piece.t): option(Token.t) =>
  switch (Piece.token_of(p)) {
  | Some(tok) when !Token.is_string_or_comment(tok) => Some(tok)
  | _ => None
  };

/* `1e-5` is one token when complete, but is edited as its parts `1e`, `-` and
 * `5` (see Token.join_exponent): split_parts, edit, join_exponents. */

/* [p] as its token's parts, the first of them keeping the id */
let parts_of_piece = (p: Piece.t): Segment.t =>
  switch (p) {
  | Tile({ shards: [0], _ } as t) when Tile.arity(t) == 1 =>
    switch (Token.parts(List.hd_exn(Tile.label(t)))) {
    | []
    | [_] => [p]
    | parts =>
      List.mapi(
        parts,
        ~f=(i, tok) => {
          let (form, sort) = Form.classify_label(t.sort, [tok]);
          Piece.Tile({
            ...t,
            id: i == 0 ? t.id : Id.mk(),
            form,
            sort,
          });
        },
      )
    }
  | Tile(_)
  | Grout(_)
  | Projector(_)
  | Secondary(_) => [p]
  };

/* Split the [d]-neighbor into its parts. The caret stays at the same
 * character, so from inside the token (always the right neighbor) it can end
 * up between two parts. Callers remold. */
let split_parts = (d: Direction.t, z: t): t => {
  let (l, r) = z.relatives.siblings;
  let put = (caret, siblings) => {
    ...update_siblings(_ => siblings, z),
    caret,
  };
  /* [n] characters of [parts] are left of the caret */
  let rec split_at = (l, n, parts) =>
    switch (parts) {
    | [p, ...rest] when n > 0 =>
      let len =
        Option.value_map(Piece.token_of(p), ~default=0, ~f=Token.length);
      n >= len
        ? split_at(l @ [p], n - len, rest)
        : (l, CaretBase.Inner(n - 1), parts);
    | [_, ..._]
    | [] => (l, Outer, parts)
    };
  switch (d, ListUtil.split_last_opt(l), r) {
  | (Left, Some((_, p)), _)
  | (Right, _, [p, ..._]) when List.length(parts_of_piece(p)) == 1 => z
  | (Left, Some((l, p)), _) => put(z.caret, (l @ parts_of_piece(p), r))
  | (Right, _, [p, ...r]) =>
    let n =
      switch (z.caret) {
      | Outer => 0
      | Inner(i) => i + 1
      };
    let (l, caret, parts) = split_at(l, n, parts_of_piece(p));
    put(caret, (l, parts @ r));
  | (Left, None, _)
  | (Right, _, []) => z
  };
};

/* The one tile for `1e`, `-` and `5`, keeping the first one's id */
let join_exponent = (m: Piece.t, minus: Piece.t, e: Piece.t): option(Piece.t) =>
  switch (m, minus, e) {
  | (Tile(t), Tile(_), Tile(_))
      when Option.exists(Piece.token_of(minus), ~f=String.equal("-")) =>
    let* m = Piece.token_of(m);
    let* e = Piece.token_of(e);
    let+ tok = Token.join_exponent(m, e);
    let (form, sort) = Form.classify_label(t.sort, [tok]);
    Piece.Tile({
      ...t,
      form,
      sort,
    });
  /* Only a tile can hold a part of a number, so a piece of any other kind,
   * also one added later, has nothing to join */
  | _ => None
  };

/* Physically the same segment if there is nothing to join */
let join_exponents_of_segment = (seg: Segment.t): Segment.t => {
  let rec go = (before, rest) =>
    switch (rest) {
    | [m, minus, e, ...after] =>
      switch (join_exponent(m, minus, e)) {
      | Some(p) => go([p, ...before], after)
      | None => go([m, ...before], [minus, e, ...after])
      }
    | [_, _]
    | [_]
    | [] => List.rev_append(before, rest)
    };
  let joined = go([], seg);
  List.length(joined) == List.length(seg) ? seg : joined;
};

/* Make one token of each negative exponent among the caret's siblings. With
 * [across] false, not of one the caret is inside: something is about to be
 * put there. */
let join_exponents = (~across=true, z: t): t => {
  let (l, r) = z.relatives.siblings;
  let (l', r') = (
    join_exponents_of_segment(l),
    join_exponents_of_segment(r),
  );
  let put = (caret, siblings) => {
    ...update_siblings(_ => siblings, z),
    caret,
  };
  let length = p =>
    Option.value_map(Piece.token_of(p), ~default=0, ~f=Token.length);
  /* The joined token, the characters of it left of the caret's right
   * neighbor, and what surrounds it */
  let around_caret =
    switch (List.rev(l'), r') {
    | _ when !across => None
    | ([m, ...l], [minus, e, ...r])
        when Option.is_some(join_exponent(m, minus, e)) =>
      let+ p = join_exponent(m, minus, e);
      (p, length(m), l, r);
    | ([minus, m, ...l], [e, ...r]) =>
      let+ p = join_exponent(m, minus, e);
      (p, length(m) + 1, l, r);
    | _ => None /* fewer than three pieces around the caret */
    };
  switch (around_caret) {
  | Some((p, n, l, r)) =>
    let i =
      switch (z.caret) {
      | Outer => n - 1
      | Inner(i) => n + i
      };
    put(Inner(i), (List.rev(l), [p, ...r]));
  | None when phys_equal(l, l') && phys_equal(r, r') => z
  | None => put(z.caret, (l', r'))
  };
};
/* (unselected head, selected pieces, unselected tail). Nothing is deleted or
 * placed — callers decide where the remainders go, unlike
 * normalize_char_selection, which drops the selection and rejoins them. A
 * piece of a negative exponent comes as its parts: callers join them.
 * Returns `([], content, [])` when nothing is partially selected. */
let split_char_selection = (z: t, ~root): (Segment.t, Segment.t, Segment.t) =>
  if (!has_char_selection(z)) {
    ([], z.selection.content, []);
  } else {
    let (left_offset, content, right_offset) = selected_pieces(z);
    /* What a token leaves can be several: the `..a` of `1...a` is `..` and `a`,
       and `1e-5` comes as its parts `1e`, `-`, `5`.
       A label in quotes that is cut stays as it is. */
    let seg = (tok: Token.t): Segment.t =>
      (String.contains(tok, '`') ? [tok] : Form.tokens_of_run(tok))
      |> List.map(~f=tok => typed_piece(~id=Id.mk(), tok, z, ~root));
    /* Offsets are token positions of the caret, one past the char they name */
    let cut = (tok: Token.t, n: int) =>
      Token.split_nth(tok, max(0, min(n, Token.length(tok))));
    switch (content) {
    | [] => ([], content, [])
    | [p] =>
      /* Both boundaries in one token: head and tail are separated by the
       * selection, so unlike deletion they never need rejoining. */
      switch (splittable_token(p)) {
      | None => ([], content, [])
      | Some(tok) =>
        let len = Token.length(tok);
        let lo = Option.value_map(left_offset, ~default=0, ~f=n => n + 1);
        let lo = max(0, min(lo, len));
        let hi = Option.value_map(right_offset, ~default=len, ~f=n => n + 1);
        let hi = max(lo, min(hi, len));
        let (head, rest) = cut(tok, lo);
        let (mid, tail) = cut(rest, hi - lo);
        (seg(head), seg(mid), seg(tail));
      }
    | [first, ...rest] =>
      let (middle, last) = ListUtil.split_last(rest);
      let (left_rem, first_sel) =
        switch (left_offset, splittable_token(first)) {
        | (Some(n), Some(tok)) =>
          let (head, sel) = cut(tok, n + 1);
          (seg(head), seg(sel));
        | _ => ([], [first])
        };
      let (last_sel, right_rem) =
        switch (right_offset, splittable_token(last)) {
        | (Some(n), Some(tok)) =>
          let (sel, tail) = cut(tok, n + 1);
          (seg(sel), seg(tail));
        | _ => ([last], [])
        };
      (left_rem, first_sel @ middle @ last_sel, right_rem);
    };
  };

/* Drop a char-level selection, keeping the unselected characters of its
 * boundary tokens. Leaves pieces of a negative exponent as they are cut. */
let drop_char_selection = (z: t, ~root): t =>
  if (!has_char_selection(z)) {
    z;
  } else {
    let (left_offset, content, right_offset) = selected_pieces(z);

    let outside = (edge, offset, keep) =>
      switch (Option.bind(edge, ~f=Piece.token_of), offset) {
      | (Some(tok), Some(n)) =>
        let rest = keep(Token.split_nth(tok, n + 1));
        String.is_empty(rest) ? None : Some(rest);
      | (None, _)
      | (Some(_), None) => None
      };
    let left_remainder = outside(List.hd(content), left_offset, fst);
    let right_remainder = outside(List.last(content), right_offset, snd);

    /* A string or comment cut by a selection boundary must stay closed:
     * add back each of its delimiters that falls inside the selection.
     * Within one piece, the opening delimiter is selected iff the
     * selection starts at the piece's edge, and likewise the closing one.
     * Across pieces, a first piece cut partway loses its closing
     * delimiter and a last piece cut partway loses its opening one. */
    let delims = (p: Piece.t): option((Token.t, Token.t)) =>
      switch (Piece.token_of(p)) {
      | Some(tok) when Token.is_string_or_comment(tok) =>
        Some(Token.delims(tok))
      | Some(_)
      | None => None
      };
    let with_opening = (opening, rem) =>
      Some(opening ++ Option.value(rem, ~default=""));
    let with_closing = (rem, closing) =>
      Some(Option.value(rem, ~default="") ++ closing);
    let (left_remainder, right_remainder) =
      switch (content) {
      | [] => (left_remainder, right_remainder)
      | [p] =>
        switch (delims(p)) {
        | None => (left_remainder, right_remainder)
        | Some((opening, closing)) => (
            Option.is_none(left_offset)
              ? with_opening(opening, left_remainder) : left_remainder,
            Option.is_none(right_offset)
              ? with_closing(right_remainder, closing) : right_remainder,
          )
        }
      | [first, ...rest] =>
        let (_, last) = ListUtil.split_last(rest);
        (
          switch (left_offset, delims(first)) {
          | (Some(_), Some((_, closing))) =>
            with_closing(left_remainder, closing)
          | (None, _)
          | (_, None) => left_remainder
          },
          switch (right_offset, delims(last)) {
          | (Some(_), Some((opening, _))) =>
            with_opening(opening, right_remainder)
          | (None, _)
          | (_, None) => right_remainder
          },
        );
      };

    let mk_remainder_piece = tok => typed_piece(~id=Id.mk(), tok, z, ~root);
    let left_str = Option.value(left_remainder, ~default="");
    let right_str = Option.value(right_remainder, ~default="");
    let is_single_piece = List.length(content) == 1;

    let (left, right, caret): (Segment.t, Segment.t, caret) =
      if (is_single_piece) {
        /* Single-piece: combine remainders into one token to avoid
         * creating two adjacent pieces that would need grout between them.
         * Caret is set to Inner at the seam position so callers (like
         * Insert.go) can insert at the correct spot within the token. */
        let combined = left_str ++ right_str;
        let seam_pos = Token.length(left_str);
        let combined_len = Token.length(combined);
        if (String.equal(combined, "")) {
          ([], [], Outer);
        } else if (seam_pos == 0) {
          (
            /* No left remainder: piece on right, caret before it */
            [],
            [mk_remainder_piece(combined)],
            Outer,
          );
        } else if (seam_pos >= combined_len) {
          (
            /* No right remainder: piece on left, caret after it */
            [mk_remainder_piece(combined)],
            [],
            Outer,
          );
        } else {
          (
            /* Seam in middle: piece on right, Inner caret at seam */
            [],
            [mk_remainder_piece(combined)],
            Inner(min(seam_pos - 1, combined_len - 2)),
          );
        };
      } else {
        /* Multi-piece: separate remainders. Callers (Destruct.go) run
         * merge_or_noop which will merge adjacent compatible tokens. */
        let left =
          Option.to_list(left_remainder) |> List.map(~f=mk_remainder_piece);
        /* The left fragment can open a form for the right one, as
           when deleting the x and first bar in casex ||. */
        let right =
          Option.to_list(right_remainder)
          |> List.map(~f=tok =>
               typed_piece(
                 ~id=Id.mk(),
                 tok,
                 {
                   ...z,
                   relatives: Relatives.prepend(Left, left, z.relatives),
                 },
                 ~root,
               )
             );
        (left, right, Outer);
      };
    {
      ...z,
      caret,
      selection: Selection.empty,
      relatives:
        z.relatives
        |> Relatives.prepend(Left, left)
        |> Relatives.prepend(Right, right)
        |> Relatives.reassemble,
    };
  };

/* Normalize a char-level selection before destruction.
 * Splits partial boundary tokens and keeps the exterior (unselected)
 * portions, setting caret appropriately. Must be called explicitly
 * by top-level actions (Destruct, Insert) — NOT from internal helpers
 * like replace_shard which set Inner caret for other purposes. */
let normalize_char_selection = (z: t, ~root): t =>
  drop_char_selection(z, ~root)
  /* What is left of a negative exponent may no longer be one */
  |> split_parts(Left)
  |> split_parts(Right)
  |> join_exponents(~across=false);

/* Typing or pasting over a selection: keep the unselected characters of a
 * char-level selection, then delete the selected pieces. Shared by Insert
 * and Perform's Paste so the two stay in step. */
let normalize_and_destroy_selection = (z: t, ~root): t =>
  normalize_char_selection(z, ~root)
  |> destroy_selection
  /* The next token reads the sort of the new seam. */
  |> remold(~root);

let unselect_and_zip = (~erase_buffer=false, z: t): Segment.t =>
  z |> unselect(~erase_buffer) |> zip;

let replace_selection = (focus, segment, z: t): t => {
  ...z,
  selection: Selection.mk(~focus, segment),
};

let grow_selection = (z: t): option(t) => {
  let+ (p, relatives) = Relatives.pop(z.selection.focus, z.relatives);
  let selection = Selection.push(p, z.selection);
  {
    ...z,
    selection,
    relatives,
  };
};

/* Like grow_selection but skips reassembly in push. Used during
 * char-level selection to prevent shard merging. */
let grow_selection_raw = (z: t): option(t) => {
  let+ (p, relatives) = Relatives.pop(z.selection.focus, z.relatives);
  let selection = Selection.push_raw(p, z.selection);
  {
    ...z,
    selection,
    relatives,
  };
};

// toggles focus and grows if selection is empty
let shrink_selection = (z: t): option(t) => {
  switch (Selection.pop(z.selection)) {
  | None =>
    let selection = Selection.toggle_focus(z.selection);
    grow_selection({
      ...z,
      selection,
    });
  | Some((p, selection)) =>
    let relatives =
      z.relatives
      |> Relatives.push(selection.focus, p)
      |> Relatives.reassemble;
    Some({
      ...z,
      selection,
      relatives,
    });
  };
};

let toggle_focus = (z: t): t => {
  /* Swap caret and anchor_caret so each end retains its position.
   * Both are CaretBase.t so no conversion needed. */
  let new_anchor_caret = z.caret;
  let new_caret = z.selection.anchor_caret;
  {
    ...z,
    caret: new_caret,
    selection: {
      ...Selection.toggle_focus(z.selection),
      anchor_caret: new_anchor_caret,
    },
  };
};

let set_focus = (z: t, d: Direction.t): t => {
  let selection = {
    ...z.selection,
    focus: d,
  };
  {
    ...z,
    selection,
  };
};

/* An Inner offset belongs to the shard immediately to the right of
   the caret. At the left end the selection already starts there. At
   the right end put its last shard on the right before reassembling.
   That shard may become an enclosing delimiter, with no right sibling. */
let directional_unselect = (d: Direction.t, z: t): t => {
  let caret = d == z.selection.focus ? z.caret : z.selection.anchor_caret;
  let (selection, relatives) =
    switch (d, caret) {
    | (Right, Inner(_)) =>
      switch (
        Selection.pop({
          ...z.selection,
          focus: Right,
        })
      ) {
      | Some((last, rest)) => (
          rest,
          Relatives.push(Right, last, z.relatives),
        )
      | None => (z.selection, z.relatives)
      }
    | (Left, _)
    | (Right, Outer) => (z.selection, z.relatives)
    };
  unselect({
    ...z,
    caret,
    relatives,
    selection: {
      ...selection,
      focus: Direction.toggle(d),
    },
  });
};

let unselect = (z: t): t =>
  List.is_empty(z.selection.content)
    ? z : directional_unselect(z.selection.focus, z);

let move = (d: Direction.t, z: t): option(t) =>
  if (Selection.is_empty(z.selection)) {
    let+ (p, relatives) = Relatives.pop(d, z.relatives);
    let relatives =
      relatives
      |> Relatives.push(Direction.toggle(d), p)
      |> Relatives.reassemble;
    {
      ...z,
      relatives,
    };
  } else {
    Some(directional_unselect(d, z));
  };

let select = (d: Direction.t, z: t): option(t) =>
  d == z.selection.focus ? grow_selection(z) : shrink_selection(z);

/* As opposed to the Siblings.neighbor functions, which simply returns
 * the adjacent piece (if any) in the focal segment, this function is a
 * more general notion of 'the token to the left/right' of the cursor'.
 * It agrees with Sibling.neighbor whenever you are in the middle of
 * the focal segment; it returns None only if you are at the start/end
 * of the entire program, and if you are at an extreme of the focal
 * segment it returns the ADJACENT SHARD of the containing parent.
 * Note that this last case necessarily returns an incomplete tile and
 * thus does not retain knowledge of the tile's in-situ completeness */
let generalized_neighbor = (d: Direction.t, z: t): option(Piece.t) => {
  let uz = unselect(z);
  let* z = select(d, uz);
  switch (z.selection.content) {
  | [p] => Some(p)
  | _ => None
  };
};

type neighbors = (option(Piece.t), option(Piece.t));

let generalized_neighbors = (z: t): neighbors => (
  generalized_neighbor(Left, z),
  generalized_neighbor(Right, z),
);

let neighbor_token = (d: Direction.t, z: t): option(Token.t) => {
  let* p = generalized_neighbor(d, z);
  Piece.token_of(p);
};

let neighbor_tokens = (z: t): (option(Token.t), option(Token.t)) => (
  neighbor_token(Left, z),
  neighbor_token(Right, z),
);

/* Iterative version to avoid stack overflow on large programs */
let do_until_piece =
    (action: t => option(t), p_n: neighbors => bool, z: t): option(t) => {
  let current = ref(action(z));
  let result = ref(None);
  let done_ = ref(false);
  while (! done_^) {
    switch (current^) {
    | None =>
      result := None;
      done_ := true;
    | Some(z) =>
      if (p_n(Siblings.neighbors(z.relatives.siblings))) {
        result := Some(z);
        done_ := true;
      } else {
        current := action(z);
      }
    };
  };
  result^;
};

/* Do `action` until the predicate on the generalized neigbors of the
   caret becomes true. A generalized neighbor is the neighboring piece, unless
   the neighbor is a polytile, in which case it's the relevant shard, or
   we are at the edge of a segment, in which case it's the relevant shard
   of the parent. The None case strictly means the beginning/end of the program.
   If no such piece is found, don't move. Does not check predicate before
   moving; caller should handle that case if necessary.

   NOTE: This is implemented iteratively to avoid stack overflow on large
   programs. The previous recursive implementation would overflow when
   traversing documents with thousands of tokens. */
let do_until =
    (action: t => option(t), p_n: neighbors => bool, z: t): option(t) => {
  let current = ref(action(z));
  let result = ref(None);
  let done_ = ref(false);
  while (! done_^) {
    switch (current^) {
    | None =>
      result := None;
      done_ := true;
    | Some(z) =>
      if (p_n(generalized_neighbors(z))) {
        result := Some(z);
        done_ := true;
      } else {
        current := action(z);
      }
    };
  };
  result^;
};

let do_to_extreme = (action: t => option(t), z: t): t =>
  do_until(
    action,
    (neighbors: neighbors) =>
      switch (neighbors) {
      | (None, _) => true
      | (_, None) => true
      | _ => false
      },
    z,
  )
  |> Option.value(~default=z);

let linebreak_on = (d: Direction.t, neighbors: neighbors): bool =>
  switch (neighbors) {
  | (_, Some(Secondary(s))) when d == Right && Secondary.is_linebreak(s) =>
    true
  | (_, None) when d == Right => true
  | (Some(Secondary(s)), _) when d == Left && Secondary.is_linebreak(s) =>
    true
  | (None, _) when d == Left => true
  | _ => false
  };

let local_missing_shards = (z: t): list(Tile.t) =>
  Relatives.local_missing_shards(z.relatives);

let missing_shards_hd = (z: t): option(Tile.t) =>
  z |> local_missing_shards |> List.hd;

let find_missing_shard = (tok: Token.t, z: t): option(Tile.t) => {
  /* Which later delimiter it is, Expansion.is_taken says. A new opener starts
     where it stands, whatever is unfinished before it. But a closer that waits for
     its opener belongs to the last one open, so a retyped opener takes it back past
     whatever else is missing. */
  local_missing_shards(z)
  |> List.findi(~f=(depth, t) =>
       Tile.effective_label(t) == [tok]
       && (
         Tile.l_shard(t) == 0
         || Form.Expansion.is_taken(~is_next=depth == 0, tok)
       )
     )
  |> Option.map(~f=snd);
};

/* Put `seg` where the caret is, or in place of what is selected. */
let insert_segment = (z: t, seg: Segment.t): t => put_segment(Left, seg, z);

/* Put `seg` in place of what is selected, with the caret on its `d` side. */
let replace_selected = (d: Direction.t, seg: Segment.t, z: t): t =>
  put_segment(
    Direction.toggle(d),
    seg,
    {
      ...z,
      caret: Outer,
    },
  );

/* Put `seg` in place of what is selected, selected too. */
let replace_and_select = (d: Direction.t, seg: Segment.t, z: t): t => {
  ...z,
  caret: Outer,
  selection: Selection.mk(~focus=d, seg),
};

let adj_pos = (d: Direction.t, z: t): t =>
  switch (d) {
  | Left => z
  | Right => OptUtil.replace(move(Left), z)
  };

/* An inner-caret edit must not absorb the replaced token back into
   an ancestor while it is still being edited. Settle reassembles it. */
let put_down_no_reassemble = (seg: Segment.t, z: t): t =>
  put_segment(~reassemble=false, Right, seg, z);

let put_down_seg = (d: Direction.t, seg: Segment.t, z: t): t =>
  insert_segment(z, seg) |> adj_pos(d);

let can_put_down = z =>
  switch (local_missing_shards(z)) {
  | [] => false
  | _ => z.caret == Outer
  };

let delete = (d: Direction.t, z: t): option(t) =>
  z |> select(d) |> Option.map(~f=destroy_selection);

let adjacent_monotile_id = (d: Direction.t, z: t): option(Id.t) =>
  switch (Siblings.neighbors(z.relatives.siblings)) {
  | (Some(Tile({ id, _ } as t)), _) when d == Left && Tile.arity(t) == 1 =>
    Some(id)
  | (_, Some(Tile({ id, _ } as t))) when d == Right && Tile.arity(t) == 1 =>
    Some(id)
  | _ => None
  };

let adjacent_monotile_or_new_id = (d, z) =>
  Option.value_or_thunk(adjacent_monotile_id(d, z), ~default=Id.mk);

let representative_piece = (z: t): option((Piece.t, Direction.t)) => {
  /* The piece to the left of the caret, or if none exists, the piece to the right */
  switch (Siblings.neighbors(sibs_with_sel(z))) {
  | (Some(l), _) => Some((l, Left))
  | (_, Some(r)) => Some((r, Right))
  | _ => None
  };
};

let base_point = (measured: Measured.t, z: t): Point.t => {
  switch (representative_piece(z)) {
  | Some((p, d)) =>
    let seg = Piece.disassemble(p);
    switch (d) {
    | Left =>
      let p = List.last_exn(seg);
      let m = Measured.find_p(~msg="base_point", p, measured);
      m.last;
    | Right =>
      let p = List.hd_exn(seg);
      let m = Measured.find_p(~msg="base_point", p, measured);
      m.origin;
    };
  | None => {
      row: 0,
      col: 0,
    }
  };
};

module Caret = {
  /* Any shard can span more columns than it has graphemes, because emoji and
     CJK render two columns wide. Translate an inner caret index into measured
     columns by consulting the token width table. */
  let token_offset = (token: Token.t, idx: int): int =>
    Token.prefix_columns(token, idx + 1);

  /* Columns to advance for an Inner caret. `Inner(n)` is
     right-neighbor-relative (see Move: the right generalized neighbor is the
     piece it indexes into), so the RIGHT token decides the offset; the left
     token is only consulted at the very end of the program, where there is
     no right neighbor. */
  let inner_offset = (idx: int, z: t): int =>
    switch (neighbor_token(Right, z)) {
    | Some(token) => token_offset(token, idx)
    | None =>
      switch (neighbor_token(Left, z)) {
      | Some(token) => token_offset(token, idx)
      | None => idx + 1
      }
    };

  let offset = (z: t): int =>
    switch (z.caret) {
    | Outer => 0
    | Inner(idx) => inner_offset(idx, z)
    };

  let set = (caret: caret, z: t): t => {
    ...z,
    caret,
  };

  /* Max internal index of the shard the caret is adjacent to */
  let nhbr_max_idx = (d: Direction.t, z: t): option(int) => {
    let* t =
      switch (d, neighbor_tokens(z)) {
      | (Left, (Some(t), _)) => Some(t)
      | (Right, (_, Some(t))) => Some(t)
      | _ => None
      };
    let max_idx = Token.length(t) - 2;
    max_idx < 0 ? None : Some(max_idx);
  };

  /* Direction the caret is facing in */
  let direction = (z: t): option(Direction.t) =>
    switch (z.caret) {
    | Inner(_) => None
    | Outer =>
      switch (Siblings.neighbors(sibs_with_sel(z))) {
      | (Some(l), Some(r))
          when
            Piece.is_secondary(l)
            && Piece.is_secondary(r)
            && Selection.is_empty(z.selection) =>
        None
      | _ => Siblings.direction_between(sibs_with_sel(z))
      }
    };

  /* Inner offset in GRAPHEMES, not display columns: a wide char (e.g. an
     emoji) is one grapheme but two columns. Used for clipboard text
     slicing, where the column count would over-trim. */
  let inner_grapheme_offset = (idx: int): int => idx + 1;

  /* Grid position of the caret */
  /* Convert a caret to a concrete grid point for rendering and hit testing. */
  let point = (measured: Measured.t, z: t): Point.t =>
    switch (z.caret, z.selection.content) {
    | (Inner(idx), [_, ..._]) =>
      /* Char-level selection: caret is inside the focus-side boundary
       * piece of the selection. Inner(n) always indexes left-to-right
       * from the token's origin, regardless of focus direction. */
      let focus_piece =
        switch (Selection.focus_piece(z.selection)) {
        | Some(p) => p
        | None => failwith("Caret.point: Inner caret with empty selection")
        };
      let seg = Piece.disassemble(focus_piece);
      /* Always use the first shard to get origin */
      let p = List.hd_exn(seg);
      let m = Measured.find_p(~msg="caret_point_charsel", p, measured);
      switch (Piece.token_of(focus_piece)) {
      | Some(tok) => Measured.point_in_token(m, tok, idx + 1)
      | None => Point.add(m.origin, Point.mk(~row=0, ~col=idx + 1))
      };
    | (Inner(idx), []) =>
      switch (generalized_neighbor(Right, z)) {
      | Some(p) =>
        switch (Piece.token_of(p)) {
        | Some(tok) =>
          Measured.point_in_token(Measured.find_p(p, measured), tok, idx + 1)
        | None =>
          Point.add(
            base_point(measured, z),
            Point.mk(~row=0, ~col=offset(z)),
          )
        }
      | None =>
        Point.add(
          base_point(measured, z),
          Point.mk(~row=0, ~col=offset(z)),
        )
      }
    | (Outer, _) => base_point(measured, z)
    };

  type t = ZipperBase.caret;
};

/* Move the caret over `n` characters of the tokens that touch it, to between
 * two tokens or into one. */
let rec move_over = (d: Direction.t, n: int, z: t): option(t) =>
  if (n < 0) {
    move_over(Direction.toggle(d), - n, z);
  } else if (n == 0) {
    Some(z);
  } else {
    let length =
      neighbor_token(d, z) |> Option.value_map(~default=0, ~f=Token.length);
    if (length <= n) {
      Option.bind(move(d, z), ~f=move_over(d, n - length));
    } else {
      switch (d) {
      | Right => Some(Caret.set(Inner(n - 1), z))
      | Left =>
        move(Left, z) |> Option.map(~f=Caret.set(Inner(length - n - 1)))
      };
    };
  };

/* The token containing an Inner caret, including a partial selection. */
let caret_token = (z: t): option(Token.t) =>
  switch (Selection.focus_piece(z.selection)) {
  | Some(p) => Piece.token_of(p)
  | None => neighbor_token(Right, z)
  };

/* Caret (and any selection) within one string or quoted label, where an
   Enter makes a text box or does nothing. */
let within_string_or_label = (z: t): bool =>
  switch (z.caret, z.selection.content, caret_token(z)) {
  | (Inner(_), [] | [_], Some(t)) =>
    Token.is_string(t) || Token.is_quoted_label(t)
  | _ => false
  };

let text_linebreak_on = (d: Direction.t, z: t): bool =>
  switch (z.caret, caret_token(z)) {
  | (Inner(idx), Some(token)) when String.contains(token, '\n') =>
    let (before, after) = Token.split_nth(token, idx + 1);
    switch (d) {
    | Left => String.is_suffix(before, ~suffix="\n")
    | Right => String.is_prefix(after, ~prefix="\n")
    };
  /* A linebreak beside this token is still beyond its edge. */
  | (Inner(_), _) => false
  | (Outer, _) => linebreak_on(d, generalized_neighbors(z))
  };

/* Token-wise Home/End remains cheap on code; within multiline tokens
   the caller steps by grapheme so internal line boundaries are reachable. */
let rec do_until_text_linebreak = (step, d: Direction.t, z: t): option(t) =>
  if (text_linebreak_on(d, z)) {
    Some(z);
  } else {
    switch (step(d, z)) {
    | None => Some(z)
    | Some(next) => do_until_text_linebreak(step, d, next)
    };
  };

let multiline_step = (d: Direction.t, z: t): bool => {
  let token =
    switch (z.caret) {
    | Inner(_) => caret_token(z)
    | Outer => neighbor_token(d, z)
    };
  switch (token) {
  | Some(token) => String.contains(token, '\n')
  | None => false
  };
};

/* Compute character offsets to trim from the left and right ends
 * of the printed selection content string. Returns (left_chars_to_skip,
 * right_chars_to_skip). `printed` is the segment actually printed, when
 * it differs from selection.content only in its multiline comments' row
 * indentation (Printer.copied): Inner offsets index the boundary
 * tokens of selection.content, so they are realigned onto `printed`. */
let selection_trim_offsets =
    (~printed: option(Segment.t)=?, z: t): (int, int) => {
  let content = z.selection.content;
  let printed = Option.value(printed, ~default=content);
  let boundary = (side: Direction.t, seg: Segment.t): option(Token.t) => {
    Piece.token_of(
      switch (side) {
      | Left => Piece.l_shard_of(List.hd_exn(seg))
      | Right => Piece.r_shard_of(List.last_exn(seg))
      },
    );
  };
  /* Graphemes of the printed boundary token before the Inner(n) caret,
     and that token's length */
  let split = (inner_n, side: Direction.t) =>
    switch (boundary(side, content), boundary(side, printed)) {
    | (Some(tok), Some(printed_tok)) =>
      let k = Caret.inner_grapheme_offset(inner_n);
      Some((
        String.equal(tok, printed_tok)
          ? k : Token.realign_offset(~before=tok, ~after=printed_tok, k),
        Unicode.length(printed_tok),
      ));
    | (None, _)
    | (_, None) => None
    };
  let (left, right) = char_selection_offsets(z);
  (
    switch (Option.bind(left, ~f=n => split(n, Left))) {
    | Some((k, _)) => k
    | None => 0
    },
    switch (Option.bind(right, ~f=n => split(n, Right))) {
    | Some((k, len)) => len - k
    | None => 0
    },
  );
};

/* Trim a printed selection string to account for char-level
 * boundaries. Takes the full printed text of `printed` (default
 * selection.content; see selection_trim_offsets) and trims characters
 * from both ends as needed. */
let trim_selected_text =
    (~printed: option(Segment.t)=?, z: t, full: string): string =>
  if (Selection.is_empty(z.selection)) {
    "";
  } else {
    let (l, r) = selection_trim_offsets(~printed?, z);
    let total = Unicode.length(full);
    let len = total - l - r;
    if (len <= 0) {
      "";
    } else {
      let (_, after_left) = Token.split_nth(full, l);
      let (selected, _) = Token.split_nth(after_left, len);
      selected;
    };
  };

let do_towards_point =
    (
      ~anchor: option(Measured.Point.t)=?,
      ~measured: Measured.t,
      ~force_progress: bool=false,
      f: (Direction.t, t) => option(t),
      goal: Measured.Point.t,
      z: t,
    )
    : option(t) => {
  let caret_point = Caret.point(measured);

  let is_at_side_of_row = (d: Direction.t, z: t) => {
    let Point.{ row, col } = caret_point(z);
    /* Use the same caret step as the search. A structural move preserves
     * Inner's character offset while changing its token, which can both
     * miss a comment's internal row boundary and index past the next token
     * when clicking beyond a short or blank continuation line. */
    Option.for_all(
      f(d, z),
      ~f=z => {
        let Point.{ row: rowp, col: colp } = caret_point(z);
        row != rowp || col == colp;
      },
    );
  };

  let direction_to_from = (p1: Point.t, p2: Point.t): Direction.t => {
    let before_row = p1.row < p2.row;
    let at_row = p1.row == p2.row;
    let before_col = p1.col < p2.col;
    before_row || at_row && before_col ? Left : Right;
  };

  let closer_to_prev = (curr, prev, goal: Point.t) =>
    /* Default to true if equal */
    abs(caret_point(prev).col - goal.col)
    < abs(caret_point(curr).col - goal.col);

  let init = caret_point(z);
  let d_to_goal = direction_to_from(goal, init);
  let max_iter = 100_000;
  let rec go = (iter: int, prev: t, curr: t) => {
    if (iter > max_iter) {
      failwith(
        "do_towards_point: exceeded "
        ++ string_of_int(max_iter)
        ++ " iterations (goal="
        ++ Point.show(goal)
        ++ ", init="
        ++ Point.show(init)
        ++ ", curr="
        ++ Point.show(caret_point(curr))
        ++ ")",
      );
    };
    let curr_p = caret_point(curr);
    let x_progress = Point.dcomp(d_to_goal, curr_p.col, goal.col);
    let y_progress = Point.dcomp(d_to_goal, curr_p.row, goal.row);
    switch (y_progress, x_progress) {
    /* If we're not there yet, keep going */
    | (Under, Over | Exact | Under)
    | (Exact, Under) =>
      switch (f(d_to_goal, curr)) {
      | Some(next) =>
        /* Guard: if f didn't advance the caret, stop to prevent
         * infinite loops (e.g. zero-width pieces, measured edge cases) */
        let next_p = caret_point(next);
        Point.equals(next_p, curr_p) ? curr : go(iter + 1, curr, next);
      | None => curr /* Should only occur at start/end of program */
      }
    /* If we're there, stop */
    | (Exact, Exact) => curr
    /* If we've overshot, meaning the exact goal is inaccessible,
     * we choose between current and previous (undershot) positions */
    | (Over, Over | Exact | Under) =>
      switch (force_progress) {
      /* Ideally we would use the same logic as from the below
       * anchor case here; however that results in strange
       * behavior when accidentally starting a drag at the end
       * of a line, which triggers the (invisible) selection of
       * a linebreak, making it appear that the caret has jumped
       * to the next line. The downside of leaving this as-is is
       * that multiline tokens (projectors) do not become part of
       * the selection when dragging until you're all the way
       * over them, which is slightly visually jarring */
      | false => prev
      /* Up/down kb movement works by setting a goal one row
       * below the current. When adjacent to a multiline token,
       * the nearest next caret position may be multiple lines down.
       * We must allow this overshoot in order to make progress. */
      | true => caret_point(prev) == init ? curr : prev
      }
    | (Exact, Over) =>
      switch (anchor) {
      | None =>
        /* If you're trying to (eg) move down at the end of a row
         * but the first position of the next row is further right
         * than the currentrow's end, we want to make progress
         * regardless of whether the new position would be closer
         * or further from the goal.  Otherwise, we try to just
         * get as close as we can  */
        is_at_side_of_row(Direction.toggle(d_to_goal), curr)
          ? curr : closer_to_prev(curr, prev, goal) ? prev : curr
      | Some(anchor) =>
        /* If we're dragging to make a selection, decide whether or
         * not to force progress based on the relative position of the
         * anchor (the position where the drag was started) */
        direction_to_from(goal, anchor) == d_to_goal ? curr : prev
      }
    };
  };
  let res = go(0, z, z);
  Measured.Point.equals(caret_point(res), caret_point(z))
    ? None : Some(res);
};

let selection_anchor_point = (measured, z: t): option(Point.t) => {
  switch (Selection.anchor_piece(z.selection)) {
  | None => None
  | Some(anchor_piece) =>
    /* In smart-rounded mode, render the anchor at the outer boundary
     * of the anchor piece regardless of anchor_caret's inner position.
     * This lets the partial-token anchor be preserved internally (so
     * dragging back in restores it) while the current visible
     * selection rounds up to the whole token. */
    let anchor_caret: CaretBase.t =
      z.selection.smart_rounded ? Outer : z.selection.anchor_caret;
    let seg = Piece.disassemble(anchor_piece);
    switch (z.selection.focus) {
    | Right =>
      /* Anchor is at the LEFT end */
      let p = List.hd_exn(seg);
      let m = Measured.find_p(~msg="selection_anchor_point", p, measured);
      switch (anchor_caret) {
      | CaretBase.Outer => Some(m.origin)
      | CaretBase.Inner(idx) =>
        Some(
          switch (Piece.token_of(p)) {
          | Some(tok) => Measured.point_in_token(m, tok, idx + 1)
          | None => Point.add(m.origin, Point.mk(~row=0, ~col=idx + 1))
          },
        )
      };
    | Left =>
      /* Anchor is at the RIGHT end */
      let p = List.last_exn(seg);
      let m = Measured.find_p(~msg="selection_anchor_point", p, measured);
      switch (anchor_caret) {
      | CaretBase.Outer => Some(m.last)
      | CaretBase.Inner(idx) =>
        let p_first = List.hd_exn(seg);
        let m_first =
          Measured.find_p(
            ~msg="selection_anchor_point_origin",
            p_first,
            measured,
          );
        Some(
          switch (Piece.token_of(p_first)) {
          | Some(tok) => Measured.point_in_token(m_first, tok, idx + 1)
          | None => Point.add(m_first.origin, Point.mk(~row=0, ~col=idx + 1))
          },
        );
      };
    };
  };
};

let set_buffer = (z: t, ~mode: Selection.buffer, ~content: Segment.t): t => {
  ...z,
  selection: Selection.mk_buffer(mode, content),
};
