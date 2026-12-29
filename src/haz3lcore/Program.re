type cell = {
  id: Id.t,
  zipper: Zipper.t,
};
type t = {
  left: list((Id.t, Segment.t)),
  active: cell,
  right: list((Id.t, Segment.t)),
};
let active = t => t.active;

/* A move or edit puts the pieces on either side of a bare caret
   back together. Only a selection can still span disassembled tiles. */
let pieces = (z: Zipper.t) =>
  List.is_empty(z.selection.content)
    ? Zipper.zip(z) : Zipper.unselect_and_zip(z);
let cells = (~keep=(_, _) => true, t) => {
  let copy = ((id, seg)) =>
    keep(id, seg)
      ? Some({
          id,
          zipper: {
            ...Zipper.unzip(seg),
            refractors: t.active.zipper.refractors,
          },
        })
      : None;
  let right = List.filter_map(t.right, ~f=copy);
  List.filter_map(t.left, ~f=copy)
  @ (
    keep(t.active.id, Zipper.zip(t.active.zipper))
      ? [t.active, ...right] : right
  );
};

/* A selection can reach inside a token. Leave everything down to both
   ends intact, replacing only the siblings outside the outermost tile. */
let outer = (z: Zipper.t) => {
  let r = z.relatives;
  let with_ = relatives => {
    ...z,
    relatives,
  };
  switch (List.rev(r.ancestors)) {
  | [] => (
      r.siblings,
      (
        siblings =>
          with_({
            ...r,
            siblings,
          })
      ),
    )
  | [(a, pair), ...rest] => (
      pair,
      (
        siblings =>
          with_({
            ...r,
            ancestors: List.rev([(a, siblings), ...rest]),
          })
      ),
    )
  };
};

let attach = (before, cell, after) => {
  let ((l, r), put) = outer(cell.zipper);
  let pieces = List.concat_map(~f=snd);
  put((pieces(before) @ l, r @ pieces(after)));
};
let join = p => attach(p.left, p.active, p.right);

let place = (p, cell) =>
  if (Id.equal(p.active.id, cell.id)) {
    Some(attach(p.left, cell, p.right));
  } else {
    /* Leaving the active pane puts down the selection and discards
       a suggestion. Neither can become a new part of the program. */
    let old = (p.active.id, MakeTerm.semantic_source(p.active.zipper));
    let (left, rest) =
      List.split_while(p.left @ [old, ...p.right], ~f=((id, _)) =>
        !Id.equal(id, cell.id)
      );
    switch (rest) {
    | [] => None
    | [_, ...right] => Some(attach(left, cell, right))
    };
  };

/* How much of a cut is outside the caret or selection? Putting down the
   selection can rejoin broken tiles on either side of it. */
let rec common = (n, ps, qs) =>
  switch (ps, qs) {
  | ([p, ...ps], [q, ...qs]) when phys_equal(p, q) || Poly.equal(p, q) =>
    common(n + 1, ps, qs)
  | _ => n
  };

let divide = (~root, ~prefer=?, z: Zipper.t) => {
  let source =
    Selection.is_buffer(z.selection)
      ? MakeTerm.semantic_source(z) : pieces(z);
  let ((l, r), put) = outer(z);
  let start = common(0, l, source);
  let suffix = common(0, List.rev(r), List.rev(source));
  let stop = List.length(source) - suffix;
  /* At a shared edge an inner caret belongs to the token on its
     right. Otherwise keep the pane the user was editing. */
  let follows = rest =>
    switch (rest, z.caret, prefer) {
    | ([], _, _) => false
    | (_, Inner(_), _) => true
    | ([(id, _), ..._], Outer, Some(wanted)) => Id.equal(id, wanted)
    | _ => false
    };
  let rec through = (n, tail) =>
    switch (tail) {
    | [(_, more), ...tail] when n < stop =>
      through(n + List.length(more), tail)
    | _ => (n, tail)
    };
  let rec cut = (rev, pos, slices) =>
    switch (slices) {
    | [] => {
        left: [],
        active: {
          id: Option.value_or_thunk(prefer, ~default=Id.mk),
          zipper: z,
        },
        right: [],
      }
    | [(id, seg) as this, ...rest] =>
      let next = pos + List.length(seg);
      if (next < start || next == start && (start < stop || follows(rest))) {
        cut([this, ...rev], next, rest);
      } else {
        let (end_, right) = through(next, rest);
        let zipper =
          put((
            List.drop(l, pos),
            List.take(r, List.length(r) - suffix + end_ - stop),
          ));
        {
          left: List.rev(rev),
          active: {
            id,
            zipper,
          },
          right,
        };
      };
    };
  cut([], 0, Outline.items(~root, source));
};
/* The break between two cells is supplied by their borders. Only
   remove it when the caret and the selection are both past it. */
let editor = (p, c) => {
  let first =
    switch (p.left) {
    | [] => p.active.id
    | [(id, _), ..._] => id
    };
  let ((left, right), put) = outer(c.zipper);
  switch (left) {
  | [br, ...rest] when !Id.equal(c.id, first) && Piece.is_linebreak(br) => (
      put((rest, right)),
      (
        z => {
          let ((l, r), put) = outer(z);
          {
            ...c,
            zipper: put(([br, ...l], r)),
          };
        }
      ),
    )
  | _ => (
      c.zipper,
      (
        zipper => {
          ...c,
          zipper,
        }
      ),
    )
  };
};

/* Zoom is one cut in the path to the caret. A signature has the
   same delimiters but the child of its braces has sort Sig. */
let within = (body, z: Zipper.t) => {
  let (inside, outer) =
    List.split_while(z.relatives.ancestors, ~f=((a: Ancestor.t, _)) =>
      !Id.equal(a.id, body)
    );
  let path = (z: Zipper.t, ancestors) => {
    ...z,
    relatives: {
      ...z.relatives,
      ancestors,
    },
  };
  switch (outer) {
  | [(a, _), ..._]
      when
        Poly.equal(a.form, Compound(ModBody))
        && Tile.is_complete(Ancestor.zip([], a))
        && Sort.equal(Ancestor.sort(a), Mod) =>
    Some((
      path(z, inside),
      (
        (edited: Zipper.t) => path(edited, edited.relatives.ancestors @ outer)
      ),
    ))
  | _ =>
    /* The empty pair is a single token. Its gap is a caret inside
       that token. Ordinary insertion at this caret reopens the pair. */
    switch (z.caret, Zipper.generalized_neighbor(Right, z)) {
    | (Inner(0), Some(Tile({ id, form: Tok(t), sort: Exp, _ })))
        when Id.equal(id, body) && Token.is_empty_module(t) =>
      Some((
        {
          ...Zipper.unzip([]),
          refractors: z.refractors,
        },
        (_ => z),
      ))
    | _ => None
    }
  };
};
let single = (id, zipper) => {
  left: [],
  active: {
    id,
    zipper,
  },
  right: [],
};
