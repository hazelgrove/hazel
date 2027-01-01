type cell = {
  id: Id.t,
  zipper: Zipper.t,
};
type t = {
  left: list((Id.t, Segment.t)),
  active: cell,
  /* The pieces of this cut before the selection was lifted. */
  source: Segment.t,
  right: list((Id.t, Segment.t)),
};
let active = t => t.active;

/* The editor already has this assembly. It includes a suggestion
   when there is one, which must never affect a cut. */
let written = (assembled, z: Zipper.t) =>
  if (Selection.is_buffer(z.selection)) {
    /* An offer is installed at a bare caret. It did not take any
       shards apart. Its two neighbours are the original pieces. */
    z |> Zipper.clear_buffer |> Zipper.zip;
  } else {
    Option.value_or_thunk(assembled, ~default=() =>
      Zipper.unselect_and_zip(z)
    );
  };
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
  @ (keep(t.active.id, t.source) ? [t.active, ...right] : right);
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
[@for_tests]
let join = p => attach(p.left, p.active, p.right);

let place = (p, cell) =>
  if (Id.equal(p.active.id, cell.id)) {
    Some(attach(p.left, cell, p.right));
  } else {
    /* Leaving the active pane puts down the selection and discards
       a suggestion. Neither can become a new part of the program. */
    let old = (p.active.id, p.source);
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

let divide = (~root, ~prefer=?, ~assembled=?, z: Zipper.t) => {
  let source = written(assembled, z);
  let ((l, r), put) = outer(z);
  let start = common(0, l, source);
  let suffix = common(0, List.rev(r), List.rev(source));
  let stop = List.length(source) - suffix;
  /* At a shared edge a jump can name the piece on the right instead
     of its pane (e.g. the test in ();test true end==()). Only the
     first piece can start here. For ordinary edits prefer the pane. */
  let follows = rest =>
    switch (rest, z.caret, prefer) {
    | ([], _, _) => false
    | (_, Inner(_), _) => true
    | ([(id, pieces), ..._], Outer, Some(wanted)) =>
      Id.equal(id, wanted)
      || Option.exists(List.hd(pieces), ~f=p =>
           Id.equal(Piece.id(p), wanted)
         )
    | ([_, ..._], Outer, None) => false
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
        source,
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
          source:
            next == end_
              ? seg : List.take(List.drop(source, pos), end_ - pos),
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
  let segment =
    Id.equal(c.id, p.active.id) && !Selection.is_buffer(c.zipper.selection)
      ? p.source : Zipper.zip(c.zipper);
  let first =
    switch (p.left) {
    | [] => p.active.id
    | [(id, _), ..._] => id
    };
  let ((left, right), put) = outer(c.zipper);
  switch (left) {
  | [br, ...rest] when !Id.equal(c.id, first) && Piece.is_linebreak(br) => (
      put((rest, right)),
      List.drop(segment, 1),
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
      segment,
      (
        zipper => {
          ...c,
          zipper,
        }
      ),
    )
  };
};

/* The active pane always belongs to this division. A command that
   already settled the fragment needs another join only at a sibling. */
let focus = p => {
  let (view, _, border) = editor(p, p.active);
  let put = z => attach(p.left, border(z), p.right);
  let neighbours = !List.is_empty(p.left) || !List.is_empty(p.right);
  (view, put, neighbours);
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
    switch (z.caret, z.relatives.siblings) {
    | (Inner(0), (l, [Tile({ id, form: Tok(t), sort: Exp, _ }), ...r]))
        when Id.equal(id, body) && Token.is_empty_module(t) =>
      Some((
        {
          ...Zipper.unzip([]),
          refractors: z.refractors,
        },
        (
          (edited: Zipper.t) =>
            if (List.is_empty(Zipper.zip(edited))) {
              {
                ...z,
                refractors: edited.refractors,
              };
            } else {
              let braces: Ancestor.t = {
                id,
                form: Compound(ModBody),
                sort: Exp,
                shards: ([0], [1]),
                children: ([], []),
              };
              path(
                edited,
                edited.relatives.ancestors
                @ [(braces, (l, r)), ...z.relatives.ancestors],
              );
            }
        ),
      ))
    /* Only the inner gap of the literal {} can supply a path without an ancestor.
       No other position identifies both braces of this empty module. */
    | _ => None
    }
  };
};
let single = (~assembled=?, id, zipper) => {
  source: written(assembled, zipper),
  left: [],
  active: {
    id,
    zipper,
  },
  right: [],
};
