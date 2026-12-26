type cell = {
  root: Sort.t,
  id: Id.t,
  zipper: Zipper.t,
};
type t =
  | Whole(Zipper.t)
  | Divided(list(cell), cell, list(cell));

let whole = z => Whole(z);
let cells =
  fun
  | Whole(_) => []
  | Divided(before, current, after) => before @ [current, ...after];
let active =
  fun
  | Whole(_) => None
  | Divided(_, current, _) => Some(current);

/* The cut changes only the outermost siblings. In particular it leaves
   a partial-token selection and the path down to it alone. */
let outer = (z: Zipper.t) => {
  let r = z.relatives;
  switch (List.rev(r.ancestors)) {
  | [] => (
      r.siblings,
      (
        siblings => {
          ...z,
          relatives: {
            ...r,
            siblings,
          },
        }
      ),
    )
  | [(a, sibs), ...rest] => (
      sibs,
      (
        siblings => {
          ...z,
          relatives: {
            ...r,
            ancestors: List.rev([(a, siblings), ...rest]),
          },
        }
      ),
    )
  };
};

let join =
  fun
  | Whole(z) => z
  | Divided(before, current, after) => {
      let pieces = List.concat_map(~f=c => Zipper.zip(c.zipper));
      let ((left, right), put) = outer(current.zipper);
      put((pieces(before) @ left, right @ pieces(after)));
    };

/* how many pieces the two have in common from their starts */
let rec shared = (~count=0, a, b) =>
  switch (a, b) {
  | ([p, ...a], [q, ...b]) when Piece.identical(p, q) =>
    shared(~count=count + 1, a, b)
  /* One has ended, or the pieces differ. */
  | _ => count
  };

let divide = (~root, ~prefer=?, program) => {
  let z = join(program);
  /* A selection splits the forms around its ends into shards, which would
     read as unfinished definitions. Say where the definitions end with the
     selection put down. The pieces beside it that this leaves alone tell
     how far the current cell must reach. */
  let source = Zipper.unselect_and_zip(z);
  let ((left, right), put) = outer(z);
  let start = shared(left, source);
  let after = shared(List.rev(right), List.rev(source));
  let stop = List.length(source) - after;
  let slices = ItemSpans.keyed(ItemSpans.top(~ends=Read, ~root, source));
  let copy = ((id, seg)) => {
    root,
    id,
    zipper: {
      ...Zipper.unzip(seg),
      refractors: z.refractors,
    },
  };
  let rec cut = (pos, before, remaining) =>
    switch (remaining) {
    | [] => Whole(z)
    | [(id, seg) as slice, ...rest] =>
      let end_ = pos + List.length(seg);
      let on_next =
        switch (rest, prefer) {
        | ([(next, _), ..._], Some(wanted)) => Id.equal(next, wanted)
        /* At a shared boundary the left cell owns the caret by default. */
        | _ => false
        };
      if (end_ < start || end_ == start && (stop > start || on_next)) {
        cut(end_, [copy(slice), ...before], rest);
      } else {
        /* Keep a selection across items together until the next cut. */
        let rec through = (n, rest) =>
          switch (rest) {
          | [(_, more), ...tail] when n < stop =>
            through(n + List.length(more), tail)
          /* No more selected pieces. */
          | rest => (n, rest)
          };
        let (end_, rest) = through(end_, rest);
        let zipper =
          put((
            List.drop(left, pos),
            List.take(right, List.length(right) - after + end_ - stop),
          ));
        Divided(
          List.rev(before),
          {
            root,
            id,
            zipper,
          },
          List.map(rest, ~f=copy),
        );
      };
    };
  cut(0, [], slices);
};

let place = (cell, program) => {
  let (before, rest) =
    List.split_while(cells(program), ~f=c => !Id.equal(c.id, cell.id));
  switch (rest) {
  | [] => None
  | [_, ...after] => Some(join(Divided(before, cell, after)))
  };
};

let edit = (cell, change, program) =>
  switch (place(cell, program)) {
  | None => program
  | Some(z) => divide(~root=cell.root, ~prefer=cell.id, Whole(change(z)))
  };

/* A let ending in "in" (likewise a semicolon) needs an operand for
   local layout and movement. It is never a piece of the program. */
let padding = id => Id.derive(~salt="cell-end", id);
let has_padding = (id, seg) =>
  Option.exists(List.last(seg), ~f=p =>
    Id.equal(Piece.id(p), padding(id))
  );
/* The caret is at the end of the program's part of the copy. */
let before_padding = (id, z: Zipper.t) =>
  switch (z.caret, z.relatives) {
  | (Outer, { siblings: (_, [p]), ancestors: [] }) =>
    Id.equal(Piece.id(p), padding(id))
  | (Outer | Inner(_), _) => false
  };

let for_editor = c => {
  switch (Segment.end_hole(~id=() => padding(c.id), Zipper.zip(c.zipper))) {
  | None => c.zipper
  | Some(hole) =>
    let ((left, right), put) = outer(c.zipper);
    put((left, right @ [hole]));
  };
};

let from_editor = c => {
  let id = padding(c.id);
  let zipper =
    Zipper.map_segments(
      List.filter(~f=p => !Id.equal(Piece.id(p), id)),
      c.zipper,
    );
  {
    ...c,
    zipper,
  };
};
