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

let divide = (~root, ~prefer=?, program) => {
  let z = join(program);
  let source = Zipper.zip(z);
  let ((left, right), put) = outer(z);
  let start = List.length(left);
  let stop = List.length(source) - List.length(right);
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
          put((List.drop(left, pos), List.take(right, end_ - stop)));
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

let for_editor = c => {
  let shape =
    Segment.shape_affix(Left, Zipper.zip(c.zipper), Nib.Shape.concave());
  switch (shape) {
  | Convex => c.zipper
  | Concave(_) =>
    let ((left, right), put) = outer(c.zipper);
    put((left, right @ [Piece.mk_grout(~id=padding(c.id), Convex)]));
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

/* A module editor sees just the members of the brace at [body]. Its
   ancestry above the cut still belongs to the enclosing program. */
let within = (body, z: Zipper.t) => {
  let (inside, around) =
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
  List.is_empty(around)
    ? None
    : Some((
        path(z, inside),
        (edited: Zipper.t) =>
          path(edited, edited.relatives.ancestors @ around),
      ));
};
