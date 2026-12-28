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
      /* Only the current pane still has a selection. Moving to another
         pane must not write the old pane's suggestion into the program. */
      let pieces =
        List.concat_map(~f=c => Zipper.zip(Buffer.buffer_clear(c.zipper)));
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
  /* An offer is visible in the active zipper, but cannot give its
     temporary pieces to the partition. Keep the selection for join. */
  let source = Zipper.unselect_and_zip(Buffer.buffer_clear(z));
  let ((left, right), put) = outer(z);
  let start = shared(left, source);
  let after = shared(List.rev(right), List.rev(source));
  let stop = List.length(source) - after;
  let slices =
    ItemSpans.keyed(
      ~key=ItemSpans.item_id,
      ItemSpans.top(~ends=Read, ~root, source),
    );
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
        switch (z.caret, rest, prefer) {
        /* At a cut an Inner caret belongs to the token on the right,
           even when the last edit came from the cell on the left. */
        | (Inner(_), _, _) => true
        | (Outer, [(next, _), ..._], Some(wanted)) =>
          Id.equal(next, wanted)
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

let replace = (id, program, f) => {
  let (before, rest) =
    List.split_while(cells(program), ~f=c => !Id.equal(c.id, id));
  switch (rest) {
  | [] => None
  | [c, ...after] =>
    Some(join(Divided(before, f(List.is_empty(before), c), after)))
  };
};

let place = (cell, program) => replace(cell.id, program, (_, _) => cell);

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

/* The cell border already starts a new line. Leave just that break
   outside the editor. Blank lines and indentation after it stay. A
   selection reaching back into the break must still show it. */
let split_line = (first, c) => {
  let ((left, right), put) = outer(c.zipper);
  switch (left) {
  | [br, ...rest] when !first && Piece.is_linebreak(br) => (
      put((rest, right)),
      (
        z => {
          let ((l, r), restore) = outer(z);
          restore(([br, ...l], r));
        }
      ),
    )
  /* The first item, a shared line or a break the caret hasn't passed. */
  | []
  | [_, ..._] => (c.zipper, Fn.id)
  };
};
let for_editor = (~first, c) => {
  let (zipper, _) = split_line(first, c);
  let c = {
    ...c,
    zipper,
  };
  switch (Segment.end_hole(~id=() => padding(c.id), Zipper.zip(c.zipper))) {
  | None => c.zipper
  | Some(hole) =>
    let ((left, right), put) = outer(c.zipper);
    put((left, right @ [hole]));
  };
};

let from_editor = (~first, c, z) => {
  let (_, restore) = split_line(first, c);
  let id = padding(c.id);
  let zipper =
    Zipper.map_segments(List.filter(~f=p => !Id.equal(Piece.id(p), id)), z);
  {
    ...c,
    zipper: restore(zipper),
  };
};

let place_editor = (id, z, program) =>
  replace(id, program, (first, c) => from_editor(~first, c, z));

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
  switch (around, z.caret, Zipper.generalized_neighbor(Right, z)) {
  | ([], Inner(0), Some(p))
      when
        Id.equal(Piece.id(p), body)
        && Option.exists(Piece.token_of(p), ~f=Token.is_empty_module) =>
    /* {} is one token. The empty editor has only this one position.
       Edits run on the whole zipper and reopen the token there. */
    Some((
      {
        ...Zipper.unzip([]),
        refractors: z.refractors,
      },
      (_ => z),
    ))
  /* A saved id can now name an incomplete brace or a different tile.
     Check the enclosing form with the member slot left empty. */
  | ([(a, _), ..._], _, _)
      when Option.is_some(ItemSpans.module_body(Tile(Ancestor.zip([], a)))) =>
    Some((
      path(z, inside),
      (
        (edited: Zipper.t) =>
          path(edited, edited.relatives.ancestors @ around)
      ),
    ))
  | ([], _, _)
  | ([_, ..._], _, _) => None
  };
};
