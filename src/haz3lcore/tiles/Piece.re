include Base;

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t = piece;

let secondary = w => Secondary(w);
let grout = g => Grout(g);
let tile = t => Tile(t);
let splice = s => Splice(s);

let get =
    (f_w, f_g, f_t: tile => _, f_p: projector => _, f_s: splice => _, p: t) =>
  switch (p) {
  | Secondary(w) => f_w(w)
  | Grout(g) => f_g(g)
  | Tile(t) => f_t(t)
  | Projector(p) => f_p(p)
  | Splice(s) => f_s(s)
  };

let id =
  get(
    Secondary.id,
    Grout.id,
    tile => tile.id,
    projector => projector.id,
    splice => splice.id,
  );

let sort =
  get(
    _ => (Sort.Any, []),
    _ => (Sort.Any, []),
    t => (t.mold.out, t.mold.in_),
    _ => (Sort.Any, []),
    _ => (Sort.Any, []),
  );

let nibs =
  get(
    _ => None,
    g => {
      let (l, r) = Grout.shapes(g);
      Some(
        Nib.(
          {
            shape: l,
            sort: Any,
          },
          {
            shape: r,
            sort: Any,
          },
        ),
      );
    },
    t => Some(Tile.nibs(t)),
    p => {
      let (l, r) = ProjectorCore.shapes(p);
      Some(
        Nib.(
          {
            shape: l,
            sort: Any,
          },
          {
            shape: r,
            sort: Any,
          },
        ),
      );
    },
    _ =>
      /* Splices are convex/convex like projectors; they are atomic
       * from the caret's perspective when scanning the parent segment. */
      Some(
        Nib.(
          {
            shape: Convex,
            sort: Any,
          },
          {
            shape: Convex,
            sort: Any,
          },
        ),
      ),
  );

let nib_sorts =
  get(
    _ => (Sort.Any, Sort.Any),
    _ => (Sort.Any, Sort.Any),
    t => {
      let (l, r) = Tile.nibs(t);
      (l.sort, r.sort);
    },
    _ => (Sort.Any, Sort.Any),
    _ => (Sort.Any, Sort.Any),
  );

let sorted_children =
  get(_ => [], _ => [], Tile.sorted_children, _ => [], _ => []);

let pop_l = (p: t): (t, segment) =>
  switch (p) {
  | Tile(t) => Tile.pop_l(t)
  | Grout(_)
  | Secondary(_)
  | Projector(_)
  | Splice(_) => (p, [])
  };
let pop_r = (p: t): (segment, t) =>
  switch (p) {
  | Tile(t) => Tile.pop_r(t)
  | Grout(_)
  | Secondary(_)
  | Projector(_)
  | Splice(_) => ([], p)
  };

let disassemble = (p: t): segment =>
  switch (p) {
  | Grout(_)
  | Secondary(_)
  | Projector(_)
  | Splice(_) => [p]
  | Tile(t) => Tile.disassemble(t)
  };

let shapes =
  get(
    _ => None,
    g => Some(Grout.shapes(g)),
    t => Some(Tile.shapes(t)),
    p => Some(ProjectorCore.shapes(p)),
    _ => Some(Nib.Shape.(Convex, Convex)),
  );

let is_convex = (p: t): bool =>
  switch (shapes(p)) {
  | Some((Convex, Convex)) => true
  | _ => false
  };

let is_grout: t => bool =
  fun
  | Grout(_) => true
  | _ => false;

let is_secondary: t => bool =
  fun
  | Secondary(_) => true
  | _ => false;

let is_tile: t => option(Tile.t) =
  fun
  | Tile(t) => Some(t)
  | _ => None;

let is_projector: t => option(projector) =
  fun
  | Projector(p) => Some(p)
  | _ => None;

let is_splice: t => option(splice) =
  fun
  | Splice(s) => Some(s)
  | _ => None;

let label: t => option(Label.t) =
  fun
  | Tile({label, _}) => Some(label)
  | _ => None;

let is_complete: t => bool =
  fun
  | Tile(t) => Tile.is_complete(t)
  | _ => true;

let replace_id = (id: Id.t, p: t): t =>
  switch (p) {
  | Tile(t) =>
    Tile({
      ...t,
      id,
    })
  | Grout(g) =>
    Grout({
      ...g,
      id,
    })
  | Secondary(w) =>
    Secondary({
      ...w,
      id,
    })
  | Projector(p) =>
    Projector({
      ...p,
      id,
    })
  | Splice(s) =>
    Splice({
      ...s,
      id,
    })
  };

let mk_secondary = (id, content) => Secondary(Secondary.mk(id, content));

let mk_grout = (~id=Id.mk(), shape: Grout.shape): t =>
  grout({
    id,
    shape,
  });

/* A splice never has empty content: [] becomes a single convex grout, so
 * callers comparing a splice's content to what they passed in may see a
 * difference. */
let mk_splice = (~id=Id.mk(), content: segment): t => {
  let content = content == [] ? [mk_grout(Convex)] : content;
  splice({
    id,
    content,
  });
};

let mk_tile: (Form.t, list(list(t))) => t =
  (form, children) =>
    Tile({
      id: Id.mk(),
      label: form.label,
      mold: form.mold,
      shards: List.mapi((i, _) => i, form.label),
      children,
    });

let is_term = (p: t) =>
  switch (p) {
  | Grout(_)
  | Projector(_)
  | Splice(_)
  | Tile({
      label: [_],
      mold: {nibs: ({shape: Convex, _}, {shape: Convex, _}), _},
      _,
    }) =>
    true
  | Secondary(_) => false // debatable
  | _ => false
  };

let is_infix_delimiter_op_prefix = (p: t) =>
  switch (p) {
  | Tile({label: [t], mold, _}) =>
    Mold.is_infix_op(mold) && Form.is_infix_delimiter_op_prefix(t)
  | _ => false
  };

let token_of = (p: t): option(Token.t) =>
  switch (p) {
  | Tile(t) =>
    switch (Tile.effective_label(t)) {
    | [tok] => Some(tok)
    | _ => None
    }
  | Secondary(w) => Some(Secondary.get_string(w.content))
  | Grout(_) => None
  | Projector(_) => None
  | Splice(_) => None
  };

let l_shard_of = (p: t): t =>
  switch (p) {
  | Tile(t) => Tile(Tile.shard_of(t, Tile.l_shard(t)))
  | _ => p
  };

let r_shard_of = (p: t): t =>
  switch (p) {
  | Tile(t) => Tile(Tile.shard_of(t, Tile.r_shard(t)))
  | _ => p
  };
