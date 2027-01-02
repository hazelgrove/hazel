include Base;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = piece;

let secondary = w => Secondary(w);
let grout = g => Grout(g);
let get = (f_w, f_g, f_t: tile => _, f_p: projector => _, p: t) =>
  switch (p) {
  | Secondary(w) => f_w(w)
  | Grout(g) => f_g(g)
  | Tile(t) => f_t(t)
  | Projector(p) => f_p(p)
  };

let id =
  get(Secondary.id, Grout.id, tile => tile.id, projector => projector.id);

let is_gap = (p: t) =>
  switch (p) {
  | Grout(g) => g.spaces == 0
  | Tile(_)
  | Secondary(_)
  | Projector(_) => false
  };

let sort =
  get(
    _ => (Sort.Any, []),
    _ => (Sort.Any, []),
    t => {
      let mold = Tile.mold(t);
      (mold.out, mold.in_);
    },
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
  );

let pop_l = (p: t): (t, segment) =>
  switch (p) {
  | Tile(t) => Tile.pop_l(t)
  | Grout(_)
  | Secondary(_)
  | Projector(_) => (p, [])
  };
let pop_r = (p: t): (segment, t) =>
  switch (p) {
  | Tile(t) => Tile.pop_r(t)
  | Grout(_)
  | Secondary(_)
  | Projector(_) => ([], p)
  };

let disassemble = (p: t): segment =>
  switch (p) {
  | Grout(_)
  | Secondary(_)
  | Projector(_) => [p]
  | Tile(t) => Tile.disassemble(t)
  };

let shapes =
  get(
    _ => None,
    g => Some(Grout.shapes(g)),
    t => Some(Tile.shapes(t)),
    p => Some(ProjectorCore.shapes(p)),
  );

let is_convex = (p: t): bool =>
  switch (shapes(p)) {
  | Some((Convex, Convex)) => true
  | _ => false
  };

let is_space: t => bool =
  fun
  | Secondary(s) => Secondary.is_space(s)
  | _ => false;

let is_linebreak: t => bool =
  fun
  | Secondary(s) => Secondary.is_linebreak(s)
  | _ => false;

let is_whitespace = (p: t): bool => is_space(p) || is_linebreak(p);

let is_multiline_comment: t => bool =
  fun
  | Secondary({ content: Comment(text), _ }) => String.contains(text, '\n')
  | Secondary({ content: UnclosedComment(_) | Whitespace(_), _ })
  | Grout(_)
  | Tile(_)
  | Projector(_) => false;

let is_unclosed_comment: t => bool =
  fun
  | Secondary({ content: UnclosedComment(_), _ }) => true
  | Secondary({ content: Comment(_) | Whitespace(_), _ })
  | Grout(_)
  | Tile(_)
  | Projector(_) => false;

/* A note and a recovered opener both extend up to a hard line break. */
let ends_line: t => bool =
  fun
  | Secondary({ content, _ }) => Token.ends_line(content)
  | Grout(_)
  | Tile(_)
  | Projector(_) => false;

let is_grout: t => bool =
  fun
  | Grout(_) => true
  | _ => false;

let is_secondary: t => bool =
  fun
  | Secondary(_) => true
  | _ => false;

/* Whether the piece is something the user wrote: a tile, or a projector
   standing in for one. Grout and secondary (whitespace, comments) are not. */
let is_content: t => bool =
  fun
  | Tile(_)
  | Projector(_) => true
  | Grout(_)
  | Secondary(_) => false;

let is_tile: t => option(Tile.t) =
  fun
  | Tile(t) => Some(t)
  | _ => None;

let is_complete: t => bool =
  fun
  | Tile(t) => Tile.is_complete(t)
  | _ => true;

let is_comma: t => bool =
  fun
  | Tile(t) => Tile.is_comma(t)
  | _ => false;

let is_semi: t => bool =
  fun
  | Tile(t) => Tile.is_semi(t)
  | _ => false;

let is_sequence_separator = (p: t): bool =>
  Option.exists(is_tile(p), ~f=t =>
    Sort.equal(t.sort, Exp) && Tile.is_semi(t)
  );

let is_dot: t => bool =
  fun
  | Tile(t) => Tile.is_dot(t)
  | _ => false;

let is_case_rule: t => bool =
  fun
  | Tile(t) => Tile.is_case_rule(t)
  | _ => false;

let mk_secondary = (id, content) => Secondary(Secondary.mk(id, content));

let mk_grout = (~id=Id.mk(), shape: Grout.shape): t =>
  grout(Grout.mk(~id, shape));

let mk_tile: ((Form.t, Sort.t), list(list(t))) => t =
    ((form, sort), children) =>
  Tile({
    id: Id.mk(),
    form,
    sort,
    shards: List.mapi(~f=(i, _) => i, Form.label_of(form)),
    children,
  });

let is_term = (p: t) =>
  switch (p) {
  | Grout(_)
  | Projector(_) => true
  | Tile(t)
      when
        Tile.arity(t) == 1
        && (
          switch (Tile.mold(t).nibs) {
          | ({ shape: Convex, _ }, { shape: Convex, _ }) => true
          | _ => false
          }
        ) =>
    true
  | Secondary(_) => false // debatable
  | _ => false
  };

let is_infix_delimiter_op_prefix = (p: t) =>
  switch (p) {
  | Tile(t) when Tile.arity(t) == 1 =>
    Form.is_infix_delimiter_op_prefix(Tile.token(t, 0))
    && Form.is_infix_delimiter_prefix_mold(Tile.mold(t))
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
