/* An eval request in pieces, one per definition (a DefStatics item: a
   top-level item or a module's member), so the main thread encodes and
   posts only what changed and the worker composes the program the way
   DefStatics did: each item's elaboration grafted into the body hole of
   the one above, and a module's value its members' bindings, in order,
   in its node. The client cuts the pieces (EvalSplit); this half, which
   the worker links, is language-only */
open Language;

/* a piece's identity across requests */
[@deriving (show({ with_path: false }), sexp, yojson)]
type key =
  | Item(Id.t) /* a definition, by its rep id */
  | Roots(Id.t) /* the root entries of the members of the item with this id */
  | TopRoots(Id.t) /* a program's top-level root entries, by its term's id */
  | Targets(Id.t) /* a program's probe targets, by its term's id */
  | Node(Id.t) /* a module value's node, by the module's id */
  | Whole(Id.t); /* a program in one piece, by its term's id */

/* a piece's content hash: its bytes under two seeds, and their length
   (about 60 bits). a collision is not detected: the worker would take
   the piece it holds for the colliding one and evaluate that */
[@deriving (show({ with_path: false }), sexp, yojson)]
type hash = (int, int, int);

let hash_of: string => hash;

/* an eval-info entry's elab_term: its own, or one of its item's terms
   that the worker rebuilds when it composes the program */
[@deriving (show({ with_path: false }), sexp, yojson)]
type elab =
  | Inline(Exp.t)
  | Graft /* the item's elaboration, the items below grafted in */
  | Own /* the item's elaboration, its nested value in place */
  | Nested /* a split item's nested value */
  | Value; /* the module value a node piece finishes */

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  id: Id.t,
  elab,
  co_ctx: CoCtx.t,
  probe_targets: EvalInfo.probe_targets,
};

/* a definition: its elaboration, a hole for its body (and, when its
   members are pieces of their own, for its nested value), and the eval
   info it owns. a module's member also has its binding as the module's
   value holds it (its hollow is its module of it); a type member, which
   the value drops, has none */
[@deriving (show({ with_path: false }), sexp, yojson)]
type item = {
  hollow: Exp.t,
  hole: option(Id.t), /* None: a chain's tail */
  entries: list(entry),
  binding: option(Mod.t),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type content =
  | Item(item)
  /* a chain's root entries, per item: each one's uses are most of the
     next one's, which only a piece of their own keeps shared */
  | Roots(list((Id.t, list(entry))))
  | Targets(Sample.targets)
  /* a module value's node: the module's annotation (its ids), and a Mod
     root's own entries */
  | Node(IdTagged.IdTag.t, list(entry))
  | Whole(Exp.t, EvalInfo.t);

let encode: content => string;
/* Raises on bytes that are no content. */
let decode: string => content;

[@deriving (show({ with_path: false }), sexp, yojson)]
type slot = {
  key,
  hash,
};

/* how a split item's nested value comes of its members' chain */
[@deriving (show({ with_path: false }), sexp, yojson)]
type finish =
  | Chain /* the chain itself (a let-chain member) */
  /* a module's value: its members' bindings in the node this piece
     holds (DefStatics.module_elab) */
  | ModuleValue(slot);

[@deriving (show({ with_path: false }), sexp, yojson)]
type node = {
  slot,
  members: option((finish, chain)),
}
and chain = {
  items: list(node),
  roots: slot,
};

/* every piece of a program, in order */
[@deriving (show({ with_path: false }), sexp, yojson)]
type layout =
  | Pieces({
      chain,
      finish, /* the top chain to the program */
      targets: slot,
    })
  | Whole(slot);

/* a program as the client holds it: its layout and its pieces' bytes */
[@deriving (show({ with_path: false }), sexp, yojson)]
type program = {
  layout,
  pieces: list((hash, string)),
};

/* Every piece a layout names. */
let slots: layout => list(slot);

/* A layout or its pieces don't fit together. */
exception Malformed(string);

/* A split member's binding, its nested value as the definition. */
let plug_binding: (Mod.t, Exp.t) => Mod.t;

/* The layout's program, its pieces from [piece]; Error: the keys of the pieces
   it lacks. */
let assemble:
  (~piece: hash => option(content), layout) =>
  result((Exp.t, EvalInfo.t), list(key));
