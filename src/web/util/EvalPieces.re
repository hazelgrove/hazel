/* An eval request in pieces, one per definition (a DefStatics item: a
   top-level item or a module's member), so the main thread encodes and
   posts only what changed and the worker composes the program the way
   DefStatics did: each item's elaboration grafted into the body hole of
   the one above, and a module's value its members' bindings, in order,
   in its node. The client cuts the pieces (EvalSplit); this half, which
   the worker links, is language-only */
open Util;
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

let hash_of = (bytes: string): hash => (
  Stdlib.Hashtbl.seeded_hash(17, bytes),
  Stdlib.Hashtbl.seeded_hash(31, bytes),
  String.length(bytes),
);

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

let encode = (c: content): string => Marshal.to_string(c, []);
let decode = (bytes: string): content => Marshal.from_string(bytes, 0);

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

let slots = (layout: layout): list(slot) => {
  let finish = (f: finish, acc) =>
    switch (f) {
    | Chain => acc
    | ModuleValue(s) => [s, ...acc]
    };
  let rec chain = (c: chain, acc) =>
    List.fold_left(
      ~f=
        (acc, n: node) => {
          let acc = [n.slot, ...acc];
          switch (n.members) {
          | Some((f, c)) => chain(c, finish(f, acc))
          | None => acc
          };
        },
      ~init=[c.roots, ...acc],
      c.items,
    );
  switch (layout) {
  | Pieces({ chain: c, finish: f, targets }) =>
    chain(c, finish(f, [targets]))
  | Whole(s) => [s]
  };
};

/* the worker's half: a layout's program from the pieces it holds */

exception Malformed(string);

/* a split member's binding: its nested value as the definition */
let plug_binding = (binding: Mod.t, nested: Exp.t): Mod.t => {
  ...binding,
  term:
    switch (binding.term) {
    | ModLet(p, _) => ModLet(p, nested)
    | ModExp(_) => ModExp(nested)
    | ModVal(x, _) => ModVal(x, nested)
    | _ => raise(Malformed("a split member's binding binds nothing"))
    },
};

/* a split item's elaboration: its nested value at its let's definition,
   or, a member's (its module of it), in its binding */
let plug = (hollow: Exp.t, nested: Exp.t): Exp.t =>
  switch (hollow.term) {
  | Let(p, _, body) => {
      ...hollow,
      term: Let(p, nested, body),
    }
  | Module([binding]) => {
      ...hollow,
      term: Module([plug_binding(binding, nested)]),
    }
  | _ => raise(Malformed("a split item's elaboration is not a let"))
  };

/* an item's terms, which its entries refer to */
type built = {
  graft: Exp.t,
  own: Exp.t,
  nested: option(Exp.t),
};

let resolve = (b: built, e: entry): EvalInfo.entry => {
  elab_term:
    switch (e.elab) {
    | Inline(x) => x
    | Graft => b.graft
    | Own => b.own
    | Nested =>
      switch (b.nested) {
      | Some(v) => v
      | None => raise(Malformed("a nested value on an unsplit item"))
      }
    | Value => raise(Malformed("a module value outside its node"))
    },
  co_ctx: e.co_ctx,
  probe_targets: e.probe_targets,
};

let add_entries = (b: built, entries: list(entry), map) =>
  List.fold_left(
    ~f=(map, e: entry) => Id.Map.set(map, ~key=e.id, ~data=resolve(b, e)),
    ~init=map,
    entries,
  );

/* [layout]'s program, its pieces from [piece]; Error: the keys of
   pieces it lacks */
let assemble =
    (~piece: hash => option(content), layout: layout)
    : result((Exp.t, EvalInfo.t), list(key)) => {
  let missing =
    List.filter_map(
      ~f=(s: slot) => Option.is_some(piece(s.hash)) ? None : Some(s.key),
      slots(layout),
    );
  let get = (s: slot): content =>
    switch (piece(s.hash)) {
    | Some(c) => c
    | None => raise(Malformed("a piece went missing"))
    };
  /* and the node's entries, which read the value */
  let finish_with = (f: finish, top: Exp.t, bindings: list(Mod.t), map) =>
    switch (f) {
    | Chain => (top, map)
    | ModuleValue(s) =>
      switch (get(s)) {
      | Node(annotation, entries) =>
        let value: Exp.t = {
          annotation,
          term: Module(bindings),
        };
        (
          value,
          List.fold_left(
            ~f=
              (map, e: entry) =>
                Id.Map.set(
                  map,
                  ~key=e.id,
                  ~data=
                    EvalInfo.{
                      elab_term:
                        switch (e.elab) {
                        | Value => value
                        | Inline(x) => x
                        | Graft
                        | Own
                        | Nested =>
                          raise(Malformed("a node entry of an item's term"))
                        },
                      co_ctx: e.co_ctx,
                      probe_targets: e.probe_targets,
                    },
                ),
            ~init=map,
            entries,
          ),
        );
      | Item(_)
      | Roots(_)
      | Targets(_)
      | Whole(_) => raise(Malformed("a module's node piece holds no node"))
      }
    };
  /* bottom up, as DefStatics sums a chain: the top item's graft, and the
     items' bindings in order */
  let rec compose = (c: chain, map) => {
    let (top, bindings, built, map) =
      List.fold_left(
        ~f=
          ((below, bindings, built, map), n: node) => {
            let it =
              switch (get(n.slot)) {
              | Item(it) => it
              | Roots(_)
              | Targets(_)
              | Node(_)
              | Whole(_) => raise(Malformed("an item's piece holds no item"))
              };
            let (own, nested, binding, map) =
              switch (n.members) {
              | None => (it.hollow, None, it.binding, map)
              | Some((f, members)) =>
                let (top, inner, map) = compose(members, map);
                let (v, map) = finish_with(f, top, inner, map);
                (
                  plug(it.hollow, v),
                  Some(v),
                  Option.map(it.binding, ~f=b => plug_binding(b, v)),
                  map,
                );
              };
            let graft =
              switch (it.hole, below) {
              | (Some(h), Some(b)) =>
                switch (Exp.graft_spine(h, b, own)) {
                | Some(g) => g
                | None => raise(Malformed("a body hole off the spine"))
                }
              | (None, _) => own
              | (Some(_), None) =>
                raise(Malformed("a hole with nothing below"))
              };
            let b = {
              graft,
              own,
              nested,
            };
            let id =
              switch (n.slot.key) {
              | Item(id) => id
              | Roots(_)
              | TopRoots(_)
              | Targets(_)
              | Node(_)
              | Whole(_) => raise(Malformed("an item's key is no item's"))
              };
            (
              Some(graft),
              switch (binding) {
              | Some(binding) => [binding, ...bindings]
              | None => bindings
              },
              Id.Map.set(built, ~key=id, ~data=b),
              add_entries(b, it.entries, map),
            );
          },
        ~init=(None, [], Id.Map.empty, map),
        List.rev(c.items),
      );
    let map =
      switch (get(c.roots)) {
      | Roots(per_item) =>
        List.fold_left(
          ~f=
            (map, (id, entries)) =>
              switch (Id.Map.find(built, id)) {
              | Some(b) => add_entries(b, entries, map)
              | None => raise(Malformed("root entries of no item"))
              },
          ~init=map,
          per_item,
        )
      | Item(_)
      | Targets(_)
      | Node(_)
      | Whole(_) => raise(Malformed("a chain's roots piece holds no roots"))
      };
    switch (top) {
    | Some(top) => (top, bindings, map)
    | None => raise(Malformed("an empty chain"))
    };
  };
  switch (missing, layout) {
  | ([_, ..._], _) => Error(missing)
  | ([], Whole(s)) =>
    switch (get(s)) {
    | Whole(expr, info) => Ok((expr, info))
    | Item(_)
    | Roots(_)
    | Targets(_)
    | Node(_) => raise(Malformed("a whole program's piece holds no program"))
    }
  | ([], Pieces({ chain, finish, targets })) =>
    let (top, bindings, statics) = compose(chain, Id.Map.empty);
    let targets =
      switch (get(targets)) {
      | Targets(t) => t
      | Item(_)
      | Roots(_)
      | Node(_)
      | Whole(_) => raise(Malformed("a targets piece holds no targets"))
      };
    let (program, statics) = finish_with(finish, top, bindings, statics);
    Ok((
      program,
      {
        statics,
        targets,
      },
    ));
  };
};
