open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type binding('a) = (Var.t, 'a);

type t('a) =
  | Empty
  | E({
      id: Id.t,
      binding: binding('a),
      prev_env: t('a),
      cached_search_tree: Maps.StringMap.t('a),
    })
  | Fact({
      id: Id.t,
      fact: (Id.t, 'a),
      prev_env: t('a),
      cached_search_tree: Maps.StringMap.t('a),
    });

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type serialized_t'('a, 'b) =
  | EmptyS
  | ES({
      id: Id.t,
      binding: (Var.t, 'a),
      prev_env: 'b,
    })
  | FactS({
      id: Id.t,
      fact: (Id.t, 'a),
      prev_env: 'b,
    });

let search_tree =
  fun
  | Empty => Maps.StringMap.empty
  | E({ cached_search_tree, _ })
  | Fact({ cached_search_tree, _ }) => cached_search_tree;

let extend = (type a, ~id=Id.mk(), env: t(a), (v: Var.t, x: a)): t(a) => {
  E({
    id,
    binding: (v, x),
    prev_env: env,
    cached_search_tree:
      Maps.StringMap.set(search_tree(env), ~key=v, ~data=x),
  });
};

let extend_fact = (~id=Id.mk(), env: t('a), fact: (Id.t, 'a)): t('a) =>
  Fact({
    id,
    fact,
    prev_env: env,
    cached_search_tree: search_tree(env),
  });

let sexp_of_serialized_t' = (f_a, f_b, x) =>
  Util.StructureShareSexp.structure_share_sexp_of_t(
    (x: serialized_t'('a, 'b)) =>
      switch (x) {
      | EmptyS => Id.invalid
      | ES(e) => e.id
      | FactS(e) => e.id
      },
    sexp_of_serialized_t'(f_a, f_b),
    x,
  );

let serialized_t'_of_sexp = (f_a, f_b) =>
  Util.StructureShareSexp.structure_share_t_of_sexp(
    serialized_t'_of_sexp(f_a, f_b),
  );

[@deriving (show({ with_path: false }), sexp, yojson)]
type serialized_t('a) =
  | A(serialized_t'('a, serialized_t('a)));

let rec serialized_of_t = (env: t('a)): serialized_t('a) => {
  switch (env) {
  | Empty => A(EmptyS)
  | E(e) =>
    A(
      ES({
        id: e.id,
        binding: e.binding,
        prev_env: serialized_of_t(e.prev_env),
      }),
    )
  | Fact(e) =>
    A(
      FactS({
        id: e.id,
        fact: e.fact,
        prev_env: serialized_of_t(e.prev_env),
      }),
    )
  };
};

let rec t_of_serialized = (serialized: serialized_t('a)): t('a) => {
  switch (serialized) {
  | A(EmptyS) => Empty
  | A(ES(e)) =>
    let (v, x) = e.binding;
    extend(~id=e.id, t_of_serialized(e.prev_env), (v, x));
  | A(FactS(e)) =>
    extend_fact(~id=e.id, t_of_serialized(e.prev_env), e.fact)
  };
};

let pp = (a: (Format.formatter, 'a) => unit, b: Format.formatter, t: t('a)) =>
  t |> serialized_of_t |> pp_serialized_t(a, b);
let sexp_of_t = (a: 'a => Sexplib.Sexp.t, t: t('a)) =>
  t |> serialized_of_t |> sexp_of_serialized_t(a);
let t_of_sexp = (a: Sexplib.Sexp.t => 'a, sexp: Sexplib.Sexp.t) =>
  sexp |> serialized_t_of_sexp(a) |> t_of_serialized;
let yojson_of_t = (a: 'a => Yojson.Safe.t, t: t('a)) =>
  t |> serialized_of_t |> yojson_of_serialized_t(a);
let t_of_yojson = (a: Yojson.Safe.t => 'a, yojson: Yojson.Safe.t) =>
  yojson |> serialized_t_of_yojson(a) |> t_of_serialized;

let id_equal = (x: t('a), y: t('a)) =>
  switch (x, y) {
  | (Empty, Empty) => true
  | (
      E({ id: id1, _ }) | Fact({ id: id1, _ }),
      E({ id: id2, _ }) | Fact({ id: id2, _ }),
    ) =>
    Id.equal(id1, id2)
  | (Empty, E(_) | Fact(_))
  | (E(_) | Fact(_), Empty) => false
  };

let equal = _ => id_equal;

let empty = Empty;

let add_bindings = (type a, env: t(a), bindings: list(binding(a))): t(a) =>
  List.fold_left(~f=extend, ~init=env, bindings);

let of_bindings = (type a, bindings: list(binding(a))): t(a) =>
  add_bindings(empty, bindings);

/* Only the original object has the same occurrences. Substitution may
   also reuse a copy of the same serialized environment by identity. */
type memo('a, 'b) = {
  same: (t('a), t('a)) => bool,
  mutable copies: Id.Map.t(list((t('a), t('b)))),
};
let memo = (~same) => {
  same,
  copies: Id.Map.empty,
};

/* Walk back to the nearest shared prefix, then extend it oldest first.
   The chain can be much longer than the call stack. Each rebuilt node
   needs its own identity for serialization. */
let map = (~memo=?, f: 'a => 'b, env: t('a)): t('b) => {
  let rebuild = (prefix, pending) =>
    List.fold(
      pending,
      ~init=prefix,
      ~f=(prefix, (id, original)) => {
        let copy =
          switch (original) {
          | E({ binding: (x, v), _ }) => extend(prefix, (x, f(v)))
          | Fact({ fact: (x, v), _ }) => extend_fact(prefix, (x, f(v)))
          | Empty => assert(false) /* never pending */
          };
        Option.iter(memo, ~f=m =>
          m.copies =
            Id.Map.add_multi(m.copies, ~key=id, ~data=(original, copy))
        );
        copy;
      },
    );
  let rec go = (pending, env) =>
    switch (env) {
    | Empty => rebuild(Empty, pending)
    | E({ id, prev_env, _ })
    | Fact({ id, prev_env, _ }) =>
      let found =
        Option.bind(memo, ~f=m =>
          List.Assoc.find(
            Id.Map.find_multi(m.copies, id),
            env,
            ~equal=m.same,
          )
        );
      switch (found) {
      | Some(prefix) => rebuild(prefix, pending)
      | None => go([(id, env), ...pending], prev_env)
      };
    };
  go([], env);
};

let rec fold = (f: ((Var.t, 'a), 'b) => 'b, init: 'b, env: t('a)): 'b =>
  switch (env) {
  | Empty => init
  | E({ binding, prev_env, _ }) => fold(f, f(binding, init), prev_env)
  | Fact({ prev_env, _ }) => fold(f, init, prev_env)
  };

let lookup = (env: t('a), v: Var.t): option('a) =>
  switch (env) {
  | Empty => None
  | E({ binding: (name, x), cached_search_tree, _ }) =>
    String.equal(name, v)
      ? Some(x) : Maps.StringMap.find(cached_search_tree, v)
  | Fact({ cached_search_tree, _ }) =>
    Maps.StringMap.find(cached_search_tree, v)
  };

let rec lookup_fact = (env: t('a), id: Id.t): option('a) =>
  switch (env) {
  | Empty => None
  | Fact({ fact: (fact, statement), _ }) when Id.equal(fact, id) =>
    Some(statement)
  | E({ prev_env, _ })
  | Fact({ prev_env, _ }) => lookup_fact(prev_env, id)
  };

let of_list = (type a, lst: list(binding(a))): t(a) =>
  List.fold_left(~f=extend, ~init=empty, lst);

let to_list = (type a, env: t(a)): list(binding(a)) =>
  fold((binding, acc) => [binding, ...acc], [], env);
