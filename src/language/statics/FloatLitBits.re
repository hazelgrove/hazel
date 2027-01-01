open Util;

/* Collects `FloatUtil.bits` of every float literal reachable from a statics
   memo key, consing onto an accumulator: a read-only fold, so it allocates
   one cons cell per float and nothing per syntax node.

   TermFold matches every constructor of each sort, including those that
   can hold floats in their types or environments.

   Environments are persistent lists whose bindings hold closures over
   earlier suffixes of the same list, so walking every closure's environment
   in full re-walks the shared suffixes: a chain of n closures, each over the
   environment holding the previous one, costs 2^n. So each environment node
   is walked at most once per key: `seen` maps an env node's id to the nodes
   already walked with that id (compared by physical identity, so a
   structurally equal but unshared copy, or one that reuses an id, is still
   walked), and reaching a walked node again stops there, as its whole
   `prev_env` suffix has been walked too. Every env node reached also leaves
   an entry in `envs` (-1 if walked, else the index of the walk that covered
   it), so two keys that share differently get different `envs` and so never
   alias, and keys with equal `envs` take the same path and so get `bits`
   aligned float for float. */

type acc = {
  bits: list(int64),
  envs: list(int),
  walked: int,
  seen: Id.Map.t(list((Environment.t(TermBase.exp_t), int))),
  seen_typs: ObjectTable.t(TermBase.typ_t, int),
  seen_parts: ObjectTable.t(Known.parts, int),
};

type t = {
  bits: list(int64),
  envs: list(int),
};

let atom = (acc: acc, a: Atom.t) =>
  switch (a) {
  | Float(x) => {
      ...acc,
      bits: [FloatUtil.bits(x), ...acc.bits],
    }
  | Int(_)
  | SInt(_)
  | Nat(_)
  | Bool(_)
  | String(_) => acc
  };

let rec environment = (exp, acc: acc, env: Environment.t(TermBase.exp_t)) =>
  switch (env) {
  | Empty => acc
  | E({ id, binding: (_, e), prev_env, cached_search_tree: _ })
  | Fact({ id, fact: (_, e), prev_env, cached_search_tree: _ }) =>
    switch (
      List.find(Id.Map.find_multi(acc.seen, id), ~f=((walked, _)) =>
        phys_equal(walked, env)
      )
    ) {
    | Some((_, k)) => {
        ...acc,
        envs: [k, ...acc.envs],
      }
    | None =>
      let acc = {
        ...acc,
        envs: [(-1), ...acc.envs],
        walked: acc.walked + 1,
        seen: Id.Map.add_multi(acc.seen, ~key=id, ~data=(env, acc.walked)),
      };
      environment(exp, exp(acc, e), prev_env);
    }
  };

/* A repeated part of a hidden value can carry a signed zero. As for a
   shared type, record which visit supplied it. Listing unique paths alone
   would give [a,b,a] and [a,b,b] the same key. */
let once = (table, acc: acc, node, visit) =>
  switch (ObjectTable.find(table, node)) {
  | Some(k) => {
      ...acc,
      envs: [k, ...acc.envs],
    }
  | None =>
    ObjectTable.set(table, node, acc.walked);
    visit({
      ...acc,
      envs: [(-1), ...acc.envs],
      walked: acc.walked + 1,
    });
  };

/* An expanded type can still be shown by a name like Tag(f(-0.0).T).
   Its arguments matter even if the expansion never uses its parameter. */
let metadata_may_hold_terms =
  TypWalk.somewhere(~in_names=true, (t: TermBase.typ_t) =>
    switch (t.term) {
    /* TypWalk.parts stops at erasure. Let the fold check the retained
       path itself, since its type arguments can still have names. */
    | Unknown(Erased(_)) => true
    /* Any type can carry a name, independently of its constructor. */
    | _ => List.exists(TypWalk.in_names_of(t), ~f=TermBase.holds_other_terms)
    }
  );

let rec typ = (children, acc: acc, t) =>
  if (TermBase.holds_other_terms(t) || metadata_may_hold_terms(t)) {
    once(
      acc.seen_typs,
      acc,
      t,
      a => {
        let a =
          List.fold(TypWalk.in_names_of(t), ~init=a, ~f=typ(children));
        children(a, t);
      },
    );
  } else {
    acc;
  };

let rec known = (typ, acc: acc, { at, parts }: Known.t) => {
  let acc = Option.fold(at, ~init=acc, ~f=typ);
  let visit = once(acc.seen_parts, acc, parts);
  switch (parts) {
  | Nothing => acc
  | Entries(ks) => visit(a => List.fold(ks, ~init=a, ~f=known(typ)))
  | Members(ks) =>
    visit(a => List.fold(ks, ~init=a, ~f=(a, (_, k)) => known(typ, a, k)))
  | Result(k)
  | Elements(k) => visit(a => known(typ, a, k))
  };
};

module Walk =
  TermFold.Make({
    type nonrec acc = acc;
    let atom = atom;
    let enter = (_, _) => true;
    let typ = typ;
    let known = known;
    let selection = (typ, acc, l: TermBase.label_t) =>
      switch (l.annotation.checked) {
      | SelectedAt(owner) => typ(acc, owner)
      | Unchecked
      | Selected
      | Exports(_) => acc
      };
    let constructor = (typ, acc, t) =>
      Option.fold(Option.join(t), ~init=acc, ~f=typ);
    let environment = environment;
    let items = (f, acc, items) => List.fold(items, ~init=acc, ~f);
    let item = (acc, _) => acc;
  });

open Walk;

let ctx_entry = (acc, entry: Ctx.entry) =>
  switch (entry) {
  | TheoremEntry({ prop, _ }) => exp(acc, prop)
  | VarEntry({ typ: t, known: k, _ }) => known(typ, typ(acc, t), k)
  | ConstructorEntry({ typ: t, _ }) => typ(acc, t)
  | TVarEntry({ kind: Singleton(t), _ }) => typ(acc, t)
  | TVarEntry({ kind: Abstract | Called(_), _ }) => acc
  | LivelitEntry({
      model_t,
      model_default,
      expansion_t,
      action_t,
      name: _,
      id: _,
      expand: _,
      update: _,
      view: _,
      size: _,
    }) =>
    typ(typ(exp(typ(acc, model_t), model_default), expansion_t), action_t)
  };

let ctx = (acc, ctx: Ctx.t) => list(ctx_entry, acc, ctx.entries);

let of_key = (~ana: TermBase.typ_t, ~ctx as c: Ctx.t, e: TermBase.exp_t): t => {
  let init = {
    bits: [],
    envs: [],
    walked: 0,
    seen: Id.Map.empty,
    seen_typs: ObjectTable.create(),
    seen_parts: ObjectTable.create(),
  };
  let { bits, envs, walked: _, seen: _, seen_typs: _, seen_parts: _ } =
    exp(ctx(typ(init, ana), c), e);
  {
    bits,
    envs,
  };
};

let has_signed_zero = ({ bits, envs: _ }: t): bool =>
  List.exists(bits, ~f=b =>
    Int64.equal(b, FloatUtil.bits(0.0))
    || Int64.equal(b, FloatUtil.bits(-0.0))
  );
