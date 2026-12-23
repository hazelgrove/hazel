open Util;
module StringMap = Maps.StringMap;

/* Co-contexts:

   A typing co-context (dual to a typing context), is a map between
   variable names and a list of that variable's uses within some scope.
   For each use, we retain the unique id and expected type of the use site.
   The co-ctx, along with the ctx, can be used to determine free and unused variables.

   The following definitions are useful:

   1. A locally free variable (in an expression) is one
      that occurs in the co_ctx of that expression.
   2. A global free variable (in the program) is one that
      occurs in the co_ctx but not the ctx of some expression
   3. A locally unused variable (in an expression) is one that
      occurs in the ctx but not the co-ctx of that expression
   4. A global unused variable (in the program) is one that
      occurs in the ctx but not the co_ctx of some expression

   The following theorems should hold:

   A. To determine if a variable is globally free, it suffices to consider
      expressions which are variable references (locus of ctx lookups)
   B. To determine if a variable is globally unused, it suffices to consider
      expressions which are the bodies of binding forms (locus of ctx extensions)

   */

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  id: Id.t,
  expected_ty: Typ.t,
};

/* The uses of each variable within some scope, including their type demands. A
   map, as the scope of a program's first definition is all of the rest. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  uses: StringMap.t(list(entry)),
  /* how many names have some, for [both] */
  names: int,
};

let empty: t = {
  uses: StringMap.empty,
  names: 0,
};

let to_list = ({ uses, _ }: t): list((Var.t, list(entry))) =>
  StringMap.to_alist(uses);

let is_empty = ({ names, _ }: t): bool => names == 0;

let lookup = ({ uses, _ }: t, name: Var.t): option(list(entry)) =>
  StringMap.find(uses, name);
let contains = ({ uses, _ }: t, name: Var.t): bool =>
  StringMap.mem(uses, name);
let names = ({ uses, _ }: t): list(Var.t) => StringMap.keys(uses);

let of_uses = (uses: StringMap.t(list(entry))): t => {
  uses,
  names: StringMap.length(uses),
};
let filter_names = (pred: Var.t => bool, { uses, names }: t): t => {
  Work.step(names);
  of_uses(StringMap.filter_keys(uses, ~f=pred));
};
let filter_uses = (pred: entry => bool, { uses, names }: t): t => {
  Work.step(names);
  of_uses(
    StringMap.filter_map(uses, ~f=entries =>
      switch (List.filter(entries, ~f=pred)) {
      | [] => None
      | [_, ..._] as entries => Some(entries)
      }
    ),
  );
};

let without = (bound: list(Var.t), co_ctx: t): t =>
  List.fold_left(
    bound,
    ~init=co_ctx,
    ~f=({ uses, names } as co_ctx, name) => {
      Work.step(1);
      contains(co_ctx, name)
        ? {
          uses: StringMap.remove(uses, name),
          names: names - 1,
        }
        : co_ctx;
    },
  );

let mk = (ctx_before: Ctx.t, ctx_after, co_ctx: t): t => {
  without(
    Ctx.added(ctx_after, ctx_before)
    |> List.filter_map(
         ~f=
           fun
           | Ctx.VarEntry({ name, _ }) => Some(TyVar.written(name))
           | ConstructorEntry(_)
           | TVarEntry(_)
           | LivelitEntry(_) => None,
       ),
    co_ctx,
  );
};

/* The uses of [a], then those of [b]. The one with fewer names goes into the
   other: a definition's uses into those of all that follows. */
let both = (a: t, b: t): t => {
  let into = (large: t, small: t, ~f) => {
    Work.step(small.names);
    StringMap.fold(
      small.uses,
      ~init=large,
      ~f=(~key as name, ~data as entries, { uses, names }) =>
      switch (StringMap.find(uses, name)) {
      | None => {
          uses: StringMap.set(uses, ~key=name, ~data=entries),
          names: names + 1,
        }
      | Some(more) => {
          uses: StringMap.set(uses, ~key=name, ~data=f(more, entries)),
          names,
        }
      }
    );
  };
  a.names < b.names
    ? into(b, a, ~f=(of_b, of_a) => of_a @ of_b)
    : into(a, b, ~f=(of_a, of_b) => of_a @ of_b);
};
/* Merge co-contexts, combining entry lists for the same variable name. */
let union = (co_ctxs: list(t)): t =>
  List.fold_left(~f=both, ~init=empty, co_ctxs);

let singleton = (name, id, expected_ty): t => {
  uses:
    StringMap.singleton(
      name,
      [
        {
          id,
          expected_ty,
        },
      ],
    ),
  names: 1,
};

let meet: (Ctx.t, list(entry)) => Typ.t = (ctx, entries) => {
  let expected_tys = List.map(~f=entry => entry.expected_ty, entries);
  switch (
    Typ.meet_all(~empty=Unknown(Internal) |> Typ.fresh, ctx, expected_tys)
  ) {
  | None => Unknown(Internal) |> Typ.fresh
  | Some(ty) => ty
  };
};

let contains_hole = (co_ctx: t): bool => contains(co_ctx, "$hole");

let has_any = (co_ctx: t, vs: list(Var.t)): bool =>
  List.exists(~f=v => contains(co_ctx, v), vs);

let of_bindings = (bindings: Binding.s): t =>
  union(
    List.map(
      ~f=
        (b: Binding.t) =>
          singleton(b.name, b.id, Typ.fresh(Unknown(Internal))),
      bindings,
    ),
  );
