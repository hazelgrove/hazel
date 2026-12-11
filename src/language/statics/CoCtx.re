open Util;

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

[@deriving (show({with_path: false}), sexp, yojson)]
type entry = {
  id: Id.t,
  expected_ty: Typ.t,
};

/* `uses` maps each free variable to the list of its uses within some scope,
   including their type demands. `has_hole` records whether the scope contains
   a hole, which might later be filled with a use of any variable in scope;
   binders above a hole are therefore not warned about as unused. `mk`
   deliberately keeps `has_hole` when it removes a binder's names from `uses`:
   the hole may be filled with any name, including the binder's own, so the
   hole stays visible to every enclosing binder too. */
[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  uses: VarMap.t_(list(entry)),
  has_hole: bool,
};

let empty: t = {
  uses: VarMap.empty,
  has_hole: false,
};

let hole: t = {
  uses: VarMap.empty,
  has_hole: true,
};

let mk = (ctx_before: Ctx.t, ctx_after, co_ctx: t): t => {
  let added_bindings = Ctx.added_bindings(ctx_after, ctx_before);
  {
    ...co_ctx,
    uses:
      VarMap.filter(
        ((name, _)) =>
          switch (Ctx.lookup_var(added_bindings, name)) {
          | None => true
          | Some(_) => false
          },
        co_ctx.uses,
      ),
  };
};

/* Merge co-contexts, combining entry lists for the same variable name. */
let union: list(t) => t =
  co_ctxs => {
    List.fold_left(
      ~f=
        (acc, co_ctx) =>
          {
            uses:
              List.fold_left(
                ~f=
                  (acc, (name, entries)) =>
                    if (VarMap.contains(acc, name)) {
                      VarMap.update(acc, name, existing => existing @ entries);
                    } else {
                      VarMap.extend(acc, (name, entries));
                    },
                ~init=acc.uses,
                co_ctx.uses,
              ),
            has_hole: acc.has_hole || co_ctx.has_hole,
          },
      ~init=empty,
      co_ctxs,
    );
  };

let singleton = (name, id, expected_ty): t => {
  uses: [
    (
      name,
      [
        {
          id,
          expected_ty,
        },
      ],
    ),
  ],
  has_hole: false,
};

let meet: (Ctx.t, list(entry)) => Typ.t =
  (ctx, entries) => {
    let expected_tys = List.map(~f=entry => entry.expected_ty, entries);
    switch (
      Typ.meet_all(~empty=Unknown(Internal) |> Typ.fresh, ctx, expected_tys)
    ) {
    | None => Unknown(Internal) |> Typ.fresh
    | Some(ty) => ty
    };
  };

let contains = (co_ctx: t, v: Var.t): bool =>
  VarMap.contains(co_ctx.uses, v);

let has_any = (co_ctx: t, vs: list(Var.t)): bool => {
  List.exists(~f=contains(co_ctx), vs);
};

let of_bindings = (bindings: Binding.s): t => {
  uses:
    List.map(
      ~f=
        (b: Binding.t) =>
          (
            b.name,
            [
              {
                id: b.id,
                expected_ty: Typ.fresh(Unknown(Internal)),
              },
            ],
          ),
      bindings,
    ),
  has_hole: false,
};
