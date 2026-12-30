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

[@deriving (show({ with_path: false }), sexp, yojson)]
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
[@deriving (show({ with_path: false }), sexp, yojson)]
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
          Option.is_none(Ctx.lookup_var(added_bindings, name)),
        co_ctx.uses,
      ),
  };
};

/* Use union when the caller needs all the use sites of each name.
   Names in reverse order of first use, each name's uses in source order.
   Index the groups for this union only. Looking up each name in the list
   would take quadratic work at every let around a module's exports. */
let union = (co_ctxs: list(t)): t => {
  let has_hole = List.exists(co_ctxs, ~f=c => c.has_hole);
  let non_empty =
    List.filter_map(co_ctxs, ~f=c =>
      switch (c.uses) {
      | [] => None
      | [_, ..._] as uses => Some(uses)
      }
    );
  let uses =
    switch (non_empty) {
    | [] => []
    /* Preserve physical identity for a single one-binding co-context so
       IncrEval.extension can recognize shared tails across nested lets. */
    | [[_] as single] => single
    | [_, ..._] =>
      switch (List.concat(non_empty)) {
      | ([] | [_]) as ctx => ctx
      | [_, _, ..._] as bindings =>
        module Index = Stdlib.Hashtbl;
        let groups = Index.create(List.length(bindings));
        let names = ref([]);
        List.iter(bindings, ~f=((name, entries)) =>
          switch (Index.find_opt(groups, name)) {
          | Some(uses) => uses := [entries, ...uses^]
          | None =>
            let uses = ref([entries]);
            Index.add(groups, name, uses);
            names := [(name, uses), ...names^];
          }
        );
        List.map(names^, ~f=((name, uses)) =>
          switch (uses^) {
          | [entries] => (name, entries)
          | ([] | [_, _, ..._]) as many => (
              name,
              List.concat(List.rev(many)),
            )
          }
        );
      }
    };
  {
    uses,
    has_hole,
  };
};

/* For Info.program, collect just the names with empty use lists, sharing
   the very same list tail across successive calls so IncrEval.project
   can recognize it by physical equality. */
let program_names = (extra: t) => {
  module Index = Stdlib.Hashtbl;
  let seen = Index.create(16);
  let names: ref(VarMap.t_(list(entry))) = ref([]);
  let item = ref(0);
  (local: t) => {
    incr(item);
    let missing = ref(Index.length(seen));
    let visit = ((name, _)) =>
      switch (Index.find_opt(seen, name)) {
      | None =>
        Index.add(seen, name, ref(item^));
        names := [(name, []), ...names^];
      | Some(last) =>
        if (last^ != item^) {
          last := item^;
          decr(missing);
        }
      };
    List.iter(extra.uses, ~f=visit);
    List.iter(local.uses, ~f=visit);
    if (missing^ != 0) {
      names :=
        List.filter(
          names^,
          ~f=((name, _)) => {
            let keep = (Index.find(seen, name))^ == item^;
            if (!keep) {
              Index.remove(seen, name);
            };
            keep;
          },
        );
    };
    {
      uses: names^,
      has_hole: extra.has_hole || local.has_hole,
    };
  };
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

let meet: (Ctx.t, list(entry)) => Typ.t = (ctx, entries) => {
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
