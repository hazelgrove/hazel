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

/* Each co-context entry is a list of the uses of a variable
   within some scope, including their type demands */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Maps.StringMap.t(list(entry));

module Names = Maps.StringMap;

let equal = (a: t, b: t) =>
  phys_equal(a, b)
  || Names.equal(
       List.equal((x: entry, y: entry) =>
         phys_equal(x, y)
         || Id.equal(x.id, y.id)
         && FloatLitBits.same_type(x.expected_ty, y.expected_ty)
       ),
       a,
       b,
     );

let empty: t = Names.empty;
let to_list = (t: t) => Names.to_alist(t);
let contains = (t: t, name) => Names.mem(t, name);
let filter = (keep, t: t) =>
  Names.filteri(t, ~f=(~key, ~data) => keep((key, data)));
let uses = (t: t, name) => Option.value(Names.find(t, name), ~default=[]);

/* Only the variables just bound leave the co-context. Most scopes
   consume one name, however many other names remain live. */
let mk = (ctx_before: Ctx.t, ctx_after, co_ctx: t): t =>
  if (Names.is_empty(co_ctx)) {
    co_ctx;
  } else {
    let added = Ctx.added_bindings(ctx_after, ctx_before);
    Ctx.get_var_entries(added)
    |> List.fold(
         ~init=co_ctx,
         ~f=(c, v: Ctx.var_entry) => {
           let name = TyVar.written(v.name);
           /* A path root alone binds the name only in a type. */
           contains(c, name) && Option.is_some(Ctx.lookup_var(added, name))
             ? Names.remove(c, name) : c;
         },
       );
  };

/* Merge the smaller tree into the larger. Keep uses of the same
   name in traversal order, including when the right tree is larger. */
let union = (co_ctxs: list(t)): t =>
  List.fold_right(co_ctxs, ~init=empty, ~f=(a, b) =>
    Names.merge_skewed(a, b, ~combine=(~key as _, first, second) =>
      first @ second
    )
  );

let singleton = (name, id, expected_ty): t =>
  Names.singleton(
    name,
    [
      {
        id,
        expected_ty,
      },
    ],
  );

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
  List.exists(~f=contains(co_ctx), vs);
let of_bindings = (bindings: Binding.s): t =>
  List.map(bindings, ~f=(b: Binding.t) =>
    singleton(b.name, b.id, Typ.fresh(Unknown(Internal)))
  )
  |> union;
