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
  /* The outermost dot of a direct selection at this use, within
     the expression whose co-context this is. */
  selected_by: option(Id.t),
};

/* A hole can still use any binder. Leaving a scope removes the names
   it binds from uses, but never clears has_hole. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type uses = VarMap.t_(list(entry));
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  uses,
  has_hole: bool,
};

let empty = {
  uses: VarMap.empty,
  has_hole: false,
};
let hole = {
  ...empty,
  has_hole: true,
};

let mk = (ctx_before: Ctx.t, ctx_after, co_ctx: t): t =>
  switch (co_ctx.uses) {
  | [] => co_ctx
  | [_, ..._] =>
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
let group_uses = bindings =>
  switch (bindings) {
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
      | ([] | [_, _, ..._]) as many => (name, List.concat(List.rev(many)))
      }
    );
  };

let union = (co_ctxs: list(t)): t => {
  /* As in List.concat, append to the right. Appending [] keeps the
     original list for IncrEval.project even when a later child is a hole. */
  let (uses, has_hole) =
    List.fold_right(co_ctxs, ~init=([], false), ~f=(c, (rest, hole)) =>
      (List.append(c.uses, rest), c.has_hole || hole)
    );
  {
    uses: group_uses(uses),
    has_hole,
  };
};

/* For Info.program, collect just the names with empty use lists, sharing
   the very same list tail across successive calls so IncrEval.project
   can recognize it by physical equality. */
let program_names = (extra: t) => {
  module Index = Stdlib.Hashtbl;
  let seen = Index.create(16);
  let names = ref([]);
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
          selected_by: None,
        },
      ],
    ),
  ],
  has_hole: false,
};

/* Only the receiver of a direct path, never a variable somewhere
   inside a call, cast or other expression. Keep its own entry intact. */
let select = (~receiver, ~dot, co_ctx: t): t =>
  switch (co_ctx.uses) {
  | [(name, [use])]
      when
        !co_ctx.has_hole
        && Id.equal(
             Exp.rep_id(Exp.strip_wrappers(receiver)),
             Option.value(use.selected_by, ~default=use.id),
           ) => {
      uses: [
        (
          name,
          [
            {
              ...use,
              selected_by: Some(dot),
            },
          ],
        ),
      ],
      has_hole: false,
    }
  | _ => co_ctx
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

/* Sample environments and the incremental cache must agree on which
   binding sites the free names of an expression refer to. */
let bindings = (ctx: Ctx.t, co_ctx: t): Binding.s =>
  List.map(co_ctx.uses, ~f=((name, _)) => Ctx.binding_of(ctx, name));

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
                selected_by: None,
              },
            ],
          ),
      bindings,
    ),
  has_hole: false,
};
