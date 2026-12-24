open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type warning_pat =
  | UnusedVar(string);
//  | ShadowedVar(string, string)

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type warning_typ =
  /* A type defined as itself: no value has it. */
  | NonContractive(string);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type together =
  | Branches
  | Elements;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type warning_exp =
  /* TRIAL: branches or elements of one type under two names. */
  | TwoNames(together, Naming.two_names);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type list_item =
  | Exp(warning_exp)
  | Pat(warning_pat)
  | TPat(warning_typ)
  | Typ(warning_typ);

/* The name [binder] binds, when [ty] is non-contractive and its body reduces
   to that binder. Of nested binders, only that one is: `rec x -> rec y -> x`
   loops at the outer binder, `rec x -> rec y -> y` and `rec x -> rec x -> x`
   at the inner one. */
let loops_at = (ctx: Ctx.t, binder: TPat.t, ty): option(string) =>
  switch (TPat.tyvar_of_utpat(binder), Typ.non_contractive(ctx, ty)) {
  | (Some(name), Some(loop))
      when Id.equal(TPat.rep_id(loop), TPat.rep_id(binder)) =>
    Some(TyVar.written(name))
  | (Some(_) | None, Some(_) | None) => None
  };

/* The warnings for binding the type alias [binder] to [ty], the type it
   stands for, whose recursive binder is [binder] itself. */
let type_binding = (ctx: Ctx.t, binder: TPat.t, ty): list(list_item) =>
  loops_at(ctx, binder, ty)
  |> Option.map(~f=name => TPat(NonContractive(name)))
  |> Option.to_list;

/* The warnings for a written recursive type [ty] whose binder is [binder]. */
let rec_type = (ctx: Ctx.t, binder: TPat.t, ty): list(list_item) =>
  loops_at(ctx, binder, ty)
  |> Option.map(~f=name => Typ(NonContractive(name)))
  |> Option.to_list;

let var_is_unused = (co_ctx, name): list(list_item) =>
  String.is_prefix(name, ~prefix="_")
  || CoCtx.contains_hole(co_ctx)
  || Option.is_some(VarMap.lookup(co_ctx, name))
    ? [] : [Pat(UnusedVar(name))];

/* TRIAL. The message, as text around the two names. */
let two_names_text =
    (together: together, { in_part, _ }: Naming.two_names)
    : (string, string, string) => {
  let these =
    switch (together) {
    | Branches => "These branches"
    | Elements => "These elements"
    };
  (
    in_part ? these ++ " have parts that are" : these ++ " are",
    "and",
    "two names for the same type",
  );
};

/* TRIAL. The first of [tys] that has a name for its type that disagrees with
   an earlier one's: its index, and the two names. [ana] is what is expected of
   each. */
let two_names =
    (ctx: Ctx.t, ~ana: Typ.t, together: together, tys: list(Typ.t))
    : option((int, list_item)) =>
  if (!Typ.is_unknown(ana)) {
    None;
  } else {
    let rec go = (i, seen, tys) =>
      switch (tys) {
      | [] => None
      | [ty, ...tys] =>
        if (List.exists(seen, ~f=Typ.fast_equal(ty))) {
          go(i + 1, seen, tys);
        } else {
          switch (
            List.find_map(List.rev(seen), ~f=earlier =>
              Naming.two_names(ctx, earlier, ty)
            )
          ) {
          | Some(two) => Some((i, Exp(TwoNames(together, two))))
          | None => go(i + 1, [ty, ...seen], tys)
          };
        }
      };
    go(0, [], tys);
  };
