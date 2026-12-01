open Util;

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type warning_pat =
  | UnusedVar(Var.t);
//  | ShadowedVar(string, string)

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type warning_typ =
  /* A type defined as itself: no value has it. */
  | NonContractive(TypVar.t);

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type list_item =
  | Pat(warning_pat)
  | TPat(warning_typ)
  | Typ(warning_typ);

/* The warnings for binding type alias [name] to [def]. */
let type_binding = (name, def: Ty.alias_def): list(list_item) =>
  switch (def) {
  | Recursive(ty) when Option.is_some(Ty.non_contractive(ty)) => [
      TPat(NonContractive(name)),
    ]
  | Recursive(_)
  | Plain => []
  };

/* The warnings for a written recursive type [ty] whose binder is [binder].
   Of nested binders, only the one the body reduces to is warned:
   `rec x -> rec y -> x` on the outer type, `rec x -> rec y -> y` and
   `rec x -> rec x -> x` on the inner one. */
let rec_type = (binder: SyntaxTerm.TPat.t, ty): list(list_item) =>
  switch (SyntaxTerm.TPat.tyvar_of_utpat(binder), Ty.non_contractive(ty)) {
  | (Some(name), Some(loop))
      when Id.equal(IdTagged.rep_id(loop), IdTagged.rep_id(binder)) => [
      Typ(NonContractive(name)),
    ]
  | (Some(_) | None, Some(_) | None) => []
  };

let var_is_unused = (co_ctx, name: Var.t): list(list_item) =>
  String.is_prefix(Var.to_string(name), ~prefix="_")
  || CoCtx.contains_hole(co_ctx)
  || Option.is_some(VarMap.lookup(co_ctx, name))
    ? [] : [Pat(UnusedVar(name))];
