open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type status_variant =
  | Unique
  | Duplicate;

/* What the label of a module path names: a type member, or a sub-module
   the path continues through (`P` in `M.P.T`). */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type module_member =
  | TypeMember
  | SubModule;

let module_member_to_string =
  fun
  | TypeMember => "type member"
  | SubModule => "sub-module";

/* The members of one sort a module path's label may name, and whether a
   hole item among the signature's items could declare another. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type module_members = {
  listed: list(Var.t),
  hole: bool,
  /* Hidden members reached through a signature alias rather than a
     module: no module is named, so nothing names them. */
  unnameable: list(Var.t),
};

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | TypeExpected
  /* Like `TypeExpected` but accepts higher-kinded types (kind
     `Arrow(...)`) without flagging them as `Type vs Arrow(...)`
     kind mismatches. Used when the type expression's surrounding
     context — typically a `type T = …` alias body — itself is
     happy to accept whatever kind the expression produces (the
     alias's kind is *defined* to be the body's kind). Avoids
     piling spurious kind-Type marks on every `TypAbs` node of a
     curried alias body or every partial `TypParamAp`. */
  | AnyKindExpected
  | LabelExpected(status_variant, list(LabeledTuple.label))
  | LabelProjectionExpected(option(list(LabeledTuple.label)))
  /* The label of a module path, and the members it may name. */
  | ModuleMemberExpected(module_member, module_members)
  | ProductExpected
  | ConstructorExpected(status_variant, Typ.t)
  | VariantExpected(status_variant, Typ.t);
