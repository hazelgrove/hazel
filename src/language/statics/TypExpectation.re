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
  /* Either operand of a tuple extension must itself be a tuple type. */
  | ProductExpected
  /* A module path before . and a tuple type or signature before .. */
  | ProjectionExpected
  | EntryExpected
  | ConstructorExpected(status_variant, Typ.t)
  | VariantExpected(status_variant, Typ.t);

/* Both sides of an extension need products. A projection can also
   take an entry from a signature. */
let accepts_entries = (expects, head) =>
  switch (Typ.written_tuple(head)) {
  | Entries(_)
  | MayBeTuple => true
  | NoTuple => equal(expects, EntryExpected) && Typ.written_sig(head)
  };
