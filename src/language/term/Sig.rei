[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | SigLet
  | SigTypeAbstract
  | SigType
  | SigModule;
include (module type of TermBase.Sig);
let fresh: term => t;
let rep_id: t => Id.t;
let hole: list(TermBase.Any.t) => TermBase.Sig.term;
let cls_of_term: Grammar.sig_term('a) => cls;
let temp: term => t;
[@deriving (show({ with_path: false }), sexp, yojson)]
type member =
  | Val(Var.t, TermBase.Typ.t)
  | TypeManifest(Var.t, TermBase.Typ.t)
  | TypeAbstract(Var.t, list(TermBase.TPat.t));
/* What a written item declares. */
[@deriving show({ with_path: false })]
type reading =
  | Member(member)
  /* A hole or invalid piece where the member would be named. */
  | Incomplete
  /* A declaration whose pattern is not a name, `let (a, b) : (Int, Int)`. */
  | NotAName;
let not_a_name: TermBase.Pat.t => bool;
let read_item: t => reading;
let member_of_item: t => option(member);
let key: member => Grammar.member_root;
let members: list(t) => list(member);
/* Values (including modules) and types have separate names. A whole
   item hole can be either, a hole for a name can be just one. */
[@deriving eq]
type holes = {
  values: bool,
  types: bool,
};
let no_holes: holes;
let covers: (holes, t) => bool;
let covers_member: (holes, member) => bool;
let has_hole_head: TermBase.TPat.t => bool;
let is_whole_hole: t => bool;
let holes: (~init: holes=?, list(t)) => holes;
/* The unknown members that both signatures allow. */
let common_holes: (holes, holes) => list(t);

let is_hole: t => bool;
let has_hole_item: list(t) => bool;
/* An open signature reached an operation that reads its members' types.
   Those read closed signatures only; TypeDecl.close makes one where a type is
   read from the syntax, so an open one here is a bug in that reading. */
exception OpenSignature;
/* The items of a signature in either reading, for a syntactic walk that
   does not read a member's type: printing, collecting ids, counting. */
let items: TermBase.signature => list(t);
/* The items of a closed signature, for an operation that reads their types. */
let closed: TermBase.signature => ClosedSig.t(t);
let item_of_member: member => t;
/* `type name = ty`, the member that the binder with [id] declares, for
   finding it from a path that names it. */
let type_item: (~id: Id.t, string, TermBase.Typ.t) => t;
/* `let x : ty` — a value member, that the binder with [id] declares if given. */
let val_item: (~id: Id.t=?, string, TermBase.Typ.t) => t;
/* `module m : ty` — a sub-module member, that the binder with [id] declares
   if given. */
let module_item: (~id: Id.t=?, string, TermBase.Typ.t) => t;
/* The value that an item declares, and the id of the pattern that names it. */
let declared_value: t => option((string, Id.t));
/* The label of what an item declares, a type too, and the name its mentions have
   once they are resolved. */
let declared_by: t => option((string, TyVar.t));
/* The id of the name that declares a value member, `Id.invalid` where nothing
   in the program does. */
let value_name_id: (list(t), string) => option(Id.t);
/* The id of the binder that declares a type member. */
let type_name_id: (list(t), string) => option(Id.t);
/* Whether the item is `module name : …`. */
let declares_module: (string, t) => bool;
/* Apply [f] to an item's type (the arguments of a scoped hole), keeping its
   form (`let`, `type` or `module`). An item written without a type, `let x`,
   is read as `let x : ?`: [f] is applied to `?`, and the item is ascribed
   the result unless that is still `?`. */
let map_typ: (TermBase.Typ.t => TermBase.Typ.t, t) => t;
/* The items, a value member at the type that [f] gives for its name and type, if
   it gives one. */
let map_values:
  (~f: (Var.t, TermBase.Typ.t) => option(TermBase.Typ.t), list(t)) =>
  list(t);
/* The type [map_typ] maps, including the arguments of a scoped hole. */
let typ_of_item: t => option(TermBase.Typ.t);
/* Whether it declares a member and is written without a type, which is then
   `?`. */
let has_unknown_type: t => bool;
/* The items of a signature as written, each with what it declares for those
   after it: its label, and the name [Typ.resolve_vars] gives its mentions. The
   first item of a name and kind is the member; a later one declares nothing, so
   the name goes on meaning the first. */
let declarations: list(t) => list((t, option((string, TyVar.t))));
/* Whether what an item declares is a type, not a value. */
let declares_type: t => bool;
let value_names: list(member) => list(string);
let type_names: list(member) => list(string);
/* Whether two members are the same name of the same kind: values and
   modules share a namespace, type members have their own. */
let same_kind: (member, member) => bool;
/* A type without a definition still has a name, arity and, when
   accessed through a module value, an owner. */
type meaning =
  | Manifest(TermBase.Typ.t)
  | Abstract(option(TermBase.Typ.t), Var.t, list(TermBase.TPat.t))
  | Missing;
let root: (Grammar.selection, string) => Grammar.member_root;
let lookup:
  (~owner: TermBase.Typ.t=?, list(member), Grammar.member_root) => meaning;
let definition: meaning => option(TermBase.Typ.t);
/* Each item sees just its predecessors, even when read on demand. */
type prefix = {
  items: Lazy.t(list(t)),
  lookup: Grammar.member_root => meaning,
};
let read_in_order:
  (list(t), ~f: (Grammar.member_root => meaning, t) => t) => prefix;
let find_value: (list(member), string) => option(TermBase.Typ.t);
let find_type_def: (list(member), string) => option(TermBase.Typ.t);

/* A declared type can be selected even when it has no definition. */
let realize:
  (
    list(t),
    ~by: (string, list(TermBase.TPat.t)) => option(TermBase.Typ.t)
  ) =>
  list(t);
let hidden_kind: list(TermBase.TPat.t) => TypKind.t;
let has_type: (list(member), string) => bool;
/* Whether a member of this name and namespace is declared. */
let contains: (list(member), member) => bool;
