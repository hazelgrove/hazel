[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | SigLet
  | SigType
  | SigTypeAbstract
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
  /* A hidden type, with the parameters it is declared with. */
  | TypeAbstract(Var.t, list(TermBase.TPat.t));
/* What a written item declares. */
[@deriving show({ with_path: false })]
type reading =
  | Member(member)
  /* A hole or invalid piece where the member would be named. */
  | Incomplete
  /* A `let` whose pattern is not a name, `let (a, b) : (Int, Int)`. */
  | NotAName;
let read_item: t => reading;
let member_of_item: t => option(member);

/* What an item of a signature as written declares, for the items after it: the
   name as written, which is its label, and the name its mentions have once they
   are resolved, that of its site. */
let declared_by: t => option((string, TyVar.t));
/* Whether it is a `type` item. */
let is_type: t => bool;
let members: list(t) => list(member);
/* A hole item could declare any member. */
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
/* `type T`, or `type T(params)`, with the pattern of the name: a type the
   signature hides. */
let abstract_item: (TermBase.TPat.t, list(TermBase.TPat.t)) => t;
/* `type name = ty`, the member that the binder with [id] declares, for
   finding it from a path that names it. */
let type_item: (~id: Id.t, string, TermBase.Typ.t) => t;
/* `module m : ty` — a sub-module member, that the binder with [id] declares
   if given. */
let module_item: (~id: Id.t=?, string, TermBase.Typ.t) => t;
/* Apply [f] to the type carried by a well-formed item, keeping the item's
   form (`let`, `type` or `module`). An item written without a type, `let x`,
   is read as `let x : ?`: [f] is applied to `?`, and the item is ascribed
   the result unless that is still `?`. */
let map_typ: (TermBase.Typ.t => TermBase.Typ.t, t) => t;
/* The type an item is written with, the one [map_typ] maps. */
let typ_of_item: t => option(TermBase.Typ.t);
let value_names: list(member) => list(string);
let type_names: list(member) => list(string);
/* Whether two members are the same name of the same kind: values and
   modules share a namespace, type members have their own. */
let same_kind: (member, member) => bool;
let find_value: (list(member), string) => option(TermBase.Typ.t);
let find_type_def: (list(member), string) => option(TermBase.Typ.t);
/* The parameters of the hidden type of that name, if there is one. */
let find_hidden_type:
  (list(member), string) => option(list(TermBase.TPat.t));
/* The kind of a type hidden with these parameters. */
let hidden_kind: list(TermBase.TPat.t) => TypKind.t;
/* Whether there is a type member of that name, hidden or not. */
let has_type: (list(member), string) => bool;
