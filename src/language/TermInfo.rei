/* What is known of a term. A term a user wrote has statics' info; an
   evaluated term, which elaboration and evaluation produce, has its type
   from InternalTyping. Statics reads only what users write, so an editor
   showing a result or a step has only the second. */
[@deriving (show({with_path: false}), sexp, yojson)]
type t =
  | Written(Info.t)
  | Internal(InternalTyping.info);

/* Statics' info: none for an evaluated term */
let written: t => option(Info.t);

type info = t;

/* An editor's term infos by id: statics' for an editor of written terms,
   InternalTyping's for one showing an evaluated term */
module Map: {
  type t =
    | Statics(Statics.Map.t)
    | Internal(InternalTyping.t);

  let empty: t;
  let lookup: (Id.t, t) => option(info);
  /* The same maps, physically: for caches keyed on an editor's infos */
  let same: (t, t) => bool;
};
