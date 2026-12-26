[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | SigLet
  | SigType
  | SigModule;

include TermBase.Sig;

/* Named, and not opened below: Equality is built on this module, so a name
   that ocamldep could take for Term's Pat or TPat would close a cycle. */
module Build = TempGrammar;

let fresh: term => t = IdTagged.fresh;

let rep_id: t => Id.t = IdTagged.rep_id;

let hole = (tms: list(TermBase.Any.t)): TermBase.Sig.term =>
  switch (tms) {
  | [] => EmptyHole
  | [_, ..._] => MultiHole(tms)
  };

let cls_of_term: Grammar.sig_term('a) => cls =
  fun
  | Invalid(_) => Invalid
  | EmptyHole => EmptyHole
  | MultiHole(_) => MultiHole
  | SigLet(_) => SigLet
  | SigType(_, _) => SigType
  | SigModule(_) => SigModule;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid signature item"
  | MultiHole => "Broken signature item"
  | EmptyHole => "Signature hole"
  | SigLet => "Let declaration"
  | SigType => "Type declaration"
  | SigModule => "Module declaration";

let temp: term => t = term => {
  term,
  annotation: IdTagged.IdTag.temp(),
};

/* ==================== Member view ====================
   A signature type is a dependent record: later items may mention earlier
   type members by their bare name. Canonical items are
   `SigLet(Asc(Var x, τ))`, `SigModule(Asc(Var m, τ))` and
   `SigType(Var T, τ)`; a `module m : S` member is a value member. In a
   closed signature (TypeDecl.close) every item declares a member, and no two
   members share a name and kind. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type member =
  | Val(Var.t, TermBase.Typ.t)
  | TypeManifest(Var.t, TermBase.Typ.t);

/* What a written item declares. */
[@deriving show({ with_path: false })]
type reading =
  | Member(member)
  /* A hole or invalid piece where the member would be named. */
  | Incomplete
  /* A `let` whose pattern is not a name, `let (a, b) : (Int, Int)`. */
  | NotAName;

/* What a `let` item names: a variable, with its id and annotation. The name is
   read under the same wrappers as its annotation. */
type named =
  | Name(Var.t, Id.t, option(TermBase.Typ.t))
  | Unnamed(reading);
let rec name_in_pat = (p: TermBase.Pat.t): named =>
  switch (p.term) {
  | Parens(p)
  | Projector(_, p) => name_in_pat(p)
  | Asc(p, ty) =>
    switch (name_in_pat(p)) {
    | Name(x, id, _) => Name(x, id, Some(ty))
    | Unnamed(_) as none => none
    }
  | Var(x) => Name(x, IdTagged.rep_id(p), None)
  | EmptyHole
  | MultiHole(_)
  | Invalid(_) => Unnamed(Incomplete)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Tuple(_)
  | LabelLit(_)
  | Ap(_) => Unnamed(NotAName)
  };
let read_pat = (p: TermBase.Pat.t): reading =>
  switch (name_in_pat(p)) {
  | Name(x, _, ty) =>
    Member(Val(x, Option.value(ty, ~default=Build.Typ.unknown(Internal))))
  | Unnamed(reading) => reading
  };

let read_mpat = (mp: TermBase.MPat.t): reading =>
  switch (mp.term) {
  | Var(x) => Member(Val(x, Build.Typ.unknown(Internal)))
  | Asc(inner, ty) =>
    switch (MPat.name(inner)) {
    | Some(x) => Member(Val(x, ty))
    | None => Incomplete
    }
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => Incomplete
  };

let read_item = (item: t): reading =>
  switch (item.term) {
  | SigLet(p) => read_pat(p)
  | SigModule(mp) => read_mpat(mp)
  | SigType({ term: Var(name), _ }, ty) =>
    Member(TypeManifest(TyVar.written(name), ty))
  | SigType(_, _)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => Incomplete
  };

let member_of_item = (item: t): option(member) =>
  switch (read_item(item)) {
  | Member(m) => Some(m)
  | Incomplete
  | NotAName => None
  };

/* VALID for good. These views depend only on the list, and stay outside
   the syntax so equality, hashing and serialization see only the items. */
let members = ObjectTable.memo_list(List.filter_map(~f=member_of_item));

/* A hole item could declare any member. */
let is_hole = (item: t): bool =>
  switch (item.term) {
  | EmptyHole
  | MultiHole(_) => true
  | SigLet(_)
  | SigType(_)
  | SigModule(_)
  | Invalid(_) => false
  };

let has_hole_item = ObjectTable.memo_list(List.exists(~f=is_hole));

/* An open signature reached an operation that reads its members' types.
   Those read closed signatures only; TypeDecl.close makes one where a type is
   read from the syntax, so an open one here is a bug in that reading. */
exception OpenSignature;

/* The items of a signature in either reading, for a syntactic walk that
   does not read a member's type: printing, collecting ids, counting. */
let items = (s: TermBase.signature): list(t) =>
  switch (s) {
  | Open(items) => items
  | Closed(items) => ClosedSig.items(items)
  };

/* The items of a closed signature, for an operation that reads their types. */
let closed = (s: TermBase.signature): ClosedSig.t(t) =>
  switch (s) {
  | Open(_) => raise(OpenSignature)
  | Closed(items) => items
  };

let item_of_member = (m: member): t =>
  switch (m) {
  | Val(x, ty) => Build.Sig.sig_let(Build.Pat.asc(Build.Pat.var(x), ty))
  | TypeManifest(name, ty) => Build.Sig.sig_type(Build.TPat.var(name), ty)
  };

let named_by = (id: Id.t, name: Annotated.t('a, IdTagged.IdTag.t)) => {
  ...name,
  annotation: {
    ...name.annotation,
    ids: [id],
  },
};

let type_item = (~id: Id.t, name: string, ty: TermBase.Typ.t): t =>
  Build.Sig.sig_type(named_by(id, Build.TPat.var(name)), ty);

/* `let x : ty` — a value member. */
let val_item = (~id: Id.t=Id.invalid, name: Var.t, ty: TermBase.Typ.t): t =>
  Build.Sig.sig_let(Build.Pat.asc(named_by(id, Build.Pat.var(name)), ty));

/* `module m : ty` — a sub-module member. */
let module_item = (~id: Id.t=Id.invalid, name: Var.t, ty: TermBase.Typ.t): t =>
  Build.Sig.sig_module(
    Build.MPat.asc(named_by(id, Build.MPat.var(name)), ty),
  );

/* The value that an item declares, and the id of the pattern that names it: a
   program's module keeps that in its signature, and not the item's. */
let declared_value = (item: t): option((Var.t, Id.t)) =>
  switch (item.term) {
  | SigLet(p) =>
    switch (name_in_pat(p)) {
    | Name(x, id, _) => Some((x, id))
    | Unnamed(_) => None
    }
  | SigModule(mp) => Option.both(MPat.name(mp), MPat.name_id(mp))
  | SigType(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

/* All candidate sites in order. In a path only a module can be an
   intermediate value, which depends on the context at the use. */
let value_sites =
  ObjectTable.memo_list(items =>
    List.filter_map(items, ~f=item =>
      Option.map(declared_value(item), ~f=((x, id)) => (x, (item, id)))
    )
    |> String.Map.of_alist_multi
  );

let value_name_id = (~accept=_ => true, items: list(t), name: Var.t) =>
  Map.find_multi(value_sites(items), name)
  |> List.find_map(~f=((item, id)) => accept(item) ? Some(id) : None);

let type_sites =
  ObjectTable.memo_list(items =>
    List.filter_map(items, ~f=(item: t) =>
      switch (item.term) {
      | SigType(tp, _) =>
        TermBase.TPat.head_name_of(tp)
        |> Option.map(~f=x => (TyVar.written(x), IdTagged.rep_id(tp)))
      | SigLet(_)
      | SigModule(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => None
      }
    )
    |> String.Map.of_alist_multi
  );

let type_name_id = (items, name) =>
  List.hd(Map.find_multi(type_sites(items), name));

/* Apply [f] to the type carried by a well-formed item, keeping the item's
   form (`let`, `type` or `module`). An item written without a type, `let x`,
   is read as `let x : ?`: [f] is applied to `?`, and the item is ascribed
   the result unless that is still `?`. */
let map_typ = (f: TermBase.Typ.t => TermBase.Typ.t, item: t): t => {
  let refined = (): option(TermBase.Typ.t) =>
    switch (f(Build.Typ.unknown(Internal))) {
    | { term: Unknown(_), _ } => None
    | ty => Some(ty)
    };
  let rec pat_map = (p: TermBase.Pat.t): TermBase.Pat.t =>
    switch (p.term) {
    | Asc(p', ty) => {
        ...p,
        term: (Asc(p', f(ty)): TermBase.Pat.term),
      }
    | Parens(p') => {
        ...p,
        term: (Parens(pat_map(p')): TermBase.Pat.term),
      }
    | Projector(d, p') => {
        ...p,
        term: (Projector(d, pat_map(p')): TermBase.Pat.term),
      }
    | Var(x) =>
      switch (refined()) {
      | Some(ty) => {
          ...p,
          term: (Asc(Build.Pat.var(x), ty): TermBase.Pat.term),
        }
      | None => p
      }
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Constructor(_)
    | Cons(_)
    | Tuple(_)
    | LabelLit(_)
    | Ap(_) => p
    };
  let mpat_map = (mp: TermBase.MPat.t): TermBase.MPat.t =>
    switch (mp.term) {
    | Asc(inner, ty) => {
        ...mp,
        term: (Asc(inner, f(ty)): TermBase.MPat.term),
      }
    | Var(x) =>
      switch (refined()) {
      | Some(ty) => {
          ...mp,
          term: (Asc(Build.MPat.var(x), ty): TermBase.MPat.term),
        }
      | None => mp
      }
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => mp
    };
  switch (item.term) {
  | SigLet(p) => {
      ...item,
      term: SigLet(pat_map(p)),
    }
  | SigType(tp, ty) => {
      ...item,
      term: SigType(tp, f(ty)),
    }
  | SigModule(mp) => {
      ...item,
      term: SigModule(mpat_map(mp)),
    }
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => item
  };
};

let map_values =
    (~f: (Var.t, TermBase.Typ.t) => option(TermBase.Typ.t), items: list(t))
    : list(t) =>
  List.map(items, ~f=item =>
    switch (member_of_item(item)) {
    | Some(Val(x, ty)) =>
      f(x, ty)
      |> Option.value_map(~default=item, ~f=ty => map_typ(_ => ty, item))
    | Some(TypeManifest(_))
    | None => item
    }
  );

let typ_of_item = TermBase.typ_of_sig_item;

let has_unknown_type = (item: t): bool =>
  Option.is_some(member_of_item(item)) && Option.is_none(typ_of_item(item));

/* What an item of a signature as written declares, for the items after it: the
   name as written, which is its label, and the name its mentions have once they
   are resolved, that of its site: its name's pattern, as for an alias and for a
   variable. */
let declared_by = (item: t): option((string, TyVar.t)) =>
  switch (item.term) {
  | SigType(tp, _) =>
    TermBase.TPat.alias_head(tp)
    |> Option.map(~f=((name, head, _)) =>
         (TyVar.written(name), TyVar.named_at(name, IdTagged.rep_id(head)))
       )
  | SigLet(_)
  | SigModule(_) =>
    declared_value(item)
    |> Option.map(~f=((name, id)) => (name, TyVar.at(name, Binder(id))))
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

let declares_type = (item: t) =>
  switch (item.term) {
  | SigType(_) => true
  | SigLet(_)
  | SigModule(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => false
  };

let declarations = (items: list(t)): list((t, option((string, TyVar.t)))) =>
  List.folding_map(
    items, ~init=(String.Set.empty, String.Set.empty), ~f=(seen, item) =>
    switch (declared_by(item)) {
    | Some((written, _) as declares) =>
      let (types, values) = seen;
      let type_ = declares_type(item);
      let names = type_ ? types : values;
      if (Set.mem(names, written)) {
        (seen, (item, None));
      } else {
        let names = Set.add(names, written);
        (
          type_ ? (names, values) : (types, names),
          (item, Some(declares)),
        );
      };
    | None => (seen, (item, None))
    }
  );

let value_names =
  ObjectTable.memo_list(
    List.filter_map(
      ~f=
        fun
        | Val(x, _) => Some(x)
        | TypeManifest(_) => None,
    ),
  );

let type_names =
  ObjectTable.memo_list(
    List.filter_map(
      ~f=
        fun
        | TypeManifest(x, _) => Some(x)
        | Val(_) => None,
    ),
  );

/* Whether two members are the same name of the same kind: values and
   modules share a namespace, type members have their own. */
let same_kind = (a: member, b: member) =>
  switch (a, b) {
  | (Val(x, _), Val(y, _))
  | (TypeManifest(x, _), TypeManifest(y, _)) => String.equal(x, y)
  | (Val(_), TypeManifest(_))
  | (TypeManifest(_), Val(_)) => false
  };

/* A scope of members, extended by one as each item is read. */
type scope = {
  values: String.Map.t(binding),
  types: String.Map.t(binding),
}
and binding = {
  ty: TermBase.Typ.t,
  before: scope,
};

let empty_scope = {
  values: String.Map.empty,
  types: String.Map.empty,
};

let extend = (scope, ~before, m) =>
  switch (m) {
  | Val(key, ty) => {
      ...scope,
      values:
        Map.set(
          scope.values,
          ~key,
          ~data={
            ty,
            before,
          },
        ),
    }
  | TypeManifest(key, ty) => {
      ...scope,
      types:
        Map.set(
          scope.types,
          ~key,
          ~data={
            ty,
            before,
          },
        ),
    }
  };

let bind = (scope, m) => extend(scope, ~before=scope, m);

let lookup = (scope, root: Grammar.member_root) =>
  switch (root) {
  | ValueRoot(name) => Map.find(scope.values, name)
  | TypeRoot(name) => Map.find(scope.types, name)
  };

let has = (scope, m) =>
  switch (m) {
  | Val(x, _) => Map.mem(scope.values, x)
  | TypeManifest(x, _) => Map.mem(scope.types, x)
  };

/* The first member of each name and kind wins. Remember the scope just
   before it as well: a path through a hidden sibling needs that scope.
   Until the first duplicate, the two scopes are one. */
let by_name =
  ObjectTable.memo_list(ms =>
    List.fold(
      ms,
      ~init=(empty_scope, empty_scope),
      ~f=((first, before), m) => {
        let next = bind(before, m);
        let first =
          if (has(first, m)) {
            first;
          } else if (phys_equal(first, before)) {
            next;
          } else {
            extend(first, ~before, m);
          };
        (first, next);
      },
    )
    |> fst
  );

let find_member = (ms, root) =>
  lookup(by_name(ms), root) |> Option.map(~f=b => b.ty);

let find_value = (ms, name) => find_member(ms, ValueRoot(name));

let find_type_def = (ms, name) => find_member(ms, TypeRoot(name));

let contains = (ms, m) => has(by_name(ms), m);
