open Util;
[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | SigLet
  | SigTypeAbstract
  | SigType
  | SigModule;

include TermBase.Sig;

/* Named, and not opened below: Equality is built on this module, so a name
   that ocamldep could take for Term's Pat or TPat would close a cycle. */
module Build = TempGrammar;

[@for_tests]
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
  | SigHole([], _) => EmptyHole
  | SigHole(_, _) => MultiHole
  | SigLet(_) => SigLet
  | SigType(_, None) => SigTypeAbstract
  | SigType(_, Some(_)) => SigType
  | SigModule(_) => SigModule;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid signature item"
  | MultiHole => "Broken signature item"
  | EmptyHole => "Signature hole"
  | SigLet => "Let declaration"
  | SigTypeAbstract => "Hidden type declaration"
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
   `SigType(Var T, Some(τ))` and `SigType(tp, None)`. The last form
   declares a type with parameters but no equation. A `module m : S`
   member is a value member. In a
   closed signature (TypeDecl.close) every item declares a member, and no two
   members share a name and kind. */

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

/* What a `let` item names: a variable, with its id and annotation. The name is
   read under the same wrappers as its annotation. */
type named =
  | Name(Var.t, Id.t, option(TermBase.Typ.t))
  | Unnamed(reading);
let annotated_name = (name, ty) =>
  switch (name) {
  | Name(x, id, _) => Name(x, id, Some(ty))
  | Unnamed(_) as none => none
  };
let rec name_in_pat = (p: TermBase.Pat.t): named =>
  switch (p.term) {
  | Parens(p)
  | Projector(_, p) => name_in_pat(p)
  | Asc(p, ty) => annotated_name(name_in_pat(p), ty)
  | Var(x) => Name(x, IdTagged.rep_id(p), None)
  | EmptyHole
  | MultiHole(_)
  | Invalid(_) => Unnamed(Incomplete)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Qualified(_)
  | Constructor(_)
  | Cons(_)
  | Tuple(_)
  | LabelLit(_)
  | TypeParams(_)
  | Ap(_) => Unnamed(NotAName)
  };
/* Parameters belong on a definition. In a signature the type of a
   function is the annotation of its name. */
let rec name_in_mpat = (mp: TermBase.MPat.t): named =>
  switch (mp.term) {
  | Var(x) => Name(x, IdTagged.rep_id(mp), None)
  | Asc(inner, ty) => annotated_name(name_in_mpat(inner), ty)
  | Arguments(_)
  | TypeParams(_) => Unnamed(NotAName)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => Unnamed(Incomplete)
  };
let not_a_name = p =>
  switch (name_in_pat(p)) {
  | Unnamed(NotAName) => true
  | _ => false
  };
let read_name = (name: named): reading =>
  switch (name) {
  | Name(x, _, ty) =>
    Member(Val(x, Option.value(ty, ~default=Build.Typ.unknown(Internal))))
  | Unnamed(reading) => reading
  };

let read_item = (item: t): reading =>
  switch (item.term) {
  | SigLet(p) => read_name(name_in_pat(p))
  | SigModule(mp) => read_name(name_in_mpat(mp))
  | SigType({ term: Nonrec({ term: Var(name), _ }), _ }, Some(ty))
  | SigType({ term: Var(name), _ }, Some(ty)) =>
    Member(TypeManifest(TyVar.written(name), ty))
  | SigType(tp, None) =>
    switch (TermBase.TPat.alias_head(tp)) {
    | Some((name, _, params)) =>
      Member(TypeAbstract(TyVar.written(name), params))
    | None => Incomplete
    }
  | SigType(_, Some(_))
  | SigHole(_)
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

let members = {
  let cache = ObjectTable.create();
  (items: list(t)) => (
    switch (items) {
    | [] => []
    | [item] => Option.to_list(member_of_item(item))
    | [_, _, ..._] =>
      ObjectTable.find_or_add(cache, items, () =>
        List.filter_map(~f=member_of_item, items)
      )
    }:
      list(member)
  );
};

/* Values (including modules) and types have separate names. A whole
   item hole can be either, a hole for a name can be just one. */
[@deriving eq]
type holes = {
  values: bool,
  types: bool,
};
let no_holes = {
  values: false,
  types: false,
};
let covers_member = (holes: holes, m: member) =>
  switch (m) {
  | Val(_) => holes.values
  | TypeManifest(_)
  | TypeAbstract(_) => holes.types
  };
let covers = (holes, item) =>
  Option.exists(member_of_item(item), ~f=covers_member(holes));

/* Whether a type pattern's head is a hole: what a type name could still fill,
   following `TPat.head_name_of` through parentheses and parameters. */
let rec has_hole_head = (tp: TermBase.TPat.t): bool =>
  switch (tp.term) {
  | EmptyHole
  | MultiHole(_) => true
  | Nonrec(inner)
  | Parens(inner) => has_hole_head(inner)
  | Param(head, _) => has_hole_head(head)
  | Var(_)
  | Tuple(_)
  | Invalid(_) => false
  };

let rec has_hole_name = (p: TermBase.Pat.t) =>
  switch (p.term) {
  | Parens(p)
  | Projector(_, p)
  | Asc(p, _) => has_hole_name(p)
  | EmptyHole
  | MultiHole(_) => true
  | _ => false
  };
let is_whole_hole = (item: t) =>
  switch (item.term) {
  | SigHole(_)
  | EmptyHole
  | MultiHole(_) => true
  | _ => false
  };
let is_hole = (item: t) =>
  switch (item.term) {
  | SigLet(p) => has_hole_name(p)
  | SigModule(mp) => MPat.has_hole(mp)
  | SigType(tp, _) => has_hole_head(tp)
  | _ => is_whole_hole(item)
  };
let has_hole_item = (items: list(t)) => List.exists(~f=is_hole, items);

let holes = (~init=no_holes, items: list(t)) =>
  List.fold(items, ~init, ~f=(h, item) =>
    switch (item.term) {
    | EmptyHole
    | SigHole(_)
    | MultiHole(_) => {
        values: true,
        types: true,
      }
    | SigType(_) when is_hole(item) => {
        ...h,
        types: true,
      }
    | SigLet(_)
    | SigModule(_) when is_hole(item) => {
        ...h,
        values: true,
      }
    | _ => h
    }
  );

let common_holes = (a: holes, b: holes) =>
  switch (a.values && b.values, a.types && b.types) {
  | (true, true) => [Build.Sig.empty_hole()]
  | (true, false) => [Build.Sig.sig_let(Build.Pat.empty_hole())]
  | (false, true) => [
      Build.Sig.sig_type(
        Build.TPat.empty_hole(),
        Build.Typ.unknown(Internal),
      ),
    ]
  | (false, false) => []
  };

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

/* A capitalized value reads as a constructor in a let pattern. Use the
   module form, just as when printing the corresponding ModVal. */
let item_of_member = (m: member): t =>
  switch (m) {
  | Val(x, ty) => Token.is_ctr(x) ? module_item(x, ty) : val_item(x, ty)
  | TypeManifest(name, ty) => Build.Sig.sig_type(Build.TPat.var(name), ty)
  | TypeAbstract(name, params) =>
    let head = Build.TPat.var(name);
    temp(
      SigType(
        List.is_empty(params) ? head : Build.TPat.param(head, params),
        None,
      ),
    );
  };

/* The value that an item declares, and the id of the pattern that names it: a
   program's module keeps that in its signature, and not the item's. */
let declared_value = (item: t): option((Var.t, Id.t)) => {
  let value =
    fun
    | Name(x, id, _) => Some((x, id))
    | Unnamed(_) => None;
  switch (item.term) {
  | SigLet(p) => value(name_in_pat(p))
  | SigModule(mp) => value(name_in_mpat(mp))
  | SigType(_)
  | SigHole(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };
};

let value_name_id = (items: list(t), name: Var.t): option(Id.t) =>
  List.filter_map(items, ~f=declared_value)
  |> List.Assoc.find(_, name, ~equal=String.equal);

/* Apply [f] to an item's type (the arguments of a scoped hole), keeping its
   form (`let`, `type` or `module`). An item written without a type, `let x`,
   is read as `let x : ?`: [f] is applied to `?`, and the item is ascribed
   the result unless that is still `?`. */
let map_typ = (f: TermBase.Typ.t => TermBase.Typ.t, item: t): t => {
  let refined = (): option(TermBase.Typ.t) => {
    let ty = f(Build.Typ.unknown(Internal));
    switch (TermBase.Typ.written_term(ty)) {
    | Unknown(Dynamic) => Some(ty)
    | Unknown(_) => None
    /* Keep the annotation whenever the transformation learned more than a hole. */
    | _ => Some(ty)
    };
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
    | Var(_) =>
      switch (refined()) {
      | Some(ty) => Build.Pat.asc(p, ty)
      | None => p
      }
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Qualified(_)
    | Constructor(_)
    | Cons(_)
    | Tuple(_)
    | LabelLit(_)
    | TypeParams(_)
    | Ap(_) => p
    };
  let mpat_map = (mp: TermBase.MPat.t): TermBase.MPat.t =>
    switch (mp.term) {
    | Asc(inner, ty) => {
        ...mp,
        term: (Asc(inner, f(ty)): TermBase.MPat.term),
      }
    | Var(_) =>
      switch (refined()) {
      | Some(ty) => Build.MPat.asc(mp, ty)
      | None => mp
      }
    | Arguments(_)
    | TypeParams(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => mp
    };
  switch (item.term) {
  | SigLet(p) => {
      ...item,
      term: SigLet(pat_map(p)),
    }
  | SigHole(xs, args) => {
      ...item,
      term: SigHole(xs, f(args)),
    }
  | SigType(tp, ty) => {
      ...item,
      term: SigType(tp, Option.map(ty, ~f)),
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
    | Some(TypeManifest(_) | TypeAbstract(_))
    | None => item
    }
  );

let typ_of_item = TermBase.typ_of_sig_item;

let has_unknown_type = (item: t): bool =>
  switch (member_of_item(item)) {
  | Some(Val(_)) => Option.is_none(typ_of_item(item))
  | Some(TypeAbstract(_) | TypeManifest(_))
  | None => false
  };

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
  | SigHole(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

let declares_type = (item: t) =>
  switch (item.term) {
  | SigType(_) => true
  | SigHole(_)
  | SigLet(_)
  | SigModule(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => false
  };

module Index = Stdlib.Hashtbl;

let declarations = (items: list(t)): list((t, option((string, TyVar.t)))) => {
  let declared = Index.create(List.length(items));
  List.map(
    items,
    ~f=item => {
      let first =
        Option.filter(
          declared_by(item),
          ~f=((written, _)) => {
            let key = (declares_type(item), written);
            if (Index.mem(declared, key)) {
              false;
            } else {
              Index.add(declared, key, ());
              true;
            };
          },
        );
      (item, first);
    },
  );
};

/* Every dot on the same module can offer the same names. */
let names = project => {
  let cache = ObjectTable.create();
  ms =>
    switch (ms) {
    | [] => []
    | [_, ..._] =>
      ObjectTable.find_or_add(cache, ms, () =>
        List.filter_map(ms, ~f=project)
      )
    };
};
let value_names =
  names(
    fun
    | Val(x, _) => Some(x)
    | TypeAbstract(_)
    | TypeManifest(_) => None,
  );
let type_names =
  names(
    fun
    | TypeAbstract(x, _)
    | TypeManifest(x, _) => Some(x)
    | Val(_) => None,
  );

/* Whether two members are the same name of the same kind: values and
   modules share a namespace, type members have their own. */
[@for_tests]
let same_kind = (a: member, b: member) =>
  switch (a, b) {
  | (Val(x, _), Val(y, _))
  | (
      TypeManifest(x, _) | TypeAbstract(x, _),
      TypeManifest(y, _) | TypeAbstract(y, _),
    ) =>
    String.equal(x, y)
  | (Val(_), TypeManifest(_) | TypeAbstract(_))
  | (TypeManifest(_) | TypeAbstract(_), Val(_)) => false
  };

/* A member has one meaning. A declaration without a definition is
   still present, with the identity of the value we selected it from.
   A signature alone supplies no such value. */
type meaning =
  | Manifest(TermBase.Typ.t)
  | Abstract(option(TermBase.Typ.t), Var.t, list(TermBase.TPat.t))
  | Missing;

let root = (kind: Grammar.selection, name): Grammar.member_root =>
  switch (kind) {
  | ModuleStep => ValueRoot(name)
  | TypeStep => TypeRoot(name)
  };
let key = (m: member): Grammar.member_root =>
  switch (m) {
  | Val(x, _) => ValueRoot(x)
  | TypeManifest(x, _)
  | TypeAbstract(x, _) => TypeRoot(x)
  };

let meaning = (~owner=?, m): meaning =>
  switch (m) {
  | Some(Val(_, ty) | TypeManifest(_, ty)) => Manifest(ty)
  | Some(TypeAbstract(x, params)) => Abstract(owner, x, params)
  | None => Missing
  };

/* Keep the first declaration in each namespace. For a closed signature
   the immutable list is the key, independent of the selecting path. */
let enter = (index, m) => {
  let k = key(m);
  if (!Index.mem(index, k)) {
    Index.add(index, k, m);
  };
};
let lookup = {
  let indices = ObjectTable.create();
  let index = ms => {
    let table = Index.create(List.length(ms));
    List.iter(ms, ~f=enter(table));
    table;
  };
  (~owner=?, ms, k) =>
    switch (ms) {
    | [] => Missing
    /* Checking a few names directly is cheaper than hashing the
       roots. Look in declaration order, just as the index does. */
    | [_]
    | [_, _]
    | [_, _, _] =>
      meaning(
        ~owner?,
        List.find(ms, ~f=m => Grammar.equal_member_root(key(m), k)),
      )
    | [_, _, _, _, ..._] =>
      let table = ObjectTable.find_or_add(indices, ms, () => index(ms));
      meaning(~owner?, Index.find_opt(table, k));
    };
};

/* Force only the declarations a lookup needs. Reading Next in
   { module Next : R; type U = ... Next.U ... } must not ask for U.
   A recursive equation stays folded where it is already being read. */
type prefix = {
  items: Lazy.t(list(t)),
  lookup: Grammar.member_root => meaning,
};
let read_in_order = (~recursive=(~busy as _, _) => None, items, ~f) => {
  let table = Index.create(List.length(items));
  let read = (before, k) =>
    switch (Index.find_opt(table, k)) {
    | Some((pos, reading, m)) =>
      switch (k) {
      | Grammar.TypeRoot(label) when pos >= before || reading^ =>
        switch (recursive(~busy=reading^, label)) {
        | Some(answer) => answer
        | None => reading^ ? Missing : Lazy.force(m)
        }
      | ValueRoot(_) when pos >= before || reading^ => Missing
      | TypeRoot(_)
      | ValueRoot(_) => Lazy.force(m)
      }
    | None => Missing
    };
  let each =
    List.mapi(
      items,
      ~f=(pos, item) => {
        let reading = ref(false);
        let result =
          lazy(
            {
              reading := true;
              Exn.protect(
                ~f=() => f(read(pos), item),
                ~finally=() => reading := false,
              );
            }
          );
        Option.iter(
          member_of_item(item),
          ~f=m => {
            let k = key(m);
            if (!Index.mem(table, k)) {
              let m = lazy(meaning(member_of_item(Lazy.force(result))));
              Index.add(table, k, (pos, reading, m));
            };
          },
        );
        result;
      },
    );
  {
    items: lazy(List.map(each, ~f=Lazy.force)),
    lookup: read(Int.max_value),
  };
};

let definition =
  fun
  | Manifest(ty) => Some(ty)
  | Abstract(_)
  | Missing => None;

let find_value = (ms, name) => definition(lookup(ms, ValueRoot(name)));
let find_type_def = (ms, name) => definition(lookup(ms, TypeRoot(name)));
let present = (ms, root) =>
  switch (lookup(ms, root)) {
  | Missing => false
  | Manifest(_)
  | Abstract(_) => true
  };

let has_type = (ms, name) => present(ms, TypeRoot(name));
let contains = (ms, m) => present(ms, key(m));

let has_hidden = items =>
  List.exists(items, ~f=(item: t) =>
    switch (item.term) {
    | SigType(_, None) => true
    | _ => false
    }
  );

/* Open the abstract declarations for one check. Keep sibling
   references relative to this same signature. */
let realize = (items, ~by) =>
  has_hidden(items)
    ? List.map(items, ~f=item =>
        switch (member_of_item(item)) {
        | Some(TypeAbstract(name, params)) =>
          switch (by(name, params)) {
          | Some(def) => item_of_member(TypeManifest(name, def))
          | None => item
          }
        | _ => item
        }
      )
    : items;

let hidden_kind = params => TypKind.of_param_count(List.length(params));
