open Util;
[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | SigLet
  | SigTypeAbstract
  | SigReadonlyType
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
  | SigType(_, _, None) => SigTypeAbstract
  | SigType(Readonly, _, Some(_)) => SigReadonlyType
  | SigType(_, _, Some(_)) => SigType
  | SigModule(_) => SigModule;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid signature item"
  | MultiHole => "Broken signature item"
  | EmptyHole => "Signature hole"
  | SigLet => "Let declaration"
  | SigTypeAbstract => "Hidden type declaration"
  | SigReadonlyType => "Readonly type declaration"
  | SigType => "Type declaration"
  | SigModule => "Module declaration";

let temp: term => t = term => {
  term,
  annotation: IdTagged.IdTag.temp(),
};

/* ==================== Member view ====================
   A signature type is a dependent record: later items may mention earlier
   type members by their bare name. Canonical items are
   `SigLet(Plain, Asc(Var x, τ))`, `SigModule(Plain, Asc(Var m, τ))` and
   `SigType(Plain, Var T, τ)`; a `module m : S` member is a value member. In a
   closed signature (TypeDecl.close) every item declares a member, and no two
   members share a name and kind. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type exposure =
  | Visible(TermBase.Typ.t)
  /* The optional sum describes the patterns available through the path.
     It never defines the member for type comparison or normalization. */
  | Hidden(list(TermBase.TPat.t), option(TermBase.Typ.t));

[@deriving (show({ with_path: false }), sexp, yojson)]
type member =
  | Val(Var.t, TermBase.Typ.t)
  | Type(Var.t, exposure);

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
  | TypeParams(_)
  | Ap(_) => Unnamed(NotAName)
  };
let read_pat = (p: TermBase.Pat.t): reading =>
  switch (name_in_pat(p)) {
  | Name(x, _, ty) =>
    Member(Val(x, Option.value(ty, ~default=Build.Typ.unknown(Internal))))
  | Unnamed(reading) => reading
  };

/* Look through only the binders of a sum declaration. A hole can
   become a sum while editing, but offers no constructors yet. */
let rec sum_body = (ty: TermBase.Typ.t) =>
  switch (ty.term) {
  | Rec(_, body)
  | TypAbs(_, body)
  | Parens(body)
  | Projector(_, body) => sum_body(body)
  /* Only wrappers and binders can lead to a sum body. */
  | _ => ty
  };
let is_sum = ty =>
  switch (sum_body(ty).term) {
  | Sum(_)
  | Unknown(_) => true
  /* Only a sum or an unfinished definition permits readonly. */
  | _ => false
  };
let hidden_sum = (ty: TermBase.Typ.t) => {
  let rec parameters = (ty: TermBase.Typ.t) =>
    switch (ty.term) {
    | Rec(_, body) => parameters(body)
    | TypAbs(tp, _) => TermBase.TPat.binders_of(tp)
    /* Only an abstraction binds parameters here. */
    | _ => []
    };
  Hidden(parameters(ty), Some(ty));
};

let read_item = (item: t): reading =>
  switch (item.term) {
  | SigLet(_, p) => read_pat(p)
  /* Only definitions take parameters. A signature declares a name
     with its whole type, including any explicit poly and arrows. */
  | SigModule(_, mp) => read_pat(MPat.to_pat(mp))
  | SigType(Readonly, { term: Var(name), _ }, Some(ty)) =>
    Member(Type(TyVar.written(name), hidden_sum(ty)))
  | SigType(_, { term: Var(name), _ }, Some(ty)) =>
    Member(Type(TyVar.written(name), Visible(ty)))
  | SigType(_, tp, None) =>
    switch (TermBase.TPat.alias_head(tp)) {
    | Some((name, _, params)) =>
      Member(Type(TyVar.written(name), Hidden(params, None)))
    | None => Incomplete
    }
  | SigType(_, _, _)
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

let members = (items: list(t)): list(member) =>
  List.filter_map(~f=member_of_item, items);

/* As in find_value and find_type_def, the first declaration wins. */
let index_members = declared =>
  List.fold_right(
    declared,
    ~init=(String.Map.empty, String.Map.empty),
    ~f=(member: member, (types, values)) =>
    switch (member) {
    | Type(key, data) => (Map.set(types, ~key, ~data), values)
    | Val(key, data) => (types, Map.set(values, ~key, ~data))
    }
  );

let contains = ((types, values), member: member) =>
  switch (member) {
  | Type(x, _) => Map.mem(types, x)
  | Val(x, _) => Map.mem(values, x)
  };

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

let has_hole_item = (items: list(t)): bool =>
  List.exists(~f=is_hole, items);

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
  | Type(name, Hidden(_, Some(ty))) =>
    temp(SigType(Readonly, Build.TPat.var(name), Some(ty)))
  | Type(name, Hidden(params, None)) =>
    let head = Build.TPat.var(name);
    temp(
      SigType(
        Plain,
        List.is_empty(params) ? head : Build.TPat.param(head, params),
        None,
      ),
    );
  | Type(name, Visible(ty)) => Build.Sig.sig_type(Build.TPat.var(name), ty)
  };

let named_by = (id: Id.t, name: Annotated.t('a, IdTagged.IdTag.t)) => {
  ...name,
  annotation: {
    ...name.annotation,
    ids: [id],
  },
};

let type_item =
    (~readonly=false, ~id: Id.t, name: string, ty: TermBase.Typ.t): t =>
  temp(
    SigType(
      readonly ? Readonly : Plain,
      named_by(id, Build.TPat.var(name)),
      Some(ty),
    ),
  );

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
let declared_value = (item: t): option((Var.t, Id.t)) => {
  let in_pat = p =>
    switch (name_in_pat(p)) {
    | Name(x, id, _) => Some((x, id))
    | Unnamed(_) => None
    };
  switch (item.term) {
  | SigLet(_, p) => in_pat(p)
  | SigModule(_, mp) => in_pat(MPat.to_pat(mp))
  | SigType(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };
};

let value_name_id = (items: list(t), name: Var.t): option(Id.t) =>
  List.filter_map(items, ~f=declared_value)
  |> List.Assoc.find(_, name, ~equal=String.equal);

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
    | TypeParams(_)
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
    | Arguments(_)
    | TypeParams(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => mp
    };
  switch (item.term) {
  | SigLet(q, p) => {
      ...item,
      term: SigLet(q, pat_map(p)),
    }
  | SigType(q, tp, ty) => {
      ...item,
      term: SigType(q, tp, Option.map(ty, ~f)),
    }
  | SigModule(q, mp) => {
      ...item,
      term: SigModule(q, mpat_map(mp)),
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
    | Some(Type(_))
    | None => item
    }
  );

let typ_of_item = TermBase.typ_of_sig_item;

let has_unknown_type = (item: t): bool =>
  (
    switch (item.term) {
    | SigType(_)
    | EmptyHole
    | MultiHole(_)
    | Invalid(_) => false
    | SigLet(_)
    | SigModule(_) => true
    }
  )
  && Option.is_some(member_of_item(item))
  && Option.is_none(typ_of_item(item));

/* What an item of a signature as written declares, for the items after it: the
   name as written, which is its label, and the name its mentions have once they
   are resolved, that of its site: its name's pattern, as for an alias and for a
   variable. */
let declared_by = (item: t): option((string, TyVar.t)) =>
  switch (item.term) {
  | SigType(_, tp, _) =>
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
  List.folding_map(items, ~init=[], ~f=(declared, item) =>
    switch (declared_by(item)) {
    | Some((written, _) as declares)
        when
          !
            List.mem(
              declared,
              (declares_type(item), written),
              ~equal=[%derive.eq: (bool, string)],
            ) => (
        [(declares_type(item), written), ...declared],
        (item, Some(declares)),
      )
    | Some(_)
    | None => (declared, (item, None))
    }
  );

let value_names = (ms: list(member)): list(Var.t) =>
  List.filter_map(
    ~f=
      fun
      | Val(x, _) => Some(x)
      | Type(_) => None,
    ms,
  );

let type_names = (ms: list(member)): list(Var.t) =>
  List.filter_map(
    ~f=
      fun
      | Type(x, _) => Some(x)
      | Val(_) => None,
    ms,
  );

/* Whether two members are the same name of the same kind: values and
   modules share a namespace, type members have their own. */
let same_kind = (a: member, b: member) =>
  switch (a, b) {
  | (Val(x, _), Val(y, _))
  | (Type(x, _), Type(y, _)) => String.equal(x, y)
  | (Val(_), Type(_))
  | (Type(_), Val(_)) => false
  };

let find_value = (ms: list(member), name: Var.t): option(TermBase.Typ.t) =>
  List.find_map(
    ~f=
      fun
      | Val(x, ty) when String.equal(x, name) => Some(ty)
      | Val(_)
      | Type(_) => None,
    ms,
  );

let find_type_def = (ms: list(member), name: Var.t): option(TermBase.Typ.t) =>
  List.find_map(
    ~f=
      fun
      | Type(x, Visible(ty)) when String.equal(x, name) => Some(ty)
      | Val(_)
      | Type(_) => None,
    ms,
  );

let find_hidden = (ms: list(member), name) =>
  List.find_map(
    ms,
    ~f=
      fun
      | Type(x, Hidden(params, patterns)) when String.equal(x, name) =>
        Some((params, patterns))
      | Type(_)
      | Val(_) => None,
  );
let hidden_params = (ms, name) => Option.map(find_hidden(ms, name), ~f=fst);
let patterns = (ms, name) => Option.bind(find_hidden(ms, name), ~f=snd);
let hidden_kind = params => TypKind.of_param_count(List.length(params));
let has_type = (ms, name) =>
  List.exists(
    ms,
    ~f=
      fun
      | Type(x, _) => String.equal(x, name)
      | Val(_) => false,
  );
