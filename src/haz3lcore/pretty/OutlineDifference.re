/* A projection of Typ.diff, not another comparison. In particular it
   pairs members by namespace, name and occurrence, in either order. */
open Language;
type side = {
  full: Typ.t,
  focus: Typ.t,
  marks: Id.Set.t,
  location: string,
  reveal: Id.Set.t,
};
type noun =
  | Member
  | Entry;
type t = {
  expected: side,
  actual: side,
  agree: int,
  noun,
};

/* Give occurrences of shared parts different ids before asking which
   tokens are different, as TypToSegment does. Bound unsharing first. */
let shown = (ctx, ty) => {
  /* Only look through an alias on a static type. Naming can already
     have opened the signature for display. */
  let exposed =
    Typ.is_sig(ty)
      ? ty
      : (
        switch (Typ.head_sig(ctx, ty)) {
        | Some(s) => Typ.fresh(Sig(s))
        | None => ty
        }
      );
  Naming.called_applied(ctx, exposed)
  |> Typ.members_as_written
  |> Typ.cut_to_show
  |> Typ.replace_temp
  |> Typ.uniquify_ids
  |> fst;
};

let member_name = (item: Sig.t) =>
  Option.map(Sig.member_of_item(item), ~f=m =>
    switch (Sig.key(m)) {
    | ValueRoot(name)
    | TypeRoot(name) => name
    }
  );

/* A path comes from the tokens Typ.diff marked. The index in a tuple
   is the original one, before agreeing entries are folded away. */
let field = (path, name) =>
  String.is_empty(path) ? name : path ++ "." ++ name;
let part = (path, name) =>
  String.is_empty(path) ? name : path ++ " · " ++ name;

let project = (ctx, other, full) => {
  let marks =
    Typ.diff(~ctx, ~unknown_matches=true, other, full) |> Id.Set.of_list;
  let marked = id => Id.Set.mem(marks, id);
  let changed = t => List.exists(Typ.all_ids(t), ~f=marked);
  let equal = ref(0);
  let members = ref(true);
  let first = ref(None);
  let reveal = ref(Id.Set.empty);
  let record = path =>
    if (Option.is_none(first^)) {
      first := Some(path);
    };
  let omit = (~member=false, t) =>
    if (changed(t)) {
      false;
    } else {
      incr(equal);
      if (!member) {
        members := false;
      };
      true;
    };
  let rec focus = (path, ty: Typ.t) => {
    if (Option.is_none(first^)) {
      reveal := Id.Set.add(reveal^, Typ.rep_id(ty));
    };
    if (marked(Typ.rep_id(ty))) {
      record(path);
      ty;
    } else {
      let descend = (name, child) =>
        changed(child) ? focus(part(path, name), child) : child;
      let visit_member = (item: Sig.t) => {
        let whole: Typ.t = {
          annotation: item.annotation,
          term: Sig(Open([item])),
        };
        switch (member_name(item)) {
        | None => Some(item)
        | Some(name) =>
          if (omit(~member=true, whole)) {
            None;
          } else {
            let path = field(path, name);
            if (Option.is_none(Sig.typ_of_item(item))) {
              record(path);
            };
            Some(Sig.map_typ(focus(path), item));
          }
        };
      };
      let visit_entry = (i, entry) =>
        if (omit({
              ...ty,
              term: Prod([entry]),
            })) {
          None;
        } else {
          let path =
            switch (TupleEntry.known_label_name(entry)) {
            | Some(name) => field(path, name)
            | None => part(path, "entry " ++ string_of_int(i + 1))
            };
          if (changed(TupleEntry.value(entry))) {
            Some(TupleEntry.map(focus(path), entry));
          } else {
            record(path);
            Some(entry);
          };
        };
      let visit_variant = v =>
        if (omit({
              ...ty,
              term: Sum([v]),
            })) {
          None;
        } else {
          Some(
            switch ((v: ConstructorMap.variant(Typ.t))) {
            | BadEntry(t) => ConstructorMap.BadEntry(focus(path, t))
            | Variant(name, ann, payload) =>
              let path = field(path, name);
              if (Option.is_none(payload)) {
                record(path);
              };
              Variant(name, ann, Option.map(payload, ~f=focus(path)));
            },
          );
        };
      let term: Typ.term =
        switch (ty.term) {
        | Sig(s) =>
          Sig(Open(List.filter_map(Sig.items(s), ~f=visit_member)))
        | Prod(entries) => Prod(List.filter_mapi(entries, ~f=visit_entry))
        | Sum(variants) => Sum(List.filter_map(variants, ~f=visit_variant))
        | Arrow(arg, result) =>
          let arg = descend("argument", arg);
          Arrow(arg, descend("result", result));
        | Parens(inner) => Parens(focus(path, inner))
        | List(inner) => List(focus(part(path, "element"), inner))
        | Poly(tp, inner) => Poly(tp, focus(path, inner))
        | Rec(tp, inner) => Rec(tp, focus(path, inner))
        | TypAbs(tp, inner) => TypAbs(tp, focus(path, inner))
        | Projector(data, inner) => Projector(data, focus(path, inner))
        | Unknown(_)
        | Atom(_)
        | DrvQuoteTy(_)
        | Var(_)
        | TypParamAp(_)
        | TypTuple(_)
        | Deferral
        | Label(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | TypeMember(_)
        | Path(_) =>
          record(path);
          ty.term;
        };
      {
        ...ty,
        term,
      };
    };
  };
  let focus = focus("", full);
  (
    {
      full,
      focus,
      marks,
      location: Option.value(first^, ~default=""),
      reveal: reveal^,
    },
    equal^,
    members^,
  );
};
let compare = (~ctx, ~expected, ~actual) => {
  let want = shown(ctx, expected);
  let have = shown(ctx, actual);
  let (expected, left, l) = project(ctx, have, want);
  let (actual, right, r) = project(ctx, want, have);
  {
    expected,
    actual,
    agree: max(left, right),
    noun: l && r ? Member : Entry,
  };
};
let location = ({ expected, actual, _ }) =>
  String.is_empty(expected.location) ? actual.location : expected.location;
