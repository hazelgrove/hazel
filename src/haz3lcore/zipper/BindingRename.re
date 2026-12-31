open Language;

type change = (option(Binding.t), Binding.t);

/* An alias binds its head and the parameters used in its definition. */
let type_names = tp =>
  switch (TPat.alias_head(tp)) {
  | None => []
  | Some((_, head, params)) =>
    List.filter_map([head, ...params], ~f=p =>
      TPat.tyvar_of_utpat(p)
      |> Option.map(~f=n =>
           Binding.{
             name: TyVar.written(n),
             id: TPat.rep_id(TPat.unwrap_parens(p)),
           }
         )
    )
  };

let bindings = (info: Info.t) => {
  let values = p =>
    switch (SugaredLet.detect(p)) {
    | Some((f, args, _)) =>
      List.concat_map(
        [f, ...SugaredLet.value_params(args)],
        ~f=Pat.bindings,
      )
    | None => Pat.bindings(p)
    };
  switch (info) {
  | InfoPat({ user_term, _ }) => values(user_term)
  | InfoMPat({ user_term, _ }) => values(MPat.to_pat(user_term))
  | InfoTPat({ user_term, _ }) => type_names(user_term)
  | InfoExp(_)
  | InfoTyp(_)
  | InfoLabel(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoDrv(_)
  | Secondary(_) => raise(Failure("Expected a pattern"))
  };
};

/* MapPiece descends into tiles. A projector has its own syntax. */
let map_tiles = (f, z) => {
  let rec rename = (p: Piece.t): Piece.t =>
    switch (p) {
    | Tile(t) => Option.value_map(f(t), ~default=p, ~f=t => Piece.Tile(t))
    | Projector(pr) =>
      let syntax =
        List.hd_exn(Zipper.MapPiece.of_segment(updater, [pr.syntax]));
      phys_equal(syntax, pr.syntax)
        ? p
        : Projector({
            ...pr,
            syntax,
          });
    | Grout(_)
    | Secondary(_) => p
    }
  and updater = p => [rename(p)];
  Zipper.MapPiece.go(updater, z);
};

/* Only lexical uses. An exported label is checked separately. */
let rewrite = (~before, changes: list(change), z) => {
  let names =
    List.filter_map(changes, ~f=((old, by)) =>
      Option.bind(old, ~f=(old: Binding.t) =>
        String.equal(old.name, by.name)
          ? None : Some((old.id, (old.name, by.name)))
      )
    )
    |> Id.Map.of_list;
  let update = (t: Tile.t) => {
    open Util.OptUtil.Syntax;
    let* info = Statics.Map.lookup(t.id, before);
    let site = Option.value(Info.get_binding_site(info), ~default=t.id);
    let* (old, name) = Id.Map.find(names, site);
    let* token = Tile.single_token(t);
    String.equal(token, old)
      ? Some({
          ...t,
          form: Tok(name),
        })
      : None;
  };
  Id.Map.is_empty(names) ? z : map_tiles(update, z);
};

/* A selection through an unknown type need not resolve. A signature can
   specify a member even if the module is never selected directly. */
let member_read = (map, info: Info.t) =>
  switch (info) {
  | InfoSig({ user_term, _ }) =>
    Option.map(Sig.declared_by(user_term), ~f=fst)
  | InfoLabel({ user_term, _ }) =>
    switch (Statics.Map.parent_term_of(map, Label.rep_id(user_term))) {
    | Some(
        Exp({ term: Dot(_), _ }) | Pat({ term: Qualified(_), _ }) |
        Typ({ term: ProdProjection(_) | Path(Select(_)), _ }),
      ) =>
      Label.name(user_term)
    /* Tuple labels cannot select module members. */
    | _ => None
    }
  | InfoExp(_)
  | InfoPat(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoMPat(_)
  | InfoMod(_)
  | InfoHyp(_)
  | InfoDrv(_)
  | Secondary(_) => None
  };

let exports = (item, id) =>
  switch (Mod.pat(item)) {
  | Some(TPat(tp)) =>
    Option.exists(TPat.alias_head(tp), ~f=((_, head, _)) =>
      Id.equal(TPat.rep_id(head), id)
    )
  | _ =>
    Option.exists(Mod.binder(item), ~f=p =>
      List.exists(Pat.bindings(p), ~f=b => Id.equal(b.id, id))
    )
  };

/* Parameters are local, only the head of a function is exported. */
let other_members = (after, id) => {
  open Util.OptUtil.Syntax;
  let* info = Statics.Map.lookup(id, after);
  List.find_map(Info.ancestors_of(info), ~f=owner =>
    switch (
      Statics.Map.lookup(owner, after),
      Statics.Map.parent_term_of(after, owner),
    ) {
    | (
        Some(InfoMod({ user_term, _ })),
        Some(Exp({ term: Module(items), _ })),
      )
        when exports(user_term, id) =>
      Some(
        List.filter(items, ~f=item => !Id.equal(Mod.rep_id(item), owner)),
      )
    | _ => None
    }
  );
};

let member_refusal = (~before, ~after, (old, by): change) => {
  open Util.OptUtil.Syntax;
  let* others = other_members(after, by.id);
  let names = [
    by.name,
    ...List.map(Option.to_list(old), ~f=(b: Binding.t) => b.name),
  ];
  let matches = List.mem(names, ~equal=String.equal);
  let clashes = item =>
    List.exists(Mod.labels(item), ~f=matches)
    || Option.exists(Mod.type_name(item), ~f=matches);
  if (List.exists(others, ~f=clashes)) {
    Some("the module has another member with the old or new name.");
  } else if (Id.Map.exists(before, ~f=info =>
               Option.exists(member_read(before, info), ~f=matches)
             )) {
    Some(
      "a selection or signature may refer to this member by its old or new name.",
    );
  } else {
    None;
  };
};

/* Only uses with ids in both maps were kept by the edit. The edited
   pattern and the exports made by statics can have new ids. */
let capture = (~before, ~after, (old, by): change) => {
  let refers = (info, id) =>
    Option.exists(Info.get_binding_site(info), ~f=Id.equal(id));
  Id.Map.existsi(before, ~f=(~key, ~data) =>
    Option.exists(Statics.Map.lookup(key, after), ~f=now =>
      !
        Bool.equal(
          Option.exists(old, ~f=(b: Binding.t) => refers(data, b.id)),
          refers(now, by.id),
        )
    )
  );
};

let check = (~before, ~after, (old, by) as change: change) => {
  let was =
    Option.value_map(old, ~default="a hole", ~f=(b: Binding.t) =>
      "\"" ++ b.name ++ "\""
    );
  let refuse = why =>
    Some("Not renaming " ++ was ++ " to \"" ++ by.name ++ "\": " ++ why);
  if (Option.exists(old, ~f=(b: Binding.t) => String.equal(b.name, by.name))) {
    None;
  } else {
    switch (member_refusal(~before, ~after, change)) {
    | Some(why) => refuse(why)
    | None when capture(~before, ~after, change) =>
      refuse("a use would refer to a different binding or lose its binding.")
    | None => None
    };
  };
};

let apply = (~before, ~recheck, changes, z) => {
  let result = rewrite(~before, changes, z);
  let after = recheck(result);
  switch (List.find_map(changes, ~f=check(~before, ~after))) {
  | Some(why) => Error(why)
  | None => Ok((result, after))
  };
};
