open Language;

type change = (option(Binding.t), Binding.t);

/* An unnamed parameter still takes a type argument. Keep its position
   until the old and new binders have been matched. */
let type_bindings = patterns =>
  List.map(patterns, ~f=p =>
    TPat.tyvar_of_utpat(p)
    |> Option.map(~f=n =>
         Binding.{
           name: TyVar.written(n),
           id: TPat.rep_id(TPat.unwrap_parens(p)),
         }
       )
  );

/* An alias binds its head and the parameters used in its definition. */
let type_names = (~params, tp) =>
  switch (TPat.alias_head(tp)) {
  | None => []
  | Some((_, head, args)) =>
    type_bindings(params ? [head, ...args] : [head])
  };

/* A poly in an annotation and each implicit typfun it introduces have
   different ids. Pair them by where the parameter was written, including
   the first use of a parameter quantified implicitly. */
let variable_binding = ((x, place)) =>
  Option.map(place, ~f=id =>
    Binding.{
      name: TyVar.written(x),
      id,
    }
  );

/* Each written argument group is applied separately, even when two
   consecutive groups both take types. */
[@deriving eq]
type slot_kind =
  | Value(int, Pat.position)
  | TypeArgument(int)
  | Annotation(list((int, option(Label.status))), int)
  | ReturnAnnotation(list((int, option(Label.status))), int)
  | Type;

let binding_slots = (info: Info.t) => {
  let values_of = (~argument=0, p) =>
    List.map(Pat.binding_slots(p), ~f=((at, b)) =>
      (Value(argument, at), b)
    );
  let types = (~kind=Type, bindings) =>
    List.map(bindings, ~f=b => (kind, b));
  let annotation = (~kind, t) =>
    List.concat_map(
      ImplicitQuantification.annotation_groups(t), ~f=((path, i, group)) =>
      List.map(group, ~f=v =>
        (kind(path, i), Option.bind(v, ~f=variable_binding))
      )
    );
  let annotations = p =>
    annotation(
      ~kind=(path, i) => Annotation(path, i),
      ImplicitQuantification.written_type(p),
    );
  let values = p =>
    switch (SugaredLet.detect(p)) {
    | Some((f, args, ret)) =>
      /* Only the part of the function header in the edit can introduce
         a new spelling. Leave the original body out of rule 1. */
      let (_, def) = SugaredLet.desugar(p, Exp.temp(EmptyHole));
      let (head, own) =
        ImplicitQuantification.quantify_pat(~ctx=Info.ctx_of(info), ~def, f);
      values_of(f)
      @ List.concat_mapi(args, ~f=(i, param) =>
          switch (param) {
          | SugaredLet.Values(p) => values_of(~argument=i + 1, p)
          | Types(tp) =>
            types(
              ~kind=TypeArgument(i + 1),
              type_bindings(TPat.binders_of(tp)),
            )
          }
        )
      @ List.map(own, ~f=v => (Type, variable_binding(v)))
      @ annotations(head)
      @ Option.value_map(
          ret,
          ~default=[],
          ~f=annotation(~kind=(path, i) => ReturnAnnotation(path, i)),
        );
    | None => values_of(p) @ annotations(p)
    };
  switch (info) {
  | InfoPat({ user_term, _ }) => values(user_term)
  | InfoMPat({ user_term, _ }) => values(MPat.to_pat(user_term))
  | InfoTPat({ user_term, _ }) => types(type_names(~params=true, user_term))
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

let changes = (before, after): result(list(change), string) => {
  let old_slots = binding_slots(before);
  let new_slots = binding_slots(after);
  let old_bindings = List.filter_map(old_slots, ~f=snd);
  let new_bindings = List.filter_map(new_slots, ~f=snd);
  let same_slot = ((ka, a), (kb, b)) =>
    equal_slot_kind(ka, kb)
    && Bool.equal(Option.is_some(a), Option.is_some(b));
  if (List.is_empty(old_bindings)) {
    /* Naming a hole or wildcard has no existing uses to rewrite. */
    Ok(
      List.map(new_bindings, ~f=b => (None, b)),
    );
  } else if (List.equal(same_slot, old_slots, new_slots)) {
    Ok(
      List.map2_exn(old_bindings, new_bindings, ~f=(a, b) => (Some(a), b)),
    );
  } else if (List.length(old_bindings) == List.length(new_bindings)) {
    Error(
      "Cannot rewrite use sites: keep value and type parameters, type parameter holes, pattern holes and wildcards in the same positions with the same tuple labels.",
    );
  } else {
    let describe = bindings => {
      let names = Binding.variable_names(bindings);
      string_of_int(List.length(names))
      ++ " name(s) ("
      ++ String.concat(~sep=", ", names)
      ++ ")";
    };
    Error(
      "Cannot rewrite use sites: the old pattern binds "
      ++ describe(old_bindings)
      ++ " but the new pattern binds "
      ++ describe(new_bindings)
      ++ ". Keep the same number of bound names, or update the definition and body references explicitly.",
    );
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
    let site = Option.value(Info.written_binding_site(info), ~default=t.id);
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
let member_read = (info: Info.t) =>
  switch (info) {
  | InfoSig({ user_term, _ }) =>
    Option.map(Sig.declared_by(user_term), ~f=fst)
  /* Info knows all the selection forms outside signatures. */
  | _ => Option.bind(Info.selection_label(info), ~f=Label.name)
  };

/* Equality looks through casts, even on arguments passed as Int. A
   literal atom on either side rules out pairing module members by name. */
let compares_modules = (e: Exp.t) => {
  let atom = e =>
    switch (Exp.strip_wrappers(e).term) {
    | Atom(_) => true
    | _ => false
    };
  switch (e.term) {
  | BinOp(op, left, right) =>
    switch (Operators.semantics_of_bin_op(op)) {
    | DefinedPoly(_) => !atom(left) && !atom(right)
    | Defined(_)
    | Undefined(_) => false
    }
  /* Only binary operators dispatch to poly_equal. The traversal checks
     each subexpression separately, including inside library definitions. */
  | _ => false
  };
};

/* Builtins.hazel_fns is in declaration order. A definition can compare
   directly (mem) or use an earlier definition that does (unique). */
let comparing_builtins =
  lazy(
    List.fold(
      Builtins.hazel_fns,
      ~init=String.Set.empty,
      ~f=(names, fn) => {
        let body = fn.imp.body;
        Option.is_some(Exp.find_subterm(~f=compares_modules, body))
        || List.exists(Exp.free_vars(body), ~f=Set.mem(names))
          ? Set.add(names, fn.name) : names;
      },
    )
  );

/* Check the reference, so passing a builtin as a value also counts. */
let uses_equality = (info: Info.t) =>
  switch (info) {
  | InfoExp({ user_term: { term: Var(name), _ }, _ }) =>
    Option.is_none(Info.get_binding_site(info))
    && Set.mem(Lazy.force(comparing_builtins), name)
  | InfoExp({ user_term, _ }) => compares_modules(user_term)
  | InfoPat(_)
  | InfoMPat(_)
  | InfoTPat(_)
  | InfoTyp(_)
  | InfoLabel(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoDrv(_)
  | Secondary(_) => false
  };

/* Mod.type_name is for evaluated items. A written member can
   still have parameters and parentheses. */
let exported = item =>
  switch (Mod.pat(item)) {
  | Some(TPat(tp)) => List.filter_opt(type_names(~params=false, tp))
  | _ => Option.value_map(Mod.binder(item), ~default=[], ~f=Pat.bindings)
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
        when List.exists(exported(user_term), ~f=b => Id.equal(b.id, id)) =>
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
  let clashes = item => List.exists(exported(item), ~f=b => matches(b.name));
  if (List.exists(others, ~f=clashes)) {
    Some("the module has another member with the old or new name.");
  } else if (Id.Map.exists(before, ~f=info =>
               Option.exists(member_read(info), ~f=matches)
             )) {
    Some(
      "a selection or signature may refer to this member by its old or new name.",
    );
  } else if (Id.Map.exists(before, ~f=uses_equality)) {
    Some("module equality may depend on this member's name.");
  } else {
    None;
  };
};

/* Only uses with ids in both maps were kept by the edit. The edited
   pattern and the exports made by statics can have new ids. */
let capture = (~before, ~after, (old, by): change) => {
  let refers = (info, id) =>
    Option.exists(Info.written_binding_site(info), ~f=Id.equal(id));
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
  | None =>
    let errors = ErrorPrint.all(after);
    if (List.length(errors) > List.length(ErrorPrint.all(before))) {
      Error(
        "Not applying the rename: rewriting the use sites would introduce new static error(s): "
        ++ String.concat(~sep=", ", errors),
      );
    } else {
      Ok(result);
    };
  };
};
