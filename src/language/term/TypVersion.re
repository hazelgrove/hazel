open Core;
module Typ = TermBase.Typ;

/* Where [ty] itself, not a part of it, declares a name: the places a use of
   the name jumps to (Statics.Map.binding_site_of, MatchedTyp.ana_ctr_decl). */
let sites = (ty: Typ.t): list(Id.t) =>
  switch (ty.term) {
  | Sum(variants) =>
    List.filter_map(
      variants,
      ~f=
        fun
        | ConstructorMap.Variant(_, { ids, _ }, _) => List.hd(ids)
        | BadEntry(_) => None,
    )
  | TupLabel(label, _) => [IdTagged.rep_id(label)]
  | Sig(s) =>
    List.filter_map(Sig.items(s), ~f=(item: TermBase.Sig.t) =>
      switch (item.term) {
      | SigType(tp, _)
      | SigTypeAbstract(tp) => Some(IdTagged.rep_id(tp))
      | SigModule(p) => MPat.name_id(p)
      /* A value member is looked for in no type. */
      | SigLet(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => None
      }
    )
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | ExplicitNonlabel
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | TypeMember(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_) => []
  };

/* What equality leaves out of a type, "" for most; of two equal types these are
   the same only if all of it is. Each part's stands by its place among the
   nodes, and a long one is hashed, so that a type in many places of another
   costs once. VALID for good: it depends on the type alone. */
let table: ObjectTable.t(Typ.t, string) = ObjectTable.create();
let rec left_out = (ty: Typ.t): string =>
  ObjectTable.find_or_add(
    table,
    ty,
    () => {
      let said = ref([]);
      let nodes = ref(0);
      let say = s =>
        said := [Int.to_string(nodes^) ++ "(" ++ s ++ ")", ...said^];
      let node = (continue, t: IdTagged.t(_)) => {
        incr(nodes);
        Option.iter(t.annotation.lexeme, ~f=s => say(String.escaped(s)));
        continue(t);
      };
      let f_typ = (continue, t: Typ.t) =>
        if (phys_equal(t, ty)) {
          switch (t.term) {
          | Unknown(Hole(Invalid(s))) => say("!" ++ String.escaped(s))
          /* Any other type is told apart by equality. */
          | _ => ()
          };
          List.iteri(sites(t), ~f=(i, id)
            /* What declares it is nowhere in the program. */
            =>
              if (!Id.equal(id, Id.invalid)) {
                say(Int.to_string(i) ++ "@" ++ Id.to_string(id));
              }
            );
          node(continue, t);
        } else {
          incr(nodes);
          switch (left_out(t)) {
          | "" => ()
          | s => say(s)
          };
          t;
        };
      ignore(
        Typ.map_term(
          ~f_exp=node,
          ~f_pat=node,
          ~f_typ,
          ~f_tpat=node,
          ~f_rul=node,
          ~f_mod=node,
          ~f_sig=node,
          ~f_mpat=node,
          ty,
        ),
      );
      let all = String.concat(said^);
      String.length(all) <= 64 ? all : Stdlib.Digest.string(all);
    },
  );

let same = (a: Typ.t, b: Typ.t): bool =>
  phys_equal(a, b)
  || Equality.syntactic.typ(a, b)
  && String.equal(left_out(a), left_out(b));

let declared_as = (~copy: Typ.t, ty: Typ.t): (Typ.t => Typ.t) => {
  let all = (ty: Typ.t): list(Id.t) => {
    let acc = ref([]);
    TypWalk.each(t => acc := List.rev_append(sites(t), acc^), ty);
    acc^;
  };
  /* A copy has the parts of the original in the same order. */
  let ids =
    switch (List.zip(all(copy), all(ty))) {
    | Ok(pairs) =>
      List.fold(pairs, ~init=Id.Map.empty, ~f=(ids, (key, data)) =>
        Id.Map.set(ids, ~key, ~data)
      )
    | Unequal_lengths => Id.Map.empty
    };
  let changed = ref(false);
  let node = (continue, t: IdTagged.t(_)) =>
    continue(
      List.exists(t.annotation.ids, ~f=Id.Map.mem(ids))
        ? {
          changed := true;
          {
            ...t,
            annotation: {
              ...t.annotation,
              ids:
                List.map(t.annotation.ids, ~f=id =>
                  Option.value(Id.Map.find(ids, id), ~default=id)
                ),
            },
          };
        }
        : t,
    );
  let f_typ = TypWalk.once(node);
  ty => {
    changed := false;
    let ty' =
      Typ.map_term(~f_typ, ~f_tpat=node, ~f_pat=node, ~f_mpat=node, ty);
    changed^ ? ty' : ty;
  };
};
