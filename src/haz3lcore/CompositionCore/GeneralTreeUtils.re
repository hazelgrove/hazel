open Language;
open Language.Statics;

/* The parts present in a declaration, in pattern, definition, body order. */
let declaration_parts = (info: Info.t) => {
  let none = (None, None, None);
  switch (info) {
  | InfoExp({ user_term, _ }) =>
    switch (Exp.term_of(user_term)) {
    | Theorem(pat, def, body)
    | Let(pat, def, body) => (
        Some(Pat.rep_id(pat)),
        Some(Exp.rep_id(def)),
        Some(Exp.rep_id(body)),
      )
    | TyAlias(tpat, def, body) => (
        Some(TPat.rep_id(tpat)),
        Some(Typ.rep_id(def)),
        Some(Exp.rep_id(body)),
      )
    | ModuleExp(mpat, def, body) => (
        Some(MPat.rep_id(mpat)),
        Some(Exp.rep_id(def)),
        Some(Exp.rep_id(body)),
      )
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | Constructor(_)
    | Fun(_)
    | TypFun(_)
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | ProofObject(_)
    | Forall(_)
    | FixF(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(_)
    | Closure(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | Parens(_)
    | Projector(_)
    | Module(_) => none
    }
  | InfoMod({ user_term: item, _ }) =>
    /* A module item has no body. An item is checked as part of its module. */
    let id = part => Option.map(part, ~f=Any.rep_id);
    (id(Mod.pat(item)), id(Mod.def(item)), None);
  | InfoPat(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoLabel(_)
  | InfoSig(_)
  | InfoMPat(_)
  | InfoDrv(_)
  | Secondary(_) => none
  };
};
/* The infos of the wanted parts of a binding, out of those of the program. A
   part is not checked again by itself: what it means can depend on where it
   stands. A function's name in `let f(x) = …` is no constructor pattern, and
   the definition in `let id : a -> a = fun (x : a) -> x` is checked in the
   `typfun` that its annotation puts around it. */
let subtree_of =
    (
      ~info: Info.t,
      ~orig_info_map: Id.Map.t(Info.t),
      ~of_pat: bool,
      ~of_def: bool,
      ~of_body: bool,
    )
    : Statics.Map.t => {
  let (pat, def, body) = declaration_parts(info);
  let roots =
    List.filter_opt([
      of_pat ? pat : None,
      of_def ? def : None,
      of_body ? body : None,
    ]);
  let is_root = List.mem(roots, ~equal=Id.equal);
  Id.Map.filteri(orig_info_map, ~f=(~key as id, ~data as part) =>
    is_root(id) || List.exists(Info.ancestors_of(part), ~f=is_root)
  );
};

/* The names that a binding's pattern binds, with their binding sites. Those of
   `let f(x) = ...` are f and, if PARAMS, its parameters. */
let binders_of = (~params: bool, pat: Info.t): Binding.s =>
  switch (pat) {
  | InfoPat({ user_term, _ }) =>
    switch (FunctionSugar.detect(user_term)) {
    | Some((f, args, _)) =>
      List.concat_map(~f=Pat.bindings, params ? [f, ...args] : [f])
    | None => Pat.bindings(user_term)
    }
  | InfoTPat({ user_term, _ }) =>
    switch (TPat.alias_head(user_term)) {
    | None => []
    | Some((name, head, args)) => [
        {
          Binding.name: TyVar.written(name),
          id: TPat.rep_id(head),
        },
        ...List.filter_map(params ? args : [], ~f=arg =>
             Option.map(TPat.tyvar_of_utpat(arg), ~f=x =>
               {
                 Binding.name: TyVar.written(x),
                 id: TPat.rep_id(arg),
               }
             )
           ),
      ]
    }
  /* Statics has already expanded each module binding to a let, with
     InfoPat at the module pattern's id. */
  | InfoMPat(_)
  | InfoExp(_)
  | InfoTyp(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoLabel(_)
  | InfoDrv(_)
  | Secondary(_) => raise(Failure("Pat is not a pattern"))
  };

/* A binder before an edit of its pattern, if there was one, and after. */
type renaming = (option(Binding.t), Binding.t);

/* A projector owns its syntax. Keep it and every unrelated subtree by
   identity. MapPiece descends through the tile children and the zipper. */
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

/* Writes the new names at the uses that BEFORE, the statics of the program
   before the edit, records for the old binders. The uses keep their ids. */
let rename_uses =
    (~before: Statics.Map.t, renamings: list(renaming), z: Zipper.t)
    : Zipper.t => {
  let names =
    List.fold(renamings, ~init=Id.Map.empty, ~f=(names, (old, by)) =>
      switch (old) {
      | Some(old) when !String.equal(old.name, by.name) =>
        Statics.Map.ids_referencing_binding(before, old.id)
        |> Id.Set.to_list
        |> List.fold(~init=names, ~f=(names, id) =>
             Id.Map.set(names, ~key=id, ~data=by.name)
           )
      | Some(_)
      | None => names
      }
    );
  Id.Map.is_empty(names)
    ? z
    : map_tiles(
        t =>
          Id.Map.find(names, t.id)
          |> Option.map(~f=name =>
               {
                 ...t,
                 form: Tok(name),
               }
             ),
        z,
      );
};

let refusal = ((old, by): renaming, reason: string): string => {
  let old =
    Option.value_map(old, ~default="a hole", ~f=(old: Binding.t) =>
      "\"" ++ old.name ++ "\""
    );
  "Not renaming " ++ old ++ " to \"" ++ by.name ++ "\": " ++ reason;
};

/* A label read through ? can denote a member at run time even though
   statics cannot link the two. Only the carrier matters: an unrelated
   tuple with a known type can use exactly the same label. */
let uncertain_read = (m: Statics.Map.t, old, by) => {
  let matches = x => String.equal(x, old) || String.equal(x, by);
  let unknown = e =>
    Statics.Map.lookup_exp(Exp.rep_id(e), m)
    |> Option.exists(~f=(i: Info.exp) =>
         Typ.is_unknown(Typ.weak_head_normalize(i.typ_ctx, i.syn_ty))
       );
  let expects_member = (typ_ctx, ana) =>
    switch (Typ.head_sig(typ_ctx, ana)) {
    | Some(s) =>
      List.exists(Sig.items(s), ~f=(item: Sig.t) =>
        switch (item.term) {
        | SigLet(p) => List.exists(Pat.bound_vars(p), ~f=matches)
        | SigModule(mp) => Option.exists(MPat.name(mp), ~f=matches)
        | SigType(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => false
        }
      )
    | None =>
      switch (Typ.weak_head_normalize(typ_ctx, ana).term) {
      | Prod(entries) =>
        List.exists(entries, ~f=entry =>
          switch (entry) {
          | Labeled(_, { term: Label(x), _ }, _) => matches(x)
          | Labeled(
              _,
              {
                term: Invalid(_) | EmptyHole | MultiHole(_) | ExplicitNonlabel,
                _,
              },
              _,
            )
          | Unlabeled(_) => false
          }
        )
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | Var(_)
      | List(_)
      | Arrow(_)
      | TypAbs(_)
      | TypParamAp(_)
      | TypTuple(_)
      | Deferral
      | Sum(_)
      | Label(_)
      | Parens(_)
      | Projector(_)
      | Rec(_)
      | Poly(_)
      | ProofOf(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | Sig(_)
      | TypeMember(_) => false
      }
    };
  let reads = info =>
    List.exists(Info.ancestors_of(info), ~f=id =>
      switch (Statics.Map.lookup(id, m)) {
      | Some(InfoExp({ user_term, ctx, _ })) =>
        switch (Exp.term_of(user_term)) {
        | Dot(e, label) =>
          Id.equal(Info.id_of(info), Label.rep_id(label)) && unknown(e)
        | Ap(_, fn, { term: Tuple([first, ..._]), _ }) =>
          switch (Statics.custom_statics_of_head(ctx, fn)) {
          | Some(SelectLabels | OmitLabels | ProjectLabels | GroupByLabel) =>
            unknown(TupleEntry.value(first))
          | Some(ToLvs | OmitAllLabels)
          | None => false
          }
        | Ap(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | DynamicErrorHole(_)
        | Deferral(_)
        | Undefined
        | Atom(_)
        | DrvQuote(_)
        | ListLit(_)
        | Constructor(_)
        | Fun(_)
        | TypFun(_)
        | Tuple(_)
        | LabelLit(_)
        | LivelitName(_)
        | Var(_)
        | ProofObject(_)
        | Forall(_)
        | FixF(_)
        | Use(_)
        | TypAp(_)
        | DeferredAp(_)
        | If(_)
        | Seq(_)
        | Test(_)
        | HintedTest(_)
        | Filter(_)
        | Closure(_)
        | Cons(_)
        | ListConcat(_)
        | UnOp(_)
        | BinOp(_)
        | BuiltinFun(_)
        | Match(_)
        | TupleExtension(_)
        | Asc(_)
        | Parens(_)
        | Projector(_)
        | Let(_)
        | Theorem(_)
        | TyAlias(_)
        | ModuleExp(_)
        | Module(_) => false
        }
      | Some(InfoPat({ user_term, ana, ctx, _ })) =>
        switch (Pat.term_of(user_term)) {
        | Tuple(_) => Typ.is_unknown(Typ.weak_head_normalize(ctx, ana))
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | Wild
        | Atom(_)
        | ListLit(_)
        | Constructor(_)
        | Cons(_)
        | Var(_)
        | Parens(_)
        | Projector(_)
        | Ap(_)
        | LabelLit(_)
        | Asc(_) => false
        }
      | Some(
          InfoTyp(_) | InfoTPat(_) | InfoMod(_) | InfoSig(_) | InfoMPat(_) |
          InfoLabel(_) |
          InfoDrv(_) |
          Secondary(_),
        )
      | None => false
      }
    );
  Id.Map.existsi(m, ~f=(~key as _, ~data as info) =>
    switch (info) {
    | InfoLabel({ user_term: { term: Label(x), _ }, _ })
    | InfoExp({ user_term: { term: LabelLit(x), _ }, _ }) =>
      matches(x)
      && Option.is_none(Statics.Map.binding_site_of(m, info))
      && reads(info)
    | InfoLabel({
        user_term:
          {
            term: Invalid(_) | EmptyHole | MultiHole(_) | ExplicitNonlabel,
            _,
          },
        _,
      }) =>
      false
    | InfoExp({ syn_ty, ana, typ_ctx, _ }) =>
      Typ.is_unknown(Typ.weak_head_normalize(typ_ctx, syn_ty))
      && expects_member(typ_ctx, ana)
    | InfoPat(_)
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoMPat(_)
    | InfoDrv(_)
    | Secondary(_) => false
    }
  );
};

/* A module exports the last item of a name in each namespace.
   Even without a path referring to it, a rename must not reveal an
   earlier item or hide a different one. SITES are the ids it writes to: with a
   signature, a member is also declared in each body. Only count an item's own
   binders (a parameter or a local definition is not a member). */
let member_refusal =
    (m: Statics.Map.t, sites: Id.Set.t, old: string, by: string)
    : option(string) => {
  open Info;
  let members = (item: Mod.t) =>
    Mod.pat(item)
    |> Option.bind(~f=p => Statics.Map.lookup(Any.rep_id(p), m))
    |> Option.value_map(
         ~default=[],
         ~f=info => {
           let named = is_type =>
             List.map(binders_of(~params=false, info), ~f=x => (is_type, x));
           switch (info) {
           | InfoTPat(_) => named(true)
           /* Value and module names share one namespace. */
           | InfoPat(_) => named(false)
           /* An unfinished item need not have a binding. */
           | InfoExp(_)
           | InfoTyp(_)
           | InfoMod(_)
           | InfoSig(_)
           | InfoMPat(_)
           | InfoLabel(_)
           | InfoDrv(_)
           | Secondary(_) => []
           };
         },
       );
  Id.Set.to_list(sites)
  /* Only a declaration can have sibling declarations. A module read
     from hundreds of other modules need not inspect all their items. */
  |> List.concat_map(~f=site =>
       switch (Statics.Map.lookup(site, m)) {
       | Some((InfoPat(_) | InfoMPat(_) | InfoTPat(_)) as info) =>
         Info.ancestors_of(info)
       | Some(
           InfoExp(_) | InfoMod(_) | InfoSig(_) | InfoTyp(_) | InfoLabel(_) |
           InfoDrv(_) |
           Secondary(_),
         )
       | None => []
       }
     )
  |> Id.Set.of_list
  |> Id.Set.to_list
  |> List.find_map(~f=id =>
       switch (Statics.Map.lookup(id, m)) {
       | Some(InfoExp({ user_term: { term: Module(items), _ }, _ })) =>
         let (renamed, others) =
           List.concat_map(items, ~f=members)
           |> List.partition_tf(~f=((_, x: Binding.t)) =>
                Id.Set.mem(sites, x.id)
              );
         let collision =
           List.find_map(others, ~f=((kind, x)) =>
             List.exists(renamed, ~f=((k, _)) => Bool.equal(k, kind))
             && (String.equal(x.name, old) || String.equal(x.name, by))
               ? Some(x.name) : None
           );
         switch (collision) {
         | Some(x) => Some("the module has another member \"" ++ x ++ "\".")
         | None =>
           List.exists(renamed, ~f=((is_type, _)) => !is_type)
           && uncertain_read(m, old, by)
             ? Some(
                 "a label on a value of unknown type may refer to this member.",
               )
             : None
         };
       /* Only an enclosing module has sibling items. */
       | _ => None
       }
     );
};

/* Whether statics reads the pattern `x` as `x=x`, as it does where the
   definition is a tuple with the one label x: then x is not the tuple but what
   is in it. */
let takes_label = (info: Info.t): bool =>
  switch (info) {
  | InfoPat({ label_inference: Some(SingletonLabelInference(_)), _ }) => true
  | InfoPat({ label_inference: Some(MultiLabelInference(_)) | None, _ })
  /* Only a pattern binds a name. */
  | InfoExp(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | InfoDrv(_)
  | Secondary(_) => false
  };

/* Why a renaming may not stay: a use refers to another binding AFTER it than
   it did BEFORE, or a pattern takes a label only in one of the programs. The
   binder is in the pattern with the id PAT_BEFORE, and then
   PAT_AFTER. */
let capture =
    (
      ~uses_before=?,
      ~before: Statics.Map.t,
      ~after: Statics.Map.t,
      ~pat_before: Id.t,
      ~pat_after: Id.t,
      (old, by) as renaming: renaming,
    )
    : option(string) => {
  let uses = (m, binder: Binding.t) =>
    Statics.Map.ids_referencing_binding(m, binder.id);
  let uses_before =
    switch (uses_before) {
    | Some(ids) => ids
    | None => Option.value_map(old, ~default=Id.Set.empty, ~f=uses(before))
    };
  let uses_after = uses(after, by);
  /* Of the uses that both programs have: not the binder itself, nor what
     statics makes up, as the uses that export a module's members. */
  let not_among = (uses', uses) =>
    Id.Set.to_list(uses)
    |> List.filter(~f=id =>
         !Id.Set.mem(uses', id)
         && Id.Map.mem(before, id)
         && Id.Map.mem(after, id)
       );
  let refers = id =>
    Id.Map.find(after, id)
    |> Option.bind(~f=Statics.Map.binding_site_of(after))
    |> Option.is_some;
  let lost = not_among(uses_after, uses_before);
  let changes_label =
    switch (old) {
    | Some(old) when !String.equal(old.name, by.name) =>
      let takes = (m, id) =>
        Id.Map.find(m, id) |> Option.exists(~f=takes_label);
      let differ = (id, id') =>
        !Bool.equal(takes(before, id), takes(after, id'));
      /* The edited pattern has new ids; every other one keeps its own. */
      differ(pat_before, pat_after)
      || differ(old.id, by.id)
      || Id.Map.existsi(before, ~f=(~key as id, ~data as prev) =>
           switch (prev) {
           | InfoPat(_) =>
             Option.exists(Id.Map.find(after, id), ~f=next =>
               !Bool.equal(takes_label(prev), takes_label(next))
             )
           /* Other terms do not match a label. */
           | _ => false
           }
         );
    | Some(_)
    | None => false
    };
  let collision =
    Option.bind(old, ~f=(old: Binding.t) =>
      String.equal(old.name, by.name)
        ? None : member_refusal(before, uses_before, old.name, by.name)
    );
  if (Option.is_some(collision)) {
    Some(refusal(renaming, Option.value_exn(collision)));
  } else if (changes_label) {
    Some(refusal(renaming, "a parameter would match a different label."));
  } else if (!List.is_empty(lost)) {
    Some(
      refusal(
        renaming,
        List.exists(lost, ~f=refers)
          ? "a use would refer to another \"" ++ by.name ++ "\"."
          : "a use of it would no longer be in its scope.",
      ),
    );
  } else if (!List.is_empty(not_among(uses_before, uses_after))) {
    Some(
      refusal(
        renaming,
        "a use of \""
        ++ by.name
        ++ "\" would refer to this definition instead.",
      ),
    );
  } else if (Id.Map.existsi(before, ~f=(~key, ~data as prev) =>
               switch (Id.Map.find(after, key)) {
               | None => false
               | Some(next) =>
                 let from = Statics.Map.binding_site_of(before, prev);
                 let to_ = Statics.Map.binding_site_of(after, next);
                 /* Pattern replacement in the assistant can give several binders
                    fresh ids. Their old/new sets of uses are checked above for
                    each pair. All surviving declarations must agree exactly. */
                 !Option.equal(Id.equal, from, to_)
                 && !Option.exists(from, ~f=id => !Id.Map.mem(after, id))
                 && !Option.exists(to_, ~f=id => !Id.Map.mem(before, id));
               }
             )) {
    Some(
      refusal(
        renaming,
        "another name would refer to a different definition.",
      ),
    );
  } else {
    None;
  };
};
