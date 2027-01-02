open Util;

/* Rename a binder together with every reference to it (#1292).

   The occurrences are the ones variable highlighting already shows
   (Statics.Map.var_highlight_ids): the binding site indicated at the caret,
   or the one the indicated reference resolves to, plus every term that
   resolves to that site. Each occurrence is a single-token tile, so the
   rename relabels those tiles in place, keeping their ids.

   Member names are part of a module's type. Renaming a member of a module
   or signature must rename the member in every structure related to it
   through that member (implementations, signatures, call arguments,
   aliases, branches, and nested structures), collected from what statics
   already records in the info map. If that set cannot be known for sure
   (e.g. a module or signature meets `?` or a hole item), the rename is
   refused and names the signature it belongs to. If the new name is
   already a member of any touched structure, or renaming would unshadow or
   export a shadowed module item, the rename is refused.

   A rename is refused rather than applied when it would not be a pure
   rename:
   - the new name must be a single atom of the same classes as the old one
     at each occurrence's position (Form.atomic_classes), so a variable
     stays a variable rather than becoming a keyword, literal, constructor,
     wildcard or operator;
   - every occurrence must be an editable tile spelled with the old name;
   - after the rename every term must resolve to the same binding site as
     before, so the new name neither captures other references nor is
     captured by an inner binder;
   - the rename must not make any term erroneous, e.g. a type alias named
     after a base type. */

let check_term = term =>
  fst(
    Language.Statics.mk(
      Language.CoreSettings.on,
      Language.Builtins.ctx_init(Some(Language.Operators.default_mode)),
      term,
    ),
  );

let statics = (~root: Sort.t, z: Zipper.t): Language.Statics.Map.t =>
  check_term(MakeTerm.from_zip_for_sem(z, ~root).term);

/* The binding site each term resolves to, including projection labels. */
let binding_sites = (info_map: Language.Statics.Map.t): Id.Map.t(Id.t) =>
  Id.Map.filter_map(
    info_map,
    ~f=Language.Statics.Map.binding_site_of(info_map),
  );

let preserves_bindings = (~before, after) =>
  Id.Map.equal(Id.equal, binding_sites(before), binding_sites(after));

/* Whether some term is erroneous in after but not in before */
let adds_errors =
    (~before: Language.Statics.Map.t, after: Language.Statics.Map.t): bool =>
  Id.Map.existsi(after, ~f=(~key, ~data) =>
    Language.Info.is_error(data)
    && !(
         Id.Map.find(before, key)
         |> Option.value_map(~default=false, ~f=Language.Info.is_error)
       )
  );

/* ==================== Module and signature members ==================== */

module MemberRename = {
  open Language;

  type kind =
    | Value
    | Type;

  let equal_kind = (a: kind, b: kind): bool =>
    switch (a, b) {
    | (Value, Value)
    | (Type, Type) => true
    | (Value, Type)
    | (Type, Value) => false
    };

  type structure =
    | ModStruct(Id.t, list(Mod.t), Info.exp)
    | SigStruct(Id.t, list(Sig.t), Info.typ);

  let lookup_structure =
      (info_map: Statics.Map.t, id: Id.t): option(structure) =>
    switch (Statics.Map.lookup(id, info_map)) {
    | Some(InfoExp({ user_term: { term: Module(items), _ }, _ } as exp)) =>
      Some(ModStruct(id, items, exp))
    | Some(InfoTyp({ user_term: { term: Sig(s), _ }, _ } as typ)) =>
      Some(SigStruct(id, Sig.items(s), typ))
    | Some(
        InfoDrv(_) | InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) |
        InfoMod(_) |
        InfoSig(_) |
        InfoHyp(_) |
        InfoMPat(_) |
        InfoLabel(_) |
        Secondary(_),
      )
    | None => None
    };

  /* All (name, binder_id) bindings of [kind] declared directly in [s]. */
  let bindings_in_structure =
      (kind: kind, s: structure): list((string, Id.t)) =>
    switch (s) {
    | ModStruct(_, items, _) =>
      List.concat_map(items, ~f=(item: Mod.t) =>
        switch (kind, item.term) {
        | (Value, ModLet(p, _))
        | (Value, ModRenamed(_, p, _)) =>
          Pat.bindings(SugaredLet.binder(p))
          |> List.map(~f=(b: Binding.t) => (b.name, b.id))
        | (Value, ModuleMod(mp, _)) =>
          Pat.bindings(SugaredLet.binder(MPat.to_pat(mp)))
          |> List.map(~f=(b: Binding.t) => (b.name, b.id))
        | (Value, ModVal(x, _)) => [(x, Id.invalid)]
        | (Type, ModType(tp, _)) =>
          switch (TPat.alias_head(tp)) {
          | Some((written, head, _)) => [
              (TyVar.written(written), TPat.rep_id(head)),
            ]
          | None => []
          }
        | (
            Value,
            ModType(_) | ModExp(_) | Invalid(_) | EmptyHole | MultiHole(_),
          )
        | (
            Type,
            ModLet(_) | ModRenamed(_) | ModuleMod(_) | ModVal(_) | ModExp(_) |
            Invalid(_) |
            EmptyHole |
            MultiHole(_),
          ) =>
          []
        }
      )
    | SigStruct(_, items, _) =>
      List.filter_map(items, ~f=(item: Sig.t) =>
        switch (kind, item.term) {
        | (Value, SigLet(_) | SigModule(_)) => Sig.declared_value(item)
        | (Type, SigType(tp, _)) =>
          TPat.alias_head(tp)
          |> Option.map(~f=((written, head, _)) =>
               (TyVar.written(written), TPat.rep_id(head))
             )
        | (
            Value,
            SigType(_) | SigHole(_) | Invalid(_) | EmptyHole | MultiHole(_),
          )
        | (
            Type,
            SigLet(_) | SigModule(_) | SigHole(_) | Invalid(_) | EmptyHole |
            MultiHole(_),
          ) =>
          None
        }
      )
    };

  let structure_has_hole = (kind: kind, s: structure): bool => {
    let holes =
      switch (s) {
      | ModStruct(_, items, _) => Mod.holes(items)
      | SigStruct(_, items, _) => Sig.holes(items)
      };
    switch (kind) {
    | Value => holes.values
    | Type => holes.types
    };
  };

  let binding_ids_named =
      (kind: kind, name: string, s: structure): list(Id.t) =>
    bindings_in_structure(kind, s)
    |> List.filter_map(~f=((n, id)) =>
         String.equal(n, name) ? Some(id) : None
       );

  /* The binding site [ci] refers to or defines, matching
     Statics.Map.var_highlight_ids. */
  let indicated_binding_id = (m: Statics.Map.t, ci: Info.t): option(Id.t) =>
    switch (Statics.Map.binding_site_of(m, ci)) {
    | Some(_) as b => b
    | None =>
      switch (ci) {
      | Info.InfoPat({ user_term: { term: Var(_), _ }, _ })
      | Info.InfoTPat({ user_term: { term: Var(_), _ }, _ })
      | Info.InfoMPat({ user_term: { term: Var(_), _ }, _ })
      | Info.InfoTyp({
          user_term: { term: Var(_), _ },
          expects:
            TypExpectation.ConstructorExpected(_, _) |
            TypExpectation.VariantExpected(_),
          _,
        }) =>
        Some(Info.id_of(ci))
      | InfoDrv(_)
      | InfoExp(_)
      | InfoPat(_)
      | InfoTyp(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoHyp(_)
      | InfoMPat(_)
      | InfoLabel(_)
      | Secondary(_) => None
      }
    };

  /* If [binding_id] is a member binder of a module literal or written
     signature, return (structure_id, kind, written_name). */
  let member_of_binding =
      (info_map: Statics.Map.t, binding_id: Id.t)
      : option((Id.t, kind, string)) => {
    open OptUtil.Syntax;
    let* info = Statics.Map.lookup(binding_id, info_map);
    let rec climb_value = (ancs: list(Id.t)): option((Id.t, kind, string)) =>
      switch (ancs) {
      | [] => None
      | [anc, ...rest] =>
        switch (Statics.Map.lookup(anc, info_map)) {
        | Some(InfoPat(_) | InfoMPat(_)) => climb_value(rest)
        | Some(InfoMod({ user_term: item, ancestors: mod_ancs, _ })) =>
          let bindings =
            switch (item.term) {
            | ModLet(p, _)
            | ModRenamed(_, p, _) => Pat.bindings(SugaredLet.binder(p))
            | ModuleMod(mp, _) =>
              Pat.bindings(SugaredLet.binder(MPat.to_pat(mp)))
            | ModType(_)
            | ModExp(_)
            | ModVal(_)
            | Invalid(_)
            | EmptyHole
            | MultiHole(_) => []
            };
          let* b =
            List.find(bindings, ~f=(b: Binding.t) =>
              Id.equal(b.id, binding_id)
            );
          let* struct_id = List.hd(mod_ancs);
          let* _ = lookup_structure(info_map, struct_id);
          Some((struct_id, Value, b.name));
        | Some(InfoSig({ user_term: item, ancestors: sig_ancs, _ })) =>
          let* (name, id) = Sig.declared_value(item);
          if (Id.equal(id, binding_id)) {
            let* struct_id = List.hd(sig_ancs);
            let* _ = lookup_structure(info_map, struct_id);
            Some((struct_id, Value, name));
          } else {
            None;
          };
        | Some(
            InfoDrv(_) | InfoExp(_) | InfoTyp(_) | InfoTPat(_) | InfoHyp(_) |
            InfoLabel(_) |
            Secondary(_),
          )
        | None => None
        }
      };
    let rec climb_type = (ancs: list(Id.t)): option((Id.t, kind, string)) =>
      switch (ancs) {
      | [] => None
      | [anc, ...rest] =>
        switch (Statics.Map.lookup(anc, info_map)) {
        | Some(InfoTPat(_)) => climb_type(rest)
        | Some(
            InfoMod({
              user_term: { term: ModType(tp, _), _ },
              ancestors: mod_ancs,
              _,
            }),
          ) =>
          let* (written, head, _) = TPat.alias_head(tp);
          if (Id.equal(TPat.rep_id(head), binding_id)) {
            let* struct_id = List.hd(mod_ancs);
            let* _ = lookup_structure(info_map, struct_id);
            Some((struct_id, Type, TyVar.written(written)));
          } else {
            None;
          };
        | Some(
            InfoSig({
              user_term: { term: SigType(tp, _), _ },
              ancestors: sig_ancs,
              _,
            }),
          ) =>
          let* (written, head, _) = TPat.alias_head(tp);
          if (Id.equal(TPat.rep_id(head), binding_id)) {
            let* struct_id = List.hd(sig_ancs);
            let* _ = lookup_structure(info_map, struct_id);
            Some((struct_id, Type, TyVar.written(written)));
          } else {
            None;
          };
        | Some(
            InfoDrv(_) | InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoMod(_) |
            InfoSig(_) |
            InfoHyp(_) |
            InfoMPat(_) |
            InfoLabel(_) |
            Secondary(_),
          )
        | None => None
        }
      };
    switch (info) {
    | InfoPat({ user_term: { term: Var(_), _ }, ancestors, _ })
    | InfoMPat({ user_term: { term: Var(_), _ }, ancestors, _ }) =>
      climb_value(ancestors)
    | InfoTPat({ user_term: { term: Var(_), _ }, ancestors, _ }) =>
      climb_type(ancestors)
    | InfoDrv(_)
    | InfoExp(_)
    | InfoPat(_)
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoHyp(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | Secondary(_) => None
    };
  };

  /* What a closed/open signature type says about member (kind, name). */
  type sig_origin =
    | KnownStruct(Id.t)
    | UnknownOrigin
    | HasHole
    | Absent;

  let sig_item_binder_id =
      (kind: kind, name: string, item: Sig.t): option(Id.t) =>
    switch (kind, item.term) {
    | (Value, SigLet(_) | SigModule(_)) =>
      switch (Sig.declared_value(item)) {
      | Some((n, id)) when String.equal(n, name) => Some(id)
      | Some(_)
      | None => None
      }
    | (Type, SigType(tp, _)) =>
      switch (TPat.alias_head(tp)) {
      | Some((written, head, _))
          when String.equal(TyVar.written(written), name) =>
        Some(TPat.rep_id(head))
      | Some(_)
      | None => None
      }
    | (Value, SigType(_) | SigHole(_) | Invalid(_) | EmptyHole | MultiHole(_))
    | (
        Type,
        SigLet(_) | SigModule(_) | SigHole(_) | Invalid(_) | EmptyHole |
        MultiHole(_),
      ) =>
      None
    };

  let origin_in_sig =
      (
        info_map: Statics.Map.t,
        kind: kind,
        name: string,
        s: Grammar.signature(IdTagged.IdTag.t),
      )
      : sig_origin => {
    let items = Sig.items(s);
    switch (List.find_map(items, ~f=sig_item_binder_id(kind, name))) {
    | Some(id) =>
      switch (member_of_binding(info_map, id)) {
      | Some((struct_id, k, n))
          when equal_kind(k, kind) && String.equal(n, name) =>
        KnownStruct(struct_id)
      | Some(_)
      | None => UnknownOrigin
      }
    | None =>
      let holes = Sig.holes(items);
      let has_hole =
        switch (kind) {
        | Value => holes.values
        | Type => holes.types
        };
      has_hole ? HasHole : Absent;
    };
  };

  /* Stable key for a signature during cycle detection. */
  let sig_cycle_key =
      (ty: Typ.t, s: Grammar.signature(IdTagged.IdTag.t)): Id.t => {
    let first_id =
      List.find_map(Sig.items(s), ~f=(item: Sig.t) =>
        switch (item.term) {
        | SigLet(_)
        | SigModule(_) => Option.map(Sig.declared_value(item), ~f=snd)
        | SigType(tp, _) =>
          Option.map(TPat.alias_head(tp), ~f=((_, head, _)) =>
            TPat.rep_id(head)
          )
        | SigHole(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => None
        }
      );
    switch (first_id) {
    | Some(id) when !Id.equal(id, Id.invalid) => id
    | Some(_)
    | None => Typ.rep_id(ty)
    };
  };

  /* How a signature is named for user-facing messages. */
  let describe_structure = (info_map: Statics.Map.t, id: Id.t): string =>
    switch (lookup_structure(info_map, id)) {
    | Some(SigStruct(_, _, typ_info)) =>
      let alias_name =
        switch (List.hd(typ_info.ancestors)) {
        | Some(parent_id) =>
          switch (Statics.Map.lookup(parent_id, info_map)) {
          | Some(InfoExp({ user_term: { term: TyAlias(tp, _, _), _ }, _ }))
          | Some(InfoMod({ user_term: { term: ModType(tp, _), _ }, _ }))
          | Some(
              InfoSig({ user_term: { term: SigType(tp, Some(_)), _ }, _ }),
            ) =>
            TPat.head_name_of(tp) |> Option.map(~f=TyVar.written)
          | Some(
              InfoDrv(_) | InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) |
              InfoMod(_) |
              InfoSig(_) |
              InfoHyp(_) |
              InfoMPat(_) |
              InfoLabel(_) |
              Secondary(_),
            )
          | None => None
          }
        | None => None
        };
      switch (alias_name) {
      | Some(name) => "signature " ++ name
      | None =>
        "signature "
        ++ ErrorPrint.Print.typ_among(
             typ_info.ctx,
             [typ_info.ty],
             typ_info.ty,
           )
      };
    | Some(ModStruct(_, _, exp_info)) =>
      "signature "
      ++ ErrorPrint.Print.typ_among(
           exp_info.ctx,
           [exp_info.elab_syn_ty],
           exp_info.elab_syn_ty,
         )
    | None => "its signature"
    };

  /* Prefer a written signature in the component when naming which signature
     the member belongs to. */
  let describe_component_signature =
      (info_map: Statics.Map.t, start_id: Id.t, component: Id.Set.t): string => {
    let is_sig = id =>
      switch (lookup_structure(info_map, id)) {
      | Some(SigStruct(_)) => true
      | Some(ModStruct(_))
      | None => false
      };
    let chosen =
      if (is_sig(start_id)) {
        start_id;
      } else {
        Id.Set.to_list(component)
        |> List.find(~f=is_sig)
        |> Option.value(~default=start_id);
      };
    describe_structure(info_map, chosen);
  };

  /* Collect the connected component of structures related to [start_id]
     through [(kind, old_name)], together with whether that set is known for
     sure, using only what statics already recorded in [info_map]. */
  let collect_component =
      (
        ~info_map: Statics.Map.t,
        ~start_id: Id.t,
        ~kind: kind,
        ~old_name: string,
      )
      : (Id.Set.t, bool) => {
    let adj: Hashtbl.t(Id.t, list(Id.t)) = Hashtbl.create((module Id));
    let uncertain: Hash_set.t(Id.t) = Hash_set.create((module Id));
    let add_edge = (a: Id.t, b: Id.t) =>
      if (!Id.equal(a, b)) {
        Hashtbl.add_multi(adj, ~key=a, ~data=b);
        Hashtbl.add_multi(adj, ~key=b, ~data=a);
      };
    let mark_uncertain = (id: Id.t) => Hash_set.add(uncertain, id);
    let max_depth = 32;

    let mark_uncertain_in = (ctx: Ctx.t, ty: Typ.t) => {
      let seen: Hash_set.t(Id.t) = Hash_set.create((module Id));
      let rec go = (depth: int, ctx: Ctx.t, ty: Typ.t) =>
        if (depth > max_depth || !Typ.may_have_module(ctx, ty)) {
          ();
        } else {
          let h = Typ.head(ctx, ty);
          switch (h.term) {
          | Sig(s) =>
            let key = sig_cycle_key(h, s);
            if (!Hash_set.mem(seen, key)) {
              Hash_set.add(seen, key);
              switch (origin_in_sig(info_map, kind, old_name, s)) {
              | KnownStruct(id) => mark_uncertain(id)
              | UnknownOrigin
              | HasHole
              | Absent => ()
              };
              List.iter(Typ.sig_members(~ctx, s), ~f=(m: Sig.member) =>
                switch (m) {
                | Val(_, t)
                | TypeManifest(_, t) => go(depth + 1, ctx, t)
                | TypeAbstract(_) => ()
                }
              );
            };
          | Arrow(a, r) =>
            go(depth + 1, ctx, a);
            go(depth + 1, ctx, r);
          | List(t)
          | Parens(t)
          | Projector(_, t) => go(depth + 1, ctx, t)
          | Prod(ts) =>
            List.iter(ts, ~f=entry =>
              go(depth + 1, ctx, TupleEntry.value(entry))
            )
          | Sum(vs) =>
            List.iter(
              vs,
              ~f=
                fun
                | ConstructorMap.Variant(_, _, Some(t)) =>
                  go(depth + 1, ctx, t)
                | Variant(_, _, None)
                | BadEntry(_) => (),
            )
          | Poly(tp, b)
          | TypAbs(tp, b)
          | Rec(tp, b) =>
            let (ctx', _, b') = Typ.under_binder(ctx, tp, b);
            go(depth + 1, ctx', b');
          | TypParamAp(f, arg) =>
            go(depth + 1, ctx, f);
            go(depth + 1, ctx, arg);
          | TypTuple(ts) => List.iter(ts, ~f=go(depth + 1, ctx))
          | ProdExtension(t1, t2) =>
            go(depth + 1, ctx, t1);
            go(depth + 1, ctx, t2);
          | ProdProjection(t, _) => go(depth + 1, ctx, t)
          | Unknown(_)
          | Atom(_)
          | DrvQuoteTy(_)
          | Var(_)
          | TypeMember(_)
          | Label(_)
          | Deferral
          | Path(_) => ()
          };
        };
      go(0, ctx, ty);
    };

    let relate_types =
        (
          ~left_synswitch_is_unknown=true,
          ~right_synswitch_is_unknown=false,
          ctx1: Ctx.t,
          ty1: Typ.t,
          ctx2: Ctx.t,
          ty2: Typ.t,
        ) => {
      let seen = Hashtbl.create((module String));
      let pair_key = (id1: Id.t, id2: Id.t) =>
        Id.to_string(id1) ++ "|" ++ Id.to_string(id2);
      let rec go =
              (depth: int, ctx1: Ctx.t, ty1: Typ.t, ctx2: Ctx.t, ty2: Typ.t) =>
        if (phys_equal(ty1, ty2) && phys_equal(ctx1, ctx2)) {
          ();
        } else if (depth > max_depth) {
          mark_uncertain_in(ctx1, ty1);
          mark_uncertain_in(ctx2, ty2);
        } else if (!Typ.may_have_module(ctx1, ty1)
                   && !Typ.may_have_module(ctx2, ty2)) {
          ();
        } else {
          let h1 = Typ.head(ctx1, ty1);
          let h2 = Typ.head(ctx2, ty2);
          switch (h1.term, h2.term) {
          | (Unknown(SynSwitch), _) when !left_synswitch_is_unknown => ()
          | (_, Unknown(SynSwitch)) when !right_synswitch_is_unknown => ()
          | (Unknown(SynSwitch | Hole(_) | Internal | Erased(_)), _) =>
            mark_uncertain_in(ctx2, h2)
          | (_, Unknown(SynSwitch | Hole(_) | Internal | Erased(_))) =>
            mark_uncertain_in(ctx1, h1)
          | (Parens(t1) | Projector(_, t1), _) =>
            go(depth + 1, ctx1, t1, ctx2, h2)
          | (_, Parens(t2) | Projector(_, t2)) =>
            go(depth + 1, ctx1, h1, ctx2, t2)
          | (Sig(s1), Sig(s2)) =>
            let key =
              pair_key(sig_cycle_key(h1, s1), sig_cycle_key(h2, s2));
            if (!Hashtbl.mem(seen, key)) {
              Hashtbl.set(seen, ~key, ~data=());
              switch (
                origin_in_sig(info_map, kind, old_name, s1),
                origin_in_sig(info_map, kind, old_name, s2),
              ) {
              | (KnownStruct(id1), KnownStruct(id2)) => add_edge(id1, id2)
              | (KnownStruct(id), UnknownOrigin | HasHole)
              | (UnknownOrigin | HasHole, KnownStruct(id)) =>
                mark_uncertain(id)
              | (KnownStruct(_), Absent)
              | (Absent, KnownStruct(_))
              | (
                  Absent | UnknownOrigin | HasHole,
                  Absent | UnknownOrigin | HasHole,
                ) =>
                ()
              };
              let ms1 = Typ.sig_members(~ctx=ctx1, s1);
              let ms2 = Typ.sig_members(~ctx=ctx2, s2);
              let holes1 = Sig.holes(Sig.items(s1));
              let holes2 = Sig.holes(Sig.items(s2));
              List.iter(ms1, ~f=(m: Sig.member) =>
                switch (m) {
                | Val(x, t1) =>
                  switch (Sig.find_value(ms2, x)) {
                  | Some(t2) => go(depth + 1, ctx1, t1, ctx2, t2)
                  | None =>
                    if (holes2.values) {
                      mark_uncertain_in(ctx1, t1);
                    }
                  }
                | TypeManifest(t, t1) =>
                  switch (Sig.find_type_def(ms2, t)) {
                  | Some(t2) => go(depth + 1, ctx1, t1, ctx2, t2)
                  | None =>
                    if (holes2.types) {
                      mark_uncertain_in(ctx1, t1);
                    }
                  }
                | TypeAbstract(_) => ()
                }
              );
              if (holes1.values || holes1.types) {
                List.iter(ms2, ~f=(m: Sig.member) =>
                  switch (m) {
                  | Val(x, t2)
                      when
                        holes1.values
                        && Option.is_none(Sig.find_value(ms1, x)) =>
                    mark_uncertain_in(ctx2, t2)
                  | TypeManifest(t, t2)
                      when holes1.types && !Sig.has_type(ms1, t) =>
                    mark_uncertain_in(ctx2, t2)
                  | Val(_)
                  | TypeManifest(_)
                  | TypeAbstract(_) => ()
                  }
                );
              };
            };
          | (Arrow(a1, r1), Arrow(a2, r2)) =>
            go(depth + 1, ctx1, a1, ctx2, a2);
            go(depth + 1, ctx1, r1, ctx2, r2);
          | (List(t1), List(t2)) => go(depth + 1, ctx1, t1, ctx2, t2)
          | (Prod(ts1), Prod(ts2)) when List.length(ts1) == List.length(ts2) =>
            let ts2 =
              TupleEntry.arrange(
                ~place=Typ.label_claim,
                ~entry=Typ.label_claim,
                ts1,
                ts2,
              );
            switch (
              TupleEntry.line_up_all(
                ~shared_holes=false,
                List.map(ts1, ~f=Typ.label_claim),
                List.map(ts2, ~f=Typ.label_claim),
              )
            ) {
            | Fit(_) =>
              List.iter2_exn(ts1, ts2, ~f=(e1, e2) =>
                go(
                  depth + 1,
                  ctx1,
                  TupleEntry.value(e1),
                  ctx2,
                  TupleEntry.value(e2),
                )
              )
            | MayFit(_) =>
              List.iter(ts1, ~f=e =>
                mark_uncertain_in(ctx1, TupleEntry.value(e))
              );
              List.iter(ts2, ~f=e =>
                mark_uncertain_in(ctx2, TupleEntry.value(e))
              );
            | Misfit => ()
            };
          | (Sum(vs1), Sum(vs2)) =>
            let has_bad = vs =>
              List.exists(
                vs,
                ~f=
                  fun
                  | ConstructorMap.BadEntry(_) => true
                  | Variant(_) => false,
              );
            let bad1 = has_bad(vs1);
            let bad2 = has_bad(vs2);
            List.iter(
              vs1,
              ~f=
                fun
                | ConstructorMap.Variant(c1, _, Some(t1)) => {
                    let found =
                      List.find_map(
                        vs2,
                        ~f=
                          fun
                          | ConstructorMap.Variant(c2, _, Some(t2))
                              when String.equal(c1, c2) =>
                            Some(t2)
                          | Variant(_)
                          | BadEntry(_) => None,
                      );
                    switch (found) {
                    | Some(t2) => go(depth + 1, ctx1, t1, ctx2, t2)
                    | None =>
                      if (bad2) {
                        mark_uncertain_in(ctx1, t1);
                      }
                    };
                  }
                | Variant(_, _, None)
                | BadEntry(_) => (),
            );
            if (bad1) {
              List.iter(
                vs2,
                ~f=
                  fun
                  | ConstructorMap.Variant(_, _, Some(t2)) =>
                    mark_uncertain_in(ctx2, t2)
                  | Variant(_, _, None)
                  | BadEntry(_) => (),
              );
            };
          | (Poly(tp1, b1), Poly(tp2, b2))
          | (TypAbs(tp1, b1), TypAbs(tp2, b2))
          | (Rec(tp1, b1), Rec(tp2, b2)) =>
            let (ctx1', _, b1') = Typ.under_binder(ctx1, tp1, b1);
            let (ctx2', _, b2') = Typ.under_binder(ctx2, tp2, b2);
            go(depth + 1, ctx1', b1', ctx2', b2');
          | (TypTuple(ts1), TypTuple(ts2))
              when List.length(ts1) == List.length(ts2) =>
            List.iter2_exn(ts1, ts2, ~f=(t1, t2) =>
              go(depth + 1, ctx1, t1, ctx2, t2)
            )
          | (
              Sig(_) | Arrow(_) | List(_) | Prod(_) | Sum(_) | Poly(_) |
              TypAbs(_) |
              Rec(_) |
              TypTuple(_) |
              Atom(_) |
              DrvQuoteTy(_) |
              Var(_) |
              TypeMember(_) |
              TypParamAp(_) |
              Deferral |
              Label(_) |
              Path(_) |
              ProdProjection(_) |
              ProdExtension(_),
              Sig(_) | Arrow(_) | List(_) | Prod(_) | Sum(_) | Poly(_) |
              TypAbs(_) |
              Rec(_) |
              TypTuple(_) |
              Atom(_) |
              DrvQuoteTy(_) |
              Var(_) |
              TypeMember(_) |
              TypParamAp(_) |
              Deferral |
              Label(_) |
              Path(_) |
              ProdProjection(_) |
              ProdExtension(_),
            ) =>
            ()
          };
        };
      go(0, ctx1, ty1, ctx2, ty2);
    };

    /* Relate a module literal [mod_id] directly against a type [ty] (handling
       the case where Statics replaced the module's elab_syn_ty with the
       coerced signature). */
    let relate_module_to_type =
        (
          ~synswitch_is_unknown=false,
          ~mod_id: Id.t,
          ~items: list(Mod.t),
          ~mod_ctx: Ctx.t,
          ~ty_ctx: Ctx.t,
          ty: Typ.t,
        ) => {
      let exports = ModuleHelpers.exported_names(items);
      let exported_types = () =>
        List.concat_map(
          exports,
          ~f=((item: Mod.t, exp: ModuleHelpers.exported)) => {
            let item_info = Statics.Map.lookup(Mod.rep_id(item), info_map);
            let type_entries =
              switch (exp.type_, item_info) {
              | (Some(label), Some(InfoMod({ ty: Some(t), ctx, _ }))) => [
                  (`Type(label), ctx, t),
                ]
              | (None, _)
              | (
                  Some(_),
                  None |
                  Some(
                    InfoMod({ ty: None, _ }) | InfoDrv(_) | InfoExp(_) |
                    InfoPat(_) |
                    InfoTyp(_) |
                    InfoTPat(_) |
                    InfoSig(_) |
                    InfoHyp(_) |
                    InfoMPat(_) |
                    InfoLabel(_) |
                    Secondary(_),
                  ),
                ) =>
                []
              };
            let val_entries =
              List.filter_map(exp.values, ~f=((var_name, label)) =>
                switch (item.term) {
                | ModLet(p, _)
                | ModRenamed(_, p, _) =>
                  open OptUtil.Syntax;
                  let* b =
                    List.find(
                      Pat.bindings(SugaredLet.binder(p)), ~f=(b: Binding.t) =>
                      String.equal(b.name, var_name)
                    );
                  let* p_info = Statics.Map.lookup_pat(b.id, info_map);
                  Some((`Val(label), p_info.ctx, p_info.ty));
                | ModuleMod(_, _) =>
                  switch (item_info) {
                  | Some(InfoMod({ ty: Some(t), ctx, _ })) =>
                    Some((`Val(label), ctx, t))
                  | Some(
                      InfoDrv(_) | InfoExp(_) | InfoPat(_) | InfoTyp(_) |
                      InfoTPat(_) |
                      InfoMod(_) |
                      InfoSig(_) |
                      InfoHyp(_) |
                      InfoMPat(_) |
                      InfoLabel(_) |
                      Secondary(_),
                    )
                  | None => None
                  }
                | ModType(_)
                | ModExp(_)
                | ModVal(_)
                | Invalid(_)
                | EmptyHole
                | MultiHole(_) => None
                }
              );
            type_entries @ val_entries;
          },
        );
      let mod_has_target =
        switch (lookup_structure(info_map, mod_id)) {
        | Some(s) => !List.is_empty(binding_ids_named(kind, old_name, s))
        | None => false
        };
      let h = Typ.head(ty_ctx, ty);
      switch (h.term) {
      | Unknown(SynSwitch) when !synswitch_is_unknown => ()
      | Unknown(SynSwitch | Hole(_) | Internal | Erased(_)) =>
        if (mod_has_target) {
          mark_uncertain(mod_id);
        };
        List.iter(exported_types(), ~f=((_, ctx, t)) =>
          mark_uncertain_in(ctx, t)
        );
      | Sig(s) =>
        switch (origin_in_sig(info_map, kind, old_name, s)) {
        | KnownStruct(sig_id) =>
          if (mod_has_target) {
            add_edge(mod_id, sig_id);
          } else if (Mod.holes(items)
                     |> (
                       h =>
                         switch (kind) {
                         | Value => h.values
                         | Type => h.types
                         }
                     )) {
            mark_uncertain(sig_id);
          }
        | UnknownOrigin
        | HasHole =>
          if (mod_has_target) {
            mark_uncertain(mod_id);
          }
        | Absent => ()
        };
        let sig_ms = Typ.sig_members(~ctx=ty_ctx, s);
        let sig_holes = Sig.holes(Sig.items(s));
        List.iter(exported_types(), ~f=((entry, ctx, t)) =>
          switch (entry) {
          | `Val(label) =>
            switch (Sig.find_value(sig_ms, label)) {
            | Some(ana_t) => relate_types(ctx, t, ty_ctx, ana_t)
            | None =>
              if (sig_holes.values) {
                mark_uncertain_in(ctx, t);
              }
            }
          | `Type(label) =>
            switch (Sig.find_type_def(sig_ms, label)) {
            | Some(ana_t) => relate_types(ctx, t, ty_ctx, ana_t)
            | None =>
              if (sig_holes.types) {
                mark_uncertain_in(ctx, t);
              }
            }
          }
        );
        ignore(mod_ctx);
      | Atom(_)
      | DrvQuoteTy(_)
      | Var(_)
      | TypeMember(_)
      | List(_)
      | Arrow(_)
      | TypAbs(_)
      | TypParamAp(_)
      | TypTuple(_)
      | Deferral
      | Prod(_)
      | Label(_)
      | Parens(_)
      | Projector(_)
      | Rec(_)
      | Poly(_)
      | Sum(_)
      | Path(_)
      | ProdProjection(_)
      | ProdExtension(_) => ()
      };
    };

    /* Uncoerced type of [e] before Statics' `add` overwrote elab_syn_ty with
       a narrower coerced signature. */
    let uncoerced_ty = (e: Info.exp): option((Ctx.t, Typ.t)) =>
      switch (e.user_term.term) {
      | Var(x) =>
        Ctx.lookup_var(e.ctx, x)
        |> Option.map(~f=(v: Ctx.var_entry) => (e.ctx, v.typ))
      | Constructor(x, _) when Cls.equal(e.cls, Exp(Var)) =>
        Ctx.lookup_var(e.ctx, x)
        |> Option.map(~f=(v: Ctx.var_entry) => (e.ctx, v.typ))
      | Dot(recv, { term: Label(name), _ }) =>
        open OptUtil.Syntax;
        let* r_info = Statics.Map.lookup_exp(Exp.rep_id(recv), info_map);
        let* s = Typ.head_sig(r_info.ctx, r_info.elab_syn_ty);
        let* ty = Sig.find_value(Typ.sig_members(~ctx=r_info.ctx, s), name);
        Some((r_info.ctx, ty));
      | Asc(_, utyp) =>
        Statics.Map.lookup_typ(Typ.rep_id(utyp), info_map)
        |> Option.map(~f=(t: Info.typ) => (t.ctx, t.ty))
      | Ap(_, fn, _) =>
        open OptUtil.Syntax;
        let* fn_info = Statics.Map.lookup_exp(Exp.rep_id(fn), info_map);
        let* (_, ty_out) =
          MatchedTyp.arrow(fn_info.ctx, fn_info.elab_syn_ty);
        Some((fn_info.ctx, ty_out));
      | TypAp(fn, utyp) =>
        open OptUtil.Syntax;
        let* fn_info = Statics.Map.lookup_exp(Exp.rep_id(fn), info_map);
        let* arg_info = Statics.Map.lookup_typ(Typ.rep_id(utyp), info_map);
        let* (opt_tp, body) =
          MatchedTyp.poly_pair(fn_info.ctx, fn_info.elab_syn_ty);
        let* tp = opt_tp;
        let binders = TPat.binders_of(tp);
        let args = TypDeferral.slots(arg_info.ty);
        if (List.length(binders) == List.length(args)) {
          Some((fn_info.ctx, Typ.subst_many(args, binders, body)));
        } else {
          None;
        };
      | DeferredAp(fn, _) =>
        Statics.Map.lookup_exp(Exp.rep_id(fn), info_map)
        |> Option.map(~f=(fn_info: Info.exp) =>
             (fn_info.ctx, fn_info.elab_syn_ty)
           )
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | DynamicErrorHole(_)
      | Undefined
      | Deferral(_)
      | Atom(_)
      | ListLit(_)
      | BuiltinFun(_)
      | BinOp(_)
      | UnOp(_)
      | Tuple(_)
      | TupleExtension(_)
      | LabelLit(_)
      | Dot(_)
      | Fun(_)
      | TypFun(_)
      | FixF(_)
      | If(_)
      | Seq(_)
      | Test(_)
      | HintedTest(_)
      | Filter(_)
      | Closure(_)
      | Parens(_)
      | Projector(_)
      | Cons(_)
      | ListConcat(_)
      | Match(_)
      | Constructor(_)
      | LivelitName(_)
      | Let(_)
      | Theorem(_)
      | Forall(_)
      | TyAlias(_)
      | Use(_)
      | Module(_)
      | ModuleExp(_)
      | DrvQuote(_) => None
      };

    let rec process_exp = (e: Info.exp) => {
      switch (e.label_inference) {
      | Some(SingletonLabelInference({ pre_labeled_info, _ })) =>
        process_exp(pre_labeled_info)
      | Some(MultiLabelInference(_))
      | None => ()
      };
      switch (e.user_term.term) {
      | Module(items) =>
        let mod_id = Exp.rep_id(e.user_term);
        relate_module_to_type(
          ~mod_id,
          ~items,
          ~mod_ctx=e.ctx,
          ~ty_ctx=e.typ_ctx,
          e.ana,
        );
        relate_module_to_type(
          ~mod_id,
          ~items,
          ~mod_ctx=e.ctx,
          ~ty_ctx=e.ctx,
          e.elab_syn_ty,
        );
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | DynamicErrorHole(_)
      | Undefined
      | Deferral(_)
      | Atom(_)
      | ListLit(_)
      | Var(_)
      | BuiltinFun(_)
      | BinOp(_)
      | UnOp(_)
      | Tuple(_)
      | TupleExtension(_)
      | LabelLit(_)
      | Dot(_)
      | Fun(_)
      | TypFun(_)
      | FixF(_)
      | Ap(_)
      | TypAp(_)
      | DeferredAp(_)
      | If(_)
      | Seq(_)
      | Test(_)
      | HintedTest(_)
      | Filter(_)
      | Closure(_)
      | Parens(_)
      | Projector(_)
      | Cons(_)
      | ListConcat(_)
      | Match(_)
      | Constructor(_)
      | LivelitName(_)
      | Let(_)
      | Theorem(_)
      | Forall(_)
      | TyAlias(_)
      | Use(_)
      | Asc(_)
      | ModuleExp(_)
      | DrvQuote(_) =>
        relate_types(e.ctx, e.elab_syn_ty, e.typ_ctx, e.ana);
        switch (uncoerced_ty(e)) {
        | Some((u_ctx, u_ty)) =>
          relate_types(u_ctx, u_ty, e.typ_ctx, e.ana);
          relate_types(u_ctx, u_ty, e.ctx, e.elab_syn_ty);
        | None => ()
        };
      };
      /* Relate branch / element / polymorphic-equality types that statics
         joined or met without copying one onto the other's [ana]. */
      let exp_ty = exp =>
        Statics.Map.lookup_exp(Exp.rep_id(exp), info_map)
        |> Option.map(~f=(i: Info.exp) => (i.ctx, i.elab_syn_ty));
      let relate_list = (tys: list((Ctx.t, Typ.t))) =>
        switch (tys) {
        | []
        | [_] => ()
        | [(c0, t0), ...rest] =>
          List.iter(rest, ~f=((c, t)) =>
            relate_types(~right_synswitch_is_unknown=true, c0, t0, c, t)
          )
        };
      switch (e.user_term.term) {
      | Ap(_, fn, arg) =>
        switch (
          Statics.Map.lookup_exp(Exp.rep_id(fn), info_map),
          Statics.Map.lookup_exp(Exp.rep_id(arg), info_map),
        ) {
        | (Some(fn_info), Some(arg_info)) =>
          let (ty_in, _) =
            MatchedTyp.arrow_tolerant(fn_info.ctx, fn_info.elab_syn_ty);
          switch (arg_info.user_term.term) {
          | Module(items) =>
            relate_module_to_type(
              ~synswitch_is_unknown=true,
              ~mod_id=Exp.rep_id(arg_info.user_term),
              ~items,
              ~mod_ctx=arg_info.ctx,
              ~ty_ctx=fn_info.ctx,
              ty_in,
            )
          | Invalid(_)
          | EmptyHole
          | MultiHole(_)
          | DynamicErrorHole(_)
          | Undefined
          | Deferral(_)
          | Atom(_)
          | ListLit(_)
          | Var(_)
          | BuiltinFun(_)
          | BinOp(_)
          | UnOp(_)
          | Tuple(_)
          | TupleExtension(_)
          | LabelLit(_)
          | Dot(_)
          | Fun(_)
          | TypFun(_)
          | FixF(_)
          | Ap(_)
          | TypAp(_)
          | DeferredAp(_)
          | If(_)
          | Seq(_)
          | Test(_)
          | HintedTest(_)
          | Filter(_)
          | Closure(_)
          | Parens(_)
          | Projector(_)
          | Cons(_)
          | ListConcat(_)
          | Match(_)
          | Constructor(_)
          | LivelitName(_)
          | Let(_)
          | Theorem(_)
          | Forall(_)
          | TyAlias(_)
          | Use(_)
          | Asc(_)
          | ModuleExp(_)
          | DrvQuote(_) =>
            relate_types(
              ~right_synswitch_is_unknown=true,
              arg_info.ctx,
              arg_info.elab_syn_ty,
              fn_info.ctx,
              ty_in,
            );
            switch (uncoerced_ty(arg_info)) {
            | Some((u_ctx, u_ty)) =>
              relate_types(
                ~right_synswitch_is_unknown=true,
                u_ctx,
                u_ty,
                fn_info.ctx,
                ty_in,
              )
            | None => ()
            };
          };
        | (Some(_) | None, Some(_) | None) => ()
        }
      | If(_, e1, e2) =>
        let bs = List.filter_map([e1, e2], ~f=exp_ty);
        List.iter(bs, ~f=((c, t)) =>
          relate_types(
            ~right_synswitch_is_unknown=true,
            e.ctx,
            e.elab_syn_ty,
            c,
            t,
          )
        );
        relate_list(bs);
      | Match(_, rules) =>
        let bs = List.filter_map(rules, ~f=((_, body)) => exp_ty(body));
        List.iter(bs, ~f=((c, t)) =>
          relate_types(
            ~right_synswitch_is_unknown=true,
            e.ctx,
            e.elab_syn_ty,
            c,
            t,
          )
        );
        relate_list(bs);
      | ListLit((es, _)) =>
        let elem = MatchedTyp.list_tolerant(e.ctx, e.elab_syn_ty);
        let ts = List.filter_map(es, ~f=exp_ty);
        List.iter(ts, ~f=((c, t)) =>
          relate_types(~right_synswitch_is_unknown=true, e.ctx, elem, c, t)
        );
        relate_list(ts);
      | Cons(hd, tl, _) =>
        let elem = MatchedTyp.list_tolerant(e.ctx, e.elab_syn_ty);
        Option.iter(exp_ty(hd), ~f=((c, t)) =>
          relate_types(~right_synswitch_is_unknown=true, e.ctx, elem, c, t)
        );
        Option.iter(exp_ty(tl), ~f=((c, t)) =>
          relate_types(
            ~right_synswitch_is_unknown=true,
            e.ctx,
            e.elab_syn_ty,
            c,
            t,
          )
        );
      | ListConcat(e1, e2, _) =>
        let ts = List.filter_map([e1, e2], ~f=exp_ty);
        List.iter(ts, ~f=((c, t)) =>
          relate_types(
            ~right_synswitch_is_unknown=true,
            e.ctx,
            e.elab_syn_ty,
            c,
            t,
          )
        );
        relate_list(ts);
      | BinOp(Poly(_), e1, e2) =>
        switch (exp_ty(e1), exp_ty(e2)) {
        | (Some((c1, t1)), Some((c2, t2))) =>
          relate_types(~right_synswitch_is_unknown=true, c1, t1, c2, t2)
        | (Some(_) | None, Some(_) | None) => ()
        }
      | BinOp(
          Int(_) | Nat(_) | Float(_) | Bool(_) | String(_) | SInt(_),
          _,
          _,
        )
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | DynamicErrorHole(_)
      | Undefined
      | Deferral(_)
      | Atom(_)
      | Var(_)
      | BuiltinFun(_)
      | UnOp(_)
      | Tuple(_)
      | TupleExtension(_)
      | LabelLit(_)
      | Dot(_)
      | Fun(_)
      | TypFun(_)
      | FixF(_)
      | TypAp(_)
      | DeferredAp(_)
      | Seq(_)
      | Test(_)
      | HintedTest(_)
      | Filter(_)
      | Closure(_)
      | Parens(_)
      | Projector(_)
      | Constructor(_)
      | LivelitName(_)
      | Let(_)
      | Theorem(_)
      | Forall(_)
      | TyAlias(_)
      | Use(_)
      | Asc(_)
      | Module(_)
      | ModuleExp(_)
      | DrvQuote(_) => ()
      };
    };

    let rec process_pat = (p: Info.pat) => {
      switch (p.label_inference) {
      | Some(SingletonLabelInference({ pre_labeled_info, _ })) =>
        process_pat(pre_labeled_info)
      | Some(MultiLabelInference(_))
      | None => ()
      };
      switch (p.user_term.term) {
      | Asc(_, utyp) =>
        Option.iter(
          Statics.Map.lookup_typ(Typ.rep_id(utyp), info_map),
          ~f=(t: Info.typ) =>
          relate_types(t.ctx, t.ty, p.ctx, p.ana)
        )
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | Wild
      | Atom(_)
      | ListLit(_)
      | Constructor(_)
      | Cons(_)
      | Var(_)
      | Tuple(_)
      | LabelLit(_)
      | Parens(_)
      | Projector(_)
      | Ap(_)
      | Qualified(_)
      | TypeParams(_) => ()
      };
    };

    Id.Map.iteri(info_map, ~f=(~key as id, ~data as info) =>
      if (Id.equal(id, Info.id_of(info))) {
        switch (info) {
        | InfoExp(e) => process_exp(e)
        | InfoPat(p) => process_pat(p)
        | InfoDrv(_)
        | InfoTyp(_)
        | InfoTPat(_)
        | InfoMod(_)
        | InfoSig(_)
        | InfoHyp(_)
        | InfoMPat(_)
        | InfoLabel(_)
        | Secondary(_) => ()
        };
      }
    );

    /* BFS from [start_id] through undirected edges. */
    let rec bfs = (visited: Id.Set.t, queue: list(Id.t)): Id.Set.t =>
      switch (queue) {
      | [] => visited
      | [cur, ...rest] =>
        let neighbors = Hashtbl.find_multi(adj, cur);
        let (visited, queue) =
          List.fold(
            neighbors, ~init=(visited, rest), ~f=((visited, queue), next) =>
            if (Id.Set.mem(visited, next)) {
              (visited, queue);
            } else {
              (Id.Set.add(visited, next), [next, ...queue]);
            }
          );
        bfs(visited, queue);
      };
    let component = bfs(Id.Set.singleton(start_id), [start_id]);
    let is_uncertain =
      List.exists(Id.Set.to_list(component), ~f=id =>
        Hash_set.mem(uncertain, id)
        || (
          switch (lookup_structure(info_map, id)) {
          | Some(s) => structure_has_hole(kind, s)
          | None => true
          }
        )
      );
    (component, !is_uncertain);
  };

  type resolved_member = {
    start_id: Id.t,
    kind,
    component: Id.Set.t,
    ids: Id.Set.t,
  };

  let resolve =
      (
        ~info_map: Statics.Map.t,
        ~start_id: Id.t,
        ~kind: kind,
        ~old_name: string,
      )
      : Result.t(resolved_member, string) => {
    let (component, certain) =
      collect_component(~info_map, ~start_id, ~kind, ~old_name);
    let sig_desc = () =>
      describe_component_signature(info_map, start_id, component);
    if (!certain) {
      Error(
        "Cannot rename \""
        ++ old_name
        ++ "\" because every module related to "
        ++ sig_desc()
        ++ " cannot be determined.",
      );
    } else {
      let member_binders =
        Id.Set.to_list(component)
        |> List.map(~f=id =>
             switch (lookup_structure(info_map, id)) {
             | Some(s) =>
               switch (binding_ids_named(kind, old_name, s)) {
               | [b_id] => Ok(b_id)
               | []
               | [_, _, ..._] =>
                 Error(
                   "Renaming \""
                   ++ old_name
                   ++ "\" would change the members of "
                   ++ describe_structure(info_map, id)
                   ++ ".",
                 )
               }
             | None =>
               Error(
                 "Cannot rename \""
                 ++ old_name
                 ++ "\" because every module related to "
                 ++ sig_desc()
                 ++ " cannot be determined.",
               )
             }
           )
        |> Result.all;
      Result.map(
        member_binders,
        ~f=b_ids => {
          let ids =
            List.fold(b_ids, ~init=Id.Set.empty, ~f=(acc, b_id) =>
              switch (Statics.Map.lookup(b_id, info_map)) {
              | Some(ci) =>
                List.fold(
                  Statics.Map.var_highlight_ids(info_map, ci),
                  ~init=acc,
                  ~f=Id.Set.add,
                )
              | None => Id.Set.add(acc, b_id)
              }
            );
          {
            start_id,
            kind,
            component,
            ids,
          };
        },
      );
    };
  };

  let check_no_collision =
      (
        ~info_map: Statics.Map.t,
        ~old_name: string,
        ~new_name: string,
        member: resolved_member,
      )
      : Result.t(unit, string) => {
    let colliding =
      Id.Set.to_list(member.component)
      |> List.find(~f=id =>
           switch (lookup_structure(info_map, id)) {
           | Some(s) =>
             !List.is_empty(binding_ids_named(member.kind, new_name, s))
           | None => true
           }
         );
    switch (colliding) {
    | None => Ok()
    | Some(id) =>
      let what =
        switch (lookup_structure(info_map, id)) {
        | Some(SigStruct(_)) => describe_structure(info_map, id)
        | Some(ModStruct(_))
        | None =>
          let sig_desc =
            describe_component_signature(
              info_map,
              member.start_id,
              member.component,
            );
          "a module with " ++ sig_desc;
        };
      Error(
        "Renaming \""
        ++ old_name
        ++ "\" to \""
        ++ new_name
        ++ "\" collides with an existing member of "
        ++ what
        ++ ".",
      );
    };
  };

  /* Written name of a member binder at [id] in [map]. */
  let binder_name_in = (map: Statics.Map.t, id: Id.t): option(string) =>
    switch (Statics.Map.lookup(id, map)) {
    | Some(InfoPat({ user_term: { term: Var(x), _ }, _ }))
    | Some(InfoMPat({ user_term: { term: Var(x), _ }, _ })) => Some(x)
    | Some(InfoTPat({ user_term: { term: Var(x), _ }, _ })) =>
      Some(TyVar.written(x))
    | Some(
        InfoDrv(_) | InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) |
        InfoMod(_) |
        InfoSig(_) |
        InfoHyp(_) |
        InfoMPat(_) |
        InfoLabel(_) |
        Secondary(_),
      )
    | None => None
    };

  /* In a stitched program, every renamed member binder must rename its full
     certain component together without colliding in any touched structure. */
  let preserves_members =
      (~ids: Id.Set.t, ~before: Statics.Map.t, ~after: Statics.Map.t): bool =>
    List.for_all(Id.Set.to_list(ids), ~f=id =>
      switch (member_of_binding(before, id)) {
      | None => true
      | Some((start_id, kind, old_name)) =>
        switch (binder_name_in(after, id)) {
        | None => false
        | Some(new_name) when String.equal(new_name, old_name) => true
        | Some(new_name) =>
          switch (resolve(~info_map=before, ~start_id, ~kind, ~old_name)) {
          | Error(_) => false
          | Ok(resolved) =>
            Id.Set.is_subset(resolved.ids, ~of_=ids)
            && Result.is_ok(
                 check_no_collision(
                   ~info_map=before,
                   ~old_name,
                   ~new_name,
                   resolved,
                 ),
               )
          }
        }
      }
    );
};

/* The tiles (outside projectors) whose ids are in ids */
let tiles_of = (ids: Id.Set.t, z: Zipper.t): list(Tile.t) => {
  let found = ref([]);
  let _: Zipper.t =
    ZipperBase.MapPiece.go(
      p => {
        switch (p) {
        | Tile(t) when Id.Set.mem(ids, t.id) => found := [t, ...found^]
        | Tile(_)
        | Grout(_)
        | Projector(_)
        | Secondary(_) => ()
        };
        [p];
      },
      z,
    );
  found^;
};

let resolve_occurrences =
    (info_map: Language.Statics.Map.t, z: Zipper.t)
    : Result.t(
        (Id.Set.t, Token.t, option(MemberRename.resolved_member)),
        string,
      ) => {
  open Result.Let_syntax;
  let%bind (ids, member) =
    switch (Indicated.ci_of(z, info_map)) {
    | None => Ok((Id.Set.empty, None))
    | Some(ci) =>
      switch (
        Option.bind(
          MemberRename.indicated_binding_id(info_map, ci),
          ~f=MemberRename.member_of_binding(info_map),
        )
      ) {
      | Some((start_id, kind, old_name)) =>
        let%map resolved =
          MemberRename.resolve(~info_map, ~start_id, ~kind, ~old_name);
        (resolved.ids, Some(resolved));
      | None =>
        Ok((
          Id.Set.of_list(
            Language.Statics.Map.var_highlight_ids(info_map, ci),
          ),
          None,
        ))
      }
    };
  let tiles = tiles_of(ids, z);
  if (Id.Set.is_empty(ids)) {
    Error("There is no bound name at the caret to rename.");
  } else if (List.length(tiles) != Id.Set.length(ids)) {
    Error("Some occurrences of this name are hidden (e.g. folded).");
  } else {
    switch (List.map(~f=Tile.single_token, tiles)) {
    | [Some(name), ...rest]
        when List.for_all(rest, ~f=Option.equal(String.equal, Some(name))) =>
      Ok((ids, name, member))
    | [Some(_), ..._]
    | [None, ..._]
    | [] => Error("Not every occurrence of this name is spelled the same.")
    };
  };
};

/* The occurrences of the name at the caret, and that name, given z's
   statics */
let occurrences =
    (info_map: Language.Statics.Map.t, z: Zipper.t)
    : Result.t((Id.Set.t, Token.t), string) =>
  resolve_occurrences(info_map, z)
  |> Result.map(~f=((ids, name, _)) => (ids, name));

/* The name a rename at the caret would replace, or why there is none */
let current_name = (~root: Sort.t, z: Zipper.t): Result.t(Token.t, string) =>
  occurrences(statics(~root, z), z) |> Result.map(~f=snd);

/* The new spelling of tile t, spelled old_name, when name is an atom of the
   same classes there. Delimiters of compound forms (let, in, fun, ...)
   classify as atoms on their own but would misparse in context. */
let relabel = (~old_name: Token.t, name: Token.t, t: Tile.t): option(Tile.t) => {
  let (form, sort) = Form.classify_label(t.sort, [name]);
  let mold = Tile.mold(t);
  !List.mem(Form.delims, name, ~equal=String.equal)
  && Form.equal(form, Tok(name))
  && Sort.equal(sort, t.sort)
  && Mold.equal(Form.mold_of(form, sort), mold)
  && List.equal(
       Form.equal_atomic_form,
       Form.atomic_classes(name, mold),
       Form.atomic_classes(old_name, mold),
     )
    ? Some({
        ...t,
        form,
      })
    : None;
};

/* An inner offset belongs to its own piece. Clamp the start to the
   last selectable character and the end to the right edge, so a
   nonempty selection stays nonempty even within a shortened token. */
let fix_caret = (ids: Id.Set.t, name, z: Zipper.t): Zipper.t => {
  let fit = (~ending, piece: option(Piece.t), caret: CaretBase.t) =>
    switch (caret) {
    | Outer => CaretBase.Outer
    | Inner(n) =>
      switch (piece) {
      | Some(Tile(t)) when Id.Set.mem(ids, t.id) =>
        let last = Token.length(name) - 2;
        last < 0 || ending && n > last
          ? CaretBase.Outer : Inner(min(n, last));
      | Some(Tile(_) | Grout(_) | Secondary(_) | Projector(_))
      | None => caret
      }
    };
  let sel = z.selection;
  if (Selection.is_empty(sel)) {
    let piece = Siblings.neighbor(Right, z.relatives.siblings);
    {
      ...z,
      caret: fit(~ending=false, piece, z.caret),
    };
  } else {
    let right = Direction.equal(sel.focus, Right);
    let caret = fit(~ending=right, Selection.focus_piece(sel), z.caret);
    let anchor_caret =
      fit(~ending=!right, Selection.anchor_piece(sel), sel.anchor_caret);
    {
      ...z,
      caret,
      selection: {
        ...sel,
        anchor_caret,
      },
    };
  };
};

/* A joined editor can verify the settled edit in every program that
   contains one of the renamed tiles. */
type check = (Id.Set.t, Zipper.t) => bool;

/* Whether every distinct stitched program containing a renamed tile keeps its
   bindings, member interfaces, and acquires no new static errors. */
let check_programs =
    (ids: Id.Set.t, programs: list((Language.Exp.t, Language.Exp.t))): bool => {
  let changed = Id.Set.to_list(ids);
  let checked = ref([]);
  List.for_all(programs, ~f=((before, after)) =>
    if (List.exists(checked^, ~f=((a, b)) =>
          phys_equal(before, a) && phys_equal(after, b)
        )) {
      true;
    } else {
      checked := [(before, after), ...checked^];
      let old_map = check_term(before);
      !List.exists(changed, ~f=Id.Map.mem(old_map))
      || {
        let new_map = check_term(after);
        MemberRename.preserves_members(~ids, ~before=old_map, ~after=new_map)
        && preserves_bindings(~before=old_map, new_map)
        && !adds_errors(~before=old_map, new_map);
      };
    }
  );
};

let go =
    (
      ~check_rename: check=(_, _) => true,
      ~root: Sort.t,
      name: Token.t,
      z: Zipper.t,
    )
    : Result.t(Zipper.t, string) => {
  open Result.Let_syntax;
  let info_map = statics(~root, z);
  let%bind (ids, old_name, member) = resolve_occurrences(info_map, z);
  let not_valid = () => Error("\"" ++ name ++ "\" is not a valid name here.");
  if (String.equal(name, old_name)) {
    Ok(z);
  } else {
    let%bind () =
      switch (member) {
      | Some(resolved) =>
        MemberRename.check_no_collision(
          ~info_map,
          ~old_name,
          ~new_name=name,
          resolved,
        )
      | None => Ok()
      };
    let invalid = ref(false);
    let renamed =
      ZipperBase.MapPiece.go(
        p =>
          switch (p) {
          | Tile(t) when Id.Set.mem(ids, t.id) =>
            switch (relabel(~old_name, name, t)) {
            | Some(t) => [Tile(t)]
            | None =>
              invalid := true;
              [p];
            }
          | Tile(_)
          | Grout(_)
          | Projector(_)
          | Secondary(_) => [p]
          },
        z,
      );
    if (invalid^) {
      not_valid();
    } else {
      /* Verify exactly the settled source that the editor will install. */
      let renamed =
        fix_caret(ids, name, renamed) |> Settle.go(~was=z, ~root);
      let renamed_map = statics(~root, renamed);
      if (!preserves_bindings(~before=info_map, renamed_map)) {
        Error(
          "Renaming \""
          ++ old_name
          ++ "\" to \""
          ++ name
          ++ "\" would change what some name refers to.",
        );
      } else if (adds_errors(~before=info_map, renamed_map)) {
        not_valid();
      } else if (!check_rename(ids, renamed)) {
        Error("This change would affect another cell.");
      } else {
        Ok(renamed);
      };
    };
  };
};
