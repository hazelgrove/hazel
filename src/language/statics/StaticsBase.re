open Util.OptUtil.Syntax;
module Info = Info;

/* The terms whose info came first after a type has come to the limit of
   unfolding: while it was found, or while the infos of its parts were put
   together. They are marked at the end (with_endless_marked), as an info can be
   replaced until then. */
let endless: ref(list(Id.t)) = ref([]);
let note_endless = (info: Info.t) =>
  if (Unfolding.is_unmarked^) {
    switch (info) {
    | InfoExp(_)
    | InfoPat(_)
    | InfoTyp(_) =>
      Unfolding.is_unmarked := false;
      endless := [Info.id_of(info), ...endless^];
    /* What is around it is an expression. */
    | InfoTPat(_)
    | InfoHyp(_)
    | InfoLabel(_)
    | InfoMPat(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoDrv(_)
    | Secondary(_) => ()
    };
  };

module Map = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Id.Map.t(Info.t);

  let empty = Id.Map.empty;
  let lookup = (id, m) => Id.Map.find(m, id);
  let add_info = (ids: list(Id.t), info: Info.t, m: t): t => {
    note_endless(info);
    ids
    |> List.fold_left(
         ~f=(m, id) => Id.Map.set(m, ~key=id, ~data=info),
         ~init=m,
       );
  };

  let add_missing_info = (ids: list(Id.t), info: Info.t, m: t): t =>
    ids
    |> List.fold_left(
         ~f=
           (m, id) =>
             switch (Id.Map.find(m, id)) {
             | Some(_) => m
             | None => Id.Map.set(m, ~key=id, ~data=info)
             },
         ~init=m,
       );

  let error_ids = (info_map: t): list(Id.t) =>
    Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc)
      /* Second clause is to eliminate non-representative ids,
       * which will not be found in the measurements map */
      =>
        Info.is_error(info) && Id.equal(id, Info.id_of(info))
          ? [id, ...acc] : acc
      );
  let warning_ids = (info_map: t): list(Id.t) =>
    Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
      acc
      |> (
        Info.is_warning(info) && Id.equal(id, Info.id_of(info))
          ? List.cons(id) : Fn.id
      )
    );

  /* The ids of binding sites for for all references in term with `id` */
  let refs_in = (m: t, id: Id.t): Binding.s =>
    switch (lookup(id, m)) {
    | Some(InfoExp({ co_ctx, ctx, _ })) =>
      co_ctx
      |> Util.VarMap.to_list
      |> List.map(~f=((n, _)) => Ctx.binding_of(ctx, n))
    | _ => []
    };

  let bound_in = (m: t, id: Id.t): Binding.s =>
    switch (lookup(id, m)) {
    | Some(InfoPat({ user_term, _ })) => Pat.bindings(user_term)
    | _ => []
    };

  let parent_ci_of = (map: t, id: Id.t): option(Info.t) => {
    let* ci = lookup(id, map);
    let* parent_id = Info.parent_id_of(ci);
    lookup(parent_id, map);
  };

  let parent_term_of = (map: t, id: Id.t): option(Any.t) => {
    let* ci = parent_ci_of(map, id);
    Info.any_of(ci);
  };

  /* Where the member `x` of `m.x` is declared: the name of that item in the
     signature of the module, which is the module's own where it has none. */
  let member_binding_site = (m: t, info: Info.t): option(Id.t) =>
    switch (info, parent_ci_of(m, Info.id_of(info))) {
    | (
        InfoLabel({
          cls: Exp(ModuleMember),
          user_term: { term: Label(name), _ },
          ctx,
          _,
        }),
        Some(
          InfoExp({ cls: Exp(Constructor), syn_ty, _ }) |
          InfoPat({ user_term: { term: Qualified(_), _ }, syn_ty, _ }),
        ),
      ) =>
      /* A submodule can have the same name. Follow the result of the
         selection already checked, even if another type was expected. */
      let (ctx, ty) =
        switch (syn_ty.term) {
        | Poly(p, t) =>
          let (ctx, _, t) = Typ.under_binder(ctx, p, t);
          (ctx, t);
        | _ => (ctx, syn_ty)
        };
      switch (MatchedTyp.ana_ctr_decl(ctx, name, ty)) {
      | DeclaredInAna(id) => id
      | NotInAna => None
      };
    | (
        InfoLabel({
          cls: Exp(ModuleMember),
          user_term: { term: Label(name), _ },
          ctx,
          _,
        }),
        Some(InfoExp({ user_term: { term: Dot(e, _), _ }, _ })),
      ) =>
      let* e_info = lookup(Exp.rep_id(e), m);
      let* s =
        switch (e_info) {
        | InfoExp({ elab_syn_ty, _ }) => Typ.head_sig(ctx, elab_syn_ty)
        /* A module is an expression. */
        | _ => None
        };
      let* id = Sig.value_name_id(Sig.items(s), name);
      Id.equal(id, Id.invalid) ? None : Some(id);
    /* Only a member's name in an expression is one. */
    | _ => None
    };

  /* Follow the same step for go-to-definition as for reduction. */
  let label_binding_site = (m: t, info: Info.t): option(Id.t) => {
    let* (name, ctx) =
      switch (info) {
      | InfoLabel({ user_term: { term: Label(name), _ }, ctx, _ }) =>
        Some((name, ctx))
      /* Only the label of a projection names a declaration elsewhere. */
      | _ => None
      };
    let* (carrier, step) =
      switch (parent_ci_of(m, Info.id_of(info))) {
      | Some(InfoTyp({ ty: { term: Path(Select(t, kind, _)), _ }, _ })) =>
        Some((t, Some(kind)))
      | Some(InfoTyp({ ty: { term: ProdProjection(t, _), _ }, _ })) =>
        Some((t, None))
      | _ => None
      };
    let signature = Option.is_some(step) ? Typ.path_sig : Typ.as_sig;
    let* id =
      switch (signature(ctx, carrier)) {
      | Some(items) =>
        let resolved =
          Typ.resolved_items(
            ~ctx,
            ~self=?Option.map(step, ~f=_ => carrier),
            Closed(items),
          );
        let is_module_item = (item: Sig.t) =>
          Option.exists(Sig.typ_of_item(item), ~f=Typ.is_module(ctx));
        let declared = (~as_module) =>
          List.find_map(resolved, ~f=(item: Sig.t) =>
            switch (item.term) {
            | SigType(tp, _)
                when
                  !as_module
                  && Option.exists(TPat.head_name_of(tp), ~f=x =>
                       String.equal(TyVar.written(x), name)
                     ) =>
              Some(TPat.rep_id(tp))
            | SigModule(_)
            | SigLet(_) when as_module && is_module_item(item) =>
              Sig.value_name_id([item], name)
            | SigHole(_)
            | SigType(_)
            | SigModule(_)
            | SigLet(_)
            | Invalid(_)
            | EmptyHole
            | MultiHole(_) => None
            }
          );
        switch (Typ.signature_selection(step, Sig.members(resolved), name)) {
        | TypeStep => declared(~as_module=false)
        | ModuleStep => declared(~as_module=true)
        };
      | None when Option.is_some(step) => None
      | None =>
        let head =
          MatchedTyp.head(ctx, Kinding.erase_kind_errors(ctx, carrier));
        switch (Typ.tuple_type(head)) {
        | Entries(ts) =>
          switch (Typ.project_entry(ts, name)) {
          | Some(Labeled(_, { annotation: { ids: [id, ..._], _ }, _ }, _)) =>
            Some(id)
          | Some(_)
          | None => None
          }
        | MayBeTuple
        | NoTuple => None
        };
      };
    Id.equal(id, Id.invalid) ? None : Some(id);
  };

  /* Map-aware binding-site lookup. For `Label`s in projection
     position the binding lives outside the term itself — in the
     enclosing `ProdProjection`'s carrier — so we need the map to
     walk to it. Other forms route through the pure
     `Info.get_binding_site`. */
  let own_binding_site_of = (m: t, info: Info.t): option(Id.t) =>
    switch (Info.get_binding_site(info)) {
    | Some(_) as b => b
    | None =>
      Option.first_some(
        member_binding_site(m, info),
        label_binding_site(m, info),
      )
    };

  /* As own_binding_site_of, where a projection (`M.x` or `M.T`) has the binding site
     of its label: at the label, the caret indicates the projection. */
  let binding_site_of = (m: t, info: Info.t): option(Id.t) =>
    switch (info) {
    | InfoExp({ user_term: { term: Dot(_, label), _ }, _ })
    | InfoPat({ user_term: { term: Qualified(_, label), _ }, _ })
    | InfoTyp({
        user_term:
          {
            term: ProdProjection(_, label) | Path(Select(_, _, label)),
            _,
          },
        _,
      }) =>
      Option.bind(
        lookup(Label.rep_id(label), m),
        ~f=own_binding_site_of(m),
      )
    | InfoTyp(_)
    | InfoExp(_)
    | InfoPat(_)
    | InfoTPat(_)
    | InfoDrv(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoHyp(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | Secondary(_) => own_binding_site_of(m, info)
    };

  /* Collect all infos whose binding site is `binding_id`, plus `binding_id`
     itself. Of a projected type only the label is one, not the projection.
     Deduplication is handled by accumulating into an `Id.Set`. */
  let ids_referencing_binding = (m: t, binding_id: Id.t): Id.Set.t =>
    Id.Map.fold(
      m,
      ~init=Id.Set.singleton(binding_id),
      ~f=(~key as id, ~data as info, acc) =>
      switch (own_binding_site_of(m, info)) {
      | Some(id') when Id.equal(id', binding_id) => Id.Set.add(acc, id)
      | _ => acc
      }
    );

  /* IDs to highlight for a variable/type/constructor reference:
   * all infos that resolve to the same binding site id, plus the binding id. */
  let var_highlight_ids = (m: t, ci: Info.t): list(Id.t) => {
    let binding_id =
      switch (binding_site_of(m, ci)) {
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
    Option.value_map(binding_id, ~default=[], ~f=binding_id =>
      Id.Set.to_list(ids_referencing_binding(m, binding_id))
    );
  };

  /* Starting from a binding site id (possibly inside a deep pattern),
   * climb ancestor ids to find the enclosing let, and return
   * the id of its body expression. */
  let enclosing_let_of_binding =
      (~statics: t, ~binding_id: Id.t): option(Id.t) => {
    open Util.OptUtil.Syntax;
    let* ci_binder = lookup(binding_id, statics);
    let rec climb = (ancs: list(Id.t)): option(Id.t) =>
      switch (ancs) {
      | [] => None
      | [ancestor_id, ...rest] =>
        let* ci = lookup(ancestor_id, statics);
        switch (ci) {
        | InfoExp({ user_term: { term: Let(pat, def, _), _ }, _ })
        | InfoMod({ user_term: { term: ModLet(pat, def), _ }, _ }) =>
          List.exists(
            ~f=(b: Binding.t) => Id.equal(b.id, binding_id),
            Pat.bindings(SugaredLet.binder(pat)),
          )
            ? Some(IdTagged.rep_id(def)) : climb(rest)
        | InfoExp({ user_term: { term: ModuleExp(mp, def, _), _ }, _ })
        | InfoMod({ user_term: { term: ModuleMod(mp, def), _ }, _ }) =>
          List.exists(
            Pat.bindings(SugaredLet.binder(MPat.to_pat(mp))),
            ~f=(b: Binding.t) =>
            Id.equal(b.id, binding_id)
          )
            ? Some(IdTagged.rep_id(def)) : climb(rest)
        | InfoExp(_) => None
        | InfoDrv(_)
        | InfoPat(_)
        | InfoTyp(_)
        | InfoTPat(_)
        | InfoMod(_)
        | InfoSig(_)
        | InfoHyp(_)
        | InfoMPat(_)
        | InfoLabel(_)
        | Secondary(_) => climb(rest)
        };
      };
    climb(Info.ancestors_of(ci_binder));
  };

  let lookup_exp = (id: Id.t, m: t): option(Info.exp) =>
    switch (lookup(id, m)) {
    | Some(InfoExp(info)) => Some(info)
    | _ => None
    };

  let lookup_pat = (id: Id.t, m: t): option(Info.pat) =>
    switch (lookup(id, m)) {
    | Some(InfoPat(info)) => Some(info)
    | _ => None
    };

  let lookup_typ = (id: Id.t, m: t): option(Info.typ) =>
    switch (lookup(id, m)) {
    | Some(InfoTyp(info)) => Some(info)
    | _ => None
    };

  let kind_found =
      (lookup: Id.t => option(Info.typ), ty: Typ.t): option(TypKind.t) =>
    switch (lookup(Typ.rep_id(ty))) {
    | Some({ user_term, ty: closed, typ_kind, _ })
        when phys_equal(user_term, ty) || phys_equal(closed, ty) =>
      Some(typ_kind)
    | Some(_)
    | None => None
    };

  let kind_of = (m: t, ty) => kind_found(id => lookup_typ(id, m), ty);

  let ty_of = (id: Id.t, m: t): option(Typ.t) =>
    switch (lookup(id, m)) {
    | Some(InfoExp({ elab_syn_ty, _ })) => Some(elab_syn_ty)
    | Some(InfoPat({ ty, _ })) => Some(ty)
    | Some(InfoMod({ ty, _ })) => ty
    | _ => None
    };

  let update_exp = (~default: option(Info.exp)=?, id: Id.t, change, m: t): t =>
    switch (Option.first_some(lookup_exp(id, m), default)) {
    | Some(info) =>
      add_info(Exp.info_ids(info.user_term), InfoExp(change(info)), m)
    | None => m
    };

  let replace_exp = (id: Id.t, info: Info.exp): (t => t) =>
    update_exp(~default=info, id, ({ program, _ }) =>
      {
        ...info,
        program,
      }
    );

  let ctx_of = (id: Id.t, m: t): option(Ctx.t) =>
    Option.map(lookup(id, m), ~f=Info.ctx_of);

  let ancestors_of = (id: Id.t, m: t): list(Id.t) =>
    Option.value_map(lookup(id, m), ~default=[], ~f=Info.ancestors_of);
};

/* Records `info` in place of the Info of the expression with this id. An
   expression with several ids, as a list has, has its Info at each. They stay
   alike: what goes through the errors tells one from two by that. */
let put_exp = (id: Id.t, info: Info.exp, m: Map.t): Map.t => {
  let ids = Exp.info_ids(info.user_term);
  let ids = List.mem(ids, id, ~equal=Id.equal) ? ids : [id, ...ids];
  Map.add_info(ids, InfoExp(info), m);
};

/* Records the expressions in `path`, outermost first, as what the elaborated
   program has at their ids. For in_program, and for a rule that cannot use it. */
let rec record_paths =
        (
          ~cast_parts,
          ~around,
          ~co_ctx=?,
          ~probe_targets=?,
          path: list(Exp.t),
          m: Map.t,
        )
        : Map.t => {
  let union_names = Option.map(co_ctx, ~f=CoCtx.program_names);
  let with_more = (program: Info.program): Info.program => {
    ...program,
    co_ctx:
      Option.value_map(union_names, ~default=program.co_ctx, ~f=union =>
        union(program.co_ctx)
      ),
    probe_targets:
      Option.value_map(probe_targets, ~default=program.probe_targets, ~f=more =>
        SubexpProbeTargets.union_all([more, program.probe_targets])
      ),
  };
  let adds_nothing = Option.is_none(co_ctx) && Option.is_none(probe_targets);
  let field = (around, m, entry) =>
    record_paths(
      ~cast_parts,
      ~around,
      ~co_ctx?,
      ~probe_targets?,
      Exp.value_path(TupleEntry.value(entry)),
      m,
    );
  List.fold(
    path,
    ~init=(around, m),
    ~f=((around, m), e) => {
      let id = Exp.rep_id(e);
      switch (e.term, Map.lookup_exp(id, m)) {
      | (_, Some({ program, _ } as info)) =>
        let inserted = List.rev(around);
        let is_recorded =
          adds_nothing
          && phys_equal(program.program_term, e)
          && List.equal(phys_equal, program.inserted, inserted);
        let recorded = () =>
          put_exp(
            id,
            {
              ...info,
              program:
                with_more({
                  ...program,
                  program_term: e,
                  inserted,
                }),
            },
            m,
          );
        let m = is_recorded ? m : recorded();
        switch (e.term) {
        /* A cast can change several fields of a written tuple. Each
           field starts a new path of its own. */
        | Tuple(es) when cast_parts && !is_recorded => (
            [],
            List.fold(es, ~init=m, ~f=field([])),
          )
        /* Only a written tuple has multiple field paths for ascribe_parts. */
        | _ => ([], m)
        };
      | (Asc(_) | FixF(_), None) => ([e, ...around], m)
      /* An inserted tuple belongs to its sole field. A cast inside it,
         or a fixpoint around it, changes the entry at that same site. */
      | (Tuple([entry]), None) => ([], field([e, ...around], m, entry))
      /* Statics made this one, and evaluation finds no entry for it. */
      | (_, None) => ([], m)
      };
    },
  )
  |> snd;
};

let record_program = record_paths(~cast_parts=false, ~around=[]);

/* Changes `d`, the elaboration of an expression that has its Info, and records
   the result in one step.

   Info.program is what the elaborated program has at an id. The incremental
   cache looks an entry up by the id of what it evaluates, and compares
   Info.program there: the term, and what the term's names stand for. If the
   program has something else there, an edit of the difference gives a stale
   result. So a rule that changes an elaboration it got from a rule below, or
   puts something around it under the same id, does it through here. Casts that
   a rule puts around its parts need not: they have ids of their own, and
   without an entry they are evaluated each time.

   `co_ctx` and `probe_targets` are what these depend on besides what their
   Infos say. Too much only costs reuse. test/ProgramEntries.re checks all
   this. */
let in_program =
    (~co_ctx=?, ~probe_targets=?, change: Exp.t => Exp.t, d: Exp.t, m: Map.t)
    : (Exp.t, Map.t) => {
  let d = change(d);
  (d, record_program(~co_ctx?, ~probe_targets?, Exp.value_path(d), m));
};

let set_marks_exp = (m: Map.t, e: Exp.t, marks: list(Mark.t)): Map.t =>
  Map.update_exp(
    Exp.rep_id(e),
    info =>
      {
        ...info,
        marks,
      },
    m,
  );

let append_mark_exp = (m: Map.t, e: Exp.t, extra: list(Mark.t)): Map.t =>
  Map.update_exp(
    Exp.rep_id(e),
    info =>
      {
        ...info,
        marks: info.marks @ extra,
      },
    m,
  );

let set_marks_pat = (m: Map.t, p: Pat.t, marks: list(Mark.t)): Map.t =>
  switch (Map.lookup_pat(Pat.rep_id(p), m)) {
  | Some(info) =>
    Map.add_info(
      Pat.info_ids(info.user_term),
      InfoPat({
        ...info,
        marks,
      }),
      m,
    )
  | None => m
  };

let set_marks_label = (m: Map.t, l: Label.t, marks: list(Mark.t)): Map.t =>
  switch (Map.lookup(Label.rep_id(l), m)) {
  | Some(Info.InfoLabel(info)) =>
    Map.add_info(
      IdTagged.ids(info.user_term),
      InfoLabel({
        ...info,
        marks,
      }),
      m,
    )
  | Some(
      InfoDrv(_) | InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) |
      InfoMod(_) |
      InfoSig(_) |
      InfoHyp(_) |
      InfoMPat(_) |
      Secondary(_),
    )
  | None => m
  };

/* Add marks to the type `t`'s info, which then has no ok message. None if
   `t` has no info of its own. */
let append_mark_typ =
    (m: Map.t, t: Typ.t, extra: list(Mark.t)): option(Map.t) =>
  switch (Map.lookup(Typ.rep_id(t), m)) {
  | Some(Info.InfoTyp(info)) =>
    Some(
      Map.add_info(
        Typ.info_ids(info.user_term),
        InfoTyp({
          ...info,
          marks: info.marks @ extra,
          message: None,
        }),
        m,
      ),
    )
  | Some(
      InfoExp(_) | InfoPat(_) | InfoDrv(_) | InfoTPat(_) | InfoMod(_) |
      InfoSig(_) |
      InfoHyp(_) |
      InfoMPat(_) |
      InfoLabel(_) |
      Secondary(_),
    )
  | None => None
  };

/* append_mark_exp for whichever sort `any` is; sorts without marks on their
   info are left alone */
let append_mark_any = (m: Map.t, any: Any.t, extra: list(Mark.t)): Map.t =>
  switch (any) {
  | Exp(e) => append_mark_exp(m, e, extra)
  | Pat(p) =>
    switch (Map.lookup(Pat.rep_id(p), m)) {
    | Some(Info.InfoPat(info)) =>
      Map.add_info(
        Pat.info_ids(info.user_term),
        InfoPat({
          ...info,
          marks: info.marks @ extra,
        }),
        m,
      )
    | Some(
        InfoLabel(_) | InfoDrv(_) | InfoExp(_) | InfoTyp(_) | InfoTPat(_) |
        InfoMod(_) |
        InfoSig(_) |
        InfoHyp(_) |
        InfoMPat(_) |
        Secondary(_),
      )
    | None => m
    }
  | Typ(t) => append_mark_typ(m, t, extra) |> Option.value(~default=m)
  | Label(l) =>
    switch (Map.lookup(Label.rep_id(l), m)) {
    | Some(Info.InfoLabel(info)) =>
      Map.add_info(
        IdTagged.ids(info.user_term),
        InfoLabel({
          ...info,
          marks: info.marks @ extra,
        }),
        m,
      )
    | Some(
        InfoDrv(_) | InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) |
        InfoMod(_) |
        InfoSig(_) |
        InfoHyp(_) |
        InfoMPat(_) |
        Secondary(_),
      )
    | None => m
    }
  | TPat(tp) =>
    switch (Map.lookup(TPat.rep_id(tp), m)) {
    | Some(Info.InfoTPat(info)) =>
      Map.add_info(
        IdTagged.ids(info.user_term),
        InfoTPat({
          ...info,
          marks: info.marks @ extra,
          message: None,
        }),
        m,
      )
    | Some(
        InfoLabel(_) | InfoDrv(_) | InfoExp(_) | InfoPat(_) | InfoTyp(_) |
        InfoMod(_) |
        InfoSig(_) |
        InfoHyp(_) |
        InfoMPat(_) |
        Secondary(_),
      )
    | None => m
    }
  | MPat(mp) =>
    switch (Map.lookup(MPat.rep_id(mp), m)) {
    | Some(Info.InfoMPat(info)) =>
      Map.add_info(
        IdTagged.ids(info.user_term),
        InfoMPat({
          ...info,
          marks: info.marks @ extra,
        }),
        m,
      )
    | Some(
        InfoLabel(_) | InfoDrv(_) | InfoExp(_) | InfoPat(_) | InfoTyp(_) |
        InfoTPat(_) |
        InfoMod(_) |
        InfoHyp(_) |
        InfoSig(_) |
        Secondary(_),
      )
    | None => m
    }
  | Rul(_)
  | Drv(_)
  | Mod(_)
  | Sig(_)
  | Hyp(_)
  | Any(_) => m
  };

let map_m = (f, xs, m: Map.t) =>
  List.fold_map(xs, ~init=m, ~f=(m, x) => Tuple2.swap(f(x, m)))
  |> Tuple2.swap;

let map_m2 = (f, xs, ys, m: Map.t) =>
  List.fold2_exn(
    ~f=((zs, m), x, y) => f(x, y, m) |> (((z, m)) => (zs @ [z], m)),
    ~init=([], m),
    xs,
    ys,
  );

let syn = Unknown(SynSwitch) |> Typ.temp;

/* Type after hole fixing: best type consistent with analysis expectation and
   statics synthetic type ([met], their Typ.meet). On meet failure, prefer syn
   under synthesis and ana under analysis. */
let settled_typ =
    (~met: option(Typ.t), ana: Typ.t, elab_syn_ty: Typ.t): Typ.t =>
  switch (met) {
  | Some(ty) => ty
  | None =>
    if (Typ.is_syn_plus(ana)) {
      elab_syn_ty;
    } else {
      ana;
    }
  };

let fixed_typ = (ctx: Ctx.t, ana: Typ.t, elab_syn_ty: Typ.t): Typ.t =>
  settled_typ(~met=Typ.meet(ctx, ana, elab_syn_ty), ana, elab_syn_ty);

/* Whether two callees of type applications are the same type function, though
   possibly at other arguments: `Result(String)` and `Result(Int)` are. */
let rec same_type_function = (ctx: Ctx.t, fn1: Typ.t, fn2: Typ.t): bool =>
  Typ.equal_up_to_aliases(ctx, fn1, fn2)
  || (
    switch (Typ.strip_wrappers(fn1).term, Typ.strip_wrappers(fn2).term) {
    | (TypParamAp(fn1, _), TypParamAp(fn2, _)) =>
      same_type_function(ctx, fn1, fn2)
    /* Only an application has a callee of its own. */
    | _ => false
    }
  );

/* How many times refined_where_consistent unrolls a type function that calls
   itself. Its argument can double each time. */
let max_refining_unrollings = 8;

/* Pair equal-sized tuples in the order of the type being refined. */
let refine_entries = (~entry, tys, entries, ~f) => {
  let entries =
    TupleEntry.arrange(~place=Typ.label_claim, ~entry, tys, entries);
  List.map2_exn(tys, entries, ~f);
};

/* The infos and what [find] gives beside them, where each term at which a type
   came to the limit of unfolding has an error for it. [e]: all of the program,
   which has it if the term is not there any more. */
let with_endless_marked = (e: Exp.t, find: unit => (Map.t, 'a)): (Map.t, 'a) => {
  let (before, was_unmarked) = (endless^, Unfolding.is_unmarked^);
  endless := [];
  Unfolding.is_unmarked := false;
  let (m, found) = find();
  let sites =
    Unfolding.is_unmarked^ ? [Exp.rep_id(e), ...endless^] : endless^;
  endless := before;
  Unfolding.is_unmarked := was_unmarked;
  let mark = (m, id) =>
    switch (Map.lookup(id, m)) {
    | Some(Info.InfoTyp({ user_term, _ })) =>
      append_mark_any(m, Typ(user_term), [TypDoesNotEnd])
    | Some(Info.InfoPat({ user_term, _ })) =>
      append_mark_any(m, Pat(user_term), [TypDoesNotEnd])
    | Some(Info.InfoExp({ user_term, _ })) =>
      append_mark_exp(m, user_term, [TypDoesNotEnd])
    /* No other sort of term is noted. */
    | Some(_)
    | None => append_mark_exp(m, e, [TypDoesNotEnd])
    };
  let sites = List.dedup_and_sort(sites, ~compare=Id.compare);
  (List.fold(sites, ~init=m, ~f=mark), found);
};

/* `syn` refined by `ana` where the two agree: their meet if they have one;
   otherwise, for products of one size (entry by entry, unless the two have
   different labels), arrows, lists, the arguments of the constructors two
   sums share, those of one type function applied twice, or the bodies of two
   `poly`, two `abs` or two `rec` types read under one binder, each part
   refined on its own; otherwise `syn`. A recursive type is read as its
   unrolling beside a type of another form. So a binder that conflicts with
   `ana` in one part still has what `ana` expects of the others.

   `seen` holds the pairs being refined through an unrolling on the way here.
   At a pair in it, the types only repeat, and `syn` is kept as it is. A type
   function that calls itself at an argument that grows, `P((a, a))` in `P(a)`,
   never repeats: `unrollings` is how many are left, in all.

   With [only_conflicts] nothing is refined: `syn`, with `?` for each part that
   conflicts with `ana` as a whole. */
let refined_where_consistent =
    (~only_conflicts=false, ctx: Ctx.t, ana: Typ.t, syn: Typ.t): Typ.t => {
  let unrollings = ref(max_refining_unrollings);
  let conflicting = syn =>
    only_conflicts ? Unknown(Internal) |> Typ.temp : syn;
  let rec go =
          (~seen: list((Typ.t, Typ.t)), ctx: Ctx.t, ana: Typ.t, syn: Typ.t)
          : Typ.t =>
    switch (Typ.meet(ctx, ana, syn)) {
    | Some(ty) => only_conflicts ? syn : ty
    | None =>
      let refine = go(~seen, ctx);
      let under_binders = (form, (ana_tp, ana_body), (syn_tp, syn_body)) =>
        switch (Typ.shared_binders(ctx, ana_tp, ana_body, syn_tp, syn_body)) {
        | Some((tp, ana_body, syn_body)) =>
          form(tp, go(~seen, Typ.bind_apart(ctx, tp), ana_body, syn_body))
          |> Typ.temp
        /* They bind different numbers of variables. */
        | None => conflicting(syn)
        };
      let refine_entry = (syn, ana) => {
        let refined = TupleEntry.map(refine(TupleEntry.value(ana)), syn);
        /* As in a meet, `?` takes no label where either says so. */
        Typ.closed_if(
          Typ.is_closed(ana) || Typ.is_closed(syn),
          switch (
            TupleEntry.line_up(Typ.label_claim(ana), Typ.label_claim(syn))
          ) {
          | Agree(slot)
          | NotKnownYet(slot) =>
            TupleEntry.with_slot(slot, TupleEntry.value(refined))
          | Differ =>
            switch (
              TupleEntry.known_label_name(ana),
              TupleEntry.known_label_name(syn),
            ) {
            | (Some(_), Some(_)) => syn
            /* A label on one side only is all that conflicts there: it is set
               aside, as match_entries does, and the types are refined. */
            | (Some(_), None)
            | (None, Some(_) | None) => refined
            }
          },
        );
      };
      let is_recursive = ty => Option.is_some(Typ.recursive_head(ty));
      let rec is_application = (ty: Typ.t) =>
        switch (ty.term) {
        | TypParamAp(_) => true
        /* An entry of one that is recursive. */
        | Path(Select(ty, _, _))
        | ProdProjection(ty, _) => is_application(ty)
        /* Every other form is none. */
        | _ => false
        };
      let is_seen = (ana, syn) =>
        List.exists(seen, ~f=((ana', syn')) =>
          Typ.fast_equal(ana', ana) && Typ.fast_equal(syn', syn)
        );
      let unapplied = ty => Typ.weak_head_normalize(~apply=false, ctx, ty);
      let by_arguments =
        switch (unapplied(ana).term, unapplied(syn).term) {
        | (TypParamAp(ana_fn, ana_arg), TypParamAp(syn_fn, syn_arg))
            when same_type_function(ctx, ana_fn, syn_fn) =>
          switch (
            List.map2(
              TypDeferral.slots(ana_arg),
              TypDeferral.slots(syn_arg),
              ~f=refine,
            )
          ) {
          | Ok([arg]) =>
            Some(TypParamAp(refine(ana_fn, syn_fn), arg) |> Typ.temp)
          | Ok(args) =>
            Some(
              TypParamAp(refine(ana_fn, syn_fn), TypTuple(args) |> Typ.temp)
              |> Typ.temp,
            )
          | Unequal_lengths => None
          }
        /* Any other two types have no arguments to compare. */
        | _ => None
        };
      switch (by_arguments) {
      | Some(ty) => ty
      | None =>
        let ana_head = Typ.weak_head_normalize(ctx, ana);
        let syn_head = Typ.weak_head_normalize(ctx, syn);
        let refined =
          switch (ana_head.term, syn_head.term) {
          | (Prod(anas), Prod(syns))
              when
                only_conflicts
                && List.length(anas) == List.length(syns)
                && refine_entries(
                     ~entry=Typ.label_claim, syns, anas, ~f=(syn, ana) =>
                     switch (
                       TupleEntry.line_up(
                         Typ.label_claim(ana),
                         Typ.label_claim(syn),
                       )
                     ) {
                     | Differ => true
                     | Agree(_)
                     | NotKnownYet(_) => false
                     }
                   )
                |> List.exists(~f=Fn.id) =>
            conflicting(syn)
          | (Sum(anas), Sum(syns))
              when
                only_conflicts
                && Option.is_none(
                     ConstructorMap.meet(
                       ~size=_ => 0,
                       Typ.equal,
                       (ana, _) => Some(ana),
                       anas,
                       syns,
                     ),
                   ) =>
            conflicting(syn)
          | (Prod(anas), Prod(syns))
              when List.length(anas) == List.length(syns) =>
            Prod(
              refine_entries(
                ~entry=Typ.label_claim,
                syns,
                anas,
                ~f=refine_entry,
              ),
            )
            |> Typ.temp
          | (Arrow(ana_in, ana_out), Arrow(syn_in, syn_out)) =>
            Arrow(refine(ana_in, syn_in), refine(ana_out, syn_out))
            |> Typ.temp
          | (List(ana_elem), List(syn_elem)) =>
            List(refine(ana_elem, syn_elem)) |> Typ.temp
          | (Sum(ana_ctrs), Sum(syn_ctrs)) =>
            Sum(ConstructorMap.refine(refine, ~ana=ana_ctrs, ~syn=syn_ctrs))
            |> Typ.temp
          | (Poly(ana_tp, ana_body), Poly(syn_tp, syn_body)) =>
            under_binders(
              (tp, body) => Poly(tp, body),
              (ana_tp, ana_body),
              (syn_tp, syn_body),
            )
          | (TypAbs(ana_tp, ana_body), TypAbs(syn_tp, syn_body)) =>
            under_binders(
              (tp, body) => TypAbs(tp, body),
              (ana_tp, ana_body),
              (syn_tp, syn_body),
            )
          | (Rec(ana_tp, ana_body), Rec(syn_tp, syn_body)) =>
            under_binders(
              (tp, body) => Rec(tp, body),
              (ana_tp, ana_body),
              (syn_tp, syn_body),
            )
          /* A recursive type is its unrolling, whatever form the other type
             has. */
          | (Rec(_) | TypParamAp(_) | ProdProjection(_), _)
          | (_, Rec(_) | TypParamAp(_) | ProdProjection(_))
              when
                (is_recursive(ana_head) || is_recursive(syn_head))
                && !is_seen(ana_head, syn_head)
                && (
                  !(is_application(ana_head) || is_application(syn_head))
                  || unrollings^ > 0
                ) =>
            if (is_application(ana_head) || is_application(syn_head)) {
              unrollings := unrollings^ - 1;
            };
            switch (Typ.unroll(ctx, ana_head), Typ.unroll(ctx, syn_head)) {
            | (Some(ana_unrolled), Some(syn_unrolled)) =>
              let refined =
                Unfolding.one_more(
                  ~otherwise=() => syn_unrolled,
                  () =>
                    go(
                      ~seen=[(ana_head, syn_head), ...seen],
                      ctx,
                      ana_unrolled,
                      syn_unrolled,
                    ),
                );
              Typ.fast_equal(refined, syn_unrolled) ? syn : refined;
            /* A type with no unrolling has no parts. */
            | (None, _)
            | (_, None) => conflicting(syn)
            };
          /* Nothing of ana is lost by keeping syn here:
             - Two forms that differ conflict as a whole: no part of one answers
               to a part of the other. Nor do the entries of products of
               different sizes line up, or the arguments of two type functions.
             - Atom, DrvQuoteTy, Label, Deferral, and a Var that is still
               one once normalized have no parts.
             - Unknown meets every type, so it does not get here.
             - Parens, Projector and ProdExtension are normalized away, and so is
               a ProdProjection, unless the entry is a recursive type.
             - Two signatures are kept apart whole: each is a module's type as it
               was written.
             - TypTuple is only ever the arguments of an application.
             - A recursive type gets here only where it repeats a pair in `seen`,
               or once there are no `unrollings` left. */
          | (
              Prod(_) | Arrow(_) | Unknown(_) | Atom(_) | DrvQuoteTy(_) | Var(_) |
              List(_) |
              Sum(_) |
              Deferral |
              Label(_) |
              Parens(_) |
              Projector(_) |
              Rec(_) |
              Poly(_) |
              TypAbs(_) |
              TypParamAp(_) |
              TypTuple(_) |
              Path(_) |
              ProdProjection(_) |
              ProdExtension(_) |
              TypeMember(_) |
              Sig(_),
              _,
            ) =>
            conflicting(syn)
          };
        /* By its names where nothing refines it. */
        Typ.fast_equal(refined, syn_head) ? syn : refined;
      };
    };
  go(~seen=[], ctx, ana, syn);
};

/* The type that the binder of a recursive `let` gives the names in it, where the
   definition is of type `ty`: a type that is written on it, or on one of the
   functions of a tuple, as it is written, and `ty` where none is. `p` is the
   binder's elaboration, and `m` has its infos.

   Unlike refined_by_binder below, which goes through a binder too: here what is
   written stays, though the definition says more. The names in
   `let f : Int -> ? = …` are of type `Int -> ?`, whatever it returns. There, for
   a `fix` as the user wrote it, what is written is made more precise by what the
   place expects, as that is what the body is checked against. */
let rec binder_typ = (ctx: Ctx.t, m: Map.t, ty: Typ.t, p: Pat.t): Typ.t =>
  switch (p.term, MatchedTyp.head(ctx, ty).term) {
  | (Parens(p) | Projector(_, p), _) => binder_typ(ctx, m, ty, p)
  | (Asc(_), _) =>
    switch (Map.lookup_pat(Pat.rep_id(p), m)) {
    | Some({ syn_ty, _ }) => syn_ty
    /* Not written, but inserted by elaboration. */
    | None => ty
    }
  | (Tuple(ps), Prod(tys)) when List.length(ps) == List.length(tys) =>
    Prod(
      List.map2_exn(tys, ps, ~f=(ty, p) =>
        TupleEntry.map(
          ty => binder_typ(ctx, m, ty, TupleEntry.value(p)),
          ty,
        )
      ),
    )
    |> Typ.temp
  /* No type is written on these. One written on a part of any but a tuple is
     a cast of that part, and a tuple gets here only where the definition's type
     has no entry for each of its own. */
  | (
      Tuple(_) | Var(_) | Wild | Invalid(_) | EmptyHole | MultiHole(_) | Atom(_) |
      ListLit(_) |
      Qualified(_) |
      Constructor(_) |
      Cons(_) |
      LabelLit(_) |
      TypeParams(_) |
      Ap(_),
      _,
    ) => ty
  };

/* Whether a type is written anywhere in `p`. */
let has_written_type = (p: Pat.t): bool => {
  let found = ref(false);
  let _ =
    Pat.map_term(
      ~f_pat=
        (continue, p) => {
          if (Pat.equal_cls(Pat.cls_of_term(p.term), Asc)) {
            found := true;
          };
          continue(p);
        },
      p,
    );
  found^;
};

/* What a fix's body is checked against and ascribed with: `ana`, refined by
   the outermost types written on the binder, which win where they conflict with it, but
   not where they only say less: that is binder_typ, above.
   Nothing else marked on the binder -- a label that is unexpected, repeated or
   malformed, or a tuple's size -- changes it.

   It is defined by recursion on the binder. Where ana is open, the type has
   the binder's own form, with its parts open in turn. The syn type of a tuple
   or a list is not used for that: it is built from its labels as they are
   written, errors and all.

   `p` is the binder's elaboration, whose entries are in the order `ana` has
   them in, and `m` has its infos. */
let rec refined_by_binder =
        (ctx: Ctx.t, m: Map.t, ana: Typ.t, p: Pat.t): Typ.t => {
  let go = refined_by_binder(ctx, m);
  let unknown = Unknown(Internal) |> Typ.temp;
  let info = p => Map.lookup_pat(Pat.rep_id(p), m);
  /* Whether an entry's label is marked as one the tuple should not have. The
     elaboration has no repeated ones (TupleEntry.take_repeated_labels). */
  let label_is_marked = (entry: TupleEntry.t(Pat.t)) =>
    switch (entry) {
    | Labeled(_, { term: Label(_), _ } as l, _) =>
      switch (Map.lookup(Label.rep_id(l), m)) {
      | Some(InfoLabel({ marks, _ })) => !List.is_empty(marks)
      | Some(
          InfoDrv(_) | InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) |
          InfoMod(_) |
          InfoSig(_) |
          InfoHyp(_) |
          InfoMPat(_) |
          Secondary(_),
        )
      | None => false
      }
    | Labeled(
        _,
        { term: Invalid(_) | EmptyHole | MultiHole(_) | ExplicitNonlabel, _ },
        _,
      )
    | Unlabeled(_) => false
    };
  /* `ty`, an entry of a tuple type, refined by the binder's entry there. Only
     a name that is not marked says what the label is: any other label is left
     out, though ty may be open and so would take it. Where it is only a guess
     that this is the entry's place, its form says nothing, but a type written on
     it does. */
  let entry =
      (~is_guess, ty: TupleEntry.t(Typ.t), p: TupleEntry.t(Pat.t))
      : TupleEntry.t(Typ.t) =>
    if (is_guess && !has_written_type(TupleEntry.value(p))) {
      ty;
    } else {
      let refined = go(TupleEntry.value(ty), TupleEntry.value(p));
      let claim: TupleEntry.claim =
        switch (TupleEntry.known_label_name(p)) {
        | Some(name) when !label_is_marked(p) =>
          Written(IdTagged.IdTag.temp(), Label.temp(Label(name)))
        | Some(_)
        | None => Open
        };
      Typ.closed_if(
        Typ.is_closed(ty),
        switch (TupleEntry.line_up(Typ.label_claim(ty), claim)) {
        | Agree(slot)
        | NotKnownYet(slot) => TupleEntry.with_slot(slot, refined)
        | Differ => TupleEntry.map(_ => refined, ty)
        },
      );
    };
  /* The elements of a list binder, and the binder of the rest of the list,
     if it has one. */
  let rec list_parts = (p: Pat.t): (list(Pat.t), option(Pat.t)) =>
    switch (p.term) {
    | Parens(p)
    | Projector(_, p) => list_parts(p)
    | ListLit(ps) => (ps, None)
    | Cons(hd, tl) =>
      let (ps, rest) = list_parts(tl);
      ([hd, ...ps], rest);
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Atom(_)
    | Qualified(_)
    | Constructor(_)
    | Var(_)
    | Tuple(_)
    | LabelLit(_)
    | TypeParams(_)
    | Ap(_)
    | Asc(_) => ([], Some(p))
    };
  /* The type a list binder has on its own. The elements of a list share one
     type: where those they are written with disagree, there is none. */
  let own_list_ty = (ps, rest) =>
    Typ.meet_all(
      ~empty=List(unknown) |> Typ.temp,
      ctx,
      List.map(ps, ~f=p => List(go(unknown, p)) |> Typ.temp)
      @ List.map(Option.to_list(rest), ~f=go(unknown)),
    );
  /* A rec type is its unrolling, as it is where the binder's parts are
     matched with ana's. */
  let ana_head = MatchedTyp.head(ctx, ana);
  /* ana as it is written, where nothing refines it. */
  let rebuilt = (term: Typ.term) => {
    let ty = Typ.temp(term);
    Typ.fast_equal(ty, ana_head) ? ana : ty;
  };
  switch (p.term, ana_head.term) {
  | (Parens(p) | Projector(_, p), _) => go(ana, p)
  | (Asc(_), _) =>
    switch (info(p)) {
    /* Where the written type fits what its place expects, it is not what
       conflicts with ana. */
    | Some({ ana: place, syn_ty: written, _ }) =>
      Typ.is_consistent(ctx, place, written)
        ? fixed_typ(ctx, ana, written)
        : refined_where_consistent(ctx, ana, written)
    | None => ana
    }
  | (Tuple(ps), Unknown(_)) =>
    let open_entry = Grammar.Unlabeled(unknown);
    Prod(List.map(ps, ~f=entry(~is_guess=false, open_entry))) |> Typ.temp;
  | (Tuple(ps), Prod(tys)) =>
    /* Which entry of a tuple of the wrong size stands where is a guess, and
       so is the place of one whose label has no place there. */
    let same_size = List.length(ps) == List.length(tys);
    /* Whether the marked labels are all that is wrong with the tuple, each on
       a place without one, as match_entries has it */
    let fits =
      same_size
      && List.for_all2_exn(tys, ps, ~f=(ty, p) =>
           Typ.entry_may_fit(~label_is_marked=label_is_marked(p), ty, p)
         );
    /* An entry whose label has no place in ana */
    let is_extra = p => label_is_marked(p) && !fits;
    let ps = same_size ? ps : List.filter(ps, ~f=p => !is_extra(p));
    switch (
      List.map2(tys, ps, ~f=(ty, p) =>
        entry(~is_guess=!same_size || is_extra(p), ty, p)
      )
    ) {
    | Ok(tys) => rebuilt(Prod(tys))
    | Unequal_lengths => ana
    };
  | (ListLit(_) | Cons(_), Unknown(_)) =>
    let (ps, rest) = list_parts(p);
    own_list_ty(ps, rest)
    |> Option.value(~default=List(unknown) |> Typ.temp);
  | (ListLit(_) | Cons(_), List(ty)) =>
    let (ps, rest) = list_parts(p);
    switch (own_list_ty(ps, rest)) {
    | Some(_) =>
      let ana = rebuilt(List(List.fold(ps, ~init=ty, ~f=go)));
      Option.fold(rest, ~init=ana, ~f=go);
    | None => ana
    };
  /* Two forms that differ conflict as a whole. */
  | (
      Tuple(_) | ListLit(_) | Cons(_),
      Prod(_) | List(_) | Arrow(_) | Atom(_) | DrvQuoteTy(_) | Var(_) | Sum(_) |
      Deferral |
      Label(_) |
      Parens(_) |
      Projector(_) |
      Rec(_) |
      Poly(_) |
      TypAbs(_) |
      TypParamAp(_) |
      TypTuple(_) |
      Path(_) |
      ProdProjection(_) |
      ProdExtension(_) |
      TypeMember(_) |
      Sig(_),
    ) => ana
  /* No other pattern has a part of its own to be compared with ana's,
     whatever ana is: a constructor's argument is expected to have the
     constructor's type. */
  | (
      Invalid(_) | EmptyHole | MultiHole(_) | Wild | Atom(_) | Constructor(_) |
      Var(_) |
      LabelLit(_) |
      Qualified(_) |
      TypeParams(_) |
      Ap(_),
      _,
    ) =>
    switch (info(p)) {
    | Some({ syn_ty, _ }) =>
      /* Keep a written ? when an equal internal one would omit the cast. */
      let ty = fixed_typ(ctx, ana, syn_ty);
      Typ.fast_equal(ty, ana) ? ana : ty;
    | None => ana
    }
  };
};

/* An expression's elab syn type refined by what its parent expects. */
let refined_by_ana = (info: Info.exp): Typ.t =>
  fixed_typ(info.ctx, info.ana, info.elab_syn_ty);

/* The syn type of several things written together (list elements, branches):
   their meet. If they have none, the type they were settled to, `settled`:
   where they disagree, the disagreement is marked on whichever of them
   failed, or on the whole where they could not be settled, so it is not
   what this node's syn type should report. */
let meet_syn_types = (ctx: Ctx.t, ~settled: Typ.t, tys: list(Typ.t)): Typ.t =>
  Typ.meet_all(~empty=Unknown(Internal) |> Typ.temp, ctx, tys)
  |> Option.value(~default=settled);

/* Set both of `e`'s syn types, `syn_ty` and `elab_syn_ty`, to `new_syn_ty`. */
let patch_syn_tys_exp = (m: Map.t, e: Exp.t, new_syn_ty: Typ.t): Map.t =>
  switch (Map.lookup(Exp.rep_id(e), m)) {
  | Some(Info.InfoExp(info)) =>
    Map.add_info(
      Exp.info_ids(info.user_term),
      InfoExp({
        ...info,
        elab_syn_ty: new_syn_ty,
        syn_ty: new_syn_ty,
      }),
      m,
    )
  | _ => m
  };

/* Whether a list whose elements do not meet, so that it synthesizes
   `syn_no_meet`, is marked for it. In synthesis it is: nothing else gives
   its elements a type. Against an expectation its elements were each checked
   against the element type, so they can only fail to meet where the
   expectation is not a list, and the mark says the list does not fit. */
let should_emit_nomeet_mark =
    (ctx: Ctx.t, ana: Typ.t, syn_no_meet: Typ.t): bool => {
  Typ.is_syn_switch(ana) || Option.is_none(Typ.meet(ctx, ana, syn_no_meet));
};

/* The check of a tuple pattern leaves each unlabelled variable's
   label open so that it can take the definition's. In messages show
   the labels the definition gave those entries, if any. A written
   label, even a hole, stays as it is. */
let expected_in_message = {
  let unknown = Unknown(Internal) |> Typ.temp;
  let implicit = (entry: TupleEntry.t(Typ.t)) =>
    switch (entry) {
    | Labeled(_, { term: EmptyHole, _ } as l, _) =>
      Id.is_implicit(Label.rep_id(l))
    | _ => false
    };
  let has_implicit =
    Typ.somewhere(ty =>
      switch (ty.term) {
      | Prod(ts) => List.exists(ts, ~f=implicit)
      | _ => false
      }
    );
  let rec show = (ana: Typ.t, syn: Typ.t): Typ.t =>
    switch (ana.term) {
    | Prod(ts) when has_implicit(ana) =>
      let actual =
        switch (Typ.strip_wrappers(syn).term) {
        | Prod(es) when List.length(es) == List.length(ts) => es
        | _ => List.map(ts, ~f=_ => Grammar.Unlabeled(unknown))
        };
      let entries =
        List.map2_exn(
          ts,
          actual,
          ~f=(t, e) => {
            let ty = show(TupleEntry.value(t), TupleEntry.value(e));
            TupleEntry.map(_ => ty, implicit(t) ? e : t);
          },
        );
      {
        ...ana,
        term: Prod(entries),
      };
    | List(t) when has_implicit(ana) =>
      let elem =
        switch (Typ.strip_wrappers(syn).term) {
        | List(elem) => elem
        | _ => unknown
        };
      {
        ...ana,
        term: List(show(t, elem)),
      };
    | _ => ana
    };
  show;
};

let syn_ana_ok_common =
    (~met: option(Typ.t), ana: Typ.t, syn_ty: Typ.t): Message.ok_common =>
  if (Typ.is_syn_switch(ana)) {
    Message.Syn(syn_ty);
  } else {
    let ana = expected_in_message(ana, syn_ty);
    switch (met) {
    | None =>
      Message.Ana(
        Message.Inconsistent({
          ana,
          syn: syn_ty,
        }),
      )
    | Some(meet) =>
      Message.Ana(
        Message.Consistent({
          ana,
          syn: syn_ty,
          meet,
        }),
      )
    };
  };

let expectation_mismatch_mark =
    (~written_size=?, ~met: option(Typ.t), ana: Typ.t, elab_syn_ty: Typ.t)
    : option(Mark.t) =>
  switch (met) {
  | Some(_) => None
  | None =>
    Some(
      Mark.ExpectationMismatch({
        ana: expected_in_message(ana, elab_syn_ty),
        syn: elab_syn_ty,
        written_size,
      }),
    )
  };

/* Lightweight pat update: prepend a mark and update dependent fields. */
let prepend_pat_mark =
    (
      info: Info.pat,
      mark: Mark.t,
      ~warnings: list(Warning.list_item)=info.warnings,
      (),
    )
    : Info.pat => {
  let marks = [mark, ...info.marks];
  let warning_acc =
    warnings
    @ (
      switch (info.user_term.term) {
      | Var(name) => Warning.var_is_unused(info.co_ctx, name)
      | _ => []
      }
    );
  let constraint_ =
    switch (info.constraint_) {
    | Coverage.Constraint.Hole(_) => info.constraint_
    | _ => Coverage.Constraint.Hole(Some(info.constraint_))
    };
  {
    ...info,
    marks,
    message: Message.Pat(Message.Default),
    warnings: warning_acc,
    constraint_,
  };
};

/* `ty`, a type of `ctx`, as elaboration embeds it in a term: in a cast or
   an ascription, on a function or a constructor, as a type argument.

   INVARIANT: a type embedded in an elaborated term means the same in the
   empty context. Evaluation reads types there, so a type name it meets is
   one it can never resolve, and a cast to it is stuck. So every name of an
   alias is resolved here, the predefined ones (`Option`, `JSON`) too, which
   evaluation does not know either. The names left are the type variables of
   the `typfun`s around the term, for which evaluation substitutes, and
   those the type binds itself.

   Every rule that puts a type into an elaborated term does it through this
   function. The types statics records beside the term (`elab_syn_ty`) are
   read in `ctx` and keep their names.

   Every cast and every list holds its whole type, so a type embedded many
   times, a large sum say, is one object at all of them. What goes through an
   elaboration then takes it once (TypWalk). */
let embedded_typ = (ctx, ty) =>
  Typ.normal_form(~forms=Typ.normal_forms_in(ctx), ctx, ty)
  |> Typ.erase_hidden(ctx);

/* Whether [holds] is true of [ty], or of what a name in it stands for. */
let holds_of_definitions =
    (ctx: Ctx.t, ~holds: Typ.t => bool, ty: Typ.t): bool => {
  let seen = ref([]);
  let rec go = ty =>
    holds(ty)
    || List.exists(Typ.free_vars(ty), ~f=x =>
         !List.mem(seen^, x, ~equal=TyVar.equal)
         && {
           seen := [x, ...seen^];
           switch (Ctx.lookup_tvar(ctx, x), Ctx.lookup_var_named(ctx, x)) {
           | (Some(Singleton(def)), _) => go(def)
           | (_, Some({ typ, _ })) => go(typ)
           | (Some(Abstract | Called(_)) | None, None) => false
           };
         }
       );
  go(ty);
};

/* A cast acts on results in order and on arguments in reverse.
   Count nested modules separately for each direction of travel, so
   an argument inside an argument counts as a result again. */
let module_depth = {
  /* VALID for good: only the type and direction matter. */
  let results = ObjectTable.create();
  let arguments = ObjectTable.create();
  let rec go = (~argument, ty: Typ.t) =>
    ObjectTable.find_or_add(
      argument ? arguments : results,
      ty,
      () => {
        let deepest = tys =>
          List.fold(tys, ~init=0, ~f=(n, t) => max(n, go(~argument, t)));
        switch (ty.term) {
        | Sig(s) =>
          (argument || Typ.is_any_module(ty) ? 0 : 1)
          + deepest(
              List.filter_map(Typ.sig_members(s), ~f=(m: Sig.member) =>
                switch (m) {
                | Val(_, ty) => Some(ty)
                | TypeAbstract(_)
                | TypeManifest(_) => None
                }
              ),
            )
        | Arrow(param, body) =>
          max(go(~argument=!argument, param), go(~argument, body))
        | _ => deepest(TypWalk.parts(ty))
        };
      },
    );
  (~argument=false, ty) => go(~argument, ty);
};

/* A cast guarding a member must not drop a hole in the surrounding
   module. Its own signature need not mention that hole. */
let keeping_items = items =>
  List.exists(items, ~f=Sig.is_whole_hole)
    ? items : items @ [Sig.temp(EmptyHole)];

/* [ty] with `{ ? }` for each module that is in [level] others, or in fewer if none
   is in it. Those around it are signatures of their members, of which nothing else
   is said, with a hole item, so that a cast to this type leaves their items. */
let without_modules = () => {
  let results = Typ.visits_by_depth();
  let arguments = Typ.visits_by_depth();
  let rec go = (~argument, ~level, ty) =>
    TypWalk.visit((argument ? arguments : results)(level), ty, () =>
      if (module_depth(~argument, ty) == 0) {
        ty;
      } else {
        switch (Typ.term_of(ty)) {
        | Arrow(param, body) =>
          Arrow(
            go(~argument=!argument, ~level, param),
            go(~argument, ~level, body),
          )
          |> Typ.temp
        | Sig(s) when !argument =>
          level == 0 || module_depth(ty) == 1
            ? Typ.any_module
            : {
              let items =
                List.map(Typ.resolved_items(s), ~f=item =>
                  Sig.map_typ(
                    ty =>
                      !Sig.declares_type(item) && module_depth(ty) > 0
                        ? go(~argument, ~level=level - 1, ty)
                        : Unknown(Internal) |> Typ.temp,
                    item,
                  )
                );
              Sig(Closed(ClosedSig.of_items(keeping_items(items))))
              |> Typ.temp;
            }
        | Sig(s) =>
          /* A module coming out of ? can have functions whose own
             arguments need guards. Only values cross the boundary.
             In particular an equation T = S -> Int must not become
             T = { ? } -> Int in the intervening signature. */
          let guarded =
            Sig.map_values(Typ.resolved_items(s), ~f=(_, ty) =>
              Some(go(~argument, ~level, ty))
            );
          Typ.temp(Sig(Closed(ClosedSig.of_items(guarded))));
        | _ => TypWalk.map_parts(go(~argument, ~level), ty)
        };
      }
    );
  go;
};

/* The types a value of type [ty] passes through on the way to [ana],
   in order. A module going through an unknown gets a guard at `{ ? }`.
   Protect modules inside it first, as that guard says nothing of them.
   The same casts apply at an expression and at a pattern boundary. */
let guards_at_unknown = (ctx: Ctx.t, ~ana: Typ.t, ty: Typ.t): list(Typ.t) => {
  /* No boundary between identical types. Synthesis also asks for
     arrows and polymorphic types made solely of synthesis holes,
     none of which casts a value. Decide these before looking up any
     names, since this is asked at every expression. */
  switch (ty.term) {
  | Atom(_)
  | Label(_)
  | Deferral
  | Unknown(SynSwitch) => []
  | _ when phys_equal(ana, ty) || Typ.is_syn_plus(ana) => []
  | _
      when
        !(
          holds_of_definitions(ctx, ~holds=Typ.knows_a_module, ty)
          && holds_of_definitions(ctx, ~holds=Typ.has_unknown, ana)
        )
        && !(
             holds_of_definitions(ctx, ~holds=Typ.knows_a_module, ana)
             && holds_of_definitions(ctx, ~holds=Typ.has_unknown, ty)
           ) =>
    []
  | _ =>
    let ana = Typ.normalize(ctx, ana);
    let ty = Typ.normalize(ctx, ty);
    let depth = max(module_depth(ty), module_depth(~argument=true, ana));
    let reverse = level => depth - level - 1;
    let under = (names, (outward, inward)) => (
      TypWalk.under(names, outward),
      TypWalk.under(names, inward),
    );
    let without_modules = without_modules();
    let unknown: Typ.t = Unknown(Internal) |> Typ.temp;
    /* Both normalized. None if it stays as it is. [visits]: those of this level. */
    let rec go = (~visits, ~level, ~ana, ty) =>
      TypWalk.visit_pair(fst(visits), ty, ana, () =>
        module_depth(ty) > 0 || module_depth(~argument=true, ana) > 0
          ? within(~visits, ~level, ~ana, ty) : None
      )
    and within = (~visits, ~level, ~ana, ty) => {
      let go_with = (~visits) => go(~visits, ~level);
      let param =
        go(~visits=(snd(visits), fst(visits)), ~level=reverse(level));
      let go = go(~visits, ~level);
      switch (
        Typ.term_of(Typ.strip_wrappers(ty)),
        Typ.term_of(Typ.strip_wrappers(ana)),
      ) {
      | (Unknown(SynSwitch), _)
      | (_, Unknown(SynSwitch)) => None
      | (_, Unknown(_)) =>
        Some(without_modules(~argument=false, ~level, ty))
      | (Unknown(_), _) =>
        Some(without_modules(~argument=true, ~level=reverse(level), ana))
      | (Arrow(input, ty), Arrow(expected, ana)) =>
        /* An argument goes from the caller's expected parameter type
           to the function's own. It sees the innermost cast last. */
        switch (param(~ana=input, expected), go(~ana, ty)) {
        | (None, None) => None
        | (arg, result) =>
          Some(
            Arrow(
              Option.value(arg, ~default=input),
              Option.value(result, ~default=ty),
            )
            |> Typ.temp,
          )
        }
      | (List(ty), List(ana)) =>
        go(~ana, ty) |> Option.map(~f=ty => List(ty) |> Typ.temp)
      | (Prod(tys), Prod(anas)) when List.length(tys) == List.length(anas) =>
        /* A cast can put named entries in another order. Pair them as it
           does, keeping the guard in the order of the operand. */
        let* anas =
          switch (
            TupleEntry.line_up_all(
              List.map(tys, ~f=Typ.label_claim),
              List.map(anas, ~f=Typ.label_claim),
            )
          ) {
          | Fit(_) => Some(anas)
          | MayFit(_) => None
          | Misfit =>
            TupleEntry.in_order_of_names(
              ~place=Typ.label_claim,
              ~entry=Typ.label_claim,
              tys,
              anas,
            )
          };
        let changed =
          List.map2_exn(tys, anas, ~f=(entry, ana) =>
            go(~ana=TupleEntry.value(ana), TupleEntry.value(entry))
          );
        List.exists(changed, ~f=Option.is_some)
          ? Some(
              Prod(
                TupleEntry.close_types_as(
                  tys,
                  List.map2_exn(tys, changed, ~f=(entry, ty) =>
                    Option.value_map(ty, ~default=entry, ~f=ty =>
                      TupleEntry.map(_ => ty, entry)
                    )
                  ),
                ),
              )
              |> Typ.temp,
            )
          : None;
      | (Sig(s), Sig(ana)) =>
        let anas = Typ.sig_members(~ctx, ana);
        let holes = Sig.holes(Sig.items(ana));
        let items = Typ.resolved_items(~ctx, s);
        let changed =
          Sig.map_values(items, ~f=(x, ty) =>
            switch (Sig.find_value(anas, x)) {
            | Some(ana) => go(~ana, ty)
            | None => holes.values ? go(~ana=unknown, ty) : None
            }
          );
        List.equal(phys_equal, items, changed)
          ? None
          : {
            let items =
              holes.values || holes.types ? keeping_items(changed) : changed;
            Some(Sig(Closed(ClosedSig.of_items(items))) |> Typ.temp);
          };
      /* Look into the definition once. A recursive occurrence stays a
         variable, so even two recursive types cannot start a cycle. */
      | (Rec(tp, body), _) =>
        go_with(~visits=under(TPat.tyvars_of(tp), visits), ~ana, body)
        |> Option.map(~f=body => Rec(tp, body) |> Typ.temp)
      | (_, Rec(tp, body)) =>
        /* This guard has the shape of the source, so it doesn't
           bind the target's recursive name. Close any part taken
           from the target after the finite walk. */
        go_with(~visits=under(TPat.tyvars_of(tp), visits), ~ana=body, ty)
        |> Option.map(~f=Typ.subst(ana, tp))
      | (Poly(tp, ty), Poly(tp', ana)) =>
        switch (Typ.shared_binders(ctx, tp, ty, tp', ana)) {
        | Some((tp, ty, ana)) =>
          go_with(~visits=under(TPat.tyvars_of(tp), visits), ~ana, ty)
          |> Option.map(~f=ty => Poly(tp, ty) |> Typ.temp)
        | None => None
        }
      | (Sum(sm), Sum(ana_sm)) =>
        let ana_has_hole = ConstructorMap.has_bad_entry(ana_sm);
        let changed =
          List.map(
            sm,
            ~f=
              fun
              | ConstructorMap.Variant(c, ann, Some(ty)) => {
                  let ana_ty =
                    switch (ConstructorMap.get_entry(c, ana_sm)) {
                    | Some(Some(ana_ty)) => Some(ana_ty)
                    | Some(None) => None
                    | None => ana_has_hole ? Some(unknown) : None
                    };
                  let ty' = Option.bind(ana_ty, ~f=ana => go(~ana, ty));
                  (
                    Option.is_some(ty'),
                    ConstructorMap.Variant(
                      c,
                      ann,
                      Some(Option.value(ty', ~default=ty)),
                    ),
                  );
                }
              | ConstructorMap.Variant(_, _, None) as v => (false, v)
              | ConstructorMap.BadEntry(ty) as entry =>
                switch (ana_has_hole ? go(~ana=unknown, ty) : None) {
                | Some(ty') => (true, ConstructorMap.BadEntry(ty'))
                | None => (false, entry)
                },
          );
        List.exists(changed, ~f=fst)
          ? Some(Sum(List.map(changed, ~f=snd)) |> Typ.temp) : None;
      /* Two types of any other forms do not show that a module goes where [ana] has
         a `?`, and a module that does not must not wait. This includes
         tuples whose entries are not lined up yet. */
      | _ => None
      };
    };
    List.range(0, depth)
    |> List.rev
    |> List.filter_map(~f=level =>
         go(~visits=(TypWalk.visits(), TypWalk.visits()), ~level, ~ana, ty)
       );
  };
};

/* Expression casts run from the inside out. Keep the guard distinct
   from an inserted ascription, which a written `: ?` does not repeat. */
let at_unknown =
    (ctx: Ctx.t, ~ana: Typ.t, d: Exp.t, ty: Typ.t): option((Typ.t, Exp.t)) => {
  guards_at_unknown(ctx, ~ana, ty)
  |> List.fold(
       ~init=None,
       ~f=(cast, ty) => {
         let d = Option.value_map(cast, ~default=d, ~f=snd);
         Some((
           ty,
           IdTagged.derived(
             ~salt="went-through-unknown",
             Exp.rep_id(d),
             Asc(d, embedded_typ(ctx, ty) |> Typ.all_ids_temp): Exp.term,
           ),
         ));
       },
     );
};

/* Casts to `ty`: `d`, of type `t`, cast to it unless the two are equal up to
   aliases. The cast's id derives from `d`'s, so that results are reused after an
   edit.

   Expanding `ty` (embedded_typ) can cost far more than the cast, so it is done
   once, for the first part that needs it: a rule that casts several parts to one
   type applies this to the type once and the result to each part. */
let cast_unless_equal = (ctx: Ctx.t, ty: Typ.t): ((Exp.t, Typ.t) => Exp.t) => {
  let expanded = lazy(embedded_typ(ctx, ty) |> Typ.all_ids_temp);
  (d, t) =>
    if (Typ.equal_up_to_aliases(ctx, ty, t)) {
      d;
    } else {
      /* A failed meet can introduce `?` after the parts have been
         checked, also inside the type of a list or a tuple. */
      let operand =
        at_unknown(ctx, ~ana=ty, d, t)
        |> Option.value_map(~default=d, ~f=snd);
      IdTagged.elab_ascription(
        d,
        Asc(operand, Lazy.force(expanded)): Exp.term,
      );
    };
};

/* Casts to `ty` if there is one, except to the internal `?`. Applied to parts
   as cast_unless_equal is. */
let ascribe = (ctx: Ctx.t, ty: option(Typ.t)): ((Exp.t, Typ.t) => Exp.t) =>
  switch (ty) {
  | Some({ term: Unknown(Internal), _ })
  | None => ((d, _) => d)
  | Some(ty) => cast_unless_equal(ctx, ty)
  };

/* Casts to `ty` as ascribe does, for what is passed on: `d`, of type `t`, unless
   `fits(t, ty)`. Of a tuple that is written out only the entries that do not fit
   are cast, if the whole then fits: evaluation would cast each of them, and a
   function that is cast for nothing casts its argument and its result at every
   call. Applied to the type once and the result to each part.

   What is passed on differs in `fits` alone: see the two below. */
let rec ascribe_parts =
        (~fits: (Typ.t, Typ.t) => bool, ctx: Ctx.t, ty: Typ.t)
        : ((Exp.t, Typ.t) => Exp.t) => {
  let whole = ascribe(ctx, Some(ty));
  let entries = ty =>
    switch (Typ.tuple_type(MatchedTyp.head(ctx, ty))) {
    | Entries(tys) => Some(tys)
    | MayBeTuple
    | NoTuple => None
    };
  let of_entries =
    lazy(
      Option.map(entries(ty), ~f=tys =>
        (
          tys,
          List.map(tys, ~f=ty =>
            ascribe_parts(~fits, ctx, TupleEntry.value(ty))
          ),
        )
      )
    );
  let rec cast = (d, t) =>
    if (fits(t, ty)) {
      d;
    } else {
      let (term, rewrap) = Exp.unwrap(d);
      switch (term) {
      | Parens(d) => Parens(cast(d, t)) |> rewrap
      | Projector(data, d) => Projector(data, cast(d, t)) |> rewrap
      | Tuple(es) =>
        switch (entries(t), Lazy.force(of_entries)) {
        | (Some(ts), Some((tys, casts)))
            when
              List.length(es) == List.length(ts)
              && List.length(ts) == List.length(tys)
              && fits(
                   Prod(
                     List.map2_exn(ts, tys, ~f=(t, ty) =>
                       TupleEntry.map(_ => TupleEntry.value(ty), t)
                     ),
                   )
                   |> Typ.temp,
                   ty,
                 ) =>
          let ts = List.map(ts, ~f=TupleEntry.value);
          Tuple(
            List.map2_exn(
              es, List.zip_exn(ts, casts), ~f=(entry, (t, cast)) =>
              TupleEntry.map(cast(_, t), entry)
            ),
          )
          |> rewrap;
        /* Other labels, or an order, that only a cast gives it */
        | (Some(_) | None, Some(_) | None) => whole(d, t)
        }
      /* Nothing else that is written out has entries. */
      | _ => whole(d, t)
      };
    };
  cast;
};

/* For the argument of a function that takes a `ty`: what says as much as that,
   or more, fits, as the callee takes it for of its parameter's type. */
let ascribe_argument = (ctx: Ctx.t, ty: Typ.t): ((Exp.t, Typ.t) => Exp.t) => {
  let cast = ascribe_parts(~fits=Typ.is_more_precise(ctx), ctx, ty);
  /* A parameter without a type is `?` to the callee. */
  let ana = Typ.synswitch_to_internal(ty);
  (d, t) => {
    let (t, d) =
      at_unknown(ctx, ~ana, d, t) |> Option.value(~default=(t, d));
    cast(d, t);
  };
};

/* `cast` applied to `d`, of type `t`: the argument of a function, or an element
   of a list. `cast` can put its casts inside a tuple or parentheses, so in
   several places. in_program follows one, so this records them itself. */
let cast_in_program =
    (cast: (Exp.t, Typ.t) => Exp.t, d: Exp.t, t: Typ.t, m: Map.t)
    : (Exp.t, Map.t) => {
  let casted = cast(d, t);
  let m =
    switch (casted.term) {
    /* ascribe_parts can change these from within. A cast around the
       whole leaves the program at every existing id alone. */
    | Parens(_)
    | Projector(_)
    | Tuple(_) when !phys_equal(casted, d) =>
      record_paths(~cast_parts=true, ~around=[], Exp.value_path(casted), m)
    | _ => m
    };
  (casted, m);
};

/* A deferred application passes the supplied arguments on just as
   an ordinary application does. Cast them now, leaving its slots open. */
let cast_arguments = (ctx, ty_ins, infos, elabs, m) => {
  let (m, elabs) =
    List.fold_map(
      List.zip_exn(elabs, List.zip_exn(infos, ty_ins)),
      ~init=m,
      ~f=(m, (elab, (arg: Info.exp, ty_in))) => {
        let (elab, m) =
          Exp.is_deferral(arg.user_term)
            ? (elab, m)
            : cast_in_program(
                ascribe_argument(ctx, ty_in),
                elab,
                arg.elab_syn_ty,
                m,
              );
        (m, elab);
      },
    );
  (elabs, m);
};

/* For what goes into a list of `ty`, or into a constructor that takes a `ty`:
   only what is of that very type fits, as a list says of its elements what they
   are, and a constructor of its argument. */
let ascribe_element = (ctx: Ctx.t): ((Typ.t, Exp.t, Typ.t) => Exp.t) =>
  ascribe_parts(~fits=Typ.equal_up_to_aliases(ctx), ctx);

/* For the argument of the elaborated `fn`, which takes a `ty`. A constructor
   keeps it, and is taken at its word for what it is of (Grammar's Constructor);
   any other function casts its parameter. */
let ascribe_argument_of =
    (ctx: Ctx.t, ~fn: Exp.t): ((Typ.t, Exp.t, Typ.t) => Exp.t) =>
  Option.is_some(DHExp.constructor_type(fn))
    ? ascribe_element(ctx) : ascribe_argument(ctx);

/* An elaborated constructor that takes an argument, or a type, cast to its own
   type; any other term as it is. A constructor holds its argument as it is. So
   one that is not applied where it stands, where statics casts the argument, is
   under a cast to its own type, which evaluation never drops: whatever other
   cast it comes to, the argument is cast to what it takes
   (Ascriptions.cast_function). It is not one that `ascribe` inserted. */
let ascribe_constructor = (d: Exp.t): Exp.t =>
  switch (DHExp.constructor_type(d)) {
  | Some({ term: Arrow(_) | Poly(_), _ } as ty) =>
    IdTagged.derived(
      ~salt="constructor-type",
      Exp.rep_id(d),
      Asc(d, ty): Exp.term,
    )
  | Some(_)
  | None => d
  };

/* A pattern `p` whose value is first cast to [ty]. */
let ascribe_pat = (ctx: Ctx.t, p: Pat.t, ty: Typ.t): Pat.t =>
  IdTagged.elab_ascription(
    p,
    Asc(p, embedded_typ(ctx, ty) |> Typ.all_ids_temp): Pat.term,
  );

/* Matching casts the value at the outermost pattern first. */
let guard_pattern = (ctx: Ctx.t, ~ana: Typ.t, p: Pat.t, ty: Typ.t): Pat.t =>
  List.fold_right(guards_at_unknown(ctx, ~ana, ty), ~init=p, ~f=(guard, p) =>
    ascribe_pat(ctx, p, guard)
  );

/* Whether each variable of the elaborated `p` is bound to a value cast to `ty`,
   or to its part of it, whatever `p` is matched on. */
let rec casts_to = (ctx: Ctx.t, p: Pat.t, ty: Typ.t): bool =>
  switch (p.term, Typ.term_of(Typ.weak_head_normalize(ctx, ty))) {
  | (_, Unknown(_)) => true
  | (Asc(_, t), _) => Typ.equal_up_to_aliases(ctx, t, ty)
  | (Parens(p) | Projector(_, p), _) => casts_to(ctx, p, ty)
  | (Tuple(ps), Prod(tys)) when List.length(ps) == List.length(tys) =>
    List.for_all2_exn(ps, tys, ~f=(p, ty) =>
      casts_to(ctx, TupleEntry.value(p), TupleEntry.value(ty))
    )
  | (Ap(fn, p), _) when !List.is_empty(Pat.bindings(p)) =>
    let payload = {
      let* ctr = Pat.ctr_name(fn);
      let* ctrs = Typ.get_sum_constructors(ctx, ty);
      Option.join(ConstructorMap.get_entry(ctr, ctrs));
    };
    Option.exists(payload, ~f=casts_to(ctx, p));
  /* Any other pattern casts none of what it binds, if it binds something. */
  | _ => List.is_empty(Pat.bindings(p))
  };

/* `p`, the parameter of a function that says it takes a `ty`. Its argument may
   be of any type that agrees with that, `?` among them. */
let cast_param = (ctx: Ctx.t, p: Pat.t, ty: Typ.t): Pat.t =>
  casts_to(ctx, p, ty) ? p : ascribe_pat(ctx, p, ty);

/* `p` for a value of type `ty`: without the types on it, or on the entries of
   its tuples, that the value has already. A cast to them would do nothing, but
   be done at every recursive call. */
let rec without_idle_types = (ctx: Ctx.t, ty: Typ.t, p: Pat.t): Pat.t => {
  let go = without_idle_types(ctx);
  let (term, rewrap) = Pat.unwrap(p);
  switch (term, MatchedTyp.head(ctx, ty).term) {
  | (Asc(p, written), _) =>
    let p = go(written, p);
    Typ.equal_up_to_aliases(ctx, written, ty)
      ? p : Asc(p, written) |> rewrap;
  | (Parens(p), _) => Parens(go(ty, p)) |> rewrap
  | (Projector(data, p), _) => Projector(data, go(ty, p)) |> rewrap
  | (Tuple(ps), Prod(tys)) when List.length(ps) == List.length(tys) =>
    Tuple(
      List.map2_exn(ps, tys, ~f=(p, ty)
        /* The entry in this position supplies no type to a name whose
           label it cannot have. Keep the name's own annotation then. */
        =>
          TupleEntry.may_line_up(
            TupleEntry.term_claim(p),
            Typ.label_claim(ty),
          )
            ? TupleEntry.map(go(TupleEntry.value(ty)), p) : p
        ),
    )
    |> rewrap
  /* A type on a part of anything else stays there. It is always right to leave
     one: its cast does nothing, and only costs time. */
  | _ => p
  };
};

/* The element type of a list as its term has it, or None where the user wrote
   the list and statics settles it. A list that a step gave may stand under a
   binder of the same name as one in the type (Typ.resolve_vars). */
let settled_elem_typ = (ctx: Ctx.t, elem_ty: Typ.t): option(Typ.t) =>
  Typ.is_syn_switch(elem_ty) ? None : Some(Typ.resolve_vars(ctx, elem_ty));

/* That type, if the parts of the list, whose elements are of `tys`, agree with
   it. They need not agree with each other then: `[1, "a"]` is a list of `?` once
   both are cast to it. */
let carried_elem_typ =
    (ctx: Ctx.t, elem_ty: Typ.t, tys: list(Typ.t)): option(Typ.t) =>
  settled_elem_typ(ctx, elem_ty)
  |> Option.filter(~f=ty => List.for_all(tys, ~f=Typ.is_consistent(ctx, ty)));

/* Cast a branch `d`, of type `t`, to the type the branches meet at, `met`,
   so the value has it whichever branch runs. Where they do not meet, as
   `marks` (the marks for their meet) say, `met` is `?` and each branch is
   cast to it all the same: the elaboration is then well-typed, with the
   disagreement at the mark. */
let ascribe_branch =
    (ctx: Ctx.t, ~marks: list(Mark.t), ~met: Typ.t)
    : ((Exp.t, Typ.t) => Exp.t) =>
  List.is_empty(marks)
    ? ascribe(ctx, Some(met)) : cast_unless_equal(ctx, met);

/* `d`, or the outermost of the casts around it, which come first */
let with_casts = (d: Exp.t, casts: list(Exp.t)): Exp.t =>
  List.hd(casts) |> Option.value(~default=d);

/* The casts around `d` with those that `ascribe` puts around them, if any */
let add_cast =
    (ascribe: Exp.t => Exp.t, d: Exp.t, casts: list(Exp.t)): list(Exp.t) => {
  let before = with_casts(d, casts);
  let rec added = (after: Exp.t) =>
    phys_equal(after, before)
      ? []
      : [
        after,
        ...switch (after.term) {
           | Asc(inner, _) => added(inner)
           /* `ascribe` changed the expression itself. */
           | _ => []
           },
      ];
  added(ascribe(before)) @ casts;
};

/* `fix (p : whole) -> def`, for a recursive `let` and for a `fix`. The names get
   the types that p writes, as in a `let` of p that binds the fixpoint, and the
   whole is of type `whole`. */
let fixpoint =
    (ctx: Ctx.t, ~whole: Typ.t, p: Pat.t, def: Exp.t, def_ty: Typ.t, env)
    : Exp.term => {
  let p =
    switch (Pat.unwrap(p)) {
    | (Asc(inner, written), rewrap)
        when Typ.equal_up_to_aliases(ctx, written, whole) =>
      Asc(without_idle_types(ctx, written, inner), written) |> rewrap
    /* Whatever else the pattern is, `whole` is not on it, so it is put there.
       Only where there is no type at all is none needed. */
    | _ =>
      Typ.is_syn_switch(whole) && !has_written_type(p)
        ? p : ascribe_pat(ctx, without_idle_types(ctx, whole, p), whole)
    };
  FixF(p, ascribe(ctx, Some(whole), def, def_ty), env);
};

/* What `d` wraps, if `d` is an ascription that `ascribe` inserted. */
let inserted_ascription = (d: Exp.t): option(Exp.t) =>
  switch (d.term) {
  | Asc(inner, _) when IdTagged.is_elab_ascription(d, inner) => Some(inner)
  | _ => None
  };

/* An elaborated pattern with only the ascriptions the program writes. */
let without_inserted_casts = (pat: Pat.t): Pat.t => {
  let rec strip = (continue, p: Pat.t) =>
    switch (p.term) {
    | Asc(inner, _) when IdTagged.is_elab_ascription(p, inner) =>
      strip(continue, inner)
    | _ => continue(p)
    };
  Pat.map_term(~f_pat=strip, pat);
};

/* `d` without the ascription `ascribe` inserted on it, looking through
   parentheses and projectors for it. */
let rec without_inserted_ascription = (d: Exp.t): Exp.t =>
  switch (inserted_ascription(d)) {
  | Some(inner) => inner
  | None =>
    let (term, rewrap) = Exp.unwrap(d);
    switch (term) {
    | Parens(inner) => Parens(without_inserted_ascription(inner)) |> rewrap
    | Projector(data, inner) =>
      Projector(data, without_inserted_ascription(inner)) |> rewrap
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
    | Let(_)
    | Theorem(_)
    | Forall(_)
    | FixF(_)
    | TyAlias(_)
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
    | Module(_)
    | ModuleExp(_) => d
    };
  };

/* Fold patterns with expected modes using the provided analyzer callback. */
let fold_patterns_with_modes =
    (
      ~analyze:
         (~ctx: Ctx.t, ~ana: Typ.t, Pat.t, Map.t) => (Info.pat, Pat.t, Map.t),
      ~ctx: Ctx.t,
      ps: list(Pat.t),
      modes,
      m,
    ) =>
  List.fold2_exn(
    ~f=
      ((ctx, tys, cons, m, infos, elabs), p, ana) =>
        analyze(~ctx, ~ana, p, m)
        |> (
          ((info, elab, m)) => (
            info.ctx,
            tys @ [info.ty],
            cons @ [info.constraint_],
            m,
            infos @ [info],
            elabs @ [elab],
          )
        ),
    ~init=(ctx, [], [], m, [], []),
    ps,
    modes,
  );

/* Whether a module's members that the expected signature does not list are left
   out ([ModuleHelpers.narrowed]). */
type leaves_out =
  | Nothing
  | At_signature
  | If_written_out(Sig.holes);

module type ExpressionStatics = {
  let uexp_to_info_map:
    (
      ~ctx: Ctx.t,
      ~ana: Typ.t=?,
      ~is_in_filter: bool=?,
      ~ancestors: Info.ancestors=?,
      Exp.t,
      Map.t
    ) =>
    (Info.exp, Exp.t, Map.t);
  let add:
    (
      ~user_term: Exp.t=?,
      ~elab_term: Exp.t,
      ~casts: Exp.t => list(Exp.t)=?,
      ~elab_syn_ty: Typ.t,
      ~syn_ty: Typ.t=?,
      ~marks: list(Mark.t)=?,
      ~warnings: list(Warning.list_item)=?,
      ~ctx: Ctx.t=?,
      ~ana: Typ.t=?,
      ~ancestors: Info.ancestors=?,
      ~co_ctx: CoCtx.t,
      ~probe_targets: SubexpProbeTargets.t=?,
      ~message: Message.t=?,
      ~label_inference: option(Info.label_inference(Info.exp))=?, // TODO[Matt]: combine with message
      ~inferred_label: option(string)=?,
      ~cls: Cls.t=?,
      ~mark_mismatch: bool=?,
      ~refined_by_ana: bool=?,
      ~written_size: int=?,
      ~leaves_out: leaves_out=?,
      Map.t
    ) =>
    (Info.exp, Exp.t, Map.t);
};
