open Language;
open Poly;

/* How what a reader of statics gets from one info differs from what it gets
   from another for the same id: everything that is shown of an info or that
   can be jumped to from it. This one comparison is what is meant wherever the
   tests say that kept statics are those computed from nothing, and what
   decides about keeping them (Ctx.entry_equal) has to be as fine. Each record
   is taken apart whole, so that a new field has to be placed here.

   Left out, and why:
   - Ids that a check mints, new in each: a recursive type's binder, the labels
     filled into a tuple. Where a place is compared, one that is not the
     program's counts as none.
   - The ids of the nodes inside a type. A reader gets to one only as the place
     a name is declared, and those places are compared.
   - Which words of an unfinished form were typed (IdTagged's incomplete), in
     a type as in an elaboration. A hollow item's elaboration does not record
     them. An evaluation is only reused less for it.
   - ctx, of which an item's infos keep what it did not read until they are
     looked at (DefStatics.refresh): ctx_differs, on the refreshed infos.
   - The recorded ancestors, which end at an item's root:
     DefStaticsCheck.place_differs has all of them.
   - A pattern's constraint_ and its elaboration, which only the check of the
     form around it reads, in the same item.
   - Which use of a name a co-context has first.
   - Probe targets that the whole program's statics lack: one more evaluates
     more again, and shows nothing else. */

type part =
  | Types
  | Marks
  | Warnings
  /* free names, and names in scope */
  | Context
  | Elaboration
  | Probes
  /* what the info is, and where a name in it is declared */
  | Infos;

/* a term's words that comparison does not see: an unknown operator's or an
   invalid token's, a number as it was written */
let words = (any: Any.t): list(string) => {
  let acc = ref([]);
  let add = s => acc := [s, ...acc^];
  let node = (cont, t: IdTagged.t(_)) => {
    Option.iter(t.annotation.lexeme, ~f=add);
    cont(t);
  };
  let f_typ = (cont, ty: Typ.t) => {
    switch (ty.term) {
    | Unknown(Hole(Invalid(s))) => add(s)
    /* only a hole has a token that is no part of the type */
    | _ => ()
    };
    node(cont, ty);
  };
  ignore(
    Any.map_term(
      ~f_exp=node,
      ~f_pat=node,
      ~f_typ,
      ~f_tpat=node,
      ~f_rul=node,
      ~f_mod=node,
      ~f_sig=node,
      ~f_mpat=node,
      any,
    ),
  );
  acc^;
};

/* Typ.fast_equal and the same names: it takes the name of a signature's
   type member for a binder's, so `{ type T = Int }` for `{ type U = Int }`.
   Printed only where the ids of a recursive type's binder may differ */
let same_type = (a: Typ.t, b: Typ.t): bool =>
  phys_equal(a, b)
  || (
    Typ.equal(a, b)
    || Typ.fast_equal(a, b)
    && String.equal(Typ.pretty_print(a), Typ.pretty_print(b))
  )
  && List.equal(String.equal, words(Typ(a)), words(Typ(b)));

let same_elab: (Exp.t, Exp.t) => bool = {
  let up_to_holes =
    Equality.(
      equality({
        ...syntactic_settings,
        ignore_parens: true,
        ignore_projectors: true,
        ignore_unknown_provenance: true,
      })
    ).
      exp;
  (a, b) =>
    phys_equal(a, b)
    || (Exp.fast_equal(a, b) || up_to_holes(a, b))
    && List.equal(String.equal, words(Exp(a)), words(Exp(b)));
};

let print = Typ.pretty_print;
let types = tys => String.concat(~sep=", ", List.map(~f=print, tys));

let names = String.concat(~sep=",");
let not_found = ({ name, members }: Mark.member_not_found) =>
  names([name, ...members]);
let any = t => String.concat(~sep=" ", [Any.show(t), ...words(t)]);

/* a mark with the types and names it reports, which the inspector shows */
let rec mark = (m: Mark.t): string => {
  let detail =
    switch (m) {
    | ExpectationMismatch({ ana, syn, written_size }) =>
      types([ana, syn])
      ++ Option.value_map(written_size, ~default="", ~f=n =>
           " of " ++ string_of_int(n)
         )
    | InvalidUseMode({ bad_typ, inner_typ }) => types([bad_typ, inner_typ])
    | ModuleTypeMemberMismatch({ name, expected, actual }) =>
      name ++ " " ++ types([expected, actual])
    | TypWantModule({ name, typ })
    | IsLivelitName({ name, exp_t: typ })
    | DuplicateLabel(name, typ)
    | DuplicateVar(name, typ) => name ++ " " ++ print(typ)
    | TypDuplicateLabels(labels, typ) => names(labels) ++ " " ++ print(typ)
    | BadTrivAp(t)
    | BadLivelitModel(t)
    | BadTheorem(t)
    | TypWantProduct(t)
    | TypWantConstructorFoundType(t) => print(t)
    | Free(x)
    | ModuleMemberIsType(x)
    | TypFreeTypeVariable(x)
    | BadOperator(x)
    | BadToken(x)
    | UnexpectedLabelSort(x)
    | TypFreePathRoot(x)
    | TypAbstractMemberOfSignature(x)
    | TPatParamNotAtAliasHead(x)
    | FreeConstructor(x)
    | CtrPatMissingArg(x)
    | TypDuplicateConstructor(x) => x
    | TPatShadowsType(x, by) => x ++ " " ++ Mark.show_tpat_shadow_src(by)
    | TPatNotAVar(why) => Mark.show_tpat_var_err(why)
    | ModuleMissingMembers(xs) => names(xs)
    | LabelNotFound(l, ls)
    | InvalidLabel(l, ls) => names([l, ...ls])
    | ModuleMemberNotFound(missing) => not_found(missing)
    | ModuleTypeMemberNotFound(sort, missing) =>
      TypExpectation.module_member_to_string(sort)
      ++ " "
      ++ not_found(missing)
    | TypKindMismatch({ expected, actual }) =>
      TypKind.show(expected) ++ " / " ++ TypKind.show(actual)
    | TypParamApplyNonArrowKind(kind) => TypKind.show(kind)
    | TypParamApplyArityMismatch({ callee, callee_kind, expected, actual }) =>
      Printf.sprintf(
        "%s %s %d / %d",
        print(callee),
        TypKind.show(callee_kind),
        expected,
        actual,
      )
    | TypFunApplyArityMismatch({ expected, actual }) =>
      Printf.sprintf("%d / %d", expected, actual)
    | BuiltinError(ToLvsMissingLabelsOnTuple(ty) | PivotLabelIsNotString(ty)) =>
      print(ty)
    | BuiltinError(ProjectLabelsMissingLabels(ls) | MissingLabels(ls)) =>
      names(ls)
    | BuiltinError(
        (
          ArgumentMustBeTuple | ArgumentMustBeListOfTuples | AtLeast2Arguments |
          Exactly2Arguments
        ) as e,
      ) =>
      Mark.show_error_builtin(e)
    | IsBadPartialAp(e) => Mark.show_error_partial_ap(e)
    | InexhaustiveMatch(marks, example) =>
      String.concat(~sep=" ", [any(example), ...List.map(~f=mark, marks)])
    | SigDuplicateMember(m) => member(m)
    | BadLabel(t) => any(t)
    | TupleLabelError({
        malformed_labels,
        duplicate_labels,
        invalid_labels,
        typ,
      }) =>
      String.concat(
        ~sep=" ",
        [
          print(typ),
          names(duplicate_labels),
          names(invalid_labels),
          ...List.map(~f=any, malformed_labels),
        ],
      )
    | IsDeferral(where) => Exp.show_deferral_position(where)
    | CompareFun({ ty, found }) =>
      print(ty) ++ " " ++ Typ.show_fun_in(found)
    | NoMeet(what, sources) =>
      Mark.show_meet_type(what)
      ++ " "
      ++ types(List.map(~f=(s: Typ.source) => s.ty, sources))
    | DotOperatorRequiresTuple
    | TupleExtensionRequiresTuples
    | SigLetNotAName
    | ExplicitNonlabel
    | TypWantTypeFoundAp
    | TypWantLabel
    | TypWantConstructorFoundAp
    | TypParseFailure
    | Redundant
    | ExpectedConstructor
    | IsMulti => ""
    };
  Mark.Variants.to_name(m) ++ (detail == "" ? "" : "(" ++ detail ++ ")");
}
and member = (m: Sig.member): string =>
  switch (m) {
  | Val(x, ty) => "let " ++ x ++ " : " ++ print(ty)
  | TypeManifest(x, ty) => "type " ++ x ++ " = " ++ print(ty)
  | TypeAbstract(x, params) =>
    "type "
    ++ x
    ++ " of "
    ++ names(
         List.map(params, ~f=p =>
           Option.value_map(
             TPat.tyvar_of_utpat(p),
             ~default="?",
             ~f=TyVar.written,
           )
         ),
       )
  };

/* what the inspector says of an info without marks */
let message = (m: Message.t): string => {
  let common = (c: Message.ok_common) =>
    switch (c) {
    | Syn(ty) => "syn " ++ print(ty)
    | Ana(Consistent({ ana, syn, meet })) =>
      "ana " ++ types([ana, syn, meet])
    | Ana(Inconsistent({ ana, syn })) =>
      "ana, inconsistent " ++ types([ana, syn])
    | Ana(InternallyInconsistent({ ana, nomeet })) =>
      "ana, inconsistent parts " ++ types([ana, ...nomeet])
    };
  switch (m) {
  | Exp(Default)
  | Pat(Default)
  | TypOk(Default)
  | TPatOk(Default) => ""
  | Exp(AnaDeferralConsistent(ty)) => "deferral " ++ print(ty)
  | Exp(ModuleMemberNotFound(missing)) => "no member " ++ not_found(missing)
  | Exp(ModuleMemberIsType(x)) => "is a type " ++ x
  | Exp(TupleLabelNotFound(l, ls)) => "no label " ++ names([l, ...ls])
  | Exp(Common(c))
  | Pat(Common(c)) => common(c)
  | TypOk(Variant(c, ty)) => "variant " ++ c ++ " " ++ print(ty)
  | TypOk(TypeAlias(x, ty)) =>
    "alias " ++ TyVar.show(x) ++ " " ++ print(ty)
  | TypOk(WHNormalizedTo({ unnormalized, whnormalized })) =>
    "normalized " ++ types([unnormalized, whnormalized])
  | TypOk(Kind(kind)) => "kind " ++ TypKind.show(kind)
  | TypOk(Type(ty)) => "type " ++ print(ty)
  | TypOk(TypeFunction(ty, kind)) =>
    "type function " ++ print(ty) ++ " " ++ TypKind.show(kind)
  | TypOk(ModulePath({ path, signature })) =>
    "module " ++ types([path, signature])
  | TypOk(EmptyLabel) => "empty label"
  | TypOk(PathAbstract(ty)) => "hidden " ++ print(ty)
  | TypOk(TypeUnderdetermined(why)) =>
    "undetermined "
    ++ (
      switch (why) {
      | ProdExtensionUnderdetermined(tys) => types(tys)
      | ProdProjectionMissingLabel(l, ls) => names([l, ...ls])
      | ModuleMemberMissing(sort, missing) =>
        TypExpectation.module_member_to_string(sort)
        ++ " "
        ++ not_found(missing)
      | ProdProjectionBadLabel(ty)
      | ProdProjectionUnknownLeft(ty) => print(ty)
      | AbstractMemberOfSignature(x) => x
      }
    )
  | TPatOk(Empty) => "empty"
  | TPatOk(TypeAlias({ name, kind })) =>
    "alias " ++ name ++ " " ++ TypKind.show(kind)
  | TPatOk(TypeParameter({ name, kind })) =>
    "parameter " ++ name ++ " " ++ TypKind.show(kind)
  };
};

let expects = (e: TypExpectation.t): string =>
  switch (e) {
  | TypeExpected
  | AnyKindExpected
  | LabelExpected(_)
  | LabelProjectionExpected(_)
  | ModuleMemberExpected(_)
  | ProductExpected => TypExpectation.show(e)
  | ConstructorExpected(status, ty) =>
    "constructor "
    ++ TypExpectation.show_status_variant(status)
    ++ " "
    ++ print(ty)
  | VariantExpected(status, ty) =>
    "variant "
    ++ TypExpectation.show_status_variant(status)
    ++ " "
    ++ print(ty)
  };

/* how the infos [want] and [got] of one id differ to a reader, by the maps
   that hold them; [own]: the ids of the program */
let differs =
    (
      ~own: Id.t => bool,
      ~want_map: Statics.Map.t,
      want: Info.t,
      ~got_map: Statics.Map.t,
      got: Info.t,
    )
    : list((part, string)) => {
  let out = ref([]);
  let note = (part, what) => out := [(part, what), ...out^];
  let text = (part, what, a: string, b: string) =>
    if (!String.equal(a, b)) {
      note(part, what ++ " " ++ a ++ " / " ++ b);
    };
  let texts = (part, what, a, b) =>
    if (!List.equal(String.equal, a, b)) {
      let show = xs => "[" ++ String.concat(~sep=" ", xs) ++ "]";
      note(part, what ++ " " ++ show(a) ++ " / " ++ show(b));
    };
  let typ = (what, a: Typ.t, b: Typ.t) =>
    if (!same_type(a, b)) {
      let show = ty =>
        String.concat(~sep=" ", [print(ty), ...words(Typ(ty))]);
      note(Types, what ++ " " ++ show(a) ++ " / " ++ show(b));
    };
  let place = id =>
    switch (id) {
    | None => "none"
    | Some(id) => own(id) ? Id.str8(id) : "none"
    };
  let elab = (a, b) =>
    if (!same_elab(a, b)) {
      note(Elaboration, "elaboration");
    };
  let message = (a, b) => {
    let text_of = m => Option.value_map(m, ~default="none", ~f=message);
    text(Infos, "message", text_of(a), text_of(b));
  };
  let marks = (a, b) => {
    let shown = ms =>
      List.map(~f=mark, List.sort(~compare=Mark.compare, ms));
    texts(Marks, "marks", shown(a), shown(b));
  };
  let warnings = (a, b) => {
    let shown = List.map(~f=Warning.show_list_item);
    texts(Warnings, "warnings", shown(a), shown(b));
  };
  let uses = (what, a: CoCtx.t, b: CoCtx.t) => {
    let shown = co =>
      List.sort(
        ~compare=String.compare,
        List.map(CoCtx.to_list(co), ~f=((x, es: list(CoCtx.entry))) =>
          x
          ++ "("
          ++ names(
               List.sort(
                 ~compare=String.compare,
                 List.map(es, ~f=e =>
                   (own(e.id) ? Id.str8(e.id) : "made")
                   ++ " : "
                   ++ print(e.expected_ty)
                 ),
               ),
             )
          ++ ")"
        ),
      );
    texts(Context, what, shown(a), shown(b));
  };
  let cls = (a, b) => text(Infos, "class", Cls.show(a), Cls.show(b));
  let sort = (a, b) => text(Infos, "sort", Sort.show(a), Sort.show(b));
  let bool = (what, a, b) =>
    text(Infos, what, string_of_bool(a), string_of_bool(b));
  let label = (what, a, b) => {
    let shown = l => Option.value(l, ~default="none");
    text(Infos, what, shown(a), shown(b));
  };
  /* the program's nodes of a term, in order. Those below a binding form have
     infos of their own */
  let term = (a: Any.t, b: Any.t) => {
    let spine = (t: Any.t) =>
      switch (t) {
      | Exp({
          term: Let(_) | TyAlias(_) | ModuleExp(_) | Seq(_) | Filter(_),
          _,
        }) =>
        true
      /* any other term's infos hold it whole */
      | _ => false
      };
    let nodes = t => {
      let acc = ref([]);
      let node = (cont, t: IdTagged.t(_)) => {
        acc := List.rev_append(List.filter(~f=own, IdTagged.ids(t)), acc^);
        cont(t);
      };
      ignore(
        Any.map_term(
          ~f_exp=node,
          ~f_pat=node,
          ~f_typ=node,
          ~f_tpat=node,
          ~f_rul=node,
          ~f_mod=node,
          ~f_sig=node,
          ~f_mpat=node,
          t,
        ),
      );
      acc^;
    };
    if (compare(a, b) != 0
        && !(spine(a) && spine(b))
        && !(
             List.equal(Id.equal, nodes(a), nodes(b))
             && List.equal(String.equal, words(a), words(b))
           )) {
      note(Infos, "term");
    };
  };
  let probes = (a, b) =>
    if (!SubexpProbeTargets.equal(SubexpProbeTargets.union(a, b), b)) {
      note(Probes, "probe targets missing");
    };
  let rec inference
          :
              'a.
              (
                ('a, 'a) => unit,
                option(Info.label_inference('a)),
                option(Info.label_inference('a))
              ) =>
              unit
             =
          (inner, a, b) =>
    switch (a, b) {
    | (None, None) => ()
    | (
        Some(SingletonLabelInference({ label: la, pre_labeled_info: a })),
        Some(SingletonLabelInference({ label: lb, pre_labeled_info: b })),
      ) =>
      text(Infos, "inferred label", la, lb);
      inner(a, b);
    | (
        Some(MultiLabelInference({ reordered: ra, introduced_labels: la })),
        Some(MultiLabelInference({ reordered: rb, introduced_labels: lb })),
      ) =>
      bool("reordered", ra, rb);
      texts(Infos, "introduced labels", la, lb);
    | (Some(_) | None, _) => note(Infos, "label inference")
    }
  and exp =
      (
        {
          user_term,
          elab_term,
          ancestors: _,
          ctx: _,
          ana,
          elab_syn_ty,
          syn_ty,
          marks: ms,
          co_ctx,
          probe_targets,
          cls: c,
          message: m,
          warnings: ws,
          label_inference,
          inferred_label,
          label_sort,
          dot_labels,
        }: Info.exp,
        b: Info.exp,
      ) => {
    term(Exp(user_term), Exp(b.user_term));
    elab(elab_term, b.elab_term);
    typ("expected type", ana, b.ana);
    typ("elaborated type", elab_syn_ty, b.elab_syn_ty);
    typ("type", syn_ty, b.syn_ty);
    marks(ms, b.marks);
    uses("uses", co_ctx, b.co_ctx);
    probes(probe_targets, b.probe_targets);
    cls(c, b.cls);
    message(Some(m), Some(b.message));
    warnings(ws, b.warnings);
    inference(exp, label_inference, b.label_inference);
    label("label", inferred_label, b.inferred_label);
    bool("a label", label_sort, b.label_sort);
    texts(Infos, "labels", dot_labels, b.dot_labels);
  }
  and pat =
      (
        {
          user_term,
          elab_term: _,
          ancestors: _,
          ctx: _,
          co_ctx,
          probe_targets,
          ana,
          syn_ty,
          marks: ms,
          cls: c,
          message: m,
          warnings: ws,
          ty,
          constraint_: _,
          label_inference,
          inferred_label,
          label_sort,
        }: Info.pat,
        b: Info.pat,
      ) => {
    term(Pat(user_term), Pat(b.user_term));
    uses("uses", co_ctx, b.co_ctx);
    probes(probe_targets, b.probe_targets);
    typ("pattern expected type", ana, b.ana);
    typ("pattern's own type", syn_ty, b.syn_ty);
    typ("pattern type", ty, b.ty);
    marks(ms, b.marks);
    cls(c, b.cls);
    message(Some(m), Some(b.message));
    warnings(ws, b.warnings);
    inference(pat, label_inference, b.label_inference);
    label("label", inferred_label, b.inferred_label);
    bool("a label", label_sort, b.label_sort);
  };
  switch (want, got) {
  | (InfoExp(a), InfoExp(b)) => exp(a, b)
  | (InfoPat(a), InfoPat(b)) => pat(a, b)
  | (
      InfoTyp({
        user_term,
        ty,
        ancestors: _,
        ctx: _,
        expects: e,
        typ_kind,
        cls: c,
        marks: ms,
        message: m,
        warnings: ws,
      }),
      InfoTyp(b),
    ) =>
    term(Typ(user_term), Typ(b.user_term));
    typ("written type", ty, b.ty);
    text(Infos, "expects", expects(e), expects(b.expects));
    text(Infos, "kind", TypKind.show(typ_kind), TypKind.show(b.typ_kind));
    cls(c, b.cls);
    marks(ms, b.marks);
    message(m, b.message);
    warnings(ws, b.warnings);
  | (
      InfoTPat({
        user_term,
        ancestors: _,
        ctx: _,
        cls: c,
        marks: ms,
        message: m,
        warnings: ws,
      }),
      InfoTPat(b),
    ) =>
    term(TPat(user_term), TPat(b.user_term));
    cls(c, b.cls);
    marks(ms, b.marks);
    message(m, b.message);
    warnings(ws, b.warnings);
  | (
      InfoMod({
        id,
        user_term,
        cls: c,
        sort: s,
        ctx: _,
        ancestors: _,
        marks: ms,
        ty,
        co_ctx,
        scope_co_ctx,
      }),
      InfoMod(b),
    ) =>
    text(Infos, "id", place(Some(id)), place(Some(b.id)));
    term(Mod(user_term), Mod(b.user_term));
    cls(c, b.cls);
    sort(s, b.sort);
    marks(ms, b.marks);
    switch (ty, b.ty) {
    | (Some(a), Some(b)) => typ("binder's type", a, b)
    | (None, None) => ()
    | (Some(_), None)
    | (None, Some(_)) => note(Types, "only one has a type")
    };
    uses("uses", co_ctx, b.co_ctx);
    uses("uses below", scope_co_ctx, b.scope_co_ctx);
  | (
      InfoSig({
        id,
        user_term,
        cls: c,
        sort: s,
        ctx: _,
        ancestors: _,
        marks: ms,
        member: m,
      }),
      InfoSig(b),
    ) =>
    text(Infos, "id", place(Some(id)), place(Some(b.id)));
    term(Sig(user_term), Sig(b.user_term));
    cls(c, b.cls);
    sort(s, b.sort);
    marks(ms, b.marks);
    label(
      "member",
      Option.map(~f=member, m),
      Option.map(~f=member, b.member),
    );
  | (
      InfoMPat({ id, user_term, cls: c, sort: s, ctx: _, ancestors: _ }),
      InfoMPat(b),
    ) =>
    text(Infos, "id", place(Some(id)), place(Some(b.id)));
    term(MPat(user_term), MPat(b.user_term));
    cls(c, b.cls);
    sort(s, b.sort);
  | (InfoDrv({ term: t, cls: c, ancestors: _, sort: s, status }), InfoDrv(b)) =>
    term(Drv(t), Drv(b.term));
    cls(c, b.cls);
    text(Infos, "sort", DrvSort.show(s), DrvSort.show(b.sort));
    text(
      Marks,
      "derivation status",
      DrvInfo.show_status(status),
      DrvInfo.show_status(b.status),
    );
  | (Secondary({ id, cls: c, sort: s, ctx: _ }), Secondary(b)) =>
    text(Infos, "id", place(Some(id)), place(Some(b.id)));
    cls(c, b.cls);
    sort(s, b.sort);
  | (
      InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoMod(_) |
      InfoSig(_) |
      InfoMPat(_) |
      InfoDrv(_) |
      Secondary(_),
      _,
    ) =>
    note(Infos, "sort")
  };
  /* where its name is declared: jumping there, and the highlighting of every
     reference to it */
  text(
    Infos,
    "declared at",
    place(Statics.Map.binding_site_of(want_map, want)),
    place(Statics.Map.binding_site_of(got_map, got)),
  );
  /* and where those are that a probe on it shows the values of */
  let refs = (map, i) =>
    List.map(Statics.Map.refs_in(map, Info.id_of(i)), ~f=(b: Binding.t) =>
      b.name ++ " " ++ place(Some(b.id))
    )
    |> List.sort(~compare=String.compare);
  texts(Infos, "refers to", refs(want_map, want), refs(got_map, got));
  List.rev(out^);
};
