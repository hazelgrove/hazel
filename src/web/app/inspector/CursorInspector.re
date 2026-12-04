open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;
open Util;
open Language;
open Poly;

let errc = "error";
let warnc = "warning";
let okc = "ok";
let div_err = div(~attrs=[clss(["status", errc])]);
let div_ok = div(~attrs=[clss(["status", okc])]);
let div_warn = div(~attrs=[clss(["status", warnc])]);
let code_box_container = x =>
  div(~attrs=[clss(["code-box-container"])], [x]);
/* When true, prefixes type displays with ":" (e.g. ": Int").
   Appropriate in the cursor inspector but not in the error sidebar. */
let colon_prefix = show_type_colon => show_type_colon ? [text(":")] : [];

let code = (code: string): Node.t =>
  div(~attrs=[clss(["code"])], [text(code)]);

let label_view = (label: string): Node.t =>
  div(
    ~attrs=[clss(["code"])],
    [text(Haz3lcore.Token.quote_label_when_necessary(label))],
  );

let parts_view = (~view_type, parts: list(Haz3lcore.ErrorPrint.part)) =>
  List.map(
    ~f=
      (part: Haz3lcore.ErrorPrint.part) =>
        switch (part) {
        | Text(s) => text(s)
        | Code(s) => code(s)
        | Label(s) => label_view(s)
        | Type(ty) => view_type(ty)
        },
    parts,
  );

let cls_view = (ci: Info.t): Node.t => {
  let cls = ci |> Info.cls_of;
  let cls_text =
    switch (Info.projector_kind_of(ci)) {
    | Some(kind) => "Projector (" ++ ProjectorKind.show(kind) ++ ")"
    | None =>
      switch (cls) {
      | Typ(EmptyHole)
      | Exp(EmptyHole)
      | Pat(EmptyHole) => Info.is_label(ci) ? "Label Hole" : Cls.show(cls)
      | _ => Info.cls_label(ci)
      }
    };

  div(~attrs=[clss(["syntax-class"])], [text(cls_text)]);
};

let ctx_toggle = (~globals: Globals.t): Node.t =>
  div(
    ~attrs=[
      Attr.on_click(_ => globals.inject_global(Set(ContextInspector))),
      clss(
        ["gamma"] @ (globals.settings.context_inspector ? ["visible"] : []),
      ),
    ],
    [Icons.gamma],
    //[text("Γ")],
  );

let term_view = (~globals: Globals.t, ~force_error=false, ci) => {
  /* Drv(_) sorts have verbose type-level names like "DrvJdmt"/"DrvProp"
     via Sort.to_string (needed for pretty-printing `DrvQuoteTy`). For the
     inspector header we prefer the terse form ("Jdmt", "Prop", ...),
     keeping the ALFA prefix for object-language sorts. */
  let sort_text =
    Info.is_label(ci)
      ? "Label"
      : (
        switch (Info.sort_of(ci)) {
        | Drv(s) => DrvSort.to_string_short(s)
        | s => Sort.to_string(s)
        }
      );
  let sort_class = Info.is_label(ci) ? "Label" : ci |> Info.class_of;
  div(
    ~attrs=[
      clss(
        ["ci-header", sort_class]
        @ (
          force_error || Info.is_error(ci)
            ? [errc]
            : Info.is_warning(ci) && globals.settings.core.display_warnings
                ? [warnc] : [okc]
        ),
      ),
    ],
    [
      ctx_toggle(~globals),
      div(~attrs=[clss(["term-tag"])], [text(sort_text)]),
      div(~attrs=[clss(["divider"])], [text("/")]),
      cls_view(ci),
    ],
  );
};

let elements_noun: Cls.t => string =
  fun
  | Exp(Match | If) => "Branches"
  | Exp(ListLit)
  | Pat(ListLit) => "Elements"
  | Exp(ListConcat)
  | Exp(BinOp(Poly(_))) => "Operands"
  | _ => "Sub-expressions";

let code_view_settings: Haz3lcore.ExpToSegment.Settings.t = {
  secondary: AutoFormat,
  parenthesization: Defensive,
  label_format: QuoteWhenNecessary,
  inline: true,
  fold_case_clauses: false,
  fold_fn_bodies: `NoFold,
  hide_fixpoints: false,
  show_ascriptions: true,
  show_filters: false,
  show_unknown_as_hole: true,
  use_literal_lexemes: false,
  hole_tiles: false,
  project_tables: false,
};

let view_any = (~globals, any: Any.t) =>
  any
  |> CodeViewable.view_any(~globals, ~settings=code_view_settings)
  |> code_box_container;

/* A type as it reads at the cursor among the types shown with it,
   [together] (by default just itself; see Typ.surface_names_in). Each type
   variable the program binds is a link to where it is bound. */
let view_type =
    (~globals: Globals.t, ~ctx: Ctx.t, ~together=?, typ: Typ.t): Node.t => {
  let tys = Option.value(together, ~default=[typ]);
  let binders = Typ.binding_sites_in(~ctx, tys, typ);
  let index = name =>
    List.findi(binders, ~f=(_, (shown, _)) => String.equal(shown, name))
    |> Option.map(~f=fst);
  let (segment, vars, binder_tiles) =
    Haz3lcore.TypToSegment.typ_to_segment_with_var_ids(
      ~settings=code_view_settings,
      Typ.surface_names_in(~ctx, tys, typ),
    );
  let links =
    List.filter_map(vars @ binder_tiles, ~f=((name, tile)) =>
      index(name) |> Option.map(~f=i => (tile, i))
    );
  let classes = tile =>
    switch (List.Assoc.find(links, tile, ~equal=Id.equal)) {
    | Some(i) => ["binding-link", "binding-link-" ++ Int.to_string(i)]
    | None => []
    };
  let jump = evt =>
    switch (
      Util.JsUtil.class_at_target(~prefix="binding-link-", evt)
      |> Option.bind(~f=Int.of_string_opt)
      |> Option.bind(~f=List.nth(binders))
    ) {
    | Some((_, id)) => globals.inject_global(JumpToTileInActiveEditor(id))
    | None => Effect.Ignore
    };
  /* A name with a tag (see Typ.split_tag) does not parse as a type, so the
     sort its token shows as is said here. */
  let is_tile = (tiles, id) =>
    List.exists(tiles, ~f=((_, t)) => Id.equal(t, id));
  let refine_sort = (id, sort: Haz3lcore.Sort.t): Haz3lcore.Sort.t =>
    if (is_tile(vars, id)) {
      Typ;
    } else if (is_tile(binder_tiles, id)) {
      TPat;
    } else {
      sort;
    };
  div(
    ~attrs=[Attr.on_click(jump)],
    [CodeViewable.view_segment(~classes, ~refine_sort, ~globals, segment)],
  )
  |> code_box_container;
};

let core_mark_err_view =
    (
      ~globals,
      ~show_type_colon=true,
      ~introduced_labels: list(LabeledTuple.label),
      ~lifted_ty: option(Typ.t),
      ~inferred_label: option(LabeledTuple.label),
      ~ctx: Ctx.t,
      ~ana: Typ.t,
      cls: Cls.t,
      m: Mark.t,
    ) => {
  let view_type = view_type(~globals, ~ctx);
  let view_any = view_any(~globals);
  let ana = Statics.ana_skip_explicit_nonlabel(ana);
  let expectation_view = (~ana: Typ.t, ~syn: Typ.t) =>
    switch (syn.term, ana.term) {
    | (Label(syn_l), Label(an_label)) => [
        code(syn_l),
        text("but expected label"),
        code(an_label),
      ]
    | _ when Option.is_some(Typ.coercion(ctx, ~from=syn, ~to_=ana)) =>
      colon_prefix(show_type_colon)
      @ [
        view_type(syn) |> code_box_container,
        text("is wider than expected type"),
        view_type(ana) |> code_box_container,
        text("; an ascription seals the extra members"),
      ]
    | _ =>
      let together = [syn, ana, ...Option.to_list(lifted_ty)];
      colon_prefix(show_type_colon)
      @ [
        view_type(~together, syn) |> code_box_container,
        text("inconsistent with expected type"),
        view_type(~together, ana) |> code_box_container,
      ]
      @ (
        switch (lifted_ty) {
        | None => []
        | Some(lifted) => [
            text(" lifted to"),
            view_type(~together, lifted),
          ]
        }
      )
      @ (
        switch (introduced_labels) {
        | [] => []
        | [a] => [text("after automatically added label "), code(a)]
        | _ => [
            text("after automatically added labels "),
            ...ListUtil.join(
                 text(","),
                 List.map(~f=code, introduced_labels),
               ),
          ]
        }
      );
    };
  (
    switch (m) {
    | BadToken(token) =>
      switch (Haz3lcore.Token.bad_token_cls(token)) {
      | BadInt => [text("Integer is too large or too small")]
      | Other => [text(sprintf("\"%s\" isn't a valid token", token))]
      }
    | BadLabel(label) => [text("Malformed Label: "), view_any(label)]
    | FreeConstructor(name) => [code(name), text("not found")]

    | InvalidLabel(name, expected_labels) =>
      switch (expected_labels) {
      | [] => [
          text("Invalid label: "),
          label_view(name),
          text(". No labels were expected."),
        ]
      | _ => [
          text("Invalid label: "),
          label_view(name),
          text(" is not part of the expected labels: "),
          ...List.map(~f=code, expected_labels),
        ]
      }
    | UnexpectedLabelSort(name) => [
        text("Label "),
        label_view(name),
        text(" is here, but another sort is expected."),
      ]
    | IsMulti => [text("Broken expression")]

    | TupleLabelError({malformed_labels, duplicate_labels, invalid_labels, _}) =>
      (
        List.is_empty(malformed_labels)
          ? []
          : [
            text("Malformed labels: "),
            ...List.map(~f=view_any, malformed_labels),
          ]
      )
      @ (
        List.is_empty(duplicate_labels)
          ? []
          : [
            text("Duplicate labels: "),
            ...List.map(~f=code, duplicate_labels),
          ]
      )
      @ (
        List.is_empty(invalid_labels)
          ? []
          : [text("Invalid labels: "), ...List.map(~f=code, invalid_labels)]
      )
    | DuplicateVar(name, _) => [text("Duplicate Variable:"), code(name)]
    | DuplicateLabel(name, _) => [
        text("Duplicate Label:"),
        label_view(name),
      ]
    | CompareFun(c) =>
      parts_view(~view_type, Haz3lcore.ErrorPrint.compare_fun_parts(c))
    | ExpectationMismatch({ana, syn}) => expectation_view(~ana, ~syn)
    | NoMeet(PolyEq, tys)
    | NoMeet(_, tys) when ana.term == Unknown(SynSwitch) => [
        text(elements_noun(cls) ++ " have inconsistent types:"),
        ...ListUtil.join(
             text(","),
             {
               let tys = Typ.of_source(tys);
               List.map(~f=ty => view_type(~together=tys, ty), tys);
             },
           ),
      ]
    | NoMeet(wrap, _) =>
      let syn: Typ.t = SynTy.meet_of(wrap, Unknown(Internal) |> Typ.temp);
      switch (Typ.meet(ctx, ana, syn)) {
      | Some(_) => [text("Type error")]
      | None =>
        switch (ana.term, syn.term) {
        | (Label(_), _) => [text("Malformed Label: "), view_any(Typ(syn))]
        | _ => expectation_view(~ana, ~syn)
        }
      };
    | ExplicitNonlabel => [text("Type error")]
    | Free(_)
    | InexhaustiveMatch(_)
    | IsDeferral(_)
    | IsBadPartialAp(_)
    | BuiltinError(_)
    | InvalidUseMode(_)
    | IsLivelitName(_)
    | BadTrivAp(_)
    | DotOperatorRequiresTuple
    | TupleExtensionRequiresTuples
    | LabelNotFound(_)
    | ModuleMissingMembers(_)
    | ModuleMemberNotFound(_)
    | ModuleMemberIsType(_)
    | ModuleTypeMemberMismatch(_)
    | EscapedType(_)
    | ImplicitNotFound(_)
    | ImplicitAmbiguous(_)
    | ImplicitBinderNotModule(_)
    | ImplicitBinderPosition
    | BadOperator(_)
    | BadLivelitModel(_)
    | BadTheorem(_)
    | Redundant
    | ExpectedConstructor
    | TypFreeTypeVariable(_)
    | TypDuplicateConstructor(_)
    | TypDuplicateLabels(_, _)
    | TypWantTypeFoundAp
    | TypWantLabel
    | TypWantProduct(_)
    | ModuleTypeMemberNotFound(_)
    | TypWantModule(_)
    | TypFreePathRoot(_)
    | TypAbstractMemberOfSignature(_)
    | TypWantConstructorFoundType(_)
    | TypWantConstructorFoundAp
    | TypParseFailure
    | TPatShadowsType(_)
    | TPatNotAVar(_)
    | SigDuplicateMember(_)
    | SigLetNotAName => [text("Type error")]
    }
  )
  @ (
    switch (inferred_label) {
    | None => []
    | Some(l) => [text(" for label "), label_view(l)]
    }
  );
};

let label_not_found_view = (~view_type, name, labels): list(Node.t) =>
  parts_view(
    ~view_type,
    Haz3lcore.ErrorPrint.label_not_found_parts(name, labels),
  );

let common_warn_view =
    (~globals, ~ctx: Ctx.t, warning: Warning.list_item): list(Node.t) =>
  switch (warning) {
  | Pat(UnusedVar(name)) => [
      text("Warning: Variable"),
      code(name),
      text("is unused."),
    ]
  | TPat(NonContractive(name)) => [
      text("Warning: Type"),
      view_type(~globals, ~ctx, Var(TyVar.of_written(name)) |> Typ.fresh),
      text("is defined as itself."),
    ]
  | Typ(NonContractive(name)) => [
      text("Warning: Recursive type"),
      code("rec " ++ name),
      text("is defined as itself."),
    ]
  };

/* [warnings] when there are any and warnings are displayed, else [ok]. */
let warn_or_ok_view =
    (
      ~globals: Globals.t,
      ~ctx: Ctx.t,
      warnings: list(Warning.list_item),
      ok: list(Node.t),
    )
    : Node.t =>
  switch (warnings) {
  | [_, ..._] when globals.settings.core.display_warnings =>
    div_warn(List.concat_map(warnings, ~f=common_warn_view(~globals, ~ctx)))
  | _ => div_ok(ok)
  };
let common_ok_view =
    (
      ~globals,
      ~ctx: Ctx.t,
      ~show_type_colon=true,
      ~reordered: bool,
      ~introduced_labels: list(LabeledTuple.label),
      ~lifted_ty: option(Typ.t),
      ~inferred_label: option(LabeledTuple.label),
      ~label_sort: bool,
      cls: Cls.t,
      ok: Message.ok_common,
    ) => {
  let view_type = view_type(~globals, ~ctx);
  (
    switch (cls, ok) {
    | (Pat(EmptyHole), _) when label_sort => []
    | (Exp(EmptyHole), _) when label_sort => []
    | (Pat(ExplicitNonlabel), _) when label_sort => [
        text("Explicitly unlabeled entry"),
      ]
    | (Exp(ExplicitNonlabel), _) when label_sort => [
        text("Explicitly unlabeled entry"),
      ]
    | (Exp(MultiHole) | Pat(MultiHole), _) => [
        text("Expecting operator or delimiter"),
      ]
    | (Exp(EmptyHole), Syn(_)) => [text("Fillable by any expression")]
    | (Pat(EmptyHole), Syn(_)) => [text("Fillable by any pattern")]
    | (Exp(EmptyHole), Ana(Consistent({ana, _}))) => [
        text("Fillable by any expression of type"),
        view_type(ana),
      ]
    | (Pat(EmptyHole), Ana(Consistent({ana, _}))) => [
        text("Fillable by any pattern of type"),
        view_type(ana),
      ]
    | (_, Syn(syn)) =>
      switch (syn.term) {
      | Label(l) => [label_view(l)]
      | _ => colon_prefix(show_type_colon) @ [view_type(syn)]
      }
    | (Pat(Var) | Pat(Wild) | Pat(ApFunc), Ana(Consistent({ana, _}))) =>
      /* Pat(ApFunc) is only produced by the `let f(args) = ...` function
         sugar (see FunctionSugar.re), where it denotes the function binder
         as a whole. Render it the same way as a plain variable binder. */
      colon_prefix(show_type_colon) @ [view_type(ana)]
    | (_, Ana(Consistent({ana, syn, _})))
        when Equality.semantic.typ(ana, syn) =>
      switch (syn.term) {
      | Label(l) => [label_view(l), text(" is a valid label")]
      | _ =>
        colon_prefix(show_type_colon)
        @ [view_type(syn)]
        @ [text("equals expected type")]
        @ (
          switch (lifted_ty) {
          | None => []
          | Some(lifted) => [text(" lifted to"), view_type(lifted)]
          }
        )
        @ (
          switch (introduced_labels) {
          | [] => []
          | [a] => [text("by automatically adding label "), label_view(a)]
          | _ => [
              text("by automatically adding labels "),
              ...ListUtil.join(
                   text(","),
                   List.map(~f=label_view, introduced_labels),
                 ),
            ]
          }
        )
        @ (
          switch (reordered) {
          | false => []
          | true => [text(" after reordering by labels ")]
          }
        )
      }
    | (_, Ana(Consistent({ana, syn, _}))) =>
      (
        switch (syn.term) {
        | Label(l) => [code(l), text(" is a valid label")]
        | _ =>
          colon_prefix(show_type_colon)
          @ [view_type(syn), text("consistent with expected type")]
        }
      )
      @ [view_type(ana)]
      @ (
        switch (lifted_ty) {
        | None => []
        | Some(lifted) => [text(" lifted to"), view_type(lifted)]
        }
      )
      @ (
        switch (introduced_labels) {
        | [] => []
        | [a] => [text("by automatically adding label "), label_view(a)]
        | _ => [
            text("by automatically adding labels "),
            ...ListUtil.join(
                 text(","),
                 List.map(~f=label_view, introduced_labels),
               ),
          ]
        }
      )
      @ (
        switch (reordered) {
        | false => []
        | true => [text(" after reordering by labels ")]
        }
      )
    | (_, Ana(InternallyInconsistent({ana, nomeet: tys}))) =>
      [
        text(elements_noun(cls) ++ " have inconsistent types:"),
        ...ListUtil.join(
             text(","),
             List.map(~f=ty => view_type(~together=tys, ty), tys),
           ),
      ]
      @ [text("but consistent with expected"), view_type(ana)]
    }
  )
  @ (
    switch (inferred_label) {
    | None => []
    | Some(l) => [text(" for label "), label_view(l)]
    }
  );
};

let underdetermined_typ_view =
    (~globals, ~ctx: Ctx.t, underdetermined: Message.underdetermined_typ) => {
  let view_type = view_type(~globals, ~ctx);
  switch (underdetermined) {
  | ProdExtensionUnderdetermined(tys) => [
      text("Cannot determine type of product extension with argument types:"),
      ...ListUtil.join(text(","), List.map(~f=view_type, tys)),
    ]
  | ProdProjectionMissingLabel(label, labels) =>
    label_not_found_view(~view_type, label, labels)
  | ModuleMemberMissing(member, not_found) =>
    parts_view(
      ~view_type,
      Haz3lcore.ErrorPrint.member_not_found_parts(
        TypExpectation.module_member_to_string(member),
        not_found,
      ),
    )
  | ProdProjectionBadLabel(label) => [
      text("Cannot determine projected type:"),
      view_type(label),
      text("is not a label"),
    ]
  | ProdProjectionUnknownLeft(left) => [
      text("Cannot determine projected type:"),
      view_type(left),
      text("is not a known module or tuple type"),
    ]
  | AbstractMemberOfSignature(name) => [
      label_view(name),
      text(
        "is abstract in this signature and no module is named here; a module M of this signature names it as M."
        ++ name,
      ),
    ]
  };
};

let typ_ok_view = (~globals, ~ctx: Ctx.t, cls: Cls.t, ok: Message.ok_typ) => {
  let view_type = view_type(~globals, ~ctx);
  switch (ok) {
  | EmptyLabel => []
  | Type(_) when cls == Typ(EmptyHole) => [text("Fillable by any type")]
  | Type(ty) =>
    [view_type(ty)]
    @ (
      switch (cls) {
      | Typ(Label | ModuleMember) => []
      | _ => [text("is a type")]
      }
    )
  | ModulePath({path, signature}) =>
    switch (signature.term) {
    | Unknown(_) => [
        view_type(path),
        text("is of unknown type, so it may be a module"),
      ]
    | _ => [
        view_type(path),
        text("is a module with signature"),
        view_type(signature),
      ]
    }

  | TypeAlias(name, ty_lookup) => [
      view_type(Var(name) |> Typ.fresh),
      text("is equal to"),
      view_type(ty_lookup),
    ]
  | WHNormalizedTo({unnormalized, whnormalized}) => [
      view_type(unnormalized),
      text("is equal to"),
      view_type(whnormalized),
    ]
  | PathAbstract(ty) => [
      view_type(ty),
      text("is an abstract type: its definition is hidden by the signature"),
    ]
  | Variant(name, sum_ty) => [
      view_type(Var(TyVar.of_written(name)) |> Typ.fresh),
      text("is a sum type constuctor of type"),
      view_type(sum_ty),
    ]
  | TypeUnderdetermined(underdetermined) =>
    underdetermined_typ_view(~globals, ~ctx, underdetermined)
  };
};

let typ_mark_err_view = (~globals, ~ctx: Ctx.t, m: Mark.t) => {
  let view_type = view_type(~globals, ~ctx);
  switch (m) {
  | ModuleTypeMemberMismatch({name, expected, actual}) =>
    parts_view(
      ~view_type,
      Haz3lcore.ErrorPrint.type_member_mismatch_parts(
        name,
        ~expected,
        ~actual,
      ),
    )
  | TypFreeTypeVariable(name) => [
      view_type(Var(TyVar.of_written(name)) |> Typ.fresh),
      text("not found"),
    ]
  | BadToken(token) => [code(token), text("not a type or type operator")]
  | TypWantConstructorFoundAp
  | TypWantConstructorFoundType(_) => [text("Expected a constructor")]
  | TypWantTypeFoundAp => [text("Must be part of a sum type")]
  | TypWantLabel => [text("Expect a valid label")]
  | InvalidLabel(name, expected_labels) =>
    label_not_found_view(~view_type, name, expected_labels)
  | TypDuplicateLabels(labels, _) => [
      text("Duplicate labels within tuple: "),
      ...List.map(~f=label_view, labels),
    ]
  | DuplicateLabel(name, _) => [
      text("Duplicate Label: "),
      label_view(name),
    ]
  | TypDuplicateConstructor(name) => [
      view_type(Var(TyVar.of_written(name)) |> Typ.fresh),
      text("already used in this sum"),
    ]
  | TypParseFailure => [text("Parse failure")]
  | TypWantProduct(ty) =>
    switch (ty.term) {
    | Atom(_) => [
        view_type(ty),
        text(
          "is a base type, not a module; a module with the name of a type cannot start a type path",
        ),
      ]
    | _ =>
      parts_view(~view_type, Haz3lcore.ErrorPrint.want_product_parts(ty))
    }
  | TypAbstractMemberOfSignature(name) => [
      label_view(name),
      text(
        "is an abstract member of a signature, not of a module; name it through a module of that signature, as M."
        ++ name,
      ),
    ]
  | ModuleTypeMemberNotFound(member, not_found) =>
    parts_view(
      ~view_type,
      Haz3lcore.ErrorPrint.member_not_found_parts(
        TypExpectation.module_member_to_string(member),
        not_found,
      ),
    )
  | TypWantModule({name, typ}) =>
    parts_view(~view_type, Haz3lcore.ErrorPrint.want_module_parts(name, typ))
  | TypFreePathRoot(name) =>
    parts_view(~view_type, Haz3lcore.ErrorPrint.free_path_root_parts(name))
  | _ => [text("Type error")]
  };
};

let rec automatic_inserted_labels_exp =
        (info: option(Info.exp)): list(string) =>
  switch (Option.bind(info, ~f=i => i.label_inference)) {
  | Some(MultiLabelInference({introduced_labels, _})) => introduced_labels
  | Some(SingletonLabelInference({label, pre_labeled_info})) =>
    [label] @ automatic_inserted_labels_exp(Some(pre_labeled_info))
  | _ => []
  };

let rec automatic_inserted_labels_pat =
        (info: option(Info.pat)): list(string) =>
  switch (Option.bind(info, ~f=i => i.label_inference)) {
  | Some(MultiLabelInference({introduced_labels, _})) => introduced_labels
  | Some(SingletonLabelInference({label, pre_labeled_info})) =>
    [label] @ automatic_inserted_labels_pat(Some(pre_labeled_info))
  | _ => []
  };

let inexhaustive_view = (~globals, what: string, example): list(Node.t) => [
  text(what ++ " is inexhaustive. An example of a missing pattern is "),
  view_any(~globals, example),
];

let exp_mark_err_view =
    (~globals, ~show_type_colon=true, cls: Cls.t, m: Mark.t, info: Info.exp) => {
  let introduced_labels =
    switch (info.label_inference) {
    | Some(MultiLabelInference({introduced_labels, _})) => introduced_labels
    | Some(SingletonLabelInference({label, pre_labeled_info})) =>
      [label] @ automatic_inserted_labels_exp(Some(pre_labeled_info))
    | _ => []
    };
  let lifted_ty =
    switch (info.label_inference) {
    | Some(SingletonLabelInference(_)) => Some(info.ty)
    | _ => None
    };
  let inferred_label = info.inferred_label;
  let view_type = view_type(~globals, ~ctx=info.ctx);
  let ctx = info.ctx;
  let ana = info.ana;
  let common_from_core = () =>
    div_err(
      core_mark_err_view(
        ~globals,
        ~show_type_colon,
        ~introduced_labels,
        ~lifted_ty,
        ~inferred_label,
        ~ctx,
        ~ana,
        cls,
        m,
      ),
    );
  switch (m) {
  | Free(name) => div_err([code(name), text("not found")])
  | InexhaustiveMatch(inner_marks, example) =>
    let cls_str = Cls.show(cls);
    let additional =
      switch (
        Mark.highest(inner_marks),
        Statics.ana_skip_explicit_nonlabel(ana).term,
      ) {
      | (Some(NoMeet(PolyEq, tys)), _) => Some(Typ.of_source(tys))
      | (Some(NoMeet(_, tys)), Unknown(SynSwitch)) =>
        Some(Typ.of_source(tys))
      | _ => None
      };
    switch (additional) {
    | None => div_err(inexhaustive_view(~globals, cls_str, example))
    | Some(tys) =>
      div_err([
        div_err([
          text(elements_noun(cls) ++ " have inconsistent types:"),
          ...ListUtil.join(
               text(","),
               List.map(~f=ty => view_type(~together=tys, ty), tys),
             ),
        ])
        |> code_box_container,
        ...inexhaustive_view(
             ~globals,
             "; " ++ String.uncapitalize(cls_str),
             example,
           ),
      ])
    };
  | IsDeferral(InAp) =>
    div_err([
      text("(internal) deferral in application is not an error mark"),
    ])
  | IsDeferral(_) =>
    div_err([text("Deferral must appear as a function argument")])
  | IsBadPartialAp(NoDeferredArgs) =>
    div_err([text("Expected at least one non-deferred argument")])
  | IsBadPartialAp(ArityMismatch({expected, actual})) =>
    div_err([
      text(
        "Arity mismatch: expected "
        ++ string_of_int(expected)
        ++ " argument"
        ++ (expected == 1 ? "" : "s")
        ++ ", got "
        ++ Int.to_string(actual)
        ++ " arguments",
      ),
    ])
  | BuiltinError(e) =>
    switch (e) {
    | MissingLabels(labels) =>
      div_err([
        text("Labels not present in tuple: "),
        ...List.map(~f=label_view, labels),
      ])
    | ToLvsMissingLabelsOnTuple(_) =>
      div_err([
        text(
          "All entries in the argument must have labels, but some were not provided",
        ),
      ])
    | ProjectLabelsMissingLabels(labels) =>
      div_err([
        text("Projected tuple does not have the following labels: "),
        ...List.map(~f=label_view, labels),
      ])
    | ArgumentMustBeTuple => div_err([text("Argument must be a tuple")])
    | AtLeast2Arguments =>
      div_err([text("Must have 2 or more direct arguments")])
    | Exactly2Arguments =>
      div_err([text("Must have exactly 2 direct arguments")])
    | ArgumentMustBeListOfTuples =>
      div_err([text("First argument must be a list of labeled tuples")])
    | PivotLabelIsNotString(ty) =>
      div_err([
        text("Pivot column must be a string, but got: "),
        view_type(ty),
      ])
    }
  | InvalidUseMode({bad_typ, _}) =>
    div_err([
      text("Cannot use type "),
      view_type(bad_typ) |> code_box_container,
      text(" for number operators and literals."),
    ])
  | BadTrivAp(ty) =>
    div_err([
      text("Function argument type"),
      view_type(ty),
      text("inconsistent with"),
      view_type(Prod([]) |> Typ.fresh),
    ])
  | TupleExtensionRequiresTuples =>
    div_err([text("Tuple extension requires tuple")])
  | DotOperatorRequiresTuple =>
    div_err(
      parts_view(
        ~view_type,
        Haz3lcore.ErrorPrint.dot_requires_module_or_tuple_parts,
      ),
    )
  | IsLivelitName({name, _}) =>
    switch (Ctx.lookup_livelit(ctx, name)) {
    | None =>
      div_err([
        text("Livelit with name"),
        code(name),
        text("not found, and also, it's a livelit"),
      ])
    | Some(_) =>
      div_err([text("(internal) livelit should not surface as error")])
    }
  | BadOperator(msg) => div_err([text("Invalid operator: "), text(msg)])
  | LabelNotFound(name, labels) =>
    div_err(label_not_found_view(~view_type, name, labels))
  | ModuleMissingMembers(names) =>
    div_err(
      parts_view(
        ~view_type,
        Haz3lcore.ErrorPrint.module_missing_members_parts(names),
      ),
    )
  | ModuleMemberNotFound(not_found) =>
    div_err(
      parts_view(
        ~view_type,
        Haz3lcore.ErrorPrint.member_not_found_parts("member", not_found),
      ),
    )
  | ModuleMemberIsType(name) =>
    div_err(
      parts_view(
        ~view_type,
        Haz3lcore.ErrorPrint.module_member_is_type_parts(name),
      ),
    )
  | ImplicitNotFound({binder, signature, constraints, candidates}) =>
    div_err(
      [text("No implicit instance")]
      @ (
        switch (Typ.term_of(signature)) {
        | Unknown(_) => [] /* an unannotated binder: nothing to name */
        | _ => [text(" of "), view_type(signature)]
        }
      )
      @ (
        switch (constraints) {
        | [] => []
        | _ =>
          [text(" with ")]
          @ List.concat(
              ListUtil.join(
                [text(", ")],
                List.map(
                  ~f=
                    ((name, ty)) =>
                      [code(name), text(" = "), view_type(ty)],
                  constraints,
                ),
              ),
            )
        }
      )
      @ [text(" for "), code(binder)]
      @ (
        switch (candidates) {
        | [] => [text("; no implicit instances are in scope")]
        | _ => [
            text("; the implicit instances in scope are "),
            ...ListUtil.join(text(", "), List.map(~f=code, candidates)),
          ]
        }
      ),
    )
  | ImplicitAmbiguous({binder, signature, candidates}) =>
    div_err(
      [text("Implicit "), code(binder)]
      @ (
        switch (Typ.term_of(signature)) {
        | Unknown(_) => [] /* an unannotated binder: nothing to name */
        | _ => [text(" : "), view_type(signature)]
        }
      )
      @ [text(" is ambiguous: ")]
      @ ListUtil.join(text(", "), List.map(~f=code, candidates))
      @ [text(" all fit")],
    )
  | ImplicitBinderNotModule(ty) =>
    div_err([
      text("An implicit binder needs a signature type, not "),
      view_type(ty),
    ])
  | ImplicitBinderPosition =>
    div_err([
      text("An implicit binder belongs in a function's parameter type"),
    ])
  | ModuleTypeMemberMismatch({name, expected, actual}) =>
    div_err(
      parts_view(
        ~view_type,
        Haz3lcore.ErrorPrint.type_member_mismatch_parts(
          name,
          ~expected,
          ~actual,
        ),
      ),
    )
  | EscapedType({path, side}) =>
    div_err(
      switch (side) {
      | Required => [
          code(path),
          text(
            " escaped the scope of its module, so nothing here can have that type. Mark the parameter implicit, or annotate it with a manifest signature, to keep the caller's type.",
          ),
        ]
      | Supplied => [
          text("This has the abstract type "),
          code(path),
          text(
            ", which escaped the scope of its module, so it cannot be used where a concrete type is required.",
          ),
        ]
      | TwoDifferent => [
          text("These are two different abstract types, each "),
          code(path),
          text(" escaping the scope of its module at a different call."),
        ]
      },
    )
  | BadLivelitModel(_) => div_err([text("Bad internal livelit model")])
  | BadTheorem(typ) =>
    div_err([
      text("Theorem pattern is not of the form p : t, got "),
      view_type(typ),
    ])
  | TypFreeTypeVariable(_)
  | TypDuplicateConstructor(_)
  | TypDuplicateLabels(_, _)
  | TypWantTypeFoundAp
  | TypWantLabel
  | TypWantProduct(_)
  | ModuleTypeMemberNotFound(_)
  | TypWantModule(_)
  | TypFreePathRoot(_)
  | TypAbstractMemberOfSignature(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | SigDuplicateMember(_)
  | SigLetNotAName =>
    div_err([text("(internal) typ/tpat/sig mark on expression")])
  | Redundant
  | ExpectedConstructor =>
    div_err([text("(internal) pattern-only mark on expression")])
  | FreeConstructor(_)
  | BadToken(_)
  | BadLabel(_)
  | ExplicitNonlabel
  | UnexpectedLabelSort(_)
  | InvalidLabel(_, _)
  | TupleLabelError(_)
  | IsMulti
  | DuplicateLabel(_, _)
  | DuplicateVar(_, _)
  | ExpectationMismatch(_)
  | NoMeet(_)
  | CompareFun(_) => common_from_core()
  };
};

let exp_view =
    (
      ~globals,
      ~show_type_colon=true,
      cls: Cls.t,
      message: Message.t,
      info: Info.exp,
    ) => {
  let introduced_labels =
    switch (info.label_inference) {
    | Some(MultiLabelInference({introduced_labels, _})) => introduced_labels
    | Some(SingletonLabelInference({label, pre_labeled_info})) =>
      [label] @ automatic_inserted_labels_exp(Some(pre_labeled_info))
    | _ => []
    };
  let reordered =
    switch (info.label_inference) {
    | Some(MultiLabelInference({reordered, _})) => reordered
    | _ => false
    };
  let lifted_ty =
    switch (info.label_inference) {
    | Some(SingletonLabelInference(_)) => Some(info.ty)
    | _ => None
    };
  let inferred_label = info.inferred_label;
  let marks = info.marks;
  switch (marks != []) {
  | false =>
    switch (message) {
    | Exp(Default) =>
      div_ok(
        common_ok_view(
          ~globals,
          ~ctx=info.ctx,
          ~show_type_colon,
          ~lifted_ty,
          ~reordered,
          ~introduced_labels,
          ~inferred_label,
          ~label_sort=info.label_sort,
          cls,
          Message.Syn(info.elab_syn_ty),
        ),
      )
    | Exp(AnaDeferralConsistent(ana)) =>
      div_ok([
        text("Expecting type"),
        view_type(~globals, ~ctx=info.ctx, ana),
      ])
    | Exp(ModuleMemberNotFound(not_found)) =>
      div_ok(
        parts_view(
          ~view_type=view_type(~globals, ~ctx=info.ctx),
          Haz3lcore.ErrorPrint.member_not_found_parts("member", not_found),
        ),
      )
    | Exp(TupleLabelNotFound(name, labels)) =>
      div_ok(
        label_not_found_view(
          ~view_type=view_type(~globals, ~ctx=info.ctx),
          name,
          labels,
        ),
      )
    | Exp(ModuleMemberIsType(name)) =>
      div_ok(
        parts_view(
          ~view_type=view_type(~globals, ~ctx=info.ctx),
          Haz3lcore.ErrorPrint.module_member_is_type_parts(name),
        ),
      )
    | Exp(Common(ok)) =>
      div_ok(
        common_ok_view(
          ~globals,
          ~ctx=info.ctx,
          ~show_type_colon,
          ~lifted_ty,
          ~reordered,
          ~introduced_labels,
          ~inferred_label,
          ~label_sort=info.label_sort,
          cls,
          ok,
        ),
      )
    | Exp(ImplicitResolved({resolved, common})) =>
      div_ok(
        List.concat_map(
          ~f=
            ((binder, inst)) =>
              [
                text("implicit "),
                code(binder),
                text(" is "),
                code(inst),
                text("; "),
              ],
          resolved,
        )
        @ common_ok_view(
            ~globals,
            ~ctx=info.ctx,
            ~show_type_colon,
            ~lifted_ty,
            ~reordered,
            ~introduced_labels,
            ~inferred_label,
            ~label_sort=info.label_sort,
            cls,
            common,
          ),
      )
    | Pat(_)
    | TypOk(_)
    | TPatOk(_) =>
      failwith("CursorInspector.exp_view: expected Message.Exp(...)")
    }
  | true =>
    switch (Mark.highest(marks)) {
    | Some(m) => exp_mark_err_view(~globals, ~show_type_colon, cls, m, info)
    | None =>
      div_err([
        text("(internal) expression marks indicate error but no syn mark"),
      ])
    }
  };
};

let pat_marks_err_view =
    (
      ~globals,
      ~show_type_colon=true,
      cls: Cls.t,
      marks: list(Mark.t),
      info: Info.pat,
    ) => {
  let ctx = info.ctx;
  let ana = info.ana;
  let lifted_ty =
    switch (info.label_inference) {
    | Some(SingletonLabelInference(_)) => Some(info.ty)
    | _ => None
    };
  let inferred_label = info.inferred_label;
  let introduced_labels =
    switch (info.label_inference) {
    | Some(MultiLabelInference({introduced_labels, _})) => introduced_labels
    | Some(SingletonLabelInference({label, pre_labeled_info})) =>
      [label] @ automatic_inserted_labels_pat(Some(pre_labeled_info))
    | _ => []
    };

  switch (marks) {
  | [Redundant, ...tl] =>
    let additional = Mark.highest(tl);
    switch (additional) {
    | None => div_err([text("Pattern is redundant")])
    | Some(m) =>
      div_err([
        div_err(
          core_mark_err_view(
            ~globals,
            ~show_type_colon,
            ~inferred_label,
            ~introduced_labels,
            ~lifted_ty,
            ~ctx,
            ~ana,
            cls,
            m,
          ),
        )
        |> code_box_container,
        text("; pattern is redundant"),
      ])
    };
  | [ExpectedConstructor, ..._] => div_err([text("Expected a constructor")])
  | _ =>
    switch (Mark.highest(marks)) {
    | None => div_err([text("(internal) pattern error but no pat syn mark")])
    | Some(m) =>
      div_err(
        core_mark_err_view(
          ~globals,
          ~show_type_colon,
          ~inferred_label,
          ~introduced_labels,
          ~lifted_ty,
          ~ctx,
          ~ana,
          cls,
          m,
        ),
      )
    }
  };
};

let pat_view =
    (
      ~globals,
      ~show_type_colon=true,
      cls: Cls.t,
      message: Message.t,
      info: Info.pat,
    ) => {
  let lifted_ty =
    switch (info.label_inference) {
    | Some(SingletonLabelInference(_)) => Some(info.ty)
    | _ => None
    };
  let inferred_label = info.inferred_label;
  let introduced_labels =
    switch (info.label_inference) {
    | Some(MultiLabelInference({introduced_labels, _})) => introduced_labels
    | Some(SingletonLabelInference({label, pre_labeled_info})) =>
      [label] @ automatic_inserted_labels_pat(Some(pre_labeled_info))
    | _ => []
    };

  let marks = info.marks;
  marks != []
    ? pat_marks_err_view(~globals, ~show_type_colon, cls, marks, info)
    : {
      let ok =
        switch (message) {
        | Pat(Default) => Message.Syn(info.elab_syn_ty)
        | Pat(Common(ok)) => ok
        | Exp(_)
        | TypOk(_)
        | TPatOk(_) =>
          failwith("CursorInspector.pat_view: expected Message.Pat(...)")
        };
      let ok_view =
        common_ok_view(
          ~globals,
          ~ctx=info.ctx,
          ~show_type_colon,
          ~lifted_ty,
          ~reordered=
            switch (info.label_inference) {
            | Some(MultiLabelInference({reordered, _})) => reordered
            | _ => false
            },
          ~introduced_labels,
          ~inferred_label,
          ~label_sort=info.label_sort,
          cls,
          ok,
        );
      warn_or_ok_view(~globals, ~ctx=info.ctx, info.warnings, ok_view);
    };
};

let typ_view =
    (
      ~globals: Globals.t,
      ~ctx: Ctx.t,
      cls: Cls.t,
      ~marks: list(Mark.t),
      ~message: option(Message.t),
      ~warnings: list(Warning.list_item),
    )
    : Node.t =>
  switch (marks) {
  | [] =>
    switch (message) {
    | Some(TypOk(o)) =>
      warn_or_ok_view(
        ~globals,
        ~ctx,
        warnings,
        typ_ok_view(~globals, ~ctx, cls, o),
      )
    | Some(Pat(_) | Exp(_) | TPatOk(_)) =>
      div_err([text("(internal) expected TypOk")])
    | None => div_err([text("(internal) missing type ok payload")])
    }
  | ms =>
    switch (Mark.highest(ms)) {
    | Some(m) => div_err(typ_mark_err_view(~globals, ~ctx, m))
    | None => div_err([text("(internal) missing type mark")])
    }
  };

let mod_view =
    (
      ~globals,
      ~ctx: Ctx.t,
      cls: Cls.t,
      ~user_term: Mod.t,
      ~marks: list(Mark.t),
      ~ty: option(Typ.t),
    )
    : Node.t =>
  switch (Mark.highest(marks)) {
  | Some(InexhaustiveMatch(_, example)) =>
    div_err(inexhaustive_view(~globals, Cls.show(cls), example))
  | Some(_) => div_err([text("Type error")])
  | None =>
    /* The member the item declares, `x : Int` or `T = Bool`; an item
       binding a pattern that is not a name shows its class instead (the
       term view already names the class). */
    let subject =
      switch (user_term.term) {
      | ModType({term: Var(name), _}, _) => code(TyVar.written(name))
      | _ =>
        switch (Option.bind(Mod.binder(user_term), ~f=Pat.is_var)) {
        | Some(name) => code(name)
        | None => text(Cls.show(cls))
        }
      };
    switch (user_term.term, ty) {
    | (_, None) => div_ok([subject])
    | (ModType(_), Some(ty)) =>
      div_ok([subject, text("="), view_type(~globals, ~ctx, ty)])
    | (_, Some(ty)) =>
      div_ok([subject, text(":"), view_type(~globals, ~ctx, ty)])
    };
  };

let tpat_view =
    (
      ~globals: Globals.t,
      ~ctx: Ctx.t,
      _: Cls.t,
      ~marks: list(Mark.t),
      ~message: option(Message.t),
      ~warnings: list(Warning.list_item),
    )
    : Node.t => {
  let view_type = view_type(~globals, ~ctx);
  switch (marks) {
  | [] =>
    switch (message) {
    | Some(TPatOk(Message.Empty)) =>
      div_ok([text("Fillable with a new alias")])
    | Some(TPatOk(Var(name))) =>
      warn_or_ok_view(
        ~globals,
        ~ctx,
        warnings,
        [ContextInspector.alias_view(name)],
      )
    | Some(Pat(_) | Exp(_) | TypOk(_)) =>
      div_err([text("(internal) expected TPatOk")])
    | None => div_err([text("(internal) missing tpat ok payload")])
    }
  | ms =>
    switch (Mark.highest(ms)) {
    | None => div_err([text("(internal) missing type pattern mark")])
    | Some(m) =>
      switch (m) {
      | TPatNotAVar(NotCapitalized) =>
        div_err([text("Must begin with a capital letter")])
      | TPatNotAVar(Other) => div_err([text("Expected an alias")])
      | TPatShadowsType(name, BaseTyp) =>
        div_err([
          text("Can't shadow base type"),
          view_type(Var(TyVar.of_written(name)) |> Typ.fresh),
        ])
      | TPatShadowsType(name, TyAlias) =>
        div_err([
          text("Can't shadow existing alias"),
          view_type(Var(TyVar.of_written(name)) |> Typ.fresh),
        ])
      | TPatShadowsType(name, TyVar) =>
        div_err([
          text("Can't shadow existing type variable"),
          view_type(Var(TyVar.of_written(name)) |> Typ.fresh),
        ])
      | _ => div_err([text("Type pattern error")])
      }
    }
  };
};

/* A signature item: the member it declares, as a module item shows its
   own, or the error the signature attributes to it. */
let sig_view =
    (
      ~globals,
      ~ctx: Ctx.t,
      cls: Cls.t,
      ~marks: list(Mark.t),
      ~member: option(Sig.member),
    )
    : Node.t =>
  switch (Mark.highest(marks)) {
  | None =>
    switch (member) {
    | Some(Val(name, ty)) =>
      div_ok([code(name), text(":"), view_type(~globals, ~ctx, ty)])
    | Some(TypeManifest(name, ty)) =>
      div_ok([code(name), text("="), view_type(~globals, ~ctx, ty)])
    | Some(TypeAbstract(name)) =>
      div_ok([code(name), text("is abstract")])
    | None => div_ok([text(cls |> Cls.show)])
    }
  | Some(SigDuplicateMember(member)) =>
    let (kind, name) =
      switch (member) {
      | Val(name, _) => ("Member ", name)
      | TypeManifest(name, _)
      | TypeAbstract(name) => ("Type member ", name)
      };
    div_err([
      text(kind),
      code(name),
      text(" is declared more than once in this signature"),
    ]);
  | Some(SigLetNotAName) =>
    div_err([
      text("Not a member name: a signature declares members one at a time"),
    ])
  | Some(_) => div_err([text("Signature error")])
  };

let view_of_info = (~globals, ci): list(Node.t) => {
  let wrapper = status_view => [term_view(~globals, ci), status_view];
  switch (ci) {
  | Secondary(_) => wrapper(div([]))
  | InfoMod({cls, user_term, marks, ty, ctx, _}) =>
    wrapper(mod_view(~globals, ~ctx, cls, ~user_term, ~marks, ~ty))
  | InfoSig({cls, marks, member, ctx, _}) =>
    wrapper(sig_view(~globals, ~ctx, cls, ~marks, ~member))
  | InfoMPat({cls, _}) => wrapper(div_ok([text(cls |> Cls.show)]))
  | InfoExp({cls, message, _} as ie) =>
    wrapper(exp_view(~globals, cls, message, ie))
  | InfoPat({cls, message, _} as ip) =>
    wrapper(pat_view(~globals, cls, message, ip))
  | InfoTyp({cls, marks, message, ctx, warnings, _}) =>
    wrapper(typ_view(~globals, ~ctx, cls, ~marks, ~message, ~warnings))
  | InfoTPat({cls, marks, message, ctx, warnings, _}) =>
    wrapper(tpat_view(~globals, ~ctx, cls, ~marks, ~message, ~warnings))
  | InfoDrv(ci) => wrapper(DrvCursorInspector.drv_view(~globals, ci))
  };
};

let inspector_view = (~globals: Globals.t, ci): Node.t =>
  div(
    ~attrs=[
      Attr.id("cursor-inspector"),
      clss([
        Info.is_error(ci)
          ? errc
          : Info.is_warning(ci) && globals.settings.core.display_warnings
              ? warnc : okc,
      ]),
    ],
    view_of_info(~globals, ci),
  );

let projector_error_inspector =
    (
      ~globals: Globals.t,
      ci: Language.Info.t,
      err: Haz3lcore.ProjectorBase.error,
    ) =>
  div(
    ~attrs=[Attr.id("cursor-inspector"), clss([errc])],
    [
      term_view(~globals, ~force_error=true, ci),
      div_err([text(err.message)]),
    ],
  );

let info_for_view = (~quiver: bool, cursor: Cursor.cursor('action)) =>
  switch (
    quiver && !cursor.editor_read_only
      ? Lazy.force(cursor.implied_hole) : None
  ) {
  | Some(_) as info => info
  | None => cursor.info
  };

let view = (~globals: Globals.t, cursor: Cursor.cursor(Editors.Update.t)) => {
  let bar_view = div(~attrs=[Attr.id("bottom-bar")]);
  let err_view = err =>
    bar_view([
      div(
        ~attrs=[Attr.id("cursor-inspector"), clss(["no-info"])],
        [div(~attrs=[clss(["icon"])], [Icons.magnify]), text(err)],
      ),
    ]);
  /* Look up projector error for the indicated piece */
  let projector_err =
    switch (cursor.indicated_piece, cursor.editor) {
    | (Some(Projector({id, kind, _})), Some(editor)) =>
      switch (Id.Map.find_opt(id, editor.syntax.projector_errors)) {
      | Some(err) => Some((kind, err))
      | None => None
      }
    | _ => None
    };
  switch (info_for_view(~quiver=globals.settings.quiver, cursor)) {
  | _ when !globals.settings.core.statics => div_empty
  | None => err_view("Whitespace or Comment")
  | Some(ci) =>
    /* Show projector error instead of normal status,
     * unless there's a statics error (which takes priority) */
    switch (projector_err) {
    | Some((_, err)) when !Info.is_error(ci) =>
      bar_view([projector_error_inspector(~globals, ci, err)])
    | _ => bar_view([inspector_view(~globals, ci)])
    }
  };
};
