open StaticsTerms;
open StaticsBase;

// TODO[Matt]: I'm not sure I've gotten elaboration right on here.

type tuple_type = list(Ty.entry);

// Constants and helper functions
let unknown = Unknown(Internal) |> Ty.temp;
let syn = Unknown(SynSwitch) |> Ty.temp;
/* Build the elab `Ap` for a builtin call, preserving the source `Ap`'s
   annotation. The probe pipeline keys targets by the user_term ids stored
   in info_map, while the evaluator looks up those targets by the elab
   term's id; a fresh id here would cause the lookup to miss and probes
   on builtin calls would never fire. */
let mk_builtin_ap_elab =
    (~annotation: IdTagged.IdTag.t, fn_info: Info.exp, arg_elab: Elab.Exp.t)
    : Elab.Exp.t => {
  term: Ap(Forward, fn_info.elab_term, arg_elab),
  annotation: IdTag.Internal.of_tag(annotation),
};

let append_marks_for_term = append_mark_exp;

let extract_labels = (entries: tuple_type) =>
  List.filter_map(~f=Ty.label_name, entries);

let get_tuple_label = (tuple: tuple_type, label: LabelName.t): Ty.t =>
  Ty.find_entry(label, tuple) |> Option.value(~default=unknown);

type extract_result =
  | Success(list(Ty.entry))
  | Unknown // Type is unknown
  | Failure; // Type is wrong

// Generic argument analysis
let analyze_argument =
    (
      module S: ExpressionStatics,
      ~ctx,
      ~error_override: Mark.t,
      ~extract_entries,
      m,
      arg,
    ) => {
  open S;
  let (arg_info, _, m) = uexp_to_info_map(~ctx, ~ana=syn, arg, m);

  switch (extract_entries(Ty.normalize(ctx, arg_info.ty))) {
  | Success(entries) => (Some(entries), arg_info, m)
  | Unknown => (None, arg_info, m)
  | Failure =>
    let m = append_mark_exp(m, arg_info.user_term, [error_override]);
    (None, arg_info, m);
  };
};

let analyze_tuple_argument = (module S: ExpressionStatics, ~ctx, m, tup) => {
  analyze_argument(
    (module S),
    ~ctx,
    ~error_override=BuiltinError(ArgumentMustBeTuple),
    ~extract_entries=
      typ =>
        switch (typ.term) {
        | Prod(entries) => Success(entries)
        | Unknown(_) => Unknown
        | _ => Failure
        },
    m,
    tup,
  );
};

let analyze_table_argument = (module S: ExpressionStatics, ~ctx, m, table) => {
  analyze_argument(
    (module S),
    ~ctx,
    ~error_override=BuiltinError(ArgumentMustBeListOfTuples),
    ~extract_entries=
      typ =>
        switch (typ.term) {
        | List({term: Prod(entries), _}) => Success(entries)
        | List({term: Unknown(_), _}) => Unknown
        | Unknown(_) => Unknown
        | _ => Failure
        },
    m,
    table,
  );
};

/* Analyze an expression in label position and mark label-sort metadata. */
let analyze_label_to_info_map =
    (module S: ExpressionStatics, ~ctx, labmode: Ty.t, label: Exp.t, m: Map.t) => {
  let lab_name =
    switch (label.term) {
    | LabelLit(lab) => Some(lab)
    | EmptyHole
    | _ => None
    };
  let (i, i_elab, m) = S.uexp_to_info_map(~ctx, ~ana=labmode, label, m);
  let m =
    switch (label.term) {
    | LabelLit(name) =>
      /* `uexp_to_info_map` defaults LabelLit(name) to UnexpectedLabelSort with
         elab_syn_ty=Unknown(Internal) because most occurrences of a bare label
         are wrong. In label position, the correct self type is Label(name);
         clear the mark AND patch the synthesized type so the cursor inspector
         shows Label(name) rather than Unknown(Internal). */
      let m = set_marks_exp(m, label, []);
      patch_elab_syn_ty_exp(m, label, Label(name) |> Ty.temp);
    | EmptyHole => m
    | _ => append_mark_exp(m, label, [BadLabel(Exp(label))])
    };
  (lab_name, i, i_elab, m);
};

let labels_to_info_map =
    (
      module S: ExpressionStatics,
      ~ctx: Ctx.t,
      ~expected_labels: option(list(LabelName.t))=?,
      labs: list(Exp.t),
      m: Map.t,
    )
    : (list((option(LabelName.t), Elab.Exp.t)), Map.t) => {
  List.fold(
    labs,
    ~init=([], m),
    ~f=(
         (labels: list((option(LabelName.t), Elab.Exp.t)), m: Map.t),
         label,
       ) => {
      let (lab_name, lab_info, lab_elab, m) =
        analyze_label_to_info_map((module S), ~ctx, syn, label, m);
      /* If expected_labels provided and this label isn't in the set,
         patch as InvalidLabel and suppress the label name */
      let (lab_name, m) =
        switch (label.term, expected_labels, lab_name) {
        | (LabelLit(name), Some(expected), _)
            when !List.mem(expected, name, ~equal=LabelName.equal) =>
          let m =
            set_marks_exp(
              m,
              lab_info.user_term,
              lab_info.marks @ [InvalidLabel(name, expected)],
            );
          (None, m);
        | _ => (lab_name, m)
        };
      (labels @ [(lab_name, lab_elab)], m);
    },
  );
};

// Common fallback for invalid arguments
let invalid_args_fallback =
    (
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~ctx,
      ~fn_info: Info.exp,
      ~error,
      m,
      arg,
    ) => {
  S.(
    let (arg_info, arg_elab, m) = uexp_to_info_map(~ctx, ~ana=syn, arg, m);
    add(
      ~elab_term=mk_builtin_ap_elab(~annotation, fn_info, arg_elab),
      ~elab_syn_ty=unknown,
      ~marks=[error],
      ~co_ctx=CoCtx.union([fn_info.co_ctx, arg_info.co_ctx]),
      m,
    );
  );
};

// Generic tuple operation handler
let handle_tuple_operation =
    (
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~fn_info: Info.exp,
      ~ancestors: list(Id.t),
      ~ctx: Ctx.t,
      ~compute_result_type,
      m: Map.t,
      arg: Exp.t,
    ) => {
  S.(
    switch (arg.term) {
    | Tuple([tup, ...labs]) when List.length(labs) > 0 =>
      let (tup, labs) = (
        TupleEntry.value(tup),
        List.map(~f=TupleEntry.value, labs),
      );
      /* Ensure all source tuple nodes get baseline info entries before
         specialized builtin tuple/label analysis rewrites parts of the arg. */
      let (_, arg_elab, m) = uexp_to_info_map(~ctx, ~ana=syn, arg, m);
      let (labeled_tup_info: option(tuple_type), tup_info, m: Map.t) =
        analyze_tuple_argument((module S), ~ctx, m, tup);

      let expected_labels = Option.map(~f=extract_labels, labeled_tup_info);
      let (labels, m) =
        labels_to_info_map((module S), ~ctx, ~expected_labels?, labs, m)
        |> (((labels, m)) => (List.map(~f=fst, labels), m));

      let args_typ =
        Ty.prod([tup_info.ty] @ List.map(~f=__ => unknown, labs));

      let m =
        Map.add_info(
          arg.annotation.ids,
          InfoExp({
            cls: Cls.Exp(Exp.cls_of_term(arg.term)),
            elab_syn_ty: args_typ,
            marks: [],
            ty: fixed_typ(ctx, syn, args_typ),
            ana: syn,
            message: Message.Exp(Message.Default),
            warnings: [],
            ctx,
            co_ctx: CoCtx.empty,
            probe_targets: SubexpProbeTargets.empty,
            ancestors,
            user_term: arg,
            elab_term: arg_elab,
            label_inference: None,
            inferred_label: None,
          }),
          m,
        );

      let result_type = compute_result_type(labeled_tup_info, labels);
      add(
        ~elab_term=mk_builtin_ap_elab(~annotation, fn_info, arg_elab),
        ~elab_syn_ty=result_type,
        ~marks=[],
        ~co_ctx=CoCtx.union([fn_info.co_ctx, tup_info.co_ctx]),
        m,
      );
    | _ =>
      invalid_args_fallback(
        (module S),
        ~annotation,
        ~ctx,
        ~fn_info,
        ~error=BuiltinError(AtLeast2Arguments),
        m,
        arg,
      )
    }
  );
};

let project_labels_statics =
    (
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~fn_info: Info.exp,
      ~ancestors: list(Id.t),
      ~ctx: Ctx.t,
      m: Map.t,
      arg: Exp.t,
    ) => {
  handle_tuple_operation(
    (module S),
    ~annotation,
    ~fn_info,
    ~ancestors,
    ~ctx,
    ~compute_result_type=
      (labeled_tup_info, labels) => {
        let val_types =
          List.map(
            ~f=
              (optional_lab: option(LabelName.t)) => {
                Util.OptUtil.map2(
                  get_tuple_label,
                  labeled_tup_info,
                  optional_lab,
                )
                |> Option.value(~default=unknown)
              },
            labels,
          );
        Ty.prod(val_types);
      },
    m,
    arg,
  );
};

let select_labels_statics =
    (
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~fn_info: Info.exp,
      ~ancestors: list(Id.t),
      ~ctx: Ctx.t,
      m: Map.t,
      arg: Exp.t,
    ) => {
  handle_tuple_operation(
    (module S),
    ~annotation,
    ~fn_info,
    ~ancestors,
    ~ctx,
    ~compute_result_type=
      (labeled_tup_info, labels) => {
        let val_types =
          List.map(labels, ~f=(optional_lab: option(LabelName.t)) => {
            Util.OptUtil.map2(
              (a, b) => Ty.labeled_entry(b, get_tuple_label(a, b)),
              labeled_tup_info,
              optional_lab,
            )
            |> Option.value(~default=TyBase.Unlabeled(unknown))
          });
        Prod(val_types) |> Ty.temp;
      },
    m,
    arg,
  );
};

let omit_labels_statics =
    (
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~fn_info: Info.exp,
      ~ancestors: list(Id.t),
      ~ctx: Ctx.t,
      m: Map.t,
      arg: Exp.t,
    ) => {
  handle_tuple_operation(
    (module S),
    ~annotation,
    ~fn_info,
    ~ancestors,
    ~ctx,
    ~compute_result_type=
      (labeled_tup_info, labels) => {
        let labels_to_drop = List.filter_map(~f=Fn.id, labels);
        switch (labeled_tup_info) {
        | None => unknown
        | Some(labeled_tup_info) =>
          let tys =
            List.filter(
              ~f=
                entry =>
                  switch (Ty.label_name(entry)) {
                  | Some(lab) =>
                    !List.mem(labels_to_drop, lab, ~equal=LabelName.equal)
                  | None => true
                  },
              labeled_tup_info,
            );
          Prod(tys) |> Ty.temp;
        };
      },
    m,
    arg,
  );
};

let group_by_label_statics =
    (
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~fn_info: Info.exp,
      ~ancestors: list(Id.t),
      ~ctx: Ctx.t,
      m: Map.t,
      arg: Exp.t,
    ) => {
  S.(
    switch (arg.term) {
    | Tuple([table, pivot_label]) =>
      let (table, pivot_label) = (
        TupleEntry.value(table),
        TupleEntry.value(pivot_label),
      );
      let (_, arg_elab, m) = uexp_to_info_map(~ctx, ~ana=syn, arg, m);
      let (row_info: option(tuple_type), table_info, m) =
        analyze_table_argument((module S), ~ctx, m, table);

      let expected_labels = Option.map(~f=extract_labels, row_info);
      let (label, _, _, m) =
        analyze_label_to_info_map((module S), ~ctx, syn, pivot_label, m);
      let m =
        switch (pivot_label.term, expected_labels) {
        | (LabelLit(name), Some(expected))
            when !List.mem(expected, name, ~equal=LabelName.equal) =>
          append_mark_exp(m, pivot_label, [InvalidLabel(name, expected)])
        | _ => m
        };

      let m =
        Map.add_info(
          arg.annotation.ids,
          InfoExp({
            cls: Cls.Exp(Exp.cls_of_term(arg.term)),
            elab_syn_ty:
              Prod([Unlabeled(table_info.ty), Unlabeled(unknown)])
              |> Ty.temp,
            marks: [],
            ty:
              fixed_typ(
                ctx,
                syn,
                Prod([Unlabeled(table_info.ty), Unlabeled(unknown)])
                |> Ty.temp,
              ),
            ana: syn,
            message: Message.Exp(Message.Default),
            warnings: [],
            ctx,
            co_ctx: CoCtx.empty,
            probe_targets: SubexpProbeTargets.empty,
            ancestors,
            user_term: arg,
            elab_term: arg_elab,
            label_inference: None,
            inferred_label: None,
          }),
          m,
        );

      let pivot_type =
        Util.OptUtil.map2(
          (entries: tuple_type, label: LabelName.t) =>
            Ty.find_entry(label, entries),
          row_info,
          label,
        )
        |> Option.join;

      let m =
        switch (pivot_type) {
        | Some(ty) when !Ty.is_consistent(ctx, ty, Ty.temp(Atom(String))) =>
          append_marks_for_term(
            m,
            pivot_label,
            [BuiltinError(PivotLabelIsNotString(ty))],
          )
        | _ => m
        };

      add(
        ~elab_term=mk_builtin_ap_elab(~annotation, fn_info, arg_elab),
        ~elab_syn_ty=unknown,
        ~marks=[],
        ~co_ctx=CoCtx.union([fn_info.co_ctx, table_info.co_ctx]),
        m,
      );
    | _ =>
      invalid_args_fallback(
        (module S),
        ~annotation,
        ~ctx,
        ~fn_info,
        ~error=BuiltinError(Exactly2Arguments),
        m,
        arg,
      )
    }
  );
};

let to_lvs_statics =
    (
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~fn_info: Info.exp,
      ~ancestors as _: list(Id.t),
      ~ctx: Ctx.t,
      m: Map.t,
      arg: Exp.t,
    ) => {
  open S;
  let (ty_in, ty_out) = MatchedTyp.arrow_tolerant(ctx, fn_info.ty);
  let (arg, _, m) = uexp_to_info_map(~ctx, ~ana=ty_in, arg, m);

  switch (Ty.normalize(ctx, arg.ty).term) {
  | Prod(entries) =>
    let entries = Util.OptUtil.traverse(Ty.match_tup_optional_label, entries);
    switch (entries) {
    | Some(entries) =>
      let val_typs = List.map(~f=snd, entries);
      let joined_typ =
        Util.OptUtil.fold_left_opt(
          (acc, t) => Ty.meet(ctx, acc, t),
          val_typs,
          unknown,
        )
        |> Option.value(~default=unknown);

      add(
        ~elab_term=mk_builtin_ap_elab(~annotation, fn_info, arg.elab_term),
        ~elab_syn_ty=
          Ty.list(
            Ty.temp(
              Prod([
                Ty.labeled_entry(
                  LabelName.of_literal("label"),
                  Ty.atom(String),
                ),
                Ty.labeled_entry(LabelName.of_literal("value"), joined_typ),
              ]),
            ),
          ),
        ~marks=[],
        ~co_ctx=CoCtx.union([fn_info.co_ctx, arg.co_ctx]),
        m,
      );
    | _ =>
      add(
        ~elab_term=mk_builtin_ap_elab(~annotation, fn_info, arg.elab_term),
        ~elab_syn_ty=ty_out,
        ~marks=[BuiltinError(ToLvsMissingLabelsOnTuple(ty_out))],
        ~co_ctx=CoCtx.union([fn_info.co_ctx, arg.co_ctx]),
        m,
      )
    };
  | Unknown(_) =>
    add(
      ~elab_term=mk_builtin_ap_elab(~annotation, fn_info, arg.elab_term),
      ~elab_syn_ty=ty_out,
      ~marks=[],
      ~co_ctx=CoCtx.union([fn_info.co_ctx, arg.co_ctx]),
      m,
    )
  | _ =>
    add(
      ~elab_term=mk_builtin_ap_elab(~annotation, fn_info, arg.elab_term),
      ~elab_syn_ty=ty_out,
      ~marks=[BuiltinError(ToLvsMissingLabelsOnTuple(ty_out))],
      ~co_ctx=CoCtx.union([fn_info.co_ctx, arg.co_ctx]),
      m,
    )
  };
};

let omit_all_labels_statics =
    (
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~fn_info: Info.exp,
      ~ancestors as _: list(Id.t),
      ~ctx: Ctx.t,
      m: Map.t,
      arg: Exp.t,
    ) => {
  S.(
    let (ty_in, ty_out) = MatchedTyp.arrow_tolerant(ctx, fn_info.ty);
    let (arg, _, m) = uexp_to_info_map(~ctx, ~ana=ty_in, arg, m);

    switch (Ty.normalize(ctx, arg.ty).term) {
    | Prod(entries) =>
      let entries = List.map(~f=Ty.value, entries);

      add(
        ~elab_term=mk_builtin_ap_elab(~annotation, fn_info, arg.elab_term),
        ~elab_syn_ty=Ty.prod(entries),
        ~marks=[],
        ~co_ctx=CoCtx.union([fn_info.co_ctx, arg.co_ctx]),
        m,
      );
    | Unknown(_) =>
      add(
        ~elab_term=mk_builtin_ap_elab(~annotation, fn_info, arg.elab_term),
        ~elab_syn_ty=ty_out,
        ~marks=[],
        ~co_ctx=CoCtx.union([fn_info.co_ctx, arg.co_ctx]),
        m,
      )
    | _ =>
      add(
        ~elab_term=mk_builtin_ap_elab(~annotation, fn_info, arg.elab_term),
        ~elab_syn_ty=unknown,
        ~marks=[BuiltinError(ArgumentMustBeTuple)],
        ~co_ctx=CoCtx.union([fn_info.co_ctx, arg.co_ctx]),
        m,
      )
    };
  );
};

let validate_label_arguments =
    (
      module S: ExpressionStatics,
      ~ctx: Ctx.t,
      ~expected_labels: option(list(LabelName.t))=?,
      args: list(Exp.t),
      m: Map.t,
    )
    : (list((option(LabelName.t), Elab.Exp.t)), Map.t) => {
  labels_to_info_map((module S), ~ctx, ~expected_labels?, args, m);
};

let analyze_args_syn =
    (module S: ExpressionStatics, ~ctx: Ctx.t, args, m: Map.t) =>
  map_m(
    (arg, m) =>
      S.uexp_to_info_map(~ctx, ~ana=syn, arg, m)
      |> (((info, elab, m)) => ((info, elab), m)),
    args,
    m,
  );

let custom_statics_deferred_ap =
    (
      ~elab_term: list(Elab.Exp.t) => Elab.Exp.t,
      ~ctx: Ctx.t,
      ~ancestors as _: list(Id.t),
      ~fn_info: Info.exp,
      kind: Ctx.custom_statics,
      module S: ExpressionStatics,
      m: Map.t,
      args: list(Exp.t),
    ) => {
  S.(
    switch (kind, args) {
    | (ProjectLabels | SelectLabels | OmitLabels, [tup, ...labels])
        when !List.is_empty(labels) =>
      let (tup_info, tup_elab, m) = uexp_to_info_map(~ctx, ~ana=syn, tup, m);
      let (labels, m) =
        validate_label_arguments((module S), ~ctx, labels, m);

      add(
        ~elab_term=elab_term([tup_elab, ...List.map(~f=snd, labels)]),
        ~elab_syn_ty=Arrow(unknown, unknown) |> Ty.temp,
        ~marks=[],
        ~co_ctx=CoCtx.union([fn_info.co_ctx, tup_info.co_ctx]),
        m,
      );

    | (GroupByLabel, [table, pivot_label]) =>
      let (table_info, table_elab, m) =
        uexp_to_info_map(~ctx, ~ana=syn, table, m);
      let (pivot_label, m) =
        validate_label_arguments((module S), ~ctx, [pivot_label], m);

      add(
        ~elab_term=elab_term([table_elab, ...List.map(~f=snd, pivot_label)]),
        ~elab_syn_ty=unknown,
        ~marks=[],
        ~co_ctx=CoCtx.union([fn_info.co_ctx, table_info.co_ctx]),
        m,
      );

    | (ToLvs | OmitAllLabels, [arg]) =>
      let (arg_info, arg_elab, m) = uexp_to_info_map(~ctx, ~ana=syn, arg, m);

      add(
        ~elab_term=elab_term([arg_elab]),
        ~elab_syn_ty=unknown,
        ~marks=[],
        ~co_ctx=CoCtx.union([fn_info.co_ctx, arg_info.co_ctx]),
        m,
      );

    // Arity error cases
    | (ProjectLabels | SelectLabels | OmitLabels, [])
    | (ProjectLabels | SelectLabels | OmitLabels, [_]) =>
      let (analyzed, m) = analyze_args_syn((module S), ~ctx, args, m);
      let args_info = List.map(~f=fst, analyzed);
      let combined_co_ctx =
        List.fold_left(
          ~f=(acc, info) => CoCtx.union([acc, Info.exp_co_ctx(info)]),
          ~init=fn_info.co_ctx,
          args_info,
        );

      add(
        ~elab_term=elab_term(List.map(~f=snd, analyzed)),
        ~elab_syn_ty=unknown,
        ~marks=[BuiltinError(AtLeast2Arguments)],
        ~co_ctx=combined_co_ctx,
        m,
      );

    | (GroupByLabel, [])
    | (GroupByLabel, [_])
    | (GroupByLabel, [_, _, ..._]) =>
      let (analyzed, m) = analyze_args_syn((module S), ~ctx, args, m);
      let args_info = List.map(~f=fst, analyzed);
      let combined_co_ctx =
        List.fold_left(
          ~f=(acc, info) => CoCtx.union([acc, Info.exp_co_ctx(info)]),
          ~init=fn_info.co_ctx,
          args_info,
        );

      add(
        ~elab_term=elab_term(List.map(~f=snd, analyzed)),
        ~elab_syn_ty=unknown,
        ~marks=[BuiltinError(Exactly2Arguments)],
        ~co_ctx=combined_co_ctx,
        m,
      );

    // Fallback for other cases (including to_lvs/omit_all_labels with wrong arity)
    | _ =>
      let (analyzed, m) = analyze_args_syn((module S), ~ctx, args, m);
      let args_info = List.map(~f=fst, analyzed);
      let combined_co_ctx =
        List.fold_left(
          ~f=(acc, info) => CoCtx.union([acc, Info.exp_co_ctx(info)]),
          ~init=fn_info.co_ctx,
          args_info,
        );

      let ty_in' =
        List.filter(~f=e => Exp.is_deferral(e), args)
        |> List.map(~f=_ => unknown)
        |> Ty.prod;

      add(
        ~elab_term=elab_term(List.map(~f=snd, analyzed)),
        ~elab_syn_ty=Arrow(ty_in', unknown) |> Ty.temp,
        ~marks=[],
        ~co_ctx=combined_co_ctx,
        m,
      );
    }
  );
};

let custom_statics_ap = (kind: Ctx.custom_statics) => {
  switch (kind) {
  | ProjectLabels => project_labels_statics
  | GroupByLabel => group_by_label_statics
  | ToLvs => to_lvs_statics
  | SelectLabels => select_labels_statics
  | OmitLabels => omit_labels_statics
  | OmitAllLabels => omit_all_labels_statics
  };
};
