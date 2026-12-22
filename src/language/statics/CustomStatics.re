open StaticsBase;

// TODO[Matt]: I'm not sure I've gotten elaboration right on here.

type tuple_type = list(TupleEntry.t(Typ.t));

// Constants and helper functions
let unknown = Unknown(Internal) |> Typ.temp;
let syn = Unknown(SynSwitch) |> Typ.temp;
/* Build the elab `Ap` for a builtin call, preserving the source `Ap`'s
   annotation. The probe pipeline keys targets by the user_term ids stored
   in info_map, while the evaluator looks up those targets by the elab
   term's id; a fresh id here would cause the lookup to miss and probes
   on builtin calls would never fire. */
let mk_builtin_ap_elab =
    (~annotation: IdTagged.IdTag.t, fn_info: Info.exp, arg_elab: Exp.t): Exp.t => {
  term: Ap(Forward, fn_info.elab_term, arg_elab),
  annotation,
};

let append_marks_for_term = append_mark_exp;

/* A tuple's labels, if they are all known: an open entry may have any */
let extract_labels = (entries: tuple_type): option(list(string)) =>
  List.exists(entries, ~f=Typ.is_open_entry)
    ? None : Some(List.filter_map(~f=TupleEntry.known_label_name, entries));

let get_tuple_label = (tuple: tuple_type, label: string): Typ.t =>
  TupleEntry.find(label, tuple) |> Option.value(~default=unknown);

type extract_result =
  | Success(list(TupleEntry.t(Typ.t)))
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

  switch (extract_entries(Typ.normalize(ctx, arg_info.elab_syn_ty))) {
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
        | List({ term: Prod(entries), _ }) => Success(entries)
        | List({ term: Unknown(_), _ }) => Unknown
        | Unknown(_) => Unknown
        | _ => Failure
        },
    m,
    table,
  );
};

/* Analyze an expression in label position and mark label-sort metadata;
   the label's name if it is a label literal. */
let analyze_label_to_info_map =
    (
      module S: ExpressionStatics,
      ~ctx,
      labmode: Typ.t,
      label: Exp.t,
      m: Map.t,
    )
    : (option(string), Map.t) => {
  let (_, _, m) = S.uexp_to_info_map(~ctx, ~ana=labmode, label, m);
  switch (label.term) {
  | LabelLit(name) =>
    /* `uexp_to_info_map` defaults LabelLit(name) to UnexpectedLabelSort with
       elab_syn_ty=Unknown(Internal) because most occurrences of a bare label
       are wrong. In label position, the correct self type is Label(name);
       clear the mark AND patch the synthesized type so the cursor inspector
       shows Label(name) rather than Unknown(Internal). */
    let m = set_marks_exp(m, label, []);
    (Some(name), patch_syn_tys_exp(m, label, Label(name) |> Typ.temp));
  | EmptyHole => (None, m)
  | Invalid(_)
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | DeferredAp(_)
  | Undefined
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | TypAp(_)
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
  | TupleExtension(_)
  | Match(_)
  | Dot(_)
  | LivelitName(_)
  | Fun(_)
  | TypFun(_)
  | Use(_)
  | BuiltinFun(_)
  | Parens(_)
  | Projector(_)
  | Asc(_)
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Tuple(_)
  | Constructor(_)
  | Ap(_)
  | Module(_)
  | ModuleExp(_) => (
      None,
      append_mark_exp(m, label, [BadLabel(Exp(label))]),
    )
  };
};

let labels_to_info_map =
    (
      module S: ExpressionStatics,
      ~ctx: Ctx.t,
      ~expected_labels: option(list(string))=?,
      labs: list(Exp.t),
      m: Map.t,
    )
    : (list(option(string)), Map.t) => {
  List.fold(
    labs,
    ~init=([], m),
    ~f=((labels: list(option(string)), m: Map.t), label) => {
      let (lab_name, m) =
        analyze_label_to_info_map((module S), ~ctx, syn, label, m);
      /* If expected_labels provided and this label isn't in the set,
         mark it InvalidLabel and suppress the label name */
      let (lab_name, m) =
        switch (lab_name, expected_labels) {
        | (Some(name), Some(expected))
            when !List.mem(expected, name, ~equal=String.equal) => (
            None,
            append_mark_exp(m, label, [InvalidLabel(name, expected)]),
          )
        | (Some(_), Some(_))
        | (Some(_), None)
        | (None, Some(_) | None) => (lab_name, m)
        };
      (labels @ [lab_name], m);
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

/* The label builtins that take several arguments read them by position.
   A written label on one is reported on the label, and the argument is
   still read by position so the rest of the call is checked; evaluation
   leaves such a call indeterminate. */
let positional_arguments =
    (entries: list(TupleEntry.t(Exp.t))): list(Exp.t) =>
  List.map(~f=TupleEntry.value, entries);

/* No label is expected on an argument. That is all a label is marked for, also
   where the general label check marked it already, as a repeated one, say: one
   error per label (2782/F40) */
let mark_argument_labels =
    (entries: list(TupleEntry.t(Exp.t)), m: Map.t): Map.t =>
  List.fold(entries, ~init=m, ~f=(m, entry) =>
    switch (entry) {
    | Labeled(_, { term: Label(name), _ } as l, _) =>
      set_marks_label(m, l, [InvalidLabel(name, [])])
    | Labeled(
        _,
        { term: ExplicitNonlabel | EmptyHole | Invalid(_) | MultiHole(_), _ },
        _,
      )
    | Unlabeled(_) => m
    }
  );

/* to_lvs and omit_all_labels take one argument, which may be a labeled
   singleton tuple such as (x=(a=1)) */
let takes_positional_arguments: Ctx.custom_statics => bool =
  fun
  | ProjectLabels
  | SelectLabels
  | OmitLabels
  | GroupByLabel => true
  | ToLvs
  | OmitAllLabels => false;

let mark_argument_labels_of =
    (kind: Ctx.custom_statics, entries: list(TupleEntry.t(Exp.t)), m: Map.t)
    : Map.t =>
  takes_positional_arguments(kind) ? mark_argument_labels(entries, m) : m;

let argument_entries = (arg: Exp.t): option(list(TupleEntry.t(Exp.t))) =>
  switch (arg.term) {
  | Tuple(entries) => Some(entries)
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
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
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
  | ModuleExp(_)
  | Parens(_)
  | Projector(_) => None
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
      /* Marks on the label arguments beyond each one's own */
      ~mark_labels=(_, _, m) => m,
      m: Map.t,
      arg: Exp.t,
    ) => {
  S.(
    let entries = argument_entries(arg);
    switch (Option.map(~f=positional_arguments, entries)) {
    | Some([tup, lab, ...labs]) =>
      let labs = [lab, ...labs];
      /* Ensure all source tuple nodes get baseline info entries before
         specialized builtin tuple/label analysis rewrites parts of the arg. */
      let (_, arg_elab, m) = uexp_to_info_map(~ctx, ~ana=syn, arg, m);
      let (labeled_tup_info: option(tuple_type), tup_info, m: Map.t) =
        analyze_tuple_argument((module S), ~ctx, m, tup);

      let expected_labels = Option.bind(labeled_tup_info, ~f=extract_labels);
      let (labels, m) =
        labels_to_info_map((module S), ~ctx, ~expected_labels?, labs, m);
      let m = mark_labels(labs, labels, m);

      let args_typ =
        Typ.to_product(
          [tup_info.elab_syn_ty] @ List.map(~f=__ => unknown, labs),
        );

      let m =
        Map.add_info(
          Exp.info_ids(arg),
          InfoExp({
            cls: Cls.Exp(Exp.cls_of_term(arg.term)),
            elab_syn_ty: args_typ,
            syn_ty: args_typ,
            marks: [],
            ana: syn,
            message: Message.Exp(Message.Default),
            warnings: [],
            ctx,
            co_ctx: CoCtx.empty,
            probe_targets: SubexpProbeTargets.empty,
            ancestors,
            user_term: arg,
            elab_term: arg,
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
    | Some([])
    | Some([_])
    | None =>
      invalid_args_fallback(
        (module S),
        ~annotation,
        ~ctx,
        ~fn_info,
        ~error=BuiltinError(AtLeast2Arguments),
        m,
        arg,
      )
    };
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
              (optional_lab: option(string)) => {
                Option.map2(
                  labeled_tup_info,
                  optional_lab,
                  ~f=get_tuple_label,
                )
                |> Option.value(~default=unknown)
              },
            labels,
          );
        Typ.to_product(val_types);
      },
    m,
    arg,
  );
};

/* A repeated label gives select_labels a tuple with that label twice, which is
   marked and typed as a written one is: each time it is repeated
   (LabeledTupleStaticsHelpers.repeated_labels), and unknown
   (Typ.remove_duplicate_labels) */
let mark_duplicate_labels =
    (labs: list(Exp.t), labels: list(option(string)), m: Map.t): Map.t => {
  let (_, m) =
    List.fold2_exn(
      labs, labels, ~init=(String.Set.empty, m), ~f=((seen, m), lab, label) =>
      switch (label) {
      | Some(name) when Set.mem(seen, name) => (
          seen,
          append_mark_exp(
            m,
            lab,
            [DuplicateLabel(name, Label(name) |> Typ.temp)],
          ),
        )
      | Some(name) => (Set.add(seen, name), m)
      | None => (seen, m)
      }
    );
  m;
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
          List.map(labels, ~f=(optional_lab: option(string)) => {
            Option.map2(labeled_tup_info, optional_lab, ~f=(a, b) =>
              Typ.labeled_entry(b, get_tuple_label(a, b))
            )
            |> Option.value(~default=Grammar.Unlabeled(unknown))
          });
        let duplicate_labels =
          LabeledTuple.get_duplicate_labels(Typ.get_label, val_types);
        Prod(Typ.remove_duplicate_labels(~duplicate_labels, val_types))
        |> Typ.temp;
      },
    ~mark_labels=mark_duplicate_labels,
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
        let labels_to_drop = List.filter_opt(labels);
        switch (labeled_tup_info) {
        | None => unknown
        /* An open entry may be the one to drop */
        | Some(labeled_tup_info)
            when
              List.exists(labeled_tup_info, ~f=Typ.is_open_entry)
              && List.exists(labels_to_drop, ~f=label =>
                   Option.is_none(TupleEntry.find(label, labeled_tup_info))
                 ) => unknown
        | Some(labeled_tup_info) =>
          let tys =
            List.filter(
              ~f=
                entry =>
                  switch (TupleEntry.known_label_name(entry)) {
                  | Some(lab) =>
                    !List.mem(labels_to_drop, lab, ~equal=String.equal)
                  | None => true
                  },
              labeled_tup_info,
            );
          Prod(tys) |> Typ.temp;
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
    let entries = argument_entries(arg);
    switch (Option.map(~f=positional_arguments, entries)) {
    | Some([table, pivot_label]) =>
      let (_, arg_elab, m) = uexp_to_info_map(~ctx, ~ana=syn, arg, m);
      let (row_info: option(tuple_type), table_info, m) =
        analyze_table_argument((module S), ~ctx, m, table);

      let expected_labels = Option.bind(row_info, ~f=extract_labels);
      let (label, m) =
        analyze_label_to_info_map((module S), ~ctx, syn, pivot_label, m);
      let m =
        switch (label, expected_labels) {
        | (Some(name), Some(expected))
            when !List.mem(expected, name, ~equal=String.equal) =>
          append_mark_exp(m, pivot_label, [InvalidLabel(name, expected)])
        | (Some(_), Some(_) | None)
        | (None, Some(_) | None) => m
        };

      let m =
        Map.add_info(
          Exp.info_ids(arg),
          InfoExp({
            cls: Cls.Exp(Exp.cls_of_term(arg.term)),
            elab_syn_ty:
              Prod([Unlabeled(table_info.elab_syn_ty), Unlabeled(unknown)])
              |> Typ.temp,
            syn_ty:
              Prod([Unlabeled(table_info.syn_ty), Unlabeled(unknown)])
              |> Typ.temp,
            marks: [],
            ana: syn,
            message: Message.Exp(Message.Default),
            warnings: [],
            ctx,
            co_ctx: CoCtx.empty,
            probe_targets: SubexpProbeTargets.empty,
            ancestors,
            user_term: arg,
            elab_term: arg,
            label_inference: None,
            inferred_label: None,
          }),
          m,
        );

      let pivot_type =
        Option.map2(row_info, label, ~f=(entries: tuple_type, label: string) =>
          TupleEntry.find(label, entries)
        )
        |> Option.join;

      let m =
        switch (pivot_type) {
        | Some(ty) when !Typ.is_consistent(ctx, ty, Typ.temp(Atom(String))) =>
          append_marks_for_term(
            m,
            pivot_label,
            [BuiltinError(PivotLabelIsNotString(ty))],
          )
        | Some(_)
        | None => m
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
    };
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
  let (ty_in, ty_out) = MatchedTyp.arrow_tolerant(ctx, fn_info.elab_syn_ty);
  let (arg, _, m) = uexp_to_info_map(~ctx, ~ana=ty_in, arg, m);
  let arg_ty = refined_by_ana(arg);

  switch (Typ.normalize(ctx, arg_ty).term) {
  | Prod(entries) =>
    let entries =
      Util.OptUtil.traverse(Typ.match_tup_optional_label, entries);
    switch (entries) {
    | Some(entries) =>
      let val_typs = List.map(~f=snd, entries);
      let joined_typ =
        Util.OptUtil.fold_left_opt(
          (acc, t) => Typ.meet(ctx, acc, t),
          val_typs,
          unknown,
        )
        |> Option.value(~default=unknown);

      add(
        ~elab_term=mk_builtin_ap_elab(~annotation, fn_info, arg.elab_term),
        ~elab_syn_ty=
          IdTagged.FreshGrammar.Typ.(
            list(
              prod_entries([
                labeled("label", string()),
                labeled("value", joined_typ),
              ]),
            )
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
    let (ty_in, ty_out) =
      MatchedTyp.arrow_tolerant(ctx, fn_info.elab_syn_ty);
    let (arg, _, m) = uexp_to_info_map(~ctx, ~ana=ty_in, arg, m);
    let arg_ty = refined_by_ana(arg);

    switch (Typ.normalize(ctx, arg_ty).term) {
    | Prod(entries) =>
      let entries = List.map(~f=TupleEntry.value, entries);

      add(
        ~elab_term=mk_builtin_ap_elab(~annotation, fn_info, arg.elab_term),
        ~elab_syn_ty=Typ.to_product(entries),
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
      ~expected_labels: option(list(string))=?,
      args: list(Exp.t),
      m: Map.t,
    )
    : (list(option(string)), Map.t) => {
  labels_to_info_map((module S), ~ctx, ~expected_labels?, args, m);
};

let analyze_args_syn =
    (module S: ExpressionStatics, ~ctx: Ctx.t, args, m: Map.t) =>
  map_m(
    (arg, m) =>
      S.uexp_to_info_map(~ctx, ~ana=syn, arg, m)
      |> (((info, _, m)) => (info, m)),
    args,
    m,
  );

let custom_statics_deferred_ap =
    (
      ~elab_term: Exp.t,
      ~ctx: Ctx.t,
      ~ancestors as _: list(Id.t),
      ~fn_info: Info.exp,
      kind: Ctx.custom_statics,
      module S: ExpressionStatics,
      m: Map.t,
      entries: list(TupleEntry.t(Exp.t)),
    ) => {
  let args = positional_arguments(entries);
  let (info, elab, m) =
    S.(
      switch (kind, args) {
      | (ProjectLabels | SelectLabels | OmitLabels, [tup, ...labels])
          when !List.is_empty(labels) =>
        let (tup_info, _, m) = uexp_to_info_map(~ctx, ~ana=syn, tup, m);
        let (_, m) = validate_label_arguments((module S), ~ctx, labels, m);

        add(
          ~elab_term,
          ~elab_syn_ty=Arrow(unknown, unknown) |> Typ.temp,
          ~marks=[],
          ~co_ctx=CoCtx.union([fn_info.co_ctx, tup_info.co_ctx]),
          m,
        );

      | (GroupByLabel, [table, pivot_label]) =>
        let (table_info, _, m) = uexp_to_info_map(~ctx, ~ana=syn, table, m);
        let (_, m) =
          validate_label_arguments((module S), ~ctx, [pivot_label], m);

        add(
          ~elab_term,
          ~elab_syn_ty=unknown,
          ~marks=[],
          ~co_ctx=CoCtx.union([fn_info.co_ctx, table_info.co_ctx]),
          m,
        );

      | (ToLvs | OmitAllLabels, [arg]) =>
        let (arg_info, _, m) = uexp_to_info_map(~ctx, ~ana=syn, arg, m);

        add(
          ~elab_term,
          ~elab_syn_ty=unknown,
          ~marks=[],
          ~co_ctx=CoCtx.union([fn_info.co_ctx, arg_info.co_ctx]),
          m,
        );

      // Arity error cases
      | (ProjectLabels | SelectLabels | OmitLabels, [] | [_]) =>
        let (args_info, m) = analyze_args_syn((module S), ~ctx, args, m);
        let combined_co_ctx =
          List.fold_left(
            ~f=(acc, info) => CoCtx.union([acc, Info.exp_co_ctx(info)]),
            ~init=fn_info.co_ctx,
            args_info,
          );

        add(
          ~elab_term,
          ~elab_syn_ty=unknown,
          ~marks=[BuiltinError(AtLeast2Arguments)],
          ~co_ctx=combined_co_ctx,
          m,
        );

      | (GroupByLabel, [] | [_] | [_, _, _, ..._]) =>
        let (args_info, m) = analyze_args_syn((module S), ~ctx, args, m);
        let combined_co_ctx =
          List.fold_left(
            ~f=(acc, info) => CoCtx.union([acc, Info.exp_co_ctx(info)]),
            ~init=fn_info.co_ctx,
            args_info,
          );

        add(
          ~elab_term,
          ~elab_syn_ty=unknown,
          ~marks=[BuiltinError(Exactly2Arguments)],
          ~co_ctx=combined_co_ctx,
          m,
        );

      // Fallback for other cases (including to_lvs/omit_all_labels with wrong arity)
      | _ =>
        let (args_info, m) = analyze_args_syn((module S), ~ctx, args, m);
        let combined_co_ctx =
          List.fold_left(
            ~f=(acc, info) => CoCtx.union([acc, Info.exp_co_ctx(info)]),
            ~init=fn_info.co_ctx,
            args_info,
          );

        let ty_in' =
          List.filter(~f=e => Exp.is_deferral(e), args)
          |> List.map(~f=_ => unknown)
          |> Typ.to_product;

        add(
          ~elab_term,
          ~elab_syn_ty=Arrow(ty_in', unknown) |> Typ.temp,
          ~marks=[],
          ~co_ctx=combined_co_ctx,
          m,
        );
      }
    );
  (info, elab, mark_argument_labels_of(kind, entries, m));
};

let custom_statics_ap =
    (
      kind: Ctx.custom_statics,
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~fn_info: Info.exp,
      ~ancestors: list(Id.t),
      ~ctx: Ctx.t,
      m: Map.t,
      arg: Exp.t,
    ) => {
  let statics =
    switch (kind) {
    | ProjectLabels => project_labels_statics
    | GroupByLabel => group_by_label_statics
    | ToLvs => to_lvs_statics
    | SelectLabels => select_labels_statics
    | OmitLabels => omit_labels_statics
    | OmitAllLabels => omit_all_labels_statics
    };
  let (info, elab, m) =
    statics((module S), ~annotation, ~fn_info, ~ancestors, ~ctx, m, arg);
  (
    info,
    elab,
    mark_argument_labels_of(
      kind,
      Option.value(argument_entries(arg), ~default=[]),
      m,
    ),
  );
};
