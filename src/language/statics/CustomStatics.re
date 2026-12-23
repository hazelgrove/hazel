open StaticsBase;

// TODO[Matt]: I'm not sure I've gotten elaboration right on here.

type tuple_type = list(TupleEntry.t(Typ.t));

// Constants and helper functions
let unknown = Unknown(Internal) |> Typ.temp;
let syn = Unknown(SynSwitch) |> Typ.temp;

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

  switch (extract_entries(MatchedTyp.head(ctx, arg_info.elab_syn_ty))) {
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
        switch (Typ.tuple_type(typ)) {
        | Entries(entries) => Success(entries)
        | MayBeTuple => Unknown
        | NoTuple => Failure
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
        | List(row) =>
          switch (Typ.tuple_type(MatchedTyp.head(ctx, row))) {
          | Entries(entries) => Success(entries)
          | MayBeTuple => Unknown
          | NoTuple => Failure
          }
        | Unknown(_) => Unknown
        | Atom(_)
        | DrvQuoteTy(_)
        | Var(_)
        | Arrow(_)
        | Sum(_)
        | Prod(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | Deferral
        | Label(_)
        | Parens(_)
        | Projector(_)
        | Rec(_)
        | Poly(_)
        | ProofOf(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_) => Failure
        },
    m,
    table,
  );
};

/* Whether an expression in label position is neither a label nor a hole for
   one */
let is_malformed_label = (label: Exp.t): bool =>
  switch (label.term) {
  | LabelLit(_)
  | EmptyHole => false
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
  | ModuleExp(_) => true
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
  /* is_malformed_label lists the other forms, so it decides a new one too. */
  | _ => (
      None,
      is_malformed_label(label)
        ? append_mark_exp(m, label, [BadLabel(Exp(label))]) : m,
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

/* The label builtins that take several arguments read them by position.
   A written label on one is reported on the label, and the argument is
   still read by position so the rest of the call is checked; evaluation
   leaves such a call indeterminate. */
let positional_arguments =
    (entries: list(TupleEntry.t(Exp.t))): list(Exp.t) =>
  List.map(~f=TupleEntry.value, entries);

/* A builtin's `Ap` has from its children what any `Ap` has: their
   elaborations, co-contexts and probe targets. `arg_info` is the whole
   argument's, labels included.

   The elaboration keeps the source `Ap`'s annotation. The probe pipeline keys
   targets by the user_term ids stored in info_map, while the evaluator looks
   up those targets by the elab term's id; a fresh id here would cause the
   lookup to miss and probes on builtin calls would never fire. */
let add_builtin_ap =
    (
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~fn_info: Info.exp,
      ~arg_info: Info.exp,
      ~elab_syn_ty,
      ~marks,
      m,
    ) =>
  S.add(
    ~elab_term={
      term: Ap(Forward, fn_info.elab_term, arg_info.elab_term),
      annotation,
    },
    ~elab_syn_ty,
    ~marks,
    ~co_ctx=CoCtx.union([fn_info.co_ctx, arg_info.co_ctx]),
    ~probe_targets=
      SubexpProbeTargets.union_all([
        fn_info.probe_targets,
        arg_info.probe_targets,
      ]),
    m,
  );

/* The arguments' elaborations, given the arguments, those after the first
   being labels. A malformed label stays malformed: elaborating it can drop
   what is around the `a` of (`a`), and evaluating it does, after which the
   builtin would use a label that statics marked as a bad one. The `_` of a
   partial application is filled later, so it stays. */
let keep_malformed_labels =
    (args: list(Exp.t), elabs: list(Exp.t)): list(Exp.t) =>
  List.mapi(List.zip_exn(args, elabs), ~f=(i, (arg, elab)) =>
    i > 0 && is_malformed_label(arg) && !Exp.is_deferral(arg)
      ? IdTagged.fresh_deterministic(
          Exp.rep_id(elab),
          MultiHole([Exp(elab)]): Exp.term,
        )
      : elab
  );

/* The same for a full application's argument, a tuple */
let keep_malformed_labels_in =
    (args: list(Exp.t), arg_info: Info.exp): Info.exp =>
  switch (LabeledTupleStaticsHelpers.literal_entries(arg_info.elab_term)) {
  | Some(entries) => {
      ...arg_info,
      elab_term: {
        ...arg_info.elab_term,
        term:
          Tuple(
            TupleEntry.with_values(
              entries,
              keep_malformed_labels(args, positional_arguments(entries)),
            ),
          ),
      },
    }
  | None => arg_info
  };

/* A builtin reads its argument tuple's type and marks its own way. The rest of
   the tuple's info stands as the tuple rule made it. */
let retype_argument =
    (arg_info: Info.exp, ~elab_syn_ty: Typ.t, ~syn_ty: Typ.t, m: Map.t) =>
  Map.add_info(
    Exp.info_ids(arg_info.user_term),
    InfoExp({
      ...arg_info,
      elab_syn_ty,
      syn_ty,
      marks: [],
    }),
    m,
  );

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
  let (arg_info, _, m) = S.uexp_to_info_map(~ctx, ~ana=syn, arg, m);
  add_builtin_ap(
    (module S),
    ~annotation,
    ~fn_info,
    ~arg_info,
    ~elab_syn_ty=unknown,
    ~marks=[error],
    m,
  );
};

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

// Generic tuple operation handler
let handle_tuple_operation =
    (
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~fn_info: Info.exp,
      ~ctx: Ctx.t,
      ~compute_result_type,
      /* Marks on the label arguments beyond each one's own */
      ~mark_labels=(_, _, m) => m,
      m: Map.t,
      arg: Exp.t,
    ) => {
  S.(
    let entries = LabeledTupleStaticsHelpers.literal_entries(arg);
    switch (Option.map(~f=positional_arguments, entries)) {
    | Some([tup, lab, ...labs]) =>
      let labs = [lab, ...labs];
      /* Ensure all source tuple nodes get baseline info entries before
         specialized builtin tuple/label analysis rewrites parts of the arg. */
      let (arg_info, _, m) = uexp_to_info_map(~ctx, ~ana=syn, arg, m);
      let arg_info = keep_malformed_labels_in([tup, ...labs], arg_info);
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
        retype_argument(arg_info, ~elab_syn_ty=args_typ, ~syn_ty=args_typ, m);

      add_builtin_ap(
        (module S),
        ~annotation,
        ~fn_info,
        ~arg_info,
        ~elab_syn_ty=compute_result_type(labeled_tup_info, labels, ~labs),
        ~marks=[],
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

/* The type of the field a label asks for, `?` if either is not known */
let field_type =
    (tuple: option(tuple_type), label: option(LabeledTuple.label)): Typ.t =>
  Option.map2(tuple, label, ~f=get_tuple_label)
  |> Option.value(~default=unknown);

let project_labels_statics =
    (
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~fn_info: Info.exp,
      ~ctx: Ctx.t,
      m: Map.t,
      arg: Exp.t,
    ) => {
  handle_tuple_operation(
    (module S),
    ~annotation,
    ~fn_info,
    ~ctx,
    ~compute_result_type=
      (labeled_tup_info, labels, ~labs as _) =>
        LabelOperations.(
          type_(project(~field=field_type(labeled_tup_info), labels))
        ),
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
      ~ctx: Ctx.t,
      m: Map.t,
      arg: Exp.t,
    ) => {
  handle_tuple_operation(
    (module S),
    ~annotation,
    ~fn_info,
    ~ctx,
    ~compute_result_type=
      (labeled_tup_info, labels, ~labs as _) =>
        LabelOperations.(
          type_(select(~field=field_type(labeled_tup_info), labels))
        ),
    ~mark_labels=mark_duplicate_labels,
    m,
    arg,
  );
};

let is_label_hole = (lab: Exp.t): bool =>
  switch (lab.term) {
  | EmptyHole => true
  /* Only an empty hole is still to be filled. A malformed label, in any other
     form, leaves the call stuck. */
  | _ => false
  };

let omit_labels_statics =
    (
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~fn_info: Info.exp,
      ~ctx: Ctx.t,
      m: Map.t,
      arg: Exp.t,
    ) => {
  handle_tuple_operation(
    (module S),
    ~annotation,
    ~fn_info,
    ~ctx,
    ~compute_result_type=
      (labeled_tup_info, labels, ~labs) => {
        let labels_to_drop = List.filter_opt(labels);
        switch (labeled_tup_info) {
        | None => unknown
        /* A hole may be filled with any of the tuple's labels. */
        | Some(_) when List.exists(labs, ~f=is_label_hole) => unknown
        /* An open entry may be the one to drop */
        | Some(labeled_tup_info)
            when
              List.exists(labeled_tup_info, ~f=Typ.is_open_entry)
              && List.exists(labels_to_drop, ~f=label =>
                   Option.is_none(TupleEntry.find(label, labeled_tup_info))
                 ) => unknown
        | Some(labeled_tup_info) =>
          LabelOperations.(type_(omit(labels_to_drop, labeled_tup_info)))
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
      ~ctx: Ctx.t,
      m: Map.t,
      arg: Exp.t,
    ) => {
  S.(
    let entries = LabeledTupleStaticsHelpers.literal_entries(arg);
    switch (Option.map(~f=positional_arguments, entries)) {
    | Some([table, pivot_label]) =>
      let (arg_info, _, m) = uexp_to_info_map(~ctx, ~ana=syn, arg, m);
      let arg_info =
        keep_malformed_labels_in([table, pivot_label], arg_info);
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
        retype_argument(
          arg_info,
          ~elab_syn_ty=
            Prod([Unlabeled(table_info.elab_syn_ty), Unlabeled(unknown)])
            |> Typ.temp,
          ~syn_ty=
            Prod([Unlabeled(table_info.syn_ty), Unlabeled(unknown)])
            |> Typ.temp,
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
          append_mark_exp(
            m,
            pivot_label,
            [BuiltinError(PivotLabelIsNotString(ty))],
          )
        | Some(_)
        | None => m
        };

      add_builtin_ap(
        (module S),
        ~annotation,
        ~fn_info,
        ~arg_info,
        ~elab_syn_ty=unknown,
        ~marks=[],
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

/* Whether an entry of the tuple written for to_lvs has no label. It has none
   when the program runs either, whatever its value is: a type may leave the
   label open only of a tuple that is not written here. A hole is yet to be
   written. */
let lacks_a_label = (entries: list(TupleEntry.t(Exp.t))): bool =>
  List.exists(entries, ~f=entry =>
    switch (
      TupleEntry.label_status(entry),
      Exp.strip_wrappers(TupleEntry.value(entry)).term,
    ) {
    | (NoLabel, EmptyHole) =>
      Option.is_none(TupleEntry.unlabeled_value(entry))
    | (NoLabel, _) => true
    | (Named(_) | UnknownLabel, _) => false
    }
  );

let to_lvs_statics =
    (
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~fn_info: Info.exp,
      ~ctx: Ctx.t,
      m: Map.t,
      arg: Exp.t,
    ) => {
  open S;
  let (ty_in, ty_out) = MatchedTyp.arrow_tolerant(ctx, fn_info.elab_syn_ty);
  let (arg_info, _, m) = uexp_to_info_map(~ctx, ~ana=ty_in, arg, m);
  let arg_ty = refined_by_ana(arg_info);
  let add = add_builtin_ap((module S), ~annotation, ~fn_info, ~arg_info);

  switch (Typ.tuple_type(MatchedTyp.head(ctx, arg_ty))) {
  | Entries(entries) =>
    let entries =
      switch (Exp.strip_wrappers(arg).term) {
      | Tuple(written) when lacks_a_label(written) => None
      /* a tuple whose entries' labels its type says */
      | _ => Util.OptUtil.traverse(Typ.match_tup_optional_label, entries)
      };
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
        m,
      );
    | None =>
      add(
        ~elab_syn_ty=ty_out,
        ~marks=[BuiltinError(ToLvsMissingLabelsOnTuple(ty_out))],
        m,
      )
    };
  | MayBeTuple => add(~elab_syn_ty=ty_out, ~marks=[], m)
  | NoTuple =>
    add(
      ~elab_syn_ty=ty_out,
      ~marks=[BuiltinError(ToLvsMissingLabelsOnTuple(ty_out))],
      m,
    )
  };
};

let omit_all_labels_statics =
    (
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~fn_info: Info.exp,
      ~ctx: Ctx.t,
      m: Map.t,
      arg: Exp.t,
    ) => {
  S.(
    let (ty_in, ty_out) =
      MatchedTyp.arrow_tolerant(ctx, fn_info.elab_syn_ty);
    let (arg_info, _, m) = uexp_to_info_map(~ctx, ~ana=ty_in, arg, m);
    let arg_ty = refined_by_ana(arg_info);
    let add = add_builtin_ap((module S), ~annotation, ~fn_info, ~arg_info);

    switch (Typ.tuple_type(MatchedTyp.head(ctx, arg_ty))) {
    | Entries(entries) =>
      add(
        ~elab_syn_ty=LabelOperations.(type_(omit_all(entries))),
        ~marks=[],
        m,
      )
    | MayBeTuple => add(~elab_syn_ty=ty_out, ~marks=[], m)
    | NoTuple =>
      add(
        ~elab_syn_ty=unknown,
        ~marks=[BuiltinError(ArgumentMustBeTuple)],
        m,
      )
    };
  );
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
      ~annotation: IdTagged.IdTag.t,
      ~ctx: Ctx.t,
      ~ana: Typ.t,
      ~fn_info: Info.exp,
      kind: Ctx.custom_statics,
      module S: ExpressionStatics,
      m: Map.t,
      entries: list(TupleEntry.t(Exp.t)),
    ) => {
  let args = positional_arguments(entries);
  let (args_info, m) = analyze_args_syn((module S), ~ctx, args, m);
  let args_elabs =
    List.map(~f=(info: Info.exp) => info.elab_term, args_info);

  /* What is known of the function's parameters; None if that says nothing of
     the rest */
  let fields =
    switch (kind, args) {
    | (GroupByLabel, [_, _]) =>
      Some([
        Grammar.Unlabeled(List(unknown) |> Typ.temp),
        Typ.closed_if(true, Unlabeled(unknown)),
      ])
    | (ToLvs | OmitAllLabels, [] | [_, _, ..._]) =>
      Some(List.map(entries, ~f=_ => Grammar.Unlabeled(unknown)))
    | (ToLvs | OmitAllLabels, [_])
    | (GroupByLabel, [] | [_] | [_, _, _, ..._])
    | (ProjectLabels | SelectLabels | OmitLabels, _) => None
    };
  let partial =
    Option.map(fields, ~f=fields =>
      LabeledTupleStaticsHelpers.partial_application(
        ctx,
        ~ana,
        fields,
        entries,
      )
    );
  let ty_in = Option.value_map(partial, ~default=unknown, ~f=p => p.left);

  let (elab_syn_ty, marks, m) =
    switch (kind, args) {
    | (ProjectLabels | SelectLabels | OmitLabels, [_, label, ...labels]) =>
      let (_, m) =
        labels_to_info_map((module S), ~ctx, [label, ...labels], m);
      (Arrow(unknown, unknown) |> Typ.temp, [], m);

    | (GroupByLabel, [_, pivot_label]) =>
      let (_, m) = labels_to_info_map((module S), ~ctx, [pivot_label], m);
      (Arrow(ty_in, unknown) |> Typ.temp, [], m);

    | (ToLvs | OmitAllLabels, [_]) => (unknown, [], m)

    // Arity error cases
    | (ProjectLabels | SelectLabels | OmitLabels, [] | [_]) => (
        unknown,
        [Mark.BuiltinError(AtLeast2Arguments)],
        m,
      )
    | (GroupByLabel, [] | [_] | [_, _, _, ..._]) => (
        unknown,
        [Mark.BuiltinError(Exactly2Arguments)],
        m,
      )

    // to_lvs and omit_all_labels with the wrong arity
    | (ToLvs | OmitAllLabels, [] | [_, _, ..._]) => (
        Arrow(ty_in, unknown) |> Typ.temp,
        switch (kind) {
        | ToLvs when lacks_a_label(entries) => [
            Mark.BuiltinError(
              ToLvsMissingLabelsOnTuple(
                snd(MatchedTyp.arrow_tolerant(ctx, fn_info.elab_syn_ty)),
              ),
            ),
          ]
        | _ => []
        },
        m,
      )
    };
  let elab_entries =
    TupleEntry.with_values(
      entries,
      takes_positional_arguments(kind)
        ? keep_malformed_labels(args, args_elabs) : args_elabs,
    );

  let (info, elab, m) =
    S.add(
      ~elab_term=
        switch (partial) {
        | Some(partial) =>
          LabeledTupleStaticsHelpers.elab_partial_application(
            ctx,
            ~ana,
            ~annotation,
            ~ty_out=unknown,
            partial,
            fn_info.elab_term,
            elab_entries,
          )
        | None => {
            term: DeferredAp(fn_info.elab_term, elab_entries),
            annotation,
          }
        },
      ~elab_syn_ty,
      ~marks,
      ~co_ctx=
        CoCtx.union([
          fn_info.co_ctx,
          ...List.map(~f=Info.exp_co_ctx, args_info),
        ]),
      ~probe_targets=
        SubexpProbeTargets.union_all([
          fn_info.probe_targets,
          ...List.map(~f=Info.exp_probe_targets, args_info),
        ]),
      m,
    );
  (info, elab, mark_argument_labels_of(kind, entries, m));
};

let custom_statics_ap =
    (
      kind: Ctx.custom_statics,
      module S: ExpressionStatics,
      ~annotation: IdTagged.IdTag.t,
      ~fn_info: Info.exp,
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
    statics((module S), ~annotation, ~fn_info, ~ctx, m, arg);
  (
    info,
    elab,
    mark_argument_labels_of(
      kind,
      Option.value(
        LabeledTupleStaticsHelpers.literal_entries(arg),
        ~default=[],
      ),
      m,
    ),
  );
};
