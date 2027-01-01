open StaticsBase;

type tuple_type = list(TupleEntry.t(Typ.t));

// Constants and helper functions
let unknown = Unknown(Internal) |> Typ.temp;
let dynamic = Unknown(Dynamic) |> Typ.temp;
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

/* The info of one of a call's arguments, which the pass over all of them has
   added to m, each with ana = syn. Analyzing the argument once more would give
   the same info, but at each level of nested calls it would double the work. */
let argument_info =
    (module S: ExpressionStatics, ~ctx, m, arg: Exp.t): (Info.exp, Map.t) =>
  switch (Map.lookup_exp(Exp.rep_id(arg), m)) {
  | Some(info) => (info, m)
  | None =>
    let (info, _, m) = S.uexp_to_info_map(~ctx, ~ana=syn, arg, m);
    (info, m);
  };

// Generic argument analysis, after the pass over all arguments
let analyze_argument =
    (
      module S: ExpressionStatics,
      ~ctx,
      ~error_override: Mark.t,
      ~extract_entries,
      m,
      arg,
    ) => {
  let (arg_info, m) = argument_info((module S), ~ctx, m, arg);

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
        switch (Typ.written_tuple(typ)) {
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
        switch (Typ.written_term(typ)) {
        | List(row) =>
          switch (Typ.tuple_type(ctx, row)) {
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
        | Path(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | TypeMember(_)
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

/* Mark an argument in label position as a label, after the pass over all
   arguments; the label's name if it is a label literal. */
let analyze_label_to_info_map =
    (module S: ExpressionStatics, ~ctx, label: Exp.t, m: Map.t)
    : (option(string), Map.t) => {
  let (_, m) = argument_info((module S), ~ctx, m, label);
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
        analyze_label_to_info_map((module S), ~ctx, label, m);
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
      /* Where elab_syn_ty says more than the type that the function declares */
      ~casts: option(Exp.t => list(Exp.t))=?,
      ~elab_syn_ty,
      ~marks,
      m,
    ) => {
  /* The result can depend on the arguments. The declared input still
     applies, for instance the list in group_by_label(?, `a`). */
  let ctx = fn_info.ctx;
  let (ty_in, _) = MatchedTyp.arrow_tolerant(ctx, fn_info.elab_syn_ty);
  let (arg, m) =
    cast_in_program(
      ascribe_argument(ctx, ty_in),
      arg_info.elab_term,
      arg_info.elab_syn_ty,
      m,
    );
  S.add(
    ~elab_term={
      term: Ap(Forward, fn_info.elab_term, arg),
      annotation,
    },
    ~casts?,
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
};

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
    (args: list(Exp.t), arg_info: Info.exp, m: Map.t): (Info.exp, Map.t) => {
  let keep = (elab: Exp.t): Exp.t =>
    switch (LabeledTupleStaticsHelpers.literal_entries(elab)) {
    | Some(entries) => {
        ...elab,
        term:
          Tuple(
            TupleEntry.with_values(
              entries,
              keep_malformed_labels(args, positional_arguments(entries)),
            ),
          ),
      }
    | None => elab
    };
  let (elab_term, m) = in_program(keep, arg_info.elab_term, m);
  (
    {
      ...arg_info,
      elab_term,
    },
    m,
  );
};

/* Positional calls still have a tuple with its own type. Keep the slots
   from tuple checking, including a written label rejected by the builtin.
   A malformed argument may have no product type to start from. */
let type_of_arguments =
    (ctx, original, arguments: list((Exp.t, Typ.t))): Typ.t => {
  let positional = ((e, ty)) =>
    LabeledTupleStaticsHelpers.type_of_unlabeled(ctx, e, ty);
  let slots =
    switch (Typ.written_tuple(original)) {
    | Entries(entries) when List.length(entries) == List.length(arguments) =>
      List.map2_exn(entries, arguments, ~f=(entry, arg) =>
        switch (entry) {
        | Labeled(_) => TupleEntry.map(_ => snd(arg), entry)
        | Unlabeled(_) => positional(arg)
        }
      )
    | Entries(_)
    | MayBeTuple
    | NoTuple => List.map(arguments, ~f=positional)
    };
  Typ.temp(Prod(slots));
};

/* A builtin reads its argument tuple's type and marks its own way. The rest of
   the tuple's info stands as the tuple rule made it. */
let retype_argument =
    (arg_info: Info.exp, ~elab_syn_ty: Typ.t, ~syn_ty: Typ.t, m: Map.t) =>
  Map.replace_exp(
    Exp.rep_id(arg_info.user_term),
    {
      ...arg_info,
      elab_syn_ty,
      syn_ty,
      marks: [],
    },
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
      /* All source tuple nodes get their infos here. What follows reads them,
         and rewrites those of the tuple and the labels. */
      let (arg_info, _, m) = uexp_to_info_map(~ctx, ~ana=syn, arg, m);
      let (arg_info, m) =
        keep_malformed_labels_in([tup, ...labs], arg_info, m);
      let (labeled_tup_info: option(tuple_type), tup_info, m: Map.t) =
        analyze_tuple_argument((module S), ~ctx, m, tup);

      let expected_labels = Option.bind(labeled_tup_info, ~f=extract_labels);
      let (labels, m) =
        labels_to_info_map((module S), ~ctx, ~expected_labels?, labs, m);
      let m = mark_labels(labs, labels, m);

      let args_typ =
        type_of_arguments(
          ctx,
          arg_info.elab_syn_ty,
          [
            (tup, tup_info.elab_syn_ty),
            ...List.map(labs, ~f=lab => (lab, unknown)),
          ],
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
   marked as a written one is, each time it is there, and counts as none, as in a
   written one (LabelOperations) */
let mark_duplicate_labels =
    (labs: list(Exp.t), labels: list(option(string)), m: Map.t): Map.t => {
  let is_repeated =
    TupleEntry.is_repeated_name(() => List.filter_opt(labels));
  List.fold2_exn(labs, labels, ~init=m, ~f=(m, lab, label) =>
    switch (label) {
    | Some(name) when is_repeated(name) =>
      append_mark_exp(
        m,
        lab,
        [DuplicateLabel(name, Label(name) |> Typ.temp)],
      )
    | Some(_)
    | None => m
    }
  );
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
      let (arg_info, m) =
        keep_malformed_labels_in([table, pivot_label], arg_info, m);
      let (row_info: option(tuple_type), table_info, m) =
        analyze_table_argument((module S), ~ctx, m, table);

      let expected_labels = Option.bind(row_info, ~f=extract_labels);
      let (label, m) =
        analyze_label_to_info_map((module S), ~ctx, pivot_label, m);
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
            type_of_arguments(
              ctx,
              arg_info.elab_syn_ty,
              [(table, table_info.elab_syn_ty), (pivot_label, unknown)],
            ),
          ~syn_ty=
            type_of_arguments(
              ctx,
              arg_info.syn_ty,
              [(table, table_info.syn_ty), (pivot_label, unknown)],
            ),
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
        ~elab_syn_ty=dynamic,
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

/* The entries' labels, where known, and types; None if one has no label */
let entries_with_labels = Util.OptUtil.traverse(Typ.match_tup_optional_label);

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

  switch (Typ.tuple_type(ctx, arg_ty)) {
  | Entries(entries) =>
    switch (entries_with_labels(entries)) {
    | Some(entries) =>
      let val_typs = List.map(~f=snd, entries);
      let joined_typ =
        Util.OptUtil.fold_left_opt(
          (acc, t) => Typ.meet(ctx, acc, t),
          val_typs,
          /* An empty tuple supplies no evidence to refine the declared payload. */
          List.is_empty(val_typs) ? dynamic : unknown,
        )
        |> Option.value(~default=dynamic);

      let list_ty =
        IdTagged.FreshGrammar.Typ.(
          list(
            prod_entries([
              labeled("label", string()),
              labeled("value", joined_typ),
            ]),
          )
        );

      add(
        ~casts=add_cast(ascribe(ctx, Some(list_ty), _, ty_out), _, []),
        ~elab_syn_ty=list_ty,
        ~marks=[],
        m,
      );
    | None =>
      add(
        ~elab_syn_ty=ty_out,
        ~marks=[BuiltinError(ToLvsMissingLabelsOnTuple(ty_out))],
        m,
      )
    }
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

    switch (Typ.tuple_type(ctx, arg_ty)) {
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
      ~as_written: list(TupleEntry.t(Exp.t)),
      entries: list(TupleEntry.t(Exp.t)),
    ) => {
  let args = positional_arguments(entries);
  let (args_info, m) = analyze_args_syn((module S), ~ctx, args, m);
  let args_elabs =
    List.map(~f=(info: Info.exp) => info.elab_term, args_info);

  let written =
    takes_positional_arguments(kind)
      ? List.map(args, ~f=arg => Grammar.Unlabeled(arg)) : entries;
  /* What is known of the function's parameters */
  let fields =
    switch (kind, written) {
    | (GroupByLabel, [_, _]) => [
        Grammar.Unlabeled(List(dynamic) |> Typ.temp),
        Typ.closed_if(true, Unlabeled(dynamic)),
      ]
    /* A single one with a label is the tuple */
    | (ToLvs | OmitAllLabels, [entry]) => [
        TupleEntry.map(_ => dynamic, entry),
      ]
    | (ToLvs | OmitAllLabels, [] | [_, _, ..._])
    | (GroupByLabel, [] | [_] | [_, _, _, ..._])
    | (ProjectLabels | SelectLabels | OmitLabels, _) =>
      List.map(written, ~f=_ => Grammar.Unlabeled(dynamic))
    };
  /* The types of the entries of the whole tuple */
  let entry_tys =
    List.map(entries, ~f=entry =>
      switch (entry) {
      | Unlabeled(e) =>
        LabeledTupleStaticsHelpers.type_of_unlabeled(ctx, e, dynamic)
      | Labeled(_) => TupleEntry.map(_ => dynamic, entry)
      }
    );
  let partial =
    LabeledTupleStaticsHelpers.partial_application(
      ctx,
      ~ana,
      fields,
      written,
    );

  let (elab_syn_ty, marks, m) =
    switch (kind, args) {
    | (ProjectLabels | SelectLabels | OmitLabels, [tuple, label, ...labels]) =>
      let (_, _, m) = analyze_tuple_argument((module S), ~ctx, m, tuple);
      let (_, m) =
        labels_to_info_map((module S), ~ctx, [label, ...labels], m);
      (Arrow(partial.left, dynamic) |> Typ.temp, [], m);

    | (GroupByLabel, [table, pivot_label]) =>
      let (_, _, m) = analyze_table_argument((module S), ~ctx, m, table);
      let (_, m) = labels_to_info_map((module S), ~ctx, [pivot_label], m);
      (Arrow(partial.left, dynamic) |> Typ.temp, [], m);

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

    | (ToLvs | OmitAllLabels, _) => (
        Arrow(partial.left, dynamic) |> Typ.temp,
        switch (kind, entries) {
        | (ToLvs, [Unlabeled(_)]) => []
        | (ToLvs, _) when Option.is_none(entries_with_labels(entry_tys)) => [
            Mark.BuiltinError(
              ToLvsMissingLabelsOnTuple(
                snd(MatchedTyp.arrow_tolerant(ctx, fn_info.elab_syn_ty)),
              ),
            ),
          ]
        | (ToLvs, _)
        | (OmitAllLabels, _)
        | (ProjectLabels | SelectLabels | OmitLabels | GroupByLabel, _) => []
        },
        m,
      )
    };
  let (args_elabs, m) =
    cast_arguments(
      ctx,
      List.map(partial.placed, ~f=((field, _)) => TupleEntry.value(field)),
      args_info,
      args_elabs,
      m,
    );
  let elab_entries =
    TupleEntry.with_values(
      List.map(partial.placed, ~f=snd),
      takes_positional_arguments(kind)
        ? keep_malformed_labels(args, args_elabs) : args_elabs,
    );

  let (info, elab, m) =
    S.add(
      ~elab_term={
        term: DeferredAp(fn_info.elab_term, elab_entries),
        annotation,
      },
      ~casts=
        LabeledTupleStaticsHelpers.ascribe_partial_application(
          ctx,
          ~ty_out=dynamic,
          partial,
        ),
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
  (info, elab, mark_argument_labels_of(kind, as_written, m));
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
