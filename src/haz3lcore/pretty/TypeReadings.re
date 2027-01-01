open Language;

type own = {
  typ: Typ.t,
  of_constructor: bool,
};

type types =
  | Self(own)
  | Expected(Typ.t)
  | Equal(Typ.t)
  | Consistent(own, Typ.t)
  | Inconsistent(Typ.t, Typ.t);

type t = {
  ctx: Ctx.t,
  types,
  mark: option(Mark.t),
  suggestion: option(list(Message.part)),
  lifted_ty: option(Typ.t),
  introduced_labels: list(LabeledTuple.label),
  reordered: bool,
};

let together = ({ types, suggestion, lifted_ty, _ }: t) =>
  switch (types) {
  | Self({ typ, _ }) when Option.is_some(suggestion) =>
    Some([typ, ...Option.to_list(lifted_ty)])
  | Self(_)
  | Expected(_) => None
  | Equal(syn) => Some([syn, ...Option.to_list(lifted_ty)])
  | Consistent({ typ: syn, _ }, ana)
  | Inconsistent(syn, ana) => Some([syn, ana, ...Option.to_list(lifted_ty)])
  };

/* A constructor at arguments nothing says reads as declared, except where
   the message is about a particular instance (equal or inconsistent). */
let own = (unsaid, syn) => {
  typ: Option.value(unsaid, ~default=syn),
  of_constructor: Option.is_some(unsaid),
};

let is_label = (ty: Typ.t) =>
  switch (Typ.written_term(ty)) {
  | Label(_) => true
  /* No other form is a label. */
  | _ => false
  };

/* A pattern of names leaves the types of its parts to the definition.
   Its first pass has synthesis switches, its second has internal unknowns.
   A written hole is neither. */
let rec inferred_shape = (~pattern, ty: Typ.t) =>
  switch (Typ.written_term(Typ.strip_wrappers(ty))) {
  | Unknown(SynSwitch) => !pattern
  | Unknown(Internal) => pattern
  | Prod([_, ..._] as entries) =>
    List.for_all(entries, ~f=e =>
      inferred_shape(~pattern, TupleEntry.value(e))
    )
  | List(item) => inferred_shape(~pattern, item)
  /* Only list and nonempty tuple patterns can pass these markers through
     to their parts. Any other shape carries type information of its own. */
  | _ => false
  };

let common =
    (~cls: Cls.t, ~unsaid, ~changed_labels, ok: Message.ok_common): types =>
  switch (ok) {
  | Syn(syn) => Self(own(unsaid, syn))
  | Ana(Inconsistent({ syn, ana })) => Inconsistent(syn, ana)
  | Ana(Consistent({ syn, ana, meet })) =>
    switch (cls) {
    /* ApFunc is the binder of the whole function in let f(args) = ... */
    | Exp(EmptyHole)
    | Pat(EmptyHole | Var | Wild | ApFunc) => Expected(ana)
    | Pat(_) when !changed_labels && inferred_shape(~pattern=true, syn) =>
      Self(own(unsaid, meet))
    | Exp(_) when !changed_labels && inferred_shape(~pattern=false, ana) =>
      Self(own(unsaid, syn))
    /* An annotation such as x : Int can be all a pattern says. */
    | Pat(_)
        when
          !is_label(syn)
          && (
            Typ.written_unknown(Typ.strip_wrappers(ana))
            || !changed_labels
            && Equality.semantic.typ(ana, syn)
          ) =>
      Self(own(unsaid, syn))
    /* A function is expected in function position. That says nothing
       about one that fits. */
    /* Once the form-specific readings above are ruled out, every form
       reports the same relation between synthesized and expected types. */
    | _ when Typ.is_syn_plus(ana) => Self(own(unsaid, syn))
    | _ when Equality.semantic.typ(ana, syn) => Equal(syn)
    | _ => Consistent(own(unsaid, syn), ana)
    }
  };

/* Some errors describe a problem with a part of the term and give no
   reading of the term itself. Keep its statics available to the projector. */
let available = (syn, ana) =>
  Typ.is_syn(ana)
    ? Self(own(None, syn))
    : Typ.fast_equal(syn, ana)
        ? Equal(syn) : Consistent(own(None, syn), ana);

let marked = (mark: Mark.t, syn, ana) =>
  switch (mark) {
  | ExpectationMismatch({ syn, ana, _ }) => Inconsistent(syn, ana)
  /* Marks other than ExpectationMismatch carry no type pair of their own. */
  | _ => available(syn, ana)
  };

let rec introduced = (next, inference) =>
  switch (inference) {
  | Some(Info.MultiLabelInference({ introduced_labels, _ })) => introduced_labels
  | Some(SingletonLabelInference({ label, pre_labeled_info })) => [
      label,
      ...introduced(next, next(pre_labeled_info)),
    ]
  | None => []
  };

let reordered = inference =>
  switch (inference) {
  | Some(Info.MultiLabelInference({ reordered, _ })) => reordered
  | Some(SingletonLabelInference(_))
  | None => false
  };

/* The type of the tuple that a value is lifted into, given the info of the value
   as written. [m]: for the message on this mark. */
let lifted_ty_exp = (~m: option(Mark.t)=?, info: Info.exp): option(Typ.t) => {
  let rec labels = (info: Info.exp) =>
    switch (info.label_inference) {
    | Some(SingletonLabelInference({ label, pre_labeled_info })) => [
        label,
        ...labels(pre_labeled_info),
      ]
    /* A tuple's own entries have these. */
    | Some(MultiLabelInference(_))
    | None => []
    };
  let rec has = (labels, ty: Typ.t) =>
    switch (labels, Typ.written_term(Typ.strip_wrappers(ty))) {
    | ([], _) => true
    | ([label, ...labels], Prod([Labeled(_, { term: Label(l), _ }, ty)])) =>
      String.equal(l, label) && has(labels, ty)
    | ([_, ..._], _) => false
    };
  let lift = (labels, ty) =>
    List.fold_right(labels, ~init=ty, ~f=(label, ty) =>
      Prod([Typ.labeled_entry(label, ty)]) |> Typ.temp
    );
  /* An implicit `typfun` can be around the lifted value. Its type has the labels,
     and a mark in it says what is expected there. */
  switch (
    labels(info),
    ImplicitQuantification.split_implicit_poly(info.ana),
  ) {
  | ([], _) => None
  | (labels, Some((_, body))) when has(labels, body) =>
    Some(
      switch (m) {
      | Some(ExpectationMismatch({ ana, _ }) as m)
          when !phys_equal(Info.ctx_of_mark(info, m), info.typ_ctx) =>
        lift(labels, ana)
      | Some(_) => info.ana
      | None => Statics.refined_by_ana(info)
      },
    )
  | (labels, _) => Some(lift(labels, Statics.refined_by_ana(info)))
  };
};

let labels_changed = (lifted_ty, introduced_labels, reordered) =>
  Option.is_some(lifted_ty) || !List.is_empty(introduced_labels) || reordered;

let exp = (~with_subject=false, info: Info.exp) => {
  let mark = Mark.highest(info.marks);
  let ctx =
    Option.value_map(mark, ~default=info.typ_ctx, ~f=Info.ctx_of_mark(info));
  /* When a missing type argument is the problem, the example takes
     the place of the uninformative function expectation. */
  let suggestion =
    switch (mark) {
    | Some(ExpectationMismatch({ syn, ana, _ })) =>
      ImplicitQuantification.type_arguments_message(
        ctx,
        info.user_term,
        ~with_subject,
        ~ana,
        ~syn,
      )
    /* Only ExpectationMismatch can report a missing type argument. */
    | _ => None
    };
  let lifted_ty = lifted_ty_exp(~m=?mark, info);
  let introduced_labels =
    introduced((i: Info.exp) => i.label_inference, info.label_inference);
  let reordered = reordered(info.label_inference);
  let types =
    switch (mark, info.message) {
    | (Some(ExpectationMismatch({ syn, _ })), _)
        when Option.is_some(suggestion) =>
      Self(own(None, syn))
    | (Some(m), _) => marked(m, info.syn_ty, info.ana)
    | (None, Exp(msg)) =>
      let view = ok =>
        common(
          ~cls=info.cls,
          ~unsaid=ConstructorStaticsHelpers.typ_if_unsaid(InfoExp(info)),
          ~changed_labels=
            labels_changed(lifted_ty, introduced_labels, reordered),
          ok,
        );
      switch (msg) {
      | AnaDeferralConsistent(ana) => Expected(ana)
      /* The cursor repeats a diagnostic on the label. Keep both
         readings here just as if the dot had the mark itself. */
      | ModuleMemberNotFound(_)
      | ModuleMemberIsType(_) => available(info.syn_ty, info.ana)
      | Default => view(Syn(info.syn_ty))
      | Common(ok) => view(ok)
      };
    | (None, Pat(_) | TypOk(_) | TPatOk(_)) =>
      failwith("expected Message.Exp")
    };
  {
    ctx,
    types,
    mark,
    suggestion,
    lifted_ty,
    introduced_labels,
    reordered,
  };
};

let pat = (info: Info.pat) => {
  let lifted_ty =
    switch (info.label_inference) {
    | Some(SingletonLabelInference(_)) => Some(info.ty)
    | Some(MultiLabelInference(_))
    | None => None
    };
  let introduced_labels =
    introduced((i: Info.pat) => i.label_inference, info.label_inference);
  let reordered = reordered(info.label_inference);
  let changed_labels =
    labels_changed(lifted_ty, introduced_labels, reordered);
  /* Redundancy is reported after any error on the pattern. */
  let mark =
    switch (info.marks) {
    | [Redundant, ...others] => Mark.highest(others)
    | marks => Mark.highest(marks)
    };
  let types =
    switch (mark, info.marks, info.message) {
    | (Some(m), _, _) => marked(m, info.syn_ty, info.ana)
    | (None, [Redundant, ..._], _) =>
      marked(Redundant, info.syn_ty, info.ana)
    | (None, _, Pat(msg)) =>
      let ok =
        switch (msg) {
        | Default => Message.Syn(info.syn_ty)
        | Common(ok) => ok
        };
      common(
        ~cls=info.cls,
        ~unsaid=ConstructorStaticsHelpers.typ_if_unsaid(InfoPat(info)),
        ~changed_labels,
        ok,
      );
    | (None, _, Exp(_) | TypOk(_) | TPatOk(_)) =>
      failwith("expected Message.Pat")
    };
  {
    ctx: info.ctx,
    types,
    mark,
    suggestion: None,
    lifted_ty,
    introduced_labels,
    reordered,
  };
};
