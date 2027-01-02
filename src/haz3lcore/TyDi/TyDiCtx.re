open TyDiSuggestion;
open Language;

/* Suggestions are listed from a ctx without shadowed names, but judged in
 * [scope], the whole ctx of the place, as statics does: a type in it can
 * mention a shadowed name. */

/* Whether [name] can start a suggestion the caller will keep. The only caller
   that gives a prefix, TyDi.set_buffer, keeps a suggestion only if it starts
   with that prefix, the token left of the caret, and each suggestion below is a
   name with something after it (`(`, `.label`, `::`) or nothing. So the token
   and the name must be prefixes one of the other. No prefix: keep everything. */
let could_start = (~prefix: option(string), name: string): bool =>
  switch (prefix) {
  | None => true
  | Some(tok) =>
    String.is_prefix(name, ~prefix=tok)
    || String.is_prefix(tok, ~prefix=name)
  };

/* The entries of [ctx] that suggestions are made from. Names come first, before
   any type is looked at: comparing types is the cost here, for every entry in
   scope on every keystroke. And shadowing comes before the prefix: a variable
   `slider` hides the livelit `^slider`, though it does not start with `^sl`. */
let suggestible = (~prefix: option(string), ctx: Ctx.t): Ctx.t =>
  Ctx.filter_shadowed(ctx).entries
  |> List.filter(
       ~f=
         fun
         | Ctx.VarEntry({ name, _ })
         | ConstructorEntry({ name, _ })
         | TVarEntry({ name, _ }) =>
           could_start(~prefix, TyVar.written(name))
         | TheoremEntry({ name, _ }) => could_start(~prefix, name)
         | LivelitEntry({ name, _ }) => could_start(~prefix, "^" ++ name),
     )
  |> Ctx.of_entries(~use_mode=ctx.use_mode);

/* For suggestions in patterns, suggest variables which
 * occur free in that pattern's scope. */
let free_variables =
    (~scope: Ctx.t, ~prefix=?, expected_ty: Typ.t, co_ctx: CoCtx.t)
    : list(TyDiSuggestion.t) => {
  List.filter_map(
    ~f=
      ((name, entries)) =>
        switch (Ctx.lookup_var(scope, name)) {
        | None when !could_start(~prefix, name) => None
        | None =>
          let meet_use_typ = CoCtx.meet(scope, entries);
          if (Typ.is_consistent(scope, expected_ty, meet_use_typ)) {
            Some({
              content: name,
              strategy: Pat(FromCoCtx(meet_use_typ)),
            });
          } else {
            None;
          };
        | Some(_) => None
        },
    co_ctx.uses,
  );
};

/* For suggestsions in expressions, suggest variables from the ctx */
let bound_variables =
    (~scope: Ctx.t, ty_expect: Typ.t, ctx: Ctx.t): list(TyDiSuggestion.t) =>
  List.filter_map(
    ~f=
      fun
      | Ctx.VarEntry({ typ, name, _ })
          when Typ.is_consistent(scope, ty_expect, typ) =>
        Some({
          content: TyVar.written(name),
          strategy: Exp(Common(FromCtx(typ))),
        })
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | TheoremEntry(_)
      | LivelitEntry(_) => None,
    ctx.entries,
  );

let bound_livelits =
    (~scope: Ctx.t, ty_expect: Typ.t, ctx: Ctx.t): list(TyDiSuggestion.t) =>
  List.filter_map(
    ~f=
      fun
      | Ctx.LivelitEntry({ expansion_t, name, _ })
          when Typ.is_consistent(scope, ty_expect, expansion_t) =>
        Some({
          content: "^" ++ name,
          strategy: Exp(Common(FromCtx(expansion_t))),
        })
      | LivelitEntry(_)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TheoremEntry(_)
      | TVarEntry(_) => None,
    ctx.entries,
  );

/* Where a constructor is suggested: the strategy its suggestion carries, and
   the type statics gives a constructor there, in [scope]. */
type ctr_position = {
  scope: Ctx.t,
  wrap: strategy_common => strategy,
  ctr_typ:
    (~is_ap_head: bool, Constructor.t, Typ.t) => (Typ.t, list(Mark.t)),
};

let exp_position = (scope: Ctx.t): ctr_position => {
  scope,
  wrap: x => Exp(Common(x)),
  ctr_typ: (~is_ap_head as _, name, ana) =>
    ConstructorStaticsHelpers.exp_typ(scope, name, ana, None),
};

let pat_position = (scope: Ctx.t): ctr_position => {
  scope,
  wrap: x => Pat(Common(x)),
  ctr_typ: (~is_ap_head, name, ana) =>
    ConstructorStaticsHelpers.pat_typ(~is_ap_head, scope, name, ana, None),
};

/* Whether statics accepts constructor [name] on its own where [ty] is
   expected. */
let ctr_fits = ({ ctr_typ, scope, _ }: ctr_position, name, ty: Typ.t): bool => {
  let (typ, marks) = ctr_typ(~is_ap_head=false, name, ty);
  List.is_empty(marks) && Typ.is_consistent(scope, ty, typ);
};

/* Builtin constructors return closed sums (BuiltinsADT.constructors),
   or stand for arrows into them. Neither fits a scalar, list or product.
   A closed expected sum must mention the name, even when it selects a
   different declaration. Leave open sums and uncertain heads to statics. */
let possible_constructor = (scope, ty) => {
  let unless_builtin = schema =>
    switch (Option.bind(Ctx.result_head_name_of(schema), ~f=TyVar.site)) {
    | Some(Builtin) => false
    | Some(Binder(_) | PathRoot(_))
    | None => true
    };
  switch (MatchedTyp.head(scope, ty).term) {
  | Atom(_)
  | List(_)
  | Prod(_) => ((_, schema) => unless_builtin(schema))
  | Sum(entries) when !ConstructorMap.has_bad_entry(entries) => (
      (name, schema) =>
        unless_builtin(schema)
        || Option.is_some(ConstructorMap.get_entry(name, entries))
    )
  /* Any other type is left to statics, which is always right and only costs
     more: an arrow may take a bare constructor, an unknown accepts any. */
  | _ => ((_, _) => true)
  };
};

let bound_constructors =
    (position: ctr_position, ty: Typ.t, ctx: Ctx.t): list(TyDiSuggestion.t) => {
  let possible = possible_constructor(position.scope, ty);
  List.filter_map(
    ~f=
      fun
      | Ctx.ConstructorEntry({ typ, name, _ })
          when
            possible(TyVar.written(name), typ)
            && ctr_fits(position, TyVar.written(name), ty) =>
        Some({
          content: TyVar.written(name),
          strategy: position.wrap(FromCtx(typ)),
        })
      | ConstructorEntry(_)
      | VarEntry(_)
      | TVarEntry(_)
      | TheoremEntry(_)
      | LivelitEntry(_) => None,
    ctx.entries,
  );
};

/* Suggest applying a function from the ctx which returns an appropriate type */
let bound_aps =
    (~scope: Ctx.t, ty_expect: Typ.t, ctx: Ctx.t): list(TyDiSuggestion.t) =>
  List.filter_map(
    ~f=
      fun
      | Ctx.VarEntry({
          typ: { term: Arrow(_, ty_out), _ } as ty_arr,
          name,
          _,
        })
          when
            Typ.is_consistent(scope, ty_expect, ty_out)
            && !Typ.is_consistent(scope, ty_expect, ty_arr) => {
          Some({
            content: TyVar.written(name) ++ "(",
            strategy: Exp(Common(FromCtxAp(ty_out))),
          });
        }
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | TheoremEntry(_)
      | LivelitEntry(_) => None,
    ctx.entries,
  );

let head_type = result =>
  Arrow(Unknown(SynSwitch) |> Typ.temp, result) |> Typ.temp;

/* `C(` is suggested only when applying `C` is what yields the expected type:
   where `C` already fits unapplied, it is suggested as it is. */
let applied_result = (position: ctr_position, name, ty) => {
  let ana = head_type(ty);
  let (typ, marks) = position.ctr_typ(~is_ap_head=true, name, ana);
  switch (typ.term) {
  | Arrow(_, ty_out)
      when
        List.is_empty(marks)
        && Typ.is_consistent(position.scope, ty, ty_out)
        && !ctr_fits(position, name, ty) =>
    Some(ty_out)
  /* A constructor's type is an arrow exactly when it takes an
     argument, so any other has nothing to be applied to. */
  | _ => None
  };
};

/* Completion can offer both a bare name and an application. */
module For_testing = {
  let possible_constructor = possible_constructor;
  let accepts = (~pattern, scope, name, ty) => {
    let position = pattern ? pat_position(scope) : exp_position(scope);
    ctr_fits(position, name, ty)
    || Option.is_some(applied_result(position, name, ty));
  };
};

/* Check the call with holes for supplied values. The ordinary application
   rules instantiate type arguments and compute the remaining parameter
   type from the labels and deferrals. */
let call_fits = (ctx, name, { arguments, expected }: Info.application) => {
  module Make = IdTagged.FreshGrammar.Exp;
  let head =
    Token.is_ctr(name) ? Make.constructor(name, None) : Make.var(name);
  let argument = e => Exp.is_deferral(e) ? e : Make.empty_hole();
  let call =
    List.fold(arguments, ~init=head, ~f=(fn, arg) =>
      switch ((arg: Info.argument)) {
      | ValueArgument => Make.ap(Forward, fn, Make.empty_hole())
      | TypeArgument(ty) => Make.typ_ap(fn, ty)
      | PartialArguments(args) =>
        Exp.fresh(
          DeferredAp(fn, List.map(args, ~f=TupleEntry.map(argument))),
        )
      }
    );
  let (_, _, m) =
    Statics.uexp_to_info_map(
      ~ctx,
      ~ana=expected,
      ~ancestors=[],
      call,
      Id.Map.empty,
    );
  List.is_empty(Statics.Map.error_ids(m));
};

/* Check only the names that already match the spelling. */
let accepts_name =
    (~pattern, ~ap_result: option(Info.application), scope, name, ty) =>
  switch (pattern, ap_result) {
  | (true, Some({ expected, _ })) =>
    Token.is_ctr(name)
    && Option.is_some(applied_result(pat_position(scope), name, expected))
  | (true, None) =>
    Token.is_bool(name)
      ? Typ.is_consistent(scope, ty, Typ.temp(Atom(Bool)))
      : ctr_fits(pat_position(scope), name, ty)
  | (false, Some(call)) =>
    !Token.is_bool(name) && call_fits(scope, name, call)
  | (false, None) =>
    let intro = () => ImplicitQuantification.under_typfuns(scope, ty);
    if (Token.is_bool(name)) {
      let (scope, ty) = intro();
      Typ.is_consistent(scope, ty, Typ.temp(Atom(Bool)));
    } else {
      switch (Ctx.lookup_value(scope, name)) {
      | Some(Variable({ typ, _ })) => Typ.is_consistent(scope, ty, typ)
      | Some(Constructor(_)) =>
        let (scope, ty) = intro();
        ctr_fits(exp_position(scope), name, ty);
      | None => false
      };
    };
  };

let bound_constructor_aps =
    (position: ctr_position, ty: Typ.t, ctx: Ctx.t): list(TyDiSuggestion.t) => {
  let possible = possible_constructor(position.scope, ty);
  List.filter_map(
    ~f=
      fun
      | Ctx.ConstructorEntry({ name, typ, _ })
          when possible(TyVar.written(name), typ) => {
          let name = TyVar.written(name);
          Option.map(applied_result(position, name, ty), ~f=ty_out =>
            {
              content: name ++ "(",
              strategy: position.wrap(FromCtxAp(ty_out)),
            }
          );
        }
      | ConstructorEntry(_)
      | VarEntry(_)
      | TVarEntry(_)
      | TheoremEntry(_)
      | LivelitEntry(_) => None,
    ctx.entries,
  );
};

/* Suggest qualified member access: for variables with labeled tuple or
 * module types, suggest Name.label for fields consistent with the expected
 * type. E.g., if String has type { let empty : String; let length : String
 * -> Int } and we expect String, suggest "String.empty".
 *
 * TODO: Only goes one level deep. Nested qualified access (A.B.x) would
 * require recursive expansion. See also: List(Prod) types could generate
 * qualified suggestions where field types are wrapped in List(...). */

/* A module's fields have their types on the suggested path.
   In particular a sibling abstract T means this module's T. */
let members =
    (scope: Ctx.t, name, typ: Typ.t): list((LabeledTuple.label, Typ.t)) =>
  switch (Typ.normalize(scope, typ) |> Typ.term_of) {
  | Prod(ts) => List.filter_map(~f=Typ.match_tup_label, ts)
  | Sig(s) =>
    Typ.sig_members(~ctx=scope, ~self=Typ.temp(Var(name)), s)
    |> List.filter_map(~f=(m: Sig.member) =>
         switch (m) {
         | Val(label, field_ty) => Some((label, field_ty))
         | TypeAbstract(_)
         | TypeManifest(_) => None
         }
       )
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Deferral
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_) => []
  };

let bound_qualified =
    (~scope: Ctx.t, ty_expect: Typ.t, ctx: Ctx.t): list(TyDiSuggestion.t) =>
  List.concat_map(
    ~f=
      fun
      | Ctx.VarEntry({ typ, name, _ }) =>
        List.filter_map(members(scope, name, typ), ~f=((label, field_ty)) =>
          Typ.is_consistent(scope, ty_expect, field_ty)
            ? Some({
                content:
                  TyVar.written(name)
                  ++ "."
                  ++ Token.quote_label_when_necessary(label),
                strategy: Exp(Common(FromCtx(field_ty))),
              })
            : None
        )
      | ConstructorEntry(_)
      | TVarEntry(_)
      | TheoremEntry(_)
      | LivelitEntry(_) => [],
    ctx.entries,
  );

/* Like bound_qualified but for arrow-typed fields: suggest Name.label(
 * when the field's return type is consistent with the expected type.
 * E.g., if String has (length=String->Int) and we expect Int,
 * suggest "String.length(". */
let bound_qualified_aps =
    (~scope: Ctx.t, ty_expect: Typ.t, ctx: Ctx.t): list(TyDiSuggestion.t) =>
  List.concat_map(
    ~f=
      fun
      | Ctx.VarEntry({ typ, name, _ }) =>
        List.filter_map(
          members(scope, name, typ),
          ~f=
            fun
            | (label, { term: Arrow(_, ty_out), _ } as field_ty)
                when
                  Typ.is_consistent(scope, ty_expect, ty_out)
                  && !Typ.is_consistent(scope, ty_expect, field_ty) =>
              Some({
                content:
                  TyVar.written(name)
                  ++ "."
                  ++ Token.quote_label_when_necessary(label)
                  ++ "(",
                strategy: Exp(Common(FromCtxAp(ty_out))),
              })
            /* Only a function is applied, and only an arrow is a function's
               type. */
            | (_, _) => None,
        )
      | ConstructorEntry(_)
      | TVarEntry(_)
      | TheoremEntry(_)
      | LivelitEntry(_) => [],
    ctx.entries,
  );

/* Suggest the type variables and aliases in ctx, each by the kind it has and
   the one its place expects. Where a type is expected, a type function is
   suggested as a function in an expression is, with the parenthesis of its
   arguments: however many lists of them it takes, applied to them all it is
   a type. Where any kind fits, as in an alias's definition, everything
   stands alone. */
let bound_types =
    (~scope, expects: TypExpectation.t, ctx: Ctx.t): list(TyDiSuggestion.t) => {
  let suggest = content =>
    Some({
      content,
      strategy: Typ(FromCtx),
    });
  List.filter_map(
    ~f=
      fun
      | Ctx.TVarEntry({ kind: Called(_), _ }) => None
      | TVarEntry({ typ_kind, name, _ }) => {
          let name = TyVar.written(name);
          switch (expects, typ_kind) {
          | (AnyKindExpected, Unknown | Type | Arrow(_))
          | (TypeExpected | ProductExpected | EntryExpected, Unknown | Type) =>
            suggest(name)
          | (TypeExpected | ProductExpected | EntryExpected, Arrow(_)) =>
            suggest(name ++ "(")
          /* A constructor goes here, and not a type. */
          | (
              ConstructorExpected(_) | VariantExpected(_) | ProjectionExpected,
              Unknown | Type | Arrow(_),
            ) =>
            None
          };
        }
      | VarEntry({ name, typ, _ })
          when
            TypExpectation.equal(expects, ProjectionExpected)
            && Typ.is_module(scope, typ) =>
        suggest(TyVar.written(name))
      | VarEntry(_)
      | ConstructorEntry(_)
      | TheoremEntry(_)
      | LivelitEntry(_) => None,
    ctx.entries,
  );
};

/* NOTE(perf): direct and look_ahead each iterate
 * over ctx.entries several times (some 7 passes in direct, up to
 * some 33 in look_ahead, for Bool), comparing types on each. With a prefix,
 * these are the few entries that [suggestible] leaves. */
let direct = (~prefix, ~scope, ctx, ci: Info.t): list(TyDiSuggestion.t) => {
  switch (ci) {
  | InfoExp({ ana, _ }) =>
    /* A constructor, applied or not, is checked under the implicit typfuns
       that an expected `poly` gives it; a variable or a function's
       application is not. */
    let (scope_intro, ana_intro) =
      ImplicitQuantification.under_typfuns(scope, ana);
    bound_variables(~scope, ana, ctx)
    @ bound_livelits(~scope, ana, ctx)
    @ bound_aps(~scope, ana, ctx)
    @ bound_qualified(~scope, ana, ctx)
    @ bound_qualified_aps(~scope, ana, ctx)
    @ bound_constructors(exp_position(scope_intro), ana_intro, ctx)
    @ bound_constructor_aps(exp_position(scope_intro), ana_intro, ctx);
  | InfoPat({ ana, co_ctx, _ }) =>
    free_variables(~scope, ~prefix?, ana, co_ctx)
    @ bound_constructors(pat_position(scope), ana, ctx)
    @ bound_constructor_aps(pat_position(scope), ana, ctx)
  | InfoTyp({ expects, _ }) => bound_types(~scope, expects, ctx)
  | InfoDrv(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | Secondary(_) => []
  };
};

/* Suggest lookahead tokens:
 *
 * Sometimes the expected type is Ty, but we want to enter something of Ty'
 * because we're going to follow it up with an infix op of type (Ty', _) -> Ty.
 *
 * For now we special-case such situations instead of deriving them from the
 * grammar. In the current grammar there are basically 3 classes:
 *
 * 1. If bool is expected, could be int, float or string (comparisons)
 * 2. If list(ty) is expected, could be ty (cons)
 * 3. If tuple([ty, ...]) is expected, could be ty (comma)

 * 2 and 3 are the easiest to make ergonomic as there is only one such
 * infix op, so we can just combine the two tokens into a single completion.
 * 1 is slightly more fraught because as we either need to not show the
 * second token, or pick an arbitrary representative op to show, and we
 * probably wouldn't want to complete that op, forcing the user to backspace
 * if they meant another, so we'd need to implement staged completion.
 * For now we just don't show a second token, which can be slightly confusing.
 *
 */

let look_ahead = (~prefix, ~scope, ctx, ci: Info.t): list(TyDiSuggestion.t) => {
  let restrategize = (suffix, { content, strategy }) => {
    content: content ++ suffix,
    strategy,
  };
  switch (ci) {
  | InfoExp({ ana, _ }) =>
    /* A list or a tuple literal is checked under implicit typfuns, as in
       direct; a comparison is not. */
    let (scope_intro, ana_intro) =
      ImplicitQuantification.under_typfuns(scope, ana);
    /* Implicit type binders do not shadow any expression names. */
    let intro = (scope_intro, ctx);
    let exp_refs = (~within as (scope, ctx)=(scope, ctx), ty) =>
      bound_variables(~scope, ty, ctx)
      @ bound_qualified(~scope, ty, ctx)
      @ bound_constructors(exp_position(scope), ty, ctx);
    let exp_aps = (~within as (scope, ctx)=(scope, ctx), ty) =>
      bound_aps(~scope, ty, ctx)
      @ bound_qualified_aps(~scope, ty, ctx)
      @ bound_constructor_aps(exp_position(scope), ty, ctx);
    /* Under a `poly`, a tuple type keeps its written parentheses. */
    switch (Typ.strip_wrappers(ana_intro) |> Typ.term_of) {
    | List(ty) =>
      List.map(~f=restrategize(" )::"), exp_aps(~within=intro, ty))
      @ List.map(~f=restrategize("::"), exp_refs(~within=intro, ty))
    | Prod([entry, ...tys]) =>
      let ty = TupleEntry.value(entry);
      let commas =
        List.init(List.length(tys), ~f=_ => ",") |> String.concat(~sep=" ");
      List.map(~f=restrategize(" )" ++ commas), exp_aps(~within=intro, ty))
      @ List.map(~f=restrategize(commas), exp_refs(~within=intro, ty));
    | Atom(Bool) when phys_equal(ana, ana_intro) =>
      /* TODO: Find a UI to make these less confusing */
      exp_refs(Atom(Int) |> Typ.fresh)
      @ exp_refs(Atom(SInt) |> Typ.fresh)
      @ exp_refs(Atom(Nat) |> Typ.fresh)
      @ exp_refs(Atom(Float) |> Typ.fresh)
      @ exp_refs(Atom(String) |> Typ.fresh)
      @ exp_aps(Atom(Int) |> Typ.fresh)
      @ exp_aps(Atom(Float) |> Typ.fresh)
      @ exp_aps(Atom(String) |> Typ.fresh)
    | Prod([])
    | Atom(Bool)
    | Atom(Int | SInt | Nat | Float | String)
    | Unknown(_)
    | DrvQuoteTy(_)
    | Var(_)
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
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_)
    | TypeMember(_) => []
    };
  | InfoPat({ ana, co_ctx, _ }) =>
    let pat_refs = ty =>
      free_variables(~scope, ~prefix?, ty, co_ctx)
      @ bound_constructors(pat_position(scope), ty, ctx);
    let pat_aps = ty => bound_constructor_aps(pat_position(scope), ty, ctx);
    switch (ana |> Typ.term_of) {
    | List(ty) =>
      List.map(~f=restrategize(" )::"), pat_aps(ty))
      @ List.map(~f=restrategize("::"), pat_refs(ty))
    | Prod([entry, ...tys]) =>
      let ty = TupleEntry.value(entry);
      let commas =
        List.init(List.length(tys), ~f=_ => ",") |> String.concat(~sep=" ");
      List.map(~f=restrategize(" )" ++ commas), pat_aps(ty))
      @ List.map(~f=restrategize(commas), pat_refs(ty));
    | Prod([])
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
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
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_)
    | TypeMember(_) => []
    };
  | InfoTyp(_)
  | InfoDrv(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | Secondary(_) => []
  };
};

let suggest_variable = (~lookahead=false, ~prefix=?, ci: Info.t) => {
  let scope = Info.ctx_of(ci);
  let ctx = suggestible(~prefix, scope);
  let names = direct(~prefix, ~scope, ctx, ci);
  lookahead ? names @ look_ahead(~prefix, ~scope, ctx, ci) : names;
};
