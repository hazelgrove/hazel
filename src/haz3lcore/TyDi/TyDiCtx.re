open TyDiSuggestion;
open Language;

/* Suggestions are listed from a ctx without shadowed names, but judged in
 * [scope], the whole ctx of the place, as statics does: a type in it can
 * mention a shadowed name. */

/* For suggestions in patterns, suggest variables which
 * occur free in that pattern's scope. */
let free_variables =
    (~scope: Ctx.t, expected_ty: Typ.t, co_ctx: CoCtx.t)
    : list(TyDiSuggestion.t) => {
  List.filter_map(
    ~f=
      ((name, entries)) =>
        switch (Ctx.lookup_var(scope, name)) {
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
    CoCtx.to_list(co_ctx),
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

let bound_constructors =
    (position: ctr_position, ty: Typ.t, ctx: Ctx.t): list(TyDiSuggestion.t) =>
  List.filter_map(
    ~f=
      fun
      | Ctx.ConstructorEntry({ typ, name, _ })
          when ctr_fits(position, TyVar.written(name), ty) =>
        Some({
          content: TyVar.written(name),
          strategy: position.wrap(FromCtx(typ)),
        })
      | ConstructorEntry(_)
      | VarEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ctx.entries,
  );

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
      | LivelitEntry(_) => None,
    ctx.entries,
  );

/* `C(` is suggested only when applying `C` is what yields the expected type:
   where `C` already fits unapplied, it is suggested as it is. */
let bound_constructor_aps =
    (position: ctr_position, ty: Typ.t, ctx: Ctx.t): list(TyDiSuggestion.t) =>
  List.filter_map(
    ~f=
      fun
      | Ctx.ConstructorEntry({ name, _ }) => {
          let ana = Arrow(Unknown(SynSwitch) |> Typ.temp, ty) |> Typ.temp;
          let (typ, marks) =
            position.ctr_typ(~is_ap_head=true, TyVar.written(name), ana);
          switch (typ.term) {
          | Arrow(_, ty_out)
              when
                List.is_empty(marks)
                && Typ.is_consistent(position.scope, ty, ty_out)
                && !ctr_fits(position, TyVar.written(name), ty) =>
            Some({
              content: TyVar.written(name) ++ "(",
              strategy: position.wrap(FromCtxAp(ty_out)),
            })
          /* A constructor's type is an arrow exactly when it takes an
             argument, so any other has nothing to be applied to. */
          | _ => None
          };
        }
      | VarEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ctx.entries,
  );

/* Suggest qualified member access: for variables with labeled tuple or
 * module types, suggest Name.label for fields consistent with the expected
 * type. E.g., if String has type { let empty : String; let length : String
 * -> Int } and we expect String, suggest "String.empty".
 *
 * TODO: Only goes one level deep. Nested qualified access (A.B.x) would
 * require recursive expansion. See also: List(Prod) types could generate
 * qualified suggestions where field types are wrapped in List(...). */

/* Whether `name.` can start a suggestion the caller will keep. The only
 * caller, TyDi.set_buffer, keeps a suggestion only if it starts with the
 * token left of the caret; a qualified one is `name.label...`, so that
 * needs the token and `name.` to be prefixes one of the other. Checked
 * before the entry's type is normalized, which is the cost here, for every
 * variable in scope on every keystroke. No prefix: keep everything. */
let could_start = (~prefix: option(string), head: string): bool =>
  switch (prefix) {
  | None => true
  | Some(tok) =>
    String.is_prefix(head, ~prefix=tok)
    || String.is_prefix(tok, ~prefix=head)
  };

let could_qualify = (~prefix, name) => could_start(~prefix, name ++ ".");

/* Digits and quotes can never start a variable, constructor, type name,
   or livelit (`^`). Skip scanning and filtering the whole context for them. */
let could_match_ctx_entry = (tok: string): bool =>
  String.length(tok) == 0
  || {
    let c = tok.[0];
    !Char.is_digit(c) && !Char.equal(c, '"') && !Char.equal(c, '\'');
  };

/* Even lookahead only appends to the written head. Skip incompatible
   entries before testing their types. Keep shadowing in the full scope:
   a livelit and an ordinary variable may shadow one another even though
   their suggestions begin differently. */
let candidates = (~prefix, scope: Ctx.t) =>
  switch (prefix) {
  | Some(tok) when !could_match_ctx_entry(tok) =>
    Ctx.of_entries(~use_mode=scope.use_mode, [])
  | None => Ctx.filter_shadowed(scope)
  | Some(_) =>
    let visible = Ctx.filter_shadowed(scope);
    Ctx.of_entries(
      ~use_mode=visible.use_mode,
      List.filter(
        visible.entries,
        ~f=
          fun
          | VarEntry({ name, _ })
          | ConstructorEntry({ name, _ })
          | TVarEntry({ name, _ }) =>
            could_start(~prefix, TyVar.written(name))
          | LivelitEntry({ name, _ }) => could_start(~prefix, "^" ++ name),
      ),
    );
  };

/* The named fields of a labeled tuple type or the value members of a
 * signature type, with their types (a signature's own manifest type members
 * are substituted into its member types). */
let members = (scope: Ctx.t, typ: Typ.t): list((LabeledTuple.label, Typ.t)) =>
  switch (Typ.normalize(scope, typ) |> Typ.term_of) {
  | Prod(ts) => List.filter_map(~f=Typ.match_tup_label, ts)
  | Sig(s) =>
    Typ.sig_members(s)
    |> List.filter_map(~f=(m: Sig.member) =>
         switch (m) {
         | Val(label, field_ty) => Some((label, field_ty))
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
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_) => []
  };

let bound_qualified =
    (~scope: Ctx.t, ~prefix=?, ty_expect: Typ.t, ctx: Ctx.t)
    : list(TyDiSuggestion.t) =>
  List.concat_map(
    ~f=
      fun
      | Ctx.VarEntry({ typ, name, _ })
          when could_qualify(~prefix, TyVar.written(name)) =>
        List.filter_map(members(scope, typ), ~f=((label, field_ty)) =>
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
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => [],
    ctx.entries,
  );

/* Like bound_qualified but for arrow-typed fields: suggest Name.label(
 * when the field's return type is consistent with the expected type.
 * E.g., if String has (length=String->Int) and we expect Int,
 * suggest "String.length(". */
let bound_qualified_aps =
    (~scope: Ctx.t, ~prefix=?, ty_expect: Typ.t, ctx: Ctx.t)
    : list(TyDiSuggestion.t) =>
  List.concat_map(
    ~f=
      fun
      | Ctx.VarEntry({ typ, name, _ })
          when could_qualify(~prefix, TyVar.written(name)) =>
        List.filter_map(
          members(scope, typ),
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
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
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
    (expects: TypExpectation.t, ctx: Ctx.t): list(TyDiSuggestion.t) => {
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
          | (TypeExpected | ProductExpected, Unknown | Type) => suggest(name)
          | (TypeExpected | ProductExpected, Arrow(_)) =>
            suggest(name ++ "(")
          /* A constructor goes here, and not a type. */
          | (
              ConstructorExpected(_) | VariantExpected(_),
              Unknown | Type | Arrow(_),
            ) =>
            None
          };
        }
      | VarEntry(_)
      | ConstructorEntry(_)
      | LivelitEntry(_) => None,
    ctx.entries,
  );
};

let suggest_variable_in =
    (~prefix, ~scope, ~ctx: Lazy.t(Ctx.t), ci: Info.t)
    : list(TyDiSuggestion.t) =>
  switch (ci) {
  | InfoExp({ ana, _ }) =>
    let ctx = Lazy.force(ctx);
    /* A constructor, applied or not, is checked under the implicit typfuns
       that an expected `poly` gives it; a variable or a function's
       application is not. */
    let (scope_intro, ana_intro) =
      ImplicitQuantification.under_typfuns(scope, ana);
    bound_variables(~scope, ana, ctx)
    @ bound_livelits(~scope, ana, ctx)
    @ bound_aps(~scope, ana, ctx)
    @ bound_qualified(~scope, ~prefix?, ana, ctx)
    @ bound_qualified_aps(~scope, ~prefix?, ana, ctx)
    @ bound_constructors(exp_position(scope_intro), ana_intro, ctx)
    @ bound_constructor_aps(exp_position(scope_intro), ana_intro, ctx);
  | InfoPat({ ana, co_ctx, _ }) =>
    let ctx = Lazy.force(ctx);
    free_variables(~scope, ana, co_ctx)
    @ bound_constructors(pat_position(scope), ana, ctx)
    @ bound_constructor_aps(pat_position(scope), ana, ctx);
  | InfoTyp({ expects, _ }) => bound_types(expects, Lazy.force(ctx))
  | InfoDrv(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | Secondary(_) => []
  };

let suggest_variable = (~prefix=?, ci: Info.t): list(TyDiSuggestion.t) => {
  let scope = Info.ctx_of(ci);
  suggest_variable_in(
    ~prefix,
    ~scope,
    ~ctx=lazy(candidates(~prefix, scope)),
    ci,
  );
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

let suggest_lookahead_variable_in =
    (~prefix, ~scope, ~ctx: Lazy.t(Ctx.t), ci: Info.t)
    : list(TyDiSuggestion.t) => {
  let restrategize = (suffix, { content, strategy }) => {
    content: content ++ suffix,
    strategy,
  };
  switch (ci) {
  | InfoExp({ ana, _ }) =>
    /* A list or a tuple literal is checked under implicit typfuns, as in
       suggest_variable; a comparison is not. */
    let (scope_intro, ana_intro) =
      ImplicitQuantification.under_typfuns(scope, ana);
    let intro = () => (
      scope_intro,
      phys_equal(scope_intro, scope)
        ? Lazy.force(ctx) : candidates(~prefix, scope_intro),
    );
    let exp_refs = (~within, ty) => {
      let (scope, ctx) = within;
      bound_variables(~scope, ty, ctx)
      @ bound_qualified(~scope, ~prefix?, ty, ctx)
      @ bound_constructors(exp_position(scope), ty, ctx);
    };
    let exp_aps = (~within, ty) => {
      let (scope, ctx) = within;
      bound_aps(~scope, ty, ctx)
      @ bound_qualified_aps(~scope, ~prefix?, ty, ctx)
      @ bound_constructor_aps(exp_position(scope), ty, ctx);
    };
    /* Under a `poly`, a tuple type keeps its written parentheses. */
    switch (Typ.strip_wrappers(ana_intro) |> Typ.term_of) {
    | List(ty) =>
      let within = intro();
      List.map(~f=restrategize(" )::"), exp_aps(~within, ty))
      @ List.map(~f=restrategize("::"), exp_refs(~within, ty));
    | Prod([entry, ...tys]) =>
      let within = intro();
      let ty = TupleEntry.value(entry);
      let commas =
        List.init(List.length(tys), ~f=_ => ",") |> String.concat(~sep=" ");
      List.map(~f=restrategize(" )" ++ commas), exp_aps(~within, ty))
      @ List.map(~f=restrategize(commas), exp_refs(~within, ty));
    | Atom(Bool) when phys_equal(ana, ana_intro) =>
      let within = (scope, Lazy.force(ctx));
      /* TODO: Find a UI to make these less confusing */
      exp_refs(~within, Atom(Int) |> Typ.fresh)
      @ exp_refs(~within, Atom(SInt) |> Typ.fresh)
      @ exp_refs(~within, Atom(Nat) |> Typ.fresh)
      @ exp_refs(~within, Atom(Float) |> Typ.fresh)
      @ exp_refs(~within, Atom(String) |> Typ.fresh)
      @ exp_aps(~within, Atom(Int) |> Typ.fresh)
      @ exp_aps(~within, Atom(Float) |> Typ.fresh)
      @ exp_aps(~within, Atom(String) |> Typ.fresh);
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
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_)
    | TypeMember(_) => []
    };
  | InfoPat({ ana, co_ctx, _ }) =>
    let pat_refs = (ctx, ty) =>
      free_variables(~scope, ty, co_ctx)
      @ bound_constructors(pat_position(scope), ty, ctx);
    let pat_aps = (ctx, ty) =>
      bound_constructor_aps(pat_position(scope), ty, ctx);
    switch (ana |> Typ.term_of) {
    | List(ty) =>
      let ctx = Lazy.force(ctx);
      List.map(~f=restrategize(" )::"), pat_aps(ctx, ty))
      @ List.map(~f=restrategize("::"), pat_refs(ctx, ty));
    | Prod([entry, ...tys]) =>
      let ctx = Lazy.force(ctx);
      let ty = TupleEntry.value(entry);
      let commas =
        List.init(List.length(tys), ~f=_ => ",") |> String.concat(~sep=" ");
      List.map(~f=restrategize(" )" ++ commas), pat_aps(ctx, ty))
      @ List.map(~f=restrategize(commas), pat_refs(ctx, ty));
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
    | ProofOf(_)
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
  | InfoMPat(_)
  | InfoLabel(_)
  | Secondary(_) => []
  };
};

let suggest_lookahead_variable =
    (~prefix=?, ci: Info.t): list(TyDiSuggestion.t) => {
  let scope = Info.ctx_of(ci);
  suggest_lookahead_variable_in(
    ~prefix,
    ~scope,
    ~ctx=lazy(candidates(~prefix, scope)),
    ci,
  );
};

let suggest = (~prefix=?, ci: Info.t): list(TyDiSuggestion.t) => {
  let scope = Info.ctx_of(ci);
  let ctx = lazy(candidates(~prefix, scope));
  suggest_variable_in(~prefix, ~scope, ~ctx, ci)
  @ suggest_lookahead_variable_in(~prefix, ~scope, ~ctx, ci);
};
