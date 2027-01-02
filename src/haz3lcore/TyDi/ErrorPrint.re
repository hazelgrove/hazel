let only_itself = name =>
  "The type "
  ++ name
  ++ " is only defined as itself. For a type without values, write "
  ++ Language.BaseAtom.void_token;
let comparison_stopped = "These two types may be equal. Hazel stopped comparing them. Use one definition for both.";
let want_path = "A call in a type needs a stable path. Give this argument a name with let first";
let constructor_path = "A constructor needs a module path. Give the module a name first.";
open Language;
open Poly;

/* Print static errors to a string */

let remove_projectors = (segment: Segment.t) =>
  //TODO: Remove this when splices is merged
  ZipperBase.MapPiece.of_segment(
    fun
    | Projector(pr) => [pr.syntax]
    | x => [x],
    segment,
  );

module Print = {
  let seg = (~holes, segment: Segment.t): string => {
    let segment = remove_projectors(segment);
    Printer.of_segment(~holes, ~caret=None, segment);
  };

  let settings =
    ExpToSegment.Settings.of_core(~inline=false, CoreSettings.off);

  /* An outermost implicit `poly` is left out before a type is printed
     (typ_among). */
  let typ_settings = {
    ...settings,
    show_ascriptions: true,
    show_implicit_quantifiers: true,
  };

  /* A diagnostic quotes the user's term: with its annotations, even when
     evaluation hides them, and with no parentheses but the user's. Empty
     holes are shown as nothing. */
  let term = (term: Any.t): string => {
    let settings = {
      ...settings,
      show_ascriptions: true,
      show_filters: true,
      hide_fixpoints: false,
      fold_fn_bodies: `NoFold,
      parenthesization: Structural,
    };
    term
    |> ExpToSegment.any_to_segment(
         ~ctx=ExpToSegment.in_scope_everywhere,
         ~settings,
       )
    |> seg(~holes="");
  };

  /* [ty], shown among other types as [show] says (see Naming.show): a
     type variable's tag follows its name, as `T~3f2` or `T'`. Types in
     messages go through the editor's own type printer (parenthesized
     tuples, etc.); an unknown type or type hole is shown as "?". What shows of
     each type, [shown_type] gives. Given [ctx] and [together], it reads those
     types once for all that it then shows. */
  let typ_with =
      (~shown_type: Typ.t => Typ.t, ctx: Ctx.t, together: list(Typ.t))
      : (Typ.t => string) => {
    let show = Naming.show(~ctx, List.map(together, ~f=shown_type));
    ty => {
      let (segment, shown) =
        TypToSegment.typ_to_segment_shown(
          ~settings=typ_settings,
          ~show,
          shown_type(ty),
        );
      let tagged: ZipperBase.MapPiece.updater =
        fun
        | Tile(t) as piece =>
          switch (Id.Map.find(shown, t.id)) {
          | Some({ written, tag: Some(tag), _ }) =>
            let (form, sort) =
              Form.classify_label(t.sort, [written ++ tag]);
            [
              Tile({
                ...t,
                form,
                sort,
              }),
            ];
          | Some({ tag: None, _ })
          | None => [piece]
          }
        | (Grout(_) | Secondary(_) | Projector(_)) as piece => [piece];
      /* Expose any names inside projectors before looking for tags. */
      segment
      |> remove_projectors
      |> ZipperBase.MapPiece.of_segment(tagged)
      |> seg(~holes="?");
    };
  };

  let reads_alike = (ctx: Ctx.t, together: list(Typ.t)): bool => {
    let has_implicit_poly = ty =>
      Option.is_some(
        ImplicitQuantification.split_implicit_poly(Typ.as_displayed(ty)),
      );
    /* [of_constructor]: also without a written `poly`. */
    let alike = (~of_constructor) => {
      let shown_type =
        ImplicitQuantification.shown_type(~of_constructor, ctx);
      let text = typ_with(~shown_type, ctx, together);
      let read = Hashtbl.create((module String));
      List.exists(
        together,
        ~f=ty => {
          let ty' = Hashtbl.find_or_add(read, text(ty), ~default=() => ty);
          !phys_equal(ty, ty')
          && !
               Typ.fast_equal(
                 Typ.normalize(ctx, ty),
                 Typ.normalize(ctx, ty'),
               );
        },
      );
    };
    List.exists(together, ~f=has_implicit_poly)
    && (alike(~of_constructor=false) || alike(~of_constructor=true));
  };

  /* An outermost `poly` that nobody wrote is left out, as in the inspector,
     unless the types would read alike. */
  let typ_among = (ctx: Ctx.t, together: list(Typ.t)): (Typ.t => string) => {
    let shown_type =
      reads_alike(ctx, together)
        ? Fn.id : ImplicitQuantification.shown_type(ctx);
    typ_with(~shown_type, ctx, together);
  };

  let typ_in = (ctx: Ctx.t, ty: Typ.t): string => typ_among(ctx, [ty], ty);
  let typ = typ_in(Ctx.empty);
};

let prn = sprintf;

type part = Message.part;
open Message;

let string_of_parts = (ctx: Ctx.t, parts: list(part)): string => {
  let shown =
    Print.typ_among(
      ctx,
      List.filter_map(
        parts,
        ~f=
          fun
          | Typ(ty) => Some(ty)
          | Text(_)
          | Code(_)
          | Label(_)
          | Member(_) => None,
      ),
    );
  parts
  |> List.map(
       ~f=
         fun
         | Text(s)
         | Code(s)
         | Member(s) => s
         | Label(s) => Token.quote_label_when_necessary(s)
         | Typ(ty) => shown(ty),
     )
  |> String.concat(~sep="");
};

/* The message, saying also what is at fault where the types it shows do not
   tell */
let with_unsaid =
    (ctx: Ctx.t, ~ana: option(Typ.t)=?, tys: list(Typ.t), message: string)
    : string =>
  switch (LabeledTupleStaticsHelpers.hidden_label_message(ctx, ~ana?, tys)) {
  | Some(parts) => message ++ "; " ++ string_of_parts(ctx, parts)
  | None => message
  };

let codes = (names: list(Var.t)): list(part) =>
  List.intersperse(
    List.map(~f=name => Code(name), names),
    ~sep=Text(", "),
  );

/* What there is instead of a name that is not found. The first few of many: the
   inspector shows a message on one line. */
let most_listed = 5;
let some_of =
    (~sep=[Text(", ")], ~as_part: string => part, names: list(string))
    : list(part) => {
  let (listed, others) = List.split_n(names, most_listed);
  List.concat_mapi(listed, ~f=(i, name) =>
    (i == 0 ? [] : sep) @ [as_part(name)]
  )
  @ (
    switch (List.length(others)) {
    | 0 => []
    | n => [Text(sprintf(" and %d more", n))]
    }
  );
};

/* [what] names the sort of member, e.g. "type member". */
let member_not_found_parts =
    (what: string, { name, members }: Mark.member_not_found): list(part) =>
  [Text("Module has no " ++ what ++ " "), Member(name)]
  @ (
    switch (members) {
    | [] => []
    | [_, ..._] => [
        Text("; its " ++ what ++ "s are "),
        ...some_of(~as_part=m => Member(m), members),
      ]
    }
  );

let is_stopped = Typ.is_meet_stopped;

let type_member_mismatch_parts =
    (~ctx, name, ~expected: Typ.t, ~actual: Typ.t): list(part) =>
  [
    Text("Type member "),
    Code(name),
    Text(" is defined as "),
    Typ(actual),
    Text(" but its signature declares "),
    Typ(expected),
  ]
  @ (
    is_stopped(ctx, [expected, actual])
      ? [Text(". " ++ comparison_stopped)] : []
  );

let module_missing_members_parts = (names: list(Var.t)): list(part) => [
  Text("Module is missing members required by its signature: "),
  ...codes(names),
];

/* A labeled tuple, in a term or a type, lacking the label projected. */
let label_not_found_parts =
    (name: LabeledTuple.label, labels: list(LabeledTuple.label)): list(part) =>
  [Text("Label "), Label(name)]
  @ (
    switch (labels) {
    | [] => [Text(" not found; the tuple has no labels")]
    | [_, ..._] => [
        Text(" not found; the tuple's labels are "),
        ...List.intersperse(
             List.map(~f=l => Label(l), labels),
             ~sep=Text(", "),
           ),
      ]
    }
  );

let dot_requires_module_or_tuple_parts: list(part) = [
  Text("Expected a module or tuple on the left of the dot"),
];

/* Prefer a change of case to a single edit. Never break a tie by
   context order, or run a quadratic comparison on unbounded input. */
let closest = (~accept, name, candidates) => {
  let lower = Util.HazelString.lowercase(name);
  let length = Token.length(name);
  let letters = lazy(Token.to_list(name));
  let score = candidate =>
    if (String.equal(Util.HazelString.lowercase(candidate), lower)) {
      Some(0);
    } else if (length >= 2
               && length <= 64
               && Int.abs(Token.length(candidate) - length) <= 1
               && Util.StringUtil.levenshtein_list_distance(
                    Lazy.force(letters),
                    Token.to_list(candidate),
                  )
               == 1) {
      Some(1);
    } else {
      None;
    };
  let (_, best) =
    List.fold(
      candidates, ~init=(2, None), ~f=((distance, _) as best, candidate) =>
      switch (score(candidate)) {
      | Some(d) when d <= distance && !accept(candidate) => best
      | Some(d) when d < distance => (d, Some(candidate))
      | Some(d) when d == distance => (d, None)
      | None
      | Some(_) => best
      }
    );
  Option.filter(best, ~f=candidate => !String.equal(name, candidate));
};

/* The spelling must be usable in the same sort. A pattern cannot
   refer to a variable, and a called type variable has another name. */
let spellings = (cls: Cls.t, entries) =>
  List.filter_map(entries, ~f=entry =>
    switch (cls, entry) {
    | (Typ(_), Ctx.TVarEntry({ kind: Abstract | Singleton(_), name, _ })) =>
      let name = TyVar.written(name);
      Token.is_typ_var(name) ? Some(name) : None;
    | (Exp(_), VarEntry({ name, _ })) => Some(TyVar.written(name))
    | (Exp(_) | Pat(_), ConstructorEntry({ name, _ })) =>
      let name = TyVar.written(name);
      Token.is_ctr(name) ? Some(name) : None;
    | (
        Typ(_),
        TVarEntry({ kind: Called(_), _ }) | VarEntry(_) | ConstructorEntry(_),
      )
    | (Pat(_), VarEntry(_))
    | (Exp(_) | Pat(_), TVarEntry(_))
    | (Exp(_) | Pat(_) | Typ(_), TheoremEntry(_) | LivelitEntry(_))
    | (
        Drv(_) | TPat(_) | Rul(_) | Secondary(_) | Mod(_) | Sig(_) | MPat(_) |
        Label(_) |
        Hyp(_),
        VarEntry(_) | ConstructorEntry(_) | TVarEntry(_) | TheoremEntry(_) |
        LivelitEntry(_),
      ) =>
      None
    }
  );

let correction =
    (
      ~ctx,
      ~ana=?,
      ~ap_result: option(Info.application)=None,
      ~kind_use=TypKind.Expect(Type),
      cls: Cls.t,
      name,
    )
    : list(part) => {
  let fits = (~pattern, candidate) =>
    switch (ana) {
    | None => true
    | Some(ty) =>
      TyDiCtx.accepts_name(~pattern, ~ap_result, ctx, candidate, ty)
    };
  let visible = () => spellings(cls, Ctx.filter_shadowed(ctx).entries);
  let offer = (candidates, accept) =>
    switch (closest(~accept, name, candidates)) {
    | Some(found) => [Text(". Did you mean "), Code(found), Text("?")]
    | None => []
    };
  switch (cls) {
  /* An unknown ^name cannot be repaired by an ordinary binding. */
  | Exp(LivelitName) => []
  | Exp(_) => offer(Token.bools @ visible(), fits(~pattern=false))
  | Pat(_) =>
    /* A module can hide a constructor in expressions only. Pattern
       lookup chooses among all declarations of the same spelling. */
    let names =
      spellings(cls, ctx.entries)
      |> List.dedup_and_sort(~compare=String.compare);
    offer(Token.bools @ names, fits(~pattern=true));
  | Typ(_) =>
    offer(Token.base_typs @ visible(), candidate =>
      if (Token.is_base_typ(candidate)) {
        TypKind.fits(kind_use, Type);
      } else {
        Ctx.lookup_tvar_as_written(ctx, candidate)
        |> Option.bind(~f=Ctx.lookup_tvar_typ_kind(ctx))
        |> Option.exists(~f=TypKind.fits(kind_use));
      }
    )
  | Drv(_)
  | TPat(_)
  | Rul(_)
  | Secondary(_)
  | Mod(_)
  | Sig(_)
  | MPat(_)
  | Label(_)
  | Hyp(_) => []
  };
};

/* The root of a type path (`N` in `N.T`). */
let free_path_root_parts = (name: Var.t): list(part) => [
  Text("Module "),
  Code(name),
  Text(" is not bound"),
];

/* A name nothing binds as a type: a module's says so, and which types it
   has. */
let free_type_parts = (~ctx: Ctx.t, name: Var.t): option(list(part)) =>
  Ctx.lookup_var(ctx, name)
  |> Option.bind(~f=(entry: Ctx.var_entry) => Typ.head_sig(ctx, entry.typ))
  |> Option.map(~f=s => {
       let types =
         Sig.items(s)
         |> Sig.members
         |> List.filter_map(~f=(member: Sig.member) =>
              switch (member) {
              | TypeManifest(t, _)
              | TypeAbstract(t, _) => Some(name ++ "." ++ t)
              | Val(_) => None
              }
            );
       [Code(name), Text(" is a module, not a type")]
       @ (
         switch (types) {
         | [] => []
         | [_, ..._] => [
             Text("; its types are "),
             ...some_of(~as_part=t => Code(t), types),
           ]
         }
       );
     });

/* Suggest a module whose binding is still visible and whose signature
   has the requested definition. A shadowed module cannot help here. */
let dot_on_type_parts = (~ctx, left, label): list(part) => {
  let name = Print.term(Typ(left));
  let field = Print.term(Label(label));
  let projected = Code(name ++ ".." ++ field);
  let fallback = [
    Code(name),
    Text(" is a type. A single dot selects from a module value"),
  ];
  /* A second dot helps only if this type supplies the requested
     entry. In particular a type variable need not be a tuple. */
  switch (Typ.head(ctx, left), Label.name(label)) {
  | ({ term: Prod(entries), _ }, Some(x))
      when Option.is_some(Typ.project_type(entries, x)) => [
      Code(name),
      Text(" is a type. Use "),
      projected,
    ]
  | ({ term: Sig(s), _ }, Some(x)) =>
    let members = Typ.sig_members(~ctx, s);
    let hidden = Typ.hidden_by(ctx, left, x);
    switch (Typ.signature_selection(None, members, x)) {
    | TypeStep =>
      let example =
        List.find_map(
          Ctx.get_var_entries(ctx),
          ~f=(v: Ctx.var_entry) => {
            let x = TyVar.written(v.name);
            Option.exists(Ctx.lookup_var(ctx, x), ~f=here =>
              Id.equal(v.id, here.id)
            )
            && Typ.is_module(ctx, v.typ)
            && Typ.equal_up_to_aliases(ctx, left, v.typ)
              ? Some(x ++ "." ++ field) : None;
          },
        );
      [
        Code(name),
        Text(" is a signature. Take "),
        Code(field),
        Text(" from a module with this signature"),
      ]
      @ Option.value_map(example, ~default=[], ~f=path =>
          [Text(", for example "), Code(path)]
        )
      @ (
        switch (hidden) {
        | None => [
            Text(". For the definition in the signature, use "),
            projected,
          ]
        | Some(t) => [Text(". The signature hides type "), Code(t)]
        }
      );
    | ModuleStep
        when
          Option.exists(Sig.find_value(members, x), ~f=Typ.is_module(ctx)) =>
      switch (hidden) {
      | None => [
          Code(name),
          Text(" is a signature. For the submodule's signature, use "),
          projected,
        ]
      | Some(t) => [
          Code(name),
          Text(" is a signature. It hides type "),
          Code(t),
        ]
      }
    | ModuleStep => fallback
    };
  | _ => fallback
  };
};

let want_module_parts = (name: Var.t, typ: Typ.t): list(part) => [
  Code(name),
  Text(" is a value of type "),
  Typ(typ),
  Text(", not a module"),
];

let want_product_parts = (~projection, ty: Typ.t): list(part) => [
  Text(
    projection
      ? "Expected a signature or tuple type, found type "
      : "Expected a tuple type, found type ",
  ),
  Typ(ty),
];

let module_member_is_type_parts = (name: Var.t): list(part) => [
  Code(name),
  Text(
    " is a type member of the module, not a value; use it in a type position",
  ),
];

let compare_fun_parts = ({ ty, found }: Mark.compare_fun): list(part) => {
  /* fun_in reports the offending type, even through an alias, tuple,
     sum or list. A member may contain it several levels down. */
  [Text("Values of type "), Typ(ty), Text(" cannot be compared: ")]
  @ (
    switch (found.members) {
    | [] when Typ.fast_equal(ty, found.ty) => [
        Text("functions have no equality"),
      ]
    | [] => [
        Text("the function type "),
        Typ(found.ty),
        Text(" has no equality"),
      ]
    | members => [
        Text("the type of member "),
        Code(String.concat(~sep=".", members)),
        Text(" includes the function type "),
        Typ(found.ty),
        Text(", which has no equality"),
      ]
    }
  );
};

let member_not_found_string = (~ctx, what, not_found) =>
  string_of_parts(ctx, member_not_found_parts(what, not_found));

let type_member_mismatch_string = (~ctx, name, ~expected, ~actual) =>
  string_of_parts(
    ctx,
    type_member_mismatch_parts(~ctx, name, ~expected, ~actual),
  );

/* Why `syn` does not fit `ana`: how their tuple shapes differ, if they do,
   or else the two types. */
let expectation_message =
    (
      ~written_size=?,
      ~is_undecided=false,
      ctx: Ctx.t,
      ~ana: Typ.t,
      ~syn: Typ.t,
    )
    : string =>
  switch (
    LabeledTupleStaticsHelpers.shape_mismatch_message(
      ~written_size?,
      ctx,
      ~ana,
      ~syn,
    )
  ) {
  | Some(parts) => string_of_parts(ctx, parts)
  | None when is_undecided || is_stopped(ctx, [ana, syn]) => comparison_stopped
  | None =>
    /* Without a signature to compare to, either arm of a conditional
       can supply this unexpected module. There is no preferred order.
       Against a signature, keep the order in which the user supplied
       its members. Other displays retain their own order too. */
    let syn =
      Typ.is_sig(syn) && !Typ.is_module(ctx, ana)
        ? Typ.in_message_order(syn) : syn;
    let typ = Print.typ_among(ctx, [ana, syn]);
    prn(
      "Expecting type %s but got inconsistent type %s",
      typ(ana),
      typ(syn),
    )
    |> with_unsaid(ctx, ~ana, [syn]);
  };

/* Suggest a signature only if writing it would resolve the mismatch. */
let signature_hint = (ctx: Ctx.t, ~ana: Typ.t, ~syn: Typ.t) =>
  if (!Compare.does_fit(ModuleHelpers.fits(~seal=true, ctx, ~ana, syn))
      || is_stopped(ctx, [ana, syn])) {
    None;
  } else if (Typ.hides_members(ctx, ana)) {
    Some(
      ". To hide a type, write the signature on the argument, as in f(A : { ... }). If f takes S, you can also write module B : S = A and call f(B)",
    );
  } else {
    Some(
      "; to leave out its other members, write the signature at the module, e.g. (m : S)",
    );
  };

let hidden_type = (error: Mark.hidden_error) =>
  switch (error) {
  | CompareHidden(name) =>
    prn(
      "The module hides type %s. Use a comparison function it provides",
      name,
    )
  | MemberKind(name, expected, actual) =>
    prn(
      "Type member %s has kind %s but its signature requires %s",
      name,
      TypKind.to_string(actual),
      TypKind.to_string(expected),
    )
  | SignatureOnly(name) =>
    prn(
      "The signature hides type %s. Select it through a module instead",
      name,
    )
  | Escapes(path, owner) =>
    prn(
      "Type %s is hidden and %s goes out of scope here. Return it in a module together with %s",
      path,
      owner,
      owner,
    )
  | Dependent(path, owner) =>
    prn(
      "Type %s is hidden and %s goes out of scope here. Share the type through a type parameter, as in poly a -> { type T = a; let x : a } -> a",
      path,
      owner,
    )
  };

let core_mark_string =
    (
      ~ap_result: option(Info.application)=None,
      ~cls: Cls.t,
      ctx: Ctx.t,
      ana: Typ.t,
      m: Mark.t,
    )
    : string => {
  switch (m) {
  | BadLabel(_) => "Invalid label"
  | InvalidLabel(name, []) =>
    prn(
      "Unexpected label %s; no labels were expected",
      Token.quote_label_when_necessary(name),
    )
  | InvalidLabel(name, expected) =>
    prn(
      "Unexpected label %s; expecting %s %s",
      Token.quote_label_when_necessary(name),
      List.length(expected) == 1 ? "label" : "labels",
      String.concat(
        ~sep=", ",
        List.map(~f=Token.quote_label_when_necessary, expected),
      ),
    )
  | DuplicateLabel(_, _) => "Duplicate label"
  | DuplicateVar(_, _) => "Duplicate variable"
  | ExpectedSignatureName => "Expected a variable name in a signature"
  | ExpectedTheoremName => "Not a valid theorem name"
  | UnexpectedLabelSort(_) => "Unexpected label sort"
  | BadToken(token) => prn("\"%s\" isn't a valid token", token)
  | IsMulti => "Broken expression"
  | CompareFun(c) => string_of_parts(ctx, compare_fun_parts(c))
  | FreeConstructor(name) =>
    "Constructor is not defined"
    ++ string_of_parts(ctx, correction(~ctx, ~ana, ~ap_result, cls, name))
  | CtrPatMissingArg(name) =>
    prn("Constructor %s needs an argument in a pattern", name)
  | CtrExtraArg(name) => prn("Constructor %s takes no argument", name)
  | ExpectationMismatch({ ana, syn, written_size, is_undecided }) =>
    expectation_message(~written_size?, ~is_undecided, ctx, ~ana, ~syn)
    ++ Option.value(signature_hint(ctx, ~ana, ~syn), ~default="")
  | NoMeet(PolyEq, tys)
  | NoMeet(_, tys) when Typ.is_syn_switch(ana) =>
    let tys = List.map(Typ.of_source(tys), ~f=Typ.in_message_order);
    is_stopped(ctx, tys)
      ? comparison_stopped
      : prn(
          "Expecting %s to have consistent types but got types: %s",
          String.lowercase(Cls.elements_noun(cls)),
          List.map(~f=Print.typ_among(ctx, tys), tys)
          |> String.concat(~sep=", "),
        )
        |> with_unsaid(ctx, tys);
  | HiddenType(error) => hidden_type(error)
  | NoMeet(wrap, _tys) =>
    let syn: Typ.t = SynTy.meet_of(wrap, Unknown(Internal) |> Typ.temp);
    switch (Typ.meet(ctx, ana, syn)) {
    | Some(_) => "(static error)"
    | None =>
      switch (ana.term, syn.term) {
      | (Label(_), _) => "Invalid label"
      /* Only a label has a message of its own. The general one shows the
         two types, whatever their forms. */
      | _ => expectation_message(ctx, ~ana, ~syn)
      }
    };
  /* Sort-specific marks, printed by the callers */
  | BuiltinError(_)
  | Free(_)
  | IsBadPartialAp(_)
  | InexhaustiveMatch(_)
  | InvalidUseMode(_)
  | BadTrivAp(_)
  | DotOperatorRequiresTuple
  | TupleExtensionRequiresTuples
  | LabelNotFound(_)
  | ModuleMissingMembers(_)
  | ModuleMemberNotFound(_)
  | ModuleMemberIsType(_)
  | SigDuplicateMember(_)
  | ModuleTypeMemberMismatch(_)
  | BadOperator(_)
  | BadLivelitModel(_)
  | IsLivelitName(_)
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TPatParamNotAtAliasHead(_)
  | TypFreeTypeVariable(_)
  | TypVariableCalled(_)
  | TypKindMismatch(_)
  | TypParamApplyNonArrowKind(_)
  | TypParamApplyArityMismatch(_)
  | TypFunApplyArityMismatch(_)
  | TypDuplicateConstructor(_)
  | TypWantPath
  | TypWantTypeFoundAp
  | TypWantProduct(_)
  | ModuleTypeMemberNotFound(_)
  | TypDotOnType(_)
  | TypWantModule(_)
  | TypEntryDependsOnItself(_)
  | TypOnlyItself(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | IsDeferral(_)
  | Redundant
  | ExpectedConstructor
  | ExpectedStringLiteral => "(static error)"
  };
};

let drv_error = (ctx: Ctx.t): (DrvInfo.error => string) =>
  fun
  | DrvInfo.BadToken(token) => prn("\"%s\" isn't a valid token", token)
  | DrvInfo.MultiHole => "Multiple holes in term"
  | DrvInfo.FreeVar => "Free variable"
  | DrvInfo.VarNoJoin(expect, actual) =>
    prn(
      "Expecting variable to have a derivation sort %s but got %s",
      DrvSort.to_string(expect),
      Print.typ_in(ctx, actual),
    )
  | DrvInfo.NoJoin(expect, actuals) =>
    prn(
      "Expecting terms to have a derivation sort of %s but got potential derivation sorts: %s",
      DrvSort.to_string(expect),
      List.map(~f=DrvSort.to_string, actuals) |> String.concat(~sep=", "),
    );

let exp_mark_to_string =
    (
      ~ap_result=None,
      ~cls: Cls.t,
      ~term: option(Exp.t)=?,
      ctx: Ctx.t,
      ana: Typ.t,
      m: Mark.t,
    )
    : string => {
  let common_from_core = () =>
    core_mark_string(~ap_result, ~cls, ctx, ana, m);
  switch (m) {
  | Free("abs") when Typ.is_arrow(Typ.head(ctx, ana)) => "Variable abs is not bound (for integer absolute value, use abs_int)"
  | Free(name) =>
    "Variable "
    ++ name
    ++ " is not bound"
    ++ string_of_parts(ctx, correction(~ctx, ~ana, ~ap_result, cls, name))
  | InexhaustiveMatch(_) => "Match is not exhaustive"
  | IsDeferral(InAp | InApNth(_)) => "(internal)"
  | IsDeferral(OutsideAp) => "Unused deferral"
  | IsBadPartialAp(NoDeferredArgs) => "Bad partial application"
  | IsBadPartialAp(ArityMismatch(_)) => "Bad partial application"
  | BuiltinError(ArgumentMustBeTuple) => "Argument must be a tuple"
  | BuiltinError(ProjectLabelsMissingLabels(labels)) =>
    prn(
      "Projected tuple does not have the following labels: %s",
      String.concat(~sep=", ", labels),
    )
  | BuiltinError(MissingLabels(labels)) =>
    prn(
      "Tuple does not have the following labels: %s",
      String.concat(~sep=", ", labels),
    )
  | BuiltinError(ToLvsMissingLabelsOnTuple(ty)) =>
    prn(
      "All entries in the argument must have labels, but some were not provided: %s",
      Print.typ_in(ctx, ty),
    )
  | BuiltinError(AtLeast2Arguments) => "Must have 2 or more direct arguments"
  | BuiltinError(Exactly2Arguments) => "Must have exactly 2 direct arguments"
  | BuiltinError(ArgumentMustBeListOfTuples) => "Argument must be a list of labeled tuples"
  | BuiltinError(PivotLabelIsNotString(ty)) =>
    prn("Pivot column must be a string, but got: %s", Print.typ_in(ctx, ty))
  | InvalidUseMode({ bad_typ, _ }) =>
    prn(
      "Cannot use type %s for number operators and literals.",
      Print.typ_in(ctx, bad_typ),
    )
  | BadTrivAp(ty) =>
    prn(
      "Function argument type \"%s\" inconsistent with ()",
      Print.typ_in(ctx, ty),
    )
  | DotOperatorRequiresTuple =>
    string_of_parts(ctx, dot_requires_module_or_tuple_parts)
  | ExpectedStringLiteral => "Expected a string literal"
  | TupleExtensionRequiresTuples => "Expected tuples for both arguments"
  | BadOperator(_) => "Invalid operator"
  | BadLivelitModel(_) => "Bad internal livelit model"
  | LabelNotFound(name, labels) =>
    string_of_parts(ctx, label_not_found_parts(name, labels))
  | HiddenType(error) => hidden_type(error)
  | ModuleMissingMembers(names) =>
    string_of_parts(ctx, module_missing_members_parts(names))
  | ModuleMemberNotFound(not_found) =>
    member_not_found_string(~ctx, "member", not_found)
  | ModuleMemberIsType(name) =>
    string_of_parts(ctx, module_member_is_type_parts(name))
  | ModuleTypeMemberMismatch({ name, expected, actual }) =>
    type_member_mismatch_string(~ctx, name, ~expected, ~actual)
  | IsLivelitName({ name, _ }) =>
    switch (Ctx.lookup_livelit(ctx, name)) {
    | None => "Livelit unbound and not found"
    | Some(_) => "(internal)"
    }
  | TypFunApplyArityMismatch({ expected, actual }) =>
    prn(
      "The polymorphic value takes %d type argument%s, got %d",
      expected,
      expected == 1 ? "" : "s",
      actual,
    )
  | TypFreeTypeVariable(_)
  | TypVariableCalled(_)
  | TypKindMismatch(_)
  | TypParamApplyNonArrowKind(_)
  | TypParamApplyArityMismatch(_)
  | TypDuplicateConstructor(_)
  | TypWantPath
  | TypWantTypeFoundAp
  | TypWantProduct(_)
  | ModuleTypeMemberNotFound(_)
  | TypDotOnType(_)
  | TypWantModule(_)
  | TypEntryDependsOnItself(_)
  | TypOnlyItself(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TPatParamNotAtAliasHead(_)
  | SigDuplicateMember(_) => "(internal)"
  | Redundant
  | ExpectedConstructor
  | ExpectedSignatureName
  | CtrPatMissingArg(_) => "(internal)"
  | ExpectedTheoremName
  | CtrExtraArg(_)
  | FreeConstructor(_)
  | BadToken(_)
  | BadLabel(_)
  | UnexpectedLabelSort(_)
  | InvalidLabel(_, _)
  | IsMulti
  | DuplicateLabel(_, _)
  | DuplicateVar(_, _)
  | NoMeet(_)
  | CompareFun(_) => common_from_core()
  | ExpectationMismatch({ ana, syn, _ }) =>
    switch (
      Option.bind(term, ~f=term =>
        ImplicitQuantification.type_arguments_message(
          ctx,
          term,
          ~with_subject=true,
          ~ana,
          ~syn,
        )
      )
    ) {
    | Some(parts) => string_of_parts(ctx, parts)
    | None => common_from_core()
    }
  };
};

let pat_marks_to_string =
    (~ap_result, ~cls: Cls.t, ctx: Ctx.t, ana: Typ.t, marks: list(Mark.t))
    : string =>
  switch (marks) {
  | [Redundant, ...tl] =>
    switch (Mark.highest(tl)) {
    | None => "Redundant"
    | Some(m) =>
      core_mark_string(~ap_result, ~cls, ctx, ana, m)
      ++ "; pattern is redundant"
    }
  | [ExpectedConstructor, ..._] => "Expected a constructor"
  /* As in the cursor inspector: any other mark is said by itself, the
     highest one first. */
  | _ =>
    switch (Mark.highest(marks)) {
    | None => "(static error)"
    | Some(m) => core_mark_string(~ap_result, ~cls, ctx, ana, m)
    }
  };

let typ_mark_string =
    (
      ~as_root=false,
      ~projection=false,
      ~kind_use=TypKind.Expect(Type),
      ctx: Ctx.t,
      m: Mark.t,
    )
    : string =>
  switch (m) {
  | TypFreeTypeVariable(name) when as_root =>
    string_of_parts(ctx, free_path_root_parts(name))
  | TypFreeTypeVariable(name)
      when ImplicitQuantification.is_left_out(ctx, name) =>
    prn(
      "Type variable %s is not bound; write typfun %s -> ... to bind it",
      name,
      name,
    )
  | TypFreeTypeVariable(name) =>
    switch (free_type_parts(~ctx, name)) {
    | Some(parts) => string_of_parts(ctx, parts)
    | None =>
      prn("Type variable %s is not bound", name)
      ++ string_of_parts(ctx, correction(~ctx, ~kind_use, Typ(Var), name))
    }
  | TypVariableCalled({ name, called }) =>
    prn("Type variable %s is called %s in this definition", name, called)
  | BadToken(token) => prn("\"%s\" isn't a valid type token", token)
  | TypWantConstructorFoundAp => "Expected a constructor, found application"
  | TypWantConstructorFoundType(ty) =>
    prn("Expected a constructor, found type %s", Print.typ_in(ctx, ty))
  | TypWantPath => want_path
  | TypWantTypeFoundAp => "Constructor application must be in sum"
  | TypDuplicateConstructor(name) =>
    prn("Constructor %s already used in this sum", name)
  | TypParseFailure => "Parse failure"
  | TypOnlyItself(name) => only_itself(name)
  | TypEntryDependsOnItself(ty) =>
    prn("The type of entry %s depends on itself", Print.typ_in(ctx, ty))
  | TypWantProduct(ty) =>
    string_of_parts(ctx, want_product_parts(~projection, ty))
  | HiddenType(name) => hidden_type(name)
  | ModuleTypeMemberNotFound(member, not_found) =>
    member_not_found_string(
      ~ctx,
      TypExpectation.module_member_to_string(member),
      not_found,
    )
  | TypDotOnType(left, label) =>
    string_of_parts(ctx, dot_on_type_parts(~ctx, left, label))
  | TypWantModule({ name, typ }) =>
    string_of_parts(ctx, want_module_parts(name, typ))
  | ModuleTypeMemberMismatch({ name, expected, actual }) =>
    type_member_mismatch_string(~ctx, name, ~expected, ~actual)
  | TypKindMismatch({ expected: Type, actual: Arrow(_) as actual }) =>
    prn(
      "Expected a type, but found a type function of kind %s; apply it to type arguments, e.g. %s",
      TypKind.to_string(actual),
      TypKind.example_application(~name="T", actual),
    )
  | TypKindMismatch({ expected, actual }) =>
    prn(
      "Expected kind %s, found kind %s",
      TypKind.to_string(expected),
      TypKind.to_string(actual),
    )
  | TypParamApplyNonArrowKind(_) => "Only type functions take type arguments"
  | TypParamApplyArityMismatch({ expected, actual, _ }) =>
    prn(
      "The type function expects %d type argument%s, got %d",
      expected,
      expected == 1 ? "" : "s",
      actual,
    )
  | ExpectationMismatch({ ana, syn, written_size, is_undecided }) =>
    expectation_message(~written_size?, ~is_undecided, ctx, ~ana, ~syn)
  | BadLabel(_) => "Invalid label"
  /* Not marks statics puts on a type. The marks on a label in it are on the
     label's own node. */
  | InvalidLabel(_)
  | DuplicateLabel(_)
  | BuiltinError(_)
  | Free(_)
  | IsBadPartialAp(_)
  | InexhaustiveMatch(_)
  | InvalidUseMode(_)
  | BadTrivAp(_)
  | DotOperatorRequiresTuple
  | TupleExtensionRequiresTuples
  | LabelNotFound(_)
  | BadOperator(_)
  | BadLivelitModel(_)
  | IsLivelitName(_)
  | UnexpectedLabelSort(_)
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TPatParamNotAtAliasHead(_)
  | TypFunApplyArityMismatch(_)
  | IsDeferral(_)
  | FreeConstructor(_)
  | CtrPatMissingArg(_)
  | CtrExtraArg(_)
  | CompareFun(_)
  | NoMeet(_)
  | Redundant
  | ExpectedConstructor
  | ExpectedSignatureName
  | ExpectedTheoremName
  | ExpectedStringLiteral
  | IsMulti
  | ModuleMissingMembers(_)
  | ModuleMemberNotFound(_)
  | ModuleMemberIsType(_)
  | SigDuplicateMember(_)
  | DuplicateVar(_) => "(static error)"
  };

/* A token or a term where an item of a signature belongs. */
let sig_not_an_item = "A signature item begins with let, type or module";

let sig_mark_string: Mark.t => string =
  fun
  | SigDuplicateMember(member) => {
      let (kind, name) =
        switch (member) {
        | Val(name, _) => ("Member", name)
        | TypeAbstract(name, _)
        | TypeManifest(name, _) => ("Type member", name)
        };
      prn("%s %s is declared more than once in this signature", kind, name);
    }
  | BadToken(token) =>
    prn("\"%s\" isn't a valid token. %s", token, sig_not_an_item)
  | IsMulti => sig_not_an_item
  | BuiltinError(_)
  | Free(_)
  | IsBadPartialAp(_)
  | InexhaustiveMatch(_)
  | InvalidUseMode(_)
  | BadTrivAp(_)
  | DotOperatorRequiresTuple
  | TupleExtensionRequiresTuples
  | LabelNotFound(_)
  | ModuleMissingMembers(_)
  | ModuleMemberNotFound(_)
  | ModuleMemberIsType(_)
  | BadOperator(_)
  | BadLivelitModel(_)
  | IsLivelitName(_)
  | ExpectationMismatch(_)
  | ModuleTypeMemberMismatch(_)
  | BadLabel(_)
  | InvalidLabel(_)
  | UnexpectedLabelSort(_)
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TypFreeTypeVariable(_)
  | TypVariableCalled(_)
  | TPatParamNotAtAliasHead(_)
  | TypKindMismatch(_)
  | TypParamApplyNonArrowKind(_)
  | TypParamApplyArityMismatch(_)
  | TypFunApplyArityMismatch(_)
  | TypDuplicateConstructor(_)
  | TypWantPath
  | TypWantTypeFoundAp
  | TypWantProduct(_)
  | TypEntryDependsOnItself(_)
  | TypOnlyItself(_)
  | HiddenType(_)
  | ModuleTypeMemberNotFound(_)
  | TypDotOnType(_)
  | TypWantModule(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | ExpectedStringLiteral
  | IsDeferral(_)
  | FreeConstructor(_)
  | CtrPatMissingArg(_)
  | CtrExtraArg(_)
  | CompareFun(_)
  | NoMeet(_)
  | Redundant
  | ExpectedConstructor
  | ExpectedSignatureName
  | ExpectedTheoremName
  | DuplicateLabel(_)
  | DuplicateVar(_) => "(static error)";

let tpat_mark_string: Mark.t => string =
  fun
  | TPatNotAVar(NotAParameter) => "Expected a type parameter, a name such as a"
  | TPatNotAVar(NotCapitalized | Other) => "Not a valid type name" //TODO: elaborate
  | TypOnlyItself(name) => only_itself(name)
  | TPatShadowsType(name, _) => "Can't shadow type " ++ name //TODO: elaborate
  | DuplicateVar(name, _) => prn("Duplicate type variable %s", name)
  | TPatParamNotAtAliasHead(name) =>
    prn(
      "%s(...) declares a parameterized type, which is only allowed as the name in a type alias",
      name,
    )
  | BuiltinError(_)
  | Free(_)
  | IsBadPartialAp(_)
  | InexhaustiveMatch(_)
  | InvalidUseMode(_)
  | BadTrivAp(_)
  | DotOperatorRequiresTuple
  | TupleExtensionRequiresTuples
  | LabelNotFound(_)
  | ModuleMissingMembers(_)
  | ModuleMemberNotFound(_)
  | ModuleMemberIsType(_)
  | ModuleTypeMemberMismatch(_)
  | HiddenType(_)
  | ModuleTypeMemberNotFound(_)
  | TypDotOnType(_)
  | TypWantModule(_)
  | SigDuplicateMember(_)
  | BadOperator(_)
  | BadLivelitModel(_)
  | IsLivelitName(_)
  | ExpectationMismatch(_)
  | BadToken(_)
  | BadLabel(_)
  | InvalidLabel(_)
  | UnexpectedLabelSort(_)
  | TypFreeTypeVariable(_)
  | TypVariableCalled(_)
  | TypKindMismatch(_)
  | TypParamApplyNonArrowKind(_)
  | TypParamApplyArityMismatch(_)
  | TypFunApplyArityMismatch(_)
  | TypDuplicateConstructor(_)
  | TypWantPath
  | TypWantTypeFoundAp
  | TypWantProduct(_)
  | TypEntryDependsOnItself(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | IsDeferral(_)
  | FreeConstructor(_)
  | CtrPatMissingArg(_)
  | CtrExtraArg(_)
  | CompareFun(_)
  | NoMeet(_)
  | Redundant
  | ExpectedConstructor
  | ExpectedSignatureName
  | ExpectedTheoremName
  | ExpectedStringLiteral
  | IsMulti
  | DuplicateLabel(_) => "(static error)";

let string_of_marks = (info: Info.t, marks: list(Mark.t)): string =>
  switch (info) {
  | InfoDrv(drv) =>
    switch (DrvInfo.error_of(drv)) {
    | Some(err) => drv_error(drv.ctx, err)
    | None => "(static error)"
    }
  | InfoExp({ ana, cls, user_term, _ } as exp) =>
    switch (Mark.highest(marks)) {
    | Some(m) =>
      String.concat(
        ~sep="; ",
        List.map([m, ...Mark.beside_members(marks)], ~f=m =>
          exp_mark_to_string(
            ~cls,
            ~term=user_term,
            ~ap_result=exp.ap_result,
            Info.ctx_of_mark(exp, m),
            ana,
            m,
          )
        ),
      )
    | None => "(static error)"
    }
  | InfoPat({ ctx, ana, cls, ap_result, _ }) =>
    pat_marks_to_string(~ap_result, ~cls, ctx, ana, marks)
  | InfoTyp({ ctx, cls, expects, kind_use, _ }) =>
    switch (marks) {
    | [] => "(static error)"
    | ms =>
      switch (Mark.highest(ms)) {
      | Some(m) =>
        typ_mark_string(
          ~kind_use,
          ~as_root=Cls.equal(cls, Typ(ModuleRef)),
          ~projection=TypExpectation.equal(expects, EntryExpected),
          ctx,
          m,
        )
      | None => ""
      }
    }
  | InfoTPat(_) =>
    switch (marks) {
    | [] => "(static error)"
    | ms =>
      switch (Mark.highest(ms)) {
      | Some(m) => tpat_mark_string(m)
      | None => ""
      }
    }
  /* A label has no expected type of its own; its marks read as they would
     on the expression holding it. */
  | InfoLabel({ ctx, cls, _ }) =>
    switch (Mark.highest(marks)) {
    | Some(IsMulti) => "Expected a single label"
    | Some(TypWantPath) => constructor_path
    | Some(ExpectedConstructor) => "Expected a constructor"
    | Some((HiddenType(_) | ModuleTypeMemberNotFound(_)) as m) =>
      typ_mark_string(ctx, m)
    | Some(m) =>
      exp_mark_to_string(~cls, ctx, Unknown(Internal) |> Typ.temp, m)
    | None => "(static error)"
    }
  /* A module item and the name of a module or fact. */
  | InfoHyp({ ctx, cls, _ })
  | InfoMPat({ ctx, cls, _ })
  | InfoMod({ ctx, cls, _ }) =>
    switch (Mark.highest(marks)) {
    | Some(m) =>
      exp_mark_to_string(~cls, ctx, Unknown(Internal) |> Typ.temp, m)
    | None => "(static error)"
    }
  | InfoSig(_) =>
    switch (Mark.highest(marks)) {
    | Some(m) => sig_mark_string(m)
    | None => "(static error)"
    }
  | Secondary(_) => "(static error)"
  };

let format_error = (term, error) =>
  prn("Error in term:\n  %s\nNature of error: %s", term, error);

let term_string_of: Info.t => string =
  fun
  | InfoDrv({ term, _ }) => Print.term(Drv(term))
  | InfoExp({ user_term, _ }) => Print.term(Exp(user_term))
  /* As it is written, without the label it is inferred to have. */
  | InfoPat({
      label_inference:
        Some(SingletonLabelInference({ pre_labeled_info: written, _ })),
      _,
    }) =>
    Print.term(Pat(written.user_term))
  | InfoPat({ user_term, _ }) => Print.term(Pat(user_term))
  | InfoTyp({ user_term, _ }) => Print.term(Typ(user_term))
  | InfoTPat({ user_term, _ }) => Print.term(TPat(user_term))
  | InfoMod({ user_term, _ }) => Print.term(Mod(user_term))
  | InfoSig({ user_term, _ }) => Print.term(Sig(user_term))
  | InfoMPat({ user_term, _ }) => Print.term(MPat(user_term))
  | InfoLabel({ user_term, _ }) => Print.term(Label(user_term))
  | InfoHyp({ user_term, _ }) => Print.term(Hyp(user_term))
  | Secondary(_) => failwith("ChatLSP: term_string_of: Secondary");

let all = (info_map: Statics.Map.t): list(string) => {
  Id.Map.fold(
    info_map, ~init=[], ~f=(~key as _id: Id.t, ~data as info: Info.t, acc) =>
    Info.is_error(info) ? [info, ...acc] : acc
  )
  |> List.dedup_and_sort(~compare=Poly.compare)
  |> List.map(~f=info => {
       let term = term_string_of(info);
       format_error(term, string_of_marks(info, Info.marks_of(info)));
     });
};
