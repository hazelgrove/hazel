open Language;
open Poly;

/* This module generates TyDi suggestions which depend
 * neither on the typing context nor the missing shards */

let leading_expander = " ";

/* Automatically collates most delimiters from Forms, notably all
 * mono delimiters, all infix operators, and all leading delimiters */
module Delims = {
  let leading = (sort: Sort.t): list(Token.t) =>
    Form.delims
    |> List.filter_map(~f=token => {
         let (lbl, _) = Form.Expansion.get(sort, token);
         !List.is_empty(Form.remold_candidates(lbl, sort))
         && List.length(lbl) > 1
         && token == List.hd_exn(lbl)
           ? Some(token ++ leading_expander) : None;
       })
    |> Token.sort_uniq;

  /* Items that are one keyword and what follows it, `let x : Int` and
     `module M : S` in a signature. */
  let prefix_keywords = (sort: Sort.t): list(Token.t) =>
    Form.delims
    |> List.filter(~f=token =>
         Form.compound_defs([token])
         |> List.exists(~f=((_, m): (Form.family, Mold.t)) =>
              m.out == sort && Mold.is_prefix_op(m)
            )
       )
    |> List.map(~f=token => token ++ leading_expander);

  let leading_sig = Token.sort_uniq(leading(Sig) @ prefix_keywords(Sig));
  let leading_exp = leading(Exp);
  let leading_pat = leading(Pat);
  let leading_typ = leading(Typ);
  /* Drv sorts: at the mold level Drv(Jdmt)/Drv(Ctx)/Drv(Prop) all collapse
     to Drv(Exp) (see DrvSort.re on the "remolding issue"), so we reuse the
     Drv(Exp) delim list for all of them. */
  let leading_drv_exp = leading(Drv(Exp));
  let leading_drv_typ = leading(Drv(Typ));
  let leading_drv_pat = leading(Drv(Pat));
  let leading_drv_tpat = leading(Drv(TPat));

  let leading = (sort: Sort.t): list(string) =>
    switch (sort) {
    | Exp => leading_exp
    | Pat => leading_pat
    | Typ => leading_typ
    | Sig => leading_sig
    | Drv(Jdmt | Ctx | Prop | Exp) => leading_drv_exp
    | Drv(Typ) => leading_drv_typ
    | Drv(Pat) => leading_drv_pat
    | Drv(TPat) => leading_drv_tpat
    | _ => []
    };

  /* compound forms only: single tokens registered merely as atoms
   * (e.g. infix-delimiter prefixes) are not infix suggestions */
  let infix = (sort: Sort.t): list(Token.t) =>
    Form.delims
    |> List.filter(~f=token =>
         Form.compound_defs([token])
         |> List.exists(~f=((_, m): (Form.family, Mold.t)) =>
              m.out == sort && Mold.is_infix_op(m)
            )
       )
    |> Token.sort_uniq;
  let infix_exp = infix(Exp);
  let infix_pat = infix(Pat);
  let infix_typ = infix(Typ);
  let infix_drv_exp = infix(Drv(Exp));
  let infix_drv_typ = infix(Drv(Typ));
  let infix_drv_pat = infix(Drv(Pat));
  let infix_drv_tpat = infix(Drv(TPat));
  let infix = (sort: Sort.t): list(string) =>
    switch (sort) {
    | Exp => infix_exp
    | Pat => infix_pat
    | Typ => infix_typ
    | Drv(Jdmt | Ctx | Prop | Exp) => infix_drv_exp
    | Drv(Typ) => infix_drv_typ
    | Drv(Pat) => infix_drv_pat
    | Drv(TPat) => infix_drv_tpat
    | _ => []
    };

  let const_mono = (sort: Sort.t): list(Token.t) =>
    Token.const_mono_delims
    |> List.filter(~f=token =>
         !List.is_empty(Form.remold_candidates([token], sort))
       )
    |> Token.sort_uniq;

  /* base_typs (String, Int, Float, Bool, Nat, SInt) have Exp/Pat-sort
   * molds (as constructors) but derive Unknown self types (free
   * constructors), which would match any expected type. Exclude them
   * from Exp and Pat suggestions; constructor suggestions come from
   * TyDiCtx.bound_constructors instead. They remain in Typ sort for
   * type-position completion. */
  let const_mono_exp =
    const_mono(Exp)
    |> List.filter(~f=t => !List.mem(Token.base_typs, t, ~equal=String.equal));
  let const_mono_pat =
    const_mono(Pat)
    |> List.filter(~f=t => !List.mem(Token.base_typs, t, ~equal=String.equal));
  let const_mono_typ = const_mono(Typ);
  let const_mono_drv_exp = const_mono(Drv(Exp));
  let const_mono_drv_typ = const_mono(Drv(Typ));
  let const_mono_drv_pat = const_mono(Drv(Pat));
  let const_mono_drv_tpat = const_mono(Drv(TPat));

  let const_mono = (sort: Sort.t): list(string) =>
    switch (sort) {
    | Exp => const_mono_exp
    | Pat => const_mono_pat
    | Typ => const_mono_typ
    | Drv(Jdmt | Ctx | Prop | Exp) => const_mono_drv_exp
    | Drv(Typ) => const_mono_drv_typ
    | Drv(Pat) => const_mono_drv_pat
    | Drv(TPat) => const_mono_drv_tpat
    | _ => []
    };
};

/* Specifies type information for syntactic forms. All tables are
 * derived from the grammar at startup: each suggestible token is
 * parsed to a minimal term (infix operators pick up convex holes as
 * operands via regrout; leading delimiters expand to their completed
 * forms) and run through Statics in an empty context; the resulting
 * term's type is the entry. */
module Typ = {
  let unk: Typ.t = Unknown(Internal) |> Typ.fresh;

  /* Consumers ignore Unknown provenance (is_consistent); normalize
   * for stable, deterministic table entries */
  let normalize_unknowns: Typ.t => Typ.t =
    Typ.map_term(
      ~f_typ=
        TypWalk.once((continue, ty) =>
          switch (Typ.written_term(ty)) {
          | Unknown(_) => Typ.temp(Unknown(Internal))
          /* Any other form is gone through for the unknown types in it. */
          | _ => continue(ty)
          }
        ),
    );

  let derive_self_ty = (token: Token.t): option(Typ.t) =>
    try(
      switch (Parser.to_term(token, ~root=Exp)) {
      | None => None
      | Some(term) =>
        /* The holes in a suggested form are still editable. In particular,
           either operand of a comma can acquire a label. */
        let (info_map, _) =
          Statics.mk(CoreSettings.on, Ctx.empty_pre_elaboration, term);
        switch (Id.Map.find(info_map, Exp.rep_id(term))) {
        | Some(InfoExp({ elab_syn_ty, _ })) =>
          Some(normalize_unknowns(elab_syn_ty))
        | Some(
            InfoDrv(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoMod(_) |
            InfoSig(_) |
            InfoMPat(_) |
            InfoLabel(_) |
            InfoHyp(_) |
            Secondary(_),
          )
        | None => None
        };
      }
    ) {
    | _ => None
    };

  /* Deliberately untyped: forms whose minimal-form self type is
   * inconsistent with the instances they are used to build, so a
   * typed entry would suppress the suggestion exactly where it is
   * wanted. "=" (labeled-tuple element) and "{" (module literal)
   * derive singleton/empty products, inconsistent with the n-ary
   * products in use. */
  let deliberately_untyped: list(Token.t) = ["=", "{" ++ leading_expander];

  let derive_table = (tokens: list(Token.t)): list((Token.t, Typ.t)) =>
    tokens
    |> List.filter(~f=t =>
         !List.mem(deliberately_untyped, t, ~equal=String.equal)
       )
    |> List.filter_map(~f=t =>
         derive_self_ty(t) |> Option.map(~f=ty => (t, ty))
       );

  /* Lazy: each entry runs Parser + Statics per token, which is pure
   * startup cost for the worker/CLI; forced at the suggestion call
   * sites (suggest_form). */
  let of_const_mono_delim: Lazy.t(list((Token.t, Typ.t))) =
    lazy(
      derive_table(
        Token.sort_uniq(Delims.const_mono(Exp) @ Delims.const_mono(Pat)),
      )
    );

  let of_infix_delim: Lazy.t(list((Token.t, Typ.t))) =
    lazy(
      derive_table(Token.sort_uniq(Delims.infix(Exp) @ Delims.infix(Pat)))
    );

  /* Leading delimiters (with expander) parse to their completed forms,
   * so e.g. "fun " derives Arrow(?, ?) and "[ " derives [?]. Only the
   * Exp/Pat domains matter: suggest_form consults the table only for
   * those sorts. */
  let of_leading_delim: Lazy.t(list((Token.t, Typ.t))) =
    lazy(
      derive_table(
        Token.sort_uniq(Delims.leading(Exp) @ Delims.leading(Pat)),
      )
    );

  /* Whether a form of type [self_ty] fits at [ci]. Where a `poly` is
     expected, an operand may also fit under the implicit typfuns that an
     introduction form gets there: `fun ` where `poly a -> a -> a` is. */
  let fits = (~is_operand: bool, ci: Info.t): (Typ.t => bool) =>
    switch (ci) {
    | InfoExp({ ana, ctx, _ }) when is_operand =>
      let (ctx_intro, ana_intro) =
        ImplicitQuantification.under_typfuns(ctx, ana);
      (
        self_ty =>
          Typ.is_consistent(ctx, ana, self_ty)
          || Typ.is_consistent(ctx_intro, ana_intro, self_ty)
      );
    | InfoExp({ ana, ctx, _ })
    | InfoPat({ ana, ctx, _ }) => Typ.is_consistent(ctx, ana)
    /* nothing says what is expected */
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoLabel(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoHyp(_)
    | InfoMPat(_)
    | InfoDrv(_)
    | Secondary(_) => (_ => true)
    };

  let filter_by =
      (
        ~fits: Typ.t => bool,
        self_tys: list((Token.t, Typ.t)),
        delims: list(string),
      )
      : list((Token.t, Typ.t)) =>
    List.filter_map(
      ~f=
        delim =>
          switch (List.Assoc.find(self_tys, delim, ~equal=Poly.equal)) {
          | _ when Form.is_annoying_delim(delim) => None
          | None => Some((delim, unk))
          | Some(self_ty) when fits(self_ty) => Some((delim, self_ty))
          | Some(_) => None
          },
      delims,
    );
};

let suggest_form =
    (~is_operand, ty_map, delims_of_sort, ci: Info.t): list(TyDiSuggestion.t) => {
  let sort = Info.sort_of(ci);
  let delims = delims_of_sort(sort);
  let filtered =
    Typ.filter_by(
      ~fits=Typ.fits(~is_operand, ci),
      Lazy.force(ty_map),
      delims,
    );
  switch (ci) {
  | InfoExp(_) =>
    List.map(
      ~f=
        ((content, ty)) =>
          TyDiSuggestion.{
            content,
            strategy: Exp(Common(NewForm(ty))),
          },
      filtered,
    )
  | InfoPat(_) =>
    List.map(
      ~f=
        ((content, ty)) =>
          TyDiSuggestion.{
            content,
            strategy: Pat(Common(NewForm(ty))),
          },
      filtered,
    )
  | InfoTyp({ expects, _ }) =>
    let typ_delims =
      switch (expects) {
      | ConstructorExpected(_)
      | VariantExpected(_)
      | ProjectionExpected => []
      | ProductExpected
      | EntryExpected =>
        /* A product can start with parentheses or a recursive binder.
           A dot or extension can still follow a name. */
        List.filter(delims, ~f=d =>
          !is_operand
          || d == "rec"
          ++ leading_expander
          || d == "("
          ++ leading_expander
          || d == "()"
        )
      | TypeExpected =>
        List.filter(delims, ~f=d =>
          !String.equal(d, "abs" ++ leading_expander)
        )
      | AnyKindExpected => delims
      };
    typ_delims
    |> List.map(~f=content =>
         TyDiSuggestion.{
           content,
           strategy: Typ(NewForm),
         }
       );
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | InfoDrv(_)
  | Secondary(_) =>
    delims
    |> List.map(~f=content =>
         TyDiSuggestion.{
           content,
           strategy: Typ(NewForm),
         }
       )
  };
};

let suggest_operator: Info.t => list(TyDiSuggestion.t) =
  suggest_form(~is_operand=false, Typ.of_infix_delim, Delims.infix);

let suggest_operand: Info.t => list(TyDiSuggestion.t) =
  suggest_form(~is_operand=true, Typ.of_const_mono_delim, Delims.const_mono);

let suggest_leading: Info.t => list(TyDiSuggestion.t) =
  suggest_form(~is_operand=true, Typ.of_leading_delim, Delims.leading);
