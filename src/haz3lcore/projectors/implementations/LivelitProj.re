open Util;
open Virtual_dom.Vdom;
open ProjectorBase;
open Language;

/* The term-shape helpers are in their own unsealed module so tests can
   reach them; M below is sealed by the Projector signature. */
module Shape = {
  /* The statics at the projector's id describe the Projector node itself,
     and a slide's ^^livelit(...) invoke adds a Parens layer, so look
     through both (Exp.strip_wrappers). This is the single definition of
     what a livelit application looks like: get_model and init go through
     it, and replace_in_exp below matches the same shape. */
  let livelit_app = (e: Exp.t): option((string, Exp.t)) =>
    switch (Exp.strip_wrappers(e).term) {
    | Ap(_dir, {term: LivelitName(llname), _}, model) =>
      Some((llname, model))
    | Ap(_)
    /* Unreachable after Exp.strip_wrappers; listed for exhaustiveness. */
    | Parens(_)
    | Projector(_)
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
    | Tuple(_)
    | Label(_)
    | ExplicitNonlabel
    | TupLabel(_)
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
    | ModuleExp(_) => None
    };

  /* Rebuild the term with the model replaced, keeping any Parens and
     Projector layers that livelit_app looked through. */
  let rec replace_in_exp =
          (updated_model_term: TermBase.Exp.t, exp: TermBase.Exp.t)
          : option(TermBase.Exp.t) =>
    switch (exp.term) {
    | Ap(dir, {term: LivelitName(_), _} as name, _model) =>
      Some({
        ...exp,
        term: Ap(dir, name, updated_model_term),
      })
    | Parens(inner) =>
      switch (replace_in_exp(updated_model_term, inner)) {
      | Some(inner) =>
        Some({
          ...exp,
          term: (Parens(inner): TermBase.Exp.term),
        })
      | None => None
      }
    | Projector(data, inner) =>
      switch (replace_in_exp(updated_model_term, inner)) {
      | Some(inner) =>
        Some({
          ...exp,
          term: (Projector(data, inner): TermBase.Exp.term),
        })
      | None => None
      }
    | Ap(_)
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
    | Tuple(_)
    | Label(_)
    | ExplicitNonlabel
    | TupLabel(_)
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
    | ModuleExp(_) => None
    };

  let replace_model_term =
      (updated_model_term: TermBase.Exp.t, start_term: TermBase.Any.t)
      : TermBase.Any.t =>
    switch (start_term) {
    | Exp(exp) =>
      switch (replace_in_exp(updated_model_term, exp)) {
      | Some(exp) => Exp(exp)
      | None =>
        print_endline(
          "Warning - LivelitProj.replace_model_term: not a livelit application",
        );
        start_term;
      }
    | Pat(_)
    | Typ(_)
    | Rul(_)
    | TPat(_)
    | Mod(_)
    | Sig(_)
    | MPat(_)
    | Drv(_)
    | Any () =>
      print_endline("Warning - LivelitProj.replace_model_term: not an Exp");
      start_term;
    };
};

module M: Projector = {
  open Shape;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type model = unit;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type action = unit;

  let exp_statics = (info: info): option(Info.exp) =>
    switch (info.statics) {
    | Some(InfoExp(exp)) => Some(exp)
    | Some(InfoDrv(_))
    | Some(InfoPat(_))
    | Some(InfoTyp(_))
    | Some(InfoTPat(_))
    | Some(InfoMod(_))
    | Some(InfoSig(_))
    | Some(InfoMPat(_))
    | Some(Secondary(_))
    | None => None
    };

  let get_model = (info: info) =>
    switch (exp_statics(info)) {
    | Some({user_term, _}) => livelit_app(user_term)
    | None => None
    };

  let init = (any: Language.Any.t) =>
    switch (any) {
    | Exp(e) =>
      switch (livelit_app(e)) {
      | Some(_) => Some()
      | None => None
      }
    | Pat(_)
    | Typ(_)
    | Rul(_)
    | TPat(_)
    | Mod(_)
    | Sig(_)
    | MPat(_)
    | Drv(_)
    | Any () => None
    };

  let placeholder = (_model, info) => {
    let default = ProjectorCore.Shape.inline(32);
    switch (exp_statics(info)) {
    | Some(exp) =>
      switch (livelit_app(exp.user_term)) {
      | Some((llname, _)) =>
        /* Get the livelit size */
        switch (Ctx.lookup_livelit(exp.ctx, llname)) {
        | Some(ll) => ll.size
        | None => default
        }
      | None => default
      }
    | None => default
    };
  };

  let update = (_model, _info, action) =>
    switch (action) {
    | () => print_endline("Warning - LivelitProj.update: No action")
    };

  let focus_pointer = (id: Id.t) => {
    JsUtil.get_elem_by_id(Id.cls(id))##focus;
  };

  let focusable =
    Focusable.{
      pointer: Some(focus_pointer),
      keyboard: None,
    };

  let elaborate_syntax = false;
  let error = (_, _): option(ProjectorBase.error) => None;

  let view = ({info, parent, _}: View.args(model, action)) => {
    let ctx =
      switch (exp_statics(info)) {
      | Some(exp) => exp.ctx
      | None => Ctx.empty
      };

    let node =
      switch (get_model(info)) {
      | Some((ll_name, model)) =>
        let ll = Ctx.lookup_livelit(ctx, ll_name);

        switch (ll) {
        | Some(ll) =>
          let action_callback = (action: LivelitCtx.action_exp) => {
            let new_model = ll.update(action, model);

            let updated_segment =
              info.utility.lift_syntax(
                ~inline=true,
                replace_model_term(new_model),
                info.syntax,
              );

            switch (updated_segment) {
            | Some(s) => parent(SetSyntax(s))
            | None =>
              print_endline("Warning - LivelitProj.view: lift_syntax failed");
              Ui_effect.Ignore;
            };
          };

          let list_contents = ll.view(model, action_callback);
          Node.div(
            ~attrs=[
              Attr.class_(ll_name),
              Attr.id(Id.cls(info.id)),
              /* keep keys typed into the livelit's own controls out of the editor */
              Attr.on_keydown(_ => Effect.Stop_propagation),
            ],
            [list_contents],
          );
        | None =>
          print_endline("Warning - LivelitProj.view: not found in context");
          Node.text("No livelit found");
        };
      | None =>
        print_endline("Warning - LivelitProj.view: get is empty");
        Node.text("No livelit found");
      };

    View.mk(node);
  };
};
