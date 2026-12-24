open Util;
open Virtual_dom.Vdom;
open ProjectorBase;
open Language;

/* The term-shape helpers are in their own unsealed module so tests can
   reach them; M below is sealed by the Projector signature. */
module Shape = {
  /* The one definition of what a livelit application looks like: its name,
     its model, and how to rebuild the term around another model.

     The statics at the projector's id describe the Projector node itself,
     and a slide's ^^livelit(...) invoke adds a Parens layer, so look
     through both (Exp.split_wrappers) and put them back when rebuilding. */
  let split_livelit_app =
      (e: Exp.t): option((string, Exp.t, Exp.t => Exp.t)) => {
    let (core, rewrap) = Exp.split_wrappers(e);
    switch (core.term) {
    | Ap(dir, { term: LivelitName(llname), _ } as name, model) =>
      let with_model = new_model =>
        rewrap({
          ...core,
          term: Ap(dir, name, new_model),
        });
      Some((llname, model, with_model));
    | Ap(_)
    /* The peel above never leaves a Parens or a Projector on top; they are
       listed only so the match is exhaustive. */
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
  };

  let livelit_app = (e: Exp.t): option((string, Exp.t)) =>
    Option.map(split_livelit_app(e), ~f=((llname, model, _)) =>
      (llname, model)
    );

  let replace_in_exp =
      (updated_model_term: TermBase.Exp.t, exp: TermBase.Exp.t)
      : option(TermBase.Exp.t) =>
    Option.map(split_livelit_app(exp), ~f=((_, _, with_model)) =>
      with_model(updated_model_term)
    );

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
    | Label(_)
    | Drv(_)
    | Any () =>
      print_endline("Warning - LivelitProj.replace_model_term: not an Exp");
      start_term;
    };
};

module M: Projector = {
  open Shape;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = unit;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = unit;

  /* The statics at the projector, if they are an expression's. */
  let exp_info = (info: info): option(Info.exp) =>
    switch (info.statics) {
    | Some(InfoExp(exp)) => Some(exp)
    | Some(InfoDrv(_))
    | Some(InfoPat(_))
    | Some(InfoTyp(_))
    | Some(InfoTPat(_))
    | Some(InfoMod(_))
    | Some(InfoSig(_))
    | Some(InfoMPat(_))
    | Some(InfoLabel(_))
    | Some(Secondary(_))
    | None => None
    };

  let get_model = (info: info) =>
    switch (exp_info(info)) {
    | Some({ user_term, _ }) => livelit_app(user_term)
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
    | Label(_)
    | Drv(_)
    | Any () => None
    };

  let placeholder = (_model, info) => {
    let livelit =
      switch (exp_info(info)) {
      | Some({ ctx, user_term, _ }) =>
        switch (livelit_app(user_term)) {
        | Some((llname, _)) => Ctx.lookup_livelit(ctx, llname)
        | None => None
        }
      | None => None
      };
    switch (livelit) {
    | Some(ll) => ll.size
    | None =>
      /* Default size */
      ProjectorCore.Shape.inline(32)
    };
  };

  let update = (_model, _info, action) =>
    switch (action) {
    | _ => print_endline("Warning - LivelitProj.update: No action")
    };

  let focusable =
    Focusable.{
      pointer: Some(FocusEffect.schedule),
      keyboard: None,
    };

  let elaborate_syntax = false;
  let error = (_, _): option(ProjectorBase.error) => None;

  /* Whether a key event is aimed at a field whose text the user edits,
     which has shortcuts of its own, as its undo. :read-write is exactly
     those: no range, checkbox, button, submit, file or hidden input, and
     no contenteditable=false. */
  let in_text_field = (evt): bool =>
    Js_of_ocaml.Js.(
      to_bool(
        Unsafe.meth_call(
          Unsafe.get(evt, "target"),
          "matches",
          [|
            Unsafe.inject(
              string(
                "textarea:read-write, input:read-write, [contenteditable]:read-write",
              ),
            ),
          |],
        ),
      )
    );

  let view = ({ info, parent, _ }: View.args(model, action)) => {
    let ctx =
      switch (exp_info(info)) {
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

          let list_contents =
            switch (ll.view(model, action_callback)) {
            | LivelitCtx.Vdom(node) => node
            /* An HTML value's handlers make actions. */
            | LivelitCtx.Html(html) =>
              HazelDOM.render({ HazelDOM.inject: action_callback }, html)
            };
          Node.div(
            ~attrs=[
              Attr.class_(ll_name),
              Attr.id(Id.cls(info.id)),
              /* Keys typed into the livelit's own controls stay out of the
                 editor, but a shortcut (Ctrl or Cmd held) reaches it: after a
                 drag the slider keeps focus, and Ctrl+Z must still undo the
                 drag. A text field keeps its own shortcuts, as its undo. */
              Attr.on_keydown(evt =>
                (Key.ctrl_held(evt) || Key.meta_held(evt))
                && !in_text_field(evt)
                  ? Effect.Ignore : Effect.Stop_propagation
              ),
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
