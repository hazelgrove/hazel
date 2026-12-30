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
  /* The last failed write belongs to this box, not the program. */
  type model = option(string);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = option(string);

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

  let init = (any: Language.Any.t) =>
    switch (any) {
    | Exp(e) =>
      switch (livelit_app(e)) {
      | Some(_) => Some(None)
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

  /* A defined livelit's use (LivelitCtx.Defined): the definition's value,
     the model as the statics elaborated it (as its expansion is given it),
     and the HTML view answers for that model (UserLivelitEval); or why the
     use can't be drawn. */
  let defined_drawing =
      (
        info: info,
        ~binder: Id.t,
        ~elab_term: Exp.t,
        def: option(Exp.t),
        model: Exp.t,
      )
      : result((Exp.t, Exp.t, Exp.t), string) =>
    switch (def) {
    /* The statics' own message for the definition: it gives no members to
       run. */
    | None =>
      let (words, code) = UserLivelit.not_module_message;
      Error(words ++ code);
    | Some(def) =>
      switch (Exp.find_by_id(Exp.rep_id(model), elab_term)) {
      | Some(model_elab)
          when
            !UserLivelit.model_value(~written=model, ~elaborated=model_elab) =>
        Error(Language.UserLivelit.closed_model_message)
      | Some(model_elab) =>
        let view = UserLivelitEval.view(~use=info.id);
        Result.bind(
          UserLivelitEval.definition(
            ~statics_at=info.statics_at,
            ~binder,
            def,
          ),
          ~f=value =>
          Result.map(view(value, model_elab), ~f=html =>
            (value, model_elab, html)
          )
        );
      /* The statics elaborate every use's model in place. */
      | None => Error("No elaborated model")
      }
    };

  /* The widest a box saying why a use can't be drawn gets, in columns,
     before its message wraps. */
  let error_columns = 60;

  /* A box that holds err whole: as wide as its words need, up to
     error_columns, with a column of padding each side, and as many rows as
     they fill at that width, wrapped at spaces as its CSS wraps them. A
     word wider than the box is broken across rows. */
  let error_shape = (err: string): ProjectorCore.Shape.t => {
    let lines =
      List.fold(
        String.split(err, ~on=' '),
        ~init=[],
        ~f=(lines, word) => {
          let width = Unicode.Width.columns_of_string(word);
          switch (lines) {
          | [line, ...rest] when line + 1 + width <= error_columns => [
              line + 1 + width,
              ...rest,
            ]
          | _ => [width, ...lines]
          };
        },
      );
    let rows =
      List.sum((module Int), lines, ~f=line =>
        max(1, (line + error_columns - 1) / error_columns)
      );
    let widest = min(error_columns, List.fold(lines, ~init=0, ~f=Int.max));
    ProjectorCore.Shape.{
      horizontal: widest + 2,
      vertical: rows <= 1 ? Inline : Block(rows - 1),
    };
  };

  let placeholder = (failure, info): ProjectorCore.Shape.t => {
    /* Default size */
    let default = ProjectorCore.Shape.inline(32);
    switch (exp_info(info)) {
    | None => default
    | Some({ ctx, user_term, elab_term, _ }) =>
      switch (livelit_app(user_term)) {
      | None => default
      | Some((llname, model)) =>
        switch (Ctx.lookup_livelit(ctx, llname)) {
        | None => default
        | Some({ impl: LivelitCtx.Builtin(_), size, _ }) => size
        | Some({ impl: LivelitCtx.Defined(def), id: binder, size, _ }) =>
          switch (defined_drawing(info, ~binder, ~elab_term, def, model)) {
          | Ok(_) =>
            switch (failure) {
            | None => size
            | Some(reason) =>
              let message = error_shape(reason);
              let rows = (s: ProjectorCore.Shape.t) =>
                switch (s.vertical) {
                | Inline => 1
                | Tab(n)
                | Block(n) => n + 1
                };
              ProjectorCore.Shape.{
                horizontal: max(size.horizontal, message.horizontal),
                vertical: Block(rows(size) + rows(message) - 1),
              };
            }
          | Error(err) => error_shape(err)
          }
        }
      }
    };
  };

  let update = (_, _, failure: action): model => failure;

  /* Evaluation substitutes captured values into returned functions. Check
     what would actually be written, including names inside those functions. */
  let writable = (value: Exp.t) =>
    switch (
      List.find(Exp.free_vars(value), ~f=name =>
        Option.is_none(Environment.lookup(Builtins.env_init, name))
      )
    ) {
    | Some(name) =>
      Error(
        "The model still refers to " ++ name ++ ". It needs a closed value.",
      )
    | None when !UserLivelit.runtime_model_value(value) =>
      Error("The update did not return a value.")
    | None => Ok(value)
    };

  let focusable =
    Focusable.{
      pointer: Some(FocusEffect.schedule),
      keyboard: None,
    };

  let elaborate_syntax = false;
  let error = (_, _): option(ProjectorBase.error) => None;

  let error_view = (err: string): Node.t =>
    Node.div(
      ~attrs=[Attr.classes(["livelit-error"]), Attr.title(err)],
      [Node.text(err)],
    );

  let view =
      ({ model: failure, info, parent, local, _ }: View.args(model, action))
      : View.t =>
    switch (exp_info(info)) {
    | None => View.mk(Node.text("No livelit found"))
    | Some({ ctx, user_term, elab_term, _ }) =>
      switch (livelit_app(user_term)) {
      | None => View.mk(Node.text("No livelit found"))
      | Some((ll_name, model)) =>
        /* Writes a new model into the program in place of the use's. */
        let refuse = reason => local(Some("Model unchanged. " ++ reason));
        let write = (new_model: Exp.t) => {
          let syntax =
            try(
              info.utility.lift_syntax(
                ~inline=true,
                replace_model_term(new_model),
                info.syntax,
              )
            ) {
            | _ => None
            };
          switch (syntax) {
          | Some(s) =>
            let send = parent(SetSyntax(s));
            switch (failure) {
            | None => send
            | Some(_) => Effect.Many([local(None), send])
            };
          | None => refuse("The new model could not be converted to code.")
          };
        };
        /* What the box draws, and its class: a built-in's name, which its
           CSS styles, but never a defined livelit's, as a name chosen in a
           program could be any class of the page. */
        let drawn =
          switch (Ctx.lookup_livelit(ctx, ll_name)) {
          | None => Ok((ll_name, Node.text("No livelit found")))
          | Some({ impl: LivelitCtx.Builtin({ update, view, _ }), _ }) =>
            let send = action => write(update(action, model));
            switch (view(model, send)) {
            | LivelitCtx.Vdom(node) => Ok((ll_name, node))
            /* An HTML value's handlers make actions. */
            | LivelitCtx.Html(html) =>
              Ok((
                ll_name,
                HazelDOM.render(
                  {
                    HazelDOM.inject: send,
                    /* on_payload has logged why. */
                    check_handler: _ => None,
                    no_msg: (_, err) => refuse(err),
                  },
                  html,
                ),
              ))
            };
          | Some({ impl: LivelitCtx.Defined(def), id: binder, _ }) =>
            defined_drawing(info, ~binder, ~elab_term, def, model)
            |> Result.map(~f=((value, model_elab, html)) => {
                 let inject = action =>
                   switch (
                     Result.bind(
                       UserLivelitEval.update(value, model_elab, action),
                       ~f=writable,
                     )
                   ) {
                   | Ok(new_model) => write(new_model)
                   | Error(err) => refuse(err)
                   };
                 (
                   "defined-livelit",
                   HazelDOM.render(
                     {
                       HazelDOM.inject,
                       check_handler: _ => None,
                       no_msg: (_, err) => refuse(err),
                     },
                     html,
                   ),
                 );
               })
          };
        switch (drawn) {
        | Ok((cls, node)) =>
          let drawing =
            Node.div(
              ~attrs=[
                Attr.class_(cls),
                Attr.id(Id.cls(info.id)),
                HazelDOM.keep_keys,
              ],
              [node],
            );
          switch (failure) {
          | None => View.mk(drawing)
          | Some(reason) =>
            View.mk(
              ~error=true,
              Node.div(
                ~attrs=[Attr.class_("livelit-refused")],
                [error_view(reason), drawing],
              ),
            )
          };
        | Error(err) => View.mk(~error=true, error_view(err))
        };
      }
    };
};
