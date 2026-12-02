open Util;
open Virtual_dom.Vdom;
open ProjectorBase;
open Language;

module M: Projector = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type model = unit;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type action = unit;

  /* The livelit applied, its model, and the scope its name is in. An
     evaluated term has no statics; its livelits are the builtin ones. */
  let applied = (info: info) =>
    switch (info.term_info) {
    | Some(
        Written(
          InfoExp({
            user_term:
              {term: Ap(_dir, {term: LivelitName(llname), _}, model), _},
            ctx,
            _,
          }),
        ),
      ) =>
      Some((llname, Language.ApArg.exp(model), ctx))
    | Some(
        Internal({
          term:
            Exp({
              term: Ap(_dir, {term: LivelitName(llname), _}, model),
              _,
            }),
          _,
        }),
      ) =>
      /* a model is a value, so it reads back as written */
      Readback.exp(model)
      |> Option.map(~f=model => (llname, model, Builtins.ctx_init(None)))
    | _ => None
    };

  let init = (any: Language.SyntaxTerm.any) =>
    switch (any) {
    | Exp({term: Ap(_dir, {term: LivelitName(_), _}, _), _})
    | Exp({
        term: Parens({term: Ap(_dir, {term: LivelitName(_), _}, _), _}),
        _,
      }) =>
      Some()
    | _ => None
    };

  let placeholder = (_model, info) => {
    switch (applied(info)) {
    | Some((llname, _, ctx)) =>
      /* Get the livelit size */
      switch (Ctx.lookup_livelit(ctx, llname)) {
      | Some(ll) => ll.size
      | None =>
        /* Default size */
        ProjectorCore.Shape.inline(32)
      }
    | None =>
      /* Default size */
      ProjectorCore.Shape.inline(32)
    };
  };

  let replace_model_term =
      (updated_model_term: SyntaxTerm.Exp.t, start_term: SyntaxTerm.any)
      : SyntaxTerm.any =>
    switch (start_term) {
    | Exp({term: Ap(Forward, name, _model), _} as rest) =>
      Exp({
        ...rest,
        term:
          Ap(Forward, name, SyntaxTerm.Fresh.Exp.arg(updated_model_term)),
      })
    | _ =>
      print_endline("Warning - LivelitProj.replace_model_term: not an Ap");
      start_term;
    };
  let update = (_model, _info, action) =>
    switch (action) {
    | _ => print_endline("Warning - LivelitProj.update: No action")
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
    let node =
      switch (applied(info)) {
      | Some((ll_name, model, ctx)) =>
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
              Attr.class_(LivelitName.to_string(ll_name)),
              Attr.id(Id.cls(info.id)),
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
