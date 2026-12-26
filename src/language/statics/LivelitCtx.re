open Util;

type model_state = {
  get: TermBase.Exp.t,
  set: TermBase.Exp.t => unit,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type model_exp = TermBase.Exp.t /* of type model_t */;
[@deriving (show({ with_path: false }), sexp, yojson)]
type expansion_exp = TermBase.Exp.t /* of type expansion_t */;
[@deriving (show({ with_path: false }), sexp, yojson)]
type action_exp = TermBase.Exp.t /* of type action_t */;
[@deriving (show({ with_path: false }), sexp, yojson)]
type send_action = action_exp => Ui_effect.t(unit);

/* What a livelit draws: virtual DOM made in OCaml, or a value of type
   HTML (BuiltinsADT.HTML) for HazelDOM to render, whose handlers make
   the livelit's actions (action_exp). */
type view =
  | Vdom(Virtual_dom.Vdom.Node.t)
  | Html(TermBase.Exp.t);
/* How a livelit's uses run in the editor. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type impl =
  /* Built in (Livelit.re): a new use's model, update and view are OCaml. */
  | Builtin({
      model_default: model_exp,
      update: (action_exp, model_exp) => model_exp,
      view: (model_exp, send_action) => view,
    })
  /* Defined in the program, `let ^name = def` (UserLivelit): def,
     elaborated. Its members init, update and view are Hazel functions,
     which the editor evaluates (UserLivelitEval). None when def is not a
     module expression, which is marked at def: it has no members to run. */
  | Defined(option(TermBase.Exp.t));
[@deriving (show({ with_path: false }), sexp, yojson)]
type raw_livelit = {
  name: string,
  id: Id.t,
  /* The variable a use's co-context records: a defined livelit's binder,
     `^name`, which its expansion reads (UserLivelit.expansion), or a
     builtin's name, as the statics recorded for every use before. */
  use_var: string,
  model_t: TermBase.Typ.t,
  expansion_t: TermBase.Typ.t,
  /* A use's expansion, given its model as written and as the statics
     elaborated it: a builtin reads the model as written, and a defined
     livelit's expansion runs it, so it takes it elaborated (elab). */
  expand: (~written: model_exp, ~elab: model_exp) => option(expansion_exp),
  action_t: TermBase.Typ.t,
  size: ProjectorShape.t,
  impl,
};

// referenced in docs/livelits.md
module type BuiltinLivelit = {
  let name: string;
  type model_t;
  type expansion_t;
  type action_t;

  let hazel_model_t: TermBase.Typ.t; /* defines model_exp type */
  let model_to_hazel: model_t => model_exp;
  let model_from_hazel: model_exp => option(model_t);
  let model_default: model_t;

  let hazel_expansion_t: TermBase.Typ.t; /* defines expansion_exp type */
  let expand: model_t => expansion_t;
  let expand_to_hazel: expansion_t => expansion_exp;

  let hazel_action_t: TermBase.Typ.t; /* defines action_exp type */
  let action_to_hazel: action_t => action_exp;
  let action_from_hazel: action_exp => option(action_t);

  let update: (action_t, model_t) => model_t;
  let view: (model_t, action_t => Ui_effect.t(unit)) => view;
  let size: ProjectorShape.t;
};

/* Convert a BuiltinLivelit module into a rawLivelit record */
let raw_of_builtin = (module B: BuiltinLivelit): raw_livelit => {
  name: B.name,
  id: Id.mk_str(B.name),
  use_var: B.name,
  model_t: B.hazel_model_t,
  expansion_t: B.hazel_expansion_t,
  expand: (~written, ~elab as _) =>
    B.model_from_hazel(written)
    |> Option.map(~f=m => B.expand(m) |> B.expand_to_hazel),
  action_t: B.hazel_action_t,
  size: B.size,
  impl:
    Builtin({
      model_default: B.model_to_hazel(B.model_default),
      update: (action: action_exp, model: model_exp) =>
        B.model_to_hazel(
          B.update(
            B.action_from_hazel(action) |> Option.value_exn,
            B.model_from_hazel(model) |> Option.value_exn,
          ),
        ),
      view: (model: model_exp, send_action: send_action) => {
        switch (B.model_from_hazel(model)) {
        | Some(m) =>
          B.view(m, action => send_action(B.action_to_hazel(action)))
        | None => Vdom(Virtual_dom.Vdom.Node.text("Error: invalid model"))
        };
      },
    }),
};
