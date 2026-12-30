open Virtual_dom.Vdom;
open LivelitCtx;
open Grammar;

type livelit_name = string;

/* Values of type Html(m) (BuiltinsADT.HTML), for the built-in livelits to
   draw with. */
module HtmlValue = {
  open IdTagged.FreshGrammar.Exp;
  let ctr = (name: string, arg: DHExp.t): DHExp.t =>
    ap(Forward, constructor(name, None), arg);
  let str_pair = ((k, v)) => tuple([string(k), string(v)]);
  /* A list literal now carries its type; these are read by HazelDOM, not
     typed, so unknown. */
  let list_lit = list_lit(~ty=IdTagged.FreshGrammar.Typ.unknown(Internal));
  let elem = (name: string, attrs: list(DHExp.t), kids: list(DHExp.t)) =>
    ctr(name, tuple([list_lit(attrs), list_lit(kids)]));
  /* Node(tag, attrs, kids), with each attribute a Create(name, value) */
  let svg = (tag: string, attrs: list((string, string)), kids) =>
    ctr(
      "Node",
      tuple([
        string(tag),
        list_lit(List.map(attrs, ~f=a => ctr("Create", str_pair(a)))),
        list_lit(kids),
      ]),
    );
  /* SetModel's own type, arg -> ?: as a constructor that takes an
     argument, applied it is a value (Ascriptions.is_nullary). */
  let set_model_typ = (arg: Typ.t): Typ.t =>
    (Arrow(arg, Unknown(Internal) |> Typ.fresh): Typ.term) |> Typ.fresh;
  /* SetModel(arg), with arg of type arg_typ. Every livelit's action and
     the range input's handler build it here, so each is a value. A
     livelit's SetModel carries its model, so each passes hazel_model_t,
     the same type its hazel_action_t declares. */
  let set_model = (arg_typ: Typ.t, arg: DHExp.t): DHExp.t =>
    ap(
      Forward,
      constructor("SetModel", Some(Some(set_model_typ(arg_typ)))),
      arg,
    );
  /* The action a range input's text makes: SetModel(int_of_string(s)) */
  let set_model_of_text: DHExp.t =
    fn(
      IdTagged.FreshGrammar.Pat.var("s"),
      set_model(
        Typ.fresh(Atom(Int)),
        ap(Forward, var("int_of_string"), var("s")),
      ),
      None,
      None,
    );
  /* A range input from 0 to 100 showing n, which sets the model. */
  let range = (n: Bigint.t): DHExp.t =>
    ctr(
      "Input",
      list_lit([
        ctr("Type", string("range")),
        ctr("Min", string("0")),
        ctr("Max", string("100")),
        ctr("Value", string(Bigint.to_string(n))),
        ctr("OnInput", set_model_of_text),
      ]),
    );
};

// referenced in docs/livelits.md
module Slider: BuiltinLivelit = {
  let name = "slider";

  type model_t = Bigint.t;
  type expansion_t = Bigint.t;
  type action_t =
    | SetModel(model_t);

  let hazel_model_t: TermBase.Typ.t = Typ.temp(Atom(Int));
  let model_to_hazel: model_t => model_exp = (x: model_t) =>
    DHExp.fresh(Atom(Int(x)));
  let model_from_hazel: model_exp => option(model_t) = (x: model_exp) => {
    switch (x.term) {
    | Atom(Int(n)) => Some(n)
    /* A negative number as typed: a minus sign applied to a literal. */
    | UnOp(Int(Minus), { term: Atom(Int(n)), _ }) => Some(Bigint.neg(n))
    | _ => None
    };
  };
  let model_default: model_t = Bigint.of_int(50);

  let hazel_expansion_t: TermBase.Typ.t = Typ.temp(Atom(Int));
  let expand: model_t => expansion_t = (x: model_t) =>
    switch (x) {
    | n => n
    };
  let expand_to_hazel: expansion_t => expansion_exp = (x: expansion_t) =>
    switch (x) {
    | n => DHExp.fresh(Atom(Int(n)))
    };
  let update: (action_t, model_t) => model_t =
      (action: action_t, _model: model_t) => {
    switch (action) {
    | SetModel(n) => n
    };
  };

  let hazel_action_t: TermBase.Typ.t =
    Sum([
      Variant(
        "SetModel",
        ConstructorMap.mk_variant_ann(~ids=[], ()),
        Some(hazel_model_t),
      ),
    ])
    |> Typ.fresh;
  let action_to_hazel: action_t => action_exp = (action: action_t) =>
    switch (action) {
    | SetModel(n) =>
      HtmlValue.set_model(hazel_model_t, DHExp.fresh(Atom(Int(n))))
    };
  let action_from_hazel: action_exp => option(action_t) =
      (action: action_exp) => {
    switch (action.term) {
    | Ap(
        Forward,
        { term: Constructor("SetModel", _), _ },
        { term: Atom(Int(n)), _ },
      ) =>
      Some(SetModel(n))
    | _ => None
    };
  };

  /* Drawn as a value of type Html(m): the range input,
     whose handler makes the SetModel action. */
  let view = (model: model_t, _send_action) => {
    open HtmlValue;
    open IdTagged.FreshGrammar.Exp;
    let n = Bigint.to_string(model);
    let field = name =>
      tuple([
        string(name),
        ctr(
          "Input",
          list_lit([
            ctr("Title", string(name)),
            ctr("Value", string("")),
            ctr("OnInput", set_model_of_text),
          ]),
        ),
      ]);
    let rows = Bigint.(equal(rem(model, of_int(2)), zero))
      ? [field("a"), field("b"), field("c")]
      : [field("c"), field("b"), field("a")];
    Html(
      elem(
        "Div",
        [],
        [
          range(model),
          elem("Output", [ctr("Value", string(n))], []),
          ctr("Keyed", tuple([string("div"), list_lit([]), list_lit(rows)])),
        ],
      ),
    );
  };

  let size: Util.ProjectorShape.t = {
    vertical: Inline,
    horizontal: 20,
  };
};

module Emotion: BuiltinLivelit = {
  let name = "emotion";

  /* The model is an integer represented as Bigint.t */
  type model_t = Bigint.t;
  /* The expansion is a string representing the emotion */
  type expansion_t = string;
  type action_t =
    | SetModel(model_t);

  /* Hazel model type is an integer */
  let hazel_model_t: TermBase.Typ.t = Typ.temp(Atom(Int));

  let model_to_hazel: model_t => model_exp = (x: model_t) =>
    DHExp.fresh(Atom(Int(x)));

  let model_from_hazel: model_exp => option(model_t) = (x: model_exp) =>
    switch (x.term) {
    | Atom(Int(n)) => Some(n)
    /* A negative number as typed: a minus sign applied to a literal. */
    | UnOp(Int(Minus), { term: Atom(Int(n)), _ }) => Some(Bigint.neg(n))
    | _ => None
    };

  /* Default model value is 50 */
  let model_default: model_t = Bigint.of_int(50);

  /* Hazel expansion type is a String */
  let hazel_expansion_t: TermBase.Typ.t = Typ.temp(Atom(String));

  /* Compute the emotion based on the slider value:
     - less than 40: "sad"
     - greater than 70: "happy"
     - otherwise: "neutral" */
  let expand: model_t => expansion_t = (x: model_t) =>
    if (Bigint.(x < of_int(40))) {
      "sad";
    } else if (Bigint.(x > of_int(70))) {
      "happy";
    } else {
      "neutral";
    };

  let expand_to_hazel: expansion_t => expansion_exp = (x: expansion_t) =>
    DHExp.fresh(Atom(String(x)));

  let update: (action_t, model_t) => model_t =
      (action: action_t, _model: model_t) => {
    /* Update the model based on the action */
    switch (action) {
    | SetModel(n) => n
    };
  };

  /* Define the action type for Hazel */
  let hazel_action_t: TermBase.Typ.t =
    Sum([
      Variant(
        "SetModel",
        ConstructorMap.mk_variant_ann(~ids=[], ()),
        Some(hazel_model_t),
      ),
    ])
    |> Typ.fresh;

  let action_to_hazel: action_t => action_exp = (action: action_t) =>
    switch (action) {
    | SetModel(n) =>
      HtmlValue.set_model(hazel_model_t, DHExp.fresh(Atom(Int(n))))
    };

  let action_from_hazel: action_exp => option(action_t) =
      (action: action_exp) =>
    switch (action.term) {
    | Ap(
        Forward,
        { term: Constructor("SetModel", _), _ },
        { term: Atom(Int(n)), _ },
      ) =>
      Some(SetModel(n))
    | _ => None
    };

  let size =
    Util.ProjectorShape.{
      vertical: Block(10),
      horizontal: 20,
    };

  /* Drawn as a value of type Html(m): an SVG face whose
     mouth follows the model, above the range input. */
  let view = (model: model_t, _send_action) => {
    /* Clamped to the slider's range: the model can be any integer, and the
       mouth leaves the face outside of it. */
    let level = Float.max(0.0, Float.min(100.0, Bigint.to_float(model)));
    let smile = (100.0 -. level) /. 100.0 *. 50.0 -. 25.0;
    let path_data =
      "M60 130 Q100 " ++ sprintf("%.1f", 130.0 -. smile) ++ " 140 130";
    let circle = (cx, cy, r, fill, more) =>
      HtmlValue.svg(
        "circle",
        [("cx", cx), ("cy", cy), ("r", r), ("fill", fill)] @ more,
        [],
      );
    Html(
      HtmlValue.elem(
        "Div",
        [],
        [
          HtmlValue.svg(
            "svg",
            [("width", "200"), ("height", "200")],
            [
              circle("100", "100", "90", "yellow", [("stroke", "black")]),
              circle("65", "80", "10", "black", []),
              circle("135", "80", "10", "black", []),
              HtmlValue.svg(
                "path",
                [
                  ("d", path_data),
                  ("stroke", "black"),
                  ("fill", "transparent"),
                  ("stroke-width", "5"),
                ],
                [],
              ),
            ],
          ),
          HtmlValue.range(model),
        ],
      ),
    );
  };
};

module Js: BuiltinLivelit = {
  let name = "js";

  /* The model holds (code, result) both as strings. */
  type model_t = {
    code: string,
    result: string,
  };

  /* The expansion is just the result string. */
  type expansion_t = string;

  /* We update the entire model at once. */
  type action_t =
    | SetModel(model_t);

  /* Model type in Hazel: a 2-tuple of strings. */
  let hazel_model_t: TermBase.Typ.t =
    Prod([
      Unlabeled(Typ.temp(Atom(String))),
      Unlabeled(Typ.temp(Atom(String))),
    ])
    |> Typ.fresh;

  /* Convert model to a Hazel expression. */
  let model_to_hazel: model_t => model_exp = (m: model_t) => {
    let code_expr = DHExp.fresh(Atom(String(m.code)));
    let result_expr = DHExp.fresh(Atom(String(m.result)));
    DHExp.fresh(Tuple([Unlabeled(code_expr), Unlabeled(result_expr)]));
  };

  /* Convert a Hazel expression back to the model. */
  let model_from_hazel: model_exp => option(model_t) = (expr: model_exp) => {
    switch (expr.term) {
    | Tuple([
        Unlabeled({ term: Atom(String(code)), _ }),
        Unlabeled({ term: Atom(String(result)), _ }),
      ]) =>
      Some({
        code,
        result,
      })
    | _ => None
    };
  };

  /* Default model: "1 + 1" with empty result. */
  let model_default: model_t = {
    code: "1 + 1",
    result: "",
  };

  /* Expansion type in Hazel: a string. */
  let hazel_expansion_t: TermBase.Typ.t = Typ.temp(Atom(String));

  /* The expansion is just the current `result`. */
  let expand: model_t => expansion_t = (m: model_t) => m.result;

  let expand_to_hazel: expansion_t => expansion_exp = (res: expansion_t) =>
    DHExp.fresh(Atom(String(res)));

  /* Updating the model means storing the new model. */
  let update: (action_t, model_t) => model_t =
      (action: action_t, _oldModel: model_t) =>
    switch (action) {
    | SetModel(m) => m
    };

  /* Hazel action type: single variant with our product type. */
  let hazel_action_t: TermBase.Typ.t =
    Sum([
      Variant(
        "SetModel",
        ConstructorMap.mk_variant_ann(~ids=[], ()),
        Some(hazel_model_t),
      ),
    ])
    |> Typ.fresh;

  /* Convert action -> Hazel expression. */
  let action_to_hazel: action_t => action_exp = (action: action_t) =>
    switch (action) {
    | SetModel(m) =>
      let code_expr = DHExp.fresh(Atom(String(m.code)));
      let result_expr = DHExp.fresh(Atom(String(m.result)));
      let tuple_expr =
        DHExp.fresh(Tuple([Unlabeled(code_expr), Unlabeled(result_expr)]));

      HtmlValue.set_model(hazel_model_t, tuple_expr);
    };

  /* Convert Hazel expression -> action. */
  let action_from_hazel: action_exp => option(action_t) = (expr: action_exp) =>
    switch (expr.term) {
    | Ap(
        Forward,
        { term: Constructor("SetModel", _), _ },
        {
          term:
            Tuple([
              Unlabeled({ term: Atom(String(code)), _ }),
              Unlabeled({ term: Atom(String(result)), _ }),
            ]),
          _,
        },
      ) =>
      Some(
        SetModel({
          code,
          result,
        }),
      )
    | _ => None
    };

  /* Render: show code input, a compute button, and the result. */
  let view = (model: model_t, send_action) => {
    let { code, result } = model;

    Vdom(
      Node.div([
        /* Code input field */
        Node.input(
          ~attrs=[
            Attr.type_("text"),
            Attr.value(code),
            Attr.on_input_js_of_ocaml((_, v: string) => {
              /* Update the code, keep the same result */
              send_action(
                SetModel({
                  code: v,
                  result: model.result,
                }),
              )
            }),
          ],
          (),
        ),
        /* Compute button */
        Node.button(
          ~attrs=[
            Attr.on_click_js_of_ocaml(_ => {
              /* Evaluate the code and set the result */
              let evaluated =
                Js_of_ocaml.Js.Unsafe.eval_string("String(" ++ code ++ ")");

              send_action(
                SetModel({
                  code,
                  result: Js_of_ocaml.Js.to_string(evaluated),
                }),
              );
            }),
          ],
          [Node.text("Compute")],
        ),
        /* Display the current result */
        Node.div([Node.text("Result: " ++ result)]),
      ]),
    );
  };

  /* Reasonable default shape. */
  let size: Util.ProjectorShape.t = {
    vertical: Inline,
    horizontal: 40,
  };
};

let livelits: list(raw_livelit) =
  [(module Slider), (module Emotion), (module Js)]
  |> List.map(~f=raw_of_builtin);
