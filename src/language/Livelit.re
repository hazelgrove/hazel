open LivelitCtx;
open Grammar;

type livelit_name = string;

/* A slider from 0 to 100, for a livelit whose action SetModel takes an Int. */
let range = (n: Bigint.t): html_exp => {
  open IdTagged.FreshGrammar;
  let handler =
    Exp.(
      fn(
        Pat.var("v"),
        Html.applied(
          "SetModel",
          ap(Forward, var("int_of_string"), var("v")),
        ),
        None,
        None,
      )
    );
  Html.(
    node(
      "input",
      [
        attr("type", "range"),
        value(Bigint.to_string(n)),
        attr("max", "100"),
        attr("min", "0"),
        on_input(handler),
      ],
      [],
    )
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
        Some(Atom(Int) |> Typ.fresh),
      ),
    ])
    |> Typ.fresh;
  let action_to_hazel: action_t => action_exp = (action: action_t) =>
    switch (action) {
    | SetModel(n) => Html.applied("SetModel", Atom(Int(n)) |> DHExp.fresh)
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

  let view = range;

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
        Some(Atom(Int) |> Typ.fresh),
      ),
    ])
    |> Typ.fresh;

  let action_to_hazel: action_t => action_exp = (action: action_t) =>
    switch (action) {
    | SetModel(n) => Html.applied("SetModel", Atom(Int(n)) |> DHExp.fresh)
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

  let view = (n: model_t): html_exp => {
    /* Calculate mouth curvature from the model value */
    /* Clamped to the slider's range: the model can be any integer, and the
       mouth leaves the face outside of it. */
    let level = Float.max(0.0, Float.min(100.0, Bigint.to_float(n)));
    let smile = (100.0 -. level) /. 100.0 *. 50.0 -. 25.0;
    let path_data =
      "M60 130 Q100 " ++ sprintf("%.1f", 130.0 -. smile) ++ " 140 130";
    open Html;
    let shape = (tag, attrs) =>
      node(
        tag,
        List.map(attrs, ~f=((name, value)) => attr(name, value)),
        [],
      );
    let circle = (cx, cy, r, attrs) =>
      shape("circle", [("cx", cx), ("cy", cy), ("r", r), ...attrs]);
    node(
      "div",
      [],
      [
        node(
          "svg",
          [attr("width", "200"), attr("height", "200")],
          [
            circle(
              "100",
              "100",
              "90",
              [("fill", "yellow"), ("stroke", "black")],
            ),
            circle("65", "80", "10", [("fill", "black")]),
            circle("135", "80", "10", [("fill", "black")]),
            shape(
              "path",
              [
                ("d", path_data),
                ("stroke", "black"),
                ("fill", "transparent"),
                ("stroke-width", "5"),
              ],
            ),
          ],
        ),
        range(n),
      ],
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

  type action_t =
    | SetCode(string)
    | Compute;

  /* Model type in Hazel: a 2-tuple of strings. */
  let hazel_model_t: TermBase.Typ.t =
    Prod([Typ.temp(Atom(String)), Typ.temp(Atom(String))]) |> Typ.fresh;

  /* Convert model to a Hazel expression. */
  let model_to_hazel: model_t => model_exp = (m: model_t) => {
    let code_expr = DHExp.fresh(Atom(String(m.code)));
    let result_expr = DHExp.fresh(Atom(String(m.result)));
    DHExp.fresh(Tuple([code_expr, result_expr]));
  };

  /* Convert a Hazel expression back to the model. */
  let model_from_hazel: model_exp => option(model_t) = (expr: model_exp) => {
    switch (expr.term) {
    | Tuple([
        { term: Atom(String(code)), _ },
        { term: Atom(String(result)), _ },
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

  /* The one place that leaves Hazel: Compute runs the code as JavaScript. */
  let update: (action_t, model_t) => model_t =
      (action: action_t, model: model_t) =>
    switch (action) {
    | SetCode(code) => {
        ...model,
        code,
      }
    | Compute => {
        ...model,
        result:
          Js_of_ocaml.Js.Unsafe.eval_string("String(" ++ model.code ++ ")")
          |> Js_of_ocaml.Js.to_string,
      }
    };

  let hazel_action_t: TermBase.Typ.t = {
    let variant = (name, arg) =>
      ConstructorMap.Variant(
        name,
        ConstructorMap.mk_variant_ann(~ids=[], ()),
        arg,
      );
    Sum([
      variant("SetCode", Some(Atom(String) |> Typ.fresh)),
      variant("Compute", None),
    ])
    |> Typ.fresh;
  };

  let action_to_hazel: action_t => action_exp =
    fun
    | SetCode(code) =>
      Html.applied("SetCode", DHExp.fresh(Atom(String(code))))
    | Compute => Html.ctor("Compute");

  let action_from_hazel: action_exp => option(action_t) = (expr: action_exp) =>
    switch (Html.ctor_of_exp(expr)) {
    | Some(("SetCode", Some(code))) =>
      Option.map(Html.string_of_exp(code), ~f=code => SetCode(code))
    | Some(("Compute", None)) => Some(Compute)
    | Some(_)
    | None => None
    };

  /* Render: show code input, a compute button, and the result. */
  let view = ({ code, result }: model_t): html_exp =>
    Html.(
      node(
        "div",
        [],
        [
          node(
            "input",
            [
              attr("type", "text"),
              value(code),
              on_input(ctor("SetCode")),
            ],
            [],
          ),
          node(
            "button",
            [on_click(action_to_hazel(Compute))],
            [text("Compute")],
          ),
          node("div", [], [text("Result: " ++ result)]),
        ],
      )
    );

  /* Reasonable default shape. */
  let size: Util.ProjectorShape.t = {
    vertical: Inline,
    horizontal: 40,
  };
};

let livelits: list(raw_livelit) =
  [(module Slider), (module Emotion), (module Js)]
  |> List.map(~f=raw_of_builtin);
