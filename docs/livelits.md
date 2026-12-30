# Livelits in Hazel

## Background

Hazel implements a version of the live literals (livelits) mechanism described in [our PLDI 2021 paper](https://hazel.org/papers/livelits-pldi2021.pdf), currently limited to:

- No parameters
- No splices
- No user-defined livelits (only builtins)

## Overview

A livelit is a live GUI widget which can be inserted into expressions and generates code by expansion to an expression of some given type. To invoke a livelit, insert the name of the livelit (always prefixed with ^) then press space.

Each livelit maintains an internal model, which we do not intend clients of the livelit to interact with. When testing a livelit you've created, you can unproject the livelit (by clicking the button on the bottom right of the Hazel UI) and edit this internal model directly.

Livelits live in the typing context, so they can be viewed using the context inspector, but currently there is no way to add new user-defined livelits.

## Creating a Built-in Livelit

A built-in livelit is created by implementing the `BuiltinLivelit` module type. The current structure uses OCaml modules to define livelits, which are converted into raw livelits (which use Hazel language encodings in preparation for future work on user-defined livelits) at compile time.

### Module Type for Built-in Livelits

The module type is `BuiltinLivelit` in `src/language/statics/LivelitCtx.re`:

```reasonml
type model_exp = TermBase.Exp.t;
type expansion_exp = TermBase.Exp.t;
type action_exp = TermBase.Exp.t;
type send_action = action_exp => Ui_effect.t(unit);

type view =
  | Vdom(Virtual_dom.Vdom.Node.t)
  | Html(TermBase.Exp.t);

/* Html handlers already produce Hazel actions. Only a virtual DOM
   drawing needs the callback to send an action itself. */
type builtin_view('model) =
  | HtmlView('model => TermBase.Exp.t)
  | VdomView(('model, send_action) => Virtual_dom.Vdom.Node.t);

module type BuiltinLivelit = {
  // Livelit name (used with ^ prefix to invoke)
  let name: string;
  type model_t;
  type expansion_t;
  type action_t;

  // Model type and related conversions
  let hazel_model_t: TermBase.Typ.t; // defines the type of model_exp
  let model_to_hazel: model_t => model_exp;
  let model_from_hazel: model_exp => option(model_t);
  let model_default: model_t;

  // Expansion type and related conversions
  let hazel_expansion_t: TermBase.Typ.t; // defines the type of expansion_exp
  let expand: model_t => expansion_t;
  let expand_to_hazel: expansion_t => expansion_exp;

  // Actions that update the model
  let hazel_action_t: TermBase.Typ.t; // defines the type of action_exp
  let action_from_hazel: action_exp => option(action_t);

  let update: (action_t, model_t) => model_t;

  // Slider and Emotion supply HtmlView. Js supplies VdomView.
  let view: builtin_view(model_t);

  // Size specification
  let size: Util.ProjectorShape.t;
};
```

A view of type `Html(m)` has attributes of type `Attr(m)` and children
of type `Html(m)`. Here `m` is the type of action the view sends. For
example, `Button([OnClick(Inc)], [Text("+")])` has type `Html(Msg)` when
`type Msg = + Inc + Dec`. In the same view, `OnClick(5)` is a type error.
For a page without events, use the unit type, as in
`let greeting : Html(()) = Div([], [Text("hi")]) in greeting`.
A child of an `Html(Msg)` page still needs type `Html(Msg)`, even if it
has no handlers of its own.

## Registering a New Livelit

After creating a module that implements the `BuiltinLivelit` interface, add it to the `livelits` list at the end of `src/language/Livelit.re`:

```reasonml
let livelits: list(raw_livelit) =
  [(module Slider), (module Emotion), (module Js), (module YourNewLivelit)]
  |> List.map(~f=raw_of_builtin);
```

## Styling Livelits

To add CSS to style your livelit, modify the `src/web/www/style/projectors/proj-livelit.css` file.
