type context = {inject: Language.TermBase.exp_t => Ui_effect.t(unit)};
type sub_handle =
  | IntervalHandle(Js_of_ocaml.Dom_html.interval_id)
  | EventHandle(unit => unit);
type active_subs = list(sub_handle);
let apply_handler:
  (context, Language.TermBase.exp_t, list(Language.TermBase.exp_t)) => unit;
let key_event_of_js:
  Js_of_ocaml.Js.t({
    ..
    altKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
    code:
      Js_of_ocaml.Js.gen_prop({
        ..
        get:
          Js_of_ocaml.Js.optdef(Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string)),
      }),
    ctrlKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
    key:
      Js_of_ocaml.Js.gen_prop({
        ..
        get:
          Js_of_ocaml.Js.optdef(Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string)),
      }),
    metaKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
    shiftKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
  }) =>
  Language.Grammar.exp_t(Language.IdTagged.IdTag.t);
let subscribe: (context, Language.TermBase.exp_t) => list(sub_handle);
let cleanup: active_subs => unit;
