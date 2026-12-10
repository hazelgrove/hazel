let string_of: Language.Any.t => option(string);
let get: ProjectorBase.info => string;
let put: (ProjectorBase.info, string) => Base.segment;
let focus_parent_editor: Util.Id.t => unit;
let key_handler:
  (
    Util.Id.t,
    ~parent: ProjectorBase.external_action => Virtual_dom.Vdom.Effect.t(unit),
    Js_of_ocaml.Js.t({
      ..
      altKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
      code:
        Js_of_ocaml.Js.gen_prop({
          ..
          get:
            Js_of_ocaml.Js.Optdef.t(
              Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string),
            ),
        }),
      ctrlKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
      key:
        Js_of_ocaml.Js.gen_prop({
          ..
          get:
            Js_of_ocaml.Js.Optdef.t(
              Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string),
            ),
        }),
      metaKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
      shiftKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
    })
  ) =>
  Virtual_dom.Vdom.Effect.t(unit);
let textarea:
  (
    ProjectorBase.info,
    ~parent: ProjectorBase.external_action => Ui_effect.t(unit),
    string
  ) =>
  Virtual_dom.Vdom.Node.t;
module M: ProjectorBase.Projector;
