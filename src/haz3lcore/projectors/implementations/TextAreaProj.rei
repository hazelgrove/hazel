module M: ProjectorBase.Projector;

/* What a key pressed in the text does. Those that may be a shortcut are left to
   the page. */
let key_handler:
  (
    Util.Id.t,
    ~parent: ProjectorBase.external_action => Ui_effect.t(unit),
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.keyboardEvent)
  ) =>
  Virtual_dom.Vdom.Effect.t(unit);
let string_of: Language.TermBase.any_t => option(string);
/* Only the deletion that makes multiline text single-line changes its
 * presentation. Existing single-line projectors and ordinary edits stay put.
 * Browser selection offsets are UTF-16; the resulting code caret is graphemes. */
let joined_string:
  (string, int, int, Util.Direction.t) => option((string, int));
