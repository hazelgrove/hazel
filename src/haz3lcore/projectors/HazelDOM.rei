open Virtual_dom.Vdom;
open Language;

/* Renders an HTML value (BuiltinsADT.HTML) to the page. Only the
   elements and attributes named below are drawn. */

/* Where a fired handler's msg goes. */
type t = {inject: DHExp.t => Ui_effect.t(unit)};

/* The msg a payload event makes: the handler applied to the payload,
   evaluated. */
let msg_of: (DHExp.t, DHExp.t) => result(DHExp.t, string);

/* The constructors the renderer draws: every one of BuiltinsADT.HTML.t
   and BuiltinsADT.HTML.attr. */
let element_names: list(string);
let attr_names: list(string);

let render: (t, DHExp.t) => Node.t;
