open Virtual_dom.Vdom;
open Language;

/* Renders a value of type HTML (BuiltinsADT.HTML) to the page. */

/* Where a fired handler's msg goes. */
type t = {inject: DHExp.t => Ui_effect.t(unit)};

/* The msg a payload event makes: the handler applied to the payload,
   evaluated; an error if evaluation raises. */
let msg_of: (DHExp.t, DHExp.t) => result(DHExp.t, string);

/* The constructors drawn, by name: those of BuiltinsADT.HTML.t and
   BuiltinsADT.HTML.attr. */
let element_names: list(string);
let attr_names: list(string);

/* Anything that is not a value of type HTML draws as a marked hole. */
let render: (t, DHExp.t) => Node.t;
