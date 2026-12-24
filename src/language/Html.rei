/* What a livelit draws, as a Hazel value. HazelDOM turns it into page
   elements. The type is in no typing context: a program can neither write
   nor see it. */

/* The type of HTML whose events are the actions of a livelit. */
let typ: (~action: Typ.t) => Typ.t;

/* Names separated by spaces and line ends. */
let words: string => list(string);

/* Building. */
let ctor: string => Exp.t;
let applied: (string, Exp.t) => Exp.t;
let text: string => Exp.t;
let node: (string, list(Exp.t), list(Exp.t)) => Exp.t;
let attr: (string, string) => Exp.t;
/* What an input holds: the property, as the attribute no longer shows once
   the user has typed. */
let value: string => Exp.t;
let on_click: Exp.t => Exp.t;
/* Takes a function from the input's text to an action. */
let on_input: Exp.t => Exp.t;

/* Reading, one level at a time. Nothing here is checked: names and values
   are as written, and HtmlSanitize decides which of them may be drawn. */
type elem =
  | Text(string)
  /* tag, attributes, children */
  | Element(string, list(Exp.t), list(Exp.t))
  | NotElement(string);
let elem_of_exp: Exp.t => elem;

type attr =
  | Attribute(string, string)
  | Value(string)
  | OnClick(Exp.t)
  | OnInput(Exp.t)
  | NotAttr(string);
let attr_of_exp: Exp.t => attr;

/* A constructor and what it is applied to, and a string, under any wrappers
   of the evaluator. */
let ctor_of_exp: Exp.t => option((string, option(Exp.t)));
let string_of_exp: Exp.t => option(string);
