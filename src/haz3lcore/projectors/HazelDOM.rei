open Virtual_dom.Vdom;
open Language;

/* Renders a value of type HTML (BuiltinsADT.HTML) to the page. */

/* Where a fired handler's msg goes, and what a payload handler that
   makes no msg (msg_of's error) does, given the handler and why. */
type t = {
  /* Check the original handler before applying even its first argument. */
  check_handler: DHExp.t => option(string),
  inject: DHExp.t => Ui_effect.t(unit),
  no_msg: (DHExp.t, string) => Ui_effect.t(unit),
  /* A livelit's splice, by the id its ref names: with None, the splice's
     code in its sub-editor; with Some(value), that value. None where the
     host has no such splice, which draws a marked hole. */
  splice_view: (string, option(DHExp.t)) => option(Node.t),
};

/* A host with no splices. */
let no_splices: (string, option(DHExp.t)) => option(Node.t);

/* The msg a payload event makes: the handler applied to the payload,
   evaluated; an error if evaluation raises, runs past a step limit, or
   ends in something other than a value (a hole, an error hole). */
let msg_of:
  (~env: Environment.t(Exp.t)=?, DHExp.t, DHExp.t) => result(DHExp.t, string);

/* Which constructor a value is, and its argument, if it is a constructor
   alone or applied. */
let constructor_of: DHExp.t => option((string, option(DHExp.t)));

/* The constructors drawn, by name: those of BuiltinsADT.HTML.t and
   BuiltinsADT.HTML.attr. */
let element_names: list(string);
let attr_names: list(string);

/* The namespace an element is made in. */
type namespace =
  | Html
  | Svg;

/* The namespace of Node(tag, attrs, children), from the namespace its
   parent makes children in, as the browser's parser decides it: svg starts
   SVG, and everything in SVG is SVG. */
let namespace_of: (~parent: namespace, string) => namespace;

/* The namespace an element makes its children in: its own, except that
   foreignObject holds HTML. */
let kids_namespace: (namespace, string) => namespace;

/* Anything that is not a value of type HTML draws as a marked hole. */
let render: (~compiled: HazelJitValue.view=?, t, DHExp.t) => Node.t;

/* What render draws, or None where it draws only the marked hole: the
   whole value is not of type HTML. */
let read: (t, DHExp.t) => option(Node.t);

/* Keys typed into the box around what a livelit or projector draws stay
   out of the editor, but a shortcut (Ctrl or Cmd held) reaches it: after
   a drag a slider keeps focus, and Ctrl+Z must still undo the drag. A
   text field (a textarea, a text input, a contenteditable element) keeps
   its own shortcuts, as its undo. A slider is no text field. */
let keep_keys: Attr.t;

/* Width in characters and height in lines on a root Div. */
let block_size: DHExp.t => option(Util.ProjectorShape.t);
