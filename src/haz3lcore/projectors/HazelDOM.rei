open Virtual_dom.Vdom;
open Language;

/* Renders a value of type Html(m) (BuiltinsADT.HTML) to the page. */

/* Where a fired handler's msg goes, and what a payload handler that
   makes no msg (msg_of's error) does, given the handler and why. */
type t = {
  /* Prepare the original handler before applying even its first argument. */
  prepare_handler: DHExp.t => result(DHExp.t, string),
  /* A syntax editor can retain widgets in the result of applying a
     payload, before the evaluator assigns new IDs to the message. */
  restore_syntax: (DHExp.t, DHExp.t) => DHExp.t,
  inject: DHExp.t => Ui_effect.t(unit),
  no_msg: (DHExp.t, string) => Ui_effect.t(unit),
};

/* The msg a payload event makes: the handler applied to the payload,
   evaluated; an error if evaluation raises, runs past a step limit, or
   ends in something other than a value (a hole, an error hole). */
let msg_of:
  (
    ~env: Environment.t(Exp.t)=?,
    ~before_freshen: Exp.t => Exp.t=?,
    DHExp.t,
    DHExp.t
  ) =>
  result(DHExp.t, string);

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
  | Svg
  | MathML;

/* The namespace of Node(tag, attrs, children), from the namespace its
   parent makes children in, as the browser's parser decides it: svg starts
   SVG, and math starts MathML. */
let namespace_of: (~parent: namespace, string) => namespace;

/* The namespace an element makes its children in: its own, except that
   foreignObject, MathML text elements and HTML-encoded annotation-xml hold HTML. */
let kids_namespace:
  (~attrs: Language.DHExp.t=?, namespace, string) => namespace;

/* Anything that is not a value of type Html(m) draws as a marked hole, as
   does a refused tag (including scripts, document loaders, metadata, and
   SVG animation). Program attributes exclude raw event handlers, srcdoc,
   is, and URL lists. URL attributes accept relative references and HTTP(S), mailto and tel
   without ASCII control characters below space. An
   attribute that is not a value of type Attr (a hole, say), or names one
   the DOM refuses, is left off its element, and logged to the console.
   ~log is told once if children of a Keyed have equal keys. */
let render: (~log: string => unit=?, t, DHExp.t) => Node.t;

/* What render draws, or None where it draws only the marked hole: the
   whole value is not of type HTML. */
let read: (~log: string => unit=?, t, DHExp.t) => option(Node.t);

/* A single attribute. Tests can collect diagnostics in place of stderr. */
let render_attr:
  (~log: string => unit=?, ~tag: string=?, t, DHExp.t) => Attr.t;

/* Keys typed into the box around what a livelit or projector draws stay
   out of the editor, but a shortcut (Ctrl or Cmd held) reaches it: after
   a drag a slider keeps focus, and Ctrl+Z must still undo the drag. A
   text field (a textarea, a text input, a contenteditable element) keeps
   its own shortcuts, as its undo. A slider is no text field. */
let keep_keys: Attr.t;

/* For firing the event listener hook in renderer tests. */
let listener_id:
  Core.Type_equal.Id.t(
    (
      string,
      Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.event) => Ui_effect.t(unit),
    ),
  );
