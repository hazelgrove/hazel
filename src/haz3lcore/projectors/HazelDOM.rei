open Virtual_dom.Vdom;
open Language;

/* Renders a value of type Html(m) (BuiltinsADT.HTML) to the page. */

/* Where a fired handler's msg goes. */
type t = {inject: DHExp.t => Ui_effect.t(unit)};

/* The msg a payload event makes: the handler applied to the payload,
   evaluated; an error if evaluation raises, runs past a step limit, or
   ends in something other than a value (a hole, an error hole). */
let msg_of: (DHExp.t, DHExp.t) => result(DHExp.t, string);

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
   SVG, including directly under annotation-xml, and math starts MathML. */
type parent =
  | In(namespace)
  | AnnotationXml;
let namespace_of: (~parent: parent, string) => namespace;

/* The namespace an element makes its children in: its own, except that
   foreignObject, MathML text elements and HTML-encoded annotation-xml hold
   HTML. Other annotation-xml elements admit a direct SVG child. */
let kids_namespace: (~attrs: Language.DHExp.t=?, namespace, string) => parent;

/* Anything that is not a value of type Html(m) draws as a marked hole, as
   does a refused element. Node and Keyed exclude scripts, embedded
   documents, document metadata and SVG animation. Event attributes
   must use Hazel listeners. To exclude addresses that can run a script,
   href, xlink:href, src, action, formaction and data accept only relative
   references and http, https, mailto or tel schemes. Other resource
   attributes such as poster, ping and srcset are outside this check.
   Links retain native navigation. This renderer shares the page and
   does not isolate styles or external resources. An
   attribute that is not a value of type Attr (a hole, say), or names one
   the DOM refuses, is left off its element, and logged to the console.
   ~log is told once if children of a Keyed have equal keys. */
let render: (~log: string => unit=?, t, DHExp.t) => Node.t;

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
      (Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.event), ref(bool)) =>
      Ui_effect.t(unit),
    ),
  );
