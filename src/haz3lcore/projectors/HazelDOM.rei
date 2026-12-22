/* Renders Hazel HTML values (BuiltinsADT.HTML) as virtual DOM. */

/* Where a dispatched msg is committed; see HazelDOM.re. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type commit =
  | State
  | Syntax;
/* Transient events (mouse down/move) preview the next model without
   committing it. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type gesture =
  | Transient
  | Commit;
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  inject: (gesture, Language.DHExp.t) => Ui_effect.t(unit),
  view_term: Language.DHExp.t => Virtual_dom.Vdom.Node.t,
  commit,
};
/* The syntax-commit msg for a payload event: m => handler((m, payload)). */
let payload_transform:
  (Language.DHExp.t, Language.DHExp.t) => Language.DHExp.t;
/* Whether a Node(tag, ...) is created in the SVG namespace. */
let is_svg_tag: string => bool;
let go: (t, Language.DHExp.t) => Virtual_dom.Vdom.Node.t;
