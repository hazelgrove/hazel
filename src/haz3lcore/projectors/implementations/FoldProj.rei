[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  text: string,

};
module M: ProjectorBase.Projector;
module Preview: {
  let is_open: Util.Id.t => bool;
  let toggle: Util.Id.t => unit;
  let retain: Util.Id.t => unit;
  let finish_frame: unit => unit;
};
let inline: (~nested: bool, ~preview: unit => Virtual_dom.Vdom.Node.t, Util.Id.t, t) => Virtual_dom.Vdom.Node.t;
