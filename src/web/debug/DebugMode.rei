[@deriving (show({with_path: false}), sexp, yojson)]
type action =
  | TurnOffDynamics
  | ClearStore;
let perform: action => unit;
let btn: (string, action) => Virtual_dom.Vdom.Node.t;
let view: Virtual_dom.Vdom.Node.t;
let go: unit => unit;
