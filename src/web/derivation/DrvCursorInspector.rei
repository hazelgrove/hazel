let errc: string;
let okc: string;
let div_err:
  (~key: string=?, list(Virtual_dom.Vdom.Node.t)) => Virtual_dom.Vdom.Node.t;
let div_ok:
  (~key: string=?, list(Virtual_dom.Vdom.Node.t)) => Virtual_dom.Vdom.Node.t;
let drv_view:
  (~globals: Globals.t, Language.DrvInfo.t) => Virtual_dom.Vdom.Node.t;
