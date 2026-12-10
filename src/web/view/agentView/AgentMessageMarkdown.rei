let href_if_safe: string => option(string);
let img_src_if_safe: string => option(string);
let translate_inline: Omd.inline('a) => list(Virtual_dom.Vdom.Node.t);
let heading: (int, list(Util.WebUtil.Node.t)) => Util.WebUtil.Node.t;
let translate_blocks: Omd.doc => list(Virtual_dom.Vdom.Node.t);
let view: string => Util.WebUtil.Node.t;
let close_dangling_inline: string => string;
let view_streaming: string => Util.WebUtil.Node.t;
