type dims = {
  width: int,
  height: int,
  left: int,
  top: int,
};
type fdims = {
  width: float,
  height: float,
  left: float,
  top: float,
};
let fzero: fdims;
let pos_str: (~d: dims, ~fudge: fdims=?, FontMetrics.t) => string;
let abs_dims: Haz3lcore.Measured.measurement => dims;
let abs_style:
  (
    ~font_metrics: FontMetrics.t,
    ~fudge: fdims=?,
    Haz3lcore.Measured.measurement
  ) =>
  Virtual_dom.Vdom.Attr.t;
let code_svg_sized:
  (
    ~font_metrics: FontMetrics.t,
    ~absolute: bool=?,
    ~measurement: Haz3lcore.Measured.measurement,
    ~base_cls: list(string)=?,
    ~path_cls: list(string)=?,
    ~attr: list(Virtual_dom.Vdom.Attr.t)=?,
    ~fudge: fdims=?,
    list(Util.SvgUtil.Path.cmd)
  ) =>
  Virtual_dom.Vdom.Node.t;
let position:
  (
    ~style: string=?,
    ~height_fudge: float=?,
    ~width: int=?,
    ~height: int=?,
    ~scale: float=?,
    ~font_metrics: FontMetrics.t,
    Util.Point.t
  ) =>
  Virtual_dom.Vdom.Attr.t;
let abs_position:
  (
    ~height_fudge: float=?,
    ~scale: float=?,
    ~font_metrics: FontMetrics.t,
    Util.Point.t
  ) =>
  Virtual_dom.Vdom.Attr.t;
let code_svg:
  (
    ~font_metrics: FontMetrics.t,
    ~origin: Util.Point.t,
    ~base_cls: list(string)=?,
    ~path_cls: list(string)=?,
    ~height_fudge: float=?,
    ~id: string=?,
    ~abs_pos: bool=?,
    ~scale: float=?,
    list(Util.SvgUtil.Path.cmd)
  ) =>
  Virtual_dom.Vdom.Node.t;
