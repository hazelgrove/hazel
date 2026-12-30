/* SVG icons and the 2D geometry (points, vectors, rects, paths) to draw them. */

let icon_size: float;
let simple_icon:
  (~transform: string=?, ~view: string, list(string)) =>
  Virtual_dom.Vdom.Node.t;
module Point: {
  type t = {
    x: float,
    y: float,
  };
};
module Vector: {
  type t = {
    dx: float,
    dy: float,
  };
};
module Rect: {
  type t = {
    min: Point.t,
    width: float,
    height: float,
  };
};
module Path: {
  type t = list(cmd)
  and cmd =
    | Z
    | M(Point.t)
    | M_(Vector.t)
    | L(Point.t)
    | L_(Vector.t)
    | H({x: float})
    | H_({dx: float})
    | V({y: float})
    | V_({dy: float})
    | A_({
        rx: float,
        ry: float,
        x_axis_rotation: float,
        large_arc_flag: bool,
        sweep_flag: bool,
        dx: float,
        dy: float,
      });
  let cmdfudge: (~x: float=?, ~y: float=?, cmd) => cmd;
  let m: (~x: int, ~y: int) => cmd;
  let h: (~x: int) => cmd;
  let v: (~y: int) => cmd;
  let scale_cmd: (~scale_x: float=?, ~scale_y: float=?, cmd) => cmd;
  let scale_x: (float, list(cmd)) => list(cmd);
  let scale_y: (float, list(cmd)) => list(cmd);
  let reverse: list(cmd) => list(cmd);
  let string_of_flag: bool => string;
  let string_of_command: cmd => string;
  let view: (~attrs: Virtual_dom.Vdom.Attrs.t, t) => Virtual_dom.Vdom.Node.t;
};
