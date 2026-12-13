open Virtual_dom.Vdom;

module Point = {
  type t = {
    x: float,
    y: float,
  };
};

module Vector = {
  type t = {
    dx: float,
    dy: float,
  };
};

module Rect = {
  type t = {
    min: Point.t,
    width: float,
    height: float,
  };
};

module Path = {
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

  let cmdfudge = (~x=0., ~y=0., c: cmd): cmd => {
    let (h, v) = (x, y);
    switch (c) {
    | M({x, y}) =>
      M({
        x: x +. h,
        y: y +. v,
      })
    | L({x, y}) =>
      L({
        x: x +. h,
        y: y +. v,
      })
    | H({x}) => H({x: x +. h})
    | V({y}) => V({y: y +. v})
    | _ => c
    };
  };

  let m = (~x, ~y) =>
    M({
      x: Float.of_int(x),
      y: Float.of_int(y),
    });
  let h = (~x) => H({x: Float.of_int(x)});
  let v = (~y) => V({y: Float.of_int(y)});
  let scale_cmd = (~scale_x=1., ~scale_y=1.) =>
    fun
    | (Z | M(_) | L(_) | H(_) | V(_) | A_(_)) as cmd => cmd
    | M_({dx, dy}) =>
      M_({
        dx: scale_x *. dx,
        dy: scale_y *. dy,
      })
    | L_({dx, dy}) =>
      L_({
        dx: scale_x *. dx,
        dy: scale_y *. dy,
      })
    | H_({dx}) => H_({dx: scale_x *. dx})
    | V_({dy}) => V_({dy: scale_y *. dy});

  let scale_x = s => List.map(~f=scale_cmd(~scale_x=s));
  let scale_y = s => List.map(~f=scale_cmd(~scale_y=s));

  let reverse = List.rev_map(~f=scale_cmd(~scale_x=-1., ~scale_y=-1.));

  let string_of_flag =
    fun
    | false => "0"
    | true => "1";

  let string_of_command =
    fun
    | Z => "Z"
    | M({x, y}) => sprintf("M %f %f", x, y)
    | M_({dx, dy}) => sprintf("m %f %f", dx, dy)
    | L({x, y}) => sprintf("L %f %f", x, y)
    | L_({dx, dy}) => sprintf("l %f %f", dx, dy)
    | H({x}) => sprintf("H %f", x)
    | H_({dx}) => sprintf("h %f", dx)
    | V({y}) => sprintf("V %f", y)
    | V_({dy}) => sprintf("v %f", dy)
    | A_({rx, ry, x_axis_rotation, large_arc_flag, sweep_flag, dx, dy}) =>
      sprintf(
        "a %f %f %f %s %s %f %f",
        rx,
        ry,
        x_axis_rotation,
        string_of_flag(large_arc_flag),
        string_of_flag(sweep_flag),
        dx,
        dy,
      );

  let view = (~attrs: Attrs.t, path: t): Node.t => {
    let buffer = Buffer.create(List.length(path) * 20);
    path
    |> List.iter(~f=cmd => {
         Buffer.add_string(buffer, string_of_command(cmd));
         Buffer.add_string(buffer, " ");
       });
    Node.create_svg(
      "path",
      ~attrs=[Attr.create("d", Buffer.contents(buffer)), ...attrs],
      [],
    );
  };
};

/* A square icon built from raw SVG path data. Used for the small glyphs
 * that label UI affordances (rich-probe badges, toolbar buttons): the
 * caller supplies a viewBox and one path string per subpath, plus an
 * optional transform applied to each.
 *
 * Lives here rather than in a feature module because both the web layer
 * (Icons) and haz3lcore projectors need it, and util is below both. */
let icon_size = 20.;

let simple_icon = (~transform="", ~view: string, ds: list(string)): Node.t =>
  Node.create_svg(
    "svg",
    ~attrs=
      Attr.[
        create("viewBox", view),
        create("width", sprintf("%fpx", icon_size)),
        create("height", sprintf("%fpx", icon_size)),
        create("preserveAspectRatio", "none"),
      ],
    List.map(
      ~f=
        d =>
          Node.create_svg(
            "path",
            ~attrs=
              [Attr.create("d", d)]
              @ (
                String.equal(transform, "")
                  ? [] : [Attr.create("transform", transform)]
              ),
            [],
          ),
      ds,
    ),
  );
