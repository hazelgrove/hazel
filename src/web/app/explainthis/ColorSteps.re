open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type colorMap = Haz3lcore.Id.Map.t(string);

/*[@deriving sexp]*/
type t = (colorMap, int);

/* TODO: Hannah - Pick 7 or so distinct colors from the different color generator thing (HSLuv)
   Make sure distinguishable for color blind or greyscale
   - think about related colors for related concepts*/
/* Matches .highlight-a .. .highlight-f in explainthis.css. */
let child_colors = ["a", "b", "c", "d", "e", "f"];

let empty = (Haz3lcore.Id.Map.empty, 0);
let get_color = (id: Haz3lcore.Id.t, (mapping, index): t): (string, t) =>
  switch (Haz3lcore.Id.Map.find(mapping, id)) {
  | None =>
    let color =
      List.nth_exn(child_colors, index mod List.length(child_colors));
    let mapping = Haz3lcore.Id.Map.set(mapping, ~key=id, ~data=color);
    (color, (mapping, index + 1));
  | Some(color) => (color, (mapping, index))
  };

let to_list = (map: colorMap): list((Haz3lcore.Id.t, string)) => {
  Haz3lcore.Id.Map.to_alist(map);
};
