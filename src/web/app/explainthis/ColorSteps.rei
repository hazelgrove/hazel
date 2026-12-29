[@deriving (show({ with_path: false }), sexp, yojson)]
type colorMap = Haz3lcore.Id.Map.t(string);
type t = (colorMap, int);
let child_colors: list(string);
let empty: (Haz3lcore.Id.Map.t('c), int);
let get_color: (Haz3lcore.Id.t, t) => (string, t);
let to_list: colorMap => list((Haz3lcore.Id.t, string));
