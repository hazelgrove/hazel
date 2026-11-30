/* TableRenderer - A reusable module for rendering interactive tables with column operations */
[@deriving (show({with_path: false}), sexp, yojson)]
type menu_state = option((int, Util.Menu.t));
[@deriving (show({with_path: false}), sexp, yojson)]
type m = {menu_state};
[@deriving (show({with_path: false}), sexp, yojson)]
type a =
  | CloseMenu
  | ShowMenu(int)
  | MenuAction(Util.Menu.action);
type v = (list(option(Language.LabelName.t)), list(list(Language.Exp.t))); /* (headers, rows) */

include
  RichProbe.RichProbe with
    type model = m and type action = a and type value = v;
