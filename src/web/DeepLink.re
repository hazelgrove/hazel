open Util;
open OptUtil.Syntax;

module Action = Haz3lcore.Action;
module Sidebar = SidebarModel.Settings;

/* A link that says where to land, read once at load:
 *
 *   ?slide=livelits-builtins       a documentation slide, by name (a pointer)
 *   ?name=Demo&share=<text>        a new scratchpad with this text (a snapshot)
 *   ?panel=probes                  the sidebar panel to open; `none` closes it
 *   ?caret=12,4                    the caret at line 12, column 4
 *   ?select=12,1-14,20             that span selected, instead of a caret
 *
 * Lines and columns are 1-based, as the gutter numbers them. A caret or a
 * selection needs a slide or a share to be in: without one it is ignored.
 * After landing, everything is ordinary state, saved as usual. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type target =
  /* A slide in the documentation deck, by name. It follows later edits to
     the slide, in whatever build the link is opened in. */
  | Documentation(string)
  /* A scratchpad made from this text. It shows exactly what was sent. */
  | Scratchpad({
      name: string,
      text: string,
    });

[@deriving (show({ with_path: false }), sexp, yojson)]
type position =
  | Caret(Point.t)
  | Select({
      from: Point.t,
      to_: Point.t,
    });

/* A position only means something inside a target, so it lives here and
   nowhere else. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type place = {
  target,
  position: option(position),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type panel_request =
  | Closed
  | Open(Sidebar.panel);

[@deriving (show({ with_path: false }), sexp, yojson)]
type request = {
  place: option(place),
  panel: option(panel_request),
};

let none: request = {
  place: None,
  panel: None,
};

/* --- Parsing --- */

/* Lowercase letters and digits only, for comparing names loosely:
   `livelits-builtins`, `Livelits / Builtins` and `LivelitsBuiltins` are the
   same slide. */
let loose_name = (s: string): string =>
  s |> String.lowercase |> String.filter(~f=Char.is_alphanum);

/* Past the end of any real line. Moving to a column past the end of a line
   lands at its end, so `select=12-14` selects three whole lines. */
let line_end = 10_000;

/* `<line>` or `<line>,<column>`, 1-based. */
let point = (~default_col: int, s: string): option(Point.t) => {
  let zero_based = n => max(n - 1, 0);
  let int = s => Int.of_string_opt(String.strip(s));
  switch (String.split(String.strip(s), ~on=',')) {
  | [row] =>
    let+ row = int(row);
    Point.{
      row: zero_based(row),
      col: zero_based(default_col),
    };
  | [row, col] =>
    let* row = int(row);
    let+ col = int(col);
    Point.{
      row: zero_based(row),
      col: zero_based(col),
    };
  | _ => None
  };
};

/* `<point>-<point>`. Without a column, the start is the head of its line and
   the end is the end of its line. */
let select = (s: string): option(position) =>
  switch (String.split(s, ~on='-')) {
  | [from, to_] =>
    let* from = point(~default_col=1, from);
    let+ to_ = point(~default_col=line_end, to_);
    Select({
      from,
      to_,
    });
  | _ => None
  };

/* The request in a query. `lookup` gives a parameter's value; an empty one
   counts as missing. A share wins over a slide, and a selection over a
   caret. */
let parse = (lookup: string => option(string)): request => {
  let param = name =>
    switch (lookup(name)) {
    | Some("")
    | None => None
    | Some(value) => Some(value)
    };
  let target =
    switch (param("share"), param("slide")) {
    | (Some(share), _) =>
      Some(
        Scratchpad({
          name: Option.value(param("name"), ~default="Unknown Share"),
          text: StringUtil.decompress(share),
        }),
      )
    | (None, Some(slide)) => Some(Documentation(slide))
    | (None, None) => None
    };
  /* a selection that does not read falls back to a caret that does */
  let caret = () =>
    param("caret")
    |> Option.bind(~f=point(~default_col=1))
    |> Option.map(~f=p => Caret(p));
  let position =
    switch (param("select") |> Option.bind(~f=select)) {
    | Some(_) as selected => selected
    | None => caret()
    };
  let panel =
    switch (param("panel") |> Option.map(~f=loose_name)) {
    | None => None
    | Some("none" | "off" | "closed") => Some(Closed)
    | Some(name) =>
      Sidebar.panel_of_url_name(name) |> Option.map(~f=p => Open(p))
    };
  {
    place:
      target
      |> Option.map(~f=target =>
           {
             target,
             position,
           }
         ),
    panel,
  };
};

/* The request in this page's URL. */
let current = (): request => parse(JsUtil.QueryParams.get_param);

/* --- Applying --- */

/* The request as it applies to what opened. A slide that matched none
   opened the stored editor instead, and the place, with its caret or
   selection, is dropped there: it was meant for another editor. `slide` is
   the name of the documentation slide that opened, if one did. */
let landed = (~slide: option(string), request: request): request =>
  switch (request.place, slide) {
  | (Some({ target: Documentation(wanted), _ }), Some(opened))
      when String.equal(loose_name(wanted), loose_name(opened)) => request
  | (Some({ target: Documentation(_), _ }), _) => {
      ...request,
      place: None,
    }
  | (Some({ target: Scratchpad(_), _ }), _)
  | (None, _) => request
  };

/* Which of `names` is `slide`, if any. */
let slide_index = (~slide: string, names: list(string)): option(int) =>
  List.findi(names, ~f=(_, name) =>
    String.equal(loose_name(name), loose_name(slide))
  )
  |> Option.map(~f=fst);

/* The settings with the request's panel over them. Each editor mode keeps
   its own sidebar, and settings are read before the mode is known, so the
   panel is set in every mode's: the link opens it whichever mode it lands
   in. */
let settings =
    (request: request, settings: Settings.Model.t): Settings.Model.t => {
  let over = (state: SidebarModel.Settings.panel_state) =>
    switch (request.panel) {
    | None => state
    | Some(Closed) => {
        ...state,
        show: false,
      }
    | Some(Open(panel)) => {
        panel,
        show: true,
      }
    };
  let m = settings.sidebar.by_mode;
  {
    ...settings,
    sidebar: {
      ...settings.sidebar,
      by_mode: {
        tutorial: over(m.tutorial),
        scratch: over(m.scratch),
        documentation: over(m.documentation),
        exercises: over(m.exercises),
        config: over(m.config),
      },
    },
  };
};

/* The editor action for the request's position, once the target is open. */
let action = (request: request): option(Action.t) => {
  let* { position, _ } = request.place;
  let+ position = position;
  switch (position) {
  | Caret(p) => Action.Move(Action.Point(p, None))
  | Select({ from, to_ }) => Action.Select(Action.PointToPoint((from, to_)))
  };
};

/* --- Building a link --- */

/* A name as it goes into a link: `Livelits / Builtins` becomes
   `livelits-builtins`, which `loose_name` reads back as the same slide. */
let slug = (s: string): string =>
  s
  |> String.lowercase
  |> String.map(~f=c => Char.is_alphanum(c) ? c : '-')
  |> String.split(~on='-')
  |> List.filter(~f=part => !String.is_empty(part))
  |> String.concat(~sep="-");

/* 1-based, as `point` reads it back. */
let point_param = (p: Point.t): string =>
  string_of_int(p.row + 1) ++ "," ++ string_of_int(p.col + 1);

/* The query for a request. `parse` reads it back as the same request, except
   that a slide's name comes back as its slug. A closed sidebar is written
   out, because a missing `panel` means "leave it as it is". */
let to_params = (request: request): list((string, string)) => {
  let target =
    switch (request.place) {
    | None => []
    | Some({ target: Documentation(slide), _ }) => [
        ("slide", slug(slide)),
      ]
    | Some({ target: Scratchpad({ name, text }), _ }) => [
        ("name", name),
        ("share", StringUtil.compress(text)),
      ]
    };
  let panel =
    switch (request.panel) {
    | None => []
    | Some(Closed) => [("panel", "none")]
    | Some(Open(p)) => [("panel", Sidebar.url_name_of_panel(p))]
    };
  let position =
    switch (request.place) {
    | Some({ position: Some(Caret(p)), _ }) => [("caret", point_param(p))]
    | Some({ position: Some(Select({ from, to_ })), _ }) => [
        ("select", point_param(from) ++ "-" ++ point_param(to_)),
      ]
    | None
    | Some({ position: None, _ }) => []
    };
  target @ panel @ position;
};

/* This page's address with the request as its query. */
let url = (request: request): string =>
  JsUtil.QueryParams.url_with(to_params(request));

/* A selection's ends, or a caret where they meet. */
let position_of_span = ((from, to_): (Point.t, Point.t)): position =>
  Point.equals(from, to_)
    ? Caret(from)
    : Select({
        from,
        to_,
      });

/* Where a copied link puts the reader: the zipper's selection, or else its
   caret. The ends are the selection's own, the anchor and the caret, and
   not those of the pieces in `selection.content`: a selection can start or
   end inside a token, and `content` then holds the whole token. A buffer
   (a suggestion not yet accepted) is not a selection. */
let position_of_zipper =
    (measured: Haz3lcore.Measured.t, z: Haz3lcore.Zipper.t): position => {
  open Haz3lcore;
  let caret = Zipper.Caret.point(measured, z);
  let anchor =
    Selection.is_buffer(z.selection)
      ? None : Zipper.selection_anchor_point(measured, z);
  switch (anchor) {
  | None => Caret(caret)
  | Some(anchor) =>
    Point.compare(anchor, caret) <= 0
      ? position_of_span((anchor, caret)) : position_of_span((caret, anchor))
  };
};
