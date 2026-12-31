open Util.WebUtil;
open Haz3lcore;

/* Variable binding/reference highlighting.
 *
 * Highlights related bindings and uses when the caret is on a variable
 * binding/reference. Supports variables, constructors, and type variables. */

/* Compute which IDs to highlight based on the currently indicated piece.
 * Suppressed while a user selection is active to avoid distracting flicker
 * as the caret sweeps across binders/references. */
let compute_caret_ids = (~info_map: PageStatics.t, z: Zipper.t): list(Id.t) => {
  switch (Indicated.site(z)) {
  | _ when !Selection.is_empty(z.selection) => []
  | Some(id) =>
    switch (PageStatics.sites(info_map, id)) {
    | Current(_, ids) => ids
    | Pending(_)
    | NotAsked => []
    }
  | None => []
  };
};

/* Render a single highlight overlay for an ID using Measured position data */
let highlight_of_id =
    (
      ~measured: Measured.t,
      ~font_metrics: FontMetrics.t,
      ~info_map: PageStatics.t,
      id: Id.t,
    )
    : list(Node.t) => {
  switch (Measured.find_by_id(id, measured)) {
  | Some(measurement) =>
    let sort_cls =
      switch (PageStatics.optional(PageStatics.lookup(id, info_map))) {
      | Some(ci) => Sort.to_string(Language.Info.sort_of(ci))
      | None => "Any"
      };
    [
      Node.div(
        ~attrs=[
          Attr.classes(["var-highlight", sort_cls]),
          DecUtil.abs_style(~font_metrics, measurement),
        ],
        [],
      ),
    ];
  | None => []
  };
};

/* Main view function: renders variable highlight overlays. */
let view =
    (
      ~measured: Measured.t,
      ~font_metrics: FontMetrics.t,
      ~info_map: PageStatics.t,
      z: Zipper.t,
    )
    : Node.t => {
  let ids = compute_caret_ids(~info_map, z);
  div_c(
    "var-highlights",
    List.concat_map(
      ~f=highlight_of_id(~measured, ~font_metrics, ~info_map),
      ids,
    ),
  );
};
