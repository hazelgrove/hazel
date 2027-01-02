open Util.WebUtil;
open Haz3lcore;

/* Variable binding/reference highlighting.
 *
 * Highlights related bindings and uses when the caret is on a variable
 * binding/reference. Supports variables, constructors, and type variables. */

/* Compute highlight IDs from an Info.t, excluding the source ID.
 * At the label of a projection (`M.x` or `M.T`), indication points to the
 * projection (`.`), while `var_highlight_ids` collects the label's id. */
let ids_from_info =
    (~info_map: Language.Statics.Map.t, ci: Language.Info.t): list(Id.t) => {
  let current_id =
    switch (ci) {
    | InfoExp({ user_term: { term: Dot(_, label), _ }, _ })
    | InfoTyp({
        user_term:
          {
            term: ProdProjection(_, label) | Path(Select(_, _, label)),
            _,
          },
        _,
      }) =>
      Language.Label.rep_id(label)
    | InfoTyp(_)
    | InfoExp(_)
    | InfoPat(_)
    | InfoTPat(_)
    | InfoDrv(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoHyp(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | Secondary(_) => Language.Info.id_of(ci)
    };
  Language.Statics.Map.var_highlight_ids(info_map, ci)
  |> List.filter(~f=id => !Id.equal(id, current_id));
};

/* Compute which IDs to highlight based on the currently indicated piece.
 * Suppressed while a user selection is active to avoid distracting flicker
 * as the caret sweeps across binders/references. */
let compute_caret_ids =
    (~info_map: Language.Statics.Map.t, z: Zipper.t): list(Id.t) => {
  switch (Indicated.ci_of(z, info_map)) {
  | _ when !Selection.is_empty(z.selection) => []
  | Some(ci) => ids_from_info(~info_map, ci)
  | None => []
  };
};

/* The highlight's sort class (sorts.css), which colors it. An id statics
   does not know gets no class and so no sort color. */
let sort_classes = (ci: option(Language.Info.t)): list(string) =>
  Option.to_list(Option.map(~f=Language.Info.class_of, ci));

/* Render a single highlight overlay for an ID using Measured position data */
let highlight_of_id =
    (
      ~measured: Measured.t,
      ~font_metrics: FontMetrics.t,
      ~info_map: Language.Statics.Map.t,
      id: Id.t,
    )
    : list(Node.t) => {
  switch (Measured.find_by_id(id, measured)) {
  | Some(measurement) => [
      Node.div(
        ~attrs=[
          Attr.classes([
            "var-highlight",
            ...sort_classes(Language.Statics.Map.lookup(id, info_map)),
          ]),
          DecUtil.abs_style(~font_metrics, measurement),
        ],
        [],
      ),
    ]
  | None => []
  };
};

/* Main view function: renders variable highlight overlays. */
let view =
    (
      ~measured: Measured.t,
      ~font_metrics: FontMetrics.t,
      ~info_map: Language.Statics.Map.t,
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
