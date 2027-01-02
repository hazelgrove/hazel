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

/* Until statics catches up, typing in a name asks the same map about
   the same binding every frame. Keep just its last answer. Positions
   still come from this frame, and the weak key dies with the map. */
let last_query = Util.PhysMemo.create();

let related_ids = (~info_map, ci) => {
  let slot =
    Util.PhysMemo.find_or_add(last_query, info_map, ~compute=() => ref(None));
  switch (slot^) {
  | Some((previous, ids)) when phys_equal(previous, ci) => ids
  | Some(_)
  | None =>
    let ids = ids_from_info(~info_map, ci);
    slot := Some((ci, ids));
    ids;
  };
};

/* Compute which IDs to highlight based on the currently indicated piece.
 * Suppressed while a user selection is active to avoid distracting flicker
 * as the caret sweeps across binders/references. */
let compute_caret_ids =
    (~info_map: Language.Statics.Map.t, z: Zipper.t): list(Id.t) => {
  switch (Indicated.ci_of(z, info_map)) {
  | _ when !Selection.is_empty(z.selection) => []
  | Some(ci) => related_ids(~info_map, ci)
  | None => []
  };
};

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
  | Some(measurement) =>
    let sort_cls =
      switch (Language.Statics.Map.lookup(id, info_map)) {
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
