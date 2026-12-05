open Haz3lcore;
open Util;
open Virtual_dom.Vdom;

let view = (~font_metrics: FontMetrics.t, ~syntax: CachedSyntax.t, ~on_select) => {
  let views =
    Id.Map.bindings(syntax.inferred_types.entries)
    |> List.filter_map(~f=((id, entry: InferredTypes.entry)) => {
         let measurement =
           InferredTypes.visible(entry)
             ? TermData.extreme_measures(
                 id,
                 syntax.term_data,
                 syntax.measured,
               )
             : None;
         Option.map(
           measurement,
           ~f=((left, right)) => {
             let col =
               Option.is_some(entry.applied) ? right.col - 2 : left.col;
             let row = Option.is_some(entry.applied) ? right.row : left.row;
             let width =
               Option.is_some(entry.applied)
                 ? 2 : 1 + InferredTypes.extra_width(entry);
             Node.div(
               ~attrs=[
                 Attr.classes(["inferred-type-display"]),
                 Attr.create(
                   "style",
                   Printf.sprintf(
                     "left:%fpx;top:%fpx;width:%fpx;height:%fpx;",
                     Float.of_int(col) *. font_metrics.col_width,
                     Float.of_int(row) *. font_metrics.row_height,
                     Float.of_int(width) *. font_metrics.col_width,
                     font_metrics.row_height,
                   ),
                 ),
               ],
               [
                 InferredTypeControl.view(
                   ~candidates=entry.candidates,
                   ~selected=entry.selected,
                   ~applied=Option.is_some(entry.applied),
                   ~on_select=index =>
                   on_select(id, index)
                 ),
               ],
             );
           },
         );
       });
  Node.div(~attrs=[Attr.classes(["inferred-type-displays"])], views);
};
