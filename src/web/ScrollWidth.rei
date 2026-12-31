/* Read each box with the shifts just solved for its displays. Its
   reservation and their positions change in the same write batch. */
let fit_code_boxes:
  (~shift: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => float) =>
  Util.AfterLayout.write;
