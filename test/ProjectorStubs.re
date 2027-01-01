/* For projector tests that do not need to render embedded types or syntax. */
open Haz3lcore.ProjectorBase;
open Virtual_dom.Vdom;

let view_typ: View.typ =
    (~against as _=?, ~ctx as _, ~together as _=?, ~of_constructor as _=?, _) => Node.none;
let view_seg: View.seg =
    (
      ~background as _=?,
      ~classes as _=?,
      ~text_only as _=?,
      ~bare as _=?,
      _,
      _,
    ) => Node.none;
