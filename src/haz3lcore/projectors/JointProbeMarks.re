/* What the joint slicer tells statics probe views: pinning, the shared type view, hover. */

open Util;

type key = (Id.t, Language.Slicer.side);

type look = {
  pinned: bool,
  hovered: bool,
  influenced: bool,
  shade: option(string),
};

let looks: ref(list((key, look))) = ref([]);

let version: ref(int) = ref(0);

let bump = () => version := version^ + 1;

let hover: ref(option(key) => unit) = ref(_ => ());

let release: ref(list(key) => unit) = ref(_ => ());

let faded: ref(Id.t => bool) = ref(_ => false);

let remove: ref(key => Virtual_dom.Vdom.Effect.t(unit)) =
  ref(_ => Virtual_dom.Vdom.Effect.Ignore);

let remove_dynamic: ref(Id.t => Virtual_dom.Vdom.Effect.t(unit)) =
  ref(_ => Virtual_dom.Vdom.Effect.Ignore);

let pin: ref(key => Virtual_dom.Vdom.Effect.t(unit)) =
  ref(_ => Virtual_dom.Vdom.Effect.Ignore);

let folded: ref(list(Id.t) => list(key)) = ref(_ => []);

type shown_as = {
  typ: Language.Typ.t,
  ctx: Language.Ctx.t,
  together: option(list(Language.Typ.t)),
  of_constructor: bool,
};

type render =
  (
    key,
    shown_as,
    Language.Typ.t,
    list(Language.TypFold.t),
    list(Language.TypFold.t) => Virtual_dom.Vdom.Effect.t(unit)
  ) =>
  option(Virtual_dom.Vdom.Node.t);

let drawn_plain: render = (_, _, _, _, _) => None;

let render: ref(render) = ref(drawn_plain);

let find = (k: key): option(look) =>
  List.Assoc.find(looks^, k, ~equal=Poly.equal);
