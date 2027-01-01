module Sexp = Sexplib.Sexp;
module type RichProbe = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type value;
  let update: (model, action) => model;
  let parse: (Language.Sort.t, Language.Exp.t) => option(value);
  let auto_applies: value => bool;
  let init: value => model;
  let empty: model;
  let drawer_rows: value => int;
  /* Draws only in the drawer, at any height: for renderings whose controls
     act on the value, since content in a sample chip is inert. */
  let drawer_only: bool;
  let badge: Virtual_dom.Vdom.Node.t;
  /* `scope` distinguishes this rendering's DOM ids from those of the probe's
     other renderings (one per sample in Many mode). */
  let render:
    (
      ~scope: string,
      /* For a preview (a sample beside the focused one, in Many mode): how
         many rows it may take, header included. A taller one says how much
         it leaves out, and is as wide as the whole. None: the whole. */
      ~max_rows: option(int),
      /* As in ProjectorBase.View.status: a menu shows only if so. */
      ~editor_active: bool,
      ~info: ProjectorBase.info,
      ~exp: Language.Exp.t,
      ~value: value,
      ~view_seg:
        (
          ~classes: Language.Id.t => list(string),
          Language.Sort.t,
          Segment.t
        ) =>
        Virtual_dom.Vdom.Node.t,
      ~model: model,
      ~local: action => Ui_effect.t(unit),
      ~parent: ProjectorBase.external_action => Ui_effect.t(unit),
      ~sort: Language.Sort.t,
      unit
    ) =>
    Virtual_dom.Vdom.Node.t;
};
type packed_model =
  | PModel(string, Type.Id.t('m), 'm): packed_model;
type packed_action =
  | PAction(string, Type.Id.t('a), 'a): packed_action;
type packed_renderer = {
  id: string,
  can_handle: (Language.Sort.t, Language.Exp.t) => bool,
  auto_applies: (Language.Sort.t, Language.Exp.t) => bool,
  init_model: (Language.Sort.t, Language.Exp.t) => option(packed_model),
  empty_model: packed_model,
  update_model: (packed_model, packed_action) => packed_model,
  drawer_rows: (Language.Sort.t, Language.Exp.t) => option(int),
  drawer_only: bool,
  render_model:
    (
      packed_model,
      ~scope: string,
      ~max_rows: option(int),
      ~editor_active: bool,
      ~info: ProjectorBase.info,
      ~exp: Language.Exp.t,
      ~view_seg:
        (
          ~classes: Language.Id.t => list(string),
          Language.Sort.t,
          Segment.t
        ) =>
        Virtual_dom.Vdom.Node.t,
      ~local: packed_action => Ui_effect.t(unit),
      ~parent: ProjectorBase.external_action => Ui_effect.t(unit),
      ~sort: Language.Sort.t,
      unit
    ) =>
    option(Virtual_dom.Vdom.Node.t),
  sexp_of_model_payload: packed_model => Sexp.t,
  model_payload_of_sexp: Sexp.t => packed_model,
  yojson_of_model_payload: packed_model => Yojson.Safe.t,
  model_payload_of_yojson: Yojson.Safe.t => packed_model,
  sexp_of_action_payload: packed_action => Sexp.t,
  action_payload_of_sexp: Sexp.t => packed_action,
  yojson_of_action_payload: packed_action => Yojson.Safe.t,
  action_payload_of_yojson: Yojson.Safe.t => packed_action,
  badge: Virtual_dom.Vdom.Node.t,
};
let renderer_id_of_model: packed_model => string;
let renderer_id_of_action: packed_action => string;
let pack_renderer:
  (
    (module RichProbe with
       type action = 'a and type model = 'm and type value = 'v),
    string
  ) =>
  packed_renderer;
let pp_packed_model: (Format.formatter, packed_model) => unit;
let show_packed_model: packed_model => string;
let pp_packed_action: (Format.formatter, packed_action) => unit;
let show_packed_action: packed_action => string;
