type commit =
  | State
  | Syntax;
let pp_commit: (Format.formatter, commit) => unit;
let show_commit: commit => string;
let commit_of_sexp: Sexp.t => commit;
let sexp_of_commit: commit => Sexp.t;
let commit_of_yojson: Yojson.Safe.t => commit;
let yojson_of_commit: commit => Yojson.Safe.t;
type gesture =
  | Transient
  | Commit;
let pp_gesture: (Format.formatter, gesture) => unit;
let show_gesture: gesture => string;
let gesture_of_sexp: Sexp.t => gesture;
let sexp_of_gesture: gesture => Sexp.t;
let gesture_of_yojson: Yojson.Safe.t => gesture;
let yojson_of_gesture: gesture => Yojson.Safe.t;
type t = {
  inject: (gesture, Language.TermBase.exp_t) => Ui_effect.t(unit),
  view_term: Language.TermBase.exp_t => Virtual_dom__Node.t,
  splice_view: string => option(Virtual_dom__Node.t),
  commit,
};
let pp: (Format.formatter, t) => unit;
let show: t => string;
let t_of_sexp: Sexp.t => t;
let sexp_of_t: t => Sexp.t;
let t_of_yojson: Yojson.Safe.t => t;
let yojson_of_t: t => Yojson.Safe.t;
let render_style_attr: Language.TermBase.exp_t => option(string);
let render_styles: list(Language.TermBase.exp_t) => Virtual_dom__Attr.t;
let dispatch:
  (t, ~gesture: gesture=?, Language.TermBase.exp_t) => Ui_effect.t(unit);
let payload_transform:
  (Language.TermBase.exp_t, Language.TermBase.exp_t) => Language.TermBase.exp_t;
let on_: (t, Language.TermBase.exp_t, 'a) => Ui_effect.t(unit);
let on_payload:
  (
    t,
    ~gesture: gesture=?,
    string,
    Language.TermBase.exp_t,
    Language.TermBase.exp_t
  ) =>
  Ui_effect.t(unit);
let on_input:
  (t, ~gesture: gesture=?, Language.TermBase.exp_t, 'a, string) =>
  Ui_effect.t(unit);
let js_num: 'a => float;
let on_mouse:
  (
    t,
    ~gesture: gesture=?,
    Language.TermBase.exp_t,
    Js_of_ocaml.Js.t({
      ..
      altKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
      button: Js_of_ocaml.Js.gen_prop({.. get: 'res }),
      clientX: Js_of_ocaml.Js.gen_prop({.. get: 'res0 }),
      clientY: Js_of_ocaml.Js.gen_prop({.. get: 'res1 }),
      ctrlKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
      metaKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
      shiftKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
    })
  ) =>
  Ui_effect.t(unit);
let relative_xy:
  Js_of_ocaml.Js.t({
    ..
    clientX: Js_of_ocaml.Js.gen_prop({.. get: 'res }),
    clientY: Js_of_ocaml.Js.gen_prop({.. get: 'res0 }),
    currentTarget:
      Js_of_ocaml.Js.gen_prop({
        ..
        get: Js_of_ocaml.Js.opt(Js_of_ocaml.Js.t('a)),
      }),
    offsetX: Js_of_ocaml.Js.gen_prop({.. get: 'res1 }),
    offsetY: Js_of_ocaml.Js.gen_prop({.. get: 'res2 }),
  }) =>
  (float, float);
let px: float => Language.TermBase.exp_t;
let relative_pos:
  Js_of_ocaml.Js.t({
    ..
    clientX: Js_of_ocaml.Js.gen_prop({.. get: 'a }),
    clientY: Js_of_ocaml.Js.gen_prop({.. get: 'b }),
    currentTarget:
      Js_of_ocaml.Js.gen_prop({
        ..
        get: Js_of_ocaml.Js.opt(Js_of_ocaml.Js.t('c)),
      }),
    offsetX: Js_of_ocaml.Js.gen_prop({.. get: 'd }),
    offsetY: Js_of_ocaml.Js.gen_prop({.. get: 'e }),
  }) =>
  Language.TermBase.exp_t;
let on_mouse_at:
  (
    t,
    ~gesture: gesture=?,
    string,
    Language.TermBase.exp_t,
    Js_of_ocaml.Js.t({
      ..
      clientX: Js_of_ocaml.Js.gen_prop({.. get: 'a }),
      clientY: Js_of_ocaml.Js.gen_prop({.. get: 'b }),
      currentTarget:
        Js_of_ocaml.Js.gen_prop({
          ..
          get: Js_of_ocaml.Js.opt(Js_of_ocaml.Js.t('c)),
        }),
      offsetX: Js_of_ocaml.Js.gen_prop({.. get: 'd }),
      offsetY: Js_of_ocaml.Js.gen_prop({.. get: 'e }),
    })
  ) =>
  Ui_effect.t(unit);
let capture_on_pointerdown: Virtual_dom__Attr.t;
let on_wheel_at:
  (
    t,
    Language.TermBase.exp_t,
    Js_of_ocaml.Js.t({
      ..
      clientX: Js_of_ocaml.Js.gen_prop({.. get: 'a }),
      clientY: Js_of_ocaml.Js.gen_prop({.. get: 'b }),
      currentTarget:
        Js_of_ocaml.Js.gen_prop({
          ..
          get: Js_of_ocaml.Js.opt(Js_of_ocaml.Js.t('c)),
        }),
      deltaX: Js_of_ocaml.Js.gen_prop({.. get: 'res }),
      deltaY: Js_of_ocaml.Js.gen_prop({.. get: 'res0 }),
      offsetX: Js_of_ocaml.Js.gen_prop({.. get: 'd }),
      offsetY: Js_of_ocaml.Js.gen_prop({.. get: 'e }),
    })
  ) =>
  Ui_effect.t(unit);
let on_key:
  (t, Language.TermBase.exp_t, Js_of_ocaml.Js.t('a)) => Ui_effect.t(unit);
let render_attr: (t, Language.TermBase.exp_t) => Virtual_dom__Attr.t;
let of_error: (bool, t, Language.TermBase.exp_t) => Virtual_dom__Node.t;
let svg_tags: list(string);
let is_svg_tag: string => bool;
let render_elem:
  (
    ~elide_errors: bool=?,
    t,
    Language.Grammar.exp_t(Language.IdTagged.IdTag.t)
  ) =>
  Virtual_dom__Node.t;
let attrs_and_elems:
  (~elide_errors: bool, t, Language.TermBase.exp_t) =>
  (list(Virtual_dom__Attr.t), list(Virtual_dom__Node.t));
let attrs_only:
  (t, Language.TermBase.exp_t) => (list(Virtual_dom__Attr.t), unit);
let attrs_and_string:
  (t, Language.TermBase.exp_t) =>
  option((list(Virtual_dom__Attr.t), string));
let node_body:
  (~elide_errors: bool, t, Language.TermBase.exp_t) =>
  option((string, list(Virtual_dom__Attr.t), list(Virtual_dom__Node.t)));
let go:
  (~elide_errors: bool=?, t, Language.TermBase.exp_t) => Virtual_dom__Node.t;
