module Handles: {
  type t = list(Haz3lcore.SubManager.sub_handle);
  let pp: (Format.formatter, t) => unit;
  let show: t => string;
  let sexp_of_t: t => Sexp.t;
  let t_of_sexp: 'a => t;
  let yojson_of_t: t => Yojson.Safe.t;
  let t_of_yojson: 'a => t;
};
module Entry: {
  type t = {
    source_result: Language.TermBase.exp_t,
    model: Language.TermBase.exp_t,
    update_fn: Language.TermBase.exp_t,
    view_fn: Language.TermBase.exp_t,
    subs_fn: option(Language.TermBase.exp_t),
    html: Language.TermBase.exp_t,
    sub_handles: Handles.t,
  };
  let pp: (Format.formatter, t) => unit;
  let show: t => string;
  let t_of_sexp: Sexp.t => t;
  let sexp_of_t: t => Sexp.t;
  let t_of_yojson: Yojson.Safe.t => t;
  let yojson_of_t: t => Yojson.Safe.t;
};
type t = Language.Id.Map.t(Entry.t);
let t_of_sexp: Sexp.t => t;
let sexp_of_t: t => Sexp.t;
let t_of_yojson: Yojson.Safe.t => t;
let yojson_of_t: t => Yojson.Safe.t;
let pp: (Format.formatter, t) => unit;
let show: t => string;
let empty: t;
let lookup: (Uuidm.t, t) => option(Entry.t);
let eval: Language.TermBase.exp_t => Language.TermBase.exp_t;
let safe_eval:
  Language.TermBase.exp_t => result(Language.TermBase.exp_t, string);
let mk_inject:
  (
    ~schedule_msg: (Uuidm.t, Language.TermBase.exp_t) => unit,
    Uuidm.t,
    Language.TermBase.exp_t
  ) =>
  Ui_effect.t(unit);
let resubscribe:
  (
    ~schedule_msg: (Uuidm.t, Language.TermBase.exp_t) => unit,
    Uuidm.t,
    ~model: Language.TermBase.exp_t,
    ~subs_fn: option(Language.TermBase.exp_t),
    list(Haz3lcore.SubManager.sub_handle)
  ) =>
  list(Haz3lcore.SubManager.sub_handle);
let init:
  (
    ~schedule_msg: (Uuidm.t, Language.TermBase.exp_t) => unit,
    Uuidm.t,
    ~source_result: Language.TermBase.exp_t,
    ~init_model: Language.TermBase.exp_t,
    ~update_fn: Language.TermBase.exp_t,
    ~view_fn: Language.TermBase.exp_t,
    ~subs_fn: option(Language.TermBase.exp_t),
    ~checkpoint: option(string)=?,
    t
  ) =>
  t;
let dispatch:
  (
    ~schedule_msg: (Uuidm.t, Language.TermBase.exp_t) => unit,
    ~run_cmd: (Haz3lcore.CmdRunner.context, Language.TermBase.exp_t) => unit,
    Uuidm.t,
    Language.TermBase.exp_t,
    t
  ) =>
  t;
let checkpoint: (Uuidm.t, t) => option(string);
let remove: (Uuidm.t, t) => t;
let gc: (Uuidm.t => bool, t) => t;
