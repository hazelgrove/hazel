let min_steps: int;
let max_entries: int;
let vars_of: Exp.t => list(string);
let anon: IdTagged.t('a) => IdTagged.t('a);
let anon_f:
  (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) => IdTagged.t('a);
let forms: lazy_t(Js_of_ocaml.Js.Unsafe.any);
let norm: Exp.t => Exp.t;
let norm_exp:
  (
    IdTagged.t(Grammar.exp_term(IdTagged.IdTag.t)) =>
    IdTagged.t(Grammar.exp_term(IdTagged.IdTag.t)),
    Exp.t
  ) =>
  Exp.t;
let closure: (Environment.t(Exp.t), Exp.t) => Exp.t;
let values: (Environment.t(Exp.t), Exp.t) => Exp.t;
type entry = {
  key: Exp.t,
  value: Exp.t,
};
type t = {
  costly: Js_of_ocaml.Js.Unsafe.any,
  entries: Js_of_ocaml.Js.Unsafe.any,
  tries: Js_of_ocaml.Js.Unsafe.any,
  lookups: ref(int),
  hits: ref(int),
};
let create: unit => t;
let is_costly: (t, Exp.t) => bool;
let misses_per_hit: int;
let worth_a_lookup: (t, Exp.t) => bool;
let key: (Environment.t(Exp.t), Exp.t) => Exp.t;
let find: (t, Exp.t, Exp.t) => option(Exp.t);
let record:
  (t, ~steps: int, ~key: Exp.t=?, Environment.t(Exp.t), Exp.t, Exp.t) => unit;
