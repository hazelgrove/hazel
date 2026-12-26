open Language;
type t = CachedStatics.t;
type answer('a) =
  | Current(int, 'a)
  | Pending(int);

let of_cache = s => s;
let local = (~elaborated=CachedStatics.empty.elaborated, info_map) => {...CachedStatics.empty, info_map, elaborated};
let empty = CachedStatics.empty;

let ask = (s: t, f) =>
  CachedStatics.outdated(s) ? Pending(s.requested) : Current(s.revision, f(s));

let optional = fun
  | Current(_, v) => v
  | Pending(_) => None;
let items = fun
  | Current(_, xs) => xs
  | Pending(_) => [];
let enabled = fun
  | Current(_, b) => b
  | Pending(_) => false;

let here = (s, id) => ask(s, s => Statics.Map.lookup(id, s.info_map));
let lookup = (id, s) => optional(here(s, id));
let parent = (s,id) => Option.bind(lookup(id,s), ~f=Info.parent_id_of);
let parent_term_of = (s,id) => optional(ask(s,s => Statics.Map.parent_term_of(s.info_map,id)));
let entry_value = (s,id) =>
  Option.bind(parent_term_of(s,id), ~f=Any.value_at_label(id));
let lookup_exp = (id,s) => optional(ask(s,s => Statics.Map.lookup_exp(id,s.info_map)));
let ty_of = (id,s) => optional(ask(s,s => Statics.Map.ty_of(id,s.info_map)));
let ctx_of = (id,s) => Option.map(lookup(id,s), ~f=Info.ctx_of);
let refine_sort = (~info_map as s: t, ~id, mold_out) =>
  CachedStatics.outdated(s) ? mold_out : Info.refine_sort_from_mold(~info_map=s.info_map, ~id, mold_out);
let binding = (s,ci) => ask(s,s => Statics.Map.binding_site_of(s.info_map,ci));
let binding_site_of = (s,ci) => optional(binding(s,ci));
let enclosing_let_of_binding = (~statics, ~binding_id) =>
  optional(ask(statics,s => Statics.Map.enclosing_let_of_binding(~statics=s.info_map,~binding_id)));
let sites = (s,ci) => ask(s,s => {
  /* A projected type is indicated at the dot but its reference is the label. */
  let current_id = switch (ci:Info.t) {
  | InfoTyp({user_term:{term: ProdProjection(_,label),_},_}) => Label.rep_id(label)
  | _ => Info.id_of(ci)
  };
  Statics.Map.var_highlight_ids(s.info_map,ci)
  |> List.filter(~f=id => !Id.equal(id,current_id));
});
type problems = {errors:list(Id.t),warnings:list(Id.t)};
let problems = s => ask(s,s => {errors:s.error_ids,warnings:s.warning_ids});
let marks = s => switch(problems(s)){
| Current(_,p) => p
| Pending(_) => {errors:[],warnings:[]}
};
let projection = (s,id) => ask(s,s => Exp.find_by_id(id,s.elaborated));
let same = (s:t,t:t) =>
  phys_equal(s.info_map,t.info_map) && phys_equal(s.elaborated,t.elaborated) && Bool.equal(CachedStatics.outdated(s),CachedStatics.outdated(t));
let is_empty = (s:t) => CachedStatics.outdated(s) || Id.Map.is_empty(s.info_map);
let count = (s:t) => CachedStatics.outdated(s) ? 0 : Id.Map.length(s.info_map);
