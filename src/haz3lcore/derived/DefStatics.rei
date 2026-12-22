open Language;

/* whole-program statics per top-level item (body replaced by a hole)
   with chained ctxs: an edit recomputes the edited item plus downstream
   items that mention a name whose export changed (d_free for expression
   names, d_tfree for type-side ones). unused-binding warnings are
   computed across items, since an item alone can't see its later uses.
   what the items add up to (a chain's merged map, its roots' suffix
   patches, its aggregates) is kept between calcs and updated where items
   changed, so an edit's bookkeeping is proportional to the edit */

type item = {
  d_id: Id.t, /* the item's rep id (the outline id domain) */
  d_node: Exp.t,
  d_ctx_in: Ctx.t,
  /* the ctx its map was analyzed in: a reused item's d_ctx_in can differ
     at entries it doesn't use (ctx_stale) */
  d_ctx_seen: Ctx.t,
  d_map: Statics.Map.t,
  d_error_ids: list(Id.t),
  d_warning_ids: list(Id.t), /* never its top-level binders (own_unused) */
  d_exports: list(Ctx.entry),
  d_free: list(string), /* free expression vars of pat+def */
  d_tfree: list(string), /* type-side names the item depends on */
  d_ctx_out: Ctx.t,
  d_elab: Exp.t, /* elaboration of the hollow item; a member's, its module of it */
  d_hole: option(Id.t), /* the body hole's id (None: trailing exp, member) */
  /* patterns whose scope is the items after this one, which the hollow
     analysis gave its body hole (removed from their co_ctx): summing
     adds the uses below */
  d_binders: list(Id.t),
  /* a member's signature items, each typed outside its module */
  d_sig: list(Sig.t),
  /* the names a member exports, which its module uses by exporting them */
  d_used: list(string),
  /* a nested item chain, memoized per item: a module literal def's
     members, or a let-chain ModExp member's links */
  d_members: list(item),
  /* what the next calc of this item updates rather than redoes */
  d_nest: option(nest),
}
/* an item and the chain below it, summed from the bottom up: the item's
   root info patched over the suffix, and the chain's aggregates from it
   down. a calc keeps the sums below its lowest changed item */
and sum = {
  s_item: item, /* as it was when summed */
  s_src: option(Mod.t), /* a module member's source */
  /* the root's parent: the item above, or what holds the chain */
  s_parent: list(Id.t),
  s_wit: SubexpProbeTargets.t,
  s_co: CoCtx.t,
  s_elab: option(Exp.t), /* None on an unexpected elab shape */
  /* the root's synthesized types (elab_syn_ty, syn_ty), a member's None */
  s_syn: option((Typ.t, Typ.t)),
  s_free: list(string),
  s_tfree: list(string),
  s_holes: bool, /* a real hole at or below */
  s_errors: list(Id.t),
  s_warnings: list(Id.t),
  s_unused: list(Id.t),
  /* written over the item's own entries: its patched root info and, for
     a module member, its ids reclassified */
  s_overlay: list((Id.t, Info.t)),
}
/* a module or ModExp item's chain sums (its map holds the chain's merged
   map), its own entries over the chain's, and a module's memos */
and nest = {
  n_sums: list(sum),
  n_wrap: Statics.Map.t,
  n_memo: option(memo),
}
and memo = {
  m_stands: stands,
  m_sig: Typ.t,
  m_sur: sur,
}
/* members' chain nodes (stand_in) by rep id, each with its source and
   what its analysis read from the module (member_input) */
and stands = Id.Map.t((Mod.t, Exp.t, member_input))
/* what a member's analysis reads from its module beyond its ctx: the
   names it exports (those no later member rebinds), the signature's
   expectations that can bear on it, and the module's declared types */
and member_input = {
  i_exported: list(Var.t),
  i_expected: list(Sig.member),
  i_declared: list(Var.t),
}
/* the module item's surrogate analysis, with its inputs */
and sur = {
  u_settings: CoreSettings.t,
  u_ctx: Ctx.t,
  u_hollow: Exp.t, /* the item's head on the surrogate */
  u_def: Id.t,
  u_ty: Typ.t,
  u_probes: Id.Map.t(unit),
  u_input: option(member_input), /* a member's */
  u_map: Statics.Map.t, /* scaffolding removed */
  u_elab: Exp.t,
  u_ctx_out: Ctx.t,
  u_hole: Id.t,
  /* the holes standing for the def and what follows, whose uses are none */
  u_scaffold: list(Id.t),
  u_sig: list(Sig.t), /* a member's signature items */
  u_errors: list(Id.t),
  u_warnings: list(Id.t),
};

type t = {
  items: list(item),
  term: Exp.t, /* the whole term these items were computed from */
  probe_ids: Id.Map.t(unit),
  merged: Statics.Map.t, /* union of the items' maps, kept incrementally */
  /* each item's elab grafted into its predecessor's body hole: recursion
     depth is per item, so it fits the browser stack where a monolithic
     elaboration doesn't */
  elab: option(Exp.t),
  /* the program's elaboration (whole_elab): [elab], a Module root's
     refolded into its value. None on an unexpected elab shape */
  program_elab: option(Exp.t),
  sums: list(sum), /* the top chain's */
  stands: option(stands) /* a Module root's members' */
};

/* The term inside parens and projectors. */
let strip: Exp.t => Exp.t;

/* The member a chain node stands for, if it stands for one. */
let member_of: Exp.t => option(Mod.t);
/* A ModExp member's expression, where it is a chain of its own. */
let member_chain: Mod.t => option(Exp.t);
/* An item binding a module literal: the item rebuilt around a definition and a
   body, its binder, the literal, its members, and the signature they are
   checked against. */
let module_literal_members:
  (~ctx: Ctx.t, Exp.t) =>
  option(
    (
      (Exp.t, Exp.t) => Exp.term,
      Pat.t,
      Exp.t,
      list(Mod.t),
      option(list(Sig.t)),
    ),
  );
/* A chain's sum from its first item down. */
let top_sum: list(sum) => option(sum);

/* As written: items depend on each other by the names they write. */
let entry_name: Ctx.entry => string;

/* Whether an item's infos were analyzed in a ctx other than its own: it was
   reused across an upstream change to entries it doesn't use. */
let ctx_stale: item => bool;

/* CoCtx.union([a, b]) in a pass over each, where [b]'s names are unique. */
let co_union: (CoCtx.t, CoCtx.t) => CoCtx.t;

/* The ids of a function definition's wrappers (`f(x)`, `f(x) : T`), which
   carry its name's info. */
let fun_wrapper_ids: (Exp.t, Id.t) => list(Id.t);

/* The ctx a whole program starts from. */
let ctx0: Ctx.t;

/* [whole]'s statics, reusing [prev]'s clean items. [refresh] picks items to
   re-analyze though clean. */
let calc:
  (
    ~settings: CoreSettings.t,
    ~prev: t=?,
    ~probe_ids: Id.Map.t(unit)=?,
    ~refresh: item => bool=?,
    Exp.t
  ) =>
  t;

/* The whole-program elaboration, the same object on every call; None on an
   unexpected elab shape. */
let whole_elab: t => option(Exp.t);
let all_error_ids: t => list(Id.t);
let all_warning_ids: t => list(Id.t);

/* [t] with what holds [at] analyzed afresh where reused in a stale ctx, so
   the infos there have their ctx; [t] itself when nothing is stale. */
let refresh: (~settings: CoreSettings.t, ~at: Id.t, t) => t;

/* [calc] from the last one of the same document, which is kept. */
let calc_auto:
  (~settings: CoreSettings.t, ~probe_ids: Id.Map.t(unit)=?, Exp.t) => t;

/* [refresh] of the term's cached calc, kept as its document's: None when not
   cached or nothing at [at] is stale. */
let refresh_auto: (~settings: CoreSettings.t, ~at: Id.t, Exp.t) => option(t);

/* The last calc of the term's document, if still cached. */
let cached: Exp.t => option(t);

/* For tests: heads compared structurally, and the items analyzed and sums
   computed by the last calc. */
let head_compares: ref(int);
let last_analyzed: ref(int);
let summed: ref(int);

/* Set by the test runner to check each calc_auto result. */
let after_calc: ref(option((CoreSettings.t, t) => unit));
