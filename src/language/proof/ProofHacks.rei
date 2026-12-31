let find_exp_id: (Id.t, Exp.t) => option(Exp.t);
/* The place of [e1], a subterm of [e2], among the subterms of [e2] equal to
   it up to ascriptions. This is how a step names its term, so that it can be
   found again once ids have changed: nth_exp(e1, exp_idx(e1, e2), e2) is the
   subterm with [e1]'s id. Fails if [e2] has no such subterm. */
let exp_idx: (Exp.t, Exp.t) => int;
let nth_exp: (Exp.t, int, Exp.t) => option(Exp.t);
/* The zero-based occurrence of a selector in a proof goal. */
let nth_pattern:
  (~env: Environment.t(Exp.t)=?, Exp.t, int, Exp.t) => option(Exp.t);
let replace_exp_id: (Util.Id.t, Exp.t, Exp.t) => Exp.t;
let exp_to_pat: Grammar.exp_t(IdTagged.IdTag.t) => Pat.t;
let pat_to_exp: Grammar.pat_t(IdTagged.IdTag.t) => Exp.t;
let add_wrapping_function:
  (~typ: Grammar.typ_t(IdTagged.IdTag.t)=?, Pat.t) => Exp.t;
let remove_wrapping_function: Exp.t => Pat.t;
let dhpat_extend_ctx: (DHPat.t, Typ.t, Ctx.t) => option(Ctx.t);
let get_inductive_hypotheses: (Statics.Map.t, Typ.t, Pat.t) => list(Pat.t);
exception BlacklistVarFound;
let replace_exp:
  (
    Statics.Map.t,
    Equality.Exp.t,
    CoCtx.t,
    Exp.t,
    CoCtx.t,
    list(string),
    Grammar.exp_t(IdTagged.IdTag.t)
  ) =>
  option(Exp.t);
let find_refls:
  (~info_map: Statics.Map.t, ~env: Environment.t(Exp.t), Exp.t) =>
  list(TermBase.Exp.t);
