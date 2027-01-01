/* The names of a term where the text will be read. Member names are
   fixed. Other binders can move with their uses to avoid capture. */
let apart:
  (
    ~ctx: Ctx.t=?,
    ~same_type: (TermBase.Typ.t, TermBase.Typ.t) => bool=?,
    ~restored: TermBase.Typ.t => TermBase.Typ.t=?,
    ~functions: TermBase.Exp.t => option(int),
    ~keep: (~exposed: bool, TPat.t) => unit=?,
    TermBase.Any.t
  ) =>
  TermBase.Any.t;
let typ: TermBase.Typ.t => TermBase.Typ.t;
/* Tagged type views supply their own names. Their selections still
   follow the same rule for a type in place of a module. */
let projection: TermBase.Typ.t => TermBase.Typ.t;
/* Mark outer references before opening a signature for display. */
let for_display: ClosedSig.t(Sig.t) => ClosedSig.t(Sig.t);
