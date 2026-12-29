/* The names of a term where the text will be read. Member names are
   fixed. Other binders can move with their uses to avoid capture. */
let apart:
  (
    ~ctx: Ctx.t=?,
    ~functions: TermBase.Exp.t => option(int),
    ~keep: (~exposed: bool, TPat.t) => unit=?,
    TermBase.Any.t
  ) =>
  TermBase.Any.t;
let typ: TermBase.Typ.t => TermBase.Typ.t;
