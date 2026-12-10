/* The scope a theorem's proof is checked in, at the env `env` where
 * evaluation reached the theorem: the theorems in its namespace and the
 * builtin axioms. */
let scope =
    (~env: Environment.t(Exp.t), namespace: ProofStatics.namespace)
    : NewSemanticCtx.t =>
  NewSemanticCtx.of_ctx_and_env(
    ~captured=namespace.captured,
    {
      ...Ctx.empty,
      entries:
        List.map(~f=entry => Ctx.TheoremEntry(entry), namespace.theorems)
        @ List.rev_map(
            ~f=entry => Ctx.TheoremEntry(entry),
            Statics.initial_theorems,
          ),
    },
    env,
  );
