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

/* Whether a proof cites the same theorems in either namespace. */
let same = (a: ProofStatics.namespace, b: ProofStatics.namespace): bool =>
  List.equal(
    ((i, xs), (j, ys)) =>
      Id.equal(i, j) && List.equal(String.equal, xs, ys),
    a.captured,
    b.captured,
  )
  && List.equal(
       (x: Ctx.theorem_entry, y: Ctx.theorem_entry) =>
         String.equal(x.name, y.name)
         && Id.equal(x.id, y.id)
         && Option.equal(Exp.fast_equal_with_annotations, x.prop, y.prop),
       a.theorems,
       b.theorems,
     );
