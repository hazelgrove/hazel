open Language;

/* A theorem's obligations, as its header and its side-condition circles
 * show them: the status they give the theorem. */

module Status = {
  /* What a theorem's header says. A proof that cites unfinished theorems
   * is proven relative to them, a deliberate assumption rather than a
   * gap. Any other open condition is a gap: the proof isn't proven, and
   * the header counts them, quietly, to help the user find them. */
  type t =
    | Proven
    /* The names of the unfinished theorems it cites. */
    | Relying(list(string))
    | Refuted
    /* The open conditions, citations aside. */
    | Incomplete(int);

  let of_proof = (pm: ProofMap.t, proof: Proof.t): t => {
    let (citations, gaps) =
      ProofMap.pending_obligations(pm, proof)
      |> List.partition_tf(~f=(ob: Obligation.t) =>
           Poly.equal(ob.kind, Citation)
         );
    /* A citation's origin is the `rewrite` step naming the theorem. */
    let rec find = (id, p: Proof.t) =>
      Id.equal(Proof.rep_id(p), id)
        ? Some(p) : List.find_map(~f=find(id), Proof.children(p));
    let cited = (ob: Obligation.t) =>
      switch (Option.map(~f=(p: Proof.t) => p.term, find(ob.origin, proof))) {
      | Some(AxiomStep({equality, _})) => ProofSyntax.exp_to_name(equality)
      | Some(
          Invalid(_) | EmptyHole | MultiHole(_) | Seq(_) | Parens(_) |
          AlgebriteStep(_) |
          EvalStep |
          Focus(_) |
          Cases(_) |
          Induction(_) |
          Forall(_) |
          Assume(_) |
          Alias(_) |
          Generalize(_) |
          Revert(_) |
          Have(_),
        )
      | None => None
      };
    switch (ProofMap.full_status_of_proof(pm, proof), gaps) {
    | (Proven, _) => Proven
    | (Refuted, _) => Refuted
    | (ProvenModulo(_), []) =>
      Relying(List.filter_map(~f=cited, citations) |> Util.ListUtil.dedup)
    | (ProvenModulo(_) | Incomplete, _) => Incomplete(List.length(gaps))
    };
  };

  let label = (status: t): string =>
    switch (status) {
    | Proven => "proven"
    | Relying(_) => "proven*"
    | Refuted => "refuted"
    | Incomplete(0) => "incomplete"
    | Incomplete(n) => "incomplete · " ++ string_of_int(n) ++ " open"
    };

  /* Class suffixes are kept in sync with theorems.css. */
  let class_ = (status: t): string =>
    switch (status) {
    | Proven => "true"
    | Relying(_) => "relying"
    | Refuted => "false"
    | Incomplete(_) => "unknown"
    };
};
