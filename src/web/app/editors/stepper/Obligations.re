open Language;

/* A theorem's obligations, as its header and its side-condition circles
 * show them: the status they give the theorem. */

module Status = {
  /* What a theorem's header says. */
  type t =
    | Proven
    | Incomplete;

  let of_proof = (pm: ProofMap.t, proof: Proof.t): t =>
    switch (ProofMap.full_status_of_proof(pm, proof)) {
    | Proven => Proven
    | Refuted
    | ProvenModulo(_)
    | Incomplete => Incomplete
    };

  let label = (status: t): string =>
    switch (status) {
    | Proven => "proven"
    | Incomplete => "incomplete"
    };

  /* Class suffixes are kept in sync with theorems.css. */
  let class_ = (status: t): string =>
    switch (status) {
    | Proven => "true"
    | Incomplete => "unknown"
    };
};
