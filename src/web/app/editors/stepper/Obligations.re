open Language;

/* A theorem's obligations, as its header shows them: the status they give
 * the theorem. */

module Status = {
  /* What a theorem's header says. */
  type t =
    | Proven
    | Incomplete;

  let of_proof = (pm: ProofMap.t, proof: Proof.t): t =>
    switch (ProofMap.full_status_of_proof(pm, proof)) {
    | Proven => Proven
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
