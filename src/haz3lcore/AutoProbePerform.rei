let toplevel_def_body_id:
  (~statics: Language.Statics.Map.t, ~id: Language.Id.t) =>
  option(Language.Id.t);
let clear_autoprobe:
  (~syntax: CachedSyntax.t, ~info_map: Language.Statics.Map.t, Zipper.t) =>
  Zipper.t;
let current_toplevel_def:
  (Language.Statics.Map.t, Zipper.t) => option(Language.Id.t);
let program_root_id: CachedSyntax.t => option(Language.Id.t);
let update_autoprobe:
  (
    ~mode: AutoProbe.t,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
let tail_id: CachedSyntax.t => option(Language.Id.t);
/* Places the program-value probe on the program's last expression, or takes
   it away. */
let update_tail:
  (
    ~on: bool,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
let theorem_ids: CachedSyntax.t => list(Language.Id.t);
/* Where an editor shows proofs: nowhere, under each of its theorems, or (a
   theorem's cell, which holds its statement) under its root. */
type proofs =
  | NoProofs
  | Theorems
  | ProofOf(Language.Id.t);
let update_proofs:
  (~proofs: proofs, ~syntax: CachedSyntax.t, Zipper.t) => Zipper.t;
