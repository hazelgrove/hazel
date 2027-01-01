let exp_hole: Exp.t => Exp.t;
let pat_hole: Pat.t => Pat.t;
let typ_hole: Typ.t => Typ.t;
let tpat_hole: TPat.t => TPat.t;
let reconstruct_typ: (Id.Set.t, Typ.t) => Typ.t;
let reconstruct: (Id.Set.t, Exp.t) => Exp.t;
