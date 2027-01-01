/* Written spans by piece ID, independent of editor layout. */
type t;
let empty: t;
let materialize: (ref(t), Util.Id.t, Util.Id.t) => unit;
let find: (Util.Id.t, t) => option(Measured.measurement);
/* Consume source tokens in order. A wrapper advances the cursor without
   contributing to the span of the term inside it. */
let start: (ref(t), ~gap: string=?, ~id: Util.Id.t=?, string) => unit;
