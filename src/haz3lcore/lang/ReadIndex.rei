/* An index local to one MakeTerm parse. The fresh reader uses empty.
   The incremental reader can stage writes in place between start and
   finish. An intermediate index must never be saved in an operand. */
type t('a);
let empty: t('a);
let start: unit => t('a);
let set: (t('a), ~key: Util.Id.t, ~data: 'a) => t('a);
let find: (t('a), Util.Id.t) => option('a);
let finish: t('a) => Util.Id.Map.t('a);
