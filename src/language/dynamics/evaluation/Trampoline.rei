type t('a) =
  | Bind(t('b), 'b => t('a)): t('a)
  | Next(unit => t('a)): t('a)
  | Done('a): t('a);
type callstack('a, 'b) =
  | Finished: callstack('a, 'a)
  | Continue('a => t('b), callstack('b, 'c)): callstack('a, 'c);
let return: 'a => t('a);
let bind: (t('a), 'a => t('b)) => t('b);
module Syntax: {
  let (let.trampoline): (t('a), 'a => t('b)) => t('b);
};
let run: t('a) => 'a;
module Yielding: {
  type continuation('a) =
    | Continuation(t('b), callstack('b, 'a), int): continuation('a);
  type slice('a) =
    | SliceDone('a, int)
    | SliceYielded(continuation('a));
  let start: t('a) => continuation('a);
  let run_slice: (~step_budget: int, continuation('a)) => slice('a);
};
