type t('a) =
  | Bind(t('b), 'b => t('a)): t('a)
  | Next(unit => t('a)): t('a)
  /* Yielding can abandon a scope and resume with its fallback. */
  | Scope(t('a), unit => t('a)): t('a)
  | Done('a): t('a);
let return: 'a => t('a);
module Syntax: {
  let (let.trampoline): (t('a), 'a => t('b)) => t('b);
};
let run: (~scope_limit: int=?, t('a)) => 'a;
module Yielding: {
  type continuation('a);
  let step_count: continuation('a) => int;
  type slice('a) =
    | SliceDone('a, int)
    | SliceYielded(continuation('a));
  let start: (~scope_limit: int, t('a)) => continuation('a);
  let run_slice: (~step_budget: int, continuation('a)) => slice('a);
};
