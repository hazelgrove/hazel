/* Descend and finish a chain without consuming a frame per item. */
type walk('a) =
  | Done('a)
  | Next(unit => walk('a), 'a => 'a);
let run: walk('a) => 'a;
let after_step: (walk('a), 'a => 'a) => walk('a);
