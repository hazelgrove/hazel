/* A chain's pending rules live on the heap. Each step asks for the
   next item and supplies a finish to apply to its answer. Neither
   descent nor return consumes a JS stack frame per item. */
type walk('a) =
  | Done('a)
  | Next(unit => walk('a), 'a => 'a);

let run = step => {
  let rec loop = (pending, step) =>
    switch (step) {
    | Done(result) =>
      List.fold(pending, ~init=result, ~f=(r, finish) => finish(r))
    | Next(next, finish) => loop([finish, ...pending], next())
    };
  loop([], step);
};

let after_step = (step, f) =>
  switch (step) {
  | Done(r) => Done(f(r))
  | Next(next, finish) => Next(next, r => f(finish(r)))
  };
