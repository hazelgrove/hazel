/*
  This module defines the custom stack machine for the evaluator (so that we
  don't get OCaml stack overflows).

  We also include the ability to yield a computation so that the webworker can
  pause and communicate with the main thread.
 */

// Building blocks of the stack machine.

type t('a) =
  | Bind(t('b), 'b => t('a)): t('a)
  | Next(unit => t('a)): t('a)
  /* Yielding can abandon a scope and resume with its fallback. */
  | Scope(t('a), unit => t('a)): t('a)
  | Done('a): t('a);

type callstack('a, 'b) =
  | EndScope(callstack('a, 'b)): callstack('a, 'b)
  | Finished: callstack('a, 'a)
  | Continue('a => t('b), callstack('b, 'c)): callstack('a, 'c);

let return = x => Done(x);

/* Binding a value that is already done calls the continuation now: no
   Bind node, no frame on the machine's callstack, no trip through run
   (about 4% of what evaluating the Scenes slide's woods allocated). It is
   stack-safe for the evaluator because recursion in the program goes
   through a Next, which run executes iteratively: Evaluator's req_final
   wraps each child evaluation in one, and eval_2 each next step (either
   alone is enough); only a chain of values already done is shortened.
   Evaluator.Performance's deep-recursion tests guard it. */
let bind = (t, f) =>
  switch (t) {
  | Done(x) => f(x)
  | Scope(_)
  | Bind(_)
  | Next(_) => Bind(t, f)
  };

module Syntax = {
  let (let.trampoline) = (x, f) => bind(x, f);
};

// Running the stack machine (with yielding).

module Yielding = {
  /* Each scope has the same allowance. A nested scope cannot expire
     before the enclosing one, so only the outer deadline matters. */
  type scope('a) =
    | Outside(int): scope('a)
    | Inside(int, int, unit => t('b), callstack('b, 'a)): scope('a);

  /* The cumulative count and the current scope both survive a yield. */
  type continuation('a) =
    | Continuation(t('b), callstack('b, 'a), int, scope('a))
      : continuation('a);

  let step_count = (Continuation(_, _, count, _)) => count;

  /* A finished slice carries the run's total step count, across all its
     slices: the work done, which Evaluator.evaluate_counting_work reports. */
  type slice('a) =
    | SliceDone('a, int)
    | SliceYielded(continuation('a));

  let start = (~scope_limit, t) =>
    Continuation(t, Finished, 0, Outside(scope_limit));

  let rec run_slice
          : type a b.
              (int, int, scope(a), t(b), callstack(b, a)) => slice(a) =
          (remaining, count, scope, t, stack) =>
    if (remaining <= 0) {
      SliceYielded(Continuation(t, stack, count, scope));
    } else {
      switch (t, stack, scope) {
      /* Closing a scope costs no step, even at its deadline. */
      | (Done(_), EndScope(rest), Inside(limit, _, _, _)) =>
        run_slice(remaining, count, Outside(limit), t, rest)
      /* After the close above, expiry abandons every instruction and
         frame up to the saved stack, regardless of their kind. */
      | (_, _, Inside(limit, start, fallback, outer))
          when count - start >= limit =>
        run_slice(remaining, count, Outside(limit), fallback(), outer)
      /* Entering a scope saves the entire stack. Nested scopes keep the
         outer deadline and need no frame of their own. */
      | (Scope(body, fallback), _, Outside(limit)) =>
        run_slice(
          remaining,
          count,
          Inside(limit, count, fallback, stack),
          body,
          EndScope(stack),
        )
      | (Scope(body, _), _, Inside(_)) =>
        run_slice(remaining, count, scope, body, stack)
      /* Ordinary steps preserve any active deadline. Only a return
         inspects the stack, which must otherwise pass through intact. */
      | (Bind(t, f), _, _) =>
        run_slice(remaining - 1, count + 1, scope, t, Continue(f, stack))
      | (Next(f), _, _) =>
        run_slice(remaining - 1, count + 1, scope, f(), stack)
      | (Done(x), Finished, _) => SliceDone(x, count)
      | (Done(x), Continue(f, rest), _) =>
        run_slice(remaining - 1, count + 1, scope, f(x), rest)
      | (Done(_), EndScope(_), Outside(_)) => assert(false)
      };
    };

  let run_slice = (~step_budget, Continuation(t, stack, count, scope)) =>
    run_slice(step_budget, count, scope, t, stack);
};

/* Straight through except inside a scope, where the same machine that
   counts steps for a worker slice enforces the allowance. */
let run = (~scope_limit=Int.max_value, t) => {
  let rec go: type a b. (t(b), callstack(b, a)) => a = (t, stack) =>
    switch (t) {
    | Bind(body, f) => go(body, Continue(f, stack))
    | Next(f) => go(f(), stack)
    | Scope(_) =>
      switch (
        Yielding.run_slice(
          ~step_budget=Int.max_value,
          Yielding.start(~scope_limit, t),
        )
      ) {
      | SliceDone(x, _) => go(Done(x), stack)
      | SliceYielded(_) => failwith("unbounded slice yielded")
      }
    | Done(x) =>
      switch (stack) {
      | Finished => x
      | Continue(f, rest) => go(f(x), rest)
      | EndScope(_) => assert(false)
      }
    };
  go(t, Finished);
};
