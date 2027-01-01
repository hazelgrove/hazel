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
  | Done('a): t('a);

type callstack('a, 'b) =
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
  | Bind(_)
  | Next(_) => Bind(t, f)
  };

module Syntax = {
  let (let.trampoline) = (x, f) => bind(x, f);
};

// Running the stack machine (without yielding).

/* Study only. Count the same transitions as run_slice, including
   non-yielding evaluations. A finished Done costs no step. */
let work = ref(0);

let rec run: type a b. (t(b), callstack(b, a)) => a =
        (t: t(b), callstack: callstack(b, a)) => {
  switch (t) {
  | Bind(t, f) =>
    incr(work);
    run(t, Continue(f, callstack));
  | Next(f) =>
    incr(work);
    run(f(), callstack);
  | Done(x) =>
    switch (callstack) {
    | Finished => x
    | Continue(f, callstack) =>
      incr(work);
      run(f(x), callstack);
    }
  };
};

let run = t => run(t, Finished);

// Running the stack machine (with yielding).

module Yielding = {
  /* The int is the cumulative step count across all slices so far; it feeds
   * Evaluator.yielding_step_count (total-step runaway backstop). */
  type continuation('a) =
    | Continuation(t('b), callstack('b, 'a), int): continuation('a);

  /* A finished slice carries the run's total step count, across all its
     slices: the work done, which Evaluator.evaluate_counting_work reports. */
  type slice('a) =
    | SliceDone('a, int)
    | SliceYielded(continuation('a));

  let start = t => Continuation(t, Finished, 0);

  let rec run_slice
          : type a b.
              (
                ~step_budget: int,
                ~step_counter: int,
                ~slice_counter: int,
                t(b),
                callstack(b, a)
              ) =>
              slice(a) =
          (
            ~step_budget,
            ~step_counter,
            ~slice_counter,
            t: t(b),
            callstack: callstack(b, a),
          ) =>
    if (slice_counter >= step_budget) {
      SliceYielded(Continuation(t, callstack, step_counter));
    } else {
      switch (t) {
      | Bind(t, f) =>
        run_slice(
          ~step_budget,
          ~step_counter=step_counter + 1,
          ~slice_counter=slice_counter + 1,
          t,
          Continue(f, callstack),
        )
      | Next(f) =>
        run_slice(
          ~step_budget,
          ~step_counter=step_counter + 1,
          ~slice_counter=slice_counter + 1,
          f(),
          callstack,
        )
      | Done(x) =>
        switch (callstack) {
        | Finished => SliceDone(x, step_counter)
        | Continue(f, callstack) =>
          run_slice(
            ~step_budget,
            ~step_counter=step_counter + 1,
            ~slice_counter=slice_counter + 1,
            f(x),
            callstack,
          )
        }
      };
    };

  let run_slice = (~step_budget, continuation) => {
    let Continuation(t, callstack, step_counter) = continuation;
    let slice =
      run_slice(~step_budget, ~step_counter, ~slice_counter=0, t, callstack);
    let total =
      switch (slice) {
      | SliceYielded(Continuation(_, _, total))
      | SliceDone(_, total) => total
      };
    work := work^ + (total - step_counter);
    slice;
  };
};
