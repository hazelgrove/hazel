/* How deep types are unfolded inside one another.

   An entry of a recursive type, or the type at its arguments, is unfolded one
   step at a time. Whoever does so stops where it comes back to what it is
   inside, or folds what is recursive (Typ.recursive_entry), so it ends. Should
   one of them miss a way back, this ends it: each step runs in [one_more], and
   past [limit] steps, one inside another, a type counts as unknown.

   Statics marks the type where that happens (Mark.TypDoesNotEnd). */

/* Far more than the types of any program we have need (the test "Limit" in
   Test_Statics_TypeLoops says how many), and little enough for the stack of a
   browser. */
let default_limit = 50;
let limit = ref(default_limit);

let depth = ref(0);
/* The most steps so far that were inside one another. */
let deepest = ref(0);
/* How many types have come to the limit so far. */
let stopped = ref(0);
/* Whether the outermost step has come to the limit. No step is taken then until
   it is over: with two at each step, there would be 2^limit of them. */
let is_over = ref(false);
/* Whether a type has come to the limit that statics has not marked yet. */
let is_unmarked = ref(false);

let one_more = (~otherwise: unit => 'a, step: unit => 'a): 'a =>
  if (is_over^) {
    otherwise();
  } else if (depth^ >= limit^) {
    is_over := true;
    is_unmarked := true;
    incr(stopped);
    otherwise();
  } else {
    incr(depth);
    deepest := max(deepest^, depth^);
    let finish = () => {
      decr(depth);
      if (depth^ == 0) {
        is_over := false;
      };
    };
    switch (step()) {
    | result =>
      finish();
      result;
    | exception exn =>
      finish();
      raise(exn);
    };
  };

/* What is kept for good, made anew once a type has come to the limit: what was
   found on the way there holds only at that depth, and would be found later
   without coming to the limit, so without the error. */
let kept_until_stopped = (create: unit => 'a): (unit => 'a) => {
  let kept = ref((stopped^, create()));
  () => {
    if (fst(kept^) != stopped^) {
      kept := (stopped^, create());
    };
    snd(kept^);
  };
};
