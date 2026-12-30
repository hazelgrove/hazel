/* How deep types are unfolded inside one another.

   An entry of a recursive type, or the type at its arguments, is unfolded one
   step at a time. Whoever does so stops where it comes back to what it is
   inside, or folds what is recursive (Typ.recursive_entry), so it ends. Should
   one of them miss a way back, this ends it: each step runs in [one_more], and
   past the limit the type counts as unknown.

   Statics marks the type where that happens (Mark.TypDoesNotEnd). */

/* In levels: of types inside one another, from one step to the next. The stack
   of a browser, as of node by itself, carries about 350 of them. The tests have
   chains of up to 80 entries, and the one that goes deepest says how deep. */
let default_limit = 250;
let limit = ref(default_limit);

let depth = ref(0);
let deepest = ref(0);

let stopped = ref(0);
/* Whether the outermost step has come to the limit. No step is taken then until
   it is over: with two at each step, there would be 2^limit of them. */
let is_over = ref(false);
/* How many steps were not taken for that. */
let refused = ref(0);
let is_unmarked = ref(false);

/* The highest limit that unfolding it came to, or 0. */
type reached = ref(int);
let reached_none = (): reached => ref(0);

let one_more =
    (
      ~levels=1,
      ~of_: reached=reached_none(),
      ~otherwise: unit => 'a,
      step: unit => 'a,
    )
    : 'a =>
  if (limit^ <= of_^) {
    is_unmarked := true;
    /* What is found with it unknown is not kept: it would come back without the
       error. */
    incr(refused);
    otherwise();
  } else if (is_over^) {
    incr(refused);
    otherwise();
  } else if (depth^ + levels > limit^) {
    of_ := limit^;
    is_unmarked := true;
    is_over := depth^ > 0;
    incr(stopped);
    incr(refused);
    otherwise();
  } else {
    depth := depth^ + levels;
    deepest := max(deepest^, depth^);
    let finish = () => {
      depth := depth^ - levels;
      if (depth^ == 0 && is_over^) {
        is_over := false;
        incr(refused);
      };
    };
    switch (step()) {
    | result =>
      finish();
      /* It has come to the limit inside. */
      limit^ <= of_^ ? otherwise() : result;
    | exception exn =>
      finish();
      raise(exn);
    };
  };

let or_refused = (find: unit => 'a): ('a, bool) => {
  let before = refused^;
  let found = find();
  (found, refused^ != before);
};

let kept_until_refused = (create: unit => 'a): (unit => 'a) => {
  let kept = ref((refused^, create()));
  () => {
    if (fst(kept^) != refused^) {
      kept := (refused^, create());
    };
    snd(kept^);
  };
};
