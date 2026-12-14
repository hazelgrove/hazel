/* budget-pruning of runtime values for shipping and display: a value
   can be a giant shared graph (a module value embeds every member AST).
   within-budget values come back physically intact; elisions are holes
   because display statics run on the result, and any other marker
   would show as an error */

/* node count if within [budget], else None; stops descending once over.
   a value too deep for the stack is over any budget a display can take */
let size_within = (budget: int, e: Exp.t): option(int) => {
  let count = ref(0);
  let f = (cont, x: Exp.t) => {
    incr(count);
    count^ > budget ? x : cont(x);
  };
  switch (Exp.map_term(~f_exp=f, e)) {
  | _ => count^ <= budget ? Some(count^) : None
  | exception Stack_overflow => None
  };
};

/* elision holes carry this id after their own: they print and type as
   plain holes, but a value can be checked for elisions after the fact
   (the worker's prune can leave a value well under the display's) */
let elided: Id.t = Id.mk_str("TermPrune.elided");

let hole = (): Exp.t => {
  term: EmptyHole,
  annotation: IdTagged.IdTag.mk_internal([Id.mk(), elided]),
};

exception Elided;
let has_elision = (e: Exp.t): bool => {
  let f = (cont, x: Exp.t) =>
    switch (x.term) {
    | EmptyHole when List.mem(IdTagged.ids(x), elided, ~equal=Id.equal) =>
      raise(Elided)
    | _ => cont(x)
    };
  switch (Exp.map_term(~f_exp=f, e)) {
  | _ => false
  | exception Elided => true
  };
};

/* returns (pruned, truncated): truncated just when something was elided.
   every node kept is charged, so a value over [budget] always loses one */
let prune = (~budget: int, e: Exp.t): (Exp.t, bool) => {
  let budget = ref(budget);
  let truncated = ref(false);
  let elide = () => {
    truncated := true;
    hole();
  };
  let rec go = (e: Exp.t): Exp.t =>
    if (budget^ <= 0) {
      elide();
    } else {
      switch (size_within(budget^, e)) {
      | Some(n) =>
        /* fits whole: keep the original object (sharing preserved) */
        budget := budget^ - n;
        e;
      | None =>
        let seq = (elems: list(Exp.t)): list(Exp.t) => {
          let kept = ref([]);
          let dropped = ref(false);
          List.iter(
            ~f=
              el =>
                if (budget^ <= 0) {
                  dropped := true;
                } else {
                  kept := [go(el), ...kept^];
                },
            elems,
          );
          List.rev(dropped^ ? [elide(), ...kept^] : kept^);
        };
        let re = (term: Exp.term): Exp.t => {
          ...e,
          term,
        };
        switch (e.term) {
        | Tuple(fields) =>
          budget := budget^ - 1;
          re(Tuple(seq(fields)));
        | ListLit(items) =>
          budget := budget^ - 1;
          re(ListLit(seq(items)));
        | TupLabel(l, x) =>
          budget := budget^ - 2;
          re(TupLabel(l, go(x)));
        | Parens(x) =>
          budget := budget^ - 1;
          re(Parens(go(x)));
        | _ =>
          /* any other form keeps its head and spends the rest inside,
             smallest parts first (so the constructor survives its big
             argument): `Left(([1, 2, ?], ?))`, not `?` */
          budget := budget^ - 1;
          let parts = ref([]);
          let collect = (cont, x: Exp.t) =>
            if (phys_equal(x, e)) {
              cont(x);
            } else {
              parts := [x, ...parts^];
              x;
            };
          ignore(Exp.map_term(~f_exp=collect, e));
          let size = x =>
            Option.value(
              size_within(max(budget^, 0), x),
              ~default=Int.max_value,
            );
          let pruned =
            parts^
            |> List.map(~f=x => (x, size(x)))
            |> List.stable_sort(~compare=((_, a), (_, b)) =>
                 Int.compare(a, b)
               )
            |> List.map(~f=((x, _)) => (x, go(x)));
          let replace = (cont, x: Exp.t) =>
            if (phys_equal(x, e)) {
              cont(x);
            } else {
              switch (List.find(~f=((y, _)) => phys_equal(y, x), pruned)) {
              | Some((_, p)) => p
              | None => x
              };
            };
          Exp.map_term(~f_exp=replace, e);
        };
      };
    };
  let pruned = go(e);
  (pruned, truncated^);
};

/* [prune], noted in the console when it truncates */
let prune_noting =
    (~prefix="", ~budget: int, ~purpose: string, e: Exp.t): Exp.t => {
  let (pruned, truncated) = prune(~budget, e);
  if (truncated) {
    print_endline(
      sprintf(
        "%sresult value exceeds %d nodes: truncated for %s (elided parts shown as holes)",
        prefix,
        budget,
        purpose,
      ),
    );
  };
  pruned;
};

/* closure environments are never displayed (the stepper re-evaluates
   from the elab) but reference most runtime state; replacing them
   before descending keeps the walk out of them */
let prune_closure_envs = (e: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_exp=
      (cont, e: Exp.t) =>
        switch (e.term) {
        | Closure(_, body) =>
          cont({
            ...e,
            term: Closure(Environment.empty, body),
          })
        | _ => cont(e)
        },
    e,
  );
