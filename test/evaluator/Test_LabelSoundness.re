/* Statics, casts, extension, projection and matching tell the same story
   about the labels of tuple entries. Small programs over labeled, unlabeled,
   `_` and unknown-label entries check these laws:

   - Soundness: a program without marks ends in a value of its type, or shows
     why not: a failed cast, or a label that is still a hole. At type `?` it
     ends in some value, unless one of type `?` has not got what is asked of
     it.
   - Coverage: an arm marked Redundant never gives the result.
   - Ascription: if a program gives a finished value with a tuple ascribed
     `: ?`, it gives the same value without the ascription.
   - Filling: with the labels in fixpoint binders held fixed, if a program
     with a label hole gives a finished value, every valid fill gives the
     same value, up to the filled label.
   - Precision: if a program gives a finished value, it has no errors with some
     of its types made unknown either, and gives the same value or shows why
     not.
   - Casts and matches: a value of unknown type fits a type or a pattern exactly
     where the checker says that a variable of the value's own type does.
   - Plainness: a program without labels shows none, nor a `_` for one.
   - Families: a program gives the same, or is stuck or marked as well, with
     its tuple types written as uses of parameterized types, some of them
     members of a module.
   - Names: a value gets every label of the type expected of it, whatever names
     the type goes by, or no value is given if they do not end.
   - Lists: a label projected from a list is projected from each of its tuples.
   - Pairs: from_lvs and to_lvs undo each other, and from_lvs makes no tuple with
     a label twice.
   - In part: a partial application applied to the rest, written in the order of
     the `_`s, by position or with their labels, is what its function is with the
     `_`s filled in. It is the same applied where it is written and by a name, and
     gives the same, or shows why not, where nothing is known of its type.
   - Under a label: a constructor or its application gives the same where its type
     is expected and where that type is under the only label of a tuple.
   - Without labels: a partial application where a function of arguments without
     labels is expected gives the same as without that type.
   - Repeated labels: a program has the type, the errors other than of labels and
     the elaboration that it has with the repeated labels of its tuples and tuple
     types taken away. Each of these labels has one mark, and the marks at a
     tuple's labels do not depend on the order of its entries, nor those at a tuple
     type's, if the type expected there is put in the same order.

   Ascription, filling and precision are about programs without marks as well
   (other than Redundant), both the one that is changed and the one it is
   changed to.

   These are the exceptions, all of them:

   - Soundness, precision: `let t : (a=Int, ?) = (a=1, c=2) in
     case t | (a=_, b=x : Int) => x end` stops at the pattern with no cast.
     Where a value's type leaves a label or a size open, no cast asks for it.
   - Soundness: `type T = + C(a=Int, b=Int) in map([(1, 2)], C)` gives
     [C(1, 2)], without the labels, and does not say why. A function's argument is
     cast when its call is stuck; a constructor's never is, and a cast of each one
     would cost too much where nearly all have what they ask for.
   - Precision: `let x : (a=Int, b=Int) = (1, 2) in
     case (x : ?) | (a=p, b=q) => p | _ => 0 end` gives 1, and 0 with x : ?. As a
     program runs, no type gives a tuple labels.
   - Precision: `let x : (b=Int, a=Int) = (a=1, b=2) in fst(x)` gives 2, and 1 with
     x : ?. Nor does an unknown type give it another order. With the tuple
     written as the type has it, precision holds in both.
   - Precision: `let x : (a=Int, b=Int) = fix (p, a=q) -> (a=1, b=2) in x` is
     (a=1, b=2), and (b=2, a=1) with x : ?, a known fault below. There the
     pattern alone gives the body an order.
   - Precision: `let v = (b=1) in let t : (a=(b=Int)) = v in
     case t | (a=x) => 0 | (b=y) => y end` gives 0, and 1 with t : ?. Only a type
     that is known says that v is not the tuple, but the entry a of it.
   - Casts: `((a=1, b=2) : ?) : (b=Int, a=Int)` is (b=2, a=1), though
     `let v = (a=1, b=2) in let y : (b=Int, a=Int) = v in y` is an error: a type
     that is known has another order, and says so. Of a value of unknown type
     only the names say where each entry goes.
   - Filling: `let x : O((?=Int)) = N in let y : O((?=Int)) = (x : ?) in y`, with
     `type O(t) = + N + Got(t)`, gives N, and is stuck once the two holes are filled
     with different labels. A type does not say which hole of the program it has.
     So two that are written alike are taken to have the same one, as a type has
     where it is used twice: `let x : O((?=Int)) = N in x` would wait otherwise.
     The other entries are judged as they are beside a known label.
   - Filling: a fixpoint's pattern and its annotation supply the expected
     type for its body. Filling a label there can add or reorder fields, or
     leave a cast stuck. The examples below also show how a label given to
     a constructor's payload by its type can leave equality stuck against a
     bare payload.
   - In part: `f(_, 2)(a=1)` where f is of unknown type is f((a=1), 2). Nothing
     says that a is a parameter, and not a label of the value.

   These generators give both programs a law compares, one with a type
   unknown, a hole filled or a label left out. `Programs` draws partial
   applications and reordered labels but does not supply that second program. */
open Alcotest;
open Language;
open Test_Statics_Prelude;
module Gen = QCheck.Gen;

let parse_exp = AtOnce.exp;

let evaluate = (elab: Exp.t): Exp.t =>
  fst(Evaluator.evaluate(~env=Builtins.env_init, elab));

let rec has_type = (v: Exp.t, ty: Typ.t): bool =>
  /* An entry that takes no label may be `(?)`. */
  switch (Typ.strip_wrappers(ty).term) {
  | Unknown(_) => true
  | Atom(cls) =>
    switch (Exp.strip_wrappers(v).term) {
    | Atom(atom) => Atom.equal_cls(Atom.cls_of_t(atom), cls)
    | _ => false
    }
  | List(ty) =>
    switch (Exp.strip_wrappers(v).term) {
    | ListLit((rows, _)) => List.for_all(rows, ~f=r => has_type(r, ty))
    /* A finished list has to be a list literal once wrappers are stripped. */
    | _ => false
    }
  | Prod(tys) =>
    switch (Exp.strip_wrappers(v).term) {
    | Tuple(es) =>
      List.length(es) == List.length(tys)
      && List.for_all2_exn(es, tys, ~f=(e, ty) =>
           switch (
             TupleEntry.line_up(
               TupleEntry.claim(~unwritten=_ => Closed, e),
               Typ.label_claim(ty),
             )
           ) {
           | Agree(_) => has_type(TupleEntry.value(e), TupleEntry.value(ty))
           | Differ
           | NotKnownYet(_) => false
           }
         )
    | _ => false
    }
  /* The programs below have no other types */
  | _ => Alcotest.failf("unexpected type %s", Typ.pretty_print(ty))
  };

/* Whether a result shows a cast that failed, a label that is a hole, or a
   match that waits for the order or the labels of its tuple's entries. The
   casts in a function have not run. */
let shows_why = (d: Exp.t): bool => {
  let found = ref(false);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (Exp.term_of(e)) {
          | Fun(_)
          | TypFun(_) => e
          | term =>
            switch (term) {
            | Asc(_) => found := true
            | Tuple(es)
            | DeferredAp(_, es)
                when List.exists(es, ~f=TupleEntry.label_unknown) =>
              found := true
            | Match(scrut, rules) =>
              let waits = ((p, _)) =>
                switch (PatternMatch.matches(Id.Map.empty, p, scrut).matches) {
                | IndetMatch => true
                | Matches(_)
                | DoesNotMatch => false
                };
              if (List.exists(rules, ~f=waits)) {
                found := true;
              };
            /* only these are looked for */
            | _ => ()
            };
            continue(e);
          },
      d,
    );
  found^;
};

let show = (d: Exp.t): string =>
  Haz3lcore.(
    Printer.of_segment(
      ExpToSegment.exp_to_segment(
        ~ctx=ExpToSegment.in_scope_everywhere,
        ~settings={
          ...ExpToSegment.Settings.of_core(~inline=true, CoreSettings.on),
          show_ascriptions: true,
        },
        d,
      ),
    )
  );

type verdict =
  | SaysNothing
  | Holds
  | Fails(string);

let ctx = lazy(Builtins.ctx_init(Some(Int)));
let statics = (exp: Exp.t): (Statics.Map.t, Exp.t) =>
  Statics.mk(CoreSettings.on, Lazy.force(ctx), exp);

/* Whether there are marks other than Redundant, which stops no program */
/* With [~missing=true], also beside a case that is missing: the program runs. */
let has_errors = (~missing=false, map: Statics.Map.t): bool =>
  List.exists(errors(map), ~f=((_, marks)) =>
    !
      List.for_all(marks, ~f=mark =>
        switch (mark) {
        | InexhaustiveMatch([], _) => missing
        /* Any other mark is an error or is not, whatever is asked. */
        | mark => Mark.is_redundant(mark)
        }
      )
  );

/* Whether a finished value, without labels that are holes unless `holes`, is
   also what another program gave; `None` if the first is not finished. A
   label hole of the first may be any label in the second. */
let rec same_value = (~holes: bool, v: Exp.t, v': Exp.t): option(bool) =>
  switch (Exp.strip_wrappers(v).term) {
  | Atom(_) => Some(Exp.fast_equal(v, v'))
  | Tuple(es) when holes || !List.exists(es, ~f=TupleEntry.label_unknown) =>
    let es' =
      switch (Exp.strip_wrappers(v').term) {
      | Tuple(es') when List.length(es) == List.length(es') => Some(es')
      | _ => None
      };
    let same_entry = (e, e') =>
      same_value(~holes, TupleEntry.value(e), TupleEntry.value(e'))
      |> Option.map(~f=same =>
           same
           && (
             switch (TupleEntry.labels_agree(e, e')) {
             | Some(agree) => agree
             | None => TupleEntry.label_unknown(e)
             }
           )
         );
    switch (es') {
    | Some(es') =>
      List.map2_exn(es, es', ~f=same_entry)
      |> Option.all
      |> Option.map(~f=List.for_all(~f=Fn.id))
    | None =>
      /* Only whether v is finished is still to be known */
      List.map(es, ~f=e => same_entry(e, e))
      |> Option.all
      |> Option.map(~f=_ => false)
    };
  | ListLit((es, _)) =>
    switch (Exp.strip_wrappers(v').term) {
    | ListLit((es', _)) when List.length(es) == List.length(es') =>
      List.map2_exn(es, es', ~f=same_value(~holes))
      |> Option.all
      |> Option.map(~f=List.for_all(~f=Fn.id))
    | _ =>
      List.map(es, ~f=e => same_value(~holes, e, e))
      |> Option.all
      |> Option.map(~f=_ => false)
    }
  | Constructor(name, _) when Ascriptions.is_nullary(Exp.strip_wrappers(v)) =>
    switch (Exp.strip_wrappers(v').term) {
    | Constructor(name', _) => Some(String.equal(name, name'))
    /* anything else is no such constructor */
    | _ => Some(false)
    }
  | Ap(_, { term: Constructor(name, _), _ }, arg) =>
    switch (Exp.strip_wrappers(v').term) {
    | Ap(_, { term: Constructor(name', _), _ }, arg')
        when String.equal(name, name') =>
      same_value(~holes, arg, arg')
    /* Only whether v is finished is still to be known */
    | _ => same_value(~holes, arg, arg) |> Option.map(~f=_ => false)
    }
  /* Any other form has a hole or a failed cast in it, or is a function,
     which the programs below do not give */
  | _ => None
  };

/* Whether a value of type `?` turned out not to have what is asked of it: a
   projection is left, whose label it has not, a builtin's call on what is no
   pair or no tuple, or a partial application's on what is not the arguments
   left. Labels on those are an error where the type is known, so they count
   only `if_unknown`. */
let lacks_what_is_asked = (~if_unknown: bool, d: Exp.t): bool => {
  let entries = (d: Exp.t) =>
    switch (Exp.strip_wrappers(d).term) {
    | Tuple(es) => Some(List.map(es, ~f=TupleEntry.value))
    /* anything else is no tuple */
    | _ => None
    };
  let is_not_for = (name, arg) =>
    switch (name, entries(arg)) {
    | ("fst" | "snd", Some([_, _])) => false
    | ("fst" | "snd", _) => true
    | ("omit_all_labels", es) => Option.is_none(es)
    | ("omit_labels", Some([tup, ..._])) => Option.is_none(entries(tup))
    /* the programs below call no other */
    | _ => false
    };
  let found = ref(false);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (Exp.term_of(e)) {
          | Dot(_) => found := true
          | Ap(_, { term: BuiltinFun(name), _ }, arg)
              when is_not_for(name, arg) =>
            found := true
          | Ap(_, { term: DeferredAp(_, args), _ }, arg) =>
            let left =
              List.count(args, ~f=e => Exp.is_deferral(TupleEntry.value(e)));
            switch (Exp.strip_wrappers(arg).term) {
            | Tuple(es) when List.length(es) == left =>
              if (if_unknown
                  && List.exists(es, ~f=e =>
                       Option.is_none(TupleEntry.unlabeled_value(e))
                     )) {
                found := true;
              }
            /* anything else is not as many arguments */
            | _ => found := true
            };
          /* only these are looked for */
          | _ => ()
          };
          continue(e);
        },
      d,
    );
  found^;
};

/* Whether a result stops at the exception to soundness: a finished value that no
   pattern it was given to matches */
let stops_at_a_pattern = (d: Exp.t): bool => {
  let found = ref(false);
  let rec finished = (v: Exp.t) =>
    switch (Exp.strip_wrappers(v).term) {
    | Ap(_, { term: Constructor(_), _ }, v) => finished(v)
    | _ => Option.is_some(same_value(~holes=true, v, v))
    };
  let look = (ps, v) =>
    if (finished(v)
        && !
             List.exists(ps, ~f=p =>
               switch (PatternMatch.matches(Id.Map.empty, p, v).matches) {
               | Matches(_) => true
               | DoesNotMatch
               | IndetMatch => false
               }
             )) {
      found := true;
    };
  let rec param = (f: Exp.t) =>
    switch (Exp.strip_wrappers(f).term) {
    | Closure(_, f) => param(f)
    | Fun(p, _, _, _) => [p]
    /* what is no function yet has no pattern */
    | _ => []
    };
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (Exp.term_of(e)) {
          | Let(p, v, _) => look([p], v)
          | Match(v, rules) => look(List.map(rules, ~f=fst), v)
          | Ap(_, f, v) =>
            switch (param(f)) {
            | [] => ()
            | ps => look(ps, v)
            }
          /* only these match a value */
          | _ => ()
          };
          continue(e);
        },
      d,
    );
  found^;
};

let soundness = (~stops=false, src: string): verdict => {
  let exp = parse_exp(src);
  let (map, elab) = statics(exp);
  switch (errors(map)) {
  | [_, ..._] => SaysNothing
  | [] =>
    let ty =
      switch (synthesized_type(~normalize=true, map, exp)) {
      | Some(ty) => ty
      | None => Alcotest.failf("no type for `%s`", src)
      };
    let result = evaluate(elab);
    let holds =
      switch (Typ.strip_wrappers(ty).term) {
      /* `?` does not say what the value is, but there has to be one, unless it
         has not got what the program asks of it. */
      | Unknown(_) =>
        Option.is_some(same_value(~holes=true, result, result))
        || lacks_what_is_asked(
             ~if_unknown=String.is_substring(src, ~substring=": ?)"),
             result,
           )
      | _ => has_type(result, ty)
      };
    holds || shows_why(result) || stops && stops_at_a_pattern(result)
      ? Holds
      : Fails(
          Printf.sprintf(
            "`%s` has type %s and no marks, but gives %s",
            src,
            Typ.pretty_print(ty),
            show(result),
          ),
        );
  };
};

/* Which arms of its case are marked Redundant */
let marked_arms = (map: Statics.Map.t, exp: Exp.t): list(bool) => {
  let redundant = ref([]);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (Exp.term_of(e)) {
          | Match(_, rules) =>
            redundant :=
              List.map(rules, ~f=((p, _)) =>
                switch (Statics.Map.lookup(Pat.rep_id(p), map)) {
                | Some(info) =>
                  List.exists(Info.marks_of(info), ~f=Mark.is_redundant)
                | None => false
                }
              )
          | _ => ()
          };
          continue(e);
        },
      exp,
    );
  redundant^;
};

/* The arms are numbered: arm i gives i */
let coverage = (arms: list(string), arg: string, ty: string): verdict => {
  let src =
    Printf.sprintf(
      "let f = fun (x : %s) -> case x %s end in f(%s : ?)",
      ty,
      Test_Statics_Prelude.numbered_arms(arms),
      arg,
    );
  let exp = parse_exp(src);
  let (map, elab) = statics(exp);
  if (has_errors(~missing=true, map)) {
    SaysNothing;
  } else {
    let result = evaluate(elab);
    let runs = i =>
      switch (Exp.strip_wrappers(result).term) {
      | Atom(Int(n)) => Bigint.equal(n, Bigint.of_int(i))
      | _ => false
      };
    switch (
      List.findi(marked_arms(map, exp), ~f=(i, marked) => marked && runs(i))
    ) {
    | Some((i, _)) =>
      Fails(
        Printf.sprintf("`%s` marks arm %d Redundant, and runs it", src, i),
      )
    | None => Holds
    };
  };
};

/* A case on a labeled value takes the first rule that has its labels, and that
   rule is not marked Redundant, whether the type is known or not. A rule with
   other labels may have its mark where it is known. */
type labeled_case = {
  arms: list(string),
  value: string,
  ty: string,
  taken: int,
};
let taken_by_label = ({ arms, value, ty, taken }): verdict => {
  let src =
    Printf.sprintf(
      "let t : %s = %s in case t %s end",
      ty,
      value,
      Test_Statics_Prelude.numbered_arms(arms),
    );
  let v = evaluate(snd(statics(parse_exp(src))));
  if (String.equal(show(v), Int.to_string(taken))) {
    switch (coverage(arms, value, ty)) {
    | Fails(_) as fails => fails
    | Holds
    | SaysNothing => Holds
    };
  } else {
    Fails(Printf.sprintf("`%s` gives %s, not %d", src, show(v), taken));
  };
};

/* The value of a program without errors, whatever its form; None if it has
   some */
let result_of_exp = exp => {
  let (map, elab) = statics(exp);
  has_errors(map) ? None : Some(evaluate(elab));
};

let result = src => result_of_exp(parse_exp(src));

/* Whether the second program gives the same value as the first gave, if it has
   no errors. */
let compared_with =
    (~holes, ~except=_ => false, v: Exp.t, src: string, src': string): verdict =>
  switch (result(src')) {
  | None => SaysNothing
  | Some(v') =>
    switch (same_value(~holes, v, v')) {
    | None =>
      Fails(
        "lost the finished value of " ++ src ++ " when comparing with " ++ src',
      )
    | Some(true) => Holds
    | Some(false) when except(v') => SaysNothing
    | Some(false) =>
      Fails(
        Printf.sprintf(
          "`%s` gives %s, but `%s` gives %s",
          src,
          show(v),
          src',
          show(v'),
        ),
      )
    }
  };

/* The value of a program without errors, if it is finished */
let finished_result = (~holes, src: string): option(Exp.t) =>
  result(src)
  |> Option.filter(~f=v => Option.is_some(same_value(~holes, v, v)));

/* If the first program gives a finished value, so does the second, and the
   same one. */
let gives_the_same =
    (~holes=false, ~except=_ => false, src: string, src': string): verdict =>
  switch (finished_result(~holes, src)) {
  | None => SaysNothing
  | Some(v) => compared_with(~holes, ~except, v, src, src')
  };

/* Types are generated with what is not known of them in braces, as {Int}: a
   program is then written with `?` for it, or with what it is. */
let with_unknowns = (src: string): string =>
  Str.global_replace(Str.regexp("{[^{}]*}"), "?", src);
let without_unknowns = (src: string): string =>
  String.filter(src, ~f=c => !Char.equal(c, '{') && !Char.equal(c, '}'));

/* The editor's parser marks the last type of a few long programs as not parsed,
   though alone it reads it. That says nothing about types. */
let parse_failed = (map: Statics.Map.t): bool =>
  List.exists(errors(map), ~f=((_, marks)) =>
    List.mem(marks, Mark.TypParseFailure, ~equal=Poly.equal)
  );

/* `as_typed` is the program with each tuple written as its unknown types have
   it, if they have it in another way (see Precision above). */
let precision =
    (~as_typed=?, ~stops=false, ~except=(_, _, _) => false, raw: string)
    : verdict => {
  let more = without_unknowns(raw);
  let less = with_unknowns(Option.value(as_typed, ~default=raw));
  switch (finished_result(~holes=false, more)) {
  | None => SaysNothing
  | Some(v) =>
    let fails = why =>
      Fails(
        Printf.sprintf(
          "`%s` gives %s, but `%s` %s",
          more,
          show(v),
          less,
          why,
        ),
      );
    switch (result(less)) {
    | None => fails("has errors")
    | Some(v') =>
      switch (same_value(~holes=false, v', v)) {
      | Some(true) => Holds
      | Some(false) when except(less, v, v') => SaysNothing
      | Some(false) => fails("gives " ++ show(v'))
      | None =>
        shows_why(v') || stops && stops_at_a_pattern(v')
          ? Holds : fails("is stuck at " ++ show(v'))
      }
    };
  };
};

/* Whether a text shows a label, or a `_` or `?` in the place of one: only an
   entry's `=` has something right before it. */
let shows_label = (text: string): bool =>
  switch (Str.search_forward(Str.regexp("[A-Za-z0-9_`?]=[^=>]"), text, 0)) {
  | _ => true
  | exception Stdlib.Not_found => false
  };

/* A program without labels: its result, each step to it and each probe on the
   way show none. */
let plainness = (src: string): verdict => {
  let exp = parse_exp(src);
  let (map, elab) = statics(exp);
  let check_shown = (where, ds) =>
    List.map(ds, ~f=show)
    |> List.find(~f=shows_label)
    |> Option.map(~f=text =>
         Printf.sprintf("`%s` shows %s %s", src, text, where)
       );
  let rec steps = (n, d) =>
    n == 0
      ? []
      : (
        switch (Test_Evaluator_Prelude.single_step(d)) {
        | Some(d) => [d, ...steps(n - 1, d)]
        | None => []
        }
      );
  switch (
    Evaluator.evaluate_and_limit(
      ~step_limit=10000,
      ~eval_info=
        Test_Evaluator_Prelude.eval_info_with_probes(
          {
            all: true,
            own: [],
          },
          exp,
          map,
        ),
      ~env=Builtins.env_init,
      elab,
    )
  ) {
  | StepLimitExceeded => SaysNothing
  | LimitedCompleted((result, state)) =>
    let samples =
      EvaluatorState.get_probes(state)
      |> Id.Map.data
      |> List.concat
      |> List.map(~f=(s: Sample.t) => s.value);
    switch (
      List.find_map(
        [
          ("as its result", [result]),
          ("in a step", steps(30, elab)),
          ("in a probe", samples),
        ],
        ~f=((where, ds)) =>
        check_shown(where, ds)
      )
    ) {
    | Some(message) => Fails(message)
    | None => Holds
    };
  };
};

/* A program is written with its tuple left out, as `$`. */
let ascription = ((program, tuple): (string, string)): verdict => {
  let with_tuple = tuple =>
    String.substr_replace_all(program, ~pattern="$", ~with_=tuple);
  gives_the_same(with_tuple("(" ++ tuple ++ " : ?)"), with_tuple(tuple));
};

/* Only a failure at the corresponding operation is excused. Keep checking
   the other fills of this very program, including any change of value. */
let known_filling_fault = (src, filled: Exp.t) =>
  switch (Exp.strip_wrappers(filled).term) {
  | BinOp(Poly(Equals), _, _) =>
    String.is_substring(src, ~substring="type O(t)")
    && String.is_substring(src, ~substring="y == ")
  /* Only the equality on constructor payloads can be excused here. */
  | _ => false
  };

/* Generated fixpoints have closed tuple bodies. Excuse a different value
   only if the fixpoint permutes whole entries and substituting the two
   orders for the fixpoint reproduces both answers. */
let fixpoint_reorders = (src, expected, actual) => {
  let exp = parse_exp(src);
  switch (exp.term) {
  | Let(p, { term: FixF(_, body, _), _ } as fix, rest) =>
    let gives = (value, answer) =>
      Option.exists(
        result_of_exp({
          ...exp,
          term: Let(p, value, rest),
        }),
        ~f=Exp.fast_equal(answer),
      );
    let sorted = entries =>
      List.sort(entries, ~compare=(a, b) =>
        Option.compare(
          String.compare,
          TupleEntry.known_label_name(a),
          TupleEntry.known_label_name(b),
        )
      )
      |> Exp.to_tuple;
    switch (result_of_exp(body), result_of_exp(fix)) {
    | (
        Some({ term: Tuple(es), _ } as before),
        Some({ term: Tuple(fs), _ } as after),
      ) =>
      !Exp.fast_equal(before, after)
      && Exp.fast_equal(sorted(es), sorted(fs))
      && gives(before, expected)
      && gives(after, actual)
    /* Only a permutation of two tuples can account for this failure. */
    | _ => false
    };
  /* The generator binds every fixpoint directly in a let. */
  | _ => false
  };
};

let filling_fault = (name, src) =>
  Test_Evaluator_Prelude.known_fault(
    name,
    () => {
      let filled = String.substr_replace_all(src, ~pattern="?=", ~with_="a=");
      switch (gives_the_same(~holes=true, src, filled)) {
      | Fails(_) => false
      | Holds => true
      | SaysNothing => fail("expected a well-typed pair and a finished value")
      };
    },
  );

/* Every way to fill the label holes of a program, or, if they are [~one_hole], to
   fill that. A fill that repeats a label leaves a mark, so what is said of it is
   nothing. */
let filling = (~one_hole=false, src: string): verdict => {
  let fill =
    one_hole
      ? String.substr_replace_all : String.substr_replace_first(~pos=0);
  let rec fills = src =>
    switch (String.substr_index(src, ~pattern="?=")) {
    | None => [src]
    | Some(_) =>
      List.concat_map(["a", "b", "c", "_"], ~f=label =>
        fills(fill(src, ~pattern="?=", ~with_=label ++ "="))
      )
    };
  let verdicts =
    switch (finished_result(~holes=true, src)) {
    | Some(v) =>
      List.map(
        fills(src),
        ~f=
          compared_with(
            ~holes=true,
            ~except=known_filling_fault(src),
            v,
            src,
          ),
      )
    | None => []
    };
  List.fold(verdicts, ~init=SaysNothing, ~f=(acc, verdict) =>
    switch (acc, verdict) {
    | (Fails(_), _) => acc
    | (_, Fails(_)) => verdict
    | (Holds, _)
    | (_, Holds) => Holds
    | (SaysNothing, SaysNothing) => SaysNothing
    }
  );
};

let pick = Gen.oneof_list;
let weighted = Gen.oneof_list_weighted;
let ( let* ) = Gen.(>>=);

let label =
  weighted([(4, "a="), (3, "b="), (2, "_="), (1, "?="), (4, "")]);

let named_fields = ["a=", "b=", "c="];
/* An entry: the label as written, and a value */
let entries_of = (sizes: Gen.t(int)): Gen.t(list((string, string))) => {
  let entry = {
    let* l = label;
    let* v = pick(["1", "true"]);
    Gen.return((l, v));
  };
  let* n = sizes;
  let* es = Gen.list_size(Gen.return(n), entry);
  /* A single entry without a label is no tuple */
  Gen.return(
    switch (es) {
    | [("", v)] => [("a=", v)]
    | _ => es
    },
  );
};

let written = (es: list((string, string))): string =>
  "("
  ++ String.concat(~sep=", ", List.map(es, ~f=((l, v)) => l ++ v))
  ++ ")";

let entries = entries_of(weighted([(1, 1), (5, 2), (1, 3)]));

/* The entries' own type, unknown as a whole */
let type_of_value =
  fun
  | "true" => "Bool"
  | "\"v\"" => "String"
  | _ => "Int";

let unknown_type_of = (es: list((string, string))): string =>
  "{"
  ++ written(List.map(es, ~f=((l, v)) => (l, type_of_value(v))))
  ++ "}";

/* A type that may be the entries' or miss them: mostly it knows less. Some
   of it may be one of the type variables `vars`. What is unknown as a whole is
   the type of the entries `as_typed`. */
let type_near =
    (
      ~vars: list(string)=[],
      ~as_typed: option(list((string, string)))=?,
      es: list((string, string)),
    )
    : Gen.t(string) => {
  let entry = ((l, v)) => {
    let* l' = label;
    let* l = weighted([(5, l), (2, ""), (2, l')]);
    let known = type_of_value(v);
    let* ty =
      weighted(
        [(8, known), (6, "{" ++ known ++ "}"), (1, "({" ++ known ++ "})")]
        @ List.map(vars, ~f=var => (6, var)),
      );
    Gen.return((l, ty));
  };
  let* tys = Gen.flatten_list(List.map(es, ~f=entry));
  let* tys = weighted([(3, tys), (1, List.rev(tys))]);
  weighted([
    (
      6,
      switch (tys) {
      | [("", ty)] => written([("_=", ty)])
      | _ => written(tys)
      },
    ),
    (1, unknown_type_of(Option.value(as_typed, ~default=es))),
  ]);
};

let pattern_near = (es: list((string, string))): Gen.t(string) => {
  let* es = weighted([(3, es), (1, List.rev(es))]);
  let* ls =
    Gen.flatten_list(
      List.map(
        es,
        ~f=((l, _)) => {
          let* l' = label;
          weighted([(3, l), (2, ""), (2, l')]);
        },
      ),
    );
  Gen.return(
    switch (ls) {
    | [""] => "(_=p0)"
    | _ =>
      written(List.mapi(ls, ~f=(i, l) => (l, "p" ++ Int.to_string(i))))
    },
  );
};

let is_name = (l: string): bool =>
  List.mem(["a=", "b=", "c=", "d="], l, ~equal=String.equal);

/* The entries as a type may have them that names those without a label, or, if
   all have a name, has them in another order */
let named_by_type =
    (es: list((string, string))): Gen.t(list((string, string))) => {
  let* names = Gen.shuffle_list(named_fields);
  Gen.return(
    List.for_all(es, ~f=((l, _)) => is_name(l))
      ? List.rev(es)
      : List.mapi(es, ~f=(i, (l, v)) =>
          (String.is_empty(l) ? List.nth_exn(names, i) : l, v)
        ),
  );
};

let labeled_case: Gen.t(labeled_case) = {
  let* size = weighted([(3, 1), (1, 2)]);
  let names =
    Gen.map(List.take(_, size), Gen.shuffle_list(["a=", "b=", "c="]));
  let* wrap =
    pick([
      (s, _) => s,
      (s, _) => "[" ++ s ++ "]",
      (s, other) => "(" ++ s ++ ", " ++ other ++ ")",
    ]);
  let write = (f, names) => written(List.map(names, ~f=l => (l, f)));
  let* of_value = names;
  let* n = Gen.int_range(1, 3);
  let* of_rules = Gen.list_size(Gen.return(n), names);
  let* ty =
    pick(["?", wrap("?", "Bool"), wrap(write("Int", of_value), "Bool")]);
  let same_names = names =>
    String.Set.equal(
      String.Set.of_list(names),
      String.Set.of_list(of_value),
    );
  Gen.return({
    arms:
      List.map(of_rules, ~f=names => wrap(write("_", names), "_")) @ ["_"],
    value: wrap(write("1", of_value), "true"),
    ty,
    taken:
      switch (List.findi(of_rules, ~f=(_, names) => same_names(names))) {
      | Some((i, _)) => i
      | None => n
      },
  });
};

/* What a program does with x, a tuple of the entries */
let body = (~as_typed=?, es: list((string, string))): Gen.t(string) => {
  let* l = pick(["a", "b"]);
  let* other = entries;
  let* ty = type_near(~as_typed?, es);
  let* pat = pattern_near(es);
  let* default = pick(["0", "false"]);
  let* e =
    weighted([
      (2, "x"),
      (3, written(other) ++ " ... x"),
      (3, "x ... " ++ written(other)),
      (3, "x : " ++ ty),
      (2, Printf.sprintf("case x | %s => p0 | _ => %s end", pat, default)),
      (
        2,
        Printf.sprintf("case (x : ?) | %s => p0 | _ => %s end", pat, default),
      ),
      (2, "fst(x)"),
      (2, "snd(x)"),
      (1, "omit_labels(x, " ++ l ++ ")"),
      (1, "x.(b,a)"),
      (1, "x.(a)"),
      (1, "[x].(a,b)"),
      (1, "omit_all_labels(x)"),
    ]);
  weighted([(2, e), (3, "(" ++ e ++ ")." ++ l)]);
};

/* A program with a tuple left out, as `$`, that tuple, and the tuple as the
   types that are unknown as a whole have it */
type open_program = {
  program: string,
  tuple: string,
  as_typed: string,
};
let open_program = (~fix_binder=Fn.id, entries): Gen.t(open_program) => {
  let* es = entries;
  let* named = named_by_type(es);
  let* as_typed = weighted([(3, es), (2, named)]);
  let* ty = type_near(~as_typed, es);
  let* poly_ty = type_near(~vars=["A"], ~as_typed, es);
  let* arg = weighted([(3, "?"), (1, "Int"), (1, "Bool")]);
  let* body = body(~as_typed, es);
  let* p1 = pattern_near(es);
  let* p2 = pattern_near(es);
  let* ty2 = type_near(~as_typed, es);
  let* taken = pick(["true", "false"]);
  /* The other branch: of a type near the tuple's, or written out, with a `_`
     where the tuple has nothing for a label */
  let* as_type = pick([true, false]);
  let other_literal =
    written(
      List.map(es, ~f=((l, v)) => (String.is_empty(l) ? "_=" : l, v)),
    );
  let exact = unknown_type_of(as_typed);
  let* w_ty = pick([ty, exact]);
  let* deferrals = pick(["_, _", "a=_, b=_", "_, _, _"]);
  let (branch1, branch2) = {
    let other =
      written(
        List.map(es, ~f=((_, v)) => ("", v))
        |> (
          fun
          | [("", v)] => [("_=", v)]
          | es => es
        ),
      );
    let other =
      as_type ? Printf.sprintf("(%s : %s)", other, ty2) : other_literal;
    String.equal(taken, "true") ? ("w", other) : (other, "w");
  };
  let fix = p =>
    Printf.sprintf(
      "let x : %s = fix %s -> $ in %s",
      ty,
      fix_binder(p),
      body,
    );
  let* program =
    pick([
      Printf.sprintf(
        "let w : %s = $ in let x = if %s then %s else %s in %s",
        w_ty,
        taken,
        branch1,
        branch2,
        body,
      ),
      Printf.sprintf("let f = fun (x : %s) -> %s in f(_)($)", ty, body),
      Printf.sprintf("let f = fun (p0, q) -> p0 in f(_, _)($)"),
      /* A label hole in the parameter makes the call wait, as it may. */
      Printf.sprintf(
        "let f = fun %s -> p0 in f(%s)($)",
        String.is_substring(p1, ~substring="?=") ? "(p0, q)" : p1,
        deferrals,
      ),
      Printf.sprintf("let x : %s = $ in %s", ty, body),
      Printf.sprintf("let x = $ in %s", body),
      fix(p1),
      fix(Printf.sprintf("(%s : %s)", p1, ty2)),
      Printf.sprintf("let f = fun (x : %s) -> %s in f($)", ty, body),
      Printf.sprintf(
        "let f = typfun A -> fun (x : %s) -> %s in f@<%s>($)",
        poly_ty,
        body,
        arg,
      ),
      Printf.sprintf("case $ | %s => p0 | %s => p0 | _ => 0 end", p1, p2),
    ]);
  Gen.return({
    program,
    tuple: written(es),
    /* where such a type is in the program */
    as_typed:
      written(
        String.is_substring(program, ~substring=exact) ? as_typed : es,
      ),
  });
};

/* A program, and the same one with its tuple as its unknown types have it */
let put_tuple = gen => {
  let* { program, tuple, as_typed } = gen;
  let* ascribed = pick([true, false]);
  let with_tuple = tuple =>
    String.substr_replace_all(
      program,
      ~pattern="$",
      ~with_=ascribed ? "(" ++ tuple ++ " : ?)" : tuple,
    );
  Gen.return((with_tuple(tuple), with_tuple(as_typed)));
};
let raw_program = put_tuple(open_program(entries));
let program = Gen.map(((raw, _)) => with_unknowns(raw), raw_program);

/* An unknown type that names the entries of a tuple without labels, or has those
   of one with labels in another order, and a use of the tuple at the same names
   in this order or another. With it, the program with the tuple written as the
   type has it. */
let raw_named_by_type: Gen.t((string, string)) = {
  let* n = pick([2, 2, 3]);
  let numbered = ls =>
    List.mapi(ls, ~f=(i, l) => (l, Int.to_string(i + 1)));
  let names = List.take(named_fields, n);
  let* names_of_type = Gen.shuffle_list(names);
  let* labels =
    weighted([
      (3, List.map(names, ~f=_ => "")),
      /* some are written, in their place */
      (1, List.mapi(names_of_type, ~f=(i, l) => i == 0 ? l : "")),
      (1, names),
    ]);
  let es = numbered(labels);
  let as_typed =
    List.for_all(labels, ~f=is_name)
      ? List.map(names_of_type, ~f=l =>
          (l, List.Assoc.find_exn(es, l, ~equal=String.equal))
        )
      : numbered(names_of_type);
  let* names_of_use = Gen.shuffle_list(names);
  let of_use = f =>
    written(List.mapi(names_of_use, ~f=(i, l) => (l, f(i))));
  let use_ty = of_use(_ => "Int");
  let use_pat = of_use(i => "p" ++ Int.to_string(i));
  let* l = pick(["a", "b"]);
  let* use =
    pick([
      Printf.sprintf("((x : ?) : %s)", use_ty),
      Printf.sprintf("((x : ?) : %s).%s", use_ty, l),
      Printf.sprintf("case (x : ?) | %s => p0 | _ => 0 end", use_pat),
      Printf.sprintf("let f = fun %s -> p0 in f((x : ?))", use_pat),
      "x." ++ l,
      "((a=7) ... x).b",
      "omit_all_labels(x)",
    ]);
  let ty = unknown_type_of(as_typed);
  let* program =
    pick([
      Printf.sprintf("let x : %s = $ in %s", ty, use),
      Printf.sprintf("let x = ($ : %s) in %s", ty, use),
      Printf.sprintf("let g = fun (x : %s) -> %s in g($)", ty, use),
      Printf.sprintf("let g = fun (x : %s) -> %s in g(($ : ?))", ty, use),
    ]);
  let with_tuple = es =>
    String.substr_replace_all(program, ~pattern="$", ~with_=written(es));
  Gen.return((with_tuple(es), with_tuple(as_typed)));
};

/* A value that is the only entry of a labeled tuple, or the tuple, or neither,
   put where the tuple is expected, in each way there is. A label that only a
   type gives is not left out with the type: (a={(b=Int)}) puts 1 into (b=1),
   and (a=?) has nothing to say so. */
let raw_lift: Gen.t(string) = {
  let* (value, value_ty) =
    pick([
      ("1", "Int"),
      ("true", "Bool"),
      ("(a=1)", "(a=Int)"),
      ("(b=1)", "(b=Int)"),
      ("(_=1)", "(_=Int)"),
      ("(a=(b=1))", "(a=(b=Int))"),
      ("(1, 2)", "(Int, Int)"),
    ]);
  let* v = weighted([(3, "{" ++ value_ty ++ "}"), (1, value_ty)]);
  let* field = pick(["Int", "{Int}", "(b=Int)", "(b={Int})", "(_=Int)"]);
  let ty = "(a=" ++ field ++ ")";
  let* body =
    pick([
      "x",
      "x.a",
      "omit_all_labels(x)",
      "case x | (a=p) => p | _ => 0 end",
      "case x | (b=p) => 0 | (a=p) => p end",
      "case x | (a=(b=p)) => p | _ => 0 end",
    ]);
  let* other = pick(["1", "(a=1)", "(b=1)"]);
  let* program =
    pick([
      Printf.sprintf("let x : %s = v in %s", ty, body),
      Printf.sprintf("let f = fun (x : %s) -> %s in f(v)", ty, body),
      Printf.sprintf("let f = fun (x : %s) -> %s in f(_)(v)", ty, body),
      Printf.sprintf("let f = fun (x : %s, y) -> %s in f(v, 2)", ty, body),
      Printf.sprintf("let f = fun (x : %s, y) -> %s in f(_, 2)(v)", ty, body),
      "let f = fun (a=p) -> p in f(v)",
      "let f = fun (_=p) -> p in f(_=_)(_=v)",
      "let (a=p) = v in p",
      Printf.sprintf(
        "type T = + A(%s) in case A(v) | A(x) => %s end",
        ty,
        body,
      ),
      Printf.sprintf(
        "let x : %s = if true then v else %s in %s",
        ty,
        other,
        body,
      ),
      Printf.sprintf(
        "let x : %s = if false then %s else v in %s",
        ty,
        other,
        body,
      ),
      Printf.sprintf("let x = v in %s", body),
    ]);
  Gen.return(Printf.sprintf("let v : %s = %s in %s", v, value, program));
};
let lift = Gen.map(with_unknowns, raw_lift);

/* A constructor, or its full or partial application, alone or in branches, and a
   match on it: where its type is expected, and where a tuple is that has the type
   under its only label. There the value is put under the label, and so are the
   patterns, if the tuple itself is matched. Often only the expected type declares
   the constructor. An outer type may declare one of its name too, with another arity,
   and a module may have the name. */
let under_label: Gen.t((string, string)) = {
  let* (parameter, values, args) =
    pick([
      ("", ["A(1, 2)", "B(3)", "C"], ""),
      ("Int -> ", ["A(1, _)", "A(_, 2)", "B"], "(5)"),
      ("(Int, Int) -> ", ["A", "A(_, _)"], "(5, 6)"),
    ]);
  let* v = pick(values);
  let* w = pick(values);
  let* value =
    pick([
      v,
      "(" ++ v ++ ")",
      Printf.sprintf("if true then %s else %s", v, w),
      Printf.sprintf("case 1 | 2 => %s | _ => %s end", w, v),
    ]);
  let name = String.prefix(v, 1);
  let* outer =
    pick([
      "",
      Printf.sprintf("type O = +%s in ", name),
      Printf.sprintf("type O = +%s(Int) in ", name),
      Printf.sprintf("module %s = { let a = 1 } in ", name),
      Printf.sprintf(
        "module %s = { let a = 1 } in type O = +%s in ",
        name,
        name,
      ),
    ]);
  let ty = Printf.sprintf("(%s(+A(Int, Int) + B(Int) + C))", parameter);
  let use = x =>
    Printf.sprintf(
      "case %s%s | A(p, q) => (p, q) | B(p) => (p, 7) | C => (0, 0) end",
      x,
      args,
    );
  let* bind =
    pick([
      (ty, use) =>
        Printf.sprintf("%slet x : %s = %s in %s", outer, ty, value, use),
      (ty, use) =>
        Printf.sprintf(
          "%slet f = fun (x : %s) -> %s in f(%s)",
          outer,
          ty,
          use,
          value,
        ),
    ]);
  /* A function is no tuple's pattern: it is applied, then matched. */
  let* x = pick(String.is_empty(args) ? ["x", "x.a"] : ["x.a"]);
  Gen.return((bind(ty, use("x")), bind("(a=" ++ ty ++ ")", use(x))));
};

/* A function that is the only entry of a labeled tuple, put where the tuple is
   expected. The tuple's type may be recursive. */
let raw_function_lift: Gen.t(string) = {
  let* (alias, ty, fun_ty, arg) =
    pick([
      ("", "(a=(Int -> Int))", "Int -> Int", "2"),
      ("type R = (a=(R -> Int)) in ", "R", "R -> Int", "x"),
      ("type R(t) = (a=(R(t) -> t)) in ", "R(Int)", "R(Int) -> Int", "x"),
      (
        "type R(s, t) = (a=(R(t, s) -> Int)) in ",
        "R(Int, (a=Int))",
        "R((a=Int), Int) -> Int",
        "(x : ?)",
      ),
      (
        "type R = (a=((R, Int) -> Int)) in ",
        "R",
        "(R, Int) -> Int",
        "(x, 2)",
      ),
    ]);
  let* f = pick(["fun y -> 1", "(fun (y, z) -> z)(_, 1)"]);
  let* body =
    pick([
      "x.a(" ++ arg ++ ")",
      "case x | (a=g) => g(" ++ arg ++ ") | _ => 0 end",
      "case x | (a=g) => 1 | _ => 0 end",
    ]);
  let* program =
    pick([
      Printf.sprintf("let x = (f : %s) in %s", ty, body),
      Printf.sprintf("let x : %s = f in %s", ty, body),
      Printf.sprintf("(fun (x : %s) -> %s)(f)", ty, body),
    ]);
  Gen.return(
    Printf.sprintf("%slet f : {%s} = %s in %s", alias, fun_ty, f, program),
  );
};

/* A function of a type variable whose parameter is a tuple of a type that may
   mention it, put at a type that says so, or through `?`, and used at a type */
let raw_poly: Gen.t(string) = {
  let* es = entries;
  let* ty = type_near(~vars=["A"], es);
  let* compatible = Gen.bool;
  let* ty' = compatible ? Gen.return(ty) : type_near(~vars=["A"], es);
  let* body = body(es);
  let value_ty =
    List.exists(es, ~f=((_, v)) => String.equal(v, "true"))
      ? "Bool" : "Int";
  let* arg =
    compatible
      ? weighted([(3, value_ty), (2, "?")])
      : weighted([(1, "?"), (2, "Int"), (2, "Bool"), (2, "(a=Int)")]);
  let f = Printf.sprintf("typfun A -> fun (x : %s) -> %s", ty, body);
  let to_poly = String.substr_replace_all(~pattern="A", ~with_="B");
  let* program =
    pick([
      Printf.sprintf("let f : poly B -> %s -> ? = %s in ", to_poly(ty'), f),
      Printf.sprintf(
        "let g : ? = %s in let f : poly B -> %s -> ? = g in ",
        f,
        to_poly(ty'),
      ),
      Printf.sprintf("let f : poly ? -> ? = %s in ", f),
    ]);
  Gen.return(Printf.sprintf("%sf@<%s>(%s)", program, arg, written(es)));
};

/* A partial application whose arguments are given in the order of the
   parameters, some with their labels, of a function whose type may be unknown.
   A `_` is only for a parameter without a label: for another one, it moves the
   arguments if the type is known, as in a call. */
let raw_partial_application: Gen.t(string) = {
  let* (l1, l2) =
    pick([("", ""), ("a=", "b="), ("a=", ""), ("_=", ""), ("", "b=")]);
  let deferral = l => pick(["_", l ++ "_"]);
  let* d1 = deferral(l1);
  let* d2 = deferral(l2);
  let arg = l => pick(["", String.is_empty(l) ? "_=" : l]);
  let* m1 = arg(l1);
  let* m2 = arg(l2);
  let* f =
    pick([
      Printf.sprintf(
        "((fun (%sp : Int, %sq : Int) -> p - q) : {(%sInt, %sInt) -> Int})",
        l1,
        l2,
        l1,
        l2,
      ),
      Printf.sprintf(
        "((fun (t : (%sInt, %sInt)) -> case t | (%sp, %sq) => p - q | _ => 0 end) : {(%sInt, %sInt) -> Int})",
        l1,
        l2,
        l1,
        l2,
        l1,
        l2,
      ),
    ]);
  let* call =
    pick([
      Printf.sprintf("f(%s, %s)(%s10, %s3)", d1, d2, m1, m2),
      Printf.sprintf("f(%s, %s3)(%s10)", d1, l2, ""),
      Printf.sprintf("(f(%s, %s) : ?)(%s10, %s3)", d1, d2, m1, m2),
    ]);
  Gen.return(Printf.sprintf("let f = %s in %s", f, call));
};

/* A builtin on tuples of any size, partially applied, to arguments that may
   have labels */
let builtin_partial_application: Gen.t(string) = {
  let arg = pick(["", "", "_=", "a=", "b="]);
  let* m1 = arg;
  let* m2 = arg;
  pick([
    Printf.sprintf("omit_all_labels(_, _)(%s1, %s2)", m1, m2),
    Printf.sprintf("omit_all_labels(_, 1, _)(%s1, %s2)", m1, m2),
    Printf.sprintf("omit_all_labels(_, 1)(%s1)", ""),
    Printf.sprintf("omit_labels(_, a)((%s1, %s2))", m1, m2),
  ]);
};

/* Two tuples of the same values' types that differ in what is written for a
   label, one of them a variable, as the branches of an if, and a use that
   tells labels apart */
let raw_branches: Gen.t(string) = {
  let entry = pick(["", "", "_=", "a="]);
  let tuple = {
    let* l1 = entry;
    let* l2 = pick(["", "", "_=", "b="]);
    Gen.return((l1, l2));
  };
  let* (l1, l2) = tuple;
  let* (m1, m2) = tuple;
  let* use =
    pick([
      "x",
      "case (x : ?) | (a=p, b=q) => p | _ => 0 end",
      "case (x : ?) | (_=p, q) => p | _ => 0 end",
      "case x | (a=p, q) => p | _ => 0 end",
      "((x : ?) : (a=Int, b=Bool)).a",
      "((x : ?) : (_=Int, Bool))",
      "((a=true) ... x).a",
    ]);
  let* branches =
    pick([
      "if true then w else o",
      "if false then o else w",
      "case 1 | 1 => w | _ => o end",
    ]);
  Gen.return(
    Printf.sprintf(
      "let w : {(%sInt, %sBool)} = (%s1, %strue) in let x = %s in %s",
      l1,
      l2,
      l1,
      l2,
      String.substr_replace_all(
        branches,
        ~pattern="o else",
        ~with_=Printf.sprintf("(%s2, %sfalse) else", m1, m2),
      )
      |> String.substr_replace_all(
           ~pattern="else o",
           ~with_=Printf.sprintf("else (%s2, %sfalse)", m1, m2),
         )
      |> String.substr_replace_all(
           ~pattern="=> o",
           ~with_=Printf.sprintf("=> (%s2, %sfalse)", m1, m2),
         ),
      use,
    ),
  );
};

/* A tuple of a type that may know less of it, taken apart by a pattern that may
   ask for other labels: by a let, a function's parameter, whose own type may
   be another, or a case without a last rule for the rest */
let raw_binding: Gen.t(string) = {
  let* es = entries_of(weighted([(1, 1), (5, 2), (2, 3)]));
  let* ty = type_near(es);
  let* ty2 = type_near(es);
  /* A label hole in a pattern, or in a type written there, is why it waits. */
  let pattern =
    Gen.map(
      String.substr_replace_all(~pattern="?=", ~with_=""),
      pattern_near(List.length(es) == 1 ? [("a=", "1")] : es),
    );
  let* p1 = pattern;
  let* p2 = pattern;
  let ty2 = String.substr_replace_all(ty2, ~pattern="?=", ~with_="");
  let* p1 = weighted([(3, p1), (1, p1 ++ " : " ++ ty2)]);
  let* outer = weighted([(3, x => x), (1, x => "(" ++ x ++ ", q)")]);
  let in_outer = outer(p1);
  let is_nested = !String.equal(in_outer, p1);
  let x = is_nested ? "(x, 1)" : "x";
  let* use =
    pick([
      Printf.sprintf("let %s = %s in p0", in_outer, x),
      Printf.sprintf(
        "let f = fun %s -> p0 in f(%s)",
        "(" ++ in_outer ++ ")",
        x,
      ),
      Printf.sprintf(
        "let f = fun (%s) -> p0 in let g : %s -> ? = f in g(x)",
        p1,
        ty,
      ),
      Printf.sprintf("case %s | %s => p0 end", x, in_outer),
      Printf.sprintf("case x | %s => p0 | %s => p0 end", p1, p2),
    ]);
  Gen.return(Printf.sprintf("let x : %s = %s in %s", ty, written(es), use));
};

let between = (src, i, j) => String.sub(src, ~pos=i, ~len=j - i);

/* The place after the parenthesis that closes the one at [i] */
let after_group = (src: string, i: int): int => {
  let rec go = (i, depth) =>
    switch (src.[i]) {
    | '(' => go(i + 1, depth + 1)
    | ')' => depth == 1 ? i + 1 : go(i + 1, depth - 1)
    | _ => go(i + 1, depth)
    };
  go(i, 0);
};

/* The definition of a type and a use of it: in a module, without a signature and
   with one. The braces are written `«` and `»`, as `{Int}` is a type that may be
   unknown; [with_braces] is for the end. */
let in_modules =
    (name: string, ~params="", ~args="", ty: string): list((string, string)) => {
  let def = Printf.sprintf("type %s%s = %s", name, params, ty);
  let use = Printf.sprintf("M%s.%s%s", name, name, args);
  [
    (Printf.sprintf("module M%s = «%s» in ", name, def), use),
    (Printf.sprintf("module M%s : «%s» = «%s» in ", name, def, def), use),
  ];
};
let with_braces = (src: string): string =>
  src
  |> String.substr_replace_all(~pattern="«", ~with_="{ ")
  |> String.substr_replace_all(~pattern="»", ~with_=" }");
let alias = Printf.sprintf("type %s = %s in ");

/* The type of a tuple, as text, as the use of a parameterized type, which may be
   a member of a module, and its definition. What is `?` in it stays in the
   definition: as an argument it would take no label. */
let family_of = (name: string, ty: string): Gen.t((string, string)) => {
  let word = w => Str.regexp("\\b" ++ w ++ "\\b");
  /* A labeled tuple in it is an argument as well. */
  let* (ty, inner) =
    switch (Str.search_forward(Str.regexp("([^(){}]*)"), ty, 1)) {
    | exception Stdlib.Not_found => Gen.return((ty, []))
    | i =>
      let j = after_group(ty, i);
      pick([
        (ty, []),
        (
          String.prefix(ty, i) ++ "e" ++ String.drop_prefix(ty, j),
          [("e", between(ty, i, j))],
        ),
      ]);
    };
  let (body, args) =
    List.fold(
      [("Int", "a"), ("Bool", "b"), ("A", "c"), ("B", "d")],
      ~init=(ty, []),
      ~f=((body, args), (arg, param)) => {
        let body' = Str.global_replace(word(arg), param, body);
        String.equal(body, body')
          ? (body, args) : (body', [(param, arg), ...args]);
      },
    );
  let args = args @ inner;
  let listed = f => String.concat(~sep=", ", List.map(args, ~f));
  if (List.is_empty(args)) {
    pick([("", "Id(" ++ ty ++ ")"), ...in_modules(name, body)]);
  } else {
    let params = "(" ++ listed(fst) ++ ")";
    let args = "(" ++ listed(snd) ++ ")";
    pick([
      (alias(name ++ params, body), name ++ args),
      (alias(name ++ params, body), "Id(" ++ name ++ args ++ ")"),
      ...in_modules(name, ~params, ~args, body),
    ]);
  };
};

/* A program, with some of its tuple types written so: those right after a `:`,
   or after the variable of a poly. */
let in_families = (raw: string): Gen.t(option(string)) => {
  let rec go = (raw, start, i) =>
    switch (Str.search_forward(Str.regexp(": (\\|poly B -> ("), raw, start)) {
    | exception Stdlib.Not_found => Gen.return(("", raw))
    | _ =>
      let from = Str.match_end() - 1;
      let til = after_group(raw, from);
      let ty = between(raw, from, til);
      let* (def, use) = family_of("F" ++ Int.to_string(i), ty);
      let raw =
        String.prefix(raw, from) ++ use ++ String.drop_prefix(raw, til);
      let* (defs, raw) = go(raw, from + String.length(use), i + 1);
      Gen.return((def ++ defs, raw));
    };
  let* (defs, changed) = go(raw, 0, 0);
  Gen.return(
    String.equal(raw, changed)
      ? None : Some("type Id(a) = a in " ++ defs ++ changed),
  );
};

/* A program and the same one with types written so */
let with_families: Gen.t((string, string)) = {
  let* raw =
    Gen.oneof([
      Gen.map(fst, raw_program),
      Gen.map(fst, raw_named_by_type),
      raw_lift,
      raw_poly,
      raw_branches,
      raw_binding,
    ]);
  let* unknowns = pick([with_unknowns, without_unknowns]);
  let raw = unknowns(raw);
  let* changed = in_families(raw);
  switch (changed) {
  | Some(src) => Gen.return((raw, with_braces(src)))
  | None =>
    /* No tuple to name. A known annotation from raw_named_by_type
       always contains one. */
    let* (typed, _) = raw_named_by_type;
    let typed = without_unknowns(typed);
    let* changed = in_families(typed);
    Gen.return((typed, with_braces(Option.value_exn(changed))));
  };
};

/* Both have marks or neither, and they give the same value, or both none. */
let same_in_families = ((src, src'): (string, string)): verdict => {
  let (map, elab) = statics(parse_exp(src));
  let (map', elab') = statics(parse_exp(src'));
  let fails = (say, say') =>
    Fails(Printf.sprintf("`%s` %s, but `%s` %s", src, say, src', say'));
  let say_marks = map => has_errors(map) ? "has marks" : "has none";
  if (parse_failed(map) || parse_failed(map')) {
    SaysNothing;
  } else if (!Bool.equal(has_errors(map), has_errors(map'))) {
    fails(say_marks(map), say_marks(map'));
  } else if (has_errors(map)) {
    SaysNothing;
  } else {
    let (v, v') = (evaluate(elab), evaluate(elab'));
    let finished = v => Option.is_some(same_value(~holes=false, v, v));
    switch (same_value(~holes=false, v, v')) {
    | Some(true) => Holds
    | None when !finished(v') => Holds
    | _ => fails("gives " ++ show(v), "gives " ++ show(v'))
    };
  };
};

/* What a builtin on a tuple's labels returns, of a tuple whose type may know
   less of it: taken apart, at a type, or as it is */
type label_operation = {
  bind: string, /* let x : ... = ... in */
  call: string,
  use: string,
};
let label_operation_of = (~grouped: bool): Gen.t(label_operation) => {
  let* n = pick([1, 2, 2, 3]);
  let* names = Gen.shuffle_list(["a=", "b=", "c="]);
  let* labels =
    Gen.flatten_list(
      List.map(List.take(names, n), ~f=l =>
        weighted([(4, l), (1, ""), (1, "_=")])
      ),
    );
  /* one of them is there to ask for, unless `k` is */
  let labels =
    List.mapi(labels, ~f=(i, l) =>
      i == 0 && !grouped ? List.hd_exn(names) : l
    );
  let* es =
    Gen.shuffle_list(
      List.mapi(labels, ~f=(i, l) => (l, i == 1 ? "true" : "1")),
    );
  /* a row to group has what it is grouped by too */
  let row = grouped ? [("k=", "\"v\""), ...es] : es;
  let* ty = type_near(row);
  let named = List.filter(es, ~f=((l, _)) => is_name(l));
  let* asked = Gen.shuffle_list(named);
  let* k =
    Gen.int_range(Int.min(1, List.length(asked)), List.length(asked));
  let asked = List.take(asked, k);
  let args =
    String.concat(
      List.map(asked, ~f=((l, _)) =>
        ", " ++ String.chop_suffix_exn(l, ~suffix="=")
      ),
    );
  let left = List.filter(es, ~f=e => !List.mem(asked, e, ~equal=Poly.equal));
  let unlabeled = List.map(~f=((_, v)) => ("_=", v));
  let* (call, returned) =
    pick(
      grouped
        ? [("case group_by_label([x], k).v | [y] => y | _ => ? end", es)]
        : [
          ("project_labels(x" ++ args ++ ")", unlabeled(asked)),
          (
            "x.(" ++ String.lstrip(args, ~drop=c => Char.equal(c, ',')) ++ ")",
            asked,
          ),
          ("omit_labels(x" ++ args ++ ")", left),
          ("omit_all_labels(x)", unlabeled(es)),
        ],
    );
  let returned =
    switch (returned) {
    | [] => [("a=", "1")]
    | [("", v)] => [("_=", v)]
    | returned => returned
    };
  let* pat =
    Gen.map(
      String.substr_replace_all(~pattern="?=", ~with_="_="),
      pattern_near(returned),
    );
  let* ty2 = type_near(returned);
  let ty2 = String.substr_replace_all(ty2, ~pattern="?=", ~with_="_=");
  /* `?` leaves the entries in the order x's type gave them */
  let ty2 =
    String.equal(ty2, unknown_type_of(returned))
    && List.count(returned, ~f=((l, _)) => is_name(l)) > 1
      ? String.strip(
          ~drop=c => Char.equal(c, '{') || Char.equal(c, '}'),
          ty2,
        )
      : ty2;
  let* use =
    pick([
      call,
      Printf.sprintf("(%s : %s)", call, ty2),
      Printf.sprintf("let %s = %s in p0", pat, call),
      Printf.sprintf("case %s | %s => p0 end", call, pat),
      Printf.sprintf("(fun (y : %s) -> y)(%s)", ty2, call),
    ]);
  Gen.return({
    bind: Printf.sprintf("let x : %s = %s in ", ty, written(row)),
    call,
    use,
  });
};
let raw_label_operation =
  Gen.bind(weighted([(4, false), (1, true)]), grouped =>
    label_operation_of(~grouped)
  );
let used = Gen.map(({ bind, use, _ }) => bind ++ use, raw_label_operation);

/* A row that group_by_label leaves is the tuple omit_labels leaves of it. */
let grouped_as_omitted = ({ bind, call, use }): verdict => {
  let omitted =
    String.substr_replace_all(
      use,
      ~pattern=call,
      ~with_="(omit_labels(x, k) : ?)",
    );
  gives_the_same(
    with_unknowns(bind ++ use),
    with_unknowns(bind ++ omitted),
  );
};

/* The type of what a builtin on labels returns leaves no label open that the
   value cannot have: only omit_labels keeps entries that may have any. */
let label_operation_type = ({ bind, call, _ }): verdict => {
  let src = with_unknowns(bind ++ call);
  let exp = parse_exp(src);
  let (map, _) = statics(exp);
  if (has_errors(map) || String.is_prefix(call, ~prefix="omit_labels")) {
    SaysNothing;
  } else {
    switch (synthesized_type(~normalize=true, map, exp)) {
    | None => Alcotest.failf("no type for `%s`", src)
    | Some(ty) =>
      switch (Typ.tuple_type(ty)) {
      | Entries(tys) =>
        List.exists(tys, ~f=Typ.is_open_entry)
          ? Fails(
              Printf.sprintf(
                "`%s` has type %s, which leaves a label open",
                src,
                Typ.pretty_print(ty),
              ),
            )
          : Holds
      | MayBeTuple => SaysNothing
      | NoTuple => Fails(Printf.sprintf("`%s` has no tuple type", src))
      }
    };
  };
};

/* A program after those of the declarations that it needs, each with what the
   program has in it if it does: to check them all takes longer than the program. */
let declaring =
    (declarations: list((string, string)), program: string): string =>
  String.concat(
    List.filter_map(declarations, ~f=((name, declaration)) =>
      String.is_substring(program, ~substring=name)
        ? Some(declaration) : None
    ),
  )
  ++ program;

/* A value cast from type to type, of which some are recursive, and what is taken
   out of it */
let cast_chain: Gen.t(string) = {
  let ty =
    pick([
      "?",
      "R",
      "S",
      "W",
      "F(?)",
      "F(Bool)",
      "F(Int)",
      "F((a=Int))",
      "G(Bool, ?)",
      "G(?, Int)",
      "(a=?)",
      "(a=(Bool, ?))",
      "(a=(Int, ?))",
      "(a=(?, R))",
      "(a=(Int, W))",
      "(a=(?, (a=(Bool, ?))))",
    ]);
  /* What the law is most about, which a chain of any types seldom has: a value,
     then a recursive type that takes it whatever its entries are, then a tuple
     type that is wrong of one of them. */
  let through_recursive = {
    let* (v, wrong) =
      pick([
        ("(a=(1, ?))", "(a=(Bool, ?))"),
        ("(a=(true, ?))", "(a=(Int, ?))"),
        ("(a=(1, (a=(true, ?))))", "(a=(Bool, ?))"),
        ("(a=(1, (a=(true, ?))))", "(a=(?, (a=(Int, ?))))"),
        ("(a=(true, (a=(1, ?))))", "(a=(?, (a=(Bool, ?))))"),
      ]);
    let* recursive = pick(["R", "F(?)", "G(?, ?)"]);
    Gen.return((v, "?", [recursive, wrong]));
  };
  let through_any = {
    let* v =
      pick([
        "1",
        "true",
        "(1, ?)",
        "(a=1)",
        "(a=(1, ?))",
        "(a=(true, ?))",
        "(b=(1, ?))",
        "(a=(1, (a=(true, ?))))",
        "(a=(true, (a=(1, ?))))",
      ]);
    let* first = ty;
    let* types = Gen.list_size(Gen.int_range(1, 3), ty);
    Gen.return((v, first, types));
  };
  let* (v, first, types) =
    Gen.oneof_weighted([(2, through_recursive), (1, through_any)]);
  /* a call is no value yet when it is cast */
  let* start =
    pick([
      Printf.sprintf("(%s : %s)", v, first),
      Printf.sprintf("((%s : ?) : %s)", v, first),
      Printf.sprintf("(f(0) : %s)", first),
      Printf.sprintf("(w : %s)", first),
    ]);
  let* casts =
    Gen.flatten_list(
      List.map(types, ~f=ty =>
        Gen.pair(Gen.return(ty), pick([" : ?) : ", " : "]))
      ),
    );
  let e =
    List.fold(casts, ~init=start, ~f=(e, (ty, between)) =>
      (String.is_substring(between, ~substring="?") ? "((" : "(")
      ++ e
      ++ between
      ++ ty
      ++ ")"
    );
  let* use =
    pick([
      e,
      e ++ ".a",
      Printf.sprintf("let (b, _) = %s.a in b", e),
      Printf.sprintf("let (_, r) = %s.a in r", e),
      Printf.sprintf("let (_, r) = %s.a in let (b, _) = r.a in b", e),
      Printf.sprintf("case %s | (a=(b, _)) => b end", e),
    ]);
  Gen.return(
    declaring(
      [
        ("R", "type R = (a=(?, R)) in "),
        ("S", "type S = (a=(Bool, S)) in "),
        ("W", "type W = (a=(Int, W)) in "),
        ("F(", "type F(t) = (a=(t, F(t))) in "),
        ("G(", "type G(s, t) = (a=(s, G(t, s))) in "),
        ("(w ", Printf.sprintf("let w : ? = %s in ", v)),
        ("f(0)", Printf.sprintf("let f = fun (_ : Int) -> (%s : ?) in ", v)),
      ],
      use,
    ),
  );
};

/* Whether a part of a result is a value of another type than it says: one with
   a cast on it is not, as that shows. */
let rec is_of_another_type = (v: Exp.t, ty: Typ.t): bool =>
  switch (Exp.strip_wrappers(v).term, Typ.term_of(Typ.head(Ctx.empty, ty))) {
  | (_, Parens(ty)) => is_of_another_type(v, ty)
  | (Atom(_), Atom(_)) => !has_type(v, ty)
  | (Atom(_), Prod(_))
  | (Tuple(_), Atom(_)) => true
  | (Tuple(es), Prod(tys)) =>
    List.length(es) != List.length(tys)
    || List.exists2_exn(es, tys, ~f=(e, ty) =>
         is_of_another_type(TupleEntry.value(e), TupleEntry.value(ty))
       )
  /* no value, or nothing is known of it */
  | _ => false
  };

let cast_keeps_type = (src: string): verdict => {
  let exp = parse_exp(src);
  let (map, elab) = statics(exp);
  switch (synthesized_type(~normalize=true, map, exp)) {
  | Some(ty) when !has_errors(map) =>
    let v = evaluate(elab);
    is_of_another_type(v, ty)
      ? Fails(
          Printf.sprintf(
            "`%s` has type %s and gives %s",
            src,
            Typ.pretty_print(ty),
            show(v),
          ),
        )
      : Holds;
  | _ => SaysNothing
  };
};

/* A function applied to some of its arguments and then to the rest, and to all
   of them at once */
type two_ways = {
  in_part: string,
  at_once: string,
  /* In part, where nothing is known of the partial application's type */
  through_unknown: string,
  /* The partial application applied to a rest with any labels, there and by a
     name for it */
  directly: string,
  by_name: string,
  /* In part where the rest is expected without labels, if it has none */
  without_labels: option(string),
};
let two_ways: Gen.t(two_ways) = {
  let* n = pick([1, 2, 2, 2, 3, 3, 4]);
  let some_labels = (~stray) => {
    let* names = Gen.shuffle_list(["a=", "b=", "c=", "d="]);
    Gen.flatten_list(
      List.map(List.take(names, n), ~f=l =>
        weighted([(5, l), (2, ""), (stray, "_=")])
      ),
    );
  };
  let* params = some_labels(~stray=0);
  let* tys =
    Gen.list_size(Gen.return(n), weighted([(3, "Int"), (1, "?")]));
  let entries = (sep, xs) =>
    written(
      List.map2_exn(params, List.zip_exn(xs, tys), ~f=(l, (x, ty)) =>
        (l, x ++ sep ++ ty)
      ),
    );
  let names = List.init(n, ~f=i => "p" ++ Int.to_string(i));
  let ty = entries("", List.map(names, ~f=_ => ""));
  let* f =
    pick([
      Printf.sprintf(
        "fun %s -> (%s, 0)",
        entries(" : ", names),
        String.concat(~sep=", ", names),
      ),
      Printf.sprintf("fun (t : %s) -> t", ty),
      Printf.sprintf("(type S = + C%s in C)", ty),
    ]);
  /* The arguments: mostly those of the parameters, in some order */
  let* order =
    weighted([(1, true), (1, false)])
    |> Gen.bind(_, in_order =>
         in_order
           ? Gen.return(List.init(n, ~f=Fn.id))
           : Gen.shuffle_list(List.init(n, ~f=Fn.id))
       );
  let* strays = some_labels(~stray=2);
  let* labels =
    Gen.flatten_list(
      List.map2_exn(order, strays, ~f=(i, stray) =>
        weighted([(6, List.nth_exn(params, i)), (2, ""), (1, stray)])
      ),
    );
  let* values =
    Gen.flatten_list(
      List.init(n, ~f=i =>
        weighted([(12, Int.to_string(i + 1)), (1, "true")])
      ),
    );
  /* A label that comes twice is an error of its own. Another one than the only
     parameter's goes into it with its value at once, and is refused by the
     partial application. */
  let is_out_of_place = (i, l) =>
    is_name(l)
    && List.mem(List.take(labels, i), l, ~equal=String.equal)
    || n == 1
    && !List.mem(params, l, ~equal=String.equal);
  let labels =
    List.mapi(labels, ~f=(i, l) => is_out_of_place(i, l) ? "" : l);
  let args = List.zip_exn(labels, values);
  let* deferred = Gen.list_size(Gen.return(n), Gen.bool);
  let deferred =
    List.exists(deferred, ~f=Fn.id)
      ? deferred : List.map(deferred, ~f=_ => true);
  let is_only = List.count(deferred, ~f=Fn.id) == 1;
  let* is_known = Gen.bool;
  let* args =
    Gen.flatten_list(
      List.map2_exn(args, deferred, ~f=((l, v), deferred) =>
        weighted([(3, (l, v)), (deferred ? 1 : 0, ("", v))])
      ),
    );
  let labels = List.map(args, ~f=fst);
  /* The parameter's name each argument goes to: a name goes to its own, and the
     others, in order, to those that are left. */
  let places = {
    let free =
      List.filter(params, ~f=l =>
        !(is_name(l) && List.mem(labels, l, ~equal=String.equal))
      );
    List.folding_map(labels, ~init=free, ~f=(free, l) =>
      is_name(l) ? (free, l) : (List.drop(free, 1), List.hd_exn(free))
    );
  };
  /* A `_` and a label that no parameter has may go elsewhere. */
  let is_placed =
    is_known
    && List.for_all(labels, ~f=l =>
         String.is_empty(l)
         || is_name(l)
         && List.mem(params, l, ~equal=String.equal)
       );
  /* A deferral's label may be written in the rest too, or only there if it is its
     parameter's. But a single one without a name is a value by itself, unless it
     is the only argument. */
  let* split =
    Gen.flatten_list(
      List.map3_exn(args, deferred, places, ~f=((l, v), deferred, place) =>
        if (!deferred) {
          Gen.return(((l, v), None));
        } else {
          let is_bare = is_only && n > 1;
          let* l' =
            weighted([
              (n == 1 && String.equal(l, "_=") ? 0 : 3, ""),
              (is_bare && !is_name(l) ? 0 : 2, l),
              (
                String.is_empty(l) && is_placed && is_name(place) ? 3 : 0,
                place,
              ),
              (
                String.is_empty(l)
                && is_placed
                && String.is_empty(place)
                && !is_only
                  ? 1 : 0,
                "_=",
              ),
            ]);
          Gen.return(((l, "_"), Some((l', v))));
        }
      ),
    );
  let (first, rest) = List.unzip(split);
  let args =
    List.map(split, ~f=(((l, v), rest)) =>
      switch (rest) {
      | None => (l, v)
      | Some(("", v)) => (l, v)
      | Some(arg) => arg
      }
    );
  let rest = List.filter_opt(rest);
  /* The rest with any labels, in any order */
  let* any_rest =
    Gen.flatten_list(
      List.map(rest, ~f=((l, v)) =>
        Gen.map(
          l => (l, v),
          weighted(
            [(3, l), (2, ""), (1, "_=")]
            @ List.map(params, ~f=l => (1, l)),
          ),
        )
      ),
    );
  let* any_rest = Gen.shuffle_list(any_rest);
  let given = args =>
    switch (args) {
    | [("", v)] => "(" ++ v ++ ")"
    | args => written(args)
    };
  let bind = Printf.sprintf("let f%s = %s in ", is_known ? "" : " : ?", f);
  let is_labeled = ((l, _)) => !String.is_empty(l);
  let* through_unknown =
    pick([
      Printf.sprintf("let g : ? = f%s in g%s"),
      Printf.sprintf("let g : ? = f%s in let v : ? = %s in g(v)"),
      (f, x) => Printf.sprintf("(fun h -> h%s)(f%s)", x, f),
    ]);
  Gen.return({
    without_labels:
      Option.some_if(
        !List.exists(rest, ~f=is_labeled),
        Printf.sprintf(
          "%slet g : %s -> ? = f%s in g%s",
          bind,
          given(List.map(rest, ~f=((_, v)) => ("", type_of_value(v)))),
          given(first),
          given(rest),
        ),
      ),
    in_part: bind ++ "f" ++ given(first) ++ given(rest),
    through_unknown:
      Printf.sprintf(
        "%s%s",
        bind,
        through_unknown(given(first), given(rest)),
      ),
    directly: bind ++ "f" ++ given(first) ++ given(any_rest),
    by_name:
      Printf.sprintf(
        "%slet g = f%s in g%s",
        bind,
        given(first),
        given(any_rest),
      ),
    at_once: bind ++ "f" ++ given(args),
  });
};

/* Both have an error or neither, the same type, and, without one, the same
   finished value, if any. */
let same_program = (src: string, src': string): verdict => {
  let look = src => {
    let exp = parse_exp(src);
    let (map, elab) = statics(exp);
    let v = evaluate(elab);
    (
      errors(map),
      synthesized_type(~normalize=true, map, exp),
      Option.is_some(same_value(~holes=false, v, v)) ? Some(v) : None,
      v,
    );
  };
  let (marks, ty, v, d) = look(src);
  let (marks', ty', v', d') = look(src');
  let errs = !List.is_empty(marks);
  let errs' = !List.is_empty(marks');
  let fails = why =>
    Fails(
      Printf.sprintf(
        "%s:\n  `%s` gives %s : %s\n  `%s` gives %s : %s",
        why,
        src,
        show(d),
        Option.value_map(ty, ~default="-", ~f=Typ.pretty_print),
        src',
        show(d'),
        Option.value_map(ty', ~default="-", ~f=Typ.pretty_print),
      ),
    );
  if (!Bool.equal(errs, errs')) {
    fails(errs ? "Only the first has errors" : "Only the second has errors");
  } else if (!Option.equal(Typ.equal, ty, ty')) {
    fails("The types differ");
  } else if (errs) {
    Holds;
  } else {
    switch (v, v') {
    | (None, None) => Holds
    | (Some(v), Some(v')) =>
      switch (same_value(~holes=false, v, v')) {
      | Some(true) => Holds
      | Some(false)
      | None => fails("The values differ")
      }
    | (Some(_), None) => fails("Only the first gives a value")
    | (None, Some(_)) => fails("Only the second gives a value")
    };
  };
};

/* A program with its repeated labels written `@y=` */
let with_repeated = String.substr_replace_all(~pattern="@", ~with_="");
let without_repeated = String.substr_replace_all(~pattern="@y=", ~with_="");
let without_y = String.substr_replace_all(~pattern="y=", ~with_="");

/* Each node's info once: the map has a node by each of its ids. */
let primary_infos = (map: Statics.Map.t): list(Info.t) =>
  Id.Map.fold(map, ~init=[], ~f=(~key as id, ~data as info, infos) =>
    Id.equal(id, Info.id_of(info)) ? [info, ...infos] : infos
  );

/* The ids of the tuples, tuple patterns, tuple types and arguments of partial
   applications of a program, in the order they are written, and whether each
   repeats a label */
let tuples_written = (e: Exp.t): list((Id.t, bool)) => {
  let found = ref([]);
  let find = (id, entries) =>
    found :=
      [
        (
          id,
          List.exists(entries, ~f=TupleEntry.has_repeated_label(entries)),
        ),
        ...found^,
      ];
  ignore(
    Exp.map_term(
      ~f_exp=
        (continue, e: Exp.t) => {
          switch (e.term) {
          | Tuple(entries)
          | DeferredAp(_, entries) => find(Exp.rep_id(e), entries)
          /* only what has entries is looked for */
          | _ => ()
          };
          continue(e);
        },
      ~f_pat=
        (continue, p: Pat.t) => {
          switch (p.term) {
          | Tuple(entries) => find(Pat.rep_id(p), entries)
          /* only what has entries is looked for */
          | _ => ()
          };
          continue(p);
        },
      ~f_typ=
        (continue, t: Typ.t) => {
          switch (t.term) {
          | Prod(entries) => find(Typ.rep_id(t), entries)
          /* only what has entries is looked for */
          | _ => ()
          };
          continue(t);
        },
      e,
    ),
  );
  List.rev(found^);
};

/* The errors that are not on a label, each as its node's sort and its message.
   A message shows a type as it is written, so no `y=`, the label that is
   repeated, is kept in it. Left out is that one of the tuples `repeating` a
   label does not fit a tuple type: there may be no such error, as that on the
   label says enough. */
let errors_beside_labels =
    (~repeating: list(Id.t), map: Statics.Map.t): list(string) => {
  let is_tuple = (info, ty) =>
    switch (Typ.tuple_type(MatchedTyp.head(Info.ctx_of(info), ty))) {
    | Entries(_) => true
    | MayBeTuple
    | NoTuple => false
    };
  let is_beside_labels = info =>
    fun
    | Mark.ExpectationMismatch({ ana, syn, _ }) =>
      !(
        List.mem(repeating, Info.id_of(info), ~equal=Id.equal)
        && is_tuple(info, ana)
        && is_tuple(info, syn)
      )
    /* Every other error is meant, also one of a kind that is still to come: a
       repeated label must bring no error but those left out here. */
    | _ => true;
  primary_infos(map)
  |> List.concat_map(~f=(info: Info.t) =>
       switch (Info.sort_of(info)) {
       | Label => []
       | sort =>
         Info.marks_of(info)
         |> List.filter(~f=is_beside_labels(info))
         |> List.map(~f=mark =>
              Sort.show(sort)
              ++ ": "
              ++ without_y(
                   Haz3lcore.ErrorPrint.string_of_marks(info, [mark]),
                 )
            )
       }
     )
  |> List.sort(~compare=String.compare);
};

/* What the cursor inspector says of the labels that each tuple is given */
let label_inferences = (map: Statics.Map.t): list(string) => {
  let of_: 'a. option(Info.label_inference('a)) => list(string) =
    fun
    | Some(MultiLabelInference({ reordered, introduced_labels, _ })) => [
        Printf.sprintf(
          "adds (%s)%s",
          String.concat(~sep=", ", introduced_labels),
          reordered ? " and reorders" : "",
        ),
      ]
    | Some(SingletonLabelInference(_))
    | None => [];
  primary_infos(map)
  |> List.concat_map(~f=(info: Info.t) =>
       switch (info) {
       | InfoExp({ label_inference, _ }) => of_(label_inference)
       | InfoPat({ label_inference, _ }) => of_(label_inference)
       | InfoTyp(_)
       | InfoTPat(_)
       | InfoMod(_)
       | InfoSig(_)
       | InfoHyp(_)
       | InfoMPat(_)
       | InfoLabel(_)
       | InfoDrv(_)
       | Secondary(_) => []
       }
     )
  |> List.sort(~compare=String.compare);
};

/* An entry of each tuple of a program that has a label: its name, what it
   labels, and the messages of its marks */
type labeled_entry = {
  name: string,
  labels: string,
  marks: list(string),
};
let bound_name = (p: Pat.t): string =>
  switch (p.term) {
  | Var(name) => name
  /* A tuple pattern that is put into one of a single label, whose label no one
     wrote */
  | _ => "(...)"
  };
let labeled_tuples = (map: Statics.Map.t): list(list(labeled_entry)) => {
  let entries = (~print, es) =>
    List.filter_map(es, ~f=entry =>
      switch (entry) {
      | Grammar.Labeled(_, l, value) =>
        let info = Statics.Map.lookup(Label.rep_id(l), map);
        Some({
          name: Option.value(Label.name(l), ~default="?"),
          labels: print(value),
          marks:
            Option.value_map(info, ~default=[], ~f=info =>
              List.map(Info.marks_of(info), ~f=mark =>
                Haz3lcore.ErrorPrint.string_of_marks(info, [mark])
              )
            ),
        });
      | Unlabeled(_) => None
      }
    );
  Id.Map.fold(map, ~init=[], ~f=(~key as id, ~data as info: Info.t, found) =>
    if (!Id.equal(id, Info.id_of(info))) {
      found;
    } else {
      switch (info) {
      | InfoExp({
          user_term: { term: Tuple(es) | DeferredAp(_, es), _ },
          _,
        }) => [
          entries(~print=show, es),
          ...found,
        ]
      | InfoPat({ user_term: { term: Tuple(ps), _ }, _ }) => [
          entries(~print=bound_name, ps),
          ...found,
        ]
      | InfoTyp({ user_term: { term: Prod(ts), _ }, _ }) => [
          entries(~print=Typ.pretty_print, ts),
          ...found,
        ]
      | InfoExp(_)
      | InfoPat(_)
      | InfoTyp(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoHyp(_)
      | InfoMPat(_)
      | InfoLabel(_)
      | InfoDrv(_)
      | Secondary(_) => found
      };
    }
  );
};
let show_entry = ({ name, labels, marks }): string =>
  Printf.sprintf(
    "%s=%s [%s]",
    name,
    labels,
    String.concat(~sep="; ", marks),
  );
let show_tuples = (tuples): string =>
  List.map(tuples, ~f=entries =>
    List.map(entries, ~f=show_entry)
    |> List.sort(~compare=String.compare)
    |> String.concat(~sep=", ")
  )
  |> List.sort(~compare=String.compare)
  |> String.concat(~sep="\n  ");

let is_repeated_in = (entries: list(labeled_entry), { name, _ }): bool =>
  List.count(entries, ~f=e => String.equal(e.name, name)) > 1;

/* The errors on labels that their tuple has once */
let errors_on_other_labels = (map: Statics.Map.t): list(string) =>
  labeled_tuples(map)
  |> List.concat_map(~f=entries =>
       List.filter(entries, ~f=entry => !is_repeated_in(entries, entry))
     )
  |> List.concat_map(~f=({ name, marks, _ }) =>
       List.map(marks, ~f=mark => name ++ ": " ++ mark)
     )
  |> List.sort(~compare=String.compare);

/* A repeated label tells its entries apart no better than no label: with the
   repeated labels taken away a program has the same type and errors, the same
   labels are said to be added, and it has the same elaboration, so it gives the
   same. What it gives has its type, if it has no errors without them. */
let repeated_say_nothing = (marked: string): verdict => {
  let (src, src') = (with_repeated(marked), without_repeated(marked));
  let (exp, exp') = (parse_exp(src), parse_exp(src'));
  /* The two have the same tuples. */
  let (repeating, repeating') =
    List.zip_exn(tuples_written(exp), tuples_written(exp'))
    |> List.filter_map(~f=(((id, repeats), (id', _))) =>
         repeats ? Some((id, id')) : None
       )
    |> List.unzip;
  if (List.is_empty(repeating)) {
    fail("no repeated label in " ++ src);
  };
  let look = (exp, ~repeating) => {
    let (map, elab) = statics(exp);
    (
      Option.value_map(
        synthesized_type(~normalize=true, map, exp),
        ~default="no type",
        ~f=Typ.pretty_print,
      ),
      errors_beside_labels(~repeating, map) @ errors_on_other_labels(map),
      label_inferences(map),
      elab,
    );
  };
  let (ty, errs, inferred, elab) = look(exp, ~repeating);
  let (ty', errs', inferred', elab') = look(exp', ~repeating=repeating');
  let differ = (what, it, it') =>
    Fails(
      Printf.sprintf(
        "%s differ:\n  `%s`: %s\n  `%s`: %s",
        what,
        src,
        it,
        src',
        it',
      ),
    );
  if (!String.equal(ty, ty')) {
    differ("Types", ty, ty');
  } else if (!List.equal(String.equal, errs, errs')) {
    differ(
      "Errors",
      String.concat(~sep="; ", errs),
      String.concat(~sep="; ", errs'),
    );
  } else if (!List.equal(String.equal, inferred, inferred')) {
    differ(
      "Inferred labels",
      String.concat(~sep="; ", inferred),
      String.concat(~sep="; ", inferred'),
    );
  } else if (!String.equal(show(elab), show(elab'))) {
    differ("Results", show(evaluate(elab)), show(evaluate(elab')));
  } else {
    let v = evaluate(elab);
    switch (same_value(~holes=false, v, v)) {
    | None => SaysNothing
    | Some(_) =>
      switch (soundness(~stops=true, src')) {
      | Fails(_) as fails => fails
      | Holds
      | SaysNothing => Holds
      }
    };
  };
};

/* The labels of a tuple of n entries, none of them twice */
let labels_once = (~plain=true, n: int): Gen.t(list(string)) =>
  Gen.map(
    List.take(_, n),
    Gen.shuffle_list((plain ? ["", "", "", ""] : []) @ ["x=", "y=", "z="]),
  );

/* A let asks for a label left open by the type of its value, either
   at top level or inside a nested tuple. The value may have that label
   in the same place, elsewhere or nowhere. */
let open_let = {
  let* n = Gen.int_range(2, 4);
  let* labels = labels_once(n);
  let value =
    written(List.mapi(labels, ~f=(i, l) => (l, Int.to_string(i))));
  let* ty = pick(["?", written(List.init(n, ~f=_ => ("", "?")))]);
  let* name = pick(["x=", "y=", "z="]);
  let* ps =
    Gen.shuffle_list([
      (name, "v : Int"),
      ...List.init(n - 1, ~f=_ => ("", "_")),
    ]);
  let* nested = Gen.bool;
  if (nested) {
    let* outer_label = pick(["", "a="]);
    Gen.return(
      Printf.sprintf(
        "let t : (%s%s, b=Int) = (%s%s, b=9) in let (%s%s, b=_) = t in v",
        outer_label,
        ty,
        outer_label,
        value,
        outer_label,
        written(ps),
      ),
    );
  } else {
    Gen.return(
      Printf.sprintf(
        "let t : %s = %s in let %s = t in v",
        ty,
        value,
        written(ps),
      ),
    );
  };
};

/* And with y repeated, written `@y=`. x twice would be a repeated label too, and
   not written as one. */
let labels_repeated = (n: int): Gen.t(list(string)) => {
  let* beside =
    Gen.list_size(
      Gen.return(n - 2),
      weighted([(3, "x="), (2, ""), (1, "@y=")]),
    );
  let beside =
    List.mapi(beside, ~f=(i, l) =>
      i > 0 && String.equal(l, "x=") ? "z=" : l
    );
  Gen.shuffle_list(["@y=", "@y=", ...beside]);
};

/* Each entry with a label that its tuple has more than once has exactly one
   mark. */
let repeated_have_one_mark = (src: string): verdict => {
  let wrong = entries =>
    List.exists(entries, ~f=entry =>
      is_repeated_in(entries, entry) && List.length(entry.marks) != 1
    );
  let (map, _) = statics(parse_exp(src));
  switch (List.filter(labeled_tuples(map), ~f=wrong)) {
  | [] => Holds
  | tuples => Fails(Printf.sprintf("`%s`:\n  %s", src, show_tuples(tuples)))
  };
};

/* An entry's label has the same marks wherever the entry stands in its tuple:
   the programs differ only in the order of one tuple's entries. */
let marks_go_with_entries = ((src, reordered): (string, string)): verdict => {
  /* A message lists the expected labels in the order of the type they are of. */
  let in_any_order = message =>
    String.split_on_chars(message, ~on=[' ', ','])
    |> List.sort(~compare=String.compare)
    |> String.concat(~sep=" ");
  let marks = src =>
    labeled_tuples(fst(statics(parse_exp(src))))
    |> List.map(
         ~f=
           List.map(~f=entry =>
             {
               ...entry,
               marks: List.map(entry.marks, ~f=in_any_order),
             }
           ),
       )
    |> show_tuples;
  String.equal(marks(src), marks(reordered))
    ? Holds
    : Fails(
        Printf.sprintf(
          "`%s`:\n  %s\n`%s`:\n  %s",
          src,
          marks(src),
          reordered,
          marks(reordered),
        ),
      );
};

let marks_of_repeated = ((src, reordered)): verdict =>
  switch (repeated_have_one_mark(src), repeated_have_one_mark(reordered)) {
  | (Fails(_) as fails, _)
  | (_, Fails(_) as fails) => fails
  | (Holds | SaysNothing, Holds | SaysNothing) =>
    marks_go_with_entries((src, reordered))
  };

/* A program with a repeated label on a tuple, a tuple pattern, a tuple type or
   the arguments of a partial application, and the same with these entries in
   another order. No two of them are alike beside their labels. The type
   expected there, if any, may have these labels, others or none. The entries of a
   type are not put in order, so there it is in the other order too. */
let program_reordered: Gen.t((string, string)) = {
  let* n = weighted([(3, 3), (1, 4)]);
  let* repeated = labels_repeated(n);
  let* expected = {
    let* labels = Gen.oneof([labels_once(n), Gen.return(repeated)]);
    let* parts = Gen.list_size(Gen.return(n), pick(["Int", "?"]));
    pick([None, Some(List.zip_exn(labels, parts))]);
  };
  let* order = Gen.shuffle_list(List.init(n, ~f=Fn.id));
  let in_order = entries => List.map(order, ~f=List.nth_exn(entries));
  let tuple = entries => with_repeated(written(entries));
  let of_type =
    Option.value_map(~default="", ~f=entries => " : " ++ tuple(entries));
  let of_expected = of_type(expected);
  let names = ["a", "b", "c", "d"];
  let ints = ["1", "2", "3", "4"];
  /* The entries' parts, and the program with them as they are or reordered */
  let entries_in = (parts, program) => {
    let entries = List.zip_exn(repeated, List.take(parts, n));
    (program(tuple(entries)), program(tuple(in_order(entries))));
  };
  let of_types = (expected, entries) =>
    Printf.sprintf(
      "let v%s = (? : %s) in 0",
      of_type(expected),
      tuple(entries),
    );
  let types =
    List.zip_exn(
      repeated,
      List.take(["Int", "Bool", "String", "Float"], n),
    );
  pick([
    entries_in(ints, entries => entries ++ of_expected),
    entries_in(names, entries =>
      Printf.sprintf("fun %s%s -> 0", entries, of_expected)
    ),
    entries_in(names, entries =>
      Printf.sprintf("let %s%s = ? in 0", entries, of_expected)
    ),
    entries_in(names, entries =>
      Printf.sprintf("(fix %s -> ?)%s", entries, of_expected)
    ),
    entries_in(names, entries =>
      Printf.sprintf("case ?%s | %s => 0 end", of_expected, entries)
    ),
    (
      of_types(expected, types),
      of_types(Option.map(expected, ~f=in_order), in_order(types)),
    ),
    entries_in(["_", ...ints], entries =>
      Printf.sprintf(
        "let f : %s -> Int = ? in f%s",
        Option.value_map(expected, ~default="?", ~f=tuple),
        entries,
      )
    ),
  ]);
};

/* A program with a repeated label on a tuple, the pattern of a let or a case, the
   binder of a fix or a recursive let, the arguments of a partial application, or
   a tuple type: in an annotation, by a name, from a type function, of a
   constructor's argument or of a signature's member. Beside it there may be other
   labels, and types that lack them. */
let program_with_repeated: Gen.t(string) = {
  let* n = weighted([(3, 3), (1, 4)]);
  let tuple = (labels, parts) => written(List.zip_exn(labels, parts));
  let* repeated = labels_repeated(n);
  let names = List.take(["a", "b", "c", "d"], n);
  /* The binder, some of whose names may have a type of their own */
  let binder_of = known =>
    Gen.map(
      types => tuple(repeated, List.map2_exn(names, types, ~f=(++))),
      Gen.list_size(
        Gen.return(n),
        weighted([
          (8, ""),
          (1, " : " ++ known),
          (1, " : ?"),
          (1, " : Bool"),
        ]),
      ),
    );
  let* binder = binder_of("Int");
  let* binder_of_functions = binder_of("(Int -> Int)");
  /* Which name is bound to which entry shows in the results. */
  let ints = List.init(n, ~f=i => Int.to_string(i + 1));
  /* Each calls one of the names with less, so all of them end. */
  let* functions =
    Gen.flatten_list(
      List.init(n, ~f=i =>
        Gen.map(
          name =>
            Printf.sprintf(
              "fun n -> if n < 1 then %d else %s(n - 1) * 10 + %d",
              i + 1,
              name,
              i + 1,
            ),
          pick(names),
        )
      ),
    );
  let calls = written(List.map(names, ~f=name => ("", name ++ "(2)")));
  let results = written(List.map(names, ~f=name => ("", name)));
  let* labels = Gen.oneof([labels_once(n), Gen.return(repeated)]);
  let* repeated_type = labels_repeated(n);
  let type_of = known => {
    let* labels = Gen.oneof([labels_once(n), Gen.return(repeated_type)]);
    let* parts =
      Gen.list_size(
        Gen.return(n),
        weighted([(2, known), (2, "?"), (1, "Bool")]),
      );
    Gen.return(tuple(labels, parts));
  };
  let typed = known => {
    let* ty = type_of(known);
    /* The type may have the whole tuple under a label. */
    pick(["", "", " : " ++ ty, " : " ++ ty, " : (w=" ++ ty ++ ")"]);
  };
  let* of_ints = typed("Int");
  let* of_functions = typed("(Int -> Int)");
  let* parameters = type_of("Int");
  /* The argument that is given last */
  let* left_out = Gen.int_bound(n - 1);
  let first = List.mapi(ints, ~f=(i, v) => i == left_out ? "_" : v);
  let value = tuple(labels, ints);
  let* ty = type_of("Int");
  /* Types that become `?` only once the name is looked up or given */
  let* of_alias = type_of("U");
  let* of_parameter = type_of("t");
  let* by_name =
    pick([
      Printf.sprintf(
        "type U = ? in type T = %s in let v : T = %s",
        of_alias,
        value,
      ),
      Printf.sprintf(
        "type T(t) = %s in let v : T(?) = %s",
        of_parameter,
        value,
      ),
      Printf.sprintf("type T = %s in let v : T = %s", ty, value),
      Printf.sprintf("type T(t) = %s in let v : T(Int) = %s", ty, value),
      Printf.sprintf(
        "type T(t) = (t, %s) in let (_, v) : T(Int) = (0, %s)",
        ty,
        value,
      ),
    ]);
  /* The type and the value can each draw distinct labels. Only choose
     programs that repeat one. Include binders that fit the value so we
     also compare finished results when annotations often disagree. */
  let matching = tuple(repeated, names);
  let args = tuple(repeated, ints);
  [
    Printf.sprintf("let %s = %s in %s", matching, args, results),
    Printf.sprintf("let f = fun %s -> %s in f%s", matching, results, args),
    Printf.sprintf("%s in v", by_name),
    Printf.sprintf("%s in v.y", by_name),
    Printf.sprintf("type T = %s in (? : T..y)", ty),
    Printf.sprintf(
      "type T = + C%s in case C%s | C%s => %s end",
      ty,
      value,
      binder,
      results,
    ),
    Printf.sprintf(
      "let m : { let v : %s } = { let v = %s } in m.v",
      ty,
      value,
    ),
    Printf.sprintf("%s%s", args, of_ints),
    Printf.sprintf("let v%s = %s in v", of_ints, args),
    Printf.sprintf("let %s%s = %s in %s", binder, of_ints, value, results),
    Printf.sprintf(
      "case %s%s | %s => %s end",
      value,
      of_ints,
      binder,
      results,
    ),
    Printf.sprintf("(fix %s -> %s)%s", binder, value, of_ints),
    Printf.sprintf(
      "case (fix %s -> %s)%s | %s => %s end",
      binder_of_functions,
      tuple(labels, functions),
      of_functions,
      written(List.map(names, ~f=name => ("", name))),
      calls,
    ),
    Printf.sprintf(
      "let %s%s = %s in %s",
      binder_of_functions,
      of_functions,
      tuple(labels, functions),
      calls,
    ),
    Printf.sprintf(
      "let f : %s -> ? = fun %s -> %s in f%s(%d)",
      parameters,
      results,
      results,
      tuple(repeated, first),
      left_out + 1,
    ),
  ]
  |> List.filter(~f=String.is_substring(~substring="@y="))
  |> pick;
};

/* Where nothing is known of the partial application's type, it gives the same, or
   shows why not. */
let same_through_unknown = ({ in_part, through_unknown, _ }): verdict =>
  switch (result(in_part), result(through_unknown)) {
  | (None, _)
  | (_, None) => SaysNothing
  | (Some(v), Some(v')) =>
    switch (same_value(~holes=false, v', v)) {
    | Some(true) => Holds
    | None
        when shows_why(v') || Option.is_none(same_value(~holes=false, v, v)) =>
      Holds
    | Some(false)
    | None =>
      Fails(
        Printf.sprintf(
          "`%s` gives %s, but `%s` gives %s",
          in_part,
          show(v),
          through_unknown,
          show(v'),
        ),
      )
    }
  };

/* The type that is expected of a partial application decides whether the program
   is accepted, but not what it gives. */
let same_without_labels = ({ in_part, without_labels, _ }): verdict =>
  switch (without_labels) {
  | None => SaysNothing
  | Some(src) =>
    switch (result(in_part), result(src)) {
    | (None, _)
    | (_, None) => SaysNothing
    | (Some(v), Some(v')) =>
      switch (same_value(~holes=false, v, v')) {
      | Some(true) => Holds
      | Some(false) =>
        Fails(
          Printf.sprintf(
            "`%s` gives %s, but `%s` gives %s",
            in_part,
            show(v),
            src,
            show(v'),
          ),
        )
      | None =>
        Option.is_some(same_value(~holes=false, v', v'))
          ? Fails(Printf.sprintf("Only `%s` gives a value", src))
          : SaysNothing
      }
    }
  };

/* 2782/F108: while a program runs, a tuple gets no labels. A value of unknown
   type that is cast to a type, or matched, and that a variable of its own type
   would be: */
type of_unknown_type = {
  value: list((string, string)),
  own_type: string,
  known: string, /* the program where the value's own type is known */
  unknown: string,
};
let of_unknown_type = (value, use): of_unknown_type => {
  let own_type =
    written(List.map(value, ~f=((l, v)) => (l, type_of_value(v))));
  let program = (ty, value) =>
    Printf.sprintf("let v : %s = %s in %s", ty, written(value), use);
  {
    value,
    own_type,
    known: program(own_type, value),
    unknown: program("?", value),
  };
};
let no_holes = String.substr_replace_all(~pattern="?=", ~with_="");
let finished_value: Gen.t(list((string, string))) = {
  let entry = {
    let* l = pick(["", "", "a=", "b=", "c=", "_="]);
    let* v = pick(["1", "true"]);
    Gen.return((l, v));
  };
  let* n = weighted([(1, 1), (5, 2), (2, 3)]);
  let* es = Gen.list_size(Gen.return(n), entry);
  Gen.return(
    switch (es) {
    | [("", v)] => [("_=", v)]
    | _ => es
    },
  );
};

/* A cast to a type of several entries, of which some are named. The checker
   does not put a variable's entries in another order and a cast does, if all
   have names: so what the checker is asked has them in the type's order. */
let cast_of_unknown: Gen.t(of_unknown_type) = {
  let* es = finished_value;
  let* tys =
    Gen.flatten_list(
      List.map(
        es,
        ~f=((l, v)) => {
          let* l = weighted([(5, l), (3, ""), (3, "a="), (3, "b=")]);
          let* ty =
            weighted([
              (6, type_of_value(v)),
              (2, "?"),
              (1, "(?)"),
              (1, "Bool"),
            ]);
          Gen.return((l, ty));
        },
      ),
    );
  let* tys = weighted([(3, tys), (1, List.rev(tys))]);
  let ty =
    written(
      switch (tys) {
      | [("", ty)] => [("_=", ty)]
      | _ => tys
      },
    );
  let* use =
    pick([
      Printf.sprintf("(v : %s)", ty),
      Printf.sprintf("(let x : %s = v in x)", ty),
      Printf.sprintf("(fun (x : %s) -> x)(v)", ty),
      Printf.sprintf("([v] : [%s])", ty),
    ]);
  let names = List.map(~f=fst);
  let sorted = es => List.sort(names(es), ~compare=String.compare);
  let in_order =
    List.for_all(names(es), ~f=is_name)
    && List.equal(String.equal, sorted(es), sorted(tys))
    && !List.contains_dup(names(es), ~compare=String.compare)
      ? List.map(tys, ~f=((l, _)) =>
          (l, List.Assoc.find_exn(es, l, ~equal=String.equal))
        )
      : es;
  Gen.return({
    ...of_unknown_type(es, use),
    known: of_unknown_type(in_order, use).known,
  });
};

/* The value in a list of one, or the value itself, if it is finished */
let finished = (v: Exp.t): option(Exp.t) => {
  let v =
    switch (Exp.strip_wrappers(v).term) {
    | ListLit(([v], _)) => v
    /* no list, so what is left is the value itself */
    | _ => v
    };
  Option.is_some(same_value(~holes=false, v, v)) ? Some(v) : None;
};

/* The cast fails exactly where the checker says that a variable of the value's
   own type does not fit, and gives the same where it fits. */
let cast_fails_as_checked = ({ known, unknown, _ }): verdict =>
  switch (result(unknown)) {
  | None => SaysNothing /* the type has an error of its own */
  | Some(v) =>
    let fails = why =>
      Fails(
        Printf.sprintf(
          "`%s` gives %s, but `%s` %s",
          unknown,
          show(v),
          known,
          why,
        ),
      );
    switch (Option.map(result(known), ~f=finished), finished(v)) {
    | (None, None) => shows_why(v) ? Holds : fails("has errors, not shown")
    | (None, Some(_)) => fails("has errors")
    | (Some(None), _) => fails("gives no value")
    | (Some(Some(_)), None) => fails("has none")
    | (Some(Some(v)), Some(v')) =>
      Poly.equal(same_value(~holes=false, v, v'), Some(true))
        ? Holds : fails("gives " ++ show(v))
    };
  };

/* A pattern on the value */
let match_of_unknown: Gen.t(of_unknown_type) = {
  let* es = finished_value;
  let* pat = Gen.map(no_holes, pattern_near(es));
  Gen.return(
    of_unknown_type(
      es,
      Printf.sprintf("case v | %s => (p0, 0) | _ => (0, 7) end", pat),
    ),
  );
};

/* A pattern that the checker says cannot be the value's does not match it. Any
   other gives the same as with the type known, or waits. */
let matches_as_checked = ({ known, unknown, _ }): verdict =>
  switch (result(unknown)) {
  | None => SaysNothing
  | Some(v) =>
    let fails = why =>
      Fails(
        Printf.sprintf(
          "`%s` gives %s, but `%s` %s",
          unknown,
          show(v),
          known,
          why,
        ),
      );
    let default = parse_exp("(0, 7)");
    switch (result(known), finished(v)) {
    | (_, None) => Holds
    | (None, Some(v)) =>
      Poly.equal(same_value(~holes=false, v, default), Some(true))
        ? Holds : fails("has errors")
    | (Some(v'), Some(v)) =>
      Poly.equal(same_value(~holes=false, v', v), Some(true))
        ? Holds : fails("gives " ++ show(v'))
    };
  };

/* A program without labels, over types that become `?` when it runs: an alias
   of it, `(?)` and a type variable applied to it */
let plain_program: Gen.t(string) = {
  let leaf = pick(["Int", "?", "(?)", "A", "X"]);
  let ty = {
    let* ts = Gen.list_size(Gen.int_range(2, 3), leaf);
    let* inner = leaf;
    let tuple = "(" ++ String.concat(~sep=", ", ts) ++ ")";
    let n = List.length(ts);
    pick([(tuple, n), ("(" ++ tuple ++ ", " ++ inner ++ ")", - n)]);
  };
  let* (ty, n) = ty;
  let tuple = n =>
    "(" ++ String.concat(~sep=", ", List.init(n, ~f=Int.to_string)) ++ ")";
  let value = n > 0 ? tuple(n) : "(" ++ tuple(- n) ++ ", 5)";
  let* body =
    pick([
      "x",
      "(x : ?)",
      "[x, x]",
      "(if true then x else " ++ value ++ ")",
      "case x | (p, q) => (q, p) | _ => x end",
      "(let (p, q) = (x, x) in q)",
      "(fun y -> (y, x))(x)",
      "(x ... (1, 2))",
      "(fun (y : ?, z) -> z)(1, _)(x)",
    ]);
  let* program =
    pick([
      Printf.sprintf("let x : %s = %s in %s", ty, value, body),
      Printf.sprintf("let x = (%s : %s) in %s", value, ty, body),
      Printf.sprintf("(fun (x : %s) -> %s)((%s : ?))", ty, body, value),
      Printf.sprintf("let f : %s -> ? = ? in f", ty),
      Printf.sprintf(
        "case [%s] : [%s] | [x] => %s | _ => 0 end",
        value,
        ty,
        body,
      ),
    ]);
  let* arg = pick(["?", "Int"]);
  Gen.return(
    Printf.sprintf("type A = ? in (typfun X -> %s)@<%s>", program, arg),
  );
};

let sums = "type O(t) = + N + Got(t) in type E(s, t) = + L(s) + R(t) + Z in type M(t) = + Nil + C(hd=t, tl=M(t)) in ";

/* `c` says less than `a` and `b`, which do not fit each other. */
let lists =
  sums
  ++ "let a : O((a=Int)) = N in let b : O((b=Int)) = N in let c : O(?) = N in ";

/* Only a program with a label hole can be filled, and one with many can be
   in many ways. */
let program_with_hole: Gen.t(string) = {
  let holes = src =>
    List.length(
      String.substr_index_all(src, ~may_overlap=false, ~pattern="?="),
    );
  /* Keep the binder fixed only for filling. For example, filling the
     binder of `fix (?=x) -> (_=true)` with `a` wraps the body in another
     tuple. Still draw holes in the body and in uses of the fixpoint. */
  let fix_binder = String.substr_replace_all(~pattern="?=", ~with_="_=");
  let draw = put_tuple(open_program(~fix_binder, entries));
  let rec go = tries => {
    let* (raw, _) = draw;
    let src = with_unknowns(raw);
    tries == 0 || holes(src) >= 1 && holes(src) <= 2
      ? Gen.return(src) : go(tries - 1);
  };
  go(20);
};

/* A value of a sum type, or a constructor that is still a function, cast through
   `?` to the sum with another label, or compared with a value of that. One of the
   labels is a hole, or both types have one at the same place, which is one hole,
   and may differ in the entry beside it: in how it says that it has no label, or
   in what is known of it. Most of the values do not have the label, so that only
   their types say it. With whether the holes are one. */
let sums_with_hole: Gen.t((bool, string)) = {
  let* name = pick(["a=", "b="]);
  let one_entry =
    pick([
      (false, "(?=Int)", "(" ++ name ++ "Int)", "1", "(a=1)"),
      (false, "(" ++ name ++ "Int)", "(?=Int)", "1", "(a=1)"),
      (true, "(?=Int)", "(?=Int)", "1", "(a=1)"),
    ]);
  let beside_a_hole = {
    let entry = pick(["Int", "_=Int", "?", "(?)", "_=?", name ++ "Int"]);
    let* e = entry;
    let* e' = entry;
    let* last = pick(["Bool", "?"]);
    let with_entry = e => Printf.sprintf("(?=Int, %s, %s)", e, last);
    Gen.return((
      true,
      with_entry(e),
      with_entry(e'),
      "(1, 2, true)",
      "(a=1, 2, true)",
    ));
  };
  let* (one_hole, from, to_, payload, labeled) =
    Gen.oneof_weighted([(1, one_entry), (1, beside_a_hole)]);
  let s = "Got(" ++ payload ++ ")";
  let sum = {
    let* (type_, values, first) =
      pick([
        (ty => "O(" ++ ty ++ ")", ["N", s], "N"),
        (
          ty => "E(Int, " ++ ty ++ ")",
          ["L(1)", "R(" ++ payload ++ ")", "Z"],
          "L(_)",
        ),
        (ty => "E(" ++ ty ++ ", Int)", ["R(1)", "Z"], "Z"),
        (
          ty => "M(" ++ ty ++ ")",
          ["Nil", "C((" ++ payload ++ ", Nil))"],
          "Nil",
        ),
        (ty => "O(M(" ++ ty ++ "))", ["N", "Got(Nil)"], "N"),
        (
          ty => "(O(" ++ ty ++ "), Int)",
          ["(N, 1)", "(" ++ s ++ ", 1)"],
          "(N, _)",
        ),
        (
          ty => "[O(" ++ ty ++ ")]",
          ["[N]", "[]", "[N, " ++ s ++ "]"],
          "[N]",
        ),
      ]);
    let* v = pick(values);
    let* v' = pick(values);
    let through_unknown =
      Printf.sprintf(
        "let x : %s = %s in let u : ? = x in let y : %s = u in ",
        type_(from),
        v,
        type_(to_),
      );
    pick([
      through_unknown ++ "y",
      through_unknown ++ "(y == " ++ v' ++ ")",
      through_unknown ++ "((x : ?) == (y : ?))",
      through_unknown ++ "case y | " ++ first ++ " => 1 | _ => 2 end",
      Printf.sprintf(
        "let x : %s = %s in let y : %s = %s in ((x : ?) == (y : ?))",
        type_(from),
        v,
        type_(to_),
        v',
      ),
    ]);
  };
  let constructor =
    pick([
      Printf.sprintf(
        "let f : %s -> O(%s) = Got in let u : ? = f in let g : %s -> O(%s) = u in let w : ? = g in w(%s)",
        from,
        from,
        to_,
        to_,
        labeled,
      ),
      "let f : poly t -> (a=t) -> B(t) = B in let u : ? = f in let g : poly t -> (?=t) -> B(t) = u in let w : ? = g in w@<Int>((a=1))",
    ]);
  let* use = Gen.oneof_weighted([(5, sum), (1, constructor)]);
  Gen.return((one_hole, sums ++ "type B(t) = + B(a=t) in " ++ use));
};

let arms: Gen.t((list(string), string, string)) = {
  let* es = entries;
  let* ty = type_near(es);
  let* p1 = pattern_near(es);
  let* p2 = pattern_near(es);
  Gen.return(([p1, p2, "_"], written(es), with_unknowns(ty)));
};

/* The same for lists of two tuples: a rule may say the type of one of them, which
   says nothing of the other */
let list_arms: Gen.t((list(string), string, string)) = {
  let two = entries_of(Gen.return(2));
  let* es = two;
  let* es' = two;
  let element = (~name, es) => {
    let* p = pattern_near(es);
    let* ty = type_near(es);
    pick([
      String.substr_replace_all(p, ~pattern="p", ~with_=name),
      Printf.sprintf("(%s : %s)", name, with_unknowns(ty)),
      "_",
    ]);
  };
  let arm = {
    let* p = element(~name="p", es);
    let* q = element(~name="q", es');
    pick([
      Printf.sprintf("[%s, %s]", p, q),
      Printf.sprintf("%s :: %s :: []", p, q),
      Printf.sprintf("%s :: [%s]", p, q),
    ]);
  };
  let* arms = Gen.list_size(Gen.return(3), arm);
  let* ty = type_near(es);
  let* ty = weighted([(3, "?"), (1, with_unknowns(ty))]);
  Gen.return((
    arms @ ["_"],
    Printf.sprintf("[%s, %s]", written(es), written(es')),
    "[" ++ ty ++ "]",
  ));
};

let law = (~tries=?, ~excused=?, name, ~count, ~enough, ~print, gen, verdict) => {
  let checked = QuickAndSlow.aim(~minimum=enough, "said something");
  QuickAndSlow.law(
    ~quick=Option.value(tries, ~default=max(4, count / 40)),
    ~count,
    ~aims=[checked, ...Option.to_list(excused)],
    name,
    QCheck.make(~print, gen),
    input =>
    switch (verdict(input)) {
    | SaysNothing => true
    | Holds =>
      QuickAndSlow.reach(checked);
      true;
    | Fails(message) => QCheck.Test.fail_report(message)
    }
  );
};

/* The programs excused by the known fault of a fixpoint's pattern. Of 4,800 there
   was one. */
let reordered_by_fixpoint =
  QuickAndSlow.aim(~maximum=3, "excused, as a fixpoint reorders its body");

/* The programs that showed the laws to be broken; each has to say something */
let holds = (name, verdict) =>
  test_case(name, `Quick, () =>
    switch (verdict()) {
    | Holds => ()
    | SaysNothing => fail("the law says nothing of the program")
    | Fails(message) => fail(message)
    }
  );

/* A program without marks that stops at a pattern, with no cast on its value */
let stops = (name, src) =>
  test_case(name, `Quick, () =>
    switch (result(src)) {
    | None => fail("the program has marks")
    | Some(v) => check(bool, show(v), true, stops_at_a_pattern(v))
    }
  );

/* The same, but the one mark, on its `case`, is that a case is missing. */
let stops_at_a_missing_case = (name, src) =>
  test_case(
    name,
    `Quick,
    () => {
      let (map, elab) = statics(parse_exp(src));
      check(bool, "a case is missing", true, has_errors(map));
      check(bool, "other marks", false, has_errors(~missing=true, map));
      let v = evaluate(elab);
      check(bool, show(v), true, stops_at_a_pattern(v));
    },
  );

/* A program without marks whose value is not finished */
let waits = (name, src) =>
  test_case(name, `Quick, () =>
    switch (result(src)) {
    | None => fail("the program has marks")
    | Some(v) =>
      if (Option.is_some(same_value(~holes=false, v, v))) {
        failf("`%s` gives %s", src, show(v));
      }
    }
  );

/* A program without marks that has this value, though a label in it is a hole */
let gives = (value, src) =>
  test_case(src, `Quick, () =>
    switch (result(src)) {
    | None => fail("the program has marks")
    | Some(v) => check(string, src, value, show(v))
    }
  );

/* A cast after one to a recursive type of one label leaves the value in the one
   tuple it was put into */
let casts_after_recursive_type = (name, speed, ~values, ~types) =>
  test_case(name, speed, () =>
    List.iter(values, ~f=v =>
      List.iter(["R", "S", "T"], ~f=first =>
        List.iter(
          List.cartesian_product(types, types),
          ~f=((ty2, ty3)) => {
            let src =
              Printf.sprintf(
                "type R = (a=(R -> ?)) in type S = (a=(S -> Int)) in type T = (a=(T -> (T, ?))) in let v : ? = %s in (((((v : %s) : ?) : %s) : ?) : %s)",
                v,
                first,
                ty2,
                ty3,
              );
            switch (result(src)) {
            | None => failf("`%s` has errors", src)
            | Some(d) =>
              let lifted = d =>
                switch (DHExp.strip_ascriptions(d).term) {
                | Tuple([Labeled(_, _, d)]) => Some(d)
                /* no tuple of one label */
                | _ => None
                };
              switch (Option.map(~f=lifted, lifted(d))) {
              | Some(None) => ()
              | Some(Some(_))
              | None => failf("`%s` gives %s", src, show(d))
              };
            };
          },
        )
      )
    )
  );

module Projection = {
  let field_name = l => String.chop_suffix_exn(l, ~suffix="=");
  let fields_of = row => List.map(row, ~f=((l, _)) => field_name(l));

  /* Draw different fields with equal types as well as different types. */
  let inputs = {
    let* n = Gen.int_range(2, 3);
    let* fields =
      Gen.oneof_list([named_fields, ["Grade=", "`two words`=", "c="]]);
    let* order = Gen.shuffle_list(List.take(fields, n));
    let* values = entries_of(Gen.return(n));
    let row =
      List.mapi(values, ~f=(i, (_, v)) =>
        (
          List.nth_exn(order, i),
          String.equal(v, "true") ? v : Int.to_string(i),
        )
      );
    let* names = Gen.shuffle_list(fields_of(row));
    let* size = Gen.int_range(1, n);
    let* missing = Gen.bool;
    let names = List.take(names, size);
    let names = missing ? ["missing", ...List.tl_exn(names)] : names;
    Gen.return((row, names));
  };

  let select = (t, names) =>
    t ++ ".(" ++ String.concat(~sep=",", names) ++ ")";
  let individual = (t, names) =>
    written(List.map(names, ~f=name => (name ++ "=", t ++ "." ++ name)));

  let observe = program => {
    let exp = parse_exp(program);
    let (map, elab) = statics(exp);
    let marks =
      List.concat_map(errors(map), ~f=snd)
      |> List.map(~f=Mark.show)
      |> List.sort(~compare=String.compare);
    (
      Option.value_exn(synthesized_type(~normalize=true, map, exp)),
      marks,
      evaluate(elab),
    );
  };

  /* Compare all errors and the result even when a requested name is missing. */
  let agree = (left, right) => {
    let (t, errors, value) = observe(left);
    let (t', errors', value') = observe(right);
    Typ.equal(t, t')
    && List.equal(String.equal, errors, errors')
    && Exp.fast_equal(value, value')
    || QCheck.Test.fail_reportf(
         "%s : %s gives %s [%s]\n%s : %s gives %s [%s]",
         left,
         Typ.pretty_print(t),
         show(value),
         String.concat(errors),
         right,
         Typ.pretty_print(t'),
         show(value'),
         String.concat(errors'),
       );
  };

  /* Selecting fields agrees with making one labeled entry per projection. */
  let tuple = ((row, names)) => {
    let bind = "let t=" ++ written(row) ++ " in ";
    agree(bind ++ select("t", names), bind ++ individual("t", names));
  };

  /* Selecting columns acts on each row, preserving the order of both. */
  let table = ((row, names)) => {
    let other =
      List.map(row, ~f=((label, v)) =>
        (label, String.equal(v, "true") ? "false" : "7")
      );
    /* Write a missing name once on both sides for the same diagnostics.
       On successful requests distinguish two rows, including their order. */
    let rows =
      List.mem(names, "missing", ~equal=String.equal) ? ["r"] : ["r", "s"];
    let bind =
      "let r=" ++ written(row) ++ " in let s=" ++ written(other) ++ " in ";
    let list = rows => "[" ++ String.concat(~sep=",", rows) ++ "]";
    agree(
      bind ++ select(list(rows), names),
      bind ++ list(List.map(rows, ~f=r => individual(r, names))),
    );
  };

  /* Omitting a field keeps exactly the remaining entries in source order. */
  let omit = ((row, _)) => {
    let names = fields_of(row);
    let bind = "let t=" ++ written(row) ++ " in ";
    agree(
      bind ++ "omit_labels(t," ++ List.hd_exn(names) ++ ")",
      bind ++ select("t", List.tl_exn(names)),
    );
  };

  /* A hole in one position cannot change the type or value of its neighbor. */
  let filling = ((row, _)) => {
    let names = fields_of(row);
    let keep = List.hd_exn(names);
    let bind = "let t=" ++ written(row) ++ " in ";
    let use = label => bind ++ select("t", [label, keep]) ++ "." ++ keep;
    agree(use("?"), use(List.nth_exn(names, 1)));
  };

  let same_when_deferred = (fn, data, name) => {
    let call = receiver => fn ++ "(" ++ receiver ++ "," ++ name ++ ")";
    let bind = "let t=" ++ data ++ " in ";
    let (_, errors, full) = observe(bind ++ call("t"));
    let (_, deferred_errors, applied) = observe(bind ++ call("_") ++ "(t)");
    let returned =
      switch (Exp.strip_wrappers(full).term) {
      | Tuple(_)
      | Atom(_) => true
      /* These calls return tuples or a single projected atom. A stuck call
         must not pass by agreeing with itself. */
      | _ => false
      };
    returned
    && List.is_empty(errors)
    && List.is_empty(deferred_errors)
    && Exp.fast_equal(full, applied)
    || QCheck.Test.fail_reportf(
         "%s gives %s, deferred gives %s",
         call(data),
         show(full),
         show(applied),
       );
  };

  /* Filling the receiver at a partial call gives the same result as a full call. */
  let deferral = ((row, names)) => {
    let fields =
      String.concat(
        ~sep=",",
        List.take(fields_of(row), List.length(names)),
      );
    same_when_deferred("project_labels", written(row), fields)
    && same_when_deferred("omit_labels", written(row), fields)
    && same_when_deferred(
         "group_by_label",
         "[(key=\"p\",row=" ++ written(row) ++ ")]",
         "key",
       );
  };

  /* Only terminating, closed calls here. The general renaming laws also
     draw ill-typed terms and recursive functions. */
  let calls = {
    let* name = Gen.oneof_list(Language.CustomStatics.label_builtins);
    let* binder =
      Gen.oneof_list([
        Printf.sprintf("let %s = fun (x,y) -> x+y in %s"),
        Printf.sprintf(
          "(fun (%s : (Int, Int) -> Int) -> %s)(fun (x,y) -> x+y)",
        ),
        Printf.sprintf("case (fun (x,y) -> x+y) | %s => %s end"),
      ]);
    let* call =
      Gen.oneof_list([
        Printf.sprintf("%s(2,a)"),
        Printf.sprintf("(%s)(2,a)"),
        Printf.sprintf("%s(2,_)(a)"),
        Printf.sprintf("%s(_,a)(2)"),
      ]);
    let program = f => "let a=1 in " ++ binder(f, call(f));
    Gen.return((program("f"), program(name)));
  };

  /* Renaming a bound function to a builtin preserves type, errors and value. */
  let renaming = ((original, renamed)) =>
    agree(original, renamed) && agree(original, "3");

  let sources = ((_, names)) => [
    select("t", names),
    "omit_labels(_," ++ String.concat(~sep=",", names) ++ ")",
    "project_labels(t," ++ String.concat(~sep=",", names) ++ ")",
    "group_by_label(t," ++ List.hd_exn(names) ++ ")",
  ];

  /* Both readers agree before and after printing. */
  let reads_back = text => {
    let original = parse_exp(text);
    let printed = QCheck_Util.show_core_exp(original);
    let reads = (parse, src) =>
      Option.exists(parse(src), ~f=Test_MenhirFuzz.equal_terms(original));
    Test_MenhirFuzz.(
      reads(menhir_parse, text)
      && reads(make_term_parse, printed)
      && reads(menhir_parse, printed)
    )
    || QCheck.Test.fail_reportf("round trip of %s through %s", text, printed);
  };

  let round_trip = draw => List.for_all(sources(draw), ~f=reads_back);

  /* Inserting each character gives the term read from the whole file. */
  let typing = draw =>
    List.for_all(sources(draw), ~f=text =>
      Test_TypingOrder.(
        reads_as_in_a_file(enter(Typed, Haz3lcore.Zipper.init()), text)
      )
    );

  let law = (~quick=5, name, property) =>
    QuickAndSlow.law(
      ~quick,
      ~count=100,
      name,
      QCheck.make(
        ~print=((row, names)) => select(written(row), names),
        inputs,
      ),
      property,
    );

  let tests =
    QuickAndSlow.law(
      ~quick=3,
      ~count=100,
      "Renaming a bound function to a label builtin preserves its type and value",
      QCheck.make(~print=snd, calls),
      pair =>
      renaming(pair) && reads_back(snd(pair))
    )
    @ law("A projection agrees with its individual fields", tuple)
    @ law("Column selection agrees with selecting fields in each row", table)
    @ law("Omission selects the remaining fields in order", omit)
    @ law(
        "Filling a missing label leaves other projections unchanged",
        filling,
      )
    @ law(~quick=3, "Deferring the receiver gives the same value", deferral)
    @ law(~quick=3, "Both parsers read the printed labels", round_trip)
    @ law(
        ~quick=3,
        "Typing labels key by key agrees with reading the whole file",
        typing,
      );
};

/* 2782/F146. An extra pass over each unchanged child doubles the
   work at each level. Nested patterns also build types as deep as the
   pattern, whereas a longer right spine keeps the element type fixed. */
module PatternWork = {
  open IdTagged.FreshGrammar;

  let check_pattern = (~n, ~growth, what, make) =>
    test_case(
      "nodes built checking " ++ what ++ " at ?",
      `Quick,
      () => {
        ignore(Lazy.force(ctx));
        WorkCount.check_growth(
          ~n,
          ~growth,
          ~what,
          size => {
            let pat = make(size);
            let exp =
              Exp.(
                fn(
                  Pat.asc(Pat.var("x"), Typ.unknown(Internal)),
                  match(
                    var("x"),
                    [(pat, int(0)), (Pat.wild(), int(1))],
                  ),
                  None,
                  None,
                )
              );
            let ((map, _), nodes) =
              WorkCount.nodes_built(() => statics(exp));
            check(bool, "no errors", false, has_errors(map));
            nodes;
          },
        );
      },
    );

  let nested = (what, wrap) =>
    check_pattern(~n=QuickAndSlow.is_quick_run ? 7 : 11, ~growth=8, what, n =>
      List.fold(List.range(0, n), ~init=Pat.int(1), ~f=(acc, _) =>
        wrap(acc)
      )
    );

  let lists = nested("nested lists", p => Pat.list_lit([p]));
  let cons = nested("nested cons", p => Pat.cons(p, Pat.list_lit([])));
  let chain =
    check_pattern(
      ~n=QuickAndSlow.is_quick_run ? 32 : 150, ~growth=3, "long cons", n =>
      List.fold(List.range(1, n + 1), ~init=Pat.list_lit([]), ~f=(acc, i) =>
        Pat.cons(Pat.int(i), acc)
      )
    );
};

type projection = {
  whole: string,
  each: string,
};
type label_value_pairs = {
  labels: list(string),
  pairs: string,
};
type under_names = {
  program: string,
  expected: option(string),
};
/* The program has errors, or stops before it has a value. */
let has_no_value = (src: string): verdict =>
  switch (finished_result(~holes=false, src)) {
  | None => Holds
  | Some(v) => Fails(Printf.sprintf("`%s` gives %s", src, show(v)))
  };
let and_also = (next: unit => verdict, verdict): verdict =>
  switch (verdict) {
  | Holds => next()
  | SaysNothing
  | Fails(_) => verdict
  };

/* The program gives this value, and has no errors. */
let gives_value = (expected: string, src: string): verdict =>
  switch (gives_the_same(expected, src)) {
  | SaysNothing => Fails(Printf.sprintf("`%s` has errors", src))
  | (Holds | Fails(_)) as verdict => verdict
  };

/* PROPERTY. A label projected from a list is projected from each of its tuples. */
let projects_each = ({ whole, each }: projection): verdict =>
  gives_value(each, whole);

/* PROPERTY. from_lvs gives back the tuple that to_lvs took apart. */
let from_lvs_undoes_to_lvs = (tuple: string): verdict =>
  gives_value(
    tuple,
    Printf.sprintf("let t : ? = %s in from_lvs(to_lvs(t))", tuple),
  )
  |> and_also(() =>
       gives_value(tuple, Printf.sprintf("from_lvs(to_lvs(%s))", tuple))
     );

/* PROPERTY. to_lvs gives back the pairs that from_lvs made a tuple of. If a label
   is in two of them, from_lvs stays unapplied to the original pairs. */
let to_lvs_undoes_from_lvs = ({ labels, pairs }: label_value_pairs): verdict =>
  if (List.contains_dup(labels, ~compare=String.compare)) {
    switch (result("from_lvs(" ++ pairs ++ ")"), result(pairs)) {
    | (
        Some({ term: Ap(_, { term: BuiltinFun("from_lvs"), _ }, arg), _ }),
        Some(input),
      )
        when
          Option.value(same_value(~holes=false, input, arg), ~default=false) =>
      Holds
    | (Some(v), _) =>
      Fails("expected from_lvs on the original pairs, got " ++ show(v))
    | (None, _) => Fails("from_lvs has static errors")
    };
  } else {
    gives_value(pairs, Printf.sprintf("to_lvs(from_lvs(%s))", pairs));
  };

/* PROPERTY. A value where a type is expected gets every label that the type has
   around it, whatever names the type goes by. If they do not end, as those of
   `type R = (a=R)`, no value is given. */
let gets_every_label = ({ program, expected }: under_names): verdict =>
  switch (expected) {
  | Some(expected) => gives_value(expected, program)
  | None => has_no_value(program)
  };

/* In a list the cast that fails is the whole list's: the tuple which lacks
   the labels can lie inside its type. */
let rec asks_for = (labels, ty: Typ.t) =>
  switch (ty.term) {
  | Prod(fields) =>
    Poly.equal(List.map(fields, ~f=TupleEntry.label_status), labels)
    || List.exists(fields, ~f=field =>
         asks_for(labels, TupleEntry.value(field))
       )
  | List(element) => asks_for(labels, element)
  /* The programs ask for tuples and lists alone. */
  | _ => false
  };

/* PROPERTY. Where a pattern asks a value for labels that it does not have, a cast
   that failed shows them. The only error is that a case may be missing. */
let shows_labels_asked_for = ((src, expected)): verdict => {
  let (map, elab) = statics(parse_exp(src));
  if (has_errors(~missing=true, map)) {
    Fails(Printf.sprintf("`%s` has errors", src));
  } else {
    let v = evaluate(elab);
    switch (Final.observe(map, v)) {
    | {
        status: Indeterminate(Failed_cast),
        required: [(_, Failed_ascription(ty))],
      }
        when asks_for(expected, ty) =>
      Holds
    /* A waiting match or an unrelated cast does not explain these programs. */
    | _ => Fails(Printf.sprintf("`%s` gives %s", src, show(v)))
    };
  };
};

/* A type by an alias or by a member of a module: its definition, and the name */
let names_for = (name, ty) => [
  (alias(name, ty), name),
  ...in_modules(name, ty),
];
/* A value where a type is expected of it, as a variable or a member of a module */
let bound_at = (ty: string, value: string): Gen.t((string, string)) =>
  pick([
    (Printf.sprintf("let x : %s = %s in ", ty, value), "x"),
    (Printf.sprintf("module V = «let x : %s = %s» in ", ty, value), "V.x"),
    (
      Printf.sprintf("module V : «let x : %s» = «let x = %s» in ", ty, value),
      "V.x",
    ),
  ]);

let projection: Gen.t(projection) = {
  let* label = pick(["a", "b"]);
  let* n = Gen.int_range(0, 2);
  let* (row_ty, b) =
    pick([
      ("(a=Int, b=Bool)", "true"),
      /* recursive where it has the name Row */
      ("(a=Int, b=[Row])", "[]"),
    ]);
  let* (def, row) =
    String.is_substring(row_ty, ~substring="Row")
      ? pick(names_for("Row", row_ty))
      : pick([("", row_ty), ...names_for("Row", row_ty)]);
  let* ty = weighted([(4, "[" ++ row ++ "]"), (1, "?")]);
  let rows = List.init(n, ~f=i => Printf.sprintf("(a=%d, b=%s)", i, b));
  let listed = es => "[" ++ String.concat(~sep=", ", es) ++ "]";
  let* (bind, xs) = bound_at(ty, listed(rows));
  Gen.return({
    whole: with_braces(def ++ bind ++ xs ++ "." ++ label),
    each: listed(List.map(rows, ~f=row => row ++ "." ++ label)),
  });
};

let labeled_tuple: Gen.t(string) = {
  let* n = Gen.int_range(0, 3);
  let* names = labels_once(~plain=false, n);
  let* values =
    Gen.list_size(Gen.return(n), pick(["1", "2", "true", "false"]));
  Gen.return(written(List.zip_exn(names, values)));
};

let label_value_pairs: Gen.t(label_value_pairs) = {
  let* n = Gen.int_range(0, 4);
  let* labels = Gen.list_size(Gen.return(n), pick(["a", "b", "c", "d"]));
  /* Labels and values repeat independently, even within identical pairs. */
  let* values = Gen.list_size(Gen.return(n), Gen.int_range(0, 2));
  let pairs =
    List.map2_exn(labels, values, ~f=(l, v) =>
      Printf.sprintf("(label=\"%s\", value=%d)", l, v)
    );
  Gen.return({
    labels,
    pairs: "[" ++ String.concat(~sep=", ", pairs) ++ "]",
  });
};

/* One to four types, each a label around the one before, another name for it, or,
   seldom, a label around itself */
let under_names: Gen.t(under_names) = {
  let* (ty, value, labeled) =
    pick([
      ("Int", "1", "1"),
      ("(Int, Int)", "(1, 2)", "(1, 2)"),
      ("(a=Int, b=Int)", "(1, 2)", "(a=1, b=2)"),
    ]);
  let* depth = Gen.int_range(1, 4);
  let rec go = (i, defs, ty, expected) =>
    if (i == depth) {
      Gen.return((defs, ty, expected));
    } else {
      let name = "T" ++ Int.to_string(i);
      let* label = pick(["a", "b"]);
      let around = Printf.sprintf("(%s=%s)", label);
      let* (ty, expected) =
        weighted([
          (6, (around(ty), Option.map(expected, ~f=around))),
          (2, (ty, expected)),
          (2, (around(name), None)),
        ]);
      let* (def, ty) = pick(names_for(name, ty));
      go(i + 1, defs ++ def, ty, expected);
    };
  let* (defs, ty, expected) = go(0, "", ty, Some(labeled));
  /* In a list or a tuple the name itself is what is expected of the part. */
  let* within =
    pick([
      Fn.id,
      part => "[" ++ part ++ "]",
      part => "(" ++ part ++ ", " ++ part ++ ")",
    ]);
  let (ty, value) = (within(ty), within(value));
  let* (bind, x) =
    Gen.oneof([
      bound_at(ty, value),
      pick([
        ("", Printf.sprintf("(fun (x : %s) -> x)(%s)", ty, value)),
        /* The entries of a value of unknown type get no labels. */
        ("", Printf.sprintf("((%s : ?) : %s)", within(labeled), ty)),
      ]),
    ]);
  Gen.return({
    program: with_braces(defs ++ bind ++ x),
    expected: Option.map(expected, ~f=within),
  });
};

/* Labels asked of a value alone, in a list, in a tuple, and in both. `(a=_)` is
   left out: `(b=1)` is the entry a of it. */
let asking_for_labels = {
  let programs = (pat, value, labels) => [
    (
      Printf.sprintf("let f = fun %s -> 1 in (f : ?)(%s)", pat, value),
      labels,
    ),
    (
      Printf.sprintf("let v : ? = %s in let %s = v in 1", value, pat),
      labels,
    ),
  ];
  let listed = x => "[" ++ x ++ "]";
  let cases = ((pat, value, second)) => {
    let labels = [TupleEntry.Named("a"), second];
    let both = (pat, value) =>
      programs(pat, value, labels)
      @ programs(listed(pat), listed(value), labels);
    both(pat, value) @ both("(" ++ pat ++ ", _)", "(" ++ value ++ ", 3)");
  };
  List.concat_map(
    [
      ("(a=_, b=_)", "(1, 2)", TupleEntry.Named("b")),
      ("(a=_, _=_)", "(b=1, 2)", TupleEntry.NoLabel),
    ],
    ~f=cases,
  );
};

let tests = (
  "LabelSoundness",
  List.concat([
    Projection.tests,
    law(
      "A program without marks gives a value of its type or shows why not",
      ~count=400,
      ~enough=40,
      ~print=Fn.id,
      program,
      soundness,
    ),
    law(
      "Repeated labels say no more than none",
      ~count=800,
      /* All draws compare types, marks and elaborations. About two in five
         also give a finished value. Require a quarter to allow for chance. */
      ~enough=200,
      ~print=with_repeated,
      program_with_repeated,
      repeated_say_nothing,
    ),
    List.map(
      [
        "(x=1, @y=2, @y=3) : (Int, ?, Int)",
        "(@y=1, @y=2) : (a=Int, b=Int)",
        "let (@y=a, @y=b) : (a=Int, b=Int) = (1, 2) in (a, b)",
        "(@y=1, @y=true, 3) : (Int, Bool, ?)",
        "(fix (x=a, @y=b, @y=c) -> (1, 2, 3)) : (Int, ?, Int)",
        "let (a, b, c) = (@y=1, 2, @y=3) : (?, ?, Int) in (a, b, c)",
        "let (@y=a, @y=b, c) = (1, 2, 3) in (a, b, c)",
        "case (1, 2, 3) | (@y=a, @y=b, c) => (a, b, c) end",
        "(@y=1, @y=2, x=3) : (a=(Int, Int, x=Int))",
        "let (@y=p, @y=q, x=r) : (a=(Int, Int, x=Int)) = (1, 2, x=3) in (p, q, r)",
        "let f : (y=Int, z=Int, w=Int) -> ? = fun (y=a, z=b, w=c) -> (a, b, c) in f(@y=1, @y=2, _)(3)",
        "let f : (Int, Int, Int) -> ? = fun (a, b, c) -> (a, b, c) in f(@y=1, _, @y=3)(2)",
        "let f : (Int, Int, Int) -> ? = fun (a, b, c) -> (a, b, c) in f(@y=_, 2, @y=_)(1, 3)",
        "type U = ? in let v : (@y=U, @y=Int) = (x=1, 2) in 1",
        "type T(t) = (@y=t, @y=Int) in let v : T(?) = (x=1, 2) in 1",
      ],
      ~f=marked =>
      holds("Repeated labels: " ++ with_repeated(marked), () =>
        repeated_say_nothing(marked)
      )
    ),
    [
      test_case(
        "Only a misfit of the tuple with the repeated label may be left out",
        `Quick,
        () => {
          let left = src => {
            let exp = parse_exp(src);
            let repeating =
              List.filter_map(tuples_written(exp), ~f=((id, repeats)) =>
                repeats ? Some(id) : None
              );
            List.length(
              errors_beside_labels(~repeating, fst(statics(exp))),
            );
          };
          check(
            int,
            "its own",
            0,
            left("(y=1, y=2, 3, 4) : (a=Int, b=Int)"),
          );
          check(
            int,
            "another's",
            1,
            left("let t : (Int, Int) = (1, 2, 3) in (y=1, y=2, 3, 4)"),
          );
        },
      ),
    ],
    law(
      "Each repeated label has one mark, in any order of the entries",
      ~count=800,
      ~enough=800,
      ~print=((src, reordered)) => src ++ "\n" ++ reordered,
      program_reordered,
      marks_of_repeated,
    ),
    law(
      "A value put where a labeled tuple is expected has its type or shows why not",
      ~count=400,
      ~enough=60,
      ~print=Fn.id,
      lift,
      soundness,
    ),
    law(
      ~excused=reordered_by_fixpoint,
      "A program gives the same with some of its types unknown",
      ~count=320,
      ~enough=20,
      ~print=
        ((raw, as_typed)) => raw ++ " with types known, and " ++ as_typed,
      raw_program,
      ((raw, as_typed)) =>
        precision(
          ~as_typed,
          ~except=
            (src, expected, actual) => {
              let known = fixpoint_reorders(src, expected, actual);
              if (known) {
                QuickAndSlow.reach(reordered_by_fixpoint);
              };
              known;
            },
          raw,
        ),
    ),
    law(
      "And where such a type gave a tuple its labels, with these written",
      ~count=160,
      ~enough=60,
      ~print=
        ((raw, as_typed)) => raw ++ " with types known, and " ++ as_typed,
      raw_named_by_type,
      ((raw, as_typed)) => precision(~as_typed, raw),
    ),
    law(
      "A value put where a labeled tuple is expected gives the same with types unknown",
      ~count=400,
      ~enough=60,
      ~print=Fn.id,
      raw_lift,
      raw =>
      precision(raw)
    ),
    law(
      ~tries=8,
      "A constructor gives the same where its type is expected and where a label is around it",
      ~count=800,
      ~enough=800,
      ~print=((plain, labeled)) => plain ++ " and " ++ labeled,
      under_label,
      ((plain, labeled)) => same_program(plain, labeled),
    ),
    law(
      "A function put where a labeled tuple is expected gives the same with types unknown",
      ~count=200,
      ~enough=20,
      ~print=Fn.id,
      raw_function_lift,
      raw =>
      precision(raw)
    ),
    law(
      "And a value of its type, or a reason",
      ~count=120,
      ~enough=20,
      ~print=Fn.id,
      Gen.map(with_unknowns, raw_function_lift),
      soundness,
    ),
    law(
      "A partial application gives the same with the function's type unknown",
      ~count=120,
      ~enough=20,
      ~print=Fn.id,
      raw_partial_application,
      /* Arguments without labels get none from a function of unknown type. */
      raw =>
      precision(~stops=true, raw)
    ),
    law(
      "A partial application of a builtin gives a value",
      ~count=60,
      ~enough=20,
      ~print=Fn.id,
      builtin_partial_application,
      soundness,
    ),
    law(
      "A tuple taken apart gives a value, or stops at a pattern",
      ~count=400,
      ~enough=60,
      ~print=Fn.id,
      Gen.map(with_unknowns, raw_binding),
      soundness(~stops=true),
    ),
    law(
      "And gives the same with its type unknown",
      ~count=320,
      ~enough=20,
      ~print=Fn.id,
      raw_binding,
      raw =>
      precision(~stops=true, raw)
    ),
    law(
      "What a builtin on labels returns has its type or shows why not",
      ~count=400,
      ~enough=60,
      ~print=Fn.id,
      Gen.map(with_unknowns, used),
      soundness(~stops=true),
    ),
    law(
      "And is the same with the tuple's type unknown",
      ~count=320,
      ~enough=20,
      ~print=Fn.id,
      used,
      raw =>
      precision(~stops=true, raw)
    ),
    law(
      "Its type leaves no label open that is known",
      ~count=200,
      ~enough=60,
      ~print=({ bind, call, _ }) => with_unknowns(bind ++ call),
      label_operation_of(~grouped=false),
      label_operation_type,
    ),
    law(
      "A row that group_by_label leaves is what omit_labels leaves of it",
      ~count=200,
      ~enough=40,
      ~print=({ bind, use, _ }) => with_unknowns(bind ++ use),
      label_operation_of(~grouped=true),
      grouped_as_omitted,
    ),
    law(
      ~tries=3,
      "A cast after another gives no value of another type",
      ~count=400,
      ~enough=100,
      ~print=Fn.id,
      cast_chain,
      cast_keeps_type,
    ),
    law(
      ~tries=6,
      "A program gives the same with its types parameterized",
      ~count=320,
      ~enough=50,
      ~print=((src, src')) => src ++ " and " ++ src',
      with_families,
      same_in_families,
    ),
    law(
      "A polymorphic function on tuples gives a value of its type, or a reason",
      ~count=160,
      ~enough=40,
      ~print=Fn.id,
      Gen.map(with_unknowns, raw_poly),
      soundness(~stops=true),
    ),
    law(
      "And gives the same with types unknown",
      ~count=160,
      ~enough=12,
      ~print=Fn.id,
      raw_poly,
      raw =>
      precision(~stops=true, raw)
    ),
    law(
      "In part and then to the rest is at once",
      ~count=600,
      ~enough=500,
      ~print=({ in_part, at_once, _ }) => in_part ++ " and " ++ at_once,
      two_ways,
      ({ in_part, at_once, _ }) => same_program(in_part, at_once),
    ),
    law(
      "It is the same applied where it is written and by a name",
      ~count=600,
      ~enough=500,
      ~print=({ directly, by_name, _ }) => directly ++ " and " ++ by_name,
      two_ways,
      ({ directly, by_name, _ }) => same_program(directly, by_name),
    ),
    law(
      "And gives the same, or shows why not, where its type is unknown",
      ~count=600,
      ~enough=200,
      ~print=
        ({ in_part, through_unknown, _ }) =>
          in_part ++ " and " ++ through_unknown,
      two_ways,
      same_through_unknown,
    ),
    law(
      "And gives the same where its arguments are expected without labels",
      ~count=600,
      ~enough=150,
      ~print=
        ({ in_part, without_labels, _ }) =>
          in_part ++ " and " ++ Option.value(without_labels, ~default="-"),
      two_ways,
      same_without_labels,
    ),
    law(
      "An arm marked Redundant never runs",
      ~count=200,
      ~enough=20,
      ~print=
        ((arms, arg, ty)) =>
          Printf.sprintf(
            "%s : %s | %s",
            arg,
            ty,
            String.concat(~sep=" | ", arms),
          ),
      arms,
      ((arms, arg, ty)) => coverage(arms, arg, ty),
    ),
    law(
      "Nor does one for a list of tuples",
      ~count=300,
      ~enough=60,
      ~print=
        ((arms, arg, ty)) =>
          Printf.sprintf(
            "%s : %s | %s",
            arg,
            ty,
            String.concat(~sep=" | ", arms),
          ),
      list_arms,
      ((arms, arg, ty)) => coverage(arms, arg, ty),
    ),
    law(
      "A case takes the first rule with the labels of its value",
      ~count=200,
      ~enough=200,
      ~print=
        ({ arms, value, ty, _ }) =>
          Printf.sprintf(
            "%s : %s | %s",
            value,
            ty,
            String.concat(~sep=" | ", arms),
          ),
      labeled_case,
      taken_by_label,
    ),
    law(
      "A tuple gives the same with its type unknown",
      ~count=320,
      ~enough=20,
      ~print=((program, tuple)) => program ++ " with " ++ tuple,
      Gen.map(
        ({ program, tuple, _ }) => (with_unknowns(program), tuple),
        open_program(entries),
      ),
      ascription,
    ),
    law(
      "A program gives the same whatever its label holes are filled with",
      ~count=240,
      ~enough=8,
      ~print=Fn.id,
      program_with_hole,
      src =>
      filling(src)
    ),
    law(
      ~tries=4,
      "Nor what those in a sum type are filled with, which its values may not show",
      ~count=400,
      ~enough=100,
      ~print=snd,
      sums_with_hole,
      ((one_hole, src)) =>
      filling(~one_hole, src)
    ),
    law(
      "Branches that write their labels differently give the same with types unknown",
      ~count=160,
      ~enough=10,
      ~print=Fn.id,
      raw_branches,
      raw =>
      precision(raw)
    ),
    law(
      "And a value of their type, or a reason",
      ~count=160,
      ~enough=20,
      ~print=Fn.id,
      Gen.map(with_unknowns, raw_branches),
      soundness,
    ),
    law(
      ~tries=24,
      "A cast of a value of unknown type fails where a variable of its type has errors",
      ~count=600,
      ~enough=400,
      ~print=({ unknown, _ }) => unknown,
      cast_of_unknown,
      cast_fails_as_checked,
    ),
    law(
      "A pattern that has errors on a variable does not match one of unknown type",
      ~count=600,
      ~enough=400,
      ~print=({ unknown, _ }) => unknown,
      match_of_unknown,
      matches_as_checked,
    ),
    law(
      ~tries=2,
      "A program without labels shows none",
      ~count=160,
      ~enough=160,
      ~print=Fn.id,
      plain_program,
      plainness,
    ),
    law(
      "Nor does any program of the generator the properties share",
      ~count=120,
      ~enough=6,
      ~print=Fn.id,
      Gen.map(
        QCheck_Util.show_core_exp,
        QCheck_Util.arb_exp(~minimal_idents=true, 12).gen,
      ),
      /* A module is a labeled tuple when it runs. */
      src =>
      shows_label(src)
      || String.exists(src, ~f=c => Char.equal(c, '`') || Char.equal(c, '{'))
        ? SaysNothing : plainness(src)
    ),
    law(
      ~tries=12,
      "A label projected from a list is projected from each of its tuples",
      ~count=160,
      ~enough=160,
      ~print=({ whole, each }) => whole ++ " and " ++ each,
      projection,
      projects_each,
    ),
    law(
      "from_lvs gives back what to_lvs took apart",
      ~count=80,
      ~enough=80,
      ~print=Fn.id,
      labeled_tuple,
      from_lvs_undoes_to_lvs,
    ),
    law(
      ~tries=8,
      "to_lvs gives back the pairs, or a label is in two of them",
      ~count=160,
      ~enough=160,
      ~print=({ pairs, _ }) => pairs,
      label_value_pairs,
      to_lvs_undoes_from_lvs,
    ),
    law(
      ~tries=12,
      "A value gets every label of its type, whatever names the type has",
      ~count=400,
      ~enough=400,
      ~print=({ program, _ }) => program,
      under_names,
      gets_every_label,
    ),
    [
      holds("Labels asked for in a list or a tuple are shown", () =>
        List.fold(asking_for_labels, ~init=Holds, ~f=(verdict, src) =>
          and_also(() => shows_labels_asked_for(src), verdict)
        )
      ),
    ],
  ])
  @ [
    /* 2782/F130: the second arm was marked, and ran */
    holds("What one element is said to be is not known of the next", () =>
      coverage(
        [
          "(x : (a=Int, b=Int)) :: (p, q) :: []",
          "_ :: (c=p, d=q) :: []",
          "_",
        ],
        "[(a=1, b=2), (c=3, d=4)]",
        "[?]",
      )
    ),
    holds("Nor where the list is written whole", () =>
      coverage(
        ["[x : (a=Int, b=Int), (p, q)]", "[_, (c=p, d=q)]", "_"],
        "[(a=1, b=2), (c=3, d=4)]",
        "[?]",
      )
    ),
    holds(
      "An unlabeled value cast to a type with labels shows that it has none",
      () =>
      soundness("let f = fun (x : (a=Int, b=Int)) -> x.a in f((1, 2) : ?)")
    ),
    holds("A field an extension may replace has no known type", () =>
      soundness("let x : (?, Int) = (a=1, 2) in ((a=true) ... x).a")
    ),
    holds("A value with a label does not pass as one written with `_`", () =>
      soundness("let f = fun (x : (_=?, Int)) -> x in f((a=1, 2) : ?)")
    ),
    holds("A cast gives no tuple the same label twice", () =>
      soundness(
        "let f = fun (x : (a=Int, ?)) -> (a=1) ... x in f((1, a=1) : ?)",
      )
    ),
    holds("An entry of type (?) takes no label", () =>
      soundness("let x : ((?), Int) = ((a=1, 2) : ?) in ((a=true) ... x).a")
    ),
    holds("An entry whose type is an alias of ? takes no label", () =>
      soundness(
        "type T = ? in let x : (T, Int) = ((a=1, 2) : ?) in ((a=true) ... x).a",
      )
    ),
    holds("An entry whose type is a variable takes no label at ?", () =>
      soundness(
        "let f = typfun A -> fun (x : (A, Int)) -> if ((a=true) ... x).a then 1 else 0 in f@<?>((a=1, 2) : ?)",
      )
    ),
    /* 2782/F93: these showed `_=` */
    holds("A type variable applied to ? shows no _", () =>
      plainness(
        "let id = typfun A -> fun (x : (A, Int)) -> x in id@<?>((3, 4))",
      )
    ),
    holds("An alias of ? shows no _", () =>
      plainness({|type A = ? in ([(1, 2), (true, "a")] : [(A, A)])|})
    ),
    holds("(?) shows no _", () =>
      plainness("let x : ((?), Int) = (1, 2) in x")
    ),
    /* 2782/F104: the second gave 2, as its tuple had got a `_` */
    holds("A tuple gets no _ from the other branch", () =>
      precision(
        "let x : {(Int, Bool)} = (1, true) in let y : ? = if true then x else (_=2, false) in case y | (a=u, b=v) => 1 | _ => 2 end",
      )
    ),
    holds("Branches of types that differ in what takes a label are cast", () =>
      soundness(
        "let x : (?, Int) = (a=1, 2) in let y = if true then x else ((1, 2) : (_=?, Int)) in ((a=true) ... y).a",
      )
    ),
    holds("Also where an alias of ? is what takes none", () =>
      soundness(
        "type A = ? in let x : (?, Int) = (a=1, 2) in let y = if true then x else ((1, 2) : (A, Int)) in ((a=true) ... y).a",
      )
    ),
    /* 2782/F108: the exception to Precision, which is to stay. Only a type that
       is known gives a tuple without labels its labels. */
    test_case(
      "A tuple without labels gets none as the program runs",
      `Quick,
      () => {
        let gives = (expected, src) =>
          check(
            option(string),
            src,
            Some(expected),
            Option.map(result(src), ~f=show),
          );
        gives(
          "2",
          "let x : (a=Int, b=Int) = (1, 2) in ((x : ?) : (b=Int, a=Int)).b",
        );
        gives(
          "((1, 2):(b=Int, a=Int)).b",
          "let x : ? = (1, 2) in ((x : ?) : (b=Int, a=Int)).b",
        );
        gives(
          "2",
          "let x : (a=Int, b=Int) = (1, 2) in case (x : ?) | (b=u, a=v) => u | _ => 0 end",
        );
        gives(
          "0",
          "let x : ? = (1, 2) in case (x : ?) | (b=u, a=v) => u | _ => 0 end",
        );
        gives("1", "let x : (a=Int, b=Int) = (1, 2) in ((a=7) ... x).a");
        gives("7", "let x : ? = (1, 2) in ((a=7) ... x).a");
        gives("2", "let x : (b=Int, a=Int) = (a=1, b=2) in fst(x)");
        gives("1", "let x : ? = (a=1, b=2) in fst(x)");
      },
    ),
    /* 2782/F96: a second exception to Precision. A type may put a value with a
       label into an entry of another, and with the type unknown the value is
       still what is written. All that is said of this is here. */
    test_case(
      "A value with a label is put into an entry only by a type", `Quick, () =>
      List.iter(
        [("0", "(a=(b=Int))"), ("1", "(b=Int)"), ("1", "?")],
        ~f=((expected, ty)) =>
        check(
          string,
          ty,
          expected,
          show(
            evaluate(
              snd(
                statics(
                  parse_exp(
                    "let v = (b=1) in let t : "
                    ++ ty
                    ++ " = v in case t | (a=x) => 0 | (b=y) => y end",
                  ),
                ),
              ),
            ),
          ),
        )
      )
    ),
    holds("One that has them, in the type's order, does not depend on it", () =>
      precision(
        "let x : {(a=Int, b=Int)} = (a=1, b=2) in ((x : ?) : (b=Int, a=Int)).b",
      )
    ),
    /* 2782/F109: these were stuck and did not say why */
    holds("A function is put into a tuple of a recursive type", () =>
      gives_the_same(
        "1",
        "type R = (a=(R -> Int)) in let f : ? = (fun (r : R) -> 1) in (f : R).a(f)",
      )
    ),
    holds("Also for a match", () =>
      gives_the_same(
        "1",
        "type R = (a=(R -> Int)) in let f : ? = (fun (r : R) -> 1) in let x = (f : R) in case x | (a=g) => g(x) end",
      )
    ),
    /* 2782/F116: a second recursive type, or its unrolling, changed that */
    casts_after_recursive_type(
      "But by no other cast that follows",
      `Quick,
      ~values=["1"],
      ~types=["S", "?", "(a=?)", "(a=(R -> Int))"],
    ),
    casts_after_recursive_type(
      "But by no other cast that follows, all of them",
      `Slow,
      ~values=["1", "(fun (r : ?) -> 1)"],
      ~types=[
        "R",
        "S",
        "T",
        "?",
        "(a=(R -> Int))",
        "(a=(S -> Int))",
        "(a=?)",
      ],
    ),
    /* 2782/F123: the second cast was dropped, and b was 1 */
    test_case(
      "A cast after one to a recursive type is not dropped", `Quick, () =>
      List.iter(
        ["f(0)", "(a=(1, ?))"],
        ~f=e => {
          let src =
            Printf.sprintf(
              "type R = (a=(?, R)) in let f = fun (_ : Int) -> ((a=(1, ?)) : R) in let (b, _) = (((%s : R) : (a=(Bool, ?))).a) in b",
              e,
            );
          switch (result(src)) {
          | None => failf("`%s` has errors", src)
          | Some(v) =>
            switch (v.term) {
            | Asc(_, { term: Atom(Bool), _ }) => ()
            | _ => failf("`%s` gives %s", src, show(v))
            }
          };
        },
      )
    ),
    holds("Nor does it change what fits", () =>
      gives_the_same(
        "1",
        "type R = (a=(?, R)) in let f = fun (_ : Int) -> ((a=(1, ?)) : R) in let (b, _) = (((f(0) : R) : (a=(Int, ?))).a) in b",
      )
    ),
    /* 2782/F110: these were stuck, and the last gave 0 */
    /* 2782/F80 */
    holds("Arguments left keep their labels", () =>
      gives_the_same(
        "let f = fun (a=x : Int, b=y : Int) -> x - y in f(_, _)(b=3, a=10)",
        "let f = fun (a=x : Int, b=y : Int) -> x - y in f(b=3, a=10)",
      )
    ),
    holds("Also where the function's type is unknown", () =>
      gives_the_same(
        "let f : ? = fun (a=x : Int, b=y : Int) -> x - y in f(_, _)(b=3, a=10)",
        "let f : ? = fun (a=x : Int, b=y : Int) -> x - y in f(b=3, a=10)",
      )
    ),
    holds("They go where a deferral has their label", () =>
      gives_the_same(
        "let f = fun (a=x : Int, b=y : Int, c=z : Int) -> (x, y, z) in f(c=_, 2, _)(c=1, 3)",
        "let f = fun (a=x : Int, b=y : Int, c=z : Int) -> (x, y, z) in f(c=1, 2, 3)",
      )
    ),
    holds("Also beside one written with `_`, which another goes before", () =>
      gives_the_same(
        "let f = fun (t : (b=?, a=?, ?)) -> t in f(b=_, _=_, _)(1, 2, true)",
        "let f = fun (t : (b=?, a=?, ?)) -> t in f(b=1, _=2, true)",
      )
    ),
    holds("And keep their `_`", () =>
      gives_the_same(
        "let f = fun (t : (?, ?)) -> case t | (a=u, b=v) => u | _ => 0 end in f(_, _)(_=1, 2)",
        "let f = fun (t : (?, ?)) -> case t | (a=u, b=v) => u | _ => 0 end in f(_=1, 2)",
      )
    ),
    test_case(
      "The type expected of a partial application says whether it has labels",
      `Quick,
      () =>
      List.iter(
        [
          ("f(_, 3)(10)", "7"),
          ("f(_, 3)(a=10)", "7"),
          ("f(a=_, b=3)(a=10)", "7"),
          ("map([10, 20], f(_, 3))", "[7, 17]"),
          ("map([(a=10), (a=20)], f(_, 3))", "[7, 17]"),
          ("let g : Int -> Int = f(_, 3) in g(10)", "7"),
          (
            "let g : Int -> Int = if true then f(_, 3) else f(3, _) in g(10)",
            "7",
          ),
          ("let g : (a=Int) -> Int = f(_, 3) in g(10)", "7"),
          ("let g : ? = f(_, 3) in g(10)", "7"),
          ("let g : (Int, Int) -> Int = f(_, _) in g(10, 3)", "7"),
          ("f(b=_, a=_)(10, 3)", "-7"),
          ("let g : (Int, Int) -> Int = f(b=_, a=_) in g(10, 3)", "-7"),
        ],
        ~f=((use, expected)) =>
        check(
          option(string),
          use,
          Some(expected),
          result("let f = fun (a=x : Int, b=y : Int) -> x - y in " ++ use)
          |> Option.map(~f=show),
        )
      )
    ),
    /* The value (a=10) is the parameter's, and not a tuple with its label. */
    holds("The label of a value is not taken for the parameter's", () =>
      gives_the_same(
        "7",
        "let f = fun (a=x : (a=Int), b=y : Int) -> x.a - y in let v = (a=10) in f(_, 3)((a=v))",
      )
    ),
    holds("A let shows the label that its value's type leaves open", () =>
      soundness(
        "let t : (a=Int, ?) = (a=1, c=2) in let (a=_, b=x : Int) = t in x",
      )
    ),
    holds(
      "A nested let pattern shows a label its value's type leaves open", () =>
      soundness(
        "let t : ((?, ?), Int) = ((1, 2), 3) in let ((a=x, _), _) = t in x",
      )
    ),
    holds("A function that another calls shows the labels it asks for", () =>
      switch (result("map([(1, 2)], fun (a=x : Int, b=y : Int) -> x)")) {
      | Some(v) when shows_why(v) => Holds
      | Some(v) => Fails(show(v))
      | None => Fails("has errors")
      }
    ),
    /* 2782/F137: these stopped at a cast to the name T */
    test_case(
      "A value of unknown type is cast to what an alias stands for", `Quick, () =>
      List.iter(
        [
          "type S = +A(T) in let mk = fun x -> A(x) in case mk((a=1, b=2)) | A(t) => t.a end",
          "type S = +A(T) in let v : ? = (a=1, b=2) in case A(v) | A(t) => t.a end",
          "type S = +A(T) in case map([(a=1, b=2)], fun x -> A(x)) | [A(t)] => t.a | _ => 0 end",
          "let v : ? = (a=1, b=2) in module M = {let y : T = v} in M.y.a",
          "let v : ? = (a=1, b=2) in (if true then v else ((3, 4) : T)).a",
        ],
        ~f=src => {
          let src = "type T = (a=Int, b=Int) in " ++ src;
          check(
            option(string),
            src,
            Some("1"),
            result(src) |> Option.map(~f=show),
          );
        },
      )
    ),
    holds("Also where they are those of an alias", () =>
      switch (
        result(
          "type P = (a=Int, b=Int) in let f = fun ((a=x, b=y) : P) -> x in let g : ? = f in g((1, 2))",
        )
      ) {
      | Some(v) when shows_why(v) => Holds
      | Some(v) => Fails(show(v))
      | None => Fails("has errors")
      }
    ),
    holds("A single value is put into the tuple of its label there", () =>
      gives_the_same(
        "(7, 17)",
        "let sub = fun (a=x : Int, b=y : Int) -> x - y in let g = sub(_, 3) in let call = fun h -> (h(10), h(20)) in call(g)",
      )
    ),
    /* 2782/F128, F132, F135, F138, F139 */
    test_case(
      "The rest of the arguments goes by the type that is left", `Quick, () =>
      List.iter(
        [
          (
            "let f = fun (a=x : Int, b=y : Int, c=z : Int) -> (x, y, z) in f(_, 2, _)(c=1, 3)",
            "(3, 2, 1)",
          ),
          (
            "let f = fun (a=x : Int, b=y : Int, c=z : Int) -> (x, y, z) in let g = f(_, 2, _) in g(c=1, 3)",
            "(3, 2, 1)",
          ),
          (
            "let f = fun (a=x : Int, b=y : Int, c=z : Int) -> (x, y, z) in f(_, b=_, _)(1, b=2, c=3)",
            "(1, 2, 3)",
          ),
          (
            "let f = fun (a=x : Int, b=y : Int, c=z : Int) -> (x, y, z) in f(c=_, _, _)(c=3, b=2, a=1)",
            "(1, 2, 3)",
          ),
          (
            "let f = fun (a=x : Int, b=y : Int, c=z : Int) -> (x, y, z) in let g : (Int, Int) -> (Int, Int, Int) = f(c=_, 2, _) in g(3, 1)",
            "(2, 1, 3)",
          ),
          (
            "let f = fun (a=x : Int, y : Int, z : Int) -> x*100+y*10+z in f(_=_, _, _)(1, 2, 3)",
            "213",
          ),
          (
            "type S = +Pt(x=Int, y=Int) in case Pt(y=_, x=1)(2) | Pt(p) => fst(p) end",
            "1",
          ),
          (
            "type S = +Pt(x=Int, y=Int) in Pt(y=_, x=1)(2) == Pt(y=2, x=1)",
            "true",
          ),
          (
            "let sub = fun (a=x : Int, b=y : Int) -> x - y in let g : (Int, Int) -> Int = sub(_, _) in g(_=10, _=3)",
            "7",
          ),
          (
            "let sub = fun (a=x : Int, b=y : Int) -> x - y in let g : (Int, Int) -> Int = sub(b=_, a=_) in g(_=10, _=3)",
            "-7",
          ),
          (
            "let sub = fun (a=x : Int, b=y : Int) -> x - y in let call = fun (g : (Int, Int) -> Int) -> g(_=10, _=3) in call(sub(_, _))",
            "7",
          ),
          (
            "let sub = fun (a=x : Int, b=y : Int) -> x - y in let g = sub(_, 3) in map([10, 20], g)",
            "[7, 17]",
          ),
          (
            "let sub = fun (a=x : Int, b=y : Int) -> x - y in let g : ? = sub(_, 3) in let h : ? -> Int = g in h(10)",
            "7",
          ),
        ],
        ~f=((src, expected)) =>
        check(
          option(string),
          src,
          Some(expected),
          result(src) |> Option.map(~f=show),
        )
      )
    ),
    /* 2782/F129: these gave -7, or stopped without a word */
    test_case(
      "Arguments of unknown type show the labels they lack", `Quick, () =>
      List.iter(
        [
          "let g : ? = sub(b=_, a=_) in let v : ? = (10, 3) in g(v)",
          "let g : ? = sub(_, _) in g(10, 3)",
          "map([(10, 3)], sub(_, _))",
        ],
        ~f=src =>
        switch (
          result("let sub = fun (a=x : Int, b=y : Int) -> x - y in " ++ src)
        ) {
        | None => failf("`%s` has errors", src)
        | Some(v) =>
          check(bool, src ++ " gives " ++ show(v), true, shows_why(v))
        }
      )
    ),
    holds("Its size is shown", () =>
      soundness("let t : ? = 1 in let (p : Int, q) = t in p")
    ),
    /* 2782/F131: the first gave 7, and the others stopped without a word or
       gave the labeled tuple */
    test_case(
      "What asks for no labels, or for some further in, shows it", `Quick, () =>
      List.iter(
        [
          "let f = fun (x : Int, y : Int) -> x - y in let v : ? = (a=10, b=3) in f(v)",
          "let v : ? = (a=10, b=3) in let (x : Int, y : Int) = v in x - y",
          "let f = fun ((a=x : Int, b=y : Int), z : Int) -> x - y + z in let v : ? = ((10, 3), 1) in f(v)",
          "let v : ? = ((10, 3), 1) in let ((a=x : Int, b=y : Int), z : Int) = v in x - y + z",
          "let v : ? = [(a=1, b=2)] in let l : [(Int, Int)] = v in l",
          "let v : ? = fun x -> (a=1, b=2) in let f : Int -> (Int, Int) = v in f(1)",
        ],
        ~f=src =>
        switch (result(src)) {
        | None => failf("`%s` has errors", src)
        | Some(v) =>
          check(bool, src ++ " gives " ++ show(v), true, shows_why(v))
        }
      )
    ),
    holds("A function shows the label, whatever its type became", () =>
      soundness(
        "let f : (a=Int, ?) -> Int = fun (a=_, b=x : Int) -> x in f(a=1, c=2)",
      )
    ),
    /* 2782/F122: the exception to soundness for case patterns. */
    stops(
      "A case stops at a label its value's type leaves open",
      "let t : (a=Int, ?) = (a=1, c=2) in case t | (a=_, b=x : Int) => x end",
    ),
    stops(
      "Also for a tuple within the value",
      "type T = + A((a=Int, ?)) + B in case A((a=1, c=2)) | A((a=_, b=x : Int)) => x | B => 0 end",
    ),
    /* 2782/F108: a cast shows the labels asked for in these */
    holds("A value of unknown type shows the labels that a let asks for", () =>
      soundness("let t : ? = (a=1, 2) in let (b=x, y) = t in x")
    ),
    holds("And those that a function asks for", () =>
      soundness(
        "let sub = fun (a=x : Int, b=y : Int) -> x - y in let twice = fun p -> 2 * sub(p) in twice((10, 3))",
      )
    ),
    holds("Also in an order that the type would have told", () =>
      soundness(
        "let x : ? = (b=1, a=2, 3) in let f = fun (a=p, b=q, r) -> p in f(x)",
      )
    ),
    holds("And a `_` that it asks for", () =>
      soundness("let x : ? = (_=1, b=2) in let f = fun (p, _=q) -> p in f(x)")
    ),
    /* The programs of the review that had F115 taken out again: one did not
       end, one gave a value for `: ?` alone, and in the others the value was
       cast to what a rule asked that was not for it. */
    stops(
      "A function cast to another field stops at its own",
      "let f = fun (a=_) -> 0 in ((f : ?) : (b=?) -> Int)((b=1))",
    ),
    waits(
      "A field that is used is not found in it either",
      "let v : ? = (b=2) in let f = fun (a=y : Int) -> y in f(v)",
    ),
    /* its cast shows why */
    waits(
      "A value of another label is not put into a parameter's field",
      "let v : ? = (b=2) in let f = fun (a=(_ : Int)) -> 42 in f(v)",
    ),
    waits(
      "Nor if the function is ascribed `?`",
      "let v : ? = (b=2) in let f = fun (a=(_ : Int)) -> 42 in (f : ?)(v)",
    ),
    waits(
      "Nor where the field is used",
      "let v : ? = (b=2) in let f = fun (a=y : Int) -> y in (f : ?)(v)",
    ),
    stops(
      "A case whose rules ascribe other labels",
      "let v : (?, Bool) = (b=1, true) in case v | ((a=x, true) : (a=Int, Bool)) => x | ((b=x, false) : (b=Int, Bool)) => x end",
    ),
    stops_at_a_missing_case(
      "A case of a tuple rule and a rule for a number",
      "let v : (Bool, ?) = (true, 42) in case v | (true, (a=x, b=_)) => x | (false, 42) => 0 end",
    ),
    stops_at_a_missing_case(
      "A case of tuples of two sizes",
      "let v : (Bool, ?) = (true, (c=1, d=2, e=3)) in case v | (true, (a=x, b=_)) => x | (false, (c=x, d=_, e=_)) => x end",
    ),
    stops(
      "A case of a label in a pattern and one in its type",
      "let v : (?, Bool) = (b=1, true) in case v | (a=x, true) => x | ((x : (b=Int)), false) => 0 end",
    ),
    stops_at_a_missing_case(
      "No rule is blamed that is not for the value",
      "let v : (Bool, ?) = (true, 2) in case v | (false, (a=x, b=_)) => x | (true, 3) => 3 end",
    ),
    stops_at_a_missing_case(
      "Nor the first of two that miss it",
      "let v : ? = (c=1, d=2) in case v | (a=x, b=y) => x | (e=x, f=y) => x end",
    ),
    test_case("Rules that ask for an open label cover the entry", `Quick, () =>
      List.iter(
        [
          "| (a=_, b=x) => x",
          "| (a=1, b=x) => x | (a=_, b=x) => x",
          "| (a=_, b=x) => x | (a=_, x) => x",
          "| (a=_, b=x) => x | (a=_, c=x) => x | _ => 0",
        ],
        ~f=rules =>
        if (Option.is_none(
              result("fun (t : (a=Int, ?)) -> case t " ++ rules ++ " end"),
            )) {
          failf("%s has marks", rules);
        }
      )
    ),
    holds("Rules of one constructor say nothing of another's", () =>
      gives_the_same(
        "4",
        "type S = A(?) + B(?) in let s : S = B((c=1)) in case s | A((a=_)) => 1 | A((b=_)) => 2 | A(_) => 3 | B((c=_)) => 4 end",
      )
    ),
    /* 2782/F117: the type left the label open, and the value got one */
    test_case(
      "What has lost its label takes no other, also where its type is unknown",
      `Quick,
      () =>
      List.iter(
        [
          "let x : (a=Int, b=?) = (a=1, b=2) in (omit_all_labels(x) : (Int, c=Int))",
          "let x : (a=?, c=?) = (a=1, c=2) in let (b=y, d=z) = omit_all_labels(x) in y",
          "let x : (a=?, c=?) = (a=1, c=2) in let (b=y, z) = project_labels(x, a, c) in y",
          "let t : (a=?, c=?) = (a=1, c=2) in let (b=x, c=y) = t.(a, c) in x",
        ],
        ~f=src =>
        if (Option.is_some(result(src))) {
          failf("`%s` has no errors", src);
        }
      )
    ),
    test_case(
      "Where an entry left may have a label, its type leaves that open",
      `Quick,
      () =>
      List.iter(
        [
          ("(a=1, 2)", "let (b=y) = omit_labels(x, a) in y"),
          ("(a=1, b=2)", "let (b=y) = omit_labels(x, a) in y"),
        ],
        ~f=((v, use)) =>
        switch (soundness("let x : (a=Int, ?) = " ++ v ++ " in " ++ use)) {
        | Holds => ()
        | SaysNothing => failf("%s: the law says nothing", v)
        | Fails(message) => fail(message)
        }
      )
    ),
    /* 2782/F118: the row left had an entry that took any label */
    waits(
      "What group_by_label leaves of a row matches no other label",
      "let g = group_by_label([(k=\"a\", 1)], k) in case g.a | [(b=x)] => x | _ => 0 end",
    ),
    waits(
      "Nor does a cast give it one",
      "let g = group_by_label([(k=\"a\", 1)], k) in (g.a : [(b=Int)])",
    ),
    /* 2782/F87: these gave p by its place, or 0 */
    waits(
      "A match does not take an entry by place that has its label",
      "case ((1, a=2) : ?) | (a=p, q) => p | _ => 0 end",
    ),
    waits(
      "A match does not take an entry whose label is elsewhere",
      "case ((a=1, 2) : ?) | (p, a=q) => p | _ => 0 end",
    ),
    /* A more precise type has the entries in other places, where q is no Int. */
    waits(
      "Nor one whose type says another place",
      "let v : (?, Int, ?) = ((a=1, 2, true) : ?) in case v | (p, q, a=r) => q + 1 | _ => 0 end",
    ),
    /* 2782/F88: these gave 1 or 2, and another value or none for a valid fill
       of the hole */
    waits(
      "A cast waits while a hole could be the label it gives",
      "let f = fun (x : (a=Int, ?)) -> x.a in f((1, ?=2) : ?)",
    ),
    waits(
      "Statics gives no label that a hole could be",
      "let x : (?, a=Int) = (?=1, 2) in x.a",
    ),
    waits(
      "A pattern takes no label that a hole could be",
      "let x : (?, a=Int) = (1, a=2) in case x | (?=p, q) => p | _ => 0 end",
    ),
    waits(
      "Two casts do not give a label that one of them waits for",
      "let f = fun (x : (?=?)) -> (x : (a=?)).a in f((a=1) : ?)",
    ),
    /* A constructor says what labels its sum type has, also where it has none of
       them itself. */
    waits(
      "A constructor without an argument waits for the labels of its type",
      sums ++ "let a : O((a=Int)) = N in let b : O((?=Int)) = (a : ?) in b",
    ),
    waits(
      "And one for a label in another variant",
      sums
      ++ "let a : E(Int, (?=Bool)) = L(1) in let b : E(Int, (a=Bool)) = (a : ?) in b",
    ),
    waits(
      "And one of a recursive family",
      sums ++ "let a : M((a=Int)) = Nil in let b : M((?=Int)) = (a : ?) in b",
    ),
    waits(
      "Two are not equal while a hole could give their types different labels",
      sums
      ++ "let a : O((a=Int)) = N in let b : O((?=Int)) = N in (a : ?) == (b : ?)",
    ),
    /* The elements of both lists have one type, whichever comes first. */
    waits(
      "Nor two lists, whose first element may say less than the others",
      lists ++ "[(c : ?), (a : ?)] == [(b : ?)]",
    ),
    waits(
      "And the other way round",
      lists ++ "[(b : ?)] == [(c : ?), (a : ?)]",
    ),
    waits(
      "And in a tuple in the lists",
      lists ++ "[((c : ?), 1), ((a : ?), 1)] == [((b : ?), 1)]",
    ),
    waits(
      "And in lists in them",
      lists ++ "[[(c : ?)], [(a : ?)]] == [[], [(b : ?)]]",
    ),
    gives("false", lists ++ "[(c : ?), (a : ?)] == [(c : ?)]"),
    gives("true", lists ++ "[(c : ?), (a : ?)] == [(a : ?), (c : ?)]"),
    waits(
      "A constructor function waits for the label it is cast to",
      sums
      ++ "let f : (a=Int) -> O((a=Int)) = Got in let u : ? = f in let g : (?=Int) -> O((?=Int)) = u in let v : ? = g in v((a=1))",
    ),
    waits(
      "And one that takes a type",
      "type B(t) = + B(a=t) in let f : poly t -> (a=t) -> B(t) = B in let u : ? = f in let g : poly t -> (?=t) -> B(t) = u in let v : ? = g in v@<Int>((a=1))",
    ),
    /* A type compared with itself has the same hole, and nothing waits. */
    gives("N", sums ++ "let n : O((?=Int)) = N in n"),
    gives("true", sums ++ "let n : O((?=Int)) = N in n == n"),
    gives(
      "1",
      sums
      ++ "let f : O((?=Int)) -> Int = fun o -> case o | N => 1 | Got(_) => 2 end in f(N)",
    ),
    gives(
      "1",
      sums
      ++ "let e : E(Int, (?=Bool)) = L(1) in case e | L(n) => n | _ => 0 end",
    ),
    gives("Got", sums ++ "let g : (?=Int) -> O((?=Int)) = Got in g"),
    gives(
      "Z",
      "type H = (?=Int) in "
      ++ sums
      ++ "let x : E(H, ?) = Z in let y : E(H, Int) = (x : ?) in y",
    ),
    /* One hole in both types agrees with itself, and the entries beside it are
       judged as they are without it. */
    gives(
      "N",
      sums
      ++ "type H = (?=Int) in let x : O(H ... (_=Int, Bool)) = N in let y : O(H ... (Int, Bool)) = x in y",
    ),
    gives(
      "true",
      sums
      ++ "type H = (?=Int) in let x : O(H ... (_=Int, Bool)) = N in let y : O(H ... (Int, Bool)) = N in x == y",
    ),
    gives(
      "N",
      sums ++ "let x : O((?=Int, ?)) = N in let y : O((?=Int, Int)) = x in y",
    ),
    test_case("Two casts that wait for one hole are one cast", `Quick, () =>
      switch (
        result(
          "type H = (?=Int) in let f = fun (x : H ... (_=Int, Bool)) -> (x : (H ... (Int, Bool))) in f((a=1, 2, true) : ?)",
        )
      ) {
      | None => fail("the program has marks")
      | Some(v) =>
        switch (v.term) {
        | Asc({ term: Tuple(_), _ }, _) => ()
        /* a value, or a cast on another */
        | _ => fail(show(v))
        }
      }
    ),
    waits(
      "It waits where the hole could be the label of the entry beside it",
      sums
      ++ "let x : O((?=Int, ?)) = N in let y : O((?, a=Int)) = (x : ?) in y",
    ),
    /* It gives (b=2, a=1), and (a=1, b=2) with the type known. */
    Test_Evaluator_Prelude.known_fault(
      "a fixpoint's pattern puts the entries of its body in its own order",
      () => {
        let raw = "let x : {(a=Int, b=Int)} = fix (p, a=q) -> (a=1, b=2) in x";
        let less = with_unknowns(raw);
        switch (result(without_unknowns(raw)), result(less)) {
        | (Some(expected), Some(actual))
            when String.equal(show(expected), "(a=1, b=2)") =>
          if (Exp.fast_equal(expected, actual)) {
            true;
          } else {
            check(
              bool,
              show(actual),
              true,
              fixpoint_reorders(less, expected, actual),
            );
            false;
          }
        /* A missing value or a wrong baseline would hide a regression. */
        | _ =>
          fail(
            "expected the original tuple with the type known and a value without it",
          )
        };
      },
    ),
    filling_fault(
      "a label filled in a fixpoint pattern can stop a cast",
      "let x : (b=?, ?) = fix (p0, ?=p1) -> ((b=true, true) : ?) in ((a=1) ... x).b",
    ),
    filling_fault(
      "equality with a constructor whose argument gains a label",
      "type O(t) = + N + Got(t) in let x : O((?=Int, ?, ?)) = Got((1, 2, true)) in let u : ? = x in let y : O((?=Int, Int, ?)) = u in (y == Got((1, 2, true)))",
    ),
    /* The exception to filling */
    gives(
      "N",
      sums ++ "let x : O((?=Int)) = N in let y : O((?=Int)) = (x : ?) in y",
    ),
    waits(
      "It waits with the two filled apart",
      sums ++ "let x : O((a=Int)) = N in let y : O((b=Int)) = (x : ?) in y",
    ),
    holds("An arm for one label leaves the values with another", () =>
      coverage(["(a=p)", "(b=q)"], "(b=3)", "?")
    ),
    holds("A wildcard after labeled entries is not redundant", () =>
      coverage(["(a=p, b=q)", "_"], "(c=1, d=2)", "(?, ?)")
    ),
    /* The first is what seed 101 of the law found: its last rule was marked, as if
       the first two had no labels, and ran. */
    test_case(
      "A rule whose labels may not be the value's makes none redundant",
      `Quick,
      () =>
      List.iter(
        [
          (["(b=p, q)", "(p, b=q)", "_"], "(?, ?)", []),
          (["(p, b=q)", "(b=p, q)", "_"], "(?, ?)", []),
          (["(a=p, b=q)", "(c=p, d=q)", "_"], "(?, ?)", []),
          (
            ["(b=p, q, r)", "(p, b=q, r)", "(p, q, b=r)", "_"],
            "(?, ?, ?)",
            [],
          ),
          (["(b=p, q)", "(p, b=q)", "_"], "?", []),
          (["(b=p, q)", "(p, q)", "_"], "(?, ?)", [2]),
          (["(p, q)", "(b=p, q)", "_"], "(?, ?)", [1, 2]),
          (["(b=p, q)", "(p, b=q)", "_"], "(b=Int, Int)", [1, 2]),
        ],
        ~f=((arms, ty, expected)) => {
          let src =
            "fun (x : "
            ++ ty
            ++ ") -> case x"
            ++ String.concat(
                 List.map(arms, ~f=arm => " | " ++ arm ++ " => 0"),
               )
            ++ " end";
          let exp = parse_exp(src);
          check(
            list(int),
            src,
            expected,
            marked_arms(fst(statics(exp)), exp)
            |> List.filter_mapi(~f=(i, marked) => marked ? Some(i) : None),
          );
          List.iter(
            ["(1, 1)", "(1, b=2)", "(b=1, 2)", "(a=1, c=2)", "(1, 2, b=3)"],
            ~f=arg =>
            switch (coverage(arms, arg, ty)) {
            | Holds
            | SaysNothing => ()
            | Fails(message) => fail(message)
            }
          );
        },
      )
    ),
    /* 2782/F144: these had no cast */
    test_case(
      "So does a value in a sum, a recursive or a polymorphic type", `Quick, () =>
      List.iter(
        [
          "type T = (a=Int, b=[T]) in type U = + Box(T) in let v : ? = (1, []) in Box(v)",
          "type U = + Box(poly a -> (x=Int, y=Int)) in let v : ? = typfun a -> (1, 2) in case Box(v) | Box(f) => f@<Int> end",
          "type U = + Box(+ Some((a=Int, b=Int))) in let v : ? = Some((1, 2)) in Box(v)",
          "let v : ? = Some((1, 2)) in type S = + Some((a=Int, b=Int)) in let f = fun (Some(a=p : Int, b=q : Int)) -> p in f(v)",
        ],
        ~f=src =>
        switch (result(src)) {
        | None => failf("`%s` has errors", src)
        | Some(v) =>
          check(bool, src ++ " gives " ++ show(v), true, shows_why(v))
        }
      )
    ),
    PatternWork.lists,
    PatternWork.cons,
    PatternWork.chain,
    /* 2782/F143: these did not end */
    test_case(
      "A stuck if or case as argument is not cast without end", `Quick, () =>
      List.iter(
        [
          "g(if ? then (a=10, b=3) else (a=0, b=0))",
          "g(case ? | 1 => (a=10, b=3) | _ => (a=0, b=0) end)",
        ],
        ~f=call =>
        if (Option.is_none(
              result(
                "let sub = fun (a=x : Int, b=y : Int) -> x - y in let g : ? = sub in "
                ++ call,
              ),
            )) {
          failf("`%s` has errors", call);
        }
      )
    ),
    /* 2782/F147: these stopped without a word, as a tuple of one entry, or one
       without labels around those asked for, was not cast */
    holds("A cast at a call gives the labels asked for further in", () =>
      gives_the_same(
        "1",
        "let f = fun (a=(b=x : Int)) -> x in case map([(b=1)], f) | [x] => x | _ => 0 end",
      )
    ),
    holds("Also in a tuple without labels", () =>
      gives_the_same(
        "3",
        "let f = fun ((a=x : Int), y : Int) -> x + y in case map([(1, 2)], f) | [x] => x | _ => 0 end",
      )
    ),
    test_case(
      "A tuple of one entry shows the labels that it lacks", `Quick, () =>
      List.iter(["[(a=1)]", "[(b=1)]"], ~f=l =>
        switch (
          result(
            "let sub = fun (a=x : Int, b=y : Int) -> x - y in map("
            ++ l
            ++ ", sub)",
          )
        ) {
        | None => failf("%s has errors", l)
        | Some(v) =>
          check(bool, l ++ " gives " ++ show(v), true, shows_why(v))
        }
      )
    ),
    /* The cast goes through, and the call is stuck as before. Such a parameter
       has a mark, and the program runs all the same. */
    test_case(
      "A call that no cast helps ends",
      `Quick,
      () => {
        let is_call = v =>
          switch (Exp.strip_wrappers(v).term) {
          | Ap(_, _, arg) => !shows_why(arg)
          | _ => false
          };
        List.iter(
          [
            "let f = fun (a=1, b=y : Int) -> y in let g : ? = f in g((a=2, b=3))",
            "let f = fun (a=1, b=h : (Int -> Int)) -> h(1) in let g : ? = f in g((a=2, b=fun x -> x))",
            "let f = fun (a=[1]) -> 0 in let g : ? = f in g([2])",
          ],
          ~f=src => {
            let v = evaluate(snd(statics(parse_exp(src))));
            check(bool, src ++ " gives " ++ show(v), true, is_call(v));
          },
        );
      },
    ),
    /* 2782/F145: the hole was given a label, by which the rest was placed or
       cast: the first gave a value, and the others failed, or put one label into
       another. With the label written in they give a value. */
    test_case(
      "A partial application with a label hole waits for the label",
      `Quick,
      () => {
        let sub = "let sub = fun (a=x : Int, b=y : Int) -> x - y in ";
        List.iter(
          [
            ("let f = fun (p : (?, ?)) -> p in f(1, ?=_)(2)", ["b"]),
            (sub ++ "sub(a=1, ?=_)(b=2)", ["b"]),
            (sub ++ "sub(a=1, ?=_)(2)", ["b"]),
            (
              "let f = fun (a=x : Int, ?=y : Int) -> x + y in f(a=1, _)(b=2)",
              ["b"],
            ),
            (sub ++ "sub(?=1, _)(a=3)", ["b"]),
            (sub ++ "sub(?=1, _)(3)", ["a", "b"]),
            (sub ++ "let g : ? = sub(?=1, _) in g(3)", ["a", "b"]),
          ],
          ~f=((src, labels)) => {
            switch (result(src)) {
            | None => failf("`%s` has errors", src)
            | Some(v) =>
              let rec waits = v =>
                switch (Exp.strip_wrappers(v).term) {
                | Asc(v, _) => waits(v)
                | Ap(_, { term: DeferredAp(_), _ }, arg) =>
                  Option.is_some(same_value(~holes=false, arg, arg))
                | _ => false
                };
              check(bool, src ++ " gives " ++ show(v), true, waits(v));
            };
            List.iter(
              labels,
              ~f=label => {
                let filled =
                  Str.global_replace(
                    Str.regexp_string("?="),
                    label ++ "=",
                    src,
                  );
                switch (result(filled)) {
                | None => failf("`%s` has errors", filled)
                | Some(v) =>
                  if (Option.is_none(same_value(~holes=false, v, v))) {
                    failf("`%s` gives %s", filled, show(v));
                  }
                };
              },
            );
          },
        );
      },
    ),
  ]
  @ law(
      "A let demands labels left open by its value's type",
      ~count=40,
      ~enough=40,
      ~print=Fn.id,
      open_let,
      soundness,
    ),
);
