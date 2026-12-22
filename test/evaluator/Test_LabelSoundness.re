/* Statics, casts, extension, projection and matching tell the same story
   about the labels of tuple entries. Small programs over labeled, unlabeled,
   `_` and unknown-label entries check two laws:

   - Soundness: a program without marks ends in a value of its type, or shows
     why not: a failed cast, or a label that is still a hole.
   - Coverage: an arm marked Redundant never gives the result.

   `?` as a type promises nothing, so neither does the first law: projecting
   from it is checked only as the program runs. */
open Alcotest;
open Language;
open Test_Statics_Prelude;
module Gen = QCheck.Gen;

let evaluate = (elab: Exp.t): Exp.t =>
  fst(Evaluator.evaluate(~env=Builtins.env_init, elab));

let rec has_type = (v: Exp.t, ty: Typ.t): bool =>
  switch (Typ.term_of(ty)) {
  | Unknown(_) => true
  | Atom(cls) =>
    switch (Exp.strip_wrappers(v).term) {
    | Atom(atom) => Atom.equal_cls(Atom.cls_of_t(atom), cls)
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

/* Whether a result shows a cast that failed or a label that is a hole */
let shows_why = (d: Exp.t): bool => {
  let found = ref(false);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (Exp.term_of(e)) {
          | Asc(_) => found := true
          | Tuple(es) when List.exists(es, ~f=TupleEntry.label_unknown) =>
            found := true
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
        ~settings={
          ...ExpToSegment.Settings.of_core(~inline=true, CoreSettings.on),
          show_ascriptions: true,
        },
        d,
      ),
    )
  );

type verdict =
  | Marked
  | Holds
  | Fails(string);

let soundness = (src: string): verdict => {
  let exp = parse_exp(src);
  let (map, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
  switch (errors(map)) {
  | [_, ..._] => Marked
  | [] =>
    let ty =
      switch (synthesized_type(~normalize=true, map, exp)) {
      | Some(ty) => ty
      | None => Alcotest.failf("no type for `%s`", src)
      };
    let result = evaluate(elab);
    has_type(result, ty) || shows_why(result)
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

/* The arms are numbered: arm i gives i */
let coverage = (arms: list(string), arg: string, ty: string): verdict => {
  let src =
    Printf.sprintf(
      "let f = fun (x : %s) -> case x %s end in f(%s : ?)",
      ty,
      String.concat(
        ~sep=" ",
        List.mapi(arms, ~f=(i, arm) => Printf.sprintf("| %s => %d", arm, i)),
      ),
      arg,
    );
  let exp = parse_exp(src);
  let (map, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
  let is_redundant =
    fun
    | Mark.Redundant => true
    | _ => false;
  if (List.exists(errors(map), ~f=((_, marks)) =>
        !List.for_all(marks, ~f=is_redundant)
      )) {
    Marked;
  } else {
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
                    List.exists(Info.marks_of(info), ~f=is_redundant)
                  | None => false
                  }
                )
            | _ => ()
            };
            continue(e);
          },
        exp,
      );
    let result = evaluate(elab);
    let runs = i =>
      switch (Exp.strip_wrappers(result).term) {
      | Atom(Int(n)) => Bigint.equal(n, Bigint.of_int(i))
      | _ => false
      };
    switch (List.findi(redundant^, ~f=(i, marked) => marked && runs(i))) {
    | Some((i, _)) =>
      Fails(
        Printf.sprintf("`%s` marks arm %d Redundant, and runs it", src, i),
      )
    | None => Holds
    };
  };
};

let pick = Gen.oneof_list;
let weighted = Gen.oneof_list_weighted;
let ( let* ) = Gen.(>>=);

let label =
  weighted([(4, "a="), (3, "b="), (2, "_="), (1, "?="), (4, "")]);

/* An entry: the label as written, and a value */
let entries: Gen.t(list((string, string))) = {
  let entry = {
    let* l = label;
    let* v = pick(["1", "true"]);
    Gen.return((l, v));
  };
  let* n = weighted([(1, 1), (5, 2), (1, 3)]);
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

/* A type that may be the entries' or miss them: mostly it knows less */
let type_near = (es: list((string, string))): Gen.t(string) => {
  let entry = ((l, v)) => {
    let* l' = label;
    let* l = weighted([(5, l), (2, ""), (2, l')]);
    let known = String.equal(v, "true") ? "Bool" : "Int";
    let* ty = weighted([(8, known), (6, "?"), (1, "(?)")]);
    Gen.return((l, ty));
  };
  let* tys = Gen.flatten_list(List.map(es, ~f=entry));
  weighted([
    (
      6,
      switch (tys) {
      | [("", ty)] => written([("_=", ty)])
      | _ => written(tys)
      },
    ),
    (1, "?"),
  ]);
};

let pattern_near = (es: list((string, string))): Gen.t(string) => {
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

/* What a program does with x, a tuple of the entries */
let body = (es: list((string, string))): Gen.t(string) => {
  let* l = pick(["a", "b"]);
  let* other = entries;
  let* ty = type_near(es);
  let* pat = pattern_near(es);
  let* default = pick(["0", "false"]);
  let* e =
    weighted([
      (2, "x"),
      (3, written(other) ++ " ... x"),
      (3, "x ... " ++ written(other)),
      (3, "x : " ++ ty),
      (2, Printf.sprintf("case x | %s => p0 | _ => %s end", pat, default)),
    ]);
  weighted([(2, e), (3, "(" ++ e ++ ")." ++ l)]);
};

let program: Gen.t(string) = {
  let* es = entries;
  let* ty = type_near(es);
  let* body = body(es);
  let v = written(es);
  pick([
    Printf.sprintf("let x : %s = %s in %s", ty, v, body),
    Printf.sprintf("let x : %s = (%s : ?) in %s", ty, v, body),
    Printf.sprintf("let f = fun (x : %s) -> %s in f(%s : ?)", ty, body, v),
  ]);
};

let arms: Gen.t((list(string), string, string)) = {
  let* es = entries;
  let* ty = type_near(es);
  let* p1 = pattern_near(es);
  let* p2 = pattern_near(es);
  Gen.return(([p1, p2, "_"], written(es), ty));
};

/* The law on random programs, of which at least [enough] have to be free of
   marks: those with marks say nothing */
let law = (name, ~count, ~enough, ~print, gen, verdict) => {
  let checked = ref(0);
  let (name, speed, run) =
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Quick,
      QCheck.Test.make(~name, ~count, QCheck.make(~print, gen), input =>
        switch (verdict(input)) {
        | Marked => true
        | Holds =>
          checked := checked^ + 1;
          true;
        | Fails(message) => QCheck.Test.fail_report(message)
        }
      ),
    );
  test_case(
    name,
    speed,
    () => {
      run();
      check(
        bool,
        Printf.sprintf("%d of %d programs had no marks", checked^, count),
        true,
        checked^ >= enough,
      );
    },
  );
};

/* The programs that showed the laws to be broken; each has to be free of
   marks, or it would say nothing */
let holds = (name, verdict) =>
  test_case(name, `Quick, () =>
    switch (verdict()) {
    | Holds => ()
    | Marked => fail("the program has marks")
    | Fails(message) => fail(message)
    }
  );

let tests = (
  "LabelSoundness",
  [
    law(
      "A program without marks gives a value of its type or shows why not",
      ~count=1500,
      ~enough=300,
      ~print=Fn.id,
      program,
      soundness,
    ),
    law(
      "An arm marked Redundant never runs",
      ~count=700,
      ~enough=150,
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
    holds("An unlabeled value gets the labels of the type it is cast to", () =>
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
    holds("An arm for one label leaves the values with another", () =>
      coverage(["(a=p)", "(b=q)"], "(b=3)", "?")
    ),
    holds("A wildcard after labeled entries is not redundant", () =>
      coverage(["(a=p, b=q)", "_"], "(c=1, d=2)", "(?, ?)")
    ),
  ],
);
