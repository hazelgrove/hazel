/* A client of a printed module must see the same exports and values.
   A check of syntax alone cannot distinguish two meanings of one name.
   Give the member the very name in the definition we move under it. */
open Haz3lcore;
open Language;
open Test_ShownReadsBack;

type collision =
  | Value
  | Constructor
  | Departing
  | Type;

type draw = {
  program: string,
  /* A ground observation. Type checking it also distinguishes e.g.
     an identity on Int from a polymorphic one. */
  use: string,
  collision,
  quantifiers: bool,
};

let draws = {
  open QCheck.Gen;
  let* n = map(Int.to_string, int_range(2, 9));
  let* x = oneof_list(["f", "g", "z", "id", "x'"]);
  let* name = oneof_list(["T", "M", "R", "T1"]);
  let* a = oneof_list(["a", "t", "z", "t1"]);
  let* other = bool;
  let* quantifiers = bool;
  let* path = oneof_list(["$M", "Alias", "$M.Inner"]);
  let inner = String.is_suffix(path, ~suffix=".Inner");
  let sum = "{ type T = + C(Int) }";
  let here =
    "module $M = "
    ++ (inner ? "{module Inner=" ++ sum ++ "}" : sum)
    ++ " in "
    ++ (String.equal(path, "Alias") ? "module Alias=$M in " : "");
  let outside = other ? "module $M={type T=+ C(Bool)} in " : "";
  let observe_c = "case Q | C(n) => n end";
  /* A template repeats a name at the two sites that are to collide.
     The client exercises each name in the namespace where it belongs. */
  let+ (collision, program, use) =
    oneof_list([
      (
        Value,
        "let $x = fun (i:Int) -> string_of_int(i) in { let string_of_int = $n; let $x = $x }",
        "(Q.string_of_int, Q.$x(1))",
      ),
      other
        ? (
          Value,
          "let f = fun (s:String) -> string_length(s) in { let string_length = ($x=f) }",
          "Q.string_length.$x(\"abc\")",
        )
        : (
          Value,
          "let f = fun (s:String) -> string_length(s) in { let string_length = f }",
          "Q.string_length(\"abc\")",
        ),
      (
        Value,
        "let y = $n in let f = fun (i:Int) -> i+y in { let y = 1; let $x = f }",
        "(Q.y, Q.$x(1))",
      ),
      (
        Value,
        "module $M = fun (i:Int) -> if i <= 0 then $n else $M(i-1) in $M",
        "Q(2)",
      ),
      (
        Departing,
        outside ++ "let v=(" ++ here ++ path ++ ".C($n)) in v",
        observe_c,
      ),
      (
        Departing,
        "let make=fun (m:{type T=+ C(Int)}) -> m.C($n) in "
        ++ here
        ++ "make("
        ++ path
        ++ ")",
        observe_c,
      ),
      (
        Departing,
        "let v=(module $M={type T(a)=+ C(a)} in $M.C@<Int>($n)) in "
        ++ outside
        ++ "v",
        observe_c,
      ),
      (
        Constructor,
        "let f = fun (i:Int) -> None in { module None = { let x = $n }; let $x = f }",
        "(Q.None.x, Q.$x(1))",
      ),
      (
        Constructor,
        "let f = fun (i:Int) -> Some"
        ++ (other ? "@<Int>" : "")
        ++ "(i) in { module Some = $n; let $x = f }",
        "(Q.Some, Q.$x(1))",
      ),
      (
        Constructor,
        "type S = + $M in let f = fun (i:Int) -> $M in { module $M = $n; let $x = f }",
        "(Q.$M, Q.$x(1))",
      ),
      (
        Type,
        "let g = fun (v:$a) -> v in { type $a = Int; let $x = g }",
        "Q.$x@<Bool>(true)",
      ),
      (
        Type,
        "let f : $a -> { let $x : $a; type $a = Int } = fun (v:$a) -> { let $x = v; type $a = Int } in f",
        "Q@<Bool>(true).$x",
      ),
      (
        Type,
        "type R = { module $M : R; type T = [$M.T] } in fun (v : R..T) -> v",
        "Q([])",
      ),
      (
        Type,
        "type F = abs a -> { type $M = Bool; let $x : a } in fun (m : rec $M -> F($M)) -> m.$x.$x",
        "type F = abs a -> { type $M = Bool; let $x : a } in type S = rec $M -> F($M) in let q : S -> S = Q in $n",
      ),
      (
        Type,
        "fun (m : { module $M : { type T = Int }; module N : { type $M = Bool; let v : $M.T; let w : $M } }) -> m",
        "let m = Q({ module $M = { type T = Int }; module N = { type $M = Bool; let v = $n; let w = true } }) in (m.N.v, m.N.w)",
      ),
      (
        Type,
        "type F=abs a->{module $M:{type T=Bool}; let $x:a} in fun (m:{module $M : {type T = Int}; module N:F($M.T); let check:$M.T -> Int}) -> m.check(m.N.$x)",
        "Q({module $M={type T=Int}; module N={module $M={type T=Bool};let $x=$n};let check=fun (v:Int) -> v+1})",
      ),
      (
        Type,
        "fun (m : { module $M : poly a -> Int -> { type T = a }; module N : { type $M = Bool; let v : $M@<$M>($n).T } }) -> m",
        "let m = Q({ module $M = typfun a -> fun (_:Int) -> { type T = a }; module N = { type $M = Bool; let v = true } }) in m.N.v",
      ),
    ]);
  let fill = text =>
    List.fold(
      [("$n", n), ("$x", x), ("$M", name), ("$a", a)],
      ~init=text,
      ~f=(text, (pattern, with_)) =>
      String.substr_replace_all(text, ~pattern, ~with_)
    );
  {
    program: fill(program),
    use: fill(use),
    collision,
    quantifiers,
  };
};

let checked = source => {
  let written = AtOnce.exp(source);
  let (info, elab) = StandaloneProgram.statics_and_elab(written);
  switch (ErrorPrint.all(info)) {
  | [] => (written, info, elab)
  | errors =>
    QCheck.Test.fail_reportf(
      "Errors reading\n%s\n%s",
      source,
      String.concat(~sep="\n", errors),
    )
  };
};
/* The reader knows what the client expects, independently of the
   constructor's spelling. After its declaration goes out of scope,
   the expected sum supplies a bare constructor as for a local type. */
let observe = (collision, use, text) => {
  let source =
    switch (collision) {
    | Departing => "module Q : + C(Int) = (" ++ text ++ ") in " ++ use
    | _ => client(use, text)
    };
  let (_, info, e) = checked(source);
  switch (at(Finished, (info, e))) {
  | None => QCheck.Test.fail_reportf("The client did not finish on\n%s", text)
  | Some(answer) => ReadBack.shown_text(shown_with(), answer)
  };
};

let law = {
  let values = QuickAndSlow.aim(~minimum=1, "value collisions");
  let types = QuickAndSlow.aim(~minimum=1, "type collisions");
  let constructors = QuickAndSlow.aim(~minimum=1, "constructor collisions");
  let departing =
    QuickAndSlow.aim(~minimum=1, "constructors leaving their module");
  let stepped = QuickAndSlow.aim(~minimum=1, "steps");
  let sampled = QuickAndSlow.aim(~minimum=1, "samples");
  let holds = ({ program, use, collision, quantifiers }) => {
    QuickAndSlow.reach(
      switch (collision) {
      | Value => values
      | Type => types
      | Constructor => constructors
      | Departing => departing
      },
    );
    let (written, info, elab) = checked(program);
    let expected = observe(collision, use, program);
    let display = shown_with(~casts=true, ~quantifiers, ());
    let visit = e => {
      ignore(ReadBack.reads_back(display, e));
      ignore(ReadBack.hides_only_what_is_switched_off(display, e));
      let text = ReadBack.shown_text(display, e);
      let got = observe(collision, use, text);
      if (!String.equal(expected, got)) {
        QCheck.Test.fail_reportf(
          "Expected %s, got %s in\n%s",
          expected,
          got,
          client(use, text),
        );
      };
    };
    let probe = (s: Sample.t) => {
      QuickAndSlow.reach(sampled);
      let ctx = ExpToSegment.context_at(s.syntax_id, info);
      let shown = ReadBack.shown_program(~ctx, display, s.value);
      let closed = Substitution.in_exp(Environment.empty, s.value);
      if (!
            Printed.equal.exp(
              shown,
              ReadBack.shown_program(~ctx, display, closed),
            )) {
        QCheck.Test.fail_reportf(
          "A probe lost a binding in\n%s",
          ReadBack.text_in(ctx, display, s.value),
        );
      };
      ignore(ReadBack.reads_back(~ctx, display, s.value));
      let settings = {
        ...ExpToSegment.Settings.of_core(~inline=true, CoreSettings.off),
        show_unknown_as_hole: false,
        show_implicit_quantifiers: false,
      };
      /* A fold is part of the presentation. As for shown_text, take
         it off before applying the display a second time. */
      ignore(
        ReadBack.reads_back(
          ~ctx,
          ~print=
            (_, e) =>
              ProbeText.format_value(
                ~ctx,
                ~max_length=20000,
                ReadBack.without_projectors(e),
              ),
          settings,
          DHExp.strip_ascriptions(s.value),
        ),
      );
    };
    visit(elab);
    let rec steps = (left, e) => {
      if (left == 0) {
        QCheck.Test.fail_report("The stepper did not finish");
      };
      /* Every step is read back in a full run, and every third in a quick one. */
      if (!QuickAndSlow.is_quick_run || left % 3 == 0) {
        visit(e);
      };
      let next = after_steps(1, e);
      if (!phys_equal(next, e)) {
        QuickAndSlow.reach(stepped);
        steps(left - 1, next);
      };
    };
    steps(100, Substitution.in_exp(Builtins.env_init, elab));
    let eval_info =
      Test_Evaluator_Prelude.eval_info_with_probes(
        {
          all: true,
          own: [],
        },
        written,
        info,
      );
    switch (
      Evaluator.evaluate_and_limit(
        ~step_limit=20000,
        ~env=Builtins.env_init,
        ~eval_info,
        elab,
      )
    ) {
    | LimitedCompleted((result, state)) =>
      visit(result);
      let ctx = ExpToSegment.result_context(written, info);
      ignore(ReadBack.reads_back(~ctx, display, result));
      EvaluatorState.get_probes(state)
      |> Util.Id.Map.data
      |> List.concat
      |> List.iter(~f=probe);
    | StepLimitExceeded =>
      QCheck.Test.fail_report("The evaluator did not finish")
    };
    true;
  };
  QuickAndSlow.law(
    ~quick=1,
    ~count=60,
    ~parts=12,
    ~aims=[values, types, constructors, departing, stepped, sampled],
    "Every step, result and probe reads back with the same bindings",
    QCheck.make(
      ~print=
        ({ program, use, quantifiers, _ }) =>
          client(use, program)
          ++ "\nquantifiers "
          ++ Bool.to_string(quantifiers),
      draws,
    ),
    holds,
  );
};
/* Copying a function freshens the individual occurrences, but
   a path in its body must still find its own parameter. */
let copied_receiver = () =>
  List.iter(
    [
      ("let f=fun (m:{type T=+ C(Int)}) -> m.C(1) in let g=f in g", "m.C(1)"),
      (
        "let f=fun (n:Int) -> (module m={type T=+ C(Int)} in m.C(n)) in f",
        "m.C(n)",
      ),
    ],
    ~f=((src, name)) => {
      let (_, info, elab) = checked(src);
      List.iter(
        [Stepped(2), Finished],
        ~f=moment => {
          let result = Option.value_exn(at(moment, (info, elab)));
          let text = ReadBack.shown_text(shown_with(), result);
          Alcotest.(check(bool))(
            text,
            true,
            String.is_substring(text, ~substring=name),
          );
          ignore(checked(text));
        },
      );
    },
  );

let check_call = ((src, expected, scope)) => {
  let (written, info, elab) = checked(src);
  let result = Option.value_exn(at(Finished, (info, elab)));
  let ctx = ExpToSegment.result_context(written, info);
  let text = ReadBack.text_in(ctx, shown_with(~casts=true, ()), result);
  Alcotest.(check(bool))(
    text,
    true,
    String.is_substring(text, ~substring=expected),
  );
  ignore(checked(scope ++ text));
};

/* A call can have one name in the enclosing module and the other
   in the signature below it. Only the captured root can move. */
let calls_in_signatures = () =>
  List.iter(
    [
      (
        "{ let m = {}; let g = fun (v : { module f : {} -> { type T }; let x : f(m).T }) -> 1 }",
        "f(m).T",
        "",
      ),
      (
        "{ module m = {}; let g = fun (v : { module f : {} -> { type T }; let x : f(m).T }) -> 1 }",
        "f(m).T",
        "",
      ),
      (
        "let h=fun(i:Int)->{ let m = {}; let g = fun (v : { module f : {} -> { type T }; let x : f(m).T }) -> 1 } in h(1)",
        "f(m).T",
        "",
      ),
      (
        "{ let (m,n)=({},{}); let g = fun (v : { module f : {} -> { type T }; let x : f(m).T; let y:f(n).T }) -> 1 }",
        "f(n).T",
        "",
      ),
      (
        "{ module M={}; let g = fun (v : { module f : {} -> { type T }; let x : f(M).T }) -> 1 }",
        "f(M).T",
        "",
      ),
      (
        "module m = {} in let mk = fun (_ : Int) -> fun (v : { module f : {} -> { type T }; let x : f(m).T }) -> 1 in { module m = {}; let g = mk(0) }",
        "f(m').T",
        "module m = {} in ",
      ),
      (
        "module M = {} in let mk = fun (_ : Int) -> fun (v : { module f : {} -> { type T }; let x : f(M).T }) -> 1 in { module M = {}; let g = mk(0) }",
        "f(m).T",
        "module M = {} in ",
      ),
    ],
    ~f=check_call,
  );

let receiver_at_probe = () =>
  List.iter(
    [
      (
        "let f=fun (m:{type T=+ C(Int)}) -> ^^probe(m.C(2)) in module M={type T=+ C(Int)} in f(M)",
        "m.C(2)",
      ),
      (
        "let v=(module M={type T=+ C(Int)} in ^^probe(M.C(1))) in module M={type T=+ C(Bool)} in v",
        "M.C(1)",
      ),
      (
        "let v=(module M={type T=+ C(Int)} in M.C(1)) in module M={type T=+ C(Bool)} in ^^probe(v)",
        "C(1)",
      ),
    ],
    ~f=((src, name)) =>
    Alcotest.(check(string))(
      src,
      name,
      Test_ImplicitQuantificationDisplay.probe_text_value(src),
    )
  );
let tests = (
  "Module display",
  [
    Alcotest.test_case(
      "A displayed call keeps the roots bound inside its signature",
      `Quick,
      calls_in_signatures,
    ),
    Alcotest.test_case(
      "A probe sees the names at its own expression",
      `Quick,
      receiver_at_probe,
    ),
    Alcotest.test_case(
      "A path still names its binder after copying",
      `Quick,
      copied_receiver,
    ),
    ...law,
  ],
);
