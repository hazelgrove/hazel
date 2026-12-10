/* hazel-jit (^ticket(694)) agrees with the interpreter: each program is elaborated as the evaluator's tests do, run by the
   interpreter, compiled by HazelJit and run as JS, and the two values compared shape by shape (numbers by value, a float
   within a relative 1e-9; lists, tuples, labels and constructors by structure; a function only as a function). And a term
   with a form hazel-jit does not compile says why, rather than compiling wrongly. (The jit's own tests, for dev: those of
   trial/794-games-aot that need no livelit; every evaluator test is also run through the jit, Test_HazelJit_Agree's
   sweep.) */

open Alcotest;
open Language;
open Js_of_ocaml;
/* (structural comparisons of strings, floats and options throughout: as dev's Test_FastParse) */
open Poly;

let elaborate = Test_Evaluator_Prelude.elaborate;
let parse_exp = Test_Evaluator_Prelude.parse_exp;

/* (the comparison, run_js and agree: Test_HazelJit_Agree, shared with the evaluator tests' sweep, ^ticket(756)) */
include Test_HazelJit_Agree;

/* (^ticket(915), trial/915-cells-syntax) a program read as the hazeljs library reads it: FastParse (the menhir parser,
   its tokens woven into tiles) and MakeTerm; the action syntax (let x <- m in e, a[i], :=) comes this way */
let parse_fast = (src: string): Exp.t =>
  switch (Haz3lcore.FastParse.of_text(~root=Exp, src)) {
  | Some(seg) => Haz3lcore.MakeTerm.go(seg).term
  | None =>
    fail(
      "the fast parser bails: "
      ++ Option.value(Haz3lcore.FastParse.bail_note^, ~default="no note"),
    )
  };

let agrees_term = (term: Exp.t) => {
  let elab = elaborate(term);
  let expected = Test_Evaluator_Prelude.evaluate(elab);
  let clip = js =>
    String.length(js) > 4000
      ? String.sub(js, ~pos=0, ~len=4000) ++ " ..." : js;
  switch (HazelJit.try_compile(~env=Builtins.env_init, elab)) {
  | Error(reason) => fail("not compiled: " ++ reason)
  | Ok(js_src) =>
    switch (run_js(HazelJit.Runtime.source, js_src)) {
    /* (^ticket(759)) both stop at the same error: the compiled run at an invalid operation, the interpreter's stuck at it */
    | exception (Js_error.Exn(e))
        when
          switch (invalid_of(Js_error.message(e))) {
          | Some(err) => stuck_at(expected, err)
          | None => false
          } =>
      ()
    | exception (Js_error.Exn(e)) =>
      fail(
        "the compiled JS threw: "
        ++ Js_error.message(e)
        ++ "\nthe interpreter: "
        ++ clip(Exp.show(expected))
        ++ "\n"
        ++ clip(js_src),
      )
    | got =>
      switch (agree(expected, got)) {
      | None => ()
      | Some(diff) =>
        fail(
          "differs from the interpreter: "
          ++ diff
          ++ "\nthe compiled JS: "
          ++ clip(js_src),
        )
      }
    }
  };
};
let agrees = src => agrees_term(parse_exp(src));
let agreement = (name, src) => test_case(name, `Quick, () => agrees(src));
let agreement_fast = (name, src) =>
  test_case(name, `Quick, () => agrees_term(parse_fast(src)));

/* (^ticket(769)) a term as text short enough to read in a CI log: its annotations gone, its spaces folded */
let compact = (e: Exp.t): string => {
  let s = Exp.show(e);
  let s =
    Str.global_replace(
      Str.regexp(
        "annotation =[ \n]*{ ids = <opaque>; secondary = (\\[\\], \\[\\]); incomplete = \\[\\];[ \n]*lexeme = [^}]*}",
      ),
      "",
      s,
    );
  let s = Str.global_replace(Str.regexp("[ \n]+"), " ", s);
  let s = Str.global_replace(Str.regexp_string("{ term = "), "", s);
  String.length(s) > 900 ? String.sub(s, ~pos=0, ~len=900) ++ "..." : s;
};

/* (the action syntax's own answers, without the jit, are Test_Evaluator_Act's, in the language's PR) */

/* (^ticket(766)) mixed mode: the program rewritten, the functions named compiled, and its answer the interpreter's alone;
   ~fell_back, whether some call went back to the interpreter */
let mixed = (~fell_back=false, name, src, names) =>
  test_case(
    name,
    `Quick,
    () => {
      let elab = elaborate(parse_exp(src));
      let expected = Test_Evaluator_Prelude.evaluate(elab);
      let rewritten = HazelJitMixed.rewrite(elab);
      check(
        list(string),
        "compiled (not: "
        ++ String.concat(
             ~sep="; ",
             List.map(HazelJitMixed.not_compiled^, ~f=((f, why)) =>
               f ++ ", " ++ why
             ),
           )
        ++ ")",
        names,
        HazelJitMixed.compiled_names^,
      );
      let fell_before = HazelJitMixed.fallbacks^;
      let got = Test_Evaluator_Prelude.evaluate(rewritten);
      check(
        bool,
        "the interpreter's answer: "
        ++ compact(expected)
        ++ "\nmixed: "
        ++ compact(got),
        true,
        same_value(expected, got),
      );
      check(
        bool,
        "a call fell back",
        fell_back,
        HazelJitMixed.fallbacks^ > fell_before,
      );
    },
  );

/* (Cyrus's review of #2859) mixed mode's answer the interpreter's, whatever it compiled */
let mixed_agrees = (name, src) =>
  test_case(
    name,
    `Quick,
    () => {
      let elab = elaborate(parse_exp(src));
      let expected = Test_Evaluator_Prelude.evaluate(elab);
      let got = Test_Evaluator_Prelude.evaluate(HazelJitMixed.rewrite(elab));
      check(
        bool,
        "the interpreter's answer: "
        ++ compact(expected)
        ++ "\nmixed: "
        ++ compact(got),
        true,
        same_value(expected, got),
      );
    },
  );

let not_compiled = (name, src, reason) =>
  test_case(name, `Quick, () =>
    switch (
      HazelJit.try_compile(
        ~env=Builtins.env_init,
        elaborate(parse_exp(src)),
      )
    ) {
    | Ok(js) => fail("compiled, but should not be: " ++ js)
    | Error(r) => check(string, "the reason", reason, r)
    }
  );

/* the Petri net rule of ^report(43), its modules written as lets (hazel-jit does not compile modules yet) */

let petri = {|
type Arc = (place = Int, weight = Int) in
type Transition = (name = String, inputs = [Arc], outputs = [Arc]) in
type Net = (marking = [Int], transitions = [Transition], draw = Float) in
type Event = + Fire(Int) + Step in
type Cmd = + Done + Take(Int, Int, Cmd) + Put(Int, Int, Cmd) + Say(String, Cmd) in
let nth = fun (xs, i) : ([Int], Int) ->
  case xs | [] => 0 | x :: rest => if i == 0 then x else nth(rest, i - 1) end in
let len = fun xs : [Int] -> case xs | [] => 0 | _ :: rest => 1 + len(rest) end in
let pick = fun (ts, i) : ([Transition], Int) ->
  case ts | [] => None | t :: rest => if i == 0 then Some(t) else pick(rest, i - 1) end in
let has = fun (m, arcs) : ([Int], [Arc]) ->
  case arcs | [] => true | a :: rest => nth(m, a.place) >= a.weight && has(m, rest) end in
let enabled = fun (m, t) : ([Int], Transition) -> has(m, t.inputs) in
let ready = fun (m, ts, i) : ([Int], [Transition], Int) ->
  case ts | [] => [] | t :: rest =>
    if enabled(m, t) then i :: ready(m, rest, i + 1) else ready(m, rest, i + 1) end in
let takes = fun (arcs, k) : ([Arc], Cmd) ->
  case arcs | [] => k | a :: rest => Take(a.place, a.weight, takes(rest, k)) end in
let puts = fun (arcs, k) : ([Arc], Cmd) ->
  case arcs | [] => k | a :: rest => Put(a.place, a.weight, puts(rest, k)) end in
let fire = fun t : Transition -> Say(t.name, takes(t.inputs, puts(t.outputs, Done))) in
let fire_at = fun (n, i) : (Net, Int) ->
  case pick(n.transitions, i)
  | None => Say("there is no transition " ++ string_of_int(i), Done)
  | Some(t) => if enabled(n.marking, t) then fire(t) else Say(t.name ++ " cannot fire now", Done)
  end in
let on_event = fun (n, e) : (Net, Event) ->
  case e
  | Fire(i) => fire_at(n, i)
  | Step =>
    let r = ready(n.marking, n.transitions, 0) in
    let k = len(r) in
    if k == 0 then Say("deadlock: nothing can fire", Done)
    else fire_at(n, nth(r, int_of_float(n.draw *. float_of_int(k))))
  end in
let a = fun p : Int -> (place = p, weight = 1) in
let net = (marking = [1, 0, 1, 0, 1], transitions = [
  (name = "enter1", inputs = [a(0), a(4)], outputs = [a(1)]),
  (name = "leave1", inputs = [a(1)], outputs = [a(0), a(4)]),
  (name = "enter2", inputs = [a(2), a(4)], outputs = [a(3)]),
  (name = "leave2", inputs = [a(3)], outputs = [a(2), a(4)])], draw = 0.7) in
(on_event(net, Fire(0)), on_event(net, Fire(1)), on_event(net, Step), on_event(net, Fire(9)))
|};

/* each run's reading, as one line of JSON, for ^report(45)'s data */

let rec same = (a: Exp.t, b: Exp.t): option(string) => {
  let differ = what =>
    Some(what ++ ":\n  want " ++ Exp.show(a) ++ "\n  got  " ++ Exp.show(b));
  let rec items = (e: Exp.t): option(list(Exp.t)) =>
    switch (Exp.term_of(e)) {
    | Parens(e) => items(e)
    | ListLit(es) => Some(es)
    | Cons(h, t) => Option.map(items(t), ~f=rest => [h, ...rest])
    | _ => None
    };
  let all = (xs, ys) =>
    List.length(xs) != List.length(ys)
      ? differ("lengths")
      : List.fold2_exn(xs, ys, ~init=None, ~f=(acc, x, y) =>
          acc == None ? same(x, y) : acc
        );
  switch (Exp.term_of(a), Exp.term_of(b)) {
  | (Parens(a), _) => same(a, b)
  | (_, Parens(b)) => same(a, b)
  | (Atom(Int(m)), Atom(Int(n))) =>
    Bigint.equal(m, n) ? None : differ("ints")
  | (Atom(Float(x)), Atom(Float(y))) =>
    Float.abs(x -. y) <= 1e-9
    *. Float.max(1., Float.abs(x))
    || Float.is_nan(x)
    && Float.is_nan(y)
      ? None : differ("floats")
  | (Atom(Bool(x)), Atom(Bool(y))) => x == y ? None : differ("bools")
  | (Atom(String(x)), Atom(String(y))) => x == y ? None : differ("strings")
  | (ListLit(_) | Cons(_), ListLit(_) | Cons(_)) =>
    switch (items(a), items(b)) {
    | (Some(xs), Some(ys)) => all(xs, ys)
    | _ => differ("lists")
    }
  | (Tuple(xs), Tuple(ys)) => all(xs, ys)
  | (TupLabel(l1, x), TupLabel(l2, y)) =>
    switch (Exp.term_of(l1), Exp.term_of(l2)) {
    | (Label(m), Label(n)) when m == n => same(x, y)
    | _ => differ("labels")
    }
  | (Constructor(m, _), Constructor(n, _)) =>
    m == n ? None : differ("constructors")
  /* a function only as a function: what it does is checked by applying it (a handler, below) */
  | (Fun(_) | FixF(_) | Closure(_), Fun(_) | FixF(_) | Closure(_)) => None
  | (
      Ap(Forward, {term: Constructor(m, _), _}, x),
      Ap(Forward, {term: Constructor(n, _), _}, y),
    ) =>
    m == n ? same(x, y) : differ("constructors")
  | _ => differ("forms")
  };
};

/* A program's value, by the interpreter and by its compiled JS carried back (HazelJitValue.of_js, by the compiled
   term's types), the same */
let comes_back = (name, src) =>
  test_case(
    name,
    `Quick,
    () => {
      let elab = elaborate(parse_exp(src));
      let expected = Test_Evaluator_Prelude.evaluate(elab);
      let c = HazelJit.compile_full(~env=Builtins.env_init, elab);
      let got =
        HazelJitValue.of_js(
          HazelJitValue.types_of(c),
          None,
          HazelJitValue.instantiate(c.src),
        );
      switch (same(expected, got)) {
      | None => ()
      | Some(diff) => fail("not the interpreter's value: " ++ diff)
      };
    },
  );

/* A view through the boundary: the definition compiled once (compile_view), the model carried into JS, the answer
   carried back (run_view); the same as the interpreter's answer for the same model */

let diff_cases = [
  (
    "one changed in the middle",
    "let set = fun (xs, k, p) -> case xs | [] => [] | x :: rest => if k == 0 then p :: rest else x :: set(rest, k - 1, p) end in let xs = [1, 2, 3, 4, 5] in (xs, set(xs, 2, 30))",
    Some({|{"l":[{"k":2},{"e":{"n":30}}]}|}),
  ),
  (
    "one put at the head",
    "let xs = [1, 2, 3] in (xs, 0 :: xs)",
    Some({|{"l":[{"i":0}]}|}),
  ),
  (
    "the head dropped",
    "let xs = [1, 2, 3] in (xs, case xs | _ :: r => r | [] => [] end)",
    Some({|{"l":[{"x":1}]}|}),
  ),
  ("one put at the end", "let xs = [1, 2, 3] in (xs, xs @ [4])", None),
  (
    "cut after two",
    "let xs = [1, 2, 3] in (xs, case xs | a :: b :: _ => [a, b] | _ => [] end)",
    Some({|{"l":[{"k":2},{"cut":1}]}|}),
  ),
  ("emptied", "let xs = [1, 2, 3] in (xs, [])", Some({|{"n":null}|})),
  ("nothing changed", "let xs = [1, 2] in (xs, xs)", Some("null")),
  (
    "a constructor's argument",
    "let a = (Some(1), 2) in (a, (Some(5), 2))",
    Some({|{"t":[[0,{"c":{"n":5}}]]}|}),
  ),
  (
    "a labeled field set, the other kept",
    "let p = (x = 1, y = [1, 2]) in (p, (x = 2, y = p.y))",
    Some({|{"t":[[0,{"n":2}]]}|}),
  ),
  (
    "a float in a list",
    "let xs = [1.5, 2.0] in (xs, case xs | a :: _ => [a, 3.0] | _ => [] end)",
    None,
  ),
];
let diff_case = ((name, src, want)) =>
  test_case(
    "diff: " ++ name,
    `Quick,
    () => {
      let c =
        HazelJit.compile_full(
          ~env=Builtins.env_init,
          elaborate(parse_exp(src)),
        );
      let pair = HazelJitValue.instantiate(c.src);
      let types = HazelJitValue.types_of(c);
      let old_js = Js.Unsafe.get(pair, 0);
      let new_js = Js.Unsafe.get(pair, 1);
      let d = HazelJitValue.diff(old_js, new_js);
      let shown =
        Js.to_string(
          Js.Unsafe.fun_call(
            Js.Unsafe.pure_js_expr("JSON.stringify"),
            [|d|],
          ): Js.t(Js.js_string),
        );
      switch (want) {
      | Some(w) when w != shown =>
        fail("the diff is " ++ shown ++ ", not " ++ w)
      | _ => ()
      };
      let patched =
        HazelJitValue.patch(
          types,
          None,
          HazelJitValue.of_js(types, None, old_js),
          d,
        );
      switch (same(HazelJitValue.of_js(types, None, new_js), patched)) {
      | None => ()
      | Some(why) => fail("diff " ++ shown ++ ": " ++ why)
      };
    },
  );

/* (^ticket(709), slow) The way back as a diff. A list of n points, (x = i, y = 2i), its middle one replaced by compiled
   Hazel (a functional set: a new cell for each element before it, the tail after it the same JS object). The new list
   carried back whole (of_js), and as a diff (HazelJitValue.diff) applied to the last value (patch); the two must agree,
   and the patched list must keep the old list's own elements wherever nothing changed. */

let big_int_tests = [
  agreement("an Int past 2^53", "9007199254740991 + 2"),
  agreement(
    "a factorial past 2^53",
    "let fact = fun n -> if n == 0 then 1 else n * fact(n - 1) in fact(25)",
  ),
  agreement("a big Int divided, toward zero", "100000000000000000000 / 7"),
  agreement("a negative one, toward zero", "(0 - 100000000000000000001) / 2"),
  /* (^ticket(891)) toward zero on every sign, and no -0: 1. over it is infinity in the interpreter, so must be here */
  agreement(
    "divided toward zero on every sign",
    "(7 / (0 - 2), (0 - 7) / 2, (0 - 7) / (0 - 2), 9007199254740991 / (0 - 3))",
  ),
  /* (^ticket(891)) arithmetic on Ints written out, folded at compile time: the same answers, and no call into the runtime */
  agreement(
    "folded: 0 - 1, and == against 0 - 3",
    "let f : Int -> Int = fun x -> if x == 0 - 3 then 0 - 1 else x * (2 - 5) + 7 * (0 - 1) in (f(0 - 3), f(4), 9007199254740991 + 2 - 1)",
  ),
  test_case("folded: no runtime call for 0 - 3", `Quick, () =>
    switch (
      HazelJit.try_compile(
        ~env=Builtins.env_init,
        elaborate(
          parse_exp("let f : Int -> Bool = fun x -> x == 0 - 3 in f(0 - 3)"),
        ),
      )
    ) {
    | Ok(js) =>
      check(
        bool,
        "isub in the compiled code",
        false,
        String.is_substring(js, ~substring="$R.isub"),
      )
    | Error(why) => fail("not compiled: " ++ why)
    }
  ),
  agreement(
    "a quotient of 0 is never -0",
    "(1. /. float_of_int((0 - 1) / (0 - 2)), 1. /. float_of_int(0 / (0 - 5)))",
  ),
  agreement("back under 2^53", "(9007199254740991 + 10) - 20"),
  agreement("a power", "3 ** 40"),
  agreement("compared", "9007199254740993 > 9007199254740992"),
  agreement("as a string", "string_of_int(2 ** 70)"),
  agreement("as a float", "float_of_int(2 ** 60)"),
  /* string_of_float compiled as js_of_ocaml runs OCaml's (%.12g, its roundings, "3." for 3), the interpreter beside it */
  /* (Cyrus's review of #2859, bugs 4 and 5) round's halves away from zero, as Float.round; the strings the interpreter
     reads, and the ones it does not, where both stop */
  agreement("round(0. -. 2.5)", "round(0. -. 2.5)"),
  agreement("round(2.5)", "round(2.5)"),
  agreement("round(0. -. 0.4)", "round(0. -. 0.4)"),
  agreement("float_of_string(\"1_000\")", "float_of_string(\"1_000\")"),
  agreement("float_of_string(\"2.5e3\")", "float_of_string(\"2.5e3\")"),
  agreement("float_of_string(\"abc\")", "float_of_string(\"abc\")"),
  agreement("float_of_string(\"\")", "float_of_string(\"\")"),
  agreement("int_of_string(\"1_000\")", "int_of_string(\"1_000\")"),
  agreement("int_of_string(\" 5\")", "int_of_string(\" 5\")"),
  agreement("string_of_float(3.)", "string_of_float(3.)"),
  agreement("string_of_float(0.5)", "string_of_float(0.5)"),
  agreement("string_of_float(0.1 +. 0.2)", "string_of_float(0.1 +. 0.2)"),
  agreement("string_of_float(1. /. 3.)", "string_of_float(1. /. 3.)"),
  agreement("string_of_float(2. /. 3.)", "string_of_float(2. /. 3.)"),
  agreement(
    "string_of_float(12345678901.25)",
    "string_of_float(12345678901.25)",
  ),
  agreement(
    "string_of_float(1234567890125.)",
    "string_of_float(1234567890125.)",
  ),
  agreement(
    "string_of_float(123456789012.)",
    "string_of_float(123456789012.)",
  ),
  agreement("string_of_float(0.0001)", "string_of_float(0.0001)"),
  agreement("string_of_float(0.00001)", "string_of_float(0.00001)"),
  agreement("string_of_float(0.000012345)", "string_of_float(0.000012345)"),
  agreement(
    "string_of_float(1000000000000000000000.)",
    "string_of_float(1000000000000000000000.)",
  ),
  agreement(
    "string_of_float(999999999999999900000.)",
    "string_of_float(999999999999999900000.)",
  ),
  agreement(
    "string_of_float(100000000000.)",
    "string_of_float(100000000000.)",
  ),
  agreement("string_of_float(0. -. 2.5)", "string_of_float(0. -. 2.5)"),
  agreement(
    "string_of_float((0. -. 1.) *. 0.)",
    "string_of_float((0. -. 1.) *. 0.)",
  ),
  agreement("string_of_float(nan)", "string_of_float(nan)"),
  agreement("string_of_float(infinity)", "string_of_float(infinity)"),
  agreement("string_of_float(neg_infinity)", "string_of_float(neg_infinity)"),
  agreement(
    "string_of_float(3.14159265358979 *. 1000000.)",
    "string_of_float(3.14159265358979 *. 1000000.)",
  ),
  agreement(
    "string_of_float(0.000123456789012345)",
    "string_of_float(0.000123456789012345)",
  ),
  agreement(
    "string_of_float(1. /. 3000000000000.)",
    "string_of_float(1. /. 3000000000000.)",
  ),
  test_case("dividing by zero stops the compiled run", `Quick, () =>
    switch (
      HazelJit.try_compile(
        ~env=Builtins.env_init,
        elaborate(parse_exp("let z = 0 in 7 / z")),
      )
    ) {
    | Error(why) => fail("not compiled: " ++ why)
    | Ok(js) =>
      switch (run_js(HazelJit.Runtime.source, js)) {
      | _ => fail("ran on past a division by zero")
      | exception (Js_error.Exn(e)) =>
        check(
          string,
          "the error",
          "hazel-jit: invalid operation: DivideByZero",
          Js_error.message(e),
        )
      }
    }
  ),
];

/* (^ticket(759)) an operation the interpreter stops at with an error: the compiled run stops at the same one */
let invalid_tests = [
  agreement("an Int divided by zero", "let z = 0 in 7 / z"),
  /* (int_mod by zero: the interpreter itself raises InvalidBuiltin("mod"), ^ticket(764)) */
  agreement("a negative Int power", "2 ** (0 - 1)"),
  agreement("int_of_string, not a number", "int_of_string(\"seven\")"),
  agreement("a Float divided by zero is infinity, not an error", "7. /. 0."),
];

/* (^ticket(761)) the string builtins the sweep found missing, each against the interpreter's */
let string_builtin_tests = [
  agreement(
    "string_match",
    "(string_match(\"b+\", \"abbbc\"), string_match(\"^z\", \"abc\"))",
  ),
  agreement(
    "string_replace, a $ kept",
    "string_replace(\"o\", \"foo boo\", \"$0\")",
  ),
  agreement(
    "string_search",
    "(string_search(\"a\", \"banana\", 2), string_search(\"z\", \"banana\", 0))",
  ),
  agreement(
    "string_search, by graphemes",
    "string_search(\"c\", \"a👍🏽bc\", 0)",
  ),
  agreement("string_join", "string_join(\", \", [\"a\", \"b\", \"c\"])"),
  agreement("string_escaped", "string_escaped(\"\\hello é\")"),
  agreement(
    "string_capitalize and string_uncapitalize",
    "(string_capitalize(\"élan\"), string_uncapitalize(\"ÉLAN\"))",
  ),
  agreement(
    "string_compare",
    "(string_compare(\"a\", \"b\"), string_compare(\"b\", \"a\"), string_compare(\"ab\", \"ab\"), string_compare(\"ab\", \"a\"))",
  ),
  agreement(
    "int_compare and invert_ord",
    "(int_compare(1, 2), int_compare(5, 5), invert_ord(int_compare(1, 2)))",
  ),
  agreement(
    "float_compare, nan below every float",
    "(float_compare(nan, 1.), float_compare(nan, nan), float_compare(2., 1.))",
  ),
];

/* (^ticket(761)) partial application, f(a, _): one deferred, several, and one handed to List.map */
let partial_tests = [
  agreement(
    "a partial application",
    "let add = fun (a, b) -> a + b in let inc = add(1, _) in inc(41)",
  ),
  agreement(
    "two deferred, filled in order",
    "let f = fun (a, b, c) -> a * 100 + b * 10 + c in let g = f(_, 2, _) in g(1, 3)",
  ),
  /* (its own map: List is no module in the tests' environment, where List.map read as a constructor's projection) */
  agreement(
    "a partial application handed to a map",
    "let map = fun (f, xs) -> case xs | [] => [] | x :: rest => f(x) :: map(f, rest) end in let add = fun (a, b) -> a + b in map(add(10, _), [1, 2, 3])",
  ),
];

/* (^ticket(761)) recursion over more than one name, a tuple of functions */
let mutual_tests = [
  agreement(
    "even and odd",
    "let (even, odd) = (fun n -> if n == 0 then true else odd(n - 1), fun n -> if n == 0 then false else even(n - 1)) in (even(10), odd(7), even(3))",
  ),
  agreement(
    "even and odd, the names' types declared",
    "let (even : Int -> Bool, odd : Int -> Bool) = (fun n -> if n == 0 then true else odd(n - 1), fun n -> if n == 0 then false else even(n - 1)) in even(4)",
  ),
  agreement(
    "three in a cycle, closing over an outer name",
    "let t = 100 in let (a, b, c) = (fun n -> if n > 8 then t + n else b(n + 1), fun n -> c(n + 2), fun n -> a(n * 2)) in a(1)",
  ),
  agreement(
    "the fixpoint written out",
    "let (even, odd) = (fix (even, odd) -> (fun n -> if n == 0 then true else odd(n - 1), fun n -> if n == 0 then false else even(n - 1))) in even(1)",
  ),
  /* (^ticket(761)) a part that is not a function, naming none of the names, is assigned in order with the others */
  agreement(
    "the fixpoint written out, with a part that is not a function",
    "fix (a, b) -> (1, fun n -> a + n)",
  ),
  not_compiled(
    "a part that is not a function and names one of them stays with the interpreter",
    "fix (a, b) -> (b(1), fun n -> n)",
    "a recursive definition of more than one name whose part that is not a function names one of them",
  ),
];

/* (^ticket(763)) a compiled term run with a step budget: its runtime's fuel set for this run */
let run_js_limited = (runtime: string, src: string, fuel: int): Js.Unsafe.any =>
  Js.Unsafe.fun_call(
    Js.Unsafe.pure_js_expr(
      "(function (rt, src, fuel) { const R = eval('(' + rt + ')'); R.limit(fuel, null); return new Function('$R', src)(R); })",
    ),
    [|
      Js.Unsafe.inject(Js.string(runtime)),
      Js.Unsafe.inject(Js.string(src)),
      Js.Unsafe.inject(fuel),
    |],
  );
let fib_src = n =>
  "let fib = fun n -> if n < 2 then n else fib(n - 1) + fib(n - 2) in fib("
  ++ string_of_int(n)
  ++ ")";
let compiled_src = src =>
  switch (
    HazelJit.try_compile(~env=Builtins.env_init, elaborate(parse_exp(src)))
  ) {
  | Ok(js) => js
  | Error(why) => fail("not compiled: " ++ why)
  };
let step_limit_tests = [
  test_case("a long run stops at its step limit", `Quick, () =>
    switch (
      run_js_limited(
        HazelJit.Runtime.source,
        compiled_src(fib_src(25)),
        1000,
      )
    ) {
    | _ => fail("ran past 1000 calls")
    | exception (Js_error.Exn(e)) =>
      check(
        string,
        "the error",
        "hazel-jit: step limit (the run's calls)",
        Js_error.message(e),
      )
    }
  ),
  test_case("under its step limit, a run goes to the end", `Quick, () =>
    check(
      string,
      "fib(15)",
      "610",
      Js.to_string(
        Js.Unsafe.meth_call(
          run_js_limited(
            HazelJit.Runtime.source,
            compiled_src(fib_src(15)),
            100000,
          ),
          "toString",
          [||],
        ),
      ),
    )
  ),
  test_case("with no budget set, no limit", `Quick, () =>
    check(
      string,
      "fib(20)",
      "6765",
      Js.to_string(
        Js.Unsafe.meth_call(
          run_js(HazelJit.Runtime.source, compiled_src(fib_src(20))),
          "toString",
          [||],
        ),
      ),
    )
  ),
];

/* (Cyrus's follow-up review of #2859, bugs 2 and 3) host builtins the interpreter stops at, so compiled only:
   to_fixed clamps its digits to 0 to 20, as the runtime had it before a second to_fixed replaced it; and a missing
   method called directly is the invalid operation NoMethod, which try_act does not catch, as call reached another way */
let compiled_string = (src: string): string =>
  Js.to_string(
    Js.Unsafe.coerce(run_js(HazelJit.Runtime.source, compiled_src(src))),
  );
let host_builtin_tests = [
  test_case("to_fixed: 25 digits clamped to 20", `Quick, () =>
    check(
      string,
      "to_fixed(1.5, 25)",
      "1.50000000000000000000",
      compiled_string("to_fixed(1.5, 25)"),
    )
  ),
  test_case("to_fixed: negative digits clamped to 0", `Quick, () =>
    check(
      string,
      "to_fixed(1.5, 0 - 1)",
      "2",
      compiled_string("to_fixed(1.5, 0 - 1)"),
    )
  ),
  test_case("to_fixed: digits past 2^53 clamped to 20", `Quick, () =>
    check(
      string,
      "to_fixed(1.5, 2 ** 70)",
      "1.50000000000000000000",
      compiled_string("to_fixed(1.5, 2 ** 70)"),
    )
  ),
  test_case(
    "a missing method called directly is NoMethod, under try_act too",
    `Quick,
    () =>
    switch (
      run_js(
        HazelJit.Runtime.source,
        compiled_src(
          "let o = obj((x = 1)) in run_act(try_act(call(o, \"nope\", ()), 42))",
        ),
      )
    ) {
    | _ => fail("try_act caught a missing method")
    | exception (Js_error.Exn(e)) =>
      check(
        string,
        "the error",
        "hazel-jit: invalid operation: no method nope",
        Js_error.message(e),
      )
    }
  ),
];

/* (^ticket(761)) undefined compiled: List.head's empty case, say; a run that reaches it stops, for the interpreter */
let head_src = "let head = fun xs -> case xs | [] => undefined | x :: _ => x end in ";
let undefined_tests = [
  agreement("undefined, not reached", head_src ++ "head([4, 5]) + 1"),
  test_case(
    "undefined, reached: the run stops for the interpreter", `Quick, () =>
    switch (
      run_js(HazelJit.Runtime.source, compiled_src(head_src ++ "head([])"))
    ) {
    | _ => fail("ran past undefined")
    | exception (Js_error.Exn(e)) =>
      check(
        string,
        "the error",
        "hazel-jit: indeterminate: undefined",
        Js_error.message(e),
      )
    }
  ),
];

/* (^ticket(761)) tuple extension and the label builtins, as the evaluator's own tests have them; and x |> f */
/* (^ticket(766)) mixed mode measured: the interpreter alone against mixed, the same answer, each timed once after a
   first run (which also warms the JIT of the JS engine), printed for ^report(54) */
let petri_typed = {|
type Arc = (place = Int, weight = Int) in
type Transition = (name = String, inputs = [Arc], outputs = [Arc]) in
type Net = (marking = [Int], transitions = [Transition], draw = Float) in
type Event = + Fire(Int) + Step in
type Cmd = + Done + Take(Int, Int, Cmd) + Put(Int, Int, Cmd) + Say(String, Cmd) in
type Picked = + NoTransition + Found(Transition) in
let nth : ([Int], Int) -> Int = fun (xs, i) ->
  case xs | [] => 0 | x :: rest => if i == 0 then x else nth(rest, i - 1) end in
let len : [Int] -> Int = fun xs -> case xs | [] => 0 | _ :: rest => 1 + len(rest) end in
let pick : ([Transition], Int) -> Picked = fun (ts, i) ->
  case ts | [] => NoTransition | t :: rest => if i == 0 then Found(t) else pick(rest, i - 1) end in
let has : ([Int], [Arc]) -> Bool = fun (m, arcs) ->
  case arcs | [] => true | a :: rest => nth(m, a.place) >= a.weight && has(m, rest) end in
let enabled : ([Int], Transition) -> Bool = fun (m, t) -> has(m, t.inputs) in
let ready : ([Int], [Transition], Int) -> [Int] = fun (m, ts, i) ->
  case ts | [] => [] | t :: rest =>
    if enabled(m, t) then i :: ready(m, rest, i + 1) else ready(m, rest, i + 1) end in
let takes : ([Arc], Cmd) -> Cmd = fun (arcs, k) ->
  case arcs | [] => k | a :: rest => Take(a.place, a.weight, takes(rest, k)) end in
let puts : ([Arc], Cmd) -> Cmd = fun (arcs, k) ->
  case arcs | [] => k | a :: rest => Put(a.place, a.weight, puts(rest, k)) end in
let fire : Transition -> Cmd = fun t -> Say(t.name, takes(t.inputs, puts(t.outputs, Done))) in
let fire_at : (Net, Int) -> Cmd = fun (n, i) ->
  case pick(n.transitions, i)
  | NoTransition => Say("there is no transition " ++ string_of_int(i), Done)
  | Found(t) => if enabled(n.marking, t) then fire(t) else Say(t.name ++ " cannot fire now", Done)
  end in
let on_event : (Net, Event) -> Cmd = fun (n, e) ->
  case e
  | Fire(i) => fire_at(n, i)
  | Step =>
    let r = ready(n.marking, n.transitions, 0) in
    let k = len(r) in
    if k == 0 then Say("deadlock: nothing can fire", Done)
    else fire_at(n, nth(r, int_of_float(n.draw *. float_of_int(k))))
  end in
let a : Int -> Arc = fun p -> (place = p, weight = 1) in
let net = (marking = [1, 0, 1, 0, 1], transitions = [
  (name = "enter1", inputs = [a(0), a(4)], outputs = [a(1)]),
  (name = "leave1", inputs = [a(1)], outputs = [a(0), a(4)]),
  (name = "enter2", inputs = [a(2), a(4)], outputs = [a(3)]),
  (name = "leave2", inputs = [a(3)], outputs = [a(2), a(4)])], draw = 0.7) in
let events = fun (k, acc) -> if k == 0 then acc else events(k - 1, on_event(net, Step) :: on_event(net, Fire(k)) :: acc) in
events(50, [])
|};

let mixed_measured = (~parse=parse_exp, name, src) =>
  test_case(
    "mixed measured: " ++ name,
    `Quick,
    () => {
      let elab = elaborate(parse(src));
      let time = f => {
        let t0 = HazelJitValue.now();
        let v = f();
        (v, HazelJitValue.now() -. t0);
      };
      let _ = Test_Evaluator_Prelude.evaluate(elab);
      let (expected, interp_ms) =
        time(() => Test_Evaluator_Prelude.evaluate(elab));
      let (rewritten, rewrite_ms) = time(() => HazelJitMixed.rewrite(elab));
      let names = HazelJitMixed.compiled_names^;
      let _ = Test_Evaluator_Prelude.evaluate(rewritten);
      let calls0 = HazelJitMixed.calls^
      and fell0 = HazelJitMixed.fallbacks^;
      let (got, mixed_ms) =
        time(() => Test_Evaluator_Prelude.evaluate(rewritten));
      /* (printed at the end of the run: a passing test's own output is kept in its log file) */
      let line =
        Printf.sprintf(
          "hazel-jit mixed measured, %s: the interpreter %.1f ms, mixed %.1f ms (its rewrite and compile %.1f ms); %d functions compiled (%s); %d calls compiled, %d fell back\n",
          name,
          interp_ms,
          mixed_ms,
          rewrite_ms,
          List.length(names),
          String.concat(~sep=" ", names),
          HazelJitMixed.calls^ - calls0,
          HazelJitMixed.fallbacks^ - fell0,
        );
      /* (ticket 768: the astrology rules' answer parted in mixed mode, CI run 44320263066, and the whole terms in the
         message were too long for the log to keep their start) where the two shown terms first differ, printed after the
         run; none, when they show the same and part only beyond what is shown */
      let same = same_value(expected, got);
      let parted =
        if (same) {
          "";
        } else {
          let (se, sg) = (Exp.show(expected), Exp.show(got));
          let n = min(String.length(se), String.length(sg));
          let i = ref(0);
          while (i^ < n && se.[i^] == sg.[i^]) {
            incr(i);
          };
          let flat = s => String.map(s, ~f=c => c == '\n' ? ' ' : c);
          let around = s => {
            let a = max(0, i^ - 400);
            flat(
              String.sub(s, ~pos=a, ~len=min(String.length(s) - a, 800)),
            );
          };
          i^ >= n && String.length(se) == String.length(sg)
            ? Printf.sprintf(
                "hazel-jit mixed parted, %s: the two answers show the same (%d characters), so they part only beyond what is shown\n",
                name,
                n,
              )
            : Printf.sprintf(
                "hazel-jit mixed parted, %s: the shown answers first differ at character %d of %d and %d\n  the interpreter: %s\n  mixed: %s\n",
                name,
                i^,
                String.length(se),
                String.length(sg),
                around(se),
                around(sg),
              );
        };
      /* (and on the trail: dune cuts the middle of long test output, where this is printed) */
      if (!same) {
        trail(line ++ parted);
      };
      at_exit(() => {
        print_string(line ++ parted);
        Stdlib.flush(Stdlib.stdout);
      });
      check(
        bool,
        "mixed mode's answer is the interpreter's (where they part: printed after the run, and on the trail)",
        true,
        same,
      );
    },
  );

let mixed_measured_tests = [
  mixed_measured(
    "fib(16), all compiled",
    "let fib : Int -> Int = fun n -> if n < 2 then n else fib(n - 1) + fib(n - 2) in fib(16)",
  ),
  mixed_measured(
    "500 calls across, from an interpreted loop",
    "let sq : Int -> Int = fun x -> x * x in let loop = fun (i, acc) -> if i == 0 then acc else loop(i - 1, acc + sq(i)) in loop(500, 0)",
  ),
  mixed_measured(
    "the Petri net rule, whole types declared, 100 events",
    petri_typed,
  ),
  /* (^ticket(769)) holes: a list built with a hole in it by compiled code with a hole in it, and its length taken by
     compiled code that never looks at an element (before, the length's call went back to the interpreter, and the
     build was not compiled at all); and 500 calls from interpreted code each carrying a hole into a compiled function
     (before, each went back to the interpreter) */
  mixed_measured(
    "a list of 2,000 built with a hole in it, and its length",
    "let build : Int -> [Int] = fun n -> if n == 0 then [?] else n :: build(n - 1) in let len : [Int] -> Int = fun xs -> case xs | [] => 0 | _ :: rest => 1 + len(rest) end in len(build(2000))",
  ),
  mixed_measured(
    "500 calls across, from an interpreted loop, each carrying a hole",
    "let swap : (Int, Int) -> (Int, Int) = fun (a, b) -> (b, a) in let loop = fun (i, acc) -> if i == 0 then acc else loop(i - 1, swap(i, ?) :: acc) in loop(500, [])",
  ),
];

/* (^ticket(915), trial/915-cells-holes) a hole carried into a compiled function, written by an action there: the
   interpreter's run stops at the write, and the array keeps its 0 */
let act_hole_carried = "let g : Float -> Float = fun v -> let a = floats32(1) in let r = run_act(set(cell(a, 0), v)) in peek(a, 0) in g(?)";

let mixed_tests = [
  /* (Cyrus's review of #2859, bugs 1, 2, 3 and 6) */
  mixed_agrees(
    "mixed: a name shadowed by a binding not compiled is the newer one",
    "let f : Int -> Int = fun x -> x + 1 in let f = fun x -> x * 10 in let g : Int -> Int = fun x -> f(x) in g(1)",
  ),
  /* (Cyrus's follow-up review of #2859, bug 1) a builtin's name shadowed by a binding not compiled, and a compiled
     function's own definition of a builtin's name shadowed later */
  /* (Cyrus's follow-up review of #2859, F29) a definition inside another's is walked before the body after it, so
     a later definition of a name does not reach back into it */
  mixed_agrees(
    "mixed: a later definition of a builtin's name does not reach back",
    "let m = (let g : Int -> Int = fun x -> abs(x) in g(0 - 5)) in let abs : Int -> Int = fun x -> x + 100 in m",
  ),
  mixed_agrees(
    "mixed: a later definition of a name does not reach back",
    "let f = fun x -> x + 1 in let m = (let g : Int -> Int = fun x -> f(x) in g(1)) in let f : Int -> Int = fun x -> x + 100 in m",
  ),
  mixed_agrees(
    "mixed: a builtin's name shadowed by a binding not compiled",
    "let abs = fun x -> x + 100 in let g : Int -> Int = fun x -> abs(x) in g(1)",
  ),
  mixed_agrees(
    "mixed: a builtin's name defined compiled, then shadowed by a binding not compiled",
    "let abs : Int -> Int = fun x -> x + 100 in let h : Int -> Int = fun x -> abs(x) in let abs = fun x -> x * 10 in let g : Int -> Int = fun x -> h(x) in g(1)",
  ),
  mixed_agrees(
    "mixed: a name shadowed by a tuple pattern",
    "let f : Int -> Int = fun x -> x + 1 in let (f, _) = (fun x -> x * 10, 0) in let g : Int -> Int = fun x -> f(x) in g(1)",
  ),
  mixed_agrees(
    "mixed: a recursive function's condition a hole, in tail position",
    "let f : (Bool, Int) -> Int = fun (b, n) -> if n == 0 then (if b then 1 else 2) else f(b, n - 1) in f(?, 3)",
  ),
  mixed_agrees(
    "mixed: a recursive function branching on its hole argument",
    "let f : Bool -> Int = fun b -> if b then 1 else f(true) in f(?)",
  ),
  mixed_agrees(
    "mixed: an array a compiled function gives back",
    "let mk : Int -> Floats32 = fun n -> floats32(n) in size(mk(3))",
  ),
  /* arrays and objects as arguments, functions as parameters, and polymorphic answers: each call compiled or fallen
     back, the answer is the interpreter's */
  mixed_agrees(
    "mixed: an array passed to a compiled function",
    "let a = floats32(3) in let n : Floats32 -> Int = fun b -> size(b) in n(a)",
  ),
  mixed_agrees(
    "mixed: an array a compiled function writes",
    "let a = floats32(2) in let w : Floats32 -> Float = fun b -> let r = run_act(set(cell(b, 1), 2.5)) in peek(b, 1) in (w(a), peek(a, 1))",
  ),
  mixed_agrees(
    "mixed: an array passed to a compiled function, its size used",
    "let a = floats32(3) in let n : Floats32 -> Int = fun b -> size(b) + 1 in n(a)",
  ),
  mixed_agrees(
    "mixed: an object passed to a compiled function",
    {|let o : Obj((x = Int, y = Float)) = obj((x = 1, y = 2.)) in let g : Obj((x = Int, y = Float)) -> (x = Int, y = Float) = fun p -> run_act(fields(p)) in g(o)|},
  ),
  mixed_agrees(
    "mixed: a function as a parameter",
    "let twice : ((Int -> Int), Int) -> Int = fun (f, x) -> f(f(x)) in twice(fun y -> y * 3, 2)",
  ),
  mixed_agrees(
    "mixed: a compiled function as a parameter",
    "let inc : Int -> Int = fun x -> x + 1 in let twice : ((Int -> Int), Int) -> Int = fun (f, x) -> f(f(x)) in twice(inc, 2)",
  ),
  mixed_agrees(
    "mixed: a polymorphic function's answer, at two types",
    "let id = typfun A -> fun (x : A) -> x in let k : Int -> (Int, Bool) = fun n -> (id@<Int>(n), id@<Bool>(true)) in k(4)",
  ),
  mixed_agrees(
    "mixed: an unannotated helper's answer, at two types",
    "let k : Int -> (Int, Bool) = fun n -> let id = fun x -> x in (id(n), id(true)) in k(4)",
  ),
  test_case(
    "mixed: a program rewritten after another, the first still runs",
    `Quick,
    () => {
      let a =
        elaborate(parse_exp("let f : Int -> Int = fun x -> x + 9 in f(1)"));
      let b =
        elaborate(parse_exp("let h : Int -> Int = fun x -> x * 2 in h(4)"));
      let expected = Test_Evaluator_Prelude.evaluate(a);
      let ra = HazelJitMixed.rewrite(a);
      let _ = HazelJitMixed.rewrite(b);
      check(
        bool,
        "the first program's answer",
        true,
        same_value(expected, Test_Evaluator_Prelude.evaluate(ra)),
      );
    },
  ),
  mixed(
    "mixed: a recursive function, its type declared",
    "let fact : Int -> Int = fun n -> if n == 0 then 1 else n * fact(n - 1) in fact(10)",
    ["fact"],
  ),
  mixed(
    "mixed: a function calling one before it",
    "let sq : Int -> Int = fun x -> x * x in let sum_sq : (Int, Int) -> Int = fun (a, b) -> sq(a) + sq(b) in sum_sq(3, 4)",
    ["sq", "sum_sq"],
  ),
  mixed(
    "mixed: a hole elsewhere in the program, the function still compiled",
    "let double : Int -> Int = fun x -> x * 2 in (double(21), ?)",
    ["double"],
  ),
  mixed(
    ~fell_back=true,
    "mixed: a hole in the argument, that call the interpreter's",
    "let inc : Int -> Int = fun x -> x + 1 in inc(?)",
    ["inc"],
  ),
  /* (^ticket(769); Matthew, 2026-11-25: "arguments with holes. JIT code with holes.") a hole in the argument crosses
     opaque: compiled code that only moves it answers with the very hole (the checked version, HazelJitMixed.checked_of);
     code that would look inside it stops, and that call is the interpreter's */
  /* (^ticket(915), trial/915-cells-holes) a hole in an action in a compiled function: the interpreter's run stops there
     and writes nothing; compiled code stops too, and the call is the interpreter's */
  mixed(
    ~fell_back=true,
    "mixed, a hole written by an action: the call stops, as the interpreter's run does",
    "let g : Int -> Float = fun n -> let a = floats32(2) in let r = run_act(set(cell(a, 0), ?)) in peek(a, 0) in g(1)",
    ["g"],
  ),
  mixed(
    ~fell_back=true,
    "mixed, a hole for an action's index: the call stops, as the interpreter's run does",
    "let g : Int -> Float = fun n -> let a = floats32(2) in let r = run_act(set(cell(a, ?), 2.)) in peek(a, 0) in g(1)",
    ["g"],
  ),
  mixed(
    ~fell_back=true,
    "mixed, a hole carried into an action's write: the call stops, as the interpreter's run does",
    act_hole_carried,
    ["g"],
  ),
  /* (^ticket(915), trial/915-cells-holes) why each call above fell back: code compiled with a hole is checked, and stops
     where a builtin would be given a hole (HazelJit's $R.op), before any write (CI 46336217066) */
  test_case(
    "mixed, a hole in an action: each call stops where the hole is opened, before a write",
    `Quick,
    () => {
      let reasons =
        List.map(
          [
            "let g : Int -> Float = fun n -> let a = floats32(2) in let r = run_act(set(cell(a, 0), ?)) in peek(a, 0) in g(1)",
            "let g : Int -> Float = fun n -> let a = floats32(2) in let r = run_act(set(cell(a, ?), 2.)) in peek(a, 0) in g(1)",
            act_hole_carried,
          ],
          ~f=src => {
            HazelJitMixed.reset_counts();
            let _ =
              Test_Evaluator_Prelude.evaluate(
                HazelJitMixed.rewrite(elaborate(parse_exp(src))),
              );
            String.concat(
              ~sep="; ",
              Stdlib.Hashtbl.fold(
                (k, n, acc) =>
                  [k ++ " (" ++ string_of_int(n) ++ ")", ...acc],
                HazelJitMixed.fallback_reasons,
                [],
              ),
            );
          },
        );
      let stopped = "the compiled run stopped: hazel-jit: indeterminate: a hole, opened (1)";
      check(
        list(string),
        "why each fell back",
        [stopped, stopped, stopped],
        reasons,
      );
    },
  ),
  mixed(
    "mixed, a hole carried: swapped, the same hole back",
    "let swap : (Int, Int) -> (Int, Int) = fun (a, b) -> (b, a) in swap(1, ?)",
    ["swap"],
  ),
  mixed(
    "mixed, a hole carried: a list's length, never looking at an element",
    "let len : [Int] -> Int = fun xs -> case xs | [] => 0 | _ :: rest => 1 + len(rest) end in len([1, ?, 3])",
    ["len"],
  ),
  mixed(
    "mixed, a hole carried: out of a constructor's argument",
    "type Box = + B(Int) in let unbox : Box -> Int = fun b -> case b | B(x) => x end in unbox(B(?))",
    ["unbox"],
  ),
  mixed(
    "mixed, a hole carried: twice into a list",
    "let twice : Int -> [Int] = fun x -> [x, x] in twice(?)",
    ["twice"],
  ),
  mixed(
    "mixed, a hole carried: a record's other field read",
    "let gety : (x = Int, y = Int) -> Int = fun r -> r.y in gety((x = ?, y = 2))",
    ["gety"],
  ),
  mixed(
    ~fell_back=true,
    "mixed, a hole opened: matched against a constructor, the interpreter's",
    "type Shape = + Circle(Float) + Square(Float) in let round : Shape -> Bool = fun s -> case s | Circle(_) => true | _ => false end in round(?)",
    ["round"],
  ),
  mixed(
    ~fell_back=true,
    "mixed, a hole opened: a record's field added to, the interpreter's",
    "let getx : (x = Int, y = Int) -> Int = fun r -> r.x + 1 in getx((x = ?, y = 2))",
    ["getx"],
  ),
  mixed(
    ~fell_back=true,
    "mixed, a hole opened: a condition, the interpreter's",
    "let pick : (Bool, Int, Int) -> Int = fun (c, a, b) -> if c then a else b in pick(?, 1, 2)",
    ["pick"],
  ),
  mixed(
    ~fell_back=true,
    "mixed, a hole opened: lists compared, the interpreter's",
    "let same : ([Int], [Int]) -> Bool = fun (a, b) -> a == b in same([1, ?], [1, 2])",
    ["same"],
  ),
  mixed(
    ~fell_back=true,
    "mixed, a hole opened: one call carries it, the other opens it",
    "let pick : (Bool, Int, Int) -> Int = fun (c, a, b) -> if c then a else b in (pick(true, ?, 1), pick(?, 1, 2))",
    ["pick"],
  ),
  test_case(
    "mixed, a hole carried: the call ran the checked version",
    `Quick,
    () => {
      let elab =
        elaborate(
          parse_exp(
            "let swap : (Int, Int) -> (Int, Int) = fun (a, b) -> (b, a) in swap(1, ?)",
          ),
        );
      let rewritten = HazelJitMixed.rewrite(elab);
      let (calls, made) = (
        HazelJitMixed.hole_calls^,
        HazelJitMixed.checked_made^,
      );
      let _ = Test_Evaluator_Prelude.evaluate(rewritten);
      check(
        bool,
        "a call with a hole ran compiled",
        true,
        HazelJitMixed.hole_calls^ > calls,
      );
      check(
        bool,
        "its checked version was made",
        true,
        HazelJitMixed.checked_made^ > made,
      );
    },
  ),
  /* (^ticket(769), step 2: "JIT code with holes") a hole in a function's own code: compiled, checked, its hole a constant
     opaque value carried out as the hole itself; where its code would open it, that call is the interpreter's */
  mixed(
    "mixed, a hole compiled: a function answering a hole",
    "let later : Int -> Int = fun x -> ? in later(1)",
    ["later"],
  ),
  mixed(
    "mixed, a hole compiled: a pair with a hole in it",
    "let half_done : Int -> (Int, Int) = fun x -> (x, ?) in half_done(5)",
    ["half_done"],
  ),
  mixed(
    "mixed, a hole compiled: the branch with the hole not taken, and taken",
    "let maybe : Bool -> Int = fun b -> if b then 1 else ? in (maybe(true), maybe(false))",
    ["maybe"],
  ),
  mixed(
    ~fell_back=true,
    "mixed, a hole compiled and opened: x + ?, the interpreter's",
    "let add_hole : Int -> Int = fun x -> x + ? in add_hole(1)",
    ["add_hole"],
  ),
  test_case(
    "a hole compiled when asked: the unit checked, holding a hole",
    `Quick,
    () => {
      let elab =
        elaborate(
          parse_exp("let f : Int -> (Int, Int) = fun x -> (x, ?) in f"),
        );
      let c =
        HazelJit.compile_full(~holes=true, ~env=Builtins.env_init, elab);
      check(bool, "holds a hole", true, c.holes);
      check(
        bool,
        "not compiled without ~holes",
        true,
        switch (HazelJit.compile_full(~env=Builtins.env_init, elab)) {
        | _ => false
        | exception (HazelJit.Unsupported(_)) => true
        },
      );
    },
  ),
  mixed(
    ~fell_back=true,
    "mixed: divide by zero, that call the interpreter's, stuck at the error",
    "let d : Int -> Int = fun x -> 10 / x in (d(5), d(0))",
    ["d"],
  ),
  mixed(
    "mixed: lists and a constructor across",
    "type Shape = + Circle(Float) + Square(Float) in let areas : [Shape] -> [Float] = fun shapes -> case shapes | [] => [] | Circle(r) :: rest => (3.0 *. r *. r) :: areas(rest) | Square(s) :: rest => (s *. s) :: areas(rest) end in areas([Circle(1.0), Square(2.0)])",
    ["areas"],
  ),
  /* (dev, for now) a module's members run on the interpreter: dev's statics lower a module to lets whose patterns lose
     their type annotations (ModuleHelpers.strip_module_sig_pats), so mixed mode finds no declared type to read a
     compiled answer back by. Next: each function's type from the statics, rather than from its annotation. The
     answers agree either way. */
  mixed(
    "mixed: a module's members, one calling another (interpreted on dev, for now)",
    "module M = { let sq : Int -> Int = fun x -> x * x; let cube : Int -> Int = fun x -> x * sq(x) } in M.cube(3) + M.sq(4)",
    [],
  ),
  mixed(
    "mixed: a module's member calling a function before the module (the member interpreted on dev, for now)",
    "let inc : Int -> Int = fun x -> x + 1 in module M = { let twice : Int -> Int = fun x -> inc(inc(x)) } in M.twice(40)",
    ["inc"],
  ),
  mixed(
    "mixed: a Float that is whole comes back a Float",
    "let half : Float -> Float = fun x -> x /. 2.0 in half(4.0)",
    ["half"],
  ),
];

/* (^ticket(851)) a pattern by position: against an unlabeled tuple, and against a record whose type the statics know (they
   label the pattern), compiled code agrees; against a record of a type they do not know, the interpreter binds the labeled
   entry (x = 5) and its subtraction is stuck, so the compiled run stops for the interpreter instead of answering 3 */
let positional_src = "let f = fun r -> let (a, b) = r in a - b in ";
let positional_tests = [
  agreement(
    "a pattern by position, an unlabeled tuple",
    positional_src ++ "f((5, 2))",
  ),
  agreement(
    "a pattern by position, a record of declared type",
    "let f : (x = Int, y = Int) -> Int = fun r -> let (a, b) = r in a - b in f((x = 5, y = 2))",
  ),
  agreement(
    "a pattern by position in a function's parameter, an unlabeled tuple",
    "let g = fun (a, b) -> a * 10 + b in g((4, 2))",
  ),
  test_case(
    "a pattern by position, a record of unknown type: the run stops for the interpreter",
    `Quick,
    () =>
    switch (
      run_js(
        HazelJit.Runtime.source,
        compiled_src(positional_src ++ "f((x = 5, y = 2))"),
      )
    ) {
    | _ => fail("answered past a labeled entry read by position")
    | exception (Js_error.Exn(e)) =>
      check(
        string,
        "the error",
        "hazel-jit: indeterminate: a pattern by position against a labeled entry",
        Js_error.message(e),
      )
    }
  ),
];

let label_tests = [
  agreement(
    "a reverse application, and one to a constructor",
    "let inc = fun x -> x + 1 in (41 |> inc, 3 |> Some)",
  ),
  /* (^ticket(765)) labels a JS array already has a use for: kept under another key (HazelJit.label_key) */
  agreement(
    "a label named length",
    "let r = (length = 3, width = 4) in (r.length * r.width, r)",
  ),
  agreement(
    "a label named length, in a pattern",
    "let (length = n, width = w) = (length = 5, width = 2) in n * w",
  ),
  agreement(
    "a module's member named length",
    "module M = { let length = fun xs -> case xs | [] => 0 | _ :: r => 1 + length(r) end } in M.length([1, 2, 3])",
  ),
  agreement("a tuple extended", "(a=1, b=2) ... (c=3)"),
  agreement("an unlabeled tuple extended", "(1, 2) ... (3, 4)"),
  agreement("an extension replacing a label", "(a=0, b=2) ... (a=1, 3, c=4)"),
  agreement(
    "project_labels",
    "project_labels((a=1, b=2, c=3), `c`, `a`, `c`)",
  ),
  agreement("select_labels", "select_labels((a=1, b=2, c=3), `a`, `b`)"),
  agreement("omit_labels", "omit_labels((a=1, b=2, c=3), `a`, `b`)"),
  /* (^ticket(761)) the sweep's last limits: an explicitly unlabeled entry, from_lvs, a module member that is an
     expression */
  agreement("an explicitly unlabeled entry", "let (_=x) = (_=1) in x"),
  agreement("an explicitly unlabeled entry, kept", "(_=1)"),
  agreement(
    "project_labels to a tuple of one",
    "project_labels((a=1, b=2), `a`)",
  ),
  agreement(
    "from_lvs",
    {|from_lvs([(label="col1", value=3), (label="col2", value=true)])|},
  ),
  agreement("from_lvs of one", {|from_lvs([(label="col", value=3)])|}),
  agreement("from_lvs of none", "from_lvs([])"),
  /* (^ticket(761), found by the slides' check) */
  agreement("to_lvs", "to_lvs((a=1, b=true))"),
  agreement(
    "to_lvs, then from_lvs",
    "from_lvs(to_lvs((col1=3, col2=\"x\")))",
  ),
  agreement(
    "an operator as a builtin",
    "(int_plus(1, 2), float_times(1.5, 2.), string_concat(\"a\", \"b\"), int_lt(1, 2))",
  ),
  agreement(
    "an operator as a builtin, passed along",
    "let apply = fun (f, a, b) -> f(a, b) in apply(int_times, 6, 7)",
  ),
  agreement(
    "a module's member that is an expression",
    "{ 1 + 1; let x = 2 }",
  ),
  agreement(
    "a module's member that is an expression, between two others",
    "module M = { let x = 1; x + 1; let y = x + 2 } in M.y",
  ),
];

/* (^ticket(761), found 11-16) strings beyond ASCII, which the evaluator's tests never use: lengths and offsets in
   graphemes, as HazelString counts them (an emoji, an e with a combining accent, a flag of two code points) */
let unicode_string_tests = [
  agreement(
    "string_length in graphemes",
    "(string_length(\"\u{1F44B}\"), string_length(\"e\u{301}\"), string_length(\"h\u{e9}llo\"), string_length(\"\u{1F1FA}\u{1F1F8}\"))",
  ),
  agreement(
    "string_sub in graphemes",
    "string_sub(\"\u{1F44B}h\u{e9}llo\", 1, 3)",
  ),
  agreement("string_sub out of range", "string_sub(\"abc\", 2, 5)"),
  agreement(
    "string_split, a separator and none",
    "(string_split(\",\", \"a,b,,c\"), string_split(\"\", \"\u{1F44B}e\u{301}x\"))",
  ),
];

/* (^ticket(756)) the slides' own programs, beside the evaluator's tests: every program under hazel-programs (outside
   mega/), parsed as the evaluator's tests parse; one with a static error stays with the interpreter (^ticket(760)), as
   does one hazel-jit does not compile; the rest are run both ways and their values compared as the sweep compares
   them. Printed for ^report(54); a difference, or compiled JS that throws where the interpreter has a value, fails. */

/* (^ticket(853)) a recursive function's calls of itself in tail position, a loop */
let count_src = n =>
  "let count = fun (n, acc) -> if n == 0 then acc else count(n - 1, acc + 1) in count("
  ++ string_of_int(n)
  ++ ", 0)";
let loop_tests = [
  agreement("a tail call as a loop: a count", count_src(1000)),
  agreement(
    "closures made in a loop keep their own pass's values",
    "let build = fun (n, acc) -> if n == 0 then acc else build(n - 1, (fun u -> n * 10) :: acc) in let call = fun fs -> case fs | [] => [] | f :: r => f(0) :: call(r) end in call(build(3, []))",
  ),
  agreement(
    "a tail call through a case, a let and a sequence",
    "let last = fun xs -> case xs | [] => 0 | [x] => x | _ :: rest => let r = rest in (1; last(r)) end in last([1, 2, 3, 4])",
  ),
  agreement(
    "calls of itself in tail position and not, in one function",
    "let g = fun n -> if n == 0 then 0 else if n < 5 then 1 + g(n - 1) else g(n - 1) in g(20)",
  ),
  agreement(
    "a tail call of another function by the same name is a call",
    "let f = fun n -> if n == 0 then 0 else let f = fun m -> m + 100 in f(n - 1) in f(5)",
  ),
  agreement(
    "a tail call whose argument calls itself",
    "let h = fun (n, acc) -> if n == 0 then acc else h(n - 1, acc + h(0, n)) in h(10, 0)",
  ),
  test_case(
    "a long tail recursion, compiled: a loop, with no stack to overflow",
    `Quick,
    () => {
      let js = compiled_src(count_src(1000000));
      check(bool, "a loop", true, contains(js, "for (;;)"));
      check(
        string,
        "count(1000000, 0)",
        "1000000",
        Js.to_string(
          Js.Unsafe.meth_call(
            run_js(HazelJit.Runtime.source, js),
            "toString",
            [||],
          ),
        ),
      );
      check(
        bool,
        "no loop where the call is not in tail position",
        false,
        contains(
          compiled_src(
            "let fact = fun n -> if n == 0 then 1 else n * fact(n - 1) in fact(10)",
          ),
          "for (;;)",
        ),
      );
    },
  ),
];

/* (^ticket(853)) a named function of a tuple pattern: its parts as JS arguments where the call has them written out */
let arg_tests = [
  agreement(
    "a function of a pair, called with its pair written out",
    "let add = fun (a, b) -> a * 10 + b in add(4, 2)",
  ),
  agreement(
    "the same, called with a pair held in a variable",
    "let add = fun (a, b) -> a * 10 + b in let t = (4, 2) in add(t)",
  ),
  agreement(
    "the same, handed to a builtin that calls it",
    "let add = fun (acc, x) -> acc * 10 + x in fold_left([1, 2, 3], add, 0)",
  ),
  agreement(
    "a function of three, its parts patterns of their own",
    "let f = fun ((a, b), [c], 0) -> a + b + c in f((1, 2), [3], 0)",
  ),
  agreement(
    "a function made in a call, of a pair, called by the function it is given to",
    "let ap = fun (g, x) -> g(x, x + 1) in ap(fun (a, b) -> a * b, 4)",
  ),
  agreement(
    "a recursive function of a pair, its calls of itself in tail position and not",
    "let f = fun (n, acc) -> if n == 0 then acc else if n < 3 then f(n - 1, acc + f(0, n)) else f(n - 1, acc + 1) in f(10, 0)",
  ),
  test_case(
    "as compiled: the direct form called by its known name, with no array",
    `Quick,
    () => {
      let js = compiled_src("let add = fun (a, b) -> a + b in add(4, 2)");
      check(bool, "a call of $d", true, contains(js, ".$d(4, 2)"));
      check(bool, "no pair made", false, contains(js, "[4, 2]"));
    },
  ),
  test_case(
    "a record given to a function of a pair: the run stops for the interpreter",
    `Quick,
    () =>
    switch (
      run_js(
        HazelJit.Runtime.source,
        compiled_src("let g = fun (a, b) -> a - b in g((x = 5, y = 2))"),
      )
    ) {
    | _ => fail("answered past a labeled entry read by position")
    | exception (Js_error.Exn(e)) =>
      check(
        string,
        "the error",
        "hazel-jit: indeterminate: a pattern by position against a labeled entry",
        Js_error.message(e),
      )
    }
  ),
];

/* (^ticket(853)) constructors without arguments made once, a module's members by name, == against a literal */
let more_tests = [
  agreement(
    "constructors without arguments, one constant each",
    "type C = + A + B(Int) in let f = fun x -> if x then A else B(1) in (f(true), f(false), f(true) == f(true), [A, A, B(2)])",
  ),
  agreement(
    "a member of a record of variables, by name",
    "let m = (let a = 3 in let f = fun x -> x + a in (a = a, f = f)) in m.f(m.a)",
  ),
  agreement(
    "a record of variables shadowed by one that is not",
    "let m = (let a = 1 in (a = a)) in let r = m.a in let m = (a = 2) in r + m.a",
  ),
  agreement(
    "== and != against literals",
    {|let f = fun x -> if x == 0 then "zero" else if x != 1 then "many" else "one" in (f(0), f(1), f(5), "a" == "a", 1.5 == 1.5, true == false, 0 - 1 == -1)|},
  ),
  agreement(
    "== against a literal past 2^53",
    "let big = 9007199254740993 in (big == 9007199254740993, big + 1 == 9007199254740994, big == 1)",
  ),
  test_case(
    "as compiled: one constant, a member by name, ===",
    `Quick,
    () => {
      let js = compiled_src("type C = + A + B(Int) in [A, B(1), A]");
      let occurrences = (s, part) => {
        let n = String.length(part);
        let rec go = (i, acc) =>
          switch (String.substr_index(s, ~pos=i, ~pattern=part)) {
          | Some(j) => go(j + n, acc + 1)
          | None => acc
          };
        go(0, 0);
      };
      check(int, "one constant for A", 1, occurrences(js, "{$c: \"A\"}"));
      let js =
        compiled_src(
          "let m = (let a = 3 in let f = fun x -> x + a in (a = a, f = f)) in m.f(m.a)",
        );
      check(
        bool,
        "no guarded read of f",
        false,
        contains(js, "[\"f\"] !== undefined"),
      );
      let js = compiled_src("let f = fun x -> x == 0 in f(3)");
      check(bool, "=== 0", true, contains(js, "=== 0"));
    },
  ),
];

/* (^ticket(903); Cyrus at the meeting of 2026-11-27, on the interpreter as the specification; Matthew: "we want to ensure
   semantic equivalence systematically going forward") Random programs, both ways: the evaluator's own generator
   (QCheck_Util.arb_exp, as "Evaluator does not crash" uses it), each program with no static error that the interpreter
   finishes within its step limit compiled where hazel-jit compiles it, run, and compared as the sweep compares (an error or
   an indeterminate result where the interpreter stops at the same; a result that is not a value, counted and not compared).
   A fixed seed, so a run is repeatable and a counterexample stays found. Slow (the full tests), as the generator's other
   properties are; the counts at the end of the run, after the sweep's. */
let random_agrees = (exp: Exp.t): bool => {
  incr(random_made);
  switch (Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp)) {
  | exception _ => true
  | (info_map, _) when Statics.Map.error_ids(info_map) != [] => true
  | (_, elab) =>
    incr(random_typed);
    switch (
      Evaluator.evaluate_and_limit(
        ~env=Builtins.env_init,
        ~step_limit=10000,
        elab,
      )
    ) {
    | exception _ => true
    | Evaluator.StepLimitExceeded => true
    | Evaluator.LimitedCompleted((result, _)) =>
      incr(random_finished);
      switch (HazelJit.try_compile(~env=Builtins.env_init, elab)) {
      | exception _ => true
      | Error(_) => true
      | Ok(js_src) =>
        incr(random_compiled);
        switch (run_js(HazelJit.Runtime.source, js_src)) {
        | exception (Js_error.Exn(e))
            when
              switch (invalid_of(Js_error.message(e))) {
              | Some(err) => stuck_at(result, err)
              | None => false
              } =>
          incr(random_agreed);
          true;
        | exception (Js_error.Exn(e))
            when indet_reached(Js_error.message(e), result) =>
          incr(random_agreed);
          true;
        | exception (Js_error.Exn(e)) =>
          QCheck.Test.fail_report(
            "the compiled JS threw: "
            ++ one_line(
                 Js_error.message(e)
                 ++ "; the interpreter: "
                 ++ Exp.show(result),
               ),
          )
        | got =>
          switch (agree(result, got)) {
          | None =>
            incr(random_agreed);
            true;
          | Some(d) when starts_with(not_a_value, d) =>
            incr(random_not_values);
            true;
          | Some(d) =>
            QCheck.Test.fail_report(
              "differs from the interpreter: " ++ one_line(d),
            )
          }
        };
      };
    };
  };
};
let random_programs =
  QCheck_alcotest.to_alcotest(
    ~rand=Stdlib.Random.State.make([|903|]),
    QCheck.Test.make(
      ~name=
        "hazel-jit gives the interpreter's answer on random programs (ticket 903)",
      ~count=2000,
      QCheck_Util.arb_exp(~minimal_idents=true, 30),
      random_agrees,
    ),
  );

/* (^ticket(903)) A floor on what the sweep compiles: a change that leaves more of the evaluator's programs to the
   interpreter fails here, where before it went unnoticed (a program not compiled cannot disagree). The floor is the count
   of 2026-11-27 (CI run 46079274764: 234 of 289 compiled; mixed mode, 6 programs with a function compiled); raise it as
   more compiles. Checked when the whole suite ran, or the whole sweep did (a run of some tests alone, `test NAME`,
   sweeps fewer); a whole run that sweeps fewer than swept_floor fails, so removing evaluator tests cannot quietly turn
   the floor off. This suite runs after the evaluator's (haz3ltest.re), so the sweep is done. */
let compiled_floor = 234;
let mixed_floor = 6;
let swept_floor = 289;
let whole_run = !Array.exists(Stdlib.Sys.argv, ~f=a => a == "test");
let floor_test =
  test_case(
    "the sweep compiles no fewer programs than before (ticket 903)", `Quick, () =>
    if (whole_run || swept^ >= swept_floor) {
      check(
        bool,
        Printf.sprintf(
          "swept %d evaluator programs; the floor is %d",
          swept^,
          swept_floor,
        ),
        true,
        swept^ >= swept_floor,
      );
      check(
        bool,
        Printf.sprintf(
          "compiled %d of %d evaluator programs; the floor is %d",
          compiled^,
          swept^,
          compiled_floor,
        ),
        true,
        compiled^ >= compiled_floor,
      );
      check(
        bool,
        Printf.sprintf(
          "mixed mode: %d programs with a function compiled; the floor is %d",
          mixed_programs^,
          mixed_floor,
        ),
        true,
        mixed_programs^ >= mixed_floor,
      );
    }
  );

/* Every OCaml builtin either has a JS twin in the runtime (Runtime.builtins), is an operator compiled as its own code
   (op_fun), is an action compiled in act mode (act_names), or is listed here as not compiled yet (a program that uses
   it is left to the interpreter). A builtin added to Builtins fails this test until it is one of these, so the JS
   runtime cannot fall behind unnoticed. */
let not_in_runtime = [
  "bool_of_float",
  "bool_of_int",
  "bool_of_nat",
  "bool_of_sint",
  "bool_of_string",
  "color_darken",
  "color_fade",
  "color_lighten",
  "color_lightness",
  "color_mix",
  "color_rotate",
  "color_saturate",
  "color_with_lightness",
  "float_clamp",
  "float_of_bool",
  "group_by_label",
  "int_of_bool",
  "int_of_nat",
  "is_infinite",
  "monus",
  "nat_mod",
  "nat_of_bool",
  "nat_of_float",
  "nat_of_int",
  "nat_of_sint",
  "nat_of_string",
  "print",
  "sint_of_bool",
  "sint_of_nat",
  "sint_of_string",
  "string_unescaped",
];
let builtins_covered =
  test_case(
    "every builtin is in the runtime, or listed as not",
    `Quick,
    () => {
      let missing =
        List.filter_map(Builtins.forms_init, ~f=((name, _)) =>
          List.mem(HazelJit.Runtime.builtins, name, ~equal=String.equal)
          || Option.is_some(HazelJit.op_fun(name))
          || List.mem(HazelJit.act_names, name, ~equal=String.equal)
          || List.mem(not_in_runtime, name, ~equal=String.equal)
            ? None : Some(name)
        );
      check(
        list(string),
        "builtins neither in the runtime nor listed",
        [],
        missing,
      );
    },
  );

let tests = (
  "HazelJit",
  loop_tests
  @ arg_tests
  @ more_tests
  @ invalid_tests
  @ big_int_tests
  @ mutual_tests
  @ partial_tests
  @ string_builtin_tests
  @ step_limit_tests
  @ host_builtin_tests
  @ undefined_tests
  @ positional_tests
  @ label_tests
  @ unicode_string_tests
  @ mixed_tests
  @ mixed_measured_tests
  @ List.map(diff_cases, ~f=diff_case)
  @ [
    agreement("arithmetic", "1 + 2 * 3 - 4 / 2"),
    agreement("floats", "1.5 *. 2. +. 0.25"),
    agreement(
      "a projection through a list, a table's column",
      "let t = [(name=\"a\", acne=true), (name=\"b\", acne=false)] in t.acne",
    ),
    agreement(
      "a projection of a tuple and of a list together",
      "let r = (a=1, rows=[(a=2), (a=3)]) in (r.a, r.rows.a)",
    ),
    /* (^ticket(847)) e.k read in place, $R.dot for the rest (HazelJit's Dot) */
    agreement(
      "a field read in place: a record in a variable, one made in place, one a function gives",
      "let p = (x = 3, y = 4) in let mk = fun n -> (x = n, y = n + 1) in (p.x, (x = 5, y = 6).y, mk(7).y, mk(mk(1).y).x)",
    ),
    agreement(
      "a projection through a list a function gives, read once",
      "let rows = fun n -> [(a = n), (a = n + 1)] in rows(4).a",
    ),
    agreement(
      "a record whose fields are h and t, and one with h alone",
      "let c = (h = 1, t = 2) in let d = (h = 10, w = 20) in c.h + c.t + d.h + d.w",
    ),
    /* (^ticket(847), decision 2) cells and constructors are {$h, $t} and {$c, $v}, keys no record has: a record shaped as
       the old ones were is a record to equality, the label builtins and the value boundary */
    agreement(
      "records shaped as cells and constructors once were, compared, extended and given back",
      "let a = (h = 1, t = 2) in let b = (c = \"Lt\") in let d = (c = \"Gt\", v = 3) in (a == (h = 1, t = 2), b == (c = \"Lt\"), d == (c = \"Gt\", v = 4), a, b, d)",
    ),
    agreement(
      "a list of records shaped as cells, a column of it, and a constructor holding one",
      "let rows = [(h = 1, t = 2), (h = 3, t = 4)] in (rows.h, rows, Some((c = \"x\", v = rows)))",
    ),
    agreement(
      "a label Object.prototype also has",
      "let r = (toString = 1, valueOf = 2, constructor = 3) in r.toString + r.valueOf + r.constructor",
    ),
    agreement(
      "a field of a partly labeled tuple, and of the empty list",
      "let q = (1, b = 2) in let es : [(a = Int)] = [] in (q.b, es.a)",
    ),
    test_case(
      "a field read in place, as compiled: the property itself, $R.dot only past it",
      `Quick,
      () => {
        let js = compiled_src("let p = (x = 3, y = 4) in p.x");
        check(
          bool,
          "reads [\"x\"]",
          true,
          contains(js, "[\"x\"] !== undefined"),
        );
        let js = compiled_src("let r = (toString = 1) in r.toString");
        check(
          bool,
          "toString by $R.dot alone",
          false,
          contains(js, "[\"toString\"]"),
        );
      },
    ),
    agreement("a function", "let f = fun x -> x * 2 in f(21)"),
    agreement(
      "recursion",
      "let fact = fun n -> if n == 0 then 1 else n * fact(n - 1) in fact(10)",
    ),
    agreement("a tuple pattern", "let (a, b) = (3, 4) in a * b"),
    agreement(
      "labels and projection",
      "let p = (x = 3, y = 4) in (p.x * 10 + p.y, p)",
    ),
    agreement(
      "a list, folded by a match",
      "let sum = fun xs -> case xs | [] => 0 | x :: rest => x + sum(rest) end in sum([1, 2, 3, 4])",
    ),
    agreement(
      "a list built",
      "let map = fun (f, xs) -> case xs | [] => [] | x :: r => f(x) :: map(f, r) end in map(fun x -> x * x, [1, 2, 3])",
    ),
    agreement(
      "constructors with payloads",
      "type Shape = + Circle(Float) + Rect(Float, Float) in let area = fun s : Shape -> case s | Circle(r) => 3.14 *. r *. r | Rect(w, h) => w *. h end in (area(Circle(1.)), area(Rect(2., 3.)), Rect(1., 2.))",
    ),
    agreement(
      "options",
      "let f = fun x -> if x > 0 then Some(x) else None in (f(3), f(0 - 1))",
    ),
    agreement("strings", {|"a" ++ string_of_int(42) ++ "b"|}),
    agreement(
      "structural equality",
      {|([1, 2] == [1, 2], (1, "a") == (1, "b"), Some(3) == Some(3), [1] == [1, 2])|},
    ),
    agreement("list concatenation", "[1, 2] @ [3]"),
    agreement(
      "closures",
      "let add = fun x -> fun y -> x + y in let add5 = add(5) in add5(10)",
    ),
    agreement(
      "nested patterns",
      "case (1, [2, 3]) | (a, b :: c) => a + b | _ => 0 end",
    ),
    agreement("float builtins", "sqrt(16.) +. float_of_int(2)"),
    agreement("a function is a function", "fun x -> x + 1"),
    agreement("the Petri net rule", petri),
    agreement(
      "a module, a member using another",
      "module M = { let x = 1; let f = fun y -> y + x } in M.f(41)",
    ),
    agreement(
      "a module as a value",
      {|module M = { let x = 1; let y = (2, "b") } in M|},
    ),
    agreement("the length builtin", "length([1, 2, 3])"),
    agreement("the map builtin", "map([1, 2, 3], fun x -> x * 2)"),
    /* (^ticket(915), trial/915-cells) arrays, cells and actions: the interpreter's run_act and compiled code's action
       mode give the same answers */
    agreement(
      "an action: a cell written, then read",
      "let a = floats32(3) in run_act(bind(set(cell(a, 1), 2.5), fun _ -> get(cell(a, 1))))",
    ),
    agreement(
      "an action: each writes a row, then a cell is read",
      "let a = floats32(4) in run_act(bind(each(0, 4, fun i -> set(cell(a, i), float_of_int(i) *. 1.5)), fun _ -> get(cell(a, 3))))",
    ),
    agreement(
      "an action: a float stored as 32 bits",
      "let a = floats32(1) in run_act(bind(set(cell(a, 0), 0.1), fun _ -> get(cell(a, 0))))",
    ),
    agreement(
      "an action: a byte wraps",
      "let b = bytes(1) in run_act(bind(set(cell(b, 0), 300), fun _ -> get(cell(b, 0))))",
    ),
    agreement(
      "an action as a value, run twice",
      "let a = ints32(2) in let w = fun v -> set(cell(a, 0), v) in run_act(bind(w(7), fun _ -> bind(w(9), fun _ -> get(cell(a, 0)))))",
    ),
    agreement(
      "an action: a let and an if inside",
      "let a = floats32(2) in let r = run_act(bind(set(cell(a, 0), 4.), fun _ -> bind(get(cell(a, 0)), fun x -> let y = x *. 2. in if y >. 5. then set(cell(a, 1), y) else pure(())))) in peek(a, 1)",
    ),
    /* (trial/915-cells-types) the same, annotated with Cell(T) and Act(T): the types erased by both */
    agreement(
      "an action typed: a writer Float -> Act(())",
      "let a = floats32(2) in let w : Float -> Act(()) = fun v -> set(cell(a, 0), v) in run_act(bind(w(1.5), fun _ -> get(cell(a, 0))))",
    ),
    agreement(
      "an action typed: a cell annotated Cell(Float)",
      "let a = floats32(3) in let c : Cell(Float) = cell(a, 2) in run_act(bind(set(c, 4.25), fun _ -> get(c)))",
    ),
    agreement(
      "an action typed: its answer Act(Float)",
      "let a = floats32(1) in let m : Act(Float) = bind(set(cell(a, 0), 2.), fun _ -> get(cell(a, 0))) in run_act(m) +. 1.",
    ),
    agreement(
      "an action typed: a step (Int, Int) -> Act(()) in each",
      "let a = ints32(4) in let step : (Int, Int) -> Act(()) = fun (i, v) -> set(cell(a, i), v) in let r = run_act(each(0, 4, fun i -> step(i, i * i))) in peek(a, 3)",
    ),
    agreement(
      "an action typed: pure as Act(Int)",
      "let m : Act(Int) = pure(3) in run_act(m) + 1",
    ),
    /* ("close the speed gap", 2026-11-30) in an action, Int arithmetic written out (inline_ints): on numbers, past 2^53
       to a BigInt and back, a quotient toward zero, and its errors, as the helpers' */
    agreement(
      "an action: Int arithmetic inline, past 2^53 and back",
      "let a = ints32(1) in run_act(bind(get(cell(a, 0)), fun z -> let x = z + 9007199254740990 in let y = x + 5 in let w = y - 10 in pure((y, w, y * 3, w / 7, (0 - y) / 2, x * x, 7 / (z - 2), (z - 7) / 2))))",
    ),
    agreement(
      "an action: Int arithmetic inline on operands held first, in order",
      "let a = ints32(3) in run_act(bind(set(cell(a, 1), 6), fun _ -> bind(get(cell(a, 1)), fun v -> pure(((v * v) - (v + 1), (v - 2) * (v + 2), (v * 10) / (v - 3), peek(a, 1) + peek(a, 2)))))",
    ),
    agreement(
      "an action: 0 times a negative is 0, not -0",
      "let a = ints32(1) in run_act(bind(get(cell(a, 0)), fun z -> pure((1. /. float_of_int(z * (0 - 5)), 1. /. float_of_int((0 - 5) * z)))))",
    ),
    agreement(
      "0 times a negative is 0, not -0, through the runtime too",
      "let f = fun x -> x * (0 - 5) in 1. /. float_of_int(f(0))",
    ),
    agreement(
      "an action: dividing by zero stops the run",
      "let a = ints32(1) in run_act(bind(get(cell(a, 0)), fun d -> pure(7 / d)))",
    ),
    /* ("close the speed gap") an element read and its value tested: out of range below and above, each stops the run
       as the interpreter's is stuck */
    agreement(
      "an action: a read below the range stops the run",
      "let a = floats32(2) in run_act(get(cell(a, 0 - 1)))",
    ),
    agreement(
      "an action: a read past the end stops the run",
      "let a = floats32(2) in run_act(get(cell(a, 2)))",
    ),
    agreement(
      "an action: a write below the range stops the run",
      "let a = ints32(2) in run_act(set(cell(a, 0 - 1), 5))",
    ),
    agreement(
      "an action: a write past the end stops the run, after a write in range",
      "let a = ints32(2) in run_act(bind(set(cell(a, 1), 5), fun _ -> set(cell(a, 2), 6)))",
    ),
    agreement(
      "peek past the end stops the run",
      "let a = bytes(2) in peek(a, 2)",
    ),
    agreement(
      "an action: reads in range, each kind of array",
      "let f = floats32(2) in let b = bytes(2) in let n = ints32(2) in run_act(bind(set(cell(f, 1), 0.5), fun _ -> bind(set(cell(b, 1), 255), fun _ -> bind(set(cell(n, 1), 0 - 7), fun _ -> bind(get(cell(f, 1)), fun x -> bind(get(cell(b, 1)), fun y -> bind(get(cell(n, 1)), fun z -> pure((x, y, z, peek(f, 0), peek(n, 1))))))))))",
    ),
    /* ("close the speed gap") a read at an index past 2^53, a BigInt: the compiled run stops at IndexOutOfBounds (the old
       test, i >>> 0, threw a TypeError). Compiled only: the interpreter's index there is an OCaml int, 32 bits under
       js_of_ocaml */
    test_case(
      "an action: a read at an index past 2^53 stops the compiled run",
      `Quick,
      () =>
      List.iter(
        [
          "let a = floats32(2) in run_act(get(cell(a, 9007199254740993)))",
          "let a = bytes(2) in peek(a, 9007199254740993)",
        ],
        ~f=src =>
        switch (
          HazelJit.try_compile(
            ~env=Builtins.env_init,
            elaborate(parse_exp(src)),
          )
        ) {
        | Error(why) => fail("not compiled: " ++ why)
        | Ok(js) =>
          switch (run_js(HazelJit.Runtime.source, js)) {
          | _ => fail("read on past the end: " ++ src)
          | exception (Js_error.Exn(e)) =>
            check(
              string,
              "the error",
              "hazel-jit: invalid operation: IndexOutOfBounds",
              Js_error.message(e),
            )
          }
        }
      )
    ),
    /* ("close the speed gap") a short each written out counts no step; one over a range not written out still does */
    test_case(
      "an action: each over a short range written out counts no step",
      `Quick,
      () => {
        let js = src =>
          switch (
            HazelJit.try_compile(
              ~env=Builtins.env_init,
              elaborate(parse_exp(src)),
            )
          ) {
          | Ok(js) => js
          | Error(why) => fail("not compiled: " ++ why)
          };
        check(
          bool,
          "a step in each(0, 4, ...)",
          false,
          String.is_substring(
            js(
              "let a = ints32(4) in run_act(each(0, 4, fun i -> set(cell(a, i), i)))",
            ),
            ~substring="& 1023",
          ),
        );
        check(
          bool,
          "a step in each(0, size(a), ...)",
          true,
          String.is_substring(
            js(
              "let a = ints32(4) in run_act(each(0, size(a), fun i -> set(cell(a, i), i)))",
            ),
            ~substring="& 1023",
          ),
        );
        check(
          bool,
          "Int arithmetic written out in the action",
          true,
          String.is_substring(
            js(
              "let a = ints32(4) in run_act(each(0, size(a), fun i -> set(cell(a, i), i * 3 + 1)))",
            ),
            ~substring=" <= 9007199254740991",
          ),
        );
      },
    ),
    agreement(
      "an action: each over a short range written out still runs every turn",
      "let a = ints32(3) in run_act(bind(each(0, 3, fun i -> set(cell(a, i), i * i + 1)), fun _ -> bind(get(cell(a, 0)), fun x -> bind(get(cell(a, 2)), fun y -> pure(x + y)))))",
    ),
    /* (^ticket(915), trial/915-cells-syntax) the action syntax (let x <- m in e, a[i], :=, and ; after an action), read
       as the hazeljs library reads it (parse_fast) */
    agreement_fast(
      "the action syntax: :=, ; after an action, let <- and a[i]",
      "let a = floats32(2) in run_act(a[0] := 2.5; let x <- a[0] in a[1] := x +. 1.; a[1])",
    ),
    agreement_fast(
      "the action syntax: each writes by :=, then a read",
      "let a = ints32(4) in run_act(each(0, 4, fun i -> a[i] := i * 3); let s <- a[3] in pure(s))",
    ),
    agreement_fast(
      "the action syntax: actions as values, bound by <-",
      "let a = floats32(3) in let inc = fun k -> (let v <- a[k] in a[k] := v +. 1.) in run_act(let _ <- inc(0) in let _ <- inc(0) in let _ <- inc(2) in let x <- a[0] in let y <- a[2] in pure(x +. y))",
    ),
    agreement_fast(
      "the action syntax: a pattern at <-",
      "run_act(let (p, q) <- pure((1, 2)) in pure(p + q))",
    ),
    agreement_fast(
      "the action syntax: c := v, c a cell",
      "let b = bytes(2) in let c = cell(b, 1) in run_act(c := 300; get(c))",
    ),
    agreement_fast(
      "the action syntax: a call of the program's own before ; is not an action by its form, and is dropped",
      "let a = ints32(1) in let w = fun v -> a[0] := v in run_act(w(5); a[0])",
    ),
    agreement_fast(
      "the action syntax: a set of the program's own does not change what := means",
      "let set = fun (c, v) -> pure(0) in let a = ints32(1) in run_act(a[0] := 7; a[0])",
    ),
    agreement_fast(
      "the action syntax, typed with Cell and Act",
      "let f : (Cell(Float), Float) -> Act(()) = fun (c, v) -> c := v in let a = floats32(1) in run_act(let _ <- f(cell(a, 0), 1.5) in a[0])",
    ),
    /* (trial/915-cells-fields) records that can be written: obj copies a record into the store, field(o, "x") is the
       cell of its field x, fields(o) reads them all back; compiled, an object is a plain JS object, written in place */
    agreement(
      "an object: a field written, then the whole record read",
      {|let o = obj((x = 1, y = 2.5)) in run_act(bind(set(field(o, "x"), 5), fun _ -> fields(o)))|},
    ),
    agreement(
      "an object: a field read, then written from it",
      {|let o = obj((n = 3, s = "a")) in run_act(bind(get(field(o, "n")), fun v -> bind(set(field(o, "n"), v * 2), fun _ -> get(field(o, "n")))))|},
    ),
    agreement(
      "an object: the record it was made from stays a value",
      {|let r = (x = 1, y = 2) in let o = obj(r) in let u = run_act(set(field(o, "x"), 9)) in (r.x, run_act(get(field(o, "x"))))|},
    ),
    agreement(
      "an object: a field's cell as a value, each adding to it",
      {|let o = obj((sum = 0, k = 1)) in let c = field(o, "sum") in run_act(bind(each(0, 5, fun i -> bind(get(c), fun s -> set(c, s + i))), fun _ -> fields(o)))|},
    ),
    agreement(
      "an object: its field named by a string made at run time",
      {|let o = obj((ab = 1, b = 2)) in let k = "a" ++ "b" in run_act(bind(set(field(o, k), 7), fun _ -> fields(o)))|},
    ),
    agreement(
      "an object: a field it does not have stops both",
      {|let o = obj((x = 1)) in run_act(get(field(o, "nope")))|},
    ),
    agreement(
      "an object typed: Obj((x = Int, y = Float)) and its answer Act((x = Int, y = Float))",
      {|let o : Obj((x = Int, y = Float)) = obj((x = 1, y = 2.)) in let m : Act((x = Int, y = Float)) = bind(set(field(o, "y"), 0.5), fun _ -> fields(o)) in run_act(m)|},
    ),
    agreement_fast(
      "an object, with the action syntax: c := v, let <-, ;",
      {|let o = obj((x = 1, y = 2)) in run_act(field(o, "x") := 5; let y <- get(field(o, "y")) in field(o, "y") := y + 10; fields(o))|},
    ),
    /* (trial/915-cells-fields) a run with a scope: run_in : forall a -> (forall s -> ST(s, a)) -> a, the actions with a
       scope applied to types; both erase the types */
    agreement(
      "a run with a scope: an array made, written and read in it",
      "run_in@<Float>(typfun s -> bind_in@<s>@<Floats32In(s)>@<Float>(floats32_in@<s>(2), fun a -> bind_in@<s>@<()>@<Float>(lift_in@<s>@<()>(set(cell(a, 1), 2.5)), fun _ -> lift_in@<s>@<Float>(get(cell(a, 1))))))",
    ),
    agreement(
      "a run with a scope: an action of no scope, lifted, on an array made outside it",
      "let b = ints32(2) in run_in@<Int>(typfun s -> bind_in@<s>@<()>@<Int>(lift_in@<s>@<()>(set(cell(b, 0), 7)), fun _ -> lift_in@<s>@<Int>(get(cell(b, 0)))))",
    ),
    agreement(
      "a run with a scope: pure_in, its answer used",
      "run_in@<Int>(typfun s -> pure_in@<s>@<Int>(3)) + 1",
    ),
    agreement(
      "a run with a scope: a cell of the scope written and read, cell_in, set_in, get_in",
      "run_in@<Float>(typfun s -> bind_in@<s>@<Floats32In(s)>@<Float>(floats32_in@<s>(3), fun a -> bind_in@<s>@<()>@<Float>(set_in@<s>(cell_in@<s>(a, 2), 1.25), fun _ -> get_in@<s>(cell_in@<s>(a, 2)))))",
    ),
    agreement(
      "the fold_left builtin",
      "fold_left([1, 2, 3], fun (acc, x) -> acc + x, 10)",
    ),
    comes_back(
      "back: whole floats stay floats, by their constructors' types",
      "type A = + SetX(Float) + Pick(Int) + Move((x = Float, y = Float)) in [SetX(3.), Pick(2), Move((x = 1., y = 2.5))]",
    ),
    comes_back(
      "back: through a type alias",
      "type P = (x = Float, y = Float) in type A = + Go(P) + Stop in (Go((x = 2., y = 3.)), Stop)",
    ),
    comes_back(
      "back: labels with no type to go by",
      {|(a = 1, b = "x", c = [true, false])|},
    ),
    comes_back("back: the Petri net rule's commands", petri),
    not_compiled("a hole", "1 + ?", "a hole"),
    /* (a cast through ? can fail at run time, where the interpreter stops and erased types run on) */
    not_compiled("a type hole", "(1 : ?) + 1", "a type hole"),
    not_compiled(
      "a cast through a type hole, the evaluator's ascription around a deferral",
      "let f : [Int] -> ? = fun xs -> xs in f([1.0, 2.0] : ?)",
      "a type hole",
    ),
  ]
  @ [builtins_covered, floor_test, random_programs],
);
