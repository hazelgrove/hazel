/* Hazel as a JS library (HazelLibCore, window.Hazel): what a page gets
   back from a program, as JS values, and a Hazel function called from JS. */
open Alcotest;
open Js_of_ocaml;
open Poly;

let json = (v: Js.Unsafe.any): string =>
  Js.to_string(Js.Unsafe.meth_call(Js._JSON, "stringify", [|v|]));

let value = (text: string): Js.Unsafe.any =>
  Js.Unsafe.get(HazelLibCore.run(text), "value");

let errors = (text: string): int =>
  Js.Unsafe.get(Js.Unsafe.get(HazelLibCore.run(text), "errors"), "length");

let call = (f: Js.Unsafe.any, args: list(Js.Unsafe.any)): Js.Unsafe.any =>
  Js.Unsafe.fun_call(f, Array.of_list(args));

let num = (n: float) => Js.Unsafe.inject(Js.number_of_float(n));

let as_js = (j: string): Js.Unsafe.any =>
  Js.Unsafe.meth_call(
    Js._JSON,
    "parse",
    [|Js.Unsafe.inject(Js.string(j))|],
  );

let is = (what, expected, text) =>
  test_case(what, `Quick, () =>
    check(string, text, expected, json(value(text)))
  );

/* ^ticket(547): the value the library hands JS, as a term: the program
   evaluated as run evaluates it */
let evaluated = (text: string): Language.Exp.t =>
  switch (HazelLibCore.term_of(text)) {
  | None => fail("the program does not parse")
  | Some(term) =>
    HazelLibCore.evaluate(snd(HazelLibCore.analyze_term(term)))
  };

/* Whether a term is a closure whose environment binds x */
let rec holds = (x: string, e: Language.Exp.t): bool =>
  switch (e.term) {
  | Parens(e) => holds(x, e)
  | Closure(env, _) => Option.is_some(Language.Environment.lookup(env, x))
  | _ => false
  };

/* A term's printed length: a closure's environment is left out of it
   (Grammar's Closure, [@show.opaque]), a value written into a body is not */
let printed = (e: Language.Exp.t): int =>
  String.length(Language.Exp.show(e));

/* The text of a value JS cannot take ({hazel: ...}) */
let hazel = (v: Js.Unsafe.any): string =>
  Js.to_string(Js.Unsafe.coerce(Js.Unsafe.get(v, "hazel")));

let contains = (s: string, sub: string): bool =>
  String.is_substring(s, ~substring=sub);

/* A function holding a list of n it built, called with k */
let holding = n =>
  Printf.sprintf(
    "let build : (Int, [Int]) -> [Int] = fun (n, acc) -> if n == 0 then acc else build(n - 1, n :: acc) in let held = build(%d, []) in fun k -> let u = held in k + 1",
    n,
  );

/* A program of modules as the Scripting panel gives it: the preamble,
   📚 Common, the trap room, and the tail (Test_ModuleProgram has the
   texts) */
module Panel = Test_ModuleProgram;

let spec = (~common=Panel.common, ~trap=Panel.trap, ~tail=Panel.tail, ()) =>
  HazelLibCore.js_object([
    ("preamble", HazelLibCore.js_string(Panel.preamble)),
    (
      "modules",
      HazelLibCore.js_array([
        HazelLibCore.js_object([
          ("name", HazelLibCore.js_string("Common")),
          ("text", HazelLibCore.js_string(common)),
        ]),
        HazelLibCore.js_object([
          ("name", HazelLibCore.js_string("TrapRoom")),
          ("text", HazelLibCore.js_string(trap)),
        ]),
      ]),
    ),
    ("tail", HazelLibCore.js_string(tail)),
  ]);

/* A body as the panel puts it in the program today (scriptBody): without a
   last `;`, and trimmed */
let script_body = (text: string): string => {
  let right = Str.global_replace(Str.regexp("[ \t\n\r]+$"), "", text);
  let n = String.length(right);
  String.strip(
    n > 0 && Char.equal(right.[n - 1], ';')
      ? String.sub(right, ~pos=0, ~len=n - 1) : text,
  );
};

/* The program as the panel joins it today, as text (scriptProgram in
   kids-choice-games, dress-up/js/25-scripting.js): each body as
   script_body gives it, and a blank one in its module's place */
let joined = (~common=Panel.common, ~trap=Panel.trap, ()) => {
  let or_else = (default, body) => String.equal(body, "") ? default : body;
  String.concat(
    ~sep="\n",
    [
      Panel.preamble,
      "module Common = {\n"
      ++ or_else("let nothing = ()", script_body(common))
      ++ "\n} in",
      "module TrapRoom = {\n"
      ++ or_else(
           "let on_event = fun (g, e) : (Globals, Event) -> Done",
           script_body(trap),
         )
      ++ "\n} in",
      Panel.tail,
    ],
  );
};

/* A pull of the left lever, as the game asks a room's rule */
let pull_left = (rules: Js.Unsafe.any): string =>
  json(
    call(
      Js.Unsafe.get(rules, "trap_room"),
      [
        as_js("{\"lever_L\":true,\"lever_R\":false,\"wiring\":\"normal\"}"),
        as_js("{\"tag\":\"Pull\",\"value\":\"L\"}"),
      ],
    ),
  );

let field = (o: Js.Unsafe.any, k: string): Js.Unsafe.any =>
  Js.Unsafe.get(o, k);

let is_ok = (r: Js.Unsafe.any): bool =>
  Js.to_bool(Js.Unsafe.coerce(field(r, "ok")));

/* each error's module, "(program)" for null */
let error_modules = (r: Js.Unsafe.any): list(string) =>
  Array.to_list(Js.to_array(Js.Unsafe.coerce(field(r, "errors"))))
  |> List.map(~f=e => {
       let m = field(e, "module");
       Js.Unsafe.equals(m, Js.null)
         ? "(program)" : Js.to_string(Js.Unsafe.coerce(m));
     });

let tests = (
  "HazelLib",
  [
    is("a number", "3", "1 + 2"),
    is("a list of booleans", "[true,false]", "[true, false]"),
    is("a string", "\"ab\"", "\"a\" ++ \"b\""),
    is(
      "a labeled tuple, as an object",
      "{\"x\":1,\"y\":\"a\"}",
      "(x = 1, y = \"a\")",
    ),
    is("a tuple, as an array", "[1,true]", "(1, true)"),
    is("a labeled tuple of one field, as an object", "{\"x\":1}", "(x = 1)"),
    is("unit, as null", "null", "()"),
    is(
      "a constructor, applied",
      "{\"tag\":\"B\",\"value\":3}",
      "type T = + A + B(Int) in B(3)",
    ),
    is(
      "a constructor alone",
      "{\"tag\":\"A\"}",
      "type T = + A + B(Int) in A",
    ),
    test_case(
      "errors are reported, and the program still runs",
      `Quick,
      () => {
        check(int, "1 + true has an error", 1, min(1, errors("1 + true")));
        check(int, "1 + 2 has none", 0, errors("1 + 2"));
      },
    ),
    test_case(
      "a function comes back as a JS function",
      `Quick,
      () => {
        let f = value("fun x -> x + 1");
        check(string, "its type", "function", Js.to_string(Js.typeof(f)));
        check(string, "called with 41", "42", json(call(f, [num(41.)])));
      },
    ),
    test_case(
      "a curried function's inner function keeps its first argument",
      `Quick,
      () => {
        let f = value("fun a -> fun b -> a * 10 + b");
        check(
          string,
          "called with 4, then 2",
          "42",
          json(call(call(f, [num(4.)]), [num(2.)])),
        );
      },
    ),
    test_case(
      "a function made by a call keeps what it captured",
      `Quick,
      () => {
        let mk =
          value(
            "let len = fun xs -> case xs | [] => 0 | _ :: t => 1 + len(t) end in fun xs -> fun i -> len(xs) + i",
          );
        let g = call(mk, [as_js("[5, 6, 7]")]);
        check(
          string,
          "len([5, 6, 7]) + 39",
          "42",
          json(call(g, [num(39.)])),
        );
      },
    ),
    /* ^ticket(547): a returned function holds its environment by reference,
       so a list it captured is not written into its body, where every call
       from JS would evaluate it again, part by part (^report(29)): the
       function is a closure holding the list, and it is the same term
       whatever the list's size */
    test_case(
      "a held list stays in the function's environment, not its body",
      `Quick,
      () => {
        let (small, large) = (
          evaluated(holding(10)),
          evaluated(holding(400)),
        );
        check(
          bool,
          "a closure holding the list",
          true,
          holds("held", large),
        );
        check(
          int,
          "printed, 10 against 400",
          printed(small),
          printed(large),
        );
        check(
          string,
          "called from JS",
          "42",
          json(call(value(holding(400)), [num(41.)])),
        );
      },
    ),
    /* and a function a JS call returns, holding a list the call built: the
       call is applied unfinished too (HazelLibCore.apply, ^ticket(547)) */
    test_case(
      "a function a call returns keeps the list it built in its environment",
      `Quick,
      () => {
        let hold = "let build = fun (n, acc) -> if n == 0 then acc else build(n - 1, n :: acc) in fun n -> let held = build(n, []) in fun k -> let u = held in k + 1";
        let returned = n =>
          HazelLibCore.apply(evaluated(hold), HazelLibCore.of_js(num(n)));
        let (small, large) = (returned(10.), returned(400.));
        check(
          bool,
          "a closure holding the list",
          true,
          holds("held", large),
        );
        check(
          int,
          "printed, 10 against 400",
          printed(small),
          printed(large),
        );
        check(
          string,
          "called from JS",
          "42",
          json(call(call(value(hold), [num(400.)]), [num(41.)])),
        );
      },
    ),
    /* ^ticket(552): what a call costs does not grow with what its function
       holds. The evaluator's passes for a call from JS, counted, are the
       same for a held list of 100 and of 10,000, for a function the program
       gives and for one a call returns: counts, not times, so the same on
       any machine. */
    test_case(
      "a call's passes are the same whatever its function holds",
      `Quick,
      () => {
        let passes = f => {
          Language.Evaluator.passes := 0;
          check(string, "the answer", "42", json(call(f, [num(41.)])));
          Language.Evaluator.passes^;
        };
        check(
          int,
          "passes, 100 against 10,000",
          passes(value(holding(100))),
          passes(value(holding(10000))),
        );
        let hold =
          value(
            "let build : (Int, [Int]) -> [Int] = fun (n, acc) -> if n == 0 then acc else build(n - 1, n :: acc) in fun n -> let held = build(n, []) in fun k -> let u = held in k + 1",
          );
        check(
          int,
          "passes, returned by a call, 100 against 10,000",
          passes(call(hold, [num(100.)])),
          passes(call(hold, [num(10000.)])),
        );
      },
    ),
    /* ^ticket(551): a handle carries a value converted once */
    test_case(
      "a handle stands for its value, in a call and in a tuple of arguments",
      `Quick,
      () => {
        let h = HazelLibCore.handle_of(as_js("[5, 6, 7]"));
        let len =
          value(
            "let len = fun xs -> case xs | [] => 0 | _ :: t => 1 + len(t) end in len",
          );
        check(string, "len of the handle", "3", json(call(len, [h])));
        check(string, "again", "3", json(call(len, [h])));
        let f =
          value("fun (xs, i) -> case xs | [] => i | x :: _ => x + i end");
        check(
          string,
          "with a number beside it",
          "42",
          json(call(f, [h, num(37.)])),
        );
        let obj = as_js("{\"x\":1,\"y\":2}");
        check(
          string,
          "an object without the key is converted as before",
          "3",
          json(
            call(value("fun r : (x = Int, y = Int) -> r.x + r.y"), [obj]),
          ),
        );
      },
    ),
    test_case(
      "a handle nests in an object or array, in a handle, and in a typed parameter",
      `Quick,
      () => {
        let h = HazelLibCore.handle_of(as_js("[5, 6, 7]"));
        let first =
          value(
            "fun r : (xs = [Int], n = Int) -> case r.xs | x :: _ => x + r.n end",
          );
        let o = HazelLibCore.js_object([("xs", h), ("n", num(1.))]);
        check(string, "in an object", "6", json(call(first, [o])));
        let head = value("fun xs -> case xs | [] => 0 | x :: _ => x end");
        let h2 = HazelLibCore.handle_of(h);
        check(string, "a handle of a handle", "5", json(call(head, [h2])));
        let hr = HazelLibCore.handle_of(as_js("{\"x\":1,\"y\":2}"));
        check(
          string,
          "a labeled record to a typed parameter",
          "3",
          json(
            call(value("fun r : (x = Int, y = Int) -> r.x + r.y"), [hr]),
          ),
        );
        check(
          string,
          "a function is ()",
          "null",
          json(
            call(
              value("fun u -> u"),
              [
                HazelLibCore.handle_of(
                  Js.Unsafe.js_expr("(function () { return 1; })"),
                ),
              ],
            ),
          ),
        );
      },
    ),
    /* a handle is converted with no type, and read at the parameter's type
       where a call has one, as the JS value would have been (^ticket(736)) */
    test_case(
      "a handle is read at a typed parameter as its JS value is",
      `Quick,
      () => {
        let pair = value("fun (m, t) : (Int, Bool) -> if t then m else 0");
        let h = HazelLibCore.handle_of(as_js("[3, true]"));
        check(
          string,
          "a list as a typed tuple",
          "3",
          json(call(pair, [h])),
        );
        check(string, "again", "3", json(call(pair, [h])));
        let inc = value("fun x : Float -> x +. 1.");
        let five = HazelLibCore.handle_of(num(5.));
        check(string, "an Int as a Float", "6", json(call(inc, [five])));
        check(
          string,
          "as one of several arguments",
          "8",
          json(
            call(
              value("fun (a, b) : (Float, Float) -> a +. b"),
              [five, num(3.)],
            ),
          ),
        );
        let ps = HazelLibCore.handle_of(as_js("[[1, true], [2, false]]"));
        check(
          string,
          "tuples in a list, inside an object argument",
          "2",
          json(
            call(
              value(
                "fun r : (ps = [(Int, Bool)], n = Int) -> case r.ps | (m, t) :: _ => if t then m + r.n else 0 | _ => 0 end",
              ),
              [HazelLibCore.js_object([("ps", ps), ("n", num(1.))])],
            ),
          ),
        );
        let tree =
          HazelLibCore.handle_of(
            as_js(
              "{\"tag\":\"Flip\",\"value\":[2,{\"tag\":\"Flip\",\"value\":[3,{\"tag\":\"Done\"}]}]}",
            ),
          );
        let sum =
          value(
            "type Cmd = + Done + Flip(Int, Cmd) in\n"
            ++ "let sum = fun c : Cmd -> case c | Done => 0 | Flip(l, rest) => l + sum(rest) end in sum",
          );
        check(string, "a recursive type", "5", json(call(sum, [tree])));
        check(
          string,
          "with no type, still a list",
          "[3,true]",
          json(call(value("fun x -> x"), [h])),
        );
        let ty =
          switch (HazelLibCore.param_type(evaluated("fun x : Float -> x"))) {
          | Some(ty) => ty
          | None => fail("no parameter type")
          };
        check(
          bool,
          "read once a type: the same value at every call",
          true,
          phys_equal(
            HazelLibCore.handle_at(~recs=[], ty, five),
            HazelLibCore.handle_at(~recs=[], ty, five),
          ),
        );
      },
    ),
    test_case(
      "numeric handles preserve large integers and negative zero",
      `Quick,
      () => {
        let floatId = value("fun x : Float -> x");
        let intId = value("fun x : Int -> x");
        let large = HazelLibCore.handle_of(num(4294967296.));
        List.iter([floatId, intId, floatId], ~f=f =>
          check(
            string,
            "whole number",
            "4294967296",
            json(call(f, [large])),
          )
        );
        let zero = num(-0.);
        check(
          bool,
          "Object.is(result, -0)",
          true,
          Js.to_bool(
            Js.Unsafe.fun_call(
              Js.Unsafe.js_expr("Object.is"),
              [|call(floatId, [HazelLibCore.handle_of(zero)]), zero|],
            ),
          ),
        );
      },
    ),
    test_case(
      "unproductive recursive types fall back at each value position",
      `Quick,
      () => {
        open Language;
        let t_var = TyVar.of_written("t");
        let loop =
          Typ.temp(
            Rec(
              TPat.temp(Var(t_var)),
              Typ.temp(Parens(Typ.temp(Var(t_var)))),
            ),
          );
        List.iter(
          [(loop, "1"), (Typ.temp(List(loop)), "[1]")],
          ~f=((ty, text)) => {
            let raw = as_js(text);
            List.iter([raw, HazelLibCore.handle_of(raw)], ~f=j =>
              check(
                string,
                "untyped fallback",
                text,
                json(
                  HazelLibCore.to_js(HazelLibCore.of_js_at(~recs=[], ty, j)),
                ),
              )
            );
          },
        );
      },
    ),
    test_case(
      "a depth-25 shared handle tree stays shared",
      `Quick,
      () => {
        open HazelLibCore;
        let rec build = (depth, h) =>
          depth == 0
            ? h
            : build(
                depth - 1,
                handle_of(
                  js_object([
                    ("tag", js_string("Node")),
                    ("value", js_array([h, h])),
                  ]),
                ),
              );
        let tree = build(25, handle_of(as_js({|{"tag":"Leaf"}|})));
        let ty =
          switch (
            param_type(
              evaluated(
                "type Tree = + Leaf + Node(Tree, Tree) in fun x : Tree -> x",
              ),
            )
          ) {
          | Some(ty) => ty
          | None => fail("missing Tree parameter")
          };
        let rec shared = (depth, e: Language.Exp.t) =>
          switch (e.term) {
          | Ap(
              _,
              _,
              {
                term:
                  Tuple([
                    Language.Grammar.Unlabeled(left),
                    Language.Grammar.Unlabeled(right),
                  ]),
                _,
              },
            ) =>
            check(bool, "identical children", true, phys_equal(left, right));
            shared(depth - 1, left);
          | Constructor("Leaf", _) => check(int, "depth", 0, depth)
          | _ => fail("expected a typed tree")
          };
        shared(25, handle_at(~recs=[], ty, tree));
      },
    ),
    test_case(
      "snapshots reject cycles but preserve repeated JS objects",
      `Quick,
      () => {
        open HazelLibCore;
        let obj = js_object([]);
        Js.Unsafe.set(obj, "self", obj);
        switch (handle_of(obj)) {
        | _ => fail("accepted cycle")
        | exception (Js.Js_error.Exn(err)) =>
          check(
            bool,
            "controlled error",
            true,
            contains(Js.Js_error.message(err), "cyclic"),
          )
        };
        let child = as_js("[1]");
        switch (of_js(handle_of(js_array([child, child]))).term) {
        | ListLit([a, b]) =>
          check(bool, "shared child", true, phys_equal(a, b))
        | _ => fail("missing children")
        };
      },
    ),
    test_case(
      "a tagged snapshot alternates between record and sum",
      `Quick,
      () => {
        let obj =
          Js.Unsafe.js_expr(
            "({reads: 0, get tag(){this.reads++; return 'A'}, n: 3})",
          );
        let h = HazelLibCore.handle_of(obj);
        let record = value("fun r : (tag = String, n = Int) -> r.n");
        let sum =
          value(
            "type S = + A + B in fun x : S -> case x | A => 1 | B => 2 end",
          );
        List.iter(
          [(record, "3"), (sum, "1"), (record, "3"), (sum, "1")],
          ~f=((f, expected)) =>
          check(string, "typed reading", expected, json(call(f, [h])))
        );
        check(int, "tag reads", 1, Js.Unsafe.get(obj, "reads"));
        let tick =
          HazelLibCore.js_object([
            ("tag", HazelLibCore.handle_of(HazelLibCore.js_string("Tick"))),
          ]);
        let dispatch =
          value(
            "type E = + Tick + Stop in fun e : E -> case e | Tick => 1 | Stop => 0 end",
          );
        List.iter([tick, HazelLibCore.handle_of(tick)], ~f=x =>
          check(string, "nested tag", "1", json(call(dispatch, [x])))
        );
      },
    ),
    test_case(
      "closed payloads reuse the cache under recursive binders",
      `Quick,
      () => {
        open Language;
        let cmd_var = TyVar.of_written("Cmd");
        let payload = Typ.temp(List(Typ.temp(Atom(Float))));
        let cmd =
          Typ.temp(
            Rec(
              TPat.temp(Var(cmd_var)),
              Typ.temp(
                Prod([
                  Grammar.Unlabeled(payload),
                  Grammar.Unlabeled(Typ.temp(Var(cmd_var))),
                ]),
              ),
            ),
          );
        let h = HazelLibCore.handle_of(as_js("[1]"));
        let expected = HazelLibCore.handle_at(~recs=[], payload, h);
        let pair = HazelLibCore.js_array([h, num(0.)]);
        List.iter([pair, HazelLibCore.handle_of(pair)], ~f=j =>
          switch (HazelLibCore.of_js_at(~recs=[], cmd, j).term) {
          | Tuple([Grammar.Unlabeled(actual), _]) =>
            check(
              bool,
              "same closed payload",
              true,
              phys_equal(actual, expected),
            )
          | _ => fail("missing payload")
          }
        );
      },
    ),
    test_case(
      "open payloads distinguish recursive bindings",
      `Quick,
      () => {
        open Language;
        let t_var = TyVar.of_written("t");
        let payload = Typ.temp(List(Typ.temp(Var(t_var))));
        let h = HazelLibCore.handle_of(as_js("[1]"));
        let read = binder =>
          HazelLibCore.handle_at(~recs=[(t_var, binder)], payload, h);
        let floats =
          Typ.temp(Rec(TPat.temp(Var(t_var)), Typ.temp(Atom(Float))));
        let ints =
          Typ.temp(Rec(TPat.temp(Var(t_var)), Typ.temp(Atom(Int))));
        let first = read(floats);
        switch (first.term, read(ints).term) {
        | (
            ListLit([{ term: Atom(Float(_)), _ }]),
            ListLit([{ term: Atom(Int(_)), _ }]),
          ) =>
          check(bool, "same context", true, phys_equal(first, read(floats)))
        | _ => fail("mixed type contexts")
        };
      },
    ),
    test_case(
      "wide records follow parameter order",
      `Quick,
      () => {
        open Language;
        let names = List.init(1024, ~f=i => "field" ++ string_of_int(i));
        let obj =
          HazelLibCore.js_object(
            List.map(names, ~f=k => (k, HazelLibCore.js_string(k))),
          );
        let reversed = List.rev(names);
        let stringType = Typ.temp(Atom(String));
        let ty =
          Typ.temp(
            Prod(
              List.map(reversed, ~f=k => TupleEntry.labeled(k, stringType)),
            ),
          );
        switch (
          HazelLibCore.handle_at(~recs=[], ty, HazelLibCore.handle_of(obj)).
            term
        ) {
        | Tuple(xs) =>
          let field = (x: TupleEntry.t(Exp.t)) =>
            switch (
              TupleEntry.known_label_name(x),
              TupleEntry.value(x).term,
            ) {
            | (Some(k), Atom(String(v))) when String.equal(k, v) => k
            | _ => fail("wrong field")
            };
          check(list(string), "labels", reversed, List.map(xs, ~f=field));
        | _ => fail("missing record")
        };
      },
    ),
    test_case(
      "no key of its own makes an object a handle",
      `Quick,
      () => {
        let f =
          value(
            "fun r : (__hazelValue = Int, y = Int) -> r.__hazelValue + r.y",
          );
        check(
          string,
          "an object with a __hazelValue key, as handles once had",
          "3",
          json(call(f, [as_js("{\"__hazelValue\":1,\"y\":2}")])),
        );
        let g = value("fun x -> x");
        check(
          string,
          "a bare __hazelValue is not read as a Hazel value",
          "{\"__hazelValue\":7}",
          json(call(g, [as_js("{\"__hazelValue\":7}")])),
        );
      },
    ),
    test_case(
      "a handle shows nothing of its Hazel value and cannot be forged",
      `Quick,
      () => {
        let h = HazelLibCore.handle_of(as_js("[5, 6, 7]"));
        check(string, "a handle has no reachable properties", "{}", json(h));
        let g = value("fun x -> x");
        let copy =
          Js.Unsafe.fun_call(
            Js.Unsafe.js_expr("(h) => Object.assign({}, h)"),
            [|h|],
          );
        check(
          string,
          "a copy of a handle is no handle",
          "null",
          json(call(g, [copy])),
        );
      },
    ),
    /* A stuck form under a closure (a case on a hole, after a call) reads
       as {hazel: ...} with what it captured written in: to_js finishes it
       under its environment, as evaluate did before ^ticket(547) */
    test_case(
      "a stuck form a call returns reads with what it captured",
      `Quick,
      () => {
        let f = "fun x -> let a = x in case ? | 1 => a | _ => 3 end";
        check(
          bool,
          "a closure binding a",
          true,
          holds(
            "a",
            HazelLibCore.apply(evaluated(f), HazelLibCore.of_js(num(42.))),
          ),
        );
        let text = hazel(call(value(f), [num(42.)]));
        check(bool, "42 written in", true, contains(text, "Int 42"));
        check(bool, "no a left", false, contains(text, "Var \"a\""));
      },
    ),
    /* and its text, finished as evaluate finishes, is the same on every
       run: no source whitespace and no ids from the run */
    test_case("a value JS cannot take reads the same on every run", `Quick, () =>
      List.iter(
        [
          "let a = 5 in a + ?",
          "1 / 0",
          "let a = 5 in case ? | 1 => a | _ => 3 end",
        ],
        ~f=text => {
          let once = hazel(value(text));
          check(string, text ++ ", twice", once, hazel(value(text)));
          check(bool, text ++ ", no ids", false, contains(once, "Id.v"));
        },
      )
    ),
    test_case(
      "several arguments go to Hazel as a tuple",
      `Quick,
      () => {
        let f = value("fun (a, b) -> a * b");
        check(
          string,
          "called with 6 and 7",
          "42",
          json(call(f, [num(6.), num(7.)])),
        );
      },
    ),
    test_case(
      "an object goes to Hazel as a labeled tuple",
      `Quick,
      () => {
        let f = value("fun r : (x = Int, y = Int) -> r.x + r.y");
        check(
          string,
          "called with {x: 1, y: 2}",
          "3",
          json(call(f, [as_js("{\"x\":1,\"y\":2}")])),
        );
      },
    ),
    /* (^ticket(703)) a JS object's keys need not be in the labeled
       tuple's order: its fields go by label, a list field too */
    test_case(
      "an object's keys in another order than its type's fields",
      `Quick,
      () => {
        let x = value("fun (p : (x = Int, y = [Int])) -> p.x");
        check(
          string,
          "{y: [1], x: 5}, its x",
          "5",
          json(call(x, [as_js("{\"y\":[1],\"x\":5}")])),
        );
        let p = value("fun (p : (x = Int, y = [Int])) -> p");
        check(
          string,
          "{y: [1], x: 5}, back in the type's order",
          "{\"x\":5,\"y\":[1]}",
          json(call(p, [as_js("{\"y\":[1],\"x\":5}")])),
        );
        let aliased =
          value("type P = (x = Int, y = [Int]) in fun (p : P) -> p.x");
        check(
          string,
          "through a type's name",
          "7",
          json(call(aliased, [as_js("{\"y\":[1],\"x\":7}")])),
        );
        let nested =
          value("fun (p : (x = Int, y = [(a = Int, b = Bool)])) -> p.y");
        check(
          string,
          "objects in a list, each in another order",
          "[{\"a\":1,\"b\":true}]",
          json(
            call(nested, [as_js("{\"y\":[{\"b\":true,\"a\":1}],\"x\":2}")]),
          ),
        );
        let two =
          value("fun (m : (n = Int, ps = [Int]), e : Int) -> m.n + e");
        check(
          string,
          "one of several arguments",
          "5",
          json(call(two, [as_js("{\"ps\":[1],\"n\":4}"), num(1.)])),
        );
      },
    ),
    /* (^ticket(736)) a JS array is a tuple where the type wants a tuple, a
       list where it wants a list: by the parameter's declared type, down
       through a constructor's value and a recursive type */
    test_case(
      "an array where a tuple is expected",
      `Quick,
      () => {
        let f =
          value(
            "type S = + Two(Int, Bool) + One(Int) in\n"
            ++ "fun s : S -> case s | Two(m, t) => m + (if t then 100 else 0) | One(n) => n end",
          );
        check(
          string,
          "{tag: Two, value: [3, true]}",
          "103",
          json(call(f, [as_js("{\"tag\":\"Two\",\"value\":[3,true]}")])),
        );
        check(
          string,
          "{tag: One, value: 4}, as before",
          "4",
          json(call(f, [as_js("{\"tag\":\"One\",\"value\":4}")])),
        );
        let g =
          value("fun (m, t) : (Int, Bool) -> m + (if t then 100 else 0)");
        check(
          string,
          "one argument, [3, true]",
          "103",
          json(call(g, [as_js("[3,true]")])),
        );
        check(
          string,
          "two arguments, 3 and true, as before",
          "103",
          json(call(g, [num(3.), as_js("true")])),
        );
        let xs = value("fun xs : [Int] -> xs");
        check(
          string,
          "a list is still a list",
          "[1,2]",
          json(call(xs, [as_js("[1,2]")])),
        );
        let half = value("fun x : Float -> x /. 2.");
        check(
          string,
          "a whole number where a Float is expected",
          "1",
          json(call(half, [num(2.)])),
        );
        let tree = "{\"tag\":\"Flip\",\"value\":[2,{\"tag\":\"Flip\",\"value\":[3,{\"tag\":\"Done\"}]}]}";
        let sum =
          value(
            "type Cmd = + Done + Flip(Int, Cmd) in\n"
            ++ "let sum = fun c : Cmd -> case c | Done => 0 | Flip(l, rest) => l + sum(rest) end in sum",
          );
        check(
          string,
          "a command tree back in from JS, a recursive type",
          "5",
          json(call(sum, [as_js(tree)])),
        );
        let typed =
          value(
            "type Cmd = + Done + Flip(Int, Cmd) in\n"
            ++ "let sum : Cmd -> Int = fun c -> case c | Done => 0 | Flip(l, rest) => l + sum(rest) end in sum",
          );
        check(
          string,
          "the same, its type on the let rather than the parameter",
          "5",
          json(call(typed, [as_js(tree)])),
        );
      },
    ),
    /* the argument is bound in a fresh environment per call: one call's
       argument is not seen by the next, and a function that ignores its
       argument still returns */
    test_case(
      "the same function called twice, and one that ignores its argument",
      `Quick,
      () => {
        let f = value("fun xs : [Int] -> xs");
        check(
          string,
          "first call",
          "[1,2]",
          json(call(f, [as_js("[1,2]")])),
        );
        check(
          string,
          "second call, another argument",
          "[3]",
          json(call(f, [as_js("[3]")])),
        );
        check(
          string,
          "first argument again",
          "[1,2]",
          json(call(f, [as_js("[1,2]")])),
        );
        let k = value("fun x -> 7");
        check(string, "ignores 1", "7", json(call(k, [num(1.)])));
        check(
          string,
          "ignores a list",
          "7",
          json(call(k, [as_js("[1,2,3]")])),
        );
        let u = value("fun _ -> 7");
        check(string, "a wildcard, no argument", "7", json(call(u, [])));
      },
    ),
    /* the argument is taken as the value it is: the steps of a call do
       not grow with its size (inline, each node is stepped again) */
    test_case(
      "a call's steps do not grow with its argument",
      `Quick,
      () => {
        let f =
          switch (HazelLibCore.term_of("fun xs : [Int] -> 7")) {
          | Some(t) => HazelLibCore.evaluate(t)
          | None => fail("does not parse")
          };
        let steps = n => {
          let items =
            List.init(n, ~f=string_of_int) |> String.concat(~sep=",");
          let arg = HazelLibCore.of_js(as_js("[" ++ items ++ "]"));
          snd(HazelLibCore.apply_arg(f, arg)).step_count;
        };
        check(int, "2 items vs 200", steps(2), steps(200));
      },
    ),
    test_case(
      "a lever rule returns a command tree to interpret",
      `Quick,
      () => {
        let f =
          value(
            "type Cmd = + Done + Flip(Int, Cmd) in\n"
            ++ "type Event = + Pull(Int) in\n"
            ++ "fun e : Event -> case e | Pull(l) => Flip(l, Flip(l + 1, Done)) end",
          );
        check(
          string,
          "Pull(2)",
          "{\"tag\":\"Flip\",\"value\":[2,{\"tag\":\"Flip\",\"value\":[3,{\"tag\":\"Done\"}]}]}",
          json(call(f, [as_js("{\"tag\":\"Pull\",\"value\":2}")])),
        );
      },
    ),
    test_case(
      "a constructor argument, the parameter unascribed",
      `Quick,
      () => {
        let f =
          value(
            "type Cmd = + Done + Flip(Int, Cmd) in\n"
            ++ "type Event = + Pull(Int) in\n"
            ++ "fun e -> case e | Pull(l) => Flip(l, Flip(l + 1, Done)) end",
          );
        check(
          string,
          "Pull(2)",
          "{\"tag\":\"Flip\",\"value\":[2,{\"tag\":\"Flip\",\"value\":[3,{\"tag\":\"Done\"}]}]}",
          json(call(f, [as_js("{\"tag\":\"Pull\",\"value\":2}")])),
        );
      },
    ),
    test_case(
      "a constructor argument with no value, the parameter ascribed",
      `Quick,
      () => {
        let f =
          value(
            "type Event = + Tick + Pull(Int) in\n"
            ++ "fun e : Event -> case e | Tick => 0 | Pull(l) => l end",
          );
        check(
          string,
          "Tick",
          "0",
          json(call(f, [as_js("{\"tag\":\"Tick\"}")])),
        );
        check(
          string,
          "Pull(5)",
          "5",
          json(call(f, [as_js("{\"tag\":\"Pull\",\"value\":5}")])),
        );
      },
    ),
    /* ^ticket(482): the Scripting panel's rules take the game's state and the event as one ascribed tuple,
       fun (g, e) : (Globals, Event) -> ..., and the page calls them with two arguments */
    test_case(
      "a constructor inside an ascribed tuple of arguments, as the Scripting panel calls its rules",
      `Quick,
      () => {
        let f =
          value(
            "type Cmd = + Done + Flip(String, Cmd) in\n"
            ++ "type Event = + Pull(String) in\n"
            ++ "type Globals = (lever_L = Bool, lever_R = Bool, wiring = String) in\n"
            ++ "fun (g, e) : (Globals, Event) -> case e | Pull(s) => Flip(s, Done) end",
          );
        check(
          string,
          "Pull(\"L\")",
          "{\"tag\":\"Flip\",\"value\":[\"L\",{\"tag\":\"Done\"}]}",
          json(
            call(
              f,
              [
                as_js(
                  "{\"lever_L\":true,\"lever_R\":false,\"wiring\":\"normal\"}",
                ),
                as_js("{\"tag\":\"Pull\",\"value\":\"L\"}"),
              ],
            ),
          ),
        );
      },
    ),
    /* ^ticket(520): the panel's modules as one program, built by Hazel from
       their texts rather than joined by the page */
    test_case(
      "runProgram: the panel's four rules, as through today's text join",
      `Quick,
      () =>
      List.iter(
        [
          (
            "the shipped rule",
            Panel.trap,
            Some(
              "{\"tag\":\"Flip\",\"value\":[\"lever_L\",{\"tag\":\"Done\"}]}",
            ),
          ),
          (
            "Common.flip2",
            Panel.flip2_rule,
            Some(
              "{\"tag\":\"Flip\",\"value\":[\"lever_L\",{\"tag\":\"Flip\",\"value\":[\"lever_R\",{\"tag\":\"Done\"}]}]}",
            ),
          ),
          (
            "Say",
            Panel.say_rule,
            Some(
              "{\"tag\":\"Say\",\"value\":[\"hello from Hazel\",{\"tag\":\"Done\"}]}",
            ),
          ),
          ("Flip(1, Done), an error", Panel.error_rule, None),
        ],
        ~f=((what, trap, expected)) => {
          let joined = HazelLibCore.run(joined(~trap, ()));
          let program = HazelLibCore.run_program(spec(~trap, ()));
          let n = (r, k) => Js.Unsafe.get(field(r, k), "length");
          check(
            bool,
            what ++ ": errors, both ways",
            n(joined, "errors") > 0,
            n(program, "errors") > 0,
          );
          check(
            bool,
            what ++ ": ok",
            n(joined, "errors") == 0,
            Js.to_bool(Js.Unsafe.coerce(field(program, "ok"))),
          );
          let by_join = pull_left(field(joined, "value"));
          switch (expected) {
          | Some(expected) =>
            check(
              string,
              what ++ ": the joined text's pull",
              expected,
              by_join,
            )
          | None =>
            /* 1 : String stays stuck under elaboration's settling cast */
            let parsed = as_js(by_join);
            check(
              string,
              what ++ ": tag",
              "Flip",
              Js.to_string(Js.Unsafe.coerce(field(parsed, "tag"))),
            );
            let args =
              Js.to_array(Js.Unsafe.coerce(field(parsed, "value")));
            check(int, what ++ ": payload arity", 2, Array.length(args));
            let stuck = hazel(args[0]);
            check(
              bool,
              what ++ ": stuck cast on 1 : String",
              true,
              contains(stuck, "Int 1") && contains(stuck, "String"),
            );
            check(
              string,
              what ++ ": continuation",
              "{\"tag\":\"Done\"}",
              json(args[1]),
            );
          };
          check(
            string,
            what ++ ": runProgram's pull",
            by_join,
            pull_left(field(program, "value")),
          );
        },
      )
    ),
    test_case(
      "runProgram: an error carries its module",
      `Quick,
      () => {
        let r = HazelLibCore.run_program(spec(~trap=Panel.error_rule, ()));
        let errors = Js.to_array(Js.Unsafe.coerce(field(r, "errors")));
        check(bool, "there is one", true, Array.length(errors) > 0);
        Array.iter(errors, ~f=e =>
          check(
            string,
            "its module",
            "TrapRoom",
            Js.to_string(Js.Unsafe.coerce(field(e, "module"))),
          )
        );
      },
    ),
    test_case(
      "analyzeProgram: a hole is not ok, and is counted in its module",
      `Quick,
      () => {
        let r =
          HazelLibCore.analyze_program(
            spec(
              ~trap="let on_event = fun (g, e) : (Globals, Event) -> ?",
              (),
            ),
          );
        check(
          bool,
          "ok",
          false,
          Js.to_bool(Js.Unsafe.coerce(field(r, "ok"))),
        );
        check(
          string,
          "holes",
          "{\"Common\":0,\"TrapRoom\":1}",
          json(field(r, "holes")),
        );
        check(string, "programHoles", "0", json(field(r, "programHoles")));
        check(string, "errors", "[]", json(field(r, "errors")));
      },
    ),
    test_case(
      "analyzeProgram and runProgram say how long they took",
      `Quick,
      () => {
        /* (^ticket(671)) ms read 0, or a little below, in every build:
           the clock was read twice at the end */
        let ms = r => Js.float_of_number(Js.Unsafe.coerce(field(r, "ms")));
        let a = HazelLibCore.analyze_program(spec());
        check(bool, "analyzeProgram's ms is above 0", true, ms(a) > 0.);
        let r = HazelLibCore.run_program(spec());
        check(bool, "runProgram's ms is above 0", true, ms(r) > 0.);
      },
    ),
    test_case(
      "runProgram where it differs from today's text join, on purpose",
      `Quick,
      () => {
        let both = trap => (
          HazelLibCore.run(joined(~trap, ())),
          HazelLibCore.run_program(spec(~trap, ())),
        );
        /* a last `;`: the join drops it; to runProgram, as to the tile
           editor, the member after it is still to be written */
        let (by_join, by_program) = both(Panel.trap ++ ";");
        check(
          int,
          "a last `;`: the join has no errors",
          0,
          Js.Unsafe.get(field(by_join, "errors"), "length"),
        );
        check(
          bool,
          "a last `;`: runProgram is not ok",
          false,
          is_ok(by_program),
        );
        check(
          string,
          "a last `;`: a hole in TrapRoom",
          "{\"Common\":0,\"TrapRoom\":1}",
          json(field(by_program, "holes")),
        );
        /* a blank room: the join gives it a rule that does nothing;
           runProgram, the empty module, which has no on_event */
        let (by_join, by_program) = both("  \n");
        check(
          string,
          "a blank room: the join's pull",
          "{\"tag\":\"Done\"}",
          pull_left(field(by_join, "value")),
        );
        check(bool, "a blank room: not ok", false, is_ok(by_program));
        check(
          list(string),
          "a blank room: the error is the room's",
          ["TrapRoom"],
          error_modules(by_program),
        );
      },
    ),
    test_case(
      "runProgram as today's text join: a blank Common",
      `Quick,
      () => {
        let by_join =
          HazelLibCore.run(joined(~common="", ~trap=Panel.say_rule, ()));
        let by_program =
          HazelLibCore.run_program(
            spec(~common="", ~trap=Panel.say_rule, ()),
          );
        check(bool, "ok", true, is_ok(by_program));
        check(
          string,
          "the same pull",
          pull_left(field(by_join, "value")),
          pull_left(field(by_program, "value")),
        );
      },
    ),
    test_case(
      "analyzeProgram: a closer left out, or one too many, is incomplete in its module",
      `Quick,
      () =>
      List.iter(
        [
          (
            "a stray } in Common",
            Panel.common_stray_brace,
            Panel.flip2_rule,
            "{\"Common\":1,\"TrapRoom\":0}",
          ),
          (
            "Common missing its last )",
            Panel.common_missing_paren,
            Panel.flip2_rule,
            "{\"Common\":1,\"TrapRoom\":0}",
          ),
          (
            "TrapRoom missing its end",
            Panel.common,
            Panel.trap_missing_end,
            "{\"Common\":0,\"TrapRoom\":1}",
          ),
        ],
        ~f=((what, common, trap, expected)) => {
          let r = HazelLibCore.analyze_program(spec(~common, ~trap, ()));
          check(bool, what ++ ": ok", false, is_ok(r));
          check(
            string,
            what ++ ": incomplete",
            expected,
            json(field(r, "incomplete")),
          );
          check(
            string,
            what ++ ": programIncomplete",
            "0",
            json(field(r, "programIncomplete")),
          );
        },
      )
    ),
    test_case(
      "analyzeProgram: what a page leaves out or gets wrong in the spec",
      `Quick,
      () =>
      List.iter(
        [
          ("no spec", Js.Unsafe.inject(Js.undefined), true),
          ("null", Js.Unsafe.inject(Js.null), true),
          ("modules null", as_js({|{"modules": null}|}), true),
          (
            "a module null, and one whose name is a number",
            as_js({|{"modules": [null, {"name": 1}]}|}),
            false,
          ),
        ],
        ~f=((what, spec, ok)) => {
          let r = HazelLibCore.analyze_program(spec);
          let typeof = k =>
            Js.to_string(Js.typeof(Js.Unsafe.coerce(field(r, k))));
          check(bool, what ++ ": ok", ok, is_ok(r));
          check(
            list(string),
            what ++ ": the fields' types",
            [
              "boolean",
              "object",
              "object",
              "number",
              "object",
              "number",
              "number",
            ],
            List.map(
              [
                "ok",
                "errors",
                "holes",
                "programHoles",
                "incomplete",
                "programIncomplete",
                "ms",
              ],
              ~f=typeof,
            ),
          );
          check(
            bool,
            what ++ ": errors is an array",
            true,
            Js.to_bool(
              Js.Unsafe.fun_call(
                Js.Unsafe.js_expr("Array.isArray"),
                [|field(r, "errors")|],
              ),
            ),
          );
        },
      )
    ),
    test_case(
      "runProgram: the tail can ascribe the rule its type",
      `Quick,
      () => {
        let r =
          HazelLibCore.run_program(
            spec(~trap=Panel.flip2_rule, ~tail=Panel.ascribed_tail, ()),
          );
        check(
          bool,
          "ok",
          true,
          Js.to_bool(Js.Unsafe.coerce(field(r, "ok"))),
        );
        check(
          string,
          "the pull",
          "{\"tag\":\"Flip\",\"value\":[\"lever_L\",{\"tag\":\"Flip\",\"value\":[\"lever_R\",{\"tag\":\"Done\"}]}]}",
          pull_left(field(r, "value")),
        );
      },
    ),
  ],
);
