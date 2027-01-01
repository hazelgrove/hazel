open Alcotest;
open Language;
open Test_Statics_Prelude;

/* Which module a name stands for (ModuleNames), as its context entry notes. */

/* As it is shown where [ctx] is in scope. None if [x] is the first name there. */
let show_path = (ctx, x, path) =>
  Some(Typ.pretty_print(Typ.spelled_path(~at=ctx, ctx, path)))
  |> Option.filter(~f=shown => !String.equal(shown, x));

/* The context at the program's one `here`. */
let ctx_at_here = (map: Statics.Map.t): Ctx.t =>
  info_where(
    map,
    fun
    | Atom(String("here")) => true
    | _ => false,
  ).
    ctx;

let module_a = "module A = { type T = Int; let start = 1; module Inner = { type U = Int } } in ";

/* After `binding`, each name stands for the module given, or for none. */
let notes_test = (name, binding, expected: list((string, option(string)))) =>
  test_case(
    name,
    `Quick,
    () => {
      let source = module_a ++ binding ++ " \"here\"";
      let ctx = ctx_at_here(statics(parse_exp(source)));
      List.iter(expected, ~f=((x, module_)) =>
        switch (Ctx.lookup_var(ctx, x)) {
        | Some({ known, _ }) =>
          Alcotest.(check(option(string)))(
            x ++ " in " ++ source,
            module_,
            Option.bind(known.at, ~f=show_path(ctx, x)),
          )
        | None => Alcotest.fail(x ++ " is not bound in " ++ source)
        }
      );
    },
  );

let a = Some("A");
let inner = Some("A.Inner");

/* A named call can have its own path or return the argument itself. */
let new_module = "let f = fun m -> { type T = Int; let start = 2; module Inner = { type U = Int } } in ";
let note_tests = [
  notes_test(
    "A local module carries an older alias through its own name",
    "module P = (module L = {module N = A} in L) in let x = P.N in",
    [("x", a)],
  ),
  notes_test(
    "A submodule that is exported by itself, too, goes by the shorter way",
    "module P = (module L = {module N = {type T = Bool}} in {module I = L.N; module J = L}) in let x = P.I in",
    [("x", Some("P.I"))],
  ),
  notes_test(
    "A member with two names goes by the first of them",
    "module P = (module L = {module N = {type T = Bool}; module M = N} in {module I = L}) in let x = P.I.M in",
    [("x", Some("P.I.M"))],
  ),
  notes_test(
    "A name exported by another module",
    "module P = { module I = A } in module C = P.I in",
    [("C", a)],
  ),
  notes_test(
    "The second name of a local module leaves with the first",
    "module P = (module L = A.Inner in { module I = L; module J = L }) in module C = P.J in",
    [("C", inner)],
  ),
  notes_test(
    "The first export owns a local module",
    "module P = (module L = {type T = Int} in {module I = L; module J = L}) in module Q = P in let x = Q.J in",
    [("x", Some("P.I"))],
  ),
  notes_test(
    "The same signature does not make two names aliases",
    "module P = {module I = {type T = Int}; module J = {type T = Int}} in let x = P.J in",
    [("x", Some("P.J"))],
  ),
  notes_test(
    "A path through a submodule exported twice",
    "module P = (module L = {module N = A} in {module I = L; module J = L}) in let x = P.J.N in",
    [("x", a)],
  ),
  test_case("an incomplete projection in a partial binding", `Quick, () =>
    ignore(statics(parse_exp("let :{}=].")))
  ),
  notes_test("missing field", "let m:{}=[]. in", [("m", None)]),
  notes_test("invalid field", "module M:{}=[].1 in", [("M", None)]),
  notes_test("module", "module B = A in", [("B", a), ("A", None)]),
  notes_test("let", "let b = A in", [("b", a)]),
  notes_test("A member", "let i = A.Inner in", [("i", inner)]),
  notes_test("Parentheses", "module B = ((A)) in", [("B", a)]),
  notes_test(
    "A name for a name",
    "module B = A in module C = B in",
    [("C", a)],
  ),
  notes_test(
    "A member of a name",
    "module B = A in module I = B.Inner in",
    [("I", inner)],
  ),
  notes_test(
    "The module meant, not the one of the same name",
    "module B = A in module A = { type T = Bool } in module C = A in",
    [("B", a), ("A", None), ("C", a)],
  ),
  notes_test(
    "A block that ends in a name",
    "module B = (let x = 1 in type Y = Int in test true end; let c = A in c) in",
    [("B", a)],
  ),
  notes_test(
    "A block whose own module it ends in",
    "module B = (module C = { type T = Int } in C) in",
    [("B", None)],
  ),
  notes_test(
    "The parts of a tuple",
    "let (b, (i, n)) = (A, (A.Inner, 1)) in",
    [("b", a), ("i", inner), ("n", Some("1"))],
  ),
  notes_test("A lifted module", "let (a=b) = A in", [("b", a)]),
  notes_test("A lifted path", "let (a=b) = (A.Inner) in", [("b", inner)]),
  notes_test("Nested lifts", "let (a=(c=b)) = A in", [("b", a)]),
  notes_test(
    "A lifted tuple",
    "let (a=(b, c)) = (A, A.Inner) in",
    [("b", a), ("c", inner)],
  ),
  notes_test(
    "The labeled parts of a tuple",
    "let (y=b, x=i) = (x=A.Inner, y=A) in",
    [("b", a), ("i", inner)],
  ),
  notes_test(
    "Two names for a module gone out of scope",
    "let (b, c) = (module C = { type T = Int } in (C, C)) in",
    [("b", None), ("c", Some("b"))],
  ),
  notes_test(
    "A member of a module gone out of scope",
    "let (b, c) = (module C = { module I = { type T = Int } } in (C, C.I)) in",
    [("b", None), ("c", Some("b.I"))],
  ),
  notes_test(
    "Members of a module gone out of scope, before it",
    "let (d, c, b) = (module C = { module I = { module J = { type T = Int } } } in (C.I.J, C.I, C)) in",
    [("b", None), ("c", None), ("d", None)],
  ),
  notes_test(
    "Through an annotation with no hidden member",
    "let b : { type T = Int } = A in let c = (A : { type T = Int }) in",
    [("b", a), ("c", a)],
  ),
  notes_test(
    "A named call, and what all branches or all elements are",
    new_module
    ++ "let b = f(A) in let c = (if true then A else A) in let [d] = [A] in let e = (case 1 | _ => A end) in",
    [("b", Some("f(A)")), ("c", a), ("d", a), ("e", a)],
  ),
  notes_test(
    "Branches or elements of two modules",
    new_module
    ++ "let c = (if true then A else f(A)) in let [d] = [f(A), A] in let e = (case 1 | 1 => A | _ => f(A) end) in",
    [("c", None), ("d", None), ("e", None)],
  ),
  notes_test(
    "A returned argument, also through branches and a list",
    "let f = fun m -> m in let b = f(A) in let c = (if true then A else f(A)) in let [d] = [f(A), A] in let e = (case 1 | 1 => A | _ => f(A) end) in",
    [("b", a), ("c", a), ("d", a), ("e", a)],
  ),
  notes_test(
    "Constants and projections can stand in an argument",
    "let x = 1 in let y = x in let n = A.start in",
    [("y", Some("1")), ("n", Some("1"))],
  ),
  notes_test(
    "Duplicate pattern variable does not carry earlier binding's path",
    "let (x, x) = (A, { type T = String; let x : T = \"hi\" }) in",
    [("x", None)],
  ),
  test_case(
    "Duplicate pattern variable does not make leave_scope unsound",
    `Quick,
    () => {
      let source = {|
        module A = { type T = Int; let x : T = 1 } in
        let y = (
          let (x, x) = (A, { type T = String; let x : T = "hi" }) in
          let v : x.T = "hi" in
          v
        ) in
        y + 1
      |};
      let map = statics(parse_exp(source));
      let y_info =
        info_where(
          map,
          fun
          | Var("y") => true
          | _ => false,
        );
      check(
        bool,
        "y has type String, not A.T",
        true,
        Typ.equal(y_info.syn_ty, Atom(String) |> Typ.temp),
      );
      check(
        bool,
        "y + 1 is marked inconsistent",
        true,
        !List.is_empty(y_info.marks),
      );
    },
  ),
  test_case(
    "Signature-annotated module item is a module of its own",
    `Quick,
    () => {
      let source = {|
        module A = { type T = Int; let x : T = 1 } in
        module M : { module B : { type T = String; let x : T }; let y : Int } = {
          module B = A;
          let y = (let w = (module C = B in let v : C.T = "hi" in v) in w + 1)
        } in
        M.y
      |};
      let map = statics(parse_exp(source));
      let w_info =
        info_where(
          map,
          fun
          | Var("w") => true
          | _ => false,
        );
      /* B disagrees with its signature on T and hence on x. As for a
         literal, these members are unknown to later items. They must
         not see an alias for A. */
      let b = Ctx.lookup_var(w_info.ctx, "B") |> Option.value_exn;
      check(bool, "B has no second name", true, Option.is_none(b.known.at));
      let members =
        Typ.head_sig(w_info.ctx, b.typ) |> Option.value_exn |> Typ.sig_members;
      check(
        bool,
        "B.T is disputed",
        true,
        Option.exists(Sig.find_type_def(members, "T"), ~f=Typ.is_unknown),
      );
      check(
        bool,
        "B.x is disputed",
        true,
        Option.exists(Sig.find_value(members, "x"), ~f=Typ.is_unknown),
      );
      check(
        bool,
        "w does not adopt A.T",
        true,
        Typ.is_unknown(Typ.normalize(w_info.ctx, w_info.syn_ty)),
      );
      check(
        bool,
        "the earlier mismatch is not repeated at w",
        true,
        List.is_empty(w_info.marks),
      );
    },
  ),
  notes_test(
    "A pattern with some labels, and a module that is written out",
    "let (y=m, n) = (A, { type T = String; let x : T = \"hi\" }) in",
    [("m", a), ("n", None)],
  ),
  notes_test(
    "A pattern with some labels, and a hole, which could be any module",
    "let (y=m, n) = (A, ?) in",
    [("m", a), ("n", Some("?"))],
  ),
  notes_test(
    "A pattern with some labels, against a tuple with others",
    "let (n, m, y=k) = (y=1, A, A.Inner) in",
    [("n", a), ("m", inner), ("k", Some("1"))],
  ),
  notes_test(
    "A repeated label leaves the entries in position",
    "let (x=m, x=n) = (x=A, x=A.Inner) in",
    [("m", a), ("n", inner)],
  ),
];

let canonical_tests = [
  test_case(
    "Paths of two names for a module are one path",
    `Quick,
    () => {
      let source = module_a ++ "module B = A in \"here\"";
      let ctx = ctx_at_here(statics(parse_exp(source)));
      let path = (x, labels) =>
        switch (Ctx.lookup_var(ctx, x)) {
        | Some({ name, _ }) =>
          Typ.canonical_path(
            ctx,
            Typ.project(~last=ModuleStep, Var(name) |> Typ.temp, labels),
          )
        | None => Alcotest.fail(x ++ " is not bound")
        };
      check(
        bool,
        "A.Inner",
        true,
        Typ.equal(path("A", ["Inner"]), path("B", ["Inner"])),
      );
      check(
        bool,
        "A and A.Inner",
        false,
        Typ.equal(path("A", []), path("B", ["Inner"])),
      );
    },
  ),
];

/* ==================== Laws ==================== */

/* Tuples with a module among the entries, taken apart by patterns with labels:
   in another order, and with some of the labels left out or others put in. */

type value =
  /* An expression, of one entry. */
  | One(string)
  | Entries(list((option(string), value)));
type pattern =
  | Name(string)
  | Patterns(list((option(string), pattern)));

/* Each module has an `id` of its own, by which a value of it is told from one of
   another with the same types. Those with a name have the first. */
let named_modules = ["A", "B", "C"];
let written_out = (~id, ~ty, ~x) =>
  Printf.sprintf("{ type T = %s; let x : T = %s; let id = %d }", ty, x, id);
let definitions =
  [("A", "Int", "1"), ("B", "String", "\"hi\""), ("C", "Int", "1")]
  |> List.mapi(~f=(id, (name, ty, x)) =>
       Printf.sprintf("module %s = %s in ", name, written_out(~id, ~ty, ~x))
     )
  |> String.concat;

let pick = (xs, rs) => QCheck.Gen.oneof_list(xs, rs);
let below = (n, rs) => QCheck.Gen.int_bound(n - 1, rs);
let gen_label = pick([None, None, Some("x"), Some("y"), Some("z")]);

let rec gen_value = (~id, ~depth, rs): value =>
  switch (below(depth > 0 ? 7 : 6, rs)) {
  | 0
  | 1
  | 2 => One(pick(named_modules, rs))
  | 3 =>
    incr(id);
    One(written_out(~id=id^, ~ty="Int", ~x="1"));
  | 4 =>
    incr(id);
    One(written_out(~id=id^, ~ty="String", ~x="\"hi\""));
  | 5 => One("1")
  | _ => gen_entries(~id, ~depth=depth - 1, rs)
  }
and gen_entries = (~id, ~depth, rs) =>
  Entries(
    List.init(2 + below(2, rs), ~f=_ =>
      (gen_label(rs), gen_value(~id, ~depth, rs))
    ),
  );

let rec gen_pattern = (~names, value, rs): pattern =>
  switch (value) {
  | Entries(entries) when below(6, rs) > 0 =>
    let entries =
      below(2, rs) == 0 ? entries : QCheck.Gen.shuffle_list(entries, rs);
    Patterns(
      List.map(
        entries,
        ~f=((label, value)) => {
          let label =
            switch (below(5, rs)) {
            | 0 => gen_label(rs)
            | 1 => None
            | _ => label
            };
          (label, gen_pattern(~names, value, rs));
        },
      ),
    );
  | Entries(_)
  | One(_) =>
    let name = "n" ++ Int.to_string(List.length(names^));
    names := [name, ...names^];
    Name(name);
  };

let show_entries = (~show, entries) =>
  List.map(entries, ~f=((label, entry)) =>
    Option.value_map(label, ~default="", ~f=label => label ++ "=")
    ++ show(entry)
  )
  |> String.concat(~sep=", ")
  |> Printf.sprintf("(%s)");
let rec show_value =
  fun
  | One(e) => e
  | Entries(entries) => show_entries(~show=show_value, entries);
let rec show_pattern =
  fun
  | Name(x) => x
  | Patterns(entries) => show_entries(~show=show_pattern, entries);

/* A binding of the names given: what goes before and after its scope. */
type binding = {
  names: list(string),
  before: string,
  after: string,
};
let in_binding = ({ before, after, _ }, body) => before ++ body ++ after;

let gen_binding = (rs): binding => {
  let value =
    gen_entries(~id=ref(List.length(named_modules)), ~depth=1, rs);
  let names = ref([]);
  let pattern = gen_pattern(~names, value, rs) |> show_pattern;
  let value = show_value(value);
  let names = names^;
  switch (below(4, rs)) {
  | 0 => {
      names,
      before: Printf.sprintf("case %s | %s => ", value, pattern),
      after: " end",
    }
  /* An item of a module, whose context has the items before it. */
  | 1 => {
      names,
      before:
        Printf.sprintf(
          "let m = { module D = A; let %s = %s; let it = ",
          pattern,
          value,
        ),
      after: " } in m.it",
    }
  | _ => {
      names,
      before: Printf.sprintf("let %s = %s in ", pattern, value),
      after: "",
    }
  };
};

let parse = Test_Statics_ParameterizedTypes.parse_menhir_exp;

/* What [source] gives, if it has no errors. */
let result = (source: string): option(Exp.term) => {
  let (map, elab) = StandaloneProgram.statics_and_elab(parse(source));
  List.is_empty(errors(map))
    ? Some(Exp.strip_wrappers(Test_Evaluator_Prelude.evaluate(elab)).term)
    : None;
};

let law = (~quick, ~count, ~enough, name, holds) => {
  let checked = QuickAndSlow.aim(~minimum=enough, "bindings checked");
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~aims=[checked],
    name,
    QCheck.make(
      ~print=binding => definitions ++ in_binding(binding, ".."),
      gen_binding,
    ),
    holds(checked),
  );
};

let laws =
  List.concat([
    /* A name bound to a module stands for it if it has one here, and for none
       otherwise. */
    law(
      ~quick=3,
      ~count=300,
      ~enough=30,
      "What a name stands for is what it is bound to",
      (checked, binding) => {
        let source = body => definitions ++ in_binding(binding, body);
        let map = statics_unchecked(parse(source("\"here\"")));
        if (List.is_empty(errors(map))) {
          let ctx = ctx_at_here(map);
          let is_right =
            List.filter_map(binding.names, ~f=x =>
              switch (Ctx.lookup_var(ctx, x)) {
              | Some({ typ, known, _ })
                  when Option.is_some(Typ.head_sig(ctx, typ)) =>
                Some(
                  switch (Option.bind(known.at, ~f=show_path(ctx, x))) {
                  | Some(path) => Printf.sprintf("(%s.id == %s.id)", x, path)
                  | None =>
                    Printf.sprintf(
                      "(%s.id >= %d)",
                      x,
                      List.length(named_modules),
                    )
                  },
                )
              | Some(_)
              | None => None
              }
            );
          if (List.is_empty(is_right)) {
            true;
          } else {
            QuickAndSlow.reach(checked);
            let source = source(String.concat(~sep=" && ", is_right));
            switch (result(source)) {
            | Some(Atom(Bool(true))) => true
            | _ => QCheck.Test.fail_reportf("not so: %s", source)
            };
          };
        } else {
          true;
        };
      },
    ),
    law(
      ~quick=2,
      ~count=100,
      ~enough=30,
      "A type of a module from a tuple is never taken for another",
      (checked, binding) =>
      List.for_all(binding.names, ~f=x =>
        List.for_all(
          [
            ("1", " + 1"),
            ("1", " ++ \"\""),
            ("\"hi\"", " + 1"),
            ("\"hi\"", " ++ \"\""),
          ],
          ~f=((member, use)) => {
            let source =
              Printf.sprintf(
                "%slet w = (%s) in w%s",
                definitions,
                in_binding(
                  binding,
                  Printf.sprintf("(let v : %s.T = %s in v)", x, member),
                ),
                use,
              );
            switch (result(source)) {
            | None => true
            | Some(Atom(Int(_) | String(_))) =>
              QuickAndSlow.reach(checked);
              true;
            | Some(_) => QCheck.Test.fail_reportf("sticks: %s", source)
            };
          },
        )
      )
    ),
  ]);

let tests = ("Statics.ModuleNames", note_tests @ canonical_tests @ laws);
