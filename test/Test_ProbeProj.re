/* The names a probe's call display puts beside a call's arguments */
open Alcotest;
open Language;
open Test_Statics_Prelude;

/* get_arg_var_info at the call in [code], an application of f */
let arg_names = (code: string): list(option(string)) => {
  let calls =
    Id.Map.fold(
      statics(parse_exp(code)),
      ~init=[],
      ~f=(~key as id, ~data as info: Info.t, calls) =>
      switch (info) {
      | InfoExp({
          user_term: { term: Ap(_, { term: Var("f"), _ }, _), _ },
          _,
        })
          when Id.equal(id, Info.id_of(info)) => [
          info,
          ...calls,
        ]
      | _ => calls
      }
    );
  switch (calls) {
  | [call] => Haz3lcore.ProbeProj.get_arg_var_info(call)
  | _ => failf("expected one call of f, found %d", List.length(calls))
  };
};

let sample = (id, i) =>
  Sample.mk(
    ~step_start=0,
    ~step_end=1,
    id,
    IdTagged.FreshGrammar.Exp.int(i),
    Environment.empty,
    [],
    Sample.empty_capture_spec,
  );

let tests = (
  "ProbeProj",
  [
    test_case("Positional arguments are named by their variables", `Quick, () =>
      check(
        list(option(string)),
        "names",
        [Some("y"), Some("x")],
        arg_names(
          "let f = fun (a, b) -> a in let x = 1 in let y = 2 in f(y, x)",
        ),
      )
    ),
    /* the argument value has labeled entries in f's order, not as written */
    test_case("Labeled arguments are not named by position", `Quick, () =>
      check(
        list(option(string)),
        "names",
        [None, None],
        arg_names(
          "let f = fun (a=p, b=q) -> p in let x = 1 in let y = 2 in f(b=y, a=x)",
        ),
      )
    ),
    /* the row shows a = 1, not (a=1) */
    test_case(
      "A labeled argument's row shows its label and bare value",
      `Quick,
      () => {
        let v = IdTagged.FreshGrammar.Exp.int(1);
        let (name, value) =
          Haz3lcore.ProbeProj.call_arg_row(
            ~var_info=None,
            TupleEntry.labeled("a", v),
          );
        check(option(string), "name", Some("a"), name);
        check(Alcotest.bool, "the value itself", true, phys_equal(value, v));
      },
    ),
    test_case(
      "A positional argument's row shows its parameter's name",
      `Quick,
      () => {
        let v = IdTagged.FreshGrammar.Exp.int(1);
        let (name, value) =
          Haz3lcore.ProbeProj.call_arg_row(
            ~var_info=Some("x"),
            Unlabeled(v),
          );
        check(option(string), "name", Some("x"), name);
        check(Alcotest.bool, "the value itself", true, phys_equal(value, v));
      },
    ),
    test_case(
      "WindowState drops default zero offsets and bounds non-zero entries",
      `Quick,
      () => {
        Haz3lcore.ProbeProj.Settings.reset_mode();
        for (_ in 1 to 100) {
          let id = Id.mk();
          ignore(
            Haz3lcore.ProbeProj.WindowState.reform(~window=Single, id, 1, 0),
          );
        };
        check(
          int,
          "zero offsets take no entries",
          0,
          Haz3lcore.ProbeProj.WindowState.size(),
        );
        let id = Id.mk();
        open Haz3lcore.ProbeProj.WindowState;
        set_offset(id, 3);
        check(int, "custom offset", 3, get_offset(id));
        set_offset(id, 0);
        check(int, "reset releases the entry", 0, size());
        let visit = (id, index) => fst(reform(~window=Many, id, 31, index));
        check(int, "last sample shifts the window", 1, visit(id, 30));
        for (_ in 1 to 512) {
          ignore(visit(Id.mk(), 30));
        };
        check(int, "non-zero offsets", 512, size());
        check(int, "evicted window starts at zero", 0, visit(id, 29));
        Haz3lcore.ProbeProj.Settings.reset_mode();
      },
    ),
    test_case(
      "SampleLength stays bounded across many distinct sample ids",
      `Quick,
      () => {
        open Haz3lcore.ProbeProj.SampleLength;
        reset();
        let first = sample(Id.mk(), 1);
        set(first.id, 42);
        check(int, "custom width", 42, get(Many, first));
        for (i in 1 to 1024) {
          set(first.id + i, 40);
        };
        check(int, "lengths bounded to 1024", 1024, size());
        check(
          option(int),
          "most recent entry retained",
          Some(40),
          find_opt(first.id + 1024),
        );
        check(bool, "oldest entry evicted", false, is_explicit(first));
        check(int, "Many default after eviction", 12, get(Many, first));
        check(int, "Single default after eviction", 150, get(Single, first));
        reset();
      },
    ),
    test_case(
      "SteadyValues stays bounded across many distinct probe ids",
      `Quick,
      () => {
        for (i in 1 to 700) {
          let id = Id.mk();
          let sample = sample(id, i);
          ignore(Haz3lcore.ProbeProj.SteadyValues.of_samples(id, [sample]));
        };
        check(
          int,
          "steady values bounded to 512",
          512,
          Haz3lcore.ProbeProj.SteadyValues.size(),
        );
      },
    ),
  ],
);
