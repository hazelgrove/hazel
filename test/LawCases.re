/* Opened by test/dune so this sees both direct conversions and QuickAndSlow.
   Match by runner identity first: names are local to a suite, and a speed
   level says nothing about whether a case is a property. A test that wraps a
   registered runner in a new closure leaves the original entry unclaimed;
   resolve those by (name, speed) only when the remaining cases match 1-to-1. */
let selection = Sys.getenv_opt("HAZEL_TEST_LAWS");
let collecting =
  ref(
    switch (selection) {
    | None
    | Some("") => false
    | Some(_) => true
    },
  );

type entry = {
  run: unit => unit,
  name: string,
  speed: Alcotest.speed_level,
  full: string,
  mutable matched: bool,
};

let laws: ref(list(entry)) = ref([]);

let register = (~full=?, (name, speed, run) as case) => {
  if (collecting^) {
    laws :=
      [
        {
          run,
          name,
          speed,
          full: Option.value(full, ~default=name),
          matched: false,
        },
        ...laws^,
      ];
  };
  case;
};

module QCheck_alcotest = {
  let to_alcotest =
      (
        ~colors=?,
        ~verbose=?,
        ~long=?,
        ~debug_shrink=?,
        ~debug_shrink_list=?,
        ~speed_level=?,
        ~rand=?,
        test,
      ) => {
    let case =
      QCheck_alcotest.to_alcotest(
        ~colors?,
        ~verbose?,
        ~long?,
        ~debug_shrink?,
        ~debug_shrink_list?,
        ~speed_level?,
        ~rand?,
        test,
      );
    register(case);
  };
};

type resolved =
  | Matched(string, Alcotest.speed_level, Alcotest.test_case(unit))
  | Unmatched(Alcotest.test_case(unit));

/* Every part has the full law's name. Handwritten quick/slow pairs
   also use the ", more" convention. Match before splitting shards. */
let drop_shadowed_quick = properties =>
  List.filter(
    ((name, speed, _)) =>
      speed != `Quick
      || !
           List.exists(
             ((other, level, _)) =>
               level == `Slow && other == name ++ ", more",
             properties,
           ),
    properties,
  );

let resolve = suites => {
  let by_key = Hashtbl.create(256);
  List.iter(e => Hashtbl.add(by_key, (e.name, e.speed), e), laws^);
  let pass1 =
    List.map(
      ((title, cases)) =>
        (
          title,
          List.map(
            ((name, speed, run) as case) =>
              switch (
                List.find_opt(
                  e => e.run === run,
                  Hashtbl.find_all(by_key, (name, speed)),
                )
              ) {
              | Some(e) =>
                e.matched = true;
                Matched(e.full, speed, case);
              | None => Unmatched(case)
              },
            cases,
          ),
        ),
      suites,
    );
  let unclaimed = List.filter(e => !e.matched, laws^);
  let resolved =
    if (unclaimed == []) {
      pass1;
    } else {
      let pass2 =
        List.map(
          ((title, cases)) =>
            (
              title,
              List.map(
                fun
                | Matched(_) as m => m
                | Unmatched((_, speed, run) as case) =>
                  switch (List.find_opt(e => e.run === run, unclaimed)) {
                  | Some(e) =>
                    e.matched = true;
                    Matched(e.full, speed, case);
                  | None => Unmatched(case)
                  },
                cases,
              ),
            ),
          pass1,
        );
      let wrapped = List.filter(e => !e.matched, unclaimed);
      if (wrapped == []) {
        pass2;
      } else {
        let wrapped_by_key = Hashtbl.create(32);
        List.iter(
          e => Hashtbl.add(wrapped_by_key, (e.name, e.speed), e),
          wrapped,
        );
        let unmatched_counts = Hashtbl.create(32);
        List.iter(
          ((_, cases)) =>
            List.iter(
              fun
              | Matched(_) => ()
              | Unmatched((name, speed, _)) => {
                  let key = (name, speed);
                  if (Hashtbl.mem(wrapped_by_key, key)) {
                    let n =
                      Option.value(
                        Hashtbl.find_opt(unmatched_counts, key),
                        ~default=0,
                      );
                    Hashtbl.replace(unmatched_counts, key, n + 1);
                  };
                },
              cases,
            ),
          pass2,
        );
        let resolved_wrapped = Hashtbl.create(32);
        List.iter(
          e => {
            let key = (e.name, e.speed);
            if (!Hashtbl.mem(resolved_wrapped, key)) {
              let regs = Hashtbl.find_all(wrapped_by_key, key);
              let count =
                Option.value(
                  Hashtbl.find_opt(unmatched_counts, key),
                  ~default=0,
                );
              let same_full = List.for_all(r => r.full == e.full, regs);
              if (count != List.length(regs) || !same_full) {
                prerr_endline(
                  Printf.sprintf(
                    "LawCases: cannot resolve wrapped law %S (%d registered, %d matching cases)",
                    e.name,
                    List.length(regs),
                    count,
                  ),
                );
                exit(2);
              };
              Hashtbl.add(resolved_wrapped, key, e.full);
            };
          },
          wrapped,
        );
        List.map(
          ((title, cases)) =>
            (
              title,
              List.map(
                fun
                | Matched(_) as m => m
                | Unmatched((name, speed, _) as case) =>
                  switch (Hashtbl.find_opt(resolved_wrapped, (name, speed))) {
                  | Some(full) => Matched(full, speed, case)
                  | None => Unmatched(case)
                  },
                cases,
              ),
            ),
          pass2,
        );
      };
    };
  List.map(
    ((title, cases)) =>
      (
        title,
        List.filter_map(
          fun
          | Matched(name, speed, case) => Some((name, speed, case))
          | Unmatched(_) => None,
          cases,
        )
        |> drop_shadowed_quick,
      ),
    resolved,
  );
};

let select = (suite, suites) =>
  switch (selection) {
  | None
  | Some("") => suites
  | Some(which) =>
    let selected =
      List.filter_map(
        ((title, properties)) => {
          let key = name => suite ++ "." ++ title ++ " :: " ++ name;
          let cases =
            List.filter_map(
              ((name, _, case)) =>
                which == "all" || which == key(name) ? Some(case) : None,
              properties,
            );
          cases == [] ? None : Some((title, cases));
        },
        resolve(suites),
      );
    if (selected == []) {
      prerr_endline("No such law: " ++ which);
      exit(3);
    };
    /* Drop the registration table before tests run and stop QuickAndSlow's
       per-part conversions from retaining closures for the rest of the run. */
    collecting := false;
    laws := [];
    selected;
  };
