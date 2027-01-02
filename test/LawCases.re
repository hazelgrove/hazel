/* Opened by test/dune so this sees both direct conversions and QuickAndSlow.
   Keep the identity of the test function: names are local to a suite, and a
   speed level says nothing about whether a case is a property. */
let selection = Sys.getenv_opt("HAZEL_TEST_LAWS");
let collecting =
  ref(
    switch (selection) {
    | None
    | Some("") => false
    | Some(_) => true
    },
  );
let laws: ref(list((unit => unit, string))) = ref([]);

let register = (~full=?, (name, _, run) as case) => {
  if (collecting^) {
    laws := [(run, Option.value(full, ~default=name)), ...laws^];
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

/* Every part has the full law's name. Handwritten quick/slow pairs
   also use the ", more" convention. Match before splitting shards. */
let properties = cases => {
  let properties =
    List.filter_map(
      ((_, speed, run) as case) =>
        Option.map(
          ((_, name)) => (name, speed, case),
          List.find_opt(((law, _)) => law === run, laws^),
        ),
      cases,
    );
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
};

let select = (suite, suites) =>
  switch (selection) {
  | None
  | Some("") => suites
  | Some(which) =>
    let selected =
      List.filter_map(
        ((title, cases)) => {
          let key = name => suite ++ "." ++ title ++ " :: " ++ name;
          let cases =
            List.filter_map(
              ((name, _, case)) =>
                which == "all" || which == key(name) ? Some(case) : None,
              properties(cases),
            );
          cases == [] ? None : Some((title, cases));
        },
        suites,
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
