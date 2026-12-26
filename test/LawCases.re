/* Opened by test/dune so this sees both direct conversions and QuickAndSlow.
   Keep the identity of the test function: names are local to a suite, and a
   speed level says nothing about whether a case is a property. */
let laws: ref(list(unit => unit)) = ref([]);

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
    let (_, _, run) as case =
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
    laws := [run, ...laws^];
    case;
  };
};

/* Select before sharding. Use the same key as the nightly issue and JUnit,
   so adding or moving other cases cannot change which law a replay runs. */
let select = (suite, suites) =>
  switch (Sys.getenv_opt("HAZEL_TEST_LAWS")) {
  | None
  | Some("") => suites
  | Some(which) =>
    let selected =
      List.filter_map(
        ((title, cases)) => {
          let key = name => suite ++ "." ++ title ++ " :: " ++ name;
          let cases =
            List.filter(
              ((name, _, run)) =>
                (which == "all" || which == key(name))
                && List.exists(law => law === run, laws^),
              cases,
            );
          cases == [] ? None : Some((title, cases));
        },
        suites,
      );
    if (selected == []) {
      prerr_endline("No such law: " ++ which);
      exit(3);
    };
    selected;
  };
