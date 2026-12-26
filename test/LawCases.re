/* Opened by test/dune so this sees both direct conversions and QuickAndSlow.
   Keep the identity of the test function: names are local to a suite, and a
   speed level says nothing about whether a case is a property. */
let laws: ref(list(unit => unit)) = ref([]);

let register = ((_, _, run) as case) => {
  laws := [run, ...laws^];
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
          let properties =
            List.filter(
              ((_, _, run)) => List.exists(law => law === run, laws^),
              cases,
            );
          /* Handwritten pairs use the same ", more" convention as
             QuickAndSlow. Match within a suite, before splitting shards. */
          let cases =
            List.filter(
              ((name, speed, _)) =>
                (which == "all" || which == key(name))
                && !(
                     speed == `Quick
                     && List.exists(
                          ((other, level, _)) =>
                            level == `Slow && other == name ++ ", more",
                          properties,
                        )
                   ),
              properties,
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
