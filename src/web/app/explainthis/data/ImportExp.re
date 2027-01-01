open ExplainThisForm;
open Example;

let single: Simple.t = {
  group_id: ImportNamesExp,
  form_id: ImportNamesExp,
  abstract: (
    [
      exp("import"),
      space(),
      exp("M.(a, b)"),
      space(),
      exp("in"),
      space(),
      exp("body"),
    ],
    [],
  ),
  explanation: "An import gives the listed members local names. In a module, the names are available to later items and are private.",
  examples: [
    {
      sub_id: ImportNames1,
      term:
        mk_example(
          "module M = { let a = 1; let b = 2 } in import M.(a, b) in a + b",
        ),
      message: "Here a and b stand for M.a and M.b.",
    },
  ],
};
