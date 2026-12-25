/* A law that a quick run tries on [quick] random cases and the slow one on
   [count]. The quick ones are of [quick_cases], if those of [cases] take long. */
let law = (~quick, ~quick_cases=?, ~count, name, cases, holds) => {
  let on = (speed_level, name, count, cases) =>
    QCheck_alcotest.to_alcotest(
      ~speed_level,
      QCheck.Test.make(~name, ~count, cases, holds),
    );
  [
    on(`Quick, name, quick, Option.value(quick_cases, ~default=cases)),
    on(`Slow, name ++ ", more", count, cases),
  ];
};
