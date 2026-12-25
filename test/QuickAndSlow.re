/* A law that a quick run tries on [quick] random cases and the slow one on
   [count], of [slow_cases] if some cases are too slow for the quick one. */
let law = (~quick, ~count, ~slow_cases=?, name, cases, holds) => {
  let on = (speed_level, name, count, cases) =>
    QCheck_alcotest.to_alcotest(
      ~speed_level,
      QCheck.Test.make(~name, ~count, cases, holds),
    );
  [
    on(`Quick, name, quick, cases),
    on(
      `Slow,
      name ++ ", more",
      count,
      Option.value(slow_cases, ~default=cases),
    ),
  ];
};
