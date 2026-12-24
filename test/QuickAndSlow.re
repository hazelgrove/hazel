/* A law that a quick run tries on [quick] random cases and the slow one on
   [count]. */
let law = (~quick, ~count, name, cases, holds) => {
  let on = (speed_level, name, count) =>
    QCheck_alcotest.to_alcotest(
      ~speed_level,
      QCheck.Test.make(~name, ~count, cases, holds),
    );
  [on(`Quick, name, quick), on(`Slow, name ++ ", more", count)];
};
