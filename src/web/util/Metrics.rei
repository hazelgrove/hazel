module type S = {
  type t;
  let limit: int;
};
module Make:
  (R: S) =>
   {
    let enabled: ref(bool);
    let sync: (~enabled: bool) => unit;
    let when_enabled: (unit => unit) => unit;
    let history: ref(list(R.t));
    let push: R.t => unit;
    let update: (R.t => bool, R.t => R.t) => unit;
  };
