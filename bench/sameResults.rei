open Language;

type site = {
  key: string,
  name: unit => string,
};
type run = {
  result: Exp.t,
  tests: list((site, list(TestMap.instance_report))),
};
type difference = {
  what: string,
  detail: string,
};

let is_value: Exp.t => bool;
let excerpt: Exp.t => string;
let difference:
  (~same: (Exp.t, Exp.t) => bool=?, ~scratch: run, run) => option(difference);
