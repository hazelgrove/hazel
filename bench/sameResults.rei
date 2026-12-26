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
/* Two texts from shortly before where they differ */
let excerpts: (string, string) => (string, string);
let excerpt: Exp.t => string;
let difference:
  (~same: (Exp.t, Exp.t) => bool=?, ~scratch: run, run) => option(difference);
