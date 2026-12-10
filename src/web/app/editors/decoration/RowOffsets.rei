let table: Core.Hashtbl.t(int, int);
let reset: unit => unit;
let claimed: (~row: int) => int;
let claim: (~row: int, ~until_col: int) => unit;
