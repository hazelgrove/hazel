let reset: unit => unit;
let claimed: (~row: int) => int;
let claim: (~row: int, ~until_col: int) => unit;
