type t = {
  ty: Typ.t,
  key: string,
};
let of_typ: Typ.t => t;
let typ: t => Typ.t;
let bot: t;
let is_bot: t => bool;
let equal: (t, t) => bool;
let join: (Ctx.t, t, t) => t;
let joinable: (Ctx.t, t, t) => bool;
let meet: (Ctx.t, t, t) => t;
let diff: (Ctx.t, t, t) => t;
let leq: (Ctx.t, t, t) => bool;
let written_alike: (t, t) => bool;
let joins: (Ctx.t, list(t)) => t;
let size: t => int;
let paths: t => list(list(int));
let of_paths: (Typ.t, list(list(int))) => t;
let compare: (t, t) => int;
