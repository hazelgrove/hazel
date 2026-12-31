let fresh: unit => int;
let register: (int, Util.API.streaming_handle) => unit;
let finish: int => unit;
let abort: int => unit;
type timer =
  | Dispatch(Util.Id.t)
  | Retry(int);
let cancel_timer: timer => unit;
let defer: (timer, (unit => unit) => unit, unit => unit) => unit;
let restore: AgentModel.Model.t => AgentModel.Model.t;
