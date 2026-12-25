[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  current: int,
  scratchpads: list(Slide.t),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent = (int, list(Slide.persistent));
let scratchpad_names: t => list(string);
/* `model` as an undo entry holds it, with none of the assistant's state. */
let without_chats: t => t;
/* The loaded slides of `from` that `model` no longer has, with their chats. */
let gone_chats: (~from: t, t) => list((string, Agent.Persistent.t));
/* `model` with these chats, on the slides of these names. */
let with_chats: (list((string, Agent.Persistent.t)), t) => t;
