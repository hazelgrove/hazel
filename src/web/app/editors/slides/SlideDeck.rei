[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  current: int,
  slides: list(Slide.t),
};
/* The selected slide. Its editor is ready after SlideStore.hydrate_current. */
let current: t => Slide.t;
/* Replace just the selected slide, preserving the identity of every other slide. */
let replace_current: (t, Slide.t) => t;
/* Append a slide with a free name and select it. */
let append: (t, Slide.t) => t;
/* Slide names in menu order, including unopened slides. */
let names: t => list(string);
/* `model` as an undo entry holds it, with none of the assistant's state. */
let without_chats: t => t;
/* The loaded slides of `from` that `model` no longer has, with their chats. */
let gone_chats: (~from: t, t) => list((string, AgentModel.Persistent.t));
/* `model` with these chats, on the slides of these names. */
let with_chats: (list((string, AgentModel.Persistent.t)), t) => t;
