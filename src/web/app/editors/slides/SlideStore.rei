[@deriving (show({ with_path: false }), sexp, yojson)]
type slide_meta = {
  current: int,
  names: list(string),
};
/* The IndexedDB keys for a named slide and its separate conversation. */
let slide_key: (string, string) => string;
let agent_key: (string, string) => string;
/* Both keys must be distinct from the roster and every key in use. */
let keys_are_free: (string, ~names: list(string), string) => bool;
/* Write just the selected index and the ordered slide names. */
let save_meta: (string, slide_meta) => unit;
/* Read the roster, returning None if missing or unreadable. */
let load_meta: string => option(slide_meta);
/* Read the separate conversation, if present and readable. */
let load_agent: (string, string) => option(Agent.Persistent.t);
/* Save the roster and the current slide. Autosave spaces out writes
   of a conversation in progress. Dormant placeholders are never written. */
let save_current: (~autosave: bool, string, SlideDeck.t) => unit;
/* Saves what went off screen or changed there when `from` became the
   given model. */
let save_left: (string, ~from: SlideDeck.t, SlideDeck.t) => unit;
/* Restore one slide by name, using its built-in source or a blank editor
   when the store has no copy. */
let load_slide: (~settings: 'a, string, string) => Slide.t;
/* Use the supplied roster if none was saved. Only the selected slide
   is loaded, with placeholders for the rest. */
let load_all:
  (
    string,
    ~settings: 'a,
    ~default_names: list(string),
    ~default_current: int
  ) =>
  SlideDeck.t;
/* Load the selected slide if dormant. Otherwise return the same deck. */
let hydrate_current: (~settings: 'a, string, SlideDeck.t) => SlideDeck.t;
/* `restored`, a state from the undo history, with the assistant of each slide
   as it is now: `live`, if the page shows this mode, or else storage. */
let with_present_chats:
  (string, ~live: option(SlideDeck.t), SlideDeck.t) => SlideDeck.t;
/* Serialize the entire stored deck, including unopened slides and chats.
   Save the page first to include the latest edits. */
let export_all:
  (string, ~default_names: list(string), ~default_current: int) => string;
/* Restore an exported roster, its saved editors and their conversations. */
let import_all: (string, string) => unit;
