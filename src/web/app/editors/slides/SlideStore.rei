/* The modes that show slides. Each has a deck of its own, saved under keys
   that only this module spells out. */
type mode =
  | Scratch
  | Documentation;
[@deriving (show({ with_path: false }), sexp, yojson)]
type slide_meta = {
  current: int,
  names: list(string),
};
/* The IndexedDB keys for a named slide and its separate conversation. */
let slide_key: (mode, string) => string;
let agent_key: (mode, string) => string;
/* Both keys must be distinct from the roster and every key in use. */
let keys_are_free: (mode, ~names: list(string), string) => bool;
/* Use the first free number both in the editor and on a name collision. */
let next_name: (~is_free: string => bool, string) => string;
/* Adopt names already assigned to this tab's additions at commit. */
let sync_names: (mode, SlideDeck.t) => SlideDeck.t;
/* Replay pending saves against the current slide lists and collect
   unused definitions before any slides are opened. */
let load_store: (list((string, string)) => unit) => unit;
/* Write the selected index and ordered names, removing records no
   longer named by the deck. */
let save_meta: (mode, slide_meta) => unit;
/* Read the roster, returning None if missing or unreadable. */
let load_meta: mode => option(slide_meta);
/* Read the separate conversation, if present and readable. */
let load_agent: (mode, string) => option(Agent.Persistent.t);
/* Save the roster and the current slide. Autosave spaces out writes
   of a conversation in progress. Dormant placeholders are never written. */
let save_current: (~autosave: bool, mode, SlideDeck.t) => unit;
/* Save what went off screen or changed there. A change of names
   (including undo) commits the roster and affected slides together. */
let save_left: (mode, ~from: SlideDeck.t, SlideDeck.t) => unit;
/* Restore one slide by name, using its built-in source or a blank editor
   when the store has no copy. */
let load_slide: (~settings: 'a, mode, string) => Slide.t;
/* Use the supplied roster if none was saved. Only the selected slide
   is loaded, with placeholders for the rest. */
let load_all:
  (
    mode,
    ~settings: 'a,
    ~default_names: list(string),
    ~default_current: int
  ) =>
  SlideDeck.t;
/* Load the selected slide if dormant. Otherwise return the same deck. */
let hydrate_current: (~settings: 'a, mode, SlideDeck.t) => SlideDeck.t;
/* `restored`, a state from the undo history, with the assistant of each slide
   as it is now: `live`, if the page shows this mode, or else storage. */
let with_present_chats:
  (mode, ~live: option(SlideDeck.t), SlideDeck.t) => SlideDeck.t;
/* Serialize the entire stored deck, including unopened slides and chats.
   Save the page first to include the latest edits. */
let export_all:
  (mode, ~default_names: list(string), ~default_current: int) => string;
/* Restore an exported roster, its saved editors and their conversations. */
let import_all: (mode, string) => unit;
