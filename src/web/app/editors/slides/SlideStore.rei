[@deriving (show({ with_path: false }), sexp, yojson)]
type slide_meta = {
  current: int,
  names: list(string),
};
let meta_key: string => string;
let slide_key: (string, string) => string;
let agent_key: (string, string) => string;
let keys_are_free: (string, ~names: list(string), string) => bool;
let save_meta: (string, slide_meta) => unit;
let load_meta: string => option(slide_meta);
let save_slide_kind: (string, string, Slide.kind_persistent) => unit;
let load_slide_kind: (string, string) => option(Slide.kind_persistent);
let save_agent: (string, string, Agent.Persistent.t) => unit;
let load_agent: (string, string) => option(Agent.Persistent.t);
let last_saved_agent: Core.Hashtbl.t(string, Agent.Model.t);
let last_agent_save_ts: Core.Hashtbl.t(string, float);
/* `~autosave` spaces out the saves of a conversation in progress. */
let save_current: (~autosave: bool, string, SlideDeck.t) => unit;
/* Saves what went off screen or changed there when `from` became the
   given model. */
let save_left: (string, ~from: SlideDeck.t, SlideDeck.t) => unit;
let load_scratchpad: (~settings: 'a, string, string) => Slide.t;
let load_all:
  (
    string,
    ~settings: 'a,
    ~default_names: list(string),
    ~default_current: int
  ) =>
  SlideDeck.t;
let hydrate_current: (~settings: 'a, string, SlideDeck.t) => SlideDeck.t;
/* `restored`, a state from the undo history, with the assistant of each slide
   as it is now: `live`, if the page shows this mode, or else storage. */
let with_present_chats:
  (string, ~live: option(SlideDeck.t), SlideDeck.t) => SlideDeck.t;
let export_all:
  (string, ~default_names: list(string), ~default_current: int) => string;
let import_all: (string, string) => unit;
