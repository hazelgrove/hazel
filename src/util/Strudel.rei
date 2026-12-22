/* Bindings to the Strudel live-coding audio library, loaded on first use. */

type load_state =
  | NotLoaded
  | Loading
  | Ready
  | Failed(string);

let getLoadState: unit => load_state;
/* Whether the sample library has loaded too. */
let samplesReady: unit => bool;
/* Starts loading, if that hasn't happened yet. Does not block. */
let ensureLoading: unit => unit;

type pattern;

/* A pattern of synth notes, or of samples, from mini-notation; None until
   Strudel is ready. */
let note: string => option(pattern);
let sound: string => option(pattern);

let rev: pattern => pattern;
let fast: (float, pattern) => pattern;
let slow: (float, pattern) => pattern;
let stack: list(pattern) => pattern;
let seq: list(pattern) => pattern;
let juxRev: pattern => pattern;
let gain: (float, pattern) => pattern;
let pan: (float, pattern) => pattern;
let bank: (string, pattern) => pattern;
let cpm: (float, pattern) => pattern;

let playNote: string => unit;
let initOnLoad: unit => unit;

/* The one player sounding at a time. */
module PlayState: {
  type player_id = Uuidm.t;
  /* Starts a player, or swaps its pattern without restarting the clock. */
  let play_or_update: (player_id, pattern, string) => unit;
  let stop: unit => unit;
  let is_playing: player_id => bool;
  let stop_if_playing_any: list(player_id) => unit;
};
