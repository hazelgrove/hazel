/* Embed mode's state: one read-only cell holding the program a page sent,
   and the status the frame reports back. See EmbedModel.re. */
open Haz3lcore;

module Program: {
  type parts = {
    preamble: string,
    modules: list((string, string)),
    tail: string,
  };

  type t =
    | Text(string)
    | Parts(parts);

  /* The program as the one text the cell shows */
  let text: t => string;
  /* The modules whose holes the status counts */
  let names: t => option(list(string));
};

module Status: {
  type t = {
    errors: list(ModuleProgram.error),
    holes: list((string, int)),
    program_holes: int,
    incomplete: list((string, int)),
    program_incomplete: int,
  };

  let of_statics: (~names: list(string)=?, CachedStatics.t) => t;
};

let settings: Settings.t;

/* A module's body as last read */
type body = {
  place: int,
  name: string,
  text: string,
  read: option(Zipper.t),
};

module Model: {
  type t = {
    program: option(Program.t),
    cell: CodeWithStatics.Model.t,
    status: option(Status.t),
    font_metrics: FontMetrics.t,
    bodies: list(body),
  };

  let init: t;
  let globals: t => Globals.t;
};

module Update: {
  type t =
    | Set(Program.t)
    | SetFontMetrics(FontMetrics.t);

  let update: (t, Model.t) => Model.t;
};

module Outbox: {
  type message =
    | Ready(string)
    | Size(int)
    | Status(Status.t)
    | Crash(string);

  type sent = {
    size: option(int),
    status: option(Status.t),
  };

  let nothing_sent: sent;

  /* After a display: the messages for what changed, and what has then
     been sent. No status before a program. */
  let after_display: (~height: int, Model.t, sent) => (list(message), sent);
};

module View: {
  let view: Model.t => Virtual_dom.Vdom.Node.t;
};
