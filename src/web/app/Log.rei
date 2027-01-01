module DB: {
  let add: (string, string) => unit;
  let get_all: (list(string) => unit) => unit;
  let clear_and: (unit => unit) => unit;
};
module Entry: (module type of ActionLog.Entry);
let get_and: (string => unit) => unit;
let sync_count: unit => unit;
let import: Entry.s => unit;
let update: (Page.Update.t, Updated.t('a)) => unit;
let read: string => Entry.s;
