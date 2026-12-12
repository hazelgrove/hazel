open Util;

/* Persistence for a coding agent's conversation, shared by every editor
   that hosts one (Scratch and Documentation slides, Config slides). Each
   agent lives on its own HazelDB key, `<prefix>:<name>:agent`, apart from
   its editor: editors autosave on every edit, and serializing a long
   conversation that often is far too expensive. */

let key = (prefix: string, name: string): string =>
  prefix ++ ":" ++ name ++ ":agent";

let save = (prefix: string, name: string, agent: Agent.Persistent.t): unit => {
  let serialized =
    agent |> Agent.Persistent.sexp_of_t |> Sexplib.Sexp.to_string;
  HazelDB.kv_save(key(prefix, name), serialized);
};

let load = (prefix: string, name: string): option(Agent.Persistent.t) =>
  switch (HazelDB.kv_get(key(prefix, name))) {
  | Some(data) =>
    try(Some(data |> Sexplib.Sexp.of_string |> Agent.Persistent.t_of_sexp)) {
    | _ => None
    }
  | None => None
  };

/* Change-gate for agent saves: serializing a long conversation on every
   editor autosave is the expensive part, so skip when the agent model is
   unchanged (edits rebuild the slide record but reuse the agent field). */
let last_saved: Stdlib.Hashtbl.t(string, Agent.Model.t) =
  Stdlib.Hashtbl.create(8);
let last_save_ts: Stdlib.Hashtbl.t(string, float) = Stdlib.Hashtbl.create(8);

let save_if_changed =
    (prefix: string, name: string, agent: Agent.Model.t): unit => {
  let k = key(prefix, name);
  /* the agent model changes on every streamed chunk, so a physical
     equality gate saved (and serialized, several MB) many times a
     second while the model spoke; gate on the fields that persist */
  let unchanged =
    switch (Stdlib.Hashtbl.find_opt(last_saved, k)) {
    | Some(prev) =>
      let prev: Agent.Model.t = prev;
      phys_equal(prev, agent)
      || phys_equal(prev.chat_system, agent.chat_system)
      && phys_equal(prev.prompting, agent.prompting)
      && Option.equal(
           Int.equal,
           prev.active_timeline_node,
           agent.active_timeline_node,
         )
      && Option.equal(
           Id.equal,
           prev.awaiting_response,
           agent.awaiting_response,
         );
    | None => false
    };
  /* while the agent works (tools landing every few hundred ms) one save
     per 10 s is enough; the final save comes when it goes idle */
  let busy =
    Option.is_some(agent.awaiting_response)
    || Option.is_some(agent.pending_dispatch_send);
  let now = JsUtil.timestamp();
  let recently =
    switch (Stdlib.Hashtbl.find_opt(last_save_ts, k)) {
    | Some(t) => Float.(now -. t < 10000.)
    | None => false
    };
  if (!unchanged && !(busy && recently)) {
    save(prefix, name, Agent.Persistent.persist(agent));
    Stdlib.Hashtbl.replace(last_saved, k, agent);
    Stdlib.Hashtbl.replace(last_save_ts, k, now);
  };
};
