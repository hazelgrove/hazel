open Util;
/* Conversation storage shared by configuration and scratch slides. */
let key = (prefix: string, name: string): string =>
  prefix ++ ":" ++ name ++ ":agent";
let save = (prefix: string, name: string, agent: Agent.Persistent.t): unit => {
  let key = key(prefix, name);
  let serialized =
    agent |> Agent.Persistent.sexp_of_t |> Sexplib.Sexp.to_string;
  HazelDB.kv_save(key, serialized);
};

let load = (prefix: string, name: string): option(Agent.Persistent.t) =>
  switch (HazelDB.kv_get(key(prefix, name))) {
  | Some(data) =>
    try(Some(data |> Sexplib.Sexp.of_string |> Agent.Persistent.t_of_sexp)) {
    | _ => None
    }
  | None => None
  };

/* Change-gate for agent saves: serializing a long conversation on
   every editor autosave is the expensive part, so skip when the agent
   model is physically unchanged (edits rebuild the scratchpad record
   but reuse the agent field). */
let last_saved_agent: Hashtbl.t(string, Agent.Model.t) =
  Hashtbl.create(~size=8, (module String));
let last_agent_save_ts: Hashtbl.t(string, float) =
  Hashtbl.create(~size=8, (module String));

let save_if_changed = (~autosave, prefix, name, agent: Agent.Model.t) => {
  let agent_key_str = key(prefix, name);
  /* the agent model changes on every streamed chunk, so a physical
     equality gate saved (and serialized, several MB) many times a
     second while the model spoke; gate on the fields that persist */
  let unchanged =
    switch (Hashtbl.find(last_saved_agent, agent_key_str)) {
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
    Option.exists(Hashtbl.find(last_agent_save_ts, agent_key_str), ~f=t =>
      Float.(now -. t < 10000.)
    );
  if (!unchanged && !(autosave && busy && recently)) {
    save(prefix, name, Agent.Persistent.persist(agent));
    /* A journaled save is not in the store: the page may only have been
       hidden. Whatever it holds then has to be saved, also what was in the
       store before, or a reload would bring the journaled one back. */
    if (HazelDB.journaling^) {
      Hashtbl.remove(last_saved_agent, agent_key_str);
      Hashtbl.remove(last_agent_save_ts, agent_key_str);
    } else {
      Hashtbl.set(last_saved_agent, ~key=agent_key_str, ~data=agent);
      Hashtbl.set(last_agent_save_ts, ~key=agent_key_str, ~data=now);
    };
  };
};
