open Util;

/* A request identity must outlive Undo and be distinct across slides.
   Keep the non-serializable abort handles outside page snapshots. */
let next = ref(0);
let fresh = () => {
  next := next^ + 1;
  next^;
};
let handles: Hashtbl.t(int, API.streaming_handle) =
  Hashtbl.create((module Int));
let register = (seq, handle) => Hashtbl.set(handles, ~key=seq, ~data=handle);
let finish = seq => Hashtbl.remove(handles, seq);
let abort = seq =>
  switch (Hashtbl.find(handles, seq)) {
  | None => ()
  | Some(handle) =>
    finish(seq);
    handle.abort();
  };

/* A turn can also be waiting on evaluation or retry backoff. Like a
   stream, a timer lives outside the snapshots that refer to it. */
type timer =
  | Dispatch(Id.t)
  | Retry(int);
let timers: Hash_set.t(timer) = Hash_set.Poly.create();
let cancel_timer = timer => Hash_set.remove(timers, timer);
let defer = (timer, schedule, fire) => {
  Hash_set.add(timers, timer);
  schedule(() =>
    if (Hash_set.mem(timers, timer)) {
      cancel_timer(timer);
      fire();
    }
  );
};

let restore_send = (agent: AgentModel.Model.t) => {
  let agent =
    switch (agent.pending_dispatch_send) {
    | Some((_, id)) when !Hash_set.mem(timers, Dispatch(id)) => {
        ...agent,
        pending_dispatch_send: None,
      }
    | Some(_)
    | None => agent
    };
  if (Option.is_some(agent.awaiting_response)
      && Option.is_none(agent.pending_dispatch_send)
      && !Hashtbl.mem(handles, agent.main_llm_seq)
      && !Hash_set.mem(timers, Retry(agent.main_llm_seq))) {
    AgentUtils.clear_pending_assistant_stream({
      ...agent,
      awaiting_response: None,
      last_empty_retry_attempt: None,
      last_active_task_nudge_attempt: None,
    });
  } else {
    agent;
  };
};

let restore = agent => {
  let agent = restore_send(agent);
  if (Option.is_some(agent.compaction_in_progress)
      && !Hashtbl.mem(handles, agent.compaction_llm_seq)) {
    {
      ...agent,
      compaction_in_progress: None,
      compaction_method_override: None,
    };
  } else {
    agent;
  };
};
