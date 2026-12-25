open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  current: int,
  scratchpads: list(Slide.t),
};

/* The monolithic export/import format (per-slide keys are the live
   storage; see Persist below). */
[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent = (int, list(Slide.persistent));

let scratchpad_names = (model: t): list(string) =>
  List.map(~f=(s: Slide.t) => s.name, model.scratchpads);

/* The loaded slides of `from` that `model` no longer has, with their chats.
   A slide is known by its chats, as a new one may take its name. */
let gone_chats = (~from: t, model: t): list((string, Agent.Persistent.t)) => {
  let has_chat_of = (agent: Agent.Model.t, s: Slide.t) =>
    switch (s.kind) {
    | Code(c) =>
      phys_equal(c.agent, agent)
      || Id.Map.existsi(agent.chat_system.chat_map, ~f=(~key, ~data as _) =>
           Id.Map.mem(c.agent.chat_system.chat_map, key)
         )
    | Drv(_) => false
    };
  List.filter_map(from.scratchpads, ~f=(s: Slide.t) =>
    switch (s.dormant, s.kind) {
    | (false, Code({ agent, _ }))
        when !List.exists(model.scratchpads, ~f=has_chat_of(agent)) =>
      Some((s.name, Agent.Persistent.persist(agent)))
    | (false, Code(_) | Drv(_))
    | (true, Code(_) | Drv(_)) => None
    }
  );
};

/* `model` with these chats, on the slides of these names. */
let with_chats = (chats: list((string, Agent.Persistent.t)), model: t): t => {
  ...model,
  scratchpads:
    List.map(model.scratchpads, ~f=(s: Slide.t) =>
      switch (s.kind, List.Assoc.find(chats, s.name, ~equal=String.equal)) {
      | (Code({ editor, agent: _ }), Some(chat)) => {
          ...s,
          kind:
            Code({
              editor,
              agent: Agent.Persistent.unpersist(chat),
            }),
        }
      | (Code(_), None)
      | (Drv(_), _) => s
      }
    ),
};

/* The assistant has no undo steps of its own, so an undo entry holds none of
   its state: each slide carries this one instead, until
   SlideStore.with_present_chats gives the slide its own. */
let no_chats: Lazy.t(Agent.Model.t) = lazy(Agent.Utils.init());

let without_chats = (model: t): t => {
  ...model,
  scratchpads:
    List.map(model.scratchpads, ~f=(s: Slide.t) =>
      switch (s.kind) {
      | Code({ editor, agent: _ }) => {
          ...s,
          kind:
            Code({
              editor,
              agent: Lazy.force(no_chats),
            }),
        }
      | Drv(_) => s
      }
    ),
};
