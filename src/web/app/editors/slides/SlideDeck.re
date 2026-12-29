open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  current: int,
  slides: list(Slide.t),
};

let current = (deck: t) => List.nth_exn(deck.slides, deck.current);

let replace_current = (deck: t, slide: Slide.t): t => {
  ...deck,
  slides: ListUtil.put_nth(deck.current, slide, deck.slides),
};

let append = (deck: t, slide: Slide.t): t => {
  current: List.length(deck.slides),
  slides: deck.slides @ [slide],
};

let names = (model: t): list(string) =>
  List.map(~f=(s: Slide.t) => s.name, model.slides);

/* The loaded slides of `from` that `model` no longer has, with their chats.
   A slide is known by its chats, as a new one may take its name.
   A dormant placeholder still owns the stored conversation. Treating it
   as a deletion would put a stale copy in the redo entry. */
let gone_chats =
    (~from: t, model: t): list((string, AgentModel.Persistent.t)) => {
  let has_chat_of = (name, agent: AgentModel.Model.t, s: Slide.t) =>
    switch (s.dormant, s.kind) {
    | (true, _) => String.equal(s.name, name)
    | (false, Code(c)) =>
      phys_equal(c.agent, agent)
      || Id.Map.existsi(agent.chat_system.chat_map, ~f=(~key, ~data as _) =>
           Id.Map.mem(c.agent.chat_system.chat_map, key)
         )
    | (false, Drv(_)) => false
    };
  List.filter_map(from.slides, ~f=(s: Slide.t) =>
    switch (s.dormant, s.kind) {
    | (false, Code({ agent, _ }))
        when !List.exists(model.slides, ~f=has_chat_of(s.name, agent)) =>
      Some((s.name, AgentModel.Persistent.persist(agent)))
    | (false, Code(_) | Drv(_))
    | (true, Code(_) | Drv(_)) => None
    }
  );
};

/* `model` with these chats, on the slides of these names. */
let with_chats =
    (chats: list((string, AgentModel.Persistent.t)), model: t): t => {
  ...model,
  slides:
    List.map(model.slides, ~f=(s: Slide.t) =>
      switch (s.kind, List.Assoc.find(chats, s.name, ~equal=String.equal)) {
      | (Code({ editor, agent: _ }), Some(chat)) => {
          ...s,
          kind:
            Code({
              editor,
              agent: AgentModel.Persistent.unpersist(chat),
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
let no_chats: Lazy.t(AgentModel.Model.t) = lazy(AgentUtils.init());

let without_chats = (model: t): t => {
  ...model,
  slides:
    List.map(model.slides, ~f=(s: Slide.t) =>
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
