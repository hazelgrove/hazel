open Alcotest;

module SM = Web.ScratchMode;

let scratch_model = (): SM.Model.t => {
  current: 0,
  scratchpads: [
    SM.Scratchpad.blank_code("Scratchpad 1"),
    SM.Scratchpad.blank_code("Scratchpad 2"),
  ],
};

let update = (action: SM.Update.t, model: SM.Model.t): SM.Model.t =>
  SM.Update.update(
    ~schedule_action=_ => (),
    ~settings=Web.Settings.Model.init,
    ~is_documentation=false,
    action,
    model,
  ).
    model;

let chat_title = (agent: Web.Agent.Model.t): string =>
  Web.ChatSystem.Utils.find_chat(agent.chat_system.current, agent.chat_system).
    title;

let agent_of = (sp: SM.Scratchpad.t): Web.Agent.Model.t =>
  switch (sp.kind) {
  | Code({agent, _}) => agent
  | Drv(_) => fail("expected a code slide")
  };

/* Agent replies arrive asynchronously. One that arrives after you switched
   slides still belongs to the slide that asked: it used to land on the
   current slide instead, raising "Chat not found" for chat-addressed
   replies (dropping the reply and leaving the asking agent waiting). */
let agent_reply_follows_its_slide = () => {
  let model = scratch_model();
  let asker = List.nth_exn(model.scratchpads, 0);
  let chat = agent_of(asker).chat_system.current;
  let switched = update(SwitchSlide(1), model);
  let replied =
    update(
      AgentAction(
        asker.id,
        HandleChatNamingResponse("Greener comments", chat),
      ),
      switched,
    );
  check(
    string,
    "the reply lands on the slide that asked",
    "Greener comments",
    chat_title(agent_of(List.nth_exn(replied.scratchpads, 0))),
  );
  check(
    bool,
    "the current slide's agent is untouched",
    true,
    phys_equal(
      agent_of(List.nth_exn(replied.scratchpads, 1)),
      agent_of(List.nth_exn(switched.scratchpads, 1)),
    ),
  );
  check(int, "the current slide stays current", 1, replied.current);
};

/* A slide's id outlives a rename (routing by name would drop the reply)
   and a hydration (which swaps the placeholder for the loaded slide). */
let slide_id_is_stable = () => {
  let model = scratch_model();
  let asker = List.nth_exn(model.scratchpads, 0);
  let renamed: SM.Model.t = {
    ...model,
    scratchpads:
      Util.ListUtil.put_nth(
        0,
        {
          ...asker,
          name: "Renamed",
        },
        model.scratchpads,
      ),
  };
  let chat = agent_of(asker).chat_system.current;
  let replied =
    update(
      AgentAction(asker.id, HandleChatNamingResponse("Still mine", chat)),
      renamed,
    );
  check(
    string,
    "a reply finds its renamed slide",
    "Still mine",
    chat_title(agent_of(List.nth_exn(replied.scratchpads, 0))),
  );
  let dormant: SM.Model.t = {
    current: 1,
    scratchpads: [
      SM.Scratchpad.blank_code("Scratchpad 1"),
      SM.Scratchpad.dormant_code("Scratchpad never stored"),
    ],
  };
  let placeholder = List.nth_exn(dormant.scratchpads, 1);
  let hydrated =
    SM.Persist.hydrate_current(
      ~settings=Language.CoreSettings.on,
      "scratch",
      dormant,
    );
  let loaded = List.nth_exn(hydrated.scratchpads, 1);
  check(bool, "hydration loads the slide", false, loaded.dormant);
  check(
    bool,
    "hydration keeps the placeholder's id",
    true,
    Haz3lcore.Id.equal(placeholder.id, loaded.id),
  );
};

/* The slide that asked is gone: its reply is dropped rather than landing
   on whichever slide took its position. */
let agent_reply_to_deleted_slide_is_dropped = () => {
  let model = scratch_model();
  let asker = List.nth_exn(model.scratchpads, 0);
  let chat = agent_of(asker).chat_system.current;
  let deleted: SM.Model.t = {
    current: 0,
    scratchpads: List.tl_exn(model.scratchpads),
  };
  let replied =
    update(
      AgentAction(asker.id, HandleChatNamingResponse("Orphan", chat)),
      deleted,
    );
  check(
    bool,
    "the remaining slide is untouched",
    true,
    phys_equal(replied, deleted),
  );
};

/* A reply can change a slide you switched away from; saving persists it
   (the conversation and the editor) without waiting for you to return. */
let background_slide_persists = () => {
  let prefix = "scratch-agent-test";
  let model = scratch_model();
  let asker = List.nth_exn(model.scratchpads, 0);
  let chat = agent_of(asker).chat_system.current;
  let switched = update(SwitchSlide(1), model);
  SM.Persist.save(prefix, switched);
  let replied =
    update(
      AgentAction(asker.id, HandleChatNamingResponse("Saved away", chat)),
      switched,
    );
  let edited: SM.Model.t = {
    ...replied,
    scratchpads:
      Util.ListUtil.put_nth(
        0,
        SM.Scratchpad.mk_code(
          ~name=asker.name,
          ~editor=
            Web.CellEditor.Model.mk(
              Haz3lcore.Editor.Model.mk(
                Option.value_exn(
                  Haz3lcore.Parser.to_zipper(~root=Exp, "1 + 2"),
                ),
                ~root=Exp,
              ),
            ),
          (),
        )
        |> (
          (sp: SM.Scratchpad.t) =>
            switch (sp.kind) {
            | Code({editor, _}) => {
                ...sp,
                kind:
                  Code({
                    editor,
                    agent: agent_of(List.nth_exn(replied.scratchpads, 0)),
                  }),
              }
            | Drv(_) => sp
            }
        ),
        replied.scratchpads,
      ),
  };
  SM.Persist.save(prefix, edited);
  let reloaded =
    SM.Persist.load_scratchpad(
      ~settings=Language.CoreSettings.on,
      prefix,
      asker.name,
    );
  check(
    string,
    "the reply's conversation is saved",
    "Saved away",
    chat_title(agent_of(reloaded)),
  );
  check(
    string,
    "the background slide's editor is saved",
    "1 + 2",
    switch (reloaded.kind) {
    | Code({editor, _}) => Web.CellEditor.Model.to_string(editor)
    | Drv(_) => fail("expected a code slide")
    },
  );
};

let tests = (
  "ScratchMode.agent",
  [
    test_case(
      "agent reply follows its slide",
      `Quick,
      agent_reply_follows_its_slide,
    ),
    test_case("slide ids are stable", `Quick, slide_id_is_stable),
    test_case(
      "agent reply to a deleted slide is dropped",
      `Quick,
      agent_reply_to_deleted_slide_is_dropped,
    ),
    test_case(
      "a background slide's reply is saved",
      `Quick,
      background_slide_persists,
    ),
  ],
);
