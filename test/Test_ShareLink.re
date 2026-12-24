open Alcotest;
open Web;

/* Opening a share link never changes or removes a scratchpad that is there. */

let settings = Language.CoreSettings.on;
let prefix = "test-share";

let link = testable(ShareLink.pp, ShareLink.equal);

let text_of = (sp: ScratchMode.Scratchpad.t): string =>
  switch (sp.kind) {
  | Code({ editor, _ }) => CellEditor.Model.to_string(editor)
  | Drv(_) => "a derivation"
  };

/* How an empty scratchpad prints: as its one hole. */
let empty = "¿";

let load = (): ScratchMode.Model.t =>
  ScratchMode.Persist.load_all(
    prefix,
    ~settings,
    ~default_names=["Scratchpad 1"],
    ~default_current=0,
  );

/* What a page load with the link does: stored state, link, save. */
let visit = (~name, text): unit =>
  load()
  |> ScratchMode.open_shared(
       ~settings,
       prefix,
       {
         name,
         text,
       },
     )
  |> ScratchMode.Persist.save_current(prefix);

/* What a later load without the link finds: each scratchpad, and the name of
   the open one. */
let stored = (): (list((string, string)), string) => {
  let m = load();
  let pads =
    List.mapi(m.scratchpads, ~f=(current, sp) =>
      (
        sp.name,
        ScratchMode.Persist.hydrate_current(
          ~settings,
          prefix,
          {
            ...m,
            current,
          },
        ).
          scratchpads
        |> List.nth_exn(_, current)
        |> text_of,
      )
    );
  (pads, List.nth_exn(m.scratchpads, m.current).name);
};

let check_stored = (msg, ~current, pads) =>
  check(
    pair(list(pair(string, string)), string),
    msg,
    (pads, current),
    stored(),
  );

/* Each test starts from an empty store. */
let case = (name, f) =>
  test_case(
    name,
    `Quick,
    () => {
      HazelDB.kv_clear();
      Exn.protect(~f, ~finally=HazelDB.kv_clear);
    },
  );

let opening = [
  case("a free name is kept", () => {
    visit(~name="Mine", "1");
    visit(~name="Demo", "2");
    check_stored(
      "both",
      ~current="Demo",
      [("Scratchpad 1", empty), ("Mine", "1"), ("Demo", "2")],
    );
  }),
  case("a taken name gets the next free number", () => {
    visit(~name="Demo", "1");
    visit(~name="Demo", "2");
    visit(~name="Demo", "3");
    check_stored(
      "all three",
      ~current="Demo (3)",
      [
        ("Scratchpad 1", empty),
        ("Demo", "1"),
        ("Demo (2)", "2"),
        ("Demo (3)", "3"),
      ],
    );
  }),
  case("the same content opens the scratchpad that has it", () => {
    visit(~name="Demo", "1");
    visit(~name="Demo", "2");
    let pads = [("Scratchpad 1", empty), ("Demo", "1"), ("Demo (2)", "2")];
    visit(~name="Demo", "1");
    check_stored("under the link's name", ~current="Demo", pads);
    visit(~name="Demo", "2");
    check_stored("under a numbered name", ~current="Demo (2)", pads);
  }),
  case("a derivation of the same name is kept", () => {
    let drv = ScratchMode.Scratchpad.blank_drv(~settings, "Demo");
    ScratchMode.Persist.save_current(
      prefix,
      {
        current: 0,
        scratchpads: [drv],
      },
    );
    visit(~name="Demo", "1");
    check_stored(
      "both",
      ~current="Demo (2)",
      [("Demo", "a derivation"), ("Demo (2)", "1")],
    );
  }),
  case("a name that is a storage key of its own is not taken", () => {
    let sexp_of_agent = (a: Agent.Persistent.t) =>
      a |> Agent.Persistent.sexp_of_t |> Sexplib.Sexp.to_string;
    let empty_agent = Agent.Utils.init();
    let seeded =
      Agent.Utils.append_message(
        ~chat_id=empty_agent.chat_system.current,
        Message.Utils.mk_user_message("keep this conversation"),
        empty_agent,
      )
      |> Agent.Persistent.persist;
    visit(~name="Demo", "1");
    ScratchMode.Persist.save_agent(prefix, "Demo", seeded);
    visit(~name="_meta", "2");
    visit(~name="Demo:agent", "3");
    check_stored(
      "the roster and the conversation are intact",
      ~current="Demo:agent (2)",
      [
        ("Scratchpad 1", empty),
        ("Demo", "1"),
        ("_meta (2)", "2"),
        ("Demo:agent (2)", "3"),
      ],
    );
    check(
      bool,
      "seeded conversation differs from a fresh empty one",
      false,
      String.equal(
        sexp_of_agent(seeded),
        sexp_of_agent(Agent.Persistent.persist(empty_agent)),
      ),
    );
    check(
      option(string),
      "Demo's conversation is unchanged",
      Some(sexp_of_agent(seeded)),
      Option.map(
        ScratchMode.Persist.load_agent(prefix, "Demo"),
        ~f=sexp_of_agent,
      ),
    );
  }),
];

let of_params = params =>
  ShareLink.of_params(List.Assoc.find(params, ~equal=String.equal));

let reading = [
  test_case(
    "a link reads back as what was shared",
    `Quick,
    () => {
      let shared: ShareLink.t = {
        name: "Scratchpad 1 (2)",
        text: "let x = \"50% & more\" in\nx ++ \"é\"",
      };
      check(
        option(link),
        "round trip",
        Some(shared),
        of_params(ShareLink.to_params(shared)),
      );
    },
  ),
  test_case("a link that does not decode is ignored", `Quick, () =>
    List.iter(["%", "%FF", "%E2%82"], ~f=share =>
      check(
        option(link),
        share,
        None,
        of_params([("name", "Demo"), ("share", share)]),
      )
    )
  ),
];

let tests = ("ShareLink", opening @ reading);
