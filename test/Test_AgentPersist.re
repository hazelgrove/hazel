open Web;
open Alcotest;

/* The persisted agent must not carry rebuildable bulk: the tool registry
   and the composed system prompt (~47KB, present in THREE places on a
   fresh agent) are swapped for a sentinel at persist and restamped from
   code at unpersist. */

let sexp_len = (p: Agent.Persistent.t): int =>
  Agent.Persistent.sexp_of_t(p) |> Sexplib.Sexp.to_string |> String.length;

/* A saved chat needs the comparison state even before its first send. */
let require_program = () => {
  let agent = Agent.Utils.init();
  let chat =
    ChatSystem.Utils.find_chat(agent.chat_system.current, agent.chat_system);
  let saved = Chat.Model.sexp_of_t(chat);
  ignore(Chat.Model.t_of_sexp(saved));
  let incomplete =
    switch (saved) {
    | Sexplib.Sexp.List(fields) =>
      Sexplib.Sexp.List(
        List.filter(
          fields,
          ~f=
            fun
            | Sexplib.Sexp.List([Atom("program"), _]) => false
            /* Preserve every other field so only the missing program can cause
               rejection. */
            | _ => true,
        ),
      )
    /* Only a field list can represent this saved record. */
    | _ => fail("expected a record")
    };
  check(
    bool,
    "missing saved program",
    true,
    Result.is_error(Result.try_with(() => Chat.Model.t_of_sexp(incomplete))),
  );
  let json = Chat.Model.yojson_of_t(chat);
  ignore(Chat.Model.t_of_yojson(json));
  let incomplete =
    switch (json) {
    | `Assoc(fields) =>
      `Assoc(List.Assoc.remove(fields, "program", ~equal=String.equal))
    /* Only an object can represent this exported record. */
    | _ => fail("expected a JSON record")
    };
  check(
    bool,
    "missing exported program",
    true,
    Result.is_error(
      Result.try_with(() => Chat.Model.t_of_yojson(incomplete)),
    ),
  );
};

let tests = (
  "AgentPersist",
  [
    test_case("reject a chat without program state", `Quick, require_program),
    test_case(
      "tool snapshots round trip formatting and holes",
      `Quick,
      () => {
        open Haz3lcore;
        let code = "let a = 1 in\n\nlet b = ? in\n  b\n";
        let z = Test_AgentTools.mk_zipper(code);
        let text = PersistentZipper.to_string(z) ++ "\n";
        let restored = AgentToolResult.segment_of_text(text) |> Zipper.unzip;
        check(
          string,
          "lossless snapshot text",
          text,
          PersistentZipper.to_string(restored) ++ "\n",
        );
      },
    ),
    test_case(
      "text diffs preserve expression fragments and module members",
      `Quick,
      () => {
        open Haz3lcore;
        let render = s =>
          s
          |> Indentation.shallow_complete_segment
          |> CompositionView.Public.print_segment;
        List.iter(
          ~f=
            ((root, text)) => {
              let old = Option.value_exn(FastParse.of_text(~root, text));
              let restored = AgentToolResult.segment_of_diff_text(text);
              check(string, "diff preview", render(old), render(restored));
            },
          [
            (Sort.Exp, "let x = 1 in"),
            (Sort.Exp, "let x = 1 in\n"),
            (Sort.Mod, "let x = 1"),
            (Sort.Mod, "type t = Int"),
          ],
        );
      },
    ),
    test_case(
      "a diff keeps the holes written before what could take them in",
      `Quick,
      () =>
      List.iter(["x ⧖ (y)", "¿(x)", "5 ⧖ ¿"], ~f=text =>
        check(
          string,
          "diff preview",
          text,
          Haz3lcore.(
            AgentToolResult.segment_of_diff_text(text)
            |> MarkerParse.seg_to_text
          ),
        )
      )
    ),
    test_case(
      "fresh agent persists small",
      `Quick,
      () => {
        let n = sexp_len(Agent.Persistent.persist(Agent.Utils.init()));
        check(
          bool,
          "under 10KB (was ~152KB with embedded prompt copies): "
          ++ string_of_int(n),
          true,
          n < 10_000,
        );
      },
    ),
    test_case(
      "unpersist restamps prompt and tools",
      `Quick,
      () => {
        let round =
          Agent.Persistent.unpersist(
            Agent.Persistent.persist(Agent.Utils.init()),
          );
        let cur =
          Haz3lcore.CompositionPrompt.self |> String.concat(~sep="\n");
        check(
          bool,
          "system_prompt restored",
          true,
          String.equal(round.prompting.system_prompt, cur),
        );
        check(
          bool,
          "tool registry restored",
          true,
          Poly.equal(
            round.prompting.tools,
            Haz3lcore.CompositionUtils.Public.tools,
          ),
        );
        /* every chat's root prompt message restored with its api copy */
        let prompts_ok =
          Haz3lcore.Id.Map.for_all(
            round.chat_system.chat_map, ~f=(chat: Chat.Model.t) =>
            Haz3lcore.Id.Map.for_all(
              chat.message_map, ~f=(msg: Message.Model.t) =>
              switch (msg.role) {
              | System(Prompt) =>
                String.equal(msg.content, String.strip(cur))
                && Option.is_some(msg.api_message)
              | _ => true
              }
            )
          );
        check(bool, "chat prompt messages restored", true, prompts_ok);
      },
    ),
  ],
);
