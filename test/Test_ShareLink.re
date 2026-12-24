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
  case("a final newline is part of the content", () => {
    let pads = [("Scratchpad 1", empty), ("Demo", "1\n")];
    visit(~name="Demo", "1\n");
    check_stored("kept", ~current="Demo", pads);
    visit(~name="Demo", "1\n");
    check_stored("the same content", ~current="Demo", pads);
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

/* The names of the scratchpads after renaming the open one, when the user
   gives the prompt these answers in turn. */
let rename = (~answers: list(string), m: ScratchMode.Model.t): list(string) => {
  module Js = Js_of_ocaml.Js;
  let left = ref(answers);
  let prompt = (_, _) =>
    switch (left^) {
    | [] => Js.null
    | [answer, ...rest] =>
      left := rest;
      Js.some(Js.string(answer));
    };
  FakePage.with_props(
    FakePage.window,
    [("prompt", Js.Unsafe.inject(Js.wrap_callback(prompt)))],
    () =>
    ScratchMode.Update.update(
      ~schedule_action=_ => (),
      ~settings=Settings.Model.init,
      ~is_documentation=false,
      RenameSlide,
      m,
    ).
      model
    |> ScratchMode.Model.scratchpad_names
  );
};

let renaming = [
  case("a scratchpad is not renamed over another's storage", () => {
    let m: ScratchMode.Model.t = {
      current: 1,
      scratchpads:
        List.map(["Demo", "Mine"], ~f=ScratchMode.Scratchpad.blank_code),
    };
    check(
      list(string),
      "asked again until the name is free",
      ["Demo", "Fresh"],
      rename(~answers=["Demo", "_meta", "Demo:agent", "Fresh"], m),
    );
    check(
      list(string),
      "its own name is free",
      ["Demo", "Mine"],
      rename(~answers=["Mine"], m),
    );
  }),
];

let adding = [
  case("a new scratchpad's number is not one whose storage is used", () => {
    let m: ScratchMode.Model.t = {
      current: 0,
      scratchpads: [ScratchMode.Scratchpad.blank_code("Scratchpad 1:agent")],
    };
    check(
      list(string),
      "1 would have its conversation where that program is",
      ["Scratchpad 1:agent", "Scratchpad 2"],
      ScratchMode.Update.update(
        ~schedule_action=_ => (),
        ~settings=Settings.Model.init,
        ~is_documentation=false,
        AddSlide,
        m,
      ).
        model
      |> ScratchMode.Model.scratchpad_names,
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

module H = Virtual_dom_test_helpers.Node_helpers;
module Js = Js_of_ocaml.Js;

let attr_of = (name: string, node: H.t): option(string) =>
  switch (node) {
  | Element({ attributes, _ }) =>
    List.Assoc.find(attributes, name, ~equal=String.equal)
  | Text(_)
  | Widget => None
  };

/* Run [f] with the page at [href]; [f] gets a function that reads the address,
   which history.replaceState changes. */
let at_address = (href: string, f: (unit => string) => unit): unit => {
  let location: Js.Unsafe.any = Js.Unsafe.get(FakePage.window, "location");
  let replace_state = (_, _, url: Js.t(Js.js_string)) =>
    Js.Unsafe.set(location, "href", url);
  FakePage.with_props(
    location, [("href", Js.Unsafe.inject(Js.string(href)))], () =>
    FakePage.with_props(
      FakePage.window,
      [
        (
          "history",
          Js.Unsafe.obj([|
            (
              "replaceState",
              Js.Unsafe.inject(Js.wrap_callback(replace_state)),
            ),
          |]),
        ),
      ],
      () =>
      f(() => Js.to_string(Js.Unsafe.get(location, "href")))
    )
  );
};

let address = [
  case("a link's address opens as what was shared", () => {
    let shared: ShareLink.t = {
      name: "Scratchpad 1 (2)",
      text: "\"50% & more\" ++ \"é\"\n",
    };
    at_address("http://localhost/dev/?old=1#debug", _ => {
      let url = ShareLink.url(shared);
      at_address(url, _ =>
        check(option(link), url, Some(shared), ShareLink.current())
      );
      check(
        bool,
        "without the page's own fragment",
        false,
        String.is_substring(url, ~substring="debug"),
      );
    });
  }),
  case("a page load with a link opens it, whatever the mode was", () => {
    Editors.StoreMode.save(Documentation);
    let shared: ShareLink.t = {
      name: "Demo",
      text: "1",
    };
    at_address("http://localhost/", _ =>
      at_address(ShareLink.url(shared), _ =>
        switch (Editors.Store.load(~settings, ~instructor_mode=false)) {
        | Scratch(m) =>
          let sp = List.nth_exn(m.scratchpads, m.current);
          check(
            pair(string, string),
            "the shared scratchpad is open",
            ("Demo", "1"),
            (sp.name, text_of(sp)),
          );
        | other => fail("opened " ++ Editors.Model.mode_string(other))
        }
      )
    );
  }),
  case("a link is not done with until autosave has saved without a crash", () => {
    let url =
      ShareLink.url({
        name: "Demo",
        text: "1",
      });
    at_address("http://localhost/", _ =>
      at_address(
        url,
        _ => {
          check(
            bool,
            "leaving does not save",
            false,
            ShareLink.may_save_on_leave(~crashed=false),
          );
          ShareLink.after_save(~crashed=true);
          check(bool, "kept on a crash", true, ShareLink.in_address());
          ShareLink.after_save(~crashed=false);
          check(bool, "taken out", false, ShareLink.in_address());
          check(
            bool,
            "leaving saves again",
            true,
            ShareLink.may_save_on_leave(~crashed=false),
          );
          check(
            bool,
            "but not a crashed page",
            false,
            ShareLink.may_save_on_leave(~crashed=true),
          );
        },
      )
    );
  }),
  case("an unsaved link is saved before its slide is left", () => {
    let url =
      ShareLink.url({
        name: "Demo",
        text: "1",
      });
    let saves = ref(0);
    let leave = (~crashed) =>
      ShareLink.before_leaving_slide(~crashed, ~save=() => incr(saves));
    at_address("http://localhost/", _ =>
      at_address(
        url,
        _ => {
          leave(~crashed=true);
          check(int, "not a crashed page", 0, saves^);
          leave(~crashed=false);
          leave(~crashed=false);
          check(int, "once", 1, saves^);
          check(bool, "taken out", false, ShareLink.in_address());
        },
      )
    );
  }),
  case("the first edit saves what a link opened, unless the page crashed", () => {
    let url =
      ShareLink.url({
        name: "Demo",
        text: "1",
      });
    let saves = ref(0);
    let act = (~crashed, ~changed) =>
      ShareLink.after_change(
        ~crashed,
        ~changed=() => changed,
        ~save=() => incr(saves),
      );
    let leaving_saves = () => ShareLink.may_save_on_leave(~crashed=false);
    let had_crashed = ShareLink.has_crashed^;
    Exn.protect(
      ~finally=() => ShareLink.has_crashed := had_crashed,
      ~f=
        () => {
          at_address("http://localhost/", _ => {
            at_address(
              url,
              _ => {
                act(~crashed=false, ~changed=false);
                check(int, "not before an edit", 0, saves^);
                check(
                  bool,
                  "leaving does not save yet",
                  false,
                  leaving_saves(),
                );
                act(~crashed=false, ~changed=true);
                act(~crashed=false, ~changed=true);
                check(int, "saved at the first edit", 1, saves^);
                check(
                  bool,
                  "leaving saves from then on",
                  true,
                  leaving_saves(),
                );
              },
            );
            /* Last, as a page that has crashed stays so. */
            at_address(
              url,
              _ => {
                act(~crashed=true, ~changed=true);
                act(~crashed=false, ~changed=true);
                check(
                  int,
                  "not on a crash, nor an edit after one",
                  1,
                  saves^,
                );
                check(bool, "the link stays", true, ShareLink.in_address());
              },
            );
          })
        },
    );
  }),
  case(
    "an edit or a reply changes the open content, a caret move does not", () => {
    let m: ScratchMode.Model.t = {
      current: 0,
      scratchpads: [ScratchMode.Scratchpad.blank_code("Demo")],
    };
    let content = m => Editors.Model.open_content(Scratch(m));
    let update = (action: ScratchMode.Update.t, m) =>
      ScratchMode.Update.update(
        ~schedule_action=_ => (),
        ~settings=Settings.Model.init,
        ~is_documentation=false,
        action,
        m,
      ).
        model;
    let perform = (action: Haz3lcore.Action.t) =>
      update(CellAction(MainEditor(Perform(action))));
    let typed = perform(Insert("1"), m);
    check(bool, "typing", false, Poly.equal(content(m), content(typed)));
    check(
      bool,
      "moving",
      true,
      Poly.equal(content(typed), content(perform(Move(Start), typed))),
    );
    let chat =
      switch (List.hd_exn(m.scratchpads).kind) {
      | Code({ agent, _ }) => agent.chat_system.current
      | Drv(_) => fail("a derivation")
      };
    let said =
      update(AgentAction(AppendSlashCommandOutput(chat, Notice("x"))), m);
    check(
      bool,
      "a line in the conversation",
      false,
      Poly.equal(content(m), content(said)),
    );
  }),
  case("a link that cannot be read is taken out at page load", () => {
    Editors.StoreMode.save(Scratch);
    at_address("http://localhost/", _ =>
      at_address("http://localhost/?name=Demo&share=%25&x=2", address => {
        ignore(Editors.Store.load(~settings, ~instructor_mode=false));
        check(string, "gone", "http://localhost/?x=2", address());
      })
    );
  }),
  case("only the link is taken out of the address", () =>
    List.iter(
      [
        "http://localhost/dev/?name=Demo&share=1&x=2#y",
        /* one that does not decode */
        "http://localhost/dev/?name=Demo&share=%25&x=2#y",
      ],
      ~f=href =>
      at_address(
        href,
        address => {
          check(bool, "there is a link", true, ShareLink.in_address());
          ShareLink.clear_address();
          check(bool, "it is gone", false, ShareLink.in_address());
          check(
            string,
            "the rest stays",
            "http://localhost/dev/?x=2#y",
            address(),
          );
        },
      )
    )
  ),
];

/* Fake #link-toast element and controllable timers on window/document. */
let make_toast_harness: Js.Unsafe.any =
  Js.Unsafe.eval_string(
    {|(() => {
      const classes = new Set();
      let nextId = 1;
      const timers = new Map();
      const textLog = [];
      let text = "";
      const toast = {
        classList: {
          add: c => classes.add(c),
          remove: c => classes.delete(c),
          contains: c => classes.has(c),
        },
        get textContent() { return text; },
        set textContent(v) {
          text = v === null || v === undefined ? "" : String(v);
          textLog.push(text);
        },
      };
      const setTimeout = (fn, ms) => {
        const id = nextId++;
        timers.set(id, { fn, ms });
        return id;
      };
      const clearTimeout = id => { timers.delete(id); };
      const runTimers = maxMs => {
        for (const [id, t] of Array.from(timers.entries())) {
          if (t.ms <= maxMs) {
            timers.delete(id);
            t.fn();
          }
        }
      };
      const getElementById = id => id === "link-toast" ? toast : null;
      return { toast, setTimeout, clearTimeout, runTimers, getElementById, textLog };
    })|},
  );

/* Replace globalThis.navigator (getter-only in Node 21+) for the duration of f. */
let with_navigator = (nav: Js.Unsafe.any, f: unit => 'a): 'a => {
  let swap: Js.Unsafe.any =
    Js.Unsafe.eval_string(
      {|((val) => {
        const desc = Object.getOwnPropertyDescriptor(globalThis, "navigator");
        Object.defineProperty(globalThis, "navigator", {
          configurable: true,
          writable: true,
          value: val,
        });
        return () => {
          if (desc) Object.defineProperty(globalThis, "navigator", desc);
          else delete globalThis.navigator;
        };
      })|},
    );
  let restore = Js.Unsafe.fun_call(swap, [|nav|]);
  Exn.protect(~f, ~finally=() => ignore(Js.Unsafe.fun_call(restore, [||])));
};

let toast_tests = [
  case("link toast is an empty accessible status region", () => {
    let ninja = Js.Unsafe.obj([||]);
    let page = Page.Model.reset();
    let vdom =
      FakePage.with_props(
        FakePage.document(),
        [
          ("getElementById", Js.Unsafe.inject(Js.wrap_callback(_ => ninja))),
        ],
        () =>
        Page.View.view(
          ~log_model=
            LogSidebar.Model.{
              messages: [],
              is_playing: false,
              current_step: 0,
              total_steps: 0,
              show_details: false,
            },
          ~get_log_and=_ => (),
          ~inject=_ => Ui_effect.Ignore,
          page,
        )
      )
      |> H.unsafe_convert_exn;
    let toast = H.select_first_exn(vdom, ~selector="#link-toast");
    check(option(string), "role", Some("status"), attr_of("role", toast));
    check(
      option(string),
      "aria-live",
      Some("polite"),
      attr_of("aria-live", toast),
    );
    check(
      option(string),
      "aria-atomic",
      Some("true"),
      attr_of("aria-atomic", toast),
    );
    check(
      string,
      "empty until copy",
      "",
      String.strip(H.inner_text(toast)),
    );
  }),
  case("copying a link updates and resets the status region text", () => {
    let h = Js.Unsafe.fun_call(make_toast_harness, [||]);
    let toast = Js.Unsafe.get(h, "toast");
    let run_timers = (ms: float) =>
      ignore(
        Js.Unsafe.meth_call(
          h,
          "runTimers",
          [|Js.Unsafe.inject(Js.float(ms))|],
        ),
      );
    let text_of_toast = () =>
      Js.Unsafe.get(toast, "textContent") |> Js.to_string;
    let shown = () =>
      Js.Unsafe.meth_call(
        Js.Unsafe.get(toast, "classList"),
        "contains",
        [|Js.Unsafe.inject(Js.string("show"))|],
      )
      |> Js.to_bool;
    let fake_clipboard =
      Js.Unsafe.eval_string(
        {|({
          clipboard: undefined,
        })|},
      );
    let exec_copy: Js.Unsafe.any =
      Js.Unsafe.eval_string(
        {|({
          createElement: () => ({
            value: "",
            style: {},
            setAttribute: () => {},
            focus: () => {},
            select: () => {},
          }),
          body: {
            appendChild: () => {},
            removeChild: () => {},
          },
          execCommand: () => true,
        })|},
      );
    let model: ScratchMode.Model.t = {
      current: 0,
      scratchpads: [ScratchMode.Scratchpad.blank_code("Demo")],
    };
    with_navigator(fake_clipboard, () =>
      FakePage.with_props(
        FakePage.window,
        [
          ("setTimeout", Js.Unsafe.get(h, "setTimeout")),
          ("clearTimeout", Js.Unsafe.get(h, "clearTimeout")),
        ],
        () =>
        FakePage.with_props(
          FakePage.document(),
          [
            ("getElementById", Js.Unsafe.get(h, "getElementById")),
            ("createElement", Js.Unsafe.get(exec_copy, "createElement")),
            ("body", Js.Unsafe.get(exec_copy, "body")),
            ("execCommand", Js.Unsafe.get(exec_copy, "execCommand")),
          ],
          () => {
            ScratchMode.Update.encode_scratch_slide(model);
            check(bool, "shown after copy", true, shown());
            check(
              string,
              "text set after copy",
              "Link copied",
              text_of_toast(),
            );
            /* Repeat copy while still shown: clears then re-inserts on tick */
            ScratchMode.Update.encode_scratch_slide(model);
            check(string, "cleared for re-announcement", "", text_of_toast());
            run_timers(0.0);
            check(
              string,
              "restored on next tick",
              "Link copied",
              text_of_toast(),
            );
            /* After hide + fade timers, class and text are cleared */
            run_timers(2000.0);
            check(bool, "hidden after 2s", false, shown());
            run_timers(300.0);
            check(string, "cleared after fade", "", text_of_toast());
          },
        )
      )
    );
  }),
  case("copy toast waits for clipboard writeText and reports failure", () => {
    let run_case =
        (
          ~exec_ok: bool,
          ~action: [
             | `Resolve
             | `Reject
           ],
        ) => {
      let h = Js.Unsafe.fun_call(make_toast_harness, [||]);
      let toast = Js.Unsafe.get(h, "toast");
      let text_of_toast = () =>
        Js.Unsafe.get(toast, "textContent") |> Js.to_string;
      let shown = () =>
        Js.Unsafe.meth_call(
          Js.Unsafe.get(toast, "classList"),
          "contains",
          [|Js.Unsafe.inject(Js.string("show"))|],
        )
        |> Js.to_bool;
      let deferred: Js.Unsafe.any =
        Js.Unsafe.eval_string(
          {|(() => {
            let ok = null, err = null;
            const clipboard = {
              writeText: () => ({
                then: (onOk, onErr) => { ok = onOk; err = onErr; },
              }),
            };
            return {
              nav: { clipboard },
              resolve: () => { if (ok) ok(); },
              reject: () => { if (err) err(new Error("denied")); },
            };
          })()|},
        );
      let exec_copy: Js.Unsafe.any =
        Js.Unsafe.fun_call(
          Js.Unsafe.eval_string(
            {|((ok) => ({
              createElement: () => ({
                value: "",
                style: {},
                setAttribute: () => {},
                focus: () => {},
                select: () => {},
              }),
              body: {
                appendChild: () => {},
                removeChild: () => {},
              },
              execCommand: () => ok,
            }))|},
          ),
          [|Js.Unsafe.inject(Js.bool(exec_ok))|],
        );
      let model: ScratchMode.Model.t = {
        current: 0,
        scratchpads: [ScratchMode.Scratchpad.blank_code("Demo")],
      };
      with_navigator(Js.Unsafe.get(deferred, "nav"), () =>
        FakePage.with_props(
          FakePage.window,
          [
            ("setTimeout", Js.Unsafe.get(h, "setTimeout")),
            ("clearTimeout", Js.Unsafe.get(h, "clearTimeout")),
          ],
          () =>
          FakePage.with_props(
            FakePage.document(),
            [
              ("getElementById", Js.Unsafe.get(h, "getElementById")),
              ("createElement", Js.Unsafe.get(exec_copy, "createElement")),
              ("body", Js.Unsafe.get(exec_copy, "body")),
              ("execCommand", Js.Unsafe.get(exec_copy, "execCommand")),
            ],
            () => {
              ScratchMode.Update.encode_scratch_slide(model);
              check(
                bool,
                "not shown while writeText is still pending",
                false,
                shown(),
              );
              check(
                string,
                "text still empty while pending",
                "",
                text_of_toast(),
              );
              switch (action) {
              | `Resolve =>
                ignore(Js.Unsafe.meth_call(deferred, "resolve", [||]))
              | `Reject =>
                ignore(Js.Unsafe.meth_call(deferred, "reject", [||]))
              };
              (shown(), text_of_toast());
            },
          )
        )
      );
    };
    check(
      pair(bool, string),
      "shows success after writeText resolves",
      (true, "Link copied"),
      run_case(~exec_ok=false, ~action=`Resolve),
    );
    check(
      pair(bool, string),
      "reports failure when writeText rejects and fallback fails",
      (true, "Could not copy link"),
      run_case(~exec_ok=false, ~action=`Reject),
    );
    check(
      pair(bool, string),
      "falls back to execCommand when writeText rejects",
      (true, "Link copied"),
      run_case(~exec_ok=true, ~action=`Reject),
    );
  }),
];

let tests = (
  "ShareLink",
  opening @ renaming @ adding @ reading @ address @ toast_tests,
);
