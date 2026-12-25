open Alcotest;
open Web;

/* Opening a share link never changes or removes a scratchpad that is there. */

let settings = Language.CoreSettings.on;
let prefix = "scratch";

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
  |> ScratchMode.add_shared(~settings, ~name, ~text)
  |> ScratchMode.Persist.save_current(~autosave=false, prefix);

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
      ~autosave=false,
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
let at_address = (href: string, f: (unit => string) => 'a): 'a => {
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
  case("a link with or without a name opens from another mode", () => {
    Editors.StoreMode.save(Documentation);
    List.iter(
      [("?share=1", "Unknown Share"), ("?name=Demo&share=1", "Demo")],
      ~f=((query, name)) => {
        let href = "http://localhost/" ++ query;
        at_address(
          href,
          address => {
            switch (Editors.Store.load(~settings, ~instructor_mode=false)) {
            | Scratch(m) =>
              let sp = List.nth_exn(m.scratchpads, m.current);
              check(
                pair(string, string),
                "open",
                (name, "1"),
                (sp.name, text_of(sp)),
              );
            | other => fail("opened " ++ Editors.Model.mode_string(other))
            };
            check(string, "not yet on screen", href, address());
            check(
              option(string),
              "not yet saved",
              None,
              HazelDB.kv_get(ScratchMode.Persist.slide_key("scratch", name)),
            );
          },
        );
      },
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
        ("https://h.org/a/b/?share=1&name=2", "https://h.org/a/b/"),
        ("https://h.org/a?x&share=1=&y=%20+", "https://h.org/a?x&y=%20+"),
        ("https://h.org/a?name=2#f?share=1", "https://h.org/a#f?share=1"),
        (
          "https://h.org/a?shared=1&rename=2",
          "https://h.org/a?shared=1&rename=2",
        ),
        ("file:///a%20b/index.html?share=1", "file:///a%20b/index.html"),
        ("https://h.org/?%73hare=1&share=2&n%61me=Demo", "https://h.org/"),
      ],
      ~f=((href, expected)) =>
      at_address(
        href,
        address => {
          ShareLink.clear_address();
          check(string, href, expected, address());
        },
      )
    )
  ),
  case("a frame may be forbidden to change its address", () => {
    let href = "http://localhost/?share=1";
    at_address(href, address =>
      FakePage.with_props(
        FakePage.window,
        [
          (
            "history",
            Js.Unsafe.eval_string(
              {|({ replaceState() { throw new DOMException("sandbox", "SecurityError"); } })|},
            ),
          ),
        ],
        () => {
          ShareLink.clear_address();
          check(string, "unchanged", href, address());
        },
      )
    );
  }),
];

/* Adding a link and then following it leaves every unrelated byte alone. */
let address_law = {
  let params = {
    QCheck.Gen.(
      QCheck.make(
        ~print=QCheck.Print.list(Fn.id),
        ~shrink=QCheck.Shrink.list,
        list_size(
          int_bound(5),
          oneof_list([
            "flag",
            "x=a+b",
            "x=%20+",
            "y=",
            "shared=1",
            "rename=2",
            "x=%2f",
          ]),
        ),
      )
    );
  };
  let cases = QCheck.pair(params, params);
  QuickAndSlow.law(
    ~quick=20,
    ~count=200,
    "taking out a link restores the address",
    cases,
    ((before, after)) => {
      let url = params =>
        "https://h.org/a%20b/"
        ++ (
          List.is_empty(params) ? "" : "?" ++ String.concat(~sep="&", params)
        )
        ++ "#f?share=1";
      let href = url(before @ ["name=Demo", "share=1="] @ after);
      at_address(
        href,
        address => {
          ShareLink.clear_address();
          String.equal(url(before @ after), address());
        },
      );
    },
  );
};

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
    let page =
      OneLessonPage.first()
      |> Page.Update.calculate(
           ~schedule_action=_ => (),
           ~is_edited=false,
           ~dynamics=false,
         );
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
  opening @ reading @ address @ address_law @ toast_tests,
);
