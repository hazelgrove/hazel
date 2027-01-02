open Web;
open Haz3lcore;
open Test_SlideRoundTrip;
module DB = Test_HazelDB.DB;

/* Only the database is shared. Both tabs may be a save behind. */
let another_tab = f =>
  Ref.set_temporarily(
    HazelDB.tab,
    HazelDB.new_tab(),
    ~f=() => {
      DB.load();
      DB.drain();
      f();
    },
  );

let same_slide = (label, expected, actual) => {
  let observe = observe(~built_in=false);
  Alcotest.(
    check(
      bool,
      label,
      true,
      Sexplib.Sexp.equal(observe(expected), observe(actual)),
    )
  );
};

let roster_case = (~leave=false, ~chat=false, delete) =>
  DB.run(() => {
    let save = (slides: list(Slide.t)) => {
      SlideStore.save_current(
        ~autosave=true,
        Scratch,
        {
          current: List.length(slides) - 1,
          slides,
        },
      );
      DB.drain();
    };
    let first = Work.make(3, 2);
    let middle = {
      ...first,
      name: "chapter:1",
    };
    let current = {
      ...Work.type_key(first),
      name: "chapter:2",
    };
    let other = {
      ...first,
      name: "other",
    };
    save([first]);
    let a = HazelDB.tab^;
    let edit = () => {
      save([first, middle]);
      save([first, middle, current]);
    };
    if (delete) {
      edit();
      another_tab(() => save([first, middle]));
    } else {
      another_tab(() => {
        Ref.set_temporarily(HazelDB.tab, a, ~f=edit);
        save([first, other]);
      });
    };
    /* Read the first tab's still-open slide from its own cache. Both
       actions must reuse the unchanged parts of the program. */
    let name = current.name;
    let current =
      SlideStore.load_slide(
        ~settings=Language.CoreSettings.on,
        Scratch,
        name,
      );
    let next =
      if (chat) {
        switch (current.kind) {
        | Code({ editor, agent }) =>
          let agent =
            Agent.Utils.append_message(
              ~chat_id=agent.chat_system.current,
              Message.Utils.mk_agent_message("working", None),
              agent,
            );
          Slide.mk_code(~name, ~editor, ~agent, ());
        | Drv(_) => assert(false)
        };
      } else {
        {
          ...Work.type_key(current),
          name: current.name,
        };
      };
    if (leave) {
      let from: SlideDeck.t = {
        current: 2,
        slides: [first, middle, next],
      };
      SlideStore.save_left(
        Scratch,
        ~from,
        {
          ...from,
          current: 0,
        },
      );
      DB.drain();
    } else {
      save([first, middle, next]);
    };
    another_tab(() => {
      let meta = Option.value_exn(SlideStore.load_meta(Scratch));
      let has = name => List.mem(meta.names, name, ~equal=String.equal);
      Alcotest.(check(bool, "still in the list", true, has(next.name)));
      Alcotest.(
        check(
          bool,
          "kept the other tab's addition",
          !delete,
          has(other.name),
        )
      );
      same_slide(
        "restored the program and chat",
        next,
        SlideStore.load_slide(
          ~settings=Language.CoreSettings.on,
          Scratch,
          next.name,
        ),
      );
    });
  });

let refused = () =>
  DB.run(() => {
    let first = Work.make(3, 2);
    let next = {
      ...first,
      name: "second",
    };
    Work.save(first);
    SlideStore.save_current(
      ~autosave=false,
      Scratch,
      {
        current: 1,
        slides: [first, next],
      },
    );
    while (DB.pending() > 0) {
      if (DB.count("+transactions[0].values.has('scratch:Large')") == 1) {
        DB.abort();
      } else {
        DB.commit();
      };
    };
    another_tab(() => {
      let meta = Option.value_exn(SlideStore.load_meta(Scratch));
      Alcotest.(
        check(
          bool,
          "still in list",
          true,
          List.mem(meta.names, next.name, ~equal=String.equal),
        )
      );
      same_slide(
        "only the refused program failed",
        next,
        SlideStore.load_slide(
          ~settings=Language.CoreSettings.on,
          Scratch,
          next.name,
        ),
      );
    });
  });

/* Both saves change the slide list, but share nothing else. */
let refused_twice = () =>
  DB.run(() => {
    let first = Work.make(3, 2);
    let named = name => {
      ...first,
      name,
    };
    let save = names =>
      SlideStore.save_current(
        ~autosave=true,
        Scratch,
        {
          current: List.length(names) - 1,
          slides: List.map(names, ~f=named),
        },
      );
    save(["a"]);
    DB.drain();
    let names = ["a", "b", "c"];
    save(["a", "b"]);
    DB.abort();
    save(names);
    while (DB.pending() > 0) {
      DB.abort();
    };
    HazelDB.kv_journal(() => save(names));
    DB.crash();
    DB.drain();
    let meta = Option.value_exn(SlideStore.load_meta(Scratch));
    Alcotest.(check(list(string), "slide list", names, meta.names));
    List.iter(names, ~f=name =>
      same_slide(
        name,
        named(name),
        SlideStore.load_slide(
          ~settings=Language.CoreSettings.on,
          Scratch,
          name,
        ),
      )
    );
  });

let recovery_case = () =>
  List.iter(["missing", "damaged", "backup", "mixed"], ~f=damage =>
    DB.run(() => {
      Work.save(Work.make(3, 2));
      DB.drain();
      DB.js(
        {|
        (function(kind) {
          const key = [...disk.keys()].find(k => k.startsWith('item:') && disk.get(k).includes('let x1 ='));
          if(!key) throw Error("middle item");
          const body = disk.get(key);
          if (kind === "mixed") {
            disk.delete([...disk.keys()].find(k => k.startsWith('item:') && disk.get(k).includes('let x0 =')));
            kind = "backup";
          }
          if (kind === "missing") disk.delete(key);
          else {
            const nul = body.indexOf('\0', 1) + 1;
            const payload = body.slice(nul);
            disk.set(key, body.slice(0, nul) + "unreadable" + (kind === "backup" ? payload.slice(payload.indexOf('\n')) : ''));
          }
        })('|}
        ++ damage
        ++ "')",
      );
      DB.crash();
      DB.drain();
      DB.reset_count();
      let loaded = Work.load();
      let text =
        switch (loaded.kind) {
        | Code({ editor, _ }) =>
          PersistentZipper.to_string(editor.editor.editor.state.zipper)
        | Drv(_) => assert(false)
        };
      List.iter(
        [
          String.equal(damage, "mixed") ? "¿" : "let x0 = 0 in",
          String.equal(damage, "mixed") || String.equal(damage, "backup")
            ? "let x1 = x0 + 1 in" : "¿",
          "x1 + 0",
        ],
        ~f=substring =>
        Alcotest.(
          check(
            bool,
            damage ++ " shows " ++ substring,
            true,
            String.is_substring(text, ~substring),
          )
        )
      );
      Work.save(loaded);
      let moved = Work.act(Move(End), loaded);
      Work.save(moved);
      HazelDB.kv_journal(() => Work.save(moved));
      DB.drain();
      Alcotest.(
        check(
          int,
          "no rewrite until an edit",
          0,
          DB.count("writes.length") + DB.entries(),
        )
      );
      let edited = Work.type_key(moved);
      Work.save(edited);
      DB.drain();
      another_tab(() =>
        same_slide("first edit after recovery", edited, Work.load())
      );
    })
  );

/* Each tab sees its own edits immediately. A fresh tab must see exactly
   the last editor whose transaction committed, even with queued edits,
   and an abort must never change it. Compare whole live slides here,
   without asking the store which items need writing. */
let with_tabs = (source, run) =>
  DB.run(() => {
    let initial =
      make_slide(
        ~settings=Language.CoreSettings.on,
        Work.name,
        Program({
          source,
          stepper: false,
          reply: Some("the same conversation"),
        }),
      );
    Work.save(initial);
    DB.drain();
    let tabs = Array.init(2, ~f=_ => another_tab(() => HazelDB.tab^));
    let current = ref(initial);
    let writing = [|None, None|];
    let queued = [|None, None|];
    let select = i => {
      HazelDB.tab := tabs[i];
      DB.hold(i);
    };
    let lines = String.split_lines(source);
    let edit = (i, n, digit) => {
      select(i);
      /* Click a number. Repeated keys may leave the click inside it. */
      let row = n mod List.length(lines);
      let col =
        List.nth_exn(lines, row)
        |> String.chop_suffix_if_exists(~suffix=" in")
        |> String.length;
      let goal: Util.Point.t = {
        row,
        col,
      };
      let next =
        Work.load()
        |> Work.act(Move(Point(goal, None)))
        |> Work.act(Insert(digit));
      Work.save(next);
      if (Option.is_some(writing[i])) {
        queued[i] = Some(next);
      } else {
        writing[i] = Some(next);
      };
    };
    let deliver = (i, ok) =>
      Option.iter(
        writing[i],
        ~f=editor => {
          select(i);
          DB.start(i);
          if (ok) {
            DB.commit();
            current := editor;
          } else {
            DB.abort();
          };
          writing[i] = queued[i];
          queued[i] = None;
          DB.hold(-1);
          another_tab(() => same_slide("last commit", current^, Work.load()));
        },
      );
    run(edit, deliver);
    for (i in 0 to 1) {
      deliver(i, true);
      deliver(i, true);
    };
    Alcotest.(
      check(
        int,
        "all delivered",
        0,
        DB.count("opens[0].length+opens[1].length"),
      )
    );
  });

let dependency_case = () =>
  with_tabs(
    EditorWork.let_chain(2),
    (edit, deliver) => {
      edit(0, 0, "7");
      edit(1, 2, "9");
      /* Drop the tail from tab 0's cache before its first save opens.
         The other tab also removes the tail from disk. */
      edit(0, 2, "8");
      deliver(1, true);
      deliver(0, true);
      deliver(0, false);
      edit(0, 1, "2");
    },
  );

let history = {
  let programs = [|EditorWork.let_chain(2), EditorWork.let_chain(3)|];
  QuickAndSlow.law(
    ~quick=5,
    ~count=140,
    "two tabs see the last commit after edits, commits and aborts",
    Test_RoundtripFuzz.edits_of(~max_edits=18, programs),
    ((start, offset, ns)) => {
      with_tabs(programs[start], (edit, deliver) => {
        List.iter(
          ns,
          ~f=n => {
            let i = n mod 2;
            switch (n / 2 mod 5) {
            | 0 => deliver(i, false)
            | 1 => deliver(i, true)
            | _ => edit(i, offset + n / 10, Int.to_string(n / 40 mod 10))
            };
          },
        )
      });
      true;
    },
  );
};

/* Whatever a tab saved or left in its journal must survive a restart,
   unless the other tab saved the same slide later. Every listed slide
   must open whole. None of these programs is empty.

   The preceding law arbitrates competing writes to the same program.
   Here each tab owns the slides it adds. Both tabs can select any slide,
   choose the same new name and work on "first" (one edits the program,
   the other the conversation). That makes every lost update observable.
   Identify a live slide by its chat, as SlideDeck.gone_chats does. */
module DeckHistory = {
  [@deriving show({ with_path: false })]
  type action =
    | Add
    | AddNamed
    | Rename
    | Delete
    | Switch
    | Edit
    | EditAndSwitch
    | EditAndHide
    | Message
    | Commit
    | Abort
    | RefuseOpen
    | Close
    | CloseCommitting
    | BlockedRestart
    | ExpectName(string)
    | Restart;
  let code = (s: Slide.t) =>
    switch (s.kind) {
    | Code({ editor, agent }) => (editor, agent)
    | Drv(_) => assert(false)
    };
  let id = s => Id.to_string(snd(code(s)).chat_system.current);
  let settings = Language.CoreSettings.on;
  let fresh = (name, n) =>
    make_slide(
      ~settings,
      name,
      Program({
        source: "let n = " ++ Int.to_string(n) ++ " in n + 0",
        stepper: false,
        reply: Some("start"),
      }),
    );
  let deck = (): SlideDeck.t => {
    let { current, names }: SlideStore.slide_meta =
      Option.value_exn(SlideStore.load_meta(Scratch));
    {
      current,
      slides: List.map(names, ~f=SlideStore.load_slide(~settings, Scratch)),
    };
  };
  let save = SlideStore.save_current(~autosave=true, Scratch);
  let run = steps =>
    DB.run(() => {
      let first = fresh("first", 0);
      let second = fresh("x", 1);
      let start: SlideDeck.t = {
        current: 0,
        slides: [first],
      };
      let both = SlideDeck.append(start, second);
      save(start);
      save(both);
      save({
        ...both,
        current: 0,
      });
      DB.drain();
      let tabs = Array.init(2, ~f=_ => another_tab(() => HazelDB.tab^));
      let owner = Hashtbl.create((module String));
      Hashtbl.set(owner, ~key=id(second), ~data=1);
      let expected = Hashtbl.create((module String));
      let keep = s => Hashtbl.set(expected, ~key=id(s), ~data=s);
      keep(first);
      keep(second);
      let pending = [|[], []|];
      let closed = [|false, false|];
      /* A page hidden before autosave stays open with its unsaved edit. */
      let unsaved = [|None, None|];
      let record = (i, f) => pending[i] = [f, ...pending[i]];
      let check = i => {
        /* The saves of a page still open come before the reader's. */
        Array.iteri(unsaved, ~f=(j, page) =>
          if (Option.is_some(page)) {
            DB.hold(j);
            while (DB.count("opens[" ++ Int.to_string(j) ++ "].length") > 0) {
              DB.start(j);
              DB.commit();
            };
          }
        );
        /* A fresh reader also recovers any page closed or hidden. */
        Array.iteri(closed, ~f=(j, closed) =>
          if (i == j || closed || Option.is_some(unsaved[j])) {
            List.iter(List.rev(pending[j]), ~f=f => f());
            pending[j] = [];
          }
        );
        DB.hold(-1);
        another_tab(() => {
          let actual = deck();
          ignore(SlideDeck.current(actual));
          let left = Hashtbl.copy(expected);
          let observe = observe(~built_in=false);
          List.iter(actual.slides, ~f=(s: Slide.t) =>
            switch (Hashtbl.find_and_remove(left, id(s))) {
            | None =>
              QCheck.Test.fail_report("empty or unexpected slide " ++ s.name)
            | Some(want) =>
              if (!Sexplib.Sexp.equal(observe(want), observe(s))) {
                QCheck.Test.fail_report(
                  "lost program or conversation on " ++ s.name,
                );
              };
              if (!String.equal(want.name, s.name)
                  && !String.is_prefix(want.name, ~prefix="Scratchpad ")) {
                QCheck.Test.fail_report("lost name " ++ want.name);
              };
            }
          );
          Hashtbl.iter(left, ~f=s =>
            QCheck.Test.fail_report("lost slide " ++ s.name)
          );
          HazelDB.tab^;
        });
      };
      let reopen = i => {
        tabs[i] = check(i);
        closed[i] = false;
        unsaved[i] = None;
      };
      let step = (n, (i, action)) => {
        if (closed[i]) {
          reopen(i);
        };
        HazelDB.tab := tabs[i];
        DB.hold(i);
        let opens = "opens[" ++ Int.to_string(i) ++ "]";
        /* In the test process the two pages share the editor's last-save
           gates. Reinstall this page's gates from its own synchronous view. */
        let stored = deck();
        let from = Option.value(unsaved[i], ~default=stored);
        switch (action) {
        | Add
        | AddNamed
        | Rename
        | Delete
        | Switch
        | Edit
        | EditAndSwitch
        | Message
        | Commit
        | Abort
        | RefuseOpen =>
          Option.iter(unsaved[i], ~f=save);
          unsaved[i] = None;
        | EditAndHide
        | Close
        | CloseCommitting
        | BlockedRestart
        | ExpectName(_)
        | Restart => ()
        };
        let current = SlideDeck.current(from);
        let next = (from.current + 1) mod List.length(from.slides);
        let write = SlideStore.save_left(Scratch, ~from);
        let mine = s =>
          Option.exists(Hashtbl.find(owner, id(s)), ~f=Int.equal(i));
        let unique = "chapter:" ++ Int.to_string(n);
        switch (action) {
        | Add
        | AddNamed =>
          let name =
            Poly.equal(action, AddNamed)
              ? unique
              : SlideActions.add_new_slide(
                  ~kind=NewCode,
                  ~settings,
                  ~is_documentation=false,
                  from,
                )
                |> SlideDeck.current
                |> (s => s.name);
          let s = fresh(name, n + 2);
          Hashtbl.set(owner, ~key=id(s), ~data=i);
          record(i, () => keep(s));
          write(SlideDeck.append(from, s));
        | Rename
        | Delete =>
          Option.iter(
            List.findi(from.slides, ~f=(_, s) => mine(s)), ~f=((index, s)) =>
            if (Poly.equal(action, Delete)) {
              record(i, () => Hashtbl.remove(expected, id(s)));
              write({
                current: 0,
                slides: List.filteri(from.slides, ~f=(j, _) => j != index),
              });
            } else {
              let renamed = {
                ...s,
                name: unique,
              };
              record(i, () => keep(renamed));
              write(
                SlideDeck.replace_current(
                  {
                    ...from,
                    current: index,
                  },
                  renamed,
                ),
              );
            }
          )
        | Switch =>
          write({
            ...from,
            current: next,
          })
        | Edit
        | EditAndSwitch
        | EditAndHide
        | Message =>
          let chat = Poly.equal(action, Message);
          if (mine(current) || String.equal(current.name, "first") && i == 0) {
            let (editor, agent) = code(current);
            let s =
              if (chat) {
                let agent =
                  Agent.Utils.append_message(
                    ~chat_id=agent.chat_system.current,
                    Message.Utils.mk_agent_message(unique, None),
                    agent,
                  );
                Slide.mk_code(~name=current.name, ~editor, ~agent, ());
              } else {
                {
                  ...Work.type_key(Work.act(Move(End), current)),
                  name: current.name,
                };
              };
            record(
              i,
              () => {
                let (editor, agent) =
                  code(Hashtbl.find_exn(expected, id(s)));
                let (e, a) = code(s);
                keep(
                  Slide.mk_code(
                    ~name=s.name,
                    ~editor=chat ? editor : e,
                    ~agent=chat ? a : agent,
                    (),
                  ),
                );
              },
            );
            let changed = SlideDeck.replace_current(from, s);
            if (Poly.equal(action, EditAndHide)) {
              HazelDB.kv_journal(() => save(changed));
              unsaved[i] = Some(changed);
            } else if (Poly.equal(action, EditAndSwitch)
                       && next != from.current) {
              write({
                ...changed,
                current: next,
              });
            } else {
              save(changed);
            };
          };
        | Commit
        | Abort
        | RefuseOpen =>
          HazelDB.kv_batch(() => ());
          while (DB.count(opens ++ ".length") > 0) {
            if (Poly.equal(action, RefuseOpen)) {
              DB.js(opens ++ ".shift()(false)");
            } else {
              DB.start(i);
              Poly.equal(action, Commit) ? DB.commit() : DB.abort();
            };
          };
          if (Poly.equal(action, Commit)) {
            ignore(check(i));
          };
        | ExpectName(name) =>
          let resolved = SlideStore.sync_names(Scratch, from);
          Alcotest.(
            check(
              string,
              "assigned name",
              name,
              SlideDeck.current(resolved).name,
            )
          );
        | Close
        | CloseCommitting
        | Restart
        | BlockedRestart =>
          HazelDB.kv_journal(() => save(from));
          if (Poly.equal(action, CloseCommitting)) {
            if (DB.count(opens ++ ".length") > 0) {
              DB.start(i);
              DB.commit();
            };
            /* A final editor callback can leave the same slide on screen
               after pagehide. There is nothing to write in save_left. */
            write(from);
          };
          DB.js(opens ++ ".length=0");
          closed[i] = true;
          if (Poly.equal(action, Restart)) {
            reopen(i);
          } else if (Poly.equal(action, BlockedRestart)) {
            let entries = DB.entries();
            HazelDB.tab := HazelDB.new_tab();
            DB.load();
            DB.js(opens ++ ".shift()(false)");
            Alcotest.(
              check(
                int,
                "failed start kept the journal",
                entries,
                DB.entries(),
              )
            );
          };
        };
      };
      List.iteri(steps, ~f=step);
      Array.iteri(closed, ~f=(i, hidden) =>
        if (!hidden) {
          step(0, (i, Close));
        }
      );
      ignore(check(0));
    });
  /* Each trace ends with both tabs closed and a fresh start. */
  let examples = {
    let test = (name, steps) =>
      Alcotest.test_case(name, `Quick, () => run(steps));
    [
      test(
        "add on one page, rename on the other, close both",
        [(1, Rename), (0, AddNamed)],
      ),
      test(
        "add a slide while another tab adds and closes",
        [(1, AddNamed), (1, Commit), (0, AddNamed)],
      ),
      test(
        "an edit and a switch survive another tab's addition",
        [(1, AddNamed), (1, Commit), (0, EditAndSwitch)],
      ),
      test(
        "switching to a deleted slide does not restore its name",
        [(1, Delete), (1, Commit), (0, Switch), (0, Commit)],
      ),
      test(
        "closing on a deleted slide leaves it deleted",
        [(1, Delete), (1, Commit), (0, Switch)],
      ),
      test(
        "both additions get a name and later edits keep it",
        [
          (0, Add),
          (1, Add),
          (0, Commit),
          (1, Commit),
          (1, ExpectName("Scratchpad 2")),
          (1, Edit),
          (1, Commit),
        ],
      ),
      test(
        "both additions survive when both pages close",
        [(0, Add), (1, Add)],
      ),
      test(
        "editing the only remaining slide after both tabs restart",
        [(1, Delete), (1, Restart), (0, Restart), (0, EditAndSwitch)],
      ),
      test(
        "a refused restart keeps an addition across the other tab's save",
        [
          (0, Add),
          (0, BlockedRestart),
          (1, Add),
          (1, Commit),
          (0, Edit),
        ],
      ),
      test(
        "renaming and editing around an addition drops the old name",
        [
          (1, Rename),
          (1, AddNamed),
          (1, Switch),
          (1, Switch),
          (1, Edit),
        ],
      ),
      test(
        "an addition commits after journaling its first edit",
        [
          (0, Add),
          (0, Edit),
          (1, Add),
          (0, CloseCommitting),
          (1, Restart),
        ],
      ),
      test(
        "two edits on a page hidden while another tab opens",
        [(0, EditAndHide), (1, Commit), (0, EditAndHide)],
      ),
      test(
        "a refused open leaves a recoverable save",
        [(0, Edit), (0, RefuseOpen), (0, Restart)],
      ),
    ];
  };
  let law = {
    let actions = [|
      Add,
      AddNamed,
      Delete,
      Switch,
      Edit,
      EditAndSwitch,
      EditAndHide,
      Message,
      Rename,
      Commit,
      Abort,
      RefuseOpen,
      Restart,
      Close,
      CloseCommitting,
      BlockedRestart,
    |];
    let decode = n => (n mod 2, actions[n / 2 mod Array.length(actions)]);
    QuickAndSlow.law(
      ~quick=4,
      ~count=160,
      "two tabs keep whole decks through changes, failures and restarts",
      Test_RoundtripFuzz.edits_of(~max_edits=18, [|"first"|])
      |> QCheck.map(((_, _, ns)) => List.map(ns, ~f=decode))
      |> QCheck.set_shrink(steps => QCheck.Shrink.list(steps))
      |> QCheck.set_print(
           QCheck.Print.list(QCheck.Print.pair(Int.to_string, show_action)),
         ),
      steps => {
        run(steps);
        true;
      },
    );
  };
};

let deletion = () =>
  DB.run(() => {
    Work.save(Work.make(3, 2));
    DB.drain();
    SlideStore.save_meta(
      Scratch,
      {
        current: 0,
        names: ["new"],
      },
    );
    DB.drain();
    /* Check the committed keys before a restart could clean up. */
    Alcotest.(check(int, "only the slide list", 1, DB.count("disk.size")));
  });

let replaced = () =>
  DB.run(() => {
    let initial = Work.make(3, 2);
    Work.save(initial);
    DB.drain();
    HazelDB.kv_save(SlideStore.slide_key(Scratch, Work.name), "replaced");
    DB.drain();
    Work.save(initial);
    DB.drain();
    another_tab(() =>
      same_slide("gate belongs to a stored value", initial, Work.load())
    );
  });

let caret = () =>
  DB.run(() => {
    let z = Test_Editing.parse_zipper("12¦34");
    let agent = Agent.Utils.init();
    let slide = z => {
      let editor = CellEditor.Model.mk(Editor.Model.mk(z, ~root=Exp));
      Slide.mk_code(~name=Work.name, ~editor, ~agent, ());
    };
    Work.save(slide(z));
    DB.drain();
    let moved =
      slide({
        ...z,
        caret: Inner(0),
      });
    Work.save(moved);
    DB.drain();
    another_tab(() =>
      same_slide("only the offset changed", moved, Work.load())
    );
  });

let collect = () =>
  DB.run(() => {
    let initial = Work.make(3, 0);
    Work.save(initial);
    let doc = {
      ...initial,
      name: "A:agent",
    };
    SlideStore.save_current(
      ~autosave=false,
      Documentation,
      {
        current: 0,
        slides: [doc],
      },
    );
    DB.drain();
    let count = () =>
      DB.count("[...disk.keys()].filter(k=>k.startsWith('item:')).length");
    let size = count();
    another_tab(() => {
      Work.save(Work.type_key(Work.load()));
      DB.drain();
    });
    let final = Work.type_key(Work.act(Move(End), Work.load()));
    Work.save(final);
    DB.drain();
    /* Rule 2 writes the whole slide on conflict, leaving the other tab's
       replacement until startup GC. */
    Alcotest.(check(int, "one superseded definition", size + 1, count()));
    let read = DB.load;
    DB.reset_count();
    read();
    Alcotest.(
      check(int, "one read and cleanup transaction", 1, DB.pending())
    );
    DB.abort();
    Alcotest.(check(int, "no independent removal", size + 1, count()));
    read();
    DB.commit();
    Alcotest.(check(int, "live items only", size, count()));
    same_slide("current program", final, Work.load());
    same_slide(
      "other mode",
      doc,
      SlideStore.load_slide(
        ~settings=Language.CoreSettings.on,
        Documentation,
        doc.name,
      ),
    );
    let edited = Work.type_key(Work.load());
    HazelDB.kv_journal(() => Work.save(edited));
    DB.reset_count();
    read();
    DB.commit();
    same_slide("replay before collection", edited, Work.load());
    Alcotest.(
      check(
        int,
        "no duplicate removal on replay",
        3,
        DB.count("writes.length"),
      )
    );
  });

/* Both saves touch the list, but only one touches the slide that
   another tab then edits. The other addition must still replay. */
let independent_lists = edit_before_add =>
  DB.run(() => {
    let first = Work.make(3, 2);
    Work.save(first);
    DB.drain();
    let other = another_tab(() => HazelDB.tab^);
    let second = {
      ...Work.make(2, 1),
      name: "new",
    };
    let both: SlideDeck.t = {
      current: 1,
      slides: [first, second],
    };
    DB.hold(0);
    let save = SlideStore.save_current(~autosave=true, Scratch);
    let mine = Work.type_key(first);
    let here: SlideDeck.t = {
      current: 0,
      slides: [mine, second],
    };
    if (edit_before_add) {
      let from: SlideDeck.t = {
        current: 0,
        slides: [mine],
      };
      let added = SlideDeck.append(from, second);
      SlideStore.save_left(Scratch, ~from, added);
      HazelDB.kv_journal(() => save(added));
    } else {
      save(both);
      save(here);
      HazelDB.kv_journal(() => save(here));
    };
    DB.hold(-1);
    let winner =
      Ref.set_temporarily(
        HazelDB.tab,
        other,
        ~f=() => {
          let s = Work.act(Insert("7"), Work.load());
          Work.save(s);
          DB.drain();
          s;
        },
      );
    another_tab(() => {
      same_slide("newer program", winner, Work.load());
      let names = Option.value_exn(SlideStore.load_meta(Scratch)).names;
      let recovered_name = Work.name ++ " 1";
      Alcotest.(
        check(
          bool,
          "addition and recovered conflict both survived",
          List.equal(
            String.equal,
            List.sort(names, ~compare=String.compare),
            List.sort(
              [Work.name, second.name, recovered_name],
              ~compare=String.compare,
            ),
          ),
          true,
        )
      );
      same_slide(
        "recovered conflicting edit",
        {
          ...mine,
          name: recovered_name,
        },
        SlideStore.load_slide(
          ~settings=Language.CoreSettings.on,
          Scratch,
          recovered_name,
        ),
      );
      same_slide(
        "added program",
        second,
        SlideStore.load_slide(
          ~settings=Language.CoreSettings.on,
          Scratch,
          second.name,
        ),
      );
    });
  });

let damaged_result = () =>
  DB.run(() => {
    let initial = Work.make(3, 2);
    let stepped =
      switch (initial.kind) {
      | Code({ editor, agent }) =>
        Slide.mk_code(
          ~name=initial.name,
          ~editor={
            ...editor,
            result: {
              ...editor.result,
              display: Stepper(StepperView.Model.init),
            },
          },
          ~agent,
          (),
        )
      | Drv(_) => assert(false)
      };
    Work.save(stepped);
    DB.drain();
    let key = SlideStore.slide_key(Scratch, initial.name);
    let raw = Option.value_exn(HazelDB.kv_get(key));
    let bad =
      String.substr_replace_first(
        raw,
        ~pattern="(stepper",
        ~with_="(unknown_stepper",
      );
    Alcotest.(
      check(bool, "damaged the result", false, String.equal(raw, bad))
    );
    HazelDB.kv_save(key, bad);
    DB.drain();
    DB.crash();
    DB.drain();
    same_slide("only the result was reset", initial, Work.load());
  });

let damaged_record = () =>
  DB.run(() => {
    Work.save(Work.make(3, 2));
    DB.drain();
    let key = SlideStore.slide_key(Scratch, Work.name);
    let items = HazelDB.kv_keys() |> List.filter(~f=ItemPersist.is_key);
    let bad = "unreadable-slide-record";
    HazelDB.kv_save(key, bad);
    DB.drain();
    DB.reset_count();
    DB.crash();
    DB.drain();
    let blank = Work.load();
    Work.save(blank);
    let moved = Work.act(Move(End), blank);
    Work.save(moved);
    HazelDB.kv_journal(() => Work.save(moved));
    DB.drain();
    Alcotest.(
      check(
        int,
        "no sweep or empty save",
        0,
        DB.count("writes.length") + DB.entries(),
      )
    );
    Alcotest.(
      check(
        option(string),
        "original record",
        Some(bad),
        HazelDB.kv_get(key),
      )
    );
    let edited = Work.type_key(moved);
    Work.save(edited);
    DB.drain();
    DB.crash();
    DB.drain();
    same_slide("first edit after a damaged record", edited, Work.load());
    let archived =
      List.exists(HazelDB.kv_keys(), ~f=k =>
        !String.equal(k, key)
        && Option.exists(
             HazelDB.kv_get(k),
             ~f=String.is_substring(~substring=bad),
           )
      );
    Alcotest.(
      check(bool, "kept the damaged record elsewhere", true, archived)
    );
    List.iter(items, ~f=k =>
      Alcotest.(
        check(
          bool,
          "retained a possible dependency",
          true,
          Option.is_some(HazelDB.kv_get(k)),
        )
      )
    );
  });

let with_slides = test =>
  DB.run(() => {
    let named = name => {
      ...Work.make(2, 1),
      name,
    };
    let a = named("a");
    let b = named("b");
    let c = named("c");
    let save = (current, slides) =>
      SlideStore.save_current(
        ~autosave=true,
        Scratch,
        {
          current,
          slides,
        },
      );
    save(0, [a]);
    DB.drain();
    test(save, a, b, c);
  });

/* One tab's order must survive both replacing the list and editing
   an addition while another slide is being saved behind it. */
let closing_order = replace =>
  with_slides((save, a, b, c) => {
    save(1, [a, b]);
    save(2, [a, b, c]);
    let final =
      if (replace) {
        DB.drain();
        [c, a, b];
      } else {
        [
          a,
          {
            ...Work.type_key(b),
            name: b.name,
          },
          c,
        ];
      };
    HazelDB.kv_journal(() => save(1, final));
    DB.crash();
    DB.drain();
    let actual = Option.value_exn(SlideStore.load_meta(Scratch));
    Alcotest.(
      check(
        list(string),
        "slide order",
        List.map(final, ~f=(s: Slide.t) => s.name),
        actual.names,
      )
    );
    Alcotest.(check(int, "selection", 1, actual.current));
  });

/* The two saves of b can be combined across the save of c. If c
   alone is refused, the combined list must not publish its name. */
let refused_between_edits = () =>
  with_slides((save, a, b, c) => {
    save(1, [a, b]);
    save(2, [a, b, c]);
    let edited = {
      ...Work.type_key(b),
      name: b.name,
    };
    save(1, [a, edited, c]);
    let key = SlideStore.slide_key(Scratch, c.name);
    DB.abort();
    while (DB.pending() > 0) {
      if (DB.count("+transactions[0].values.has('" ++ key ++ "')") == 1) {
        DB.abort();
      } else {
        DB.commit();
      };
    };
    another_tab(() => {
      let deck = DeckHistory.deck();
      Alcotest.(
        check(
          list(string),
          "only committed slides",
          ["a", "b"],
          SlideDeck.names(deck),
        )
      );
      same_slide("the later edit", edited, SlideDeck.current(deck));
    });
    HazelDB.kv_journal(() => ());
    DB.crash();
    DB.drain();
    let deck = DeckHistory.deck();
    Alcotest.(
      check(
        list(string),
        "the remaining addition",
        ["a", "b", "c"],
        SlideDeck.names(deck),
      )
    );
    same_slide("the refused slide", c, List.last_exn(deck.slides));
  });

let crossed_deletions = () =>
  with_slides((save, a, b, _) => {
    save(1, [a, b]);
    DB.drain();
    let keep = name => {
      let remaining =
        SlideStore.load_slide(~settings=DeckHistory.settings, Scratch, name);
      save(0, [remaining]);
      DB.drain();
    };
    another_tab(() => keep(b.name));
    keep(a.name);
    another_tab(() => {
      let deck =
        SlideStore.load_all(
          Scratch,
          ~settings=DeckHistory.settings,
          ~default_names=["Scratchpad 1"],
          ~default_current=0,
        );
      Alcotest.(
        check(
          list(string),
          "no survivors, open the default deck",
          ["Scratchpad 1"],
          SlideDeck.names(deck),
        )
      );
    });
  });

let initial_placeholders = () =>
  DB.run(() => {
    let first = Work.make(2, 0);
    let builtin = Slide.dormant_code("Unopened");
    let added = {
      ...Work.make(2, 1),
      name: "Added",
    };
    let save = (current, slides) =>
      SlideStore.save_current(
        ~autosave=true,
        Documentation,
        {
          current,
          slides,
        },
      );
    save(0, [first, builtin]);
    save(2, [first, builtin, added]);
    HazelDB.kv_journal(() =>
      save(0, [Work.type_key(first), builtin, added])
    );
    DB.crash();
    DB.drain();
    let deck = Option.value_exn(SlideStore.load_meta(Documentation));
    Alcotest.(
      check(
        list(string),
        "unopened built-in retained",
        [first.name, builtin.name, added.name],
        deck.names,
      )
    );
  });

/* Adopting a disk name from another tab's commit must respect the same
   storage-key uniqueness rule as parse_index (e.g. "Scratchpad 3" vs
   "Scratchpad 3:agent"). */
let sync_names_key_collision = () =>
  DB.run(() => {
    let named = name => {
      ...Work.make(2, 1),
      name,
    };
    let s1 = named("Scratchpad 1");
    let other = named("Other");
    let save = (current, slides) =>
      SlideStore.save_current(
        ~autosave=true,
        Scratch,
        {
          current,
          slides,
        },
      );
    save(0, [s1, other]);
    DB.drain();
    /* Tab 0 adds and commits "Scratchpad 2". */
    another_tab(() => {
      let deck0 = DeckHistory.deck();
      let s2 = named("Scratchpad 2");
      SlideStore.save_left(
        Scratch,
        ~from=deck0,
        SlideDeck.append(deck0, s2),
      );
      DB.drain();
    });
    /* Tab 1 (still on ["Scratchpad 1", "Other"]) adds and commits
       "Scratchpad 2", so disk assigns its id "Scratchpad 3" while local
       cache still calls it "Scratchpad 2". */
    let mine = named("Scratchpad 2");
    let base: SlideDeck.t = {
      current: 0,
      slides: [s1, other],
    };
    let added = SlideDeck.append(base, mine);
    SlideStore.save_left(Scratch, ~from=base, added);
    DB.drain();
    /* Before sync_names runs, Tab 1 renames "Other" to "Scratchpad 3:agent"
       (locally valid because Tab 1 has not adopted "Scratchpad 3" yet). */
    let renamed_other = {
      ...other,
      name: "Scratchpad 3:agent",
    };
    let renamed: SlideDeck.t = {
      current: 1,
      slides: [s1, renamed_other, mine],
    };
    SlideStore.save_left(Scratch, ~from=added, renamed);
    let synced = SlideStore.sync_names(Scratch, renamed);
    Alcotest.(
      check(
        list(string),
        "keeps local names when adopting would collide on :agent key",
        ["Scratchpad 1", "Scratchpad 3:agent", "Scratchpad 2"],
        SlideDeck.names(synced),
      )
    );
    let meta =
      switch (SlideStore.load_meta(Scratch)) {
      | Some(meta) => meta
      | None => Alcotest.fail("sync_names wrote an unreadable index")
      };
    Alcotest.(
      check(
        list(string),
        "stored index remains readable",
        ["Scratchpad 1", "Scratchpad 3:agent", "Scratchpad 2"],
        meta.names,
      )
    );
    DB.drain();
    another_tab(() => {
      let reloaded = DeckHistory.deck();
      Alcotest.(
        check(
          int,
          "reloaded deck keeps all slides",
          4,
          List.length(reloaded.slides),
        )
      );
    });
  });

let append_chat = (msg, s: Slide.t): Slide.t =>
  switch (s.kind) {
  | Code({ editor, agent }) =>
    let agent =
      Agent.Utils.append_message(
        ~chat_id=agent.chat_system.current,
        Message.Utils.mk_agent_message(msg, None),
        agent,
      );
    Slide.mk_code(~name=s.name, ~editor, ~agent, ());
  | Drv(_) => assert(false)
  };

let with_program = (from: Slide.t, into: Slide.t): Slide.t =>
  switch (from.kind, into.kind) {
  | (Code({ editor, _ }), Code({ agent, _ })) =>
    Slide.mk_code(~name=into.name, ~editor, ~agent, ())
  | (Drv(_), Code(_) | Drv(_))
  | (Code(_), Drv(_)) => assert(false)
  };

/* F12-A: A chat commit on the same slide clears t.recovered via guard, so a
   second quick program edit before autosave is discarded at startup. */
let f12_hide_recover_chat_commit_close = () =>
  DB.run(() => {
    let p0 = DeckHistory.fresh("first", 0);
    let save = s =>
      SlideStore.save_current(
        ~autosave=true,
        Scratch,
        {
          current: 0,
          slides: [s],
        },
      );
    save(p0);
    DB.drain();
    let p1 = {
      ...Work.type_key(Work.act(Move(End), p0)),
      name: p0.name,
    };
    HazelDB.kv_journal(() => save(p1));
    /* Tab B opens and recovers p1 while Tab A stays open. */
    another_tab(() =>
      same_slide(
        "first recovery",
        p1,
        SlideStore.load_slide(
          ~settings=DeckHistory.settings,
          Scratch,
          p0.name,
        ),
      )
    );
    /* Tab A resumes (its own browser process still holds p0's save gate),
       commits a chat update, then types another digit and closes before
       autosave. */
    ignore(
      SlideStore.load_slide(~settings=DeckHistory.settings, Scratch, p0.name),
    );
    let c1 = append_chat("reply", p0);
    save(c1);
    DB.drain();
    let p2 =
      with_program(
        {
          ...Work.type_key(Work.act(Move(End), p1)),
          name: p0.name,
        },
        c1,
      );
    HazelDB.kv_journal(() => save(p2));
    DB.crash();
    DB.drain();
    same_slide(
      "second quick edit after chat commit survives close",
      p2,
      SlideStore.load_slide(~settings=DeckHistory.settings, Scratch, p0.name),
    );
  });

/* F12-B: After another tab recovers a hidden tab's edit, undoing back to the
   pre-hide program and autosaving must still overwrite the recovered edit. */
let f12_hide_recover_undo_autosave = () =>
  DB.run(() => {
    let p0 = DeckHistory.fresh("first", 0);
    let save = s =>
      SlideStore.save_current(
        ~autosave=true,
        Scratch,
        {
          current: 0,
          slides: [s],
        },
      );
    save(p0);
    DB.drain();
    let p1 = {
      ...Work.type_key(Work.act(Move(End), p0)),
      name: p0.name,
    };
    HazelDB.kv_journal(() => save(p1));
    /* Tab B opens and recovers p1 (deleting p0's replaced item on disk). */
    another_tab(() => ());
    /* Re-seed Tab A's save gate as in its own browser process, then undo to
       p0 and autosave. */
    ignore(
      SlideStore.load_slide(~settings=DeckHistory.settings, Scratch, p0.name),
    );
    save(p0);
    DB.drain();
    another_tab(() =>
      same_slide(
        "undo after hide and recovery persists on autosave",
        p0,
        SlideStore.load_slide(
          ~settings=DeckHistory.settings,
          Scratch,
          p0.name,
        ),
      )
    );
  });

/* F12-C: An older in-flight save queued before hide must never overwrite the
   same tab's newer edit that another tab already recovered from the journal. */
let f12_older_queued_save_after_recovered_journal = () =>
  DB.run(() => {
    let p0 = DeckHistory.fresh("first", 0);
    let save = s =>
      SlideStore.save_current(
        ~autosave=true,
        Scratch,
        {
          current: 0,
          slides: [s],
        },
      );
    save(p0);
    DB.drain();
    DB.hold(0);
    let p1 = {
      ...Work.type_key(Work.act(Move(End), p0)),
      name: p0.name,
    };
    save(p1);
    let p2 = {
      ...Work.type_key(Work.act(Move(End), p1)),
      name: p0.name,
    };
    HazelDB.kv_journal(() => save(p2));
    /* Tab B opens and recovers p2 while Tab A's save of p1 is still held. */
    DB.hold(-1);
    another_tab(() =>
      same_slide(
        "recovered p2",
        p2,
        SlideStore.load_slide(
          ~settings=DeckHistory.settings,
          Scratch,
          p0.name,
        ),
      )
    );
    /* Tab A's earlier save of p1 now runs and completes. */
    DB.hold(0);
    while (DB.count("opens[0].length") > 0) {
      DB.start(0);
      DB.commit();
    };
    DB.hold(-1);
    another_tab(() =>
      same_slide(
        "older queued save did not regress recovered p2",
        p2,
        SlideStore.load_slide(
          ~settings=DeckHistory.settings,
          Scratch,
          p0.name,
        ),
      )
    );
  });

/* F12-D (ABA): If Tab B recovers Tab A's edit and reverts to the initial value
   (identical bytes, e.g. a conversation or setting), Tab A's next close journal
   must recognize Tab B's newer write and not silently overwrite it. */
let f12_aba_journal_does_not_overwrite_other_tab_revert = () =>
  DB.run(() => {
    let p0 = DeckHistory.fresh("first", 0);
    let save = s =>
      SlideStore.save_current(
        ~autosave=true,
        Scratch,
        {
          current: 0,
          slides: [s],
        },
      );
    save(p0);
    DB.drain();
    let c1 = append_chat("draft", p0);
    HazelDB.kv_journal(() => save(c1));
    /* Tab B opens (recovering c1), reverts chat back to p0 and commits. */
    another_tab(() => {
      save(p0);
      DB.drain();
    });
    /* Tab A resumes, appends a different chat message, and closes. */
    let c2 = append_chat("stale-after-revert", p0);
    HazelDB.kv_journal(() => save(c2));
    DB.crash();
    DB.drain();
    same_slide(
      "stale journal did not overwrite Tab B's revert (ABA)",
      p0,
      SlideStore.load_slide(~settings=DeckHistory.settings, Scratch, p0.name),
    );
  });

/* A store written before stamps existed (no stamp headers on any key) must
   open with every slide and setting intact; an edit of one is saved with a
   stamp and read back; a second tab opened before that save cannot undo it. */
let unstamped_store_preserved_and_protected = () =>
  DB.run(() => {
    let s1 = DeckHistory.fresh("first", 0);
    let s2 = DeckHistory.fresh("second", 1);
    let save_deck = (current, slides) =>
      SlideStore.save_current(
        ~autosave=true,
        Scratch,
        {
          current,
          slides,
        },
      );
    save_deck(0, [s1, s2]);
    save_deck(1, [s1, s2]);
    HazelDB.kv_save("setting", "saved-value");
    HazelDB.kv_save("plain", "left:1\000right");
    DB.drain();
    /* Strip every stamp header from disk to reproduce a pre-stamp store. */
    DB.js(
      {|
      for (const [k, v] of [...disk.entries()]) {
        const i = v.startsWith('\0') ? v.indexOf('\0', 1) : v.indexOf('\0');
        if (i >= 0) disk.set(k, v.slice(i + 1));
      }
      |},
    );
    /* Tab A opens the unstamped store: every slide and setting is present. */
    DB.crash();
    DB.drain();
    let meta =
      switch (SlideStore.load_meta(Scratch)) {
      | Some(m) => m
      | None => Alcotest.fail("unstamped slide index was dropped")
      };
    Alcotest.(
      check(
        list(string),
        "all slides opened",
        ["first", "second"],
        meta.names,
      )
    );
    same_slide(
      "first slide opened",
      s1,
      SlideStore.load_slide(~settings=DeckHistory.settings, Scratch, "first"),
    );
    same_slide(
      "second slide opened",
      s2,
      SlideStore.load_slide(
        ~settings=DeckHistory.settings,
        Scratch,
        "second",
      ),
    );
    Alcotest.(
      check(
        option(string),
        "setting opened",
        Some("saved-value"),
        HazelDB.kv_get("setting"),
      )
    );
    Alcotest.(
      check(
        option(string),
        "unstamped value containing NUL opened intact",
        Some("left:1\000right"),
        HazelDB.kv_get("plain"),
      )
    );
    /* Tab B opens before Tab A edits and saves. */
    let tab_b = another_tab(() => HazelDB.tab^);
    /* Tab A edits the first slide and the setting, then saves. */
    let s1_edited = {
      ...Work.type_key(Work.act(Move(End), s1)),
      name: s1.name,
    };
    save_deck(0, [s1_edited, s2]);
    HazelDB.kv_save("setting", "updated");
    DB.drain();
    another_tab(() => {
      same_slide(
        "edited slide read back",
        s1_edited,
        SlideStore.load_slide(
          ~settings=DeckHistory.settings,
          Scratch,
          "first",
        ),
      );
      same_slide(
        "untouched slide still intact",
        s2,
        SlideStore.load_slide(
          ~settings=DeckHistory.settings,
          Scratch,
          "second",
        ),
      );
      Alcotest.(
        check(
          option(string),
          "updated setting read back",
          Some("updated"),
          HazelDB.kv_get("setting"),
        )
      );
    });
    /* Tab B (opened before Tab A's save) edits and closes via journal;
       reopening must not undo Tab A's save. */
    let s1_stale = {
      ...Work.act(Insert("9"), Work.act(Move(End), s1)),
      name: s1.name,
    };
    Ref.set_temporarily(
      HazelDB.tab,
      tab_b,
      ~f=() => {
        ignore(
          SlideStore.load_slide(
            ~settings=DeckHistory.settings,
            Scratch,
            "first",
          ),
        );
        HazelDB.kv_journal(() => {
          save_deck(0, [s1_stale, s2]);
          HazelDB.kv_save("setting", "stale");
        });
      },
    );
    DB.crash();
    DB.drain();
    same_slide(
      "second tab opened before save did not undo edited slide",
      s1_edited,
      SlideStore.load_slide(~settings=DeckHistory.settings, Scratch, "first"),
    );
    same_slide(
      "untouched slide survived stale tab close",
      s2,
      SlideStore.load_slide(
        ~settings=DeckHistory.settings,
        Scratch,
        "second",
      ),
    );
    Alcotest.(
      check(
        option(string),
        "second tab opened before save did not undo setting",
        Some("updated"),
        HazelDB.kv_get("setting"),
      )
    );
  });

/* Rule 3: two tabs edit the same slide; the closed tab's version is recovered
   as a slide of its own with fresh cloned item keys so editing or deleting the
   original never damages the recovered slide. */
let rule3_conflict_recovers_as_new_slide = () =>
  DB.run(() => {
    let base = Work.make(3, 1);
    Work.save(base);
    DB.drain();
    let tab_b = another_tab(() => HazelDB.tab^);
    /* Tab A edits line 1 and closes before committing. */
    let edit_a = Work.type_key(Work.load());
    DB.hold(0);
    Work.save(edit_a);
    HazelDB.kv_journal(() => Work.save(edit_a));
    DB.js("opens[0].length=0");
    DB.hold(-1);
    /* Tab B edits end of the same slide and commits. */
    let edit_b =
      Ref.set_temporarily(
        HazelDB.tab,
        tab_b,
        ~f=() => {
          let s = Work.type_key(Work.act(Move(End), Work.load()));
          Work.save(s);
          DB.drain();
          s;
        },
      );
    /* A fresh tab recovers Tab A's edit as "<name> 1" without overwriting Tab B. */
    another_tab(() => {
      let names = Option.value_exn(SlideStore.load_meta(Scratch)).names;
      let rec_name = Work.name ++ " 1";
      Alcotest.(
        check(
          list(string),
          "both original and recovered slide exist",
          [Work.name, rec_name],
          names,
        )
      );
      same_slide("original kept Tab B", edit_b, Work.load());
      same_slide(
        "recovered kept Tab A",
        {
          ...edit_a,
          name: rec_name,
        },
        SlideStore.load_slide(
          ~settings=DeckHistory.settings,
          Scratch,
          rec_name,
        ),
      );
      /* Deleting the original slide leaves the recovered slide's cloned items intact. */
      SlideStore.save_meta(
        Scratch,
        {
          current: 0,
          names: [rec_name],
        },
      );
      DB.drain();
    });
    another_tab(() =>
      same_slide(
        "recovered slide survived deletion of original",
        {
          ...edit_a,
          name: Work.name ++ " 1",
        },
        SlideStore.load_slide(
          ~settings=DeckHistory.settings,
          Scratch,
          Work.name ++ " 1",
        ),
      )
    );
  });

/* Rule 3: two tabs reading the same conflicting journal entry simultaneously
   create only one recovered slide. */
let rule3_duplicate_read_creates_one_slide = () =>
  DB.run(() => {
    let base = Work.make(2, 1);
    Work.save(base);
    DB.drain();
    let tab_b = another_tab(() => HazelDB.tab^);
    let edit_a = Work.type_key(Work.load());
    HazelDB.kv_journal(() => Work.save(edit_a));
    Ref.set_temporarily(
      HazelDB.tab,
      tab_b,
      ~f=() => {
        let s = Work.act(Insert("9"), Work.load());
        Work.save(s);
        DB.drain();
      },
    );
    /* Both Tab C and Tab D start loading while the journal entry is present. */
    HazelDB.tab := HazelDB.new_tab();
    DB.load();
    HazelDB.tab := HazelDB.new_tab();
    DB.load();
    DB.drain();
    another_tab(() => {
      let names = Option.value_exn(SlideStore.load_meta(Scratch)).names;
      Alcotest.(
        check(
          list(string),
          "only one recovered slide created",
          [Work.name, Work.name ++ " 1"],
          names,
        )
      );
    });
  });

/* F18: after a recovered edit is autosaved and committed, a clean hide writes
   zero journal entries. */
let f18_clean_hide_after_recovery_writes_nothing = () =>
  DB.run(() => {
    let base = Work.make(2, 1);
    Work.save(base);
    DB.drain();
    let edited = Work.type_key(Work.load());
    HazelDB.kv_journal(() => Work.save(edited));
    another_tab(() => {
      let s = Work.load();
      same_slide("recovered", edited, s);
      Work.save(s);
      DB.drain();
      HazelDB.kv_journal(() => Work.save(s));
      Alcotest.(
        check(int, "clean hide writes no journal entries", 0, DB.entries())
      );
    });
  });

/* F19: an aborted earlier slide switch retried after a newer switch commits
   does not regress the selected slide. */
let f19_retried_switch_does_not_regress = () =>
  DB.run(() => {
    let a = DeckHistory.fresh("a", 0);
    let b = DeckHistory.fresh("b", 1);
    let c = DeckHistory.fresh("c", 2);
    let save_idx = current =>
      SlideStore.save_current(
        ~autosave=true,
        Scratch,
        {
          current,
          slides: [a, b, c],
        },
      );
    save_idx(0);
    save_idx(1);
    save_idx(2);
    save_idx(0);
    DB.drain();
    let tab0 = another_tab(() => HazelDB.tab^);
    HazelDB.tab := tab0;
    DB.hold(0);
    /* Switch 0 -> 1, start open, then hide on 1 -> 2 so 2 recovers on disk. */
    SlideStore.save_meta(
      Scratch,
      {
        current: 1,
        names: ["a", "b", "c"],
      },
    );
    HazelDB.kv_journal(() =>
      SlideStore.save_meta(
        Scratch,
        {
          current: 2,
          names: ["a", "b", "c"],
        },
      )
    );
    DB.hold(-1);
    another_tab(() =>
      Alcotest.(
        check(
          int,
          "journal selected 2",
          2,
          Option.value_exn(SlideStore.load_meta(Scratch)).current,
        )
      )
    );
    /* Now Tab 0's earlier queued switch 0 -> 1 commits. */
    HazelDB.tab := tab0;
    DB.hold(0);
    while (DB.count("opens[0].length") > 0) {
      DB.start(0);
      DB.commit();
    };
    DB.hold(-1);
    another_tab(() =>
      Alcotest.(
        check(
          int,
          "selection stayed at 2",
          2,
          Option.value_exn(SlideStore.load_meta(Scratch)).current,
        )
      )
    );
  });

/* Two or three tabs performing random edit, save, hide, close in the middle of
   a save, refused save, open, undo and switch-slide sequences on one store.
   Precomputed real Hazel slides keep each case fast while exercising real
   SlideStore, ItemPersist and HazelDB persistence. */
module TwoTabLifecycle = {
  [@deriving show({ with_path: false })]
  type step =
    | Edit_prog
    | Edit_chat
    | Undo
    | Switch
    | Save
    | Commit_one
    | Refuse_save
    | Hide
    | Close_mid_save
    | Open;

  let settings = DeckHistory.settings;
  let slide_names = [|"a", "b", "shared"|];
  let n_slides = Array.length(slide_names);
  let chain_len = 4;

  /* Content of a slide without its display name (a recovered copy gets the
     next free name while keeping identical program and conversation). */
  let content_sexp = (s: Slide.t) =>
    observe(
      ~built_in=false,
      {
        ...s,
        name: "_",
      },
    )
    |> Sexplib.Sexp.to_string;

  let make_chain = (name, seed_n, len) => {
    let base = DeckHistory.fresh(name, seed_n);
    let arr = Array.create(~len, base);
    for (k in 1 to len - 1) {
      arr[k] = {
        ...Work.type_key(Work.act(Move(End), arr[k - 1])),
        name,
      };
    };
    arr;
  };
  let prog_sexp = (s: Slide.t) =>
    switch (s.kind) {
    | Code({ editor, _ }) =>
      PersistentZipper.to_string(editor.editor.editor.state.zipper)
    | Drv(_) => assert(false)
    };
  let chat_sexp = (agent: Agent.Model.t) =>
    Sexplib.Sexp.to_string(
      Agent.Persistent.sexp_of_t(Agent.Persistent.persist(agent)),
    );
  let index_table = (arr, key_of) => {
    let tbl = Hashtbl.create((module String));
    Array.iteri(arr, ~f=(idx, x) =>
      Hashtbl.set(tbl, ~key=key_of(x), ~data=idx)
    );
    tbl;
  };
  type fixtures = {
    chains: array(array(Slide.t)),
    chats: array(Agent.Model.t),
    prog_tbls: array(Hashtbl.t(string, int)),
    chat_tbl: Hashtbl.t(string, int),
  };
  let fixtures =
    lazy({
      let chains =
        Array.mapi(slide_names, ~f=(k, name) =>
          make_chain(name, k, chain_len)
        );
      let chats = {
        let base = snd(DeckHistory.code(chains[0][0]));
        let arr = Array.create(~len=chain_len, base);
        for (k in 1 to chain_len - 1) {
          arr[k] =
            Agent.Utils.append_message(
              ~chat_id=arr[k - 1].chat_system.current,
              Message.Utils.mk_agent_message("m" ++ Int.to_string(k), None),
              arr[k - 1],
            );
        };
        arr;
      };
      {
        chains,
        chats,
        prog_tbls: Array.map(chains, ~f=c => index_table(c, prog_sexp)),
        chat_tbl: index_table(chats, chat_sexp),
      };
    });
  let make_slide = (fx, s_idx, (pi, ci)) => {
    let s = fx.chains[s_idx][pi];
    let (editor, _) = DeckHistory.code(s);
    Slide.mk_code(~name=s.name, ~editor, ~agent=fx.chats[ci], ());
  };

  /* === Properties (human-readable theorems; failures name the property) === */

  /* (a) Every slide stored in the database equals some tab's complete state of
     that slide at some moment, never a mixture of two tabs. */
  let every_stored_slide_is_unmixed = (~seen, ~slides) =>
    List.iter(slides, ~f=(s: Slide.t) =>
      if (!Hash_set.mem(seen, content_sexp(s))) {
        QCheck.Test.fail_report(
          "every_stored_slide_is_unmixed: slide "
          ++ s.name
          ++ " does not match any tab's state",
        );
      }
    );

  /* (b) No edit that was the last one made on a slide is lost: once settled,
     it appears either in that slide or in a recovered copy; and a committed
     slide switch does not regress to an earlier switch of the same tab. */
  let no_last_edit_is_lost = (~label, ~expected_content, ~slides) => {
    let matches = (s: Slide.t) =>
      (
        String.equal(s.name, label)
        || String.is_prefix(s.name, ~prefix=label ++ " ")
      )
      && String.equal(content_sexp(s), expected_content);
    if (!List.exists(slides, ~f=matches)) {
      QCheck.Test.fail_report(
        "no_last_edit_is_lost ("
        ++ label
        ++ "): last edit missing from slide and recovered copies",
      );
    };
  };

  let no_selection_regression = (~expected_name, ~actual_name) =>
    if (!String.equal(expected_name, actual_name)) {
      QCheck.Test.fail_report(
        "no_last_edit_is_lost (selection): regressed from "
        ++ expected_name
        ++ " to "
        ++ actual_name,
      );
    };

  /* (c) Saving or hiding a slide that has not changed since its last committed
     save writes nothing to IndexedDB and adds nothing to localStorage. */
  let idle_save_writes_nothing = (~kind, ~delta) =>
    if (delta != 0) {
      QCheck.Test.fail_report(
        "idle_save_writes_nothing ("
        ++ kind
        ++ "): expected 0 writes/entries, got "
        ++ Int.to_string(delta),
      );
    };

  type page = {
    mutable tab: HazelDB.tab,
    mutable is_open: bool,
    mutable selected: int,
    mutable deck_names: list(string),
    hists: array(list((int, int))),
    next_prog: array(int),
    next_chat: array(int),
    mutable dirty_prog: bool,
    mutable dirty_chat: bool,
    mutable dirty_journal: bool,
    mutable switched_after_commit: bool,
    mutable sel_committed: bool,
  };

  let is_dirty = p => p.dirty_prog || p.dirty_chat;

  let read_deck = () => {
    let { current, names }: SlideStore.slide_meta =
      Option.value_exn(SlideStore.load_meta(Scratch));
    (
      List.nth_exn(names, current),
      List.map(names, ~f=SlideStore.load_slide(~settings, Scratch)),
    );
  };

  let run = ((n_tabs, steps)) =>
    DB.run(() => {
      let fx = Lazy.force(fixtures);
      let seen = Hash_set.create((module String));
      let record_state = s => Hash_set.add(seen, content_sexp(s));
      let init_slides =
        List.init(
          n_slides,
          ~f=k => {
            let s = make_slide(fx, k, (0, 0));
            record_state(s);
            s;
          },
        );
      let save_deck = (current, slides) =>
        SlideStore.save_current(
          ~autosave=true,
          Scratch,
          {
            current,
            slides,
          },
        );
      for (k in 0 to n_slides - 1) {
        save_deck(k, init_slides);
      };
      save_deck(0, init_slides);
      DB.drain();

      let make_page = () => {
        tab: another_tab(() => HazelDB.tab^),
        is_open: true,
        selected: 0,
        deck_names: Array.to_list(slide_names),
        hists: Array.init(n_slides, ~f=_ => [(0, 0)]),
        next_prog: Array.create(~len=n_slides, 1),
        next_chat: Array.create(~len=n_slides, 1),
        dirty_prog: false,
        dirty_chat: false,
        dirty_journal: false,
        switched_after_commit: false,
        sel_committed: true,
      };
      let pages = Array.init(n_tabs, ~f=_ => make_page());
      /* Last edit made on each base slide: (tab_id, content_sexp).
         Updated when a tab edits/undoes, or when another tab's live save
         commits over the slide (Rule 2: last save wins). */
      let last_edit: array(option((int, string))) =
        Array.create(~len=n_slides, None);

      let deck_of = (~idle=false, i) => {
        let p = pages[i];
        {
          SlideDeck.current: p.selected,
          slides:
            List.mapi(p.deck_names, ~f=(k, name) =>
              k == p.selected
                ? {
                  let loaded =
                    SlideStore.load_slide(~settings, Scratch, name);
                  if (idle || !is_dirty(p)) {
                    loaded;
                  } else {
                    let (l_ed, l_ag) = DeckHistory.code(loaded);
                    let (pi, ci) = List.hd_exn(p.hists[k]);
                    let editor =
                      p.dirty_prog
                        ? fst(DeckHistory.code(fx.chains[k][pi])) : l_ed;
                    let agent = p.dirty_chat ? fx.chats[ci] : l_ag;
                    Slide.mk_code(~name, ~editor, ~agent, ());
                  };
                }
                : Slide.dormant_code(name)
            ),
        };
      };
      let sync_gate = (i, s_idx) => {
        HazelDB.tab := pages[i].tab;
        ignore(
          SlideStore.load_slide(~settings, Scratch, slide_names[s_idx]),
        );
      };
      let opens_count = i =>
        DB.count("opens[" ++ Int.to_string(i) ++ "].length");

      let commit_one_tx = (~draining=false, i) => {
        let p = pages[i];
        let (bef_sel, before_slides) =
          DB.snapshot_run(~replay=false, read_deck);
        DB.start(i);
        DB.commit();
        let (aft_sel, disk_slides) =
          DB.snapshot_run(~replay=false, read_deck);
        /* F19: committing an older queued save of tab i must never regress
           disk's selection away from tab i's already-committed slide. */
        if (p.sel_committed
            && String.equal(bef_sel, slide_names[p.selected])
            && !String.equal(aft_sel, slide_names[p.selected])) {
          no_selection_regression(
            ~expected_name=bef_sel,
            ~actual_name=aft_sel,
          );
        };
        /* An earlier switch can still be queued if this one wrote nothing. */
        if (!String.equal(bef_sel, aft_sel)
            && String.equal(aft_sel, slide_names[p.selected])) {
          p.sel_committed = true;
        };
        /* A live commit of tab i wins over another tab's edit on any slide
           it actually wrote (Rule 2), without clobbering tab i's own newer
           in-memory edit while still stepping. */
        let find_c = (slides, name) =>
          List.find(slides, ~f=(sl: Slide.t) => String.equal(sl.name, name))
          |> Option.map(~f=content_sexp);
        for (s in 0 to n_slides - 1) {
          let name = slide_names[s];
          let bef = find_c(before_slides, name);
          let aft = find_c(disk_slides, name);
          if (!Option.equal(String.equal, bef, aft)) {
            switch (last_edit[s], aft) {
            | (Some((owner, _)), Some(c)) when draining || owner != i =>
              last_edit[s] = Some((i, c))
            | (None, Some(c)) => last_edit[s] = Some((i, c))
            | (Some(_), _)
            | (None, None) => ()
            };
          };
        };
      };

      let last_checked = ref(((-1), (-1), (-1)));
      let check_step = (~force=false, ()) => {
        let sig_ = (DB.count("writes.length"), DB.entries(), DB.pending());
        if (force || !Poly.equal(sig_, last_checked^)) {
          last_checked := sig_;
          /* (a) Every slide on raw disk equals some tab's state. */
          let (_, disk_slides) = DB.snapshot_run(~replay=false, read_deck);
          every_stored_slide_is_unmixed(~seen, ~slides=disk_slides);
          /* (a) + (b) Every slide after recovering current localStorage is
             unmixed, and any closed tab's last edit is already recoverable. */
          let rec_slides =
            if (DB.entries() > 0) {
              let (_, rs) = DB.snapshot_run(~replay=true, read_deck);
              every_stored_slide_is_unmixed(~seen, ~slides=rs);
              rs;
            } else {
              disk_slides;
            };
          for (s in 0 to n_slides - 1) {
            switch (last_edit[s]) {
            | Some((owner, expected_content))
                when !pages[owner].is_open && DB.pending() == 0 =>
              no_last_edit_is_lost(
                ~label=slide_names[s],
                ~expected_content,
                ~slides=rec_slides,
              )
            | Some(_)
            | None => ()
            };
          };
        };
      };

      let reopen_page = i => {
        DB.hold(-1);
        DB.drain();
        let fresh_tab = another_tab(() => HazelDB.tab^);
        let p = pages[i];
        p.tab = fresh_tab;
        p.is_open = true;
        p.dirty_prog = false;
        p.dirty_chat = false;
        p.dirty_journal = false;
        p.switched_after_commit = false;
        p.sel_committed = true;
        HazelDB.tab := fresh_tab;
        let meta = Option.value_exn(SlideStore.load_meta(Scratch));
        p.deck_names = meta.names;
        let sel_name = List.nth_exn(meta.names, meta.current);
        let sel_idx =
          Array.findi(slide_names, ~f=(_, n) => String.equal(n, sel_name))
          |> Option.value_map(~default=0, ~f=fst);
        p.selected = sel_idx;
        for (k in 0 to n_slides - 1) {
          let loaded =
            SlideStore.load_slide(~settings, Scratch, slide_names[k]);
          let pi =
            Hashtbl.find(fx.prog_tbls[k], prog_sexp(loaded))
            |> Option.value(~default=fst(List.hd_exn(p.hists[k])));
          let (_, agent) = DeckHistory.code(loaded);
          let ci =
            Hashtbl.find(fx.chat_tbl, chat_sexp(agent))
            |> Option.value(~default=snd(List.hd_exn(p.hists[k])));
          p.hists[k] = [(pi, ci)];
        };
      };

      let step = ((raw_i, action)) => {
        let i = raw_i mod n_tabs;
        let p = pages[i];
        let opens = "opens[" ++ Int.to_string(i) ++ "]";
        if (!p.is_open && !Poly.equal(action, Open)) {
          ();
        } else {
          switch (action) {
          | Edit_prog =>
            let s = p.selected;
            if (p.next_prog[s] < chain_len) {
              let (_, ci) = List.hd_exn(p.hists[s]);
              let st = (p.next_prog[s], ci);
              p.hists[s] = [st, ...p.hists[s]];
              p.next_prog[s] = p.next_prog[s] + 1;
              p.dirty_prog = true;
              let sl = make_slide(fx, s, st);
              record_state(sl);
              last_edit[s] = Some((i, content_sexp(sl)));
            };
          | Edit_chat =>
            let s = p.selected;
            if (p.next_chat[s] < chain_len) {
              let (pi, _) = List.hd_exn(p.hists[s]);
              let st = (pi, p.next_chat[s]);
              p.hists[s] = [st, ...p.hists[s]];
              p.next_chat[s] = p.next_chat[s] + 1;
              p.dirty_chat = true;
              let sl = make_slide(fx, s, st);
              record_state(sl);
              last_edit[s] = Some((i, content_sexp(sl)));
            };
          | Undo =>
            let s = p.selected;
            switch (p.hists[s]) {
            | [(cur_p, cur_c), (prev_p, prev_c) as prev, ...rest] =>
              p.hists[s] = [prev, ...rest];
              if (cur_p != prev_p) {
                p.dirty_prog = true;
              };
              if (cur_c != prev_c) {
                p.dirty_chat = true;
              };
              let sl = make_slide(fx, s, prev);
              record_state(sl);
              last_edit[s] = Some((i, content_sexp(sl)));
            | [_]
            | [] => ()
            };
          | Switch =>
            let s = p.selected;
            sync_gate(i, s);
            HazelDB.tab := p.tab;
            DB.hold(i);
            let from = deck_of(~idle=!is_dirty(p), i);
            p.selected = (s + 1) mod n_slides;
            let to_ = deck_of(~idle=true, i);
            SlideStore.save_left(Scratch, ~from, to_);
            p.dirty_prog = false;
            p.dirty_chat = false;
            p.switched_after_commit = true;
            p.sel_committed = false;
          | Save =>
            let idle =
              !is_dirty(p)
              && !p.dirty_journal
              && !p.switched_after_commit
              && opens_count(i) == 0
              && DB.pending() == 0;
            DB.hold(i);
            sync_gate(i, p.selected);
            HazelDB.tab := p.tab;
            let before_opens = opens_count(i);
            let before_writes = DB.count("writes.length");
            SlideStore.save_current(
              ~autosave=true,
              Scratch,
              deck_of(~idle=!is_dirty(p), i),
            );
            if (idle) {
              idle_save_writes_nothing(
                ~kind="autosave",
                ~delta=
                  opens_count(i)
                  - before_opens
                  + (DB.count("writes.length") - before_writes),
              );
            };
            p.dirty_prog = false;
            p.dirty_chat = false;
          | Commit_one =>
            DB.hold(i);
            HazelDB.tab := p.tab;
            if (DB.pending() == 0 && opens_count(i) > 0) {
              commit_one_tx(i);
              if (opens_count(i) == 0) {
                if (!is_dirty(p)) {
                  p.dirty_journal = false;
                };
                p.switched_after_commit = false;
              };
            };
          | Refuse_save =>
            DB.hold(i);
            HazelDB.tab := p.tab;
            if (DB.pending() == 0 && opens_count(i) > 0) {
              DB.start(i);
              DB.abort();
              p.dirty_journal = true;
            };
          | Hide =>
            let idle =
              !is_dirty(p)
              && !p.dirty_journal
              && !p.switched_after_commit
              && opens_count(i) == 0
              && DB.pending() == 0;
            DB.hold(i);
            sync_gate(i, p.selected);
            HazelDB.tab := p.tab;
            let before_entries = DB.entries();
            let d = deck_of(~idle=!is_dirty(p), i);
            HazelDB.kv_journal(() =>
              SlideStore.save_current(~autosave=true, Scratch, d)
            );
            if (idle) {
              idle_save_writes_nothing(
                ~kind="hide",
                ~delta=Int.max(0, DB.entries() - before_entries),
              );
            } else {
              p.dirty_journal = true;
            };
          | Close_mid_save =>
            DB.hold(i);
            sync_gate(i, p.selected);
            HazelDB.tab := p.tab;
            let d = deck_of(~idle=!is_dirty(p), i);
            HazelDB.kv_journal(() =>
              SlideStore.save_current(~autosave=true, Scratch, d)
            );
            DB.js(opens ++ ".length=0");
            p.is_open = false;
            p.dirty_prog = false;
            p.dirty_chat = false;
            p.dirty_journal = false;
            p.switched_after_commit = false;
            p.sel_committed = false;
          | Open =>
            if (DB.pending() > 0) {
              /* Finish an in-flight startup replay transaction. */
              DB.hold(-1);
              DB.commit();
            } else if (!p.is_open) {
              reopen_page(i);
            } else {
              /* Start a fresh reader tab's load, leaving any journal replay
                 transaction in flight so the next step can interleave with it
                 (F12-E). */
              DB.hold(-1);
              Ref.set_temporarily(HazelDB.tab, HazelDB.new_tab(), ~f=() =>
                DB.load()
              );
            }
          };
          check_step(~force=Poly.equal(action, Close_mid_save), ());
        };
      };

      List.iter(steps, ~f=step);

      /* Finish any in-flight startup replay, let still-open tabs save any
         held dirty edits and drain, then verify (a) and (b) on a fresh start. */
      DB.hold(-1);
      DB.drain();
      for (i in 0 to n_tabs - 1) {
        let p = pages[i];
        if (p.is_open) {
          DB.hold(i);
          let drain_tab = () =>
            while (opens_count(i) > 0) {
              commit_one_tx(~draining=true, i);
            };
          drain_tab();
          HazelDB.tab := p.tab;
          if (is_dirty(p) || p.dirty_journal) {
            sync_gate(i, p.selected);
            HazelDB.tab := p.tab;
            SlideStore.save_current(~autosave=true, Scratch, deck_of(i));
            p.dirty_prog = false;
            p.dirty_chat = false;
            drain_tab();
          };
          HazelDB.tab := p.tab;
          HazelDB.kv_batch(() => ());
          drain_tab();
          /* Once settled, hiding an unmodified tab must write nothing (F18). */
          sync_gate(i, p.selected);
          HazelDB.tab := p.tab;
          let before_entries = DB.entries();
          let d = deck_of(~idle=true, i);
          HazelDB.kv_journal(() =>
            SlideStore.save_current(~autosave=true, Scratch, d)
          );
          idle_save_writes_nothing(
            ~kind="settled-hide",
            ~delta=Int.max(0, DB.entries() - before_entries),
          );
        };
      };
      DB.hold(-1);
      let (_, final_slides) = another_tab(read_deck);
      every_stored_slide_is_unmixed(~seen, ~slides=final_slides);
      for (s in 0 to n_slides - 1) {
        Option.iter(last_edit[s], ~f=((_, expected_content)) =>
          no_last_edit_is_lost(
            ~label=slide_names[s],
            ~expected_content,
            ~slides=final_slides,
          )
        );
      };
    });

  let actions = [|
    Edit_prog,
    Edit_chat,
    Undo,
    Switch,
    Save,
    Commit_one,
    Refuse_save,
    Hide,
    Close_mid_save,
    Open,
  |];

  let gen =
    QCheck.Gen.(
      pair(
        int_range(2, 3),
        list_size(
          int_range(3, 9),
          pair(
            int_bound(2),
            list_size(int_range(1, 3), oneof_array(actions)),
          ),
        )
        |> map(bursts =>
             List.concat_map(bursts, ~f=((t, xs)) =>
               List.map(xs, ~f=a => (t, a))
             )
           ),
      )
    )
    |> QCheck.make(
         ~print=
           QCheck.Print.pair(
             n => Int.to_string(n) ++ " tabs",
             QCheck.Print.list(QCheck.Print.pair(Int.to_string, show_step)),
           ),
         ~shrink=((n, xs)) =>
         QCheck.Iter.map(ys => (n, ys), QCheck.Shrink.list(xs))
       );

  let law =
    QuickAndSlow.law(
      ~quick=4,
      ~count=300,
      "two or three tabs keep unmixed slides, last edits, and silent idle saves",
      gen,
      input => {
        run(input);
        true;
      },
    );
};

/* Slides a, b, c in the store, and a tab opened on them with a held queue. */
let with_queue = test =>
  DB.run(() => {
    let slides =
      List.mapi(["a", "b", "c"], ~f=(i, name) =>
        DeckHistory.fresh(name, i)
      );
    let save = (current, slides) =>
      SlideStore.save_current(
        ~autosave=false,
        Scratch,
        {
          current,
          slides,
        },
      );
    List.iteri(slides, ~f=(i, _) => save(i, slides));
    save(0, slides);
    DB.drain();
    let commit = () => {
      DB.start(0);
      DB.commit();
    };
    let refuse = () => {
      DB.start(0);
      DB.abort();
    };
    let edit = (s: Slide.t) => {
      ...Work.type_key(Work.act(Move(End), s)),
      name: s.name,
    };
    let stored = () =>
      another_tab(() => {
        let { current, names }: SlideStore.slide_meta =
          Option.value_exn(SlideStore.load_meta(Scratch));
        (
          List.nth_exn(names, current),
          List.map(
            names,
            ~f=SlideStore.load_slide(~settings=DeckHistory.settings, Scratch),
          ),
        );
      });
    HazelDB.tab := another_tab(() => HazelDB.tab^);
    /* As the page does, load each slide before saving it. */
    let deck = (current): SlideDeck.t => {
      current,
      slides:
        List.map(["a", "b", "c"], ~f=name =>
          SlideStore.load_slide(~settings=DeckHistory.settings, Scratch, name)
        ),
    };
    DB.hold(0);
    test(~deck, ~edit, ~commit, ~refuse, ~stored);
  });
let drain_queue = commit =>
  while (DB.count("opens[0].length") > 0) {
    commit();
  };
let check_deck = (label, names, (_, slides)) =>
  Alcotest.(
    check(
      list(string),
      label,
      names,
      List.map(slides, ~f=(s: Slide.t) => s.name),
    )
  );

/* A refused save that is tried again after a later switch was saved keeps the
   later selection, and its edit. */
let refused_edit_keeps_later_switch = () =>
  with_queue((~deck, ~edit, ~commit, ~refuse, ~stored) => {
    let from = deck(0);
    let a = edit(SlideDeck.current(from));
    let edited = SlideDeck.replace_current(from, a);
    SlideStore.save_left(
      Scratch,
      ~from=edited,
      {
        ...edited,
        current: 1,
      },
    );
    refuse();
    SlideStore.save_meta(
      Scratch,
      {
        current: 2,
        names: ["a", "b", "c"],
      },
    );
    /* The older one is tried first: refuse it again. */
    refuse();
    commit();
    HazelDB.kv_batch(() => ());
    drain_queue(commit);
    DB.hold(-1);
    let (selected, slides) = stored();
    Alcotest.(check(string, "selected", "c", selected));
    same_slide("edit", a, List.hd_exn(slides));
  });

/* A save of a slide that takes the place of a refused one also brings the
   change of the list that came with that. */
let replaced_save_keeps_switch = () =>
  with_queue((~deck, ~edit, ~commit, ~refuse, ~stored) => {
    let from = deck(0);
    let a = edit(SlideDeck.current(from));
    let edited = SlideDeck.replace_current(from, a);
    let left = {
      ...edited,
      current: 1,
    };
    SlideStore.save_left(Scratch, ~from=edited, left);
    refuse();
    /* A background change of a slide that is off screen */
    let again = edit(a);
    SlideStore.save_left(
      Scratch,
      ~from=left,
      {
        ...left,
        slides: [again, ...List.tl_exn(left.slides)],
      },
    );
    drain_queue(commit);
    DB.hold(-1);
    let (selected, slides) = stored();
    Alcotest.(check(string, "selected", "b", selected));
    same_slide("edit", again, List.hd_exn(slides));
  });

let rename_a = (deck: SlideDeck.t) =>
  SlideDeck.replace_current(
    deck,
    {
      ...SlideDeck.current(deck),
      name: "x",
    },
  );

/* A refused edit of a slide that is then renamed does not bring the old slide
   back. */
let refused_edit_then_rename = () =>
  with_queue((~deck, ~edit, ~commit, ~refuse, ~stored) => {
    let from = deck(0);
    let edited =
      SlideDeck.replace_current(from, edit(SlideDeck.current(from)));
    SlideStore.save_current(~autosave=true, Scratch, edited);
    refuse();
    let renamed = rename_a(edited);
    SlideStore.save_left(Scratch, ~from=edited, renamed);
    /* The oldest save in the queue fails once more. */
    refuse();
    drain_queue(commit);
    HazelDB.kv_batch(() => ());
    drain_queue(commit);
    DB.hold(-1);
    let (_, slides) as all = stored();
    check_deck("one slide, renamed", ["x", "b", "c"], all);
    same_slide("edit", SlideDeck.current(renamed), List.hd_exn(slides));
    Alcotest.(
      check(int, "old keys", 0, DB.count("disk.has('scratch:a') ? 1 : 0"))
    );
  });

/* A tab closes while it renames a slide that another tab then edits: both the
   renamed slide and the edited one are there. */
let rename_journal_keeps_other_edit = () =>
  with_queue((~deck, ~edit, ~commit as _, ~refuse as _, ~stored) => {
    let from = deck(0);
    let renamed = rename_a(from);
    HazelDB.kv_journal(() => SlideStore.save_left(Scratch, ~from, renamed));
    /* Put the journal aside until the other tab is done. */
    DB.js(
      {|
      globalThis.aside = Array.from({length: localStorage.length}, (_, i) => localStorage.key(i))
        .map(k => [k, localStorage.getItem(k)]);
      localStorage.clear();
      |},
    );
    DB.hold(-1);
    let a = edit(SlideDeck.current(from));
    another_tab(() => {
      SlideStore.save_current(
        ~autosave=true,
        Scratch,
        SlideDeck.replace_current(deck(0), a),
      );
      DB.drain();
    });
    DB.js("aside.forEach(([k, v]) => localStorage.setItem(k, v))");
    let (_, slides) = stored();
    let find = name =>
      List.find_exn(slides, ~f=(s: Slide.t) => String.equal(s.name, name));
    same_slide("the other tab's edit", a, find("a"));
    same_slide("the renamed slide", SlideDeck.current(renamed), find("x"));
  });

let tests = (
  "SlideTabs",
  [
    Alcotest.test_case(
      "restore an item collected by another tab",
      `Quick,
      dependency_case,
    ),
    Alcotest.test_case(
      "deletion removes every body before a reload",
      `Quick,
      deletion,
    ),
    Alcotest.test_case(
      "a different stored value invalidates the save gate",
      `Quick,
      replaced,
    ),
    Alcotest.test_case("save just a caret offset", `Quick, caret),
    Alcotest.test_case(
      "keep damaged slides until an edit",
      `Quick,
      recovery_case,
    ),
    Alcotest.test_case("edit and switch after deletion", `Quick, () =>
      roster_case(~leave=true, true)
    ),
    Alcotest.test_case(
      "a refused slide leaves the next save independent",
      `Quick,
      refused,
    ),
    Alcotest.test_case(
      "slides added by two refused saves survive closing the page",
      `Quick,
      refused_twice,
    ),
    Alcotest.test_case(
      "both tabs add slides, then the first keeps editing", `Quick, () =>
      roster_case(false)
    ),
    Alcotest.test_case(
      "edit after the other tab deletes the slide", `Quick, () =>
      roster_case(true)
    ),
    Alcotest.test_case(
      "startup collects only unreferenced items",
      `Quick,
      collect,
    ),
    Alcotest.test_case(
      "only the chat changes after the other tab deletes a slide", `Quick, () =>
      roster_case(~chat=true, true)
    ),
    Alcotest.test_case(
      "a stale slide leaves an unrelated addition recoverable", `Quick, () =>
      independent_lists(false)
    ),
    Alcotest.test_case(
      "a pending edit on the slide being left cannot veto an addition",
      `Quick,
      () =>
      independent_lists(true)
    ),
    Alcotest.test_case(
      "a bad stepper result leaves the program intact",
      `Quick,
      damaged_result,
    ),
    Alcotest.test_case(
      "save over an unreadable record only on the first edit",
      `Quick,
      damaged_record,
    ),
    Alcotest.test_case(
      "a replacement list keeps its requested order at close", `Quick, () =>
      closing_order(true)
    ),
    Alcotest.test_case(
      "editing a pending addition keeps the addition order", `Quick, () =>
      closing_order(false)
    ),
    Alcotest.test_case(
      "a refused addition between two saves stays unlisted",
      `Quick,
      refused_between_edits,
    ),
    Alcotest.test_case(
      "two tabs delete opposite slides",
      `Quick,
      crossed_deletions,
    ),
    Alcotest.test_case(
      "the first journal keeps unopened documentation",
      `Quick,
      initial_placeholders,
    ),
    Alcotest.test_case(
      "adopting a disk name skips colliding :agent keys",
      `Quick,
      sync_names_key_collision,
    ),
    Alcotest.test_case(
      "F12: second quick edit survives chat commit after hide recovery",
      `Quick,
      f12_hide_recover_chat_commit_close,
    ),
    Alcotest.test_case(
      "F12: undo after hide recovery persists on autosave",
      `Quick,
      f12_hide_recover_undo_autosave,
    ),
    Alcotest.test_case(
      "F12: older queued save does not overwrite recovered hide journal",
      `Quick,
      f12_older_queued_save_after_recovered_journal,
    ),
    Alcotest.test_case(
      "F12: stale journal does not overwrite other tab's revert (ABA)",
      `Quick,
      f12_aba_journal_does_not_overwrite_other_tab_revert,
    ),
    Alcotest.test_case(
      "pre-stamp store opens intact and resists stale tab",
      `Quick,
      unstamped_store_preserved_and_protected,
    ),
    Alcotest.test_case(
      "Rule 3: conflicting close edit recovers as a new slide with cloned items",
      `Quick,
      rule3_conflict_recovers_as_new_slide,
    ),
    Alcotest.test_case(
      "Rule 3: two tabs reading the same conflict journal create one slide",
      `Quick,
      rule3_duplicate_read_creates_one_slide,
    ),
    Alcotest.test_case(
      "F18: clean hide after recovered edit writes no journal entries",
      `Quick,
      f18_clean_hide_after_recovery_writes_nothing,
    ),
    Alcotest.test_case(
      "F19: retried earlier slide switch does not regress selection",
      `Quick,
      f19_retried_switch_does_not_regress,
    ),
    Alcotest.test_case(
      "a refused edit keeps a later switch",
      `Quick,
      refused_edit_keeps_later_switch,
    ),
    Alcotest.test_case(
      "a save that replaces a refused one keeps its switch",
      `Quick,
      replaced_save_keeps_switch,
    ),
    Alcotest.test_case(
      "a refused edit does not undo a rename",
      `Quick,
      refused_edit_then_rename,
    ),
    Alcotest.test_case(
      "closing on a rename keeps another tab's edit",
      `Quick,
      rename_journal_keeps_other_edit,
    ),
  ]
  @ history
  @ DeckHistory.examples
  @ DeckHistory.law
  @ TwoTabLifecycle.law,
);
