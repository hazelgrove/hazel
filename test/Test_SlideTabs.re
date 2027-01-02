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
          if (mine(current)
              || String.equal(current.name, "first")
              && Bool.equal(chat, i == 1)) {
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
        "a message does not veto a program at close",
        [(1, Message), (1, Commit), (0, Edit)],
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
      Alcotest.(
        check(
          list(string),
          "addition survived",
          SlideDeck.names(both),
          names,
        )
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

/* F12-E: Undoing back to the pre-hide state while another tab's journal replay
   transaction is still in flight (key not yet removed from localStorage) must
   persist both on close and on visible autosave. */
let f12_inflight_replay_undo = () => {
  let run_case = (~autosave) =>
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
      let tab_a = HazelDB.tab^;
      /* Tab B starts replaying J1, leaving its IDB transaction in flight. */
      HazelDB.tab := HazelDB.new_tab();
      DB.load();
      /* While Tab B's replay is pending, Tab A undoes back to p0 and closes
         or autosaves. */
      HazelDB.tab := tab_a;
      ignore(
        SlideStore.load_slide(
          ~settings=DeckHistory.settings,
          Scratch,
          p0.name,
        ),
      );
      if (autosave) {
        save(p0);
      } else {
        HazelDB.kv_journal(() => save(p0));
      };
      DB.drain();
      DB.crash();
      DB.drain();
      same_slide(
        autosave
          ? "undo during in-flight replay survives autosave"
          : "undo during in-flight replay survives close",
        p0,
        SlideStore.load_slide(
          ~settings=DeckHistory.settings,
          Scratch,
          p0.name,
        ),
      );
    });
  run_case(~autosave=false);
  run_case(~autosave=true);
};

/* After a hidden edit is recovered by another tab and this tab later autosaves,
   ephemeral journal-created item keys must not stay in t.taken and trigger
   spurious journal writes on every subsequent clean hide. */
let taken_cleared_after_autosave = () =>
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
    another_tab(() => ());
    ignore(
      SlideStore.load_slide(~settings=DeckHistory.settings, Scratch, p0.name),
    );
    save(p1);
    DB.drain();
    HazelDB.kv_journal(() => save(p1));
    Alcotest.(check(int, "clean hide writes no journal", 0, DB.entries()));
  });

/* An aborted earlier list-only batch (e.g. a slide switch) must be recognized
   as Own_newer and skipped even after a newer list-only batch of the same tab
   advanced both disk and t.committed to the newer stamp. */
let retried_list_only_does_not_regress = () =>
  DB.run(() => {
    let s1 = DeckHistory.fresh("s1", 0);
    let s2 = DeckHistory.fresh("s2", 1);
    let s3 = DeckHistory.fresh("s3", 2);
    let deck = (idx): SlideDeck.t => {
      current: idx,
      slides: [s1, s2, s3],
    };
    SlideStore.save_current(~autosave=true, Scratch, deck(0));
    DB.drain();
    /* Switch 0 -> 1 aborts. */
    SlideStore.save_left(Scratch, ~from=deck(0), deck(1));
    DB.abort();
    /* Switch 1 -> 2 queues behind it; retry of 0 -> 1 aborts again, then
       1 -> 2 commits, advancing both disk and t.committed. */
    SlideStore.save_left(Scratch, ~from=deck(1), deck(2));
    DB.abort();
    DB.commit();
    /* Next flush retries the older aborted 0 -> 1 switch. */
    HazelDB.kv_batch(() => ());
    DB.drain();
    another_tab(() => {
      let meta = Option.value_exn(SlideStore.load_meta(Scratch));
      Alcotest.(check(int, "selection stays at s3", 2, meta.current));
    });
  });

/* Replaying an earlier refused patch that reconciles _meta must not downgrade
   a newer stamp of the same tab on _meta, or a stale intermediate list-only
   patch retried next can overwrite the newer selection. */
let retried_patch_preserves_newer_list_stamp = () =>
  DB.run(() => {
    let s1 = DeckHistory.fresh("s1", 0);
    let s2 = DeckHistory.fresh("s2", 1);
    let s3 = DeckHistory.fresh("s3", 2);
    let s4 = DeckHistory.fresh("s4", 3);
    let d0: SlideDeck.t = {
      current: 0,
      slides: [s1, s2, s3],
    };
    SlideStore.save_current(~autosave=true, Scratch, d0);
    DB.drain();
    let d_add = SlideDeck.append(d0, s4);
    SlideStore.save_left(Scratch, ~from=d0, d_add);
    DB.abort();
    let d_s2 = {
      ...d_add,
      current: 1,
    };
    SlideStore.save_left(Scratch, ~from=d_add, d_s2);
    DB.abort();
    DB.abort();
    let d_s3 = {
      ...d_s2,
      current: 2,
    };
    SlideStore.save_left(Scratch, ~from=d_s2, d_s3);
    DB.abort();
    DB.abort();
    DB.abort();
    HazelDB.kv_journal(() => ());
    /* First startup: add-patch and s2-switch abort, s3-switch commits. */
    DB.crash();
    DB.abort();
    DB.abort();
    DB.commit();
    /* Second startup: add-patch retries and merges (selecting s4), then the
       stale s2-switch must stay rejected rather than selecting s2. */
    DB.crash();
    DB.drain();
    let meta = Option.value_exn(SlideStore.load_meta(Scratch));
    Alcotest.(
      check(
        string,
        "retried stale s2 switch was skipped after add-patch merged",
        "s4",
        List.nth_exn(meta.names, meta.current),
      )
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

/* Two pages performing random type, hide, close, open/recover, save,
   refused-save and undo steps on one store. Precomputed real Hazel slides keep
   each case fast while exercising real SlideStore, ItemPersist and HazelDB
   persistence. */
module TwoTabLifecycle = {
  [@deriving show({ with_path: false })]
  type step =
    | Type_program
    | Type_chat
    | Type_shared
    | Undo_own
    | Undo_shared
    | Hide
    | Close
    | Open
    | Start_recover
    | Finish_recover
    | Autosave
    | Commit_one
    | Refuse_save;

  let settings = DeckHistory.settings;
  let observe = observe(~built_in=false);
  let same = (a, b) => Sexplib.Sexp.equal(observe(a), observe(b));

  /* Prebuild chains of real multi-item Hazel slides lazily on first run so
     module initialization stays instant and each random case runs fast. */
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
  let prog_table = chain => {
    let tbl = Hashtbl.create((module String));
    Array.iteri(chain, ~f=(idx, s) =>
      Hashtbl.set(tbl, ~key=prog_sexp(s), ~data=idx)
    );
    tbl;
  };
  type fixtures = {
    chain_a: array(Slide.t),
    chain_b: array(Slide.t),
    chain_shared: array(Slide.t),
    chats: array(Agent.Model.t),
    prog_tbl_a: Hashtbl.t(string, int),
    prog_tbl_b: Hashtbl.t(string, int),
    prog_tbl_sh: Hashtbl.t(string, int),
    chat_tbl: Hashtbl.t(string, int),
  };
  let chain_len = 8;
  let fixtures =
    lazy({
      let chain_a = make_chain("a", 0, chain_len);
      let chain_b = make_chain("b", 1, chain_len);
      let chain_shared = make_chain("shared", 2, chain_len);
      let chats = {
        let base = snd(DeckHistory.code(chain_a[0]));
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
      let chat_tbl = Hashtbl.create((module String));
      Array.iteri(chats, ~f=(idx, a) =>
        Hashtbl.set(chat_tbl, ~key=chat_sexp(a), ~data=idx)
      );
      {
        chain_a,
        chain_b,
        chain_shared,
        chats,
        prog_tbl_a: prog_table(chain_a),
        prog_tbl_b: prog_table(chain_b),
        prog_tbl_sh: prog_table(chain_shared),
        chat_tbl,
      };
    });
  let slide_with = (fx, chain, prog_idx, chat_idx) => {
    let s = chain[prog_idx];
    let (editor, _) = DeckHistory.code(s);
    Slide.mk_code(~name=s.name, ~editor, ~agent=fx.chats[chat_idx], ());
  };

  type shared_state =
    | Initial
    | Owned_by(int, int);

  /* Properties (human-readable theorems; failures name the violated law). */

  /* Every un-undone edit of either page is either already in the store, or
     still held by that open page and lands in the store once it saves. */
  let every_edit_persists_or_remains_held =
      (~label, ~expected, ~actual_in_store, ~actual_after_open_save, ~is_open) =>
    if (!is_open && !same(expected, actual_in_store)) {
      QCheck.Test.fail_report(
        "every_edit_persists_or_remains_held ("
        ++ label
        ++ "): closed page edit missing from store",
      );
    } else if (!same(expected, actual_after_open_save)) {
      QCheck.Test.fail_report(
        "every_edit_persists_or_remains_held ("
        ++ label
        ++ "): edit missing even after open page saves",
      );
    };

  /* Recovering a journal never silently overwrites a newer edit committed by
     the other page (even when the other page reverted to an earlier text). */
  let other_page_edit_not_overwritten = (~expected_shared, ~actual_shared) =>
    if (!same(expected_shared, actual_shared)) {
      QCheck.Test.fail_report(
        "other_page_edit_not_overwritten: journal replay overwrote other tab's committed edit",
      );
    };

  /* Committing an older in-flight or refused save never regresses a newer
     edit that the same page already committed or recovered via its journal. */
  let no_own_edit_regresses = (~label, ~expected, ~actual) =>
    if (!same(expected, actual)) {
      QCheck.Test.fail_report(
        "no_own_edit_regresses ("
        ++ label
        ++ "): older queued save regressed newer recovered edit",
      );
    };

  type page = {
    mutable tab: HazelDB.tab,
    mutable is_open: bool,
    mutable own_hist: list((int, int)),
    mutable shared_hist: list(int),
    mutable own_next_prog: int,
    mutable own_next_chat: int,
    mutable shared_next: int,
  };

  let run = steps =>
    DB.run(() => {
      let fx = Lazy.force(fixtures);
      let own_chain = i => i == 0 ? fx.chain_a : fx.chain_b;
      let own_name = i => i == 0 ? "a" : "b";
      let save_slide_in = (current, slides) =>
        SlideStore.save_current(
          ~autosave=true,
          Scratch,
          {
            current,
            slides,
          },
        );
      let s_a0 = slide_with(fx, fx.chain_a, 0, 0);
      let s_b0 = slide_with(fx, fx.chain_b, 0, 0);
      let s_sh0 = slide_with(fx, fx.chain_shared, 0, 0);
      save_slide_in(0, [s_a0, s_b0, s_sh0]);
      save_slide_in(1, [s_a0, s_b0, s_sh0]);
      save_slide_in(2, [s_a0, s_b0, s_sh0]);
      DB.drain();

      let make_page = i => {
        tab: another_tab(() => HazelDB.tab^),
        is_open: true,
        own_hist: [(0, 0)],
        shared_hist: [0],
        own_next_prog: 1,
        own_next_chat: 1,
        shared_next: i == 0 ? 1 : chain_len / 2,
      };
      let pages = [|make_page(0), make_page(1)|];
      let shared_on_disk = ref(Initial);
      let shared_gen = ref(0);
      let tab_shared_gen = [|0, 0|];
      let journal_shared = [|None, None|];
      /* Track whether a tab's own slide was already recovered from journal
         at a newer state than an in-flight queued save. */
      let disk_own_seq = [|0, 0|];
      let own_edit_seq = [|0, 0|];
      let inflight_own_seq = [|Queue.create(), Queue.create()|];
      let journal_own_seq = [|None, None|];
      let inflight_replay = ref(None);

      let current_own = i => List.hd_exn(pages[i].own_hist);
      let current_shared = i => List.hd_exn(pages[i].shared_hist);
      let make_own_slide = (i, (p, c)) =>
        slide_with(fx, own_chain(i), p, c);
      let make_shared_slide = idx => slide_with(fx, fx.chain_shared, idx, 0);

      let sync_gate = (i, name) => {
        HazelDB.tab := pages[i].tab;
        ignore(SlideStore.load_slide(~settings, Scratch, name));
      };

      let save_page = (~journal=false, i, ~which) => {
        let p = pages[i];
        let a_s =
          i == 0
            ? make_own_slide(0, current_own(0)) : Slide.dormant_code("a");
        let b_s =
          i == 1
            ? make_own_slide(1, current_own(1)) : Slide.dormant_code("b");
        let sh_s = make_shared_slide(current_shared(i));
        let idx =
          switch (which) {
          | `Own => i
          | `Shared => 2
          };
        if (!journal) {
          sync_gate(i, idx == 2 ? "shared" : own_name(i));
          HazelDB.tab := p.tab;
        };
        save_slide_in(idx, [a_s, b_s, sh_s]);
      };

      let check_shared_after_replay = (~before_shared, ~snap_shared, actual) =>
        switch (before_shared) {
        | Initial => ()
        | Owned_by(owner, expected_idx) =>
          let allowed_from = j =>
            switch (snap_shared[j]) {
            | Some((gen, idx))
                when
                  (j == owner || gen == shared_gen^)
                  && same(make_shared_slide(idx), actual) =>
              Some((j, idx))
            | Some(_)
            | None => None
            };
          switch (allowed_from(0), allowed_from(1)) {
          | (Some((w, idx)), None | Some(_))
          | (None, Some((w, idx))) =>
            if (idx != expected_idx || w != owner) {
              shared_gen := shared_gen^ + 1;
              shared_on_disk := Owned_by(w, idx);
            }
          | (None, None) =>
            if (!same(make_shared_slide(expected_idx), actual)) {
              other_page_edit_not_overwritten(
                ~expected_shared=make_shared_slide(expected_idx),
                ~actual_shared=actual,
              );
            }
          };
        };

      let finish_inflight_replay = () =>
        switch (inflight_replay^) {
        | None => ()
        | Some((reader_tab, before_shared, snap_shared, snap_own)) =>
          inflight_replay := None;
          DB.hold(-1);
          DB.drain();
          let actual =
            Ref.set_temporarily(HazelDB.tab, reader_tab, ~f=() =>
              SlideStore.load_slide(~settings, Scratch, "shared")
            );
          check_shared_after_replay(~before_shared, ~snap_shared, actual);
          for (j in 0 to 1) {
            if (Poly.equal(journal_shared[j], snap_shared[j])) {
              journal_shared[j] = None;
            };
            switch (snap_own[j]) {
            | Some(seq) =>
              if (seq > disk_own_seq[j]) {
                disk_own_seq[j] = seq;
              };
              if (Poly.equal(journal_own_seq[j], Some(seq))) {
                journal_own_seq[j] = None;
              };
            | None => ()
            };
          };
        };

      let start_inflight_replay = () =>
        if (Option.is_none(inflight_replay^) && DB.entries() > 0) {
          DB.hold(-1);
          let before_shared = shared_on_disk^;
          let snap_shared = Array.copy(journal_shared);
          let snap_own = Array.copy(journal_own_seq);
          let reader_tab = HazelDB.new_tab();
          Ref.set_temporarily(HazelDB.tab, reader_tab, ~f=() => DB.load());
          if (DB.pending() > 0) {
            inflight_replay :=
              Some((reader_tab, before_shared, snap_shared, snap_own));
          } else {
            let actual =
              Ref.set_temporarily(HazelDB.tab, reader_tab, ~f=() =>
                SlideStore.load_slide(~settings, Scratch, "shared")
              );
            check_shared_after_replay(~before_shared, ~snap_shared, actual);
          };
        };

      let open_and_recover = (~reopen_for=?, ()) => {
        finish_inflight_replay();
        DB.hold(-1);
        let before_shared = shared_on_disk^;
        let fresh_tab =
          another_tab(() => {
            /* If another tab's journal was replayed onto shared, check that a
               committed edit by the other page was not silently overwritten. */
            let actual = SlideStore.load_slide(~settings, Scratch, "shared");
            check_shared_after_replay(
              ~before_shared,
              ~snap_shared=journal_shared,
              actual,
            );
            for (j in 0 to 1) {
              journal_shared[j] = None;
              switch (journal_own_seq[j]) {
              | Some(seq) =>
                if (seq > disk_own_seq[j]) {
                  disk_own_seq[j] = seq;
                };
                journal_own_seq[j] = None;
              | None => ()
              };
            };
            HazelDB.tab^;
          });
        Option.iter(
          reopen_for,
          ~f=i => {
            let p = pages[i];
            p.tab = fresh_tab;
            p.is_open = true;
            /* Sync reopened page's in-memory state from what it loaded. */
            HazelDB.tab := fresh_tab;
            let loaded_own =
              SlideStore.load_slide(~settings, Scratch, own_name(i));
            let loaded_sh =
              SlideStore.load_slide(~settings, Scratch, "shared");
            /* Match loaded slide back to its indices so undo/edits continue. */
            let find_own = () => {
              let tbl = i == 0 ? fx.prog_tbl_a : fx.prog_tbl_b;
              let pi =
                Hashtbl.find(tbl, prog_sexp(loaded_own))
                |> Option.value(~default=fst(current_own(i)));
              let (_, agent) = DeckHistory.code(loaded_own);
              let ci =
                Hashtbl.find(fx.chat_tbl, chat_sexp(agent))
                |> Option.value(~default=snd(current_own(i)));
              (pi, ci);
            };
            let find_sh = () =>
              Hashtbl.find(fx.prog_tbl_sh, prog_sexp(loaded_sh))
              |> Option.value(~default=current_shared(i));
            p.own_hist = [find_own()];
            p.shared_hist = [find_sh()];
            tab_shared_gen[i] = shared_gen^;
            Queue.clear(inflight_own_seq[i]);
          },
        );
      };

      let step = (i, action) => {
        let p = pages[i];
        let opens = "opens[" ++ Int.to_string(i) ++ "]";
        if (!p.is_open
            && !Poly.equal(action, Open)
            && !Poly.equal(action, Start_recover)
            && !Poly.equal(action, Finish_recover)) {
          ();
        } else {
          switch (action) {
          | Type_program =>
            if (p.own_next_prog < chain_len) {
              let (_, c) = current_own(i);
              p.own_hist = [(p.own_next_prog, c), ...p.own_hist];
              p.own_next_prog = p.own_next_prog + 1;
              own_edit_seq[i] = own_edit_seq[i] + 1;
            }
          | Type_chat =>
            if (p.own_next_chat < chain_len) {
              let (pr, _) = current_own(i);
              p.own_hist = [(pr, p.own_next_chat), ...p.own_hist];
              p.own_next_chat = p.own_next_chat + 1;
              own_edit_seq[i] = own_edit_seq[i] + 1;
            }
          | Type_shared =>
            let limit = i == 0 ? chain_len / 2 : chain_len;
            if (p.shared_next < limit) {
              p.shared_hist = [p.shared_next, ...p.shared_hist];
              p.shared_next = p.shared_next + 1;
            };
          | Undo_own =>
            switch (p.own_hist) {
            | [_, prev, ...rest] =>
              p.own_hist = [prev, ...rest];
              own_edit_seq[i] = own_edit_seq[i] + 1;
            | [_]
            | [] => ()
            }
          | Undo_shared =>
            switch (p.shared_hist) {
            | [_, prev, ...rest] => p.shared_hist = [prev, ...rest]
            | [_]
            | [] => ()
            }
          | Hide =>
            DB.hold(i);
            sync_gate(i, own_name(i));
            sync_gate(i, "shared");
            HazelDB.tab := p.tab;
            HazelDB.kv_journal(() => {
              save_page(~journal=true, i, ~which=`Own);
              save_page(~journal=true, i, ~which=`Shared);
            });
            journal_own_seq[i] = Some(own_edit_seq[i]);
            journal_shared[i] = Some((tab_shared_gen[i], current_shared(i)));
          | Close =>
            DB.hold(i);
            sync_gate(i, own_name(i));
            sync_gate(i, "shared");
            HazelDB.tab := p.tab;
            HazelDB.kv_journal(() => {
              save_page(~journal=true, i, ~which=`Own);
              save_page(~journal=true, i, ~which=`Shared);
            });
            journal_own_seq[i] = Some(own_edit_seq[i]);
            journal_shared[i] = Some((tab_shared_gen[i], current_shared(i)));
            DB.js(opens ++ ".length=0");
            Queue.clear(inflight_own_seq[i]);
            p.is_open = false;
          | Open =>
            if (!p.is_open) {
              open_and_recover(~reopen_for=i, ());
            } else {
              /* Open a second reader tab that recovers journals and closes. */
              open_and_recover();
            }
          | Start_recover => start_inflight_replay()
          | Finish_recover => finish_inflight_replay()
          | Autosave =>
            DB.hold(i);
            let before_opens = DB.count(opens ++ ".length");
            save_page(i, ~which=`Own);
            let after_own = DB.count(opens ++ ".length");
            if (after_own > before_opens) {
              Queue.enqueue(
                inflight_own_seq[i],
                (`Own, own_edit_seq[i], current_own(i)),
              );
            };
            save_page(i, ~which=`Shared);
            let after_sh = DB.count(opens ++ ".length");
            if (after_sh > after_own) {
              Queue.enqueue(
                inflight_own_seq[i],
                (`Shared, current_shared(i), (0, 0)),
              );
            };
          | Commit_one =>
            finish_inflight_replay();
            DB.hold(i);
            HazelDB.tab := p.tab;
            if (DB.count(opens ++ ".length") > 0) {
              let meta = Queue.dequeue(inflight_own_seq[i]);
              DB.start(i);
              DB.commit();
              switch (meta) {
              | Some((`Own, seq, state)) =>
                if (seq < disk_own_seq[i]) {
                  /* A newer journal of this page already recovered on disk:
                     committing this older queued save must not regress it. */
                  DB.hold(-1);
                  let actual =
                    another_tab(() =>
                      SlideStore.load_slide(~settings, Scratch, own_name(i))
                    );
                  if (!same(actual, make_own_slide(i, current_own(i)))
                      && same(actual, make_own_slide(i, state))
                      && !Poly.equal(state, current_own(i))) {
                    no_own_edit_regresses(
                      ~label=own_name(i),
                      ~expected=make_own_slide(i, current_own(i)),
                      ~actual,
                    );
                  };
                } else {
                  disk_own_seq[i] = seq;
                }
              | Some((`Shared, idx, _)) =>
                shared_gen := shared_gen^ + 1;
                tab_shared_gen[i] = shared_gen^;
                shared_on_disk := Owned_by(i, idx);
              | None => ()
              };
            };
          | Refuse_save =>
            finish_inflight_replay();
            DB.hold(i);
            HazelDB.tab := p.tab;
            if (DB.count(opens ++ ".length") > 0) {
              ignore(Queue.dequeue(inflight_own_seq[i]));
              DB.start(i);
              DB.abort();
            };
          };
        };
      };

      List.iter(steps, ~f=((i, a)) => step(i, a));
      finish_inflight_replay();

      /* First check what is already in the store (recovering any journals from
         closed or hidden tabs, without saving still-open tabs' un-journaled
         edits yet). */
      DB.hold(-1);
      let closed_actual =
        another_tab(() =>
          [|
            SlideStore.load_slide(~settings, Scratch, "a"),
            SlideStore.load_slide(~settings, Scratch, "b"),
          |]
        );

      /* Now let any still-open page save its held state and drain, then check
         a fresh reader sees every edit of both pages. */
      for (i in 0 to 1) {
        if (pages[i].is_open) {
          DB.hold(i);
          let drain_tab = () =>
            while (DB.count("opens[" ++ Int.to_string(i) ++ "].length") > 0) {
              DB.start(i);
              DB.commit();
            };
          drain_tab();
          save_page(i, ~which=`Own);
          drain_tab();
          HazelDB.kv_batch(() => ());
          drain_tab();
        };
      };
      DB.hold(-1);
      let final_actual =
        another_tab(() =>
          [|
            SlideStore.load_slide(~settings, Scratch, "a"),
            SlideStore.load_slide(~settings, Scratch, "b"),
          |]
        );
      for (i in 0 to 1) {
        every_edit_persists_or_remains_held(
          ~label=own_name(i),
          ~expected=make_own_slide(i, current_own(i)),
          ~actual_in_store=closed_actual[i],
          ~actual_after_open_save=final_actual[i],
          ~is_open=pages[i].is_open,
        );
      };
    });

  let actions = [|
    Type_program,
    Type_chat,
    Type_shared,
    Undo_own,
    Undo_shared,
    Hide,
    Close,
    Open,
    Start_recover,
    Finish_recover,
    Autosave,
    Commit_one,
    Refuse_save,
  |];

  let gen =
    QCheck.Gen.(
      list_size(
        int_range(4, 24),
        pair(int_bound(1), oneof_array(actions)),
      )
    )
    |> QCheck.make(
         ~print=
           QCheck.Print.list(QCheck.Print.pair(Int.to_string, show_step)),
         ~shrink=QCheck.Shrink.list,
       );

  let law =
    QuickAndSlow.law(
      ~quick=12,
      ~count=400,
      "two tabs keep every edit and never silently overwrite the other tab",
      gen,
      steps => {
        run(steps);
        true;
      },
    );
};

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
      "F12: undo during in-flight replay persists on close and autosave",
      `Quick,
      f12_inflight_replay_undo,
    ),
    Alcotest.test_case(
      "clean hide after recovered edit and autosave writes no journal",
      `Quick,
      taken_cleared_after_autosave,
    ),
    Alcotest.test_case(
      "retried aborted slide switch does not regress newer switch",
      `Quick,
      retried_list_only_does_not_regress,
    ),
    Alcotest.test_case(
      "retried journal patch preserves newer list stamp",
      `Quick,
      retried_patch_preserves_newer_list_stamp,
    ),
    Alcotest.test_case(
      "pre-stamp store opens intact and resists stale tab",
      `Quick,
      unstamped_store_preserved_and_protected,
    ),
  ]
  @ history
  @ DeckHistory.examples
  @ DeckHistory.law
  @ TwoTabLifecycle.law,
);
