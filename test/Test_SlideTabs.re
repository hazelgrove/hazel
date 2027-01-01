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
          else disk.set(key, "unreadable" + (kind === "backup" ? body.slice(body.indexOf('\n')) : ''));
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

/* Adopting a committed name must not introduce a ":agent" key collision
   with a locally renamed slide, which parse_index would then reject. */
let sync_names_key_collision = () =>
  DB.run(() => {
    let first = DeckHistory.fresh("Scratchpad 1", 0);
    let other = DeckHistory.fresh("Other", 1);
    let save = (current, slides) =>
      SlideStore.save_current(
        ~autosave=true,
        Scratch,
        {
          current,
          slides,
        },
      );
    save(0, [first, other]);
    DB.drain();
    let tab1 = another_tab(() => HazelDB.tab^);
    /* Tab 0 adds Scratchpad 2 and commits. */
    let add0 = DeckHistory.fresh("Scratchpad 2", 2);
    save(2, [first, other, add0]);
    DB.drain();
    /* Tab 1 also adds Scratchpad 2 and commits; disk assigns Scratchpad 3. */
    HazelDB.tab := tab1;
    let add1 = DeckHistory.fresh("Scratchpad 2", 3);
    save(2, [first, other, add1]);
    DB.drain();
    /* Before sync_names runs, Tab 1 renames Other to "Scratchpad 3:agent"
       (free against Tab 1's local names), still uncommitted. */
    let renamed = {
      ...other,
      name: "Scratchpad 3:agent",
    };
    let deck: SlideDeck.t = {
      current: 1,
      slides: [first, renamed, add1],
    };
    SlideStore.save_left(
      Scratch,
      ~from={
        current: 1,
        slides: [first, other, add1],
      },
      deck,
    );
    let synced = SlideStore.sync_names(Scratch, deck);
    Alcotest.(
      check(
        bool,
        "stored index remains valid",
        true,
        Option.is_some(SlideStore.load_meta(Scratch)),
      )
    );
    Alcotest.(
      check(
        list(string),
        "kept local names rather than colliding",
        SlideDeck.names(deck),
        SlideDeck.names(synced),
      )
    );
  });

/* A page hidden with an edit can have its journal read (not yet committed)
   by another tab, or replayed before a guarded chat save commits. Both
   must still let a subsequent program edit on close land. */
let hidden_replay_variants = () => {
  /* Variant 1: reader starts replay, writer edits and closes before commit. */
  DB.run(() => {
    let first = Work.make(3, 2);
    Work.save(first);
    DB.drain();
    let e1 = Work.type_key(Work.act(Move(End), first));
    HazelDB.kv_journal(() => Work.save(e1));
    let page = HazelDB.tab^;
    HazelDB.tab := HazelDB.new_tab();
    DB.load();
    HazelDB.tab := page;
    let e2 = Work.type_key(e1);
    HazelDB.kv_journal(() => Work.save(e2));
    DB.commit();
    DB.crash();
    DB.drain();
    same_slide("second edit after in-flight replay", e2, Work.load());
  });
  /* Variant 2: replay finishes, writer undoes, commits a chat message,
     then edits the program and closes before autosave. */
  DB.run(() => {
    let first = Work.make(3, 2);
    Work.save(first);
    DB.drain();
    let e1 = Work.type_key(Work.act(Move(End), first));
    HazelDB.kv_journal(() => Work.save(e1));
    let page = HazelDB.tab^;
    another_tab(() => same_slide("replayed first edit", e1, Work.load()));
    HazelDB.tab := page;
    let with_chat =
      switch (first.kind) {
      | Code({ editor, agent }) =>
        let agent =
          Agent.Utils.append_message(
            ~chat_id=agent.chat_system.current,
            Message.Utils.mk_agent_message("saved reply", None),
            agent,
          );
        Slide.mk_code(~name=first.name, ~editor, ~agent, ());
      | Drv(_) => assert(false)
      };
    Work.save(with_chat);
    DB.drain();
    let e2 = Work.type_key(Work.type_key(Work.act(Move(End), with_chat)));
    HazelDB.kv_journal(() => Work.save(e2));
    DB.crash();
    DB.drain();
    same_slide("edit after guarded chat commit", e2, Work.load());
  });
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
      "syncing committed names skips key collisions",
      `Quick,
      sync_names_key_collision,
    ),
    Alcotest.test_case(
      "hidden edits survive in-flight replay and guarded chat commits",
      `Quick,
      hidden_replay_variants,
    ),
  ]
  @ history
  @ DeckHistory.examples
  @ DeckHistory.law,
);
