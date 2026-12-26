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
  List.iter(["missing", "damaged", "backup"], ~f=damage =>
    DB.run(() => {
      Work.save(Work.make(3, 2));
      DB.drain();
      DB.js(
        {|
        (function(kind) {
          const key = [...disk.keys()].find(k => k.startsWith('item:') && disk.get(k).includes('let x1 ='));
          if(!key) throw Error("middle item");
          const body = disk.get(key);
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
          "let x0 = 0 in",
          String.equal(damage, "backup") ? "let x1 = x0 + 1 in" : "¿",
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
    let read = () =>
      HazelDB.kv_load_all(~unreferenced=SlideStore.unreferenced_items, _ =>
        ()
      );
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
  ]
  @ history,
);
