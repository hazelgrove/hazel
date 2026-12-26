open Web;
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

let roster_case = (~leave=false, delete) =>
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
    let next = {
      ...Work.type_key(current),
      name: current.name,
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
          Haz3lcore.PersistentZipper.to_string(
            editor.editor.editor.state.zipper,
          )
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

let tests = (
  "SlideTabs",
  [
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
      "both tabs add slides, then the first keeps editing", `Quick, () =>
      roster_case(false)
    ),
    Alcotest.test_case(
      "edit after the other tab deletes the slide", `Quick, () =>
      roster_case(true)
    ),
  ],
);
