open Alcotest;
open Haz3lcore;
open Poly;

/* per-item persistence: exact restore (incomplete tiles and grout
   included), dirty-only writes, cleanup and text recovery */

let mem_store = (): (ItemPersist.store, ref(list((string, string)))) => {
  let tbl: Stdlib.Hashtbl.t(string, string) = Stdlib.Hashtbl.create(16);
  let log = ref([]);
  (
    {
      get: k => Stdlib.Hashtbl.find_opt(tbl, k),
      set: (k, v) => {
        log := [("set", k), ...log^];
        Stdlib.Hashtbl.replace(tbl, k, v);
      },
      remove: k => {
        log := [("remove", k), ...log^];
        Stdlib.Hashtbl.remove(tbl, k);
      },
    },
    log,
  );
};

let sets = log =>
  List.filter(~f=((op, _)) => String.equal(op, "set"), log^) |> List.length;

let doc = "module M = {let a = 1; let b = 2} in\nlet b : Int = M.b + 1 in\nlet c : Int = b * 2 in\nM.a + b + c";
let parse = text =>
  PersistentZipper.from_backup_text(text ++ "\n", ~root=Exp);
let check_zip = (z, restored) =>
  check(
    string,
    "zipper incl ids",
    Sexplib.Sexp.to_string(Zipper.sexp_of_t(z)),
    Sexplib.Sexp.to_string(Zipper.sexp_of_t(restored)),
  );
let round_trip = z => {
  let (store, _) = mem_store();
  let (head, _) = ItemPersist.save(~store, ~prev=None, z);
  let head =
    head
    |> ItemPersist.sexp_of_t
    |> Sexplib.Sexp.to_string
    |> Sexplib.Sexp.of_string
    |> ItemPersist.t_of_sexp;
  let (restored, _) = ItemPersist.load(~store, ~root=Exp, head);
  check_zip(z, restored);
};

/* A move can reassemble equal tiles. The saved bodies should stay
   put when the program does, and the new caret must still load. */
let movement = {
  let unchanged = QuickAndSlow.aim(~minimum=60, "needed no body writes");
  let bodies = (store: ItemPersist.store, head) =>
    List.map(ItemPersist.keys(head), ~f=k =>
      Option.value_exn(store.get(k))
    );
  let programs = [|doc, "let x = ^^fold(1) in\nlet y = (2 + 3) in\nx + y"|];
  QuickAndSlow.law(
    ~quick=4,
    ~count=120,
    ~aims=[unchanged],
    "a move preserves the zipper and reuses unchanged definitions",
    Test_RoundtripFuzz.edits_of(programs),
    case => {
      let (_, z) =
        Test_RoundtripFuzz.(
          edited(programs, ~edit=n => [wide_action_of(n)], case)
        );
      let (store, log) = mem_store();
      let (initial, saved) = ItemPersist.save(~store, ~prev=None, z);
      let before = bodies(store, initial);
      let moved = Test_RoundtripFuzz.apply(z, Move(Start));
      log := [];
      let (head, _) = ItemPersist.save(~store, ~prev=Some(saved), moved);
      /* Even a move can change pieces. A fresh save tells us which
         records actually differ, without consulting the reuse check. */
      let (fresh, _) = mem_store();
      let (full, _) = ItemPersist.save(~store=fresh, ~prev=None, moved);
      let after = bodies(fresh, full);
      let changed =
        List.count(after, ~f=body =>
          !List.mem(before, body, ~equal=String.equal)
        );
      if (Poly.equal(Zipper.zip(z), Zipper.zip(moved))) {
        check(int, "no changed body", 0, changed);
      };
      if (changed == 0) {
        QuickAndSlow.reach(unchanged);
      };
      check(int, "only new bodies written", changed, sets(log));
      check(
        list(string),
        "all bodies match a fresh save",
        after,
        bodies(store, head),
      );
      let (restored, _) = ItemPersist.load(~store, ~root=Exp, head);
      check_zip(moved, restored);
      true;
    },
  );
};

let tests = (
  "ItemPersist",
  [
    test_case(
      "a missing item does not hide its neighbour's backup",
      `Quick,
      () => {
        let (store, _) = mem_store();
        let z = parse("let a = 1 in\nlet b = 2 in\nb");
        let (head, _) = ItemPersist.save(~store, ~prev=None, z);
        let keys = ItemPersist.keys(head);
        store.remove(List.hd_exn(keys));
        let second = List.nth_exn(keys, 1);
        let (_, text) =
          Option.value_exn(
            String.lsplit2(Option.value_exn(store.get(second)), ~on='\n'),
          );
        store.set(second, "(older format)\n" ++ text);
        let (recovered, _) = ItemPersist.load(~store, ~root=Exp, head);
        check(
          string,
          "one hole and the other definition",
          "¿;\nlet b = 2 in\nb",
          PersistentZipper.to_string(recovered),
        );
      },
    ),
    test_case("a detached in shard stays with the following text", `Quick, () => {
      switch (Zipper.zip(parse("let a = 1 in a"))) {
      | [Tile(t), ...tail] =>
        let shard = Tile.shard_of(t, 2);
        check(
          int,
          "no boundary",
          1,
          List.length(Segment.top_items([Tile(shard), ...tail])),
        );
      | _ => fail("expected a let")
      }
    }),
    test_case(
      "incomplete tiles, holes and nested caret",
      `Quick,
      () => {
        round_trip(
          Test_RoundtripFuzz.type_string("incomplete", "let y = (3 + "),
        );
        round_trip(parse("let x = 1 ⧖ 2 in\nx + ¿"));
        let z = Test_Editing.parse_zipper("let a = (1 + (2 * 3¦4)) in a");
        check(
          bool,
          "caret inside tiles",
          true,
          List.length(z.relatives.ancestors) > 1,
        );
        round_trip(z);
      },
    ),
    test_case(
      "selection and suggested buffers",
      `Quick,
      () => {
        round_trip(Test_Editing.parse_zipper("let a = §1234¦ in a"));
        let z = parse(doc);
        round_trip(Test_Editing.perform(z, [Select(All)]));
        let content = Zipper.zip(parse("let a = 1 in a"));
        round_trip(Zipper.set_buffer(z, ~mode=Parsed, ~content));
        let base = parse("let x = 1 in ^^probe(x)");
        let suggested = Zipper.set_buffer(base, ~mode=Parsed, ~content);
        let (store, log) = mem_store();
        let (_, saved) = ItemPersist.save(~store, ~prev=None, base);
        log := [];
        let (head, _) =
          ItemPersist.save(~store, ~prev=Some(saved), suggested);
        check(int, "a suggestion changes no definition", 0, sets(log));
        let (loaded, _) = ItemPersist.load(~store, ~root=Exp, head);
        check_zip(suggested, loaded);
        check(
          string,
          "suggested text stays out of the backup",
          PersistentZipper.to_string(base),
          PersistentZipper.to_string(loaded),
        );
        round_trip(
          Zipper.set_buffer(
            z,
            ~mode=Unparsed,
            ~content=Zipper.zip(parse("suggestion")),
          ),
        );
        round_trip(
          Zipper.set_buffer(
            parse("^^probe(1)"),
            ~mode=Parsed,
            ~content=Zipper.zip(parse("x + 42")),
          ),
        );
      },
    ),
    test_case(
      "fold, slider and configured probe",
      `Quick,
      () => {
        let z =
          parse(
            "let a = ^^fold(1) in\nlet b = ^^slider(30) in\n^^probe_table(a + b)",
          );
        check(int, "one manual", 1, List.length(z.refractors.manuals));
        round_trip(z);
      },
    ),
    test_case(
      "one changed definition and one removed",
      `Quick,
      () => {
        let (store, log) = mem_store();
        let z = parse(doc);
        let (head, _) = ItemPersist.save(~store, ~prev=None, z);
        check(int, "one module, two definitions and tail", 4, sets(log));
        let (z, prev) = ItemPersist.load(~store, ~root=Exp, head);
        log := [];
        let (_, prev) = ItemPersist.save(~store, ~prev, z);
        check(int, "hydration keeps sharing", 0, sets(log));
        let copy = Zipper.t_of_sexp(Zipper.sexp_of_t(z));
        let (_, copied) = ItemPersist.save(~store, ~prev=Some(prev), copy);
        check(int, "equal pieces rebuilt with the same ids", 0, sets(log));
        /* Keep the leading id, but replace the ids inside the module. */
        let fresh =
          switch (Zipper.zip(parse(doc))) {
          | [Tile(t), ...rest] =>
            let id = Piece.id(List.hd_exn(Zipper.zip(z)));
            Zipper.unzip([
              Tile({
                ...t,
                id,
              }),
              ...rest,
            ]);
          | _ => assert(false)
          };
        let (head, _) = ItemPersist.save(~store, ~prev=Some(copied), fresh);
        check(int, "the same text with new ids", 4, sets(log));
        let (restored, prev) = ItemPersist.load(~store, ~root=Exp, head);
        check_zip(fresh, restored);
        log := [];
        let items = Segment.top_items(Zipper.zip(restored));
        let items =
          List.mapi(items, ~f=(i, s) =>
            i == 1
              ? [Piece.Secondary(Secondary.mk_space(Id.mk())), ...s] : s
          );
        let next = Zipper.unzip(List.concat(List.tl_exn(items)));
        let (head', _) = ItemPersist.save(~store, ~prev, next);
        check(int, "writes", 1, sets(log));
        check(
          int,
          "two bodies collected",
          2,
          List.length(log^) - sets(log),
        );
        let older = ItemPersist.keys(head);
        List.iter(List.take(older, 2), ~f=key =>
          check(option(string), "discarded", None, store.get(key))
        );
        let (restored, _) = ItemPersist.load(~store, ~root=Exp, head');
        check_zip(next, restored);
        store.remove(List.hd_exn(ItemPersist.keys(head')));
        let (partial, prev) = ItemPersist.load(~store, ~root=Exp, head');
        check(bool, "partial recovery", true, Option.is_none(prev));
        let items = Segment.top_items(Zipper.zip(partial));
        check(
          bool,
          "a hole for the missing item",
          true,
          List.exists(List.hd_exn(items), ~f=Piece.is_grout),
        );
        check(
          bool,
          "intact pieces keep their ids",
          true,
          Poly.equal(
            List.tl_exn(Segment.top_items(Zipper.zip(next))),
            List.tl_exn(items),
          ),
        );
      },
    ),
    test_case(
      "one unreadable body restores all backup text",
      `Quick,
      () => {
        let (store, log) = mem_store();
        let text = "let a = ^^fold(^^probe(1) + 2) in\nlet b = ^^probe_drawer(^^slider(30)) in\na + b\n\n";
        let z = parse(text);
        let (head, saved) = ItemPersist.save(~store, ~prev=None, z);
        let key = List.nth_exn(ItemPersist.keys(head), 1);
        let corrupt = key => {
          let (_, text) =
            Option.value_exn(
              String.lsplit2(Option.value_exn(store.get(key)), ~on='\n'),
            );
          store.set(key, "(older format)\n" ++ text);
        };
        corrupt(key);
        let (backup, prev) = ItemPersist.load(~store, ~root=Exp, head);
        check(bool, "discard stale sharing", true, Option.is_none(prev));
        check(
          string,
          "program and final blank lines",
          text,
          PersistentZipper.to_string(backup),
        );
        log := [];
        let unpinned = Zipper.update_manuals(_ => [], z);
        let (head, _) =
          ItemPersist.save(~store, ~prev=Some(saved), unpinned);
        check(int, "only the two pinned definitions changed", 2, sets(log));
        corrupt(List.last_exn(ItemPersist.keys(head)));
        let (backup, _) = ItemPersist.load(~store, ~root=Exp, head);
        check(
          string,
          "no stale pin",
          PersistentZipper.to_string(unpinned),
          PersistentZipper.to_string(backup),
        );
      },
    ),
    test_case(
      "backup text keeps manual probes on statements before semicolons",
      `Quick,
      () => {
        let (store, _) = mem_store();
        let text = "let f = fun x -> x in\n^^probe(f(1));\n^^probe(test f(2) == 2 end);\n^^probe(f(3))\n";
        let z = parse(text);
        check(int, "three manuals", 3, List.length(z.refractors.manuals));
        let (head, _) = ItemPersist.save(~store, ~prev=None, z);
        let key = List.nth_exn(ItemPersist.keys(head), 1);
        let (_, backup_slice) =
          Option.value_exn(
            String.lsplit2(Option.value_exn(store.get(key)), ~on='\n'),
          );
        store.set(key, "(older format)\n" ++ backup_slice);
        let (backup, prev) = ItemPersist.load(~store, ~root=Exp, head);
        check(bool, "fell back to backup text", true, Option.is_none(prev));
        check(
          string,
          "backup text matches full zipper backup",
          PersistentZipper.to_string(z),
          PersistentZipper.to_string(backup),
        );
      },
    ),
    test_case(
      "top_items splits only at complete in-tiles and semicolons",
      `Quick,
      () => {
        let count_items = z =>
          List.length(Segment.top_items(Zipper.zip(z)));
        check(
          int,
          "unfinished let without in stays one item",
          1,
          count_items(
            Test_RoundtripFuzz.type_string("unfinished_let", "let x = 1"),
          ),
        );
        check(
          int,
          "lone in operand does not split",
          1,
          count_items(Test_RoundtripFuzz.type_string("lone_in", "in + 1")),
        );
        List.iter(
          [
            "let x = 1",
            "type S = Int",
            "theorem t = 1",
            "module M = {let a = 1; let b = 2}",
            "use Int",
            "hide 1",
            "eval 1",
            "pause 1",
            "debug 1",
          ],
          ~f=form =>
          check(int, form, 2, count_items(parse(form ++ " in 1")))
        );
        check(
          int,
          "complete let and semicolon split",
          3,
          count_items(parse("let x = 1 in\nx + 1;\nx + 2")),
        );
      },
    ),
  ]
  @ movement,
);
