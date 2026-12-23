open Alcotest;
open Haz3lcore;

/* What an edit leaves alone costs nothing again, and gives the same answer */

let siblings = (src): Siblings.t => {
  let seg = Option.value_exn(CorpusUtil.typed_seg(~root=Exp, src));
  List.split_n(seg, List.length(seg) / 2);
};

let remold_tests = [
  test_case("a remold that changes nothing returns its siblings", `Quick, () =>
    List.iter(
      ~f=
        src => {
          let sibs = siblings(src);
          check(
            bool,
            src,
            true,
            phys_equal(sibs, Siblings.remold(sibs, Exp)),
          );
        },
      [
        "let a = 1 in let b = (2, [3]) in a + b",
        "f(x); # a comment #\ncase x | 1 => 2 end; -x",
        "1 +",
      ],
    )
  ),
  test_case(
    "a remold at another sort returns the new pieces",
    `Quick,
    () => {
      let (pre, suf) = siblings("(Int, Bool)");
      let got = Siblings.remold((pre, suf), Typ);
      check(bool, "remolded", false, phys_equal(got, (pre, suf)));
      check(
        bool,
        "as the whole segment does",
        true,
        Segment.equal(Segment.remold(pre @ suf, Typ), Siblings.zip(got)),
      );
    },
  ),
];

/* typed and deleted key by key, so that pieces lose and gain delimiters
   while their neighbors stay */
let missing_test =
  test_case(
    "missing delimiters: from the pieces before, as from a fresh walk",
    `Quick,
    () => {
      let type_ = s =>
        s
        |> String.to_list
        |> List.map(~f=c => Action.Insert(String.make(1, c)));
      let keys =
        type_("(1, [2; let a = (3 in case a | 1 => (4; 5) end; [6")
        @ List.init(24, ~f=_ => Action.Destruct(Local(Left, ByChar)))
        @ type_("))] + 7)");
      let ids = List.map(~f=(t: Tile.t) => (Id.to_string(t.id), t.shards));
      let seen = ref(0);
      List.fold_left(
        ~f=
          (z, key) => {
            let z =
              Test_Editing.perform(
                ~settings=Test_Editing.default_settings,
                z,
                [key],
              );
            let seg = Zipper.unselect_and_zip(z);
            let fresh = Segment.incomplete_tiles_deep(seg);
            seen := seen^ + List.length(fresh);
            check(
              list(pair(string, list(int))),
              "incomplete tiles",
              ids(fresh),
              ids(Segment.incomplete_tiles_incr(seg)),
            );
            check(
              list(pair(string, list(int))),
              "missing delimiters",
              ids(Segment.global_missing_shards(seg)),
              ids(Segment.global_missing_shards_incr(seg)),
            );
            z;
          },
        ~init=Zipper.init(),
        keys,
      )
      |> ignore;
      check(bool, "some were incomplete", true, seen^ > 50);
    },
  );

let tests = ("UnchangedPieces", remold_tests @ [missing_test]);
