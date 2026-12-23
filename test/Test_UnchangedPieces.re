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
          check(bool, src, true, phys_equal(sibs, Siblings.remold(sibs, Exp)));
        },
      [
        "let a = 1 in let b = (2, [3]) in a + b",
        "f(x); # a comment #\ncase x | 1 => 2 end; -x",
        "1 +",
      ],
    )
  ),
  test_case("a remold at another sort returns the new pieces", `Quick, () => {
    let (pre, suf) = siblings("(Int, Bool)");
    let got = Siblings.remold((pre, suf), Typ);
    check(bool, "remolded", false, phys_equal(got, (pre, suf)));
    check(
      bool,
      "as the whole segment does",
      true,
      Segment.equal(Segment.remold(pre @ suf, Typ), Siblings.zip(got)),
    );
  }),
];

let tests = ("UnchangedPieces", remold_tests);
