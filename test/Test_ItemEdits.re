open Alcotest;
open Haz3lcore;
open Language;
module P = ItemProgram;

/* After an edit of whole items, statics item by item is what it is from
   nothing, and what the whole program's is.

   - every small program with every edit of an item, there and back;
   - every kind of edit with every way a use can reach what it changes.

   The programs define types, types hidden in signatures and values in
   modules, and use them through modules, other names for modules, and
   functions on modules (ItemProgram). */

let settings = CoreSettings.on;

let statics = (~prev=?, ~root, seg): DefStatics.t =>
  DefStatics.calc(~settings, ~prev?, MakeTerm.semantic_term(~root, seg));

let agrees = (~what: unit => string, ~prev=?, t: DefStatics.t): unit =>
  switch (
    DefStaticsCheck.delta_diffs(~settings, ~prev?, t)
    @ DefStaticsCheck.divergences(~settings, ~cold=false, t)
    @ Test_DefStaticsReads.named_aliases(t)
  ) {
  | [] => ()
  | diffs =>
    fail(what() ++ "\n" ++ String.concat(~sep="\n", List.take(diffs, 6)))
  };

type trial = {
  ids: Stdlib.Hashtbl.t(string, Id.t),
  program: P.t,
  base: DefStatics.t,
};

let segment = (~ids, p: P.t): Segment.t =>
  switch (P.segment(~ids, p)) {
  | Some(seg) => seg
  | None => fail("not read as written:\n" ++ P.text(p))
  };

let trial = (p: P.t): trial => {
  let ids = Stdlib.Hashtbl.create(64);
  let base = statics(~root=p.root, segment(~ids, p));
  agrees(~what=() => P.text(p), base);
  {
    ids,
    program: p,
    base,
  };
};

/* the edit [e], and back, as undo does: a use of a name deleted finds it
   again */
let try_edit = ({ ids, program: p, base }: trial, e: P.edit): trial => {
  let p' = Lazy.force(e.after);
  let root = p.root;
  let told = (a, b, ()) =>
    e.kind ++ "\n" ++ P.text(a) ++ "\n=>\n" ++ P.text(b);
  let there = statics(~prev=base, ~root, segment(~ids, p'));
  agrees(~what=told(p, p'), ~prev=base, there);
  let back = statics(~prev=there, ~root, segment(~ids, p));
  agrees(~what=told(p', p), ~prev=there, back);
  {
    ids,
    program: p',
    base: there,
  };
};

/* unfinished edits take the typed parser, ten times as slow: on one
   program in ten */
let edits = (~nth, p: P.t): list(P.edit) =>
  List.filter(P.edits(p), ~f=e =>
    nth mod 10 == 0 || !String.is_prefix(e.kind, ~prefix="unfinished")
  );

/* every edit of every [stride]th program of [size] items, from [from] on */
let every_edit = (~root: Sort.t=Exp, ~stride=1, ~from=0, size, ()) => {
  let n = ref(0);
  P.iter_programs(
    ~root,
    ~size,
    p => {
      incr(n);
      if (n^ mod stride == from) {
        let t = trial(p);
        List.iter(edits(~nth=n^ / stride, p), ~f=e =>
          ignore(try_edit(t, e): trial)
        );
      };
    },
  );
  check(bool, "some programs", true, n^ >= stride);
};

/* every [stride]th edit after every edit */
let every_pair = (~stride, ~from=0, size, ()) => {
  let n = ref(0);
  P.iter_programs(
    ~root=Exp,
    ~size,
    p => {
      let t = lazy(trial(p));
      List.iter(
        edits(~nth=1, p),
        ~f=e => {
          let t = lazy(try_edit(Lazy.force(t), e));
          List.iter(
            edits(~nth=1, Lazy.force(e.after)),
            ~f=e => {
              incr(n);
              if (n^ mod stride == from) {
                ignore(try_edit(Lazy.force(t), e): trial);
              };
            },
          );
        },
      );
    },
  );
  check(bool, "some pairs", true, n^ >= stride);
};

/* ---- every way to reach what an edit changes ---- */

let program = (seed: int): P.t => {
  let rand = Stdlib.Random.State.make([|seed|]);
  let picks =
    List.init(2 + seed mod 5, ~f=_ => Stdlib.Random.State.bits(rand));
  P.random(~root=seed mod 4 == 0 ? Mod : Exp, picks);
};

/* between them these programs have every pair of a kind of edit and a way
   that 6,000 have */
let every_way_seeds = [
  3849,
  462,
  1814,
  4609,
  5844,
  1299,
  4803,
  83,
  5083,
  503,
  539,
  640,
  1241,
  718,
  923,
  1129,
  1154,
  1851,
  194,
  606,
  2839,
  4532,
  5907,
];
let every_way_pairs = 392;

/* each pair once; fails if a change to the generator loses one */
let every_way = () => {
  let tried = Stdlib.Hashtbl.create(512);
  List.iter(
    every_way_seeds,
    ~f=seed => {
      let p = program(seed);
      let g = P.graph(p);
      let t = lazy(trial(p));
      List.iter(
        P.edits(p),
        ~f=e => {
          let pairs = P.cells(g, e);
          if (!List.for_all(pairs, ~f=Stdlib.Hashtbl.mem(tried))) {
            ignore(try_edit(Lazy.force(t), e): trial);
            List.iter(pairs, ~f=c => Stdlib.Hashtbl.replace(tried, c, ()));
          };
        },
      );
    },
  );
  check(int, "pairs", every_way_pairs, Stdlib.Hashtbl.length(tried));
};

/* two modules that hide a type, a name for the first by every form of
   binding, and a value of the name at the type of each: which module a name
   stands for reaches its uses */
let every_name = (~stride=1, ~from=0, ~kinds, ()) => {
  let n = ref(0);
  let item = (uid, node): P.item => {
    uid,
    gap: Whole,
    node,
  };
  let hidden: P.ty = Sg([SHide("T"), SLet("x", Name("T"))]);
  let module_ = (uid, name, t, value): P.item =>
    item(
      uid,
      Module(
        name,
        Some(hidden),
        Body([
          item(uid + 1, Type("T", Base(t))),
          item(uid + 2, Let("x", None, Lit(value))),
        ]),
      ),
    );
  let at = (t: string): option(P.ty) => Some(Path([t], "T"));
  let by_name = (name): list(P.item) =>
    List.map(["M", "N"], ~f=m =>
      item(8, Let("y", at(m), Get([name], "x")))
    );
  let forms: list((option(P.item), list(P.item))) =
    [
      (Some(item(7, Let("n", None, Var("M")))), by_name("n")),
      (Some(item(7, Module("B", None, Var("M")))), by_name("B")),
    ]
    @ List.concat_map(P.holders, ~f=how =>
        [
          (Some(item(7, Let("n", None, Tupled("M", how)))), by_name("n")),
          (
            Some(
              item(
                7,
                Let(
                  "n",
                  Some(
                    Sg([
                      SType("T", Path(["M"], "T")),
                      SLet("x", Name("T")),
                    ]),
                  ),
                  Tupled("M", how),
                ),
              ),
            ),
            by_name("n"),
          ),
          (
            None,
            List.map(["M", "N"], ~f=m =>
              item(8, Let("y", at(m), Arm("M", how)))
            ),
          ),
        ]
      );
  List.iter(forms, ~f=((name, uses)) =>
    List.iter(
      uses,
      ~f=use => {
        let p: P.t = {
          root: Exp,
          items:
            [module_(1, "M", "Int", "1"), module_(4, "N", "Bool", "true")]
            @ Option.to_list(name)
            @ [use],
          tail: Var("y"),
        };
        let t = trial(p);
        List.iter(
          List.filter(edits(~nth=1, p), ~f=e => kinds(e.kind)),
          ~f=e => {
            incr(n);
            if (n^ mod stride == from) {
              ignore(try_edit(t, e): trial);
            };
          },
        );
      },
    )
  );
};

/* which module it is, and what of it is hidden */
let of_the_module = kind =>
  List.mem(
    [
      "change the module in a let",
      "change module",
      "change type",
      "signature: show type member",
      "remove signature",
    ],
    kind,
    ~equal=String.equal,
  );

/* ITEM_EDITS=stride,from runs that part of the programs instead */
let part =
  switch (
    Option.map(
      Stdlib.Sys.getenv_opt("ITEM_EDITS"),
      ~f=String.split(~on=','),
    )
  ) {
  | Some([stride, from]) =>
    Some((Int.of_string(stride), Int.of_string(from)))
  | Some(_)
  | None => None
  };
let some = (~stride, f, ()) => {
  let (stride, from) = Option.value(part, ~default=(stride, 0));
  f(~stride, ~from, ());
};

let tests = (
  "ItemEdits",
  [
    test_case(
      "every edit of a module of one member",
      `Slow,
      every_edit(~root=Mod, 1),
    ),
    test_case(
      "every kind of edit, each way a use reaches it",
      `Quick,
      every_way,
    ),
    test_case(
      "another name for a module, and which module it is",
      `Quick,
      every_name(~kinds=of_the_module),
    ),
    test_case("every edit of a program of one item", `Quick, every_edit(1)),
    test_case(
      "every edit of programs of two items",
      `Slow,
      some(~stride=10, (~stride, ~from) => every_edit(~stride, ~from, 2)),
    ),
    test_case(
      "every edit after every edit of a program of one item",
      `Slow,
      some(~stride=20, (~stride, ~from) => every_pair(~stride, ~from, 1)),
    ),
    test_case(
      "every edit around another name for a module",
      `Slow,
      some(~stride=4, (~stride, ~from) =>
        every_name(~stride, ~from, ~kinds=_ => true)
      ),
    ),
    test_case(
      "every edit of some programs of three items",
      `Slow,
      some(~stride=1999, (~stride, ~from) => every_edit(~stride, ~from, 3)),
    ),
  ],
);
