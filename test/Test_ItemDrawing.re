open Haz3lcore;
open Test_ItemCompletionLaw;
open DefinitionExamples;
module Draw = Test_DrawingLaw;
module Fuzz = Test_RoundtripFuzz;

/* Retain the final blank line and put the caret after the program. */
let loaded_at_end = (~root, text) => {
  let z =
    PersistentZipper.parse_text(~root, ~source="item edits", text ++ "\n")
    |> Option.value_exn;
  {
    ...Zipper.unzip(Zipper.zip(z)),
    refractors: z.refractors,
  };
};

let small_programs = (name, programs, load) =>
  Alcotest.test_case(name, `Quick, () =>
    QuickAndSlow.share(~quick=2, ~key=name, programs)
    |> List.iter(~f=((_, text)) =>
         ignore(Draw.refresh(~root=Exp, None, load(text)))
       )
  );

/* A changed operator can keep its id and shift by one or two spaces. */
let operators = ((at_module, op, n)) => {
  let root = at_module ? Sort.Mod : Exp;
  let load = AtOnce.zipper_at(~root);
  let z = load("1 + 2 * 3");
  let t =
    Test_Editing.find_tiles_by_label(
      [op],
      Zipper.zip(load("1 " ++ op ++ " 2")),
    )
    |> List.hd_exn;
  let before = Draw.refresh(~root, None, z);
  let next =
    Zipper.MapPiece.of_segment(
      fun
      | Tile(old) when Tile.has_label(old, ["+"]) =>
        List.init(n, ~f=_ => Piece.Secondary(Secondary.mk_space(Id.mk())))
        @ [
          Tile({
            ...t,
            id: old.id,
          }),
        ]
      | p => [p],
      before.segment,
    );
  let spaces = String.make(n, ' ');
  require(
    "made the chosen change",
    String.equal(Order.print(next), "1 " ++ spaces ++ op ++ " 2 * 3"),
  );
  ignore(Draw.refresh(~root, Some(before), Zipper.unzip(next)));
  true;
};

let grouping =
  QuickAndSlow.law(
    ~quick=2,
    ~count=90,
    "changed operators and shifted whitespace keep the whole grouping",
    QCheck.(
      triple(
        bool,
        oneof_list(~print=Print.string, ["+", "*", "-", "==", "++", "<"]),
        int_bound(2),
      )
    ),
    operators,
  );

/* Add edits of member boundaries, comments and projector literals to
   the ordinary edits, probes, selections and both kinds of deletion. */
let item_key = n =>
  switch (n mod 20) {
  | 3 => Action.Insert(List.nth_exn(["{", "}", ";", "#"], n / 20 mod 4))
  | 8 =>
    Paste(
      List.nth_exn(
        ["1 + 2", "let y = 2 in\ny", "#note#\n\n", "^^slider(42)"],
        n / 20 mod 4,
      ),
    )
  | _ => Fuzz.wide_action_of(n)
  };

let item_edits = (~root) => {
  let programs = item_programs(~root);
  let actions = ((start, left, ns)) => (
    programs[start],
    left,
    List.map(ns, ~f=item_key),
  );
  let show = case => {
    let (text, left, edits) = actions(case);
    Printf.sprintf(
      "%S, %d tokens left, %s",
      text,
      left,
      String.concat(~sep=", ", List.map(edits, ~f=Action.show)),
    );
  };
  let small =
    QCheck.(
      triple(
        int_bound(5),
        int_bound(4),
        list_size(Gen.int_range(1, 2), int_bound(1000000)),
      )
    );
  (
    QCheck.set_print(show, small),
    QCheck.set_print(show, Fuzz.edits_of(programs)),
    actions,
  );
};

/* At every edit, even a refused one, compare the semantic and
   displayed programs, all their records, the layout and the picture. */
let after_edits = (~root) => {
  let changed = QuickAndSlow.aim(~minimum=100, "edits changing text");
  let (cases, slow_cases, actions) = item_edits(~root);
  let holds = case => {
    let (text, left, edits) = actions(case);
    let z = loaded_at_end(~root, text);
    let at =
      Fn.apply_n_times(
        ~n=left,
        z => perform(~root, z, Move(Local(Left, ByToken))),
        z,
      );
    let step = (state, a) => {
      let (_, s) as next = Draw.step(~root, state, a);
      if (!
            String.equal(
              Order.print(snd(state).segment),
              Order.print(s.segment),
            )) {
        QuickAndSlow.reach(changed);
      };
      next;
    };
    ignore(List.fold(edits, ~init=Draw.follow(~root, at, []), ~f=step));
    true;
  };
  QuickAndSlow.law(
    ~quick=1,
    ~count=250,
    ~parts=12,
    ~slow_cases,
    ~aims=[changed],
    "each edited item agrees with a whole read and drawing at "
    ++ Sort.show(root),
    cases,
    holds,
  );
};

/* A stray closer can take the preceding members into its operand.
   Preserve each earlier pattern through this edit and the next two digits. */
let stray = (~root, example, closer) => {
  let (text, move, keys) = stray_closer(~root, ~closer, example);
  let z = loaded_at_end(~root, text);
  let initial = Draw.follow(~root, z, [move]);
  let (before, _, _, _) = example;
  let anchors =
    List.init(before + 1, ~f=i =>
      Test_Editing.find_tiles_by_label(
        ["v" ++ Int.to_string(i)],
        snd(initial).segment,
      )
      |> List.hd_exn
    );
  let step = (state, key) => {
    let (_, s) as next = Draw.step(~root, state, key);
    require(
      "inserted " ++ Action.show(key),
      !
        String.equal(
          Order.print(s.segment),
          Order.print(snd(state).segment),
        ),
    );
    List.iter(anchors, ~f=(t: Tile.t) =>
      require(
        "kept each earlier pattern",
        phys_equal(
          Id.Map.find_exn(snd(initial).terms, t.id),
          Id.Map.find_exn(s.terms, t.id),
        ),
      )
    );
    next;
  };
  ignore(List.fold(keys, ~init=initial, ~f=step));
};

let strays = (~root) => {
  let cases = n =>
    QCheck.(quad(int_bound(n), int_bound(n), int_bound(8), bool));
  let closers =
    QuickAndSlow.share(~quick=1, ~key=Sort.show(root), [")", "]", "}"]);
  QuickAndSlow.law(
    ~quick=1,
    ~count=30,
    ~slow_cases=cases(3),
    "a stray closer keeps earlier operands at " ++ Sort.show(root),
    cases(0),
    example => {
      List.iter(closers, ~f=stray(~root, example));
      true;
    },
  );
};

let tests = (
  "ItemDrawing",
  [
    small_programs("complete programs", edge_programs, AtOnce.zipper),
    small_programs("unfinished programs", incomplete_programs, text =>
      MarkerParse.of_text(~root=Exp, text) |> Option.value_exn
    ),
  ]
  @ grouping
  @ List.concat_map([Sort.Exp, Mod], ~f=root =>
      strays(~root) @ after_edits(~root)
    ),
);
