open Haz3lcore;
open Language;

/* The grammar draws expressions and declarations. Put them where edits
   have neighbours on both sides, with and without the closing delimiters. */
let surround = (~root: Sort.t, n, exp) => {
  let e = Exp.map_term(~f_exp=QCheck_Util.strip_error_hole, exp);
  let members =
    "let x = ("
    ++ QCheck_Util.show_core_exp(e)
    ++ "); module N = {let y = x; test x == y end}";
  let m = "module M : { let x : Int } = {" ++ members;
  /* Editing the later member can change the first declaration
     even when the intervening expression is untouched. */
  let forward = "type A=B; " ++ members ++ "; type B=Int; let y:A=1";
  switch (root, n mod 5) {
  | (Mod, 4) => OutlineHarness.seg(~root, forward)
  | (_, 4) => OutlineHarness.seg("module M={" ++ forward ++ "} in M.y")
  | (Mod, 0) =>
    switch (QCheck_Util.editable_segment(e)) {
    | [Tile({ form: Compound(ModBody), children: [body], _ })] => body
    | _ => OutlineHarness.seg(~root, QCheck_Util.show_core_exp(e))
    }
  | (Mod, 1) => OutlineHarness.seg(~root, m)
  | (Mod, _) => OutlineHarness.seg(~root, members)
  | (_, 0) => QCheck_Util.editable_segment(e)
  | (_, 1) => OutlineHarness.seg(m)
  | (_, 2) => OutlineHarness.seg(m ++ "} in M.N.y")
  | _ =>
    OutlineHarness.seg(
      "let a = 0 in\nlet b = (" ++ QCheck_Util.show_core_exp(e) ++ ") in\nb",
    )
  };
};

let expressions = (~size, ~fuel) => {
  let exp = items => QCheck_Util.arb_exp_full(~items, ~size, ~fuel, ());
  QCheck.oneof([exp(true), exp(false)])
  |> QCheck.set_print(QCheck_Util.show_core_exp);
};

/* AST.gen_full builds the whole tree of choices the first time it is
   used. Keep two levels in quick tests and three for every full draw.
   Both use the same surrounding items, unfinished forms and actions. */
let histories = (~root, shape, speed) => {
  let fuel =
    switch (speed) {
    | `Quick => 2
    | `Slow => 4
    };
  open QCheck;
  let draw =
    pair(
      expressions(~size=5, ~fuel),
      Test_RoundtripFuzz.edits_of([|
        "raw",
        "unclosed",
        "module",
        "bindings",
        "forward",
      |]),
    );
  let print = ((s, left, actions)) =>
    Printf.sprintf(
      "%s\n%d tokens left, %s",
      OutlineHarness.text(s),
      left,
      String.concat(~sep=", ", List.map(actions, ~f=Action.show)),
    );
  map(
    ((e, (n, left, ns))) =>
      (
        surround(~root, shape(n), e),
        left,
        List.map(ns, ~f=i => Test_RoundtripFuzz.wide_action_of(i)),
      ),
    draw,
  )
  |> set_print(print);
};
let edits = (~root, speed) => histories(~root, Fn.id, speed);
let in_module = speed => histories(~root=Exp, _ => 2, speed);
let start = (seg, left) =>
  Fn.apply_n_times(
    ~n=left,
    z => Option.value(Move.by_token(Left, z), ~default=z),
    Move.to_end(Zipper.unzip(seg)),
  );

/* Both endpoints are offsets into 1234. At either end delete inward
   so the edit always changes the value. */
let number_selection =
  QCheck.(triple(int_bound(4), int_bound(4), int_bound(3)));
let number_edit = (focus, op): Action.t =>
  switch (op) {
  | 0 => Insert("8")
  | 1 => Paste("56")
  | 2 => Destruct(Local(focus == 0 ? Right : Left, ByChar))
  | _ => Destruct(Local(focus == 4 ? Left : Right, ByChar))
  };
