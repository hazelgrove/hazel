# Performance Measurement Report

## Ordinary 400-line Keystroke Benchmark (`ord400.re`)

Every PR is measured on the same ordinary 400-line Hazel program (a sum type with `case`, a labeled tuple type with field accesses, a float literal, helper functions, and 390 `let` bindings), typing one digit (`Insert("1")`) right after `1000` on line 199, counting both the editor edit+statics+syntax update (`edit`) and incremental re-evaluation (`reeval`) with V8 precise block coverage (`bench/scaling/count_work.js`, `--profile release`), run twice in separate fresh Node processes to verify exactness.

```reason
(* bench_ord/dune *)
(rule (alias default) (action (progn)))
(executable
 (name ord400)
 (libraries editorWork haz3lcore js_of_ocaml)
 (modes js)
 (js_of_ocaml (link_flags (:standard --no-source-map))))
```

```reason
(* bench_ord/ord400.re *)
open Haz3lcore;
open Language;

let settings = EditorWork.settings;
let take_work = (): float =>
  Js_of_ocaml.Js.Unsafe.(fun_call(js_expr("takeWork"), [||]));
let count = (run: unit => 'a): ('a, float) => {
  let result = run();
  (result, take_work());
};
let skip_uncounted = (): unit => ignore(take_work());

let statics_of = (z: Zipper.t): CachedStatics.t =>
  CachedStatics.init(
    ~settings,
    ~is_dynamic_term=false,
    ~stitch=Fun.id,
    ~root=Exp,
    z,
  );
let calculate = (~is_edited, statics, model) =>
  Editor.Update.calculate(
    ~settings,
    ~autoprobe_mode=Off,
    ~is_edited,
    statics,
    Id.Map.empty,
    model,
  );
let update = (action: Action.t, statics, model) =>
  switch (
    Editor.Update.update(~settings, action, statics, Id.Map.empty, model)
  ) {
  | Ok(model) => model
  | Error(e) => failwith("ord400: " ++ Action.Failure.show(e))
  };

let point_after = (~sub: string, text: string): Util.Point.t => {
  let len = String.length(sub);
  let rec find = i =>
    if (i + len > String.length(text)) {
      failwith("ord400: substring not found: " ++ sub);
    } else if (String.sub(text, i, len) == sub) {
      i + len;
    } else {
      find(i + 1);
    };
  let before = String.sub(text, 0, find(0));
  let lines = String.split_on_char('\n', before);
  let row = List.length(lines) - 1;
  Util.Point.mk(~row, ~col=String.length(List.nth(lines, row)));
};

let with_caret_at =
    (point: Util.Point.t, measured: Measured.t, zipper: Zipper.t): Zipper.t => {
  let ends_there = (shards: Measured.Shards.t) =>
    switch (shards) {
    | [(_, { last, _ })] => Util.Point.equals(last, point)
    | []
    | [_, _, ..._] => false
    };
  let jumped = {
    open Util.OptUtil.Syntax;
    let* (id, _) =
      List.find_opt(
        ((_, shards)) => ends_there(shards),
        Id.Map.to_alist(measured.tiles),
      );
    Move.jump_to_side_of_id(Right, zipper, id);
  };
  switch (jumped) {
  | Some(zipper) => zipper
  | None => failwith("ord400: nothing ends at caret point")
  };
};

let ordinary_400 = (): string => {
  let header =
    "type Shape = + Circle(Int) + Rect(Int, Int) in\n"
    ++ "let area : Shape -> Int = fun s ->\n"
    ++ "  case s\n"
    ++ "  | Circle(r) => r * r * 3\n"
    ++ "  | Rect(w, h) => w * h\n"
    ++ "  end in\n"
    ++ "type Item = (price=Int, count=Int) in\n"
    ++ "let tax : Float = 1.05 in\n"
    ++ "let cost : Item -> Int = fun it -> it.price * it.count in\n";
  let buf = Stdlib.Buffer.create(16384);
  Stdlib.Buffer.add_string(buf, header);
  for (i in 0 to 188) {
    let line =
      if (i == 0) {
        "let x0 = area(Circle(2)) + cost((price=10, count=2)) in\n";
      } else if (i mod 10 == 0) {
        Printf.sprintf("let x%d = x%d + area(Rect(%d, 3)) in\n", i, i - 1, i mod 7 + 1);
      } else if (i mod 10 == 5) {
        Printf.sprintf("let x%d = x%d + cost((price=%d, count=2)) in\n", i, i - 1, i mod 11 + 1);
      } else {
        Printf.sprintf("let x%d = x%d + %d in\n", i, i - 1, i mod 5 + 1);
      };
    Stdlib.Buffer.add_string(buf, line);
  };
  Stdlib.Buffer.add_string(buf, "let mid = x188 + 1000 in\n");
  for (i in 0 to 199) {
    let line =
      if (i == 0) {
        "let y0 = mid + 1 in\n";
      } else if (i mod 10 == 0) {
        Printf.sprintf("let y%d = y%d + area(Circle(%d)) in\n", i, i - 1, i mod 5 + 1);
      } else if (i mod 10 == 5) {
        Printf.sprintf("let y%d = y%d + cost((price=%d, count=3)) in\n", i, i - 1, i mod 9 + 1);
      } else {
        Printf.sprintf("let y%d = y%d + %d in\n", i, i - 1, i mod 4 + 1);
      };
    Stdlib.Buffer.add_string(buf, line);
  };
  Stdlib.Buffer.add_string(buf, "y199 + 0");
  Stdlib.Buffer.contents(buf);
};

let () = {
  let warm_z = EditorWork.zipper_of("let w = 1 in w + 1");
  let warm_st = statics_of(warm_z);
  ignore(Evaluator.evaluate(~eval_info=StandaloneProgram.eval_info(warm_st.info_map), ~env=Builtins.env_init, warm_st.elaborated));
  ignore(EditorWork.syntax(warm_z, warm_st));
  let text = ordinary_400();
  let lines = List.length(String.split_on_char('\n', text));
  let z = EditorWork.zipper_of(text);
  let st = statics_of(z);
  if (List.length(st.error_ids) != 0) { failwith("static errors before edit"); };
  let eval_info = StandaloneProgram.eval_info(st.info_map);
  let (_, state) = Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, st.elaborated);
  let syn = EditorWork.syntax(z, st);
  let caret = point_after(~sub="let mid = x188 + 1000", text);
  let model: Editor.Model.t = {
    root: Exp,
    state: { zipper: with_caret_at(caret, syn.measured, z), col_target: None },
    pending_edit: false,
    syntax: syn,
  };
  let model = calculate(~is_edited=false, st, model);
  skip_uncounted();
  let (edited_st, edit_blocks) =
    count(() => {
      let model = update(Insert("1"), st, model);
      let st2 = statics_of(model.state.zipper);
      ignore(calculate(~is_edited=true, st2, model));
      st2;
    });
  if (List.length(edited_st.error_ids) != 0) { failwith("static errors after edit"); };
  let edited_info = StandaloneProgram.eval_info(edited_st.info_map);
  skip_uncounted();
  let (_, reeval_blocks) =
    count(() =>
      Evaluator.evaluate(~prev=state.incr_eval, ~eval_info=edited_info, ~env=Builtins.env_init, edited_st.elaborated)
    );
  Printf.printf("ORD400 lines=%d edit=%.0f reeval=%.0f total=%.0f\n", lines, edit_blocks, reeval_blocks, edit_blocks +. reeval_blocks);
};
```

---

## PR #4123 — Avoid walking the remaining program's free names at every let

- **Claim**: Avoids walking all free names of the remaining body at every `let` during cold evaluation and incremental re-evaluation by storing scopes with name lists and stopping early on dirty reads, reducing quadratic evaluation work to linear in programs where many earlier bindings remain free across later definitions (such as `modules beside each other`, growing with `n`).
- **Commits**:
  - Merge base with `origin/dev`: `92918688c1ad3c01c2bdf2122b52a558a01ee59c`
  - PR head: `5639a37031386bc91b2f4c61b9a88c0f1fe908d7`
- **Commands**:
  - `opam exec --switch=hazel-js-upgrade -- dune build --profile release ./bench/scaling/scaling.bc.js ./bench_ord/ord400.bc.js`
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench/scaling/scaling.bc.js --verbose "modules beside each other"` (run twice on base and twice on head)
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench_ord/ord400.bc.js` (run twice on base and twice on head)
- **Results** (run 1 == run 2 on every measurement):
  - `modules beside each other` (`eval`, V8 blocks):
    - `n=8`: `44,419 -> 34,292` (-22.8%)
    - `n=16`: `93,779 -> 69,934` (-25.4%)
    - `n=32`: `205,714 -> 145,503` (-29.3%)
    - `n=64`: `479,018 -> 300,994` (-37.2%)
    - `n=128`: `1,232,346 -> 629,112` (-48.9%)
    - Growth fit: `n^1.46` -> `n^1.08`.
  - `modules beside each other` (`re-eval`, V8 blocks):
    - `n=8`: `60,788 -> 59,981` (-1.3%)
    - `n=16`: `128,808 -> 126,550` (-1.8%)
    - `n=32`: `284,018 -> 270,830` (-4.6%)
    - `n=64`: `653,870 -> 576,208` (-11.9%)
    - `n=128`: `1,631,898 -> 1,239,867` (-24.0%)
    - Growth fit: `n^1.40` -> `n^1.12`.
  - Ordinary 400-line key (`ord400`):
    - Base: `edit=21,146,445`, `reeval=2,164,629`, `total=23,311,074` (identical across both runs).
    - Head: `edit=21,147,504`, `reeval=2,235,972`, `total=23,383,476` (identical across both runs; `+0.31%` total, `+3.30%` re-eval).
- **Could not measure**: Nothing left unmeasured for #4123.

---

## PR #3991 — Find manual probes by an index of their IDs, not a scan of the list

- **Claim**: Replaces linear scans of `z.refractors.manuals` with a weakly-memoized `Id.Set.t` index in `ZipperBase.has_manual` and `add_manual`, reducing quadratic work to linear when reading or updating zippers with many manual probes (e.g., `n` bindings each wrapped in `^^probe(...)`, growing with `n`).
- **Commits**:
  - Merge base with `origin/dev`: `3f2e3abd536a9f3b49b07cca5365ecef1ccbcf82`
  - PR head: `d5cc1659f8fa47cfd704c36bc38ba12e5a264840`
- **Scratch benchmark (`bench_3991/bench3991.re`)**:
```reason
open Haz3lcore;

let take_work = (): float =>
  Js_of_ocaml.Js.Unsafe.(fun_call(js_expr("takeWork"), [||]));

let probe_text = (~probed, n) => {
  let line = i => {
    let value = string_of_int(1000 + i);
    let rhs = probed ? "^^probe(" ++ value ++ ")" : value;
    Printf.sprintf("let x%d = %s in\n", i, rhs);
  };
  String.concat("", List.init(n, line)) ++ "x0";
};

let measure_read = (~probed, n) => {
  let text = probe_text(~probed, n);
  let tw0 = TypingWork.total^;
  ignore(take_work());
  let z =
    switch (Parser.to_zipper(~root=Exp, text)) {
    | Some(z) => z
    | None => failwith("parse failed")
    };
  let blocks = take_work();
  let tw = TypingWork.total^ - tw0;
  let manuals = List.length(z.refractors.manuals);
  if (probed && manuals != n) {
    failwith(Printf.sprintf("expected %d manuals, got %d", n, manuals));
  };
  (blocks, tw);
};

let () = {
  ignore(measure_read(~probed=true, 2));
  List.iter(
    n => {
      let (bp, tp) = measure_read(~probed=true, n);
      let (bu, tu) = measure_read(~probed=false, n);
      Printf.printf(
        "N=%d probed_blocks=%.0f plain_blocks=%.0f extra_blocks=%.0f probed_tw=%d plain_tw=%d extra_tw=%d\n",
        n, bp, bu, bp -. bu, tp, tu, tp - tu,
      );
    },
    [4, 8, 16, 32, 64, 128, 256],
  );
};
```
- **Commands**:
  - `opam exec --switch=hazel-js-upgrade -- dune build --profile release ./bench_3991/bench3991.bc.js ./bench_ord/ord400.bc.js`
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench_3991/bench3991.bc.js` (twice on base, twice on head)
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench_ord/ord400.bc.js` (twice on base, twice on head)
- **Results** (run 1 == run 2 on every measurement):
  - `Parser.to_zipper` on `n` probed bindings (`probed_blocks`, `extra_blocks = probed - plain`, and `extra_tw = TypingWork`):
    - `n=4`: total `865,080 -> 865,175` (+0.01%), extra `456,003 -> 456,196` (+0.04%), `extra_tw` `4,710 -> 4,636`
    - `n=8`: total `1,740,162 -> 1,738,637` (-0.09%), extra `925,205 -> 923,874` (-0.14%), `extra_tw` `9,804 -> 9,364`
    - `n=16`: total `3,544,380 -> 3,528,454` (-0.45%), extra `1,880,858 -> 1,865,318` (-0.83%), `extra_tw` `20,904 -> 18,820`
    - `n=32`: total `7,231,834 -> 7,135,987` (-1.33%), extra `3,844,786 -> 3,749,709` (-2.47%), `extra_tw` `46,752 -> 37,732`
    - `n=64`: total `14,816,140 -> 14,363,250` (-3.06%), extra `7,983,222 -> 7,531,870` (-5.65%), `extra_tw` `113,040 -> 75,556`
    - `n=128`: total `31,041,173 -> 29,054,698` (-6.40%), extra `17,125,368 -> 15,141,967` (-11.58%), `extra_tw` `303,984 -> 151,204`
    - `n=256`: total `67,365,500 -> 58,989,507` (-12.43%), extra `38,827,764 -> 30,457,917` (-21.56%), `extra_tw` `919,344 -> 302,500`
  - Ordinary 400-line key (`ord400`):
    - Base: `edit=21,146,445`, `reeval=2,306,601`, `total=23,453,046` (identical across both runs).
    - Head: `edit=21,144,919`, `reeval=2,306,601`, `total=23,451,520` (identical across both runs; `-0.01%`).
- **Could not measure**: Nothing left unmeasured for #3991.

---

## PR #3746 — Compare livelits by identity in probe binding contexts

- **Claim**: Extracts probe-context comparison from `Statics.re` into `Ctx.same_entries`, checking `a.size == b.size` before walking entries (claimed constant-time rejection for unequal-size contexts) and comparing `LivelitEntry` by `phys_equal` instead of `Poly.equal` (avoiding an exception on functional values).
- **Commits**:
  - Merge base with `origin/dev`: `3f2e3abd536a9f3b49b07cca5365ecef1ccbcf82`
  - PR head: `90d81eb61a6befa79eece54e80028a48051a9da2`
- **Scratch benchmark (`bench_3746/bench3746.re`)**:
```reason
open Haz3lcore;

let take_work = (): float =>
  Js_of_ocaml.Js.Unsafe.(fun_call(js_expr("takeWork"), [||]));

let statics_of = (z: Zipper.t): CachedStatics.t =>
  CachedStatics.init(
    ~settings=EditorWork.settings,
    ~is_dynamic_term=false,
    ~stitch=Fun.id,
    ~root=Exp,
    z,
  );

let ann_rec_program = (n: int): string => {
  let buf = Stdlib.Buffer.create(n * 64);
  for (i in 0 to n - 1) {
    Stdlib.Buffer.add_string(
      buf,
      Printf.sprintf(
        "let f%d : Int -> Int = fun x -> if x == 0 then 0 else f%d(x - 1) in\n",
        i, i,
      ),
    );
  };
  Stdlib.Buffer.add_string(buf, Printf.sprintf("f%d(1)", n - 1));
  Stdlib.Buffer.contents(buf);
};

let measure_statics = (label, text) => {
  let z = EditorWork.zipper_of(text);
  ignore(take_work());
  let st = statics_of(z);
  let blocks = take_work();
  Printf.printf("%s blocks=%.0f errors=%d\n", label, blocks, List.length(st.error_ids));
};

let () = {
  ignore(statics_of(EditorWork.zipper_of("let w = 1 in w + 1")));
  List.iter(
    n => measure_statics(Printf.sprintf("ann_rec_%d", n), ann_rec_program(n)),
    [50, 100],
  );
};
```
  (Also tested unannotated recursive `rec_50`/`rec_100`, `?`-annotated `same_50`/`same_100`, and shadowed `shadow_50`/`shadow_100`.)
- **Commands**:
  - `opam exec --switch=hazel-js-upgrade -- dune build --profile release ./bench_3746/bench3746.bc.js ./bench_ord/ord400.bc.js ./bench/scaling/scaling.bc.js`
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench_3746/bench3746.bc.js` (twice on base, twice on head)
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench_ord/ord400.bc.js` (twice on base, twice on head)
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench/scaling/scaling.bc.js --list` (on head: passed `Comparing unequal context sizes`)
- **Results** (run 1 == run 2 on every measurement):
  - Annotated recursive functions forcing `Ctx.same_entries` (`ann_rec`):
    - `n=50`: `4,900,723 -> 4,900,723` (`0.0%`)
    - `n=100`: `10,059,501 -> 10,059,501` (`0.0%`)
  - Unannotated recursive (`rec`), `?`-annotated (`same`), shadowed (`shadow`) at `n=50` / `n=100`:
    - `rec_50`: `5,343,426 -> 5,343,426`; `rec_100`: `10,902,949 -> 10,902,949` (`0.0%`)
    - `same_50`: `3,957,550 -> 3,957,550`; `same_100`: `7,882,161 -> 7,882,161` (`0.0%`)
    - `shadow_50`: `3,449,156 -> 3,449,156`; `shadow_100`: `6,945,545 -> 6,945,545` (`0.0%`)
  - Ordinary 400-line key (`ord400`):
    - Base (`3f2e3abd53`): `edit=21,146,445`, `reeval=2,306,601`, `total=23,453,046` (identical across both runs).
    - Head (`90d81eb61a`): `edit=21,146,445`, `reeval=2,306,601`, `total=23,453,046` (identical across both runs; `0.0%`).
- **Could not measure**: The PR's own `unequal_context_work` in `scaling.re` cannot run on the merge base because `Ctx.same_entries` did not exist there and `Poly.equal` on `LivelitEntry` raises `Invalid_argument("compare: functional value")`. In real Hazel programs, `onto` and `probe_ctx` never share an identical prefix of unequal length because each pattern binder carries a fresh `Id.t`.

---

## PR #4041 — Use a read-only term fold for incremental cache entries and visible IDs

- **Claim**: Replaces `Exp.map_term` (which allocates rebuilt term nodes) in `IncrEval.copy_descendant_entries` and `visible_ids` with a shared read-only `TermFold` traversal (also used by `FloatLitBits`), eliminating term-node allocation during incremental cache reuse after an edit and cutting re-evaluation block counts across `let100`/`let500`.
- **Commits**:
  - Merge base with `origin/dev`: `3f2e3abd536a9f3b49b07cca5365ecef1ccbcf82`
  - PR head: `664f910553891ffbc24d94a5c1abf87067018bed`
- **Commands**:
  - `opam exec --switch=hazel-js-upgrade -- dune build --profile release ./bench/hazel_bench.bc.js ./test/perf_budgets.bc.js ./bench_ord/ord400.bc.js`
  - `node --stack-size=8192 _build/default/test/perf_budgets.bc.js test -v PerfBudgets 14` (twice on base, twice on head)
  - `node --expose-gc --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench/hazel_bench.bc.js --filter let100 --out ...` (twice on base, twice on head; same for `--filter let500`)
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench_ord/ord400.bc.js` (twice on base, twice on head)
- **Results** (run 1 == run 2 on every measurement):
  - `PerfBudgets 14` (`IdTagged.built` term nodes):
    - `nodes: cold run`: `15,421 -> 15,421` (`0.0%`)
    - `nodes: re-run after an edit`: `204 -> 66` (`-67.6%`)
  - `hazel_bench` (`let100` / `let500`, V8 blocks):
    - `let100/edit/re-eval`: `486,822 -> 463,778` (`-23,044`, `-4.73%`)
    - `let500/edit/re-eval`: `2,787,176 -> 2,665,890` (`-121,286`, `-4.35%`)
    - `let100/cold/statics`: `439,880 -> 447,921` (`+8,041`, `+1.83%`)
    - `let100/edit/statics`: `2,101,363 -> 2,109,408` (`+8,045`, `+0.38%`)
    - `let500/cold/statics`: `2,348,373 -> 2,362,014` (`+13,641`, `+0.58%`)
    - `let500/edit/statics`: `11,075,324 -> 11,088,969` (`+13,645`, `+0.12%`)
    - All other `let100`/`let500` stages (`read`, `makeTerm`, `syntax`, `move/*`, `edit/eval`, `edit/delete`, `edit/insert`): `0` change.
  - Ordinary 400-line key (`ord400`):
    - Base (`3f2e3abd53`): `edit=21,146,445`, `reeval=2,306,601`, `total=23,453,046` (identical across both runs).
    - Head (`664f910553`): `edit=21,169,342` (`+22,897`, `+0.11%`), `reeval=2,218,118` (`-88,483`, `-3.84%`), `total=23,387,460` (`-65,586`, `-0.28%`, identical across both runs).
- **Could not measure**: Nothing left unmeasured for #4041.

---

## PR #3744 — Cache contexts that contribute no float bits to type-checker memoization keys

- **Claim**: Caches walks over typing-context entry lists (`ctx.entries`) that add no floating-point bits or shared-environment entries in `FloatLitBits.ctx`, avoiding re-walking `Builtins.ctx_init` (and other float-free contexts) on every statics memoization key construction (`rich`, `let100`, `let500`).
- **Commits**:
  - Merge base with `origin/dev`: `1914ec3d7c52236072f8565b4eb36690eb072c11`
  - PR head: `4f1adf7c3764f6ab71495f07b6e62927f319034a`
- **Commands**:
  - `opam exec --switch=hazel-js-upgrade -- dune build --profile release ./bench/hazel_bench.bc.js ./bench_ord/ord400.bc.js`
  - `node --expose-gc --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench/hazel_bench.bc.js --filter rich --out ...` (twice on base, twice on head; same for `--filter let100` and `--filter let500`)
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench_ord/ord400.bc.js` (twice on base, twice on head)
- **Results** (run 1 == run 2 on every measurement):
  - `hazel_bench` V8 blocks:
    - `rich/cold/statics`: `180,005 -> 175,642` (`-4,363`, `-2.42%`)
    - `let100/cold/statics`: `344,307 -> 340,913` (`-3,394`, `-0.99%`)
    - `let100/edit/statics`: `4,043,573 -> 4,039,777` (`-3,796`, `-0.09%`)
    - `let500/cold/statics`: `1,906,317 -> 1,902,923` (`-3,394`, `-0.18%`)
    - `let500/edit/statics`: `20,804,810 -> 20,799,414` (`-5,396`, `-0.03%`)
    - `let100/move/statics` and `let500/move/statics`: `0` change.
  - Ordinary 400-line key (`ord400`, using `Editor.Model.mk` for compatibility with `1914ec3d7c`):
    - Base: `edit=32,039,098`, `reeval=2,773,927`, `total=34,813,025` (identical across both runs).
    - Head: `edit=32,034,369` (`-4,729`, `-0.015%`), `reeval=2,773,927`, `total=34,808,296` (`-4,729`, `-0.014%`, identical across both runs).
- **Could not measure**: Nothing left unmeasured for #3744 (note `type-name` did not yet exist in `hazel_bench.re` on base `1914ec3d7c`).

---

## PR #3383 — Coverage checker: share constructor tables by column and collect useful rows once

- **Claim**: Shares constructor tables by column within a pattern-match coverage check and collects useful rows once per submatrix in `Coverage.re`, turning quadratic coverage checking into linear work for `case` expressions over large sum types (`sum type`) and pairs of sum types (`coverage_work`, growing with constructor count `n`).
- **Commits**:
  - Merge base with `origin/dev`: `3f2e3abd536a9f3b49b07cca5365ecef1ccbcf82`
  - PR head: `942eaeba7537343268eab043c3f386d57a303052`
- **Scratch benchmark (`bench_3383/bench3383.re`, running PR #3383's `coverage_work` on both base and head)**:
```reason
open Language;

let take_work = (): float =>
  Js_of_ocaml.Js.Unsafe.(fun_call(js_expr("takeWork"), [||]));

let coverage_work = n => {
  let names = List.init(n, i => "C" ++ string_of_int(i));
  let arg = Some(Typ.temp(Atom(Bool)));
  let variant = c =>
    ConstructorMap.Variant(c, ConstructorMap.empty_variant_ann, arg);
  let sum = Typ.temp(Sum(List.map(variant, names)));
  let pair = Typ.temp(Prod([Unlabeled(sum), Unlabeled(sum)]));
  let arms =
    List.concat_map(
      c => {
        open Coverage.Constraint;
        let arm = b => Tuple([Ap(c, Some(b)), Ap(c, Some(Truth))]);
        [arm(true_), arm(false_)];
      },
      names,
    );
  ignore(take_work());
  ignore(Coverage.check(arms, pair));
  take_work();
};

let () = {
  ignore(coverage_work(2));
  List.iter(
    n => Printf.printf("COV N=%d blocks=%.0f\n", n, coverage_work(n)),
    [4, 8, 16, 32, 64, 128, 256],
  );
};
```
- **Commands**:
  - `opam exec --switch=hazel-js-upgrade -- dune build --profile release ./bench/scaling/scaling.bc.js ./bench_3383/bench3383.bc.js ./bench_ord/ord400.bc.js`
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench/scaling/scaling.bc.js --verbose "sum type"` (twice on base, twice on head)
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench_3383/bench3383.bc.js` (twice on base, twice on head)
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench_ord/ord400.bc.js` (twice on base, twice on head)
- **Results** (run 1 == run 2 on every measurement):
  - `Coverage.check` on pairs of `n`-constructor sums (`bench3383`, V8 blocks):
    - `n=4`: `19,104 -> 14,135` (`-26.0%`)
    - `n=8`: `52,418 -> 31,505` (`-39.9%`)
    - `n=16`: `151,978 -> 71,663` (`-52.8%`)
    - `n=32`: `606,082 -> 162,947` (`-73.1%`)
    - `n=64`: `2,620,056 -> 365,723` (`-86.0%`)
    - `n=128`: `9,258,731 -> 815,196` (`-91.2%`)
    - `n=256`: `45,840,001 -> 1,799,318` (`-96.1%`)
  - `sum type` scaling family (`statics`, V8 blocks):
    - `n=4`: `131,679 -> 130,466` (`-0.9%`)
    - `n=8`: `228,986 -> 223,995` (`-2.2%`)
    - `n=16`: `431,068 -> 420,131` (`-2.5%`)
    - `n=32`: `902,060 -> 840,344` (`-6.8%`)
    - `n=64`: `2,096,764 -> 1,768,551` (`-15.7%`, growth fit `n^1.34 -> n^1.14`)
    - `edit` at `n=64`: `6,344,306 -> 6,015,559` (`-5.2%`)
  - Ordinary 400-line key (`ord400`):
    - Base (`3f2e3abd53`): `edit=21,146,445`, `reeval=2,306,601`, `total=23,453,046` (identical across both runs).
    - Head (`942eaeba75`): `edit=21,146,176` (`-269`), `reeval=2,306,601`, `total=23,452,777` (`-0.001%`, identical across both runs).
- **Could not measure**: Nothing left unmeasured for #3383.

---

## PR #3287 — Splice balanced pastes into open forms and traverse long segments iteratively

- **Claim**: Takes a linear splice path when pasting balanced or comma-separated text into an open list/form (instead of falling back to character-by-character typing) and makes `PrettySegment.prettify`, `Indentation.reindent_segment`, and `Segment.reassemble` linear (and `FastParse`/`SpaceNormalize`/`split_nth_opt` stack-safe) on long lists/segments of size `n`.
- **Commits**:
  - Merge base with `origin/dev`: `8a9b0f27f7a00656d99782090450e284de38d348`
  - PR head: `c81ba21b930016fb7cbf7e58bbc16548ba249b40`
- **Scratch benchmark (`bench_3287/bench3287.re`)**:
```reason
open Haz3lcore;

let take_work = (): float =>
  Js_of_ocaml.Js.Unsafe.(fun_call(js_expr("takeWork"), [||]));

let settings = EditorWork.settings;
let comma_items = n => String.concat(", ", List.init(n, string_of_int));
let fast_parse = text =>
  switch (FastParse.of_text(~root=Exp, text)) {
  | Some(seg) => seg
  | None => failwith("fast_parse failed")
  };

let measure_paste_open = n => {
  let z =
    switch (Parser.to_zipper(~root=Exp, "let xs = [")) {
    | Some(z) => z
    | None => failwith("open list parse failed")
    };
  let text = comma_items(n);
  let st = CachedStatics.empty;
  let syn = CachedSyntax.init(z);
  ignore(take_work());
  let res =
    Perform.go(
      ~settings, ~statics=st, ~syntax=syn, ~root=Exp,
      Paste(text), { zipper: z, col_target: None },
    );
  let blocks = take_work();
  switch (res) {
  | Ok(_) => blocks
  | Error(_) => failwith("paste failed")
  };
};

let measure_prettify = n => {
  let seg = fast_parse("[" ++ comma_items(n) ++ "]");
  ignore(take_work());
  ignore(PrettySegment.prettify(~width=80, seg));
  take_work();
};

let measure_reindent = n => {
  let text =
    "[  \n" ++ String.concat(",  \n", List.init(n, string_of_int)) ++ " \n]";
  let seg = fast_parse(text);
  ignore(take_work());
  ignore(Indentation.reindent_segment(seg));
  take_work();
};

let measure_reassemble = n => {
  let text = "[" ++ String.concat("], [", List.init(n, string_of_int)) ++ "]";
  let shards =
    switch (fast_parse("[" ++ text ++ "]")) {
    | [Tile({ children: [items], _ })] =>
      List.concat_map(
        (p: Piece.t) =>
          switch (p) {
          | Tile(t) => Tile.disassemble(t)
          | Grout(_) | Secondary(_) | Projector(_) => [p]
          },
        items,
      )
    | _ => failwith("expected outer list")
    };
  ignore(take_work());
  ignore(Segment.reassemble(shards));
  take_work();
};

let () = {
  ignore(measure_paste_open(2));
  ignore(measure_prettify(2));
  ignore(measure_reindent(2));
  ignore(measure_reassemble(2));
  List.iter(n => Printf.printf("PASTE_OPEN N=%d blocks=%.0f\n", n, measure_paste_open(n)), [4, 8, 16, 32, 64, 128, 256]);
  List.iter(n => Printf.printf("PRETTIFY N=%d blocks=%.0f\n", n, measure_prettify(n)), [64, 128, 256, 512]);
  List.iter(n => Printf.printf("REINDENT N=%d blocks=%.0f\n", n, measure_reindent(n)), [64, 128, 256, 512]);
  List.iter(n => Printf.printf("REASSEMBLE N=%d blocks=%.0f\n", n, measure_reassemble(n)), [64, 128, 256, 512]);
};
```
- **Commands**:
  - `opam exec --switch=hazel-js-upgrade -- dune build --profile release ./bench_3287/bench3287.bc.js ./bench_ord/ord400.bc.js`
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench_3287/bench3287.bc.js` (twice on base, twice on head)
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench_ord/ord400.bc.js` (twice on base, twice on head)
- **Results** (run 1 == run 2 on every measurement):
  - Paste `n` items into open list `let xs = [` (V8 blocks):
    - `n=4`: `281,677 -> 80,809` (`-71.3%`)
    - `n=8`: `849,234 -> 138,176` (`-83.7%`)
    - `n=16`: `3,343,013 -> 254,303` (`-92.4%`)
    - `n=32`: `13,017,363 -> 486,018` (`-96.3%`)
    - `n=64`: `50,041,403 -> 954,728` (`-98.1%`)
    - `n=128`: `213,655,361 -> 1,899,852` (`-99.1%`)
    - `n=256`: `933,871,598 -> 3,821,729` (`-99.6%`)
  - `PrettySegment.prettify(~width=80)` on `[0, ..., n-1]`:
    - `n=64`: `331,983 -> 140,082` (`-57.8%`)
    - `n=128`: `1,052,187 -> 279,382` (`-73.4%`)
    - `n=256`: `3,665,696 -> 562,873` (`-84.6%`)
    - `n=512`: `13,575,855 -> 1,144,821` (`-91.6%`)
  - `Indentation.reindent_segment` on `n`-line list with trailing spaces:
    - `n=64`: `107,833 -> 57,453` (`-46.7%`)
    - `n=128`: `315,232 -> 116,539` (`-63.0%`)
    - `n=256`: `1,026,494 -> 237,262` (`-76.9%`)
    - `n=512`: `3,643,321 -> 492,063` (`-86.5%`)
  - `Segment.reassemble` on `n` sibling lists `[0], ..., [n-1]`:
    - `n=64`: `546,006 -> 67,779` (`-87.6%`)
    - `n=128`: `2,103,738 -> 146,391` (`-93.0%`)
    - `n=256`: `8,254,120 -> 304,639` (`-96.3%`)
    - `n=512`: `32,695,720 -> 633,742` (`-98.1%`)
  - Ordinary 400-line key (`ord400`):
    - Base (`8a9b0f27f7`): `edit=43,485,584`, `reeval=298,842,530`, `total=342,328,114` (identical across both runs).
    - Head (`c81ba21b93`): `edit=43,457,481` (`-28,103`, `-0.06%`), `reeval=298,842,530`, `total=342,300,011` (`-0.01%`, identical across both runs).
- **Could not measure**: Nothing left unmeasured for #3287.

---

## PR #3722 — Reuse completed evaluation work from streamed updates after an edit

- **Claim**: Saves completed entries from streamed evaluation updates in `EvalResult` so editing a program while it is still running reuses already-finished bindings, tightens `WorkerServer.wants_incremental` (requiring `>= 10,000` steps and `>= 20` steps per statics entry, dropping unused caches before marshaling on the client), and throttles/elides redundant stream updates.
- **Commits**:
  - Merge base with `origin/dev`: `3f2e3abd536a9f3b49b07cca5365ecef1ccbcf82`
  - PR head: `5ae2e00bffe6c6f1aaf94f2da27d3cadc8dff3f4`
- **Scratch benchmark (`bench_3722/bench3722.re`)**:
```reason
open Haz3lcore;
open Language;

let take_work = (): float =>
  Js_of_ocaml.Js.Unsafe.(fun_call(js_expr("takeWork"), [||]));

let parse_exp = text =>
  switch (FastParse.of_text(~root=Exp, text)) {
  | Some(seg) => MakeTerm.go(seg).term
  | None => failwith("parse_exp failed")
  };

let replace_int_lit = (~from: int, ~to_: int, exp: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_exp=(continue, e) =>
      switch (e.term) {
      | Atom(Int(n)) when Bigint.equal(n, Bigint.of_int(from)) =>
        { ...e, term: Atom(Int(Bigint.of_int(to_))) }
      | _ => continue(e)
      },
    exp,
  );

let calc = (exp, model) => {
  let settings = { ...CoreSettings.off, statics: true, elaborate: true, dynamics: true };
  let queued = ref(None);
  let st = CachedStatics.init_from_term(~settings, ~is_dynamic_term=false, exp);
  let model =
    Web.EvalResult.Update.calculate(
      ~settings, ~queue_worker=Some(v => queued := Some(v)), ~is_edited=true, st, model,
    );
  (model, queued^);
};

let upd = (action, model) =>
  Web.EvalResult.Update.update(~settings=Web.Settings.Model.init, action, model).model;

let worker_eval_work = (req: WorkerServer.Request.value) => {
  ignore(take_work());
  let res =
    switch (WorkerServer.start_evaluation(req)) {
    | CompletedImmediately(r) => r
    | Yielding(ev) =>
      switch (Evaluator.run_yielding_slice(~step_budget=max_int, ev)) {
      | EvaluationCompleted((result, state)) =>
        Ok((result, EvaluatorState.clear_transient(state)))
      | EvaluationYielded(_) => failwith("worker_eval yielded")
      }
    };
  let blocks = take_work();
  switch (res) {
  | Ok((_, state)) => (blocks, state.step_count, Id.Map.length(state.incr_eval.reused))
  | Error(_) => failwith("worker_eval failed")
  };
};

let measure_mid_run_edit = () => {
  let exp = parse_exp("let fib = fun x -> if x < 1 then 1 else fib(x-1) + fib(x-2) in let a = fib(17) in let b = fib(18) in a + b");
  let edited = replace_int_lit(~from=18, ~to_=1, exp);
  let (page, first_opt) = calc(exp, Web.EvalResult.Model.init);
  let first = Option.get(first_opt);
  let page = page |> upd(StartStreamingEval) |> calc(exp) |> fst;
  let eval = Evaluator.start_yielding_evaluation(~prev=first.prev, ~eval_info=first.eval_info_map, ~env=Builtins.env_init, first.expr);
  let stream =
    switch (Evaluator.run_yielding_slice(~step_budget=1_200_000, eval)) {
    | EvaluationYielded(e) => Evaluator.drain_streaming_outbox(e)
    | EvaluationCompleted(_) => failwith("expected yielding before completion")
    };
  let page = page |> upd(MergeStreamingEval(stream)) |> calc(exp) |> fst;
  let (_, next_opt) = calc(edited, page);
  let next = Option.get(next_opt);
  let (blocks, steps, reused) = worker_eval_work(next);
  Printf.printf("MID_RUN_EDIT blocks=%.0f steps=%d reused=%d prev_entries=%d prev_steps=%d\n",
    blocks, steps, reused, Id.Map.length(next.prev.entries), next.prev.steps);
};

let measure_small_expensive = () => {
  let exp = parse_exp("let fib = fun x -> if x < 1 then 1 else fib(x-1) + fib(x-2) in let a = fib(15) in let b = 1000 in a + b");
  let edited = replace_int_lit(~from=1000, ~to_=2000, exp);
  let (page, first_opt) = calc(exp, Web.EvalResult.Model.init);
  let first = Option.get(first_opt);
  let cold_res =
    switch (WorkerServer.evaluate_sync(first)) {
    | Ok((result, state)) => ProgramResult.ResultOk({ ProgramResult.result, state })
    | Error(_) => failwith("cold failed")
    };
  let page = page |> upd(UpdateResult(cold_res)) |> calc(exp) |> fst;
  let (_, next_opt) = calc(edited, page);
  let next = Option.get(next_opt);
  let (blocks, steps, reused) = worker_eval_work(next);
  Printf.printf("SMALL_EXPENSIVE blocks=%.0f steps=%d reused=%d statics=%d prev_steps=%d\n",
    blocks, steps, reused, Id.Map.length(next.eval_info_map.statics), next.prev.steps);
};

let measure_fast700_worker = () => {
  let exp = parse_exp(EditorWork.let_chain(700));
  let edited = replace_int_lit(~from=0, ~to_=1, exp);
  let (page, first_opt) = calc(exp, Web.EvalResult.Model.init);
  let first = Option.get(first_opt);
  let cold_res =
    switch (WorkerServer.evaluate_sync(first)) {
    | Ok((result, state)) => ProgramResult.ResultOk({ ProgramResult.result, state })
    | Error(_) => failwith("fast700 cold failed")
    };
  let page = page |> upd(UpdateResult(cold_res)) |> calc(exp) |> fst;
  let (_, next_opt) = calc(edited, page);
  let next = Option.get(next_opt);
  let (blocks, steps, reused) = worker_eval_work(next);
  Printf.printf("FAST700_WORKER blocks=%.0f steps=%d reused=%d statics=%d prev_steps=%d\n",
    blocks, steps, reused, Id.Map.length(next.eval_info_map.statics), next.prev.steps);
};

let () = {
  let w = parse_exp("let w = 1 in w + 1");
  let (_, wr) = calc(w, Web.EvalResult.Model.init);
  ignore(WorkerServer.evaluate_sync(Option.get(wr)));
  measure_mid_run_edit();
  measure_small_expensive();
  measure_fast700_worker();
};
```
- **Commands**:
  - `opam exec --switch=hazel-js-upgrade -- dune build --profile release ./bench_3722/bench3722.bc.js ./bench_ord/ord400.bc.js`
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench_3722/bench3722.bc.js` (twice on base, twice on head)
  - `node --stack-size=8192 -r bench/scaling/count_work.js _build/default/bench_ord/ord400.bc.js` (twice on base, twice on head)
- **Results** (run 1 == run 2 on every measurement):
  - `MID_RUN_EDIT` (`fib(17)` streamed before `fib(18)` completes, edit `18 -> 1`):
    - Base: `18,088,211` V8 blocks (`reused=0`, `prev_entries=0`, `prev_steps=0`)
    - Head: `19,705` V8 blocks (`reused=3`, `prev_entries=6`, `prev_steps=133,781`, `-99.89%`)
  - `SMALL_EXPENSIVE` (`fib(15) + 1000`, 27 statics entries, 51,100 steps, edit `1000 -> 2000`):
    - Base: `6,910,862` V8 blocks (`reused=0`)
    - Head: `13,325` V8 blocks (`reused=3`, `-99.81%`)
  - `FAST700_WORKER` (`let_chain(700)`, 2,801 statics entries, 4,201 steps, edit `0 -> 1`):
    - Base: `4,415,467` V8 blocks (`reused=699`)
    - Head: `3,783,773` V8 blocks (`reused=0`, `-14.31%`)
  - Ordinary 400-line key (`ord400`, direct `Evaluator.evaluate(~prev)`):
    - Base (`3f2e3abd53`): `edit=21,146,445`, `reeval=2,306,601`, `total=23,453,046` (identical across both runs).
    - Head (`5ae2e00bff`): `edit=21,146,445`, `reeval=2,315,326` (`+8,725`, `+0.38%`), `total=23,461,771` (`+0.04%`, identical across both runs).
- **Could not measure**: The wall-clock stream-throttling rule (`WorkerServer.stream_is_due`, comparing elapsed evaluation `Time_ns.Span.t` against the previous `postMessage` send duration) depends on wall-clock timing in a live browser worker and cannot be counted deterministically without a clock.
