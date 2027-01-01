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
