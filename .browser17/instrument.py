"""Instrument a disposable release build. All conditions share one bundle."""
from pathlib import Path

def change(path, edits):
    p = Path(path)
    s = p.read_text()
    for before, after in edits:
        assert s.count(before) == 1, before
        s = s.replace(before, after)
    p.write_text(s)

change('src/haz3lcore/derived/CachedStatics.re', [
    ('let last_inits:', '''/* Only ordinary top-level unstitched expressions enter recent. */
let recent: ref(list((Zipper.t, cache_entry))) = ref([]);
let capacity = (): int => Js_of_ocaml.Js.Unsafe.js_expr("(globalThis.__capacity || 0)");
/* Exclude the tutorial and sidebar snippets from timing and eviction. */
let workload = (st: t) => Id.Map.length(st.info_map) > 80;
let observed = (kind: int, st: t) => {
  if (!workload(st)) {st} else {
  let _ = Js_of_ocaml.Js.Unsafe.fun_call(
    Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__stat || function(){}"),
    [|Js_of_ocaml.Js.Unsafe.inject(kind), Js_of_ocaml.Js.Unsafe.inject(List.length(st.error_ids)),
      Js_of_ocaml.Js.Unsafe.inject(List.length(st.warning_ids))|],
  );
  st;
  };
};
let keep = (n, z, e) =>
  recent := [(z, e), ...List.take(List.filter(recent^, ~f=((old, _)) =>
    !phys_equal(old, z)), n - 1)];

let last_inits:'''),
    ('remember(entry(~settings, z, st));', '''let e = entry(~settings, z, st);
    remember(e);
    let n = Int.abs(capacity());
    if (n > 0 && workload(st)) {keep(n, z, e)};'''),
    ('''  settings.statics
    ? init(~settings, ~stitch, ~ctx?, ~is_dynamic_term, ~root, ~ana?, z)
    : empty;''', '''  if (!settings.statics) {empty} else {
    let cap = capacity();
    let found =
      if (cap == 0 || is_dynamic_term || !Sort.equal(root, Sort.Exp)
          || Option.is_some(ctx) || Option.is_some(ana)) {
        None;
      } else {
        List.find(recent^, ~f=((old, e)) =>
          (phys_equal(z, old) && phys_equal(e.settings, settings)
           || cap < 0 && matches(~settings, z, e))
          && phys_equal(stitch(e.statics.term), e.statics.term)
        );
      };
    switch (found) {
    | Some((old, e)) =>
      keep(Int.abs(cap), old, e);
      observed(phys_equal(z, old) ? 1 : 2, e.statics);
    | None =>
      observed(0, init(~settings, ~stitch, ~ctx?, ~is_dynamic_term, ~root, ~ana?, z))
    };
  };''')])

change('src/haz3lcore/derived/CachedStatics.rei', [
    ('let offered:', '''let history_hit: (~settings: Language.CoreSettings.t, Zipper.t) => bool;
let offered:''')])
change('src/haz3lcore/derived/CachedStatics.re', [
    ('let remember = e =>', '''/* This is a scheduling hint only. init still checks the actual
   context, root and stitch function before serving a result. */
let history_hit = (~settings: CoreSettings.t, z) =>
  capacity() < 0 && settings.statics &&
  List.exists(recent^, ~f=((_, e)) => matches(~settings, z, e));
let remember = e =>''')])

change('src/web/app/History.re', [
    ('    Page.Model.keep_environment(~from, state);', '''    let page = Page.Model.keep_environment(~from, state);
    let enabled: bool = Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__fast ? 1 : 0");
    if (enabled) {
      let editor = Page.Update.get_editor(page).editor;
      if (Language.Sort.equal(editor.root, Language.Sort.Exp)
          && Haz3lcore.CachedStatics.history_hit(
               ~settings=page.globals.settings.core, editor.state.zipper)) {
        /* Normal Force consumption also clears an outstanding typing timer. */
        CodeWithStatics.StaticsDebounce.force_on_next := true;
        let _ = Js_of_ocaml.Js.Unsafe.fun_call(
          Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__fastRestore || function(){}"),
          [||],
        );
        ();
      };
    };
    page;'''),
    ('module Update = {', '''let mark = (k: int) => {
  let _ = Js_of_ocaml.Js.Unsafe.fun_call(Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__edit || function(){}"), [|Js_of_ocaml.Js.Unsafe.inject(k)|]);
  ();
};
module Update = {'''),
    ('| Globals(Undo) =>', '| Globals(Undo) => mark(1);'),
    ('| Globals(Redo) =>', '| Globals(Redo) => mark(2);'),
    ('if (current.historic) {','if (current.historic) {mark(0);')])

change('src/web/Main.re', [
    ("  latest_page := Some(model'.model.current.current);", """  latest_page := Some(model'.model.current.current);
  {
    Js_of_ocaml.Js.Unsafe.set(Js_of_ocaml.Js.Unsafe.global, "__readEditor", Js_of_ocaml.Js.wrap_callback(() => {
      let page = Stdlib.Option.get(latest_page^);
      let editor = Page.Update.get_editor(page);
      let source = editor.editor.state.zipper
        |> Haz3lcore.Zipper.zip
        |> Haz3lcore.Printer.of_segment(~holes="?", ~refractors=[]);
      Js_of_ocaml.Js.string(source);
    }));
  };""")])

# A tutorial lesson checks two different programs. Only reuse a hidden answer
# belonging to the restored history cell and the exact two input snapshots.
change('src/haz3lcore/derived/CachedStatics.rei', [
    ('let history_hit:', '''let restoring: ref(bool);
let hidden_answer: t => t;
let can_restore_tests: (Language.CoreSettings.t, Zipper.t, Zipper.t, bool, t) => bool;
let remember_tests: (Language.CoreSettings.t, Zipper.t, Zipper.t, bool, t) => unit;
let history_hit:''')])
change('src/haz3lcore/derived/CachedStatics.re', [
    ('let history_hit =', '''let restoring = ref(false);
let hidden_answer = st => observed(3, st);
let paired: ref(list((cache_entry, cache_entry, bool))) = ref([]);
let paired_enabled = (): bool =>
  Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__paired ? 1 : 0");
let can_restore_tests = (settings, user, tests, wrapper, st: t) =>
  restoring^ && paired_enabled() && Option.is_none(st.catch_up)
  && List.exists(paired^, ~f=((a, b, w)) =>
    phys_equal(b.statics.info_map, st.info_map)
    && phys_equal(b.statics.term, st.term)
    && Bool.equal(w, wrapper)
    && matches(~settings, tests, b)
    && matches(~settings, user, a));
let remember_tests = (settings, user, tests, wrapper, st: t) =>
  if (paired_enabled() && workload(st) && Option.is_none(st.catch_up)) {
    /* Both keys certify the same combined result. Bound to three snapshots. */
    let a = entry(~settings, user, st);
    let b = entry(~settings, tests, st);
    let rest = List.filter(paired^, ~f=((_, prev, _)) =>
      !phys_equal(prev.statics.info_map, st.info_map));
    paired := [(a, b, wrapper), ...List.take(rest, 2)];
  };
let history_hit =''')])

change('src/web/Main.re', [
    ('  restart_caret_animation();', '''  Haz3lcore.CachedStatics.restoring := false;
  restart_caret_animation();''')])
change('src/web/app/History.re', [
    ('CodeWithStatics.StaticsDebounce.force_on_next := true;',
     '''Haz3lcore.CachedStatics.restoring := true;
        CodeWithStatics.StaticsDebounce.force_on_next := true;''')])

for path in ['code/CodeSelectable', 'code/CodeEditable', 'code/CodeWithStatics', 'cell/CellEditor']:
    change('src/web/app/editors/' + path + '.rei', [
        ('~statics_mode: StaticsMode.t=?,', '''~statics_mode: StaticsMode.t=?,
      ~reuse_tests: bool=?,''')])
change('src/web/app/editors/cell/CellEditor.re', [
    ('~statics_mode=StaticsMode.Normal,', '''~statics_mode=StaticsMode.Normal,
        ~reuse_tests=false,'''),
    ('        ~statics_mode,', '''        ~statics_mode,
        ~reuse_tests,''')])
change('src/web/app/editors/code/CodeWithStatics.re', [
    ('~statics_mode: StaticsMode.t=Normal,', '''~statics_mode: StaticsMode.t=Normal,
        ~reuse_tests=false,'''),
    ('        ? do_init(editor)\n', '''        ? (reuse_tests && !probes_differ(editor.state.zipper, statics)
            ? CachedStatics.hidden_answer(statics) : do_init(editor))\n''')])

change('src/web/view/TutorialMode.re', [
    ('    let stitched_elabs = Tutorial.stitch_term(model.editors);',
     '''    let user = model.editors.your_impl.state.zipper;
    let tests = model.editors.hidden_tests.tests.state.zipper;
    let wrapper = model.editors.wrapper;
    let reuse =
      statics_mode == StaticsMode.Force
      && CachedStatics.can_restore_tests(
           settings, user, tests, wrapper, model.cells.hidden_tests.editor.statics);
    let stitched_elabs = Tutorial.stitch_term(model.editors);'''),
    ('               ~statics_mode,', '''               ~statics_mode,
               ~reuse_tests=(pos == Tutorial.HiddenTests && reuse),'''),
    ('    EvalRequest.request(', '''    if (statics_mode == StaticsMode.Force) {
      CachedStatics.remember_tests(
        settings, user, tests, wrapper, cells.hidden_tests.editor.statics);
    };
    EvalRequest.request(''')])

# Measure the two editor cells together. Ancillary views can also call init,
# including on worker updates, and need not run in the same order.
change('src/web/view/TutorialMode.re', [
    ('    EvalRequest.request(', '''    if (statics_mode == StaticsMode.Force) {
      let hidden = cells.hidden_tests.editor.statics;
      let user_result = cells.user_impl.editor.statics;
      let count = xs => Js_of_ocaml.Js.Unsafe.inject(Stdlib.List.length(xs));
      let _ = Js_of_ocaml.Js.Unsafe.fun_call(
        Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__refresh || function(){}"),
        [|count(hidden.error_ids), count(hidden.warning_ids),
          count(user_result.error_ids), count(user_result.warning_ids)|],
      );
      ();
    };
    EvalRequest.request(''')])
