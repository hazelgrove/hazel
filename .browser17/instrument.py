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
