"""Instrument a disposable release build. All conditions share one bundle."""
from pathlib import Path

def change(path, edits):
    p = Path(path)
    s = p.read_text()
    for before, after in edits:
        assert s.count(before) == 1, before
        s = s.replace(before, after)
    p.write_text(s)

change('src/web/app/History.re', [
    ('module Update = {', '''let mark = (k: int) => {
  let _ = Js_of_ocaml.Js.Unsafe.fun_call(Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__edit || function(){}"), [|Js_of_ocaml.Js.Unsafe.inject(k)|]);
  ();
};
module Update = {'''),
    ('| Globals(Undo) =>', '| Globals(Undo) => mark(1);'),
    ('| Globals(Redo) =>', '| Globals(Redo) => mark(2);'),
    ('if (current.historic) {','if (current.historic) {mark(0);')])


change("src/web/Main.re",[("        let measured = editor.syntax.measured;", """        Js.Unsafe.set(Js.Unsafe.global, "__readEditor", Js.wrap_callback(() => {
          let source = zipper |> Haz3lcore.Zipper.zip
            |> Haz3lcore.Printer.of_segment(~holes="?", ~refractors=[]);
          Js.string(source);
        }));
        let measured = editor.syntax.measured;""")])
change("src/web/view/TutorialMode.re",[("               ~statics_mode,", """               ~statics_mode,
               ~compositional=(Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__ds ? 1 : 0"): bool),""")])
change("src/web/app/editors/code/CodeWithStatics.re",[
("        PerfMetrics.time_statics(() =>","""        let now: float = Js_of_ocaml.Js.Unsafe.fun_call(Js_of_ocaml.Js.Unsafe.js_expr("(()=>performance.now())"),[||]);
        let answer = PerfMetrics.time_statics(() =>"""),
("        )\n      };\n    let needs_refresh =", """        );
        let _ = Js_of_ocaml.Js.Unsafe.fun_call(
          Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__done || function(){}"),
          [|Js_of_ocaml.Js.Unsafe.inject(now),Js_of_ocaml.Js.Unsafe.inject(compositional)|]);
        answer
      };
    let needs_refresh =""")])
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
