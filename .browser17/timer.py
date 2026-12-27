"""Use exactly one release bundle. Uninstrumented clients keep the stock delay."""
from pathlib import Path
p=Path('src/web/app/editors/code/CodeWithStatics.re')
s=p.read_text()
old="Js_of_ocaml.Js.float(debounce_ms),"
assert s.count(old)==1
p.write_text(s.replace(old, """{
              let ms: float = Js_of_ocaml.Js.Unsafe.fun_call(
                Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__nextDelay || (function(){return 225})"),
                [||],
              );
              Js_of_ocaml.Js.float(ms);
            },"""))
