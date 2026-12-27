"""Add an optional definition memo to #2469 without changing the timer or undo."""
from modular import change
from pathlib import Path
change("src/language/dune",[("(libraries core util variantslib)", "(libraries core util variantslib adapton)")])
path="src/language/statics/Statics.re"
src=Path(path).read_text()
def extract(start,end):
    i=src.index(start)
    return src[i:src.index(end,i)]
go=extract("  let go =\n      (\n        ~ctx=ctx,","  let map_m_go =")
binding=extract("  let let_binding =","  /* The binding completed")
alias=extract("  let alias_binding =","  /* Analyze an expression in label")
controls="""
let ready37 = ref(false);
let memo_lane = ref(0);
let requests37 = ref(0);
let runs37 = ref(0);
let with_lane37 = (lane, f) => {
  if (lane != 0 && !ready37^) {
    Adapton.set_mode(Timing);
    ready37 := true;
  };
  let old = memo_lane^;
  memo_lane := lane;
  Stdlib.Fun.protect(~finally=() => memo_lane := old, f);
};
let reuse37 = (prefix, id, f, arg) => {
  incr(requests37);
  let key = Adapton.Symbol.text(prefix ++ Int.to_string(memo_lane^) ++ "-" ++ Id.to_string(id));
  with_lane37(0, () => Adapton.memo(key, f, arg));
};
"""
helpers="""
and memo_binding37 = ((ctx, ancestors_inclusive, probe_ids, is_in_filter, binder, def, m)) => {
  incr(runs37);
"""+go+binding+"""
  let_binding(~ctx, binder, def, m);
}
and memo_alias37 = ((ctx, ancestors_inclusive, bound, name, utyp, m)) => {
  incr(runs37);
"""+alias+"""
  alias_binding(~ctx, bound, name, utyp, m);
}
"""
change(path,[
("let rec any_to_info_map =",controls+"let rec any_to_info_map ="),
("and uexp_to_info_map =",helpers+"and uexp_to_info_map ="),
("let (b, m) = let_binding(~ctx, binder, def, m);","""let (b, m) =
        memo_lane^ == 0 ? let_binding(~ctx, binder, def, m)
        : reuse37("val", Exp.rep_id(uexp), memo_binding37,
           (ctx, ancestors_inclusive, probe_ids, is_in_filter, binder, def, m));"""),
("let (a, m) = alias_binding(~ctx, bound, name, utyp, m);","""let (a, m) =
          memo_lane^ == 0 ? alias_binding(~ctx, bound, name, utyp, m)
          : reuse37("ty", Exp.rep_id(uexp), memo_alias37,
            (ctx, ancestors_inclusive, bound, name, utyp, m));""")])
if Path(path+'i').exists():
    with open(path+'i','a') as out:
        out.write("""
let with_lane37: (int, unit => 'a) => 'a;
let requests37: ref(int);
let runs37: ref(int);
""")
change("src/web/view/TutorialMode.re",[
("    let stitched_elabs = Tutorial.stitch_term(model.editors);","""    let enabled: bool = Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__memo37 ? 1 : 0");
    Language.Statics.requests37 := 0;
    Language.Statics.runs37 := 0;
    let stitched_elabs = Tutorial.stitch_term(model.editors);"""),
("          {\n            editor: {\n              editor,","""          Language.Statics.with_lane37(enabled ? (pos == Tutorial.HiddenTests ? 2 : 1) : 0, () => {
          {
            editor: {
              editor,"""),
("               term\n             ),","               term\n             );\n          }),"),
("count(user_result.warning_ids)|]", """count(user_result.warning_ids),
          Js_of_ocaml.Js.Unsafe.inject(Language.Statics.requests37^),
          Js_of_ocaml.Js.Unsafe.inject(Language.Statics.runs37^)|]""")])
