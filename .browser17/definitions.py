"""Extract the existing Hazel let-definition rule at the pinned upstream revision.
Apply only to the release experiment's disposable checkout.
"""
from pathlib import Path

def patch(path, old, new):
    p = Path(path)
    s = p.read_text()
    assert s.count(old) == 1, old
    p.write_text(s.replace(old, new))

patch("src/language/dune", "(libraries core util variantslib)", "(libraries core util variantslib adapton)")
path="src/language/statics/Statics.re"
src=Path(path).read_text()
start=src.index('      /* `let x : a -> a =')
stop=src.index('      let (body, body_elab, m) = go(~ctx=p_ana_ctx',start)
rule=src[start:stop]
assert rule.count('let (def, def_elab, p_ana_ctx, m, ty_p_ana)')==1
result="(p, def, def_elab, p_ana_ctx, m, ty_p_ana, is_rec)"
# No changed suffix in the memo key. The original checker still consumes
# the body co-context for the binder, warnings, fixpoint and final let node.
branch="""      let """+result+""" =
        if (definition_lane^ == 0 || only_type || inside_definition^) {
"""+rule+"""          """+result+""";
        } else {
          incr(definition_requests);
          let name = Adapton.Symbol.text(
            (definition_lane^ == 1 ? "user-" : "tests-") ++ Id.to_string(Exp.rep_id(uexp))
          );
          inside_definition := true;
          Stdlib.Fun.protect(
            ~finally=() => inside_definition := false,
            () => Adapton.memo(name, analyze_definition,
              (p, def, ancestors_inclusive, ctx, probe_ids, is_in_filter, m)),
          );
        };
"""
# Keep the same defaults as go and binder_info. go_def always overrides
# scope and own_tvars. An ignored type-only child never enters this path.
binder=src[src.index('  let binder_info = (~is_synswitch'):src.index('  /* A value where a tuple of one label')]
assert binder.count('let binder_info')==1
fn="""
and analyze_definition =
    ((p: Pat.t, def: Exp.t, ancestors_inclusive, ctx: Ctx.t, probe_ids, is_in_filter, m: Map.t)) => {
  incr(definition_runs);
  let only_type = false;
  let go = (~own_tvars, ~scope, ~ctx=ctx, ~ana=syn, ~only_type=only_type, e, m) =>
    uexp_to_info_map(
      ~ctx, ~ana, ~is_in_filter, ~only_type, ~ancestors=ancestors_inclusive,
      ~probe_ids, ~own_tvars, ~scope, e, m,
    );
"""+binder+rule+"  "+result+""";
}
"""
# A separate lane for each tutorial cell keeps auxiliary work out of the
# experiment. Disable nested memos within a definition and preserve both
# full-program cache hits and the upstream signed-zero recomputation path.
controls="""
let definition_requests = ref(0);
let definition_runs = ref(0);
let definition_lane = ref(0);
let inside_definition = ref(false);
let definition_ready = ref(false);
let with_definition_lane = (lane, f) => {
  if (lane != 0 && !definition_ready^) {
    Adapton.set_mode(Timing);
    definition_ready := true;
  };
  let previous = definition_lane^;
  definition_lane := lane;
  Stdlib.Fun.protect(~finally=() => definition_lane := previous, f);
};

"""
patch(path,rule,branch)
patch(path,"let rec any_to_info_map =",controls+"let rec any_to_info_map =")
patch(path,"and uexp_to_info_map =",fn+"and uexp_to_info_map =")
patch(path,"      let (m, elab) = mk_uncached((ana, ctx, e, probe_ids));",
"""      let (m, elab) =
        definition_lane^ != 0 && FloatLitBits.has_signed_zero(bits)
        ? with_definition_lane(0, () => mk_uncached((ana, ctx, e, probe_ids)))
        : mk_uncached((ana, ctx, e, probe_ids));""")
patch(path,"              let (m, elab) = mk_uncached((ana, ctx, exp, probe_ids));",
"""              let (m, elab) =
                with_definition_lane(0, () => mk_uncached((ana, ctx, exp, probe_ids)));""")
with Path(path+'i').open('a') as f:
    f.write("""
let definition_requests: ref(int);
let definition_runs: ref(int);
let with_definition_lane: (int, unit => 'a) => 'a;
""")

view="src/web/view/TutorialMode.re"
patch(view,"    let stitched_elabs = Tutorial.stitch_term(model.editors);",
"""    let enabled: bool = Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__definitions ? 1 : 0");
    Language.Statics.definition_requests := 0;
    Language.Statics.definition_runs := 0;
    let stitched_elabs = Tutorial.stitch_term(model.editors);""")
patch(view, """          {
            editor: {
              editor,""", """          CellEditor.Model.{
            editor: {
              editor,""")
patch(view,"          |> CellEditor.Update.calculate(",
"""          |> (cell_input => Language.Statics.with_definition_lane(
              enabled ? (pos == Tutorial.HiddenTests ? 2 : 1) : 0,
              () => CellEditor.Update.calculate(""")
patch(view,"               term\n             ),","""               term,
               cell_input,
             ))),""")
patch(view, "count(user_result.warning_ids)|]", """count(user_result.warning_ids),
          Js_of_ocaml.Js.Unsafe.inject(Language.Statics.definition_requests^),
          Js_of_ocaml.Js.Unsafe.inject(Language.Statics.definition_runs^)|]""")

# Record only Statics.mk intervals. The two rAF endpoints still include
# typing delay, building terms, evaluating the editor, and scheduling paint.
patch('src/haz3lcore/derived/CachedStatics.re',
    '    Statics.mk(~ana?, ~probe_ids, settings, ctx_init, term);',
    """    {
      let start = Js_of_ocaml.Js.Unsafe.fun_call(
        Js_of_ocaml.Js.Unsafe.js_expr("(function(){return performance.now()})"), [||]);
      let answer = Statics.mk(~ana?, ~probe_ids, settings, ctx_init, term);
      let _ = Js_of_ocaml.Js.Unsafe.fun_call(
        Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__mk || function(){}"),
        [|Js_of_ocaml.Js.Unsafe.inject(start)|]);
      answer;
    };""")
