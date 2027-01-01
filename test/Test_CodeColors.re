/* Which tokens the code view colors as code of the wrong sort for their
   place. */

open Alcotest;
open Haz3lcore;
module H = Virtual_dom_test_helpers.Node_helpers;

let misplaced = (text: string): list(string) => {
  let z =
    Test_Editing.(string_to_ltr_actions(text) |> perform(Zipper.init()));
  let { segment, measured, shape_map, refractor_rows, term_data, _ }: CachedSyntax.t =
    CachedSyntax.init(z);
  Web.Code.view(
    ~measured,
    ~settings=Web.Settings.Model.init,
    ~shape_map,
    ~refractor_rows,
    ~font_metrics=Web.FontMetrics.init,
    ~term_data,
    ~buffer_ids=[],
    segment,
  )
  |> List.concat_map(~f=node =>
       H.select(
         H.unsafe_convert_exn(Virtual_dom.Vdom.Node.span([node])),
         ~selector=".sort-inconsistent",
       )
     )
  |> List.map(~f=H.inner_text);
};

let nothing_misplaced = (text): test_case(_) =>
  test_case("nothing misplaced in " ++ text, `Quick, () =>
    check(list(string), text, [], misplaced(text))
  );

/* A hole stands for code of any sort. */
let holes = [
  /* As an item, or as a name */
  "{ let x = 1; ? }",
  "{ let x = 1; ?? }",
  "let m : { ? } = { let x = 1 } in m",
  "let m : { ?? } = { let x = 1 } in m",
  "module ? = { let x = 1 } in 1",
  "module ?? = { let x = 1 } in 1",
  /* What an operator applies to */
  "{ ? + 1 }",
  "{ ? : Int }",
  "{ ? : { let x : Int } }",
  "{ ?(1) }",
  /* In a derivation */
  "of_alfa_exp ? end",
  "of_alfa_pat ? end",
  "of_ctx ? end",
];

/* An expression is an item of a module. */
let expression_items = ["{ 1 }", "{ let x = 1; x + 2 }", "{ f(1) }"];

let tests = (
  "CodeColors",
  List.map(holes @ expression_items, ~f=nothing_misplaced)
  @ [
    test_case("an expression is misplaced in a signature", `Quick, () =>
      check(list(string), "1 : { 2 }", ["2"], misplaced("1 : { 2 }"))
    ),
    test_case(
      "Go to definition marks only names that lead to a declaration",
      `Quick,
      () => {
        let source = "module M = { type T = Int let x = 1 } in let p : (a=Int) = (a=1) in let t : M.T = M.x in (p.a, int_mod(3, 2), (a=1).a)";
        let z = Option.value_exn(Parser.to_zipper(~root=Exp, source));
        let statics =
          CachedStatics.init(
            ~settings=Language.CoreSettings.on,
            ~is_dynamic_term=false,
            ~stitch=Fun.id,
            ~root=Exp,
            z,
          );
        let model =
          Web.CodeWithStatics.Model.mk(
            ~statics,
            Editor.Model.mk(~root=Exp, z),
          );
        let refs = show_refs =>
          Web.CodeWithStatics.View.view(
            ~globals=Web.Globals.Model.init(),
            ~show_refs,
            model,
          )
          |> H.unsafe_convert_exn
          |> H.select(~selector=".token.ref")
          |> List.map(~f=H.inner_text);
        check(
          list(string),
          source,
          ["M", "T", "M", "x", "p", "a"],
          refs(true),
        );
        check(list(string), "without the modifier", [], refs(false));
      },
    ),
    test_case(
      "a quoted label wears the Label class even when molded as Exp",
      `Quick,
      () => {
        let token_node = (token: string, sort: Sort.t) =>
          Web.Code.of_delim'((
            token,
            1,
            sort,
            true,
            false,
            true,
            false,
            false,
            Web.FontMetrics.init,
          ))
          |> H.unsafe_convert_exn;
        let quoted = token_node("`a`", Exp);
        check(
          bool,
          "`a` at Exp has Label class",
          true,
          H.has_class(quoted, ~cls=Sort.class_of(Label)),
        );
        check(
          bool,
          "`a` at Exp does not have Exp class",
          false,
          H.has_class(quoted, ~cls=Sort.class_of(Exp)),
        );
        let var = token_node("a", Exp);
        check(
          bool,
          "a at Exp has Exp class",
          true,
          H.has_class(var, ~cls=Sort.class_of(Exp)),
        );
      },
    ),
  ],
);
