/* Load-path fidelity for every SHIPPED slide, through the real slide
 * registry (Init.startup — Datasheet, persistence wrappers and all,
 * which the raw-file corpus scans can't see): the load path reproduces
 * the committed text byte-for-byte, and when the fast path succeeds it
 * reads the same term as the typing parse. */

open Web;
open Alcotest;
open Haz3lcore;

let doc_slides: list((string, CellEditor.Model.persistent)) =
  snd(Lazy.force(Init.startup).documentation);

let doc_slide_reparses = ((name, slide: CellEditor.Model.persistent)) => {
  test_case(
    name,
    `Slow,
    () => {
      /* All shipped slides are text-backed (committed .hz): no stored
         sexp, and structural segment equality would be the wrong bar
         anyway — projector MODELS embed freshly-minted ids per
         materialization. The meaningful contract is text-level. */
      let text = slide.editor.zipper.backup_text;
      let z =
        PersistentZipper.from_backup_text(text, ~root=slide.editor.root);
      check(
        string,
        name ++ ": load path reproduces the committed text",
        String.strip(text),
        String.strip(MarkerParse.to_text(z)),
      );
      switch (
        FastParse.of_text(
          ~materialize=Triggers.invoked_projector,
          ~collect_refractors=true,
          ~root=slide.editor.root,
          String.strip(text),
        ),
        ParsedCorpus.to_segment(~root=slide.editor.root, text),
      ) {
      | (None, _) => () /* fallback slide (menhir gap): fidelity checked above */
      | (Some(_), None) =>
        Alcotest.fail("Failed to parse segment from slide backup text")
      | (Some(fast_segment), Some(reparsed_segment)) =>
        check(
          bool,
          name ++ ": fast and typing parses read the same term",
          true,
          Language.Equality.(
            equality({
              ...syntactic_settings,
              ignore_parens: false,
            }).
              exp
          )(
            MakeTerm.go_at((slide.editor.root, fast_segment)).term,
            MakeTerm.go_at((slide.editor.root, reparsed_segment)).term,
          ),
        )
      };
    },
  );
};

let tests = [
  (
    "DocSlides.ReparseBackuptext",
    List.map(~f=doc_slide_reparses, doc_slides),
  ),
];
