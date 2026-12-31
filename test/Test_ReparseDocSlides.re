/* Load-path fidelity for every SHIPPED slide, through the real slide
 * registry (Init.startup — Datasheet, persistence wrappers and all,
 * which the raw-file corpus scans can't see): the load path reproduces
 * the committed text up to one final newline and both parses must
 * read the same term. */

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
      let z = PersistentZipper.from_backup_text(text, ~root=Exp);
      check(
        string,
        name ++ ": load path reproduces the committed text",
        Util.StringUtil.strip_final_newline(text),
        MarkerParse.to_text(z),
      );
      switch (
        FastParse.of_text(
          ~materialize=Triggers.invoked_projector,
          ~collect_refractors=true,
          ~root=Exp,
          String.strip(text),
        ),
        Parser.to_segment(~root=Exp, ParsedCorpus.normalize(text)),
      ) {
      | (None, None)
      | (None, Some(_)) => fail(name ++ ": slide did not fast-parse")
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
            MakeTerm.go(fast_segment).term,
            MakeTerm.go(reparsed_segment).term,
          ),
        )
      };
    },
  );
};

/* Compare with the files, so omitting or duplicating a registry entry fails. */
let sorted = List.sort(~compare=String.compare);
let documentation_sources = () => {
  let docs = ParsedCorpus.find_hz(SlideChecks.programs("docs"));
  let expected =
    List.map(docs, ~f=file =>
      In_channel.read_all(file) |> Util.StringUtil.unix_linebreaks
    );
  let actual =
    List.filter_map(doc_slides, ~f=((name, slide)) =>
      String.equal(name, "B2T2 / Datasheet")
        ? None : Some(slide.editor.zipper.backup_text)
    );
  check(
    int,
    "one generated Datasheet",
    1,
    List.length(doc_slides) - List.length(actual),
  );
  check(
    bool,
    "each documentation source reaches startup once",
    true,
    List.equal(String.equal, sorted(expected), sorted(actual)),
  );
};

let tutorial_sources = () => {
  let root = SlideChecks.programs("tutorial");
  let files =
    Stdlib.Sys.readdir(root)
    |> Array.to_list
    |> List.filter(~f=Filename.check_suffix(_, ".hzt"));
  check(
    list(string),
    "all tutorial sources",
    sorted(files),
    sorted(List.map(Tutorialslides.Slides.all, ~f=fst)),
  );
  List.iter(Tutorialslides.Slides.all, ~f=((name, raw)) =>
    check(
      string,
      name,
      In_channel.read_all(Filename.concat(root, name)),
      raw,
    )
  );
};

let tests = [
  (
    "DocSlides.Registry",
    [
      test_case(
        "all documentation sources are registered",
        `Quick,
        documentation_sources,
      ),
      test_case(
        "all lesson sources are registered",
        `Quick,
        tutorial_sources,
      ),
    ],
  ),
  (
    "DocSlides.ReparseBackuptext",
    List.map(~f=doc_slide_reparses, doc_slides),
  ),
];
