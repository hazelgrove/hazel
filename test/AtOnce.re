open Haz3lcore;

/* A program, read at once, as a paste or a slide is, and not typed one character
   after another (Parser.to_zipper), which takes most of the time of a test that
   is about types or evaluation: quadratic in the length of the text.
   Both read alike (Test_FastParse, Test_FastParseCorpus, Test_MenhirFuzz), but
   for a `?` that is a type pattern, as in `poly ? -> Int`: read at once it is a
   hole left open. What cannot be read at once, as one with a syntax error, is
   typed. */
let zipper_at = (~root, text: string): Zipper.t =>
  switch (
    FastParse.parsed_of_text(
      ~materialize=Triggers.invoked_projector,
      ~collect_refractors=true,
      ~root,
      text,
    )
  ) {
  | Ok({ segment, _ }) => Zipper.unzip(segment)
  | Error(_) =>
    switch (Parser.to_zipper(text, ~root)) {
    | Some(z) => z
    | None =>
      Alcotest.fail("Failed to parse " ++ Sort.show(root) ++ ": " ++ text)
    }
  };

let zipper = zipper_at(~root=Exp);

/* Printers need the written layout as well as the provenance of
   incomplete syntax. The parse for statics omits that layout. */
let written = seg => {
  let result = CanonicalCompletion.for_make_term(seg);
  let masks = CanonicalCompletion.masks_of_records(result.shard_records);
  MakeTerm.go_impl(~masks, result.completed_seg).term;
};

let written_exp = text => written(Zipper.unselect_and_zip(zipper(text)));

let exp_and_segment = (text: string): (Language.Exp.t, Segment.t) => {
  let z = zipper(text);
  let seg = Zipper.unselect_and_zip(z);
  (written(seg), seg);
};

/* The term of a program read so. */
let exp = (text: string): Language.Exp.t =>
  MakeTerm.from_zip_for_sem(zipper(text), ~root=Exp).term;
