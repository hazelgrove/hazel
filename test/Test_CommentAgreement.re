open Haz3lcore;
open Test_MenhirFuzz;

/* All of these are in the grammar. Agreement by giving up would miss
   precisely the error that made loading fall back to simulated typing. */
let tests = (
  "Parser Agreement: Comments",
  QuickAndSlow.law(
    ~quick=12,
    ~count=100,
    "The code around a comment survives in every reader",
    CommentExamples.arb,
    ((text, code)) => {
      let expected = Option.value_exn(menhir_parse(code));
      let check = (which, parsed) =>
        Option.exists(parsed, ~f=equal_terms(expected))
        || QCheck.Test.fail_reportf(
             "%s read %S as %s",
             which,
             text,
             Option.value_map(parsed, ~default="no program", ~f=print_core),
           );
      let term = seg => MakeTerm.go(seg).term;
      check("editor", make_term_parse(text))
      && check(
           "editor cut at each possible blank",
           Option.map(
             Parser.to_segment(text, ~min_segment_size=1, ~root=Exp),
             ~f=term,
           ),
         )
      && check("Menhir", menhir_parse(text))
      && check(
           "fast",
           Option.map(FastParse.of_text(~root=Exp, text), ~f=term),
         );
    },
  ),
);
