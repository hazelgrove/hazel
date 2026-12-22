/* The client's half of the eval request in pieces (EvalPieces): a program's
   pieces cut from its DefStatics items, each encoded once and kept while its
   item stands. A program DefStatics didn't analyze, or whose pieces don't
   account for every entry exactly once, goes as one piece. */
open Language;

/* The program [statics] elaborated, as pieces, its eval info projected for
   [targets] as EvalInfo.of_info_map does. */
let program:
  (~probe_all: bool, ~targets: Sample.targets, Haz3lcore.CachedStatics.t) =>
  EvalPieces.program;

/* For tests: the keys the last program encoded, and why it went whole. */
let encoded: ref(list(EvalPieces.key));
let went_whole: ref(option(string));
