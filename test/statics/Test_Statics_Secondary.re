/* No elaborated node keeps its secondary: the whitespace and comments
   around it in the source. */
open Alcotest;
open Language;
open Test_Statics_Prelude;

/* The nodes of each sort in a term that have secondary. */
type counts = {
  exp: int,
  pat: int,
  typ: int,
  tpat: int,
  rul: int,
  mod_: int,
  sig_: int,
  mpat: int,
};

let with_secondary = (e: Exp.t): counts => {
  let (exp, pat, typ, tpat, rul, mod_, sig_, mpat) = (
    ref(0),
    ref(0),
    ref(0),
    ref(0),
    ref(0),
    ref(0),
    ref(0),
    ref(0),
  );
  let count = (n, continue, x) => {
    if (IdTagged.has_secondary(x)) {
      incr(n);
    };
    continue(x);
  };
  let _ =
    Exp.map_term(
      ~f_exp=count(exp),
      ~f_pat=count(pat),
      ~f_typ=count(typ),
      ~f_tpat=count(tpat),
      ~f_rul=count(rul),
      ~f_mod=count(mod_),
      ~f_sig=count(sig_),
      ~f_mpat=count(mpat),
      e,
    );
  {
    exp: exp^,
    pat: pat^,
    typ: typ^,
    tpat: tpat^,
    rul: rul^,
    mod_: mod_^,
    sig_: sig_^,
    mpat: mpat^,
  };
};

let total = (c: counts): int =>
  c.exp + c.pat + c.typ + c.tpat + c.rul + c.mod_ + c.sig_ + c.mpat;

let show_counts = (c: counts): string =>
  [
    ("exp", c.exp),
    ("pat", c.pat),
    ("typ", c.typ),
    ("tpat", c.tpat),
    ("rul", c.rul),
    ("mod", c.mod_),
    ("sig", c.sig_),
    ("mpat", c.mpat),
  ]
  |> List.filter(~f=((_, n)) => n > 0)
  |> List.map(~f=((sort, n)) => Printf.sprintf("%s %d", sort, n))
  |> String.concat(~sep=", ");

/* Parsed as FastParse parses a slide, which keeps each node's secondary. */
let parse = (text: string): option(Exp.t) =>
  Haz3lcore.FastParse.of_text(
    ~root=Exp,
    text |> Util.StringUtil.trim_leading |> Util.StringUtil.strip_final_newline,
  )
  |> Option.map(~f=seg => Haz3lcore.MakeTerm.go(seg).term);

/* Comments inside each form that carries source syntax into an
   elaboration other than as an elaborated child: type aliases inlined
   into ascriptions, type functions and applications, labels in tuples
   and patterns, constructors, and modules. */
let forms = {|# a comment #
type Point =   # the two coordinates #
  (x = Int,   # across #
   y = Int)
in
type Shape = Dot(Point) + Line(Point, Point)   # two kinds #
in
module Geo = {   # a module #
  let origin : Point = (x = 0, y = 0)
} in
let id = typfun A ->   # a type function #
  fun v : A -> v
in
let shift = fun (x = a, y = b) : Point ->   # a labeled pattern #
  (x = a + 1, y = b)
in
let n =
  case Line(Geo.origin, shift(Geo.origin))   # a constructor #
  | Dot(_) => 0
  | Line(_, q) => id@<Int>(q.x)   # a type application #
  end
in
n * 10   # 10 #|};

let forms_test = () => {
  let e =
    switch (parse(forms)) {
    | Some(e) => e
    | None => fail("did not parse")
    };
  check(
    bool,
    "the source has secondary",
    true,
    total(with_secondary(e)) > 0,
  );
  let elab = elaborate(e);
  check(
    string,
    "elaborated nodes with secondary",
    "",
    show_counts(with_secondary(elab)),
  );
  let (result, _) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  check(
    option(int),
    "and it still means 10",
    Some(10),
    switch (DHExp.strip_ascriptions(result).term) {
    | Atom(Int(n)) => Some(Bigint.to_int_exn(n))
    | _ => None
    },
  );
};

let rec find_hz = (dir: string): list(string) =>
  switch (Stdlib.Sys.readdir(dir)) {
  | entries =>
    entries
    |> Array.to_list
    |> List.concat_map(~f=entry => {
         let path = Filename.concat(dir, entry);
         switch (Stdlib.Sys.is_directory(path)) {
         | true => find_hz(path)
         | false => Filename.check_suffix(entry, ".hz") ? [path] : []
         | exception _ => []
         };
       })
  | exception _ => []
  };

let read_file = (path: string): string => {
  let ic = Stdlib.open_in_bin(path);
  let s = Stdlib.really_input_string(ic, Stdlib.in_channel_length(ic));
  Stdlib.close_in(ic);
  s;
};

/* Every program in hazel-programs, the docs slides among them: from the
   repository root, or from _build/default/test, where dune runs the
   tests. */
let corpus_test = () => {
  let files =
    ["hazel-programs", "../../../hazel-programs"]
    |> List.find(~f=Stdlib.Sys.file_exists)
    |> Option.value_map(~default=[], ~f=find_hz)
    |> List.sort(~compare=String.compare);
  let parsed = ref(0);
  let source_secondary = ref(0);
  let failures =
    List.filter_map(files, ~f=path =>
      switch (parse(read_file(path))) {
      | None => None
      | Some(e) =>
        incr(parsed);
        source_secondary := source_secondary^ + total(with_secondary(e));
        let c = with_secondary(elaborate(e));
        total(c) == 0
          ? None : Some(Filename.basename(path) ++ ": " ++ show_counts(c));
      }
    );
  check(bool, "most of the corpus parses", true, parsed^ >= 60);
  check(bool, "the corpus has secondary", true, source_secondary^ > 0);
  check(list(string), "programs with elaborated secondary", [], failures);
};

let tests = (
  "Statics.Secondary",
  [
    test_case("no elaborated node keeps secondary", `Quick, forms_test),
    test_case(
      "no elaborated node keeps secondary, over hazel-programs",
      `Quick,
      corpus_test,
    ),
  ],
);
