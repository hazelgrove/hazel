/*
 * ExerciseText: Exercises-mode code and theorem exercises as .hzt text
 * (hazel-programs/exercises/, format in that directory's README.md). The
 * files are embedded at compile time (ppx_blob, listed in
 * ExerciseSettings_base) and parsed here lazily on first use; the section
 * syntax is HztText's, shared with tutorial lessons (TutorialText).
 * `to_file` checks for lossy edits before "Export Exercise Module".
 */
open Haz3lcore;

[@deriving (eq, enumerate)]
type marker =
  | Title
  | Flags
  | Points
  | Prompt
  | Prelude
  | Code
  | YourTests
  | Solution
  | Bug
  | Test
  | Hints
  | Syntax
  | Lemmas
  | Theorem
  /* text before the first marker */
  | Preamble;

let name_of =
  fun
  | Title => "title"
  | Flags => "flags"
  | Points => "points"
  | Prompt => "prompt"
  | Prelude => "prelude"
  | Code => "code"
  | YourTests => "your-tests"
  | Solution => "solution"
  | Bug => "bug"
  | Test => "test"
  | Hints => "hints"
  | Syntax => "syntax"
  | Lemmas => "lemmas"
  | Theorem => "theorem"
  | Preamble => "";

/* Markers whose line carries the hint shown when the section's check
   fails: `@bug <hint>`, `@syntax <hint>`. */
let takes_arg =
  fun
  | Bug
  | Syntax => true
  | Title
  | Flags
  | Points
  | Prompt
  | Prelude
  | Code
  | YourTests
  | Solution
  | Test
  | Hints
  | Lemmas
  | Theorem
  | Preamble => false;

/* Markers that belong only to code exercises (rejected in theorem files). */
let is_code_only =
  fun
  | Code
  | YourTests
  | Solution
  | Bug
  | Test
  | Hints
  | Syntax => true
  | Title
  | Flags
  | Points
  | Prompt
  | Prelude
  | Lemmas
  | Theorem
  | Preamble => false;

let marker_of = (name: string, arg: string): option(marker) =>
  List.find(all_of_marker, ~f=m =>
    !String.is_empty(name)
    && String.equal(name_of(m), name)
    && (String.is_empty(arg) || takes_arg(m))
  );

/* "oddly-recursive.hzt" -> "Ex_OddlyRecursive", the module name an
   exercise has unless its @flags give `module=`. */
let module_name_of = (rel: string): string =>
  "Ex_"
  ++ (
    fst(Filename.split_extension(Filename.basename(rel)))
    |> String.split(~on='-')
    |> List.map(~f=String.capitalize)
    |> String.concat(~sep="")
  );

/* Normalize a module name so it is a single `@flags` token (no whitespace). */
let sanitize_module_name = (module_name: string): string =>
  module_name
  |> String.split_on_chars(~on=[' ', '\t', '\r', '\n'])
  |> List.filter(~f=part => !String.is_empty(part))
  |> String.concat(~sep="_");

/* The inverse, for exporting: "Ex_OddlyRecursive" -> "oddly-recursive.hzt". */
let filename_of = (module_name: string): string => {
  let base =
    sanitize_module_name(module_name)
    |> String.chop_prefix_if_exists(~prefix="Ex_");
  let buf = Stdlib.Buffer.create(String.length(base) + 8);
  String.iteri(
    base,
    ~f=(i, c) => {
      if (i > 0 && Char.is_uppercase(c)) {
        let prev = base.[i - 1];
        if (!Char.equal(prev, '_') && !Char.equal(prev, '-')) {
          Stdlib.Buffer.add_char(buf, '-');
        };
      };
      Stdlib.Buffer.add_char(buf, Char.lowercase(c));
    },
  );
  (Stdlib.Buffer.length(buf) == 0 ? "exercise" : Stdlib.Buffer.contents(buf))
  ++ ".hzt";
};

/* ---------- text -> spec ---------- */

let of_text = (~rel: string, text: string): Exercise.t => {
  let fail = HztText.error(rel);
  let sections =
    HztText.sections(
      ~rel,
      ~marker_of,
      ~default=Preamble,
      ~repeatable=takes_arg,
      ~equal=equal_marker,
      text,
    );
  let all = m => List.filter(sections, ~f=s => equal_marker(s.marker, m));
  let get = m => List.hd(all(m));
  let has = m => Option.is_some(get(m));
  let lines = m => Option.value_map(get(m), ~default=[], ~f=s => s.lines);
  let eof =
    lazy(
      1
      + String.count(
          Util.StringUtil.unix_linebreaks(text),
          ~f=Char.equal('\n'),
        )
    );
  let location = m =>
    switch (get(m)) {
    | Some(s) => s.line
    | None => Lazy.force(eof)
    };
  let require = m =>
    if (!has(m)) {
      fail(location(m), "expected @" ++ name_of(m) ++ " section");
    };
  List.iteri(lines(Preamble), ~f=(i, line) =>
    if (!String.is_empty(String.strip(line))) {
      fail(i + 1, "expected a section marker before exercise content");
    }
  );
  let is_theorem = has(Lemmas) || has(Theorem);
  if (is_theorem) {
    List.iter(sections, ~f=s =>
      if (is_code_only(s.marker)) {
        fail(
          s.line,
          "unexpected @"
          ++ name_of(s.marker)
          ++ ", expected a theorem section",
        );
      }
    );
  };
  let settings = (m, keys) =>
    Option.value_map(get(m), ~default=[], ~f=HztText.settings(~rel, ~keys));
  let flags =
    settings(
      Flags,
      is_theorem
        ? ["id", "module"]
        : ["id", "module", "required_tests", "provided_tests"],
    );
  let points =
    settings(
      Points,
      is_theorem
        ? ["max"] : ["test_validation", "mutation_testing", "impl_grading"],
    );
  let lookup = (kvs, key) => List.Assoc.find(kvs, key, ~equal=String.equal);
  let int_setting = (kvs, key) =>
    Option.value_map(
      lookup(kvs, key),
      ~default=0,
      ~f=HztText.number(~rel, key),
    );
  let id =
    switch (lookup(flags, "id")) {
    | None => fail(location(Flags), "expected @flags with id=<uuid>")
    | Some(value) => HztText.id(~rel, value)
    };
  let module_name =
    Option.value_map(
      lookup(flags, "module"),
      ~default=module_name_of(rel),
      ~f=snd,
    );
  let title = HztText.body(lines(Title));
  if (String.is_empty(String.strip(title))) {
    fail(location(Title), "expected a nonempty @title");
  };
  List.iter(is_theorem ? [Theorem] : [Code, Solution, Test], ~f=require);
  let prompt = HztText.body(lines(Prompt));
  let editor = (m, line, ls) =>
    HztText.zipper_of(
      ~source=Printf.sprintf("%s:%d: @%s", rel, line, name_of(m)),
      HztText.body(ls),
    );
  let editor_of = m => editor(m, location(m), lines(m));
  if (is_theorem) {
    Theorem({
      id,
      title,
      module_name,
      prompt,
      max_points: int_setting(points, "max"),
      prelude: editor_of(Prelude),
      lemmas: editor_of(Lemmas),
      theorem: editor_of(Theorem),
    });
  } else {
    Code({
      id,
      title,
      module_name,
      prompt,
      point_distribution: {
        test_validation: int_setting(points, "test_validation"),
        mutation_testing: int_setting(points, "mutation_testing"),
        impl_grading: int_setting(points, "impl_grading"),
      },
      prelude: editor_of(Prelude),
      correct_impl: editor_of(Solution),
      your_tests: {
        tests: editor_of(YourTests),
        required: int_setting(flags, "required_tests"),
        provided: int_setting(flags, "provided_tests"),
      },
      your_impl: editor_of(Code),
      hidden_bugs:
        all(Bug)
        |> List.map(
             ~f=(s: HztText.section(marker)): CodeExercise.wrong_impl(
                                                  Zipper.t,
                                                ) =>
             {
               impl: editor(Bug, s.line, s.lines),
               hint: s.arg,
             }
           ),
      hidden_tests: {
        tests: editor_of(Test),
        hints: lines(Hints),
      },
      syntax_tests:
        all(Syntax)
        |> List.map(~f=(s: HztText.section(marker)) => {
             let src = HztText.body(s.lines);
             switch (
               Sexplib.Sexp.of_string(src) |> SyntaxTest.predicate_of_sexp
             ) {
             | predicate => (s.arg, predicate)
             /* Sexp.of_string raises Parse_error or Failure;
                predicate_of_sexp raises Of_sexp_error. */
             | exception (Sexplib.Sexp.Parse_error(_))
             | exception (Failure(_))
             | exception (Sexplib.Conv.Of_sexp_error(_)) =>
               fail(
                 s.line + 1,
                 "@syntax "
                 ++ s.arg
                 ++ ": expected a predicate like (IsRecursive f), got "
                 ++ src,
               )
             };
           }),
    });
  };
};

/* ---------- spec -> text ---------- */

/* A hint is one line of text after its marker. */
let one_line = (s: string): string =>
  String.split(s, ~on='\n')
  |> List.map(~f=String.strip)
  |> List.filter(~f=line => !String.is_empty(line))
  |> String.concat(~sep=" ");

let title_or_default = (title: string): string =>
  String.is_empty(String.strip(title)) ? "Untitled Exercise" : title;

let section = (~arg="", m: marker, body) =>
  HztText.section(~arg=one_line(arg), name_of(m), body);

let program = (z: Zipper.t): string => MarkerParse.to_text(z);

/* `module=` only when the filename would not give it back. */
let flags = (~id, ~module_name, settings: list((string, string))): string => {
  let module_name = sanitize_module_name(module_name);
  let module_flag =
    String.is_empty(module_name)
    || String.equal(module_name_of(filename_of(module_name)), module_name)
      ? [] : [("module", module_name)];
  [("id", Id.to_string(id)), ...module_flag]
  @ settings
  |> List.map(~f=((k, v)) => k ++ "=" ++ v)
  |> String.concat(~sep=" ");
};

let code_to_text = (s: CodeExercise.spec): string =>
  [
    section(Title, title_or_default(s.title)),
    section(
      Flags,
      flags(
        ~id=s.id,
        ~module_name=s.module_name,
        [
          ("required_tests", string_of_int(s.your_tests.required)),
          ("provided_tests", string_of_int(s.your_tests.provided)),
        ],
      ),
    ),
    section(
      Points,
      Printf.sprintf(
        "test_validation=%d mutation_testing=%d impl_grading=%d",
        s.point_distribution.test_validation,
        s.point_distribution.mutation_testing,
        s.point_distribution.impl_grading,
      ),
    ),
    section(Prompt, s.prompt),
    section(Prelude, program(s.prelude)),
    section(Code, program(s.your_impl)),
    section(YourTests, program(s.your_tests.tests)),
    section(Solution, program(s.correct_impl)),
  ]
  @ List.map(
      s.hidden_bugs, ~f=({ impl, hint }: CodeExercise.wrong_impl(Zipper.t)) =>
      section(~arg=hint, Bug, program(impl))
    )
  @ [section(Test, program(s.hidden_tests.tests))]
  @ (
    switch (s.hidden_tests.hints) {
    | [] => []
    | hints => [section(Hints, String.concat(~sep="\n", hints))]
    }
  )
  @ List.map(s.syntax_tests, ~f=((hint, predicate)) =>
      section(
        ~arg=hint,
        Syntax,
        SyntaxTest.sexp_of_predicate(predicate) |> Sexplib.Sexp.to_string,
      )
    )
  |> String.concat(~sep="\n");

let theorem_to_text = (s: TheoremExercise.spec): string =>
  [
    section(Title, title_or_default(s.title)),
    section(Flags, flags(~id=s.id, ~module_name=s.module_name, [])),
    section(Points, "max=" ++ string_of_int(s.max_points)),
    section(Prompt, s.prompt),
    section(Prelude, program(s.prelude)),
    section(Lemmas, program(s.lemmas)),
    section(Theorem, program(s.theorem)),
  ]
  |> String.concat(~sep="\n");

let editors = (e: Exercise.t) =>
  switch (e) {
  | Code(s) => CodeExercise.editors(s)
  | Theorem(s) => [s.prelude, s.lemmas, s.theorem]
  | Derivation(_) => []
  };

/* Plain text can lose a delimiter pairing or an expanded fold even when
   it prints identically. Check the actual file with the exercise reader. */
let reloads = (e, rel, src) =>
  switch (of_text(~rel, src)) {
  | exception (Failure(_)) => false
  | loaded =>
    List.equal(
      (a, b) =>
        !PersistentZipper.changed_from_zipper(~original=a, b)
        && HztText.equal_segment(
             Zipper.unselect_and_zip(a),
             Zipper.unselect_and_zip(b),
           ),
      editors(e),
      editors(loaded),
    )
  };

let to_file = (~confirm, e: Exercise.t): option((string, string)) => {
  let offer = (rel, src) =>
    if (reloads(e, rel, src)
        || confirm(
             "Hazel cannot restore every editor exactly from this file. Text, spacing, bracket pairing, folds or probe settings may change. Download anyway?",
           )) {
      Some((rel, src));
    } else {
      None;
    };
  switch (e) {
  | Code(s) => offer(filename_of(s.module_name), code_to_text(s))
  | Theorem(s) => offer(filename_of(s.module_name), theorem_to_text(s))
  | Derivation(_) => None
  };
};
