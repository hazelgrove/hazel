/*
 * ExerciseText: Exercises-mode code and theorem exercises as .hzt text
 * (hazel-programs/exercises/, format in that directory's README.md). The
 * files are embedded at compile time (ppx_blob, listed in
 * ExerciseSettings_base) and parsed here lazily on first use; the section
 * syntax is HztText's, shared with tutorial lessons (TutorialText).
 * `to_file` is the inverse, behind "Export Exercise Module".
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
  /* text before the first marker; ignored */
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

/* Markers that may open more than one section in a file. */
let is_repeatable =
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

/* Single-field sections every file of its kind must declare (bodies may be
   empty, except @title and @flags's id=). List sections (@bug, @syntax,
   @hints) are optional. */
let is_required = (~theorem: bool, m: marker): bool =>
  switch (m) {
  | Title
  | Flags
  | Points
  | Prompt
  | Prelude => true
  | Code
  | YourTests
  | Solution
  | Test => !theorem
  | Lemmas
  | Theorem => theorem
  | Bug
  | Syntax
  | Hints
  | Preamble => false
  };

let is_nat_string = (s: string): bool =>
  !String.is_empty(s)
  && String.for_all(s, ~f=c => Char.(c >= '0' && c <= '9'));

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

/* Drop trailing empty lines (such as section-separating blank lines) while
   keeping earlier empty entries so positional hints stay aligned with tests. */
let drop_trailing_empty = (xs: list(string)): list(string) => {
  let rec drop =
    fun
    | ["", ...rest] => drop(rest)
    | rest => rest;
  xs |> List.rev |> drop |> List.rev;
};

/* ---------- text -> spec ---------- */

let of_text = (~rel: string, text: string): Exercise.t => {
  let fail = msg => failwith("ExerciseText: " ++ rel ++ ": " ++ msg);
  let sections =
    switch (
      HztText.sections(
        ~marker_of,
        ~equal=equal_marker,
        ~repeatable=is_repeatable,
        ~default=Preamble,
        text,
      )
    ) {
    | Ok(s) => s
    | Error(msg) => fail(msg)
    };
  let all = m =>
    List.filter(sections, ~f=(s: HztText.section(marker)) =>
      equal_marker(s.marker, m)
    );
  let lines = m =>
    all(m) |> List.concat_map(~f=(s: HztText.section(marker)) => s.lines);
  let has = m => !List.is_empty(all(m));
  let settings = (m, ~keys) =>
    HztText.tokens(lines(m))
    |> List.fold_left(~init=[], ~f=(acc, tok) =>
         switch (HztText.key_value(tok)) {
         | Some((k, v)) when List.mem(keys, k, ~equal=String.equal) =>
           if (List.Assoc.mem(acc, k, ~equal=String.equal)) {
             fail("@" ++ name_of(m) ++ ": " ++ k ++ "= appears twice");
           } else {
             [(k, v), ...acc];
           }
         | Some(_)
         | None =>
           fail(
             "@"
             ++ name_of(m)
             ++ ": expected one of "
             ++ String.concat(~sep=", ", List.map(keys, ~f=k => k ++ "="))
             ++ ", got "
             ++ tok,
           )
         }
       )
    |> List.rev;
  let int_setting = (kvs, key, ~default) =>
    switch (List.Assoc.find(kvs, key, ~equal=String.equal)) {
    | None => default
    | Some(v) =>
      switch (is_nat_string(v) ? Int.of_string_opt(v) : None) {
      | Some(n) when n >= 0 => n
      | Some(_)
      | None => fail(key ++ "=" ++ v ++ " is not a non-negative integer")
      }
    };
  let is_theorem = has(Lemmas) || has(Theorem);
  if (is_theorem) {
    switch (List.find(all_of_marker, ~f=m => is_code_only(m) && has(m))) {
    | Some(m) =>
      fail("@" ++ name_of(m) ++ " is not part of a theorem exercise")
    | None => ()
    };
  };
  switch (
    List.find(all_of_marker, ~f=m =>
      is_required(~theorem=is_theorem, m) && !has(m)
    )
  ) {
  | Some(m) => fail("@" ++ name_of(m) ++ " is missing (it may be empty)")
  | None => ()
  };
  let flags =
    settings(
      Flags,
      ~keys=
        is_theorem
          ? ["id", "module"]
          : ["id", "module", "required_tests", "provided_tests"],
    );
  let points =
    settings(
      Points,
      ~keys=
        is_theorem
          ? ["max"] : ["test_validation", "mutation_testing", "impl_grading"],
    );
  /* Saved progress is keyed on the id, so it is never derived. */
  let id =
    switch (List.Assoc.find(flags, "id", ~equal=String.equal)) {
    | None => fail("@flags needs id=<uuid>")
    | Some(s) =>
      switch (Id.of_string(s)) {
      | Some(id) => id
      | None => fail("id=" ++ s ++ " is not a UUID")
      }
    };
  let module_name =
    switch (List.Assoc.find(flags, "module", ~equal=String.equal)) {
    | None => module_name_of(rel)
    | Some("") => fail("@flags: module= must not be empty")
    | Some(m) => m
    };
  let title =
    switch (HztText.prose(lines(Title))) {
    | "" => fail("@title is missing")
    | t => t
    };
  let prompt = HztText.prose(lines(Prompt));
  let editor = (~label, ls) =>
    HztText.zipper_of(~source=label ++ " of " ++ rel, HztText.code(ls));
  let editor_of = m => editor(~label="@" ++ name_of(m), lines(m));
  if (is_theorem) {
    Theorem({
      id,
      title,
      module_name,
      prompt,
      max_points: int_setting(points, "max", ~default=0),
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
        test_validation: int_setting(points, "test_validation", ~default=0),
        mutation_testing: int_setting(points, "mutation_testing", ~default=0),
        impl_grading: int_setting(points, "impl_grading", ~default=0),
      },
      prelude: editor_of(Prelude),
      correct_impl: editor_of(Solution),
      your_tests: {
        tests: editor_of(YourTests),
        required: int_setting(flags, "required_tests", ~default=0),
        provided: int_setting(flags, "provided_tests", ~default=0),
      },
      your_impl: editor_of(Code),
      hidden_bugs:
        all(Bug)
        |> List.mapi(
             ~f=(i, s: HztText.section(marker)): CodeExercise.wrong_impl(
                                                     Zipper.t,
                                                   ) =>
             {
               impl: editor(~label="@bug #" ++ string_of_int(i + 1), s.lines),
               hint: s.arg,
             }
           ),
      hidden_tests: {
        tests: editor_of(Test),
        hints:
          lines(Hints) |> List.map(~f=String.strip) |> drop_trailing_empty,
      },
      syntax_tests:
        all(Syntax)
        |> List.map(~f=(s: HztText.section(marker)) => {
             let src = HztText.code(s.lines);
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
  switch (one_line(title)) {
  | "" => "Untitled Exercise"
  | t => t
  };

let section = (~arg="", m: marker, body: string): string => {
  let arg = one_line(arg);
  "@"
  ++ name_of(m)
  ++ (String.is_empty(arg) ? "" : " " ++ arg)
  ++ "\n"
  ++ HztText.escape_body(body)
  ++ "\n";
};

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
    section(Prompt, String.strip(s.prompt)),
    section(Prelude, program(s.prelude)),
    section(Code, program(s.your_impl)),
    section(YourTests, program(s.your_tests.tests)),
    section(Solution, program(s.correct_impl)),
  ]
  @ List.map(
      s.hidden_bugs, ~f=({impl, hint}: CodeExercise.wrong_impl(Zipper.t)) =>
      section(~arg=hint, Bug, program(impl))
    )
  @ [section(Test, program(s.hidden_tests.tests))]
  @ (
    switch (
      s.hidden_tests.hints |> List.map(~f=one_line) |> drop_trailing_empty
    ) {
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
    section(Prompt, String.strip(s.prompt)),
    section(Prelude, program(s.prelude)),
    section(Lemmas, program(s.lemmas)),
    section(Theorem, program(s.theorem)),
  ]
  |> String.concat(~sep="\n");

let to_file = (e: Exercise.t): option((string, string)) =>
  switch (e) {
  | Code(s) => Some((filename_of(s.module_name), code_to_text(s)))
  | Theorem(s) => Some((filename_of(s.module_name), theorem_to_text(s)))
  | Derivation(_) => None
  };
