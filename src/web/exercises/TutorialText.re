/*
 * TutorialText: build Tutorial.spec records from the .hzt lesson sources
 * embedded by the tutorialslides library. This replaces the old
 * `./hazel gen-tutorial` codegen step: the .hzt files are compiled in as
 * raw text (ppx_blob), so editing a slide is just editing its .hzt and
 * rebuilding. Titles and ids are read at startup; a lesson's programs are
 * parsed when it is first asked for.
 *
 * The .hzt marker format (see hazel-programs/tutorial/README.md):
 * @title/@prompt/@code/@test/@solution/@hint/@reference/@hints/@flags
 * section lines;
 * the default (markerless) section is @code. The CLI uses to_text.
 */

let default_prompt = "Work through the inline instructions in the editor below.";

let default_test = "test true end";

[@deriving (eq, enumerate)]
type marker =
  | Title
  | Prompt
  | Code
  | Test
  | Solution
  | Hint
  | Reference
  | Hints
  | Flags;

let name_of =
  fun
  | Title => "title"
  | Prompt => "prompt"
  | Code => "code"
  | Test => "test"
  | Solution => "solution"
  | Hint => "hint"
  | Reference => "reference"
  | Hints => "hints"
  | Flags => "flags";

let parse_sections = (~rel, content) =>
  HztText.sections(
    ~indented_markers=true,
    ~marker_of=
      (name, arg) =>
        List.find(all_of_marker, ~f=m =>
          String.is_empty(arg) && String.equal(name, name_of(m))
        ),
    ~rel,
    ~default=Code,
    ~repeatable=_ => false,
    ~equal=equal_marker,
    content,
  );

let get = (sections, marker) =>
  List.find(sections, ~f=(s: HztText.section(marker)) =>
    equal_marker(marker, s.marker)
  );

let optional = (sections, marker) =>
  Option.bind(
    get(sections, marker),
    ~f=s => {
      let body = HztText.body(s.lines);
      String.is_empty(String.strip(body)) ? None : Some(body);
    },
  );

[@for_tests]
let program_lines = (~rel, raw) => {
  let sections = parse_sections(~rel, raw);
  let lines = marker =>
    Option.value_map(get(sections, marker), ~default=[], ~f=s => s.lines);
  (lines(Code), lines(Solution), lines(Test));
};

[@for_tests]
let has_solution = source =>
  Option.is_some(optional(parse_sections(~rel="lesson", source), Solution));

/* Filename -> module_name / title, matching the retired generator so the
   per-slide config table (TutorialProbeConfig) keeps its keys. */
let chop_lesson_ext = (rel: string): string =>
  Filename.check_suffix(rel, ".hzt")
    ? Filename.chop_suffix(rel, ".hzt") : Filename.chop_suffix(rel, ".hz");

let module_name_of = (rel: string): string => {
  let camel =
    String.split(chop_lesson_ext(rel), ~on='/')
    |> List.concat_map(~f=String.split(~on='-'))
    |> List.map(~f=String.capitalize)
    |> String.concat(~sep="");
  "TuGen_" ++ camel;
};

let cap_join = (words: list(string)): string =>
  words
  |> List.filter(~f=w => !String.equal(w, ""))
  |> List.map(~f=String.capitalize)
  |> String.concat(~sep=" ");

let cap_words = (s: string): string => cap_join(String.split(s, ~on='-'));

let starts_with_digit = (s: string): bool =>
  String.length(s) > 0
  && {
    let c = s.[0];
    Char.(c >= '0' && c <= '9');
  };

/* Fallback title when a slide has no `@title`: "01-holes" -> "01 - Holes";
   a category token ("task"/"extra") right after the number gets its own
   " - ": "26-task-grove-name" -> "26 - Task - Grove Name". Directory
   segments become the SlidePath folders the title sits in. */
let is_category = (s: string): bool =>
  String.equal(s, "task") || String.equal(s, "extra");
let title_of = (rel: string): string => {
  let segs = String.split(chop_lesson_ext(rel), ~on='/');
  switch (List.rev(segs)) {
  | [] => ""
  | [last, ...rev_dirs] =>
    let file_title =
      switch (String.split(last, ~on='-')) {
      | [num, cat, ...rest]
          when
            starts_with_digit(num)
            && is_category(cat)
            && List.exists(~f=w => !String.equal(w, ""), rest) =>
        num ++ " - " ++ String.capitalize(cat) ++ " - " ++ cap_join(rest)
      | [num, ...rest]
          when
            starts_with_digit(num)
            && List.exists(~f=w => !String.equal(w, ""), rest) =>
        num ++ " - " ++ cap_join(rest)
      | _ => cap_words(last)
      };
    let folders =
      List.rev(rev_dirs)
      |> List.map(~f=cap_words)
      |> List.filter(~f=f => !String.equal(f, ""));
    SlidePath.mk(~folders, file_title) |> SlidePath.to_string;
  };
};

/* Deterministic per-index fallback id, for slides without an id= flag. */
let id_string = (i: int): string =>
  Printf.sprintf("%08x-7507-4000-8000-000000000000", 0x70000000 + i);

type lesson = {
  id: Haz3lcore.Id.t,
  title: string,
  spec: Lazy.t(Tutorial.spec),
};

let lesson_of = (i, (rel, raw)): lesson => {
  let sections = parse_sections(~rel, raw);
  let body = m =>
    Option.value_map(get(sections, m), ~default="", ~f=s =>
      HztText.body(s.lines)
    );
  let flags =
    switch (get(sections, Flags)) {
    | None => []
    | Some(s) =>
      HztText.settings(
        ~rel,
        ~keys=["version", "id"],
        ~switches=["wrapper", "show_report"],
        s,
      )
    };
  let flag = key => List.Assoc.find(flags, key, ~equal=String.equal);
  let id =
    switch (flag("id")) {
    | Some(value) => HztText.id(~rel, value)
    | None => Haz3lcore.Id.of_string(id_string(i)) |> Option.value_exn
    };
  let version =
    Option.value_map(
      flag("version"),
      ~default=1,
      ~f=HztText.number(~rel, "version"),
    );
  let title =
    Option.value(optional(sections, Title), ~default=title_of(rel));
  let zipper = (m, text) => {
    let line =
      Option.value_map(get(sections, m), ~default=1, ~f=s => s.line + 1);
    HztText.zipper_of(
      ~source=Printf.sprintf("%s:%d: @%s", rel, line, name_of(m)),
      text,
    );
  };
  {
    id,
    title,
    spec:
      lazy(
        Tutorial.{
          id,
          title,
          version,
          module_name: module_name_of(rel),
          prompt:
            Option.value(
              optional(sections, Prompt),
              ~default=default_prompt,
            ),
          display_hint: body(Hint),
          task_reference: optional(sections, Reference),
          your_impl:
            Haz3lcore.Zipper.caret_to_start(zipper(Code, body(Code))),
          hidden_tests: {
            tests:
              zipper(
                Test,
                Option.value(
                  optional(sections, Test),
                  ~default=default_test,
                ),
              ),
            hints:
              Option.value_map(get(sections, Hints), ~default=[], ~f=s =>
                s.lines
              ),
          },
          solution:
            Option.map(optional(sections, Solution), ~f=zipper(Solution)),
          wrapper: Option.is_some(flag("wrapper")),
          show_report: Option.is_some(flag("show_report")),
        }
      ),
  };
};

let to_text = (spec: Tutorial.spec) => {
  let section = (m, body) => HztText.section(name_of(m), body);
  let program = z => Haz3lcore.MarkerParse.to_text(z);
  let test = program(spec.hidden_tests.tests);
  let flags =
    (spec.wrapper ? ["wrapper"] : [])
    @ (spec.show_report ? ["show_report"] : [])
    @ [
      "version=" ++ string_of_int(spec.version),
      "id=" ++ Haz3lcore.Id.to_string(spec.id),
    ];
  [
    section(Title, spec.title),
    section(Flags, String.concat(~sep=" ", flags)),
    section(Prompt, spec.prompt),
  ]
  @ (
    String.is_empty(spec.display_hint)
      ? [] : [section(Hint, spec.display_hint)]
  )
  @ (
    Option.to_list(spec.task_reference) |> List.map(~f=section(Reference))
  )
  @ (
    List.is_empty(spec.hidden_tests.hints)
      ? [] : [section(Hints, HztText.body(spec.hidden_tests.hints))]
  )
  @ [section(Code, program(spec.your_impl))]
  @ (
    Option.to_list(spec.solution)
    |> List.map(~f=z => section(Solution, program(z)))
  )
  /* Lessons without a solution or a test use the default passing test. */
  @ (
    Option.is_none(spec.solution) && String.equal(test, default_test)
      ? [] : [section(Test, test)]
  )
  |> String.concat(~sep="\n");
};

let lessons: list(lesson) =
  List.mapi(~f=lesson_of, Tutorialslides.Slides.all);

let all = (): list(Tutorial.spec) =>
  List.map(~f=l => Lazy.force(l.spec), lessons);
