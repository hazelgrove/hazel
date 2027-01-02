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

type t = list(HztText.section(marker));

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

let parse = (~rel, content) =>
  HztText.sections(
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

let body = (~default="", sections, marker) =>
  Option.value_map(get(sections, marker), ~default, ~f=s =>
    HztText.body(s.lines)
  );

let optional = (sections, marker) => {
  let body = body(sections, marker);
  String.is_empty(String.strip(body)) ? None : Some(body);
};

let program_lines = (~rel, raw) => {
  let sections = parse(~rel, raw);
  let lines = marker =>
    Option.value_map(get(sections, marker), ~default=[], ~f=s => s.lines);
  (lines(Code), lines(Solution), lines(Test));
};

let final_program = (~rel, raw) => {
  let sections = parse(~rel, raw);
  Option.value(optional(sections, Solution), ~default=body(sections, Code));
};
