/* The section syntax shared by exercise and tutorial .hzt files: a line
   @name begins a section, and @@ a line of text that begins with @. */
type section('m) = {
  marker: 'm,
  line: int, /* one-based marker line, or zero for markerless content */
  arg: string,
  lines: list(string),
};

/* Fails with the file, the line and what is wrong there. */
let error: (string, int, string) => 'a;

/* Writes a section; [sections] reads the same body again. */
let section: (~arg: string=?, string, string) => string;
let body: list(string) => string;
let sections:
  (
    ~indented_markers: bool=?,
    ~rel: string,
    ~marker_of: (string, string) => option('m),
    ~default: 'm,
    ~repeatable: 'm => bool,
    ~equal: ('m, 'm) => bool,
    string
  ) =>
  list(section('m));

/* The key=value options of a section, each with its line. */
let settings:
  (
    ~rel: string,
    ~keys: list(string),
    ~switches: list(string)=?,
    section('m)
  ) =>
  list((string, (int, string)));
let number: (~rel: string, string, (int, string)) => int;
let id: (~rel: string, (int, string)) => Haz3lcore.Id.t;
let zipper_of: (~source: string, string) => Haz3lcore.Zipper.t;

/* Structural equality ignoring fresh piece IDs, including projector models. */
let equal_segment: (Haz3lcore.Segment.t, Haz3lcore.Segment.t) => bool;
