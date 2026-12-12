open Alcotest;
open Haz3lcore;

/* Pins the behaviour of editor-core functions whose catch-all arms were
   replaced by explicit constructors, across every constructor the
   catch-all used to cover. */

module Kind = ProjectorCore.Kind;

let non_probe_kinds =
  List.filter(Kind.all, ~f=k => !Kind.equal(k, Kind.Probe));

let refractor_options = () => {
  let table_model = Triggers.refractor_model_of_opt(Probe, "table");
  check(bool, "probe has a table option", true, Option.is_some(table_model));
  let table_model = Option.value_exn(table_model);
  check(
    option(string),
    "probe model reads back as its option",
    Some("table"),
    Triggers.refractor_opt_of_model(Probe, table_model),
  );
  List.iter(
    non_probe_kinds,
    ~f=k => {
      check(
        option(string),
        Kind.name(k) ++ " has no options",
        None,
        Triggers.refractor_model_of_opt(k, "table"),
      );
      check(
        option(string),
        Kind.name(k) ++ " model has no option",
        None,
        Triggers.refractor_opt_of_model(k, table_model),
      );
    },
  );
};

let invoke_text = () => {
  let seg = [Piece.mk_grout(Convex)];
  let show_seg = s => Printer.of_segment(s);
  List.iter(non_probe_kinds, ~f=k =>
    check(
      string,
      Kind.name(k) ++ " text invoke is the plain invoke",
      show_seg(Triggers.refractor_to_invoke(k, seg)),
      show_seg(Triggers.refractor_to_invoke_text(k, seg)),
    )
  );
};

let selection_modes = () => {
  let sel = mode => Selection.mk(~mode, Segment.empty);
  check(
    bool,
    "normal is not a buffer",
    false,
    Selection.is_buffer(sel(Normal)),
  );
  check(
    bool,
    "parsed is a buffer",
    true,
    Selection.is_buffer(sel(Buffer(Parsed))),
  );
  check(
    bool,
    "unparsed is a buffer",
    true,
    Selection.is_buffer(sel(Buffer(Unparsed))),
  );
  check(
    string,
    "normal cls",
    "not-buffer",
    Selection.buffer_cls(sel(Normal)),
  );
  check(
    string,
    "parsed cls",
    "buffer-parsed",
    Selection.buffer_cls(sel(Buffer(Parsed))),
  );
  check(
    string,
    "unparsed cls",
    "buffer-unparsed",
    Selection.buffer_cls(sel(Buffer(Unparsed))),
  );
};

let clear_unparsed_buffer = () => {
  let content = [Piece.mk_grout(Convex)];
  let with_mode = mode => {
    let z = Zipper.init();
    {
      ...z,
      selection: Selection.mk(~mode, content),
    };
  };
  let kept = mode =>
    check(
      bool,
      Selection.show_mode(mode) ++ " kept",
      true,
      Selection.equal_mode(
        mode,
        Zipper.clear_unparsed_buffer(with_mode(mode)).selection.mode,
      )
      && List.length(
           Zipper.clear_unparsed_buffer(with_mode(mode)).selection.content,
         )
      == 1,
    );
  kept(Normal);
  kept(Buffer(Parsed));
  let cleared = Zipper.clear_unparsed_buffer(with_mode(Buffer(Unparsed)));
  check(
    bool,
    "unparsed buffer cleared",
    true,
    Selection.equal_mode(Normal, cleared.selection.mode)
    && List.is_empty(cleared.selection.content),
  );
};

let tests = (
  "ExhaustiveEditorCore",
  [
    test_case("refractor options are probe-only", `Quick, refractor_options),
    test_case("text invoke wraps only probes specially", `Quick, invoke_text),
    test_case("Selection buffer modes", `Quick, selection_modes),
    test_case("clear_unparsed_buffer by mode", `Quick, clear_unparsed_buffer),
  ],
);
