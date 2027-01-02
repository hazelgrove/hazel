open Alcotest;
open Util;

let with_fake_file_reader = f => {
  open Js_of_ocaml;
  let reader = ref(None);
  let on_read =
    Js.Unsafe.inject(Js.wrap_callback((r, _file) => reader := Some(r)));
  FakePage.with_props(FakePage.window, [("on_file_read", on_read)], () =>
    f(result => {
      let r = Option.value_exn(reader^);
      Js.Unsafe.set(r, "result", result);
      let handler = Js.Unsafe.get(r, "onloadend");
      check(
        bool,
        "uses onloadend rather than onload",
        true,
        Js.Optdef.test(handler),
      );
      ignore(Js.Unsafe.fun_call(handler, [|Js.Unsafe.obj([||])|]));
    })
  );
};

let read_file_onloadend = () => {
  open Js_of_ocaml;
  let run_read = result => {
    let got = ref(None);
    with_fake_file_reader(finish => {
      JsUtil.read_file(Js.Unsafe.obj([||]), data => got := Some(data));
      finish(result);
    });
    Option.value_exn(got^);
  };
  check(
    option(string),
    "successful read delivers string",
    Some("a,b\n1,2"),
    run_read(Js.Unsafe.inject(Js.string("a,b\n1,2"))),
  );
  check(
    option(string),
    "failed read delivers None via onloadend",
    None,
    run_read(Js.Unsafe.inject(Js.null)),
  );
};

let csv_view_file_upload = () => {
  open Haz3lcore;
  open Language;
  open Js_of_ocaml;
  module H = Virtual_dom_test_helpers.Node_helpers;
  let empty_list = Exp.fresh(ListLit(([], Typ.unsettled)));
  let model =
    switch (CSVProjector.M.init(Exp(empty_list))) {
    | Some(m) => m
    | None => fail("an empty list literal initializes a CSV projector")
    };
  let info: ProjectorBase.info = {
    id: Id.invalid,
    syntax: ProjectorInfo.utility_shown.exp_to_seg(~inline=true, empty_list),
    statics: None,
    dynamics: None,
    elaborated: None,
    utility: ProjectorInfo.utility_shown,
  };
  let status: ProjectorBase.View.status = {
    kind: Csv,
    sort: Exp,
    editor_active: true,
    indication: None,
    selected: false,
    error: false,
    warning: false,
  };
  let local_actions = ref([]);
  let parent_actions = ref([]);
  let args: ProjectorBase.View.args(_, _) = {
    model,
    info,
    local: action =>
      Ui_effect.of_sync_fun(
        () => local_actions := [action, ...local_actions^],
        (),
      ),
    parent: action =>
      Ui_effect.of_sync_fun(
        () => parent_actions := [action, ...parent_actions^],
        (),
      ),
    view_typ: ProjectorStubs.view_typ,
    view_seg:
      (
        ~background as _=?,
        ~classes as _=?,
        ~text_only as _=?,
        ~bare as _=?,
        _,
        _,
      ) =>
      failwith("csv projector embeds no syntax"),
    status,
    core_settings: CoreSettings.off,
  };
  let view = CSVProjector.M.view(args).inline |> H.unsafe_convert_exn;
  let input = H.select_first_exn(view, ~selector="input[type=file]");
  let file =
    Js.Unsafe.obj([|("name", Js.Unsafe.inject(Js.string("data.csv")))|]);
  let files =
    Js.Unsafe.obj([|
      ("length", Js.Unsafe.inject(1)),
      (
        "item",
        Js.Unsafe.inject(Js.wrap_callback(_ => Js.Opt.return(file))),
      ),
    |]);
  let target =
    Js.Unsafe.obj([|
      ("tagName", Js.Unsafe.inject(Js.string("INPUT"))),
      ("type", Js.Unsafe.inject(Js.string("file"))),
      ("files", Js.Unsafe.inject(files)),
    |]);
  let trigger = result => {
    local_actions := [];
    parent_actions := [];
    with_fake_file_reader(finish => {
      H.trigger(
        input,
        ~event_name="oninput",
        ~extra_fields=[("target", Js.Unsafe.inject(target))],
      );
      finish(result);
    });
  };
  trigger(Js.Unsafe.inject(Js.null));
  check(
    int,
    "failed read dispatches no local action",
    0,
    List.length(local_actions^),
  );
  check(
    int,
    "failed read dispatches no syntax update",
    0,
    List.length(parent_actions^),
  );
  trigger(Js.Unsafe.inject(Js.string("a,b\n1,2")));
  switch (local_actions^) {
  | [action] =>
    let updated = CSVProjector.M.update(model, info, action);
    check(
      string,
      "successful read updates model",
      "FileLoaded {filename = \"data.csv\"; content = \"a,b\\n1,2\"; with_headers = true}",
      CSVProjector.M.show_model(updated),
    );
  | []
  | [_, _, ..._] => fail("expected one local action")
  };
  check(
    int,
    "successful read updates syntax",
    1,
    List.length(parent_actions^),
  );
};

let tests = (
  "CsvUtil",
  [
    test_case(
      "JsUtil.read_file delivers both values and errors via onloadend",
      `Quick,
      read_file_onloadend,
    ),
    test_case(
      "CSV projector view reads files and ignores failed reads",
      `Quick,
      csv_view_file_upload,
    ),
    test_case(
      "only successful file reads load a CSV, including empty files",
      `Quick,
      () => {
        let loaded = ref([]);
        let read = result =>
          Haz3lcore.CSVProjector.load_csv(result, (content, _) =>
            loaded := [content, ...loaded^]
          );
        read(None);
        check(list(string), "failed read", [], loaded^);
        read(Some(""));
        check(list(string), "empty file", [""], loaded^);
      },
    ),
    test_case(
      "Basic csv with header",
      `Quick,
      () => {
        let csv_string = {csv|a,b,c
        1,2,3|csv};
        check(
          list(list(pair(string, string))),
          "Returns value",
          [[("a", "1"), ("b", "2"), ("c", "3")]],
          CsvUtil.parse_csv_with_headers(csv_string),
        );
      },
    ),
    test_case(
      "Basic csv without header",
      `Quick,
      () => {
        let csv_string = {csv|1,2,3
4,5,6|csv};
        check(
          list(list(string)),
          "Returns value",
          [["1", "2", "3"], ["4", "5", "6"]],
          CsvUtil.parse_csv_without_headers(csv_string),
        );
      },
    ),
  ],
);
