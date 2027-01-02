open Alcotest;
open Haz3lcore;
open Language;
open Js_of_ocaml;
module Node = Virtual_dom.Vdom.Node;

/* The element can differ from the last view without the virtual DOM knowing, so
   `checked` has to be compared with the element at every patch. That takes a
   hook (a plain property is written only when it differs between two views),
   and a new one each time (the differ skips a property that is the same
   object in both views). */

let literal = (b: bool) => Exp.fresh(Atom(Bool(b)));

let info = (b: bool): ProjectorBase.info => {
  id: Id.invalid,
  syntax: ProjectorInfo.utility_shown.exp_to_seg(~inline=true, literal(b)),
  statics: None,
  dynamics: None,
  elaborated: None,
  program_value: false,
  utility: ProjectorInfo.utility_shown,
};

let status: ProjectorBase.View.status = {
  kind: Checkbox,
  sort: Exp,
  editor_active: true,
  indication: None,
  selected: false,
  error: false,
  warning: false,
};

let checkbox_view = (~parent=_ => Ui_effect.Ignore, b: bool): Node.t => {
  let model =
    switch (CheckboxProj.M.init(Exp(literal(b)))) {
    | Some(m) => m
    | None => fail("a boolean literal is a checkbox")
    };
  let args: ProjectorBase.View.args(_, _) = {
    model,
    info: info(b),
    local: _ => Ui_effect.Ignore,
    parent,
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
      failwith("checkbox embeds no syntax"),
    status,
    core_settings: CoreSettings.off,
  };
  CheckboxProj.M.view(args).inline;
};

/* The checkbox as an editor renders it, through the projector view cache */
let editor_view = (): (unit => Node.t) => {
  let info = info(false);
  let statics_map = Statics.Map.empty;
  let dynamics_map = Dynamics.Map.empty;
  let data: Web.ProjectorView.Model.projector_data = {
    p: {
      id: Id.mk(),
      kind: Checkbox,
      syntax: List.hd_exn(info.syntax),
      model: "()",
    },
    info,
    measurement: {
      origin: {
        row: 0,
        col: 0,
      },
      last: {
        row: 0,
        col: 2,
      },
    },
    offside_base: 0,
    status,
    statics_map,
    dynamics_map,
    sample_focus: Sample.Focus.init,
    elaborated: None,
  };
  () =>
    fst(
      Web.ProjectorView.split_views(
        _ => Ui_effect.Ignore,
        Ui_effect.Ignore,
        ~globals=
          Web.Globals.Model.init(
            ~settings={
              ...Web.Settings.Model.init,
              core: CoreSettings.off,
            },
            (),
          ),
        ~skip_inline=false,
        data,
        [data.p.id],
      ),
    );
};

/* The `checked` property of the first node with one, as virtual-dom sees it */
let rec checked_property = (node: Js.Unsafe.any): option(Js.Unsafe.any) => {
  let get = (o, field): Js.Unsafe.any => Js.Unsafe.get(o, Js.string(field));
  let checked = get(get(node, "properties"), "checked");
  Js.Optdef.test(Obj.magic(checked))
    ? Some(checked)
    : Array.find_map(
        Js.to_array(Obj.magic(get(node, "children"))),
        ~f=checked_property,
      );
};

let checked = (node: Node.t): Js.Unsafe.any =>
  switch (checked_property(Js.Unsafe.inject(Node.to_raw(node)))) {
  | Some(property) => property
  | None => fail("no `checked` property")
  };

/* Apply the property's hook to an element the browser has flipped */
let resets_element = (b: bool, ()) => {
  let property = checked(checkbox_view(b));
  check(
    string,
    "`checked` is a hook",
    "function",
    Js.to_string(
      Js.typeof(Js.Unsafe.get(property, Js.string("hook")): Js.Unsafe.any),
    ),
  );
  let element =
    Js.Unsafe.obj([|("checked", Js.Unsafe.inject(Js.bool(!b)))|]);
  let () =
    Js.Unsafe.meth_call(
      property,
      "hook",
      [|element, Js.Unsafe.inject(Js.string("checked"))|],
    );
  check(
    bool,
    "the element is set back to the program's value",
    b,
    Js.to_bool(Js.Unsafe.get(element, Js.string("checked"))),
  );
};

/* The browser toggles the box before it calls `onclick` (for the mouse and for
   Space alike), and toggles it back if the handler prevents the default */
let click_is_cancelled = b => {
  let sent = ref(0);
  let node =
    checkbox_view(
      ~parent=
        action => {
          switch (action) {
          | SetSyntax(seg) =>
            check(
              string,
              "click sends the opposite literal",
              Bool.to_string(!b),
              Printer.of_segment(seg),
            )
          | SampleFocus(_)
          | Probe(_)
          | Remove
          | Escape(_)
          | EscapeToLineEnd(_)
          | JoinTextLines(_)
          | FocusById(_) => fail("expected a checkbox edit")
          };
          incr(sent);
          Ui_effect.Ignore;
        },
      b,
    );
  let onclick: Js.Unsafe.any =
    Js.Unsafe.get(
      Js.Unsafe.get(
        Js.Unsafe.inject(Node.to_raw(node)),
        Js.string("properties"),
      ),
      Js.string("onclick"),
    );
  let prevented = ref(false);
  let event =
    Js.Unsafe.obj([|
      (
        "preventDefault",
        Js.Unsafe.inject(Js.wrap_callback(() => prevented := true)),
      ),
    |]);
  let () =
    Js.Unsafe.fun_call(onclick, [|Js.Unsafe.inject(event)|]) |> ignore;
  check(bool, "the box does not toggle itself", true, prevented^);
  check(int, "the edit is sent to the cell", 1, sent^);
};

let new_each_render = () => {
  let render = editor_view();
  let first = checked(render());
  let second = checked(render());
  check(
    bool,
    "the differ sees a new property",
    false,
    phys_equal(first, second),
  );
};

let tests = (
  "CheckboxProj",
  [
    test_case(
      "the hook unchecks a box that differs",
      `Quick,
      resets_element(false),
    ),
    test_case(
      "the hook checks a box that differs",
      `Quick,
      resets_element(true),
    ),
    test_case("each render compares anew", `Quick, new_each_render),
    test_case(
      "a click sends the opposite literal and cancels the default", `Quick, () =>
      List.iter([false, true], ~f=click_is_cancelled)
    ),
  ],
);
