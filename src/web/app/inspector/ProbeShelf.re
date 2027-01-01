/* The probes in the slicing bar: a row of the pinned ones, a row of the others, and a list of either. */

open Util;
open Js_of_ocaml;
open Virtual_dom.Vdom;
open Node;
open Haz3lcore;
open Language;

type shelf =
  | Pinned
  | Others;

type place = {
  line: int,
  col: int,
};

type item = {
  id: Id.t,
  index: int,
  probe: TypeProj.probe,
  key: option(JointProbeMarks.key),
  local: TypeProj.M.action => Ui_effect.t(unit),
  glyph: string,
  typ: string,
  code: string,
  place: option(place),
};

let opened: ref(option(shelf)) = ref(None: option(shelf));
let filter: ref(string) = ref("");

let longest_code = 80;

let one_line = (s: string): string =>
  String.split_on_chars(s, ~on=[' ', '\n'])
  |> List.filter(~f=w => !String.is_empty(w))
  |> List.fold_until(
       ~init="",
       ~f=
         (line, word) =>
           if (String.is_empty(line)) {
             Continue(word);
           } else if (String.length(line)
                      + String.length(word) > longest_code) {
             Stop(line ++ " …");
           } else {
             Continue(line ++ " " ++ word);
           },
       ~finish=Fn.id,
     );

let print =
  Printer.of_segment(~holes="?", ~projector_to_segment=pr =>
    Piece.unparenthesize(pr.syntax)
  );

let printed: ref((TermData.t, Id.Map.t(string))) =
  ref((TermData.empty, Id.Map.empty));

let code_of = (id: Id.t, term_data: TermData.t): string => {
  let known =
    phys_equal(fst(printed^), term_data) ? snd(printed^) : Id.Map.empty;
  switch (Id.Map.find(known, id)) {
  | Some(code) => code
  | None =>
    let code =
      TermData.code(id, term_data)
      |> Option.value_map(~default="?", ~f=seg => one_line(print(seg)));
    printed := (term_data, Id.Map.set(known, ~key=id, ~data=code));
    code;
  };
};

let type_text = (~folds: list(TypFold.t), typ: Typ.t): string =>
  fst(SliceType.placed(~folds, ~from=[], typ))
  |> TypToSegment.typ_to_segment(~settings=CodeViewable.code_view_settings)
  |> print;

let shown_type =
    (
      key: option(JointProbeMarks.key),
      folds: list(TypFold.t),
      content: TypeProj.M.content,
    )
    : string =>
  switch (key, content) {
  | (Some(key), OfTyp({ typ, _ })) =>
    let typ = JointSlicing.core_type(key, typ);
    type_text(~folds=snd(JointSlicing.probe_shape(typ, folds)), typ);
  | (None, OfTyp({ typ, _ })) => type_text(~folds=[], typ)
  | (_, FromRuntime({ dynamic, static })) =>
    type_text(~folds=[], Option.value(dynamic, ~default=static.typ))
  };

let items =
    (
      ~edit: Action.t => Ui_effect.t(unit),
      ~dynamics: Dynamics.Map.t,
      ~syntax: CachedSyntax.t,
      z: Zipper.t,
      info_map: Statics.Map.t,
    )
    : list(item) => {
  let lines = ProblemCollection.display_lines(syntax.measured);
  let place = (id: Id.t): option(place) => {
    open OptUtil.Syntax;
    let* shown =
      ProblemCollection.nearest_measured_id(
        ~info_map,
        ~measured=syntax.measured,
        id,
      );
    let* { origin, _ } = Measured.find_by_id(shown, syntax.measured);
    let+ line = lines(origin.row);
    {
      line,
      col: origin.col,
    };
  };
  let of_probe =
      (
        id: Id.t,
        info: ProjectorBase.info,
        local,
        (index, probe: TypeProj.probe),
      )
      : item => {
    let side = TypeProj.effective(info.statics, probe.side);
    let key = TypeProj.to_side(side) |> Option.map(~f=side => (id, side));
    let (glyph, typ) =
      switch (info.statics) {
      | None => ("", "unavailable")
      | Some(statics) =>
        let reading =
          TypeProj.M.reading(
            ~samples=TypeProj.M.samples_of(info),
            side,
            statics,
          );
        (reading.glyph, shown_type(key, probe.folds, reading.content));
      };
    {
      id,
      index,
      probe,
      key,
      local,
      glyph,
      typ,
      code: code_of(id, syntax.term_data),
      place: place(id),
    };
  };
  List.concat_mapi(
    z.refractors.manuals, ~f=(nth, (id, entry: Refractors.entry)) =>
    if (!ProjectorCore.Kind.equal(entry.kind, Statics)) {
      [];
    } else {
      let info =
        ProjectorInfo.mk_info(
          ~show_implicit_quantifiers=syntax.shape_show_implicit_quantifiers,
          {
            id,
            kind: Statics,
            syntax: Piece.mk_grout(Convex),
            model: entry.model,
          },
          ~sample_focus=z.refractors.sample_focus,
          ~statics=info_map,
          ~dynamics,
          ~elaborated=None,
        );
      let model = TypeProj.decode(entry.model);
      let local = a =>
        edit(
          Project(
            SetModel(
              nth,
              Statics,
              TypeProj.encode(TypeProj.M.update(model, info, a)),
            ),
          ),
        );
      TypeProj.distinct(info.statics, model)
      |> List.map(~f=of_probe(id, info, local));
    }
  );
};

let on_shelf = (shelf: shelf, item: item): bool =>
  switch (shelf) {
  | Pinned => item.probe.pinned
  | Others => !item.probe.pinned
  };

let matches = (query: string, item: item): bool => {
  let query = String.lowercase(String.strip(query));
  List.exists([item.code, item.typ], ~f=s =>
    String.is_substring(String.lowercase(s), ~substring=query)
  );
};

let in_code_order = (items: list(item)): list(item) =>
  List.stable_sort(items, ~compare=(a, b) =>
    switch (a.place, b.place) {
    | (Some(a), Some(b)) => Poly.compare((a.line, a.col), (b.line, b.col))
    | (Some(_), None) => (-1)
    | (None, Some(_)) => 1
    | (None, None) => 0
    }
  );

let show = (shelf: option(shelf)): unit => {
  opened := shelf;
  filter := "";
  JointProbeMarks.hover^(None);
};

let is_opened = (shelf: shelf): bool =>
  switch (opened^, shelf) {
  | (Some(Pinned), Pinned)
  | (Some(Others), Others) => true
  | (Some(Pinned | Others) | None, _) => false
  };

let on_control = (evt: Js.t(#Dom_html.event)): bool =>
  Js.Opt.to_option(evt##.target)
  |> Option.exists(~f=(el: Js.t(Dom_html.element)) =>
       List.exists(["pin-dot", "probe-x"], ~f=c =>
         Js.to_bool(el##.classList##contains(Js.string(c)))
       )
     );

let probe_attrs =
    (~globals: Globals.t, ~name: string, item: item): list(Attr.t) => {
  let look = Option.bind(item.key, ~f=JointProbeMarks.find);
  let marks =
    switch (look) {
    | Some({ hovered, influenced, _ }) =>
      (hovered ? ["probe-hovered"] : [])
      @ (influenced ? ["joint-influenced"] : [])
    | None => []
    };
  let side =
    switch (item.key) {
    | Some((_, Syn)) => ["probe-syn"]
    | Some((_, Ana)) => ["probe-ana"]
    | None => []
    };
  [
    Attr.classes(
      [name] @ side @ (item.probe.pinned ? ["pinned"] : []) @ marks,
    ),
    Attr.title(
      item.code
      ++ "  "
      ++ item.glyph
      ++ "  "
      ++ item.typ
      ++ "\nclick to jump to this probe",
    ),
    Attr.on_mouseenter(_ => {
      JointProbeMarks.hover^(item.key);
      Effect.Ignore;
    }),
    Attr.on_mouseleave(_ => {
      JointProbeMarks.hover^(None);
      Effect.Ignore;
    }),
    Attr.on_click_js_of_ocaml(evt =>
      if (on_control(evt)) {
        Effect.Ignore;
      } else {
        show(None);
        globals.inject_global(JumpToTileInActiveEditor(item.id));
      }
    ),
  ];
};

let code_view = (item: item) =>
  span(~attrs=[Attr.classes(["ps-code"])], [text(item.code)]);

let mode_view = (item: item) =>
  span(~attrs=[Attr.classes(["ps-mode"])], [text(item.glyph)]);

let type_view = (item: item) =>
  span(~attrs=[Attr.classes(["ps-type"])], [text(item.typ)]);

let pin_view = (item: item): Node.t =>
  Option.value_map(item.key, ~default=span([]), ~f=key =>
    TypeProj.M.pin_view(~local=item.local, key, item.index, item.probe)
  );

let chip = (~globals: Globals.t, item: item): Node.t =>
  div(
    ~attrs=probe_attrs(~globals, ~name="ps-chip", item),
    [code_view(item), mode_view(item), type_view(item), pin_view(item)],
  );

let row = (~globals: Globals.t, item: item): Node.t =>
  div(
    ~attrs=probe_attrs(~globals, ~name="ps-row", item),
    [
      span(
        ~attrs=[Attr.classes(["ps-line"])],
        [
          text(
            Option.value_map(item.place, ~default="", ~f=p =>
              Int.to_string(p.line)
            ),
          ),
        ],
      ),
      code_view(item),
      mode_view(item),
      type_view(item),
      pin_view(item),
      TypeProj.M.remove_view(item.key, item.id),
    ],
  );

let set =
    (item: item, want: option(bool))
    : option((Id.t, Slicer.side, option((bool, list(TypFold.t))))) =>
  Option.map(item.key, ~f=((id, side)) =>
    (id, side, Option.map(want, ~f=pinned => (pinned, item.probe.folds)))
  );

let pin_all = (~probe, items: list(item)): Ui_effect.t(unit) =>
  probe(Action.SetStatics(List.filter_map(items, ~f=set(_, Some(true)))));

let unpin_all = (~probe, items: list(item)): Ui_effect.t(unit) => {
  JointSlicing.release(List.filter_map(items, ~f=item => item.key));
  probe(
    Action.SetStatics(List.filter_map(items, ~f=set(_, Some(false)))),
  );
};

let clear = (~probe, items: list(item)): Ui_effect.t(unit) =>
  Effect.Many([
    probe(Action.SetStatics(List.filter_map(items, ~f=set(_, None)))),
    ...List.filter_map(items, ~f=item =>
         Option.is_none(item.key)
           ? Some(probe(Action.RemoveDynamicType(item.id))) : None
       ),
  ]);

let menu =
    (~globals: Globals.t, ~probe, ~refresh, shelf: shelf, items: list(item))
    : Node.t => {
  let filtered = !String.is_empty(String.strip(filter^));
  let shown = in_code_order(List.filter(items, ~f=matches(filter^)));
  let close = () => {
    show(None);
    refresh();
  };
  let action = (~title, label, act) =>
    span(
      ~attrs=[
        Attr.classes(["sb-action"]),
        Attr.title(title),
        Attr.on_click(_ => act(~probe, shown)),
      ],
      [text(label ++ (filtered ? " shown" : " all"))],
    );
  let actions =
    switch (shelf) {
    | Pinned => [
        action(
          ~title="unpin these probes, keeping them in the code",
          "unpin",
          unpin_all,
        ),
      ]
    | Others => [
        action(
          ~title="pin these probes, adding them to the joint slice",
          "pin",
          pin_all,
        ),
        action(~title="remove these probes from the code", "clear", clear),
      ]
    };
  div(
    ~attrs=[
      Attr.classes(["ps-menu"]),
      Attr.on_focus(_ => Effect.Stop_propagation),
    ],
    [
      div(
        ~attrs=[Attr.classes(["ps-menu-head"])],
        [
          input(
            ~attrs=[
              Attr.classes(["ps-filter"]),
              Attr.type_("search"),
              Attr.placeholder("filter by code or type"),
              Attr.property("autocomplete", Js.Unsafe.inject("off")),
              Attr.string_property("value", filter^),
              Attr.on_input((_, query) => {
                filter := query;
                refresh();
              }),
              Attr.on_keydown(evt =>
                Effect.Many(
                  [Effect.Stop_propagation]
                  @ (
                    Float.equal(Js.to_float(evt##.keyCode), 27.)
                      ? [close()] : []
                  ),
                )
              ),
              Attr.on_copy(_ => Effect.Stop_propagation),
              Attr.on_paste(_ => Effect.Stop_propagation),
              Attr.on_cut(_ => Effect.Stop_propagation),
            ],
            (),
          ),
          ...List.is_empty(shown) ? [] : actions,
        ],
      ),
      ...List.is_empty(shown)
           ? [
             div(~attrs=[Attr.classes(["ps-none"])], [text("no match")]),
           ]
           : List.map(shown, ~f=row(~globals)),
    ],
  );
};

let shelf_view =
    (~globals: Globals.t, ~probe, ~refresh, shelf: shelf, items: list(item))
    : Node.t => {
  let items = List.filter(items, ~f=on_shelf(shelf));
  let any = !List.is_empty(items);
  let is_open = any && is_opened(shelf);
  let toggle = _ => {
    show(is_open || !any ? None : Some(shelf));
    refresh();
  };
  let name =
    switch (shelf) {
    | Pinned => "pinned"
    | Others => "others"
    };
  div(
    ~attrs=[Attr.classes(["ps-shelf"])],
    [
      span(
        ~attrs=[
          Attr.classes(
            ["ps-head"] @ (is_open ? ["open"] : []) @ (any ? [] : ["empty"]),
          ),
          Attr.title(
            any ? "list the " ++ name ++ " probes" : "none " ++ name,
          ),
          Attr.on_click(toggle),
        ],
        [
          text(name),
          span(
            ~attrs=[Attr.classes(["ps-count"])],
            [text(Int.to_string(List.length(items)))],
          ),
        ],
      ),
      div(
        ~attrs=[Attr.classes(["ps-items"])],
        List.map(items, ~f=chip(~globals))
        @ [
          span(
            ~attrs=[
              Attr.classes(["ps-more"]),
              Attr.title("list the " ++ name ++ " probes"),
              Attr.on_click(toggle),
            ],
            [],
          ),
        ],
      ),
      is_open ? menu(~globals, ~probe, ~refresh, shelf, items) : Node.none,
    ],
  );
};

let view = (~globals: Globals.t, ~probe, ~refresh, items: list(item)): Node.t => {
  let any_open =
    List.exists([Pinned, Others], ~f=shelf =>
      is_opened(shelf) && List.exists(items, ~f=on_shelf(shelf))
    );
  div(
    ~attrs=[Attr.classes(["probe-shelves"])],
    [
      any_open
        ? div(
            ~attrs=[
              Attr.classes(["ps-backdrop"]),
              Attr.on_click(_ => {
                show(None);
                refresh();
              }),
            ],
            [],
          )
        : Node.none,
      ...List.map(
           [Pinned, Others],
           ~f=shelf_view(~globals, ~probe, ~refresh, _, items),
         ),
    ],
  );
};

let gap = 6.;

let elements =
    (parent: Js.t(Dom_html.element), selector: string)
    : list(Js.t(Dom_html.element)) =>
  parent##querySelectorAll(Js.string(selector)) |> Dom.list_of_nodeList;

let fitting = (~width: float, ~more: float, ends: list(float)): int => {
  let n = List.length(ends);
  let within = w => List.count(ends, ~f=e => Float.(e <= w));
  within(width) == n ? n : within(width -. more -. gap);
};

let fit_shelf = (shelf: Js.t(Dom_html.element)): unit => {
  let left = Js.to_float(shelf##getBoundingClientRect##.left);
  let right = (el: Js.t(Dom_html.element)): float =>
    Js.to_float(el##getBoundingClientRect##.right) -. left;
  let chips = elements(shelf, ".ps-chip");
  let ends = List.map(chips, ~f=right);
  List.iter(
    elements(shelf, ".ps-more"),
    ~f=more => {
      let count =
        fitting(
          ~width=Float.of_int(shelf##.clientWidth),
          ~more=Float.max(30., Float.of_int(more##.offsetWidth)),
          ends,
        );
      let hidden = List.length(chips) - count;
      List.iteri(chips, ~f=(i, chip) =>
        chip##.style##.visibility :=
          Js.string(i < count ? "visible" : "hidden")
      );
      more##.style##.visibility :=
        Js.string(hidden > 0 ? "visible" : "hidden");
      let start = count == 0 ? 0. : List.nth_exn(ends, count - 1) +. gap;
      more##.style##.left := Js.string(Printf.sprintf("%.1fpx", start));
      more##setAttribute(
        Js.string("data-more"),
        Js.string("+" ++ Int.to_string(hidden)),
      );
    },
  );
};

let resizes: ref(bool) = ref(false);

let fit = (): unit => {
  let go = () =>
    switch (JsUtil.get_elem_by_id_opt("slicing-bar")) {
    | Some(bar) => List.iter(elements(bar, ".ps-items"), ~f=fit_shelf)
    | None => ()
    };
  if (! resizes^) {
    resizes := true;
    ignore(
      Dom_html.addEventListener(
        Dom_html.window,
        Dom_html.Event.resize,
        Dom_html.handler(_ => {
          go();
          Js._true;
        }),
        Js._false,
      ),
    );
  };
  go();
};
