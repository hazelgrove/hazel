open Util;
open Virtual_dom.Vdom;
open ProjectorBase;
open Language;
open TableCore;
open TableTransforms;
open Poly;

/* TableRenderer - A reusable module for rendering interactive tables with column operations */

[@deriving (show({ with_path: false }), sexp, yojson)]
type v = (list(option(string)), list(list(Exp.t))); /* (headers, rows) */

/* Nothing to persist: its only state is the open column menu (OpenMenu). */
[@deriving (show({ with_path: false }), sexp, yojson)]
type model = unit;
[@deriving (show({ with_path: false }), sexp, yojson)]
type action = unit;

[@deriving (show({ with_path: false }), sexp, yojson)]
type value = v;

/* Column menu items use the shared `Util.Menu` framework. */
type menu_data = list(Menu.item(unit => Ui_effect.t(unit)));

/* A drawer is drawn again for each letter typed, and in Many mode with up to
 * 30 tables. What depends only on a table's value is done once for it. */
let parsed: PhysMemo.t(Exp.t, option(v)) = PhysMemo.create();
type columns = {
  numeric: list(bool),
  widths: Lazy.t(list(int)),
};
let columns: PhysMemo.t(list(list(Exp.t)), columns) = PhysMemo.create();
/* By row: `parse` makes a list for each, so none is in two tables. */
let cells: PhysMemo.t(list(Exp.t), list(Node.t)) = PhysMemo.create();
let forget_cells = () => PhysMemo.clear(cells);

/* Parse an expression into table structure */
let parse = (_sort: Sort.t, exp: Exp.t) =>
  PhysMemo.find_or_add(parsed, exp, ~compute=() => parse_table(exp));

/* Initialize table model from parsed value */
let empty = ();
let init = (_: v) => empty;

/* Never auto-selected: any list of tuples parses as a table, and the
   rendering is much larger than the text it would replace. */
let auto_applies = (_: value): bool => false;

/* Header + data rows; each table row is one line-height tall (proj-table.css
 * zeroes cell padding and cells hold single-line abbreviated values). */
let drawer_rows = ((_, rows): v): int => List.length(rows) + 1;

/* Column menus and + act on the value */
let drawer_only = true;

/* Local builders that wrap Menu.item constructors with the column menu's
 * conventions: hover updates selection, tooltips on every leaf row. */
let leaf = (~tooltip, label, action) =>
  Menu.action_item(~tooltip, ~on_hover=true, label, action);

let submenu = (~tooltip, label, children) =>
  Menu.submenu_item(~tooltip, label, children);

/* Build the column menu as a single tree. Submenus carry their children
 * inline; `Util.Menu` walks the path and synthesises the Back row. */
let build_column_menu =
    (
      info: info,
      h: string,
      dyn_type: option(Typ.t),
      close: unit => Ui_effect.t(unit),
      parent: external_action => Ui_effect.t(unit),
    )
    : menu_data => {
  let column_type =
    dyn_type |> Option.bind(_, ~f=ty => get_column_type_from_ty(ty, h));
  let columns_opt = dyn_type |> Option.bind(_, ~f=get_columns);
  let can_move_left = can_move_column(columns_opt, h, true);
  let can_move_right = can_move_column(columns_opt, h, false);
  let apply = ts =>
    switch (to_segment(info, ts)) {
    | Some(seg) => Effect.Many([close(), parent(SetSyntax(seg))])
    | None => close()
    };

  let column_cls = Option.bind(column_type, ~f=atom_cls_of_typ);

  let filter_children = {
    let numeric_comparators: list((string, string, Operators.op_bin_num)) = [
      (
        "Greater than",
        "Keep rows where this column is greater than a value",
        GreaterThan,
      ),
      (
        "Greater than or equal",
        "Keep rows where this column is at least a value",
        GreaterThanOrEqual,
      ),
      (
        "Less than",
        "Keep rows where this column is less than a value",
        LessThan,
      ),
      (
        "Less than or equal",
        "Keep rows where this column is at most a value",
        LessThanOrEqual,
      ),
    ];
    let numeric_items =
      Option.value_map(column_cls, ~default=[], ~f=cls =>
        numeric_comparators
        |> List.filter_map(~f=((text, tooltip, op_num)) =>
             Operators.numeric_bin_op(cls, op_num)
             |> Option.map(~f=op =>
                  leaf(~tooltip, text, () =>
                    apply([filter_by_column(op, h)])
                  )
                )
           )
      );
    let poly_items = [
      leaf(~tooltip="Keep rows where this column equals a value", "Equals", () =>
        apply([filter_by_column(Poly(Equals), h)])
      ),
      leaf(
        ~tooltip="Keep rows where this column doesn't equal a value",
        "Not equal",
        () =>
        apply([filter_by_column(Poly(NotEquals), h)])
      ),
    ];
    let string_items =
      switch (column_cls) {
      | Some(String) => [
          leaf(
            ~tooltip="Keep rows where this column matches a regex pattern",
            "Matches regex",
            () =>
            apply([string_match_filter(h)])
          ),
        ]
      | _ => []
      };
    let custom_item =
      leaf(~tooltip="Write your own predicate over the row", "Custom…", () =>
        apply([custom_filter()])
      );
    numeric_items @ poly_items @ string_items @ [custom_item];
  };

  let transform_children = {
    let conversion_items =
      Option.value_map(column_cls, ~default=[], ~f=cls =>
        Atom.conversions_from(cls)
        |> List.map(~f=((func, to_)) => {
             let display = Atom.show_cls(to_);
             leaf(~tooltip="Convert column values to " ++ display, display, () =>
               apply([convert_column(h, func)])
             );
           })
      );
    conversion_items
    @ (!List.is_empty(conversion_items) ? [Menu.divider] : [])
    @ [
      leaf(~tooltip="Replace all values with holes", "Clear", () =>
        apply([clear_column(h)])
      ),
      leaf(
        ~tooltip=
          "Reassigns each value to itself; useful as a starting point for custom edits",
        "Identity",
        () =>
        apply([noop_column(h)])
      ),
    ];
  };

  let sort_children = [
    leaf(~tooltip="Sort from lowest to highest", "Ascending", () =>
      switch (sort_column(column_type, h, false)) {
      | Some(ts) => apply(ts)
      | None => close()
      }
    ),
    leaf(~tooltip="Sort from highest to lowest", "Descending", () =>
      switch (sort_column(column_type, h, true)) {
      | Some(ts) => apply(ts)
      | None => close()
      }
    ),
  ];

  let move_children =
    (
      can_move_left
        ? [
          leaf(
            ~tooltip="Move this column one position to the left",
            "Move Left",
            () =>
            switch (move_column(dyn_type, h, true)) {
            | Some(t) => apply([t])
            | None => close()
            }
          ),
        ]
        : []
    )
    @ (
      can_move_right
        ? [
          leaf(
            ~tooltip="Move this column one position to the right",
            "Move Right",
            () =>
            switch (move_column(dyn_type, h, false)) {
            | Some(t) => apply([t])
            | None => close()
            }
          ),
        ]
        : []
    );

  /* Root: structural actions, then submenus, then option-type actions. */
  let structural_items = [
    leaf(~tooltip="Remove this column from every row", "Drop Column", () =>
      apply([drop_column(h)])
    ),
    leaf(~tooltip="Change this column's label", "Rename", () => {
      let new_column_name = JsUtil.prompt("New column name:", h);
      switch (new_column_name) {
      | None => close()
      | Some(new_name) => apply([rename_column(h, new_name)])
      };
    }),
    leaf(~tooltip="Group rows by the values in this column", "Group By", () =>
      apply([group_by_column(h)])
    ),
  ];

  let sort_submenu =
    switch (sort_column(column_type, h, false)) {
    | Some(_) => [
        submenu(~tooltip="Sort rows by this column", "Sort", sort_children),
      ]
    | None => []
    };

  let filter_submenu =
    switch (column_cls) {
    | Some(_) => [
        submenu(
          ~tooltip="Keep rows matching a condition on this column",
          "Filter",
          filter_children,
        ),
      ]
    | None => []
    };

  let transform_submenu = [
    submenu(
      ~tooltip="Modify the values in this column",
      "Transform",
      transform_children,
    ),
  ];

  let move_submenu =
    can_move_left || can_move_right
      ? [
        submenu(
          ~tooltip="Reorder this column's position",
          "Move",
          move_children,
        ),
      ]
      : [];

  let data_items =
    sort_submenu @ filter_submenu @ transform_submenu @ move_submenu;

  let option_items =
    Option.exists(column_type, ~f=is_option_type)
      ? [
        leaf(
          ~tooltip="Remove rows where this column is None", "Drop Nones", () =>
          apply([drop_nones_column(h)])
        ),
        leaf(
          ~tooltip="Replace None values with a default you specify",
          "Provide Default",
          () =>
          apply([provide_default_column(h)])
        ),
      ]
      : [];

  structural_items
  @ (!List.is_empty(data_items) ? [Menu.divider] @ data_items : [])
  @ (!List.is_empty(option_items) ? [Menu.divider] @ option_items : []);
};

/* Build the column menu tree for a specific column. */
let items_for_column =
    (
      info: info,
      exp: Exp.t,
      headers: list(option(string)),
      close: unit => Ui_effect.t(unit),
      parent: external_action => Ui_effect.t(unit),
      col: int,
    )
    : menu_data =>
  switch (Option.join(List.nth(headers, col))) {
  | None => []
  | Some(name) =>
    let dyn_type =
      switch (get_type_from_info(info)) {
      | Some(_) as ty => ty
      | None => get_dynamic_type(exp)
      };
    build_column_menu(info, name, dyn_type, close, parent);
  };

/* Tells this table from the others on the page, by its probe and `scope` (the
   sample, in Many mode): they all draw the ids made from it. */
let table_key = (probe: Id.t, ~scope: string): string =>
  Id.to_string(probe) ++ (scope == "" ? "" : "-" ++ scope);
let column_menu = (probe: Id.t, ~scope: string, i: int): OpenMenu.owner => {
  probe,
  element: Printf.sprintf("column-menu-%s-%d", table_key(probe, ~scope), i),
};

/* Main table rendering function */
let render =
    (
      ~scope: string,
      ~max_rows: option(int),
      ~editor_active: bool,
      ~info: info,
      ~exp: Exp.t,
      ~value: value,
      ~view_seg: (Sort.t, Segment.t) => Node.t,
      ~model as (): model,
      ~local as _: action => Ui_effect.t(unit),
      ~parent: external_action => Ui_effect.t(unit),
      ~sort: Sort.t,
      _: unit,
    )
    : Node.t => {
  let is_readonly = sort != Sort.Exp;
  let (headers, rows) = value;
  let { numeric, widths } =
    PhysMemo.find_or_add(columns, rows, ~compute=() =>
      {
        numeric: numeric_columns(rows),
        widths: lazy(column_widths(info.utility, rows)),
      }
    );
  let menu_of = column_menu(info.id, ~scope);
  let menu_button_id = i =>
    Printf.sprintf(
      "column-menu-button-%s-%d",
      table_key(info.id, ~scope),
      i,
    );
  let make_menu_button = i =>
    Node.div(
      ~attrs=[
        Attr.id(menu_button_id(i)),
        /* `menu-trigger` exempts the button from MenuListener's
         * click-outside detection so opening + closing both flow
         * through the toggle. */
        Attr.classes(["icon", "closure-nav-button", "menu-trigger"]),
        Attr.on_click_js_of_ocaml(_ => OpenMenu.toggle(menu_of(i))),
        Attr.title("Column options"),
      ],
      [Node.text("⋮")],
    );

  let header_cells =
    List.mapi(
      ~f=
        (i, h) => {
          let (label_node, has_name) =
            switch (h) {
            | Some(name) => (
                Node.span(
                  ~attrs=[Attr.classes(["column-label"])],
                  [Node.text(name)],
                ),
                true,
              )
            | None => (WebUtil.empty_hole_svg(), false)
            };
          let menu_button = make_menu_button(i);
          let content = [
            label_node,
            is_readonly || !has_name ? Node.none : menu_button,
          ];

          let menu = menu_of(i);
          let menu_t = editor_active ? OpenMenu.state(menu) : None;
          let close = () => OpenMenu.close(menu);
          let items = () =>
            items_for_column(info, exp, headers, close, parent, i);
          if (editor_active) {
            ColumnMenuListener.sync(
              ~owner=menu.element,
              ~menu_open=Menu.is_open(menu_t),
              ~on_close=close,
              ~handle_key=
                key =>
                  Menu.key_dispatcher(
                    ~items=items(),
                    ~dispatch_menu=OpenMenu.update(menu),
                    ~dispatch_action=thunk => thunk(),
                    menu_t,
                    key,
                  ),
              (),
            );
          };
          let full_content =
            switch (h, menu_t) {
            | (Some(_), Some(_)) =>
              let menu_nodes =
                Menu.render(
                  ~inject_action=thunk => thunk(),
                  ~inject_menu=OpenMenu.update(menu),
                  ~item_class="named-menu-item",
                  ~items=items(),
                  menu_t,
                );
              let dir =
                Menu.direction_from_id(
                  ~menu_height=200.0,
                  ~menu_width=180.0,
                  menu_button_id(i),
                );
              let dir_class =
                switch (dir) {
                | { vertical: `Down, horizontal: `Right } => "cm-down-right"
                | { vertical: `Down, horizontal: `Left } => "cm-down-left"
                | { vertical: `Up, horizontal: `Right } => "cm-up-right"
                | { vertical: `Up, horizontal: `Left } => "cm-up-left"
                };
              /* A FloatingElement (position: fixed) at the corner of the
               * header cell it opens from, as the boxes around a table
               * clip: the box a cell's code scrolls in (cell.css) and a
               * scrolling drawer. The .cm-* class translates the menu to
               * open away from that corner. */
              let float_attrs = [
                Attr.create("data-float-anchor-class", "menu-open"),
                Attr.create(
                  "data-float-anchor-edge",
                  switch (dir.vertical) {
                  | `Down => "bottom"
                  | `Up => "top"
                  },
                ),
                Attr.create(
                  "data-float-anchor-edge-x",
                  switch (dir.horizontal) {
                  | `Right => "left"
                  | `Left => "right"
                  },
                ),
                Attr.create("data-float-local-top", "0"),
                Attr.create("data-float-local-left", "0"),
                Attr.create(
                  "style",
                  "position: fixed; visibility: hidden; top: 0; left: 0;",
                ),
              ];
              content
              @ [
                Node.div(
                  ~attrs=[
                    Attr.id(menu.element),
                    Attr.classes([
                      "context-menu",
                      "column-menu",
                      "floating-fixed",
                      dir_class,
                    ]),
                    ...float_attrs,
                  ],
                  [
                    WebUtil.div_c(
                      "group",
                      [WebUtil.div_c("contents", menu_nodes)],
                    ),
                  ],
                ),
              ];
            | _ => content
            };
          Node.th(
            ~attrs=
              (Menu.is_open(menu_t) ? [Attr.classes(["menu-open"])] : [])
              @ numeric_attrs(numeric, i),
            full_content,
          );
        },
      headers,
    );

  let header_cells =
    if (!is_readonly) {
      header_cells
      @ [
        Node.th(
          ~attrs=[
            Attr.classes(["add-column-header"]),
            Attr.on_click_js_of_ocaml(_ =>
              switch (to_segment(info, [add_column()])) {
              | Some(seg) => parent(SetSyntax(seg))
              | None => Effect.Ignore
              }
            ),
            Attr.create("title", "Add column"),
          ],
          [Node.text("+")],
        ),
      ];
    } else {
      header_cells;
    };

  let row = (row: list(Exp.t)): list(Node.t) => {
    let cells =
      PhysMemo.find_or_add(cells, row, ~compute=() =>
        row_cells(~numeric, info.utility, view_seg, row)
      );
    is_readonly ? cells : cells @ [Node.td([])];
  };
  switch (max_rows) {
  | Some(max_rows) when List.length(rows) + 1 > max_rows =>
    table_preview(
      ~max_rows,
      ~widths=Lazy.force(widths),
      ~header_cells,
      ~row,
      rows,
    )
  | Some(_)
  | None => table_view(~header_cells, ~rows=List.map(~f=row, rows))
  };
};

let update = ((): model, (): action): model => ();

let table_icon =
  SvgUtil.simple_icon(
    ~view="0 0 8 8",
    [
      "m 1.32307 3.96929 a 0.2645835 0.2645835 0 0 0 -0.26563 0.26367 0.2645835 0.2645835 0 0 0 0.26563 0.26562 h 5.82031 a 0.2645835 0.2645835 0 0 0 0.26562 -0.26562 0.2645835 0.2645835 0 0 0 -0.26562 -0.26367 z",
      "m 1.85236 1.05913 c -0.43516 0 -0.79492 0.35781 -0.79492 0.79297 v 4.76172 c 0 0.43517 0.35976 0.79492 0.79492 0.79492 h 4.76172 c 0.43517 0 0.79492 -0.35975 0.79492 -0.79492 v -4.76172 c 0 -0.43516 -0.35975 -0.79297 -0.79492 -0.79297 z m 0 0.5293 h 4.76172 c 0.15117 0 0.26563 0.11251 0.26563 0.26367 v 4.76172 c 0 0.15117 -0.11446 0.26562 -0.26563 0.26562 h -4.76172 c -0.15115 0 -0.26562 -0.11445 -0.26562 -0.26562 v -4.76172 c 0 -0.15116 0.11447 -0.26367 0.26562 -0.26367 z",
      "m 1.32307 5.42437 a 0.2645835 0.2645835 0 0 0 -0.26563 0.26367 0.2645835 0.2645835 0 0 0 0.26563 0.26562 h 5.82031 a 0.2645835 0.2645835 0 0 0 0.26562 -0.26562 0.2645835 0.2645835 0 0 0 -0.26562 -0.26367 z",
      "m 5.02619 2.91069 v 4.23243 h 0.5293 v -4.23243 z",
      "m 2.91096 2.91069 v 4.23243 h 0.52929 v -4.23243 z",
      "m 1.32307 2.51421 a 0.2645835 0.2645835 0 0 0 -0.26563 0.26367 0.2645835 0.2645835 0 0 0 0.26563 0.26563 h 5.82031 a 0.2645835 0.2645835 0 0 0 0.26562 -0.26563 0.2645835 0.2645835 0 0 0 -0.26562 -0.26367 z",
    ],
  );
let badge =
  Node.span(
    ~attrs=[
      Attr.classes(["table-badge"]),
      Attr.title("Click to view as table"),
    ],
    [table_icon],
  );
