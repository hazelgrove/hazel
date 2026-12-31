open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;
open Language;

/* Debug sidebar panel: dumps the statics Info metadata for the term under the
   cursor. Intended for developers — wired up behind `show_debug_panel`.

   Has two display modes, toggled at the top of the panel:
   - Rendered (default): types and terms are pretty-printed via CodeViewable.
   - Raw: every field is dumped via its derived `show`. */

let code_settings = CodeViewable.code_view_settings;

/* Same as code_settings but lets the pretty-printer break across lines for
   terms/types that naturally span multiple lines (let/case bodies, large
   records, ...). Used for the standalone term and type fields; context rows
   keep code_settings so each `name : type` row stays on one line. */
let code_settings_ml: Haz3lcore.ExpToSegment.Settings.t = {
  ...code_settings,
  inline: false,
};

/* Copy the type as syntax without display tags, with empty
   (convex) holes shown explicitly as `?`. Used by the ctx/co_ctx copy text,
   which has no single pasteable segment to round-trip, so a cut type has `?`
   too (CutTypes). */
let typ_to_text = (~settings, typ: Typ.t): string =>
  Haz3lcore.Printer.of_segment(
    ~holes="?",
    Haz3lcore.TypToSegment.typ_to_segment(
      ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
      ~settings,
      typ,
    )
    |> Haz3lcore.CutTypes.to_copy,
  );

/* Copy a rendered term/type the way the editor does: the printed text shows
   empty holes explicitly as `?`, and the source segment is cached against that
   text so pasting back into Hazel restores the real (implicit) holes, while
   pasting into a plain text editor yields the `?` text. */
let copy_segment = (segment: Haz3lcore.Segment.t): Effect.t(unit) => {
  let segment = Haz3lcore.CutTypes.to_copy(segment);
  let str = Haz3lcore.Printer.of_segment(~holes="?", segment);
  Effect.Many([
    Effect.of_sync_fun(
      () => Haz3lcore.Parser.set_segment_cache(Some(segment), str),
      (),
    ),
    Util.JsUtil.write_clipboard(str),
  ]);
};

/* Copy button; `on_copy` runs only on click (not when the field is built) and
   is revealed on field hover via CSS so it doesn't clutter the list. */
let copy_button = (on_copy: unit => Effect.t(unit)): Node.t =>
  span(
    ~attrs=[
      clss(["debug-copy-button"]),
      Attr.title("Copy to clipboard"),
      Attr.on_click_js_of_ocaml(_ => on_copy()),
    ],
    [text({|⧉|})],
  );

/* Label row: optional collapse chevron, the field name, and (when `copy` is
   given) a copy button carrying the raw `show` text. */
let label_row =
    (
      ~chevron: list(Node.t)=[],
      ~copy: option(unit => Effect.t(unit))=None,
      label: string,
    )
    : Node.t =>
  div_c(
    "debug-field-label",
    chevron
    @ [span_c("debug-field-name", [text(label)])]
    @ (
      switch (copy) {
      | None => []
      | Some(f) => [copy_button(f)]
      }
    ),
  );

/* Collapsible section header; clicking toggles visibility of `fields`. The
   fields are a thunk so a collapsed section builds none of them — and since
   the panel only ever renders the single section under the cursor, that is
   the dominant cost. Collapse state is keyed by the section title. */
let section =
    (~globals: Globals.t, title: string, fields: unit => list(Node.t))
    : list(Node.t) => {
  let collapsed =
    !SidebarModel.Settings.is_debug_expanded(title, globals.settings.sidebar);
  let title_node =
    div(
      ~attrs=[
        clss(["debug-section-title"]),
        Attr.on_click_js_of_ocaml(_ =>
          globals.inject_global(Set(Sidebar(ToggleDebugExpanded(title))))
        ),
      ],
      [
        span_c("debug-section-chevron", [text(collapsed ? {|▸|} : {|▾|})]),
        text(title),
      ],
    );
  [title_node] @ (collapsed ? [] : fields());
};

let field_node =
    (
      ~copy: option(unit => Effect.t(unit))=None,
      label: string,
      body: Node.t,
    )
    : Node.t =>
  div_c(
    "debug-field",
    [label_row(~copy, label), div_c("debug-field-value", [body])],
  );

let field_str = (label: string, body: string): Node.t =>
  div_c(
    "debug-field",
    [
      label_row(~copy=Some(() => Util.JsUtil.write_clipboard(body)), label),
      pre(~attrs=[clss(["debug-field-value", "raw"])], [text(body)]),
    ],
  );

/* A collapsible field for heavy values (contexts, term dumps). The body is a
   thunk so a collapsed field renders nothing below its label, and `copy` is a
   thunk so the raw `show` only runs on click. Collapse state is keyed by the
   field label. */
let field_collapsible =
    (
      ~globals: Globals.t,
      ~copy: unit => Effect.t(unit),
      ~body: unit => Node.t,
      label: string,
    )
    : Node.t => {
  let collapsed =
    !SidebarModel.Settings.is_debug_expanded(label, globals.settings.sidebar);
  let chevron =
    span(
      ~attrs=[
        clss(["debug-field-chevron"]),
        Attr.on_click_js_of_ocaml(_ =>
          globals.inject_global(Set(Sidebar(ToggleDebugExpanded(label))))
        ),
      ],
      [text(collapsed ? {|▸|} : {|▾|})],
    );
  div_c(
    "debug-field",
    [label_row(~chevron=[chevron], ~copy=Some(copy), label)]
    @ (collapsed ? [] : [body()]),
  );
};

let field_typ =
    (~globals, ~raw, ~ctx, ~together=?, label: string, typ: Typ.t): Node.t =>
  if (raw) {
    field_str(label, Typ.show(Typ.cut_to_show(typ)));
  } else {
    field_node(
      ~copy=
        Some(
          () =>
            copy_segment(
              Haz3lcore.TypToSegment.typ_to_segment(
                ~ctx,
                ~settings=code_settings_ml,
                typ,
              ),
            ),
        ),
      label,
      CodeViewable.view_linked_typ(
        ~globals,
        ~ctx,
        ~together?,
        ~settings=code_settings_ml,
        typ,
      ),
    );
  };

let field_any = (~globals, ~raw, label: string, any: Any.t): Node.t =>
  field_collapsible(
    ~globals,
    ~copy=
      () =>
        raw
          ? Util.JsUtil.write_clipboard(Any.show(any))
          : copy_segment(
              Haz3lcore.ExpToSegment.any_to_segment(
                ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
                ~settings=code_settings_ml,
                any,
              ),
            ),
    ~body=
      () =>
        raw
          ? pre(
              ~attrs=[clss(["debug-field-value", "raw"])],
              [text(Any.show(any))],
            )
          : div_c(
              "debug-field-value",
              [
                CodeViewable.view_any(
                  ~globals,
                  ~settings=code_settings_ml,
                  any,
                ),
              ],
            ),
    label,
  );

let id_str = (id: Id.t): string => Id.to_string(id);

let ctx_row = (label: Node.t, body: option(Node.t)): Node.t =>
  div_c(
    "debug-ctx-row",
    [div_c("debug-ctx-name", [label])]
    @ (
      switch (body) {
      | None => []
      | Some(b) => [div_c("debug-ctx-body", [b])]
      }
    ),
  );

let ctx_entry_node = (~globals, ~ctx, entry: Ctx.entry): Node.t => {
  let typ_node = CodeViewable.view_linked_typ(~globals, ~ctx);
  switch (entry) {
  | VarEntry({ name, typ, _ }) =>
    ctx_row(text(TyVar.written(name) ++ " :"), Some(typ_node(typ)))
  | ConstructorEntry({ name, typ, _ }) =>
    ctx_row(
      text("ctor " ++ TyVar.written(name) ++ " :"),
      Some(typ_node(~of_constructor=true, typ)),
    )
  | TVarEntry({ name, kind: Singleton(ty), _ }) =>
    ctx_row(text("type " ++ TyVar.show(name) ++ " ="), Some(typ_node(ty)))
  | TVarEntry({ name, kind: Abstract, _ }) =>
    ctx_row(text("type " ++ TyVar.show(name)), None)
  | TVarEntry({ name, kind: Called(called), _ }) =>
    ctx_row(
      text("type " ++ TyVar.show(name) ++ ", called " ++ called),
      None,
    )
  | LivelitEntry(_) => ctx_row(text("livelit"), None)
  | TheoremEntry({ name, _ }) => ctx_row(text("theorem " ++ name), None)
  };
};

let ctx_view_rendered = (~globals, ctx: Ctx.t): Node.t =>
  switch (ctx.entries) {
  | [] => div_c("debug-ctx-empty", [text("(empty)")])
  | entries =>
    div_c("debug-ctx", List.map(~f=ctx_entry_node(~globals, ~ctx), entries))
  };

let co_ctx_entry_node =
    (~globals, ~ctx, name: Var.t, entries: list(CoCtx.entry)): Node.t => {
  let uses =
    List.map(
      ~f=
        (e: CoCtx.entry) =>
          div_c(
            "debug-coctx-use",
            [
              text(": "),
              CodeViewable.view_linked_typ(~globals, ~ctx, e.expected_ty),
            ],
          ),
      entries,
    );
  div_c(
    "debug-coctx-var",
    [div_c("debug-ctx-name", [text(name)])] @ uses,
  );
};

let co_ctx_hole_marker = "(contains a hole)";

let co_ctx_view_rendered = (~globals, ~ctx, co_ctx: CoCtx.t): Node.t => {
  let rows =
    List.map(
      ~f=
        ((name, entries)) =>
          co_ctx_entry_node(~globals, ~ctx, name, entries),
      co_ctx.uses,
    )
    @ (
      co_ctx.has_hole
        ? [
          div_c(
            "debug-coctx-var debug-ctx-empty",
            [text(co_ctx_hole_marker)],
          ),
        ]
        : []
    );
  switch (rows) {
  | [] => div_c("debug-ctx-empty", [text("(empty)")])
  | [_, ..._] => div_c("debug-coctx", rows)
  };
};

/* Copy the ctx/co_ctx layout as syntax (raw mode copies `show`). */
let ctx_entry_text = (entry: Ctx.entry): string =>
  switch (entry) {
  | VarEntry({ name, typ, _ }) =>
    TyVar.written(name) ++ " : " ++ typ_to_text(~settings=code_settings, typ)
  | ConstructorEntry({ name, typ, _ }) =>
    "ctor "
    ++ TyVar.written(name)
    ++ " : "
    ++ typ_to_text(~settings=code_settings, typ)
  | TVarEntry({ name, kind: Singleton(ty), _ }) =>
    "type "
    ++ TyVar.show(name)
    ++ " = "
    ++ typ_to_text(~settings=code_settings, ty)
  | TVarEntry({ name, kind: Abstract, _ }) => "type " ++ TyVar.show(name)
  | TVarEntry({ name, kind: Called(called), _ }) =>
    "type " ++ TyVar.show(name) ++ ", called " ++ called
  | LivelitEntry(_) => "livelit"
  | TheoremEntry({ name, _ }) => "theorem " ++ name
  };

let ctx_to_text = (ctx: Ctx.t): string =>
  switch (ctx.entries) {
  | [] => "(empty)"
  | entries => String.concat(~sep="\n", List.map(~f=ctx_entry_text, entries))
  };

let co_ctx_to_text = (co_ctx: CoCtx.t): string => {
  let rows =
    List.map(
      ~f=
        ((name, entries)) =>
          name
          ++ String.concat(
               ~sep="",
               List.map(
                 ~f=
                   (e: CoCtx.entry) =>
                     "\n  : "
                     ++ typ_to_text(~settings=code_settings, e.expected_ty),
                 entries,
               ),
             ),
      co_ctx.uses,
    )
    @ (co_ctx.has_hole ? [co_ctx_hole_marker] : []);
  switch (rows) {
  | [] => "(empty)"
  | [_, ..._] => String.concat(~sep="\n", rows)
  };
};

let field_ctx = (~globals, ~raw, label: string, ctx: Ctx.t): Node.t =>
  field_collapsible(
    ~globals,
    ~copy=
      () =>
        Util.JsUtil.write_clipboard(raw ? Ctx.show(ctx) : ctx_to_text(ctx)),
    ~body=
      () =>
        raw
          ? pre(
              ~attrs=[clss(["debug-field-value", "raw"])],
              [text(Ctx.show(ctx))],
            )
          : div_c("debug-field-value", [ctx_view_rendered(~globals, ctx)]),
    label,
  );

let field_co_ctx =
    (~globals, ~raw, ~ctx, label: string, co_ctx: CoCtx.t): Node.t =>
  field_collapsible(
    ~globals,
    ~copy=
      () =>
        Util.JsUtil.write_clipboard(
          raw ? CoCtx.show(co_ctx) : co_ctx_to_text(co_ctx),
        ),
    ~body=
      () =>
        raw
          ? pre(
              ~attrs=[clss(["debug-field-value", "raw"])],
              [text(CoCtx.show(co_ctx))],
            )
          : div_c(
              "debug-field-value",
              [co_ctx_view_rendered(~globals, ~ctx, co_ctx)],
            ),
    label,
  );

let ancestors_str = (ancestors: Info.ancestors): string =>
  switch (ancestors) {
  | [] => "[]"
  | _ =>
    "[" ++ String.concat(~sep=", ", List.map(~f=id_str, ancestors)) ++ "]"
  };

let marks_str = (marks: list(Mark.t)): string =>
  switch (marks) {
  | [] => "[]"
  | _ =>
    "[\n  "
    ++ String.concat(~sep=",\n  ", List.map(~f=Mark.show, marks))
    ++ "\n]"
  };

let warnings_str = (warnings: list(Warning.list_item)): string =>
  switch (warnings) {
  | [] => "[]"
  | _ =>
    "[\n  "
    ++ String.concat(
         ~sep=",\n  ",
         List.map(~f=Warning.show_list_item, warnings),
       )
    ++ "\n]"
  };

let label_inference_str = (li: option(Info.label_inference(_))): string =>
  switch (li) {
  | None => "None"
  | Some(SingletonLabelInference({ label, _ })) =>
    "SingletonLabelInference(" ++ label ++ ")"
  | Some(MultiLabelInference({ reordered, introduced_labels, matched: _ })) =>
    sprintf(
      "MultiLabelInference(reordered=%b, introduced=[%s])",
      reordered,
      String.concat(~sep=", ", introduced_labels),
    )
  };

let exp_view = (~globals, ~raw, info: Info.exp): list(Node.t) =>
  section(
    ~globals,
    "InfoExp",
    () => {
      let typ =
        field_typ(
          ~globals,
          ~raw,
          ~ctx=info.typ_ctx,
          ~together=[info.syn_ty, info.ana, info.elab_syn_ty],
        );

      [
        field_str("id", id_str(Exp.rep_id(info.user_term))),
        field_str("cls", Cls.show(info.cls)),
        field_str("ancestors", ancestors_str(info.ancestors)),
        field_any(~globals, ~raw, "user_term", Exp(info.user_term)),
        field_any(~globals, ~raw, "elab_term", Exp(info.elab_term)),
        typ("ana", info.ana),
        typ("syn_ty", info.syn_ty),
        typ("elab_syn_ty", info.elab_syn_ty),
        field_str("marks", marks_str(info.marks)),
        field_str("warnings", warnings_str(info.warnings)),
        field_ctx(~globals, ~raw, "ctx", info.ctx),
        field_co_ctx(~globals, ~raw, ~ctx=info.ctx, "co_ctx", info.co_ctx),
        field_str(
          "label_inference",
          label_inference_str(info.label_inference),
        ),
        field_str(
          "inferred_label",
          Option.value(info.inferred_label, ~default="None"),
        ),
      ];
    },
  );

let pat_view = (~globals, ~raw, info: Info.pat): list(Node.t) =>
  section(
    ~globals,
    "InfoPat",
    () => {
      let typ =
        field_typ(
          ~globals,
          ~raw,
          ~ctx=info.ctx,
          ~together=[info.syn_ty, info.ana, info.ty],
        );

      [
        field_str("id", id_str(Pat.rep_id(info.user_term))),
        field_str("cls", Cls.show(info.cls)),
        field_str("ancestors", ancestors_str(info.ancestors)),
        field_any(~globals, ~raw, "user_term", Pat(info.user_term)),
        field_any(~globals, ~raw, "elab_term", Pat(info.elab_term)),
        typ("ana", info.ana),
        typ("syn_ty", info.syn_ty),
        typ("ty", info.ty),
        field_str("marks", marks_str(info.marks)),
        field_str("warnings", warnings_str(info.warnings)),
        field_ctx(~globals, ~raw, "ctx", info.ctx),
        field_co_ctx(~globals, ~raw, ~ctx=info.ctx, "co_ctx", info.co_ctx),
        field_str("constraint_", Coverage.Constraint.show(info.constraint_)),
        field_str(
          "label_inference",
          label_inference_str(info.label_inference),
        ),
        field_str(
          "inferred_label",
          Option.value(info.inferred_label, ~default="None"),
        ),
      ];
    },
  );

let typ_view = (~globals, ~raw, info: Info.typ): list(Node.t) =>
  section(~globals, "InfoTyp", () =>
    [
      field_str("id", id_str(Typ.rep_id(info.user_term))),
      field_str("cls", Cls.show(info.cls)),
      field_str("ancestors", ancestors_str(info.ancestors)),
      field_typ(~globals, ~raw, ~ctx=info.ctx, "user_term", info.user_term),
      field_str("expects", TypExpectation.show(info.expects)),
      field_str("typ_kind", TypKind.to_string(info.typ_kind)),
      field_str("marks", marks_str(info.marks)),
      field_ctx(~globals, ~raw, "ctx", info.ctx),
    ]
  );

let tpat_view = (~globals, ~raw, info: Info.tpat): list(Node.t) =>
  section(~globals, "InfoTPat", () =>
    [
      field_str("id", id_str(TPat.rep_id(info.user_term))),
      field_str("cls", Cls.show(info.cls)),
      field_str("ancestors", ancestors_str(info.ancestors)),
      field_any(~globals, ~raw, "user_term", TPat(info.user_term)),
      field_str("marks", marks_str(info.marks)),
      field_ctx(~globals, ~raw, "ctx", info.ctx),
    ]
  );

let secondary_view = (~globals, s: Info.secondary): list(Node.t) =>
  section(~globals, "Secondary", () =>
    [
      field_str("id", id_str(s.id)),
      field_str("cls", Cls.show(s.cls)),
      field_str("sort", Sort.show(s.sort)),
    ]
  );

let mod_view = (~globals, ~raw, m: Info.mod_): list(Node.t) =>
  section(~globals, "InfoMod", () =>
    [
      field_str("id", id_str(m.id)),
      field_str("cls", Cls.show(m.cls)),
      field_str("sort", Sort.show(m.sort)),
      field_str("ancestors", ancestors_str(m.ancestors)),
      field_ctx(~globals, ~raw, "ctx", m.ctx),
    ]
  );

let sig_view = (~globals, ~raw, s: Info.sig_): list(Node.t) =>
  section(~globals, "InfoSig", () =>
    [
      field_str("id", id_str(s.id)),
      field_str("cls", Cls.show(s.cls)),
      field_str("marks", marks_str(s.marks)),
      field_str("sort", Sort.show(s.sort)),
      field_str("ancestors", ancestors_str(s.ancestors)),
      field_ctx(~globals, ~raw, "ctx", s.ctx),
    ]
  );

let mpat_view = (~globals, ~raw, m: Info.mpat): list(Node.t) =>
  section(~globals, "InfoMPat", () =>
    [
      field_str("id", id_str(m.id)),
      field_str("cls", Cls.show(m.cls)),
      field_str("marks", marks_str(m.marks)),
      field_str("sort", Sort.show(m.sort)),
      field_str("ancestors", ancestors_str(m.ancestors)),
      field_ctx(~globals, ~raw, "ctx", m.ctx),
    ]
  );

let label_view = (~globals, ~raw, l: Info.label): list(Node.t) =>
  section(~globals, "InfoLabel", () =>
    [
      field_str("id", id_str(Label.rep_id(l.user_term))),
      field_str("cls", Cls.show(l.cls)),
      field_str("marks", marks_str(l.marks)),
      field_str(
        "dot_labels",
        "[" ++ String.concat(~sep=", ", Lazy.force(l.dot_labels)) ++ "]",
      ),
      field_str(
        "labels_to_apply",
        "[" ++ String.concat(~sep=", ", Lazy.force(l.labels_to_apply)) ++ "]",
      ),
      field_str("ancestors", ancestors_str(l.ancestors)),
      field_ctx(~globals, ~raw, "ctx", l.ctx),
    ]
  );

let hyp_view = (~globals, ~raw, h: Info.hyp): list(Node.t) =>
  section(~globals, "InfoHyp", () =>
    [
      field_str("id", id_str(h.id)),
      field_str("cls", Cls.show(h.cls)),
      field_str("marks", marks_str(h.marks)),
      field_str("ancestors", ancestors_str(h.ancestors)),
      field_ctx(~globals, ~raw, "ctx", h.ctx),
    ]
  );

let drv_view = (~globals, _: DrvInfo.t): list(Node.t) =>
  section(~globals, "InfoDrv", () => [field_str("(see DrvInfo)", "—")]);

let info_view = (~globals, ~raw, ci: Info.t): list(Node.t) =>
  switch (ci) {
  | InfoExp(i) => exp_view(~globals, ~raw, i)
  | InfoPat(i) => pat_view(~globals, ~raw, i)
  | InfoTyp(i) => typ_view(~globals, ~raw, i)
  | InfoTPat(i) => tpat_view(~globals, ~raw, i)
  | InfoMod(m) => mod_view(~globals, ~raw, m)
  | InfoSig(s) => sig_view(~globals, ~raw, s)
  | InfoMPat(m) => mpat_view(~globals, ~raw, m)
  | InfoLabel(l) => label_view(~globals, ~raw, l)
  | InfoHyp(h) => hyp_view(~globals, ~raw, h)
  | Secondary(s) => secondary_view(~globals, s)
  | InfoDrv(d) => drv_view(~globals, d)
  };

/* ---- Syntax sections: the syntactic/zipper layer under the cursor, ----
   orthogonal to the statics Info above. Sourced from cursor.indicated_piece
   and cursor.editor (zipper + cached syntax). */

let shape_str = (s: Haz3lcore.Nib.Shape.t): string =>
  Haz3lcore.Nib.Shape.show(s);

let sort_str = (s: Sort.t): string => Sort.to_string(s);

/* The tile/grout/secondary/projector immediately under the caret. */
let indicated_piece_fields = (p: Haz3lcore.Piece.t): list(Node.t) =>
  [field_str("id", id_str(Haz3lcore.Piece.id(p)))]
  @ Haz3lcore.Piece.get(
      (w: Haz3lcore.Secondary.t) => {
        let kind =
          Haz3lcore.Secondary.is_comment(w)
            ? "comment"
            : Haz3lcore.Secondary.is_linebreak(w) ? "linebreak" : "whitespace";
        [
          field_str("kind", "Secondary (" ++ kind ++ ")"),
          field_str(
            "content",
            String.escaped(Haz3lcore.Secondary.get_string(w.content)),
          ),
        ];
      },
      (g: Haz3lcore.Grout.t) =>
        [
          field_str("kind", "Grout"),
          field_str(
            "shape",
            switch (g.shape) {
            | Haz3lcore.Grout.Convex => "Convex"
            | Concave => "Concave"
            },
          ),
        ],
      (t: Haz3lcore.Tile.t) => {
        let (l, r) = Haz3lcore.Tile.shapes(t);
        [
          field_str("kind", "Tile"),
          field_str(
            "label",
            String.concat(~sep=" ", Haz3lcore.Tile.label(t)),
          ),
          field_str("mold.out", sort_str(Haz3lcore.Tile.mold(t).out)),
          field_str(
            "mold.in_",
            "["
            ++ String.concat(
                 ~sep=", ",
                 List.map(~f=sort_str, Haz3lcore.Tile.mold(t).in_),
               )
            ++ "]",
          ),
          field_str("nibs", shape_str(l) ++ " … " ++ shape_str(r)),
          field_str(
            "shards",
            "["
            ++ String.concat(
                 ~sep=", ",
                 List.map(~f=string_of_int, t.shards),
               )
            ++ "]",
          ),
          field_str("children", string_of_int(List.length(t.children))),
          field_str(
            "complete",
            string_of_bool(Haz3lcore.Tile.is_complete(t)),
          ),
        ];
      },
      _ => [field_str("kind", "Projector")],
      p,
    );

/* Caret, selection, and missing shards from the editor's zipper. */
let zipper_fields = (z: Haz3lcore.Zipper.t): list(Node.t) => {
  let sel = z.selection;
  let missing = Haz3lcore.Zipper.local_missing_shards(z);
  [
    field_str("caret", Haz3lcore.CaretBase.show(z.caret)),
    field_str("selection.focus", Util.Direction.show(sel.focus)),
    field_str("selection.pieces", string_of_int(List.length(sel.content))),
    field_str(
      "selection.empty",
      string_of_bool(Haz3lcore.Selection.is_empty(sel)),
    ),
    field_str(
      "missing shards (local)",
      string_of_int(List.length(missing)) ++ " tile(s)",
    ),
  ];
};

/* Layout position of the indicated piece, from the measured cache. */
let measured_fields =
    (p: Haz3lcore.Piece.t, measured: Haz3lcore.Measured.t): list(Node.t) =>
  switch (Haz3lcore.Measured.find_by_id(Haz3lcore.Piece.id(p), measured)) {
  | None => [field_str("measurement", "(not measured)")]
  | Some({ origin, last }) => [
      field_str("origin", sprintf("row %d, col %d", origin.row, origin.col)),
      field_str("last", sprintf("row %d, col %d", last.row, last.col)),
    ]
  };

/* Whole-editor / segment summary. */
let editor_fields = (editor: Haz3lcore.Editor.t): list(Node.t) => {
  let syntax = editor.syntax;
  [
    field_str("root sort", sort_str(editor.root)),
    field_str("syntax stale", string_of_bool(syntax.old)),
    field_str("segment pieces", string_of_int(List.length(syntax.segment))),
    field_str(
      "projectors",
      string_of_int(List.length(syntax.projector_list)),
    ),
    field_str(
      "missing shards (global)",
      string_of_int(List.length(syntax.missing_shards)) ++ " tile(s)",
    ),
  ];
};

let syntax_view = (~globals, ~cursor: Cursor.cursor(_)): list(Node.t) => {
  let piece_sec =
    switch (cursor.indicated_piece) {
    | None => []
    | Some(p) =>
      section(~globals, "Indicated Piece", () => indicated_piece_fields(p))
    };
  let (zipper_sec, measured_sec, editor_sec) =
    switch (cursor.editor) {
    | None => ([], [], [])
    | Some(editor) =>
      let zipper_sec =
        section(~globals, "Caret & Selection", () =>
          zipper_fields(editor.state.zipper)
        );
      let measured_sec =
        switch (cursor.indicated_piece) {
        | None => []
        | Some(p) =>
          section(~globals, "Measured", () =>
            measured_fields(p, editor.syntax.measured)
          )
        };
      let editor_sec =
        section(~globals, "Segment", () => editor_fields(editor));
      (zipper_sec, measured_sec, editor_sec);
    };
  piece_sec @ zipper_sec @ measured_sec @ editor_sec;
};

let toggle_bar = (~globals: Globals.t): Node.t => {
  let raw = globals.settings.sidebar.debug_show_raw;
  let on_click = _ => globals.inject_global(Set(Sidebar(ToggleDebugRaw)));
  div_c(
    "debug-toggle-bar",
    [
      div_c(
        "debug-toggle-label",
        [text(raw ? "Showing raw internal structure" : "Showing rendered")],
      ),
      div(
        ~attrs=[
          clss(["debug-toggle-button"]),
          Attr.on_click_js_of_ocaml(on_click),
          Attr.title("Toggle between rendered code and raw `show` output"),
        ],
        [text(raw ? "Show rendered" : "Show raw")],
      ),
    ],
  );
};

/* Render a debug section (DebugSection.S) inside the collapsible `section`
   wrapper, so a section module only provides its title + body. */
let render_section = (module S: DebugSection.S, ~globals): list(Node.t) =>
  section(~globals, S.title, () => S.view(~globals));

let view = (~globals: Globals.t, ~cursor: Cursor.cursor(_)): Node.t => {
  let raw = globals.settings.sidebar.debug_show_raw;
  div(
    ~attrs=[Attr.id("debug-sidebar"), clss(["panel"])],
    [
      div_c("panel-title-bar", [text("Debug — Cursor Info")]),
      toggle_bar(~globals),
      div_c(
        "panel-body",
        {
          let info_sections =
            switch (cursor.info) {
            | None => []
            | Some(ci) => info_view(~globals, ~raw, ci)
            };
          let syntax_sections = syntax_view(~globals, ~cursor);
          let cursor_sections =
            switch (info_sections, syntax_sections) {
            | ([], []) => [text("No info at cursor.")]
            | _ => info_sections @ syntax_sections
            };
          /* Metrics render regardless of cursor state. */
          cursor_sections
          @ render_section((module WorkerMessagingSection), ~globals)
          @ render_section((module EvaluationSection), ~globals)
          @ render_section((module StaticsSection), ~globals)
          @ render_section((module EditorSection), ~globals)
          @ render_section((module FrameSection), ~globals)
          @ render_section((module LoadingSection), ~globals);
        },
      ),
    ],
  );
};
