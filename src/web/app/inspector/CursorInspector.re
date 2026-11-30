open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;
open Util;
open Haz3lcore;
open Language;

let errc = "error";
let warnc = "warning";
let okc = "ok";
let div_err = div(~attrs=[clss(["status", errc])]);
let div_ok = div(~attrs=[clss(["status", okc])]);
let div_warn = div(~attrs=[clss(["status", warnc])]);
let code_box_container = x =>
  div(~attrs=[clss(["code-box-container"])], [x]);
/* When true, prefixes type displays with ":" (e.g. ": Int").
   Appropriate in the cursor inspector but not in the error sidebar. */
let colon_prefix = show_type_colon => show_type_colon ? [text(":")] : [];

let code = (code: string): Node.t =>
  div(~attrs=[clss(["code"])], [text(code)]);

let label_view = (label: string): Node.t =>
  div(
    ~attrs=[clss(["code"])],
    [text(Haz3lcore.Token.quote_label_when_necessary(label))],
  );

let cls_view = (ci: Info.t): Node.t => {
  let cls = ci |> Info.cls_of;
  let cls_text =
    switch (Info.projector_kind_of(ci)) {
    | Some(kind) => "Projector (" ++ ProjectorKind.show(kind) ++ ")"
    | None =>
      switch (cls) {
      | Typ(EmptyHole)
      | Exp(EmptyHole)
      | Pat(EmptyHole) =>
        Info.is_label(ci) ? "Label Hole" : Info.cls_text_of(ci)
      | _ => Info.cls_text_of(ci)
      }
    };

  div(~attrs=[clss(["syntax-class"])], [text(cls_text)]);
};

let ctx_toggle = (~globals: Globals.t): Node.t =>
  div(
    ~attrs=[
      Attr.on_click(_ => globals.inject_global(Set(ContextInspector))),
      clss(
        ["gamma"] @ (globals.settings.context_inspector ? ["visible"] : []),
      ),
    ],
    [Icons.gamma],
    //[text("Γ")],
  );

let slicing_tag =
  div(~attrs=[clss(["term-tag", "slicing-tag"])], [text("slicing")]);

let term_view = (~globals: Globals.t, ~slice_header=false, ci) => {
  /* Drv(_) sorts have verbose type-level names like "DrvJdmt"/"DrvProp"
     via Sort.to_string (needed for pretty-printing `DrvQuoteTy`). For the
     inspector header we prefer the terse form ("Jdmt", "Prop", ...),
     keeping the ALFA prefix for object-language sorts. */
  let sort_text =
    Info.is_label(ci)
      ? "Label"
      : (
        switch (Info.sort_of(ci)) {
        | Drv(s) => DrvSort.to_string_short(s)
        | s => Sort.to_string(s)
        }
      );
  let sort_class = Info.is_label(ci) ? "Label" : ci |> Info.class_of;
  div(
    ~attrs=[
      clss(
        ["ci-header", sort_class]
        @ (
          Info.is_error(ci)
            ? [errc]
            : Info.is_warning(ci) && globals.settings.core.display_warnings
                ? [warnc] : [okc]
        ),
      ),
    ],
    [
      ctx_toggle(~globals),
      div(~attrs=[clss(["term-tag"])], [text(sort_text)]),
      div(~attrs=[clss(["divider"])], [text("/")]),
      cls_view(ci),
      ...slice_header ? [slicing_tag] : [],
    ],
  );
};

let elements_noun: Cls.t => string =
  fun
  | Exp(Match | If) => "Branches"
  | Exp(ListLit)
  | Pat(ListLit) => "Elements"
  | Exp(ListConcat)
  | Exp(BinOp(Poly(_))) => "Operands"
  | _ => "Sub-expressions";

let code_view_settings: Haz3lcore.ExpToSegment.Settings.t = {
  secondary: AutoFormat,
  parenthesization: Defensive,
  label_format: QuoteWhenNecessary,
  inline: true,
  fold_case_clauses: false,
  fold_fn_bodies: `NoFold,
  hide_fixpoints: false,
  show_ascriptions: true,
  show_filters: false,
  show_unknown_as_hole: true,
};

module TypeTarget = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t =
    | Synthesizing
    | Analyzing;

  let label =
    fun
    | Synthesizing => "syn"
    | Analyzing => "ana";
};

let fold_editor_permits = (action: CodeEditable.Update.t): bool =>
  switch (action) {
  | Perform(Move(_) | Select(_) | Unselect(_) | Copy | Project(_)) => true
  | Perform(
      Destruct(_) | Insert(_) | Put_down | Paste(_) | Reparse | Cut | Buffer(_) |
      Structural(_) |
      Probe(_) |
      PrettyPrint |
      Dump |
      Introduce |
      ToggleLineComment,
    )
  | ContextMenu(_)
  | DebugConsole(_)
  | TAB => false
  };

let type_menu_showing: ContextMenu.parts = {
  jump_to_binding: false,
  select_term: true,
  introduce: false,
  refractors: false,
  projectors: true,
};

let distinct_ids = (typ: Typ.t): Typ.t => {
  let seen = ref(Id.Set.empty);
  let f:
    'a.
    (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) => IdTagged.t('a)
   =
    (continue, term) => {
      let shared =
        List.exists(id => Id.Set.mem(id, seen^), IdTagged.ids(term));
      let term = shared ? IdTagged.new_ids(term) : term;
      seen :=
        List.fold_left(
          (set, id) => Id.Set.add(id, set),
          seen^,
          IdTagged.ids(term),
        );
      continue(term);
    };
  Typ.map_term(~f_typ=f, ~f_tpat=f, typ);
};

let folded_query = (ci: Info.t, typ: Typ.t): Typ.t => {
  ...AliasFold.fold(Info.ctx_of(ci), typ),
  annotation: typ.annotation,
};

let type_editor_of_type = (~ctx=?, typ: Typ.t): (Id.t, CodeEditable.Model.t) => {
  let typ = typ |> Typ.replace_temp |> distinct_ids;
  let zipper =
    ExpToSegment.typ_to_segment(~settings=code_view_settings, typ)
    |> Zipper.unzip;
  let statics =
    CachedStatics.init(
      ~settings=CoreSettings.on,
      ~stitch=x => x,
      ~ctx?,
      ~is_dynamic_term=false,
      ~root=Sort.Typ,
      zipper,
    );
  (
    Typ.rep_id(typ),
    zipper
    |> Editor.Model.mk(~root=Sort.Typ)
    |> CodeWithStatics.Model.mk(~statics),
  );
};

let explain_type_tooltip = "Explain this type by folding parts of it into a slicing query.";

let typ_for_target = (target: TypeTarget.t, ci: Info.t): option(Typ.t) =>
  switch (ci, target) {
  | (InfoExp({elab_syn_ty, _}), Synthesizing)
  | (InfoPat({elab_syn_ty, _}), Synthesizing) => Some(elab_syn_ty)
  | (InfoExp({ana, _}), Analyzing)
  | (InfoPat({ana, _}), Analyzing) =>
    Some(Statics.ana_skip_explicit_nonlabel(ana))
  | _ => None
  };

module ErrorSlicing = {
  let fold_model =
    FoldProj.sexp_of_t(FoldProj.default) |> Sexplib.Sexp.to_string;

  let fold_data: Grammar.projector_data = {
    kind: ProjectorCore.Kind.Fold,
    model: fold_model,
  };

  let fold = (typ: Typ.t): Typ.t => Typ.fresh(Projector(fold_data, typ));

  let rec strip_parens = (typ: Typ.t): Typ.t =>
    switch (Typ.term_of(typ)) {
    | Parens(t) => strip_parens(t)
    | _ => typ
    };

  let shell = (typ: Typ.t): Typ.t => {
    let typ = strip_parens(typ);
    switch (Typ.term_of(typ)) {
    | Arrow(a, b) => Typ.fresh(Arrow(fold(a), fold(b)))
    | Prod(ts) => Typ.fresh(Prod(List.map(fold, ts)))
    | List(t) => Typ.fresh(List(fold(t)))
    | TypParamAp(fn, args) => Typ.fresh(TypParamAp(fn, fold(args)))
    | _ => typ
    };
  };

  let qualified = (typ: Typ.t): bool =>
    switch (Typ.term_of(strip_parens(typ))) {
    | ProdProjection(_) => true
    | TypParamAp(head, _) =>
      switch (Typ.term_of(strip_parens(head))) {
      | ProdProjection(_) => true
      | _ => false
      }
    | _ => false
    };

  let rec queries =
          (ctx: Ctx.t, syn: Typ.t, ana: Typ.t): option((Typ.t, Typ.t)) =>
    switch (Typ.slice_meet(ctx, syn, ana)) {
    | Some(_) => None
    | exception _ => None
    | None =>
      switch (
        Typ.term_of(strip_parens(syn)),
        Typ.term_of(strip_parens(ana)),
      ) {
      | (Arrow(s1, s2), Arrow(a1, a2)) =>
        switch (queries(ctx, s1, a1)) {
        | Some((qs, qa)) =>
          Some((
            Typ.fresh(Arrow(qs, fold(s2))),
            Typ.fresh(Arrow(qa, fold(a2))),
          ))
        | None =>
          switch (queries(ctx, s2, a2)) {
          | Some((qs, qa)) =>
            Some((
              Typ.fresh(Arrow(fold(s1), qs)),
              Typ.fresh(Arrow(fold(a1), qa)),
            ))
          | None => Some((shell(syn), shell(ana)))
          }
        }
      | (Prod(ss), Prod(aas)) when List.length(ss) == List.length(aas) =>
        let rec first_clash = (i, ss', aas') =>
          switch (ss', aas') {
          | ([s, ...srest], [a, ...arest]) =>
            switch (queries(ctx, s, a)) {
            | Some(q) => Some((i, q))
            | None => first_clash(i + 1, srest, arest)
            }
          | _ => None
          };
        switch (first_clash(0, ss, aas)) {
        | Some((i, (qs, qa))) =>
          let wrap = (tys, q) =>
            Typ.fresh(
              Prod(List.mapi((j, t) => j == i ? q : fold(t), tys)),
            );
          Some((wrap(ss, qs), wrap(aas, qa)));
        | None => Some((shell(syn), shell(ana)))
        };
      | (TupLabel(sl, s), TupLabel(al, a)) =>
        switch (queries(ctx, s, a)) {
        | Some((qs, qa)) =>
          Some((Typ.fresh(TupLabel(sl, qs)), Typ.fresh(TupLabel(al, qa))))
        | None => Some((shell(syn), shell(ana)))
        }
      | (List(s), List(a)) =>
        switch (queries(ctx, s, a)) {
        | Some((qs, qa)) =>
          Some((Typ.fresh(List(qs)), Typ.fresh(List(qa))))
        | None => Some((shell(syn), shell(ana)))
        }
      | (TypParamAp(sf, sa), TypParamAp(af, aa))
          when Typ.fast_equal(sf, af) =>
        switch (queries(ctx, sa, aa)) {
        | Some((qs, qa)) =>
          Some((
            Typ.fresh(TypParamAp(sf, qs)),
            Typ.fresh(TypParamAp(af, qa)),
          ))
        | None => Some((shell(syn), shell(ana)))
        }
      | (TypTuple(ss), TypTuple(aas))
          when List.length(ss) == List.length(aas) =>
        let rec first_clash = (i, ss', aas') =>
          switch (ss', aas') {
          | ([s, ...srest], [a, ...arest]) =>
            switch (queries(ctx, s, a)) {
            | Some(q) => Some((i, q))
            | None => first_clash(i + 1, srest, arest)
            }
          | _ => None
          };
        switch (first_clash(0, ss, aas)) {
        | Some((i, (qs, qa))) =>
          let wrap = (tys, q) =>
            Typ.fresh(
              TypTuple(List.mapi((j, t) => j == i ? q : fold(t), tys)),
            );
          Some((wrap(ss, qs), wrap(aas, qa)));
        | None => Some((shell(syn), shell(ana)))
        };
      | _ when qualified(syn) || qualified(ana) =>
        let unfold = typ =>
          qualified(typ) ? Typ.weak_head_normalize(ctx, typ) : typ;
        let (syn', ana') = (unfold(syn), unfold(ana));
        Typ.fast_equal(syn', syn) && Typ.fast_equal(ana', ana)
          ? Some((shell(syn), shell(ana))) : queries(ctx, syn', ana');
      | (TypParamAp(_) | Var(_), Prod(_) | Arrow(_) | List(_))
      | (Prod(_) | Arrow(_) | List(_), TypParamAp(_) | Var(_)) =>
        let unfold = typ =>
          switch (Typ.term_of(strip_parens(typ))) {
          | TypParamAp(_)
          | Var(_) => strip_parens(Typ.weak_head_normalize(ctx, typ))
          | _ => typ
          };
        let (syn', ana') = (unfold(syn), unfold(ana));
        let aligned =
          switch (Typ.term_of(syn'), Typ.term_of(ana')) {
          | (Prod(_), Prod(_))
          | (Arrow(_), Arrow(_))
          | (List(_), List(_)) => true
          | _ => false
          };
        aligned
          ? queries(ctx, syn', ana') : Some((shell(syn), shell(ana)));
      | _ => Some((shell(syn), shell(ana)))
      }
    };

  let for_info = (ci: Info.t): option((Typ.t, Typ.t)) =>
    switch (ci) {
    | InfoExp({elab_syn_ty, ana, ctx, _})
    | InfoPat({elab_syn_ty, ana, ctx, _}) =>
      queries(ctx, elab_syn_ty, Statics.ana_skip_explicit_nonlabel(ana))
    | _ => None
    };
};

module Model = {
  module OptionalId = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t =
      | NoId
      | SomeId(Id.t);
  };

  module EditorSlot = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t =
      | NoEditor
      | SomeEditor(CodeEditable.Model.t);
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
  type row = {
    active: bool,
    cursor_id: OptionalId.t,
    typ_id: OptionalId.t,
    editor: EditorSlot.t,
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
  type menu_state =
    | NoMenu
    | Menu(TypeTarget.t, float, float);

  /* Which editor the live (blue) secondary cursor is in. */
  [@deriving (show({with_path: false}), sexp, yojson)]
  type focus_target =
    | Main
    | Fold(TypeTarget.t);

  [@deriving (show({with_path: false}), sexp, yojson)]
  type anchor_caret =
    | NoCaret
    | Caret(Id.t, Direction.t);

  [@deriving (show({with_path: false}), sexp, yojson)]
  type pick =
    | NoPick
    | Pick(Id.t, Id.t, Typ.t);

  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    syn: row,
    ana: row,
    menu: menu_state,
    anchor: OptionalId.t,
    anchor_caret,
    focus_target,
    pick,
  };

  let empty_row = {
    active: false,
    cursor_id: OptionalId.NoId,
    typ_id: OptionalId.NoId,
    editor: EditorSlot.NoEditor,
  };

  let init = {
    syn: empty_row,
    ana: empty_row,
    menu: NoMenu,
    anchor: OptionalId.NoId,
    anchor_caret: NoCaret,
    focus_target: Main,
    pick: NoPick,
  };

  let set_focus_main = (model: t): t =>
    switch (model.focus_target) {
    | Main => model
    | Fold(_) => {
        ...model,
        focus_target: Main,
      }
    };

  let row = (target: TypeTarget.t, model: t): row =>
    switch (target) {
    | Synthesizing => model.syn
    | Analyzing => model.ana
    };

  let put_row = (target: TypeTarget.t, row: row, model: t): t =>
    switch (target) {
    | Synthesizing => {
        ...model,
        syn: row,
      }
    | Analyzing => {
        ...model,
        ana: row,
      }
    };

  let refresh_row = (target: TypeTarget.t, ci: Info.t, row: row): row =>
    switch (typ_for_target(target, ci)) {
    | None => empty_row
    | Some(typ) =>
      let cursor_id = Info.id_of(ci);
      let source_typ_id = Typ.rep_id(typ);
      switch (row.cursor_id, row.typ_id, row.editor) {
      | (_, OptionalId.SomeId(_), EditorSlot.SomeEditor(_)) when row.active => {
          ...row,
          cursor_id: OptionalId.SomeId(cursor_id),
          typ_id:
            Id.equal(source_typ_id, Id.invalid)
              ? row.typ_id : OptionalId.SomeId(source_typ_id),
        }
      | (
          OptionalId.SomeId(old_cursor),
          OptionalId.SomeId(old_typ),
          EditorSlot.SomeEditor(_),
        )
          when
            Id.equal(old_cursor, cursor_id)
            && (
              Id.equal(source_typ_id, Id.invalid)
              || Id.equal(old_typ, source_typ_id)
            ) => row
      | _ =>
        let (typ_id, editor) =
          type_editor_of_type(~ctx=Info.ctx_of(ci), folded_query(ci, typ));
        {
          ...row,
          cursor_id: OptionalId.SomeId(cursor_id),
          typ_id: OptionalId.SomeId(typ_id),
          editor: EditorSlot.SomeEditor(editor),
        };
      };
    };

  let has_active = model => model.syn.active || model.ana.active;

  let anchor_id = (model: t): option(Id.t) =>
    switch (model.anchor) {
    | OptionalId.SomeId(id) => Some(id)
    | OptionalId.NoId => None
    };

  let slice_anchor = (model: t): option((Id.t, Direction.t)) =>
    switch (has_active(model), model.anchor_caret) {
    | (true, Caret(id, side)) => Some((id, side))
    | _ => None
    };

  let refresh_for_info = (ci: Info.t, model: t): t =>
    if (has_active(model)) {
      model;
    } else {
      switch (ci) {
      | InfoExp(_)
      | InfoPat(_) => {
          ...model,
          syn: refresh_row(Synthesizing, ci, model.syn),
          ana: refresh_row(Analyzing, ci, model.ana),
        }
      | _ => init
      };
    };
};

let caret_anchor = (z: Zipper.t): Model.anchor_caret =>
  switch (z.selection.content) {
  | [_, ..._] as content =>
    switch (z.selection.focus) {
    | Direction.Left =>
      Model.Caret(Piece.id(List.hd(content)), Direction.Left)
    | Direction.Right =>
      Model.Caret(Piece.id(ListUtil.last(content)), Direction.Right)
    }
  | [] =>
    switch (Zipper.generalized_neighbors(z)) {
    | (Some(l), _) => Model.Caret(Piece.id(l), Direction.Right)
    | (_, Some(r)) => Model.Caret(Piece.id(r), Direction.Left)
    | (None, None) => Model.NoCaret
    }
  };

let selection_root_info =
    (~info_map: Statics.Map.t, z: Zipper.t): option(Info.t) =>
  switch (z.selection.content) {
  | [] => None
  | content =>
    switch (Segment.root_id(Segment.skel(content), content)) {
    | id => Statics.Map.lookup(id, info_map)
    | exception _ => None
    }
  };

let type_slicing_focus_of_row =
    (target: TypeTarget.t, row: Model.row): option((string, Ctx.t, Typ.t)) =>
  switch (row.active, row.editor) {
  | (true, Model.EditorSlot.SomeEditor(editor)) =>
    switch (
      Indicated.ci_of(editor.editor.state.zipper, editor.statics.info_map)
    ) {
    | Some(InfoTyp({user_term, ctx, _})) =>
      Some((
        "Type Slicing ("
        ++ (
          switch (target) {
          | Synthesizing => "Synthesis"
          | Analyzing => "Analysis"
          }
        )
        ++ ")",
        ctx,
        user_term,
      ))
    | _ => None
    }
  | _ => None
  };

let type_slicing_focuses = (model: Model.t): list((string, Ctx.t, Typ.t)) =>
  [
    type_slicing_focus_of_row(Synthesizing, model.syn),
    type_slicing_focus_of_row(Analyzing, model.ana),
  ]
  |> List.filter_map(focus => focus);

module TypeSlicing = {
  let id_set_of_list = (ids: list(Id.t)): Id.Set.t =>
    List.fold_left((acc, id) => Id.Set.add(id, acc), Id.Set.empty, ids);

  let typ_of_editor = (editor: CodeEditable.Model.t): option(Typ.t) =>
    switch (
      editor.editor.state.zipper
      |> Zipper.unselect_and_zip
      |> MakeTerm.for_projection_as(~sort=Sort.Typ)
    ) {
    | Some(Typ(typ)) => Some(typ)
    | _ => None
    };

  let whole_fold_query = (editor: CodeEditable.Model.t): option(Typ.t) =>
    switch (editor.editor.state.zipper |> Zipper.unselect_and_zip) {
    | [Piece.Projector({kind, _})] when kind == ProjectorCore.Kind.Fold =>
      Some(Statics.Slice.gap)
    | _ => None
    };

  let query_of_typ = (typ: Typ.t): Typ.t => {
    let rec strip_parens = (typ: Typ.t): Typ.t =>
      switch (Typ.term_of(typ)) {
      | Parens(t) => strip_parens(t)
      | _ => typ
      };
    let f_typ = (continue, typ: Typ.t) => {
      let typ = strip_parens(typ);
      switch (typ.term) {
      | Projector({kind, _}, _) when kind == ProjectorCore.Kind.Fold => Statics.Slice.gap
      | _ => continue(typ)
      };
    };
    Typ.map_term(~f_typ, typ);
  };

  let query_of_row = (row: Model.row): option(Typ.t) =>
    switch (row.editor) {
    | Model.EditorSlot.NoEditor => None
    | Model.EditorSlot.SomeEditor(editor) =>
      switch (whole_fold_query(editor)) {
      | Some(_) as query => query
      | None => Option.map(query_of_typ, typ_of_editor(editor))
      }
    };

  let protected_ids = (~info_map: Statics.Map.t, ci: Info.t): Id.Set.t =>
    Id.Set.diff(
      id_set_of_list(Info.ancestors_of(ci)),
      Statics.Slice.focus_shell_ids(info_map, Info.id_of(ci)),
    );

  let slice_for_target =
      (
        ~root_exp: Exp.t,
        ~info_map: Statics.Map.t,
        ~ci: Info.t,
        target: TypeTarget.t,
        row: Model.row,
      )
      : option(Id.Set.t) =>
    if (!row.active) {
      None;
    } else {
      switch (query_of_row(row)) {
      | None => Some(Id.Set.empty)
      | Some(query) =>
        let direction =
          switch (target) {
          | Synthesizing => `Syn
          | Analyzing => `Ana
          };
        switch (
          Statics.slice(
            ~ctx=Info.ctx_of(ci),
            ~focus=Some(Info.id_of(ci)),
            ~direction,
            root_exp,
            query,
          )
        ) {
        | exception (
                      Statics.Slice.Incompatible_query(_) |
                      Statics.Slice.Wrong_focus_sort
                    ) =>
          None
        | {omitted, _} =>
          if (DebugConsole.slice_reconstruction_logging^) {
            let reconstruction =
              Language.SliceReconstruct.reconstruct(omitted, root_exp)
              |> ExpToSegment.exp_to_segment(
                   ~settings=ExpToSegment.Settings.editable(~inline=true),
                   _,
                 )
              |> Printer.of_segment(~holes="?", _);
            print_endline(
              "SLICE "
              ++ (direction == `Syn ? "syn" : "ana")
              ++ " reconstruction: "
              ++ reconstruction,
            );
          };
          Some(Id.Set.diff(omitted, protected_ids(~info_map, ci)));
        };
      };
    };

  let expand_omitted = (~term_data: TermData.t, ids: Id.Set.t): Id.Set.t =>
    Id.Set.fold(
      (id, acc) =>
        switch (TermData.segment(id, term_data)) {
        | Some(seg) =>
          List.fold_left(
            (acc, id) => Id.Set.add(id, acc),
            acc,
            Segment.ids(seg),
          )
        | None => acc
        },
      ids,
      ids,
    );

  let anchor_info =
      (
        ~info_map: Statics.Map.t,
        ~fallback_ci: option(Info.t),
        model: Model.t,
      )
      : option(Info.t) =>
    switch (model.anchor) {
    | Model.OptionalId.SomeId(id) =>
      switch (Statics.Map.lookup(id, info_map)) {
      | Some(_) as ci => ci
      | None => fallback_ci
      }
    | Model.OptionalId.NoId => fallback_ci
    };

  let slice_for_model_row =
      (
        ~root_exp: Exp.t,
        ~info_map: Statics.Map.t,
        ~anchor_ci: option(Info.t),
        target: TypeTarget.t,
        row: Model.row,
      )
      : option(Id.Set.t) =>
    switch (anchor_ci) {
    | Some(ci) => slice_for_target(~root_exp, ~info_map, ~ci, target, row)
    | None => None
    };

  let omitted_ids_for_model =
      (
        ~root_exp: Exp.t,
        ~term_data: TermData.t,
        ~info_map: Statics.Map.t,
        ~fallback_ci: option(Info.t),
        model: Model.t,
      )
      : Id.Set.t => {
    let anchor_ci = anchor_info(~info_map, ~fallback_ci, model);
    let syn =
      slice_for_model_row(
        ~root_exp,
        ~info_map,
        ~anchor_ci,
        Synthesizing,
        model.syn,
      );
    let ana =
      slice_for_model_row(
        ~root_exp,
        ~info_map,
        ~anchor_ci,
        Analyzing,
        model.ana,
      );
    switch (syn, ana) {
    | (Some(syn), Some(ana)) =>
      Id.Set.inter(
        expand_omitted(~term_data, syn),
        expand_omitted(~term_data, ana),
      )
    | (Some(ids), None)
    | (None, Some(ids)) => ids
    | (None, None) => Id.Set.empty
    };
  };
};

module ProgramFolds = {
  type result = {
    model: CodeEditable.Model.t,
    changed: bool,
  };

  let with_zipper = (zipper: Zipper.t, model: CodeEditable.Model.t) => {
    let editor = Editor.Model.mk(zipper, ~root=model.editor.root);
    {
      ...model,
      editor: {
        ...editor,
        syntax: CachedSyntax.mark_old(editor.syntax),
      },
      context_menu: None,
    };
  };

  let remove_all = (model: CodeEditable.Model.t): result => {
    let changed = ref(false);
    let rec remove_piece = (piece: Piece.t): Segment.t =>
      switch (piece) {
      | Piece.Projector({kind, syntax, _})
          when kind == ProjectorCore.Kind.Fold =>
        changed := true;
        Piece.unparenthesize(syntax) |> List.concat_map(remove_piece);
      | _ => [piece]
      };
    {
      model:
        model
        |> with_zipper(
             ZipperBase.MapPiece.go(remove_piece, model.editor.state.zipper),
             _,
           ),
      changed: changed^,
    };
  };

  let is_folded_piece = (piece: Piece.t): bool =>
    switch (piece) {
    | Piece.Projector({kind, _}) => kind == ProjectorCore.Kind.Fold
    | _ => false
    };

  let is_filler_piece = (piece: Piece.t): bool =>
    switch (piece) {
    | Piece.Secondary(_)
    | Piece.Grout(_) => true
    | _ => false
    };

  let has_label = (label: list(string), piece: Piece.t): bool =>
    switch (piece) {
    | Piece.Tile(t) => t.label == label
    | _ => false
    };

  let all_folded = (seg: Segment.t): bool =>
    List.for_all(p => is_filler_piece(p) || is_folded_piece(p), seg);

  let group_is_folded = (group: Segment.t): bool =>
    switch (group) {
    | [] => false
    | [head, ...rest] =>
      let children_folded =
        switch (head) {
        | Piece.Tile(t) => List.for_all(all_folded, t.children)
        | _ => true
        };
      let folds_in_group =
        List.exists(is_folded_piece, rest)
        || (
          switch (head) {
          | Piece.Tile(t) =>
            List.exists(List.exists(is_folded_piece), t.children)
          | _ => false
          }
        );
      children_folded && all_folded(rest) && folds_in_group;
    };

  let split_into_groups =
      (starts_group: Piece.t => bool, seg: Segment.t)
      : (Segment.t, list(Segment.t)) => {
    let close = (groups, current) =>
      current == [] ? groups : groups @ [List.rev(current)];
    let rec go = (prefix, groups, current, seg) =>
      switch (seg) {
      | [] => (prefix, close(groups, current))
      | [piece, ...rest] =>
        if (starts_group(piece)) {
          go(prefix, close(groups, current), [piece], rest);
        } else if (current == []) {
          go(prefix @ [piece], groups, [], rest);
        } else {
          go(prefix, groups, [piece, ...current], rest);
        }
      };
    go([], [], [], seg);
  };

  let rec deep_ids = (seg: Segment.t): list(Id.t) =>
    List.concat_map(
      (piece: Piece.t) =>
        switch (piece) {
        | Tile(t) => [
            Piece.id(piece),
            ...deep_ids(List.concat(t.children)),
          ]
        | Projector(p) => [Piece.id(piece), ...deep_ids([p.syntax])]
        | Grout(_)
        | Secondary(_) => [Piece.id(piece)]
        },
      seg,
    );

  let folded_suffix_start = (~keep: Id.Set.t, groups: list(Segment.t)): int => {
    let total = List.length(groups);
    let collapsible = group =>
      group_is_folded(group)
      && !List.exists(id => Id.Set.mem(id, keep), deep_ids(group));
    let rec go = (i, start) =>
      switch (i) {
      | _ when i < 0 => start
      | _ => List.nth(groups, i) |> collapsible ? go(i - 1, i) : start
      };
    go(total - 1, total);
  };

  let fold_tail_groups =
      (
        ~keep: Id.Set.t,
        ~sort: Sort.t,
        starts_group: Piece.t => bool,
        seg: Segment.t,
      )
      : Segment.t => {
    let (prefix, groups) = split_into_groups(starts_group, seg);
    let start = folded_suffix_start(~keep, groups);
    if (List.length(groups) - start < 2) {
      seg;
    } else {
      let head = List.filteri((i, _) => i < start, groups) |> List.concat;
      let tail = List.filteri((i, _) => i >= start, groups) |> List.concat;
      let (opener, tail) =
        switch (tail) {
        | [Piece.Tile(t) as opener, ...rest] when t.label == ["|", "=>"] => (
            [opener],
            rest,
          )
        | _ => ([], tail)
        };
      let (lead, tail) = Segment.take_while_secondary(tail);
      let (trail, core) = Segment.take_while_secondary(List.rev(tail));
      let core = List.rev(core);
      let trail = List.rev(trail);
      let core =
        switch (core) {
        | [Piece.Tile(t), ..._] when t.label == ["|", "=>"] => [
            Piece.mk_grout(Convex),
            ...core,
          ]
        | _ => core
        };
      switch (
        ProjectorInit.init(
          ProjectorCore.Kind.Fold,
          Segment.parenthesize(~sort, core),
          Language.Grammar.Any(),
        )
      ) {
      | Some(folded) => prefix @ head @ opener @ lead @ [folded] @ trail
      | None => seg
      | exception _ => seg
      };
    };
  };

  let fold_tails_piece = (~keep: Id.Set.t, piece: Piece.t): Segment.t =>
    switch (piece) {
    | Piece.Tile(t) when t.label == ["case", "end"] => [
        Piece.Tile({
          ...t,
          children:
            List.map(
              fold_tail_groups(
                ~keep,
                ~sort=Sort.Rul,
                has_label(["|", "=>"]),
              ),
              t.children,
            ),
        }),
      ]
    | Piece.Tile(t) when t.label == ["[", "]"] => [
        Piece.Tile({
          ...t,
          children:
            List.map(
              fold_tail_groups(~keep, ~sort=Sort.Exp, has_label([","])),
              t.children,
            ),
        }),
      ]
    | _ => [piece]
    };

  let fold_tails = (~keep: Id.Set.t, zipper: Zipper.t): Zipper.t =>
    ZipperBase.MapPiece.go(fold_tails_piece(~keep), zipper);

  let apply_folds =
      (~keep=Id.Set.empty, ~omitted: Id.Set.t, model: CodeEditable.Model.t)
      : result =>
    if (Id.Set.is_empty(omitted)) {
      {
        model,
        changed: false,
      };
    } else {
      let syntax = model.editor.syntax;
      let foldable = (sort: Sort.t, seg: Segment.t): bool =>
        switch (ProjectorPerform.init_as(~sort, ProjectorCore.Kind.Fold, seg)) {
        | Some(_) => true
        | None => false
        | exception _ => false
        };
      let target_candidates =
        Id.Set.fold(
          (id, targets) =>
            switch (TermData.segment(id, syntax.term_data)) {
            | Some(seg) =>
              switch (Id.Map.find_opt(id, syntax.term_data)) {
              | Some(TermData.{root_piece, sort, _}) =>
                foldable(sort, seg)
                && List.exists(
                     p => Piece.id(p) == Piece.id(root_piece),
                     seg,
                   )
                  ? [
                    (id, Piece.id(root_piece), sort, seg, List.length(seg)),
                    ...targets,
                  ]
                  : targets
              | None => targets
              }
            | None => targets
            },
          omitted,
          [],
        )
        |> List.sort(((_, _, _, _, a), (_, _, _, _, b)) => compare(b, a));
      let (target_entries, covered) =
        List.fold_left(
          ((targets, covered), (term_id, root_id, sort, seg, _)) =>
            if (Id.Set.mem(root_id, covered)) {
              (targets, covered);
            } else {
              let covered =
                List.fold_left(
                  (covered, piece) => Id.Set.add(Piece.id(piece), covered),
                  covered,
                  seg,
                );
              ([(term_id, root_id, sort, seg), ...targets], covered);
            },
          ([], Id.Set.empty),
          target_candidates,
        );
      let fold_targets =
        List.fold_left(
          (targets, (_, root_id, sort, seg)) =>
            Id.Map.add(root_id, (sort, seg), targets),
          Id.Map.empty,
          target_entries,
        );
      let zipper_contains = (seg: Segment.t, z: Zipper.t): bool => {
        let target_ids =
          List.fold_left(
            (ids, id) => Id.Set.add(id, ids),
            Id.Set.empty,
            Segment.ids(seg),
          );
        let has_target_id = ids =>
          List.exists(id => Id.Set.mem(id, target_ids), ids);
        let (left, right) = z.relatives.siblings;
        has_target_id(Segment.ids(z.selection.content))
        || has_target_id(Segment.ids(left))
        && has_target_id(Segment.ids(right))
        || (
          switch (Indicated.index(z)) {
          | Some(id) => Id.Set.mem(id, target_ids)
          | None => false
          }
        )
        || List.exists(
             ((ancestor, _)) =>
               Id.Set.mem(ancestor.Ancestor.id, target_ids),
             z.relatives.ancestors,
           );
      };
      let fold_cursor_target = (z: Zipper.t): option(Zipper.t) => {
        switch (
          target_entries
          |> List.find_opt(((_, _, _, seg)) => zipper_contains(seg, z))
        ) {
        | None => None
        | Some((term_id, _, _, _)) =>
          switch (
            Select.term(
              ~defs_exclude_bodies=false,
              ~case_rules=false,
              syntax.term_data,
              term_id,
              z,
            )
          ) {
          | None => None
          | Some(selected) =>
            switch (
              ProjectorPerform.go(
                syntax.term_data,
                Action.SetIndicated(Specific(ProjectorCore.Kind.Fold)),
                selected,
                syntax.projector_list,
                [],
              )
            ) {
            | Ok(z) => Some(z)
            | Error(_) => None
            }
          }
        };
      };
      let changed = ref(false);
      let add_piece = (piece: Piece.t): Segment.t =>
        switch (Id.Map.find_opt(Piece.id(piece), fold_targets)) {
        | Some((sort, seg)) =>
          switch (
            ProjectorPerform.init_as(~sort, ProjectorCore.Kind.Fold, seg)
          ) {
          | Some(projected) =>
            changed := true;
            [projected];
          | None => [piece]
          }
        | None => Id.Set.mem(Piece.id(piece), covered) ? [] : [piece]
        };
      let zipper =
        switch (fold_cursor_target(model.editor.state.zipper)) {
        | Some(z) =>
          changed := true;
          z;
        | None => model.editor.state.zipper
        };
      let model =
        model
        |> with_zipper(
             fold_tails(~keep, ZipperBase.MapPiece.go(add_piece, zipper)),
             _,
           );
      {
        model,
        changed: changed^,
      };
    };

  let root_exp = (model: CodeEditable.Model.t): option(Exp.t) =>
    switch (
      model.editor.state.zipper
      |> Zipper.unselect_and_zip
      |> MakeTerm.for_projection
    ) {
    | Some(Exp(exp)) => Some(exp)
    | _ => None
    };

  let apply_type_slice =
      (
        ~info_map: Statics.Map.t,
        ~fallback_ci: option(Info.t),
        ~cursor_inspector: Model.t,
        model: CodeEditable.Model.t,
      )
      : result =>
    if (!Model.has_active(cursor_inspector)) {
      {
        model,
        changed: false,
      };
    } else {
      switch (root_exp(model)) {
      | Some(root_exp) =>
        let ids =
          TypeSlicing.omitted_ids_for_model(
            ~root_exp,
            ~term_data=model.editor.syntax.term_data,
            ~info_map,
            ~fallback_ci,
            cursor_inspector,
          );
        let keep =
          switch (
            TypeSlicing.anchor_info(~info_map, ~fallback_ci, cursor_inspector)
          ) {
          | Some(ci) => Id.Set.singleton(Info.id_of(ci))
          | None => Id.Set.empty
          };
        apply_folds(~keep, ~omitted=ids, model);
      | None => {
          model,
          changed: false,
        }
      };
    };
};

module SourcePick = {
  let parens_around = (info_map: Statics.Map.t, id: Id.t): list(Id.t) =>
    switch (Option.map(Info.ancestors_of, Statics.Map.lookup(id, info_map))) {
    | Some([parent, ..._]) =>
      switch (Statics.Map.lookup(parent, info_map)) {
      | Some(InfoExp({user_term: {term: Parens(_), _}, _}))
      | Some(InfoPat({user_term: {term: Parens(_), _}, _}))
      | Some(InfoTyp({user_term: {term: Parens(_), _}, _})) => [parent]
      | _ => []
      }
    | _ => []
    };

  let colors =
      (
        ~info_map: Statics.Map.t,
        ~root: option(Exp.t),
        ~ci: option(Info.t),
        model: Model.t,
      )
      : list((Id.t, string)) =>
    switch (model.pick, root, ci) {
    | (Model.Pick(entry, atom, typ), Some(root_exp), Some(ci)) =>
      switch (
        Statics.slice_source(
          ~ctx=Info.ctx_of(ci),
          ~focus=entry,
          root_exp,
          typ,
          atom,
        )
      ) {
      | Some((id, direction)) =>
        let color =
          switch (direction) {
          | `Syn => "source-syn"
          | `Ana => "source-ana"
          };
        List.map(id => (id, color), [id, ...parens_around(info_map, id)]);
      | None
      | exception _ => []
      }
    | _ => []
    };
};

module Update = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t =
    | Toggle(TypeTarget.t)
    | ExplainError
    | TypeEditor(TypeTarget.t, CodeEditable.Update.t)
    | OpenMenu(TypeTarget.t, float, float)
    | Focus(TypeTarget.t)
    | Expand(TypeTarget.t, Id.t)
    | PickSource(Id.t, Id.t, Typ.t)
    | CloseMenu;

  let rec mentions = (id: Id.t, ty: Typ.t): bool =>
    List.mem(id, IdTagged.ids(ty))
    || List.exists(mentions(id), Typ.children(ty));

  let names_a_type = (ty: Typ.t): bool =>
    switch (Typ.term_of(ty)) {
    | TypParamAp(_)
    | ProdProjection(_)
    | Var(_) => true
    | _ => false
    };

  let expand_at = (ctx: Ctx.t, id: Id.t, ty: Typ.t): Typ.t => {
    let expanded = ref(false);
    Typ.map_term(
      ~f_typ=
        (continue, t: Typ.t) => {
          let mapped = continue(t);
          if (expanded^ || !names_a_type(t) || !mentions(id, t)) {
            mapped;
          } else {
            let unfolded = Typ.weak_head_normalize(ctx, t);
            if (names_a_type(unfolded)) {
              mapped;
            } else {
              expanded := true;
              unfolded;
            };
          };
        },
      ty,
    );
  };

  let can_undo = (_: t) => false;

  let type_editor_caret_selector = "#cursor-inspector .type-summary-editor.active .caret";

  let animate_type_editor_caret =
      (~settings: Settings.t, action: CodeEditable.Update.t) =>
    switch (action) {
    | Perform(action)
        when settings.core.flip_animations && Action.should_animate(action) =>
      Animation.request([Animation.Actions.move(type_editor_caret_selector)])
    | _ => ()
    };

  let calculate_type_editor =
      (~settings: Settings.t, ~ctx=?, model: CodeEditable.Model.t)
      : CodeEditable.Model.t =>
    CodeWithStatics.Update.calculate(
      ~settings=settings.core,
      ~is_edited=true,
      ~ctx?,
      ~stitch=x => x,
      ~dynamics=model.dynamics,
      ~is_dynamic_term=false,
      model,
    );

  let move_editor_to_root =
      (~settings: Settings.t, ~ctx=?, row: Model.row): Model.row =>
    switch (row.typ_id, row.editor) {
    | (Model.OptionalId.SomeId(id), Model.EditorSlot.SomeEditor(editor)) =>
      switch (CodeEditable.Selection.jump_to_tile(id, editor)) {
      | Some(action) =>
        animate_type_editor_caret(~settings, action);
        let updated = CodeEditable.Update.update(~settings, action, editor);
        {
          ...row,
          editor:
            Model.EditorSlot.SomeEditor(
              calculate_type_editor(~settings, ~ctx?, updated.model),
            ),
        };
      | None => row
      }
    | _ => row
    };

  let explain_row = (ci: Info.t, typ: Typ.t): Model.row => {
    let (typ_id, editor) =
      type_editor_of_type(~ctx=Info.ctx_of(ci), folded_query(ci, typ));
    Model.{
      active: true,
      cursor_id: Model.OptionalId.SomeId(Info.id_of(ci)),
      typ_id: Model.OptionalId.SomeId(typ_id),
      editor: Model.EditorSlot.SomeEditor(editor),
    };
  };

  let explaining = (model: Model.t, ci: Info.t): bool =>
    switch (ErrorSlicing.for_info(ci)) {
    | None => false
    | Some((syn_query, ana_query)) =>
      let same = (row: Model.row, typ) =>
        row.active
        && (
          switch (
            TypeSlicing.query_of_row(row),
            TypeSlicing.query_of_row(explain_row(ci, typ)),
          ) {
          | (Some(current), Some(fresh)) => Typ.equal(current, fresh)
          | _ => false
          }
        );
      same(model.syn, syn_query) && same(model.ana, ana_query);
    };

  let update =
      (
        ~settings: Settings.t,
        ~cursor_info: option(Info.t),
        action: t,
        model: Model.t,
      )
      : Updated.t(Model.t) =>
    switch (action, cursor_info) {
    | (PickSource(entry, atom, typ), _) =>
      {
        ...model,
        pick:
          switch (model.pick) {
          | Model.Pick(e, a, _) when Id.equal(e, entry) && Id.equal(a, atom) => Model.NoPick
          | _ => Model.Pick(entry, atom, typ)
          },
      }
      |> Updated.return_quiet(~recalculate=true)
    | (Expand(target, id), Some(ci)) =>
      let row = Model.row(target, model);
      switch (row.active, row.editor) {
      | (true, Model.EditorSlot.SomeEditor(editor)) =>
        switch (TypeSlicing.typ_of_editor(editor)) {
        | Some(typ) =>
          let ctx = Info.ctx_of(ci);
          let (_, editor) =
            type_editor_of_type(~ctx, expand_at(ctx, id, typ));
          {
            ...
              Model.put_row(
                target,
                {
                  ...row,
                  editor: Model.EditorSlot.SomeEditor(editor),
                },
                model,
              ),
            menu: Model.NoMenu,
            focus_target: Model.Fold(target),
          }
          |> Updated.return_quiet;
        | None => model |> Updated.return_quiet
        }
      | _ => model |> Updated.return_quiet
      };
    | (Expand(_), None) => model |> Updated.return_quiet
    | (TypeEditor(_, _) | OpenMenu(_, _, _) | Focus(_) | CloseMenu, _) =>
      switch (action) {
      | Focus(target) =>
        {
          ...model,
          focus_target: Model.Fold(target),
        }
        |> Updated.return_quiet
      | TypeEditor(target, editor_action) =>
        let row = Model.row(target, model);
        switch (row.active, row.editor) {
        | (true, Model.EditorSlot.SomeEditor(editor))
            when fold_editor_permits(editor_action) =>
          animate_type_editor_caret(~settings, editor_action);
          let updated =
            CodeEditable.Update.update(~settings, editor_action, editor);
          let ctx = Option.map(Info.ctx_of, cursor_info);
          let model =
            {
              ...row,
              editor:
                Model.EditorSlot.SomeEditor(
                  calculate_type_editor(~settings, ~ctx?, updated.model),
                ),
            }
            |> Model.put_row(target, _, model);
          {
            ...model,
            focus_target: Model.Fold(target),
          }
          |> Updated.return_quiet;
        | _ => model |> Updated.return_quiet
        };
      | OpenMenu(target, x, y) =>
        {
          ...model,
          menu: Model.Menu(target, x, y),
        }
        |> Updated.return_quiet
      | CloseMenu =>
        {
          ...model,
          menu: Model.NoMenu,
        }
        |> Updated.return_quiet
      | Toggle(_)
      | Expand(_)
      | PickSource(_)
      | ExplainError => model |> Updated.return_quiet
      }
    | (_, None) => model |> Updated.return_quiet
    | (_, Some(ci)) =>
      let model = Model.refresh_for_info(ci, model);
      switch (action) {
      | Toggle(target) =>
        let was_active = Model.has_active(model);
        let row0 = Model.row(target, model);
        let now_active = !row0.active;
        let row =
          if (now_active) {
            move_editor_to_root(
              ~settings,
              ~ctx=Info.ctx_of(ci),
              {
                ...Model.refresh_row(target, ci, Model.empty_row),
                active: true,
              },
            );
          } else {
            {
              ...row0,
              active: false,
            };
          };
        let model = Model.put_row(target, row, model);
        let anchor =
          Model.has_active(model)
            ? was_active
                ? model.anchor : Model.OptionalId.SomeId(Info.id_of(ci))
            : Model.OptionalId.NoId;
        {
          ...model,
          anchor,
          focus_target: Model.Main,
        }
        |> Updated.return_quiet;
      | ExplainError =>
        switch (ErrorSlicing.for_info(ci)) {
        | None => model |> Updated.return_quiet
        | Some(_) when explaining(model, ci) =>
          {
            ...model,
            syn: {
              ...model.syn,
              active: false,
            },
            ana: {
              ...model.ana,
              active: false,
            },
            anchor: Model.OptionalId.NoId,
            focus_target: Model.Main,
          }
          |> Updated.return_quiet
        | Some((syn_query, ana_query)) =>
          {
            ...model,
            syn: explain_row(ci, syn_query),
            ana: explain_row(ci, ana_query),
            anchor: Model.OptionalId.SomeId(Info.id_of(ci)),
            focus_target: Model.Main,
          }
          |> Updated.return_quiet
        }
      | TypeEditor(target, editor_action) =>
        let row = Model.row(target, model);
        switch (row.active, row.editor) {
        | (true, Model.EditorSlot.SomeEditor(editor))
            when fold_editor_permits(editor_action) =>
          animate_type_editor_caret(~settings, editor_action);
          let updated =
            CodeEditable.Update.update(~settings, editor_action, editor);
          let model =
            {
              ...row,
              editor:
                Model.EditorSlot.SomeEditor(
                  calculate_type_editor(
                    ~settings,
                    ~ctx=Info.ctx_of(ci),
                    updated.model,
                  ),
                ),
            }
            |> Model.put_row(target, _, model);
          {
            ...model,
            focus_target: Model.Fold(target),
          }
          |> Updated.return_quiet;
        | _ => model |> Updated.return_quiet
        };
      | OpenMenu(target, x, y) =>
        {
          ...model,
          menu: Model.Menu(target, x, y),
        }
        |> Updated.return_quiet
      | Focus(target) =>
        {
          ...model,
          focus_target: Model.Fold(target),
        }
        |> Updated.return_quiet
      | CloseMenu =>
        {
          ...model,
          menu: Model.NoMenu,
        }
        |> Updated.return_quiet
      | Expand(_)
      | PickSource(_) => model |> Updated.return_quiet
      };
    };
};

/* The bar prints on one line, and cuts off what does not fit; the panel
   over it (expanded_view) prints the same things whole, broken over lines
   and indented, so a big type -- a module's, a livelit's -- can be read.
   Which one is being drawn is the globals' inspector_expanded: the bar is
   drawn with it off (see `view`). */
let print_settings = (globals: Globals.t) =>
  globals.settings.inspector_expanded
    ? {
      ...code_view_settings,
      inline: false,
    }
    : code_view_settings;

/* The panel's width in columns of code: the window's, less the panel's
   padding and scrollbar, and a few columns for the words a type follows
   (":", "lifted to"). */
let panel_columns = (globals: Globals.t): int => {
  let px = float_of_int(Js_of_ocaml.Dom_html.window##.innerWidth) -. 64.;
  max(30, int_of_float(px /. globals.font_metrics.col_width) - 4);
};

/* In the panel, a term or type is laid out to the panel's width, broken
   over lines and indented, so it scrolls down and never across. A layout
   that fails leaves it on one line rather than losing the view. */
let view_segment = (~globals: Globals.t, seg) => {
  let seg =
    globals.settings.inspector_expanded
      ? try(
          Haz3lcore.PrettySegment.prettify(
            ~width=panel_columns(globals),
            seg,
          )
        ) {
        | _ => seg
        }
      : seg;
  CodeViewable.view_segment(~globals, seg);
};

let view_any = (~globals, any: Any.t) =>
  any
  |> Haz3lcore.ExpToSegment.any_to_segment(
       ~settings=print_settings(globals),
     )
  |> view_segment(~globals)
  |> code_box_container;

/* The context the full view expands aliases in: the inspected term's,
   set by expanded_view while it draws. view_type has many callers, all
   drawn inside a view, so the view sets this rather than threading it
   through; None elsewhere, so the bar never expands. */
let expansion_ctx: ref(option(Ctx.t)) = ref(Option.None);

/* The expansions the full view has shown while drawing, so that one
   showing twice ("Picture is equal to [Shape]") shows once */
let expansions_shown: ref(list(string)) = ref([]);

/* The bar's toggle while the bar is drawn: the first type the bar prints
   takes it, so it sits beside the type it shows whole. `view` puts it at
   the bar's end when no type took it. */
let bar_toggle: ref(option(Node.t)) = ref(Option.None);

let print_type = (~globals, typ: Typ.t) =>
  try(
    typ
    |> Haz3lcore.ExpToSegment.typ_to_segment(
         ~settings=print_settings(globals),
       )
    |> view_segment(~globals)
  ) {
  | _ =>
    typ
    |> Haz3lcore.ExpToSegment.typ_to_segment(~settings=code_view_settings)
    |> CodeViewable.view_segment(~globals)
  };

/* A type on one line, to tell whether expanding its aliases changed it */
let type_text = (typ: Typ.t): string =>
  typ
  |> Haz3lcore.ExpToSegment.typ_to_segment(~settings=code_view_settings)
  |> Haz3lcore.Printer.of_segment(~is_single_line=true);

/* In the full view, a type that names an alias also shows what it stands
   for: each alias replaced by its definition, and the aliases in that, and
   so on (Typ.normalize). A recursive alias stops at its own name, which
   its definition's `rec` binds. */
let alias_expansion = (~globals: Globals.t, typ: Typ.t): list(Node.t) =>
  switch (expansion_ctx^) {
  | Some(ctx) when globals.settings.inspector_expanded =>
    switch (AliasFold.refresh(Typ.normalize(ctx, typ))) {
    | expanded =>
      let shown = type_text(expanded);
      shown == type_text(typ) || List.mem(shown, expansions_shown^)
        ? []
        : {
          expansions_shown := [shown, ...expansions_shown^];
          [
            div(
              ~attrs=[clss(["ci-alias-expansion"])],
              [text("="), print_type(~globals, expanded)],
            ),
          ];
        };
    | exception _ => []
    }
  | _ => []
  };

let fold_ctx: ref(option(Ctx.t)) = ref(Option.None);

let folded = (typ: Typ.t): Typ.t =>
  switch (fold_ctx^) {
  | Some(ctx) => AliasFold.fold(ctx, typ)
  | None => typ
  };

let view_type = (~globals, typ: Typ.t) => {
  let box = code_box_container(print_type(~globals, typ));
  let box =
    switch (alias_expansion(~globals, typ)) {
    | [] => box
    | expansion =>
      div(~attrs=[clss(["ci-type-expanded"])], [box, ...expansion])
    };
  switch (bar_toggle^) {
  | Some(toggle) =>
    bar_toggle := Option.None;
    div(~attrs=[clss(["ci-type-with-expand"])], [box, toggle]);
  | None => box
  };
};

/* Inline type in a message: static, or a fold editor when toggled. */
let type_slot =
    (
      ~globals,
      ~model: Model.t,
      ~inject: Update.t => Ui_effect.t(unit),
      target: TypeTarget.t,
      typ: Typ.t,
    )
    : Node.t => {
  let row_model = Model.row(target, model);
  let toggle =
    div(
      ~attrs=[
        clss(["explain-toggle"] @ (row_model.active ? ["active"] : [])),
        Attr.title(explain_type_tooltip),
        Attr.on_pointerdown(_ =>
          Effect.Many([
            Effect.Stop_propagation,
            inject(Update.Toggle(target)),
          ])
        ),
      ],
      [Icons.explain_this],
    );
  let editor_focused =
    switch (model.focus_target) {
    | Model.Fold(focused) => focused == target
    | Model.Main => false
    };
  let body =
    switch (row_model.active, row_model.editor) {
    | (true, Model.EditorSlot.SomeEditor(editor)) =>
      let edit_mode =
        EditMode.Editable({
          inject: action =>
            fold_editor_permits(action)
              ? inject(Update.TypeEditor(target, action)) : Ui_effect.Ignore,
          escape: _ => Ui_effect.Ignore,
          take_focus: _ => Ui_effect.Ignore,
          focus: editor_focused ? Some() : None,
        });
      div(
        ~attrs=[
          clss(["type-summary-editor", "active"]),
          Attr.on_pointerdown(evt => {
            let button: int = Js_of_ocaml.Js.Unsafe.get(evt, "button");
            if (button == 2) {
              let x: float = Js_of_ocaml.Js.Unsafe.get(evt, "clientX");
              let y: float = Js_of_ocaml.Js.Unsafe.get(evt, "clientY");
              Effect.Many([
                Effect.Prevent_default,
                inject(Update.OpenMenu(target, x, y)),
              ]);
            } else {
              inject(Update.Focus(target));
            };
          }),
        ],
        [
          CodeEditable.View.view(
            ~globals,
            ~signal=_ => Ui_effect.Ignore,
            ~edit_mode,
            ~dynamics=editor.dynamics,
            editor,
          ),
        ],
      );
    | _ => view_type(~globals, folded(typ))
    };
  let menu =
    switch (model.menu, row_model.editor) {
    | (Model.Menu(mt, x, y), Model.EditorSlot.SomeEditor(editor))
        when mt == target && row_model.active =>
      let menu_inject = (action: Action.t) =>
        Effect.Many([
          inject(Update.TypeEditor(target, Perform(action))),
          inject(Update.CloseMenu),
        ]);
      let items =
        ContextMenu.get_sections(
          ~showing=type_menu_showing,
          ~info_map=editor.statics.info_map,
          editor.editor.state.zipper,
        )
        |> List.map(
             List.map(
               ContextMenu.menu_item_view(
                 ~inject=menu_inject,
                 ~is_selected=false,
               ),
             ),
           )
        |> ListUtil.join([ContextMenu.divider])
        |> List.concat;
      let expand_item =
        switch (
          Indicated.ci_of(editor.editor.state.zipper, editor.statics.info_map)
        ) {
        | Some(ci) => [
            div(
              ~attrs=[
                clss(["named-menu-item"]),
                Attr.on_pointerdown(_ =>
                  Effect.Many([
                    Effect.Stop_propagation,
                    Effect.Prevent_default,
                    inject(Update.Expand(target, Info.id_of(ci))),
                  ])
                ),
              ],
              [text("Expand type alias")],
            ),
            ContextMenu.divider,
          ]
        | None => []
        };
      let items = expand_item @ items;
      [
        div(
          ~attrs=[
            clss(["context-menu-backdrop"]),
            Attr.on_pointerdown(_ => inject(Update.CloseMenu)),
          ],
          [],
        ),
        div(
          ~attrs=[
            clss(["context-menu", "open-up-right", "type-slice-menu"]),
            Attr.create(
              "style",
              Printf.sprintf("left: %fpx; top: %fpx;", x, y),
            ),
          ],
          [ContextMenu.context_menu(items)],
        ),
      ];
    | _ => []
    };
  div(~attrs=[clss(["type-slot"])], [body, toggle] @ menu);
};

let core_mark_err_view =
    (
      ~globals,
      ~show_type_colon=true,
      ~introduced_labels: list(LabeledTuple.label),
      ~lifted_ty: option(Typ.t),
      ~inferred_label: option(LabeledTuple.label),
      ~ctx: Ctx.t,
      ~ana: Typ.t,
      ~syn_view: option(Typ.t => Node.t)=?,
      ~ana_view: option(Typ.t => Node.t)=?,
      cls: Cls.t,
      m: Mark.t,
    ) => {
  let view_type = view_type(~globals);
  let view_any = view_any(~globals);
  let syn_view =
    Option.value(syn_view, ~default=ty =>
      view_type(ty) |> code_box_container
    );
  let ana_view =
    Option.value(ana_view, ~default=ty =>
      view_type(ty) |> code_box_container
    );
  let ana = Statics.ana_skip_explicit_nonlabel(ana);
  let expectation_view = (~ana: Typ.t, ~syn: Typ.t) =>
    switch (syn.term, ana.term) {
    | (Label(syn_l), Label(an_label)) => [
        code(syn_l),
        text("but expected label"),
        code(an_label),
      ]
    | _ =>
      colon_prefix(show_type_colon)
      @ [
        syn_view(syn),
        text("inconsistent with expected type"),
        ana_view(ana),
      ]
      @ (
        switch (lifted_ty) {
        | None => []
        | Some(lifted) => [text(" lifted to"), view_type(lifted)]
        }
      )
      @ (
        switch (introduced_labels) {
        | [] => []
        | [a] => [text("after automatically added label "), code(a)]
        | _ => [
            text("after automatically added labels "),
            ...ListUtil.join(text(","), List.map(code, introduced_labels)),
          ]
        }
      )
    };
  (
    switch (m) {
    | BadToken(token) =>
      switch (Haz3lcore.Token.bad_token_cls(token)) {
      | BadInt => [text("Integer is too large or too small")]
      | Other => [text(Printf.sprintf("\"%s\" isn't a valid token", token))]
      }
    | BadLabel(label) => [text("Malformed Label: "), view_any(label)]
    | FreeConstructor(name) => [code(name), text("not found")]

    | InvalidLabel(name, expected_labels) =>
      switch (expected_labels) {
      | [] => [
          text("Invalid label: "),
          label_view(name),
          text(". No labels were expected."),
        ]
      | _ => [
          text("Invalid label: "),
          label_view(name),
          text(" is not part of the expected labels: "),
          ...List.map(code, expected_labels),
        ]
      }
    | UnexpectedLabelSort(name) => [
        text("Label "),
        label_view(name),
        text(" is here, but another sort is expected."),
      ]
    | IsMulti => [text("Broken expression")]

    | TupleLabelError({malformed_labels, duplicate_labels, invalid_labels, _}) =>
      (
        List.is_empty(malformed_labels)
          ? []
          : [
            text("Malformed labels: "),
            ...List.map(view_any, malformed_labels),
          ]
      )
      @ (
        List.is_empty(duplicate_labels)
          ? []
          : [
            text("Duplicate labels: "),
            ...List.map(code, duplicate_labels),
          ]
      )
      @ (
        List.is_empty(invalid_labels)
          ? []
          : [text("Invalid labels: "), ...List.map(code, invalid_labels)]
      )
    | DuplicateVar(name, _) => [text("Duplicate Variable:"), code(name)]
    | DuplicateLabel(name, _) => [
        text("Duplicate Label:"),
        label_view(name),
      ]
    | CompareFun(ty) => [text("values cannot be compared:"), view_type(ty)]
    | ExpectationMismatch({ana, syn}) => expectation_view(~ana, ~syn)
    | NoMeet(PolyEq, tys)
    | NoMeet(_, tys) when ana.term == Unknown(SynSwitch) => [
        text(elements_noun(cls) ++ " have inconsistent types:"),
        ...ListUtil.join(
             text(","),
             List.map(view_type, Typ.of_source(tys)),
           ),
      ]
    | NoMeet(wrap, _) =>
      let syn: Typ.t = SynTy.meet_of(wrap, Unknown(Internal) |> Typ.temp);
      switch (Typ.meet(ctx, ana, syn)) {
      | Some(_) => [text("Type error")]
      | None =>
        switch (ana.term, syn.term) {
        | (Label(_), _) => [text("Malformed Label: "), view_any(Typ(syn))]
        | _ => expectation_view(~ana, ~syn)
        }
      };
    | ExplicitNonlabel => [text("Type error")]
    | Free(_)
    | InexhaustiveMatch(_)
    | IsDeferral(_)
    | IsBadPartialAp(_)
    | BuiltinError(_)
    | InvalidUseMode(_)
    | IsLivelitName(_)
    | BadTrivAp(_)
    | DotOperatorRequiresTuple
    | TupleExtensionRequiresTuples
    | LabelNotFound(_)
    | BadOperator(_)
    | BadLivelitModel(_)
    | BadTheorem(_)
    | Redundant
    | ExpectedConstructor
    | TypFreeTypeVariable(_)
    | TypKindMismatch(_)
    | TypParamApplyNonArrowKind(_)
    | TypParamApplyArityMismatch(_)
    | TypAbsApplyArityMismatch(_)
    | TypDuplicateConstructor(_)
    | TypDuplicateLabels(_, _)
    | TypWantTypeFoundAp
    | TypWantLabel
    | TypWantProduct(_)
    | TypWantConstructorFoundType(_)
    | TypWantConstructorFoundAp
    | TypParseFailure
    | TPatShadowsType(_)
    | TPatNotAVar(_)
    | TPatParamNotAtAliasHead(_) => [text("Type error")]
    }
  )
  @ (
    switch (inferred_label) {
    | None => []
    | Some(l) => [text(" for label "), label_view(l)]
    }
  );
};

let common_warn_view = (warning: Warning.t) => {
  switch (warning) {
  | WarningPat(UnusedVar(name)) => [
      text("Warning: Variable"),
      code(name),
      text("is unused."),
    ]
  | None => []
  };
};
let common_ok_view =
    (
      ~globals,
      ~show_type_colon=true,
      ~reordered: bool,
      ~introduced_labels: list(LabeledTuple.label),
      ~lifted_ty: option(Typ.t),
      ~inferred_label: option(LabeledTuple.label),
      ~label_sort: bool,
      ~syn_view: option(Typ.t => Node.t)=?,
      ~ana_view: option(Typ.t => Node.t)=?,
      cls: Cls.t,
      ok: Message.ok_common,
    ) => {
  let view_type = t => view_type(~globals, folded(t));
  let syn_view = Option.value(syn_view, ~default=view_type);
  let ana_view = Option.value(ana_view, ~default=view_type);
  (
    switch (cls, ok) {
    | (Pat(EmptyHole), _) when label_sort => []
    | (Exp(EmptyHole), _) when label_sort => []
    | (Pat(ExplicitNonlabel), _) when label_sort => [
        text("Explicitly unlabeled entry"),
      ]
    | (Exp(ExplicitNonlabel), _) when label_sort => [
        text("Explicitly unlabeled entry"),
      ]
    | (Exp(MultiHole) | Pat(MultiHole), _) => [
        text("Expecting operator or delimiter"),
      ]
    | (Exp(EmptyHole), Syn(_)) => [text("Fillable by any expression")]
    | (Pat(EmptyHole), Syn(_)) => [text("Fillable by any pattern")]
    | (Exp(EmptyHole), Ana(Consistent({ana, _}))) => [
        text("Fillable by any expression of type"),
        ana_view(ana),
      ]
    | (Pat(EmptyHole), Ana(Consistent({ana, _}))) => [
        text("Fillable by any pattern of type"),
        ana_view(ana),
      ]
    | (_, Syn(syn)) =>
      switch (syn.term) {
      | Label(l) => [label_view(l)]
      | _ => colon_prefix(show_type_colon) @ [syn_view(syn)]
      }
    | (Pat(Var) | Pat(Wild) | Pat(ApFunc), Ana(Consistent({ana, _}))) =>
      /* Pat(ApFunc) is only produced by the `let f(args) = ...` function
         sugar (see FunctionSugar.re), where it denotes the function binder
         as a whole. Render it the same way as a plain variable binder. */
      colon_prefix(show_type_colon) @ [ana_view(ana)]
    | (_, Ana(Consistent({ana, syn, _})))
        when Equality.semantic.typ(ana, syn) =>
      switch (syn.term) {
      | Label(l) => [label_view(l), text(" is a valid label")]
      | _ =>
        colon_prefix(show_type_colon)
        @ [syn_view(syn)]
        @ [text("equals expected type")]
        @ [ana_view(ana)]
        @ (
          switch (lifted_ty) {
          | None => []
          | Some(lifted) => [text(" lifted to"), view_type(lifted)]
          }
        )
        @ (
          switch (introduced_labels) {
          | [] => []
          | [a] => [text("by automatically adding label "), label_view(a)]
          | _ => [
              text("by automatically adding labels "),
              ...ListUtil.join(
                   text(","),
                   List.map(label_view, introduced_labels),
                 ),
            ]
          }
        )
        @ (
          switch (reordered) {
          | false => []
          | true => [text(" after reordering by labels ")]
          }
        )
      }
    | (_, Ana(Consistent({ana, syn, _}))) =>
      (
        switch (syn.term) {
        | Label(l) => [code(l), text(" is a valid label")]
        | _ =>
          colon_prefix(show_type_colon)
          @ [syn_view(syn), text("consistent with expected type")]
        }
      )
      @ [ana_view(ana)]
      @ (
        switch (lifted_ty) {
        | None => []
        | Some(lifted) => [text(" lifted to"), view_type(lifted)]
        }
      )
      @ (
        switch (introduced_labels) {
        | [] => []
        | [a] => [text("by automatically adding label "), label_view(a)]
        | _ => [
            text("by automatically adding labels "),
            ...ListUtil.join(
                 text(","),
                 List.map(label_view, introduced_labels),
               ),
          ]
        }
      )
      @ (
        switch (reordered) {
        | false => []
        | true => [text(" after reordering by labels ")]
        }
      )
    | (_, Ana(InternallyInconsistent({ana, nomeet: tys}))) =>
      [
        text(elements_noun(cls) ++ " have inconsistent types:"),
        ...ListUtil.join(text(","), List.map(view_type, tys)),
      ]
      @ [text("but consistent with expected"), ana_view(ana)]
    }
  )
  @ (
    switch (inferred_label) {
    | None => []
    | Some(l) => [text(" for label "), label_view(l)]
    }
  );
};

let underdetermined_typ_view =
    (~globals, underdetermined: Message.underdetermined_typ) => {
  let view_type = view_type(~globals);
  switch (underdetermined) {
  | ProdExtensionUnderdetermined(tys) => [
      text("Cannot determine type of product extension with argument types:"),
      ...ListUtil.join(text(","), List.map(view_type, tys)),
    ]
  | ProdProjectionMissingLabel(label, labels) => [
      text("Cannot project label "),
      label_view(label),
      text(". Valid labels are: "),
      ...List.map(code, labels),
    ]
  | ProdProjectionBadArgs({product, label}) =>
    let product_error =
      switch (product) {
      | Some(ty) => [
          text("type"),
          view_type(ty),
          text("is not a tuple type"),
        ]
      | None => []
      };
    let label_error =
      switch (label) {
      | Some(ty) => [
          text("label"),
          view_type(ty),
          text("is not a valid label: "),
        ]
      | None => []
      };

    [text("Cannot determine projected type because ")]
    @ (
      ListUtil.join(
        [text(" and ")],
        [product_error, label_error] |> List.filter(x => x != []),
      )
      |> List.concat
    );
  };
};

let typ_ok_view = (~globals, cls: Cls.t, ok: Message.ok_typ) => {
  let view_type = view_type(~globals);
  switch (ok) {
  | EmptyLabel
  | Default => []
  | Type(_) when cls == Typ(EmptyHole) => [text("Fillable by any type")]
  | Type(ty) =>
    [view_type(ty)]
    @ (
      switch (cls) {
      | Typ(Label) => []
      | _ => [text("is a type")]
      }
    )

  | TypeAlias(name, ty_lookup) => [
      view_type(Var(name) |> Typ.fresh),
      text("is equal to"),
      view_type(ty_lookup),
    ]
  | WHNormalizedTo({unnormalized, whnormalized}) => [
      view_type(unnormalized),
      text("is equal to"),
      view_type(whnormalized),
    ]
  | Kind(kind) => [text("has kind "), code(TypKind.to_string(kind))]
  | Variant(name, sum_ty) => [
      view_type(Var(name) |> Typ.fresh),
      text("is a sum type constuctor of type"),
      view_type(sum_ty),
    ]
  | TypeUnderdetermined(underdetermined) =>
    underdetermined_typ_view(~globals, underdetermined)
  };
};

let typ_mark_err_view = (~globals, m: Mark.t) => {
  let view_type = view_type(~globals);
  switch (m) {
  | TypFreeTypeVariable(name) => [
      view_type(Var(name) |> Typ.fresh),
      text("not found"),
    ]
  | BadToken(token) => [code(token), text("not a type or type operator")]
  | TypKindMismatch({expected, actual}) => [
      text("Expected kind "),
      code(TypKind.to_string(expected)),
      text(", found "),
      code(TypKind.to_string(actual)),
    ]
  | TypParamApplyNonArrowKind(kind) => [
      text("Cannot apply a type of kind "),
      code(TypKind.to_string(kind)),
    ]
  | TypParamApplyArityMismatch({callee, expected, actual, _}) => [
      code(Typ.pretty_print(callee)),
      text(" expects "),
      code(string_of_int(expected)),
      text(" argument" ++ (expected == 1 ? "" : "s") ++ ", got "),
      code(string_of_int(actual)),
    ]
  | TypAbsApplyArityMismatch({expected, actual}) => [
      text("Type abstraction expects "),
      code(string_of_int(expected)),
      text(" type argument" ++ (expected == 1 ? "" : "s") ++ ", got "),
      code(string_of_int(actual)),
    ]
  | TypWantConstructorFoundAp
  | TypWantConstructorFoundType(_) => [text("Expected a constructor")]
  | TypWantTypeFoundAp => [text("Must be part of a sum type")]
  | TypWantLabel => [text("Expect a valid label")]
  | InvalidLabel(name, expected_labels) =>
    switch (expected_labels) {
    | [] => [
        text("Member "),
        label_view(name),
        text(" not found — no members available"),
      ]
    | _ => [
        text("Member "),
        label_view(name),
        text(" not found. Available: "),
        text(String.concat(", ", expected_labels)),
      ]
    }
  | TypDuplicateLabels(labels, _) => [
      text("Duplicate labels within tuple: "),
      ...List.map(label_view, labels),
    ]
  | DuplicateLabel(name, _) => [
      text("Duplicate Label: "),
      label_view(name),
    ]
  | TypDuplicateConstructor(name) => [
      view_type(Var(name) |> Typ.fresh),
      text("already used in this sum"),
    ]
  | TypParseFailure => [text("Parse failure")]
  | TypWantProduct(ty) => [
      text("Expected a tuple type, found type"),
      view_type(ty),
    ]
  | _ => [text("Type error")]
  };
};

let rec automatic_inserted_labels_exp =
        (info: option(Info.exp)): list(string) =>
  switch (Option.bind(info, i => i.label_inference)) {
  | Some(MultiLabelInference({introduced_labels, _})) => introduced_labels
  | Some(SingletonLabelInference({label, pre_labeled_info})) =>
    [label] @ automatic_inserted_labels_exp(Some(pre_labeled_info))
  | _ => []
  };

let rec automatic_inserted_labels_pat =
        (info: option(Info.pat)): list(string) =>
  switch (Option.bind(info, i => i.label_inference)) {
  | Some(MultiLabelInference({introduced_labels, _})) => introduced_labels
  | Some(SingletonLabelInference({label, pre_labeled_info})) =>
    [label] @ automatic_inserted_labels_pat(Some(pre_labeled_info))
  | _ => []
  };

let exp_mark_err_view =
    (
      ~globals,
      ~show_type_colon=true,
      ~syn_view: option(Typ.t => Node.t)=?,
      ~ana_view: option(Typ.t => Node.t)=?,
      cls: Cls.t,
      m: Mark.t,
      info: Info.exp,
    ) => {
  let introduced_labels =
    switch (info.label_inference) {
    | Some(MultiLabelInference({introduced_labels, _})) => introduced_labels
    | Some(SingletonLabelInference({label, pre_labeled_info})) =>
      [label] @ automatic_inserted_labels_exp(Some(pre_labeled_info))
    | _ => []
    };
  let lifted_ty =
    switch (info.label_inference) {
    | Some(SingletonLabelInference(_)) => Some(info.ty)
    | _ => None
    };
  let inferred_label = info.inferred_label;
  let view_type = view_type(~globals);
  let view_any = view_any(~globals);
  let ctx = info.ctx;
  let ana = info.ana;
  let common_from_core = () =>
    div_err(
      core_mark_err_view(
        ~globals,
        ~show_type_colon,
        ~introduced_labels,
        ~lifted_ty,
        ~inferred_label,
        ~ctx,
        ~ana,
        ~syn_view?,
        ~ana_view?,
        cls,
        m,
      ),
    );
  switch (m) {
  | Free(name) => div_err([code(name), text("not found")])
  | InexhaustiveMatch(_, inner_marks, example) =>
    let cls_str = Cls.show(cls);
    let additional =
      switch (
        Mark.highest(inner_marks),
        Statics.ana_skip_explicit_nonlabel(ana).term,
      ) {
      | (Some(NoMeet(PolyEq, tys)), _) => Some(Typ.of_source(tys))
      | (Some(NoMeet(_, tys)), Unknown(SynSwitch)) =>
        Some(Typ.of_source(tys))
      | _ => None
      };
    switch (additional) {
    | None =>
      div_err([
        text(
          cls_str ++ " is inexhaustive. An example of a missing pattern is ",
        ),
        view_any(example),
      ])
    | Some(tys) =>
      let cls_str = String.uncapitalize_ascii(cls_str);
      div_err([
        div_err([
          text(elements_noun(cls) ++ " have inconsistent types:"),
          ...ListUtil.join(text(","), List.map(view_type, tys)),
        ])
        |> code_box_container,
        text(
          "; "
          ++ cls_str
          ++ " is inexhaustive. An example of a missing pattern is ",
        ),
        view_any(example),
      ]);
    };
  | IsDeferral(InAp) =>
    div_err([
      text("(internal) deferral in application is not an error mark"),
    ])
  | IsDeferral(_) =>
    div_err([text("Deferral must appear as a function argument")])
  | IsBadPartialAp(NoDeferredArgs) =>
    div_err([text("Expected at least one non-deferred argument")])
  | IsBadPartialAp(ArityMismatch({expected, actual})) =>
    div_err([
      text(
        "Arity mismatch: expected "
        ++ string_of_int(expected)
        ++ " argument"
        ++ (expected == 1 ? "" : "s")
        ++ ", got "
        ++ string_of_int(actual)
        ++ " arguments",
      ),
    ])
  | BuiltinError(e) =>
    switch (e) {
    | MissingLabels(labels) =>
      div_err([
        text("Labels not present in tuple: "),
        ...List.map(label_view, labels),
      ])
    | ToLvsMissingLabelsOnTuple(_) =>
      div_err([
        text(
          "All entries in the argument must have labels, but some were not provided",
        ),
      ])
    | ProjectLabelsMissingLabels(labels) =>
      div_err([
        text("Projected tuple does not have the following labels: "),
        ...List.map(label_view, labels),
      ])
    | ArgumentMustBeTuple => div_err([text("Argument must be a tuple")])
    | AtLeast2Arguments =>
      div_err([text("Must have 2 or more direct arguments")])
    | Exactly2Arguments =>
      div_err([text("Must have exactly 2 direct arguments")])
    | ArgumentMustBeListOfTuples =>
      div_err([text("First argument must be a list of labeled tuples")])
    | PivotLabelIsNotString(ty) =>
      div_err([
        text("Pivot column must be a string, but got: "),
        view_type(ty),
      ])
    }
  | InvalidUseMode({bad_typ, _}) =>
    div_err([
      text("Cannot use type "),
      view_type(bad_typ) |> code_box_container,
      text(" for number operators and literals."),
    ])
  | BadTrivAp(ty) =>
    div_err([
      text("Function argument type"),
      view_type(ty),
      text("inconsistent with"),
      view_type(Prod([]) |> Typ.fresh),
    ])
  | TupleExtensionRequiresTuples =>
    div_err([text("Tuple extension requires tuple")])
  | DotOperatorRequiresTuple =>
    div_err([text("Requires tuple for first argument")])
  | IsLivelitName({name, _}) =>
    switch (Ctx.lookup_livelit(ctx, name)) {
    | None =>
      div_err([
        text("Livelit with name"),
        code(name),
        text("not found, and also, it's a livelit"),
      ])
    | Some(_) =>
      div_err([text("(internal) livelit should not surface as error")])
    }
  | BadOperator(msg) => div_err([text("Invalid operator: "), text(msg)])
  | LabelNotFound(name, labels) =>
    div_err([
      text("Label "),
      label_view(name),
      text(" not found in tuple's labels: "),
      ...List.map(label_view, labels),
    ])
  | BadLivelitModel(_) => div_err([text("Bad internal livelit model")])
  | BadTheorem(typ) =>
    div_err([
      text("Theorem pattern is not of the form p : t, got "),
      view_type(typ),
    ])
  | TypFreeTypeVariable(_)
  | TypKindMismatch(_)
  | TypParamApplyNonArrowKind(_)
  | TypParamApplyArityMismatch(_)
  | TypDuplicateConstructor(_)
  | TypDuplicateLabels(_, _)
  | TypWantTypeFoundAp
  | TypWantLabel
  | TypWantProduct(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TPatParamNotAtAliasHead(_) =>
    div_err([text("(internal) typ/tpat mark on expression")])
  | TypAbsApplyArityMismatch({expected, actual}) =>
    div_err([
      text("Type abstraction expects "),
      code(string_of_int(expected)),
      text(" type argument" ++ (expected == 1 ? "" : "s") ++ ", got "),
      code(string_of_int(actual)),
    ])
  | Redundant
  | ExpectedConstructor =>
    div_err([text("(internal) pattern-only mark on expression")])
  | FreeConstructor(_)
  | BadToken(_)
  | BadLabel(_)
  | ExplicitNonlabel
  | UnexpectedLabelSort(_)
  | InvalidLabel(_, _)
  | TupleLabelError(_)
  | IsMulti
  | DuplicateLabel(_, _)
  | DuplicateVar(_, _)
  | ExpectationMismatch(_)
  | NoMeet(_)
  | CompareFun(_) => common_from_core()
  };
};

let exp_view =
    (
      ~globals,
      ~show_type_colon=true,
      ~slicing: option((Model.t, Update.t => Ui_effect.t(unit)))=?,
      cls: Cls.t,
      message: Message.t,
      info: Info.exp,
    ) => {
  let (syn_view, ana_view): (
    option(Typ.t => Node.t),
    option(Typ.t => Node.t),
  ) =
    switch (slicing) {
    | None => (None, None)
    | Some((model, inject)) => (
        Some(type_slot(~globals, ~model, ~inject, Synthesizing)),
        Some(type_slot(~globals, ~model, ~inject, Analyzing)),
      )
    };
  let introduced_labels =
    switch (info.label_inference) {
    | Some(MultiLabelInference({introduced_labels, _})) => introduced_labels
    | Some(SingletonLabelInference({label, pre_labeled_info})) =>
      [label] @ automatic_inserted_labels_exp(Some(pre_labeled_info))
    | _ => []
    };
  let reordered =
    switch (info.label_inference) {
    | Some(MultiLabelInference({reordered, _})) => reordered
    | _ => false
    };
  let lifted_ty =
    switch (info.label_inference) {
    | Some(SingletonLabelInference(_)) => Some(info.ty)
    | _ => None
    };
  let inferred_label = info.inferred_label;
  let marks = info.marks;
  switch (marks != []) {
  | false =>
    switch (message) {
    | Exp(Default) =>
      div_ok(
        common_ok_view(
          ~globals,
          ~show_type_colon,
          ~lifted_ty,
          ~reordered,
          ~introduced_labels,
          ~inferred_label,
          ~label_sort=info.label_sort,
          ~syn_view?,
          ~ana_view?,
          cls,
          Message.Syn(info.elab_syn_ty),
        ),
      )
    | Exp(AnaDeferralConsistent(ana)) =>
      let render = Option.value(ana_view, ~default=view_type(~globals));
      div_ok([text("Expecting type"), render(ana)]);
    | Exp(Common(ok)) =>
      div_ok(
        common_ok_view(
          ~globals,
          ~show_type_colon,
          ~lifted_ty,
          ~reordered,
          ~introduced_labels,
          ~inferred_label,
          ~label_sort=info.label_sort,
          ~syn_view?,
          ~ana_view?,
          cls,
          ok,
        ),
      )
    | Pat(_)
    | TypOk(_)
    | TPatOk(_) =>
      failwith("CursorInspector.exp_view: expected Message.Exp(...)")
    }
  | true =>
    switch (Mark.highest(marks)) {
    | Some(m) =>
      exp_mark_err_view(
        ~globals,
        ~show_type_colon,
        ~syn_view?,
        ~ana_view?,
        cls,
        m,
        info,
      )
    | None =>
      div_err([
        text("(internal) expression marks indicate error but no syn mark"),
      ])
    }
  };
};

let pat_marks_err_view =
    (
      ~globals,
      ~show_type_colon=true,
      ~syn_view: option(Typ.t => Node.t)=?,
      ~ana_view: option(Typ.t => Node.t)=?,
      cls: Cls.t,
      marks: list(Mark.t),
      info: Info.pat,
    ) => {
  let ctx = info.ctx;
  let ana = info.ana;
  let lifted_ty =
    switch (info.label_inference) {
    | Some(SingletonLabelInference(_)) => Some(info.ty)
    | _ => None
    };
  let inferred_label = info.inferred_label;
  let introduced_labels =
    switch (info.label_inference) {
    | Some(MultiLabelInference({introduced_labels, _})) => introduced_labels
    | Some(SingletonLabelInference({label, pre_labeled_info})) =>
      [label] @ automatic_inserted_labels_pat(Some(pre_labeled_info))
    | _ => []
    };

  switch (marks) {
  | [Redundant, ...tl] =>
    let additional = Mark.highest(tl);
    switch (additional) {
    | None => div_err([text("Pattern is redundant")])
    | Some(m) =>
      div_err([
        div_err(
          core_mark_err_view(
            ~globals,
            ~show_type_colon,
            ~inferred_label,
            ~introduced_labels,
            ~lifted_ty,
            ~ctx,
            ~ana,
            ~syn_view?,
            ~ana_view?,
            cls,
            m,
          ),
        )
        |> code_box_container,
        text("; pattern is redundant"),
      ])
    };
  | [ExpectedConstructor, ..._] => div_err([text("Expected a constructor")])
  | _ =>
    switch (Mark.highest(marks)) {
    | None => div_err([text("(internal) pattern error but no pat syn mark")])
    | Some(m) =>
      div_err(
        core_mark_err_view(
          ~globals,
          ~show_type_colon,
          ~inferred_label,
          ~introduced_labels,
          ~lifted_ty,
          ~ctx,
          ~ana,
          ~syn_view?,
          ~ana_view?,
          cls,
          m,
        ),
      )
    }
  };
};

let pat_view =
    (
      ~globals,
      ~show_type_colon=true,
      ~slicing: option((Model.t, Update.t => Ui_effect.t(unit)))=?,
      cls: Cls.t,
      message: Message.t,
      info: Info.pat,
    ) => {
  let (syn_view, ana_view): (
    option(Typ.t => Node.t),
    option(Typ.t => Node.t),
  ) =
    switch (slicing) {
    | None => (None, None)
    | Some((model, inject)) => (
        Some(type_slot(~globals, ~model, ~inject, Synthesizing)),
        Some(type_slot(~globals, ~model, ~inject, Analyzing)),
      )
    };
  let lifted_ty =
    switch (info.label_inference) {
    | Some(SingletonLabelInference(_)) => Some(info.ty)
    | _ => None
    };
  let inferred_label = info.inferred_label;
  let introduced_labels =
    switch (info.label_inference) {
    | Some(MultiLabelInference({introduced_labels, _})) => introduced_labels
    | Some(SingletonLabelInference({label, pre_labeled_info})) =>
      [label] @ automatic_inserted_labels_pat(Some(pre_labeled_info))
    | _ => []
    };

  let marks = info.marks;
  marks != []
    ? pat_marks_err_view(
        ~globals,
        ~show_type_colon,
        ~syn_view?,
        ~ana_view?,
        cls,
        marks,
        info,
      )
    : {
      let ok =
        switch (message) {
        | Pat(Default) => Message.Syn(info.elab_syn_ty)
        | Pat(Common(ok)) => ok
        | Exp(_)
        | TypOk(_)
        | TPatOk(_) =>
          failwith("CursorInspector.pat_view: expected Message.Pat(...)")
        };
      let ok_view =
        common_ok_view(
          ~globals,
          ~show_type_colon,
          ~lifted_ty,
          ~reordered=
            switch (info.label_inference) {
            | Some(MultiLabelInference({reordered, _})) => reordered
            | _ => false
            },
          ~introduced_labels,
          ~inferred_label,
          ~label_sort=info.label_sort,
          ~syn_view?,
          ~ana_view?,
          cls,
          ok,
        );
      switch (info.warnings) {
      | [Pat(UnusedVar(name))] =>
        if (globals.settings.core.display_warnings) {
          div_warn(common_warn_view(WarningPat(UnusedVar(name))));
        } else {
          div_ok(ok_view);
        }
      | _ => div_ok(ok_view)
      };
    };
};

let typ_view =
    (
      ~globals,
      cls: Cls.t,
      ~marks: list(Mark.t),
      ~message: option(Message.t),
    )
    : Node.t =>
  switch (marks) {
  | [] =>
    switch (message) {
    | Some(TypOk(o)) => div_ok(typ_ok_view(~globals, cls, o))
    | Some(Pat(_) | Exp(_) | TPatOk(_)) =>
      div_err([text("(internal) expected TypOk")])
    | None => div_err([text("(internal) missing type ok payload")])
    }
  | ms =>
    switch (Mark.highest(ms)) {
    | Some(m) => div_err(typ_mark_err_view(~globals, m))
    | None => div_err([text("(internal) missing type mark")])
    }
  };

let tpat_view =
    (~globals, _: Cls.t, ~marks: list(Mark.t), ~message: option(Message.t))
    : Node.t => {
  let view_type = view_type(~globals);
  let kind_view = kind => [
    text("has kind "),
    code(TypKind.to_string(kind)),
  ];
  switch (marks) {
  | [] =>
    switch (message) {
    | Some(TPatOk(Message.Empty)) =>
      div_ok([text("Fillable with a new alias")])
    | Some(TPatOk(Message.Default)) => div_ok([])
    | Some(TPatOk(TypeAlias({name, kind, def: Some(def)})))
        when globals.settings.inspector_expanded =>
      div_ok([code(name), text("="), view_type(def), ...kind_view(kind)])
    | Some(TPatOk(TypeAlias({name, kind, _}))) =>
      div_ok([code(name), ...kind_view(kind)])
    | Some(TPatOk(TypeParameter({name, kind}))) =>
      div_ok([
        code(name),
        text("is a type parameter and "),
        ...kind_view(kind),
      ])
    | Some(Pat(_) | Exp(_) | TypOk(_)) =>
      div_err([text("(internal) expected TPatOk")])
    | None => div_err([text("(internal) missing tpat ok payload")])
    }
  | ms =>
    switch (Mark.highest(ms)) {
    | None => div_err([text("(internal) missing type pattern mark")])
    | Some(m) =>
      switch (m) {
      | TPatNotAVar(NotCapitalized) =>
        div_err([text("Must begin with a capital letter")])
      | TPatNotAVar(Other) => div_err([text("Expected an alias")])
      | TPatShadowsType(name, BaseTyp) =>
        div_err([
          text("Can't shadow base type"),
          view_type(Var(name) |> Typ.fresh),
        ])
      | TPatShadowsType(name, TyAlias) =>
        div_err([
          text("Can't shadow existing alias"),
          view_type(Var(name) |> Typ.fresh),
        ])
      | TPatShadowsType(name, TyVar) =>
        div_err([
          text("Can't shadow existing type variable"),
          view_type(Var(name) |> Typ.fresh),
        ])
      | TPatParamNotAtAliasHead(_) =>
        div_err([
          text("This form is only allowed as the head of a type alias"),
        ])
      | _ => div_err([text("Type pattern error")])
      }
    }
  };
};

let secondary_view = (cls: Cls.t) => div_ok([text(cls |> Cls.show)]);

let explain_error_tooltip = "Explain this type error by slicing both types up to their first inconsistency.";

let explain_error_button =
    (~active: bool, ~inject: Update.t => Ui_effect.t(unit)) =>
  div(
    ~attrs=[
      clss(["explain-error-button"] @ (active ? ["active"] : [])),
      Attr.title(explain_error_tooltip),
      Attr.on_pointerdown(_ =>
        Effect.Many([Effect.Stop_propagation, inject(Update.ExplainError)])
      ),
    ],
    [Icons.explain_this, text("Explain error")],
  );

let view_of_info =
    (
      ~globals,
      ~slice_header=false,
      ~slicing: option((Model.t, Update.t => Ui_effect.t(unit)))=?,
      ci,
    )
    : list(Node.t) => {
  let error_button =
    switch (slicing) {
    | Some((model, inject)) when ErrorSlicing.for_info(ci) != None => [
        explain_error_button(~active=Update.explaining(model, ci), ~inject),
      ]
    | _ => []
    };
  let wrapper = status_view =>
    [term_view(~globals, ~slice_header, ci), status_view] @ error_button;
  switch (ci) {
  | Secondary(_) => wrapper(div([]))
  | InfoMod({cls, _}) => wrapper(div_ok([text(cls |> Cls.show)]))
  | InfoSig({cls, _}) => wrapper(div_ok([text(cls |> Cls.show)]))
  | InfoMPat({cls, _}) => wrapper(div_ok([text(cls |> Cls.show)]))
  | InfoExp({cls, message, _} as ie) =>
    wrapper(exp_view(~globals, ~slicing?, cls, message, ie))
  | InfoPat({cls, message, _} as ip) =>
    wrapper(pat_view(~globals, ~slicing?, cls, message, ip))
  | InfoTyp({cls, marks, message, _}) =>
    wrapper(typ_view(~globals, cls, ~marks, ~message))
  | InfoTPat({cls, marks, message, _}) =>
    wrapper(tpat_view(~globals, cls, ~marks, ~message))
  | InfoDrv(ci) => wrapper(DrvCursorInspector.drv_view(~globals, ci))
  };
};

let status_class = (~globals: Globals.t, ci): string =>
  Info.is_error(ci)
    ? errc
    : Info.is_warning(ci) && globals.settings.core.display_warnings
        ? warnc : okc;

let bar_of_info =
    (~globals: Globals.t, ~slicing=?, ~id=?, ~extra_cls: list(string)=[], ci)
    : Node.t =>
  div(
    ~attrs=
      (
        switch (id) {
        | Some(id) => [Attr.id(id)]
        | None => []
        }
      )
      @ [
        clss(["cursor-inspector", status_class(~globals, ci)] @ extra_cls),
      ],
    view_of_info(~globals, ~slicing?, ci),
  );

let fold_bar_of_info = (~globals: Globals.t, ci): Node.t => {
  let body =
    switch (Info.projector_kind_of(ci)) {
    | Some(ProjectorKind.Fold) => [
        term_view(~globals, ~slice_header=true, ci),
        div_ok([text("ignored typing info")]),
      ]
    | _ => view_of_info(~globals, ~slice_header=true, ci)
    };
  div(
    ~attrs=[
      clss([
        "cursor-inspector",
        status_class(~globals, ci),
        "secondary",
        "fold-source",
      ]),
    ],
    body,
  );
};

let secondary_info =
    (~model: Model.t, fallback: option(Info.t)): option(Info.t) =>
  switch (model.focus_target) {
  | Model.Main => fallback
  | Model.Fold(target) =>
    switch (Model.row(target, model).editor) {
    | Model.EditorSlot.SomeEditor(editor) =>
      switch (
        Indicated.ci_of(editor.editor.state.zipper, editor.statics.info_map)
      ) {
      | Some(_) as ci => ci
      | None => fallback
      }
    | Model.EditorSlot.NoEditor => fallback
    }
  };

let secondary_bar =
    (~globals: Globals.t, ~model: Model.t, ~fallback: Info.t): Node.t =>
  switch (model.focus_target) {
  | Model.Fold(target) =>
    switch (Model.row(target, model).editor) {
    | Model.EditorSlot.SomeEditor(editor) =>
      switch (
        Indicated.ci_of(editor.editor.state.zipper, editor.statics.info_map)
      ) {
      | Some(fold_ci) => fold_bar_of_info(~globals, fold_ci)
      | None => bar_of_info(~globals, ~extra_cls=["secondary"], fallback)
      }
    | Model.EditorSlot.NoEditor =>
      bar_of_info(~globals, ~extra_cls=["secondary"], fallback)
    }
  | Model.Main => bar_of_info(~globals, ~extra_cls=["secondary"], fallback)
  };

/* The bar's toggle for the panel above it: shows the inspected item with
   its types whole (#2674). */
let expand_toggle = (~globals: Globals.t): Node.t => {
  let open_ = globals.settings.inspector_expanded;
  div(
    ~attrs=[
      clss(["ci-expand"] @ (open_ ? ["open"] : [])),
      Attr.title(
        open_
          ? "Close the full view" : "Show the types in full, on several lines",
      ),
      Attr.on_click(_ => globals.inject_global(Set(InspectorExpanded))),
    ],
    [text(open_ ? "\u{2921}" : "\u{2922}")],
  );
};

let panel_secondary: ref(option(Node.t)) = ref(Option.None);

let view =
    (
      ~globals: Globals.t,
      ~model: Model.t,
      ~inject: Update.t => Ui_effect.t(unit),
      ~anchor_info: option(Info.t)=None,
      cursor: Cursor.cursor(Editors.Update.t),
    ) => {
  let toggle = expand_toggle(~globals);
  bar_toggle := Some(toggle);
  panel_secondary := Option.None;
  let expanded = globals.settings.inspector_expanded;
  /* the bar prints on one line, however the panel prints */
  let globals = {
    ...globals,
    settings: {
      ...globals.settings,
      inspector_expanded: false,
    },
  };
  /* children are built first, so a type among them has taken the toggle;
     if none did, it goes at the bar's end */
  let bar_view = children => {
    let rest =
      switch (bar_toggle^) {
      | Some(toggle) =>
        bar_toggle := Option.None;
        [toggle];
      | None => []
      };
    div(~attrs=[Attr.id("bottom-bar")], children @ rest);
  };
  let err_view = err =>
    bar_view([
      div(
        ~attrs=[
          Attr.id("cursor-inspector"),
          clss(["cursor-inspector", "no-info"]),
        ],
        [div(~attrs=[clss(["icon"])], [Icons.magnify]), text(err)],
      ),
    ]);
  switch (cursor.info) {
  | _ when !globals.settings.core.statics => div_empty
  | None => err_view("Whitespace or Comment")
  | Some(ci) when Model.has_active(model) =>
    let anchor_ci = Option.value(anchor_info, ~default=ci);
    let slicing_bar =
      bar_of_info(
        ~globals,
        ~slicing=(model, inject),
        ~id="cursor-inspector",
        ~extra_cls=["slicing-active"],
        anchor_ci,
      );
    let plain_bar = secondary_bar(~globals, ~model, ~fallback=ci);
    if (expanded) {
      panel_secondary := Some(plain_bar);
      bar_view([slicing_bar]);
    } else {
      bar_view([plain_bar, slicing_bar]);
    };
  | Some(ci) =>
    bar_view([
      bar_of_info(
        ~globals,
        ~slicing=(Model.refresh_for_info(ci, model), inject),
        ~id="cursor-inspector",
        ci,
      ),
    ])
  };
};

/* The panel's height once its top edge has been dragged, in pixels. Until
   then it is as tall as what it shows, up to a limit (the CSS). Kept here,
   not in the settings: a drag sets it many times a second. */
let panel_height: ref(option(int)) = ref(Option.None);

/* The panel's top edge: drag it to make the panel any height, up to the
   top of the window. The drag sets the panel's style directly, as the
   sidebar's resize handle does, and panel_height keeps it for redraws. */
let resize_grip = (): Node.t => {
  open Js_of_ocaml;
  let bottom = ref(0.);
  let rec handle_mousemove = event => {
    let y: float = Js.Unsafe.coerce(event)##.clientY;
    let h =
      max(60, min(int_of_float(bottom^ -. y), int_of_float(bottom^)));
    panel_height := Some(h);
    switch (JsUtil.get_elem_by_id_opt("ci-expanded")) {
    | Some(elem) =>
      Js.Unsafe.coerce(elem)##.style##.height :=
        Js.string(string_of_int(h) ++ "px")
    | None => ()
    };
  }
  and handle_mouseup = _ => {
    let doc = Js.Unsafe.coerce(Dom_html.document);
    let _ = doc##removeEventListener("mousemove", handle_mousemove);
    let _ = doc##removeEventListener("mouseup", handle_mouseup);
    ();
  };
  let handle_mousedown = _ => {
    switch (JsUtil.get_elem_by_id_opt("ci-expanded")) {
    | Some(elem) => bottom :=  elem##getBoundingClientRect##.bottom
    | None => ()
    };
    let doc = Js.Unsafe.coerce(Dom_html.document);
    let _ = doc##addEventListener("mousemove", handle_mousemove);
    let _ = doc##addEventListener("mouseup", handle_mouseup);
    /* no text selection while dragging */
    Effect.Prevent_default;
  };
  div(
    ~attrs=[
      clss(["ci-expanded-grip"]),
      Attr.title("Drag to resize"),
      Attr.on_mousedown(handle_mousedown),
    ],
    [],
  );
};

/* The panel over the bar, while it is open: what the bar inspects, its
   types and terms printed whole, on several lines (#2674). It follows the
   caret, and closes from the bar's toggle. */
let context_pick =
    (~model: Model.t, ~inject: Update.t => Ui_effect.t(unit), entry, shown)
    : (Typ.t, Code.atom_click) => {
  let entry_id = Ctx.get_id(entry);
  let (rendered, picked) =
    switch (model.pick) {
    | Pick(e, atom, stored)
        when Id.equal(e, entry_id) && Typ.fast_equal(stored, shown) => (
        stored,
        Some(atom),
      )
    | _ => (Exp.replace_all_ids_typ(shown), None)
    };
  (
    rendered,
    {
      on_atom: atom => inject(PickSource(entry_id, atom, rendered)),
      picked,
    },
  );
};

let expanded_view =
    (
      ~globals: Globals.t,
      ~model: Model.t,
      ~inject: Update.t => Ui_effect.t(unit),
      ~anchor_info: option(Info.t)=None,
      cursor: Cursor.cursor(Editors.Update.t),
    )
    : Node.t =>
  switch (globals.settings.inspector_expanded, globals.settings.core.statics) {
  | (false, _)
  | (_, false) => div_empty
  | (true, true) =>
    switch (cursor.info) {
    | None => div_empty
    | Some(cursor_ci) =>
      let (ci, slicing) =
        Model.has_active(model)
          ? (
            Option.value(anchor_info, ~default=cursor_ci),
            (model, inject),
          )
          : (cursor_ci, (Model.refresh_for_info(cursor_ci, model), inject));
      /* the status -- the types, and what is wrong -- not the header,
         which the bar still shows */
      bar_toggle := Option.None;
      expansion_ctx := Some(Info.ctx_of(ci));
      expansions_shown := [];
      let status =
        Fun.protect(
          ~finally=() => expansion_ctx := Option.None,
          () =>
            switch (view_of_info(~globals, ~slicing, ci)) {
            | [_term, status] => [status]
            | parts => parts
            },
        );
      let context =
        globals.settings.context_inspector
          ? {
            expansion_ctx := Some(Info.ctx_of(ci));
            [
              div(
                ~attrs=[clss(["ci-expanded-context", "context-inspector"])],
                Fun.protect(
                  ~finally=() => expansion_ctx := Option.None,
                  () =>
                    ContextInspector.ctx_sorts_view(
                      ~globals,
                      ~alias_ctx=?fold_ctx^,
                      ~view_term=view_type(~globals),
                      ~pick=context_pick(~model, ~inject),
                      ci,
                    )
                    |> List.rev,
                ),
              ),
            ];
          }
          : [];
      let height =
        switch (panel_height^) {
        | Some(h) => [
            Attr.create("style", "height: " ++ string_of_int(h) ++ "px"),
          ]
        | None => []
        };
      div(
        ~attrs=[Attr.id("ci-expanded"), clss(["ci-expanded"]), ...height],
        [resize_grip(), ...Option.to_list(panel_secondary^)]
        @ [div(~attrs=[clss(["ci-expanded-body"])], status @ context)],
      );
    }
  };
