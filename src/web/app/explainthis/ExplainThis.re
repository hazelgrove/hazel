open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;
open Haz3lcore;
open Language;
open Poly;

/* If you are adding docs here for new syntax, see PipelineExp.re
 * which documents the simplest way to add a new form. */

let feedback_view = (message, up_active, up_action, down_active, down_action) => {
  div_c(
    "feedback",
    [
      div_c("message", [text(message)]),
      div(
        ~attrs=[
          clss(["option"] @ (up_active ? ["active"] : [])),
          Attr.on_click_js_of_ocaml(up_action),
        ],
        [text("👍")],
      ),
      div(
        ~attrs=[
          clss(["option"] @ (down_active ? ["active"] : [])),
          Attr.on_click_js_of_ocaml(down_action),
        ],
        [text("👎")],
      ),
    ],
  );
};

let explanation_feedback_view =
    (~inject: ExplainThisUpdate.update => 'a, group_id, form_id, model) => {
  let (up_active, down_active) =
    switch (
      ExplainThisModel.get_explanation_feedback(group_id, form_id, model)
    ) {
    | Some(ThumbsUp) => (true, false)
    | Some(ThumbsDown) => (false, true)
    | None => (false, false)
    };
  feedback_view(
    "This explanation is helpful",
    up_active,
    _ => inject(ToggleExplanationFeedback(group_id, form_id, ThumbsUp)),
    down_active,
    _ => inject(ToggleExplanationFeedback(group_id, form_id, ThumbsDown)),
  );
};

let example_feedback_view =
    (
      ~inject: ExplainThisUpdate.update => 'a,
      group_id,
      form_id,
      example_id,
      model,
    ) => {
  let (up_active, down_active) =
    switch (
      ExplainThisModel.get_example_feedback(
        group_id,
        form_id,
        example_id,
        model,
      )
    ) {
    | Some(ThumbsUp) => (true, false)
    | Some(ThumbsDown) => (false, true)
    | None => (false, false)
    };
  feedback_view(
    "This example is helpful",
    up_active,
    _ =>
      inject(ToggleExampleFeedback(group_id, form_id, example_id, ThumbsUp)),
    down_active,
    _ =>
      inject(
        ToggleExampleFeedback(group_id, form_id, example_id, ThumbsDown),
      ),
  );
};

let code_node = (attrs, text) =>
  switch (attrs) {
  | [("class", name)] when String.equal(name, Example.multiline_class) =>
    Node.span(
      ~attrs=[
        clss(["code"]),
        Attr.style(Css_gen.create(~field="white-space", ~value="pre-wrap")),
      ],
      [Node.text(Util.StringUtil.decompress(text))],
    )
  /* Ordinary inline code is already literal. */
  | _ => Node.span(~attrs=[clss(["code"])], [Node.text(text)])
  };

let link_attrs = (~globals: Globals.t, id: Id.t): list(Attr.t) => {
  open Js_of_ocaml;
  let highlight = action =>
    globals.inject_global(Set(ExplainThis(SetHighlight(action))));
  /* A jump may remove the link before mouseleave or blur can fire.
     Clear both inputs, preserving the user's All setting. */
  let jump = _ =>
    Effect.Many([highlight(Clear), globals.inject_global(JumpToTile(id))]);
  [
    Attr.create("role", "link"),
    Attr.tabindex(0),
    Attr.on_mouseenter_js_of_ocaml(_ => highlight(Enter(Pointer, id))),
    Attr.on_mouseleave_js_of_ocaml(_ => highlight(Leave(Pointer))),
    Attr.on_focus_js_of_ocaml(_ => highlight(Enter(Focus, id))),
    Attr.on_blur_js_of_ocaml(_ => highlight(Leave(Focus))),
    Attr.on_click_js_of_ocaml(jump),
    Attr.on_keydown_js_of_ocaml(evt =>
      switch (Util.Key.mk(KeyDown, evt).key) {
      | D("Enter") =>
        Dom.preventDefault(evt);
        Effect.Many([Effect.Stop_propagation, jump(evt)]);
      /* Other keys, including Tab, retain their browser behavior. */
      | D(_)
      | U(_) => Effect.Ignore
      }
    ),
  ];
};

let highlight =
    (
      ~globals: Globals.t,
      ~inject as _: ExplainThisUpdate.update => 'a,
      msg: list(Node.t),
      id: Id.t,
      mapping: ColorSteps.t,
    )
    : (Node.t, ColorSteps.t) => {
  let (c, mapping) = ColorSteps.get_color(id, mapping);
  let attrs = [
    clss(["highlight-" ++ c, "clickable"]),
    ...link_attrs(~globals, id),
  ];
  (Node.span(~attrs, msg), mapping);
};

let memo_parse =
  Core.Memo.general(
    ~hashable=Core.Hashtbl.Hashable.poly, ~cache_size_bound=1000, code =>
    Parser.to_zipper(~root=Exp, String.strip(code))
  );

/*
 Markdown like thing:
 highlighty thing : [thing to highlight](id)
 bulleted list: - list item
                - list item
 code: `code`
 italics: *word*
 fenced code: ```hazel ... ``` (also hazelnoeval, hazelnostatics)
 */
let translate =
    (~globals, ~inject, ~initial, omd: Omd.doc)
    : (list(Node.t), ColorSteps.t) => {
  let rec translate_inline =
          (inline: Omd.inline(_), msg, mapping: ColorSteps.t, ~inject)
          : (list(Node.t), ColorSteps.t) => {
    switch (inline) {
    | Omd.Concat(_, items) =>
      let (nodes, mapping) =
        List.fold_left(
          ~f=
            ((msg, mapping), item) => {
              let (translated_item, mapping) =
                translate_inline(item, [], mapping, ~inject);
              (List.concat([msg, translated_item]), mapping);
            },
          ~init=([], mapping),
          items,
        );
      (List.append(msg, nodes), mapping);
    | Omd.Text(_, d) => (List.append(msg, [Node.text(d)]), mapping)
    | Omd.Code(attrs, d) => (
        List.append(msg, [code_node(attrs, d)]),
        mapping,
      )
    | Omd.Link(_, { label, destination, _ }) =>
      let (d, mapping) = translate_inline(label, [], mapping, ~inject);
      let id = Option.value(Id.of_string(destination), ~default=Id.invalid);
      let (inner_msg, mapping) =
        highlight(~globals, ~inject, d, id, mapping);
      (List.append(msg, [inner_msg]), mapping);
    | Omd.Emph(_, d) =>
      let (d, mapping) = translate_inline(d, [], mapping, ~inject);
      (
        List.append(
          msg,
          [
            Node.span(
              ~attrs=[
                Attr.style(
                  Css_gen.create(~field="font-style", ~value="italic"),
                ),
              ],
              d,
            ),
          ],
        ),
        mapping,
      );
    | Omd.Strong(_, d) =>
      let (d, mapping) = translate_inline(d, [], mapping, ~inject);
      (List.append(msg, [Node.strong(d)]), mapping);
    | Omd.Soft_break(_) => (List.append(msg, [Node.br()]), mapping)
    | _ => (msg, mapping)
    };
  };

  let rec translate_block =
          (doc: Omd.doc, mapping: ColorSteps.t)
          : (list(Node.t), ColorSteps.t) => {
    List.fold_left(
      ~f=
        ((msg, mapping), elem) => {
          switch (elem) {
          | Omd.Paragraph(_, d) =>
            /* Each markdown paragraph renders as its own <p> so that blank
               lines in the source produce visible paragraph breaks.
               (Soft line breaks inside a paragraph are already handled by
               [translate_inline] as <br>.) */
            let (p_nodes, mapping) =
              translate_inline(d, [], mapping, ~inject);
            (List.append(msg, [Node.p(p_nodes)]), mapping);
          | Omd.Heading(_, level, d) =>
            let (inline_nodes, mapping) =
              translate_inline(d, [], mapping, ~inject);
            let heading_node =
              switch (level) {
              | 1 => Node.h1(inline_nodes)
              | 2 => Node.h2(inline_nodes)
              | 3 => Node.h3(inline_nodes)
              | 4 => Node.h4(inline_nodes)
              | 5 => Node.h5(inline_nodes)
              | _ => Node.h6(inline_nodes)
              };
            (List.append(msg, [heading_node]), mapping);
          | Omd.Thematic_break(_) => (
              List.append(msg, [Node.hr()]),
              mapping,
            )
          | Omd.Code_block(_, lang, code) =>
            let core = globals.settings.core;
            let plain = () => Node.pre([Node.code([Node.text(code)])]);
            let hazel_settings =
              switch (String.strip(lang)) {
              | "hazel" => Some(core)
              | "hazelnoeval" =>
                Some({
                  ...core,
                  dynamics: false,
                })
              | "hazelnostatics" =>
                Some({
                  ...core,
                  statics: false,
                })
              | _ => None
              };
            let code_node =
              switch (hazel_settings) {
              | None => plain()
              | Some(settings) =>
                switch (memo_parse(code)) {
                | None => plain()
                | Some(zipper) =>
                  let globals = {
                    ...globals,
                    settings: {
                      ...globals.settings,
                      core: settings,
                    },
                  };
                  CellEditor.View.view(
                    ~globals,
                    ~signal=_ => Ui_effect.Ignore,
                    ~inject=_ => Ui_effect.Ignore,
                    ~selected=None,
                    ~caption=None,
                    ~locked=true,
                    ~lines=false,
                    zipper
                    |> Editor.Model.mk(~root=Exp)
                    |> CellEditor.Model.mk
                    |> CellEditor.Update.calculate(
                         ~settings,
                         ~is_edited=true,
                         ~stitch=Fn.id,
                         ~queue_worker=None,
                       ),
                  );
                }
              };
            (List.append(msg, [code_node]), mapping);
          | Omd.List(_, list_type, list_spacing, items) =>
            let translate_item = (d, mapping) =>
              switch (list_spacing, d) {
              | (Omd.Tight, [Omd.Paragraph(_, inline)]) =>
                translate_inline(inline, [], mapping, ~inject)
              | _ => translate_block(d, mapping)
              };
            let (bullets, mapping) =
              List.fold_left(
                ~f=
                  ((nodes, mapping), d) => {
                    let (n, mapping) = translate_item(d, mapping);
                    (List.append(nodes, [Node.li(n)]), mapping);
                  },
                ~init=([], mapping),
                items,
              );
            let list_node =
              switch (list_type) {
              | Omd.Ordered(_, _) => Node.ol(bullets)
              | Omd.Bullet(_) => Node.ul(bullets)
              };
            (List.append(msg, [list_node]), mapping);
          | _ => (msg, mapping)
          }
        },
      ~init=([], mapping),
      doc,
    );
  };

  translate_block(omd, initial);
};

let mk_translation_doc = (~globals, ~inject, omd) =>
  translate(~globals, ~inject, ~initial=ColorSteps.empty, omd);

let mk_translation =
    (~globals, ~inject, text: string): (list(Node.t), ColorSteps.t) =>
  mk_translation_doc(~globals, ~inject, Omd.of_string(text));

let mk_explanation =
    (
      ~globals,
      ~inject,
      group_id,
      form_id,
      text: string,
      model: ExplainThisModel.t,
    )
    : (Node.t, ColorSteps.t) => {
  let (msg, color_map) = mk_translation(~globals, ~inject, text);
  let feedback =
    globals.settings.explainThis.show_feedback
      ? [explanation_feedback_view(~inject, group_id, form_id, model)] : [];
  (div([div_c("explanation-contents", msg)] @ feedback), color_map);
};

/* Shared by the specificity menu and the expand arrow: both sit just
   below the pattern. */
let below_pattern_pos = (font_metrics: FontMetrics.t): string =>
  sprintf("position: absolute; top: %fpx;", font_metrics.row_height);

/* The expand arrow is a CSS triangle whose base is one character cell
   wide, so it never extends past a single-character pattern like `x`. */
let expand_arrow_style = (font_metrics: FontMetrics.t): string => {
  let half = font_metrics.col_width /. 2.;
  sprintf(
    "%s border-style: solid solid none; border-left-width: %fpx; border-right-width: %fpx; border-top-width: %fpx;",
    below_pattern_pos(font_metrics),
    half,
    half,
    half,
  );
};

let expander_deco =
    (
      ~globals as { live: { font_metrics, _ }, _ } as globals: Globals.t,
      ~docs: ExplainThisModel.t,
      ~inject,
      ~options: list((ExplainThisForm.form_id, Segment.t)),
      ~group: ExplainThisForm.group,
      ~doc: ExplainThisForm.form,
      editor: Editor.Model.t,
    ) => {
  switch (doc.expandable_id, List.length(options)) {
  | (None, _)
  | (_, 0 | 1) => div([])
  | (Some((id, _)), _) =>
    let origin =
      switch (
        TermData.extreme_measures(
          id,
          editor.syntax.term_data,
          editor.syntax.measured,
        )
      ) {
      | Some((origin, _)) => origin
      | None => {
          row: 0,
          col: 0,
        }
      };
    let specificity_pos = below_pattern_pos(font_metrics);

    let specificity_style =
      Attr.create(
        "style",
        specificity_pos
        ++ (docs.specificity_open ? "transform: scaleY(1);" : ""),
      );

    let specificity_menu =
      Node.div(
        ~attrs=[
          clss(["specificity-options-menu", "expandable"]),
          specificity_style,
        ],
        List.map(
          ~f=
            ((id: ExplainThisForm.form_id, segment: Segment.t)): Node.t => {
              let code_view = CodeViewable.view_segment(~globals, segment);
              let classes = id == doc.id ? ["selected"] : [];
              let update_group_selection = _ =>
                inject(ExplainThisUpdate.UpdateGroupSelection(group.id, id));
              Node.div(
                ~attrs=[
                  clss(classes),
                  Attr.on_click_js_of_ocaml(update_group_selection),
                ],
                [code_view],
              );
            },
          options,
        ),
      );

    let expand_arrow =
      Node.div(
        ~attrs=[
          clss(["arrow"]),
          Attr.create("style", expand_arrow_style(font_metrics)),
        ],
        [],
      );

    let expandable_deco =
      div_c(
        "color-highlights",
        Highlight.color(
          ~syntax=editor.syntax,
          ~font_metrics,
          ["expandable"],
          id,
        ),
      );

    let expander =
      div(
        ~attrs=[
          clss(["expandable-target"]),
          DecUtil.abs_position(~font_metrics, origin),
        ],
        [specificity_menu] @ (docs.specificity_open ? [] : [expand_arrow]),
      );

    Node.div(
      ~attrs=[
        clss(["expandable-target"]),
        Attr.on_click_js_of_ocaml(_ =>
          inject(ExplainThisUpdate.SpecificityOpen(!docs.specificity_open))
        ),
      ],
      [expandable_deco, expander],
    );
  };
};

/* Allocate link colors in reading order, continuing the explanation's map.
   The sidebar and the editor both use this pass. */
let translate_examples = (~globals, ~inject, initial, examples) =>
  List.fold_map(
    examples,
    ~init=initial,
    ~f=(colors, ex: ExplainThisForm.example) => {
      let (nodes, colors) =
        translate(
          ~globals,
          ~inject,
          ~initial=colors,
          Omd.of_string(ex.message),
        );
      (colors, (ex, nodes));
    },
  );

let example_view =
    (
      ~globals: Globals.t,
      ~inject,
      ~group_id,
      ~form_id,
      ~examples,
      ~model: ExplainThisModel.t,
    ) => {
  List.is_empty(examples)
    ? []
    : [
      div(
        ~attrs=[Attr.id("examples")],
        List.map(
          ~f=
            (({ term, sub_id, _ }: ExplainThisForm.example, nodes)) => {
              let feedback =
                globals.settings.explainThis.show_feedback
                  ? [
                    example_feedback_view(
                      ~inject,
                      group_id,
                      form_id,
                      sub_id,
                      model,
                    ),
                  ]
                  : [];
              div_c(
                "example",
                [
                  CellEditor.View.view(
                    ~globals,
                    ~signal=_ => Ui_effect.Ignore,
                    ~inject=_ => Ui_effect.Ignore,
                    ~selected=None,
                    ~caption=None,
                    ~locked=true,
                    ~lines=false,
                    {
                      Lazy.force(term)
                      |> Zipper.unzip
                      |> Editor.Model.mk(~root=Exp)
                      |> CellEditor.Model.mk
                      |> CellEditor.Update.calculate(
                           ~settings=globals.settings.core,
                           ~is_edited=true,
                           ~stitch=Fn.id,
                           ~queue_worker=None,
                         );
                    },
                  ),
                  div_c(
                    "explanation",
                    [div_c("explanation-contents", nodes), ...feedback],
                  ),
                ],
              );
            },
          examples,
        ),
      ),
    ];
};

/* Statics recognizes the whole written header, including type parameters
   between value arguments. Both sidebar views show its value slots in order. */
let definition_header = (written: Pat.t) =>
  switch (SugaredLet.detect(written)) {
  | Some((head, parameters, _)) =>
    let x_id = Pat.rep_id(head);
    switch (List.map(SugaredLet.value_params(parameters), ~f=Pat.rep_id)) {
    | [] => `Types(x_id)
    | [arg_id] => `Function((x_id, arg_id))
    | args => `Curried((x_id, args))
    };
  | None =>
    switch (Pat.unannotated(written).term) {
    | Ap(x, arg) when Option.is_some(Pat.ctr_name(x)) =>
      `Constructor((Pat.rep_id(x), Pat.rep_id(arg)))
    /* Both callers pass only Ap or TypeParams headers. Once function
       sugar is ruled out, only a constructor application can bind here. */
    | _ => `Invalid
    }
  };

/* Pat.strip_wrappers looks through projectors. The sidebar stops at
   what is visible, including a fold in an annotated binding. */
let rec visible_pattern = (~binding, pat: Pat.t) =>
  switch (pat.term) {
  | Parens(inner) => visible_pattern(~binding, inner)
  | Asc(inner, _) when binding => visible_pattern(~binding, inner)
  | _ => pat
  };

/* Representative id of the nth element of a tuple/list child sequence. */
let nth_rep_id = (elements, n) =>
  IdTagged.rep_id(List.nth_exn(elements, n));

/* The variables a binder binds, as names and ids (`?` for a hole). */
let binder_names = (tpat: TPat.t): list((string, Id.t)) =>
  TPat.binders_of(tpat)
  |> List.map(~f=(b: TPat.t) =>
       (
         TPat.tyvar_of_utpat(b)
         |> Option.map(~f=TyVar.written)
         |> Option.value(~default="?"),
         IdTagged.rep_id(b),
       )
     );

/* The doc decision for one term: which group the cursor dispatched to, which of
   its forms is selected, that form's filled explanation, and the
   syntactic-form-piece -> user-term-id pairs used to highlight.

   Deciding and rendering are separate because there are three consumers and
   only one of them wants Vdom: the sidebar renders it, the code editor harvests
   a color map from it, and the characterization test reads it directly. */
type doc = {
  group: ExplainThisForm.group,
  /* The selected form. `group.forms` is every form the group offers, ordered
     most-specific-first, so a test can sweep specificity levels instead of only
     ever seeing the most specific. */
  form: ExplainThisForm.form,
  options: list((ExplainThisForm.form_id, Segment.t)),
  explanation: string,
  colorings: list((Id.t, Id.t)),
  /* DeferredAp alone hand-builds its color map instead of deriving it from the
     explanation's links; every other branch leaves this None. The captions continue
     from this map when present. */
  color_map: option(ColorSteps.t),
};

type decision =
  | NoDoc
  /* Prose with no syntactic form behind it, shown verbatim. */
  | Prose(string)
  /* Prose run through the markdown translator, so code spans and lists render.
     Distinct from `Prose`, whose ~30 one-off messages are shown verbatim;
     routing those through markdown would change what they display. */
  | Markdown(string)
  /* Derivation terms document themselves: DrvDoc supplies both the abstract
     syntax to show and the markdown describing it. */
  | DrvSyntax(Segment.t, string)
  /* A projector that covers its code, and the markdown describing it. It has
     no links, as the code is not on screen to be colored. */
  | Projected(ProjectorKind.t, string)
  | Doc(doc);

/* The deduction sidebar picks a message rather than a form; its one group is a
   stub whose explanation is always overridden. */
type decision_deduction = {
  group: ExplainThisForm.group,
  form: ExplainThisForm.form_id,
  explanation: string,
};

type info_deduction = option(DrvGrading.VerifiedTree.info);

/* The student's term can itself contain backticks. Quote it as one
   Markdown code span so it cannot create emphasis or links. */
let deduction_term = term => {
  let shown = ErrorPrint.Print.term(Drv(term));
  let ticks = String.count(shown, ~f=Char.equal('`'));
  let fence = String.make(ticks + 1, '`');
  fence ++ " " ++ shown ++ " " ++ fence;
};

let decide_deduction =
    (
      ~globals: Globals.t,
      ~docs: ExplainThisModel.t,
      info_deduction: info_deduction,
    )
    : decision_deduction => {
  let group = DrvExplainThis.premise_mismatch;
  /* group_id and form_id are one type, and this path's group is a one-form
     stub, so the group's own id is the right stand-in if there is no form. */
  let form =
    switch (fst(ExplainThisModel.get_form_and_options(group, docs))) {
    | Some(form) => form.id
    | None => group.id
    };
  let explanation =
    switch (info_deduction) {
    | None => "Deduction Not Available"
    | Some({ res: Correct, _ }) => "✅ Correct"
    | Some({ res: Pending(p), _ }) => DrvGrading.ExternalError.show(p)
    | Some({ res: PartialCorrect(specced), _ }) =>
      if (globals.settings.explainThis.highlight == All) {
        sprintf(
          "❓ Correct until stop at a hole %s",
          RuleVerify.show_linked(specced),
        );
      } else {
        "❓ Correct until stop at a hole";
      }
    | Some({ res: Incorrect(failure), rule }) =>
      let selected =
        switch (rule) {
        | Some({ rule, _ }) => "`" ++ Rule.show(rule) ++ "`"
        | None => "This rule"
        };

      (
        switch (failure) {
        | Mismatch(expected, actual) =>
          Printf.sprintf(
            "%s requires %d %s, but found %d. Check the rule or the premises.",
            selected,
            expected,
            expected == 1 ? "premise" : "premises",
            actual,
          )
        | FailMatch((spec, actual) as specced) =>
          Printf.sprintf(
            "%s requires %s here. You wrote %s at this %s. Check the rule or the conclusion and premises.",
            selected,
            deduction_term(spec),
            deduction_term(actual),
            RuleVerify.show_linked(specced),
          )
        | NotEqual(specced1, specced2) =>
          Printf.sprintf(
            "Matched terms %s and %s that should be equal were different",
            RuleVerify.show_linked(specced1),
            RuleVerify.show_linked(specced2),
          )
        | FailUnbox(specced, cls) =>
          Printf.sprintf(
            "Could not extract a %s from %s",
            cls |> Drv.Any.show_cls,
            RuleVerify.show_linked(specced),
          )
        | FailTest(map, test) =>
          Printf.sprintf(
            "Matched terms failed the test (hidden premise): %s",
            test
            |> ExpToSegment.drv_formula_to_segment(_, DrvSort.Jdmt)
            |> List.map(
                 ~f=
                   Base.map_piece(~f_piece=(cont, piece) => {
                     switch (piece) {
                     | Tile({ children: [], _ } as t)
                         when
                           switch (Tile.mold(t).nibs) {
                           | ({ shape: Convex, _ }, { shape: Convex, _ }) =>
                             true
                           | ({ shape: Concave(_), _ }, _)
                           | (_, { shape: Concave(_), _ }) => false
                           } =>
                       let label = Tile.label(t) |> List.hd_exn;
                       let (_, syntax) = Map.find_exn(map, label);
                       /* display-only markdown-link label swap; only
                        * to_string reads this tile downstream */
                       Tile({
                         ...t,
                         form:
                           Form.Tok(
                             Printf.sprintf(
                               "[*%s*](%s)",
                               label,
                               syntax |> Drv.Any.rep_id |> Id.to_string,
                             ),
                           ),
                       });
                     | Tile(_)
                     | Grout(_)
                     | Secondary(_)
                     | Projector(_) => cont(piece)
                     }
                   }),
               )
            |> Segment.to_string(
                 ~projector_to_segment=Triggers.projector_to_invoke,
                 ~refractor_seg_to_seg=Triggers.refractor_seg_to_seg,
               ),
          )
        }
      )
      |> sprintf("❌ %s");
    };
  {
    group,
    form,
    explanation,
  };
};

let view_deduction =
    (
      ~globals: Globals.t,
      ~inject,
      ~docs: ExplainThisModel.t,
      ~info: info_deduction,
      d: decision_deduction,
    )
    : (list(Node.t), (list(Node.t), ColorSteps.t), list(Node.t)) => {
  let (explanation_title, (explanation, color_map)) =
    if (CoreSettings.evaluating(globals.settings.core)) {
      (
        DrvExplainThis.mk_explanation_title(),
        mk_explanation(
          ~globals,
          ~inject,
          d.group.id,
          d.form,
          d.explanation,
          docs,
        ),
      );
    } else {
      (none, (none, ColorSteps.empty));
    };
  let rule_example_view =
    DrvExplainThis.rule_example_view(~info, ~color_map, ~globals);
  ([rule_example_view], ([explanation_title, explanation], color_map), []);
};

let color_map_deduction = (~globals: Globals.t, d: decision_deduction) =>
  snd(mk_translation(~globals, ~inject=_ => (), d.explanation));

/* Both color-map entry points ask the same question of a different doc source:
   run it for its color map, then narrow to one id if the highlight setting says
   so. `harvest` is passed as a thunk so nothing is computed when highlighting is
   off or the sidebar is not visible. */
let narrow_color_map =
    (
      ~globals: Globals.t,
      ~mode: EditorMode.t,
      ~tutorial_reference_available: bool,
      harvest: unit => ColorSteps.colorMap,
    )
    : option(ColorSteps.colorMap) => {
  let sidebar_visible =
    Settings.Model.panel_visible(
      ~tutorial_reference_available,
      globals.settings,
      SidebarModel.Settings.current(~mode, globals.settings.sidebar),
    );
  if (!sidebar_visible) {
    None;
  } else {
    switch (globals.settings.explainThis.highlight) {
    | All => Some(harvest())
    | One(_, id, _) =>
      Some(
        Id.Map.find(harvest(), id)
        |> Option.value_map(~default=Id.Map.empty, ~f=Id.Map.singleton(id)),
      )
    | NoHighlight => None
    };
  };
};

/* Keys on the current mode's sidebar visibility via `narrow_color_map`, as
   `get_color_map` does, so hiding the sidebar stops highlighting for derivation
   terms and ordinary ones alike. Not `explainThis.show`: nothing toggles it and it defaults
   to true, so keying on it would leave derivation highlighting on. */
let get_color_map_deduction =
    (
      ~globals: Globals.t,
      ~mode: EditorMode.t,
      ~tutorial_reference_available: bool,
      ~explainThisModel: ExplainThisModel.t,
      info_deduction: info_deduction,
    ) =>
  narrow_color_map(~globals, ~mode, ~tutorial_reference_available, () =>
    fst(
      color_map_deduction(
        ~globals,
        decide_deduction(~globals, ~docs=explainThisModel, info_deduction),
      ),
    )
  );

/* The labeled entry whose `=` the cursor is on */
let entry_at_eq =
    (~indicated: option(Id.t), entries: list(TupleEntry.t('v)))
    : option((Label.t, 'v)) =>
  List.find_map(
    ~f=
      (entry: TupleEntry.t('v)) =>
        switch (entry, indicated) {
        | (Labeled(eq, l, v), Some(id))
            when List.exists(~f=Id.equal(id), eq.ids) =>
          Some((l, v))
        | (Labeled(_) | Unlabeled(_), _) => None
        },
    entries,
  );

/* The labeled entry whose `=` tile is indicated. The `=` belongs to its
   tuple, so the tuple's info is what the cursor finds; a singleton's `=` is
   the tuple's only tile. */
let indicated_labeled_entry =
    (~indicated: option(Id.t), entries: list(TupleEntry.t('v)))
    : option((Label.t, 'v)) =>
  switch (entries) {
  | [Labeled(_, l, v)] => Some((l, v))
  | []
  | [Unlabeled(_)]
  | [_, _, ..._] => entry_at_eq(~indicated, entries)
  };

let projected = (kind: ProjectorKind.t, code: option(Any.t)): decision =>
  Projected(kind, ProjectorDoc.explanation(~code, kind));

let decide_code =
    (
      ~docs: ExplainThisModel.t,
      ~indicated: option(Id.t),
      info: option(Statics.Info.t),
    )
    : decision => {
  let get_specificity_level = group_id =>
    Option.map(
      ~f=(form: ExplainThisForm.form) => form.id,
      fst(ExplainThisModel.get_form_and_options(group_id, docs)),
    );
  let get_message =
      (
        ~colorings=[],
        ~explanation: option(string)=?,
        group: ExplainThisForm.group,
      )
      : decision => {
    let (selected, options) =
      ExplainThisModel.get_form_and_options(group, docs);
    switch (selected) {
    /* Unreachable: no group constructor produces a group with no forms. */
    | None => NoDoc
    | Some(doc) =>
      /* Each form's explanation is already filled in by its data module, where
         the format literal and its arguments sit together. `~explanation`
         overrides it for the few callers that describe a different term. */
      let explanation_msg =
        Option.value(explanation, ~default=doc.explanation);
      /* A form carries its own colorings; `~colorings` overrides them for the
         least specific form of a group, which is shared across a family of
         groups and so is not built for this particular call site. */
      let colorings = List.is_empty(colorings) ? doc.colorings : colorings;
      Doc({
        group,
        form: doc,
        options,
        explanation: explanation_msg,
        colorings,
        color_map: None,
      });
    };
  };

  /* Use this when adding new entries */
  let message_single = (e: ExplainThisForm.Simple.t) =>
    get_message(ExplainThisForm.Simple.to_group(e));

  /* Every form but the least specific one is built for this exact term, so it
     supplies its own colorings and explanation. The least specific form is
     shared across a whole family of groups — one `function_exp` backs all 19
     FunctionExp groups — so it is built with ids that suit the family rather
     than this call site, and `fallback` re-describes it. */
  let leveled = (~fallback, group: ExplainThisForm.group) => {
    let selected = get_specificity_level(group);
    switch (List.rev(group.forms)) {
    | [least, _, ..._] when selected == Some(least.id) => fallback(group)
    | _ => get_message(group)
    };
  };

  switch (info) {
  | Some(InfoMod({ cls, _ })) =>
    switch (cls) {
    | Mod(ModLet) => message_single(ModLetDecl.single)
    | Mod(ModType) => message_single(ModTypeDecl.single)
    | Mod(ModuleMod) => message_single(ModuleKeywordDecl.single)
    | Mod(ModExp) =>
      Prose(
        "An expression in a module runs in order with its definitions. It defines no member.",
      )
    | Mod(MultiHole) =>
      Prose(HoleTemplate.multi_hole_explanation("module item"))
    | Mod(Invalid | EmptyHole | ModVal)
    | Drv(_)
    | Exp(_)
    | Pat(_)
    | Typ(_)
    | TPat(_)
    | Rul(_)
    | Secondary(_)
    | Sig(_)
    | Hyp(_)
    | MPat(_)
    | Label(_) => Prose("Module item")
    }
  | Some(InfoSig({ cls, _ })) =>
    switch (cls) {
    | Sig(SigLet) => message_single(SigLetDecl.single)
    | Sig(SigTypeAbstract) => message_single(SigTypeAbstractDecl.single)
    | Sig(SigType) => message_single(SigTypeDecl.single)
    | Sig(SigModule) => message_single(SigModuleDecl.single)
    | Sig(MultiHole) =>
      Prose(HoleTemplate.multi_hole_explanation("signature item"))
    | Sig(Invalid | EmptyHole)
    /* Not classes of a signature item. */
    | Drv(_)
    | Exp(_)
    | Pat(_)
    | Typ(_)
    | TPat(_)
    | Rul(_)
    | Secondary(_)
    | Mod(_)
    | Hyp(_)
    | MPat(_)
    | Label(_) => Prose("Signature item")
    }
  /* During recovery a definition can sit in a hole, without the enclosing
     module that normally checks its name as a value pattern. */
  | Some(
      InfoMPat({
        in_signature: true,
        user_term:
          { term: Arguments(_) | TypeParams(_) | Var(_) | Asc(_), _ },
        _,
      }),
    ) =>
    message_single(SigModuleDecl.single)
  | Some(InfoMPat({ user_term: { term: MultiHole(_), _ }, _ })) =>
    Prose(HoleTemplate.multi_hole_explanation("module name"))
  | Some(InfoMPat(_)) => Prose("Module name")
  | Some(InfoHyp({ user_term: { term: MultiHole(_), _ }, _ })) =>
    Prose(HoleTemplate.multi_hole_explanation("theorem name"))
  | Some(InfoHyp(_)) => Prose("Theorem name")
  | Some(InfoLabel({ user_term, cls, _ })) =>
    switch (user_term.term, cls) {
    | (Label(name), Exp(ModuleMember)) =>
      get_message(LabelTerm.module_member(name, ~what="member"))
    | (Label(name), Typ(ModuleMember)) =>
      get_message(
        LabelTerm.module_member(
          name,
          ~what=TypExpectation.module_member_to_string(TypeMember),
        ),
      )
    | (Label(name), Typ(ModuleRef)) =>
      get_message(
        LabelTerm.module_member(
          name,
          ~what=TypExpectation.module_member_to_string(SubModule),
        ),
      )
    | (Label(name), _) => get_message(LabelTerm.labels(name))
    | (MultiHole(_), _) =>
      Prose(HoleTemplate.multi_hole_explanation("label"))
    | (Invalid(_) | EmptyHole | ExplicitNonlabel, _) => Prose(Cls.show(cls))
    }
  | Some(InfoExp({ user_term: term, cls, ctx, syn_ty, _ })) =>
    let lit = Example.literal_text(~ctx);
    let rec get_message_exp = (exp: Exp.t): decision =>
      switch (exp.term) {
      | DrvQuote(_) =>
        Markdown(
          "A derivation-mode quotation embeds a derivation-mode term into a regular expression. There are 5 forms of quotation:\n1) `of_jdmt`\n2) `of_ctx`\n3) `of_prop`\n4) `of_alfa_exp`\n5) `of_alfa_typ`",
        )
      | Invalid(_) => Prose("Not a valid expression")
      | DynamicErrorHole(_)
      | Closure(_) => Prose("Internal expression")
      | Asc(e, t) =>
        let exp_id = IdTagged.rep_id(e);
        let typ_id = IdTagged.rep_id(Grammar.written(t));
        get_message(AscExp.ascriptions(~exp_id, ~typ_id));
      | Use(t, e) =>
        message_single(
          UseExp.single(~typ_id=Typ.rep_id(t), ~body_id=Exp.rep_id(e)),
        )
      | LivelitName(n) => get_message(TerminalExp.livelit_name_exps(n))
      | EmptyHole => get_message(HoleExp.empty_hole_exps)
      | MultiHole(_children) => get_message(HoleExp.multi_hole_exps)
      | TyAlias(ty_pat, ty_def, _body) =>
        let def_id = IdTagged.rep_id(Grammar.written(ty_def));
        switch (TPat.unwrap_parens(ty_pat).term) {
        | Nonrec(_) =>
          Prose(
            "This type definition sees only the names in scope before it.",
          )
        | Param(head, params) =>
          get_message(
            TyAliasExp.param_tyalias_exps(
              ~head_id=IdTagged.rep_id(head),
              ~param_ids=List.map(~f=IdTagged.rep_id, params),
              ~def_id,
            ),
          )
        | Var(_)
        | Tuple(_)
        | Parens(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) =>
          let tpat_id = IdTagged.rep_id(ty_pat);
          get_message(TyAliasExp.tyalias_exps(~tpat_id, ~def_id));
        };
      | Undefined => get_message(UndefinedExp.undefined_exps)
      | Deferral(_) => get_message(TerminalExp.deferral_exps)
      | Atom(Bool(b)) => get_message(TerminalExp.bool_exps(b))
      | Atom(Int(_)) => get_message(TerminalExp.int_exps(lit(Exp(exp))))
      | Atom(SInt(_)) => get_message(TerminalExp.sint_exps(lit(Exp(exp))))
      | Atom(Float(_)) =>
        get_message(TerminalExp.float_exps(lit(Exp(exp))))
      | Atom(String(s)) => get_message(TerminalExp.string_exps(s))
      | Atom(Nat(_)) => get_message(TerminalExp.nat_exps(lit(Exp(exp))))
      | ListLit((terms, _)) =>
        get_message(ListExp.listlits(~n=List.length(terms)))
      | TypFun(tpat, body, _) =>
        get_message(
          TypFunctionExp.typ_funs(
            ~binders=binder_names(tpat),
            ~body_id=IdTagged.rep_id(body),
          ),
        )
      | Fun(pat, body, _, _) =>
        /* The generic fallback form describes the *unbypassed* pattern, while
           the specific forms below describe the pattern with parens and
           annotations stripped. These ids differ for e.g. `fun (x) -> x`. */
        let unbypassed_pat_id = IdTagged.rep_id(pat);
        let basic = group => {
          let body_id = IdTagged.rep_id(body);
          get_message(
            ~colorings=
              FunctionExp.function_exp_coloring_ids(
                ~pat_id=unbypassed_pat_id,
                ~body_id,
              ),
            ~explanation=
              FunctionExp.function_exp_explanation(
                ~pat_id=unbypassed_pat_id,
                ~body_id,
              ),
            group,
          );
        };
        let pat = visible_pattern(~binding=true, pat);
        let pat_id = IdTagged.rep_id(pat);
        let body_id = IdTagged.rep_id(body);
        switch (pat.term) {
        | EmptyHole =>
          leveled(
            ~fallback=basic,
            FunctionExp.functions_empty_hole(~pat_id, ~body_id),
          )
        | MultiHole(_)
        | Invalid(_)
        | LabelLit(_) =>
          leveled(
            ~fallback=basic,
            FunctionExp.functions_multi_hole(~pat_id, ~body_id),
          )
        | Wild =>
          leveled(
            ~fallback=basic,
            FunctionExp.functions_wild(~pat_id, ~body_id),
          )
        | Atom(SInt(_)) =>
          leveled(
            ~fallback=basic,
            FunctionExp.functions_sint(~pat_id, ~body_id, ~i=lit(Pat(pat))),
          )
        | Atom(Int(_) | Nat(_)) =>
          leveled(
            ~fallback=basic,
            FunctionExp.functions_int(~pat_id, ~body_id, ~i=lit(Pat(pat))),
          )
        | Atom(Float(_)) =>
          leveled(
            ~fallback=basic,
            FunctionExp.functions_float(
              ~pat_id,
              ~body_id,
              ~f=lit(Pat(pat)),
            ),
          )
        | Atom(Bool(b)) =>
          leveled(
            ~fallback=basic,
            FunctionExp.functions_bool(~pat_id, ~body_id, ~b),
          )
        | Atom(String(s)) =>
          leveled(
            ~fallback=basic,
            FunctionExp.functions_str(~pat_id, ~body_id, ~s),
          )
        | Tuple([]) =>
          leveled(
            ~fallback=basic,
            FunctionExp.functions_triv(~pat_id, ~body_id),
          )
        | ListLit(elements) =>
          List.is_empty(elements)
            ? leveled(
                ~fallback=basic,
                FunctionExp.functions_listnil(~pat_id, ~body_id),
              )
            : leveled(
                ~fallback=basic,
                FunctionExp.functions_listlit(
                  ~pat_id,
                  ~body_id,
                  ~n=List.length(elements),
                ),
              )
        | Cons(hd, tl) =>
          let hd_id = IdTagged.rep_id(hd);
          let tl_id = IdTagged.rep_id(tl);
          leveled(
            ~fallback=basic,
            FunctionExp.functions_cons(~hd_id, ~tl_id, ~pat_id, ~body_id),
          );
        | Var(var) =>
          leveled(
            ~fallback=basic,
            FunctionExp.functions_var(~pat_id, ~body_id, ~name=var),
          )
        | Tuple([Labeled(_, l, p)]) =>
          let group =
            FunctionExp.functions_tuplabel(
              ~label_id=Label.rep_id(l),
              ~label_pat_id=Pat.rep_id(p),
              ~pat_id,
              ~body_id,
            );
          leveled(~fallback=basic, group);
        | Tuple(entries) =>
          let elements = List.map(~f=TupleEntry.value, entries);
          let n = List.length(elements);
          switch (n) {
          | 2 =>
            let pat1_id = nth_rep_id(elements, 0);
            let pat2_id = nth_rep_id(elements, 1);
            let group =
              FunctionExp.functions_tuple2(
                ~pat1_id,
                ~pat2_id,
                ~pat_id,
                ~body_id,
                ~n,
              );
            leveled(~fallback=basic, group);
          | 3 =>
            let pat1_id = nth_rep_id(elements, 0);
            let pat2_id = nth_rep_id(elements, 1);
            let pat3_id = nth_rep_id(elements, 2);
            let group =
              FunctionExp.functions_tuple3(
                ~pat1_id,
                ~pat2_id,
                ~pat3_id,
                ~pat_id,
                ~body_id,
                ~n,
              );
            leveled(~fallback=basic, group);
          | _ =>
            leveled(
              ~fallback=basic,
              FunctionExp.functions_tuple(~pat_id, ~body_id, ~n),
            )
          };
        | Ap(con, arg) =>
          let con_id = IdTagged.rep_id(con);
          let arg_id = IdTagged.rep_id(arg);
          leveled(
            ~fallback=basic,
            FunctionExp.functions_ap(~con_id, ~arg_id, ~pat_id, ~body_id),
          );
        | Qualified(_, { term: Label(v), _ })
        | Constructor(v, _) =>
          leveled(
            ~fallback=basic,
            FunctionExp.functions_ctr(~pat_id, ~body_id, ~name=v),
          )
        /* Use the general form when no specific pattern applies. */
        | Projector(_)
        | Qualified(_)
        | TypeParams(_)
        | Parens(_)
        | Asc(_) => basic(FunctionExp.functions_base(~pat_id, ~body_id))
        };
      | LabelLit(name) => get_message(LabelTerm.labels(name))
      | Dot(left, lab) =>
        Cls.equal(cls, Exp(ModuleProjection))
          ? get_message(
              DotExp.module_dot_exp(
                ~member_id=Label.rep_id(lab),
                ~module_id=Exp.rep_id(left),
              ),
            )
          : get_message(
              DotExp.dot_exp(
                ~lab_id=Label.rep_id(lab),
                ~tup_id=Exp.rep_id(left),
              ),
            )
      | Tuple([]) => get_message(TerminalExp.triv_exps)
      | Tuple(entries) =>
        switch (indicated_labeled_entry(~indicated, entries)) {
        /* the cursor is on this labeled entry's `=` */
        | Some((l, e)) =>
          get_message(
            TupLabelExp.labeled_exps(
              ~label_id=Label.rep_id(l),
              ~exp_id=Exp.rep_id(e),
            ),
          )
        | None =>
          let terms = List.map(~f=TupleEntry.value, entries);
          let n = List.length(terms);
          let basic = group =>
            get_message(
              ~explanation=TupleExp.tuple_exp_explanation(~n),
              group,
            );
          switch (n) {
          | 2 =>
            let exp1_id = nth_rep_id(terms, 0);
            let exp2_id = nth_rep_id(terms, 1);
            leveled(
              ~fallback=basic,
              TupleExp.tuples2(~exp1_id, ~exp2_id, ~n),
            );
          | 3 =>
            let exp1_id = nth_rep_id(terms, 0);
            let exp2_id = nth_rep_id(terms, 1);
            let exp3_id = nth_rep_id(terms, 2);
            leveled(
              ~fallback=basic,
              TupleExp.tuples3(~exp1_id, ~exp2_id, ~exp3_id, ~n),
            );
          | _ => basic(TupleExp.tuples(~n))
          };
        }
      | Var(n)
      | BuiltinFun(n) =>
        switch (Info.builtin_function_type(~ctx, ~syn_ty, exp.term)) {
        | Some(ty) =>
          get_message(
            ~explanation=
              sprintf(
                "`%s` is a built-in function of type `%s`. Hazel provides it without a definition in your program.",
                n,
                Typ.pretty_print(ty),
              ),
            TerminalExp.var_exps(n),
          )
        | None =>
          switch (exp.term) {
          | BuiltinFun(_) => Prose("Unknown built-in function")
          /* The enclosing arm admits only Var and BuiltinFun, leaving
             precisely the source variable here. */
          | _ => get_message(TerminalExp.var_exps(n))
          }
        }
      | Let(written, def, body) =>
        let pat = visible_pattern(~binding=true, written);
        let pat_id = IdTagged.rep_id(pat);
        let def_id = IdTagged.rep_id(def);
        let body_id = IdTagged.rep_id(body);
        /* Every level, including the base form, is built with this let's
           own ids. Select the filled form directly. */
        switch (pat.term) {
        /* TODO The coloring for the syntactic form is sometimes wrong when
           switching between forms and specificity levels... maybe a Safari
           issue... */
        | EmptyHole =>
          get_message(LetExp.lets_emptyhole(~def_id, ~pat_id, ~body_id))
        | MultiHole(_)
        | Invalid(_)
        | LabelLit(_) =>
          get_message(LetExp.lets_multihole(~def_id, ~pat_id, ~body_id))
        | Wild => get_message(LetExp.lets_wild(~def_id, ~pat_id, ~body_id))
        | Atom(Int(_) | Nat(_)) =>
          get_message(
            LetExp.lets_int(~def_id, ~pat_id, ~i=lit(Pat(pat)), ~body_id),
          )
        | Atom(SInt(_)) =>
          get_message(
            LetExp.lets_sint(~def_id, ~pat_id, ~i=lit(Pat(pat)), ~body_id),
          )
        | Atom(Float(_)) =>
          get_message(
            LetExp.lets_float(~def_id, ~pat_id, ~f=lit(Pat(pat)), ~body_id),
          )
        | Atom(Bool(b)) =>
          get_message(LetExp.lets_bool(~def_id, ~pat_id, ~b, ~body_id))
        | Atom(String(s)) =>
          get_message(LetExp.lets_str(~def_id, ~pat_id, ~s, ~body_id))
        | Tuple([]) =>
          get_message(LetExp.lets_triv(~def_id, ~pat_id, ~body_id))
        | ListLit(elements) =>
          List.is_empty(elements)
            ? get_message(LetExp.lets_listnil(~def_id, ~pat_id, ~body_id))
            : get_message(
                LetExp.lets_listlit(
                  ~def_id,
                  ~pat_id,
                  ~n=List.length(elements),
                  ~body_id,
                ),
              )
        | Cons(hd, tl) =>
          let hd_id = IdTagged.rep_id(hd);
          let tl_id = IdTagged.rep_id(tl);
          get_message(
            LetExp.lets_cons(~def_id, ~hd_id, ~tl_id, ~pat_id, ~body_id),
          );
        | Var(var) =>
          get_message(LetExp.lets_var(~def_id, ~pat_id, ~name=var, ~body_id))
        | Tuple(entries) =>
          let elements = List.map(~f=TupleEntry.value, entries);
          let n = List.length(elements);
          switch (n) {
          | 2 =>
            let pat1_id = nth_rep_id(elements, 0);
            let pat2_id = nth_rep_id(elements, 1);
            get_message(
              LetExp.lets_tuple2(
                ~def_id,
                ~pat1_id,
                ~pat2_id,
                ~pat_id,
                ~n,
                ~body_id,
              ),
            );
          | 3 =>
            let pat1_id = nth_rep_id(elements, 0);
            let pat2_id = nth_rep_id(elements, 1);
            let pat3_id = nth_rep_id(elements, 2);
            // TODO Syntactic form can go off page - so can examples - but can scroll, just can't see bottom scroll bar
            get_message(
              LetExp.lets_tuple3(
                ~def_id,
                ~pat1_id,
                ~pat2_id,
                ~pat3_id,
                ~pat_id,
                ~n,
                ~body_id,
              ),
            );
          | _ =>
            let group = LetExp.lets_tuple(~def_id, ~pat_id, ~n, ~body_id);
            get_message(group);
          };
        | Ap(_)
        | TypeParams(_) =>
          get_message(
            switch (definition_header(written)) {
            | `Constructor(x_id, arg_id) =>
              LetExp.lets_conap(~def_id, ~x_id, ~arg_id, ~pat_id, ~body_id)
            | `Function(x_id, arg_id) =>
              LetExp.lets_funap(~def_id, ~x_id, ~arg_id, ~pat_id, ~body_id)
            | `Curried(x_id, arg_ids) =>
              LetExp.lets_curried_funap(
                ~def_id,
                ~x_id,
                ~arg_ids,
                ~pat_id,
                ~body_id,
              )
            | `Types(x_id) =>
              LetExp.lets_type_params(~def_id, ~pat_id, ~x_id, ~body_id)
            | `Invalid => LetExp.lets_multihole(~def_id, ~pat_id, ~body_id)
            },
          )
        | Qualified(_, { term: Label(v), _ })
        | Constructor(v, _) =>
          get_message(LetExp.lets_ctr(~def_id, ~pat_id, ~name=v, ~body_id))
        | Qualified(_) =>
          get_message(LetExp.lets_multihole(~def_id, ~pat_id, ~body_id))
        | Parens(_)
        | Projector(_)
        | Asc(_) => get_message(LetExp.lets_base(~def_id, ~pat_id, ~body_id))
        };
      | Theorem(name, thm, body) =>
        let name_id = IdTagged.rep_id(name);
        let thm_id = IdTagged.rep_id(thm);
        let body_id = IdTagged.rep_id(body);
        get_message(TheoremExp.tests(~name_id, ~thm_id, ~body_id));
      | Forall(pat, typ) =>
        let pat_id = IdTagged.rep_id(pat);
        let body_id = IdTagged.rep_id(typ);
        get_message(ForallExp.forall(~pat_id, ~body_id));
      | FixF(pat, body, _) =>
        message_single(
          FixFExp.single(
            ~pat_id=Pat.rep_id(pat),
            ~body_id=Exp.rep_id(body),
          ),
        )
      | Ap(Reverse, arg, fn) =>
        message_single(
          PipelineExp.single(
            ~arg_id=Exp.rep_id(arg),
            ~fn_id=Exp.rep_id(fn),
          ),
        )
      | TypAp(f, typ) =>
        get_message(
          TypAppExp.typfunaps(
            ~f_id=IdTagged.rep_id(f),
            ~typ_ids=List.map(~f=Typ.rep_id, TypDeferral.slots(typ)),
          ),
        )

      | Ap(Forward, x, arg) =>
        let x_id = IdTagged.rep_id(x);
        let arg_id = IdTagged.rep_id(arg);
        let basic = group => get_message(group);
        switch (Exp.ctr_name(x), x.term) {
        | (Some(v), _) => basic(AppExp.conaps(~name=v, ~x_id, ~arg_id))
        | (None, LivelitName(_)) => basic(AppExp.livelitaps(~x_id, ~arg_id))
        | (None, _) => basic(AppExp.funaps(~x_id, ~arg_id))
        };
      | DeferredAp(x, args) =>
        /* A partial application's arguments are its own entries, so their
           `=` tiles are its own: on one, explain the entry, as a tuple does */
        switch (entry_at_eq(~indicated, args)) {
        | Some((l, e)) =>
          get_message(
            TupLabelExp.labeled_exps(
              ~label_id=Label.rep_id(l),
              ~exp_id=Exp.rep_id(e),
            ),
          )
        | None =>
          let args = List.map(~f=TupleEntry.value, args);
          let x_id = IdTagged.rep_id(x);
          /* Each link jumps to the first argument of its kind. Only
             deferrals are guaranteed to be present. */
          let (deferred, supplied) =
            List.partition_tf(args, ~f=Exp.is_deferral);
          let supplied_id =
            List.hd(supplied) |> Option.map(~f=IdTagged.rep_id);
          let deferred_id = IdTagged.rep_id(List.hd_exn(deferred));
          /* Each nonempty group contributes one link, in prose order.
             Show all also colors the other arguments in the group. */
          let color_map =
            List.fold(
              [[x], supplied, deferred],
              ~init=ColorSteps.empty,
              ~f=(colors, group) =>
              switch (group) {
              | [] => colors
              | [first, ...rest] =>
                let (color, (mapping, next)) =
                  ColorSteps.get_color(IdTagged.rep_id(first), colors);
                let mapping =
                  List.fold(rest, ~init=mapping, ~f=(map, arg) =>
                    Id.Map.set(map, ~key=IdTagged.rep_id(arg), ~data=color)
                  );
                (mapping, next);
              }
            );
          switch (
            get_message(
              AppExp.deferredaps(~x_id, ~supplied_id, ~deferred_id),
            )
          ) {
          | Doc(doc) =>
            Doc({
              ...doc,
              color_map: Some(color_map),
            })
          | other => other
          };
        }
      | If(cond, then_, else_) =>
        let cond_id = IdTagged.rep_id(cond);
        let then_id = IdTagged.rep_id(then_);
        let else_id = IdTagged.rep_id(else_);
        get_message(IfExp.ifs(~cond_id, ~then_id, ~else_id));
      | Seq(left, right) =>
        let exp1_id = IdTagged.rep_id(left);
        let exp2_id = IdTagged.rep_id(right);
        get_message(SeqExp.seqs(~exp1_id, ~exp2_id));
      | Filter(Filter({ act: (Step, One), pat }), body) =>
        message_single(
          FilterExp.filter_pause(
            ~p_id=Exp.rep_id(pat),
            ~body_id=Exp.rep_id(body),
          ),
        )
      | Filter(Filter({ act: (Step, All), pat }), body) =>
        message_single(
          FilterExp.filter_debug(
            ~p_id=Exp.rep_id(pat),
            ~body_id=Exp.rep_id(body),
          ),
        )
      | Filter(Filter({ act: (Eval, All), pat }), body) =>
        message_single(
          FilterExp.filter_eval(
            ~p_id=Exp.rep_id(pat),
            ~body_id=Exp.rep_id(body),
          ),
        )
      | Filter(Filter({ act: (Eval, One), pat }), body) =>
        message_single(
          FilterExp.filter_hide(
            ~p_id=Exp.rep_id(pat),
            ~body_id=Exp.rep_id(body),
          ),
        )
      | Filter(_) => Prose("Internal expression")
      | Test(body) =>
        let body_id = IdTagged.rep_id(body);
        get_message(TestExp.tests(~body_id));
      | Parens(inner) => get_message_exp(inner) // No Special message?
      | HintedTest(body, hint) =>
        let hint_id = IdTagged.rep_id(hint);
        let body_id = IdTagged.rep_id(body);
        get_message(HintedTestExp.tests(~hint_id, ~body_id));
      | Cons(hd, tl, _) =>
        let hd_id = IdTagged.rep_id(hd);
        let tl_id = IdTagged.rep_id(tl);
        get_message(ListExp.listcons(~hd_id, ~tl_id));
      | TupleExtension(x, y) =>
        let x_id = IdTagged.rep_id(x);
        let y_id = IdTagged.rep_id(y);
        get_message(TupleExp.tuple_extensions(~x_id, ~y_id));
      | ListConcat(xs, ys, _) =>
        let xs_id = IdTagged.rep_id(xs);
        let ys_id = IdTagged.rep_id(ys);
        get_message(ListExp.listconcats(~xs_id, ~ys_id));
      | UnOp(op, exp) =>
        switch (op) {
        | Bool(Not) =>
          let exp_id = IdTagged.rep_id(exp);
          get_message(OpExp.bool_un_not(~exp_id));
        | Float(Minus) // TODO[Matt]: finish
        | SInt(Minus)
        | Nat(Minus)
        | Int(Minus) =>
          let exp_id = IdTagged.rep_id(exp);
          get_message(OpExp.int_un_minus(~exp_id));
        }
      | BinOp(op, left, right) =>
        open OpExp;
        let group =
          switch (op) {
          | Nat(Plus)
          | SInt(Plus)
          | Int(Plus) => int_plus
          | Nat(Minus)
          | SInt(Minus)
          | Int(Minus) => int_minus
          | Nat(Times)
          | SInt(Times)
          | Int(Times) => int_times
          | Nat(Power)
          | SInt(Power)
          | Int(Power) => int_power
          | Nat(Divide)
          | SInt(Divide)
          | Int(Divide) => int_divide
          | Nat(LessThan)
          | SInt(LessThan)
          | Int(LessThan) => int_less_than
          | Nat(LessThanOrEqual)
          | SInt(LessThanOrEqual)
          | Int(LessThanOrEqual) => int_less_than_equal
          | Nat(GreaterThan)
          | SInt(GreaterThan)
          | Int(GreaterThan) => int_greater_than
          | Nat(GreaterThanOrEqual)
          | SInt(GreaterThanOrEqual)
          | Int(GreaterThanOrEqual) => int_greater_than_equal
          | Float(Plus) => float_plus
          | Float(Minus) => float_minus
          | Float(Times) => float_times
          | Float(Power) => float_power
          | Float(Divide) => float_divide
          | Float(LessThan) => float_less_than
          | Float(LessThanOrEqual) => float_less_than_equal
          | Float(GreaterThan) => float_greater_than
          | Float(GreaterThanOrEqual) => float_greater_than_equal
          | Float(Equals) => float_equal
          | Float(NotEquals) => float_not_equal
          | Bool(And) => bool_and
          | Bool(Or) => bool_or
          | String(Concat) => string_concat
          | Poly(Equals) => poly_equal
          | Poly(NotEquals) => poly_not_equal
          };
        let left_id = IdTagged.rep_id(left);
        let right_id = IdTagged.rep_id(right);
        get_message(group(~left_id, ~right_id));
      | Match(scrut, _rules) =>
        let scrut_id = IdTagged.rep_id(scrut);
        get_message(CaseExp.case(~scrut_id));
      | Constructor(v, _) =>
        /* A capitalized name statics resolved to a variable (a module
           bound by `module M = …`) is a variable, not a constructor. */
        Cls.equal(cls, Exp(Var))
          ? get_message(TerminalExp.var_exps(v))
          : get_message(TerminalExp.ctr(v))
      | Module(_) => message_single(ModuleExp.single)
      | ModuleExp(_) => message_single(ModuleKeywordExp.single)
      /* Refractors leave the operand visible even when represented by a
         projector term. Triggers.expand_projector now pins empty holes. */
      | Projector({ kind, _ }, e) =>
        ProjectorKind.is_refractor(kind)
          ? get_message_exp(e) : projected(kind, Some(Exp(e)))
      };
    get_message_exp(term);
  | Some(InfoPat({ user_term: term, ctx, _ })) =>
    let lit = Example.literal_text(~ctx);
    let pat = visible_pattern(~binding=false, term);
    switch (pat.term) {
    | EmptyHole => get_message(HolePat.empty_hole)
    | MultiHole(_) => get_message(HolePat.multi_hole)
    | Wild => get_message(TerminalPat.wild)
    | Atom(Int(_) | Nat(_)) =>
      get_message(TerminalPat.intlit(lit(Pat(pat))))
    | Atom(SInt(_)) => get_message(TerminalPat.sintlit(lit(Pat(pat))))
    | Atom(Float(_)) => get_message(TerminalPat.floatlit(lit(Pat(pat))))
    | Atom(Bool(b)) => get_message(TerminalPat.boollit(b))
    | Atom(String(s)) => get_message(TerminalPat.strlit(s))
    | Tuple([]) => get_message(TerminalPat.triv)
    | ListLit(elements) =>
      if (List.is_empty(elements)) {
        get_message(ListPat.listnil);
      } else {
        get_message(ListPat.listlit(~n=List.length(elements)));
      }
    | Cons(hd, tl) =>
      let hd_id = IdTagged.rep_id(hd);
      let tl_id = IdTagged.rep_id(tl);
      let basic = doc =>
        get_message(
          ~colorings=ListPat.cons_base_pat_coloring_ids(~hd_id, ~tl_id),
          ~explanation=ListPat.cons_base_pat_explanation(~hd_id, ~tl_id),
          doc,
        );
      switch (tl.term) {
      | Cons(hd2, tl2) =>
        let hd2_id = IdTagged.rep_id(hd2);
        let tl2_id = IdTagged.rep_id(tl2);
        leveled(
          ~fallback=basic,
          ListPat.cons2(~fst_id=hd_id, ~snd_id=hd2_id, ~tl_id=tl2_id, ~hd_id),
        );
      | _ => basic(ListPat.cons(~hd_id, ~tl_id))
      };
    | Var(v) => get_message(TerminalPat.var(v))
    | LabelLit(name) => get_message(LabelTerm.labels(name))
    | Tuple(entries) =>
      switch (indicated_labeled_entry(~indicated, entries)) {
      /* the cursor is on this labeled entry's `=` */
      | Some((l, p)) =>
        get_message(
          TupLabelPat.labeled_pats(
            ~label_id=Label.rep_id(l),
            ~pat_id=Pat.rep_id(p),
          ),
        )
      | None =>
        let elements = List.map(~f=TupleEntry.value, entries);
        let n = List.length(elements);
        let basic = group =>
          get_message(
            ~explanation=TuplePat.tuple_pat_explanation(~n),
            group,
          );
        switch (n) {
        | 2 =>
          let elem1_id = nth_rep_id(elements, 0);
          let elem2_id = nth_rep_id(elements, 1);
          leveled(
            ~fallback=basic,
            TuplePat.tuple2(~elem1_id, ~elem2_id, ~n),
          );
        | 3 =>
          let elem1_id = nth_rep_id(elements, 0);
          let elem2_id = nth_rep_id(elements, 1);
          let elem3_id = nth_rep_id(elements, 2);
          leveled(
            ~fallback=basic,
            TuplePat.tuple3(~elem1_id, ~elem2_id, ~elem3_id, ~n),
          );
        | _ => basic(TuplePat.tuple(~n))
        };
      }
    | TypeParams(_)
    | Ap(_) =>
      switch (definition_header(term)) {
      | `Constructor(x_id, arg_id) =>
        get_message(AppPat.conaps(~x_id, ~arg_id))
      | `Function(x_id, arg_id) =>
        get_message(AppPat.funaps(~x_id, ~arg_id))
      | `Curried(x_id, arg_ids) =>
        get_message(AppPat.curried_funaps(~x_id, ~arg_ids))
      | `Types(_) => Prose("Type parameters of a definition")
      | `Invalid => Prose("Not a valid pattern")
      }
    | Qualified(_, { term: Label(con), _ })
    | Constructor(con, _) => get_message(TerminalPat.ctr(con))
    | Qualified(_) => NoDoc
    | Asc(pat, typ) =>
      let pat_id = IdTagged.rep_id(pat);
      /* the annotation as written: an implicit `poly` is not on screen */
      let typ_id =
        IdTagged.rep_id(
          Grammar.written(ImplicitQuantification.strip_typ(typ)),
        );
      get_message(TypAnnPat.typann(~pat_id, ~typ_id));
    | Invalid(_) => Prose("Not a valid pattern")
    | Projector({ kind, _ }, p) => projected(kind, Some(Pat(p)))
    | Parens(_) =>
      // Shouldn't be hit?
      NoDoc
    };
  | Some(InfoTyp({ user_term: term, cls, _ } as typ_info)) =>
    /* A direct query describes the underlying type. At a written delimiter
       the first visible form may itself be a covering projector. */
    let rec visible_type = typ =>
      switch (Typ.written_term(typ)) {
      | Parens(inner) => visible_type(inner)
      | _ => typ
      };
    let typ =
      Option.is_some(indicated)
        ? visible_type(term) : Typ.strip_wrappers(term);
    switch (Typ.written_term(typ)) {
    | _ when Typ.written_void(typ) => get_message(TerminalTyp.void)
    | Unknown(Dynamic) =>
      Prose(
        BaseAtom.dynamic_token
        ++ " accepts any value and checks its uses at run time.",
      )
    | Unknown(SynSwitch)
    | Unknown(Erased(_) | Internal)
    | Unknown(Hole(EmptyHole)) => get_message(HoleTyp.empty_hole)
    | Unknown(Hole(MultiHole(_))) => get_message(HoleTyp.multi_hole)
    | Atom(Int) => get_message(TerminalTyp.int)
    | Atom(SInt) => get_message(TerminalTyp.sint)
    | Atom(Float) => get_message(TerminalTyp.float)
    | Atom(Bool) => get_message(TerminalTyp.bool)
    | Atom(String) => get_message(TerminalTyp.str)
    | Atom(Nat) => get_message(TerminalTyp.nat)
    | List(elem) =>
      let elem_id = IdTagged.rep_id(Grammar.written(elem));
      get_message(ListTyp.list(~elem_id));
    | Poly(tpat, body) =>
      get_message(
        PolyTyp.poly(
          ~binders=binder_names(tpat),
          ~tbody_id=IdTagged.rep_id(Grammar.written(body)),
        ),
      )
    | TypAbs(tpat, body) =>
      get_message(
        TypAbsTyp.typabs(
          ~binders=binder_names(tpat),
          ~tbody_id=IdTagged.rep_id(Grammar.written(body)),
          ~kind=TypKind.to_string(typ_info.typ_kind),
        ),
      )
    | TypParamAp(callee, arg) when TypDeferral.has_deferral(arg) =>
      get_message(
        TypParamApTyp.deferred_typ_param_aps(
          ~callee_id=IdTagged.rep_id(Grammar.written(callee)),
          ~slots=
            List.map(TypDeferral.slots(arg), ~f=slot =>
              (
                IdTagged.rep_id(Grammar.written(slot)),
                TypDeferral.is_deferral(slot),
              )
            ),
          ~kind=TypKind.to_string(typ_info.typ_kind),
        ),
      )
    | TypParamAp(callee, arg) =>
      get_message(
        TypParamApTyp.typ_param_aps(
          ~callee_id=IdTagged.rep_id(Grammar.written(callee)),
          ~arg_ids=List.map(~f=Typ.rep_id, TypDeferral.slots(arg)),
        ),
      )
    | TypTuple(args) =>
      get_message(
        TypParamApTyp.typ_argss(~arg_ids=List.map(~f=Typ.rep_id, args)),
      )
    | Rec(tpat, typ) =>
      let tpat_id = IdTagged.rep_id(tpat);
      let tbody_id = IdTagged.rep_id(Grammar.written(typ));
      get_message(RecTyp.rec_(~tpat_id, ~tbody_id, ~kind=typ_info.typ_kind));
    | Arrow(arg, result) =>
      let arg_id = IdTagged.rep_id(Grammar.written(arg));
      let result_id = IdTagged.rep_id(Grammar.written(result));
      let basic = doc =>
        get_message(
          ~explanation=ArrowTyp.arrow_typ_explanation(~arg_id, ~result_id),
          doc,
        );
      switch (Typ.written_term(result)) {
      | Arrow(arg2, result2) =>
        let arg2_id = IdTagged.rep_id(Grammar.written(arg2));
        let result2_id = IdTagged.rep_id(Grammar.written(result2));
        leveled(
          ~fallback=basic,
          ArrowTyp.arrow3(
            ~arg1_id=arg_id,
            ~arg2_id,
            ~result_id=result2_id,
            ~arg_id,
            ~arrow_result_id=result_id,
          ),
        );
      /* The function takes one argument, whatever it returns. */
      | _ => basic(ArrowTyp.arrow(~arg_id, ~result_id))
      };
    | Label(name) => get_message(LabelTerm.labels(name))
    | Prod(entries) =>
      switch (indicated_labeled_entry(~indicated, entries)) {
      /* the cursor is on this labeled entry's `=` */
      | Some((l, t)) =>
        get_message(
          TupLabelTyp.labeled_typs(
            ~label_id=Label.rep_id(l),
            ~typ_id=Typ.rep_id(t),
          ),
        )
      | None =>
        let elements = List.map(~f=TupleEntry.value, entries);
        let n = List.length(elements);
        let basic = group =>
          get_message(
            ~explanation=TupleTyp.tuple_typ_explanation(~n),
            group,
          );
        switch (elements) {
        /* `tuple0` has a single form, so the selected form is always
           `tuple0_typ` — there is no other level to fall back to. */
        | [] => get_message(TupleTyp.tuple0)
        | [elem1, elem2] =>
          leveled(
            ~fallback=basic,
            TupleTyp.tuple2(
              ~elem1_id=Typ.rep_id(elem1),
              ~elem2_id=Typ.rep_id(elem2),
              ~n,
            ),
          )
        | [elem1, elem2, elem3] =>
          leveled(
            ~fallback=basic,
            TupleTyp.tuple3(
              ~elem1_id=Typ.rep_id(elem1),
              ~elem2_id=Typ.rep_id(elem2),
              ~elem3_id=Typ.rep_id(elem3),
              ~n,
            ),
          )
        | _ => basic(TupleTyp.tuple(~n))
        };
      }
    | Var(c) when Info.typ_is_constructor_expected(typ_info) =>
      get_message(SumTyp.sum_typ_nullary_constructor_defs(TyVar.written(c)))
    | Var(v) when Cls.equal(cls, Typ(ModuleRef)) =>
      get_message(ModulePathTyp.module_ref(TyVar.written(v)))
    | Var(v) =>
      get_message(
        TerminalTyp.var(
          ~is_variable=Info.is_type_variable(typ_info, v),
          TyVar.written(v),
        ),
      )
    | TypeMember({ root: TypeRoot(name), _ }) =>
      get_message(TerminalTyp.var(~is_variable=false, name))
    | TypeMember(_) => get_message(DotTyp.module_dot)
    | Sum(_) => get_message(SumTyp.labelled_sum_typs)
    | Unknown(Hole(Invalid(_))) => Prose("Not a type or type operator")
    | Path(_) => get_message(DotTyp.module_dot)
    | ProdProjection(_) => get_message(DotTyp.dot)
    | Deferral => get_message(TypParamApTyp.deferral_typs)
    | ProdExtension(_) =>
      Prose("A product type with the entries of another product type added")
    | Projector({ kind, _ }, t) => projected(kind, Some(Typ(t)))
    | Parens(_) => NoDoc
    | Sig(_) => message_single(SigTyp.single)
    | DrvQuoteTy(Jdmt) =>
      Markdown(
        "`DrvJdmt` is the type of derivation-mode judgements. Quote a judgement with `of_jdmt` to embed it as an expression.",
      )
    | DrvQuoteTy(Ctx) =>
      Markdown(
        "`DrvCtx` is the type of derivation-mode typing contexts, mapping ALFA variables to ALFA types. Quote a context with `of_ctx`.",
      )
    | DrvQuoteTy(Prop) =>
      Markdown(
        "`DrvProp` is the type of derivation-mode propositions (e.g., equalities between ALFA terms or types). Quote a proposition with `of_prop`.",
      )
    | DrvQuoteTy(Exp) =>
      Markdown(
        "`ALFAExp` is the type of ALFA expressions: terms in the object language of the derivation. Quote an ALFA expression with `of_alfa_exp`.",
      )
    | DrvQuoteTy(Pat) =>
      Markdown(
        "`DrvPat` is the type of ALFA patterns, used in binding positions within ALFA expressions.",
      )
    | DrvQuoteTy(Typ) =>
      Markdown(
        "`ALFATyp` is the type of ALFA types: the types of the object language of the derivation. Quote an ALFA type with `of_alfa_typ`.",
      )
    | DrvQuoteTy(TPat) =>
      Markdown(
        "`DrvTPat` is the type of ALFA type patterns, used in binding positions within ALFA type abstractions.",
      )
    };
  | Some(InfoTPat(info)) =>
    switch (TPat.unwrap_parens(info.user_term).term) {
    | Invalid(_) =>
      let is_parameter =
        List.exists(
          info.marks,
          ~f=
            fun
            | Mark.TPatNotAVar(NotAParameter) => true
            /* Only that mark is sought. */
            | _ => false,
        );
      is_parameter
        ? Markdown("A type parameter must be a name, such as `a`.")
        : Prose("This is not a valid type name.");
    | EmptyHole => get_message(HoleTPat.empty_hole_tpats)
    | MultiHole(_) => get_message(HoleTPat.multi_hole_tpats)
    | Var(v) =>
      get_message(
        VarTPat.var_typ_pats(
          ~is_variable=Info.is_type_parameter(info),
          TyVar.written(v),
        ),
      )
    | Param(head, params) =>
      get_message(
        ParamTPat.param_tpats(
          ~head_id=IdTagged.rep_id(head),
          ~param_ids=List.map(~f=IdTagged.rep_id, params),
        ),
      )
    | Nonrec(_) =>
      Prose("This type definition sees only the names in scope before it.")
    | Tuple(tps) =>
      get_message(
        TupleTPat.tuple_tpats(~binder_ids=List.map(~f=IdTagged.rep_id, tps)),
      )
    | Parens(_) => NoDoc
    }
  | Some(InfoDrv({ term, _ })) =>
    let (syntax, msg) =
      switch (term) {
      | Exp(exp) => DrvDoc.exp_form(exp)
      | Typ(typ) => DrvDoc.typ_form(typ)
      | Pat(pat) => DrvDoc.pat_form(pat)
      | TPat(tpat) => DrvDoc.tpat_form(tpat)
      };
    DrvSyntax(syntax, msg);
  | Some(Secondary(s)) =>
    switch (s.cls) {
    | Secondary(Whitespace) => Prose("A semantic void, pervading but inert")
    | Secondary(Comment) =>
      Prose("Comments are ignored by systems but treasured by readers")
    | _ => Prose("No documentation available")
    }
  | None => NoDoc
  };
};

/* The terms of some sorts do not say that they are projected (see the
   projector case of MakeTerm.unsorted), so the caret's own piece decides. */
let decide =
    (
      ~docs: ExplainThisModel.t,
      ~indicated: option(Id.t),
      ~projector: option(Base.projector),
      info: option(Statics.Info.t),
    )
    : decision =>
  switch (projector) {
  | Some({ kind, syntax, _ }) when !ProjectorKind.is_refractor(kind) =>
    projected(kind, MakeTerm.for_projection(Piece.unparenthesize(syntax)))
  | Some(_)
  | None => decide_code(~docs, ~indicated, info)
  };

let view_doc =
    (
      ~globals: Globals.t,
      ~inject,
      ~docs: ExplainThisModel.t,
      ~info: option(Statics.Info.t),
      decision: decision,
    )
    : (list(Node.t), (list(Node.t), ColorSteps.t), list(Node.t)) =>
  switch (decision) {
  | NoDoc => ([], ([text("No docs available")], ColorSteps.empty), [])
  | Prose(msg) => ([], ([text(msg)], ColorSteps.empty), [])
  | Markdown(msg)
  | Projected(_, msg) =>
    let (nodes, color_map) = mk_translation(~globals, ~inject=_ => (), msg);
    ([], ([div_c("explanation-contents", nodes)], color_map), []);
  | DrvSyntax(syntax, msg) => (
      [syntax |> CodeViewable.view_segment(~globals)],
      (
        [
          div_c(
            "explanation-contents",
            msg |> mk_translation(~globals, ~inject=_ => ()) |> fst,
          ),
        ],
        ColorSteps.empty,
      ),
      [],
    )
  | Doc({ group, form, options, explanation, colorings, color_map: override }) =>
    let (explanation, color_map) =
      mk_explanation(~globals, ~inject, group.id, form.id, explanation, docs);
    let (color_map, examples) =
      translate_examples(
        ~globals,
        ~inject,
        Option.value(override, ~default=color_map),
        form.examples,
      );
    let syntactic_form_view =
      switch (form.id, colorings, form.expandable_id) {
      /* The standalone pattern already has its sort. Reparsing it as
         an editor program would give it an expression context. */
      | (IntPat | SIntPat | FloatPat, [], None) =>
        div_c(
          "code-container",
          [CodeViewable.view_segment(~globals, form.syntactic_form)],
        )
      /* Forms with overlays need editor measurements. */
      | _ =>
        let root =
          switch (info) {
          | None => Sort.Any
          | Some(ci) => Info.sort_of(ci)
          };
        let editor =
          Editor.Model.mk(form.syntactic_form |> Zipper.unzip, ~root);
        let expander_deco =
          expander_deco(
            ~globals,
            ~docs,
            ~inject,
            ~options,
            ~group,
            ~doc=form,
            editor,
          );
        let highlight_deco = [
          Highlight.colors_with_attrs(
            ~font_metrics=globals.live.font_metrics,
            ~syntax=editor.syntax,
            ~style=
              (code_id, segment) => {
                let (color, _) = ColorSteps.get_color(code_id, color_map);
                (
                  color,
                  [
                    clss(["clickable"]),
                    Attr.create("pointer-events", "visiblePainted"),
                    Attr.create(
                      "aria-label",
                      "Jump to " ++ Printer.of_segment(~holes="?", segment),
                    ),
                    ...link_attrs(~globals, code_id),
                  ],
                );
              },
            colorings |> Id.Map.of_list |> Id.Map.to_alist,
          ),
        ];
        CodeWithStatics.View.view(
          ~globals,
          ~overlays=highlight_deco @ [expander_deco],
          {
            editor,
            statics: CachedStatics.empty,
            dynamics: Dynamics.Map.empty,
            context_menu: None,
          },
        );
      };
    let example_view =
      example_view(
        ~globals,
        ~inject,
        ~group_id=group.id,
        ~form_id=form.id,
        ~examples,
        ~model=docs,
      );
    ([syntactic_form_view], ([explanation], color_map), example_view);
  };

/* The code editor highlights user terms with the colors the sidebar's
   explanation assigns them, so it needs the color map without any of the view.
   `Prose`/`NoDoc`/`DrvSyntax`/`Projected` carry no links, hence no colors. */
let color_map_of = (~globals: Globals.t, decision: decision): ColorSteps.t =>
  switch (decision) {
  | NoDoc
  | Prose(_)
  | DrvSyntax(_)
  | Projected(_) => ColorSteps.empty
  | Markdown(msg) => snd(mk_translation(~globals, ~inject=_ => (), msg))
  | Doc({ form, explanation, color_map, _ }) =>
    let inject = _ => ();
    let initial =
      Option.value_or_thunk(color_map, ~default=() =>
        snd(mk_translation(~globals, ~inject, explanation))
      );
    fst(translate_examples(~globals, ~inject, initial, form.examples));
  };

let section = (~section_clss: string, ~title: string, contents: list(Node.t)) =>
  div(
    ~attrs=[clss(["section", section_clss])],
    [div_c("section-title", [text(title)])] @ contents,
  );

let get_color_map =
    (
      ~globals: Globals.t,
      ~mode: EditorMode.t,
      ~tutorial_reference_available: bool,
      ~explainThisModel: ExplainThisModel.t,
      ~indicated: option(Id.t),
      ~projector: option(Base.projector),
      info,
    ) =>
  narrow_color_map(~globals, ~mode, ~tutorial_reference_available, () =>
    fst(
      color_map_of(
        ~globals,
        decide(~docs=explainThisModel, ~indicated, ~projector, info),
      ),
    )
  );

type info = {
  cursor: option(Statics.Info.t),
  /* The indicated tile, which picks a labeled entry out of its tuple */
  indicated: option(Id.t),
  /* The projector that the caret is on */
  projector: option(Base.projector),
  deduction: info_deduction,
};

let panel = (~globals: Globals.t, sections) =>
  div(
    ~attrs=[Attr.id("explain-this")],
    [
      div_c(
        "header",
        [
          Widgets.toggle(
            ~tooltip="Toggle highlighting",
            "🔆",
            globals.settings.explainThis.highlight == All,
            _ =>
            globals.inject_global(Set(ExplainThis(SetHighlight(Toggle))))
          ),
        ],
      ),
    ]
    @ sections,
  );

let view_empty = (~globals) => panel(~globals, []);

let view =
    (
      ~globals: Globals.t,
      ~inject,
      ~explainThisModel: ExplainThisModel.t,
      info: info,
    ) => {
  // This gets the info from the infomap before singleton autolabelling
  let info_cursor = Option.map(~f=Info.pre_labeled_info, info.cursor);
  let decision =
    decide(
      ~docs=explainThisModel,
      ~indicated=info.indicated,
      ~projector=info.projector,
      info_cursor,
    );
  let (syn_form, (explanation, _), example) =
    view_doc(
      ~globals,
      ~inject,
      ~docs=explainThisModel,
      ~info=info_cursor,
      decision,
    );
  let (syn_form_Drv, (explanation_Drv, _), _) =
    view_deduction(
      ~globals,
      ~inject,
      ~docs=explainThisModel,
      ~info=info.deduction,
      decide_deduction(~globals, ~docs=explainThisModel, info.deduction),
    );
  panel(
    ~globals,
    (
      switch (info.deduction) {
      | Some({ rule, _ }) => [
          section(
            ~section_clss="syntactic-form",
            ~title=
              switch (rule) {
              | Some({ rule, _ }) => Rule.show(rule)
              | None => "Unknown Rule"
              },
            syn_form_Drv @ explanation_Drv,
          ),
          div_c("hline", []),
        ]
      | None => []
      }
    )
    @ [
      section(
        ~section_clss="syntactic-form",
        ~title=
          switch (decision, info_cursor) {
          | (Projected(kind, _), _) => ProjectorKind.label(kind)
          | (
              NoDoc | Prose(_) | Markdown(_) | DrvSyntax(_) | Doc(_),
              Some(info),
            ) =>
            Info.cls_label(info)
          | (NoDoc | Prose(_) | Markdown(_) | DrvSyntax(_) | Doc(_), None) => "Whitespace or Comment"
          },
        syn_form @ explanation,
      ),
    ]
    @ (
      List.is_empty(example)
        ? []
        : [section(~section_clss="examples", ~title="Examples", example)]
    ),
  );
};
