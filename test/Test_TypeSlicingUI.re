/* Joint slicing in the editor: pinned statics probes, program folds and the error probe icon. */

open Alcotest;
open Language;
open Haz3lcore;
open Poly;

let parse_typ = Test_Slicing_Prelude.parse_typ;

let core_settings = CoreSettings.on;

let restatic = (z: Zipper.t): CachedStatics.t =>
  CachedStatics.init(
    ~settings=core_settings,
    ~stitch=x => x,
    ~is_dynamic_term=false,
    ~root=Exp,
    z,
  );

let code_model = (src: string): Web.CodeEditable.Model.t => {
  let z =
    switch (Parser.to_zipper(~root=Exp, src)) {
    | Some(z) => z
    | None => fail("could not parse code source")
    };
  let editor = Editor.Model.mk(z, ~root=Exp);
  {
    ...Web.CodeWithStatics.Model.mk(editor),
    statics: restatic(z),
  };
};

let with_zipper =
    (z: Zipper.t, code: Web.CodeEditable.Model.t): Web.CodeEditable.Model.t => {
  ...code,
  editor: Editor.Model.mk(z, ~root=Exp),
  statics: restatic(z),
};

let render_folded = (model: Web.CodeEditable.Model.t): string =>
  model.editor.state.zipper
  |> Zipper.unselect_and_zip
  |> Printer.of_segment(
       ~holes="?",
       ~projector_to_segment=
         pr =>
           Piece.is_region(pr)
             ? Piece.unparenthesize(pr.syntax) : [Piece.mk_grout(Convex)],
       _,
     );

let rec collapse_rule_tail = (s: string): string => {
  let s' =
    String.substr_replace_all(s, ~pattern="|?=>?|?=>?end", ~with_="|?=>?end");
  String.equal(s, s') ? s : collapse_rule_tail(s');
};

let bare = (s: string): string =>
  String.filter(s, ~f=c =>
    !List.mem([' ', '\n', '(', ')'], c, ~equal=Char.equal)
  )
  |> collapse_rule_tail;

let core_result = (code: Web.CodeEditable.Model.t): SliceMap.t =>
  switch (SliceMap.of_map(code.statics.info_map)) {
  | Some(r) => r
  | None => fail("core statics missing")
  };

let use_editor = (code: Web.CodeEditable.Model.t) => {
  Web.JointSlicing.editor :=
    Some((code.editor.state.zipper, code.statics.info_map));
  Web.JointSlicing.fold_mode := true;
  Web.JointSlicing.settings := JointExplain.default;
};

let label_signs_and_labels_shown = (omitted: Id.Set.t, e: Exp.t): Id.Set.t => {
  let shown = ref(Id.Set.empty);
  let show = ids => shown := List.fold(ids, ~init=shown^, ~f=Id.Set.add);
  let entries = (rep, entries) =>
    List.iter(
      entries,
      ~f=
        fun
        | Grammar.Labeled(eq: IdTagged.IdTag.t, _, value) =>
          Id.Set.mem(omitted, rep(value)) ? () : show(eq.ids)
        | Unlabeled(_) => (),
    );
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (Exp.term_of(e)) {
          | Tuple(es) => entries(Exp.rep_id, es)
          | _ => ()
          };
          continue(e);
        },
      ~f_pat=
        (continue, p) => {
          switch (Pat.term_of(p)) {
          | Tuple(ps) => entries(Pat.rep_id, ps)
          | _ => ()
          };
          continue(p);
        },
      ~f_typ=
        (continue, t) => {
          switch (Typ.term_of(t)) {
          | Prod(ts) => entries(Typ.rep_id, ts)
          | _ => ()
          };
          continue(t);
        },
      ~f_label=
        (continue, l) => {
          show([Label.rep_id(l)]);
          continue(l);
        },
      e,
    );
  Id.Set.diff(omitted, shown^);
};

let slice_folds =
    (~merge=false, code: Web.CodeEditable.Model.t): Web.CodeEditable.Model.t => {
  use_editor(code);
  let r = core_result(code);
  let omitted =
    Web.JointSlicing.omitted(code.editor.state.zipper, code.statics.info_map);
  let folds = (~merge) =>
    Web.ProgramFolds.apply_type_slice(
      ~merge,
      ~info_map=code.statics.info_map,
      code,
    ).
      model;
  switch (Some(r.term)) {
  | Some(e) =>
    check(
      string,
      "fold rendering agrees with engine slice",
      bare(
        Test_Slicing_Prelude.show_exp_src(
          Test_Slicing_Prelude.reconstruct(
            label_signs_and_labels_shown(omitted, e),
            e,
          ),
        ),
      ),
      bare(render_folded(folds(~merge=false))),
    )
  | None => fail("core root missing")
  };
  let out = folds(~merge);
  let unfolded = Web.ProgramFolds.remove_all(out).model;
  let source = Web.ProgramFolds.remove_all(code).model;
  check(
    string,
    "folds hide the source unchanged",
    render_folded(source),
    render_folded(unfolded),
  );
  out;
};

let put_probes =
    (
      ~pinned=true,
      probes: list((Slicer.side, Id.t, Typ.t)),
      code: Web.CodeEditable.Model.t,
    )
    : Web.CodeEditable.Model.t => {
  let r = core_result(code);
  let z =
    List.fold(
      probes,
      ~init=code.editor.state.zipper,
      ~f=(z, (side, focus, query)) => {
        let whole = JointLive.whole(r, (focus, side));
        let q =
          TypSlice.meet(
            SliceMap.ctx_at(r, focus),
            whole,
            JointLive.slice_of_typ(query),
          );
        let probe: TypeProj.probe = {
          ...TypeProj.mk(TypeProj.of_side(side)),
          pinned,
          folds: TypFold.of_query(whole, q),
        };
        let others =
          ProbePerform.statics_probes(focus, z) |> Option.value(~default=[]);
        ProbePerform.put_statics(focus, others @ [probe], z);
      },
    );
  {
    ...code,
    editor: Editor.Model.mk(z, ~root=Exp),
  };
};

let probes_slice = (~merge=false, probes, code) =>
  slice_folds(~merge, put_probes(probes, code));

let probe_slice = (~merge=false, ~side=Slicer.Syn, ~focus, ~query, code) =>
  probes_slice(~merge, [(side, focus, query)], code);

let info_id = (model: Web.CodeEditable.Model.t, pred): Id.t =>
  switch (
    model.statics.info_map
    |> Id.Map.to_alist
    |> List.find_map(~f=((id, info)) => pred(info) ? Some(id) : None)
  ) {
  | Some(id) => id
  | None => fail("term not found")
  };

let info_exp_id = (model, pred): Id.t =>
  info_id(model, info =>
    switch (info) {
    | Info.InfoExp({ user_term, _ }) => pred(user_term)
    | _ => false
    }
  );

let int_id = (n: int, model): Id.t =>
  info_exp_id(model, e =>
    switch (Exp.term_of(e)) {
    | Atom(Int(value)) =>
      String.equal(Bigint.to_string(value), Int.to_string(n))
    | _ => false
    }
  );

let first_tuple_id = (model): Id.t =>
  info_exp_id(model, e =>
    switch (Exp.term_of(e)) {
    | Tuple(_) => true
    | _ => false
    }
  );

let typap_ap_id = (model): Id.t =>
  info_exp_id(model, e =>
    switch (Exp.term_of(e)) {
    | Ap(_, { term: TypAp(_), _ }, _) => true
    | _ => false
    }
  );

let var_use_id = (name: string, model): Id.t =>
  info_exp_id(model, e =>
    switch (Exp.term_of(e)) {
    | Var(x) => String.equal(x, name)
    | _ => false
    }
  );

let select_term = (id: Id.t, code: Web.CodeEditable.Model.t): Zipper.t =>
  switch (
    Select.term(
      ~defs_exclude_bodies=false,
      ~case_rules=false,
      code.editor.syntax.term_data,
      id,
      code.editor.state.zipper,
    )
  ) {
  | Some(z) => z
  | None => fail("could not select term")
  };

let fold_slice = (~side=Slicer.Syn, ~focus, ~query, src: string): string => {
  let code = code_model(src);
  probe_slice(~side, ~focus=focus(code), ~query=parse_typ(query), code)
  |> render_folded;
};

let case = (~name, ~src, ~focus, ~query, ~expected) =>
  test_case(name, `Quick, () =>
    check(string, expected, expected, fold_slice(~focus, ~query, src))
  );

let poly_case_src = "let pair = typfun a -> fun (x : a) -> (x, x) in case C0(1) | C0(n) => pair@<Int>(n) | C1 => (2, 3) end";

let fold_error_statuses = (model: Web.CodeEditable.Model.t): list(bool) =>
  Web.ProjectorView.Model.mk(
    ~refractors=Id.Map.of_list(model.editor.state.zipper.refractors.manuals),
    ~syntax=model.editor.syntax,
    ~indicated=Indicated.for_decoration(model.editor.state.zipper),
    ~statics=model.statics.info_map,
    ~dynamics=model.dynamics,
    ~sample_focus=model.editor.state.zipper.refractors.sample_focus,
    ~editor_active=true,
    ~elaborated=None,
    ~error_ids=model.statics.error_ids,
    ~warning_ids=model.statics.warning_ids,
  )
  |> List.filter_map(~f=(data: Web.ProjectorView.Model.projector_data) =>
       Poly.equal(data.status.kind, ProjectorCore.Kind.Fold)
         ? Some(data.status.error) : None
     );

let error_probes = (code: Web.CodeEditable.Model.t, id: Id.t) => {
  use_editor(code);
  switch (Web.JointSlicing.error_probes(id)) {
  | Some(edits) => edits
  | None => fail("no error probes")
  };
};

let perform_statics = (edits, code: Web.CodeEditable.Model.t) => {
  ...code,
  editor:
    Editor.Model.mk(
      ProbePerform.set_statics(
        edits,
        code.statics.info_map,
        code.editor.state.zipper,
      ),
      ~root=Exp,
    ),
};

let only_fun_error = (code: Web.CodeEditable.Model.t): Id.t =>
  switch (
    code.statics.info_map
    |> Id.Map.to_alist
    |> List.filter_map(~f=((id, info)) =>
         switch (info) {
         | Info.InfoExp({ user_term: { term: Fun(_), _ }, _ })
             when Info.is_error(info) && Id.equal(id, Info.id_of(info)) =>
           Some(id)
         | _ => None
         }
       )
  ) {
  | [id] => id
  | ids =>
    failf(
      "expected one erroring function, found: %s",
      String.concat(
        ~sep="; ",
        List.map(ids, ~f=id =>
          switch (Id.Map.find(code.statics.info_map, id)) {
          | Some(Info.InfoExp({ user_term, _ }) as info) =>
            Cls.show(Info.cls_of(info))
            ++ " "
            ++ String.prefix(Exp.show(user_term), 400)
          | _ => "?"
          }
        ),
      ),
    )
  };

let error_source = "let f = fun (x : Int) -> x in f(true)";

let error_id = (code: Web.CodeEditable.Model.t): Id.t =>
  info_id(code, info =>
    Info.is_error(info)
    && (
      switch (info) {
      | Info.InfoExp(_) => true
      | _ => false
      }
    )
  );

let pinned_entries = (id: Id.t, code: Web.CodeEditable.Model.t) =>
  Web.JointSlicing.entries(code.editor.state.zipper, code.statics.info_map)
  |> List.filter(~f=(e: Web.JointSlicing.entry) =>
       Id.equal(e.id, id) && e.pinned
     );

let display_rule = (z, m, group): bool => {
  let faded = id => Web.JointSlicing.faded(z, m, id);
  switch (Web.JointSlicing.region(z, m)) {
  | Some(region) when List.exists(group, ~f=Id.Set.mem(region)) =>
    List.for_all(group, ~f=id => faded(id) == !Id.Set.mem(region, id))
  | _ => List.for_all(group, ~f=id => !faded(id))
  };
};

let source_groups = (z, m, r: SliceMap.t) =>
  Web.JointSlicing.entries(z, m)
  |> List.concat_map(~f=(e: Web.JointSlicing.entry) =>
       TypSlice.paths(JointLive.whole(r, Web.JointSlicing.key(e)))
       |> List.map(~f=pos =>
            Web.JointSlicing.sources(z, m, Web.JointSlicing.key(e), pos)
          )
     )
  |> List.filter(~f=g => List.length(g) > 1);

let source_ids = (code: Web.CodeEditable.Model.t): list(Id.t) =>
  Web.JointSlicing.shown_tiles(
    code.statics.info_map,
    Id.Set.empty,
    Zipper.unselect_and_zip(code.editor.state.zipper),
  )
  |> List.filter(~f=id =>
       switch (Statics.Map.lookup(id, code.statics.info_map)) {
       | Some(InfoExp(_) | InfoPat(_)) => true
       | _ => false
       }
     );

let labeled_entries = {|type P = (x = Int, y = Int) in
let pt : P = (y = 2, x = 1) in
let ext = (pt, z = 3) in
let bad = (z = 1, y = 2) : (x = Int, y = Int) in
let (q = r) = (q = 1) in
(pt.x, ext, r)|};

let fold_all_tests = [
  test_case(
    "folds agree with the engine slice wherever the caret sits", `Slow, () =>
    List.iter(
      [
        (1, labeled_entries),
        ...List.map(Web.SlicingExamples.all, ~f=((_, src)) => (11, src)),
      ],
      ~f=((every, src)) => {
        let code = code_model(src);
        Web.JointSlicing.ids_of(code.statics.info_map)
        |> List.filteri(~f=(i, _) => i mod every == 0)
        |> List.filter_map(~f=id =>
             Move.jump_to_side_of_id(Left, code.editor.state.zipper, id)
             |> Option.map(~f=z => (id, z))
           )
        |> List.iter(~f=((id, z)) => {
             let c = with_zipper(z, code);
             let out = slice_folds(c);
             check(
               string,
               "unpinned folds all",
               "?",
               bare(render_folded(out)),
             );
             switch (Statics.Map.lookup(id, c.statics.info_map)) {
             | Some(InfoExp({ syn_ty, _ })) =>
               ignore(
                 slice_folds(put_probes([(Slicer.Syn, id, syn_ty)], c)),
               )
             | _ => ()
             };
           });
      },
    )
  ),
  test_case(
    "a fold opened by hand stays open until the slice changes",
    `Quick,
    () => {
      let code =
        code_model(
          "type T = Int in type P(A) = (A, A) in let a : T = 1 in let b = 2 in let x = string_length(\"abc\") in x",
        );
      let binder =
        Id.Map.to_alist(code.statics.info_map)
        |> List.find_map(~f=((id, info)) =>
             switch (info) {
             | Info.InfoPat({ user_term: { term: Var("x"), _ }, _ }) =>
               Some(id)
             | _ => None
             }
           )
        |> Option.value_exn;
      let probed =
        put_probes([(Slicer.Ana, binder, parse_typ("Int"))], code);
      use_editor(probed);
      Web.ProgramFolds.applied := None;
      let needs = (c: Web.CodeEditable.Model.t) =>
        Web.ProgramFolds.needs_folding(
          c.editor.state.zipper,
          c.statics.info_map,
        );
      check(bool, "first", true, needs(probed));
      let folded =
        Web.ProgramFolds.apply_type_slice(
          ~info_map=probed.statics.info_map,
          probed,
        ).
          model;
      let settled = with_zipper(folded.editor.state.zipper, folded);
      check(bool, "folded", false, needs(settled));
      let unfolded = Web.ProgramFolds.remove_all(settled).model;
      check(
        bool,
        "opened",
        false,
        needs(with_zipper(unfolded.editor.state.zipper, unfolded)),
      );
      Web.JointSlicing.fold_mode := false;
      check(bool, "folding turned off", true, needs(unfolded));
      Web.JointSlicing.fold_mode := true;
      Web.ProgramFolds.applied := None;
    },
  ),
  test_case(
    "a probe on a folded term is placed on its fold",
    `Quick,
    () => {
      let code = code_model("let ^^fold(x) = 1 in let y = 2 in (x, y)");
      let binder = name =>
        Id.Map.to_alist(code.statics.info_map)
        |> List.find_map(~f=((id, info)) =>
             switch (info) {
             | Info.InfoPat({ user_term: { term: Var(x), _ }, _ })
                 when String.equal(x, name) =>
               Some(id)
             | _ => None
             }
           )
        |> Option.value_exn;
      let syntax = code.editor.syntax;
      let place = name =>
        Web.RefractorView.measurement_of_term(binder(name), syntax);
      check(bool, "folded", true, Option.is_some(place("x")));
      check(bool, "shown", true, Option.is_some(place("y")));
      check(
        bool,
        "only the folded one stands on a fold",
        true,
        Option.is_some(CachedSyntax.fold_of_term(binder("x"), syntax))
        && Option.is_none(CachedSyntax.fold_of_term(binder("y"), syntax)),
      );
    },
  ),
  test_case(
    "folding under the cursor leaves the probe on its term",
    `Quick,
    () => {
      let code = code_model("let x = string_length(\"abc\") in x");
      let binder =
        Id.Map.to_alist(code.statics.info_map)
        |> List.find_map(~f=((id, info)) =>
             switch (info) {
             | Info.InfoPat({ user_term: { term: Var("x"), _ }, _ }) =>
               Some(id)
             | _ => None
             }
           )
        |> Option.value_exn;
      let probed =
        put_probes([(Slicer.Ana, binder, parse_typ("Int"))], code);
      let at_binder =
        Move.jump_to_side_of_id(Left, probed.editor.state.zipper, binder)
        |> Option.value_exn
        |> with_zipper(_, probed);
      let probed_ids = (c: Web.CodeEditable.Model.t) =>
        List.map(c.editor.state.zipper.refractors.manuals, ~f=((id, _)) =>
          Id.to_string(id)
        );
      let folded = slice_folds(at_binder);
      check(
        list(string),
        "folded",
        [Id.to_string(binder)],
        probed_ids(folded),
      );
      let unfolded = Web.ProgramFolds.remove_all(folded).model;
      let again =
        slice_folds(with_zipper(unfolded.editor.state.zipper, unfolded));
      check(
        string,
        "the slice stays open",
        bare("let ? = string_length(?) in ?"),
        bare(render_folded(again)),
      );
      check(
        list(string),
        "unfolded",
        [Id.to_string(binder)],
        probed_ids(unfolded),
      );
    },
  ),
  test_case("full joint slices keep every solo full slice", `Slow, () =>
    List.iter(
      Web.SlicingExamples.all,
      ~f=((name, src)) => {
        let code = code_model(src);
        let r = core_result(code);
        let settings: JointExplain.settings = {
          mode: Full,
          monotonic: true,
        };
        let probes =
          source_ids(code)
          |> List.concat_map(~f=id =>
               [Slicer.Syn, Slicer.Ana]
               |> List.filter_map(~f=side => {
                    let query = JointLive.whole(r, (id, side));
                    TypSlice.is_bot(query)
                      ? None
                      : Some({
                          JointLive.id,
                          side,
                          query,
                        });
                  })
             );
        let seg = Zipper.unselect_and_zip(code.editor.state.zipper);
        let solve = (history, q) => {
          let t = JointExplain.create(~settings, r);
          List.iter(history, ~f=h => ignore(JointExplain.solve(t, h)));
          Id.Set.of_list(
            Web.JointSlicing.shown_tiles(
              r.map,
              JointExplain.solve(t, q).omitted,
              seg,
            ),
          );
        };
        let solos = Stdlib.Hashtbl.create(64);
        let solo = (p: JointLive.probe) =>
          switch (Stdlib.Hashtbl.find_opt(solos, (p.id, p.side))) {
          | Some(s) => s
          | None =>
            let s = solve([], [p]);
            Stdlib.Hashtbl.replace(solos, (p.id, p.side), s);
            s;
          };
        let failures =
          List.zip_exn(List.drop_last_exn(probes), List.tl_exn(probes))
          |> List.concat_map(~f=((a, b)) =>
               [
                 ("fresh", []),
                 ("incremental", [[a]]),
                 ("reverse", [[b]]),
                 ("history", [[a], [], [b], [], [a]]),
               ]
               |> List.concat_map(~f=((how, history)) => {
                    let joint = solve(history, [a, b]);
                    List.filter_map(
                      [a, b],
                      ~f=(p: JointLive.probe) => {
                        let lost = Id.Set.diff(solo(p), joint);
                        Id.Set.is_empty(lost)
                          ? None
                          : Some(
                              Printf.sprintf(
                                "%s joint %s %s + %s %s loses %d of %s",
                                how,
                                Id.to_string(a.id),
                                Slicer.show_side(a.side),
                                Id.to_string(b.id),
                                Slicer.show_side(b.side),
                                Id.Set.length(lost),
                                Id.to_string(p.id),
                              ),
                            );
                      },
                    );
                  })
             );
        check(
          list(string),
          name ++ ": no pair loses a solo slice",
          [],
          List.take(failures, 5),
        );
      },
    )
  ),
  test_case(
    "pinning a second probe in full mode keeps the first probe's slice",
    `Slow,
    () =>
    List.iter(
      Web.SlicingExamples.all,
      ~f=((name, src)) => {
        let code = code_model(src);
        let ids =
          source_ids(code) |> List.filteri(~f=(i, _) => i mod 4 == 0);
        let pin = (z, id) =>
          ProbePerform.put_statics(
            id,
            [
              {
                ...TypeProj.mk(TypeProj.Self),
                pinned: true,
              },
            ],
            z,
          );
        let z0 = code.editor.state.zipper;
        let seg = Zipper.unselect_and_zip(z0);
        let shown = z => {
          let c = with_zipper(z, code);
          use_editor(c);
          Web.JointSlicing.settings :=
            {
              mode: Full,
              monotonic: true,
            };
          let m = c.statics.info_map;
          (
            Id.Set.of_list(
              Web.JointSlicing.shown_tiles(
                m,
                Web.JointSlicing.omitted(z, m),
                seg,
              ),
            ),
            Id.Set.of_list(
              List.map(Web.JointSlicing.highlights(z, m), ~f=fst),
            ),
          );
        };
        let failures =
          List.zip_exn(List.drop_last_exn(ids), List.tl_exn(ids))
          |> List.concat_map(~f=((a, b)) => {
               let (folded, marked) = shown(pin(pin(z0, a), b));
               List.filter_map(
                 [a, b],
                 ~f=p => {
                   let (folded1, marked1) = shown(pin(z0, p));
                   let hidden = Id.Set.length(Id.Set.diff(folded1, folded));
                   let unmarked =
                     Id.Set.length(Id.Set.diff(marked1, marked));
                   hidden + unmarked == 0
                     ? None
                     : Some(
                         Printf.sprintf(
                           "joint %s + %s hides %d and unmarks %d of %s alone",
                           Id.to_string(a),
                           Id.to_string(b),
                           hidden,
                           unmarked,
                           Id.to_string(p),
                         ),
                       );
                 },
               );
             });
        check(
          list(string),
          name ++ ": no pair hides or unmarks a solo slice",
          [],
          List.take(failures, 5),
        );
      },
    )
  ),
  test_case(
    "fold mode with nothing pinned folds the whole program",
    `Quick,
    () => {
      let code = code_model(Web.SlicingExamples.two_sources);
      let out = slice_folds(code);
      check(string, "everything folded", "?", bare(render_folded(out)));
    },
  ),
];

let source_display_tests = [
  test_case(
    "held sources inside the pinned slice show, the rest fade, and a hovered probe counts as pinned",
    `Quick,
    () => {
      let code = code_model(Web.SlicingExamples.two_sources);
      let probed =
        put_probes(
          [
            (
              Slicer.Syn,
              var_use_id("pick", code),
              parse_typ("(+ L(Int) + R(Bool)) -> (Int, Bool)"),
            ),
          ],
          code,
        );
      use_editor(probed);
      let z = probed.editor.state.zipper;
      let m = probed.statics.info_map;
      let r = core_result(probed);
      let groups = source_groups(z, m, r);
      check(
        bool,
        "some clicked types have several sources",
        true,
        groups != [],
      );
      let fades = ref(0);
      let hovers = [
        None,
        ...List.map(Web.JointSlicing.entries(z, m), ~f=e =>
             Some(Web.JointSlicing.key(e))
           ),
      ];
      List.iter(
        hovers,
        ~f=h => {
          Web.JointSlicing.set_hover(h);
          List.iter(
            groups,
            ~f=g => {
              Web.JointSlicing.held := List.map(g, ~f=id => (id, "a"));
              check(bool, "display rule", true, display_rule(z, m, g));
              if (List.exists(g, ~f=Web.JointSlicing.faded(z, m))) {
                fades := fades^ + 1;
              };
            },
          );
        },
      );
      Web.JointSlicing.set_hover(None);
      Web.JointSlicing.held := [];
      check(bool, "some sources fade", true, fades^ > 0);
    },
  ),
  test_case(
    "the sources of each pinned query's parts are outlined in the slice",
    `Quick,
    () => {
      let code = code_model(Web.SlicingExamples.two_sources);
      let probed =
        put_probes(
          [
            (
              Slicer.Syn,
              var_use_id("pick", code),
              parse_typ("(+ L(Int) + R(Bool)) -> (Int, Bool)"),
            ),
          ],
          code,
        );
      use_editor(probed);
      let z = probed.editor.state.zipper;
      let m = probed.statics.info_map;
      let r = core_result(probed);
      let marks = Web.JointSlicing.highlights(z, m);
      let outlined =
        List.filter_map(marks, ~f=((id, cls)) =>
          List.mem(cls, "joint-qsrc", ~equal=String.equal) ? Some(id) : None
        )
        |> Id.Set.of_list;
      let in_slice = Id.Set.of_list(List.map(marks, ~f=fst));
      let expected =
        Web.JointSlicing.entries(z, m)
        |> List.concat_map(~f=(e: Web.JointSlicing.entry) =>
             TypSlice.paths(
               TypFold.query(
                 JointLive.whole(r, Web.JointSlicing.key(e)),
                 e.folds,
               ),
             )
             |> List.concat_map(~f=pos =>
                  Web.JointSlicing.sources(
                    z,
                    m,
                    Web.JointSlicing.key(e),
                    pos,
                  )
                )
           )
        |> List.filter(~f=Id.Set.mem(in_slice))
        |> Id.Set.of_list;
      check(
        bool,
        "some query source is outlined",
        true,
        !Id.Set.is_empty(outlined),
      );
      check(
        bool,
        "outlined = query sources inside the slice",
        true,
        Id.Set.equal(outlined, expected),
      );
    },
  ),
  test_case(
    "hovering a probe shows what pinning it shows, at every effort",
    `Quick,
    () => {
      let code = code_model(Web.SlicingExamples.two_sources);
      let ty = parse_typ("(+ L(Int) + R(Bool)) -> (Int, Bool)");
      let first = (Slicer.Syn, var_use_id("pick", code), ty);
      let ids =
        SliceMap.present_order(core_result(code).term)
        |> List.filter(~f=id =>
             switch (Statics.Map.lookup(id, code.statics.info_map)) {
             | Some(InfoExp(_)) => !Id.equal(id, var_use_id("pick", code))
             | _ => false
             }
           )
        |> List.map(~f=id => (id, Slicer.Syn));
      let lit = (hover, code: Web.CodeEditable.Model.t) => {
        Web.JointSlicing.set_hover(Some(hover));
        Web.JointSlicing.highlights(
          code.editor.state.zipper,
          code.statics.info_map,
        );
      };
      List.iter(
        [JointExplain.Full, Minimal(Min), Minimal(Med), Minimal(Max)],
        ~f=mode =>
        List.iter(
          List.filteri(ids, ~f=(i, _) => i mod 9 == 0) |> List.take(_, 4),
          ~f=((id, _) as node) => {
            let whole = JointLive.whole(core_result(code), node);
            if (!TypSlice.is_bot(whole)) {
              let second = (Slicer.Syn, id, TypSlice.typ(whole));
              use_editor(code);
              Web.JointSlicing.live := None;
              Web.JointSlicing.settings :=
                {
                  ...JointExplain.default,
                  mode,
                };
              let one = put_probes([first], code);
              let hovered =
                lit(node, put_probes(~pinned=false, [second], one));
              let pinned = lit(node, put_probes([second], one));
              check(
                bool,
                "same highlights",
                true,
                List.equal(
                  ((a, x), (b, y)) => Id.equal(a, b) && x == y,
                  hovered,
                  pinned,
                ),
              );
              check(
                bool,
                "the hovered part is lit",
                true,
                List.exists(hovered, ~f=((_, cls)) =>
                  List.mem(cls, "joint-own", ~equal=String.equal)
                ),
              );
            };
          },
        )
      );
      Web.JointSlicing.set_hover(None);
    },
  ),
  test_case(
    "the highlights are the engine's own slice, at every effort", `Quick, () =>
    List.iter(
      [labeled_entries, Web.SlicingExamples.two_sources],
      ~f=src => {
        let code = code_model(src);
        let r = core_result(code);
        let map = code.statics.info_map;
        let drawn =
          Web.JointSlicing.shown_tiles(
            map,
            Id.Set.empty,
            Zipper.unselect_and_zip(code.editor.state.zipper),
          )
          |> List.map(~f=Web.JointSlicing.term_at(map))
          |> List.filter(~f=Id.Map.mem(map))
          |> Id.Set.of_list;
        List.iter(
          [JointExplain.Full, Minimal(Min), Minimal(Med), Minimal(Max)],
          ~f=mode => {
            let settings = {
              ...JointExplain.default,
              mode,
            };
            List.iter(
              Web.JointSlicing.ids_of(map),
              ~f=id => {
                let whole = JointLive.whole(r, (id, Slicer.Syn));
                if (Id.Set.mem(drawn, id) && !TypSlice.is_bot(whole)) {
                  use_editor(code);
                  Web.JointSlicing.live := None;
                  Web.JointSlicing.set_hover(None);
                  Web.JointSlicing.settings := settings;
                  let pinned =
                    put_probes(
                      [(Slicer.Syn, id, TypSlice.typ(whole))],
                      code,
                    );
                  let lit =
                    Web.JointSlicing.highlights(
                      pinned.editor.state.zipper,
                      map,
                    )
                    |> List.map(~f=((id, _)) =>
                         Web.JointSlicing.term_at(map, id)
                       )
                    |> Id.Set.of_list
                    |> Id.Set.inter(drawn);
                  let engine =
                    JointExplain.solve(
                      JointExplain.create(~settings, r),
                      [
                        {
                          id,
                          side: Syn,
                          query: whole,
                        },
                      ],
                    );
                  let kept =
                    Id.Set.filter(drawn, ~f=id =>
                      !Id.Set.mem(engine.omitted, id)
                      && !Id.Set.mem(engine.structural, id)
                    );
                  check(
                    list(string),
                    JointExplain.mode_name(mode)
                    ++ " at "
                    ++ Test_Slicing_Prelude.render_id(id, r.term),
                    Id.Set.to_list(kept) |> List.map(~f=Id.to_string),
                    Id.Set.to_list(lit) |> List.map(~f=Id.to_string),
                  );
                };
              },
            );
          },
        );
      },
    )
  ),
  test_case(
    "a hovered probe's part is what it lights alone",
    `Quick,
    () => {
      let find = (m, f) =>
        Id.Map.to_alist(m)
        |> List.find_map(~f=((id, info)) => f(info) ? Some(id) : None)
        |> Option.value_exn;
      let int = parse_typ("Int");
      let run = (src, name, effort) => {
        let code = code_model(src);
        let m = code.statics.info_map;
        let call =
          find(
            m,
            fun
            | Info.InfoExp({ user_term: { term: Ap(_), _ }, _ }) => true
            | _ => false,
          );
        let binder =
          find(
            m,
            fun
            | Info.InfoPat({ user_term: { term: Var(x), _ }, _ }) =>
              String.equal(x, name)
            | _ => false,
          );
        let syn = (Slicer.Syn, call, int);
        let ana = (Slicer.Ana, binder, int);
        let marks = (hover, code: Web.CodeEditable.Model.t) => {
          Web.JointSlicing.set_hover(hover);
          Web.JointSlicing.highlights(
            code.editor.state.zipper,
            code.statics.info_map,
          );
        };
        let having = (cls, marks) =>
          List.filter(marks, ~f=((_, clss)) =>
            List.mem(clss, cls, ~equal=String.equal)
          )
          |> List.map(~f=fst)
          |> Id.Set.of_list;
        let all = having("joint-hl");
        let own = having("joint-own");
        let same = (msg, a, b) =>
          check(bool, src ++ ": " ++ msg, true, Id.Set.equal(a, b));
        let reset = () => {
          use_editor(code);
          Web.JointSlicing.live := None;
          Web.JointSlicing.set_cursor(None);
          Web.JointSlicing.settings :=
            {
              ...JointExplain.default,
              mode: Minimal(effort),
            };
        };
        let node = ((side, id, _)) => Some((id, side));
        List.iter(
          [(syn, ana), (ana, syn)],
          ~f=((p, other)) => {
            reset();
            let alone =
              all(marks(node(p), put_probes(~pinned=false, [p], code)));
            check(bool, "something is lit", false, Id.Set.is_empty(alone));
            reset();
            let pinned = marks(node(p), put_probes([p], code));
            same(
              "pinned and hovered, all of it is its own",
              all(pinned),
              own(pinned),
            );
            same("pinning lights the same", alone, all(pinned));
            reset();
            let beside =
              marks(
                node(p),
                put_probes(~pinned=false, [p], put_probes([other], code)),
              );
            same("beside another pinned probe", alone, own(beside));
          },
        );
        reset();
        let lit = p =>
          all(marks(node(p), put_probes(~pinned=false, [p], code)));
        let (s, a) = (lit(syn), lit(ana));
        reset();
        let both = marks(None, put_probes([syn, ana], code));
        same("both need", Id.Set.inter(s, a), having("probe-mixed", both));
        same(
          "only the first needs",
          Id.Set.diff(s, a),
          having("probe-syn", both),
        );
        same(
          "only the second needs",
          Id.Set.diff(a, s),
          having("probe-ana", both),
        );
      };
      List.iter(
        [JointExplain.Min, Med, Max],
        ~f=effort => {
          run("let x = string_length(\"abc\") in x", "x", effort);
          run(
            "let konst = typfun A -> fun (v : Int) -> v in let used0 = konst@<Bool>(1) in used0",
            "used0",
            effort,
          );
        },
      );
      Web.JointSlicing.set_hover(None);
    },
  ),
  test_case(
    "unpinning releases the probe under the cursor",
    `Quick,
    () => {
      let code = code_model(Web.SlicingExamples.two_sources);
      let id = var_use_id("pick", code);
      let ty = parse_typ("(+ L(Int) + R(Bool)) -> (Int, Bool)");
      let probed = put_probes(~pinned=false, [(Slicer.Syn, id, ty)], code);
      let lit = () =>
        Web.JointSlicing.highlights(
          probed.editor.state.zipper,
          probed.statics.info_map,
        )
        != [];
      use_editor(probed);
      Web.JointSlicing.set_hover(None);
      Web.JointSlicing.set_cursor(None);
      Web.JointSlicing.set_cursor(Some(id));
      check(bool, "lit under the cursor", true, lit());
      Web.JointSlicing.release([(id, Slicer.Syn)]);
      check(bool, "unlit once unpinned", false, lit());
      Web.JointSlicing.set_hover(Some((id, Slicer.Syn)));
      check(bool, "lit again on hover", true, lit());
      Web.JointSlicing.set_hover(None);
      Web.JointSlicing.set_cursor(None);
    },
  ),
  test_case(
    "errors folded away are marked on a fold, not on the code around it",
    `Quick,
    () => {
      let code = code_model(Web.SlicingExamples.all_forms);
      let m = code.statics.info_map;
      let call =
        Id.Map.to_alist(m)
        |> List.find_map(~f=((id, info)) =>
             switch (info) {
             | Info.InfoExp({
                 user_term:
                   {
                     term:
                       Ap(
                         _,
                         { term: TypAp({ term: Var("konst"), _ }, _), _ },
                         _,
                       ),
                     _,
                   },
                 _,
               }) =>
               Some(id)
             | _ => None
             }
           )
        |> Option.value_exn;
      let out = probe_slice(~focus=call, ~query=parse_typ("Int"), code);
      let info_map = out.statics.info_map;
      let measured = out.editor.syntax.measured;
      let errors = Statics.Map.error_ids(info_map);
      check(bool, "there are errors", false, errors == []);
      List.iter(
        errors,
        ~f=id => {
          let at = ErrorSites.located(~info_map, ~measured, id);
          check(
            bool,
            "at itself or on a fold",
            true,
            Option.exists(at, ~f=at =>
              Id.equal(at, id) || Id.Map.mem(measured.projectors, at)
            ),
          );
        },
      );
    },
  ),
];

let lit_cases = [
  (
    "an if outside the annotation is visible but unlit",
    "if true then 2 else ((if false then 1 else 0) : Int)",
    "1",
    ["(if false then 1 else 0) : Int", "if false then 1 else 0", "Int"],
    ["if true then 2 else ((if false then 1 else 0) : Int)"],
  ),
  (
    "a list taking an annotation apart is lit",
    "[?, 2] : [Int]",
    "?",
    ["[?, 2] : [Int]", "[?, 2]", "[Int]", "Int"],
    [],
  ),
  (
    "an unused alias and a passing let are unlit",
    "type A = Bool in let y = 2 in (1 : Int)",
    "1",
    ["1 : Int", "Int"],
    ["type A = Bool in let y = 2 in (1 : Int)", "let y = 2 in (1 : Int)"],
  ),
];

let lit_tests =
  List.map(lit_cases, ~f=((name, src, at, lit, unlit)) =>
    test_case(
      name,
      `Quick,
      () => {
        let squash = String.filter(~f=c => !Char.is_whitespace(c));
        let code = code_model(src);
        let m0 = code.statics.info_map;
        let written = (info: Info.t) =>
          switch (info) {
          | InfoExp({ user_term, _ }) =>
            Some(squash(Test_Slicing_Prelude.show_exp_src(user_term)))
          | InfoTyp({ user_term, _ }) =>
            Some(squash(Typ.pretty_print(user_term)))
          | _ => None
          };
        let bare = s =>
          String.is_prefix(s, ~prefix="(")
          && String.is_suffix(s, ~suffix=")")
            ? String.slice(s, 1, -1) : s;
        let same = (a, b) => String.equal(bare(a), bare(b));
        let ids_of = text =>
          Id.Map.fold(m0, ~init=[], ~f=(~key as _, ~data, acc) =>
            switch (written(data)) {
            | Some(w) when same(w, squash(text)) => [
                Info.id_of(data),
                ...acc,
              ]
            | _ => acc
            }
          );
        let id = List.hd_exn(ids_of(at));
        let z =
          ProbePerform.put_statics(
            id,
            [
              {
                ...TypeProj.mk(TypeProj.Expected),
                pinned: true,
              },
            ],
            code.editor.state.zipper,
          );
        let c = with_zipper(z, code);
        use_editor(c);
        Web.JointSlicing.settings :=
          {
            mode: Minimal(Min),
            monotonic: true,
          };
        let m = c.statics.info_map;
        let marked = List.map(Web.JointSlicing.highlights(z, m), ~f=fst);
        let slice =
          Option.bind(Web.JointSlicing.current(z, m), ~f=v => v.slice)
          |> Option.value_exn;
        let visible = Web.JointSlicing.shown(z, m, slice);
        let any = (ids, text) =>
          List.exists(ids_of(text), ~f=id =>
            List.mem(ids, id, ~equal=Id.equal)
          );
        List.iter(lit, ~f=t =>
          check(bool, t ++ " is lit", true, any(marked, t))
        );
        List.iter(
          unlit,
          ~f=t => {
            check(bool, t ++ " is unlit", false, any(marked, t));
            check(bool, t ++ " stays in the fold", true, any(visible, t));
          },
        );
      },
    )
  );

let error_probe_tests = [
  test_case(
    "conflicting branches and elements each get a probe of their own type",
    `Quick,
    () =>
    List.iter(
      [
        ("if ? then 1 else true", 2),
        ("case ? | 1 => 1 | 2 => true | _ => \"a\" end", 3),
        ("[1, true]", 2),
        ("case ? | 1 => (1, 2) | _ => (1, true) end", 2),
      ],
      ~f=((src, count)) => {
        let code = code_model(src);
        use_editor(code);
        let r = core_result(code);
        let id =
          info_id(code, info =>
            !List.is_empty(Web.JointSlicing.conflicting(info))
          );
        let edits = error_probes(code, id);
        check(int, src, count, List.length(edits));
        List.iter(
          edits,
          ~f=((branch, side, want)) => {
            check(bool, "its own type", true, side == Slicer.Syn);
            check(bool, "not on the parent", false, Id.equal(branch, id));
            check(
              bool,
              "asks for something",
              true,
              switch (want) {
              | Some((pinned, folds)) =>
                pinned
                && !
                     TypSlice.is_bot(
                       TypFold.query(
                         JointLive.whole(r, (branch, side)),
                         folds,
                       ),
                     )
              | None => false
              },
            );
          },
        );
        let probed = perform_statics(edits, code);
        check(
          bool,
          "again removes them",
          true,
          List.for_all(error_probes(probed, id), ~f=((_, _, want)) =>
            Option.is_none(want)
          ),
        );
      },
    )
  ),
  test_case(
    "error probes pin both sides and fold to the clash",
    `Quick,
    () => {
      let code = code_model(error_source);
      let id = error_id(code);
      let edits = error_probes(code, id);
      check(int, "both sides", 2, List.length(edits));
      check(
        bool,
        "all pinned",
        true,
        List.for_all(edits, ~f=((_, _, want)) =>
          switch (want) {
          | Some((pinned, _)) => pinned
          | None => false
          }
        ),
      );
      let probed = perform_statics(edits, code);
      check(
        int,
        "two pinned probes",
        2,
        List.length(pinned_entries(id, probed)),
      );
    },
  ),
  test_case(
    "second error probe click removes the probes",
    `Quick,
    () => {
      let code = code_model(error_source);
      let id = error_id(code);
      let probed = perform_statics(error_probes(code, id), code);
      let again = error_probes(probed, id);
      check(
        bool,
        "removal",
        true,
        List.for_all(again, ~f=((_, _, want)) => Option.is_none(want)),
      );
      let cleared = perform_statics(again, probed);
      check(int, "no probes", 0, List.length(pinned_entries(id, cleared)));
    },
  ),
  test_case(
    "error probe joint slice is the join of its solo slices",
    `Quick,
    () => {
      let code = code_model(Web.SlicingExamples.pin_parser);
      let id = only_fun_error(code);
      let probed = perform_statics(error_probes(code, id), code);
      use_editor(probed);
      switch (
        Web.JointSlicing.current(
          probed.editor.state.zipper,
          probed.statics.info_map,
        )
      ) {
      | Some({ slice: Some(joint), pinned, l, _ }) =>
        let solos =
          List.map(pinned, ~f=p => Web.JointSlicing.solo(l, p).present);
        check(
          bool,
          "joint = join of solos",
          true,
          Id.Set.equal(
            joint.present,
            List.fold(solos, ~init=Id.Set.empty, ~f=Id.Set.union),
          ),
        );
      | _ => fail("no joint slice")
      };
      ignore(slice_folds(probed));
    },
  ),
];

let shelf_items = (code: Web.CodeEditable.Model.t): list(Web.ProbeShelf.item) =>
  Web.ProbeShelf.items(
    ~edit=_ => Ui_effect.Ignore,
    ~dynamics=Dynamics.Map.empty,
    ~syntax=code.editor.syntax,
    code.editor.state.zipper,
    code.statics.info_map,
  );

let shelf_tests = [
  test_case(
    "the bar gives each probe's line, code and type",
    `Quick,
    () => {
      let code = code_model("let a = 1 in\n\nlet b = [2, 3] in\nb");
      let z =
        [int_id(3, code), int_id(1, code)]
        |> List.fold(~init=code.editor.state.zipper, ~f=(z, id) =>
             ZipperBase.add_manual(
               ~model=TypeProj.encode([TypeProj.mk(Self)]),
               id,
               Statics,
               z,
             )
           );
      let shown =
        with_zipper(z, code)
        |> shelf_items
        |> Web.ProbeShelf.in_code_order
        |> List.map(~f=(item: Web.ProbeShelf.item) =>
             (
               Option.value_map(item.place, ~default=0, ~f=p => p.line),
               item.code,
               item.glyph,
               item.typ,
             )
           );
      check(
        list(triple(int, string, string)),
        "probes",
        [(1, "1", "⇒ Int"), (3, "3", "⇒ Int")],
        List.map(shown, ~f=((line, code, glyph, typ)) =>
          (line, code, glyph ++ " " ++ typ)
        ),
      );
    },
  ),
  test_case("the bar shows long code on one line", `Quick, () =>
    check(
      string,
      "one line",
      "let a = 1 in a",
      Web.ProbeShelf.one_line("let a =\n    1 in\n  a"),
    )
  ),
  test_case(
    "the bar keeps room for the count of hidden probes",
    `Quick,
    () => {
      let fits = width =>
        Web.ProbeShelf.fitting(~width, ~more=30., [100., 200., 300.]);
      check(
        list(int),
        "chips shown",
        [3, 2, 1, 0],
        List.map([300., 299., 230., 100.], ~f=fits),
      );
    },
  ),
];

let tests = (
  "TypeSlicing.UI",
  [
    case(
      ~name="probe on component folds siblings",
      ~src="(1, 2, 3)",
      ~focus=int_id(2),
      ~query="Int",
      ~expected="(?, 2, ?)",
    ),
    case(
      ~name="shape query keeps fun body shape",
      ~src="fun (x : String) -> (1, 2)",
      ~focus=first_tuple_id,
      ~query="(?, ?)",
      ~expected="fun ? -> (?, ?)",
    ),
    case(
      ~name="instantiation query on focused branch keeps context",
      ~src=poly_case_src,
      ~focus=typap_ap_id,
      ~query="(Int, Int)",
      ~expected=
        "let pair = typfun a -> fun (x : a) -> (x, x) in case ? | ? => pair@<Int>(?) | ? => ? end",
    ),
    case(
      ~name="shape query on focused branch keeps context",
      ~src=poly_case_src,
      ~focus=typap_ap_id,
      ~query="(?, ?)",
      ~expected=
        "let pair = typfun ? -> fun ? -> (?, ?) in case ? | ? => pair@<?>(?) | ? => ? end",
    ),
    case(
      ~name="product query on argument folds applied fun",
      ~src="(fun (x : (Int, Int)) -> ?)((1, 2))",
      ~focus=first_tuple_id,
      ~query="(Int, Int)",
      ~expected="?((1, 2))",
    ),
    test_case(
      "neighbouring omitted definitions, items and arms leave one fold",
      `Quick,
      () =>
      List.iter(
        [
          ("let x, y = 1, 2 in\n3", "?\n3"),
          ("type T = Int in\n3", "?\n3"),
          ("1; 3", "? 3"),
          ("let x, y = 1, 2 in 4; type T = Int in 3", "? 3"),
        ],
        ~f=((src, expected)) => {
          let code = code_model(src);
          let out =
            probe_slice(
              ~merge=true,
              ~focus=int_id(3, code),
              ~query=parse_typ("Int"),
              code,
            );
          check(
            string,
            src,
            expected,
            out.editor.state.zipper
            |> Zipper.unselect_and_zip
            |> Printer.of_segment(
                 ~holes="?",
                 ~projector_to_segment=_ => [Piece.mk_grout(Convex)],
                 _,
               ),
          );
        },
      )
    ),
    test_case(
      "product query on selected argument",
      `Quick,
      () => {
        let code = code_model("(fun (x : (Int, Int)) -> ?)((1, 2))");
        let tuple = first_tuple_id(code);
        let code = with_zipper(select_term(tuple, code), code);
        check(
          string,
          "selected argument slice",
          "?((1, 2))",
          render_folded(
            probe_slice(~focus=tuple, ~query=parse_typ("(Int, Int)"), code),
          ),
        );
      },
    ),
    test_case(
      "selection probe survives unfold and reslice",
      `Quick,
      () => {
        let src = "fun (x : String) -> (1, 2)";
        let code = code_model(src);
        let tuple = first_tuple_id(code);
        let code = with_zipper(select_term(tuple, code), code);
        let first =
          probe_slice(~focus=tuple, ~query=parse_typ("(Int, ?)"), code);
        let folded = render_folded(first);
        check(string, "probe slice", "fun ? -> (1, ?)", folded);
        let unfolded = Web.ProgramFolds.remove_all(first).model;
        check(string, "unfold restores", src, render_folded(unfolded));
        let unfolded = with_zipper(unfolded.editor.state.zipper, unfolded);
        check(
          string,
          "reslice from pinned probe",
          folded,
          render_folded(slice_folds(unfolded)),
        );
      },
    ),
    test_case(
      "pinned probe slice stays while cursor moves",
      `Quick,
      () => {
        let code = code_model("(1, 2, 3)");
        let folded =
          probe_slice(
            ~focus=int_id(1, code),
            ~query=parse_typ("Int"),
            code,
          );
        Web.JointSlicing.cursor := Some(int_id(2, code));
        check(
          string,
          "(1, ?, ?)",
          "(1, ?, ?)",
          render_folded(slice_folds(folded)),
        );
      },
    ),
    test_case(
      "exiting slicing removes folds nested in slice folds",
      `Quick,
      () => {
        let code = code_model("1 + 2");
        let fold = seg =>
          switch (
            ProjectorPerform.init_as(~sort=Exp, ProjectorCore.Kind.Fold, seg)
          ) {
          | Some(piece) => [piece]
          | None => fail("could not fold")
          };
        let nested =
          code.editor.state.zipper |> Zipper.unselect_and_zip |> fold |> fold;
        let folded = {
          ...code,
          editor: Editor.Model.mk(Zipper.unzip(nested), ~root=Exp),
        };
        check(
          string,
          "unfolded",
          "1 + 2",
          render_folded(Web.ProgramFolds.remove_all(folded).model),
        );
      },
    ),
    test_case(
      "digit parser synthesis slice folds its branches",
      `Quick,
      () => {
        let folded =
          fold_slice(
            ~focus=var_use_id("parse_digit"),
            ~query="String -> Option(Digit)",
            Web.SlicingExamples.parse_digit,
          );
        check(bool, "folded is non-empty", true, String.length(folded) > 0);
      },
    ),
    test_case(
      "an item drawn on its own shows none of the last inspected item",
      `Quick,
      () => {
        let drawn = info =>
          Test_ImplicitQuantificationDisplay.inspect_exp(
            ~show_implicit_quantifiers=false,
            info,
          )
          |> Test_CursorInspector.text_content;
        let clash =
          Test_ImplicitQuantificationDisplay.find_exp_info(
            "let g = (fun x -> x) : Bool -> Bool in (g : Int -> Int)",
            ~f=Test_ImplicitQuantificationDisplay.is_var("g"),
          );
        let alone = drawn(clash);
        let code = code_model("let f : String -> String = fun x -> x in f");
        use_editor(code);
        Id.Map.data(code.statics.info_map)
        |> List.iter(~f=info =>
             switch (info) {
             | Info.InfoExp(_) =>
               let _ =
                 Test_CursorInspector.view_of(
                   ~inject_global=_ => Ui_effect.Ignore,
                   info,
                 );
               check(string, "the same", alone, drawn(clash));
             | _ => ()
             }
           );
      },
    ),
    test_case(
      "error probe slice keeps a folded error status",
      `Quick,
      () => {
        let code = code_model(Web.SlicingExamples.pin_parser);
        let clash = only_fun_error(code);
        let model =
          perform_statics(error_probes(code, clash), code) |> slice_folds;
        let model = with_zipper(model.editor.state.zipper, model);
        let statuses = fold_error_statuses(model);
        check(bool, "has fold projectors", true, statuses != []);
      },
    ),
  ]
  @ lit_tests
  @ error_probe_tests
  @ source_display_tests
  @ fold_all_tests
  @ shelf_tests,
);
