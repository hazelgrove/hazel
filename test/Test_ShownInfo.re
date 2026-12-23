open Alcotest;
open Haz3lcore;
open Language;
module S = ItemSession;

/* What the editor shows of a place names what is in scope there now, also
   where the item that holds it was checked before an edit above it: an edit
   that the item does not read leaves its check, and so its infos, as they
   were (DefStatics.refresh). Compared, at each place that something is shown
   of, with the same program just loaded */

let names = (info: option(Info.t)): list(string) =>
  switch (info) {
  | Some(info) =>
    Ctx.added(Info.ctx_of(info), DefStatics.ctx0)
    |> List.map(~f=DefStatics.entry_name)
  | None => ["(no info)"]
  };

/* each place something is shown of, with the names in scope there */
let shown = (s: S.t): list((string, list(string))) => {
  let z = S.zipper(s);
  let { statics: { info_map, error_ids, warning_ids, _ }, editor, _ }: Web.CodeWithStatics.Model.t =
    s.model;
  let at = (what, ids) =>
    List.map(~f=id => (what, names(Id.Map.find(info_map, id))), ids);
  [
    ("inspector", names(Indicated.ci_of(z, info_map))),
    ("completion", names(Indicated.ci_for_completion(z, info_map))),
  ]
  @ at("probe", Id.Map.keys(CachedStatics.probe_ids_of_zipper(z)))
  @ at("projector", Id.Map.keys(editor.syntax.projectors))
  @ at("problem", error_ids @ warning_ids);
};

let row_col = (row, col): Action.t =>
  Move(
    Point(
      {
        row,
        col,
      },
      None,
    ),
  );

/* [src] with [set_up] done, then its first name written `b`, and the caret
   put at [caret]: the items below, which do not use the name, are kept. [at]:
   the place the case is about */
let is_shown =
    (~set_up: list(Action.t)=[], ~at: string, src, (row, col), ()) => {
  let s =
    S.load(~root=Sort.Exp, src)
    |> S.acts(set_up)
    |> S.acts([
         Select(
           PointToPoint((
             {
               row: 0,
               col: 4,
             },
             {
               row: 0,
               col: 5,
             },
           )),
         ),
         Paste("b"),
       ]);
  let analyzed = DefStatics.last_analyzed^;
  let s = S.acts([row_col(row, col)], s);
  let got = shown(s);
  check(
    bool,
    "the new name is seen there",
    true,
    List.exists(got, ~f=((what, names)) =>
      String.equal(what, at) && List.mem(names, "b", ~equal=String.equal)
    ),
  );
  check(
    int,
    "no item is checked again to show it",
    analyzed,
    DefStatics.last_analyzed^,
  );
  check(
    list(pair(string, list(string))),
    "as just loaded",
    shown(S.afresh(s)),
    got,
  );
};

/* [f]'s result, and how many times it ran the statics of a program */
let counted = (f: unit => 'a): ('a, int) => {
  let runs = ref(0);
  let after_calc = DefStatics.after_calc^;
  DefStatics.after_calc := Some((_, _) => incr(runs));
  Fun.protect(
    ~finally=() => DefStatics.after_calc := after_calc,
    () => {
      let a = f();
      (a, runs^);
    },
  );
};

/* With everything probed, the caret moves without another run of statics, and
   a probe placed by hand is one. */
let moves_under_probe_all = () => {
  let calculate = (~is_edited, model) =>
    counted(() =>
      Web.CodeWithStatics.Update.calculate(
        ~settings={
          ...S.settings.core,
          probe_all: true,
        },
        ~is_edited,
        ~statics_mode=is_edited ? Force : Normal,
        ~compositional=true,
        ~stitch=Fun.id,
        ~dynamics=Dynamics.Map.empty,
        ~is_dynamic_term=false,
        model,
      )
    );
  let then_ = (action, (model: Web.CodeWithStatics.Model.t, _)) =>
    Web.CodeEditable.Update.update(
      ~settings=S.settings,
      Perform(action),
      model,
    ).
      model
    |> calculate(~is_edited=false);
  let s = S.load(~root=Sort.Exp, "let a = 1 in let b = 2 in a + b");
  let loaded = calculate(~is_edited=true, s.model);
  let moved = then_(row_col(0, 9), loaded);
  check(int, "runs for a move", 0, snd(moved));
  let probed = then_(Probe(ToggleManual), moved);
  check(bool, "a run for a probe", true, snd(probed) > 0);
  check(
    int,
    "runs for a move, with a probe",
    0,
    snd(then_(row_col(0, 4), probed)),
  );
};

let tests = (
  "ShownInfo",
  [
    test_case(
      "a move with everything probed runs no statics",
      `Quick,
      moves_under_probe_all,
    ),
    test_case(
      "in a comment before an item that is not checked again",
      `Quick,
      is_shown(
        ~at="inspector",
        "let a = 1 in\n# note #\nlet x = 2 in\nx",
        (1, 3),
      ),
    ),
    test_case(
      "in the spaces before one",
      `Quick,
      is_shown(~at="inspector", "let a = 1 in\n   let x = 2 in\nx", (1, 1)),
    ),
    test_case(
      "completing what is left of the caret, in another item than what is right",
      `Quick,
      is_shown(~at="completion", "let a = 1 in\nlet x = 2 in(3)", (1, 12)),
    ),
    test_case(
      "in a module's member",
      `Quick,
      is_shown(
        ~at="inspector",
        "let a = 1 in\nmodule M = {\n  let x = 2;\n  let y = 3\n} in\n4",
        (3, 11),
      ),
    ),
    test_case(
      "at a probe away from the caret",
      `Quick,
      is_shown(
        ~set_up=[row_col(1, 9), Probe(ToggleManual)],
        ~at="probe",
        "let a = 1 in\nlet x = 2 in\n3",
        (0, 5),
      ),
    ),
    test_case(
      "at a projector away from the caret",
      `Quick,
      is_shown(
        ~set_up=[row_col(1, 9), Project(SetIndicated(Specific(Fold)))],
        ~at="projector",
        "let a = 1 in\nlet x = 2 in\n3",
        (0, 5),
      ),
    ),
    test_case(
      "in the list of problems",
      `Quick,
      is_shown(
        ~at="problem",
        "let a = 1 in\nlet x : Bool = 2 in\n3",
        (0, 5),
      ),
    ),
  ],
);
