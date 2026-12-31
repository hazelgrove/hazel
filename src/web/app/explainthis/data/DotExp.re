open Haz3lcore;
open Language;
open ExplainThisForm;
open Example;

let dot_example_1 = {
  sub_id: Dot1,
  term: mk_example("(x=1, 4, y=2).x"),
  message: "Retrieves the element in the tuple associated with the label 'x', which in this example is 1.",
};

let dot_example_2 = {
  sub_id: Dot2,
  term: mk_example("[(x=1, y=2), (x=3, y=4)].x"),
  message: "Broadcasts the label 'x' across the list of labeled tuples, retrieving [1, 3] in this example.",
};

let tup = Var("e") |> Exp.fresh;
let lab: TermBase.Label.t =
  IdTagged.fresh(Grammar.Label("label"): TermBase.label_term);

let dot_coloring_ids = (~tup_id: Id.t, ~lab_id: Id.t): list((Id.t, Id.t)) => {
  [(Exp.rep_id(tup), tup_id), (Label.rep_id(lab), lab_id)];
};
let syntactic_form: Exp.t = Dot(tup, lab) |> Exp.fresh;

let dot_exp_segment =
  ExpToSegment.(
    exp_to_segment(
      ~ctx=in_scope_everywhere,
      ~settings=Settings.of_core(~inline=true, CoreSettings.on),
      syntactic_form,
    )
  );

let dot_exp_form = (~lab_id: Id.t, ~tup_id: Id.t): form => {
  id: DotExp,
  syntactic_form: dot_exp_segment,
  colorings: dot_coloring_ids(~tup_id, ~lab_id),
  expandable_id: None,
  explanation:
    sprintf(
      "The [*label*](%s) is being projected from the [*tuple*](%s).",
      Id.to_string(lab_id),
      Id.to_string(tup_id),
    ),
  examples: [dot_example_1, dot_example_2],
};

let dot_exp = (~lab_id: Id.t, ~tup_id: Id.t): group =>
  singleton(dot_exp_form(~lab_id, ~tup_id));

let fields = (~lab_id, ~tup_id) => {
  let names = IdTagged.FreshGrammar.Label.[label("a"), label("b")];
  let labels: Label.t = IdTagged.fresh(Grammar.Many(names));
  let form = dot_exp_form(~lab_id, ~tup_id);
  singleton({
    ...form,
    syntactic_form:
      ExpToSegment.(
        exp_to_segment(
          ~ctx=in_scope_everywhere,
          ~settings=Settings.of_core(~inline=true, CoreSettings.on),
          Exp.fresh(Dot(tup, labels)),
        )
      ),
    colorings: [
      (Exp.rep_id(tup), tup_id),
      ...List.map([labels, ...names], ~f=l => (Label.rep_id(l), lab_id)),
    ],
    explanation: "Select these fields in the order written, keeping their labels. On a table, select them from each row.",
    examples: [
      {
        sub_id: Dot1,
        term: mk_example("(a=1,b=2,c=3).(b,a)"),
        message: "The result is (b=2, a=1).",
      },
      {
        sub_id: Dot2,
        term: mk_example("[(a=1,b=2),(a=3,b=4)].(b)"),
        message: "The result is [(b=2), (b=4)].",
      },
    ],
  });
};

let module_ = Var("M") |> Exp.fresh;
let member: Language.Label.t =
  IdTagged.fresh(Grammar.Label("x"): TermBase.label_term);
let module_dot_form: Exp.t = Dot(module_, member) |> Exp.fresh;

let module_dot_segment =
  ExpToSegment.(
    exp_to_segment(
      ~ctx=in_scope_everywhere,
      ~settings=Settings.of_core(~inline=true, CoreSettings.on),
      module_dot_form,
    )
  );

let module_dot_exp = (~member_id: Id.t, ~module_id: Id.t): group =>
  singleton({
    id: ModuleDotExp,
    syntactic_form: module_dot_segment,
    colorings: [
      (Exp.rep_id(module_), module_id),
      (Label.rep_id(member), member_id),
    ],
    expandable_id: None,
    explanation:
      sprintf(
        "Reads the [*member*](%s) of the [*module*](%s).",
        Id.to_string(member_id),
        Id.to_string(module_id),
      ),
    examples: [
      {
        sub_id: ModuleDotExp1,
        term: mk_example("module M = { let x = 1; let y = 2 } in M.x + M.y"),
        message: "M.x reads M's member x, which is 1, and M.y its member y, which is 2.",
      },
    ],
  });
