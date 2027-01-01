/* Test_ExplainThis sweeps every specificity level of the groups in
   its corpus. These are the remaining factories in explainthis/data,
   including both uses of ApFunc (curried and ordinary share an id). */
open Web;
open ExplainThisForm;
let other_groups = () => {
  let id = Haz3lcore.Id.mk;
  let ids = [id(), id()];
  [
    AppExp.conaps(~name="x", ~x_id=id(), ~arg_id=id()),
    AppExp.livelitaps(~x_id=id(), ~arg_id=id()),
    AppPat.curried_funaps(~x_id=id(), ~arg_ids=ids),
    AppPat.conaps(~x_id=id(), ~arg_id=id()),
    AppPat.funaps(~x_id=id(), ~arg_id=id()),
    Simple.to_group(FilterExp.filter_pause(~p_id=id(), ~body_id=id())),
    Simple.to_group(FilterExp.filter_eval(~p_id=id(), ~body_id=id())),
    Simple.to_group(FilterExp.filter_hide(~p_id=id(), ~body_id=id())),
    Simple.to_group(FilterExp.filter_debug(~p_id=id(), ~body_id=id())),
    Simple.to_group(FixFExp.single(~pat_id=id(), ~body_id=id())),
    ForallExp.forall(~pat_id=id(), ~body_id=id()),
    FunctionExp.functions_empty_hole(~pat_id=id(), ~body_id=id()),
    FunctionExp.functions_multi_hole(~pat_id=id(), ~body_id=id()),
    FunctionExp.functions_sint(~pat_id=id(), ~body_id=id(), ~i=2),
    FunctionExp.functions_float(~pat_id=id(), ~body_id=id(), ~f=1.5),
    FunctionExp.functions_bool(~pat_id=id(), ~body_id=id(), ~b=true),
    FunctionExp.functions_str(~pat_id=id(), ~body_id=id(), ~s="x"),
    FunctionExp.functions_triv(~pat_id=id(), ~body_id=id()),
    FunctionExp.functions_listnil(~pat_id=id(), ~body_id=id()),
    FunctionExp.functions_listlit(~pat_id=id(), ~body_id=id(), ~n=2),
    FunctionExp.functions_tuple(~pat_id=id(), ~body_id=id(), ~n=2),
    FunctionExp.functions_ctr(~pat_id=id(), ~body_id=id(), ~name="x"),
    FunctionExp.functions_ap(
      ~con_id=id(),
      ~arg_id=id(),
      ~pat_id=id(),
      ~body_id=id(),
    ),
    HintedTestExp.tests(~hint_id=id(), ~body_id=id()),
    HoleExp.multi_hole_exps,
    HolePat.empty_hole,
    HolePat.multi_hole,
    HoleTPat.empty_hole_tpats,
    HoleTPat.multi_hole_tpats,
    HoleTyp.empty_hole,
    HoleTyp.multi_hole,
    LetExp.lets_curried_funap(
      ~def_id=id(),
      ~x_id=id(),
      ~arg_ids=ids,
      ~pat_id=id(),
    ),
    LetExp.lets_emptyhole(~def_id=id(), ~pat_id=id()),
    LetExp.lets_multihole(~def_id=id(), ~pat_id=id()),
    LetExp.lets_wild(~def_id=id(), ~pat_id=id(), ~body_id=id()),
    LetExp.lets_int(
      ~def_id=id(),
      ~pat_id=id(),
      ~i=Util.Bigint.of_int(1),
      ~body_id=id(),
    ),
    LetExp.lets_sint(~def_id=id(), ~pat_id=id(), ~i=2, ~body_id=id()),
    LetExp.lets_float(~def_id=id(), ~pat_id=id(), ~f=1.5, ~body_id=id()),
    LetExp.lets_bool(~def_id=id(), ~pat_id=id(), ~b=true, ~body_id=id()),
    LetExp.lets_str(~def_id=id(), ~pat_id=id(), ~s="x", ~body_id=id()),
    LetExp.lets_triv(~def_id=id(), ~pat_id=id(), ~body_id=id()),
    LetExp.lets_listlit(~def_id=id(), ~pat_id=id(), ~n=2),
    LetExp.lets_listnil(~def_id=id(), ~pat_id=id(), ~body_id=id()),
    LetExp.lets_tuple3(
      ~def_id=id(),
      ~pat1_id=id(),
      ~pat2_id=id(),
      ~pat3_id=id(),
      ~pat_id=id(),
      ~n=3,
    ),
    LetExp.lets_ctr(~def_id=id(), ~pat_id=id(), ~name="x", ~body_id=id()),
    LetExp.lets_conap(~def_id=id(), ~x_id=id(), ~arg_id=id(), ~pat_id=id()),
    LetExp.lets_funap(~def_id=id(), ~x_id=id(), ~arg_id=id(), ~pat_id=id()),
    ListPat.listlit(~n=2),
    ListPat.listnil,
    OpExp.int_un_minus(~exp_id=id()),
    OpExp.int_minus(~left_id=id(), ~right_id=id()),
    OpExp.int_divide(~left_id=id(), ~right_id=id()),
    OpExp.int_less_than(~left_id=id(), ~right_id=id()),
    OpExp.int_less_than_equal(~left_id=id(), ~right_id=id()),
    OpExp.int_greater_than(~left_id=id(), ~right_id=id()),
    OpExp.int_greater_than_equal(~left_id=id(), ~right_id=id()),
    OpExp.float_plus(~left_id=id(), ~right_id=id()),
    OpExp.float_minus(~left_id=id(), ~right_id=id()),
    OpExp.float_times(~left_id=id(), ~right_id=id()),
    OpExp.float_power(~left_id=id(), ~right_id=id()),
    OpExp.float_divide(~left_id=id(), ~right_id=id()),
    OpExp.float_less_than(~left_id=id(), ~right_id=id()),
    OpExp.float_less_than_equal(~left_id=id(), ~right_id=id()),
    OpExp.float_greater_than(~left_id=id(), ~right_id=id()),
    OpExp.float_greater_than_equal(~left_id=id(), ~right_id=id()),
    OpExp.float_equal(~left_id=id(), ~right_id=id()),
    OpExp.float_not_equal(~left_id=id(), ~right_id=id()),
    OpExp.bool_and(~left_id=id(), ~right_id=id()),
    OpExp.bool_or(~left_id=id(), ~right_id=id()),
    OpExp.string_concat(~left_id=id(), ~right_id=id()),
    OpExp.poly_equal(~left_id=id(), ~right_id=id()),
    OpExp.poly_not_equal(~left_id=id(), ~right_id=id()),
    /* The kind of a recursive type and the number of type arguments
       select different examples. The corpus has the multi-argument call. */
    RecTyp.rec_(~tpat_id=id(), ~tbody_id=id(), ~kind=Type),
    RecTyp.rec_(~tpat_id=id(), ~tbody_id=id(), ~kind=Arrow([Type], Type)),
    TypAppExp.typfunaps(~f_id=id(), ~typ_ids=[id()]),
    Simple.to_group(SigTypeAbstractDecl.single),
    SumTyp.labelled_sum_typs,
    SumTyp.sum_typ_nullary_constructor_defs("x"),
    TerminalExp.sint_exps(2),
    TerminalExp.nat_exps(Util.Bigint.of_int(1)),
    TerminalExp.float_exps(1.5),
    TerminalExp.string_exps("x"),
    TerminalExp.livelit_name_exps("x"),
    TerminalExp.ctr("x"),
    TerminalPat.sintlit(2),
    TerminalPat.floatlit(1.5),
    TerminalPat.boollit(true),
    TerminalPat.strlit("x"),
    TerminalPat.triv,
    TerminalPat.ctr("x"),
    TerminalTyp.sint,
    TerminalTyp.nat,
    TerminalTyp.float,
    TerminalTyp.str,
    TerminalTyp.void,
    TheoremExp.tests(~name_id=id(), ~thm_id=id(), ~body_id=id()),
    TupleExp.tuple_extensions(~x_id=id(), ~y_id=id()),
    TupleTyp.tuple(~n=2),
    TupleTyp.tuple0,
    TupleTyp.tuple3(~elem1_id=id(), ~elem2_id=id(), ~elem3_id=id(), ~n=3),
    UndefinedExp.undefined_exps,
    Simple.to_group(UseExp.single(~typ_id=id(), ~body_id=id())),
    DrvExplainThis.premise_mismatch,
  ];
};

let visit = (~globals, check) => {
  let examples = Hash_set.Poly.create();
  let form = (group_id, form: form) => {
    check(form.syntactic_form);
    List.iter(
      form.examples,
      ~f=ex => {
        let seg = Lazy.force(ex.term);
        if (List.is_empty(seg)) {
          Alcotest.fail("Empty example " ++ show_example_id(ex.sub_id));
        };
        Hash_set.add(examples, (ex.sub_id, ex.message));
        check(seg);
      },
    );
    /* Draw the embedded cells too, including their evaluated results. */
    ignore(
      ExplainThis.example_view(
        ~globals,
        ~inject=_ => Ui_effect.Ignore,
        ~group_id,
        ~form_id=form.id,
        ~examples=form.examples,
        ~model=ExplainThisModel.init,
      ),
    );
  };
  let menu = List.iter(~f=((_, seg)) => check(seg));
  Test_ExplainThis.over_corpus_docs((_, d) => [d])
  |> List.iter(~f=(d: ExplainThis.doc) => {
       menu(d.options);
       form(d.group.id, d.form);
     });
  List.iter(
    other_groups(),
    ~f=group => {
      let (_, options) =
        ExplainThisModel.get_form_and_options(group, ExplainThisModel.init);
      menu(options);
      List.iter(group.forms, ~f=form(group.id));
    },
  );
  /* Two integer let examples even share their id and message. This
     count guards coverage only. Check every occurrence above. */
  Alcotest.(check(bool))(
    "at least 155 distinct example descriptions",
    true,
    Hash_set.length(examples) >= 155,
  );
};
