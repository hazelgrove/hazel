open Haz3lcore;
open ExplainThisForm;
open Example;

let typfunap_exp_ex = {
  sub_id: TypFunAp,
  term: mk_example("let id : a -> a = \n fun x -> x \n in id@<Int>(1)"),
  message: "The type argument says what `a` stands for. With `Int`, `id` has the type `Int -> Int`.",
};

let typfunap2_exp_ex = {
  sub_id: TypFunAp2,
  term:
    mk_example(
      "let swap : (a, b) -> (b, a) = \n fun (x, y) -> (y, x) \n in swap@<Int, Bool>((1, true))",
    ),
  message: "The type of `swap` has two type variables, `a` and `b`. One application gives both type arguments, in the order in which the variables first appear.",
};

/* `e@<T>`, `e@<T1, T2>`: instantiating a polymorphic value. */
let typfunap_exp = (~f_id: Id.t, ~typ_ids: list(Id.t)): form => {
  let n = List.length(typ_ids);
  let exp_tabs = exp("e_poly");
  let (args_seg, arg_pieces) = typ_list("ty", n);
  {
    id: TypFunApExp,
    syntactic_form: [exp_tabs, mk_ap_exp_typ([args_seg])],
    colorings:
      [(Piece.id(exp_tabs), f_id)] @ zip_colorings(arg_pieces, typ_ids),
    expandable_id: None,
    explanation:
      Printf.sprintf(
        "Instantiates the [*polymorphic value*](%s) at %s%s.",
        Id.to_string(f_id),
        n == 1 ? "the " : "",
        links("type argument", typ_ids),
      ),
    examples: n == 1 ? [typfunap_exp_ex] : [typfunap2_exp_ex],
  };
};

let typfunaps = (~f_id: Id.t, ~typ_ids: list(Id.t)): group =>
  singleton(typfunap_exp(~f_id, ~typ_ids));
