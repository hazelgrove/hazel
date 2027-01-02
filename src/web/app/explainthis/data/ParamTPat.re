open Haz3lcore;
open Example;
open ExplainThisForm;

/* `T(a, b)` at the head of a type alias. */
let param_tpat = (~head_id: Id.t, ~param_ids: list(Id.t)): form => {
  let n = List.length(param_ids);
  let head = tpat("T");
  let (params_seg, param_pieces) = tpat_list("a", n);
  {
    id: ParamTPat,
    syntactic_form: [head, mk_ap_tpat([params_seg])],
    colorings:
      [(Piece.id(head), head_id)] @ zip_colorings(param_pieces, param_ids),
    expandable_id: None,
    explanation:
      Printf.sprintf(
        "Names parameterized type [*T*](%s) with %s (applied as `T(%s)`).",
        Id.to_string(head_id),
        links("parameter", param_ids),
        n == 1
          ? "X"
          : String.concat(
              ~sep=", ",
              List.init(n, ~f=i => Printf.sprintf("X%d", i + 1)),
            ),
      ),
    examples: [],
  };
};

let param_tpats = (~head_id: Id.t, ~param_ids: list(Id.t)): group =>
  singleton(param_tpat(~head_id, ~param_ids));
