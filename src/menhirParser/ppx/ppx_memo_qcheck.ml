(* Each derived gen_*_sized builds generators for all of its children.
   Share these by sort and fuel inside the recursive group: memoizing just
   the entry points would still build an exponential closure tree on the
   first draw. Only the generator depends on fuel alone; every draw still
   uses the caller's random state and size budget. *)
open Ppxlib
open Ast_builder.Default

let share binding =
  let loc = binding.pvb_loc in
  let cache = gen_symbol ~prefix:"by_fuel" () in
  let call = [%expr fun n -> Lazy.force [%e evar ~loc cache] n] in
  let memo =
    [%expr
      lazy (Core.Memo.general ~hashable:Core.Int.hashable [%e binding.pvb_expr])]
  in
  [
    { binding with pvb_expr = call };
    value_binding ~loc ~pat:(pvar ~loc cache) ~expr:memo;
  ]

let derive ~ctxt declarations =
  let loc = Expansion_context.Deriver.derived_item_loc ctxt in
  match Ppx_deriving_qcheck.derive_arbs ~loc declarations with
  | { pstr_desc = Pstr_value (Recursive, generators); _ } :: rest ->
      pstr_value ~loc Recursive (List.concat_map share generators) :: rest
  | _ -> Location.raise_errorf ~loc "memo_qcheck needs recursive generators"

let () =
  Deriving.add "memo_qcheck"
    ~str_type_decl:(Deriving.Generator.V2.make_noarg derive)
  |> Deriving.ignore
