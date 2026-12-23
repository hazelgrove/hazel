open Haz3lcore;
open Language;
open Poly;

/* The known bugs of per-item statics that random and exhaustive edits meet:
   which of them left an info stale. The properties go on without these, one
   line each in [name]; Test_PerItemLaw has the smallest example of each as a
   known bug */

type bug =
  | Nested_function;

let name =
  fun
  | Nested_function => "a function's binder inside a pattern, as in `let (y, f(x)) = ...`: the unused variable's warning is not on the binder too (fun_wrapper_ids looks at the whole pattern only)";

/* whether [e] has a function's binder that is not a `let`'s whole pattern */
let nested_function = (e: Exp.t): bool => {
  let found = ref(false);
  let rec is_ap = (p: Pat.t) =>
    switch (p.term) {
    | Ap(_) => true
    | Asc(p, _) => is_ap(p)
    | _ => false
    };
  let rec names_one = (p: Pat.t) =>
    switch (p.term) {
    | Var(_) => true
    | Ap(f, _) => names_one(f)
    | _ => false
    };
  let f_pat = (cont, p: Pat.t) => {
    switch (p.term) {
    | Ap(f, _) when !names_one(f) => found := true
    | Tuple(ps)
    | ListLit(ps) when List.exists(~f=is_ap, ps) => found := true
    | Parens(p)
    | TupLabel(_, p) when is_ap(p) => found := true
    | Cons(p, q) when is_ap(p) || is_ap(q) => found := true
    /* an ascription is the whole pattern's; the rest hold no pattern */
    | _ => ()
    };
    cont(p);
  };
  ignore(Exp.map_term(~f_pat, e));
  found^;
};

/* the bugs that explain every difference of [r] ([t]'s), or the first
   infos none does */
let explain =
    (t: DefStatics.t, r: LayerCheck.statics): Result.t(list(bug), string) => {
  let is_warning = ((layer, _)) => layer == LayerCheck.Warnings;
  let nested =
    List.exists(~f=is_warning, r.diffs) && nested_function(t.term);
  let (diffs, at) =
    nested
      ? (
        List.filter(~f=d => !is_warning(d), r.diffs),
        List.filter(~f=d => !is_warning(d), r.at),
      )
      : (r.diffs, r.at);
  switch (at) {
  | [(_, id), ..._] =>
    Error(
      switch (Id.Map.find(r.whole, id)) {
      | Some(i) => Cls.show(Info.cls_of(i))
      | None => Id.str8(id)
      },
    )
  | [] when diffs != [] => Error("only what items add up to")
  | [] => Ok(nested ? [Nested_function] : [])
  };
};
