open Haz3lcore;
open Language;
open Poly;

/* The known bugs of per-item statics that random and exhaustive edits meet:
   which of them left an info stale. The properties go on without these, one
   line each in [name]; Test_PerItemLaw has the smallest example of each as a
   known bug */

type bug =
  | Moved_binder
  | Operator
  | Hole_ids
  | Nested_function;

let name =
  fun
  | Moved_binder => "an id that goes from one item to another, as a name does when its `let` comes apart: its info is dropped (step_chain's owners arm doesn't ask `claimed`)"
  | Operator => "an unknown operator typed between two operands: the item keeps its elaboration as a sequence (head_equal doesn't compare a multi-hole's lexeme)"
  | Hole_ids => "an undo gives a multi-hole's second join a new id: the item, kept by its first, has no info at the new one (head_equal doesn't compare the item's own ids)"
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

let rec all_items = (items: list(DefStatics.item)) =>
  List.concat_map(items, ~f=it => [it, ...all_items(it.d_members)]);

/* the bugs that explain every difference of [r] ([t]'s), or the first
   infos none does. In an unfinished program ([apart]) a form comes apart
   and any part of one can become an item's, not only a name */
let explain =
    (~apart=false, t: DefStatics.t, r: LayerCheck.statics)
    : Result.t(list(bug), string) => {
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
  let bugs = ref(nested ? [Nested_function] : []);
  let left = ref(List.map(~f=snd, at));
  let excuse = (bug, ~also=_ => false, f) =>
    if (List.exists(left^, ~f)) {
      bugs := [bug, ...bugs^];
      left := List.filter(left^, ~f=id => !f(id) && !also(id));
    };
  let all = all_items(t.items);
  /* the item is reused, node and all: its operator is the whole program's */
  let kept_operator = (it: DefStatics.item) =>
    Id.Map.existsi(it.d_map, ~f=(~key as id, ~data as mine) =>
      switch (mine, Id.Map.find(r.whole, id)) {
      | (
          Info.InfoExp({ user_term: a, _ }),
          Some(InfoExp({ user_term: { term: MultiHole(_), _ } as b, _ })),
        ) =>
        a.annotation.lexeme != b.annotation.lexeme
      | _ => false
      }
    );
  let by_operator = List.filter(all, ~f=kept_operator);
  excuse(Operator, id =>
    List.exists(by_operator, ~f=it => Id.Map.mem(it.d_map, id))
  );
  let lost = id => !Id.Map.mem(t.merged, id);
  /* an id an item has, whose info merging lost */
  let dropped = id =>
    lost(id)
    && List.exists(all, ~f=it =>
         Id.equal(it.d_id, id) || apart && Id.Map.mem(it.d_map, id)
       );
  /* what is below it has lost an ancestor */
  let orphan = id =>
    List.for_all(r.at, ~f=((layer, id')) =>
      !Id.equal(id, id') || layer == LayerCheck.Infos
    )
    && (
      switch (Id.Map.find(r.whole, id)) {
      | Some(i) => List.exists(Info.ancestors_of(i), ~f=dropped)
      | None => false
      }
    );
  excuse(Moved_binder, ~also=orphan, dropped);
  /* an id of an item's own that the item was kept without */
  let unkept = id =>
    lost(id)
    && (
      switch (Id.Map.find(r.whole, id)) {
      | Some(InfoExp({ user_term, _ })) =>
        let own = IdTagged.ids(user_term);
        List.exists(all, ~f=it =>
          List.mem(own, it.d_id, ~equal=Id.equal)
          && !List.mem(IdTagged.ids(it.d_node), id, ~equal=Id.equal)
        );
      | _ => false
      }
    );
  excuse(Hole_ids, unkept);
  /* an item's root info says what the program below it is */
  let is_root = id => List.exists(all, ~f=it => Id.equal(it.d_id, id));
  switch (bugs^, List.filter(left^, ~f=id => bugs^ == [] || !is_root(id))) {
  | (_, [id, ..._]) =>
    Error(
      switch (Id.Map.find(r.whole, id)) {
      | Some(i) => Cls.show(Info.cls_of(i))
      | None => Id.str8(id)
      },
    )
  | ([], []) when diffs != [] => Error("only what items add up to")
  | (bugs, []) => Ok(List.dedup_and_sort(~compare=Poly.compare, bugs))
  };
};
