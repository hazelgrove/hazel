/* Equality of normalized types for preservation tests. Rec binders become
   graph back-edges; comparing finite graphs permits unfolding without a fuel
   limit. A cycle with no constructor equals only another such cycle, not ?. */
open Language;

type binding =
  | Recursive(int)
  /* Of a `poly` or an `abs`, which binder. */
  | Universal(int, int);
type node =
  | Link(int)
  | Leaf(Typ.t)
  | Shape(string, list(int))
  | Unordered(list(int))
  /* A `poly` or an `abs`, by its name, and whether each binder names a
     variable. */
  | Forall(string, list(bool), int)
  | Bound(int, int);

let graph = ty => {
  let nodes = Stdlib.Hashtbl.create(32);
  let next = ref(0);
  let alloc = () => {
    let id = next^;
    next := id + 1;
    id;
  };
  let put = node => {
    let id = alloc();
    Stdlib.Hashtbl.add(nodes, id, node);
    id;
  };
  let labelled = (l: Label.t) =>
    switch (l.term) {
    | Label(name) => "label " ++ name
    | Many(_) => "label hole"
    | ExplicitNonlabel => "no label"
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => "label hole"
    };
  let rec build = (env, ty: Typ.t) => {
    let sub = build(env);
    let bind = (tp, binding) =>
      switch (TPat.tyvar_of_utpat(tp)) {
      | Some(n) => [(n, binding), ...env]
      | None => env
      };
    /* A name is the last binder's of it: `poly (x, y, x) -> x` is
       `poly (z, y, x) -> x`. */
    let forall = (former, tp, body) => {
      let id = alloc();
      let names = List.map(TPat.binders_of(tp), ~f=TPat.tyvar_of_utpat);
      let env =
        List.foldi(names, ~init=env, ~f=(i, env, name) =>
          switch (name) {
          | Some(n) => [(n, Universal(id, i)), ...env]
          | None => env
          }
        );
      let body = build(env, body);
      Stdlib.Hashtbl.add(
        nodes,
        id,
        Forall(former, List.map(names, ~f=Option.is_some), body),
      );
      id;
    };
    switch (ty.term) {
    | Rec(tp, body) =>
      let id = alloc();
      let body = build(bind(tp, Recursive(id)), body);
      Stdlib.Hashtbl.add(nodes, id, Link(body));
      id;
    | Poly(tp, body) => forall("poly", tp, body)
    | TypAbs(tp, body) => forall("abs", tp, body)
    | TypParamAp(f, arg) =>
      put(Shape("type application", [sub(f), sub(arg)]))
    | TypTuple(ts) => put(Shape("type tuple", List.map(ts, ~f=sub)))
    | Var(n) =>
      switch (List.Assoc.find(env, n, ~equal=TyVar.equal)) {
      | Some(Recursive(id)) => put(Link(id))
      | Some(Universal(id, i)) => put(Bound(id, i))
      | None => put(Leaf(ty))
      }
    | Parens(t)
    | Projector(_, t) => sub(t)
    | List(t) => put(Shape("list", [sub(t)]))
    | Arrow(a, b) => put(Shape("arrow", [sub(a), sub(b)]))
    | Prod(entries) =>
      put(
        Shape(
          "product",
          List.map(entries, ~f=entry =>
            switch (entry) {
            | Labeled(_, l, t) => put(Shape(labelled(l), [sub(t)]))
            | Unlabeled(t) => sub(t)
            }
          ),
        ),
      )
    | ProdProjection(t, l) =>
      put(Shape("projection of " ++ labelled(l), [sub(t)]))
    | ProdExtension(a, b) => put(Shape("extension", [sub(a), sub(b)]))
    | Sum(variants) =>
      put(
        Unordered(
          List.map(variants, ~f=v =>
            switch (v) {
            | ConstructorMap.Variant(name, _, arg) =>
              put(
                Shape(
                  "variant:" ++ name,
                  Option.to_list(Option.map(arg, ~f=sub)),
                ),
              )
            | BadEntry(t) => put(Shape("bad entry", [sub(t)]))
            }
          ),
        ),
      )
    | Sig(s) =>
      /* A member read on its own has the definitions of others in it, which may
         be applied: `y(Int)` where `type y(a) = [a]`. */
      let normal = Typ.normalize(Ctx.empty);
      let members =
        Typ.sig_members(s)
        |> List.map(~f=(m: Sig.member) =>
             switch (m) {
             | Val(n, t) => ("value:" ++ n, Some(normal(t)))
             | TypeManifest(n, t) => ("type:" ++ n, Some(normal(t)))
             | TypeAbstract(n, ps) => (
                 "hidden:" ++ n ++ "/" ++ Int.to_string(List.length(ps)),
                 None,
               )
             }
           )
        |> List.sort(~compare=((a, _), (b, _)) => String.compare(a, b));
      put(
        Shape(
          Sig.has_hole_item(Sig.items(s))
            ? "signature with hole" : "signature",
          List.map(members, ~f=((name, t)) =>
            put(Shape(name, List.map(Option.to_list(t), ~f=sub)))
          ),
        ),
      );
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Deferral
    | Label(_)
    | Path(_)
    | TypeMember(_) => put(Leaf(ty))
    };
  };
  let root = build([], ty);
  let head = id => {
    let rec follow = (seen, id) =>
      if (List.mem(seen, id, ~equal=Int.equal)) {
        None;
      } else {
        switch (Stdlib.Hashtbl.find(nodes, id)) {
        | Link(next) => follow([id, ...seen], next)
        | node => Some((id, node))
        };
      };
    follow([], id);
  };
  (root, head);
};

let equal = (a, b) => {
  let (a, head_a) = graph(a);
  let (b, head_b) = graph(b);
  let same_bindings =
    List.equal((a, b) =>
      Int.equal(fst(a), fst(b)) && Int.equal(snd(a), snd(b))
    );
  let rec go = (seen, bindings, a, b) =>
    switch (head_a(a), head_b(b)) {
    | (None, None) => true
    | (Some((a, na)), Some((b, nb))) =>
      if (List.exists(seen, ~f=((x, y, bs)) =>
            Int.equal(a, x)
            && Int.equal(b, y)
            && same_bindings(bindings, bs)
          )) {
        true;
      } else {
        let seen = [(a, b, bindings), ...seen];
        switch (na, nb) {
        | (Leaf(a), Leaf(b)) => Typ.fast_equal(a, b)
        | (Bound(x, i), Bound(y, j)) =>
          Int.equal(i, j)
          && Option.equal(
               Int.equal,
               List.Assoc.find(bindings, x, ~equal=Int.equal),
               Some(y),
             )
        | (Shape(x, xs), Shape(y, ys)) =>
          String.equal(x, y) && List.equal(go(seen, bindings), xs, ys)
        | (Unordered(xs), Unordered(ys)) =>
          let rec remove_match = (x, ys) =>
            switch (ys) {
            | [] => None
            | [y, ...rest] =>
              go(seen, bindings, x, y)
                ? Some(rest)
                : Option.map(remove_match(x, rest), ~f=rest => [y, ...rest])
            };
          let rec match_all = (xs, ys) =>
            switch (xs) {
            | [] => List.is_empty(ys)
            | [x, ...rest] =>
              Option.value_map(remove_match(x, ys), ~default=false, ~f=ys =>
                match_all(rest, ys)
              )
            };
          match_all(xs, ys);
        | (Forall(former_a, named_a, x), Forall(former_b, named_b, y)) =>
          String.equal(former_a, former_b)
          && List.equal(Bool.equal, named_a, named_b)
          && {
            let bindings =
              [
                (a, b),
                ...List.filter(bindings, ~f=((x, y)) =>
                     !Int.equal(a, x) && !Int.equal(b, y)
                   ),
              ]
              |> List.sort(~compare=((a, _), (b, _)) => Int.compare(a, b));
            go(seen, bindings, x, y);
          }
        | _ => false
        };
      }
    | _ => false
    };
  go([], [], a, b);
};
