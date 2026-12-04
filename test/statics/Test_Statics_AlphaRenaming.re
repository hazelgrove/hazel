open Language;
open Test_Statics_Prelude;

/* Renaming binders through their uses changes no static error. Each
   generated program is printed twice, [Left] and [Right], each naming
   every binder on its own: from a pool of two names per case, so binders
   shadow each other and types meet bindings of their names made later, or
   apart. Upper-case names are shared by type variables and aliases;
   lower-case ones by values. A reference names the same binder on both
   sides, so it is only made to a binder that no later binder of its name
   shadows, on either side, where it is written.

   Not generated: modules, which modules-ii rewrites, recursive types, sums
   and constructors, and patterns other than names. */

type side =
  | Left
  | Right;

/* A program, or part of one, as printed on each side. */
type printed = side => string;

type sort =
  | Type
  | Value
  /* A `type` or `let` in its own definition, where a reference would
     make it recursive: none is made, but it shadows its name. */
  | Self;

type binder = {
  sort,
  left: string,
  right: string,
};

let name = (b: binder): printed =>
  fun
  | Left => b.left
  | Right => b.right;

let text = (s: string): printed => _ => s;

let concat = (parts: list(printed)): printed =>
  side => String.concat(List.map(parts, ~f=p => p(side)));

let upper_pool = ["A", "B"];
let lower_pool = ["x", "y"];

module Gen = QCheck.Gen;

/* A binder of [sort], named on each side from the pool of its case two
   times in three, else apart. [counter] numbers the names apart. */
let binder = (counter, sort, ~upper, rs): binder => {
  let pick = () =>
    if (Gen.int_bound(2, rs) < 2) {
      Gen.oneofl(upper ? upper_pool : lower_pool, rs);
    } else {
      incr(counter);
      (upper ? "U" : "v") ++ string_of_int(counter^);
    };
  let left = pick();
  {
    sort,
    left,
    right: pick(),
  };
};

/* [b] as it is in scope in its own definition. */
let self = (b: binder): binder => {
  ...b,
  sort: Self,
};

/* The binders in [scope] (newest first) of a sort [f] accepts that a
   reference can name: those no newer binder shares a name with, on
   either side. */
let nameable = (scope: list(binder), ~f: sort => bool): list(binder) =>
  List.filteri(scope, ~f=(i, b) =>
    f(b.sort)
    && !
         List.exists(List.take(scope, i), ~f=(newer: binder) =>
           String.equal(newer.left, b.left)
           || String.equal(newer.right, b.right)
         )
  );

let is_type =
  fun
  | Type => true
  | Value
  | Self => false;
let is_value =
  fun
  | Value => true
  | Type
  | Self => false;

/* A generator that may not apply where it is asked, as a reference with
   nothing to name. */
type choice = Stdlib.Random.State.t => option(printed);

let reference = (bs: list(binder)): choice =>
  rs =>
    switch (bs) {
    | [] => None
    | bs => Some(name(Gen.oneofl(bs, rs)))
    };

/* A name of [pool] that nothing in [scope] binds on that side, or [apart]:
   unbound on both. */
let unbound = (scope: list(binder), pool, ~apart): choice =>
  rs => {
    let free = (bound: binder => string) =>
      switch (
        List.filter(pool, ~f=n =>
          !List.exists(scope, ~f=b => String.equal(bound(b), n))
        )
      ) {
      | [] => apart
      | free => Gen.oneofl([apart, ...free], rs)
      };
    let (left, right) = (free(b => b.left), free(b => b.right));
    Some(
      fun
      | Left => left
      | Right => right,
    );
  };

/* One of [choices], or a leaf where the one picked does not apply. */
let pick = (rs, choices: list(choice), ~leaf: Gen.t(printed)): printed =>
  switch (Gen.oneofl(choices, rs, rs)) {
  | Some(p) => p
  | None => leaf(rs)
  };

let rec typ = (counter, scope, fuel, rs): printed => {
  let leaf = rs => text(Gen.oneofl(["Int", "Bool"], rs));
  let sub = (~scope=scope, rs) => typ(counter, scope, fuel / 2, rs);
  let var = reference(nameable(scope, ~f=is_type));
  let free = unbound(scope, upper_pool, ~apart="Free");
  let arrow = rs =>
    Some(
      concat([text("("), sub(rs), text(" -> "), sub(rs), text(")")]),
    );
  let poly = rs => {
    let b = binder(counter, Type, ~upper=true, rs);
    Some(
      concat([
        text("(poly "),
        name(b),
        text(" -> "),
        sub(~scope=[b, ...scope], rs),
        text(")"),
      ]),
    );
  };
  let leaves = [rs => Some(leaf(rs)), var, var, free];
  pick(rs, fuel <= 1 ? leaves : leaves @ [arrow, arrow, poly], ~leaf);
};

let rec exp = (counter, scope, fuel, rs): printed => {
  let leaf = rs => text(Gen.oneofl(["1", "true"], rs));
  let sub = (~scope=scope, rs) => exp(counter, scope, fuel / 2, rs);
  let typ = (~scope=scope, rs) => typ(counter, scope, fuel / 2, rs);
  let var = reference(nameable(scope, ~f=is_value));
  let free = unbound(scope, lower_pool, ~apart="free");
  let parens = (parts: list(printed)) =>
    Some(concat([text("(")] @ parts @ [text(")")]));
  let ascribe = rs => parens([sub(rs), text(" : "), typ(rs)]);
  let if_ = rs =>
    parens([text("if true then "), sub(rs), text(" else "), sub(rs)]);
  let ap = rs =>
    parens([text("("), sub(rs), text(")("), sub(rs), text(")")]);
  let typ_ap = rs =>
    parens([text("("), sub(rs), text(")@<"), typ(rs), text(">")]);
  /* `(` [before] [b] [after] body `)`, the body in [b]'s scope. A body
     continues its binding, so it is not shrunk as a part is: chains of
     bindings are where names are shadowed. */
  let binding = (b: binder, ~before, ~after: list(printed), rs) =>
    parens(
      [text(before), name(b)]
      @ after
      @ [exp(counter, [b, ...scope], fuel - 1, rs)],
    );
  let typfun = rs =>
    binding(
      binder(counter, Type, ~upper=true, rs),
      ~before="typfun ",
      ~after=[text(" -> ")],
      rs,
    );
  let alias = rs => {
    let b = binder(counter, Type, ~upper=true, rs);
    let def = typ(~scope=[self(b), ...scope], rs);
    binding(
      b,
      ~before="type ",
      ~after=[text(" = "), def, text(" in ")],
      rs,
    );
  };
  let let_ = rs => {
    let b = binder(counter, Value, ~upper=false, rs);
    let (t, e) = (typ(rs), sub(~scope=[self(b), ...scope], rs));
    binding(
      b,
      ~before="let ",
      ~after=[text(" : "), t, text(" = "), e, text(" in ")],
      rs,
    );
  };
  let fun_ = rs => {
    let t = typ(rs);
    binding(
      binder(counter, Value, ~upper=false, rs),
      ~before="fun (",
      ~after=[text(" : "), t, text(") -> ")],
      rs,
    );
  };
  /* `let f : (t1 -> t2) = fun (x : t1) -> e in`: f is in scope in e. */
  let let_rec = rs => {
    let f = binder(counter, Value, ~upper=false, rs);
    let x = binder(counter, Value, ~upper=false, rs);
    let (t1, t2) = (typ(rs), typ(rs));
    let e = sub(~scope=[x, f, ...scope], rs);
    binding(
      f,
      ~before="let ",
      ~after=[
        text(" : ("),
        t1,
        text(" -> "),
        t2,
        text(") = fun ("),
        name(x),
        text(" : "),
        t1,
        text(") -> "),
        e,
        text(" in "),
      ],
      rs,
    );
  };
  let leaves = [rs => Some(leaf(rs)), var, var, free];
  pick(
    rs,
    fuel <= 1
      ? leaves
      : [
        var,
        ascribe,
        if_,
        ap,
        ap,
        typ_ap,
        typfun,
        typfun,
        alias,
        alias,
        let_,
        let_,
        fun_,
        let_rec,
      ],
    ~leaf,
  );
};

let program: Gen.t(printed) =
  rs => exp(ref(0), [], 2 + Gen.int_bound(3, rs), rs);

/* The static errors on a program, each as its kind and the class of the
   term it is on, in a canonical order. */
let errors = (s: string): list(string) =>
  Id.Map.fold(
    (_, info: Info.t, acc) =>
      List.map(Info.marks_of(info), ~f=mark =>
        Cls.show(Info.cls_of(info)) ++ ": " ++ Mark.Variants.to_name(mark)
      )
      @ acc,
    statics(parse_exp(s)),
    [],
  )
  |> List.sort(~compare=String.compare);

/* About 7ms a program, so 4000 take about 27s. With type names read where
   they are used, as on dev before #2478 was fixed, it fails on every seed
   tried: an expected type is read against an alias of its name that it is
   carried under. */
let qcheck_renaming_keeps_errors =
  QCheck.Test.make(
    ~name="Renaming binders through their uses keeps static errors",
    ~count=4000,
    QCheck.make(program, ~print=p =>
      "left:  " ++ p(Left) ++ "\nright: " ++ p(Right)
    ),
    p =>
    List.equal(String.equal, errors(p(Left)), errors(p(Right)))
  );

let tests = (
  "Statics.AlphaRenaming",
  [QCheck_alcotest.to_alcotest(qcheck_renaming_keeps_errors)],
);
