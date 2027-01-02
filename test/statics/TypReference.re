/* A type is the tree it unrolls to. Only closed types are substituted, so nothing
   is captured; the variables of a `poly` become constants. Goals are pairs of
   closed types, each looked at once. No: a path leads to two different formers.
   Yes: no pair that can come up does. Open: too many pairs, or a type too large,
   as the arguments grow. */
type t =
  | Hole
  | Base(string)
  | Const(int)
  | Var(string)
  | List(t)
  | Prod(list(t))
  | Sum(list((string, option(t))))
  | Poly(list(string), t)
  | Abs(list(string), t)
  | App(t, list(t))
  | Rec(string, t);
type verdict =
  | Yes
  | No
  | Open;
exception Loop;

let map = f =>
  fun
  | (Hole | Base(_) | Const(_) | Var(_)) as t => t
  | List(t) => List(f(t))
  | Prod(ts) => Prod(List.map(ts, ~f))
  | Sum(cs) => Sum(List.map(cs, ~f=((c, t)) => (c, Option.map(t, ~f))))
  | Poly(xs, t) => Poly(xs, f(t))
  | Abs(xs, t) => Abs(xs, f(t))
  | App(g, ts) => App(f(g), List.map(ts, ~f))
  | Rec(x, t) => Rec(x, f(t));

let rec subst = (env, t) => {
  let but = xs =>
    List.filter(env, ~f=((x, _)) => !List.mem(xs, x, ~equal=String.equal));
  switch (t) {
  | Var(x) =>
    Option.value(List.Assoc.find(env, x, ~equal=String.equal), ~default=t)
  | Poly(xs, _)
  | Abs(xs, _) => map(subst(but(xs)), t)
  | Rec(x, _) => map(subst(but([x])), t)
  /* No other form binds a variable. */
  | _ => map(subst(env), t)
  };
};

let rec head = (~fuel=200, t) =>
  switch (t) {
  | _ when fuel == 0 => raise(Loop)
  | Rec(x, body) => head(~fuel=fuel - 1, subst([(x, t)], body))
  | App(f, args) =>
    switch (head(~fuel=fuel - 1, f)) {
    | Abs(xs, body) =>
      head(~fuel=fuel - 1, subst(List.zip_exn(xs, args), body))
    /* A hole, applied: no other type is, if well kinded. */
    | _ => Hole
    }
  /* Any other form is its own head. */
  | _ => t
  };

/* Constants are numbered as they come: what they are called says nothing. */
let renumber = goal => {
  let seen = Hashtbl.Poly.create();
  let rec go =
    fun
    | Const(n) =>
      Const(
        Hashtbl.find_or_add(seen, n, ~default=() => Hashtbl.length(seen)),
      )
    | t => map(go, t);
  let (a, b) = goal;
  let a = go(a);
  let b = go(b);
  ((a, b), Hashtbl.length(seen));
};

/* Counted no further than [limit]. */
let is_large = (~limit, t) => {
  let left = ref(limit);
  let rec go = t => {
    decr(left);
    left^ < 0
    || {
      let large = ref(false);
      ignore(
        map(
          t => {
            large := large^ || go(t);
            t;
          },
          t,
        ),
      );
      large^;
    };
  };
  go(t);
};

/* What two heads come down to, None if they differ. [precise]: whether the first
   says all that the second does, and not only nothing else. */
let step = (~precise, (a, b), next) =>
  switch (a, b) {
  | (_, Hole) => Some([])
  | (Hole, _) => precise ? None : Some([])
  | (Base(x), Base(y)) => String.equal(x, y) ? Some([]) : None
  | (Const(x), Const(y)) => x == y ? Some([]) : None
  | (List(x), List(y)) => Some([(x, y)])
  | (Prod(xs), Prod(ys)) =>
    List.zip(xs, ys)
    |> List.Or_unequal_lengths.(
         (
           fun
           | Ok(l) => Some(l)
           | Unequal_lengths => None
         )
       )
  | (Sum(xs), Sum(ys)) when List.length(xs) == List.length(ys) =>
    List.map(xs, ~f=((c, x)) =>
      switch (x, List.Assoc.find(ys, c, ~equal=String.equal)) {
      | (None, Some(None)) => Some([])
      | (Some(x), Some(Some(y))) => Some([(x, y)])
      /* One has a payload and the other none, or no such constructor. */
      | _ => None
      }
    )
    |> Option.all
    |> Option.map(~f=List.concat)
  | (Poly(xs, x), Poly(ys, y)) when List.length(xs) == List.length(ys) =>
    let at = (xs, t) =>
      subst(List.mapi(xs, ~f=(i, x) => (x, Const(next + i))), t);
    Some([(at(xs, x), at(ys, y))]);
  /* Two forms, or one of two sizes. */
  | _ => None
  };

let compare = (~precise, ~limit=200, a, b) => {
  let rec go = (seen, todo) =>
    switch (todo) {
    | [] => Yes
    | _ when List.length(seen) > limit => Open
    | [goal, ...todo] =>
      let ((a, b) as goal, next) = renumber(goal);
      if (is_large(~limit=1000, a) || is_large(~limit=1000, b)) {
        Open;
      } else if (List.mem(seen, goal, ~equal=Core.Poly.equal)) {
        go(seen, todo);
      } else {
        switch (step(~precise, (head(a), head(b)), next)) {
        | None => No
        | Some(goals) => go([goal, ...seen], todo @ goals)
        };
      };
    };
  go([], [(a, b)]);
};
