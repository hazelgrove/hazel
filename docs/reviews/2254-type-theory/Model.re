/* A plain reference for types with recursive type functions: a type is the tree
   it unrolls to. Names are replaced by closed types only, so nothing can be
   captured; the variables of a `poly` become constants. Two types are compared
   pair by pair, each pair of closed types once:

     No    a finite path leads to two different formers,
     Yes   all pairs that can come up were seen, and no path does,
     Open  neither, within the limit: the arguments grow. */
type t =
  | Hole
  | Base(string)
  | Rigid(int)
  | Var(string)
  | List(t)
  | Arrow(t, t)
  | Prod(list(t))
  | Record(list((string, t)))
  | Dot(t, string)
  | Sum(list((string, option(t))), bool) /* bool: with a hole among the entries */
  | Poly(list(string), t)
  | Abs(list(string), t)
  | App(t, list(t))
  | Rec(string, t);

let map = (f: t => t, t: t): t =>
  switch (t) {
  | Hole
  | Base(_)
  | Rigid(_)
  | Var(_) => t
  | List(t) => List(f(t))
  | Arrow(a, b) => Arrow(f(a), f(b))
  | Prod(ts) => Prod(List.map(ts, ~f))
  | Record(ts) => Record(List.map(ts, ~f=((l, t)) => (l, f(t))))
  | Dot(t, l) => Dot(f(t), l)
  | Sum(cs, h) =>
    Sum(List.map(cs, ~f=((c, t)) => (c, Option.map(t, ~f))), h)
  | Poly(xs, t) => Poly(xs, f(t))
  | Abs(xs, t) => Abs(xs, f(t))
  | App(g, ts) => App(f(g), List.map(ts, ~f))
  | Rec(x, t) => Rec(x, f(t))
  };

/* [env] has closed types only. */
let rec subst = (env: list((string, t)), t: t): t => {
  let without = xs =>
    List.filter(env, ~f=((x, _)) => !List.mem(xs, x, ~equal=String.equal));
  switch (env, t) {
  | ([], _) => t
  | (_, Var(x)) =>
    List.Assoc.find(env, x, ~equal=String.equal) |> Option.value(~default=t)
  | (_, Poly(xs, _) | Abs(xs, _)) => map(subst(without(xs)), t)
  | (_, Rec(x, _)) => map(subst(without([x])), t)
  | _ => map(subst(env), t)
  };
};

exception Loop;
exception Ill_kinded;

/* The former at the top: β, unrolling and projection. */
let rec head = (~fuel=200, t: t): t => {
  if (fuel == 0) {
    raise(Loop);
  };
  let head = head(~fuel=fuel - 1);
  switch (t) {
  | Rec(x, body) => head(subst([(x, t)], body))
  /* `f(_, t)` is a function of what is left out. */
  | App(f, args) when List.exists(args, ~f=Core.Poly.equal(Var("_"))) =>
    let args =
      List.mapi(args, ~f=(i, arg) =>
        Core.Poly.equal(arg, Var("_")) ? Var("_" ++ Int.to_string(i)) : arg
      );
    let left_out =
      List.filter_map(
        args,
        ~f=
          fun
          | Var(x) => Some(x)
          | _ => None,
      );
    Core.Poly.equal(head(f), Hole) ? Hole : Abs(left_out, App(f, args));
  | App(f, args) =>
    switch (head(f)) {
    | Hole => Hole
    | Abs(xs, body) when List.length(xs) == List.length(args) =>
      head(subst(List.zip_exn(xs, args), body))
    | _ => raise(Ill_kinded)
    }
  | Dot(t, l) =>
    switch (head(t)) {
    | Record(ts) =>
      switch (List.Assoc.find(ts, l, ~equal=String.equal)) {
      | Some(t) => head(t)
      | None => Hole
      }
    | _ => Hole
    }
  | _ => t
  };
};

let rec show = (t: t): string => {
  let all = ts => String.concat(~sep=", ", List.map(ts, ~f=show));
  switch (t) {
  | Hole => "?"
  | Base(c) => c
  | Rigid(n) => "!" ++ Int.to_string(n)
  | Var(x) => x
  | List(t) => "[" ++ show(t) ++ "]"
  | Arrow(a, b) => "(" ++ show(a) ++ " -> " ++ show(b) ++ ")"
  | Prod(ts) => "(" ++ all(ts) ++ ")"
  | Record(ts) =>
    "("
    ++ String.concat(
         ~sep=", ",
         List.map(ts, ~f=((l, t)) => l ++ "=" ++ show(t)),
       )
    ++ ")"
  | Dot(t, l) => show(t) ++ "." ++ l
  | Sum(cs, h) =>
    "("
    ++ String.concat(
         ~sep=" ",
         List.map(
           cs,
           ~f=
             fun
             | (c, None) => "+ " ++ c
             | (c, Some(t)) => "+ " ++ c ++ "(" ++ show(t) ++ ")",
         ),
       )
    ++ (h ? " + ?" : "")
    ++ ")"
  | Poly(xs, t) =>
    "(poly " ++ String.concat(~sep=", ", xs) ++ " -> " ++ show(t) ++ ")"
  | Abs(xs, t) =>
    "(abs " ++ String.concat(~sep=", ", xs) ++ " -> " ++ show(t) ++ ")"
  | App(f, ts) => show(f) ++ "(" ++ all(ts) ++ ")"
  | Rec(x, t) => "(rec " ++ x ++ " -> " ++ show(t) ++ ")"
  };
};

type verdict =
  | Yes
  | No
  | Open;

/* The constants of a goal, numbered as they come: what they are called says
   nothing. */
let renumber = (ts: list(t)): (list(t), int) => {
  let seen = Hashtbl.Poly.create();
  let rec go = t =>
    switch (t) {
    | Rigid(n) =>
      Rigid(Hashtbl.find_or_add(seen, n, ~default=() => Hashtbl.length(seen)))
    | _ => map(go, t)
    };
  let ts = List.map(ts, ~f=go);
  (ts, Hashtbl.length(seen));
};

/* Goals are tuples of closed types; [step] gives the goals that a goal comes
   down to, or None if it is wrong. */
let search = (~limit, step: list(t) => option(list(list(t))), goal): verdict => {
  let seen = Hash_set.Poly.create();
  let rec go = (n, todo) =>
    switch (Fqueue.dequeue(todo)) {
    | None => Yes
    | Some(_) when n >= limit => Open
    | Some((goal, todo)) =>
      let (goal, _) = renumber(goal);
      let key = String.concat(~sep=" ~ ", List.map(goal, ~f=show));
      if (Hash_set.mem(seen, key)) {
        go(n, todo);
      } else if (String.length(key) > (limit > 1000 ? 20000 : 1500)) {
        Open;
      } else {
        Hash_set.add(seen, key);
        switch (step(goal)) {
        | None => No
        | Some(goals) =>
          go(n + 1, List.fold(goals, ~init=todo, ~f=Fqueue.enqueue))
        };
      };
    };
  go(0, Fqueue.singleton(goal));
};

/* The bodies of binders of as many variables, at new constants. */
let open_all = (goal, binders: list((list(string), t))): option(list(t)) => {
  let (_, next) = renumber(goal);
  switch (binders) {
  | [(xs, _), ...rest]
      when
        List.for_all(rest, ~f=((ys, _)) => List.length(xs) == List.length(ys)) =>
    Some(
      List.map(binders, ~f=((xs, t)) =>
        subst(List.mapi(xs, ~f=(i, x) => (x, Rigid(next + i))), t)
      ),
    )
  | _ => None
  };
};

/* The parts of two types of one former, entry by entry. Sums are left out. */
let parts = (a: t, b: t): option(list(list(t))) => {
  let zip = (xs, ys) =>
    switch (List.map2(xs, ys, ~f=(x, y) => [x, y])) {
    | Ok(goals) => Some(goals)
    | Unequal_lengths => None
    };
  switch (a, b) {
  | (Base(x), Base(y)) => String.equal(x, y) ? Some([]) : None
  | (Rigid(x), Rigid(y)) => x == y ? Some([]) : None
  | (List(x), List(y)) => Some([[x, y]])
  | (Arrow(x, x'), Arrow(y, y')) => Some([[x, y], [x', y']])
  | (Prod(xs), Prod(ys)) => zip(xs, ys)
  | (Record(xs), Record(ys)) =>
    List.equal(String.equal, List.map(xs, ~f=fst), List.map(ys, ~f=fst))
      ? zip(List.map(xs, ~f=snd), List.map(ys, ~f=snd)) : None
  | (Poly(xs, x), Poly(ys, y))
  | (Abs(xs, x), Abs(ys, y)) =>
    open_all([a, b], [(xs, x), (ys, y)]) |> Option.map(~f=goal => [goal])
  | _ => None
  };
};

/* The payloads of the constructors both have; None if one has a payload and the
   other has none, or if one lacks a constructor and may not. */
let entries = (~left_may_lack, ~right_may_lack, cs1, cs2) => {
  let find = List.Assoc.find(~equal=String.equal);
  let lacks = (cs, cs') =>
    List.exists(cs', ~f=((c, _)) => Option.is_none(find(cs, c)));
  if (!left_may_lack && lacks(cs1, cs2) || !right_may_lack && lacks(cs2, cs1)) {
    None;
  } else {
    List.filter_map(cs1, ~f=((c, t1)) =>
      Option.map(find(cs2, c), ~f=t2 => (t1, t2))
    )
    |> List.map(
         ~f=
           fun
           | (Some(t1), Some(t2)) => Some([[t1, t2]])
           | (None, None) => Some([])
           | _ => None,
       )
    |> Option.all
    |> Option.map(~f=List.concat);
  };
};

let binary = (step, ~limit=200, a, b) =>
  search(
    ~limit,
    goal => step(head(List.nth_exn(goal, 0)), head(List.nth_exn(goal, 1))),
    [a, b],
  );

let consistent =
  binary((a, b) =>
    switch (a, b) {
    | (Hole, _)
    | (_, Hole) => Some([])
    | (Sum(cs1, h1), Sum(cs2, h2)) =>
      entries(~left_may_lack=h1, ~right_may_lack=h2, cs1, cs2)
    | _ => parts(a, b)
    }
  );

/* [a] says at least what [b] says. */
let precise =
  binary((a, b) =>
    switch (a, b) {
    | (_, Hole) => Some([])
    | (Sum(cs1, h1), Sum(cs2, h2)) =>
      h1 && !h2
        ? None : entries(~left_may_lack=false, ~right_may_lack=h2, cs1, cs2)
    | _ => parts(a, b)
    }
  );

let equal =
  binary((a, b) =>
    switch (a, b) {
    | (Hole, Hole) => Some([])
    | (Sum(cs1, h1), Sum(cs2, h2)) =>
      !Bool.equal(h1, h2)
        ? None
        : entries(~left_may_lack=false, ~right_may_lack=false, cs1, cs2)
    | _ => parts(a, b)
    }
  );

/* Whether [m] is the greatest lower bound of [a] and [b]: at each place what
   the one says where the other has a hole, and both elsewhere. A goal of three
   is of that kind, one of two is an equation. */
let is_meet = (~limit=200, m, a, b) => {
  let eq = (a, b) =>
    switch (a, b) {
    | (Hole, Hole) => Some([])
    | (Sum(cs1, h1), Sum(cs2, h2)) =>
      Bool.equal(h1, h2)
        ? entries(~left_may_lack=false, ~right_may_lack=false, cs1, cs2)
        : None
    | _ => parts(a, b)
    };
  let step = goal =>
    switch (List.map(goal, ~f=head)) {
    | [a, b] => eq(a, b)
    | [m, Hole, b] => Some([[m, b]])
    | [m, a, Hole] => Some([[m, a]])
    | [Sum(cm, hm), Sum(c1, h1), Sum(c2, h2)] =>
      let find = List.Assoc.find(~equal=String.equal);
      let names = cs => List.map(cs, ~f=fst);
      let all = List.dedup_and_sort(names(c1) @ names(c2), ~compare=String.compare);
      if (!List.equal(String.equal, List.sort(names(cm), ~compare=String.compare), all)
          || !Bool.equal(hm, h1 && h2)) {
        None;
      } else {
        List.map(cm, ~f=((c, t)) =>
          switch (t, find(c1, c), find(c2, c)) {
          | (Some(t), Some(Some(t1)), Some(Some(t2))) => Some([[t, t1, t2]])
          | (Some(t), Some(Some(t1)), None)
          | (Some(t), None, Some(Some(t1))) => Some([[t, t1]])
          | (None, Some(None) | None, Some(None) | None) => Some([])
          | _ => None
          }
        )
        |> Option.all
        |> Option.map(~f=List.concat);
      };
    | [m, a, b] =>
      switch (parts(m, a), parts(m, b)) {
      | (Some(_), Some(_)) =>
        switch (m, a, b) {
        | (Poly(xs, x) | Abs(xs, x), Poly(ys, y) | Abs(ys, y), Poly(zs, z) | Abs(zs, z)) =>
          open_all(goal, [(xs, x), (ys, y), (zs, z)])
          |> Option.map(~f=goal => [goal])
        | _ =>
          Option.map2(parts(m, a), parts(m, b), ~f=(ps, qs) =>
            List.map2_exn(ps, qs, ~f=(p, q) => [List.hd_exn(p), List.nth_exn(p, 1), List.nth_exn(q, 1)])
          )
        }
      | _ => None
      }
    | _ => None
    };
  search(~limit, step, [m, a, b]);
};
