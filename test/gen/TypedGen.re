/* Directed typed program generator: well-typed Hazel programs over every syntactic and type form, with per-site ground truth. */
open Language;
open Poly;

type ty =
  | Unk
  | Int
  | Bool
  | Float
  | Str
  | Unit
  | Arr(ty, ty)
  | Prod(list(ty))
  | Lab(list((string, ty)))
  | List(ty)
  | Named(string, list(ty))
  | TVar(string)
  | Forall(string, ty);

type dbody =
  | DSum(list((string, option(ty))), bool)
  | DAbs(ty);

type decl = {
  dname: string,
  params: list(string),
  dbody,
};

type sort =
  | SExp
  | SPat
  | STyp
  | STPat
  | SMPat;

type node = {
  nid: int,
  form: string,
  sort,
  kids: list(node),
  print: list(string) => string,
  ty: option(ty),
  expected: option(ty),
};

type tpos =
  | Dom
  | Cod
  | Comp(int)
  | Body
  | Inj(string);

type side =
  | Syn
  | Ana;

type focus = {
  at: int,
  side,
  ty,
  expected: option(ty),
  root_kind: string,
  frames: list((int, string)),
  sources: list((int, option(ty))),
  distractors: list(int),
};

type program = {
  src: string,
  root: node,
  foci: list(focus),
  uses: list((int, int)),
  features: list(string),
  ill: option(focus),
  decls: list(decl),
};

type binding = {
  name: string,
  bty: ty,
  binder: option(int),
};

type env = {
  vars: list(binding),
  tvars: list(string),
  modules: list((string, list((string, ty)), int)),
};

type config = {
  size: int,
  foci: int,
  frames: int,
};

type chain_state = {
  mutable cframes: list((int, string)),
  mutable cdistractors: list(int),
  mutable csources: list((int, option(ty))),
  mutable croot: string,
  mutable cat: int,
  mutable cty: ty,
  mutable cexp: option(ty),
};

type st = {
  rand: Stdlib.Random.State.t,
  mutable next: int,
  mutable names: int,
  mutable decls: list(decl),
  mutable all_decls: list(decl),
  mutable features: list(string),
  mutable foci: list(focus),
  mutable uses: list((int, int)),
  mutable chain: option(chain_state),
};

let feature = (st, f) =>
  if (!List.mem(st.features, f, ~equal=String.equal)) {
    st.features = [f, ...st.features];
  };

let int = (st, n) => n <= 0 ? 0 : Stdlib.Random.State.int(st.rand, n);
let coin = (st, p) => Float.(<)(Stdlib.Random.State.float(st.rand, 1.0), p);
let pick = (st, xs) => List.nth_exn(xs, int(st, List.length(xs)));

let shuffle = (st, xs) =>
  List.map(xs, ~f=x => (int(st, 1 lsl 20), x))
  |> List.sort(~compare=((a, _), (b, _)) => Int.compare(a, b))
  |> List.map(~f=snd);

let shuffled_entries =
    (st, ~bare: bool, entries: list((string, 'a)))
    : (list('a), list(string) => string) => {
  let dropped = bare ? int(st, List.length(entries)) : (-1);
  let order =
    shuffle(
      st,
      List.mapi(entries, ~f=(i, (l, kid)) =>
        (i == dropped ? "" : l ++ "=", kid)
      ),
    );
  (
    List.map(order, ~f=snd),
    ks =>
      List.map2_exn(order, ks, ~f=((label, _), k) => label ++ k)
      |> String.concat(~sep=", "),
  );
};

let weighted = (st, xs: list((int, unit => 'a))): 'a => {
  let xs = List.filter(xs, ~f=((w, _)) => w > 0);
  let total = List.fold(xs, ~init=0, ~f=(a, (w, _)) => a + w);
  let rec go = (k, xs) =>
    switch (xs) {
    | [(w, f), ...rest] => k < w ? f() : go(k - w, rest)
    | [] => failwith("weighted: empty")
    };
  go(int(st, total), xs);
};

let fresh_nid = st => {
  st.next = st.next + 1;
  st.next;
};

let fresh_name = (st, prefix) => {
  st.names = st.names + 1;
  prefix ++ Int.to_string(st.names);
};

let mk = (~nid=?, st, ~form, ~sort, ~ty=?, ~expected=?, kids, print) => {
  let nid =
    switch (nid) {
    | Some(n) => n
    | None => fresh_nid(st)
    };
  feature(st, form);
  {
    nid,
    form,
    sort,
    kids,
    print,
    ty,
    expected,
  };
};

let leaf = (~nid=?, st, ~form, ~sort, ~ty=?, ~expected=?, s) =>
  mk(~nid?, st, ~form, ~sort, ~ty?, ~expected?, [], _ => s);

let rec render = (n: node): string => n.print(List.map(n.kids, ~f=render));

let paren = s => "(" ++ s ++ ")";

let lookup_decl = (st, n) =>
  List.find(st.all_decls, ~f=d => String.equal(d.dname, n));

let declare = (st, d) => {
  st.decls = st.decls @ [d];
  st.all_decls = st.all_decls @ [d];
};

let rec subst = (a: string, s: ty, t: ty): ty =>
  switch (t) {
  | TVar(b) when String.equal(a, b) => s
  | Forall(b, _) when String.equal(a, b) => t
  | Forall(b, body) => Forall(b, subst(a, s, body))
  | Arr(x, y) => Arr(subst(a, s, x), subst(a, s, y))
  | Prod(ts) => Prod(List.map(ts, ~f=subst(a, s)))
  | Lab(ls) => Lab(List.map(ls, ~f=((l, t)) => (l, subst(a, s, t))))
  | List(t) => List(subst(a, s, t))
  | Named(n, args) => Named(n, List.map(args, ~f=subst(a, s)))
  | Unk
  | Int
  | Bool
  | Float
  | Str
  | Unit
  | TVar(_) => t
  };

let rec expand = (st, t: ty): ty =>
  switch (t) {
  | Named(n, args) =>
    switch (lookup_decl(st, n)) {
    | Some({ params, dbody: DAbs(body), _ }) =>
      expand(
        st,
        List.fold2_exn(params, args, ~init=body, ~f=(b, p, a) =>
          subst(p, a, b)
        ),
      )
    | _ => t
    }
  | _ => t
  };

let variants = (st, t: ty): list((string, option(ty))) =>
  switch (expand(st, t)) {
  | Named(n, args) =>
    switch (lookup_decl(st, n)) {
    | Some({ params, dbody: DSum(vs, _), _ }) =>
      List.map(vs, ~f=((c, a)) =>
        (
          c,
          Option.map(a, ~f=a =>
            List.fold2_exn(params, args, ~init=a, ~f=(b, p, x) =>
              subst(p, x, b)
            )
          ),
        )
      )
    | _ => []
    }
  | _ => []
  };

let rec ty_equal = (st, a: ty, b: ty): bool =>
  switch (expand(st, a), expand(st, b)) {
  | (Unk, Unk)
  | (Int, Int)
  | (Bool, Bool)
  | (Float, Float)
  | (Str, Str)
  | (Unit, Unit) => true
  | (Arr(a1, b1), Arr(a2, b2)) =>
    ty_equal(st, a1, a2) && ty_equal(st, b1, b2)
  | (Prod(xs), Prod(ys)) =>
    List.length(xs) == List.length(ys)
    && List.for_all2_exn(xs, ys, ~f=ty_equal(st))
  | (Lab(xs), Lab(ys)) =>
    List.length(xs) == List.length(ys)
    && List.for_all2_exn(xs, ys, ~f=((l1, t1), (l2, t2)) =>
         String.equal(l1, l2) && ty_equal(st, t1, t2)
       )
  | (List(x), List(y)) => ty_equal(st, x, y)
  | (Named(n1, a1), Named(n2, a2)) =>
    String.equal(n1, n2)
    && List.length(a1) == List.length(a2)
    && List.for_all2_exn(a1, a2, ~f=ty_equal(st))
  | (TVar(x), TVar(y)) => String.equal(x, y)
  | (Forall(x, b1), Forall(y, b2)) =>
    ty_equal(st, b1, subst(y, TVar(x), b2))
  | _ => false
  };

let rec has_param_named = (st, t: ty): bool =>
  switch (t) {
  | Named(_, [_, ..._]) => true
  | Named(_, []) => false
  | Arr(a, b) => has_param_named(st, a) || has_param_named(st, b)
  | Prod(ts) => List.exists(ts, ~f=has_param_named(st))
  | Lab(ls) => List.exists(ls, ~f=((_, t)) => has_param_named(st, t))
  | List(t)
  | Forall(_, t) => has_param_named(st, t)
  | Unk
  | Int
  | Bool
  | Float
  | Str
  | Unit
  | TVar(_) => false
  };

let rec show = (~self=?, t: ty): string => {
  let show = show(~self?);
  switch (t) {
  | Unk => "?"
  | Int => "Int"
  | Bool => "Bool"
  | Float => "Float"
  | Str => "String"
  | Unit => "()"
  | Arr(a, b) => paren(show(a) ++ " -> " ++ show(b))
  | Prod(ts) => paren(String.concat(~sep=", ", List.map(ts, ~f=show)))
  | Lab(ls) =>
    paren(
      String.concat(
        ~sep=", ",
        List.map(ls, ~f=((l, t)) => l ++ "=" ++ show(t)),
      ),
    )
  | List(t) => "[" ++ show(t) ++ "]"
  | Named(n, []) =>
    switch (self) {
    | Some(s) when String.equal(s, n) => "t"
    | _ => n
    }
  | Named(n, args) =>
    n ++ paren(String.concat(~sep=", ", List.map(args, ~f=show)))
  | TVar(a) => a
  | Forall(a, b) => paren("poly " ++ a ++ " -> " ++ show(b))
  };
};

let show_decl_body = (d: decl): string =>
  switch (d.dbody) {
  | DSum(vs, recursive) =>
    let s =
      String.concat(
        ~sep=" ",
        List.map(vs, ~f=((c, a)) =>
          "+ "
          ++ c
          ++ (
            switch (a) {
            | Some(a) => paren(show(~self=d.dname, a))
            | None => ""
            }
          )
        ),
      );
    recursive ? "rec t -> " ++ s : s;
  | DAbs(b) =>
    List.fold_right(d.params, ~init=show(b), ~f=(p, acc) =>
      "abs " ++ p ++ " -> " ++ acc
    )
  };

let gen_ty_base = st => pick(st, [Int, Bool, Int, Bool, Unit, Float, Str]);

let labels = ["a", "b", "c"];

let rec gen_ty = (st, env: env, depth: int): ty =>
  if (depth <= 0) {
    switch (env.tvars) {
    | [] => gen_ty_base(st)
    | vs => coin(st, 0.2) ? TVar(pick(st, vs)) : gen_ty_base(st)
    };
  } else {
    let sub = () => gen_ty(st, env, depth - 1);
    let named =
      List.filter_map(st.decls, ~f=d =>
        switch (d.params) {
        | [] => Some(Named(d.dname, []))
        | ps =>
          Some(
            Named(d.dname, List.map(ps, ~f=_ => gen_ty(st, env, depth - 1))),
          )
        }
      );
    weighted(
      st,
      [
        (3, () => gen_ty_base(st)),
        (3, () => Arr(sub(), sub())),
        (2, () => Prod(List.init(2 + int(st, 2), ~f=_ => sub()))),
        (
          2,
          () => {
            let n = 1 + int(st, 3);
            Lab(List.init(n, ~f=i => (List.nth_exn(labels, i), sub())));
          },
        ),
        (2, () => List(sub())),
        (List.is_empty(named) ? 0 : 5, () => pick(st, named)),
        (
          List.is_empty(env.tvars) ? 0 : 2,
          () => TVar(pick(st, env.tvars)),
        ),
        (
          3,
          () => {
            let a = fresh_name(st, "a");
            let body =
              gen_ty(
                st,
                {
                  ...env,
                  tvars: [a, ...env.tvars],
                },
                depth - 1,
              );
            Forall(a, coin(st, 0.4) ? Arr(TVar(a), body) : body);
          },
        ),
      ],
    );
  };

let gen_decls = st => {
  let n = int(st, 4);
  List.iter(
    List.init(n, ~f=i => i),
    ~f=_ => {
      let env = {
        vars: [],
        tvars: [],
        modules: [],
      };
      let k = int(st, 4);
      let d =
        switch (k) {
        | 0 =>
          let name = fresh_name(st, "S");
          let a = fresh_name(st, "A");
          let b = fresh_name(st, "B");
          let c = fresh_name(st, "C");
          {
            dname: name,
            params: [],
            dbody:
              DSum(
                [
                  (a, Some(gen_ty(st, env, 1))),
                  (b, None),
                  ...coin(st, 0.5) ? [(c, Some(gen_ty(st, env, 1)))] : [],
                ],
                false,
              ),
          };
        | 1 =>
          let name = fresh_name(st, "L");
          {
            dname: name,
            params: [],
            dbody:
              DSum(
                [
                  (fresh_name(st, "Nil"), None),
                  (
                    fresh_name(st, "Cons"),
                    Some(Prod([gen_ty_base(st), Named(name, [])])),
                  ),
                ],
                true,
              ),
          };
        | 2 =>
          let name = fresh_name(st, "O");
          let p = fresh_name(st, "p");
          let q = coin(st, 0.5) ? Some(fresh_name(st, "q")) : None;
          {
            dname: name,
            params: [p, ...Option.to_list(q)],
            dbody:
              DSum(
                [
                  (fresh_name(st, "N"), None),
                  (fresh_name(st, "J"), Some(TVar(p))),
                  ...Option.value_map(q, ~default=[], ~f=q =>
                       [(fresh_name(st, "K"), Some(TVar(q)))]
                     ),
                ],
                false,
              ),
          };
        | _ =>
          let name = fresh_name(st, "F");
          let p = fresh_name(st, "p");
          coin(st, 0.5)
            ? {
              dname: name,
              params: [p],
              dbody:
                DAbs(
                  pick(
                    st,
                    [
                      List(TVar(p)),
                      Prod([TVar(p), Int]),
                      Arr(TVar(p), Bool),
                    ],
                  ),
                ),
            }
            : {
              dname: name,
              params: [],
              dbody: DAbs(gen_ty(st, env, 2)),
            };
        };
      declare(st, d);
    },
  );
};

let rec lower = (st, ~p, t: ty): ty =>
  if (has_param_named(st, t)) {
    switch (t) {
    | Arr(a, b) => Arr(lower(st, ~p, a), lower(st, ~p, b))
    | Prod(ts) => Prod(List.map(ts, ~f=lower(st, ~p)))
    | Lab(ls) => Lab(List.map(ls, ~f=((l, t)) => (l, lower(st, ~p, t))))
    | List(t) => List(lower(st, ~p, t))
    | _ => t
    };
  } else if (coin(st, p)) {
    Unk;
  } else {
    switch (t) {
    | Arr(a, b) => Arr(lower(st, ~p, a), lower(st, ~p, b))
    | Prod(ts) => Prod(List.map(ts, ~f=lower(st, ~p)))
    | Lab(ls) => Lab(List.map(ls, ~f=((l, t)) => (l, lower(st, ~p, t))))
    | List(t) => List(lower(st, ~p, t))
    | Forall(a, b) => Forall(a, lower(st, ~p, b))
    | _ => t
    };
  };

type ann =
  | Exact
  | Lowered
  | Absent;

let draw_ann = (st, ~absent): ann =>
  weighted(
    st,
    [(3, () => Exact), (2, () => Lowered), (absent ? 2 : 0, () => Absent)],
  );

let ann_ty = (st, a: ann, t: ty): ty =>
  switch (a) {
  | Exact => t
  | Lowered => lower(st, ~p=0.4, t)
  | Absent => Unk
  };

let ann_feature = (st, where, a) =>
  feature(
    st,
    "ann:"
    ++ where
    ++ ":"
    ++ (
      switch (a) {
      | Exact => "exact"
      | Lowered => "lowered"
      | Absent => "absent"
      }
    ),
  );

let all_unknown = (t: ty) =>
  switch (t) {
  | Unk => true
  | _ => false
  }
and e_child = (st, f: ty => option(ty), e: option(ty)): option(ty) =>
  switch (e) {
  | None => None
  | Some(Unk) => Some(Unk)
  | Some(t) =>
    switch (f(expand(st, t))) {
    | Some(c) => Some(c)
    | None => Some(Unk)
    }
  };

let e_dom = st =>
  e_child(
    st,
    fun
    | Arr(a, _) => Some(a)
    | _ => None,
  );
let e_cod = st =>
  e_child(
    st,
    fun
    | Arr(_, b) => Some(b)
    | _ => None,
  );
let e_comp = (st, i) =>
  e_child(
    st,
    fun
    | Prod(ts) => List.nth(ts, i)
    | Lab(ls) => List.nth(ls, i) |> Option.map(~f=snd)
    | _ => None,
  );
let e_elem = st =>
  e_child(
    st,
    fun
    | List(t) => Some(t)
    | _ => None,
  );
let e_body = (st, a) =>
  e_child(
    st,
    fun
    | Forall(b, body) => Some(subst(b, TVar(a), body))
    | _ => None,
  );

let rec join = (st, a: ty, b: ty): ty =>
  switch (expand(st, a), expand(st, b)) {
  | (Unk, t)
  | (t, Unk) => t
  | (Arr(a1, b1), Arr(a2, b2)) => Arr(join(st, a1, a2), join(st, b1, b2))
  | (Prod(xs), Prod(ys)) when List.length(xs) == List.length(ys) =>
    Prod(List.map2_exn(xs, ys, ~f=join(st)))
  | (Lab(xs), Lab(ys)) when List.length(xs) == List.length(ys) =>
    Lab(
      List.map2_exn(xs, ys, ~f=((l, x), (_, y)) => (l, join(st, x, y))),
    )
  | (List(x), List(y)) => List(join(st, x, y))
  | (Forall(x, b1), Forall(y, b2)) =>
    Forall(x, join(st, b1, subst(y, TVar(x), b2)))
  | (t, _) => t
  };

let e_join = (st, e: option(ty), a: ty): option(ty) =>
  switch (e) {
  | None => all_unknown(a) ? None : Some(a)
  | Some(t) => Some(join(st, t, a))
  };

let rec known_paths = (st, t: ty): list(list(tpos)) =>
  switch (expand(st, t)) {
  | Unk => []
  | t =>
    let under = (p, c) => List.map(known_paths(st, c), ~f=ps => [p, ...ps]);
    [
      [],
      ...switch (t) {
         | Arr(a, b) => under(Dom, a) @ under(Cod, b)
         | Prod(ts) => List.concat_mapi(ts, ~f=(i, c) => under(Comp(i), c))
         | Lab(ls) =>
           List.concat_mapi(ls, ~f=(i, (_, c)) => under(Comp(i), c))
         | Forall(_, b) => under(Body, b)
         | _ => []
         },
    ];
  };

let fresh_var = (st, env: env) =>
  if (!List.is_empty(env.vars) && coin(st, 0.15)) {
    feature(st, "binding:shadow");
    pick(st, env.vars).name;
  } else {
    fresh_name(st, "x");
  };

let bind = (env: env, bs: list(binding)): env => {
  ...env,
  vars: bs @ env.vars,
};

let may_be_recursive = (st, t: ty): bool =>
  switch (expand(st, t)) {
  | Arr(_)
  | Forall(_)
  | Prod(_)
  | Lab(_)
  | Unk => true
  | _ => false
  };

let in_definition_of = (st, name: string, t: ty, env: env): env =>
  may_be_recursive(st, t)
    ? {
      ...env,
      vars: List.filter(env.vars, ~f=v => !String.equal(v.name, name)),
    }
    : env;

let lone_literal = (st, ls: list((string, ty))): bool =>
  switch (ls) {
  | [(_, t)] =>
    switch (expand(st, t)) {
    | Int
    | Bool
    | Float
    | Str => true
    | _ => false
    }
  | _ => false
  };

let renames_own_label = (st, (l, t): (string, ty)): bool =>
  switch (expand(st, t)) {
  | Lab([(l', _)]) => String.equal(l, l')
  | _ => false
  };

let chain_note_distractor = (st, n: node) =>
  switch (st.chain) {
  | Some(cs) => cs.cdistractors = [n.nid, ...cs.cdistractors]
  | None => ()
  };

let explicit_nonlabel =
  fun
  | [k, ...rest] => ["_ = " ++ k, ...rest]
  | [] => [];

let typ_leaf = (st, ~form="typ", t: ty) =>
  switch (t) {
  | Prod([_, _, ..._] as ts) when coin(st, 0.3) =>
    feature(st, "typ:nonlabel");
    leaf(
      st,
      ~form,
      ~sort=STyp,
      paren(
        String.concat(
          ~sep=", ",
          explicit_nonlabel(List.map(ts, ~f=c => show(c))),
        ),
      ),
    );
  | _ when !Poly.equal(t, Unk) && coin(st, 0.08) =>
    feature(st, "typ:prod-proj");
    leaf(st, ~form, ~sort=STyp, "(p=" ++ show(t) ++ ", q=Int).p");
  | Lab([(l, a), ...[_, ..._] as rest]) when coin(st, 0.6) =>
    feature(st, "typ:prod-ext");
    leaf(
      st,
      ~form,
      ~sort=STyp,
      paren(paren(l ++ "=" ++ show(a)) ++ " ... " ++ show(Lab(rest))),
    );
  | _ => leaf(st, ~form, ~sort=STyp, show(t))
  };

let rec gen_pat =
        (st, env: env, t: ty, e: option(ty), ~refutable, size: int)
        : (node, list(binding), ty) => {
  let sub = (t, e) => gen_pat(st, env, t, e, ~refutable, size - 1);
  let nested = (t, e) =>
    gen_pat(
      st,
      env,
      t,
      e,
      ~refutable,
      refutable && coin(st, 0.8) ? Int.max(1, size - 1) : size - 1,
    );
  let var = () => {
    let x = fresh_name(st, "x");
    let n = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=t, ~expected=?e, x);
    (
      n,
      [
        {
          name: x,
          bty: t,
          binder: Some(n.nid),
        },
      ],
      Unk,
    );
  };
  let t' = expand(st, t);
  let vs = variants(st, t');
  weighted(
    st,
    [
      (refutable ? 2 : 6, var),
      (
        1,
        () => (
          leaf(st, ~form="pat:wild", ~sort=SPat, ~ty=t, ~expected=?e, "_"),
          [],
          Unk,
        ),
      ),
      (
        1,
        () => (
          leaf(st, ~form="pat:hole", ~sort=SPat, ~ty=t, ~expected=?e, "?"),
          [],
          Unk,
        ),
      ),
      (
        refutable && t' == Int ? 5 : 0,
        () => (
          leaf(
            st,
            ~form="pat:int",
            ~sort=SPat,
            ~ty=t,
            ~expected=?e,
            Int.to_string(int(st, 4)),
          ),
          [],
          Int,
        ),
      ),
      (
        refutable && t' == Bool ? 5 : 0,
        () => (
          leaf(
            st,
            ~form="pat:bool",
            ~sort=SPat,
            ~ty=t,
            ~expected=?e,
            coin(st, 0.5) ? "true" : "false",
          ),
          [],
          Bool,
        ),
      ),
      (
        refutable && t' == Float ? 14 : 0,
        () => (
          leaf(st, ~form="pat:float", ~sort=SPat, ~ty=t, ~expected=?e, "2.5"),
          [],
          Float,
        ),
      ),
      (
        refutable && t' == Str ? 14 : 0,
        () => (
          leaf(
            st,
            ~form="pat:string",
            ~sort=SPat,
            ~ty=t,
            ~expected=?e,
            "\"s\"",
          ),
          [],
          Str,
        ),
      ),
      (
        refutable && !List.is_empty(vs) ? 9 : 0,
        () => {
          let (c, arg) = pick(st, vs);
          switch (arg) {
          | None => (
              leaf(st, ~form="pat:ctor", ~sort=SPat, ~ty=t, ~expected=?e, c),
              [],
              t,
            )
          | Some(a) =>
            let ctor = leaf(st, ~form="pat:ctor-head", ~sort=SPat, c);
            let expected_of = known =>
              variants(st, expand(st, known))
              |> List.find(~f=((c', _)) => String.equal(c, c'))
              |> Option.bind(~f=snd);
            let arg_e =
              switch (e) {
              | Some(known)
                  when !List.is_empty(variants(st, expand(st, known))) =>
                expected_of(known)
              | _ => has_param_named(st, t) ? None : Some(a)
              };
            let (p, bs, _) = nested(a, arg_e);
            (
              mk(
                st,
                ~form="pat:ctor-ap",
                ~sort=SPat,
                ~ty=t,
                ~expected=?e,
                [ctor, p],
                ks =>
                paren(List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1)))
              ),
              bs,
              t,
            );
          };
        },
      ),
      (
        size > 0
          ? switch (t') {
            | Prod(_) => refutable ? 10 : 4
            | _ => 0
            }
          : 0,
        () => {
          let ts =
            switch (t') {
            | Prod(ts) => ts
            | _ => []
            };
          let parts = List.mapi(ts, ~f=(i, c) => sub(c, e_comp(st, i, e)));
          let nonlabel = List.length(ts) >= 2 && coin(st, 0.4);
          if (nonlabel) {
            feature(st, "pat:nonlabel");
          };
          (
            mk(
              st,
              ~form="pat:tuple",
              ~sort=SPat,
              ~ty=t,
              ~expected=?e,
              List.map(parts, ~f=((n, _, _)) => n),
              ks =>
              paren(
                String.concat(
                  ~sep=", ",
                  nonlabel ? explicit_nonlabel(ks) : ks,
                ),
              )
            ),
            List.concat_map(parts, ~f=((_, b, _)) => b),
            Prod(List.map(parts, ~f=((_, _, s)) => s)),
          );
        },
      ),
      (
        size > 0
          ? switch (t') {
            | Lab(_) => Option.is_some(e) || refutable ? 12 : 4
            | _ => 0
            }
          : 0,
        () => {
          let ls =
            switch (t') {
            | Lab(ls) => ls
            | _ => []
            };
          let parts =
            List.mapi(ls, ~f=(i, (l, c)) =>
              (l, nested(c, e_comp(st, i, e)))
            );
          let shuffled =
            switch (e) {
            | Some(Lab([_, _, ..._])) => coin(st, 0.5)
            | _ => false
            };
          let nodes = List.map(parts, ~f=((l, (n, _, _))) => (l, n));
          let (kids, entries) =
            shuffled
              ? shuffled_entries(st, ~bare=true, nodes)
              : (List.map(nodes, ~f=snd), String.concat(~sep=", "));
          (
            shuffled
              ? mk(
                  st,
                  ~form="pat:labtuple-shuffled",
                  ~sort=SPat,
                  ~ty=t,
                  ~expected=?e,
                  kids,
                  ks =>
                  paren(entries(ks))
                )
              : mk(
                  st,
                  ~form="pat:labtuple",
                  ~sort=SPat,
                  ~ty=t,
                  ~expected=?e,
                  kids,
                  ks =>
                  paren(
                    String.concat(
                      ~sep=", ",
                      List.map2_exn(parts, ks, ~f=((l, _), k) =>
                        l ++ "=" ++ k
                      ),
                    ),
                  )
                ),
            List.concat_map(parts, ~f=((_, (_, b, _))) => b),
            Lab(List.map(parts, ~f=((l, (_, _, s))) => (l, s))),
          );
        },
      ),
      (
        refutable && size > 0
          ? switch (t') {
            | List(_) => 12
            | _ => 0
            }
          : 0,
        () => {
          let a =
            switch (t') {
            | List(a) => a
            | _ => Unk
            };
          if (coin(st, 0.5)) {
            let parts =
              List.init(pick(st, [0, 1, 2, 2, 3]), ~f=_ =>
                nested(a, e_elem(st, e))
              );
            (
              mk(
                st,
                ~form="pat:list",
                ~sort=SPat,
                ~ty=t,
                ~expected=?e,
                List.map(parts, ~f=((n, _, _)) => n),
                ks =>
                "[" ++ String.concat(~sep=", ", ks) ++ "]"
              ),
              List.concat_map(parts, ~f=((_, b, _)) => b),
              List(Unk),
            );
          } else {
            let (h, hb, _) = nested(a, e_elem(st, e));
            let (tl, tb, _) = sub(t, e);
            (
              mk(
                st,
                ~form="pat:cons",
                ~sort=SPat,
                ~ty=t,
                ~expected=?e,
                [h, tl],
                ks =>
                paren(List.nth_exn(ks, 0) ++ " :: " ++ List.nth_exn(ks, 1))
              ),
              hb @ tb,
              List(Unk),
            );
          };
        },
      ),
      (
        refutable ? 2 : 3,
        () => {
          let a = draw_ann(st, ~absent=false);
          ann_feature(st, "pat", a);
          let at = ann_ty(st, a, t);
          let (p, bs, s) = nested(t, Some(at));
          let tl = typ_leaf(st, ~form="typ:pat-asc", at);
          (
            mk(
              st,
              ~form="pat:asc",
              ~sort=SPat,
              ~ty=t,
              ~expected=?e,
              [p, tl],
              ks =>
              paren(List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1))
            ),
            bs,
            {
              ignore(s);
              at;
            },
          );
        },
      ),
    ],
  );
};

let can_refuse = [
  "pat:int",
  "pat:bool",
  "pat:float",
  "pat:string",
  "pat:ctor",
  "pat:ctor-ap",
  "pat:list",
  "pat:cons",
];

let rec is_refutable = (n: node): bool =>
  List.mem(can_refuse, n.form, ~equal=String.equal)
  || List.exists(n.kids, ~f=is_refutable);

let case_pats =
    (st, env: env, u: ty, size: int): list((node, list(binding))) => {
  let catch_all = () => {
    let (p, bs, _) = gen_pat(st, env, u, None, ~refutable=false, size - 1);
    (p, bs);
  };
  let deep = coin(st, 0.7);
  let inner = t =>
    gen_pat(st, env, t, None, ~refutable=deep, Int.max(2, size - 1));
  let lit = (form, text, ()) => (
    leaf(st, ~form, ~sort=SPat, ~ty=u, text),
    [],
  );
  let one_deep = () => {
    let (p, bs, _) =
      gen_pat(st, env, u, None, ~refutable=true, Int.max(2, size - 1));
    (is_refutable(p) ? [() => (p, bs)] : [], false);
  };
  let (discs, exhaustive) =
    switch (expand(st, u)) {
    | Int => (
        List.init(1 + int(st, 3), ~f=i => lit("pat:int", Int.to_string(i))),
        false,
      )
    | Bool => ([lit("pat:bool", "true"), lit("pat:bool", "false")], true)
    | Float => ([lit("pat:float", "0.5"), lit("pat:float", "1.5")], false)
    | Str => (
        [lit("pat:string", "\"s\""), lit("pat:string", "\"t\"")],
        false,
      )
    | Prod([_, ..._])
    | Lab(_) => one_deep()
    | List(_) when coin(st, 0.4) => one_deep()
    | List(a) => (
        [
          (
            () => (
              mk(st, ~form="pat:list", ~sort=SPat, ~ty=u, [], _ => "[]"),
              [],
            )
          ),
          (
            () => {
              let (h, hb, _) = inner(a);
              let (tl, tb, _) = inner(u);
              (
                mk(st, ~form="pat:cons", ~sort=SPat, ~ty=u, [h, tl], ks =>
                  paren(
                    List.nth_exn(ks, 0) ++ " :: " ++ List.nth_exn(ks, 1),
                  )
                ),
                hb @ tb,
              );
            }
          ),
        ],
        true,
      )
    | _ =>
      switch (variants(st, u)) {
      | [] => ([], false)
      | vs => (
          List.map(vs, ~f=((c, arg)) =>
            switch (arg) {
            | None => lit("pat:ctor", c)
            | Some(a) => (
                () => {
                  let head = leaf(st, ~form="pat:ctor-head", ~sort=SPat, c);
                  let (x, bs, _) = inner(a);
                  (
                    mk(
                      st,
                      ~form="pat:ctor-ap",
                      ~sort=SPat,
                      ~ty=u,
                      [head, x],
                      ks =>
                      paren(
                        List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1)),
                      )
                    ),
                    bs,
                  );
                }
              )
            }
          ),
          true,
        )
      }
    };
  let k =
    List.is_empty(discs)
      ? 0 : Int.max(int(st, List.length(discs) + 1), coin(st, 0.7) ? 1 : 0);
  let chosen = List.take(shuffle(st, discs), k);
  let pats = List.map(chosen, ~f=f => f());
  let all =
    exhaustive
    && k == List.length(discs)
    && k > 0
    && !
         List.exists(pats, ~f=((p, _)) =>
           List.exists(p.kids, ~f=kid =>
             !String.equal(kid.form, "pat:ctor-head") && is_refutable(kid)
           )
         );
  pats @ (all ? [] : [catch_all()]);
};

let vars_of = (st, env: env, t: ty) =>
  List.filter(env.vars, ~f=b => ty_equal(st, b.bty, t))
  |> List.dedup_and_sort(~compare=(a, b) => String.compare(a.name, b.name))
  |> List.filter(~f=b =>
       switch (List.find(env.vars, ~f=b' => String.equal(b'.name, b.name))) {
       | Some(first) => phys_equal(first, b) || ty_equal(st, first.bty, t)
       | None => false
       }
     );

let visible = (env: env, b: binding) =>
  switch (List.find(env.vars, ~f=b' => String.equal(b'.name, b.name))) {
  | Some(first) => phys_equal(first, b)
  | None => false
  };

let declared_ty = (st, env: env): option(ty) =>
  switch (st.decls) {
  | [] => None
  | decls =>
    let d = pick(st, decls);
    Some(
      Named(
        d.dname,
        List.map(d.params, ~f=_ => coin(st, 0.2) ? Unk : gen_ty(st, env, 1)),
      ),
    );
  };

let holding_ty = (st): ty => {
  let declared = () =>
    List.filter_map(st.decls, ~f=d =>
      switch (d.dbody, d.params) {
      | (DSum(_), []) => Some(Named(d.dname, []))
      | _ => None
      }
    );
  let base = () =>
    switch (declared()) {
    | [_, ..._] as ds when coin(st, 0.5) => pick(st, ds)
    | _ => gen_ty_base(st)
    };
  let held = inner =>
    pick(
      st,
      [
        () => List(inner()),
        () => List(inner()),
        () => Prod([inner(), inner()]),
        () => Lab([("a", inner()), ("b", inner())]),
        () => Lab([("a", base())]),
        () => Lab([("a", List(base())), ("b", inner())]),
      ],
      (),
    );
  held(() => coin(st, 0.6) ? held(base) : base());
};

let usable_ty = (st, env: env, depth: int): ty =>
  switch (coin(st, 0.35) ? declared_ty(st, env) : None) {
  | Some(t) => t
  | None =>
    switch (List.take(List.filter(env.vars, ~f=visible(env)), 6)) {
    | [_, ..._] as vars when coin(st, 0.55) => pick(st, vars).bty
    | _ => gen_ty(st, env, depth)
    }
  };

let var_node = (st, env: env, b: binding, t, e) => {
  let n = leaf(st, ~form="exp:var", ~sort=SExp, ~ty=t, ~expected=?e, b.name);
  ignore(env);
  switch (b.binder) {
  | Some(bn) => st.uses = [(n.nid, bn), ...st.uses]
  | None => feature(st, "exp:var-builtin")
  };
  n;
};

let hole = (st, t, e) =>
  leaf(st, ~form="exp:hole", ~sort=SExp, ~ty=t, ~expected=?e, "?");

let fns_returning = (st, env: env, t: ty) =>
  List.filter_map(env.vars, ~f=b =>
    if (!visible(env, b)) {
      None;
    } else {
      switch (expand(st, b.bty)) {
      | Arr(a, r) when ty_equal(st, r, t) => Some((b, a, None))
      | Forall(x, Arr(a, r)) =>
        let inst = s => (subst(x, s, a), subst(x, s, r));
        let (a', r') = inst(t);
        if (ty_equal(st, r', t)) {
          Some((b, a', Some(t)));
        } else {
          None;
        };
      | _ => None
      };
    }
  );

let rec gen = (st, env: env, t: ty, e: option(ty), size: int): node => {
  let sub = (~env=env, t, e) => gen(st, env, t, e, size - 1);
  let distract = (~env=env, t, e) => {
    let n = gen(st, env, t, e, size - 1);
    chain_note_distractor(st, n);
    n;
  };
  let t' = expand(st, t);
  let vars =
    List.filter(env.vars, ~f=b => visible(env, b) && ty_equal(st, b.bty, t));
  let small = size <= 0;
  let lit = () =>
    switch (t') {
    | Int =>
      Some(
        leaf(
          st,
          ~form="exp:int",
          ~sort=SExp,
          ~ty=t,
          ~expected=?e,
          Int.to_string(int(st, 10)),
        ),
      )
    | Bool =>
      Some(
        leaf(
          st,
          ~form="exp:bool",
          ~sort=SExp,
          ~ty=t,
          ~expected=?e,
          coin(st, 0.5) ? "true" : "false",
        ),
      )
    | Float =>
      Some(
        leaf(
          st,
          ~form="exp:float",
          ~sort=SExp,
          ~ty=t,
          ~expected=?e,
          Int.to_string(int(st, 10)) ++ ".5",
        ),
      )
    | Str =>
      Some(
        leaf(
          st,
          ~form="exp:string",
          ~sort=SExp,
          ~ty=t,
          ~expected=?e,
          coin(st, 0.5) ? "\"s\"" : "\"t\"",
        ),
      )
    | Unit =>
      Some(leaf(st, ~form="exp:unit", ~sort=SExp, ~ty=t, ~expected=?e, "()"))
    | _ => None
    };
  let intro = () =>
    switch (t') {
    | Int
    | Bool
    | Float
    | Str
    | Unit => Option.value_exn(lit())
    | Arr(a, b) =>
      let an = draw_ann(st, ~absent=true);
      ann_feature(st, "fun", an);
      let (p, bs) =
        switch (an) {
        | Absent =>
          let (p, bs, _) =
            gen_pat(st, env, a, e_dom(st, e), ~refutable=false, size - 1);
          (p, bs);
        | _ =>
          let at = ann_ty(st, an, a);
          let x = fresh_var(st, env);
          let pv =
            leaf(st, ~form="pat:var", ~sort=SPat, ~ty=a, ~expected=at, x);
          let tl = typ_leaf(st, ~form="typ:fun-param", at);
          (
            mk(
              st,
              ~form="pat:asc",
              ~sort=SPat,
              ~ty=a,
              ~expected=?e_dom(st, e),
              [pv, tl],
              ks =>
              paren(List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1))
            ),
            [
              {
                name: x,
                bty: a,
                binder: Some(pv.nid),
              },
            ],
          );
        };
      let body = sub(~env=bind(env, bs), b, e_cod(st, e));
      mk(st, ~form="exp:fun", ~sort=SExp, ~ty=t, ~expected=?e, [p, body], ks =>
        paren(
          "fun " ++ List.nth_exn(ks, 0) ++ " -> " ++ List.nth_exn(ks, 1),
        )
      );
    | Prod(ts) =>
      let kids = List.mapi(ts, ~f=(i, c) => sub(c, e_comp(st, i, e)));
      let draw =
        List.length(ts) >= 2 ? Stdlib.Random.State.float(st.rand, 1.0) : 1.0;
      let entries =
        Float.(draw < 0.35)
          ? List.map(~f=k => "_ = " ++ k)
          : Float.(draw < 0.7) ? explicit_nonlabel : Fn.id;
      if (Float.(draw < 0.7)) {
        feature(st, "exp:nonlabel");
      };
      mk(st, ~form="exp:tuple", ~sort=SExp, ~ty=t, ~expected=?e, kids, ks =>
        paren(String.concat(~sep=", ", entries(ks)))
      );
    | Lab(ls) =>
      let known_lab =
        switch (Option.map(e, ~f=expand(st))) {
        | Some(Lab(els)) =>
          List.length(els) == List.length(ls)
          && List.for_all2_exn(els, ls, ~f=((a, _), (b, _)) =>
               String.equal(a, b)
             )
        | _ => false
        };
      let style =
        weighted(
          st,
          [
            (4, () => "full"),
            (known_lab && List.length(ls) >= 2 ? 2 : 0, () => "unlabelled"),
            (known_lab && lone_literal(st, ls) ? 30 : 0, () => "lifted"),
            (known_lab && List.length(ls) >= 2 ? 2 : 0, () => "partial"),
            (known_lab && List.length(ls) >= 2 ? 8 : 0, () => "shuffled"),
            (List.length(ls) >= 2 ? 2 : 0, () => "extension"),
            (
              List.exists(ls, ~f=renames_own_label(st)) ? 0 : 2,
              () => "module",
            ),
          ],
        );
      let kids =
        List.mapi(ls, ~f=(i, (_, c)) =>
          sub(
            c,
            String.equal(style, "extension") ? Some(Unk) : e_comp(st, i, e),
          )
        );
      switch (style) {
      | "lifted" =>
        feature(st, "exp:labtuple-lifted");
        let (_, c) = List.hd_exn(ls);
        let (form, text) =
          switch (expand(st, c)) {
          | Int => ("exp:int", Int.to_string(int(st, 10)))
          | Float => ("exp:float", Int.to_string(int(st, 10)) ++ ".5")
          | Str => ("exp:string", "\"s\"")
          | _ => ("exp:bool", coin(st, 0.5) ? "true" : "false")
          };
        leaf(
          st,
          ~form,
          ~sort=SExp,
          ~ty=c,
          ~expected=?e_comp(st, 0, e),
          text,
        );
      | "unlabelled" =>
        mk(
          st,
          ~form="exp:labtuple-unlabelled",
          ~sort=SExp,
          ~ty=t,
          ~expected=?e,
          kids,
          ks =>
          paren(String.concat(~sep=", ", ks))
        )
      | "partial" =>
        let drop = int(st, List.length(ls));
        mk(
          st,
          ~form="exp:labtuple-partial",
          ~sort=SExp,
          ~ty=t,
          ~expected=?e,
          kids,
          ks =>
          paren(
            String.concat(
              ~sep=", ",
              List.mapi(List.zip_exn(ls, ks), ~f=(i, ((l, _), k)) =>
                i == drop ? k : l ++ "=" ++ k
              ),
            ),
          )
        );
      | "shuffled" =>
        let (kids, entries) =
          shuffled_entries(
            st,
            ~bare=coin(st, 0.3),
            List.map2_exn(ls, kids, ~f=((l, _), kid) => (l, kid)),
          );
        mk(
          st,
          ~form="exp:labtuple-shuffled",
          ~sort=SExp,
          ~ty=t,
          ~expected=?e,
          kids,
          ks =>
          paren(entries(ks))
        );
      | "extension" =>
        let cut = 1 + int(st, List.length(ls) - 1);
        let group = ps =>
          paren(
            String.concat(
              ~sep=", ",
              List.map(ps, ~f=((l, k)) => l ++ "=" ++ k),
            ),
          );
        let left = List.take(ls, cut);
        let lkids = List.take(kids, cut);
        let rkids = List.drop(kids, cut);
        let right = List.drop(ls, cut);
        let ln =
          mk(st, ~form="exp:labtuple", ~sort=SExp, ~ty=Lab(left), lkids, ks =>
            group(List.zip_exn(List.map(left, ~f=fst), ks))
          );
        let rn =
          mk(st, ~form="exp:labtuple", ~sort=SExp, ~ty=Lab(right), rkids, ks =>
            group(List.zip_exn(List.map(right, ~f=fst), ks))
          );
        mk(
          st,
          ~form="exp:tuple-ext",
          ~sort=SExp,
          ~ty=t,
          ~expected=?e,
          [ln, rn],
          ks =>
          paren(List.nth_exn(ks, 0) ++ " ... " ++ List.nth_exn(ks, 1))
        );
      | "module" =>
        let pats =
          List.map(ls, ~f=((l, c)) =>
            leaf(st, ~form="pat:var", ~sort=SPat, ~ty=c, l)
          );
        let inter =
          List.concat(List.map2_exn(pats, kids, ~f=(p, k) => [p, k]));
        mk(
          st,
          ~form="exp:module-value",
          ~sort=SExp,
          ~ty=t,
          ~expected=?e,
          inter,
          ks => {
            let rec go = ks =>
              switch (ks) {
              | [p, k, ...rest] => ["let " ++ p ++ " = " ++ k, ...go(rest)]
              | _ => []
              };
            "{ " ++ String.concat(~sep="; ", go(ks)) ++ " }";
          },
        );
      | _ =>
        mk(
          st,
          ~form=List.length(ls) == 1 ? "exp:labtuple-single" : "exp:labtuple",
          ~sort=SExp,
          ~ty=t,
          ~expected=?e,
          kids,
          ks =>
          paren(
            String.concat(
              ~sep=", ",
              List.map2_exn(ls, ks, ~f=((l, _), k) => l ++ "=" ++ k),
            ),
          )
        )
      };
    | List(a) =>
      let n = small ? int(st, 2) : int(st, 4);
      let kids = List.init(n, ~f=_ => sub(a, e_elem(st, e)));
      mk(st, ~form="exp:list", ~sort=SExp, ~ty=t, ~expected=?e, kids, ks =>
        "[" ++ String.concat(~sep=", ", ks) ++ "]"
      );
    | Named(n, args) =>
      let vs = variants(st, t');
      switch (vs) {
      | [] => hole(st, t, e)
      | _ =>
        let vs' =
          small ? List.filter(vs, ~f=((_, a)) => Option.is_none(a)) : [];
        let (c, arg) = pick(st, List.is_empty(vs') ? vs : vs');
        let needs_asc =
          !List.is_empty(args)
          && (
            switch (Option.map(e, ~f=expand(st))) {
            | Some(Named(n', _)) => !String.equal(n, n')
            | _ => true
            }
          );
        let body =
          switch (arg) {
          | None =>
            leaf(st, ~form="exp:ctor", ~sort=SExp, ~ty=t, ~expected=?e, c)
          | Some(a) =>
            let head = leaf(st, ~form="exp:ctor-head", ~sort=SExp, c);
            let x = sub(a, Some(a));
            mk(
              st,
              ~form="exp:ctor-ap",
              ~sort=SExp,
              ~ty=t,
              ~expected=?e,
              [head, x],
              ks =>
              List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
            );
          };
        if (needs_asc) {
          let tl = typ_leaf(st, ~form="typ:ctor-asc", t);
          mk(
            st,
            ~form="exp:asc",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [body, tl],
            ks =>
            paren(List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1))
          );
        } else {
          body;
        };
      };
    | Forall(a, b) =>
      let tp = leaf(st, ~form="tpat:var", ~sort=STPat, a);
      let body =
        sub(
          ~env={
            ...env,
            tvars: [a, ...env.tvars],
          },
          b,
          e_body(st, a, e),
        );
      mk(
        st,
        ~form="exp:typfun",
        ~sort=SExp,
        ~ty=t,
        ~expected=?e,
        [tp, body],
        ks =>
        paren(
          "typfun " ++ List.nth_exn(ks, 0) ++ " -> " ++ List.nth_exn(ks, 1),
        )
      );
    | TVar(_)
    | Unk => hole(st, t, e)
    };
  let has_intro =
    switch (t') {
    | TVar(_)
    | Unk => false
    | Named(_) => !List.is_empty(variants(st, t'))
    | _ => true
    };
  let fns = fns_returning(st, env, t);
  let any_ty = () => usable_ty(st, env, 1);
  let elim = [
    (
      List.is_empty(fns) || small ? 0 : 12,
      () => {
        let (f, a, inst) = pick(st, fns);
        let fv =
          switch (inst) {
          | None => var_node(st, env, f, f.bty, None)
          | Some(s) =>
            let v = var_node(st, env, f, f.bty, None);
            let tl = typ_leaf(st, ~form="typ:typap", s);
            mk(st, ~form="exp:typap", ~sort=SExp, [v, tl], ks =>
              List.nth_exn(ks, 0) ++ "@<" ++ List.nth_exn(ks, 1) ++ ">"
            );
          };
        let x = sub(a, None);
        mk(st, ~form="exp:ap", ~sort=SExp, ~ty=t, ~expected=?e, [fv, x], ks =>
          List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
        );
      },
    ),
    (
      small ? 0 : 3,
      () => {
        let a = any_ty();
        let f = sub(Arr(a, t), None);
        let x = sub(a, None);
        mk(st, ~form="exp:ap", ~sort=SExp, ~ty=t, ~expected=?e, [f, x], ks =>
          paren(List.nth_exn(ks, 0)) ++ paren(List.nth_exn(ks, 1))
        );
      },
    ),
    (
      small ? 0 : 1,
      () => {
        let a = any_ty();
        let f = hole(st, Arr(a, t), None);
        let x = sub(a, None);
        feature(st, "exp:ap-hole");
        mk(st, ~form="exp:ap", ~sort=SExp, ~ty=t, ~expected=?e, [f, x], ks =>
          List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
        );
      },
    ),
    (
      small
        ? 0
        : (
          switch (t') {
          | Arr(_) => 2
          | _ => 0
          }
        ),
      () => {
        let (a, r) =
          switch (t') {
          | Arr(a, r) => (a, r)
          | _ => (Unk, Unk)
          };
        let b = any_ty();
        let x1 = fresh_name(st, "x");
        let x2 = fresh_name(st, "x");
        let p1 = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=a, x1);
        let p2 = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=b, x2);
        let t1 = typ_leaf(st, ~form="typ:fun-param", a);
        let t2 = typ_leaf(st, ~form="typ:fun-param", b);
        let asc = (p, tl) =>
          mk(st, ~form="pat:asc", ~sort=SPat, [p, tl], ks =>
            paren(List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1))
          );
        let pat =
          mk(
            st,
            ~form="pat:tuple",
            ~sort=SPat,
            [asc(p1, t1), asc(p2, t2)],
            ks =>
            paren(String.concat(~sep=", ", ks))
          );
        let body =
          sub(
            ~env=
              bind(
                env,
                [
                  {
                    name: x1,
                    bty: a,
                    binder: Some(p1.nid),
                  },
                  {
                    name: x2,
                    bty: b,
                    binder: Some(p2.nid),
                  },
                ],
              ),
            r,
            None,
          );
        let fn =
          mk(st, ~form="exp:fun", ~sort=SExp, [pat, body], ks =>
            paren(
              "fun " ++ List.nth_exn(ks, 0) ++ " -> " ++ List.nth_exn(ks, 1),
            )
          );
        let deferral = leaf(st, ~form="exp:deferral", ~sort=SExp, "_");
        let arg = sub(b, Some(b));
        mk(
          st,
          ~form="exp:deferred-ap",
          ~sort=SExp,
          ~ty=t,
          ~expected=?e,
          [fn, deferral, arg],
          ks =>
          List.nth_exn(ks, 0)
          ++ paren(List.nth_exn(ks, 1) ++ ", " ++ List.nth_exn(ks, 2))
        );
      },
    ),
    (
      small ? 0 : 2,
      () => {
        let other = any_ty();
        let l = pick(st, labels);
        let rest =
          List.filter(labels, ~f=l' => !String.equal(l, l'))
          |> List.filter(~f=_ => coin(st, 0.5));
        let ls =
          List.sort([l, ...rest], ~compare=String.compare)
          |> List.map(~f=l' => (l', String.equal(l, l') ? t : other));
        let x = sub(Lab(ls), None);
        let lab = l;
        mk(st, ~form="exp:dot", ~sort=SExp, ~ty=t, ~expected=?e, [x], ks =>
          paren(List.nth_exn(ks, 0)) ++ "." ++ lab
        );
      },
    ),
    (
      small ? 0 : 1,
      () => {
        let other = any_ty();
        let first = coin(st, 0.5);
        let x = sub(t, None);
        let y = sub(other, None);
        let f =
          leaf(
            st,
            ~form="exp:var-builtin",
            ~sort=SExp,
            first ? "fst" : "snd",
          );
        let pair =
          mk(st, ~form="exp:tuple", ~sort=SExp, first ? [x, y] : [y, x], ks =>
            paren(String.concat(~sep=", ", ks))
          );
        mk(
          st,
          ~form=first ? "exp:fst" : "exp:snd",
          ~sort=SExp,
          ~ty=t,
          ~expected=?e,
          [f, pair],
          ks =>
          List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
        );
      },
    ),
    (
      small ? 0 : 3,
      () => {
        let u = coin(st, 0.5) ? holding_ty(st) : usable_ty(st, env, 2);
        let s = sub(u, None);
        case_on(st, env, u, s, t, e, size);
      },
    ),
    (
      small ? 0 : 2,
      () => {
        let c = sub(Bool, Some(Bool));
        let a = sub(t, e);
        let b = sub(t, e);
        mk(st, ~form="exp:if", ~sort=SExp, ~ty=t, ~expected=?e, [c, a, b], ks =>
          paren(
            "if "
            ++ List.nth_exn(ks, 0)
            ++ " then "
            ++ List.nth_exn(ks, 1)
            ++ " else "
            ++ List.nth_exn(ks, 2),
          )
        );
      },
    ),
    (small ? 0 : 4, () => let_(st, env, t, e, size)),
    (
      small ? 0 : 2,
      () => {
        let an = draw_ann(st, ~absent=false);
        ann_feature(st, "asc", an);
        let at = ann_ty(st, an, t);
        let x = sub(t, Some(at));
        let tl = typ_leaf(st, ~form="typ:asc", at);
        mk(st, ~form="exp:asc", ~sort=SExp, ~ty=t, ~expected=?e, [x, tl], ks =>
          paren(List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1))
        );
      },
    ),
    (
      small
        ? 0
        : (
          switch (t') {
          | List(_) => 7
          | _ => 0
          }
        ),
      () =>
        if (coin(st, 0.4)) {
          let a =
            switch (t') {
            | List(a) => a
            | _ => Unk
            };
          let h = sub(a, e_elem(st, e));
          let tl = sub(t, e);
          mk(
            st, ~form="exp:cons", ~sort=SExp, ~ty=t, ~expected=?e, [h, tl], ks =>
            paren(List.nth_exn(ks, 0) ++ " :: " ++ List.nth_exn(ks, 1))
          );
        } else {
          let x = sub(t, e);
          let y = sub(t, e);
          mk(
            st,
            ~form="exp:concat",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [x, y],
            ks =>
            paren(List.nth_exn(ks, 0) ++ " @ " ++ List.nth_exn(ks, 1))
          );
        },
    ),
    (
      small
        ? 0
        : (
          switch (t') {
          | Int => 11
          | Bool => 10
          | Float => 14
          | _ => 0
          }
        ),
      () => {
        let (form, op, a) =
          switch (t') {
          | Int =>
            pick(
              st,
              [
                ("exp:binop-int", "+", Int),
                ("exp:binop-int", "+", Int),
                ("exp:binop-int", "*", Int),
                ("exp:binop-int", "*", Int),
                ("exp:binop-int", "-", Int),
                ("exp:binop-int", "/", Int),
                ("exp:binop-int", "/", Int),
              ],
            )
          | Float =>
            pick(
              st,
              [
                ("exp:binop-float", "+.", Float),
                ("exp:binop-float", "*.", Float),
              ],
            )
          | _ =>
            pick(
              st,
              [
                ("exp:binop-bool", "&&", Bool),
                ("exp:binop-bool", "&&", Bool),
                ("exp:binop-bool", "||", Bool),
                ("exp:binop-bool", "||", Bool),
                ("exp:cmp", "<", Int),
                ("exp:cmp", ">", Int),
                ("exp:cmp", ">", Int),
                ("exp:cmp", "<.", Float),
                ("exp:cmp", "<.", Float),
                ("exp:cmp", "==", pick(st, [Int, Bool, Str, Float])),
              ],
            )
          };
        if (!Poly.equal(t', Float) && coin(st, 0.3)) {
          let x = sub(t, Some(t));
          let (uform, u) =
            switch (t') {
            | Int => ("exp:neg", "-")
            | _ => ("exp:not", "!")
            };
          mk(st, ~form=uform, ~sort=SExp, ~ty=t, ~expected=?e, [x], ks =>
            paren(u ++ paren(List.nth_exn(ks, 0)))
          );
        } else {
          let oe = String.equal(op, "==") ? Some(Unk) : Some(a);
          let x = sub(a, oe);
          let y = sub(a, oe);
          mk(st, ~form, ~sort=SExp, ~ty=t, ~expected=?e, [x, y], ks =>
            paren(
              List.nth_exn(ks, 0) ++ " " ++ op ++ " " ++ List.nth_exn(ks, 1),
            )
          );
        };
      },
    ),
    (
      small
        ? 0
        : (
          switch (t') {
          | Int => 1
          | _ => 0
          }
        ),
      () => {
        let x = sub(Int, Some(Int));
        let f =
          var_node(
            st,
            env,
            {
              name: "abs_int",
              bty: Arr(Int, Int),
              binder: None,
            },
            Arr(Int, Int),
            None,
          );
        mk(
          st, ~form="exp:builtin", ~sort=SExp, ~ty=t, ~expected=?e, [f, x], ks =>
          List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
        );
      },
    ),
    (
      small ? 0 : 1,
      () => {
        let c = sub(Bool, Some(Bool));
        let b = sub(t, e);
        let test =
          mk(st, ~form="exp:test", ~sort=SExp, ~ty=Unit, [c], ks =>
            "test " ++ List.nth_exn(ks, 0) ++ " end"
          );
        mk(
          st, ~form="exp:seq", ~sort=SExp, ~ty=t, ~expected=?e, [test, b], ks =>
          paren(List.nth_exn(ks, 0) ++ "; " ++ List.nth_exn(ks, 1))
        );
      },
    ),
    (
      small ? 0 : 1,
      () =>
        switch (int(st, 5)) {
        | 0 =>
          let h = hole(st, Unk, None);
          let c = sub(Bool, Some(Bool));
          let b = sub(t, e);
          let test =
            mk(st, ~form="exp:hinted-test", ~sort=SExp, ~ty=Unit, [h, c], ks =>
              "hint "
              ++ List.nth_exn(ks, 0)
              ++ " test "
              ++ List.nth_exn(ks, 1)
              ++ " end"
            );
          mk(
            st,
            ~form="exp:seq",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [test, b],
            ks =>
            paren(List.nth_exn(ks, 0) ++ "; " ++ List.nth_exn(ks, 1))
          );
        | 1 =>
          let c = hole(st, Unk, None);
          let b = sub(t, e);
          mk(
            st,
            ~form="exp:filter",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [c, b],
            ks =>
            paren(
              "hide " ++ List.nth_exn(ks, 0) ++ " in " ++ List.nth_exn(ks, 1),
            )
          );
        | 2 =>
          let a = gen_ty_base(st);
          let x = fresh_var(st, env);
          let pv = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=a, x);
          let tl = typ_leaf(st, ~form="typ:fun-param", a);
          let px =
            mk(st, ~form="pat:asc", ~sort=SPat, ~ty=a, [pv, tl], ks =>
              List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1)
            );
          let xb = {
            name: x,
            bty: a,
            binder: Some(pv.nid),
          };
          let def = sub(~env=bind(env, [xb]), t, None);
          let f = fresh_name(st, "f");
          let pf = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=Arr(a, t), f);
          let p =
            mk(
              st,
              ~form="pat:fun-def",
              ~sort=SPat,
              ~ty=Arr(a, t),
              [pf, px],
              ks =>
              List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
            );
          let fb = {
            name: f,
            bty: Arr(a, t),
            binder: Some(pf.nid),
          };
          let fv = var_node(st, env, fb, Arr(a, t), None);
          let arg = sub(a, Some(a));
          let use =
            mk(st, ~form="exp:ap", ~sort=SExp, ~ty=t, [fv, arg], ks =>
              List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
            );
          mk(
            st,
            ~form="exp:let",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [p, def, use],
            ks =>
            paren(
              "let "
              ++ List.nth_exn(ks, 0)
              ++ " = "
              ++ List.nth_exn(ks, 1)
              ++ " in "
              ++ List.nth_exn(ks, 2),
            )
          );

        | _ =>
          leaf(
            st,
            ~form="exp:undefined",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            "undefined",
          )
        },
    ),
    (small ? 0 : 3, () => binder_forms(st, env, t, e, size)),
    (small ? 0 : 4, () => surface_forms(st, env, t, e, size)),
    (
      small
        ? 0
        : (
          switch (t') {
          | Arr(_) => 1
          | _ => 0
          }
        ),
      () => {
        let an = draw_ann(st, ~absent=false);
        ann_feature(st, "fix", an);
        let at = ann_ty(st, an, t);
        let f = fresh_var(st, env);
        let pv = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=t, f);
        let tl = typ_leaf(st, ~form="typ:fix", at);
        let p =
          mk(st, ~form="pat:asc", ~sort=SPat, ~ty=t, [pv, tl], ks =>
            paren(List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1))
          );
        let body =
          sub(
            ~env=
              bind(
                env,
                [
                  {
                    name: f,
                    bty: t,
                    binder: Some(pv.nid),
                  },
                ],
              ),
            t,
            e_join(st, e, at),
          );
        mk(
          st, ~form="exp:fix", ~sort=SExp, ~ty=t, ~expected=?e, [p, body], ks =>
          paren(
            "fix " ++ List.nth_exn(ks, 0) ++ " -> " ++ List.nth_exn(ks, 1),
          )
        );
      },
    ),
    (small ? 0 : 2, () => module_(st, env, t, e, size)),
    (
      small || List.is_empty(env.modules) ? 0 : 3,
      () => {
        let cands =
          List.concat_map(env.modules, ~f=((m, members, _)) =>
            List.filter_map(members, ~f=((l, lt)) =>
              ty_equal(st, lt, t) ? Some((m, l)) : None
            )
          );
        switch (cands) {
        | [] => hole(st, t, e)
        | _ =>
          let (m, l) = pick(st, cands);
          let head = leaf(st, ~form="exp:module-name", ~sort=SExp, m);
          mk(
            st,
            ~form="exp:module-dot",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [head],
            ks =>
            List.nth_exn(ks, 0) ++ "." ++ l
          );
        };
      },
    ),
    (
      small ? 0 : 1,
      () => {
        let tl = typ_leaf(st, ~form="typ:use", Int);
        let b = sub(t, e);
        mk(st, ~form="exp:use", ~sort=SExp, ~ty=t, ~expected=?e, [tl, b], ks =>
          paren(
            "use " ++ List.nth_exn(ks, 0) ++ " in " ++ List.nth_exn(ks, 1),
          )
        );
      },
    ),
    (
      small ? 0 : 1,
      () => {
        let name = fresh_name(st, "U");
        let def = gen_ty(st, env, 1);
        let tp = leaf(st, ~form="tpat:alias", ~sort=STPat, name);
        let tl = typ_leaf(st, ~form="typ:alias-def", def);
        let saved = st.decls;
        declare(
          st,
          {
            dname: name,
            params: [],
            dbody: DAbs(def),
          },
        );
        let b =
          coin(st, 0.85)
            ? let_(~of_=Named(name, []), st, env, t, e, size - 1)
            : sub(t, e);
        st.decls = saved;
        mk(
          st,
          ~form="exp:tyalias",
          ~sort=SExp,
          ~ty=t,
          ~expected=?e,
          [tp, tl, b],
          ks =>
          paren(
            "type "
            ++ List.nth_exn(ks, 0)
            ++ " = "
            ++ List.nth_exn(ks, 1)
            ++ " in "
            ++ List.nth_exn(ks, 2),
          )
        );
      },
    ),
  ];
  ignore(distract);
  let is_used = b =>
    switch (b.binder) {
    | Some(bn) => List.exists(st.uses, ~f=((_, used)) => used == bn)
    | None => true
    };
  let unused = List.filter(env.vars, ~f=b => visible(env, b) && !is_used(b));
  let fits = b =>
    ty_equal(st, b.bty, t)
    || (
      switch (expand(st, b.bty)) {
      | Arr(_, r) => ty_equal(st, r, t)
      | Int => ty_equal(st, t, Bool)
      | _ => false
      }
    );
  let usable =
    !small || coin(st, 0.45) ? unused : List.filter(unused, ~f=fits);
  switch (usable) {
  | [_, ..._] when size > (-2) && coin(st, 0.9) =>
    put_to_use(st, env, pick(st, List.take(usable, 4)), t, e, size)
  | _ =>
    weighted(
      st,
      [
        (has_intro ? 5 : 0, intro),
        (Option.is_some(lit()) ? 3 : 0, () => Option.value_exn(lit())),
        (
          List.is_empty(vars) ? 0 : small ? 30 : 16,
          () => var_node(st, env, pick(st, vars), t, e),
        ),
        (small ? 2 : 1, () => hole(st, t, e)),
        ...elim,
      ],
    )
  };
}
and case_on = (st, env, u, s, t, e, size) => {
  let arms =
    List.map(case_pats(st, env, u, size), ~f=((p, bs)) =>
      [p, gen(st, bind(env, bs), t, e, size - 1)]
    );
  mk(
    st,
    ~form="exp:case",
    ~sort=SExp,
    ~ty=t,
    ~expected=?e,
    [s, ...List.concat(arms)],
    ks => {
      let rec go = ks =>
        switch (ks) {
        | [p, b, ...rest] => [" | " ++ p ++ " => " ++ b, ...go(rest)]
        | _ => []
        };
      paren(
        "case "
        ++ List.hd_exn(ks)
        ++ String.concat(~sep="", go(List.tl_exn(ks)))
        ++ " end",
      );
    },
  );
}
and put_to_use = (st, env, b, t, e, size) => {
  let sub = (~env=env, t, e) => gen(st, env, t, e, size - 1);
  let v = (~t=b.bty, ~e=?, ()) => var_node(st, env, b, t, e);
  let nth = List.nth_exn;
  let applied = (~e=?, f, a, r) => {
    let x = gen(st, env, a, None, Int.min(size - 1, 1));
    mk(st, ~form="exp:ap", ~sort=SExp, ~ty=r, ~expected=?e, [f, x], ks =>
      nth(ks, 0) ++ paren(nth(ks, 1))
    );
  };
  let named = (u, def, p, bs) => {
    ignore(u);
    let body = sub(~env=bind(env, bs), t, e);
    mk(
      st, ~form="exp:let", ~sort=SExp, ~ty=t, ~expected=?e, [p, def, body], ks =>
      paren(
        "let " ++ nth(ks, 0) ++ " = " ++ nth(ks, 1) ++ " in " ++ nth(ks, 2),
      )
    );
  };
  let taken_apart = (u, def) => {
    let (p, bs, _) =
      gen_pat(st, env, u, None, ~refutable=false, Int.max(1, size));
    named(u, def, p, bs);
  };
  if (ty_equal(st, b.bty, t)) {
    v(~t, ~e?, ());
  } else {
    switch (expand(st, b.bty)) {
    | Arr(a, r) when ty_equal(st, r, t) => applied(~e?, v(), a, t)
    | Arr(a, r) =>
      let def = applied(v(), a, r);
      taken_apart(r, def);
    | Forall(x, body) =>
      let f = v();
      let tl = typ_leaf(st, ~form="typ:typap", Int);
      let u = subst(x, Int, body);
      let def =
        mk(st, ~form="exp:typap", ~sort=SExp, ~ty=u, [f, tl], ks =>
          nth(ks, 0) ++ "@<" ++ nth(ks, 1) ++ ">"
        );
      taken_apart(u, def);
    | Bool =>
      let c = v(~e=Bool, ());
      let a = sub(t, e);
      let b = sub(t, e);
      mk(st, ~form="exp:if", ~sort=SExp, ~ty=t, ~expected=?e, [c, a, b], ks =>
        paren(
          "if "
          ++ nth(ks, 0)
          ++ " then "
          ++ nth(ks, 1)
          ++ " else "
          ++ nth(ks, 2),
        )
      );
    | Int when ty_equal(st, t, Bool) =>
      let x = v(~e=Int, ());
      let y = sub(Int, Some(Int));
      mk(st, ~form="exp:cmp", ~sort=SExp, ~ty=t, ~expected=?e, [x, y], ks =>
        paren(nth(ks, 0) ++ " < " ++ nth(ks, 1))
      );
    | TVar(_)
    | Unk
    | Unit =>
      named(
        b.bty,
        v(),
        leaf(st, ~form="pat:wild", ~sort=SPat, ~ty=b.bty, "_"),
        [],
      )
    | Prod(_)
    | Lab(_) when coin(st, 0.6) => taken_apart(b.bty, v())
    | _ => case_on(st, env, b.bty, v(), t, e, size)
    };
  };
}
and let_ = (~of_=?, st, env, t, e, size) => {
  let u =
    switch (of_) {
    | Some(u) => u
    | None =>
      weighted(
        st,
        [
          (3, () => usable_ty(st, env, 1 + int(st, 2))),
          (1, () => t),
          (2, () => Arr(usable_ty(st, env, 1), t)),
        ],
      )
    };
  let shape = int(st, 3);
  let (p, bs, psyn) =
    switch (shape) {
    | 0 =>
      let an = draw_ann(st, ~absent=true);
      ann_feature(st, "let", an);
      let x = fresh_var(st, env);
      let pv = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=u, x);
      let bs = [
        {
          name: x,
          bty: u,
          binder: Some(pv.nid),
        },
      ];
      switch (an) {
      | Absent => (pv, bs, Unk)
      | _ =>
        let at = ann_ty(st, an, u);
        let tl = typ_leaf(st, ~form="typ:let", at);
        (
          mk(st, ~form="pat:asc", ~sort=SPat, ~ty=u, [pv, tl], ks =>
            List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1)
          ),
          bs,
          at,
        );
      };
    | _ => gen_pat(st, env, u, None, ~refutable=false, size - 1)
    };
  let def_e = all_unknown(psyn) ? None : Some(psyn);
  let def_env =
    List.fold(bs, ~init=env, ~f=(env, b) =>
      in_definition_of(st, b.name, u, env)
    );
  let def = gen(st, def_env, u, def_e, size - 1);
  let multi =
    switch (expand(st, u)) {
    | Forall(_) => true
    | _ => false
    };
  if (multi) {
    feature(st, "binding:poly");
  };
  let body = gen(st, bind(env, bs), t, e, size - 1);
  mk(st, ~form="exp:let", ~sort=SExp, ~ty=t, ~expected=?e, [p, def, body], ks =>
    paren(
      "let "
      ++ List.nth_exn(ks, 0)
      ++ " = "
      ++ List.nth_exn(ks, 1)
      ++ " in "
      ++ List.nth_exn(ks, 2),
    )
  );
}
and binder_forms = (st, env, t, e, size) => {
  let sub = (t, e) => gen(st, env, t, e, size - 1);
  let nth = List.nth_exn;
  let typfun = (~form, binder, args) => {
    let body = sub(t, None);
    let tp = leaf(st, ~form, ~sort=STPat, binder);
    let tf =
      mk(st, ~form="exp:typfun", ~sort=SExp, [tp, body], ks =>
        paren("typfun " ++ nth(ks, 0) ++ " -> " ++ nth(ks, 1))
      );
    let arg = leaf(st, ~form="typ:typap-arg", ~sort=STyp, args);
    mk(st, ~form="exp:typap", ~sort=SExp, ~ty=t, ~expected=?e, [tf, arg], ks =>
      paren(nth(ks, 0) ++ "@<" ++ nth(ks, 1) ++ ">")
    );
  };
  let module_of = (~form, ~sig_, ~extra, def) => {
    let m = fresh_name(st, "M");
    let mp = leaf(st, ~form="mpat:sig", ~sort=SMPat, m ++ sig_);
    let pu = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=t, "u");
    let mod_node =
      mk(st, ~form="exp:module", ~sort=SExp, [pu, def], ks =>
        "{ let " ++ nth(ks, 0) ++ " = " ++ nth(ks, 1) ++ extra ++ " }"
      );
    let head = leaf(st, ~form="exp:module-name", ~sort=SExp, m);
    let dot =
      mk(st, ~form="exp:module-dot", ~sort=SExp, ~ty=t, [head], ks =>
        nth(ks, 0) ++ ".u"
      );
    mk(st, ~form, ~sort=SExp, ~ty=t, ~expected=?e, [mp, mod_node, dot], ks =>
      paren(
        "module "
        ++ nth(ks, 0)
        ++ " = "
        ++ nth(ks, 1)
        ++ " in "
        ++ nth(ks, 2),
      )
    );
  };
  switch (int(st, 7)) {
  | 0
  | 6 =>
    let a = fresh_name(st, "a");
    let b = fresh_name(st, "a");
    typfun(~form="tpat:tuple", a ++ ", " ++ b, "Int, Bool");
  | 1 => typfun(~form="tpat:parens", paren(fresh_name(st, "a")), "Int")
  | 2 => typfun(~form="tpat:hole", "?", "Int")
  | 3 =>
    module_of(~form="exp:module-hole", ~sig_="", ~extra="; ?", sub(t, None))
  | 4 =>
    module_of(
      ~form="exp:module-sighole",
      ~sig_=" : { let u : " ++ show(t) ++ "; ? }",
      ~extra="",
      sub(t, Some(t)),
    )
  | _ =>
    let m = fresh_name(st, "M");
    let n = fresh_name(st, "M");
    let pu = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=t, "u");
    let inner =
      mk(st, ~form="exp:module", ~sort=SExp, [pu, sub(t, None)], ks =>
        "{ let " ++ nth(ks, 0) ++ " = " ++ nth(ks, 1) ++ " }"
      );
    let np = leaf(st, ~form="mpat:var", ~sort=SMPat, n);
    let outer =
      mk(st, ~form="exp:module", ~sort=SExp, [np, inner], ks =>
        "{ module " ++ nth(ks, 0) ++ " = " ++ nth(ks, 1) ++ " }"
      );
    let mp =
      coin(st, 0.5)
        ? leaf(st, ~form="mpat:var", ~sort=SMPat, m)
        : leaf(
            st,
            ~form="mpat:sig",
            ~sort=SMPat,
            m ++ " : { module " ++ n ++ " : { let u : " ++ show(t) ++ " } }",
          );
    let head = leaf(st, ~form="exp:module-name", ~sort=SExp, m);
    let mid =
      mk(st, ~form="exp:module-dot", ~sort=SExp, [head], ks =>
        nth(ks, 0) ++ "." ++ n
      );
    let dot =
      mk(st, ~form="exp:module-dot", ~sort=SExp, ~ty=t, [mid], ks =>
        nth(ks, 0) ++ ".u"
      );
    mk(
      st,
      ~form="exp:module-decl",
      ~sort=SExp,
      ~ty=t,
      ~expected=?e,
      [mp, outer, dot],
      ks =>
      paren(
        "module "
        ++ nth(ks, 0)
        ++ " = "
        ++ nth(ks, 1)
        ++ " in "
        ++ nth(ks, 2),
      )
    );
  };
}
and surface_forms = (st, env, t, e, size) => {
  let sub = e => gen(st, env, t, e, size - 1);
  let nth = List.nth_exn;
  let var = (~ty=?, name) =>
    leaf(st, ~form="exp:var", ~sort=SExp, ~ty?, name);
  let pvar = (~ty=?, name) =>
    leaf(st, ~form="pat:var", ~sort=SPat, ~ty?, name);
  let lit = leaf(st, ~form="exp:int", ~sort=SExp, ~ty=Int);
  let typ = (~form="typ:written", text) => leaf(st, ~form, ~sort=STyp, text);
  let asc_p = (p, tl) =>
    mk(st, ~form="pat:asc", ~sort=SPat, [p, tl], ks =>
      nth(ks, 0) ++ " : " ++ nth(ks, 1)
    );
  let asc_e = (x, tl) =>
    mk(st, ~form="exp:asc", ~sort=SExp, [x, tl], ks =>
      paren(nth(ks, 0) ++ " : " ++ nth(ks, 1))
    );
  let fn = (p, body) =>
    mk(st, ~form="exp:fun", ~sort=SExp, [p, body], ks =>
      paren("fun " ++ paren(nth(ks, 0)) ++ " -> " ++ nth(ks, 1))
    );
  let ap = (f, x) =>
    mk(st, ~form="exp:ap", ~sort=SExp, ~ty=t, [f, x], ks =>
      nth(ks, 0) ++ paren(nth(ks, 1))
    );
  let typap = (f, arg) =>
    mk(st, ~form="exp:typap", ~sort=SExp, [f, arg], ks =>
      paren(nth(ks, 0) ++ "@<" ++ nth(ks, 1) ++ ">")
    );
  let let_in = (~form, p, def, body) =>
    mk(st, ~form, ~sort=SExp, ~ty=t, ~expected=?e, [p, def, body], ks =>
      paren(
        "let " ++ nth(ks, 0) ++ " = " ++ nth(ks, 1) ++ " in " ++ nth(ks, 2),
      )
    );
  let arg_type = () => typ_leaf(st, ~form="typ:typap", t);
  let components =
    switch (t) {
    | Prod([_, _, ..._] as ts) => ts
    | _ => []
    };
  switch (List.is_empty(components) ? int(st, 20) : 9) {
  | 10
  | 14
  | 19 =>
    let pair =
      mk(st, ~form="exp:tuple", ~sort=SExp, [lit("1"), lit("2")], ks =>
        paren("?=" ++ nth(ks, 0) ++ ", " ++ nth(ks, 1))
      );
    let_in(
      ~form="exp:label-hole",
      leaf(st, ~form="pat:wild", ~sort=SPat, "_"),
      pair,
      sub(e),
    );
  | 12
  | 15
  | 16 =>
    let (f, g) = (fresh_name(st, "f"), fresh_name(st, "g"));
    let (x, y) = (fresh_name(st, "x"), fresh_name(st, "y"));
    let pair = (~form, ~sort, kids) =>
      mk(st, ~form, ~sort, kids, ks => paren(String.concat(~sep=", ", ks)));
    let bool_param = x => asc_p(pvar(x), typ("Bool"));
    let branch =
      mk(
        st,
        ~form="exp:if",
        ~sort=SExp,
        ~ty=t,
        [var(x), sub(None), ap(var(g), var(x))],
        ks =>
        paren(
          "if "
          ++ nth(ks, 0)
          ++ " then "
          ++ nth(ks, 1)
          ++ " else "
          ++ nth(ks, 2),
        )
      );
    let binders = pair(~form="pat:tuple", ~sort=SPat, [pvar(f), pvar(g)]);
    let signature = Prod([Arr(Bool, t), Arr(Bool, t)]);
    let_in(
      ~form="exp:let-rec-mutual",
      coin(st, 0.5)
        ? asc_p(binders, typ_leaf(st, ~form="typ:let", signature)) : binders,
      pair(
        ~form="exp:tuple",
        ~sort=SExp,
        [
          fn(bool_param(x), branch),
          fn(bool_param(y), ap(var(f), var(y))),
        ],
      ),
      ap(var(g), lit("true")),
    );
  | 13
  | 17
  | 18 =>
    let (r, c) = (fresh_name(st, "r"), fresh_name(st, "x"));
    let branch =
      mk(
        st,
        ~form="exp:if",
        ~sort=SExp,
        ~ty=t,
        [var(c), ap(var(r), lit("true")), sub(None)],
        ks =>
        paren(
          "if "
          ++ nth(ks, 0)
          ++ " then "
          ++ nth(ks, 1)
          ++ " else "
          ++ nth(ks, 2),
        )
      );
    let_in(
      ~form="exp:let-rec-first",
      pvar(r),
      fn(asc_p(pvar(c), typ("Bool")), branch),
      ap(var(r), lit("true")),
    );
  | 11 =>
    let (h, a, x) = (
      fresh_name(st, "h"),
      fresh_name(st, "a"),
      fresh_name(st, "x"),
    );
    let_in(
      ~form="exp:omitted-typfun",
      asc_p(
        pvar(h),
        typ(
          paren("poly " ++ a ++ " -> " ++ paren(a ++ " -> " ++ show(t))),
        ),
      ),
      fn(pvar(x), sub(Some(t))),
      ap(typap(var(h), typ("Bool")), lit("true")),
    );
  | 9 when !List.is_empty(components) =>
    let names = List.map(components, ~f=_ => fresh_name(st, "x"));
    let pair = (~form, ~sort, kids) =>
      mk(st, ~form, ~sort, kids, ks => paren(String.concat(~sep=", ", ks)));
    let_in(
      ~form="exp:let-pair",
      pair(~form="pat:tuple", ~sort=SPat, List.map(names, ~f=x => pvar(x))),
      pair(
        ~form="exp:tuple",
        ~sort=SExp,
        List.map(components, ~f=t => gen(st, env, t, None, size - 1)),
      ),
      mk(
        st,
        ~form="exp:tuple",
        ~sort=SExp,
        ~ty=t,
        List.map(names, ~f=x => var(x)),
        ks =>
        paren(String.concat(~sep=", ", ks))
      ),
    );
  | 0 =>
    let (h, a, x) = (
      fresh_name(st, "h"),
      fresh_name(st, "a"),
      fresh_name(st, "x"),
    );
    let_in(
      ~form="exp:implicit-fun",
      pvar(h),
      fn(asc_p(pvar(x), typ(a)), var(x)),
      ap(typap(var(h), arg_type()), sub(Some(t))),
    );
  | 1 =>
    let (h, a, x) = (
      fresh_name(st, "h"),
      fresh_name(st, "a"),
      fresh_name(st, "x"),
    );
    let_in(
      ~form="exp:implicit-ann",
      asc_p(pvar(h), typ(a ++ " -> " ++ a)),
      fn(pvar(x), var(x)),
      ap(typap(var(h), arg_type()), sub(Some(t))),
    );
  | 2 =>
    let (h, a, x) = (
      fresh_name(st, "h"),
      fresh_name(st, "a"),
      fresh_name(st, "x"),
    );
    let_in(
      ~form="exp:implicit-typfun",
      asc_p(
        pvar(h),
        typ(paren("poly " ++ a ++ " -> " ++ paren(a ++ " -> " ++ a))),
      ),
      fn(pvar(x), var(x)),
      ap(typap(var(h), arg_type()), sub(Some(t))),
    );
  | 3 =>
    let (a, b, x) = (
      fresh_name(st, "a"),
      fresh_name(st, "a"),
      fresh_name(st, "x"),
    );
    let tp = leaf(st, ~form="tpat:tuple", ~sort=STPat, a ++ ", " ++ b);
    let tf =
      mk(
        st,
        ~form="exp:typfun2",
        ~sort=SExp,
        [tp, fn(asc_p(pvar(x), typ(b)), var(x))],
        ks =>
        paren("typfun " ++ nth(ks, 0) ++ " -> " ++ nth(ks, 1))
      );
    ap(typap(tf, typ("Bool, " ++ show(t))), sub(Some(t)));
  | 4 =>
    let (x, y) = (fresh_name(st, "x"), fresh_name(st, "x"));
    let p =
      mk(
        st,
        ~form="pat:labtuple",
        ~sort=SPat,
        [asc_p(pvar(x), typ(show(t))), asc_p(pvar(y), typ("Int"))],
        ks =>
        "a=" ++ paren(nth(ks, 0)) ++ ", b=" ++ paren(nth(ks, 1))
      );
    let partial =
      mk(
        st,
        ~form="exp:deferred-named",
        ~sort=SExp,
        [
          fn(p, var(x)),
          lit("1"),
          leaf(st, ~form="exp:deferral", ~sort=SExp, "_"),
        ],
        ks =>
        nth(ks, 0) ++ paren("b=" ++ nth(ks, 1) ++ ", a=" ++ nth(ks, 2))
      );
    ap(
      partial,
      mk(
        st,
        ~form="exp:labtuple-single",
        ~sort=SExp,
        ~ty=Lab([("a", t)]),
        [sub(Some(t))],
        ks =>
        "a=" ++ nth(ks, 0)
      ),
    );
  | 5 =>
    let (g, p, q) = (
      fresh_name(st, "G"),
      fresh_name(st, "p"),
      fresh_name(st, "q"),
    );
    let pair =
      mk(st, ~form="exp:tuple", ~sort=SExp, [sub(Some(t)), lit("1")], ks =>
        paren(String.concat(~sep=", ", ks))
      );
    let body =
      ap(
        leaf(st, ~form="exp:var-builtin", ~sort=SExp, "fst"),
        asc_e(pair, typ(g ++ "(_, Int)" ++ paren(show(t)))),
      );
    let tp =
      leaf(st, ~form="tpat:alias", ~sort=STPat, g ++ paren(p ++ ", " ++ q));
    mk(
      st,
      ~form="typ:deferred-arg",
      ~sort=SExp,
      ~ty=t,
      ~expected=?e,
      [tp, typ(paren(p ++ ", " ++ q)), body],
      ks =>
      paren(
        "type " ++ nth(ks, 0) ++ " = " ++ nth(ks, 1) ++ " in " ++ nth(ks, 2),
      )
    );
  | 6 =>
    let m = fresh_name(st, "M");
    let mp =
      leaf(
        st,
        ~form="mpat:sig",
        ~sort=SMPat,
        m ++ " : { let v : Int; let u : " ++ show(t) ++ " }",
      );
    let mod_node =
      mk(
        st,
        ~form="exp:module",
        ~sort=SExp,
        [pvar("u"), sub(Some(t)), pvar("v"), lit("1")],
        ks =>
        "{ let "
        ++ nth(ks, 0)
        ++ " = "
        ++ nth(ks, 1)
        ++ "; let "
        ++ nth(ks, 2)
        ++ " = "
        ++ nth(ks, 3)
        ++ " }"
      );
    let head = leaf(st, ~form="exp:module-name", ~sort=SExp, m);
    let dot =
      mk(st, ~form="exp:module-dot", ~sort=SExp, ~ty=t, [head], ks =>
        nth(ks, 0) ++ ".u"
      );
    mk(
      st,
      ~form="exp:module-sig-shuffled",
      ~sort=SExp,
      ~ty=t,
      ~expected=?e,
      [mp, mod_node, dot],
      ks =>
      paren(
        "module "
        ++ nth(ks, 0)
        ++ " = "
        ++ nth(ks, 1)
        ++ " in "
        ++ nth(ks, 2),
      )
    );
  | k =>
    let (r, c) = (fresh_name(st, "r"), fresh_name(st, "x"));
    let annotated = k != 8;
    let branch =
      mk(
        st,
        ~form="exp:if",
        ~sort=SExp,
        ~ty=t,
        [
          var(c),
          sub(annotated ? Some(t) : None),
          ap(var(r), leaf(st, ~form="exp:bool", ~sort=SExp, "true")),
        ],
        ks =>
        paren(
          "if "
          ++ nth(ks, 0)
          ++ " then "
          ++ nth(ks, 1)
          ++ " else "
          ++ nth(ks, 2),
        )
      );
    let_in(
      ~form=annotated ? "exp:let-rec-ann" : "exp:let-rec",
      annotated ? asc_p(pvar(r), typ("Bool -> " ++ show(t))) : pvar(r),
      fn(annotated ? pvar(c) : asc_p(pvar(c), typ("Bool")), branch),
      ap(var(r), leaf(st, ~form="exp:bool", ~sort=SExp, "true")),
    );
  };
}
and module_ = (st, env, t, e, size) => {
  let m = fresh_name(st, "M");
  let n = 1 + int(st, 3);
  let members =
    List.init(n, ~f=i =>
      (List.nth_exn(["u", "v", "w"], i), gen_ty(st, env, 1))
    );
  let with_sig = coin(st, 0.5);
  let with_type = coin(st, 0.3);
  let tname = fresh_name(st, "T");
  let tdef = gen_ty_base(st);
  let sig_tys =
    List.map(members, ~f=((l, lt)) =>
      (l, with_sig ? lower(st, ~p=0.3, lt) : Unk)
    );
  let mp =
    leaf(
      st,
      ~form=with_sig ? "mpat:sig" : "mpat:var",
      ~sort=SMPat,
      m
      ++ (
        with_sig
          ? " : { "
            ++ String.concat(
                 ~sep="; ",
                 List.map(sig_tys, ~f=((l, lt)) =>
                   "let " ++ l ++ " : " ++ show(lt)
                 )
                 @ (
                   with_type ? ["type " ++ tname ++ " = " ++ show(tdef)] : []
                 ),
               )
            ++ " }"
          : ""
      ),
    );
  let items =
    List.concat_map(
      List.zip_exn(members, sig_tys),
      ~f=(((l, lt), (_, sigt))) => {
        let p = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=lt, l);
        let d =
          gen(
            st,
            env,
            lt,
            with_sig && !all_unknown(sigt) ? Some(sigt) : None,
            size - 1,
          );
        [p, d];
      },
    )
    @ (
      with_type
        ? [
          leaf(st, ~form="tpat:module-type", ~sort=STPat, tname),
          typ_leaf(st, ~form="typ:module-type", tdef),
        ]
        : []
    );
  let nl = List.length(members);
  let mod_node =
    mk(
      st,
      ~form="exp:module",
      ~sort=SExp,
      items,
      ks => {
        let lets =
          List.init(nl, ~f=i =>
            "let "
            ++ List.nth_exn(ks, 2 * i)
            ++ " = "
            ++ List.nth_exn(ks, 2 * i + 1)
          );
        let types =
          with_type
            ? [
              "type "
              ++ List.nth_exn(ks, 2 * nl)
              ++ " = "
              ++ List.nth_exn(ks, 2 * nl + 1),
            ]
            : [];
        "{ " ++ String.concat(~sep="; ", lets @ types) ++ " }";
      },
    );
  let env' = {
    ...env,
    modules: [(m, members, mp.nid), ...env.modules],
  };
  let body = gen(st, env', t, e, size - 1);
  mk(
    st,
    ~form=with_sig ? "exp:module-sig" : "exp:module-exp",
    ~sort=SExp,
    ~ty=t,
    ~expected=?e,
    [mp, mod_node, body],
    ks =>
    paren(
      "module "
      ++ List.nth_exn(ks, 0)
      ++ " = "
      ++ List.nth_exn(ks, 1)
      ++ " in "
      ++ List.nth_exn(ks, 2),
    )
  );
};

let frame_kinds = [
  "fun-body",
  "tuple-comp",
  "lab-comp",
  "case-arm",
  "let-body",
  "if-branch",
  "list-elem",
  "list-head",
  "list-tail",
  "typfun-body",
  "seq-tail",
  "fix-body",
  "module-body",
  "use-body",
  "asc-join",
  "ctor-arg",
  "ap-arg",
  "let-def",
  "typed-pat-def",
  "sig-member",
  "builtin-arg",
];

let root_kinds = [
  "ann-let",
  "asc",
  "fun-arg",
  "fun-arg-direct",
  "shared-fun-arg",
  "signature",
  "ctor-arg",
  "typed-pattern",
  "builtin",
  "fix-ann",
  "unknown-asc",
  "unknown-hole-fn",
  "unknown-binder",
];

let cur = st => Option.value_exn(st.chain);

let transform = (st, f: option(ty) => option(ty)) => {
  let cs = cur(st);
  cs.csources = List.map(cs.csources, ~f=((n, t)) => (n, f(t)));
};

let reroot = (st, src: int, t: option(ty)) => {
  let cs = cur(st);
  cs.csources = [(src, t)];
};

let add_source = (st, src: int, t: option(ty)) => {
  let cs = cur(st);
  cs.csources = cs.csources @ [(src, t)];
};

let rec chain =
        (st, env: env, t: ty, e: option(ty), left: int, size: int): node =>
  if (left <= 0) {
    let cs = cur(st);
    let n = gen(st, env, t, e, size);
    cs.cat = n.nid;
    cs.cty = t;
    cs.cexp = e;
    feature(st, "focus:" ++ n.form);
    n;
  } else {
    let t' = expand(st, t);
    let next = (~env=env, t, e) => chain(st, env, t, e, left - 1, size);
    let d = (~env=env, t, e) => {
      let n = gen(st, env, t, e, size - 1);
      chain_note_distractor(st, n);
      n;
    };
    let framed = (kind, nid, n) => {
      let cs = cur(st);
      cs.cframes = [(nid, kind), ...cs.cframes];
      feature(st, "frame:" ++ kind);
      ignore(n);
    };
    let any_ty = () => usable_ty(st, env, 2);
    let choices = [
      (
        switch (t') {
        | Arr(_) => 4
        | _ => 0
        },
        () => {
          let (a, b) =
            switch (t') {
            | Arr(a, b) => (a, b)
            | _ => (Unk, Unk)
            };
          let nid = fresh_nid(st);
          let an = draw_ann(st, ~absent=true);
          ann_feature(st, "fun", an);
          let at = ann_ty(st, an, a);
          let (p, bs, _) =
            gen_pat(
              st,
              env,
              a,
              Poly.equal(an, Absent) ? e_dom(st, e) : Some(at),
              ~refutable=false,
              size - 1,
            );
          let p =
            switch (an) {
            | Absent => p
            | _ =>
              let tl = typ_leaf(st, ~form="typ:fun-param", at);
              mk(
                st,
                ~form="pat:asc",
                ~sort=SPat,
                ~ty=a,
                ~expected=?e_dom(st, e),
                [p, tl],
                ks =>
                paren(List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1))
              );
            };
          framed("fun-body", nid, ());
          transform(st, e_cod(st));
          let body = next(~env=bind(env, bs), b, e_cod(st, e));
          mk(
            ~nid,
            st,
            ~form="exp:fun",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [p, body],
            ks =>
            paren(
              "fun " ++ List.nth_exn(ks, 0) ++ " -> " ++ List.nth_exn(ks, 1),
            )
          );
        },
      ),
      (
        switch (t') {
        | Prod(_) => 4
        | _ => 0
        },
        () => {
          let ts =
            switch (t') {
            | Prod(ts) => ts
            | _ => []
            };
          let i = int(st, List.length(ts));
          let nid = fresh_nid(st);
          framed("tuple-comp", nid, ());
          transform(st, e_comp(st, i));
          let kids =
            List.mapi(ts, ~f=(j, c) =>
              j == i ? next(c, e_comp(st, j, e)) : d(c, e_comp(st, j, e))
            );
          mk(
            ~nid,
            st,
            ~form="exp:tuple",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            kids,
            ks =>
            paren(String.concat(~sep=", ", ks))
          );
        },
      ),
      (
        switch (t') {
        | Lab(_) => 4
        | _ => 0
        },
        () => {
          let ls =
            switch (t') {
            | Lab(ls) => ls
            | _ => []
            };
          let i = int(st, List.length(ls));
          let nid = fresh_nid(st);
          framed("lab-comp", nid, ());
          transform(st, e_comp(st, i));
          let kids =
            List.mapi(ls, ~f=(j, (_, c)) =>
              j == i ? next(c, e_comp(st, j, e)) : d(c, e_comp(st, j, e))
            );
          let known_lab =
            switch (Option.map(e, ~f=expand(st))) {
            | Some(Lab(_)) => true
            | _ => false
            };
          let style =
            known_lab && List.length(ls) >= 2
              ? pick(st, ["full", "full", "unlabelled", "partial"]) : "full";
          feature(st, "frame:lab-comp:" ++ style);
          mk(
            ~nid,
            st,
            ~form="exp:labtuple",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            kids,
            ks =>
            paren(
              String.concat(
                ~sep=", ",
                List.mapi(List.zip_exn(ls, ks), ~f=(j, ((l, _), k)) =>
                  switch (style) {
                  | "unlabelled" => k
                  | "partial" when j == i => k
                  | _ => l ++ "=" ++ k
                  }
                ),
              ),
            )
          );
        },
      ),
      (
        3,
        () => {
          let u = any_ty();
          let nid = fresh_nid(st);
          framed("case-arm", nid, ());
          let s = d(u, None);
          let pats = case_pats(st, env, u, size);
          let carrier = int(st, List.length(pats));
          let arms =
            List.mapi(
              pats,
              ~f=(j, (p, bs)) => {
                let env = bind(env, bs);
                [p, j == carrier ? next(~env, t, e) : d(~env, t, e)];
              },
            );
          mk(
            ~nid,
            st,
            ~form="exp:case",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [s, ...List.concat(arms)],
            ks => {
              let rec go = ks =>
                switch (ks) {
                | [p, b, ...rest] => [
                    " | " ++ p ++ " => " ++ b,
                    ...go(rest),
                  ]
                | _ => []
                };
              paren(
                "case "
                ++ List.hd_exn(ks)
                ++ String.concat(~sep="", go(List.tl_exn(ks)))
                ++ " end",
              );
            },
          );
        },
      ),
      (
        3,
        () => {
          let u = any_ty();
          let nid = fresh_nid(st);
          framed("let-body", nid, ());
          let (p, bs, psyn) =
            gen_pat(st, env, u, None, ~refutable=false, size - 1);
          let def = d(u, all_unknown(psyn) ? None : Some(psyn));
          let body = next(~env=bind(env, bs), t, e);
          mk(
            ~nid,
            st,
            ~form="exp:let",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [p, def, body],
            ks =>
            paren(
              "let "
              ++ List.nth_exn(ks, 0)
              ++ " = "
              ++ List.nth_exn(ks, 1)
              ++ " in "
              ++ List.nth_exn(ks, 2),
            )
          );
        },
      ),
      (
        2,
        () => {
          let nid = fresh_nid(st);
          framed("if-branch", nid, ());
          let c = d(Bool, Some(Bool));
          let first = coin(st, 0.5);
          let a = first ? next(t, e) : d(t, e);
          let b = first ? d(t, e) : next(t, e);
          mk(
            ~nid,
            st,
            ~form="exp:if",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [c, a, b],
            ks =>
            paren(
              "if "
              ++ List.nth_exn(ks, 0)
              ++ " then "
              ++ List.nth_exn(ks, 1)
              ++ " else "
              ++ List.nth_exn(ks, 2),
            )
          );
        },
      ),
      (
        switch (t') {
        | List(_) => 36
        | _ => 0
        },
        () => {
          let a =
            switch (t') {
            | List(a) => a
            | _ => Unk
            };
          let nid = fresh_nid(st);
          let frame = int(st, 3);
          switch (frame == 2 && Poly.equal(e, Some(Unk)) ? 1 : frame) {
          | 0 =>
            framed("list-elem", nid, ());
            transform(st, e_elem(st));
            let n = 1 + int(st, 3);
            let i = int(st, n);
            let kids =
              List.init(n, ~f=j =>
                j == i ? next(a, e_elem(st, e)) : d(a, e_elem(st, e))
              );
            mk(
              ~nid,
              st,
              ~form="exp:list",
              ~sort=SExp,
              ~ty=t,
              ~expected=?e,
              kids,
              ks =>
              "[" ++ String.concat(~sep=", ", ks) ++ "]"
            );
          | 1 =>
            framed("list-head", nid, ());
            transform(st, e_elem(st));
            let h = next(a, e_elem(st, e));
            let tl = d(t, e);
            mk(
              ~nid,
              st,
              ~form="exp:cons",
              ~sort=SExp,
              ~ty=t,
              ~expected=?e,
              [h, tl],
              ks =>
              paren(List.nth_exn(ks, 0) ++ " :: " ++ List.nth_exn(ks, 1))
            );
          | _ =>
            framed("list-tail", nid, ());
            let h = d(a, e_elem(st, e));
            let tl = next(t, e);
            mk(
              ~nid,
              st,
              ~form="exp:cons",
              ~sort=SExp,
              ~ty=t,
              ~expected=?e,
              [h, tl],
              ks =>
              paren(List.nth_exn(ks, 0) ++ " :: " ++ List.nth_exn(ks, 1))
            );
          };
        },
      ),
      (
        switch (t') {
        | Forall(_) => 8
        | _ => 0
        },
        () => {
          let (a, b) =
            switch (t') {
            | Forall(a, b) => (a, b)
            | _ => ("a", Unk)
            };
          let nid = fresh_nid(st);
          framed("typfun-body", nid, ());
          transform(st, e_body(st, a));
          let tp = leaf(st, ~form="tpat:var", ~sort=STPat, a);
          let body =
            next(
              ~env={
                ...env,
                tvars: [a, ...env.tvars],
              },
              b,
              e_body(st, a, e),
            );
          mk(
            ~nid,
            st,
            ~form="exp:typfun",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [tp, body],
            ks =>
            paren(
              "typfun "
              ++ List.nth_exn(ks, 0)
              ++ " -> "
              ++ List.nth_exn(ks, 1),
            )
          );
        },
      ),
      (
        1,
        () => {
          let nid = fresh_nid(st);
          framed("seq-tail", nid, ());
          let c = d(Bool, Some(Bool));
          let test =
            mk(st, ~form="exp:test", ~sort=SExp, ~ty=Unit, [c], ks =>
              "test " ++ List.nth_exn(ks, 0) ++ " end"
            );
          let b = next(t, e);
          mk(
            ~nid,
            st,
            ~form="exp:seq",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [test, b],
            ks =>
            paren(List.nth_exn(ks, 0) ++ "; " ++ List.nth_exn(ks, 1))
          );
        },
      ),
      (
        switch (t') {
        | Arr(_) => 3
        | _ => 0
        },
        () => {
          let nid = fresh_nid(st);
          framed("fix-body", nid, ());
          let an = draw_ann(st, ~absent=false);
          ann_feature(st, "fix", an);
          let at = ann_ty(st, an, t);
          let f = fresh_var(st, env);
          let pv = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=t, f);
          let tl = typ_leaf(st, ~form="typ:fix", at);
          add_source(st, tl.nid, Some(at));
          let p =
            mk(st, ~form="pat:asc", ~sort=SPat, ~ty=t, [pv, tl], ks =>
              paren(List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1))
            );
          let body =
            next(
              ~env=
                bind(
                  env,
                  [
                    {
                      name: f,
                      bty: t,
                      binder: Some(pv.nid),
                    },
                  ],
                ),
              t,
              e_join(st, e, at),
            );
          mk(
            ~nid,
            st,
            ~form="exp:fix",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [p, body],
            ks =>
            paren(
              "fix " ++ List.nth_exn(ks, 0) ++ " -> " ++ List.nth_exn(ks, 1),
            )
          );
        },
      ),
      (
        1,
        () => {
          let nid = fresh_nid(st);
          framed("module-body", nid, ());
          let m = fresh_name(st, "M");
          let lt = gen_ty(st, env, 1);
          let mp = leaf(st, ~form="mpat:var", ~sort=SMPat, m);
          let p = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=lt, "u");
          let def = d(lt, None);
          let mod_node =
            mk(st, ~form="exp:module", ~sort=SExp, [p, def], ks =>
              "{ let "
              ++ List.nth_exn(ks, 0)
              ++ " = "
              ++ List.nth_exn(ks, 1)
              ++ " }"
            );
          let body =
            next(
              ~env={
                ...env,
                modules: [(m, [("u", lt)], mp.nid), ...env.modules],
              },
              t,
              e,
            );
          mk(
            ~nid,
            st,
            ~form="exp:module-exp",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [mp, mod_node, body],
            ks =>
            paren(
              "module "
              ++ List.nth_exn(ks, 0)
              ++ " = "
              ++ List.nth_exn(ks, 1)
              ++ " in "
              ++ List.nth_exn(ks, 2),
            )
          );
        },
      ),
      (
        1,
        () => {
          let nid = fresh_nid(st);
          framed("use-body", nid, ());
          let tl = typ_leaf(st, ~form="typ:use", Int);
          let b = next(t, e);
          mk(
            ~nid,
            st,
            ~form="exp:use",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [tl, b],
            ks =>
            paren(
              "use " ++ List.nth_exn(ks, 0) ++ " in " ++ List.nth_exn(ks, 1),
            )
          );
        },
      ),
      (
        2,
        () => {
          let nid = fresh_nid(st);
          framed("asc-join", nid, ());
          let an = draw_ann(st, ~absent=false);
          ann_feature(st, "asc", an);
          let at = ann_ty(st, an, t);
          let tl = typ_leaf(st, ~form="typ:asc", at);
          reroot(st, tl.nid, Some(at));
          let x = next(t, Some(at));
          mk(
            ~nid,
            st,
            ~form="exp:asc",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [x, tl],
            ks =>
            paren(List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1))
          );
        },
      ),
      (
        2,
        () => {
          let a = any_ty();
          let nid = fresh_nid(st);
          framed("ap-arg", nid, ());
          let an = draw_ann(st, ~absent=false);
          ann_feature(st, "fun", an);
          let at = ann_ty(st, an, a);
          let z = fresh_name(st, "z");
          let pv = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=a, z);
          let tl = typ_leaf(st, ~form="typ:fun-param", at);
          let p =
            mk(st, ~form="pat:asc", ~sort=SPat, ~ty=a, [pv, tl], ks =>
              paren(List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1))
            );
          let body =
            d(
              ~env=
                bind(
                  env,
                  [
                    {
                      name: z,
                      bty: a,
                      binder: Some(pv.nid),
                    },
                  ],
                ),
              t,
              None,
            );
          let fn =
            mk(st, ~form="exp:fun", ~sort=SExp, ~ty=Arr(a, t), [p, body], ks =>
              paren(
                "fun "
                ++ List.nth_exn(ks, 0)
                ++ " -> "
                ++ List.nth_exn(ks, 1),
              )
            );
          reroot(st, tl.nid, Some(at));
          let x = next(a, Some(at));
          mk(
            ~nid,
            st,
            ~form="exp:ap",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [fn, x],
            ks =>
            List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
          );
        },
      ),
      (
        2,
        () => {
          let a = any_ty();
          let nid = fresh_nid(st);
          framed("let-def", nid, ());
          let an = draw_ann(st, ~absent=false);
          ann_feature(st, "let", an);
          let at = ann_ty(st, an, a);
          let x = fresh_var(st, env);
          let pv = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=a, x);
          let tl = typ_leaf(st, ~form="typ:let", at);
          let p =
            mk(st, ~form="pat:asc", ~sort=SPat, ~ty=a, [pv, tl], ks =>
              List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1)
            );
          let saved = cur(st).csources;
          reroot(st, tl.nid, Some(at));
          let def = next(~env=in_definition_of(st, x, a, env), a, Some(at));
          ignore(saved);
          let body =
            d(
              ~env=
                bind(
                  env,
                  [
                    {
                      name: x,
                      bty: a,
                      binder: Some(pv.nid),
                    },
                  ],
                ),
              t,
              e,
            );
          mk(
            ~nid,
            st,
            ~form="exp:let",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [p, def, body],
            ks =>
            paren(
              "let "
              ++ List.nth_exn(ks, 0)
              ++ " = "
              ++ List.nth_exn(ks, 1)
              ++ " in "
              ++ List.nth_exn(ks, 2),
            )
          );
        },
      ),
      (
        2,
        () => {
          let a = any_ty();
          let b = any_ty();
          let nid = fresh_nid(st);
          framed("typed-pat-def", nid, ());
          let an = draw_ann(st, ~absent=false);
          ann_feature(st, "pat", an);
          let at = ann_ty(st, an, a);
          let x = fresh_var(st, env);
          let y = fresh_name(st, "y");
          let px = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=a, x);
          let py = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=b, y);
          let tl = typ_leaf(st, ~form="typ:pat-asc", at);
          let pa =
            mk(st, ~form="pat:asc", ~sort=SPat, ~ty=a, [px, tl], ks =>
              paren(List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1))
            );
          let p =
            mk(
              st,
              ~form="pat:tuple",
              ~sort=SPat,
              ~ty=Prod([a, b]),
              [pa, py],
              ks =>
              paren(String.concat(~sep=", ", ks))
            );
          let psyn = Prod([at, Unk]);
          switch (at) {
          | Unk => reroot(st, p.nid, Some(Prod([Unk, Unk])))
          | _ =>
            reroot(st, tl.nid, Some(psyn));
            add_source(st, p.nid, Some(Prod([Unk, Unk])));
          };
          let def = next(Prod([a, b]), Some(psyn));
          let body =
            d(
              ~env=
                bind(
                  env,
                  [
                    {
                      name: x,
                      bty: a,
                      binder: Some(px.nid),
                    },
                    {
                      name: y,
                      bty: b,
                      binder: Some(py.nid),
                    },
                  ],
                ),
              t,
              e,
            );
          mk(
            ~nid,
            st,
            ~form="exp:let",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [p, def, body],
            ks =>
            paren(
              "let "
              ++ List.nth_exn(ks, 0)
              ++ " = "
              ++ List.nth_exn(ks, 1)
              ++ " in "
              ++ List.nth_exn(ks, 2),
            )
          );
        },
      ),
      (
        {
          let ctors =
            List.concat_map(st.decls, ~f=dcl =>
              switch (dcl) {
              | { params: [], dbody: DSum(vs, _), _ } =>
                List.filter_map(vs, ~f=((_, a)) => a)
              | _ => []
              }
            );
          List.is_empty(ctors) ? 0 : 2;
        },
        () => {
          let ctors =
            List.concat_map(st.decls, ~f=dcl =>
              switch (dcl) {
              | { params: [], dbody: DSum(vs, _), dname } =>
                List.filter_map(vs, ~f=((c, a)) =>
                  Option.map(a, ~f=a => (dname, c, a))
                )
              | _ => []
              }
            );
          let (sname, c, a) = pick(st, ctors);
          let nid = fresh_nid(st);
          framed("ctor-arg", nid, ());
          let head = leaf(st, ~form="exp:ctor-head", ~sort=SExp, c);
          reroot(st, head.nid, Some(a));
          let x = next(a, Some(a));
          let ap =
            mk(
              ~nid,
              st,
              ~form="exp:ctor-ap",
              ~sort=SExp,
              ~ty=Named(sname, []),
              [head, x],
              ks =>
              List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
            );
          let y = fresh_name(st, "y");
          let py =
            leaf(st, ~form="pat:var", ~sort=SPat, ~ty=Named(sname, []), y);
          let body =
            d(
              ~env=
                bind(
                  env,
                  [
                    {
                      name: y,
                      bty: Named(sname, []),
                      binder: Some(py.nid),
                    },
                  ],
                ),
              t,
              e,
            );
          mk(
            st,
            ~form="exp:let",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [py, ap, body],
            ks =>
            paren(
              "let "
              ++ List.nth_exn(ks, 0)
              ++ " = "
              ++ List.nth_exn(ks, 1)
              ++ " in "
              ++ List.nth_exn(ks, 2),
            )
          );
        },
      ),
      (
        1,
        () => {
          let nid = fresh_nid(st);
          framed("sig-member", nid, ());
          let m = fresh_name(st, "M");
          let a = any_ty();
          let an = draw_ann(st, ~absent=false);
          ann_feature(st, "sig", an);
          let at = ann_ty(st, an, a);
          let mp =
            leaf(
              st,
              ~form="mpat:sig",
              ~sort=SMPat,
              m ++ " : { let u : " ++ show(at) ++ " }",
            );
          reroot(st, mp.nid, Some(at));
          let p = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=a, "u");
          let def = next(a, Some(at));
          let mod_node =
            mk(st, ~form="exp:module", ~sort=SExp, [p, def], ks =>
              "{ let "
              ++ List.nth_exn(ks, 0)
              ++ " = "
              ++ List.nth_exn(ks, 1)
              ++ " }"
            );
          let body =
            d(
              ~env={
                ...env,
                modules: [(m, [("u", a)], mp.nid), ...env.modules],
              },
              t,
              e,
            );
          mk(
            ~nid,
            st,
            ~form="exp:module-sig",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [mp, mod_node, body],
            ks =>
            paren(
              "module "
              ++ List.nth_exn(ks, 0)
              ++ " = "
              ++ List.nth_exn(ks, 1)
              ++ " in "
              ++ List.nth_exn(ks, 2),
            )
          );
        },
      ),
      (
        switch (t') {
        | Int => 3
        | _ => 0
        },
        () => {
          let nid = fresh_nid(st);
          framed("builtin-arg", nid, ());
          let f =
            var_node(
              st,
              env,
              {
                name: "abs_int",
                bty: Arr(Int, Int),
                binder: None,
              },
              Arr(Int, Int),
              None,
            );
          reroot(st, f.nid, Some(Int));
          let x = next(Int, Some(Int));
          mk(
            ~nid,
            st,
            ~form="exp:builtin",
            ~sort=SExp,
            ~ty=t,
            ~expected=?e,
            [f, x],
            ks =>
            List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
          );
        },
      ),
    ];
    weighted(st, choices);
  };

let start_chain = st => {
  let cs = {
    cframes: [],
    cdistractors: [],
    csources: [],
    croot: "",
    cat: 0,
    cty: Unk,
    cexp: None,
  };
  st.chain = Some(cs);
  cs;
};

let finish_chain = (st, cs: chain_state) => {
  st.chain = None;
  st.foci = [
    {
      at: cs.cat,
      side: Ana,
      ty: cs.cty,
      expected: cs.cexp,
      root_kind: cs.croot,
      frames: List.rev(cs.cframes),
      sources: cs.csources,
      distractors: cs.cdistractors,
    },
    ...st.foci,
  ];
};

let let_node = (st, p, def, body, ~t) =>
  mk(st, ~form="exp:let", ~sort=SExp, ~ty=t, [p, def, body], ks =>
    paren(
      "let "
      ++ List.nth_exn(ks, 0)
      ++ " = "
      ++ List.nth_exn(ks, 1)
      ++ " in "
      ++ List.nth_exn(ks, 2),
    )
  );

let asc_pat = (st, ~t, p, tl) =>
  mk(st, ~form="pat:asc", ~sort=SPat, ~ty=t, [p, tl], ks =>
    paren(List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1))
  );

type shared = {
  fname: string,
  fdom: ty,
  fann: ty,
  fsrc: int,
};

let rooted =
    (st, env: env, ~shared: option(shared), cfg: config): (node, ty) => {
  let cs = start_chain(st);
  let kind =
    pick(
      st,
      List.filter(root_kinds, ~f=k =>
        k != "shared-fun-arg" || Option.is_some(shared)
      ),
    );
  cs.croot = kind;
  feature(st, "root:" ++ kind);
  let frames = int(st, cfg.frames + 1);
  feature(st, "chain:" ++ Int.to_string(frames));
  let size = cfg.size;
  let a = gen_ty(st, env, 2);
  let run = (~env=env, t, e) => chain(st, env, t, e, frames, size);
  let result =
    switch (kind) {
    | "ann-let" =>
      let an = draw_ann(st, ~absent=false);
      ann_feature(st, "let", an);
      let at = ann_ty(st, an, a);
      let x = fresh_var(st, env);
      let pv = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=a, x);
      let tl = typ_leaf(st, ~form="typ:let", at);
      reroot(st, tl.nid, Some(at));
      let def = run(~env=in_definition_of(st, x, a, env), a, Some(at));
      let p =
        mk(st, ~form="pat:asc", ~sort=SPat, ~ty=a, [pv, tl], ks =>
          List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1)
        );
      let use =
        var_node(
          st,
          env,
          {
            name: x,
            bty: a,
            binder: Some(pv.nid),
          },
          a,
          None,
        );
      (let_node(st, p, def, use, ~t=a), a);
    | "asc"
    | "unknown-asc" =>
      let at =
        kind == "asc"
          ? {
            let an = draw_ann(st, ~absent=false);
            ann_feature(st, "asc", an);
            ann_ty(st, an, a);
          }
          : Unk;
      let tl = typ_leaf(st, ~form="typ:asc", at);
      reroot(st, tl.nid, Some(at));
      let x = run(a, Some(at));
      (
        mk(st, ~form="exp:asc", ~sort=SExp, ~ty=a, [x, tl], ks =>
          paren(List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1))
        ),
        a,
      );
    | "fun-arg"
    | "fun-arg-direct"
    | "unknown-binder" =>
      let r = gen_ty(st, env, 1);
      let an =
        kind == "unknown-binder" ? Absent : draw_ann(st, ~absent=false);
      ann_feature(st, "fun", an);
      let at = ann_ty(st, an, a);
      let z = fresh_name(st, "z");
      let pv = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=a, z);
      let (p, src) =
        switch (an) {
        | Absent => (pv, pv.nid)
        | _ =>
          let tl = typ_leaf(st, ~form="typ:fun-param", at);
          (asc_pat(st, ~t=a, pv, tl), tl.nid);
        };
      let body =
        gen(
          st,
          bind(
            env,
            [
              {
                name: z,
                bty: a,
                binder: Some(pv.nid),
              },
            ],
          ),
          r,
          None,
          size - 1,
        );
      let fn =
        mk(st, ~form="exp:fun", ~sort=SExp, ~ty=Arr(a, r), [p, body], ks =>
          paren(
            "fun " ++ List.nth_exn(ks, 0) ++ " -> " ++ List.nth_exn(ks, 1),
          )
        );
      reroot(st, src, Some(at));
      if (kind == "fun-arg") {
        let f = fresh_name(st, "f");
        let pf = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=Arr(a, r), f);
        let fv =
          var_node(
            st,
            env,
            {
              name: f,
              bty: Arr(a, r),
              binder: Some(pf.nid),
            },
            Arr(a, r),
            None,
          );
        let x = run(a, Some(at));
        let ap =
          mk(st, ~form="exp:ap", ~sort=SExp, ~ty=r, [fv, x], ks =>
            List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
          );
        (let_node(st, pf, fn, ap, ~t=r), r);
      } else {
        let x = run(a, Some(at));
        (
          mk(st, ~form="exp:ap", ~sort=SExp, ~ty=r, [fn, x], ks =>
            List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
          ),
          r,
        );
      };
    | "shared-fun-arg" =>
      let sh = Option.value_exn(shared);
      let r = Unk;
      let fv =
        leaf(st, ~form="exp:var", ~sort=SExp, ~ty=Arr(sh.fdom, r), sh.fname);
      reroot(st, sh.fsrc, Some(sh.fann));
      let x = run(sh.fdom, Some(sh.fann));
      (
        mk(st, ~form="exp:ap", ~sort=SExp, ~ty=r, [fv, x], ks =>
          List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
        ),
        r,
      );
    | "unknown-hole-fn" =>
      let f = hole(st, Arr(a, Unk), None);
      reroot(st, f.nid, Some(Unk));
      let x = run(a, Some(Unk));
      (
        mk(st, ~form="exp:ap", ~sort=SExp, ~ty=Unk, [f, x], ks =>
          List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
        ),
        Unk,
      );
    | "signature" =>
      let m = fresh_name(st, "M");
      let an = draw_ann(st, ~absent=false);
      ann_feature(st, "sig", an);
      let at = ann_ty(st, an, a);
      let mp =
        leaf(
          st,
          ~form="mpat:sig",
          ~sort=SMPat,
          m ++ " : { let u : " ++ show(at) ++ " }",
        );
      reroot(st, mp.nid, Some(at));
      let p = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=a, "u");
      let def = run(a, Some(at));
      let mod_node =
        mk(st, ~form="exp:module", ~sort=SExp, [p, def], ks =>
          "{ let "
          ++ List.nth_exn(ks, 0)
          ++ " = "
          ++ List.nth_exn(ks, 1)
          ++ " }"
        );
      let head = leaf(st, ~form="exp:module-name", ~sort=SExp, m);
      let dot =
        mk(st, ~form="exp:module-dot", ~sort=SExp, ~ty=a, [head], ks =>
          List.nth_exn(ks, 0) ++ ".u"
        );
      (
        mk(
          st,
          ~form="exp:module-sig",
          ~sort=SExp,
          ~ty=a,
          [mp, mod_node, dot],
          ks =>
          paren(
            "module "
            ++ List.nth_exn(ks, 0)
            ++ " = "
            ++ List.nth_exn(ks, 1)
            ++ " in "
            ++ List.nth_exn(ks, 2),
          )
        ),
        a,
      );
    | "ctor-arg" =>
      let ctors =
        List.concat_map(st.decls, ~f=dcl =>
          switch (dcl) {
          | { params: [], dbody: DSum(vs, _), dname } =>
            List.filter_map(vs, ~f=((c, a)) =>
              Option.map(a, ~f=a => (dname, c, a))
            )
          | _ => []
          }
        );
      switch (ctors) {
      | [] =>
        let tl = typ_leaf(st, ~form="typ:asc", a);
        reroot(st, tl.nid, Some(a));
        let x = run(a, Some(a));
        (
          mk(st, ~form="exp:asc", ~sort=SExp, ~ty=a, [x, tl], ks =>
            paren(List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1))
          ),
          a,
        );
      | _ =>
        let (sname, c, arg) = pick(st, ctors);
        let head = leaf(st, ~form="exp:ctor-head", ~sort=SExp, c);
        reroot(st, head.nid, Some(arg));
        let x = run(arg, Some(arg));
        (
          mk(
            st,
            ~form="exp:ctor-ap",
            ~sort=SExp,
            ~ty=Named(sname, []),
            [head, x],
            ks =>
            List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
          ),
          Named(sname, []),
        );
      };
    | "typed-pattern" =>
      let b = gen_ty(st, env, 1);
      let an = draw_ann(st, ~absent=false);
      ann_feature(st, "pat", an);
      let at = ann_ty(st, an, a);
      let x = fresh_var(st, env);
      let y = fresh_name(st, "y");
      let px = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=a, x);
      let py = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=b, y);
      let tl = typ_leaf(st, ~form="typ:pat-asc", at);
      let p =
        mk(
          st,
          ~form="pat:tuple",
          ~sort=SPat,
          ~ty=Prod([a, b]),
          [asc_pat(st, ~t=a, px, tl), py],
          ks =>
          paren(String.concat(~sep=", ", ks))
        );
      let psyn = Prod([at, Unk]);
      reroot(st, all_unknown(at) ? p.nid : tl.nid, Some(psyn));
      let def =
        run(
          ~env=in_definition_of(st, x, a, env),
          Prod([a, b]),
          Some(psyn),
        );
      let use =
        var_node(
          st,
          env,
          {
            name: x,
            bty: a,
            binder: Some(px.nid),
          },
          a,
          None,
        );
      (let_node(st, p, def, use, ~t=a), a);
    | "builtin" =>
      let f =
        var_node(
          st,
          env,
          {
            name: "abs_int",
            bty: Arr(Int, Int),
            binder: None,
          },
          Arr(Int, Int),
          None,
        );
      reroot(st, f.nid, Some(Int));
      let x = run(Int, Some(Int));
      (
        mk(st, ~form="exp:builtin", ~sort=SExp, ~ty=Int, [f, x], ks =>
          List.nth_exn(ks, 0) ++ paren(List.nth_exn(ks, 1))
        ),
        Int,
      );
    | _ =>
      let ft = Arr(a, gen_ty(st, env, 1));
      let an = draw_ann(st, ~absent=false);
      ann_feature(st, "fix", an);
      let at = ann_ty(st, an, ft);
      let f = fresh_var(st, env);
      let pv = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=ft, f);
      let tl = typ_leaf(st, ~form="typ:fix", at);
      reroot(st, tl.nid, Some(at));
      let body =
        chain(
          st,
          bind(
            env,
            [
              {
                name: f,
                bty: ft,
                binder: Some(pv.nid),
              },
            ],
          ),
          ft,
          Some(at),
          frames,
          size,
        );
      (
        mk(
          st,
          ~form="exp:fix",
          ~sort=SExp,
          ~ty=ft,
          [asc_pat(st, ~t=ft, pv, tl), body],
          ks =>
          paren(
            "fix " ++ List.nth_exn(ks, 0) ++ " -> " ++ List.nth_exn(ks, 1),
          )
        ),
        ft,
      );
    };
  finish_chain(st, cs);
  result;
};

let mentions = (text: string, name: string): bool => {
  let n = String.length(name);
  String.substr_index_all(text, ~may_overlap=false, ~pattern=name)
  |> List.exists(~f=i =>
       i + n >= String.length(text) || !Char.is_alphanum(text.[i + n])
     );
};

let is_mentioned = (d: decl, text: string): bool =>
  List.exists(
    [
      d.dname,
      ...switch (d.dbody) {
         | DSum(vs, _) => List.map(vs, ~f=fst)
         | DAbs(_) => []
         },
    ],
    ~f=mentions(text),
  );

let tyalias_node = (st, d: decl, body: node) => {
  let tp =
    leaf(
      st,
      ~form="tpat:alias",
      ~sort=STPat,
      switch (d.dbody, d.params) {
      | (DSum(_), [_, ..._]) =>
        d.dname ++ paren(String.concat(~sep=", ", d.params))
      | _ => d.dname
      },
    );
  let def_text = show_decl_body(d);
  let tl =
    leaf(
      st,
      ~form=
        switch (d.dbody, d.params) {
        | (DSum(_, true), _) => "typ:decl-rec"
        | (DSum(_), [_, _, ..._]) => "typ:decl-param2"
        | (DSum(_), [_, ..._]) => "typ:decl-param-sum"
        | (DSum(_), []) => "typ:decl-sum"
        | (DAbs(_), [_, ..._]) => "typ:decl-abs"
        | (DAbs(_), []) => "typ:decl-alias"
        },
      ~sort=STyp,
      def_text,
    );
  mk(st, ~form="exp:tyalias", ~sort=SExp, ~ty=?body.ty, [tp, tl, body], ks =>
    paren(
      "type "
      ++ List.nth_exn(ks, 0)
      ++ " = "
      ++ List.nth_exn(ks, 1)
      ++ " in "
      ++ List.nth_exn(ks, 2),
    )
  );
};

let generate = (~cfg: config, seed: int): program => {
  let st = {
    rand: Stdlib.Random.State.make([|seed|]),
    next: 0,
    names: 0,
    decls: [],
    all_decls: [],
    features: [],
    foci: [],
    uses: [],
    chain: None,
  };
  gen_decls(st);
  let decls = st.decls;
  let env0 = {
    vars: [],
    tvars: [],
    modules: [],
  };
  let helpers =
    List.init(
      int(st, 3),
      ~f=_ => {
        let a = fresh_name(st, "a");
        let r =
          gen_ty(
            st,
            {
              ...env0,
              tvars: [a],
            },
            1,
          );
        let t = Forall(a, Arr(TVar(a), coin(st, 0.5) ? TVar(a) : r));
        let an = draw_ann(st, ~absent=true);
        ann_feature(st, "helper", an);
        let h = fresh_name(st, "h");
        (h, t, an);
      },
    );
  let (env1, helper_nodes) =
    List.fold(
      helpers,
      ~init=(env0, []),
      ~f=((env, acc), (h, t, an)) => {
        let at = ann_ty(st, an, t);
        let def = gen(st, env, t, an == Absent ? None : Some(at), cfg.size);
        let pv = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=t, h);
        let p =
          switch (an) {
          | Absent => pv
          | _ =>
            let tl = typ_leaf(st, ~form="typ:let", at);
            mk(st, ~form="pat:asc", ~sort=SPat, ~ty=t, [pv, tl], ks =>
              List.nth_exn(ks, 0) ++ " : " ++ List.nth_exn(ks, 1)
            );
          };
        (
          bind(
            env,
            [
              {
                name: h,
                bty: t,
                binder: Some(pv.nid),
              },
            ],
          ),
          acc @ [(p, def)],
        );
      },
    );
  let shared =
    coin(st, 0.5)
      ? {
        let a = gen_ty(st, env1, 2);
        let an = draw_ann(st, ~absent=false);
        ann_feature(st, "fun", an);
        let at = ann_ty(st, an, a);
        let f = fresh_name(st, "g");
        let z = fresh_name(st, "z");
        let pv = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=a, z);
        let tl = typ_leaf(st, ~form="typ:fun-param", at);
        let body = hole(st, Unk, None);
        let fn =
          mk(
            st,
            ~form="exp:fun",
            ~sort=SExp,
            ~ty=Arr(a, Unk),
            [asc_pat(st, ~t=a, pv, tl), body],
            ks =>
            paren(
              "fun " ++ List.nth_exn(ks, 0) ++ " -> " ++ List.nth_exn(ks, 1),
            )
          );
        let pf = leaf(st, ~form="pat:var", ~sort=SPat, ~ty=Arr(a, Unk), f);
        Some((
          {
            fname: f,
            fdom: a,
            fann: at,
            fsrc: tl.nid,
          },
          pf,
          fn,
        ));
      }
      : None;
  let env2 =
    switch (shared) {
    | Some((sh, pf, _)) =>
      bind(
        env1,
        [
          {
            name: sh.fname,
            bty: Arr(sh.fdom, Unk),
            binder: Some(pf.nid),
          },
        ],
      )
    | None => env1
    };
  let n = max(1, cfg.foci);
  let chains =
    List.init(n, ~f=_ =>
      fst(
        rooted(
          st,
          env2,
          ~shared=Option.map(shared, ~f=((sh, _, _)) => sh),
          cfg,
        ),
      )
    );
  let body =
    switch (chains) {
    | [c] => c
    | cs =>
      mk(st, ~form="exp:tuple", ~sort=SExp, cs, ks =>
        paren(String.concat(~sep=", ", ks))
      )
    };
  let body =
    switch (shared) {
    | Some((_, pf, fn)) => let_node(st, pf, fn, body, ~t=Unk)
    | None => body
    };
  let body =
    List.fold_right(helper_nodes, ~init=body, ~f=((p, def), acc) =>
      let_node(st, p, def, acc, ~t=Unk)
    );
  st.decls = decls;
  let root =
    List.fold_right(decls, ~init=body, ~f=(d, acc) =>
      is_mentioned(d, render(acc)) || coin(st, 0.1)
        ? tyalias_node(st, d, acc) : acc
    );
  {
    src: render(root),
    root,
    foci: List.rev(st.foci),
    uses: st.uses,
    features: st.features,
    ill: None,
    decls: st.all_decls,
  };
};

let rec replace = (n: node, at: int, by: node): node =>
  n.nid == at
    ? by
    : {
      ...n,
      kids: List.map(n.kids, ~f=k => replace(k, at, by)),
    };

let of_decls = decls => {
  rand: Stdlib.Random.State.make([|0|]),
  next: 0,
  names: 0,
  decls,
  all_decls: decls,
  features: [],
  foci: [],
  uses: [],
  chain: None,
};

let expand_in = (p: program, t) => expand(of_decls(p.decls), t);
let known_paths_decls = (p: program, t) =>
  known_paths(of_decls(p.decls), t);

let rec conflicting = (t: ty): option(string) => {
  switch (t) {
  | Int
  | Float => Some("true")
  | Lab([(_, f)]) => conflicting(f)
  | Bool
  | Str
  | Arr(_)
  | Prod(_)
  | Lab(_)
  | List(_)
  | Unit => Some("1")
  | Named(_) => Some("1")
  | Forall(_) => Some("1")
  | Unk
  | TVar(_) => None
  };
};

let injected_kinds = [
  "lit",
  "exp-broken",
  "exp-invalid",
  "pat-broken",
  "pat-invalid",
  "typ-broken",
  "typ-invalid",
  "tpat-broken",
  "tpat-invalid",
  "mod-broken",
  "sig-broken",
  "sig-invalid",
  "ctor-undeclared",
  "label-repeated",
  "label-literal",
  "label-invalid",
  "label-broken",
];

let rec find_node = (n: node, at: int): option(node) =>
  n.nid == at ? Some(n) : List.find_map(n.kids, ~f=k => find_node(k, at));

let rec max_nid = (n: node): int =>
  List.fold(n.kids, ~init=n.nid, ~f=(a, k) => max(a, max_nid(k)));

let injected_wrapper = (kind, f: focus, orig: node, fresh): node => {
  let node = (~nid=fresh(), ~ty=?, form, sort, kids, print) => {
    nid,
    form,
    sort,
    kids,
    print,
    ty,
    expected: None,
  };
  let leaf = (form, sort, text) => node(form, sort, [], _ => text);
  let nth = List.nth_exn;
  let orig = {
    ...orig,
    nid: fresh(),
  };
  let wrap = (~form, kids, print) => {
    ...node(~nid=f.at, ~ty=f.ty, form, SExp, kids, print),
    expected: f.expected,
  };
  let let_node = (pat, def) =>
    wrap(~form="exp:let", [leaf("pat:injected", SPat, pat), def, orig], ks =>
      paren(
        "let " ++ nth(ks, 0) ++ " = " ++ nth(ks, 1) ++ " in " ++ nth(ks, 2),
      )
    );
  let let_ = (pat, def) => let_node(pat, leaf("exp:injected", SExp, def));
  let one = text => leaf("exp:lit", SExp, text);
  let labelled = label =>
    wrap(
      ~form="exp:let",
      [
        node(
          "pat:injected",
          SPat,
          [leaf("pat:wild", SPat, "_"), leaf("pat:var", SPat, "qz")],
          ks =>
          paren(nth(ks, 0) ++ ", " ++ nth(ks, 1))
        ),
        node("exp:injected", SExp, [one("1"), orig], ks =>
          paren(label ++ "=" ++ nth(ks, 0) ++ ", " ++ nth(ks, 1))
        ),
        node(~ty=f.ty, "exp:var", SExp, [], _ => "qz"),
      ],
      ks =>
      paren(
        "let " ++ nth(ks, 0) ++ " = " ++ nth(ks, 1) ++ " in " ++ nth(ks, 2),
      )
    );
  let alias = (tp, def) =>
    wrap(
      ~form="exp:tyalias",
      [
        leaf("tpat:injected", STPat, tp),
        leaf("typ:injected", STyp, def),
        orig,
      ],
      ks =>
      paren(
        "type " ++ nth(ks, 0) ++ " = " ++ nth(ks, 1) ++ " in " ++ nth(ks, 2),
      )
    );
  let module_ = (~sig_, ~extra) => {
    let pu = leaf("pat:var", SPat, "u");
    let m =
      node("exp:module", SExp, [pu, orig], ks =>
        "{ let " ++ nth(ks, 0) ++ " = " ++ nth(ks, 1) ++ extra ++ " }"
      );
    let head = leaf("exp:module-name", SExp, "Qm");
    let dot =
      node(~ty=f.ty, "exp:module-dot", SExp, [head], ks =>
        nth(ks, 0) ++ ".u"
      );
    wrap(
      ~form="exp:module-exp",
      [leaf("mpat:injected", SMPat, "Qm" ++ sig_), m, dot],
      ks =>
      paren(
        "module "
        ++ nth(ks, 0)
        ++ " = "
        ++ nth(ks, 1)
        ++ " in "
        ++ nth(ks, 2),
      )
    );
  };
  let sig_with = item =>
    " : { let u : " ++ show(f.ty) ++ "; " ++ item ++ " }";
  switch (kind) {
  | "exp-broken" => let_("_", "1 2")
  | "exp-invalid" => let_("_", "^o^")
  | "ctor-undeclared" =>
    let_node(
      "_",
      node("exp:injected", SExp, [one("Zz"), one("1")], ks =>
        nth(ks, 0) ++ paren(nth(ks, 1))
      ),
    )
  | "label-repeated" =>
    let_node(
      "_",
      node("exp:injected", SExp, [one("1"), one("2")], ks =>
        paren("a=" ++ nth(ks, 0) ++ ", a=" ++ nth(ks, 1))
      ),
    )
  | "label-literal" => let_("_", "`q`")
  | "label-invalid" => labelled("^o^")
  | "label-broken" => labelled("q r")
  | "pat-broken" => let_("qq rr", "1")
  | "pat-invalid" => let_("^o^", "1")
  | "typ-broken" => alias("Qq", "Int Bool")
  | "typ-invalid" => alias("Qq", "^o^")
  | "tpat-broken" => alias("Qq Rr", "Int")
  | "tpat-invalid" => alias("^o^", "Int")
  | "mod-broken" => module_(~sig_="", ~extra="; 1 2")
  | "sig-broken" => module_(~sig_=sig_with("1 2"), ~extra="")
  | _ => module_(~sig_=sig_with("^o^"), ~extra="")
  };
};

let inject_error = (p: program, seed: int): option(program) => {
  let cands =
    List.filter_map(p.foci, ~f=f =>
      switch (f.expected) {
      | Some(t) =>
        conflicting(expand_in(p, t)) |> Option.map(~f=lit => (f, lit))
      | None => None
      }
    );
  let drawn =
    injected_kinds
    @ ["pat-broken", "pat-invalid", "pat-broken", "pat-invalid", "sig-broken"];
  let kind = List.nth_exn(drawn, seed mod List.length(drawn));
  let next = ref(max_nid(p.root));
  let fresh = () => {
    next := next^ + 1;
    next^;
  };
  let finish = (kind, f: focus, by: node) => {
    let root = replace(p.root, f.at, by);
    Some({
      ...p,
      src: render(root),
      root,
      ill: Some(f),
      features: p.features @ ["inject:" ++ kind],
    });
  };
  let wrap_all = (foci: list(focus)) => {
    let kinds = List.filter(drawn, ~f=k => !String.equal(k, "lit"));
    let start = seed mod List.length(kinds);
    let picks =
      List.init(Int.min(6, List.length(foci)), ~f=j =>
        (
          List.nth_exn(kinds, (start + j) mod List.length(kinds)),
          List.nth_exn(foci, (seed / 7 + j) mod List.length(foci)),
        )
      )
      |> List.dedup_and_sort(~compare=((_, a: focus), (_, b: focus)) =>
           Int.compare(a.at, b.at)
         );
    let (root, used) =
      List.fold(picks, ~init=(p.root, []), ~f=((root, used), (k, f)) =>
        switch (find_node(root, f.at)) {
        | Some(orig) => (
            replace(root, f.at, injected_wrapper(k, f, orig, fresh)),
            used @ [(k, f)],
          )
        | None => (root, used)
        }
      );
    let unmarked = k => String.is_prefix(k, ~prefix="sig-");
    let (root, used) =
      switch (used) {
      | [(_, f), ..._] when List.for_all(used, ~f=((k, _)) => unmarked(k)) =>
        switch (find_node(root, f.at)) {
        | Some(orig) => (
            replace(
              root,
              f.at,
              injected_wrapper("exp-invalid", f, orig, fresh),
            ),
            used @ [("exp-invalid", f)],
          )
        | None => (root, used)
        }
      | _ => (root, used)
      };
    switch (used) {
    | [] => None
    | [(_, f), ..._] =>
      Some({
        ...p,
        src: render(root),
        root,
        ill: Some(f),
        features: p.features @ List.map(used, ~f=((k, _)) => "inject:" ++ k),
      })
    };
  };
  switch (kind, cands, p.foci) {
  | ("lit", [_, ..._], _)
  | (_, [_, ..._], []) =>
    let (f, lit) = List.nth_exn(cands, seed mod List.length(cands));
    finish(
      "lit",
      f,
      {
        nid: f.at,
        form: "exp:injected",
        sort: SExp,
        kids: [],
        print: _ => lit,
        ty: None,
        expected: f.expected,
      },
    );
  | (_, _, [_, ..._] as foci) => wrap_all(foci)
  | (_, [], []) => None
  };
};

let rec strip_exp = (e: Exp.t): Exp.t =>
  switch (Exp.term_of(e)) {
  | Parens(e) => strip_exp(e)
  | _ => e
  };
let rec strip_pat = (p: Pat.t): Pat.t =>
  switch (Pat.term_of(p)) {
  | Parens(p) => strip_pat(p)
  | _ => p
  };

let kids = (a: Any.t): list(Any.t) =>
  switch (a) {
  | Exp(e) =>
    let x = (e): Any.t => Exp(strip_exp(e));
    let p = (p): Any.t => Pat(strip_pat(p));
    switch (Exp.term_of(strip_exp(e))) {
    | Fun(pt, b, _, _) => [p(pt), x(b)]
    | TypFun(tp, b, _) => [TPat(tp), x(b)]
    | Ap(_, f, arg) => [x(f), x(arg)]
    | DeferredAp(f, args) => [
        x(f),
        ...List.map(args, ~f=arg => x(TupleEntry.value(arg))),
      ]
    | TypAp(f, t) => [x(f), Typ(t)]
    | Tuple(items) => List.map(items, ~f=i => x(TupleEntry.value(i)))
    | Dot(v, _) => [x(v)]
    | TupleExtension(a, b) => [x(a), x(b)]
    | Match(s, rules) => [
        x(s),
        ...List.concat_map(rules, ~f=((pt, b)) => [p(pt), x(b)]),
      ]
    | If(c, a, b) => [x(c), x(a), x(b)]
    | Let(pt, d, b) => [p(pt), x(d), x(b)]
    | TyAlias(tp, t, b) => [TPat(tp), Typ(t), x(b)]
    | Asc(v, t) => [x(v), Typ(t)]
    | ListLit((items, _)) => List.map(items, ~f=x)
    | Cons(a, b, _)
    | ListConcat(a, b, _)
    | BinOp(_, a, b)
    | Seq(a, b) => [x(a), x(b)]
    | UnOp(_, a)
    | Test(a) => [x(a)]
    | HintedTest(t, h) => [x(h), x(t)]
    | Filter(Filter({ pat, _ }), b) => [x(pat), x(b)]
    | FixF(pt, b, _) => [p(pt), x(b)]
    | ModuleExp(mp, m, b) => [MPat(mp), x(m), x(b)]
    | Module(items) =>
      List.concat_map(items, ~f=(item: Mod.t) =>
        switch (IdTagged.term_of(item)) {
        | ModLet(pt, v) => [p(pt), x(v)]
        | ModType(tp, t) => [TPat(tp), Typ(t)]
        | ModuleMod(mp, v) => [MPat(mp), x(v)]
        | _ => []
        }
      )
    | Use(t, b) => [Typ(t), x(b)]
    | _ => []
    };
  | Pat(pt) =>
    let p = (p): Any.t => Pat(strip_pat(p));
    switch (Pat.term_of(strip_pat(pt))) {
    | Ap(c, arg) => [p(c), p(arg)]
    | Tuple(items) => List.map(items, ~f=i => p(TupleEntry.value(i)))
    | ListLit(items) => List.map(items, ~f=p)
    | Cons(a, b) => [p(a), p(b)]
    | Asc(v, t) => [p(v), Typ(t)]
    | _ => []
    };
  | _ => []
  };

let sort_of = (a: Any.t): option(sort) =>
  switch (a) {
  | Exp(_) => Some(SExp)
  | Pat(_) => Some(SPat)
  | Typ(_) => Some(STyp)
  | TPat(_) => Some(STPat)
  | MPat(_) => Some(SMPat)
  | _ => None
  };

let locate =
    (p: program, e: Exp.t): result(Stdlib.Hashtbl.t(int, Any.t), string) => {
  let tbl = Stdlib.Hashtbl.create(64);
  let rec go = (n: node, a: Any.t): option(string) =>
    if (sort_of(a) != Some(n.sort)) {
      Some(Printf.sprintf("sort mismatch at %s", n.form));
    } else {
      Stdlib.Hashtbl.replace(tbl, n.nid, a);
      let ks = kids(a);
      if (n.sort != SExp && n.sort != SPat) {
        None;
      } else if (List.length(ks) != List.length(n.kids)) {
        Some(
          Printf.sprintf(
            "%s has %d children, parsed %d: %s",
            n.form,
            List.length(n.kids),
            List.length(ks),
            render(n),
          ),
        );
      } else {
        List.fold2_exn(n.kids, ks, ~init=None, ~f=(acc, k, a) =>
          switch (acc) {
          | Some(_) => acc
          | None => go(k, a)
          }
        );
      };
    };
  switch (go(p.root, Exp(strip_exp(e)))) {
  | Some(err) => Error(err)
  | None => Ok(tbl)
  };
};

let rec nodes = (n: node): list(node) => [
  n,
  ...List.concat_map(n.kids, ~f=nodes),
];

let env_int = (name, default) =>
  switch (Sys.getenv(name)) {
  | Some(n) => int_of_string(n)
  | None => default
  };

let seed = env_int("QCHECK_SEED", 42);

let long =
  switch (Sys.getenv("QCHECK_LONG")) {
  | Some("1" | "true") => true
  | _ => false
  };

let long_factor = long ? env_int("QCHECK_LONG_FACTOR", 1) : 1;

let scaled_count = (name, default) => env_int(name, default) * long_factor;

let small = {
  size: env_int("TYPED_GEN_SMALL_SIZE", 2),
  foci: env_int("TYPED_GEN_SMALL_FOCI", 1),
  frames: env_int("TYPED_GEN_SMALL_FRAMES", 2),
};

let large = {
  size: env_int("TYPED_GEN_SIZE", long ? 4 : 3),
  foci: env_int("TYPED_GEN_FOCI", 3),
  frames: env_int("TYPED_GEN_FRAMES", long ? 6 : 4),
};

let all_features =
  List.map(frame_kinds, ~f=k => "frame:" ++ k)
  @ List.map(root_kinds, ~f=k => "root:" ++ k)
  @ List.init(5, ~f=i => "chain:" ++ Int.to_string(i))
  @ [
    "exp:hole",
    "exp:int",
    "exp:bool",
    "exp:unit",
    "exp:var",
    "exp:var-builtin",
    "exp:fun",
    "exp:ap",
    "exp:ap-hole",
    "exp:deferred-ap",
    "exp:deferred-named",
    "exp:implicit-fun",
    "exp:implicit-ann",
    "exp:implicit-typfun",
    "exp:omitted-typfun",
    "exp:typfun2",
    "exp:let-pair",
    "exp:label-hole",
    "exp:let-rec",
    "exp:let-rec-ann",
    "exp:let-rec-mutual",
    "exp:let-rec-first",
    "exp:module-sig-shuffled",
    "typ:deferred-arg",
    "exp:typfun",
    "exp:typap",
    "exp:tuple",
    "exp:labtuple",
    "exp:labtuple-single",
    "exp:labtuple-unlabelled",
    "exp:labtuple-partial",
    "exp:labtuple-shuffled",
    "exp:labtuple-lifted",
    "exp:tuple-ext",
    "exp:module-value",
    "exp:dot",
    "exp:fst",
    "exp:snd",
    "exp:ctor",
    "exp:ctor-ap",
    "exp:case",
    "exp:if",
    "exp:let",
    "exp:tyalias",
    "exp:asc",
    "exp:list",
    "exp:cons",
    "exp:concat",
    "exp:binop-int",
    "exp:binop-bool",
    "exp:binop-float",
    "exp:float",
    "exp:string",
    "exp:cmp",
    "exp:not",
    "exp:neg",
    "exp:builtin",
    "exp:seq",
    "exp:test",
    "exp:hinted-test",
    "exp:filter",
    "exp:undefined",
    "pat:fun-def",
    "exp:fix",
    "exp:module-exp",
    "exp:module-sig",
    "exp:module-dot",
    "exp:module-decl",
    "exp:module-hole",
    "exp:module-sighole",
    "exp:nonlabel",
    "pat:nonlabel",
    "typ:nonlabel",
    "typ:prod-proj",
    "tpat:tuple",
    "tpat:parens",
    "tpat:hole",
    "exp:use",
    "pat:var",
    "pat:wild",
    "pat:hole",
    "pat:int",
    "pat:bool",
    "pat:float",
    "pat:string",
    "pat:ctor",
    "pat:ctor-ap",
    "pat:tuple",
    "pat:labtuple",
    "pat:labtuple-shuffled",
    "pat:list",
    "pat:cons",
    "pat:asc",
    "typ:decl-sum",
    "typ:decl-rec",
    "typ:decl-param-sum",
    "typ:decl-param2",
    "typ:prod-ext",
    "typ:decl-abs",
    "typ:decl-alias",
    "binding:shadow",
    "binding:poly",
    "ann:fun:exact",
    "ann:fun:lowered",
    "ann:fun:absent",
    "ann:let:exact",
    "ann:let:lowered",
    "ann:let:absent",
    "ann:pat:exact",
    "ann:pat:lowered",
    "ann:asc:exact",
    "ann:asc:lowered",
    "ann:sig:exact",
    "ann:sig:lowered",
  ];

let corpus = (~cfg, ~seed, n: int): list(program) =>
  List.init(n, ~f=i => generate(~cfg, seed + 7919 * i));

let append_beside_progress = (~suffix: string, line: string) =>
  Sys.getenv("TEST_PROGRESS_FILE")
  |> Option.iter(~f=path => {
       let file =
         Stdlib.open_out_gen(
           [Open_append, Open_creat],
           0o644,
           path ++ suffix,
         );
       Stdlib.output_string(file, line ++ "\n");
       Stdlib.close_out(file);
     });
let report_progress = append_beside_progress(~suffix="");
let report_failure = append_beside_progress(~suffix="-failures");

let read = (segment: Haz3lcore.Segment.t): Language.Exp.t =>
  Haz3lcore.MakeTerm.from_zip_for_sem(
    Haz3lcore.Zipper.unzip(segment),
    ~root=Exp,
  ).
    term;

let typed_parse = (src: string): option(Language.Exp.t) =>
  Haz3lcore.Parser.to_segment(src, ~root=Exp) |> Option.map(~f=read);

let parse_cache = Sys.getenv("TYPED_GEN_PARSE_CACHE");

let cached_parse = (src: string): option(Language.Exp.t) =>
  switch (parse_cache) {
  | None => typed_parse(src)
  | Some(dir) =>
    let path =
      Stdlib.Filename.concat(
        dir,
        Stdlib.Digest.to_hex(Stdlib.Digest.string(src)),
      );
    if (Stdlib.Sys.file_exists(path)) {
      let file = Stdlib.open_in_bin(path);
      let saved =
        Stdlib.really_input_string(file, Stdlib.in_channel_length(file));
      Stdlib.close_in(file);
      Sexplib.Sexp.of_string(saved)
      |> Haz3lcore.Segment.t_of_sexp
      |> read
      |> Option.some;
    } else {
      Haz3lcore.Parser.to_segment(src, ~root=Exp)
      |> Option.map(~f=segment => {
           let fresh =
             Printf.sprintf(
               "%s.%d",
               path,
               Stdlib.Random.State.(bits(make_self_init())),
             );
           let file = Stdlib.open_out_bin(fresh);
           Stdlib.output_string(
             file,
             Sexplib.Sexp.to_string(Haz3lcore.Segment.sexp_of_t(segment)),
           );
           Stdlib.close_out(file);
           Stdlib.Sys.rename(fresh, path);
           read(segment);
         });
    };
  };

let fast_parse = (src: string): result(Language.Exp.t, string) =>
  Haz3lcore.FastParse.parsed_of_text(~root=Exp, src)
  |> Result.map(~f=(parsed: Haz3lcore.FastParse.parsed) =>
       read(parsed.segment)
     );

let parse = (src: string): option(Language.Exp.t) =>
  switch (fast_parse(src)) {
  | Ok(e) => Some(e)
  | Error(why) =>
    report_progress(
      Printf.sprintf(
        "slow parse of %d characters: %s",
        String.length(src),
        why,
      ),
    );
    cached_parse(src);
  };
