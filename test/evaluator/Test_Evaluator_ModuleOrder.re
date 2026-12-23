open Util;
open Language;

/* Random programs about modules that hide types, bind another module in them and
   go out of scope: in a block, a tuple, a function, an option. No type in a program
   is unknown but by design. Each is right by the way it is made, but that one value in it may be
   of another type, and each can be written with the items of its modules and
   signatures in any order in which each comes after the names it uses. */

/* Hidden types are numbered: one number, one type, whatever it is called. */
type ty =
  | Int
  | Bool
  | Hidden(int)
  | Pair(ty, ty)
  | Arrow(ty, ty)
  /* `?`, only in one of two signatures of which the other says what it is. */
  | Unknown;

let equal_ty: (ty, ty) => bool = Poly.equal;

type member =
  | Type(string, int)
  | Value(string, ty)
  | Module(string, list(member));

/* What is in scope, as if it were a module. */
type scope = list(member);

type gen = {
  /* Says what the program is. */
  shape: Stdlib.Random.State.t,
  /* Says how it is written. */
  order: Stdlib.Random.State.t,
  /* The one of the values asked for that is of another type. */
  slip: option(int),
  asked: ref(int),
  next: ref(int),
  /* Whether that value goes where what it should be is unknown by design. */
  nameless: ref(bool),
};

let sprintf = Printf.sprintf;
let below = (n, rs) => Stdlib.Random.State.int(rs, n);
let pick = (rs, xs) => List.nth_exn(xs, below(List.length(xs), rs));
let one_in = (g, n) => below(n, g.shape) == 0;
let fresh = g => {
  g.next := g.next^ + 1;
  g.next^;
};

/* Asks for a value: whether it is the one of another type. */
let slips = (~nameless=false, g): bool => {
  g.asked := g.asked^ + 1;
  let slips = Option.equal(Int.equal, g.slip, Some(g.asked^));
  if (slips && nameless) {
    g.nameless := true;
  };
  slips;
};

/* Members */

let rec hidden_in: ty => list(int) =
  fun
  | Int
  | Bool
  | Unknown => []
  | Hidden(a) => [a]
  | Pair(l, r)
  | Arrow(l, r) => hidden_in(l) @ hidden_in(r);

/* The hidden types that are members, each with its paths. */
let rec declared = (~at="", members: list(member)): list((int, string)) =>
  List.concat_map(
    members,
    ~f=
      fun
      | Type(x, a) => [(a, at ++ x)]
      | Value(_) => []
      | Module(x, ms) => declared(~at=at ++ x ++ ".", ms),
  );
let is_in = (a, declared) => List.Assoc.mem(declared, a, ~equal=Int.equal);

/* Those mentioned that are no members. */
let rec undeclared = (members: list(member)): list(int) => {
  let declared = declared(members);
  List.concat_map(
    members,
    ~f=
      fun
      | Type(_) => []
      | Value(_, ty) => hidden_in(ty)
      | Module(_, ms) => undeclared(ms),
  )
  |> List.filter(~f=a => !is_in(a, declared));
};
let rec values = (~at="", members: list(member)): list((string, ty)) =>
  List.concat_map(
    members,
    ~f=
      fun
      | Type(_) => []
      | Value(x, ty) => [(at ++ x, ty)]
      | Module(x, ms) => values(~at=at ++ x ++ ".", ms),
  );
let rec modules = (~at="", members: list(member)) =>
  List.concat_map(
    members,
    ~f=
      fun
      | Type(_)
      | Value(_) => []
      | Module(x, ms) => [
          (at ++ x, ms),
          ...modules(~at=at ++ x ++ ".", ms),
        ],
  );

/* Each hidden type that is not to [keep] made another. */
let renewed = (g, ~keep, members: list(member)): list(member) => {
  let names = Hashtbl.create((module Int));
  let name = a =>
    keep(a) ? a : Hashtbl.find_or_add(names, a, ~default=() => fresh(g));
  let rec ty: ty => ty =
    fun
    | (Int | Bool | Unknown) as t => t
    | Hidden(a) => Hidden(name(a))
    | Pair(l, r) => Pair(ty(l), ty(r))
    | Arrow(l, r) => Arrow(ty(l), ty(r));
  let rec member =
    fun
    | Type(x, a) => Type(x, name(a))
    | Value(x, t) => Value(x, ty(t))
    | Module(x, ms) => Module(x, List.map(ms, ~f=member));
  List.map(members, ~f=member);
};

/* Writing them */

let rec written = (g, names, ty: ty): string =>
  switch (ty) {
  | Int => "Int"
  | Bool => "Bool"
  | Unknown => "?"
  | Hidden(a) =>
    List.filter_map(names, ~f=((b, name)) => a == b ? Some(name) : None)
    |> pick(g.order)
  | Pair(l, r) =>
    sprintf("(%s, %s)", written(g, names, l), written(g, names, r))
  | Arrow(l, r) =>
    sprintf("(%s -> %s)", written(g, names, l), written(g, names, r))
  };

/* A signature where the hidden types have the [names]; one without is hidden
   by the signature. */
let rec signature = (g, names, members: list(member)): string => {
  let rec go = (names, left: list(member)) => {
    let ready =
      List.filteri(left, ~f=(_, m) =>
        List.for_all(undeclared([m]), ~f=is_in(_, names))
      );
    if (List.is_empty(left)) {
      [];
    } else {
      let member = pick(g.order, ready);
      let item =
        switch (member) {
        | Type(x, a) =>
          is_in(a, names)
            ? sprintf("type %s = %s", x, written(g, names, Hidden(a)))
            : "type " ++ x
        | Value(x, ty) => sprintf("let %s : %s", x, written(g, names, ty))
        | Module(x, ms) =>
          sprintf("module %s : %s", x, signature(g, names, ms))
        };
      [
        item,
        ...go(
             declared([member]) @ names,
             List.filter(left, ~f=m => !phys_equal(m, member)),
           ),
      ];
    };
  };
  "{ " ++ String.concat(~sep="; ", go(names, members)) ++ " }";
};

/* An item of a module, the names it uses and those it gives. */
type item = {
  text: string,
  uses: list(string),
  gives: list(string),
};
let module_of = (g, items: list(item)): string => {
  let rec go = (given, left) =>
    if (List.is_empty(left)) {
      [];
    } else {
      let item =
        List.filter(left, ~f=({ uses, _ }) =>
          List.for_all(uses, ~f=List.mem(given, _, ~equal=String.equal))
        )
        |> pick(g.order);
      [
        item.text,
        ...go(
             item.gives @ given,
             List.filter(left, ~f=i => !phys_equal(i, item)),
           ),
      ];
    };
  "{ " ++ String.concat(~sep="; ", go([], items)) ++ " }";
};

/* Values */

let paths_to = (scope: scope, ty): list(string) =>
  List.filter_map(values(scope), ~f=((path, found)) =>
    equal_ty(found, ty) ? Some(path) : None
  );

/* The first part of a pair in scope. */
let parts = (scope: scope, ty): list(string) =>
  List.filter_map(values(scope), ~f=((path, found)) =>
    switch (found) {
    | Pair(l, _) when equal_ty(l, ty) =>
      Some(sprintf("(let (l, r) = %s in l)", path))
    | Pair(_)
    | Int
    | Bool
    | Hidden(_)
    | Unknown
    | Arrow(_) => None
    }
  );
let at_hand = (scope, ty) => paths_to(scope, ty) @ parts(scope, ty);

/* The functions in scope to [ty] that there is an argument for. */
let functions = (scope: scope, ty): list((string, ty)) =>
  List.filter_map(values(scope), ~f=((path, found)) =>
    switch (found) {
    | Arrow(l, r) when equal_ty(r, ty) && !List.is_empty(at_hand(scope, l)) =>
      Some((path, l))
    | Arrow(_)
    | Pair(_)
    | Int
    | Bool
    | Unknown
    | Hidden(_) => None
    }
  );

/* A value of type [ty], one of the hidden types only if there is one at hand; if
   it is one of another type, then of one that has a name [there]. */
let rec value =
        (~nameless=false, ~depth=2, ~there=_ => true, g, scope: scope, ty: ty)
        : string =>
  if (slips(~nameless, g)) {
    other_value(g, ~there, scope, ty);
  } else {
    let known = at_hand(scope, ty);
    let calls = depth > 0 ? functions(scope, ty) : [];
    let call = ((f, arg)) =>
      sprintf("%s(%s)", f, value(~depth=depth - 1, g, scope, arg));
    let plain = () =>
      switch (ty) {
      | Int => string_of_int(below(9, g.shape))
      | Bool => Stdlib.Random.State.bool(g.shape) ? "true" : "false"
      | Pair(l, r) =>
        let l = value(~depth, g, scope, l);
        sprintf("(%s, %s)", l, value(~depth, g, scope, r));
      | Hidden(_)
      | Arrow(_)
      | Unknown => pick(g.shape, known)
      };
    if (!List.is_empty(calls) && !one_in(g, 4)) {
      call(pick(g.shape, calls));
    } else if (!List.is_empty(known) && one_in(g, 2)) {
      pick(g.shape, known);
    } else {
      plain();
    };
  }
/* One that is not. */
and other_value = (g, ~there, scope, ty) => {
  let others =
    List.filter(values(scope), ~f=((_, found)) =>
      switch (found) {
      | Hidden(a) => !equal_ty(found, ty) && there(a)
      | Int
      | Bool
      | Pair(_)
      | Unknown
      | Arrow(_) => false
      }
    );
  List.is_empty(others) || one_in(g, 3)
    ? equal_ty(ty, Bool) ? "7" : "true" : fst(pick(g.shape, others));
};

/* Modules */

/* What a hidden type is. */
type def =
  | Number
  | Truth
  | Both;

/* Its type, a value of it, a function of it to a number, and one to itself. */
let def_ty =
  fun
  | Number => "Int"
  | Truth => "Bool"
  | Both => "(Int, Bool)";
let def_value =
  fun
  | Number => "3"
  | Truth => "true"
  | Both => "(4, false)";
let def_read = (d, ty) =>
  switch (d) {
  | Number => sprintf("fun (n : %s) -> n + 1", ty)
  | Truth => sprintf("fun (b : %s) -> (if b then 1 else 0)", ty)
  | Both => sprintf("fun (p : %s) -> (let (n, b) = p in n)", ty)
  };
let def_next = (d, ty) =>
  switch (d) {
  | Number => sprintf("fun (n : %s) -> n + 1", ty)
  | Truth => sprintf("fun (b : %s) -> !b", ty)
  | Both => sprintf("fun (p : %s) -> (let (n, b) = p in (n + 1, !b))", ty)
  };

/* The items about a type [x] of a module, and what its signature can say of
   them. */
let about_type = (g, x: string): (list(item), list(member)) => {
  let a = fresh(g);
  let def = pick(g.shape, [Number, Truth, Both]);
  let other = () =>
    pick(
      g.shape,
      List.filter([Number, Truth, Both], ~f=d => !Poly.equal(d, def)),
    );
  let def_here = () => slips(g) ? other() : def;
  let low = String.lowercase(x);
  /* A value says what type it is of by the name, which is to come first then,
     or not. */
  let item = (name, text) => {
    let by_name = one_in(g, 3);
    {
      text: text(by_name ? x : def_ty(def)),
      uses: by_name ? [x] : [],
      gives: [name],
    };
  };
  let of_def = (name, text) => {
    let d = def_here();
    item(name, ty =>
      sprintf(
        "let %s = %s",
        name,
        text(d, Poly.equal(d, def) ? ty : def_ty(d)),
      )
    );
  };
  let start = low ++ "start";
  let read = low ++ "read";
  let next = low ++ "next";
  let both = low ++ "both";
  let again = low ++ "again";
  let optional = (n, item, member) =>
    one_in(g, n) ? [(item(), member)] : [];
  let earlier = one_in(g, 3);
  let alias = one_in(g, 3);
  let hidden: ty = Hidden(a);
  let start_item = {
    let d = def_here();
    item(start, ty =>
      String.equal(ty, x)
        ? sprintf("let %s : %s = %s", start, x, def_value(d))
        : sprintf("let %s = %s", start, def_value(d))
    );
  };
  let read_item = of_def(read, def_read);
  let values: list((item, member)) =
    [
      (start_item, Value(start, hidden)),
      (read_item, Value(read, Arrow(hidden, Int))),
    ]
    @ optional(
        3,
        () => of_def(next, def_next),
        Value(next, Arrow(hidden, hidden)),
      )
    @ optional(
        4,
        () => {
          let d = def_here();
          item(both, _ => sprintf("let %s = (%s, 5)", both, def_value(d)));
        },
        Value(both, Pair(hidden, Int)),
      )
    @ optional(
        4,
        () =>
          {
            text: sprintf("let %s = %s", again, start),
            uses: [start],
            gives: [again],
          },
        Value(again, hidden),
      );
  let type_items =
    (
      earlier
        ? [
          {
            text: sprintf("type %s = %s", x, def_ty(other())),
            uses: [],
            gives: [x ++ " before"],
          },
        ]
        : []
    )
    @ (
      alias
        ? [
          {
            text: sprintf("type %s0 = %s", x, def_ty(def)),
            uses: [],
            gives: [x ++ "0"],
          },
        ]
        : []
    )
    @ [
      {
        text: sprintf("type %s = %s", x, alias ? x ++ "0" : def_ty(def)),
        uses: (earlier ? [x ++ " before"] : []) @ (alias ? [x ++ "0"] : []),
        gives: [x],
      },
    ];
  (
    type_items @ List.map(values, ~f=fst),
    [Type(x, a), ...List.map(values, ~f=snd)],
  );
};

/* Without some of its values and modules, and what is of a type of theirs. */
let fewer = (g, ~names, members: list(member)): list(member) => {
  let left =
    List.filter(
      members,
      ~f=
        fun
        | Type(_) => true
        | Value(_)
        | Module(_) => !one_in(g, 7),
    );
  let known = declared(left) @ names;
  let left =
    List.filter(left, ~f=m =>
      List.for_all(undeclared([m]), ~f=is_in(_, known))
    );
  List.is_empty(left) ? members : left;
};

/* A module written out, and its members. */
let literal = (g): (string, list(member)) => {
  let (items, members) = about_type(g, "T");
  let (items2, members2) = one_in(g, 3) ? about_type(g, "U") : ([], []);
  let (items3, members3) =
    if (one_in(g, 3)) {
      let (items, members) = about_type(g, "T");
      let text = module_of(g, items);
      let start =
        List.find_map(items, ~f=({ text, gives, _ }) =>
          List.mem(gives, "tstart", ~equal=String.equal)
            ? String.lsplit2(text, ~on='=') |> Option.map(~f=snd) : None
        );
      let hidden =
        List.find_map(
          members,
          ~f=
            fun
            | Type(_, a) => Some(a)
            | Value(_)
            | Module(_) => None,
        );
      (
        [
          {
            text: "module Sub = " ++ text,
            uses: [],
            gives: ["Sub"],
          },
          {
            text: "let of_sub =" ++ Option.value_exn(start),
            uses: [],
            gives: ["of_sub"],
          },
        ],
        [
          Module("Sub", members),
          Value("of_sub", Hidden(Option.value_exn(hidden))),
        ],
      );
    } else {
      ([], []);
    };
  let extra =
    one_in(g, 3)
      ? [
        {
          text: "let extra = 5",
          uses: [],
          gives: ["extra"],
        },
      ]
      : [];
  (
    module_of(g, items @ items2 @ items3 @ extra),
    members @ members2 @ members3,
  );
};

/* What a signature written in [scope] for a module of [members] says, where it
   hides some of the types that the module has from others. */
let resealed = (g, scope, members) => {
  let members = fewer(g, ~names=declared(scope), members);
  let own = declared(members);
  let hides = one_in(g, 2);
  let hidden =
    List.filter(own, ~f=_ => hides || one_in(g, 2)) |> List.map(~f=fst);
  let sealed =
    renewed(g, ~keep=a => !List.mem(hidden, a, ~equal=Int.equal), members);
  (sealed, () => signature(g, declared(scope), sealed));
};

/* A module that has others of [scope] in it, and values of their types. Outside
   of [scope] it is to make sense where only [outer] is. */
let wrapper =
    (g, ~outer: scope, scope: scope): option((string, list(member))) => {
  let known = declared(outer);
  let candidates =
    List.filter(modules(scope), ~f=((_, ms)) =>
      List.for_all(undeclared(ms), ~f=is_in(_, known))
    );
  if (List.is_empty(candidates)) {
    None;
  } else {
    let sub = _ => {
      let (path, ms) = pick(g.shape, candidates);
      let x = sprintf("J%d", fresh(g));
      (
        {
          text: sprintf("module %s = %s", x, path),
          uses: [],
          gives: [x],
        },
        Module(x, ms),
      );
    };
    let subs = List.init(1 + below(2, g.shape), ~f=sub);
    let own = declared(List.map(subs, ~f=snd));
    let there = a => is_in(a, own) || is_in(a, known);
    let types =
      own
      |> List.map(~f=((a, _)): ty => Hidden(a))
      |> List.filter(~f=ty => !List.is_empty(at_hand(scope, ty)));
    let member = _ => {
      let x = sprintf("v%d", fresh(g));
      let ty = pick(g.shape, types);
      (
        {
          text:
            sprintf("let %s = %s", x, value(~depth=1, ~there, g, scope, ty)),
          uses: [],
          gives: [x],
        },
        Value(x, ty),
      );
    };
    let values =
      List.is_empty(types) ? [] : List.init(below(3, g.shape), ~f=member);
    let all = subs @ values;
    Some((module_of(g, List.map(all, ~f=fst)), List.map(all, ~f=snd)));
  };
};

/* A module that is there where [scope] is and makes sense where only [outer] is. */
let exported = (g, ~outer, scope): (string, list(member)) => {
  let known = declared(outer);
  let paths =
    List.filter(modules(scope), ~f=((_, ms)) =>
      List.for_all(undeclared(ms), ~f=is_in(_, known))
    );
  switch (one_in(g, 3) ? None : wrapper(g, ~outer, scope)) {
  | Some(found) => found
  | None => pick(g.shape, paths)
  };
};

/* The members of what leaves a scope for [outer]. A module that is [computed], by
   a call for one, has types of its own, also where it is one that [outer] has. */
let outside = (~computed=false, g, ~outer: scope, members) => {
  let known = declared(outer);
  let own = computed ? declared(members) : [];
  renewed(g, ~keep=a => is_in(a, known) && !is_in(a, own), members);
};

let name = (g): string =>
  sprintf("%s%d", one_in(g, 3) ? "m" : "M", fresh(g));
let bind = (x, sealed, e) =>
  sprintf(
    "%s %s%s = %s in ",
    Char.is_uppercase(x.[0]) ? "module" : "let",
    x,
    Option.value_map(sealed, ~default="", ~f=s => " : " ++ s),
    e,
  );

/* One more module in scope: how it is bound, and its member of the scope. */
let binding = (g, scope: scope): (string, member) => {
  let x = name(g);
  let written = () => {
    let (text, members) = literal(g);
    let members = fewer(g, ~names=[], members);
    (
      bind(x, Some(signature(g, declared(scope), members)), text),
      Module(x, members),
    );
  };
  let known = modules(scope);
  if (List.is_empty(known)) {
    written();
  } else {
    let (path, members) = pick(g.shape, known);
    switch (below(6, g.shape)) {
    | 0
    | 1 => written()
    | 2 => (bind(x, None, path), Module(x, members))
    | 3 =>
      let (members, signature) = resealed(g, scope, members);
      (bind(x, Some(signature()), path), Module(x, members));
    | 4 =>
      /* Of two that a condition chooses from, neither is known. */
      let (members, _) = resealed(g, scope, members);
      let known_to =
        List.map(members, ~f=m =>
          (m, one_in(g, 2) ? 0 : below(4, g.shape))
        );
      let branch = nth =>
        List.map(known_to, ~f=((m, k)) =>
          switch (m) {
          | Value(x, _) when k == nth => Value(x, Unknown)
          | Value(_)
          | Type(_)
          | Module(_) => m
          }
        )
        |> signature(g, declared(scope))
        |> sprintf("(%s : %s)", path);
      let first = branch(1);
      (
        bind(
          x,
          None,
          sprintf(
            "(if %s then %s else %s)",
            value(g, scope, Bool),
            first,
            branch(2),
          ),
        ),
        Module(x, members),
      );
    | _ =>
      switch (wrapper(g, ~outer=scope, scope)) {
      | None => written()
      | Some((text, members)) =>
        if (one_in(g, 3)) {
          let (members, signature) = resealed(g, scope, members);
          (bind(x, Some(signature()), text), Module(x, members));
        } else {
          (bind(x, None, text), Module(x, members));
        }
      }
    };
  };
};

let rec bindings = (g, n, scope: scope): (string, scope) =>
  if (n == 0) {
    ("", scope);
  } else {
    let (text, member) = binding(g, scope);
    let (rest, scope) = bindings(g, n - 1, [member, ...scope]);
    (text ++ rest, scope);
  };

/* The program: it ends in a list of numbers. */
let rec program = (g, n, scope: scope): string =>
  if (n == 0) {
    let numbers =
      List.init(1 + below(3, g.shape), ~f=_ => value(g, scope, Int));
    "([" ++ String.concat(~sep=", ", numbers) ++ "] : [Int])";
  } else {
    let rest = members => program(g, n - 1, members @ scope);
    /* A block with modules of its own, and one that it ends in. */
    let block = scope' => {
      let (inside, inner) = bindings(g, 1 + below(2, g.shape), scope');
      (inside, inner);
    };
    switch (below(11, g.shape)) {
    | 0
    | 1 =>
      let (text, member) = binding(g, scope);
      text ++ rest([member]);
    | 2 =>
      let x = name(g);
      let (inside, inner) = block(scope);
      let (text, ms) = exported(g, ~outer=scope, inner);
      bind(x, None, sprintf("(%s%s)", inside, text))
      ++ rest([Module(x, outside(g, ~outer=scope, ms))]);
    | 3 =>
      /* A module and itself, or one in it, are so outside. Of two others, neither
         says that a type of it is the other's. */
      let (inside, inner) = block(scope);
      let known = declared(scope);
      let paths =
        List.filter(modules(inner), ~f=((_, ms)) =>
          List.for_all(undeclared(ms), ~f=is_in(_, known))
        );
      let (p1, ms1) = pick(g.shape, paths);
      let (p2, ms2) = pick(g.shape, paths);
      let (x1, x2) = (name(g), name(g));
      let outside = outside(g, ~outer=scope);
      let within = (p, q) => String.is_prefix(p ++ ".", ~prefix=q ++ ".");
      let members =
        within(p1, p2) || within(p2, p1)
          ? outside([Module(x1, ms1), Module(x2, ms2)])
          : outside([Module(x1, ms1)]) @ outside([Module(x2, ms2)]);
      let (pat, exp) =
        switch (below(3, g.shape)) {
        | 0 => (
            sprintf("(l=%s, r=%s)", x1, x2),
            sprintf("(r=%s, l=%s)", p2, p1),
          )
        | _ => (sprintf("(%s, %s)", x1, x2), sprintf("(%s, %s)", p1, p2))
        };
      sprintf("let %s = (%s%s) in ", String.lowercase(pat), inside, exp)
      ++ rest(
           List.map(
             members,
             ~f=
               fun
               | Module(x, ms) => Module(String.lowercase(x), ms)
               | (Type(_) | Value(_)) as m => m,
           ),
         );
    | 4 =>
      let (x1, k) = (sprintf("m%d", fresh(g)), sprintf("k%d", fresh(g)));
      let (inside, inner) = block(scope);
      let (text, ms) = exported(g, ~outer=scope, inner);
      /* Beside a module, a value of a type of it is of an unknown one. */
      let number = sprintf("(%s : Int)", value(g, inner, Int));
      sprintf("let (%s, %s) = (%s(%s, %s)) in ", x1, k, inside, text, number)
      ++ rest([Module(x1, outside(g, ~outer=scope, ms)), Value(k, Int)]);
    | 5 =>
      /* Each call makes a module of its own. */
      let (f, x1, x2) = (sprintf("f%d", fresh(g)), name(g), name(g));
      let (inside, inner) = block(scope);
      let (text, ms) = exported(g, ~outer=scope, inner);
      let (fn, arg) =
        one_in(g, 2)
          ? ("fun (u : Int) ->", "(1)") : ("typfun a ->", "@<Int>");
      sprintf("let %s = %s (%s%s) in ", f, fn, inside, text)
      ++ bind(x1, None, f ++ arg)
      ++ bind(x2, None, f ++ arg)
      ++ rest([
           Module(x1, outside(~computed=true, g, ~outer=scope, ms)),
           Module(x2, outside(~computed=true, g, ~outer=scope, ms)),
         ]);
    | 6
    | 7 =>
      let (o, x) = (sprintf("o%d", fresh(g)), sprintf("m%d", fresh(g)));
      let (inside, inner) = block(scope);
      let (text, ms) = exported(g, ~outer=scope, inner);
      let signature = signature(g, declared(inner), ms);
      let (before, ty, some, none) =
        one_in(g, 2)
          ? ("", sprintf("Option(%s)", signature), "Some", "None")
          : (
            sprintf("type R = + Has(%s) + Not in ", signature),
            "R",
            "Has",
            "Not",
          );
      sprintf(
        "let %s = (%s%slet o : %s = %s(%s) in o) in (case %s | %s => [] | %s(%s) => %s end)",
        o,
        inside,
        before,
        ty,
        some,
        text,
        o,
        none,
        some,
        x,
        rest([Module(x, outside(~computed=true, g, ~outer=scope, ms))]),
      );
    | 8 =>
      /* A function of a module, and of a value of a type of it, by a pattern that
         is to match every such value. */
      let n = fresh(g);
      let missed = slips(g);
      let sum = sprintf("+ L%d", n) ++ (missed ? sprintf(" + R%d", n) : "");
      let signature = sprintf("{ type V = %s }", sum);
      sprintf(
        "let f%d = fun (m%d : %s, L%d : m%d.V) -> 6 in ",
        n,
        n,
        signature,
        n,
        n,
      )
      ++ sprintf("let m%d : %s = %s in ", n, signature, signature)
      ++ sprintf(
           "let k%d = f%d(m%d, %s%d) in ",
           n,
           n,
           n,
           missed ? "R" : "L",
           n,
         )
      ++ rest([Value(sprintf("k%d", n), Int)]);
    | _ =>
      /* A function of a module, and of a value of a type of it. */
      let (scope, before) =
        if (List.is_empty(modules(scope))) {
          let (text, member) = binding(g, scope);
          ([member, ...scope], text);
        } else {
          (scope, "");
        };
      let (path, members) = pick(g.shape, modules(scope));
      let (taken, signature) = resealed(g, scope, members);
      let f = sprintf("f%d", fresh(g));
      let m = sprintf("m%d", fresh(g));
      let inner = [Module(m, taken), ...scope];
      /* What the parameter hides, the module can have from another: it is given
         the signature first. */
      let path = sprintf("(%s : %s)", path, signature());
      let own =
        List.filter(values(members), ~f=((x, ty)) =>
          switch (ty) {
          | Hidden(_) =>
            List.Assoc.mem(values(taken), x, ~equal=String.equal)
          | Int
          | Bool
          | Pair(_)
          | Unknown
          | Arrow(_) => false
          }
        );
      if (List.is_empty(own) || one_in(g, 2)) {
        let x = name(g);
        let (text, ms) = exported(g, ~outer=scope, inner);
        before
        ++ sprintf(
             "let %s = fun (%s : %s) -> %s in ",
             f,
             m,
             signature(),
             text,
           )
        ++ bind(x, None, sprintf("%s(%s)", f, path))
        ++ program(
             g,
             n - 1,
             [
               Module(x, outside(~computed=true, g, ~outer=scope, ms)),
               ...scope,
             ],
           );
      } else {
        let (y, k) = (
          sprintf("y%d", fresh(g)),
          sprintf("k%d", fresh(g)),
        );
        let (x, ty) = pick(g.shape, own);
        let ty' = List.Assoc.find_exn(values(taken), x, ~equal=String.equal);
        let body = value(g, [Value(y, ty'), ...inner], Int);
        let ty' = written(g, declared(inner), ty');
        let arg = value(~nameless=true, ~depth=0, g, scope, ty);
        let (between, call) =
          one_in(g, 2)
            ? (", ", sprintf("%s(%s, %s)", f, path, arg))
            : (") -> fun (", sprintf("%s(%s)(%s)", f, path, arg));
        before
        ++ sprintf(
             "let %s = fun (%s : %s%s%s : %s) -> (%s : Int) in let %s = %s in ",
             f,
             m,
             signature(),
             between,
             y,
             ty',
             body,
             k,
             call,
           )
        ++ program(g, n - 1, [Value(k, Int), ...scope]);
      };
    };
  };

/* One program, written in two orders. */
type sample = {
  one: string,
  other: string,
  /* That is so where the type it should have is unknown by design. */
  nameless: bool,
};

let sample = (~slip, rs): sample => {
  let seed = () => Stdlib.Random.State.bits(rs);
  let (shape, order1, order2) = (seed(), seed(), seed());
  let n = 1 + below(3, rs);
  let write = (~slip, order) => {
    let g = {
      shape: Stdlib.Random.State.make([|shape|]),
      order: Stdlib.Random.State.make([|order|]),
      slip,
      asked: ref(0),
      next: ref(0),
      nameless: ref(false),
    };
    let (text, scope) = bindings(g, 1, []);
    let text = text ++ program(g, n, scope);
    (text, g);
  };
  let slip =
    if (slip) {
      let (_, g) = write(~slip=None, order1);
      Some(1 + below(g.asked^, rs));
    } else {
      None;
    };
  let (one, g) = write(~slip, order1);
  let (other, _) = write(~slip, order2);
  {
    one,
    other,
    nameless: g.nameless^,
  };
};

/* What Hazel makes of it */

type outcome =
  | HasMarks(list(Mark.t))
  | Numbers(list(int))
  | Other(Exp.t);

let outcome = (source: string): outcome => {
  let exp = Test_Evaluator_HiddenTypes.parse(source);
  let (map, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
  switch (
    Test_Statics_Prelude.errors(map) |> List.concat_map(~f=((_, ms)) => ms)
  ) {
  | [_, ..._] as marks => HasMarks(marks)
  | [] =>
    let result = Test_Evaluator_Prelude.evaluate(elab);
    let number = (e: Exp.t) =>
      switch (e.term) {
      | Atom(Int(n)) => Some(Bigint.to_int_exn(n))
      /* No other value is a number. */
      | _ => None
      };
    switch (result.term) {
    | ListLit(es) =>
      switch (Option.all(List.map(es, ~f=number))) {
      | Some(ns) => Numbers(ns)
      | None => Other(result)
      }
    /* No other value is a list. */
    | _ => Other(result)
    };
  };
};

let show_outcome =
  fun
  | HasMarks(marks) => Test_Statics_HiddenTypes.show_marks(marks)
  | Numbers(ns) =>
    "[" ++ String.concat(~sep=", ", List.map(ns, ~f=string_of_int)) ++ "]"
  | Other(e) => Test_Evaluator_Prelude.printed_with_ascriptions(e);

let property = (~name, ~count, ~slip, holds) =>
  QCheck_alcotest.to_alcotest(
    QCheck.Test.make(
      ~name,
      ~count,
      QCheck.make(sample(~slip), ~print=({ one, other, _ }) =>
        one ++ "\nor\n" ++ other
      ),
      s =>
      holds(s, outcome(s.one), outcome(s.other))
    ),
  );

let in_other_order = (one, other) =>
  switch (one, other) {
  | (HasMarks(_), HasMarks(_)) => true
  | (Numbers(l), Numbers(r)) when List.equal(Int.equal, l, r) => true
  /* What a failed cast leaves can be anything. */
  | (Other(_), Other(_)) => true
  | (HasMarks(_) | Numbers(_) | Other(_), _) =>
    QCheck.Test.fail_reportf(
      "in one order: %s\nin the other: %s",
      show_outcome(one),
      show_outcome(other),
    )
  };

let tests = (
  "Evaluator.ModuleOrder",
  [
    property(
      ~name="A right program has no marks and ends in its value, in any order",
      ~count=60,
      ~slip=false,
      (_, one, other) =>
      in_other_order(one, other)
      && (
        switch (one) {
        | Numbers(_) => true
        | HasMarks(_)
        | Other(_) => QCheck.Test.fail_report(show_outcome(one))
        }
      )
    ),
    property(
      ~name=
        "A program with a wrong value has marks or ends in its value, in any order",
      ~count=100,
      ~slip=true,
      ({ nameless, _ }, one, other) =>
      in_other_order(one, other)
      && (
        switch (one) {
        | Numbers(_)
        | HasMarks(_) => true
        | Other(_) =>
          nameless
          || QCheck.Test.fail_report("no mark: " ++ show_outcome(one))
        }
      )
    ),
  ],
);
