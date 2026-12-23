open Haz3lcore;
open Language;
open Poly;

/* Programs as lists of items, and edits of whole items, for the per-item
   properties. Edits of characters hardly ever make a type alias, a module
   and a use of `M.T` line up; these do nothing else. Names come from a
   pool of two or three per sort, so shadowing is the rule. An edit says
   what it is (its [kind]) and which items it changes, and [reaches] says
   how a use elsewhere gets to one: the pairs the coverage table counts */

type ty =
  | Base(string)
  | Name(string)
  /* `M.T`, `M.N.T` */
  | Path(list(string), string)
  | Sg(list(spec))
  /* a labeled tuple, whose label a value without it takes from its type */
  | Lab(string, ty)
  /* `(T, ?)`: partly unknown, so a value's own type fills it in */
  | Part(ty)
  /* `proof_of x == 1 end`, a value named in a type */
  | Proof(string)
  /* `A + B` */
  | Ctors(list(string))
and spec =
  | SType(string, ty)
  /* `type T`, hidden */
  | SHide(string)
  | SLet(string, ty)
  | SMod(string, ty);

type gap =
  | Whole
  /* the item's `in` or `;` not typed */
  | No_end
  /* neither its `=` nor its definition */
  | No_eq
  | No_def;

/* how a tuple holds a module: `(M, 1)`, `((M, 2), 1)`, `(a=M, 1)`,
   `((M), 1)` */
type holder =
  | Pair
  | Nested
  | Labeled
  | Wrapped;

type ex =
  | Lit(string)
  | Var(string)
  /* `M.x`, `M.N.x` */
  | Get(list(string), string)
  | Plus(ex, ex)
  | Body(list(item))
  /* fun (m : ty) -> ex */
  | Fun(string, ty, ex)
  | Call(string, ex)
  /* (1, 2) */
  | Two
  /* `case x | A => 1 | B => 2 end` */
  | Case(string)
  /* `proof_object x == 1 end` */
  | Proof_object(string)
  /* `of_prop Truth end`, and `of_prop $p end`: a derivation, and one that
     quotes the value $p */
  | Truth
  | Quote(string)
  /* the module M in a tuple; `let n = Tupled(M, _)` binds n by a pattern of
     that form: `let (n, k) = (M, 1)` */
  | Tupled(string, holder)
  /* `case (M, 1) | (n, k) => n.x end` */
  | Arm(string, holder)
and item = {
  uid: int,
  gap,
  node,
}
and node =
  | Type(string, ty)
  | Let(string, option(ty), ex)
  | Module(string, option(ty), ex)
  | Use(ty);

type t = {
  root: Sort.t,
  items: list(item),
  tail: ex,
};

/* ---- text ---- */

/* a program's tokens: each with a key that stays its own across edits of
   other items, and of other parts of its item; and the space between */
type token =
  | Tok(string, string)
  | Space(string);

let tokens = (p: t): list(token) => {
  let out = ref([]);
  let tok = (key, s) => out := [Tok(key, s), ...out^];
  let sp = s => out := [Space(s), ...out^];
  let sep = (n, f, xs) =>
    List.iteri(
      ~f=
        (i, x) => {
          if (i > 0) {
            n(i);
          };
          f(i, x);
        },
      xs,
    );
  let path = (k, ms, last) =>
    sep(
      i => tok(k ++ ".dot" ++ string_of_int(i), "."),
      (i, x) => tok(k ++ ".p" ++ string_of_int(i), x),
      ms @ [last],
    );
  let proposition = (k, kw, x) => {
    tok(k, kw);
    sp(" ");
    tok(k ++ "x", x);
    sp(" ");
    tok(k ++ "==", "==");
    sp(" ");
    tok(k ++ "1", "1");
    sp(" ");
    tok(k ++ "end", "end");
  };
  let derivation = (k, x) => {
    tok(k, "of_prop");
    sp(" ");
    tok(k ++ "x", x);
    sp(" ");
    tok(k ++ "end", "end");
  };
  let tuple = (k, how, ~rest, ~rest', part) => {
    let around = (k, inner, rest) => {
      tok(k ++ "(", "(");
      inner();
      tok(k ++ ",", ",");
      sp(" ");
      tok(k ++ "r", rest);
      tok(k ++ ")", ")");
    };
    switch (how) {
    | Pair => around(k, part, rest)
    | Nested => around(k, () => around(k ++ "i", part, rest'), rest)
    | Labeled =>
      around(
        k,
        () => {
          tok(k ++ "a", "a");
          tok(k ++ "=", "=");
          part();
        },
        rest,
      )
    | Wrapped =>
      around(
        k,
        () => {
          tok(k ++ "i(", "(");
          part();
          tok(k ++ "i)", ")");
        },
        rest,
      )
    };
  };
  let tupled = (k, how, m) =>
    tuple(k ++ "m", how, ~rest="1", ~rest'="2", () => tok(k, m));
  let rec ty = (k, t: ty) =>
    switch (t) {
    | Base(b) => tok(k, b)
    | Name(n) => tok(k, n)
    | Path(ms, t) => path(k, ms, t)
    | Lab(l, t) =>
      tok(k ++ "(", "(");
      tok(k ++ "l", l);
      sp(" ");
      tok(k ++ "=", "=");
      sp(" ");
      ty(k ++ "t", t);
      tok(k ++ ")", ")");
    | Part(t) =>
      tok(k ++ "(", "(");
      ty(k ++ "t", t);
      tok(k ++ ",", ",");
      sp(" ");
      tok(k ++ "?", "?");
      tok(k ++ ")", ")");
    | Proof(x) => proposition(k, "proof_of", x)
    | Ctors(cs) =>
      sep(
        i => {
          sp(" ");
          tok(k ++ "+" ++ string_of_int(i), "+");
          sp(" ");
        },
        (i, c) => tok(k ++ "c" ++ string_of_int(i), c),
        cs,
      )
    | Sg([]) => tok(k ++ "{", "{}")
    | Sg(specs) =>
      tok(k ++ "{", "{");
      sp(" ");
      sep(
        i => {
          tok(k ++ ";" ++ string_of_int(i), ";");
          sp(" ");
        },
        /* by name: a member keeps its ids when another comes or goes */
        (_, s: spec) => spec(k, s),
        specs,
      );
      sp(" ");
      tok(k ++ "}", "}");
    }
  and spec = (k, s: spec) => {
    let head = (kw, n, op, t) => {
      let k = k ++ "/" ++ kw ++ n;
      tok(k, kw);
      sp(" ");
      tok(k ++ "n", n);
      sp(" ");
      tok(k ++ "=", op);
      sp(" ");
      ty(k ++ "t", t);
    };
    switch (s) {
    | SType(n, t) => head("type", n, "=", t)
    /* the ids it has when shown */
    | SHide(n) =>
      let k = k ++ "/type" ++ n;
      tok(k, "type");
      sp(" ");
      tok(k ++ "n", n);
    | SLet(n, t) => head("let", n, ":", t)
    | SMod(n, t) => head("module", n, ":", t)
    };
  };
  let rec ex = (~ind, k, e: ex) =>
    switch (e) {
    | Lit(s) => tok(k, s)
    | Var(x) => tok(k, x)
    | Get(ms, x) => path(k, ms, x)
    | Plus(a, b) =>
      ex(~ind, k ++ "l", a);
      sp(" ");
      tok(k ++ "+", "+");
      sp(" ");
      ex(~ind, k ++ "r", b);
    | Body([]) => tok(k ++ "{", "{}")
    | Body(members) =>
      tok(k ++ "{", "{");
      let ind = ind ++ "  ";
      let last = List.length(members) - 1;
      List.iteri(
        ~f=
          (i, m) => {
            sp("\n" ++ ind);
            item(~ind, ~ends=i == last ? None : Some(";"), m);
          },
        members,
      );
      sp("\n" ++ String.drop_suffix(ind, 2));
      tok(k ++ "}", "}");
    | Fun(x, t, e) =>
      tok(k ++ "fun", "fun");
      sp(" ");
      tok(k ++ "(", "(");
      tok(k ++ "x", x);
      sp(" ");
      tok(k ++ ":", ":");
      sp(" ");
      ty(k ++ "t", t);
      tok(k ++ ")", ")");
      sp(" ");
      tok(k ++ "->", "->");
      sp(" ");
      ex(~ind, k ++ "e", e);
    | Two =>
      tok(k ++ "(", "(");
      tok(k ++ "l", "1");
      tok(k ++ ",", ",");
      sp(" ");
      tok(k ++ "r", "2");
      tok(k ++ ")", ")");
    | Case(x) =>
      tok(k, "case");
      sp(" ");
      tok(k ++ "x", x);
      List.iter(
        [("A", "1"), ("B", "2")],
        ~f=((c, value)) => {
          let k = k ++ c;
          sp(" ");
          tok(k ++ "|", "|");
          sp(" ");
          tok(k, c);
          sp(" ");
          tok(k ++ "=>", "=>");
          sp(" ");
          tok(k ++ "e", value);
        },
      );
      sp(" ");
      tok(k ++ "end", "end");
    | Proof_object(x) => proposition(k, "proof_object", x)
    | Truth => derivation(k, "Truth")
    | Quote(x) => derivation(k, x)
    | Tupled(m, how) => tupled(k, how, m)
    | Arm(m, how) =>
      tok(k ++ "case", "case");
      sp(" ");
      tupled(k, how, m);
      sp(" ");
      tok(k ++ "|", "|");
      sp(" ");
      tuple(k ++ "p", how, ~rest="k", ~rest'="j", () => tok(k ++ "n", "n"));
      sp(" ");
      tok(k ++ "=>", "=>");
      sp(" ");
      path(k ++ "e", ["n"], "x");
      sp(" ");
      tok(k ++ "end", "end");
    | Call(f, e) =>
      tok(k ++ "f", f);
      tok(k ++ "(", "(");
      ex(~ind, k ++ "a", e);
      tok(k ++ ")", ")");
    }
  and item = (~ind, ~ends, i: item) => {
    let k = string_of_int(i.uid);
    let named = (n, ann) => {
      tok(k ++ "n", n);
      Option.iter(
        ann,
        ~f=t => {
          sp(" ");
          tok(k ++ ":", ":");
          sp(" ");
          ty(k ++ "a", t);
        },
      );
    };
    let head = (kw, n, ann) => {
      tok(k, kw);
      sp(" ");
      named(n, ann);
    };
    let def = f =>
      switch (i.gap) {
      | No_eq => ()
      | No_def =>
        sp(" ");
        tok(k ++ "=", "=");
        sp(" ");
      | Whole
      | No_end =>
        sp(" ");
        tok(k ++ "=", "=");
        sp(" ");
        f(k ++ "d");
      };
    switch (i.node) {
    | Type(n, t) =>
      head("type", n, None);
      def(k => ty(k, t));
    | Let(n, ann, Tupled(_, how) as e) =>
      tok(k, "let");
      sp(" ");
      tuple(k ++ "p", how, ~rest="k", ~rest'="j", () => named(n, ann));
      def(k => ex(~ind, k, e));
    | Let(n, ann, e) =>
      head("let", n, ann);
      def(k => ex(~ind, k, e));
    | Module(n, ann, e) =>
      head("module", n, ann);
      def(k => ex(~ind, k, e));
    | Use(t) =>
      tok(k, "use");
      sp(" ");
      ty(k ++ "d", t);
    };
    switch (i.gap, ends) {
    | (No_end, _)
    | (_, None) => ()
    | (Whole | No_eq | No_def, Some(";")) => tok(k ++ ";", ";")
    | (Whole | No_eq | No_def, Some(s)) =>
      if (i.gap != No_def) {
        sp(" ");
      };
      tok(k ++ "in", s);
    };
  };
  let ends = Sort.equal(p.root, Sort.Mod) ? ";" : "in";
  List.iter(
    ~f=
      i => {
        item(~ind="", ~ends=Some(ends), i);
        sp("\n");
      },
    p.items,
  );
  ex(~ind="", "tail", p.tail);
  List.rev(out^);
};

let text = (p: t): string =>
  String.concat(
    ~sep="",
    List.map(
      ~f=
        fun
        | Tok(_, s)
        | Space(s) => s,
      tokens(p),
    ),
  );

/* the program's segment, each tile under the id [ids] has for its first
   token's key: so an edit keeps the ids of all it leaves alone, as the
   editor does, and those of an item it moves, as undo does. None if the
   text doesn't read token by token */
exception Unlike;
let segment =
    (~ids: Stdlib.Hashtbl.t(string, Id.t), p: t): option(Segment.t) => {
  let toks = tokens(p);
  let left =
    ref(
      List.filter_map(
        ~f=
          fun
          | Tok(k, s) => Some((k, s))
          | Space(_) => None,
        toks,
      ),
    );
  let id_of = key =>
    switch (Stdlib.Hashtbl.find_opt(ids, key)) {
    | Some(id) => id
    | None =>
      let id = Id.mk();
      Stdlib.Hashtbl.replace(ids, key, id);
      id;
    };
  /* the token before, and what stood between it and the next so far */
  let last = ref(("", 0));
  let next = s =>
    switch (left^) {
    | [(k, s'), ...rest] when String.equal(s, s') =>
      left := rest;
      last := (k, 0);
      k;
    | _ => raise(Unlike)
    };
  /* an id new at each reading would be an edit of the item it is in */
  let between = () => {
    let (k, n) = last^;
    last := (k, n + 1);
    id_of(k ++ " " ++ string_of_int(n));
  };
  let rec seg = (ps: Segment.t): Segment.t =>
    List.rev(
      List.fold_left(~f=(acc, p) => [piece(p), ...acc], ~init=[], ps),
    )
  and piece = (p: Piece.t): Piece.t =>
    switch (p) {
    | Secondary(w) =>
      Secondary({
        ...w,
        id: between(),
      })
    | Grout(g) =>
      Grout({
        ...g,
        id: between(),
      })
    | Projector(_) => p
    | Tile(t) =>
      let rec go = (labels, children, key, acc) =>
        switch (labels, children) {
        | ([], _) => (key, List.rev(acc))
        | ([l, ...ls], cs) =>
          let k = next(l);
          let key = Option.value(~default=k, key);
          switch (cs) {
          | [c, ...cs] => go(ls, cs, Some(key), [seg(c), ...acc])
          | [] => go(ls, [], Some(key), acc)
          };
        };
      let (key, children) =
        go(Tile.effective_label(t), t.children, None, []);
      Tile({
        ...t,
        id: Option.value_map(key, ~default=t.id, ~f=id_of),
        children,
      });
    };
  let src = text(p);
  let read =
    switch (CorpusUtil.parse(~root=p.root, src)) {
    | Some(s) => Some(s)
    /* unfinished: as if typed */
    | None => CorpusUtil.typed_seg(~root=p.root, src)
    };
  Option.bind(read, ~f=s =>
    switch (seg(s)) {
    | s => Some(s)
    | exception Unlike => None
    }
  );
};

/* ---- scope ---- */

/* a module's or signature's members as a path sees them: name and the item
   that gives it; [hops]: what a use goes through to see them */
type hop =
  | Direct
  | Alias
  | Member
  | Deep_member
  | Module_alias
  | Signature
  | Value;

let show_hop =
  fun
  | Direct => "directly"
  | Alias => "alias of alias"
  | Member => "M.T"
  | Deep_member => "M.N.T"
  | Module_alias => "module alias"
  | Signature => "signature"
  | Value => "value";

let hops = [
  Direct,
  Alias,
  Member,
  Deep_member,
  Module_alias,
  Signature,
  Value,
];

type shape = {
  types: list((string, int)),
  vals: list((string, int)),
  mods: list((string, shape)),
  /* the items between a use and the members */
  via: list((list(hop), int)),
};

type scope = {
  s_types: list((string, int)),
  s_vals: list((string, int)),
  s_shapes: list((string, shape)),
  /* the signatures type aliases stand for */
  s_sigs: list((string, shape)),
};

let empty_scope = {
  s_types: [],
  s_vals: [],
  s_shapes: [],
  s_sigs: [],
};

let find = (xs, n) => List.Assoc.find(xs, n, ~equal=String.equal);

let rec sig_shape = (~owner, scope: scope, t: ty): option(shape) =>
  switch (t) {
  | Sg(specs) =>
    Some(
      List.fold_left(
        ~f=
          (sh, s: spec) =>
            switch (s) {
            | SType(n, _)
            | SHide(n) => {
                ...sh,
                types: [(n, owner), ...sh.types],
              }
            | SLet(n, _) => {
                ...sh,
                vals: [(n, owner), ...sh.vals],
              }
            | SMod(n, t) => {
                ...sh,
                vals: [(n, owner), ...sh.vals],
                mods:
                  switch (sig_shape(~owner, scope, t)) {
                  | Some(m) => [(n, m), ...sh.mods]
                  | None => sh.mods
                  },
              }
            },
        ~init={
          types: [],
          vals: [],
          mods: [],
          via: [],
        },
        specs,
      ),
    )
  | Name(n) =>
    Option.map(find(scope.s_sigs, n), ~f=sh =>
      {
        ...sh,
        via:
          switch (find(scope.s_types, n)) {
          | Some(uid) => [([Signature], uid), ...sh.via]
          | None => sh.via
          },
      }
    )
  | Base(_)
  | Path(_)
  | Lab(_)
  | Part(_)
  | Ctors(_)
  | Proof(_) => None
  };

/* what a path's root and modules lead to, with each item on the way */
let rec walk =
        (scope: scope, ms: list(string))
        : option((shape, list((list(hop), int)))) =>
  switch (ms) {
  | [] => None
  | [root, ...rest] =>
    let start =
      switch (find(scope.s_shapes, root), find(scope.s_vals, root)) {
      | (Some(sh), Some(uid)) => Some((sh, [([], uid), ...sh.via]))
      | _ =>
        switch (find(scope.s_sigs, root), find(scope.s_types, root)) {
        | (Some(sh), Some(uid)) => Some((sh, [([Signature], uid)]))
        | _ => None
        }
      };
    List.fold_left(
      ~f=
        (at, m) =>
          Option.bind(at, ~f=((sh, via)) =>
            Option.map(find(sh.mods, m), ~f=inner =>
              (
                inner,
                switch (find(sh.vals, m)) {
                | Some(uid) => [([], uid), ...inner.via] @ via
                | None => inner.via @ via
                },
              )
            )
          ),
      ~init=start,
      rest,
    );
  }
and path_uses = (scope, ms, pick): list((list(hop), int)) => {
  let step = List.length(ms) > 1 ? Deep_member : Member;
  switch (walk(scope, ms)) {
  | None => []
  | Some((sh, via)) =>
    let through = List.concat_map(~f=fst, via);
    List.map(~f=((hs, uid)) => ([step, ...hs], uid), via)
    @ (
      switch (pick(sh)) {
      | Some(uid) => [([step, ...through], uid)]
      | None => []
      }
    );
  };
};

let rec ty_uses = (scope: scope, t: ty): list((list(hop), int)) =>
  switch (t) {
  | Base(_)
  | Ctors(_) => []
  | Name(n) =>
    switch (find(scope.s_types, n)) {
    | Some(uid) => [([Direct], uid)]
    | None => []
    }
  | Path(ms, n) => path_uses(scope, ms, sh => find(sh.types, n))
  | Lab(_, t)
  | Part(t) => ty_uses(scope, t)
  | Proof(x) =>
    switch (find(scope.s_vals, x)) {
    | Some(uid) => [([Value], uid)]
    | None => []
    }
  | Sg(specs) =>
    /* a member may use one before it, which hides the scope's */
    snd(
      List.fold_left(
        ~f=
          ((scope, uses), s: spec) =>
            switch (s) {
            | SType(n, t) => (
                {
                  ...scope,
                  s_types:
                    List.Assoc.remove(scope.s_types, n, ~equal=String.equal),
                },
                ty_uses(scope, t) @ uses,
              )
            | SHide(n) => (
                {
                  ...scope,
                  s_types:
                    List.Assoc.remove(scope.s_types, n, ~equal=String.equal),
                },
                uses,
              )
            | SLet(_, t)
            | SMod(_, t) => (scope, ty_uses(scope, t) @ uses)
            },
        ~init=(scope, []),
        specs,
      ),
    )
  };

let as_signature = List.map(~f=((hs, uid)) => ([Signature, ...hs], uid));

/* [p]'s uses: for each item, a type or value it names and how. And the
   scope each item is read in */
type graph = {
  uses: list((int, list((list(hop), int)))),
  scopes: list((int, scope)),
  is_type: list(int),
};

let tail_uid = (-1);

let graph = (p: t): graph => {
  let uses = ref([]);
  let scopes = ref([]);
  let is_type = ref([]);
  let rec ex =
          (~uid, scope: scope, e: ex)
          : (list((list(hop), int)), option(shape)) =>
    switch (e) {
    | Lit(_)
    | Two
    | Truth => ([], None)
    | Case(x)
    | Proof_object(x)
    | Quote(x)
    | Tupled(x, _)
    | Var(x) =>
      switch (find(scope.s_vals, x)) {
      | None => ([], None)
      | Some(v) =>
        switch (find(scope.s_shapes, x)) {
        | None => ([([Value], v)], None)
        | Some(sh) => (
            [([Module_alias], v)],
            Some({
              ...sh,
              via: [([Module_alias], v), ...sh.via],
            }),
          )
        }
      }
    | Get(ms, x) => (
        List.map(
          ~f=((hs, uid)) => ([Value, ...hs], uid),
          path_uses(scope, ms, sh => find(sh.vals, x)),
        ),
        None,
      )
    | Arm(m, _) => (
        List.map(
          ~f=((hs, uid)) => ([Value, Module_alias, ...hs], uid),
          path_uses(scope, [m], sh => find(sh.vals, "x")),
        ),
        None,
      )
    | Plus(a, b) => (
        fst(ex(~uid, scope, a)) @ fst(ex(~uid, scope, b)),
        None,
      )
    | Call(f, e) => (
        fst(ex(~uid, scope, Var(f))) @ fst(ex(~uid, scope, e)),
        None,
      )
    | Fun(x, t, e) =>
      let inner = {
        ...scope,
        s_vals: [(x, uid), ...scope.s_vals],
        s_shapes:
          switch (sig_shape(~owner=uid, scope, t)) {
          | Some(sh) => [(x, sh), ...scope.s_shapes]
          | None => scope.s_shapes
          },
      };
      (as_signature(ty_uses(scope, t)) @ fst(ex(~uid, inner, e)), None);
    | Body(members) =>
      let after = items(scope, members);
      let own = (inner, outer) =>
        List.take(inner, List.length(inner) - List.length(outer));
      (
        [],
        Some({
          types: own(after.s_types, scope.s_types),
          vals: own(after.s_vals, scope.s_vals),
          mods: own(after.s_shapes, scope.s_shapes),
          via: [],
        }),
      );
    }
  and items = (scope: scope, xs): scope =>
    List.fold_left(~f=item, ~init=scope, xs)
  and item = (scope: scope, i: item): scope => {
    let uid = i.uid;
    scopes := [(uid, scope), ...scopes^];
    let note = us => uses := [(uid, us), ...uses^];
    let bind = (n, ann, e) => {
      let (us, sh) = ex(~uid, scope, e);
      let (ann_uses, ann_shape) =
        switch (ann) {
        | None => ([], None)
        | Some(t) => (ty_uses(scope, t), sig_shape(~owner=uid, scope, t))
        };
      note((ann_shape == None ? ann_uses : as_signature(ann_uses)) @ us);
      let sh =
        switch (sh, ann_shape) {
        | (Some(sh), Some(sealed)) =>
          Some({
            ...sh,
            via: [([Signature], uid), ...sealed.via] @ sh.via,
          })
        | (None, sh)
        | (sh, None) => sh
        };
      {
        ...scope,
        s_vals: [(n, uid), ...scope.s_vals],
        s_shapes:
          switch (sh) {
          | Some(sh) => [(n, sh), ...scope.s_shapes]
          | None => List.Assoc.remove(scope.s_shapes, n, ~equal=String.equal)
          },
      };
    };
    switch (i.node) {
    | Type(n, t) =>
      is_type := [uid, ...is_type^];
      note(ty_uses(scope, t));
      {
        ...scope,
        s_types: [(n, uid), ...scope.s_types],
        s_sigs:
          switch (sig_shape(~owner=uid, scope, t)) {
          | Some(sh) => [(n, sh), ...scope.s_sigs]
          | None => List.Assoc.remove(scope.s_sigs, n, ~equal=String.equal)
          },
      };
    | Let(n, ann, e)
    | Module(n, ann, e) => bind(n, ann, e)
    | Use(t) =>
      note(ty_uses(scope, t));
      scope;
    };
  };
  let last = items(empty_scope, p.items);
  scopes := [(tail_uid, last), ...scopes^];
  uses := [(tail_uid, fst(ex(~uid=tail_uid, last, p.tail))), ...uses^];
  {
    uses: uses^,
    scopes: scopes^,
    is_type: is_type^,
  };
};

/* the ways some use in [g] reaches [target]: every hop of every chain of
   uses that ends at it */
let reaches = (g: graph, target: int): list(hop) => {
  let equal = Int.equal;
  let uses = uid =>
    Option.value(~default=[], List.Assoc.find(g.uses, uid, ~equal));
  let typed = uid => List.mem(g.is_type, uid, ~equal);
  let out = ref([]);
  let add = hs => out := hs @ out^;
  let rec go = (fuel, seen, hs, uid) =>
    fuel == 0
      ? ()
      : List.iter(
          uses(uid),
          ~f=((via, next)) => {
            let first = List.is_empty(seen);
            /* leaving an alias by a name in its definition */
            let here =
              !first && typed(uid) && List.mem(via, Direct, ~equal=(==))
                ? [Alias, ...via] : via;
            if (next == target) {
              add(
                first && List.for_all(via, ~f=h => h == Direct || h == Value)
                  ? [Direct] : List.filter(~f=h => h != Direct, here @ hs),
              );
            } else if (!List.mem(seen, next, ~equal)) {
              go(
                fuel - 1,
                [uid, ...seen],
                List.filter(~f=h => h != Direct, here) @ hs,
                next,
              );
            };
          },
        );
  List.iter(g.uses, ~f=((uid, _)) =>
    uid == target ? () : go(4, [], [], uid)
  );
  List.dedup_and_sort(~compare=Poly.compare, out^);
};

/* ---- edits ---- */

type edit = {
  /* a row of the coverage table */
  kind: string,
  /* the items it changes, before and after */
  targets: list(int),
  after: Lazy.t(t),
};

let rec map_items = (f: list(item) => list(item), xs: list(item)) =>
  f(
    List.map(
      ~f=
        i =>
          switch (i.node) {
          | Module(n, ann, Body(ms)) => {
              ...i,
              node: Module(n, ann, Body(map_items(f, ms))),
            }
          | Let(n, ann, Body(ms)) => {
              ...i,
              node: Let(n, ann, Body(map_items(f, ms))),
            }
          | Module(_)
          | Let(_)
          | Type(_)
          | Use(_) => i
          },
      xs,
    ),
  );

/* every item, with the module it is in (None: the top level), its depth
   and its place among its siblings */
type place = {
  item,
  inside: option(int),
  depth: int,
  index: int,
  siblings: list(item),
};

let places = (p: t): list(place) => {
  let rec go = (inside, depth, xs) =>
    List.concat(
      List.mapi(
        ~f=
          (index, item) =>
            [
              {
                item,
                inside,
                depth,
                index,
                siblings: xs,
              },
              ...switch (item.node) {
                 | Module(_, _, Body(ms))
                 | Let(_, _, Body(ms)) => go(Some(item.uid), depth + 1, ms)
                 | Module(_)
                 | Let(_)
                 | Type(_)
                 | Use(_) => []
                 },
            ],
        xs,
      ),
    );
  go(None, 0, p.items);
};

let next_uid = (p: t): int =>
  1 + List.fold_left(~f=(m, pl) => max(m, pl.item.uid), ~init=0, places(p));

/* the items of the level [inside] rewritten */
let at_level = (inside: option(int), f, p: t): t => {
  let rec go = xs =>
    List.map(
      ~f=
        i => {
          let body = ms =>
            i.uid == Option.value(inside, ~default=-2) ? f(ms) : go(ms);
          switch (i.node) {
          | Module(n, ann, Body(ms)) => {
              ...i,
              node: Module(n, ann, Body(body(ms))),
            }
          | Let(n, ann, Body(ms)) => {
              ...i,
              node: Let(n, ann, Body(body(ms))),
            }
          | Module(_)
          | Let(_)
          | Type(_)
          | Use(_) => i
          };
        },
      xs,
    );
  {
    ...p,
    items: inside == None ? f(p.items) : go(p.items),
  };
};

let on_item = (uid: int, f: item => item, p: t): t => {
  ...p,
  items: map_items(List.map(~f=i => i.uid == uid ? f(i) : i), p.items),
};

let insert_at = (k, x, xs) => List.take(xs, k) @ [x, ...List.drop(xs, k)];
let remove_at = (k, xs) => List.take(xs, k) @ List.drop(xs, k + 1);
let without = (uid, xs) => List.filter(~f=i => i.uid != uid, xs);

let bound = (i: item): string =>
  switch (i.node) {
  | Type(n, _)
  | Let(n, _, _)
  | Module(n, _, _) => n
  | Use(_) => ""
  };
let sort_name = (i: item): string =>
  switch (i.node) {
  | Type(_) => "type"
  | Let(_) => "let"
  | Module(_) => "module"
  | Use(_) => "use"
  };

/* the types a name or path in [scope] gives, innermost first */
let types_in = (scope: scope): list(ty) => {
  let once = List.dedup_and_sort(~compare=Poly.compare);
  let names = List.map(~f=((n, _)) => Name(n), scope.s_types);
  let rec paths = (ms, sh: shape) =>
    List.map(~f=((n, _)) => Path(ms, n), sh.types)
    @ List.concat_map(~f=((m, sh)) => paths(ms @ [m], sh), sh.mods);
  once(
    names
    @ List.concat_map(~f=((m, sh)) => paths([m], sh), scope.s_shapes)
    @ List.concat_map(~f=((m, sh)) => paths([m], sh), scope.s_sigs),
  );
};
let is_signature = (scope: scope, t: ty) =>
  switch (t) {
  | Name(n) => Option.is_some(find(scope.s_sigs, n))
  | Sg(_) => true
  | Base(_)
  | Path(_)
  | Lab(_)
  | Part(_)
  | Ctors(_)
  | Proof(_) => false
  };

let vals_in = (scope: scope): list(ex) => {
  let rec paths = (ms, sh: shape) =>
    List.filter_map(
      ~f=
        ((n, _)) =>
          Option.is_some(find(sh.mods, n)) ? None : Some(Get(ms, n)),
      sh.vals,
    )
    @ List.concat_map(~f=((m, sh)) => paths(ms @ [m], sh), sh.mods);
  List.dedup_and_sort(
    ~compare=Poly.compare,
    List.filter_map(
      ~f=
        ((n, _)) =>
          Option.is_some(find(scope.s_shapes, n)) ? None : Some(Var(n)),
      scope.s_vals,
    )
    @ List.concat_map(~f=((m, sh)) => paths([m], sh), scope.s_shapes),
  );
};

/* the signature that says of [members] just what they define, types as
   written where they are */
let signature_of = (members: list(item)): ty => {
  let rec specs = members => {
    let (_, out) =
      List.fold_right(
        ~f=
          (i, (seen, out)) => {
            let key = (sort_name(i) == "type", bound(i));
            List.mem(seen, key, ~equal=(==))
              ? (seen, out)
              : (
                [key, ...seen],
                switch (i.node) {
                | Type(n, t) => [SType(n, t), ...out]
                | Let(n, Some(t), _) => [SLet(n, t), ...out]
                | Let(n, None, Lit("true")) => [
                    SLet(n, Base("Bool")),
                    ...out,
                  ]
                | Let(n, None, _) => [SLet(n, Base("Int")), ...out]
                | Module(n, Some(t), _) => [SMod(n, t), ...out]
                | Module(n, None, Body(ms)) => [
                    SMod(n, Sg(specs(ms))),
                    ...out,
                  ]
                | Module(n, None, _) => [SMod(n, Sg([])), ...out]
                | Use(_) => out
                },
              );
          },
        ~init=([], []),
        members,
      );
    out;
  };
  Sg(specs(members));
};

/* the same, its types hidden, those of its modules too */
let rec hiding = (t: ty): ty =>
  switch (t) {
  | Sg(specs) =>
    Sg(
      List.map(specs, ~f=(s: spec) =>
        switch (s) {
        | SType(n, _) => SHide(n)
        | SMod(n, t) => SMod(n, hiding(t))
        | SHide(_)
        | SLet(_) => s
        }
      ),
    )
  | Base(_)
  | Name(_)
  | Path(_)
  | Lab(_)
  | Part(_)
  | Proof(_)
  | Ctors(_) => t
  };

let flip = (t: ty): ty =>
  switch (t) {
  | Base("Int") => Base("Bool")
  | Base(_)
  | Name(_)
  | Path(_)
  | Sg(_) => Base("Int")
  | Lab("a", t) => Lab("b", t)
  | Lab(_, t)
  | Part(t) => t
  | Proof(_) => Base("Int")
  | Ctors(["A", ...cs]) => Ctors(["C", ...cs])
  | Ctors(_) => Base("Int")
  };
let flip_lit = (e: ex): ex =>
  switch (e) {
  | Lit("1") => Lit("true")
  | Case(_)
  | Two
  | Truth
  | Proof_object(_)
  | Quote(_)
  | Tupled(_)
  | Arm(_)
  | Lit(_)
  | Var(_)
  | Get(_)
  | Plus(_)
  | Body(_)
  | Fun(_)
  | Call(_) => Lit("1")
  };

let type_names = ["T", "U"];
let val_names = ["x", "y"];
let holders = [Pair, Nested, Labeled, Wrapped];
/* what a derivation can quote */
let quoted = "$p";
let module_names = ["M", "N"];

/* every edit of [p], by the rows of the table. What it puts in comes from
   the scope there, or doesn't: a name bound below, or nowhere */
let edits = (p: t): list(edit) => {
  let g = graph(p);
  let ps = places(p);
  let new_uid = next_uid(p);
  let scope_at = uid =>
    Option.value(
      ~default=empty_scope,
      List.Assoc.find(g.scopes, uid, ~equal=Int.equal),
    );
  let edit = (kind, targets, after) => {
    kind,
    targets,
    after,
  };
  /* where an item can go: each level's gaps */
  let levels =
    List.dedup_and_sort(
      ~compare=((a, _, _), (b, _, _)) => Poly.compare(a, b),
      [
        (None, 0, p.items),
        ...List.filter_map(
             ~f=
               pl =>
                 switch (pl.item.node) {
                 | Module(_, _, Body(ms))
                 | Let(_, _, Body(ms)) =>
                   Some((Some(pl.item.uid), pl.depth + 1, ms))
                 | Module(_)
                 | Let(_)
                 | Type(_)
                 | Use(_) => None
                 },
             ps,
           ),
      ],
    );
  let where = (depth, k) =>
    depth == 0 ? k == 0 ? "top" : "between" : depth == 1 ? "in M" : "in M.N";
  let mk = node => {
    uid: new_uid,
    gap: Whole,
    node,
  };
  let gap_scope = (items, k) =>
    switch (List.nth(items, k), List.last(items)) {
    | (Some(i), _) => scope_at(i.uid)
    /* past the last: approximately its own */
    | (None, Some(i)) => scope_at(i.uid)
    | (None, None) => empty_scope
    };
  let inserts =
    List.concat_map(levels, ~f=((inside, depth, items)) =>
      List.concat_map(
        List.init(List.length(items) + 1, ~f=Fn.id),
        ~f=k => {
          let scope = gap_scope(items, k);
          let above = (sort, n) =>
            List.exists(
              sort == "type"
                ? List.map(~f=fst, scope.s_types)
                : List.map(~f=fst, scope.s_vals),
              ~f=String.equal(n),
            );
          let anywhere = (sort, n) =>
            List.exists(ps, ~f=pl =>
              String.equal(bound(pl.item), n)
              && sort == "type" == (sort_name(pl.item) == "type")
            );
          let named = (sort, n) =>
            above(sort, n)
              ? "a name from above"
              : anywhere(sort, n) ? "a name from below" : "new name";
          let put = (sort, n, node) =>
            edit(
              "insert "
              ++ sort
              ++ " "
              ++ (sort == "type" ? where(depth, k) ++ ", " : "")
              ++ named(sort, n),
              [new_uid],
              lazy(at_level(inside, insert_at(k, mk(node)), p)),
            );
          let fresh_ty = Base("Bool");
          List.concat_map(
            type_names,
            ~f=n => {
              let refs = List.take(types_in(scope), 2);
              List.map([fresh_ty, ...refs], ~f=t =>
                put("type", n, Type(n, t))
              );
            },
          )
          @ List.map(val_names, ~f=n =>
              put("let", n, Let(n, None, Lit("true")))
            )
          @ List.map(module_names, ~f=n =>
              put(
                "module",
                n,
                Module(
                  n,
                  None,
                  Body([
                    {
                      uid: new_uid + 1,
                      gap: Whole,
                      node: Type("T", Base("Bool")),
                    },
                  ]),
                ),
              )
            );
        },
      )
    );
  let of_item = (pl: place): list(edit) => {
    let i = pl.item;
    let sort = sort_name(i);
    let scope = scope_at(i.uid);
    let set = (kind, node) =>
      edit(
        kind,
        [i.uid],
        lazy(
          on_item(
            i.uid,
            i =>
              {
                ...i,
                node,
              },
            p,
          )
        ),
      );
    let delete =
      edit(
        "delete " ++ sort,
        [i.uid],
        lazy(at_level(pl.inside, without(i.uid), p)),
      );
    /* the same again, all in it new, as pasted over itself */
    let again = {
      let next = ref(new_uid - 1);
      let anew = (i: item): item => {
        incr(next);
        {
          ...i,
          uid: next^,
        };
      };
      edit(
        "write again " ++ sort,
        [i.uid],
        lazy(
          at_level(
            pl.inside,
            List.map(~f=j =>
              j.uid == i.uid
                ? List.hd_exn(map_items(List.map(~f=anew), [j])) : j
            ),
            p,
          )
        ),
      );
    };
    let other =
      List.filter(~f=t => !is_signature(scope, t), types_in(scope));
    let rename = (names, f) =>
      List.filter_map(names, ~f=n =>
        String.equal(n, bound(i))
          ? None : Some(set("rename " ++ sort, f(n)))
      );
    let specs = (n, ss: list(spec), into: ty => node) => {
      let drop = k => into(Sg(remove_at(k, ss)));
      let retype = (k, s: spec) =>
        into(
          Sg(
            List.mapi(
              ~f=
                (j, x) =>
                  j == k
                    ? switch (s) {
                      | SType(n, t) => SType(n, flip(t))
                      | SHide(n) => SType(n, Base("Int"))
                      | SLet(n, t) => SLet(n, flip(t))
                      | SMod(n, _) => SMod(n, Sg([]))
                      }
                    : x,
              ss,
            ),
          ),
        );
      ignore(n);
      List.concat(
        List.mapi(
          ~f=
            (k, s: spec) => {
              let sort =
                switch (s) {
                | SType(_)
                | SHide(_) => "type"
                | SLet(_) => "let"
                | SMod(_) => "module"
                };
              [
                set("signature: drop " ++ sort ++ " member", drop(k)),
                set(
                  switch (s) {
                  | SHide(_) => "signature: show type member"
                  | SType(_)
                  | SLet(_)
                  | SMod(_) => "signature: change " ++ sort ++ " member"
                  },
                  retype(k, s),
                ),
                ...switch (s) {
                   | SType(n, _) => [
                       set(
                         "signature: hide type member",
                         into(
                           Sg(
                             List.mapi(ss, ~f=(j, x) =>
                               j == k ? SHide(n) : x
                             ),
                           ),
                         ),
                       ),
                     ]
                   | SHide(_)
                   | SLet(_)
                   | SMod(_) => []
                   },
              ];
            },
          ss,
        ),
      )
      @ [
        set(
          "signature: add type member",
          into(Sg([SType("U", Base("Int")), ...ss])),
        ),
        set(
          "signature: add let member",
          into(Sg(ss @ [SLet("y", Base("Int"))])),
        ),
      ];
    };
    let of_node =
      switch (i.node) {
      | Type(n, t) =>
        [set("change type", Type(n, flip(t)))]
        @ List.filter_map(List.take(other, 3), ~f=t' =>
            t' == t ? None : Some(set("change type", Type(n, t')))
          )
        @ rename(type_names, n => Type(n, t))
        @ (
          switch (t) {
          | Sg(ss) => specs(n, ss, t => Type(n, t))
          | Base(_)
          | Name(_)
          | Path(_)
          | Lab(_)
          | Part(_)
          | Ctors(_)
          | Proof(_) => []
          }
        )
      | Let(n, ann, e) when String.equal(n, quoted) => [
          set("change let", Let(n, ann, e == Truth ? Lit("1") : Truth)),
        ]
      | Let(n, ann, e) =>
        (
          switch (e) {
          | Case(_)
          | Two
          | Truth
          | Proof_object(_)
          | Quote(_)
          | Tupled(_)
          | Arm(_)
          | Lit(_)
          | Var(_)
          | Get(_)
          | Plus(_) => [
              set("change let", Let(n, ann, flip_lit(e))),
              set(
                "change let",
                Let(n, ann == None ? Some(Base("Bool")) : None, e),
              ),
            ]
          | Body(_)
          | Fun(_)
          | Call(_) => []
          }
        )
        @ (
          switch (e) {
          | Body(_) => []
          | Case(_)
          | Two
          | Truth
          | Proof_object(_)
          | Quote(_)
          | Tupled(_)
          | Arm(_)
          | Lit(_)
          | Var(_)
          | Get(_)
          | Plus(_)
          | Fun(_)
          | Call(_) =>
            List.map(List.take(other, 2), ~f=t =>
              set("change let", Let(n, Some(t), e))
            )
          }
        )
        @ (
          switch (e) {
          | Var(m)
          | Tupled(m, _)
          | Arm(m, _) when Option.is_some(find(scope.s_shapes, m)) =>
            List.filter_map(module_names, ~f=m' =>
              String.equal(m, m')
                ? None
                : Some(
                    set(
                      "change the module in a let",
                      Let(
                        n,
                        ann,
                        switch (e) {
                        | Tupled(_, how) => Tupled(m', how)
                        | Arm(_, how) => Arm(m', how)
                        | _ => Var(m')
                        },
                      ),
                    ),
                  )
            )
          /* no module */
          | _ => []
          }
        )
        @ rename(val_names, n => Let(n, ann, e))
      | Module(n, ann, e) =>
        rename(module_names, n => Module(n, ann, e))
        @ (
          switch (ann) {
          | Some(t) =>
            [set("remove signature", Module(n, None, e))]
            @ (
              switch (t) {
              | Sg(ss) => specs(n, ss, t => Module(n, Some(t), e))
              | Base(_)
              | Name(_)
              | Path(_)
              | Lab(_)
              | Part(_)
              | Ctors(_)
              | Proof(_) => []
              }
            )
          | None =>
            switch (e) {
            | Body(ms) => [
                set("add signature", Module(n, Some(signature_of(ms)), e)),
                set(
                  "add signature that hides",
                  Module(n, Some(hiding(signature_of(ms))), e),
                ),
              ]
            | Lit(_)
            | Var(_)
            | Get(_)
            | Plus(_)
            | Fun(_)
            | Call(_)
            | Case(_)
            | Two
            | Truth
            | Proof_object(_)
            | Quote(_)
            | Tupled(_)
            | Arm(_) => []
            }
          }
        )
        @ (
          switch (e) {
          | Var(m) =>
            List.filter_map(module_names, ~f=m' =>
              String.equal(m, m')
                ? None
                : Some(set("change module", Module(n, ann, Var(m'))))
            )
          | Lit(_)
          | Get(_)
          | Plus(_)
          | Body(_)
          | Fun(_)
          | Call(_)
          | Case(_)
          | Two
          | Truth
          | Proof_object(_)
          | Quote(_)
          | Tupled(_)
          | Arm(_) => []
          }
        )
      | Use(t) => [
          set("change use", Use(flip(t))),
          ...List.filter_map(List.take(other, 2), ~f=t' =>
               t' == t ? None : Some(set("change use", Use(t')))
             ),
        ]
      };
    let moves = {
      let swap = (kind, k) =>
        k < 0 || k + 1 >= List.length(pl.siblings)
          ? []
          : [
            edit(
              kind ++ " " ++ sort,
              [i.uid],
              lazy(
                at_level(
                  pl.inside,
                  xs => {
                    let x = List.nth_exn(xs, k);
                    insert_at(k + 1, x, remove_at(k, xs));
                  },
                  p,
                )
              ),
            ),
          ];
      let into =
        List.concat_map([pl.index - 1, pl.index + 1], ~f=k =>
          switch (List.nth(pl.siblings, k)) {
          | Some({ uid, node: Module(_, _, Body(ms)), _ })
              when k >= 0 && sort != "use" =>
            List.map([0, List.length(ms)], ~f=at =>
              edit(
                "move into a module, " ++ sort,
                [i.uid],
                lazy(
                  p
                  |> at_level(pl.inside, without(i.uid))
                  |> at_level(Some(uid), insert_at(at, i))
                ),
              )
            )
          /* no module beside it, or one that isn't a literal */
          | Some(_)
          | None => []
          }
        );
      let out =
        switch (pl.inside) {
        | None => []
        | Some(m) =>
          let outer = List.find_exn(ps, ~f=pl => pl.item.uid == m);
          List.map([0, 1], ~f=after =>
            edit(
              "move out of a module, " ++ sort,
              [i.uid],
              lazy(
                p
                |> at_level(pl.inside, without(i.uid))
                |> at_level(outer.inside, xs =>
                     insert_at(outer.index + after, i, xs)
                   )
              ),
            )
          );
        };
      swap("move up", pl.index - 1)
      @ swap("move down", pl.index)
      @ into
      @ out;
    };
    let unfinished =
      sort == "use"
        ? []
        : List.map(
            [
              ("no `in` or `;`", No_end),
              ("no `=`", No_eq),
              ("no definition", No_def),
            ],
            ~f=((what, gap)) =>
            edit(
              "unfinished " ++ sort ++ ", " ++ what,
              [i.uid],
              lazy(
                on_item(
                  i.uid,
                  i =>
                    {
                      ...i,
                      gap: i.gap == gap ? Whole : gap,
                    },
                  p,
                )
              ),
            )
          );
    [delete, again, ...of_node] @ moves @ unfinished;
  };
  inserts @ List.concat_map(~f=of_item, ps);
};

/* an item's uid and its members' */
let rec uids = (i: item): list(int) => [
  i.uid,
  ...switch (i.node) {
     | Module(_, _, Body(ms))
     | Let(_, _, Body(ms)) => List.concat_map(~f=uids, ms)
     | Module(_)
     | Let(_)
     | Type(_)
     | Use(_) => []
     },
];

/* whether each item of [p] names something of the one before it. Items that
   don't are as well tried in a smaller program */
let chained = (p: t): bool => {
  let g = graph(p);
  let equal = Int.equal;
  let names = (i, j) =>
    List.exists(uids(i), ~f=uid =>
      List.exists(
        Option.value(~default=[], List.Assoc.find(g.uses, uid, ~equal)),
        ~f=((_, used)) =>
        List.mem(uids(j), used, ~equal)
      )
    );
  switch (p.items) {
  | [] => true
  | [first, ...rest] =>
    snd(
      List.fold_left(rest, ~init=(first, true), ~f=((before, ok), i) =>
        (i, ok && names(i, before))
      ),
    )
  };
};

/* the edits of [p]'s first item, or of what is in it */
let first_edits = (p: t): list(edit) =>
  switch (p.items) {
  | [] => []
  | [first, ..._] =>
    List.filter(edits(p), ~f=e =>
      List.exists(e.targets, ~f=uid =>
        List.mem(uids(first), uid, ~equal=Int.equal)
      )
    )
  };

/* the table's cells [e] fills on a program of graph [g]: how a use
   reaches what it changes, before or after */
let cells = (g: graph, e: edit): list((string, hop)) => {
  let g' = graph(Lazy.force(e.after));
  List.concat_map(e.targets, ~f=uid => reaches(g, uid) @ reaches(g', uid))
  |> List.dedup_and_sort(~compare=Poly.compare)
  |> List.map(~f=h => (e.kind, h));
};

/* ---- every small program ---- */

/* the items worth trying below [scope]: a name first unbound is the first
   of its pool, for the others only rename it */
let choices = (scope: scope): list(node) => {
  let pool = (names, taken) => {
    let taken = n => List.exists(taken, ~f=((m, _)) => String.equal(n, m));
    switch (List.findi(names, ~f=(_, n) => !taken(n))) {
    | Some((k, _)) => List.take(names, k + 1)
    | None => names
    };
  };
  let refs = types_in(scope);
  let plain = List.filter(~f=t => !is_signature(scope, t), refs);
  let sigs = List.filter(~f=is_signature(scope), refs);
  let vals = vals_in(scope);
  let tys = [Base("Int"), ...plain];
  let ns = pool(type_names, scope.s_types);
  let types = List.concat_map(ns, ~f=n => List.map(tys, ~f=t => Type(n, t)));
  /* `x + 1` goes wrong when x's type does, which `x` doesn't show */
  let used = (v: ex) =>
    switch (v) {
    | Var(x) when List.mem(val_names, x, ~equal=String.equal) =>
      Plus(v, Lit("1"))
    | Var(_)
    | Get(_)
    | Lit(_)
    | Plus(_)
    | Body(_)
    | Fun(_)
    | Call(_)
    | Two
    | Case(_)
    | Proof_object(_)
    | Truth
    | Quote(_)
    | Tupled(_)
    | Arm(_) => v
    };
  let lets =
    List.concat_map(pool(val_names, scope.s_vals), ~f=x =>
      [Let(x, None, Lit("1"))]
      @ List.map(plain, ~f=t => Let(x, Some(t), Lit("1")))
      @ List.map(vals, ~f=v => Let(x, None, used(v)))
      @ List.concat_map(List.take(plain, 1), ~f=t =>
          List.map(List.take(vals, 1), ~f=v => Let(x, Some(t), v))
        )
    );
  let member = (uid, node) => {
    uid,
    gap: Whole,
    node,
  };
  /* uids are given when the program is built */
  let bodies =
    List.concat_map(tys, ~f=t =>
      [
        [Type("T", t)],
        [Type("T", t), Let("x", Some(Name("T")), Lit("1"))],
        [Module("N", None, Body([member(0, Type("T", t))]))],
      ]
    )
    @ List.map(plain, ~f=t => [Let("x", Some(t), Lit("1"))])
    @ [
      [
        Module("N", None, Body([member(0, Type("T", Base("Int")))])),
        Let("x", Some(Path(["N"], "T")), Lit("1")),
      ],
      [
        Module(
          "N",
          None,
          Body([
            member(
              0,
              Module(
                "M",
                None,
                Body([member(0, Type("T", Base("Int")))]),
              ),
            ),
          ]),
        ),
      ],
    ];
  let modules =
    List.concat_map(pool(module_names, scope.s_vals), ~f=m =>
      List.concat_map(
        bodies,
        ~f=ms => {
          let ms = List.map(~f=member(0), ms);
          [
            Module(m, None, Body(ms)),
            Module(m, Some(signature_of(ms)), Body(ms)),
            Module(m, Some(hiding(signature_of(ms))), Body(ms)),
          ]
          @ List.map(sigs, ~f=s => Module(m, Some(s), Body(ms)));
        },
      )
    );
  /* sealed by the same type written otherwise. The member's name is not the
     alias's: an item that has a changed name is checked again for that */
  let sealed =
    List.map(
      plain,
      ~f=t => {
        let n = t == Name("T") ? "U" : "T";
        Module(
          "M",
          Some(Sg([SType(n, t)])),
          Body([member(0, Type(n, Base("Int")))]),
        );
      },
    );
  let mods = List.map(~f=fst, scope.s_shapes);
  let once = List.dedup_and_sort(~compare=String.compare);
  let aliases =
    List.concat_map(once(mods), ~f=m =>
      List.filter_map(module_names, ~f=n =>
        String.equal(n, m) ? None : Some(Module(n, None, Var(m)))
      )
      @ [Let("n", None, Var(m))]
      @ List.concat_map(holders, ~f=how =>
          [Let("n", None, Tupled(m, how)), Let("y", None, Arm(m, how))]
        )
    );
  let signatures =
    [Type("S", Sg([SHide("T"), SLet("x", Name("T"))]))]
    @ List.map(tys, ~f=t =>
        Type("S", Sg([SType("T", t), SLet("x", Name("T"))]))
      );
  let functions =
    List.map(sigs, ~f=s => Let("f", None, Fun("m", s, Get(["m"], "x"))))
    @ (
      List.exists(scope.s_vals, ~f=((x, _)) => String.equal(x, "f"))
        ? List.map(once(mods), ~f=m => Let("y", None, Call("f", Var(m))))
        : []
    );
  let uses = List.map(plain, ~f=t => Use(t));
  types @ lets @ modules @ sealed @ aliases @ signatures @ functions @ uses;
};

/* what only random programs have too: types a value's own completes, values
   named where the statics doesn't say so, and bigger modules */
let more_choices = (scope: scope): list(node) => {
  let refs = List.filter(~f=t => !is_signature(scope, t), types_in(scope));
  let tys = List.take(refs, 3) @ [Base("Int")];
  let values =
    List.filter_map(
      ~f=
        fun
        | Var(x) when !String.equal(x, quoted) => Some(x)
        /* not a name */
        | _ => None,
      vals_in(scope),
    );
  let member = node => {
    uid: 0,
    gap: Whole,
    node,
  };
  List.concat_map(tys, ~f=t =>
    [
      Type("T", Lab("a", t)),
      Type("U", Part(t)),
      Module(
        "M",
        None,
        Body(
          List.map(
            ~f=member,
            [
              Type("T", t),
              Module(
                "N",
                Some(Sg([SType("T", Name("T")), SLet("x", Name("T"))])),
                Body(
                  List.map(
                    ~f=member,
                    [Type("T", t), Let("x", None, Lit("1"))],
                  ),
                ),
              ),
              Let("y", Some(Path(["N"], "T")), Lit("1")),
            ],
          ),
        ),
      ),
      Module(
        "N",
        Some(Sg([SLet("x", t)])),
        Body([member(Let("x", None, Two))]),
      ),
      /* sealed by the same type written otherwise */
      Module(
        "M",
        Some(Sg([SType("T", t)])),
        Body([member(Type("T", Base("Int")))]),
      ),
    ]
  )
  @ List.concat_map(tys, ~f=t =>
      List.map(List.take(scope.s_shapes, 2), ~f=((m, _)) =>
        Let("y", Some(t), Arm(m, Pair))
      )
    )
  /* a value of one module at the type of another, which only hiding tells
     apart, and a module made by a function */
  @ List.concat_map(tys, ~f=t =>
      List.filter_map(vals_in(scope), ~f=v =>
        switch (v) {
        | Get(_) => Some(Let("y", Some(t), v))
        /* only a member has a hidden type */
        | _ => None
        }
      )
    )
  @ [
    Let(
      "f",
      None,
      Fun(
        "m",
        Sg([SHide("T"), SLet("x", Name("T"))]),
        Body(
          List.map(
            ~f=member,
            [
              Type("T", Path(["m"], "T")),
              Let("x", None, Get(["m"], "x")),
            ],
          ),
        ),
      ),
    ),
    Module("N", None, Call("f", Var("M"))),
    Module(
      "N",
      Some(Sg([SHide("T"), SLet("x", Name("T"))])),
      Call("f", Var("M")),
    ),
  ]
  /* a type and a module of one name; constructors, whose uses don't name
     their type */
  @ [
    Type("M", Base("Int")),
    Type("T", Ctors(["A", "B"])),
    Let("x", None, Lit("A")),
    Let("x", Some(Name("T")), Lit("A")),
    /* whether or not there is one: an edit may bring it */
    Type("U", Name("T")),
    Let("y", Some(Path(["M"], "T")), Lit("1")),
    Let("y", Some(Path(["M", "N"], "T")), Lit("1")),
  ]
  @ List.concat_map(values, ~f=x =>
      [
        Let("y", None, Case(x)),
        Type("U", Proof(x)),
        Let("f", Some(Proof(x)), Proof_object(x)),
        Let("y", None, Proof_object(x)),
        Let("y", None, Var(x)),
      ]
    )
  @ [
    Let(quoted, None, Truth),
    Let(quoted, None, Lit("1")),
    ...Option.is_some(find(scope.s_vals, quoted))
         ? [Let("y", None, Quote(quoted)), Let("x", None, Quote(quoted))]
         : [],
  ];
};

/* [nodes] as a program, each item under a uid of its own */
let build = (~root: Sort.t, nodes: list(node)): t => {
  let n = ref(0);
  let rec item = node => {
    incr(n);
    let uid = n^;
    let ex = e =>
      switch (e) {
      | Body(ms) => Body(List.map(~f=i => item(i.node), ms))
      | Lit(_)
      | Var(_)
      | Get(_)
      | Plus(_)
      | Fun(_)
      | Call(_)
      | Case(_)
      | Two
      | Truth
      | Proof_object(_)
      | Quote(_)
      | Tupled(_)
      | Arm(_) => e
      };
    {
      uid,
      gap: Whole,
      node:
        switch (node) {
        | Let(x, t, e) => Let(x, t, ex(e))
        | Module(m, t, e) => Module(m, t, ex(e))
        | Type(_)
        | Use(_) => node
        },
    };
  };
  let items = List.map(~f=item, nodes);
  /* the last value, so that what the items bind is read at the end too */
  let tail =
    List.fold_left(
      ~f=
        (tail, node) =>
          switch (node) {
          | Let(
              x,
              _,
              Lit(_) | Var(_) | Get(_) | Plus(_) | Call(_) | Two | Case(_) |
              Quote(_) |
              Tupled(_) |
              Arm(_) |
              Proof_object(_),
            ) =>
            Plus(Var(x), Lit("1"))
          | Use(_) => Plus(Lit("1"), Lit("2"))
          | Let(_)
          | Type(_)
          | Module(_) => tail
          },
      ~init=Lit("0"),
      nodes,
    );
  {
    root,
    items,
    tail,
  };
};

let final_scope = (p: t): scope =>
  Option.value(
    ~default=empty_scope,
    List.Assoc.find(graph(p).scopes, tail_uid, ~equal=Int.equal),
  );

/* a program of an item for each of [picks] */
let random = (~root: Sort.t, picks: list(int)): t =>
  build(
    ~root,
    List.rev(
      List.fold_left(
        ~f=
          (nodes, n) => {
            let scope = final_scope(build(~root, List.rev(nodes)));
            let from = n mod 3 == 0 ? more_choices(scope) : choices(scope);
            [List.nth_exn(from, n / 3 mod List.length(from)), ...nodes];
          },
        ~init=[],
        picks,
      ),
    ),
  );

/* [f] on every program of [size] items, in a fixed order */
let rec iter_programs =
        (~root: Sort.t, ~size: int, ~nodes=[], f: t => unit): unit => {
  let p = build(~root, List.rev(nodes));
  if (size == 0) {
    f(p);
  } else {
    List.iter(choices(final_scope(p)), ~f=node =>
      iter_programs(~root, ~size=size - 1, ~nodes=[node, ...nodes], f)
    );
  };
};
