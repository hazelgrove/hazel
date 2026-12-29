/* A reference model for a transparent path. Generate a type and a witness of
   it together, then put the witness and the name through different scopes.
   The oracle at the end is still the ground type chosen at the start. */
open Language;
module Show = Test_Statics_Naming;
module Eval = Test_Evaluator_Prelude;
module Gen = QCheck.Gen;
let fmt = Printf.sprintf;

type head =
  | Simple
  | Apply
  | Field
  | Family
  | Both;
type alias =
  | Direct
  | Parens
  | Block
  | Pair
  | Lift
  | Match;
type draw = {
  int_: bool,
  head,
  inside: list(string),
  alias,
  shadow: bool,
  other_first: bool,
};

let gen = {
  open Gen;
  let* int_ = bool;
  let* head = oneof_list([Simple, Simple, Apply, Field, Family, Both]);
  let* inside = list_size(int_range(0, 2), oneof_list(["P", "M", "I"]));
  let* alias = oneof_list([Direct, Parens, Block, Pair, Lift, Match]);
  let* shadow = bool;
  let+ other_first = bool;
  {
    int_,
    head,
    inside,
    alias,
    shadow,
    other_first,
  };
};

/* Only shrink choices in the derivation. Removing text can leave a path
   dangling or turn a second name into an unrelated module. */
let shrink = (d, yield) => {
  switch (d.inside) {
  | [] => ()
  | [_, ...rest] =>
    yield({
      ...d,
      inside: rest,
    })
  };
  if (Poly.(d.head != Simple)) {
    yield({
      ...d,
      head: Simple,
    });
  };
  if (Poly.(d.alias != Direct)) {
    yield({
      ...d,
      alias: Direct,
    });
  };
  if (d.shadow) {
    yield({
      ...d,
      shadow: false,
    });
  };
  if (d.other_first) {
    yield({
      ...d,
      other_first: false,
    });
  };
  if (!d.int_) {
    yield({
      ...d,
      int_: true,
    });
  };
};

let ground = d => d.int_ ? "Int" : "Bool";
let opposite = d => d.int_ ? "Bool" : "Int";
let witness = d => d.int_ ? "1" : "true";

/* The sign for a projection from a tuple type changes to ".." when
   the readers and printer switch. Value tuple projection always uses ".". */
let tuple_dot = ".";
let leaf = d => {
  let t = ground(d);
  let applied = "T(" ++ t ++ ")";
  let field = tuple_dot ++ "key";
  switch (d.head) {
  | Simple => ("type T = " ++ t, "T")
  | Apply => ("type T(a) = a", applied)
  | Field => ("type T = (key=" ++ t ++ ",extra=Bool)", "T" ++ field)
  | Family => ("type T(a) = (key=a,tail=[T(a)])", applied ++ field)
  | Both => (
      "type T(a) = (slot=(key=a,extra=Bool),tail=[T(a)])",
      applied ++ tuple_dot ++ "slot" ++ field,
    )
  };
};

let path = (d, root) => String.concat(~sep=".", [root, ...d.inside]);

let wrap = (d, ~declared, body) =>
  List.fold_right(d.inside, ~init=body, ~f=(name, inner) =>
    fmt("{module %s %s %s }", name, declared ? ":" : "=", inner)
  );

let signature = d => {
  let (def, use) = leaf(d);
  wrap(d, ~declared=true, fmt("{%s; let x:%s}", def, use));
};

let literal = (~wide=false, d) => {
  let (def, use) = leaf(d);
  let hidden = wide ? "type H=Bool; let h:H=true; " : "";
  let body = fmt("{%s%s; let x:%s=%s}", hidden, def, use, witness(d));
  wrap(d, ~declared=false, body);
};

let by = (d, original, body) =>
  switch (d.alias) {
  | Direct => fmt("module B=%s in %s", original, body("B"))
  | Parens => fmt("let b=((%s)) in %s", original, body("b"))
  | Block => fmt("module B=(let c=%s in c) in %s", original, body("B"))
  | Pair => fmt("let (b,_)=(%s,1) in %s", original, body("b"))
  | Lift => fmt("let (k=b)=%s in %s", original, body("b"))
  | Match => fmt("case %s | b => %s end", original, body("b"))
  };

let print = d =>
  fmt(
    "drawn path %s.%s with witness %s",
    path(d, "A"),
    snd(leaf(d)),
    witness(d),
  );

/* Query statics once per program. Never use agreement between two
   ill-typed programs as a positive result. */
type checked = {
  source: string,
  infos: Statics.Map.t,
  exp: Exp.t,
  elab: Exp.t,
  errors: list(string),
};

let check = source => {
  let exp =
    try(Test_ModuleDesign.read(source)) {
    | Failure(msg) => QCheck.Test.fail_report(source ++ "\n" ++ msg)
    };
  let (infos, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
  {
    source,
    exp,
    infos,
    elab,
    errors: Haz3lcore.ErrorPrint.all(infos),
  };
};

let fail = (source, why) => QCheck.Test.fail_report(source ++ "\n" ++ why);
let clean = source => {
  let c = check(source);
  if (!List.is_empty(c.errors)) {
    fail(source, String.concat(~sep="\n", c.errors));
  };
  c;
};

let expect = (source, what, want, got) =>
  if (!String.equal(want, got)) {
    fail(source, fmt("%s\nexpected %s\nfound %s", what, want, got));
  };

let value = c =>
  Eval.evaluate(c.elab)
  |> Eval.printed_with_ascriptions
  |> Test_ModuleDesign.on_one_line;

/* [it] is used once in the client. Its type must mean the original type
   here, even after crossing a binder or a cast. */
let at_it = c =>
  Id.Map.to_alist(c.infos)
  |> List.find_map(~f=((_, info: Info.t)) =>
       switch (info) {
       | InfoExp({ user_term: { term: Var("it"), _ }, elab_syn_ty, ctx, _ }) =>
         Some((ctx, elab_syn_ty))
       | _ => None
       }
     )
  |> Option.value_exn(~message=c.source);

let inspect = (ctx, ty) =>
  Haz3lcore.TypToSegment.typ_to_segment_shown(
    ~settings=
      Haz3lcore.ExpToSegment.Settings.of_core(~inline=true, CoreSettings.on),
    ~show=Naming.show(~ctx, [ty]),
    ty,
  )
  |> fst
  |> Haz3lcore.Printer.of_segment(~holes="?")
  |> Test_ModuleDesign.on_one_line;

let reads = (source, ctx, actual, text) =>
  if (!List.is_empty(Show.tagged(text))
      || !Show.reads_as_shown(ctx, actual, text)) {
    fail(
      source,
      fmt("shown as %s, type %s", text, Typ.pretty_print(actual)),
    );
  };

let observe = (d, source) => {
  let c = clean(source);
  let (ctx, ty) = at_it(c);
  if (!Typ.equal_up_to_aliases(ctx, ty, Show.read(ctx, ground(d)))) {
    fail(
      source,
      fmt("wanted %s, got %s", ground(d), Typ.pretty_print(ty)),
    );
  };
  List.iter(Typ.free_vars(ty), ~f=name =>
    if (Option.is_none(Ctx.lookup_var_named(ctx, name))
        && Option.is_none(Ctx.lookup_tvar(ctx, name))) {
      fail(
        source,
        "unbound path root "
        ++ TyVar.written(name)
        ++ " in "
        ++ Typ.pretty_print(ty),
      );
    }
  );
  let shown = inspect(ctx, ty);
  reads(source, ctx, ty, shown);
  expect(source, "evaluated", witness(d), value(c));
  shown;
};

/* Make the same observation at a losing use. Both types printed by the
   checker must be readable in the context of the actual mark. */
let mismatch = (d, source) => {
  let c = check(source);
  let marks =
    Id.Map.to_alist(c.infos)
    |> List.concat_map(~f=((_, info)) =>
         List.map(Info.marks_of(info), ~f=m => (info, m))
       );
  switch (marks) {
  | [(info, Mark.ExpectationMismatch({ syn, _ }) as mark)] =>
    let ctx = Info.ctx_of(info);
    let text =
      Haz3lcore.ErrorPrint.string_of_marks(info, [mark]) |> Show.one_line;
    if (!Typ.equal_up_to_aliases(ctx, syn, Show.read(ctx, ground(d)))) {
      fail(source, text);
    };
    switch (Show.types_said(mark, text)) {
    | Some((_, types)) =>
      List.iter(types, ~f=((said, ty)) => reads(source, ctx, ty, said))
    | None => fail(source, text)
    };
  | _ =>
    fail(
      source,
      "expected one mismatch\n" ++ String.concat(~sep="\n", c.errors),
    )
  };
};

let client = (prefix, rhs, body) =>
  prefix ++ "let it=(" ++ rhs ++ ") in " ++ body;

let use = (d, prefix, rhs) => {
  let result = observe(d, client(prefix, rhs, "it"));
  mismatch(d, client(prefix, rhs, "(it:" ++ opposite(d) ++ ")"));
  result;
};

/* A. The two M labels are in different namespaces. Even a free-looking
   name inside the signature must still be bound when the value is read. */
let printed = d => {
  let first = d.shadow ? "type M=" ++ opposite(d) ++ "; " : "";
  let selection = path(d, "M") ++ "." ++ snd(leaf(d));
  let domain =
    fmt("{%smodule M:%s; let y:%s}", first, signature(d), selection);
  let source = fmt("fun (q:%s) -> q.y", domain);
  let closure = clean(source);
  let printed = value(closure);
  let again = check(printed);
  if (!List.is_empty(again.errors)) {
    fail(
      source,
      "printed as "
      ++ printed
      ++ "\n"
      ++ String.concat(~sep="\n", again.errors),
    );
  };
  let ty = c => Eval.elaborated_type(c.infos, c.exp);
  if (!
        Typ.equal_up_to_aliases(
          Builtins.ctx_init(Some(Int)),
          ty(closure),
          ty(again),
        )) {
    fail(source, "printed with another type\n" ++ printed);
  };
  let arg = fmt("{%smodule M=%s;let y=%s}", first, literal(d), witness(d));
  let apply = f => fmt("(%s)(%s)", f, arg);
  ignore(use(d, "", apply(printed)));
};

/* B. Only the outer alias may survive the block. A second module with a
   contrary meaning for T must not change the type of the saved value. */
let escape = d => {
  let prefix = d.shadow ? fmt("module A={type T=%s} in ", opposite(d)) : "";
  let rhs =
    fmt(
      "module A=%s in %s",
      literal(d),
      by(d, path(d, "A"), b => b ++ ".x"),
    );
  ignore(use(d, prefix, rhs));
};

/* C. Consistently rename a binder over a shadowed name, never over a
   live use of the old binding. Replacing Bool by a reducible Bool does
   not give the later type any members. */
let rename = d => {
  let run = name => {
    let other =
      d.other_first
        ? "(abs a -> a)(" ++ opposite(d) ++ ")"
        : signature({
            ...d,
            int_: !d.int_,
          });
    let prefix =
      fmt("module A=%s in type %s=%s in ", literal(d), name, other);
    let rhs =
      fmt("(%s.x:%s.%s)", path(d, "A"), path(d, "A"), snd(leaf(d)));
    ignore(use(d, prefix, rhs));
  };
  run("C");
  run("A");
};

/* D. The value and type paths can use different names. Once the second
   name leaves scope both results should use the same surviving name. */
let aliases = d => {
  let a = path(d, "A");
  let prefix = fmt("module A=%s in ", literal(d));
  let one = (v, t) => fmt("(%s.x:%s.%s)", v, t, snd(leaf(d)));
  let same = observe(d, client(prefix, one(a, a), "it"));
  let mixed = by(d, a, b => d.other_first ? one(b, a) : one(a, b));
  let program = client(prefix, mixed, "it");
  expect(program, "after the alias leaves", same, observe(d, program));
};

/* E. Compare one field at a time. All the leaves have the same type,
   so a positional zip instead of a join by label passes type equality. */
let order = d => {
  let prefix =
    fmt("module A=%s in module B=%s in ", literal(d), literal(d));
  let arm = (reverse, swap) => {
    let x = "let x=" ++ path(d, swap ? "B" : "A") ++ ".x";
    let y = "let y=" ++ path(d, swap ? "A" : "B") ++ ".x";
    reverse ? fmt("{%s;%s}", y, x) : fmt("{%s;%s}", x, y);
  };
  let left = arm(false, false);
  let one = (reverse, flip) => {
    let right = arm(reverse, d.other_first);
    let join =
      flip
        ? fmt("if false then %s else %s", right, left)
        : fmt("if true then %s else %s", left, right);
    let whole = prefix ++ "let m=" ++ join ++ " in ";
    let source = client(whole, d.shadow ? "m.y" : "m.x", "it");
    (source, observe(d, source));
  };
  let (original, name) = one(false, false);
  List.iter(
    [(true, false), (true, true)],
    ~f=((reverse, flip)) => {
      let (other, got) = one(reverse, flip);
      expect(original ++ "\n" ++ other, "name of the same field", name, got);
    },
  );
};

/* F. Check the entire type of the name at the client, including the
   absence of every helper. Then force a projection in the evaluator. */
let sealed = d => {
  let body = literal(~wide=true, d);
  let s = signature(d);
  let view = d.other_first ? "S" : s;
  let before = d.other_first ? "type S=" ++ s ++ " in " : "";
  let see = program => {
    let c = clean(before ++ program);
    let (ctx, ty) = at_it(c);
    if (!Typ.equal_up_to_aliases(ctx, ty, Show.read(ctx, s))) {
      fail(c.source, "signature at it is " ++ inspect(ctx, ty));
    };
    reads(c.source, ctx, ty, inspect(ctx, ty));
    expect(c.source, "selected", witness(d), value(c));
  };
  let x = path(d, "it") ++ ".x";
  see(fmt("let it:%s=%s in %s", view, body, x));
  see(fmt("let m=%s in let it=(m:%s) in %s", body, view, x));
  see(fmt("(fun (it:%s) -> %s)(%s)", view, x, body));
};

/* A binding can bring its own sibling environment. Close the same
   parameter once in a tuple, once on leaving a fixpoint, or once in
   the result of an exported pattern. Refer to it by a path in all three. */
let siblings = d => {
  let m = path(d, "m");
  let t = m ++ "." ++ snd(leaf(d));
  let binding = fmt("(m:%s, v:%s)", signature(d), t);
  let rhs = fmt("(%s,%s)", literal(d), witness(d));
  let before = d.shadow ? fmt("let m={type T=%s} in ", opposite(d)) : "";
  let source =
    switch (d.alias) {
    | Direct
    | Parens => fmt("let (_,z)=fix %s -> %s in z", binding, rhs)
    | Block => fmt("let %s=%s in v", binding, rhs)
    | Match => fmt("case %s | %s => v end", rhs, binding)
    | Pair
    | Lift =>
      let extra =
        d.other_first ? ";let m={type T=" ++ opposite(d) ++ "}" : "";
      fmt("module Q={let %s=%s%s} in Q.v", binding, rhs, extra);
    };
  ignore(use(d, before, source));
};

/* A public projection must open the same sibling as selection from a
   literal. The unknown value may yet be a module. It cannot be replaced
   by an unrelated known definition just because the path gets a prefix. */
let rebase = d => {
  let rival =
    signature({
      ...d,
      int_: !d.int_,
    });
  let via = path(d, "M") ++ "." ++ snd(leaf(d));
  let body =
    fmt("{type M=%s; module M:?=true; let y:%s=%s}", rival, via, witness(d));
  let get = x => fmt("(%s.y:%s)", x, ground(d));
  let local = get(body);
  let named = fmt("module Q=%s in %s", body, by(d, "Q", get));
  expect(local, "opening a sibling", witness(d), value(clean(local)));
  expect(
    named,
    "opening the same sibling through its owner",
    witness(d),
    value(clean(named)),
  );
};

/* A type stored in a result must also close the types in a proposition,
   including annotations in its expression. Check its spelling in situ.
   Simply asking free_vars about the outer type misses term dependencies. */
let quoted = d => {
  let local =
    d.shadow
      ? fmt("let x=%s in ", d.int_ ? "true" : "false")
      : fmt("module A=%s in ", literal(d));
  let proposition =
    d.shadow
      ? "x"
      : fmt(
          "(%s:%s.%s)==%s",
          witness(d),
          path(d, "A"),
          snd(leaf(d)),
          witness(d),
        );
  let rhs = local ++ "{type P=proof_of " ++ proposition ++ " end}";
  let c = clean(client("", rhs, "it"));
  let (ctx, ty) = at_it(c);
  let text = inspect(ctx, ty);
  let again = client("", rhs, "(it:" ++ text ++ ")");
  ignore(clean(again));
};

/* Shadowing changes what can be written, never the binding meant by a
   reference which was already checked. */
let shadowing = d => {
  let run = name => {
    let other = {
      ...d,
      int_: !d.int_,
    };
    let prefix =
      fmt(
        "module A=%s in let saved=%s.x in module %s=%s in ",
        literal(d),
        path(d, "A"),
        name,
        literal(other),
      );
    let rhs =
      by(other, path(other, name), b => fmt("let _=%s.x in saved", b));
    ignore(use(d, prefix, rhs));
  };
  run("C");
  run("A");
};

/* The two namespaces are disjoint. In Shape.Shape the first Shape
   is the module and the second a type member, even inside the definition
   of a third Shape which will itself be used as a type. */
let shape = d => {
  let name = d.other_first ? "Shape" : "T";
  let rename = s => String.substr_replace_all(s, ~pattern="T", ~with_=name);
  /* Bind the whole tuple, not just its scalar field. In the old rule
     only a head with members competed with the module of the same name. */
  let (payload, suffix) =
    switch (d.head) {
    | Simple
    | Apply => (witness(d), "")
    | Field => (fmt("(key=%s,extra=true)", witness(d)), ".key")
    | Family => (fmt("(key=%s,tail=[])", witness(d)), ".key")
    | Both => (
        fmt("(slot=(key=%s,extra=true),tail=[])", witness(d)),
        ".slot.key",
      )
    };
  let member =
    switch (d.head) {
    | Simple
    | Field => name
    | Apply
    | Family
    | Both => name ++ "(" ++ ground(d) ++ ")"
    };
  let body =
    fmt("{%s; let x:%s=%s}", rename(fst(leaf(d))), member, payload);
  let obj = wrap(d, ~declared=false, body);
  let root = path(d, "Shape");
  let selected = root ++ "." ++ member;
  let before =
    fmt("module Shape=%s in let original:%s=%s.x in ", obj, selected, root);
  let after = fmt("type Shape=%s in ", selected);
  let via = by(d, root, b => fmt("(%s.x:Shape)%s", b, suffix));
  let rhs =
    fmt("if true then (original:%s)%s else %s", selected, suffix, via);
  ignore(use(d, before ++ after, rhs));
};

/* A tuple value is a valid receiver, distinct from a tuple type. */
let tuple_receivers = d => {
  let t = fmt("(key=%s,extra=Bool)", ground(d));
  let prefix = fmt("type Shape=%s in ", t);
  let at = sign => fmt("%s(%s:Shape%skey)", prefix, witness(d), sign);
  let read = clean(at(tuple_dot));
  expect(read.source, "tuple projection", witness(d), value(read));
  let ordinary =
    fmt("%slet p:Shape=(key=%s,extra=true) in p.key", prefix, witness(d));
  expect(ordinary, "value projection", witness(d), value(clean(ordinary)));
  if (!String.equal(tuple_dot, ".")) {
    let c = check(at("."));
    if (!
          List.exists(c.errors, ~f=text =>
            String.is_substring(text, ~substring=tuple_dot)
          )) {
      fail(c.source, "the diagnostic should explain the tuple projection");
    };
  };
};

/* Reuse the *same* syntax node under a different value binder. A fresh
   parse in the new context is the control. This exercises the distinct
   cache for expressions embedded in types. */
let history = d => {
  let ctx = Builtins.ctx_init(Some(Int));
  let bind = (ctx, typ) =>
    Typ.bind_var(ctx, ~name="m", ~typ, ~id=Id.mk(), ());
  let (before, _) = bind(ctx, Show.read(ctx, signature(d)));
  let after_ty =
    d.shadow
      ? opposite(d)
      : signature({
          ...d,
          int_: !d.int_,
        });
  let (after, _) = bind(before, Show.read(ctx, after_ty));
  let text = fmt("1:%s.%s", path(d, "m"), snd(leaf(d)));
  let proof = () => Typ.fresh(ProofOf(Test_ModuleDesign.read(text)));
  let shared = proof();
  let typ = (ctx, syn) =>
    switch (Typ.resolve_vars(ctx, syn).term) {
    | ProofOf({ term: Asc(_, ty), _ }) => ty
    | _ => fail(text, "expected a type annotation")
    };
  let order =
    d.other_first ? [after, before, after] : [before, after, before];
  List.iter(
    order,
    ~f=ctx => {
      let cached = typ(ctx, shared);
      let fresh = typ(ctx, proof());
      if (!Typ.fast_equal(cached, fresh)) {
        fail(text, "reusing the annotation changed its root");
      };
    },
  );
};

/* Compare the explanation as well as the chosen name, with lexical
   ordering deliberately at odds with interning order. */
let disagreement = d => {
  let suffix = String.concat(d.inside) ++ (d.int_ ? "1" : "2");
  let p = "P" ++ suffix;
  let q = "Q" ++ suffix;
  ignore(TypHash.of_string(q));
  let def = name =>
    String.substr_replace_all(fst(leaf(d)), ~pattern="T", ~with_=name);
  let ty = name =>
    String.substr_replace_all(snd(leaf(d)), ~pattern="T", ~with_=name);
  let member = (label, name) =>
    fmt("%s; let %s:%s=%s", def(name), label, ty(name), witness(d));
  let a = member("a", p);
  let b = member("b", q);
  let obj = d.other_first ? fmt("{%s;%s}", b, a) : fmt("{%s;%s}", a, b);
  let names = (left, right) => {
    let source =
      client(
        "module A=" ++ obj ++ " in ",
        fmt("if true then A.%s else A.%s", left, right),
        "it",
      );
    let (ctx, ty) = at_it(clean(source));
    (source, inspect(ctx, ty), Show.note(ctx, ty));
  };
  let (source, t, n) = names("a", "b");
  let (other, u, m) = names("b", "a");
  expect(source ++ "\n" ++ other, "chosen type", t, u);
  expect(source ++ "\n" ++ other, "disagreeing names", n, m);
  switch (d.head) {
  | Simple => expect(source, "full paths", fmt("A.%s and A.%s", p, q), n)
  | _ => ()
  };
};

/* An inner signature controls what the rest of the module can use.
   The surrounding signature alone controls what a client gets. */
let wider = d => {
  let s = signature(d);
  let all =
    wrap(
      d,
      ~declared=true,
      fmt(
        "{type H=Bool; let h:H; %s; let x:%s}",
        fst(leaf(d)),
        snd(leaf(d)),
      ),
    );
  let full = literal(~wide=true, d);
  let local = path(d, "i") ++ ".h";
  let rhs =
    switch (d.alias) {
    | Pair
    | Lift => fmt("let (i:%s,n)=(%s,1)", all, full)
    | Block
    | Parens => fmt("module i=(%s:%s)", full, all)
    | Direct
    | Match => fmt("module i:%s=%s", all, full)
    };
  let body = fmt("{%s; let y=%s}", rhs, local);
  let view = fmt("{module i:%s; let y:Bool}", s);
  let client = use =>
    d.other_first
      ? fmt("(fun (it:%s) -> %s)(%s)", view, use, body)
      : fmt("module it:%s=%s in %s", view, body, use);
  let c = clean(client("it.y"));
  expect(c.source, "the local helper", "true", value(c));
  let (ctx, ty) = at_it(c);
  if (!Typ.equal_up_to_aliases(ctx, ty, Show.read(ctx, view))) {
    fail(c.source, "the exported signature is " ++ inspect(ctx, ty));
  };
  let inner = path(d, "it.i");
  let outward = client(inner ++ ".h");
  if (List.is_empty(check(outward).errors)) {
    fail(outward, "extra member visible");
  };
  let project = client(fmt("((%s:?):{let h:Bool}).h", inner));
  if (String.equal(value(clean(project)), "true")) {
    fail(project, "the dropped helper survived the cast");
  };
};

let law = (~more=[], ~paths=true, ~count=120, ~quick=4, ~parts=3, name, holds) => {
  let dimensions = [
    ("nested", (d: draw) => !List.is_empty(d.inside)),
    (
      "recursive",
      d =>
        switch (d.head) {
        | Family
        | Both => true
        | _ => false
        },
    ),
    (
      "type arguments",
      d =>
        switch (d.head) {
        | Apply
        | Family
        | Both => true
        | _ => false
        },
    ),
    (
      "tuple projections",
      d =>
        switch (d.head) {
        | Field
        | Family
        | Both => true
        | _ => false
        },
    ),
  ];
  let dimensions = (paths ? dimensions : []) @ more;
  let goals =
    List.map(dimensions, ~f=((what, reached)) =>
      (QuickAndSlow.aim(~minimum=count / 16, what), reached)
    );
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~parts,
    ~aims=List.map(goals, ~f=fst),
    name,
    QCheck.make(~print, ~shrink, gen),
    d => {
      List.iter(goals, ~f=((aim, reached)) =>
        if (reached(d)) {
          QuickAndSlow.reach(aim);
        }
      );
      holds(d);
      true;
    },
  );
};

let shadow = ("shadowing", d => d.shadow);
let aliases_used = [
  ("second names", _ => true),
  (
    "tuple bindings",
    d =>
      switch (d.alias) {
      | Pair
      | Lift => true
      | _ => false
      },
  ),
  (
    "block or case",
    d =>
      switch (d.alias) {
      | Match
      | Block => true
      | _ => false
      },
  ),
];

let visible = [
  law(~more=[shadow], "a printed path reads as its type", printed),
  law(
    ~more=[shadow, ...aliases_used],
    "leaving a scope preserves the selected type",
    escape,
  ),
  law(
    ~more=[("shadowing", _ => true)],
    "renaming a binder can introduce shadowing",
    rename,
  ),
  law(~more=aliases_used, "second names are interchangeable", aliases),
  law(
    ~more=[("different names", d => d.other_first)],
    "branch and entry order preserve the name of each field",
    order,
  ),
  law(
    ~more=[("named signatures", d => d.other_first)],
    "all signature positions publish the same view",
    sealed,
  ),
  law(
    ~more=[
      shadow,
      (
        "fixpoints",
        d =>
          switch (d.alias) {
          | Direct
          | Parens => true
          | _ => false
          },
      ),
    ],
    "sibling paths close with their patterns",
    siblings,
  ),
  law(
    ~more=aliases_used,
    "prefixing a path preserves the namespace of the selected sibling",
    rebase,
  ),
  law(
    ~more=[shadow],
    "the types of saved values survive a change of binder",
    shadowing,
  ),
  law(
    ~more=[shadow],
    "reusing a type after shadowing is the same as reading it afresh",
    history,
  ),
  law("disagreeing names are ordered by full path", disagreement),
  law(
    ~more=[
      (
        "pattern",
        d =>
          switch (d.alias) {
          | Pair
          | Lift => true
          | _ => false
          },
      ),
      ("call", d => d.other_first),
    ],
    "the outer seal alone determines the public members",
    wider,
  ),
  law(
    ~more=[("Shape.Shape", d => d.other_first), ...aliases_used],
    "Shape.T and Shape.Shape survive a type called Shape",
    shape,
  ),
  law(
    ~paths=false,
    "value and type projections select the same tuple field",
    tuple_receivers,
  ),
  law(
    ~paths=false,
    ~more=[
      ("term occurrence", d => d.shadow),
      ("type occurrence", d => !d.shadow),
    ],
    "the displayed type of a proposition is closed",
    quoted,
  ),
];

let tests = ("Module name laws", List.concat(visible));
