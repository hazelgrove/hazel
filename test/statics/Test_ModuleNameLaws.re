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

/* A leaf may itself contain a path. With Both the receiver of the
   last dot is a tuple inside a recursive signature at an argument. */
let leaf = d => {
  let t = ground(d);
  switch (d.head) {
  | Simple => ("type T = " ++ t, "T")
  | Apply => ("type T(a) = a", "T(" ++ t ++ ")")
  | Field => ("type T = (key=" ++ t ++ ",extra=Bool)", "T.key")
  | Family => ("type T(a) = {type V=a; let tail:[T(a)]}", "T(" ++ t ++ ").V")
  | Both => (
      "type T(a) = {type V=(key=a,extra=Bool); let tail:[T(a)]}",
      "T(" ++ t ++ ").V.key",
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
  fmt("module A=%s in %s", literal(d), by(d, path(d, "A"), b => b ++ ".x"));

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
  if (!Show.reads_as_shown(ctx, actual, text)) {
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
        : "(k=" ++ opposite(d) ++ ").k";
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

let law = (name, holds) => {
  let nested = QuickAndSlow.aim("nested");
  let recursive = QuickAndSlow.aim("recursive");
  let applied = QuickAndSlow.aim("type arguments");
  let tuple = QuickAndSlow.aim("tuple projections");
  QuickAndSlow.law(
    ~quick=4,
    ~count=120,
    ~parts=3,
    ~aims=[nested, recursive, applied, tuple],
    name,
    QCheck.make(~print, ~shrink, gen),
    d => {
      if (!List.is_empty(d.inside)) {
        QuickAndSlow.reach(nested);
      };
      switch (d.head) {
      | Simple => ()
      | Apply => QuickAndSlow.reach(applied)
      | Field => QuickAndSlow.reach(tuple)
      | Family =>
        QuickAndSlow.reach(recursive);
        QuickAndSlow.reach(applied);
      | Both =>
        QuickAndSlow.reach(recursive);
        QuickAndSlow.reach(applied);
        QuickAndSlow.reach(tuple);
      };
      holds(d);
      true;
    },
  );
};

let tests = (
  "Module name laws",
  List.concat([
    law("a printed path reads as its type", printed),
    law("leaving a scope preserves the selected type", escape),
    law("renaming a binder can introduce shadowing", rename),
    law("second names are interchangeable", aliases),
    law("branch and entry order preserve the name of each field", order),
    law("all signature positions publish the same view", sealed),
  ]),
);
