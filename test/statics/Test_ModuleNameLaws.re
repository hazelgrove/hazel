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
  | Member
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
  let* head =
    oneof_list([Simple, Simple, Apply, Field, Family, Member, Both]);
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

/* Project from a tuple type or a signature with "..". A module
   path in a type and a field selection on a value both use ".". */
let type_dot = "..";
let leaf = d => {
  let t = ground(d);
  let applied = "T(" ++ t ++ ")";
  let field = type_dot ++ "key";
  switch (d.head) {
  | Simple => ("type T = " ++ t, "T")
  | Apply => ("type T(a) = a", applied)
  | Field => ("type T = (key=" ++ t ++ ",extra=Bool)", "T" ++ field)
  | Family => ("type T(a) = (key=a,tail=[T(a)])", applied ++ field)
  | Member => (
      "type T(a) = {type V=a;let tail:[T(a)];let get:V}",
      applied ++ type_dot ++ "V",
    )
  | Both => (
      "type T(a) = (slot=(key=a,extra=Bool),tail=[T(a)])",
      applied ++ type_dot ++ "slot" ++ field,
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

let check =
    (
      ~ctx=Builtins.ctx_init(Some(Int)),
      ~reader=Test_ModuleDesign.read,
      source,
    ) => {
  let exp =
    try(reader(source)) {
    | Failure(msg) => QCheck.Test.fail_report(source ++ "\n" ++ msg)
    };
  let (infos, elab) = Statics.mk(CoreSettings.on, ctx, exp);
  {
    source,
    exp,
    infos,
    elab,
    errors: Haz3lcore.ErrorPrint.all(infos),
  };
};

let fail = (source, why) => QCheck.Test.fail_report(source ++ "\n" ++ why);
let clean = (~reader=?, source) => {
  let c = check(~reader?, source);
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

let inspect = (ctx, ty) => {
  let settings =
    Haz3lcore.ExpToSegment.Settings.of_core(~inline=true, CoreSettings.on);
  Haz3lcore.TypToSegment.typ_to_segment_shown(
    ~settings={
      ...settings,
      show_ascriptions: true,
    },
    ~show=Naming.show(~ctx, [ty]),
    ty,
  )
  |> fst
  |> Haz3lcore.Printer.of_segment(~holes="?")
  |> Test_ModuleDesign.on_one_line;
};

let reads = (source, ctx, actual, text) => {
  /* Resolution alone can give a denotation to a path which statics
     rejects for its kind, its root, or a hidden dependency. */
  if (!List.is_empty(Show.tagged(text))) {
    fail(source, "unreadable name in " ++ text);
  };
  let probe = check(~ctx, fmt("(? : %s)", text));
  if (!List.is_empty(probe.errors)) {
    fail(
      source,
      "cannot read " ++ text ++ "\n" ++ String.concat(~sep="\n", probe.errors),
    );
  };
  if (!Show.reads_as_shown(ctx, actual, text)) {
    fail(
      source,
      fmt("shown as %s, type %s", text, Typ.pretty_print(actual)),
    );
  };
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
let read_mismatch = (expected, source) => {
  let c = check(source);
  let marks =
    Id.Map.to_alist(c.infos)
    |> List.concat_map(~f=((_, info)) =>
         List.map(Info.marks_of(info), ~f=m => (info, m))
       );
  switch (marks) {
  | [(info, Mark.ExpectationMismatch({ syn, _ }) as mark)] =>
    let ctx =
      switch (info) {
      | InfoExp(exp) => Info.ctx_of_mark(exp, mark)
      | _ => Info.ctx_of(info)
      };
    let text =
      Haz3lcore.ErrorPrint.string_of_marks(info, [mark]) |> Show.one_line;
    if (!Typ.equal_up_to_aliases(ctx, syn, Show.read(ctx, expected))) {
      fail(source, "expected the type " ++ expected ++ "\n" ++ text);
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

let mismatch = (d, source) => read_mismatch(ground(d), source);

let client = (prefix, rhs, body) =>
  prefix ++ "let it=(" ++ rhs ++ ") in " ++ body;

let use = (d, prefix, rhs) => {
  let result = observe(d, client(prefix, rhs, "it"));
  mismatch(d, client(prefix, rhs, "(it:" ++ opposite(d) ++ ")"));
  result;
};

/* A closed answer must stand alone. Read it without the scope in
   which it was created, keeping every printed annotation. */
let read_result = source => {
  let original = clean(source);
  let printed = value(original);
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
          ty(original),
          ty(again),
        )) {
    fail(source, "printed with another type\n" ++ printed);
  };
  printed;
};

/* A. The two M labels are in different namespaces. Even a free-looking
   name inside the signature must still be bound when the value is read. */
let printed = d => {
  let first = d.shadow ? "type M=" ++ opposite(d) ++ "; " : "";
  let selection = path(d, "M") ++ "." ++ snd(leaf(d));
  let domain =
    fmt("{%smodule M:%s; let y:%s}", first, signature(d), selection);
  let source = fmt("fun (q:%s) -> q.y", domain);
  let printed = read_result(source);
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
  /* A join can leave an argument only in the spelling of an alias.
     Moving the same definition out of a module must preserve it. */
  let (decl, arg, want) =
    d.shadow
      ? (
        "type T(a)=[a]",
        "T(" ++ ground(d) ++ ")",
        "[" ++ ground(d) ++ "]",
      )
      : ("type T=" ++ ground(d), "T", ground(d));
  let see = (local, arg) => {
    let result =
      d.other_first ? "if true then y else 1" : "if false then 1 else y";
    let pre =
      fmt(
        "type Box(a)=Int in let it=%s in let y:Box(%s)=1 in %s in ",
        local,
        arg,
        result,
      );
    let source = pre ++ "it";
    let (ctx, ty) = at_it(clean(source));
    let text = inspect(ctx, ty);
    reads(source, ctx, ty, text);
    let shown = "Box(" ++ want ++ ")";
    expect(source, "argument of the surviving alias", shown, text);
    let at = pre ++ "(it:String)";
    let errors = String.concat(~sep="\n", check(at).errors);
    if (!String.is_substring(errors, ~substring=shown)) {
      fail(at, errors);
    };
  };
  see(decl, arg);
  see("module M={" ++ decl ++ "}", "M." ++ arg);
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
    let shown = use(d, prefix, rhs);
    (client(prefix, rhs, "it"), shown);
  };
  let (_, reference) = run("C");
  let (source, shown) = run("A");
  expect(source, "the same readable module path", reference, shown);
};

/* D. The value and type paths can use different names. Once the second
   name leaves scope both results should use the same surviving name. */
let aliases = d => {
  /* A spelling like Int can name a module at a dot. The negative
     client below still reads the very same spelling as a base type. */
  let root = d.shadow ? opposite(d) : "A";
  let a = path(d, root);
  let prefix = fmt("module %s=%s in ", root, literal(d));
  let one = (v, t) => fmt("(%s.x:%s.%s)", v, t, snd(leaf(d)));
  let original = client(prefix, one(a, a), "it");
  let same = observe(d, original);
  if (Poly.(d.head == Simple)) {
    expect(original, "the unshadowed member", a ++ ".T", same);
  };
  let mixed = b => d.other_first ? one(b, a) : one(a, b);
  let inner = body => prefix ++ by(d, a, b => client("", mixed(b), body));
  ignore(observe(d, inner("it")));
  mismatch(d, inner("(it:" ++ opposite(d) ++ ")"));
  let rhs = by(d, a, mixed);
  expect(
    client(prefix, rhs, "it"),
    "after the alias leaves",
    same,
    use(d, prefix, rhs),
  );
};

/* A transparent chain U=T and V=U still has T as a common name.
   V can also denote a particular application or one of its fields.
   Use the name of the direct observation as the reference and compare
   it with the result of joining the two observations in either order. */
let chain = d => {
  let (definition, t) = leaf(d);
  let (target, v) =
    switch (d.head) {
    | Apply => ("T", "V(" ++ ground(d) ++ ")")
    | _ => (t, "V")
    };
  let origin = path(d, "A");
  let body = fmt("{%s; type U=%s;type V=U}", definition, target);
  let pre = fmt("module A=%s in ", wrap(d, ~declared=false, body));
  let as_ = (owner, name) => fmt("(%s:%s.%s)", witness(d), owner, name);
  let first = as_(origin, t);
  let expected = observe(d, client(pre, first, "it"));
  let join = swap => {
    let make = b => {
      let last = as_(b, v);
      let (x, y) = swap ? (last, first) : (first, last);
      fmt("if %s then %s else %s", Bool.to_string(d.other_first), x, y);
    };
    let rhs = by(d, origin, make);
    let source = client(pre, rhs, "it");
    expect(
      source,
      "the common name of an alias chain",
      expected,
      observe(d, source),
    );
  };
  join(false);
  join(true);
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

let word = (text, name) =>
  String.map(text, ~f=ch =>
    Char.is_alphanum(ch) || Char.equal(ch, '_') ? ch : ' '
  )
  |> String.split(~on=' ')
  |> List.exists(~f=String.equal(name));

let marked = (~at=_ => true, source, why, accepts) => {
  let c = check(source);
  if (!
        Id.Map.exists(c.infos, ~f=info =>
          Info.is_error(info)
          && at(info)
          && accepts(
               Haz3lcore.ErrorPrint.string_of_marks(
                 info,
                 Info.marks_of(info),
               ),
             )
        )) {
    fail(source, why ++ "\n" ++ String.concat(~sep="\n", c.errors));
  };
};

let equality_error = (source, accepts) =>
  marked(
    ~at=
      (info: Info.t) =>
        switch (info) {
        | InfoExp({ user_term: { term: BinOp(Poly(_), _, _), _ }, _ }) =>
          true
        | _ => false
        },
    source,
    "expected a diagnostic at the comparison",
    accepts,
  );

/* A written view acts at precisely the annotated occurrence. Passing a
   variable through an intervening pattern, branch or call is different
   from passing the literal. In the latter case the signature at the
   parameter is enough. */
let positions = d => {
  let s = signature(d);
  let body = literal(~wide=true, d);
  let pre = fmt("type S=%s in module A=%s in ", s, body);
  let x = path(d, "it") ++ ".x";
  let yes = program => {
    let c = clean(pre ++ program);
    let (ctx, ty) = at_it(c);
    if (!Typ.equal_up_to_aliases(ctx, ty, Show.read(ctx, s))) {
      fail(c.source, "wrong public view " ++ inspect(ctx, ty));
    };
    expect(c.source, "selected", witness(d), value(c));
  };
  let no = program =>
    marked(pre ++ program, "expected a width diagnostic", text =>
      word(text, "signature")
    );
  let bad =
    switch (d.alias) {
    | Direct => fmt("(fun (it:S) -> %s)(A)", x)
    | Parens => fmt("(fun (it:S) -> %s)(((A)))", x)
    | Pair
    | Lift => fmt("let (it:S,n)=(A,1) in %s", x)
    | Block => fmt("module it:S=(let k=1 in A) in %s", x)
    | Match => fmt("let it:S=if true then A else A in %s", x)
    };
  let rhs = d.shadow ? "((A))" : "A";
  let item = fmt("%s it:S=%s", d.other_first ? "module" : "let", rhs);
  yes(item ++ " in " ++ x);
  yes(fmt("module Q={%s; let y=%s} in Q.y", item, x));
  yes(fmt("(fun (it:S) -> %s)((A:S))", x));
  no(bad);
};

/* If two declarations disagree, the diagnostic belongs to each
   definition. Checking their uses in one tuple pattern should give
   exactly the diagnostics of checking them as separate bindings. */
let disputed = d => {
  let view =
    fmt("{type A=%s; type B=%s; let a:A; let b:B}", ground(d), opposite(d));
  let actual = fmt("type A=%s; type B=%s", opposite(d), ground(d));
  let z =
    witness({
      ...d,
      int_: d.other_first,
    });
  let check_at = items => {
    let lit = fmt("{%s; %s}", actual, items);
    let source =
      d.shadow
        ? fmt("let it=(%s:%s) in it", lit, view)
        : fmt("module it:%s=%s in it", view, lit);
    let c = check(source);
    let (ctx, ty) = at_it(c);
    if (!Typ.equal_up_to_aliases(ctx, ty, Show.read(ctx, view))) {
      fail(source, "the client sees " ++ inspect(ctx, ty));
    };
    if (List.length(c.errors) != 2
        || !
             List.for_all(["A", "B"], ~f=label =>
               List.exists(c.errors, ~f=msg =>
                 String.is_substring(msg, ~substring="Type member " ++ label)
               )
             )) {
      fail(
        source,
        "expected only the two conflicting members\n"
        ++ String.concat(~sep="\n", c.errors),
      );
    };
  };
  check_at(fmt("let a=%s; let b=%s", z, z));
  check_at(fmt("let (a,b)=(%s,%s)", z, z));
};

/* A dispute belongs to the exported member even when the literal
   is the result of a block, case or conditional. The later use must
   not be blamed for the dispute. Outside, the declared type holds. */
let dispute_result = d => {
  let item = path(d, "I");
  let (promised, actual, later, result_ty, result) =
    d.other_first
      ? (
        "let x:Int",
        "let x=\"s\"",
        "String",
        "String",
        item ++ ".x ++ \"!\"",
      )
      : (
        "type T=" ++ ground(d),
        "type T=" ++ opposite(d),
        item ++ ".T",
        ground(d),
        witness({
          ...d,
          int_: !d.int_,
        }),
      );
  let view = wrap(d, ~declared=true, "{" ++ promised ++ "}");
  let inner = wrap(d, ~declared=false, "{" ++ actual ++ "}");
  let check_at = (rhs, count) => {
    let source =
      fmt(
        "module M:{module I:%s;let y:%s}={module I=(%s);let y=%s} in let it=M.y in it",
        view,
        later,
        rhs,
        result,
      );
    let c = check(source);
    if (List.length(c.errors) != count) {
      fail(
        source,
        "only the definitions in I should be marked\n"
        ++ String.concat(~sep="\n", c.errors),
      );
    };
    let (ctx, ty) = at_it(c);
    if (!Typ.equal_up_to_aliases(ctx, ty, Show.read(ctx, result_ty))) {
      fail(
        source,
        "the declared type was lost at the client: " ++ inspect(ctx, ty),
      );
    };
  };
  check_at(inner, 1);
  /* Naming the very same module moves the first mark to its use.
     Its definition is still the one the later item agrees with. */
  check_at(fmt("module J=%s in J", inner), 1);
  switch (d.alias) {
  | Direct
  | Parens => check_at("let _=0 in " ++ inner, 1)
  | Block => check_at("type U=Int in " ++ inner, 1)
  | Match => check_at("case true | _ => " ++ inner ++ " end", 1)
  | Pair
  | Lift =>
    check_at(
      fmt("if %s then %s else %s", Bool.to_string(d.shadow), inner, inner),
      2,
    )
  };

  /* In the disputed sum, A still binds the payload it was given
     locally, even after the outer expectation has been elaborated. */
  let (alias, t) = d.shadow ? ("type U=T;", "U") : ("", "T");
  let (t, x, arm) =
    d.other_first
      ? (
        "[" ++ t ++ "]",
        "[A(" ++ witness(d) ++ ")]",
        "[A(s)] => s | _ => " ++ witness(d),
      )
      : (t, "A(" ++ witness(d) ++ ")", "A(s) => s");
  let bad = fmt("{type T= + A(%s);%slet x=%s}", ground(d), alias, x);
  let rhs =
    switch (d.alias) {
    | Direct => bad
    | Block
    | Lift => "(fun () -> bad)()"
    | Pair
    | Match
    | Parens => "bad"
    };
  let source =
    fmt(
      "type S={type T= + A(%s);%slet x:%s} in let bad=%s in let o:{module M:S;let z:%s}={module M=%s;let z=case M.x | %s end} in o.z",
      opposite(d),
      alias,
      t,
      bad,
      ground(d),
      rhs,
      arm,
    );
  let c = check(source);
  if (List.length(c.errors) != 1) {
    fail(source, String.concat(~sep="\n", c.errors));
  };
  if (!List.is_empty(Test_Statics_Properties.differing_subs(c.infos, c.exp))) {
    fail(source, "rechecking changed the payload type");
  };
};

/* A local value, unlike a visible type, has no definition the checker
   can substitute in a proposition. Closing its scope must name it in a
   diagnostic, even with a different x available outside that scope. */
let proof_value = d => {
  let name = d.int_ ? "x" : "local";
  let pre = d.shadow ? fmt("let %s=false in ", name) : "";
  let dependent = fmt("{type P=proof_of %s end}", name);
  let local = body =>
    switch (d.alias) {
    | Pair
    | Lift => fmt("let (%s,_)=(true,1) in %s", name, body)
    | Match => fmt("case true | %s => %s end", name, body)
    | Direct
    | Parens => fmt("let %s=true in %s", name, body)
    | Block => fmt("fun (%s:Bool) -> %s", name, body)
    };
  let inside = fmt("let v=%s in let _=(v:%s) in 1", dependent, dependent);
  ignore(clean(pre ++ local(inside)));
  let rhs = local(dependent);
  let escaped = d.other_first ? client(pre, rhs, "1") : pre ++ rhs;
  marked(escaped, "missing diagnostic for escaping " ++ name, text =>
    word(text, name)
  );
  let sig_ = fmt("{let %s:Bool;type P=proof_of %s end}", name, name);
  let body = fmt("{let %s=true;type P=proof_of %s end}", name, name);
  let prog = fmt("module M:%s=%s in M.%s", sig_, body, name);
  let result = source =>
    Eval.printed_with_ascriptions(Eval.parse_and_evaluate(source));
  let shadow = fmt("let %s=false in ", name) ++ pre;
  expect(
    prog,
    "a signature's proof cannot capture a surrounding value",
    result(prog),
    result(shadow ++ prog),
  );
};

/* A visible annotation in the expression of a proposition still has a
   definition. Check the name as printed, including its ascriptions. */
let quoted = d => {
  let local = fmt("module A=%s in ", literal(d));
  let proposition =
    fmt(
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

/* Evaluation has no lexical typing context. A module retained in the
   result must be readable on its own, including annotations in a quote.
   Projecting a known field forces a cast that compares those annotations. */
let proof_result = d => {
  let (local, selected) =
    d.other_first
      ? (fmt("type U=%s in ", ground(d)), "U")
      : (
        fmt("module A=%s in ", literal(d)),
        path(d, "A") ++ "." ++ snd(leaf(d)),
      );
  let proof = t =>
    fmt("type P=proof_of (%s:%s)==%s end", witness(d), t, witness(d));
  let rhs = fmt("%s{%s;let y=1}", local, proof(selected));
  let printed = read_result(rhs);
  let view = fmt("{%s;let y:Int}", proof(ground(d)));
  let get = module_ => client("", module_, fmt("(it:%s).y", view));
  List.iter([get(rhs), get(printed)], ~f=source =>
    expect(source, "reading the checked module", "1", value(clean(source)))
  );
};

let lowercase = d =>
  switch (d.head) {
  | Field
  | Family
  | Member => true
  | Simple
  | Apply
  | Both => false
  };

/* The owner of a value used in a proposition is in scope here.
   The same module under another name gives the same proposition.
   Replacing it by a different module may change the proposition. */
/* Both a checked guard and a view waiting on another item can
   surround the same available binding. */
let partial = (d, name, declaration, definition) =>
  fmt(
    "module %s:{%s%s}={%s;%s} in ",
    name,
    declaration,
    d.other_first ? ";?" : "",
    definition,
    d.other_first ? "?" : "let ?=0",
  );

let proof_alias = d => {
  let module_ = x => wrap(d, ~declared=false, fmt("{let x=%s}", x));
  let x = witness(d);
  let other = d.int_ ? "2" : "false";
  /* A capitalized variable initially parses as a possible constructor. */
  let (root, copy) = lowercase(d) ? ("a", "c") : ("A", "C");
  let owner = path(d, root);
  let proposition = name =>
    if (d.int_) {
      fmt("%s.x==1", name);
    } else {
      name ++ ".x";
    };
  let compare = (~force=false, name) => {
    let (a, b) = d.other_first ? (owner, name) : (name, owner);
    /* The cast can be elided in the direct case. Width and the
       round trip through ? still require a runtime comparison. */
    let view = fmt("{type P=proof_of %s end;let y:Int}", proposition(a));
    let extra = force && d.shadow ? ";let h=0" : "";
    let body =
      fmt("{type P=proof_of %s end;let y=1%s}", proposition(b), extra);
    if (force) {
      let rhs = d.shadow ? body : "(" ++ body ++ ":?)";
      fmt("let m=%s in (m:%s).y", rhs, view);
    } else {
      fmt("let m:%s=%s in m.y", view, body);
    };
  };
  let pre = fmt("module %s=%s in ", root, module_(x));
  /* Take the second name out of scope before the cast. A proposition
     still needs to name the original owner, even when it shares its
     contents with every other module here. */
  let view = fmt("{type P=proof_of %s end; let y:Int}", proposition(owner));
  let via =
    by(d, owner, b =>
      fmt("{type P=proof_of %s end;let y=1}", proposition(b))
    );
  let source = client(pre, via, fmt("(it:%s).y", view));
  let c = clean(source);
  let (ctx, ty) = at_it(c);
  reads(source, ctx, ty, inspect(ctx, ty));
  if (!Typ.equal_up_to_aliases(ctx, ty, Show.read(ctx, view))) {
    fail(source, "a local second name changed the proposition");
  };
  expect(source, "cast back to the owner's proposition", "1", value(c));
  List.iter(
    [false, true],
    ~f=force => {
      let same = pre ++ by(d, owner, name => compare(~force, name));
      let c = clean(same);
      let stepped =
        switch (Eval.full_small_step_reduction(~step_limit=200, c.elab)) {
        | StepLimitExceeded => fail(same, "the projection did not finish")
        | LimitedCompleted((v, _)) => Eval.printed_with_ascriptions(v)
        };
      expect(
        same,
        "public projection in evaluator and stepper",
        "1\n1",
        value(c) ++ "\n" ++ stepped,
      );
    },
  );
  /* A second binding of the same literal is a different owner,
     even when substitution would supply two identical values. */
  let independent =
    pre ++ fmt("module %s=%s in ", copy, module_(d.shadow ? other : x));
  let target = path(d, copy);
  /* The proof value must close over the same owner as the type
     witnessing it, even when the type was forgotten through ?. */
  let cast = (~proposition=proposition, name) => {
    let (a, b) = d.other_first ? (owner, name) : (name, owner);
    let bind =
      d.shadow
        ? fmt("let t=proof_object %s end in ", proposition(a))
        : fmt("theorem t=%s in ", proposition(a));
    bind ++ fmt("(((t:?):proof_of %s end):?)", proposition(b));
  };
  let verify = (source, same) => {
    let c = clean(source);
    let check = (v: Exp.t) =>
      switch (v.term) {
      | ProofObject(_) when same => ()
      | Asc(_) when !same => ()
      | _ =>
        fail(source, "proof cast gave " ++ Eval.printed_with_ascriptions(v))
      };
    check(Eval.evaluate(c.elab));
    switch (Eval.full_small_step_reduction(~step_limit=200, c.elab)) {
    | StepLimitExceeded => fail(source, "proof cast did not settle")
    | LimitedCompleted((v, _)) => check(v)
    };
  };
  verify(pre ++ by(d, owner, name => cast(name)), true);
  verify(independent ++ cast(target), false);
  let guarded =
    partial(
      d,
      "W",
      "module I:" ++ wrap(d, ~declared=true, fmt("{let x:%s}", ground(d))),
      "module I=" ++ module_(x),
    );
  let projected = path(d, "W.I");
  verify(
    guarded ++ fmt("module %s=W.I in ", root) ++ cast(projected),
    true,
  );
  verify(guarded ++ pre ++ cast(projected), false);
  /* A later annotation in the same pattern sees the second name.
     The right side of a let is outside the scope of that name. */
  let pair = name => {
    let pat = "p:proof_of " ++ proposition("n") ++ " end";
    let (lhs, rhs) =
      d.other_first
        ? ("(a=n,b=" ++ pat ++ ")", "(b=t,a=" ++ name ++ ")")
        : ("(n," ++ pat ++ ")", "(" ++ name ++ ",t)");
    let shadow = d.shadow ? fmt("let n=%s in ", target) : "";
    independent
    ++ fmt("theorem t=%s in ", proposition(owner))
    ++ shadow
    ++ fmt("let %s=%s in 1", lhs, rhs);
  };
  let same = pair(owner);
  expect(
    same,
    "the earlier binder is a second name",
    "1",
    value(clean(same)),
  );
  marked(pair(target), "the proof is about a different module", text =>
    word(text, "proof_of")
  );
  /* The same quotation can itself bind a module. Checking such
     a binding may drop a member or rewrite the binding as a let. */
  let local = name => {
    let rhs = fmt("{let x=%s.x;let h=0}", name);
    let view = fmt("{let x:%s}", ground(d));
    let test = proposition("J");
    switch (d.head) {
    | Simple
    | Member => fmt("(module J=%s in %s)", rhs, test)
    | Apply
    | Both => fmt("({module J=%s;let ok=%s}.ok)", rhs, test)
    | Field
    | Family => fmt("(let j:%s=%s in %s)", view, rhs, proposition("j"))
    };
  };
  verify(pre ++ by(d, owner, cast(~proposition=local)), true);
  verify(independent ++ cast(~proposition=local, target), false);
  marked(independent ++ compare(target), "expected two distinct owners", text =>
    word(text, "P")
  );
  if (!d.shadow) {
    let through = independent ++ compare(~force=true, target);
    let c = clean(through);
    switch (Eval.evaluate(c.elab).term) {
    | Dot(_) => ()
    | _ => fail(through, "the cast confused a copy with a second name")
    };
  };
};

/* A saved proposition keeps the outer root. Rename an unrelated
   inner module to that spelling. Both references are in scope and
   the program still compares distinct propositions. */
let proof_shadow = d => {
  let x = witness(d);
  let other = d.int_ ? "2" : "false";
  let module_ = v => wrap(d, ~declared=false, fmt("{let x=%s}", v));
  let proof = name =>
    fmt("proof_of %s.x%s end", path(d, name), d.int_ ? "==1" : "");
  let pre =
    fmt(
      "module A=%s in let saved={type P=%s; let y=1} in ",
      module_(x),
      proof("A"),
    );
  let client = (name, rhs) =>
    pre
    ++ fmt(
         "module %s=%s in (saved:{type P=%s;let y:Int}).y",
         name,
         module_(other),
         proof(rhs),
       );
  let same = client("C", "A");
  expect(same, "saved proposition", "1", value(clean(same)));
  List.iter(
    ["C", "A"],
    ~f=name => {
      let source = client(name, name);
      marked(source, "the two roots have distinct definitions", text =>
        word(text, "P") || word(text, "proof_of")
      );
    },
  );
  /* Here a usable name for the outer owner still exists. Reading
     its original spelling would silently refer to the other owner. */
  let readable = (at_use, expected) => {
    let source = at_use ++ "it.y";
    let (ctx, ty) = at_it(clean(source));
    reads(source, ctx, ty, inspect(ctx, ty));
    read_mismatch(expected, at_use ++ "(it:Bool)");
  };
  readable(
    pre
    ++ fmt("module B=A in module A=%s in let it=saved in ", module_(other)),
    fmt("{type P=%s;let y:Int}", proof("B")),
  );
  /* There may be no readable value path to the owner. The type
     itself has a name in this scope. A.x would even be ill-typed. */
  readable(
    pre ++ fmt("type S=%s in module A={} in let it=saved in ", proof("A")),
    "{type P=S;let y:Int}",
  );
  /* A signature member can hide a value used by a proposition.
     The shown type may name either the value or the proposition. */
  let through_item = (outer, member, claim, surviving) => {
    let shape = p => fmt("{%s;let p:%s}", member, p);
    let prefix =
      outer ++ fmt("let it=type P=%s in fun(m:%s)->m in ", claim, shape("P"));
    let source = prefix ++ "let _=it in 0";
    let (ctx, ty) = at_it(clean(source));
    reads(source, ctx, ty, inspect(ctx, ty));
    let view = shape(surviving);
    read_mismatch(fmt("%s -> %s", view, view), prefix ++ "(it:Int)");
  };
  through_item(
    fmt("module A=%s in module B=A in ", module_(x)),
    "module A:" ++ wrap(d, ~declared=true, fmt("{let x:%s}", ground(d))),
    proof("A"),
    proof("B"),
  );
  let claim = d.int_ ? "proof_of x==1 end" : "proof_of x end";
  through_item(
    fmt("let x=%s in type Q=%s in ", x, claim),
    "let x:" ++ ground(d),
    claim,
    "Q",
  );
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
    | Member => (
        fmt("{type V=%s;let tail=[];let get=%s}", ground(d), witness(d)),
        ".get",
      )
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
    | Member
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
  let read = clean(at(type_dot));
  expect(read.source, "tuple projection", witness(d), value(read));
  let ordinary =
    fmt("%slet p:Shape=(key=%s,extra=true) in p.key", prefix, witness(d));
  expect(ordinary, "value projection", witness(d), value(clean(ordinary)));
  marked(at("."), "suggest .. for the tuple", text =>
    String.is_substring(text, ~substring=type_dot)
  );
};

/* A signature is a type. Each .. step opens its concrete prefix,
   including definitions of earlier members. A nested signature may be
   the definition of a type or the declared view of a submodule. */
let subviews = (d, inner) =>
  List.fold_right(d.inside, ~init=inner, ~f=(name, s) =>
    d.shadow
      ? fmt("{type %s=%s }", name, s) : fmt("{module %s:%s }", name, s)
  );

/* In a proposition, a type parameter from outside the quotation
   has to be substituted. A binder inside the quotation can shadow
   that parameter. Both positions can have the very same spelling. */
let proof_argument = d => {
  let signature = (~via=false, prefix, t) => {
    let annotation = via ? fmt("K(%s)", t) : t;
    let proposition =
      d.other_first
        ? fmt("(fun (xs:[%s]) -> true)([])", annotation)
        : fmt("let _=([]:[%s]) in true", annotation);
    /* A recursive call alone does not observe its argument. The
       annotation still does, exactly as in the nonrecursive view. */
    let tail = d.shadow ? fmt(";let l:[F(%s)]", t) : "";
    subviews(
      d,
      fmt("{type P=proof_of %s%s end%s}", prefix, proposition, tail),
    );
  };
  let at = t => "F(" ++ t ++ ")";
  let client = (~via=false, ~reverse=false, inner, target) => {
    let source = at(ground(d));
    let (src, dst) = reverse ? (target, source) : (source, target);
    fmt(
      "type F(a)=%s in fun (m:%s) -> (m:%s)",
      signature(~via, inner, "a"),
      src,
      dst,
    );
  };
  let other = at(opposite(d));
  /* The same free occurrence is unobservable below a constant
     type function. Counting spellings instead of uses is too strict. */
  let through = def =>
    fmt("type K(t)=%s in ", def) ++ client(~via=true, "", other);
  ignore(clean(through(ground(d))));
  marked(client("", other), "expected the two propositions to differ", text =>
    word(text, "F") || word(text, "P")
  );
  marked(through("t"), "K returns the argument to the proposition", text =>
    word(text, "F") || word(text, "P")
  );
  /* Either operand can be the one-step unfolding. */
  let unfolded = signature("", ground(d));
  ignore(read_result(client("", unfolded)));
  ignore(clean(client(~reverse=true, "", unfolded)));
  ignore(clean(client("type a=Bool in ", other)));
};

let from_type = (d, root) =>
  String.concat(~sep=type_dot, [root, ...d.inside]) ++ type_dot;

let signature_projection = d => {
  let (decl, root, elem) =
    d.other_first
      ? ("S(a)", "S(" ++ ground(d) ++ ")", "a") : ("S", "S", ground(d));
  let (member, at) =
    switch (d.head) {
    | Simple
    | Field => ("type T=A", "T")
    | Apply => ("type T(b)=b", "T(" ++ ground(d) ++ ")")
    | Family
    | Member
    | Both => ("type T(b)=(key=A,other=b)", "T(Bool)" ++ type_dot ++ "key")
    };
  let view = subviews(d, fmt("{type A=%s;%s}", elem, member));
  let prefix = fmt("type %s=%s in ", decl, view);
  let selected = from_type(d, root) ++ at;
  ignore(use(d, prefix, fmt("(%s:%s)", witness(d), selected)));
  let self = from_type(d, "R") ++ "A";
  let recursive = subviews(d, fmt("{type A=[%s]}", self));
  let source = fmt("type R=%s in ([]:%s)", recursive, self);
  expect(
    source,
    "recursive signature projection",
    "[]",
    value(clean(source)),
  );
};

/* The last link of Q.M is a type in Q.M..T and a module in Q.M.T.
   A declaration order must not decide which namespace M belongs to. */
let dots = d => {
  let typ = fmt("type M={type T=%s}", ground(d));
  let mod_ = fmt("module M={type T=%s}", opposite(d));
  let items = d.other_first ? typ ++ "; " ++ mod_ : mod_ ++ "; " ++ typ;
  let typed = d.shadow ? "Q.M" : "M";
  let prefix =
    d.shadow
      ? "module Q={" ++ items ++ " } in "
      : d.other_first
          ? typ ++ " in " ++ mod_ ++ " in " : mod_ ++ " in " ++ typ ++ " in ";
  let t = typed ++ type_dot ++ "T";
  let m = typed ++ ".T";
  ignore(use(d, prefix, fmt("(%s:%s)", witness(d), t)));
  let other = {
    ...d,
    int_: !d.int_,
  };
  ignore(use(other, prefix, fmt("(%s:%s)", witness(other), m)));
  marked(
    fmt("%s in (%s:M.T)", typ, witness(d)),
    "suggest .. for the signature",
    text =>
    String.is_substring(text, ~substring=type_dot)
  );
};

/* The projection of a folded signature entry has the kind of its
   definition. A constructor can guard the return to this entry. A
   selection by itself cannot. */
let folded = d => {
  let f = from_type(d, "R") ++ "F";
  let program = (member, body) =>
    fmt("type R=%s in %s", subviews(d, "{" ++ member ++ "}"), body);
  /* Every slot in the recursive call is supplied. Deferring a slot to
     the very next group must preserve the slots already filled. */
  let (params, call, actuals) =
    if (d.other_first) {
      let deferred =
        switch (d.alias) {
        | Direct
        | Block
        | Pair => "(_,b)(a)"
        | Parens
        | Lift
        | Match => "(a,_)(b)"
        };
      (
        "a,b",
        d.shadow ? deferred : "(a,b)",
        ground(d) ++ "," ++ opposite(d),
      );
    } else {
      ("a", d.shadow ? "(_)(a)" : "(a)", ground(d));
    };
  let family = arg => fmt("type F(%s)=[%s%s]", params, f, arg);
  let at = fmt("%s(%s)", f, actuals);
  let use = fmt("(([]:%s):[%s])", at, at);
  let good = program(family(call), use);
  expect(good, "folded occurrence at kind Type", "[]", value(clean(good)));
  /* Instantiating a constructor, with or without the arguments written,
     must use the closed family, including through an alias. */
  let variant = fmt("type F(%s)=+Nil+Cons(a,%s(%s))", params, f, params);
  let make = explicit => {
    let (pre, family) =
      d.shadow
        ? (fmt("type G(%s)=%s(%s) in ", params, f, params), "G") : ("", f);
    let args = explicit ? fmt("@<%s>", actuals) : "";
    let source =
      program(
        variant,
        pre
        ++ fmt(
             "let x:%s(%s)=Cons%s(%s,Nil%s) in x",
             family,
             actuals,
             args,
             witness(d),
             d.other_first ? args : "",
           ),
      );
    let c = clean(source);
    switch (Test_Statics_Prelude.unresolved_types(c.infos)) {
    | [] => ()
    | unbound => fail(source, String.concat(~sep="\n", unbound))
    };
    expect(
      source,
      "closed constructor",
      fmt("Cons(%s, Nil)", witness(d)),
      value(c),
    );
  };
  make(true);
  make(false);
  /* Going out of an alias's scope must not unfold a signature
     forever trying to spell its recursive projection. */
  let recursive = "type F=(" ++ f ++ ",Int)";
  let alias = fmt("type A = R in fun (x:%sF) -> x", from_type(d, "A"));
  ignore(
    clean(
      program(recursive, d.shadow ? "let f=(" ++ alias ++ ") in 1" : alias),
    ),
  );
  marked(
    program(family(""), "1"),
    "expected a kind error for an unapplied type function",
    text =>
    word(text, "kind") || word(text, "function")
  );
  marked(
    program("type F=" ++ f, "1"), "expected a cycle at the projection", text =>
    word(text, "itself") || word(text, "cycle")
  );
};

/* The difference between a function type declaration and a function
   value is observable even when a member reaches its type through
   the signature's recursive name. */
let recursive_comparison = d => {
  let def = fmt("type F=%s -> %s", ground(d), opposite(d));
  let selection = from_type(d, "R") ++ "F";
  let receiver = subviews(d, "{" ++ def ++ "}");
  let fields = String.slice(receiver, 1, String.length(receiver) - 1);
  let op = d.other_first ? "==" : "!=";
  let test = ty =>
    fmt("type R={%s;let f:%s} in fun (m:R) -> m %s m", fields, ty, op);
  ignore(clean(test("[R]")));
  let target = d.int_ ? selection : "[" ++ selection ++ "]";
  equality_error(test(target), text => word(text, "function"));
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

/* A hole site can be shared by two applications. A replacement for
   the hole still sees the argument at each application. Check one
   filling that observes the argument and one that ignores it. */
let quoted_filling = d =>
  switch (d.head) {
  | Apply
  | Member => true
  | Simple
  | Both
  | Family
  | Field => false
  };

let instantiated_hole = d => {
  /* A declaration before the hole is captured in its own signature.
     Neither that name nor its family can make the result of an
     application at the signature unknown. */
  let member = d.other_first ? "type T(a)" : "type T";
  let arg = subviews(d, fmt("{%s; ?}", member));
  let start =
    fmt(
      "let f:poly a -> Int -> {type T;let v:T}=fun _ -> {type T=Bool;let v=true} in let it=f@<%s>(1).v in it",
      arg,
    );
  expect(
    start,
    "a value through a signature argument",
    "true",
    value(clean(start)),
  );
  if (List.is_empty(check(start ++ " + 1").errors)) {
    fail(start, "the result lost its hidden type");
  };
  let test = (second, item) => {
    let sig_ = subviews(d, "{" ++ item ++ "}");
    let arg = t => Poly.(d.head == Member) ? "[" ++ t ++ "]" : t;
    let first = arg(ground(d));
    let second = arg(second);
    let body =
      d.other_first
        ? fmt("({type T=S(%s)}:?)==({type T=S(%s)}:?)", first, second)
        : fmt(
            "(({type T=S(%s);let x=1}:?):{type T=S(%s);let x:Int}).x",
            first,
            second,
          );
    let source = fmt("type S(a)=%s in %s", sig_, body);
    let c = clean(~reader=Eval.parse_exp, source);
    let result = Eval.evaluate(c.elab);
    let answer = Eval.printed_with_ascriptions(result);
    let waiting =
      switch (result.term) {
      | Dot(_) => !d.other_first
      | BinOp(Poly(_), _, _) => d.other_first
      | _ => false
      };
    (source, answer, waiting);
  };
  let finished = (second, item) => {
    let (source, answer, _) = test(second, item);
    expect(
      source,
      "the same information in both signatures",
      d.other_first ? "true" : "1",
      answer,
    );
  };
  /* The same hole can hold a type inside a proposition. In that
     position consistency of the arguments is too weak. */
  let (other, dependency) =
    quoted_filling(d)
      ? ("?", "type U=proof_of let _=([]:[a]) in true end")
      : (opposite(d), d.shadow ? "type U=a" : "let y:a");
  finished(ground(d), "?");
  finished(ground(d), dependency);
  finished(opposite(d), "let y:Bool");
  let (after, y, stopped) = test(other, dependency);
  if (!stopped) {
    fail(after, "the differing members should prevent reduction, got " ++ y);
  };
  let (before, x, waiting) = test(other, "?");
  if (!waiting) {
    fail(
      before,
      fmt("gave %s but the filling\n%s\nwaits at %s", x, after, y),
    );
  };
};

/* A remaining hole makes the declared members observable as a guard
   after a step. Compare every result with the original declaration. */
let steps_at_view = d => {
  let (definition, ty) = leaf(d);
  let data = fmt("%s;let x:%s=%s", definition, ty, witness(d));
  let items = d.shadow ? data ++ ";?" : "?;" ++ data;
  let actual = wrap(d, ~declared=false, "{" ++ items ++ "}");
  let view = wrap(d, ~declared=true, fmt("{%s;let x:%s;?}", definition, ty));
  let source =
    d.other_first
      ? fmt("let it:%s=%s in it", view, actual)
      : fmt("(%s:%s)", actual, view);
  /* A signature with an unfinished item uses the editor reader. */
  let ctx = Builtins.ctx_init(Some(Int));
  let expected =
    switch (Eval.parse_exp("(?:" ++ view ++ ")").term) {
    | Asc(_, t)
    | Parens({ term: Asc(_, t), _ }) =>
      TypeDecl.close(ctx, Typ.resolve_vars(ctx, t))
    | _ => fail(source, "could not read signature")
    };
  let recheck = exp => {
    let (infos, elab) = Statics.mk(CoreSettings.on, ctx, exp);
    let errors = Haz3lcore.ErrorPrint.all(infos);
    if (!List.is_empty(errors)) {
      fail(
        source,
        Eval.printed_with_ascriptions(exp)
        ++ "\n"
        ++ String.concat(~sep="\n", errors),
      );
    };
    let got = Eval.elaborated_type(infos, exp);
    if (!Typ.equal_up_to_aliases(ctx, expected, got)) {
      fail(
        source,
        fmt(
          "expected %s, got %s during %s",
          view,
          Typ.pretty_print(got),
          Eval.printed_with_ascriptions(exp),
        ),
      );
    };
    elab;
  };
  let elab = recheck(Eval.parse_exp(source));
  let rec take = (fuel, term) => {
    if (fuel == 0) {
      fail(source, "the displayed steps did not finish");
    };
    ignore(recheck(term));
    switch (Eval.single_step(term)) {
    | Some(next) => take(fuel - 1, next)
    | None => ()
    };
  };
  take(100, elab);
  ignore(recheck(Eval.evaluate(elab)));
};

/* A pending pattern blocks later items. At a concrete signature,
   a declared value before it can still be selected through either
   name. Passing through ? needs evidence that a filling of the
   same pattern cannot shadow that value. */
let pending_selection = d => {
  let (definition, ty) = leaf(d);
  let x = fmt("let x:%s=%s", ty, witness(d));
  let hole = d.other_first ? "module ?={}" : "let ?=0";
  let later = (d.shadow ? x ++ ";" : "") ++ hole ++ ";" ++ x;
  let earlier = x ++ ";" ++ hole;
  let run = (~through=false, ~ready, items) => {
    let body = fmt("{%s;%s}", definition, items);
    let rhs = through ? "(" ++ body ++ ":?)" : body;
    let prefix =
      fmt(
        "module A:%s=%s in ",
        signature(d),
        wrap(d, ~declared=false, rhs),
      );
    let alias = d.shadow ? "module B=A in " : "let b=A in ";
    let name = d.shadow ? "B" : "b";
    let select = root => path(d, root) ++ ".x";
    let same = prefix ++ alias ++ select(name);
    let verify = source => {
      let c = clean(~reader=Eval.parse_exp, source);
      let result = Eval.evaluate(c.elab);
      let answer = Eval.printed_with_ascriptions(result);
      if (ready) {
        expect(
          source,
          "selected before the pending binding",
          witness(d),
          answer,
        );
      } else {
        switch (result.term) {
        | Dot(_) => ()
        | _ => fail(source, "the selection should wait, got " ++ answer)
        };
      };
    };
    verify(prefix ++ select("A"));
    verify(same);
    /* Dropping T at a further view cannot stop or unblock x. */
    let view = fmt("{let x:%s}", ground(d));
    let at = path(d, name);
    verify(prefix ++ alias ++ fmt("(%s:%s).x", at, view));
    verify(prefix ++ alias ++ fmt("let n:%s=%s in n.x", view, at));
  };
  run(~ready=true, earlier);
  run(~ready=false, later);
  run(~through=true, ~ready=false, earlier);
};

/* A projection or comparison observes whether a cast can finish.
   Check the evaluator and the stepper on the same elaboration. */
let observes_cast = (~reader=?, ~ready, ~comparison, source) => {
  let c = clean(~reader?, source);
  let verify = (v: Exp.t) => {
    let answer = Eval.printed_with_ascriptions(v);
    if (ready) {
      expect(
        source,
        "compatible declarations",
        comparison ? "true" : "1",
        answer,
      );
    } else {
      switch (v.term) {
      | Dot(_) when !comparison => ()
      | BinOp(Poly(_), _, _) when comparison => ()
      | _ => fail(source, "expected the observation to wait, got " ++ answer)
      };
    };
  };
  verify(Eval.evaluate(c.elab));
  switch (Eval.full_small_step_reduction(~step_limit=200, c.elab)) {
  | StepLimitExceeded => fail(source, "the observation did not settle")
  | LimitedCompleted((v, _)) => verify(v)
  };
};

/* Two invocations share the site of the parameter. They do not
   share its value. The reader returned with a module can open that
   module, but not one whose proposition names the other argument. */
let proof_call = d => {
  let view = wrap(d, ~declared=true, fmt("{let x:%s}", ground(d)));
  let input = x => wrap(d, ~declared=false, fmt("{let x=%s}", x));
  let other = d.int_ ? "2" : "false";
  let (x, y) = d.other_first ? (witness(d), other) : (other, witness(d));
  let (x, y) = (input(x), input(y));
  let prop = path(d, "m") ++ ".x" ++ (d.int_ ? "==1" : "");
  let item = fmt("type P=proof_of %s end", prop);
  let prefix =
    fmt(
      "let f=fun (m:%s) -> (({%s;let y=1}:?),fun (v:?) -> (v:{%s;let y:Int}).y) in let (p,k)=f(%s) in ",
      view,
      item,
      item,
      x,
    );
  observes_cast(~ready=true, ~comparison=false, prefix ++ "k(p)");
  let different =
    d.shadow
      ? fmt("let f=fun (m:%s) -> ({%s}:?) in f(%s)==f(%s)", view, item, x, y)
      : prefix ++ fmt("let (_,read)=f(%s) in read(p)", y);
  observes_cast(~ready=false, ~comparison=d.shadow, different);
};

/* A function can close over a type without mentioning it in its
   arrow type. Applying the printed function must open the same casts.
   The two captured modules deliberately have identical text. */
let printed_capture = d => {
  let rhs = wrap(d, ~declared=false, fmt("{let x=%s}", witness(d)));
  let proof = root =>
    fmt("proof_of %s.x%s end", path(d, root), d.int_ ? "==1" : "");
  let (a, b) = d.other_first ? ("A", "C") : ("C", "A");
  let source =
    fmt(
      "module A=%s in module C=%s in fun (n:Int) -> (({type P=%s;let y=n}:?):{type P=%s;let y:Int}).y",
      rhs,
      d.shadow ? "A" : rhs,
      proof(a),
      proof(b),
    );
  let apply = fn => {
    let call = fmt("(%s)(1)", fn);
    let v = Eval.evaluate(clean(call).elab);
    switch (v.term) {
    | Dot(_) => "waits"
    | _ =>
      let answer = Eval.printed_with_ascriptions(v);
      expect(call, "select y", "1", answer);
      answer;
    };
  };
  let printed = read_result(source);
  let original = apply(source);
  if (d.shadow) {
    expect(source, "the two names denote one module", "1", original);
  };
  expect(
    source,
    "applying the printed function\n" ++ printed,
    original,
    apply(printed),
  );
  let held = name =>
    partial(d, name, "let x:" ++ ground(d), "let x=" ++ witness(d));
  let claim = name => fmt("proof_of %s.x%s end", name, d.int_ ? "==1" : "");
  let held =
    held("A")
    ++ (d.shadow ? "module C=A in " : held("C"))
    ++ fmt(
         "fun(n:Int)->(({type P=%s;let y=n}:?):{type P=%s;let y:Int}).y",
         claim(a),
         claim(b),
       );
  let printed = read_result(held);
  expect(
    held,
    "applying a function with a pending view\n" ++ printed,
    apply(held),
    apply(printed),
  );
  /* A fresh name for a captured owner must also be fresh for
     another function or an evaluated member in the answer. */
  let (root, use) =
    d.int_ ? ("None", "None") : ("string_of_int", "string_of_int(n)");
  let bind = d.int_ ? "module" : "let";
  let close =
    fmt(
      "%s %s={let x=1} in let f=fun (n:Int) -> (({type P=proof_of %s.x==1 end;let y=n}:?):{type P=proof_of %s.x==1 end;let y:Int}).y in ",
      bind,
      root,
      root,
      root,
    );
  let source = fmt("let g=fun (n:Int) -> %s in ", use) ++ close ++ "(g,f)";
  let observe = pair =>
    value(clean(fmt("let (g,f)=(%s) in (g(1),f(1))", pair)));
  expect(
    source,
    "reading under a fresh name for a captured module",
    observe(source),
    observe(read_result(source)),
  );
  let answer = close ++ fmt("{%s %s=99; let g=f}", bind, root);
  let observe = m =>
    value(clean(fmt("let m=(%s) in (m.%s,m.g(1))", m, root)));
  expect(
    answer,
    "preserving a member with the owner's name",
    observe(answer),
    observe(read_result(answer)),
  );
};

/* The comparison used at a parameter depends on how its argument
   is observed. In a manifest member it need only meet the other type.
   Inside a proposition it must be equal. Folding the recursive view
   must preserve that distinction, including at a cast. */
let proof_precision = d => {
  let arg = t => d.shadow ? "[" ++ t ++ "]" : t;
  let a = arg(ground(d));
  let b = arg("?");
  let at = t => fmt("S(%s)", t);
  let views = quoted => {
    let view = t => {
      let p = quoted ? fmt("proof_of let _=([]:[%s]) in true end", t) : t;
      subviews(d, fmt("{type K=[%s];type P=%s}", at(t), p));
    };
    let prefix = fmt("type S(a)=%s in ", view("a"));
    let check_pair = (l, r) => {
      let cast =
        d.other_first
          ? fmt("({type T=%s}:?)==({type T=%s}:?)", l, r)
          : fmt("(({type T=%s;let x=1}:?):{type T=%s;let x:Int}).x", l, r);
      let source = prefix ++ cast;
      observes_cast(~ready=!quoted, ~comparison=d.other_first, source);
      let annotation = prefix ++ fmt("fun (m:%s) -> (m:%s)", l, r);
      if (quoted) {
        marked(annotation, "the two annotations are different", text =>
          word(text, "S") || word(text, "P")
        );
      } else {
        ignore(clean(annotation));
      };
    };
    check_pair(view(a), view(b));
    check_pair(at(a), at(b));
  };
  views(false);
  views(true);
};

/* A filling can also name a value bound at the hole. Use only
   scalar parameters here, so there is no question of how to name
   the owner of a module argument. */
let hole_environment = d => {
  let other = d.int_ ? "2" : "false";
  let (a, b) = d.shadow ? (witness(d), other) : (other, witness(d));
  let test = (~same, ~ready, item) => {
    let view = subviews(d, "{" ++ item ++ "}");
    let body =
      if (d.other_first) {
        let client =
          same ? fmt("let v=f(%s) in v==v", a) : fmt("f(%s)==f(%s)", a, b);
        fmt("({type T=%s}:?) in %s", view, client);
      } else {
        let client = same ? "k(v)" : fmt("let (_,r)=f(%s) in r(v)", b);
        fmt(
          "type S=%s in (({type T=S;let y=1}:?),fun (u:?) -> (u:{type T=S;let y:Int}).y) in let (v,k)=f(%s) in %s",
          view,
          a,
          client,
        );
      };
    observes_cast(
      ~reader=Eval.parse_exp,
      ~ready,
      ~comparison=d.other_first,
      fmt("let f=fun (x:%s) -> %s", ground(d), body),
    );
  };
  let depends = d.int_ ? "type P=proof_of x==1 end" : "type P=proof_of x end";
  test(~same=true, ~ready=true, "?");
  test(~same=false, ~ready=true, "type P=Bool");
  test(~same=false, ~ready=false, depends);
  test(~same=false, ~ready=false, "?");
};

/* Inside a quotation a local term binder also binds the root of a
   type path. Make two corresponding paths look different, or two
   different paths look alike. Keep the two module types distinct. */
let quoted_binders = d => {
  /* A capital letter is no reason to compare a local module use as
     a constructor. Exercise both type comparisons and proof values. */
  let claim = name =>
    fmt(
      "(module %s=%s in %s.x%s)",
      name,
      wrap(d, ~declared=false, fmt("{let x=%s}", witness(d))),
      path(d, name),
      d.int_ ? "==1" : "",
    );
  let a = claim(d.shadow ? "M" : "m");
  let b = claim(d.other_first ? "N" : "n");
  let start = fmt("theorem t=%s in ", a);
  let goal = fmt("proof_of %s end", b);
  let source = start ++ fmt("let p:%s=t in 0", goal);
  expect(source, "renamed module in proof", "0", value(clean(source)));
  let source = start ++ fmt("(((t:?):%s):?)", goal);
  let c = clean(source);
  let ready = (v: Exp.t) =>
    switch (v.term) {
    | ProofObject(_) => ()
    | _ => fail(source, Eval.printed_with_ascriptions(v))
    };
  ready(Eval.evaluate(c.elab));
  switch (Eval.full_small_step_reduction(~step_limit=200, c.elab)) {
  | StepLimitExceeded => fail(source, "the proof cast did not settle")
  | LimitedCompleted((v, _)) => ready(v)
  };
  let parameter =
    switch (d.alias) {
    | Pair
    | Lift => true
    | _ => false
    };
  let (m, n) = d.shadow && !parameter ? ("M", "N") : ("m", "n");
  let bind = (name, t, body) => {
    let item = fmt("{type T=%s}", t);
    let rhs = wrap(d, ~declared=false, item);
    if (parameter) {
      fmt(
        "(fun (%s:%s) -> %s)(%s)",
        name,
        wrap(d, ~declared=true, item),
        body,
        rhs,
      );
    } else {
      fmt("%s %s=%s in %s", d.shadow ? "module" : "let", name, rhs, body);
    };
  };
  let same = !d.other_first;
  let quote = (first, second) => {
    let p = path(d, same ? first : m);
    let body =
      same
        ? fmt("(%s:%s.T)==%s", witness(d), p, witness(d))
        : bind(second, opposite(d), fmt("let _=([]:[%s.T]) in true", p));
    "proof_of " ++ bind(first, ground(d), body) ++ " end";
  };
  let actual = fmt("{type P=%s;let y=1}", quote(m, n));
  let check_at = v => fmt("(%s:{type P=%s;let y:Int}).y", v, quote(n, m));
  let direct = check_at(actual);
  if (same) {
    observes_cast(~ready=true, ~comparison=false, direct);
  } else {
    marked(direct, "the two annotations refer to different binders", text =>
      word(text, "P")
    );
  };
  observes_cast(
    ~ready=same,
    ~comparison=false,
    check_at("(" ++ actual ++ ":?)"),
  );
};

/* Freshening a term binder when printing a result must rename the
   same root inside type annotations. Its old name cannot escape. */
let printed_local = d => {
  let fields = fmt("{type T=%s}", ground(d));
  let actual = wrap(d, ~declared=false, fields);
  let test =
    fmt("(%s:%s.T)%s", witness(d), path(d, "m"), d.int_ ? "==1" : "");
  let claim =
    d.other_first
      ? fmt(
          "(fun (m:%s) -> %s)(%s)",
          wrap(d, ~declared=true, fields),
          test,
          actual,
        )
      : fmt("let m=%s in %s", actual, test);
  let result = prefix => fmt("{type P=proof_of %s%s end}", prefix, claim);
  ignore(read_result(result("")));
  let outer = "let m=1 in ";
  ignore(read_result(d.shadow ? result(outer) : outer ++ result("")));
};

/* A type projection keeps its definition when it becomes the
   operand of another one. Give the competing module the opposite
   payload. Only the placement of the type alias varies. */
let projected_prefix = d => {
  let (decl, root, elt) =
    d.other_first
      ? ("S(a)", "S(" ++ ground(d) ++ ")", "a") : ("S", "S", ground(d));
  let tuple = d.shadow;
  let label = tuple ? "key" : "T";
  let field = t => fmt("{type %s=%s}", label, t);
  let def = tuple ? fmt("(key=%s,b=Bool)", elt) : field(elt);
  let typ = "type M=" ++ def;
  let mod_ = "module M:" ++ field(opposite(d));
  let fields =
    switch (d.alias) {
    | Direct
    | Parens
    | Block => typ ++ ";" ++ mod_
    | Pair
    | Lift
    | Match => mod_ ++ ";" ++ typ
    };
  let view = subviews(d, "{" ++ fields ++ "}");
  let prefix = fmt("type %s=%s in ", decl, view);
  let selected = from_type(d, root) ++ "M";
  let at = p => fmt("(%s:%s%s%s)", witness(d), p, type_dot, label);
  ignore(use(d, prefix ++ "type U=" ++ selected ++ " in ", at("U")));
  ignore(use(d, prefix, at(selected)));
};

/* No independent alias for the value or the proposition survives.
   The client can still refer to the member of the module in hand. */
let proposition_member = d => {
  let owner = x => wrap(d, ~declared=false, fmt("{let x=%s}", x));
  let field = path(d, "A") ++ ".x";
  let claim = d.int_ ? field ++ "==1" : field;
  let other = d.shadow ? owner(d.int_ ? "2" : "false") : "{}";
  let prefix =
    fmt(
      "module A=%s in %s it={type P=proof_of %s end} in module A=%s in ",
      owner(witness(d)),
      d.other_first ? "module" : "let",
      claim,
      other,
    );
  let expected = "{type P=it.P}";
  ignore(clean(prefix ++ "let _=(it:" ++ expected ++ ") in 1"));
  let use = prefix ++ "let _=it in 1";
  let (ctx, ty) = at_it(clean(use));
  reads(use, ctx, ty, inspect(ctx, ty));
  read_mismatch(expected, prefix ++ "(it:Bool)");
};

/* A dot can mean a submodule or a constructor. Choose independently
   which sum to declare last, where the module is nested, whether its
   name is shadowed and how the path to it is copied. No declaration
   from the implementation can supply a constructor hidden in the view. */
let sum_paths = d => {
  let shape = d.int_ ? "Shape" : "Figure";
  let t = ground(d);
  let s = witness(d);
  let earlier = fmt("type U= + Circle(%s)", opposite(d));
  let later = fmt("type T= + Circle(%s)+Dot", t);
  let item = "module Circle={let code=3}";
  let decls =
    d.other_first ? [item, earlier, later] : [earlier, later, item];
  let body = "{" ++ String.concat(~sep=";", decls) ++ "}";
  let outer = fmt("module %s=%s in ", shape, wrap(d, ~declared=false, body));
  let root = path(d, shape);
  let first = fmt("%s.Circle(%s)", root, s);
  let verify = (~reader=?, text, answer) => {
    let c = clean(~reader?, text);
    expect(text, "result", answer, value(c));
    if (!
          List.is_empty(
            Test_Statics_Properties.differing_subs(c.infos, c.exp),
          )) {
      fail(text, "a part lost the selected declaration when checked alone");
    };
  };
  let client =
    by(
      d,
      root,
      name => {
        let rebind =
          d.shadow ? fmt("module %s={%s} in ", shape, earlier) : "";
        let p = d.shadow ? name : root;
        rebind
        ++ fmt(
             "let it:%s.T=%s.Circle(%s) in case it | %s.Circle(x) => (x,%s.Circle.code) | %s.Dot => (%s,0) end",
             p,
             name,
             s,
             p,
             name,
             p,
             s,
           );
      },
    );
  let answer = fmt("(%s, 3)", s);
  verify(outer ++ client, answer);
  verify(~reader=AtOnce.exp, outer ++ client, answer);
  /* The earlier declaration is still the one meant by a bare name
     in its expected type. */
  let other =
    witness({
      ...d,
      int_: !d.int_,
    });
  verify(
    outer
    ++ fmt("let a:%s.U=Circle(%s) in case a | Circle(x)=>x end", root, other),
    other,
  );
  marked(
    outer ++ fmt("%s.Circle(%s)", root, other),
    "accepted the earlier payload",
    m =>
    word(m, t)
  );
  let secret =
    fmt("module %s:{type T;let x:T}={%s;let x=Dot} in ", shape, later);
  let hidden = use =>
    marked(secret ++ use, "the hidden constructor escaped", msg =>
      word(msg, "Circle") && word(msg, "member")
    );
  hidden(fmt("%s.Circle(%s)", shape, s));
  hidden(fmt("case %s.x | %s.Circle(x)=>x | _=>%s end", shape, shape, s));
  let printed = value(clean(outer ++ first));
  /* Two spellings of the same value need different displays after
     an edit. Ordinary value comparison ignores the qualifier. */
  let a = Eval.evaluate(clean(outer ++ first).elab);
  let b =
    Eval.evaluate(
      clean(outer ++ fmt("let it:%s.T=Circle(%s) in it", root, s)).elab,
    );
  if (!Equality.semantic.exp(a, b)
      || Equality.semantic_with_annotations.exp(a, b)) {
    fail(outer ++ first, "the qualifier changes only the displayed value");
  };
  verify(
    outer
    ++ fmt(
         "case %s | %s.Circle(x)=>x | %s.Dot=>%s end",
         printed,
         root,
         root,
         s,
       ),
    s,
  );
};

let family_paths = d => {
  let t = ground(d);
  let s = witness(d);
  let family = "{type L(a)= + Nil+Cons(a,L(a))}";
  let prefix =
    "module A={let k=0} in let make=fun m -> "
    ++ wrap(d, ~declared=false, family)
    ++ " in ";
  let name = path(d, "make(A)");
  let form = d.shadow ? fmt("@<%s>", t) : "";
  let cons = fmt("%s.Cons%s(%s,%s.Nil)", name, form, s, name);
  let data = fmt("let it:%s.L(%s)=%s in it", name, t, cons);
  let shown = value(clean(prefix ++ data));
  let read =
    by(d, name, alias =>
      fmt(
        "case %s | %s.Cons(x,_)=>x | %s.Nil=>%s end",
        shown,
        alias,
        alias,
        s,
      )
    );
  let match_ =
    fmt("case (%s) | %s.Cons(x,_)=>x | %s.Nil=>%s end", data, name, name, s);
  List.iter(
    [read, match_],
    ~f=use => {
      let src = prefix ++ use;
      let a = clean(src);
      let b = clean(~reader=AtOnce.exp, src);
      expect(src, "constructor through a call", s, value(a));
      expect(src, "editor", s, value(b));
      if (!
            List.is_empty(
              Test_Statics_Properties.differing_subs(b.infos, b.exp),
            )) {
        fail(
          src,
          "the constructor's type arguments changed when checked alone",
        );
      };
    },
  );
};

let law = (~more=[], ~paths=true, ~count=120, ~quick=4, ~parts=3, name, holds) => {
  let dimensions = [
    ("nested", (d: draw) => !List.is_empty(d.inside)),
    ("signature after application", d => Poly.(d.head == Member)),
    (
      "recursive",
      d =>
        switch (d.head) {
        | Family
        | Member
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
        | Member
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
      (QuickAndSlow.aim(~minimum=count / 32, what), reached)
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

let visible =
  [
    law(
      ~paths=false,
      ~more=[shadow, ...aliases_used],
      "a constructor follows the public sum along a path",
      sum_paths,
    ),
    law(
      ~paths=false,
      ~more=[("explicit application", d => d.shadow), ...aliases_used],
      "a specialized constructor through a call reads back",
      family_paths,
    ),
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
    law(
      ~more=[("base type spellings", d => d.shadow), ...aliases_used],
      "second names are interchangeable",
      aliases,
    ),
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
    law("the displayed type of a proposition is closed", quoted),
    law(
      ~paths=false,
      ~more=[shadow, ("unused result", d => d.other_first)],
      "a proposition cannot outlive a value it names",
      proof_value,
    ),
    law(
      ~paths=false,
      ~more=[
        ("nested signatures", d => !List.is_empty(d.inside)),
        ("type functions", d => d.other_first),
        ("recursive definitions", _ => true),
      ],
      "a concrete type can be read from its signature",
      signature_projection,
    ),
    law(
      ~more=[("item declaration", d => d.other_first)],
      "a wider variable needs the signature at the use",
      positions,
    ),
    law(
      ~paths=false,
      ~more=[("expression ascription", d => d.shadow)],
      "a disputed member is diagnosed independently of its siblings",
      disputed,
    ),
    law(
      ~quick=1,
      ~parts=2,
      ~count=64,
      ~more=[
        ("hole after fields", d => d.shadow),
        ("written at binder", d => d.other_first),
      ],
      "a signature with holes survives every step",
      steps_at_view,
    ),
  ]
  @ [
    law(
      ~paths=false,
      ~more=[("sibling namespaces", d => d.shadow)],
      "each dot chooses its own namespace",
      dots,
    ),
  ];

let entries = [
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested signatures", d => !List.is_empty(d.inside)),
      ("two slots", d => d.other_first),
      ("deferred slots", d => d.shadow),
      ("mixed groups", d => d.other_first && d.shadow),
    ],
    "folded entries keep their kind and require a guard",
    folded,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested signatures", d => !List.is_empty(d.inside)),
      ("lists", d => !d.int_),
    ],
    "equality sees functions in a value through the recursive owner",
    recursive_comparison,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("module annotations", d => !d.other_first),
      ("type annotations", d => d.other_first),
    ],
    "a proof keeps its meaning when printed and when projected",
    proof_result,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested modules", d => !List.is_empty(d.inside)),
      ("width casts", d => d.shadow),
      ("casts through unknown", d => !d.shadow),
      ("lowercase owners", lowercase),
      ...aliases_used,
    ],
    "a quoted value has the same owner through a second name",
    proof_alias,
  ),
  law(
    ~quick=2,
    ~count=96,
    ~parts=3,
    ~more=aliases_used,
    "the shared name survives a chain of signature definitions",
    chain,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested signatures", d => !List.is_empty(d.inside)),
      ("equalities", d => d.other_first),
      ("type definitions", d => d.shadow || quoted_filling(d)),
      ("quoted types", quoted_filling),
    ],
    "a shared signature hole remembers its type arguments at a cast",
    instantiated_hole,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested signatures", d => !List.is_empty(d.inside)),
      ("annotations in patterns", d => d.other_first),
      ("recursive signatures", d => d.shadow),
    ],
    "a proposition in a signature receives the actual type argument",
    proof_argument,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested signatures", d => !List.is_empty(d.inside)),
      ("value disputes", d => d.other_first),
      (
        "branch joins",
        d =>
          switch (d.alias) {
          | Pair
          | Lift => true
          | _ => false
          },
      ),
    ],
    "only the definition is marked when a submodule disagrees",
    dispute_result,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested modules", d => !List.is_empty(d.inside)),
      ("comparisons in propositions", d => d.int_),
    ],
    "shadowing a module cannot identify two distinct propositions",
    proof_shadow,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~more=[
      ("shadowing after the pattern", d => d.shadow),
      ("module patterns", d => d.other_first),
    ],
    "a pending pattern respects the view through a second name",
    pending_selection,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested modules", d => !List.is_empty(d.inside)),
      ("module comparisons", d => d.shadow),
      ("captured casts", d => !d.shadow),
    ],
    "a quoted parameter denotes the argument of this call",
    proof_call,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested modules", d => !List.is_empty(d.inside)),
      ("second names", d => d.shadow),
      ("independent copies", d => !d.shadow),
    ],
    "a printed function preserves the propositions in its casts",
    printed_capture,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested signatures", d => !List.is_empty(d.inside)),
      ("list arguments", d => d.shadow),
      ("module comparisons", d => d.other_first),
    ],
    "folding a recursive type preserves the comparison of its arguments",
    proof_precision,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested signatures", d => !List.is_empty(d.inside)),
      ("module comparisons", d => d.other_first),
      ("captured readers", d => !d.other_first),
    ],
    "a shared signature hole remembers the values in scope",
    hole_environment,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested modules", d => !List.is_empty(d.inside)),
      ("paths with one spelling", d => d.other_first),
      ("renamed roots", d => !d.other_first),
      (
        "parameters",
        d =>
          switch (d.alias) {
          | Pair
          | Lift => true
          | _ => false
          },
      ),
    ],
    "alpha equivalence in a proposition extends to roots of type paths",
    quoted_binders,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested modules", d => !List.is_empty(d.inside)),
      ("parameters", d => d.other_first),
      ("shadowing within the proposition", d => d.shadow),
    ],
    "freshening a quoted binder preserves its local type paths",
    printed_local,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested signatures", d => !List.is_empty(d.inside)),
      ("tuple definitions", d => d.shadow),
      ("signature applications", d => d.other_first),
    ],
    "naming an intermediate type projection preserves the next selection",
    projected_prefix,
  ),
  law(
    ~quick=2,
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested paths", d => !List.is_empty(d.inside)),
      ("other owners with the same field", d => d.shadow),
      ("module bindings", d => d.other_first),
    ],
    "a proposition can still be read through its own exported type",
    proposition_member,
  ),
];

/* Two implementations of a two-element interface. Clients in the
   representation law use neither unknown types nor comparison through
   type variables (including library functions that compare). Both can
   expose the representation, as can printing a private value. Compare
   public observations and test the round trip through ? separately. */
module Abstract = {
  type representation =
    | Ints
    | Bools
    | Pairs
    | Functions;
  type context =
    | Call
    | PairLeft
    | PairRight
    | Ignore
    | Branch(bool)
    | Local;
  type example = {
    d: draw,
    repr: representation,
    table: (bool, bool),
    program: list(context),
  };

  let generate = {
    open Gen;
    let* d = gen;
    let* repr = oneof_list([Ints, Bools, Pairs, Functions]);
    let* table = pair(bool, bool);
    let+ program =
      list_size(
        int_range(0, 4),
        oneof_list([
          Call,
          Call,
          PairLeft,
          PairRight,
          Ignore,
          Branch(true),
          Branch(false),
          Local,
        ]),
      );
    {
      d,
      repr,
      table,
      program,
    };
  };

  let shrink = (e, yield) => {
    switch (e.program) {
    | [] => ()
    | [_, ...rest] =>
      yield({
        ...e,
        program: rest,
      })
    };
    shrink(e.d, d =>
      yield({
        ...e,
        d,
      })
    );
    if (Poly.(e.repr != Ints)) {
      yield({
        ...e,
        repr: Ints,
      });
    };
  };

  /* A polymorphic client and its independent denotation on the public
     indices 0 and 1. The client only chooses, transports, or calls. */
  let client = e => {
    let start = e.d.int_ ? ("x", false) : ("y", true);
    let (expr, index) =
      List.fold(e.program, ~init=start, ~f=((v, i), op) =>
        switch (op) {
        | Call => (fmt("k(%s)", v), i ? snd(e.table) : fst(e.table))
        | PairLeft => (fmt("(l=%s,r=y).l", v), i)
        | PairRight => (fmt("(l=x,r=%s).r", v), i)
        | Ignore => (fmt("(let _=%s in y)", v), true)
        | Branch(b) => (
            fmt("(if %s then %s else x)", Bool.to_string(b), v),
            b && i,
          )
        | Local => (fmt("(let u=%s in u)", v), i)
        }
      );
    ("typfun a -> fun (x:a,y:a,k:(a -> a)) -> " ++ expr, index);
  };

  let named = b => b ? "y" : "x";
  let number = b => b ? "1" : "0";
  let hidden = "{type T; let x:T; let y:T; let step:T -> T; let read:T -> Int}";
  let encoding = repr =>
    switch (repr) {
    | Ints => ("Int", "0", "1", "z")
    | Bools => ("Bool", "false", "true", "(if z then 1 else 0)")
    | Pairs => (
        "(k=Int,pad=Bool)",
        "(k=0,pad=false)",
        "(k=1,pad=true)",
        "z.k",
      )
    | Functions => (
        "Int -> Int",
        "(fun (n:Int) -> 0)",
        "(fun (n:Int) -> 1)",
        "z(0)",
      )
    };
  let implementation = (e, repr, swap) => {
    /* No dynamic casts in the implementation either. Swap the encodings
       and conjugate the transition table by the same permutation. */
    let (ty, a, b, inspect) = encoding(repr);
    let (x, y) = swap ? (b, a) : (a, b);
    let read = swap ? "1-" ++ inspect : inspect;
    fmt(
      "{type T=%s; let x:T=%s; let y:T=%s; let read(z:T)=%s; let step(z:T)=if read(z)<1 then %s else %s}",
      ty,
      x,
      y,
      read,
      named(fst(e.table)),
      named(snd(e.table)),
    );
  };

  let scope = (e, repr, swap) =>
    fmt(
      "type Id=%s in module A:Id=%s in ",
      hidden,
      implementation(e, repr, swap),
    );

  let closed = source => {
    if (String.contains(source, '?')) {
      fail(source, "the hiding law excludes unknowns");
    };
    let c = clean(source);
    /* Even with no written ?, fun y -> y can have an unknown
       domain. Inspect the inferred types before runtime erasure. */
    Id.Map.iter(c.infos, ~f=(info: Info.t) =>
      switch (info) {
      | InfoExp({ elab_syn_ty: ty, _ })
      | InfoPat({ ty, _ }) when Typ.has_unknown(ty) =>
        fail(source, "unknown in the inferred type " ++ Typ.pretty_print(ty))
      | _ => ()
      }
    );
    c;
  };

  let page = v =>
    Haz3lcore.ExpToSegment.(
      exp_to_segment(
        ~ctx=in_scope_everywhere,
        ~settings=Settings.of_core(~inline=true, CoreSettings.on),
        v,
      )
    )
    |> Haz3lcore.Printer.of_segment(~holes="?")
    |> Test_ModuleDesign.on_one_line;

  let public_observation = (c: checked, expected) => {
    let source = c.source;
    let ty = Eval.elaborated_type(c.infos, c.exp);
    if (!
          Typ.equal_up_to_aliases(
            Builtins.ctx_init(Some(Int)),
            ty,
            Typ.fresh_atom(Int),
          )) {
      fail(source, "public observation has type " ++ Typ.pretty_print(ty));
    };
    let result = Eval.evaluate(c.elab);
    expect(
      source,
      "public observation",
      expected,
      Eval.printed_with_ascriptions(result) |> Test_ModuleDesign.on_one_line,
    );
    expect(source, "page", expected, page(result));
  };
  let public_result = (source, expected) =>
    public_observation(closed(source), expected);

  let reject = source => {
    let c = check(source);
    if (List.is_empty(c.errors)) {
      fail(source, "accepted an ill-typed client");
    };
    c;
  };

  /* Read every member selected by this client at its own use site.
     An inaccessible name, or only a concrete name, cannot stand for
     the member. Compare the spellings across implementations too. */
  let client_types = c => {
    let names =
      Id.Map.data(c.infos)
      |> List.filter_map(~f=(info: Info.t) =>
           switch (info) {
           | InfoExp({
               user_term:
                 {
                   term:
                     Dot(
                       _,
                       {
                         term: Label(("x" | "y" | "read" | "step") as l),
                         _,
                       },
                     ),
                   _,
                 },
               ctx,
               syn_ty,
               _,
             }) =>
             let text = inspect(ctx, syn_ty);
             reads(c.source, ctx, syn_ty, text);
             if (!word(text, "T")) {
               fail(
                 c.source,
                 "the inspector hid the name of " ++ l ++ " in " ++ text,
               );
             };
             Some(l ++ " " ++ text);
           | _ => None
           }
         )
      |> List.dedup_and_sort(~compare=String.compare);
    if (List.length(names) != 4) {
      fail(
        c.source,
        "missing member inspections: " ++ String.concat(~sep=", ", names),
      );
    };
    String.concat(~sep="\n", names);
  };

  let observed = (e, repr, swap) => {
    let (body, i) = client(e);
    let selected =
      by(e.d, "A", b => fmt("%s.read(p@<%s.T>(A.x,%s.y,A.step))", b, b, b));
    let pre = scope(e, repr, swap);
    let c = closed(pre ++ fmt("let p=%s in %s", body, selected));
    public_observation(c, number(i));
    read_mismatch("A.T", pre ++ "(A.x:String)");
    client_types(c);
  };

  let equivalent = e => {
    let before = observed(e, Ints, false);
    let after = observed(e, e.repr, true);
    expect(print(e.d), "client types", before, after);
  };

  /* Raw values are allowed to differ. A module returning only type
     declarations has none, so no part of its page may give away
     the private instance of the equation. */
  let published = e => {
    let show = repr => {
      let (ty, _, _, _) = encoding(repr);
      let outer = fmt("type T=%s", ty);
      let equation = fmt("type V=[%s]", ty);
      let select = body => e.d.int_ ? "module B={" ++ body ++ "}" : body;
      let source =
        fmt(
          "module A:{type T;%s}={%s;%s} in A",
          e.d.int_ ? "module B:{type V=[T]}" : "type V=[T]",
          outer,
          select(equation),
        );
      let c = closed(source);
      page(Eval.evaluate(c.elab));
    };
    let expected =
      e.d.int_
        ? "{ type T = ?; module B = { type V = [?] } }"
        : "{ type T = ?; type V = [T] }";
    expect(print(e.d), "manifest equation", expected, show(e.repr));
  };

  /* For a map h of the two indices, transport both the arguments and
     the callback. k' (h i) = h (k i) is well-defined even if h is
     constant. A bijection alone cannot test invariance under identifying
     inputs, since it preserves the result of comparing them. */
  let parametric = e => {
    let (body, i) = client(e);
    let run = h => {
      let n = b => number(h(b));
      let f =
        fmt(
          "fun (z:Int) -> case z | %s => %s | _ => %s end",
          n(false),
          n(fst(e.table)),
          n(snd(e.table)),
        );
      public_result(
        fmt(
          "let p=%s in let f=%s in p@<Int>(%s,%s,f)",
          body,
          f,
          n(false),
          n(true),
        ),
        n(i),
      );
    };
    run(Fn.id);
    run(b => !b);
    run(_ => e.d.shadow);
  };

  let saved = e => {
    let d = e.d;
    let name = d.other_first ? "Shape" : "T";
    let rename = s => String.substr_replace_all(s, ~pattern="T", ~with_=name);
    let at = path(d, "Shape");
    let sel = at ++ "." ++ name;
    let pre =
      fmt(
        "module A:%s=%s in module Shape=%s in let original:%s=%s.x in type Shape=%s in ",
        rename(hidden),
        rename(implementation(e, e.repr, d.shadow)),
        wrap(d, ~declared=false, "A"),
        sel,
        at,
        sel,
      );
    let rhs =
      by(d, at, b =>
        fmt(
          "let it:%s.%s=(original:%s) in %s.read((it:Shape))",
          b,
          name,
          sel,
          b,
        )
      );
    let c = closed(pre ++ rhs);
    let (ctx, ty) = at_it(c);
    let text = inspect(ctx, ty);
    reads(c.source, ctx, ty, text);
    if (Typ.has_unknown(ty)
        || !Typ.equal_up_to_aliases(ctx, ty, Show.read(ctx, sel))) {
      fail(
        c.source,
        fmt(
          "lost the hidden owner of %s, expected %s, got %s",
          text,
          sel,
          Typ.pretty_print(ty),
        ),
      );
    };
    expect(c.source, "read through a second name", "0", value(c));
  };

  /* A second name survives within Q even when both original owners
     have been shadowed. The two fields may share their signature,
     never their abstract type. */
  let survivor = e => {
    let d = e.d;
    let i = "module I=" ++ wrap(d, ~declared=false, "A");
    let j = "module J=" ++ wrap(d, ~declared=false, "B");
    let bundle = d.other_first ? i ++ "; " ++ j : j ++ "; " ++ i;
    let pre =
      scope(e, e.repr, false)
      ++ fmt(
           "module B:Id=%s in let saved=B.x in module Q={%s} in module A={} in module B={} in let it=saved in ",
           implementation(e, e.repr, true),
           bundle,
         );
    let right = path(d, "Q.J");
    let wrong = path(d, "Q.I");
    let use = root => pre ++ fmt("%s.read(it)", root);
    let c = closed(use(right));
    let (ctx, ty) = at_it(c);
    reads(c.source, ctx, ty, inspect(ctx, ty));
    if (!Typ.equal_up_to_aliases(ctx, ty, Show.read(ctx, right ++ ".T"))) {
      fail(c.source, "the surviving name has another owner");
    };
    expect(c.source, "result through a nested alias", "0", value(c));
    ignore(reject(use(wrong)));
  };

  /* A later binding does not rename an earlier owner. Only the
     members actually exported by this module can carry it out. */
  let shadowed_member = e => {
    let pre = scope(e, e.repr, false);
    let (keyword, name) = e.d.int_ ? ("let", "l") : ("module", "L");
    let first = fmt("%s %s:Id=A", keyword, name);
    let last = fmt("%s %s=%s", keyword, name, e.d.shadow ? "A" : "{}");
    let value = "let v=" ++ name ++ ".x";
    let bundle = members =>
      pre ++ "module Q={" ++ first ++ ";" ++ members ++ ";" ++ last ++ "} in ";
    let lost = bundle(value) ++ "Q.v";
    marked(lost, "expected an escaping hidden owner", text =>
      word(text, name) && String.is_substring(text, ~substring="hidden")
    );
    let save = "module I=" ++ name;
    let both = e.d.other_first ? save ++ ";" ++ value : value ++ ";" ++ save;
    public_result(bundle(both) ++ "Q.I.read(Q.v)", "0");
    /* A name used only by a discarded argument needs no owner. */
    let box = e.d.int_ ? "type Box(a)=Int" : "type Box(a)=a";
    let v = fmt("let v=(%s:Box(%s.T))", e.d.int_ ? "1" : name ++ ".x", name);
    let use = bundle(box ++ ";" ++ v) ++ "Q.v";
    if (e.d.int_) {
      public_result(use ++ "+1", "2");
    } else {
      ignore(reject(use));
    };
    /* The same applies to a member projected from a larger type.
       Selecting the other member really does need the owner. */
    let local = keyword ++ " " ++ name ++ ":Id=A in ";
    let (shown, hidden) =
      e.d.shadow
        ? ("(a=Int,b=" ++ name ++ ".T)..a", "(a=Int,b=" ++ name ++ ".T)..b")
        : (
          "{type K=Int; type U=" ++ name ++ ".T}..K",
          "{type K=Int; type U=" ++ name ++ ".T}..U",
        );
    let leave = (v, t) => pre ++ fmt("let x=(%s(%s:%s)) in x", local, v, t);
    public_result(leave("1", shown), "1");
    ignore(reject(leave(name ++ ".x", hidden)));
  };

  /* Replacing an alias by the path it names on the inside of a seal
     cannot affect which equations hold. The seal still gives a fresh
     owner to the client. */
  let sealed_alias = e => {
    let pre = scope(e, e.repr, false);
    let (def, decl, use) =
      e.d.int_ ? ("type V=A.T;", "type V=I.T;", "V") : ("", "", "I.T");
    let field = e.d.shadow ? "A.x" : "I.x";
    let body = fmt("{module I=A; %s let v=%s}", def, field);
    let view = fmt("{module I:Id; %s let v:%s}", decl, use);
    let client =
      pre
      ++ (e.d.other_first ? "module M=" ++ body ++ " in " : "")
      ++ fmt("module Q:%s=%s in ", view, e.d.other_first ? "M" : body);
    public_result(client ++ "Q.I.read(Q.v)", "0");
    ignore(reject(client ++ "A.read(Q.v)"));
  };

  /* Naming a hidden family supplies exactly its own type function.
     Check both forms of the sharing equation at a written signature
     and at a function call, including a path through submodules. */
  let sharing = e => {
    let d = e.d;
    let (params, args) = d.int_ ? ("a", "Int") : ("a,b", "Int,Bool");
    let form = "F(" ++ params ++ ")";
    let view = equation =>
      wrap(
        d,
        ~declared=true,
        fmt(
          "{type %s; let x:F(%s); let read:F(%s) -> Int}",
          equation,
          args,
          args,
        ),
      );
    let body =
      wrap(
        d,
        ~declared=false,
        fmt("{type %s=a;let x=5;let read(x:Int)=x}", form),
      );
    let source = path(d, "A");
    let equation =
      d.shadow ? fmt("%s=%s.%s", form, source, form) : "F=" ++ source ++ ".F";
    let pre = fmt("module A:%s=%s in ", view(form), body);
    let client = name =>
      d.other_first
        ? fmt(
            "module B:%s=%s in %s.read(%s.x)",
            view(equation),
            name,
            path(d, "B"),
            source,
          )
        : fmt(
            "let f(b:%s)=%s.read(%s.x) in f(%s)",
            view(equation),
            source,
            path(d, "b"),
            name,
          );
    public_result(pre ++ client("A"), "5");
    ignore(
      reject(pre ++ fmt("module C:%s=A in ", view(form)) ++ client("C")),
    );
  };

  let fresh = e => {
    let pre = scope(e, e.repr, false);
    let other = e.d.other_first ? "A" : implementation(e, e.repr, false);
    let both = pre ++ "module B:Id=" ++ other ++ " in ";
    public_result(both ++ "B.read(B.x)", "0");
    ignore(reject(both ++ "B.read(A.x)"));
    ignore(reject(both ++ "A.read(B.x)"));
    /* Move the annotation from the field to the enclosing tuple.
       Each signature still seals its own component, including when
       that field was lifted or reached by a label. */
    let (binding, other) =
      switch (e.d.alias) {
      | Direct => ("let (m:Id,_)= (A,1) in ", "A")
      | Parens => ("let (m,_) : (Id,Int) = (A,1) in ", "A")
      | Lift => ("let (a=m) : (a=Id) = A in ", "A")
      | Block => ("let (a=m,b=_) : (b=Int,a=Id) = (a=A,b=1) in ", "A")
      | Pair => ("let (m,n) : (Id,Id) = (A,A) in ", "n")
      | Match => ("case (A,1) | (m,_) : (Id,Int) => ", "A")
      };
    let use = owner =>
      pre
      ++ binding
      ++ fmt("m.read(%s.x)", owner)
      ++ (Poly.(e.d.alias == Match) ? " end" : "");
    ignore(reject(use(other)));
    public_result(use("m"), "0");
    /* A second name only carries the types that can still be
       selected through it. Try both orders of two names, and a
       selection below the module which is being narrowed. */
    let (local, owner) =
      e.d.shadow ? (pre ++ "module M={module I=A} in ", "M.I") : (pre, "A");
    let m = e.d.shadow ? "M" : "A";
    let kept = "module C=" ++ m;
    let dropped = "module B=(" ++ m ++ ":{})";
    let bundle = names =>
      fmt("module Q=(%s{%s;let v=%s.x}) in ", local, names, owner);
    marked(
      bundle(dropped) ++ "Q.v",
      "the only surviving name has lost the hidden member",
      text =>
      String.is_substring(text, ~substring="hidden")
    );
    let names =
      e.d.other_first ? dropped ++ ";" ++ kept : kept ++ ";" ++ dropped;
    let caller = e.d.shadow ? "Q.C.I" : "Q.C";
    public_result(bundle(names) ++ caller ++ ".read(Q.v)", "0");
    let escaped = "let z=(" ++ pre ++ "A.x) in z";
    ignore(reject(escaped));
    /* The type of the result can be learned in the body, even when
       the recursive binding left that entry unannotated. */
    let fix = body =>
      pre ++ fmt("let (_,g)=fix (m:Id,f) -> (A,fun () -> %s) in g()+1", body);
    let x = e.d.int_ ? "m.x" : "m.step(m.y)";
    marked(fix(x), "missing hidden owner of the recursive result", text =>
      String.is_substring(text, ~substring="m.T is hidden")
    );
    ignore(clean(fix("m.read(" ++ x ++ ")")));
    /* These exports read only A. A usable path to its hidden type
       must survive in both orders, without moving either evaluation. */
    let owner = "module B=" ++ wrap(e.d, ~declared=false, "A");
    let field = "let v=A.x";
    let see = path(e.d, "Q.B") ++ ".read(Q.v)";
    List.iter(
      [(owner, field), (field, owner)],
      ~f=((first, last)) => {
        let bundle = fmt("{%s; %s}", first, last);
        let result =
          switch (e.d.alias) {
          | Direct => bundle
          | Parens => "(" ++ bundle ++ ")"
          | Block => fmt("module R=%s in R", bundle)
          | Lift => fmt("let r=%s in r", bundle)
          | Pair => fmt("if true then %s else %s", bundle, bundle)
          | Match =>
            fmt("case true | true => %s | false => %s end", bundle, bundle)
          };
        public_result(fmt("module Q=(%s%s) in %s", pre, result, see), "0");
      },
    );
  };

  /* The signature declares V in terms of T. Inside, V can be written
     with the chosen representation. Outside it must be usable as the
     same expression of A.T in both directions, with T still hidden. */
  let dependent = e => {
    let (t, x, _, _) = encoding(e.repr);
    let wrap = s => e.d.int_ ? s : "[" ++ s ++ "]";
    let view = fmt("{type T; type V=%s; let x:T; let n:Int}", wrap("T"));
    /* Replacing a forbidden dependent parameter by a visible
       equation for it must still mark the written annotation. */
    let (prefix, binding, root) =
      e.d.shadow
        ? ("let mk:Int -> C=fun _ -> A in ", "k:Int", "mk(k)")
        : ("", "a:C", "a");
    let annotated = root ++ ".V";
    let binder = fmt("(%s, b:%s)", binding, annotated);
    let fn =
      e.d.other_first
        ? "fun " ++ binder ++ " -> b"
        : "fix " ++ binder ++ " -> (" ++ (e.d.shadow ? "0" : "a") ++ ", b)";
    let program = (v, body) => {
      let (tdef, vdef) = ("type T=" ++ t, "type V=" ++ wrap(v));
      let defs = e.d.other_first ? vdef ++ "; " ++ tdef : tdef ++ "; " ++ vdef;
      let m = fmt("{%s;let x:T=%s;let n=1}", defs, x);
      switch (e.d.alias) {
      | Direct
      | Parens => fmt("module A:%s=%s in %s", view, m, body)
      | Block
      | Pair => fmt("module M=%s in module A:%s=M in %s", m, view, body)
      | Match
      | Lift => fmt("module M=%s in module A=(M:%s) in %s", m, view, body)
      };
    };
    /* A forward reference in the implementation would be unbound. */
    let rhs = e.d.shadow || e.d.other_first ? t : "T";
    let see =
      fmt("let v:A.V=%s in let _=(v:%s) in A.n", wrap("A.x"), wrap("A.T"));
    marked(
      ~at=
        fun
        | Info.InfoTyp({ user_term, _ }) =>
          String.equal(Typ.pretty_print(user_term), annotated)
        | _ => false,
      "type C=" ++ view ++ " in " ++ program(rhs, prefix ++ fn),
      "the hidden owner must be marked at " ++ annotated,
      text =>
      String.is_substring(text, ~substring="hidden")
    );
    public_result(program(rhs, see), "1");
    ignore(reject(program(rhs, fmt("let v:A.V=%s in 1", wrap(x)))));
    let wrong = Poly.(e.repr == Ints) ? "Bool" : "Int";
    marked(program(wrong, "1"), "expected a mismatch on V", text =>
      word(text, "V")
    );
  };

  /* Both directions of dependency across a submodule. A manifest
     sibling can name a hidden type in the submodule, or a member
     in the submodule can depend on the enclosing hidden type. */
  let nested = e => {
    let (t, x, _, _) = encoding(e.repr);
    let b = e.d.int_ ? "Id" : hidden;
    let pre =
      fmt(
        "type Id=%s in type R={module B:%s;type V=B.T;let start:V;let f:V -> Int} in ",
        hidden,
        b,
      );
    let inner =
      fmt(
        "module B%s=%s",
        e.d.shadow ? ":Id" : "",
        implementation(e, e.repr, false),
      );
    let source = (v, body) => {
      let m =
        fmt("{%s;type V=%s;let start=B.x;let f(z:V)=B.read(z)}", inner, v);
      pre
      ++ (
        e.d.other_first
          ? fmt("module P=%s in module A:R=P in ", m)
          : fmt("module A:R=%s in ", m)
      )
      ++ body;
    };
    let v = e.d.shadow || e.d.int_ ? "B.T" : t;
    public_result(source(v, "A.f((A.B.x:A.V))"), "0");
    public_result(source(v, "A.B.read((A.start:A.B.T))"), "0");
    ignore(reject(source(v, fmt("A.f(%s)", x))));
    marked(pre ++ "fun(x:R..V) -> x", "a hidden type in a sibling", text =>
      String.is_substring(text, ~substring="B.T")
    );
    let other = "type R={type T;module B:{type U=T;type W=Int}} in ";
    public_result(other ++ "(1:R..B..W)", "1");
    List.iter(["R..B..U", "R..B"], ~f=ty =>
      marked(
        other ++ fmt("fun(x:%s) -> x", ty),
        "a hidden type in an enclosing module",
        text =>
        word(text, "T")
      )
    );
  };

  /* Equality is forbidden by the type, including under a constructor.
     The concrete control rules out a parser or shape error. */
  let compare = (d, ty, x, y) => {
    let wrap = v =>
      switch (d.alias) {
      | Direct => v
      | Pair => fmt("(%s,1)", v)
      | Lift => fmt("(item=%s)", v)
      | Block => fmt("[%s]", v)
      | Match => fmt("(Pack(%s):Box(%s))", v, ty)
      | Parens => fmt("{let item=%s}", v)
      };
    fmt("%s %s %s", wrap(x), d.other_first ? "==" : "!=", wrap(y));
  };
  let with_box = "type Box(t)= + Pack(t) in ";
  let forbidden = source =>
    equality_error(
      source,
      text => {
        let t = String.lowercase(text);
        let says = sub => String.is_substring(t, ~substring=sub);
        (says("compar") || says("equal"))
        && (says("function") || says("operation"))
        && (says("module") || word(text, "A"));
      },
    );

  let equality = e => {
    let test = (ty, v) => compare(e.d, ty, v, v);
    ignore(closed(with_box ++ test("Int", "1")));
    let pre = scope(e, e.repr, false);
    forbidden(with_box ++ pre ++ test("A.T", "A.x"));
    /* A module comparison can inspect a manifest equation even if it
       has no value members. A.T is hidden even under a binder. */
    let equation = t =>
      switch (e.d.alias) {
      | Direct => "type U=" ++ t
      | Block => fmt("type U=[%s]", t)
      | Pair => fmt("type U(b)=(b,%s)", t)
      | Match => fmt("type U={type V=%s}", t)
      | Lift => fmt("type U=poly b -> b -> %s", t)
      | Parens => fmt("type U=(%s,Int)", t)
      };
    let at = t =>
      fmt(
        /* Keep the module's brace separate from the two signatures.
           Three adjacent braces close an indication. */
        "let v={ %s } in v %s v",
        equation(t),
        e.d.other_first ? "==" : "!=",
      );
    ignore(closed(at("Int")));
    /* An abstract binder in a signature is local to that equation.
       A reference there to the representation of A still escapes. */
    ignore(closed(at("{type T;let x:T}")));
    forbidden(pre ++ at("{type T;let x:A.T}"));
    forbidden(pre ++ at("A.T"));
  };

  /* Check depth separately. A bad message for a shallow carrier must
     not hide a missing check for one behind type abbreviations. */
  let deep_equality = e => {
    let width = e.d.int_ ? 16 : 17;
    let layers = String.make(width, '[') ++ "a" ++ String.make(width, ']');
    let depth = 17 + List.length(e.d.inside);
    let uses = String.concat(List.init(depth, ~f=_ => "D("));
    let op = e.d.other_first ? "==" : "!=";
    let source = (pre, base) =>
      fmt(
        "type D(a)=%s in %sfun (x:%s%s%s) -> x %s x",
        layers,
        pre,
        uses,
        base,
        String.make(depth, ')'),
        op,
      );
    ignore(closed(source("", "Int")));
    forbidden(source("module A:{type T}={type T=Int} in ", "A.T"));
  };

  /* The member's owner is also an operand. Opening {type T;let x:T}
     without a module path must not turn T into a comparable unknown.
     Both choices for x implement the same observable interface. */
  let packages = e => {
    let source = (definition, v) =>
      with_box
      ++ fmt(
           "type S={type T%s;let x:T} in module A:S={type T=Int;let x=0} in module B:S={type T=Int;let x=%s} in ",
           definition,
           v,
         )
      ++ compare(e.d, "S", "A", "B");
    ignore(closed(source("=Int", "1")));
    List.iter(["0", "1"], ~f=v => forbidden(source("", v)));
    /* Even when no value mentions T, comparing run-time manifest
       evidence could distinguish an Int seal from a Bool seal. */
    let no_value =
      with_box
      ++ "type S={type T} in module A:S={type T=Int} in module B:S={type T=Bool} in "
      ++ compare(e.d, "S", "A", "B");
    forbidden(no_value);
  };

  /* Only the selected definition and its dependencies need to be
     concrete. An unrelated abstract member does not close the view. */
  let abstract_projection = e => {
    let d = e.d;
    let sig_ =
      subviews(d, fmt("{type A;type T=[A];type U=%s;type V=U}", ground(d)));
    let pre = fmt("type S=%s in ", sig_);
    let at = from_type(d, "S");
    let good = pre ++ fmt("(%s:%sV)", witness(d), at);
    expect(
      good,
      "independent visible member",
      witness(d),
      value(closed(good)),
    );
    List.iter(
      ["A", "T"],
      ~f=name => {
        let source = pre ++ fmt("fun (x:%s%s) -> 1", at, name);
        marked(source, "expected a diagnostic naming the hidden A", text =>
          word(text, "A")
          && List.exists(["hid", "abstract"], ~f=sub =>
               String.is_substring(String.lowercase(text), ~substring=sub)
             )
        );
      },
    );
  };

  /* Even though this program passes through ?, the round trip must
     succeed. Demand the same progress as for a complete program,
     both after evaluation and at the end of stepping. */
  let progress = source => {
    let c = clean(source);
    let ty = Typ.fresh_atom(Int);
    let finished = (where, result) => {
      switch (
        Test_TypeSafety.(
          final(~complete=true, c.infos, result)
          &&& has_type(~complete=true, result, ty)
        )
      ) {
      | Holds => ()
      | Fails({ why, _ }) => fail(c.source, where ++ " " ++ why)
      };
      expect(c.source, where, "0", Eval.printed_with_ascriptions(result));
    };
    let (result, state) =
      Evaluator.evaluate(
        ~eval_info=
          Eval.eval_info_with_probes(
            {
              all: true,
              own: [],
            },
            c.exp,
            c.infos,
          ),
        ~env=Builtins.env_init,
        c.elab,
      );
    switch (
      Test_TypeSafety.nothing_stuck_inside(~complete=true, c.infos, state)
    ) {
    | Holds => ()
    | Fails({ why, _ }) => fail(c.source, why)
    };
    finished("evaluator", result);
    let rec steps = (fuel, term) => {
      if (fuel == 0) {
        fail(c.source, "round trip took over 300 steps");
      };
      switch (Eval.single_step(term)) {
      | Some(next) => steps(fuel - 1, next)
      | None => finished("stepper", term)
      };
    };
    steps(300, c.elab);
  };

  let round_trip = e => {
    let rhs = by(e.d, "A", b => fmt("A.read(((A.x:?):%s.T))", b));
    let pre = scope(e, e.repr, e.d.shadow);
    progress(pre ++ rhs);
    progress(
      pre
      ++ "type R={module B:Id;type V=B.T;let f:V -> Int} in "
      ++ "module P:R={module B=A;type V=B.T;let f(z:V)=B.read(z)} in "
      ++ "module Q:R=(P:?) in Q.f(((Q.B.x:?):Q.V))",
    );
  };

  /* The surface form introduces exactly the same binders as an explicit
     type abstraction and function. The body reads its module parameter
     at a path, through an optional outer binder of the same spelling. */
  let short_visible = e => {
    let d = e.d;
    let member = fmt("{type T=%s;let x:T=%s}", ground(d), witness(d));
    let sig_ = wrap(d, ~declared=true, "{type T=a;let x:T}");
    let input = wrap(d, ~declared=false, member);
    let rival = d.shadow ? "module X={let x=2} in " : "";
    let pre = fmt("type K(a)=%s in module A=%s in %s", sig_, input, rival);
    let output = x =>
      wrap(d, ~declared=false, fmt("{type T=a;let x:T=%s.x}", path(d, x)));
    let short = fmt("module Make@<a>(X:K(a)):K(a)=%s", output("X"));
    let long =
      fmt(
        "let make:poly a -> K(a) -> K(a)=typfun a -> fun arg -> %s",
        output("arg"),
      );
    let check_maker = (definition, fn) => {
      let (def, name) =
        d.other_first
          ? (fmt("module Q={%s } in ", definition), "Q." ++ fn)
          : (definition ++ " in ", fn);
      let at = t =>
        pre
        ++ def
        ++ fmt("let it=%s.x in it", path(d, fmt("%s@<%s>(A)", name, t)));
      let c = closed(at(ground(d)));
      let (ctx, ty) = at_it(c);
      if (!Typ.equal_up_to_aliases(ctx, ty, Show.read(ctx, ground(d)))) {
        fail(c.source, "unexpected result " ++ inspect(ctx, ty));
      };
      expect(c.source, "read through a parameter", witness(d), value(c));
      ignore(reject(at(opposite(d))));
    };
    check_maker(long, "make");
    check_maker(short, "Make");
  };

  /* The recursive name may stand for arbitrarily many different
     owners. Their manifest paths agree, their hidden paths do not. */
  let recursive_sibling = e => {
    let d = e.d;
    let (binder, self, root) =
      d.int_ ? ("R(a)", "R([a])", "R(Int)") : ("R", "R", "R");
    let path =
      String.concat(List.init(1 + List.length(d.inside), ~f=_ => "Self."));
    let pre =
      fmt(
        "type %s={module Self:%s;%s type T;type U=Int;type P=%sU;type V=%sT;let x:V} in ",
        binder,
        self,
        d.shadow ? "type Self=Bool;" : "",
        path,
        path,
      );
    let client = body => pre ++ fmt("fun (m:%s) -> %s", root, body);
    let assign = ty => client(fmt("let y:%s=m.x in 1", ty));
    ignore(closed(assign("m." ++ path ++ "T")));
    ignore(reject(assign(d.other_first ? "m.T" : "Int")));
    public_result(pre ++ fmt("(1:%s..P)", root), "1");
    marked(
      pre ++ fmt("fun (x:%s..V) -> x", root),
      "missing hidden member of the recursive sibling",
      text =>
      String.is_substring(text, ~substring=path ++ "T")
    );
    let pair = (x, y) =>
      d.other_first ? fmt("(%s,%s)", x, y) : fmt("(%s,%s)", y, x);
    let folded = body =>
      fmt(
        "type R={type T;module Self:R;type V=%s;let x:V} in fun (m:R) -> module B=m in let y:%s=m.x in 1",
        pair("T", "[" ++ path ++ "V]"),
        body,
      );
    ignore(closed(folded(pair("B.T", "[B." ++ path ++ "V]"))));
    ignore(reject(folded("B.Self.V")));
    ignore(reject(folded(pair("Int", "[B." ++ path ++ "V]"))));
  };

  /* A recursive module is still owned by the whole expression
     naming it, including its maker, argument and enclosing module. */
  let recursive_result = e => {
    let d = e.d;
    let (binder, self, stream) =
      d.int_ ? ("R(a)", "R(a)", "R(Int)") : ("R", "R", "R");
    let pre =
      fmt(
        "type %s={type T;let v:T;let rd:T -> Int;let next:() -> %s} in ",
        binder,
        self,
      );
    let make =
      fmt(
        "let f:Int -> %s=fun (n:Int) -> {type T=Int;let v=n;let rd(x:Int)=x;let next()=f(n+1)} in ",
        stream,
      );
    let other =
      fmt(
        "let g:Int -> %s=fun (n:Int) -> {type T=Bool;let v=true;let rd(b:Bool)=if b then 1 else 0;let next()=g(n+1)} in ",
        stream,
      );
    let (prefix, f, g) =
      d.shadow
        ? (
          pre ++ make ++ other ++ "module Q={let a=f;let b=g} in ",
          "Q.a",
          "Q.b",
        )
        : (pre ++ make ++ other, "f", "g");
    let client = from =>
      prefix
      ++ fmt("let m=%s(1) in let x:%s(1).T=m.v in %s.rd(x)", f, f, from);
    public_result(client(f ++ "(1)"), "1");
    ignore(reject(client(d.other_first ? f ++ "(2)" : g ++ "(1)")));
    let package =
      prefix
      ++ fmt(
           "type Box={module S:%s} in module A:Box={module S=%s(1)} in ",
           stream,
           f,
         );
    public_result(package ++ "module B=A in B.S.rd(A.S.v)", "1");
    ignore(reject(package ++ "module B:Box=A in B.S.rd(A.S.v)"));
  };

  /* A name for the whole call carries the result on its own. If
     only part has a name, every other root still needs one. */
  let carried_call = e => {
    let d = e.d;
    let pre = fmt("type S=%s in type Key={let n:Int} in ", hidden);
    let mk =
      fmt(
        "let f:Key -> S=fun (key:Key) -> %s in ",
        implementation(e, e.repr, false),
      );
    let key = "module A={let n=1} in ";
    let saved_maker = "let make=f";
    let saved_key = "module K=A";
    let (before, inside, part) =
      d.int_ ? (mk, key, saved_maker) : (key, mk, saved_key);
    let package = (before, inside, kept) => {
      let k = "let k=f(A).x";
      let members = d.other_first ? k ++ ";" ++ kept : kept ++ ";" ++ k;
      pre ++ fmt("%slet p=(%s{%s}) in ", before, inside, members);
    };
    let lost = package(before, inside, part) ++ "p.k + 1";
    marked(lost, "expected the unavailable root of f(A)", text =>
      word(text, d.int_ ? "A" : "f")
      && String.is_substring(text, ~substring="hidden")
    );
    /* Make the call through the member itself. Its type then
       mentions both a sibling and a local binder outside the result. */
    let maker = d.shadow ? "f" : "make";
    let call = maker ++ "(A)";
    let sibling = extra =>
      pre
      ++ mk
      ++ fmt("let p=(%s{let %s=f;let k=%s.x%s}) in ", key, maker, call, extra);
    marked(sibling("") ++ "p.k + 1", "the sibling maker still needs A", text =>
      word(text, "A") && String.is_substring(text, ~substring="hidden")
    );
    let result = d.other_first ? call : "f(A)";
    public_result(sibling(";module C=" ++ result) ++ "p.C.read(p.k)", "0");
    /* Identical relative names in two signatures have different
       declarations. Neither can supply the other's missing owner. */
    let parts =
      fmt(
        "%s%slet h:Key -> S=fun (key:Key) -> %s in let p=(%s{module P={let g=f;let k=g(A).x};module Q={let g=h;let k=g(A).x};module F=f(A);module H=h(A)}) in ",
        pre,
        mk,
        implementation(e, e.repr, true),
        key,
      );
    let v = d.int_ ? "p.P.k" : "p.Q.k";
    let reader = same => Bool.equal(same, d.int_) ? "p.F" : "p.H";
    let read = same => parts ++ fmt("%s.read(%s)", reader(same), v);
    public_result(read(true), "0");
    ignore(reject(read(false)));
    let (kept, path) =
      d.shadow
        ? ("module C=f(A)", "p.C")
        : (saved_maker ++ ";" ++ saved_key, "p.make(p.K)");
    public_result(package("", mk ++ key, kept) ++ path ++ ".read(p.k)", "0");
    let dropped = "module Short=(A:{})";
    ignore(reject(package(mk, key, dropped) ++ "p.k"));
    public_result(
      package(mk, key, dropped ++ ";" ++ saved_key) ++ "f(p.K).read(p.k)",
      "0",
    );
  };

  /* Inside a signature a sibling's call can determine a member's
     type, by an equation or by the identity of that very call. */
  let sibling_call = e => {
    let d = e.d;
    let (shape, body) =
      d.int_
        ? (
          "{type T=Int;let x:T;let read:T -> Int}",
          "{type T=Int;let x=0;let read(n:Int)=n}",
        )
        : (hidden, implementation(e, e.repr, false));
    let (declaration, maker, path) =
      d.shadow
        ? (
          "module P:{let mk:Int -> Id}",
          "module P={let mk(n:Int):Id=" ++ body ++ "}",
          "P.mk",
        )
        : ("let mk:Int -> Id", "let mk(n:Int):Id=" ++ body, "mk");
    let source = path ++ "(1)";
    let (alias, field) =
      d.other_first
        ? (fmt("type U=%s.T; ", source), "U") : ("", source ++ ".T");
    let client = value =>
      fmt(
        "type Id=%s in type S={%s; %slet v:%s} in module M:S={%s; %slet v=%s} in M.%s.read(M.v)",
        shape,
        declaration,
        alias,
        field,
        maker,
        alias,
        value,
        source,
      );
    public_result(client(source ++ ".x"), "0");
    if (d.int_) {
      public_result(client("0"), "0");
      ignore(reject(client("true")));
    } else {
      ignore(reject(client("42")));
      ignore(reject(client(path ++ "(2).x")));
    };
  };

  /* Constants have paths too. A let naming a constant and the literal
     itself denote the same argument. */
  let constants = e => {
    let n = e.d.int_ ? "1" : "0";
    let second = e.d.other_first ? "key" : n;
    let pre =
      fmt(
        "type Id=%s in let make:Int -> Id=fun (arg:Int) -> %s in let key=%s in let m=make(%s) in ",
        hidden,
        implementation(e, e.repr, e.d.shadow),
        n,
        n,
      );
    let call = arg =>
      pre ++ fmt("let other=make(%s) in other.read((m.x:make(%s).T))", arg, n);
    public_result(call(second), "0");
    ignore(reject(call(e.d.int_ ? "0" : "1")));
    /* A path records the number passed. Its spelling can lose the
       surrounding use and an alias while the argument stays a Float. */
    let source =
      fmt(
        "type Id=%s in let make(k:Float):Id=%s in let it=(use Float in let key=%s in make(%s).x) in make(%s.0).read((it:make(%s).T))",
        hidden,
        implementation(e, e.repr, e.d.shadow),
        n,
        second,
        n,
        n,
      );
    let c = closed(source);
    let (ctx, ty) = at_it(c);
    reads(source, ctx, ty, inspect(ctx, ty));
    public_observation(c, "0");
  };

  /* Applied paths compare the operator and every argument. Two copies
     of exactly the same module literal are different arguments. */
  let applicative = (~short, e) => {
    let (make, maker) =
      short
        ? (
          "Make",
          fmt(
            "module Make@<a>(Arg:Key):Id=%s in ",
            implementation(e, e.repr, false),
          ),
        )
        : (
          "make",
          fmt(
            "let make:poly a -> Key -> Id=typfun a -> fun arg -> %s in ",
            implementation(e, e.repr, false),
          ),
        );
    let pre =
      fmt(
        "type Id=%s in type Key={let tag:Int} in type N=Int in %smodule A={let tag=0} in module C={let tag=0} in let f=%s in ",
        hidden,
        maker,
        make,
      );
    let path = make ++ "@<Int>(A)";
    let declarations = pre ++ "let m=" ++ path ++ " in ";
    /* A view that actually drops a member is needed again when its
       local name disappears. Its printed type must still check. */
    let wide = pre ++ "module W={let tag=1;let more=true} in ";
    let call = maker => maker ++ "@<Int>((W:Key))";
    let through =
      e.d.other_first
        ? fmt("module B:Key=W in %s@<Int>(B).x", make)
        : fmt("let b=(W:Key) in %s@<Int>(b).x", make);
    let observed = program => {
      let source = wide ++ program;
      let c = closed(source);
      let (ctx, ty) = at_it(c);
      let text = inspect(ctx, ty);
      reads(source, ctx, ty, text);
      public_observation(c, "0");
      text;
    };
    let observe = rhs =>
      observed(fmt("let it=(%s) in %s.read(it)", rhs, call(make)));
    expect(
      wide,
      "a signature view survives its temporary name",
      observe(call(make) ++ ".x"),
      observe(through),
    );
    /* W alone is too wide, including in a type shown to a client.
       Shadow the signature, the narrowed module or the maker. */
    let view =
      switch (e.d.int_, e.d.shadow) {
      | (true, false) => "module B:Key=W in let it=f@<Int>(B).x in module B={} in "
      | (true, true) => "module P=(type D=Key in {module B:D=W}) in let it=f@<Int>(P.B).x in module P={} in "
      | (false, true) => "let it=(module P={module B:Key=W} in f@<Int>(P.B).x) in "
      | (false, false) => "let it=f@<Int>((W:Key)).x in "
      };
    ignore(
      observed(
        view
        ++ (e.d.other_first ? "let f=0 in " : "")
        ++ "type Key=Int in "
        ++ make
        ++ "@<Int>((W:{let tag:Int})).read(it)",
      ),
    );
    ignore(reject(wide ++ make ++ "@<Int>(W).x"));
    let arg = e.d.other_first ? "N" : "Int";
    let same =
      by(
        e.d,
        "A",
        b => {
          let name = e.d.int_ ? b : "(" ++ b ++ ":Key)";
          fmt("let n=f@<%s>(%s) in n.read((m.x:%s.T))", arg, name, path);
        },
      );
    public_result(declarations ++ same, "0");
    ignore(
      reject(declarations ++ fmt("let c=%s@<Int>(C) in c.read(m.x)", make)),
    );
    /* The argument of a call that escapes through its second name
       must itself be canonicalized before its root disappears. */
    let v = by(e.d, "A", b => fmt("let temp=f@<Int>(%s) in temp.x", b));
    public_result(declarations ++ fmt("let v=(%s) in m.read(v)", v), "0");
    /* A second name outlives the scope of a type argument too.
       A local definition can be spelled out. A hidden argument
       needs another route to its owner among the exports. */
    let local = pre ++ "let n=(type Age=Int in f@<Age>(A)) in ";
    public_result(local ++ fmt("n.read(%s.x)", path), "0");
    ignore(reject(local ++ "n.read(f@<Bool>(A).x)"));
    let (owner, via) =
      e.d.shadow
        ? ("module Inner={module P=B}", "r.Inner.P.T")
        : ("module P=B", "r.P.T");
    let export = item => {
      let members =
        e.d.other_first ? owner ++ ";" ++ item : item ++ ";" ++ owner;
      pre
      ++ fmt(
           "let r=(module B:Id=%s in {%s}) in ",
           implementation(e, e.repr, true),
           members,
         );
    };
    let pair = export("module R=f@<B.T>(A)");
    public_result(pair ++ fmt("r.R.read(%s@<%s>(A).x)", make, via), "0");
    ignore(reject(pair ++ fmt("r.R.read(%s.x)", path)));
    let value = export("let v=f@<B.T>(A).x");
    public_result(value ++ fmt("%s@<%s>(A).read(r.v)", make, via), "0");
    ignore(reject(value ++ fmt("%s.read(r.v)", path)));
    let different =
      e.d.shadow
        ? maker ++ fmt("let z=%s@<Int>(A) in z.read(m.x)", make)
        : fmt("let z=%s@<Bool>(A) in z.read(m.x)", make);
    ignore(reject(declarations ++ different));
    let unstable = make ++ "@<Int>(if true then A else C)";
    ignore(reject(pre ++ unstable ++ ".read(" ++ unstable ++ ".x)"));
    public_result(
      pre ++ "let one=" ++ unstable ++ " in one.read(one.x)",
      "0",
    );
  };

  /* A hidden input whose representation is also used for a fresh
     result. The parameter can be shadowed before the module is built.
     A temporary name at any call may disappear before the type is
     inspected. Check both the printed path and the type it denotes. */
  let nested_calls = e => {
    let pre =
      scope(e, e.repr, false)
      ++ fmt("module Rival:Id=%s in ", implementation(e, e.repr, true))
      ++ "let make:Id -> Id=fun m -> let k=m in "
      ++ (e.d.shadow ? "let m=Rival in " : "")
      ++ "{type T=k.T; let x=k.x; let y=k.y; let step=k.step; let read=k.read} in let g=make in ";
    let depth = 2 + List.length(e.d.inside);
    let rec nest = (maker, n, root) =>
      n == 0 ? root : fmt("%s(%s)", maker, nest(maker, n - 1, root));
    let path = nest("make", depth, "A");
    let index = e.d.int_;
    let observe = rhs => {
      let source =
        pre
        ++ by(
             e.d,
             "A",
             b => {
               let at = nest("g", depth, b);

               fmt(
                 "let it=(%s) in %s.read((it:%s.T))",
                 rhs(b, at),
                 path,
                 at,
               );
             },
           );
      let c = closed(source);
      let (ctx, ty) = at_it(c);
      let shown = inspect(ctx, ty);
      reads(source, ctx, ty, shown);
      reads(source, ctx, ty, path ++ ".T");
      public_observation(c, number(index));
      shown;
    };
    let field = "." ++ named(index);
    let direct = observe((_, at) => at ++ field);
    let cut = e.d.other_first ? 1 : depth;
    let via =
      observe((b, _) =>
        fmt(
          "let tmp=%s in %s%s",
          nest("g", cut, b),
          nest("g", depth - cut, "tmp"),
          field,
        )
      );
    expect(pre, "inspected after the second name leaves", direct, via);
    let bad =
      pre ++ fmt("%s.read(%s%s)", nest("make", depth, "Rival"), path, field);
    ignore(reject(bad));
  };

  let law = (~aims=[], ~quick=3, ~count=72, name, holds) => {
    let goals =
      List.map(aims, ~f=((title, used)) =>
        (QuickAndSlow.aim(~minimum=count / 24, title), used)
      );
    let print = e => scope(e, e.repr, true) ++ fst(client(e));
    QuickAndSlow.law(
      ~quick,
      ~count,
      ~parts=2,
      ~aims=List.map(goals, ~f=fst),
      name,
      QCheck.make(~print, ~shrink, generate),
      e => {
        List.iter(goals, ~f=((goal, used)) =>
          if (used(e)) {
            QuickAndSlow.reach(goal);
          }
        );
        holds(e);
        true;
      },
    );
  };
  let transitions = [
    (
      "function applications",
      e => List.mem(e.program, Call, ~equal=Poly.equal),
    ),
    ("constant functions", e => Bool.equal(fst(e.table), snd(e.table))),
    ("permutations", e => !Bool.equal(fst(e.table), snd(e.table))),
  ];
  let representation = (
    "function representations",
    e => Poly.(e.repr == Functions),
  );
  let operators = [
    ("inequalities", e => !e.d.other_first),
    ("sums", e => Poly.(e.d.alias == Match)),
    ("lists", e => Poly.(e.d.alias == Block)),
    ("tuples", e => Poly.(e.d.alias == Pair || e.d.alias == Lift)),
  ];

  let reynolds =
    law(
      ~aims=transitions,
      "changing the encoding commutes with a polymorphic client without equality",
      parametric,
    );
  let hidden_laws = [
    law(
      ~aims=[
        ("visible equation", e => e.d.int_),
        ("submodule", e => e.d.shadow),
        ("type member", e => e.d.other_first),
      ],
      "the same call through a sibling still names its result",
      sibling_call,
    ),
    law(
      ~aims=[
        ("lost argument", e => e.d.int_),
        ("name for the result", e => e.d.shadow),
        ("value first", e => !e.d.other_first),
      ],
      "a returned call keeps all of its owner or the result itself",
      carried_call,
    ),
    law(
      ~aims=[
        ("recursive families", e => e.d.int_),
        ("through submodules", e => e.d.shadow),
        ("different arguments", e => e.d.other_first),
      ],
      "a recursive signature preserves the owner of each call",
      recursive_result,
    ),
    law(
      ~aims=[
        ("changing arguments", e => e.d.int_),
        ("nested", e => !List.is_empty(e.d.inside)),
        ("names collide", e => e.d.shadow),
      ],
      "a recursive sibling exposes the definition or keeps its owner",
      recursive_sibling,
    ),
    law(
      ~aims=[
        ("inside submodules", e => !List.is_empty(e.d.inside)),
        ("multiple parameters", e => !e.d.int_),
        ("applied", e => e.d.shadow),
        ("arguments", e => !e.d.other_first),
      ],
      "a module witnesses sharing of its own hidden family",
      sharing,
    ),
    law(
      ~aims=[
        representation,
        ("sharing equations", e => e.d.int_),
        ("through the original", e => e.d.shadow),
        ("sealing a name", e => e.d.other_first),
      ],
      "sealing respects a second name for a submodule",
      sealed_alias,
    ),
    law(
      ~aims=[representation, ("let-bound owners", e => e.d.int_)],
      "a hidden owner shadowed in a module can leave only under a surviving name",
      shadowed_member,
    ),
    law(
      ~aims=[representation, ...transitions],
      "without unknowns or polymorphic comparison a hidden representation cannot be distinguished",
      equivalent,
    ),
    law(
      ~aims=[representation, ("nested equation", e => e.d.int_)],
      "the page keeps a manifest equation's representation private",
      published,
    ),
    law(
      ~aims=[
        representation,
        ("nested paths", e => !List.is_empty(e.d.inside)),
      ],
      "a hidden type survives second names and a type called Shape",
      saved,
    ),
    law(
      ~aims=[
        representation,
        ("new view", e => e.d.other_first),
        ("nested owners", e => !List.is_empty(e.d.inside)),
      ],
      "each seal is fresh and its owner must leave with it",
      fresh,
    ),
    law(
      ~aims=operators,
      "hidden components have no public equality",
      equality,
    ),
    law(
      ~quick=1,
      ~count=24,
      ~aims=[("inequalities", e => !e.d.other_first)],
      "abbreviations cannot enable comparison at a hidden type",
      deep_equality,
    ),
    law(
      ~aims=operators,
      "a module cannot expose a hidden value through equality",
      packages,
    ),
    law(
      ~aims=[representation],
      ~quick=1,
      ~count=32,
      "a hidden value cast back through unknown makes progress",
      round_trip,
    ),
    law(
      ~aims=[
        representation,
        ("sealed submodule", e => e.d.shadow),
        ("named submodule signature", e => e.d.int_),
      ],
      "a hidden member shared across a submodule has one owner",
      nested,
    ),
    law(
      ~aims=[("nested signatures", e => !List.is_empty(e.d.inside))],
      "a signature hides exactly the definitions that depend on abstract members",
      abstract_projection,
    ),
    law(
      ~aims=[
        representation,
        ("reordered implementations", e => e.d.other_first),
        (
          "named implementations",
          e =>
            switch (e.d.alias) {
            | Direct
            | Parens => false
            | _ => true
            },
        ),
        ("lists", e => !e.d.int_),
      ],
      "manifest siblings use the realized type inside and its owner outside",
      dependent,
    ),
    law(
      ~aims=[
        representation,
        ("nested paths", e => !List.is_empty(e.d.inside)),
        ("reversed entries", e => !e.d.other_first),
      ],
      "a shadowed owner still has a readable path through its submodule alias",
      survivor,
    ),
  ];
  let calls =
    law(
      ~aims=[
        representation,
        ("rebound functions", e => e.d.shadow),
        ("transparent argument views", e => !e.d.int_),
      ],
      "the same function on the same path denotes one type",
      applicative(~short=false),
    );
  let nested_law =
    law(
      ~aims=[
        representation,
        ("shadowed maker parameter", e => e.d.shadow),
        ("names for inner calls", e => e.d.other_first),
        ("four calls", e => List.length(e.d.inside) == 2),
      ],
      "naming a nested call preserves the displayed type and the result",
      nested_calls,
    );
  let constant_law =
    law(
      ~aims=[representation, ("named constants", e => e.d.other_first)],
      "equal constant arguments agree and unequal ones differ",
      constants,
    );
  let short_visible_law =
    law(
      ~aims=[
        ("nested module", e => e.d.other_first),
        ("shadowing", e => e.d.shadow),
      ],
      "short parameters bind as ordinary abstractions do",
      short_visible,
    );
  let short_calls =
    law(
      ~aims=[representation],
      "short module parameters give the same applicative paths",
      applicative(~short=true),
    );
};

let tests = {
  Abstract.(
    "Module name laws",
    List.concat(
      visible
      @ [reynolds]
      @ entries
      @ hidden_laws
      @ [calls, nested_law, constant_law, short_visible_law, short_calls],
    ),
  );
};
