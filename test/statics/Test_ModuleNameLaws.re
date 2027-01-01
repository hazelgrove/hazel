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
let applied_name = d => "T(" ++ ground(d) ++ ")";
let opposite = d => d.int_ ? "Bool" : "Int";
let witness = d => d.int_ ? "1" : "true";

/* Project from a tuple type or a signature with "..". A module
   path in a type and a field selection on a value both use ".". */
let type_dot = "..";
let leaf = d => {
  let t = ground(d);
  let applied = applied_name(d);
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
      ? ("type T(a)=[a]", applied_name(d), "[" ++ ground(d) ++ "]")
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
    | Apply => ("type T(b)=b", applied_name(d))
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
  /* Here the entry itself is recursive and its owner is an ordinary
     alias. Selecting the entry and leaving that alias must terminate. */
  let (entry, selected, example) =
    d.other_first
      ? ("type T(a)=+ Leaf + Node(T(a),a)", applied_name(d), "Leaf")
      : ("type T=[T]", "T", "[]");
  let view = subviews(d, "{" ++ entry ++ "}");
  let t = from_type(d, "S") ++ selected;
  let source = fmt("type S=%s in (%s:%s)", view, example, t);
  expect(
    source,
    "recursive member after its owner leaves",
    example,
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

/* Where J is the parameter a, R(X)..J is X: its members are those of X, and
   an entry that leads back to itself by X needs a guard like any other. */
let supplied = d => {
  let at = arg => from_type(d, fmt("R(%s)", arg));
  let program = (entry, body) =>
    fmt(
      "type H={type T=%s} in type R(a)=%s in %s",
      ground(d),
      subviews(
        d,
        fmt(
          "{%s; type F=%s}",
          d.other_first ? "module J:a" : "type J=a",
          entry,
        ),
      ),
      body,
    );
  let back = at("R(a)") ++ from_type(d, "J") ++ "F";
  let guarded = program("[" ++ back ++ "]");
  let member =
    from_type(
      {
        ...d,
        inside: [],
      },
      at("H") ++ "J",
    )
    ++ "T";
  let good = guarded(fmt("(%s:%s)", witness(d), member));
  expect(good, "the argument's member", witness(d), value(clean(good)));
  marked(
    guarded(
      fmt(
        "(%s:%s)",
        witness({
          ...d,
          int_: !d.int_,
        }),
        member,
      ),
    ),
    "expected the type of the argument's member",
    text =>
    word(text, "inconsistent")
  );
  let entry = at(ground(d)) ++ "F";
  let good = guarded(fmt("(([]:%s):[%s])", entry, entry));
  expect(good, "a guarded return", "[]", value(clean(good)));
  marked(program(back, "1"), "expected a cycle through the argument", text =>
    word(text, "itself")
  );
};

/* What G gives back in the signature [root], when that is its argument: how G is
   declared, and the way from [at], where it is, back to the signature. */
let given_back = (d, ~at, ~root) => {
  let (j, item) = d.shadow ? ("type J", "=") : ("module J", ":");
  switch (d.head) {
  | Simple => ("type G(b)=b", fmt("%sG(%s)", at, root))
  | Apply => ("type G(x,y)=y", fmt("%sG(Int,_)(%s)", at, root))
  | Field => ("type G(b)=(j=b)", fmt("%sG(%s)%sj", at, root, type_dot))
  | Family => (
      "type G(b)={type H(c)=c}",
      fmt("%sG(Int)%sH(%s)", at, type_dot, root),
    )
  | Member => (
      fmt("type G(b)={%s%sb}", j, item),
      fmt("%sG(%s)%sJ", at, root, type_dot),
    )
  | Both => ("type G(b)=b", fmt("%sG(%sG(%s))", at, at, root))
  };
};

/* An entry that needs itself below a constructor is a type, and any other
   depends on itself, also where it returns through an applied entry: G(R) is
   R if G gives back its argument. */
let returns_applied = d => {
  let at = root => from_type(d, root);
  /* The parameter of R can stay the same on the way back, or grow. */
  let (binder, here, back, used) =
    d.other_first
      ? (
        "R(a)",
        "R(a)",
        d.int_ ? "R(a)" : "R([a])",
        "R(" ++ ground(d) ++ ")",
      )
      : ("R", "R", "R", "R");
  let (give, through) = given_back(d, ~at=at(here), ~root=back);
  let guard = ty =>
    switch (d.alias) {
    | Direct
    | Match => fmt("[%s]", ty)
    | Parens => fmt("(Int,%s)", ty)
    | Block => fmt("(Int -> %s)", ty)
    | Pair => fmt("{let x:%s}", ty)
    | Lift => fmt("+N+C(%s)", ty)
    };
  let program = (guard, body) => {
    let entry = name => guard(at(through) ++ name);
    let entries =
      switch (d.alias) {
      | Match => fmt("type F=%s; type E=%s", entry("E"), entry("F"))
      | _ => fmt("type F=%s", entry("F"))
      };
    fmt(
      "type %s=%s in %s",
      binder,
      subviews(d, fmt("{%s; %s}", give, entries)),
      body,
    );
  };
  let f = at(used) ++ "F";
  ignore(clean(program(guard, fmt("fun (x:%s) -> (x:%s)", f, f))));
  marked(
    program(
      guard,
      fmt("type W=%s in fun (x:%s) -> (x:W)", guard("String"), f),
    ),
    "expected the type of the entry",
    text =>
    word(text, "inconsistent")
  );
  marked(
    program(Fun.id, "1"), "expected a cycle through the application", text =>
    word(text, "itself")
  );
};

/* A module that returns to itself, by its name or through an applied entry,
   followed a few times to a value, taken to be of type [ty]. */
let followed_back = (d, ty) => {
  let (give, through) =
    d.other_first
      ? ("type G(b)=b", "R") : given_back(d, ~at="R" ++ type_dot, ~root="R");
  fmt(
    "type R={%s; module M:{module N:%s%sM; let x:%s}} in fun (r:R) -> (r.M.N.N.N.x:%s)",
    give,
    through,
    type_dot,
    ground(d),
    ty,
  );
};
let returns_as_module = d => {
  ignore(clean(followed_back(d, ground(d))));
  marked(
    followed_back(d, opposite(d)), "expected the type of the value", text =>
    word(text, "inconsistent")
  );
};

/* Q refers to itself through the argument of S. Select the member in Q,
   where its type is known. Selecting it from a parameter in S gives a hole. */
let followed_between = (d, ty) => {
  let back = Poly.(d.head == Simple) ? "S(Q)..J" : "S(S(Q))..J..J";
  let (entry, harmless, use) =
    List.is_empty(d.inside)
      ? (
        fmt("type F=(%s,[%s..F])", ground(d), back),
        fmt("{type F=%s}", ground(d)),
        fmt("fun (q:Q..F) -> (q:(%s,[(%s,?)]))", ground(d), ty),
      )
      : (
        fmt("module M:{module N:%s..M; let x:%s}", back, ground(d)),
        fmt("{module M:{let x:%s}}", ground(d)),
        fmt("fun (q:%s) -> (q.M.N.N.x:%s)", d.int_ ? "Q" : back, ty),
      );
  fmt(
    "type S(a)={%s} in type Q={%s} in %s%s",
    d.other_first ? "module J:a" : "type J=a",
    entry,
    d.shadow ? fmt("let _=(fun (p:S(%s)) -> p) in ", harmless) : "",
    use,
  );
};
let is_clean = source => List.is_empty(check(source).errors);

/* Following the recursive member preserves its ground type and rejects its opposite. */
let leads_back_between = d => {
  ignore(clean(followed_between(d, ground(d))));
  read_mismatch(
    List.is_empty(d.inside) ? "Q..F" : ground(d),
    followed_between(d, opposite(d)),
  );
};
let entry_of_a_parameter =
  Alcotest.test_case(
    "An entry of a parameter is an error, and is of any type",
    `Quick,
    () => {
      /* For each error, whether it is that two types differ. */
      let errors = argument =>
        check(
          fmt(
            "type S(a)={type J=a; type F=(Int,[S(%s)..J..F])} in type Q={type F=S(Q)..F} in fun (q:Q..F) -> (q:(Int,[(Bool,?)]))",
            argument,
          ),
        ).
          errors
        |> List.map(~f=word(_, "inconsistent"));
      Alcotest.(check(list(bool), "J is a", [false], errors("a")));
      Alcotest.(
        check(list(bool), "J is a signature", [true], errors("S(a)"))
      );
    },
  );

/* What is found of a type is kept, and a program checked again has the errors that it
   had. */
let same_errors_again = d =>
  List.iter(
    [
      signature(d) |> fmt("fun (m:%s) -> m"),
      followed_back(d, ground(d)),
      followed_between(d, ground(d)),
    ],
    ~f=source => {
      let errors =
        Test_Statics_Prelude.errors_each_time(Test_ModuleDesign.read(source))
        |> List.map(~f=String.concat(~sep="\n"));
      List.iteri(List.tl_exn(errors), ~f=(i, again) =>
        expect(
          source,
          fmt("the same errors at check %d", i + 2),
          List.hd_exn(errors),
          again,
        )
      );
    },
  );

/* A program that is refused, and only for a type that does not fit. */
let refused = source => {
  let { errors, _ } = check(source);
  if (List.is_empty(errors)) {
    fail(source, "accepted");
  };
  List.iter(errors, ~f=error =>
    if (!String.is_substring(error, ~substring="inconsistent")) {
      fail(source, error);
    }
  );
};

/* Each place where a module [m] is given to a signature [s]. */
let given_to = (s, m) => [
  fmt("let f:%s -> Int=fun _ -> 0 in f(%s)", s, m),
  fmt("let y:%s=%s in 0", s, m),
  fmt("let (y, _):(%s,Int)=(%s,1) in 0", s, m),
  fmt("module B:%s=%s in 0", s, m),
  fmt("(%s:%s)", m, s),
];

/* A module by its path, `f(A.N)`, fits what it fits by a name,
   `module M=A.N in f(M)`. A is a module or the result of a call. */
let path_or_name = d => {
  let steps = d.inside @ ["N"];
  let path = String.concat(~sep=".", ["A", ...steps]);
  let inside = (~declared, body) =>
    wrap(
      {
        ...d,
        inside: steps,
      },
      ~declared,
      body,
    );
  let bound = (~more, ~is, body) => {
    let view = inside(~declared=true, fmt("{type T;%s let x:T}", more));
    let impl =
      inside(
        ~declared=false,
        fmt("{type T=%s;%s let x=%s}", ground(d), is, witness(d)),
      );
    fmt("module C:{type T; let x:T}={type T=Int; let x=1} in ")
    ++ (
      d.shadow
        ? fmt("let g:Int -> %s=fun _ -> %s in module A=g(1) in ", view, impl)
        : fmt("module A:%s=%s in ", view, impl)
    )
    ++ body;
  };
  let named = "module M=" ++ path ++ " in ";
  let written = Poly.(d.alias == Parens) ? "((" ++ path ++ "))" : path;
  let key = path ++ ground(d);
  let both = (~more="", ~is="", s, verdict) =>
    List.zip_exn(given_to(s, written), given_to(s, "M"))
    |> QuickAndSlow.share(~quick=1, ~key=key ++ s)
    |> List.iter(~f=((dot, name)) =>
         verdict(bound(~more, ~is, dot), bound(~more, ~is, named ++ name))
       );
  let each = (f, dot, name) => {
    f(dot);
    f(name);
  };
  let is_clean_too = source => ignore(clean(source): checked);
  /* An abstract type that [s] does not have is left out at a signature, and is
     not at a function. */
  let left_out = (~more="", ~is="", s) => {
    both(~more, ~is, s, (dot, name) =>
      if (!Bool.equal(is_clean(dot), is_clean(name))) {
        fail(dot, "not the same by a name");
      }
    );
    List.iter([written, "M"], ~f=m =>
      refused(bound(~more, ~is, named ++ List.hd_exn(given_to(s, m))))
    );
  };
  QuickAndSlow.share(
    ~quick=4,
    ~key,
    [
      () => both(fmt("{type T=%s.T; let x:T}", path), each(is_clean_too)),
      () => both("{type T; let x:T}", each(is_clean_too)),
      () => both(fmt("{type T=%s; let x:T}", ground(d)), each(refused)),
      () => both("{type T=C.T; let x:T}", each(refused)),
      () =>
        both(
          fmt("{type T=%s.T; let x:%s}", path, opposite(d)),
          each(refused),
        ),
      () => left_out(fmt("{let x:%s.T}", path)),
      () =>
        left_out(
          ~more=" type U;",
          ~is=" type U=Bool;",
          fmt("{type T=%s.T; let x:T}", path),
        ),
    ],
  )
  |> List.iter(~f=check => check());
};

/* A family at an argument is its body written out, once or twice. */
let written_out = d => {
  let (is_signature, body) =
    switch (d.head) {
    | Simple
    | Apply => (true, ((t, r) => fmt("{let x:%s; let back:[%s]}", t, r)))
    | Member => (
        true,
        ((t, r) => fmt("{type V=%s; let x:V; let back:[%s]}", t, r)),
      )
    | Both => (true, ((t, _) => fmt("{let x:%s; let back:[Int]}", t)))
    | Field
    | Family => (false, ((t, r) => fmt("(x=%s, back=[%s])", t, r)))
    };
  let family = fmt("type R(t)=%s in ", body("t", "R(t)"));
  let short = t => fmt("R(%s)", t);
  let long = t => body(t, short(t));
  let longer = t => body(t, long(t));
  /* The abstract type T is in A itself or a submodule of it, or in another
     module, beside the one that has a signature with it. */
  let inside = (~declared, body) =>
    switch (d.inside) {
    | [] => body
    | [first, ...rest] =>
      fmt(
        "module %s%s%s",
        first,
        declared ? ":" : "=",
        wrap(
          {
            ...d,
            inside: rest,
          },
          ~declared,
          "{" ++ body ++ "}",
        ),
      )
    };
  let at = name => String.concat(~sep=".", d.inside @ [name]);
  let types = inside(~declared=true, "type T; let w:T");
  let made =
    inside(
      ~declared=false,
      fmt("type T=%s; let w=%s", ground(d), witness(d)),
    );
  let is_beside = d.shadow;
  let bound = s => {
    let owner = is_beside ? "E." : "";
    let (t, w) = (owner ++ at("T"), owner ++ at("w"));
    let member = (is_signature ? "module N:" : "let n:") ++ s(t);
    let is =
      is_signature
        ? fmt(
            "module N={%slet x=%s; let back=[]}",
            Poly.(d.head == Member) ? "type V=" ++ t ++ "; " : "",
            w,
          )
        : fmt("let n=(x=%s, back=[])", w);
    family
    ++ (
      is_beside
        ? fmt("module E:{%s}={%s} in ", types, made)
          ++ fmt("module A:{%s}={%s} in ", member, is)
        : fmt("module A:{%s; %s}={%s; %s} in ", types, member, made, is)
    );
  };
  let t = (is_beside ? "E." : "A.") ++ at("T");

  let key = family ++ types;
  /* A module with the signature, given where it is expected. */
  if (is_signature) {
    List.cartesian_product([short, long], [short, long, longer])
    |> List.concat_map(~f=((declared, expected)) =>
         List.zip_exn(
           given_to(expected(t), "A.N"),
           given_to(expected(opposite(d)), "A.N"),
         )
         |> List.map(~f=((right, wrong)) =>
              (bound(declared) ++ right, bound(declared) ++ wrong)
            )
       )
    |> QuickAndSlow.share(~quick=3, ~key)
    |> List.iter(~f=((right, wrong)) => {
         ignore(clean(right): checked);
         refused(wrong);
       });
  };

  /* The types themselves, each at each of the others. */
  let within = ty =>
    switch (d.alias) {
    | Direct => ty
    | Parens => fmt("[%s]", ty)
    | Block => fmt("(%s -> Int)", ty)
    | Pair => fmt("(Int -> %s)", ty)
    | Lift => fmt("(k=%s)", ty)
    | Match => fmt("[%s -> [%s]]", ty, ty)
    };
  let arg = t => d.other_first ? fmt("[(%s, Int)]", t) : t;
  let before = bound(short) ++ fmt("type U=%s in ", arg(t));
  let fits = (a, b) =>
    before ++ fmt("fun (m:%s) -> (m:%s)", within(a), within(b));
  let same =
    List.concat_map([arg(t), "U"], ~f=t =>
      [short(t), long(t), longer(t)]
    );
  let other = long(arg(opposite(d)));
  List.cartesian_product(same, same)
  |> QuickAndSlow.share(~quick=4, ~key)
  |> List.iter(~f=((a, b)) => ignore(clean(fits(a, b)): checked));
  QuickAndSlow.share(~quick=1, ~key, same)
  |> List.iter(~f=a => {
       refused(fits(a, other));
       refused(fits(other, a));
     });
};

/* A module that is given whole fits as it does with a submodule named first,
   `f(A)` as `f({module N=A.N})`, whether the signature expected of the
   submodule is written short or out. */
let given_whole = d => {
  let steps = d.inside @ ["N"];
  let body = (t, r) => fmt("{type T=%s; let x:T; let back:[%s]}", t, r);
  let short = t => fmt("R(%s)", t);
  let long = t => body(t, short(t));
  let bound =
    fmt("type R(t)=%s in ", body("t", "R(t)"))
    ++ "module C:{type T; let x:T}={type T=Int; let x=1} in "
    ++ fmt(
         "module A:%s=%s in ",
         wrap(
           {
             ...d,
             inside: steps,
           },
           ~declared=true,
           "{type T; let x:T; let back:[R(T)]}",
         ),
         wrap(
           {
             ...d,
             inside: steps,
           },
           ~declared=false,
           fmt("{type T=%s; let x=%s; let back=[]}", ground(d), witness(d)),
         ),
       );
  let path = String.concat(~sep=".", ["A", ...steps]);
  let expected = s =>
    wrap(
      {
        ...d,
        inside: steps,
      },
      ~declared=true,
      s,
    );
  /* A itself, and with the first submodule named, and the one in it, ... */
  let modules =
    List.init(
      List.length(steps) + 1,
      ~f=n => {
        let named = List.take(steps, n);
        wrap(
          {
            ...d,
            inside: named,
          },
          ~declared=false,
          String.concat(~sep=".", ["A", ...named]),
        );
      },
    );
  List.cartesian_product(modules, [short, long])
  |> List.concat_map(~f=((m, s)) => {
       let given = t => given_to(expected(s(t)), m);
       List.zip_exn(given(path ++ ".T"), given("C.T"));
     })
  |> QuickAndSlow.share(~quick=2, ~key=bound)
  |> List.iter(~f=((right, wrong)) => {
       ignore(clean(bound ++ right): checked);
       refused(bound ++ wrong);
     });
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
   parse in the new context is the control. */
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
  let text = fmt("%s.%s", path(d, "m"), snd(leaf(d)));
  let read = () => Test_Statics_Prelude.parse_typ(text);
  let shared = read();
  let order =
    d.other_first ? [after, before, after] : [before, after, before];
  List.iter(
    order,
    ~f=ctx => {
      let cached = Typ.resolve_vars(ctx, shared);
      let fresh = Typ.resolve_vars(ctx, read());
      if (!Typ.fast_equal(cached, fresh)) {
        fail(text, "reusing the annotation changed its root");
      };
    },
  );
  /* An edit can also change the definition of a type without changing
     its binder or a closed signature that uses it. Reading K.S needs
     the current definition of View, even with the very same items. */
  let name = TyVar.of_written("View");
  let tp = TPat.fresh(Var(name));
  let scope = t => {
    let view = wrap(d, ~declared=true, "{type S=" ++ t ++ "}");
    let (ctx, _, _) =
      Typ.bind_tvar(ctx, ~name, tp, Singleton(Show.read(ctx, view)));
    (ctx, t);
  };
  let first = scope(ground(d));
  let second = scope(opposite(d));
  let text = fmt("{module K:View; type T=%s.S}", path(d, "K"));
  let shared = Show.read(fst(first), text);
  List.iter([first, second, first], ~f=((ctx, expected)) =>
    switch (Typ.written_term(shared)) {
    | Sig(s) =>
      switch (Typ.sig_member(~ctx, s, TypeRoot("T"))) {
      | Manifest(ty)
          when Typ.equal_up_to_aliases(ctx, ty, Show.read(ctx, expected)) =>
        ()
      | _ => fail(text, "the sibling selection should give " ++ expected)
      }
    | _ => fail(text, "expected a signature")
    }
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

let unfinished = d =>
  switch (d.head) {
  | Simple
  | Field => "?"
  | Apply => "let ?:a"
  | Member => "module ?:a"
  | Family
  | Both => "type ?=a"
  };

/* Static consistency compares declared members. A hole alone cannot
   make a recursive argument matter. A cast must still account for a
   filling of that same hole that uses the argument. */
let recursive_hole = d => {
  let next = d.other_first ? "module M:R([a])" : "let m:R(a)";
  let source = (item, use) =>
    fmt("type R(a)={%s;%s} in %s", next, item, use);
  let hole = unfinished(d);
  let uses =
    fmt("let x:R(%s)=? in let y:R(%s)=x in y", ground(d), opposite(d));
  ignore(clean(~reader=Eval.parse_exp, source(hole, uses)));
  let filled = source("let v:a", uses);
  if (List.is_empty(check(filled).errors)) {
    fail(filled, "a declared dependency must distinguish the arguments");
  };
  let cast =
    source(
      hole,
      fmt(
        "(({type T=R(%s);let x=1}:?):{type T=R(%s);let x:Int}).x",
        ground(d),
        opposite(d),
      ),
    );
  switch (Eval.evaluate(clean(~reader=Eval.parse_exp, cast).elab).term) {
  | Dot(_) => ()
  | _ => fail(cast, "a cast relied on a filling at different arguments")
  };
};

/* A hole site can be shared by two applications. A replacement for
   the hole still sees the argument at each application. Check one
   filling that observes the argument and one that ignores it. */
let instantiated_hole = d => {
  /* Which module a call gives depends on the hole in its type argument, so
     its hidden type is `?`. The value is what it was. */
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
  let _: checked = clean(start ++ " + 1");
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
      /* The hole is in a type argument. Both module values are finished,
         so an impossible comparison must keep its operation and reason. */
      | DynamicErrorHole(
          { term: BinOp(Poly(Equals), _, _), _ },
          Incomparable,
        ) =>
        d.other_first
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
  let other = opposite(d);
  let dependency = d.shadow ? "type U=a" : "let y:a";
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

/* A manifest type in a recursive signature can be refined. Check a
   cast between compatible arguments on both sides of an unfolding. */
let recursive_precision = d => {
  let arg = t => d.shadow ? "[" ++ t ++ "]" : t;
  let a = arg(ground(d));
  let b = arg("?");
  let at = t => fmt("S(%s)", t);
  let view = t => subviews(d, fmt("{type K=[%s];type P=%s}", at(t), t));
  let prefix = fmt("type S(a)=%s in ", view("a"));
  let check_pair = (l, r) => {
    let cast =
      d.other_first
        ? fmt("({type T=%s}:?)==({type T=%s}:?)", l, r)
        : fmt("(({type T=%s;let x=1}:?):{type T=%s;let x:Int}).x", l, r);
    let source = prefix ++ cast;
    let c = clean(source);
    let verify = v =>
      expect(
        source,
        "compatible declarations",
        d.other_first ? "true" : "1",
        Eval.printed_with_ascriptions(v),
      );
    verify(Eval.evaluate(c.elab));
    switch (Eval.full_small_step_reduction(~step_limit=200, c.elab)) {
    | StepLimitExceeded => fail(source, "the observation did not settle")
    | LimitedCompleted((v, _)) => verify(v)
    };
    ignore(clean(prefix ++ fmt("fun (m:%s) -> (m:%s)", l, r)));
  };
  check_pair(view(a), view(b));
  check_pair(at(a), at(b));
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
  let result = prefix => fmt("fun () -> %s%s", prefix, claim);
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

/* When the client reads a result under the very same declarations,
   print in the scope of that result, as in the editor. */
let result_in_scope = c =>
  Eval.printed_in(
    Haz3lcore.ExpToSegment.result_context(c.exp, c.infos),
    Eval.evaluate(c.elab),
  )
  |> Test_ModuleDesign.on_one_line;

type returned = {
  local: string,
  path: string,
  module_result: string,
  selected: string,
  hidden: string,
};

/* Put the annotated function inside the module that defines its type.
   A second literal has the same types and distinct declarations. */
let returned_function = d => {
  let (def, t) =
    switch (d.head) {
    | Simple
    | Apply => leaf(d)
    | Field => ("type T=+ Leaf + Node(T,T)", "T")
    | Family
    | Member
    | Both => (fst(leaf(d)), applied_name(d))
    };
  let module_ =
    wrap(d, ~declared=false, fmt("{%s; let f=fun (x:%s) -> x}", def, t));
  let owner = path(d, "A");
  let prefix = fmt("module A=%s in ", module_);
  let select = b => b ++ ".f";
  let rhs = Poly.(d.alias == Direct) ? select(owner) : by(d, owner, select);
  let saved = prefix ++ fmt("let f=(%s) in ", rhs);
  let view = fmt("module B=%s in ", module_);
  let shadow = d.shadow ? "type T=Bool in " : "";
  {
    local: t,
    path: owner ++ "." ++ t,
    module_result: prefix ++ shadow ++ owner,
    selected: (d.other_first ? view ++ saved : saved ++ view) ++ shadow ++ "f",
    hidden: saved ++ prefix ++ "f",
  };
};

let identity = name => fmt("fun (x:%s):%s -> x", name, name);

/* Inside the returned module its type has its local name. */
let local_name = ({ local: t, module_result: source, _ }) => {
  let text = result_in_scope(clean(source));
  if (!String.is_substring(text, ~substring=identity(t))) {
    fail(
      source,
      "expected the local name in " ++ identity(t) ++ " in " ++ text,
    );
  };
  ignore(clean(text));
};

/* Outside the module both annotations use the path to their own declaration. */
let declared_path = ({ path, selected: source, _ }) =>
  expect(
    source,
    "the declaring path",
    identity(path),
    result_in_scope(clean(source)),
  );

/* Hiding the path leaves the same spelling as leaving the module's scope. */
let hidden_path = ({ hidden: source, _ }) => {
  let hidden = clean(source);
  let text = result_in_scope(hidden);
  expect(source, "the declaring path is shadowed", value(hidden), text);
  ignore(clean(text));
};

/* A second call shares the declaration, but its path is usable only
   when the type argument gives T the same meaning. */
let factory_path = d => {
  let same = Poly.(d.head == Simple);
  let make = "let m=typfun a -> fun _ -> {type T=a;let f=fun (x:T)->x} in ";
  let a = fmt("module A=m@<%s>(1) in ", ground(d));
  let b = fmt("module B=m@<%s>(2) in ", same ? ground(d) : opposite(d));
  let source = make ++ (d.other_first ? b ++ a : a ++ b) ++ "A.f";
  let text = result_in_scope(clean(source));
  let paths = same ? ["A.T", "B.T"] : ["A.T"];
  if (!List.mem(List.map(paths, ~f=identity), text, ~equal=String.equal)) {
    fail(source, "expected a path with the right type argument in " ++ text);
  };
};

let returned_alias = d => {
  let cases = returned_function(d);
  local_name(cases);
  declared_path(cases);
  hidden_path(cases);
  factory_path(d);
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
  let printed = result_in_scope(clean(outer ++ first));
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
  let shown = result_in_scope(clean(prefix ++ data));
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

/* A single draw runs a whole family of clients. Keep one in the
   quick suite and all draws and coverage goals in the slow parts. */
let law = (~more=[], ~paths=true, ~count=120, ~parts=3, name, holds) => {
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
    ~quick=1,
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

/* Inspect the binding in the body, never the declaration in the signature. */
let member_type = c =>
  Id.Map.to_alist(c.infos)
  |> List.find_map(~f=((_, info: Info.t)) =>
       switch (info) {
       | InfoMod({ user_term: { term: ModLet(p, _), _ }, _ }) =>
         let p = Pat.unannotated(p);
         switch (p.term, Id.Map.find(c.infos, Pat.rep_id(p))) {
         | (Var("x"), Some(InfoPat({ ctx, ty, _ }))) =>
           Some(inspect(ctx, ty))
         | _ => None
         };
       | _ => None
       }
     )
  |> Option.value_or_thunk(~default=() =>
       fail(c.source, "missing body binder x")
     );

/* Writing the signature's type at x changes neither its displayed type
   nor the result of a good definition or the diagnostic for a bad one. */
let same_annotation = (~ty, ~good, ~bad, program) => {
  let written = program(":" ++ ty);
  let implicit = program("");
  let a = clean(written(good));
  let b = clean(implicit(good));
  expect(b.source, "type at x", member_type(a), member_type(b));
  expect(b.source, "result", value(a), value(b));
  let error = source =>
    switch (check(source).errors) {
    | [one] => one
    | errors =>
      fail(
        source,
        "expected one error\n" ++ String.concat(~sep="\n", errors),
      )
    };
  expect(
    implicit(bad),
    "diagnostic",
    error(written(bad)),
    error(implicit(bad)),
  );
};

let annotation_program = (d: draw) => {
  let (def, ty) = leaf(d);
  let declaration =
    switch (d.head) {
    | Simple when d.other_first => "type T"
    | Apply when d.other_first => "type T(b)"
    | _ => def
    };
  let sig_ = wrap(d, ~declared=true, fmt("{%s; let x:%s}", declaration, ty));
  let local = d.shadow ? "type T=" ++ opposite(d) ++ "; " : "";
  let program = (annotation, e) => {
    let body = fmt("{%s%s; let x%s=%s}", local, def, annotation, e);
    fmt(
      "module A:%s=%s in %s.x",
      sig_,
      wrap(d, ~declared=false, body),
      path(d, "A"),
    );
  };
  same_annotation(~ty, ~good=witness(d), ~bad="\"bad\"", program);
};

let member_annotations =
  Alcotest.test_case("the signature names the type at x", `Quick, () =>
    List.iter(["type T", "type T=[Int]"], ~f=decl =>
      same_annotation(
        ~ty="T",
        ~good="[]",
        ~bad="1",
        fmt("module A:{%s; let x:T}={type T=[Int]; let x%s=%s} in A.x", decl),
      )
    )
  );

/* A local T before the export, or a hole, cannot supply the name. */
let local_types =
  Alcotest.test_case(
    "which type names are available at x",
    `Quick,
    () => {
      let shows = (ty, source) => {
        let c = clean(source);
        expect(source, "type at x", ty, member_type(c));
        expect(source, "result", "[]", value(c));
      };
      shows(
        "T(Int)",
        "module A:{type T(b); let x:T(Int)}={type T(a)=[a]; let x=[]} in A.x",
      );
      shows(
        "I.T",
        "module A:{module I:{type T=[Int]}; let x:I.T}={module I={type T=[Int]}; let x=[]} in A.x",
      );
      shows(
        "T",
        "module F(n:Int):{type T; let x:T}={type T=[Int]; let x=[]} in F(0).x",
      );
      shows(
        "[Int]",
        "module A:{type T=[Int]; let x:T}={type T=Bool; let x=[]; type T=[Int]} in A.x",
      );
      shows(
        "[Int]",
        "module A:{type T=[Int]; let x:T}={type T=?; let x=[]} in A.x",
      );
    },
  );

let cast_at_hidden_type =
  Alcotest.test_case(
    "a sealed argument shows the cast at its hidden type's definition",
    `Quick,
    () =>
    List.iter(
      ["T", "U"],
      ~f=name => {
        let source =
          fmt(
            {|let f(m : { module %s : {}; let x : ? }) = m.x("hello") in
          f({ type T = Int; module %s = {}; let x : T -> Int = fun y -> y + 1 })|},
            name,
            name,
          );
        expect(
          source,
          "cast at the hidden type",
          {|"hello":Int + 1|},
          value(clean(source)),
        );
      },
    )
  );

let visible =
  [
    [member_annotations, local_types, cast_at_hidden_type],
    law(
      ~paths=false,
      "a visible module namesake does not change the cast for a hidden type",
      d => {
        let run = name => {
          let member =
            wrap(d, ~declared=true, fmt("{ module %s : {} }", name));
          let body =
            wrap(
              d,
              ~declared=false,
              fmt("{ type T = %s; module %s = {} }", ground(d), name),
            );
          /* Give M its full type before applying the outer seal. A literal
             checked against the view would pass that view down to M. */
          let source =
            fmt(
              {|let it = { module M = %s; let x : %s.T -> Int = fun y -> %s } in
                (it : { module M : %s; let x : ? }).x("hello")|},
              body,
              path(d, "M"),
              d.int_ ? "y + 1" : "if y then 0 else 1",
              member,
            );
          /* A named receiver can supply the missing type again at run time.
             Check the sealed member before evaluating the selection. */
          let c = clean(source);
          let (ctx, ty) = at_it(c);
          let x =
            Typ.head_sig(ctx, ty)
            |> Option.bind(~f=s =>
                 Sig.find_value(Sig.members(Sig.items(s)), "x")
               )
            |> Option.value_exn(~message=source);
          if (Typ.needs_owner(x)) {
            fail(source, "the hidden type still needs its owner");
          };
          value(c);
        };
        expect(print(d), "same cast after renaming", run("U"), run("T"));
      },
    ),
    law(
      ~more=[shadow],
      "a signature checks x like a local annotation",
      annotation_program,
    ),
    law(
      ~paths=false,
      ~more=[
        shadow,
        ("nested", d => !List.is_empty(d.inside)),
        ("recursive sums", d => Poly.(d.head == Field)),
        ("same type argument", d => Poly.(d.head == Simple)),
        ("other module first", d => d.other_first),
        ("selection through an alias", d => Poly.(d.alias != Direct)),
      ],
      "a returned function uses its local type name or its visible path",
      returned_alias,
    ),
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
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested signatures", d => !List.is_empty(d.inside)),
      ("modules", d => d.other_first),
      ("type members", d => !d.other_first),
    ],
    "a module supplied by an argument is that argument",
    supplied,
  ),
  law(
    ~count=96,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("identity", d => Poly.(d.head == Simple)),
      ("deferred slot", d => Poly.(d.head == Apply)),
      ("tuple field", d => Poly.(d.head == Field)),
      ("two families", d => Poly.(d.head == Family)),
      ("type or module member", d => Poly.(d.head == Member)),
      ("applied twice", d => Poly.(d.head == Both)),
      ("parameter", d => d.other_first),
      ("mutual recursion", d => Poly.(d.alias == Match)),
    ],
    "an entry returns to itself through an applied entry as by its name",
    returns_applied,
  ),
  law(
    ~count=48,
    ~parts=1,
    ~paths=false,
    ~more=[
      ("by its name", d => d.other_first),
      ("applied", d => !d.other_first),
    ],
    "a module that returns to itself can be followed for ever",
    returns_as_module,
  ),
  law(
    ~count=48,
    ~parts=1,
    ~paths=false,
    ~more=[
      ("modules", d => !List.is_empty(d.inside)),
      ("types", d => List.is_empty(d.inside)),
      ("a harmless argument before", d => d.shadow),
      ("the argument of an argument", d => Poly.(d.head != Simple)),
    ],
    "a signature leads back to itself through the argument of another",
    leads_back_between,
  ),
  law(
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[],
    "a program that is checked again has the same errors",
    same_errors_again,
  ),
  law(
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("submodules of submodules", d => !List.is_empty(d.inside)),
      ("the result of a call", d => d.shadow),
      ("in parentheses", d => Poly.(d.alias == Parens)),
    ],
    "a module by its path fits what it fits by a name",
    path_or_name,
  ),
  law(
    ~count=32,
    ~parts=1,
    ~paths=false,
    ~more=[
      ("one deep", d => List.is_empty(d.inside)),
      ("two deep or more", d => !List.is_empty(d.inside)),
    ],
    "a module given whole fits as with its submodules named",
    given_whole,
  ),
  law(
    ~count=96,
    ~parts=4,
    ~paths=false,
    ~more=[
      ("types in a submodule", d => !List.is_empty(d.inside) && !d.shadow),
      ("types beside it", d => d.shadow),
      ("in functions", d => Poly.(d.alias == Block || d.alias == Pair)),
      ("in lists", d => Poly.(d.alias == Parens || d.alias == Match)),
      ("tuples", d => Poly.(d.head == Field || d.head == Family)),
    ],
    "a family at an argument is its body written out",
    written_out,
  ),
  law(
    ~count=96,
    ~parts=3,
    ~more=aliases_used,
    "the shared name survives a chain of signature definitions",
    chain,
  ),
  law(
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=
      List.map(["?", "let ?:a", "module ?:a", "type ?=a"], ~f=item =>
        (item, d => String.equal(item, unfinished(d)))
      )
      @ [("changing argument", d => d.other_first)],
    "recursive signatures use only declared members until a cast",
    recursive_hole,
  ),
  law(
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested signatures", d => !List.is_empty(d.inside)),
      ("equalities", d => d.other_first),
      ("type definitions", d => d.shadow),
    ],
    "a hole in a signature argument is open, and remembers its arguments at a cast",
    instantiated_hole,
  ),
  law(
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
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested signatures", d => !List.is_empty(d.inside)),
      ("list arguments", d => d.shadow),
      ("module comparisons", d => d.other_first),
    ],
    "folding a recursive type preserves the comparison of its arguments",
    recursive_precision,
  ),
  law(
    ~count=48,
    ~parts=2,
    ~paths=false,
    ~more=[
      ("nested modules", d => !List.is_empty(d.inside)),
      ("parameters", d => d.other_first),
      ("shadowing within the function", d => d.shadow),
    ],
    "printing a function preserves paths under its local binders",
    printed_local,
  ),
  law(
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
    /* Even with no written hole, fun y -> y can have an unknown
       domain. Inspect the inferred types before runtime erasure. */
    Id.Map.iter(c.infos, ~f=(info: Info.t) =>
      switch (info) {
      | InfoTyp({ user_term: ty, _ })
      | InfoExp({ elab_syn_ty: ty, _ })
      | InfoPat({ ty, _ }) when Test_TypeSafety.needs_runtime_checks(ty) =>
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

  let box_path = (e: example): Programs.box_path =>
    switch (e.d.head) {
    | Simple => Direct
    | Apply => Identity
    | Field => Projection
    | Family => Alias
    | Member => Member
    | Both => AppliedMember
    };

  /* The argument determines which hidden type the next two declarations
     share. Losing that dependency would also admit the String, which no
     chosen representation can pass to read. */
  let sibling_cast = e => {
    let (ty, x, y, read) = encoding(e.repr);
    let (pre, argument) =
      e.d.shadow ? ("type H={type T} in ", "H") : ("", "{type T}");
    let (box, view, body, _) =
      Programs.box(~argument, ~body=fmt("{type T=%s}", ty), box_path(e));
    let source = value =>
      pre
      ++ box
      ++ fmt(
           "module B:{module M:%s; let x:M.I.T; let read:M.I.T -> Int}={module M=%s; let x=%s; let read(z:%s)=%s} in module N=B in N.read(B.x)",
           view,
           body,
           value,
           ty,
           read,
         );
    public_result(source(e.d.int_ ? x : y), number(!e.d.int_));
    read_mismatch("String", source({|"wrong"|}));
  };

  let observed = (e, repr, swap) => {
    let (body, i) = client(e);
    let selected =
      by(e.d, "A", b => fmt("%s.read(p@<%s.T>(A.x,%s.y,A.step))", b, b, b));
    let pre =
      if (e.d.shadow) {
        let (box, view, body, _) =
          Programs.box(
            ~argument="Id",
            ~body=implementation(e, repr, swap),
            box_path(e),
          );
        fmt(
          "type Id=%s in %smodule B:%s=%s in module A=B.I in ",
          hidden,
          box,
          view,
          body,
        );
      } else {
        scope(e, repr, swap);
      };
    let selected =
      e.d.int_
        ? Programs.projected(
            ~family=e.d.other_first,
            ~nested=!List.is_empty(e.d.inside),
            selected,
          )
        : selected;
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
    if (Test_TypeSafety.needs_runtime_checks(ty)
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

  /* A later binding does not rename an earlier owner. A type that nothing
     exported can name is a type of its own, and no number. */
  let shadowed_member = e => {
    let pre = scope(e, e.repr, false);
    let (keyword, name) = e.d.int_ ? ("let", "l") : ("module", "L");
    let first = fmt("%s %s:Id=A", keyword, name);
    let last = fmt("%s %s=%s", keyword, name, e.d.shadow ? "A" : "{}");
    let value = "let v=" ++ name ++ ".x";
    let bundle = members =>
      pre ++ "module Q={" ++ first ++ ";" ++ members ++ ";" ++ last ++ "} in ";
    let lost = bundle(value) ++ "Q.v";
    ignore(clean(lost));
    ignore(reject(lost ++ " + 1"));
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
      ignore(clean(use));
      ignore(reject(use ++ " + 1"));
    };
    /* The same applies to a member projected from a larger type.
       Selecting the other member does speak of the owner. */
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
    let left = leave(name ++ ".x", hidden);
    ignore(clean(left));
    ignore(reject(left ++ " + 1"));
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

  /* Passing a signature to a type function must preserve the seals
     within it. A second name witnesses its own equation, a new
     ascription creates a different owner. A sibling can use the
     concrete representation only inside the implementation. */
  let boxed = e => {
    let d = e.d;
    let (t, x, _, _) = encoding(e.repr);
    let pre = fmt("type H=%s in type Box(s)={module I:s} in ", hidden);
    let param = d.shadow ? "Box(H)" : "Box(" ++ hidden ++ ")";
    let body = "{module I=" ++ implementation(e, e.repr, false) ++ "}";
    let con = pre ++ fmt("module A:%s=%s in module B=A in ", param, body);
    let spec =
      String.substr_replace_all(
        hidden,
        ~pattern="type T;",
        ~with_="type T=A.I.T;",
      );
    public_result(
      con
      ++ fmt(
           "let f : {module I:%s} -> Int = fun p -> p.I.read(A.I.x) in f(B)",
           spec,
         ),
      "0",
    );
    ignore(reject(con ++ fmt("module C:%s=B in A.I.read(C.I.x)", param)));
    let (boxed, body) =
      d.int_
        ? ("Box(H)", body)
        : (
          "Tree(H)",
          "{let children=[]; module I="
          ++ implementation(e, e.repr, false)
          ++ "}",
        );
    let header =
      fmt(
        "type Tree(s)={module I:s; let children:[Tree(s)]} in module R : { module M:%s; let v:M.I.T } = ",
        boxed,
      );
    let use = v =>
      pre
      ++ header
      ++ fmt("{module M=%s; let v=%s} in R.M.I.read(R.v)", body, v);
    public_result(use(fmt("(%s:%s)", x, t)), "0");
    ignore(reject(use({|"wrong"|})));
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
    ignore(clean(bundle(dropped) ++ "Q.v"));
    ignore(reject(bundle(dropped) ++ "Q.v + 1"));
    let names =
      e.d.other_first ? dropped ++ ";" ++ kept : kept ++ ";" ++ dropped;
    let caller = e.d.shadow ? "Q.C.I" : "Q.C";
    public_result(bundle(names) ++ caller ++ ".read(Q.v)", "0");
    let left = "let z=(" ++ pre ++ "A.x) in z";
    ignore(clean(left));
    ignore(reject(left ++ " + 1"));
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
    QuickAndSlow.share(
      ~quick=1,
      ~key=rhs,
      [
        pre ++ rhs,
        pre
        ++ "type R={module B:Id;type V=B.T;let f:V -> Int} in "
        ++ "module P:R={module B=A;type V=B.T;let f(z:V)=B.read(z)} in "
        ++ "module Q:R=(P:?) in Q.f(((Q.B.x:?):Q.V))",
      ],
    )
    |> List.iter(~f=progress);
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

  /* A name for the whole call carries the result on its own. With a name
     for only a part of it, its type is one of its own. */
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
    let lost = package(before, inside, part) ++ "p.k";
    ignore(clean(lost));
    ignore(reject(lost ++ " + 1"));
    /* Make the call through the member itself. Its type then
       mentions both a sibling and a local binder outside the result. */
    let maker = d.shadow ? "f" : "make";
    let call = maker ++ "(A)";
    let sibling = extra =>
      pre
      ++ mk
      ++ fmt("let p=(%s{let %s=f;let k=%s.x%s}) in ", key, maker, call, extra);
    ignore(clean(sibling("") ++ "p.k"));
    ignore(reject(sibling("") ++ "p.k + 1"));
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
    ignore(clean(package(mk, key, dropped) ++ "p.k"));
    ignore(reject(package(mk, key, dropped) ++ "p.k + 1"));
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
    let through_views = () => {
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
    };
    let by_names = () => {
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
        reject(
          declarations ++ fmt("let c=%s@<Int>(C) in c.read(m.x)", make),
        ),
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
    };
    let as_members = () => {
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
    };
    let other_calls = () => {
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
    QuickAndSlow.share(
      ~quick=2,
      ~key=pre,
      [through_views, by_names, as_members, other_calls],
    )
    |> List.iter(~f=check => check());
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

  /* Supply the same list of arguments either together or one at a time,
     including nested labeled tuple parameters and mixed projection/name calls. */
  let applications = (~curried, e) => {
    let (binding, name) =
      e.d.int_ ? ("module Make", "Make") : ("let make", "make");
    if (!curried && e.d.other_first) {
      let inner = (a, b) =>
        e.d.shadow ? fmt("(i=%s,j=%s)", a, b) : fmt("(%s,%s)", a, b);
      let outer = (o, z) =>
        e.d.shadow ? fmt("(o=%s,z=%s)", o, z) : fmt("(%s,%s)", o, z);
      let params = outer(inner("x0:Id", "x1:Id"), "x2:Id");
      let call = args => name ++ "@<Int>" ++ args;
      let direct = call("((A,B),A)");
      let spelled =
        call(
          e.d.shadow ? "(z=A,o=(j=B,i=A))" : outer(inner("A", "B"), "A"),
        );
      let via =
        if (fst(e.table)) {
          e.d.shadow
            ? snd(e.table)
                ? call("(o=p.o,z=A)") : call("(o=(i=p.o.i,j=o.j),z=p.z)")
            : call("(o,A)");
        } else {
          call("(p)");
        };
      let changed = [
        call("((B,B),A)"),
        call("((A,A),A)"),
        call("((A,B),B)"),
      ];
      let pre =
        scope(e, e.repr, false)
        ++ fmt(
             "module B:Id=%s in %s@<t>%s:Id=%s in let o=%s in let p=%s in ",
             implementation(e, e.repr, true),
             binding,
             params,
             implementation(e, e.repr, false),
             inner("A", "B"),
             outer("o", "A"),
           );
      (pre, direct, spelled, via, changed);
    } else {
      let n = 1 + List.length(e.d.inside);
      let entries = List.init(n, ~f=i => i);
      let group = xs =>
        "(" ++ String.concat(~sep=curried ? ")(" : ",", xs) ++ ")";
      let labeled = (i, x) => e.d.shadow ? fmt("a%d=%s", i, x) : x;
      let params = List.map(entries, ~f=i => labeled(i, fmt("x%d:Id", i)));
      let pre =
        scope(e, e.repr, false)
        ++ fmt(
             "module B:Id=%s in %s@<t>%s:Id=%s in ",
             implementation(e, e.repr, true),
             binding,
             group(params),
             implementation(e, e.repr, false),
           );
      let arg = i => i % 2 == 0 ? "A" : "B";
      let args = List.map(entries, ~f=i => labeled(i, arg(i)));
      let call = xs => name ++ "@<Int>" ++ group(xs);
      let direct = call(List.map(entries, ~f=arg));
      let spelled = call(!curried && e.d.shadow ? List.rev(args) : args);
      let changed =
        List.map(entries, ~f=j =>
          call(List.map(entries, ~f=i => arg(i == j ? i + 1 : i)))
        );
      let via = curried ? spelled : name ++ "@<Int>(p)";
      let pre = curried ? pre : pre ++ fmt("let p=%s in ", group(args));
      (pre, direct, spelled, via, changed);
    };
  };

  /* Naming the arguments and supplying labels gives the same readable hidden type. */
  let same_arguments = ((pre, direct, spelled, via, _)) => {
    let source =
      pre ++ fmt("let it=%s.x in %s.read((it:%s.T))", via, direct, spelled);
    let c = closed(source);
    let (ctx, ty) = at_it(c);
    reads(source, ctx, ty, inspect(ctx, ty));
    public_observation(c, "0");
  };

  /* Changing any one argument gives a different hidden type. */
  let different_arguments = ((pre, direct, _, _, changed)) =>
    List.iter(changed, ~f=other =>
      read_mismatch(
        other ++ ".T",
        pre ++ fmt("%s.read(%s.x)", direct, other),
      )
    );

  /* Rebuild two or three levels, optionally inside an unlabeled pair. */
  let projections = e => {
    let pair = (x, y, a, b) =>
      e.d.shadow ? fmt("(%s=%s,%s=%s)", x, a, y, b) : fmt("(%s,%s)", a, b);
    let nest = pair("a", "b");
    let call = x => e.d.int_ ? fmt("f(%s,1)", x) : fmt("f(%s)", x);
    let (args, p, q) =
      switch (e.d.alias) {
      | Block => ("m:{let p:P;let q:P}", "m.p", "m.q")
      | Lift => ("g:Int -> P", "g(1)", "g(2)")
      | Match => ("g:poly t -> Int -> P", "g@<Int>(1)", "g@<Bool>(1)")
      | _ => ("p:P,q:P", "p", "q")
      };
    let alias = Poly.equal(e.d.alias, Match);
    let same = alias ? "g@<I>(1)" : p;
    let (deep, empty) = e.table;
    let inner = "(c=Int,d=Int)";
    let ty = deep ? fmt("(a=%s,b=Int)", inner) : inner;
    let (other, b) =
      e.d.other_first
        ? ("P", p ++ ".b") : empty ? ("()", "()") : ("(k=())", "(k=())");
    let pre =
      (alias ? "type I=Int in " : "")
      ++ fmt(
           "type P=(a=%s,b=%s) in fun (f:%s -> {type T;let x:T},%s) -> ",
           ty,
           other,
           e.d.int_ ? "(P,Int)" : "P",
           args,
         );
    let at = x => x ++ (deep ? ".a.a." : ".a.");
    let rebuild = (x, l, r) => {
      let last = pair("c", "d", at(x) ++ l, at(p) ++ r);
      call(nest(deep ? nest(last, p ++ ".a.b") : last, b));
    };
    let mixed = call(nest(same ++ ".a", p ++ ".b"));
    (
      pre,
      call(p),
      mixed,
      rebuild(same, "c", "d"),
      rebuild(p, "d", "c"),
      rebuild(q, "c", "d"),
    );
  };

  /* Replacing a tuple or its parts by all their projections preserves the type. */
  let same_projections = ((pre, p, mixed, full, _, _)) => {
    let uses =
      fmt("let _:%s.T=%s.x in let _:%s.T=%s.x in 0", p, mixed, full, p);
    ignore(clean(pre ++ uses));
  };

  /* Swapping two fields of one type or taking one from another tuple changes the type. */
  let different_projections = ((pre, p, _, _, swapped, changed)) =>
    List.iter([swapped, changed], ~f=other =>
      read_mismatch(p ++ ".T", pre ++ fmt("let _:%s.T=%s.x in 0", other, p))
    );

  /* Any name or spelling of a tuple of units supplies its only value. */
  let only_argument = e => {
    let unit = e.d.shadow ? "(k=())" : "((),())";
    let pre =
      fmt(
        "type U=%s in type P=(a=U,b=%s) in fun (f:(P,Int) -> {type T;let x:T},p:P,q:P,x:Int,y:Int) -> ",
        unit,
        e.d.int_ ? "U" : "()",
      );
    let arg = fmt("(a=%s,b=%s)", unit, e.d.int_ ? "q.b" : "()");
    ignore(
      clean(
        pre
        ++ fmt(
             "let _:f(p,x).T=f(q,x).x in let _:f(q,x).T=f(%s,x).x in 0",
             arg,
           ),
      ),
    );
    read_mismatch("f(p,x).T", pre ++ "let _:f(q,y).T=f(p,x).x in 0");
  };

  /* Each projection retrieves its own argument even when all fields share a type. */
  let shared_type = e => {
    let (nested, recursive) = e.table;
    let (c, same) = e.d.other_first ? ("1", "a") : ("2", "b");
    let triple =
      e.d.shadow ? fmt("(c=%s,b=2,a=1)", c) : fmt("(a=1,b=2,c=%s)", c);
    let pre =
      "type Triple(t)=(a=t,b=t,c=t) in "
      ++ (recursive ? "type R=(v=Triple(Int),next=R) in " : "")
      ++ "fun (f:Int -> {type T;let x:T},"
      ++ (recursive ? "r:R" : "r:Int")
      ++ ") -> let q:Triple(Int)="
      ++ triple
      ++ " in ";
    let (pre, p) =
      nested
        ? (
          pre
          ++ (
            recursive ? "let p:R=(v=q,next=r) in " : "let p=(v=q,next=r) in "
          ),
          "p.v",
        )
        : (pre, "q");
    let source = fmt("let _:f(%s.a).T=f(%s.b).x in 0", p, p);
    read_mismatch("f(2).T", pre ++ source);
    ignore(
      clean(pre ++ fmt("let _:f(%s.%s).T=f(%s.c).x in 0", p, same, p)),
    );
  };

  /* Giving a nested tuple its own name preserves the argument of a call. */
  let named_entries = e => {
    let q = e.d.shadow ? "(2,1)" : "(1,2)";
    let (ty, name, entry) =
      e.d.other_first ? ("(Int,Int)", "q", q) : ("Int", "3", "3");
    ignore(
      clean(
        fmt(
          "fun (f:((Int,Int),%s) -> {type T;let x:T}) -> let q=%s in let p=(q,%s) in let _:f(%s,%s).T=f(p).x in 0",
          ty,
          q,
          name,
          q,
          entry,
        ),
      ),
    );
  };

  let law = (~aims=[], ~count=72, name, holds) => {
    let goals =
      List.map(aims, ~f=((title, used)) =>
        (QuickAndSlow.aim(~minimum=count / 24, title), used)
      );
    let print = e => scope(e, e.repr, true) ++ fst(client(e));
    QuickAndSlow.law(
      ~quick=1,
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
      ~count=48,
      ~aims=[
        ("through sibling", e => Poly.(box_path(e) != Programs.Direct)),
        ("by name", e => e.d.shadow),
        representation,
      ],
      "later members share a type hidden by the signature argument",
      sibling_cast,
    ),
    law(
      ~aims=[
        representation,
        ("alias argument", e => e.d.shadow),
        ("recursive signature argument", e => !e.d.int_),
      ],
      "a signature parameter preserves fresh seals, sharing and sibling equations",
      boxed,
    ),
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
      ~aims=[
        representation,
        ("Box of a hidden signature", e => e.d.shadow),
        (
          "Box through a sibling",
          e => e.d.shadow && Poly.(box_path(e) != Programs.Direct),
        ),
        ("recursive projection", e => e.d.int_),
        ...transitions,
      ],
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
  let parameter_groups =
    law(
      ~aims=[
        (
          "three parameters",
          e => !e.d.other_first && List.length(e.d.inside) == 2,
        ),
        (
          "two parameters",
          e => !e.d.other_first && List.length(e.d.inside) == 1,
        ),
        ("labels", e => e.d.shadow),
        ("nested tuple parameters", e => e.d.other_first),
        (
          "mixed projection call",
          e => e.d.other_first && e.d.shadow && fst(e.table),
        ),
      ],
      "curried and uncurried calls agree exactly on the same arguments",
      e =>
      List.iter(
        [false, true],
        ~f=curried => {
          let calls = applications(~curried, e);
          same_arguments(calls);
          different_arguments(calls);
        },
      )
    );
  let tuple_law =
    law(
      ~count=24,
      ~aims=[
        ("three levels", e => fst(e.table)),
        ("recursive tuples", e => e.d.other_first),
        ("one field", e => !e.d.other_first && !snd(e.table)),
        ("empty tuples", e => !e.d.other_first && snd(e.table)),
        ("unlabeled pairs", e => e.d.int_),
        ("omitted labels", e => !e.d.shadow),
      ],
      "all projections in order give the same argument at every depth",
      e => {
        let calls = projections(e);
        same_projections(calls);
        different_projections(calls);
      },
    );
  let only_tuple_law =
    law(
      ~count=24,
      "tuples made only of empty tuples have one value",
      only_argument,
    );
  let shared_type_law =
    law(
      ~count=24,
      ~aims=[
        ("recursive parent", e => fst(e.table) && snd(e.table)),
        ("reordered labels", e => e.d.shadow),
      ],
      "fields of one type give their own arguments",
      shared_type,
    );
  let named_entries_law =
    law(
      ~count=12,
      "a nested tuple can be named in an argument",
      named_entries,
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

/* LAW. A signature written in any way that computes to S hides what S
   hides, declares what S declares, and has the errors that S has.

   The way of writing is a route (Programs.route): one to three steps to
   the signature, perhaps wrapped in a recursive family. Each property
   below is asked of a module whose signature takes that route, and of the
   same module with the signature written out. Both have to give the
   answer that S itself decides, never just the same answer. */
module Computed = {
  type spelled = {
    hides: bool, /* whether S keeps its type T abstract */
    x: string, /* a value of type T */
    types: string, /* the declarations before the module */
    box: Programs.box, /* its signature, and an implementation */
    leaf: string => string /* S with another definition of T */
  };

  /* A program about the module A, which is a parameter where no module can
     have the signature. */
  let client = s =>
    s.types
    ++ (
      switch (s.box.impl) {
      | Some(impl) => fmt("module A:%s=%s in ", s.box.view, impl)
      | None => fmt("fun (a:%s) -> module A=a in ", s.box.view)
      }
    );
  let inner = s => "A" ++ s.box.suffix;
  let hides_anything = s => s.hides || s.box.hides_beside;

  /* The rest of the program after `client` gives this value. */
  let gives = (s, rest, expected) => {
    let source = client(s) ++ rest;
    let c = clean(~reader=Programs.parse, source);
    if (Option.is_some(s.box.impl)) {
      expect(source, "the value", expected, value(c));
    };
  };

  /* The signature of the module A, those on the way to S, and S. */
  let signatures = s => {
    let source = client(s) ++ "let it=A in it";
    let (ctx, ty) = at_it(clean(source));
    let members = ty =>
      switch (Typ.head_sig(ctx, ty)) {
      | Some(s) => Typ.sig_members(~ctx, s)
      | None => fail(source, "no signature for " ++ Typ.pretty_print(ty))
      };
    let labels = String.split(s.box.suffix, ~on='.') |> List.tl_exn;
    let (last, before) =
      List.fold(labels, ~init=(ty, []), ~f=((ty, before), label) =>
        switch (Sig.find_value(members(ty), label)) {
        | Some(next) => (next, [ty, ...before])
        | None => fail(source, "no declaration of " ++ label)
        }
      );
    (source, ctx, List.rev([last, ...before]), members(last));
  };

  /* The declarations of S, with T abstract or not. */
  let declares_the_same = s => {
    let (source, _, _, members) = signatures(s);
    let names =
      List.map(members, ~f=(m: Sig.member) =>
        switch (m) {
        | Val(x, _) => x
        | TypeAbstract(x, _) => x ++ " abstract"
        | TypeManifest(x, _) => x ++ " manifest"
        }
      )
      |> List.sort(~compare=String.compare)
      |> String.concat(~sep=", ");
    expect(
      source,
      "declarations",
      fmt(
        "F manifest, T %s, U manifest, V manifest, read, u, x",
        s.hides ? "abstract" : "manifest",
      ),
      names,
    );
  };

  /* A preceding normalization can hide which form reached the reader.
     Ask it about the syntax itself too, including a folded editor view. */
  let wrapped = (source, ctx, ty, hidden) => {
    let name = TyVar.of_written("View");
    let (ctx, alias, _) =
      Typ.bind_tvar(ctx, ~name, TPat.fresh(Var(name)), Singleton(ty));
    let item = Sig.item_of_member(TypeManifest("S", ty));
    let carrier = Typ.temp(Sig(Closed(ClosedSig.of_items([item]))));
    let (ctx, host) =
      Typ.bind_var(ctx, ~name="host", ~id=Id.mk(), ~typ=carrier, ());
    let alias = Typ.temp(Var(alias));
    let a = TyVar.of_written("a");
    let id = Typ.temp(TypAbs(TPat.fresh(Var(a)), Typ.temp(Var(a))));
    let deferred = Typ.temp(TypParamAp(id, Typ.temp(Deferral)));
    let field = Label.temp(Label("field"));
    let tuple = t =>
      Typ.temp(Prod([Labeled(IdTagged.IdTag.fresh(), field, t)]));
    let extended =
      Typ.temp(ProdExtension(tuple(Typ.fresh_atom(Bool)), tuple(alias)));
    List.iter(
      [
        alias,
        Typ.temp(Parens(alias)),
        Typ.temp(
          Projector(
            {
              kind: Fold,
              model: "",
            },
            alias,
          ),
        ),
        Typ.temp(TypParamAp(id, alias)),
        Typ.temp(TypParamAp(deferred, alias)),
        Typ.project(Typ.temp(Var(host)), ["S"]),
        Typ.temp(ProdProjection(carrier, Label.temp(Label("S")))),
        Typ.temp(ProdProjection(tuple(alias), field)),
        Typ.temp(ProdProjection(extended, field)),
      ],
      ~f=t => {
        let has_i =
          Option.exists(Typ.head_sig(ctx, t), ~f=s =>
            Option.is_some(Sig.find_value(Typ.sig_members(~ctx, s), "I"))
          );
        if (!has_i || !Bool.equal(hidden, Typ.hides_members(ctx, t))) {
          fail(source, "wrong signature through " ++ Typ.pretty_print(t));
        };
      },
    );
  };

  /* Every signature on the way to S is said to hide something exactly if S
     does, or if it is the whole one and a step hides a type itself. */
  let hides_the_same = s => {
    let (source, ctx, all, _) = signatures(s);
    wrapped(source, ctx, List.hd_exn(all), hides_anything(s));
    List.iteri(all, ~f=(i, ty) =>
      if (!
            Bool.equal(
              Typ.hides_members(ctx, ty),
              i == 0 ? hides_anything(s) : s.hides,
            )) {
        fail(source, "wrong hiding in " ++ Typ.pretty_print(ty));
      }
    );
  };

  /* A client can use the module's own values at its own types, also at V,
     which applies the type function F of the same module. */
  let is_used_the_same = s => {
    let m = inner(s);
    let rest =
      fmt(
        "let v:%s.V=[%s.x] in case v | [y] => %s.read(y) | _ => 0 end",
        m,
        m,
        m,
      );
    gives(s, rest, "3");
  };

  /* The constructors of its sum type cover the values of that type. */
  let is_matched_the_same = s => {
    let m = inner(s);
    let rest =
      fmt(
        "case %s.u | %s.Nil => 0 | %s.Cons(y, _) => %s.read(y) end",
        m,
        m,
        m,
        m,
      );
    gives(s, rest, "3");
  };

  /* Where the inspector says that a type is equal to another, the other is
     that type's head, reduced as far as a head goes. */
  let says_a_head = s => {
    let m = inner(s);
    let source = client(s) ++ fmt("let v:%s.V=[%s.x] in 1", m, m);
    let c = clean(source);
    Id.Map.iter(c.infos, ~f=(info: Info.t) =>
      switch (info) {
      | InfoTyp({
          message:
            Some(
              TypOk(WHNormalizedTo({ whnormalized: lazy(whnormalized), _ })),
            ),
          ctx,
          _,
        }) =>
        let head = Typ.head(ctx, whnormalized);
        if (!Typ.equal(head, whnormalized)) {
          fail(
            source,
            fmt(
              "the inspector stops at %s, short of %s",
              Typ.pretty_print(whnormalized),
              Typ.pretty_print(head),
            ),
          );
        };
      /* Nothing else shows a head as such. */
      | _ => ()
      }
    );
  };

  /* Sealing the module once more gives its hidden type a new identity, and
     leaves a type that S publishes as it is. */
  let is_sealed_the_same = s => {
    let source =
      client(s)
      ++ fmt(
           "module N:%s=A in let v:%s.T=N%s.x in 1",
           s.box.view,
           inner(s),
           s.box.suffix,
         );
    s.hides
      ? read_mismatch("N" ++ s.box.suffix ++ ".T", source)
      : ignore(clean(source));
  };

  /* Two calls with the module A have one hidden result. Two calls with a
     module that is sealed for the call have it only if nothing is hidden. */
  let is_called_the_same = s => {
    let calls = argument =>
      client(s)
      ++ fmt(
           "let f=fun (m:%s) -> ({type R=Int;let v=1}:{type R;let v:R}) in let r=f(%s) in let q=f(%s) in let v:r.R=q.v in 1",
           s.box.view,
           argument,
           argument,
         );
    ignore(clean(calls("A")));
    let sealed = calls("A:" ++ s.box.view);
    hides_anything(s)
      ? read_mismatch("q.R", sealed) : ignore(clean(sealed));
  };

  /* The module can be passed where its own type T is asked for by name. */
  let is_shared_the_same = s => {
    let own = s.box.written(s.leaf(inner(s) ++ ".T"));
    gives(s, fmt("let f:%s -> Int=fun _ -> 3 in f(A)", own), "3");
  };

  /* The signature alone supplies T exactly if S publishes it. */
  let is_projected_the_same = s => {
    let entries =
      String.split(s.box.suffix ++ ".T", ~on='.')
      |> List.tl_exn
      |> List.map(~f=label => ".." ++ label)
      |> String.concat;
    let source =
      client(s) ++ fmt("let v:%s%s=%s in 1", s.box.view, entries, s.x);
    s.hides
      ? marked(
          source,
          "a signature cannot supply the owner",
          String.is_substring(~substring="hides type T"),
        )
      : ignore(clean(source));
  };

  /* A module cannot implement x : T with a String. */
  let refuses_the_same = s => {
    let m = "M" ++ s.box.suffix;
    let (before, impl) =
      switch (s.box.impl) {
      | Some(impl) => (s.types, impl)
      | None => (client(s), "A")
      };
    let source =
      before
      ++ fmt(
           {|module B:{module M:%s;let x:%s.T;let read:%s.T -> Int}={module M=%s;let x="bad";let read(t)=3} in B.read(B.x)|},
           s.box.view,
           m,
           m,
           impl,
         );
    read_mismatch("String", source);
  };

  /* Two such modules can be compared exactly if nothing is hidden and no
     value is a function. */
  let is_compared_the_same = (~with_function, s) => {
    let refused = why =>
      equality_error(
        client(s) ++ "A==A",
        String.is_substring(~substring=why),
      );
    if (hides_anything(s)) {
      refused("hides type");
    } else if (with_function) {
      refused("function");
    } else {
      gives(s, "A==A", "true");
    };
  };
};

let spell_box =
    (~direct, ~with_function, (route, hide, int_, named)): Computed.spelled => {
  let (rep, x, read) =
    int_ ? ("Int", "3", "t") : ("Bool", "true", "if t then 3 else 0");
  let types = "type F(a)=[a]; type V=F(T); type U=+Nil+Cons(T,U)";
  let read_item = item => with_function ? "; " ++ item : "";
  let signature = head =>
    fmt(
      "{type %s; %s; let x:T; let u:U%s}",
      head,
      types,
      read_item("let read:T -> Int"),
    );
  let s = signature(hide ? "T" : "T=" ++ rep);
  let body =
    fmt(
      "{type T=%s; %s; let x=%s; let u=Cons(%s,Nil)%s}",
      rep,
      types,
      x,
      x,
      read_item(fmt("let read(t:T)=%s", read)),
    );
  let (pre, argument) = named ? ("type H=" ++ s ++ " in ", "H") : ("", s);
  let box = Programs.computed_box(~direct, ~argument, ~body, route);
  {
    hides: hide,
    x,
    types: pre ++ box.intro,
    box,
    leaf: t => signature("T=" ++ t),
  };
};

let computed_signatures = {
  let spelled = (~direct, ((_, with_function, _), route, hide, int_, named)) =>
    spell_box(~direct, ~with_function, (route, hide, int_, named));
  /* Each property, and whether S has a member that is a function */
  let properties =
    Computed.[
      ("declarations", true, declares_the_same),
      ("hiding", true, hides_the_same),
      ("use", true, is_used_the_same),
      ("case", true, is_matched_the_same),
      ("the inspector", true, says_a_head),
      ("a second seal", true, is_sealed_the_same),
      ("calls", true, is_called_the_same),
      ("sharing", true, is_shared_the_same),
      ("projection", true, is_projected_the_same),
      ("refusal", true, refuses_the_same),
      ("a function", true, is_compared_the_same(~with_function=true)),
      ("equality", false, is_compared_the_same(~with_function=false)),
    ];
  let asked =
    List.map(properties, ~f=((name, _, _)) =>
      (name, QuickAndSlow.aim(~minimum=1, "property: " ++ name))
    );
  let routes = Programs.route_aims(~finite=false, ~minimum=1);
  let hidden = QuickAndSlow.aim(~minimum=1, "an abstract type");
  let public = QuickAndSlow.aim(~minimum=1, "a manifest type");
  let gen = {
    open QCheck.Gen;
    let+ property = oneof_list(properties)
    and+ route = Programs.gen_route
    and+ hide = bool
    and+ int_ = bool
    and+ named = bool;
    (property, route, hide, int_, named);
  };
  QuickAndSlow.law(
    ~quick=2,
    ~count=960,
    ~parts=8,
    ~aims=[hidden, public, ...List.map(routes @ asked, ~f=snd)],
    "computing a signature preserves its declarations, hiding and errors",
    QCheck.make(
      ~shrink=
        ((property, route, hide, int_, named), yield) =>
          Programs.shrink_route(route, r =>
            yield((property, r, hide, int_, named))
          ),
      ~print=
        (((name, _, _), _, _, _, _) as d) =>
          name ++ " of " ++ Computed.client(spelled(~direct=false, d)),
      gen,
    ),
    (((name, _, holds), route, hide, _, _) as d) => {
      holds(spelled(~direct=true, d));
      holds(spelled(~direct=false, d));
      List.iter(
        [
          hide ? hidden : public,
          List.Assoc.find_exn(asked, name, ~equal=String.equal),
          ...Programs.drawn(routes, route),
        ],
        ~f=QuickAndSlow.reach,
      );
      true;
    },
  );
};

let signature_clients =
  Programs.SignaturePrograms.law(
    "a computed signature gives its client the declared types and errors",
    ({ source, observation, _ }) =>
    switch (observation) {
    | Accept => ignore(clean(~reader=Programs.parse, source))
    | Mismatch(ty) => read_mismatch(ty, source)
    | Unbound(f, m) =>
      let { errors, _ } = check(~reader=Programs.parse, source);
      let missing = name => "Variable " ++ name ++ " is not bound";
      if (List.length(errors) != 2
          || !
               List.for_all([f, m], ~f=name =>
                 List.exists(
                   errors,
                   ~f=String.is_substring(~substring=missing(name)),
                 )
               )) {
        fail(
          source,
          "expected both roots unbound\n" ++ String.concat(~sep="\n", errors),
        );
      };
    | Gap(first) =>
      let printed = Test_ModulePrinting.format_twice(source);
      expect(
        source,
        "a comment between two members",
        "{\n  "
        ++ first
        ++ "\n  # c # "
        ++ Haz3lcore.Token.concave_hole_marker
        ++ "\n  let y = x + 1\n}",
        printed,
      );
    | Captured(path) => Test_ModuleDisplay.check_call((source, path, ""))
    }
  );

/* Only the value x can hide a type. It gets its type via the sibling K. */
let projected_sibling =
  Alcotest.test_case("Hiding through a projected sibling", `Quick, () =>
    List.iter(
      [("Int", false), ("{type U}", true)],
      ~f=((arg, hidden)) => {
        let source =
          "type R(a) = {type T = {module K : {type S = a}; let x : K.S}} in "
          ++ "type B(s) = {let i : R(s)..T} in "
          ++ "fun (it : B("
          ++ arg
          ++ ")) -> it";
        let (ctx, ty) = at_it(clean(source));
        Alcotest.(check(bool, source, hidden, Typ.hides_members(ctx, ty)));
      },
    )
  );

/* What a type under a module hides depends on the arguments of its signature, and on
   whether the path to it is open, and not on what was asked of another module of the
   same signature. */
let siblings_in_two_modules =
  Alcotest.test_case(
    "Hiding through a sibling in each of two modules", `Quick, () =>
    List.iter(
      [
        ("p.T", false, false),
        ("q.T", true, true),
        ("(p.T, p.T)", false, false),
        ("(p.T, q.T)", true, true),
        ("(q.T, p.T)", true, true),
        ("c.T", false, false),
        ("f@<?>.T", false, true),
        ("(c.T, f@<?>.T)", false, true),
        ("(f@<?>.T, c.T)", false, true),
      ],
      ~f=((it, hides, by_a_hole)) => {
        let source =
          "type B(a) = {module K : {type S = a}; type T = {let x : K.S}} in "
          ++ "type C = {module K : {type S}; type T = {let x : K.S}} in "
          ++ "fun (p : B(Int)) -> fun (q : B({type U})) -> "
          ++ "fun (c : C) -> fun (f : poly a -> C) -> let g = fun (it : "
          ++ it
          ++ ") -> it in 1";
        let (ctx, ty) = at_it(clean(source));
        Alcotest.(check(bool, source, hides, Typ.hides_members(ctx, ty)));
        Alcotest.(
          check(
            bool,
            source ++ ", once its holes are filled",
            by_a_hole,
            Typ.hides_members(~by_a_hole=true, ctx, ty),
          )
        );
      },
    )
  );

/* `module m = { A = …; N = { B = m.A } }`: a member is written from the module, at
   any depth, so that it is right for whoever has the module by another name. */
let members_of_a_name =
  Alcotest.test_case(
    "A module's members are known from it",
    `Quick,
    () => {
      let m = TyVar.at("m", Binder(Id.mk()));
      let entry: Ctx.var_entry = {
        name: m,
        id: Id.invalid,
        typ: Typ.temp(Unknown(Internal)),
        custom_statics: None,
        known: Known.nothing,
      };
      let scope = Ctx.extend(Ctx.empty, VarEntry(entry));
      let a = root => Typ.project(~last=ModuleStep, Typ.temp(root), ["A"]);
      let known = path =>
        Known.members([
          ("A", Known.nothing),
          ("N", Known.members([("B", Known.at(path))])),
        ]);
      let paths = k => List.map(Known.paths(k), ~f=Typ.show);
      let found = Path.bind(~ctx=scope, ~scope, [(m, known(a(Var(m))))]);
      Alcotest.(
        check(
          list(string),
          "from the module",
          paths(known(a(Path(This)))),
          Ctx.TyVarMap.find(found, m)
          |> Option.value_map(~default=[], ~f=paths),
        )
      );
    },
  );

/* Changing A from P to Q and undoing it changes the first name of
   R.N.B, even when the binders and the whole of R are reused. */
let first_name_after_edit =
  Alcotest.test_case(
    "A shared submodule follows the current definition of its alias",
    `Quick,
    () => {
      let bind = (ctx, name) =>
        Typ.bind_var(
          ctx,
          ~name,
          ~id=Id.mk(),
          ~typ=Typ.temp(Unknown(Internal)),
          (),
        );
      let (ctx, p) = bind(Ctx.empty, "P");
      let (ctx, q) = bind(ctx, "Q");
      let (ctx, a) = bind(ctx, "A");
      let (ctx, r) = bind(ctx, "R");
      let path = x => Typ.temp(Var(x));
      let alias = x =>
        Ctx.note_known(
          Ctx.TyVarMap.set(
            Ctx.TyVarMap.empty,
            ~key=a,
            ~data=Known.at(path(x)),
          ),
          ctx,
        );
      let before = alias(p);
      let after = alias(q);
      let n = Known.members([("B", Known.at(path(a)))]);
      let k = Known.members([("N", n)]);
      let check = (ctx, x) => {
        let names = Path.bind(~ctx, ~scope=ctx, [(r, k)]);
        let found =
          Ctx.TyVarMap.find(names, r)
          |> Option.value_map(~default=[], ~f=Known.paths);
        let typ =
          Alcotest.testable(Fmt.of_to_string(Typ.show), Typ.fast_equal);
        Alcotest.(
          check(list(typ), "first name of R.N.B", [path(x)], found)
        );
      };
      check(before, p);
      check(after, q);
      check(before, p);
    },
  );

let tests = {
  Abstract.(
    "Module name laws",
    List.concat(
      visible
      @ [reynolds]
      @ entries
      @ hidden_laws
      @ [
        calls,
        parameter_groups,
        tuple_law,
        only_tuple_law,
        shared_type_law,
        named_entries_law,
        nested_law,
        constant_law,
        short_visible_law,
        short_calls,
        computed_signatures,
        signature_clients,
        [
          projected_sibling,
          siblings_in_two_modules,
          members_of_a_name,
          first_name_after_edit,
          entry_of_a_parameter,
        ],
      ],
    ),
  );
};
