/* A module brings its type of the same name along (#4106): after
   `module Stack = { type Stack = … }`, the type `Stack` is short for `Stack.Stack`. */

open Alcotest;
open Language;
module Gen = QCheck.Gen;

/* ---- The properties ---- */

/* What is said of a program: its errors, its type and its value. */
type said = {
  errors: list(string),
  typ: string,
  value: string,
};

/* A program in which modules bring types along, in the ways to write it. */
type spelling =
  /* Each use of such a type by its short name: `X`, and `G.X` from outside of a module G. */
  | Short
  /* Each as the path that it is short for: `X.X` and `G.X.X`. */
  | Path_written_out
  /* Short, with the alias `type X = X.X` after each definition that brings a type. */
  | Alias_written;
type program = spelling => string;

/* THE LAW. A short name means the path: writing each use out changes neither the errors
   of a program nor its type nor its value. */
let short_names_mean_their_paths = (~said: string => said, p: program) =>
  Poly.(said(p(Short)) == said(p(Path_written_out)));

/* THE LAW OF THE ALIAS. A module's definition in a program says as much as with the
   alias written after it. */
let a_module_writes_its_alias = (~said: string => said, p: program) =>
  Poly.(said(p(Short)) == said(p(Alias_written)));

/* THE LAW OF HOLES. Nothing is wrong with a correct program that uses short names after
   a part of it has become a hole. */
let a_hole_adds_no_error = (~errors: string => list(string), correct, holed) =>
  !List.is_empty(errors(correct)) || List.is_empty(errors(holed));

/* ---- How programs are read ---- */

let names = ["M", "N"];
/* A message shows the name that the program has. They are the same but for that. */
let as_short = text => {
  let rec go = text => {
    let shorter =
      List.fold(names, ~init=text, ~f=(text, x) =>
        String.substr_replace_all(text, ~pattern=x ++ "." ++ x, ~with_=x)
      );
    String.equal(shorter, text) ? text : go(shorter);
  };
  go(text);
};
let statics = program =>
  Test_Statics_Prelude.statics(Test_ModuleDesign.read(program));
let errors = program => Haz3lcore.ErrorPrint.all(statics(program));
let typ_of = (exp): (Ctx.t, Typ.t) =>
  switch (
    Statics.Map.lookup(Exp.rep_id(exp), Test_Statics_Prelude.statics(exp))
  ) {
  | Some(InfoExp({ syn_ty, ctx, _ })) => (ctx, syn_ty)
  | _ => Alcotest.fail("no type")
  };
let said = (program): said => {
  let exp = Test_ModuleDesign.read(program);
  let (ctx, typ) = typ_of(exp);
  {
    errors:
      List.map(
        Haz3lcore.ErrorPrint.all(Test_Statics_Prelude.statics(exp)),
        ~f=as_short,
      )
      |> List.sort(~compare=String.compare),
    /* What the type is: an alias with a parameter that goes out of scope is shown as
       its definition applied, a path as the result. */
    typ: as_short(Typ.pretty_print(Typ.normalize(ctx, typ))),
    value:
      Test_Evaluator_Prelude.(
        as_short(printed_with_ascriptions(evaluate(elaborate(exp))))
      ),
  };
};

/* ---- The programs ---- */

/* How a program is printed: with short names or not, and with the part that has the
   number [hole] as one. */
type printer = {
  spelling,
  hole: int,
  mutable parts: int,
};
type text = printer => string;
let fixed = (s): text => _ => s;
let (++++) = (a: text, b: text): text =>
  p => {
    let a = a(p);
    a ++ b(p);
  };
/* A part that can become a hole. */
let part = (text: text): text =>
  p => {
    let n = p.parts;
    p.parts = n + 1;
    let text = text(p);
    p.hole == n ? "?" : text;
  };
/* As it is, with no part that can become a hole. */
let whole = (text: text): text =>
  p =>
    text({
      ...p,
      hole: (-1),
      parts: 0,
    });
let print = (~spelling, ~hole=(-1), text: text) =>
  text({
    spelling,
    hole,
    parts: 0,
  });
let count_parts = (text: text) => {
  let p = {
    spelling: Short,
    hole: (-1),
    parts: 0,
  };
  ignore(text(p));
  p.parts;
};

/* The model. What a scope, a module or a signature has, the newest first. A type is what
   it is defined as, also an abstract one, whose definition only the model knows. */
type entry =
  | Type(type_)
  | Value(string, string)
  /* Whether it brings its type along: not in a signature that had a type of the name already. */
  | Module(string, members, bool)
and type_ = {
  name: string,
  /* With a parameter it is a pair of that and [is]. */
  has_parameter: bool,
  is: string,
  abstract: bool,
}
and members = {
  entries: list(entry),
  /* An unfinished item may be anything. */
  unfinished: bool,
};

/* A way to write a type, and what it is. */
type use = {
  text,
  /* The name that it starts with. */
  head: string,
  short_name: bool,
  is: string,
  abstract: bool,
};
let bases = [("Int", "1"), ("Bool", "true"), ("String", {|"s"|})];
let unknown = "?";
let rec value_of = is =>
  switch (List.Assoc.find(bases, is, ~equal=String.equal)) {
  | Some(v) => v
  | None when String.equal(is, unknown) => "1"
  /* The only other types are of a parameter. */
  | None =>
    "(1, "
    ++ value_of(
         String.chop_prefix_exn(is, ~prefix="(Int, ")
         |> String.chop_suffix_exn(~suffix=")"),
       )
    ++ ")"
  };

let own_type = ({ entries, _ }, x) =>
  List.find_map(
    entries,
    ~f=
      fun
      | Type(t) when String.equal(t.name, x) => Some(t)
      | _ => None,
  );
let own_module = ({ entries, _ }, x) =>
  List.find_map(
    entries,
    ~f=
      fun
      | Module(m, members, _) when String.equal(m, x) => Some(members)
      | _ => None,
  );
let use_of = (~head, ~short, ~long, t: option(type_)) => {
  let (argument, is, abstract) =
    switch (t) {
    | None => ("", unknown, false)
    | Some({ has_parameter: true, is, abstract, _ }) => (
        "(Int)",
        "(Int, " ++ is ++ ")",
        abstract,
      )
    | Some({ is, abstract, _ }) => ("", is, abstract)
    };
  {
    text: p =>
      (
        switch (p.spelling) {
        | Short
        | Alias_written => short
        | Path_written_out => long
        }
      )
      ++ argument,
    head,
    short_name: !String.equal(short, long),
    is,
    abstract,
  };
};
/* The type that a module brings along, for what is written [short] and [long]. None if
   it has no such type. */
let brought = (~head, ~short, x, members) => {
  let use = use_of(~head, ~short, ~long=short ++ "." ++ x);
  switch (own_type(members, x)) {
  | Some(t) => Some(use(Some(t)))
  | None => members.unfinished ? Some(use(None)) : None
  };
};
/* Each type that can be written where [scope] is. */
let uses = (scope): list(use) => {
  let rec through = (~head, path, members) =>
    List.concat_map(
      names @ ["T"],
      ~f=x => {
        let at = path ++ "." ++ x;
        let inside = own_module(members, x);
        (
          switch (own_type(members, x)) {
          | Some(t) => [use_of(~head, ~short=at, ~long=at, Some(t))]
          | None when members.unfinished => []
          | None =>
            Option.bind(inside, ~f=brought(~head, ~short=at, x))
            |> Option.to_list
          }
        )
        @ Option.value_map(inside, ~default=[], ~f=through(~head, at));
      },
    );
  /* [shadowed]: whether a newer module of the name is in the way of the path, though not
     of the short name. Then there is no path to compare that with. */
  let rec here = (~shadowed=false, x, entries) =>
    switch (entries) {
    | [] => None
    | [Type(t), ..._] when String.equal(t.name, x) =>
      Some(use_of(~head=x, ~short=x, ~long=x, Some(t)))
    | [Module(m, members, brings), ...rest] when String.equal(m, x) =>
      switch (brings ? brought(~head=x, ~short=x, x, members) : None) {
      | Some(use) => shadowed ? None : Some(use)
      | None => here(~shadowed=true, x, rest)
      }
    | [Type(_) | Value(_) | Module(_), ...rest] => here(~shadowed, x, rest)
    };
  List.filter_map(names @ ["T"], ~f=x => here(x, scope))
  @ List.concat_map(names, ~f=x =>
      own_module(
        {
          entries: scope,
          unfinished: false,
        },
        x,
      )
      |> Option.value_map(~default=[], ~f=through(~head=x, x))
    );
};

type item = {
  text,
  entry,
  /* What a signature says of it, in the scope of the items before it there. */
  declares: list(entry) => Gen.t((text, entry)),
};

/* Short names often, as they are what this is about. */
let gen_use = (~but=_ => false, ~is=?, scope): Gen.t(option(use)) =>
  switch (
    List.filter(uses(scope), ~f=u =>
      !but(u)
      && Option.value_map(is, ~default=true, ~f=is => String.equal(is, u.is))
    )
  ) {
  | [] => Gen.return(None)
  | found =>
    Gen.(
      map(
        Option.some,
        oneof_list_weighted(
          List.map(found, ~f=u => (u.short_name ? 5 : 1, u)),
        ),
      )
    )
  };
let gen_base = Gen.oneof_list(List.map(bases, ~f=fst));
let space = (sep, texts: list(text)): text =>
  p => List.map(texts, ~f=t => t(p)) |> String.concat(~sep);

let gen_type = (~own, scope): Gen.t(item) => {
  open Gen;
  let* name =
    oneof_list_weighted(
      [(1, "T"), (1, "M"), (1, "N")]
      @ Option.value_map(own, ~default=[], ~f=m => [(6, m)]),
    );
  let* base = gen_base;
  let* has_parameter = oneof_list_weighted([(3, false), (1, true)]);
  /* By a name, but not by its own, which would be the type itself. */
  let* by_name =
    gen_use(
      ~but=u => String.equal(u.head, name) || u.abstract,
      ~is=base,
      scope,
    );
  let* by_name = oneof_list([None, by_name]);
  let defined =
    Option.value_map(by_name, ~default=fixed(base), ~f=u => u.text);
  let header = "type " ++ name ++ (has_parameter ? "(a)" : "");
  let definition =
    has_parameter
      ? fixed("(a, ") ++++ defined ++++ fixed(")") : part(defined);
  let t = {
    name,
    has_parameter,
    is: base,
    abstract: false,
  };
  let text = fixed(header ++ " = ") ++++ definition;
  return({
    text,
    entry: Type(t),
    declares: _ =>
      map(
        abstract =>
          (
            fixed(
              abstract
                ? header
                : header
                  ++ " = "
                  ++ (has_parameter ? "(a, " ++ base ++ ")" : base),
            ),
            Type({
              ...t,
              abstract,
            }),
          ),
        bool,
      ),
  });
};

let gen_value = (~x, scope): Gen.t(item) => {
  open Gen;
  let* base = gen_base;
  let* use = gen_use(~but=u => u.abstract, scope);
  let (text, is) =
    switch (use) {
    | Some({ text, is, _ }) => (text, is)
    | None => (fixed(base), base)
    };
  let text =
    fixed("let " ++ x ++ " : ") ++++ text ++++ fixed(" = " ++ value_of(is));
  return({
    text,
    entry: Value(x, is),
    declares: scope =>
      map(
        use =>
          (
            fixed("let " ++ x ++ " : ")
            ++++ Option.value_map(
                   use, ~default=fixed(is), ~f=({ text, _ }: use) =>
                   text
                 ),
            Value(x, is),
          ),
        gen_use(~is, scope),
      ),
  });
};

/* The signature of some items, where it can have them all. */
let gen_signature = (~outer, items): Gen.t((text, members)) => {
  open Gen;
  let rec go = (own, texts, items) =>
    switch (items) {
    | [] =>
      return((
        fixed("{ ") ++++ space("; ", List.rev(texts)) ++++ fixed(" }"),
        {
          entries: own,
          unfinished: false,
        },
      ))
    | [item, ...rest] =>
      let* (text, entry) = item.declares(own @ outer);
      /* A signature has one type of a name: the first. */
      let entry =
        switch (entry) {
        | Module(m, members, _) =>
          let has_type =
            own_type(
              {
                entries: own,
                unfinished: false,
              },
              m,
            );
          Module(m, members, Option.is_none(has_type));
        | Type(_)
        | Value(_) => entry
        };
      go([entry, ...own], [text, ...texts], rest);
    };
  go([], [], items);
};
let has_one_of_each = items =>
  !
    List.contains_dup(
      List.map(items, ~f=item =>
        switch (item.entry) {
        | Type({ name, _ }) => "type " ++ name
        | Value(x, _) => "let " ++ x
        | Module(m, _, _) => "module " ++ m
        }
      ),
      ~compare=String.compare,
    );

/* [in_sealed]: whether a module around these has a signature. That is then what the items
   see of a module without one, too: a hole in it is no type that may still come, and
   counts as an item that is missing.
   [twice]: whether a module can have two items of one name. A hole in place of the second
   leaves the first, of another type, so that what follows is wrong with any spelling. */
let rec gen_items =
        (~in_sealed, ~twice, ~depth, ~own, scope): Gen.t(list(item)) => {
  open Gen;
  let rec go = (n, items, entries) =>
    if (n == 0) {
      return(List.rev(items));
    } else {
      let scope = entries @ scope;
      let* item =
        oneof_weighted(
          [
            (3, gen_type(~own, scope)),
            (3, gen_value(~x="x" ++ Int.to_string(n), scope)),
          ]
          @ (
            depth > 0
              ? [
                (4, gen_module(~in_sealed, ~twice, ~depth=depth - 1, scope)),
              ]
              : []
          ),
        );
      twice || has_one_of_each([item, ...items])
        ? go(n - 1, [item, ...items], [item.entry, ...entries])
        : go(n - 1, items, entries);
    };
  let* n = int_range(1, 4);
  go(n, [], []);
}
and gen_module = (~in_sealed=false, ~twice, ~depth, scope): Gen.t(item) => {
  open Gen;
  let* m = oneof_list(names);
  let module_item = (~annotation=?, definition, members, signature) => {
    let text =
      fixed("module " ++ m)
      ++++ Option.value(annotation, ~default=fixed(""))
      ++++ fixed(" = ")
      ++++ definition;
    {
      text: in_sealed && Option.is_none(annotation) ? whole(text) : text,
      entry: Module(m, members, true),
      declares: scope => {
        let+ (text, members) = signature(scope);
        (
          fixed("module " ++ m ++ " : ") ++++ text,
          Module(m, members, true),
        );
      },
    };
  };
  let written_out = {
    let* is_sealed = bool;
    let* items =
      gen_items(
        ~in_sealed=in_sealed || is_sealed,
        ~twice=twice && !is_sealed,
        ~depth,
        ~own=Some(m),
        scope,
      );
    let* hole =
      oneof_list_weighted([
        (8, None),
        (in_sealed && !is_sealed ? 0 : 1, Some("?")),
        (in_sealed && !is_sealed ? 0 : 1, Some("type ? = Int")),
      ]);
    let last = List.length(items) - 1;
    let signature = scope => gen_signature(~outer=scope, items);
    let texts =
      List.mapi(items, ~f=(i, { text, entry, _ }) =>
        switch (entry) {
        | Type(_)
        | Value(_) when i == last => part(text)
        /* A longer path, `G.M.T`, does not find the module in a hole. */
        | Type(_)
        | Value(_)
        | Module(_) => text
        }
      )
      @ Option.value_map(hole, ~default=[], ~f=h => [fixed(h)]);
    let definition =
      part(fixed("{ ") ++++ space("; ", texts) ++++ fixed(" }"));
    if (is_sealed) {
      let+ (text, members) = signature(scope);
      module_item(
        ~annotation=fixed(" : ") ++++ part(text), definition, members, scope
        /* The same text, unless a name can mean something else in the signature around
           it: a type of the signature comes before one that a module brings. */
        =>
          return((
            List.exists(
              scope,
              ~f=
                fun
                | Module(_, _, brings) => !brings
                | Type(_)
                | Value(_) => false,
            )
              ? fixed(unknown) : text,
            members,
          ))
        );
    } else {
      let members = {
        entries: List.rev_map(items, ~f=item => item.entry),
        unfinished: Option.is_some(hole),
      };
      return(
        module_item(definition, members, scope =>
          has_one_of_each(items)
            ? signature(scope) : return((fixed(unknown), members))
        ),
      );
    };
  };
  let in_scope =
    List.filter_map(names, ~f=x =>
      own_module(
        {
          entries: scope,
          unfinished: false,
        },
        x,
      )
      |> Option.map(~f=members => (x, members))
    );
  let second_name = {
    let+ (x, members) = oneof_list(in_scope);
    module_item(fixed(x), members, _ => return((fixed(unknown), members)));
  };
  let a_hole =
    return(
      module_item(
        fixed(unknown),
        {
          entries: [],
          unfinished: true,
        },
        _ =>
        return((
          fixed(unknown),
          {
            entries: [],
            unfinished: true,
          },
        ))
      ),
    );
  oneof_weighted(
    [(8, written_out), (1, a_hole)]
    @ (List.is_empty(in_scope) ? [] : [(1, second_name)]),
  );
};

/* A definition in a program, and the alias of the type that it brings along. */
let with_alias = ({ text, entry, _ }: item): text => {
  let alias =
    switch (entry) {
    | Module(x, members, true) =>
      Option.is_some(brought(~head=x, ~short=x, x, members))
        ? Printf.sprintf(" in type %s = %s.%s", x, x, x) : ""
    | Module(_)
    | Type(_)
    | Value(_) => ""
    };
  text
  ++++ (
    p =>
      switch (p.spelling) {
      | Alias_written => alias
      | Short
      | Path_written_out => ""
      }
  );
};
type drawn = {
  text,
  /* Which part becomes a hole. */
  place: int,
};
/* [ill]: whether some uses are of another type. */
let gen_program = (~ill): Gen.t(drawn) => {
  open Gen;
  let* items =
    gen_items(~in_sealed=false, ~twice=ill, ~depth=2, ~own=None, []);
  let* last =
    gen_module(~twice=ill, ~depth=1, List.rev_map(items, ~f=i => i.entry));
  let items = items @ [last];
  let scope = List.rev_map(items, ~f=item => item.entry);
  let found = uses(scope);
  let gen_result = {
    let* u =
      oneof_list_weighted(
        List.map(found, ~f=u => (u.short_name ? 5 : 1, u)),
      );
    let* other = gen_base;
    let* is_ill =
      ill ? oneof_list_weighted([(4, false), (1, true)]) : return(false);
    return(
      u.abstract
        ? fixed("(fun (v : ") ++++ u.text ++++ fixed(") -> v)")
        : fixed("(" ++ value_of(is_ill ? other : u.is) ++ " : ")
          ++++ u.text
          ++++ fixed(")"),
    );
  };
  let* results =
    List.is_empty(found)
      ? return([]) : list_size(int_range(1, 3), gen_result);
  let+ place = int_bound(1000);
  {
    text:
      space(" in ", List.map(items, ~f=with_alias))
      ++++ fixed(" in (")
      ++++ space(", ", results @ [fixed("0")])
      ++++ fixed(")"),
    place,
  };
};
let short = ({ text, _ }) => print(~spelling=Short, text);
let long = ({ text, _ }) => print(~spelling=Path_written_out, text);
let holed = ({ text, place }) =>
  print(~spelling=Short, ~hole=place % max(1, count_parts(text)), text);
let has_short_name = drawn => !String.equal(short(drawn), long(drawn));

let show_said = ({ errors, typ, value }) =>
  String.concat(~sep="\n", [typ, value, ...errors]);
/* That [holds], for programs of which most are told apart by [other]. */
let law_of_spellings = (~quick, ~other, name, holds) => {
  let differs = QuickAndSlow.aim(~minimum=350, "written in two ways");
  let correct = QuickAndSlow.aim(~minimum=200, "of them without an error");
  QuickAndSlow.law(
    ~quick,
    ~count=500,
    ~parts=5,
    ~aims=[differs, correct],
    name,
    QCheck.make(
      ~print=({ text, _ }) => print(~spelling=Short, text),
      gen_program(~ill=true),
    ),
    ({ text, _ }) => {
      let p: program = spelling => print(~spelling, text);
      let (a, b) = (p(Short), p(other));
      if (!String.equal(a, b)) {
        QuickAndSlow.reach(differs);
        if (List.is_empty(errors(a))) {
          QuickAndSlow.reach(correct);
        };
      };
      holds(~said, p)
      || fail(
           String.concat(
             ~sep="\n",
             [a, show_said(said(a)), "but", b, show_said(said(b))],
           ),
         );
    },
  );
};
let law =
  law_of_spellings(
    ~quick=4,
    ~other=Path_written_out,
    "a short name means the path that it is short for",
    short_names_mean_their_paths,
  );
let law_of_the_alias =
  law_of_spellings(
    ~quick=4,
    ~other=Alias_written,
    "a module's definition writes the alias of its type",
    a_module_writes_its_alias,
  );
let law_of_holes = {
  let used = QuickAndSlow.aim(~minimum=300, "correct, with a short name");
  QuickAndSlow.law(
    ~quick=8,
    ~count=500,
    ~parts=5,
    ~aims=[used],
    "a hole adds no error where a module brings its type along",
    QCheck.make(
      ~print=drawn => short(drawn) ++ "\n" ++ holed(drawn),
      gen_program(~ill=false),
    ),
    drawn => {
      let (correct, holed) = (short(drawn), holed(drawn));
      if (has_short_name(drawn) && List.is_empty(errors(correct))) {
        QuickAndSlow.reach(used);
      };
      a_hole_adds_no_error(~errors, correct, holed)
      || fail(String.concat(~sep="\n", [correct, holed, ...errors(holed)]));
    },
  );
};

/* ---- Examples ---- */

/* What a program gives, or what it is an error for. */
type gives =
  | Gives(string)
  | Error(string);
let examples = [
  (
    "a stack with an abstract type",
    "module Stack : { type Stack; let empty : Stack; let push : (Int, Stack) -> Stack } = { type Stack = [Int]; let empty = []; let push = fun (x, s) -> x::s } in let s : Stack = Stack.push(1, Stack.empty) in s",
    Gives("[1]"),
  ),
  (
    "an abstract type stays abstract",
    "module Stack : { type Stack; let empty : Stack } = { type Stack = [Int]; let empty = [] } in let s : Stack = [1] in s",
    Error("Stack"),
  ),
  (
    "a parameter",
    "module Box = { type Box(a) = (a, a) } in let b : Box(Int) = (1, 2) in b",
    Gives("(1, 2)"),
  ),
  (
    "the signature is read in the scope before the module",
    "type P = Bool in module P : { let x : P } = { type P = Int; let x = true } in let y : P = P.x in y",
    Gives("true"),
  ),
  (
    "so is the definition",
    "type P = Bool in module P = { let x : P = true; type P = Int } in (P.x, (1 : P))",
    Gives("(true, 1)"),
  ),
  (
    "a type that the signature does not show does not come along",
    "module P : { let x : Int } = { type P = Int; let x = 1 } in (1 : P)",
    Error("P is a module, not a type"),
  ),
  (
    "a later item",
    "{ module P = { type P = Int }; let x : P = 1 }.x",
    Gives("1"),
  ),
  (
    "a later item of a signature",
    "type P = Bool in let m : { module P : { type P = Int }; let x : P } = { module P = { type P = Int }; let x = 1 } in m.x + 1",
    Gives("2"),
  ),
  (
    "a longer path",
    "let g = { module P = { type P = Int } } in let x : g.P = 1 in x",
    Gives("1"),
  ),
  (
    "a longer path, through a signature written in it",
    "module G = { module P = { type P = Int } } in let x : (G : { module P : { type P = Int } }).P = 1 in x",
    Gives("1"),
  ),
  (
    "in a longer path what is written wins",
    "module G = { type P = Bool; module P = { type P = Int } } in ((true : G.P), (1 : G.P.P))",
    Gives("(true, 1)"),
  ),
  (
    "the result of a module function",
    "module Sorted(O : { type O }) = { type Ints = [Int] } in module Up = { type O = Int } in module Ints = Sorted((Up : { type O })) in ([1] : Ints)",
    Gives("[1]"),
  ),
  (
    "a module function brings none",
    "module F(X : {}) = { type F = Int } in (1 : F)",
    Error("F"),
  ),
  (
    "a parameter brings none",
    "module F(X : { type X = Int }) = { let y : X = 1 } in 0",
    Error("X is a module, not a type"),
  ),
  (
    "a module without the type",
    "type P = Bool in module P = { let x = 1 } in (true : P)",
    Gives("true"),
  ),
  (
    "a hole as the module",
    "type P = Bool in module P = ? in let x : P = 1 in x",
    Gives("1"),
  ),
  (
    "a hole as a module in a signature",
    "let m : { module P : ? } = { module P = { type P = Int } } in let x : m.P = 1 in x",
    Gives("1"),
  ),
  (
    "an unfinished item",
    "type P = Bool in module P = { let x = 1; ? } in let x : P = 1 in x",
    Gives("1"),
  ),
  (
    "an unfinished item behind a signature",
    "module P : { let x : Int } = { let x = 1; ? } in let x : P = 1 in x",
    Error("P is a module, not a type"),
  ),
  (
    "an unfinished item behind a signature, in a longer path",
    "module G : { module P : { let x : Int } } = { module P = { let x = 1; ? } } in let x : G.P = 1 in x",
    Error("Module has no type member P"),
  ),
  (
    "a module with the type in an unfinished one, behind a signature",
    "module G : { module P : { type P = Int } } = { module P = { type P = Int }; ? } in (true : G.P)",
    Error("inconsistent type Bool"),
  ),
  (
    "the same beside a hole in the signature",
    "module G : { module P : { type P = Int }; module Q : ? } = { module P = { type P = Int }; module Q = {}; ? } in (true : G.P)",
    Error("inconsistent type Bool"),
  ),
  (
    "an unfinished item that can be no type",
    "type P = Bool in module P = { let ? = 1 } in let x : P = true in x",
    Gives("true"),
  ),
  (
    "constructors do not come along",
    "type T = Som(Bool) + Zip in module Opt = { type Opt = Non + Som(Int) } in Som(true)",
    Gives("Som(true)"),
  ),
  (
    "a constructor where the type is expected",
    "module Opt = { type Opt = Non + Som(Int) } in ((Som(1) : Opt), Opt.Som(2))",
    Gives("(Som(1), Som(2))"),
  ),
  (
    "a constructor where nothing is expected",
    "module Opt = { type Opt = Non + Som(Int) } in Som(1)",
    Error("Som"),
  ),
  (
    "a module's lowercase name in a signature",
    "let m : { module p : { let x : Int }; let id : p -> p } = { module p = { let x = 1 }; let id = fun x -> x } in m.id@<Int>(1)",
    Gives("1"),
  ),
];
let test_example = ((name, program, gives)) =>
  test_case(name, `Quick, () =>
    switch (gives) {
    | Gives(value) =>
      check(list(string), program, [], errors(program));
      check(
        string,
        program,
        value,
        Test_Evaluator_Prelude.(
          printed_with_ascriptions(
            evaluate(elaborate(Test_ModuleDesign.read(program))),
          )
        ),
      );
    | Error(part) =>
      check(
        bool,
        program ++ "\n" ++ String.concat(~sep="\n", errors(program)),
        true,
        List.exists(
          errors(program),
          ~f=String.is_substring(~substring=part),
        ),
      )
    }
  );

/* What a type is called where a module of the same name is in scope. */
let shown = [
  (
    "after a module that brings another type of the name along",
    "type T = Int in let x : T = 1 in { module T = { type T = Bool }; let y = x }",
    "{ module T : { type T = Bool }; let y : Int }",
  ),
  (
    "in a signature, the type that it declares itself",
    "{ type T = Int; let a : T = 1; module T = { type T = Bool }; let y = a }",
    "{ type T = Int; let a : T; module T : { type T = Bool }; let y : T }",
  ),
  (
    "outside of the module's scope",
    "module T = { type T = Bool } in { let y : T = true }",
    "{ let y : Bool }",
  ),
];
let test_shown = ((name, program, typ)) =>
  test_case("shown " ++ name, `Quick, () =>
    check(
      string,
      program,
      typ,
      Typ.pretty_print(snd(typ_of(Test_ModuleDesign.read(program)))),
    )
  );
/* #4088: the private `T` of the argument is no name in its signature, though a module
   of that name is. */
let sealed_argument =
  test_case(
    "the signature of a sealed argument (#4088)",
    `Quick,
    () => {
      let program = {|let f(m : { module T : {}; let x : ? }) = m.x("hello") in f({ type T = Int; module T = {}; let x : T -> Int = fun y -> y + 1 })|};
      let elaborated =
        Test_Evaluator_Prelude.(
          printed_with_ascriptions(
            elaborate(Test_ModuleDesign.read(program)),
          )
        );
      check(
        bool,
        elaborated,
        true,
        String.is_suffix(
          elaborated,
          ~suffix="}:{ module T:{}; let x:Int -> Int })",
        ),
      );
    },
  );

let tests = (
  "Statics.ModuleTypeNames",
  List.map(examples, ~f=test_example)
  @ List.map(shown, ~f=test_shown)
  @ [sealed_argument]
  @ law
  @ law_of_the_alias
  @ law_of_holes,
);
