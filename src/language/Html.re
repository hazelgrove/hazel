open Util;
module Fresh = IdTagged.FreshGrammar;

let words = (s: string): list(string) =>
  String.split_on_chars(s, ~on=[' ', '\n'])
  |> List.filter(~f=w => !String.is_empty(w));

/* === The type === */

let sum_type = (variants: list((string, Typ.t))): Typ.t =>
  variants
  |> List.map(~f=((name, arg)) =>
       ConstructorMap.Variant(
         name,
         ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ()),
         Some(arg),
       )
     )
  |> Fresh.Typ.sum;

let typ = (~action: Typ.t): Typ.t => {
  open Fresh.Typ;
  let attr =
    sum_type([
      ("Create", prod([string(), string()])),
      ("Value", string()),
      ("OnClick", action),
      ("OnInput", arrow(string(), action)),
    ]);
  /* The temporary id says that no program holds the binder. */
  rec_(
    Var(TyVar.of_written("HTML")) |> TPat.temp,
    sum_type([
      ("Text", string()),
      ("Node", prod([string(), list(attr), list(var("HTML"))])),
    ]),
  );
};

/* === Building === */

let ctor = (name: string): Exp.t => Fresh.Exp.constructor(name, None);
let applied = (name: string, arg: Exp.t): Exp.t =>
  Fresh.Exp.ap(Forward, ctor(name), arg);

let text = (s: string): Exp.t => applied("Text", Fresh.Exp.string(s));
let node = (tag: string, attrs: list(Exp.t), children: list(Exp.t)): Exp.t =>
  Fresh.Exp.(
    applied(
      "Node",
      tuple([string(tag), list_lit(attrs), list_lit(children)]),
    )
  );
let attr = (name: string, value: string): Exp.t =>
  Fresh.Exp.(applied("Create", tuple([string(name), string(value)])));
let value = (s: string): Exp.t => applied("Value", Fresh.Exp.string(s));
let on_click = (action: Exp.t): Exp.t => applied("OnClick", action);
let on_input = (handler: Exp.t): Exp.t => applied("OnInput", handler);

/* === Reading === */

type shape =
  | Ctor(string, option(Exp.t))
  | Str(string)
  | List(list(Exp.t))
  | Tuple(list(Exp.t))
  | Other;

/* What a value is, under the wrappers the evaluator may leave on it. The
   parts keep theirs: a handler needs its closure. */
let rec shape = (e: Exp.t): shape =>
  switch (e.term) {
  | Asc(e, _)
  | Closure(_, e)
  | Parens(e)
  | Projector(_, e) => shape(e)
  | Constructor(name, _) => Ctor(name, None)
  | Ap(_, fn, arg) =>
    switch (shape(fn)) {
    | Ctor(name, None) => Ctor(name, Some(arg))
    | Ctor(_, Some(_))
    | Str(_)
    | List(_)
    | Tuple(_)
    | Other => Other
    }
  | Atom(String(s)) => Str(s)
  | ListLit(es) => List(es)
  | Tuple(es) => Tuple(es)
  | Atom(Bool(_) | Int(_) | SInt(_) | Nat(_) | Float(_))
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | DrvQuote(_)
  | Fun(_)
  | TypFun(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Module(_)
  | ModuleExp(_) => Other
  };

let string_of_exp = (e: Exp.t): option(string) =>
  switch (shape(e)) {
  | Str(s) => Some(s)
  | Ctor(_)
  | List(_)
  | Tuple(_)
  | Other => None
  };

let list_of_exp = (e: Exp.t): option(list(Exp.t)) =>
  switch (shape(e)) {
  | List(es) => Some(es)
  | Ctor(_)
  | Str(_)
  | Tuple(_)
  | Other => None
  };

let tuple_of_exp = (e: Exp.t): option(list(Exp.t)) =>
  switch (shape(e)) {
  | Tuple(es) => Some(es)
  | Ctor(_)
  | Str(_)
  | List(_)
  | Other => None
  };

let ctor_of_exp = (e: Exp.t): option((string, option(Exp.t))) =>
  switch (shape(e)) {
  | Ctor(name, arg) => Some((name, arg))
  | Str(_)
  | List(_)
  | Tuple(_)
  | Other => None
  };

/* The name a value that is no HTML goes by in the text shown for it. */
let name_of = (e: Exp.t): string =>
  switch (ctor_of_exp(e)) {
  | Some((name, _)) => name
  | None => "not a constructor"
  };

type elem =
  | Text(string)
  | Element(string, list(Exp.t), list(Exp.t))
  | NotElement(string);

let elem_of_exp = (e: Exp.t): elem => {
  let parts =
    switch (ctor_of_exp(e)) {
    | Some(("Text", Some(arg))) =>
      Option.map(string_of_exp(arg), ~f=s => Text(s))
    | Some(("Node", Some(arg))) =>
      switch (tuple_of_exp(arg)) {
      | Some([tag, attrs, children]) =>
        Option.map3(
          string_of_exp(tag),
          list_of_exp(attrs),
          list_of_exp(children),
          ~f=(tag, attrs, children) =>
          Element(tag, attrs, children)
        )
      | Some(_)
      | None => None
      }
    | Some(_)
    | None => None
    };
  Option.value(parts, ~default=NotElement(name_of(e)));
};

type attr =
  | Attribute(string, string)
  | Value(string)
  | OnClick(Exp.t)
  | OnInput(Exp.t)
  | NotAttr(string);

let attr_of_exp = (e: Exp.t): attr => {
  let parts =
    switch (ctor_of_exp(e)) {
    | Some(("Create", Some(arg))) =>
      switch (tuple_of_exp(arg)) {
      | Some([name, value]) =>
        Option.map2(
          string_of_exp(name), string_of_exp(value), ~f=(name, value) =>
          Attribute(name, value)
        )
      | Some(_)
      | None => None
      }
    | Some(("Value", Some(arg))) =>
      Option.map(string_of_exp(arg), ~f=s => Value(s))
    | Some(("OnClick", Some(action))) => Some(OnClick(action))
    | Some(("OnInput", Some(handler))) => Some(OnInput(handler))
    | Some(_)
    | None => None
    };
  Option.value(parts, ~default=NotAttr(name_of(e)));
};
