open BuiltinsUtil;
module Fresh = IdTagged.FreshGrammar;
open Fresh.Typ;

let sum_type = (variants: list((string, option(Typ.t)))): Typ.t =>
  variants
  |> List.map(~f=((name, typ_opt)) =>
       ConstructorMap.Variant(
         name,
         ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ()),
         typ_opt,
       )
     )
  |> sum;

/* The binder of a builtin recursive type. Its temporary id says that no
   program holds it, so the binder is never shown as a link to a site. */
let builtin_binder = (name: string): TPat.t =>
  Var(TyVar.of_written(name)) |> TPat.temp;

let meta_type: Typ.t = sum_type([("$e", None), ("$v", None)]);

module Ord = {
  let t: Typ.t = sum_type([("Lt", None), ("Eq", None), ("Gt", None)]);
  /* `Ord` (the surface name). Used in builtin function signatures
     so the cursor inspector displays `(?, ?) -> Ord` rather than
     `(?, ?) -> + Lt + Eq + Gt`. Not parameterized, so the named
     form is just `Var("Ord")`. */
  let named: Typ.t = (Var(TyVar.of_written("Ord")): Typ.term) |> Typ.fresh;

  open IdTagged.FreshGrammar;
  let lt = Exp.constructor("Lt", Some(Some(t)));
  let eq = Exp.constructor("Eq", Some(Some(t)));
  let gt = Exp.constructor("Gt", Some(Some(t)));
  let lt_pat = Pat.constructor("Lt", Some(Some(t)));
  let eq_pat = Pat.constructor("Eq", Some(Some(t)));
  let gt_pat = Pat.constructor("Gt", Some(Some(t)));
};

/* `Option` and `Either` are parameterized in the prelude:

     Option : (Type) -> Type   ≡   abs a -> + None + Some(a)
     Either : (Type, Type) -> Type
                                 ≡   abs a, b -> + L(a) + R(b)

   The user's ctx holds them as `TypAbs`-bodied alias entries with
   `(Type, …) -> Type` kind, and the constructors get polymorphic
   schemas (`Some : poly a -> a -> Option(a)`, etc.) via
   `Ctx.add_ctrs_with_params`.

   The prelude functions (`option_map`, `option_bind`, etc.) stay
   *gradually typed* rather than polymorphic — their signatures use
   the applied form `Option(?)` / `Either(?, ?)` (which normalizes
   to a `Sum` whose payloads are `?`), and the constructor
   annotations baked into their `imp` Exps follow suit. */
let var_typ = (name: string): Typ.t =>
  Var(TyVar.of_written(name)) |> Typ.fresh;
let var_tpat = (name: string): TPat.t => builtin_binder(name);
let unknown_internal = Unknown(Internal) |> Typ.fresh;

module Option = {
  let params: list(TPat.t) = [var_tpat("a")];
  /* `+ None + Some(a)` — the alias body before the `TypAbs`
     wrapping. Used to derive both the stored alias type and the
     constructor map. */
  let body: Typ.t =
    sum_type([("None", None), ("Some", Some(var_typ("a")))]);
  /* The full parameterized alias type stored in the ctx:
     `TypAbs(a, body)` (kind `(Type) -> Type`). */
  let t: Typ.t = TypAbs(List.hd_exn(params), body) |> Typ.fresh;
  /* `Option(?)` — gradually-typed instance. Used in builtin
     function signatures (so the cursor inspector displays
     `(Option(?), ? -> ?) -> Option(?)` rather than the noisy
     `(+ None + Some(?), ? -> ?) -> + None + Some(?)`). The
     parameterized alias itself (`t` above) is what's registered in
     the user's typing ctx; the runtime annotations on the BUILTIN
     constructors are monomorphic-with-`?` because the BUILTIN
     functions are gradually typed. */
  let applied: Typ.t =
    TypParamAp(var_typ("Option"), unknown_internal) |> Typ.fresh;
  /* Normalized form `Sum[None, Some(?)]` used as constructor
     annotations baked into BUILTIN `imp` Exps. The runtime
     constructor-match and `DHExp.ty_comparable` traversals don't
     carry a ctx, so they can't resolve `Var("Option")` —
     pre-normalize here. */
  let applied_normalized: Typ.t =
    sum_type([("None", None), ("Some", Some(unknown_internal))]);

  open IdTagged.FreshGrammar;

  let none = Exp.constructor("None", Some(Some(applied_normalized)));

  let some =
    Exp.constructor(
      "Some",
      Some(Some(arrow(unknown_internal, applied_normalized))),
    );

  let pat_none = Pat.constructor("None", Some(Some(applied_normalized)));

  let pat_some =
    Pat.constructor(
      "Some",
      Some(Some(arrow(unknown_internal, applied_normalized))),
    );

  let builtins: list(hazel_fn) = [
    {
      str: {|fix option_map -> fun (opt, f) -> case opt
               | None => None
               | Some(x) => Some(f(x))
             end|},
      name: "option_map",
      arg:
        Prod([
          Unlabeled(applied),
          Unlabeled(arrow(unknown_internal, unknown_internal)),
        ]),
      ret: applied.term,
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "option_map",
              fn(
                Pat.tuple([Pat.var("opt"), Pat.var("f")]),
                match(
                  var("opt"),
                  [
                    (pat_none, none),
                    (
                      Pat.ap(pat_some, Pat.var("x")),
                      ap(Forward, some, ap(Forward, var("f"), var("x"))),
                    ),
                  ],
                ),
                None,
                Some("option_map+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix option_bind -> fun (opt, f) -> case opt
               | None => None
               | Some x => f(x)
             end|},
      name: "option_bind",
      arg:
        Prod([
          Unlabeled(applied),
          Unlabeled(arrow(unknown_internal, applied)),
        ]),
      ret: applied.term,
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "option_bind",
              fn(
                Pat.tuple([Pat.var("opt"), Pat.var("f")]),
                match(
                  var("opt"),
                  [
                    (pat_none, none),
                    (
                      Pat.ap(pat_some, Pat.var("x")),
                      ap(Forward, var("f"), var("x")),
                    ),
                  ],
                ),
                None,
                Some("option_bind+"),
              ),
            )
          )
        );
      },
    },
    {
      name: "option_to_list",
      arg: applied.term,
      ret: List(unknown_internal),
      str: {|fix option_to_list -> fun opt -> case opt
               | None => []
               | Some x => [x]
             end|},
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "option_to_list",
              fn(
                Pat.var("opt"),
                match(
                  var("opt"),
                  [
                    (pat_none, list_lit(~ty=unknown(Internal), [])),
                    (
                      Pat.ap(pat_some, Pat.var("x")),
                      list_lit(~ty=unknown(Internal), [var("x")]),
                    ),
                  ],
                ),
                None,
                Some("option_to_list+"),
              ),
            )
          )
        );
      },
    },
  ];
};

module Either = {
  let params: list(TPat.t) = [var_tpat("a"), var_tpat("b")];
  let body: Typ.t =
    sum_type([("L", Some(var_typ("a"))), ("R", Some(var_typ("b")))]);
  /* `TypAbs(Tuple([a, b]), body)` — the parameterized alias stored
     in the ctx with kind `(Type, Type) -> Type`. */
  let t: Typ.t = {
    let tuple_binder: TPat.t = Tuple(params) |> TPat.fresh;
    TypAbs(tuple_binder, body) |> Typ.fresh;
  };
  /* `Either(?, ?)` — gradually-typed instance used in builtin
     function signatures. Surface form for nice display. */
  let applied: Typ.t = {
    let args: Typ.t =
      TypTuple([unknown_internal, unknown_internal]) |> Typ.fresh;
    TypParamAp(var_typ("Either"), args) |> Typ.fresh;
  };
  /* Normalized form for runtime constructor annotations. */
  let applied_normalized: Typ.t =
    sum_type([
      ("L", Some(unknown_internal)),
      ("R", Some(unknown_internal)),
    ]);

  open IdTagged.FreshGrammar;
  let pat_left =
    Pat.constructor(
      "L",
      Some(Some(arrow(unknown_internal, applied_normalized))),
    );
  let pat_right =
    Pat.constructor(
      "R",
      Some(Some(arrow(unknown_internal, applied_normalized))),
    );
};

/* Event payloads for HTML handlers. Labeled, so a handler can project
   e.key or e.ctrl instead of destructuring by position. */
module Event = {
  let field = (name: string, ty: Typ.t) => labeled(name, ty);

  /* KeyEvent = (key=String, code=String, ctrl=Bool, shift=Bool, alt=Bool,
     meta=Bool) */
  let key: Typ.t =
    prod_entries([
      field("key", string()),
      field("code", string()),
      field("ctrl", bool()),
      field("shift", bool()),
      field("alt", bool()),
      field("meta", bool()),
    ]);

  /* MouseEvent = (x=Float, y=Float, button=Int, ctrl=Bool, shift=Bool,
     alt=Bool, meta=Bool). button: 0 left, 1 middle, 2 right. */
  let mouse: Typ.t =
    prod_entries([
      field("x", float()),
      field("y", float()),
      field("button", int()),
      field("ctrl", bool()),
      field("shift", bool()),
      field("alt", bool()),
      field("meta", bool()),
    ]);
};

/* What a livelit draws, as a value. HazelDOM (haz3lcore) renders these
   constructors, and only these, to the page: the sum is the list of
   allowed elements and attributes. Event handlers are values too, and
   what they produce is the msg the renderer dispatches.

   The constructors of HTML and Attr are global, like JSON's, until
   Modules II, when they move into Html and Attr modules, as on
   livelits-mvp-core2. */
module HTML = {
  /* Elements with attributes and children: (List(Attr), List(HTML)) */
  let elem_body = () => prod([list(var("Attr")), list(var("HTML"))]);
  /* Elements with attributes only: List(Attr) */
  let attrs_only = () => list(var("Attr"));
  /* The builtin SpliceRef, which a program's own type of that name does not
     change. */
  let splice_ref = (): Typ.t =>
    Var(TyVar.at("SpliceRef", TyVar.Builtin)) |> Typ.fresh;

  let t: Typ.t =
    rec_(
      builtin_binder("HTML"),
      sum_type([
        ("Text", Some(string())),
        /* Structure */
        ("Div", Some(elem_body())),
        ("Span", Some(elem_body())),
        ("P", Some(elem_body())),
        ("Pre", Some(elem_body())),
        ("Code", Some(elem_body())),
        ("Blockquote", Some(elem_body())),
        /* Headings */
        ("H1", Some(elem_body())),
        ("H2", Some(elem_body())),
        ("H3", Some(elem_body())),
        ("H4", Some(elem_body())),
        ("H5", Some(elem_body())),
        ("H6", Some(elem_body())),
        /* Lists */
        ("Ul", Some(elem_body())),
        ("Ol", Some(elem_body())),
        ("Li", Some(elem_body())),
        /* Forms */
        ("Form", Some(elem_body())),
        ("Label", Some(elem_body())),
        ("Input", Some(attrs_only())),
        ("TextArea", Some(prod([attrs_only(), string()]))), /* attrs, content */
        ("Button", Some(elem_body())),
        ("Select", Some(elem_body())),
        ("Option", Some(prod([attrs_only(), string()]))), /* attrs, label */
        /* Links and media. <a> is Anchor, not A, a name tests and
           programs use as their own. */
        ("Anchor", Some(elem_body())),
        ("Img", Some(attrs_only())),
        /* Tables */
        ("Table", Some(elem_body())),
        ("Thead", Some(elem_body())),
        ("Tbody", Some(elem_body())),
        ("Tr", Some(elem_body())),
        ("Th", Some(elem_body())),
        ("Td", Some(elem_body())),
        /* Sections */
        ("Header", Some(elem_body())),
        ("Footer", Some(elem_body())),
        ("Nav", Some(elem_body())),
        ("Main", Some(elem_body())),
        ("Section", Some(elem_body())),
        ("Article", Some(elem_body())),
        ("Aside", Some(elem_body())),
        /* Breaks */
        ("Br", None),
        ("Hr", Some(attrs_only())),
        /* Any other tag: Node(tag, attrs, children). Made in the SVG
           namespace from an svg down, but not inside a foreignObject, as
           the browser's parser makes it (HazelDOM.namespace_of). */
        ("Node", Some(prod([string(), attrs_only(), list(var("HTML"))]))),
        /* A livelit's splice, by its ref: the client's code in a sub-editor
           (editor), and the value it had in the run (result_view). */
        ("Splice", Some(splice_ref())),
        ("SpliceResult", Some(splice_ref())),
      ]),
    );

  let attr: Typ.t =
    sum_type([
      /* Identity */
      ("Id", Some(string())),
      ("Class", Some(string())),
      ("Classes", Some(list(string()))),
      /* Common properties */
      ("Disabled", Some(bool())),
      ("Placeholder", Some(string())),
      ("Value", Some(string())),
      ("Checked", Some(bool())),
      ("Selected", Some(bool())),
      ("ReadOnly", Some(bool())),
      ("Required", Some(bool())),
      ("AutoFocus", Some(bool())),
      /* Links and media. No Alt: that name is KeyMod's; write
         Create("alt", text). */
      ("Href", Some(string())),
      ("Src", Some(string())),
      ("Title", Some(string())),
      ("Target", Some(string())),
      /* Inputs */
      ("Type", Some(string())),
      ("Name", Some(string())),
      ("Min", Some(string())),
      ("Max", Some(string())),
      ("Step", Some(string())),
      ("MaxLength", Some(int())),
      ("Pattern", Some(string())),
      /* Layout */
      ("Width", Some(string())),
      ("Height", Some(string())),
      ("ColSpan", Some(int())),
      ("RowSpan", Some(int())),
      /* Styling: (property, value) pairs */
      ("Style", Some(list(prod([string(), string()])))),
      /* data-{name}={value} */
      ("Data", Some(prod([string(), string()]))),
      ("SurfaceScope", Some(bool())),
      ("OnSurface", Some(prod([string(), unknown(Internal)]))),
      /* A mounted driver receives a snapshot; its messages carry text. */
      (
        "Surface",
        Some(
          prod([
            string(),
            int(),
            unknown(Internal),
            arrow(string(), unknown(Internal)),
          ]),
        ),
      ),
      /* Events with no payload: the handler IS the msg. */
      ("OnClick", Some(unknown(Internal))),
      ("OnDoubleClick", Some(unknown(Internal))),
      ("OnMouseEnter", Some(unknown(Internal))),
      ("OnMouseLeave", Some(unknown(Internal))),
      ("OnFocus", Some(unknown(Internal))),
      ("OnBlur", Some(unknown(Internal))),
      ("OnSubmit", Some(unknown(Internal))),
      /* Mouse events: MouseEvent -> msg */
      ("OnMouseDown", Some(arrow(var("MouseEvent"), unknown(Internal)))),
      ("OnMouseUp", Some(arrow(var("MouseEvent"), unknown(Internal)))),
      ("OnMouseMove", Some(arrow(var("MouseEvent"), unknown(Internal)))),
      /* Position relative to the element, (x, y) in px -> msg */
      ("OnClickAt", Some(arrow(prod([int(), int()]), unknown(Internal)))),
      (
        "OnMouseDownAt",
        Some(arrow(prod([int(), int()]), unknown(Internal))),
      ),
      (
        "OnMouseMoveAt",
        Some(arrow(prod([int(), int()]), unknown(Internal))),
      ),
      (
        "OnMouseUpAt",
        Some(arrow(prod([int(), int()]), unknown(Internal))),
      ),
      /* Keyboard events: KeyEvent -> msg */
      ("OnKeyDown", Some(arrow(var("KeyEvent"), unknown(Internal)))),
      ("OnKeyUp", Some(arrow(var("KeyEvent"), unknown(Internal)))),
      /* Text events: String -> msg */
      ("OnInput", Some(arrow(string(), unknown(Internal)))),
      ("OnChange", Some(arrow(string(), unknown(Internal)))),
      /* Any other attribute: (name, value), or a boolean one */
      ("Create", Some(prod([string(), string()]))),
      ("BoolAttr", Some(prod([string(), bool()]))),
    ]);
};

/* What a livelit's members answer with (PLDI 2021, Figure 3): `init` and
   `update` with an UpdateCmd, `view` with a ViewCmd. A command is a request to
   the editor, so the two have different arms (Sec. 3.2.4): only an update may
   make or set a splice, and only a view may read one, since "the model should
   not depend directly on which closure the user has selected".

   Every command but Pure carries a continuation from its own answer, so a
   sequence is a tree the editor walks (UserLivelitEval.walk), and
   Bind joins a command to what follows it without do syntax. A continuation
   answers with a command of any payload, `?`: naming UpdateCmd(a) there would
   make the alias refer to itself, and the payload is checked where the tree
   ends, at Pure.

   The types the arms name are the builtins, named as the builtins name them,
   so a program's own `type SpliceRef = ...` does not change them. */
module LivelitCmd = {
  let params: list(TPat.t) = [var_tpat("a")];
  let builtin = (name: string): Typ.t =>
    Var(TyVar.at(name, TyVar.Builtin)) |> Typ.fresh;
  let then_ = (answer: Typ.t): Typ.t => arrow(answer, unknown(Internal));
  /* Option applied, as the kind of Option asks. */
  let option = (payload: Typ.t): Typ.t =>
    TypParamAp(builtin("Option"), payload) |> Typ.fresh;
  let bind = (
    "Bind",
    Some(prod([unknown(Internal), then_(unknown(Internal))])),
  );
  /* foreign_get : ForeignRef -> UpdateCmd(a), and ViewCmd(a) */
  let foreign_get = (
    "GetForeign",
    Some(prod([builtin("ForeignRef"), then_(unknown(Internal))])),
  );
  let update_body: Typ.t =
    sum_type([
      ("Pure", Some(var_typ("a"))),
      bind,
      /* new_splice : (Typ, Option(String)) -> UpdateCmd(SpliceRef), the
         code it starts with given as text */
      (
        "NewSplice",
        Some(
          prod([
            prod([builtin("Typ"), option(string())]),
            then_(builtin("SpliceRef")),
          ]),
        ),
      ),
      /* set_splice : (SpliceRef, String) -> UpdateCmd(()) */
      (
        "SetSplice",
        Some(
          prod([prod([builtin("SpliceRef"), string()]), then_(prod([]))]),
        ),
      ),
      /* (Matthew and Cyrus, 2026-12-16) foreign data, a value the editor
         keeps beside the program, named by a ForeignRef.
         foreign_new : a -> UpdateCmd(ForeignRef) allocates the ref's id and
         stores the value; foreign_set : (ForeignRef, a) -> UpdateCmd(())
         replaces it; foreign_get : ForeignRef -> UpdateCmd(a) reads it. */
      (
        "NewForeign",
        Some(prod([unknown(Internal), then_(builtin("ForeignRef"))])),
      ),
      (
        "SetForeign",
        Some(
          prod([
            prod([builtin("ForeignRef"), unknown(Internal)]),
            then_(prod([])),
          ]),
        ),
      ),
      foreign_get,
    ]);
  let view_body: Typ.t =
    sum_type([
      ("Pure", Some(var_typ("a"))),
      bind,
      /* eval_splice : SpliceRef -> ViewCmd(Option(Result)) */
      (
        "EvalSplice",
        Some(
          prod([builtin("SpliceRef"), then_(option(builtin("Result")))]),
        ),
      ),
      foreign_get,
      /* editor : (SpliceRef, Dim) -> ViewCmd(HTML) */
      (
        "Editor",
        Some(
          prod([
            prod([builtin("SpliceRef"), builtin("Dim")]),
            then_(builtin("HTML")),
          ]),
        ),
      ),
      /* result_view : (SpliceRef, Dim) -> ViewCmd(Option(HTML)) */
      (
        "ResultView",
        Some(
          prod([
            prod([builtin("SpliceRef"), builtin("Dim")]),
            then_(option(builtin("HTML"))),
          ]),
        ),
      ),
    ]);
  let update_t: Typ.t =
    TypAbs(List.hd_exn(params), update_body) |> Typ.fresh;
  let view_t: Typ.t = TypAbs(List.hd_exn(params), view_body) |> Typ.fresh;
};

/* Constructor names from the two command sums, including Pure and Bind. */
let command_names = body =>
  switch (Typ.term_of(body)) {
  | Sum(variants) =>
    List.filter_map(variants, ~f=variant =>
      switch (variant) {
      | ConstructorMap.Variant(name, _, _) => Some(name)
      | ConstructorMap.BadEntry(_) => None
      }
    )
  /* sum_type makes a sum */
  | _ => []
  };

let update_command_names = command_names(LivelitCmd.update_body);

/* The walk handles Pure and Bind itself. */
let livelit_command_names =
  update_command_names
  @ command_names(LivelitCmd.view_body)
  |> List.filter(~f=name =>
       !String.equal(name, "Pure") && !String.equal(name, "Bind")
     )
  |> List.dedup_and_sort(~compare=String.compare);

/* Query(T): a live read of foreign data from outside its livelit, the ref,
   how stale the answer may be (seconds), and the projection to T. Only a
   value of this type is a query (Statics.query_answer_typ): a record that
   just has these fields is a record. */
module Query = {
  let params: list(TPat.t) = [var_tpat("a")];
  let body: Typ.t =
    prod_entries([
      labeled("foreign_ref", LivelitCmd.builtin("ForeignRef")),
      labeled("period", float()),
      labeled("project", arrow(unknown(Internal), var_typ("a"))),
    ]);
  let t: Typ.t = TypAbs(List.hd_exn(params), body) |> Typ.fresh;
};

/* The types a command names. */
module Splices = {
  /* A type, as a value: enough to name the type a splice holds. AnyT
     declares none, and the splice is typed by its code. */
  let typ: Typ.t =
    sum_type([
      ("IntT", None),
      ("FloatT", None),
      ("BoolT", None),
      ("StringT", None),
      ("AnyT", None),
    ]);
  /* A splice editor's size (Sec. 3.2.3): a fixed width in characters. */
  let dim: Typ.t = sum_type([("FixedWidth", Some(int()))]);
  /* What eval_splice answers with, when the splice was run. */
  let result: Typ.t =
    sum_type([("Val", Some(unknown(Internal))), ("Indet", None)]);
  /* A handle to a splice: its id, and the value its code had in the run a
     view reads, so a view and the refs it reads come from the same run. A
     ref new_splice makes carries a hole. */
  let splice_ref: Typ.t =
    sum_type([("SpliceRef", Some(prod([string(), unknown(Internal)])))]);
  /* A handle to foreign data: its id, allocated by foreign_new, and the
     value as the text last recorded it, read while the editor stores
     nothing under the id. */
  let foreign_ref: Typ.t =
    sum_type([("ForeignRef", Some(prod([string(), unknown(Internal)])))]);
};

/* %foreign_value((id, init)): what ForeignStore holds under id now, else
   init (the value the ForeignRef carries in the text). foreign_query reads
   a ref by it. `%` is not lexable, so no program can name or shadow it. */
let foreign_value_name = "%foreign_value";
/* foreign_query's other name, `%foreign_query`, by which a query's read
   calls it (Statics.query_read): no program can name or shadow it. */
let foreign_query_name = "%foreign_query";
let foreign_value: BuiltinsUtil.fn = {
  name: foreign_value_name,
  arg:
    Prod([
      Unlabeled(Atom(String) |> Typ.temp),
      Unlabeled(Unknown(Internal) |> Typ.temp),
    ]),
  ret: Unknown(Internal),
  imp: d =>
    switch (Unboxing.unbox(Tuple(2), DHExp.strip_value_wrappers(d))) {
    | Matches([id, init]) =>
      switch (Unboxing.unbox(Atom(String), DHExp.strip_value_wrappers(id))) {
      | Matches(id) => Some(ForeignStore.get(id, ~init))
      | IndetMatch
      | DoesNotMatch => None
      }
    | Matches(_)
    | IndetMatch
    | DoesNotMatch => None
    },
  custom_statics: None,
};

/* new_splice, set_splice and eval_splice: each command with the
   continuation that answers its own answer, so livelit code reads as calls,
   `Bind(new_splice((IntT, None)), fun r -> ...)`, and a command alone is
   one step. */
module SpliceFns = {
  module Exp = Fresh.Exp;
  module Pat = Fresh.Pat;
  let cmd = (name: string, answer: Typ.t): Typ.term =>
    TypParamAp(LivelitCmd.builtin(name), answer);
  /* `fun (x, y) -> Name(((x, y), fun r -> Pure(r)))`, or with one
     argument `fun x -> Name((x, fun r -> Pure(r)))`. */
  let wrap = (~fn_name: string, ~args: list(string), name: string) => {
    let param =
      switch (args) {
      | [x] => Pat.var(x)
      | xs => Pat.tuple(List.map(xs, ~f=Pat.var))
      };
    let given =
      switch (args) {
      | [x] => Exp.var(x)
      | xs => Exp.tuple(List.map(xs, ~f=Exp.var))
      };
    let pure =
      Exp.fn(
        Pat.var("r"),
        Exp.ap(Forward, Exp.constructor("Pure", None), Exp.var("r")),
        None,
        None,
      );
    fixpoint(
      fn_name,
      Exp.fn(
        param,
        Exp.ap(
          Forward,
          Exp.constructor(name, None),
          Exp.tuple([given, pure]),
        ),
        None,
        Some(fn_name ++ "+"),
      ),
    );
  };
  let foreign_query = (name: string): hazel_fn => {
    /* (^ticket(1071), Matthew 2026-12-17: a read from outside the livelit
       is a query, "a special form of foreign_get, with a projection given
       somehow (a pure function?), and a request for how often it's
       updated for that context")
       foreign_query : (ForeignRef, a -> b, Float) -> b. The projection,
       applied to the value the editor stores under the ref's id (the value
       the ref carries, until something is stored); the Float is how stale
       the answer may be, in seconds, which the interpreter, reading the
       store each time, does not need. */

    name,
    arg:
      Prod([
        Unlabeled(LivelitCmd.builtin("ForeignRef")),
        Unlabeled(arrow(unknown(Internal), unknown(Internal))),
        Unlabeled(float()),
      ]),
    ret: Unknown(Internal),
    str: {|fun (r, f, period) -> case r
             | ForeignRef(id, v) => f(%foreign_value((id, v)))
           end|},
    imp: {
      let ctor =
        Pat.constructor(
          "ForeignRef",
          Some(
            Some(
              arrow(
                prod([string(), unknown(Internal)]),
                Splices.foreign_ref,
              ),
            ),
          ),
        );
      fixpoint(
        name,
        Exp.fn(
          Pat.tuple([Pat.var("r"), Pat.var("f"), Pat.var("period")]),
          Exp.match(
            Exp.var("r"),
            [
              (
                Pat.ap(ctor, Pat.tuple([Pat.var("id"), Pat.var("v")])),
                Exp.ap(
                  Forward,
                  Exp.var("f"),
                  Exp.ap(
                    Forward,
                    Exp.builtin_fun(foreign_value_name),
                    Exp.tuple([Exp.var("id"), Exp.var("v")]),
                  ),
                ),
              ),
            ],
          ),
          None,
          Some(name ++ "+"),
        ),
      );
    },
  };
  let builtins: list(hazel_fn) = [
    {
      name: "new_splice",
      arg:
        Prod([
          Unlabeled(LivelitCmd.builtin("Typ")),
          Unlabeled(LivelitCmd.option(string())),
        ]),
      ret: cmd("UpdateCmd", LivelitCmd.builtin("SpliceRef")),
      str: {|fun (t, code) -> NewSplice(((t, code), fun r -> Pure(r)))|},
      imp: wrap(~fn_name="new_splice", ~args=["t", "code"], "NewSplice"),
    },
    {
      name: "set_splice",
      arg:
        Prod([
          Unlabeled(LivelitCmd.builtin("SpliceRef")),
          Unlabeled(string()),
        ]),
      ret: cmd("UpdateCmd", prod([])),
      str: {|fun (s, code) -> SetSplice(((s, code), fun r -> Pure(r)))|},
      imp: wrap(~fn_name="set_splice", ~args=["s", "code"], "SetSplice"),
    },
    {
      name: "eval_splice",
      arg: LivelitCmd.builtin("SpliceRef").term,
      ret: cmd("ViewCmd", LivelitCmd.option(LivelitCmd.builtin("Result"))),
      str: {|fun s -> EvalSplice((s, fun r -> Pure(r)))|},
      imp: wrap(~fn_name="eval_splice", ~args=["s"], "EvalSplice"),
    },
    {
      name: "foreign_new",
      arg: unknown(Internal).term,
      ret: cmd("UpdateCmd", LivelitCmd.builtin("ForeignRef")),
      str: {|fun v -> NewForeign((v, fun r -> Pure(r)))|},
      imp: wrap(~fn_name="foreign_new", ~args=["v"], "NewForeign"),
    },
    {
      name: "foreign_set",
      arg:
        Prod([
          Unlabeled(LivelitCmd.builtin("ForeignRef")),
          Unlabeled(unknown(Internal)),
        ]),
      ret: cmd("UpdateCmd", prod([])),
      str: {|fun (r, v) -> SetForeign(((r, v), fun u -> Pure(u)))|},
      imp: wrap(~fn_name="foreign_set", ~args=["r", "v"], "SetForeign"),
    },
    {
      /* foreign_modify : (ForeignRef, a -> a) -> UpdateCmd(ForeignRef): the
         value under the ref, read, f applied, and written back, answering
         the ref. An update whose model is the ref is then just this. */
      name: "foreign_modify",
      arg:
        Prod([
          Unlabeled(LivelitCmd.builtin("ForeignRef")),
          Unlabeled(arrow(unknown(Internal), unknown(Internal))),
        ]),
      ret: cmd("UpdateCmd", LivelitCmd.builtin("ForeignRef")),
      str: {|fun (r, f) -> GetForeign((r, fun m -> SetForeign(((r, f(m)), fun u -> Pure(r)))))|},
      imp:
        fixpoint(
          "foreign_modify",
          Exp.fn(
            Pat.tuple([Pat.var("r"), Pat.var("f")]),
            Exp.ap(
              Forward,
              Exp.constructor("GetForeign", None),
              Exp.tuple([
                Exp.var("r"),
                Exp.fn(
                  Pat.var("m"),
                  Exp.ap(
                    Forward,
                    Exp.constructor("SetForeign", None),
                    Exp.tuple([
                      Exp.tuple([
                        Exp.var("r"),
                        Exp.ap(Forward, Exp.var("f"), Exp.var("m")),
                      ]),
                      Exp.fn(
                        Pat.var("u"),
                        Exp.ap(
                          Forward,
                          Exp.constructor("Pure", None),
                          Exp.var("r"),
                        ),
                        None,
                        None,
                      ),
                    ]),
                  ),
                  None,
                  None,
                ),
              ]),
            ),
            None,
            Some("foreign_modify+"),
          ),
        ),
    },
    {
      /* foreign_get is a command of an update and of a view: one name for
         both, so its answer's type is left unknown. */

      name: "foreign_get",
      arg: LivelitCmd.builtin("ForeignRef").term,
      ret: Unknown(Internal),
      str: {|fun r -> GetForeign((r, fun x -> Pure(x)))|},
      imp: wrap(~fn_name="foreign_get", ~args=["r"], "GetForeign"),
    },
    foreign_query("foreign_query"),
    foreign_query(foreign_query_name),
  ];
};

module JSON = {
  /* Self-reference for the recursive type */
  let self: Typ.t = var("JSON");

  /* type JSON =
     + Assoc([(String, JSON)])
     + Bool(Bool)
     + Float(Float)
     + Int(Int)
     + List([JSON])
     + String(String)
     + Null */
  let t: Typ.t =
    rec_(
      builtin_binder("JSON"),
      sum_type([
        ("Assoc", Some(list(prod([string(), self])))),
        ("Bool", Some(bool())),
        ("Float", Some(float())),
        ("Int", Some(int())),
        ("List", Some(list(self))),
        ("String", Some(string())),
        ("Null", None),
      ]),
    );
};

/* Keyboard shortcuts, used as the analyzed type of the Shortcuts config
 * slide (see ShortcutConfiguration / ConfigurationMode).
 *
 * `Meta` is deliberately abstract rather than a literal "cmd"/"ctrl"
 * string: it resolves to cmd on macOS and ctrl elsewhere at the moment a
 * binding is applied, so one config program means the same thing on every
 * machine. `Ctrl` is the literal control key, for bindings that should NOT
 * follow the platform.
 *
 * `Unbound` is how an action says it has no shortcut — the reason the type
 * is a sum rather than a bare String. */
module Shortcut = {
  /* ---- The Hazel types, registered in the builtin context ---- */

  /* type KeyMod = Meta + Ctrl + Shift + Alt */
  let key_mod_typ: Typ.t =
    sum_type([
      ("Meta", None),
      ("Ctrl", None),
      ("Shift", None),
      ("Alt", None),
    ]);

  /* The chord: which modifiers are held, and the key itself. */
  let chord_typ: Typ.t = prod([list(var("KeyMod")), string()]);

  /* type Shortcut = Unbound + Bound(([KeyMod], String)) */
  let typ: Typ.t =
    sum_type([("Unbound", None), ("Bound", Some(chord_typ))]);

  /* ---- The OCaml mirror, plus the encoding between the two ----

     Kept here beside the Hazel types so there is exactly one definition of
     what a shortcut is. Both the config slide (ShortcutConfiguration, in
     web) and the keybinding projector (KeybindingProj, in haz3lcore) read
     and write shortcut syntax through these. */

  /* list converters for the derivings below; a bare `open Util` here would
     shadow this module's own Option. */
  open Sexplib.Std;
  open Ppx_yojson_conv_lib.Yojson_conv.Primitives;

  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type key_mod =
    | Meta
    | Ctrl
    | Shift
    | Alt;

  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type binding =
    | Unbound
    | Bound(list(key_mod), string);

  let all_key_mods = [Meta, Ctrl, Shift, Alt];

  let name_of_key_mod = (m: key_mod): string =>
    switch (m) {
    | Meta => "Meta"
    | Ctrl => "Ctrl"
    | Shift => "Shift"
    | Alt => "Alt"
    };

  /* Built fresh per occurrence, never hoisted to a module-level value:
     FreshGrammar mints the id when the combinator is CALLED, so a shared
     value would hand every occurrence the same id — statics still passes,
     but the editor collapses them into one tile with N shards and
     Highlight.of_tile fails at render. Unannotated, exactly as a
     constructor the user typed would parse. */
  let ctr = (name: string): Exp.t =>
    IdTagged.FreshGrammar.Exp.constructor(name, None);

  let exp_of_key_mod = (m: key_mod): Exp.t => ctr(name_of_key_mod(m));

  let exp_of_binding = (b: binding): Exp.t => {
    IdTagged.FreshGrammar.Exp.(
      switch (b) {
      | Unbound => ctr("Unbound")
      | Bound(mods, key) =>
        ap(
          Forward,
          ctr("Bound"),
          tuple([
            list_lit(
              ~ty=unknown(Internal),
              List.map(~f=exp_of_key_mod, mods),
            ),
            string(key),
          ]),
        )
      }
    );
  };

  let key_mod_of_exp = (v: Exp.t): option(key_mod) =>
    List.find_map(
      ~f=
        m =>
          switch (Unboxing.unbox(SumNoArg(name_of_key_mod(m)), v)) {
          | Matches () => Some(m)
          | _ => None
          },
      all_key_mods,
    );

  let binding_of_exp = (v: Exp.t): option(binding) =>
    switch (Unboxing.unbox(SumNoArg("Unbound"), v)) {
    | Matches () => Some(Unbound)
    | _ =>
      switch (Unboxing.unbox(SumWithArg("Bound"), v)) {
      | Matches(arg) =>
        switch (Unboxing.unbox(Tuple(2), arg)) {
        | Matches([mods, key]) =>
          switch (
            Unboxing.unbox(ListLit, mods),
            Unboxing.unbox(Atom(String), key),
          ) {
          | (Matches((ms, _)), Matches(k)) =>
            Some(Bound(List.filter_map(~f=key_mod_of_exp, ms), k))
          | _ => None
          }
        | _ => None
        }
      | _ => None
      }
    };

  /* ---- Resolution: the ONLY place the platform is consulted ---- */

  let string_of_key_mod = (m: key_mod): string =>
    switch (m) {
    | Meta => Util.Os.is_mac^ ? "cmd" : "ctrl"
    | Ctrl => "ctrl"
    | Shift => "shift"
    | Alt => "alt"
    };

  /* Canonical modifier order so a rendered chord is stable; hotkeys-js
     compares sorted key codes, so the order is display only. */
  let string_of_chord = (mods: list(key_mod), key: string): string => {
    let ordered =
      List.filter(
        ~f=m => List.mem(mods, m, ~equal=equal_key_mod),
        [Meta, Ctrl, Alt, Shift],
      );
    String.concat(
      ~sep="+",
      List.map(~f=string_of_key_mod, ordered) @ [key],
    );
  };

  let string_of_binding = (b: binding): option(string) =>
    switch (b) {
    | Unbound => None
    | Bound(mods, key) => Some(string_of_chord(mods, key))
    };
};

/* Colors, used as the analyzed type of the Colors config slide.

   * Only DATA constructors live here — the arithmetic (lighten, mix, …) is a
   * set of ordinary builtin functions in BuiltinsColor.re. That split is
   * deliberate: because the maths is functions, every role in the config
   * EVALUATES down to a canonical `Oklch(l, c, h)`, which is the form both the
   * CSS applier and a future color-picker projector want to read and write. If
   * mixing were a constructor instead, a role's value would be an unevaluated
   * tree and neither could do anything useful with it.
   *
   * `Transparent` and `Rgb` occupy fairly common constructor names. A user
   * program that declares its own shadows these lexically, as usual. */
module Color = {
  /* Self-reference: Fade wraps another color. */
  let self: Typ.t = var("ColorValue");

  /* type ColorValue =
     + Oklch((Float, Float, Float))   /* l 0..100, chroma, hue degrees */
     + Fade((ColorValue, Float))      /* alpha 0..100 */
     + Rgb((Int, Int, Int))          /* sRGB bytes, 0..255 */
     + Transparent */
  let typ: Typ.t =
    rec_(
      builtin_binder("ColorValue"),
      sum_type([
        ("Oklch", Some(prod([float(), float(), float()]))),
        ("Fade", Some(prod([self, float()]))),
        ("Rgb", Some(prod([int(), int(), int()]))),
        ("Transparent", None),
      ]),
    );

  /* ---- OCaml mirror, plus the encoding between the two ---- */

  /* float/string converters for the derivings below; a bare `open Util` here
     would shadow this module's own Option. */
  open Sexplib.Std;
  open Ppx_yojson_conv_lib.Yojson_conv.Primitives;

  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t =
    | Oklch(float, float, float)
    | Fade(t, float)
    | Rgb(int, int, int)
    | Transparent;

  /* Fresh per occurrence, never a module-level value — FreshGrammar mints the
     id at call time, and a shared constructor collapses every occurrence into
     one tile, crashing Highlight.of_tile. */
  let ctr = (name: string): Exp.t =>
    IdTagged.FreshGrammar.Exp.constructor(name, None);

  /* The color as a value, which is what the color builtins return. Unlike
     `ctr`, which writes syntax, its constructors carry their type, as they do
     in every elaborated term: a cast to ColorValue comes off a constructor
     only if that type agrees. */
  let rec exp_of: t => Exp.t = {
    let applied = (name, arg) =>
      IdTagged.FreshGrammar.Exp.(
        ap(
          Forward,
          constructor(name, Some(Some(arrow(unknown(SynSwitch), typ)))),
          arg,
        )
      );
    IdTagged.FreshGrammar.Exp.(
      fun
      | Transparent => constructor("Transparent", Some(Some(typ)))
      | Oklch(l, c, h) =>
        applied("Oklch", tuple([float(l), float(c), float(h)]))
      | Rgb(r, g, b) => applied("Rgb", tuple([int(r), int(g), int(b)]))
      | Fade(inner, a) =>
        applied("Fade", tuple([exp_of(inner), float(a)]))
    );
  };

  /* Strip ascriptions first: a builtin's result carries an ascription to its
     declared return type, so `color_with_lightness(...)` decodes as
     `Asc(Oklch(...), ColorValue)` and the unboxing below would miss it. */
  let rec of_exp = (v: Exp.t): option(t) => {
    let v = DHExp.strip_ascriptions(v);
    switch (Unboxing.unbox(SumNoArg("Transparent"), v)) {
    | Matches () => Some(Transparent)
    | _ =>
      switch (Unboxing.unbox(SumWithArg("Rgb"), v)) {
      | Matches(arg) =>
        switch (Unboxing.unbox(Tuple(3), arg)) {
        | Matches([r, g, b]) =>
          switch (
            Unboxing.unbox(Atom(Int), r),
            Unboxing.unbox(Atom(Int), g),
            Unboxing.unbox(Atom(Int), b),
          ) {
          /* Hazel Ints are arbitrary-precision, so a byte has to come back
             through `Bigint.to_int`; anything outside 0..255 is clamped
             rather than rejected, since a picker drag can overshoot. */
          | (Matches(r), Matches(g), Matches(b)) =>
            let byte = v =>
              switch (Bigint.to_int(v)) {
              | Some(i) => Some(min(255, max(0, i)))
              | None => None
              };
            switch (byte(r), byte(g), byte(b)) {
            | (Some(r), Some(g), Some(b)) => Some(Rgb(r, g, b))
            | _ => None
            };
          | _ => None
          }
        | _ => None
        }
      | _ =>
        switch (Unboxing.unbox(SumWithArg("Oklch"), v)) {
        | Matches(arg) =>
          switch (Unboxing.unbox(Tuple(3), arg)) {
          | Matches([l, c, h]) =>
            switch (
              Unboxing.unbox(Atom(Float), l),
              Unboxing.unbox(Atom(Float), c),
              Unboxing.unbox(Atom(Float), h),
            ) {
            | (Matches(l), Matches(c), Matches(h)) => Some(Oklch(l, c, h))
            | _ => None
            }
          | _ => None
          }
        | _ =>
          switch (Unboxing.unbox(SumWithArg("Fade"), v)) {
          | Matches(arg) =>
            switch (Unboxing.unbox(Tuple(2), arg)) {
            | Matches([inner, a]) =>
              switch (of_exp(inner), Unboxing.unbox(Atom(Float), a)) {
              | (Some(inner), Matches(a)) => Some(Fade(inner, a))
              | _ => None
              }
            | _ => None
            }
          | _ => None
          }
        }
      }
    };
  };

  /* ---- Rendering to CSS ---- */

  /* Fixed-point with the tail trimmed, NOT %g and never string_of_float.
     %g emits scientific notation for small or large magnitudes (0.00001
     becomes "1e-05", 1234567. becomes "1.23457e+06") and string_of_float
     leaves a trailing dot ("90."). All three are invalid inside oklch(), and
     an invalid value makes setProperty a SILENT no-op — the variable simply
     keeps its old value with nothing logged. Non-finite components come from
     a hole or a divide-by-zero in the config and are pinned to 0 for the
     same reason. */
  let num = (f: float): string =>
    if (!Float.is_finite(f)) {
      "0";
    } else {
      let s = Printf.sprintf("%.5f", f);
      let last = ref(String.length(s));
      while (last^ > 1 && Char.equal(s.[last^ - 1], '0')) {
        decr(last);
      };
      let s = String.sub(s, ~pos=0, ~len=last^);
      let n = String.length(s);
      n > 0 && Char.equal(s.[n - 1], '.')
        ? String.sub(s, ~pos=0, ~len=n - 1) : s;
    };

  /* Alpha goes through color-mix so it composes with any inner color rather
     than only with the oklch() slash form. */
  let rec to_css: t => string =
    fun
    /* Not the `transparent` keyword: a keyword behaves differently as the
       origin of a relative color, and variables.css uses `oklch(from …)`
       against palette entries. */
    | Transparent => "oklch(0 0 0 / 0)"
    /* The author's own numbers, kept as written. Arithmetic resolves Rgb into
       the OKLCH working space, so a value only stays Rgb when nothing touched
       it -- and then echoing it back is the least surprising thing. */
    | Rgb(r, g, b) => Printf.sprintf("rgb(%d, %d, %d)", r, g, b)
    | Oklch(l, c, h) =>
      "oklch(" ++ num(l) ++ "% " ++ num(c) ++ " " ++ num(h) ++ ")"
    | Fade(inner, a) =>
      "color-mix(in oklch, "
      ++ to_css(inner)
      ++ " "
      ++ num(a)
      ++ "%, transparent)";

  /* ---- sRGB conversion ----

     OKLCH is the palette's working space, but people arrive with hex codes
     and the picker offers an RGB mode, so both directions are needed. These
     are the Ottosson matrices; `l` is 0..100 here, 0..1 in the maths. */

  let srgb_of_linear = (c: float): float =>
    Float.(c <= 0.0031308) ? 12.92 *. c : 1.055 *. c ** (1.0 /. 2.4) -. 0.055;
  let linear_of_srgb = (c: float): float =>
    Float.(c <= 0.04045) ? c /. 12.92 : ((c +. 0.055) /. 1.055) ** 2.4;

  /* Clamped to the sRGB cube: OKLCH describes colors no display can show,
     and every consumer here wants a drawable byte. */
  let rgb_of_oklch = ((l, c, h): (float, float, float)): (int, int, int) => {
    let hr = h *. Float.pi /. 180.;
    let (a, b) = (c *. Float.cos(hr), c *. Float.sin(hr));
    let l' = l /. 100.;
    let (l_, m_, s_) = (
      l' +. 0.3963377774 *. a +. 0.2158037573 *. b,
      l' -. 0.1055613458 *. a -. 0.0638541728 *. b,
      l' -. 0.0894841775 *. a -. 1.2914855480 *. b,
    );
    let (lc, mc, sc) = (l_ *. l_ *. l_, m_ *. m_ *. m_, s_ *. s_ *. s_);
    let byte = v =>
      int_of_float(
        HazelFloat.round(
          HazelFloat.clamp(srgb_of_linear(v), ~lo=0., ~hi=1.) *. 255.,
        ),
      );
    (
      byte(4.0767416621 *. lc -. 3.3077115913 *. mc +. 0.2309699292 *. sc),
      byte((-1.2684380046) *. lc +. 2.6097574011 *. mc -. 0.3413193965 *. sc),
      byte((-0.0041960863) *. lc -. 0.7034186147 *. mc +. 1.7076147010 *. sc),
    );
  };

  let oklch_of_rgb = ((r, g, b): (int, int, int)): (float, float, float) => {
    let lin = v => linear_of_srgb(float_of_int(v) /. 255.);
    let (r, g, b) = (lin(r), lin(g), lin(b));
    let cbrt = x => Float.(x < 0.) ? -. (-. x ** (1. /. 3.)) : x ** (1. /. 3.);
    let (l_, m_, s_) = (
      cbrt(0.4122214708 *. r +. 0.5363325363 *. g +. 0.0514459929 *. b),
      cbrt(0.2119034982 *. r +. 0.6806995451 *. g +. 0.1073969566 *. b),
      cbrt(0.0883024619 *. r +. 0.2817188376 *. g +. 0.6299787005 *. b),
    );
    let ll = 0.2104542553 *. l_ +. 0.7936177850 *. m_ -. 0.0040720468 *. s_;
    let a = 1.9779984951 *. l_ -. 2.4285922050 *. m_ +. 0.4505937099 *. s_;
    let bb = 0.0259040371 *. l_ +. 0.7827717662 *. m_ -. 0.8086757660 *. s_;
    let h = Float.atan2(bb, a) *. 180. /. Float.pi;
    (ll *. 100., sqrt(a *. a +. bb *. bb), Float.(h < 0.) ? h +. 360. : h);
  };

  /* --- sRGB <-> HSV ---------------------------------------------------

     Not a space the language knows about; it exists because a saturation x
     value square under a hue strip is how people expect to pick an sRGB
     color, and neither stored representation lays out that way. Here rather
     than in the picker so it is tested beside the conversions it resembles.

     h 0..360 wrapping, s and v 0..1. Every triple is inside the sRGB cube --
     the whole difference from OKLCH, which has a region to clamp. */

  let rgb_of_hsv = ((h, s, v): (float, float, float)): (int, int, int) => {
    let h = Float.mod_float(Float.mod_float(h, 360.) +. 360., 360.);
    let s = HazelFloat.clamp(s, ~lo=0., ~hi=1.);
    let v = HazelFloat.clamp(v, ~lo=0., ~hi=1.);
    let sector = h /. 60.;
    let i = int_of_float(Float.round_down(sector));
    let f = sector -. Float.round_down(sector);
    let (p, q, t) = (
      v *. (1. -. s),
      v *. (1. -. s *. f),
      v *. (1. -. s *. (1. -. f)),
    );
    let (r, g, b) =
      switch (i mod 6) {
      | 0 => (v, t, p)
      | 1 => (q, v, p)
      | 2 => (p, v, t)
      | 3 => (p, q, v)
      | 4 => (t, p, v)
      | _ => (v, p, q)
      };
    let byte = x => int_of_float(HazelFloat.round(x *. 255.));
    (byte(r), byte(g), byte(b));
  };

  /* Grey has no hue and black has no saturation either, so a bare conversion
     invents them -- and inventing zero is what makes a picker's hue jump home
     when value hits the bottom. `~like` is handed back in those cases. */
  let hsv_of_rgb =
      (
        ~like as (h0, s0, _): (float, float, float),
        (r, g, b): (int, int, int),
      )
      : (float, float, float) => {
    let (rf, gf, bf) = (
      float_of_int(r) /. 255.,
      float_of_int(g) /. 255.,
      float_of_int(b) /. 255.,
    );
    let mx = HazelFloat.max(rf, HazelFloat.max(gf, bf));
    let mn = HazelFloat.min(rf, HazelFloat.min(gf, bf));
    let d = mx -. mn;
    let h =
      if (Float.equal(d, 0.)) {
        h0;
      } else {
        let h =
          if (Float.equal(mx, rf)) {
            60. *. Float.mod_float((gf -. bf) /. d, 6.);
          } else if (Float.equal(mx, gf)) {
            60. *. ((bf -. rf) /. d +. 2.);
          } else {
            60. *. ((rf -. gf) /. d +. 4.);
          };
        Float.(h < 0.) ? h +. 360. : h;
      };
    (h, Float.equal(mx, 0.) ? s0 : d /. mx, mx);
  };

  let hex_of_oklch = (t: (float, float, float)): string => {
    let (r, g, b) = rgb_of_oklch(t);
    Printf.sprintf("#%02x%02x%02x", r, g, b);
  };

  /* Accepts #rgb, #rrggbb, and rgb(r, g, b), with or without the hash. Yields
     the bytes as written, so pasting a hex into an `Rgb` literal lands exactly
     rather than detouring through OKLCH and returning a step off. */
  let rgb_of_css = (s: string): option((int, int, int)) => {
    let s = String.strip(String.lowercase(s));
    let hex_digit = c =>
      switch (c) {
      | '0' .. '9' => Some(Char.to_int(c) - 48)
      | 'a' .. 'f' => Some(Char.to_int(c) - 87)
      | _ => None
      };
    /* The length check has to gate the indexing, not sit beside it in a
       tuple: every branch of a tuple is evaluated, so a malformed string
       raised Invalid_argument instead of returning None. */
    let of_hex = h => {
      let n = String.length(h);
      if (n != 3 && n != 6) {
        None;
      } else {
        let w = n == 3 ? 1 : 2;
        let pair = i =>
          switch (hex_digit(h.[i]), hex_digit(h.[i + w - 1])) {
          | (Some(a), Some(b)) => Some(w == 1 ? a * 17 : a * 16 + b)
          | _ => None
          };
        switch (pair(0), pair(w), pair(2 * w)) {
        | (Some(r), Some(g), Some(b)) => Some((r, g, b))
        | _ => None
        };
      };
    };
    let strip = (p, s) => {
      let n = String.length(p);
      String.length(s) > n && String.equal(String.sub(s, ~pos=0, ~len=n), p)
        ? Some(String.sub(s, ~pos=n, ~len=String.length(s) - n)) : None;
    };
    switch (strip("#", s)) {
    | Some(h) => of_hex(h)
    | None =>
      switch (strip("rgb(", s)) {
      | Some(rest) when String.length(rest) > 0 =>
        let rest = String.sub(rest, ~pos=0, ~len=String.length(rest) - 1);
        switch (
          String.split(rest, ~on=',')
          |> List.map(~f=x => Int.of_string_opt(String.strip(x)))
        ) {
        | [Some(r), Some(g), Some(b)] => Some((r, g, b))
        | _ => None
        };
      | _ => of_hex(s)
      }
    };
  };

  let oklch_of_css = (s: string): option((float, float, float)) =>
    switch (rgb_of_css(s)) {
    | Some(rgb) => Some(oklch_of_rgb(rgb))
    | None => None
    };
};

/* Type aliases registered in the prelude ctx, with their type
   parameters (none for most; [a] for `Option`, [a, b] for `Either`) so
   their constructors get matching polymorphic schemas
   (`Some : poly a -> a -> Option(a)`) via `add_ctrs_with_params`. The
   stored type of a parameterized alias is its `abs` (`Option.t`); the
   constructors come from its body. */
let parameterized_aliases: list((string, list(TPat.t), Typ.t, Typ.t)) = [
  ("Ord", [], Ord.t, Ord.t),
  ("Option", Option.params, Option.t, Option.body),
  ("Either", Either.params, Either.t, Either.body),
  ("JSON", [], JSON.t, JSON.t),
  (
    "UpdateCmd",
    LivelitCmd.params,
    LivelitCmd.update_t,
    LivelitCmd.update_body,
  ),
  ("ViewCmd", LivelitCmd.params, LivelitCmd.view_t, LivelitCmd.view_body),
  ("Typ", [], Splices.typ, Splices.typ),
  ("Dim", [], Splices.dim, Splices.dim),
  ("Result", [], Splices.result, Splices.result),
  ("SpliceRef", [], Splices.splice_ref, Splices.splice_ref),
  ("ForeignRef", [], Splices.foreign_ref, Splices.foreign_ref),
  ("HTML", [], HTML.t, HTML.t),
  ("Attr", [], HTML.attr, HTML.attr),
  ("KeyMod", [], Shortcut.key_mod_typ, Shortcut.key_mod_typ),
  ("Shortcut", [], Shortcut.typ, Shortcut.typ),
  ("ColorValue", [], Color.typ, Color.typ),
  ("$Meta", [], meta_type, meta_type),
];

let create_type_alias =
    (~params: list(TPat.t)=[], name: string, typ: Typ.t): Ctx.entry =>
  Ctx.TVarEntry({
    name: TyVar.of_written(name),
    in_term: TyVar.of_written(name),
    id: Id.invalid,
    kind: Ctx.Singleton(typ),
    typ_kind: TypKind.of_param_count(List.length(params)),
  });

/* Product types: names to annotate with, but no constructors. */
let product_aliases: list((string, Typ.t)) = [
  ("KeyEvent", Event.key),
  ("MouseEvent", Event.mouse),
];

/* TVarEntries for each alias, with the kind matching the param count
   (`Type` for n=0, `(Type) -> Type` for n=1, etc.). */
let types: list(Ctx.entry) =
  List.map(
    ~f=
      ((name, params, typ, _body)) => create_type_alias(~params, name, typ),
    parameterized_aliases,
  )
  @ List.map(
      ~f=((name, typ)) => create_type_alias(name, typ),
      product_aliases,
    )
  /* Query(T), a product with a parameter: no constructors */
  @ [create_type_alias(~params=Query.params, "Query", Query.t)];

/* Constructor entries. For each parameterized alias, register its
   constructors with the params so they get polymorphic schemas
   (`Some : poly a -> a -> Option(a)`, etc.). For non-parameterized
   aliases (Ord, $Meta), `add_ctrs_with_params` with `params=[]`
   collapses to the original `add_ctrs` behavior. */
let constructors: Ctx.t = {
  List.fold_left(
    ~f=
      (ctx, (name, params, _typ, body)) => {
        let cons_map =
          switch (Typ.term_of(body)) {
          | Sum(cons_map) => cons_map
          | Rec(_, tbody) =>
            switch (Typ.term_of(tbody)) {
            | Sum(cons_map) => cons_map
            /* Builtin ADTs are all sum types, so any other body under `rec` is
               a mistake in the builtin's definition. */
            | _ => failwith("Type alias body must be a sum type")
            }
          /* Builtin ADTs are all sum types, so any other body is a mistake in
             the builtin's definition. */
          | _ => failwith("Type alias body must be a sum type")
          };
        Ctx.add_ctrs_with_params(
          ctx,
          TyVar.of_written(name),
          List.is_empty(params) ? [] : [params],
          cons_map,
        );
      },
    ~init=Ctx.empty,
    parameterized_aliases,
  );
};

let builtins = Option.builtins @ SpliceFns.builtins;
let constructor_entries = constructors.entries @ types;

/* Build an Ord-returning compare builtin from an Atom.compare_entry, the
 * same way of_atom_builtin handles atom-to-atom conversions. */
let of_atom_compare =
    ((name, Atom.Cmp(kind, cmp)): (string, Atom.compare_entry))
    : BuiltinsUtil.fn => {
  let ty = Typ.fresh_atom(Atom.cls_of_kind(kind));
  BuiltinsUtil.{
    name,
    arg: Prod([Unlabeled(ty), Unlabeled(ty)]),
    ret: Ord.named.term,
    imp:
      binary((d1, d2) => {
        let-unbox n1 = (Atom(kind), d1);
        let-unbox n2 = (Atom(kind), d2);
        Some(
          switch (cmp(n1, n2)) {
          | 0 => Ord.eq
          | n when n < 0 => Ord.lt
          | _ => Ord.gt
          },
        );
      }),
    custom_statics: None,
  };
};

/* Flip Lt ↔ Gt, leave Eq alone. Lets a descending sort reuse an ascending
 * comparator without a second pass to reverse the list. */
let invert_ord: BuiltinsUtil.fn =
  BuiltinsUtil.{
    name: "invert_ord",
    arg: Ord.named.term,
    ret: Ord.named.term,
    imp: d =>
      switch (DHExp.term_of(d)) {
      | Constructor("Lt", _) => Some(Ord.gt)
      | Constructor("Gt", _) => Some(Ord.lt)
      | Constructor("Eq", _) => Some(Ord.eq)
      | _ => None
      },
    custom_statics: None,
  };

let ord_builtins: list(BuiltinsUtil.fn) =
  [invert_ord] @ List.map(~f=of_atom_compare, Atom.compare_builtins);
