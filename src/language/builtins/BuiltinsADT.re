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

/* A named handler takes one field of the general event, or is the
   message itself. Its type and what is read from the browser's event
   (HazelDOMEvent) both come from the tables here. */
module Event = {
  /* How a field of a record is read, and so its type. */
  type source =
    | Float
    | Int
    | Bool
    | String
    /* a TouchList */
    | Points
    /* the plain text of a DataTransfer */
    | Transfer
    /* a number of the element the event is about, not of the event */
    | OfTarget;

  /* Its label, and the browser's name for it. */
  type field = (string, source, string);

  type payload =
    | Position
    | Value
    | Check
    | Paste
    /* a labeled tuple, by the name of its type */
    | Record(string, list(field));

  let same = (source, names) =>
    List.map(String.split(names, ~on=' '), ~f=name => (name, source, name));
  let modifiers = [
    ("ctrl", Bool, "ctrlKey"),
    ("shift", Bool, "shiftKey"),
    ("alt", Bool, "altKey"),
    ("meta", Bool, "metaKey"),
  ];
  let at = [("x", Float, "clientX"), ("y", Float, "clientY")];
  let pointed = at @ same(Int, "button") @ modifiers;
  let touch_point = [("id", Int, "identifier"), ...at];

  let mouse = Record("MouseEvent", pointed);
  let key = Record("KeyEvent", same(String, "key code") @ modifiers);
  let wheel =
    Record(
      "WheelEvent",
      pointed @ same(Float, "deltaX deltaY deltaZ") @ same(Int, "deltaMode"),
    );
  let pointer =
    Record(
      "PointerEvent",
      pointed
      @ same(Int, "pointerId")
      @ same(String, "pointerType")
      @ same(Int, "buttons")
      @ same(Float, "pressure")
      @ same(Bool, "isPrimary")
      @ same(Float, "width height")
      @ same(Int, "tiltX tiltY"),
    );
  let touch =
    Record(
      "TouchEvent",
      same(Points, "touches changedTouches targetTouches") @ modifiers,
    );
  let drag =
    Record("DragEvent", pointed @ [("text", Transfer, "dataTransfer")]);
  let scroll =
    Record(
      "ScrollEvent",
      [("left", OfTarget, "scrollLeft"), ("top", OfTarget, "scrollTop")],
    );

  /* The parts of the general event. */
  let parts = [
    ("mouse", mouse),
    ("position", Position),
    ("keyboard", key),
    ("value", Value),
    ("checked", Check),
    ("wheel", wheel),
    ("pointer", pointer),
    ("touch", touch),
    ("drag", drag),
    ("paste", Paste),
    ("scroll", scroll),
  ];

  let payload_type =
    fun
    | Position => prod([int(), int()])
    | Value
    | Paste => string()
    | Check => bool()
    | Record(name, _) => var(name);

  let aliases = {
    let record = fields =>
      prod_entries(
        List.map(fields, ~f=((label, source, _)) =>
          labeled(
            label,
            switch (source) {
            | Float
            | OfTarget => float()
            | Int => int()
            | Bool => bool()
            | String
            | Transfer => string()
            | Points => list(var("TouchPoint"))
            },
          )
        ),
      );
    List.filter_map(
      parts,
      ~f=
        fun
        | (_, Record(name, fields)) => Some((name, record(fields)))
        | (_, Position | Value | Check | Paste) => None,
    )
    @ [
      ("TouchPoint", record(touch_point)),
      (
        "DomEvent",
        prod_entries([
          labeled("name", string()),
          labeled("fields", var("JSON")),
          ...List.map(parts, ~f=((label, payload)) =>
               labeled(label, payload_type(payload))
             ),
        ]),
      ),
    ];
  };

  /* The exceptions to On + the browser's name include OnCheck on
     change, and the At handlers on the same events as their siblings. */
  let named: list((string, string, option(payload))) = {
    let group = (payload, names) =>
      List.map(names, ~f=name =>
        ("On" ++ name, String.lowercase(name), payload)
      );
    group(
      None,
      ["Click", "MouseEnter", "MouseLeave", "Focus", "Blur", "Submit"],
    )
    @ [
      ("OnDoubleClick", "dblclick", None),
      ("OnCheck", "change", Some(Check)),
    ]
    @ group(Some(mouse), ["MouseDown", "MouseUp", "MouseMove"])
    @ List.map(["Click", "MouseDown", "MouseUp", "MouseMove"], ~f=name =>
        ("On" ++ name ++ "At", String.lowercase(name), Some(Position))
      )
    @ group(Some(key), ["KeyDown", "KeyUp"])
    @ group(Some(Value), ["Input", "Change"])
    @ group(Some(wheel), ["Wheel"])
    @ group(
        Some(pointer),
        [
          "PointerDown",
          "PointerUp",
          "PointerMove",
          "PointerCancel",
          "PointerEnter",
          "PointerLeave",
          "PointerOver",
          "PointerOut",
          "GotPointerCapture",
          "LostPointerCapture",
        ],
      )
    @ group(
        Some(touch),
        ["TouchStart", "TouchMove", "TouchEnd", "TouchCancel"],
      )
    @ group(
        Some(drag),
        [
          "Drag",
          "DragStart",
          "DragEnd",
          "DragEnter",
          "DragLeave",
          "DragOver",
          "Drop",
        ],
      )
    @ group(Some(Paste), ["Paste"])
    @ group(Some(scroll), ["Scroll"]);
  };

  let attributes = msg => {
    let on = result =>
      Some(prod([string(), arrow(var("DomEvent"), result)]));
    let response =
      prod_entries([
        labeled("message", msg),
        labeled("preventDefault", bool()),
        labeled("stopPropagation", bool()),
      ]);
    [("On", on(msg)), ("OnCustom", on(response))]
    @ List.map(named, ~f=((name, _, payload)) =>
        (
          name,
          Some(
            switch (payload) {
            | None => msg
            | Some(payload) => arrow(payload_type(payload), msg)
            },
          ),
        )
      );
  };
};

/* What a livelit draws, as a value. HazelDOM (haz3lcore) renders these
   constructors, and only these, to the page: the sum is the list of
   allowed elements and attributes. Event handlers are values too, and
   what they produce is the msg the renderer dispatches.

   The constructors of Html and Attr are global, like JSON's, until
   Modules II, when they move into Html and Attr modules, as on
   livelits-mvp-core2. */
module HTML = {
  /* Children and attributes all dispatch the enclosing view's message. */
  let params = [var_tpat("m")];
  let msg = () => var_typ("m");
  let item = name => TypParamAp(var_typ(name), msg()) |> Typ.fresh;
  /* The many occurrences in the sum share one type, so that expanding
     Html in an elaborated term only visits the payload once. */
  let attrs_only = list(item("Attr"));
  let children = list(item("Html"));
  let elem_body = prod([attrs_only, children]);

  /* One table for the type and the renderer. Most elements only differ
     in their tag. A select and its options share the selected value. */
  type element =
    | Parent(string)
    | Leaf(string)
    | Text
    | Break
    | TextArea
    | Select
    | Option
    | Custom
    | Keyed;

  let elements = {
    let tags = (kind, names) =>
      String.split(names, ~on=' ')
      |> List.map(~f=name => (name, kind(String.lowercase(name))));
    let parents = tags(tag => Parent(tag));
    [
      ("Text", Text),
      ("Br", Break),
      ("TextArea", TextArea),
      ("Select", Select),
      ("Option", Option),
      ("Anchor", Parent("a")),
      ("Node", Custom),
      ("Keyed", Keyed),
    ]
    @ tags(tag => Leaf(tag), "Input Img Hr Wbr Col Source Track")
    @ parents("Div Span P Pre Code Blockquote H1 H2 H3 H4 H5 H6")
    @ parents("Header Footer Nav Main Section Article Aside Address")
    @ parents("Ul Ol Li Dl Dt Dd Figure Figcaption")
    @ parents("Strong Em B I U S Small Sub Sup Mark Q Cite Dfn Abbr Time")
    @ parents("Var Samp Kbd Bdi Bdo Ins Del Ruby Rt Rp")
    @ parents("Table Caption Colgroup Thead Tbody Tfoot Tr Th Td")
    @ parents("Form Label Button Fieldset Legend Datalist Optgroup Output")
    @ parents("Progress Meter Details Summary Menu Audio Video Math");
  };

  let t: Typ.t =
    sum_type(
      List.map(elements, ~f=((name, kind)) =>
        (
          name,
          switch (kind) {
          | Text => Some(string())
          | Break => None
          | Parent(_)
          | Select => Some(elem_body)
          | Leaf(_) => Some(attrs_only)
          | TextArea
          | Option => Some(prod([attrs_only, string()]))
          | Custom => Some(prod([string(), attrs_only, children]))
          | Keyed =>
            Some(
              prod([
                string(),
                attrs_only,
                list(prod([string(), item("Html")])),
              ]),
            )
          },
        )
      ),
    );

  let attr: Typ.t =
    sum_type(
      [
        /* Identity */
        ("Id", Some(string())),
        ("For", Some(string())),
        ("TabIndex", Some(int())),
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
        /* Any other attribute: (name, value), or a boolean one */
        ("Create", Some(prod([string(), string()]))),
        ("BoolAttr", Some(prod([string(), bool()]))),
      ]
      @ Event.attributes(msg()),
    );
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
 * machine. `Meta2` is the second such modifier: Control on macOS, where
 * Option is for typing characters, and Alt elsewhere. `Ctrl` is the literal
 * control key, for bindings that should NOT follow the platform.
 *
 * `Unbound` is how an action says it has no shortcut — the reason the type
 * is a sum rather than a bare String. */
module Shortcut = {
  /* ---- The Hazel types, registered in the builtin context ---- */

  /* type KeyMod = Meta + Meta2 + Ctrl + Shift + Alt */
  let key_mod_typ: Typ.t =
    sum_type([
      ("Meta", None),
      ("Meta2", None),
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
    | Meta2
    | Ctrl
    | Shift
    | Alt;

  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type binding =
    | Unbound
    | Bound(list(key_mod), string);

  /* Canonical order both in the recorder and in resolved chords. */
  let all_key_mods = [Meta, Meta2, Ctrl, Alt, Shift];

  let name_of_key_mod = (m: key_mod): string =>
    switch (m) {
    | Meta => "Meta"
    | Meta2 => "Meta2"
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

  /* The platform modifiers record as the abstract `Meta` and `Meta2`, never
     as a literal cmd/ctrl/alt — that is what makes a shortcut recorded here
     mean the same thing on another machine. In particular, Alt recorded on
     PC must not become Option on a Mac, which types characters. */
  let mods_of = (key: Util.Key.t): list(key_mod) => {
    let platform =
      switch (key.sys) {
      | Mac =>
        (Poly.equal(key.meta, Down) ? [Meta] : [])
        @ (Poly.equal(key.ctrl, Down) ? [Meta2] : [])
        @ (Poly.equal(key.alt, Down) ? [Alt] : [])
      | PC =>
        (
          Poly.equal(key.ctrl, Down) || Poly.equal(key.meta, Down)
            ? [Meta] : []
        )
        @ (Poly.equal(key.alt, Down) ? [Meta2] : [])
      };
    platform @ (Poly.equal(key.shift, Down) ? [Shift] : []);
  };

  /* Recording, yielding a character in the editor and dispatching it must
     agree. Option can compose a different character or a dead key. Use the
     physical name where known and the reported character elsewhere. */
  let binding_of_key = (key: Util.Key.t): option(binding) => {
    let bind = name => Some(Bound(mods_of(key), name));
    switch (key.key) {
    | U(_)
    | D("Control" | "Shift" | "Alt" | "Meta") => None
    | D("ArrowUp") => bind("up")
    | D("ArrowDown") => bind("down")
    | D("ArrowLeft") => bind("left")
    | D("ArrowRight") => bind("right")
    | D(" ") => bind("space")
    | D(raw) =>
      let physical =
        switch (key.sys, key.alt) {
        | (Mac, Down) => Util.Key.name_of_code(key.code)
        | (Mac, Up)
        | (PC, Up | Down) => None
        };
      switch (physical) {
      | Some(name) => bind(name)
      | None =>
        String.equal(raw, "Dead") ? None : bind(String.lowercase(raw))
      };
    };
  };

  let string_of_key_mod = (m: key_mod): string =>
    switch (m) {
    | Meta => Util.Os.is_mac^ ? "cmd" : "ctrl"
    | Meta2 => Util.Os.is_mac^ ? "ctrl" : "alt"
    | Ctrl => "ctrl"
    | Shift => "shift"
    | Alt => "alt"
    };

  /* Two portable and literal modifiers may resolve to the same key. Keep
     the portable one for the widget's tooltip without rewriting the slide. */
  let ordered_mods = (mods: list(key_mod)): list(key_mod) =>
    List.filter_map(["cmd", "ctrl", "alt", "shift"], ~f=name =>
      List.find(all_key_mods, ~f=m =>
        String.equal(name, string_of_key_mod(m))
        && List.mem(mods, m, ~equal=equal_key_mod)
      )
    );

  let string_of_chord = (mods: list(key_mod), key: string): string =>
    String.concat(
      ~sep="+",
      List.map(~f=string_of_key_mod, ordered_mods(mods)) @ [key],
    );

  let string_of_binding = (b: binding): option(string) =>
    switch (b) {
    | Unbound => None
    | Bound(mods, key) => Some(string_of_chord(mods, key))
    };

  /* ---- Display: how a resolved chord is written for the user ---- */

  /* One part of a chord, a modifier or the key, as the platform writes it. */
  let symbol = (part: string): string =>
    switch (part, Util.Os.is_mac^) {
    | ("cmd", _) => {js|⌘|js}
    | ("ctrl", true) => {js|⌃|js}
    | ("ctrl", false) => "Ctrl"
    | ("alt", true) => {js|⌥|js}
    | ("alt", false) => "Alt"
    | ("shift", true) => {js|⇧|js}
    | ("shift", false) => "Shift"
    | ("left", _) => {js|←|js}
    | ("right", _) => {js|→|js}
    | ("up", _) => {js|↑|js}
    | ("down", _) => {js|↓|js}
    | ("tab", _) => {js|⇥|js}
    | ("space", _) => {js|␣|js}
    | ("enter", _) => {js|↩|js}
    | ("escape", _) => "Esc"
    | ("backspace", _) => {js|⌫|js}
    | (key, _) => String.uppercase(key)
    };

  /* A whole chord, from string_of_binding's form: "ctrl+p" is ⌃P on a Mac
     and Ctrl+P elsewhere. A literal "+" key leaves two trailing empty strings
     after splitting on '+'; restore it as the key part. */
  let label_of_chord = (chord: string): string => {
    let parts =
      switch (List.rev(String.split(chord, ~on='+'))) {
      | ["", "", ...mods] => List.rev(["+", ...mods])
      | _ => String.split(chord, ~on='+')
      };
    parts
    |> List.map(~f=symbol)
    |> String.concat(~sep=Util.Os.is_mac^ ? "" : "+");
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
    "Html",
    HTML.params,
    rec_(builtin_binder("Html"), Typ.type_function(HTML.params, HTML.t)),
    HTML.t,
  ),
  (
    "Attr",
    HTML.params,
    Typ.type_function(HTML.params, HTML.attr),
    HTML.attr,
  ),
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
    written_at: None,
    kind: Ctx.Singleton(typ),
    typ_kind: TypKind.of_param_count(List.length(params)),
  });

/* Product types: names to annotate with, but no constructors. */
let product_aliases: list((string, Typ.t)) = Event.aliases;

/* TVarEntries for each alias, with the kind matching the param count
   (`Type` for n=0, `(Type) -> Type` for n=1, etc.), and for each
   product alias, of kind `Type`. */
let types: list(Ctx.entry) =
  List.map(
    ~f=
      ((name, params, typ, _body)) => create_type_alias(~params, name, typ),
    parameterized_aliases
    @ List.map(~f=((name, typ)) => (name, [], typ, typ), product_aliases),
  );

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

let builtins = Option.builtins;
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
