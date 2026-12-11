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

  open IdTagged.FreshGrammar;
  let lt = Exp.constructor("Lt", Some(Some(t)));
  let eq = Exp.constructor("Eq", Some(Some(t)));
  let gt = Exp.constructor("Gt", Some(Some(t)));
  let lt_pat = Pat.constructor("Lt", Some(Some(t)));
  let eq_pat = Pat.constructor("Eq", Some(Some(t)));
  let gt_pat = Pat.constructor("Gt", Some(Some(t)));
};

module Either = {
  let t: Typ.t =
    sum_type([
      ("Left", Some(Unknown(Internal) |> Typ.fresh)),
      ("Right", Some(Unknown(Internal) |> Typ.fresh)),
    ]);

  open IdTagged.FreshGrammar;
  let pat_left =
    Pat.constructor("Left", Some(Some(arrow(unknown(SynSwitch), t))));
  let pat_right =
    Pat.constructor("Right", Some(Some(arrow(unknown(SynSwitch), t))));
};

module Option = {
  let t: Typ.t =
    sum_type([
      ("None", None),
      ("Some", Some(Unknown(Internal) |> Typ.fresh)),
    ]);

  open IdTagged.FreshGrammar;

  // Confirm that we want the type on the constructors for both expressions and patterns
  let none = Exp.constructor("None", Some(Some(t)));

  let some =
    Exp.constructor("Some", Some(Some(arrow(unknown(SynSwitch), t))));

  let pat_none = Pat.constructor("None", Some(Some(t)));

  let pat_some =
    Pat.constructor("Some", Some(Some(arrow(unknown(SynSwitch), t))));

  let builtins: list(hazel_fn) = [
    {
      str: {|fix option_map -> fun (opt, f) -> case opt
               | None => None
               | Some(x) => Some(f(x))
             end|},
      name: "option_map",
      arg: Prod([t, arrow(unknown(Internal), unknown(Internal))]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var("option_map"),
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
              None,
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
      arg: Prod([t, arrow(unknown(Internal), unknown(Internal))]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var("option_bind"),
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
              None,
            )
          )
        );
      },
    },
    {
      name: "option_to_list",
      arg: t.term,
      ret: List(unknown(Internal)),
      str: {|fix option_to_list -> fun opt -> case opt
               | None => []
               | Some x => [x]
             end|},
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var("option_to_list"),
              fn(
                Pat.var("opt"),
                match(
                  var("opt"),
                  [
                    (pat_none, list_lit([])),
                    (
                      Pat.ap(pat_some, Pat.var("x")),
                      list_lit([var("x")]),
                    ),
                  ],
                ),
                None,
                Some("option_to_list+"),
              ),
              None,
            )
          )
        );
      },
    },
  ];
};

// Event data types for keyboard and mouse events.
// Labeled so handlers can use projection (e.key, e.ctrl) instead of
// positional destructuring.
module Event = {
  let field = (name: string, ty: Typ.t): Typ.t =>
    tup_label(label(name), ty);

  // KeyEvent: (key=String, code=String, ctrl=Bool, shift=Bool, alt=Bool, meta=Bool)
  let key: Typ.t =
    prod([
      field("key", string()),
      field("code", string()),
      field("ctrl", bool()),
      field("shift", bool()),
      field("alt", bool()),
      field("meta", bool()),
    ]);

  // MouseEvent: (x=Float, y=Float, button=Int, ctrl=Bool, shift=Bool, alt=Bool, meta=Bool)
  // button: 0=left, 1=middle, 2=right
  let mouse: Typ.t =
    prod([
      field("x", float()),
      field("y", float()),
      field("button", int()),
      field("ctrl", bool()),
      field("shift", bool()),
      field("alt", bool()),
      field("meta", bool()),
    ]);
};

module HTML = {
  // Helper for elements with attrs and children: (List(Attr), List(HTML))
  let elem_body = () => prod([list(var("Attr")), list(var("HTML"))]);
  // Helper for elements with attrs only: List(Attr)
  let attrs_only = () => list(var("Attr"));

  let t: Typ.t =
    IdTagged.FreshGrammar.Typ.rec_(
      builtin_binder("HTML"),
      sum_type([
        // === Text content ===
        ("Text", Some(string())),
        // === Primitive value display (convenience) ===
        ("Bool", Some(bool())),
        ("Int", Some(int())),
        ("Float", Some(float())),
        // === Structural elements ===
        ("Div", Some(elem_body())),
        ("Span", Some(elem_body())),
        ("P", Some(elem_body())),
        ("Pre", Some(elem_body())),
        ("Code", Some(elem_body())),
        ("Blockquote", Some(elem_body())),
        // === Headings ===
        ("H1", Some(elem_body())),
        ("H2", Some(elem_body())),
        ("H3", Some(elem_body())),
        ("H4", Some(elem_body())),
        ("H5", Some(elem_body())),
        ("H6", Some(elem_body())),
        // === Lists ===
        ("Ul", Some(elem_body())),
        ("Ol", Some(elem_body())),
        ("Li", Some(elem_body())),
        // === Forms ===
        ("Form", Some(elem_body())),
        ("Label", Some(elem_body())),
        ("Input", Some(attrs_only())),
        ("TextArea", Some(prod([attrs_only(), string()]))), // attrs, content
        ("Button", Some(elem_body())), // Changed: now takes children too
        ("Select", Some(elem_body())),
        ("Option", Some(prod([attrs_only(), string()]))), // attrs, label text
        // === Links and media ===
        ("A", Some(elem_body())),
        ("Img", Some(attrs_only())),
        // === Tables ===
        ("Table", Some(elem_body())),
        ("Thead", Some(elem_body())),
        ("Tbody", Some(elem_body())),
        ("Tr", Some(elem_body())),
        ("Th", Some(elem_body())),
        ("Td", Some(elem_body())),
        // === Semantic sections ===
        ("Header", Some(elem_body())),
        ("Footer", Some(elem_body())),
        ("Nav", Some(elem_body())),
        ("Main", Some(elem_body())),
        ("Section", Some(elem_body())),
        ("Article", Some(elem_body())),
        ("Aside", Some(elem_body())),
        // === Utility elements ===
        ("Br", None),
        ("Hr", Some(attrs_only())),
        // === Generic element (escape hatch) ===
        // Node(tagName, attrs, children)
        ("Node", Some(prod([string(), attrs_only(), list(var("HTML"))]))),
      ]),
    );

  let attr: Typ.t =
    sum_type([
      // === Identity ===
      ("Id", Some(string())),
      ("Class", Some(string())),
      ("Classes", Some(list(string()))),
      // === Common properties ===
      ("Disabled", Some(bool())),
      ("Placeholder", Some(string())),
      ("Value", Some(string())),
      ("Checked", Some(bool())),
      ("Selected", Some(bool())),
      ("ReadOnly", Some(bool())),
      ("Required", Some(bool())),
      ("AutoFocus", Some(bool())),
      // === Links/media ===
      ("Href", Some(string())),
      ("Src", Some(string())),
      ("AltText", Some(string())),
      ("Title", Some(string())),
      ("Target", Some(string())),
      // === Input specifics ===
      ("Type", Some(string())),
      ("Name", Some(string())),
      ("Min", Some(string())),
      ("Max", Some(string())),
      ("Step", Some(string())),
      ("MaxLength", Some(int())),
      ("Pattern", Some(string())),
      // === Layout ===
      ("Width", Some(string())),
      ("Height", Some(string())),
      ("ColSpan", Some(int())),
      ("RowSpan", Some(int())),
      // === Styling ===
      ("Style", Some(list(prod([string(), string()])))),
      // === Data attributes ===
      ("Data", Some(prod([string(), string()]))), // data-{name}={value}
      // === Event handlers (Elm-style: handlers produce messages) ===
      // Simple events: handler IS the msg value (Unknown)
      ("OnClick", Some(unknown(Internal))),
      ("OnDoubleClick", Some(unknown(Internal))),
      ("OnMouseEnter", Some(unknown(Internal))),
      ("OnMouseLeave", Some(unknown(Internal))),
      ("OnFocus", Some(unknown(Internal))),
      ("OnBlur", Some(unknown(Internal))),
      ("OnSubmit", Some(unknown(Internal))),
      // Events with mouse data: MouseEvent -> msg
      ("OnMouseDown", Some(arrow(var("MouseEvent"), unknown(Internal)))),
      ("OnMouseUp", Some(arrow(var("MouseEvent"), unknown(Internal)))),
      ("OnMouseMove", Some(arrow(var("MouseEvent"), unknown(Internal)))),
      // Mouse events with element-relative position: (x, y) in px -> msg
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
      // Wheel with element-relative position: (x, y, dx, dy) -> msg
      (
        "OnWheelAt",
        Some(
          arrow(prod([int(), int(), float(), float()]), unknown(Internal)),
        ),
      ),
      // Events with key data: KeyEvent -> msg
      ("OnKeyDown", Some(arrow(var("KeyEvent"), unknown(Internal)))),
      ("OnKeyUp", Some(arrow(var("KeyEvent"), unknown(Internal)))),
      ("OnKeyPress", Some(arrow(var("KeyEvent"), unknown(Internal)))),
      // Events with string data: String -> msg
      ("OnInput", Some(arrow(string(), unknown(Internal)))),
      ("OnChange", Some(arrow(string(), unknown(Internal)))),
      // === Generic attribute escape hatches ===
      ("Create", Some(prod([string(), string()]))), // generic attr(name, value)
      ("BoolAttr", Some(prod([string(), bool()]))) // generic bool attr
    ]);
};

// Command type for side effects (fire-and-forget)
module Cmd = {
  let t: Typ.t =
    IdTagged.FreshGrammar.Typ.rec_(
      builtin_binder("Cmd"),
      sum_type([
        // === No-op ===
        ("CmdNone", None),
        // === Batch multiple commands ===
        ("CmdBatch", Some(list(var("Cmd")))),
        // === DOM manipulation ===
        ("Focus", Some(string())), // element id
        ("Blur", Some(string())), // element id
        ("ScrollIntoView", Some(string())), // element id
        ("ScrollTo", Some(prod([string(), float(), float()]))), // id, x, y
        // === Clipboard ===
        ("CopyToClipboard", Some(string())),
        // === Time-delayed message dispatch ===
        ("Delay", Some(prod([float(), unknown(Internal)]))), // ms, msg
        // === Sound ===
        ("PlayTone", Some(prod([float(), float()]))), // freq Hz, duration ms
        // === Speech ===
        ("Say", Some(string())),
        // === Randomness (Elm-style: drawn at the boundary, not in eval) ===
        ("Random", Some(arrow(float(), unknown(Internal)))), // [0,1) -> msg
        // === Debugging ===
        ("Log", Some(string())),
      ]),
    );
};

// Subscription type for event sources (continuous events)
module Sub = {
  let t: Typ.t =
    IdTagged.FreshGrammar.Typ.rec_(
      builtin_binder("Sub"),
      sum_type([
        // === No-op ===
        ("SubNone", None),
        // === Batch multiple subscriptions ===
        ("SubBatch", Some(list(var("Sub")))),
        // === Window events ===
        // OnResize: (Int, Int) -> msg
        (
          "OnResize",
          Some(arrow(prod([int(), int()]), unknown(Internal))),
        ),
        // OnVisibilityChange: Bool -> msg
        ("OnVisibilityChange", Some(arrow(bool(), unknown(Internal)))),
        // === Global keyboard (document level) ===
        // OnDocumentKeyDown: KeyEvent -> msg
        (
          "OnDocumentKeyDown",
          Some(arrow(var("KeyEvent"), unknown(Internal))),
        ),
        // OnDocumentKeyUp: KeyEvent -> msg
        (
          "OnDocumentKeyUp",
          Some(arrow(var("KeyEvent"), unknown(Internal))),
        ),
        // === Time-based ===
        // Every: (interval ms, Float -> msg)
        (
          "Every",
          Some(prod([float(), arrow(float(), unknown(Internal))])),
        ),
        // AnimationFrame: Float -> msg
        ("AnimationFrame", Some(arrow(float(), unknown(Internal)))),
      ]),
    );
};

// App type for full applications with Elm-style MVU architecture
// App = (init_model, update, view, subs) where
//   update: (msg, model) -> model, or (msg, model) -> (model, Cmd)
//   view: model -> HTML
//   subs: model -> Sub
module App = {
  let t: Typ.t =
    prod([
      unknown(Internal), // init_model
      arrow(
        prod([unknown(Internal), unknown(Internal)]), // update: (msg, model) ->
        unknown(Internal),
      ), //   model (or (model, Cmd))
      arrow(unknown(Internal), var("HTML")), // view: model -> HTML
      arrow(unknown(Internal), var("Sub")) // subs: model -> Sub
    ]);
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

// Text footprint of a livelit's GUI: the livelit `shape` member.
// Inline(w) is one line wide w columns; Block(w, h) and Tab(w, h) are
// h lines tall — code flows below a Block but continues on the TOP
// line beside a Tab.
module LivelitShape = {
  let t: Typ.t =
    sum_type([
      ("Inline", Some(int())),
      ("Block", Some(prod([int(), int()]))),
      ("Tab", Some(prod([int(), int()]))),
    ]);
};

// The optional second argument of a livelit's `view`: whether it is
// editable, that is, whether its actions rewrite the program (only at its
// literal), and its room: Free, where the view sizes itself by its shape
// (at its literal, in a probe's drawer), or Lines(lines, columns), a probe
// sample on the line. See UserLivelit.room.
//   type Room = + Free + Lines(Int, Int)
//   type ViewContext = (editable=Bool, room=Room)
module ViewContext = {
  let room: Typ.t =
    sum_type([("Free", None), ("Lines", Some(prod([int(), int()])))]);
  let t: Typ.t =
    prod([
      tup_label(label("editable"), bool()),
      tup_label(label("room"), var("Room")),
    ]);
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

  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type key_mod =
    | Meta
    | Ctrl
    | Shift
    | Alt;

  [@deriving (show({with_path: false}), sexp, yojson, eq)]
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
            list_lit(List.map(~f=exp_of_key_mod, mods)),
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
          | (Matches(ms), Matches(k)) =>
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

  [@deriving (show({with_path: false}), sexp, yojson, eq)]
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

  let rec exp_of: t => Exp.t =
    fun
    | Transparent => ctr("Transparent")
    | Oklch(l, c, h) =>
      IdTagged.FreshGrammar.Exp.(
        ap(Forward, ctr("Oklch"), tuple([float(l), float(c), float(h)]))
      )
    | Rgb(r, g, b) =>
      IdTagged.FreshGrammar.Exp.(
        ap(Forward, ctr("Rgb"), tuple([int(r), int(g), int(b)]))
      )
    | Fade(inner, a) =>
      IdTagged.FreshGrammar.Exp.(
        ap(Forward, ctr("Fade"), tuple([exp_of(inner), float(a)]))
      );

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
        Stdlib.Float.round(
          Stdlib.Float.min(1., Stdlib.Float.max(0., srgb_of_linear(v)))
          *. 255.,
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
    let s = Stdlib.Float.min(1., Stdlib.Float.max(0., s));
    let v = Stdlib.Float.min(1., Stdlib.Float.max(0., v));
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
    let byte = x => int_of_float(Stdlib.Float.round(x *. 255.));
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
    let mx = Stdlib.Float.max(rf, Stdlib.Float.max(gf, bf));
    let mn = Stdlib.Float.min(rf, Stdlib.Float.min(gf, bf));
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
      | '0' .. '9' => Some(Stdlib.Char.code(c) - 48)
      | 'a' .. 'f' => Some(Stdlib.Char.code(c) - 87)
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

// List of type aliases to add to the context
// Some are sum types (with constructors), others are product types (no constructors)
let type_aliases: list((string, Typ.t)) = [
  ("Ord", Ord.t),
  ("Option", Option.t),
  ("Either", Either.t),
  ("KeyEvent", Event.key),
  ("MouseEvent", Event.mouse),
  ("HTML", HTML.t),
  ("Attr", HTML.attr),
  ("Cmd", Cmd.t),
  ("Sub", Sub.t),
  ("App", App.t),
  ("JSON", JSON.t),
  ("KeyMod", Shortcut.key_mod_typ),
  ("Shortcut", Shortcut.typ),
  ("ColorValue", Color.typ),
  ("$Meta", meta_type),
  ("LivelitShape", LivelitShape.t),
  ("Room", ViewContext.room),
  ("ViewContext", ViewContext.t),
];

let create_type_alias = (name: string, typ: Typ.t): Ctx.entry =>
  Ctx.TVarEntry({
    name: TyVar.of_written(name),
    id: Id.invalid,
    kind: Ctx.Singleton(typ),
  });

// Convert type aliases to context entries
let types: list(Ctx.entry) =
  List.map(~f=((name, typ)) => create_type_alias(name, typ), type_aliases);

// Add constructors for sum type aliases to the context
// Product types (like KeyEvent, MouseEvent) have no constructors
let constructors: Ctx.t = {
  List.fold_left(
    ~f=
      (ctx, (name, typ)) => {
        switch (Typ.term_of(typ)) {
        | Sum(cons_map) =>
          Ctx.add_ctrs(ctx, TyVar.of_written(name), cons_map)
        | Rec(_, tbody) =>
          switch (Typ.term_of(tbody)) {
          | Sum(cons_map) =>
            Ctx.add_ctrs(ctx, TyVar.of_written(name), cons_map)
          | _ => ctx
          }
        | _ => ctx // Product types have no constructors to add
        }
      },
    ~init=Ctx.empty,
    type_aliases,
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
    arg: Prod([ty, ty]),
    ret: Ord.t.term,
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
    arg: Ord.t.term,
    ret: Ord.t.term,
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
