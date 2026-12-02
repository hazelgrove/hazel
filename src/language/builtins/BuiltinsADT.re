open BuiltinsUtil;
module Fresh = IdTagged.FreshGrammar;
open Fresh.Typ;

let sum_type = (variants: list((Constructor.t, option(Typ.t)))): Typ.t =>
  variants
  |> List.map(~f=((name, typ_opt)) =>
       ConstructorMap.Variant(
         name,
         ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ()),
         typ_opt,
       )
     )
  |> sum;

let meta_type: Typ.t =
  sum_type([
    (Constructor.filter_any_exp, None),
    (Constructor.filter_any_value, None),
  ]);

module Ord = {
  let t: Typ.t =
    sum_type([
      (Constructor.of_literal("Lt"), None),
      (Constructor.of_literal("Eq"), None),
      (Constructor.of_literal("Gt"), None),
    ]);

  /* the type a constructor of the sum carries */
  let ty = Typ.compute(Ctx.empty, t);

  open IdTagged.FreshGrammar;
  let lt = Exp.constructor(Constructor.of_literal("Lt"), Some(Some(ty)));
  let eq = Exp.constructor(Constructor.of_literal("Eq"), Some(Some(ty)));
  let gt = Exp.constructor(Constructor.of_literal("Gt"), Some(Some(ty)));
  let lt_pat =
    Pat.constructor(Constructor.of_literal("Lt"), Some(Some(ty)));
  let eq_pat =
    Pat.constructor(Constructor.of_literal("Eq"), Some(Some(ty)));
  let gt_pat =
    Pat.constructor(Constructor.of_literal("Gt"), Some(Some(ty)));
};

module Either = {
  let t: Typ.t =
    sum_type([
      (
        Constructor.of_literal("Left"),
        Some(Unknown(Internal) |> Typ.fresh),
      ),
      (
        Constructor.of_literal("Right"),
        Some(Unknown(Internal) |> Typ.fresh),
      ),
    ]);

  /* the type a constructor of the sum carries */
  let ty = Typ.compute(Ctx.empty, t);

  open IdTagged.FreshGrammar;
  let pat_left =
    Pat.constructor(
      Constructor.of_literal("Left"),
      Some(Some(Ty.arrow(Ty.unknown(SynSwitch), ty))),
    );
  let pat_right =
    Pat.constructor(
      Constructor.of_literal("Right"),
      Some(Some(Ty.arrow(Ty.unknown(SynSwitch), ty))),
    );
};

module Option = {
  let t: Typ.t =
    sum_type([
      (Constructor.of_literal("None"), None),
      (
        Constructor.of_literal("Some"),
        Some(Unknown(Internal) |> Typ.fresh),
      ),
    ]);

  /* the type a constructor of the sum carries */
  let ty = Typ.compute(Ctx.empty, t);

  open IdTagged.FreshGrammar;

  // Confirm that we want the type on the constructors for both expressions and patterns
  let none =
    Exp.constructor(Constructor.of_literal("None"), Some(Some(ty)));

  let some =
    Exp.constructor(
      Constructor.of_literal("Some"),
      Some(Some(Ty.arrow(Ty.unknown(SynSwitch), ty))),
    );

  let pat_none =
    Pat.constructor(Constructor.of_literal("None"), Some(Some(ty)));

  let pat_some =
    Pat.constructor(
      Constructor.of_literal("Some"),
      Some(Some(Ty.arrow(Ty.unknown(SynSwitch), ty))),
    );

  let builtins: list(hazel_fn) = [
    {
      str: {|fix option_map -> fun (opt, f) -> case opt
               | None => None
               | Some(x) => Some(f(x))
             end|},
      name: Var.of_literal("option_map"),
      arg:
        Prod([
          Unlabeled(t),
          Unlabeled(arrow(unknown(Internal), unknown(Internal))),
        ]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("option_map")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("opt")),
                  Pat.var(Var.of_literal("f")),
                ]),
                match(
                  var(Var.of_literal("opt")),
                  [
                    (pat_none, none),
                    (
                      Pat.ap(pat_some, Pat.var(Var.of_literal("x"))),
                      ap(
                        Forward,
                        some,
                        ap(
                          Forward,
                          var(Var.of_literal("f")),
                          var(Var.of_literal("x")),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("option_map"))),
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
      name: Var.of_literal("option_bind"),
      arg:
        Prod([
          Unlabeled(t),
          Unlabeled(arrow(unknown(Internal), unknown(Internal))),
        ]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("option_bind")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("opt")),
                  Pat.var(Var.of_literal("f")),
                ]),
                match(
                  var(Var.of_literal("opt")),
                  [
                    (pat_none, none),
                    (
                      Pat.ap(pat_some, Pat.var(Var.of_literal("x"))),
                      ap(
                        Forward,
                        var(Var.of_literal("f")),
                        var(Var.of_literal("x")),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("option_bind"))),
              ),
              None,
            )
          )
        );
      },
    },
    {
      name: Var.of_literal("option_to_list"),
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
              Pat.var(Var.of_literal("option_to_list")),
              fun_(
                Pat.var(Var.of_literal("opt")),
                match(
                  var(Var.of_literal("opt")),
                  [
                    (pat_none, list_lit([])),
                    (
                      Pat.ap(pat_some, Pat.var(Var.of_literal("x"))),
                      list_lit([var(Var.of_literal("x"))]),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("option_to_list"))),
              ),
              None,
            )
          )
        );
      },
    },
  ];
};

module JSON = {
  /* Self-reference for the recursive type */
  let self: Typ.t = var(TypVar.of_literal("JSON"));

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
      Fresh.TPat.var(TypVar.of_literal("JSON")),
      sum_type([
        (
          Constructor.of_literal("Assoc"),
          Some(list(prod([string(), self]))),
        ),
        (Constructor.of_literal("Bool"), Some(bool())),
        (Constructor.of_literal("Float"), Some(float())),
        (Constructor.of_literal("Int"), Some(int())),
        (Constructor.of_literal("List"), Some(list(self))),
        (Constructor.of_literal("String"), Some(string())),
        (Constructor.of_literal("Null"), None),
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
      (Constructor.of_literal("Meta"), None),
      (Constructor.of_literal("Ctrl"), None),
      (Constructor.of_literal("Shift"), None),
      (Constructor.of_literal("Alt"), None),
    ]);

  /* The chord: which modifiers are held, and the key itself. */
  let chord_typ: Typ.t =
    prod([list(var(TypVar.of_literal("KeyMod"))), string()]);

  /* type Shortcut = Unbound + Bound(([KeyMod], String)) */
  let typ: Typ.t =
    sum_type([
      (Constructor.of_literal("Unbound"), None),
      (Constructor.of_literal("Bound"), Some(chord_typ)),
    ]);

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
    IdTagged.FreshGrammar.Exp.constructor(
      Constructor.of_literal(name),
      None,
    );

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

  /* A binding as written: `Unbound`, or `Bound` applied to a list of key
     modifiers and the key, under any parentheses */
  let binding_of_written = (e: SyntaxTerm.Exp.t): option(binding) => {
    let rec unparen = (e: SyntaxTerm.Exp.t) =>
      switch (e.term) {
      | Parens(e) => unparen(e)
      | _ => e
      };
    let ctr_is = (name, e) =>
      switch (SyntaxTerm.Exp.ctr_name(e)) {
      | Some(c) => String.equal(Constructor.to_string(c), name)
      | None => false
      };
    let key_mod = e =>
      List.find(all_key_mods, ~f=m => ctr_is(name_of_key_mod(m), e));
    switch (unparen(e).term) {
    | Ap(Forward, f, arg) when ctr_is("Bound", f) =>
      switch (unparen(ApArg.exp(arg)).term) {
      | Tuple([Unlabeled(mods), Unlabeled(key)]) =>
        switch (unparen(mods).term, unparen(key).term) {
        | (ListLit(ms), Atom(String(k))) =>
          Some(Bound(List.filter_map(~f=key_mod, ms), k))
        | _ => None
        }
      | _ => None
      }
    | _ => ctr_is("Unbound", e) ? Some(Unbound) : None
    };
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
  let self: Typ.t = var(TypVar.of_literal("ColorValue"));

  /* type ColorValue =
     + Oklch((Float, Float, Float))   /* l 0..100, chroma, hue degrees */
     + Fade((ColorValue, Float))      /* alpha 0..100 */
     + Rgb((Int, Int, Int))          /* sRGB bytes, 0..255 */
     + Transparent */
  let typ: Typ.t =
    rec_(
      Fresh.TPat.var(TypVar.of_literal("ColorValue")),
      sum_type([
        (
          Constructor.of_literal("Oklch"),
          Some(prod([float(), float(), float()])),
        ),
        (Constructor.of_literal("Fade"), Some(prod([self, float()]))),
        (Constructor.of_literal("Rgb"), Some(prod([int(), int(), int()]))),
        (Constructor.of_literal("Transparent"), None),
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
    IdTagged.FreshGrammar.Exp.constructor(
      Constructor.of_literal(name),
      None,
    );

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
let type_aliases: list((TypVar.t, Typ.t)) = [
  (TypVar.of_literal("Ord"), Ord.t),
  (TypVar.of_literal("Option"), Option.t),
  (TypVar.of_literal("Either"), Either.t),
  (TypVar.of_literal("JSON"), JSON.t),
  (TypVar.of_literal("KeyMod"), Shortcut.key_mod_typ),
  (TypVar.of_literal("Shortcut"), Shortcut.typ),
  (TypVar.of_literal("ColorValue"), Color.typ),
  (TypVar.of_literal("$Meta"), meta_type),
];

/* The aliases' definitions, computed: they are written with the grammar's
   builders and mention no other alias */
let computed_aliases: list((TypVar.t, Ty.t)) =
  List.map(type_aliases, ~f=((name, typ)) =>
    (name, Typ.compute(Ctx.empty, typ))
  );

let create_type_alias = (name: TypVar.t, typ: Ty.t): Ctx.entry =>
  Ctx.TVarEntry({
    name,
    id: Id.invalid,
    kind: Ctx.Singleton(typ),
  });

// Convert type aliases to context entries
let types: list(Ctx.entry) =
  List.map(
    ~f=((name, typ)) => create_type_alias(name, typ),
    computed_aliases,
  );

// Add constructors for type aliases to the context
let constructors: Ctx.t = {
  List.fold_left(
    ~f=
      (ctx, (name, typ)) => {
        let cons_map =
          switch (Ty.term_of(typ)) {
          | Sum(cons_map) => cons_map
          | Rec(_, tbody) =>
            switch (Ty.term_of(tbody)) {
            | Sum(cons_map) => cons_map
            | _ => failwith("Type alias must be a sum type")
            }
          | _ => failwith("Type alias must be a sum type")
          };
        Ctx.add_ctrs(ctx, name, cons_map);
      },
    ~init=Ctx.empty,
    computed_aliases,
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
    name: Var.of_literal(name),
    arg: Prod([Unlabeled(ty), Unlabeled(ty)]),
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
    name: Var.of_literal("invert_ord"),
    arg: Ord.t.term,
    ret: Ord.t.term,
    imp: d =>
      switch (DHExp.term_of(d)) {
      | Constructor(c, _) =>
        switch (Constructor.to_string(c)) {
        | "Lt" => Some(Ord.gt)
        | "Gt" => Some(Ord.lt)
        | "Eq" => Some(Ord.eq)
        | _ => None
        }
      | _ => None
      },
    custom_statics: None,
  };

let ord_builtins: list(BuiltinsUtil.fn) =
  [invert_ord] @ List.map(~f=of_atom_compare, Atom.compare_builtins);
