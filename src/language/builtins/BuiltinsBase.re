open Util;
open OptUtil.Syntax;
open BuiltinsUtil;
module Fresh = IdTagged.FreshGrammar;

open Fresh.Typ;
open Fresh;

let numeric_constants =
  Fresh.Exp.[
    {
      name: Var.of_literal("infinity"),
      typ: Atom(Float),
      imp: float(Float.infinity),
    },
    {
      name: Var.of_literal("neg_infinity"),
      typ: Atom(Float),
      imp: float(Float.neg_infinity),
    },
    {
      name: Var.of_literal("nan"),
      typ: Atom(Float),
      imp: float(Float.nan),
    },
    {
      name: Var.of_literal("epsilon_float"),
      typ: Atom(Float),
      imp: float(Stdlib.epsilon_float),
    },
    {
      name: Var.of_literal("pi"),
      typ: Atom(Float),
      imp: float(Float.pi),
    },
    {
      name: Var.of_literal("max_sint"),
      typ: Atom(SInt),
      imp: sint(Int.max_value),
    },
    {
      name: Var.of_literal("min_sint"),
      typ: Atom(SInt),
      imp: sint(Int.min_value),
    },
  ];

let misc_fns: list(BuiltinsUtil.fn) = [
  {
    /* Println for probes study */

    name: Var.of_literal("print"),
    arg: Unknown(Internal),
    ret: Prod([]),
    imp: _ => Some(Fresh.Exp.tuple([])),
    custom_statics: None,
  },
];

let numeric_fns: list(BuiltinsUtil.fn) = [
  {
    name: Var.of_literal("is_finite"),
    arg: Atom(Float),
    ret: Atom(Bool),
    imp: d => {
      let-unbox f = (Atom(Float), d);
      Some(Exp.bool(Float.is_finite(f)));
    },
    custom_statics: None,
  },
  {
    name: Var.of_literal("is_infinite"),
    arg: Atom(Float),
    ret: Atom(Bool),
    imp: d => {
      let-unbox f = (Atom(Float), d);
      Some(Exp.bool(Float.is_inf(f)));
    },
    custom_statics: None,
  },
  {
    name: Var.of_literal("is_nan"),
    arg: Atom(Float),
    ret: Atom(Bool),
    imp: d => {
      let-unbox f = (Atom(Float), d);
      Some(Exp.bool(Float.is_nan(f)));
    },
    custom_statics: None,
  },
  {
    name: Var.of_literal("abs"),
    arg: Atom(Int),
    ret: Atom(Int),
    imp: d => {
      let-unbox n = (Atom(Int), d);
      Some(Exp.big_int(Bigint.abs(n)));
    },
    custom_statics: None,
  },
  {
    name: Var.of_literal("abs_float"),
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Stdlib.abs_float),
    custom_statics: None,
  },
  {
    name: Var.of_literal("ceil"),
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Stdlib.ceil),
    custom_statics: None,
  },
  {
    name: Var.of_literal("floor"),
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Stdlib.floor),
    custom_statics: None,
  },
  {
    name: Var.of_literal("exp"),
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Stdlib.exp),
    custom_statics: None,
  },
  {
    name: Var.of_literal("log"),
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Stdlib.log),
    custom_statics: None,
  },
  {
    name: Var.of_literal("log10"),
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Stdlib.log10),
    custom_statics: None,
  },
  {
    name: Var.of_literal("sqrt"),
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Stdlib.sqrt),
    custom_statics: None,
  },
  {
    name: Var.of_literal("sin"),
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Stdlib.sin),
    custom_statics: None,
  },
  {
    name: Var.of_literal("cos"),
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Stdlib.cos),
    custom_statics: None,
  },
  {
    name: Var.of_literal("tan"),
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Stdlib.tan),
    custom_statics: None,
  },
  {
    name: Var.of_literal("asin"),
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Stdlib.asin),
    custom_statics: None,
  },
  {
    name: Var.of_literal("acos"),
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Stdlib.acos),
    custom_statics: None,
  },
  {
    name: Var.of_literal("atan"),
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Stdlib.atan),
    custom_statics: None,
  },
  {
    name: Var.of_literal("monus"),
    arg: Prod([Unlabeled(nat()), Unlabeled(nat())]),
    ret: Atom(Nat),
    imp:
      binary((d1, d2) => {
        let-unbox m = (Atom(Nat), d1);
        let-unbox n = (Atom(Nat), d2);
        if (Bigint.(<=)(m, n)) {
          Some(Exp.nat(Bigint.zero));
        } else {
          Some(Exp.nat(Bigint.(m - n)));
        };
      }),
    custom_statics: None,
  },
  {
    name: Var.of_literal("int_mod"),
    arg: Prod([Unlabeled(int()), Unlabeled(int())]),
    ret: Atom(Int),
    imp:
      binary((d1, d2) => {
        open Exp;
        let-unbox m = (Atom(Int), d1);
        let-unbox n = (Atom(Int), d2);
        if (Bigint.equal(n, Bigint.zero)) {
          Some(
            dynamic_error_hole(
              ap(Forward, builtin_fun("mod"), d1),
              DivideByZero,
            ),
          );
        } else {
          Some(big_int(Bigint.(%)(m, n)));
        };
      }),
    custom_statics: None,
  },
  {
    name: Var.of_literal("sint_mod"),
    arg: Prod([Unlabeled(sint()), Unlabeled(sint())]),
    ret: Atom(SInt),
    imp:
      binary((d1, d2) => {
        open Exp;
        let-unbox m = (Atom(SInt), d1);
        let-unbox n = (Atom(SInt), d2);
        if (n == 0) {
          Some(
            dynamic_error_hole(
              ap(Forward, builtin_fun("mod"), d1),
              DivideByZero,
            ),
          );
        } else {
          Some(sint(m mod n));
        };
      }),
    custom_statics: None,
  },
  {
    name: Var.of_literal("nat_mod"),
    arg: Prod([Unlabeled(nat()), Unlabeled(nat())]),
    ret: Atom(Nat),
    imp:
      binary((d1, d2) => {
        open Exp;
        let-unbox m = (Atom(Nat), d1);
        let-unbox n = (Atom(Nat), d2);
        if (Bigint.equal(n, Bigint.zero)) {
          Some(
            dynamic_error_hole(
              ap(Forward, builtin_fun("mod"), d1),
              DivideByZero,
            ),
          );
        } else {
          Some(nat(Bigint.(%)(m, n)));
        };
      }),
    custom_statics: None,
  },
  {
    name: Var.of_literal("float_mod"),
    arg: Prod([Unlabeled(float()), Unlabeled(float())]),
    ret: Atom(Float),
    imp:
      binary((d1, d2) => {
        open Exp;
        let-unbox m = (Atom(Float), d1);
        let-unbox n = (Atom(Float), d2);
        if (Float.equal(n, 0.0)) {
          Some(
            dynamic_error_hole(
              ap(Forward, builtin_fun("mod"), d1),
              DivideByZero,
            ),
          );
        } else {
          Some(float((Stdlib.modf(m /. n) |> fst) *. n));
        };
      }),
    custom_statics: None,
  },
  {
    /* Rounds half away from zero, matching OCaml's Float.round. */
    name: Var.of_literal("round"),
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Stdlib.Float.round),
    custom_statics: None,
  },
  {
    name: Var.of_literal("float_min"),
    arg: Prod([Unlabeled(float()), Unlabeled(float())]),
    ret: Atom(Float),
    imp:
      binary((d1, d2) => {
        let-unbox m = (Atom(Float), d1);
        let-unbox n = (Atom(Float), d2);
        Some(Exp.float(Stdlib.Float.min(m, n)));
      }),
    custom_statics: None,
  },
  {
    name: Var.of_literal("float_max"),
    arg: Prod([Unlabeled(float()), Unlabeled(float())]),
    ret: Atom(Float),
    imp:
      binary((d1, d2) => {
        let-unbox m = (Atom(Float), d1);
        let-unbox n = (Atom(Float), d2);
        Some(Exp.float(Stdlib.Float.max(m, n)));
      }),
    custom_statics: None,
  },
  {
    /* clamp(x, lo, hi). Bounds are ordered defensively so a caller passing
       them the wrong way round still gets a value inside the interval. */
    name: Var.of_literal("float_clamp"),
    arg:
      Prod([Unlabeled(float()), Unlabeled(float()), Unlabeled(float())]),
    ret: Atom(Float),
    imp:
      ternary((d1, d2, d3) => {
        let-unbox x = (Atom(Float), d1);
        let-unbox a = (Atom(Float), d2);
        let-unbox b = (Atom(Float), d3);
        let (lo, hi) = (Stdlib.Float.min(a, b), Stdlib.Float.max(a, b));
        Some(Exp.float(Stdlib.Float.min(hi, Stdlib.Float.max(lo, x))));
      }),
    custom_statics: None,
  },
];

let string_fns: list(BuiltinsUtil.fn) = [
  {
    name: Var.of_literal("string_length"),
    arg: Atom(String),
    ret: Atom(Int),
    imp: d => {
      let-unbox s = (Atom(String), d);
      Some(Exp.int(HazelString.length(s)));
    },
    custom_statics: None,
  },
  {
    name: Var.of_literal("string_trim"),
    arg: Atom(String),
    ret: Atom(String),
    imp: d => {
      let-unbox s = (Atom(String), d);
      Some(Exp.string(HazelString.trim(s)));
    },
    custom_statics: None,
  },
  {
    name: Var.of_literal("string_escaped"),
    arg: Atom(String),
    ret: Atom(String),
    imp: d => {
      let-unbox s = (Atom(String), d);
      Some(Exp.string(HazelString.escaped(s)));
    },
    custom_statics: None,
  },
  {
    name: Var.of_literal("string_unescaped"),
    arg: Atom(String),
    ret: Atom(String),
    imp: d => {
      let-unbox s = (Atom(String), d);
      Some(Exp.string(Scanf.unescaped(s)));
    },
    custom_statics: None,
  },
  {
    name: Var.of_literal("string_uppercase"),
    arg: Atom(String),
    ret: Atom(String),
    imp: d => {
      let-unbox s = (Atom(String), d);
      Some(Exp.string(HazelString.uppercase(s)));
    },
    custom_statics: None,
  },
  {
    name: Var.of_literal("string_lowercase"),
    arg: Atom(String),
    ret: Atom(String),
    imp: d => {
      let-unbox s = (Atom(String), d);
      Some(Exp.string(HazelString.lowercase(s)));
    },
    custom_statics: None,
  },
  {
    name: Var.of_literal("string_capitalize"),
    arg: Atom(String),
    ret: Atom(String),
    imp: d => {
      let-unbox s = (Atom(String), d);
      Some(Exp.string(HazelString.capitalize(s)));
    },
    custom_statics: None,
  },
  {
    name: Var.of_literal("string_uncapitalize"),
    arg: Atom(String),
    ret: Atom(String),
    imp: d => {
      let-unbox s = (Atom(String), d);
      Some(Exp.string(HazelString.uncapitalize(s)));
    },
    custom_statics: None,
  },
  {
    name: Var.of_literal("string_join"),
    arg: Prod([Unlabeled(string()), Unlabeled(list(string()))]),
    ret: Atom(String),
    imp:
      binary((d1, d2) => {
        let string_of: DHExp.t => option(string) =
          d => {
            let-unbox s = (Atom(String), d);
            Some(s);
          };
        let-unbox s1 = (Atom(String), d1);
        let-unbox xs = (ListLit, d2);
        let* xs' = List.map(~f=string_of, xs) |> Util.OptUtil.sequence;
        Some(Exp.string(String.concat(~sep=s1, xs')));
      }),
    custom_statics: None,
  },
  {
    name: Var.of_literal("string_sub"),
    arg: Prod([Unlabeled(string()), Unlabeled(int()), Unlabeled(int())]),
    ret: Atom(String),
    imp:
      /* Offsets and lengths are in graphemes, so a slice never splits a
         cluster; out-of-range slices still land in an IndexOutOfBounds hole. */
      ternary((d1, d2, d3) => {
        open Exp;
        let-unbox s = (Atom(String), d1);
        let-unbox idx = (Atom(Int), d2);
        let-unbox len = (Atom(Int), d3);
        let sliced =
          switch (Bigint.to_int(idx), Bigint.to_int(len)) {
          | (Some(idx), Some(len)) => HazelString.sub(s, idx, len)
          | _ => None
          };
        switch (sliced) {
        | Some(sliced) => Some(string(sliced))
        | None =>
          let d' = BuiltinFun("string_sub") |> DHExp.fresh;
          let d' = Ap(Forward, d', d1) |> DHExp.fresh;
          let d' = DynamicErrorHole(d', IndexOutOfBounds) |> DHExp.fresh;
          Some(d');
        };
      }),
    custom_statics: None,
  },
  {
    name: Var.of_literal("string_split"),
    arg: Prod([Unlabeled(string()), Unlabeled(string())]),
    ret: List(string()),
    imp:
      /* d1 is the (literal) separator, d2 the string being split. */
      binary((d1, d2) => {
        open Exp;
        let-unbox sep = (Atom(String), d1);
        let-unbox s = (Atom(String), d2);
        let parts = HazelString.split(sep, s) |> List.map(~f=s => string(s));
        Some(list_lit(parts));
      }),
    custom_statics: None,
  },
  {
    name: Var.of_literal("string_match"),
    arg: Prod([Unlabeled(string()), Unlabeled(string())]),
    ret: Atom(Bool),
    imp:
      binary((d1, d2) => {
        let-unbox regexp = (Atom(String), d1);
        let-unbox str = (Atom(String), d2);
        Some(Exp.bool(HazelString.matches(regexp, str)));
      }),
    custom_statics: None,
  },
  {
    name: Var.of_literal("string_replace"),
    arg:
      Prod([
        Unlabeled(string()),
        Unlabeled(string()),
        Unlabeled(string()),
      ]),
    ret: Atom(String),
    imp:
      ternary((d1, d2, d3) => {
        let-unbox regexp = (Atom(String), d1);
        let-unbox str = (Atom(String), d2);
        let-unbox repl = (Atom(String), d3);
        Some(Exp.string(HazelString.replace(regexp, str, repl)));
      }),
    custom_statics: None,
  },
  {
    name: Var.of_literal("string_search"),
    arg:
      Prod([Unlabeled(string()), Unlabeled(string()), Unlabeled(int())]),
    ret: Atom(Int),
    imp:
      ternary((d1, d2, d3) => {
        /* Start index and result are both grapheme offsets, so the result
           feeds straight into string_sub. -1 if not found. */
        let-unbox regexp = (Atom(String), d1);
        let-unbox str = (Atom(String), d2);
        let-unbox idx = (Atom(Int), d3);
        Some(
          Exp.int(
            switch (Bigint.to_int(idx)) {
            | None => (-1)
            | Some(idx) => HazelString.search(regexp, str, idx)
            },
          ),
        );
      }),
    custom_statics: None,
  },
];

let pair_fns: list(BuiltinsUtil.fn) = [
  {
    name: Var.of_literal("fst"),
    arg:
      Prod([Unlabeled(unknown(Internal)), Unlabeled(unknown(Internal))]),
    ret: Unknown(Internal),
    imp: d => {
      let-unbox t = (Tuple(2), d);
      switch (t) {
      | [x, _] => Some(x)
      | _ => None
      };
    },
    custom_statics: None,
  },
  {
    name: Var.of_literal("snd"),
    arg:
      Prod([Unlabeled(unknown(Internal)), Unlabeled(unknown(Internal))]),
    ret: Unknown(Internal),
    imp: d => {
      let-unbox t = (Tuple(2), d);
      switch (t) {
      | [_, y] => Some(y)
      | _ => None
      };
    },
    custom_statics: None,
  },
];
