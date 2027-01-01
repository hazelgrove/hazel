open Util;
open OptUtil.Syntax;
open BuiltinsUtil;
module Fresh = IdTagged.FreshGrammar;

open Fresh.Typ;
open Fresh;

let numeric_constants =
  Fresh.Exp.[
    {
      name: "infinity",
      typ: Atom(Float),
      imp: float(Float.infinity),
    },
    {
      name: "neg_infinity",
      typ: Atom(Float),
      imp: float(Float.neg_infinity),
    },
    {
      name: "nan",
      typ: Atom(Float),
      imp: float(Float.nan),
    },
    {
      name: "epsilon_float",
      typ: Atom(Float),
      imp: float(Float.epsilon_float),
    },
    {
      name: "pi",
      typ: Atom(Float),
      imp: float(Float.pi),
    },
    {
      name: "max_sint",
      typ: Atom(SInt),
      imp: sint(Int.max_value),
    },
    {
      name: "min_sint",
      typ: Atom(SInt),
      imp: sint(Int.min_value),
    },
  ];

let misc_fns: list(BuiltinsUtil.fn) = [
  {
    /* Println for probes study */

    name: "print",
    arg: Unknown(Internal),
    ret: Prod([]),
    imp: _ => Some(Fresh.Exp.tuple([])),
    custom_statics: None,
  },
];

let numeric_fns: list(BuiltinsUtil.fn) = [
  {
    name: "is_finite",
    arg: Atom(Float),
    ret: Atom(Bool),
    imp: d => {
      let-unbox f = (Atom(Float), d);
      Some(Exp.bool(Float.is_finite(f)));
    },
    custom_statics: None,
  },
  {
    name: "is_infinite",
    arg: Atom(Float),
    ret: Atom(Bool),
    imp: d => {
      let-unbox f = (Atom(Float), d);
      Some(Exp.bool(Float.is_inf(f)));
    },
    custom_statics: None,
  },
  {
    name: "is_nan",
    arg: Atom(Float),
    ret: Atom(Bool),
    imp: d => {
      let-unbox f = (Atom(Float), d);
      Some(Exp.bool(Float.is_nan(f)));
    },
    custom_statics: None,
  },
  {
    name: "abs_int",
    arg: Atom(Int),
    ret: Atom(Int),
    imp: d => {
      let-unbox n = (Atom(Int), d);
      Some(Exp.big_int(Bigint.abs(n)));
    },
    custom_statics: None,
  },
  {
    name: "abs_float",
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Float.abs),
    custom_statics: None,
  },
  {
    name: "ceil",
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Float.round_up),
    custom_statics: None,
  },
  {
    name: "floor",
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Float.round_down),
    custom_statics: None,
  },
  {
    name: "exp",
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Float.exp),
    custom_statics: None,
  },
  {
    name: "log",
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Float.log),
    custom_statics: None,
  },
  {
    name: "log10",
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Float.log10),
    custom_statics: None,
  },
  {
    name: "sqrt",
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Float.sqrt),
    custom_statics: None,
  },
  {
    name: "sin",
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Float.sin),
    custom_statics: None,
  },
  {
    name: "cos",
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Float.cos),
    custom_statics: None,
  },
  {
    name: "tan",
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Float.tan),
    custom_statics: None,
  },
  {
    name: "asin",
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Float.asin),
    custom_statics: None,
  },
  {
    name: "acos",
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Float.acos),
    custom_statics: None,
  },
  {
    name: "atan",
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(Float.atan),
    custom_statics: None,
  },
  {
    name: "monus",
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
    name: "int_mod",
    arg: Prod([Unlabeled(int()), Unlabeled(int())]),
    ret: Atom(Int),
    imp:
      binary((d1, d2) => {
        open Exp;
        let-unbox m = (Atom(Int), d1);
        let-unbox n = (Atom(Int), d2);
        if (Bigint.equal(n, Bigint.zero)) {
          undefined_call("int_mod", tuple([d1, d2]), DivideByZero);
        } else {
          /* Euclidean residue is independent of the divisor's sign.
             Bigint.% requires a positive divisor. */
          Some(
            big_int(Bigint.(%)(m, Bigint.abs(n))),
          );
        };
      }),
    custom_statics: None,
  },
  {
    name: "sint_mod",
    arg: Prod([Unlabeled(sint()), Unlabeled(sint())]),
    ret: Atom(SInt),
    imp:
      binary((d1, d2) => {
        open Exp;
        let-unbox m = (Atom(SInt), d1);
        let-unbox n = (Atom(SInt), d2);
        if (n == 0) {
          undefined_call("sint_mod", tuple([d1, d2]), DivideByZero);
        } else {
          Some(sint(m mod n));
        };
      }),
    custom_statics: None,
  },
  {
    name: "nat_mod",
    arg: Prod([Unlabeled(nat()), Unlabeled(nat())]),
    ret: Atom(Nat),
    imp:
      binary((d1, d2) => {
        open Exp;
        let-unbox m = (Atom(Nat), d1);
        let-unbox n = (Atom(Nat), d2);
        if (Bigint.equal(n, Bigint.zero)) {
          undefined_call("nat_mod", tuple([d1, d2]), DivideByZero);
        } else {
          Some(nat(Bigint.(%)(m, n)));
        };
      }),
    custom_statics: None,
  },
  {
    name: "float_mod",
    arg: Prod([Unlabeled(float()), Unlabeled(float())]),
    ret: Atom(Float),
    imp:
      binary((d1, d2) => {
        open Exp;
        let-unbox m = (Atom(Float), d1);
        let-unbox n = (Atom(Float), d2);
        if (Float.equal(n, 0.0)) {
          undefined_call("float_mod", tuple([d1, d2]), DivideByZero);
        } else {
          Some(float(Float.mod_float(m, n)));
        };
      }),
    custom_statics: None,
  },
  {
    /* round, float_min, float_max, and float_clamp use Hazel's own
       semantics from HazelFloat (see #2727) rather than any library's:
       round rounds ties away from zero and keeps nan, the infinities and
       signed zeros; min/max are IEEE 754-2019 minimum/maximum (nan
       propagates, and -0. < 0. whatever the argument order). */
    name: "round",
    arg: Atom(Float),
    ret: Atom(Float),
    imp: float_op(HazelFloat.round),
    custom_statics: None,
  },
  {
    name: "float_min",
    arg: Prod([Unlabeled(float()), Unlabeled(float())]),
    ret: Atom(Float),
    imp:
      binary((d1, d2) => {
        let-unbox m = (Atom(Float), d1);
        let-unbox n = (Atom(Float), d2);
        Some(Exp.float(HazelFloat.min(m, n)));
      }),
    custom_statics: None,
  },
  {
    name: "float_max",
    arg: Prod([Unlabeled(float()), Unlabeled(float())]),
    ret: Atom(Float),
    imp:
      binary((d1, d2) => {
        let-unbox m = (Atom(Float), d1);
        let-unbox n = (Atom(Float), d2);
        Some(Exp.float(HazelFloat.max(m, n)));
      }),
    custom_statics: None,
  },
  {
    /* clamp(x, lo, hi). Bounds are ordered defensively so a caller passing
       them the wrong way round still gets a value inside the interval. */
    name: "float_clamp",
    arg:
      Prod([Unlabeled(float()), Unlabeled(float()), Unlabeled(float())]),
    ret: Atom(Float),
    imp:
      ternary((d1, d2, d3) => {
        let-unbox x = (Atom(Float), d1);
        let-unbox a = (Atom(Float), d2);
        let-unbox b = (Atom(Float), d3);
        Some(Exp.float(HazelFloat.clamp(x, ~lo=a, ~hi=b)));
      }),
    custom_statics: None,
  },
];

let string_fns: list(BuiltinsUtil.fn) = [
  {
    name: "string_length",
    arg: Atom(String),
    ret: Atom(Int),
    imp: d => {
      let-unbox s = (Atom(String), d);
      Some(Exp.int(HazelString.length(s)));
    },
    custom_statics: None,
  },
  {
    name: "string_trim",
    arg: Atom(String),
    ret: Atom(String),
    imp: d => {
      let-unbox s = (Atom(String), d);
      Some(Exp.string(HazelString.trim(s)));
    },
    custom_statics: None,
  },
  {
    name: "string_escaped",
    arg: Atom(String),
    ret: Atom(String),
    imp: d => {
      let-unbox s = (Atom(String), d);
      Some(Exp.string(HazelString.escaped(s)));
    },
    custom_statics: None,
  },
  {
    name: "string_unescaped",
    arg: Atom(String),
    ret: Atom(String),
    imp: d => {
      let-unbox s = (Atom(String), d);
      try(Some(Exp.string(Scanf.unescaped(s)))) {
      | Scanf.Scan_failure(_)
      | End_of_file => undefined_call("string_unescaped", d, InvalidEscape)
      };
    },
    custom_statics: None,
  },
  {
    name: "string_uppercase",
    arg: Atom(String),
    ret: Atom(String),
    imp: d => {
      let-unbox s = (Atom(String), d);
      Some(Exp.string(HazelString.uppercase(s)));
    },
    custom_statics: None,
  },
  {
    name: "string_lowercase",
    arg: Atom(String),
    ret: Atom(String),
    imp: d => {
      let-unbox s = (Atom(String), d);
      Some(Exp.string(HazelString.lowercase(s)));
    },
    custom_statics: None,
  },
  {
    name: "string_capitalize",
    arg: Atom(String),
    ret: Atom(String),
    imp: d => {
      let-unbox s = (Atom(String), d);
      Some(Exp.string(HazelString.capitalize(s)));
    },
    custom_statics: None,
  },
  {
    name: "string_uncapitalize",
    arg: Atom(String),
    ret: Atom(String),
    imp: d => {
      let-unbox s = (Atom(String), d);
      Some(Exp.string(HazelString.uncapitalize(s)));
    },
    custom_statics: None,
  },
  {
    name: "string_join",
    arg: Prod([Unlabeled(string()), Unlabeled(list(string()))]),
    ret: Atom(String),
    imp:
      binary((d1, d2) => {
        let string_of: DHExp.t => option(string) = d => {
          let-unbox s = (Atom(String), d);
          Some(s);
        };
        let-unbox s1 = (Atom(String), d1);
        let-unbox (xs, _) = (ListLit, d2);
        let* xs' = List.map(~f=string_of, xs) |> Option.all;
        Some(Exp.string(String.concat(~sep=s1, xs')));
      }),
    custom_statics: None,
  },
  {
    name: "string_sub",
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
          undefined_call("string_sub", tuple([d1, d2, d3]), IndexOutOfBounds)
        };
      }),
    custom_statics: None,
  },
  {
    name: "string_split",
    arg: Prod([Unlabeled(string()), Unlabeled(string())]),
    ret: List(string()),
    imp:
      /* d1 is the (literal) separator, d2 the string being split. */
      binary((d1, d2) => {
        open Exp;
        let-unbox sep = (Atom(String), d1);
        let-unbox s = (Atom(String), d2);
        let parts = HazelString.split(sep, s) |> List.map(~f=s => string(s));
        Some(list_lit(~ty=Typ.string(), parts));
      }),
    custom_statics: None,
  },
  {
    name: "string_match",
    arg: Prod([Unlabeled(string()), Unlabeled(string())]),
    ret: Atom(Bool),
    imp:
      binary((d1, d2) => {
        let-unbox regexp = (Atom(String), d1);
        let-unbox str = (Atom(String), d2);
        switch (HazelString.matches(regexp, str)) {
        | Some(found) => Some(Exp.bool(found))
        | None =>
          undefined_call("string_match", Exp.tuple([d1, d2]), InvalidPattern)
        };
      }),
    custom_statics: None,
  },
  {
    name: "string_replace",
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
        switch (HazelString.replace(regexp, str, repl)) {
        | Some(result) => Some(Exp.string(result))
        | None =>
          undefined_call(
            "string_replace",
            Exp.tuple([d1, d2, d3]),
            InvalidPattern,
          )
        };
      }),
    custom_statics: None,
  },
  {
    name: "string_search",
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
        let found =
          switch (Bigint.to_int(idx)) {
          | None when Bigint.(idx < zero) =>
            HazelString.search(regexp, str, 0)
          | None =>
            let+ _ = HazelString.matches(regexp, "");
            (-1);
          | Some(idx) => HazelString.search(regexp, str, idx)
          };
        switch (found) {
        | Some(found) => Some(Exp.int(found))
        | None =>
          undefined_call(
            "string_search",
            Exp.tuple([d1, d2, d3]),
            InvalidPattern,
          )
        };
      }),
    custom_statics: None,
  },
];

/* Their parameter (?, ?) takes entries with any labels. */
let pair_fns: list(BuiltinsUtil.fn) = [
  {
    name: "fst",
    arg:
      Prod([Unlabeled(unknown(Internal)), Unlabeled(unknown(Internal))]),
    ret: Unknown(Internal),
    imp: d => {
      let-unbox t = (TupleEntriesN(2), d);
      switch (t) {
      | [x, _] => Some(TupleEntry.value(x))
      | []
      | [_]
      | [_, _, _, ..._] => None
      };
    },
    custom_statics: None,
  },
  {
    name: "snd",
    arg:
      Prod([Unlabeled(unknown(Internal)), Unlabeled(unknown(Internal))]),
    ret: Unknown(Internal),
    imp: d => {
      let-unbox t = (TupleEntriesN(2), d);
      switch (t) {
      | [_, y] => Some(TupleEntry.value(y))
      | []
      | [_]
      | [_, _, _, ..._] => None
      };
    },
    custom_statics: None,
  },
];
