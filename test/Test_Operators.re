open Alcotest;
open Language;

let tests = (
  "Operators",
  [
    test_case(
      "numeric_bin_op: numeric classes lift op_bin_num",
      `Quick,
      () => {
        check(
          bool,
          "Int(Plus)",
          true,
          Poly.equal(
            Operators.numeric_bin_op(Atom.Int, Plus),
            Some(Operators.Int(Plus)),
          ),
        );
        check(
          bool,
          "SInt(Times)",
          true,
          Poly.equal(
            Operators.numeric_bin_op(Atom.SInt, Times),
            Some(Operators.SInt(Times)),
          ),
        );
        check(
          bool,
          "Nat(Minus)",
          true,
          Poly.equal(
            Operators.numeric_bin_op(Atom.Nat, Minus),
            Some(Operators.Nat(Minus)),
          ),
        );
        check(
          bool,
          "Float(Plus) wraps via op_bin_float_of_num",
          true,
          Poly.equal(
            Operators.numeric_bin_op(Atom.Float, Plus),
            Some(Operators.Float(Plus)),
          ),
        );
      },
    ),
    test_case(
      "numeric_bin_op: non-numeric classes return None",
      `Quick,
      () => {
        check(
          bool,
          "Bool",
          true,
          Option.is_none(Operators.numeric_bin_op(Atom.Bool, Plus)),
        );
        check(
          bool,
          "String",
          true,
          Option.is_none(Operators.numeric_bin_op(Atom.String, Plus)),
        );
      },
    ),
    /* Bit operations are integer-only: no Float version, and `use Float`
       leaves them integer operations. */
    test_case(
      "bit operations have no Float version",
      `Quick,
      () => {
        check(
          bool,
          "numeric_bin_op(Float, BitAnd)",
          true,
          Option.is_none(Operators.numeric_bin_op(Atom.Float, BitAnd)),
        );
        check(
          bool,
          "use Float keeps Int(BitXor)",
          true,
          Poly.equal(
            Operators.replace_bin_op(Int(BitXor), Some(Float)),
            Operators.Int(BitXor),
          ),
        );
        check(
          bool,
          "use SInt makes SInt(ShiftLeft)",
          true,
          Poly.equal(
            Operators.replace_bin_op(Int(ShiftLeft), Some(SInt)),
            Operators.SInt(ShiftLeft),
          ),
        );
        check(
          bool,
          "use Float keeps Int(BitNot)",
          true,
          Poly.equal(
            Operators.replace_un_op(Int(BitNot), Some(Float)),
            Operators.Int(BitNot),
          ),
        );
      },
    ),
    test_case(
      "rotation is defined on SInt only",
      `Quick,
      () => {
        let defined = (op: Operators.op_bin) =>
          switch (Operators.semantics_of_bin_op(op)) {
          | Operators.Defined(_) => true
          | Operators.DefinedPoly(_)
          | Operators.Undefined(_) => false
          };
        check(bool, "SInt(RotateLeft)", true, defined(SInt(RotateLeft)));
        check(bool, "SInt(RotateRight)", true, defined(SInt(RotateRight)));
        check(bool, "Int(RotateLeft)", false, defined(Int(RotateLeft)));
        check(bool, "Nat(RotateRight)", false, defined(Nat(RotateRight)));
        check(bool, "Nat(BitAnd)", true, defined(Nat(BitAnd)));
        check(bool, "Float(Plus)", true, defined(Float(Plus)));
      },
    ),
    test_case(
      "Int shifts: exact, negative counts are errors",
      `Quick,
      () => {
        let big = Bigint.of_int;
        /* Bigint.equal, not Poly: Zarith values are custom blocks */
        let ok = (r, n) =>
          switch (r) {
          | Ok(v) => Bigint.equal(v, big(n))
          | Error(_) => false
          };
        check(
          bool,
          "3 << 4",
          true,
          ok(Operators.int_shift_left(big(3), big(4)), 48),
        );
        check(
          bool,
          "-48 >> 4 rounds down",
          true,
          ok(Operators.int_shift_right(big(-48), big(4)), -3),
        );
        check(
          bool,
          "-1 >> 2^70 is -1",
          true,
          ok(
            Operators.int_shift_right(
              big(-1),
              Bigint.pow(big(2), big(70)),
            ),
            -1,
          ),
        );
        check(
          bool,
          "1 << -1 is NegativeShift",
          true,
          Poly.equal(
            Operators.int_shift_left(big(1), big(-1)),
            Error(InvalidOperationError.NegativeShift),
          ),
        );
        check(
          bool,
          "1 >> -1 is NegativeShift",
          true,
          Poly.equal(
            Operators.int_shift_right(big(1), big(-1)),
            Error(InvalidOperationError.NegativeShift),
          ),
        );
      },
    ),
    /* SInt has 64 bits: counts modulo 64, and a 64-bit result the
       OCaml int holding the SInt cannot hold is IntegerTooBig. The
       expected values here fit an OCaml int under js_of_ocaml, where
       the tests run. */
    test_case(
      "SInt shifts and rotations: 64 bits, counts modulo 64",
      `Quick,
      () => {
        let is = (r, n) => Poly.equal(r, Ok(n));
        check(
          bool,
          "1 << 65",
          true,
          is(Operators.sint_shift_left(1, 65), 2),
        );
        check(
          bool,
          "1 << -63",
          true,
          is(Operators.sint_shift_left(1, -63), 2),
        );
        check(
          bool,
          "-16 >> 2",
          true,
          is(Operators.sint_shift_right(-16, 2), -4),
        );
        check(
          bool,
          "-1 >> 64 (count 0)",
          true,
          is(Operators.sint_shift_right(-1, 64), -1),
        );
        check(
          bool,
          "1 <<> 66",
          true,
          is(Operators.sint_rotate_left(1, 66), 4),
        );
        check(
          bool,
          "8 <>> 3",
          true,
          is(Operators.sint_rotate_right(8, 3), 1),
        );
        check(
          bool,
          "-1 <<> 17",
          true,
          is(Operators.sint_rotate_left(-1, 17), -1),
        );
        check(
          bool,
          "1 <<> 64",
          true,
          is(Operators.sint_rotate_left(1, 64), 1),
        );
        check(
          bool,
          "1 <>> 1 sets bit 63: too big for the OCaml int",
          true,
          Poly.equal(
            Operators.sint_rotate_right(1, 1),
            Error(InvalidOperationError.IntegerTooBig),
          ),
        );
        check(
          bool,
          "1 << 63 sets bit 63: too big for the OCaml int",
          true,
          Poly.equal(
            Operators.sint_shift_left(1, 63),
            Error(InvalidOperationError.IntegerTooBig),
          ),
        );
      },
    ),
  ],
);
