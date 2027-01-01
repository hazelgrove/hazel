open Util;
open OptUtil.Syntax;

/* The unknowns of a term, each with its exponent, which is positive, in
   increasing order. */
type monomial = list((int, int));

module Terms =
  Stdlib.Map.Make({
    type t = monomial;
    let compare = Poly.compare;
  });

/* The coefficient of each monomial, never zero. */
type t = Terms.t(Bigint.t);

let of_term = (monomial: monomial, coefficient: Bigint.t): t =>
  Bigint.equal(coefficient, Bigint.zero)
    ? Terms.empty : Terms.singleton(monomial, coefficient);

let const = of_term([]);
let unknown = (x: int): t => of_term([(x, 1)], Bigint.one);

let add: (t, t) => t =
  Terms.union((_, a, b) => {
    let sum = Bigint.(a + b);
    Bigint.equal(sum, Bigint.zero) ? None : Some(sum);
  });
let neg: t => t = Terms.map(Bigint.neg);
let sub = (p: t, q: t): t => add(p, neg(q));

/* Multiplying out can take exponential space, as in (a + b + c) ** 100000.
   The bound on the degree also keeps exponents from overflowing. */
let max_products = 20_000;
let max_degree = 1_000;
let max_coefficient = Bigint.pow(Bigint.of_int(2), Bigint.of_int(4_096));

let degree = (monomial: monomial): int =>
  List.sum((module Int), monomial, ~f=snd);

let is_small: t => bool =
  Terms.for_all((monomial, coefficient) =>
    degree(monomial) <= max_degree
    && Bigint.(abs(coefficient) <= max_coefficient)
  );

let rec mul_monomials = (m: monomial, n: monomial): monomial =>
  switch (m, n) {
  | ([], rest)
  | (rest, []) => rest
  | ([(x, i), ...m'], [(y, j), ...n']) =>
    if (x < y) {
      [(x, i), ...mul_monomials(m', n)];
    } else if (y < x) {
      [(y, j), ...mul_monomials(m, n')];
    } else {
      [(x, i + j), ...mul_monomials(m', n')];
    }
  };

let mul = (p: t, q: t): option(t) => {
  let size = Terms.cardinal(q);
  if (size > 0 && Terms.cardinal(p) > max_products / size) {
    None;
  } else {
    let product =
      Terms.fold(
        (m, a, acc) =>
          Terms.fold(
            (n, b, acc) =>
              add(acc, of_term(mul_monomials(m, n), Bigint.(a * b))),
            q,
            acc,
          ),
        p,
        Terms.empty,
      );
    is_small(product) ? Some(product) : None;
  };
};
let pow = (p: t, exponent: Bigint.t): option(t) => {
  let rec go = (n: int): option(t) =>
    if (n == 0) {
      Some(const(Bigint.one));
    } else {
      let* root = go(n / 2);
      let* square = mul(root, root);
      n mod 2 == 0 ? Some(square) : mul(square, p);
    };
  Bigint.(exponent < zero || exponent > of_int(max_degree))
    ? None : go(Bigint.to_int_exn(exponent));
};

let to_const = (p: t): option(Bigint.t) =>
  switch (Terms.bindings(p)) {
  | [] => Some(Bigint.zero)
  | [([], c)] => Some(c)
  | [([_, ..._], _)]
  | [_, _, ..._] => None
  };

let equal: (t, t) => bool = Terms.equal(Bigint.equal);
