type t('a) = list(('a, 'a));

let singleton = (x, y) => [(x, y)];
let empty: t(_) = [];

type is_equiv =
  | Free
  | Equiv
  | NotEquiv;

// Note[Matt]: Thomas told me to do this
let rec are_alpha_equiv =
        (~equal: ('a, 'a) => bool, x: 'a, y: 'a, alphas: t('a)): is_equiv =>
  switch (alphas) {
  | [] => Free
  | [(a, b), ..._] when equal(a, x) => equal(b, y) ? Equiv : NotEquiv
  | [(_, b), ..._] when equal(b, y) => NotEquiv
  | [(_, _), ...rest] => are_alpha_equiv(~equal, x, y, rest)
  };

/* Concatenate; `are_alpha_equiv` is first-match, so the left list wins on
   conflict. Call sites walking patterns left-to-right pass the later
   binders on the left, so later binders shadow earlier ones. */
let combine: (t('a), t('a)) => t('a) = (@);

let same_name = (alphas, x, y) =>
  switch (are_alpha_equiv(~equal=String.equal, x, y, alphas)) {
  | Equiv => true
  | NotEquiv => false
  | Free => String.equal(x, y)
  };
