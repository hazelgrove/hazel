/* Small readers and conversions of the syntax proofs are written in. */

// Erasing theorems

let strip_theorems = (exp: Exp.t): Exp.t => {
  Exp.map_term(
    ~f_exp=
      (cont, exp) => {
        switch (exp |> Exp.term_of) {
        | Theorem(_, _, _, e2) => cont(e2)
        | _ => cont(exp)
        }
      },
    exp,
  );
};
