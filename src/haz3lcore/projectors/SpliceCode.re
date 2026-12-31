open Language;

/* Code as text, parsed as an expression. */
let parse = (text: string): option(Exp.t) =>
  switch (FastParse.of_text(~root=Exp, String.strip(text))) {
  | None => None
  | Some(seg) =>
    switch (MakeTerm.for_projection(seg)) {
    | Some(Exp(e)) => Some(e)
    | Some(_)
    | None => None
    }
  };
