open Language;

/* Only the declarations around the end of a cell scope over the next.
   Give the caller a way to put each one back around a different body. */
let rec fold_cell = (~modules, ~f, ~last, e1: Exp.t) => {
  let mk = (term, e1): Language.Exp.t => {
    term,
    annotation:
      Language.IdTagged.IdTag.mk(
        Language.IdTagged.ids(e1),
        Language.IdTagged.IdTag.empty_secondary,
      ),
  };
  let under = (body, put) =>
    f(e1, e => mk(put(e), e1), fold_cell(~modules, ~f, ~last, body));
  switch (e1.term) {
  | Seq(first, body) => under(body, e => Seq(first, e))
  | ModuleExp(_) when !modules => last(e1)
  | _ =>
    switch (DefForm.parts(e1)) {
    | Some({ body, with_body, _ }) => under(body, e => with_body(e).term)
    | None => last(e1)
    }
  };
};

let append_exp = (~modules=false, e1, e2) =>
  fold_cell(
    ~modules,
    ~f=(_, put, body) => put(body),
    ~last=e => Exp.fresh(Seq(e, e2)),
    e1,
  );
