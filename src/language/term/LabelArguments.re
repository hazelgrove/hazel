open Grammar;
/* These words introduce label positions only as the head of a call.
   Keep the ordinary call's argument and comma annotations. A label literal
   is the internal argument the builtin unboxes, never a variable reference. */
let is_head =
  fun
  | "project_labels"
  | "omit_labels"
  | "group_by_label" => true
  | _ => false;
let rec takes_labels = (fn: exp_t('a)) =>
  switch (fn.term) {
  | Var(name)
  | BuiltinFun(name) => is_head(name)
  | Parens(f)
  | Projector(_, f) => takes_labels(f)
  | _ => false
  };

let argument_label = (arg: exp_t('a)): option(label_t('a)) => {
  let label = (term: label_term('a)): option(label_t('a)) =>
    Some({
      term,
      annotation: arg.annotation,
    });
  switch (arg.term) {
  | LabelLit(name) => label(Label(name))
  | EmptyHole => label(EmptyHole)
  | Invalid("_") => label(ExplicitNonlabel)
  | _ => None
  };
};

let label_arguments = (~record=_ => (), fn, arg: exp_t('a)): exp_t('a) =>
  switch (arg.term) {
  | Tuple([first, ...rest]) when takes_labels(fn) =>
    let read = (e: exp_t('a)) => {
      let arg: exp_t('a) =
        switch (e.term) {
        | Var(name)
        | Constructor(name, None) when Token.is_label_name(name) => {
            ...e,
            term: LabelLit(name),
          }
        | Deferral(_) => {
            ...e,
            term: Invalid("_"),
          }
        | _ => e
        };
      Option.iter(argument_label(arg), ~f=record);
      arg;
    };
    let rest =
      List.map(
        rest,
        ~f=
          fun
          | Unlabeled(e) => Unlabeled(read(e))
          | Labeled(eq, l, e) => Labeled(eq, l, read(e)),
      );
    {
      ...arg,
      term: Tuple([first, ...rest]),
    };
  | _ => arg
  };
