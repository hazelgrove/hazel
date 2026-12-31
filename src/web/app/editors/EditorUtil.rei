open Language;

/* Fold from the end of the cell out through the bodies that append_exp
   enters. The second argument to f replaces the body of that form. */
let fold_cell:
  (
    ~modules: bool,
    ~f: (Exp.t, Exp.t => Exp.t, 'a) => 'a,
    ~last: Exp.t => 'a,
    Exp.t
  ) =>
  'a;
let append_exp: (~modules: bool=?, Exp.t, Exp.t) => Exp.t;
