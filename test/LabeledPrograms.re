/* Random programs about labels that mostly have no errors. In a program of
   MenhirParser.AST's generators a label is nearly always in a tuple whose use
   is an error, so little is learnt from it of what labels do in a program that
   runs. Here an expression is made for a type, from the variables in scope.
   Labels are written, or left out or in another order where a type gives them,
   and a type may know less than there is to know, so that casts run. Variables
   and labels share their names, and binders shadow one another. */

module AST = MenhirParser.AST;
open QCheck.Gen;

type ty =
  | Num
  | Truth
  | Record(fields)
  /* a function of these parameters */
  | Function(fields, ty)
and fields = list((option(string), ty));

/* The variables in scope, each once */
type scope = list((string, ty));

let names = ["x", "y", "a"];

let bind = (bound: scope, scope: scope): scope =>
  List.fold(bound, ~init=scope, ~f=(scope, (x, ty)) =>
    List.Assoc.add(scope, x, ty, ~equal=String.equal)
  );

let all_named = es => List.for_all(es, ~f=((l, _)) => Option.is_some(l));

let rec gen_fields = (~min=1, depth): t(fields) => {
  let* size = int_range(min, 3);
  let* labels = shuffle_list(names);
  let label = l =>
    /* A single entry without a label is no tuple. */
    size == 1
      ? return(Some(l))
      : oneof_weighted([(3, return(Some(l))), (1, return(None))]);
  flatten_list(
    List.map(List.take(labels, size), ~f=l =>
      pair(label(l), gen_ty(depth - 1))
    ),
  );
}
and gen_ty = depth =>
  oneof_weighted(
    [(3, return(Num)), (2, return(Truth))]
    @ (depth > 0 ? [(4, map(es => Record(es), gen_fields(depth)))] : []),
  );

/* The type as written. If `near`, parts of it may be unknown, or a label. */
let rec typ = (~near, ty: ty): t(AST.typ) => {
  let entry = ((label, ty)): t(AST.typ) => {
    let* t = typ(~near, ty);
    let labeled = (l: AST.typ): AST.typ => TupLabelType(l, t);
    switch (label) {
    | Some(l) =>
      let named = labeled(LabelType(l));
      oneof_weighted(
        [(12, return(named))]
        @ (
          near
            ? [
              (1, return(t)),
              (1, return(labeled(UnknownType(EmptyHole)))),
            ]
            : []
        ),
      );
    | None =>
      oneof_weighted([
        (4, return(t)),
        (1, return(labeled(ExplicitNonlabelType))),
      ])
    };
  };
  let known: t(AST.typ) =
    switch (ty) {
    | Num => return(AST.IntType)
    | Truth => return(AST.BoolType)
    | Record(es) =>
      let+ es = flatten_list(List.map(es, ~f=entry));
      (
        switch (es) {
        /* a label was left out, and what is left is no tuple */
        | [TupLabelType(_)]
        | []
        | [_, _, ..._] => TupleType(es)
        | [t] => t
        }: AST.typ
      );
    | Function(es, result) =>
      let* t1 = typ(~near, Record(es));
      let+ t2 = typ(~near, result);
      (ArrowType(t1, t2): AST.typ);
    };
  let unknown: AST.typ = UnknownType(EmptyHole);
  near ? oneof_weighted([(9, known), (1, return(unknown))]) : known;
};

/* The entries in the order they are written in: any, if a type or the names
   say where each goes */
let order = (~free, es) =>
  free && all_named(es)
    ? oneof_weighted([(2, return(es)), (1, shuffle_list(es))])
    : return(es);

/* A pattern that fits each value of the type, and what it binds. A name of
   `taken` is bound already. */
let rec pat = (~taken=[], ty: ty): t((AST.pat, scope)) => {
  let var = {
    let+ x = oneof_list(names);
    List.mem(taken, x, ~equal=String.equal)
      ? (AST.WildPat, []) : (AST.VarPat(x), [(x, ty)]);
  };
  let wild = return((AST.WildPat, []));
  switch (ty) {
  | Num
  | Truth
  | Function(_) => oneof_weighted([(6, var), (1, wild)])
  | Record(es) =>
    let rec entries = (taken, es): t((list(AST.pat), scope)) =>
      switch (es) {
      | [] => return(([], []))
      | [(label, ty), ...es] =>
        let* (p, bound) = pat(~taken, ty);
        let* written = bool;
        let p: AST.pat =
          switch (label) {
          | Some(l) => TupLabelPat(LabelPat(l), p)
          | None => written ? TupLabelPat(ExplicitNonlabelPat, p) : p
          };
        let+ (ps, more) = entries(List.map(bound, ~f=fst) @ taken, es);
        ([p, ...ps], bound @ more);
      };
    let tuple = {
      let* es = order(~free=true, es);
      let+ (ps, bound) = entries(taken, es);
      (TuplePat(ps): AST.pat, bound);
    };
    oneof_weighted([(1, var), (3, tuple)]);
  };
};

/* The tuple of the entries. `typed` says that a type gives their labels. */
let tuple = (~typed, es: list((option(string), AST.exp))): t(AST.exp) => {
  let entry = ((label, e: AST.exp)): t(AST.exp) =>
    switch (label) {
    | Some(l) =>
      let named: AST.exp = TupLabel(Label(l), e);
      oneof_weighted(
        [(5, return(named))] @ (typed ? [(1, return(e))] : []),
      );
    | None =>
      let named: AST.exp = TupLabel(ExplicitNonlabel, e);
      oneof_weighted([(5, return(e)), (1, return(named))]);
    };
  let* es = order(~free=typed, es);
  let+ es = flatten_list(List.map(es, ~f=entry));
  (TupleExp(es): AST.exp);
};

let var = (x): AST.exp => Var(x);
let dot = (e, l): AST.exp => Dot(e, Label(l));
let ap = (f, arg): AST.exp => ApExp(f, arg);

let ascribed_pat = (~near=false, p, ty): t(AST.pat) =>
  map((t): AST.pat => AscPat(p, t), typ(~near, ty));

/* An expression of the type, of about the size. `any` gives one of no type in
   particular, which now and then is put where the type is asked for. `typed`
   says that what is around it gives its type. */
let rec exp =
        (~any: int => t(AST.exp), ~typed=false, scope: scope, ty: ty, n: int)
        : t(AST.exp) => {
  let sub = (~typed=false, ~scope=scope, ty, n) =>
    exp(~any, ~typed, scope, ty, n);
  let half = (n - 1) / 2;
  let entries = (es: fields, n) =>
    flatten_list(
      List.map(es, ~f=((l, ty)) =>
        map(e => (l, e), sub(ty, n / List.length(es)))
      ),
    );
  let func = (es, result, n): t(AST.exp) => {
    let* (p, bound) = pat(Record(es));
    let* p = oneof([return(p), ascribed_pat(p, Record(es))]);
    let+ body = sub(~scope=bind(bound, scope), result, n);
    (Fun(p, body, None): AST.exp);
  };
  /* The call with all of its arguments, or with some of them left for a second
     call. */
  let call = (f, es) => {
    let* args = entries(es, half);
    let whole = map(ap(f), tuple(~typed=true, args));
    let in_part = {
      let* first = int_bound(List.length(args) - 1);
      let* deferred =
        flatten_list(
          List.mapi(args, ~f=(i, _) => i == first ? return(true) : bool),
        );
      let args = List.zip_exn(args, deferred);
      let* now =
        tuple(
          ~typed=true,
          List.map(args, ~f=(((l, e), later)) =>
            (l, later ? AST.Deferral : e)
          ),
        );
      let later =
        List.filter_map(args, ~f=((arg, later)) =>
          later ? Some(arg) : None
        );
      let+ later =
        switch (later) {
        | [(None, e)] => return(e)
        | _ => tuple(~typed=true, later)
        };
      ap(ap(f, now), later);
    };
    oneof([whole, in_part]);
  };
  let literal =
    switch (ty) {
    | Num =>
      map(
        i => AST.Atom(Language.Atom.Int(Util.Bigint.of_int(i))),
        int_bound(9),
      )
    | Truth => map(b => AST.Atom(Language.Atom.Bool(b)), bool)
    | Record(es) => entries(es, n - 1) >>= tuple(~typed)
    | Function(es, result) => func(es, result, half)
    };
  let of_scope =
    List.concat_map(
      scope,
      ~f=((x, ty')) => {
        let itself = Poly.equal(ty, ty') ? [(4, return(var(x)))] : [];
        switch (ty') {
        | Record(es) =>
          itself
          @ List.filter_map(es, ~f=((l, ty')) =>
              switch (l) {
              | Some(l) when Poly.equal(ty, ty') =>
                Some((3, return(dot(var(x), l))))
              | Some(_)
              | None => None
              }
            )
        | Function(es, result) when Poly.equal(ty, result) && n > 1 =>
          itself @ [(6, call(var(x), es))]
        | Num
        | Truth
        | Function(_) => itself
        };
      },
    );
  if (n <= 1) {
    oneof_weighted([(3, literal), ...of_scope]);
  } else {
    let record = depth => map(es => Record(es), gen_fields(depth));
    let of_type =
      switch (ty) {
      | Num => [
          (
            1,
            map2(
              (a, b): AST.exp => BinExp(a, IntOp(Plus), b),
              sub(Num, half),
              sub(Num, half),
            ),
          ),
        ]
      | Truth => [
          (
            3,
            {
              let* ty = record(1);
              let* a = sub(ty, half);
              let* (op: AST.op_bin_poly) =
                oneof_list([AST.Equals, NotEquals]);
              let+ b = sub(ty, half);
              (BinExp(a, PolyOp(op), b): AST.exp);
            },
          ),
        ]
      | Record([(Some(l), ty)]) => [
          (
            1,
            {
              /* `b` is not one of `names`. */
              let* (builtin, label) =
                oneof_list([("select_labels", l), ("omit_labels", "b")]);
              let+ e =
                sub(Record([(Some(l), ty), (Some("b"), Num)]), half);
              ap(var(builtin), TupleExp([e, Label(label)]));
            },
          ),
        ]
      | Record([_, ..._] as es) when all_named(es) => [
          (
            2,
            {
              let* cut = int_range(1, List.length(es) - 1);
              let (left, right) = List.split_n(es, cut);
              map2(
                (a, b): AST.exp => TupleExtension(a, b),
                sub(Record(left), half),
                sub(Record(right), half),
              );
            },
          ),
        ]
      | Record(_)
      | Function(_) => []
      };
    let field = {
      let* es = gen_fields(1);
      let* l = oneof_list(names);
      let es =
        List.filter(es, ~f=((l', _)) =>
          !Option.equal(String.equal, l', Some(l))
        );
      let* es = shuffle_list([(Some(l), ty), ...es]);
      let* e = sub(Record(es), half);
      /* Another entry with the label takes its place. */
      let* replaced =
        oneof_weighted([(4, return(false)), (1, return(true))]);
      if (replaced) {
        let+ e' = sub(Record([(Some(l), ty)]), half);
        dot(TupleExtension(e, e'), l);
      } else {
        return(dot(e, l));
      };
    };
    let bound_by_let = {
      let* ty' = record(2);
      let* (p, bound) = pat(ty');
      let* typed = bool;
      let* p = typed ? ascribed_pat(~near=true, p, ty') : return(p);
      let* def = sub(~typed, ty', half);
      let+ body = sub(~typed, ~scope=bind(bound, scope), ty, half);
      (Let(p, def, body): AST.exp);
    };
    let function_by_let = {
      let* es = gen_fields(1);
      let* result = oneof([return(ty), gen_ty(1)]);
      let* f = oneof_list(names);
      let ty' = Function(es, result);
      let* typed = bool;
      let p: AST.pat = VarPat(f);
      let* p = typed ? ascribed_pat(~near=true, p, ty') : return(p);
      /* The function is not in its own scope, so that no call goes on for
         ever; nor is what its name shadows there. */
      let without = List.Assoc.remove(scope, f, ~equal=String.equal);
      let* def = exp(~any, ~typed, without, ty', half);
      let+ body = sub(~scope=bind([(f, ty')], scope), ty, half);
      (Let(p, def, body): AST.exp);
    };
    let called_at_once = {
      let* es = gen_fields(1);
      let* f = func(es, ty, half);
      call(f, es);
    };
    let matched = {
      let* ty' = record(1);
      let* (p, bound) = pat(ty');
      let* p = oneof([return(p), ascribed_pat(~near=true, p, ty')]);
      let* e = sub(ty', half);
      let* e1 = sub(~scope=bind(bound, scope), ty, half);
      let+ e2 = sub(ty, half);
      (CaseExp(e, [(p, e1), (WildPat, e2)]): AST.exp);
    };
    let branches =
      map3(
        (c, e1, e2): AST.exp => If(c, e1, e2),
        sub(Truth, half),
        sub(ty, half),
        sub(ty, half),
      );
    let ascribed = {
      let* typed = bool;
      let* e = sub(~typed, ty, half);
      let* t = typ(~near=true, ty);
      let e: AST.exp = typed ? e : Asc(e, UnknownType(EmptyHole));
      return(Asc(e, t): AST.exp);
    };
    let fixed = {
      let* (p, _) = pat(ty);
      let* p = ascribed_pat(p, ty);
      let+ e = sub(ty, half);
      (FixF(p, e): AST.exp);
    };
    let member = {
      let* l = oneof_list(names);
      let+ e = sub(ty, half);
      dot(Module([ModItemLet(VarPat(l), e)]), l);
    };
    let aliased = {
      let* ty' = record(1);
      let* t = typ(~near=true, ty');
      let* x = oneof_list(names);
      let* def = sub(~typed=true, ty', half);
      let+ body = sub(~scope=bind([(x, ty')], scope), ty, half);
      let p: AST.pat = AscPat(VarPat(x), TypVar("T"));
      (TyAlias(VarTPat("T"), t, Let(p, def, body)): AST.exp);
    };
    oneof_weighted(
      [
        (2, literal),
        (1, any(n - 1)),
        (3, field),
        (3, bound_by_let),
        (4, function_by_let),
        (2, called_at_once),
        (2, matched),
        (1, branches),
        (2, ascribed),
        (1, fixed),
        (1, member),
        (1, aliased),
      ]
      @ of_type
      @ of_scope,
    );
  };
};

let program = (~any: int => t(AST.exp), size: int): t(AST.exp) => {
  let* ty = gen_ty(2);
  exp(~any, [], ty, size);
};

/* An expression, and a type near its own to put it at */
let exp_and_typ =
    (~any: int => t(AST.exp), size: int): t((AST.exp, AST.typ)) => {
  let* ty = map(es => Record(es), gen_fields(2));
  let* e = exp(~any, ~typed=true, [], ty, size);
  let+ t = typ(~near=true, ty);
  (e, t);
};
