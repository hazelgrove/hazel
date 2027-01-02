/* What statics records as the type of an expression's elaboration
   (`elab_syn_ty`) is the type the elaboration has.

   STATEMENT. For each expression of a program, with a mark or without: the type
   that its elaboration has by what is in it, read where evaluation reads it,
   which knows no names, is the one recorded. If more was recorded, a value would
   go on under a type that it was never cast to.

   [type_of] below finds that type again. It takes nothing from statics but the
   elaborated term: the type a constructor carries, that of a cast, and those of
   variables from what they are bound to, as evaluation binds them. It expects
   nothing of a term, as statics does, so nothing can be read into it.

   NOT LOOKED AT in the default (Exact) mode: what a builtin gives that has
   statics of its own (labels of tuples), names and
   constructors that are free, terms that did not parse, livelits,
   universal quantification, a partial application that a labeled argument is still to
   come for. */

open Language;
open Test_Statics_TypeEquality;

/* The type of a term; None where this does not say. */
type found = option(Typ.t);

/* What there is to say of a node: its type, that its parts, of which it is to
   be one type, are of these, or what it casts. */
type said =
  | Missing
  | Type(Typ.t)
  | Types(list(Typ.t))
  /* The type of what is cast, and the one it is cast to. */
  | Cast(Typ.t, Typ.t);

let unknown: Typ.t = Unknown(Internal) |> Typ.temp;
let temp = Typ.temp;

let head = (ty: Typ.t): Typ.term => Typ.term_of(Typ.head(Ctx.empty, ty));

/* A definition that depends on a hidden sibling can be checked
   against this module's choice of representation. References to an
   enclosing signature, and those bound further in, stay put. */
let instance = lookup =>
  Typ.map_dependencies(~f=(~out, ~call, path, ty) =>
    out == 0
      ? call ? unknown : Option.value(lookup(path), ~default=unknown) : ty
  );

/* A seal publishes each abstract declaration as a type member with
   an erased definition. Check the other components against the resulting
   equations, including equations mentioning a hidden sibling. */
let published = ty =>
  Typ.map_term(
    ~f_typ=
      TypWalk.once((continue, t) =>
        switch (t.term) {
        | Sig(Closed(s)) =>
          let items =
            Sig.realize(ClosedSig.items(s), ~by=(_, _) => Some(unknown));
          continue(Typ.temp(Sig(Closed(ClosedSig.of_items(items)))));
        | _ => continue(t)
        }
      ),
    ty,
  );

/* A cast to a bare unknown does not write a label on a tuple. A
   closed or unknown label on a field of type ? may be present only in
   its type. Use the closed unlabeled entry of an elaborated tuple.
   Opening it instead would disagree with a closed parameter field
   such as _=b when unfolding a recursive application at b = ?. */
let as_written = (~of_type=Typ.is_unknown, t) => {
  let field = entry => {
    let ty = Typ.strip_wrappers(TupleEntry.value(entry));
    of_type(ty) && Option.is_none(TupleEntry.known_label_name(entry))
      ? TupleEntry.close_type_if(true, Grammar.Unlabeled(ty)) : entry;
  };
  let f_typ = (continue, t: Typ.t) =>
    switch (t.term) {
    | Prod(es) => continue(Typ.temp(Prod(List.map(es, ~f=field))))
    | _ => continue(t)
    };
  Typ.map_term(~f_typ, t);
};

/* Whether a definition has an entry `?=a` of its parameter `a`. At `?` that is an
   entry of type `?`, which [as_written] closes in what the definition unfolds to,
   but not in the definition. */
let has_open_parameter: Typ.t => bool =
  Typ.somewhere(t =>
    switch (t.term) {
    | TypAbs(tp, body) =>
      let is_open = entry =>
        Option.is_none(TupleEntry.known_label_name(entry))
        && (
          switch (Typ.term_of(Typ.strip_wrappers(TupleEntry.value(entry)))) {
          | Var(x) => List.mem(TPat.tyvars_of(tp), x, ~equal=TyVar.equal)
          /* Only at a parameter is another type put in its place. */
          | _ => false
          }
        );
      Typ.somewhere(
        t =>
          switch (t.term) {
          | Prod(es) => List.exists(es, ~f=is_open)
          /* No other form has entries. */
          | _ => false
          },
        body,
      );
    /* No other form has parameters. */
    | _ => false
    }
  );

/* Whether [a] says everything [b] says. Use the full precision test on
   each attempt. A bounded sample of a type can miss a disagreement. Entries
   closed by their labels alone, whatever their types, are the same ones before
   and after a definition is unfolded. */
let at_least = (a: Typ.t, b: Typ.t): bool => {
  let says_all = (a, b) => Typ.is_more_precise(Ctx.empty, a, b);
  let closed = as_written(~of_type=_ => true);
  says_all(a, b)
  || Typ.is_consistent(Ctx.empty, a, b)
  && (
    says_all(as_written(a), as_written(b))
    || (has_open_parameter(a) || has_open_parameter(b))
    && says_all(closed(a), closed(b))
  );
};
let agree = (a: Typ.t, b: Typ.t): bool => at_least(a, b) && at_least(b, a);

/* A ? can leave the pattern in a different order from the value's type. */
let in_pattern_order = (ps, tys) =>
  TupleEntry.arrange(
    ~place=TupleEntry.term_claim,
    ~entry=Typ.label_claim,
    ps,
    tys,
  );

/* Two variables can name the same owner. Identify it by the binder,
   independently of shadowing and of the type the two variables share. */
type bindings = list((Var.t, (TyVar.t, found)));

/* What the variables of a pattern are bound to, matched with a value of type
   [ty], as Ascriptions and PatternMatch do. */
let rec bound = (p: Pat.t, ty: found): bindings =>
  switch (p.term) {
  | Var(x) => [(x, (TyVar.at(x, Binder(Pat.rep_id(p))), ty))]
  | Asc(p, inner) => bound(p, Some(inner))
  | Parens(p)
  | Projector(_, p) => bound(p, ty)
  | Tuple(entries) =>
    let without_fields = t =>
      List.concat_map(entries, ~f=p => bound(TupleEntry.value(p), t));
    switch (Option.map(ty, ~f=t => (t, head(t)))) {
    | Some((ty, Prod(_))) =>
      /* A marked extra entry need not cost the others their types.
         Match the annotation even when it gives fewer fields. */
      open LabeledTupleStaticsHelpers;
      let expected_labels = expected_labels_of_ana(Ctx.empty, ty, entries);
      let (matched, fields, _) =
        match_entries(Ctx.empty, ~expected_labels, ty, entries);
      List.map2_exn(matched, fields, ~f=((_, p), t) =>
        bound(TupleEntry.value(p), Some(TupleEntry.value(t)))
      )
      |> List.concat;
    | Some((_, Unknown(_))) => without_fields(Some(unknown))
    /* No other type supplies fields. */
    | Some(_)
    | None => without_fields(None)
    };
  | ListLit(ps) => List.concat_map(ps, ~f=bound(_, element(ty)))
  | Cons(p1, p2) => bound(p1, element(ty)) @ bound(p2, ty)
  | Ap(fn, p) =>
    let payload =
      switch (Option.map(ty, ~f=head), Pat.ctr_name(fn)) {
      | (Some(Sum(entries)), Some(c)) =>
        Option.join(ConstructorMap.get_entry(c, entries))
      | (Some(Unknown(_)), _) => Some(unknown)
      /* Only a sum supplies the constructor payload. */
      | _ => None
      };
    bound(p, payload);
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | Qualified(_)
  | Constructor(_)
  | TypeParams(_)
  | LabelLit(_) => []
  }
and element = (ty: found): found =>
  switch (Option.map(ty, ~f=head)) {
  | Some(List(ty)) => Some(ty)
  | Some(Unknown(_)) => Some(unknown)
  /* Only a list supplies an element type. */
  | _ => None
  };

/* Environment.add_bindings extends left to right. Look up the last
   binding first, even when a duplicate name has a mark. */
let bound = (p, ty) => List.rev(bound(p, ty));

/* The type that the pattern of a function that takes a [ty] casts what it binds
   to. What binds nothing needs no cast. */
let rec cast_by = (p: Pat.t, ty: Typ.t): Typ.t =>
  switch (p.term) {
  | Asc(_, ty) => ty
  | _ when List.is_empty(Pat.bindings(p)) => ty
  | Parens(p)
  | Projector(_, p) => cast_by(p, ty)
  | Tuple(ps) =>
    let tys =
      switch (head(ty)) {
      | Prod(tys) when List.length(tys) == List.length(ps) =>
        List.map(in_pattern_order(ps, tys), ~f=TupleEntry.value)
      /* Only a tuple of as many entries says what each of these is. */
      | _ => List.map(ps, ~f=_ => unknown)
      };
    Prod(
      TupleEntry.with_values(
        ps,
        List.map2_exn(ps, tys, ~f=(p, ty) =>
          cast_by(TupleEntry.value(p), ty)
        ),
      ),
    )
    |> temp;
  | Ap(fn, p) =>
    switch (head(ty), Pat.ctr_name(fn)) {
    | (Sum(entries), Some(c)) =>
      switch (ConstructorMap.get_entry(c, entries)) {
      | Some(Some(payload)) when at_least(cast_by(p, payload), payload) => ty
      | Some(Some(_))
      | Some(None)
      | None => unknown
      }
    /* Only a sum says what a constructor holds. */
    | _ => unknown
    }
  /* No other pattern casts what it takes. */
  | _ => unknown
  };

/* The variables that every program has */
let builtins: Lazy.t(bindings) =
  lazy(
    List.filter_map(
      Builtins.ctx_init(Some(Operators.default_mode)).entries,
      ~f=
        fun
        /* What some give depends on more of the arguments than their type. */
        | Ctx.VarEntry({ name, custom_statics: Some(_), _ }) =>
          Some((TyVar.written(name), (name, None)))
        | VarEntry({ name, typ, custom_statics: None, _ }) => {
            let ty = Typ.normalize(Builtins.ctx_init(None), typ);
            Some((TyVar.written(name), (name, Some(ty))));
          }
        | ConstructorEntry(_)
        | TVarEntry(_)
        | TheoremEntry(_)
        | LivelitEntry(_) => None,
    )
  );

/* Closing a returned function substitutes Hazel library definitions too.
   Their bodies are not elaborated. Match the closed definition, since a
   program can bind a recursive function of the same name. */
let is_library_definition = (name, e) =>
  Option.exists(Environment.lookup(Builtins.env_init, name), ~f=def =>
    Equality.semantic.exp(e, Substitution.in_exp(Environment.empty, def))
  );

let binding = (env, x) => List.Assoc.find(env, x, ~equal=String.equal);
let lookup = (env, x) => Option.map(binding(env, x), ~f=snd);
let builtin_type = name => Option.join(lookup(Lazy.force(builtins), name));

/* A tuple builtin has a declared arrow too. Its result may say more
   at the call site, where LabelOperations gives the type of the
   selected fields. In Exact mode these calls have always been omitted. */
let custom_builtin = name =>
  Option.bind(Ctx.lookup_var(Builtins.ctx_init(None), name), ~f=entry =>
    Option.map(entry.custom_statics, ~f=kind =>
      (kind, Typ.normalize(Builtins.ctx_init(None), entry.typ))
    )
  );

let custom_output = (~arg, kind: Ctx.custom_statics, input, output) => {
  LabelOperations.(
    switch (kind, head(input)) {
    | (OmitAllLabels, Prod(es)) => type_(omit_all(es))
    | (ProjectLabels | SelectLabels | OmitLabels, Prod([row, ...labs])) =>
      let fields =
        switch (head(TupleEntry.value(row))) {
        | Prod(es) => es
        /* Only a product supplies known fields. */
        | _ => []
        };
      let labels =
        List.map(labs, ~f=e =>
          switch (head(TupleEntry.value(e))) {
          | Label(l) => Some(l)
          /* Only a singleton label type identifies the requested field. */
          | _ => None
          }
        );
      let field = l =>
        Option.bind(l, ~f=Typ.project_type(fields))
        |> Option.value(~default=unknown);
      switch (kind) {
      | ProjectLabels => type_(project(~field, labels))
      | SelectLabels => type_(select(~field, labels))
      | OmitLabels =>
        /* A label hole can remove any field. A malformed label is
           already stuck and cannot acquire a name. Both have type ?. */
        let undecided =
          switch (Exp.strip_wrappers(arg).term) {
          | Tuple([_, ...requests]) =>
            List.exists(requests, ~f=r =>
              switch (TupleEntry.value(r).term) {
              | EmptyHole => true
              | _ => false
              }
            )
          | _ => List.exists(labels, ~f=Option.is_none)
          };
        let names = List.filter_opt(labels);
        /* An open entry can still be a requested name unless another
           entry has that name already. */
        let may_drop =
          List.exists(fields, ~f=Typ.is_open_entry)
          && List.exists(names, ~f=n =>
               Option.is_none(TupleEntry.find(n, fields))
             );
        switch (head(TupleEntry.value(row))) {
        | Prod(_) when !undecided && !may_drop => type_(omit(names, fields))
        | _ => unknown
        };
      | OmitAllLabels
      | GroupByLabel
      | ToLvs => output
      };
    | (
        OmitAllLabels | ProjectLabels | SelectLabels | OmitLabels | GroupByLabel |
        ToLvs,
        _,
      ) => output
    }
  );
};

/* Evaluating a library fixpoint gives its body with the recursive name
   and other library names filled in. The function name narrows the search,
   but is not unique. A cast can have reached the parameter and result. */
let library_function = (e, tag) =>
  List.find_map(
    Builtins.hazel_fns, ~f=({ name, imp, _ }: BuiltinsUtil.hazel_fn) =>
    switch (imp.body.term) {
    | Fun(_, _, _, named)
        when
          Option.equal(String.equal, named, tag)
          && Equality.ignoring_ascriptions.exp(
               e,
               Substitution.in_exp(Builtins.env_init, imp.body),
             ) =>
      builtin_type(name)
    /* No other definition yields this function. */
    | _ => None
    }
  );

/* A name in a quotation must supply a term of the sort in which it
   occurs. Failed substitution leaves an abbreviation error in its place. */
let check_quotes = (~quoted, drv) => {
  let valid = ref(true);
  let visit = (wrap, continue, node) => {
    let part: Drv.Any.t = wrap(node);
    switch (part) {
    | Exp({ term: Quote(x), _ })
    | Pat({ term: Quote(x), _ })
    | Typ({ term: Quote(x), _ })
    | TPat({ term: Quote(x), _ }) =>
      if (!quoted(x, Drv.Any.sort(part))) {
        valid := false;
      }
    | Exp({ term: Hole(AbbrNotDrvTerm | AbbrNotFound), _ })
    | Pat({ term: Hole(AbbrNotDrvTerm | AbbrNotFound), _ })
    | Typ({ term: Hole(AbbrNotDrvTerm | AbbrNotFound), _ })
    | TPat({ term: Hole(AbbrNotDrvTerm | AbbrNotFound), _ }) =>
      valid := false
    /* Other forms are neither quoted names nor failed substitutions. */
    | _ => ()
    };
    continue(node);
  };
  ignore(
    Drv.Any.map_term(
      ~f_exp=visit(e => Exp(e)),
      ~f_pat=visit(p => Pat(p)),
      ~f_typ=visit(t => Typ(t)),
      ~f_tpat=visit(p => TPat(p)),
      drv,
    ),
  );
  valid^;
};

type stage =
  | Exact
  | Elaboration(Statics.Map.t)
  | Residual(bool); /* whether the program was complete */

type module_exports = {
  by_owner: Ctx.TyVarMap.t((Var.t, list(Var.t))),
  by_place: list((list(Var.t), TyVar.t)),
};

let owner = (exports, env, e) => {
  let rec projected = (e, path) =>
    switch (Exp.strip_wrappers(e).term) {
    | Var(x) =>
      Option.bind(Option.join(lookup(env, x)), ~f=ty =>
        Option.bind(ObjectTable.find(Lazy.force(exports), ty), ~f=ex =>
          List.Assoc.find(ex.by_place, path, ~equal=List.equal(String.equal))
        )
      )
    | Dot(inner, { term: Label(l), _ }) => projected(inner, [l, ...path])
    /* Only variables and projections from them can name an existing owner. */
    | _ => None
    };
  switch (Exp.strip_wrappers(e).term) {
  | Var(x) => Option.map(binding(env, x), ~f=fst)
  | Dot(inner, { term: Label(l), _ }) when Lazy.is_val(exports) =>
    projected(inner, [l])
  /* Only variables and projections from them can name an existing owner. */
  | _ => None
  };
};

/* A plain alias preserves the owner. A pattern with an ascription
   can seal the module and must get its own binding. */
let binding_of = (exports, env, p, e, ty) =>
  switch (Pat.strip_wrappers(p).term, owner(exports, env, e)) {
  | (Var(x), Some(name)) => [(x, (name, ty))]
  | _ => bound(p, ty)
  };

/* Among surviving exports of the same owner use the first
   place in path order, independent of declaration order. */
let export_owner = (siblings, name, (head, rest) as place) =>
  Ctx.TyVarMap.update(
    siblings,
    name,
    ~f=
      fun
      | Some((old_head, old_rest) as old)
          when
            Known.compare_places([old_head, ...old_rest], [head, ...rest])
            <= 0 => old
      | Some(_)
      | None => place,
  );

/* Only a signature that reaches the result can bind its siblings.
   In particular, selecting a value from it leaves the owner behind. */
let returned = (exports, outside, ty) => {
  let local = name =>
    !List.exists(outside, ~f=((_, (x, _))) => TyVar.equal(x, name));
  /* Rewriting an outer signature allocates fresh nodes for nested signatures
     inside it; carry their export tables forward for enclosing functions. */
  let rec preserve = (before: Typ.t, after: Typ.t) =>
    if (!phys_equal(before, after)) {
      Option.iter(
        ObjectTable.find(exports, before),
        ~f=ObjectTable.set(exports, after),
      );
      let ps1 = TypWalk.parts(before);
      let ps2 = TypWalk.parts(after);
      if (List.length(ps1) == List.length(ps2)) {
        List.iter2_exn(ps1, ps2, ~f=preserve);
      };
    };
  let close = (siblings, ty) => {
    let place_of = name =>
      local(name) ? Ctx.TyVarMap.find(siblings, name) : None;
    let reveal =
      TypWalk.once((go, t) =>
        switch (t.term) {
        | Unknown(Erased(path)) =>
          switch (Option.bind(Typ.long_path_root(path), ~f=place_of)) {
          | Some((_, rest)) =>
            List.is_empty(rest)
              ? path
              : TypWalk.map_roots(
                  root =>
                    switch (root.term) {
                    | Var(_) => Typ.project(~last=ModuleStep, root, rest)
                    /* Only the root variable starts the erased path. */
                    | _ => root
                    },
                  path,
                )
          | None => go(t)
          }
        /* Only an erased unknown holds a retained owner path. */
        | _ => go(t)
        }
      );
    let roots = {
      let acc = ref(Ctx.TyVarMap.empty);
      Ctx.TyVarMap.iteri(siblings, ~f=(~key, ~data as (head, _)) =>
        acc := Ctx.TyVarMap.set(acc^, ~key, ~data=Grammar.ValueRoot(head))
      );
      acc^;
    };
    let closed =
      Typ.bind_paths(~siblings=roots, Typ.map_term(~f_typ=reveal, ty));
    preserve(ty, closed);
    closed;
  };
  Typ.map_term(
    ~f_typ=
      TypWalk.once((go, t) =>
        switch (ObjectTable.find(exports, t)) {
        | Some(ex) =>
          let closed = close(ex.by_owner, go(t));
          /* A captured owner can leave at the enclosing function. */
          ObjectTable.set(exports, closed, ex);
          closed;
        | None => go(t)
        }
      ),
    ty,
  );
};

/* [at] is told of each node and its type. For progress and preservation
   read both the elaboration and residual terms. A failed elimination of a value
   of unknown type gives `?`, as does a free variable. When a cast to
   `?` disappears, a part may say more than its slot now. */
let rec type_of =
        (
          ~stage=Exact,
          ~exports=lazy(ObjectTable.create()),
          ~at: (Exp.t, said) => unit,
          env: bindings,
          e: Exp.t,
        )
        : found => {
  open Util.OptUtil.Syntax;
  let type_of = type_of(~stage, ~exports);
  let gradual = !Poly.equal(stage, Exact);
  let residual =
    switch (stage) {
    | Residual(_) => true
    | Exact
    | Elaboration(_) => false
    };
  let go = type_of(~at, env);
  let close_returned = ty =>
    Lazy.is_val(exports) ? returned(Lazy.force(exports), env, ty) : ty;
  /* At elaboration, every argument must supply the input type. A step
     can reveal two *incompatible* types on either side of an application
     checked at ?. For example, ((let z=1 in fun x:Bool -> x):?)(3).
     An ordinary call checks what it binds at the parameter (see Fun
     below), or demands its shape at a primitive. A constructor instead
     stores the argument as data. There its type must still hold.
     On a complete program the two sides must stay consistent too. */
  let check_arg = (fn, actual, expected) => {
    let fits =
      switch (stage, Exp.strip_wrappers(fn).term) {
      | (Exact | Elaboration(_), _)
      | (Residual(_), Constructor(_)) => at_least(actual, expected)
      /* A call which does not store data can make a demand at run time. */
      | (Residual(complete), _) =>
        !complete
        || Typ.is_consistent(Ctx.empty, actual, expected)
        || Typ.hides_members(Ctx.empty, expected)
        && Typ.is_consistent(Ctx.empty, actual, published(expected))
      };
    if (!fits) {
      at(e, Types([actual, expected]));
    };
  };
  let indet = gradual ? Some(unknown) : None;
  let custom = (fn: Exp.t) =>
    switch (fn.term) {
    | BuiltinFun(name) when gradual => custom_builtin(name)
    | Var(name) when gradual =>
      switch (lookup(env, name)) {
      | Some(None) => custom_builtin(name)
      /* A local binding can hide the builtin. */
      | _ => None
      }
    /* Only a builtin or its name has special statics. */
    | _ => None
    };
  /* The one type of all of these. */
  let one = (~branches=false, tys: list(found)): found =>
    switch (Option.all(tys)) {
    | None
    | Some([]) => None
    | Some([ty, ...tys] as all) =>
      let common =
        if (List.for_all(tys, ~f=t =>
              gradual ? at_least(t, ty) : agree(t, ty)
            )) {
          Some(ty);
        } else if (gradual && branches) {
          /* Keep a branch type that every branch still has. Substitution
             can also refine different parts of the original type in
             different branches, e.g. (Int, ?) and (?, Bool). Only a
             residual may need to combine such information. */
          switch (
            List.find(tys, ~f=t =>
              List.for_all(all, ~f=actual => at_least(actual, t))
            )
          ) {
          | None when residual => Typ.meet_all(~empty=ty, Ctx.empty, tys)
          | found => found
          };
        } else {
          None;
        };
      if (Option.is_none(common)) {
        at(e, Types(all));
      };
      common;
    };
  let ty: found =
    switch (e.term) {
    | Atom(c) => Some(Atom(Atom.cls_of_t(c)) |> temp)
    | DrvQuote(drv, sort) =>
      let quoted = (x, expected) =>
        switch (Option.join(lookup(env, x))) {
        | None => false
        | Some(actual) =>
          at(e, Cast(actual, DrvQuoteTy(expected) |> temp));
          true;
        };
      check_quotes(~quoted, drv) || gradual
        ? Some(DrvQuoteTy(sort) |> temp) : None;
    | EmptyHole
    | Undefined => Some(unknown)
    | Var(x) =>
      Option.first_some(
        Option.join(lookup(env, x)),
        Option.first_some(Option.map(custom(e), ~f=snd), indet),
      )
    | DynamicErrorHole(operation, _) => gradual ? go(operation) : None
    | Invalid(_)
    | MultiHole(_)
    | Constructor(_, None | Some(None))
    | Deferral(_) => indet
    | LabelLit(name) => gradual ? Some(Label(name) |> temp) : None
    | LivelitName(_)
    | Forall(_) when !gradual => None
    | LivelitName(name) =>
      switch (Ctx.lookup_livelit(Builtins.ctx_init(None), name)) {
      | None => indet
      | Some(lit) => Some(lit.expansion_t)
      }
    | Theorem(_, statement, body) =>
      ignore(go(statement));
      go(body);
    | Forall(p, body) =>
      ignore(type_of(~at, bound(p, Some(unknown)) @ env, body));
      Some(Atom(Bool) |> temp);
    | BuiltinFun(name) =>
      Option.first_some(builtin_type(name), Option.map(custom(e), ~f=snd))
    | Fun(p, body, None, tag) =>
      let* own = library_function(e, tag);
      /* A cast can specialize a library type such as map's. The evaluator
         pushes the two sides of the arrow onto the parameter and body. */
      switch (head(own)) {
      | Arrow(input, output) =>
        let input =
          switch (p.term) {
          | Asc(_, ty) => ty
          | _ => input
          };
        let output =
          switch (body.term) {
          | Asc(_, ty) => ty
          | _ => output
          };
        let ty = Arrow(input, output) |> temp;
        if (!Typ.fast_equal(own, ty)) {
          at(e, Cast(own, ty));
        };
        Some(ty);
      /* Only a function can be one of these definitions. */
      | _ => None
      };
    | FixF({ term: Var(name), _ }, _, _)
        when is_library_definition(name, e) =>
      builtin_type(name)
    | Constructor(_, Some(Some(ty))) => Some(ty)
    | Asc(operand, ty) =>
      Option.iter(go(operand), ~f=from => at(e, Cast(from, ty)));
      Some(ty);
    | Parens(e)
    | Projector(_, e) => go(e)
    | Tuple(entries) =>
      let+ tys =
        Option.all(
          List.map(entries, ~f=entry => go(TupleEntry.value(entry))),
        );
      let entries = TupleEntry.with_values(entries, tys);
      /* An elaborated tuple has its labels already. Even if its field
         has type ?, an unlabeled field has no label, as in T(?) for
         type T(a) = (a, T(a)). */
      Prod(List.map(entries, ~f=TupleEntry.close_type_if(true))) |> temp;
    /* It carries the type its elements were cast to. */
    | ListLit((es, ty)) =>
      let+ ty =
        one([
          Some(ty),
          ...List.map(es, ~f=e => Option.map(go(e), ~f=close_returned)),
        ]);
      List(ty) |> temp;
    | Cons(e1, e2, ty) =>
      let hd = Option.map(go(e1), ~f=close_returned);
      let tl = go(e2);
      let list = Option.map(hd, ~f=ty => List(ty) |> temp);
      one([Some(List(ty) |> temp), list, tl]);
    | ListConcat(e1, e2, ty) =>
      let ty1 = go(e1);
      let ty2 = go(e2);
      one([Some(List(ty) |> temp), ty1, ty2]);
    | If(e0, e1, e2) =>
      ignore(go(e0));
      let ty1 = go(e1);
      let ty2 = go(e2);
      one(~branches=true, [ty1, ty2]);
    /* No rule says a type, and statics records `?`. */
    | Match(scrut, []) =>
      ignore(go(scrut));
      Some(unknown);
    | Match(scrut, rules) =>
      let scrut = go(scrut);
      List.map(rules, ~f=((p, e)) =>
        type_of(~at, bound(p, scrut) @ env, e)
      )
      |> one(~branches=true);
    | Let(p, def, body) =>
      let ty = go(def);
      type_of(~at, binding_of(exports, env, p, def, ty) @ env, body);
    | FixF(p, def, _) =>
      /* `fix (p : T) -> def` is bound to itself, so it is of type T, or of `?`
         where its binder says none. Its names are what the pattern p makes of
         that, and its body is cast to it. */
      let (unpack, whole) =
        switch (p.term) {
        | Asc(p, ty) => (p, ty)
        /* Any other pattern has no type for the whole on it. */
        | _ => (p, unknown)
        };
      let written = Some(whole);
      let names = bound(unpack, written);
      let def =
        Option.map(type_of(~at, names @ env, def), ~f=close_returned);
      /* Where it gives no name to itself, only its body says what it is. */
      List.is_empty(names) ? def : one([written, def]);
    /* It says what its parameter is, and has to cast its argument to that if
       it takes something of it. */
    | Fun({ term: Asc(_, input), _ } as p, body, Some(_), _) when residual =>
      /* The outermost argument cast is the input now. The original
         annotation still describes the body under the inner casts. */
      let+ out = type_of(~at, bound(p, Some(input)) @ env, body);
      Arrow(input, out) |> temp;
    | Fun(p, _, Some(ty), _)
        when
          !List.is_empty(Pat.bindings(p)) && !at_least(cast_by(p, ty), ty) =>
      at(e, Types([cast_by(p, ty), ty]));
      None;
    | Fun(p, body, Some(ty), _) =>
      /* Compare the body in its own scope. Close only the signatures
         in this function's result, where each call gets its own owners. */
      let+ out = type_of(~at, bound(p, Some(ty)) @ env, body);
      Arrow(ty, close_returned(out)) |> temp;
    | TypFun(tp, body, _) =>
      /* One that implicit quantification put around a term is part of what
         statics records of that term (Statics.uexp_to_info_map), as is each of
         several. */
      let rec wrapped = (e: Exp.t): Exp.t =>
        switch (e.term) {
        | TypFun(tp, body, _)
            when ImplicitQuantification.is_implicit_tpat(tp) =>
          wrapped(body)
        /* the term itself, of whatever form */
        | _ => e
        };
      let at = (e, said) =>
        switch (said) {
        | Type(ty)
            when
              phys_equal(e, wrapped(body))
              && ImplicitQuantification.is_implicit_tpat(tp) =>
          at(e, Type(Poly(tp, close_returned(ty)) |> temp))
        | Missing
        | Type(_)
        | Types(_)
        | Cast(_) => at(e, said)
        };
      let+ ty = type_of(~at, env, body);
      Poly(tp, close_returned(ty)) |> temp;
    | TypAp(fn, arg) =>
      let* fn = go(fn);
      switch (head(fn)) {
      | Poly(tp, body) =>
        let (binders, args) = DHExp.type_args(tp, arg);
        Some(Typ.subst_many(args, binders, body));
      | Unknown(_) => Some(unknown)
      /* Only a polymorphic type can be instantiated. */
      | _ => indet
      };
    | Ap(_, fn, arg) =>
      let arg_ty = go(arg);
      let* fn_ty = go(fn);
      /* A model that could not expand leaves the application in the
         program. The name has its expansion type, not an arrow. Its
         model still has to supply the input declared by the widget. */
      let demand: Typ.term =
        switch (Exp.strip_wrappers(fn).term) {
        | LivelitName(name) =>
          switch (Ctx.lookup_livelit(Builtins.ctx_init(None), name)) {
          | Some(lit) => Arrow(lit.model_t, lit.expansion_t)
          | None => head(fn_ty)
          }
        | _ => head(fn_ty)
        };
      switch (demand) {
      /* What the parameter is taken to be. It can be more. */
      | Arrow(ty_in, out) =>
        Option.iter(arg_ty, ~f=ty => check_arg(fn, ty, ty_in));
        switch (custom(fn), arg_ty) {
        | (Some((kind, _)), Some(ty)) =>
          Some(custom_output(~arg, kind, ty, out))
        /* The ordinary arrow result needs no specialization. */
        | _ => Some(out)
        };
      | Unknown(_) => Some(unknown)
      /* Only an arrow takes an argument. */
      | _ => indet
      };
    /* A function of the arguments left out. Those given are held as they are. */
    | DeferredAp(fn, args) =>
      let given =
        List.map(
          args,
          ~f=entry => {
            let arg = TupleEntry.value(entry);
            Exp.is_deferral(arg) ? None : go(arg);
          },
        );
      let* fn_ty = go(fn);
      let arrow =
        switch (head(fn_ty)) {
        | Arrow(input, output) => Some((input, output))
        /* No other type supplies an input or output for the vacant slots. */
        | _ when gradual => Some((unknown, unknown))
        | _ => None
        };
      switch (arrow) {
      | None => Typ.is_unknown(fn_ty) ? Some(unknown) : None
      | Some((ty_in, out)) =>
        switch (MatchedTyp.args(Ctx.empty, ty_in, List.length(args))) {
        | Error(_) => indet
        | Ok(tys) =>
          List.iter2_exn(
            given, List.map(tys, ~f=TupleEntry.value), ~f=(ty, expected) =>
            Option.iter(ty, ~f=t => check_arg(fn, t, expected))
          );
          let is_left = arg => Exp.is_deferral(TupleEntry.value(arg));
          /* One with a label takes an argument with it or without. */
          let takes_two_ways =
            List.exists(args, ~f=arg =>
              is_left(arg)
              && Option.is_some(TupleEntry.known_label_name(arg))
            );
          let left =
            List.zip_exn(args, tys)
            |> List.filter(~f=((arg, _)) => is_left(arg))
            /* As they were written, not as the fields stand. */
            |> List.stable_sort(~compare=((a, _), (b, _)) => {
                 let number = arg =>
                   Exp.deferral_number(TupleEntry.value(arg));
                 Option.compare(Int.compare, number(a), number(b));
               })
            |> List.map(~f=snd);
          /* Nor is it known what one takes that has a hole for a label. */
          let waits = List.exists(args, ~f=TupleEntry.label_unknown);
          let ty_in =
            switch (left) {
            | _ when waits => unknown
            | [ty] when !takes_two_ways => TupleEntry.value(ty)
            | tys => Prod(tys) |> temp
            };
          takes_two_ways && !gradual
            ? None : Some(Arrow(ty_in, out) |> temp);
        }
      };
    | TupleExtension(left, right) =>
      /* Visit both operands even if one does not say its type. */
      let left = go(left);
      let right = go(right);
      let* left = left;
      let* right = right;
      switch (head(left), head(right)) {
      | (Prod(xs), Prod(ys)) =>
        Some(Option.value(Typ.product_extension(xs, ys), ~default=unknown))
      | (Unknown(_), Prod(_) | Unknown(_))
      | (Prod(_), Unknown(_)) => Some(unknown)
      /* Neither operand can supply entries of any other type. */
      | _ => indet
      };
    | Dot(e, l) =>
      let* ty = go(e);
      switch (head(ty), l.term) {
      | (Prod(tys), Label(l)) =>
        Option.first_some(Typ.project_type(tys, l), indet)
      | (Sig(s), Label(l)) =>
        /* Still unknown to evaluation. Keep the path for a result
           that may export this same owner under a sibling name. */
        let owner = gradual ? None : owner(exports, env, e);
        let erased = path =>
          Option.map(owner, ~f=name =>
            temp(Unknown(Erased(Typ.project(temp(Var(name)), path))))
          );
        let selected = Sig.find_value(Typ.sig_members(s), l);
        Option.first_some(Option.map(selected, ~f=instance(erased)), indet);
      /* That of each element */
      | (List(ty), label) =>
        switch (head(ty), label) {
        | (Prod(tys), Label(l)) =>
          Option.first_some(
            Option.map(Typ.project_type(tys, l), ~f=ty => List(ty) |> temp),
            indet,
          )
        | (Unknown(_), _) => Some(List(unknown) |> temp)
        /* Only a name selects an entry of a known tuple. */
        | _ => indet
        }
      | (Unknown(_), _) => Some(unknown)
      /* Only tuples, and lists of them, have entries, and only a name is the
         label of one. */
      | _ => indet
      };
    /* An item is read with the names of those before it; a member is the last
       item of its name. */
    | Module(items) =>
      /* An exported equation survives a step of the value that
         supplied it. Check the visible shape against the value before
         using the equation. Hidden paths impose no runtime demand. */
      let checked = (item, x, actual) =>
        switch (List.Assoc.find(Mod.exported(item), x, ~equal=String.equal)) {
        | Some(ty) when at_least(actual, instance(_ => None, ty)) => ty
        | _ => actual
        };
      let field = (item, x, actual) => Sig.Val(x, checked(item, x, actual));
      let siblings = ref(Ctx.TyVarMap.empty);
      let places = ref([]);
      let items = ModuleHelpers.exported_names(items);
      let init = (env, []);
      let (_, members) =
        List.fold(items, ~init, ~f=((env, members), (item, names)) =>
          switch (item.term) {
          | ModType(tp, ty) => (
              env,
              switch (TPat.tyvar_of_utpat(tp)) {
              | Some(name) => [
                  Some(
                    Sig.TypeManifest(
                      TyVar.written(name),
                      checked(item, TyVar.written(name), ty),
                    ),
                  ),
                  ...members,
                ]
              /* A hole in the name defines no named member yet. */
              | None => members
              },
            )
          | ModVal(x, value) =>
            /* A completed binding has already been substituted in later items. */
            let ty = type_of(~at, env, value);
            (env, [Option.map(ty, ~f=field(item, x)), ...members]);
          | ModRenamed(_, _, def)
          | ModLet(_, def)
          | ModuleMod(_, def) =>
            let ty = type_of(~at, env, def);
            let vars =
              Option.value_map(Mod.binder(item), ~default=[], ~f=p =>
                binding_of(exports, env, p, def, ty)
              );
            if (!gradual) {
              List.iter(names.values, ~f=((x, label)) =>
                switch (binding(vars, x)) {
                | Some((name, Some(t))) when Typ.is_module(Ctx.empty, t) =>
                  siblings := export_owner(siblings^, name, (label, []));
                  places := [([label], name), ...places^];
                  if (Lazy.is_val(exports)) {
                    Option.iter(
                      ObjectTable.find(Lazy.force(exports), t),
                      ~f=inner => {
                        Ctx.TyVarMap.iteri(
                          inner.by_owner,
                          ~f=(~key as own, ~data as (head, rest)) =>
                          siblings :=
                            export_owner(
                              siblings^,
                              own,
                              (label, [head, ...rest]),
                            )
                        );
                        List.iter(inner.by_place, ~f=((place, own)) =>
                          places := [([label, ...place], own), ...places^]
                        );
                      },
                    );
                  };
                | Some((_, Some(_) | None))
                | None => ()
                }
              );
            };
            (
              vars @ env,
              List.map(vars, ~f=((x, (_, ty))) =>
                Option.map(ty, ~f=field(item, Mod.label(item, x)))
              )
              @ members,
            );
          | ModExp(e) =>
            ignore(type_of(~at, env, e));
            (env, members);
          /* A hole can supply a member required by a cast but contributes
             no name to the module's own type. Keep all the known names. */
          | EmptyHole
          | Invalid(_)
          | MultiHole(_) => (env, members)
          }
        );
      let+ members = Option.all(members);
      let last =
        List.fold(members, ~init=[], ~f=(later, m) =>
          List.exists(later, ~f=Sig.same_kind(m)) ? later : [m, ...later]
        );
      let actual =
        Sig(
          Closed(ClosedSig.of_items(List.map(last, ~f=Sig.item_of_member))),
        )
        |> temp;
      if (!Ctx.TyVarMap.is_empty(siblings^)) {
        ObjectTable.set(
          Lazy.force(exports),
          actual,
          {
            by_owner: siblings^,
            by_place: places^,
          },
        );
      };
      /* The seal carries its public signature on the erased declaration.
         A residual branch is still at that signature. Check the fields
         independently before recovering it, including their visible parts. */
      switch (
        List.find_map(last, ~f=(m: Sig.member) =>
          switch (m) {
          | TypeManifest(
              _,
              {
                term: Unknown(Erased({ term: Sig(Closed(_)), _ } as view)),
                _,
              },
            ) =>
            Some(view)
          | _ => None
          }
        )
      ) {
      | Some(view) when at_least(published(actual), published(view)) => view
      | _ => actual
      };
    | Seq(e1, e2) =>
      ignore(go(e1));
      go(e2);
    | BinOp(op, e1, e2) =>
      ignore(go(e1));
      ignore(go(e2));
      switch (Operators.semantics_of_bin_op(op)) {
      | Defined(_, _, out, _) => Some(Atom(Atom.cls_of_kind(out)) |> temp)
      | DefinedPoly(_) => Some(Atom(Bool) |> temp)
      | Undefined(_) => indet
      };
    | UnOp(op, e) =>
      ignore(go(e));
      switch (Operators.semantics_of_un_op(op)) {
      | Defined(_, out, _) => Some(Atom(Atom.cls_of_kind(out)) |> temp)
      | Undefined(_) => indet
      };
    | Test(e)
    | HintedTest(e, _) =>
      ignore(go(e));
      Some(Prod([]) |> temp);
    | Closure(_, e)
    | Filter(_, e) => go(e)
    /* See NOT LOOKED AT, above. */
    | TyAlias(_)
    | Use(_)
    | ModuleExp(_) => None
    };
  /* A cast can give the whole a type even when its operand had none. */
  switch (ty) {
  | Some(t) => at(e, Type(t))
  | None => at(e, Missing)
  };
  ty;
};

let text = (e: Exp.t): string =>
  Haz3lcore.ExpToSegment.(
    exp_to_segment(
      ~ctx=in_scope_everywhere,
      ~settings={
        ...
          Settings.of_core(
            ~inline=true,
            ~fold_fn_bodies=`NoFold,
            CoreSettings.off,
          ),
        show_ascriptions: true,
      },
      e,
    )
  )
  |> EditingPrelude.print_seg;

/* A final result can name the hidden type of a local module or
   call. The evaluator has erased it already. When the owner is
   out of scope, require the same declaration at its binder first.
   A path relative to an exported sibling is still an equation. */
let at_evaluation = (info, ctx, ty) => {
  let ty = Typ.erase_hidden(ctx, ty);
  !Typ.has_projection(ty)
    ? ty
    : Typ.map_term(
        ~f_typ=
          TypWalk.once((go, t) =>
            switch (t.term) {
            | Path(Select(_, TypeStep, _))
            | TypParamAp(_)
                when
                  Test_Statics_Prelude.declared_hidden(
                    info,
                    fst(Typ.head_and_args(t)),
                  ) =>
              Typ.temp(Unknown(Erased(t)))
            | _ => go(t)
            }
          ),
        ty,
      );
};

/* The expressions of a program whose elaboration does not have the type that
   statics recorded, as text; without [exactly], or more. */
let differing =
    (~exactly=true, info_map: Statics.Map.t, elab: Exp.t): list(string) => {
  let said = Hashtbl.create((module Id));
  let differences = ref([]);
  /* Parts that should be of one type and are not are wrong whatever statics
     recorded, also in a node that it made, which it recorded nothing of. */
  let at = (e, says) =>
    switch (says) {
    /* The exact comparison is only for the forms listed above. */
    | Missing => ()
    /* A program with a mark can have a cast that only fails. */
    | Cast(_) => ()
    | Types(types) =>
      differences :=
        [
          Printf.sprintf(
            "%s\n  has parts of types %s",
            text(e),
            List.map(types, ~f=Typ.pretty_print)
            |> String.concat(~sep=" and "),
          ),
          ...differences^,
        ]
    | Type(ty) =>
      /* What is said first of an id is of the innermost node that has it. */
      ignore(
        Hashtbl.add(said, ~key=Exp.rep_id(e), ~data=(e, ty)): [
                                                                 | `Duplicate
                                                                 | `Ok
                                                               ],
      )
    };
  ignore(type_of(~at, Lazy.force(builtins), elab): found);
  Id.Map.iter(
    ~f=
      fun
      | Info.InfoExp({ elab_term, elab_syn_ty, ctx, _ }) =>
        switch (Hashtbl.find(said, Exp.rep_id(elab_term))) {
        | None => ()
        /* An ascription that is written takes the place of the one that was
           put under it, and then the node is not as recorded, nor needs to
           be. */
        | Some((e, ty)) =>
          /* Read the recorded type where evaluation does, after the
             surrounding names have gone. A sibling may still name the
             owner. Its equation is part of the exact comparison. */
          let recorded =
            Typ.normalize(ctx, elab_syn_ty) |> at_evaluation(info_map, ctx);
          if (!(exactly ? agree(ty, recorded) : at_least(ty, recorded))
              && Exp.fast_equal(e, elab_term)) {
            differences :=
              [
                Printf.sprintf(
                  "%s\n  is of type %s\n  and statics says %s",
                  text(e),
                  Typ.pretty_print(ty),
                  Typ.pretty_print(recorded),
                ),
                ...differences^,
              ];
          };
        }
      | InfoDrv(_)
      | InfoPat(_)
      | InfoLabel(_)
      | InfoTyp(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoHyp(_)
      | InfoMPat(_)
      | Secondary(_) => (),
    info_map,
  );
  List.sort(differences^, ~compare=(a, b) =>
    Int.compare(String.length(a), String.length(b))
  );
};

/* What a program ends in, with a mark or without: every argument that a
   constructor holds is of the type it takes, or under a cast that failed. A constructor holds it
   as it is, so this rests on who gives it. The first that is not, as text. */
let rec ill_held = (v: Exp.t): option(string) => {
  let rec is_of = (v: Exp.t, ty: Typ.t): bool =>
    switch (v.term, head(ty)) {
    | (_, Unknown(_))
    | (Asc(_), _) => true
    | (Parens(v), _) => is_of(v, ty)
    | (Atom(a), Atom(c)) => Atom.equal_cls(Atom.cls_of_t(a), c)
    | (ListLit((vs, _)), List(ty)) => List.for_all(vs, ~f=is_of(_, ty))
    | (Tuple(vs), Prod(tys)) =>
      List.length(vs) == List.length(tys)
      && List.for_all2_exn(vs, tys, ~f=(v, ty) =>
           TupleEntry.(
             may_line_up(term_claim(v), Typ.label_claim(ty))
             && is_of(value(v), value(ty))
           )
         )
    | (Constructor(_, Some(Some(own))), _)
    | (
        Ap(
          _,
          {
            term: Constructor(_, Some(Some({ term: Arrow(_, own), _ }))),
            _,
          },
          _,
        ),
        _,
      ) =>
      Typ.is_consistent(Ctx.empty, own, ty)
    | (Atom(_) | ListLit(_) | Tuple(_), _) => false
    /* A function, which looks at its argument itself, or no value. */
    | _ => true
    };
  let all = List.find_map(~f=ill_held);
  switch (v.term) {
  | Ap(_, { term: Constructor(_, Some(Some(ty))), _ }, arg) =>
    switch (head(ty)) {
    | Arrow(ty_in, _) when is_of(arg, ty_in) => ill_held(arg)
    | Arrow(_) => Some(text(v))
    /* It takes none, and is no value applied to one. */
    | _ => ill_held(arg)
    }
  | Asc(v, _)
  | Parens(v) => ill_held(v)
  | ListLit((vs, _)) => all(vs)
  | Tuple(entries) => all(List.map(entries, ~f=TupleEntry.value))
  | Cons(v1, v2, _)
  | BinOp(_, v1, v2)
  | Ap(_, v1, v2) => all([v1, v2])
  | _ => None
  };
};

/* Programs. An expression is written for a type, but has it only more or less:
   `?` for a part, a variable of another type, a constructor of another
   definition. So types meet here that nobody wrote, wherever two can. */

type var = {
  name: string,
  ty: typ,
};
type scope = {
  defs: list(def),
  vars: list(var),
  /* Type functions, each of a type that names its variables a and b. */
  polys: list((string, typ)),
};

let fresh = (scope: scope): string =>
  "x" ++ Int.to_string(List.length(scope.vars) + List.length(scope.polys));

/* [ty], or what is like it. */
let like = (ty: typ, rs): typ =>
  switch (below(4, rs), ty) {
  | (0, _) => with_holes(ty, rs)
  | (1, _) => with_one_hole(ty, rs)
  /* Repeat a written label so neither entry keeps it. */
  | (2, Tuple([(Name(l), a), (Name(_), b)])) =>
    Tuple([(Name(l), a), (Name(l), b)])
  /* Any type is like itself. */
  | _ => ty
  };
let payload_of = (scope, ty: typ, c): option(typ) =>
  switch (unroll(scope.defs, ty)) {
  | Sum(entries)
  | Open(entries) =>
    Option.join(List.Assoc.find(entries, c, ~equal=String.equal))
  | _ => None
  };

/* Sometimes obtain the same integer through a returned module. Draw
   the wrapping separately to keep the surrounding program unchanged,
   including the calls in the recursive function generator. */
let integer = rs => {
  let n = Int.to_string(below(10, rs));
  let rs = Stdlib.Random.State.copy(rs);
  if (below(10, rs) != 0) {
    n;
  } else {
    let owner = "module M = A";
    let value = "let v = A.x";
    let items = pick([owner ++ "; " ++ value, value ++ "; " ++ owner], rs);
    let (inner, call) = pick([("", ""), ("fun _ -> ", "(0)")], rs);
    Printf.sprintf(
      "(let f = fun (n : Int) -> module A : {type T; let x:T; let read:T -> Int} = {type T=Int; let x=n; let read(t)=t} in %s{%s} in let p=f(%s)%s in p.M.read(p.v))",
      inner,
      items,
      n,
      call,
    );
  };
};

/* The forms of an expression that are recursive functions */
let recursive_forms = [34, 35, 36, 37];

/* [form]: which one, of those below. */
let rec expression = (~form=?, scope: scope, ~fuel: int, ty: typ, rs): string => {
  let sub = (~scope=scope, ty) => expression(scope, ~fuel=fuel - 1, ty, rs);
  let sp = Printf.sprintf;
  let bind = (ty, body) => {
    let name = fresh(scope);
    body(
      name,
      {
        ...scope,
        vars: [
          {
            name,
            ty,
          },
          ...scope.vars,
        ],
      },
    );
  };
  let var = () =>
    switch (scope.vars) {
    | [] => "?"
    | vars =>
      let same = List.filter(vars, ~f=v => Poly.equal(v.ty, ty));
      pick(List.is_empty(same) || below(4, rs) == 0 ? vars : same, rs).name;
    };
  /* What only something of this type can be. */
  let of_form = () =>
    switch (unroll(scope.defs, ty)) {
    | Int => integer(rs)
    | Bool => pick(["true", "false"], rs)
    | List(ty) =>
      switch (below(4, rs)) {
      | 0 => "[]"
      | 1 => sp("[%s, %s]", sub(like(ty, rs)), sub(like(ty, rs)))
      | 2 => sp("(%s :: %s)", sub(like(ty, rs)), sub(like(List(ty), rs)))
      | _ =>
        sp(
          "(%s @ %s)",
          sub(like(List(ty), rs)),
          sub(like(List(ty), rs)),
        )
      }
    | Arrow(t1, t2) =>
      bind(t1, (x, scope) =>
        below(2, rs) == 0
          ? sp("(fun %s -> %s)", x, sub(~scope, t2))
          : sp(
              "(fun (%s : %s) -> %s)",
              x,
              print(like(t1, rs)),
              sub(~scope, t2),
            )
      )
    /* Mostly with the labels of the type. A tuple of one entry is one only with
       something written of its label. */
    | Tuple(entries) =>
      let label = label =>
        switch (label) {
        | Unwritten => ""
        | Label_hole => pick(["?=", "x="], rs)
        | Explicit_none
        | Name(_) => below(4, rs) == 0 ? "" : print_label(label)
        };
      "("
      ++ (
        List.map(entries, ~f=((l, ty)) => label(l) ++ sub(ty))
        |> String.concat(~sep=", ")
      )
      ++ ")";
    | Open([]) => "?"
    | Poly(Any, _) => "?"
    | Poly(Named(n), _) =>
      sp(
        "(typfun %s -> ?)",
        pick(n == 1 ? ["p", "?"] : ["p, q", "?, q", "?"], rs),
      )
    | Sum(entries)
    | Open(entries) =>
      let (c, payload) = pick(entries, rs);
      switch (payload) {
      | None => c
      | Some(ty) => sp("%s(%s)", c, sub(like(ty, rs)))
      };
    | Hole
    | Held => pick(["?", "1", "true", "N"], rs)
    /* Unrolled, a type has none of these forms. */
    | Param(_)
    | Use(_)
    | Written(_)
    | Get(_)
    | Bound(_)
    | Dropped(_) => "?"
    };
  if (fuel < (-2)) {
    "?";
    /* A value of a recursive type need not end. */
  } else if (fuel <= 0) {
    below(3, rs) == 0 ? var() : of_form();
  } else {
    let rest = () => sub(like(ty, rs));
    let any = () =>
      pick([ty, Int, Bool, ...List.map(scope.vars, ~f=v => v.ty)], rs);
    switch (Option.value_or_thunk(form, ~default=() => below(38, rs))) {
    /* A recursive function, or two that call each other. The first argument
       counts the calls down, so that each comes to an end. */
    | n when List.mem(recursive_forms, n, ~equal=Int.equal) =>
      let f = fresh(scope);
      let g = f ++ "g";
      let result = pick([ty, Int], rs);
      let (t1, t2) = (any(), any());
      let of_ = (t, result) =>
        Arrow(Tuple([(Unwritten, Int), (Unwritten, t)]), result);
      /* Gives its argument on, and takes a result of [calls] */
      let fn = (t, result, ~calls: (string, typ, typ)) => {
        let (callee, t', result') = calls;
        let x = f ++ "n";
        let scope = {
          ...scope,
          vars: [
            {
              name: x,
              ty: t,
            },
            ...scope.vars,
          ],
        };
        let r = f ++ "r";
        sp(
          "(fun (n, %s%s) -> if n < 1 then %s else let %s = %s(n - 1, %s) in %s)",
          x,
          below(2, rs) == 0 ? "" : " : " ++ print(like(t, rs)),
          sub(~scope, like(result, rs)),
          r,
          callee,
          sub(~scope, like(t', rs)),
          sub(
            ~scope={
              ...scope,
              vars: [
                {
                  name: r,
                  ty: result',
                },
                ...scope.vars,
              ],
            },
            like(result, rs),
          ),
        );
      };
      let typed = (f, ty) => sp("%s : %s", f, print(like(ty, rs)));
      /* Up to three types on one binder, each around the last, and any of them
         the one that says the least, or one that conflicts with the others */
      let typed_often = (binder, ty: unit => typ) =>
        Fn.apply_n_times(
          ~n=below(4, rs),
          binder => sp("(%s : %s)", binder, print(ty())),
          binder,
        );
      let maybe = ty =>
        switch (below(9, rs)) {
        | 0
        | 1
        | 2 => Hole
        | 3 => like(of_(any(), any()), rs)
        | _ => like(ty, rs)
        };
      let labels = below(2, rs) == 0;
      let single = below(2, rs) == 0;
      /* One label on both functions, an error that no type has. Beside them
         stands an entry without a label, which their order can be lost to. */
      let doubled = !single && labels && below(3, rs) == 0;
      /* It can have a label of its own, which the type lacks too. */
      let label_beside = pick(["", "x="], rs);
      let ty_beside = pick([Hole, Int], rs);
      let pair = (~beside=f ++ "z", a, b) =>
        doubled
          ? sp("(y=%s, y=%s, %s%s)", a, b, label_beside, beside)
          : labels ? sp("(x=%s, y=%s)", a, b) : sp("(%s, %s)", a, b);
      let pair_ty = (a, b) =>
        if (doubled) {
          Tuple([(Unwritten, a), (Unwritten, b), (Unwritten, ty_beside)]);
        } else if (labels) {
          Tuple([(Name("x"), a), (Name("y"), b)]);
        } else {
          Tuple([(Unwritten, a), (Unwritten, b)]);
        };
      /* Behind a ?, the written order survives even when the outer type
         (on the let or expected of the fix) has the opposite order. */
      let reversed = !single && labels && !doubled && below(2, rs) == 0;
      let outer = reversed ? " : " ++ print(pair_ty(Hole, Hole)) : "";
      let (tf, tg) = (of_(t1, result), of_(t2, ty));
      let any_pair_ty = () => pair_ty(maybe(tf), maybe(tg));
      let (binder, def, vars) =
        if (single) {
          let ty = tf;
          (
            below(4, rs) == 0
              ? typed(f, ty) : typed_often(f, () => maybe(ty)),
            fn(t1, result, ~calls=(f, t1, result)),
            [
              {
                name: f,
                ty,
              },
            ],
          );
        } else {
          (
            switch (below(6, rs)) {
            | _ when reversed =>
              sp("((y=%s, x=(%s : %s)) : ?)", g, f, print(tf))
            | 0 => sp("%s : %s", pair(f, g), print(any_pair_ty()))
            | 1 => pair(typed(f, tf), g)
            | 2 => sp("%s : ?", pair(f, g))
            | _ =>
              typed_often(
                pair(
                  typed_often(f, () => maybe(tf)),
                  typed_often(g, () => maybe(tg)),
                ),
                () =>
                if (below(3, rs) == 0) {
                  Hole;
                } else {
                  any_pair_ty();
                }
              )
            },
            pair(
              ~beside="0",
              fn(t1, result, ~calls=(g, t2, ty)),
              fn(t2, ty, ~calls=(f, t1, result)),
            ),
            [
              {
                name: f,
                ty: tf,
              },
              {
                name: g,
                ty: tg,
              },
            ],
          );
        };
      let scope' = {
        ...scope,
        vars: vars @ scope.vars,
      };
      let body =
        below(2, rs) == 0
          ? sub(~scope=scope', ty)
          : sp(
              "(let r = %s(2, %s) in %s)",
              f,
              sub(like(t1, rs)),
              sub(
                ~scope={
                  ...scope',
                  vars: [
                    {
                      name: "r",
                      ty: result,
                    },
                    ...scope'.vars,
                  ],
                },
                ty,
              ),
            );
      let names = List.length(vars) == 1 ? f : pair(f, g);
      /* A let whose definition does not fit its binder binds no name in it. */
      switch (doubled ? 0 : below(3, rs)) {
      /* The same by a `fix`, of which something may be expected */
      | 0 =>
        let expected =
          switch (vars) {
          | _ when reversed => outer
          | _ when below(2, rs) == 0 => ""
          | [v] => " : " ++ print(maybe(v.ty))
          | [_, _] => " : " ++ print(any_pair_ty())
          | _ => assert(false)
          };
        sp(
          "(let %s%s = fix (%s) -> %s in %s)",
          names,
          expected,
          binder,
          def,
          body,
        );
      | 1 when single =>
        /* The result type comes only from inside the fold, or only from
           the alias outside a partial annotation. */
        let ty = print(of_(t1, result));
        if (below(2, rs) == 0) {
          sp("(let ^^fold((%s : %s)) : ? = %s in %s)", f, ty, def, body);
        } else {
          sp(
            "(type F = %s in let ((%s : %s) : ?) : F = %s in %s)",
            ty,
            f,
            print(of_(t1, Hole)),
            def,
            body,
          );
        };
      | _ => sp("(let %s%s = %s in %s)", binder, outer, def, body)
      };
    /* A constructor by a name, or taken for a function of another type, or given
       its arguments one by one. */
    | 20
    | 21
    | 22 =>
      let takes =
        switch (unroll(scope.defs, ty)) {
        | Sum(entries)
        | Open(entries) =>
          List.filter_map(entries, ~f=((c, payload)) =>
            Option.map(payload, ~f=ty => (c, ty))
          )
        | _ => []
        };
      let k = fresh(scope);
      let by_name = (c, arg) =>
        switch (below(9, rs)) {
        | 7 => sp("(%s |> %s)", arg, c)
        | 8 => sp("(let %s : ? = %s in %s |> %s)", k, c, arg, k)
        | 0 => sp("(let %s : ? = %s in %s(%s))", k, c, k, arg)
        | 1 =>
          sp(
            "(let %s : ? -> %s = %s in %s(%s))",
            k,
            print(like(ty, rs)),
            c,
            k,
            arg,
          )
        | 2 =>
          sp(
            "(let %s : ? = %s in let g : %s -> ? = %s in g(%s))",
            k,
            c,
            print(any()),
            k,
            arg,
          )
        | 3 => sp("(fun %s -> %s(%s))(%s)", k, k, arg, c)
        | 4 =>
          sp("(case [%s, ?] | %s :: _ => %s(%s) | _ => ? end)", c, k, k, arg)
        | 5 => sp("(let (%s, _) = (%s : ?, 1) in %s(%s))", k, c, k, arg)
        | _ => sp("(%s : ?)(%s)", c, arg)
        };
      switch (takes) {
      | [] => by_name("N", sub(any()))
      | _ =>
        let (c, takes) = pick(takes, rs);
        switch (takes) {
        | Tuple([(_, t1), (_, t2)]) when below(2, rs) == 0 =>
          below(2, rs) == 0
            ? by_name(
                sp("%s(%s, _)", c, sub(like(t1, rs))),
                sub(like(t2, rs)),
              )
            : by_name(
                sp("%s(_, %s)", c, sub(like(t2, rs))),
                sub(like(t1, rs)),
              )
        | _ => by_name(c, sub(below(3, rs) == 0 ? any() : like(takes, rs)))
        };
      };
    /* A constructor at type arguments, of which there can be too many. */
    | 25
    | 26 =>
      let k = fresh(scope);
      let c =
        sp(
          "%s@<%s>",
          pick(["H", "G"], rs),
          pick(["Int", "?", "Int, Bool", "Bool, ?"], rs),
        );
      let arg =
        below(2, rs) == 0 ? sub(any()) : sp("(%s, %s)", rest(), rest());
      switch (below(4, rs)) {
      | 0 => sp("(let %s = %s in %s(%s))", k, c, k, arg)
      | 1 => sp("(let %s : ? = %s in %s(%s))", k, c, k, arg)
      | 2 => sp("(%s |> %s)", arg, c)
      | _ => sp("%s(%s)", c, arg)
      };
    /* A function whose pattern says more of its argument than its type, which H
       then holds. */
    | 27
    | 28
    | 29 =>
      let x = fresh(scope);
      let k = x ++ "f";
      let (pat, arg) =
        pick(
          [
            (sp("[0, %s]", x), "[0, %s]"),
            (sp("0 :: %s :: _", x), "[0, %s]"),
            (sp("[(0, _), (%s, _)]", x), "[(0, 1), (%s, 2)]"),
            (sp("H(%s)", x), "(type S = + H(Bool) + H(?) in H(%s))"),
            (sp("(_, H(%s))", x), "(1, (type S = + H(Bool) in H(%s)))"),
            (sp("(%s, 1)", x), "(%s, 1)"),
          ],
          rs,
        );
      let arg =
        String.substr_replace_all(
          arg,
          ~pattern="%s",
          ~with_=pick([sub(Int), sub(Bool), "true"], rs),
        );
      let ty = pick(["", " : ?", " : ? -> ?", " : ? -> Int"], rs);
      sp(
        "(let %s%s = fun %s -> H(%s) in %s((%s : ?)))",
        k,
        ty,
        pat,
        x,
        k,
        arg,
      );
    /* Patterns of a list whose first says what the others are: with labels that
       the values may lack, `_`, and a type that holds itself. */
    | 23
    | 24 =>
      let x = fresh(scope);
      let scope' = {
        ...scope,
        vars: [
          {
            name: x,
            ty: Int,
          },
          ...scope.vars,
        ],
      };
      let value = () => {
        let (l, m) = below(2, rs) == 0 ? ("x=", "y=") : ("", "");
        sp(
          "((%s%s, %s%s) : ?)",
          l,
          sub(Int),
          m,
          pick(["[]", "2", "[?]"], rs),
        );
      };
      let first =
        pick(["(x=1, y=_)", "(_ : R)", "(x=_, y=2)", "(1, _)", "_"], rs);
      let second =
        pick(
          [
            sp("(x=%s, y=_)", x),
            sp("(x=%s, y=2)", x),
            sp("(%s, _)", x),
            x,
          ],
          rs,
        );
      let (v1, v2) = (value(), value());
      let (list, pat) =
        switch (below(4, rs)) {
        | 0 => (sp("[%s, %s]", v1, v2), sp("[%s, %s]", first, second))
        | 1 => (sp("[%s, %s]", v1, v2), sp("%s :: %s :: _", first, second))
        | 2 => (
            sp("[[%s], [%s]]", v1, v2),
            sp("[[%s], [%s]]", first, second),
          )
        | _ => (
            sp("[%s, %s]", v1, v2),
            sp(
              "%s :: %s",
              first,
              below(2, rs) == 0 ? "_" : sp("[%s]", second),
            ),
          )
        };
      sp(
        "(case (%s : ?) | %s => %s | _ => %s end)",
        list,
        pat,
        String.is_substring(pat, ~substring=x)
          ? sub(~scope=scope', ty) : sub(ty),
        rest(),
      );
    | 0
    | 1 => var()
    /* An argument given now, and the other later: to a constructor that takes
       two, or to a function. */
    | 13
    | 14 =>
      let two =
        switch (unroll(scope.defs, ty)) {
        | Sum(entries) =>
          List.filter_map(entries, ~f=((c, payload)) =>
            switch (payload) {
            | Some(Tuple([(_, t1), (_, t2)])) => Some((c, t1, t2))
            | _ => None
            }
          )
        | _ => []
        };
      let (f, t1, t2) =
        switch (two) {
        | [] =>
          let (t1, t2) = (any(), any());
          let body =
            bind(t1, (x, scope) => (x, scope))
            |> (
              ((x, scope)) => {
                let y = fresh(scope);
                let scope = {
                  ...scope,
                  vars: [
                    {
                      name: y,
                      ty: t2,
                    },
                    ...scope.vars,
                  ],
                };
                below(2, rs) == 0
                  ? sp("(fun (%s, %s) -> %s)", x, y, sub(~scope, ty))
                  : sp(
                      "(fun (%s : %s, %s) -> %s)",
                      x,
                      print(like(t1, rs)),
                      y,
                      sub(~scope, ty),
                    );
              }
            );
          (body, t1, t2);
        | _ => pick(two, rs)
        };
      below(2, rs) == 0
        ? sp("%s(%s, _)(%s)", f, sub(like(t1, rs)), sub(like(t2, rs)))
        : sp("%s(_, %s)(%s)", f, sub(like(t2, rs)), sub(like(t1, rs)));
    /* Patterns that say more of a list than its type: an element beside gives
       the variable its type. */
    | 15
    | 16
    | 17 =>
      let elem = any();
      let known =
        switch (unroll(scope.defs, elem)) {
        | Int => "0"
        | Bool => "true"
        | List(_) => "[]"
        | Tuple([(l1, _), (l2, _)]) =>
          let (l1, l2) = (print_label(l1), print_label(l2));
          pick(
            [
              "(0, _)",
              "(_, true)",
              sp("(%s0, %s_)", l1, l2),
              sp("(%s_, %strue)", l1, l2),
            ],
            rs,
          );
        | Sum([(c, None), ..._]) => c
        | Sum([(c, Some(_)), ..._]) => c ++ "(_)"
        | _ => pick(["0", "true", "N"], rs)
        };
      bind(
        like(elem, rs),
        (x, scope') => {
          let pat =
            switch (below(5, rs)) {
            | 0 => sp("[%s, %s]", known, x)
            | 1 => sp("[%s, %s]", x, known)
            | 2 => sp("%s :: %s :: _", known, x)
            | 3 => sp("%s :: [%s]", known, x)
            | _ => sp("(%s, _) :: _", x)
            };
          sp(
            "(case %s | %s => %s | _ => %s end)",
            sub(List(below(3, rs) == 0 ? Hole : like(elem, rs))),
            pat,
            sub(~scope=scope', ty),
            rest(),
          );
        },
      );
    /* A tuple taken apart, and a payload that is one. */
    | 18 =>
      let (t1, t2) = (any(), any());
      bind(
        t1,
        (x, scope') => {
          let y = fresh(scope');
          let scope' = {
            ...scope',
            vars: [
              {
                name: y,
                ty: t2,
              },
              ...scope'.vars,
            ],
          };
          let of_ = sub(like(labeled([t1, t2], rs), rs));
          switch (below(4, rs)) {
          | 3 =>
            let (l1, l2) =
              pick([("x=", "y="), ("", "y="), ("y=", "")], rs);
            sp(
              "(let (%s%s, %s%s) = %s in %s)",
              l1,
              x,
              l2,
              y,
              of_,
              sub(~scope=scope', ty),
            );
          | 0 =>
            sp(
              "(let (%s, %s) = %s in %s)",
              x,
              y,
              of_,
              sub(~scope=scope', ty),
            )
          | 1 =>
            sp(
              "(let (%s : %s, %s) = %s in %s)",
              x,
              print(like(t1, rs)),
              y,
              of_,
              sub(~scope=scope', ty),
            )
          | _ =>
            sp(
              "(case (%s : ?) | C(%s, %s) => %s | _ => %s end)",
              sub(any()),
              x,
              y,
              sub(~scope=scope', ty),
              rest(),
            )
          };
        },
      );
    | 19 =>
      switch (below(5, rs)) {
      | 0 => sp("(%s + %s)", sub(Int), sub(Int))
      | 1 => sp("(%s == %s)", sub(ty), rest())
      | 2 => sp("(%s; %s)", sub(any()), sub(ty))
      | 3 => sp("(l=%s, m=%s).l", sub(ty), sub(any()))
      | _ => sp("(test %s end; %s)", sub(Bool), sub(ty))
      }
    | 2 => sp("(%s : %s)", sub(like(ty, rs)), print(like(ty, rs)))
    | 3 =>
      sp(
        "(if %s then %s else %s)",
        sub(Bool),
        sub(like(ty, rs)),
        sub(like(ty, rs)),
      )
    | 4 =>
      let elem = like(ty, rs);
      bind(ty, (x, scope') =>
        sp(
          "(case %s | %s :: _ => %s | _ => %s end)",
          sub(List(elem)),
          x,
          sub(~scope=scope', ty),
          sub(like(ty, rs)),
        )
      );
    | 5 =>
      let other = pick([ty, Int, ...List.map(scope.vars, ~f=v => v.ty)], rs);
      bind(like(other, rs), (x, scope) =>
        below(2, rs) == 0
          ? sp("(let %s = %s in %s)", x, sub(other), sub(~scope, ty))
          : sp(
              "(let %s : %s = %s in %s)",
              x,
              print(like(other, rs)),
              sub(other),
              sub(~scope, ty),
            )
      );
    | 6 =>
      let arg = pick([ty, Int, ...List.map(scope.vars, ~f=v => v.ty)], rs);
      sp("%s(%s)", sub(Arrow(arg, ty)), sub(like(arg, rs)));
    | 7 =>
      /* A payload, by a pattern. */
      let of_sum =
        List.filter_map(scope.vars, ~f=v =>
          payload_of(scope, v.ty, "C") |> Option.map(~f=ty => (v, ty))
        );
      switch (of_sum) {
      | [] => of_form()
      | _ =>
        let (v, payload) = pick(of_sum, rs);
        bind(payload, (x, scope') =>
          sp(
            "(case %s | C(%s) => %s | _ => %s end)",
            below(3, rs) == 0 ? "(" ++ v.name ++ " : ?)" : v.name,
            x,
            sub(~scope=scope', ty),
            sub(like(ty, rs)),
          )
        );
      };
    | 8 when !List.is_empty(scope.polys) =>
      /* `f@<a, b>` for a type function to this type, or near it. */
      let (f, _) = pick(scope.polys, rs);
      switch (below(4, rs)) {
      /* Too few types, or too many. */
      | 0 => sp("%s@<%s>", f, print(like(ty, rs)))
      | 1 => sp("%s@<%s, Int, Bool>", f, print(like(ty, rs)))
      | _ =>
        sp("%s@<%s, %s>", f, print(like(ty, rs)), print(like(ty, rs)))
      };
    | 9 =>
      let (t, ty') = poly(scope, ~fuel=fuel - 1, rs);
      let name = fresh(scope);
      sp(
        "(let %s = %s in %s)",
        name,
        t,
        sub(
          ~scope={
            ...scope,
            polys: [(name, ty'), ...scope.polys],
          },
          ty,
        ),
      );
    | _ => of_form()
    };
  };
}
/* Something of a type `poly a, b -> …`: a constructor of a definition with two
   parameters, or a function. */
and poly = (scope: scope, ~fuel: int, rs): (string, typ) => {
  let sp = Printf.sprintf;
  let of_two =
    List.filter_mapi(scope.defs, ~f=(i, d) =>
      switch (d.arity, d.body) {
      | (2, Sum(entries)) => Some((i, entries))
      | _ => None
      }
    );
  switch (of_two) {
  | [] => (
      "(typfun a, b -> fun (x : a, y : b) -> x)",
      Arrow(
        Tuple([(Unwritten, Param(0)), (Unwritten, Param(1))]),
        Param(0),
      ),
    )
  | _ =>
    let (i, entries) = pick(of_two, rs);
    let (c, payload) = pick(entries, rs);
    let sum = Use(i, [Param(0), Param(1)]);
    let ty = Option.value_map(payload, ~default=sum, ~f=ty => Arrow(ty, sum));
    let written = ty => sp("poly a, b -> %s", print(ty));
    let one = () =>
      switch (below(3, rs)) {
      | 0 => c
      | 1 => sp("(%s : %s)", c, written(like(ty, rs)))
      | _ =>
        Option.is_none(payload)
          ? sp("(typfun a, b -> (%s : %s))", c, print(like(sum, rs)))
          : sp(
              "(typfun a, b -> fun x -> (%s(x) : %s))",
              c,
              print(like(sum, rs)),
            )
      };
    let rec several = fuel =>
      switch (fuel <= 0 ? 4 : below(5, rs)) {
      | 0 =>
        sp(
          "(if true then %s else %s)",
          several(fuel - 1),
          several(fuel - 1),
        )
      | 1 =>
        sp(
          "(case %s :: [%s] | _ :: f :: _ => f | f :: _ => f | _ => %s end)",
          several(fuel - 1),
          several(fuel - 1),
          one(),
        )
      | 2 =>
        sp(
          "(let g : %s = %s in g)",
          written(like(ty, rs)),
          several(fuel - 1),
        )
      | _ => one()
      };
    (several(fuel), ty);
  };
};

let program = (~fuel, rs): string => {
  let gen =
    pick(
      [
        two_with_holes,
        two_with_labels,
        two_with_closed_holes,
        one_family,
        two_definitions(~changes=true),
        one_written_through,
      ],
      rs,
    );
  let case = gen(rs);
  let { defs, left, right } =
    below(4, rs) == 0 ? case_written_through(case, rs) : case;
  let scope = {
    defs,
    vars: [
      {
        name: "u",
        ty: left,
      },
      {
        name: "v",
        ty: right,
      },
    ],
    polys: [],
  };
  let value = ty =>
    expression(
      {
        ...scope,
        vars: [],
      },
      ~fuel=fuel / 2,
      ty,
      rs,
    );
  /* A constructor used as a function at a more precise argument type
     needs a cast of its own. Even if left is a hole, [left] refines ?. */
  Printf.sprintf(
    "type R = (x=Int, y=[R]) in type H(a) = + H(Int) + G(a, Bool) in %stype Packed = + Pack(?) in let _ : %s -> Packed = Pack in let u : %s = %s in let v : %s = %s in %s",
    print_defs_for(defs, [left, right, Written(Applied, Int)]),
    print(List(left)),
    print(left),
    value(left),
    print(right),
    value(right),
    expression(scope, ~fuel, pick([left, right, List(left)], rs), rs),
  );
};

let holds = (~closed=false, src: string): bool => {
  /* Menhir alone does not materialize projectors. */
  let exp =
    String.is_substring(src, ~substring="^^fold")
      ? AtOnce.exp(src)
      : Test_Statics_ParameterizedTypes.parse_menhir_exp(src);
  let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
  if (closed) {
    Id.Map.iter(info_map, ~f=info =>
      List.iter(
        Info.marks_of(info),
        ~f=
          fun
          | Mark.Free(name) => QCheck.Test.fail_report("unbound: " ++ name)
          | _ => (),
      )
    );
  };
  switch (differing(info_map, elab)) {
  | [first, ..._] => QCheck.Test.fail_report(first)
  | [] =>
    let (result, _) = Evaluator.evaluate(~env=Builtins.env_init, elab);
    switch (ill_held(result)) {
    | Some(text) => QCheck.Test.fail_report("ill held: " ++ text)
    | None => true
    };
  };
};

let elaborations = {
  let cases = fuel => QCheck.make(program(~fuel), ~print=Fn.id);
  QuickAndSlow.law(
    ~quick=1,
    ~count=3000,
    ~slow_cases=cases(4),
    "an elaboration has its type",
    cases(2),
    holds,
  );
};

/* Of the random programs, few have a recursive function, and fewer one with
   types written at several depths of its binder. */
let recursive_program = rs =>
  expression(
    ~form=pick(recursive_forms, rs),
    {
      defs: [],
      vars: [],
      polys: [],
    },
    ~fuel=1,
    pick([Int, Bool, List(Int)], rs),
    rs,
  );

let recursive_functions =
  QuickAndSlow.law(
    ~quick=14,
    ~count=1000,
    "a recursive function has all the types written on its binder",
    QCheck.make(recursive_program, ~print=Fn.id),
    holds(~closed=true),
  );

/* Shrunk from a random expression. The type of the binder has no label y, so
   its entries were taken for others than those they were refined by. */
let label_twice_in_fix =
  Alcotest.(
    test_case("a label twice on the binder of a fix", `Quick, () =>
      List.iter(
        [
          "fix (y=false, y=_, 0, ?) -> ()",
          "fix (y=(a : Int), y=b, c) -> ?",
          "fix (c, y=(a : Int), y=b, d) -> (0, 1, 2, 3)",
          "fix (y=a, y=(b : Int), y=(c : Bool), d) -> ?",
          "(fix (x=a, y=b, y=c) -> (1, 2, 3)) : (Int, ?, Int)",
          "(fix (x=_, x=(a : Bool), y=b) -> ?) : (?, ?, Bool)",
        ],
        ~f=src =>
        check(bool, src, true, holds(src))
      )
    )
  );

/* No label is on two entries here, nor does any type have x. The two types put
   it in different places, that of the `?`. The names get their types and their
   places from the inner one, and the fixpoint is of the outer one. */
let label_placed_twice =
  Alcotest.(
    test_case(
      "two types on the binder of a fix place a label that they lack differently",
      `Quick,
      () =>
      List.iter(
        [
          "(fix (((a, b, x=c) : ((Int -> Bool), ?, Int)) : (?, (Int -> Bool), Int)) -> (fun n -> if n < 1 then false else b(n - 1), fun n -> if n < 1 then true else a(n - 1), x=0)) : (?, ?, x=?)",
          "let ((a, b, x=c) : ((Int -> Bool), ?, (Int -> Bool))) : (?, (Int -> Bool), (Int -> Bool)) = (fun n -> if n < 1 then false else b(n - 1), fun n -> if n < 1 then true else a(n - 1), fun n -> c(n)) in a(3)",
        ],
        ~f=src =>
        check(bool, src, true, holds(src))
      )
    )
  );

/* The label and the type can disagree about which field a name takes.
   Equality of the types at the same position does not make a cast idle. */
let marked_field_in_fix =
  Alcotest.(
    test_case("a marked field keeps its own type inside a fix", `Quick, () =>
      List.iter(
        [
          "fix (a=(x:Int),_) : (b=Int,Bool) -> (if true then 1 else x,true)",
          "let (y=f,z=(g:Int -> Int)) : (x=Int -> Bool,Int -> Int) = (y=fun n -> true,z=fun n -> g(n)) in g",
        ],
        ~f=src =>
        check(bool, src, true, holds(src))
      )
    )
  );

let lifted_value_under_poly =
  Alcotest.(
    test_case(
      "the value at the cursor under labels and implicit type functions",
      `Quick,
      () =>
      List.iter(
        [
          "let v : (poly p -> (x=Int)) = 1 in v",
          "let v : (x=poly p -> Int) = 1 in v",
          "let v : (poly p -> (x=(y=Int))) = 1 in v",
          "let v : (poly p -> (x=poly q -> Int)) = 1 in v",
          "let v : (poly p -> (x=p -> p)) = fun a -> a in v",
        ],
        ~f=src =>
        check(bool, src, true, holds(src))
      )
    )
  );

/* The programs of the documentation have far more forms than those above. A
   member of a module with a type of its own can be recorded with less. */
let slides = (~speed_level, name, of_slides) =>
  Alcotest.(
    test_case(name, speed_level, () =>
      List.iter(
        List.filter(Docslides.Slides.all_slides, ~f=((name, _)) =>
          of_slides(name)
        ),
        ~f=((name, slide: Haz3lcore.PersistentZipper.t)) => {
          let exp = AtOnce.exp(ParsedCorpus.normalize(slide.backup_text));
          let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
          check(
            list(string),
            name,
            [],
            differing(~exactly=false, info_map, elab),
          );
          Test_Statics_EmbeddedTypes.resolves(name, elab);
        },
      )
    )
  );

/* What only the type knows of the labels is put on the tuple by a cast. */
let label_from_the_type =
  Alcotest.(
    test_case("a label that the tuple does not have", `Quick, () =>
      List.iter(
        [
          "1 : (x=Int)",
          "let t : (z=Int, x=Int) = (1, ?=2) in t",
          "type P(s, t) = (z=s, x=t) in let t : P(Int, Int) = (1, ?=2) in t",
        ],
        ~f=src => {
          let exp = Test_Statics_ParameterizedTypes.parse_menhir_exp(src);
          let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
          check(list(string), src, [], differing(info_map, elab));
        },
      )
    )
  );

let labels_of_the_type_only =
  Alcotest.(
    test_case("an entry whose type alone has a `_` or a hole", `Quick, () =>
      List.iter(
        [
          "type T(a,b) = (_=T(a,b), _=b) in let u : T(Int, ?) = ? in case u | (x2, _) :: _ => (_=(_=(?, ?), _=(?, ?)), u) | _ => (((?, ?), _=u), _=u) end",
          "type T(b) = (_=T(b), _=b) in let u : T(?) = (_=?, _=7) in case true | true => (_=(_=(?, ?), _=(?, ?)), u) | _ => (((?, ?), _=u), _=u) end",
          "type T(a) = + N + C((x=Int, _=a)) in C((true, (1 : ?)))",
          "type T(a) = + N + C((x=Int, _=a)) in C((1, (1 : ?)))",
          "let t : (Int, _=?) = (1, (true : ?)) in t",
          "type T(a) = (a, x=T(Bool)) in let f : T(?) -> Int = ? in f(?, x=?)",
          "type T(a) = (a, T(a)) in let f : (Int, T(?)) -> Int = ? in f(1, ((1 : ?), (?, ?)))",
          "type T(a, b) = + N + C((b, ?=b, a)) in let x : ? = 1 in C((_=1, x, x))",
        ],
        ~f=src => {
          let exp = Test_Statics_ParameterizedTypes.parse_menhir_exp(src);
          let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
          check(list(string), src, [], differing(info_map, elab));
        },
      )
    )
  );

/* The type of the first branch has T(?) unfolded, and an entry that has no label
   where the other has `?`. */
let unfolded_beside_an_entry =
  Alcotest.(
    test_case(
      "a definition with an entry `?=a`, and what it unfolds to",
      `Quick,
      () => {
        let family = "type T(a) = ((Int, ?=a) -> Int, T(?)) in ";
        let src =
          family
          ++ "let z : (T(?), (Int, ?)) = ? in let f : (T(?), (Int, ?)) = if true then ((?, ?), (1, ?)) else z in 0";
        check(bool, src, true, holds(src));
        let row = (expected, a, b) => {
          let (ctx, a', b') =
            pair_of(family ++ "let x : (" ++ a ++ ", " ++ b ++ ") = ? in 0");
          let normal = Typ.normalize(ctx);
          check(
            bool,
            a ++ " and " ++ b,
            expected,
            agree(normal(a'), normal(b')),
          );
        };
        let unfolded = "((Int, ?=?) -> Int, T(?))";
        row(true, "T(?)", unfolded);
        row(true, "(T(?), (Int, ?))", "(" ++ unfolded ++ ", (Int, (?)))");
        /* Another type, beside it or in it, is still another. */
        row(false, "(T(?), (Int, ?))", "(" ++ unfolded ++ ", (Int, Int))");
        row(false, "T(?)", "T(Int)");
        row(false, "T(?)", "((Int, ?=Int) -> Int, T(?))");
        row(false, "T(?)", "((Int, l=?) -> Int, T(?))");
        /* So is an entry without such a definition. */
        row(false, "((Int, ?), (?=Int, Int))", "((Int, (?)), (Int, Int))");
      },
    )
  );

/* A module is cast where members are left out. */
let members_left_out =
  Alcotest.(
    test_case(
      "a module with members that its signature does not list", `Quick, () =>
      List.iter(
        [
          "let a : { let x : Int } = { type T = Int; let h = 1; let x : T = h } in a.x",
          "module A : { module I : { let x : Int } } = { module I = { let h = 1; let x = 2 }; let y = 3 } in A",
          "(fun (m : { let x : Int }) -> m)({ let h = 1; let x = 2 })",
          "let w = { let h = 1; let x = 2 } in let a : { let x : Int } = w in (w : { let h : Int })",
          "let w = { module I = { let h = 1; let x = 2 } } in ((w) : { module I : { let x : Int } })",
          "let w = { let h = 1; let x = 2 } in module A : { module I : { let x : Int } } = { module I = w } in A",
          "let m = { module P = { let h = 1; let x = 2; let ? = 0 }; let k = 3 } in let a : { module P : ? } = m in a.P",
          "let a : { module P : { let x : Int } } = { module P = { let h = 1; let x = 2; let ? = 0 }; let k = 3 } in a.P",
          "(fun (a : { module I : { let x : Int } }) -> a)({ module I : { let h : Int; let x : Int } = { let h = 1; let x = 2 } })",
          "let a : { let empty : [Int] } = { let empty = []; let h = 1 } in a",
          /* With an error, */
          "let a : { let x : Int } = { let h = 1; let x = true } in a",
          "let a : { let x : Int } = { let h = 1 } in a",
          "let w = { let h = 1; let x = 2 } in (fun (m : { let x : Int }) -> m)(w)",
          /* and with a hole. */
          "let a : { let x : Int; let y : Int } = { let h = 1; let ? = 2; let x = 3 } in a",
        ],
        ~f=src => {
          let exp = Test_Statics_ParameterizedTypes.parse_menhir_exp(src);
          let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
          check(list(string), src, [], differing(info_map, elab));
        },
      )
    )
  );

/* A sum type that repeats a constructor, which is an error, is the type it is. */
let repeated_constructor =
  Alcotest.(
    test_case(
      "beside a sum type that repeats a constructor",
      `Quick,
      () => {
        let src = "type A = ? in type S = + H(Bool) + H(?) in let x : S = H(true) in (x, (1 : A))";
        let exp = Test_Statics_ParameterizedTypes.parse_menhir_exp(src);
        let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
        check(list(string), src, [], differing(info_map, elab));
      },
    )
  );

let partial_application_labels =
  Alcotest.(
    test_case("the remaining input of a partial application", `Quick, () =>
      List.iter(
        [
          /* Alignment puts the inferred label on the vacant slot. The
             cast on the partial application says which input it takes. */
          "let f : (a=Int,b=Bool) -> Int = ? in (f(_,b=true) : (a=Int) -> Int)",
          "let f : (a=Int,b=Bool) -> Int = ? in (f(1,_) : (b=Bool) -> Int)",
          /* With a label still unknown the partial application takes `?`. */
          "type T(a) = + C((?=a, Bool)) in let c : T(Int) = C(1, true) in C(_, true)",
          "type T = + C((?=Int, Bool)) in C(_, true)",
          "let f : (?=Int, Bool) -> Int = ? in f(_, true)",
          "let f : (?=Int, Bool) -> Int = ? in f(1, _)",
        ],
        ~f=src => {
          let exp = Test_Statics_ParameterizedTypes.parse_menhir_exp(src);
          let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
          check(list(string), src, [], differing(info_map, elab));
        },
      )
    )
  );

/* A cast is only for what a pattern binds, so where it binds nothing the
   elaboration has none, and none is missing. */
let parameter_binding_nothing =
  Alcotest.(
    test_case("a parameter with a part that binds nothing", `Quick, () =>
      List.iter(
        [
          "fun (x, 1) -> x",
          "(typfun a -> fun (x : a, _ : Int) -> x)@<Bool>(true, 1)",
          "let f : (Int, Int) -> Int = fun (x, 1) -> x in f(2, 1)",
          "let f : (Int, Int) -> Int = fun ((x : Int), 1) -> x in f(2, 1)",
          "let f : (Int, Int) -> Int = fun ((x : Int), _) -> x in f(2, 1)",
          "type S = + A + B in let f : (Int, S) -> Int = fun (x, A) -> x in f(2, A)",
        ],
        ~f=src => {
          let exp = Test_Statics_ParameterizedTypes.parse_menhir_exp(src);
          let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
          check(list(string), src, [], differing(info_map, elab));
        },
      )
    )
  );

/* The function in the fixpoint of a recursive definition is a node that statics
   made: it has no entry of its own in the info map. */
let missing_cast_in_fixpoint =
  Alcotest.(
    test_case(
      "a parameter cast missing in a fixpoint",
      `Quick,
      () => {
        let exp =
          Test_Statics_ParameterizedTypes.parse_menhir_exp(
            "let f : Int -> Int = fun x -> f(x) in f",
          );
        let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
        let dropped = ref(0);
        let f_exp = (continue, e: Exp.t): Exp.t =>
          switch (e.term) {
          | Fun({ term: Asc(p, _), _ }, body, ty, n) =>
            incr(dropped);
            continue({
              ...e,
              term: (Fun(p, body, ty, n): Exp.term),
            });
          /* the other forms take no parameter */
          | _ => continue(e)
          };
        let elab = Exp.map_term(~f_exp, elab);
        check(int, "casts dropped", 1, dropped^);
        check(
          bool,
          "reported",
          false,
          List.is_empty(differing(info_map, elab)),
        );
      },
    )
  );

let large_types =
  Alcotest.(
    test_case(
      "compare every field, even in a large type",
      `Quick,
      () => {
        let int = temp(Atom(Int));
        let bool_ty = temp(Atom(Bool));
        let wide = t =>
          temp(
            Prod(
              List.init(100, ~f=i => Grammar.Unlabeled(i == 99 ? t : int)),
            ),
          );
        let pair = entry => temp(Prod([entry, Grammar.Unlabeled(int)]));
        let closed = pair(Grammar.Unlabeled(temp(Parens(unknown))));
        check(
          bool,
          "a label cannot appear at a closed field",
          false,
          at_least(pair(TupleEntry.labeled("a", int)), closed),
        );
        check(
          bool,
          "a missing name cannot satisfy a known one",
          false,
          at_least(closed, pair(TupleEntry.labeled("a", unknown))),
        );
        check(
          bool,
          "a different shape",
          false,
          at_least(wide(int), bool_ty),
        );
        check(
          bool,
          "the last field",
          false,
          at_least(wide(int), wide(bool_ty)),
        );
        check(
          bool,
          "a hole can become known",
          true,
          at_least(wide(int), wide(unknown)),
        );
        check(
          bool,
          "a field cannot disappear into a hole",
          false,
          at_least(wide(unknown), wide(int)),
        );
      },
    )
  );

let tests = (
  "Statics.ElabTypes",
  [
    large_types,
    parameter_binding_nothing,
    label_twice_in_fix,
    label_placed_twice,
    marked_field_in_fix,
    lifted_value_under_poly,
    missing_cast_in_fixpoint,
    label_from_the_type,
    partial_application_labels,
    labels_of_the_type_only,
    unfolded_beside_an_entry,
    members_left_out,
    Alcotest.test_case(
      "a type argument binds its own sibling references", `Quick, () =>
      List.iter(
        [
          "type T; ?",
          "type T; let x:T",
          "type T=Int; let x:T",
          "type T; type V={?}",
        ],
        ~f=members => {
          let src =
            "type S={type T;let v:T} in let f:poly a -> Int -> S=fun _ -> {type T=Bool;let v=true} in f@<{"
            ++ members
            ++ "}>(1).v";
          Alcotest.(check(bool))(src, true, holds(src));
        },
      )
    ),
    Alcotest.test_case(
      "a module exports its owner and value together", `Quick, () =>
      List.iter(
        [
          {|type Key = { type T; let make : Int -> T; let read : T -> Int } in
module A : Key = { type T = Int; let make = fun n -> n; let read = fun t -> t } in
let f3 = fun (n : Int) ->
  module Local : Key = A in
  {module M = Local; let key = Local.make(n)} in
let p = f3(1) in
p.M.read(p.key)|},
          {|type Key = { type T; let make : Int -> T; let read : T -> Int } in
module A : Key = { type T = Int; let make = fun n -> n; let read = fun t -> t } in
let f3 = typfun a ->
  module Local : Key = A in
  {module M = Local; let key = Local.make(1)} in
let p = f3@<Int> in
p.M.read(p.key)|},
          {|type Key = { type T; let make : Int -> T; let read : T -> Int } in
module A : Key = { type T = Int; let make = fun n -> n; let read = fun t -> t } in
let xs = [module Local : Key = A in {module M = Local; let key = Local.make(1)}] in
case xs | p :: _ => p.M.read(p.key) | _ => 0 end|},
          {|type Key = { type T; let make : Int -> T; let read : T -> Int } in
module A : Key = { type T = Int; let make = fun n -> n; let read = fun t -> t } in
let xs = (module Local : Key = A in {module M = Local; let key = Local.make(1)}) :: [] in
case xs | p :: _ => p.M.read(p.key) | _ => 0 end|},
          {|type Key = { type T; let make : Int -> T; let read : T -> Int } in
module A : Key = { type T = Int; let make = fun n -> n; let read = fun t -> t } in
let p = fix _ ->
  module Local : Key = A in
  {module M = Local; let key = Local.make(1)} in
p.M.read(p.key)|},
          {|type Key = { type T; let make : Int -> T; let read : T -> Int } in
module A : Key = { type T = Int; let make = fun n -> n; let read = fun t -> t } in
let f = fun (x : Int) ->
  module Outer : Key = A in
  fun (y : Int) ->
    module Mid : Key = A in
    fun (z : Int) ->
      { module M = Mid; module N = { module O = Outer; let km = Mid.make(y); let ko = Outer.make(x) } } in
let p = f(1)(2)(3) in
p.M.read(p.N.km) + p.N.O.read(p.N.ko)|},
          {|type Key = { type T; let make : Int -> T; let read : T -> Int } in
module A : Key = { type T = Int; let make = fun n -> n; let read = fun t -> t } in
let f3 = fun (n : Int) ->
  module Local : Key = A in
  {module I = {module M = Local}; let key = Local.make(n)} in
let p = f3(1) in
p.I.M.read(p.key)|},
          {|type Key = { type T; let make : Int -> T; let read : T -> Int } in
module A : Key = { type T = Int; let make = fun n -> n; let read = fun t -> t } in
let f3 = fun (n : Int) ->
  module Outer = { module Local : Key = A } in
  { module M = Outer.Local; let key = Outer.Local.make(n) } in
let p = f3(1) in
p.M.read(p.key)|},
          {|type C = { type T; let v : T; let read : T -> Int } in
let mk = typfun a -> fun (x : Int) -> ({ type T = Int; let v = x; let read = fun y -> y + 1 } : C) in
let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
{ module H = B; let y = mk@<B.T>(1).v }) in mk@<r.H.T>(1).read(r.y)|},
          {|type C = { type T; let v : T; let read : T -> Int } in
let mk = typfun a -> fun (x : Int) -> ({ type T = Int; let v = x; let read = fun y -> y + 1 } : C) in
let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
{ module H = B; let y = mk@<B.T>(1).v }) in r|},
          {|type C = { type T; let v : T; let read : T -> Int } in
let mk = typfun a -> fun (x : Int) -> ({ type T = Int; let v = x; let read = fun y -> y + 1 } : C) in
let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
{ module H = B; let y = mk@<B.T>(1).v }) in r.y|},
          {|type S = { type T; let v : T; let rd : T -> Int } in let p = (module A : S = { type T = Int; let v = 1; let rd(x : T) = x } in { module M = A; type U=A.T;let k:U=A.v }) in p.M.rd(p.k)|},
          {|type S = { type T; let v : T; let rd : T -> Int } in let p = (module A : S = { type T = Int; let v = 1; let rd(x : T) = x } in { module M = A; let k = A.v }) in p.M.rd(p.k)|},
          {|let p = (let f : Int -> { type T; let v : T; let rd : T -> Int } = fun _ -> { type T = Int; let v = 1; let rd(x : T) = x } in { let k = f(1).v; let f = f }) in p.f(1).rd(p.k)|},
          {|type S = { type T; let v : T; let rd : T -> Int } in let p = (module A : S = { type T = Int; let v = 1; let rd(x : T) = x } in { module I={ module M=A }; let k=A.v }) in p.I.M.rd(p.k)|},
        ],
        ~f=src =>
        Alcotest.(check(bool))(src, true, holds(src))
      )
    ),
    repeated_constructor,
    slides(
      ~speed_level=`Quick,
      "the elaboration of a slide has its types",
      String.equal("Tables"),
    ),
    slides(
      ~speed_level=`Slow,
      "the elaborations of the documentation have their types",
      _ =>
      true
    ),
  ]
  @ elaborations
  @ recursive_functions,
);
