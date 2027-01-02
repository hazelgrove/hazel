open Language;
open Programs;

/* The places that an edit could be of are numbered, and it is of the one with
   its number, modulo how many there are. */

/* `visit` walks a program and calls its argument at each place where it could
   make an edit, which says whether to make it there. The program with one edit
   made, or None if there is no place for it. */
let at_place = (index: int, visit: (unit => bool) => Exp.t): option(Exp.t) => {
  let count = ref(0);
  let edit_at = place => {
    count := 0;
    visit(() => {
      let here = count^ == place;
      count := count^ + 1;
      here;
    });
  };
  ignore(edit_at(-1));
  count^ > 0 ? Some(edit_at(index mod count^)) : None;
};

/* At a place where `change` applies, which it does where it gives something */
let change_if =
    (is_here: unit => bool, change: 'a => option('a), continue, x) =>
  switch (change(x)) {
  | Some(changed) when is_here() => changed
  | Some(_)
  | None => continue(x)
  };

let change_exp = (index, change: Exp.t => option(Exp.t), exp: Exp.t) =>
  at_place(index, is_here =>
    Exp.map_term(~f_exp=change_if(is_here, change), exp)
  );

/* An edit of a type: what is written in its place, or a change of its parts,
   the fields of a tuple or the constructors of a sum */
type change =
  | Write(string)
  | Add_labels
  | Drop_labels
  | Rename_labels
  | Reverse
  | Repeat
  | Change_repeated;

let show_change =
  fun
  | Write(t) => "replaced by " ++ t
  | Add_labels => "given labels"
  | Drop_labels => "without its labels"
  | Rename_labels => "with other labels"
  | Reverse => "with its parts reversed"
  | Repeat => "with its first part twice"
  | Change_repeated => "with a repeated constructor changed";

let written_changes =
  List.map(
    ~f=t => Write(t),
    [
      "Int",
      "String",
      "Bool",
      "Float",
      "?",
      "a",
      "[Int]",
      "Int -> Int",
      "(String, Int)",
      "(a=Int)",
      "(b=Int, a=String)",
      "(A + B + A(Int))",
    ],
  );

let part_changes = [
  Add_labels,
  Drop_labels,
  Rename_labels,
  Reverse,
  Repeat,
  Change_repeated,
];

/* `t` changed, if this is a change of it. What is not written anew keeps its
   ids. */
let apply_change =
    (parse: string => Exp.t, change: change, t: Typ.t): option(Typ.t) => {
  let with_term = (term: Typ.term) =>
    Some({
      ...t,
      term,
    });
  let labeled = (label, t: Typ.t): TupleEntry.t(Typ.t) =>
    Labeled(
      IdTagged.IdTag.fresh(),
      IdTagged.FreshGrammar.Label.label(label),
      t,
    );
  let is_labeled = (entry: TupleEntry.t(Typ.t)) =>
    switch (entry) {
    | Labeled(_) => true
    | Unlabeled(_) => false
    };
  switch (change, t.term) {
  /* The type that a list carries, which nobody wrote (see ListLit in
     Grammar.re). A `?` that is written is a hole. */
  | (_, Unknown(SynSwitch)) => None
  | (Write(text), _) =>
    switch (parse("? : " ++ text).term) {
    | Asc(_, { term, _ }) => with_term(term)
    /* An ascription was written, so any other form means that the
       replacement does not parse. */
    | _ => failwith("not a type: " ++ text)
    }
  | (Add_labels, Prod(fields)) when !List.is_empty(fields) =>
    let names = ["a", "b", "c", "d"];
    List.exists(fields, ~f=is_labeled)
    || List.length(fields) > List.length(names)
      ? None
      : with_term(
          Prod(
            List.map2_exn(
              List.take(names, List.length(fields)),
              List.map(fields, ~f=TupleEntry.value),
              ~f=labeled,
            ),
          ),
        );
  | (Add_labels, _) => Some(Typ.fresh(Prod([labeled("a", t)])))
  | (Drop_labels, Prod([Labeled(_, _, only)])) => Some(only)
  | (Drop_labels, Prod(fields)) when List.exists(fields, ~f=is_labeled) =>
    let unlabeled = (entry): TupleEntry.t(Typ.t) =>
      Unlabeled(TupleEntry.value(entry));
    with_term(Prod(List.map(fields, ~f=unlabeled)));
  | (Rename_labels, Prod(fields)) when List.exists(fields, ~f=is_labeled) =>
    let renamed = (entry: TupleEntry.t(Typ.t)): TupleEntry.t(Typ.t) =>
      switch (entry) {
      | Labeled(_, label, t) =>
        labeled(
          switch (Label.name(label)) {
          | Some("a")
          | None => "b"
          | Some(name) => "a" ++ name
          },
          t,
        )
      | Unlabeled(_) => entry
      };
    with_term(Prod(List.map(fields, ~f=renamed)));
  | (Reverse, Prod([_, _, ..._] as fields)) =>
    with_term(Prod(List.rev(fields)))
  | (Reverse, Sum([_, _, ..._] as variants)) =>
    with_term(Sum(List.rev(variants)))
  | (
      Repeat,
      Prod([Labeled(_, { term: Label(label), _ }, t), ..._] as fields),
    ) =>
    with_term(Prod(fields @ [labeled(label, Exp.replace_all_ids_typ(t))]))
  | (Repeat, Sum([Variant(name, _, t), ..._] as variants)) =>
    let ann = ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ());
    let t = Option.map(t, ~f=Exp.replace_all_ids_typ(_));
    with_term(Sum(variants @ [Variant(name, ann, t)]));
  /* The last of several entries of one constructor, which has no meaning */
  | (Change_repeated, Sum(variants)) =>
    switch (List.rev(variants)) {
    | [Variant(name, ann, payload), ...earlier]
        when
          List.exists(
            earlier,
            ~f=
              fun
              | Variant(name', _, _) => Constructor.equal(name, name')
              | BadEntry(_) => false,
          ) =>
      let payload =
        Option.is_some(payload) ? None : Some(Typ.fresh(Atom(Bool)));
      with_term(
        Sum(
          List.rev([ConstructorMap.Variant(name, ann, payload), ...earlier]),
        ),
      );
    | [Variant(_) | BadEntry(_), ..._]
    | [] => None
    }
  /* The other types have no parts to change so. */
  | (Drop_labels | Rename_labels | Reverse | Repeat | Change_repeated, _) =>
    None
  };
};

/* Which types an edit may be of: any, or the annotations of what the program
   defines. What reads a definition depends on its annotation, though the
   definition itself does not show it. */
type place =
  | Any_type
  | Annotation
  /* of a type application */
  | Type_argument;

/* A definition and the body that follows it. */
let definition = (e: Exp.t): option((Exp.t => Exp.t, Exp.t)) => {
  let next = (body, make: Exp.t => Exp.term) =>
    Some((
      body => {
        ...e,
        term: make(body),
      },
      body,
    ));
  switch (e.term) {
  | Let(p, d, b) => next(b, b => Let(p, d, b))
  | Theorem(p, d, b) => next(b, b => Theorem(p, d, b))
  | TyAlias(p, t, b) => next(b, b => TyAlias(p, t, b))
  | ModuleExp(p, d, b) => next(b, b => ModuleExp(p, d, b))
  | Seq(test, b) => next(b, b => Seq(test, b))
  | Use(t, b) => next(b, b => Use(t, b))
  | Filter(f, b) => next(b, b => Filter(f, b))
  /* Any other expression ends the chain of definitions. */
  | _ => None
  };
};

let edit_type = (index, change, place: place, exp: Exp.t): option(Exp.t) => {
  /* Both passes use the same replacement. Its ids belong to this edit. */
  let parse = Memo.general(~hashable=String.hashable, parse);
  at_place(
    index,
    is_here => {
      /* The ordinary map visits constructor names as type variables
         for id renaming. Only their payloads are types here. */
      let rec f_typ = (continue, t: Typ.t) => {
        let parts = (t: Typ.t): Typ.t =>
          switch (t.term) {
          | Sum(_) => TypWalk.map_parts(TermBase.Typ.map_term(~f_typ), t)
          /* Only sums have constructor names masquerading as types. */
          | _ => continue(t)
          };
        change_if(is_here, apply_change(parse, change), parts, t);
      };
      let pat = TermBase.Pat.map_term(~f_typ);
      let rec definitions = (e: Exp.t): Exp.t => {
        /* Only binding patterns carry annotations. Look through wrappers
           without making them sites for insertion or deletion. */
        let term: Exp.term =
          switch (e.term) {
          | Let(p, d, b) => Let(pat(p), d, b)
          | ModuleExp(p, d, b) =>
            ModuleExp(TermBase.MPat.map_term(~f_typ, p), d, b)
          | Parens(b) => Parens(definitions(b))
          | Projector(data, b) => Projector(data, definitions(b))
          | term => term
          };
        let e = {
          ...e,
          term,
        };
        switch (definition(e)) {
        | Some((put, body)) => put(definitions(body))
        | None => e
        };
      };
      let type_argument = (continue, e: Exp.t): Exp.t => {
        let e: Exp.t = continue(e);
        switch (e.term) {
        | TypAp(f, t) => {
            ...e,
            term: TypAp(f, TermBase.Typ.map_term(~f_typ, t)),
          }
        /* No other form applies a type function. */
        | _ => e
        };
      };
      switch (place) {
      | Any_type => Exp.map_term(~f_typ, exp)
      | Annotation => definitions(exp)
      | Type_argument => Exp.map_term(~f_exp=type_argument, exp)
      };
    },
  );
};

/* One of the types that name a module's, `M.T`, written out. The program stays
   the same, but the expression no longer names M, which a probe there
   captures. */
let spell_out_type = (index, exp: Exp.t): option(Exp.t) => {
  /* Use the same binding as jump-to-definition, including under a
     signature or shadowing. */
  let types = ref(Id.Map.empty);
  let remember = (p, t) =>
    types :=
      Id.Map.set(types^, ~key=TPat.rep_id(TPat.unwrap_parens(p)), ~data=t);
  let f_mod = (continue, item: Mod.t) => {
    switch (item.term) {
    | ModType(p, t) => remember(p, t)
    | _ => ()
    };
    continue(item);
  };
  /* For a signed module the path refers to its declaration. */
  let f_sig = (continue, item: Sig.t) => {
    switch (item.term) {
    | SigType(p, Some(t)) => remember(p, t)
    | _ => ()
    };
    continue(item);
  };
  ignore(Exp.map_term(~f_mod, ~f_sig, exp));
  let statics = lazy(fst(StandaloneProgram.statics_and_elab(exp)));
  let meant = (t: Typ.t): option(Typ.t) =>
    switch (t.term) {
    | Path(Select(_, TypeStep, _))
    | ProdProjection(_) =>
      let map = Lazy.force(statics);
      /* Shadowed modules can have the same written type name. Check
         the binding site as well as the name statics gives it. */
      let binding = (ty, x) => {
        open Util.OptUtil.Syntax;
        let* info = Statics.Map.lookup(Typ.rep_id(ty), map);
        let ctx = Info.ctx_of(info);
        let* name = Ctx.lookup_in_term(ctx, x);
        let+ id = Ctx.lookup_tvar_id(ctx, name);
        (name, id);
      };
      Statics.Map.lookup(Typ.rep_id(t), map)
      |> Option.bind(~f=Statics.Map.binding_site_of(map))
      |> Option.bind(~f=Id.Map.find(types^))
      /* Move a plain type only when its free names keep their sites. */
      |> Option.filter(~f=ty =>
           !TermBase.holds_other_terms(ty)
           && List.for_all(Typ.free_vars(ty), ~f=x =>
                switch (binding(ty, x), binding(t, x)) {
                | (Some((a, i)), Some((b, j))) =>
                  TyVar.equal(a, b) && Id.equal(i, j)
                | _ => false /* An unresolved name cannot safely travel. */
                }
              )
         )
      |> Option.map(~f=ty =>
           {
             ...t,
             term: Exp.replace_all_ids_typ(ty).term,
           }
         );
    /* Other types can contain a projection but do not name a member. */
    | _ => None
    };
  at_place(index, is_here =>
    Exp.map_term(~f_typ=change_if(is_here, meant), exp)
  );
};

/* Edit a number or a pattern literal, inside or outside derivation terms. */
let edit_number = (index, ~quoted: bool, exp: Exp.t): option(Exp.t) => {
  let ten = Bigint.of_int(10);
  at_place(
    index,
    is_here => {
      let in_drv = (e: Drv.Exp.t): option(Drv.Exp.t) =>
        switch (e.term) {
        | NumLit(_) when quoted =>
          Some({
            ...e,
            term: NumLit(ten),
          })
        /* Only numbers are edited here, whatever forms there are. */
        | _ => None
        };
      let in_exp = (e: Exp.t): option(Exp.t) =>
        switch (e.term) {
        | Atom(Int(_)) when !quoted =>
          Some({
            ...e,
            term: Atom(Int(ten)),
          })
        /* Only numbers are edited here, whatever forms there are. */
        | _ => None
        };
      let in_pat = (e: Pat.t): option(Pat.t) =>
        switch (e.term) {
        | Atom(Int(_)) when !quoted =>
          Some({
            ...e,
            term: Atom(Int(ten)),
          })
        | Atom(String(s)) when !quoted =>
          Some({
            ...e,
            term: Atom(String(s ++ "x")),
          })
        | Atom(Bool(b)) when !quoted =>
          Some({
            ...e,
            term: Atom(Bool(!b)),
          })
        /* Other patterns can contain literals, but are not edited here. */
        | _ => None
        };
      let f_exp = (continue, e: Exp.t): Exp.t =>
        switch (e.term) {
        | DrvQuote(drv, sort) =>
          let f_exp = change_if(is_here, in_drv);
          {
            ...e,
            term: DrvQuote(Drv.Any.map_term(~f_exp, drv), sort),
          };
        /* Every other form is made of expressions, which are visited. */
        | _ => change_if(is_here, in_exp, continue, e)
        };
      Exp.map_term(~f_exp, ~f_pat=change_if(is_here, in_pat), exp);
    },
  );
};

/* What a label can be replaced by */
let written_labels: list(Label.term) = [
  Label("a"),
  Label("b"),
  ExplicitNonlabel,
  EmptyHole,
];

/* A label in an expression, a pattern or a type or after a dot replaced, of
   those that are something else */
let edit_label = (index, label: Label.term, exp: Exp.t): option(Exp.t) =>
  at_place(
    index,
    is_here => {
      let change = (l: Label.t) =>
        Label.equal(l, Label.temp(label))
          ? None
          : Some({
              ...l,
              term: label,
            });
      Exp.map_term(~f_label=change_if(is_here, change), exp);
    },
  );

/* The names of the variables that patterns in `exp` bind, each once */
let bound_names = (~f_label=?, exp: Exp.t): list(string) => {
  let names = ref([]);
  let f_pat = (continue, p: Pat.t) => {
    switch (p.term) {
    | Var(x) when !List.mem(names^, x, ~equal=String.equal) =>
      names := [x, ...names^]
    /* Every other form binds through the variables in it, if at all. */
    | _ => ()
    };
    continue(p);
  };
  ignore(Exp.map_term(~f_pat, ~f_label?, exp));
  List.rev(names^);
};

let nth_name = (index, names): option(string) =>
  switch (names) {
  | [] => None
  | names => List.nth(names, index mod List.length(names))
  };

/* A variable renamed to a name that is new, with its uses, in quotations and as
   a member of a module too, or only where it is bound. If several variables
   have the name, all are renamed. */
let rename_variable = (index, ~uses: bool, exp: Exp.t): option(Exp.t) => {
  /* Uses include labels, so avoid colliding with those too. */
  let labels = ref([]);
  let f_label = (continue, l) => {
    labels := Option.to_list(Label.name(l)) @ labels^;
    continue(l);
  };
  let names = bound_names(~f_label, exp);
  nth_name(index, names)
  |> Option.map(~f=from => {
       let taken = names @ labels^ @ Exp.free_vars(exp);
       let to_ = Var.free_name(from ++ "r", taken);
       let is = String.equal(from);
       let f_pat = (continue, p: Pat.t): Pat.t =>
         switch (p.term) {
         | Var(x) when is(x) => {
             ...p,
             term: Var(to_),
           }
         /* Only this name changes, whatever forms there are. */
         | _ => continue(p)
         };
       let rename = x => DrvTermBase.Name(is(x) ? to_ : x);
       let f_label = (continue, l: Label.t): Label.t =>
         switch (l.term) {
         | Label(x) when uses && is(x) => {
             ...l,
             term: Label(to_),
           }
         /* Only this name changes, whatever forms there are. */
         | _ => continue(l)
         };
       let f_exp = (continue, e: Exp.t): Exp.t =>
         switch (e.term) {
         | Var(x) when uses && is(x) => {
             ...e,
             term: Var(to_),
           }
         | DrvQuote(drv, sort) when uses => {
             ...e,
             term: DrvQuote(Drv.Any.map_quoted(rename, drv), sort),
           }
         /* Only this name changes, whatever forms there are. */
         | _ => continue(e)
         };
       Exp.map_term(~f_pat, ~f_exp, ~f_label, exp);
     });
};

/* A number defined after some definition, under a new name or, with `shadows`,
   under one that is already bound somewhere, which it then may shadow */
let add_definition = (index, ~shadows: bool, exp: Exp.t): option(Exp.t) => {
  let names = bound_names(exp);
  /* The low part chooses the name, the rest the insertion point. */
  let (name, place) =
    switch (shadows ? nth_name(index, names) : None) {
    | Some(x) => (x, index / List.length(names))
    | None =>
      let taken = names @ Exp.free_vars(exp);
      let base = "n" ++ Int.to_string(List.length(names)) ++ "new";
      (Var.free_name(base, taken), index);
    };
  let added = body =>
    Exp.fresh(
      Let(
        Pat.fresh(Var(name)),
        Exp.fresh(Atom(Int(Bigint.of_int(5)))),
        body,
      ),
    );
  change_exp(
    place,
    e =>
      definition(e)
      |> Option.map(~f=((followed_by, body)) => followed_by(added(body))),
    exp,
  );
};

let change_items =
    (e: Exp.t, change: list(Mod.t) => list(Mod.t)): option(Exp.t) =>
  switch (e.term) {
  | Module([_, _, ..._] as items) =>
    Some({
      ...e,
      term: Module(change(items)),
    })
  /* Only a module has items. */
  | _ => None
  };

/* A definition is taken out, or the first of a module, not what uses it. */
let delete_definition = (index, exp: Exp.t): option(Exp.t) =>
  change_exp(
    index,
    e =>
      switch (definition(e)) {
      | Some((_, body)) => Some(body)
      | None => change_items(e, List.tl_exn)
      },
    exp,
  );

/* Two definitions one after the other change places, or those of a module. */
let swap_definitions = (index, exp: Exp.t): option(Exp.t) =>
  change_exp(
    index,
    e =>
      switch (definition(e)) {
      | None => change_items(e, List.rev)
      | Some((first, body)) =>
        definition(body)
        |> Option.map(~f=((second, rest)) => second(first(rest)))
      },
    exp,
  );

/* A type function that is applied to a type and then to a value is applied to
   another type and a value of it. */
let apply_at_another_type = (index, exp: Exp.t): option(Exp.t) => {
  let (t', arg'): (Typ.term, Exp.term) =
    switch (index mod 3) {
    | 0 => (Atom(Int), Atom(Int(Bigint.of_int(10))))
    | 1 => (Atom(Bool), Atom(Bool(true)))
    | _ => (Atom(String), Atom(String("s")))
    };
  change_exp(
    index / 3,
    e =>
      switch (e.term) {
      | Ap(dir, { term: TypAp(f, t), _ } as fn, arg) =>
        let t: Typ.t = {
          ...t,
          term: t',
        };
        let fn: Exp.t = {
          ...fn,
          term: TypAp(f, t),
        };
        let arg: Exp.t = {
          ...arg,
          term: arg',
        };
        Some({
          ...e,
          term: Ap(dir, fn, arg),
        });
      /* Only such an application is edited, whatever forms there are. */
      | _ => None
      },
    exp,
  );
};

/* An expression replaced by a literal, mostly of another type: often the body of
   a function or a tuple's entry without a label, whose types are seldom written
   at them */
let misplace = (index, exp: Exp.t): option(Exp.t) => {
  let literal: Exp.term =
    switch (index mod 3) {
    | 0 => Atom(Int(Bigint.of_int(42)))
    | 1 => Atom(Bool(true))
    | _ => Atom(String("s"))
    };
  let replaced = (e: Exp.t): Exp.t => {
    ...e,
    term: literal,
  };
  let index = index / 3;
  let nth = index / 4;
  /* Replacing the last _ would leave a DeferredAp that prints as an Ap. */
  let anywhere = () =>
    change_exp(
      nth,
      e => Exp.is_deferral(e) ? None : Some(replaced(e)),
      exp,
    );
  let in_body = () =>
    change_exp(
      nth,
      e =>
        switch (e.term) {
        | Fun(p, body, ty, name) =>
          Some({
            ...e,
            term: Fun(p, replaced(body), ty, name),
          })
        /* No other form is a function. */
        | _ => None
        },
      exp,
    );
  let in_entry = () => {
    let entries = ref([]);
    let f_exp = (continue, e: Exp.t) => {
      switch (e.term) {
      | Tuple(es) =>
        entries :=
          List.filter_map(
            es,
            ~f=
              fun
              | Unlabeled(entry) => Some(entry)
              | Labeled(_) => None,
          )
          @ entries^
      /* No other form is a tuple. */
      | _ => ()
      };
      continue(e);
    };
    ignore(Exp.map_term(~f_exp, exp));
    change_exp(
      nth,
      e =>
        List.mem(entries^, e, ~equal=phys_equal) ? Some(replaced(e)) : None,
      exp,
    );
  };
  let edited =
    switch (index mod 4) {
    | 0 => in_body()
    | 1 => in_entry()
    | _ => None
    };
  Option.is_some(edited) ? edited : anywhere();
};

/* Replace a declaration, or put a broken item beside it. Keep the
   running source valid until the edit. */
let break_signature = (index, item, replaces, exp) =>
  at_place(
    index,
    is_here => {
      let change = (written: Sig.t) =>
        if (!is_here()) {
          [written];
        } else {
          let broken =
            switch (parse("(? : { " ++ item ++ " })").term) {
            | Parens({ term: Asc(_, { term: Sig(Open([item])), _ }), _ })
            | Asc(_, { term: Sig(Open([item])), _ }) => item
            | _ => Alcotest.fail("Not a signature of one item: " ++ item)
            };
          replaces ? [broken] : [written, broken];
        };
      let f_typ = (continue: Typ.t => Typ.t, t: Typ.t) =>
        switch (t.term) {
        | Sig(Open(items)) =>
          continue({
            ...t,
            term: Sig(Open(List.concat_map(items, ~f=change))),
          })
        /* No other type has written declarations. */
        | _ => continue(t)
        };
      Exp.map_term(~f_typ, exp);
    },
  );

/* Keep all ids below the boundary, including that of the module name. */
let reseal = (index, exp) =>
  at_place(
    index,
    here => {
      let f_mpat = (continue, p: MPat.t) =>
        switch (p.term) {
        | Asc(inner, _) => here() ? inner : p
        | Var(_) when here() =>
          MPat.fresh(Asc(p, Typ.fresh(Sig(Open([])))))
        | _ => continue(p)
        };
      Exp.map_term(~f_mpat, exp);
    },
  );

/* The first declaration leaves the module and retains its binding site. */
let move_member = (index, exp) =>
  change_exp(
    index,
    e =>
      switch (e.term) {
      | ModuleExp(
          mp,
          {
            term: Module([{ term: ModLet(p, def), _ } as item, ...rest]),
            _,
          } as m,
          body,
        ) =>
        let inside: Exp.t = {
          ...e,
          term:
            ModuleExp(
              mp,
              {
                ...m,
                term: Module(rest),
              },
              body,
            ),
        };
        Some(
          {
            annotation: item.annotation,
            term: Let(p, def, inside),
          }: Exp.t,
        );
      | _ => None
      },
    exp,
  );

let redirect = (index, exp) => {
  let modules = ref([]);
  let f_mpat = (continue, mp) => {
    Option.iter(MPat.name(mp), ~f=x => modules := [x, ...modules^]);
    continue(mp);
  };
  ignore(Exp.map_term(~f_mpat, exp));
  let names = modules^ @ bound_names(exp);
  change_exp(
    index,
    e =>
      switch (e.term) {
      | Ap(dir, fn, { term: Var(x) | Constructor(x, None), _ } as arg) =>
        List.find(names, ~f=y => !String.equal(x, y))
        |> Option.map(~f=y => {
             let term: Exp.term =
               Token.is_ctr(y) ? Constructor(y, None) : Var(y);
             (
               {
                 ...e,
                 term:
                   Ap(
                     dir,
                     fn,
                     {
                       ...arg,
                       term,
                     },
                   ),
               }: Exp.t
             );
           })
      | _ => None
      },
    exp,
  );
};

/* A line put before a definition, which binds nothing. What follows keeps its
   names, in another place or with other arithmetic. */
type line =
  | Use_float
  | Test_first;

let put_before = (index, line, exp: Exp.t): option(Exp.t) => {
  let added = (e: Exp.t): Exp.t =>
    Exp.fresh(
      switch (line) {
      | Use_float => Use(Typ.fresh(Atom(Float)), e)
      | Test_first =>
        Seq(Exp.fresh(Test(Exp.fresh(Atom(Bool(true))))), e)
      },
    );
  change_exp(index, e => Option.map(definition(e), ~f=_ => added(e)), exp);
};

/* One expression in the place of another, with its ids: no two sites may have
   one id, but a check of such a program has to end as a whole check does. */
let repeat_ids = (index, exp: Exp.t): option(Exp.t) => {
  let all = ref([]);
  let f_exp = (continue, e: Exp.t) => {
    all := [e, ...all^];
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, exp));
  let from = List.nth_exn(all^, index / 7 mod List.length(all^));
  change_exp(index, e => phys_equal(e, from) ? None : Some(from), exp);
};

type edit =
  | Type(int, change, place)
  | Spell_out(int)
  | Break_signature(int, string, bool)
  /* and whether it is one in a derivation term */
  | Number(int, bool)
  | Label(int, Label.term)
  /* and whether its uses are renamed too */
  | Rename(int, bool)
  /* and whether it can shadow another */
  | Add(int, bool)
  | Delete(int)
  | Swap(int)
  | Apply(int)
  | Misplace(int)
  /* Change only a module boundary or the identity used by a call. */
  | Reseal(int)
  | Move_member(int)
  | Redirect(int)
  | Put_before(int, line)
  | Repeat_ids(int);

let rec apply = (edit: edit, exp: Exp.t): Exp.t => {
  let (edited, otherwise) =
    switch (edit) {
    | Type(index, change, place) => (
        edit_type(index, change, place, exp),
        switch (change, place) {
        | (Write(_), Any_type) => None
        /* Any change can be without a place, but there is a type to replace if
           there is one at all. */
        | _ => Some(Type(index, Write("?"), Any_type))
        },
      )
    | Break_signature(i, x, r) => (break_signature(i, x, r, exp), None)
    | Spell_out(index) => (spell_out_type(index, exp), None)
    | Number(index, quoted) => (
        edit_number(index, ~quoted, exp),
        quoted ? Some(Number(index, false)) : None,
      )
    | Label(index, label) => (
        edit_label(index, label, exp),
        Some(Type(index, Add_labels, Any_type)),
      )
    | Rename(index, uses) => (rename_variable(index, ~uses, exp), None)
    | Add(index, shadows) => (add_definition(index, ~shadows, exp), None)
    | Delete(index) => (delete_definition(index, exp), None)
    | Swap(index) => (swap_definitions(index, exp), None)
    | Apply(index) => (apply_at_another_type(index, exp), None)
    | Reseal(index) => (reseal(index, exp), None)
    | Move_member(index) => (move_member(index, exp), None)
    | Redirect(index) => (redirect(index, exp), None)
    | Put_before(index, line) => (put_before(index, line, exp), None)
    | Repeat_ids(index) => (repeat_ids(index, exp), None)
    | Misplace(index) => (misplace(index, exp), None)
    };
  switch (edited, otherwise) {
  | (Some(edited), _) => edited
  | (None, Some(edit)) => apply(edit, exp)
  | (None, None) => exp
  };
};

let show =
  fun
  | Type(index, change, place) =>
    Printf.sprintf(
      "%s %d %s",
      switch (place) {
      | Any_type => "type"
      | Annotation => "annotation"
      | Type_argument => "type argument"
      },
      index,
      show_change(change),
    )
  | Break_signature(i, x, r) =>
    Printf.sprintf(
      "%s declaration %d with %s",
      r ? "replace" : "follow",
      i,
      x,
    )
  | Spell_out(index) =>
    Printf.sprintf("name %d of a module's type written out", index)
  | Number(index, quoted) =>
    Printf.sprintf(
      "%s %d changed",
      quoted ? "quoted number" : "number or pattern literal",
      index,
    )
  | Label(index, label) =>
    Printf.sprintf("label %d replaced by %s", index, Label.show_term(label))
  | Rename(index, uses) =>
    Printf.sprintf(
      "variable %d renamed%s",
      index,
      uses ? "" : " where it is bound",
    )
  | Add(index, shadows) =>
    Printf.sprintf(
      "a definition added (choice %d)%s",
      index,
      shadows ? ", of a name in use" : "",
    )
  | Delete(index) => Printf.sprintf("definition %d deleted", index)
  | Swap(index) =>
    Printf.sprintf("definition %d swapped with the next", index)
  | Apply(index) => Printf.sprintf("application %d at another type", index)
  | Reseal(i) => Printf.sprintf("change seal %d", i)
  | Move_member(i) => Printf.sprintf("move member %d", i)
  | Redirect(i) => Printf.sprintf("redirect call %d", i)
  | Put_before(i, Use_float) =>
    Printf.sprintf("use Float before definition %d", i)
  | Put_before(i, Test_first) =>
    Printf.sprintf("a test before definition %d", i)
  | Repeat_ids(i) => Printf.sprintf("ids repeated at %d", i)
  | Misplace(index) =>
    Printf.sprintf("expression %d replaced by a literal", index);

let gen = (st): edit => {
  /* Add can choose among a thousand names at a thousand places. */
  let pair = QCheck.Gen.int_range(0, 999999, st);
  let index = pair mod 1000;
  if (percent(50, st)) {
    switch (QCheck.Gen.int_range(0, 10, st)) {
    | 8 => Reseal(index)
    | 9 => Move_member(index)
    | 10 => Redirect(index)
    | 6 =>
      Break_signature(
        index,
        pick(["1 @@ 2", "1abc", "[1]", "?"], st),
        percent(50, st),
      )
    | 0 => Rename(index, percent(70, st))
    | 1 => Add(pair, percent(60, st))
    | 2 => Delete(index)
    | 3 => Swap(index)
    | 4 => Spell_out(index)
    | 5 => Misplace(QCheck.Gen.int_range(0, 5999, st))
    | _ => Apply(index)
    };
  } else if (percent(35, st)) {
    Number(index, percent(50, st));
  } else if (percent(30, st)) {
    Label(index, pick(written_labels, st));
  } else {
    let change = pick(percent(50, st) ? written_changes : part_changes, st);
    Type(index, change, pick([Any_type, Annotation, Type_argument], st));
  };
};

let gen_placing = (st): edit => {
  let index = QCheck.Gen.int_range(0, 999, st);
  switch (QCheck.Gen.int_range(0, 3, st)) {
  | 0
  | 1 => Put_before(index, Use_float)
  | 2 => Put_before(index, Test_first)
  | _ => Repeat_ids(index)
  };
};

/* Where a probe of its own is: anywhere, or at a module or an ascription of a
   module's type, if there is one. There it captures more than the expression
   reads. */
type probed =
  | Anywhere
  | At_module;

/* Which probes a run has: the numbers of the expressions and patterns that
   have one of their own, modulo how many there are in that place, and whether
   all have one */
type probing = {
  all: bool,
  own: list((probed, int)),
};

let gen_probing = (st): probing => {
  all: percent(30, st),
  own:
    List.init(
      pick([0, 0, 1, 3], st),
      ~f=_ => {
        let place = pick([Anywhere, At_module], st);
        (place, QCheck.Gen.int_range(0, 999, st));
      },
    ),
};

let probes_of =
    (exp: Exp.t, { all, own }: probing): Test_Evaluator_Prelude.probes => {
  let ids = ref([]);
  let at_modules = ref([]);
  let visit =
    TermBase.Exp.map_term(
      ~f_exp=
        (continue, e) => {
          ids := [Exp.rep_id(e), ...ids^];
          switch (e.term) {
          | Module(_)
          | Asc(
              _,
              { term: Path(Select(_, TypeStep, _)) | ProdProjection(_), _ },
            ) =>
            at_modules := [Exp.rep_id(e), ...at_modules^]
          /* Any other form is only among all of them. */
          | _ => ()
          };
          continue(e);
        },
      ~f_pat=
        (continue, p) => {
          ids := [Pat.rep_id(p), ...ids^];
          continue(p);
        },
      ~f_mpat=
        (continue, p) => {
          ids := [MPat.rep_id(p), ...ids^];
          continue(p);
        },
    );
  if (!List.is_empty(own)) {
    ignore(visit(exp));
  };
  let nth = (ids, n) => List.nth_exn(ids, n mod List.length(ids));
  {
    all,
    own:
      List.map(own, ~f=((place, n)) =>
        switch (place, at_modules^) {
        | (At_module, [_, ..._] as at_modules) => nth(at_modules, n)
        | (At_module, [])
        | (Anywhere, _) => nth(ids^, n)
        }
      ),
  };
};

let show_probing = ({ all, own }: probing): string =>
  (all ? "all probes and " : "probes ")
  ++ String.concat(
       ~sep=", ",
       List.map(own, ~f=((place, n)) =>
         switch (place) {
         | Anywhere => Int.to_string(n)
         | At_module => "at module " ++ Int.to_string(n)
         }
       ),
     );
