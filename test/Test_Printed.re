open Alcotest;

open Language;
open IdTagged.FreshGrammar;

/* The same comparison with its two sides swapped. */
let flip = (eq: Equality.equality): Equality.equality => {
  exp: (a, b) => eq.exp(b, a),
  pat: (a, b) => eq.pat(b, a),
  typ: (a, b) => eq.typ(b, a),
  tpat: (a, b) => eq.tpat(b, a),
  rul: (a, b) => eq.rul(b, a),
  mod_: (a, b) => eq.mod_(b, a),
  sig_: (a, b) => eq.sig_(b, a),
  mpat: (a, b) => eq.mpat(b, a),
  any: (a, b) => eq.any(b, a),
};

/* Two terms that differ only in something printing loses are equal under
   `Printed.equal`, whichever comes first, and not under `syntactic`. */
let printing_loses = (msg, equal: Equality.equality => bool) => {
  check(bool, msg ++ " under Printed.equal", true, equal(Printed.equal));
  check(
    bool,
    msg ++ " under Printed.equal, flipped",
    true,
    equal(flip(Printed.equal)),
  );
  check(bool, msg ++ " under syntactic", false, equal(Equality.syntactic));
};

/* Two terms that differ in something printing keeps are different under
   `Printed.equal`, whichever comes first. */
let printing_keeps = (msg, equal: Equality.equality => bool) => {
  check(bool, msg ++ " under Printed.equal", false, equal(Printed.equal));
  check(
    bool,
    msg ++ " under Printed.equal, flipped",
    false,
    equal(flip(Printed.equal)),
  );
};

/* The pieces of a hole: the numbers, as expressions. */
let numbers = List.map(~f=n => Grammar.Exp(Exp.int(n)));

/* The laws of the normal form: a term has the same form as with its type
   variables named apart, and as its own form; and two terms of one form still
   have one form when it is taken again. */
let is_normal_form = (any: Any.t): bool => {
  let apart = Any.written_apart(any);
  let equal = Printed.equal.any;
  let form = Printed.form(any);
  equal(any, apart) && equal(any, form) && equal(form, Printed.form(apart));
};

/* [e] with each type variable, at a binder or a use, one of
   Test_Typ.shadowing_pool, which has renamings that clash. Terms are
   generated with written names only. */
let with_shadowing = (e: Any.t, seed: int): Any.t => {
  let rand = Stdlib.Random.State.make([|seed|]);
  let draw = () =>
    QCheck.Gen.generate1(
      ~rand,
      QCheck.Gen.oneof_list(Test_Typ.shadowing_pool),
    );
  Language.Any.map_term(
    ~f_typ=
      (continue, t) =>
        Option.is_some(Language.Typ.var_of(t))
          ? {
            ...t,
            term: Var(draw()),
          }
          : continue(t),
    ~f_tpat=
      (continue, tp) =>
        Option.is_some(Language.TPat.tyvar_of_utpat(tp))
          ? Language.TPat.rename(draw(), tp) : continue(tp),
    e,
  );
};

/* Keep expression trees shallow in the quick sample. The full run
   still takes 300 deep terms. */
/* Test_Grammar replays these samples before conversion. */
let normal_form_count = 200;
let quick_exp = convert =>
  QCheck.pair(
    convert(MenhirParser.AST.arb_exp_full(~fuel=2, ~size=8, ())),
    QCheck.int,
  );
let quick_pat_typ = convert =>
  QCheck.triple(
    MenhirParser.AST.(
      QCheck.make(
        ~print=show_pat,
        ~shrink=shrink_pat,
        gen_pat_full(~fuel=2, ~size=3, ()),
      )
    ),
    convert(MenhirParser.AST.arb_typ_full(~fuel=2, ~size=3, ())),
    QCheck.int,
  );

/* Attaching an unprinted element type to a list form changes neither
   `Printed.equal` nor what the printer writes. */
let list_type_is_unprinted = (e: Language.Exp.t, seed: int): bool => {
  let rand = Stdlib.Random.State.make([|seed + 1|]);
  let draw_typ = () =>
    Language.Typ.fresh(
      Var(
        QCheck.Gen.generate1(
          ~rand,
          QCheck.Gen.oneof_list(Test_Typ.shadowing_pool),
        ),
      ),
    );
  let with_list_ty =
    Language.Exp.map_term(
      ~f_exp=
        (continue, exp) => {
          let exp = continue(exp);
          switch (exp.term) {
          | ListLit((xs, _)) => {
              ...exp,
              term: ListLit((xs, draw_typ())),
            }
          | Cons(x, xs, _) => {
              ...exp,
              term: Cons(x, xs, draw_typ()),
            }
          | ListConcat(xs, ys, _) => {
              ...exp,
              term: ListConcat(xs, ys, draw_typ()),
            }
          /* Only list forms carry an unprinted element type. */
          | _ => exp
          };
        },
      e,
    );
  Printed.equal.exp(e, with_list_ty)
  && String.equal(
       QCheck_Util.show_core_exp(e),
       QCheck_Util.show_core_exp(with_list_ty),
     );
};

let normal_form_tests =
  QuickAndSlow.law(
    ~quick=normal_form_count,
    ~count=300,
    ~slow_cases=QCheck.pair(QCheck_Util.arb_exp_full(), QCheck.int),
    "the form of a term is a normal form",
    quick_exp(QCheck_Util.core_exps),
    ((e, seed)) =>
    is_normal_form(Exp(e)) && is_normal_form(with_shadowing(Exp(e), seed))
  )
  @ QuickAndSlow.law(
      ~quick=100,
      ~count=300,
      "an unprinted list element type changes neither form nor print",
      quick_exp(QCheck_Util.core_exps),
      ((e, seed)) => {
        let a = Language.TyVar.of_written("a");
        let wrapped =
          Language.Exp.fresh(
            TypFun(
              Language.TPat.fresh(Var(a)),
              Exp.tuple([
                Exp.list_lit(~ty=Language.Typ.unsettled, [e]),
                Exp.asc(Exp.int(1), Language.Typ.fresh(Var(a))),
              ]),
              None,
            ),
          );
        let shadowed =
          switch (with_shadowing(Exp(wrapped), seed)) {
          | Exp(e') => e'
          /* with_shadowing preserves the sort of its argument. */
          | _ => wrapped
          };
        list_type_is_unprinted(shadowed, seed);
      },
    )
  /* Shallow expressions seldom contain a compound pattern or type. */
  @ QuickAndSlow.law(
      ~quick=normal_form_count,
      ~count=500,
      "the forms of patterns and types are normal",
      quick_pat_typ(QCheck_Util.core_typs),
      ((p, t, seed)) => {
        let p =
          MenhirParser.Conversion.Pat.of_menhir_ast(p)
          |> Grammar.map_pat_annotation(_ => IdTagged.IdTag.fresh());
        List.for_all([Grammar.Pat(p), Grammar.Typ(t)], ~f=term =>
          is_normal_form(term) && is_normal_form(with_shadowing(term, seed))
        );
      },
    )
  @ QuickAndSlow.law(
      ~quick=300,
      ~count=1000,
      "the form of a type with shadowing is a normal form",
      QCheck.make(~print=Language.Typ.show, Test_Typ.gen_shadowing),
      ty =>
      is_normal_form(Typ(ty))
    );

/* Only the marker-aware reader turns every printed missing operator back
   into grout, including in source examples and after a fast parse declines. */
let read = text =>
  if (String.is_substring(text, ~substring=Token.concave_hole_marker)) {
    let z =
      Haz3lcore.MarkerParse.of_text(~root=Exp, text) |> Option.value_exn;
    Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  } else {
    AtOnce.exp(text);
  };

/* Renamed type variables print by names that tell them apart, so a term with
   them equals its print read back. */
let print_reads_back_test =
  QuickAndSlow.law(
    ~quick=90,
    ~count=300,
    "a type with shadowing equals its print read back",
    QCheck.make(~print=Language.Typ.show, Test_Typ.gen_shadowing),
    ty => {
      let e = Exp.asc(Exp.int(1), Language.Typ.replace_temp(ty));
      Printed.equal.exp(e, read(QCheck_Util.show_core_exp(e)));
    },
  );

/* The law of `Printed.equal`: two programs are equal exactly when their prints
   read back are syntactically equal.

   Parentheses and projectors print, but `Printed.equal` does not compare them,
   so they are overlooked here too, by `Equality` and with nothing rewritten.
   `syntactic` does not look at the token of a hole, which prints and is a part
   of the program, so that is compared beside it. So is the one that a hole's
   postfix `(…)` keeps: `1()` is one piece applied, `1` and `()` are two. */
module Law = {
  let overlooking_parens =
    Equality.equality({
      ...Equality.syntactic_settings,
      ignore_parens: true,
      ignore_projectors: true,
    });

  /* The token of each hole, in order: `??`, or the `===` of `1 === 2`, and that
     of each postfix `(…)` of a hole, whose parentheses `overlooking_parens`
     does not see: in a type hole `1(())` has a unit, `1()` has no argument. */
  let hole_tokens = (e: Language.Exp.t): list(option(string)) => {
    let tokens = ref([]);
    let hole = (ann: IdTagged.IdTag.t) => tokens := [ann.lexeme, ...tokens^];
    let postfix = (~parens, ann: IdTagged.IdTag.t) =>
      if (IdTagged.IdTag.is_hole_parens(ann)) {
        tokens := [Some(parens ? "(" : "()"), ...tokens^];
      } else if (Util.Id.is_nullary_ap_flag(ann.ids)) {
        tokens := [Some("()"), ...tokens^];
      };
    let _: Language.Exp.t =
      Language.Exp.map_term(
        ~f_exp=
          (continue, e) => {
            switch (e.term) {
            | EmptyHole
            | MultiHole(_) => hole(e.annotation)
            /* Of anything else only the postfix `(…)` is of interest. */
            | Parens(_) => postfix(~parens=true, e.annotation)
            | _ => postfix(~parens=false, e.annotation)
            };
            continue(e);
          },
        ~f_pat=
          (continue, p) => {
            switch (p.term) {
            | EmptyHole
            | MultiHole(_) => hole(p.annotation)
            /* As in an expression. */
            | Parens(_) => postfix(~parens=true, p.annotation)
            | _ => postfix(~parens=false, p.annotation)
            };
            continue(p);
          },
        ~f_typ=
          (continue, t) => {
            switch (t.term) {
            | Unknown(Hole(EmptyHole | MultiHole(_))) => hole(t.annotation)
            /* As in an expression. */
            | Parens(_) => postfix(~parens=true, t.annotation)
            | _ => postfix(~parens=false, t.annotation)
            };
            continue(t);
          },
        ~f_tpat=
          (continue, tp) => {
            switch (tp.term) {
            | EmptyHole
            | MultiHole(_) => hole(tp.annotation)
            /* As in an expression. */
            | Parens(_) => postfix(~parens=true, tp.annotation)
            | _ => postfix(~parens=false, tp.annotation)
            };
            continue(tp);
          },
        ~f_mod=
          (continue, m) => {
            switch (m.term) {
            | EmptyHole
            | MultiHole(_) => hole(m.annotation)
            | Invalid(_)
            | ModLet(_)
            | ModRenamed(_)
            | ModVal(_)
            | ModType(_)
            | ModExp(_)
            | ModuleMod(_) => ()
            };
            continue(m);
          },
        ~f_sig=
          (continue, s) => {
            switch (s.term) {
            | EmptyHole
            | SigHole(_)
            | MultiHole(_) => hole(s.annotation)
            | Invalid(_)
            | SigLet(_)
            | SigType(_)
            | SigModule(_) => ()
            };
            continue(s);
          },
        ~f_hyp=
          (continue, h) => {
            switch (h.term) {
            | EmptyHole
            | MultiHole(_) => hole(h.annotation)
            | Invalid(_)
            | Var(_) => ()
            };
            continue(h);
          },
        ~f_mpat=
          (continue, mp) => {
            switch (mp.term) {
            | EmptyHole
            | MultiHole(_) => hole(mp.annotation)
            | Arguments(_)
            | TypeParams(_)
            | Invalid(_)
            | Var(_)
            | Asc(_) => ()
            };
            continue(mp);
          },
        ~f_label=
          (continue, l) => {
            switch (l.term) {
            | EmptyHole
            | MultiHole(_) => hole(l.annotation)
            | Invalid(_)
            | Label(_)
            | ExplicitNonlabel => ()
            };
            continue(l);
          },
        e,
      );
    tokens^;
  };

  /* The print, with the hole between two terms side by side marked: with a
     space there, `x (1, 2)` would read as an application. */
  let show = (e: Language.Exp.t): string =>
    e
    |> Haz3lcore.ExpToSegment.exp_to_segment(
         ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
         ~settings=Haz3lcore.ExpToSegment.Settings.editable(~inline=true),
         _,
       )
    |> Haz3lcore.Printer.of_segment(
         ~holes="?",
         ~concave_holes=Token.concave_hole_marker,
         _,
       );

  let read_back = (e: Language.Exp.t): Language.Exp.t => read(show(e));

  /* Syntactic equality compares every sum entry in order, even repeated
     constructors. Only the hole tokens need a separate comparison. */
  let same_reading = (a, b) =>
    overlooking_parens.exp(a, b)
    && List.equal(
         Option.equal(String.equal),
         hole_tokens(a),
         hole_tokens(b),
       );

  /* Programs as lists of tokens, in a few names, with much that is malformed:
     an operator no sort has, an operator or a keyword of another sort, two
     terms side by side, an entry of a sum that is no constructor. */
  open QCheck.Gen;

  let one = tokens => map(t => [t], oneof_list(tokens));
  let between = (l, op, r) =>
    map3((l, op, r) => l @ op @ r, l, one(op), r);
  let parens = g => map(ts => ["("] @ ts @ [")"], g);
  let list_of = g => map(ts => ["["] @ ts @ ["]"], g);
  let case_start = (e, p) =>
    map2((x, pat) => ["case"] @ x @ ["|"] @ pat @ ["=>"], e, p);
  let case_of = (e, p) =>
    map2((start, b) => start @ b @ ["end"], case_start(e, p), e);
  let field = g =>
    map2(
      (l, ts) => [l, "="] @ ts,
      oneof_list(["a", "`a`", "_", "?", "1x"]),
      g,
    );
  let holes = ["?", "??", "?a", "1x"];
  let odd_ops = ["===", "%%", "th", "el"];

  /* An application where a type or a binder goes. It is none there, so a hole
     keeps it. */
  let applied = (~heads=["1", "1x", "2.5"], arg) =>
    map2(
      (f, arg) => [f] @ arg,
      oneof_list(heads),
      oneof([one(["()"]), parens(arg)]),
    );

  let rec exp = n =>
    if (n <= 0) {
      one(["1", "2.5", "x", "fst", "A", "a", "true", "()", "_"] @ holes);
    } else {
      let e = exp(n / 2);
      let p = pat(n / 2);
      oneof_weighted([
        (2, exp(0)),
        (4, between(e, ["+", "-", "::", "==", ";"] @ odd_ops, e)),
        (2, between(e, [","], e)),
        (1, map2((@), e, e)),
        (1, map3((a, b, c) => a @ b @ c, e, e, e)),
        (1, map2((e, l) => e @ ["."] @ l, e, parens(e))),
        (1, map(ts => ["-"] @ ts, e)),
        (2, parens(e)),
        (2, parens(field(e))),
        (2, parens(between(field(e), [","], e))),
        (1, list_of(e)),
        (1, map(ts => ["{"] @ ts @ ["}"], one(holes))),
        (2, map2((f, x) => f @ ["("] @ x @ [")"], e, e)),
        /* A `_` is a slot of the call, and one in parentheses is not. */
        (
          1,
          {
            let slot = one(["_", "1"]);
            let argument = oneof([slot, parens(slot)]);
            map2(
              (f, args) => f @ ["("] @ args @ [")"],
              exp(0),
              between(argument, [","], argument),
            );
          },
        ),
        (4, map2((p, e) => ["fun"] @ p @ ["->"] @ e, p, e)),
        (
          3,
          map3(
            (p, d, e) => ["let"] @ p @ ["="] @ d @ ["in"] @ e,
            p,
            e,
            e,
          ),
        ),
        (1, case_of(e, p)),
        (3, map2((e, t) => e @ [":"] @ t, e, typ(n / 2))),
        (1, map2((e, t) => e @ [":"] @ t, e, applied(e))),
        (
          1,
          map2(
            (mp, body) => ["module"] @ mp @ ["=", "1", "in"] @ body,
            oneof([applied(~heads=["M", "N"], exp(0)), one(holes)]),
            e,
          ),
        ),
        (
          1,
          map2(
            (tp, e) => ["type"] @ tp @ ["=", "Int", "in"] @ e,
            applied(typ(n / 2)),
            e,
          ),
        ),
        (
          1,
          map2(
            (t, e) => ["type", "a", "="] @ t @ ["in"] @ e,
            typ(n / 2),
            e,
          ),
        ),
      ]);
    }
  and pat = n =>
    if (n <= 0) {
      one(["x", "a", "_", "1", "A"] @ holes);
    } else {
      let p = pat(n / 2);
      oneof_weighted([
        (2, pat(0)),
        (3, between(p, ["+", "::", ","] @ odd_ops, p)),
        (2, map(ts => ["-"] @ ts, p)),
        (1, map2((p, t) => p @ [":"] @ t, p, applied(typ(n / 2)))),
        (1, parens(p)),
        (1, parens(field(p))),
        (1, list_of(p)),
        (4, map2((p, t) => p @ [":"] @ t, p, typ(n / 2))),
      ]);
    }
  and typ = n =>
    if (n <= 0) {
      one(["Int", "a", "A", "()"] @ holes);
    } else {
      let t = typ(n / 2);
      let entry =
        oneof([
          t,
          one(["A", "a"]),
          parens(one(["A", "a"])),
          parens(one(["A", "a"])),
          map(ts => ["A", "("] @ ts @ [")"], t),
        ]);
      oneof_weighted([
        (2, typ(0)),
        (2, between(t, ["->", ","] @ odd_ops, t)),
        (1, parens(t)),
        (1, parens(field(t))),
        (1, list_of(t)),
        (1, map(ts => ["{"] @ ts @ ["}"], one(holes))),
        (4, parens(map(ts => ["+"] @ ts, entry))),
        (2, parens(between(entry, ["+"], entry))),
        (1, map(ts => ["poly", "a", "->"] @ ts, t)),
        (1, map(ts => ["poly", "a", "->"] @ ts, applied(t))),
        (1, map(ts => ["rec", "a", "->"] @ ts, t)),
        (
          1,
          map2(
            (tp, ts) => ["poly"] @ tp @ ["->"] @ ts,
            applied(typ(n / 2)),
            t,
          ),
        ),
      ]);
    };

  /* Stop just before the closer, then start another expression on the
     next line. A random cut alone rarely leaves a whole rule behind. */
  let unfinished_start = (~outer="", e, p) => {
    let delimiters =
      List.filter(["(", "[", "{"], ~f=t => !String.equal(t, outer));
    oneof([
      one(delimiters),
      case_start(e, p),
      map(x => ["if"] @ x @ ["then"], e),
      map(pat => ["let"] @ pat @ ["="], p),
      one(["test", "fun"]),
    ]);
  };

  let unfinished = n => {
    let e = exp(n);
    let* start = unfinished_start(e, pat(n));
    let* body = e;
    let+ next = e;
    (start @ body, next);
  };

  /* A small change to a program, which may or may not show once it is read. */
  type change =
    | Drop(int)
    | Replace(int, string)
    | Insert(int, string)
    | Wrap(int, int)
    /* Takes the parentheses off one of the tokens that stand alone in them. */
    | Unwrap(int);

  let change = {
    let token =
      oneof_list(
        ["1", "x", "a", "A", "Int", "+", "-", ",", "->", ":", "=", "(", ")"]
        @ holes
        @ odd_ops,
      );
    let place = int_bound(1000);
    oneof_weighted([
      (2, map(i => Drop(i), place)),
      (3, map2((i, t) => Replace(i, t), place, token)),
      (1, map2((i, t) => Insert(i, t), place, token)),
      (3, map2((i, n) => Wrap(i, n), place, int_range(1, 3))),
      (3, map(i => Unwrap(i), place)),
    ]);
  };

  let apply = (tokens: list(string), change: change): list(string) => {
    let split = i => List.split_n(tokens, i mod (List.length(tokens) + 1));
    switch (change) {
    | Drop(i) =>
      let (before, after) = split(i);
      before @ List.drop(after, 1);
    | Replace(i, t) =>
      let (before, after) = split(i);
      before @ [t] @ List.drop(after, 1);
    | Insert(i, t) =>
      let (before, after) = split(i);
      before @ [t] @ after;
    | Wrap(i, n) =>
      let (before, after) = split(i);
      let (inside, after) = List.split_n(after, n);
      before @ ["("] @ inside @ [")"] @ after;
    | Unwrap(i) =>
      let is_alone = j =>
        switch (List.sub(tokens, ~pos=j, ~len=3)) {
        | ["(", _, ")"] => true
        | _ => false
        };
      let places =
        List.range(0, List.length(tokens) - 2) |> List.filter(~f=is_alone);
      switch (places) {
      | [] => tokens
      | [_, ..._] =>
        let j = List.nth_exn(places, i mod List.length(places));
        List.filteri(tokens, ~f=(k, _) => k != j && k != j + 2);
      };
    };
  };

  /* The postfix `(…)`s of holes as pieces of their own, as when evaluation puts
     a unit for the `x` of `w x`. */
  let side_by_side =
    Grammar.map_exp_annotation((ann: IdTagged.IdTag.t) =>
      IdTagged.IdTag.is_hole_parens(ann)
        ? {
          ...ann,
          lexeme: None,
        }
        : ann
    );

  /* The program in forms that no text reads as, but that elaboration or
     evaluation makes. Each form is taken or not by the toss of a coin; the
     seed 0 takes none. */
  let disguise = (seed: int, e: Language.Exp.t): Language.Exp.t => {
    let rand = Stdlib.Random.State.make([|seed|]);
    let coin = () => seed != 0 && Stdlib.Random.State.bool(rand);
    Language.Exp.map_term(
      ~f_exp=
        (continue, e) => {
          let e = continue(e);
          let rewrap = (term: Language.Exp.term): Language.Exp.t => {
            ...e,
            term,
          };
          switch (e.term) {
          | _ when !coin() => e
          | Atom(Int(n)) => rewrap(Atom(Nat(n)))
          | Var(x) => rewrap(BuiltinFun(x))
          | Constructor(c, _) =>
            rewrap(Constructor(c, Some(Some(Typ.int()))))
          | Tuple([Labeled(_, { term: ExplicitNonlabel, _ }, v)]) => {
              ...e,
              term: Tuple([Unlabeled(v)]),
            }
          | Fun({ term: Asc(p, t), _ }, body, None, _) =>
            rewrap(Fun(p, body, Some(t), Some("f")))
          | Fun(p, body, None, _) =>
            rewrap(Fun(p, body, Some(Typ.int()), None))
          /* No other form is changed. */
          | _ => e
          };
        },
      ~f_pat=
        (continue, p) => {
          let p = continue(p);
          switch (p.term) {
          | _ when !coin() => p
          | Tuple([Labeled(_, { term: ExplicitNonlabel, _ }, v)]) => {
              ...p,
              term: Tuple([Unlabeled(v)]),
            }
          | Constructor(c, _) => {
              ...p,
              term: Constructor(c, Some(Some(Typ.int()))),
            }
          /* No other form is changed. */
          | _ => p
          };
        },
      ~f_typ=
        (continue, t) => {
          /* What is in a malformed type does not always read back as it would
             elsewhere: a function with the type of its argument does not.
             Evaluation can put one there, as it substitutes in the expressions
             in a type, so the law does not cover all that it makes. */
          let t =
            switch (t.term) {
            | Unknown(Hole(MultiHole(_))) => t
            /* Any other form, a new one too, can hold types to disguise. */
            | _ => continue(t)
            };
          switch (t.term) {
          | _ when !coin() => t
          | Unknown(Hole(EmptyHole)) => Typ.unknown(Internal)
          | Prod([Labeled(_, { term: ExplicitNonlabel, _ }, v)]) => {
              ...t,
              term: Prod([Unlabeled(v)]),
            }
          | Sum(variants) => {
              ...t,
              term:
                Sum(
                  List.map(variants, ~f=v =>
                    switch (v) {
                    | Variant(c, _, None) =>
                      ConstructorMap.BadEntry(Typ.var(c))
                    | Variant(_, _, Some(_))
                    | BadEntry(_) => v
                    }
                  ),
                ),
            }
          /* No other form is changed. */
          | _ => t
          };
        },
      e,
    );
  };

  /* The program without the parentheses that group its expressions and
     patterns, as evaluation leaves it: the printer has to find where they
     belong. Where they group nothing, round one token, they stay: in a pattern
     `-(1)` is no literal, and the `(a)` of `[1] + (a)` says that it is one of
     the pattern's. So do those in a type, its binder or a label: `(a)` is no
     constructor of a sum, and `x.(a)` has no label. */
  let ungrouped =
    Language.Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (continue(e)) {
          | {
              term:
                Parens({
                  term:
                    Deferral(_) | Var(_) | Atom(_) | Constructor(_) |
                    Invalid(_) |
                    EmptyHole |
                    MultiHole([_]),
                  _,
                }),
              _,
            } as e => e
          | { term: Parens(inner), annotation }
              when !IdTagged.IdTag.is_hole_parens(annotation) => inner
          | e => e
          },
      ~f_pat=
        (continue, p) =>
          switch (continue(p)) {
          | {
              term:
                Parens(
                  {
                    term:
                      Cons(_) | Asc(_) | Tuple([_, ..._]) |
                      MultiHole([_, _, ..._]),
                    _,
                  } as inner,
                ),
              annotation,
            }
              when !IdTagged.IdTag.is_hole_parens(annotation) => inner
          | p => p
          },
      ~f_typ=(_, t) => t,
      ~f_tpat=(_, tp) => tp,
      ~f_label=(_, l) => l,
    );

  type case = {
    tokens: list(string),
    changes: list(change),
    seeds: (int, int),
  };

  let texts = ({ tokens, changes, _ }) => (
    String.concat(~sep=" ", tokens),
    String.concat(~sep=" ", List.fold(changes, ~init=tokens, ~f=apply)),
  );

  let without_marks_of_unfinished =
    Grammar.map_exp_annotation((ann: IdTagged.IdTag.t) =>
      {
        ...ann,
        incomplete: [],
      }
    );

  let program = (text: string): Language.Exp.t =>
    read(text) |> without_marks_of_unfinished;

  type drawn = {
    /* finished, with every piece where it belongs: its print is promised */
    in_place: bool,
    /* Of any other, the laws leave out one with two forms that lack a
       delimiter. */
    one_lacking: bool,
    program: Language.Exp.t,
  };
  let drawn = (text): drawn => {
    let (e, seg) = AtOnce.exp_and_segment(text);
    {
      in_place: ReadBack.is_in_place(e),
      one_lacking: EditingPrelude.one_form_lacks_a_delimiter_at_most(seg),
      program: without_marks_of_unfinished(e),
    };
  };

  let print = case => {
    let (text_a, text_b) = texts(case);
    Printf.sprintf(
      "%s\n%s\nseeds %d, %d",
      text_a,
      text_b,
      fst(case.seeds),
      snd(case.seeds),
    );
  };

  /* THE PROPERTIES */

  let print_and_read = (e: Language.Exp.t): (string, Language.Exp.t) => {
    let text = show(e);
    (text, read(text));
  };

  /* The first print of a program reads back as that program. */
  let reads_back = (~read=?, e) =>
    Printed.equal.exp(
      e,
      switch (read) {
      | Some(r) => r
      | None => read_back(e)
      },
    );

  /* What the first print of a program reads back as prints as the same text. */
  let prints_alike_again = (~printed, _e) => {
    let (text, r) = printed;
    String.equal(text, show(r));
  };

  let same_read_back = (a, b) => same_reading(read_back(a), read_back(b));

  /* Two programs are equal exactly when what their prints read back as is the
     same, parentheses that group overlooked. */
  let equal_as_their_prints = (~read_a, a, b) =>
    Bool.equal(
      Printed.equal.exp(a, b),
      same_reading(read_a, read_back(b)),
    );

  /* A call in a hole and its two pieces side by side are two programs with two
     prints. */
  let a_call_is_no_two_pieces = e => {
    let apart = side_by_side(e);
    !Printed.equal.exp(e, apart) && !String.equal(show(e), show(apart));
  };

  /* Fails with the name of the property and what the programs print as. */
  let must = (name, property, programs) =>
    property
    || QCheck.Test.fail_reportf(
         "not true: %s\n%s",
         name,
         List.map(programs, ~f=e =>
           "prints:\n"
           ++ show(e)
           ++ "\nread back and printed:\n"
           ++ show(read_back(e))
         )
         |> String.concat(~sep="\n"),
       );

  /* THE KNOWN EXCEPTIONS: the text comes back, and in the program a piece has
     another sort; with a call or a body in a type not always the text does either.
     Each has an example in known_open_tests. */

  let is_nonempty_postfix = (piece: Any.t): bool =>
    switch (piece) {
    | Exp({ term: Parens(_), annotation })
    | Pat({ term: Parens(_), annotation })
    | Typ({ term: Parens(_), annotation })
    | TPat({ term: Parens(_), annotation }) =>
      IdTagged.IdTag.is_hole_parens(annotation)
    /* Empty `()` now reads back as a type call (Form.ApEmpty), and no other
       sort or term form carries postfix hole parentheses. */
    | _ => false
    };

  /* Whether some hole of the program has these pieces, joined by this token. */
  let some_hole =
      (e: Language.Exp.t, holds: (option(string), list(Any.t)) => bool)
      : bool => {
    let found = ref(false);
    let hole = (ann: IdTagged.IdTag.t, pieces) =>
      if (holds(ann.lexeme, pieces)) {
        found := true;
      };
    let _: Language.Exp.t =
      Language.Exp.map_term(
        ~f_exp=
          (continue, e) => {
            switch (e.term) {
            | MultiHole(pieces) => hole(e.annotation, pieces)
            /* No other form has pieces. */
            | _ => ()
            };
            continue(e);
          },
        ~f_pat=
          (continue, p) => {
            switch (p.term) {
            | MultiHole(pieces) => hole(p.annotation, pieces)
            /* As in an expression. */
            | _ => ()
            };
            continue(p);
          },
        ~f_typ=
          (continue, t) => {
            switch (t.term) {
            | Unknown(Hole(MultiHole(pieces))) =>
              hole(t.annotation, pieces)
            /* As in an expression. */
            | _ => ()
            };
            continue(t);
          },
        e,
      );
    found^;
  };

  /* What ends in an ascription, or a hole, with another piece after it.
     Parentheses can make one operand of a call out of two pieces. */
  let rec ends_in_ascription = (e: Language.Exp.t): bool =>
    switch (e.term) {
    | Asc(_)
    | MultiHole(_) => true
    | BinOp(_, _, e)
    | Cons(_, e, _)
    | UnOp(_, e) => ends_in_ascription(e)
    /* Of the others some end in one, too, but none was seen to need it. */
    | _ => false
    };
  let hole_groups_before_piece = (pieces: list(Language.Any.t)): bool =>
    switch (List.drop_last(pieces)) {
    | None => false
    | Some(before) =>
      List.exists(before, ~f=piece =>
        switch (piece) {
        | Exp(e) => ends_in_ascription(e)
        | Pat({ term: Asc(_) | MultiHole(_), _ }) => true
        /* A hole that ends in such a piece, as in `) - : () th` */
        | Typ({ term: Unknown(Hole(MultiHole(pieces))), _ }) =>
          switch (List.last(pieces)) {
          | Some(Exp(e)) => ends_in_ascription(e)
          /* Any other last piece keeps its sort in parentheses. */
          | _ => false
          }
        /* Any other piece keeps its sort in parentheses. */
        | _ => false
        }
      )
    };
  let groups_before_a_piece = e =>
    some_hole(e, (_, pieces) => hole_groups_before_piece(pieces));

  /* Whether some expression in a type is one of these. */
  let in_a_type = (e: Language.Exp.t, holds: Language.Exp.t => bool): bool => {
    let found = ref(false);
    let in_type = ref(false);
    let _: Language.Exp.t =
      Language.Exp.map_term(
        ~f_exp=
          (continue, e) => {
            if (in_type^ && holds(e)) {
              found := true;
            };
            continue(e);
          },
        ~f_typ=
          (continue, t) => {
            let outside = in_type^;
            in_type := true;
            let t = continue(t);
            in_type := outside;
            t;
          },
        e,
      );
    found^;
  };

  /* An expression with a body in a type that prints in parentheses, which are
     read as a type's: `1 : (Int, let y = 1 in 1)`. */
  let has_a_body_in_a_type = e =>
    in_a_type(e, e =>
      switch (e.term) {
      | Let(_)
      | TyAlias(_)
      | ModuleExp(_) => true
      /* The generator draws no other form that ends in a body. */
      | _ => false
      }
    );

  /* A non-empty call in a type, in a piece that prints in parentheses, as in
     `1 : ? el 1 : 2 (- 1) x`, which prints as `1:? el(1:2(?-1)) ⧖x` and then
     `1:? el(1:2(? - (1))) ⧖x`: in a type's parentheses the minus is no sign.
     Empty `()` now keeps its text via Form.ApEmpty (though `(1:2())` still
     changes sort under `has_a_piece_in_a_type`). */
  let groups_a_call = e => {
    let has_call =
      in_a_type(e, e =>
        switch (e.term) {
        | Ap(Forward, _, { term: Tuple([]), _ }) => false
        | Ap(Forward, _, _) => true
        /* Nothing else is a call. */
        | _ => false
        }
      )
      || some_hole(e, (_, pieces) =>
           switch (List.last(pieces)) {
           | Some(piece) => is_nonempty_postfix(piece)
           | None => false
           }
         );
    has_call && groups_before_a_piece(e);
  };

  /* Any piece out of place in a type, such as the operands of an operator that
     Hazel lacks, `1 : ? %% x`. About one in seven of the longer programs has
     one. Nearly all of those read back, so they are drawn like the others, and
     only one that does not is excused. */
  let has_a_piece_in_a_type = e => !ReadBack.types_are_in_place(e);

  /* In a `let` in a type, as in a call, more than sorts can change: the
     parentheses round `fun y -> 1` in
     `1 : (Int, let x = 1 in 1 2, x :: fun y -> 1)` come with the second print. */
  let known_to_lose_text = e => groups_a_call(e) || has_a_body_in_a_type(e);

  let known_open = e =>
    has_a_body_in_a_type(e) || groups_a_call(e) || has_a_piece_in_a_type(e);

  /* Compare two terms everywhere outside the specific type or multihole that
     triggers `known_open`, so an exception never hides a fault elsewhere in
     the program. */
  let same_outside_known_open = (a: Language.Exp.t, b: Language.Exp.t): bool =>
    ReadBack.same_outside_excused(
      ~excused_exp=
        e =>
          switch (e.term) {
          | MultiHole(pieces) => hole_groups_before_piece(pieces)
          | _ => false
          },
      ~excused_pat=
        p =>
          switch (p.term) {
          | MultiHole(pieces) => hole_groups_before_piece(pieces)
          | _ => false
          },
      ~excused_typ=
        t =>
          !
            ReadBack.is_in_place(
              Language.Exp.fresh(Asc(Language.Exp.fresh(Tuple([])), t)),
            ),
      ~excused_tpat=
        tp =>
          switch (tp.term) {
          | MultiHole(pieces) => hole_groups_before_piece(pieces)
          | _ => false
          },
      ~excused_mpat=
        mp =>
          switch (mp.term) {
          | MultiHole(pieces) => hole_groups_before_piece(pieces)
          | _ => false
          },
      ~excused_mod=
        m =>
          switch (m.term) {
          | MultiHole(pieces) => hole_groups_before_piece(pieces)
          | _ => false
          },
      ~excused_sig=
        s =>
          switch (s.term) {
          | MultiHole(pieces) => hole_groups_before_piece(pieces)
          | _ => false
          },
      a,
      b,
    );

  let shrink = (case, yield) => {
    let (s1, s2) = case.seeds;
    QCheck.Shrink.list(case.changes, changes =>
      yield({
        ...case,
        changes,
      })
    );
    if (s1 != 0) {
      yield({
        ...case,
        seeds: (0, s2),
      });
    };
    if (s2 != 0) {
      yield({
        ...case,
        seeds: (s1, 0),
      });
    };
    QCheck.Shrink.list(case.tokens, tokens =>
      yield({
        ...case,
        tokens,
      })
    );
  };

  let gen = (~sizes) =>
    map3(
      (tokens, changes, seeds) =>
        {
          tokens,
          changes,
          seeds,
        },
      oneof_list(sizes) >>= exp,
      list_size(oneof_list([0, 1, 1, 2]), change),
      pair(int_bound(1000), int_bound(1000)),
    );

  /* Reading a malformed program takes long, and the more so the longer it is,
     so the quick tests have few and short ones. */
  let cases = sizes => QCheck.make(~print, ~shrink, gen(~sizes));

  let lacks_two = () =>
    QuickAndSlow.aim("left out: two forms that lack a delimiter");

  /* Each of the two laws is asked twice of the same draws: of programs in place,
     which draw anew and have no exceptions, and of malformed ones, held at one
     seed. */

  let kept_tests = (~in_place, name) => {
    let count = 1500;
    let compared = QuickAndSlow.aim(~minimum=count / 3, "compared");
    let excused =
      QuickAndSlow.aim(~maximum=20, "excused, with the same text");
    let lost = QuickAndSlow.aim(~maximum=10, "excused, with another text");
    let with_call = QuickAndSlow.aim(~minimum=150, "with a call in a hole");
    let left_out = lacks_two();
    QuickAndSlow.law(
      ~fixed=!in_place,
      ~quick=20,
      ~count,
      ~slow_cases=cases([1, 2, 3, 4, 4, 8]),
      ~aims=
        in_place
          ? [compared] : [compared, with_call, excused, lost, left_out],
      name,
      cases([1, 2]),
      case => {
        let first = drawn(fst(texts(case)));
        if (!Bool.equal(first.in_place, in_place)) {
          true;
        } else if (!first.one_lacking) {
          QuickAndSlow.reach(left_out);
          true;
        } else {
          let e = first.program;
          let made = disguise(fst(case.seeds), e);
          let bare = ungrouped(e);
          /* Only what does not hold is excused, and only of a known shape. */
          let or_excused = (holds, shape, aim, e) =>
            holds
            || !in_place
            && shape(e)
            && {
              QuickAndSlow.reach(aim);
              true;
            };
          let e_printed = print_and_read(e);
          let made_printed = print_and_read(made);
          let bare_printed = print_and_read(bare);
          let kept_text = (printed, e) =>
            or_excused(
              prints_alike_again(~printed, e),
              known_to_lose_text,
              lost,
              e,
            );
          let kept = (printed, e) =>
            or_excused(
              reads_back(~read=snd(printed), e),
              e =>
                known_open(e) && same_outside_known_open(e, snd(printed)),
              excused,
              e,
            );
          let has_call = !same_reading(e, side_by_side(e));
          QuickAndSlow.reach(compared);
          if (has_call) {
            QuickAndSlow.reach(with_call);
          };
          must("prints_alike_again", kept_text(e_printed, e), [e])
          && must(
               "prints_alike_again",
               kept_text(made_printed, made),
               [made],
             )
          && must("reads_back", kept(e_printed, e), [e])
          && must("reads_back", kept(made_printed, made), [made])
          && must(
               "prints_alike_again",
               kept_text(bare_printed, bare),
               [bare],
             )
          && must("reads_back", kept(bare_printed, bare), [bare])
          && must(
               "a_call_is_no_two_pieces",
               !has_call || a_call_is_no_two_pieces(e),
               [e, side_by_side(e)],
             );
        };
      },
    );
  };

  let equal_tests = (~in_place, name) => {
    let count = 1000;
    let changed =
      QuickAndSlow.aim(
        ~minimum=in_place ? 20 : 200,
        "of two different programs",
      );
    let compared =
      QuickAndSlow.aim(~minimum=in_place ? count / 8 : count / 2, "compared");
    let left_out = lacks_two();
    QuickAndSlow.law(
      ~fixed=!in_place,
      ~quick=10,
      ~count,
      ~slow_cases=cases([1, 2, 3, 4, 4, 8]),
      ~aims=in_place ? [compared, changed] : [compared, changed, left_out],
      name,
      cases([1, 2]),
      case => {
        let (a, b) = texts(case);
        let (a, b) = (drawn(a), drawn(b));
        if (!Bool.equal(a.in_place && b.in_place, in_place)) {
          true;
        } else if (!(a.one_lacking && b.one_lacking)) {
          QuickAndSlow.reach(left_out);
          true;
        } else {
          let a = disguise(fst(case.seeds), a.program);
          let b = disguise(snd(case.seeds), b.program);
          QuickAndSlow.reach(compared);
          if (!Printed.equal.exp(a, b)) {
            QuickAndSlow.reach(changed);
          };
          let printed = read_back(a);
          must(
            "equal_as_their_prints",
            equal_as_their_prints(~read_a=printed, a, b),
            [a, b],
          )
          /* And with its own print, but where that is known to be another
             program, which prints as the same text. */
          && (
            !in_place
            && !reads_back(~read=printed, a)
            && known_open(a)
            || must(
                 "equal_as_their_prints",
                 equal_as_their_prints(~read_a=printed, a, printed),
                 [a, printed],
               )
          );
        };
      },
    );
  };

  let tests =
    kept_tests(~in_place=true, "the first print of a program keeps it")
    @ kept_tests(
        ~in_place=false,
        "the first print of a malformed program keeps it",
      )
    @ equal_tests(
        ~in_place=true,
        "equal exactly when the prints read back are",
      )
    @ equal_tests(
        ~in_place=false,
        "malformed programs are equal exactly when the prints read back are",
      );
};

/* A module whose single item is `let <p> = 1`. */
let mod_with = p => Exp.module_([Mod.mod_let(p, Exp.int(1))]);

/* Semantic equality treats the sums in each pair as the same map. */
let law_tells_sums_apart =
  test_case("the law compares every entry of a sum", `Quick, () =>
    List.iter(
      [
        ("1 : (A + A(Int))", "1 : (A + A(Bool))"),
        ("1 : (+ A)", "1 : (A + A)"),
        ("1 : (A + B)", "1 : (B + A)"),
      ],
      ~f=((a, b)) =>
      check(
        bool,
        a ++ " and " ++ b,
        false,
        Law.same_reading(read(a), read(b)),
      )
    )
  );

/* Programs that their first print does not keep, with that print and what it
   prints as when it is read again. Whoever repairs one takes it out here, and
   its shape out of `Law.known_open`. */
let known_open_tests =
  List.map(
    [
      /* The reader would have to take an expression out of a type's
         parentheses, and no label may come from that. */
      (
        "1 : (Int, let y = 1 in 1)",
        "1:(Int, (let y = 1 in 1))",
        "1:(Int, (let y = 1 in 1))",
        Law.has_a_body_in_a_type,
      ),
      /* Types now have `Form.ApEmpty`, so `2()` stays a call and both prints
         match, but `(1:2())` is still read as a type's parentheses, turning
         the expression ascription `1:2()` into a type narrowing
         (`Path.Narrow`) and `x` into a type variable. */
      (
        "1 : ? el 1 : 2 () x",
        "1:? el(1:2()) ⧖x",
        "1:? el(1:2()) ⧖x",
        Law.has_a_piece_in_a_type,
      ),
      /* In a type's parentheses the minus of `2(- 1)` is no sign, so the text
         itself changes on the second print. */
      (
        "1 : ? el 1 : 2 (- 1) x",
        "1:? el(1:2(?-1)) ⧖x",
        "1:? el(1:2(? - (1))) ⧖x",
        Law.groups_a_call,
      ),
      /* `%%` is an operator that Hazel lacks. */
      (
        ": . ( -> ( _ , A ) ) %% fun A -> fst . ( x ) : ( + A )",
        "?:(? . (? -> (_, A)) %% fun A -> fst. (x):(+ A))",
        "?:(? . (? -> (_, A)) %% fun A -> fst. (x):(+ A))",
        Law.has_a_piece_in_a_type,
      ),
    ],
    ~f=((text, first, second, shape)) =>
    test_case(
      "known open: " ++ text,
      `Quick,
      () => {
        let e = Law.program(text);
        check(string, "first print", first, Law.show(e));
        check(string, "second print", second, Law.show(Law.read_back(e)));
        check(bool, "reads back", false, Law.reads_back(e));
        check(bool, "is of the shape excused", true, shape(e));
        check(
          bool,
          "unchanged outside excused part",
          true,
          Law.same_outside_known_open(e, Law.read_back(e)),
        );
      },
    )
  )
  @ [
    test_case(
      "known open still catches a change outside the excused part",
      `Quick,
      () => {
        let ok = Law.program("let x = 1 + 2 in (1 : (Int, let y = 1 in 1))");
        let bad = Law.program("let x = 1 * 2 in (1 : (Int, let y = 1 in 1))");
        check(
          bool,
          "unchanged sibling passes",
          true,
          Law.same_outside_known_open(ok, Law.read_back(ok)),
        );
        check(
          bool,
          "changed sibling outside excused type is caught",
          false,
          Law.same_outside_known_open(ok, Law.read_back(bad)),
        );
      },
    ),
  ];

/* The faults that the laws above found, and the reports before them: each
   print, and that it reads back. */
let first_print_tests =
  List.map(
    [
      /* The invalid piece after an ascription can be in the label
         of a type. Closing the ascription makes an expression of it. */
      ("1 : ? 1x ?a", "1:? ⧖1x ⧖?a"),
      (": A 1x =", "?:A ⧖1x = ?"),
      ("module M = : A 1x = in 0", "module M = ?:A ⧖1x = ? in 0"),
      /* Two prefix operators are no one operator. */
      ("let - - x = 1 in 1", "let - -x = 1 in 1"),
      ("let ! - x = 1 in 1", "let ! - x = 1 in 1"),
      /* The operand of a pattern's `!` is an expression, in parentheses too. */
      ("let ! ! ! x = 1 in 1", "let ! ! ! x = 1 in 1"),
      ("1 : 1x(1 A == fun a -> 1)", "1:1x(1 ⧖A == fun a -> 1)"),
      ("case 1 | - - x => 1 end", "case 1 | - -x => 1 end"),
      /* In parentheses a type has no empty call. */
      ("fun x : 1() -> 1", "fun x:1() -> 1"),
      ("let x : Int -> 1() = 1 in 1", "let x:Int -> 1() = 1 in 1"),
      ("module M : 1() = 1 in 1", "module M:1() = 1 in 1"),
      ("1 : poly a -> rec b -> 1()", "1:poly a -> rec b -> 1()"),
      ("(1 : poly a -> 1()) + 2", "(1:poly a -> 1()) + 2"),
      ("fun x : 1().a -> 1", "fun x:1().a -> 1"),
      /* A call whose `)` is still to be typed is the call that it will be, in a
         type as in an expression. */
      ("x ( a", "x(a)"),
      ("A : t ( a", "A:t(a)"),
      ("A : t ( a, b", "A:t(a, b)"),
      ("A : 1x ( ?", "A:1x(?)"),
      ("A : ( + A ) ( ( a )", "A:(+ A)((a))"),
      ("type t = t ( Int in 1", "type t = t(Int) in 1"),
      ("type t = + A ( Int in 1", "type t = + A(Int) in 1"),
      ("1 : 2().a(1)", "1:2().a(1)"),
      /* A `+` would end the type. */
      ("1 : u t(A + a)", "1:u t(A + a)"),
      ("1 : u t(() + )", "1:u t(() + ?)"),
      /* A literal is no type, so it needs no parentheses before it. */
      ("1 : poly a -> 1 : A 2", "1:poly a -> 1:A ⧖2"),
      /* A type with no piece of another sort has the parentheses as before. */
      ("1 : poly a -> a", "1:(poly a -> a)"),
      /* A type binder keeps its brackets. */
      ("type [Int] = Int in 1", "type [Int] = Int in 1"),
      ("type t([a, b]) = Int in 1", "type t([a, b]) = Int in 1"),
      /* An operator between an expression and a type stays. */
      ("1 : Int === 1x %% A", "1:Int === 1x %% A"),
      /* The operator of a hole has the sort of the operand before it. */
      ("1 + a : () el 1 : Int", "1 + a:() el 1:Int"),
      /* A missing operand is read as the `?` that prints for it: at the sort
         around, but for a type that has ended. */
      ("1 : Int === - 2", "1:Int === ? - 2"),
      ("1 : 2 === ", "1:2 === ?"),
      ("fun x === -> 1", "fun x === ? -> 1"),
      ("fun === x -> 1", "fun ? === x -> 1"),
      ("type t === = Int in 1", "type t === ? = Int in 1"),
      /* There the `-` is a minus too, and not the start of `->`. */
      ("2 - 1 : ? el x", "2 - 1:? el x"),
      ("2 - 1 : ? el () : A", "2 - 1:? el():A"),
      ("1 : (1 + 1 : Int)", "1:(1 + 1:Int)"),
      ("fun x : a el a : A :: 1 -> 1", "fun x:a el a:A:: 1 -> 1"),
      ("fun x : + a : Int -> 1", "fun x: + a:Int -> 1"),
      /* A piece on its own has the parentheses of its hole, not two pairs. */
      ("fun (`a`=1) + [1] -> 1", "fun (`a`=1) + [1] -> 1"),
      /* A tuple is none without its parentheses, also as an expression that is
         a piece of a pattern or a type. */
      ("fun x === (a=1) -> 1", "fun x === (a=1) -> 1"),
      ("fun x === (a=1).a -> 1", "fun x === (a=1).a -> 1"),
      ("fun x + (a=1) : Int -> 1", "fun x + (a=1):Int -> 1"),
      ("fun x + (1, 2) : Int -> 1", "fun x + (1, 2):Int -> 1"),
      ("fun a a === (a=1) -> 1", "fun a ⧖a === (a=1) -> 1"),
      ("fun 1x ?? %% (?=_) -> 1", "fun 1x ⧖?? %% (?=_) -> 1"),
      ("type t === (_=a) = Int in 1", "type t === (_ = a) = Int in 1"),
      /* A hole ends as its last piece does: that takes the next entry or piece. */
      ("(1 let x = 1 in 1), 2", "((1 ⧖let x = 1 in 1), 2)"),
      ("fun (y + x : A) y -> 1", "fun (y + x:A) ⧖y -> 1"),
      ("1 ⧖(1 + x : A) ⧖y", "1 ⧖(1 + x:A) ⧖y"),
      /* The start of a keyword is no operator that a type ends before. */
      ("(1 : a) el - 2", "(1:a) el -2"),
    ],
    ~f=((text, printed)) =>
    test_case(
      "first print of " ++ text,
      `Quick,
      () => {
        let e = Law.program(text);
        List.iter(
          [("as read", e), ("ungrouped", Law.ungrouped(e))],
          ~f=((which, e)) => {
            check(string, which ++ ", print", printed, Law.show(e));
            check(bool, which ++ ", reads back", true, Law.reads_back(e));
          },
        );
      },
    )
  );

/* Evaluation leaves `(_=a)` as a tuple of one entry without a label, which only
   the `_ =` tells from `(a)`. */
let entries_in_a_binder =
  List.map(
    [
      "type [(_=a)] = Int in 1",
      "type [(_=a)] (?) = Int in 1",
      "type t([(_=a)], b) = Int in 1",
      "type t(([(_=a)])) = Int in 1",
      "1:(poly [(_=a)], b -> a)",
    ],
    ~f=text =>
    test_case(
      "an entry without a label in the binder of " ++ text,
      `Quick,
      () => {
        let found = ref(false);
        let e =
          Language.Exp.map_term(
            ~f_exp=
              (continue, e) =>
                switch (e.term) {
                | Tuple([Labeled(_, { term: ExplicitNonlabel, _ }, v)]) =>
                  found := true;
                  {
                    ...e,
                    term: Tuple([Unlabeled(v)]),
                  };
                | _ => continue(e)
                },
            Law.program(text),
          );
        check(bool, "has such an entry", true, found^);
        check(string, "print", text, Law.show(e));
        check(bool, "reads back", true, Law.reads_back(e));
      },
    )
  );

/* In a type hole the two postfixes must stay distinct. A module binder
   now accepts both spellings as a unit parameter, outside a hole. */
let law_tells_calls_apart =
  test_case(
    "a type hole keeps a unit argument distinct from a missing argument",
    `Quick,
    () => {
      let (empty, unit) = (read("?:1()"), read("?:1(())"));
      check(bool, "to the law", false, Law.same_reading(empty, unit));
      check(bool, "to the printer", false, Printed.equal.exp(empty, unit));
    },
  );

/* `M()` and `M(())` differ only in the parentheses of a call. */
let law_tells_unit_arguments_apart =
  test_case("the law tells a call with a unit from an empty one", `Quick, () => {
    List.iter(
      [
        "module M%s = 1 in 1",
        "{ module m%s = 1 }",
        "let f%s = 0 in f",
        "f%s",
        "1 : T%s",
        "type S = + A%s in 1",
      ],
      ~f=source => {
        let at = args =>
          read(
            String.substr_replace_all(source, ~pattern="%s", ~with_=args),
          );
        let (empty, unit) = (at("()"), at("(())"));
        check(
          bool,
          source ++ " to the law",
          false,
          Law.same_reading(empty, unit),
        );
        check(
          bool,
          source ++ " to the printer",
          false,
          Printed.equal.exp(empty, unit),
        );
        check(
          bool,
          source ++ " reads back",
          true,
          Law.reads_back(empty) && Law.reads_back(unit),
        );
      },
    )
  });

let unit_parameter_spellings =
  test_case("a module keeps the spelling of a unit parameter", `Quick, () =>
    List.iter(["module M() = 1 in 1", "module M(()) = 1 in 1"], ~f=text =>
      check(string, text, text, Law.show(read(text)))
    )
  );

let replace_all_ids_keeps_unit_spellings =
  test_case(
    "Exp.replace_all_ids keeps empty-call spellings across sorts", `Quick, () =>
    List.iter(
      [
        "f()",
        "fun C() -> 1",
        "fun x:T() -> x",
        "fun x:(+ A()) -> x",
        "module M() = 1 in 1",
      ],
      ~f=text => {
        let e = read(text);
        let refreshed = Language.Exp.replace_all_ids(e);
        check(string, text ++ " print", text, Law.show(refreshed));
        check(bool, text ++ " equal", true, Printed.equal.exp(e, refreshed));
        switch (e.term) {
        | Fun({ term: Asc(p, t), _ }, body, None, _) =>
          let d: Language.Exp.t = {
            ...e,
            term: Fun(p, body, Some(t), Some("f")),
          };
          check(string, text ++ " disguised print", text, Law.show(d));
          check(
            bool,
            text ++ " disguised reads back",
            true,
            Law.reads_back(d),
          );
          let temp_t = Language.Typ.all_ids_temp(t);
          check(
            bool,
            text ++ " all_ids_temp equal",
            true,
            Printed.equal.typ(t, temp_t),
          );
        /* Only function examples carry a parameter ascription to move into
           Fun's elaborated type slot. */
        | _ => ()
        };
      },
    )
  );

let law_tells_holes_apart =
  test_case(
    "the law compares the token of a hole wherever one can stand", `Quick, () =>
    List.iter(
      [
        ("{?}", "{??}"),
        ("{let ? = 1}", "{let ?? = 1}"),
        ("module ? = 1 in 1", "module ?? = 1 in 1"),
        ("theorem ? = true in 1", "theorem ?? = true in 1"),
        ("x : {?}", "x : {??}"),
        ("x : {module ? : Int}", "x : {module ?? : Int}"),
      ],
      ~f=((a, b)) => {
        let (e, e') = (read(a), read(b));
        check(bool, a ++ ", to the law", false, Law.same_reading(e, e'));
        check(
          bool,
          a ++ ", to the printer",
          false,
          Printed.equal.exp(e, e'),
        );
      },
    )
  );

/* With another slot, or an argument that is one, a call is another program. */
let slot_is_no_grouped_wildcard =
  test_case(
    "a `_` in parentheses is no slot of a call",
    `Quick,
    () => {
      List.iter(
        [
          ("f(_, (_))", "f(_, _)"),
          ("f((_), _)", "f(_, _)"),
          ("f(a=_, b=(_))", "f(a=_, b=_)"),
          ("f((_), 1)", "f(_, 1)"),
        ],
        ~f=((a, b)) => {
          let (e, e') = (read(a), read(b));
          check(bool, a ++ ", to the law", false, Law.same_reading(e, e'));
          check(
            bool,
            a ++ ", to the printer",
            false,
            Printed.equal.exp(e, e'),
          );
        },
      );
      let slot = n =>
        Exp.deferred_ap(Exp.var("f"), [Exp.deferral(n), Exp.int(1)]);
      check(
        bool,
        "the number that statics gives a slot",
        true,
        Printed.equal.exp(slot(InAp), slot(InApNth(0))),
      );
    },
  );

/* The pieces `1` and `()` of a label's hole, as one applied and as two. No
   program has them in a label, so they are a type's. */
let calls_in_a_label =
  test_case(
    "a call in a label's hole is no two pieces",
    `Quick,
    () => {
      let read_as = read("x : 1()");
      let call: Language.Exp.t =
        switch (read_as.term) {
        | Asc(x, { term: Unknown(Hole(MultiHole(pieces))), annotation }) => {
            ...read_as,
            term:
              Dot(
                x,
                {
                  term: MultiHole(pieces),
                  annotation,
                },
              ),
          }
        | _ => fail("a type `1()` is read as a hole")
        };
      let two = Law.side_by_side(call);
      check(
        bool,
        "prints alike",
        false,
        String.equal(Law.show(call), Law.show(two)),
      );
      check(bool, "equal", false, Printed.equal.exp(call, two));
    },
  );

/* In a malformed type, `?:(Int)` does not read as a pattern with its type, so
   the law leaves such types out (see `Law.disguise`). */
let law_disguises_no_malformed_type =
  test_case(
    "the law disguises nothing in a malformed type",
    `Quick,
    () => {
      let program = Law.program(": rec + fun");
      for (seed in 1 to 20) {
        let e = Law.disguise(seed, program);
        check(
          bool,
          Printf.sprintf("seed %d: %s", seed, Law.show(e)),
          true,
          Printed.equal.exp(e, Law.read_back(e)),
        );
      };
    },
  );

/* `?:1()` holds `1` applied to nothing, and with the mark gone the pieces `1`
   and `()`, as from `?:1 x` with a unit put for `x`. */
let postfix_unit_test =
  test_case("a postfix unit in a hole vs a piece of its own", `Quick, () =>
    List.iter(
      ["?:1()", "?:1(2)", "type 1() = Int in 1"],
      ~f=text => {
        let applied = read(text);
        let side_by_side = Law.side_by_side(applied);
        let prints = List.map([applied, side_by_side], ~f=Law.show);
        check(
          bool,
          "prints: " ++ String.concat(~sep=" and ", prints),
          false,
          List.all_equal(prints, ~equal=String.equal) |> Option.is_some,
        );
        check(bool, text, false, Printed.equal.exp(applied, side_by_side));
        check(
          bool,
          text ++ ", itself",
          true,
          Printed.equal.exp(applied, read(text)),
        );
      },
    )
  );

let tests = (
  "Printed",
  [
    test_case(
      "An annotation on an unfinished module name keeps its outer type",
      `Quick,
      () => {
        let outer = Language.Typ.fresh(Var(TyVar_Util.renamed("T", 1)));
        let inner = Mod.mod_type(TPat.var("T"), Typ.int());
        List.iter(
          [
            mp => Mod.module_mod(mp, Exp.module_([])),
            mp =>
              Mod.mod_exp(Exp.module_exp(mp, Exp.module_([]), Exp.int(1))),
          ],
          ~f=item => {
            let with_type = t =>
              Exp.module_([inner, item(MPat.asc(MPat.empty_hole(), t))]);
            let program = with_type(outer);
            let saved =
              Exp.ty_alias(
                TPat.var("T'"),
                Typ.var("T"),
                with_type(Typ.var("T'")),
              );
            check(
              bool,
              "outer T saved",
              true,
              Printed.equal.exp(program, saved),
            );
            check(
              bool,
              "one print settles the name",
              true,
              is_normal_form(Exp(program)),
            );
          },
        );
      },
    ),
    test_case(
      "Bad sum entries and a singleton tuple have normal forms",
      `Quick,
      () => {
        let fresh = Language.Typ.fresh;
        let a = Typ.var("A");
        let parens = t => fresh(Parens(t));
        let bad = t => Typ.sum([BadEntry(t)]);
        List.iter(
          [
            bad(parens(a)),
            bad(parens(Typ.int())),
            bad(fresh(TypParamAp(a, parens(parens(Typ.int()))))),
            fresh(Prod([Unlabeled(parens(Typ.int()))])),
          ],
          ~f=t =>
          check(bool, Language.Typ.show(t), true, is_normal_form(Typ(t)))
        );
      },
    ),
    test_case(
      "A changed type hole keeps adjacent missing operators", `Quick, () =>
      List.iter(
        ["1 2 3:??", "1 ? a:??"],
        ~f=text => {
          let original = Law.program(text);
          let changed = Law.disguise(253, original);
          check(
            bool,
            text,
            false,
            String.equal(Law.show(original), Law.show(changed)),
          );
          check(
            bool,
            text,
            true,
            Printed.equal.exp(changed, Law.read_back(changed)),
          );
        },
      )
    ),
    law_tells_sums_apart,
    law_tells_calls_apart,
    law_tells_unit_arguments_apart,
    unit_parameter_spellings,
    replace_all_ids_keeps_unit_spellings,
    law_tells_holes_apart,
    slot_is_no_grouped_wildcard,
    calls_in_a_label,
    postfix_unit_test,
    /* A stranded argument keeps its attachment in every sort that can
       supply parentheses, even inside a module binder. */
    test_case(
      "a postfix in a module binder stays attached",
      `Quick,
      () => {
        let ann = IdTagged.IdTag.hole_parens(Id.mk());
        List.iter(
          [
            Grammar.Exp(Exp.tuple(~ann, [])),
            Pat(Pat.tuple(~ann, [])),
            Typ(Typ.prod(~ann, [])),
            Exp(Exp.parens(~ann, Exp.var("x"))),
            Pat(Pat.parens(~ann, Pat.var("x"))),
            Typ(Typ.parens(~ann, Typ.var("x"))),
            TPat(TPat.parens(~ann, TPat.var("x"))),
          ],
          ~f=arg => {
            let binder = MPat.multi_hole([MPat(MPat.var("M")), arg]);
            let applied = Exp.module_exp(binder, Exp.int(1), Exp.int(2));
            let apart = Law.side_by_side(applied);
            let msg = Law.show(applied) ++ " vs " ++ Law.show(apart);
            check(bool, msg, false, Law.same_read_back(applied, apart));
            printing_keeps(msg, eq => eq.exp(applied, apart));
          },
        );
      },
    ),
    test_case(
      "a postfix among a module's or a signature's items stays attached",
      `Quick,
      () => {
        let ann = IdTagged.IdTag.hole_parens(Id.mk());
        let arg = Grammar.Exp(Exp.parens(~ann, Exp.int(1)));
        List.iter(
          [
            Exp.module_([Mod.multi_hole([Mod(Mod.invalid("x")), arg])]),
            Exp.asc(
              Exp.int(1),
              Language.Typ.fresh(
                Sig(Open([Sig.multi_hole([Sig(Sig.invalid("x")), arg])])),
              ),
            ),
          ],
          ~f=applied => {
            let apart = Law.side_by_side(applied);
            let msg = Law.show(applied) ++ " vs " ++ Law.show(apart);
            check(bool, msg, false, Law.same_read_back(applied, apart));
            printing_keeps(msg, eq => eq.exp(applied, apart));
          },
        );
        let rules = arg => Rul.rul_hole([Rul(Rul.rul_invalid("x")), arg]);
        let apart = Grammar.Exp(Exp.parens(Exp.int(1)));
        printing_keeps("the same in a rule", eq =>
          eq.rul(rules(arg), rules(apart))
        );
      },
    ),
    law_disguises_no_malformed_type,
    test_case(
      "Nat, SInt and Int literals and operators are equal",
      `Quick,
      () => {
        printing_loses("1 as a Nat ≈ 1 as an Int", eq =>
          eq.exp(Exp.nat(Bigint.of_int(1)), Exp.int(1))
        );
        printing_loses("1 as an SInt ≈ 1 as an Int", eq =>
          eq.exp(Exp.sint(1), Exp.int(1))
        );
        printing_loses("Nat + ≈ Int +", eq =>
          eq.exp(
            Exp.bin_op(Nat(Plus), Exp.nat(Bigint.of_int(1)), Exp.int(1)),
            Exp.bin_op(Int(Plus), Exp.int(1), Exp.int(1)),
          )
        );
        printing_loses("SInt - ≈ Int -", eq =>
          eq.exp(
            Exp.un_op(SInt(Minus), Exp.int(1)),
            Exp.un_op(Int(Minus), Exp.int(1)),
          )
        );
        printing_loses("SInt + ≈ Int +", eq =>
          eq.exp(
            Exp.bin_op(SInt(Plus), Exp.int(1), Exp.int(1)),
            Exp.bin_op(Int(Plus), Exp.int(1), Exp.int(1)),
          )
        );
        printing_loses("Nat - ≈ Int -", eq =>
          eq.exp(
            Exp.un_op(Nat(Minus), Exp.int(1)),
            Exp.un_op(Int(Minus), Exp.int(1)),
          )
        );
        printing_loses("pattern 1 as a Nat ≈ 1 as an Int", eq =>
          eq.pat(Pat.nat(Bigint.of_int(1)), Pat.int(1))
        );
      },
    ),
    test_case("a builtin equals the variable of its name", `Quick, () =>
      printing_loses("BuiltinFun(sin) ≈ sin", eq =>
        eq.exp(Exp.builtin_fun("sin"), Exp.var("sin"))
      )
    ),
    test_case(
      "a `_=` mark is lost alone in a tuple and nowhere else",
      `Quick,
      () => {
        let mark = Label.explicit_non_label;
        let exp = e => Exp.labeled'(mark(), e);
        let pat = p => Pat.labeled'(mark(), p);
        let typ = t => Typ.labeled'(mark(), t);
        let one = () => Exp.int(1);
        let two = () => Exp.int(2);
        let x = () => Pat.var("x");
        let y = () => Pat.var("y");
        printing_loses("(_=1) ≈ the one-tuple of 1", eq =>
          eq.exp(Exp.tuple_entries([exp(one())]), Exp.tuple([one()]))
        );
        printing_loses("pattern (_=x) ≈ the one-tuple of x", eq =>
          eq.pat(Pat.tuple_entries([pat(x())]), Pat.tuple([x()]))
        );
        printing_loses("type (_=Int) ≈ the one-tuple of Int", eq =>
          eq.typ(Typ.prod_entries([typ(Typ.int())]), Typ.prod([Typ.int()]))
        );
        printing_keeps("(_=1, 2) vs (1, 2)", eq =>
          eq.exp(
            Exp.tuple_entries([exp(one()), Unlabeled(two())]),
            Exp.tuple([one(), two()]),
          )
        );
        printing_keeps("f(_=1, 2) vs f(1, 2)", eq =>
          eq.exp(
            Exp.ap(
              Forward,
              Exp.var("f"),
              Exp.tuple_entries([exp(one()), Unlabeled(two())]),
            ),
            Exp.ap(Forward, Exp.var("f"), Exp.tuple([one(), two()])),
          )
        );
        printing_keeps("(_=1) vs 1", eq =>
          eq.exp(Exp.tuple_entries([exp(one())]), one())
        );
        printing_keeps("pattern (_=x, y) vs (x, y)", eq =>
          eq.pat(
            Pat.tuple_entries([pat(x()), Unlabeled(y())]),
            Pat.tuple([x(), y()]),
          )
        );
        printing_keeps("type (_=Int, Bool) vs (Int, Bool)", eq =>
          eq.typ(
            Typ.prod_entries([typ(Typ.int()), Unlabeled(Typ.bool())]),
            Typ.prod([Typ.int(), Typ.bool()]),
          )
        );
      },
    ),
    test_case(
      "a labeled entry of a larger tuple is not a one-tuple in it",
      `Quick,
      () => {
        let differ = (a, b) =>
          printing_keeps(a ++ " vs " ++ b, eq => eq.exp(read(a), read(b)));
        differ("((a=1), 2)", "(a=1, 2)");
        differ("f((a=1), _)", "f(a=1, _)");
        differ("fun ((a=x), y) -> 1", "fun (a=x, y) -> 1");
        differ("1 : ((a=Int), Bool)", "1 : (a=Int, Bool)");
        /* A list's elements are no tuple's, nor is an entry of an entry. */
        let same = (a, b) =>
          check(
            bool,
            a ++ " ≈ " ++ b,
            true,
            Printed.equal.exp(read(a), read(b)),
          );
        same("[a=1, 2]", "[(a=1), 2]");
        same("(b=a=1, 2)", "(b=(a=1), 2)");
      },
    ),
    test_case(
      "a label keeps its name and not its backticks",
      `Quick,
      () => {
        let same = (a, b) =>
          check(
            bool,
            a ++ " ≈ " ++ b,
            true,
            Printed.equal.exp(read(a), read(b)),
          );
        let differ = (a, b) =>
          printing_keeps(a ++ " vs " ++ b, eq => eq.exp(read(a), read(b)));
        same("(`a`=1, 2)", "(a=1, 2)");
        same("x.`a`", "x.a");
        same("fun (`a`=x, y) -> 1", "fun (a=x, y) -> 1");
        same("1 : (`a`=Int, Bool)", "1 : (a=Int, Bool)");
        let labels = ["a", "b", "_", "?", "??", "1x"];
        List.iter(
          [
            l => "(" ++ l ++ "=1, 2)",
            l => "fun (" ++ l ++ "=x, y) -> 1",
            l => "1 : (" ++ l ++ "=Int, Bool)",
          ],
          ~f=program =>
          List.iteri(labels, ~f=(i, a) =>
            List.iteri(labels, ~f=(j, b) =>
              if (i < j) {
                differ(program(a), program(b));
              }
            )
          )
        );
      },
    ),
    test_case(
      "an unknown type in parentheses is no bare one as a tuple's entry",
      `Quick,
      () => {
        /* Only the bare one leaves the label of its values open. */
        printing_keeps("(?, Int) vs ((?), Int)", eq =>
          eq.exp(read("1 : (?, Int)"), read("1 : ((?), Int)"))
        );
        printing_loses("((?), Int) ≈ (((?)), Int)", eq =>
          eq.exp(read("1 : ((?), Int)"), read("1 : (((?)), Int)"))
        );
        /* Alone in a tuple it has the mark `_=`, and so no open label. */
        printing_loses("(_=?) ≈ the one-tuple of ?", eq =>
          eq.typ(
            Typ.prod_entries([
              Typ.labeled'(
                Label.explicit_non_label(),
                Typ.unknown(Hole(EmptyHole)),
              ),
            ]),
            Typ.prod([Typ.unknown(Hole(EmptyHole))]),
          )
        );
      },
    ),
    test_case(
      "a hole keeps its contents",
      `Quick,
      () => {
        let holes = (msg, differ) => {
          differ(msg ++ " 1x vs 2y", `Invalid("1x"), `Invalid("2y"));
          differ(msg ++ " 1x vs a hole", `Invalid("1x"), `Empty);
          differ(msg ++ " 1 2 vs 3 4", `Multi([1, 2]), `Multi([3, 4]));
          differ(msg ++ " 1 2 vs 1 2 3", `Multi([1, 2]), `Multi([1, 2, 3]));
          differ(msg ++ " 1 2 vs a hole", `Multi([1, 2]), `Empty);
        };
        let exp =
          fun
          | `Invalid(s) => Exp.invalid(s)
          | `Empty => Exp.empty_hole()
          | `Multi(ns) => Exp.multi_hole(numbers(ns));
        let pat =
          fun
          | `Invalid(s) => Pat.invalid(s)
          | `Empty => Pat.empty_hole()
          | `Multi(ns) => Pat.multi_hole(numbers(ns));
        let typ =
          fun
          | `Invalid(s) => Typ.unknown(Hole(Invalid(s)))
          | `Empty => Typ.unknown(Hole(EmptyHole))
          | `Multi(ns) => Typ.unknown(Hole(MultiHole(numbers(ns))));
        let tpat =
          fun
          | `Invalid(s) => TPat.invalid(s)
          | `Empty => TPat.empty_hole()
          | `Multi(ns) => TPat.multi_hole(numbers(ns));
        holes("expression", (msg, a, b) =>
          printing_keeps(msg, eq => eq.exp(exp(a), exp(b)))
        );
        holes("pattern", (msg, a, b) =>
          printing_keeps(msg, eq => eq.pat(pat(a), pat(b)))
        );
        holes("type", (msg, a, b) =>
          printing_keeps(msg, eq => eq.typ(typ(a), typ(b)))
        );
        holes("type pattern", (msg, a, b) =>
          printing_keeps(msg, eq => eq.tpat(tpat(a), tpat(b)))
        );
        printing_loses("what printing loses inside a hole", eq =>
          eq.exp(
            Exp.multi_hole([Exp(Exp.parens(Exp.int(1)))]),
            Exp.multi_hole([Exp(Exp.int(1))]),
          )
        );
      },
    ),
    test_case(
      "a hole keeps the operator between its pieces",
      `Quick,
      () => {
        printing_keeps("1 === 2 vs 1 %% 2", eq =>
          eq.exp(read("1 === 2"), read("1 %% 2"))
        );
        check(
          bool,
          "1 === 2 is itself",
          true,
          Printed.equal.exp(read("1 === 2"), read("1 === 2")),
        );
        /* A keyword, or the start of one, joins pieces as an operator does. */
        let joined = [
          "1 2",
          "1 === 2",
          "1 e 2",
          "1 th 2",
          "1 el 2",
          "1 in 2",
          "1 then 2",
          "1 end 2",
        ];
        List.iteri(joined, ~f=(i, a) =>
          List.iteri(joined, ~f=(j, b) =>
            check(
              bool,
              a ++ " vs " ++ b,
              Int.equal(i, j),
              Printed.equal.exp(read(a), read(b)),
            )
          )
        );
        printing_keeps("pattern x th y vs x el y", eq =>
          eq.exp(read("let x th y = 1 in 2"), read("let x el y = 1 in 2"))
        );
        printing_keeps("type Int th Int vs Int el Int", eq =>
          eq.exp(
            read("let x : Int th Int = 1 in 2"),
            read("let x : Int el Int = 1 in 2"),
          )
        );
      },
    ),
    test_case(
      "a hole to be filled by a model is no plain hole",
      `Quick,
      () => {
        let holes = ["?", "??", "?a"];
        let differ = (sort, program) =>
          List.iteri(holes, ~f=(i, a) =>
            List.iteri(holes, ~f=(j, b) =>
              check(
                bool,
                Printf.sprintf("%s %s vs %s", sort, a, b),
                Int.equal(i, j),
                Printed.equal.exp(read(program(a)), read(program(b))),
              )
            )
          );
        differ("expression", hole => hole);
        differ("pattern", hole => "fun " ++ hole ++ " -> 1");
        differ("type", hole => "1 : " ++ hole);
        differ("type pattern", hole => "type " ++ hole ++ " = Int in 1");
      },
    ),
    test_case(
      "the kinds of unknown type that print as ? are equal",
      `Quick,
      () => {
        let equal = (msg, a, b) =>
          printing_loses(msg, eq => eq.typ(Typ.unknown(a), Typ.unknown(b)));
        equal("internal ≈ ?", Internal, Hole(EmptyHole));
        equal("switch ≈ ?", SynSwitch, Hole(EmptyHole));
        equal("internal ≈ switch", Internal, SynSwitch);
      },
    ),
    test_case(
      "a sum type keeps its constructors' order and repeats",
      `Quick,
      () => {
        let variant = (~of_=?, c) =>
          ConstructorMap.Variant(c, ConstructorMap.empty_variant_ann, of_);
        let differ = (msg, a, b) =>
          printing_keeps(msg, eq => eq.typ(Typ.sum(a), Typ.sum(b)));
        let a_int = () => variant("A", ~of_=Typ.int());
        let a_bool = () => variant("A", ~of_=Typ.bool());
        differ(
          "A + B vs B + A",
          [variant("A"), variant("B")],
          [variant("B"), variant("A")],
        );
        differ(
          "A + A vs + A",
          [variant("A"), variant("A")],
          [variant("A")],
        );
        differ(
          "A(Int) + A(Bool) vs + A(Int)",
          [a_int(), a_bool()],
          [a_int()],
        );
        differ(
          "A(Int) + A(Bool) vs A(Int) + A(Int)",
          [a_int(), a_bool()],
          [a_int(), a_int()],
        );
        differ(
          "bad entries Int + Bool vs Bool + Int",
          [BadEntry(Typ.int()), BadEntry(Typ.bool())],
          [BadEntry(Typ.bool()), BadEntry(Typ.int())],
        );
        printing_keeps("the same inside an expression and a pattern", eq => {
          let e = (a, b) =>
            Exp.let_(
              Pat.asc(Pat.var("x"), Typ.sum([variant(a), variant(b)])),
              Exp.int(1),
              Exp.var("x"),
            );
          eq.exp(e("A", "B"), e("B", "A"));
        });
        check(
          bool,
          "A(Int) + A(Bool) is itself",
          true,
          Printed.equal.typ(
            Typ.sum([a_int(), a_bool()]),
            Typ.sum([a_int(), a_bool()]),
          ),
        );
      },
    ),
    test_case(
      "a function's argument type is its pattern's ascription",
      `Quick,
      () => {
        let typed = () =>
          Exp.fn(Pat.var("x"), Exp.var("x"), Some(Typ.int()), Some("f"));
        printing_loses("a typed function ≈ fun x : Int -> x", eq =>
          eq.exp(
            typed(),
            Exp.fn(
              Pat.asc(Pat.var("x"), Typ.int()),
              Exp.var("x"),
              None,
              None,
            ),
          )
        );
        /* The operator is the pattern's, and not the ascription's. */
        List.iter(["x + y", "-x", "x === y", "x th y"], ~f=text =>
          switch (read("fun " ++ text ++ " -> 1").term) {
          | Fun(p, body, None, None) =>
            printing_loses("a typed function of " ++ text, eq =>
              eq.exp(
                Exp.fn(p, body, Some(Typ.int()), None),
                Exp.fn(Pat.asc(p, Typ.int()), body, None, None),
              )
            )
          | _ => Alcotest.fail("not a function: " ++ text)
          }
        );
        /* In parentheses too the type prints. */
        let applied = Exp.ap(Forward, Exp.parens(typed()), Exp.int(1));
        printing_loses("a typed function in parentheses, its own print", eq =>
          eq.exp(applied, read(QCheck_Util.show_core_exp(applied)))
        );
        printing_keeps("a typed function vs fun x -> x", eq =>
          eq.exp(typed(), Exp.fn(Pat.var("x"), Exp.var("x"), None, None))
        );
      },
    ),
    test_case(
      "what a print never shows is lost",
      `Quick,
      () => {
        let fold: Grammar.projector_data = {
          kind: Fold,
          model: "",
        };
        let one = () => Exp.int(1);
        let wrapped = (msg, term) =>
          printing_loses(msg, eq => eq.exp(Language.Exp.fresh(term), one()));
        wrapped("a projector", Projector(fold, one()));
        wrapped("a dynamic error", DynamicErrorHole(one(), DivideByZero));
        wrapped("a closure", Closure(Environment.empty, one()));
        wrapped("a residue", Filter(Residue(0, (Step, One)), one()));
        printing_loses("a projector on a pattern", eq =>
          eq.pat(
            Language.Pat.fresh(Projector(fold, Pat.var("x"))),
            Pat.var("x"),
          )
        );
        printing_loses("a projector on a type", eq =>
          eq.typ(Language.Typ.fresh(Projector(fold, Typ.int())), Typ.int())
        );
        printing_loses("a constructor's type", eq =>
          eq.exp(
            Exp.constructor("A", Some(Some(Typ.int()))),
            Exp.constructor("A", None),
          )
        );
        printing_loses("a constructor pattern's type", eq =>
          eq.pat(
            Pat.constructor("A", Some(Some(Typ.int()))),
            Pat.constructor("A", None),
          )
        );
        /* A list carries its element type in addition to any written cast. */
        List.iter(
          [
            "[1]",
            "1 :: []",
            "[1] @ [2]",
            "typfun a -> let x : a = ? in typfun a -> ([x], (1 : a))",
            "typfun a -> let x : a = ? in typfun a -> (x :: [], (1 : a))",
            "typfun a -> let x : a = ? in typfun a -> ([x] @ [x], (1 : a))",
          ],
          ~f=src => {
            let written = read(src);
            let (_, elab) = StandaloneProgram.statics_and_elab(written);
            check(bool, src, true, Printed.equal.exp(elab, written));
            check(
              string,
              src ++ " prints identically",
              QCheck_Util.show_core_exp(written),
              QCheck_Util.show_core_exp(elab),
            );
          },
        );
        printing_keeps("a cast on the list", eq =>
          eq.exp(read("[1] : [Int]"), read("[1]"))
        );
        let typfun = (tp, name) =>
          Language.Exp.fresh(TypFun(TPat.var(tp), one(), name));
        /* `syntactic` overlooks these two as well. */
        let lost = (msg, a, b) =>
          check(bool, msg, true, Printed.equal.exp(a, b));
        lost(
          "a type function's name",
          typfun("a", Some("f")),
          typfun("a", None),
        );
        printing_keeps("a type function's parameter", eq =>
          eq.exp(typfun("a", None), typfun("b", None))
        );
        let fix = (x, env) =>
          Language.Exp.fresh(FixF(Pat.var(x), one(), env));
        lost(
          "a fixpoint's environment",
          fix("x", Some(Environment.empty)),
          fix("x", None),
        );
        printing_keeps("a fixpoint's pattern", eq =>
          eq.exp(fix("x", None), fix("y", None))
        );
        /* A filter the user wrote is part of the program. */
        printing_keeps("a written filter vs its body", eq =>
          eq.exp(
            Language.Exp.fresh(
              Filter(
                Filter({
                  pat: one(),
                  act: (Step, One),
                }),
                one(),
              ),
            ),
            one(),
          )
        );
      },
    ),
    test_case(
      "rules, items and module names lose the same things",
      `Quick,
      () => {
        let in_parens = n => Exp.parens(Exp.int(n));
        let rule = e =>
          IdTagged.fresh(Grammar.Rules(Exp.var("x"), [(Pat.wild(), e)]));
        printing_loses("a rule's parentheses", eq =>
          eq.rul(rule(in_parens(1)), rule(Exp.int(1)))
        );
        printing_keeps("a rule's body", eq =>
          eq.rul(rule(Exp.int(1)), rule(Exp.int(2)))
        );
        let item = e => Mod.mod_let(Pat.var("x"), e);
        printing_loses("a module item's parentheses", eq =>
          eq.mod_(item(in_parens(1)), item(Exp.int(1)))
        );
        printing_keeps("a module item's definition", eq =>
          eq.mod_(item(Exp.int(1)), item(Exp.int(2)))
        );
        let sig_item = t =>
          Language.Sig.fresh(SigLet(Pat.asc(Pat.var("x"), t)));
        printing_loses("a signature item's parentheses", eq =>
          eq.sig_(sig_item(Typ.parens(Typ.int())), sig_item(Typ.int()))
        );
        printing_keeps("a signature item's type", eq =>
          eq.sig_(sig_item(Typ.int()), sig_item(Typ.bool()))
        );
        let name = t =>
          Language.MPat.fresh(Asc(Language.MPat.fresh(Var("M")), t));
        printing_loses("parentheses in a module name's type", eq =>
          eq.mpat(name(Typ.parens(Typ.int())), name(Typ.int()))
        );
        printing_keeps("a module name's type", eq =>
          eq.mpat(name(Typ.int()), name(Typ.bool()))
        );
      },
    ),
    test_case("a sum's bad entry of a name equals the variant", `Quick, () =>
      printing_loses("+ a as a bad entry ≈ + a as a variant", eq =>
        eq.typ(
          Typ.sum([BadEntry(Typ.var("a"))]),
          Typ.sum([Variant("a", ConstructorMap.empty_variant_ann, None)]),
        )
      )
    ),
    test_case(
      "a sum's bad entry that is not a name stays a bad entry",
      `Quick,
      () => {
        let bad = t => Typ.sum([BadEntry(t)]);
        let a = () => Typ.var("a");
        let variant =
          Typ.sum([Variant("a", ConstructorMap.empty_variant_ann, None)]);
        List.iter(
          [
            ("?", Typ.unknown(Hole(EmptyHole))),
            ("(Int)", Typ.parens(Typ.int())),
            ("[a]", Typ.list(a())),
            ("a -> a", Typ.arrow(a(), a())),
            ("(a, a)", Typ.prod([a(), a()])),
            ("+ a", bad(a())),
            ("a=a", Typ.prod_entries([Typ.labeled("a", a())])),
            ("rec a -> a", Typ.rec_(TPat.var("a"), a())),
            ("poly a -> a", Typ.poly(TPat.var("a"), a())),
          ],
          ~f=((msg, t)) => {
            check(
              bool,
              msg ++ " is not the variant a",
              false,
              Printed.equal.typ(bad(t), variant),
            );
            check(
              bool,
              msg ++ " is itself",
              true,
              Printed.equal.typ(bad(t), bad(t)),
            );
          },
        );
        /* In parentheses the name is no constructor, and prints so. */
        printing_keeps("+ (a) as a bad entry vs + a as a variant", eq =>
          eq.typ(bad(Typ.parens(a())), variant)
        );
        printing_keeps("+ (A) vs + A", eq =>
          eq.exp(
            read("let x : (+ (A)) = A in x"),
            read("let x : (+ A) = A in x"),
          )
        );
        printing_loses("+ ((a)) ≈ + (a)", eq =>
          eq.typ(bad(Typ.parens(Typ.parens(a()))), bad(Typ.parens(a())))
        );
      },
    ),
    test_case(
      "an internal unknown type in a module type item is a hole",
      `Quick,
      () => {
        let module_of = unknown =>
          Exp.module_([Mod.mod_type(TPat.var("T"), Typ.unknown(unknown))]);
        printing_loses("{ type T = <internal> } ≈ { type T = ? }", eq =>
          eq.exp(module_of(Internal), module_of(Hole(EmptyHole)))
        );
      },
    ),
    test_case(
      "the lost distinctions stay distinct otherwise",
      `Quick,
      () => {
        let differ = (msg, e1, e2) =>
          check(bool, msg, false, Printed.equal.exp(e1, e2));
        differ(
          "Float(+) vs Int(+)",
          Exp.bin_op(Float(Plus), Exp.float(1.), Exp.float(1.)),
          Exp.bin_op(Int(Plus), Exp.int(1), Exp.int(1)),
        );
        differ(
          "Float(-) vs Int(-)",
          Exp.un_op(Float(Minus), Exp.int(1)),
          Exp.un_op(Int(Minus), Exp.int(1)),
        );
        differ(
          "Nat(3) vs Float(3.)",
          Exp.nat(Bigint.of_int(3)),
          Exp.float(3.),
        );
        differ(
          "Float(1e-9) vs Float(2e-9)",
          Exp.float(1e-9),
          Exp.float(2e-9),
        );
        differ(
          "BuiltinFun(sin) vs Var(cos)",
          Exp.builtin_fun("sin"),
          Exp.var("cos"),
        );
        check(
          bool,
          "+ a vs + b",
          false,
          Printed.equal.typ(
            Typ.sum([BadEntry(Typ.var("a"))]),
            Typ.sum([BadEntry(Typ.var("b"))]),
          ),
        );
      },
    ),
    test_case("a float equals its print read back", `Quick, () =>
      List.iter(
        ~f=
          x => {
            let e = Exp.float(x);
            let text = QCheck_Util.show_core_exp(e);
            check(bool, text, true, Printed.equal.exp(e, read(text)));
          },
        /* the least and the greatest float, and some that need many digits */
        [5e-324, 1.72128496811e-05, 1. /. 3., 1e20, 1.7976931348623157e308],
      )
    ),
    test_case(
      "a builtin stays free under a binder of its name",
      `Quick,
      () => {
        /* The local binder moves only where it would capture the
           builtin. A print may no longer identify the two uses. */
        let fun_x = body => Exp.fn(Pat.var("x"), body, None, None);
        let builtin = fun_x(Exp.builtin_fun("x"));
        let bound = fun_x(Exp.var("x"));
        printing_keeps("free builtin and bound variable", eq =>
          eq.exp(builtin, bound)
        );
        check(
          bool,
          "printed as a free variable",
          true,
          Printed.equal.exp(
            builtin,
            Exp.fn(Pat.var("x'"), Exp.var("x"), None, None),
          ),
        );
      },
    ),
    test_case(
      "a module's let binder loses the same things as a pattern", `Quick, () => {
      printing_loses("{ let (_=x) } ≈ { let <the one-tuple of x> }", eq =>
        eq.exp(
          mod_with(
            Pat.tuple_entries([
              Pat.labeled'(Label.explicit_non_label(), Pat.var("x")),
            ]),
          ),
          mod_with(Pat.tuple([Pat.var("x")])),
        )
      )
    }),
    test_case(
      "a renamed type variable equals the name it prints as",
      `Quick,
      () => {
        let a = Language.TyVar.of_written("a");
        let a' = TyVar_Util.renamed("a", 1);
        let var = x => Language.Typ.fresh(Var(x));
        let poly = (x, body) =>
          Language.Typ.fresh(Poly(Language.TPat.fresh(Var(x)), body));
        let typed = ty => Exp.asc(Exp.int(1), ty);
        let reads_as = (e, text) => {
          printing_loses(text, eq => eq.exp(e, read(text)));
          printing_loses(text ++ ", its own print", eq =>
            eq.exp(e, read(QCheck_Util.show_core_exp(e)))
          );
        };
        reads_as(typed(var(a')), "1 : a");
        reads_as(typed(poly(a', var(a'))), "1 : poly a -> a");
        let captures = () =>
          typed(poly(a, poly(a', Typ.arrow(var(a), var(a')))));
        reads_as(captures(), "1 : poly a -> poly a1 -> a -> a1");
        printing_keeps("a renaming that would capture", eq =>
          eq.exp(captures(), read("1 : poly a -> poly a -> a -> a"))
        );
        /* A sum's entry reads as a constructor of the name it prints as. */
        let entry = Typ.sum([BadEntry(var(a'))]);
        reads_as(
          typed(poly(a, poly(a', Typ.arrow(var(a), entry)))),
          "1 : poly a -> poly a1 -> a -> (+ a1)",
        );
      },
    ),
    test_case(
      "The law reads each entry of a sum, also a second one of a name",
      `Quick,
      () => {
        let one = read("1 : (A + A(((A) + a)))");
        let other = read("1 : (A + A((A + a)))");
        check(bool, "the prints", false, Law.same_read_back(one, other));
        check(bool, "equal", false, Printed.equal.exp(one, other));
        check(bool, "itself", true, Law.same_read_back(one, one));
      },
    ),
    test_case(
      "A hole applied to parentheses is not a piece beside them", `Quick, () =>
      List.iter(
        [
          ("x:a ⧖b(()) + 1", "x:a ⧖b (()) + 1"),
          ("x:a ⧖b(Int) + 1", "x:a ⧖b (Int) + 1"),
          ("x:a ⧖b(c) + 1", "x:a ⧖b (c) + 1"),
        ],
        ~f=((applied, beside)) => {
          let applied = read(applied);
          /* the same pieces, without what tells that the last is a postfix */
          let beside_it =
            Language.Exp.map_term(
              ~f_typ=
                (continue, t) =>
                  switch (t.term) {
                  | Parens(_) => {
                      ...continue(t),
                      annotation: IdTagged.IdTag.fresh(),
                    }
                  /* only the parentheses are changed */
                  | _ => continue(t)
                  },
              applied,
            );
          check(
            bool,
            "another print",
            false,
            String.equal(Law.show(applied), Law.show(beside_it)),
          );
          check(
            bool,
            beside,
            Law.same_read_back(applied, beside_it),
            Printed.equal.exp(applied, beside_it),
          );
          check(
            bool,
            "itself",
            true,
            Printed.equal.exp(applied, Law.read_back(applied)),
          );
        },
      )
    ),
    ...print_reads_back_test
       @ known_open_tests
       @ first_print_tests
       @ entries_in_a_binder
       @ Law.tests
       @ normal_form_tests,
  ],
);
