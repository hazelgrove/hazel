open Language;
open Test_Statics_Prelude;
module K = Test_Statics_Kinds;
module G = IdTagged.FreshGrammar;

/* Pick a place in a type made by the kinds generator. For a projection we
   want the product itself (parts normally breaks one of its fields).
   In an application the first part, the function, can gain a meaning by
   being applied. */
let rec place = rs => {
  let t = K.Gen.typ(K.Gen.empty(false), Type, QCheck.Gen.int_range(1, 3, rs), rs);
  let choices = switch (t) {
    | K.Entry(p, l) => [(true, p, p => K.Entry(p, l))]
    | Ap(_) => List.tl_exn(K.parts(t))
    | _ => K.parts(t)
  };
  switch (choices) {
  | [] => place(rs)
  | _ =>
    let (proper, _, put) = QCheck.Gen.oneof_list(choices, rs);
    (proper, put)
  };
};

let form = (t: K.ty) => switch (t) {
| List(_) => "list"
| Tuple(_) => "tuple"
| Record(_) => "record"
| Arrow(_) => "arrow"
| Sum(_) => "sum"
| Parens(_) => "parens"
| Ap(_) => "argument"
| Entry(_) => "projection"
| Extend(_) => "extension"
| Poly(_) => "poly"
| Rec(_) => "rec"
| Signature(ValueMember, _) => "sig let"
| Signature(TypeMember, _) => "sig type"
| Signature(Submodule, _) => "sig module"
| Abs(_) | Int | Var(_) => assert(false)
};

let read = t =>
  switch (Test_Statics_ParameterizedTypes.parse_menhir_exp("? : " ++ K.Print.typ(t)).term) {
  | Asc(_, t) => t
  | _ => failwith("expected a type annotation")
  };

/* No binder in Gen.typ binds Unbound, Option or Target. A type function
   alone can define a type member, or be the body of a rec or abs (which
   inherit or return its kind). There, ask for a proper type inside a list. */
let wrong = (~proper, rs) => {
  let x: K.ty = QCheck.Gen.oneof_list([K.Int, List(Int), Tuple(Int, Int)], rs);
  let option: K.ty = Var("Option");
  switch (QCheck.Gen.int_bound(6, rs)) {
  | 0 => ("nonfunction", read(Ap(x, [Some(Int)])))
  | 1 => ("arity", read(Ap(option, [Some(x), Some(Int)])))
  | 2 => ("free", read(Var("Unbound")))
  | 3 => ("kind", read(proper ? option : List(option)))
  | 4 => ("no entries", read(Entry(x, "a")))
  | 5 => ("duplicate", read(Record([("a", x), ("a", Int)])))
  | _ => ("malformed", G.Typ.unknown(Hole(MultiHole([Exp(G.Exp.int(1))]))))
  };
};

let type_case = rs => {
  let (proper, put) = place(rs);
  let (error, bad) = wrong(~proper, rs);
  let around = put(K.Var("Target"));
  /* Typ.subst deliberately stops at signatures. Keep the original ids,
     including the label of a duplicate field. */
  let inside = Typ.map_term(~f_typ=(go, t: Typ.t) =>
    switch (t.term) {
    | Var(x) when String.equal(TyVar.written(x), "Target") => bad
    | _ => go(t)
    }, read(around));
  (error, form(around), bad, inside);
};

let type_marks = {
  let aims = List.map([
    "nonfunction", "arity", "free", "kind", "no entries", "duplicate", "malformed",
    "list", "tuple", "record", "arrow", "sum", "parens", "argument", "projection", "extension",
    "poly", "rec", "sig let", "sig type", "sig module",
  ], ~f=QuickAndSlow.aim);
  let count = what => QuickAndSlow.reach(List.find_exn(aims, ~f=a => String.equal(a.what, what)));
  let marks = t => collect_errors(statics_unchecked(G.Exp.asc(G.Exp.empty_hole(), t)));
  let print = ((_, _, bad, inside)) => QCheck_Util.show_core_typ(bad) ++ " inside " ++ QCheck_Util.show_core_typ(inside);
  QuickAndSlow.law(~quick=80, ~count=1500, ~aims, "A wrong type keeps its marks at the same places", QCheck.make(~print, type_case),
    ((error, context, bad, inside)) => {
      count(error);
      count(context);
      let alone = marks(bad);
      let within = marks(inside);
      if (Id.Map.is_empty(alone)) {
        QCheck.Test.fail_report("the type alone has no mark");
      };
      Id.Map.iteri(alone, ~f=(~key, ~data) =>
        if (!Id.Map.mem(within, key)) {
          QCheck.Test.fail_reportf("lost %s", Mark.show(List.hd_exn(data)));
        }
      );
      true;
    });
};

/* Replace name tiles, then let MakeTerm read the edited segment.
   The reader decides when a token is a name, a wildcard, a deferral,
   part of a larger form, or invalid. */
let change = (token, e) => {
  open Haz3lcore;
  QCheck_Util.editable_segment(e)
  |> Segment.map_deep(
       List.map(~f=fun
         | Piece.Tile({form: Tok(name), _} as t)
           when Token.is_var(name) || Token.is_ctr(name) =>
           Piece.Tile({...t, form: Tok(token)})
         | p => p),
       _);
};

let tokens = ["_", "let", "+", "1", "A", "^o^"];
let token_case = {
  open QCheck.Gen;
  let full = QCheck_Util.arb_exp_full(~size=3, ~fuel=2, ()).gen;
  let items = QCheck_Util.arb_exp_full(~size=2, ~fuel=2, ~items=true, ()).gen;
  let* token = oneof_list(tokens);
  let+ e = oneof_weighted([
    (6, items),
    (3, full),
    /* A token for the item itself has no Menhir constructor. */
    (1, return(G.Exp.asc(G.Exp.empty_hole(), Typ.fresh(Sig([G.Sig.invalid(token)]))))),
    (1, return(G.Exp.module_([G.Mod.invalid(token)]))),
  ]);
  (token, change(token, e));
};

let invalid = (any: Any.t) => switch (any) {
| Exp({term: Invalid(_), _}) => Some("exp")
| Pat({term: Invalid(_), _}) => Some("pat")
| Typ({term: Unknown(Hole(Invalid(_))), _}) => Some("typ")
| TPat({term: Invalid(_), _}) => Some("tpat")
| MPat({term: Invalid(_), _}) => Some("mpat")
| Mod({term: Invalid(_), _}) => Some("mod")
| Sig({term: Invalid(_), _}) => Some("sig")
| Label({term: Invalid(_), _}) => Some("label")
| Rul({term: Invalid(_), _}) => Some("rules")
| _ => None
};

let token_marks = {
  open Haz3lcore;
  let aims = List.map(tokens @ ["module item", "signature item", "exp","pat","typ","tpat","mpat","mod","sig","label","rules"], ~f=QuickAndSlow.aim);
  let count = what => QuickAndSlow.reach(List.find_exn(aims, ~f=a => String.equal(a.what, what)));
  QuickAndSlow.law(~quick=64, ~count=1500, ~aims,
    "Each token read as invalid has a mark of its own",
    QCheck.make(~print=((_, seg)) => Printer.of_segment(~holes="?", seg), token_case),
    ((token, program)) => {
      count(token);
      let parsed = MakeTerm.from_zip_for_sem(Zipper.unzip(program), ~root=Exp);
      let marks = lazy(collect_errors(statics_unchecked(parsed.term)));
      Id.Map.iteri(parsed.terms, ~f=(~key, ~data) => {
        switch (data: Any.t) {
        | Mod(_) => count("module item")
        | Sig(_) => count("signature item")
        | _ => ()
        };
        Option.iter(invalid(data), ~f=sort => {
          count(sort);
          if (!Id.Map.mem(Lazy.force(marks), key)) {
            QCheck.Test.fail_reportf("unmarked invalid %s", sort);
          };
        });
      });
      true;
    });
};

let tests = ("Statics.Marks", type_marks @ token_marks);
