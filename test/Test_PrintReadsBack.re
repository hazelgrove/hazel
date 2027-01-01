/* What a print promises:

   If every piece of a finished program stands where it belongs, its print
   reads back as the same program, and prints the same again.

   It has no exceptions: a program that refutes it shows a fault. What the other
   tests say of a program with a piece in the wrong place, or of an unfinished
   one, is not promised here. */

open Haz3lcore;
open Language;
module Written = Test_RoundtripFuzz.Written;

/* Where the print of a program, on one line or on several, is not the same
   program, is not finished although the program is, or does not print the same
   again */
let refuted = (e: Exp.t): option(string) => {
  let print = (~inline, e) =>
    ExpToSegment.exp_to_segment(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~settings=ExpToSegment.Settings.editable(~inline),
      e,
    )
    |> EditingPrelude.print_seg;
  List.find_map(
    [true, false],
    ~f=inline => {
      let printed = print(~inline, e);
      switch (ReadBack.Typed.read(printed)) {
      | None => Some("cannot be read: " ++ printed)
      | Some(read) when !Printed.equal.exp(e, read) =>
        Some("reads back as another program: " ++ printed)
      | Some(read)
          when ReadBack.is_in_place(e) && !ReadBack.is_in_place(read) =>
        Some("reads back with a piece missing or out of place: " ++ printed)
      | Some(read) =>
        let again = print(~inline, read);
        String.equal(printed, again)
          ? None : Some(printed ++ "\nprints again as\n" ++ again);
      };
    },
  );
};

/* Programs made from the table of forms (Form.forms): any form of a sort, with a
   program of the sort that the table names in each of its places. A form that is
   added to the table is drawn, too. */
module OfForms = {
  open QCheck.Gen;
  let token = s => [Written.Token(s)];
  let atoms = (sort: Sort.t): array(string) =>
    switch (sort) {
    | Exp
    | Pat
    | Typ
    | TPat => Written.atoms(sort)
    | Hyp => [|"t", "lemma", "?"|]
    | MPat => [|"M", "m", "?"|]
    | Label => [|"a", "`a b`", "`end`", "_", "?"|]
    | Drv(Typ) => [|"Num", "Bool", "Unit", "a", "$t", "?"|]
    | Drv(Pat) => [|"x", "y", "$p", "L", "R"|]
    | Drv(TPat) => [|"a", "$a"|]
    | Drv(Exp | Prop | Jdmt | Ctx) => [|
        "x",
        "1",
        "True",
        "Truth",
        "Falsity",
        "()",
        "[]",
        "$e",
        "_",
        "L",
        "R",
        "fst",
        "snd",
        "roll",
        "unroll",
      |]
    /* Made of forms only: see `run` */
    | Rul
    | Mod
    | Sig
    | Any => [||]
    };
  let forms = (sort: Sort.t): array(Form.def) =>
    List.filter_map(
      Form.forms,
      ~f=((family, def)) => {
        /* `entries` and `run` write the labels and the items. */
        let is_written_there =
          switch (family) {
          | TupleLabeled => true
          | CellJoin => !Sort.equal(sort, Exp)
          | _ => false
          };
        Sort.equal(def.mold.out, sort) && !is_written_there
          ? Some(def) : None;
      },
    )
    |> Array.of_list;
  let max_depth = 4;
  let separated = (~by, items) =>
    List.concat(List.intersperse(items, ~sep=token(by)));
  let rec run = (sort: Sort.t, depth): t(list(Written.node)) =>
    switch (sort) {
    | Rul =>
      let* scrutinee = operand(Exp, depth + 1);
      let rule = {
        let* pattern = run(Pat, depth + 1);
        let+ body = operand(Exp, depth + 1);
        [Written.Form(["|", "=>"], [pattern]), ...body];
      };
      let+ rules = list_size(int_range(1, 2), rule);
      scrutinee @ List.concat(rules);
    | Mod
    | Sig =>
      let undefined: Sort.t = Sort.equal(sort, Mod) ? Exp : Pat;
      let item = oneof([form(sort, depth), run(undefined, depth + 1)]);
      map(separated(~by=";"), list_size(int_range(1, 3), item));
    /* The others have words of their own. */
    | _ =>
      depth >= max_depth || Array.is_empty(forms(sort))
        ? atom(sort)
        : oneof_weighted([(1, atom(sort)), (2, form(sort, depth))])
    }
  and atom = sort => map(token, oneof_array(atoms(sort)))
  and form = (sort, depth) => {
    let* ({ label, mold, _ }: Form.def) = oneof_array(forms(sort));
    let (left, right) = mold.nibs;
    let side = (nib: Nib.t) =>
      switch (nib.shape) {
      | Convex => return([])
      | Concave(_) => operand(nib.sort, depth + 1)
      };
    let* left = side(left);
    let* children =
      flatten_list(List.map(mold.in_, ~f=sort => run(sort, depth + 1)));
    let+ right = side(right);
    left @ [Written.Form(label, children), ...right];
  }
  /* What stands beside an operator: a form there would take a part of it, so it
     has parentheses. */
  and operand = (sort: Sort.t, depth) => {
    let in_parens = g =>
      map(inner => [Written.Form(["(", ")"], [inner])], g);
    let grouped = in_parens(run(sort, depth + 1));
    switch (sort) {
    /* These have no parentheses. */
    | Label
    | Hyp
    | MPat
    | Drv(TPat) => atom(sort)
    | Exp
    | Pat
    | Typ =>
      oneof_weighted([
        (3, atom(sort)),
        (2, grouped),
        (1, in_parens(entries(sort, depth + 1))),
      ])
    | _ => oneof([atom(sort), grouped])
    };
  }
  and entries = (sort, depth) => {
    let entry = {
      let* label = atom(Label);
      let+ value = operand(sort, depth);
      label @ token("=") @ value;
    };
    map(separated(~by=","), list_size(int_range(1, 3), entry));
  };
  /* A derivation of a few operators and no parentheses: which operand belongs to
     which of them is all that it says. */
  let ungrouped = {
    let sort: Sort.t = Drv(Exp);
    let is_after_operand = (def: Form.def) =>
      switch (fst(def.mold.nibs).shape) {
      | Convex => false
      | Concave(_) => true
      };
    let (infix, prefix) =
      Array.to_list(forms(sort))
      |> List.filter(~f=(def: Form.def) =>
           List.is_empty(def.mold.in_)
           && !Nib.Shape.equal(snd(def.mold.nibs).shape, Convex)
         )
      |> List.partition_tf(~f=is_after_operand);
    let written = (def: Form.def) => Written.Form(def.label, []);
    let first = {
      let* signs = list_size(int_bound(1), oneof_list(prefix));
      let+ x = atom(sort);
      List.map(signs, ~f=written) @ x;
    };
    let next = {
      let* def = oneof_list(infix);
      let+ x = {
        let beside = snd(def.mold.nibs).sort;
        Sort.equal(beside, sort) ? first : atom(beside);
      };
      [written(def), ...x];
    };
    let+ start = first
    and+ rest = list_size(int_range(1, 3), next);
    [Written.Form(["of_prop", "end"], [start @ List.concat(rest)])];
  };
  /* Leave out abbreviations, whose expansion would change the result. */
  let operand_word = sort => {
    let words =
      switch (sort) {
      | Sort.Drv(Exp) =>
        Array.concat([
          atoms(sort),
          Array.filter(Written.atoms(Exp), ~f=Token.is_float),
          [|"01"|],
        ])
      | Drv(Typ) => Array.append(atoms(sort), [|"1"|])
      /* The extra words exercise integer and unit spellings and a float
         in expression position. Every sort starts from its own atoms. */
      | _ => atoms(sort)
      };
    let word =
      words
      |> Array.filter(~f=s => !String.is_prefix(s, ~prefix="$"))
      |> oneof_array;
    /* Only group words at a sort that has a parentheses form. */
    Sort.equal(snd(Form.parens_form(sort)), sort)
      ? oneof_weighted([(3, word), (1, map(w => "(" ++ w ++ ")", word))])
      : word;
  };

  /* A stray sign, including the notation used only in rule explanations. */
  let misplaced = {
    let* (sort, keyword, before, sign, after) =
      oneof_list([
        (Sort.Drv(Exp), "of_alfa_exp", "[", "/", "] x"),
        (Drv(Exp), "of_alfa_exp", "(", "===", ")"),
        (Drv(Exp), "of_alfa_exp", "(", "/", ")"),
        (Drv(Typ), "of_alfa_typ", "glb(", ",", ")"),
        (Drv(Typ), "of_alfa_typ", "(", ",", ")"),
        (Drv(Typ), "of_alfa_typ", "((", "/", "))"),
        (Drv(Pat), "of_alfa_pat", "(", "/", ")"),
        (Drv(TPat), "of_alfa_tpat", "", "/", ""),
      ]);
    let* words = list_size(int_range(2, 3), operand_word(sort));
    let* nested = bool;
    let* addend = oneof_list(["2", "01", "(2)", "(01)"]);
    let+ context =
      oneof_list([
        ("(", ")*3"),
        ("((", "))*3"),
        ("(", ")+3"),
        ("-(", ")"),
        ("(", ")(x)"),
        ("(", ").fst"),
      ]);
    let body = String.concat(~sep=sign, words);
    let body =
      switch (sort) {
      | Drv(Exp) when nested =>
        fst(context) ++ body ++ "+" ++ addend ++ snd(context)
      | Drv(Typ) when nested => before ++ "(" ++ body ++ "),a" ++ after
      /* Every template supplies its own delimiters. Only the nested
         arithmetic and comma examples above replace or extend them. */
      | _ => before ++ body ++ after
      };
    keyword ++ " " ++ body ++ " end";
  };
  /* Valid groups which evaluation can erase, unlike groups around a hole. */
  let grouped_quotation = {
    let typ = oneof_list(["Num", "Bool", "Unit"]);
    let types = {
      let* a = typ;
      let* b = typ;
      let* c = typ;
      let+ sum = bool;
      sum
        ? Printf.sprintf("of_alfa_typ %s + (%s + %s) end", a, b, c)
        : Printf.sprintf("of_alfa_typ (%s + (rec a -> %s)) * %s end", a, b, c);
    };
    let props = {
      let* sign = oneof_list([":", "=>", "<="]);
      let* t = typ;
      let* op = oneof_list(["/\\", "\\/", "==>"]);
      let+ left = bool;
      let p = Printf.sprintf("(x %s %s)", sign, t);
      let (l, r) = left ? (p, "A") : ("A", p);
      Printf.sprintf("of_prop %s %s %s end", l, op, r);
    };
    oneof([Programs.grouped_sum, types, props]);
  };
  let gen = run(Exp, 0);
  let including_misplaced =
    oneof_weighted([(19, gen), (1, map(token, misplaced))]);
};

/* A program as it was drawn: a term, or the text that somebody writes. */
type drawn =
  | Term(Exp.t)
  | Text(list(Written.node))
  /* The print of a term with a few tokens changed, left out or put in */
  | Mistyped(Exp.t, int);

let text =
  fun
  | Term(e) => ReadBack.defensive_print(e)
  | Text(nodes) => Written.text(nodes)
  | Mistyped(e, seed) => Mistyped.text(seed, e);

let program = (drawn: drawn): option(Exp.t) =>
  switch (drawn) {
  | Term(e) => Some(e)
  | Text(_)
  | Mistyped(_) => ReadBack.Typed.read(text(drawn))
  };

/* From the table of forms, from the grammar of terms, and, for what stands where
   it belongs by chance, with any token anywhere */
let drawn = (~forms=OfForms.gen, ~size=?, ~fuel=?, ()) => {
  let terms = QCheck_Util.arb_exp_full(~size?, ~fuel?, ());
  let term = QCheck.gen(terms);
  let gen =
    QCheck.Gen.(
      oneof_weighted([
        (4, map(nodes => Text(nodes), forms)),
        (2, map(nodes => Text(nodes), OfForms.ungrouped)),
        (2, map(e => Term(e), term)),
        (1, map(nodes => Text(nodes), Written.gen)),
        (3, map2((e, seed) => Mistyped(e, seed), term, nat_small)),
      ])
    );
  let shrink = drawn => {
    let terms = e =>
      switch (terms.shrink) {
      | None => QCheck.Iter.empty
      | Some(shrink) => shrink(e)
      };
    switch (drawn) {
    | Term(e) => QCheck.Iter.map(e => Term(e), terms(e))
    | Text(nodes) =>
      QCheck.Iter.map(nodes => Text(nodes), Written.shrink(nodes))
    | Mistyped(e, seed) =>
      QCheck.Iter.map(e => Mistyped(e, seed), terms(e))
    };
  };
  QCheck.make(~print=text, ~shrink, gen);
};

let law = {
  let in_place =
    QuickAndSlow.aim(
      ~minimum=1400,
      "finished with every piece where it belongs",
    );
  QuickAndSlow.law(
    ~quick=60,
    ~count=2500,
    ~slow_cases=drawn(~size=20, ()),
    ~aims=[in_place],
    "if every piece of a finished program stands where it belongs, its print reads back as the same program, and prints the same again",
    drawn(~size=5, ~fuel=2, ()),
    drawn =>
    switch (program(drawn)) {
    | None => QCheck.Test.fail_reportf("Cannot be read: %s", text(drawn))
    | Some(e) =>
      !ReadBack.is_in_place(e)
      || {
        QuickAndSlow.reach(in_place);
        switch (refuted(e)) {
        | None => true
        | Some(how) => QCheck.Test.fail_report(how)
        };
      }
    }
  );
};

/* The editor reports a derivation error at a representative tile. */
let marked = infos =>
  List.exists(Statics.Map.error_ids(infos), ~f=id =>
    switch (Statics.Map.lookup(id, infos)) {
    | Some(InfoDrv(_)) => true
    /* Only a derivation entry at this error id witnesses the law.
       An absent entry or an error in a surrounding sort cannot. */
    | _ => false
    }
  );

/* An exact print recovers the typed text and its pieces. */
let editor_keeps_text = (seg, e) =>
  Test_RoundtripFuzz.Promise.exact_print_is_the_text(
    seg,
    Test_ExpToSegment.exp_to_segment_roundtrip(e),
  );

/* The result of a closed quotation keeps its non-space characters. */
let result_keeps_text = (src, elab) => {
  let result = Test_Evaluator_Prelude.evaluate(elab);
  let display = ExpToSegment.Settings.of_core(~inline=true, CoreSettings.on);
  let letters = String.filter(~f=c => !Char.is_whitespace(c));
  String.equal(
    letters(src),
    letters(ReadBack.shown_text(display, result)),
  );
};

let check_quotation = (~malformed=true, src) => {
  let seg = Test_RoundtripFuzz.typed(src);
  let e = Test_RoundtripFuzz.program_of(seg);
  let (infos, elab) = StandaloneProgram.statics_and_elab(e);
  if (!Bool.equal(marked(infos), malformed)) {
    QCheck.Test.fail_reportf("marked: %s", src);
  };
  if (!editor_keeps_text(seg, e)) {
    QCheck.Test.fail_reportf("editor_keeps_text: %s", src);
  };
  result_keeps_text(src, elab)
  || QCheck.Test.fail_reportf("result_keeps_text: %s", src);
};

let misplaced_law =
  QuickAndSlow.law(
    ~quick=8,
    ~count=120,
    "a stray operator in a quotation keeps its operands, sign and grouping",
    QCheck.make(~print=Fn.id, OfForms.misplaced),
    src =>
    check_quotation(src)
  );

/* Reading a displayed quotation again gives an unmarked term with the
   same evaluated tree, even when redundant parentheses have gone. */
let result_reads_as_quotation = src => {
  let read = text => {
    let seg = Test_RoundtripFuzz.typed(text);
    let (infos, elab) =
      StandaloneProgram.statics_and_elab(Test_RoundtripFuzz.program_of(seg));
    if (marked(infos)) {
      QCheck.Test.fail_reportf("marked quotation: %s (from %s)", text, src);
    };
    Test_Evaluator_Prelude.evaluate(elab);
  };
  let result = read(src);
  let display = ExpToSegment.Settings.of_core(~inline=true, CoreSettings.on);
  let shown = ReadBack.shown_text(display, result);
  Printed.equal.exp(result, read(shown))
  || QCheck.Test.fail_reportf(
       "result_reads_as_quotation: %s became %s",
       src,
       shown,
     );
};

let grouped_law =
  QuickAndSlow.law(
    ~quick=6,
    ~count=120,
    "a displayed quotation reads back as the same unmarked tree",
    QCheck.make(~print=Fn.id, OfForms.grouped_quotation),
    result_reads_as_quotation,
  );

/* A reader can recover the same tree with fewer parentheses. */
let read_again_examples =
  List.map(
    [
      "of_alfa_exp (1+(fun x -> x))+2 end",
      "of_alfa_exp (-(if a then b else c))+1 end",
      "of_alfa_typ (Num + (rec a -> Num)) * Bool end",
      "of_alfa_typ (Num + Bool) * Num end",
      "of_alfa_exp (L)(x) end",
      "of_alfa_exp (R)(x) end",
      "of_alfa_exp (roll)(x) end",
      "of_alfa_exp (unroll)(x) end",
      "of_alfa_exp L(roll(x)) end",
      "of_ctx (A :: G) @ H end",
      "of_ctx G @ (A :: H) end",
      "of_ctx G @ (H @ I) end",
      "of_alfa_exp ((let x = 1 in x),2) end",
      "of_alfa_exp (1+(let x = 1 in x),2) end",
      "of_ctx [(x : Num),A] end",
      "of_ctx [A,(x : Num)] end",
      "of_ctx [(x : Num), (y : Bool)] end",
      "of_jdmt [(x : Num), (y : Bool)] |- (x : Num) end",
    ],
    ~f=src =>
    Alcotest.test_case(src, `Quick, () =>
      ignore(result_reads_as_quotation(src))
    )
  );

let quotation_examples =
  List.map(
    [
      (true, "of_alfa_exp (01)+1/x end"),
      (true, "of_alfa_typ (Num -> Bool) -> (1/a) end"),
      (false, "of_alfa_exp (1+fun x -> x)+2 end"),
      (false, "of_alfa_exp 1*(2+3)+4 end"),
      (false, "of_alfa_typ Num + (Bool + Num) end"),
      (false, "of_prop (x : Num) /\\ A end"),
      (false, "of_prop A /\\ (x : Num) end"),
      (false, "of_prop (x => Num) \\/ A end"),
      (false, "of_prop A ==> (x <= Num) end"),
      (true, "of_alfa_exp 1.0 end"),
      (true, "of_alfa_typ (a),b end"),
      (true, "of_alfa_typ ((a,b),c) end"),
      (true, "of_alfa_typ (a,(b,c)) end"),
      (true, "of_alfa_typ 1/a end"),
      (true, "of_alfa_exp 01/x end"),
      (true, "of_alfa_exp (1/x+2)*3 end"),
      (true, "of_alfa_exp (1/x+01)*3 end"),
      (true, "of_alfa_exp 1/x+(01) end"),
      (true, "of_alfa_typ (Num,Bool) -> (1) end"),
      (true, "of_alfa_exp (-(1/x))+2 end"),
      (true, "of_alfa_exp ((1/x+2))*3 end"),
      (true, "of_alfa_exp (1/x+2)+3 end"),
      (true, "of_alfa_exp -(1/x+2) end"),
      (true, "of_alfa_exp (1/x+2)(x) end"),
      (true, "of_alfa_exp (1/x+2).fst end"),
      (false, "of_alfa_exp (1+2)*3 end"),
      (false, "of_alfa_exp -(1+2) end"),
      (false, "of_alfa_exp (1+2)(x) end"),
      (false, "of_alfa_exp (1+2).fst end"),
      (false, "of_alfa_exp (fun x -> x)(1) end"),
      (false, "of_alfa_exp (-x)(1) end"),
      (false, "of_alfa_typ (Num -> Bool) -> Num end"),
      (false, "of_alfa_typ (Num * Bool) + Num end"),
      (false, "of_prop (A \\/ B) /\\ C end"),
      (false, "of_alfa_exp (if a then b else c)+1 end"),
      (false, "of_alfa_typ (rec a -> Num) * Bool end"),
      (false, "of_alfa_typ Num + (Bool * Num) end"),
      (false, "of_prop (A ==> B) ==> C end"),
      (true, "of_alfa_exp 3*(2+1/x) end"),
      (false, "of_alfa_exp 1-(2-3) end"),
    ],
    ~f=((malformed, src)) =>
    Alcotest.test_case(src, `Quick, () =>
      ignore(check_quotation(~malformed, src))
    )
  );

/* Typing remolds ! as a derivation prefix. Supply the ordinary mold directly. */
let borrowed_prefix =
  Alcotest.test_case(
    "a prefix with an ordinary expression mold keeps its operand",
    `Quick,
    () => {
      let tile = Test_MakeTerm.tile_at;
      let body = [tile(Exp, ["!"], []), tile(Drv(Typ), ["Num"], [])];
      let e =
        MakeTerm.go_impl([tile(Exp, ["of_alfa_typ", "end"], [body])]).term;
      Alcotest.(check(string))(
        "prefix print",
        "of_alfa_typ !Num end",
        ReadBack.defensive_print(e),
      );
    },
  );

let read_exn = text => Option.value_exn(ReadBack.Typed.read(text));

/* A result or a step is printed, and then an editor reads the print again,
   also of a program that nobody finished. The print has no hole that nobody
   wrote; the editor needs one wherever an operand is missing. */
let becomes_an_editor = (e: Exp.t): bool => {
  List.iter([true, false], ~f=inline =>
    ignore(
      Web.CodeWithStatics.Model.mk_from_exp(
        ~ctx=ExpToSegment.in_scope_everywhere,
        ~settings=CoreSettings.on,
        ~inline,
        ~root=Exp,
        e,
      ),
    )
  );
  true;
};

let shown_law =
  QuickAndSlow.law(
    ~quick=15,
    ~count=2500,
    ~slow_cases=drawn(~forms=OfForms.including_misplaced, ~size=20, ()),
    "the print of any program, finished or not, becomes an editor",
    drawn(~forms=OfForms.including_misplaced, ~size=5, ~fuel=2, ()),
    drawn =>
    switch (program(drawn)) {
    | None => QCheck.Test.fail_reportf("Cannot be read: %s", text(drawn))
    | Some(e) =>
      /* A result shows the body of a function folded. */
      let body = ReadBack.Typed.read("fun x -> " ++ text(drawn));
      becomes_an_editor(e) && Option.for_all(body, ~f=becomes_an_editor);
    }
  );

let shown_unfinished =
  Alcotest.test_case("an unfinished form at the end of a result", `Quick, () =>
    List.iter(
      [
        "[= {let]",
        "let [s = {let]",
        "} in let [= {let]",
        "let c[s = { let] x",
        /* The function is shown folded. */
        "type = fun \"\" +in",
      ],
      ~f=text =>
      Alcotest.(check(bool))(text, true, becomes_an_editor(read_exn(text)))
    )
  );

/* What the sentence is about, and what it is not */
let place_tests = {
  let test = (is_expected, what, texts) =>
    Alcotest.test_case(what, `Quick, () =>
      List.iter(texts, ~f=text =>
        Alcotest.(check(bool))(
          text,
          is_expected,
          ReadBack.is_in_place(read_exn(text)),
        )
      )
    );
  [
    Alcotest.test_case(
      "parameters precede a result annotation",
      `Quick,
      () => {
        module G = IdTagged.FreshGrammar;
        let mp = G.MPat.asc(G.MPat.var("M"), G.Typ.var("A"));
        List.iter(
          [
            MPat.fresh(Arguments(mp, G.Pat.var("x"))),
            MPat.fresh(TypeParams(mp, G.TPat.var("a"))),
          ],
          ~f=head => {
            let e = G.Exp.module_exp(head, G.Exp.int(1), G.Exp.int(2));
            Alcotest.(
              check(
                bool,
                "misplaced parameter",
                false,
                ReadBack.is_in_place(e),
              )
            );
          },
        );
      },
    ),
    test(
      true,
      "every piece is where it belongs",
      [
        "?",
        "fun ? -> (? : ?)",
        "theorem ? = true in 1",
        "theorem x = true in x",
        "module M@<a>(x):A = x in x",
        "module M:A(x) = x in x",
        "module M:A@<a> = x in x",
        "(? = 1, _ = 2)",
        "{ let ? = ?; module ? = 1 }",
        "of_alfa_exp fun x -> _ end",
        "of_alfa_typ ? end",
        /* Type errors, and a word that is no name */
        "1 + true",
        "x(1x)",
        "1 : (Int + Bool)",
        /* Items on lines of their own need no `;`. */
        "{ let a = 1\nlet b = 2 }",
        "{}",
        "f()",
      ],
    ),
    /* A combining accent, a joiner and a skin tone join the character before
       them, the space of a print too. */
    test(
      false,
      "a piece is no token",
      List.concat_map(
        ["\xcc\x81", "\xe2\x80\x8d", "\xf0\x9f\x8f\xbb"], ~f=mark =>
        [
          "of_prop\n" ++ mark ++ " end",
          "fun\n" ++ mark ++ " -> 1",
          "1 +\n" ++ mark,
          "1 :\n" ++ mark,
          "type\n" ++ mark ++ " = Int in 1",
          "theorem\n" ++ mark ++ " = true in 1",
          "module\n" ++ mark ++ " = 1 in 1",
          "(\n" ++ mark ++ "=1)",
          "x.\n" ++ mark,
        ]
      ),
    ),
    test(
      true,
      "an accent within a name",
      ["let e\xcc\x81 = 1 in e\xcc\x81", "x.e\xcc\x81", "x\xcc\x81y"],
    ),
    test(
      false,
      "a delimiter is missing",
      ["(1", "let x = 1", "{ let a = 1 let b = 2 }", "1)"],
    ),
    test(
      false,
      "an operand is missing",
      [
        "1 +",
        "( )",
        "(a = )",
        "(= 1)",
        "let = 1 in 2",
        "1 : (Int -> )",
        "type = Int in 1",
        "theorem = true in 1",
        "{ }",
        "1 : { }",
        "{ module = 1 }",
        "{ x; }",
        "x.",
        "of_prop 1 + end",
      ],
    ),
    test(
      false,
      "a piece is where nothing takes it",
      [
        "1 2",
        "1 === 2",
        "fun 1 + 2 -> 3",
        "1 : (Int == Bool)",
        "1 : (Int, let y = 1 in 1)",
        "type Int Int = Int in 1",
        "theorem (x, y) = true in x",
        "module M N = 1 in 1",
        "{ let a = 1 2 }",
        "1 : { let x : Int Int }",
        "x.(1 + 2)",
        "| x => 1",
        "of_prop 1 2 end",
        "of_prop 2.5 end",
      ],
    ),
  ];
};

/* The check itself finds what is not so. */
let refuted_test =
  Alcotest.test_case("a print that changes the program is found", `Quick, () =>
    List.iter(["1 : (Int, let y = 1 in 1)"], ~f=text =>
      Alcotest.(check(bool))(
        text,
        true,
        Option.is_some(refuted(read_exn(text))),
      )
    )
  );

/* Programs that refuted the sentence once */
let repaired =
  Alcotest.test_case(
    "a comma in a derivation prints as it is, with no parentheses added",
    `Quick,
    () =>
    List.iter(
      [
        ("of_alfa_pat (x, y) end", "of_alfa_pat(x, y) end"),
        ("of_alfa_pat ((x, y)) end", "of_alfa_pat((x, y)) end"),
        ("of_alfa_pat x, y end", "of_alfa_pat(x, y) end"),
        (
          "of_alfa_exp fun (x, (y, $p)) -> x end",
          "of_alfa_exp fun (x, (y, $p)) -> x end",
        ),
        ("of_alfa_exp 1, 2 end", "of_alfa_exp 1,2 end"),
        ("of_ctx x, y, z end", "of_ctx x,y,z end"),
        ("of_ctx [x, y, z] end", "of_ctx [x,y,z] end"),
      ],
      ~f=((text, printed)) => {
        let e = read_exn(text);
        Alcotest.(check(string))(
          text,
          printed,
          ReadBack.defensive_print(e),
        );
        Alcotest.(check(option(string)))(text, None, refuted(e));
      },
    )
  );

let keep = (what, texts) =>
  Alcotest.test_case(what, `Quick, () =>
    List.iter(
      texts,
      ~f=text => {
        let e = read_exn(text);
        Alcotest.(check(bool))(
          text ++ " is in place",
          true,
          ReadBack.is_in_place(e),
        );
        Alcotest.(check(option(string)))(text, None, refuted(e));
      },
    )
  );

let kept = [
  keep(
    "a `!` stands only for an implication whose left side it takes whole",
    [
      "of_ctx a + b ==> Falsity end",
      "of_prop A /\\ B ==> Falsity end",
      "of_prop A \\/ B ==> Falsity end",
      "of_prop A /\\ !B ==> Falsity end",
      "of_prop !A /\\ B end",
      "of_prop !(A /\\ B) end",
      "of_jdmt [A /\\ B ==> Falsity] |- !A end",
    ],
  ),
  keep(
    "a name that ends in `…` stays apart from the word after it",
    [
      "test x… end",
      "if x… then y… else 2",
      "let y = x… in y",
      "hint x… test A… end",
      "type t = a… in 1",
      "test … end",
    ],
  ),
];

let tests = (
  "A finished program reads back from its print",
  law
  @ Programs.hidden_law(
      ~quick=3,
      ~count=120,
      "A client of a hidden type is in place and reads back from its print",
      src => {
        let e = Programs.parse(src);
        if (!ReadBack.is_in_place(e)) {
          QCheck.Test.fail_report(
            "a generated client has a piece out of place",
          );
        };
        switch (refuted(e)) {
        | None => true
        | Some(how) => QCheck.Test.fail_report(how)
        };
      },
    )
  @ read_again_examples
  @ grouped_law
  @ misplaced_law
  @ [borrowed_prefix, ...quotation_examples]
  @ place_tests
  @ [refuted_test, repaired, ...kept]
  @ [shown_unfinished, ...shown_law],
);
