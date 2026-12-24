/* Types that use themselves at a larger argument, `type Nest(T) = + End(T) +
   More(Nest((T, T)))`. Checking and running a program with one takes time by its
   length, but the type at the end of 20 `More`s is a graph of 20 objects that
   written out has a million parts. So whatever shows such a type cuts it first
   (Typ.cut_to_show), and whatever else goes through it takes each object once. */
open Alcotest;
open Haz3lcore;
open Language;

type family = {
  name: string,
  def: string,
  /* A value of the type [n] levels deep around an expression. */
  annotation: string,
  value: (int, string) => string,
};

let around = (n, before, after, inner) =>
  String.concat(List.init(n, ~f=_ => before))
  ++ inner
  ++ String.concat(List.init(n, ~f=_ => after));

let nest = {
  name: "Nest",
  def: "type Nest(T) = + End(T) + More(Nest((T, T))) in ",
  annotation: "Nest(Int)",
  value: (n, inner) => around(n, "More(", ")", inner),
};
let families = [
  nest,
  {
    name: "Stuff",
    def: "type Stuff(T) = + Value(T) + Nested(Stuff(Stuff(T))) in ",
    annotation: "Stuff(Int)",
    value: (n, inner) => around(n, "Nested(", ")", inner),
  },
  {
    name: "A and B",
    def:
      "type A(T) = + A1((rec B -> abs U -> + B1(U) + B2(A(B(U))))(T)) "
      ++ "+ A2((rec B -> abs U -> + B1(U) + B2(A(B(U))))(Option(T))) in ",
    annotation: "A(Int)",
    value: (n, inner) => around(n, "A1(B2(", "))", inner),
  },
  {
    /* Each argument holds both of the level before, so no tuple does. */

    name: "Two",
    def:
      "type P(A, B) = + L(A) + R(B) + S(P(A, B)) in "
      ++ "type Two(A, B) = + E(A) + M(Two(P(A, B), P(A, B))) in ",
    annotation: "Two(Int, Bool)",
    value: (n, inner) => around(n, "M(", ")", inner),
  },
];

let program = (~body="x", { def, annotation, value, _ }, inner, n) =>
  def
  ++ "let x : "
  ++ annotation
  ++ " = "
  ++ value(n, inner)
  ++ " in "
  ++ body;

let parse = Test_Statics_ParameterizedTypes.parse_menhir_exp;
let statics = src => StandaloneProgram.statics_and_elab(parse(src));
let evaluate = elab => fst(Evaluator.evaluate(~env=Builtins.env_init, elab));

/* What the hole in the program is expected to be. */
let hole = (family, n): Info.exp =>
  Id.Map.data(fst(statics(program(family, "?", n))))
  |> List.find_map(
       ~f=
         fun
         | Info.InfoExp({ user_term: { term: EmptyHole, _ }, _ } as info) =>
           Some(info)
         | _ => None,
     )
  |> Option.value_exn;
let hole_type = (family, n) => hole(family, n).ana;

let text = Printer.of_segment(~holes="?");
let inline = ProjectorInfo.seg_settings(~inline=true);

let result = (~cut_types=true, family, n) => {
  let (_, elab) = statics(program(family, "?", n));
  ExpToSegment.exp_to_segment(
    ~settings={
      ...ExpToSegment.Settings.editable(~inline=true),
      cut_types,
    },
    evaluate(elab),
  )
  |> text;
};

/* Each place that did not end at 20 levels, and what it shows. */
let places: list((string, (family, int) => string)) = [
  ("the result of a program", (family, n) => result(family, n)),
  (
    "a name for a type",
    (family, n) => Typ.pretty_print(hole_type(family, n)),
  ),
  (
    "the inspector",
    (family, n) => {
      let { ana, ctx, _ }: Info.exp = hole(family, n);
      TypToSegment.typ_to_segment_shown(
        ~settings=inline,
        ~show=Typ.show_vars_in(~ctx, [ana]),
        ana,
      )
      |> fst
      |> text;
    },
  ),
  (
    "an error message",
    (family, n) =>
      ErrorPrint.all(fst(statics(program(family, "fun y -> y", n))))
      |> String.concat(~sep="\n"),
  ),
  (
    "the type of a probe's samples",
    (family, n) => {
      let (samples, ctx) =
        Test_DynamicTypInfer.first_probe_samples_and_ctx(
          program(~body="^^probe(x)", family, "?", n),
        );
      DynamicTypInfer.dynamic_typ_of_samples(~ctx, samples)
      |> Option.value_map(~default="", ~f=Typ.pretty_print);
    },
  ),
  (
    "what of a type another does not account for",
    (family, n) => {
      let { ana, ctx, _ }: Info.exp = hole(family, n);
      let (segment, ids) =
        TypToSegment.typ_to_segment_with_diff_ids(
          ~settings=inline,
          ~ctx,
          ~against=ana,
          Typ.all_ids_temp(ana),
        );
      check(int, "nothing", 0, List.length(Id.Set.to_list(ids)));
      text(segment);
    },
  ),
];

/* The nodes built, the types looked at and the characters written, at [n] levels
   and at twice as many. Place by place, 16 levels are 256 times 8. */
let table =
  List.concat_map(families, ~f=family =>
    List.map(places, ~f=((place, show)) =>
      test_case(
        family.name ++ ": " ++ place,
        `Quick,
        () => {
          let work = n => {
            let before = IdTagged.built^ + TypWalk.work^;
            let shown = show(family, n);
            check(bool, "shows something", false, String.is_empty(shown));
            (
              IdTagged.built^ + TypWalk.work^ - before + String.length(shown),
              String.length(shown),
            );
          };
          let (once, shown_once) = work(8);
          let (twice, shown_twice) = work(16);
          check(
            bool,
            Printf.sprintf("work: %d, then %d", once, twice),
            true,
            twice <= 5 * once,
          );
          check(
            bool,
            Printf.sprintf("text: %d, then %d", shown_once, shown_twice),
            true,
            shown_twice <= 3 * shown_once + 1000,
          );
        },
      )
    )
  );

let t: Typ.term => Typ.t = Typ.fresh;
let int_ty = () => t(Atom(Int));
let bool_ty = () => t(Atom(Bool));

/* `((Int, Int), (Int, Int))`, of [n] objects. */
let doubled = (n, leaf) =>
  List.fold(List.init(n, ~f=Fn.id), ~init=leaf, ~f=(ty, _) =>
    t(Prod([ty, ty]))
  );

let written = n =>
  "("
  ++ String.concat(
       ~sep=", ",
       List.init(n, ~f=_ => "[Int] -> [String] -> Bool"),
     )
  ++ ")";
let is_cut = String.is_substring(~substring="…");

let cuts = [
  test_case("what is cut is `…`, at one depth", `Quick, () =>
    check(
      string,
      "6 levels are 127 parts",
      Typ.pretty_print(doubled(6, t(Var(TyVar.of_written("…"))))),
      Typ.pretty_print(doubled(10, int_ty())),
    )
  ),
  /* 100 functions of 7 parts each. */
  test_case(
    "a long written type loads and is shown whole",
    `Quick,
    () => {
      let ty = written(100);
      let src = "let f : " ++ ty ++ " = ? in f";
      let segment =
        FastParse.of_text(~root=Exp, src)
        |> Option.value_exn(~message="load");
      check(string, "loaded", src, text(segment));
      let (info_map, elab) = statics(src);
      let info =
        Id.Map.data(info_map)
        |> List.find_map(
             ~f=
               fun
               | Info.InfoExp({ user_term: { term: EmptyHole, _ }, _ } as i) =>
                 Some(i)
               | _ => None,
           )
        |> Option.value_exn;
      check(string, "printed", ty, Typ.pretty_print(info.ana));
      check(
        string,
        "as a segment",
        ty,
        text(TypToSegment.typ_to_segment(~settings=inline, info.ana)),
      );
      check(
        bool,
        "in a result",
        true,
        String.is_substring(
          ~substring=ty,
          ExpToSegment.exp_to_segment(
            ~settings={
              ...ExpToSegment.Settings.editable(~inline=true),
              cut_types: true,
            },
            evaluate(elab),
          )
          |> text,
        ),
      );
      check(
        bool,
        "with one object in two places",
        false,
        is_cut(Typ.pretty_print(t(Arrow(info.ana, info.ana)))),
      );
    },
  ),
  test_case(
    "what goes into a program is never cut",
    `Quick,
    () => {
      let ty = doubled(9, int_ty());
      let exp = Exp.fresh(Asc(Exp.fresh(EmptyHole), ty));
      let settings = ExpToSegment.Settings.editable(~inline=true);
      let whole = text(ExpToSegment.exp_to_segment(~settings, exp));
      check(
        int,
        "every Int",
        512,
        {
          String.substr_index_all(~may_overlap=false, ~pattern="Int", whole)
          |> List.length;
        },
      );
      check(
        bool,
        "shown, it is cut",
        true,
        is_cut(
          text(
            ExpToSegment.exp_to_segment(
              ~settings={
                ...settings,
                cut_types: true,
              },
              exp,
            ),
          ),
        ),
      );
      /* A projector that rewrites its syntax */
      let syntax =
        ProjectorInfo.utility.lift_syntax(
          ~inline=true,
          _ => Exp(exp),
          Parser.to_segment(~root=Exp, "1") |> Option.value_exn,
        )
        |> Option.value_exn;
      check(bool, "set by a projector", false, is_cut(text(syntax)));
    },
  ),
  test_case(
    "a cut type differs only where the types do",
    `Quick,
    () => {
      let differing = (against, ty) => {
        let (segment, ids) =
          TypToSegment.typ_to_segment_with_diff_ids(
            ~settings=inline,
            ~against,
            ty,
          );
        Test_TypToSegment.segment_fragments(
          id => Id.Set.mem(ids, id) ? ["differs"] : [],
          segment,
        )
        |> List.filter(~f=((_, classes)) => !List.is_empty(classes))
        |> List.map(~f=((text, _)) => String.strip(text))
        |> List.filter(~f=text => !String.is_empty(text));
      };
      /* These are cut at two levels each on its own. */
      let (small, large) = (
        t(Prod([bool_ty(), doubled(12, int_ty())])),
        t(Prod([int_ty(), t(Parens(doubled(12, int_ty())))])),
      );
      check(list(string), "one name", ["Int"], differing(small, large));
      check(list(string), "one name", ["Bool"], differing(large, small));
    },
  ),
];

let programs =
  lazy(
    List.find_exn(
      ~f=Stdlib.Sys.file_exists,
      ["hazel-programs", "../../../hazel-programs"],
    )
    |> ParsedCorpus.find_hz
    |> List.filter_map(~f=file =>
         PersistentZipper.parse_text(
           ~source=file,
           ~root=Exp,
           In_channel.read_all(file),
         )
         |> Option.map(~f=z =>
              (file, MakeTerm.from_zip_for_sem(z, ~root=Exp).term)
            )
       )
  );

let walks = [
  /* Exp.each_tag, for the walk that rebuilds an expression to see each tag. */
  test_case(
    "every tag of the shipped programs is found",
    `Quick,
    () => {
      let compare = (name, exp) => {
        let tags = walk => {
          let found = Hash_set.Poly.create();
          walk(
            (tag: IdTagged.IdTag.t) => Hash_set.add(found, tag.ids),
            exp,
          );
          found;
        };
        let expected =
          tags((note, exp) =>
            ignore(Grammar.map_exp_annotation(note, exp))
          );
        let found = tags(Exp.each_tag);
        check(
          list(list(string)),
          name ++ ", missed",
          [],
          Hash_set.to_list(Hash_set.diff(expected, found))
          |> List.map(~f=List.map(~f=Id.to_string)),
        );
        Hash_set.length(expected);
      };
      let programs = Lazy.force(programs);
      let count =
        List.sum(
          (module Int),
          programs,
          ~f=((file, exp)) => {
            let (_, elab) = StandaloneProgram.statics_and_elab(exp);
            compare(file, exp) + compare(file ++ ", elaborated", elab);
          },
        );
      check(bool, "there are programs", true, count > 10_000);
      let of_source = src =>
        compare(
          src,
          Parser.to_term(~root=Exp, src) |> Option.value_exn(~message=src),
        );
      List.iter(
        [
          "[] |- A /\\ B",
          "case ? | (Some(x) : + Some(Int)) => (x : {let a : Int}) end",
          "type T = + A(Int) + B in fun (x : T, (y : [proof(1 == 1)])) -> ?",
        ],
        ~f=src =>
        ignore(of_source(src): int)
      );
      ignore(
        compare(
          "a closure",
          evaluate(
            snd(statics("let a = Some(1) in fun (x : Option(Int)) -> a")),
          ),
        ): int,
      );
    },
  ),
  /* Of an object in two places, statics has what it has of two objects. */
  test_case(
    "a type object in two places has the info of either",
    `Quick,
    () => {
      let var = x => t(Var(TyVar.of_written(x)));
      let part =
        t(
          Prod(
            List.concat(
              List.init(20, ~f=_ =>
                [
                  t(List(int_ty())),
                  t(TypParamAp(var("Option"), var("Unbound"))),
                  t(TypParamAp(int_ty(), var("Option"))),
                ]
              ),
            ),
          ),
        );
      let copy = Exp.replace_all_ids_typ(part);
      let infos = ty =>
        Statics.utyp_to_info_map(
          ~ctx=Builtins.ctx_init(Some(Int)),
          ~ancestors=[],
          ty,
          Id.Map.empty,
        )
        |> snd;
      let ids = ty => {
        let ids = ref([]);
        TypWalk.each(ty => ids := [Typ.rep_id(ty), ...ids^], ty);
        ids^;
      };
      let said = (infos, id) =>
        switch (Id.Map.find(infos, id)) {
        | Some(Info.InfoTyp(info)) =>
          Info.show_typ({
            ...info,
            user_term: Typ.temp(Unknown(Internal)),
            ancestors: [],
            ctx: Ctx.empty,
          })
        | _ => fail("no info")
        };
      /* The shared object is gone through a second time, and there under another
         expectation than the copy is: as a part, as an argument. */
      let once = infos(t(Arrow(part, copy)));
      let shared = infos(t(Arrow(part, t(Prod([part, part])))));
      List.iter2_exn(
        ids(part),
        ids(copy),
        ~f=(id, copied) => {
          check(string, "alone", said(once, copied), said(once, id));
          check(string, "shared", said(once, id), said(shared, id));
        },
      );
    },
  ),
  /* A name in a signature is not among a type's names (TypWalk.free_vars). */
  test_case(
    "a signature under a binder and outside",
    `Quick,
    () => {
      let sig_ =
        t(
          Sig([
            IdTagged.fresh(
              SigLet(
                Pat.fresh(
                  Asc(
                    Pat.fresh(Var("x")),
                    t(Var(TyVar.of_written("T"))),
                  ),
                ),
              ): TermBase.Sig.term,
            ),
          ]),
        );
      let padding = List.init(60, ~f=_ => int_ty());
      let unbound = ty =>
        Statics.utyp_to_info_map(
          ~ctx=Builtins.ctx_init(Some(Int)),
          ~ancestors=[],
          ty,
          Id.Map.empty,
        )
        |> snd
        |> Id.Map.data
        |> List.count(
             ~f=
               fun
               | Info.InfoTyp({ marks: [_, ..._], _ }) => true
               | _ => false,
           );
      let poly = t(Poly(TPat.fresh(Var(TyVar.of_written("T"))), sig_));
      check(int, "bound", 0, unbound(t(Prod(padding @ [poly]))));
      check(
        int,
        "outside, after",
        1,
        unbound(t(Prod(padding @ [poly, sig_]))),
      );
    },
  ),
];

/* The editor sends a program to its worker, and gets back what it came to, with
   Marshal, which writes an object once and keeps it one. */
let objects = (exp: Exp.t): int => {
  let seen = ObjectTable.create();
  let count = ref(0);
  let rec go = ty =>
    ObjectTable.find_or_add(
      seen,
      ty,
      () => {
        incr(count);
        List.iter(TypWalk.parts(ty), ~f=go);
      },
    );
  ignore(
    Exp.map_term(
      ~f_typ=
        (_, ty) => {
          go(ty);
          ty;
        },
      exp,
    ),
  );
  count^;
};
let messages =
  test_case(
    "messages to the worker and back",
    `Quick,
    () => {
      module Encoding = WorkerServer.Active;
      let bytes = Byte_units.bytes_int_exn;
      let sizes = n => {
        let (expr, eval_info_map) =
          StandaloneProgram.prepare(parse(program(nest, "?", n)));
        let request =
          Encoding.encode_request(
            Evaluate({
              request_id: 1,
              batch: [
                (
                  "cell",
                  {
                    expr,
                    eval_info_map,
                    prev: IncrEval.empty,
                  },
                ),
              ],
            }),
          );
        let WorkerServer.ClientMessage.Evaluate({ batch, _ }) =
          Encoding.decode_request(request);
        let sent = snd(List.hd_exn(batch));
        check(int, "sent as shared", objects(expr), objects(sent.expr));
        let value = WorkerServer.evaluate_sync(sent);
        let result = (value: WorkerServer.Response.value) =>
          switch (value) {
          | Ok((exp, _)) => exp
          | Error(_) => fail("no result")
          };
        let response =
          Encoding.encode_response(
            Result({
              request_id: 1,
              response: [("cell", value)],
              eval_time: Time_ns.Span.zero,
            }),
          );
        switch (Encoding.decode_response(response)) {
        | Result({ response: [(_, back)], _ }) =>
          check(
            int,
            "back as shared",
            objects(result(value)),
            objects(result(back)),
          )
        | _ => fail("no response")
        };
        (
          bytes(Encoding.size_request(request)),
          bytes(Encoding.size_response(response)),
        );
      };
      let (sent, back) = sizes(10);
      let (sent', back') = sizes(20);
      let grows = Printf.sprintf("%s: %d bytes, then %d");
      check(bool, grows("sent", sent, sent'), true, sent' <= 3 * sent);
      check(bool, grows("back", back, back'), true, back' <= 3 * back);
    },
  );

let tests = ("NestedTypes", table @ cuts @ walks @ [messages]);
