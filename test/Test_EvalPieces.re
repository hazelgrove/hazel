open Alcotest;
open Haz3lcore;
open Language;
open Poly;

/* The eval request in pieces: after every edit the worker composes the
   program a whole request would carry, posting only the changed pieces;
   a piece it lacks or that doesn't match its hash gets the request
   posted whole; and evaluation reads the same */

module Split = Web.EvalSplit;
module Client = Web.WorkerClient;
module Parity = Test_DefStaticsParity;
module Delta = Test_DefStaticsDelta;

let settings = CoreSettings.on;

/* structural equality, a memo of the pairs found equal so that shared
   subterms are compared once (the whole program, and every root entry's
   suffix of it). a pair counts as equal while its fields are compared:
   one found unequal fails the test, so no later check reads the memo */
type same = {same: 'a. ('a, 'a) => bool};
let same_graph = (): same => {
  let memo =
    Js_of_ocaml.Js.Unsafe.new_obj(
      Js_of_ocaml.Js.Unsafe.pure_js_expr("Map"),
      [||],
    );
  let paired = (a: Stdlib.Obj.t, b: Stdlib.Obj.t): bool =>
    phys_equal(
      Js_of_ocaml.Js.Unsafe.meth_call(
        memo,
        "get",
        [|Js_of_ocaml.Js.Unsafe.inject(a)|],
      ),
      b,
    );
  let pair = (a: Stdlib.Obj.t, b: Stdlib.Obj.t): unit =>
    ignore(
      Js_of_ocaml.Js.Unsafe.meth_call(
        memo,
        "set",
        [|
          Js_of_ocaml.Js.Unsafe.inject(a),
          Js_of_ocaml.Js.Unsafe.inject(b),
        |],
      ),
    );
  let rec go = (a: Stdlib.Obj.t, b: Stdlib.Obj.t): bool =>
    phys_equal(a, b)
    || (
      if (Stdlib.Obj.is_int(a) || Stdlib.Obj.is_int(b)) {
        a == b;
      } else if (Stdlib.Obj.tag(a) != Stdlib.Obj.tag(b)) {
        false;
      } else if (Stdlib.Obj.tag(a) >= Stdlib.Obj.no_scan_tag) {
        Poly.compare(a, b) == 0;
      } else if (Stdlib.Obj.size(a) != Stdlib.Obj.size(b)) {
        false;
      } else if (paired(a, b)) {
        true;
      } else {
        pair(a, b);
        let n = Stdlib.Obj.size(a);
        let rec fields = i =>
          i >= n
          || go(Stdlib.Obj.field(a, i), Stdlib.Obj.field(b, i))
          && fields(i + 1);
        fields(0);
      }
    );
  { same: (x, y) => go(Stdlib.Obj.repr(x), Stdlib.Obj.repr(y)) };
};

/* the program's last expression, which the tests probe for its value */
let tail_id = (term: Exp.t): Id.t => {
  let rec tail_of = (e: Exp.t) =>
    switch (e.term) {
    | Let(_, _, body)
    | TyAlias(_, _, body)
    | ModuleExp(_, _, body)
    | Use(_, body)
    | Theorem(_, _, body)
    | Seq(_, body) => tail_of(body)
    | _ => e
    };
  Exp.rep_id(tail_of(term));
};

/* statics as the editor computes them, the last expression probed */
let statics_of = (term: Exp.t): CachedStatics.t => {
  let probe_ids = Id.Map.singleton(tail_id(term), ());
  CachedStatics.of_def_statics(
    ~settings,
    ~probe_ids,
    term,
    DefStatics.calc_auto(~settings, ~probe_ids, term),
  );
};

/* what the base posted: the whole program */
let whole = (st: CachedStatics.t): (Exp.t, EvalInfo.t) => (
  st.elaborated,
  EvalInfo.of_info_map(
    ~probe_all=settings.probe_all,
    ~targets=st.targets,
    st.info_map,
  ),
);

let request_of = (st: CachedStatics.t): WorkerServer.Request.t => {
  request_id: 1,
  batch: [
    (
      "",
      {
        program:
          Split.program(
            ~probe_all=settings.probe_all,
            ~targets=st.targets,
            st,
          ),
        prev: UseResident,
        stream: Full,
      },
    ),
  ],
};

/* a new worker, and the client's view of it */
let fresh_worker = () => {
  Stdlib.Hashtbl.reset(WorkerServer.held);
  Stdlib.Hashtbl.reset(Client.held);
};

/* posted as the client posts it, across the encoding */
let post =
    (~full=false, request: WorkerServer.Request.t): WorkerServer.Posted.t => {
  let posted = Client.posted_of(~full, request);
  Client.hold(request);
  switch (
    WorkerServer.Active.decode_request(
      WorkerServer.Active.encode_request(Evaluate(posted)),
    )
  ) {
  | Evaluate(posted) => posted
  };
};

let composed = (r: WorkerServer.received): WorkerServer.Evaluation.value =>
  switch (r) {
  | Composed({ batch: [(_, v)], _ }) => v
  | Composed(_) => fail("a batch of other than one")
  | Missing(keys) =>
    fail(
      "missing "
      ++ String.concat(~sep=", ", List.map(~f=EvalPieces.show_key, keys)),
    )
  | Malformed(why) => fail("malformed: " ++ why)
  };

/* the worker's program is the whole request's, and the program went in
   pieces */
let check_exact =
    (name, st: CachedStatics.t, v: WorkerServer.Evaluation.value) => {
  let (expr, info) = whole(st);
  let { same } = same_graph();
  check(option(string), name ++ ": in pieces", None, Split.went_whole^);
  check(bool, name ++ ": the program", true, same(expr, v.expr));
  check(
    int,
    name ++ ": eval info entries",
    Id.Map.length(info.statics),
    Id.Map.length(v.eval_info_map.statics),
  );
  check(
    bool,
    name ++ ": eval info",
    true,
    same(
      Id.Map.to_alist(info.statics),
      Id.Map.to_alist(v.eval_info_map.statics),
    ),
  );
  check(
    bool,
    name ++ ": targets",
    true,
    same(
      Id.Map.to_alist(info.targets),
      Id.Map.to_alist(v.eval_info_map.targets),
    ),
  );
};

/* each step's program through one worker, from a fresh one */
let script = (~root=Sort.Exp, src: string, steps: list(Parity.step), ()) => {
  fresh_worker();
  let term_of = seg => MakeTerm.Incr.term_of_root(~root, seg);
  let run = (name, seg) => {
    let st = statics_of(term_of(seg));
    check_exact(
      name,
      st,
      composed(WorkerServer.receive(post(request_of(st)))),
    );
  };
  let seg = CorpusUtil.seg_of(~root, src);
  run("step 0", seg);
  ignore(
    List.fold_left(
      ~f=
        ((i, seg), s: Parity.step) => {
          let seg = s.edit(~root, seg);
          run("step " ++ string_of_int(i), seg);
          (i + 1, seg);
        },
      ~init=(1, seg),
      steps,
    ),
  );
};

/* typed key by key after [after]'s line: mid-typing states */
let typed = (~root, src, after, keys, ()) => {
  module MC = Test_ModuleCompletion;
  fresh_worker();
  let run = (name, z) => {
    let st =
      statics_of(
        MakeTerm.semantic_term(~root, MakeTerm.semantic_source(z)),
      );
    check_exact(
      name,
      st,
      composed(WorkerServer.receive(post(request_of(st)))),
    );
  };
  let z = MC.at_line(~root, src, after);
  run("untyped", z);
  ignore(
    List.fold_left(
      ~f=
        ((z, typed), c) => {
          let z = MC.perform(~root, z, Insert(c));
          let typed = typed ++ c;
          run(Stdlib.String.escaped(typed), z);
          (z, typed);
        },
      ~init=(z, ""),
      List.map(
        ~f=String.make(1),
        Stdlib.List.of_seq(Stdlib.String.to_seq(keys)),
      ),
    ),
  );
};

/* List to `cons` (OpenMember's short_src) */
let list_src = (~root) => ModHarness.short_src(~root);

/* [src]'s module body as the only member of [depth] modules */
let nest = (~depth, src: string): string =>
  List.fold_left(
    ~f=
      (src, i) =>
        "module Nest" ++ string_of_int(i) ++ " = {\n" ++ src ++ "\n}",
    ~init=src,
    List.init(depth, ~f=Fn.id),
  );

/* a literal retyped and back */
let back_and_forth = (~at=?, needle, repl) => [
  Parity.token(~at?, ~keep_id=true, needle, repl),
  Parity.token(~at?, ~keep_id=true, repl, needle),
];

let mega = (~root, file, steps) =>
  script(~root, Option.value_exn(CorpusUtil.mega_src(file)), steps);

/* a module's members of every kind, its value their bindings: a type
   member (none), a function, a destructuring, a sub-module, a sealed
   one, a let chain, a test, and a member shadowing one the earlier ones
   read */
let kinds = "type T = Int;
let a : T = 1;
let f(x) = x + a;
let (b, c) = (2, 3);
module N = {
  let d = 4;
  let g(y) = y * d
};
module S : { let e : Int } = { let e = 5 };
let q = 1 in q + a;
test f(1) == 2 end;
let a = a + 10;
let h = N.g(b) + S.e + a";

let kinds_in_module = "module M = {\n" ++ kinds ++ "\n} in\nM.h";

/* [kinds]' edits */
let kinds_steps =
  back_and_forth(~at=`First, "1", "7")
  @ back_and_forth(~at=`First, "Int", "Bool")
  @ [
    Parity.token(~at=`First, ~keep_id=true, "4", "6"),
    Parity.token(~at=`First, ~keep_id=true, "5", "8"),
  ];

let exact_tests =
  [
    test_case(
      "Mega 1k: retypes",
      `Quick,
      mega(
        ~root=Exp,
        "mega-1k.hz",
        Parity.mega_steps @ back_and_forth(~at=`Last, "9", "8"),
      ),
    ),
    test_case(
      "Mega-Mod 1k: the same at a Mod root",
      `Quick,
      mega(
        ~root=Mod,
        "mega-mod-1k.hz",
        Parity.mega_steps @ back_and_forth(~at=`Last, "9", "8"),
      ),
    ),
    test_case(
      "Mega 4k: retypes top, middle and end, and back",
      `Slow,
      mega(
        ~root=Exp,
        "mega-4k.hz",
        back_and_forth(~at=`First, "60", "61")
        @ back_and_forth(~at=`First, "2104", "2105")
        @ back_and_forth(~at=`Last, "87", "88"),
      ),
    ),
    test_case(
      "the List module at a Mod root",
      `Quick,
      script(
        ~root=Mod,
        list_src(~root=Mod),
        back_and_forth(~at=`First, "0", "5")
        @ [Parity.token(~at=`First, "length", "size")],
      ),
    ),
    test_case(
      "the List module at an Exp root",
      `Quick,
      script(
        ~root=Exp,
        list_src(~root=Exp),
        back_and_forth(~at=`First, "0", "5"),
      ),
    ),
    test_case(
      "a lib-like program: member edits",
      `Slow,
      script(~root=Mod, Delta.lib, Delta.lib_edits),
    ),
    test_case(
      "the lib-like program in a module at an Exp root",
      `Quick,
      script(
        "module Wrap = {\n" ++ Delta.lib ++ "\n} in\nWrap.List.length([1])",
        [
          Parity.token(~at=`First, ~keep_id=true, "0", "5"),
          Parity.token("reverse", "rev"),
        ],
      ),
    ),
    test_case(
      "List one and two modules deep, at a Mod root",
      `Slow,
      () => {
        script(
          ~root=Mod,
          nest(~depth=1, list_src(~root=Mod)),
          back_and_forth(~at=`First, "0", "5"),
          (),
        );
        script(
          ~root=Mod,
          nest(~depth=2, list_src(~root=Mod)),
          back_and_forth(~at=`Last, "1", "2"),
          (),
        );
      },
    ),
    test_case(
      "Mega-Mod 1k's items as one module's members, two deep",
      `Quick,
      script(
        ~root=Mod,
        nest(
          ~depth=2,
          Option.value_exn(CorpusUtil.mega_src("mega-mod-1k.hz")),
        ),
        back_and_forth(~at=`Last, "9", "8"),
      ),
    ),
    test_case(
      "a module's members of every kind, at a Mod root",
      `Quick,
      script(~root=Mod, kinds, kinds_steps),
    ),
    test_case(
      "... in a module at an Exp root",
      `Quick,
      script(kinds_in_module, kinds_steps),
    ),
    test_case(
      "sealed modules: met, unmet (whole) and met again",
      `Quick,
      script(
        "module M : {type T = Int; let x : T; let y : Int} = {\n  type T = Int;\n  let x = 0;\n  let y = x + 1\n} in\nM.y",
        back_and_forth(~at=`First, "0", "5")
        @ back_and_forth(~at=`Last, "Int", "Bool")
        @ back_and_forth(~at=`Last, "y", "z"),
      ),
    ),
  ]
  @ List.map(
      ~f=
        ((name, root, src, after, keys)) =>
          test_case(
            "typed: " ++ name,
            `Quick,
            typed(~root, src, after, keys),
          ),
      Delta.moved_ids,
    )
  @ [
    test_case("edge and mid-typing programs", `Quick, () =>
      List.iter(
        ~f=
          ((name, src)) =>
            switch (CorpusUtil.parse(src)) {
            | Some(seg) =>
              fresh_worker();
              let st =
                statics_of(MakeTerm.Incr.term_of_root(~root=Exp, seg));
              check_exact(
                name,
                st,
                composed(WorkerServer.receive(post(request_of(st)))),
              );
            | None => ()
            },
        CorpusUtil.edge_programs @ CorpusUtil.incomplete_programs,
      )
    ),
  ];

/* the tile [needle] names first: its term's id */
let token_id = (needle: string, seg: Segment.t): Id.t => {
  let rec go = (seg: Segment.t) =>
    List.find_map(
      ~f=
        (p: Piece.t) =>
          switch (p) {
          | Tile(t) when Tile.label(t) == [needle] => Some(t.id)
          | Tile(t) => List.find_map(~f=go, t.children)
          | _ => None
          },
      seg,
    );
  switch (go(seg)) {
  | Some(id) => id
  | None => fail("no token " ++ needle)
  };
};

/* the item, a member at whatever depth, whose own map has [id] */
let owner = (id: Id.t, ds: DefStatics.t): Id.t => {
  let rec find = (items: list(DefStatics.item)) =>
    List.find_map(
      ~f=
        (it: DefStatics.item) =>
          switch (find(it.d_members)) {
          | Some(_) as found => found
          | None => Id.Map.mem(it.d_map, id) ? Some(it.d_id) : None
          },
      items,
    );
  switch (find(ds.items)) {
  | Some(id) => id
  | None => fail("no item has it")
  };
};

/* a literal retyped in a member: only that member's piece is cut again,
   and only it is posted */
let member_edit = (~root, src, needle, repl, ()) => {
  fresh_worker();
  let term_of = seg => MakeTerm.Incr.term_of_root(~root, seg);
  let seg = CorpusUtil.seg_of(~root, src);
  let st = statics_of(term_of(seg));
  ignore(WorkerServer.receive(post(request_of(st))));
  let id = token_id(needle, seg);
  let seg =
    fst(
      CorpusUtil.edit_token(~at=`First, ~keep_id=true, ~needle, ~repl, seg),
    );
  let st = statics_of(term_of(seg));
  let request = request_of(st);
  let ds = Option.value_exn(DefStatics.cached(term_of(seg)));
  let member = owner(id, ds);
  check(
    bool,
    "a member's piece",
    false,
    List.exists(~f=(it: DefStatics.item) => it.d_id == member, ds.items),
  );
  check(
    list(string),
    "re-encoded",
    [EvalPieces.show_key(Item(member))],
    List.map(~f=EvalPieces.show_key, Split.encoded^),
  );
  let posted = post(request);
  check(int, "posted pieces", 1, List.length(posted.pieces));
  check_exact("after", st, composed(WorkerServer.receive(posted)));
};

let encoding_tests = [
  test_case(
    "a member's literal re-encodes only that member: List at a Mod root",
    `Quick,
    member_edit(~root=Mod, list_src(~root=Mod), "0", "5"),
  ),
  test_case(
    "... List two modules deep",
    `Quick,
    member_edit(~root=Mod, nest(~depth=2, list_src(~root=Mod)), "0", "5"),
  ),
  test_case(
    "... List in a module at an Exp root",
    `Quick,
    member_edit(
      ~root=Exp,
      "module Wrap = {\n"
      ++ list_src(~root=Mod)
      ++ "\n} in\nWrap.List.length([1])",
      "0",
      "5",
    ),
  ),
  test_case(
    "... a module sealed with a signature",
    `Quick,
    member_edit(
      ~root=Exp,
      "module M : {let x : Int; let y : Int} = {\n  let x = 0;\n  let y = x + 1\n} in\nM.y",
      "0",
      "5",
    ),
  ),
  /* one member re-encoded is the same claim at 1k; the Mega 4k script
     composes 4k's pieces */
  test_case(
    "... Mega 1k",
    `Quick,
    member_edit(
      ~root=Exp,
      Option.value_exn(CorpusUtil.mega_src("mega-1k.hz")),
      "180",
      "181",
    ),
  ),
];

/* the protocol: whatever the worker holds, it composes the request's
   program or asks for every piece */
let protocol = () => {
  let term_of = seg => MakeTerm.Incr.term_of_root(~root=Mod, seg);
  let seg0 = CorpusUtil.seg_of(~root=Mod, list_src(~root=Mod));
  let edit = (~at, seg, needle, repl) =>
    fst(CorpusUtil.edit_token(~at, ~keep_id=true, ~needle, ~repl, seg));
  /* two members' edits: the second request reuses the first's piece */
  let seg1 = edit(~at=`First, seg0, "0", "5");
  let seg2 = edit(~at=`Last, seg1, "1", "2");
  let st0 = statics_of(term_of(seg0));
  let r0 = request_of(st0);
  let st1 = statics_of(term_of(seg1));
  let r1 = request_of(st1);
  let st2 = statics_of(term_of(seg2));
  let r2 = request_of(st2);
  let missing = (what, r: WorkerServer.received) =>
    switch (r) {
    | Missing([_, ..._]) => ()
    | _ => fail(what ++ ": composed without the piece")
    };
  /* in order: each delta composes */
  fresh_worker();
  check_exact("first", st0, composed(WorkerServer.receive(post(r0))));
  check_exact("delta", st1, composed(WorkerServer.receive(post(r1))));
  /* a restarted worker holds nothing: asked, the client posts all */
  Stdlib.Hashtbl.reset(WorkerServer.held);
  missing("restarted", WorkerServer.receive(post(r2)));
  check_exact(
    "restarted, posted whole",
    st2,
    composed(WorkerServer.receive(post(~full=true, r2))),
  );
  /* a dropped message: the next one names its pieces */
  fresh_worker();
  ignore(WorkerServer.receive(post(r0)));
  /* posted, never received */
  ignore(post(r1));
  missing("after a dropped one", WorkerServer.receive(post(r2)));
  check_exact(
    "after a dropped one, posted whole",
    st2,
    composed(WorkerServer.receive(post(~full=true, r2))),
  );
  /* out of order: the later one first */
  fresh_worker();
  ignore(WorkerServer.receive(post(r0)));
  let p1 = post(r1);
  let p2 = post(r2);
  missing("out of order", WorkerServer.receive(p2));
  ignore(WorkerServer.receive(p1));
  check_exact(
    "out of order, posted whole",
    st2,
    composed(WorkerServer.receive(post(~full=true, r2))),
  );
  /* a piece whose bytes don't match its hash isn't taken */
  fresh_worker();
  ignore(WorkerServer.receive(post(r0)));
  let p1 = post(r1);
  let corrupt = (bytes: string) =>
    String.mapi(bytes, ~f=(i, c) =>
      i == String.length(bytes) - 1
        ? Char.of_int_exn(Char.to_int(c) lxor 1) : c
    );
  missing(
    "a mismatched piece",
    WorkerServer.receive({
      ...p1,
      pieces: List.map(~f=((h, bytes)) => (h, corrupt(bytes)), p1.pieces),
    }),
  );
  check_exact(
    "a mismatched piece, posted whole",
    st1,
    composed(WorkerServer.receive(post(~full=true, r1))),
  );
};

/* evaluation reads the same from the composed program as from the
   whole: the value (the last expression's probe), the tests and every probe's samples */
let evaluate = ((expr, eval_info): (Exp.t, EvalInfo.t)) =>
  switch (Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, expr)) {
  | (value, state) => Ok((value, state))
  | exception exn => Error(Exn.to_string(exn))
  };

/* type names by the order their binding sites first occur: each evaluation
   gives its result's binders ids of its own (Exp.replace_all_ids), which the
   names that mention them carry */
let sites_in_order = (e: Exp.t): Exp.t => {
  let sites = ref(Id.Map.empty);
  let name = (x: TyVar.t): TyVar.t =>
    switch (TyVar.site(x)) {
    | Some(Binder(id)) =>
      let n =
        switch (Id.Map.find(sites^, id)) {
        | Some(n) => n
        | None =>
          let n = Id.Map.length(sites^);
          sites := Id.Map.set(sites^, ~key=id, ~data=n);
          n;
        };
      TyVar.at(TyVar.written(x), Opened(n));
    | Some(Builtin | Opened(_))
    | None => x
    };
  Exp.map_term(
    ~f_typ=
      (continue, ty: Typ.t) =>
        switch (ty.term) {
        | Var(x) => {
            ...ty,
            term: Var(name(x)),
          }
        | _ => continue(ty)
        },
    ~f_tpat=
      (continue, tp: TPat.t) =>
        switch (tp.term) {
        | Var(x) => {
            ...tp,
            term: Var(name(x)),
          }
        | _ => continue(tp)
        },
    e,
  );
};

/* values as the worker ships them: closures without their environments
   (which hold ids minted per evaluation) */
let shipped = e => sites_in_order(TermPrune.prune_closure_envs(e));

/* the projection as the base made it: every use, "$hole" ones too */
let with_holes = (st: CachedStatics.t): (Exp.t, EvalInfo.t) => {
  let w = EvalInfo.witnessing(~probe_all=settings.probe_all);
  (
    st.elaborated,
    {
      statics:
        Id.Map.filter_map(st.info_map, ~f=(info: Info.t) =>
          switch (info) {
          | InfoExp({ co_ctx, _ }) =>
            EvalInfo.entry_of_info(w, info)
            |> Option.map(~f=(e: EvalInfo.entry) =>
                 {
                   ...e,
                   co_ctx,
                 }
               )
          | _ => None
          }
        ),
      targets: st.targets,
    },
  );
};

/* two evaluations' value, tests and samples */
let compare_results = (name, a, b) => {
  switch (a, b) {
  | (Ok((value, state)), Ok((value', state'))) =>
    check(
      bool,
      name ++ ": value",
      true,
      Exp.fast_equal_with_annotations(shipped(value), shipped(value')),
    );
    check(
      list(pair(string, string)),
      name ++ ": tests",
      Parity.tests_of(state),
      Parity.tests_of(state'),
    );
    let samples = (s: EvaluatorState.t) =>
      Id.Map.to_alist(s.probes)
      |> List.map(~f=((id, samples)) =>
           (
             Id.show(id),
             List.map(~f=(x: Sample.t) => shipped(x.value), samples),
           )
         );
    let (ps, ps') = (samples(state), samples(state'));
    check(
      list(string),
      name ++ ": probes",
      List.map(~f=fst, ps),
      List.map(~f=fst, ps'),
    );
    List.iter2_exn(ps, ps', ~f=((id, xs), (_, ys)) =>
      check(
        bool,
        name ++ ": samples at " ++ id,
        true,
        List.length(xs) == List.length(ys)
        && List.for_all2_exn(xs, ys, ~f=Exp.fast_equal_with_annotations),
      )
    );
  | (Error(e), Error(e')) => check(string, name ++ ": error", e, e')
  | _ => fail(name ++ ": one evaluated, the other raised")
  };
};

let same_results = (name, st: CachedStatics.t) => {
  fresh_worker();
  let v = composed(WorkerServer.receive(post(request_of(st))));
  let as_whole = evaluate(whole(st));
  /* as before the split: the base's projection, whole */
  compare_results(
    name ++ " (without $hole)",
    evaluate(with_holes(st)),
    as_whole,
  );
  compare_results(
    name ++ " (in pieces)",
    as_whole,
    evaluate((v.expr, v.eval_info_map)),
  );
};

let results = () => {
  let n = ref(0);
  List.iter(
    ~f=
      ((path, src)) =>
        switch (CorpusUtil.parse(src)) {
        | Some(seg) =>
          same_results(
            path,
            statics_of(MakeTerm.Incr.term_of_root(~root=Exp, seg)),
          );
          incr(n);
        | None => ()
        },
    CorpusUtil.slide_corpus(),
  );
  check(bool, "the corpus was there", true, n^ >= 40);
  /* Mega-Mod 1k is Mega 1k at a Mod root, which List and lib cover: its
     last expression's probe samples the whole module, ~20s to evaluate and compare */
  List.iter(
    ~f=
      ((name, root, src)) =>
        same_results(
          name,
          statics_of(
            MakeTerm.Incr.term_of_root(~root, CorpusUtil.seg_of(~root, src)),
          ),
        ),
    [
      ("List (Mod)", Sort.Mod, list_src(~root=Mod)),
      ("lib (Mod)", Sort.Mod, Delta.lib),
      ("members of every kind (Mod)", Sort.Mod, kinds),
      ("members of every kind (Exp)", Sort.Exp, kinds_in_module),
      (
        "Mega 1k",
        Sort.Exp,
        Option.value_exn(CorpusUtil.mega_src("mega-1k.hz")),
      ),
    ],
  );
};

let tests = (
  "EvalPieces",
  exact_tests
  @ encoding_tests
  @ [
    test_case(
      "missing, restarted, dropped, out of order, mismatched",
      `Quick,
      protocol,
    ),
    test_case(
      "evaluation reads the same: tests, probes, the value",
      `Slow,
      results,
    ),
  ],
);
