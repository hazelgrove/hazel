open Language;
open Haz3lcore;

let settings = CoreSettings.on;

let parse_zipper = (s: string): Zipper.t =>
  Option.value_exn(Parser.to_zipper(~root=Exp, s));

let cache_of = (z: Zipper.t): CachedStatics.t =>
  CachedStatics.init(
    ~settings,
    ~is_dynamic_term=false,
    ~stitch=Fun.id,
    ~root=Exp,
    z,
  );

let act = (z: Zipper.t, a: Action.t): Zipper.t => {
  let e = Editor.Model.mk(~root=Exp, z);
  switch (
    Perform.go(
      ~settings,
      ~statics=CachedStatics.empty,
      ~syntax=e.syntax,
      ~root=Exp,
      a,
      e.state,
    )
  ) {
  | Ok(z') => z'
  | Error(_) => z
  };
};

/* PageStatics.of_cache / local agrees with direct Statics.Map reads across
   expressions, labeled tuples, and new module type/value paths (M.T, M.x). */
let agreement_and_module_paths = () => {
  let code = "module M = { type T = Int; let x : T = 1 } in let y : M.T = M.x in y";
  let z = parse_zipper(code);
  let cached = cache_of(z);
  let ps = PageStatics.of_cache(cached);
  Alcotest.(check(bool))("not pending", false, PageStatics.pending(ps));
  Alcotest.(check(int))(
    "count matches info_map length",
    Id.Map.length(cached.info_map),
    PageStatics.count(ps),
  );
  Alcotest.(check(option(string)))(
    "checking is None when current",
    None,
    PageStatics.checking(ps),
  );
  let checked_path_select = ref(false);
  Id.Map.iteri(
    cached.info_map,
    ~f=(~key as id, ~data as info) => {
      Alcotest.(check(bool))(
        "lookup agrees",
        true,
        Option.exists(
          PageStatics.optional(PageStatics.lookup(id, ps)),
          ~f=phys_equal(info),
        ),
      );
      Alcotest.(check(bool))(
        "binding agrees",
        true,
        Option.equal(
          Id.equal,
          PageStatics.optional(PageStatics.binding(ps, id)),
          Statics.Map.binding_site_of(cached.info_map, info),
        ),
      );
      switch (info) {
      | Info.InfoTyp({ user_term: { term: Path(Select(_, _, _)), _ }, _ }) =>
        checked_path_select := true;
        let b = PageStatics.optional(PageStatics.binding(ps, id));
        Alcotest.(check(bool))(
          "M.T resolves to type T binding",
          true,
          Option.is_some(b),
        );
        switch (PageStatics.sites(ps, id)) {
        | Current(_, sites) =>
          Alcotest.(check(bool))(
            "M.T highlights at least the binder T",
            true,
            !List.is_empty(sites),
          )
        | Pending(_) => Alcotest.fail("unexpected Pending")
        };
      | _ => ()
      };
    },
  );
  Alcotest.(check(bool))(
    "exercised Path(Select(_, _, label)) for M.T",
    true,
    checked_path_select^,
  );
};

/* During a deferred edit, untouched definitions (including untouched module
   members) keep their error marks while edited tokens lose stale marks. */
let calm_and_sibling_marks = () => {
  /* First member has a type error; second member is valid, then edited. */
  let z0 =
    parse_zipper("module M = { let bad : Int = true; let ok = 1 } in M.ok");
  let cached = cache_of(z0);
  Alcotest.(check(bool))(
    "initial program has at least one error",
    true,
    !List.is_empty(cached.error_ids),
  );
  /* Edit at the end (M.ok -> M.ok + 1), leaving `let bad : Int = true` untouched. */
  let z1 = act(z0, Insert(" + 1"));
  let touched = Option.value_exn(PageStatics.touched(z1, cached));
  let deferred = PageStatics.defer(~touched, PageStatics.of_cache(cached));
  Alcotest.(check(bool))(
    "deferred is pending",
    true,
    PageStatics.pending(deferred),
  );
  Alcotest.(check(int))(
    "pending count is 0",
    0,
    PageStatics.count(deferred),
  );
  Alcotest.(check(bool))(
    "marks() hides errors while pending",
    true,
    List.is_empty(PageStatics.marks(deferred).errors),
  );
  Alcotest.(check(bool))(
    "display_marks keeps untouched member's error",
    true,
    !List.is_empty(PageStatics.display_marks(deferred).errors),
  );
  Alcotest.(check(bool))(
    "checking message shown while pending",
    true,
    Option.is_some(PageStatics.checking(deferred)),
  );
  /* Now edit an error token itself: its stale error mark must be hidden. */
  let z_err0 = parse_zipper("1 + true");
  let c_err = cache_of(z_err0);
  Alcotest.(check(bool))(
    "1 + true has error",
    true,
    !List.is_empty(c_err.error_ids),
  );
  let z_err1 = act(z_err0, Destruct(Local(Left, ByChar)));
  let t_err = Option.value_exn(PageStatics.touched(z_err1, c_err));
  let d_err = PageStatics.defer(~touched=t_err, PageStatics.of_cache(c_err));
  let err_id = List.hd_exn(c_err.error_ids);
  Alcotest.(check(bool))(
    "edited error token is marked touched",
    true,
    PageStatics.Touched.mem(t_err, err_id),
  );
  Alcotest.(check(bool))(
    "edited error token hidden in display_marks",
    false,
    List.mem(
      PageStatics.display_marks(d_err).errors,
      err_id,
      ~equal=Id.equal,
    ),
  );
};

/* Command queries return Pending while deferred; layout display still returns info. */
let pending_command_guards = () => {
  let z = parse_zipper("let x = 1 in x");
  let cached = cache_of(z);
  let id = List.hd_exn(Id.Map.keys(cached.info_map));
  let deferred = PageStatics.defer(PageStatics.of_cache(cached));
  let is_pending =
    fun
    | PageStatics.Pending(_) => true
    | PageStatics.Current(_, _) => false;
  Alcotest.(check(bool))(
    "lookup is Pending",
    true,
    is_pending(PageStatics.lookup(id, deferred)),
  );
  Alcotest.(check(bool))(
    "ty_of is Pending",
    true,
    is_pending(PageStatics.ty_of(id, deferred)),
  );
  Alcotest.(check(bool))(
    "binding is Pending",
    true,
    is_pending(PageStatics.binding(deferred, id)),
  );
  Alcotest.(check(bool))(
    "sites is Pending",
    true,
    is_pending(PageStatics.sites(deferred, id)),
  );
  Alcotest.(check(bool))(
    "display_info Layout still returns info",
    true,
    Option.is_some(PageStatics.display_info(Layout, id, deferred)),
  );
};

let tests = (
  "PageStatics",
  [
    Alcotest.test_case(
      "agreement with Statics.Map including M.T Path(Select)",
      `Quick,
      agreement_and_module_paths,
    ),
    Alcotest.test_case(
      "calm and sibling marks across deferred edits",
      `Quick,
      calm_and_sibling_marks,
    ),
    Alcotest.test_case(
      "pending command guards and layout fallback",
      `Quick,
      pending_command_guards,
    ),
  ],
);
