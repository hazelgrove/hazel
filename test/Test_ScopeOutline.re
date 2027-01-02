open Alcotest;
open Language;
open Haz3lcore;
module H = Virtual_dom_test_helpers.Node_helpers;

let draw = (~rows=10, ~query="", ctx) =>
  Web.ContextInspector.tree(
    ~globals=Test_ContextInspector.globals,
    ~width=76,
    ~rows,
    ~query,
    ctx,
  )
  |> H.unsafe_convert_exn;
let names = view =>
  H.select(view, ~selector=".context-entry .name")
  |> List.map(~f=Test_ContextInspector.text);

let bind = (ctx, name, typ) =>
  Typ.bind_var(ctx, ~name, ~typ, ~id=Id.mk(), ()) |> fst;
let builtin = Builtins.ctx_init(None);
let int = Typ.fresh(Atom(Int));

/* An inner binding wins in the search as well as the ordinary context.
   Use the same spelling as a real prelude entry and the same builtin ctx. */
let examples =
  builtin.entries
  |> List.filter_map(~f=(entry: Ctx.entry) =>
       switch (entry) {
       | VarEntry(_) => Some(ScopeOutline.name(entry))
       | TVarEntry(_)
       | ConstructorEntry(_)
       | TheoremEntry(_)
       | LivelitEntry(_) => None
       }
     )
  |> QCheck.Gen.oneof_list
  |> QCheck.make(~print=Fn.id);

let hits = (name, ctx) => {
  let (here, tail) = ScopeOutline.split(ctx);
  let select = ScopeOutline.search(~ctx, ~query=String.uppercase(name));
  select(here)
  @ select(Lazy.force(Option.value_exn(tail)))
  |> List.filter_map(~f=(e: Ctx.entry) =>
       switch (e) {
       | VarEntry({ name: found, id, _ })
           when String.equal(name, TyVar.written(found)) =>
         Some(id)
       | VarEntry(_)
       | TVarEntry(_)
       | ConstructorEntry(_)
       | TheoremEntry(_)
       | LivelitEntry(_) => None
       }
     );
};

/* Exactly the variable that the checker would look up is found. */
let search_respects_scope = name => {
  let ctx = bind(bind(builtin, name, Typ.fresh(Atom(Bool))), name, int);
  let id = (Ctx.lookup_var(ctx, name) |> Option.value_exn).id;
  List.equal(Id.equal, hits(name, ctx), [id])
  || QCheck.Test.fail_reportf("search_respects_scope: %s", name);
};

let type_examples =
  ScopeOutline.visible(builtin)
  |> List.filter_map(~f=(entry: Ctx.entry) =>
       switch (entry) {
       | TVarEntry(_) => Some(ScopeOutline.name(entry))
       | VarEntry(_)
       | ConstructorEntry(_)
       | TheoremEntry(_)
       | LivelitEntry(_) => None
       }
     )
  |> QCheck.Gen.oneof_list
  |> QCheck.make(~print=Fn.id);

let constructor_examples =
  ScopeOutline.visible(builtin)
  |> List.filter_map(~f=(entry: Ctx.entry) =>
       switch (entry) {
       | ConstructorEntry(_) => Some(ScopeOutline.name(entry))
       | VarEntry(_)
       | TVarEntry(_)
       | TheoremEntry(_)
       | LivelitEntry(_) => None
       }
     )
  |> QCheck.Gen.oneof_list
  |> QCheck.make(~print=Fn.id);

/* Shadowing a built-in type alias hides the prelude definition in search. */
let type_search_respects_scope = name => {
  let bind_type = (ctx, ty) => {
    let id = Id.mk();
    Ctx.extend_tvar(
      ctx,
      {
        name: TyVar.at(name, Binder(id)),
        in_term: TyVar.of_written(name),
        id,
        written_at: IdTagged.place_of_id(id),
        kind: Singleton(ty),
        typ_kind: Type,
      },
    );
  };
  let ctx = bind_type(bind_type(builtin, Typ.fresh(Atom(Bool))), int);
  let (here, tail) = ScopeOutline.split(ctx);
  let select = ScopeOutline.search(~ctx, ~query=String.uppercase(name));
  let found =
    select(here)
    @ select(Lazy.force(Option.value_exn(tail)))
    |> List.filter_map(~f=(e: Ctx.entry) =>
         switch (e) {
         | TVarEntry({ name: found, id, _ })
             when String.equal(name, TyVar.written(found)) =>
           Some(id)
         | TVarEntry(_)
         | VarEntry(_)
         | ConstructorEntry(_)
         | TheoremEntry(_)
         | LivelitEntry(_) => None
         }
       );
  let expected =
    Ctx.lookup_tvar_as_written(ctx, name)
    |> Option.bind(~f=Ctx.lookup_tvar_id(ctx))
    |> Option.value_exn;
  List.equal(Id.equal, found, [expected])
  || QCheck.Test.fail_reportf("type_search_respects_scope: %s", name);
};

/* Shadowing a built-in constructor with a local value hides the constructor in search. */
let constructor_search_respects_scope = name => {
  let ctx = bind(builtin, name, int);
  let (here, tail) = ScopeOutline.split(ctx);
  let select = ScopeOutline.search(~ctx, ~query=String.uppercase(name));
  let found =
    select(here)
    @ select(Lazy.force(Option.value_exn(tail)))
    |> List.filter_map(~f=(e: Ctx.entry) =>
         switch (e) {
         | VarEntry({ name: found, id, _ })
         | ConstructorEntry({ name: found, id, _ })
             when String.equal(name, TyVar.written(found)) =>
           Some(id)
         | VarEntry(_)
         | ConstructorEntry(_)
         | TVarEntry(_)
         | TheoremEntry(_)
         | LivelitEntry(_) => None
         }
       );
  let expected =
    switch (Ctx.lookup_value(ctx, name)) {
    | Some(Variable({ id, _ }) | Constructor({ id, _ })) => id
    | None => failwith("expected bound value")
    };
  List.equal(Id.equal, found, [expected])
  || QCheck.Test.fail_reportf("constructor_search_respects_scope: %s", name);
};

let built = (~count, thunk) => {
  let before = IdTagged.built^;
  let view = thunk();
  let cost = IdTagged.built^ - before;
  let n = List.length(names(view));
  Printf.printf("%d entries: %d rows, %d fresh terms\n%!", count, n, cost);
  check(bool, "visible prefix only", true, n > 0 && n <= 10);
  (n, cost);
};
let work = count => {
  let ctx =
    List.init(count, ~f=string_of_int)
    |> List.fold(~init=builtin, ~f=(ctx, n) => bind(ctx, "x" ++ n, int));
  built(~count, () => draw(ctx));
};

/* Ten times as many hidden bindings cost no extra type layouts. */
let one_screen = () => {
  let (n, small) = work(100);
  let (m, large) = work(1000);
  check(Alcotest.int, "same visible rows", n, m);
  check(bool, "bounded layout", true, large <= small + 10);
};

/* A descendant hit shows its enclosing modules and no sibling. */
let matching_path = () => {
  let nested =
    Test_TypForms.signature([
      Sig.module_item(
        "Length",
        Typ.fresh(
          Sig(Open([Sig.val_item("km", int), Sig.val_item("mile", int)])),
        ),
      ),
      Sig.val_item("marathon", int),
    ]);
  let ctx = bind(bind(builtin, "Units", nested), "distance", int);
  let plain = draw(ctx);
  check(
    list(string),
    "local first and prelude closed",
    ["distance", "module Units"],
    names(plain),
  );
  let view = draw(~query="kM", ctx) |> Test_ContextInspector.text;
  List.iter(["Units", "Length", "km"], ~f=word =>
    check(bool, view, true, String.is_substring(view, ~substring=word))
  );
  List.iter(["marathon", "mile", "distance"], ~f=word =>
    check(bool, view, false, String.is_substring(view, ~substring=word))
  );
  let prelude = draw(~query="json", ctx) |> Test_ContextInspector.text;
  check(
    bool,
    "search finds a built-in type",
    true,
    String.is_substring(prelude, ~substring="type JSON"),
  );
  check(
    list(string),
    "clearing search restores scope",
    names(plain),
    names(draw(ctx)),
  );
  /* A direct match on a module keeps nested submodules within the row budget. */
  let tight =
    draw(~rows=5, ~query="Units", ctx) |> Test_ContextInspector.text;
  check(
    bool,
    "tight direct module match stays folded: " ++ tight,
    false,
    String.is_substring(tight, ~substring="mile"),
  );
  let direct =
    draw(~rows=6, ~query="Units", ctx) |> Test_ContextInspector.text;
  check(
    bool,
    "direct module match shows its immediate member: " ++ direct,
    true,
    String.is_substring(direct, ~substring="Length"),
  );
  check(
    bool,
    "direct module match keeps nested members folded: " ++ direct,
    false,
    String.is_substring(direct, ~substring="mile"),
  );
};

/* A filtered module member still resolves references to its sibling types. */
let sibling_type_in_search = () => {
  let infos =
    Test_CursorInspector.infos(
      "type Meter = String in module Units = { type Meter = Int; let km : Meter = 1000; let mile : Meter = 1609 } in let z = Units.km in z",
    );
  let ctx =
    Test_CursorInspector.find(
      infos,
      ~f=
        fun
        | InfoExp({ user_term: { term: Var("z"), _ }, _ }) => true
        | _ => false,
    )
    |> Info.ctx_of;
  let view = draw(~query="km", ctx);
  let shown = Test_ContextInspector.text(view);
  check(
    bool,
    "resolves sibling type through its module path: " ++ shown,
    true,
    String.is_substring(shown, ~substring="Units.Meter"),
  );
  check(
    bool,
    "does not prime sibling type as unbound: " ++ shown,
    false,
    String.is_substring(shown, ~substring="Meter'"),
  );
  check(
    bool,
    "keeps in-place definition for sibling type",
    true,
    !List.is_empty(H.select(view, ~selector=".definition-name")),
  );
  /* A filtered signature with a shadowed outer type alias must stay closed
     so Naming's alias search does not raise Sig.OpenSignature. */
  let shadowed_infos =
    Test_CursorInspector.infos(
      "type T = Int in module Units = { let km : T = 1000 } in type T = Bool in let z = Units.km in z",
    );
  let shadowed_ctx =
    Test_CursorInspector.find(
      shadowed_infos,
      ~f=
        fun
        | InfoExp({ user_term: { term: Var("z"), _ }, _ }) => true
        | _ => false,
    )
    |> Info.ctx_of;
  let shadowed_shown =
    draw(~query="km", shadowed_ctx) |> Test_ContextInspector.text;
  check(
    bool,
    "renders shadowed type alias without crashing: " ++ shadowed_shown,
    true,
    String.is_substring(shadowed_shown, ~substring="km"),
  );
};

/* Two modules of one signature share its object. Each must still name its
   own hidden type. */
let shared_signature_in_search = () => {
  let infos =
    Test_CursorInspector.infos(
      "type S = { type Meter; let km : Meter } in module Pair = { module Near : S = { type Meter = Int; let km = 1 }; module Far : S = { type Meter = Int; let km = 2 } } in let z = 1 in z",
    );
  let ctx =
    Test_CursorInspector.find(
      infos,
      ~f=
        fun
        | InfoExp({ user_term: { term: Var("z"), _ }, _ }) => true
        | _ => false,
    )
    |> Info.ctx_of;
  let shown = draw(~query="km", ctx) |> Test_ContextInspector.text;
  List.iter(["Pair.Near.Meter", "Pair.Far.Meter"], ~f=path =>
    check(
      bool,
      path ++ " in " ++ shown,
      true,
      String.is_substring(shown, ~substring=path),
    )
  );
};

/* A recursive signature cut off along one cycle must not poison later
   occurrences of the same signature in the search. */
let recursive_shared_signature_in_search = () => {
  let infos =
    Test_CursorInspector.infos(
      "type A = { module Next : A; module Leaf : { let km : Int } } in module Pair = { module First : A = ?; module Second : A = ? } in let z = 1 in z",
    );
  let ctx =
    Test_CursorInspector.find(
      infos,
      ~f=
        fun
        | InfoExp({ user_term: { term: Var("z"), _ }, _ }) => true
        | _ => false,
    )
    |> Info.ctx_of;
  let shown = draw(~query="km", ctx) |> Test_ContextInspector.text;
  List.iter(["First", "Second", "Leaf", "km"], ~f=word =>
    check(
      bool,
      word ++ " in " ++ shown,
      true,
      String.is_substring(shown, ~substring=word),
    )
  );
};

/* Opening Prelude or paging a later section still steps by a full page
   even after Local names fills the initial viewport. */
let prelude_pages = () => {
  module Js = Js_of_ocaml.Js;
  let nothing = Js.Unsafe.inject(Js.wrap_callback(() => ()));
  let click_more = view =>
    view
    |> H.select_first_exn(~selector=".more")
    |> H.trigger(
         ~event_name="onclick",
         ~extra_fields=[
           (
             "currentTarget",
             Js.Unsafe.inject(
               Js.Unsafe.obj([|
                 (
                   "closest",
                   Js.Unsafe.inject(Js.wrap_callback(_ => Js.null)),
                 ),
               |]),
             ),
           ),
           ("altKey", Js.Unsafe.inject(Js._false)),
           ("metaKey", Js.Unsafe.inject(Js._false)),
           ("shiftKey", Js.Unsafe.inject(Js._false)),
           ("ctrlKey", Js.Unsafe.inject(Js._false)),
           ("stopPropagation", nothing),
           ("preventDefault", nothing),
         ],
       );
  let globals = {
    ...Test_ContextInspector.globals,
    inject_global: _ => Ui_effect.Ignore,
  };
  let draw = ctx =>
    Web.ContextInspector.tree(~globals, ~width=76, ~rows=10, ~query="", ctx)
    |> H.unsafe_convert_exn;
  let prelude_of = view =>
    H.select(view, ~selector=".context-section") |> List.last_exn;
  let count = section =>
    List.length(H.select(section, ~selector=".context-entry"));
  Web.ContextInspector.in_editor("prelude-pages");
  let ctx =
    List.init(15, ~f=string_of_int)
    |> List.fold(~init=builtin, ~f=(ctx, n) => bind(ctx, "x" ++ n, int));
  Test_ProbeDrawer.click_fold(prelude_of(draw(ctx)), "");
  let opened = prelude_of(draw(ctx));
  check(Alcotest.int, "opening Prelude shows one page", 7, count(opened));
  click_more(opened);
  check(
    Alcotest.int,
    "clicking more adds another page",
    14,
    count(prelude_of(draw(ctx))),
  );
  Web.ContextInspector.in_editor("prelude-pages-done");
};

/* An empty module renders `{}` inline without a fold caret, even at budget 1. */
let empty_module_inline = () => {
  let infos =
    Test_CursorInspector.infos("module Empty = {} in let z = 1 in z");
  let ctx =
    Test_CursorInspector.find(
      infos,
      ~f=
        fun
        | InfoExp({ user_term: { term: Var("z"), _ }, _ }) => true
        | _ => false,
    )
    |> Info.ctx_of;
  let crowded =
    List.init(15, ~f=string_of_int)
    |> List.fold(~init=ctx, ~f=(ctx, n) => bind(ctx, "y" ++ n, int));
  List.iter(
    [("open", ctx), ("crowded", crowded)],
    ~f=((label, ctx)) => {
      let mod_sec =
        H.select(draw(~rows=10, ctx), ~selector=".context-section")
        |> List.nth_exn(_, 1);
      let shown = Test_ContextInspector.text(mod_sec);
      check(
        bool,
        label ++ " shows {}: " ++ shown,
        true,
        String.is_substring(shown, ~substring="{}"),
      );
      check(
        Alcotest.int,
        label ++ " has no fold caret on empty signature",
        0,
        List.length(
          H.select(mod_sec, ~selector=".context-entry .disclosure"),
        ),
      );
    },
  );
};

/* An empty search reports status text; clicking a local name jumps to it. */
let search_empty_and_jump = () => {
  module Js = Js_of_ocaml.Js;
  let nothing = Js.Unsafe.inject(Js.wrap_callback(() => ()));
  let jumped = ref([]);
  let globals = {
    ...Test_ContextInspector.globals,
    inject_global: action => {
      jumped := [action, ...jumped^];
      Ui_effect.Ignore;
    },
  };
  let id = Id.mk();
  let ctx = Typ.bind_var(builtin, ~name="alpha", ~typ=int, ~id, ()) |> fst;
  let empty =
    Web.ContextInspector.tree(
      ~globals,
      ~width=76,
      ~rows=10,
      ~query="zzzz_no_such_name",
      ctx,
    )
    |> H.unsafe_convert_exn;
  check(
    bool,
    "empty search shows status message",
    true,
    String.is_substring(
      Test_ContextInspector.text(empty),
      ~substring="No matching names",
    ),
  );
  let shown =
    Web.ContextInspector.tree(~globals, ~width=76, ~rows=10, ~query="", ctx)
    |> H.unsafe_convert_exn;
  H.User_actions.click_on(
    H.select_first_exn(shown, ~selector=".context-entry button.name"),
    ~extra_event_fields=[("stopPropagation", nothing)],
  );
  check(
    bool,
    "clicking local name jumps to its binding id",
    true,
    switch (jumped^) {
    | [Web.Globals.Update.JumpToTile(target)] => Id.equal(target, id)
    | _ => false
    },
  );
};

let tests = (
  "ScopeOutline",
  [
    test_case("one_screen", `Quick, one_screen),
    test_case("matching_path", `Quick, matching_path),
    test_case("sibling_type_in_search", `Quick, sibling_type_in_search),
    test_case(
      "shared_signature_in_search",
      `Quick,
      shared_signature_in_search,
    ),
    test_case(
      "recursive_shared_signature_in_search",
      `Quick,
      recursive_shared_signature_in_search,
    ),
    test_case("prelude_pages", `Quick, prelude_pages),
    test_case("empty_module_inline", `Quick, empty_module_inline),
    test_case("search_empty_and_jump", `Quick, search_empty_and_jump),
  ]
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=50,
      "search_respects_scope",
      examples,
      search_respects_scope,
    )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=50,
      "type_search_respects_scope",
      type_examples,
      type_search_respects_scope,
    )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=50,
      "constructor_search_respects_scope",
      constructor_examples,
      constructor_search_respects_scope,
    ),
);
