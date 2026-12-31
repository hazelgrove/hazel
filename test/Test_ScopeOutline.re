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
       | _ => None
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
       | _ => None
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
};
let tests = (
  "ScopeOutline",
  [
    test_case("one_screen", `Quick, one_screen),
    test_case("matching_path", `Quick, matching_path),
  ]
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=50,
      "search_respects_scope",
      examples,
      search_respects_scope,
    ),
);
