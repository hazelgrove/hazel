open Alcotest;
open Haz3lcore;

/* A projector's view may draw the whitespace and comments in its syntax, as
   Fold's does. An edit to those alone need not change the statics map, so the
   cache has to look at the syntax itself. */
let syntax_is_in_key = () => {
  let id = Id.mk();
  let status: ProjectorBase.View.status = {
    kind: Fold,
    sort: Exp,
    indication: None,
    selected: false,
    error: false,
    warning: false,
  };
  let lookup = syntax =>
    Web.ProjectorView.ViewCache.lookup(
      id,
      ~syntax,
      ~statics_map=Id.Map.empty,
      ~dynamics_map=Language.Dynamics.Map.empty,
      ~sample_focus=Language.Sample.Focus.init,
      ~elaborated=None,
      ~core_settings=Language.CoreSettings.on,
      ~status,
      ~model="",
    )
    |> Option.is_some;
  let syntax =
    Parser.to_segment("1 + 2", ~root=Exp)
    |> Option.value_exn(~message="did not parse");
  Web.ProjectorView.ViewCache.store(
    id,
    ~syntax,
    ~statics_map=Id.Map.empty,
    ~dynamics_map=Language.Dynamics.Map.empty,
    ~sample_focus=Language.Sample.Focus.init,
    ~elaborated=None,
    ~core_settings=Language.CoreSettings.on,
    ~status,
    ~model="",
    ~view=ProjectorBase.View.mk(Virtual_dom.Vdom.Node.text("1 + 2")),
  );
  check(bool, "the same syntax hits", true, lookup(syntax));
  check(
    bool,
    "one more space misses",
    false,
    lookup(syntax @ [Piece.secondary(Secondary.mk_space(Id.mk()))]),
  );
};

let tests = (
  "ProjectorView.ViewCache",
  [test_case("the syntax is part of the key", `Quick, syntax_is_in_key)],
);
