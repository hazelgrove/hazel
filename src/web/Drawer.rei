open Js_of_ocaml;
open Virtual_dom.Vdom;
let view:
  (
    ~globals: Globals.t,
    ~owner: Haz3lcore.CachedSyntax.owner,
    ~report: (Haz3lcore.CachedSyntax.owner, int) => Ui_effect.t(unit),
    ~cls: string,
    Node.t
  ) =>
  Node.t;
/* A drawer's title bar: what it steps, then its controls, undo first. */
let bar:
  (
    ~classes: list(string)=?,
    ~label: string,
    ~name: string,
    ~title: string=?,
    ~status: list(Virtual_dom.Vdom.Node.t)=?,
    ~undo: option(Ui_effect.t(unit)),
    list(Virtual_dom.Vdom.Node.t)
  ) =>
  Virtual_dom.Vdom.Node.t;

/* The hook's lifetime, also used on AfterLayout's stand-in page. */
let watch:
  (
    ~height: float,
    ~owner: Haz3lcore.CachedSyntax.owner,
    ~report: (Haz3lcore.CachedSyntax.owner, int) => Ui_effect.t(unit),
    Js.t(Dom_html.element)
  ) =>
  unit;
let unwatch: Js.t(Dom_html.element) => unit;
/* After layout, reveal only the newest step of this opening. */
let follow_last_step: (Haz3lcore.CachedSyntax.owner, unit) => unit;
