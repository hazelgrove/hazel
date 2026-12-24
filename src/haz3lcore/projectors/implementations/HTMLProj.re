open Util;
open Virtual_dom.Vdom;
open ProjectorBase;
open Language;

/* The HTML projector draws an HTML value written in the program and makes
   it live. A handler's msg is a function from that HTML to new HTML, and
   firing it writes the result into the program in place of the old: Elm's
   architecture, with the program text as the model and update = apply.

   It draws its syntax, not the syntax's value: the program text is what a
   msg rewrites, so it is what the projector shows. A part that is computed
   rather than written out, such as Text(string_of_int(n)), draws as
   HazelDOM's marked hole until a msg writes it out.

   From livelits-mvp-core2's HTMLProj.re, its syntax commit only. */

let is_element = (name: string): bool =>
  List.mem(HazelDOM.element_names, name, ~equal=String.equal);

/* An HTML constructor, alone or applied. A test of the syntax alone, as
   init sees no types: a mistyped argument, as in Text(1), is for the
   statics to report, and draws as a marked hole. */
let is_html = (e: Exp.t): bool =>
  switch (HazelDOM.constructor_of(e)) {
  | Some((name, _)) => is_element(name)
  | None => false
  };

let commit = (msg: Exp.t, html: Exp.t): result(Exp.t, string) =>
  switch (HazelDOM.msg_of(msg, html)) {
  | Ok(result) when is_html(result) => Ok(result)
  /* Written back, it would no longer be the projector's to draw: the edit
     would take the projector off. */
  | Ok(_) => Error("a msg made something other than HTML")
  | Error(err) => Error(err)
  };

/* The HTML the projector holds. Its syntax always makes a term, since an
   edit that breaks it takes the projector off; None only if a
   non-expression got here. */
let html_of = (info: info): option(Exp.t) =>
  switch (info.utility.seg_to_term(info.syntax)) {
  | Some(Exp(e)) => Some(e)
  | Some(Pat(_))
  | Some(Typ(_))
  | Some(TPat(_))
  | Some(Rul(_))
  | Some(Mod(_))
  | Some(Sig(_))
  | Some(MPat(_))
  | Some(Drv(_))
  | Some(Any ())
  | None => None
  };

module M: Projector = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = unit;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = unit;

  let init = (any: Any.t): option(model) =>
    switch (any) {
    | Exp(e) when is_html(e) => Some()
    | Exp(_)
    | Pat(_)
    | Typ(_)
    | TPat(_)
    | Rul(_)
    | Mod(_)
    | Sig(_)
    | MPat(_)
    | Drv(_)
    | Any () => None
    };

  let focusable = Focusable.non;
  let elaborate_syntax = false;
  let error = (_, _): option(ProjectorBase.error) => None;

  /* A fixed box, core2's default size. core2 resized it by dragging, which
     needs the editor's cell size; dev's View.args doesn't carry that. */
  let placeholder = (_, _) =>
    ProjectorCore.Shape.{
      horizontal: 40,
      vertical: Block(11),
    };

  let update = (model, _, ()) => model;

  let view = ({ info, parent, _ }: View.args(model, action)): View.t =>
    switch (html_of(info)) {
    | None => View.mk(Node.none)
    | Some(html) =>
      let inject = msg =>
        switch (commit(msg, html)) {
        | Ok(new_html) =>
          parent(
            SetSyntax(
              info.utility.term_to_seg(~inline=true, Exp(new_html)),
            ),
          )
        | Error(err) =>
          prerr_endline("HTMLProj: " ++ err);
          Effect.Ignore;
        };
      View.mk(
        Node.div(
          ~attrs=[
            Attr.classes(["html-proj-wrapper"]),
            /* Keys typed into the HTML's own inputs are not edits to the
               program. */
            Attr.on_keydown(_ => Effect.Stop_propagation),
          ],
          [HazelDOM.render({ HazelDOM.inject: inject }, html)],
        ),
      );
    };
};
