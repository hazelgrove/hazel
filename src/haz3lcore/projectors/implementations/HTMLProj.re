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

/* An HTML constructor applied, or Br, the one element that takes no
   argument: a bare Div is the name alone, as Alt+L finds it with the caret
   on the name, not the element. A test of the syntax alone, as init sees
   no types: a mistyped argument, as in Text(1), is for the statics to
   report, and the box says it cannot draw it (not_html). */
let is_html = (e: Exp.t): bool =>
  switch (HazelDOM.constructor_of(e)) {
  | Some((name, Some(_))) => is_element(name)
  | Some((name, None)) => String.equal(name, "Br")
  | None => false
  };

/* Names free in the HTML a msg made but not in the HTML it was given:
   written back, nothing would bind them. A function in the made HTML keeps
   the values it uses in its closure, which ExpToSegment drops; evaluation
   writes the values in for their names (Substitution.in_exp), so this
   refuses only a write that could not be made whole. */
let unbound_names = (~before: Exp.t, after: Exp.t): list(string) => {
  let free = Exp.free_vars(before);
  List.filter(Exp.free_vars(after), ~f=x =>
    !List.mem(free, x, ~equal=String.equal)
  );
};

/* Names a msg uses that it does not bind and the builtins do not define:
   the program's own, which a msg cannot reach yet, as it runs with the
   builtins alone (HazelDOM.msg_of). */
let program_names = (msg: Exp.t): list(string) =>
  List.filter(Exp.free_vars(msg), ~f=x =>
    Option.is_none(Environment.lookup(Builtins.env_init, x))
  );

/* Why a msg, or the handler that makes one, made nothing: the names only
   the program defines, if it or the HTML it was applied to uses any, as
   that is what to change; else err. */
let failure = (~html: option(Exp.t)=?, code: Exp.t, err: string): string =>
  switch (
    Util.ListUtil.dedup(
      program_names(code)
      @ Option.value_map(html, ~default=[], ~f=program_names),
    )
  ) {
  | [] => err
  | names =>
    "handlers can use only builtins and their own parameters for now, not "
    ++ String.concat(~sep=", ", names)
  };

/* A string of the new HTML as a literal can write it: a line break as \n,
   as TextAreaProj writes it, and no double quote, which a string literal
   cannot hold. Error names the first string that cannot be written. */
let writable_strings = (html: Exp.t): result(Exp.t, string) => {
  let quoted = ref(None);
  let html =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | Atom(String(s)) when String.contains(s, '"') =>
            if (Option.is_none(quoted^)) {
              quoted := Some(s);
            };
            e;
          | Atom(String(s)) => {
              ...e,
              term: Atom(String(StringUtil.escape_linebreaks(s))),
            }
          | _ => continue(e)
          },
      html,
    );
  switch (quoted^) {
  | None => Ok(html)
  | Some(s) =>
    Error("a string literal cannot hold a double quote, as in " ++ s)
  };
};

/* A free name may exist in both environments. Running the builtin
   would silently change the meaning of the program. Check only the
   handler being fired, so other buttons remain independent. */
let check_handler = (info: info, handler: Exp.t) =>
  List.find_map(Exp.free_vars(handler), ~f=name =>
    switch (Environment.lookup(Builtins.env_init, name)) {
    /* A name absent from the runtime cannot silently resolve to a builtin.
       The usual evaluator failure explains a missing program name. */
    | None => None
    | Some(_) =>
      switch (
        Option.bind(info.statics, ~f=ci =>
          Ctx.lookup_var(Info.ctx_of(ci), name)
        )
      ) {
      | Some({ id, _ }) when Id.equal(id, Id.invalid) => None
      | Some(_) =>
        Some(
          "this handler cannot use the program's definition of "
          ++ name
          ++ " in place of the builtin",
        )
      | None =>
        Some(
          "cannot check the binding of "
          ++ name
          ++ " until statics are available",
        )
      }
    }
  );

let commit = (msg: Exp.t, html: Exp.t): result(Exp.t, string) =>
  switch (HazelDOM.msg_of(msg, html)) {
  | Ok(result) when is_html(result) =>
    /* Through the projector this never refuses: a msg is text inside the
       HTML it is applied to, and nothing in that HTML's syntax above a
       handler binds a name, so a name free in what it makes was free in
       the HTML already (Test_HTMLProj's commit_guard_tests). It guards
       commit for a msg made elsewhere. */
    switch (unbound_names(~before=html, result)) {
    | [] => writable_strings(result)
    | names =>
      Error(
        "the HTML it made uses names nothing defines there: "
        ++ String.concat(~sep=", ", names),
      )
    }
  /* Written back, it would no longer be the projector's to draw: the edit
     would take the projector off. */
  | Ok(_) => Error("it made something other than HTML")
  | Error(err) => Error(failure(~html, msg, err))
  };

/* Why syntax init took can still not be drawn: it has an HTML
   constructor's name, but its argument is not written out (computed, as in
   Text(string_of_int(3)), or a hole), or it is a constructor of the
   program's own named like HTML's. The syntax alone cannot tell which. */
let not_html = (html: Exp.t): string =>
  switch (HazelDOM.constructor_of(html)) {
  | Some((name, _)) =>
    "This "
    ++ name
    ++ " cannot be drawn: its argument is not written out, or it is not HTML's "
    ++ name
  | None => "This is not HTML, so it cannot be drawn"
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
  | Some(Label(_))
  | Some(Drv(_))
  | Some(Any ())
  | None => None
  };

/* Why the box draws no HTML, or why the last msg wrote nothing. */
let message = (text: string): Node.t =>
  Node.div(
    ~attrs=[Attr.classes(["html-proj-error"]), Attr.title(text)],
    [Node.text(text)],
  );

module M: Projector = {
  /* Why the last msg wrote nothing, which the box shows until a msg
     writes: None while there is no such reason to show, as when the box is
     new or the last msg wrote. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = option(string);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action =
    | Refused(string)
    | Written;

  let init = (any: Any.t): option(model) =>
    switch (any) {
    | Exp(e) when is_html(e) => Some(None)
    | Exp(_)
    | Pat(_)
    | Typ(_)
    | TPat(_)
    | Rul(_)
    | Mod(_)
    | Sig(_)
    | MPat(_)
    | Label(_)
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

  let update = (_, _, action: action): model =>
    switch (action) {
    | Refused(why) => Some(why)
    | Written => None
    };

  let view =
      ({ model, info, local, parent, _ }: View.args(model, action)): View.t =>
    switch (html_of(info)) {
    | None => View.mk(Node.none)
    | Some(html) =>
      let refuse = why =>
        local(Refused("The handler put nothing in the program: " ++ why));
      let inject = msg =>
        switch (commit(msg, html)) {
        | Ok(new_html) =>
          let write =
            parent(
              SetSyntax(info.utility.exp_to_seg(~inline=true, new_html)),
            );
          switch (model) {
          /* The message an earlier msg left goes once one writes. */
          | Some(_) => Effect.Many([local(Written), write])
          | None => write
          };
        | Error(why) => refuse(why)
        };
      /* A payload handler is applied before its msg is: one that fails
         there says why in the box too. */
      let dom = {
        HazelDOM.inject,
        check_handler: check_handler(info),
        no_msg: (handler, err) => refuse(failure(~html, handler, err)),
      };
      switch (HazelDOM.read(dom, html)) {
      | Some(drawn) =>
        View.mk(
          ~error=Option.is_some(model),
          Node.div(
            ~attrs=[Attr.classes(["html-proj-wrapper"]), HazelDOM.keep_keys],
            Option.to_list(Option.map(model, ~f=message)) @ [drawn],
          ),
        )
      | None =>
        View.mk(
          ~error=true,
          Node.div(
            ~attrs=[Attr.classes(["html-proj-wrapper"])],
            [message(not_html(html))],
          ),
        )
      };
    };
};
