open Language;
open IdTagged.FreshGrammar;
open MvuShape;

/* Walks an UpdateCmd tree down to the model it finally yields, and the
   splice effects performed on the way.

   The twin of ViewCmdRunner, and it runs HERE rather than in the
   evaluator for the reason Sec. 3.2 gives: new_splice and set_splice
   change the editor, and evaluation cannot change the editor. The
   projector can, which is why performing an update is the projector's
   job and not a redex left in the program text.

   Neither command touches the editor itself. Each leaves a
   SpliceStore.effect, and the commit that writes the model into the text
   applies them (SpliceStore.write_model), so an update that fails
   halfway changes nothing. */

/* (Matthew and Cyrus, 2026-12-16) Foreign data. A ForeignRef(id, init)
   names a value kept in ForeignStore, beside the program, not in its text:
   the text holds the ref, its id and the value it started from. Within one
   run, foreign_new and foreign_set note values here and foreign_get reads
   them first; when the run succeeds they are written to the store (so an
   update that fails halfway changes nothing, as for splices). The model is
   not rewritten: the ref in it is as it was. */
let foreign_now: Stdlib.Hashtbl.t(string, DHExp.t) =
  Stdlib.Hashtbl.create(4);

/* ForeignRef(id, value) ~> (id, value) */
let foreign_ref = (r: DHExp.t): option((string, DHExp.t)) =>
  switch (of_constructor(r)) {
  | Some(("ForeignRef", body)) =>
    switch (of_tuple(body)) {
    | Some([id, v]) => Stdlib.Option.map(id => (id, v), of_string(id))
    | _ => None
    }
  | _ => None
  };
let mk_foreign_ref = (id: string, v: DHExp.t): DHExp.t =>
  Exp.ap(
    Forward,
    Exp.constructor("ForeignRef", None),
    Exp.tuple([Exp.string(id), v]),
  );

/* a run of JS(T) that could not take its next step (at a hole): the
   evaluator leaves it as the builtin's call */
let rec stopped = (v: DHExp.t): bool =>
  switch (v.term) {
  | Asc(inner, _)
  | Closure(_, inner)
  | Parens(inner) => stopped(inner)
  | Ap(Forward, { term: BuiltinFun(name), _ }, _) =>
    String.equal(name, BuiltinsAct.run_js_name)
  | _ => false
  };

let rec run_cmd =
        (d: DHExp.t): result((DHExp.t, list(SpliceStore.effect)), string) =>
  switch (of_constructor_raw(d)) {
  | None => Error("update did not return an UpdateCmd")

  | Some(("Pure", m)) => Ok((m, []))

  | Some(("Bind", body)) =>
    switch (of_tuple(body)) {
    | Some([c, k]) =>
      switch (run_cmd(c)) {
      | Error(_) as e => e
      | Ok((x, done_)) => resume(~done_, k, x)
      }
    | _ => Error("malformed bind: expected a command and a continuation")
    }

  /* new_splice(typ, init) (Sec. 3.2.1): a fresh splice, holding init's
     code, or a hole. The ref it answers carries that code as its value.
     The Typ has nowhere to live yet -- a splice is typed by where it
     sits -- so it is read and not kept. */
  | Some(("NewSplice", body)) =>
    switch (of_tuple(body)) {
    | Some([args, k]) =>
      switch (of_tuple(args)) {
      | Some([typ, init]) =>
        switch (SpliceStore.code_of_init(init)) {
        | Error(e) => Error("new_splice: " ++ e)
        | Ok(code) =>
          let id = Id.to_string(Id.mk());
          /* The declared type is kept (Sec. 3.2.1), written into the text
             as an ascription around the splice. */
          let declare =
            switch (SpliceStore.typ_of_typ_value(typ)) {
            | Some(t) => [SpliceStore.Declare(id, t)]
            | None => []
            };
          resume(
            ~done_=[SpliceStore.New(id, code), ...declare],
            k,
            SpliceStore.mk_ref(id, code),
          );
        }
      | _ => Error("malformed new_splice: expected (Typ, Maybe(Exp))")
      }
    | _ =>
      Error("malformed new_splice: expected arguments and a continuation")
    }

  /* set_splice(r, e) (Sec. 3.2.4): the splice r names will hold e. */
  | Some(("SetSplice", body)) =>
    switch (of_tuple(body)) {
    | Some([args, k]) =>
      switch (of_tuple(args)) {
      | Some([r, e]) =>
        switch (SpliceStore.splice_ref(r), SpliceStore.code_of_exp(e)) {
        | (None, _) => Error("set_splice: expected a SpliceRef")
        | (_, Error(e)) => Error("set_splice: " ++ e)
        | (Some((id, _)), Ok(code)) =>
          resume(~done_=[SpliceStore.Set(id, code)], k, Exp.tuple([]))
        }
      | _ => Error("malformed set_splice: expected (SpliceRef, Exp)")
      }
    | _ =>
      Error("malformed set_splice: expected arguments and a continuation")
    }

  /* foreign_new(v): a fresh id, the value noted under it. */
  | Some(("NewForeign", body)) =>
    switch (of_tuple(body)) {
    | Some([v, k]) =>
      let id = Id.to_string(Id.mk());
      Stdlib.Hashtbl.replace(foreign_now, id, v);
      resume(~done_=[], k, mk_foreign_ref(id, v));
    | _ => Error("malformed foreign_new: expected a value and a continuation")
    }

  /* foreign_set(r, v): the value r names is v from here on. */
  | Some(("SetForeign", body)) =>
    switch (of_tuple(body)) {
    | Some([args, k]) =>
      switch (of_tuple(args)) {
      | Some([r, v]) =>
        switch (foreign_ref(r)) {
        | Some((id, _)) =>
          Stdlib.Hashtbl.replace(foreign_now, id, v);
          resume(~done_=[], k, Exp.tuple([]));
        | None => Error("foreign_set: expected a ForeignRef")
        }
      | _ => Error("malformed foreign_set: expected (ForeignRef, value)")
      }
    | _ =>
      Error("malformed foreign_set: expected arguments and a continuation")
    }

  /* foreign_get(r): the value r names, as this run has it. */
  | Some(("GetForeign", body)) =>
    switch (of_tuple(body)) {
    | Some([r, k]) =>
      switch (foreign_ref(r)) {
      | Some((id, v)) =>
        resume(
          ~done_=[],
          k,
          switch (Stdlib.Hashtbl.find_opt(foreign_now, id)) {
          | Some(x) => x
          | None => ForeignStore.get(id, ~init=v)
          },
        )
      | None => Error("foreign_get: expected a ForeignRef")
      }
    | _ => Error("malformed foreign_get: expected a ref and a continuation")
    }

  /* (Matthew and Cyrus, 12-24) A JS(T) computation, which runs only here,
     in a livelit's init and update. It generalizes the commands above: a
     JS bind's first part may be one of them (new_splice, foreign_set, ...),
     and a command's continuation may answer a JS computation, so the tree
     is walked as one, each node by what it is. */
  | Some(("%Pure", v)) => Ok((v, []))

  | Some(("%Bind", body)) =>
    switch (of_tuple(body)) {
    | Some([m, k]) =>
      switch (run_cmd(m)) {
      | Error(_) as e => e
      | Ok((x, done_)) => resume(~done_, k, x)
      }
    | _ => Error("malformed bind: expected an action and a continuation")
    }

  /* each(i, j, f): f(i), then each(i + 1, j, f), walked here (not by the
     builtin) so that f's turns may be commands too */
  | Some(("%Each", body)) =>
    switch (of_tuple(body)) {
    | Some([i, j, f]) =>
      switch (of_int(i), of_int(j)) {
      | (Some(i'), Some(j')) => each(~done_=[], i', j', f)
      | _ => Error("each: expected two Ints")
      }
    | _ => Error("malformed each: expected (Int, Int, a function)")
    }

  /* any other action (a cell's read or write, an object's fields, a new
     array): the builtin that runs JS(T) does it, on the evaluator the
     continuations run on */
  | Some((name, _)) when String.is_prefix(name, ~prefix="%") =>
    switch (
      safe_evaluate(
        Exp.ap(Forward, Exp.builtin_fun(BuiltinsAct.run_js_name), d),
      )
    ) {
    | Error(e) => Error("an action: " ++ e)
    | Ok(v) when stopped(v) => Error("an action stopped: " ++ name)
    | Ok(v) => Ok((v, []))
    }

  | Some((name, _)) => Error("not an UpdateCmd command: " ++ name)
  }

/* each(i, j, f) from turn i on */
and each = (~done_, i: int, j: int, f: DHExp.t) =>
  if (i >= j) {
    Ok((Exp.tuple([]), done_));
  } else {
    switch (safe_evaluate(Exp.ap(Forward, f, Exp.int(i)))) {
    | Error(e) => Error("each: " ++ e)
    | Ok(turn) =>
      switch (run_cmd(turn)) {
      | Error(_) as e => e
      | Ok((_, did)) => each(~done_=done_ @ did, i + 1, j, f)
      }
    };
  }

/* A command's answer, handed to its continuation, which returns the next
   command. `done_` is what the command itself performed. */
and resume = (~done_, k: DHExp.t, x: DHExp.t) =>
  switch (safe_evaluate(Exp.ap(Forward, k, x))) {
  | Error(e) => Error("continuation: " ++ e)
  | Ok(next) =>
    switch (run_cmd(next)) {
    | Error(_) as e => e
    | Ok((m, rest)) => Ok((m, done_ @ rest))
    }
  };

/* One command tree, run to its model: the foreign values noted on the way
   are written to ForeignStore when it succeeds. */
let run = (d: DHExp.t): result((DHExp.t, list(SpliceStore.effect)), string) => {
  Stdlib.Hashtbl.reset(foreign_now);
  let r =
    /* a transaction (BuiltinsAct): a JS computation's writes to arrays and
       objects are undone if the run fails halfway, as its splice and
       foreign effects are never applied */
    BuiltinsAct.transaction(() =>
      switch (run_cmd(d)) {
      | Ok(_) as ok =>
        Stdlib.Hashtbl.iter(ForeignStore.set, foreign_now);
        ok;
      | Error(_) as e =>
        BuiltinsAct.note_stop();
        e;
      }
    );
  Stdlib.Hashtbl.reset(foreign_now);
  r;
};

/* A new use's model (Sec. 3.2.1). init is an UpdateCmd(Model), performed
   when the use is created; the model it answers is written out with the
   splices it made, and that is the new use's text. The definition must
   be closed, as for update: it is evaluated in the builtin environment. */
let init_model = (def_elab: DHExp.t): result(TermBase.Exp.t, string) =>
  switch (safe_evaluate(def_elab)) {
  | Error(e) => Error("definition error: " ++ e)
  | Ok(record) =>
    switch (record_field(record, "init")) {
    | None => Error("definition is missing init")
    | Some(init) =>
      switch (run(init)) {
      | Error(e) => Error("init: " ++ e)
      | Ok((m, effects)) =>
        Ok(SpliceStore.write_model(~effects, ~existing=[], m))
      }
    }
  };
