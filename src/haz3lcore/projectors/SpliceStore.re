open Language;

module F = IdTagged.FreshGrammar;

/* Where a defined livelit's splices live: in the program text.

   A splice is the client's code, so it is typed and run in the client's
   scope, and edited where the client's code is edited, and both happen
   only to code in the program. So the store is the text itself: each
   SpliceRef in a use's model is written into the use's model argument as
   the splice it names, in parens, at the ref's own position, and
   UserLivelit.expose_splice_refs reads it back as a ref at each pass.
   Nothing is kept beside the text, so nothing can disagree with it, and
   undo, save and reload need no help.

   new_splice is the only thing that makes a splice and set_splice the only
   thing that rewrites one (PLDI 2021, Sec. 3.2.1 and 3.2.4): an update
   leaves them as effects (UserLivelitEval.splice_effect), applied here as
   the model is written. A splice no ref in the written model reaches is
   not written back, which deletes it.

   After livelits-mvp-core2's SpliceStore, with code as text. */

/* Code as text, parsed as an expression. Set by ProjectorInfo, which can
   parse, as the modules that write a new use's model are below the parser
   (see ProjectorInit's term_printer): Triggers, which writes a new use's
   model, is below Perform, and ProjectorInfo is above it (through
   ProjectorInit, ProbeProj, FocusEffect and Editor), so the parser can't be
   passed down to it. Unset, it says so on every splice it is asked to read,
   rather than leave each one a hole without a word. */
let parse: ref(string => option(Exp.t)) =
  ref(text => {
    prerr_endline(
      "SpliceStore.parse is unset (ProjectorInfo sets it), so this splice's code is a hole: "
      ++ text,
    );
    None;
  });

/* A splice holding code, by its id, in the parens that are its text form. */
let mk_splice = (id: Id.t, code: Exp.t): Exp.t =>
  F.Exp.parens(IdTagged.mk_internal([id], Splice(code): Exp.term));

/* The ids of the splices a use's model argument holds. */
let splice_ids = (model: Exp.t): list(string) => {
  let found = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e: Exp.t) => {
          switch (e.term) {
          | Splice(_) => found := [Id.to_string(Exp.rep_id(e)), ...found^]
          /* Every other form holds no splice itself; map_term goes on into
             its parts, whatever the form. */
          | _ => ()
          };
          continue(e);
        },
      model,
    );
  List.rev(found^);
};

/* A model with each ref's value given by f, from the splice's id and the
   value the ref holds. */
let map_refs = (f: (string, Exp.t) => Exp.t, model: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_exp=
      (continue, e: Exp.t) =>
        switch (UserLivelitEval.of_splice_ref(e)) {
        | Some((id, value)) => UserLivelitEval.splice_ref(id, f(id, value))
        | None => continue(e)
        },
    model,
  );

/* A model with every ref holding a hole, as an update is given it: the
   model does not depend on the run a view reads (Sec. 3.2.4). */
let blank_refs: Exp.t => Exp.t = map_refs((_, _) => F.Exp.empty_hole());

/* The model value an init or update answered, back into program text, with
   its effects applied. Each SpliceRef becomes the splice it names:
   - one set_splice rewrote: a splice with a fresh id, holding the new
     code, as a splice the old syntax has by id keeps the code it has
     there (ProjectorPerform.term_to_segment);
   - one new_splice made: that splice, with its starting code or a hole;
   - one the use already holds (existing): that splice, whose code the
     syntax keeps;
   - any other, even one a set_splice names: left as the value it is. It
     names no splice of this use, and writing a splice for it would invent
     client code.
   Code that does not parse starts as a hole. */
let write_model =
    (
      ~parse: string => option(Exp.t),
      ~effects: list(UserLivelitEval.splice_effect),
      ~existing: list(string),
      model: Exp.t,
    )
    : result(Exp.t, string) => {
  /* Two positions cannot own the same editor. Refuse the entire write
     before either position can take the other one's code. */
  let seen = Hash_set.create((module String));
  let duplicate = ref(false);
  let code_of = (text: string): Exp.t =>
    switch (parse(text)) {
    | Some(code) => code
    | None =>
      print_endline("SpliceStore: splice code that does not parse: " ++ text);
      F.Exp.empty_hole();
    };
  /* The last set_splice of a splice is the one that holds. */
  let set_code = id =>
    List.find_map(List.rev(effects), ~f=effect =>
      switch (effect) {
      | UserLivelitEval.SetSplice(i, code) when String.equal(i, id) =>
        Some(code)
      | SetSplice(_)
      | NewSplice(_) => None
      }
    );
  let new_code = id =>
    List.find_map(effects, ~f=effect =>
      switch (effect) {
      | UserLivelitEval.NewSplice(i, code) when String.equal(i, id) =>
        Some(code)
      | NewSplice(_)
      | SetSplice(_) => None
      }
    );
  let splice_for = (id: string): option(Exp.t) => {
    let is_new = Option.is_some(new_code(id));
    let is_existing = List.mem(existing, id, ~equal=String.equal);
    if (is_new || is_existing) {
      if (Hash_set.mem(seen, id)) {
        duplicate := true;
      };
      Hash_set.add(seen, id);
    };
    switch (is_new || is_existing, set_code(id), new_code(id)) {
    | (false, _, _) => None
    | (true, Some(code), _) => Some(mk_splice(Id.mk(), code_of(code)))
    | (true, None, new_code) =>
      Option.map(Id.of_string(id), ~f=i =>
        switch (new_code) {
        | Some(code) =>
          mk_splice(
            i,
            Option.value_map(code, ~default=F.Exp.empty_hole(), ~f=code_of),
          )
        | None => mk_splice(i, F.Exp.empty_hole())
        }
      )
    };
  };
  let rec go = (e: Exp.t): Exp.t =>
    switch (
      Option.bind(UserLivelitEval.of_splice_ref(e), ~f=((id, _)) =>
        splice_for(id)
      )
    ) {
    | Some(splice) => splice
    | None =>
      let e = DHExp.strip_value_wrappers(e);
      switch (e.term) {
      | Tuple(entries) => {
          ...e,
          term:
            Tuple(
              List.map(entries, ~f=entry =>
                switch (entry) {
                | Grammar.Labeled(ann, l, x) =>
                  Grammar.Labeled(ann, l, go(x))
                | Grammar.Unlabeled(x) => Grammar.Unlabeled(go(x))
                }
              ),
            ),
        }
      | ListLit((xs, t)) => {
          ...e,
          term: ListLit((List.map(xs, ~f=go), t)),
        }
      | Ap(dir, c, arg) => {
          ...e,
          term: Ap(dir, c, go(arg)),
        }
      /* The forms above are the ones a model value carries parts in, as
         UserLivelit.expose_splice_refs reads them (a constructor's payload
         is an Ap). Any other value, such as a number, a string or a
         function, holds no ref a splice could be written for. */
      | _ => e
      };
    };
  let written = go(model);
  duplicate^
    ? Error("Each splice needs its own reference. The model uses one twice.")
    : Ok(written);
};
