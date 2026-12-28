open Util;
open OptUtil.Syntax;

/* What it shows is not in the code. */
let buffer_clear = (z: Zipper.t): Zipper.t =>
  switch (z.selection.mode) {
  | Buffer(Unparsed | Parsed) => {
      ...z,
      selection: Selection.empty,
    }
  | Normal => z
  };

let set_tydi_buffer =
    (~root: Sort.t, ~seg=?, ci: option(Language.Info.t), z: Zipper.t)
    : Zipper.t => {
  /* A miss must also remove a suggestion from a previous check. */
  let z = Zipper.clear_unparsed_buffer(z);
  OptUtil.replace(TyDi.set_buffer(~root, ~seg?, ~ci), z);
};

let set_llm_buffer = (z: Zipper.t, response: string, ~root): Zipper.t =>
  switch (
    {
      /* It is shown between two pieces, as what is selected. So there is no
         place for it inside a token, nor where code is selected. */
      let* () =
        switch (z.caret, z.selection) {
        | (Outer, { mode: Buffer(_), _ } | { content: [], _ }) => Some()
        | (Outer, { mode: Normal, content: [_, ..._], _ })
        | (Inner(_), _) => None
        };
      //TODO: Check for incomplete syntax, report errors
      let+ res =
        Parser.to_zipper(response, ~root=Relatives.sort(~root, z.relatives));
      Zipper.zip(res);
    }
  ) {
  | None => z
  | Some(content) => Zipper.set_buffer(z, ~content, ~mode=Parsed)
  };

let buffer_accept =
    (~root: Sort.t, ~ci: option(Language.Info.t), z: Zipper.t)
    : option(Zipper.t) =>
  switch (z.selection.mode) {
  /* Perform pastes the text of the assistant's */
  | Normal
  | Buffer(Parsed) => None
  | Buffer(Unparsed) =>
    switch (TyDi.get_unparsed_buffer(z)) {
    | None => None
    | Some(completion) =>
      let quoted_label = TyDi.quoted_label_completion(~ci, z, completion);
      /* Drop the unparsed buffer before handing the completion to
       * Parser.to_zipper. Parser.to_zipper threads characters through
       * Insert.go, which treats a non-empty selection as something
       * to wrap when the first char is an opening delimiter. Leaving
       * the buffer in the selection would cause e.g. a `(` completion
       * to wrap the comment-formatted buffer content instead of
       * replacing it. */
      let z = Zipper.clear_unparsed_buffer(z);
      switch (quoted_label) {
      | Some(quoted) =>
        /* Retype a label directly, with no hole to inherit its id. */
        let* zipper_init = Zipper.delete(Left, z);
        Parser.to_zipper(~root, ~was=z, ~zipper_init, quoted);
      | None =>
        if (Token.match(Token.regexp(".*\\)::$"), completion)) {
          /* Slightly hacky. There's currently only one genre of completion
           * that creates more than one hole on initial expansion: when on eg
           * 1 :: a|, we suggest "abs( )::" via lookahead. In such a case we
           * want the caret to end up to the left of the first hole, whereas
           * pasting would leave it to the left of the second. Thus we move
           * left to the previous hole. */
          let* z = Parser.to_zipper(~root, ~zipper_init=z, completion);
          let* z = Move.to_next_grout(Left, z);
          Move.local(ByToken, Left, z);
        } else {
          Parser.to_zipper(~root, ~zipper_init=z, completion);
        }
      };
    }
  };

let go =
    (
      ~root: Sort.t,
      ~seg=?,
      ~ci: option(Language.Info.t),
      a: Action.buffer,
      z: Zipper.t,
    )
    : Result.t(Zipper.t, Action.Failure.t) =>
  switch (a) {
  | Set(TyDi) => Ok(set_tydi_buffer(~root, ~seg?, ci, z))
  | Set(LLM(response)) => Ok(set_llm_buffer(z, response, ~root))
  | Accept
      when
        Poly.equal(z.selection.mode, Selection.Buffer(Unparsed))
        && !
             Option.equal(
               String.equal,
               TyDi.get_unparsed_buffer(z),
               TyDi.get_unparsed_buffer(
                 set_tydi_buffer(~root, ~seg?, ci, z),
               ),
             ) =>
    /* A context change can preserve both the piece id and the prefix.
       Only commit what this site would offer now. */
    Error(Action.Failure.CantAccept)
  | Accept =>
    buffer_accept(~root, ~ci, z)
    |> Result.of_option(~error=Action.Failure.CantAccept)
  | Clear => Ok(buffer_clear(z))
  };
