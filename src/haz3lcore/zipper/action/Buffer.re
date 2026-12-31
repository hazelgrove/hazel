open Util;
open OptUtil.Syntax;

let buffer_clear = Zipper.clear_buffer;

let set_tydi_buffer = (ci: option(Language.Info.t), z: Zipper.t): Zipper.t =>
  OptUtil.replace(TyDi.set_buffer(~ci), Zipper.clear_unparsed_buffer(z));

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
      /* Accept pastes what is shown. Put probe invocations back in
         the suggestion so they travel with it, without pinning anything
         in the user's program until accepted. */
      snd(
        Triggers.refractor_seg_to_seg(
          res.refractors.manuals,
          Zipper.zip(res),
        ),
      );
    }
  ) {
  | None => z
  | Some(content) => Zipper.set_buffer(z, ~content, ~mode=Parsed)
  };

let buffer_accept =
    (~ci: option(Language.Info.t), z: Zipper.t, ~root): option(Zipper.t) =>
  switch (z.selection.mode) {
  /* Perform pastes the text of the assistant's */
  | Normal
  | Buffer(Parsed) => None
  | Buffer(Unparsed) =>
    switch (TyDi.get_unparsed_buffer(z)) {
    | None => None
    /* An edit elsewhere can leave the id and prefix intact. */
    | Some(completion)
        when
          !
            Option.equal(
              String.equal,
              Some(completion),
              TyDi.offer(~ci, Zipper.clear_unparsed_buffer(z)),
            ) =>
      None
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
    (~ci: option(Language.Info.t), a: Action.buffer, z: Zipper.t, ~root)
    : Result.t(Zipper.t, Action.Failure.t) =>
  switch (a) {
  | Set(TyDi) => Ok(set_tydi_buffer(ci, z))
  | Set(LLM(response)) => Ok(set_llm_buffer(z, response, ~root))
  | Accept =>
    buffer_accept(~ci, z, ~root)
    |> Result.of_option(~error=Action.Failure.CantAccept)
  | Clear => Ok(buffer_clear(z))
  };
