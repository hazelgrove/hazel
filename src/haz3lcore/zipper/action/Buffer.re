open Util;
open OptUtil.Syntax;

let buffer_clear = (z: Zipper.t, ~root): Zipper.t =>
  switch (z.selection.mode) {
  | Buffer(Unparsed) => Zipper.clear_unparsed_buffer(z)
  | Buffer(Parsed) =>
    z |> Zipper.destroy_selection(~root) |> Zipper.regrout(Left)
  | Normal => z
  };

let set_tydi_buffer = (ci: option(Language.Info.t), z: Zipper.t): Zipper.t =>
  OptUtil.replace(TyDi.set_buffer(~ci), z);

let set_llm_buffer = (z: Zipper.t, response: string, ~root): Zipper.t =>
  switch (
    {
      /* Inside a token there is no place for it: what is selected stands
         between two pieces. */
      let* () =
        switch (z.caret) {
        | Outer => Some()
        | Inner(_) => None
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

let buffer_accept = (z: Zipper.t, ~root): option(Zipper.t) =>
  switch (z.selection.mode) {
  | Normal => None
  /* Until now it was only shown */
  | Buffer(Parsed) =>
    Some(Zipper.paste_segment(z, z.selection.content, ~root))
  | Buffer(Unparsed) =>
    switch (TyDi.get_unparsed_buffer(z)) {
    | None => None
    | Some(completion) =>
      /* Drop the unparsed buffer before handing the completion to
       * Parser.to_zipper. Parser.to_zipper threads characters through
       * Insert.go, which treats a non-empty selection as something
       * to wrap when the first char is an opening delimiter. Leaving
       * the buffer in the selection would cause e.g. a `(` completion
       * to wrap the comment-formatted buffer content instead of
       * replacing it. */
      let z = Zipper.clear_unparsed_buffer(z);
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
    buffer_accept(z, ~root)
    |> Result.of_option(~error=Action.Failure.CantAccept)
  | Clear => Ok(buffer_clear(z, ~root))
  };
