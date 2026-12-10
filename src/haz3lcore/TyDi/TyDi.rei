let token_to_left: Zipper.t => option(string);
let get_unparsed_buffer: Zipper.t => option(Language.Token.t);
let set_buffer: (~ci: option(Language.Info.t), Zipper.t) => option(Zipper.t);
