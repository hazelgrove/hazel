/* Projector descriptions need the answer type before the editor and
   its checker cache can be built. PageStatics exports the same type. */
open Ppx_yojson_conv_lib.Yojson_conv;

[@deriving (show({ with_path: false }), sexp, yojson)]
type answer('a) =
  | NotAsked
  | Pending(int)
  | Current(int, 'a);
