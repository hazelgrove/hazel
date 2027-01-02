/* RULE (the page, §5). What is known of a value beside its type: which thing it
   is, `σ@P`, and which things its parts are. It is no type. Two types are
   compared without it, and it only says whose types a module has.

   [at]: a path to the thing. In what is known of a module it can start at [This],
   which is that module: `module B = A` is `This.A` for whoever has the module by
   no name of its own, as the result of a function. Each entry of a tuple, each
   result and each element is a [This] of its own, and a member is a part of the
   module around it. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type typ = Grammar.typ_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Grammar.known(IdTagged.IdTag.t);
type parts = Grammar.known_parts(IdTagged.IdTag.t);

let nothing: t;
let is_nothing: t => bool;
let at: typ => t;

/* RULE (the page on holes, §1). `•`: which thing it is depends on a hole. As a path it
   is written `?`. A part of such a thing is `•`, too. This checks path
   identity, which an explicit dynamic type also leaves open. */
let hole: t;
let is_hole: t => bool;
let is_a_hole: typ => bool;
/* The member that a hole of a module stands for: it can have any name, so it is asked for
   where there is none of a name, and it is the first by the names. */
let any_name: string;

/* A thing without a path, of whose parts this is known. */
let of_parts: Grammar.known_parts(IdTagged.IdTag.t) => t;

/* Nothing is kept of parts of which nothing is known. */
let entries: list(t) => t;
let members: list((string, t)) => t;
let result: t => t;
let elements: t => t;

/* What is known of a part. */
let entry: (t, int) => t;
let member: (t, string) => t;
let result_of: t => t;
let element_of: t => t;

/* [f] of each path in it, None if that is not kept. A part that is in many places is
   gone through once, and what has not changed is the same object. The [made] of a walk
   through types is for all that is known of the modules in them, with one [f]: a
   module is in what is known of each around it. */
type made;
let made: unit => made;
/* [through]: which parts to go into, all if it is not given. The others stay as they
   are: it says no only where [f] would change nothing. */
let map:
  (~through: parts => bool=?, ~made: made=?, ~f: typ => option(typ), t) => t;

/* Share the walk across scopes. For each part [made] must give the same
   table only where [f] gives the same answer on every path inside. */
let map_in:
  (
    ~through: parts => bool=?,
    ~made: parts => made,
    ~f: typ => option(typ),
    t
  ) =>
  t;

/* [f] of the path of the thing and of those of its members, which are all that can
   start with its [This]. */
let map_members: (~through: parts => bool=?, ~f: typ => typ, t) => t;

/* All paths in it, those of a part that is in many places once. */
let paths: t => list(typ);

/* Which part of a module: the names of the members on the way to it, a shorter way
   first and then by the names. */
type place = list(string);
let compare_places: (place, place) => int;

/* The modules in a thing of which it is known which they are, by their places in order.
   They can be many more than there are things, and are found as they are asked for. */
let places: t => Sequence.t((typ, place));
/* The same without the parts of what is at an earlier place already: each thing is at
   its first place, and what is known of a module is gone through once. [goes_below]:
   whether the parts of what is at a place are looked at. */
let first_places:
  (~goes_below: ((typ, place)) => bool=?, t) => list((typ, place));
