[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type suit =
  | UnknownS
  | Hearts
  | Diamonds
  | Clubs
  | Spades;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type rank =
  | UnknownR
  | Ace
  | Two
  | Three
  | Four
  | Five
  | Six
  | Seven
  | Eight
  | Nine
  | Ten
  | Jack
  | Queen
  | King;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type card = (suit, rank);
[@deriving (show({ with_path: false }), sexp, yojson)]
type hand = list(card);
[@deriving (show({ with_path: false }), sexp, yojson)]
type sort =
  | Exp
  | Pat;
[@deriving (show({ with_path: false }), sexp, yojson)]
type collection =
  | Card(card)
  | Hand(hand);
[@deriving (show({ with_path: false }), sexp, yojson)]
type state = (sort, collection);
let sort_of: Sort.t => sort;
let to_sort: sort => Sort.t;
let suit_to_int: suit => int;
let rank_to_int: rank => int;
