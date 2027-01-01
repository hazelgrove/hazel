// Worked examples from the type-slicing paper, loaded as the default scratchpads.

let definitions = {|let base = (1, true) in
let mid = fun (u : Int) -> (u, base) in
let top = mid(2) in
top|};

let type_application = {|let e = typfun a -> fun (x : a) -> (x, (x, true)) in
e@<Int -> (Bool, Bool)>(fun (n : Int) -> (n == 0, true))|};

let two_sources = {|let pick = fun (v : + L(Int) + R(Bool)) ->
  case v
  | L(x) => (x, true)
  | R(y) => (2, y)
  end in
pick(L(3))|};

let folds = {|let pair = (1, true) in
let f = fun (x : Int) -> x in
(f(2), pair)|};

let wide = {|let wide = ((1, true), ((2, false), (3, ()))) in
let g = fun (p : ((Int, Bool), ((Int, Bool), (Int, ())))) -> p in
g(wide)|};

let parse_digit = {|type Option(A) = None + Some(A) in
type Digit = Zero + One + Two + Three + Four + Five + Six + Seven + Eight + Nine in
type Pin = (Digit, Digit, Digit, Digit) in
let parse_digit = fun c : String -> case c
  | "0" => Some@<Digit>(Zero)               | "1" => Some(One)   | "2" => Some(Two)
  | "3" => Some(Three) | "4" => Some(Four)  | "5" => Some(Five)  | "6" => Some(Six)
  | "7" => Some(Seven) | "8" => Some(Eight) | "9" => Some(Nine)  | _ => None end in

parse_digit("1")|};

let parse_pin = {|type Option(A) = None + Some(A) in
type Digit = Zero + One + Two + Three + Four + Five + Six + Seven + Eight + Nine in
type Pin = (Digit, Digit, Digit, Digit) in
let parse_digit = fun c : String -> case c
  | "0" => Some@<Digit>(Zero)               | "1" => Some(One)   | "2" => Some(Two)
  | "3" => Some(Three) | "4" => Some(Four)  | "5" => Some(Five)  | "6" => Some(Six)
  | "7" => Some(Seven) | "8" => Some(Eight) | "9" => Some(Nine)  | _ => None end in

parse_digit("1") ;

let seq = typfun A -> typfun B -> fun (p : String -> Option((String, A))) ->
    fun (f : A -> Option((String, B))) -> fun (s : String) -> case p(s)
  | None => None | Some(s2, a) => f(a) end in

let digit_parser = fun (s : String) -> case parse_digit(string_sub(s, 0, 1))
  | Some(d) => Some(string_sub(s, 1, string_length(s) - 1), d) | None => None end in

let parse_pin = fun (s : String) ->
    seq@<Digit>@<Pin>(digit_parser)(fun (d1 : Digit) ->
      seq@<Digit>@<Pin>(digit_parser)(
        fun (d2 : Digit) -> fun (s2 : String) -> Some(s2, (d1, d2))
      )(s))(s) in
parse_pin("1234")|};

let pin_parser = {|type Option(A) = None + Some(A) in
type Digit =
  Zero + One + Two + Three + Four + Five + Six + Seven + Eight + Nine in
type Pin = (Digit, Digit, Digit, Digit) in
let parse_digit = fun c : String ->
  case c
  | "0" => Some@<Digit>(Zero)
  | "1" => Some(One)
  | "2" => Some(Two)
  | "3" => Some(Three)
  | "4" => Some(Four)
  | "5" => Some(Five)
  | "6" => Some(Six)
  | "7" => Some(Seven)
  | "8" => Some(Eight)
  | "9" => Some(Nine)
  | _ => None
  end in
let seq = typfun A -> typfun B ->
  fun (p : String -> Option((String, A))) ->
  fun (f : A -> Option((String, B))) ->
  fun (s : String) ->
    case p(s)
    | None => None
    | Some((s2, a)) => f(a)
    end in
let digit_parser = fun (s : String) ->
  case parse_digit(string_sub(s, 0, 1))
  | Some(d) => Some((string_sub(s, 1, string_length(s) - 1), d))
  | None => None
  end in
let parse_pin = fun (s : String) ->
  seq@<Digit>@<Pin>(digit_parser)(fun (d1 : Digit) ->
  seq@<Digit>@<Pin>(digit_parser)(fun (d2 : Digit) ->
  seq@<Digit>@<Pin>(digit_parser)(fun (d3 : Digit) ->
  seq@<Digit>@<Pin>(digit_parser)(fun (d4 : Digit) ->
  fun (s2 : String) -> Some((s2, (d1, d2, d3, d4))))(s))(s))(s))(s) in
parse_pin("1234")|};

let all_forms = {|type Option(A) = None + Some(A) in
type Pair(A, B) = (A, B) in
type IntPair = Pair(Int, Int) in
type Coords = IntPair in
type Dup(A) = (A, A) in
type Phantom(A) = Int in
type L = rec T -> Nil + Cons(Int, T) in
type Point = (x = Int, y = Int) in

let x::xs = [1, 2] in
let hd = x in
let tl = xs in
let (a, b) = (1, true) in
let [p, q] = [3, 4] in

let rec_count = fun n -> if n == 0 then 1 else rec_count(n - 1) in
let rec_ann : Int -> Int = fun n -> if n == 0 then 1 else rec_ann(n - 1) in
let fact = fix f -> fun n -> if n < 1 then 1 else n * f(n - 1) in
let add(m : Int, n : Int) : Int = m + n in

let id = typfun A -> fun (v : A) -> v in
let twice = typfun A -> fun (v : A) -> (v, v) in
let konst = typfun A -> fun (v : Int) -> v in
let used0 = konst@<Bool>(1) in
let used1 = id@<Int>(2) in
let used2 = twice@<Bool>(true) in

let len = fun (l : L) -> case l
  | Nil => 0
  | Cons(h, Cons(_, t)) => h + 2
  | Cons(h, t) => h
  end in
let opt = fun (o : Option(Int)) -> case o
  | Some(n) => if n > 0 then (n, true) else (0, false)
  | None => (1, true)
  end in
let open_sum = Tagged(3) in
let lists = 1 :: [2, 3] @ [4] in
let pair : IntPair = (1, 2) in
let coords : Coords = (3, 4) in
let none : Option(Int) = None in
let lab = (b = true, a = 1) : (a = Int, b = Bool) in
let inst = (fun x -> x)@<Int> in
let inc = add(1, _) in
let hidden = hide 1 in 3 in
let undef : Int = undefined in
let dup : Dup(Bool) = (true, false) in
let ph : Phantom(String) = 5 in
let pt : Point = (y = 2, x = 1) in
let px = pt.x in
let ext = (pt, z = 3) in

module M = { let size = 1; let name = "m" } in
module S : { let k : Int } = { let k = 2 } in
let member = M.size + S.k in
let used = use Int in 7 in
let n = string_length("abc") in
let checked = test 1 == 1 end in
let s = (1 ; true) in

let bad_branch = if true then 1 else "one" in
let bad_ctr = Some(1) : Option(Bool) in
let bad_label = (z = 1, y = 2) : (x = Int, y = Int) in
let bad_rec = rec_ann(true) in
module Bad : { let k : Bool } = { let k = 3 } in
let bad_typap = 1@<Int> in

(hd, tl, a, b, p, q, rec_count(3), rec_ann(3), fact(4), add(1, 2), used0, used1, used2, len(Nil), opt(None), lists, member, px, ext)|};

let all: list((string, string)) = [
  ("Core: definitions", definitions),
  ("Core: type application", type_application),
  ("Core: two sources", two_sources),
  ("Core: folds", folds),
  ("Core: wide type", wide),
  ("Digit parser", parse_digit),
  ("Pin parser", parse_pin),
  ("Pin parser (full)", pin_parser),
  ("All forms", all_forms),
];
