(* A deliberately narrow common grammar, with a nonempty literal or
   character class at its core. Dot-star only as a suffix after a literal. *)
let compile p =
  let atom = {|(?:[a-zA-Z0-9 #:-]|\[0-9\]|\[a-z\])|} in
  let grammar = Re.Pcre.regexp
    ("^\\^?(?:" ^ atom ^ "[*+]?)+" ^ "(?:\\.\\*)?\\z") in
  if not (Re.execp grammar p) then None else
  let cont = Re.rg '\128' '\191' in
  let dot = Re.alt [
    Re.diff (Re.rg '\000' '\127') (Re.set "\r\n");
    Re.seq [Re.rg '\194' '\223'; Re.rg '\128' '\191'];
    Re.seq [Re.diff (Re.rg '\224' '\239') (Re.char '\226'); cont; cont];
    Re.seq [Re.char '\226'; Re.diff cont (Re.char '\128'); cont];
    Re.seq [Re.str "\226\128"; Re.diff cont (Re.set "\168\169")];
    Re.seq [Re.rg '\240' '\244'; Re.repn (Re.rg '\128' '\191') 3 (Some 3)]]
  in
  let re = match String.chop_suffix p ~suffix:".*" with
    | Some q -> Re.seq [Re.Pcre.re q; Re.rep dot]
    | None -> Re.Pcre.re p
  in
  let r = Re.compile re in
  Option.some_if (not (Re.execp r "")) r

let run p s i =
  match compile p with
  | None -> print_endline "unsupported"
  | Some r ->
    let clusters = Unicode.to_list s in
    let pos = String.length (String.concat (List.take clusters i)) in
    let rec index acc count = function
      | [] -> count
      | c::cs -> let n = acc - String.length c in
        if n < 0 then count else index n (count+1) cs
    in
    let found = match Re.exec_opt ~pos r s with
      | None -> -1
      | Some g -> index (Re.Group.start g 0) 0 clusters
    in
    printf "%b\t%S\t%d\n" (Re.execp r s) (Re.replace_string ~all:true r ~by:"$1$&" s) found
