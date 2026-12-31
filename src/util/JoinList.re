open Ppx_yojson_conv_lib.Yojson_conv;

type t('a) = Fdeque.t('a);

let empty: t('a) = Fdeque.empty;

let add_last = (xs: t('a), x: 'a): t('a) => Fdeque.enqueue_back(xs, x);

let append = (first: t('a), last: t('a)): t('a) =>
  Fdeque.length(first) <= Fdeque.length(last)
    ? Fdeque.Back_to_front.fold(first, ~init=last, ~f=Fdeque.enqueue_front)
    : Fdeque.fold(last, ~init=first, ~f=Fdeque.enqueue_back);

let map = (xs: t('a), ~f: 'a => 'b): t('b) => Fdeque.map(xs, ~f);

let fold_rev = (xs: t('a), ~init: 'b, ~f: ('b, 'a) => 'b): 'b =>
  Fdeque.Back_to_front.fold(xs, ~init, ~f);

let of_list: list('a) => t('a) = Fdeque.of_list;
let to_list: t('a) => list('a) = Fdeque.to_list;

let to_list_rev = (xs: t('a)): list('a) =>
  Fdeque.fold(xs, ~init=[], ~f=(rev, x) => [x, ...rev]);

[@deriving (show({ with_path: false }), sexp, yojson)]
type as_list('a) = list('a);

let pp = (pp_a, fmt, xs) => pp_as_list(pp_a, fmt, to_list(xs));
let show = (pp_a, xs) => show_as_list(pp_a, to_list(xs));
let sexp_of_t = (f, xs) => sexp_of_as_list(f, to_list(xs));
let t_of_sexp = (f, sexp) => of_list(as_list_of_sexp(f, sexp));
let yojson_of_t = (f, xs) => yojson_of_as_list(f, to_list(xs));
let t_of_yojson = (f, json) => of_list(as_list_of_yojson(f, json));
