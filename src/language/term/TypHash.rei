/* A number for each type, the same for two copies of it and for no other type,
   whatever their ids and however a `?` came about. Remembered per type object
   (ObjectTable). */

type t;

let of_int: int => t;
let of_string: string => t;
/* A form, by a number of its own, with these parts. */
let combine: (int, list(t)) => t;
/* None for a type with an expression, a signature or projector data in it, and
   for every type where nothing is remembered: outside js_of_ocaml, and once
   there are too many numbers. */
let hash: TermBase.Typ.t => option(t);

/* Forgets the numbers given so far, if there are more than [kept]: a session
   goes on for days. No number is given again, so an answer remembered by one
   from before is only not found any more.

   Two copies of a type, one numbered before and one after, have two numbers. So
   this is called where a run of statics or an evaluation starts, and nowhere
   else. What compares two numbers, as Typ.meet does to see that it goes round
   in a circle, is over by then: neither Typ nor any other caller of [hash] can
   start such a run. */
let start_over: (~kept: int=?, unit) => unit;
/* Past this many, [hash] gives None until the next run. */
let most: int;
