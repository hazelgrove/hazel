/* A shown segment as it is copied: a type that was cut to be shown
   (Typ.cut_to_show) has `?` where it had `…`. Copied text can go into a
   program, where `…` is a type variable that nothing binds, and `?` says less
   than the type did, but nothing wrong.

   Only for what the pretty printer made. In a program, a `…` is what somebody
   wrote. */
let to_copy: Segment.t => Segment.t;
