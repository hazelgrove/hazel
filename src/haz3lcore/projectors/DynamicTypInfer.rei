/* The type a probed expression was observed to have at runtime, inferred
   from the values the probe sampled.

   Samples are already-elaborated values, so a type is read off each one by
   running statics over it and the results are met. The result is only ever
   as precise as the values that happened to flow through: it describes what
   was seen, not what the expression can produce. */

open Language;

/* The meet of the types of every sample: None when there are no samples, or
   when the sample types disagree. Statics is total, so a sample it marks
   still reports the type it recovered rather than nothing. [ctx] is the
   source context, so that user-defined types are visible. */
let dynamic_typ_of_samples: (~ctx: Ctx.t, list(Sample.t)) => option(Typ.t);
