/* Which changes undo takes back together. All that a drag does, from its press
   to its release, is one step; any other change is a step of its own. The
   drag names itself, an id for each press, only while it makes a change: so
   what else happens meanwhile, by a key, is not taken for a part of it. No
   model holds the name. */

/* Actions made by [f] are the drag's. */
let within: (Util.Id.t, unit => 'a) => 'a;
/* The drag that an action made now is part of. */
let current: ref(option(Util.Id.t));
