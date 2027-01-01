/* For the modes that show one of several pages at a time: slides, exercises,
   tutorial lessons. */

/* Cancel work on the old page and select this index without taking an undo
   step. The caller opens the selected item according to its mode. */
let switch_to: int => Updated.t(int);
