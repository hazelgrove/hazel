/* Reads values of the built-in Sound type. */

let is_sound: Language.Exp.t => bool;
/* The Strudel pattern a Sound value stands for; None if it isn't one, or
   Strudel hasn't loaded. */
let interpret_sound: Language.Exp.t => option(Util.Strudel.pattern);
let sound_description: Language.Exp.t => string;
