/* The members of a livelit defined in the program, run in the editor: see
   UserLivelitEval.re. Each takes def elaborated (LivelitCtx.Defined) and
   gives the answer of the command the member makes, or an error to show
   in the use's box. */

/* The model a new use starts from. */
let init: Exp.t => result(Exp.t, string);

/* The HTML a use with this model draws. */
let view: (Exp.t, Exp.t) => result(Exp.t, string);

/* The model after an action, given the model before it. */
let update: (Exp.t, Exp.t, Exp.t) => result(Exp.t, string);
