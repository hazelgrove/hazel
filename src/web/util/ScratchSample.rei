/* Finish loading a named bundled sample before the editor reads current(). */
let load_then: (unit => unit) => unit;
let current: unit => option((string, string));
let dismiss: unit => unit;
