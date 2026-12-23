/* For tests: how much is walked of what grows with a program, the bindings in
   scope and the uses of names, whatever the time it takes. What walks one of
   these counts each part it looks at, a look-up in a map as one. */
let steps: ref(int);
let step: int => unit;
