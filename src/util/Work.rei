/* For tests: how much is walked of what grows with a program, the bindings in
   scope, the uses of names and the rest of the program below an item, whatever
   the time it takes. What walks one of these counts each part it looks at, a
   look-up in a map as one. */
let steps: ref(int);
let step: int => unit;
