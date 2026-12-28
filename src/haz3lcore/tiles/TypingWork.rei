/* The work of typing a text, counted by the walks that do it: pieces visited,
   not time. Parser stops the assistant's edits by it. */
let total: ref(int);
let add: int => unit;
