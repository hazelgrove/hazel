/* The work of typing a text, counted by the walks that do it: pieces visited,
   not time. Parser stops the assistant's edits by it. */
let total: ref(int);
let add: int => unit;

/* Included in total. Count separately so other typing work cannot hide
   repeated checks of saved pieces on short inputs. */
let cut_checks: ref(int);
let check_cut: unit => unit;

/* During from_scratch, incremental returns false. This bypasses saved
   tile ends, completeness and regrouted children, and the shortcuts in
   reassembly, settling, reassociation and local reformatting that check
   this flag. MakeTerm.from_zip_for_sem can still return a cached parse.
   Use MakeTerm.go_impl on the completed segment with its masks for a
   fresh parse. */
let incremental: unit => bool;
let from_scratch: (unit => 'a) => 'a;
