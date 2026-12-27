# Editor and other laws at dev 4c98986b4b

The largest gaps concern deletion (all keys can do nothing), Tab (the wrong delimiter can disappear) and saved conversations (only marker counts matter).
Locations are relative to `test/`. A pair of counts gives the quick and additional slow samples of one law (QuickAndSlow.re:43–88).
“Readable” means a reader can recover the condition and its exceptions in a minute. Missed faults below are source-level examples, untested.

## Editing and selection

### Every short edit of an unfinished form has a term (Test_Editing.re:3575)

**Statement.** Typing the form and moving to the start must succeed, and after each successful action including positioning, building an expression for semantics must return normally.  
**Inputs.** 40 cases from 19 forms at 3459, zero to string length character moves right, then 1–4 inserts (`x`, `1`, `+`, space), character moves or deletes (3536–74).  
**Exceptions.** Setup fails on action errors (58–87), subsequent errors keep the old state (3581–90). Exceptions propagate.  
**For us.** Readable yes | Claims more at 3576 if a rejected edit counts, since all random actions can fail | Weak against a builder returning a hole for every malformed result.

### edits keep the caret in a token, and delete what is selected or next (Test_SelectionEdits.re:111)

**Statement.** Before and after one more selection, any inner caret must be inside an existing token, including after the trial actions. With a selection all tested deletions must print alike, and specified deletions must retain the preceding sibling projector ID if present.  
**Inputs.** 100/1000 cases, seven starts at 16, up to 24 token moves left and 1–8 mixed edits including folds and probes (Test_RoundtripFuzz.re:82–144). Trial actions at 47–68 include unselect, fold, manual probe, cut and local deletions, plus line-left deletion when selected.  
**Exceptions.** Test_RoundtripFuzz.re:23–28 silently keeps the state on errors or exceptions, even in trials. Text omits holes and manual refractors. Without selection only forward deletions and, inside a token, character backspace must preserve the projector (81–103). Lines 8–14 flag keyword, word-backspace and formatting gaps.  
**For us.** Readable no, three different action sets govern three checks | Claims more at 3–7, 51 and 114, since 69–78 use the first deletion as expected text and never check the next character | Weak even if all deletion keys leave selected `23` in `1 + 23 + 4` untouched.
