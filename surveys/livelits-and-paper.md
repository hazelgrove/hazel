# User-defined livelits against PLDI 2021

## Decisions for the designer

1. **Which names can a model use?** The paper checks stored state in an empty context, leaving client names to splices and parameters. From #3453 a user-defined integer livelit can take `^n(x)` under `let x = 3`, even though the editor may have no value for `x`. Follow the paper so the editor and the program agree.
2. **What can be saved?** The paper requires automatic serialization and excludes functions. #3453 checks ordinary types, so even `type Model = HTML` can hide event handlers. Follow the paper and check what can occur inside each model type.
3. **What is generated?** The paper decodes and checks a function of the listed splices. #3453 turns `^n(3)` into a call to the module's `expand` on 3, and #3443 puts splice values inside its argument. Ask whether computing the answer directly is enough for Hazel's clients.

## Baseline

On dev 1914ec3d, `let x = 3 in ^slider(x)` gets “Bad internal livelit model”. The built-in slider accepts integer literals and a minus applied to one (`src/language/Livelit.re:19–25`). After checking the argument against the model type, `src/language/statics/Statics.re:2234–2263` passes the written term to the expander and marks failure (`src/web/app/inspector/CursorInspector.re:1167`). In #3453, `src/language/statics/UserLivelit.re:125–130,161` always supplies an expansion for a defined use.
