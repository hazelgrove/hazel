# Checking again after an edit

Start from [#3609](https://github.com/hazelgrove/hazel/pull/3609). Keep a definition’s result inside the ordinary checker, before it checks the rest of the program. Keep the worker change separate. I would turn down both the separate assembly rules in #2469 and the graph in #3633. The former makes a second place to decide what a module exports. The latter observes value lookups on a fixed list and still leaves old contexts in the editor.

## Where to stop

In `let x = 1 in let y = x + 1 in y`, change `1` to `2`. Check the first definition. Its binding still says exactly the same thing. Return the previous extended context and reuse the second definition. Change the final `y` to `0` and the second definition still stands, but its pattern now needs an unused warning.

Use #3609’s `DefinitionWalk.prepare` around `Statics.let_binding`, called from both `Let` and `Module.binding_item`. Keep the result computed with an empty local Info map. Finish with the actual co-context of the rest on return. Handle type declarations and statements at the same boundary. Descend through module literals and item chains, including nested members. Stop at a function. In `let f = fun x -> let y = ? in y + x in f`, changing the addition can constrain the hole. Recheck all of `f`.

## What the editor must see

In `let a = 1 in let b = ? in b`, change `1` to `true`. Even when the hole’s type stays put, completion there must see `a : Bool`. In [#3633](https://github.com/hazelgrove/hazel/pull/3633) both DefStatics and its Adapton variant updated the input contexts but kept stale contexts inside expression Infos. Agreement on diagnostics and elaboration missed this. Keep #3609’s replacement of the old context tail and ancestor path throughout a reused result. Recheck when either replacement fails.

## Delivery

First establish equality with a fresh check locally. Then put #3611’s versioned page queries, #3627’s worker replies and #3628’s slide lifecycle in the worker change. In `m.le`, rename `length` to `lemon` and immediately press Tab. Only a current answer may supply the completion. This law also applies while the worker is late, independently of how much work checking saved.
