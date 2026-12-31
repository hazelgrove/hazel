# Dependent results · #3838 · 333afeadfb

**Go on after basing eta on checked paths and closing result types and known paths together.** The binder fits Hazel’s existing signature machinery. Today eta can equate different calls, and a hole in an unused field can break a valid call.

## What follows from paths

* **Dependent arrow.** Check S outside the binder and R under a fresh m of type S. At path P, `(m:S) -> R` gives `R[P/m]`, substituting in known paths too. Compare results at one fresh path. The binder is new, but opening it follows the signature self rule (`Part.under_value`, `Definition.result_at`, `Question.opened`, `Compare.re:217`). Require a path only for dependencies surviving reduction and expected holes.
* **Function eta.** At equal arrow types, `fun p -> e` has outside path F if e and F(p) have equal paths at fresh p (`Compare.re:589`).
* **Module eta.** Rebuilding every value by its corresponding projection from P gives P if the full signature including type equations fits there, with no fresh seal (`statics/Path.re:347`). Both eta rules add a converse. Equal paths imply equal applications and projections. Inferring identity of the wholes is new. Agreement through a hole warrants only an unknown path.

## Three simplifications

1. **Use the matched pattern.** Take `F=(a=Int,b=Int) -> Int`, `S={type T;let x:T;let read:T -> Int}`, `f:F` and `h:F -> S`. In `h(f).read(h(g).x)` with g inline, Hazel accepts `fun (b=y,a=x) -> f(a=y,b=x)` and rejects correct forwarding `f(a=x,b=y)`. Both verdicts reverse with `(a=x,b=y)`. When f selects a, f and the accepted swap give 1 and 2 on the same input. Replace the source walk at `Path.re:35` with the order recorded at `Statics.re:7336`, as in `ModuleNames.as_matched`.
2. **Close once.** With `a:C` and `C={type T;let x:T}`, `let f=fun (m:C) -> {module M=m;let v=m.x} in (f(a).M.x:a.T)` passes in either field order. Deleting v or replacing its value with `?` gives `f(a).M.T` instead of `a.T`. Replace the type-only decision and second scope exit at `Statics.re:4329–4396` with one `Path.result`. Retain m for Known independently of whether `Definition.needs` requires it in the type.
3. **Open once.** Share the argument environment of `Definition.apply_path` and `path_of_known` with `Statics.applied` and `Typ.known_result`. Preserve the checked call or projection alongside its shorter path for eta. For `f=fun (_:Int) -> a` returning a module, `Statics.re:4432` recognizes `fun x -> f(x)` but misses `fun x -> let y=f(x) in y`. After `Path.bind` reduces projections, `h(A).read(h({let x=A.x;let y=A.y}).x)` passes for a parameter but fails for `A={let x=1;let y=2}`.

## The missing law

Keep substitution, naming an existing path, holes adding no errors and reordering independent definitions. Add **congruence in a client**. Substitution and eta must preserve which abstract types agree and which stay distinct under selection and further calls. `Test_ModuleEquality.re:3564` compares types alone, 3597 always supplies v, and 3657 swaps only positional arguments.

Checked small programs with the Hazel CLI and built `@check` on both revisions. `make ci-check` passed on 1096e5ec0c. I skipped the suite and browser.
