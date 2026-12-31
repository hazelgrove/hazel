WRONG

Shorthand: `S = {type T; let x : T; let r : T -> Int}`, `E = {type T = Int; let x = 1; let r = fun (n : Int) -> n + 1}`, `F : S -> S`.

## 1. Law of holes
- **1a (`no` against a non-abstract type): RIGHT.** Every `P.T` surviving `⇓` (`rules.md` §1–2) comes from an abstract `type T` written in a signature: transparent `type T = τ`, applied type functions `D(τ̄)`, `rec` unfoldings, `@` of a transparent module (`{type T = Int}` projects `Int`, not `P.T`), and instantiated type variables all reduce away from `P.T`. Holes/`?` cannot turn a transparent `type T = τ` into an abstract `type T`, and abstract `h.T` joins only with `?` or abstract `k.T`, so every error-free filling `e` stays abstract there.
- **1b (`no` for two plain vectors of one `b` differing at a place) and 1c (`no` for a plain vector against an outside path): RIGHT.** A plain hidden name `h` of branch `i` comes from a binder/seal/no-path expression inside branch `i`; holes/`?` turn an existing `@P` into `@•` or `@[…]`, never into a fresh no-path name, so `h ≠ h'` and `h ≠ P` hold in every error-free filling `e`.
- **Two remaining gaps in v2 for the Law of Holes:**
  1. *Unspecified join `⊓` for Rule 2 Bullet-3 *open* pairs:*
     `let p = if c then (module H2 : S = E in module H = {module P = H2} in (H, H)) else (module K : {module P : S} = {module P = E} in (?, K)) in if d then p.0.P.x else p.1.P.x`.
     Filled `e` (`(K, K)`): both sides are `[h|k].P.T`, join is `[h|k].P.T` (**no error**). Holed `e'` (`(?, K)`): `[h2|·].T` vs. `[h|k].P.T` is *open* by Bullet 3, but has no vector union; refusing the join breaks Law 1 (and defining it hits the trilemma in §3).
  2. *`fits` (`rules.md` §5) checks `P' ≡ P`:*
     `let m = if c then (module H : S = E in {module I = H; type U = H.T}) else (module K : S = E in {module I = ?; type U = K.T}) in F2(m)` (`F2 : {module I : S; type U = I.T} -> Int`).
     In `e'` (`?`), forgetting `@` fails (`[h|k].T ~ ζ.I.T`), so `fits` checks `[h|·]` against `[h|·]` — which by Rule 2 answers *open*, never *yes*. **Repair:** explicitly allow *open* for `P' ~ P` in `fits` (as `final-holes-rules.md` §1 does for `•.T`).

## 2. Abstraction (hidden abstract type accepted as `Int` without `?` for that value)
Rule 3 says *"A path without a gap ends as in §6"*, leaving `final-holes-rules.md` §4 unchanged — where an *open* member candidate turns a hidden type into **`?`** and a member `@` into **`@•`**:
```hazel
# 2a: v is H.x / K.x (no ? for v), yet accepted as Int #
let f = fun (u : Int) ->
  if c then (module H : S = E in {module I = H; let v = H.x})
       else (module K : S = E in {module I = ?; let v = K.x})
in f(0).v + 1
```
- Body: `{I : S@[h|·]; v : [h|k].T}`. At `fun` end, `[h|k]` has no gap -> §6 + `final-holes-rules.md` §4 asks `I` (`[h|·]`) for `[h|k]` -> *open* -> `v : ?` -> `f(0).v + 1` asks `? ~ Int` — **accepted**.
- **2b (no `if` needed):** `let f = fun (u : Int) -> module H : S = E in {?; module I = H; let v = H.x} in f(0).v + 1` (and `{module M = ?; let v = H.x}`). The module hole `?` (or `M : ?@•`) comes first and is *open* for `h` -> `v : ?` -> `f(0).v + 1` — **accepted**.
- **2c (member `@` leak):** `let f = fun (u : Int) -> if c then (module H : S = E in {module P = H; module Q = H}) else (module K : S = E in {module P = ?; module Q = K}) in f(0).Q.x + 1`. `Q` (`[h|k]`, no gap) asks earlier `P` (`[h|·]`) -> *open* -> `final-holes-rules.md` §4 gives `Q : S@•`, so `f(0).Q.x : ?` -> `f(0).Q.x + 1` — **accepted**.
- **Smallest repair:** Amend `final-holes-rules.md` §4 so an *open* candidate for an ending hidden type `P.T` yields **`[·].T`** (not `?`), and for an ending member `@` yields **`@[·]`** (not `@•`).

## 3. Joins with `[·]` and order of three branches of hidden things
```hazel
let p = if c then (module H1 : S = E in module H2 : S = E in (H1, H1.x, H2.x)) else (?, ?, ?) in
# Left grouping (ACCEPTED if Bullet-3 join gives [·].T): #  if d1 then (if d2 then F(p.0).x else p.1) else p.2
# Right grouping (REJECTED): #                             if d1' then F(p.0).x else (if d2' then p.1 else p.2)
```
- `p.0 : S@[h1|·]` (`F(p.0).x : F([h1|·]).T`), `p.1 : [h1|·].T`, `p.2 : [h2|·].T` (all hidden, no outside `A`).
- `F([h1|·])` vs. `[h1|·]` is *open* by Bullet 3 (and cannot be *no*: `F` could be `fun (x : S) -> x`), with no vector union:
  - If Bullet-3 `⊓` yields **`[·].T`**: Left grouping gives `(F([h1|·]).T ⊓ [h1|·].T) ⊓ [h2|·].T = [·].T ⊓ [h2|·].T = [h2|·].T` (**accepted**), while Right grouping gives `[h1|·].T ⊓ [h2|·].T` -> Bullet 1 (`h1 ≠ h2`) -> **rejected**. Same for a 3-branch `case` joined two at a time (`(F(p.0).x, p.1, p.2)` accepted vs. `(p.1, p.2, F(p.0).x)` rejected).
  - If Bullet-3 `⊓` picks left/right: breaks 2-branch swap symmetry (Law 4) on `(if d then F(p.0).x else p.1)` vs. `(if not d then p.1 else F(p.0).x)` when joined with `p.2`.
  - If Bullet-3 `⊓` errors: breaks Law 1 on §1's `if d then p.0.P.x else p.1.P.x`.
- *Tried and found right:* `[·].T ⊓ P.T = P.T` alone on plain vectors (`[·].T`, `[h1|·].T`, `[h2|·].T`) is order- and grouping-independent because `[·].T` is an identity for `⊓`.
- **Smallest repair:** Represent the join of non-unifiable *open* paths as a conjunction set `{P, Q}` (agreeing with `R` only when every member agrees with `R`), so both groupings reject `p.2`; or else define Bullet-3 `⊓` as `[·].T` and list Bullet-3 nested-`if` grouping as a known exception alongside outer `@•` (checking all branches together in a multi-branch `case`).

## Note on Law 3 ("Moving out")
Law 3 dropped "`b` hides nothing" and is false even **without a hole**: `if c then (module X : S = E in X.x) else (module Y : S = E in Y.x)` is accepted (`[x|y].T`), while `module X : S = E in if c then X.x else (module Y : S = E in Y.x)` is rejected (`X.T` vs. hidden `y.T`); similarly with a hole (`b = module Y : S = E in (?, Y.r)`), Inside is accepted and Outside is rejected. **Repair:** add "`b` hides nothing" to Law 3.
