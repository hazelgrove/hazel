WRONG

Shorthand: `S = {type T; let x : T; let r : T -> Int}`, `E = {type T = Int; let x = 1; let r = fun (n : Int) -> n + 1}`, `F : S -> S`, `G : ∀a. S`.

## 1. Law of holes (`e` accepted, `e'` with hole rejected)

### 1a. Member/result `@` dropped in `[h|k]` but kept in `[h|·]` (signatures & functions)
```hazel
let p =
  if c then (module H2 : S = E in module H = {module P = H2} in (H, H))
       else (module K : {module P : S} = {module P = E} in (?, K))
in p.1.P.r(p.0.P.x)
```
- **Filled `e` (`?` = `K`):** Branch 1 has `h2 : S, h : {P : S@h2}`, type `({P : S@h2}@h, {P : S@h2}@h)`. Branch 2 seals `K`, giving `k : {P : S}` (no `@` on `P`), type `({P : S}@k, {P : S}@k)`. Join drops `@` on `P`: `[h|k] : {P : S}`, `p : ({P : S}@[h|k], {P : S}@[h|k])`. Thus `p.0.P.x : [h|k].P.T`, `p.1.P.r : [h|k].P.T -> Int`; `[h|k].P.T ~ [h|k].P.T` — **no error**.
- **Holed `e'` (`?`):** Element 0 joins `{P : S@h2}@h` with `?@•` to `{P : S@[h2|·]}@[h|·]` (`@h2` beside `?` is `@[h2|·]`). Element 1 gives `{P : S}@[h|k]`. By `(ρ@Q)/P = ρ@Q`, `p.0.P : S@[h2|·]` (`p.0.P.x : [h2|·].T`), while `p.1.P : S@[h|k].P` (`p.1.P.r : [h|k].P.T -> Int`). `[h2|·]` and `[h|k].P` do not agree — **error**.
- **Same bug for a function whose result is a joined thing:**
  `let p = if c then (module H2 : S = E in let f = fun (u : Int) -> H2 in (f, f)) else (let f = fun (u : Int) -> (module K : S = E in K) in (?, f)) in p.1(0).r(p.0(0).x)`.
  In `e` (`f`), `[f1|f2] : Int -> S` (`@h2` dropped), so both calls have `[f1|f2](0).T` (**no error**). In `e'` (`?`), `p.0 : (Int -> S@[h2|·])@[f1|·]` gives `p.0(0).x : [h2|·].T`, while `p.1(0).r : [f1|f2](0).T -> Int` (**error**).
- **Repair:** Allow any normalized per-branch path `Pᵢ` in a vector slot `[P₁|…|Pₙ]_b`, and distribute `.m` and `(Q)` over vectors before taking first names: `[h|k].P = [h2|k.P]` (agrees with `[h2|·]`), `[f1|f2](0) = [h2|f2(0)]` (agrees with `[h2|·]`).

### 1b. Compound paths in `~` and `fits` (`F([h|·]).T`, type arguments, signatures)
```hazel
let p = if c then (module H : S = E in (H, F(H).x)) else (module K : S = E in (?, F(K).x)) in F(p.0).r(p.1)
let p = if c then (module H : S = E in (H, G@<H.T>.x)) else (module K : S = E in (?, G@<K.T>.x)) in G@<p.0.T>.r(p.1)
let m = if c then (module H : S = E in {module I = H; type U = H.T}) else (module K : S = E in {module I = ?; type U = K.T}) in F2(m) # F2 : {module I : S; type U = I.T} -> Int #
```
- **Filled `e` (`?` = `K`):** `F([h|k]).T ~ F([h|k]).T`, `G@<[h|k].T>.T ~ G@<[h|k].T>.T`, and `fits` checks `[h|k] ≡ [h|k]` and `[h|k].T ~ [h|k].T` — all **no error**.
- **Holed `e'` (`?`):** Asks `F([h|·]).T ~ F([h|k]).T`, `G@<[h|·].T>.T ~ G@<[h|k].T>.T`, and (since forgetting `@` fails `[h|k].T ~ ζ.I.T`) `fits` checks `[h|·] ≡ [h|·]` and `[h|k].T ~ [h|·].T`. By `rules.md` §4–5, `~` and `fits` compare paths by `≡`; `gaps.md` defines agreement only on two vectors of one `b` and bars gap-agreement from equality — all three **error**.
- **Repair:** Extend path agreement structurally to `P.m`, `P(Q)`, `P@<τ̄>` (using `~` on `τ̄`), use it (accepting *open*) in `~` and `fits`, and make `(same)` (`rules.md` §3) return *open* when a gap `·` occurs in the term.

### 1c. Premature *yes* in "Where a name ends" (nested sigs, `F([h|·]).T`, two members = one thing)
- **Nested signatures:**
  `let f = fun (u : Int) -> if c then (module H : S = E in {module J = H; module G = {module I = H; let v = H.x; let r = H.r}}) else (module K : S = E in module L : S = E in {module J = L; module G = {module I = K; let v = ?; let r = L.r}}) in let m = f(0) in m.G.r(m.G.v)`.
  - `e` (`v = L.x`): `J : S@[h|l]`, `G.I : S@[h|k]`, `G.v : [h|l].T`, `G.r : [h|l].T -> Int`. Inside `G`, `I` is *no*, so outer `J` wins for both (`ζ.J.T`) — **no error**.
  - `e'` (`v = ?`): `G.v : [h|·].T`. In nearest sig `G`, `I` (`[h|k]`) is the sole candidate and answers *yes* -> `v : ζ_G.I.T`, while `r : ζ.J.T -> Int`; `m.G.I.T ~ m.J.T` — **error**.
- **Whole vs. part (`F([h|·]).T`):**
  `let f = fun (u : Int) -> if c then (module H : S = E in {module I = H; module M = F(H); let v = F(H).x; let r = F(H).r}) else (module K : S = E in module L : S = E in {module I = L; module M = F(K); let v = ?; let r = F(L).r}) in let m = f(0) in m.r(m.v)`.
  - `e` (`v = F(L).x`): whole `M` (`F([h|k])`) is *no* for `F([h|l])`, part `I` (`[h|l]`) wins -> both `F(ζ.I).T` — **no error**.
  - `e'` (`v = ?`): whole `M` answers *yes* for `F([h|·])` before parts are checked -> `v : ζ.M.T`, `r : F(ζ.I).T -> Int`; `m.M.T ~ F(m.I).T` — **error**.
- **Two members that are one thing (`@` aliasing):**
  `let f = fun (u : Int) -> if c then (module H : S = E in {module R = H; module G = {module P = H; module Q = H}}) else (module K : S = E in module L : S = E in {module R = L; module G = {module P = K; module Q = ?}}) in let m = f(0) in m.R.r(m.G.Q.x)`.
  - `e` (`Q = L`): `G.Q` (`[h|l]`) skips `G.P` (`[h|k]`) and gets `@ζ.R` — **no error**.
  - `e'` (`Q = ?`): `G.Q` (`[h|·]`) matches `G.P` (`[h|k]`) in nearest sig `G` (*yes*) -> `G.Q : S@ζ_G.P`; `m.G.P.T ~ m.R.T` — **error**.
- **Repair:** See §4.

- *Tried and found right:* nested vectors `[[h1|·]|k]` vs `[[h1|h2]|k]` and collapsed inner `?` (`[·|k]` vs `[[h1|h2]|k]`) preserve `⊑`; 3-branch pure-vector joins preserve `⊑`; `z₁' ⊓ z₂'` alone is monotone (`zᵢ' ⊑ z ⟹ z₁' ⊓ z₂' ⊑ z`); dependent entries `{f : h1.T -> U} ⊓ {f : ? -> U}` give `[h1|·].T -> [h2|k2].U`, matching `[h1|k1].T`.

## 2. Soundness without a hole and without `?`
- **Strictly `?`-free (no hole, no written `?`, no implicit `?`):** **no counterexample** from `gaps.md`. Without any `?`, no gap `·` can form; agreement becomes equality, join becomes `rules.md` §6, and "Where a name ends" becomes exact match (`rules.md` §6–7).
- **No written hole and no written `?` (Hazel's `[] : [?]` and `fun z -> z : ? -> ?` introduce `?` implicitly):**
  ```hazel
  let E_str = {type T = String; let x = "a"; let r = fun (s : String) -> 0} in
  let t =
    if true then (module H1 : S = E in module H2 : S = E_str in ([H1.x], fun z -> z, [H2.r]))
            else (module K  : S = E in ([], fun (z : K.T) -> z, []))
  in case (t.0, t.2) | (x :: _, r :: _) => r(t.1(x)) | _ => 0 end
  ```
  - Branch 1: `([h1.T], ? -> ?, [h2.T -> Int])`; Branch 2: `([?], k.T -> k.T, [?])`; Join: `t : ([[h1|·].T], [·|k].T -> [·|k].T, [[h2|·].T -> Int])`.
  - `x : [h1|·].T`, `r : [h2|·].T -> Int`. `t.1(x)` asks `[h1|·].T ~ [·|k].T` (*open*) -> `[·|k].T`; `r(t.1(x))` asks `[·|k].T ~ [h2|·].T` (*open*) -> `Int` (**accepted**).
  - At runtime (`true` runs): `x = 1` (`H1.T`), `t.1 = fun z -> z` (cast `(? -> ?) => (? -> ?)`), `r = H2.r` (cast `(String -> Int) => (? -> Int)`). `r(t.1(x))` fails cast `1 : Int => String` (**stuck**). With `H2 : S = E` (both `type T = Int`), `r(t.1(x))` **succeeds silently, using `H1.T` as `H2.T`**.
- **Repair:** Statically unavoidable under the Law of Holes (each step is forced by a filling); to prevent silent `H1.T`/`H2.T` mixing at runtime, tag each sealed abstract type with a fresh runtime brand instead of erasing all abstract types to bare `?`.

## 3. Branch order, nested `if` grouping, and non-transitive agreement
- **Grouping of nested `if`s (refutes Law 2):** Let `A : S`, `B : S` be distinct modules in scope.
  ```hazel
  # Left grouping (REJECTED) #
  let m = if c1 then (if c2 then A else B) else ? in A.r(m.x)
  # Right grouping (ACCEPTED) #
  let m = if c1' then A else (if c2' then B else ?) in A.r(m.x)
  ```
  - *Left:* `(S@A, S@B)` drops `@` to `S`; `(S, ?@•)` stays `S` (no `@`). `m : S@m`, `m.x : m.T`; `A.r(m.x)` asks `m.T ~ A.T` — **error**.
  - *Right:* `(S@B, ?@•)` gives `S@•` (`gaps.md`); `(S@A, S@•)` stays `S@•`. `m : S@•`, `m.x : ?`; `A.r(m.x)` asks `? ~ A.T` — **accepted**. (`gaps.md` also omits `@h ⊓ @•` and `none ⊓ @•`, hitting `(module H : S = E in H, A, ?)` identically.)
  - **Repair:** Represent branch `@`-paths as general path vectors (`[A|·]` instead of `•`, `[A|B]` instead of dropping `@`), treating outer `A` as `[A|A]`: both `[[A|B]|·]` and `[A|[B|·]]` reject `A.r(m.x)` (`B ≠ A`) and `m.x + 1`.
- **Agreement used as equality:** (i) "Where a name ends" answers *yes* for `w = [h|k]` on `z = [h|·]`, violating `gaps.md`'s own "No equality" rule (1c, §4); (ii) `[h1|·] ~ [·|k] ~ [h2|·]` bridges `H1.T` to `H2.T` via `t.1` (§2); (iii) `(same)` is not restricted to gap-free terms, letting `[h|·]` vs `[h|·]` answer *yes*.
- *Tried and found right:* swapping two branches is symmetric (union of finite maps); 3-way pure-vector joins `[h|·]`, `[·|k]`, `[h'|·]` fail in every order and grouping.

## 4. "Where a name ends"
1. **Is *yes* for `w` having all of `z` and more right?** **No.** It guesses that `z`'s gap fills to `w`, turning `[h|·].T` into concrete `ζ.K.T` and breaking the Law of Holes whenever a filling picks another member (1c). The runtime cast argument proves runtime safety, not static monotonicity.
2. **Is the two-different-members exception needed?** **Yes** (if *yes* is kept): without it, `{I = [h|k]; J = [h|l]; v = [h|·].T; r = [h|l].T -> Int}` immediately fails (`v : ζ.I.T`, `r : ζ.J.T -> Int`).
3. **Is it complete?** **No** — five gaps: (i) ignores outer enclosing signatures (1c); (ii) ignores whole-path vs. part-path candidates like `M = F([h|k])` vs. `F(I)` (1c); (iii) member aliasing checks only earlier members, so `Q = [h|·]` falsely aliases `P = [h|k]` (1c); (iv) misses a second candidate that *agrees* (*open*, not *different*), e.g., `J = [h|·]` or `•`; (v) misses gaps nested inside vectors (`[[h1|·]|k]`) or paths (`F([h|·])`, `G@<[h|·].T>`).
4. **Better rule that never falls back to `?`?** **Yes: finite candidate-set paths `{P₁, …, Pₘ}`.**
   - If `z` has no gap anywhere inside it, keep `rules.md` §6.
   - If `z` contains a gap, collect **all** non-*no* spellings `C(z)` across **all** enclosing signatures (whole and part paths), adding an abstract-unknown `★` if any enclosing signature has a hole or `@•` candidate.
   - `C(z) = ∅`: scope error (every filling fails). `C(z) = {P}` (no `★`): spell as `P` (unique valid filling). `|C(z)| ≥ 2` or `★ ∈ C(z)`: spell as `{P₁, …, Pₘ}.T` (for `@`, `@{P₁, …, Pₘ}`), which is **abstract** (never agrees with `Int`, `→`, etc.), agrees (*open*) with `Q.T` iff some `Pᵢ` agrees with `Q` (`★` agrees only with abstract `Q.T`), and joins by pairwise agreeing joins. This is the tightest type satisfying both the Law of Holes and abstraction preservation, and never falls back to `?`.

## 5. The law "Moving out"
**False as stated** (both sentences fail even when `b` hides nothing and `X ∉ FV(c, b)`):
```hazel
# Inside (REJECTED) #
let m = if c then (module X : S = E in X) else ? in m.x + 1
# Outside (ACCEPTED) #
let m = (module X : S = E in if c then X else ?) in m.x + 1
```
- **Inside:** `x` is hidden by branch 1, so `S@x` beside `?@•` gives `S@[x|·]`, `m.x : [x|·].T`, and `m.x + 1` is an **error**.
- **Outside:** `X` is outside `if`, so `S@X` beside `?@•` gives `S@•` (`gaps.md`), `m.x : ?`, and `m.x + 1` is **accepted** (and the types `S@[x|·]` vs `S@•` differ even without `+ 1`). Replacing `?` with `module Y : S = E in ?` refutes "accepted outside ⟹ accepted inside" identically.
- **Missing hygiene:** `X ∉ FV(c, b)`, and for `case`, `FV(E) ∩ BV(p) = ∅` (`E` mentions no pattern variable of that branch).
- **Exact condition under `gaps.md` as written:** `X ∉ FV(c, b)`, `FV(E) ∩ BV(p) = ∅` (for `case`), **and** no `@`-path in `a`'s synthesized type mentioning `X` (or a module hidden by `E`) is joined with `@•` in `b`. (Then every `X.T` beside `?` gives `[x|·].T` inside vs `X.T` outside — same up to name — and every non-`@•` pairing either drops `@` in both or joins `@[x|y]` inside while dropping `@` outside.)
- **Repair so it holds with hygiene alone:** Make outer `@P` beside `?@•` give `@[P|·]` instead of `@•` (same repair as §3); then Inside gives `S@[x|·]` and Outside gives `S@[X|·]`.
