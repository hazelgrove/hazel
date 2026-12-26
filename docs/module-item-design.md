# Scoped items in modules

Expected results before implementation. P means `proof_of true end`, p₀
means `proof_object true end`. A dash leaves the result of erroneous
code unspecified. All other rows expect no errors.

| Program | Type or error | Value or observation |
|---|---|---|
| `{ theorem p = true }` | { let p : P } | { let p = p₀ } |
| `{ theorem p = true }.p` | P | p₀ |
| `{ theorem p = false }.p` | proof_of false end | proof_object false end |
| `{ theorem p = true; let q = p }.q` | P | p₀ |
| `{ theorem p = 1; let x = 0 }.x` | Int, expected Bool at 1 | 0 |
| `{ theorem _ = true }` | bad theorem binder | — |
| `{ theorem p = p }` | unbound p | — |
| `{ theorem p = true; let p = 3 }.p` | Int | 3 |
| `{ let p = 3; theorem p = true }.p` | P | p₀ |
| `let p = 2 in ({ theorem p = true }.p, p)` | (P, Int) | (p₀, 2) |
| `module M = { theorem p = true } in p` | unbound p | — |
| `module M : { let p : proof_of true end } = { theorem p = true } in M.p` | P | p₀ |
| `module M : { let p : Bool } = { theorem p = true } in M.p` | incompatible member | — |
| `module M : {} = { theorem p = true } in M.p` | missing p | — |
| `{ use Float }` | {} | {} |
| `{ use Float; let x = 1 + 2 }.x` | Float | 3.0 |
| `{ use Int; let x = 1 + 2 }.x` | Int | 3 |
| `{ use Nat; let x = 1 + 2 }.x` | Nat | 3 |
| `{ use SInt; let x = 1 + 2 }.x` | SInt | 3 |
| `{ use Bool; let x = 1 }.x` | Int, invalid use | 1 |
| `{ type T = Float; use T; let x = 2 }.x` | Float | 2.0 |
| `{ use Float; use Int; let x = 2 }.x` | Int | 2 |
| `({ use Float; let x = 1 }.x, 1)` | (Float, Int) | (1.0, 1) |
| `{ hide 1; let x = 1 }.x` | Int | 1 |
| `{ eval 1 + 2; let x = 1 + 2 }.x` | Int | 3 |
| `{ pause 1 + 2; let x = 1 + 2 }.x` | Int | 3 |
| `{ debug 1; test true end }` | {} | {}, pass |
| `{ let x = 1; hide x; let y = x }.y` | Int | 1 |
| `{ pause 2 }` | {} | {} |
| `({ hide 1 + 2; 1 + 2 }, 1 + 2)` | ({}, Int) | ({}, 3), outer addition visible |
| `{ use Int; theorem p = true; debug 2; test false end; let x = p }.x` | P | p₀, fail |
