# Hazel Module System

## Overview

Hazel's module system provides ML-style module syntax as a **syntactic gloss over labeled tuples**. Modules use curly-brace syntax with `let`, `type` and `module` definitions, but are semantically equivalent to nested definitions producing a labeled tuple value. Module type annotations use **signature syntax** (`Sig` sort) in type position.

## Syntax

### Module Expressions

```
{ let x = 1; let y = true }           -- basic module
{ type T = Int; let x : T = 5 }       -- with type alias
{ let a = 1; test a == 1 end }        -- with bare expression (side effect)
{ let m = { let x = 1 }; let y = m.x } -- nested modules
{}                                      -- empty module
```

Modules are introduced with curly braces `{ }` containing semicolon-separated items. Each item is one of:

- **`let` binding**: `let pat = exp` — binds a value
- **`type` alias**: `type T = typ` — introduces a type alias
- **Bare expression**: Any expression, useful for `test` assertions and side effects

### Module Type Annotations (Signatures)

Signatures use the same curly-brace syntax in type position:

```
let m : { let x : Int; let y : Bool } = { let x = 1; let y = true }
let m : { type T = Int; let x : T }   = { type T = Int; let x = 1 }
type MSig = { let x : Int }
let m : MSig = { let x = 1 }
module Outer : { module Inner : { let x : Int } } = { module Inner = { let x = 1 } }
```

Signature items use `let name : Type` (note: colon, not equals) for value declarations, `type T = Type` for type aliases, and `module Name : Signature` for modules. A `module` item is read as a `let` of the same type, but its name may be capitalized. Without `: Signature`, the module may be any.

### Field Access

```
let m = { let x = 1; let y = 2 } in m.x   -- evaluates to 1
let outer = { let inner = { let a = 42 } }
in outer.inner.a                             -- evaluates to 42
```

Field access uses dot notation, the same as labeled tuple access. TyDi (type-directed completion) provides autocomplete suggestions for available member names when typing after a dot, based on the inferred type of the left-hand expression. This also works for labeled tuple field access and list dot projection. Jump-to-definition (Ctrl/Cmd+click) works for module names, navigating to the module's definition site.

### Qualified Type Access (`M.T`)

Type aliases defined inside modules can be accessed in type annotations using dot notation:

```
module M = { type T = Int } in
let x : M.T = 6 in x                        -- M.T resolves to Int

module M = { type A = Int -> Bool; type B = A } in
let f : M.B = fun x -> x > 0 in f           -- M.B resolves to Int -> Bool

module M = { module P = { type S = Int } } in
let x : M.P.S = 5 in x                      -- nested module access
```

This works for both `module` keyword and lowercase `let` bindings:

```
let m = { type T = Int } in let y : m.T = 6 in y   -- lowercase works too
```

Module aliasing propagates type exports:

```
module Geometry = { type Point = (Int, Int) } in
module Shapes = { module Geo = Geometry } in
let p : Shapes.Geo.Point = (0, 1) in p      -- aliasing preserves type exports

module M = { type T = Int } in
let n = M in let x : n.T = 5 in x           -- variable aliasing works too
```

TyDi provides type-aware completions after the dot in type position — typing `Mod.` will suggest available type members like `MyType`.

### Shadowing

When multiple bindings use the same name, the last one wins:

```
let m = { let x = 1; let x = 2 } in m.x   -- evaluates to 2
```

Only the final binding for each name is exported in the module's type.

### Sequential References

Later bindings can reference earlier ones in the same module:

```
let m = { let x = 1; let y = x + 1 } in m.y   -- evaluates to 2
```

### Module Keyword

The `module` keyword provides a binding form that supports capitalized names:

```
module M = { let x = 1; let y = 2 } in M.x + M.y   -- evaluates to 3
```

With type annotations:

```
module M : { let x : Int } = { let x = 42 } in M.x
module M : (x=Int) = { let x = 1 } in M.x
```

Inside module bodies:

```
{
  module Inner = { let z = 42 };
  let result = Inner.z
}
```

The `module` keyword introduces a new **MPat** sort for module name patterns, which treats both lowercase and capitalized identifiers as variable bindings (not constructors). MPat supports optional type annotation with `:`.

`ModuleExp(mpat, def, body)` expands to `Let(pat, def, body)` during statics (same expansion model as `Module(items)`). `ModuleMod(mpat, def)` expands to `ModLet(pat, def)` inside module bodies.

## What Works

| Feature                              | Status |
| ------------------------------------ | ------ |
| Module syntax (`{ let ... }`)        | Works  |
| Type inference (labeled tuple types) | Works  |
| Field access via `.`                 | Works  |
| Type aliases inside modules          | Works  |
| Bare expressions (side effects)      | Works  |
| Shadowing (last binding wins)        | Works  |
| Nested modules                       | Works  |
| Sequential references between items  | Works  |
| Signature syntax in type annotations | Works  |
| Type-directed error attribution      | Works  |
| Cursor inspector for Mod/Sig sorts   | Works  |
| Empty module `{}`                    | Works  |
| `module` keyword (`module M = ...`)  | Works  |
| Capitalized module names (`M`, `Io`) | Works  |
| MPat type annotations (`M : Sig`)    | Works  |
| Menhir parser (all module forms)     | Works  |
| Dot-label TyDi completion            | Works  |
| Qualified type access (`M.T`)        | Works  |
| Nested qualified types (`M.P.T`)     | Works  |
| Module aliasing (`module N = M`)     | Works  |
| Type-level dot TyDi completion       | Works  |
| Jump-to-definition for modules       | Works  |
| Explain-this for type projection     | Works  |

## Known Limitations

### Modules infer Prod types, not Sig types

Modules currently infer labeled tuple types, not signature types:

```
{ let x = 1 }   -- infers (x=Int), NOT { let x : Int }
```

Sig annotations in type position are desugared to labeled tuples before type checking. This means the cursor inspector shows `(x=Int, y=Bool)` rather than `{ let x : Int; let y : Bool }` for module types.

### No width subtyping

A module must have the members of its signature and no others, in any order. Each member has its own error: one that is too many, or of another type, at its name or its definition, and one that is missing at the module:

```
-- This ERRORS, at y:
let m : { let x : Int } = { let x = 1; let y = 2 }

-- Unlike real ML modules, the signature must be precise.
-- In the full implementation, the above should pass.
```

Similarly, a singleton module doesn't match an empty signature, and a singleton signature doesn't match a multi-member module, even though width subtyping would allow this in a full module system.

A signature names each `let` or `module` once: a second one of the same name is an error there.

### Capitalized names require `module` keyword

Capitalized identifiers are parsed as constructors in normal `let` bindings. Use the `module` keyword for capitalized module names:

```
module M = { let x = 1 } in M.x   -- OK: module keyword treats M as binding
let m = { let x = 1 } in m.x      -- OK: lowercase works with let
let M = { let x = 1 } in M.x      -- WRONG: M parsed as Constructor pattern
```

The statics has a fallback: if a capitalized name isn't a known constructor, it checks variable bindings. So `M.x` works in the body.

### Type declarations in signatures are not checked against the module

A signature's `type T = Int` is in scope in the items after it, which are checked at its definition (see Sig Desugaring). It is not a part of the labeled tuple that the signature stands for, so the module itself is not checked to define `T`, or to define it as `Int`, and `m.T` is the module's own:

```
-- No error, though the module defines no T:
let m : { type T = Int; let x : T } = { let x = 1 }
```

A type member is always written with a definition: `type T` alone is not a form, and in `type T = ?` the member is the unknown type.

### Labeled tuple edge cases

Because modules are syntactic sugar for labeled tuples, some edge cases from the labeled tuple system leak through:

```
-- No error below, even though it arguably should error:
let m : { let x : Int } = { let x = 1 }
-- m.x works, but m also has type (x=Int) which is a labeled tuple
```

## Architecture

### Sorts

Three sorts were added for the module system:

- **Mod** (`Sort.Mod`): Module items — `let x = 1`, `type T = Int`, bare expressions
- **Sig** (`Sort.Sig`): Signature items — `let x : Int`, `type T = Int`, `module M : S`
- **MPat** (`Sort.MPat`): Module name patterns — `M`, `M : { let x : Int }`

All follow the established sort patterns with forms, remolding, and MakeTerm parsing.

### Term Structure

**Module items** (`mod_term` in `Grammar.re`):

- `ModLet(pat, exp)` — let binding
- `ModType(tpat, typ)` — type alias
- `ModuleMod(mpat, exp)` — module keyword binding (`module M = ...`)
- `ModExp(exp)` — bare expression (side effects)
- `Invalid`, `EmptyHole`, `MultiHole` — error cases

**Signature items** (`sig_term` in `Grammar.re`):

- `SigLet(pat)` — value declaration (pattern includes optional `: Type`)
- `SigType(tpat, typ)` — type alias declaration
- `SigModule(mpat)` — module declaration (the module name pattern includes the optional `: Signature`)
- `Invalid`, `EmptyHole`, `MultiHole` — error cases

**Module name patterns** (`mpat_term` in `Grammar.re`):

- `Var(string)` — name (lowercase or capitalized)
- `Asc(mpat, typ)` — annotated name (`M : { let x : Int }`)
- `Invalid`, `EmptyHole`, `MultiHole` — error cases

**Expression level**: `Module(list(mod_t))` and `ModuleExp(mpat, exp, exp)` in `exp_term`
**Type level**: `Sig(list(sig_t))` in `typ_term`

### Expansion Model

Modules are **syntactic sugar**. They expand to standard Hazel expressions:

```
{ let a = 1; let b = 2 }
  -->  let a = 1 in let b = 2 in (a=a, b=b)
```

Expansion happens in two places:

1. **Statics** (`Statics.re`): On-demand expansion for type checking
2. **Elaborator** (`Elaborator.re`): Permanent expansion for evaluation

The expanded form uses nested `let`/`type` bindings with a final labeled tuple containing non-shadowed bindings. The statics lowering is implemented in `ModuleHelpers.re`.

### Type-Directed Expansion

When a module has a type annotation (ana type is a labeled tuple), the expansion adds type annotations to the names that `let` and `module` items bind, for proper error attribution:

```
let m : { let x : Int } = { let x = true }
  -- Expansion with ana=(x=Int):
  -- let (x : Int) = true in (x=x)
  -- Error appears on `true` (type mismatch: Bool vs Int)
```

Without this, type errors would appear on the synthetic tuple node which has no surface representation, making them invisible to the user. The `extract_ana_labels` function in `ModuleHelpers.re` extracts the label-to-type mapping, also of a signature given by an alias. The added annotation has an implicit id, so that it does not count as one of the item: the item cannot name the type variables of its line (see *Implicit quantification* in `parameterized-types.md`).

### Sig Desugaring

Sig types in annotations are desugared to labeled tuples via `Typ.desugar_sig`:

```
{ let x : Int; module M : { let y : Bool } }  -->  (x=Int, M=(y=Bool))
```

A type member is in scope in its own definition and in the items after it, nested signatures included. The labeled tuple has no place for it, so each use is replaced by the type it stands for: its definition, recursive if it mentions itself, or a type function if it has parameters. The substitution avoids capture, and a later member of the same name shadows an earlier one:

```
{ type T = Int; let x : T; let f : T -> T }  -->  (x=Int, f=Int -> Int)
```

`Typ.normalize`, statics and the type printer all go through `desugar_sig`. Before that, when statics reads a written signature (`ImplicitQuantification.resolve_written`), each `let` line quantifies the type variables that nothing binds there, so `{ let id : a -> a }` desugars to `(id=poly a -> a -> a)`. The module itself is not quantified. A free name in a `type` line is unbound.

This is a targeted transformation that only converts Sig nodes to Prod, preserving Parens and other type structure. It replaces `Typ.normalize` in the Asc cases to avoid stripping Parens wrappers from non-Sig type annotations.

### ID Preservation

Module expansion carefully preserves tile IDs for cursor inspector integration:

- **Curly brace + semicolon IDs** → Module expression annotation (absorbed via `adopted_ids` in MakeTerm)
- **ModLet/ModType tile IDs** → Expanded `Let`/`TyAlias` expressions (via `IdTagged.fast_copy`)
- **ModExp (bare expression)** → Fresh IDs (synthetic wrapper, no surface counterpart)
- **Synthetic tuple** → Fresh IDs (no surface counterpart)

This ensures clicking on any part of a module shows correct type information in the cursor inspector. The Elaborator keeps inline expansion (rather than calling `ModuleHelpers.lower` and then `elaborate`) to avoid ID lookup issues — it constructs wrapper expressions directly with preserved IDs.

### Qualified Type Access (M.T)

Type aliases inside modules are exposed via **TVarEntry injection**. When statics processes `let M = Module(items)`, `ModuleHelpers.collect_type_exports(ctx, items)` walks the items collecting type aliases resolved against a running context (handling internal references and recursive types). The result is injected as a `TVarEntry(Singleton(exports_ty))` into the body's context.

Resolution uses the existing `ProdProjection` normalization: `M.T` parses as `ProdProjection(Var("M"), Label("T"))`, and `weak_head_normalize` resolves `Var("M")` through `lookup_alias` → gets the exports Prod → `project_type` extracts the labeled field. Nested modules (`M.P.S`) work via chained ProdProjection.

**TVarEntry propagation** handles aliasing: when `def.term` is `Var(v)` or `Constructor(v, _)`, `Ctx.lookup_tvar(ctx, v)` finds the original TVarEntry, which is then injected for the new binding name. This covers `let n = M`, `module N = M`, and chained aliasing.

**Module aliasing in `collect_type_exports`**: `ModuleMod(Geo, Geometry)` where the RHS is a variable reference (not a literal module body) resolves the RHS variable's TVarEntry to propagate its type exports into the parent module's exports.

**Parameterized type aliases inside modules**: `module M = { type T(a) = +A(a) +B }` exports `T` with kind `(Type) -> Type`. `collect_type_exports` mirrors the parameterized-`TyAlias` statics: it builds a `TypAbs`-chain (the type-level type function) over the params (wrapped in `Rec` if self-referential) and stores it in the exports tuple. `M.T(Int)` then normalizes through the existing `TypParamAp` higher-kinded reduction — `weak_head_normalize` resolves the projection to the `TypAbs`/`Rec` form and β-reduces with the supplied argument.

For this resolution to work, `dot` precedence (10) must be tighter than `type_sum_ap` (11), so `M.T(Int)` parses as `(M.T)(Int)` rather than `M.(T(Int))`. `Kinding.judge` for `ProdProjection(_)` resolves the projection through `weak_head_normalize` before reading the kind, so a parameterized export reports `(Type, …) -> Type` instead of an unconditional `Type`.

**Constructors declared inside modules** are not added to the outer ctx as `ConstructorEntry` records — modules export only type aliases. So when `Cons(0) : M.List` is used outside the module, `Ctx.lookup_ctr` returns nothing. The type-checker handles this via `ctr_ana_typ` (which walks the analysis target's `get_sum_constructors`), and `Info.get_binding_site` mirrors the same path for var-highlight: peel `Arrow` layers from the constructor's analysis target (constructor-as-function position), call `Typ.get_sum_constructors`, find the variant by name, and use the variant's `ann.ids[0]` (the original declaration's tile id) as the binding-site id.

**Known limitations** (require TypeMember enrichment — see `plans/module-future-work.md`):
- Module-typed function parameters: `fun (m : { type T; let x : T }) -> m.T`
- Function return values: `let m = some_fn() in m.T`
- Signature type preservation: `desugar_sig` replaces a `SigType` entry's uses by its definition and keeps no member

### Sort Fallback Patterns

**Mod→Exp**: Bare expressions are valid module items. When in Mod context and no Mod form matches, the system falls back to Exp forms. This affects:

- Remolding (`remold_mod` in `Segment.re`)
- Form expansion (`effective_sort` in `Insert.re`)

**Sig→Typ**: Parallel fallback for signatures. Bare types in sig context fall back to Typ sort for robustness during partial editing.

**Semicolon special case**: When `;` is typed in Mod/Sig context, prefer ModSeq/SigSeq over CellJoin (Exp-sort `;`). This ensures semicolons act as item separators inside modules.

### Heterogeneous Prefix Forms

ModLet, ModType, SigLet, and SigType need different out vs body sorts. For example, ModLet's out sort is Mod (the form is a module item) but its body sort is Exp (what comes after `=`). `mk_pre'` in `Mold.re` and `mk_pre_c'` in `Form.re` support this:

```
ModLet  => mk_pre_c'(L, ["let", "="], P.let_, Mod, [Pat], Exp)   -- out=Mod, body=Exp
ModType => mk_pre_c'(L, ["type", "="], P.let_, Mod, [TPat], Typ) -- out=Mod, body=Typ
SigLet  => mk_pre_c'(L, ["let"], P.let_, Sig, [], Pat)           -- out=Sig, body=Pat
SigType => mk_pre_c'(L, ["type", "="], P.let_, Sig, [TPat], Typ) -- out=Sig, body=Typ
```

### Sort-Specific Grout Precedence

When a semicolon is deleted between module items, the resulting grout placeholder needs to separate items the same way semicolons do. In expression context, concave grout has tight precedence (34) so it gets absorbed into let/fun bodies. In Mod/Sig context, `Skel.mk` accepts an optional `~sort` parameter — signatures use `mod_seq` (47), and modules use `mod_gap` (46) so a real semicolon ends even a broken item. In a module, MakeTerm groups adjacent operands of the definition’s sort back into its body. For example, `{let x=1 2}` has a missing operator inside the definition of `x`.

When pasted text lacks a semicolon, the editor can open the next definition as an expression awaiting `in`. At a gap, `CanonicalCompletion` looks up the opener in the module forms before filling in delimiters. This keeps both definitions in `{let x=10 let y=3}` and leaves the gap marked.

The sort is threaded from `MakeTerm.re` where tile children are processed — the child sort is known from the tile's mold, so module body segments (`{...}`) get `sort=Mod` while expression bodies inside modules still get `sort=Exp`.

### Cursor Inspector and Statics Info

- **Mod items inside Module expressions**: Stored as `InfoExp` with `Cls.Mod(...)` (not `InfoMod`). This is because the `Module(items)` case in `uexp_to_info_map` expands items into nested Let/TyAlias expressions that share IDs with the Mod items. The elaborator looks up these IDs expecting `InfoExp` data (`self`, `ty`, etc.), so we cannot replace `InfoExp` with `InfoMod` without breaking elaboration. Instead, after expansion, we overwrite the cls field to `Cls.Mod(...)` so the cursor inspector displays the correct Mod sort and cls.
- **Sig items**: Stored as `InfoSig` (dedicated variant in `Info.t`). Sig items don't go through expression expansion, so there's no elaborator conflict.
- **InfoMod variant**: Exists in `Info.t` but is only used for edge cases (e.g., Mod items in MultiHole from parse errors). Not used for Mod items inside Module expressions.
- **Mod item cls names**: "Let definition", "Type definition", "Module definition", "Module expression"
- **Sig item cls names**: "Let declaration", "Type declaration", "Module declaration"
- **Sort colors**: Both Mod and Sig have dedicated colors in the cursor inspector header, gamma icon, toggle switch, and dividers
- **Cursor inspector type display**: Mod and Sig items show only the cls name, not a type. The binding type is not directly available from `InfoExp` fields (it lives in the Pat's `InfoPat.ty` in the statics map, which the cursor inspector doesn't receive). Showing the module tuple type would be misleading.

### Menhir Parser

The Menhir parser preserves `ModuleExp`/`ModuleMod` structure (matching MakeTerm) rather than desugaring to `Let`/`ModItemLet`. The AST has `ModuleExp(pat, exp, exp)` and `ModItemModule(pat, exp)` nodes. `Conversion.re` provides `mpat_of_pat`/`pat_of_mpat` helpers for bidirectional mapping between Menhir AST patterns and Hazel MPat terms. Both `IDENT` and `CONSTRUCTOR_IDENT` produce `VarPat` after the `MODULE` token.

Notable resolved issues: singleton labeled tuple types `(x=Int)` required a dedicated grammar rule; capitalized names after dot are handled via Constructor-to-Label conversion in `Conversion.re`; `QUOTED_LABEL` was added as an expression production for backtick-quoted labels.

### Module Semicolon Decoration

In `Arms.re`, module/sig semicolons render as lone shard hexagons (no arms to other pieces). Module/sig curly braces render as a pair with arm between them, filtering out semicolons.

---

## Key Files

### Core Implementation

| File                                    | Purpose                                                            |
| --------------------------------------- | ------------------------------------------------------------------ |
| `src/language/term/Sort.re`             | Sort enum with `Mod`, `Sig`, and `MPat`                            |
| `src/language/term/Grammar.re`          | `mod_term`, `sig_term`, `mpat_term`, `Module`/`ModuleExp` in exp   |
| `src/language/term/Mod.re`              | Mod term utilities and cls type                                    |
| `src/language/term/Sig.re`              | Sig term utilities and cls type                                    |
| `src/language/term/MPat.re`             | MPat term utilities and cls type                                   |
| `src/language/term/Cls.re`              | `Mod(Mod.cls)`, `Sig(Sig.cls)`, `MPat(MPat.cls)` variants         |
| `src/language/grammar/FormId.re`         | Module/Sig families + labels                                       |
| `src/haz3lcore/lang/Form.re`            | Module/Sig mold rows, `mk_pre_c'` helper                           |
| `src/haz3lcore/tiles/Mold.re`           | `mk_pre'` for heterogeneous prefix forms                           |
| `src/haz3lcore/tiles/Segment.re`        | `remold_mod`/`remold_sig`/`remold_mpat` with fallback patterns     |
| `src/haz3lcore/tiles/Skel.re`           | ModSeq/SigSeq semicolons chainable, sort-specific grout precedence |
| `src/haz3lcore/zipper/action/Insert.re` | `effective_sort` with Mod→Exp / Sig→Typ fallback                   |
| `src/haz3lcore/lang/MakeTerm.re`        | Module/Sig parsing with flattening                                 |
| `src/language/statics/ModuleHelpers.re` | Module lowering to nested let/type + labeled tuple                 |
| `src/language/statics/Statics.re`       | Module type checking, `desugar_sig` in Asc, Mod/Sig item info, module elaboration for dynamics |
| `src/language/statics/Info.re`          | `sort_of` returns Mod for InfoExp with Mod cls                     |
| `src/language/term/Typ.re`              | `desugar_sig` function                                             |
| `src/haz3lcore/pretty/ExpToSegment.re`  | Module and Sig pretty-printing to segments                         |
| `src/language/term/Abbreviate.re`       | Module abbreviation for probe display                              |
| `src/web/app/editors/decoration/Arms.re` | Module semicolon decoration                                       |

### CSS

| File                                     | What                                                                       |
| ---------------------------------------- | -------------------------------------------------------------------------- |
| `src/web/www/style/variables.css`        | `--token-mod`, `--token-sig`, `--shard-mod`, `--shard-sig` color variables |
| `src/web/www/style/editor.css`           | `.child-line.Mod`, `.child-line.Sig`, keyword bolding                      |
| `src/web/www/style/cursor-inspector.css` | Mod/Sig gamma, toggle-switch, header, divider colors                       |

### Tests

| File                                       | What                                                                      |
| ------------------------------------------ | ------------------------------------------------------------------------- |
| `test/statics/Test_Statics_Modules.re`     | 58 statics tests + 10 module keyword + 13 qualified type access tests     |
| `test/evaluator/Test_Evaluator_Modules.re` | 17 evaluator tests (module exprs, keyword, nested, probes)                |
| `test/evaluator/Test_Evaluator_Probes.re`  | Module probe tests (probes inside module bodies)                          |
| `test/evaluator/Test_Evaluator_ProbeCallStack.re` | Module functions in probe call stacks                               |
| `test/Test_MakeTerm.re`                    | Module/keyword parsing tests including nested modules                     |
| `test/Test_Elaboration.re`                 | 4 module elaboration tests (module → labeled tuple)                       |
| `test/Test_ExpToSegment.re`                | 6 module/sig roundtrip tests + 1 skipped (empty module structural diff)   |
| `test/Test_Editing.re`                     | 4 module editing tests (brace insertion, let inside module)               |
| `test/Test_Abbreviate.re`                  | 2 module abbreviation tests                                               |
| `test/Test_TyDi.re`                        | Dot-label, qualified, type-level dot completion and suppression tests     |
| `test/Test_Menhir.re`                      | 73 tests including module keyword, sig annotations, QCheck round-trips    |
| `test/Test_Equality.re`                    | Module alpha-equivalence tests (ModLet, MPat, ModuleMod)                  |
| `test/Test_Indentation.re`                 | Module body indentation and nesting tests                                 |
| `test/Test_RefractorSerialization.re`      | Module syntax round-trip through parse/print                              |
| `test/Test_MultiProbe.re`                  | Multi-probe in modules: probes definition exprs, not whole items          |

### In-Editor Documentation

| File                           | What                                                                                    |
| ------------------------------ | --------------------------------------------------------------------------------------- |
| `src/web/app/explainthis/data/DotTyp.re` | Explain-this content for type-level dot projection (`M.T`) |
| `src/web/init/docs/Modules.ml` | In-editor doc slide with 26 examples covering construction, signatures, and limitations |
