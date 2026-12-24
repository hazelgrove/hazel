# The livelits of #3443 on our modules

State of 24 December 2026: #3443 at its commit of that day, and modules up to piece 6 (#3451 is piece 4). All 41 slides of `docs/livelits` that define livelits check as plain modules once their helper members are allowed. The programs are in `test/statics/Test_LivelitsList.re` on this branch. "Ours" is the modules' side, "theirs" the livelits'.

## 1. What does not fit yet, most important first

**1. Extra members (ours, planned for piece 7).** `shape` and every helper is an error.
- Program: `let a : { let x : Int } = { let h = 1; let x = h } in a.x` gives "Module has members its signature does not declare: h".
- **Their side, works today:** add a hole item to the filled signature, `{ …; ? }`, or list the helpers without a type, `let css`. Listing them clears this error on all 41 slides. With the hole item, tried on small programs, a missing or wrong member still gets its error.
- **Our side:** nothing until piece 7, unless you want extra members allowed sooner.

**2. `type Model` without a definition (ours, piece 7).** It is silently read as a hole, so nothing is checked.
- Program: `let a : { type M; let x : M } = { type M = Int; let x = 1 } in a.x && true` gives no error.
- **Their side:** `Sig.TypeAbstract` doesn't exist here. With #2254 the signature can be a type with parameters, `type Livelit(m, a, e) = { type Model = m; … }`, used as `Livelit(Int, Int, Int)`. This gave the same errors as their filled signature on all 41 slides, and could replace `realized_livelit_sig`.

**3. #3443 never checks what `view` returns (theirs, a fault today).**
- Program: `let view = fun m : Model -> Pure("x")` in any definition gives no error on their build. Ours says "Expecting type Html.T but got inconsistent type String".
- Likely cause: they close builtin modules in a context without the other modules, so `Html.T` becomes `?`. Doing the same on our base in a throwaway build lost the type the same way. I didn't trace it in their code.
- **Their side:** close `Attr` first, then `Html`. That worked on our base.

**4. `Option` needs its parameter (theirs, and right).**
- `let x : Option = None in x` is an error here. One slide has it: `splice-row`, at `view_return @<[Option]>([])`.
- **Their side:** write `Option(Result)`, `Option(Exp)` or `Option(Html.T)`, also in the command types in `BuiltinsADT.re`.

**5. Labels and tuple entries are built differently here.** `Typ.fresh(Label(t))` no longer compiles; labels have their own sort. This affects their code that reads or builds tuples and dots, such as `labeled_ty` and `expose_splice_refs`.

**6. Second names for a library (theirs).** `module N = Lib in N.^f(3)` fails on their build because livelits are recorded only for a module written out in full. As plain modules it works here.

**7. What a view emits is unchecked (theirs, a choice).** `Attr.on_click("no")` passes where `Action = Int`. With `Html(a)` our base reports it.

**8. Two small parser gaps.** The fast text parser fails on these and falls back to a very slow one:
- a hole item in a signature: ours to add, and it matters if they take the hole-item route;
- `}}}`, as in modules three deep: on both sides.

**Errors that are right:** the three `functional-*` slides give the same errors here as on their build. `to_fixed` and `atan2` are ordinary builtins that #3443 adds.

## 2. Functions for the move

| #3443 uses | Here |
|---|---|
| `Typ.close` | `TypeDecl.close` |
| `Typ.alias_def` | `TypeDecl.resolve` (then `.typ`) |
| `Typ.bind_tvar`, `bind_named`, `Ctx.extend_alias` | same, plus an optional kind |
| `Typ.lookup_written` | `Ctx.lookup_in_term` |
| `Typ.sig_members` | same, without `~abstract` |
| `Typ.normalize`, `weak_head_normalize`, `meet` | same, other optional arguments |
| `Typ.unroll` | same, takes the context first |
| `Typ.resolve_vars`, `unbound_to_unknown`, `head_sig`; `Sig.find_value`, `item_of_member`; `ClosedSig.of_items` | same |
| `Typ.resolve_type_members` | missing; not needed with `Livelit(m, a, e)` |
| `Typ.close_over` | missing; `Poly` keeps a named binder |
| `Typ.canonicalize` | missing; casts go through `StaticsBase.cast_unless_equal` |
| `Sig.TypeAbstract`, `~coercible` in `Statics.re` | missing; piece 7 |
| `Ctx.add_ctrs` | `Ctx.add_ctrs_with_params` or `TypeDecl.bind_constructors` |
| `Ctx.added_bindings` | same; their faster version is #3265 |
| `ModuleHelpers.collect_pat_type_refs` | `ModuleHelpers.pat_refs`, which also takes the statics map |
| `ModuleHelpers.expected_pat_type` | same name; they only add a `Splice` case |
| `UserLivelit.module_type_members` | no single function; `TypeDecl.resolve` and `bind` for each item |
| `LivelitCtx`: `user_def`, `tparam`, `vparam`, `runtime`, `shape` | missing; theirs to bring |
| `module_livelits`, `requalify` (for `Lib.^f`) | missing; `Ctx`'s `stands_for` could cover item 6 |
| the livelit marks, `Bind`, `Quote`, `Unquote`, `Splice` | missing; theirs to bring |

## 3. Paths, `include`, `open`
- **`Html.T`, `Attr.T`:** work, also through a second name. Our builtins can hold modules if each is closed after those it mentions.
- **`Lib.^f`:** `^f` is not a token here. As plain members, `Lib.f`, `Lib.f@<T>(args)` and nested libraries work.
- **`include`, `open`:** we have neither, and no slide uses them.
- **Definitions with parameters** (`fun p -> {…}`, `typfun A -> {…}`): work.

## Limits
- **Types only:** `do` became a `let`, `quote` a function, and commands just their answer. Splices and Macro uses were not tested, and the full recursive command type only in one small program.
- **Values:** I compared six Functional slides on both builds, and they agree.
- **Not tried:** porting `UserLivelit.re`, the browser, or the hole item on whole slides (the slow parser timed out).
