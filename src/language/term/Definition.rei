/* What a definition does with its parameters, and what a type is. */

/* Whether [ty] is contractive, for a recursive type or type function: looking
   for its head does not lead back to it. `rec a -> a` is not, nor is what
   `type F = F`, `type F(a) = F([a])` and `type F(a) = Id(F(a))` define. With
   `type G(a) = Fst(a, G(a)) in type F = G(F)` F is not, but G is, as its head
   is its parameter. In `rec x -> rec y -> x` it is the outer one that is not.

   This looks through type functions and projections, so it says more than the
   usual condition on what is written (Amadio and Cardelli). A definition that is
   not contractive is an error and reads `?` (Kinding), so every type that has
   been read has a head. */
let is_contractive: (Ctx.t, TermBase.Typ.t) => bool;

type use =
  /* It is not needed. */
  | Idle
  | Compatible
  /* It is needed inside a path, where a `?` is a constant. */
  | Exact;

/* What the type function [fn] needs of each of its parameters, or its entry
   `..l..m` does, for [entry] = [l, m] at the first [params] of them. [casts]:
   whether it is for a cast, which can rely on a hole of a signature only where
   both types have it. */
let uses_of_parameters:
  (~casts: bool, Ctx.t, ~params: int, ~entry: list(string), TermBase.Typ.t) =>
  list(use);
