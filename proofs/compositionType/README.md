# The type of a composition: the process rule of FormalAmpersand and the compiler agree

Supports the rule `FormalAmpersand.CompositionOfRelationsMatches` in `AmpersandData/FormalAmpersand/Terms.adl`.
That rule lets the Atlas of RAP report a type error in a composition `r;s` of two relations
while the architect goes on editing, without a round trip to the compiler.
It is only useful if it reports exactly the compositions that the compiler rejects.

The compiler accepts `r;s` when the target of `r` and the source of `s` have a meet
(`checkIntra` in `src/Ampersand/ADL1/P2A_Converters.hs`, `meet` and `meetPlain` in `src/Ampersand/Core/AbstractSyntaxTree.hs`).
Two plain concepts have a meet when they are equal or comparable,
when they have a common specialisation (`meetX`, with `foldr maximum`),
or, failing that, when their least common generalisation (`joinX`, with `foldr minimum`) is not marked `MULTITABLE` (issue #1716).

`CompositionType.lean` models a context as a list of concepts, `isa*` as a partial order `le`,
and the marking `MULTITABLE` as a predicate `mt`.
It transcribes `meetX`, `joinX` and `meetPlain` with their folds, and states the rule in terms of the relations it reads.
It proves:

- **`meetX_isSome_iff`:** `meetX` finds a concept exactly when there is a common lower bound.
- **`foldr_mini_least`:** `foldr minimum` over a list with a least element yields that element.
- **`rule_iff_meet`:** the rule holds for a pair (t, s) exactly when the compiler finds a meet.
  This is the claim.

The claim has one hypothesis: a pair with a common upper bound has a least one.
When two concepts have several minimal common generalisations, `foldr minimum` picks one by the order of the list,
and no rule over the population can follow that choice.
In that case the rule accepts the composition as soon as one minimal generalisation is not `MULTITABLE`.

The model leaves out the typology check of `meetPlain`.
Concepts in different typologies are not comparable and have no common bound,
so `meetX` and `joinX` give no result for them and the verdict is the same.
An alias set of the compiler is one concept in the model, so `le` is antisymmetric.

Not proved here: that the meatgrinder fills `bind`, `source`, `target`, `isa` and `ttype` as the model reads them,
and that the ExecEngine of the prototype keeps `isaStar` equal to the closure of `isa`.
The first is tested by grinding the scripts of the compiler that should succeed and checking that the rule is silent on all of them;
the second is the rule `FormalAmpersand.ComputeTransitiveClosureISA` in `Concepts.adl`.

The two `example`s at the end take two siblings B and C under A:
their composition is accepted when A is not `MULTITABLE`, and rejected when it is,
as in `testing/multitable/typechecker/shouldPass/cps_siblings-unmarked.adl` and `shouldFail/cps_siblings-marked.adl`.

Build, with Lean 4.34.1 and the core library only:

```sh
cd proofs/compositionType
lake build
```
