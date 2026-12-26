# The absorption laws and the identity laws of the normaliser

Supports three groups of rewrite laws in `src/Ampersand/FSpec/ToFSpec/NormalForms.hs`.
The five absorption laws of the law set `tceDerivRules` are the artefact of claim PRF-22,
the identity laws of the function `nM` are the artefact of claim PRF-28,
and the laws that give the violation term of a rule with a union on the left are the artefact of claim PRF-33,
all in `docs/proofs/README.md`.

`RewriteLaws.lean` states the laws over relations as sets of pairs.
The complement is typed as Ampersand types it: `-s` is `V − s`,
where `V` is the universe of the signature.
The premise `r ⊆ V` is the typing premise that every well-typed term satisfies.

It proves:

- **`absorb1`:** `(r ∪ s) ∩ s = s`.
- **`absorb2`:** `(r ∪ ¬s) ∩ s = r ∩ s`.
  This is the corrected second law.
  The law used to read `(r ∪ ¬s) ∩ s = s − r`.
- **`absorb2_old_refuted`:** that former law is false.
  The witness is `r = s = V = {(a,b)}`:
  the left-hand side contains `(a,b)` and the right-hand side is empty.
- **`absorb3`:** `(r ∩ s) ∪ s = s`.
- **`absorb4`:** `(r ∩ ¬s) ∪ s = r ∪ s`, for `r ⊆ V`.
- **`absorb5`:** `(r ∩ s) ∪ ¬s = r ∪ ¬s`, for `r ⊆ V`.

Laws 1, 2 and 3 hold without the typing premise; laws 4 and 5 need it,
because they join a complement to a term by union.

For the identity laws a concept is a set of atoms,
and the complement of a term of signature `[S*T]` is `S × T` minus the term.
The theory proves:

- **`idLeft`:** `I[C];r = r` for `r` of signature `[C*T]`.
- **`idRight`:** `r;I[C] = r` for `r` of signature `[S*C]`.
- **`idLeft_unguarded_refuted`:** `I[B];r = r` is false without that premise.
  The witness is the case of issue #1775: an atom of `r` outside `B`.
- **`idLeft_general_changes_complement`:** for a generalisation `A` of the source of `x`,
  `I[A];x` and `x` have the same pairs, and their complements differ.
- **`meet_changes_complement`:** `-(I[A];I[B])` and `-I[B]` differ for a specialisation `B` of `A`,
  so the law `I[A];I[B] = I[meet(A,B)]` is false under a complement.

For the violation term of a rule `x |- y` whose `x` is a union (issue #1814) the theory proves:

- **`cpl_cpl`:** `-(V − x) = x`, for `x ⊆ V`.
- **`cpl_union`:** `-(r ∪ s) = -r ∩ -s` (De Morgan).
- **`inter_cpl`:** `x ∩ -y = x − y`, for `x ⊆ V`: the anchored complement.
- **`unionLeft_violation`:** `-(-x ∪ y) = x − y`, the form the normaliser gives now.
- **`allNegative_old_term`:** `V − (y ∪ (V − x)) = x − y`.
  The normaliser gave that term up to v6.7.3, so the change keeps the meaning of the violation term
  and changes only its shape, which decides whether the SQL enumerates `V`.

## Build

```
cd proofs/rewriteLaws
lake build
lake env lean Axioms.lean
```

Lean 4.34.1, core library only, no `sorry`.
`Axioms.lean` prints the axioms each theorem depends on;
`lake-build.txt` records the last observed build.
The theorems use `propext` and `Quot.sound` (through `funext`),
and laws 4 and 5, `cpl_cpl` and the two theorems that use it, use `Classical.choice` through the excluded middle.
The refutations `idLeft_unguarded_refuted` and `meet_changes_complement` use no axiom.

## Boundary

The claim is about the laws as mathematical identities.
Not proved: that the parser `parseRule` and the rewriter `dSteps` apply a law as the identity states it, and the termination of the confluence analysis `dfProofs` that uses the set, which the code marks as unsolved.
The set serves the confluence analysis of `ampersand proofs`;
the normalisation of rules into SQL (`conjNF`) does not use it.
