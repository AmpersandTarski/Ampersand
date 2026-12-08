# The type system

This page defines what the type checker of the compiler computes for a term:
which signatures a term can have, when two concepts come together, and which errors it reports.
The type checker is `term2Expr` in `src/Ampersand/ADL1/P2A_Converters.hs`.
It is the fixed point for the three other places where the type system of Ampersand is written down: the rules of FormalAmpersand, the Lean proofs, and the article *Type Checking by Domain Analysis in Ampersand* (RAMiCS 2015) ([issue #1794](https://github.com/AmpersandTarski/Ampersand/issues/1794)).
Every kind of type error on this page has a test in `stack test`;
the section [Kinds of type error](#kinds-of-type-error) names the tests.

## Concepts that come together

A term brings concepts together, such as the target of `r` and the source of `s` in `r;s`.
Whether two concepts come together depends on their typology:
the concepts that `CLASSIFY` statements connect, directly or through other concepts.
Every typology has one root, the one concept that generalises all others;
the compiler refuses a script in
which a typology has two (see [Concept hierarchies](concept-hierarchies-and-database-mapping.md)).
Two concepts in different typologies never come together.

The **join** of two concepts is their smallest common generalisation.
Two concepts of one typology always have a common generalisation, the root,
but they can have several smallest ones, none below another.
In that case they have no join, and a term that needs their join is ambiguous (see [The join of two concepts, and when it is ambiguous](concept-hierarchies-and-database-mapping.md#the-join-of-two-concepts-and-when-it-is-ambiguous)).

The **meet** of two concepts says whether one atom can belong to both.
They have a meet in three cases:

- one is a specialisation of the other, and then the meet is the specialisation;
- the typology has a common specialisation of the two,
  such as `DocClaim` after `CLASSIFY DocClaim IS Document /\ Claim`,
  and then that concept is the meet;
- they have a join that is not marked `REPRESENT ... TYPE MULTITABLE`,
  and then the meet is their intersection,
  a concept that the compiler makes for the term and that is no vertex of the typology.

The third case follows from the storage: concepts with a join share the table of that join,
so an atom that belongs to both fits in one row of it.
A concept marked `MULTITABLE` gives each direct specialisation a table of its own,
so its direct specialisations are disjoint, and two of them have no meet.
When two concepts have no meet, a term that needs one is a type error: no atom can belong to both.

When a term can be typed with a named meet and also with an intersection,
the compiler takes the named meet (issue #1716).

## The candidates of a term

The type checker gives every term a set of candidate signatures, from the leaves upward.

- A relation name has a candidate for each declaration with that name;
  `r[A*B]` has the one declaration with that signature.
- `I[C]` has the signature `[C]`, `V[A*B]` has `[A*B]`, and an atom with a concept,
  such as `'x'[C]`, has `[C]`.
- `I`, `V`, an atom without a concept,
  and a binary operator without a concept have a placeholder `TOP` in their signature,
  which the surroundings of the term replace by a concept.

An operator combines every candidate of its left operand with every candidate of its right operand,
and keeps the combinations whose concepts come together:

| Operator | Concepts that must come together | Signature of the result |
| --- | --- | --- |
| composition `r;s`, relative addition `r!s`, diamond `r<>s` | meet of the target of `r` and the source of `s` | source of `r`, target of `s` |
| left residual `r/s` | meet of the targets of `r` and `s` | source of `r`, source of `s` |
| right residual `r\s` | meet of the sources of `r` and `s` | target of `r`, target of `s` |
| intersection `r/\s` | meet of the sources and meet of the targets | the two meets |
| union `r\/s`, difference `r-s`, inclusion `r\|-s`, equation `r=s` | join of the sources and join of the targets | the two joins |
| Kleene star `r*`, Kleene plus `r+`, transitive reduction `r%` | the source of `r` equals its target | the signature of `r` |
| converse `r~` | none | source and target swapped |
| complement `-r`, brackets `(r)` | none | the signature of `r` |
| product `r#s` | none | source of `r`, target of `s` |

For the operators that use a join,
a side with the placeholder `TOP` takes the concept of the other side.
The Kleene operators require equality,
so `r*` is a type error for `r[A*B]` even when `A` and `B` have a meet.

A rule, an identity, a view and a box give the term a concept that its source must have:
the source of a term in a box of concept `C` must be `C` or a generalisation of `C`.

After the candidates, three checks remain.
Every node of the term must keep one candidate; otherwise the name of a relation is ambiguous.
The signature of the whole term must contain no `TOP`; otherwise the term has no concrete type.
And the compiler replaces every `TOP` inside the term by the concept that its surroundings give it.

## Kinds of type error

The type checker reports fifteen kinds of error.
The test `Ampersand.Test.TypeChecker.TypeErrorKindTests` has a minimal pair for each kind
but the last: a script that is rejected with the message,
and a script that differs in one place and is accepted.
The last kind has the test `Ampersand.Test.TypeChecker.AmbiguousGeneralisationTests`.

| Kind | The message starts with | Example of the error |
| --- | --- | --- |
| undeclared relation | `Undeclared relation s` | `s` has no declaration |
| a signature that no declaration has | `Undeclared relation r[A*A]` | `r` is declared as `r[A*B]` |
| unknown concept | `Concept C does not occur in any concept definition, relation or rule` | `r[A*C]`, where `C` occurs nowhere else |
| Kleene star, Kleene plus or transitive reduction of a relation that is no endorelation | `Kleene star (*) requires an endomorphic relation` (likewise for `+` and `%`) | `r*` with `r[A*B]` |
| composition, relative addition or diamond whose operands do not meet | `Cannot match the signatures on the left and right of the composition` | `r;s` with `r[A*B]` and `s[C*D]` |
| left residual whose targets do not meet | `Cannot match the signatures on the left and right of the left residual` | `r/t` with `r[A*B]` and `t[C*D]` |
| right residual whose sources do not meet | `Cannot match the signatures on the left and right of the right residual` | `r\t` with `r[A*B]` and `t[C*D]` |
| union, difference, inclusion or equation whose sources and targets have no join, or intersection whose sources and targets have no meet | `Cannot match the source concepts nor the target concepts in the union` | `r\/s` with `r[A*B]` and `s[C*D]` |
| the same, for the sources only | `Cannot match the source concepts on the left side of the union` | `r\/s` with `r[A*B]` and `s[C*B]` |
| the same, for the targets only | `Cannot match the target concepts of the right side of the union` | `r\/s` with `r[A*B]` and `s[A*D]` |
| the same, where neither the sources nor the targets alone are the cause | `Cannot match the signatures at either side of the equation` | `result = I` with `result[A*C]` |
| ambiguous name of a relation | `Ambiguity in expression r \|- r`, or `Ambiguity in subexpression r` | `r` is declared as `r[A*B]` and as `r[C*D]` |
| term without a concrete type | `Cannot determine a concrete type for binary term I \|- V` | `I \|- V` |
| term whose source does not fit its surroundings | `The term n has source C, which is incompatible with A`, or `... which is narrower than A` | `IDENT IA : A (r, n)` with `n[C*D]` |
| ambiguous generalisation | `Ambiguity in the composition r;s` | `r;s`, where the target of `r` and the source of `s` have two smallest common generalisations |

These examples are minimal; in the second column,
`union` and `composition` stand for the name of the operator in the term.
The messages continue with the signatures involved and, for most kinds, a type analysis of the term.

The minimal pair of a composition shows what *meet* means here:

```text no-check
CONTEXT Kind
RELATION r[A*B]
RELATION s[C*D]
RULE P : r;s |- V[A*D]
ENDCONTEXT
```

The target of `r` is `B` and the source of `s` is `C`, and the two are in no typology together,
so no atom is both a `B` and a `C`.
With `RELATION s[B*D]` the script compiles.

Two messages in `term2Expr` are reached by no script.
`Cannot assign a type to ...` in the check of union, intersection, difference,
inclusion and equation needs the identity on the empty concept, which no term produces.
And the `fatal` calls in `term2Expr` report a fault of the compiler, which no script should reach.

## Open points

The plan of issue #1794 lists the differences between the four places.
One of them concerns the compiler itself (D11):
with `CLASSIFY Document, Claim ISA Artefact` and `REPRESENT Artefact TYPE MULTITABLE`,
the compiler rejects `r;s` with `r[Tekst*Document]` and `s[Claim*Naam]`,
because a document is never a claim, and accepts `r;I[Artefact];s`,
whose population is empty for the same reason.
