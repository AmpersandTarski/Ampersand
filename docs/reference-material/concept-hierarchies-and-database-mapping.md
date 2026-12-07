<!-- For contributors. We expect a contributor to have a basic understanding of sets.  -->
# Concept Hierarchies and Database Mapping

## Overview

This document explains how Ampersand transforms `CLASSIFY` statements into relational database schemas. The process applies graph theory and lattice mathematics to create efficient database structures.

## Interpretation of concepts as sets of atoms
A `CLASSIFY` statement represents a subset relationship:

```ampersand
CLASSIFY Car ISA Vehicle
```
In mathematical notation, we informally say `Car ⊆ Vehicle`, but we actually mean that the set of atoms associated with `Car` is a subset of the set of atoms associated with `Vehicle`.

For an Ampersand user, this classify statement means that every atom that is a Car is also a Vehicle.

### Building the Concept Graph

Multiple `CLASSIFY` statements create a directed graph where nodes represent concepts and edges represent subset relationships.

**Example:**
```ampersand
CLASSIFY Car ISA Vehicle
CLASSIFY Van ISA Vehicle  
CLASSIFY Minivan ISA Van
CLASSIFY Cabrio ISA Car
```

This creates the graph:
```
Vehicle
├── Car
│   └── Cabrio
└── Van
    └── Minivan
```
Every classify statement `CLASSIFY <A> ISA <B>` yields an edge between concepts `A` and `B` in the concept graph. From this concept graph, Ampersand deduces:
1. For every `<A>`,  `CLASSIFY <A> ISA <A>` is valid, meaning that any concept is a subset of itself.
2. For every `<A>`,`<B>`,`<Z>`, if `CLASSIFY <A> ISA <B>` and `CLASSIFY <B> ISA <Z>` are valid, then so is `CLASSIFY <A> ISA <Z>`

This has implications. Suppose `CLASSIFY <A> ISA <B>` and `CLASSIFY <B> ISA <A>`. Ampersand will treat `<A>` and `<B>` as synonyms. For an Ampersand user, this means `<A>` and `<B>` can be used interchangeably.

### Strongly Connected Components
The Ampersand compiler computes strongly connected components (SCC) to identify cycles in the graph.
It condenses every SCC into one single concept, which is then known by multiple names (aliases).
For this purpose, Ampersand uses the library Algebra.Graph.AdjacencyMap.Algorithm’ (algebraic-graphs-0.7).
This removes all cycles and creates a directed acyclic graph (DAG).

**Before condensation:**
```
A → B → A    (cycle)
C → B
```

**After condensation:**
```
AB    (A and B are synonyms)
↑
C
```

## Connected components with one root

### Finding concept hierarchies

Once the concept graph is a DAG, Ampersand identifies concept hierarchies in the graph by partitioning the graph into weakly connected components (WCC) in the DAG.
The purpose of that is to create database tables, one for each component.
To make that possible, Ampersand must ensure that every component has a single root.
The compiler does this by enforcing:

D → A and D → B imply there is a concept C such that A → C and B → C

Violation of this rule yields a type error.
This ensures each WCC has one root, which the Ampersand programmer perceives as a concept hierarchy.

### Properties of a concept hierarchy

Each connected component has these mathematical properties:

1. **Partial order**: The subset relation `⊆` creates a partial order on concepts
2. **Unique maximal element**: Each component has exactly one most general concept (the root)
3. **Common generalisations exist**: Any two concepts in the component have a generalisation in common, because the root generalises both

**Example component:**
```
Vehicle         (root - most general)
├── Car
│   └── Cabrio
│       └── ORF
├── Van    
│   └── Minivan
│   └── ORF
└── Motorcycle
```

In this component:
- `join(Car, Van) = Vehicle`
- `join(Minivan, Motorcycle) = Vehicle`  
- `Vehicle` is the unique root
- `ORF` (stands for Open Roof Vehicle) is both a `Van` and a `Cabrio`, but that's all right because in the end it is a vehicle, so we still have a valid concept hierarchy.

### The join of two concepts, and when it is ambiguous

The join of two concepts is the smallest concept that generalises both.
The type checker uses it wherever two concepts come together in a term:
it is the source of `p \/ q` when the sources of `p` and `q` differ,
and it decides whether two concepts without a declared common specialisation can share an atom
(see [MULTITABLE](#storing-specialisations-in-tables-of-their-own-multitable)).

One root guarantees that two concepts have a generalisation in common.
It does not guarantee a smallest one.
A concept may have several generalisations, so two concepts can have two smallest common generalisations, neither below the other:

```ampersand
CLASSIFY Document, Claim ISA Artefact
CLASSIFY Document, Claim ISA Publicatie
CLASSIFY Artefact, Publicatie ISA Ding
```

This hierarchy has one root, `Ding`, and it is a valid concept hierarchy.
`Document` and `Claim` have no join in it: `Artefact` and `Publicatie` both generalise them, and neither is a specialisation of the other.
A term that needs their join is ambiguous, and the compiler says so.
With `RELATION r[Tekst*Document]` and `RELATION s[Claim*Naam]`, the term `r;s` gets this message:

```text
Ambiguity in the composition r;s.
  The target of r is Document and the source of s is Claim.
  An atom can be a Document and a Claim within a concept that generalises both.
  There are two such concepts, and neither is a specialisation of the other: Artefact and Publicatie.
  Choose one by naming it in the term:
      r;I[Artefact];s    or    r;I[Publicatie];s
  To settle it for every term, relate the two, for instance: CLASSIFY Artefact ISA Publicatie
```

The message names the two ways to remove the ambiguity.
Naming a candidate in the term settles it for that term; for a union that is `I[Publicatie];p \/ I[Publicatie];q`.
A `CLASSIFY` statement that puts one candidate below the other settles it for every term.
The ambiguity does not depend on `REPRESENT ... TYPE MULTITABLE`, and it does not depend on the names of the concepts.
A term whose two concepts have a declared common specialisation, such as `CLASSIFY DocClaim IS Document /\ Claim`, comes together in that specialisation and needs no join.

## Database Table Mapping

### One Table Per Component

Each WCC maps to exactly one database table.
The atoms of all concepts in a WCC will be maintained in this table.
Since the WCCs for a partition of all concepts, every concept has its own, unique table.

NOTE: If Ampersand were to allow the atoms of one concept to be stored in multiple tables,
we could lift the restriction of a unique root.
This seems an attractive enhancement of Ampersand because it gives us multiple inheritance.
We will save this enhancement for the future.

The root of a hierarchy also decides what the object model draws: that picture keeps one box per root and leaves the specialisations out, so a hierarchy appears in it as the single concept the whole component stands for. See [data-model pictures](./data-model-pictures.md) for the three pictures Ampersand draws of a model and what each one shows.

### Table Structure

The database table contains:
- A primary key column for atoms of the root concept identifiers
- A concept column indicating the most specific concept for each atom
- Relation columns for relations between concepts in this component

**Example table for the Vehicle component:**

| AtomID | Car  | Van  | Minivan | Cabrio | ORF  | Motorcycle | Brand      | Doors | Payload |
|--------|------|------|---------|--------|------|------------|------------|-------|---------|
| v001   | v001 | NULL | NULL    | v001   | NULL | NULL       | Toyota     | 4     | NULL    |
| v002   | NULL | v002 | v002    | NULL   | NULL | NULL       | Ford       | 5     | 1200    |
| v003   | v003 | NULL | NULL    | v003   | NULL | NULL       | BMW        | 2     | NULL    |
| v004   | NULL | NULL | NULL    | NULL   | NULL | v004       | Honda      | NULL  | NULL    |


### Query Examples

## Storing specialisations in tables of their own (MULTITABLE)

A wide table reaches the row-size limit of MySQL and MariaDB, 65535 bytes, when a hierarchy has many specialisations with univalent relations of their own: every identity column and every relation column costs up to 1022 bytes.
The compiler now estimates the row size of every table it generates and reports a table that would not fit, with the remedy below.

The remedy is to mark the concept whose direct specialisations should be stored apart:

```ampersand
CLASSIFY Document, Claim ISA Artefact
REPRESENT Artefact TYPE MULTITABLE
RELATION naam[Artefact*Text] [UNI]
```

This gives three tables.
The table `Artefact` holds the key column and the relations declared on `Artefact`, such as `naam`, and it holds a row for every artefact, also for the atoms that are neither a `Document` nor a `Claim`.
The table `Document` holds the key column and the relations declared on `Document`, and likewise for `Claim`.
A document is one row in `Artefact` and one row in `Document`; the two rows carry the same atom, and a query joins them on that value.
A specialisation that is not marked itself stays in one table together with its own specialisations, so a hierarchy below `Document` is still one wide table.

The storage graph is the concept graph without the edges that lead into a marked concept.
Every weakly connected component of that graph with one root becomes one wide table.
A component with several roots arises when a declared meet, `CLASSIFY DocClaim IS Document /\ Claim`, sits below two separately stored siblings; it is cut loose at that meet, so the meet gets a table of its own.

The mark also decides what the type checker accepts.
Two concepts with a join that is not marked have a meet, even without a declared common specialisation: an atom that is both fits in one record of the shared table, so a term such as `I[Document] /\ I[Claim]` or `r;s` through `Document` and `Claim` is accepted.
That meet gets no vertex in the concept graph; the compiler keeps it to itself, as the intersection of the two concepts, and reads it from the shared table where both columns are filled.
Two concepts whose join is marked have no meet: the mark says they are disjoint, and the same terms are type errors.

When the root should not have atoms of its own, declare it as the union of its members:

```ampersand
CLASSIFY Artefact IS Document \/ Claim
REPRESENT Artefact TYPE MULTITABLE
RELATION naam[Artefact*Text] [UNI]
```

This gives two tables, `Document` and `Claim`, each with its own column `naam`.
A read of `naam`, or of `I[Artefact]`, is the union over the two tables, and a pair of `naam` is written in the table that holds its atom.
`Artefact` has no table and no atoms of its own, so no interface can create one; the generated rule `I[Artefact] |- I[Document] \/ I[Claim]` reports an artefact that is neither.
Because `naam` is stored in two tables, its univalence is not enforced by a key column: an atom that enters both tables could hold two names, and the runtime evaluates the univalence rule as a query for such a relation.

The runtime learns the layout from `concepts.json` and `relations.json`: `conceptTables` lists every table that holds a row for an atom of a concept, `allAtomsQuery` lists the atoms of a union concept, and `mysqlTables` lists every table that stores a part of a relation.

*Proof track: [PRF-13 — an atom of a concept has a row in the table of every component that contains that concept or a generalisation of it](../proofs/README.md#prf-13).*

## Which hierarchies get tables

The compiler leaves out a table that would only list atoms that nothing reads.
To decide that, it looks at a hierarchy as a whole: all concepts that are connected by `CLASSIFY` statements, with a concept that has no such statement as a hierarchy of one.
A hierarchy is stored when at least one of the following holds.

- It stores a relation: a univalent or injective relation is a column in the table of one of its concepts.
- A term asks for the atoms of one of its concepts.
  That is the case for `I[A]`, for `V` with `A` as its source or target, for a complement over `A`, and for an atom of `A` that a term names.
- It holds objects: one of its concepts has the type `OBJECT`, because of a `REPRESENT` statement, an interface, a view or an identity,
  or one of its concepts is marked `REPRESENT ... TYPE MULTITABLE`.
  That an object exists is a fact by itself, so it is stored even when no term asks for it.

A hierarchy that meets none of these gets no table at all.
In practice that is a concept of values, such as `Text` in `RELATION naam[Artefact*Text]`:
the texts in use are found in the column of `naam`, and no table lists them a second time.
For such a concept `concepts.json` says `"conceptTable": null`.

A hierarchy is stored completely or not at all.
When it is stored in several tables, every concept of it has a column in one of them, whether or not a term names that concept.
The table of a specialisation that is stored apart is the only place that records which atoms belong to it.

The option `--all-concept-tables` stores every hierarchy.
A context that is part of a system of contexts is compiled that way, because another context may read its concepts.

### Concepts whose atoms cannot be listed

Every integer exists, whether or not a model uses it, and the same holds for every number and every moment in time.
So a concept of type `INTEGER`, `FLOAT`, `DATE` or `DATETIME` never has a table, with or without `--all-concept-tables`.
A relation with such a concept as its source or target is stored in the table of the concept at its other side, or in a table of its own.

For the same reason a term cannot ask for all atoms of such a concept, and the compiler reports an error when one does.
With `REPRESENT Age TYPE INTEGER` and `RELATION age[Person*Age] [UNI]`:

| Term | Accepted | Why |
| --- | --- | --- |
| `parentOf |- age;>;age~` | yes | a comparison between two relations compares the ages in use |
| `age;41[Age]` | yes | the age 41 exists without being stored |
| `I[Age] |- age~;age` | no | `I[Age]` is the set of all integers |
| `age;-olderThan;age~` | no | the complement of `olderThan[Age*Age]` holds all pairs of integers that are not in it |
| `I[Person] |- age;V` | no | `V` with `Age` as its source holds every integer; write `age;age~` |

`SRC I` and `TGT I` in a violation message are not such terms.
They name the violating atom itself, and the prototype puts it in the message without a query.

A text type, such as `ALPHANUMERIC`, is not treated this way.
It is the type of every concept without a `REPRESENT` statement, so a concept of that type may hold things that somebody entered, and its atoms in use can be listed.

## Algorithm Summary

Ampersand's concept-to-table mapping follows these steps:

1. **Parse CLASSIFY statements** into a directed graph of subset relationships
2. **Find SCCs** to identify concept synonyms
3. **Condense SCCs** to create a DAG
4. **Find WCCs** in the DAG
5. **Verify that every WCC has one root** by checking the constraint of a unique root concept per WCC.
6. **Generate one database table** per WCC
