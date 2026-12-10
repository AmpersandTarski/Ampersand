---
title: Actors and violations
---

# Actors and violations

This page defines the built-in concepts `ACTOR` and `VIOLATION`,
and the rules by which an application decides with whom a violation of a process rule lies and who sees it.
The guide [Who gets which work](../guides/actors-and-work-baskets.md) introduces them with an example.

:::note Status
This page describes a design that Ampersand does not implement yet.
:::

## Actors

#### Purpose

An application has to know which sessions belong to the same person,
so that work that was theirs in one session is still theirs in the next.
The concept `ACTOR` stands for such a person.

#### Meaning

`ACTOR` is a concept that every context has, like `SESSION`.
An atom of `ACTOR` is either a user or a work basket.

- A user is an actor whose atom the application derives from the token that an identity provider issues when the user logs in.
  The atom identifies the user without naming them: the same user gets the same atom in every session.
- A work basket is an actor that no token yields, so nobody logs in as it.
  Every role that maintains a rule has a basket, the atom of `ACTOR` with the name of that role.
  A script declares further baskets as atoms of `ACTOR`, for instance in a `POPULATION` statement.

The built-in relations of actors are:

| relation                          | properties | meaning                                                                 |
| --------------------------------- | ---------- | ----------------------------------------------------------------------- |
| `sessionActor[SESSION*ACTOR]`     | `UNI`      | the user of a session; a session without a token has none and is anonymous |
| `draws[ACTOR*ACTOR]`              |            | `(a, b)` means that `a` sees what lies with `b`, as a member of basket `b` or as the deputy of `b` |

An anonymous session has no actor, so nothing links it to a later session.

#### Recording who did something

```text
RELATION <name>[<concept>*ACTOR] <properties>? RECORDS <term>
```

The term has `<concept>` as its source; its target may be any concept.
When an atom `x` enters the domain of the term in a transaction,
the application adds the pair of `x` and the actor of that transaction to the relation.
When `x` leaves the domain of the term, its pair leaves the relation.
The application does this within the transaction, before it checks the invariants.
A transaction without an actor, such as one in an anonymous session, an import or the initial population, records nothing.
Such a relation is univalent by construction, and nothing but the application writes it:
the compiler refuses an `ENFORCE` on it, a field that can change it, and a population for it.

```text no-check
RELATION requestedBy[Request*ACTOR] [UNI] RECORDS I[Request]
RELATION approvedBy[Request*ACTOR] [UNI] RECORDS isApproved
```

Here `requestedBy` records who created each request, and `approvedBy` who put it into `isApproved`.

#### Claims

A token holds claims, such as a name or the groups a user belongs to.
An application reads them at every login through the API with the reserved name `ActorClaims`, if the script has one.
Its root term is `I[ACTOR]`, and each label is the name of a claim:

```text no-check
API ActorClaims ON Purchases : I[ACTOR] BOX
  [ "name"   : actorName
  , "region" : memberOf
  ]
```

The application writes the value of each claim into the relation of its field, as an import through an API does.
The roles in the token are not read through `ActorClaims`;
the application takes them from the token to decide which roles the session may take.

## Roles of a session

A session may take a role if the front-end offers it (in the `FOR` part of `FRONTEND`) and the token of the user holds it.
A role that a script names only in `ROLE … MAINTAINS` is offered as well.
If no role remains, the user cannot log in at that front-end.
A session works in exactly one role at a time; if several roles remain, the user chooses one with the role chooser.
A role stands for itself and for every role that is `ISA` that role, as in [role hierarchies](./syntax-of-ampersand.md#role-hierarchies).

## Violations

#### Purpose

A violation of a process rule is a piece of work.
To pass work on, the application and the script must be able to refer to it,
so each violation is an atom.

#### Meaning

For every process rule `r`, the concept `VIOLATION OF r` contains one atom for every violation of `r`.
Each `VIOLATION OF r` is a specialisation of the concept `VIOLATION`.
An invariant has no violation atoms, because its violations never outlast a transaction,
and neither has a rule that only the role `ExecEngine` maintains.

An atom of `VIOLATION OF r` exists for as long as its violation does.
It arises in the transaction in which the pair enters the violations of `r`,
and it disappears in the transaction in which the pair leaves them.
A pair that leaves and enters again is a new violation, with a new atom.

The built-in relations of violations are:

| relation                       | properties  | meaning                                                         |
| ------------------------------ | ----------- | --------------------------------------------------------------- |
| `src[VIOLATION OF r*A]`        | `UNI,TOT`   | the source atom of the violation, where `A` is the source concept of `r` |
| `tgt[VIOLATION OF r*B]`        | `UNI,TOT`   | the target atom of the violation, where `B` is the target concept of `r` |
| `causer[VIOLATION*ACTOR]`      | `UNI`       | the actor of the session whose transaction made the violation arise |
| `liesWith[VIOLATION*ACTOR]`    | `UNI,TOT`   | the user or basket the violation lies with                      |
| `take[VIOLATION*VIOLATION]`    | `PROP`      | a user who adds a violation to it takes that violation: the application moves it to the actor of the transaction and removes the pair again |

A violation that the ExecEngine causes within a transaction has the actor of that transaction as its causer.
A violation that arises in an anonymous session, from the initial population, or from an import has no causer.

## With whom a violation lies

#### Syntax

```text
ROLE <role> (',' <role>)* MAINTAINS <rule> (TO <term>)?
```

The term after `TO` has the type `[VIOLATION OF <rule>*ACTOR]`.
The compiler reads the term with `VIOLATION OF <rule>` as its source,
so `src` in it is the source of a violation of that rule,
even when other process rules have the same source concept and therefore a `src` of their own.
A statement without `TO` may name several rules, separated by commas, as before.

#### Meaning

When a violation of rule `r` arises, the application places it once, with the first of these that exists:

1. the actor that the term after `TO` gives for the violation, if it gives exactly one,
   and that actor is a basket or a user who may take a role that maintains `r`;
2. the causer, if the causer may take a role that maintains `r`;
3. the basket of the role that maintains `r`.

When more than one role maintains `r`, step 3 has more than one basket to choose from.
This design does not yet say which one it takes.

A user may take a role if the token of their last login held it.
After the placement, `liesWith` changes only when someone or something writes it,
in an interface or an ExecEngine rule.
An `ENFORCE` statement on `liesWith` would place a violation again at every change of its term,
so it would undo every move that a user makes; the compiler refuses it.

A violation always lies with a basket or with a user who may take a role that maintains its rule.
The application refuses a transaction that moves a violation to any other actor.
When a user logs in with a token that no longer holds such a role,
the violations that lie with that user go to the basket of the role.

#### Who sees a violation

A session with actor `a` that works in role `R` sees a violation `v` of a rule that `R` maintains
if `v` lies with `a`, with the basket of `R`, or with an actor `b` for which `(a, b)` is in `draws`.
An anonymous session sees what lies in the basket of its role.

## What a script may write

The application alone creates and removes atoms of `VIOLATION`, and writes `src`, `tgt` and `causer`.
A script may write `liesWith` (but not with `ENFORCE`), `take`, `draws`, and relations of its own that do not have `RECORDS` that have `ACTOR` or a `VIOLATION OF r` as source or target.
A pair in a relation of the script with a violation in it disappears with that violation.

## Restrictions

- The compiler refuses `TO` after a role that is `ExecEngine`.
- The compiler refuses a term after `TO` whose type is not `[VIOLATION OF r*ACTOR]`.
- A process rule that refers to violations refers only to violations of other rules.
  A term such as `liesWith` without a narrower type ranges over the violations of every process rule, its own included,
  so a process rule uses it only after `I[VIOLATION OF s]` for another rule `s`.
  The compiler refuses a cycle in which a process rule depends on its own violations, directly or through other process rules,
  because each new violation would change the rule that made it.
