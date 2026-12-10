---
title: Actors and violations
---

# Actors and violations

This page defines the built-in concepts `ACTOR` and `VIOLATION`,
and the rules by which an application decides with whom a violation of a process rule lies and who sees it.
The guide [Who gets which work](../guides/actors-and-work-baskets.md) introduces them with an example.

Actors and violations exist since Ampersand v6.7.0.
An application that uses them runs on prototype framework v3.3.0 or later, behind its [door](../../prototype/reference-material/the-door.md),
which tells the application who the user of a session is.

A script has what this page describes when it uses it:
when it names the concept `ACTOR` or `VIOLATION`, writes `TO` after `MAINTAINS`, or writes `RECORDS`.
Any other script is compiled as before, and its signals show in every session with a role that maintains the rule.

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
  A visitor is a user when the token holds at least one role of the script.
- A work basket is an actor that no token yields, so nobody logs in as it.
  Every process rule has a basket, the atom of `ACTOR` with the name of that rule.
  A script declares further baskets as atoms of `ACTOR`, for instance in a `POPULATION` statement.

The built-in relations of actors are:

| relation                          | properties | meaning                                                                 |
| --------------------------------- | ---------- | ----------------------------------------------------------------------- |
| `sessionActor[SESSION*ACTOR]`     | `UNI`      | the user of a session; a session without a token has none and is anonymous |
| `draws[ACTOR*ACTOR]`              |            | `(a, b)` means that `a` sees what lies with `b`, as a member of basket `b` or as the deputy of `b` |
| `isUser[ACTOR*ACTOR]`             | `PROP`     | an actor that a token yields is a user; any other actor is a work basket |
| `actorRoles[ACTOR*PrototypeContext.Role]` |    | the roles that the token of the last login of a user held                |

An anonymous session has no actor, so nothing links it to a later session.
An application without the door has no actors but the baskets: every session is anonymous.

#### Recording who did something

```text
RELATION <name>[<concept>*ACTOR] <properties>? RECORDS <term>
```

The term has `<concept>` as its source; its target may be any concept.
When an atom `x` enters the domain of the term in a transaction,
the application adds the pair of `x` and the actor of that transaction to the relation.
When `x` leaves the domain of the term, its pair leaves the relation.
The application does this within the transaction, before it checks the invariants.
A transaction without an actor, such as one in an anonymous session or the initial population, records nothing.
An import in the session of a user has that user as its actor.
Such a relation is univalent by construction, and nothing but the application writes it:
the compiler refuses an `ENFORCE` on it and a population for it, and a field on it in an interface only reads.

```text
RELATION requestedBy[Request*ACTOR] [UNI] RECORDS I[Request]
RELATION approvedBy[Request*ACTOR] [UNI] RECORDS isApproved
```

Here `requestedBy` records who created each request, and `approvedBy` who put it into `isApproved`.

#### Claims

A token holds claims, such as a name or the groups a user belongs to.
An application reads them when a session gets its actor, through the API with the reserved name `ActorClaims`, if the script has one.
Its root term is `I[ACTOR]`, and each label is the name of a claim:

```text
API ActorClaims ON Purchases : I[ACTOR] BOX
  [ "preferred_username" : actorName
  , "region"             : memberOf
  ]
```

The application writes the value of each claim into the relation of its field, as an import through an API does,
and a field of a claim that the token does not hold is empty.
Which claims a token holds differs per identity provider.
A script without this API keeps no personal data of its users.
The roles in the token are not read through `ActorClaims`;
the application takes them from the token to decide which roles the session may take.

## Roles of a session

A session may take a role if the front-end offers it (in the `FOR` part of `FRONTEND`) and the token of the user holds it.
A role that a script names only in `ROLE … MAINTAINS` is offered as well, so a user with such a role sees the work of its rules.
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
| `src[VIOLATION OF r*A]`        | `UNI,TOT`   | the source atom of the violation, where `A` is the source concept of the violations of `r` |
| `tgt[VIOLATION OF r*B]`        | `UNI,TOT`   | the target atom of the violation, where `B` is the target concept of the violations of `r` |
| `causer[VIOLATION*ACTOR]`      | `UNI`       | the actor of the session whose transaction made the violation arise |
| `liesWith[VIOLATION*ACTOR]`    | `UNI,TOT`   | the user or basket the violation lies with                      |
| `take[VIOLATION*VIOLATION]`    | `PROP`      | a user who adds a violation to it takes that violation: the application moves it to the actor of the transaction and removes the pair again |

A violation that the ExecEngine causes within a transaction has the actor of that transaction as its causer.
A violation that arises in an anonymous session or from the initial population has no causer.

The violations of a rule `l |- r` have the signature of `l`.
The violations of a rule `l = r` are the pairs of `l` that `r` lacks and the pairs of `r` that `l` lacks,
so their source is the wider of the two sources, and their target the wider of the two targets:
with `CLASSIFY Manager ISA Employee`, `leads[Manager*Team]` and `memberOf[Employee*Team]`,
the rule `sameTeams : leads = memberOf` has `src[VIOLATION OF sameTeams*Employee]`.

The violations of every rule are stored in a table of their own.
An atom is a violation of one rule, so a term that goes through `VIOLATION OF r` and `VIOLATION OF s` for two rules is a type error.

## With whom a violation lies

#### Syntax

```text
ROLE <role> (',' <role>)* MAINTAINS <rule> (TO <term>)?
SERVICE <role> (',' <role>)* MAINTAINS <rule> (TO <term>)?
```

The term after `TO` has the type `[VIOLATION OF <rule>*ACTOR]`.
The compiler reads the term with `VIOLATION OF <rule>` as its source,
so `src` at the start of it is the source of a violation of that rule,
even when other process rules have the same source concept and therefore a `src` of their own.
Inside a union, an intersection or a difference the type checker reads each operand by itself,
and a `src` there needs its signature when several rules have that source concept: `src[VIOLATION OF approved*Request]`.
A statement without `TO` may name several rules, separated by commas, as before.
A rule has one term after `TO`: several statements for one rule either state the same term, or only one of them states a term.

#### Meaning

When a violation of rule `r` arises, the application places it once, with the first of these that exists:

1. the actor that the term after `TO` gives for the violation, if it gives exactly one,
   and that actor is a basket or a user who may take a role that maintains `r`;
2. the causer, if the causer may take a role that maintains `r`;
3. the basket of `r`.

A user may take a role if the token of their last login held it, which `actorRoles` records.
After the placement, `liesWith` changes only when someone or something writes it,
in an interface or an ExecEngine rule.
An `ENFORCE` statement on `liesWith` would place a violation again at every change of its term,
so it would undo every move that a user makes; the compiler refuses it.

A violation always lies with a basket or with a user who may take a role that maintains its rule.
The application refuses a transaction that moves a violation to any other actor.
When a user comes with a token that no longer holds such a role,
the violations that lie with that user go to the baskets of their rules, at the first request of that user.
Until that request they stay where they are.

#### Who sees a violation

A session with actor `a` that works in role `R` sees a violation `v` of a rule that `R` maintains
if `v` lies with `a`, with the basket of its rule, or with an actor `b` for which `(a, b)` is in `draws`.
So every role that maintains a rule sees the basket of that rule.
An anonymous session sees what lies in the baskets of the rules that its role maintains.

## What a script may write

The application alone creates and removes atoms of `VIOLATION`, and writes `src`, `tgt` and `causer`.
A script may write `liesWith` (but not with `ENFORCE`), `take`, `draws`, and relations of its own that do not have `RECORDS` that have `ACTOR` or a `VIOLATION OF r` as source or target.
A pair in a relation of the script with a violation in it disappears with that violation.

## Restrictions

- The compiler refuses `TO` after a role that is `ExecEngine`.
- The compiler refuses a term after `TO` whose type is not `[VIOLATION OF r*ACTOR]`,
  `TO` in a statement that names several rules, and two different terms after `TO` for one rule.
- The compiler refuses `RECORDS` on a relation whose target is not `ACTOR`, and a term after `RECORDS` whose source is not the source of the relation.
- The compiler refuses an `ENFORCE` and a population on a relation with `RECORDS`, and an `ENFORCE` on `liesWith`.
- A process rule that refers to violations refers only to violations of other rules.
  A term such as `liesWith` without a narrower type ranges over the violations of every process rule, its own included,
  so a process rule uses it only after `I[VIOLATION OF s]` for another rule `s`.
  The compiler refuses a cycle in which a process rule depends on its own violations, directly or through other process rules,
  because each new violation would change the rule that made it.

## What it costs

The rules by which the application makes, places and removes violation atoms are evaluated in every transaction,
and their cost grows with the number of open violations of process rules.
Measured on a script of purchase requests with two approval steps, on prototype framework v3.3.0:
with 4,000 open violations a new request takes 0.27 s with actors and 0.04 s without, and an approval 0.19 s against 0.05 s.
Installing an application takes 3 to 8 ms for every violation of a process rule in its initial population,
so an initial population with tens of thousands of such violations takes minutes to install.
The compiler adds six or seven rules for every process rule; the type check of a script of 200 process rules takes 79 s with actors and 4 s without.
