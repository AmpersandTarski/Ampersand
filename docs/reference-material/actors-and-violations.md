---
title: Actors and violations
---

# Actors and violations

This page defines the concepts `Actor` and `Violation`, which Ampersand gives to a script that uses actors,
and the rules by which an application decides with whom a violation of a rule lies and who sees it.
The guide [Who gets which work](../guides/actors-and-work-baskets.md) introduces them with an example.

This page describes Ampersand 7.1.0.
An application that uses actors runs behind the [door](../../prototype/reference-material/the-door.md) of the prototype framework,
which tells the application who the user of a session is.
In Ampersand 6.7 the concepts were called `ACTOR` and `VIOLATION`,
a violation of a rule `r` was an atom of `VIOLATION OF r` with the relations `src` and `tgt`,
and the term that places a violation stood after `TO` in a `MAINTAINS` statement;
the script `scripts/signal-and-violation-types.py` in the repository of the compiler rewrites such a script.

## A script that uses actors {#using-actors}

A rule that a role maintains, or that has a statement `SIGNAL r TO <term>`, we call a process rule.
A script uses actors when it writes `SIGNAL r TO <term>` or `RECORDS`,
or names `Actor`, `Violation` or the violation type of a process rule.
Such a script has the concepts and relations of this page, and its application has the rules that keep them.
A script that does none of these has no actors:
every user in a role that maintains a rule sees every violation of that rule, and the application stores no violation as an atom.

## Actors

#### Purpose

An application has to know which sessions belong to the same person,
so that work that was theirs in one session is still theirs in the next.
The concept `Actor` stands for such a person.

#### Meaning

`Actor` is a concept that Ampersand defines, like `SESSION`.
A script that declares a concept `Actor` itself refers to this concept.
An atom of `Actor` is either a user or a work basket.

- A user is an actor whose atom the application derives from the token that an identity provider issues when the user logs in.
  The atom identifies the user without naming them: the same user gets the same atom in every session.
  A visitor is a user when the token holds at least one role of the script.
- A work basket is an actor that no token yields, so nobody logs in as it.
  A script declares a basket as an atom of `Actor`, for instance in a `POPULATION` statement.

The relations of actors are:

| relation                          | properties | meaning                                                                 |
| --------------------------------- | ---------- | ----------------------------------------------------------------------- |
| `sessionActor[SESSION*Actor]`     | `UNI`      | the user of a session; a session without a token has none and is anonymous |
| `draws[Actor*Actor]`              |            | `(a, b)` means that `a` sees what lies with `b`, as a member of basket `b` or as the deputy of `b` |
| `isUser[Actor*Actor]`             | `PROP`     | an actor that a token yields is a user; any other actor is a work basket |
| `actorRoles[Actor*PrototypeContext.Role]` |    | the roles that the token of the last login of a user held                |

An anonymous session has no actor, so nothing links it to a later session.
An application without the door has no actors but the baskets: every session is anonymous.

#### Recording who did something

```text
RELATION <name>[<concept>*Actor] <properties>? RECORDS <term>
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
RELATION requestedBy[Request*Actor] [UNI] RECORDS I[Request]
RELATION approvedBy[Request*Actor] [UNI] RECORDS isApproved
```

Here `requestedBy` records who created each request, and `approvedBy` who put it into `isApproved`.

#### Claims

A token holds claims, such as a name or the groups a user belongs to.
An application reads them when a session gets its actor, through the API with the reserved name `ActorClaims`, if the script has one.
Its root term is `I[Actor]`, and each label is the name of a claim:

```text
API ActorClaims ON Purchases : I[Actor] BOX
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
A role that a script names only in `ROLE … MAINTAINS` or `SIGNAL … TO ROLE` is offered as well, so a user with such a role sees the work of its rules.
If no role remains, the user cannot log in at that front-end.
A session works in exactly one role at a time; if several roles remain, the user chooses one with the role chooser.
A role stands for itself and for every role that is `ISA` that role, as in [role hierarchies](./syntax-of-ampersand.md#role-hierarchies).

## Violations

#### Purpose

A violation of a process rule is a piece of work.
To pass work on, the application and the script must be able to refer to it,
so each violation is an atom.

#### Meaning

A process rule `r` has a [violation type](./syntax-of-ampersand.md#violation-types) `VIOL_r`, whose atoms are the violations of `r`.
It is a [product type](./syntax-of-ampersand.md#product-types) with the components `SRC` and `TGT`, and a specialisation of the concept `Violation`.

An atom of `VIOL_r` exists for as long as its violation does.
It arises in the transaction in which the pair enters the violations of `r`,
and it disappears in the transaction in which the pair leaves them.
A pair that leaves and enters again is a new violation, with a new atom.

The relations of violations are:

| relation                       | properties  | meaning                                                         |
| ------------------------------ | ----------- | --------------------------------------------------------------- |
| `SRC[VIOL_r*A]`                | `UNI,TOT`   | the source atom of the violation, where `A` is the source concept of the violations of `r` |
| `TGT[VIOL_r*B]`                | `UNI,TOT`   | the target atom of the violation, where `B` is the target concept of the violations of `r` |
| `causer[Violation*Actor]`      | `UNI`       | the actor that caused the violation; the application records it when the violation arises, and nothing changes it afterwards |
| `liesWith[Violation*Actor]`    |             | an actor in whose work basket the violation lies; a violation may lie with several actors |
| `liesWith[Violation*PrototypeContext.Role]` |  | a role that the violation lies with                              |
| `arose[Violation*PrototypeContext.DateTime]` | `UNI` | the moment at which the violation arose                      |
| `take[Violation*Violation]`    | `PROP`      | a user who adds a violation to this relation reserves it: from then on it lies with that user only |

A violation that the ExecEngine causes within a transaction has the actor of that transaction as its causer.

The violations of a rule `l |- r` have the signature of `l`.
The violations of a rule `l = r` are the pairs of `l` that `r` lacks and the pairs of `r` that `l` lacks,
so their source is the wider of the two sources, and their target the wider of the two targets:
with `CLASSIFY Manager ISA Employee`, `leads[Manager*Team]` and `memberOf[Employee*Team]`,
the rule `sameTeams : leads = memberOf` has `SRC[VIOL_sameTeams*Employee]`.

`Violation` is represented as `MULTITABLE`, so the violations of every rule are stored in a table of their own.
An atom is a violation of one rule, so a term that goes through `VIOL_r` and `VIOL_s` for two rules is a type error.

## With whom a violation lies

#### Syntax

```text
ROLE <role> (',' <role>)* MAINTAINS <rule> (',' <rule>)*
SIGNAL <rule> TO ROLE <role> (',' <role>)*
SIGNAL <rule> TO <term>
```

`SIGNAL r TO ROLE R` means what `ROLE R MAINTAINS r` means.
The term in `SIGNAL r TO <term>` has the type `[VIOL_r*Actor]`.
The compiler reads the term with `VIOL_r` as its source,
so `SRC` at the start of it is the source of a violation of that rule,
even when other rules have the same source concept and therefore a relation `SRC` to that concept as well.
Inside a union, an intersection or a difference the type checker reads each operand by itself,
and `SRC` there needs its signature when several rules have that source concept: `SRC[VIOL_approved*Request]`.
A rule has one statement `SIGNAL r TO <term>`.
That statement makes `r` a process rule, with or without a role that maintains it.

#### Meaning

A role that maintains a rule says who may have the violations of that rule:
a user may have one if the token of their last login held such a role, which `actorRoles` records.
A work basket may have any violation.

A new violation of rule `r` is placed once, in the transaction in which it arises:

1. with every actor that the term of `SIGNAL r TO <term>` gives for the violation and that may have it;
2. if there is no such actor, or no such statement, with every role that maintains `r`.

So a rule that only names a role has its violations lying with that role,
and a rule with a term has each violation lying with the actors of that term.
The term `causer` places a violation with the actor who caused it: `SIGNAL r TO causer`.

#### A rule that no role maintains {#without-a-role}

A rule `r` with `SIGNAL r TO <term>` that no role maintains has no role that says who may have a violation.
A new violation of such a rule is placed with every actor that the term gives for it, a user in any role included.

The rule has no role to fall back on either, so the term gives at least one actor for every new violation.
The application refuses a transaction in which a violation arises for which the term gives none, with the message
"A violation of the rule r would lie with nobody: the term after TO in the statement SIGNAL r gives no actor for it."
A script keeps that from happening with rules of its own.
With `SIGNAL approved TO SRC;approver`, for instance, the relation `approver[Request*Actor]` is `[TOT]`, so every request has an approver.
The application checks this when a violation arises; a later change of the term leaves the violation where it lies.

After the placement, `liesWith` changes only when someone or something writes it, in an interface or a rule of the ExecEngine.
The name `liesWith` stands for two relations,
so a term writes the signature where the type checker cannot choose between them: `liesWith[Violation*Actor]`.
A user who adds a violation to `take` reserves it:
the application makes it lie with the actor of that session only, not with any other actor and not with a role, and removes the pair from `take` again.
In a session without an actor, `take` changes nothing.
An `ENFORCE` statement on `liesWith` would place a violation again at every change of its term,
so it would undo every move that a user makes; the compiler refuses it.

For a rule that a role maintains, the application refuses a transaction that makes a violation lie with a user who may not have it.
When a user comes with a token that no longer holds a role that maintains the rule,
the violations that lie with that user leave that user at the first request of that user.

A violation of a rule that a role maintains always lies somewhere:
one that comes to lie with no actor and no role, whatever removed its last place, lies with every role that maintains `r` again.
A violation of a rule that no role maintains lies with nobody when a user removes its last actor.

#### Who sees a violation

The application notifies a session of the violations of process rules that the session sees.
A session with an actor is logged in, and a session without one is anonymous.

A logged-in session with actor `a` that works in role `R` sees a violation `v` of a process rule
if `v` lies with `a`, with an actor `b` for which `(a, b)` is in `draws`, or with `R`.
What lies with the actor is seen in every role of the session, also when no role maintains the rule;
what lies with a role is seen while the session works in that role.
A logged-in user sees nothing of a violation that they caused and that lies elsewhere.

An anonymous session sees a violation only if it arose in a transaction of that session,
until the session ends or the violation is gone.
It sees nothing that lies with its role, so the work of others does not reach it.
The application keeps the session in which a violation arose only for an anonymous session, and forgets it when that session ends;
the violation stays where it lies.

An application without the door has anonymous sessions only, so it notifies a session of what that session caused and of nothing else.
An interface shows what its term gives, whoever is notified of it.

## What a script may write

The application alone creates and removes atoms of a violation type, and writes `SRC`, `TGT`, `causer` and `arose`.
A script may write `liesWith` (but not with `ENFORCE`), `take`, `draws`, and relations of its own that do not have `RECORDS` that have `Actor`, `Violation` or a violation type as source or target.
A pair in a relation of the script with a violation in it disappears with that violation.

## Restrictions

- The compiler refuses `SIGNAL r TO <term>` for a rule that only the role `ExecEngine` maintains:
  the ExecEngine resolves the violations of such a rule within the transaction, so there is no violation to place.
- The compiler refuses a term after `TO` whose type is not `[VIOL_r*Actor]`, and two statements `SIGNAL r TO <term>` with different terms for one rule.
- A statement `SIGNAL` names one rule, and `TO` after `MAINTAINS`, as Ampersand 6.7 wrote it, is a syntax error that names the new statement.
- The compiler refuses `RECORDS` on a relation whose target is not `Actor`, and a term after `RECORDS` whose source is not the source of the relation.
- The compiler refuses an `ENFORCE` and a population on a relation with `RECORDS`, and an `ENFORCE` on `liesWith`.
- The compiler refuses a script that names `PrototypeContext.aroseIn`, the relation in which the application keeps
  the session in which an anonymous visitor caused a violation.
  An anonymous visitor leaves no trace, so no interface and no rule of a script shows which session caused what.
- A process rule that refers to violations refers only to violations of other rules.
  A term such as `liesWith` without a narrower type ranges over the violations of every rule, its own included,
  so a process rule uses it only after `I[VIOL_s]` for another rule `s`.
  The compiler refuses a cycle in which a process rule depends on its own violations, directly or through other process rules,
  because each new violation would change the rule that made it.

## What it costs

The rules by which the application makes, places and removes violation atoms are evaluated in every transaction,
and their cost grows with the number of open violations of process rules.
Measured with Ampersand 6.7.0 on a script of purchase requests with two approval steps, on prototype framework v3.3.0:
with 4,000 open violations a new request takes 0.27 s with actors and 0.04 s without, and an approval 0.19 s against 0.05 s.
Installing an application takes 3 to 8 ms for every violation of a process rule in its initial population,
so an initial population with tens of thousands of such violations takes minutes to install.

The type check of a script grows faster than its number of process rules.
Measured with Ampersand 7.0.0 on a script of process rules of which every second one has a `SIGNAL` statement with a term:
50 rules take 5 s, 100 rules 29 s and 200 rules 193 s, where the script of 200 rules without actors takes 4 s.
