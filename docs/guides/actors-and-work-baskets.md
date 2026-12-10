---
title: Who gets which work
sidebar_label: Actors and work baskets
---

# Who gets which work

A process rule is a rule that may be violated for a while,
because people have to act before it holds again.
Every violation of a process rule is a piece of work for someone.
In a company with three approvers it does no harm if each of them sees all of that work.
In a company with forty approvers, every approver would see the work of the other thirty-nine,
and nobody would know which items are theirs.

Ampersand therefore puts every violation with one actor:
the person who caused it, a colleague who was given the work,
or a work basket from which a group of colleagues draws.
This guide builds that up in one example, a step at a time,
from logging in to passing work on to a colleague.
It assumes that you have written a script with relations and rules before,
for instance in the [tutorial](../tutorial-rap4.md).
The exact rules are in the reference, under [Actors and violations](../reference-material/actors-and-violations.md).

The examples compile with Ampersand v6.7.0 or later.
The application runs on prototype framework v3.3.0 or later,
behind its [door](../../prototype/reference-material/the-door.md), which lets users log in.

## The example

Employees of a company request purchases, and an approver approves each request.
The script below is the starting point.

```text title="purchases.adl"
CONTEXT Purchases IN ENGLISH

RELATION amount[Request*Amount] [UNI]
RELATION isApproved[Request*Request] [PROP]
RELATION requestedBy[Request*ACTOR] [UNI] RECORDS I[Request]
RELATION approvedBy[Request*ACTOR] [UNI] RECORDS isApproved

RULE hasAmount : I[Request] |- amount;amount~
MEANING "Every purchase request has an amount."
VIOLATION (TXT "Request ", SRC I, TXT " has no amount yet.")
ROLE Employee MAINTAINS hasAmount

RULE approved : I[Request] |- isApproved
MEANING "Every purchase request is approved."
VIOLATION (TXT "Request ", SRC I, TXT " awaits approval.")
ROLE Approver MAINTAINS approved

ENDCONTEXT

FRONTEND Office ON Purchases FOR Employee, Approver

INTERFACE NewRequest ON Purchases FOR Employee : "_SESSION";V[SESSION*Request] CRud BOX <TABLE>
  [ "Request" : I      cRud
  , "Amount"  : amount cRUd
  ]

INTERFACE Approve ON Purchases FOR Approver : "_SESSION";V[SESSION*Request] cRud BOX <TABLE>
  [ "Request"     : I          cRud
  , "Amount"      : amount     cRud
  , "Approved"    : isApproved cRUd
  , "Approved by" : approvedBy cRud
  ]
```

Both rules are process rules, because a role maintains them.
An employee who creates a request without an amount violates `hasAmount`, and has to fill in the amount.
Every new request violates `approved` until an approver approves it.

The relations `requestedBy` and `approvedBy` point to `ACTOR`, a concept that Ampersand defines itself,
and nobody fills them in by hand: the application records in them who made a request and who approved it.
The next two steps explain what an actor is and how that recording works.

## Logging in: actors and roles

An actor is someone who uses the application.
A user logs in with an identity provider, such as the one of the company,
and the identity provider gives the application a token that says who the user is.
The door of the prototype framework stands between the two: without it nobody logs in, and every session is anonymous.
The application turns that token into an atom of `ACTOR`,
and the built-in relation `sessionActor[SESSION*ACTOR]` links the session to it.
An atom of `ACTOR` is an identifier, not a name:
it says that two sessions belong to the same person without saying who that person is.
A user who logs in tomorrow is the same actor as today,
so the work that was theirs yesterday is still theirs.

The token also says which roles the user has.
The front-end `Office` offers the roles `Employee` and `Approver`.
A session may take the roles that the front-end offers and that the token holds as well.
A user whose token holds neither role cannot log in at `Office`.
A user whose token holds both gets a role chooser in the user interface,
and works in exactly one role at a time.

A user who does not log in has no token, and therefore no actor.
Such a session is anonymous: it works, but the application forgets it when it ends.

## Recording who did something

The application knows the actor of every transaction,
so it can record who did something without asking the user.
The part `RECORDS` of a relation says what it records.

```text
RELATION requestedBy[Request*ACTOR] [UNI] RECORDS I[Request]
RELATION approvedBy[Request*ACTOR] [UNI] RECORDS isApproved
```

The relation `requestedBy` records who made each request:
when an employee creates request `r5`, `r5` enters `I[Request]`,
and the application adds the pair of `r5` and the actor of that employee to `requestedBy`.
The relation `approvedBy` records who approved each request in the same way:
when an approver ticks `Approved` for `r5`, `r5` enters `isApproved`,
and the application adds the pair of `r5` and the actor of that approver to `approvedBy`.
If the approver unticks it again, `r5` leaves `isApproved`, and its pair leaves `approvedBy` with it.

That is why the interface `Approve` shows `Approved by` without letting anyone change it.
Nobody can approve on behalf of a colleague,
and a request from the initial population or from an anonymous session simply has no requester.

## Your own work

An employee creates request `r1` and leaves the amount empty.
The rule `hasAmount` is now violated, and this employee caused the violation.
Because the employee may work in the role `Employee`, which maintains `hasAmount`,
the violation lies with this employee.
Only this employee sees it, and keeps seeing it in every session until the amount is filled in.
The other employees see nothing of `r1`.

Nothing in the script asks for this.
A violation lies with the actor who caused it, whenever that actor may work in the role that maintains the rule.

## Work for someone else: the basket

The same request `r1` also violates `approved`.
The employee caused that violation too, but cannot approve:
the token of an employee does not hold the role `Approver`.
The violation therefore goes to the work basket of the rule `approved`.

Every process rule has a work basket.
A basket is an actor that nobody logs in as:
it holds work until someone takes it.
Everyone who works in a role that maintains the rule sees what lies in its basket,
so every approver who logs in sees what lies in the basket of `approved`.
If a second role maintained `approved` as well, its members would see the same basket.
When one of them approves `r1`, the violation is gone, for all of them at once.

So far the script is unchanged.
The causer and the basket together already make sure that every violation lies somewhere,
and that it is seen by people who can resolve it.

## A violation is an atom

To pass work on, a user must be able to point at a piece of work.
That is why every violation of a process rule is an atom.
The violations of the rule `approved` are atoms of the concept `VIOLATION OF approved`,
and Ampersand gives each of them four relations:

| relation   | links a violation to                                                   |
| ---------- | ---------------------------------------------------------------------- |
| `src`      | the source atom of the violation, here a `Request`                     |
| `tgt`      | the target atom of the violation, here the same `Request`              |
| `causer`   | the actor who caused it                                                |
| `liesWith` | the actor or the basket it lies with; every violation lies with one    |

A violation of `approved` is the pair (`r1`, `r1`), so its `src` and its `tgt` are both `r1`.
The atom exists for as long as the violation does.
When an approver approves `r1`, the atom disappears.

With these relations a script shows work like any other data.
The interface below shows an approver the requests that lie with them, with the amount and the requester.

```text
INTERFACE MyApprovals ON Purchases FOR Approver :
  "_SESSION";sessionActor;liesWith~;I[VIOLATION OF approved] cRud BOX <TABLE>
  [ "Request"      : src          cRud
  , "Amount"       : src;amount   cRud
  , "Requested by" : src;requestedBy cRud
  ]
```

The term reads from the session to its actor, and from the actor to the violations that lie with them.
The requester is taken from the request and not from `causer`:
the causer of a violation is whoever made it arise last,
which is the approver if an approver withdraws an approval.
The same interface with `V[SESSION*ACTOR];"approved"` in place of `sessionActor`
shows what lies in the basket of `approved`: the basket is the atom of `ACTOR` with the name of the rule.

## Taking work and passing it on

A violation in a basket waits until someone takes it.
An approver takes it by ticking the built-in property `take`,
which moves the violation to the actor of that approver.
To pass work on, an approver points `liesWith` to a colleague or to another basket.
The interface below offers both:

```text
INTERFACE Basket ON Purchases FOR Approver :
  "_SESSION";V[SESSION*ACTOR];"approved";liesWith~;I[VIOLATION OF approved] cRud BOX <TABLE>
  [ "Request"  : src        cRud
  , "Amount"   : src;amount cRud
  , "Take"     : take       cRUd
  , "Give to"  : liesWith   cRUd
  ]
```

Once an approver has taken `r1`, the violation lies with them,
and the other approvers no longer see it in the basket.

Taking work needs no name, because the application knows who takes it.
Passing it on does: the field `Give to` offers a list of actors, and an actor is an identifier, not a name.
To show names in that list, the script takes the name from the token.
The application reads the token through an API with the reserved name `ActorClaims`,
whose labels are the names of the claims in the token.
A `VIEW` then shows each actor by that name.

```text
RELATION actorName[ACTOR*Name] [UNI]

API ActorClaims ON Purchases : I[ACTOR] BOX
  [ "preferred_username" : actorName ]

VIEW ActorName : ACTOR { name : actorName } ENDVIEW
```

Which claim holds the name differs per identity provider; `preferred_username` is the label for a provider that calls it so.
A script that never shows actors to people does not need a name at all.

## Placing new work

Some work has an obvious place to go as soon as it arises.
Requests from the North go to the approvers of the North, and requests from the South to those of the South.
Each region gets a basket of its own, which the script declares as an atom of `ACTOR`,
and the clause `TO` after `MAINTAINS` places each new violation in the right one.
The statement below takes the place of `ROLE Approver MAINTAINS approved`.

```text
RELATION region[Request*Region] [UNI]
RELATION regionBasket[Region*ACTOR] [UNI]
POPULATION regionBasket[Region*ACTOR] CONTAINS
  [ ("North", "Approvers North")
  ; ("South", "Approvers South")
  ]

ROLE Approver MAINTAINS approved TO src;region;regionBasket
```

The term after `TO` goes from a violation of `approved` to an actor:
from the violation to its request, to its region, to the basket of that region.
A new violation is placed only once, when it arises.
It goes to the actor or basket that the term gives;
if the term gives none, to its causer, if the causer may work in the role;
and otherwise to the basket of the rule.
After that it stays where it is, until someone moves it.

Who draws from a basket is data as well.
The built-in relation `draws[ACTOR*ACTOR]` says from which baskets an actor draws.
An approver of the North draws from `Approvers North`,
for instance because the token says that they belong to that region:

```text
RELATION memberOf[ACTOR*Region]

API ActorClaims ON Purchases : I[ACTOR] BOX
  [ "preferred_username" : actorName
  , "region"             : memberOf
  ]

ENFORCE draws >: memberOf;regionBasket
```

An approver sees what lies with them, what lies in the baskets of the rules their role maintains,
and what lies with any actor they draw from.

## Standing in for a colleague

An actor can draw from a colleague as well as from a basket.
When an approver goes on holiday, a colleague stands in:

```text
RELATION deputyOf[ACTOR*ACTOR]
ENFORCE draws >: deputyOf
```

As long as the pair (`deputy`, `absentee`) is in `deputyOf`, the deputy sees the work of the absentee next to their own.
Removing the pair ends it.
The work itself has not moved, so it is still with the absentee when they return.

## Four eyes

A company often wants a request approved by someone other than the person who made it.
That is a constraint on the data, so it is an ordinary invariant:

```text
RULE fourEyes : approvedBy /\ requestedBy |- -V
MEANING "Nobody approves their own purchase request."
```

When an employee who is also an approver ticks `Approved` for their own request,
the application records them in `approvedBy`, and finds them in `requestedBy` as well.
It records before it checks the invariants of the transaction,
so `fourEyes` is violated and the application refuses the approval.

That employee should not take their own request from the basket either,
because then it lies with someone who may not approve it, and the other approvers no longer see it.
A second invariant keeps a violation of `approved` away from its requester,
so the application refuses such a `take`:

```text
RULE notWithRequester : I[VIOLATION OF approved];liesWith /\ src;requestedBy |- -V
MEANING "A request that awaits approval never lies with the person who made it."
```

The invariant holds for new work too.
A new violation without a place of its own lies with its causer, if the causer may work in the role.
An employee who is also an approver would get their own new request that way,
and the application would refuse the request itself.
With this invariant the term after `TO` therefore gives a basket for every violation:
the basket of the region, and the basket of the rule for a request without a region.

```text
ROLE Approver MAINTAINS approved
  TO src[VIOLATION OF approved*Request];region;regionBasket
     \/ (I - src[VIOLATION OF approved*Request];region;regionBasket;V[ACTOR*VIOLATION OF approved])
        ;V[VIOLATION OF approved*ACTOR];"approved"
```

The first line is the basket of the region.
The second starts from the violations that the first gives no basket, and sends each of them to the actor `"approved"`.
The rule `hasAmount` has violations with a `src` to `Request` as well,
so inside the union `src` is written with its signature.

The basket can leave out one's own requests as well, with a difference in the term of the interface:

```text
INTERFACE Basket ON Purchases FOR Approver :
  ("_SESSION";V[SESSION*ACTOR];"approved";liesWith~
     - "_SESSION";sessionActor;requestedBy~;src[VIOLATION OF approved*Request]~)
  ;I[VIOLATION OF approved] cRud BOX <TABLE>
  [ "Request"  : src        cRud
  , "Amount"   : src;amount cRud
  , "Take"     : take       cRUd
  , "Give to"  : liesWith   cRUd
  ]
```

The term subtracts from the basket of `approved` the violations of the requests that the actor of the session made.

## The whole script

```text title="purchases-with-baskets.adl"
CONTEXT Purchases IN ENGLISH

RELATION amount[Request*Amount] [UNI]
RELATION isApproved[Request*Request] [PROP]
RELATION requestedBy[Request*ACTOR] [UNI] RECORDS I[Request]
RELATION approvedBy[Request*ACTOR] [UNI] RECORDS isApproved

RULE hasAmount : I[Request] |- amount;amount~
MEANING "Every purchase request has an amount."
VIOLATION (TXT "Request ", SRC I, TXT " has no amount yet.")
ROLE Employee MAINTAINS hasAmount

RULE approved : I[Request] |- isApproved
MEANING "Every purchase request is approved."
VIOLATION (TXT "Request ", SRC I, TXT " awaits approval.")

RELATION actorName[ACTOR*Name] [UNI]
VIEW ActorName : ACTOR { name : actorName } ENDVIEW

RELATION region[Request*Region] [UNI]
RELATION regionBasket[Region*ACTOR] [UNI]
POPULATION regionBasket[Region*ACTOR] CONTAINS
  [ ("North", "Approvers North")
  ; ("South", "Approvers South")
  ]

ROLE Approver MAINTAINS approved
  TO src[VIOLATION OF approved*Request];region;regionBasket
     \/ (I - src[VIOLATION OF approved*Request];region;regionBasket;V[ACTOR*VIOLATION OF approved])
        ;V[VIOLATION OF approved*ACTOR];"approved"

RELATION memberOf[ACTOR*Region]
ENFORCE draws >: memberOf;regionBasket

RELATION deputyOf[ACTOR*ACTOR]
ENFORCE draws >: deputyOf

RULE fourEyes : approvedBy /\ requestedBy |- -V
MEANING "Nobody approves their own purchase request."

RULE notWithRequester : I[VIOLATION OF approved];liesWith /\ src;requestedBy |- -V
MEANING "A request that awaits approval never lies with the person who made it."

ENDCONTEXT

FRONTEND Office ON Purchases FOR Employee, Approver

API ActorClaims ON Purchases : I[ACTOR] BOX
  [ "preferred_username" : actorName
  , "region"             : memberOf
  ]

INTERFACE NewRequest ON Purchases FOR Employee : "_SESSION";V[SESSION*Request] CRud BOX <TABLE>
  [ "Request" : I      cRud
  , "Amount"  : amount cRUd
  ]

INTERFACE Approve ON Purchases FOR Approver : "_SESSION";V[SESSION*Request] cRud BOX <TABLE>
  [ "Request"     : I          cRud
  , "Amount"      : amount     cRud
  , "Approved"    : isApproved cRUd
  , "Approved by" : approvedBy cRud
  ]

INTERFACE MyApprovals ON Purchases FOR Approver :
  "_SESSION";sessionActor;liesWith~;I[VIOLATION OF approved] cRud BOX <TABLE>
  [ "Request"      : src             cRud
  , "Amount"       : src;amount      cRud
  , "Requested by" : src;requestedBy cRud
  ]

INTERFACE Basket ON Purchases FOR Approver :
  ("_SESSION";V[SESSION*ACTOR];"approved";liesWith~
     - "_SESSION";sessionActor;requestedBy~;src[VIOLATION OF approved*Request]~)
  ;I[VIOLATION OF approved] cRud BOX <TABLE>
  [ "Request"  : src        cRud
  , "Amount"   : src;amount cRud
  , "Take"     : take       cRUd
  , "Give to"  : liesWith   cRUd
  ]
```

## What it costs

The application keeps an atom for every open violation and decides in every transaction where new work goes.
That takes time, and the time grows with the amount of open work:
with 4,000 open violations a new request takes about a quarter of a second, against 0.04 s for the same script without actors.
The [reference](../reference-material/actors-and-violations.md#what-it-costs) has the measurements.
A script that does not use actors does not pay for them.

## Summary

| you want                                         | you write                                              |
| ------------------------------------------------ | ------------------------------------------------------ |
| the person who caused the work does it           | nothing: this is where a violation lies by default     |
| a group shares the work                          | nothing: work that its causer cannot do goes to the basket of the rule |
| new work goes straight to a person or a basket   | `ROLE … MAINTAINS … TO <term>`                         |
| the application records who did something       | `RECORDS <term>` after a relation to `ACTOR`           |
| people take work and pass it on                  | an interface with the fields `take` and `liesWith`     |
| several baskets, each for its own group          | atoms of `ACTOR` as baskets, and pairs in `draws`      |
| a colleague stands in                            | pairs in `draws` between actors                        |
| a rule about who may do what                     | an ordinary invariant                                  |
