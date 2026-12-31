---
title: Who gets which work
sidebar_label: Actors and work baskets
---

# Who gets which work

A process rule is a rule that may be violated for a while,
because people have to act before it holds again.
Every violation of a process rule is a piece of work for someone.
Everyone who works in a role that maintains the rule sees that work.
In a company with three approvers that does no harm.
In a company with forty approvers, every approver sees the work of the other thirty-nine,
and nobody knows which items are theirs.

A script can therefore say with whom a piece of work lies:
with the role, so that everyone in it sees the work;
with one person, such as the person who caused it or a colleague who was given it;
or with a work basket from which a group of colleagues draws.
This guide builds that up in one example, a step at a time,
from logging in to passing work on to a colleague.
It assumes that you have written a script with relations and rules before,
for instance in the [tutorial](../tutorial-rap4.md).
The exact rules are in the reference, under [Actors and violations](../reference-material/actors-and-violations.md).

The examples compile with Ampersand v7.0.0 or later.
The application runs on a prototype framework that bundles that compiler,
behind its [door](../../prototype/reference-material/the-door.md), which lets users log in.

## The example

Employees of a company request purchases, and an approver approves each request.
The script below is the starting point.

```text title="purchases.adl"
CONTEXT Purchases IN ENGLISH

RELATION amount[Request*Amount] [UNI]
RELATION isApproved[Request*Request] [PROP]
RELATION requestedBy[Request*Actor] [UNI] RECORDS I[Request]
RELATION approvedBy[Request*Actor] [UNI] RECORDS isApproved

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

The relations `requestedBy` and `approvedBy` point to `Actor`, a concept that Ampersand defines itself,
and nobody fills them in by hand: the application records in them who made a request and who approved it.
The next two steps explain what an actor is and how that recording works.

## Logging in: actors and roles

An actor is someone who uses the application.
A user logs in with an identity provider, such as the one of the company,
and the identity provider gives the application a token that says who the user is.
The door of the prototype framework stands between the two: without it nobody logs in, and every session is anonymous.
The application turns that token into an atom of `Actor`,
and the built-in relation `sessionActor[SESSION*Actor]` links the session to it.
An atom of `Actor` is an identifier, not a name:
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
RELATION requestedBy[Request*Actor] [UNI] RECORDS I[Request]
RELATION approvedBy[Request*Actor] [UNI] RECORDS isApproved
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

## Work lies with the role

An employee creates request `r1` and leaves the amount empty.
The rule `hasAmount` is now violated, and the role `Employee` maintains that rule.
The violation lies with that role: every employee sees it, until one of them fills in the amount.
The same request violates `approved`, and that violation lies with the role `Approver`.
Every approver sees it, and when one of them approves `r1`, the violation is gone for all of them at once.

Nothing in the script asks for this.
A violation of a process rule lies with the roles that maintain the rule, unless the script places it elsewhere.

## Your own work

The employee who made `r1` is the obvious person to fill in its amount.
The statement `SIGNAL` says where the violations of a rule go, with a term after `TO`:

```text
SIGNAL hasAmount TO causer
```

The built-in relation `causer` gives the actor whose transaction made the violation arise.
With this statement a new violation of `hasAmount` lies with the employee who caused it.
Only this employee sees it, and keeps seeing it in every session until the amount is filled in.
The other employees see nothing of `r1`.

The term gives an actor only if that actor may have the work:
a user may have a violation if their token holds a role that maintains the rule.
A request without an amount that someone outside the role `Employee` makes,
or one from the initial population, which nobody caused, lies with the role as before.

## A violation is an atom

To pass work on, a user must be able to point at a piece of work.
That is why every violation of a process rule is an atom.
The violations of the rule `approved` are atoms of the concept `VIOL_approved`, the violation type of the rule.
A violation type is a [product type](./product-types.md) with the components `SRC` and `TGT`,
and Ampersand gives every violation these relations:

| relation                                    | links a violation to                                      |
| ------------------------------------------- | --------------------------------------------------------- |
| `SRC`                                       | the source atom of the violation, here a `Request`        |
| `TGT`                                       | the target atom of the violation, here the same `Request` |
| `causer`                                    | the actor who caused it                                   |
| `arose`                                     | the moment at which it arose                              |
| `liesWith[Violation*Actor]`                 | the actors it lies with, users and baskets                |
| `liesWith[Violation*PrototypeContext.Role]` | the roles it lies with                                    |

A violation of `approved` is the pair (`r1`, `r1`), so its `SRC` and its `TGT` are both `r1`.
The atom exists for as long as the violation does.
When an approver approves `r1`, the atom disappears.

With these relations a script shows work like any other data.
The interface below shows an approver the requests that wait for the role,
with the amount and the requester.

```text
INTERFACE Waiting ON Purchases FOR Approver :
  "_SESSION";PrototypeContext.sessionActiveRoles;liesWith[Violation*PrototypeContext.Role]~;I[VIOL_approved]
  cRud BOX <TABLE>
  [ "Request"      : SRC             cRud
  , "Amount"       : SRC;amount      cRud
  , "Requested by" : SRC;requestedBy cRud
  , "Since"        : arose           cRud
  ]
```

The term reads from the session to its role, and from the role to the violations of `approved` that lie with it.
`PrototypeContext.sessionActiveRoles` is the relation in which the application keeps the role a session works in.
The name `liesWith` stands for two relations, one to actors and one to roles,
so a term names the one it means by its signature.
The requester is taken from the request and not from `causer`:
the causer of a violation is whoever made it arise last,
which is the approver if an approver withdraws an approval.

## Taking work and passing it on

A violation that lies with the role waits until someone takes it.
An approver takes it by ticking the built-in property `take`.
From then on the violation lies with that approver only: with no other actor, and no longer with the role.
The other approvers no longer see it.
The interface `Waiting` gets a field for it:

```text
  , "Take"         : take            cRUd
```

A second interface shows an approver what they have taken, and lets them pass it on:

```text
INTERFACE MyApprovals ON Purchases FOR Approver :
  "_SESSION";sessionActor;liesWith[Violation*Actor]~;I[VIOL_approved] cRud BOX <TABLE>
  [ "Request"      : SRC                       cRud
  , "Amount"       : SRC;amount                cRud
  , "Requested by" : SRC;requestedBy           cRud
  , "Give to"      : liesWith[Violation*Actor] cRUd
  ]
```

The field `Give to` holds the actors that the violation lies with.
An approver who adds a colleague and removes themselves has passed the work on;
one who only adds the colleague shares it.
A violation always lies somewhere:
when an approver removes the last actor, it lies with the role again.

Taking work needs no name, because the application knows who takes it.
Passing it on does: the field `Give to` offers a list of actors, and an actor is an identifier, not a name.
To show names in that list, the script takes the name from the token.
The application reads the token through an API with the reserved name `ActorClaims`,
whose labels are the names of the claims in the token.
A `VIEW` then shows each actor by that name.

```text
RELATION actorName[Actor*Name] [UNI]

API ActorClaims ON Purchases : I[Actor] BOX
  [ "preferred_username" : actorName ]

VIEW ActorName : Actor { name : actorName } ENDVIEW
```

Which claim holds the name differs per identity provider; `preferred_username` is the label for a provider that calls it so.
A script that never shows actors to people does not need a name at all.

## Work baskets

Some work has an obvious place to go as soon as it arises.
Requests from the North go to the approvers of the North, and requests from the South to those of the South.
A work basket is an actor that nobody logs in as: it holds work until someone takes it.
Each region gets a basket, which the script declares as an atom of `Actor`,
and a `SIGNAL` statement places each new violation in the right one.

```text
RELATION region[Request*Region] [UNI]
RELATION regionBasket[Region*Actor] [UNI]
POPULATION regionBasket[Region*Actor] CONTAINS
  [ ("North", "Approvers North")
  ; ("South", "Approvers South")
  ]

SIGNAL approved TO SRC;region;regionBasket
```

The term after `TO` goes from a violation of `approved` to an actor:
from the violation to its request, to its region, to the basket of that region.
A new violation is placed once, when it arises.
It goes to every actor that the term gives.
If the term gives none, as for a request without a region, it lies with the role `Approver`.
After that it stays where it is, until someone moves it.

Who draws from a basket is data as well.
The built-in relation `draws[Actor*Actor]` says from which baskets an actor draws.
An approver of the North draws from `Approvers North`,
for instance because the token says that they belong to that region:

```text
RELATION memberOf[Actor*Region]

API ActorClaims ON Purchases : I[Actor] BOX
  [ "preferred_username" : actorName
  , "region"             : memberOf
  ]

ENFORCE draws >: memberOf;regionBasket
```

An approver sees what lies with them, what lies with their role,
and what lies with any actor they draw from.
An interface on a basket reads from the session through `draws`:

```text
INTERFACE Basket ON Purchases FOR Approver :
  "_SESSION";sessionActor;draws;liesWith[Violation*Actor]~;I[VIOL_approved] cRud BOX <TABLE>
  [ "Request" : SRC        cRud
  , "Amount"  : SRC;amount cRud
  , "Take"    : take       cRUd
  ]
```

## Standing in for a colleague

An actor can draw from a colleague as well as from a basket.
When an approver goes on holiday, a colleague stands in:

```text
RELATION deputyOf[Actor*Actor]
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

That employee should not take their own request either,
because then it lies with someone who may not approve it, and the other approvers no longer see it.
A second invariant keeps a violation of `approved` away from its requester,
so the application refuses such a `take`:

```text
RULE notWithRequester : I[VIOL_approved];liesWith[Violation*Actor] /\ SRC;requestedBy |- -V
MEANING "A request that awaits approval never lies with the person who made it."
```

A list of waiting work can leave out one's own requests as well, with a difference in the term of the interface:

```text
INTERFACE Waiting ON Purchases FOR Approver :
  ("_SESSION";PrototypeContext.sessionActiveRoles;liesWith[Violation*PrototypeContext.Role]~
     - "_SESSION";sessionActor;requestedBy~;SRC[VIOL_approved*Request]~)
  ;I[VIOL_approved] cRud BOX <TABLE>
  [ "Request"      : SRC             cRud
  , "Amount"       : SRC;amount      cRud
  , "Requested by" : SRC;requestedBy cRud
  , "Since"        : arose           cRud
  , "Take"         : take            cRUd
  ]
```

The term subtracts from the work of the role the violations of the requests that the actor of the session made.
The rule `hasAmount` has violations with a `SRC` to `Request` as well,
so inside the difference `SRC` is written with its signature.

## Work without a role

Some work belongs to one person from the start, and no role has anything to do with it.
When a request is approved, the person who made it confirms that the goods have arrived:

```text
RELATION isReceived[Request*Request] [PROP]

RULE received : isApproved /\ requestedBy;requestedBy~ |- isReceived
MEANING "The requester confirms that an approved purchase has arrived."
VIOLATION (TXT "Request ", SRC I, TXT " awaits its goods.")
SIGNAL received TO SRC;requestedBy
```

No role maintains `received`.
The statement `SIGNAL` with a term makes it a process rule all the same, so the application does not refuse the approval that violates it.
When an approver approves `r1`, a violation of `received` arises, and it lies with the employee who made `r1`.

A rule with a role falls back on that role when its term gives nobody.
The rule `received` has no role, so its term has to give an actor for every new violation:
the application refuses a transaction in which a violation arises that would lie with nobody.
That is why the rule is about the approved requests that have a requester.
A request from the initial population has none, and without `requestedBy;requestedBy~` in the rule its approval would be refused.

The employee sees that work in an interface, in whichever role they work:

```text
INTERFACE MyDeliveries ON Purchases FOR Employee :
  "_SESSION";sessionActor;liesWith[Violation*Actor]~;I[VIOL_received] cRud BOX <TABLE>
  [ "Request" : SRC cRud BOX <TABLE>
      [ "Amount"   : amount     cRud
      , "Received" : isReceived cRUd
      ]
  ]
```

## Who is notified

Next to the interfaces of the script, the application shows every user their open work as notifications.
Which notifications a session gets follows from where the work lies.
This section describes an application made with Ampersand v7.2.0 or later.
Anna is logged in, and her token holds the roles `Employee` and `Approver`.
Bob is logged in as an `Employee`.

A violation of `approved` that lies with the role `Approver` is among the notifications of Anna while she works as an approver.
When she switches to the role `Employee` it is not, because it is the work of her other role.

A violation of `approved` that lies with Anna herself, because she took it or because a colleague gave it to her,
is among her notifications in either role.
The same holds for the work without a role:
a violation of `received` that lies with Bob is among the notifications of Bob, although no role maintains that rule.

Bob makes request `r7`.
Its violation of `approved` lies with the approvers, so Bob gets no notification of it: it is not his work.
A script that wants to show Bob what happens to his requests gives him an interface for it,
such as one that reads his requests through `requestedBy`.

A visitor who is not logged in has an anonymous session, and the application treats it differently.
It notifies an anonymous session only of the violations that this session caused itself.
Suppose that the front-end let a visitor make a request without logging in.
A request without an amount violates `hasAmount`, and the visitor sees that notification until they fill in the amount or leave.
The work of others never reaches the visitor, in whichever role the session works.
When the session ends, the application forgets which session caused the violation;
the violation itself stays where it lies, with the role `Employee`.

An application that runs without the door has anonymous sessions only.
It notifies nobody of the work of a role, so the notifications of this guide ask for an application behind the door.

## The whole script

```text title="purchases-with-baskets.adl"
CONTEXT Purchases IN ENGLISH

RELATION amount[Request*Amount] [UNI]
RELATION isApproved[Request*Request] [PROP]
RELATION requestedBy[Request*Actor] [UNI] RECORDS I[Request]
RELATION approvedBy[Request*Actor] [UNI] RECORDS isApproved

RULE hasAmount : I[Request] |- amount;amount~
MEANING "Every purchase request has an amount."
VIOLATION (TXT "Request ", SRC I, TXT " has no amount yet.")
ROLE Employee MAINTAINS hasAmount
SIGNAL hasAmount TO causer

RULE approved : I[Request] |- isApproved
MEANING "Every purchase request is approved."
VIOLATION (TXT "Request ", SRC I, TXT " awaits approval.")
ROLE Approver MAINTAINS approved

RELATION actorName[Actor*Name] [UNI]
VIEW ActorName : Actor { name : actorName } ENDVIEW

RELATION region[Request*Region] [UNI]
RELATION regionBasket[Region*Actor] [UNI]
POPULATION regionBasket[Region*Actor] CONTAINS
  [ ("North", "Approvers North")
  ; ("South", "Approvers South")
  ]

SIGNAL approved TO SRC;region;regionBasket

RELATION memberOf[Actor*Region]
ENFORCE draws >: memberOf;regionBasket

RELATION deputyOf[Actor*Actor]
ENFORCE draws >: deputyOf

RULE fourEyes : approvedBy /\ requestedBy |- -V
MEANING "Nobody approves their own purchase request."

RULE notWithRequester : I[VIOL_approved];liesWith[Violation*Actor] /\ SRC;requestedBy |- -V
MEANING "A request that awaits approval never lies with the person who made it."

RELATION isReceived[Request*Request] [PROP]

RULE received : isApproved /\ requestedBy;requestedBy~ |- isReceived
MEANING "The requester confirms that an approved purchase has arrived."
VIOLATION (TXT "Request ", SRC I, TXT " awaits its goods.")
SIGNAL received TO SRC;requestedBy

ENDCONTEXT

FRONTEND Office ON Purchases FOR Employee, Approver

API ActorClaims ON Purchases : I[Actor] BOX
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

INTERFACE Waiting ON Purchases FOR Approver :
  ("_SESSION";PrototypeContext.sessionActiveRoles;liesWith[Violation*PrototypeContext.Role]~
     - "_SESSION";sessionActor;requestedBy~;SRC[VIOL_approved*Request]~)
  ;I[VIOL_approved] cRud BOX <TABLE>
  [ "Request"      : SRC             cRud
  , "Amount"       : SRC;amount      cRud
  , "Requested by" : SRC;requestedBy cRud
  , "Since"        : arose           cRud
  , "Take"         : take            cRUd
  ]

INTERFACE Basket ON Purchases FOR Approver :
  "_SESSION";sessionActor;draws;liesWith[Violation*Actor]~;I[VIOL_approved] cRud BOX <TABLE>
  [ "Request" : SRC        cRud
  , "Amount"  : SRC;amount cRud
  , "Take"    : take       cRUd
  ]

INTERFACE MyApprovals ON Purchases FOR Approver :
  "_SESSION";sessionActor;liesWith[Violation*Actor]~;I[VIOL_approved] cRud BOX <TABLE>
  [ "Request"      : SRC                       cRud
  , "Amount"       : SRC;amount                cRud
  , "Requested by" : SRC;requestedBy           cRud
  , "Give to"      : liesWith[Violation*Actor] cRUd
  ]

INTERFACE MyDeliveries ON Purchases FOR Employee :
  "_SESSION";sessionActor;liesWith[Violation*Actor]~;I[VIOL_received] cRud BOX <TABLE>
  [ "Request" : SRC cRud BOX <TABLE>
      [ "Amount"   : amount     cRud
      , "Received" : isReceived cRUd
      ]
  ]
```

## What it costs

The application keeps an atom for every open violation and decides in every transaction where new work goes.
That takes time, and the time grows with the amount of open work.
The [reference](../reference-material/actors-and-violations.md#what-it-costs) has the measurements.
A script that does not use actors does not pay for them.

## Summary

| you want                                          | you write                                                    |
| ------------------------------------------------- | ------------------------------------------------------------ |
| everyone in the role sees the work                | nothing: this is where a violation lies by default           |
| the person who caused the work does it            | `SIGNAL <rule> TO causer`                                    |
| new work goes straight to a person or a basket    | `SIGNAL <rule> TO <term>`                                    |
| work for a person, without a role                 | `SIGNAL <rule> TO <term>` without `MAINTAINS`, and an interface on `VIOL_<rule>` |
| the application records who did something        | `RECORDS <term>` after a relation to `Actor`                 |
| people take work and pass it on                   | an interface with the fields `take` and `liesWith[Violation*Actor]` |
| several baskets, each for its own group           | atoms of `Actor` as baskets, and pairs in `draws`            |
| a colleague stands in                             | pairs in `draws` between actors                              |
| a rule about who may do what                      | an ordinary invariant                                        |
