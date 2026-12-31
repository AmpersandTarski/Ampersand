---
title: Facts about more than two things
sidebar_label: Product types
---

# Facts about more than two things

A relation in Ampersand links two atoms.
That is enough for a fact such as "order `o1` misses the product `bolts`",
which is the pair (`o1`, `bolts`) in a relation `misses[Order*Product]`.
It is not enough once the shop wants to know more about that fact:
on which day the shortage was noticed, and which employee handles it.
A pair has no properties, so there is nothing to hang the day and the employee on.

A product type gives the fact an atom of its own.
This guide shows how to declare one, what the declaration means, and when a relation is the better choice.
It assumes that you have written a script with relations and rules before,
for instance in the [tutorial](../tutorial-rap4.md).
The exact rules are in the reference, under [the CONCEPT statement](../reference-material/syntax-of-ampersand.md#product-types).

The examples compile with Ampersand v7.0.0 or later.

## The declaration

```text title="shop.adl"
CONTEXT Shop IN ENGLISH

CONCEPT Shortage (order : Order, product : Product) "A product that an order misses."

RELATION noticed[Shortage*Day] [UNI]
MEANING "The day on which a shortage was noticed."
RELATION handler[Shortage*Employee] [UNI]
MEANING "The employee who handles a shortage."
REPRESENT Day TYPE DATE

POPULATION order[Shortage*Order]       CONTAINS [ ("s1", "o1")    ; ("s2", "o1")   ]
POPULATION product[Shortage*Product]   CONTAINS [ ("s1", "bolts") ; ("s2", "nuts") ]
POPULATION handler[Shortage*Employee]  CONTAINS [ ("s1", "Anna") ]

ENDCONTEXT

INTERFACE Shortages ON Shop : "_SESSION";V[SESSION*Shortage] cRud BOX <TABLE>
  [ "Shortage" : I        cRud
  , "Order"    : order    cRud
  , "Product"  : product  cRud
  , "Noticed"  : noticed  cRUd
  , "Handler"  : handler  cRUd
  ]
```

The list between parentheses after `CONCEPT Shortage` names the components of the product type.
Each component has a name and a concept, so `Shortage` has the components `order` and `product`.
A component is a relation: the script uses `order[Shortage*Order]` and `product[Shortage*Product]`
in a population, a term, a rule or an interface, as it uses `noticed` and `handler`.

The declaration says two things about the atoms of `Shortage`.
Every shortage has exactly one order and exactly one product.
And two shortages with the same order and the same product are the same shortage.
So `s1` stands for the pair (`o1`, `bolts`) and `s2` for the pair (`o1`, `nuts`),
and the shop cannot have a second shortage of bolts for order `o1`.

The relations `noticed` and `handler` are properties of a shortage.
They play no part in its identity:
a shortage that gets another handler is still the same shortage.

The interface shows an atom of `Shortage` by its components, as `(o1, bolts)`.

## What the declaration means

The declaration of `Shortage` is a short way to write five statements:

```text
CONCEPT Shortage "A product that an order misses."
RELATION order[Shortage*Order] [UNI,TOT]
RELATION product[Shortage*Product] [UNI,TOT]
IDENT Shortage : Shortage (order, product)
VIEW Shortage : Shortage (TXT "(", order, TXT ", ", product, TXT ")")
```

`UNI` and `TOT` give every shortage exactly one order and one product.
The `IDENT` statement makes two shortages with the same order and product one shortage.
The `VIEW` statement shows a shortage by its components.
A script that already contains these statements keeps working, and may keep them.

The declaration adds one thing that the five statements do not give.
The compiler knows that `Shortage` is a product type,
so the database refuses a second row with the same order and product by itself,
also when two users add the same shortage at the same moment.
A user who adds a shortage that exists already reads "Another Shortage has the same order and product.",
and the transaction does not commit.

## What the compiler refuses

A population that breaks the meaning of the declaration does not compile.
Suppose the script also contains the atom `s3`, with the same order and product as `s1`:

```text
POPULATION order[Shortage*Order]     CONTAINS [ ("s3", "o1") ]
POPULATION product[Shortage*Product] CONTAINS [ ("s3", "bolts") ]
```

The compiler reports two violations of the identity of `Shortage`, the pairs (`s1`, `s3`) and (`s3`, `s1`).
A shortage with an order and no product violates the property `TOT` of `product`,
and a shortage with two orders violates the property `UNI` of `order`.
The application refuses a transaction that leaves the data in one of these states, for the same reasons.

## A component or a property

The components decide when two atoms are the same.
A bank transfer shows the choice:

```text
CONCEPT Transfer (from : Account, to : Account, day : Day) "A transfer of money between two accounts on one day."
RELATION amount[Transfer*Amount] [UNI]
```

Two components, `from` and `to`, have the same concept.
Their names tell them apart, which is why a component has a name.

The amount is a property here.
So two transfers from the same account to the same account on the same day are one transfer, whatever the amount.
A bank that allows several transfers between two accounts on one day does not want that.
It makes the amount a component too, or it gives a transfer a component that differs per transfer, such as a sequence number.

A product type may be a component of another product type:

```text
CONCEPT Delivery (shortage : Shortage, day : Day) "A delivery that resolves a shortage on a day."
```

## A relation or a product type

A relation remains the way to state a fact about two things.
`misses[Order*Product]` is shorter than the product type `Shortage`, and it says the same as long as nobody asks more about a shortage.
A product type fits in two situations:

- the fact is about two things and has properties of its own, such as the day and the handler of a shortage;
- the fact is about three or more things, such as a transfer from one account to another on a day.

A concept whose atoms are not determined by their relations is an ordinary concept.
Two purchase requests by the same employee for the same amount are two requests,
so `Request` is declared without components, and its relations `requestedBy` and `amount` are ordinary relations.

## The violations of a rule

A violation of a rule is a pair of atoms, and an application has things to say about it:
who caused it, who resolves it, and when it arose.
For that reason a process rule, which is a rule that a role maintains or that has a statement `SIGNAL` with a term, has a product type of its own, of which the atoms are the violations of that rule.
For such a rule with the name `approved` and the signature `[Request*Request]` the script contains, without stating it:

```text
CONCEPT VIOL_approved (SRC : Request, TGT : Request)
CLASSIFY VIOL_approved ISA Violation
```

The component `SRC` gives the left atom of a violation and `TGT` the right atom.
A script uses them like the components of any product type.
The interface below lists the requests that violate the rule `approved`:

```text
INTERFACE Unapproved ON Purchases : "_SESSION";V[SESSION*VIOL_approved] cRud BOX <TABLE>
  [ "Request" : SRC             cRud
  , "Amount"  : SRC;amount      cRud
  ]
```

The statement [`SIGNAL`](../reference-material/syntax-of-ampersand.md#signal) uses the violation type of a rule
to say with whom its violations lie.
