---
title: examples
id: examples
description: Examples of Ampersand programs and fragments
---

# Examples

This page is a collection of small examples, each about one construct of the language Ampersand.
Every complete script on this page compiles with the current release of the compiler.
To see a script work, save it in an empty folder and run it as [Deploying your prototype](./guides/deploying-your-prototype.md) shows, with the name of your file instead of `hello.adl`.
What a section with a complete script says you see, was seen in a prototype made that way.
The Login example is older: its script uses templates that no longer exist.

## Example: Multiple files
This example illustrates how an Ampersand specification can consist of multiple files.

In this example, we have two files. File `foo.adl` contains the following text:
```Ampersand title="foo.adl"
CONTEXT MultifileDemo
INCLUDE "bar.adl"
RELATION r[A*B]
RULE r |- s
ENDCONTEXT
```
and file `bar.adl` contains:
```Ampersand title="bar.adl"
CONTEXT MultifileDemo
RELATION s[A*B]
ENDCONTEXT
```
Without the `INCLUDE` statement, file `foo.adl` does not compile because relation `s` is undefined.
The `INCLUDE` statement causes all definitions of `bar.adl` to be included in the context of `foo.adl`, so this example compiles without errors.
The two files together form one context, with one database.

## Example: Several contexts
A specification can also consist of several contexts, each with a database of its own, or with several contexts on one database.
One context then includes another with the statement `CONTEXT A INCLUDES B`, and refers to its relations and concepts with a prefix, as in `Registry.Person`.
The guide [Several information systems that use each other](./guides/systems-of-contexts.md) works out an example of a permit system that uses a population register, and an example of a data migration.

## Example: Client {#interfaces-example-client}

This example illustrates the structure of [interfaces in Ampersand](reference-material/syntax-of-ampersand#the-interface-statement)

### A Client interface

Suppose we have a delivery-hub that distributes orders over vendors and registers the subsequent deliveries. Let us define an interface for clients, to allow clients to change their name and address and display their orders.
The script `deliveryhub.adl` has one client, Peter, with three orders.

```ampersand title="deliveryhub.adl"
CONTEXT DeliveryHub IN ENGLISH

RELATION clientName[Client*Name] [UNI]
RELATION clientAddress[Client*Street] [UNI]
RELATION clientCity[Client*City] [UNI]
RELATION orderedBy[Order*Client] [UNI,TOT]
RELATION orderedAt[Order*Vendor] [UNI]
RELATION orderOf[Order*Product]
RELATION orderAccepted[Order*Vendor] [UNI]
RELATION orderReceived[Order*Client] [UNI]

POPULATION clientName[Client*Name] CONTAINS [ ("c1", "Peter") ]
POPULATION clientAddress[Client*Street] CONTAINS [ ("c1", "Main Street 1") ]
POPULATION clientCity[Client*City] CONTAINS [ ("c1", "Utrecht") ]
POPULATION orderedBy[Order*Client] CONTAINS
  [ ("o1", "c1"), ("o2", "c1"), ("o3", "c1") ]
POPULATION orderedAt[Order*Vendor] CONTAINS
  [ ("o1", "Bakery"), ("o2", "Bakery"), ("o3", "Grocer") ]
POPULATION orderOf[Order*Product] CONTAINS
  [ ("o1", "bread"), ("o2", "cake"), ("o3", "apples") ]
POPULATION orderAccepted[Order*Vendor] CONTAINS
  [ ("o1", "Bakery"), ("o2", "Bakery") ]
POPULATION orderReceived[Order*Client] CONTAINS
  [ ("o1", "c1") ]

ENDCONTEXT

INTERFACE Clients ON DeliveryHub : "_SESSION";V[SESSION*Client] cRud BOX <TABLE>
  [ "Client" : I cRud
  , "Name" : clientName cRud
  ]

INTERFACE ClientInfo ON DeliveryHub FOR Client, Vendor : I[Client]
BOX [ "Name" : clientName
    , "Street" : clientAddress
    , "City" : clientCity
    , "All orders" : orderedBy~
      BOX [ vendor :orderedAt
          , product : orderOf
          ]
    , "Orders to be accepted by provider" : orderedBy~ - V;orderAccepted~
    , "Orders pending delivery" : orderedBy~ /\ (V;orderAccepted~ - orderReceived~)
    , "Received orders" : orderReceived~
    ]
```

The interface `Clients` lists the client `c1`, whose name is Peter, and the three dots next to `c1` lead to the interface `ClientInfo`.
`ClientInfo` shows his name, street and city, and all three orders with their vendor and product.
Order o3 is to be accepted by its provider, because no vendor accepted it yet.
Order o2 is pending delivery, because the bakery accepted it and Peter did not receive it yet.
Order o1 is received.

### Structure

The interface `ClientInfo` has a **header**, which is its first line:

```text
INTERFACE ClientInfo ON DeliveryHub FOR Client, Vendor : I[Client]
```

The word `ClientInfo` is the **name** of this interface. This name identifies the interface, so it must be unique among the interfaces on a context.

The part `ON DeliveryHub` puts the interface on the back-end of the context `DeliveryHub`, and the interface is shown only to users with roles `Client` or `Vendor`. That is indicated by the restriction `FOR Client, Vendor`. Without that restriction, the interface is available for every user in any role.

The term to the right of the colon \(`:`\) symbol is called the **interface term**. An interface is called from an atom which must be in the domain of this term. For example, `c1`, whose name is Peter, is a `Client`. As `c1` is an element of the domain of `I[Client]`, the interface can be called from that atom.

The same term, `I[Client]`, is also used as **box term** for the box that follows the header. For every element in the codomain of the box term, a container \(in HTML: `<div>`\) will be drawn on the user screen. That box serves as a subinterface, which is called with precisely one atom. With `I[Client]` as box term, the codomain will contain just one atom, which is precisely the atom from which the interface was called.

In this example, the outermost box contains seven **box items** and the innermost box two. Each box item has a label and an term. For example the box item `"Name" : clientName` has `"Name"` as its label and `clientName` as term. The atom `a` from which the box was called is used to select the pairs \(`a`,`x`\) from the term. All `x`-es for which \(`a`,`x`\) is in `clientName` will be displayed. Supposing that the relation `clientName` associates only one name to a client, this specific box item displays just one name. However, in the fifth box item, the term `orderedBy~ - V; orderAccepted~` may contain an arbitrary number of orders to be accepted by provider, all of which are shown.

---

## Example: Login {#interfaces-example-login}

:::caution Outdated example
This Login example is shown for illustration only and is scheduled to be redone. Its code still uses the deprecated interface templates `<HROWS>`, `<HCOLS>`, `<ROWS>` and `<ROWSNL>`. In current Ampersand these are replaced by `BOX <FORM ...>` (was `ROWS`/`HROWS`) and `BOX <TABLE ...>` (was `COLS`/`HCOLS`); see the [interface templates reference](reference-material/syntax-of-ampersand#interface-templates).
:::

This example defines a login/logout interface,  
because it is familiar. We show this example to demonstrate how to get different interface structures under varying conditions.

## Preliminaries

The compiler uses templates to adapt an interface to specific needs regarding its HTML structure. Please read the [documentation of templates](reference-material/syntax-of-ampersand#layout-of-user-interfaces) first for details.

To link system activities to a person or organisation, we use the notion of `Account`. To log in means to associate a session with the `Account` of the user. This association is made in the relation `sessionAccount`. To log out means to break that link, i.e. to remove the session/account pair from relation `sessionAccount`. When logging in, it is customary that the user identifies herself. In this example we do this with a `UserID` and `Password`.

A `UserId` is used to identify the user by a unique name. In this way, the \(system generated\) key of the user in the database is kept within the database.

To make it more difficult to use an other person's `Account`, the system registers passwords. A `Password` is a string of characters known to the user only. For this reason, the login interface must not expose the password while the user is typing it.

To isolate a data space for one specific user, we use the notion of session. A `SESSION` corresponds with the notion of session as used in browsers. Ampersand links the session called `'_SESSION'` to the current browser session, which results in the behaviour one would expect of a browser session.

## How the interface works

A login interface allows a user to log in and log out of the system. Here is what it looks like in a browser:

![login interface in browser](./assets/ssh1.png)

Wonder what the 25al1rdkdfvmapkkqvuf5sroc5 means? Well this is the session number of the actual browser session. It is the value for which the atom

`"_SESSION"`

stands in your script.

When you type your name, it shows up in the field Userid, but when you type in the password it is obscured by dots

\(

as we would expect

\)

:

![passwd remains invisible](./assets/ssh2.png)

When we then type

`<enter>`

, the login functionality disappears and the logout functionality appears:

![interface swap](./assets/ssh3.png)

When you click the checkbox, you have logged out and will return to the first screen

## What the Ampersand code looks like

To understand how it all works, let us discuss the code for this interface:

```text
INTERFACE Login : '_SESSION'[SESSION] cRud BOX <HROWS>
   [ "Login": I - sessionAccount;sessionAccount~ cRud BOX <HCOLS>
      [ "Userid"   : loginUserid cRUd
      , "Password": loginPassword crUd -- crUd is needed for Passwords
      ]
   , "Logout": I /\ sessionAccount;sessionAccount~ cRud BOX <ROWSNL>
      [ "Logout": I cRud BOX <HCOLS>
         [ "Logout?": logoutRequest cRUd
         , "UserID": sessionUserid cRud
         ]
      ]
   ]
```

If you analyse this code, notice the nested structure of `BOX`-es. The interface is a box on the top level with two sub-boxes labeled `"Login"` and `"Logout"`.

The top-level box has `"_SESSION"[SESSION]` as its box-term. What you must remember is that the every atom of the codomain of that term causes one contain \(HTML: `<div>`\). In this example, the codomain of `"_SESSION"[SESSION]` is just one atom, which is the session identifier. That is shown in the title of the outmost box in the browser.

### Selectively showing subboxes by `<HROWS>`

We would expect to see two subboxes, one labeled `"Login"` and another labeled `"Logout"`. However, the outmost box was annotated with `<HROWS>`. The `H` stands for hidden. It means that empty subboxes will be hidden from the user. Now look at the box-terms of the `"Login"`- and `"Logout"` subboxes. Which elements are in the codomain of the box-term of the `"Login"` subbox? It says: "All sessions without an account associated with it". Since there is only one session \(i.e. the browser-session\) this comes down to "the current session, provided there is no account associated with it." So if nobody is logged in in the current browser session, the session atom is the only atom. Otherwise there is no atom and the `"Login"` subbox is not shown. Similarly, which elements are there to make the the `"Logout"` subbox appear? That box-term shows all sessions associated with an account. Which would be the account of the current session, provided someone is logged in.

That explains why the `"Login"` subbox is shown when nobody is logged in and the `"Logout"` subbox is shown when someone is logged in.

So let us do the following experiment: change the

`<HROWS>`

annotation to

`<ROWS>`

. Then we will see both boxes:

![without hiding](./assets/ssh4.png)

Notice that both subboxes have the

`H`

in their annotations, so in the screeshot above the

`"Logout"`

subbox remains empty. However, when logged in, the other subbox remains empty:

![without hiding](./assets/ssh5.png)

## Example: Person {#example-interface-structure}

To understand the structure of an interface (keyword: `INTERFACE`), this section introduces a small example of a user interface, which shows the name, status, e-mail and co-workers of a person called "J. Lovell".

![The interface Person for J. Lovell: name, e-mail and three co-workers](./assets/person-lovell.png)

The specification of this user interface is the interface `Person` at the end of the script `staff.adl`:

```ampersand title="staff.adl"
CONTEXT Staff IN ENGLISH

RELATION personName[Person*PersonName] [UNI]
RELATION personStatus[Person*PersonStatus] [UNI]
RELATION personEmail[Person*Email] [UNI,TOT]
RELATION workswith[Person*Person]

POPULATION personName[Person*PersonName] CONTAINS
  [ ("J. Lovell", "J. Lovell"), ("F. Haise", "F. Haise")
  , ("J. Swigert", "J. Swigert"), ("K. Mattingly", "K. Mattingly")
  ]
POPULATION personStatus[Person*PersonStatus] CONTAINS
  [ ("F. Haise", "active") ]
POPULATION personEmail[Person*Email] CONTAINS
  [ ("J. Lovell", "j.lovell@example.com")
  , ("F. Haise", "f.haise@example.com")
  , ("J. Swigert", "j.swigert@example.com")
  , ("K. Mattingly", "k.mattingly@example.com")
  ]
POPULATION workswith[Person*Person] CONTAINS
  [ ("J. Lovell", "F. Haise"), ("J. Lovell", "J. Swigert"), ("J. Lovell", "K. Mattingly") ]

ENDCONTEXT

INTERFACE People ON Staff : "_SESSION";V[SESSION*Person] cRud BOX <TABLE>
  [ "Person" : I cRud
  , "Name" : personName cRud
  ]

INTERFACE Person ON Staff : I[Person]
BOX
  [ "Name"       : personName
  , "Status"     : personStatus
  , "Email"      : personEmail
  , "Works with" : workswith
  ]
```

The interface `People` lists the four persons, and the three dots next to a person lead to the interface `Person`.
To understand the interface `Person`, take notice of:

1. The name of this interface is `Person`. This name immediately follows the keyword `INTERFACE`.
2. The term following the colon, `I[Person]`, is the interface term of this interface.
3. The interface can be applied to any atom from the _domain of the interface term_. So this particular interface is applicable to any atom of type `Person`. In the screenshot, it applies to `"J. Lovell"`.
4. The labels "Name", "Status", "Email", and "Works with" correspond to field names in the user interface.
5. Each term at the right of a field name specifies which data is presented in the field. For this reason it is called the _field term_ for that field. Field name and field term are separated by a colon.
6. Of all pairs `<"J. Lovell", x>` from the field term, the field displays the right atom `x`. A field term always works on one specific atom on the left, which is `"J. Lovell"` in this example.
7. Field terms are subject to type checking. The relations of the script give every field term its type: the source concept of each, `Person`, matches the target concept of the interface term.

8. Looking at the screenshot, we can tell that `"J. Lovell"` has one personName (which is `"J. Lovell"`), it has no personStatus, one personEmail and three persons to work with in `RELATION workswith`.

## Example: tabs {#interface-introductory-example}

The interface `Overview` of the [tutorial](./tutorial-rap4.md#your-tool) shows students, courses and modules on three tabs.
The script `enrollment.adl` in the section [Your tool](./tutorial-rap4.md#your-tool) of the tutorial declares the relations and the population that this interface needs, and the tutorial runs it step by step.

```text
INTERFACE Overview ON Enrollment : "_SESSION"[SESSION]         cRud
BOX <TABS>
     [ Students : V[SESSION*Student]             cRuD
       BOX <TABLE>
                [ "Student" : I[Student]         cRud
                , "Enrolled for" : isEnrolledFor cRUD
                , "Course" : takes CRUD
                ]
     , Course : V[SESSION*Course]                cRuD
       BOX <TABLE>
                [ "Course" : I                   cRud
                , "Modules" : isPartOf~          CRUD
                ]
     , Modules : V[SESSION*Module]               cRud
       BOX <TABLE>
                [ "Modules" : I                  cRuD
                , "Course" : isPartOf            cRUd
                , "Students" : isEnrolledFor~    CRUD
                ]
     ]
```

This interface specifies three tabs. One shows students, one shows courses and one shows modules. This is what it looks like when run in a browser:

![The interface Overview of the tutorial, with the tab Students open](./assets/enrollment-overview.png)

Notice the following features:

1. The structure of an interface is hierarchical. It consists of boxes within a box. This is because a field term may be followed by a `BOX` with a list of subinterfaces. Without it, it is just a field term.
2. When a field term is followed by a `BOX`, every atom in the _codomain of the field term_ is displayed in a box of its own on the screen. That box behaves like an interface with the field term serving as interface term of that subinterface.
3. By this mechanism, the hierarchical structure of the entire interface translates directly to the hierarchical structure of the web-page in which it is displayed.
4. The source concept of a field term must match with the target concept of the field term outside the box.
5. The target concept of a field term that has a box, must match with the source concepts of each field inside that box.

## Example: a rule that people maintain {#example-process-rule}

A rule that the database satisfies at all times is an invariant, and the prototype refuses every change that would violate it.
A rule that a role maintains may be violated for a while; the prototype shows each violation as work to do,
to the person who caused it or, if nobody in that role caused it, to everyone in that role.
In the script `library.adl`, the librarian sees to it that whoever borrows a book has a library card.

```ampersand title="library.adl"
CONTEXT Library IN ENGLISH

RELATION borrowedBy[Book*Person] [UNI]
MEANING "A book is borrowed by a person."
RELATION card[Person*Card] [UNI]
MEANING "A person has a library card."

RULE hasCard : borrowedBy |- borrowedBy;card;card~
MEANING "Whoever borrows a book has a library card."
VIOLATION (SRC I, TXT " is borrowed by ", TGT I, TXT ", who has no library card.")
ROLE Librarian MAINTAINS hasCard

POPULATION card[Person*Card] CONTAINS [ ("Ann", "card-17") ]
POPULATION borrowedBy[Book*Person] CONTAINS
  [ ("Emma", "Ann"), ("Dune", "Bob") ]

ENDCONTEXT

INTERFACE Loans ON Library FOR Librarian : "_SESSION";V[SESSION*Book] cRud BOX <TABLE>
  [ "Book" : I cRud
  , "Borrowed by" : borrowedBy cRUd
  ]

INTERFACE Cards ON Library : "_SESSION";V[SESSION*Person] cRud BOX <TABLE>
  [ "Person" : I cRud
  , "Card" : card cRUd
  ]
```

The term `borrowedBy;card;card~` pairs a book with its borrower if the borrower has a card,
so the rule `hasCard` says that every loan is a loan to someone with a card.
The statement `ROLE Librarian MAINTAINS hasCard` gives the rule to the librarian,
and `VIOLATION` turns each violation into a sentence for that role.
The interface `Loans` is `FOR Librarian`, so a librarian can change loans.
The violation of Dune comes from the initial population, so nobody caused it,
and it lies in the work basket of the rule `hasCard`, which every librarian sees.
A loan that a librarian enters later lies with that librarian alone;
the guide [Who gets which work](./guides/actors-and-work-baskets.md) explains how.
That guide describes a design that Ampersand does not implement yet;
until then, every librarian sees every violation of `hasCard`.

In the prototype, the menu behind the three dots at the top right has **Roles**, where you choose **Librarian**.
The page `http://localhost:8080/signals` then lists one violation of the rule `hasCard`, and opened it reads:

![The page signals with the violation of hasCard: Dune is borrowed by Bob, who has no library card.](./assets/library-signals.png)

When Bob gets a card in the interface **Cards**, the violation disappears.

## Example: a rule that the computer maintains {#example-enforce}

Some rules are kept by the computer.
`ENFORCE` makes the prototype change a relation itself, so that the rule holds after every change a user makes.
In the script `family.adl`, the grandparents follow from the parents.

```ampersand title="family.adl"
CONTEXT Family IN ENGLISH

RELATION parent[Person*Person]
MEANING "A person is a parent of a person."
RELATION grandparent[Person*Person]
MEANING "A person is a grandparent of a person."

ENFORCE grandparent := parent;parent

POPULATION parent[Person*Person] CONTAINS
  [ ("Ann", "Bob"), ("Bob", "Carl") ]

ENDCONTEXT

INTERFACE Family ON Family : "_SESSION";V[SESSION*Person] cRud BOX <TABLE>
  [ "Person" : I cRud
  , "Parent of" : parent CRUd
  , "Grandparent of" : grandparent cRud
  ]
```

The statement `ENFORCE grandparent := parent;parent` keeps `grandparent` equal to the composition `parent;parent`: a parent of a parent is a grandparent.
The population has no grandparents, yet after the installation the interface `Family` shows Ann as grandparent of Carl.
Add Dirk as a child of Carl, and Bob becomes grandparent of Dirk; remove Dirk, and that pair is gone as well.
The interface lets a user change `parent` and only read `grandparent` (`cRud`), because the computer maintains it.
With `>:` instead of `:=`, the computer keeps `grandparent` a superset of `parent;parent`, so it only adds pairs;
[the ENFORCE statement](./reference-material/syntax-of-ampersand.md#the-enforce-statement) lists the variants.
