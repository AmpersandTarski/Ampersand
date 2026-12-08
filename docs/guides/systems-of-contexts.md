---
title: Several information systems that use each other
sidebar_label: Systems of contexts
---

# Several information systems that use each other

One Ampersand script describes one information system: a context,
with one database and one application.
Many real situations involve more than one system.
A municipality that issues permits looks up its applicants in a population register that another organisation keeps.
A new version of a system has to take over the data of the version it replaces.
In both situations each system has its own database and its own rules,
and one system uses what the other one stores.

Ampersand lets you describe such a situation in one specification.
A context can include another context,
and it then sees everything that the other context declares and stores.
This guide shows how that works, from the names in the scripts to the containers that run the system,
with an example that you can run.
It assumes that you have written a script with relations and rules before,
for instance in the [tutorial](../tutorial-rap4.md).
The exact rules are in the reference,
under [Systems of contexts](../reference-material/syntax-of-ampersand.md#systems-of-contexts).

## Two contexts

The example has a population register and a permit system.
The register is a script of its own, `registry.adl`.
It knows nothing of permits.

```text title="registry.adl"
CONTEXT Registry IN ENGLISH

RELATION name[Person*Name] [UNI,TOT]
RELATION address[Person*Address] [UNI]

POPULATION name[Person*Name] CONTAINS
  [ ("p1", "Peter")
  ; ("p2", "Melissa")
  ]
POPULATION address[Person*Address] CONTAINS
  [ ("p1", "Main Street 1")
  ]

ENDCONTEXT

INTERFACE Persons ON Registry : "_SESSION";V[SESSION*Person] cRud BOX
  [ "name" : name cRUd
  , "address" : address cRUd
  ]

```

The permit system is a second script, `permits.adl`.
Every permit has an applicant, and an applicant is a person in the register.

```text title="permits.adl"
CONTEXT Permits INCLUDES Registry FROM "registry.adl"

CONTEXT Permits IN ENGLISH

RELATION applicant[Permit*Registry.Person] [UNI,TOT]
RELATION address[Permit*Address] [UNI]

POPULATION applicant[Permit*Registry.Person] CONTAINS
  [ ("permit1", "p1")
  ; ("permit2", "p2")
  ]
POPULATION address[Permit*Address] CONTAINS
  [ ("permit1", "Harbour Road 12")
  ]

RULE located : applicant |- applicant;Registry.address;Registry.address~
MEANING "Every applicant has a home address in the register."
ROLE Clerk MAINTAINS located

ENDCONTEXT

INTERFACE Permits ON Permits FOR Clerk : "_SESSION";V[SESSION*Permit] cRud BOX
  [ "applicant" : applicant;Registry.name cRud
  , "site" : address cRUd
  , "home address" : applicant;Registry.address cRud
  ]

```

The first line is new.
`CONTEXT Permits INCLUDES Registry FROM "registry.adl"` says that the context `Permits` includes the context `Registry`, which is to be found in the file `registry.adl`.
The statement stands outside the block `CONTEXT … ENDCONTEXT`,
because it says something about two contexts.

From that line on, the script of `Permits` can use what `Registry` declares.
It does so by writing the name of the included context in front, with a dot:
`Registry.Person` is the concept `Person` of the register,
and `Registry.address` is the relation that gives a person a home address.
We call `Registry.` a prefix.

## Names with dots

Both scripts have a relation called `address`, and both have a concept called `Address`.
They mean different things.
In the register, an address is where a person lives.
In the permit system, it is the site that a permit is about.
The two authors chose their names independently, as authors of two systems do.

The prefix keeps the two apart.
`address` in the script of `Permits` is the relation of `Permits`,
and `Registry.address` is the relation of the register.
The compiler reads a name with dots from the left.
If the part before the first dot is the name of a context that your context includes,
the rest of the name denotes a thing of that context.
Every other name belongs to the context in which you write it.

That has a consequence which is easy to overlook.
If you write `Person` in the script of `Permits`, you get a new concept of `Permits`,
which has nothing to do with the persons of the register.
The compiler then reports that the two do not fit:

```text
Cannot match the signatures on the left and right of the composition.
  The target of applicant, which is Person, should be equal to (or share a concept with)
  the source of Registry.name, which is Registry.Person.
```

A misspelled name behind a prefix is reported as well,
because the compiler knows what the included context declares:

```text
The name Registry.Persn does not denote a concept.
      The context Registry has no concept Persn.
```

A statement that declares a thing declares it in its own context,
so the name that `RELATION`, `RULE`, `CONCEPT`, `IDENT`, `VIEW`, `PATTERN`, `ENFORCE` or `INTERFACE` declares holds no dot.
The compiler refuses `RELATION Registry.phone[Registry.Person*Phone]` in the permit system
and says to write `RELATION phone`.
A prefix that is the name of the context itself refers to that context:
`Permits.applicant` in the script of `Permits` is the relation `applicant`,
and the compiler warns that the prefix is superfluous.

A dot has this meaning only, so a prefix that names neither an included context nor the context itself refers to nothing.
`fees.Payment` in the permit system, which includes no context called `fees`, is an error:

```text
The name fees.Payment refers to a context fees, which Permits does not include.
      A dot separates the name of an included context from the name of a thing in that context.
      Write Payment for a thing of Permits, or include the context you mean.
```

A few names never get a prefix.
The names of roles stay as they are in every context.
A role is a function of a person in an organisation,
so the clerk of the permit system is the same clerk when a rule of the register asks for one.
The concept `SESSION` and the names that start with `PrototypeContext.` or `FormalAmpersand.` belong to Ampersand itself.

## More than two contexts

A context can include several contexts, and an included context can include others.

```text no-check
CONTEXT Permits INCLUDES Registry FROM "registry.adl", Towns FROM "towns.adl"
```

Three things are worth knowing when a system grows.

A context sees the data of every context it reaches, also in two steps.
If the register includes a context `Towns`, the permit system sees the towns,
because a relation of the register refers to them.

A prefix is the name of a context that your own context includes.
To write `Towns.Town` in the script of `Permits`, you state that `Permits` includes `Towns`.
That costs one line and no extra database:
it is the same context `Towns` that the register includes.

A context that two contexts include is still one context.
If the register and a system for shops both include `Towns`,
the town in which a person lives and the town of a shop are atoms of the same concept,
in the same database.

Inclusion has no cycles.
A context cannot include itself, directly or by way of another context.
That is what makes it possible to deploy a context without the contexts that include it.

## Two contexts with the same name

Sometimes two included contexts carry the same name.
The usual case is a migration: the existing system and the desired system are two versions of one context.
The prefix would then not tell which one you mean, so the compiler asks for an alias.

```text no-check
CONTEXT Migration INCLUDES Kurk FROM "existing.adl" AS old,
                           Kurk FROM "desired.adl" AS new
```

An alias is a second name for an included context.
In the script of `Migration`, `old.r` is the relation `r` of the existing system and `new.r` is the relation `r` of the desired system.
You can give an alias to any included context, for instance to shorten a long name.

The two versions need two databases.
Without `NAMED` the compiler numbers them in the order of the statement, `Kurk_1` and `Kurk_2`.
With `NAMED` you choose the names: `Kurk FROM "desired.adl" AS new NAMED Kurk2026`.

## `INCLUDE` and `INCLUDES`

You may know the statement `INCLUDE "file.adl"`.
It brings in the text of a file, which becomes part of your own context:
its names are names of your context, without a prefix, and its data lands in your own database.
`CONTEXT A INCLUDES B` leaves `B` what it is: a context with its names, its rules and its database,
which `A` can see.
So, `INCLUDE` spreads one context over several files, and `INCLUDES` relates contexts.

If `registry.adl` brings in a file `people.adl` with `INCLUDE`,
the permit system that includes `Registry` sees the declarations of both files,
with the prefix `Registry.`.

## Checking the system

You compile the system as you compile any script.

```bash
ampersand check permits.adl
```

The compiler reads `permits.adl`, finds the inclusion, and reads `registry.adl` too.
It checks the types across both contexts.
The register can still be compiled by itself with `ampersand check registry.adl`,
and the result is the same as before: being included changes nothing for the included context.

## Exporting the system

`ampersand export` writes the compiled system back as script text.

```bash
ampersand export permits.adl
```

The file `export.adl` holds both contexts, each in a block of its own,
preceded by the statement that says which context includes which.
Each context declares its own things without a prefix, as its script does.

```text
CONTEXT Permits INCLUDES Registry
CONTEXT Permits  IN ENGLISH REST
RULE located  : applicant[Permit*Registry.Person] |- applicant[Permit*Registry.Person];Registry.address[Registry.Person*Registry.Address];Registry.address[Registry.Person*Registry.Address]~
MEANING IN ENGLISH MARKDOWN
{+
Every applicant has a home address in the register.
+}
RELATION address[Permit*Address]  [UNI]
RELATION applicant[Permit*Registry.Person]  [UNI, TOT]
ROLE Clerk MAINTAINS located
POPULATION applicant[Permit*Registry.Person] CONTAINS [( "permit1" , "p1" )
                                                      ,( "permit2" , "p2" )]
POPULATION address[Permit*Address] CONTAINS [( "permit1" , "Harbour Road 12" )]
ENDCONTEXT
INTERFACE  Permits  ON Permits FOR Clerk : "_SESSION"[SESSION];V [SESSION*Permit] cRud
BOX   <FORM>  ["applicant": applicant[Permit*Registry.Person];Registry.name[Registry.Person*Registry.Name] cRud
               ,"site": address[Permit*Address] cRUd
               ,"home address": applicant[Permit*Registry.Person];Registry.address[Registry.Person*Registry.Address] cRud
               ]
CONTEXT Registry  IN ENGLISH REST
RELATION address[Person*Address]  [UNI]
RELATION name[Person*Name]  [UNI, TOT]
POPULATION name[Person*Name] CONTAINS [( "p1" , "Peter" )
                                      ,( "p2" , "Melissa" )]
POPULATION address[Person*Address] CONTAINS [( "p1" , "Main Street 1" )]
ENDCONTEXT
```

The compiler reads this file as the system it compiled.
A population, a classification, a purpose, an `ENFORCE` or a `ROLE ... MAINTAINS` stays in the context that wrote it,
so `ampersand check --context Registry export.adl` gives the register as before.
A system with two contexts of one name, such as `old` and `new` in a migration, is exported as a file per context,
`export.adl` for the compiled context and `export.old.adl` and `export.new.adl` beside it.

The export holds what the compiled system holds.
The interfaces of a context on a database of its own are not in it,
and the pairs that two contexts both write for one relation are written together, with the context that declares the relation.

## Interfaces on a context

An interface stands outside every `CONTEXT` block, and the word `ON` names the context it runs on.
In the example, `INTERFACE Persons ON Registry` runs on the register,
and `INTERFACE Permits ON Permits FOR Clerk` runs on the permit system, for clerks.
The names in an interface are read as in the context after `ON`.
In the interface `Permits`, `applicant` is the relation of the permits and `Registry.name` the relation of the register,
so the field "home address" shows data of the register in the permit system.

An interface does not travel along an inclusion.
`Permits` includes `Registry`, and yet the interface `Persons` is no part of the permit system:
it runs on the register.
A permit system that needs a list of persons gets an interface of its own, `ON Permits`,
and a `LINKTO INTERFACE Registry.Persons` is refused.
The reference on [interfaces](../reference-material/interfaces.md#syntax-of-interface-statements) also describes the long form,
in which one declaration runs on several contexts.

## One context, one database

By default every context has a database of its own and an application of its own.
Each fact is stored once, in the database of the context that declares it.

![The permits application has all rights on its own database and reads the database of the register; the registry application only knows its own database](../assets/systems-of-contexts.svg)

The pairs of `applicant` are in the database of the permits,
and the pairs of `Registry.address` are in the database of the register.
The term `applicant;Registry.address` therefore reads two databases.
You do not have to arrange that: the compiler generates it.

Every application logs in on the database server as a user of its own.
The permits application has every right on the database of the permits, and it may read the database of the register.
It cannot change the register, unless your script lets it write there, as a later section describes.

## A rule about somebody else's data

The rule `located` says that every applicant has a home address in the register.
It is a rule of `Permits`, and it depends on a relation of `Registry`.

Person `p2` has no address in the register, so permit `permit2` violates the rule.
The script assigns the rule to the role `Clerk`, so the violation is a signal:
a clerk sees it and has to do something about it.

There is a reason why this rule is not an invariant.
An invariant is a rule that an application keeps satisfied by refusing every change that violates it.
The permits application can refuse a change of its own data.
It cannot refuse a change in the register:
somebody at the register can remove the address of an applicant,
and the register does not know that `Permits` has a rule about it.
So, a rule that depends on data of another context is a rule for a role,
which signals its violations.

The opposite direction is safe.
The rules of the register hold in the register, whoever includes it.
The permit system can rely on them: every person it sees has a name,
because the register requires that.

## When a context writes in another database

A context reads the databases of the contexts it reaches.
It writes in the database of an included context in three cases.

- An `ENFORCE` rule of your context on a relation of the other context adds pairs to that relation.
  The migration further on does so with `ENFORCE copy : new.r >: old.r - copyR`.
- A `CLASSIFY` statement whose generic concept belongs to the other context adds atoms to that concept,
  as `CLASSIFY old.A ISA new.A` does in the migration.
- An interface of your context whose CRUD rights allow it to change a relation or a concept of the other context.

In these cases the database user of your application may also insert, update and delete in the other database.
Everything else stays with its owner.
A `REPRESENT` statement belongs in the context that declares the concept, and the compiler refuses it in another context.

## Two contexts on one database

A database of its own suits the register: another organisation keeps it,
and the permit system only looks in.
Sometimes the included context is a part of your own system,
such as a module that you keep in a script of its own to give its names a prefix.
A database per module then costs more than it brings.
Every term that combines the two reads two databases,
and a relation from your context to a concept of the module gets a table of its own,
where it would have been a column in the table of that concept.

The word `NAMED` names the database of a context.
Contexts with the same database name land on one database.

```text no-check
CONTEXT School INCLUDES Library FROM "library.adl" NAMED School
```

The library lands on the database `School`, where the school already is.
You can also name the database after the included context, or give both contexts a name of your own.

```text no-check
CONTEXT School NAMED Library INCLUDES Library FROM "library.adl"
CONTEXT School NAMED Campus INCLUDES Library FROM "library.adl" NAMED Campus
```

In all three cases the two contexts land on one database, and the tables are laid out as in a single context.
A relation `readingList[Library.Book*Pupil] [UNI]` of the school becomes a column in the table of the books,
and `CLASSIFY Pupil ISA Library.Member` puts pupils and members in one table.

One database has one back-end: the application of the context which includes the other contexts on it.
Here that is the school.
It installs the database with the tables of both contexts, and it guards the rules of both.
An interface runs on the back-end of its context, so the interfaces of the library run on the back-end of the school as well,
under their prefix, such as `Library.Books`.
`NAMED` names that back-end, with its database.

The compiler refuses a database name that cannot be installed: a context that is given two names,
two contexts on one database without a context that includes both,
and two databases that read each other.
A context that reads the shared database also includes the context that installs it, the school here,
because that context gives the tables their names.
The messages are in the table at the end of this guide.

## Front-ends

Every back-end comes with a front-end that shows all its interfaces.
An organisation may want more than one entrance to a back-end,
such as a desk for its clerks and a counter for citizens, each with its own address and its own screens.
The statement `FRONTEND` describes such an entrance.

```text
FRONTEND Desk ON Permits FOR Clerk
```

The front-end `Desk` talks to the back-end of `Permits`.
It offers the interfaces of that back-end that are for the role `Clerk` or a role below it,
and the interfaces without `FOR`.
Without `FOR`, a front-end offers every interface of its back-end.

A back-end can have several front-ends, and a front-end talks to one back-end.
A front-end that shows the data of several contexts therefore gets a context of its own,
which includes them, with the interfaces it needs.
The statement stands outside every block, in the script or in a file of its own.
The compiler joins the statements about one front-end from all files of the system,
and it refuses only what no deployment can realise, such as a front-end that talks to two back-ends.

## Running the system

The command `ampersand deploy` generates what you need to run all applications of the system.
Suppose `permits.adl` also contains the statement `FRONTEND Desk ON Permits FOR Clerk`.

```bash
ampersand deploy permits.adl --output-dir deploy
```

The directory `deploy` describes the system as containers for Docker.

![Two back-end containers, a front-end container for the desk and one database server; the desk passes its API requests to the permits back-end, which reads the database of the register](../assets/systems-of-contexts-deployment.svg)

- Every database has a back-end: a container with the application of the context that installs the database.
  It is built on the prototype framework, and it serves the API of its interfaces and a front-end with all of them.
- Every `FRONTEND` statement becomes a container with a web server.
  It serves the interfaces of the front-end and passes every request to `/api/` on to its back-end,
  so the browser sees one address.
- One MariaDB server holds all databases.
  At its first start it creates a database user for every back-end, with the rights that the previous sections describe.

The file `README.md` in the directory lists the databases, the contexts on each, the services, their ports,
and the databases that each one reads.
The compose file builds the images from the directory that holds `permits.adl`,
so the output directory lies inside that directory.

```bash
cd deploy
docker compose up -d --build
./install.sh
```

The first command builds and starts the containers.
The second one installs the applications, the register first,
because the database of the permits has views on the tables of the register.
After that, the permit system answers on `http://localhost:8080`, the register on `http://localhost:8081`,
and the desk on `http://localhost:8082`.

The images build on the prototype framework that the variable `FRAMEWORK_IMAGE` names.
The compiler in that image compiles your scripts, so it has to know the syntax in which you wrote them.
An interface outside a `CONTEXT` block needs compiler 6.0.0 or later.
The short form of an interface, as in this guide, needs compiler 6.1.0 or later.
Prototype framework v3.0.0 and later contain such a compiler, so the default image `latest` builds this example.

Try the following to see the two systems work together.

1. Open the permit system, choose the role `Clerk`, and look at the permits.
   Permit `permit2` is signalled, because Melissa has no home address.
2. Open the register and give Melissa an address.
3. Go back to the permit system.
   The home address of the applicant is there at once.
   The signal stays, because the permit system stores its signals,
   and it evaluates the rule `located` again only after a change of its own or on request.
   Choose Admin, Utils and "(Re)evaluate all rules", and the signal is gone.

You changed the data in one system and saw it in the other, while each fact is stored once.
The same steps work through the desk on `http://localhost:8082`, which offers the interface `Permits` because it is for clerks.

The names of the databases, the ports and the passwords are in the file `.env.example` of the generated directory.
Copy it to `.env` to change them.
A new database name means a new, empty database,
so a new version of a context can run next to the old one until its data has been migrated.
The section on [`ampersand deploy`](../the-command-line-tool.md#deploy) describes every generated file.

## Migrating data to a new version

A migration shows what the mechanism is for.
Suppose a system `Kurk` is in production, with a relation `r[A*B]`.
The new version requires that every `A` is paired with a `B`.
The data in production does not satisfy that: some atoms of `A` are paired with nothing.

The existing system, in the file `existing.adl`, has the relation and no rule about it.

```text title="existing.adl"
CONTEXT Kurk IN ENGLISH
RELATION r[A*B] [UNI]
ENDCONTEXT
```

The desired system, in the file `desired.adl`, simply states its rule.

```text title="desired.adl"
CONTEXT Kurk IN ENGLISH
RELATION r[A*B] [UNI]
RULE totalR : I[A] |- r;r~
ENDCONTEXT
```

The migration is a third context, which includes the existing system and the desired system.

```text title="migration.adl"
CONTEXT Migration INCLUDES Kurk FROM "existing.adl" AS old,
                           Kurk FROM "desired.adl" AS new
CONTEXT Migration IN ENGLISH

CLASSIFY old.A ISA new.A
CLASSIFY old.B ISA new.B

RELATION copyR[old.A*old.B]
ENFORCE copyDone : copyR >: new.r /\ old.r
ENFORCE copy : new.r >: old.r - copyR

ROLE User MAINTAINS new.totalR
ENDCONTEXT
```

Each part of this script does one thing.

- The concepts `old.A` and `new.A` are different concepts,
  because they belong to different contexts.
  `CLASSIFY old.A ISA new.A` says that every `A` of the existing system is an `A` of the desired system.
  The migration application brings the atoms across.
- The two `ENFORCE` rules copy the pairs of `r` from the existing system to the desired one.
  The relation `copyR` remembers what has been copied,
  so that a pair which a user removes is not copied again.
- `ROLE User MAINTAINS new.totalR` assigns the new rule of the desired system to a role.
  In the migration context the rule is then a signal that shows users what they have to repair.
  In the desired system it remains an invariant.

The last line is the heart of the migration.
The data that arrives from the existing system violates the new rule,
so the rule cannot be enforced yet.
The migration context relaxes it with steps 3 to 5 of the method.
Besides the role of step 5, it states a relation that registers every atom that satisfies the rule (steps 3 and 4),
and a blocking invariant that holds such an atom to the rule from then on.
So a violation that a user has repaired cannot come back.
An atom that arrives without satisfying the rule is work, like the ones from the existing system.
If the migration script leaves steps 3 and 4 out, compiler v5.11.0 adds them.
When the last violation is repaired,
the desired system satisfies its own invariant on its own database,
and it can be taken into use as it is.

The existing system keeps running during all this.
The migration reads its database and never writes in it.
The script of the desired system contains nothing that serves the migration.

This is the method of *Data Migration under a Changing Schema in Ampersand* (Joosten and Joosten, RAMiCS 2024).
The reference describes [what the compiler adds to the migration context](../reference-material/syntax-of-ampersand.md#rules-classifications-and-writing).

*Proof track: [PRF-14 — a repaired violation of a relaxed invariant does not return](../proofs/README.md#prf-14).*

## Seeing the migration at work

A demonstration shows this migration running, so that you can see what the users notice of it.
It migrates the plot register of a community garden to a release with a new rule, every plot has a keeper,
while the gardeners keep working.

To watch it, see the [video on YouTube](https://youtu.be/DUtOYUZfkI8), which takes 7 minutes and 41 seconds.
It walks through the migration and shows the three scripts.

To run it yourself, you need Docker and a copy of the Ampersand repository.

```bash
git clone https://github.com/AmpersandTarski/Ampersand.git
cd Ampersand/demos/migration
./demo.sh up garden
```

Then open `http://localhost:8200` in a browser.
The page has a button for each step of the migration: start it, switch the users over, and clean up.
The first start builds the images of the three systems, which takes a few minutes.
`./demo.sh down garden` removes the demonstration again.
The [README of the demonstration](https://github.com/AmpersandTarski/Ampersand/blob/main/demos/migration/README.md)
tells what you see at each step, how the demonstration works, and how to change its scripts.

## What the compiler tells you

| What you wrote | What the compiler reports |
| --- | --- |
| A name of the included context without its prefix, such as `Person` | A type error, because `Person` is a new concept of your own context. |
| A misspelled concept behind a prefix, such as `Registry.Persn` | "The context Registry has no concept Persn." |
| A misspelled relation behind a prefix, such as `Registry.adress` | "Undeclared relation Registry.adress". |
| A prefix that follows two inclusions, such as `Registry.Towns.Town` | "The context Registry has no concept Towns.Town." Include `Towns` yourself and write `Towns.Town`. |
| Two included contexts with the same name and no alias | The compiler asks you to add `AS` and an alias to each. |
| A context that includes itself, directly or indirectly | The compiler shows the cycle. |
| An included context that no name in your script refers to | A warning: the inclusion is not used. |
| A `REPRESENT` statement for a concept of another context | "A REPRESENT statement mentions the concept Registry.Name, which belongs to another context." |
| One context with two database names, in two statements | "The context Registry lands on two databases: Kaart and Register." |
| Two contexts with one database name, neither of which includes the other | "The contexts Registry, Towns land on one database, Shared, and none of them includes all the others." |
| A context on database `X` that includes a context on `Y`, which includes a context on `X` | "The databases X and Y read each other." |
| A context that shares the database of the context that includes it, compiled with `--context` | "The context Registry lands on the database Permits together with Permits, which includes it." Compile `Permits`. |
| A context that includes a context on a shared database, and not the context that installs that database | "The context Town reads the database School of Library, which School installs, and it does not include School." |
| An interface inside a `CONTEXT` block | "The interface Persons stands inside the context Registry." Declare it outside the block and use it with `INTERFACE Persons ON Registry`. |
| A use of an interface without a declaration in its file | "There is no declaration of the interface Persons in registry.adl." |
| A reference to an interface of another context, such as `LINKTO INTERFACE Registry.Persons` | "The name Registry.Persons refers to an interface of another context." |
| A front-end that talks to two back-ends | "The front-end Desk talks to two back-ends: Registry and Permits." |
| A front-end with the name of a back-end | "The front-end Permits has the name of a back-end, so the two would be one service." |

## Summary

- `CONTEXT A INCLUDES B FROM "file"` lets context `A` use what context `B` declares and stores.
- A thing of `B` is written in `A` with the prefix `B.`, or with an alias if you gave one.
  Every other name, also a name with dots, belongs to the context in which you write it.
- `INCLUDE "file"` spreads one context over several files; `INCLUDES` relates contexts.
- An interface runs on the context after `ON`, and it does not travel along an inclusion.
- Every context lands on one database, by default one of its own, with one back-end.
  `NAMED` puts contexts on one database together, with one back-end.
  Each fact is stored once.
- A rule over data of another context is a rule for a role.
- `FRONTEND` gives a back-end an extra entrance for some of its roles.
- `ampersand deploy` generates the containers to run all back-ends, front-ends and databases together.
