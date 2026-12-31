---
title: Syntax of Ampersand
---

# Syntax and Semantics of Ampersand

This page defines the syntax and semantics of the statements in the Ampersand language.
[Terms](./terms.md) and [interfaces](./interfaces.md) are defined in separate pages.
Please use it as a reference document rather than an introductory course.

:::tip New to Ampersand?
If you are just getting started, begin with the [tutorial](../tutorial-rap4.md) and the [student learning path](../landingpage/2-student.md). Keep this page open alongside them and use it to look up the exact form of a statement whenever you need it — you do not need to read it from top to bottom.
:::

## Structuring your Ampersand specification

Structuring an Ampersand specification effectively is crucial for readability, maintainability, and ease of development. There are several ways that can help:

1. `Include` statements enable you to use multiple files. This can help to separate your statements by concerns.
2. `Pattern`s can help to devide your rules etc. by theme. The generated documentation takes this into account.
3. A specification can consist of several contexts, each with a database of its own, in which one context includes another. See [Systems of contexts](#systems-of-contexts).

Not all statements can be used inside a Pattern. This table shows what elements are available inside a Pattern and inside a Context:

| element                                    | description                                                                                      | Context | Pattern |
| ------------------------------------------ | ------------------------------------------------------------------------------------------------ | ------- | ------- |
| [<include\>](#the-include-statement)       | a statement to include another file in the context                                               | ✅      | ❌      |
| <meta\>                                    | a statement to provide metadata to a script, such as author, company, etc.                       | ✅      | ❌      |
| [<pattern\>](#the-pattern-statement)       | a block of code that represents rules on a single and specific topic, at the user's discretion   | ✅      | ❌      |
| [<conceptDef\>](#the-concept-statement)    | a description of a concept, to document its meaning                                              | ✅      | ✅      |
| [<representation\>](#the-concept-statement | a statement that defines the atomic type of a concept                                            | ✅      | ✅      |
| [<classify\>](#the-classify-statement)     | a statement that specifies generalization/specialization of concepts                             | ✅      | ✅      |
| [<relation\>](#the-relation-statement)     | a declaration of a relation, stating the existence of a relation within the context              | ✅      | ✅      |
| [<rule\>](#the-rule-statement)             | a statement that declares a rule                                                                 | ✅      | ✅      |
| <roleRule\>                                | a statement that makes a role responsible for satisfying a rule                                  | ✅      | ✅      |
| [<roleIsa\>](#role-hierarchies)            | a statement that gives a role everything another role has                                        | ✅      | ✅      |
| [<enforce\>](#the-enforce-statement)       | a statement to declare an automatic enforcement rule                                             | ✅      | ✅      |
| [<ident\>](#the-ident-statement)           | a declaration of an identity rule on a concept                                                   | ✅      | ✅      |
| [<viewDef\>](#the-view-statement)          | a statement that defines how atoms of a concept are presented, instead of their internal id      | ✅      | ✅      |
| [<purpose\>](#the-purpose-statement)       | a statement to describe the purpose of a context, a pattern or one of their elements             | ✅      | ✅      |
| [<population\>](#the-population-statement) | a statement that sums up the initial population of a relation                                    | ✅      | ✅      |
| [<interface\>](./interfaces.md#syntax-of-interface-statements) | a unit of code that can be run independently and specifies interaction with a user or a computer | ❌      | ❌      |

Three statements stand outside every `CONTEXT` block, because they concern more than the inside of one context:
an [interface](./interfaces.md#syntax-of-interface-statements), which names the context it runs on after `ON`;
the inclusion statement `CONTEXT A INCLUDES B` of a [system of contexts](#systems-of-contexts);
and a [front-end](#front-ends).

## The LABEL annotation

#### Purpose

A name in Ampersand is an identifier. It contains no spaces and it is often written in the language of the modeller. A `LABEL` gives such a name a readable alternative, for instance a term in the language of the reader. Ampersand then shows the label wherever it would otherwise show the name, so a reader sees familiar words while the script keeps working with its own identifiers.

#### Syntax

A label is optional and follows immediately after the name it belongs to.

```text
LABEL <String>
```

You can label the name of a context, a pattern, a concept, a relation, a rule, an identity, a view, an interface, a role, and an item in a box. In statements where a colon separates the name from the rest \(`RULE`, `IDENT`, `VIEW`\), the label comes before that colon.

#### Semantics

The label replaces the name in everything Ampersand produces for a human reader. This includes the pictures \(the object model, the logical data model, the conceptual diagrams and the classification diagram\), the functional design document and the user interface of a prototype. The technical data model is the one exception, because it depicts the tables and columns as they exist in the database and those carry the names.

The name keeps its role wherever identity matters. Terms, rules and population statements refer to a concept or a relation by its name, and so do the generated database and the API. Changing a label therefore never changes the meaning of a script.

A label identifies nothing, so two elements may carry the same label.

#### Examples

```text
CONCEPT Building LABEL "Gebouw" "A building is a self-contained structure that is managed as a whole."
CONCEPT Storey LABEL "Bouwlaag" "A storey is a horizontal level within a building, which groups spaces."
```

```text
RELATION isPartOf[Storey*Building] LABEL "isOnderdeelVan" [UNI]
```

```text
PATTERN Buildings LABEL "Gebouwen"
   ...
ENDPATTERN
```

A picture of this model shows a box `Bouwlaag` and a box `Gebouw`, connected by an edge `isOnderdeelVan`, within a frame called `Gebouwen`. A rule about the same relation is still written as `isPartOf[Storey*Building]`.

#### Miscellaneous

- Older scripts put a double quoted string where the name belongs, for example `PATTERN "Registration of Persons"`. Ampersand still accepts that form and warns about it. It derives a name from the string and keeps the string itself as the label, which is exactly what the warning suggests you write instead.

## The CONTEXT statement

#### Purpose

The data contained in a business system represents a view of \(a very small part of\) the real world. Ideally, this view must be consistent, meaning that there may be no contradictions within that view. Since different business systems have different ways of viewing the real world, and/or look at different parts of the real world, we need to be able to distinguish between such views. We use the word 'Context' to refer to an individual view. Thus, a Context is defined in terms of concepts, relations and rules, and it consists of atoms and links to populate them.

#### Semantics

A context describes one information system, with one database.
What a context states is true within that context.
A context knows of another context only if it includes it; see [Systems of contexts](#systems-of-contexts).

#### Syntax

The model is specified between the keywords CONTEXT and ENDCONTEXT. A context has a name. You can optionally specify the language and markup \(see below\).
The name of a context is an identifier that starts with an upper-case letter, and a `LABEL` gives it a text with spaces and punctuation for the documentation, as in `CONTEXT Permits LABEL "Building permits, 2nd edition"`.
Unlike other names, the name of a context holds no dot, because a dot puts a name in the name space of a context, and a context stands in no other context.

```text no-check
CONTEXT MyModel
INCLUDE*

<all kind of elements in the model>

ENDCONTEXT
```

A file that is included with the [`INCLUDE` statement](#the-include-statement) becomes part of the context in which the statement stands.

###### Optional parts

######### Language definition

To tell Ampersand what language your context is in, you can append a language directive to your context. Currently English and Dutch are supported. To do so, directly following the name of your context, you can specify

```text
IN <language>
```

Where `<language>` can be `ENGLISH` or `DUTCH`.

######### Markup format

Directly following the optional language definition, you can optionally specify the format of your texts \(see PURPOSE statement\). Ampersand understands some different markup styles. The default style is REST \(Restructured Text\)

```text
<markupStyle>
```

where can be one of

`REST`,

`HTML`,

`LATEX`,

`MARKDOWN`.

\(For details on these formats, see [pandoc.org](http://pandoc.org/)\).

## The INCLUDE statement

#### Purpose

To facilitate reusing code, Ampersand allows its user to divide code over different files.

#### Description

The `INCLUDE`-statement includes the code of another Ampersand-script or the data of a .xlsx-file into the context.

#### Examples

```text
INCLUDE "foo.adl"
INCLUDE "subdirectory/foo.adl"
INCLUDE "bar.xlsx"
```

#### Syntax and meaning

```text
INCLUDE <filename>
```

`INCLUDE` brings in the text of a file, which becomes part of the context in which the statement stands.
The names in that file are names of that context, without a prefix, and its population lands in the database of that context.
So, `INCLUDE` spreads one context over several files.
To let one context use the declarations and the data of another context, which keeps its own names and its own database, see [Systems of contexts](#systems-of-contexts).

The filename is given in double quotes, with a path relative to the file in which the statement stands.
The file can be

- an Ampersand script, whose statements become part of the context;
- an xlsx-file with population for the context.

The scripts are included before the xlsx-files.

An included file may contain `INCLUDE` statements itself.
The files mentioned there become part of the same context, and a nested script can include xlsx-files of its own.
An included file may also hold the declaration of an interface:
a use `INTERFACE Persons ON Registry` finds the declaration of `Persons` in the file of `Registry` or in a file that `Registry` brings in with `INCLUDE`.
A context that is spread over several files can be included by another context as a whole;
the including context sees the declarations of all its files, behind one prefix.

For formatting your excel-file see the text on [the Excel Importer](../the-excel-importer.md).

## Systems of contexts

#### Purpose

One script describes one information system: a context with one database.
Some systems consist of several information systems, each with a database and rules of its own, in which one system uses what another one defines and stores.
A system for permits uses the persons of a population register that another organisation keeps.
A migration needs the existing system and the desired system at the same time.
For that purpose a context can include another context.

This section is the reference.
The guide [Several information systems that use each other](../guides/systems-of-contexts.md) introduces the mechanism step by step, with an example that you can run.

#### Syntax and meaning

```text no-check
CONTEXT <context> INCLUDES <context>
CONTEXT <context>, <context> INCLUDES <context> FROM <filename> AS <alias>, <context>
CONTEXT <context> NAMED <database> INCLUDES <context> NAMED <database>
```

The statement stands outside every `CONTEXT ... ENDCONTEXT` block, because it relates contexts.
`CONTEXT A, B INCLUDES C, D` says that `A` and `B` each include `C` and `D`.
The part with `FROM` tells in which file the included context is to be found; you leave it out if that context is in the same file.
The part with `AS` gives the included context a second name, an alias, for use in the including context.
The part with `NAMED` names the database on which a context lands; it can follow a context on either side of `INCLUDES`.
Without it, the database carries the name of the context.
Contexts with the same database name land on one database, as [Databases](#databases) describes.

If `A` includes `B`, everything that `B` declares is available in `A`, and so is the population of `B`.
The script of `A` refers to a thing of `B` by putting the name of `B`, or the alias, in front of it.

Consider a register of persons, in a file `registry.adl`:

```text title="registry.adl"
CONTEXT Registry
  RELATION name[Person*Name] [UNI,TOT]
  RELATION address[Person*Address] [UNI]
ENDCONTEXT
```

A system for permits uses the persons of that register, and it has an address of its own: the site to which a permit applies.

```text title="permits.adl"
CONTEXT Permits INCLUDES Registry FROM "registry.adl"

CONTEXT Permits
  RELATION applicant[Permit*Registry.Person] [UNI,TOT]
  RELATION address[Permit*Address] [UNI]

  RULE located : applicant |- applicant;Registry.address;Registry.address~
  ROLE Clerk MAINTAINS located
ENDCONTEXT
```

The name `Registry.Person` denotes the concept `Person` of the register, and `Registry.address` denotes the relation that pairs a person with a home address.
The name `address` without a prefix denotes the relation that `Permits` declares itself.
So, the two relations called `address` and the two concepts called `Address` stay apart, whatever names the two scripts choose.

#### Databases

Every context lands on one database.
By default that database carries the name of the context, so `Permits` and `Registry` land on the databases `Permits` and `Registry`.
Each fact is stored once: a pair in the database of the context that declares the relation, and an atom in the database of the context that declares the concept.
A context reads the databases of the contexts it includes, directly or indirectly.
A term can therefore read several databases: in `applicant;Registry.address` the pairs of `applicant` come from the database of the permits and the pairs of `address` from the database of the register.

A context that is included by two contexts remains one context with one database.
If the register and a register of shops both include a context `Towns`, the town of a shop and the town in which a person lives are atoms of one concept, `Towns.Town`.

A database of its own suits a context that another organisation keeps, such as the register.
Two contexts that belong together, such as a system and a module of it, are better off on one database:
every term then reads one database, and a relation between the two becomes a column in the table of the concept it belongs to.
The word `NAMED` names the database of a context, and contexts with the same database name land on one database.

```text no-check
CONTEXT Permits INCLUDES Registry FROM "registry.adl" NAMED Permits
CONTEXT Permits NAMED Registry INCLUDES Registry FROM "registry.adl"
CONTEXT Permits NAMED Kaart INCLUDES Registry FROM "registry.adl" NAMED Kaart
```

The first line puts the register on the database `Permits`, where the permits already are.
The second line puts the permits on the database `Registry`, where the register already is.
The third line puts both on a database called `Kaart`.
In all three cases the two contexts land on one database.

`NAMED` names the back-end of a context, with its database.
Without it, the back-end carries the name of the context, so `CONTEXT Permits NAMED Registry INCLUDES Registry` puts `Permits` on the back-end of `Registry`.
A back-end is the application of the context on it which includes the other contexts on it.
That context installs the database, with the tables of every context on it, and guards the rules of those contexts.
The interfaces of every context on the database run on that back-end, so the back-end offers the interfaces of all of them.
An interface of `Registry` keeps its prefix there, as `Registry.People`.

Within one database the tables are laid out as in a single context: a univalent relation to a concept on the same database is a column in the table of that concept, and concepts that a classification relates share a table.
A relation to a concept on another database gets a table of its own, and a classification across two databases does not make the concepts share a table.
The layout of a database follows from the declarations of the contexts on it, so every context in the system that reads the database computes the same layout.

The compiler refuses three things, because it has to generate SQL that names each table in the right database.

- A context that is given two database names.
  Every inclusion statement in the system that names the database of a context has to name the same one.
- Two contexts on one database without a context on it that includes all the others.
  No application would install that database.
- Two databases that read each other.
  A database is installed after the databases it reads, because it has views on their tables.
- A context that reads a shared database without including the context that installs it.
  That context gives the tables their names, so a context that reads them includes it as well; that adds no database.

Two versions of one context, as in a migration, carry the same context name.
Without `NAMED` the compiler numbers their databases in the order in which the inclusion statements mention them: `Kurk_1` and `Kurk_2`.
With `NAMED` you choose the names yourself.

The name of a database is an identifier of MariaDB: letters and digits.
The deployment can give a database another name than the script does; see [Compiling and deploying](#compiling-and-deploying).

#### Names

- The name of a context identifies the context. Everything between `CONTEXT Foo` and `ENDCONTEXT` belongs to the context `Foo`, and a file can contain several contexts and several fragments of one context.
- A name consists of parts separated by dots, such as `Registry.address` or `Registry.Person`.
  The compiler reads it from the left: if the first part is the name or the alias of a context that the context includes directly, the rest of the name denotes a thing of that context.
  A name without a dot belongs to the context in which it is written.
- A statement that declares a thing declares it in its own context, so the name that `RELATION`, `RULE`, `CONCEPT`, `IDENT`, `VIEW`, `PATTERN`, `ENFORCE` or `INTERFACE` declares holds no dot.
  The compiler refuses `RELATION Registry.phone[Registry.Person*Phone]` and says to write `RELATION phone`.
  The name spaces `PrototypeContext` and `FormalAmpersand` of Ampersand itself are exempt.
- A prefix that is the name of the context in which it stands refers to that context, and the compiler warns that it is superfluous:
  `Permits.applicant` in the script of `Permits` is `applicant`.
  An included context with the same name takes precedence.
- A name of an included context carries a prefix. `Person` in the script of `Permits` would be a new concept of `Permits`.
- A name whose first part names neither an included context nor the context itself refers to nothing, and the compiler refuses it.
  `fees.Payment` in the script of `Permits`, which includes no context `fees`, is an error.
- A concept name behind a prefix has to exist in the included context, because Ampersand declares a concept by using it:
  `Registry.Persn` would otherwise become a new concept.
- Without an alias, the prefix is the name of the included context. With an alias, both the alias and the name can be used.
- A prefix names a context that is included directly. If `Registry` includes `Towns`, then `Permits` sees the towns: they are the target of a relation of the register. To refer to `Towns.Town` itself, `Permits` states that it includes `Towns`. That adds no database.
- If a context includes two contexts with the same name, the compiler demands an alias for each. A migration is the usual case: the existing and the desired system are two versions of one context.

```text no-check
CONTEXT Migration INCLUDES Kurk FROM "existing.adl" AS old,
                           Kurk FROM "desired.adl" AS new
```

- Inclusion has no cycles: a context cannot include itself, directly or by way of another context. That is what lets a context be deployed without the contexts that include it.
- The roles keep their names in every context, and so do the concept `SESSION` and the names that start with `PrototypeContext.` or `FormalAmpersand.`, which belong to Ampersand itself.
  An alias cannot be one of these name spaces.
- An interface does not travel along an inclusion. It runs on the back-end of the context that its use names after `ON`, and an including context that wants the interface of an included context declares and uses one of its own.
  A reference to an interface of another context, such as `LINKTO INTERFACE Registry.Persons`, is an error.
- Preprocessor variables follow the file name: `Registry FROM "registry.adl" [ "Developing" ] AS Reg`.

#### Front-ends

A back-end can have several front-ends, and a front-end talks to one back-end.
A front-end offers the interfaces of its back-end that are meant for its roles:

```text
FRONTEND <name> ON <context> (FROM <filename>)? (FOR <role> (',' <role>)*)?
```

```text
FRONTEND Desk ON Registry FOR Clerk
FRONTEND Counter ON Permits FOR Citizen
```

`Desk` offers the interfaces of the back-end of `Registry` that are for the role `Clerk` or a role below it, and the interfaces without `FOR`.
Without `FOR`, a front-end offers every interface of its back-end.
A front-end that shows data of several contexts gets a context of its own that includes them, with the interfaces it needs.
Statements about one front-end are joined, also when they stand in different files.
The compiler refuses a combination that no deployment can realise, such as a front-end that talks to two back-ends, or a front-end with the name of a back-end.
[Compiling and deploying](#compiling-and-deploying) tells what `ampersand deploy` makes of a front-end.

#### Rules, classifications and writing

A rule is guarded by the application of the context that declares it.
An including context sees the rule and can rely on it.

A rule of your context can depend on data of another context, as `located` does.
The other application can then change that data without knowing of your rule, and your application cannot refuse the change.
That is why `located` is assigned to a role: a clerk restores it.

A context writes in the database of a context it includes in three cases.

- An `ENFORCE` rule of your context on a relation of the other context adds pairs to that relation.
- A `CLASSIFY` statement whose generic concept belongs to the other context.
  `CLASSIFY old.Person ISA new.Person` says that every person of the existing system is a person of the desired system.
  The two concepts keep a table each, and your application stores every atom of `old.Person` in the table of `new.Person` as well.
- An interface of your context whose CRUD rights allow it to change a relation or a concept of the other context.

The database user of your application then gets `INSERT`, `UPDATE` and `DELETE` on that database, besides `SELECT`.
A `REPRESENT` statement belongs in the context that declares the concept; in another context it is an error.

Whether a rule is an invariant or a business constraint is decided per context.
In the context that declares it, a rule that no role maintains and that has no statement `SIGNAL` is an invariant: the application refuses a transaction that violates it.
An including context can assign that rule to one of its roles, and in that context it is then a business constraint, which signals its violations.
A data migration uses this.
Suppose that the desired system has a rule `totalR` that the existing system does not have, so that data of the existing system violates it.

```text no-check
CONTEXT Migration INCLUDES Kurk FROM "existing.adl" AS old,
                           Kurk FROM "desired.adl" AS new
CONTEXT Migration
  ROLE User MAINTAINS new.totalR
  ...
ENDCONTEXT
```

The migration system shows the violations of `new.totalR` to its users as work to do, while the desired system keeps the rule as its invariant.
We say that the migration context relaxes the invariant.

A relaxed invariant hardens as the work proceeds.
For the rule `totalR : I[A] |- r;r~` the compiler adds three things to the migration context:

- a relation `fixedTotalR`, which registers every atom that satisfies the rule;
- an enforced rule `fixTotalR`, which fills that relation;
- a blocking invariant `blockTotalR`, which refuses a transaction in which a registered atom violates the rule again.

So a violation that a user has repaired cannot return.
The violations that are left stay visible as work to do, and what satisfies the rule is held to it at once.
When the last violation is repaired, the rule holds for all data it applied to, as an invariant does,
and the desired system can be taken into use as it is.
The script of the desired system contains nothing that serves the migration.

This is the method of *Data Migration under a Changing Schema in Ampersand* (Joosten and Joosten, RAMiCS 2024, section 4.1).
You can show the registered atoms in an interface of the migration context by referring to `fixedTotalR`.
The names are made from the name of the rule, so a relaxed invariant needs a name: state it as a `RULE`, where a property such as `[TOT]` has none.

#### `INCLUDE` and `INCLUDES`

`INCLUDE "file"` relates files: it brings in the text of a file, which becomes part of the context in which the statement stands.
`CONTEXT A INCLUDES B` relates contexts: `B` stays a context of its own, with its own database.

#### Compiling and deploying

`ampersand check`, `proto` and the other commands compile the first context in the file you give them, together with the contexts it reaches.
The option `--context` compiles another context of the system, by its name or alias in that file.
A context that shares its database with a context that includes it cannot be compiled by itself, because it has no application of its own: compile the context that includes it.
The command [`ampersand deploy`](../the-command-line-tool.md#deploy) generates a compose file and a Dockerfile for every back-end and every front-end.
The compose file takes the name of every database from the environment, with the name in the script as the default.
Every back-end gets a database user of its own, with every right on its own database, `SELECT` on the databases it reads,
and `SELECT`, `INSERT`, `UPDATE` and `DELETE` on a database it writes: where it enforces a rule on a relation of another context, classifies into a concept of another context, or has an interface that can change its data.
A front-end is a web server that serves the interfaces of its front-end and passes the requests to `/api/` on to its back-end, so the browser sees one origin.
The option `--for-frontend` of `ampersand proto` generates the interfaces of one front-end.

## The PATTERN statement

#### Purpose

Patterns are meant to isolate discussions and make solutions reusable, as known from [design patterns](http://en.wikipedia.org/wiki/Design_pattern).

#### Description

A pattern is a set of rules that describes a theme or a general reusable solution to a commonly occurring problem.

For instance, if specific concerns about security arise, you might want to discuss this with stakeholders in security. With them you can discuss which rules in particular constitute your solution. Divide your problem in smaller pieces and discuss each piece with just the right stakeholders. This allows you to go deeper by talking to the right people. It saves time as well by freeing others from having to participate. An even larger benefit arises if you reuse patterns that have been discussed and scrutinized before. The best thing comes once your stakeholders agree. By that time, your pattern represents their agreement formally in Ampersand, so you can use it in the larger context of the information system.

#### Example

```
PATTERN Security

RELATION required[Subject*Destination]
MEANING "A subject that you must have passed to qualify for the school trip to a destination"

RELATION pass[Subject*Student]
MEANING "The subjects that have been passed by specific students"

RELATION attends[Student*Destination]

PURPOSE RULE guardPrerequisites
{+ This rule prevents students from registering for a trip
without having passed the required courses. +}
RULE guardPrerequisites : attends;required |- pass

ENDPATTERN
```

#### Syntax

Every pattern has the following form:

```
PATTERN <pattern name>
    <pattern element>*
ENDPATTERN
```

#### Good practice

A model can have as many patterns as you want.
It has no effect on how the code is processed.

The interface definition must be outside a pattern

A pattern contains rules in an arbitrary order.
The context in which these rules are valid must contain the definition for each of the relations that are used in those rules.
It is good practice to declare all relations in the pattern itself.
That practice makes the pattern self-contained and therefore more suitable for reuse.

Ampersand advocates **one theme in one pattern**. Stakeholders confine their discussion to one theme, and deliver the result in one pattern.

#### Restrictions

In the current implementation of Ampersand, patterns are defined within a context. (This will change in a future version.) If you want to reuse patterns, you have to cut-and-paste them from one context to another. In the future, there will be a better mechanism for reusing patterns in different contexts.

## The CONCEPT statement

#### Purpose:

A concept statement defines a concept in natural language. A concept is a name for similar things. For example: `Peter`, `John`, and `Barack` are things you might want to call `Person`, whereas `45-NP-88` and `KD-686-D` could be instances of the concept `LicensePlate`.

#### Syntax:

```text
CONCEPT <Uppercase identifier> <label>? <String> <String>?
```

This statement may occur anywhere within a context, either inside or outside a pattern.

#### Semantics

This statement means that there exists a concept called `<Uppercase identifier>` in the current context.

- `<Uppercase identifier>` specifies the name of the concept.
- `<label>?` is an \(optional\) [`LABEL`](#the-label-annotation), which gives the concept a readable name for the pictures, the documentation and the user interface.
- `String` contains a definition of the concept. This definition is used by the documentation generator, which expects it to be a grammatically correct and complete sentence.
- `String?` is an \(optional\) reference to the source of the definition. It is meant for traceability.

#### Examples

```text
CONCEPT Person "A person is a human creature." "Ventroli1997"
```

```text
CONCEPT Organization "An organization is a collection of persons that work together to achieve specific objectives."
```

```text
CONCEPT Criterion "A criterion is a standard on which a judgment or decision may be based." "Merriam-Webster"
```

#### Miscellaneous

- The name of a concept starts with an uppercase.
- A concept should be used for immutable concepts. E.g. use a concept `Person` to express that a person will always be a person and will not change in, let us say, a table. However, don't use `Employee`, because termination of an employee's contract causes a person to be an employee no longer. So employees are not immutable. To be an employee is a dynamic property, so model it as a relation.
- The description will be printed in the functional specification, so please check that your definition is a complete sentence.
- Concepts need not be defined. If you use a concept without a definition, Ampersand defines it for you \(regardless of whether you defined it or not\).

#### Product types {#product-types}

A concept statement with a list of components declares a product type:
a concept of which every atom stands for a row of values, one for each component.
The guide [Facts about more than two things](../guides/product-types.md) introduces product types with examples.

```text
CONCEPT <Uppercase identifier> <label>? ( <components>? ) <String>? <String>?
<components> ::= <component> ( , <component> )*
<component>  ::= <Lowercase identifier> : <Concept>
```

The list of components stands between the name, with its optional label, and the definition.
With a list of components the definition is optional.

A component `a : A` of a product type `T` is the relation `a[T*A]`, which is univalent and total.
Two atoms of `T` with the same value in every component are the same atom.
The statement

```text
CONCEPT T (a : A, b : B) "definition"
```

means precisely

```text
CONCEPT T "definition"
RELATION a[T*A] [UNI,TOT]
RELATION b[T*B] [UNI,TOT]
IDENT T : T (a, b)
VIEW T : T (TXT "(", a, TXT ", ", b, TXT ")")
```

and in the database of the application a unique index on the components of `T`.
An atom of a product type has a key that the application generates, like an atom of a concept that is represented as `OBJECT`.

- The components of one product type have different names. Two components may have the same concept, as in `CONCEPT Move (from : Square, to : Square)`.
- A relation of `T` that the list does not name is an ordinary relation. It plays no part in the identity of an atom of `T`.
- The concept of a component may be a product type itself.
- A product type with one component, `CONCEPT Badge (holder : Person)`, has at most one atom for each atom of that component.
- A product type without components, `CONCEPT X ()`, has at most one atom, because any two atoms of `X` have the same value in every component.
  That atom is an atom of `X`; it is not the atom of `ONE`.
- `CONCEPT X`, without a list, is an ordinary concept. The parentheses make the difference.
- A script that contains the five statements above instead of the list of components is valid, and `T` is then an ordinary concept with an identity: the database has no unique index for it.

## The CLASSIFY statement

#### Purpose

A _**classify statement**_ is also called a _**specialization**_. It specifies that atoms of one concept are atoms of another concept as well. You can use it to buils classifications like [Linnaeus](https://www.britannica.com/science/taxonomy/The-Linnaean-system) did.

#### Syntax and meaning

```
CLASSIFY <upper case identifier> ISA <upper case identifier>
```

In a specialization, e.g. `CLASSIFY Sedan ISA Car`, we call the first concept (`Sedan`) the specific concept and the second (`Car`) the generic concept. The meaning of a specialization is that every atom from the specific concept is an atom from the generic concept as well. So every (atom that is a) Sedan is a Car as well.

So in general: `CLASSIFY` $$A$$ `ISA` $$B$$ means: $$\forall a: a\in A\Rightarrow a\in B$$.

#### Examples

```
CLASSIFY Monkey ISA Mammal
```

```
CLASSIFY Sedan ISA Car
```

To save some writing, you may specify

```
CLASSIFY Monkey, Cow, Human ISA Mammal
```

`This means exactly the same as`

```
CLASSIFY Monkey ISA Mammal
CLASSIFY Cow ISA Mammal
CLASSIFY Human ISA Mammal
```

#### A concept that is the union of others

```
CLASSIFY <upper case identifier> IS <upper case identifier> \/ <upper case identifier> ( \/ <upper case identifier> )*
```

`CLASSIFY LegalActor IS Individual \/ Business` says that every `Individual` and every `Business` is a `LegalActor`, and that every `LegalActor` is one of the two.
The first half is the same as `CLASSIFY Individual, Business ISA LegalActor`; the second half is a rule that Ampersand generates, `I[LegalActor] |- I[Individual] \/ I[Business]`, so a `LegalActor` that is neither is reported as a violation.
Combined with `REPRESENT LegalActor TYPE MULTITABLE`, such a concept gets no table of its own: its atoms live in the tables of its members, and a relation declared on it gets a column in each of those tables.
See [Concept hierarchies and database mapping](./concept-hierarchies-and-database-mapping.md#storing-specialisations-in-tables-of-their-own-multitable).

#### Best practice

A specialization is a static relationship. If you want to say that a student is a person, please consider whether you want this to be static. If a person can enroll to become a student, or graduate or drop out to become non-student again, the dynamics of that cannot be captured in a specialization. Use a relationship instead to model the state of being a student. \
E.g. `RELATION student[Person*Enrollment]`

By adding and removing pairs to that relation, it continuously reflects which persons are a student.

## The RELATION statement

#### Purpose

A _**relation statement**_ says that a relation exists. It introduces (defines, declares) the relation in the context that uses the relation statement.

A _**population statement**_ specifies which pairs (of atoms) are in a relation.

#### Description

A relation is a set that contains pairs of atoms. Over time, pairs can be inserted into or deleted from a relation, for example by a user typing data into an Ampersand application. So the content of a relation is changing over time.

When discussing relations, an arbitrary relation is referred to as $$r$$, $$s$$, or $$t$$. To say that a pair $$(a,b)$$ belongs to a relation $$r$$, we write $$a\ r\ b$$ or alternatively $$(a,b)\in r$$.

#### Examples

```
RELATION soldBy[Order*Person]
```

```
RELATION contract[Order*ContractID] [UNI,TOT]
PRAGMA "Order " " has contract " " as its legal basis."
MEANING
{+ Every Order has a unique ContractID which specifies the legal basis
   for that particular order.
+}
```

In this example:

- `contract` is the _**name**_ of the relation,
- `Order` is the _**source concept**_ of the relation,
- `ContractID` is the _**target concept**_ of this relation, and
- `UNI` and `TOT` are _**constraints**_ of this relation.

#### Syntax and meaning

Each relation used in Ampersand has to be declared. This means that the developer tells the system that this particular relation exists. A relation declaration can have one of the following formats:

```
RELATION <lower case identifier>
         '[' <upper case identifier> '*' <upper case identifier> ']'
         <label>? <properties>? <pragma>? (RECORDS <term>)? <meaning>?
```

The part `RECORDS <term>` is for a relation whose target is `ACTOR`: the application records in it who made each atom enter the domain of the term.
[Actors and violations](./actors-and-violations.md#recording-who-did-something) describes it.

In the _**declaration**_ `RELATION owner[Person*Building]`, `owner` is the _**name**_ and `[Person*Building]` is the _**type**_ of the relation. Relation names start with a lower case character, to avoid confusion with concept names. The _**signature**_ of this relation is `owner[Person*Building]`. The signature identifies the relation within its context. The left hand concept, `Person`, is called the _**source**_ of the relation and the right concept, `Building`, is called the _**target**_.

All three formats define a relation by its name, its source concept and its target concept. By convention, the name of a relation is a single word that starts with a lower case letter. The source and target concepts start with an upper case letter. This convention avoids confusion between concepts and relations.

A relation statement means that there exists a relation in the current context with the specified name, source concept and target concept.

A relation statement may occur anywhere inside a context, both inside and outside a pattern.

The optional `<properties>` and `<pragma>`-parts are discussed in the sequel. The `<meaning>`-part is discussed [here](#the-meaning-substatement\). The optional `<label>`-part gives the relation a readable name, as described in [the `LABEL` annotation](#the-label-annotation).

The name, source concept and target concept together identify a relation uniquely within its context. As a consequence, the name of a relation does not have to be unique. E.g. `name[Book*Name]` can be specified in the same context as `name[Person*Name]`. Because they have different source concepts, these are different relations.

#### Properties

The `<properties>`-part is meant for writing multiplicity constraints in a comma separated list between square brackets '\[' and ']'. E.g. `[UNI,TOT]` . The following properties can be specified on any relation `r[A*B]`

| &   | property   | semantics                                                                                                                                                                      |
| --- | ---------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| UNI | univalent  | For any `a` in `A` there can be not more than one `b` in `B` in the population of `r`. This implies that every `a` occurs not more than once (is unique) in the source of `r`. |
| INJ | injective  | For any `b` in `B` there can be not more than one `a` in `A` in the population of `r`. So, every `b` occurs not more than once in the target of `r`.                           |
| SUR | surjective | For any `b` in `B` there must be at least one `a` in `A` in the population of `r`.                                                                                             |
| TOT | total      | For any `a` in `A` there must be at least one `b` in `B` in the population of `r`.                                                                                             |
| MAP | -          | Shortcut for the combination of total and univalent.                                                                                                                           |
| BIJ | -          | Shortcut for the combination of surjective and injective.                                                                                                                      |

There are additional relations that can be specified on endo relations. An endo relation is a relation where the source and target concepts are equal. `r[A*A]`.

| &    | property      | semantics                                                                 |
| ---- | ------------- | ------------------------------------------------------------------------- |
| SYM  | symmetric     | For each (`a`,`b`) in `r`, (`b`,`a`) is in `r`.                           |
| ASY  | antisymmetric | If (`a`,`b`) and (`b`,`a`) are both in `r`, then `a` = `b`                |
| TRN  | transitive    | If (`a`,`b`) and (`b`,`c`) are both in `r`, then (`a`,`c`) is in `r`.     |
| RFX  | reflexive     | For each `a` in `A`, the pair (`a`,`a`) is in the population of `r`       |
| IRF  | irreflexive   | For each `a` in `A`, the pair (`a`,`a`) is _not_ in the population of `r` |
| PROP | -             | Shortcut for the combination of symmetric and antisymmetric.              |

Let's assume that we want to express that any person can live in one city only. So under this constraint "_Joe Smith lives in New York_" and "_Joe Smith lives in Denver_" cannot both be true at the same time.

In relation algebra, we say that the relation is univalent, which means that every atom in the source concept can only be paired with a single atom in the target concept. This is modeled as

```
RELATION lives[Person*City][UNI]
MEANING "A person can live in one city only."
```

#### PRAGMA

A pragma is optional and is characterized by the reserved word `PRAGMA`. The `PRAGMA` is followed by two or three strings. It is used to construct sentences in natural language, using pairs from the actual population of a relation. A pragma specifies how we speak (in natural language) about any pair in the relation. Ampersand also uses pragmas to generate examples in the functional specification. Example of a pragma with three strings:

```
PRAGMA "Student " " flies the flag of " " in top."
```

To use this pragma on the pair `(John,Amsterdam)` results in the sentence `"Student John flies the flag of Amsterdam in top."`. The two atoms are fitted in between the three strings. A pragma with two strings is identical to a pragma in which the third string is empty.

(The `PRAGMA` keyword will become obsolete in a future version of Ampersand. It will be replaced by the `VIEW`-statement which offers more flexibility in composing sentences.)

Example:

```
RELATION accepted[Provider * Order] [INJ] PRAGMA "Provider " " has accepted order "
```

The `PRAGMA` tells us that it makes sense to utter the phrase `"Provider Mario's Pizza's has accepted order 12345."`

#### MEANING

For a full discussion of meaning, we refer to [`this page`](#the-meaning-substatement\).

#### Miscellaneous

-

## The RULE statement

#### Purpose

The purpose of a rule is to constrain data. Refer to the chapter about rules in the tutorial for examples and a practice oriented explanation.

A rule statement defines something that should be true. It does not define the enforcement.

#### Syntax of rules

A `<rule>` has the following syntax:

```text
RULE <label>? <term> <meaning>* <message>* <violation>?
```

#### Syntax of labels

A `<label>` is optional. It can be a single word or a string \(enclosed by double brackets\) followed by a colon \(`:`\).

###### Term

A term can be any of:

- Term BinaryOperator Term
- UnaryOpPre Term
- Term UnaryOpPost
- a \(reference to a\) relation \(including an optional signature, when required to disambiguate\):
  - A relation by name
  - `I` \(the Identity relation\)
  - `V` \(carthesian product\) Note that this can also be used to denote the empty relation, by using the unary negation operator: '-v'
  - A singleton term \(the value of an atom\)
- a term enclosed in brackets.

The [semantics of terms](./terms) is documented in a separate page.

######### Operators

The following operators are available to build expressions:

- Binary operators
  - equivalence: `=`
  - composition: `;`
  - inclusion: `|-`
  - intersection: `/\`
  - union: `\/`
  - difference: `-`
  - left residual: `/`
  - right residual: `\`
  - diamond: `<>`
  - relative addition: `!`
  - cartesian product: `#`
- Unary operator \(pre-operator\)
  - complement: `-`
- Unary operators \(post-operator\)
  - conversion \(flip\): `~`
  - Reflexive, transitive closure: `*` \(Kleene star\) 
  - transitive closure: `+` \(Kleene plus\)

###### MEANING\*

The meaning of a rule can be written in natural language in the Meaning part of the RULE statement.  
It is a good habit to specify the meaning! The meaning will be printed in the functional specification.  
The meaning is optional.

######### Syntax

```text
MEANING Language? Markup? <text>
```

The `<text>` part is where the the meaning is written down. We support both:

- a simple string, enclosed by double quotes
- any text, starting with `{+` and ending with `-}`

The optional language is specified as

- `IN ENGLISH` or
- `IN DUTCH`.

The optional Markup is one of :

- `REST` \(Restructured text\)
- `HTML`
- `LATEX`
- `MARKDOWN`

If you need specific markup, there are several options to do so. The default markup is used, but you can override that here. We rely on [Pandoc](http://pandoc.org/) to read the markup.

###### MESSAGE\*

Messages may be defined to give feedback whenever the rule is violated. The message is a predefined string. Every message for a rule should be for another Language.

```text
MESSAGE Markup
```

###### VIOLATION?

A violation message can be constructed so that it gives specific information about the violating atoms:

```text
VIOLATION (Segment1,Segment2,... )
```

Every segment must be of one of the following forms:

- `TXT` String
- `SRC` Term
- `TGT` Term

A rule is violated by a pair of atoms \(source, target\). The source atom is the root of the violation message. In the message the target atoms are printed. With the Identity relation the root atom itself can be printed. You can use a [term](./terms) to print other atoms.
The two examples below define a violation of the rule that each project must have a project leader.
The first prints the project's ID, the second the project's name using the relation projectName:

`VIOLATION ( TXT "Project ", SRC I, TXT " does not have a projectleader")`

`VIOLATION ( TXT "Project ", SRC projectName, TXT " does not have a projectleader")`

#### The violation type of a rule {#violation-types}

A violation of a rule is a pair of atoms.
A process rule is a rule that a role maintains or that has a statement [`SIGNAL r TO <term>`](#signal).
A process rule `r` defines a [product type](#product-types) `VIOL_r`, the violation type of `r`, of which the atoms are the violations of `r`.
For such a rule of which the term has the signature `[A*B]`, a script that [uses actors](./actors-and-violations.md#using-actors) contains without stating it:

```text
CONCEPT VIOL_r (SRC : A, TGT : B)
CLASSIFY VIOL_r ISA Violation
```

- `SRC` gives the left atom of a violation and `TGT` the right atom. Both are reserved words that a script uses as the name of a relation: `SRC[VIOL_r*A]` and `TGT[VIOL_r*B]`.
- The population of `VIOL_r` is the set of violations of `r`: `SRC~;TGT` equals the violations of `r`, and every violation has one atom. The application keeps it so; a user does not create or delete an atom of a violation type.
- `Violation` is a concept that Ampersand defines. Its relations apply to the violations of every rule: `causer` gives the actor who caused a violation, `liesWith` the actors and the roles with whom it lies, and `arose` the moment at which it arose; with `take` a user reserves a violation.
- An invariant and a rule that the ExecEngine restores have no violation type. A violation of an invariant exists within the transaction that causes it, which the application refuses, and the ExecEngine restores its rules within the transaction, so neither leaves a violation that someone can refer to.
- A script that declares a concept `VIOL_r` itself refers to the violation type of `r`. A declaration with the components `SRC` and `TGT` states what the script contains already. For a declaration without components the compiler warns that this concept holds the violations of `r`.
- A process rule has a name, so its violation type has one too.
  That name does not start with `AND`: the violation type of a rule `ANDgate` would be `VIOL_ANDgate`,
  and the ExecEngine of a prototype reads `_AND` as the separator between two atoms,
  while an atom that the prototype makes has the name of its concept in front.
- The name of a violation type is the only [name with an underscore](./how-to-read-syntax-statements.md#symbols) that a script writes.

#### ROLE MAINTAINS

By default rules are invariant rules.
A rule that a role maintains is a process rule:

```text
ROLE <role> (',' <role>)* MAINTAINS <rule> (',' <rule>)*
```

Every user in a role that maintains a rule sees all of its violations.
A role that only maintains rules is a role of the application like any other: a user can take it, also when no interface is meant for it.
`ROLE ExecEngine MAINTAINS <rule>` makes a rule an automated rule instead, which the ExecEngine keeps true.

#### SIGNAL {#signal}

The statement `SIGNAL` says with whom the violations of a rule lie.

```text
SIGNAL <rule> TO ROLE <role> (',' <role>)*
SIGNAL <rule> TO <term>
```

`SIGNAL r TO ROLE R` means what `ROLE R MAINTAINS r` means:
role `R` maintains rule `r`, and the violations of `r` lie with `R`.

In `SIGNAL r TO <term>` the term has the type `[VIOL_r*Actor]`.
It starts at the [violation type](#violation-types) of `r` and ends at `Actor`, the concept of the users of the application, which Ampersand defines.
For a violation of `r` the term gives the actors with whom that violation lies.
A statement names one rule, because the type of the term depends on the rule.
The statement makes `r` a process rule, with or without a role that maintains it.
If a role maintains `r`, the role says which users may have a violation, and a violation for which the term gives no such user lies with the role.
If no role maintains `r`, a user may have a violation when a role of that user has an interface that shows it,
and the application refuses a transaction that makes a violation lie with any other user.

```text
RULE approved : I[Request] |- isApproved
ROLE Manager MAINTAINS approved
SIGNAL approved TO SRC;department;head
```

The term reads from a violation of `approved` to its request, to the department of that request, to the head of that department.
[Actors and violations](./actors-and-violations.md#with-whom-a-violation-lies) says how the application places a violation and what the compiler refuses.

## Role hierarchies {#role-hierarchies}

#### Purpose

Roles in an information system often share most of their rights.
A functional maintainer and a technical maintainer, for instance, both need every interface for maintainers.
Without a hierarchy, every interface lists all of these roles after `FOR`, and every list must change when a role is added.
A role hierarchy states once that a role has everything another role has.

#### Syntax and meaning

```
<roleIsa> ::= ROLE <role> (',' <role>)* ISA <role>
```

The statement `ROLE FunctionalMaintainer, TechnicalMaintainer ISA Maintainer` means that each of the two roles has everything `Maintainer` has:
the interfaces for `Maintainer` and the rules that `Maintainer` maintains.
The hierarchy is transitive.
With `ROLE Maintainer ISA User` as well, a functional maintainer also has everything a user has.
A role cannot be ISA itself, not even through other roles, so the compiler refuses a cycle in the hierarchy.

```
ROLE FunctionalMaintainer, TechnicalMaintainer ISA Maintainer
ROLE Maintainer ISA User
ROLE Auditor ISA User
ROLE Maintainer MAINTAINS personHasName
```

In this example the functional and the technical maintainer both see the violations of `personHasName`, because `Maintainer` maintains that rule.
A role whose name on the screen holds spaces gets a label, as in `ROLE FunctionalMaintainer LABEL "Functional Maintainer" ISA Maintainer`;
a role name in double quotes is still accepted, with a warning that it is deprecated.

#### Role terms after FOR

After `FOR`, an interface lists role terms, separated by commas.
A role in a role term stands for itself and for every role that is ISA that role, directly or through other roles.
The operators `\/`, `/\` and `-` combine those sets of roles by union, intersection and difference, and a comma is a union as well.
`\/` and `/\` need brackets when they are combined, `-` binds more strongly than both, and a second `-` needs brackets, as in `(User - Maintainer) - Auditor`.
With the hierarchy of the example above, these interfaces are for the following roles:

| after `FOR`                                       | the interface is for                                                     |
| ------------------------------------------------- | ------------------------------------------------------------------------ |
| `User`                                            | `User`, `Maintainer`, `FunctionalMaintainer`, `TechnicalMaintainer`, `Auditor` |
| `User - TechnicalMaintainer`                      | `User`, `Maintainer`, `FunctionalMaintainer`, `Auditor`                  |
| `Maintainer \/ Auditor`                           | `Maintainer`, `FunctionalMaintainer`, `TechnicalMaintainer`, `Auditor`   |
| `Maintainer /\ (FunctionalMaintainer \/ Auditor)` | `FunctionalMaintainer`                                                   |
| `(User - Maintainer) - Auditor`                   | `User`                                                                   |

A difference can thus exclude a role from an interface that it would otherwise have through the hierarchy, as `User - TechnicalMaintainer` does.
An interface without `FOR` is for every role, so a role term that stands for no role at all, such as `Maintainer - User`, is an error.

The compiler computes the roles of each interface when it compiles the script, and the application then admits a user to an interface when one of the user's active roles is among them.
A difference therefore excludes a role and not a person:
a user who has both `User` and `TechnicalMaintainer` active can use an interface `FOR User - TechnicalMaintainer` through the role `User`.

## The ENFORCE statement {#the-enforce-statement}

#### Purpose

The purpose of this statement is to automatically modify the population of a relation based on rules.

#### Syntax

Since ampersand 4.4.0 the syntax of this statement is:

```
ENFORCE (<name> <label>? :)?
        <RelationRef> <type>?
        <operator>
        <Term>
```

The `<operator>` can be one of **`:=`**, `:<`, or `>:` .

The `<name>` is optional. Give an ENFORCE statement a name when you want to document why it exists, because a [PURPOSE statement](#the-purpose-statement) refers to it by that name. The optional `<label>` works as it does for a [rule](#the-rule-statement).

This statement may occur anywhere within a context, either inside or outside a pattern.

#### Semantics

This statement means the population of the relation will automatically be kept respectively equal ( **`:=`**), a subset (`:<`) or a superset (`>:`) of the population of the given [term](./terms).

#### Examples

```
ENFORCE r := s;t
{- Ampersand will keep the population of the relation r equal to the population
   of the term s;t . It will do so by changing the contents of r
   without affecting the contents of s;t .
   The effect can be observed in the prototype.
   This statement ensures that the rule `r = s;t` is continuously enforced.
   (by populating or depopulating `r`, as necessary).
-}
```

```
ENFORCE canDrive :< hasCar /\ hasDriverLicence
{- Ampersand will keep the population of the relation canDrive smaller than
   the population of the term hasCar /\ hasDriverLicence .
   It will do so by deleting pairs from the contents of canDrive
   without affecting the contents of hasCar /\ hasDriverLicence .
   So, whenever a person can drive, that person needs to have a car and a driver licence.
   However, if that person has both these assets, it is still possible that he/she
   cannot drive.
   This statement ensures that the rule `canDrive |- hasCar /\ hasDriverLicense` is continuously enforced
   (only by depopulating `canDrive` whenever necessary).
-}
```

```
ENFORCE mayDrive LABEL "Only licensed car owners drive" : canDrive :< hasCar /\ hasDriverLicence
PURPOSE ENFORCE mayDrive
{+ Driving without a car or without a driver licence is not allowed,
   so the system withdraws the permission to drive as soon as either one is missing.
+}
```

#### Derived relations as views {#derived-relations-as-views}

A relation that an `ENFORCE r := term` statement defines is a derived relation: its population is a function of other relations. The prototype realises such a statement in one of two ways.

By default the relation is a stored table, and the ExecEngine keeps it equal to the term: after every transaction it computes which pairs are missing and which are superfluous, and inserts or deletes them. The table is a copy that lags behind until the ExecEngine has run, and keeping it costs time in every transaction that touches a relation of the term.

With the compiler option `--derived-views` the relation is a database view on the SQL of the term. A view is computed by the database when a query reads it, so it can never lag behind, nothing maintains it, and the ExecEngine has nothing to do for it. Every rule and interface reads the view as it read the table. A view cannot be written: an interface field on such a relation is read-only, a `POPULATION` of it is not possible, and an `{EX} InsPair` or `DelPair` on it fails. The compiler warns where a script asks for such a write.

A derived relation stays a stored table, with a warning that says why, when a rule reads it and the database would compute its view in full, when an interface field reads it and its definition holds a closure, when another `ENFORCE` statement writes the same relation (a view takes no extra pairs), when a `POPULATION` statement gives it pairs of its own, when its definition refers to itself directly or through other derived relations (SQL has no such view), when it belongs to a context on another database, or when it is named in the option `--materialize`. That last option is the way to keep a relation stored on purpose, and `--view` names a relation that is a view in spite of what reads it. The cost of a view is behind the first two reasons. A view whose SQL is one `SELECT` is merged by the database into every query that reads it, so it costs what the term costs at that place; read for one atom, it costs about 0.03 ms more than a stored table, at every size. A view whose SQL holds a set operation (a union) or a recursion (a closure, `*` or `+`) cannot be merged: inside a join the database computes it in full, as a temporary table without an index, every time, and a rule that joins such a view makes every transaction that touches it 3 to 10 times slower than the same rule on the stored table. So the compiler keeps such a relation stored when a rule reads it, directly or through another view; a union that only an interface field reads stays a view, because the database filters it per atom, and a closure that an interface field reads stays stored, because the database recomputes the whole closure for every atom. The decision is taken for all derived relations together, until it is stable: a relation that stays stored can make a view that reads it mergeable. The compiler reports for every derived relation whether it is a view or a stored table, whether the database merges the view, and how many rules read it; the measurements are in the design-choice register of the compiler (`memorybank/derived-views/`, DC-2 and DC-4, and the experiment next to them).

A prototype framework that does not know views installs and reads such a prototype, but cannot delete an atom that occurs in a derived relation, because it writes to every relation of the atom's concept; a framework that reads the field `storage` of `relations.json` skips the views. The option is off until such a framework is the common one.

#### Miscellaneous

- Both the sources and the targets of the relation and the term must match. An error message is given otherwise.
- The relation must be specified in order to use it here, as is the case with any relation used in a term.


## The IDENT statement
#### Purpose:

This statement is a rule, which defines an identity on a concept. It is syntactic sugar for specifying a set of relations that identify atoms in a specific concept. For example, if relations `pi` and `rho` determine an atom of concept `T` uniquely, you can write:

```text
IDENT "T uniqueness" :  T (pi, rho)
```

As the IDENT statement defines a rule, it can be in the same places as any other RULE.

#### Syntax

```text
`IDENT` (<label> `:`)? <Concept> `(` <term>* `)`
```

where:

- `<label>` is the name of the rule. It can be a single word or a string \(enclosed by double brackets\). It is followed by a colon \(`:`\) to distinguish the label from the concept that follows.
- `<Concept>` is the name of the Concept for atoms of which the rule specifies an identity
- Between brackets are [terms](./terms) whose source concept must be `<Concept>`. This is enforced by the type system.

#### Informal Semantics

```text
IDENT RuleName : C (e1, e2, ...)
```

translates into the following rule:

```text
  RULE RuleName :  {e1}<>{e1}~ /\ {e2}<>{e2}~ /\ ... |- I[C]
```

Note that

- Since for every `e` that is univalent and total `e<>e~` equals `e;e~`, so if `e1`, `e2`, ... are all univalent and total, the rule is equivalent to:

   ```text
      RULE RuleName :  {e1};{e1}~ /\ {e2};{e2}~ /\ ... |- I[C]
   ```

- in case every `e` is univalent but not total, you should use the `IDENT` statement \(or the rule that it implements\), because that also works when an `e` is not populated.

## The VIEW statement
#### Purpose

A `VIEW` defines how the atoms of a concept are presented to a user. Every atom has an internal identifier, which the runtime generates. These identifiers are meaningless to users \(e.g. `Rule_1a2b3c` or a long hash\). A `VIEW` replaces that identifier with a human-readable representation, such as a name, a signature, or a composed sentence.

:::tip Design principle: never show internal identifiers
Internal atom identifiers are an implementation detail. Showing them in a user interface is confusing at best and a data-leak at worst. **In a production interface, every concept whose atoms are visible to users should have a `DEFAULT` view that renders a readable representation.** Reserve raw identifiers for debugging or educational purposes only.

Wherever the prototype shows a meaningless key \(an "ugly id"\), the cause is a concept without a default `VIEW`. The cure is to add one, for example `VIEW Rule : Rule(name)`.
:::

#### Syntax

There are two equivalent notations. The compact \(legacy\) notation is always a default view:

```text
`VIEW` (<label> `:`)? <Concept> `(` <segment> (`,` <segment>)* `)`
```

The extended notation adds the `DEFAULT` keyword, optional segment labels, and the option to render through an HTML template:

```text
`VIEW` (<label> `:`)? <Concept> `DEFAULT`? (`{` <segment> (`,` <segment>)* `}`)? (`HTML` `TEMPLATE` <filename>)? `ENDVIEW`

<segment> ::= (<label> `:`)? <term>
            | (<label> `:`)? `TXT` <text>
```

where:

- `<label>` after `VIEW` is the name of the view. A concept may have at most one `DEFAULT` view, plus any number of additional named views.
- `<Concept>` is the concept whose atoms the view presents. The source of every `<term>` in a segment must be `<Concept>`; this is enforced by the type system.
- A `<segment>` contributes one piece of the presentation: either the target atoms of a `<term>` \(typically a `name`/`label` relation\), or a literal `TXT` string. Segments are concatenated in order.
- `DEFAULT` marks the view as the one used automatically wherever atoms of `<Concept>` appear without an explicitly named view. The compact notation is `DEFAULT` implicitly.
- `HTML TEMPLATE <filename>` renders the atom through a [custom VIEW template](../../prototype/guides/creating-custom-view-templates) instead of plain text.
- `ENDVIEW` closes the extended notation. It is **required** whenever you use the extended notation \(i.e. whenever you write `DEFAULT`, the `{ … }` segment block, or `HTML TEMPLATE`\). The compact notation has no `ENDVIEW`.

:::caution Forgetting `ENDVIEW` gives a misleading error
The parser tries the extended notation first and silently falls back to the compact \(legacy\) notation if it does not match. So when you use `DEFAULT` or `{ … }` but forget the closing `ENDVIEW`, the extended notation fails to parse and the error is reported against the *legacy* grammar — which expects `(` and does not know `DEFAULT`. You then get a confusing message such as:

```text
unexpected keyword "DEFAULT", expecting symbol '('
```

even though `DEFAULT` is perfectly valid. The cure is to close the view with `ENDVIEW` \(and to wrap the segments in `{ … }`, not `( … )`\). For example, `VIEW Account : Account DEFAULT { uid : accUserid }` fails this way, whereas `VIEW Account : Account DEFAULT { uid : accUserid } ENDVIEW` is accepted.
:::

#### Semantics

- The **default view** of a concept is applied automatically: in interface fields, in box headers, in `LINKTO` links, and in dropdown selections. Adding a default view therefore removes ugly ids everywhere at once, without touching any `INTERFACE`.
- A **named \(non-default\) view** is used only where it is referenced explicitly, e.g. as `someTerm <ViewName>` in an interface field, or as the view of an [`FILTEREDDROPDOWN`](#filtereddropdown).
- A view is applied per atom. If a segment's relation is not populated for a given atom, that segment contributes nothing, so make sure the relation you use as a label is populated \(ideally `[UNI]` and `[TOT]`\) for the atoms that will be shown.

#### Examples

```text
VIEW Concept  : Concept(name)                              -- default view: show the concept's name
VIEW Rule     : Rule(name)
VIEW Relation : Relation(name)                             -- removes ugly ids for relations
VIEW PersonView : Person(firstName, TXT " ", lastName)    -- a composed sentence
VIEW Account  : Account DEFAULT { "uid" : accUserid } ENDVIEW
VIEW PersonEmail : Person                                 -- a named (non-default) view,
   { email : personEmail } HTML TEMPLATE "View-Email.html" ENDVIEW   -- used as: someTerm <PersonEmail>
```

#### Good practice

- Give every user-visible concept a `DEFAULT` view. A good default representation is the concept's name, a relation's name plus its signature, or another short, unique, human-readable property.
- Use a label relation that is populated for the atoms you display. An unpopulated label relation yields a blank field, which is as confusing as an ugly id.
- Keep raw identifiers out of production interfaces. If you need them for debugging, put them in a separate interface that is restricted to a developer role.

## The POPULATION statement

#### Purpose

To store data in a database corresponds to populating the relations in a context. Atoms are the data and pairs of atoms are inserted and deleted during the lifetime of a relation.

#### Description

All pairs in a relation are called the population of that relation. All atoms in a concept constitute the population of that concept. The population of all relations and concepts in a context make the population of that context.

There are two ways to populate a concept with atoms:

- A `POPULATION` statement defines the initial population of a concept or a relation.
- An `INCLUDE` statement defines the initial population from an xlsx-file \(i.e. an Excel speadsheet\)

[Using spreadsheets](#population-in-spreadsheets) to define an initial population allows you to work with larger populations. Often you can use an existing spreadsheet and adapt it to become acceptable as Ampersand input.

#### Syntax

You can define atoms separately and you can define the pairs in a relation. Both methods result in added population for each concept.

```text
POPULATION Tree CONTAINS
    [ "Oak"
    , "Birch"
    , "Willow"
    ]
```

```text
POPULATION personBank[Person*Bank] CONTAINS
    [ ("John", "ING")
    , ("Jane", "TRIODOS")
    ]
```

The list of pairs is a comma-separated list between square brackets. Pairs are comma-separated pairs between round brackets. Each atom is enclosed in double quotes.

#### Population in spreadsheets

In this section we will make an Ampersand script that is based on an existing spreadsheet. This technique is useful for quickly adding population to an information system. Ampersand has a facility that allows you to import existing .xlsx files with minimal changes.

###### Theory: tables vs. binary relations

We can consider Ampersand as a finite system of relations. Every relation is a set of \(ordered\) pairs and each pair contains two atoms. However, in the real world we also store information in wider tables, as we do in spreadsheets and relational databases. Here is the trick. If we have two pairs that share the same left atom, e.g. \(1, Abraham\) and \(1, Lincoln\), we can put them in the same row. Using the same trick, we can interpret a row in a spreadsheet as a number of pairs.

######### Example

Let us look at an example:

|     | firstname | lastname   | birth             |
| :-- | :-------- | :--------- | :---------------- |
| 1   | Abraham   | Lincoln    | February 12, 1809 |
| 2   | Barack    | Obama      | August 4, 1961    |
| 3   | Calvin    | Coolidge   | July 4, 1872      |
| 4   | Dwight    | Eisenhower | October 14, 1890  |

Since Ampersand works with relations, it must represent this table as relations. Three relations can do the job in the following manner:

```text
POPULATION firstname[President*Name] CONTAINS
  [ ("1", "Abraham")
  , ("2", "Barack")
  , ("3", "Calvin")
  , ("4", "Dwight")
  ]

POPULATION lastname[President*Surname] CONTAINS
  [ ("1", "Lincoln")
  , ("2", "Obama")
  , ("3", "Coolidge")
  , ("4", "Eisenhower")
  ]

POPULATION birth[President*Date] CONTAINS
  [ ("1", "February 12, 1809")
  , ("2", "August 4, 1961")
  , ("3", "July 4, 1872")
  , ("4", "October 14, 1890")
  ]
```

Notice that the column names in the table correspond with the relation names in Ampersand. In the table we call them "attributes". So it makes sense to say that a relation in Ampersand can correspond with an attribute in a table.

###### Practice: how to prepare a spreadsheet

In theory, the population of the Hawaii-script might just as well be given in a spreadsheet. This works in practice too. It looks like this:

| \[Subject\]     | pass      | required    |
| :-------------- | :-------- | :---------- |
| Subject         | Student   | Destination |
| Surfing         | Brown     | Hawaii      |
| Surfing         | Conway    |             |
| Latin           | Brown     | Rome        |
| World Religions | Applegate |             |
| World Religions | Brown     | Rome        |

Please copy this in a spreadsheet of your own. The element in the first column with square brackets tells Ampersand that a new table starts. The first row contains relation names. The second row contains concept names. The rows that follow contain pairs. Ampersand reconstructs those pairs as in the example above.

###### Reusing existing data

In practical applications, you might want to reuse data from existing spreadsheets. People tend to have lots of "informal administration" in spreadsheets, which gives you access to authentic population. Surely you need that data organized in rows, but fortunately that is reasonably common. In such cases, you just add two lines above each table to inform Ampersand about the relations that are populated. In other cases, you have some work organizing the spreadsheet for importing it.

:::tip

Save your spreadsheet as a regular `.xlsx` Excel worksheet. Remember that the extension `.xlsx` is no guarantee because Excel uses the same extension, `.xlsx`, for the Strict Open XML format. The Ampersand compiler does not read Strict Open XML files properly. (more details in [#1560](https://github.com/AmpersandTarski/Ampersand/issues/1560))

:::

###### Uploading your spreadsheet

You will find the Excel import function in the menu bar on the top right of your screen:

![](../assets/screenshot-import.png)

This is what your upload screen looks like:

![](../assets/screenshot-upload-excel.png)

You can upload one or more .xlsx-files by dropping them in the drop zone or by selecting them. You have to upload the population with the green

_Upload_

button. At that time, all population from the .xlsx-file is added to the context and checked for inconsistencies. As a result, you may get errors when uploading. Only error-free spreadsheets will be uploaded successfully. As long as an error remains, the population in your context will not change.

###### Assignment

Make a population of your own for the Hawaii-script and put it in a .xlsx spreadsheet. As described above. Make sure to delete the population statements from your Hawaii source code, to make sure that you get to see the population from your .xlsx-file. Generate a prototype from your Hawaii-application, upload your population in Excel and play around with the results.

###### What have you learned?

After finishing your assignment, you have learned:

- to upload population to your Ampersand application in the form of a spreadsheet in .xlsx-format;
- to understand how a `POPULATION`-statement relates to the contents of a spreadsheet;
- that the contents of the spreadsheet is added to the population of your context, provided this does not lead to any conflict.

#### Purpose

Patterns are meant to isolate discussions and make solutions reusable, as known from [design patterns](http://en.wikipedia.org/wiki/Design_pattern).

#### Description

A pattern is a set of [rules](#the-rule-statement) that describes a theme or a general reusable solution to a commonly occurring problem.

For instance, if specific concerns about security arise, you might want to discuss this with stakeholders in security. With them you can discuss which rules in particular constitute your solution. Divide your problem in smaller pieces and discuss each piece with just the right stakeholders. This allows you to go deeper by talking to the right people. It saves time as well by freeing others from having to participate. An even larger benefit arises if you reuse patterns that have been discussed and scrutinized before. The best thing comes once your stakeholders agree. By that time, your pattern represents their agreement formally in Ampersand, so you can use it in the larger context of the information system.

#### Example

```text
PATTERN Security

RELATION required[Subject*Destination]
MEANING "A subject that you must have passed to qualify for the school trip to a destination"

RELATION pass[Subject*Student]
MEANING "The subjects that have been passed by specific students"

RELATION attends[Student*Destination]

PURPOSE RULE guardPrerequisites
{+ This rule prevents students from registering for a trip
without having passed the required courses. +}
RULE guardPrerequisites : attends;required |- pass

ENDPATTERN
```

## The INTERFACE statement

#### Purpose

Interfaces are meant to expose functionality and data from a [context](#the-context-statement), to let users or information systems interact with the system by creating, reading, updating, and deleting data.

#### Description

An interface is a component of an information system that exposes functionality and data from a [context](#the-context-statement), to let users or information systems interact by creating, reading, updating, and deleting data. The first [example](../examples#example-interface-structure) introduces a simple interface informally. Another [example](../examples#interface-introductory-example) introduces the main features of an interface with nested interfaces.

A _interface_ is a component of an information system. During the time that this interface can actually be used, we say it is _deployed_. We also call this the _lifetime_ of a interface. A typical instance of a interface is a user interface based on HTML-CSS that runs in a browser. But an application program interface \(API\) that serves other computers with web services is a perfectly valid instance as well.

#### Syntax and Meaning {#syntax-of-interface-statement}

Since Ampersand 6, an interface stands outside every `CONTEXT` block.
It has a declaration, which says what the interface shows, and a use, which says on which context it runs and for which roles.
Mostly one statement gives both.
The declaration is identical for user interfaces (`INTERFACE`) and application programming interfaces (`API`).

```
TRANSACTIONAL? INTERFACE <name> <use>? : <term> <crud>? <view>? <subinterface>?
TRANSACTIONAL? API       <name> <use>? : <term> <crud>? <view>? <subinterface>?

INTERFACE <name> <use>

<use> ::= ON <context> (FROM <filename>)? (FOR <roleTerm> (',' <roleTerm>)*)?
```

A declaration with `<use>` is short for the declaration without it, followed by the statement `INTERFACE <name> <use>`.
That separate statement lets one declaration run on more than one context.
The use puts the interface on the back-end of the context after `ON`.
`FROM` names the file in which that context stands, and is left out if it is the same file.
A use finds its declaration in the file in which the use stands, or in a file that the context brings in with `INCLUDE`.
The names in the declaration are those of the context after `ON`, and the compiler checks the declaration for every use.
[Interfaces](./interfaces.md#syntax-of-interface-statements) gives an example.

The name of an interface must be unique among the interfaces on a context. The [term](./terms) defines the atoms to which the interface can be applied. The (optional) crud annotation constrains the possible interactions a user can do. The (optional) views determine what the interface will look like. If no view is specified, the interface will look like the screenshot above. Finally the sub-interface contains all the contents, i.e. the fields, field names and the constraints on them.

The hierarchy of boxes in an interface comes from the following (recursive) syntax of `<subinterface>`.

A sub-interface may be defined on the spot (by `<boxKey> <box>`) or it may link to another interface to reuse its structure:

```
<subinterface> ::= <boxKey> <box>
                 | LINKTO ( INTERFACE | API ) <name>
```

The boxKey is meant to tell the front-end application what the interface looks like. The compiler uses templates to adapt an interface to specific needs regarding its HTML structure.

```
<boxKey> ::= BOX '<' <htmlname> '>'
           | BOX
```

If no htmlname is specified, Ampersand uses `BOX <FORM>` by default.

A box is simply a list of interface items (`ifcItem`) separated by commas. Each interface item specifies a field in the interface or a sub-interface.

```
<box> ::= '[' <ifcItem> ( ',' <ifcItem> )* ']'
```

Each interface item has a label that must be unique within the box. After the colon there is either a term or a text. The term specifies which data is related to the field it specifies if it has no sub-interface. If it does, it specifies the atoms on which the box is applied.

```
<ifcItem> ::= <label> ':' <term> <crud>? <view>? <subinterface>?
            | <label> ':' <text>
```

You can specify that an interface is available only to actors (i.e. computers or persons) in a specific role.

```
<forRoles> ::= FOR <roleTerm> (',' <roleTerm>)*
<roleTerm> ::= <roleTerm2> (('/\' <roleTerm2>)+ | ('\/' <roleTerm2>)+)?
<roleTerm2> ::= <roleTerm3> ('-' <roleTerm3>)?
<roleTerm3> ::= <rolename> | '(' <roleTerm> ')'
```

A role term combines roles with `\/`, `/\` and `-`, and a role stands for itself and the roles that are ISA it; see [role hierarchies](#role-hierarchies).

#### Using an interface

On the user screen each atom is displayed in some form as data. If an interface exists for that atom, that is shown to the user as a hyperlink to which you can navigate.

When running an application in your browser, you are watching one user interface at any given moment in time. Each hyperlink on your screen represents an atom to which some interface applies. To navigate to that user interface, you click on the hyperlink. You will see the interface being applied solely to the atom you just clicked. To determine the atom\(s\) to which an interface applies, each interface has an _interface term_.

Further examples:

- a [client interface](../examples#interfaces-example-client) to allow clients of a web shop to change their name and address and show them status information of their orders;
- a [login interface](../examples.md#interfaces-example-login) to demonstrate how to get different interface structures under varying conditions.

### CRUD annotations

CRUD annotations are used in interfaces to constrain the functionality of fields and boxes in an `INTERFACE`-statement. This allows you to minimize the functionality for your users, to design for easy learning.

Each CRUD annotation comes right after a [term](./terms.md), so we can always refer to "the term" to which a CRUD annotation belongs. A CRUD annotation constrains the things your user can do with the target atoms and the pairs of its term.

The CRUD-annotation specifies Create, Read, Update, and Delete rights for the term it follows. Capital = allowed, Non-capital = not allowed. CRUD is the default, so if you specify nothing, everything is allowed. The following interface definition illustrates this.

```
INTERFACE Overview : "_SESSION"                  cRud
BOX <TABS>
     [ Students : V[SESSION*Student]             cRuD
       BOX <TABLE>
                [ "Student" : I[Student]         cRud
                , "Enrolled for" : isEnrolledFor cRUD
                , "Course" : takes CRUD
                ]
     , Course : V[SESSION*Course]                cRuD   -- used for a box
       BOX <TABLE>
                [ "Course" : I                   cRud   -- used for a field
                , "Modules" : isPartOf~                 -- CRUD is default
                ]
     , Modules : V[SESSION*Module]               cRud
       BOX <TABLE>
                [ "Modules" : I                  cRuD
                , "Course" : isPartOf            cRUd
                , "Students" : isEnrolledFor~    CRUD
                ]
     ]
```

The user interface defined by this interface is shown as a screenshot below. Notice that the lowercase r in the annotation of the Students box prevents showing the underlying box. The full CRUD functionality in Course yields 'create' functionality (the green plus-button), 'remove pair' functionality (red minus button), and 'delete atom' functionality (the red trash can button). The lowercase c, u, and d in the Modules box prevents displaying that functionality in the user interface.

![Column-oriented layout of a user interface with columns in each row](<../assets/COLS layout example.png>)

The next sections give some more detailed information on the runtime semantics for CRUD annotations as implemented in Ampersand.

###### Create

| CRUD | for a box                                                                                                                                                                               | for a field.                                                                                                                                                                                                                                    |
| ---- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| C    | ![Creating atoms is done by pressing the + button](../assets/box-crud-create.png) A + (plus) button is displayed that lets you create a new atom, but only if the box-term is editable. | ![Creating atoms is done by pressing the + button](../assets/create-field.png) Enter a new atom and a `+` button appears. Click the + to add that atom to the listed set of atoms. If you enter an atom that exists (Peter), you can select it. |
| c    | Atoms cannot be created                                                                                                                                                                 | Atoms cannot be created                                                                                                                                                                                                                         |

###### Read

| Read | CRUD for boxes      |     | CRUD for fields     |
| ---- | ------------------- | --- | ------------------- |
| R    | Read is allowed     |     | Read is allowed     |
| r    | Read is not allowed |     | Read is not allowed |

###### Update

| Update | CRUD for boxes                                                                                                                                                                                                                                   | CRUD for fields                                                                                                                                                                                                                                    |
| ------ | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| U      | ![Deleting a pair is done with the - button](../assets/box-crud-update.png) Removing and/or adding a pair (src,tgt) is allowed if expr is editable and the atom exists. Deleting a pair is done with the - button; the atom will NOT be deleted. | ![Deleting a pair is done with the - button](../assets/field-crud-update.png) Removing and/or adding a pair (src,tgt) is allowed if expr is editable and the atom exists. Deleting a pair is done with the - button; the atom will NOT be deleted. |
| u      | Update is not allowed                                                                                                                                                                                                                            | Update is not allowed                                                                                                                                                                                                                              |

###### Delete

| Delete | CRUD for boxes                                                                                                                                                              | CRUD for fields                                                                                                                    |
| ------ | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------------------------------- |
| D      | ![Deleting a pair is done with the - button](../assets/box-crud-delete.png) Deleting a pair is done with the - (minus) button. Deleting an atom is done with the trash bin. | ![Deleting a pair is done with the - button](../assets/field-crud-delete.png) Delete atom (tgt) and all pairs in which it is used. |
| d      | delete not allowed                                                                                                                                                          | delete not allowed                                                                                                                 |

A top-level Update or Create are common in my own scripts, e.g. to create an overview of People and be able to create a new Person: `INTERFACE "People" : V[SESSION*Person] CRud BOX <TABLE> []`. And update is also possible.

###### Things to remember

1. The red minus is enabled by `U`. It unlinks an atom (by deleting a pair from a relation) and leaves the atom alone.
2. The red trash bin is enabled by `D`. It removes an atom and all pairs in which that atom is used.

Motivations for CRUD-functionality are found in the [GitHub discussions on CRUD](https://github.com/AmpersandTarski/Ampersand/issues?utf8=%E2%9C%93&q=is%3Aissue+label%3Acrud+) functionality.

#### Layout of user interfaces
Ampersand lets you define the structure of your interface.
It lets you place items and offers three built-in layout options, [columns](./interfaces.md#table-layout), [rows](./interfaces.md#row-layout) and [tabs](./interfaces.md#tabs-layout), which you can mix freely.
Ampersand is meant for back-end design. It offers no features for front-end design. For that purpose we advise you use contemporary front-end tools for web-based applications. Your Ampersand application is [designed to be adaptable](./architecture-of-an-ampersand-application), especially for this purpose.

## Interface templates
Templates are used to generate prototype user interfaces based on Ampersand INTERFACE definitions.
There are 3 types of templates:
1. Box template -> 
2. Atomic templates -> used for interface leaves nodes (without a user defined VIEW specified)
3. View templates -> used for user defined views

#### Example
```adl
INTERFACE "Project" : I[Project] cRud BOX           <-- the default FORM box template is used
  [ "Name"                : projectName             <-- the default atomic template for a alphanumeric type is used
  , "Description"         : projectDescription
  , "(Planned) start date": projectStartDate 
  , "Active"              : projectActive
  , "Current PL"          : pl <PersonEmail>        <-- a user defined PersonEmail view template is used
  , "Project members"     : member BOX <TABLE>      <-- the built-in TABLE box template is used
    [ "Name"              : personFirstName
    , "Email"             : personEmail
    ]
  ]
```


### FORM
The FORM template is the default BOX template.
It structures the interface like a form, with each item on a separate line, i.e. a vertical layout style.
It displays one form for each target atom. The sub interfaces are used as form fields.
This template replaces former templates: `ROWS`, `HROWS`, `HROWSNL` and `ROWSNL`.

Usage: `BOX <FORM>`

The `FORM` template has no attributes.

#### Example
The row layout uses `BOX <FORM>` to instruct the front-end application to layout the user interface one field on one row, as you would expect in a form. Here is an example of an interface, which uses the form layout on the top level.

```
INTERFACE Overview : "_SESSION"                  cRud
BOX<FORM>
     [ Students : V[SESSION*Student]             cRuD
        BOX <FORM>
                [ "Student" : I[Student]         CRUD
                , "Enrolled for" : isEnrolledFor cRUD
                , "Course" : takes               CRUD
                ]
     , Course : V[SESSION*Course]                CRUD
        BOX <FORM>
                [ "Course" : I                   cRud
                , "Modules" : isPartOf~          CRUD
                ]
     ]
```

This interface shows three rows in the user interface, **Students**, **Course** and **Modules**. The first column shows students in each of its rows. Each student is shown in the column layout. The second row shows courses in two columns, **Course** and **Modules**. Please read about [templates](#layout-of-user-interfaces) if you are curious which other ways of displaying information there are besides `BOX <FORM>`. Please read the [explanation of CRUD annotations](./interfaces.md#CRUD) if you are curious about the CRUD annotations. This is what the user will see on the screen.

![Row-oriented layout of a user interface with columns in each row](<../assets/ROWS layout example.png>)

### TABLE
The TABLE template structures an interface like a table.
Every target atoms of the interface is displayed as a row as in a table.
The sub interfaces are used as columns.
This template replaces former templates: `COLS`, `SCOLS`, `HCOLS`, `SHCOLS` and `COLSNL`.

Usage: `BOX <TABLE attributes*>`

Examples:
- `BOX <TABLE>`
- `BOX <TABLE sortable>`
- `BOX <TABLE sortable sortBy="Name">`
- `BOX <TABLE sortable sortBy="Name" order="desc">`

Possible attributes are:
| attribute | value | description |
| --------- | ----- | ----------- |
| sortable | - | makes table headers clickable so the user can sort on a column. Only applies to univalent fields |
| sortBy | sub interface label | sets the column that the table is sorted by initially. Use in combination with `sortable` |
| order | `desc`, `asc` | sets the initial sorting order. Use in combination with `sortBy`. Use `desc` for descending, `asc` for ascending (default) |

#### Example
The column layout uses `BOX <TABLE>` to instruct the front-end application to use a tabular layout in user interfaces. Here is an example of an interface, which uses the table layout.

```
INTERFACE Overview : "_SESSION"                  cRud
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

This interface shows three columns in the user interface, **Students**, **Course** and **Modules**. The first column is not readable, because the [CRUD annotation](#crud-annotations) blocks this column for reading. It would have shown students in each row, because the target of `V[SESSION*Student]`is `Student`. The second column shows courses in two columns, **Course** and **Modules**. The third column shows modules in three columns. This is what the user will see on the screen.

![Column-oriented layout of a user interface with columns in each row](<../assets/COLS layout example.png>)

### TABS
Interface template for a form structure with different tabs. For each sub interface a tab is added.
This template is used best in combination with univalent interface expressions (e.g. `INTERFACE "Test" : univalentExpression BOX <TABS>`), because for each target atom of the expression a complete form (with all tabs) is shown.

Usage: `BOX <TABS>`

The `TABS` template has no attributes.

The tab layout uses `BOX <TABS>` to instruct the front-end application to place each sub interface on its own tab. Here is an example of an interface, which uses the tab layout.

#### Example
```
INTERFACE Overview : "_SESSION"                  cRud
BOX <TABS>
     [ Students : V[SESSION*Student]             cRuD
        BOX <TABLE>
                [ "Student" : I[Student]         CRUD
                , "Enrolled for" : isEnrolledFor cRUD
                , "Course" : takes CRUD
                ]
     , Course : V[SESSION*Course]                CRUD
        BOX <TABLE>
                [ "Course" : I                   cRud
                , "Modules" : isPartOf~          CRUD
                ]
     , Modules : V[SESSION*Module]               cRud
        BOX <TABLE>
                [ "Modules" : I                  cRuD
                , "Course" : isPartOf            cRud
                , "Students" : isEnrolledFor~    CRUD
                ]
     ]
```

This interface shows three tabs in the user interface, **Students**, **Course** and **Modules**. Only one tab is shown at a time, to avoid cluttered data. This is what the user will see on the screen.

![Tab-oriented layout with column layout in tab "Modules"](../assets/untitled.png)

We have discussed the `FORM`, `TABLE`, and `TABS` layout options. Please note that these options do not change the semantics; whatever your options, Ampersand displays the same data in the same fields.

### RAW
Interface template without any additional styling and without (editing) functionality. Just plain html `<div>` elements
This template replaces former templates: `DIV`, `CDIV` and `RDIV`.

Usage: `BOX <RAW>`

The `RAW` template has no attributes. It renders each sub interface inside plain `<div>` elements, one after another.

### PROPBUTTON
Interface template that shows a button which, when clicked, sets, clears or toggles a single property-relation (a relation that is `[PROP,UNI]`).

The `PROPBUTTON` template uses two prescribed field names and one attribute:

- `"label"` — the text shown on the button.
- `"property"` — the `[PROP,UNI]` relation that the button changes. Its CRUD annotation must allow Update (a capital `U`) for the button to work.
- `action` — an attribute that determines what a click does. `toggle` (the default) flips the property, `set` always makes it true, and `clear` always makes it false.

Usage:

```.adl
expr cRud BOX <PROPBUTTON action="toggle">
  [ "label"    : expr or txt  -- text shown on the button
  , "property" : propRel cRUd -- the [PROP,UNI] relation the button changes
  ]
```

where:
- `propRel` is a `[PROP,UNI]` relation whose value is changed when the user clicks the button.
- `expr` refers to an &-expression that should be univalent;
- `txt` refers to the syntax `TXT "some text here"`.

The `action` attribute is optional; leaving it out is the same as `action="toggle"`.

| attribute | value | description |
| --------- | ----- | ----------- |
| action | `toggle`, `set`, `clear` | what a click does: `toggle` flips the property (default), `set` makes it true, `clear` makes it false |

#### Example

```.adl
INTERFACE TaskList : "_SESSION" ; V[SESSION*Task] cRud
BOX <TABLE>
  [ "Task Name" : taskName cRud
  , "Status"    : I cRud BOX <PROPBUTTON>
      [ "label"    : TXT "Mark Complete"
      , "property" : isCompleted cRUd
      ]
  ]
```

For a full reference (including troubleshooting), see the Prototype Framework documentation on [Built-in BOX Templates](../../prototype/reference-material/built-in-box-templates.md).

If these options are not enough, you can [enhance your application with your own layouts](../tutorial/interfaces.md#layout-and-widgets).

### Your own templates and widgets \(HTML and CSS\)

You don't have to put up with the [Ampersand built-in layout options](#layout-of-user-interfaces) if they don't suit your purpose. You can change most anything by including your own code snippets. \(to be documented...\).

### Atomic templates (i.e. interface leaves)

#### OBJECT
The atomic template for a leaf whose target is an object \(a non-scalar concept\). It renders each atom through the concept's `DEFAULT` [VIEW](#the-view-statement) if one exists. If the concept has no default view, the template falls back to the atom's internal identifier — the "ugly id". Define a default `VIEW` for the concept to show a readable representation instead.

#### ALPHANUMERIC, BIGALPHANUMERIC, HUGEALPHANUMERIC

#### BOOLEAN

#### DATE, DATETIME

#### INTEGER, FLOAT

#### PASSWORD

#### TYPEOFONE
Special interface for singleton 'ONE' atom. This probably is never used in an prototype user interface. 

#### FILTEREDDROPDOWN
Box template that populates a relation through a dropdown list. The user can filter the list by typing, and can create a new target atom on the fly when the typed value does not exist yet. It replaces the former templates `OBJECTDROPDOWN` and `VALUEDROPDOWN`.

`FILTEREDDROPDOWN` uses two prescribed field names:

- `"selectFrom"` — the term whose target atoms the user may choose from.
- `"setRelation"` — the relation that is filled with the chosen atom. If the relation is `[UNI]`, a newly selected atom replaces the current value; otherwise selected atoms are added.

Usage:
```
expr cRud BOX <FILTEREDDROPDOWN>
[ "selectFrom"  : selExpr
, "setRelation" : setRel cRUd
]
```

#### SELECT
Box template that populates a relation through a plain (non-filtering) select list. It uses the same two prescribed field names as `FILTEREDDROPDOWN`:

- `"selectFrom"` — the term whose target atoms the user may choose from.
- `"setRelation"` — the relation that is filled with the chosen atom.

Usage:
```
expr cRud BOX <SELECT>
[ "selectFrom"  : selExpr
, "setRelation" : setRel cRUd
]
```

### Built-in VIEW templates

#### FILEOBJECT
The purpose of this template, and the associated code, is to allow users to download and upload files.

To use: add the following statements to your script:

```
  IDENT FileObjectName: FileObject (filePath)
  RELATION filePath[FileObject*FilePath] [UNI,TOT]
  RELATION originalFileName[FileObject*FileName] [UNI,TOT]

  REPRESENT FilePath,FileName TYPE ALPHANUMERIC

  VIEW FileObject: FileObject DEFAULT 
  { apiPath  : TXT "api/v1/file"
  , filePath : filePath
  , fileName : originalFileName
  } HTML TEMPLATE "View-FILEOBJECT.html" ENDVIEW
```

#### LINKTO
This template can be used to specify the interface to which the user must navigate.

Usage:
```
  "label": expr LINKTO INTERFACE "InterfaceName"
```

where:
- `expr` is an ampersand expression, as usual
- `InterfaceName` is the name of an existing interface whose (SRC) concept matches the TGT concept of `expr`.

#### PROPERTY
The built-in VIEW template for a property. It renders a `[PROP]` relation as a boolean (a checkbox), so the user sees and edits the property as a true/false value.

## The PURPOSE statement

#### Semantics

Every thing in your model is there for a reason. A PURPOSE statement writes down that reason, so a reader of your model or of the generated documentation knows why the thing exists.

The things that can have a purpose are the context, patterns, concepts, relations, rules, identities, views, interfaces, enforcement rules, and roles. Each of them is something you define on its own, with a name. The PURPOSE statement refers to the thing by that name, so a thing needs a name before you can give it a purpose. A `RULE` or `ENFORCE` statement without a name therefore cannot have a purpose.

Other statements are part of such a thing. The `MEANING`, `MESSAGE`, and `VIOLATION` of a rule belong to that rule, the properties and the population of a relation belong to that relation, and the fields of an interface belong to that interface. A part serves the purpose of the thing it belongs to, so it needs no purpose of its own. When you feel a part needs its own reason, that often signals it deserves to be a thing of its own, with its own name.

#### Syntax

`PURPOSE` `<type of thing>` `<name>` `<language>?` `<markup>?`

`{+` `<anything>` `+}`

Where `<type of thing>` and `<name>` are the type and name of the thing that is refered to. This could be one of: `CONCEPT`, `RELATION`, `RULE`, `IDENT`, `VIEW`, `PATTERN`, `INTERFACE`, `CONTEXT`, `ENFORCE`, `ROLE`

The optional `<language>` and `<markup>` can be used to override the settings for language and markup. If omitted, these are inherited from the pattern or context where the PURPOSE statement is specified in.

#### Examples

```text
PURPOSE CONCEPT Person {+The concept Person keeps all personal data together.+}
```

```text
PURPOSE RELATION accountOwner
{+ The system shall register all accounts to an owner,
   so accounts with the same owner are linked in this way.
+}
```

```text
PURPOSE ROLE Contentmanager
{+ Somebody must see to it that only approved articles are published. +}
```

A role exists in your script when it maintains a rule (`ROLE Contentmanager MAINTAINS ...`) or when an interface is meant for it (`INTERFACE ... FOR Contentmanager`).

When defining the purpose of a relation, make sure that Ampersand can identify the relation unambiguously. If you have multiple relations `accountOwner`, add the signature to disambiguate it. For instance:

```text
PURPOSE RELATION accountOwner[Account*Owner]
{+ The system shall register all accounts to an owner,
   so accounts with the same owner are linked in this way.
+}
```

#### Markup

For the purpose of documentation, you may state the language in which you write a purpose. You may also state in which markup language you use. Examples:

```text
PURPOSE CONCEPT Person IN ENGLISH {+ The concept PERSON keeps all personal data together, which we need to comply with the GDPR.  +}
```

If you specify the language, Ampersand can restrict the documentation for the language you choose. Currently, you can only choose `DUTCH` or `ENGLISH`. The default language is English.

```text
PURPOSE RELATION accountOwner LATEX
{+ The system {\em shall} register all accounts to an owner, so accounts with the same owner are linked in this way.
+}
```

By specifying a markup language, Ampersand interprets the text as specified. If you do not specify the markup language, your text is interpreted as REStructured Text \(`REST`\). The available markup languages are `LATEX`, `MARKDOWN`, `HTML`, and `REST`.

```text
PURPOSE RULE CheckDigitCharacter
IN ENGLISH MARKDOWN
{+ This rule enforces the use of a check digit character
   as described in [ISO 7064](https://en.wikipedia.org/wiki/ISO/IEC_7064).
   This is applicatble to IBAN bank account numbers.
+}
```

## The MEANING sub-statement

A meaning is optional and is characterized by the reserved word `MEANING`. It specifies the meaning of a concept, a relation, or a rule in natural language. The meaning is used to generate documentation and is printed in the functional specification. A `<meaning>` can be any text, starting with `{+` and ending with `+}` e.g.
MEANING can be used with [CONCEPT](#the-concept-statement), [RELATION](#the-relation-statement), and [RULE](#the-rule-statement)-statements, to define the meaning of your concepts, relations, and rules.

```text
MEANING
{+ This is an example that is
   spread over multiple lines.
+}
```

The optional `<language>` is specified as

- `IN ENGLISH` or
- `IN DUTCH`.

Example :

```text
MEANING IN DUTCH {+ Dit is een voorbeeld in een (1) regel.+}
```

This is a way to override the default language \(which is English\).

Sometimes you need formatting in the meaning, such as dotted lists, italics, or mathematical symbols. For this purpose you have a choice in which syntax you specify the meaning. The optional `<markup>` is one of :

- `REST` \(Restructured text. This is the default\)
- `HTML`
- `LATEX`
- `MARKDOWN`

Example :

```text
MEANING LATEX {+This is a {\em mathematical} formula $\frac{3}{x+7}$.+}
```

Ampersand uses Pandoc to offer a choice for your markup. See [pandoc.org](http://pandoc.org/) for details.

## Miscellaneous
###Language support

#### Purpose

To generate documentation, Ampersand is language aware.

#### Description

Ampersand assigns a language to every text written as documentation, whether it is a `MEANING`, `PURPOSE` or other text except comment.

Ampersand does not recognize any language, so you must tell which language is meant. To tell Ampersand what language you use, you can append a language directive to a context, a meaning, and to a purpose statement. Currently English and Dutch are supported.

#### Syntax

A language directive has the following syntax

```text
IN <language>
```

Where `<language>` can be `ENGLISH` or `DUTCH`.

#### Semantics by example

The first example is a context declaration in which the language `ENGLISH` is specified.

```text no-check
CONTEXT Foo IN ENGLISH
...
ENDCONTEXT
```

This means that all natural language elements within this context are written in `ENGLISH`, unless specified otherwise.

The second example is a `MEANING`, which can be used in a `RULE` statement and in a `RELATION` statement. This example uses a `MEANING` in `ENGLISH`:

```text
RELATION ptpic[Pattern*Image] [UNI]
MEANING IN ENGLISH "Relation ptpic relates a pattern to the image of its conceptual diagram."
```

The language directive `IN ENGLISH` means that the meaning of the relation `ptpic[Pattern*Image]` is written in `ENGLISH`.

The third example is a `PURPOSE` statement in which the language `DUTCH` is specified.

```text
PURPOSE CONCEPT Person IN DUTCH
{+ Een persoon is een natuurlijke persoon of een rechtspersoon +}
```

This means that the contents of this purpose statement is written in `DUTCH`.

#### Additional information

Ampersand assumes that whatever is written is written in the language denoted in the language directive. It doesn't check whether that language is actually used, because it cannot recognize languages.

If a `CONTEXT` has no language directive, `IN ENGLISH` is used by default. If a `CONTEXT` has a language directive, that language will be the default language of all natural language items within that context.

If a `PURPOSE` statement or a `MEANING` has no language directive, Ampersand assumes this to be the language of its context. So, the user needs to specify a language only if it is an exception to the default.

Documentation generated by the Ampersand-compiler is written in a single language, which is specified when the compiler is called.

Documentation generated by RAP is written in `DUTCH`. Natural language items written in any other language are ignored. This is [not a mistake](https://github.com/AmpersandTarski/Ampersand/issues/702), but a feature. RAP4 only "speaks Dutch" and ignores anything else.

### Automated rules
#### Purpose

The purpose of automated rules is to resolve violations automatically when enforcement rules are insufficient for the job at hand.

#### Syntax

```text
ROLE ExecEngine MAINTAINS <label>
RULE <label> <term> <meaning>* <message>* <violation>?
```
The [RULE syntax](#the-rule-statement) is the same as for ordinary rules.
However, the violations are specified differently.
We will define the specifics by examples.
Most of the examples are taken from the demo script [Project Administration Example](https://github.com/AmpersandTarski/ampersand-models/tree/master/Examples/ProjectAdministration). You can compile and run this script, and reproduce several of the examples that follow.

#### Example \(`InsPair` and `DelPair`\)

Consider the following example:

```text
RELATION pl[Project*Person]      MEANING "A project can have project leaders."
RELATION member[Project*Person]  MEANING "A person can do actual work within a project."
RELATION coworker[Person*Person] MEANING "Two people are co-workers in a project."
```

The following rule defines coworkers. Two different persons are coworker if they work in the same project. As a person can be either a project leader or a member, we get this rule:

```text
RULE coworker = (pl\/member)~;(pl\/member)-I
```

This rule basically says that `coworker` is shorthand for the much more complicated [term](./terms) `(pl\/member)~;(pl\/member)-I`. Quite useful indeed. Now suppose this rule is satisfied in the system. Then some manager assigns a new person, Harry, to the project Zeus-III. To administer that fact in the system, he adds a pair `("Zeus-III", "Harry")` to the relation `member`. Now there is a problem. The prototype will not accept this input, because our rule is violated. For all present workers in the project now have Harry as a new coworker. That should be administered in the relation `coworker` in order to satisfy the rule.

One way to do that is to allow the manager to edit the relation coworker. This is not very convenient for that manager. He will be irritated, as he is forced to enter a number of pairs into the relation `coworker` that is equal to the number of persons in the project plus the number of projectleaders of that project. This rule is typically a candidate for automation.

We have to consider that whenever a person is added to the project, that person must be added to `coworker` as well. But when a person is discharged from the project, that person must be removed from `coworker`. We can split the rule in two, knowing that `r=s` is always equivalent to both `r|-s` and `s|-r`.

```text
ROLE "ExecEngine" MAINTAINS r1
RULE r1:  (pl\/member)~;(pl\/member)-I |- coworker
VIOLATION (TXT "InsPair;coworker;Person;", SRC I, TXT ";Person;", TGT I)

ROLE "ExecEngine" MAINTAINS r2
RULE r2:  coworker |- (pl\/member)~;(pl\/member)-I
VIOLATION (TXT "DelPair;coworker;Person;", SRC I, TXT ";Person;", TGT I)
```

Let us discuss both rules, starting with the first one. The `ROLE` statement assigns rule `r1` to the ExecEngine. The instruction for the ExecEngine is given in the `VIOLATION` string. It will be executed for each violation of rule `r1`.

Elaborating on this example, just which violations will the ExecEngine resolve? Suppose the project has Alfred and Bob on the team before Harry is assigned. This means that the relation `coworker` contains `("Alfred", "Bob")` and `("Bob", "Alfred")` for starters. When the pair `("Zeus-III", "Harry")` is added to the relation `member`, we get the following violations: `("Alfred", "Harry")`, `("Harry", "Alfred")`, `("Bob", "Harry")`, and `("Harry", "Bob")`. So, the following instructions will be given to the ExecEngine:

```text
"InsPair;coworker;Person;Alfred;Person;Harry"
"InsPair;coworker;Person;Harry;Person;Alfred"
"InsPair;coworker;Person;Bob;Person;Harry"
"InsPair;coworker;Person;Harry;Person;Bob"
```

Note that the violations of rule `r1` are precisely the pairs the ExecEngine must add to `coworker` to satisfy rule `r1`. The function `InsPair` is a predefined ExecEngine function, that adds to the population of a relation. The corresponding function `DelPair` removes pairs from the population of a relation. In the example, it is used to remove people from `coworker` that no longer share a project.

**Notes**:

* The examples use `SRC I` or `TGT I` to produce atoms that are to be inserted or deleted. However, `I` may be any [term](./terms) whose source concept is the same as that of the preceeding `SRC` or `TGT`. 
* The `SRC <term>` and `TGT <term>` is a set of pairs \(a,b\), where a is the source atom or target atom of the violation and b is a set of atoms that is the result of `<term>`. In the examples given, this set of atoms has cardinality 1 \(which is most often the case\). However, if it is empty, that is considered regular behaviour, and this will hence not result in an error. Also, if it has a cardinality &gt; 1, then `InsPair` will insert them all whereas `DelPair` will produce an error. 

#### Example \(`InsAtom`\) and \(`{EX}`\)

Consider the following example:

```text
RELATION pl[Project*Person]                     MEANING "A project can have project leaders."
RELATION project[Assignment*Project] [UNI,TOT]  MEANING "Every Assignment must apply to one project"
RELATION assignee[Assignment*Person] [UNI,TOT]  MEANING "Every Assignment must apply to one person"
```

The following rule states that for every project leader, an assignment must exist that applies to one person and one project, basically assigning that person to be a project leader for the Project.

```text
RULE RequireAssignment : pl |- project~;assignee
```

This calls for two different things: first, the automated creation of an atom in the concept `Assignment`, and second the consecutive population of relations `project` and `assignee` using this newly created atom.

This is specified as follows:

```text
ROLE "ExecEngine" MAINTAINS CreateAssignment
RULE CreateAssignment : pl |- project~;assignee
VIOLATION (TXT "{EX} InsAtom;Assignment"
          ,TXT "{EX} InsPair;project;Assignment;_NEW;Project;", SRC I
          ,TXT "{EX} InsPair;assignee;Assignment;_NEW;Person;", TGT I
          )
```

First, note that we have three consecutive statements: an `InsAtom` command followed by two `InsPair`s. Using the phrase `{EX}` in front of each statement allows the interpreter of the violation texts to recognize each individual command and its arguments. In order to ensure that you do not forget about this, you may want to consider habituating yourself to _always_ use {EX} before any function.

The first statement assigns the rule `Create Assignment` to the ExecEngine. The prototype will send all violations of this rule to the ExecEngine. The rule says that for every project with a project leader, there must be an assignment. Without that assignment, the rule is violated. The `VIOLATION` statement specifies that a new `Assignment` must be made for each violation. For that purpose, we use the predefined function `InsAtom`. This function takes a single argument, being the concept within which an atom has to be generated \(`Assignment` in the example\).

The second statement calls the `InsPair` function in order to populate the relation `project`, in the manner we described above. Note that at the position where we want to specify the newly created Assignment atom, we use the phrase `_NEW`. The third statement calls the `InsPair` function in a similar fashion, and thus populates the relation `assignee`.

Note that

* in an `InsPair` \(or `DelPair`\), the source-atom or the target-atom \(or both\) can be the keyword `_NEW`.
* the keyword `_NEW` refers to the last atom that was created by the \(last\) `InsAtom` statement that was executed in the violation.
* when using `_NEW`, the corresponding concept \(obviously\) MUST be the same as the concept as specified in the `InsAtom` statement.

Here is how it works. Suppose the pair `("Zeus-III", "Rhea")` is added to the relation `pl`, meaning that `Rhea` is being made a project leader of project `Zeus-III`. This produces a violation `("Zeus-III", "Rhea")` of the rule `Create Assignment`. The associated VIOLATION statement produces the text

```text
 {EX} InsAtom;Assignment{EX} InsPair;project;Assignment;_New;Project;Zeus-III{EX} InsPair;assignee;Assignment;_NEW;Person;Rhea
```

which is passed to the ExecEngine, which splits the text in three statements

```text
 InsAtom;Assignment
 InsPair;project;Assignment;_New;Project;Zeus-III
 InsPair;assignee;Assignment;_NEW;Person;Rhea
```

and subsequently executes them. Executing the `InsAtom` statement creates a new atom in concept `Assignment` \(let's say it is `Assignment_3495812395`. The keywords `_NEW` in the InsPair statements are then replaced by `Assignment_3495812395`, so that `("Assignment_3495812395", "Zeus-III")` is inserted into relation `project[Assignment*Project]`, and `("Assignment_3495812395", "Rhea")` is inserted into relation `assignee[Assignment*Person]`.

#### Example \(`DelAtom`\)

In our example, whenever a project participant is discharged from his task, the corresponding Assignment needs to be deleted. We can do this by means of an automated rule:

```text
ROLE "ExecEngine" MAINTAINS DeleteAssignment
RULE DeleteAssignment :  project~;assignee |- pl\/member
VIOLATION ( TXT "DelAtom;Assignment;", SRC I)
```

The function 'DelAtom' is predefined, and takes two arguments: 1. the concept from which an atom is to be deleted; 2. the actual atom to be deleted.

Note that when an atom is deleted, also every pair \(in any relation\) is deleted if either its source atom or target atom is the deleted atom.

#### Example \(`_;`\)

When you try to create or delete pairs with atoms that contain texts, you may find that some texts contain the semi-colon. When such a text is used in a violation statement, this will be interpreted as an argument separator, causing all sorts of unexpected results. This can be prevented by using `_;` rather than `;` as an argument separator. However, the ExecEngine must be made aware that this alternative argument separator is used. This is done by mentioning it immediately at the beginning of a function call, as in the below example:

```text
VIOLATION (TXT "{EX}_;InsPair_;r1_;A_;", SRC I, TXT "_;B_;", TGT I)
```

Of course, if the SRC or TGT atom is a text that contains the characters `_;`, the problem still remains...

#### Example \(`TransitiveClosure`\)

Consider the `r :: A * A [IRF,ASY]`. In relation algebra, terms such as `r+` or `r*` are allowed, designating the transitive closure of `r`. The `+` and `*` operators are currently not supported in Ampersand.

This section describes a workaround that allows you to use transitive closures.To do so, we simply define a relation `rPlus :: A * A` and/or `rStar :: A * A`, and define the following automated rules to populate these relations:

```text
 ROLE ExecEngine MAINTAINS GrowRPlus
 RULE GrowRPlus : r;rPlus \/ rPlus;r |- rPlus
 VIOLATION (TXT "{EX} InsPair;rPlus;A;", SRC I, TXT ";A;", TGT I)

 ROLE ExecEngine MAINTAINS ShrinkRPlus
 RULE ShrinkRPlus : rPlus |- r;rPlus \/ rPlus;r
 VIOLATION (TXT "{EX} DelPair;rPlus;A;", SRC I, TXT ";A;", TGT I)

 ROLE ExecEngine MAINTAINS GrowRStar
 RULE GrowRStar : r \/ r;rStar \/ rStar;r |- rStar
 VIOLATION (TXT "{EX} InsPair;rStar;A;", SRC I, TXT ";A;", TGT I)

 ROLE ExecEngine MAINTAINS ShrinkRStar
 RULE ShrinkRStar : rStar |- r \/ r;rStar \/ rStar;r
 VIOLATION (TXT "{EX} DelPair;rStar;A;", SRC I, TXT ";A;", TGT I)
```

While this works \(certainly in theory\), a practical issue is that it quickly becomes very timeconsuming as the population of `r` grows, up to an unacceptable level. Also, Ampersand prototypes have a time limit \(30 or 60 seconds\) for an ExecEngine run. In order to make transitive closures a bit more practicable \(but certainly not workable for 'real' software\), we can use the predefined ExecEngine function `TransitiveClosure`, as follows:

```text
 rCopy :: A * A
 MEANING "a copy of the relation `r`, needed to detect deletions in `r`"

 rPlus :: A * A 
 ROLE ExecEngine MAINTAINS WarshallR
 RULE WarshallR LABEL "Warshall on r" : rCopy = r
 VIOLATION (TXT "{EX} TransitiveClosure;r;A;rCopy;rPlus")
```

What this does is the following. Any time that `r` is being \(de\)populated, the rule `Warshall on r` is violated. This calls the \(predefined\) function `TransitiveClosure` with its four arguments, the result of which is that 1. the relation `rPlus` is computed as the \(smallest\) transitive closure of `r` \(using the Warshall algorithm\); 2. the relation `rCopy` is made to have the same population as `r`, thereby resolving all violations of the rule.

Note that if you want to use \(the equivalent of\) `r*` somewhere in an term, the most practical way is to use the term `(I \/ rPlus)` at that spot.

#### HELP! I got errors!

As an Ampersand user, you are used to getting error messages from the compiler. Yet, errors in rules for the Exec-engine are not signalled by the compiler. Instead, you get runtime error message that some inexperienced users find hard to work with, as it requires some knowledge of the backgrounds.

Here are some tips.
1. Most \(all?\) predefined functions check for a valid number of arguments. If the error message relates to the number of arguments,
   1. you have missed out on a `;`. The function `NewStruct` is well-known to produce this error, because of the wealth of arguments allowed. Learning and maintaining a strict discipline regarding how you write such \(e.g. `NewStruct`\) statements is a big help in preventing this error from occurring.
   2. you may have too many `;`s. Of course, you may just mistakenly having written too many `;`s. Another, less known cause is where a violation occurs on an atom that happens to be a text containing one or more `;` characters. This will cause the ExecEngine to interpret the text as multiple arguments, which \(usually\) results in an illegal number of arguments error. The cure is to use the `_;` separator rather than the `;` separator \(see the appropriate section above\).
2. Most \(all?\) predefined functions that have arguments to specify a relation definition, will check \(at runtime\) whether or not this relation is actually defined \(at define-time\). Misspellings in relation or concept names \(e.g. capitalizations\) often cause this error.
3. You should specify a relation just with its name, e.g. `project` \(not: `project[Assignment*Project]`\). The reason for this is that it \(currently\) is the ExecEngine itself that parses the violation string \(rather than the Ampersand compiler\). This very simple parser does not handle `[Assignment*Project]`-like constructs.
4. For the same reason \(simple ExecEngine parser\), there is no type checking for the ExecEngine functions. This means that you must check yourself whether or not the type of atom\(s\) you want to insert or delete match with the source or target atom of the relation you try to \(de\)populate.
5. Look at the log window to get more information on what is actually happening when the ExecEngine executes. You can turn it on by clicking on the left-most icon of the icon-list that is at the right hand side in the menu bar. There, you turn on the 'Show log window'. In the log window, you can select what you do and do not see. Options you may want to select include 'ExecEngine', 'RuleEngine' and 'Database'.
6. If everything else fails, read the error messages and log lines slowly and carefully, as they \(sometimes unexpectedly\) do provide information that may actually help you to resolve the issue at hand.

For the time that researchers are working on this problem, you will have to live with all this. It makes programming of automated rules initially error-prone and time consuming, but when you get the hang of it, it gets better. Still, the best piece of advice we can currently give here is:

* Keep automated rules simple.
* Test thoroughly.

#### Ways to run the ExecEngine \(one or more times\)

The ExecEngine currently is a simple one. Whenever it executes, it evaluates the automated rules one after another. Whenever an automated rule produces violations, the associated violation text is executed for every such violation.

While rules are most often evaluated in the order in which they are defined, you really should not make any assumptions about the evaluation order \(nor about the order in which violations of a rule are processed\). Hence, it may happen that the violations are processed 'out of order', resulting in violations of automated rules that could 'easily' have been fixed.

To overcome this issue, the ExecEngine \(by default\) simply runs itself again, until all automated rules have no violations any more, or until the maximum amount of such reruns has been reached - this limit is set to guarantee that execution terminates. The default number of maximum reruns is 10 \(decimal\). You can modify this setting in `LocalSettings.php`, , by \(including and/or\) modifying the following texts:

```text
 Config::set('maxRunCount', 'execEngine', 10);
```

For research or debugging purposes, it may sometimes be neccesary to have further control over the manner in which the ExecEngine does. There are three possibilities for running the ExecEngine:

1. Automatically. This is the default behaviour. Turning the autoRerun feature off means that the ExecEngine will always run only once when called. You can specify this in the file `LocalSettings.php`, by replacing the text `true` by `false` in the line that contains the text:

   `Config::set('autoRerun', 'execEngine', true);`

2. Manually. This is when you, as a user, clik on the `refresh/reset options` icon in a prototype, and the select `Run execution engine`. Note that if you also use logins, you must have been assigned a role that allows you to do this, or you won't see this option.
3. By using the ExecEngine function `RerunExecEngine`, which takes one argument \(an explanatory text, that is used for logging - see the example below\). Whenever the ExecEngine calls this function, a flag is set requesting a rerun. When, at the end of an ExecEngine run, this flag is set, the ExecEngine will run itself again.

Here is an example of how `RerunExecEngine` can be used to create a transitive closure:

```text
 r :: A * A [ASY]
 rStar :: A * A -- This will contain a transitive closure

 ROLE ExecEngine MAINTAINS InsPairRStar
 RULE InsPairRStar LABEL "InsPair on rStar" : r \/ r;rStar \/ rStar;r |- rStar
 VIOLATION (TXT "{EX} InsPair;rStar;A;", SRC I, TXT ";A;", TGT I
           ,TXT "{EX} RerunExecEngine;InsPair on rStar"
           )
 ROLE ExecEngine MAINTAINS DelPairRStar
 RULE DelPairRStar LABEL "DelPair on rStar" : rStar |- r \/ r;rStar \/ rStar;r
 VIOLATION (TXT "{EX} DelPair;rStar;A;", SRC I, TXT ";A;", TGT I
           ,TXT "{EX} RerunExecEngine;DelPair on rStar"
           )
```

### Current date
The runtime system of Ampersand contains a function that produces the current date. Here is an example how to use it:

```
CONTEXT CurrentDate

   RELATION sessionToday[SESSION*Date] -- or whatever the DateTime concept is called
   REPRESENT Date TYPE DATE
   ROLE ExecEngine MAINTAINS InitDate
   RULE InitDate LABEL "Initialize today's date" : I[SESSION] |- sessionToday;sessionToday~
   VIOLATION (TXT "{EX} SetToday;sessionToday;SESSION;", SRC I, TXT ";Date")

ENDCONTEXT

INTERFACE Overview ON CurrentDate : "_SESSION"[SESSION] cRud
BOX [ date : sessionToday cRuD ]

```

If you run this program, this is what you'll see

<!-- ![](../assets/image.png) -->

#### Explanation

The rule "Initialize today's date" tells us that there must be a date for every session. When your session starts, there is a session atom: `_SESSION`. The relation `sessionToday` does not relate that session atom to a date, so the rule is violated. As a consequence, the ExecEngine triggers the violation and calls the function `SetToday`. That PHP-function creates the desired link in the relation `sessionToday`. That is then displayed in the user screen.
