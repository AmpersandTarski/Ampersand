# Design choices — multi-context Ampersand

Register of design choices for systems of contexts (issue [#1509](https://github.com/AmpersandTarski/Ampersand/issues/1509), phase 2 of [#1307](https://github.com/AmpersandTarski/Ampersand/issues/1307)).
Numbers are stable and never reused; the current state stands here, the history lives in git.
The specification is `AmpersandData/FormalAmpersand/MultiContext.adl`,
and the mathematics is in the article *Multi-Context Information Systems in Ampersand* (2026).

Stef Joosten decided these choices: most of them on 6 October 2026,
and on 7 October 2026 he confirmed the ones that the AI agent had taken provisionally during the build.
Open questions sit at the bottom under "Still to decide".

## The language

**A context includes another context with a statement of its own: `CONTEXT A INCLUDES B`.
`INCLUDE "file"` keeps its meaning.**
*DC-1 · decided · 2026-10-06*

The statement stands outside every `CONTEXT` block:
`CONTEXT A, B INCLUDES C FROM "file" AS alias, D`.
`INCLUDE "file"` brings in the text of a file, which becomes part of the context in which it stands.

*Considerations:*

1. Two relations were easily confused under one keyword: a relation between files,
   which organises the text of a script, and a relation between contexts.
   FormalAmpersand itself consists of eleven files that `INCLUDE` joins into one context.
2. Every existing script relies on `INCLUDE` as a union.
   For the 207 scripts in `testing/Travis/testcases` that the compiler accepts, `memorybank/tools/compare_compiler_output.sh` reports "identical apart from printed terms" against the commit this branch started from, and no script as different. Printed terms are the comments in generated SQL and the normalisation steps in `interfaces.json` (DC-10).
3. The statement stands outside the block, so that a reader sees that it concerns more than one context.
4. Rejected: `INCLUDE "file" AS alias` inside a block, which the first build had.
   It made a file the unit of inclusion, where the unit is a context.

*Impact on the specification:* the pattern `Inclusion` of `MultiContext.adl`.

*Impact in production:* none for existing scripts.

**The words `INCLUDES`, `FROM` and `AS` are recognised by their position and are no keywords.**
*DC-2 · decided · 2026-10-07*

*Considerations:*

1. A new keyword would invalidate every script that uses the word as the name of a concept.
   The regression case `as_is_no_keyword.adl` uses all three.
2. After `CONTEXT` and a name, no context element can start with an identifier in upper case,
   so the position is unambiguous.

*Impact on the specification:* none.

*Impact in production:* none.

**The name of a context identifies the context.
Two versions of a context are two contexts.**
*DC-11 · decided · 2026-10-06*

Everything between `CONTEXT Foo` and `ENDCONTEXT` belongs to the context `Foo`.
A file can contain several contexts and several fragments of one context;
fragments with the same name are united.
The compiler identifies a context by its name together with the file after `FROM`,
which stands for the version.

*Considerations:*

1. The existing and the desired system in a migration are two versions of one context:
   both scripts say `CONTEXT Kurk`. They have a database each.
2. Ampersand makes no statement about version management.
   Which version runs on which database is decided at deployment (DC-13).
3. A file that `INCLUDE` brings in keeps contributing to the including context whatever its header says,
   as before. Two of the files of FormalAmpersand have the header `CONTEXT RAP`.

*Impact on the specification:* a context is determined by its name and its version.

*Impact in production:* none.

**The prefix of a name is the name of the included context. An alias is a second name.**
*DC-3 · decided · 2026-10-06*

Without `AS`, the things of an included context are referred to with its name as a prefix.
With `AS`, both the alias and the name can be used.
If a context includes two contexts with the same name, the compiler demands an alias for each,
and reports the name as ambiguous where a script uses it.
An alias cannot be a name space of Ampersand itself.

*Considerations:*

1. The developer reads `Registry.Person` as the person of the register.
   A freely chosen alias as the only prefix would hide that.
2. The requirement in general: every inclusion has a prefix that fits no other context that the same context includes.
   It is the condition under which every thing of an included context has a reference (proof-track claim PRF-11, `reference_complete`).

*Impact on the specification:* the rules `PrefixDefinition` and `EveryInclusionCanBeNamed`.

*Impact in production:* none.

**The name of a context is an identifier without a dot; a `LABEL` gives it a text for the documentation.**
*DC-26 · decided · 2026-12-02 · issue [#1783](https://github.com/AmpersandTarski/Ampersand/issues/1783)*

A context has an identifier as its name and optionally a `LABEL` with a string, like a concept, a pattern, a view and an interface.
Unlike their names, the name of a context holds no dot: the parser refuses `CONTEXT Registry.Permits`,
and says to write `CONTEXT RegistryPermits LABEL "Registry.Permits"`.
A name in double quotes, the deprecated form, becomes the identifier of its letters and digits with the quoted text as its label,
so `CONTEXT "Ver. 2 model"` is the context `Ver2model` with the label `"Ver. 2 model"`.

*Considerations:*

1. A dot separates a prefix from a name, and the prefix is the name of an included context (DC-3).
   A context called `Registry.Permits` would make `Registry.Permits.Person` read as a context within a context,
   and Ampersand has no contexts within contexts.
2. A name that refers to a thing may hold a dot, because there the dot is that prefix: `FormalAmpersand.Relation` is the concept `Relation` of the context `FormalAmpersand`.
   A name that a statement declares holds no dot (DC-27).
3. Refusing the dot costs no script of this repository, because none uses one in the name of a context.
4. The alternative was to keep reading a dotted name as a name space, as the compiler did until issue #1783.
   It is rejected because a name space that names no included context is a reference to nothing.

*Impact on the specification:* none; the rule is in the parser (`pName` in `Ampersand.Input.ADL1.ParsingLib`) and in `try2Name`, which reads the name of a context as one part.

*Impact in production:* a script with a dot in the name of a context no longer compiles, and the message says what to write.

**A statement that declares a thing declares it in its own context, so the name it declares holds no dot.
A prefix that is the name of the context itself refers to that context, and any other prefix that names no included context is an error.**
*DC-27 · decided · 2026-12-03, extended 2026-12-04*

`RELATION`, `RULE`, `CONCEPT`, `IDENT`, `VIEW`, `PATTERN`, `ENFORCE` and `INTERFACE` declare a name of one part;
the parser refuses `RELATION Reg.phone[Reg.Person*Phone]` and says to write `RELATION phone`.
The name spaces `PrototypeContext` and `FormalAmpersand` are exempt.
In a reference, a prefix that is the name of the context in which it stands refers to that context,
with a warning that the prefix is superfluous: `Reg.extra;foo~` in the context `Reg` is `extra;foo~`.
An included context with the same name as the including one takes precedence (DC-3).
A prefix that names neither an included context nor the context itself refers to nothing, so the compiler refuses it:
`fees.Payment` in a context that includes no context `fees` is an error, also where a signature uses it as a concept.

*Considerations:*

1. A dot separates the name of an included context from the name of a thing in it (DC-3), so it has a meaning only in a reference.
   Stef on 3 December 2026: "Het RELATION statement declareert een relatie, en dat gebeurt in de context zelf.
   De parser moet dit verbieden, want de notatie met de punt (bijv. "Reg.extra") heeft alleen betekenis als je verwijst."
2. Without the refusal, `RELATION Reg.extra[...]` in a context that includes `Reg` became a view on the database of `Reg`
   of a relation that `Reg` does not declare, and the compiler said nothing.
3. A reference to the own context is correct but superfluous, so it is a warning and no error.
   Until now the compiler read `Reg.extra` in `Reg` as a name of its own with a dot, and reported an undeclared relation.
4. The scripts of Ampersand itself declare their things in the name spaces `PrototypeContext` and `FormalAmpersand`, 258 relations among them.
5. The compiler itself generated declarations with a prefix: the hardening of relaxed invariants declared `new.fixedU`.
   It now declares the added things without a prefix and gives them the prefix after parsing.
6. Rejected: a check after parsing that refuses only a prefix that names an included context.
   It would keep `RELATION sales.extra` as a name of its own with a dot, and the dot would mean two things.
7. Ampersand declares a concept by using it, so `fees.Payment` in a signature declares a concept with a dot.
   Rejected: keeping such a name as a group of names of the own context, stored in a table `fees.Payment`;
   the dot would then mean a reference in one name and a group in another.
   Stef chose on 4 December 2026 that a dot means a reference only, which is consideration 4 of DC-26.

*Impact on the specification:* none; the rule is in the parser (`pDeclared` in `Ampersand.Input.ADL1.ParsingLib`)
and the reading of the own prefix in `withoutOwnPrefix` in `Ampersand.Input.Qualify`;
the refusal of a prefix that names no context is `refersToNothing` in `relabel` in the same module.

*Impact in production:* a script that declares a name with a dot outside the name spaces of Ampersand,
or that uses a prefix that names no included context, no longer compiles, and the message says what to write.
No script in this repository did.
`ampersand export` writes every context of a system as a context of its own (DC-28), so its export reads back.

**The export of a system of contexts writes every context as a context of its own, and the compiler reads it back as the system it compiled.**
*DC-28 · decided · 2026-12-08*

The compiled context of a system is the joined context, in which the things of an included context carry its label as a prefix.
`ampersand export` splits it again: every context gets its own `CONTEXT` block, which declares its things without a prefix,
refers to a context it includes with the prefix it has for that context itself, and is preceded by an inclusion statement.
The export of a system whose contexts have different names is one file, with `INCLUDES` without `FROM`;
a system with two contexts of one name, such as `old` and `new` of a migration, gets a file per context beside the export (`export.old.adl`).
A statement that declares a thing goes to the context whose label is the prefix of its name.
A statement that declares nothing, such as a population, a classification, a purpose, an `ENFORCE` or a `ROLE … MAINTAINS`,
goes to the context that wrote it, which the compiler records while it joins the contexts (`multicontext.stated`).
So the population that the context `Cleanup` writes for `Orders.customer` stays in `Cleanup`,
and `Orders` compiled on its own is the same before and after the export.
A classification, a role rule or a purpose that two contexts both wrote goes to both.
A `ROLE … MAINTAINS` for a relaxed invariant goes to the context that relaxes it.
A statement that the context that wrote it cannot name, which happens only where the record does not tell,
goes to the first context that can name everything in it, such as `CLASSIFY old.A ISA new.A` to the migration context.
`NAMED` is written for a database that does not have the name the compiler gives it by default.

*Considerations:*

1. Stef on 8 December 2026, about the export of a system that wrote `RELATION Kernkaart.…`:
   "Hij moet een "CONTEXT Kernkaart" genereren, waarin de RELATION statements zonder de punt notatie worden gedeclareerd.
   Dat is de enige manier waarop de Ampersand compiler weet dat die relaties tot de context Kernkaart behoren."
2. The joined context does not say which context includes which, because a context has a label for every context it reaches,
   also in more steps. The compiler therefore records every inclusion as metadata (`multicontext.include`).
3. Every included context is also an application of its own, so a statement in the wrong context changes that application,
   while the system compiled from the top is the same. A population of `Orders` that the context `Cleanup` writes,
   placed in `Orders`, violates the rules of `Orders`, which `Cleanup` relaxes.
   The joined context merges the populations of one relation, so only the compiler, while it joins, can tell who wrote what.
4. Rejected: placing a statement by the file in which it stands. A file can hold several contexts and a context can span files,
   and the export puts all contexts in one file, so the export of its own export would place a statement elsewhere;
   for a relaxed invariant that moves the `ROLE … MAINTAINS` to the context that declares the rule, and the relaxation is gone.
5. Rejected: placing a statement by the name of the thing it is about. That moved the population of `Cleanup` into `Orders`.
6. A context cannot name a context that it reaches in more steps (DC-5), while the joined context writes the full signature of every reference.
   A reference whose signature has such a concept is written without its signature, as the script wrote it.
7. What the joined context does not hold cannot be exported: the interfaces of a context on another database (DC-21),
   the language of an included context, and the pairs of a relation that two contexts both populate,
   which the joined context merges into one population, placed with the context that declares the relation.
   The same holds for two `ENFORCE` statements on one relation in two contexts.
   The export is the system that was compiled; it is not a copy of its scripts.
8. Two contexts with one name and no `NAMED` get the databases `Kurk_1` and `Kurk_2` in the order in which the inclusions mention them.
   The export writes the inclusions in that order, and the test checks it for a system with one including context.

*Impact on the specification:* the compiler records the inclusions in the metadata of the joined context (`mkIncludeMeta` in `Ampersand.Core.ParseTree`);
the split is `exportScripts` in `Ampersand.Output.ExportSystem`.
the compiler records who wrote a statement that declares nothing (`mkStatedMeta`, with the keys of `statementKeys` in `Ampersand.Input.Qualify`).
`stack test` exports every script in `testing/Travis/testcases/MultiContext/shouldSucceed`, reads the export with the parser,
and requires the same compiled context, from the top and for every included context on its own
(`Ampersand.Test.MultiContext.ExportRoundtripTests`).

*Impact in production:* `ampersand export` of a system writes a script that compiles; the export of a single context is as before.

**A prefix names a context that is included directly.**
*DC-5 · decided · 2026-10-06*

If `Registry` includes `Towns`, then `Permits` sees the towns without being able to name them.
To refer to `Towns.Town`, `Permits` states that it includes `Towns`.

*Considerations:*

1. Stating the inclusion costs one line and adds no database (DC-6).
2. Rejected: a prefix that follows a path of inclusions, such as `Registry.Towns.Town`.
   It adds no expressive power and makes a script depend on the inclusions in other scripts.

*Impact on the specification:* the rule `DenotesDefinition`.

*Impact in production:* none.

**A concept name with a prefix has to exist in the included context.**
*DC-4 · decided · 2026-10-07*

*Considerations:*

1. Ampersand declares a concept by using it.
   Without this check, `Registry.Persn` would silently become a new concept.
2. A misspelled relation needs no check of its own,
   since the type checker reports an undeclared relation.

*Impact on the specification:* one error message.

*Impact in production:* none.

**Inclusion has no cycles.**
*DC-12 · decided · 2026-10-06*

*Considerations:*

1. A context must be deployable without the contexts that include it.
   In a cycle, no context could be deployed before the others.
2. The closure of an acyclic relation is a partial order (PRF-11, `reach_antisymm`),
   which gives the order of compilation and installation.

*Impact on the specification:* the rule `InclusionIsAcyclic`.

*Impact in production:* none.

**Roles, the concept SESSION and the name spaces of Ampersand itself get no prefix.**
*DC-7 · decided · 2026-10-07*

*Considerations:*

1. A role is a function of a person in an organisation.
   The clerk of the permit system is the same clerk when a rule of the register asks for one.
2. SESSION and `PrototypeContext` belong to the application that serves the user.

*Impact on the specification:* a rule of an included context that is assigned to a role is assigned to the role with that name in the including application.

*Impact in production:* none.

**The interfaces of a context belong to its own application.**
*DC-14 · replaced by DC-22 and DC-23 · 2026-10-07*

The compiler does not join the interfaces of an included context, so another context cannot refer to them.

*Considerations:*

1. An interface is the user interface of the application of its context.
   Joined into the including application, it would show up in a navigation menu where nobody asked for it.
2. Views and identities are joined, because they say how an atom of an included concept is shown.

*Impact on the specification:* none; `MultiContext.adl` does not cover interfaces.

*Impact in production:* none.

## Storage

**Every context has one database, and each fact is stored once.**
*DC-6 · decided · 2026-10-06*

A pair is stored in the database of the context that declares the relation,
and an atom in the database of the context that declares the concept.
A context that is reached along two paths is one context with one database.

*Considerations:*

1. A fact must be updated in one place only.
2. Rejected: a copy of the included context per inclusion, which the first build had.
   In a diamond of inclusions it yields two concepts where one is meant,
   so that a rule that composes relations of both sides is a type error.

*Impact on the specification:* `database` is a bijection; the patterns `OwnershipAndVisibility` and `ReadingAndWriting`.

*Impact in production:* one database per context.

**The tables of a context are a function of its own declarations.**
*DC-15 · decided · 2026-10-07*

In a system of contexts the compiler makes the tables per owner.
A relation is folded into the table of a concept only if both belong to the same context,
a classification that relates concepts of two contexts does not make them share a table,
and every concept gets a table.

*Considerations:*

1. The context that owns a table and a context that reads it have to agree on its layout.
   They are compiled separately, so the layout cannot depend on who reads it.
2. Since v5.9.4 a concept gets a table only if a query of its own context reads it.
   An including context may read a concept that its owner never reads.
   The option `--all-concept-tables` therefore gives every concept a table; `ampersand deploy` sets it.
3. Rejected: one table per relation and per concept everywhere.
   It is simpler, and gives up the wide tables inside a context.

*Impact on the specification:* none.

*Impact in production:* a context that others include is compiled with `--all-concept-tables`.

**A table of another context is a view, and the name of its database is filled in at deployment.**
*DC-13 · decided · 2026-10-07*

`database.sql` creates the tables of the compiled context.
For a table of another context it creates a view on that table,
with the placeholder `"{{db:<label>}}"` where the name of the database belongs.
The framework replaces it at installation, from `AMPERSAND_CONTEXT_DBNAMES`.

*Considerations:*

1. Ampersand makes no statement about version management, so the compiler cannot know the name of a database.
   The framework already takes the name of its own database from the environment.
2. With a view, every query, insert and delete that the compiler generates keeps working unchanged,
   and reads or writes the one table in the database of its owner.
3. MariaDB evaluates a query over several databases on one server, and a transaction over them is atomic.
   Databases on different servers are outside this design.
4. An unresolved placeholder is an unknown database, so a missing setting fails at installation with a message that names the context.

*Impact on the specification:* none; the specification says that a database belongs to one context.

*Impact in production:* the databases of a system share one database server.

**A classification that relates concepts of two contexts writes.**
*DC-8 · decided · 2026-10-06*

`CLASSIFY S ISA G` keeps a table for S and a table for G, each in the database of its owner.
The application of the context that states the classification stores every atom of S in the table of G as well.
Only the context that declares a concept can state a `REPRESENT` for it.

*Considerations:*

1. A migration needs to tell the type checker that a concept of the existing system and a concept of the desired system correspond: `CLASSIFY old.A ISA new.A`.
2. The application that owns S does not know of the classification.
   So the application that states it brings new atoms across before it evaluates its rules,
   as it restores any other transactional invariant.
3. Two contexts that disagree on the representation of one concept cannot both be right.

*Impact on the specification:* the rule `WritesDefinition`; the article gives the classification as a transactional invariant.

*Impact in production:* the framework restores such classifications at the start of every run of the ExecEngine.

**The compiled context contains the rules of every context it reaches.**
*DC-16 · decided · 2026-10-07*

*Considerations:*

1. A context that writes in the database of another context has to keep the invariants of that context.
   It can, because a rule has the same violations in every context that reaches it (PRF-11, `truth_is_imported`).
2. The framework evaluates a rule only when a transaction touches something it depends on,
   so the rules of a context that is only read cost nothing.
3. The initial population is that of the compiled context alone; every context installs its own.

*Impact on the specification:* none.

*Impact in production:* a signal of a rule of an included context shows up in the including application as well.

**A context relaxes an invariant of a context it includes with `ROLE … MAINTAINS`, and the compiler makes the relaxed invariant harden.**
*DC-9 · decided · 2026-10-07 · issue [#1714](https://github.com/AmpersandTarski/Ampersand/issues/1714)*

The desired system of a migration states its new invariant as an ordinary rule, `RULE totalR : I[A] |- r;r~`.
The migration context includes the desired system as `new` and writes `ROLE User MAINTAINS new.totalR`.
In the migration context the rule is then a business constraint, which signals what users have to repair.
In the desired system, where no role maintains it, the same rule is a blocking invariant.

For every invariant that a context relaxes in this way, the compiler adds to that context:
a relation `fixedTotalR` that registers what satisfies the rule,
an enforced rule `fixTotalR` that fills it,
and a blocking invariant `blockTotalR` that keeps what is registered from violating the rule again.

*Considerations:*

1. This is the method of *Data Migration under a Changing Schema in Ampersand* (RAMiCS 2024, section 4.1).
   Step 5 implements a new blocking invariant of the desired system as a business constraint.
   Steps 3 and 4 add the relation `fixed` and a blocking invariant with the violations of the rule that are registered in it.
   A violation that a user has repaired can then not return,
   and when the last violation is repaired the rule holds for all data it applied to.
2. The rule is written once, in the script of the desired system, and that script contains nothing that serves the migration.
   The migration context names the rule, and the compiler makes the additions from the rule as the type checker understands it.
   Written by hand, as the first build had them, the additions repeated the term of the rule twice,
   and nothing checked that the copies were the same rule.
3. The application of the desired system runs on one model, during the migration and after it.
   At the moment of completion nothing is compiled or installed again.
4. What satisfies the rule is, for a rule `l |- r`, the pairs in both `l` and `r`.
   The paper registers every pair that is no violation.
   For a rule over `I` that is the same; in general it would register a Cartesian product.
   The consequence: a pair that enters `l` for the first time may violate the rule once, and is then shown as work to do.
5. A script that states a rule with the name of the blocking invariant keeps its own version.
   That lets a migration engineer replace what the compiler adds, as the paper foresees, and it lets an exported script compile.
6. Rejected: a preprocessor variable that removes the rule from the desired system during the migration, with a copy of the rule in the migration context.
   The desired system had to know that it would be migrated to, the rule was written twice, and its application needed a second model at the moment of completion.
7. An invariant that the desired system states as a property of a relation, such as `[TOT]`, has no name that a `ROLE` statement can use.
   The desired system states it as a rule if a migration is to relax it.
8. Somebody still chooses by hand which invariants are new. Deriving them from the two scripts is the task of the generator of migration scripts.

*Impact on the specification:* the specification does not model roles yet, so it does not say that a rule is a business constraint in one context and an invariant in another.

*Impact in production:* the migration application has one relation more per relaxed invariant, in its own database.

## Deployment

**`ampersand deploy` generates a compose file and a Dockerfile per context.**
*DC-17 · decided · 2026-10-07*

The compose file has one MariaDB server and one service per context.
The name of a database comes from the environment, with a default of the context name and a version,
counted from 1 for contexts with the same name.
`install.sh` installs a context after every context it includes.

*Considerations:*

1. A context is compiled inside its image, together with the scripts of the contexts it reaches,
   with the options `--context` and `--all-concept-tables`.
2. A new name of a database means a new, empty database.
   So a new version runs next to the old one until its data has been migrated,
   which is the method of the 2024 paper.
3. All applications use one database user with all rights.
   Rights per context, derived from what a context reads and writes, are a next step.
4. Docker builds from the directory that contains both the scripts and the output.
   The command warns if that is another directory than the one with the scripts,
   which happens when the output directory lies outside it.

*Impact on the specification:* none.

*Impact in production:* one container per context.

**Contexts with the same database name land on one database, which has one application.**
*DC-21 · decided · 2026-10-16 · the part about interfaces replaced by DC-23*

The word `NAMED` in an inclusion statement names the database of a context, on either side of `INCLUDES`.
Without it, the database carries the name of the context; two unnamed contexts with the same name are numbered
in the order of the inclusion statements. Contexts with the same database name land on one database.
The context on that database which includes all the others on it installs the database and runs its only application;
the other contexts on it have no application, and their interfaces are not generated (a warning says so).
Within one database the tables are laid out as in a single context, so the layout of a database follows from
the declarations of all contexts on it. The compiler refuses a context with two database names, a shared database
without a context that includes the others, and two databases that read each other.

*Considerations:*

1. Stef asked for this on 16 October 2026: a database per context is a disadvantage when the contexts belong together,
   and a table should not be spread over two databases.
2. Two applications on one database do not work in the prototype framework: an installation drops the whole database,
   and the application compares the model hash that the database records with its own model.
   So one database has one application. The alternative, an installer that creates only its own tables and a model
   hash per context, is framework work and was not chosen.
3. The layout per database, instead of per owner, is what makes a univalent relation to a concept of another context
   a column in the table of that concept, and what lets a classification across contexts share a table.
   Every context in the system knows the grouping, because it is derived from all inclusion statements of the system,
   so every context computes the same layout for a database it reads.
4. The placeholder in the generated SQL names the database, `{{db:Registry}}`, instead of the label of the context,
   so the prototype framework fills it in as before and needs no change. `ampersand deploy` sets `AMPERSAND_CONTEXT_DBNAMES`
   per database.
5. The interfaces of a context that shares a database could be generated into the application of that database instead.
   That was not done, because the frontend has not been tried with the prefixed interface names; the warning makes the choice visible.

*Impact on the specification:* `database` is no longer injective; `installs` is added (`AmpersandData/FormalAmpersand/MultiContext.adl`).

*Impact in production:* one container per database instead of one per context. The default name of a database is the name of the context
instead of a lowercased name with a version number.

## Inside the compiler

**The compiler joins the compiled context and the contexts it reaches into one context.**
*DC-18 · decided · 2026-10-07*

A thing of another context gets one prefix: the label that the compiled context has for that context,
which is the alias, or else the name.
The joined context carries, as `META` data, the label, the name and the file of every other context,
and how those contexts call one another.

*Considerations:*

1. The type checker, the normaliser and the SQL generator keep working on one context.
   This is the flattening theorem of the article (PRF-11, `flattening`).
2. A context that is reached along two paths gets one label, so its things are joined once.
3. The metadata lets the table generator know the owner of every thing without a change in the data structures of the compiler,
   and `ampersand export` shows it.

*Impact on the specification:* none.

*Impact in production:* none.

**The printer writes the name space of a relation and of a view,
unless it is a name space of Ampersand itself.**
*DC-10 · decided · 2026-10-07*

*Considerations:*

1. The printer dropped the name space of a relation and of a view reference,
   so an exported script with such names did not parse back to the same model.
2. The compiler prints terms into the files it generates.
   Every prototype contains rules of `PrototypeContext`,
   so printing that name space would change those texts in every generated prototype.

*Impact on the specification:* none.

*Impact in production:* none for scripts without name spaces of their own.

## Interfaces, back-ends and front-ends

**An interface stands outside every CONTEXT block, and its declaration is separate from its use.**
*DC-22 · decided · 2026-11-29*

A declaration says what an interface shows: `INTERFACE Plots : "_SESSION";V[SESSION*Plot] cRud BOX<TABLE> [ ... ]`.
A use puts it on the back-end of a context, for roles: `INTERFACE Plots ON Garden FROM "garden.adl" FOR Volunteer`.
`ON` is required; `FROM` names the file in which that context stands, which has to contain it, and is left out for the same file.
A use finds its declaration in the file in which it stands, or in another file of the same context, such as a file brought in with `INCLUDE`.
The names in a declaration are those of the context after `ON`, and the compiler checks the declaration for every use.
`TRANSACTIONAL` and `API` belong to the declaration, `FOR` to the use.
An interface inside a block is an error that tells how to write it now; `scripts/interfaces-outside-contexts.py` rewrites a script.

*Considerations:*

1. Stef Joosten decided this on 29 November 2026, in four steps:
   "De interfaces van een ingesloten context gaan we niet meer meenemen",
   "Die komt voortaan ook buiten de context. Dat is dus breaking syntax, maar dat heb ik er voor over",
   "INTERFACE i ON Gnu FOR Clerk", and "Ik wil de declaratie van de interface kunnen scheiden van het gebruik ervan."
2. The migration of the RAMiCS 2024 paper shows why: the migration context wants the interfaces of `new` and not those of `old`.
   It copies them, and the semantics of an inclusion stays simple: data and rules, no interfaces.
3. An interface is not part of the semantics of a context, which consists of its concepts, relations and rules.
   It is functionality that runs on a back-end, and the use says on which.
4. `FROM` has one meaning in every statement: the file of a context, as in `INCLUDES Kurk FROM "existing.adl"`.
5. A use finds its declaration in its own file, so that a name in a script means what that script says.
6. Rejected: interfaces that travel along an inclusion (issue #1755), because the migration then gets the interfaces of `old`.
   Rejected: `CONTEXT Gnu INTERFACE i : ...`, which couples the declaration to one context.
   Rejected: interfaces in the block of a front-end, which lets an interface serve one front-end only,
   while 23 of the 49 interfaces of a production model serve two to five roles.

*Impact on the specification:* none; `MultiContext.adl` does not cover interfaces.

*Impact in production:* every script with interfaces has to be rewritten once; the generated prototype is the same.

**`NAMED` names the back-end of a context, and every interface on a database runs on its back-end.**
*DC-23 · decided · 2026-11-29*

A back-end is the application of the context that installs a database (DC-21).
An interface runs on the back-end of its context, so the back-end offers the interfaces of every context on its database,
an interface of another context under its prefix, such as `Registry.People`.

*Considerations:*

1. Stef Joosten, 29 November 2026: "Hij wijst inderdaad naar de back-end en niet naar de database", and the contexts on one back-end keep disjoint name spaces:
   "We laten de naamruimtes disjunct om een reden, dus die moeten we dan niet op één hoop gooien."
2. DC-21 left the interfaces of the other contexts on a database ungenerated, because one database has one application.
   With DC-22 an interface is no longer joined by an inclusion; it is put on a context, and that context runs on the back-end of its database.
3. The warning that such interfaces are not generated is gone.

*Impact on the specification:* none.

*Impact in production:* an application on a shared database offers the interfaces of every context on it.

**A back-end has any number of front-ends, and a front-end has one back-end.**
*DC-24 · decided · 2026-11-29*

`FRONTEND Desk ON Registry FROM "registry.adl" FOR Clerk` describes a front-end that talks to the back-end of `Registry`
and offers its interfaces for `Clerk`, for a role below it, and for every role. Without `FOR` it offers every interface of its back-end.
A front-end that shows data of several contexts gets a context of its own that includes them.
The statements about deployment stand outside every block, in the script or in a file of their own.
The compiler joins them from all files of the system, and refuses only a combination that no architecture realises:
a front-end that talks to two back-ends, or a front-end with the name of a back-end or of another front-end.
`ampersand deploy` makes a front-end a web server that serves its interfaces and passes `/api/` on to its back-end,
and `ampersand proto --for-frontend Desk` generates the interfaces of one front-end.

*Considerations:*

1. Stef Joosten, 29 November 2026: "Er is een goede reden voor één back-end per front-end, want dan kunnen we garanderen dat er één end-point is",
   "Meerdere front-end applicaties per back-end is dus heel normaal", the statements in a file of their own or in the script "naar believen",
   and "strijdig zijn feiten die niet leiden tot een bouwbare architectuur".
2. The front-end passes the API on, so the browser sees one origin: the session cookie and the relative API path of the prototype framework work unchanged.
   A front-end on another origin, as issue #1686 asks for a mobile app, needs the framework to change.
3. A front-end chooses by role, because an interface already says for which roles it is meant;
   a group of functions that is deployed together gets a role of its own.
4. The language says nothing about containers; the compose file is generated, and Helm or another platform is a template on `system.json` outside the compiler.
5. Rejected: a front-end per role by default. In a production model 23 of 49 interfaces serve two to five roles, so a role does not mark an application.

*Impact on the specification:* none.

*Impact in production:* a front-end is one more service in the compose file; a script without FRONTEND deploys as before.

**One database user per back-end, with the rights of what its context reads and writes.**
*DC-25 · decided · 2026-11-29 · issue [#1719](https://github.com/AmpersandTarski/Ampersand/issues/1719)*

`ampersand deploy` writes `db-init/01-grants.sh`, which gives every back-end a user with every right on its own database,
`SELECT` on every database it reads, and `SELECT`, `INSERT`, `UPDATE` and `DELETE` on every database it writes.
A back-end writes a database where it enforces a rule on a relation of another context, where it classifies into a concept of another context,
and where one of its interfaces can change a relation or a concept of another context.
The compiler finds out by compiling every back-end as its image does, with the CRUD defaults of the image.

*Considerations:*

1. Solution 2 of [database-rights.md](database-rights.md), the recommended one; the migration scenario of the framework used the same rights in a file of its own.
2. Stef Joosten, 29 November 2026, about writing through an interface: "Het scherm van Gnu ziet foo.wr en kan daar dus prima naartoe schrijven, als de INTERFACE hem tenminste de nodige rechten (crud) geeft."
3. The ENFORCE statements of the contexts that a back-end reaches count as well, because its ExecEngine runs them (DC-16).
4. The script reads the names of the databases from the environment of the database server, because the deployment may rename them.

*Impact on the specification:* the relation `writes` counts interfaces.

*Impact in production:* an application can no longer change a database that its context does not write; a defect that does is refused by the database.

## Product types

**A product type is a concept that is declared with its components, and the declaration stands for relations, an identity and a view that a script could have written.**
*DC-31 · decided · 2026-12-27 · proposal `memorybank/product-types/proposal.md`*

`CONCEPT T (a : A, b : B)` declares the concept `T` with the components `a` and `b`.
It stands for the relations `a[T*A] [UNI,TOT]` and `b[T*B] [UNI,TOT]`, for `IDENT T : T (a, b)`,
and for a default view that shows an atom as `(a, b)`.
`CONCEPT T ()` is a product type without components, which has one atom at most, and `CONCEPT T` without a list is an ordinary concept.

*Considerations:*

1. The purpose is that a fact about two or more atoms can have properties of its own:
   a pair in a relation has none, and an atom of a product type has relations like any atom.
2. The declaration adds nothing that the language could not say: a script that writes the relations, the identity and the view itself has the same meaning.
   The components are therefore relations, which terms, rules, populations and interfaces use without new syntax.
3. A product type is declared before it is used.
   Stef on 16 December 2026, about a proposal in which the concept `VIOLATION OF r` and the relations `src` and `tgt` existed without a declaration:
   "We hebben dan alsnog "magische" relaties zoals src en tgt nodig." On 27 December he chose a declaration of its own for product types.
   A component has a signature that the type checker reads from the declaration.
4. `CONCEPT T ()` has one atom at most, and it is not `ONE`.
   Stef on 30 December 2026: "Het atoom ONE heeft concept ONE en ONE is nergens een sub- of supertype van."
   The rule `V[T*T] |- I[T]` says what an identity over no components says.
5. Rejected: relations of three or more places, such as `RELATION r[A*B*C]`.
   Every operator of the algebra is binary, so such a relation asks for new operators and a new type checker,
   and a concept with a relation for every place gives the same with the operators that exist.
6. Rejected: no new declaration, with a compiler that recognises a product type by its `IDENT`.
   A reader cannot tell from the script whether an identity is a product type, and Stef on 27 December 2026 chose the declaration of its own.
   Rejected as well: a keyword `PRODUCT` or `RECORD`. A product type is a concept, and the extension of `CONCEPT` says so.

*Impact on the specification:* the syntax is in `pConceptDef` in `Ampersand.Input.ADL1.Parser`, and `Ampersand.Core.ProductTypes` writes what the declaration stands for.
`AmpersandData/FormalAmpersand/ProductTypes.adl` specifies it with `isProductType`, `component`, `sequenceNr` and `identity`, and the round trip restores the declaration.
Claim PRF-35 states what the declaration guarantees, and the regression scripts are in `testing/Travis/testcases/ProductTypes`.

*Impact in production:* `database.sql` has a unique index over the columns of the components, and `concepts.json` names the components in the field `components`.
`concepts.json` names the identity rule of the product type in the field `identityRule`, so that an application that the index refuses a row reports a violation of that rule.
The rule of `IDENT Key` has the name `identity_Key`, which does not depend on the place of the script, and a message for the user, such as "Another Shortage has the same order and product."
A script with a rule `identity_Key` of its own next to `IDENT Key` is refused.
The names and the texts of the messages are a choice of the AI agent of 30 December 2026, on a request of the prototype framework (prototype#631).
An application makes an atom of a product type together with all of its components; the prototype framework does so from the release that follows prototype#631.

## Actors and violations

**A violation of a rule that a role maintains is an atom that lies with actors and with roles.**
*DC-29 · decided · 2026-12-10, in this form 2026-12-31 · issue [#1802](https://github.com/AmpersandTarski/Ampersand/issues/1802)*

A script that uses actors has the concepts `Actor` and `Violation`.
An actor is a user, whose atom the application derives from the login, or a work basket.
`liesWith[Violation*Actor]` and `liesWith[Violation*PrototypeContext.Role]` say with whom a violation lies, and it may lie with several of each.
A new violation lies with the actors that the term of `SIGNAL r TO <term>` gives and that may have it;
without such an actor, or without such a statement, it lies with the roles that maintain the rule.
A violation in `take[Violation*Violation] [PROP]` lies with the actor of the session that put it there, and with nobody else.
`causer[Violation*Actor] [UNI]` and `arose[Violation*PrototypeContext.DateTime] [UNI]` hold who caused a violation and when it arose.
`RELATION x[A*Actor] RECORDS <term>` holds, for every atom in the domain of the term, the actor of the transaction in which the atom entered that domain.

*Considerations:*

1. The purpose is that work reaches the person who does it.
   Without actors the signal of a process rule shows in every session with a role that maintains the rule,
   so a hundred users with one role all see the same thousand signals, and none of them knows which are theirs.
2. Stef on 10 December 2026: "Moeten we niet een ingebouwd concept "VIOLATION" invoeren, zodat we in de code over violations kunnen praten?
   Dan kunnen we violations ook verplaatsen tussen werkbakjes en dat soort dingen."
   As atoms of a concept, violations are things that terms, rules and interfaces range over, so a work list is an interface and passing work on is a field on `liesWith`.
3. A violation of a rule that names only a role lies with that role, and every user in that role sees it, as in a script without actors.
   Stef on 30 December 2026: "Ik kies A: de overtreding ligt bij de rol."
   Rejected: a default place with the causer, and a work basket per rule, an actor with the name of the rule, as v6.7 had them.
   The role is that basket already, and `SIGNAL r TO causer` states the default where a script wants it.
   Every role of a script is an atom of `PrototypeContext.Role`, also a role that only maintains a rule and that no interface names after `FOR` (issue #1792);
   without that atom a violation did not lie with such a role until a user in that role had logged in.
4. `liesWith` is neither univalent nor total. Stef on 30 December 2026: "Er is geen reden dat hij bij één actor moet liggen; dat mogen er best meer zijn.
   De runtime code moet wel garanderen dat hij altijd bij tenminste een rol of actor ligt."
   A property `TOT` would refuse a transaction before the rule that places the violation has run, so the generated rules keep every violation somewhere:
   one that lies with no actor and no role lies with the roles that maintain its rule.
5. `take` is the button with which a user reserves work. One rule of the ExecEngine does it in one repair,
   so no moment exists at which another rule sees the violation between its old places and its new one.
6. A violation is placed once. After the placement `liesWith` changes only when a user, an interface or a rule writes it,
   so a move that a user makes stays. For that reason the compiler refuses an `ENFORCE` on `liesWith`.
7. A user may have a violation when the token of their last login held a role that maintains its rule.
   A violation leaves a user who lost that role, and the application refuses a transaction that makes it lie with such a user.
8. A relation with `RECORDS` holds the actor of the transaction, and nothing but the application writes it.
   Rejected: the user chooses themselves from a list in a field. Nothing keeps a user from choosing a colleague, and it needs a name from the token.
   Rejected as well: `ENFORCE x >: …;"_SESSION";sessionActor`, which gives an atom from the initial population the actor of whoever makes the next transaction.
9. An atom of a violation type is gone when its violation is solved, so `Violation` holds exactly the work that is open.
   Rejected: keeping the atom, with who solved it and when. That table grows without end, and every work list and every rule over violations would filter the solved ones.
   A script records the history it needs with `RECORDS`.
10. The language has no `EXCEPT` after `TO`. Stef on 10 December 2026: "De uitsluiting kan je immers met de - operator bouwen."
    An interface on a basket leaves out the work of the session's own actor with the difference operator.
11. `RECORDS` holds who, and not when. Stef on 10 December 2026: "Het onderwerp van tijdregistratie en events is een ander onderwerp. Dat gaan we een andere keer oppakken."
12. The concept is spelled `Actor`, as concepts are, and a script with a concept `Actor` or `Violation` of its own means the built-in one.
    Stef on 30 December 2026: "Ik wil dat het concept ACTOR overal Actor gaat heten, volgens de spellingsconventie voor concepten",
    and "zelfde naam, zelfde concept, maar zonder waarschuwing."
13. A process rule over violations ranges over the violations of other rules only.
    The compiler refuses a cycle in which a process rule depends on its own violations, because each new violation would change the rule that made it.

*Impact on the specification:* the built-in declarations and the generated rules are in `Ampersand.FSpec.ToFSpec.ViolationAtoms`.
FormalAmpersand has `placement[Rule*Term]`, `records[Relation*Term]` and `signals[Role*Rule]`, and the round trip restores all three.
The regression scripts are in `testing/Travis/testcases/Actors`, and `docs/reference-material/actors-and-violations.md` defines the language.

*Impact in production:* an application whose script uses actors shows a signal of a process rule only in the sessions that DC-33 names,
with a prototype framework that knows `Actor` and both relations `liesWith` (prototype#632) and with its door on.
Without the door no session has an actor, and every violation lies with the roles of its rule or with the baskets that its term gives.
A script that uses none of this compiles to the same application as before (DC-30).

**The term of a process rule alone says which session sees a violation: a logged-in session sees what lies with its actor or with its active role, and an anonymous session sees what arose in it.**
*DC-33 · decided · 2026-12-31 · issue [prototype#639](https://github.com/AmpersandTarski/prototype/issues/639)*

A session with an actor is logged in, and a session without one is anonymous.
A logged-in session sees a violation of a process rule that lies with its actor, with an actor that this actor draws from, or with the role in which the session works.
An anonymous session sees a violation that arose in a transaction of that session, and no other.
`PrototypeContext.aroseIn[Violation*SESSION] [UNI]` holds the anonymous session in which a violation arose, and only the generated rules name it.
In `rules.json` a process rule of a script with actors has the field `violationType`, and an application shows a rule with that field to every session.

*Considerations:*

1. The purpose is that a notification reaches the people whose work it is, and nobody else.
   Stef on 31 December 2026: "ik wil ook dat de juiste actoren op de juiste manier geattendeerd worden op de overtredingen.
   Dat was tot nu toe alleen per rol geregeld, en dus op een veel te botte manier."
   Up to v7.1.0 an application showed a rule to the sessions whose active role maintains it.
   A violation of a rule without a role was therefore among the notifications of nobody (prototype#639),
   and work that lay with a user was among their notifications only while they worked in a role that maintains the rule.
2. The term says who sees a violation, so an application needs no knowledge of actors:
   it shows every rule with a violation type to every session and evaluates the term.
   Rejected: the application derives which rules it shows to every session, such as every signal rule without a role.
   The meaning of the back-end is then in the framework, and the anonymous causer of a violation of a rule with a role is not reached.
   Rejected as well: the compiler puts the rule with every role in `maintains`.
   A user without a role then gets nothing, and `roles.json` says what the script does not say.
3. An anonymous session sees only what it caused.
   Stef on 31 December 2026: "Actoren die niet ingelogd zijn mogen alleen notificaties krijgen die zij zelf hebben veroorzaakt, maar geen werkbakje.
   Als zij de sessie beëndigen kunnen zij immers geen sporen achterlaten en we willen ook niet dat activiteiten van anderen
   een notificatie voor een anonieme actor kunnen opleveren."
   Rejected: an anonymous session sees the work of its active role as well, as an application without the door did up to v7.1.0.
   The acts of others then notify a visitor who is not logged in.
4. A logged-in user gets no notification of a violation that they caused and that lies elsewhere.
   Stef on 31 December 2026: "Ik kies A: Bob krijgt geen notificatie."
   A notification then means one thing to a user: work that lies with them or with their role.
   Rejected: every session sees what arose in it.
   An employee who files fifty requests then gets fifty notifications of work that lies with others,
   and the database keeps a session with every violation of every user.
5. The pair in `PrototypeContext.aroseIn` is gone when the application removes the atom of the session,
   so nothing links a violation to an anonymous visitor after the session.
   Rejected: an identity of the visitor that outlives the session. The visitor then leaves a trace.
6. A script does not name `PrototypeContext.aroseIn`: the compiler refuses a term, a field or a population that does.
   An anonymous visitor leaves no trace, so no interface and no rule of a script shows which session caused a violation.
7. The language has no new syntax for this. The term over `liesWith`, `sessionActor`, `PrototypeContext.sessionActiveRoles` and `PrototypeContext.aroseIn` expresses it.
8. Every session evaluates every process rule with a violation type, also a session that sees none of its violations.
   Measured on 31 December 2026 with a proof of this choice on prototype framework v4.1.0, as the median of 31 reads of the notifications:
   a session that did not get the rules before pays 1 to 2 ms more for a read with two rules,
   and 13 ms more with thirty rules and 3,203 open violations (37 ms becomes 50 ms).
   A transaction and the type check of a script cost the same.
   The proof showed the work of the active role to an anonymous session as well; the restriction to a logged-in session came after the measurement.

*Impact on the specification:* `restrict` in `Ampersand.FSpec.ToFSpec.ViolationAtoms` writes the term, the rules that make a violation atom write `PrototypeContext.aroseIn`,
and `checkStatements` refuses a script that names that relation (`Actors/shouldFail/FieldOnAroseIn.adl`, `RuleOverAroseIn.adl`, `PopulationOfAroseIn.adl`).
`Ampersand.Output.ToJSON.Rules` writes the field `violationType`.
`docs/reference-material/actors-and-violations.md` states who sees a violation, and the guide `docs/guides/actors-and-work-baskets.md` shows it in its example.

*Impact in production:* behind the door, an application notifies a user of what lies with them in every role, and of what lies with a role while they work in it.
An application without the door has anonymous sessions only: it notifies a session of what that session caused, and of no work of a role.
A prototype framework that does not know `violationType` shows a rule to the sessions of the roles that maintain it, as before.
The relation `PrototypeContext.aroseIn` is a column that an existing database of a script with actors does not have yet.

**The violations of a rule are a product type `VIOL_r` with the components `SRC` and `TGT`, and the statement `SIGNAL r TO` says with whom they lie.**
*DC-32 · decided · 2026-12-30 · proposal `memorybank/product-types/proposal.md`*

For a rule `r` with the signature `[A*B]` that a role other than the ExecEngine maintains, a script that uses actors contains
`CONCEPT VIOL_r (SRC : A, TGT : B)` and `CLASSIFY VIOL_r ISA Violation`.
`SIGNAL r TO ROLE R` means what `ROLE R MAINTAINS r` means, and `SIGNAL r TO <term>` has a term of the type `[VIOL_r*Actor]`.
A rule has one statement with a term, and that statement makes the rule a process rule, with or without a role that maintains it.
For a rule that no role maintains, a new violation lies with every actor that the term gives,
and an invariant of the application refuses a transaction in which a violation arises for which the term gives no actor.

*Considerations:*

1. The purpose is that a script refers to a violation with the means it has for any atom,
   so the violation type is a product type (DC-31) and its components have signatures: `SRC[VIOL_r*A]` and `TGT[VIOL_r*B]`.
   Rejected: the built-in relations `src` and `tgt` of v6.7, which had no single signature.
   Stef on 16 December 2026: "Wat is hun signatuur? (Hoe ga je bijvoorbeeld om met `"Request" : src` in een INTERFACE definitie?)"
2. `SRC` and `TGT` are the names of the components because a `VIEW` and a `VIOLATION` statement use those words for the same atoms.
   There the words stay keywords, so `SRC SRC;amount` shows the amount of the request of a violation.
3. A name in a script holds no underscore, as since v5.5.0 (issue #1589), and the violation type `VIOL_r` is the one exception:
   one underscore, right after `VIOL`, in the name of a concept.
   Stef on 30 December 2026: "De naam van een concept mag geen underscore bevatten", and, asked what that means for the violation type,
   "Ik kies lezing 1: VIOL_approved blijft de enige uitzondering."
   The parser refuses any other underscore with a message that names the exception.
   A name that the compiler makes may hold an underscore, such as `identity_Key` for the rule of `IDENT Key`; no script writes such a name.
   Rejected: an underscore in every name, which v7.0.0 allowed because the generated document escapes it now, and a violation type without an underscore, such as `VIOLapproved`.
   The violation type of a rule `ANDgate` is `VIOL_ANDgate`, which has `_AND` in its name.
   The ExecEngine of the prototype framework reads `_AND` as the separator between two atoms, and an atom has the name of its concept in front,
   so the prototype rolled back every transaction that broke such a rule.
   So a rule that a role maintains in a script with actors has a name that does not start with `AND`.
   The restriction goes when the framework no longer splits on `_AND` (prototype#633).
4. Stef on 30 December 2026: "Ik denk dat het keyword SIGNAL nog beter is in plaats van MAINTAIN. Omdat die de betekenis beter beschrijft en dus leesbaardere code oplevert."
   `ROLE R MAINTAINS r` stays, and `TO` after `MAINTAINS`, as v6.7 wrote it, is a syntax error whose message names the new statement.
   `SIGNAL` and `TO` are read by their position, so the language has no new reserved word.
5. A statement with a term names one rule, because the type of the term depends on the rule.
6. A rule with a term needs no role, because the term says with whom a violation lies.
   Stef on 31 December 2026: "Ik kies B: de compiler accepteert het script."
   Without a role a violation has nowhere to fall back on, so the term gives an actor for every new violation.
   Stef the same day: "Die invariant moet juist bewaken dat er een approver is.
   Want anders kan hij niet gekoppeld worden en valt de overtreding in het niets.
   Dus als er geen approver is, komt er een (rode) foutmelding.
   Dat is echt een fout van de software engineer, die op compile time had moeten zorgen dat SRC;approver niet leeg is."
   The invariant `actorFor` of the rule reads the violations that the application has not placed yet,
   so a later change of the term leaves a placed violation where it lies.
   Any actor that the term gives may have the violation, a user in any role included.
   Stef: "Ik wil dat er geen extra restricties bijkomen.
   Als een andere gebruiker de overtreding "per ongeluk" oplost, is dat ook goed.
   De overtreding is immers een toestand en hoe die toestand wordt opgelost is om het even."
   Rejected: a refusal of the statement for a rule that no role maintains, as v7.0.0 had it,
   which makes a script name a role for work that the term gives to a person.
   Rejected: an invariant that lets a violation lie only with a user who has an interface that shows it,
   which restricts who resolves a violation, while a violation is a state that anyone may resolve.
   How a user is notified of a violation that lies with them, in a session and outside one, is still to decide.
7. A script that declares `CONCEPT VIOL_r` without components gives the violation type a definition, and the compiler warns that the rule fills that concept.
   Stef on 30 December 2026: "De compiler verbiedt het niet. De gebruiker krijgt in een waarschuwing wel te horen dat dit concept de overtredingen bevat van de genoemde regel."
8. An invariant and a rule of the ExecEngine have no violation type in v7.0.0.
   Stef on 30 December 2026 wants one for every rule, "zodat de prelude er dingen mee kan doen: bijvoorbeeld foutmeldingen genereren met het VIEW-mechanisme".
   The atoms of such a type exist within a transaction only, so the runtime of the prototype framework makes them, and that part is not built (see "Still to decide").

*Impact on the specification:* the syntax is in `pRoleStatement` and `pSignal` in `Ampersand.Input.ADL1.Parser`.
The statement with a term is an `A_Placement` of the context, apart from the roles of its rule,
and FormalAmpersand has it as `placement[Rule*Term]` and `placedInPattern[Rule*Pattern]`.
`AmpersandData/FormalAmpersand/ViolationTypes.adl` specifies a violation type for every rule; FormalAmpersand does not include that file yet.
`scripts/signal-and-violation-types.py` rewrites a script of v6.7.0 up to v6.10.1.

*Impact in production:* the names `Violation`, `VIOL_r`, `Actor` and the relations of DC-29 are tables of the application.
A script with actors that was written for v6.7 does not compile until it is rewritten, and an application of it is installed again, because its tables have other names.

**The compiler adds the concepts, relations and rules of actors as script text, and only to a script that uses them.**
*DC-30 · decided for a script without actors on 2026-12-11; which script uses actors is provisional, taken by the AI agent during the build · issue [#1802](https://github.com/AmpersandTarski/Ampersand/issues/1802)*

A script uses actors when it writes `SIGNAL r TO <term>` or `RECORDS`, or names the concept `Actor`, `Violation` or the violation type of a rule that a role maintains.
Such a script has, for every such rule, the concept `VIOL_r` with `SRC` and `TGT`,
and its running application has the rules by which the ExecEngine makes, places and removes the atoms and records the actors.
These additions are Ampersand text that the compiler writes from the rules as the type checker understands them, parses, and joins with the script.
`Violation` is `MULTITABLE`, so the violations of every rule have a table of their own.
Any other script stays as it is.

*Considerations:*

1. The purpose is that the runtime needs no knowledge of violation atoms: the ExecEngine and the rule engine of the prototype framework do what they do for any script.
   The framework adds only the actor of a session (its OK-41) and the evaluation per session of a rule that depends on the session (OK-42).
2. Script text keeps the additions readable and testable: `ampersand export` shows them, `ampersand validate` checks their SQL,
   and `ampersand check` type checks them, also the rules for a running application, so a fault in them shows at the first check.
   The relaxed invariants of a migration are made the same way (`hardenRelaxedInvariants`).
3. A script that uses none of this keeps its meaning and its cost.
   Stef on 11 December 2026: "Een script dat geen actoren specificeert moet draaien als vanouds. Elke gebruiker ziet alles."
   On 16 December 2026 he chose that actors apply per rule: only a rule with a term is placed with actors, and `RECORDS` switches nothing on.
   What a user sees follows that choice: a violation of a rule without a term lies with its role (DC-29), so every user in the role sees it.
   The cost does not: in a script that uses actors every rule that a role maintains has a violation type and the rules that keep it, also a rule without a term,
   and `RECORDS` alone makes a script use actors. The session of 30 December 2026 built it so,
   because `Violation` and `liesWith` then range over the violations of every such rule; Stef has not decided on it.
   The rules of the additions are evaluated at every transaction, and their cost grows with the number of open violations:
   with 4,000 open violations of two rules a new request takes 0.27 s with actors and 0.04 s without, and installing takes 19 s against 5 s
   (measured with v6.7.0; the measurements are in `memorybank/actors-transaction-time/` of the prototype framework).
4. One wide table for `Violation` holds three columns for every process rule, and MariaDB allows 65535 bytes for a row,
   so a script of 30 process rules did not compile. With `MULTITABLE` a script of 200 process rules compiles.
   Two violations of different rules are different atoms, which is what the mark says: a term through `VIOL_r` and `VIOL_s` is a type error.
   Rejected: the mark only above a number of rules. The verdict of the type checker would then depend on that number.
5. The generated rules are free of oscillation by the analysis of the compiler: a violation is placed once, which `isPlaced` records,
   and the taking of a violation is one rule. A set of rules that takes and places in separate rules has an order in which they undo each other.
6. The type check of a script of 200 process rules, of which every second one has a term, takes 193 s with actors and 4 s without;
   with 100 rules it takes 29 s and with 50 rules 5 s. The compiler makes six or seven rules per process rule, and the time grows faster than their number.
7. The ExecEngine makes the atoms one violation at a time, which costs 3 to 8 ms per violation of the initial population.
   A set-based creation, as `ENFORCE` has since v6.2.0, is the remedy; it is not built.

*Impact on the specification:* `addViolationAtoms` in `Ampersand.FSpec.ToFSpec.ViolationAtoms` runs after the relaxed invariants and before the type check;
`Machinery` says whether the rules for a running application are part of the result (`proto`, `validate`) or only type checked (`check`, the documentation).
The type checks on the way see the declarations of the contexts that the recipe joins with the script afterwards, such as `PrototypeContext` for a prototype,
and the added text keeps the name space of every relation (`prettyPrintQualified`), so a process rule may use the relations of `PrototypeContext` (issue #1807).
With the standard recipe the compiler reads the declarations of the relations of `PrototypeContext` that the script names, so `ampersand check` accepts what `ampersand proto` accepts.

*Impact in production:* an application with many open violations of process rules has longer transactions and a longer installation than the same application without actors,
in proportion to that number.

## Still to decide

1. `CONTEXT` or `MODULE` as the unit that gets a name space
   (the core team chose `MODULE` on 24 February 2023).
2. How an application notices a change that another application made in a database it reads.
   Rules are evaluated on the current data, and the stored signals of a rule over another database are refreshed when the application next evaluates that rule.
3. Databases on different servers. The rights on one server are decided in DC-25.
4. Whether an including context writes a database directly, as it does now, or through the API of its owner.
   DC-25 counts writing through an interface; it keeps the direct writing.
5. Error positions: the checks of DC-3, DC-4 and DC-8 report the first line of the context,
   because a name in the parse tree carries no position.
6. A warning for a context name that is covered by an alias and never used.
7. Whether an invariant and a rule of the ExecEngine get a violation type, as `ViolationTypes.adl` in FormalAmpersand specifies it.
   Their violations exist within a transaction only, so the runtime of the prototype framework makes those atoms; v7.0.0 has a violation type for a rule that a role maintains.
8. How an actor is notified of a violation that lies with that actor (DC-32, consideration 6):
   a notification in a session, a work basket as an interface for a user who logs in,
   and for an anonymous session only what that session caused itself.
   The prototype framework notifies per role, so nobody is notified of a violation of a rule that no role maintains.
9. Whether `RECORDS` alone makes a script use actors, and whether a rule without a term has a violation type in such a script, as DC-30 has them for now.
