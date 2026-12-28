# Release notes of Ampersand
## v6.9.0 (28 December 2026)
- **A script comes back from the Atlas in the order in which it was written** ([issue #1781](https://github.com/AmpersandTarski/Ampersand/issues/1781)). `showP` wrote a context per kind of element: purposes first, then patterns, rules, relations and so on. So a user who renamed one relation in the Atlas got his script back rearranged, with the purpose of a relation before its rule and its declaration. `showP` now writes the elements of a context and of a pattern in the order of their places in the script, across kinds; an element without a place comes after them, in the order of its kind. FormalAmpersand now also holds the origin of a pattern, a concept definition and a classification, so these keep their places on the way back as well. Over 253 scripts of the regression set that should compile, the way back gives the statements in the order of the original for 137 scripts, where it did for 77.
- **Every place in a script has a sort key in the meta-population**, `FormalAmpersand.sortKey[Origin*SortKey]`, a text of digits that sorts as text in the order of the script: the rank of the file, the line and the column, each written as the count of its digits followed by the digits. Files rank by their paths, so that a key survives the way back. The Atlas sorts the elements of a context by these keys. An element that the Atlas puts between two others gets the origin `Atlas@<key>`, with a key strictly between theirs, which `Ampersand.Input.ADL1.FilePos.keyBetween` computes; so no element is renumbered, however often the Atlas inserts at one place. `POST /import` reads such an origin back, and writes the element at its place.
- **`/twin/edit` and `/twin/replace` answer `renamed`**: for every element that keeps its place in the script but gets another atom, such as a renamed relation and the purpose that explains it, `{from, to}` with its old and its new atom, so that the Atlas can follow the element. An element that moved and changed at once, which can happen with `/twin/replace`, has no such pair, and the Atlas sees it in `removed` and `added`.
- **A purpose is identified without its place**, by what it explains, its text and its references, as purposes were already compared. Its atom stays when the script around it changes. Objects, boxes and text items of an interface are still identified with their places.
- **Not ordered yet**: `REPRESENT`, which the typechecker turns into the type of a concept; `ROLE ... MAINTAINS`, which FormalAmpersand holds as a pair of a role and a rule without an atom of its own; `META`; and `VIEW`, which FormalAmpersand does not hold. These come after the ordered elements.
- **Regression tests**: `Ampersand.Test.Twin.OriginTest` checks that keys sort in the order of file, line and column, also past six digits, that `keyBetween` finds a key between any two keys, also a hundred times at one place, and that an origin reads back from its text, also with a path of Windows. `Ampersand.Test.Serve.ServeTest` checks that a rename keeps the order of the statements, that `renamed` pairs the old and the new atom of the relation and its purpose, that the Atlas can sort the relations by their sort keys, and that a relation that the Atlas puts between two others comes back there through `/import`, also after the script has made the round trip once more. The round trip measure `AMPERSAND_ROUNDTRIP_CORPUS` reports for every script whether its statements come back in the same order, and whether its text comes back the same line for line.
## v6.8.0 (28 December 2026)
- **The twin of `ampersand serve` is the P-structure of the user's script** ([issue #1781](https://github.com/AmpersandTarski/Ampersand/issues/1781)). The twin held the context that the compiler writes back from the typed A-structure, so the script that `/twin/edit` gave back had a signature at every relation, `IN ENGLISH REST` in its header, and every MEANING and PURPOSE rewritten as Markdown, a purpose such as `{+To know who owns what.+}` with a `>` in front. The twin now holds the context as the parser read it, and `/twin/open` gives its script as `adl` too, for a script that does not typecheck as well. That script is what `showP` prints of the parsed script; comments and the order of statements of different kinds are still lost, because a P-structure does not keep them.
- **A script that does not typecheck makes a twin as well.** `/twin/open` and `/twin/edit` answer `typed` and `diagnostics` next to the key, and keep a context that does not typecheck as a twin, because the Atlas of RAP keeps an edit with an error and shows the error at the element (design choice OK-35 of RAP). Each diagnostic is an object with its `message` and the `atom` of the element it concerns, or the name of an `element` that has no atom yet. The population of a twin is that of its last context that typechecked. `/twin/edit` answers `full: true` with the whole population when it goes from a twin that does not typecheck to one that does, and `added` and `removed` between two twins that typecheck. An edit that cannot be applied, such as one on an atom the twin does not know, still answers `ok: false` with diagnostics as text.
- **`/twin/replace {key, script}` gives a twin the context of another script**, and answers as `/twin/edit` does, so that a change of the script reaches the Atlas as the pairs it adds and removes. Only a script that does not parse is refused. An element is found again by the file name, line and column of its origin, so an element whose position shifts gets new atoms; the next step of issue #1781 makes the identity of an atom independent of its position.
- **A rename follows the typechecker.** In `owns;owns~ |- drives;drives~` with `owns[Person*Realty]` and `owns[Company*Realty]`, only the typechecker knows which `owns` is meant. The twin keeps, from its last context that typechecked, which declaration every relation in a rule, identity, view, interface, enforcement and purpose stands for, and `renameRelation` renames only those places, without writing a signature. A rename needs a name that no relation has, because with the name of another relation a place without a signature could come to stand for that relation.
- **Regression tests**: `Ampersand.Test.Serve.ServeTest` checks that the script after no edits has no added signature, no `REST` and the purpose as written, that a rename changes a rule written without signatures, that a rename to an existing name is refused and one to the own name changes nothing, that a script with a type error opens as a twin with diagnostics at its element, and that `/twin/replace` with a script that breaks a rule gives diagnostics at that rule and no changed pairs, and with the script that repairs it `full: true`, the whole population and the script as before.
## v6.7.4 (26 December 2026)
- **A rule with a union on the left of `|-` no longer gets a false warning about a Cartesian product** ([issue #1814](https://github.com/AmpersandTarski/Ampersand/issues/1814)). The violations of a rule such as `RULE ab : a \/ b |- c` are the pairs of `a \/ b` outside `c`. The normaliser rewrote them into `V[A*B] - (c \/ V[A*B] - (a \/ b))`, which has the same pairs, and the compiler warned that every evaluation of that term enumerates all pairs of `A` and `B`. It now gives `(a \/ b) - c`, which the SQL generator computes as an anti-join on `a \/ b`, so the warning goes and the violation query no longer enumerates `V[A*B]`. Eight rules of FormalAmpersand have this shape, among them `isa \/ isa~ |- isaRfx`, so every script that RAP grinds with `--build-recipe Grind` gave eight warnings about rules that its author never wrote; it now gives none. Claim PRF-33 proves in Lean that the new term has the same pairs as the old one.
- **A rule with a union on both sides of `|-` is anchored as well.** The violations of `a \/ b |- c \/ d` became `(a \/ b) /\ V[A*B] - (c \/ d)`, and the anchored-complement rewrite absorbed a complement `-e` into its anchor but not the form `V - e`, which means the same. It now absorbs both, by the law `g /\ (V - e) = g - e` that claim PRF-10 proves, so the violations are `(a \/ b) - (c \/ d)`. For the four rules of `union-left.adl` the violation queries of v6.7.3 refer 29 times to `V`; those of this version not once.
- **Regression tests**: `testing/cartesian/anchored/union-left.adl`, which fails with `--fail-on-cartesian-product` (exit 46) up to v6.7.3, and a test in `stack test` that grinds the script of a beginner with FormalAmpersand and fails on any warning, of whatever kind (`Ampersand.Test.FormalAmpersand.WarningsTest`).
## v6.7.3 (17 December 2026)
- **The SQL of an intersection of two identities reads each identity from its own table** ([issue #1812](https://github.com/AmpersandTarski/Ampersand/issues/1812)). With `CLASSIFY B ISA A` and `REPRESENT A TYPE MULTITABLE`, `B` has a table of its own, and the SQL of `I[A] /\ I[B]` read a column `B` in the table of `A`. The compiler gave no message, and MariaDB refused the query with `Unknown column 'B' in 'WHERE'`, so every rule or `ENFORCE` with such an intersection failed at run time. The generator reads an intersection that contains an identity from the table of the first identity, and turns the other terms into conditions on that table; it now does so only for a term whose column is in that table, and computes the others apart, as it already did for terms of any other kind. The same holds for a term `r;r~` in the intersection, which the generator looked up in the table of the source of the first term, while it read the table of the first identity. An intersection over one table gives the same SQL as with v6.7.2. Claim PRF-32 states that both translations of an intersection give the same pairs.
- **Regression test**: `testing/multitable/validate/issue1812.adl`, on which `ampersand validate` compares the SQL of `I[A] /\ I[B]`, `I[B] /\ I[A]`, `I[A] /\ I[B] /\ p;p~` and `p;p~ /\ I[B] /\ I[A]` with the compiler's own evaluation in MariaDB; with v6.7.2 it stops with `Unknown column 'B' in 'WHERE'`.
## v6.7.2 (15 December 2026)
- **Two DATETIME atoms on the same day with different times are different atoms again** ([issue #1809](https://github.com/AmpersandTarski/Ampersand/issues/1809)). The compiler truncates the time of a DATETIME atom to whole seconds, and since April 2024 it computed 10¹² divided by the time of day in picoseconds instead of the time divided by 10¹², so every time of day came out as (almost) midnight. `ampersand check` therefore saw `2026-12-21T10:45:00+01:00` and `2026-12-21T14:00:00+01:00` as one atom, reported violations that the population does not contain, and compared with `<` and `>` by date only. The initial population of a generated prototype had the same fault: v6.7.1 writes both atoms as `2026-12-21T00:00:00Z`. The time is now truncated to whole seconds, as intended.
- **A DATETIME with an offset is converted to UTC correctly.** The lexer added the offset as seconds instead of minutes, and with the wrong sign, so `10:45:00+01:00` became `10:46:00Z` instead of `09:45:00Z`, and one moment written with two offsets gave two atoms. A DATETIME written with `Z` is unchanged; one written with an offset now has the UTC time that the offset says, which differs from what v6.7.1 computed.
- **A DATETIME read from a spreadsheet is rounded to whole seconds.** Excel stores a time as a fraction of a day, which a floating-point number cannot hold exactly, so a cell with 10:45 holds 10:44:59.99999. With the truncation repaired it would have become the atom 10:44:59; it is now 10:45:00, the same atom as the prototype framework makes of that cell.
- **Regression tests**: `testing/Travis/testcases/Check/Issue1809.adl`, with an equality and a comparison of two DATETIME atoms on one day, and one moment written as `+01:00`, `Z` and `-05:00`, all three of which fail with v6.7.1; and `testing/Travis/testcases/Parsing/xlsxDateTime`, which requires that a spreadsheet cell with 10:45 gives the same atom as `10:45:00Z` in the script.
## v6.7.1 (12 December 2026)
- **A script with actors may use the relations of `PrototypeContext` in its rules** ([issue #1807](https://github.com/AmpersandTarski/Ampersand/issues/1807)). A rule such as `expects |- expects;PrototypeContext.ifcConcept~;PrototypeContext.isAPI;PrototypeContext.ifcConcept` compiled to a prototype, and stopped with `Undeclared relation ifcConcept` as soon as the script wrote `TO` after `MAINTAINS` or a relation with `RECORDS`. There were two causes. On its way to a prototype the compiler type checks the script to find the signature of every process rule, and it did so before it joined the script with `PrototypeContext`; those checks now see the declarations of the contexts that the recipe joins with the script, which is `PrototypeContext` for a prototype and FormalAmpersand as well for RAP. And the rules that the compiler adds are script text that it parses again, in which a relation of `PrototypeContext` was printed without its name space, as it is in the generated files; that text now keeps the name space (`prettyPrintQualified`).
- **A relaxed invariant may use the relations of `PrototypeContext` as well.** A context that assigns an invariant of an included context to a role had the same two faults when that invariant used a relation of `PrototypeContext`, because the compiler finds the signature of a relaxed invariant in the same way.
- **The generated application of any other script is the same as with v6.7.0.**
- **Regression tests**: `testing/Travis/testcases/Actors/withPrototypeContext` (a rule with `TO` and a script with `RECORDS`) and `testing/Travis/testcases/MultiContext/withPrototypeContext` (a relaxed invariant), each built with `ampersand proto --no-frontend`, the only recipe that joins a script with `PrototypeContext`. All three stop with v6.7.0.
## v6.7.0 (10 December 2026)
- **Violations of process rules lie with an actor** ([issue #1802](https://github.com/AmpersandTarski/Ampersand/issues/1802), design choices DC-29 and DC-30). The signal of a process rule showed in every session with a role that maintains the rule, so all users with one role saw the same list and none knew which work was theirs. A script can now say whose work a violation is. It has the built-in concepts `ACTOR`, a user or a work basket, and `VIOLATION`; for every process rule `r` the concept `VIOLATION OF r` has one atom for every violation of `r`, for as long as the violation exists, with the relations `src` and `tgt` for its pair, `causer[VIOLATION*ACTOR]` for the actor whose transaction made it arise, and `liesWith[VIOLATION*ACTOR] [UNI,TOT]` for the actor it lies with. `ROLE Approver MAINTAINS approved TO src;region;basketOf` names the actor that a new violation lies with; without `TO`, or when the term gives no eligible actor, it lies with its causer if the causer may take a role that maintains the rule, and else in the basket of the rule, the atom of `ACTOR` with the name of the rule. A session sees the violations that lie with its actor (`sessionActor[SESSION*ACTOR]`), in the basket of a rule that its role maintains, or with an actor it draws from (`draws[ACTOR*ACTOR]`). A user takes work by adding a violation to `take[VIOLATION*VIOLATION]` and passes it on by changing `liesWith`; an invariant keeps a violation with a basket or with a user who may take a role that maintains its rule. `RELATION approvedBy[Request*ACTOR] [UNI] RECORDS isApproved` records the actor of the transaction in which a request enters the domain of `isApproved`; nothing but the application writes such a relation, so the compiler refuses an `ENFORCE` on it, a population for it and a field that changes it. `isUser[ACTOR*ACTOR]` tells a user from a basket, and `actorRoles[ACTOR*PrototypeContext.Role]` holds the roles of a user's last login. The language has no new reserved word: `RECORDS`, `TO` and `OF` are read by their position and `ACTOR` is a concept name. The reference page "Actors and violations" of the documentation defines all of this, and the guide "Who gets which work" introduces it with an example.
- **Only a script that uses actors gets them** (DC-30). A script that names `ACTOR` or `VIOLATION`, or writes `TO` after `MAINTAINS` or `RECORDS`, gets the concepts and relations above and, for a running application, the rules by which the ExecEngine makes, places and removes the violation atoms and records the actors. The compiler writes them as Ampersand text and joins that with the script, so `ampersand export` shows them and `ampersand validate` checks their SQL. Any other script compiles to the same application as with v6.6.1. An application with actors needs prototype framework v3.3.0 or later, with its door on; without the door no session has an actor and every violation lies in the basket of its rule.
- **What actors cost at run time.** The added rules are evaluated in every transaction, and their cost grows with the number of open violations of process rules. Measured on a script of purchase requests with two process rules, with and without actors, on prototype framework v3.3.0: with 1,000 open violations a new request takes 0.11 s against 0.03 s and its approval 0.07 s against 0.03 s; with 4,000 open violations a new request takes 0.27 s against 0.04 s and its approval 0.19 s against 0.05 s. With 30 process rules and 3,100 open violations a new request, which violates all thirty, takes 0.48 s against 0.06 s; no single rule dominates that time. Installing an initial population takes 3 to 8 ms for every violation of a process rule in it, because the ExecEngine makes the atoms one at a time: 19 s against 5 s for 4,000 violations, so an initial population with tens of thousands of such violations takes minutes. The scripts and the measurements are in `memorybank/actors-transaction-time/` of the prototype framework.
- **The violations of every process rule have a table of their own**: `VIOLATION` is `MULTITABLE`. One wide table would hold three columns for every process rule, and a script of 30 process rules met the row size of 65535 bytes that MariaDB allows. A script of 200 process rules with actors compiles; its type check takes 79 s, against 4 s without actors.
- **A rule `l = r` whose sides differ in width has its violations over the wider concept.** With `CLASSIFY Manager ISA Employee`, the violations of `RULE sameTeams : leads = memberOf`, with `leads[Manager*Team]` and `memberOf[Employee*Team]`, include an employee who is no manager, so `src[VIOLATION OF sameTeams*Employee]` has `Employee` as its target.
- **`ampersand check` type checks the rules that the compiler adds for actors**, also those that only a running application has, so a fault in them shows at the first check and names itself as a fault of the compiler.
- **FormalAmpersand has the term after `TO` and the term after `RECORDS`** (`placement[Rule*Term]` and `records[Relation*Term]`), the meatgrinder fills them, and the round trip over FormalAmpersand restores a script with both. The prettyprinter writes them, and the QuickCheck roundtrip generates them.
- **Regression tests** in `testing/Travis/testcases/Actors`: three scripts that pass `check` and `validate` (placement with `TO`, the example of the guide, and rules of unequal width), a script of 30 process rules, and twelve scripts that the compiler refuses, one for each restriction.
## v6.6.1 (8 December 2026)
- **`ampersand export` writes every context of a system of contexts as a context of its own, so the export compiles again** (DC-28). Since v6.4.0 a declaration holds no dot (DC-27), and the export of a system wrote one joined context with declarations such as `RELATION Catalogue.price[Catalogue.Product*Catalogue.Price]`, which the compiler refuses. The export now writes a `CONTEXT Catalogue` block that declares `price[Product*Price]`, refers to another context with the prefix that the context itself has for it, and is preceded by its `INCLUDES` statement, with `AS` and `NAMED` where the system has them. A population, classification, purpose, `ENFORCE` or `ROLE … MAINTAINS` stays in the context that wrote it, which the compiler now records while it joins the contexts, so an included context compiled on its own is the same before and after the export. A system with two contexts of one name, such as `old` and `new` of a migration, is exported as a file per context. `FRONTEND` statements are written again as statements. The compiler records every inclusion in the metadata of the compiled context, because the labels alone do not tell which context includes which. A new test in `stack test` exports every system in `testing/Travis/testcases/MultiContext/shouldSucceed`, reads the export with the parser, and requires the same compiled context, from the top and for every included context on its own; with the old export 21 of its 23 scripts failed, all those that include a context. What the compiled context does not hold is not in its export: the interfaces of a context on another database, and which of two contexts wrote which pairs of one relation (DC-28).
## v6.6.0 (8 December 2026)
- **A term that needs the join of two concepts with two smallest common generalisations is reported as an ambiguity** ([issue #1794](https://github.com/AmpersandTarski/Ampersand/issues/1794)). With `CLASSIFY Document, Claim ISA Artefact`, `CLASSIFY Document, Claim ISA Publicatie` and `CLASSIFY Artefact, Publicatie ISA Ding`, a `Document` and a `Claim` come together in `Artefact` and in `Publicatie`, and neither is a specialisation of the other. The compiler picked one of the two by the order of their names, so the verdict on `r;s`, with `r[Tekst*Document]` and `s[Claim*Naam]`, depended on a name: with `REPRESENT Artefact TYPE MULTITABLE` the term was a type error, and after renaming `Artefact` to `Item` it was accepted. In three of the four variants (no marked concept, or either one marked) the compiler reported nothing. It now reports `Ambiguity in the composition r;s`, names both candidates, and offers `r;I[Artefact];s` and `r;I[Publicatie];s`, or a `CLASSIFY` that relates the two. The verdict no longer depends on names nor on `MULTITABLE`. The same message holds for the other operators that bring two concepts together: union, intersection, difference, inclusion, equation, relative addition, the diamond and both residuals. Such a typology stays allowed; one root per typology suffices, and the compiler requires it as before. The test `Ampersand.Test.TypeChecker.AmbiguousGeneralisationTests` in `stack test` checks the message, the independence of names and of `MULTITABLE`, and the three ways to resolve the ambiguity. [Concept hierarchies](docs/reference-material/concept-hierarchies-and-database-mapping.md#the-join-of-two-concepts-and-when-it-is-ambiguous) claimed that a typology is a join-semilattice; it now says that it has one root, and explains the ambiguity.
## v6.5.0 (4 December 2026)
- **A prefix that names neither an included context nor the context itself is an error.** A dot separates the name of an included context from the name of a thing in that context (DC-3), so it has no other meaning. `fees.Payment` in a context that includes no context `fees` was a concept of its own, stored in a table `fees.Payment`; the compiler now refuses it and says to write `Payment` or to include the context. The name spaces of Ampersand itself, `PrototypeContext` and `FormalAmpersand`, are exempt (DC-27).
- **The example scripts of the published documentation are checked with the released compiler.** `scripts/check-docs-examples.js` compiles every code block in `docs/` that starts with `CONTEXT`, and the workflow "Documentation hygiene" runs it on the branch `documentation`, which the site publishes. On that branch 17 of 30 scripts failed to compile; they are repaired there.
## v6.4.0 (3 December 2026)
- **A statement that declares a thing declares it in its own context, so the name it declares holds no dot.** A dot separates the name of an included context from the name of a thing in that context (DC-3), so it has a meaning only where a script refers to a thing. `RELATION Reg.phone[Reg.Person*Phone]` in a context that includes `Reg` was accepted, and became a view on the database of `Reg` of a relation that `Reg` does not declare; the parser now refuses it and says to write `RELATION phone`. The same holds for `RULE`, `CONCEPT`, `IDENT`, `VIEW`, `PATTERN`, `ENFORCE` and `INTERFACE`. The name spaces of Ampersand itself, `PrototypeContext` and `FormalAmpersand`, are exempt, because the scripts of Ampersand declare their things in them. No script in this repository declared a name with a dot outside those name spaces. The QuickCheck roundtrip generates names of one part for declarations.
- **A name whose prefix is the name of its own context refers to a thing of that context, with a warning that the prefix is superfluous.** `Reg.extra;foo~` in the context `Reg` was the error `Undeclared relation Reg.extra`, because the compiler read `Reg.extra` as a name of its own with a dot. It now reads it as `extra`. An included context with the same name as the including one takes precedence, as before.
## v6.3.0 (3 December 2026)
- **The JSON files of a prototype name a concept in a name space with its dot again.** Since v6.2.0 the compiler wrote `PrototypeContextNavMenuItem` for the concept `PrototypeContext.NavMenuItem` in `relations.json`, `rules.json` and `interfaces.json`, so the installer of every prototype stopped with "Concept 'PrototypeContextNavMenuItem' is not defined". The unique text of a name read it as the name of a context, which has no name space since v6.2.0 (DC-26); it now splits the name on its dots. `stack test` checks that this text keeps the dots of a name space.
- **Concepts that have a specialisation but no generalisation in common are a type error at their `CLASSIFY`.** `CLASSIFY R IS P /\ T`, where `P` and `T` have no common generalisation, makes a typology with two most generic concepts, which cannot be stored in one table. The compiler said so as an internal error without a position; it now reports the error at the statement, names both concepts, and shows the `CLASSIFY` that resolves it.
- **`ampersand export` writes `SERVICE` for a service and keeps the `LABEL` of a role.** It wrote every `MAINTAINS` statement with `ROLE`, so a service came back as a role. A new QuickCheck property requires that every `MAINTAINS` statement keeps its roles, their labels and whether each is a service.
- **A population that `ampersand population --output-format XLSX` writes comes back exactly from the spreadsheet.** A relation that is stored in the table of its target was written without the `~` that tells its direction, a link table was headed with the name of its table and written in the order of storage, and the reader turned a valid header such as `showADL` into `showAdl`. The six rules of FormalAmpersand that a meta-population read back from a spreadsheet violated were caused by this, not by the meatgrinder. A new test in `stack test` sends the meta-population of every round-trip script through a spreadsheet (read as with `--no-trim-cellvalues`, which keeps the spaces around a text) and requires every pair.
- **`stack test` requires that the meta-population of every round-trip script violates no invariant of FormalAmpersand,** so that a transformer of the meatgrinder that writes a wrong pair or misses one fails the suite.
- **The items of a box have a sequence number in FormalAmpersand** (`sequenceNr[BoxItem*SequenceNumber]`), so that a box that is made in an Atlas, without positions in a script, keeps its order when the script is restored.
- **`AtlasImport` is removed.** It read the nested JSON of an interface on a RAP branch of July 2024, had no test, dropped the part of a rule after `|-` and set the service flag of a role the wrong way round. A `.json` script and `POST /import` read the meta-population of the tested round trip only, and say so for other JSON (AmpersandTarski/RAP#392 asks RAP to export that form). The unused remains of the command `atlas-import` are removed as well.
## v6.2.0 (3 December 2026)
- **`ENFORCE r~ := t` compiles.** A `:=` statement with a flipped relation on its left-hand side stopped the compiler with the message `Alternative 3 in pEnforce2aEnforce`, because the case for it expected an inclusion where the statement gives an equality. `>:` and `:<` with a flipped relation already compiled.
- **The rules of an `ENFORCE` statement say which relation they maintain and whether they add or remove pairs, so the prototype framework can repair them with one SQL statement per table** ([issue #1762](https://github.com/AmpersandTarski/Ampersand/issues/1762), [issue #1695](https://github.com/AmpersandTarski/Ampersand/issues/1695)). The ExecEngine repaired a rule of `ENFORCE r := t` one pair at a time: for every violation it built the text `{EX} InsPair;r;A;a;B;b`, split it on `;` and stored one pair, so loading a model with a million derived pairs could take hours, and an atom with a `;` in it broke the call. Every rule that an `ENFORCE` generates now has the field `enforce` in `rules.json`, with the signature of the relation and the operation `insert` (its violations are pairs that `r` lacks) or `delete` (pairs that `r` has too many). The compiler records the operation where it makes the rule, because the term cannot tell: the rule that removes pairs from `ENFORCE light := trigger` reads `light |- trigger`, with a relation on both sides. Every relation in `relations.json` gets the field `maintainedByEnforce`, which is true when the relation is the left-hand side of an `ENFORCE`, stored as a table or as a view, so a data migration can derive which relations the prototype computes again instead of keeping that list by hand. The pair view stays, so a framework that does not know the field keeps repairing pair by pair. A framework that knows it fills the pairs of `ENFORCE sameGroup := inGroup;inGroup~ - I[Item]` and `ENFORCE tagged := inGroup;inGroup~;tag` for 1,000 items in groups of 100 (199,000 pairs) with the same result as before; `memorybank/enforce-set-based/experiment/` holds the script, the measurements and the claim PRF-30 that the two ways leave the same population. The test `Ampersand.Test.Enforce.EnforceOperationTests` in `stack test` checks the operation and the relation of the rules of `:=`, `>:`, `:<`, a union and a flipped left-hand side.
- **A twin of a script can rename a relation or a concept in the terms that FormalAmpersand holds** ([issue #1781](https://github.com/AmpersandTarski/Ampersand/issues/1781), claim PRF-29). This is the first part of a twin of the script in `ampersand serve`, with which the Atlas of RAP will edit a script and show the compiler's messages while the user edits. The meatgrinder writes every relation in a term with its full signature, so `owns[Person*Realty];drives[Person*Car]~` names the declaration of each occurrence. The new module `Ampersand.Twin.Terms` reads such a text, the term of a rule included, renames a relation in it and leaves a relation with the same name and another signature alone, renames a concept wherever a term names it, and lists the places where a relation is used, from left to right, for a link to its first use. The new test `Ampersand.Test.Twin.TermsTest` in `stack test` checks these edits.
- **`ampersand serve` holds twins: `POST /twin/open {script}` and `POST /twin/edit {key, edits}`** ([issue #1781](https://github.com/AmpersandTarski/Ampersand/issues/1781)). A twin is the typechecked context of a script, in the form that the compiler writes back from the A-structure, together with its meta-population, under a key that is a hash of the context. `/twin/open` answers the key and the population, as pairs per relation of FormalAmpersand. `/twin/edit` applies a list of edits as one transaction and typechecks the result once; when it typechecks, the service keeps it as a new twin next to the old one and answers the new key, the pairs that the Atlas must add and remove, and the script. Otherwise it answers the diagnostics and keeps the old twin. The first edit is `renameRelation`: an element is named by its atom in the population, and the relation is renamed in its declaration, its rules with their violations, identities, views, enforcements, interfaces, populations and purposes, while a relation with the same name and another signature keeps its name. A rename to the name of a relation with the same signature is refused, because it would merge two relations. The service keeps 256 twins and forgets the one asked for longest ago. `stack test` checks both endpoints.
- **`ampersand export` keeps the MEANING and PRAGMA of a relation without `DEFAULT`.** The prettyprinter wrote them only after a `DEFAULT`, so the export of most scripts lost the meaning of every relation. A markup that the export writes is marked `MARKDOWN`, the form it is written in, where it was marked `REST`, so that reading it back no longer changes it. The meatgrinder wrote every pair of `FormalAmpersand.decMean` twice, because the relation was defined twice; a script restored from the meta-population got every meaning of a relation twice. The round trip over FormalAmpersand compares exports, which both lost the meanings, so it saw none of this; it does now.
- **The name of a context is an identifier without a dot, with an optional `LABEL`** ([issue #1783](https://github.com/AmpersandTarski/Ampersand/issues/1783), design choice DC-26). A dot puts a name in the name space of a context, and a context stands in no other context, so `CONTEXT Registry.Permits` is refused with a message that suggests `CONTEXT RegistryPermits LABEL "Registry.Permits"`; until now the compiler accepted it as the context `Permits` in the name space `Registry`. A context name in double quotes, the deprecated form, becomes the identifier of its letters and digits with the quoted text as its label: `CONTEXT "Ver. 2 model"` was a parse error and is the context `Ver2model` with the label `"Ver. 2 model"`. The label of such a name was lost for every kind of name, and is kept now. The warning about a name in double quotes suggests the name that the compiler uses, where it suggested another one: `RaP4AccountMgt` for `"RAP4 AccountMgt"`, which the compiler names `RAP4AccountMgt`. `scripts/interfaces-outside-contexts.py` wrote `ON IN` for a context name in double quotes; it now writes the identifier after `ON` and turns the name of the context into that identifier with the quoted text as its `LABEL`.
- **A meta-population can be read as a script: as a `.json` file and through `POST /import` of `ampersand serve`.** The JSON that `ampersand population --build-recipe Grind --output-format JSON` writes, and that `POST /population` answers, is restored by the way back of the round trip over FormalAmpersand, so `ampersand export script_generated_pop.json` writes the script again, everything except the atoms. Until now `POST /import` read only the nested dump of an Atlas, which it still reads. The test of `ampersand serve` sends what `/population` gives to `/import` and checks that the restored script compiles.
## v6.1.1 (1 December 2026)
- **A back-end restores only the classifications that a context on its database states** ([issue #1776](https://github.com/AmpersandTarski/Ampersand/issues/1776)). The application of a database stores every atom of a specific concept in the table of its generic concept when the two have tables of their own, and the prototype framework did that for every classification it saw, also for a classification that another context states between two concepts of another database. Under the database users of `ampersand deploy` (DC-25) that write was refused: with `School NAMED Campus` stating `CLASSIFY Library.Member ISA Person`, the installation of a context `Town` that reads Campus answered 500. The joined context of a system now records, as metadata `multicontext.classify`, the classifications that the contexts on its own database state, and `concepts.json` lists per concept the generalizations that those classifications reach, as `restoredGeneralizations`; in a script that is no system of contexts these are all generalizations. `ampersand deploy` grants a back-end write rights on the database of the generic concept of every classification that a context on its database states, also when both concepts belong to one other database, where it granted none before.
## v6.1.0 (30 November 2026)
- **The use of an interface can carry its declaration: `INTERFACE Plots ON Garden FOR Volunteer : "_SESSION";V[SESSION*Plot] cRud BOX<TABLE> [ ... ]`.** That statement is short for the declaration `INTERFACE Plots : "_SESSION";V[SESSION*Plot] cRud BOX<TABLE> [ ... ]` followed by the use `INTERFACE Plots ON Garden FOR Volunteer`, so the name is written once. `FROM`, `FOR`, `TRANSACTIONAL`, `API` and `LABEL` keep their meaning in the short form. The long form stays, because it lets one declaration run on more than one context. A use without a term after it still refuses `TRANSACTIONAL` and `API`, which belong to a declaration. `ampersand export` and the prettyprinter write the short form, so the QuickCheck roundtrip in `stack test` tests it, and a known-answer test checks that both forms give the same interfaces. `scripts/interface-on-shorthand.py file.adl dir ...` joins a declaration with its only use in the same file; it rewrote 363 interfaces in 149 scripts of this repository and left 18 uses in the long form: an interface used twice, two declarations with one name, a use with a comment on it or right above it, and a use inside `--#IF`. Scripts in the short form compile only with a compiler that has this release, which a framework image with compiler 6.0.1 does not have. See [Interfaces](docs/reference-material/interfaces.md#syntax-of-interface-statements).
- **The round trip over FormalAmpersand is tested: a script is ground to its meta-population and restored from it.** The meatgrinder lifts a script to a population of FormalAmpersand, and the new module `Ampersand.Input.FromMetaPopulation` restores the script from that population, everything except the atoms. `stack test` makes the trip for every script in `testing/Travis/testcases/FormalAmpersandRoundtrip` and compares the meta-population, the export and the metadata of the original with those of the restored script. Until now no test looked at what the meatgrinder writes: the regression runner compares exit codes, and the files `*_generated_pop.json` are kept out of git. FormalAmpersand gets what the round trip needs: the positions of relations and of the segments of a violation, the language of a context, labels, `TRANSACTIONAL`, `SERVICE`, the template and attributes of a box, the label of a text in a box, `CLASSIFY C IS A \/ B`, and the pattern in which a `CONCEPT` or `MAINTAINS` statement stands. The meatgrinder writes a markup as Markdown instead of plain text, and includes the markup of a message. The identifiers of markups, meanings, object definitions, subinterfaces and box items are made of what they contain and their own position, so a restored script has the identifiers of the original. The members of a union are kept sorted. `IDENT`, `VIEW`, `ENFORCE`, a term of roles after `FOR`, `FRONTEND` and systems of contexts (`INCLUDES`, `NAMED`) are not in FormalAmpersand yet; each has a script that the test expects to differ. Over the regression set, 167 of 232 scripts make the round trip completely; `AMPERSAND_ROUNDTRIP_CORPUS` makes the test measure any list of scripts. The prototypes that the compiler generates for those 232 scripts are byte for byte those of v6.0.1. `memorybank/tools/compare_compiler_output.sh` now recognises the banner of `database.sql` when the version is followed by a short branch name. See [The round trip over FormalAmpersand](docs/reference-material/metamodel-and-meatgrinder.md#the-round-trip-over-formalampersand).
## v6.0.1 (30 November 2026)
- **An `ENFORCE` whose term starts with the identity of a specialisation fills its relation with the pairs of that term** ([issue #1775](https://github.com/AmpersandTarski/Ampersand/issues/1775), claim PRF-28). With `CLASSIFY B ISA A`, `ENFORCE s := I[B];r` filled `s` with every pair of `r`, also with a source that is no `B`, and so made that source a `B`. The normaliser dropped a leading `I[B]` whatever its concept was, so the SQL of the conjunct read `r` alone; `ampersand check` and `ampersand validate` reported nothing, because they look at the rule and not at its conjuncts. The normaliser now drops an identity only when its concept is the source or target it meets. For the same reason it no longer drops `I[A]` for a generalisation `A`, and no longer rewrites `I[A];I[B]` to `I[meet(A,B)]`: both keep the pairs but change the signature, so that a complement above the term was taken over a smaller universe. A rule with such a term now has the violations that its term gives. The new test `Ampersand.Test.Normalizer.ConjunctSoundnessTests` in `stack test` compares the violations of every rule with those of its conjuncts, and `proofs/rewriteLaws/RewriteLaws.lean` proves the two laws and refutes the three former ones.
- **`scripts/interfaces-outside-contexts.py` keeps the line endings of a file.** It wrote a file with Windows line endings (CRLF) back with Unix line endings, so that every line of the file showed as changed. The two scripts under `memorybank/` that v6.0.0 left with an interface inside a `CONTEXT` block are rewritten as well.
## v6.0.0 (29 November 2026)
- **Ampersand 6 changes the syntax of interfaces, so a script with an interface inside a `CONTEXT` block has to be rewritten once**, with `scripts/interfaces-outside-contexts.py`. `ampersand deploy` compiles inside the image of the prototype framework, so a deployment of a script in the new form needs a framework image whose compiler is 6.0.0 (`FRAMEWORK_IMAGE`).
- **An interface stands outside every `CONTEXT` block, and its declaration is separate from its use. This changes the syntax: a script with an interface inside a block no longer compiles.** The declaration says what an interface shows, `INTERFACE Plots : "_SESSION";V[SESSION*Plot] cRud BOX<TABLE> [ ... ]`, and the use says on which context it runs and for which roles, `INTERFACE Plots ON Garden FOR Volunteer`. `ON` is required, and `FROM "file"` names the file of that context when it stands in another file, as in an inclusion statement. A use finds its declaration in the file in which it stands, or in a file that its context brings in with `INCLUDE`; the names in the declaration are those of the context after `ON`, and the compiler checks the declaration for every use, so one declaration can run on several contexts. `TRANSACTIONAL` and `API` stay with the declaration. An interface does not travel along an inclusion: a migration context declares the interfaces of the desired system that it offers, as the migration of the RAMiCS 2024 paper needs, and offers none of the existing system. The compiler reports an interface inside a block with the two lines to write instead, and `scripts/interfaces-outside-contexts.py file.adl dir ...` rewrites scripts in that way, keeping their comments; it rewrote the 360 interfaces of the 139 scripts in this repository. `ampersand export` writes the new form. See [Interfaces](docs/reference-material/interfaces.md#syntax-of-interface-statements) and design choice DC-22.
- **The interfaces of every context on a shared database run on its one back-end.** `NAMED` names the back-end of a context, with its database (DC-23). Since v5.12.0 the interfaces of a context that shares the database of the context that installs it were not generated, with a warning; now that back-end offers them, under their prefix, such as `Registry.People`. The name spaces of the contexts stay apart.
- **A front-end: `FRONTEND Desk ON Registry FOR Clerk`.** A back-end can have several front-ends, and a front-end talks to one back-end. A front-end offers the interfaces of its back-end that are for one of its roles or a role below it, and the interfaces without `FOR`; without `FOR` it offers every interface of its back-end. The statement stands outside every block, in the script or in a file of its own, and the compiler joins the statements of all files of the system; it refuses only what no deployment can realise, such as a front-end that talks to two back-ends or a front-end with the name of a back-end (DC-24). `ampersand deploy` makes every front-end a service of its own: a web server that serves its interfaces and passes the requests to `/api/` on to its back-end, so that the browser sees one origin, and `system.json` lists the front-ends. The new option `ampersand proto --for-frontend Desk` generates the interfaces of one front-end.
- **Every back-end gets a database user of its own, with the rights of what its context reads and writes** ([issue #1719](https://github.com/AmpersandTarski/Ampersand/issues/1719)). `ampersand deploy` gave every application one user with all rights on the whole database server, so an application could change or drop the database of a context it only reads. It now writes `db-init/01-grants.sh`: every back-end has every right on its own database, `SELECT` on the databases it reads, and `SELECT`, `INSERT`, `UPDATE` and `DELETE` on a database it writes, where it enforces a rule on a relation of another context, classifies into a concept of another context, or has an interface that can change its data (DC-25). The compose file gives every back-end its own user and a password from the environment. For the migration of the proof of concept the generated rights are those that the framework's migration test kept in a file of its own: the migration reads `old`, reads and writes `new`, and `old` and `new` have their own database only.
- **Roles can form a hierarchy, and the roles after `FOR` can be combined with `\/`, `/\` and `-`** ([issue #1376](https://github.com/AmpersandTarski/Ampersand/issues/1376)). The statement `ROLE FunctionalMaintainer, TechnicalMaintainer ISA Maintainer` gives both roles everything `Maintainer` has: the interfaces for `Maintainer` and the rules it maintains, so they also see the violations of those rules. The hierarchy is transitive, and a cycle in it is an error. After `FOR`, a role stands for itself and every role below it, and `INTERFACE PersonalInfo FOR User - TechnicalMaintainer` is for every role below `User` except the technical maintainer. A role term that stands for no role at all is an error, because an interface without roles is for every role. The compiler computes the roles of every interface and every rule when it compiles, so `roles.json`, `openapi.json` and the metapopulation hold plain lists of roles and the prototype framework needs no change; the consequence is that a difference excludes a role and not a person, so a user with both `User` and `TechnicalMaintainer` active still uses `PersonalInfo` through the role `User`. FormalAmpersand gets the relations `isaRole` and `isaRolePlus`, with rules that make `isaRolePlus` exactly the transitive closure of `isaRole` and irreflexive, and the rule `inheritMaintains`: `isaRole;maintains |- maintains`. No such rule holds for `ifcRoles`, because a difference after `FOR` may exclude a role from an interface of a role it is ISA. The reference page on [role hierarchies](docs/reference-material/syntax-of-ampersand.md#role-hierarchies) describes the syntax; the regression tests are in `testing/roleHierarchy`, and a known-answer test checks the roles of six interfaces.
- **The grid experiment behind the diagnosis of issue #1763 is kept in `memorybank/except-union/experiment/`** ([issue #1763](https://github.com/AmpersandTarski/Ampersand/issues/1763)). It measures three translations of a difference `l - r` against a union, an intersection of unions and a closure, at three sizes and two column widths, and holds the violation queries, the schema, the script and the runs on MariaDB 10.6 and 12.3, so that the measurement before a change of that translation can repeat it. Generated prototypes are not affected.
- **AI development instructions apply across agents.** The new root `AGENTS.md` directs all AI development agents to the existing `CLAUDE.md` and records the verification, proof, documentation, and scope discipline illustrated by issue #1683. References to Claude as a development partner apply to all AI agents; tool-specific configuration remains specific.
- **The regression test of issue #1728 also checks the pairs that the violation queries return** ([issue #1728](https://github.com/AmpersandTarski/Ampersand/issues/1728)). The test `testing/Travis/testcases/DeltaQueries` compiled the script of the issue and checked only the exit code. The script now holds a population of six requirements, and the test also runs `ampersand validate`, which compares the SQL of every term with the pairs that the compiler computes from its meaning. On that population the chain of differences keeps 8 of the 15 pairs of `same`.
- **Ampersand targets MariaDB 12.3, the current long-term-support release** ([issue #1763](https://github.com/AmpersandTarski/Ampersand/issues/1763)). MariaDB 10.6, which `ampersand deploy` put in the `docker-compose.yml` it generates, left community maintenance on 6 July 2026, and MariaDB 12.3 is maintained until 2029. The generated `docker-compose.yml` now uses `mariadb:12.3`, sets `MARIADB_AUTO_UPGRADE=1`, so that a database volume made by an older MariaDB has its system tables upgraded at startup, and checks its health with `mariadb-admin`, because the MariaDB images since 11.0 no longer contain `mysqladmin`, `mysql` and `mysqldump`. A volume of MariaDB 10.6 with data started as healthy under the new template in 8 seconds, with its data intact. The CI workflows, `docker-compose.yml`, `scripts/test-local.sh`, the instructions for the regression database and the deployment of the migration demonstration use MariaDB 12.3 as well; `scripts/test-local.sh` stops with an instruction when an existing regression container runs another image. The reason to move now is one of the causes of issue #1763: MariaDB 10.6 and 10.11 add an index to a materialised subquery only when its key is at most 1000 bytes, and a pair of `VARCHAR(255)` columns in UTF8MB4 is 2044 bytes, so a join with such a subquery became a nested loop without an index. On MariaDB 11.4 and later, including 12.3, the same intersection of two unions took 0.22 to 0.36 s instead of 3.2 s.
## v5.15.0 (2 November 2026)
- **A script can make requirements on the CRUD rights of its own interfaces.** The context `PrototypeContext` now says of each interface on which concept it opens (`ifcConcept`) and whether it, or a box inside it, can create, update or delete (`ifcCanCreate`, `ifcCanUpdate`, `ifcCanDelete`). Until now only `label`, `ifcRoles`, `isPublic` and `isAPI` were there, so a rule such as "every atom of this kind is editable in some interface" had nothing to read. Write such a rule as a signal rule, because the compiler checks invariants before the metapopulation exists. A model that keeps a database between two compiler versions gets four new columns or tables, and needs its metapopulation installed again.
## v5.14.0 (30 October 2026)
- **The lexer reads a script in time and memory proportional to its length.** For every operator, symbol or bracket the lexer converted the whole rest of the file to `Text`, once to test whether an operator starts there and once more to hand the rest back; a token therefore cost work in proportion to everything after it, and lexing a file cost the square of its length. A script full of terms paid for it: the 268 kB `schermen.adl` of the Artefactenkaart took 92 s and 24.7 GB of memory (10.6 GB maximum residency) to compile, and its compilation in a 16 GB Docker build ran out of memory. The test now looks at the first characters of the input only, and the rest of the input stays a `String`. The same model compiles in 14 s with 94 MB; the generated files are identical.
- **The Diagnosis chapter now contains an oscillation analysis with one diagram per risky cycle.** The compile-time oscillation analysis already warned on the command line; the functional design document now shows the same finding as a picture: the rules of each risky cycle drawn as a signed triggering graph, in which an arrow A → B says that a repair action of rule A can create new violations of rule B, labelled with the relation being written (`+` inserts, `-` deletes or merges). The heavy dashed arrow marks the deletion that makes the cycle non-monotone — the place where an oscillation can arise. When the analysis finds nothing, the chapter says so explicitly. The design and its literature grounding are documented in `docs/ongoing-research/visualizing-oscillation-cycles.md`.
- **The ExecEngine runs the rules of `ENFORCE` statements in the order of their dependencies** ([issue #1749](https://github.com/AmpersandTarski/Ampersand/issues/1749)). The list of rules a role maintains in `roles.json` was ordered by rule name, and the name of a `Compute` rule is a hash, so the ExecEngine ran the rules of `ENFORCE` statements in an arbitrary order. Within a round it applies every insertion at once, so a derived relation that reads another was computed before it whenever the hash order said so, and a chain of derived relations needed one round per link, with every affected query run in full in every round; on the FC5 deployment of 30 October 2026 the last of five links ran its query while the first link was still empty. The compiler now lists the rules of the `ENFORCE` statements first, each statement after the statements whose relation its term reads, and the other rules after them in the order of their names. The fixpoint is the same, only the number of rounds changes: a round checks the rules the transaction had affected when the round started, so a chain fills in one round when the transaction touches a relation that every link reads, as an import does, and a transaction that touches only the input of the first link still brings one link per round into the loop. The prototype framework already runs the rules in the order of `roles.json`, so it needs no change.
- **The SQL of `I[A] /\ e;e~` selects the atoms of `A` that have a partner in `e`, and no longer computes `e;e~` first** ([issue #1748](https://github.com/AmpersandTarski/Ampersand/issues/1748)). The term `I[A] /\ e;e~` denotes the domain of `e` on the atoms of `A`: the pairs (x,x) with x in `A` and a partner of x in `e`. The generator had an optimised translation for the complement form `I[A] /\ -(r;r~)`, the atoms without a partner, but translated the positive form through the general case of an intersection: it computed `e;e~` as a self-join of `e`, one row per pair of rows of `e` that share a target, and kept the diagonal afterwards. A target that n rows share costs n² rows. On the FC5 deployment of 30 October 2026 the `Compute` query of the derived relation `eisSamenvoegbaar` read `I[Eis] /\ productVorm;productVorm~` 142 times, and `productVorm;productVorm~` holds 1 871 326 rows for 5 640 pairs, because one form is shared by 801 requirements; the query had been running for 405 seconds when it was captured, while `eisFacetGelijk`, the first link of its chain, was still empty. The generator now writes `select ins."A" as src, ins."A" as tgt from "A" as ins where ins."A" in (select src from (e)) and ins."A" is not null`, for any term `e`, in both orders of the intersection, and the range form `I[A] /\ e~;e` with the target column of `e`; the concept table stays in the query, so `I[Sub] /\ e;e~` restricts to the atoms of a smaller concept. The special case fires where the term stands as a sub-term of a rule, as in `(I[Eis] /\ product;product~);eisGelijkBuitenOpsommingen`; when the whole rule is `I[A] /\ e;e~ |- s`, the normalisation of the rule spreads the intersection over the conjuncts and the shape is no longer there, so those conjuncts keep the general translation. The claim that the two translations select the same pairs is PRF-21 of the proof track, machine-checked in Lean 4 (`proofs/domainOfRelation/`); the regression test `testing/Travis/testcases/DomainOfRelation` pins the outcome of every covered shape against the compiler's evaluator.
- **A pull request that changes no build input is no longer blocked by checks that never run.** Branch protection on `main` requires the jobs of the workflows `Build and test` and `Check Code Quality`, but both workflows started only when a push changed a build input (`src/**`, `testing/**`, `package.yaml`, ...). A pull request whose last commit changed only documentation or `ReleaseNotes.md` therefore waited for ever: GitHub leaves the checks of a workflow that a `paths:` filter keeps from starting in the state pending, and a pending required check blocks the merge. The filter is now a first job of each workflow (`dorny/paths-filter`), and the heavy jobs run only when it reports a change; a job that is skipped this way counts as passed, so the pull request merges as soon as its other checks are green. The list of build inputs is the same, and the heavy jobs still run for every change to it. On a branch the filter compares with the merge-base with `main`, so a branch that changed the build keeps building until it is merged; on `main` it compares with the commit before the push.
- **`ampersand proofs` no longer fails on a script without concepts named A, B, C and D** ([issue #1725](https://github.com/AmpersandTarski/Ampersand/issues/1725)). The derivation rules of the normaliser are written in Ampersand syntax with `A`, `B`, `C` and `D` as placeholder concepts, and the compiler looked those placeholders up in the concept map of the script under analysis, so `ampersand proofs` stopped with the fatal error "Concept lookup failed in dRule" on almost every script. A placeholder now gets a concept of its own, as the relation names `r`, `s` and `q` already had, and the rules no longer depend on the script. A regression test in `testing/proofs/` runs the command on a script that declares no concept named `A`, `B`, `C` or `D`.
- **The second absorption law of the normaliser is corrected: `(r\/-s)/\s = r/\s`.** The law set `tceDerivRules` in `NormalForms.hs` stated `(r\/-s)/\s = s-r`, which is false: take `r = s = {(a,b)}`; the left-hand side contains `(a,b)` and the right-hand side is empty. The set serves the confluence analysis of `ampersand proofs`, and not the normalisation of rules into SQL (`conjNF`), so generated prototypes are not affected; a proofs report could present the false step as an equivalence. The five absorption laws are now machine-checked in Lean 4 (`proofs/rewriteLaws/`, proof-track claim PRF-22). The commented-out law sets `tciDerivRules` and `taeDerivRules`, which held two more laws that are false as written and one with inconsistent signatures, are removed.
## v5.13.0 (30 October 2026)
- **A derived relation can be a database view: `ampersand proto --derived-views`** ([issue #1744](https://github.com/AmpersandTarski/Ampersand/issues/1744)). Until now every `ENFORCE r := term` became a stored table that the ExecEngine keeps equal to the term, with two rules per statement that run after every transaction; on FC5 that is 78 rules and 19% of the SQL of all conjuncts. With the new option the compiler generates `CREATE VIEW` for `r` on the SQL of the term instead, after the tables it reads and after the views it reads. The relation can no longer lag behind, nothing maintains it, and every rule and interface reads it as before. The ExecEngine rules of the statement, the delta table and the candidate queries of `r` are not generated; a conjunct that reads a view is listed as affected by every relation the view reads, so it is re-evaluated when one of them changes, and it keeps full re-evaluation. A field on such a relation is read-only, and the compiler warns where a script writes to it. A property rule of such a relation (`[PROP]`, `[UNI]`, ...) is left out when the shape of the definition guarantees the property, because the rule would recompute the view to find nothing; a property the shape does not guarantee keeps its rule. A relation stays a stored table, and the compiler says why, when a rule reads it and the database would compute its view in full (its definition, with the other views substituted, holds a union or a closure), when an interface field reads it and the definition holds a closure, when it is named in `--materialize` (repeatable, or comma-separated), when another `ENFORCE` writes it, when it has a `POPULATION`, when its definition is cyclic, and when it belongs to a context on another database; the first two decisions are taken together until stable, because a relation that stays stored can make a view that reads it mergeable. `--view` (repeatable, or comma-separated) makes a relation a view in spite of its readers. The compiler warns for a view whose definition holds a closure, reports per derived relation whether it is a view and whether the database merges it, and checks that shape test against the SQL of the view. `relations.json` gains the field `storage` (`"table"` or `"view"`). The option is off by default: a prototype framework that does not know the field installs and reads such a prototype, but cannot delete an atom that occurs in a derived relation, because it writes to every relation of the atom's concept. `ampersand validate` creates the views in its temporary database and checks every query that reads them; the compiler's own evaluator gives a view the population of its definition. Measured on FC5 (16 derived relations, 1 285 requirements, MariaDB 10.6, server-side): the conjuncts that `admin/execengine/run` evaluates for the derived relations go from 255 to 7 ms per run, the 38 field queries of its search interface stay at 3 ms, and `evaluate/all` costs what it cost before (4.3 s) once the four derived relations whose views the database computes in full at every use are stored; with every derived relation a view, two rules that join such a view make `evaluate/all` three times slower, which is why the compiler now keeps such a relation stored by itself. The measurement stands in `memorybank/derived-views/measurement-fc5.md`. A falsification experiment on a synthetic model of 1 000 to 64 000 atoms (`memorybank/derived-views/experiment/results.md`) confirms that a view selects the pairs the stored relation holds, and shows where views cost more: a write whose rules join a view with a union or a closure costs 3 to 10 times more than with stored tables, which is the reason for the automatic decision above, while a view of one `SELECT`, which the database merges into the reading query, reads one atom about 0.03 ms slower than a table at every size. Such a view carries no `DISTINCT`, so it may yield a pair twice; every generated query that reads it applies its own `DISTINCT`. The claim that the view selects the pairs the materialised relation would hold is PRF-19 of the proof track, status `stated`. The reference page on the [ENFORCE statement](docs/reference-material/syntax-of-ampersand.md#derived-relations-as-views) describes the option, and `memorybank/derived-views/DesignChoices.md` carries the design choices.
- **The database can enforce what it can enforce by itself: `--foreign-keys`** ([issue #1744](https://github.com/AmpersandTarski/Ampersand/issues/1744)). The generated `database.sql` carried no foreign key (FC5: 93 tables, 0 foreign keys). With the new option every column that holds an atom of a concept gets a `FOREIGN KEY` to the key column of the table of that concept, where that key is a primary key, with `ON DELETE RESTRICT ON UPDATE RESTRICT`; the statements follow all tables, and every constraint has a name, `fk_<table>_<column>`, so that the error of the database names the column and a migration script can drop the constraint by name. A reference that something writes outside the prototype framework, such as a bulk load or a second front end, is then refused when it is written. No `UNIQUE` constraint is generated: a multiplicity stays a conjunct that the framework checks at the end of a transaction, because MariaDB checks a constraint at every statement and would refuse a transaction in which two atoms exchange their values of an `INJ` relation, although its end state satisfies every rule (test H8 of the experiment); claim PRF-20 of the proof track is set aside for that reason. The prototype framework accepts the foreign keys from the release that carries its design choice OK-31: an earlier framework deletes an atom before its links, so with this option it cannot delete an atom that has a link. That framework answers a refused reference with a message that tells the user the fault is in the application and that the supplier should hear of it. A bulk load that writes rows in its own order, such as a load from a SQL dump, must run with `SET FOREIGN_KEY_CHECKS=0` and switch the checks on again afterwards; `ampersand validate` does so while it fills its temporary database. The option is off by default.
- **The external schema gets a name in the database: `--schema-views`** ([issue #1744](https://github.com/AmpersandTarski/Ampersand/issues/1744)). The query of every interface field and the violation query of every conjunct existed only as text in `interfaces.json` and `conjuncts.json` (FC5: 495 field queries, 590 conjuncts). With the new option `database.sql` also creates a view per conjunct, named `conj_<id>` after the id in `conjuncts.json` and selecting its violations, and a view per interface field, named `ifc_<interface>_<field>` along the path of the field with the names escaped as the REST API escapes them (`Mijn naam` becomes `Mijn_32_naam`), selecting the pairs of the field's term; the Ampersand term stands in a comment above each view. A name longer than 64 characters is cut and gets a hash. The JSON files are unchanged, so a prototype framework needs nothing; the views make the same queries visible to `EXPLAIN`, to a reporting tool and to a second front end, and a generator for another database can translate them instead of reading JSON. An interface field query differs from its view only by the filter on the source atom that the prototype adds, so no query is left out. The option is off by default.
- **The runner versions of the CI are set in one place** (the repository variables `UBUNTU_RUNNER` and `WINDOWS_RUNNER`). The jobs that branch protection requires carry no version in their name any more: "Build and test on Linux" and "Build and test on Windows". An upgrade of a runner is now a change of a variable, and it no longer leaves branch protection waiting for a job that does not exist. A fork without these variables runs on `ubuntu-latest` and `windows-latest`. The build and code-quality workflows now also run when their own definition changes. No change to the compiler.
- **A candidate query grows with the size of its rule, no longer with the square of it** ([issue #1728](https://github.com/AmpersandTarski/Ampersand/issues/1728)). v5.12.0 left a candidate query out of `conjuncts.json` when it passed 1,000,000 characters; this release removes the cause. The compiler wrote the candidate set as a list with one term per occurrence of the relation, each holding the whole rule. It now writes one nested term and computes every repeated subterm once, as a view in a `WITH` clause. For the rule of issue #1728 the candidate query shrinks from 929,121 to 62,015 characters, against 35,936 for the query that checks the rule. On the Landeneisenregister every candidate query is written again, compiling takes 14.5 instead of 41.3 seconds of processor time, and `conjuncts.json` shrinks from 14.0 to 11.0 MB. The transformation is proved to preserve the candidate set and to keep it linear in the size of the rule (claims PRF-16 to PRF-18 of the proof track). Sharing guarantees the size of a query, not its running time: measurements on the Landeneisenregister ([issue #1739](https://github.com/AmpersandTarski/Ampersand/issues/1739)) showed that sharing does not make violation queries faster, so the compiler shares candidate queries only.
- **A demonstration of a migration without downtime, in `demos/migration`.** It migrates an information system to a release with a new invariant while its users keep working, after *Data Migration under a Changing Schema in Ampersand* (RAMiCS 2024), written as a system of contexts. Three examples (`kurk`, `garden`, `tuin`) relax the new invariant with steps 3 to 5 of the article in their migration script, so a repaired violation does not return. A director with three buttons starts the migration, switches the users over and cleans up, and `test.sh` walks through the whole demonstration. The guide on systems of contexts tells how to run it, and the proof track states the claim it rests on (PRF-14). Nothing changes in the compiler.
- **A specialisation of a `MULTITABLE` concept has a table of its own, also when no term names it** ([issue #1727](https://github.com/AmpersandTarski/Ampersand/issues/1727)). Since v5.9.4 the compiler leaves out a concept table that stores no relation and that no term reads. That rule was made when a hierarchy of concepts was one table, in which a specialisation is a column. With `REPRESENT ... TYPE MULTITABLE` (v5.11.0) a hierarchy is several tables, and the rule ran on each of them: the table of a specialisation that occurs only in a `CLASSIFY`, in a `POPULATION` or as the target of a relation was left out, and `concepts.json` named the table of its generalisation as its concept table. The prototype then counted every atom of the generalisation as an atom of the specialisation, and taking an atom out of the specialisation (`ClearConcept`) deleted its row from the table of the generalisation, with what that table stores about it. The compiler now decides for a hierarchy as a whole: it is stored when it stores a relation, when a term reads one of its concepts, or when it holds objects (type `OBJECT`, or a `MULTITABLE` mark), and then every concept of it has its column. A hierarchy of values that nothing reads still gets no table. `concepts.json` says `"conceptTable": null` for a concept without a table of its own, and no longer names the table of a generalisation. A model with a `MULTITABLE` mark and a specialisation that no term names gets one table more per such specialisation; other models keep their tables (FormalAmpersand: 31 before and after). The reference page on concept hierarchies describes the rule.
- **A concept of integers, numbers, dates or moments in time has no table, and a term cannot ask for all its atoms** ([issue #1727](https://github.com/AmpersandTarski/Ampersand/issues/1727)). Every integer exists, whether or not a model uses it. So a concept of type `INTEGER`, `FLOAT`, `DATE` or `DATETIME` no longer gets a concept table, also not with `--all-concept-tables`, and a relation that used to be a column of such a table is stored at its other side or in a table of its own. Until now such a concept got a table when a term read it, and that table listed the values in use. **This can refuse a script that compiled before.** The compiler reports an error for a term that needs all atoms of such a concept: `I[Age]`, `V` with `Age` as source or target, a complement over `Age`, or a comparison that stands alone. A comparison between two relations (`age;>;age~`) and an atom that the term names (`41[Age]`) are accepted; the atom is selected as a constant. `SRC I` and `TGT I` in a violation message are accepted as well: they name the violating atom, which the prototype puts in the message without a query, so the compiler generates none for them (`expSQL` is `null` for such a segment in `rules.json`). To repair a refused rule, bound the term by a relation: write `age;age~` where the rule said `age;V`, and `age~;age` where it said `I[Age]`. Three test models used such terms and were adapted (`ComparisonTest1.adl`, `Issue711.adl`, `Issue1293.adl`). The SQL generator stops with a fatal error if a query would still read the table of such a concept.
## v5.12.0
- **Contexts can share a database: `CONTEXT A NAMED Kaart INCLUDES B NAMED Kaart`.** Since v5.10.0 every context of a system lands on a database of its own. That suits a context that another organisation keeps, and it costs when two contexts belong together: every term that combines them reads two databases, and a relation from one context to a concept of the other gets a table of its own. The word `NAMED` in an inclusion statement now names the database of a context, on either side of `INCLUDES`, and contexts with the same database name land on one database. Without `NAMED` a context lands on a database with its own name, so `CONTEXT A INCLUDES B NAMED A` and `CONTEXT A NAMED B INCLUDES B` put the two contexts together as well. Within one database the tables are laid out as in a single context: a univalent relation to a concept on the same database is a column in the table of that concept, and a classification across the two contexts puts their concepts in one table. One database has one application, that of the context on it which includes the other contexts on it; the other contexts have no application of their own, and the compiler warns that their interfaces are not generated. The compiler refuses a context that is given two database names, two contexts on one database without a context that includes the others, and two databases that read each other, because it has to name every table in the right database. Two unnamed contexts with the same name, as in a migration, get numbered databases (`Kurk_1`, `Kurk_2`) in the order of the inclusion statement. Three things change for a system without `NAMED`: the default name of a database is the name of the context (`Registry` instead of `registry_1`), the placeholder in the generated SQL names the database instead of the alias (`{{db:Registry}}` instead of `{{db:Reg}}`), and `ampersand deploy` writes one service per database. The prototype framework fills in the placeholder as before, so v2.16.0 or later suffices. See [Databases](docs/reference-material/syntax-of-ampersand.md#databases) in the reference and [Two contexts on one database](docs/guides/systems-of-contexts.md#two-contexts-on-one-database) in the guide.
- **A term with many occurrences of one relation compiles again** ([issue #1728](https://github.com/AmpersandTarski/Ampersand/issues/1728)). Since v5.9.8 the compiler writes, for every conjunct, one candidate query per relation into `conjuncts.json`, for a runtime that maintains violations incrementally ([issue #1684](https://github.com/AmpersandTarski/Ampersand/issues/1684)). Such a query holds the whole violation term once for every occurrence of the relation, so it grows with the square of the number of occurrences. A chain of five subtractions in which one relation occurs eleven times gave a candidate query of more than 1,000,000 characters, and the compiler stopped with the fatal "The SQL that is being generated by your script, is probably way too complex", although the violation query itself is about 35,000 characters long. The compiler now leaves a candidate query of that length out of `conjuncts.json`. The runtime evaluates such a conjunct in full when a transaction touches that relation, as it does for every conjunct while `transactions.deltaConjunctMaintenance` is `off`, which is the default.
## v5.11.0
- **A concept hierarchy can be stored in several tables: `REPRESENT Artefact TYPE MULTITABLE`** ([issue #1716](https://github.com/AmpersandTarski/Ampersand/issues/1716)). Until now the compiler stored a whole hierarchy in one wide table, one column per concept and one per univalent relation declared on any of them. A hierarchy with many disjoint specialisations fills that table with columns that are empty for most rows, and MySQL and MariaDB refuse the table once its row definition passes 65535 bytes ([issue #838](https://github.com/AmpersandTarski/Ampersand/issues/838), [issue #1694](https://github.com/AmpersandTarski/Ampersand/issues/1694)). With the mark, each direct specialisation of the marked concept gets a table of its own; the marked concept keeps a narrow table for its own atoms and for the relations declared on it, and an atom has a row in each table of the concepts it belongs to. `MULTITABLE` is `OBJECT` for the value of an atom. The mark also says that the siblings are disjoint: a term that needs an atom to be in two of them, such as `I[Document] /\ I[Claim]`, is a type error. The runtime reads the layout from the new fields `conceptTables` in `concepts.json` and `mysqlTables` in `relations.json`, so this release needs prototype framework v2.18.0 or later.
- **Two concepts with a shared table have a meet, without declaring one.** Since 2015 the type checker rejected `I[Document] /\ I[Claim]` and `r;s` through two siblings unless the script declared their common specialisation with `CLASSIFY DocClaim IS Document /\ Claim`. An atom that is both fits in one record of the shared table, so the checker now accepts these terms for any two concepts whose join is not marked `MULTITABLE`; the implicit meet is read from the shared table where both columns are filled. The test `CompositionISASiblings.adl` moved from `shouldFail` to `shouldPass` for this reason.
- **A concept can be declared as the union of others: `CLASSIFY LegalActor IS Individual \/ Business`.** It means that every `Individual` and every `Business` is a `LegalActor`, and that every `LegalActor` is one of the two; the compiler generates the rule `I[LegalActor] |- I[Individual] \/ I[Business]`. Combined with `REPRESENT LegalActor TYPE MULTITABLE` such a concept gets no table of its own: its atoms live in the tables of its members, a relation declared on it gets a column in each of those tables, and no interface can create an atom in it. The univalence of such a relation is then not enforced by a key column, so the cost profile of its conjunct is no longer `structural` and the runtime evaluates it as a query.
- **The compiler reports a table that the database would refuse.** Every generated table gets its row size estimated the way MySQL and MariaDB count it; a table past 65535 bytes is an error at compile time, naming the table and the remedy, where until now the failure surfaced as a 500 from the installer of the prototype ([issue #1694](https://github.com/AmpersandTarski/Ampersand/issues/1694), direction 4).
## v5.10.0
- **One script can describe a system of several information systems: `CONTEXT A INCLUDES B`** ([issue #1509](https://github.com/AmpersandTarski/Ampersand/issues/1509), phase 2 of [issue #1307](https://github.com/AmpersandTarski/Ampersand/issues/1307)). A context can include another context with the new statement `CONTEXT A, B INCLUDES C FROM "file" AS alias, D`, which stands outside every `CONTEXT` block. Everything that the included context declares is available in the including one under the name of the included context, or its alias, as a prefix, and so is its population. Every context has a database of its own and an application of its own, and each fact is stored once, in the database of the context that declares it; a context that is reached along two paths remains one context with one database. The compiled context creates the tables of its own things, and a view for every table of another context. The new command `ampersand deploy` generates a compose file and a Dockerfile per context; the names of the databases are set at deployment. `INCLUDE "file"` keeps its meaning and existing scripts compile to the same output. This needs a prototype framework that can fill in the databases of other contexts (`AMPERSAND_CONTEXT_DBNAMES`). A context relaxes an invariant of a context it includes by assigning the rule to a role (`ROLE User MAINTAINS new.totalR`); the compiler then adds a relation that registers what satisfies the rule and a blocking invariant that keeps a repaired violation from returning, which is the migration method of the RAMiCS 2024 paper. See [Systems of contexts](docs/reference-material/syntax-of-ampersand.md#systems-of-contexts).
- **`ampersand export` prints the name space of a relation and of a view.** The exported script used to drop the name space of a relation (`Reg.address` was printed as `address`) and of a view in an interface (`<Lib.memberView>` as `<memberView>`), so that a script with such names could not be parsed back to the same model. Names without a name space are printed as before, and so are the names in the name spaces of Ampersand itself (`PrototypeContext`, `FormalAmpersand`), so that the terms the compiler prints into generated files stay the same for existing scripts.
- **What a system of contexts needs, and what it does not do yet.** A prototype of a context that includes another context needs prototype framework v2.16.0 or later, which fills in the names of the databases of the other contexts; the Dockerfiles that `ampersand deploy` generates build on the latest framework image. A script with one context needs nothing new. Five things are still to come. All applications of a system use one database user with all rights; rights per context are to be added. An application refreshes the signals of a rule over the data of another context when it next evaluates that rule, so a change that another application makes shows up at that moment. A context can relax an invariant that has a name (`ROLE User MAINTAINS new.totalR`); an invariant that is stated as a property of a relation, such as `[TOT]`, has no name and stays an invariant. An error message about a prefix points at the first line of the context. The specification of the mechanism, `AmpersandData/FormalAmpersand/MultiContext.adl`, is to be included in `FormalAmpersand.adl`.
## v5.9.9
- **The compiler can run as an HTTP/JSON service: `ampersand serve`.** A caller that holds a script in memory, such as an editor in a browser or RAP, had to write the script to a file and start the compiler as a command, so it needed the compiler in its own image. The new command keeps the compiler running and answers six questions over HTTP: `GET /health`, `POST /check` (does this script type-check), `POST /translate` (does this term type-check in the context of this script), `POST /fspec` (is this Atlas dump a valid population), `POST /import` (the script that an Atlas dump describes) and `POST /population` (the population of a script in terms of FormalAmpersand, as `ampersand population --build-recipe Grind --output-format json` yields it). The service reuses the parse and type-check pipeline of `ampersand daemon`, so both give the same diagnostics. It listens on port 8080, or on the port in `AMPERSAND_SERVE_PORT`. A script that arrives through the service can only `INCLUDE` files from the directory of its own request, so it cannot make the compiler read files of the machine the service runs on; the command line follows an `INCLUDE` to any file, as before. The service has no authentication, so run it on a network that only its callers can reach. See [Running the compiler as a service](https://ampersandtarski.github.io/docs/ampersand/the-tools-we-use/ampersand-as-a-service).
- **A difference whose right-hand side contains a closure or a union compiles to `EXCEPT`** ([issue #1708](https://github.com/AmpersandTarski/Ampersand/issues/1708)). The compiler used to translate every difference `l - r` to a left join that keeps the rows of `l` without a partner in `r`. That is fast as long as the database can merge the query of `r` into the join, because it then finds the partner through the indexes of the tables underneath. When `r` contains a closure or a union, such as the closure in `ENFORCE bereikt := hangtAf+`, the database materialises its query without an index and compares every row of `l` with every row of that result. For such a right-hand side the compiler now generates `select src, tgt from (l) except select src, tgt from (r)`; every other difference keeps the left join. A modeller writes the same rules and gets the same violations. On the model the issue was measured on (297 conjuncts, MariaDB 10.6, 15 472 pairs in the stored closure) 14 violation queries change. Together they took 14.6 s and now take 2.6 s; each returns the same rows as before, and none became slower. Generating `EXCEPT` for every computed right-hand side was measured too and set aside: it changed 99 queries and made 8 of them slower, one from 17 ms to 1.05 s, because `EXCEPT` computes its whole right-hand side even when the left-hand side is nearly empty. `EXCEPT` requires MariaDB 10.3 or MySQL 8.0.31, or later. The equivalence of the two translations is proof-track claim PRF-12, with status `stated`.
- **The generated OpenAPI description now lists every status code the prototype framework really returns** ([issue #1693](https://github.com/AmpersandTarski/Ampersand/issues/1693)). Each operation used to document `200`, `400`, `403` and `404`, while the framework also answers `401` when the session has expired or no user is logged in, `405` when the interface withholds the CRUD right the operation needs, `423` while the application is locked in import mode, and `500` for the remaining exceptions — among them a request that names a subinterface the interface does not have. A client generated from the description could therefore meet four responses it had never been told about. The eight codes now come with a description of the situation that produces them, the `Error` schema gained the `loginPage` field that a `401` carries, and every `PATCH` operation points at the read schema of its own interface, where each field carries its `x-ampersand-relation` — the place to look a field name up rather than guess it from the model.
- **Violation queries no longer compute avoidable Cartesian products** ([issue #562](https://github.com/AmpersandTarski/Ampersand/issues/562)). A complement (`-`) that shares an intersection with a complement-free term ("anchor") is now rewritten to an anchored difference before SQL generation (`g /\ -e = g - e`, distributed through unions and differences), so it compiles to an anti-join that starts from the anchor's population instead of enumerating all source×target pairs. On the issue's reproducer (|S|=16, |E|=4790, MariaDB 10.6) the violation query drops from 1.9 s to 0.06 s with row-identical results; the gain multiplies over the ~130 conjunct evaluations of a transactional save. The rewrite rules are machine-checked in `proofs/anchoredComplements/AnchoredRewrite.thy`. Where no anchor exists the product is semantically necessary: the compiler now warns that such a rule costs |source|·|target| per evaluation, and `--fail-on-cartesian-product` (exit 46) lets a test suite assert that all complements are anchored (regression tests in `testing/cartesian/`).
## v5.9.8
- **The Docker image builds on Debian 12 instead of Debian 11.** The stage that compiles Ampersand ran on `haskell:9.6.6`, which is based on Debian 11. Since Debian 11's security support ended on 31 August 2026, its security source lists packages whose files are gone, so `apt-get` failed with 404 errors and no image could be built. The build stage now runs on `debian:bookworm-slim` (security updates until June 2028), with Stack at a pinned version installing GHC 9.6.6 itself, because no official Haskell image offers GHC 9.6 on a newer Debian. Debian 12 was chosen over Debian 13 for its glibc: the binary built against glibc 2.36 runs in the Ampersand image (Ubuntu 24.04) and in the prototype framework image (`php:8.3-apache-bookworm`), whereas a Debian 13 build (glibc 2.41) would run in neither. Packages that the build did not use were dropped from the build stage.
- **A `PURPOSE` can document a role.** Write `PURPOSE ROLE Contentmanager {+ ... +}` to explain why a role exists. A role exists when it maintains a rule or when an interface is meant for it; a `PURPOSE ROLE` that refers to no such role is reported as an error.
- **An `ENFORCE` statement can have a name, so it can have a `PURPOSE`.** Every thing in a model deserves a purpose, but an `ENFORCE` statement had no name for a `PURPOSE` to refer to. You can now write `ENFORCE mayDrive LABEL "Who may drive" : canDrive :< hasDriverLicence` and document it with `PURPOSE ENFORCE mayDrive {+ ... +}`. The name and the label are optional, so existing scripts keep compiling unchanged. A `PURPOSE ENFORCE` that refers to no named `ENFORCE` statement is reported as an error, and so are two `ENFORCE` statements with the same name. The [syntax reference](https://ampersandtarski.github.io/docs/ampersand/reference-material/syntax-of-ampersand#the-purpose-statement) now explains which things can have a purpose and why the parts of a thing, such as the `MEANING` of a rule or the population of a relation, need none of their own.
- **Every conjunct in `conjuncts.json` now carries a compile-time cost profile** ([issue #1692](https://github.com/AmpersandTarski/Ampersand/issues/1692)). The new field `costProfile` names the shape class of the conjunct's violation query — `structural` (the storage layout already enforces the checked property, so no query needs to run; proof-track claim PRF-8, stated), `recursive` (Kleene closure), `anchored` (pinned to a named atom), or `scan` — plus the tables a `scan` or `recursive` query reads in full. A runtime can turn this into a route per conjunct with one comparison against its live table sizes: cheap queries keep their integral evaluation, and only the measured expensive class goes incremental, as the corpus study of [issue #1690](https://github.com/AmpersandTarski/Ampersand/issues/1690) prescribes. Runtimes that do not know the field keep today's behaviour; the classification is reproducible from the model alone and covered by unit tests in `stack test`.
- **The compiler generates delta SQL for incremental violation maintenance** ([issue #1684](https://github.com/AmpersandTarski/Ampersand/issues/1684)). Next to each conjunct's full violation query, `conjuncts.json` now carries per-relation *candidate queries* (optional field `deltaQueries`), `relations.json` names each relation's *delta table*, and `database.sql` creates those tables — two columns per relation, holding a transaction's touched pairs. A runtime can then maintain its violation cache by re-running the existing violation predicate on the candidate set only, instead of over the whole population; conjuncts whose terms fall outside the supported class keep full re-evaluation, as do concept-population triggers. Existing frameworks ignore the new fields, so nothing changes until a runtime opts in. The new mode `ampersand incremental-bench --sql` is the referee: against a real MariaDB it maintains a cache by this protocol and compares it with full-query evaluation after every transaction. The calculus behind the candidate queries is machine-checked (proof-track claim PRF-7), and a QuickCheck bridge in `stack test` re-checks the generating code against those lemmas on every build.
- **The candidate calculus of the delta-SQL route is machine-checked** (proof-track claim PRF-7). The theory `proofs/incremental/Candidates.thy` proves that the candidate queries of delta-scoped re-evaluation are complete: no pair can change its violation status without being named for recheck, per operator (obligations K1-K6), for whole rule terms, and in the per-relation shape the compiler generates. This closes the mathematical half of claim PRF-6; the runtime-protocol half remains stated on the register. The obligation series was renamed from C to K, because C1-C5 already name the whole-circuit obligations of `Circuit.thy`.
- **The documentation now discloses the machine-checked proofs in a proof track** (`docs/proofs/`): a register of claims (`PRF-n`) and narrative trails (`TRAIL-n`) with permanent identifiers, written out today for incremental evaluation and the Kleene operators. A CI check (`scripts/check-proof-track.js`, workflow "Documentation hygiene") keeps the register in step with the proof sessions under `proofs/`.
- **A missing database now fails the test suite with one clear message instead of hundreds of cryptic errors.** The regression suite contains `ampersand validate` tests that need a reachable MariaDB. Without one, every such test used to fail separately with exit code 60 and the misleading text "PHP execution failed" (observed: 167 failures for one missing database). The suite now probes the database once, before any test runs, and stops immediately with a message that names the cause and the way out. The same holds for a direct `ampersand validate` run: a connection failure now shows the database error itself (e.g. "Access denied") plus the environment variables to set, instead of the generic PHP message. A new wrapper `scripts/test-local.sh` makes the right setup the easy one: it starts a dedicated MariaDB container, waits for it, serializes concurrent suite runs with a lock, and runs `stack test` with `MYSQL_HOST` set.
- **Release builds now keep the Docker dependency cache warm.** The dependency layer copied `package.yaml` including its `version:` line, so the version bump that every release makes invalidated exactly the layer the cache of [issue #1664](https://github.com/AmpersandTarski/Ampersand/issues/1664) was meant to protect (observed at v5.9.3: 231 packages recompiled, ~26 min). The Dockerfile now normalizes the version line in a separate manifest stage before the dependency layer, so the cache keys on the dependency set alone; a change to the dependency list, resolver, or `stack.yaml.lock` still invalidates it.
## v5.9.7
- **The incremental evaluator is machine-checked end-to-end** ([issue #1683](https://github.com/AmpersandTarski/Ampersand/issues/1683)). The Isabelle session `Incremental_Delta` now proves the whole-circuit induction (every transaction sequence, backfill included, keeps every circuit equal to the set semantics of its term) and the concept-population mirror; `stack test` re-checks the correspondence between these proofs and the Haskell code with a QuickCheck property per lemma plus an engine-versus-oracle property on random transaction streams. Working out the base case fixed two engine defects that the benchmark could not reach: ONE's population now travels through the backfill transaction (so `I[ONE]`/`V[..*ONE]` circuits carry their content), and the engine now accepts transactions on relations and concepts that start without population.
- **A new command `ampersand incremental-bench` measures incremental evaluation of rule violations** ([issue #1682](https://github.com/AmpersandTarski/Ampersand/issues/1682)). The compiler now carries an incremental evaluator (DBSP-style, arXiv 2203.16684): every conjunct's violation term compiles into a circuit that processes a transaction's changes in time proportional to the change instead of re-evaluating the whole population. The command populates a model synthetically at growing scales, streams single-pair transactions through both the circuits and today's full re-evaluation, and reports the timings side by side (`--csv` for the raw measurements). With `--verify`, every transaction is checked against the in-memory oracle (`fullContents`): the maintained violation sets must be identical, for every conjunct. Constructs without a proven delta rule yet (residuals, diamond, relative addition, complements over a wider signature, `EBin`, closures) run as recompute nodes — correct by construction, so `--verify` holds on any model. This is groundwork for incremental evaluation in generated prototypes; the generated SQL is unchanged.
## v5.9.6
- **The object model shows only the concepts that are the root of their taxonomy.** A specialisation is no longer drawn as a box of its own, so the picture keeps to the top-level entity types. A relation whose source or target is a specialisation is left out, because the box it would attach to is no longer there. As a consequence a `CLASSIFY` statement has nothing left to link in this picture, so the red generalisation arrows are gone from it. The logical data model still draws every concept, generalisations included, so nothing is lost: the two pictures now answer two different questions.
- **The title inside a picture follows the language of the document around it.** Every picture already carried a caption that honours `--language` (or the `IN DUTCH`/`IN ENGLISH` of the context), but the title drawn inside the picture itself was fixed English text, so a Dutch document showed "object model of BIM" under a caption reading "Objectmodel van BIM". Caption and title are now one and the same text, decided in one place.
- **Fix: a picture no longer fails to render because of an association's tail port.** Every association pointed its tail at an attribute row named after its relation, but a relation that the picture draws as an association has no attribute row of its own. Graphviz warned about each unknown port, and on models past a certain size it rejected the whole picture, leaving an empty file (seen on a production model, where the pattern-grouped logical data model came out zero bytes). An edge now attaches to an attribute row only when the source class really shows one.
- **A `LABEL` now shows up in the data-model pictures and in the whole functional design document, where the name used to show.** A `LABEL` is meant to replace a name wherever a reader sees it. The conceptual diagrams already did so, but the class-diagram family (object model, logical data model, classification diagram) drew names only, so a model with English names and Dutch labels came out entirely in English. Class boxes, attribute names, attribute types, association names, the pattern frames that group the boxes and the picture title now show the label whenever the script defines one. The same holds for the entity headings, attribute tables and relation tables of the generated document. Names keep their role wherever identity matters: node ids, ports and edge endpoints still refer to names, so the graph structure of every picture is unchanged. The technical data model deliberately keeps showing names, because it depicts the tables and columns as they exist in the database. The `LABEL` annotation now has its own section in the [syntax reference](https://ampersandtarski.github.io/docs/ampersand/reference-material/syntax-of-ampersand).
## v5.9.5
- **A new "object model" picture is generated alongside the other data-model diagrams.** It shows the same concepts as boxes as the logical data model, but leaves out all attributes and instead draws every relation between two concepts — including the univalent ones the logical data model folds into attribute rows — as an association. Value types (a concept that appears only as an attribute's type) are omitted, so the picture shows the entity concepts and the relations between them and nothing else. It is produced in the same two variants as the logical data model: `ObjectModel` and `ObjectModel_Grouped_By_Pattern` (grouped by pattern). The picture is generated with every documentation run even though no chapter embeds it yet, so it is available as a standalone image.
## v5.9.4
- **A concept table is generated only when a query reads it, so scalar concepts no longer carry a table nobody queries** ([issue #1672](https://github.com/AmpersandTarski/Ampersand/issues/1672)). The compiler used to emit one concept table per typology unconditionally, then keep it filled at runtime (an `INSERT` on every atom creation) even when no generated query ever selected from it — e.g. `DateTime`, whose atoms flood the table on every exec-engine tick. A concept now gets its own table only when it stores relations, or when some generated query enumerates it (an `I`, `V` or atom literal survives normalization into a term). For concepts without a table, `generics/concepts.json` emits `conceptTable: null`, matching what the framework already expected for `ONE`. On the bundled `FormalAmpersand` this drops 22 of 106 tables; on a large production model (`FC5`) 19 of 90. All generated queries are byte-for-byte unchanged, no initial-population atom is lost, and the full regression suite (including `ampersand validate` against MariaDB) passes unchanged. Requires no framework change.
## v5.9.3
- **The regression suite now fails when it executes zero tests.** The suite discovers its test cases at runtime by walking `testing/`; a wrong or empty test root used to come out green (0 successes, 0 failures). It now exits with an error, so a misplaced test tree cannot pass unnoticed. How to modify the regression test set (edit files under `testing/` only, no build-file changes) is documented in `testing/README.md`.
- **Docker builds reuse a cached dependency layer instead of recompiling all 231 packages every time** ([issue #1664](https://github.com/AmpersandTarski/Ampersand/issues/1664)). The three Docker image builds per release (PR, main, release) each recompiled the full imported dependency chain from scratch (~24 min), because the ephemeral CI runners start with an empty Docker layer cache. The Docker builds now run through Buildx with a shared GitHub Actions cache (`type=gha`), so only Ampersand's own code recompiles on an unchanged dependency set. `stack.yaml.lock` is added to the Docker build context (and the dependency layer's inputs) so that a dependency bump still invalidates the cache. No change to the compiler or to local `docker build .`.
- **Build hygiene: `ampersand.cabal` no longer drifts on every build** ([issue #1665](https://github.com/AmpersandTarski/Ampersand/issues/1665)). The `extra-source-files` glob `testing/**/*` in `package.yaml` made hpack enumerate every non-dot file under `testing/` into the cabal, including gitignored scratch and test-generated files (e.g. `*_generated_pop.json`). Each `stack build`/`stack test` regenerated the list from local disk, leaving the working tree perpetually dirty. The glob is removed (nothing consumed it: the test suite reads `testing/` by relative path at runtime, and the binary embeds only the `AmpersandData`/`outputTemplates` sets), so the generated cabal is now stable.
## v5.9.2
- **Fix: a session no longer gets *every* role when it should get one.** The normalizer wrongly treated a singleton relation (e.g. `"Anonymous"`) as surjective, so `V[SESSION*Role];"Anonymous"` collapsed to the full `V[SESSION*Role]`. As a result the v5.9.1 rule that grants each session the `Anonymous` role compiled to the whole SESSION×Role cartesian — every session was allowed *every* role, an access-control break for login-enabled prototypes. Singletons are no longer assumed total/surjective (machine-checked in `proofs/kleene/SingletonSurjective.thy`), so the restriction is preserved and `sessionAllowedRoles` is no longer flooded. The valid law `V;r = V` for genuinely surjective `r` is kept.
- **Role-less interfaces now appear in the navigation menu for authenticated sessions.** Since v5.9.1 an interface without a `FOR`-clause carries the wildcard role `Any`, but the menu query matched only concrete active roles, so such an interface stayed invisible even though it was reachable. The menu now grants the wildcard role `Any` to any session that has a non-`Anonymous` active role, so role-less interfaces show for authenticated users (and still not for the `Anonymous`/no-user session).
## v5.9.1
- **Every interface now has at least one role; a role-less interface gets the role `Any`.** An interface without a `FOR`-clause is delivered to the prototype framework (in the `PrototypeContext.ifcRoles` population) with the single role `Any` instead of being expanded to every role. `Any` is meant to be satisfied by every *authenticated* role; the `Anonymous` (no-user) role is deliberately **not** among them, so a role-less interface is no longer reachable by anonymous users. The `PrototypeContext.isPublic` equivalence rules now expand a public interface to exactly `Any` rather than to all roles.
- **Every session is allowed the `Anonymous` role by default.** A new `ENFORCE PrototypeContext.sessionAllowedRoles >: V[SESSION*Role];"Anonymous"` gives each session the `Anonymous` role, so a session without a logged-in user is Anonymous and reaches only interfaces that are explicitly `FOR Anonymous` (e.g. the login/landing page). IAM adds the user's granted roles on top after login; the rule only inserts, never removes.
- **Requires a matching prototype-framework version.** The framework must treat `Any` as a wildcard that matches any authenticated active role. Until it does, interfaces without a `FOR`-clause (whose roles are now `{Any}`) match no concrete session role and are unreachable. Deploy this compiler together with the corresponding framework release.
## v5.9.0
- **New keyword `TRANSACTIONAL INTERFACE`**: a modeller can now declare an interface as one optimistic transaction by writing `TRANSACTIONAL` in front of `INTERFACE` (or `API`). The compiler parses the keyword and records the flag as `isTransactional` in `generics/interfaces.json`, from which the prototype framework drives its buffered save/cancel edit mode (Save enabled only when all invariants hold, Cancel rolls back). Because the choice lives in the model, a transactional interface stays transactional wherever it is reused, including as a `LINKTO` sub-interface. See [issue #1658](https://github.com/AmpersandTarski/Ampersand/issues/1658) and the reference material on interfaces.
## v5.8.1
- **Docker image and CI move to Ubuntu 24.04 LTS**: the `ampersandtarski/ampersand` image is now built `FROM ubuntu:24.04` (was 22.04) and every GitHub Actions workflow runs on `ubuntu-24.04`, so the released binaries and the container run on the current LTS. No functional change to the compiler.
## v5.8.0
- **New operator: transitive reduction `%`**: the Kleene family gains a third postfix operator. For an endorelation `r`, the term `r%` denotes the transitive reduction — it drops every pair that a longer path already provides, leaving the Hasse diagram of `r`. It is syntactic sugar for `r - (r;r+)`; the type checker desugars it, so it works wherever a term works (rules, interfaces, views). For a finite acyclic `r` this is *the* transitive reduction (closure-preserving and minimum, machine-checked: `red_trancl_eq`, `red_minimal`). Every pair on a cycle has a longer alternative path and disappears from `r%`, so the reference manual scopes `%` to acyclic relations and documents the guarding idiom `RULE acyclicR : r+ /\ I |- -V`. Design and further plans (maintained closures, compile-time Warshall): [issue #1651](https://github.com/AmpersandTarski/Ampersand/issues/1651).
- **Four unsound Kleene laws replaced by proven ones** ([issue #1635](https://github.com/AmpersandTarski/Ampersand/issues/1635)): the normalizer's derivation rules contained `r* = r;r*`, `r* = r*;r`, `r+ = r;r+`, `r+ = r+;r`, which drop the base term and are false (at `r = {}` the first gives `{} = I`). They are replaced by the sound unfoldings `r* = I \/ r;r*`, `r* = I \/ r*;r`, `r+ = r \/ r;r+`, `r+ = r \/ r+;r`, each a machine-checked lemma.
- **Fix: the SQL for `r*` missed the identity**: `EKl0` was translated as `r UNION r+`, which equals `r+` — the zero-step (diagonal) pairs were absent from every SQL evaluation of `r*`. It now translates as `I UNION r+`, per the proven law `r* = I \/ r+`. Found by `ampersand validate` on the new Kleene test set.
- **Fix: `*/` inside generated SQL comments**: the SQL generator writes term texts into `/* ... */` comments; a term like `r*` directly followed by `/\` produced the sequence `*/`, terminating the comment early and corrupting the query — any rule containing `r*` next to an intersection generated invalid SQL. All comment text is now escaped.
- **Machine-checked semantics contributed** (`proofs/kleene/`): two Isabelle/HOL theories (Isabelle2025-2, no `sorry`) back the Kleene work: the defining laws of `+`/`*`/`%`, minimality and closure-preservation of `%`, convergence of the `ENFORCE`-fixpoint maintenance (Knaster–Tarski), insertion absorption, unsoundness of naive deletion, and an incremental-deletion theorem that handles cycles.
- **Kleene regression test set** (`testing/Travis/testcases/Kleene/`), delivering the runtime regression tests asked for in [issue #1642](https://github.com/AmpersandTarski/Ampersand/issues/1642): `semantics/` runs `ampersand validate`, comparing the Haskell evaluator against the generated SQL for every term, with the exact extensions of `r+`/`r%` pinned by expected populations — covering chains, diamonds (multiple witnessing paths), cyclic graphs (where `r%` collapses to empty), the empty relation (`r* = I`), a 25-node chain (deep recursion), and compound/nested closures with the converse laws. `typecheck/` gathers the endorelation type-rule tests for all three operators (moved from `TypeChecker/`). This set caught both SQL bugs above on its first run.
- **Reworked documentation**: the reference material on interfaces and on the syntax of Ampersand has been revised, the tutorial page on interfaces corrected, and the HTML templates guide largely rewritten for clarity and accuracy.
## v5.7.0
- **OpenAPI description of the generated prototype API**: `ampersand proto` now writes `generics/openapi.json`, an OpenAPI 3.0 description of the REST API of the generated prototype (new generator `Ampersand.Output.ToJSON.OpenAPI`). Only interfaces from the script are included (`PrototypeContext.*` is excluded); CRUD annotations drive which operations appear (`R` → read schema, `U`/`C` → PATCH/POST create, `D` → DELETE) and are echoed per field as `x-crud`; interface roles are annotated per operation as informative `x-ampersand-roles`. The prototype framework (≥ v2.1.1) serves the file at `GET /api/v1/openapi.json` with a Swagger UI at `GET /api/v1/docs`. See `docs/the-tools-we-use/openapi-generation.md`.
- **New flag `--[no-]production`**: a development build (the default) generates `openapi.json`, a production build does not. The build target is passed on to the prototype framework as `global.productionEnv` in `settings.json`, so compiler and framework behave consistently (hide developer interfaces / do not publish API docs in production). `--[no-]openapi` overrides whether the spec is generated.
## v5.6.3
- **IFC end-to-end regression test for the 45 examples (WP5)**: a committed regression (`Ampersand.Test.IFC.IFCRegressionTest`, wired into `ampersand test`) runs every one of the 45 buildingSMART example `.ifc` files through the exact `ampersand check` path — the real file dispatch (`parseFilesTransitive`, with `FILE_SCHEMA`-based selection of the bundled schema) followed by the type-checker (`pCtx2aCtx`) — and reports a per-example pass/fail with the genuine `CtxError` message on any failure (never an empty message). Result: **45/45** pass. The handoff predicted 44/45 with `tessellation-with-pixel-texture` failing (and an empty message in the Python prototype); that failure does not occur here, because the SELECT-as-relation design avoids the prototype's `selects='isa'` typology blow-up. `IfcPixelTexture`'s `Pixel : LIST OF IfcBinary` becomes an ordinary `pixel[…*IfcRawBinary]` relation whose identical binaries collapse to one pair, and the context type-checks cleanly.
- **`.ifc` end-to-end in the compiler — dispatch + bundled schemas (WP4)**: `ampersand check foo.ifc` now reads IFC (STEP/Part-21) files directly, with no external `.exp` needed. `Input/Parsing.hs` gained an `.ifc` branch that discriminates on the Part-21 magic header (`ISO-10303-21`): such files go to the IFC binder, while ordinary Ampersand interface scripts (which also use `.ifc`) still parse as ADL, so existing `INCLUDE "…​.ifc"` keeps working. The three EXPRESS schemas (IFC2x3, IFC4, IFC4.3) are bundled as a static resource via a new `IFCSchemas` `FileKind` (`Setup.hs` generator + `AmpersandData/IFCSchemas/*.exp` + `getStaticFileContent`), and the schema is chosen from the file's `FILE_SCHEMA(('…'))` header, defaulting to `IFC4X3_ADD2`. Acceptance: from a clean build, `ampersand check testing/STEP/examples/wall-extrusion.ifc` runs the whole chain and reports no type/population errors. A test (`Ampersand.Test.IFC.IFCWiringTest`, wired into `ampersand test`) type-checks all 45 examples using only the bundled schema (45/45), so it runs on CI without the schema files on disk.
- **IFC binder — STEP instances + EXPRESS schema → sliced P_Context (WP3)**: a new (schema-aware) binder (`Ampersand.Input.IFC.IFCAnalyze`, `ifc2PContext :: FilePath -> RIO env (Guarded P_Context)`, analogous to `archi2PContext`) combines the STEP reader (WP2) and the EXPRESS reader (WP1) into an Ampersand `P_Context`. It names the positional STEP arguments via the schema's inherited attribute list (arity mismatch → warning, not fatal), then emits **only the slice** of the schema the file actually uses: the used entity types closed upward over supertype chains plus occurring attribute targets and SELECTs (mirroring `gen_subset.py::build_subset`). Design choices (documented in code): **SELECT becomes a relation, not ISA** — single inheritance, small clean typologies, no universal synthetic root, which is what avoids the Python prototype's typology blow-up; **everything is OBJECT** for now (value representations deferred to `ctx_reprs` later); **LIST/ARRAY order is lost** (relations are sets) — flagged as future work. A test (`Ampersand.Test.IFC.IFCBinderTest`, wired into `ampersand test`) type-checks all 45 example files through `pCtx2aCtx`: **all 45 type-check** (including `tessellation-with-pixel-texture`, which the handoff predicted would fail — the SELECT-as-relation choice removes that failure at the root). The schema is read from a fixed path for now; static bundling and `FILE_SCHEMA`-header selection follow in WP4.
- **EXPRESS (ISO 10303-11) schema reader (WP1)**: a new, schema-agnostic parser-combinator reader (`Ampersand.Input.Express.Parser`, `Ampersand.Input.Express.Schema`) parses any EXPRESS `.exp` schema into an `ExpressSchema` AST (entities with single supertype and ordered explicit attributes, plus `SELECT`/`ENUMERATION`/alias TYPEs; `WHERE`/`INVERSE` captured raw). Verified against the IFC2x3, IFC4 and IFC4.3 schemas (e.g. IFC4.3: 876 entities, 436 types; golden `IfcWall` attribute test). This is the EXPRESS layer of the upcoming IFC reader.
- **STEP / Part-21 (ISO 10303-21) data reader (WP2)**: a new, schema-agnostic reader (`Ampersand.Input.Step.Parser`, `Ampersand.Input.Step.Types`) turns the `DATA; … ENDSEC;` section of a STEP/SPF file into a list of `StepInstance` values (`siId`, `siType`, `siArgs :: [StepValue]`). The hand-written tokenizer handles single-quoted strings with `''`-escapes, nested parenthesised lists, typed values (`IFCBOOLEAN(.T.)`), enumerations (`.T.` → `T`), STEP binary literals (`"0FF…"`), `$`/`*` → null, and `/* … */` comments. It depends on neither EXPRESS nor `P_Context`. A test (`Ampersand.Test.Step.StepParserTest`, wired into `ampersand test`) parses all 45 buildingSMART example files and pins the `wall-extrusion.ifc` instance count and known values.
- **Fewer false "unused concept" warnings around `CLASSIFY`**: a concept used only in a `CLASSIFY` statement (including a pattern-level `CLASSIFY`) now counts as a use, so the compiler no longer warns that such a concept is unused.
## v5.6.2
- Added a regression test for [issue #1533](https://github.com/AmpersandTarski/Ampersand/issues/1533) (empty-`BOX` interface): `testing/Travis/testcases/Misc/Issue1533.adl` checks that a script with an empty `BOX []` interface compiles without type or population errors.
- **PrototypeContext: a session has at most one active role**: `PrototypeContext.sessionActiveRoles` is now univalent (`[UNI]`), so a session activates at most one role at a time. This tightens the access-control model in the generated prototype framework.
- **Oscillation risk — fewer false alarms (Stage 2a)**: the oscillation-risk analysis now certifies provably-convergent ExecEngine cycles instead of flagging them. Two sound refinements run before the risk report: a delete-only cycle terminates by well-founded descent (the dual of the insert-only Knaster–Tarski argument), and a relation maintained as `R := D` for a cycle-invariant `D` (every `ENFORCE :=`, the `Determine`/`Remove` idiom, and complementary-guard toggles) converges by a per-pair argument. The invariance condition keeps genuine mutual recursion flagged, so this is a precision gain with no loss of soundness for the delete-driven class. On a representative model the warnings dropped from nine to three (the three being two genuine recursive risks and one residual). See `docs/ongoing-research/making-oscillation-risk-visible.md` §6.5.
- **`--fail-on-oscillation` flag**: off by default (oscillation risk stays a warning). When set, a detected risk makes the run exit with the dedicated code `45`, so regression tests can assert the oscillation verdict through the exit code (used by `testing/oscillation/risk` and `testing/oscillation/safe`).
- **Oscillation risk — bounded maintenance certified (⊆-containment)**: the convergence certificate was generalised from requiring the inserter/deleter bounds to be *equal* to the weaker, still-sound condition that every insert-region is *contained in* every allow-region, checked with a sound (deliberately incomplete) syntactic inclusion test. This certifies *bounded* maintenance such as a `Sequence`'s first/last item being set only for a non-empty sequence — a subset of the region the emptiness rule allows. Genuine mutually-recursive cycles stay flagged (their bounds mention a relation the cycle itself rewrites). See `docs/ongoing-research/making-oscillation-risk-visible.md` §6.5.
- **Oscillation risk — concise warning**: the warning is now a single line per cycle (the per-edge "opposing writes" list and the multi-line caveat are dropped) and links the published guide at <https://ampersandtarski.github.io/ampersand/guides/oscillations> instead of a repo-relative path.
- **PrototypeContext: convergent NavMenu role maintenance**: `PrototypeContext.navItemRoles` was maintained by four insert/delete ExecEngine rules in which a parent's roles were defined from `navItemRoles` itself — a non-monotone cycle that the oscillation analysis flags and that can abort the ExecEngine with "Maximum reruns exceeded". It is now derived by materialising the reflexive-transitive closure of `isSubItemOf` with the Warshall ExecEngine function (monotone, hence convergent) and assigning `ENFORCE navItemRoles := isSubItemOfStar~;ifc;ifcRoles`. Every generated prototype loses this oscillation warning.
## v5.6.1
- **Object identities are kept unique within 254 characters**: an OBJECT atom identity longer than 254 characters is now deterministically shortened to `<first 243 chars>_<10 hex chars of sha1(id)>`. This applies to every OBJECT atom (script population, `INCLUDE`d spreadsheets, and the runtime importers), so generated population never overflows the `VARCHAR(255)` database column and distinct identities stay distinct. The algorithm is byte-for-byte identical to the runtime prototype framework's `Atom::setId`, so a compile-time-imported object atom and the same atom created at runtime map to the same database row. A known-answer test pins the shared vector, and a `validate` regression test (`testing/Travis/testcases/Parsing/xlsxLongObjectId`) checks the spreadsheet importer end-to-end.
## v5.6.0
- [Issue #1417](https://github.com/AmpersandTarski/Ampersand/issues/1417) Refactoring the type checker.
- **Fixed a `TOP` leak in the refactored type checker**: `term2Expr` now applies `refineANY` as a final cleanup (iterated to a fixpoint) and verifies that the *whole* expression — not just its outer signature — is concrete. Previously a `TOP` placeholder could survive inside a subexpression (e.g. the `V` in `expID;I |- V;I;I`) while the outer signature was concrete, which crashed plug generation with `No plug found for concept 'TOP'`. A residual `TOP`/`BOT` now becomes a clear type error instead of a fatal crash. (Re-enables `disambTestStef.adl`.)
- **Restored the comparison-operator type check**: comparison operators (`<`, `>`, `<=`, `>=`) are again rejected on concepts whose representation type does not support ordering (e.g. `BOOLEAN`, `BINARY`, `PASSWORD`, `OBJECT`). The check (lost during the type-checker refactor) is reinstated as an independent post-pass over the final typed context, so it cannot be silently dropped by future refactors. (Re-enables `ComparisonTest2.adl`; see issue #1542.)
- **Improved disambiguation in type hierarchy**: This represents a significant improvement to the type checker that resolves a long-standing limitation that was previously marked as "won't fix" due to design constraints.
- **Enhanced concept lattice completeness**: The `completeLattice` function generates missing meet and join concepts to ensure proper lattice structure. If a set of nodes in the concept graph has a join, the system now guarantees that a corresponding meet concept exists. This is necessary for correct type checking.
- Enhanced type analysis debugging: Improved `showOpTree` visualization with structured tree formatting using proper indentation and tree-drawing characters for better readability of type analysis results
- Added logging support to type analysis functions to enable debug-level diagnostic output
- Added disambiguation algorithm analysis documentation and implementation notes for type system improvements
- Added new test cases for disambiguation testing (disambTestStef.adl, try14.adl, try17.adl) and overlapping relations testing
- Added comprehensive memorybank documentation for Cline covering active context, build/deploy processes, product context, project brief, and technical context
- Added testing infrastructure documentation for contributors
- Updated .clineignore configuration for better project file management
- The Ampersand compiler gives a clearer instruction for the "ampersand check" command.
- Fixed formatting of relation names in verbose output: removed unwanted space between relation name and signature (now displays as `relationName[Signature]` instead of `relationName [Signature]`)
- **Fixed devcontainer startup issue**: Removed conflicting ENTRYPOINT directive from DockerfileUpstream that prevented containers from starting properly
- **Enhanced devcontainer documentation**: Added troubleshooting section with diagnostic steps and solutions for container startup failures, plus explanation of configuration choices and reasoning behind devcontainer setup decisions
- maintenance work for better maintainability.
- **Warnings for Cartesian products**: The compiler now warns when an expression produces a Cartesian product. The warning includes the original term text so the source location is easy to find.
- **Optimized normalization**: Improved the performance of `normStep` in the term normalizer.
- **Diagnosis output**: Added a diagnosis module (`Ampersand.Diagnosis`) and an Excel (`.xlsx`) export of diagnostic results.
- **Excel importer — INTERFACE approach at compile time**: The compile-time importer now imports a worksheet through an `INTERFACE` whenever the worksheet title equals the interface label, exactly like the runtime importer. Cell A1 holds the target concept and the column headers are sub-interface labels (with the `[label,]` multi-value syntax), each resolving to its editable relation (flipped when the sub-interface uses `~`). Previously such worksheets were silently ignored.
- **Excel importer — `_NEW` support**: `_NEW` in column A now generates a fresh atom (and `_NEW` in a later column refers to that atom) for both the relation- and interface-approach. The compile-time importer derives a stable identifier from file/sheet/row (the runtime importer uses a random one). Note: `_NEW` was previously treated as a literal atom value.
- **Fixed a crash in the Cartesian-product warning**: `findCartesianSubexprs` did not handle `V` on a single concept (`EDcV (ISgn _)`), so `--verbose` builds of scripts containing such a `V` aborted with a non-exhaustive-patterns error. It now treats `V[c*c]` as a Cartesian product unless `c` is `ONE`.
- **Warnings for oscillation risk (Stage 1)**: The compiler now warns at design time when the ExecEngine's automated rules can oscillate (`Maximum reruns exceeded`). A new module `Ampersand.FSpec.Oscillation` builds a signed, refined rule-level triggering graph and reports each cycle of automated rules that runs through a delete or merge, naming the colliding rules and the relations they collide on — the static twin of the runtime's "Rules fixed in last run" message. Insert-only (monotone) cycles and standalone merge rules are not flagged. The analysis is a sound over-approximation: it aims never to miss a real oscillation but may flag a safe rule set (an EGD-aware precision stage is planned). See `docs/guides/oscillations/README.md`.

- Documentation: add a worked student lesson on diagnosing ExecEngine oscillations (`Maximum reruns exceeded`) under `docs/guides/oscillations/`, with a buggy/fixed demo script pair. Linked from the Guides sidebar and the Troubleshooting page.
- CI: upgrade `actions/checkout` and `actions/setup-node` to v5 (Node.js 24), resolving the Node.js 20 deprecation warning on the runners.
- Documentation tooling: add a CI hygiene check (`scripts/check-docs-sidebar.js`) that fails on duplicate sidebar ids, broken sidebar references, or internal scratch notes published outside a `_`-prefixed path.
- Documentation tooling: add `scripts/check-docs-links.js` (CI) that fails on broken intra-repo doc links (including README/index targets written without `.md`) and casing mismatches, plus a `docs-hygiene` workflow that runs the sidebar and link checks on pull requests.
- Add `CLAUDE.md` with repository conventions (release-notes enforcement, docs publishing branch, internal-notes convention).
- CI/release: drop the macOS build entirely. GitHub deprecated the macos-13 runner and the Apple-Silicon (macos-14) build was failing; since Ampersand runs under Linux/Docker on macOS anyway, the native macOS binary is no longer built or attached to releases. Prebuilt binaries are now Linux and Windows; on macOS, use Docker or build from source.
- CI: trigger the build/quality/format workflows from an explicit build-kernel allowlist (`src`, `app`, `AmpersandData`, `outputTemplates`, `testing`, the package/stack files, `Dockerfile`, lint configs) instead of `paths-ignore: docs/**`. Non-build changes (docs, ReleaseNotes, READMEs, workflow files) no longer start a build.

## v5.5.6
- [#1613](https://github.com/AmpersandTarski/Ampersand/issues/1613) Harvest owl:DatatypeProperty from turtle files

## v5.5.5
- [#1593](https://github.com/AmpersandTarski/Ampersand/issues/1593) Small additional fix: Too many concepts were drawn.

## v5.5.4
- [#1607](https://github.com/AmpersandTarski/Ampersand/issues/1607) Harvest skos:scopeNote into Purpose when parsing .ttl files
- [#1605](https://github.com/AmpersandTarski/Ampersand/issues/1605) Remove underscore from generated uri when generating .ttl file
- [#1603](https://github.com/AmpersandTarski/Ampersand/issues/1603) Bugfix of &lt;&lt;loop&gt;&gt;.

## v5.5.3
- [#1601](https://github.com/AmpersandTarski/Ampersand/issues/1601) Automatic inclusion of relations in patterns when reading .ttl file

## v5.5.2
- [#1593](https://github.com/AmpersandTarski/Ampersand/issues/1593) Draw extra relations in conceptual diagram of PATTERN

## v5.5.1
- minor enhancements on generated documentation

## v5.5.0
- [#1589](https://github.com/AmpersandTarski/Ampersand/issues/1589) Disalow underscores in names (this could break your script)
- Several minor enhancements in the Shared Language chapter of generated documentation

## v5.4.11
- [#1587](https://github.com/AmpersandTarski/Ampersand/issues/1587) Bugfix
- [#1570](https://github.com/AmpersandTarski/Ampersand/issues/1570) Cleaner way to draw properties on the data model graphic

## v5.4.10
- [#1583](https://github.com/AmpersandTarski/Ampersand/issues/1583) Enable user to limit generation of visuals
- [#1582](https://github.com/AmpersandTarski/Ampersand/issues/1582) Take rdfs:domain and rdfs:range into account in turtle parser. Also add meanings

## v5.4.9
- [#1576](https://github.com/AmpersandTarski/Ampersand/issues/1576) When importing .ttl files, only warn if a label is missing. 
- [#1578](https://github.com/AmpersandTarski/Ampersand/issues/1578) Harvest PATTERNs based on skos:ConceptScheme 
- [#1579](https://github.com/AmpersandTarski/Ampersand/issues/1579) Bugfix on equality of Concept definitions

## v5.4.6 to v5.4.8
- bugfix with reading .ttl files on Windows (encoding issue)

## v5.4.5
- [#1568](https://github.com/AmpersandTarski/Ampersand/issues/1568) Parsing of .ttl files misses certain relations.

## v5.4.3
- [#487](https://github.com/AmpersandTarski/Ampersand/issues/487) bugfix, cases where there are multiple skos:definitions for the same concept.

## v5.4.2
- [#487](https://github.com/AmpersandTarski/Ampersand/issues/487) Another step towards integration with semantic web, Parsing turtle file

## v5.4.1
- replaced rdfs:isDefinedBy by skos:Definition in turtle output

## v5.4.0
- [#487](https://github.com/AmpersandTarski/Ampersand/issues/487) First steps towards integration with semantic web, Serializing towards turtle file (experimental, only Concepts, Relations, properties and population. No rules yet)

## v5.3.8
- [#1555](https://github.com/AmpersandTarski/Ampersand/issues/1555) Restore edges between entities in LDM (redo of #1555). New option: --[no-]uniEdges

## v5.3.7
- [#1560](https://github.com/AmpersandTarski/Ampersand/issues/1560) Warn for possible use of Strict Open XML format
- [#1557](https://github.com/AmpersandTarski/Ampersand/issues/1557) Warn for concepts that are defined but not used

## v5.3.6
- [#1554](https://github.com/AmpersandTarski/Ampersand/issues/1554) Sugar lumps in the data model
- [#1555](https://github.com/AmpersandTarski/Ampersand/issues/1555) Less clutter in the data model.

## v5.3.5
- Improve the error message on BOX mismatch of types.

## v5.3.4
- [#1537](https://github.com/AmpersandTarski/Ampersand/issues/1537) Bugfix on issue 1537.

## v5.3.3
- [#1537](https://github.com/AmpersandTarski/Ampersand/issues/1537) Make the default technical type ALPHANUMERIC, except if the concept is used as an object (right before every BOX) or declared with a REPRESENT statement.

## v5.3.2
- [#1542](https://github.com/AmpersandTarski/Ampersand/issues/1542) Respect the TYPE of the concept when >, <, <= and >= are used.

## v5.3.1
- [#1540](https://github.com/AmpersandTarski/Ampersand/issues/1540) Bugfix daemon

## v5.3.0
- [#1531](https://github.com/AmpersandTarski/Ampersand/issues/1531) Bugfix, plural of names
- [#1534](https://github.com/AmpersandTarski/Ampersand/issues/1534) Enable the use of >, <, <= and >= as relations. How cool is that?

## v5.2.5
- [#1528](https://github.com/AmpersandTarski/Ampersand/issues/1528) Bugfix, devision by 0. 

## v5.2.4

- [#1516](https://github.com/AmpersandTarski/Ampersand/issues/1516) It is now possible to only generate datamodel images using --datamodelOnly 

## v5.2.3 (17 october 2024)

- [#1482](https://github.com/AmpersandTarski/Ampersand/issues/1482) Fix technical debd from merging Ampersand 4 into Ampersand 5
- [#137](https://github.com/AmpersandTarski/Ampersand/issues/137) We now support transitive closures 
- [#1512](https://github.com/AmpersandTarski/Ampersand/issues/1512) Remove old and broken code for generating uml

## v5.2.2 (9 september 2024)

- fixed an issue with the release: Executables are added to the artefacts again.

## v5.2.1 (6 september 2024)

- [Security fix](https://github.com/AmpersandTarski/Ampersand/security/dependabot/1) Bump actions/download-artifact from 2 to 4.1.7 in /.github/workflows
- Add windows executable as artifact in releases
- [#1498](https://github.com/AmpersandTarski/Ampersand/issues/1498) Bugfix for an issue with P_Concept. That should not contain a label. 
- [#1499](https://github.com/AmpersandTarski/Ampersand/issues/1499) Bugfix with the atlas importer

## v5.2.0 (16 august 2024)

- [#1496](https://github.com/AmpersandTarski/Ampersand/issues/1496) .json file can now be parsed as import from the Atlas

## v5.1.3 (12 august 2024) 
- [#1381](https://github.com/AmpersandTarski/Ampersand/issues/1381) Bugfixes for support for new Angular frontend
- Drop support for old AngularJS frontend
- Support for Windows has been re-enabled
- [#1307](https://github.com/AmpersandTarski/Ampersand/issues/1307) Bugfixes for namespace phase 1

## v5.1.2 (Release failed due to technical issue with macOS)

## v5.1.1 (16 may 2024)
- Some enhancements for the .devcontainer

## v5.1.0 (29 april 2024)

- Upgrade development toolstack to ghc 9.6.4 This involved upgrades of several dependencies. 
- We discontinue support for Windows. This is due to the upgrade of xlsx (used for the .xlsx reader/writer), which now uses hexpat. We see no longer value in supporting windows, because of the Docker support we have.

## v5.0.2 (21 february 2024)
- Eliminated warnings and hints in CI/CD and in Haskell code. Doing some tests for a [strange issue with stack](https://github.com/commercialhaskell/stack/issues/6477)

## v5.0.1 (5 february 2024)
- Some adaptions to w.r.t. the namespaces, in the generated funcional specification.

## v5.0.0 (4 february 2024)

- [#1307](https://github.com/AmpersandTarski/Ampersand/issues/1307) First phase of introducing namespaces in Ampersand.
- [#1315](https://github.com/AmpersandTarski/Ampersand/issues/1315) Documentation update: landing pages for target audience, governance info for the Ampersand project added.
- Align Ampersand jargon: use the word Term instead of Expression in the documentation and error messages.

## v4.7.7 (27 november 2023)

- [Project about documentation](https://github.com/orgs/AmpersandTarski/projects/3)Combined documentation of several repositories into a [single site](https://ampersandtarski.github.io/).
- Brackets in the natural language formatting were erroneous, so Stef fixed it. This helps to resolve a little bit of our technical debt.
- [#1369](https://github.com/AmpersandTarski/Ampersand/issues/1369) update of CI/CD stuff.
- [#1419](https://github.com/AmpersandTarski/Ampersand/issues/1419) added a test, to be activated in the regression after resolving #1419.
- [#1420](https://github.com/AmpersandTarski/Ampersand/issues/1420) added a test, to be activated in the regression after resolving #1420.
- [#1421](https://github.com/AmpersandTarski/Ampersand/issues/1421) added easier development through Docker image at dockerhub: [ampersandtarski/ampersand-devcontainer](https://hub.docker.com/repository/docker/ampersandtarski/ampersand-devcontainer/general). Also fixes https://github.com/AmpersandTarski/Ampersand/issues/1359
- Development of Ampersand compiler can now be done with codespaces (Check it out!).

## v4.7.6 (26 february 2023)

## v4.7.5 (25 february 2023)

- [#1381](https://github.com/AmpersandTarski/Ampersand/issues/1381) Generate prototype with Angular frontend (alpha version)

## v4.7.4 (20 february 2023)

- [#1281 (extra fix after reopening of issue)](https://github.com/AmpersandTarski/Ampersand/issues/1281#issuecomment-1159623865) Final fix an omision in typecheck of ENFORCE statement.

## v4.7.3 (13 february 2023)

- Technical release, to fix the automation of releasing. No functional differences with v4.7.2.

## v4.7.2 (11 february 2023)

- [#1315](https://github.com/AmpersandTarski/Ampersand/issues/1315) Documentation update: landing pages for target audience, governance info for the Ampersand project added.
- Align Ampersand jargon: use the word Term instead of Expression in the documentation and error messages.
- [Project about documentation](https://github.com/orgs/AmpersandTarski/projects/3)Combined documentation of several repositories into a [single site](https://ampersandtarski.github.io/).
- Minor update of the devcontainer.
- [#1369](https://github.com/AmpersandTarski/Ampersand/issues/1369) update of CI/CD stuff.
- [#1389](https://github.com/AmpersandTarski/Ampersand/issues/1389) Bugix.

## v4.7.1 (1 September 2022)

- make the devcontainer experience even smoother (see https://github.com/haskell/hie-bios/issues/352)
- [#1313](https://github.com/AmpersandTarski/Ampersand/issues/1313) Fixed a minor bug in the Archi analyser.
- Improve the usability of the MetaModel.adl file, which is output of `ampersand data-analysis`.
- [#987](https://github.com/AmpersandTarski/Ampersand/issues/987) Fixed a bug in the Excel parser.
- refactoring Archimate parser
- [#1321](https://github.com/AmpersandTarski/Ampersand/issues/1321) Stricter testing of the prettyprinter/parser roundtrip.
- [#1090](https://github.com/AmpersandTarski/Ampersand/issues/1090) Fixed a bug in the parser for DateTime values ([UTCTime](https://hackage.haskell.org/package/time-1.13/docs/Data-Time-Format-ISO8601.html#t:ISO8601) values are supported now).

## v4.7.0 (18 June 2022)

- [#1293](https://github.com/AmpersandTarski/Ampersand/issues/1293) Fixed a bug in expressions of the form `r;V;s`
- Improve devcontainer functionality for developers of Ampersand.
- [#1281](https://github.com/AmpersandTarski/Ampersand/issues/1281) Fix an omision in typecheck of ENFORCE statement.
- Generate multiple error messages when appropriate

## v4.6.3 (28 April 2022)

- [#1267](https://github.com/AmpersandTarski/Ampersand/issues/1267) Automatically add ReleaseNotes to release artefacts
- [#1275](https://github.com/AmpersandTarski/Ampersand/issues/1275) Fix duplicate pattern bug
- Bugfix grinding metapopulation for Prototypes. Bug was introduced by a refactoring done in v4.3.0

## v4.6.2 (2 December 2021)

- Improvements to the conceptual analysis to make it more practical to generate a proper design document. As an information systems designer, I want that:
  ** the purpose of an IDENT statement is used in the text of a conceptual analysis;
  ** a definition that follows a purpose belong together visually to avoid confusion for the reader;
  ** an empty table is not shown because the reader will not understand why it is there;
  ** an arrow between two entities, one of which is inside a pattern and the other one outside of it, is drawn in the conceptual diagram of that pattern;
  \*\* the order of attributes or relations in a table respects the order in the script, so the author can influence that order in a predictable way.

- The text that is generated by default is substituted by text from the purpose statement, rather than added to it. This provides a simple way to get rid of the introductory text if it doesn't fit your purpose.
- Upgrade devcontainer to work with ghc-8.10.7 as well. Also some other enhancements like autoformat.
- [#1261](https://github.com/AmpersandTarski/Ampersand/issues/1261) Fix bug on SQL generation, that got broken during the upgrade in version v4.6.1
- [#1262](https://github.com/AmpersandTarski/Ampersand/issues/1262) Fix merge conflicts that unintendedly reintroduced CLI options --force-reinstall-framework, --prototype-framework-version, --customizations

## v4.6.1 (26 November 2021)

- Upgrade to [LTS Haskell 18.18 (ghc-8.10.7)](https://www.stackage.org/lts-18.18) . This includes an upgrade of several dependencies.
- The Archimate extension has been made compilable again, which was necessary since RIO is being used. This affects the "feature/Archimate extension" branch.

## v4.6.0 (22 November 2021)

- Format all Haskell code, for more uniformity, better understanding of code.
- [#prototype/69 ](https://github.com/AmpersandTarski/prototype/issues/69)Auxiliary work to facilitate the implementation of the new Angular frontend.
- [#425](https://github.com/AmpersandTarski/Ampersand/issues/425) Add check on release notes for every pull request
- [#941](https://github.com/AmpersandTarski/Ampersand/issues/941) Fix and document purpose and difference of attNull and attDBNull aspects of SqlAttribute
- [#1093](https://github.com/AmpersandTarski/Ampersand/issues/1093) Don't download prototype framework from github anymore. The framework must be deployed first via another method (manual, docker or composer+packagist)
  - Removed CLI options: --force-reinstall-framework, --prototype-framework-version, --customizations
  - Added CLI option: --(no-)frontend to specify if the compiler must generate frontend files (default enabled)
  - Added CLI option: --(no-)backend to specify if the compiler must generate backend config files (default enabled)
  - Added CLI option: --(no-)check-compiler-version to specify if compiler must check prototype framework compatibility (default enabled)
- [#1231](https://github.com/AmpersandTarski/Ampersand/issues/1231) Enable the generation of a logical data model (graphic) where the entities are grouped per pattern.
- [#1253](https://github.com/AmpersandTarski/Ampersand/issues/1253) Bugfix 'ampersand: No match in record selector aavtxt'

## v4.5.0 (11 November 2021)

- [#1189](https://github.com/AmpersandTarski/Ampersand/issues/1189) Replace the previous solution. Now the defaults can be given in the `RELATION` statement.

## v4.4.3 (17 October 2021)

New CI workflow for releases to be pushed automatically to DockerHub with semver. Image is needed by prototype framework in Docker build.

## v4.4.2 (16 October 2021)

- Fix CI script for automatic build push to Docker Hub. Note! Release tags should now have format 'vX.Y.Z' instead of 'Ampersand-vX.Y.Z' for semver pattern to work
- Merge docker build into existing CI script. Prevent duplicate jobs, trigger on pull_request not needed.

## v4.4.1 ( 10 October 2021)

- [#1212](https://github.com/AmpersandTarski/Ampersand/issues/1212) Solved issue with trailing whitespace.
- [PR #1210](https://github.com/AmpersandTarski/Ampersand/pull/1210) Partial implementation for [#1189](https://github.com/AmpersandTarski/Ampersand/issues/1189). The prototype still has to be adapted, so this issue isn't closed yet.

## v4.4.0 ( 10 September August 2021)

- [PR #1201](https://github.com/AmpersandTarski/Ampersand/pull/1201) Changes to Transformers.hs for the new RAP release.
- [#1171](https://github.com/AmpersandTarski/Ampersand/issues/1171) Duplicate labels in VIEW will now result in error, not warning.
- [#1204](https://github.com/AmpersandTarski/Ampersand/issues/1204) Introduction of ENFORCE statement.

## v4.3.0 ( 13 August 2021)

- [#1194](https://github.com/AmpersandTarski/Ampersand/issues/1194) Ampersand will output the options in debug mode.
- [RAP #123](https://github.com/AmpersandTarski/RAP/issues/123) To enhance the Atlas in RAP to an acceptable minimal level, some changes in Ampersand are required.
- [#1196](https://github.com/AmpersandTarski/Ampersand/issues/1196) Allow multiple files on the command line. The second to last files are handled as if they were INCLUDEd in the first one.

## v4.2.0 ( 16 July 2021)

- In the generated documentation, the Conceptual Analysis chapter has been revised to be readable by stakeholders with some knowledge of conceptual modeling.
- [#1171](https://github.com/AmpersandTarski/Ampersand/issues/1171) Warn about labels with identical names in sections of VIEW statement.
- [#1163](https://github.com/AmpersandTarski/Ampersand/issues/1163) Idenfifiers starting with an underscore (`_`) are no longer allowed.
- [#1183](https://github.com/AmpersandTarski/Ampersand/issues/1183) Use markup in definition of Concept is now possible.
- Improvements to the way we test the build (CI/CD).

## v4.1.5 ( 2 June 2021)

- Upgrade to [LTS Haskell 17.9 (ghc-8.10.4)](https://www.stackage.org/lts-17.9) . This includes an upgrade of Pandoc. This might affect tables in the documentation that is generated with the `documentation` command.
- Add switch `--numeric-version`
- Improvement to the CI/CD. We abandon travis-ci and appveyor, and are now totally using github actions for our Continous Integration.

## v4.1.4 (29 january 2021)

- [#1131](https://github.com/AmpersandTarski/Ampersand/issues/1131) remove COLS and ROWS from the parser and from other parts of the Ampersand compiler.

## v4.1.3 (9 november 2020)

- [#1070](https://github.com/AmpersandTarski/Ampersand/issues/1070) Remove CLI options dbHost, dbName, dbUser and dbPass. These are part of the prototype framework and can be specified as config or environment variable as described here: https://github.com/AmpersandTarski/prototype/tree/development/config
- internal refactorings

## v4.1.2 (9 october 2020)

- Add devcontainer functionality for developers of Ampersand
- Generate better error when graphviz isn't installed and is required

## v4.1.1 (11 september 2020)

- [#1107](https://github.com/AmpersandTarski/Ampersand/issues/1107) Daemon doesn't correctly ignore invariant violations

## v4.1.0 (14 august 2020)

- [#1067](https://github.com/AmpersandTarski/Ampersand/issues/1067) Docker build push to Docker hub instead of Github package repo
- [#1084](https://github.com/AmpersandTarski/Ampersand/issues/1084) Add template attributes to BOX syntax
- **Breaking change** Because of the implementation of feature of #1084 we could greatly reduce the number of BOX templates (e.g. ROWS, ROWSNL, HROWS and HROWSNL are merged into a single template). Documentation of new templates can be found [here](https://github.com/AmpersandTarski/prototype/tree/master/templates).
  This breaking change presented an opportunity to rename the built-in templates to more self explaining template names:
  - ROWS -> BOX \<FORM\>
  - COLS -> BOX \<TABLE\>
  - TABS -> BOX \<TABS\>
- Update default prototype framework version to v1.6.0, which includes new templates as described above

## v4.0.2 (17 july 2020)

- Small bugfixes and refactorings

## v4.0.1 (19 june 2020)

- [#1026](https://github.com/AmpersandTarski/Ampersand/issues/1026) Allow PATTERNs with the same name. Meaning: all declarations from patterns with the same name are merged into one.
- [#1081](https://github.com/AmpersandTarski/Ampersand/issues/1081) Disable invariant checking for documentation.
- [#988](https://github.com/AmpersandTarski/Ampersand/issues/988) Add switch to disable warnings with `ampersand daemon` command

## v4.0.0 (23 may 2020)

- Refactor Docker image for Ampersand compiler
- Add continuous integration via Github Actions. With cache.
- [#991](https://github.com/AmpersandTarski/Ampersand/issues/991) CLI interface has changed. Changes are documented in [Commands.md](https://github.com/AmpersandTarski/Ampersand/blob/main/commands.md)
- [#1029](https://github.com/AmpersandTarski/Ampersand/issues/1029) Fixed detection of rules with same name.
- [#1047](https://github.com/AmpersandTarski/Ampersand/issues/1047) Non-existing directory is generated automagically when required for output.
- [#999](https://github.com/AmpersandTarski/Ampersand/issues/999) Treat all concepts in a cycle in CLASSIFY statements as aliases of a single concept.
- [#1056](https://github.com/AmpersandTarski/Ampersand/issues/1056) Bugfix in .xlsx parser
- [#1054](https://github.com/AmpersandTarski/Ampersand/issues/1054) Ampersand daemon now also reports type errors
- [#1063](https://github.com/AmpersandTarski/Ampersand/issues/1063) Return violations of invariants with standard check
- [#735](https://github.com/AmpersandTarski/Ampersand/issues/735) Upgrade to pandoc 2.9.
- Remove option --skip-composer. Relates to topic of [Archicture of Ampersand compiler](https://github.com/AmpersandTarski/Ampersand/issues/903)
- Introduce option --[no-]frontend to do/don't generate frontend (i.e. javascript and html files for Angular app)
- Introduce option --[no-]backend to do/don't generate backend (i.e. json model for php framework)
- Remove default value 'customizations' for option --customizations. Copying folders must be explicitly specified.
- Change default output folder to .proto instead of '<scriptname.adl>.proto' for prototype generation.

## v3.17.5 (3 january 2020)

- Update to prototype framework v1.4.0

## v3.17.4 (13 september 2019)

- Upgrade to [LTS Haskell 14.5 (ghc-8.6.5)](https://www.stackage.org/lts-14.5)

## v3.17.3 (2 august 2019)

- Allow interface roles to be editable. Accessible interfaces for a given role are now queries from database instead of generated json files (requires update of prototype framework)
- Update to prototype framework v1.3.0
- [#921](https://github.com/AmpersandTarski/Ampersand/issues/921) Third round of enhancements for RIO.
- Removed depricated stuff: keywords "EDITS", "PROCESS" and "ENDPROCESS". EDITS did not have any effect at all since about 2015, (END)PROCESS has been the same as (END)PATTERN for a long time.

## v3.17.2 (5 july 2019)

- Again some major refactoring has been done to leverage the [RIO library](https://haskell.fpcomplete.com/library/rio).
- [#976](https://github.com/AmpersandTarski/Ampersand/issues/976) Lines in --deamon configuration file can be commented out by prepending such line with "#" or "--" (MUST be at beginning of line)
- [#971](https://github.com/AmpersandTarski/Ampersand/issues/971) The functionality of meatgrinding has been refactored. It is now far more composable. It is expected that in the near future this will lead to a set of different switches.

## v3.17.1 (7 june 2019)

- A lot of refactoring took place this release, embracing best practices from the RIO library. First phase. In the next couple of releases, we plan to gradually do more of this refactoring.

## v3.17.0 (10 may 2019)

- [#923](https://github.com/AmpersandTarski/Ampersand/issues/923) Lexer error message had disappeared. Now they show again.
- [#925](https://github.com/AmpersandTarski/Ampersand/issues/925) Add warning when a script contains `BOX <ROWSNH>`, for this is deprecated and could result in an error when a prototype is being generated.
- [#578](https://github.com/AmpersandTarski/Ampersand/issues/578) Implement meta model for navigation menu
- [#932](https://github.com/AmpersandTarski/Ampersand/issues/932)`--daemon` now has an optional parameter to tell what config file is used. defaults to `.ampersand`.
- [#903](https://github.com/AmpersandTarski/Ampersand/issues/903) Add switch to skip installing php dependencies (using Composer package manager).
- [#952](https://github.com/AmpersandTarski/Ampersand/issues/952) Fixed bug causing the ampersand daemon to crash when an .xlsx file had an error.
- Upgrade to [prototype framework v1.2.0](https://github.com/AmpersandTarski/Prototype/releases/tag/v1.2.0). Needed for [#578](https://github.com/AmpersandTarski/Ampersand/issues/578)
- [#578](https://github.com/AmpersandTarski/Ampersand/issues/578) Improvements on the way the navigation bar of a prototype works.

## v3.16.0 (8 april 2019) (few days before scedule)

- New switch: --daemon. This enables automatic checking of your scripts as you type. Very nice in combination with the vscode extension [Ampersand language support](https://marketplace.visualstudio.com/items?itemName=AmpersandTarski.language-ampersand).
- [#920](https://github.com/AmpersandTarski/Ampersand/issues/920) Warnings are generated for concepts/relations with names that are equal except for the caseing.

## v3.15.0 (15 march 2019)

- Minor bugfixes and enhanced automatic build/release

## v3.14.0 (15 february 2019)

- Hotfix: update to prototype framework v1.1.1. See [releases](https://github.com/AmpersandTarski/Prototype/releases) for more information
- [#890](https://github.com/AmpersandTarski/Ampersand/issues/890) Add static check for subinterfaces. The target concept of it must be Object, not scalar.
- [#894](https://github.com/AmpersandTarski/Ampersand/issues/894) Bugfix issue in concepts.json output for prototype
- [#901](https://github.com/AmpersandTarski/Ampersand/issues/901) Bugfix issue in displaying isa edges in graphical output.

## v3.13.0 (18 january 2019)

- Update prototype framework to v1.1.0. See [releases](https://github.com/AmpersandTarski/Prototype/releases) for more information
- Add 'public' folder in prototype directory to better distinguish between public and non-public scripts. If used, requires change in 'customizations' folder
- [#616](https://github.com/AmpersandTarski/Ampersand/issues/616) Add missing TType 'Object' to parser
- [#792](https://github.com/AmpersandTarski/Ampersand/issues/792) Add possibility to extend TXT in interfaces
- [#862](https://github.com/AmpersandTarski/Ampersand/issues/862) Bugfix in generated SQL in several cases where CLASSIFY statements were involved in combination with relations with the INJ property.
- [#865](https://github.com/AmpersandTarski/Ampersand/issues/865) Another bugfix in the generated SQL
- [#873](https://github.com/AmpersandTarski/Ampersand/issues/873) It is now possible to provide warnings in the output while generating a script. Several warnings are now generated as well when appropriate.
- Only run composer install when clean install of prototype framework is downloaded
- Removed --dev switch as alias of self-explanatory --ignore-invariant-violations
- Improved output of any invariant violations or signals for initial population
- Improved use of compiler when no prototype is requested (reporting violations, testing specific rules and rap population output are possible)
- Improved use of compiler when no script is provided (e.g. for --sampleConfigFile)
- [#879](https://github.com/AmpersandTarski/Ampersand/issues/879) Bugfix in the meatgrinder. Also a big performance win in generating meta-stuff.

## v3.12.0 (21 december 2018)

- [#855](https://github.com/AmpersandTarski/Ampersand/issues/855) Minor enhancement in CLASSIFY statement
- Add semantics to difference in API or INTERFACE keywords.

## v3.11.5 (23 november 2018)

- [#628](https://github.com/AmpersandTarski/Ampersand/issues/628) Fixed a performance issue for specific queries.

## v3.11.4 (27 october 2018)

- Minor changes in the releaseing of ampersand

## v3.11.3 (28 september 2018)

- Bugfix: Figures are available again in the generated specification document.
- [#836](https://github.com/AmpersandTarski/Ampersand/issues/836) Bugfix switch --force-reinstall-framework

## v3.11.2 (31 august 2018)

- [#821](https://github.com/AmpersandTarski/Ampersand/issues/821) Fix error messages.
- Exit codes: code 20 was erroneously called 10. On 8 august 2018 this was discovered and fixed in `Exit.hs` when documenting error codes.

## v3.11.1 (3 august 2018)

- [#814](https://github.com/AmpersandTarski/Ampersand/issues/814) More clear error message.
- [#798](https://github.com/AmpersandTarski/Ampersand/issues/798) Refactor code, to remove some double code.

## v3.11.0 (6 july 2018)

- Upgrade to LTS-11.13
- PHP Backend: implement [PSR6 caching interface](https://www.php-fig.org/psr/psr-6/) for conjunct violation cache
- [#789](https://github.com/AmpersandTarski/Ampersand/issues/789) Introduction `API` keyword as synonym for `INTERFACE`
- [#411](https://github.com/AmpersandTarski/Ampersand/issues/411) Fix issue with conjunct violation cache for src/tgt atom identifiers longer than 255 chars
- Upgrade to pandoc vs 2.0
- [#482](https://github.com/AmpersandTarski/Ampersand/issues/482) Using checksum from generator to check if Ampersand model files are changed
- [#801](https://github.com/AmpersandTarski/Ampersand/issues/801) Fix a problem with empty values in .xlsx files during compilation of an .adl file

## v3.10.1 (8 june 2018)

- [#779](https://github.com/AmpersandTarski/Ampersand/issues/779) Removed GenBericht module (project specific extension which is not used anymore)
- [#482](https://github.com/AmpersandTarski/Ampersand/issues/482) Add checksum for generated Ampersand model files to detect changes

## v3.10.0 (11 may 2018)

- PHP Backend: integrated and refactored ExecEngine (not an extension anymore)
- PHP Backend: integrated and refactored ExcelImporter (not an extension anymore)
- PHP Backend: added functionality to import json population files via UI of ExcelImporter
- PHP Backend: now requires PHP 7.x (5.6 is not supported anymore)
- PHP Backend: added [Pimple](https://pimple.symfony.com/) as Dependency Injection Container library
- PHP Backend: refactored creation of AngularApp, AmpersandApp and MysqlDB using Pimple container
- PHP Backend: mysql database class placed under Plug namespace
- PHP Backend: added function/method parameter and return type specifications
- PHP Backend: update from Slim v2 to v3 api framework
- [#770](https://github.com/AmpersandTarski/Ampersand/issues/770) Add configuration option to specify login page for prototype

## v3.9.5 (15 april 2018)

- [#760](https://github.com/AmpersandTarski/Ampersand/issues/760) Fixed a bug causing wrong results in the prototype.

## v3.9.4 (16 march 2018)

- Better performance of the generator, due to using Haskell's sets rather than lists.
- [#758](https://github.com/AmpersandTarski/Ampersand/issues/758) Fixed a bug that could cause a runtime error in edgecases

## v3.9.3 (16 february 2018)

- [#752](https://github.com/AmpersandTarski/Ampersand/issues/752) Fixed a bug that could cause failure without proper error message
- Better (more uniform) diagnostic comments in SQL output

## v3.9.2 (19 january 2018)

- [#739](https://github.com/AmpersandTarski/Ampersand/issues/739) Better parser error message for mismatch of values
- [#744](https://github.com/AmpersandTarski/Ampersand/issues/744) Better lexer error message for unterminated string
- [#741](https://github.com/AmpersandTarski/Ampersand/issues/741) Solved a bug that could cause invalid database state during runtime of a prototype

## v3.9.1 (22 december 2017)

- Security fix: use PHP session strict mode. This prevents a user defined session ID that is never generated
- [#707](https://github.com/AmpersandTarski/Ampersand/issues/707) Bugfix issue where user input '\_SESSION' was also replaced by the session id
- [#723](https://github.com/AmpersandTarski/Ampersand/issues/723) THEMES have been removed from the syntax.
- [#729](https://github.com/AmpersandTarski/Ampersand/issues/729) Bugfix issue where REPRESENT statements with DATE, DATETIME etc. is involved
- [#732](https://github.com/AmpersandTarski/Ampersand/issues/732) Create own prelude, to guarantee correct use of UTF8 everywhere in the Haskell code

## v3.9.0 (24 november 2017)

It has taken some time since the last release. This release has some major work in it, and also a change of syntax of scripts. Unfortunately this is not downward compatible.

- Introduction of PrototypeContext.adl, which will be required for new interface generation, which will become available in some future release
- Upgraded to LTS-9.2
- [#713](https://github.com/AmpersandTarski/Ampersand/issues/713) New syntax for singleton expressions

## v3.8.8 (1 september 2017)

- Somewhat more verbose test output
- [#692](https://github.com/AmpersandTarski/Ampersand/issues/692) Better allignment between Formal Ampersand and meatgrinder
- [#693](https://github.com/AmpersandTarski/Ampersand/issues/693) Fixed a bug about cyclic defined CLASSIFY statements

## v3.8.7 (4 august 2017)

- Upgraded to LTS-8.22
- Made the meatgrinder do better static analisys, inspired by issue #684

## v3.8.6 (7 july 2017)

- [#674](https://github.com/AmpersandTarski/Ampersand/issues/674) New feature for ExecEngine to navigate user to other interface
- [#675](https://github.com/AmpersandTarski/Ampersand/issues/675) Extend scope of \_NEW in ExecEngine from NewStruct to complete violation statement

## v3.8.5 (12 may 2017)

- [#666](https://github.com/AmpersandTarski/Ampersand/issues/666) A hint message is supplied when a case-incorrect url is used.
- Upgrade LTS Haskell 8.5, which includes GHC 8.0.2

## v3.8.4 (not released, there was nothing new in april 2017)

## v3.8.3 (17 march 2017)

- Minor modifications on frontend

## v3.8.2 (17 february 2017)

- [#621](https://github.com/AmpersandTarski/Ampersand/issues/621) Disabled --fpa-excel switch, because it resulted in a fatal error.
- [#617](https://github.com/AmpersandTarski/Ampersand/issues/617) Minor fix in functional design document.
- [#624](https://github.com/AmpersandTarski/Ampersand/issues/624) New feature: ExecEngine can merge atoms to fix violations of univalence and other identity violations.
- [#625](https://github.com/AmpersandTarski/Ampersand/issues/625) Comparison of origins now based on canonicalized paths
- [#627](https://github.com/AmpersandTarski/Ampersand/issues/627) Fixed a bug in generation of queries for frontend
- FormalAmpersand.adl and PrototypeContext.adl are no longer used by the compiler. The metamodel is derived from the transformers, so the correspondence between the metamodel and the transformers is 100%. By definition.
- There is a new option under "proto" called "metamodel", which is meant to show the metamodel to the user.

## v3.8.1 (20 january 2017)

- [#605](https://github.com/AmpersandTarski/Ampersand/issues/605) Added modules "Modules.adl" and "Patterns.adl" in FormalAmpersand as preparatory work for issue #605.
- [#603](https://github.com/AmpersandTarski/Ampersand/issues/603) Removed obsolete switches about what normalization is used.
- [#600](https://github.com/AmpersandTarski/Ampersand/issues/600) When a configuration file exists (.yaml) with the same name as the file being compiled, it will be used if no config file is explicitly mentioned in the command.
- Renamed "functional specification" to "functional design" for more realistic expectations with users.
- Restructured internal structure of modules of Ampersand.

## v3.8.0 (20 december 2016)

- [#587](https://github.com/AmpersandTarski/Ampersand/issues/587) There is no need any longer to explicitly specify the language in a script. If omitted, IN ENGLISH will be used as default.
- [#588](https://github.com/AmpersandTarski/Ampersand/issues/588) PURPOSE sytax changed: Now matching brackets are: `{+` and `+}` (no backwards compatibility, to enable nested comment blocks)
- Added some additional diagnosis info in settings.json
- Added support for project/application and extension specific composer dependencies.
- Added 'customization' folder to prototype generation process. This folder can be used to e.g. overwrite generated views.
- Includes for frontend app must be placed in 'app' folder now. The include folder thereby directly matches the destination directory structure.
- Ampersand version info is printed in verbose mode
- New switch, to add all relations, concepts and generalisation relations of formal ampersand into your script: --add-semantic-metamodel

## v3.7.3 (25 november 2016)

- Alternative definition of univalence and injectivity to get better violations on runtime.

## v3.7.2 (28 october 2016)

- Some updates in the meatgrinder. (still experimental)
- Several changes in the generation of the functional design document. (Less LaTex specific)

## v3.7.1 (30 september 2016)

- Upgrade version of Haskell compiler to 8.0.1 (automatically used via Stack)
- Progress on meatgrinder. Basic meatgrinder functionality is available now.
- Several bugfixes

## v3.7.0 (2 september 2016)

- [#506](https://github.com/AmpersandTarski/Ampersand/issues/506) Bugfix in chapter diagnosis of Func. spec.
- [#483](https://github.com/AmpersandTarski/Ampersand/issues/483) Introduction of proper way to produce exit codes of Ampersand
- [#502](https://github.com/AmpersandTarski/Ampersand/issues/502) More stable way to generate .pdf file (LaTeX output)
- [#72](https://github.com/AmpersandTarski/Ampersand/issues/72) Symmetry of relations will be checked by a generated application
- [#256](https://github.com/AmpersandTarski/Ampersand/issues/256) Surjectivity of relations will be checked by a generated application
- [#345](https://github.com/AmpersandTarski/Ampersand/issues/345) Surjectivity of relations will be checked by a generated application

## v3.6.1 (5 august 2016)

- [#488](https://github.com/AmpersandTarski/Ampersand/issues/488) Performance enhancement: Added indexes on table columns when possible
- [#486](https://github.com/AmpersandTarski/Ampersand/issues/486) Performance enhancement: Removed DISTINCT in subqueries
- [#459](https://github.com/AmpersandTarski/Ampersand/issues/459) fix for underscores in Concept name
- [#489](https://github.com/AmpersandTarski/Ampersand/issues/489) Implemented markdown for rule violation messages in frontend
- [#412](https://github.com/AmpersandTarski/Ampersand/issues/412) Partial fix for removing rows from COLS template
- [#373](https://github.com/AmpersandTarski/Ampersand/issues/373) Fix breadcrumb
- ExecEngine extension: improved logging for debugging
- Added new reporting functionality for backend framework
- DB performance: less queries because 'I[Concept]'-term is not queried anymore
- Minor backend fixes
- Fix issues regarding CRUD specifications: missing interfaces in navbar +menu, missing crudR check in templates, return content after create

## v3.6.0 (8 july 2016)

- [#406](https://github.com/AmpersandTarski/Ampersand/issues/406) Minor changes on syntax of INTERFACE statement.
- [#438](https://github.com/AmpersandTarski/Ampersand/issues/438) New switch: `--include`
- [#438](https://github.com/AmpersandTarski/Ampersand/issues/438) Enhancement: Introduction of a configuration file. A sample configuration file is generated when you use the switch `--sampleConfigFile`. To use a config file, use the switch `--config=MyConfig.yaml`
- [#468](https://github.com/AmpersandTarski/Ampersand/issues/468) Enhancement: default configuration file (when it exists)
- [#414](https://github.com/AmpersandTarski/Ampersand/issues/414) Enhancement: From now on, all text values read from .xlsx files are trimmed (leading and trailing spaces are removed), unless the switch --do-not-trim-cellvalues is given.
- More automation on releasing Ampersand.
- Frontend: Options in frontend navbar now can be defined for certain roles only (e.g. the installer and excelimporter).
- [#103](https://github.com/AmpersandTarski/Ampersand/issues/103) Fix overlap by multiple rows in navbar
- [#423](https://github.com/AmpersandTarski/Ampersand/issues/423) Database is automatically installed when it does not exists yet (first time use)

## v3.5.2 (10 juni 2016)

- Work on meatgrinder (still experimental!)
- [#152](https://github.com/AmpersandTarski/Ampersand/issues/152) Issue with SQL query
- [#436](https://github.com/AmpersandTarski/Ampersand/issues/436) Fix minor issue with SQL query
- [#231](https://github.com/AmpersandTarski/Ampersand/issues/231) Fix nontermination of functional document generator.
- [#426](https://github.com/AmpersandTarski/Ampersand/issues/426) and [#217](https://github.com/AmpersandTarski/Ampersand/issues/217) SQL query performance improvements.
- Back end performance: Postpone calculation of view and label for Atoms untill really needed (e.g. in interfaces)
- Added frontend switch to turn on/off auto saving changes

## v3.5.1 (17 may 2016)

- Minor enhancement of generation of Logical Data Model
- [#416](https://github.com/AmpersandTarski/Ampersand/issues/416) More consisten use of views in interface definitions.
- Re-enabled output format for `--fSpec=asciidoc`
- Added depth parameter in API resources call (?depth=\<int\>). This provides functionality to specify the depth of subinterfaces for which the content must be returned and is especially usefull for recursive (sub)interfaces using the LINKTO statement.
- Added this release notes file.
- [#413](https://github.com/AmpersandTarski/Ampersand/issues/413) Bugfix

## v3.5.0 (28 apr 2016)

This is the first release of 2016. We are happy announce that we have much more possibilities on creating nice interfaces for the prototype application. Apart from that, lots of bugfixes have been made, and some other features have been introduced.

## releases prior to v3.5.0

We didnt make proper release notes. If you are interested, have a look at the Git history.
