# The Metamodel and Meatgrinder

## The Metamodel

Ampersand uses two metamodels to describe the structure of Ampersand scripts. FormalAmpersand describes the complete Ampersand language itself. PrototypeContext describes the runtime components needed to run a prototype. The metamodels are written in Ampersand itself and reside in `AmpersandData/FormalAmpersand/` and `AmpersandData/PrototypeContext/`.

## The Meatgrinder

The meatgrinder transforms a compiled Ampersand specification into population data for the metamodel. This process breaks down the specification into the binary relations that constitute the metamodel. The meatgrinder is part of the Ampersand compiler, written in Haskell in `src/Ampersand/FSpec/Transformers.hs`.

## How Grinding Works

The compilation process follows four steps. First, the parser reads the Ampersand script and produces a P_Context. Second, the type checker validates the P_Context and produces an FSpec. Third, the meatgrinder extracts data from the FSpec and produces population data as a P_Context. Fourth, the grinded population merges back into the original context.

When you write `RELATION manages[Person*Project]`, the meatgrinder extracts this declaration and creates population data. It populates `name[Relation*RelationName]` with the pair `("manages", "manages")`. It populates `source[Relation*Concept]` with `("manages", "Person")`. It populates `target[Relation*Concept]` with `("manages", "Project")`. This population data goes into the metamodel database, allowing tools like RAP to analyze and display your specification.

## Build Recipes

The Ampersand compiler uses different recipes depending on the use case.

The Standard recipe compiles the script without loading any metamodel. This recipe is used for the `check` command, quick validation of syntax and types, and generating documentation or diagrams.

The Grind recipe compiles the script, type-checks it, then grinds it using the FormalAmpersand transformers. This recipe is used for analyzing scripts in detail and populating the FormalAmpersand metamodel.

The Prototype recipe loads the PrototypeContext metamodel, grinds the combined script, and merges the result. This recipe is used for the `proto` command, the `validate` command, and generating working prototypes. The PrototypeContext provides the runtime infrastructure for prototypes, including interface definitions, navigation menu items, role management, and session handling.

The RAP recipe combines FormalAmpersand, PrototypeContext, and the user script, then grinds everything together. This recipe is used for the RAP application and running scripts in a shared repository environment.

## Rules about the interfaces of your own script

Under the Prototype recipe, a script can read what PrototypeContext says about its interfaces, and so make requirements on them. Of each interface, `PrototypeContext.ifcConcept` gives the full name of the concept it opens on. The properties `PrototypeContext.ifcCanCreate`, `PrototypeContext.ifcCanUpdate` and `PrototypeContext.ifcCanDelete` say whether the interface, or a box inside it, has C, U or D in its CRUD annotation; `PrototypeContext.isAPI` tells an API from a screen. For instance, this rule signals every project without a screen that can update it:

```ampersand
ROLE Maintainer MAINTAINS ProjectHasAnEditableScreen
RULE ProjectHasAnEditableScreen : I[Project] |- V[Project*PrototypeContext.Interface];(PrototypeContext.ifcCanUpdate - PrototypeContext.isAPI);PrototypeContext.ifcConcept;"Project"[PrototypeContext.ConceptName];V[PrototypeContext.ConceptName*Project]
```

Write such a rule as a signal rule, as above. The compiler checks an invariant on the population of the script, before the metapopulation exists, so an invariant on these relations is violated at compile time whatever the interfaces say. A signal rule is evaluated at runtime, after the metapopulation is installed.

The properties are about the interface as a whole: an interface with one editable field has `ifcCanUpdate`. They do not say that a particular atom can be edited, because a box can restrict the atoms it shows.

## The Metamodel-Transformer Correspondence

Each relation declared in the metamodel ADL files must have a corresponding transformer in the Haskell code. The transformers generate the population data for these relations. For example, `FormalAmpersand/Relations.adl` declares `RELATION name[Relation*RelationName]` and `Transformers.hs` contains code that populates this relation from the FSpec.

The compiler checks this correspondence when building prototypes. If a relation exists in the ADL but has no transformer, or if a transformer exists without a corresponding relation, the build fails with an error message.

## The round trip over FormalAmpersand

The meatgrinder has a way back.
`Ampersand.Input.FromMetaPopulation` restores a script from its meta-population: everything except the atoms of its population, which stay out of the metamodel so that it stays light.
An Atlas that holds a ground script can so give the script back, after a user has changed it.
The compiler reads a meta-population as a script in two ways: as a `.json` file, such as `ampersand export script_generated_pop.json`,
and through `POST /import` of `ampersand serve`, which takes what `POST /population` answers.

The round trip is also the test of the meatgrinder.
`stack test` grinds every script in `testing/Travis/testcases/FormalAmpersandRoundtrip`, restores it, and makes three comparisons:
the restored script, ground again, has the same meta-population as the original;
its export (`ampersand export`) has the lines of the export of the original, populations aside;
and it has the same metadata, which holds the statements about deployment, such as `FRONTEND`.
The first comparison finds what the way back loses, the second what the meatgrinder never writes, and the third what neither of them writes.
Two more checks guard the meatgrinder itself.
The meta-population of every script, together with FormalAmpersand, must violate no invariant of FormalAmpersand,
and a box must keep the order of its items when the script is restored without positions, as a box from an Atlas has none.
A separate test sends each meta-population through a spreadsheet (`ampersand population --output-format XLSX`) and requires every pair back.

A part of the language that FormalAmpersand does not hold yet has a script of its own in that folder, which the test expects to be restored and to differ.
They are `IDENT`, `VIEW`, `ENFORCE`, a term of roles after `FOR`, `FRONTEND`, a system of contexts with `INCLUDES` and `NAMED`,
and `REPRESENT ... TYPE ALPHANUMERIC`, which FormalAmpersand cannot tell from no `REPRESENT`.
The test fails when such a script makes the round trip, or when it cannot be restored at all, so the list in `knownGaps` shrinks as FormalAmpersand grows.

The same test measures any set of scripts without failing:
`AMPERSAND_ROUNDTRIP_CORPUS=list.txt stack exec ampersand -- test` reads one script per line and reports for each whether it is restored, differs, cannot be restored, or does not compile.
On 30 November 2026, 167 of the 232 scripts of the regression set that should compile were restored completely.
Of the 61 that differed, 44 use a part of the language in the list above.
The other 17 show smaller losses that are still to be resolved: the order of the roles after `FOR`, two patterns with one name, `PURPOSE ROLE`, a `REPRESENT ... TYPE INTEGER` of a concept in a pattern, escapes in Markdown, and the text of some terms.

The identifiers of atoms in the meta-population are made of what a thing contains, and for some things also of their own position in the script,
and FormalAmpersand holds both, so a restored thing gets the identifier of the original.
A purpose has no position in its identifier, so that it keeps its atom when the script around it changes;
the objects, boxes and text items of an interface still have one.
A markup is identified by its language and its text in Markdown, which is also how the meatgrinder writes it.

The way back keeps the order of the script.
Every element that FormalAmpersand gives an origin, such as a relation, a rule, a purpose, a pattern, a concept definition and a classification, has a sort key in `FormalAmpersand.sortKey[Origin*SortKey]`:
a text of digits that sorts as text in the order of the places in the script, made of the rank of the file, the line and the column,
each written as the count of its digits followed by the digits, so that line 12 sorts after line 9.
Files rank by their paths, so that a key does not depend on the `CONTEXT` statements that the way back does not know.
`showP` writes the elements of a context and of a pattern in the order of these keys, across their kinds.
An Atlas that puts an element between two others gives it the origin `Atlas@<key>`, with a key strictly between theirs from `keyBetween` in `Ampersand.Input.ADL1.FilePos`;
no key ends in 0, so there is always room for another one, and no element is renumbered.
`REPRESENT`, `ROLE ... MAINTAINS`, `META` and `VIEW` have no sort key yet, and come after the ordered elements.
The round trip measure reports for every script whether its statements come back in the same order:
on 28 December 2026 that held for 137 of 253 scripts of the regression set that should compile, where it held for 77 before the sort keys.

## Why This Matters

The metamodel population enables RAP to store and analyze user scripts in a database. It enables the Atlas to display concepts, relations, and rules in an interface. It enables documentation generators to extract structured information from scripts. It enables prototype frameworks to configure interfaces and navigation. Without grinding, these tools cannot access the structure of your Ampersand script.

## Common Issues

When metamodel files contain syntax errors or ambiguous references, the compiler cannot load the metamodel. This prevents the grinding process from running. The error message "The relations defined in prototypecontext.adl are not in sync with the transformers" appears when the metamodel files fail to parse, even though the actual cause is a parser error rather than a sync problem.

If you add a relation to the metamodel ADL files but forget to add the corresponding transformer in Haskell, the build fails. The compiler reports which relations are missing transformers. If you add a transformer in Haskell but forget to declare the relation in the ADL files, the build fails. The compiler reports which transformers have no matching relation.

## For Contributors

When modifying the metamodel, add the relation declaration in the appropriate ADL file in `AmpersandData/`. Add the transformer in `src/Ampersand/FSpec/Transformers.hs`. Restore the new relation in `src/Ampersand/Input/FromMetaPopulation.hs`, so that the round trip keeps working. Compile with the appropriate recipe to verify the sync. Test the change by running `stack exec ampersand -- validate <test-file>`. The sync check runs automatically during builds that use the Prototype or RAP recipes.
