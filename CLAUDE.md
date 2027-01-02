# Ampersand — Project Instructions

Whenever you learn something new about this Ampersand working directory that will
help with future work here, update these instructions. Keep this file concise:
short, accurate conventions that are easy to miss.

## Tech stack & architecture

- **Language:** Haskell (GHC 9.6.6)
- **Build tool:** Stack (LTS 22.39) with Cabal
- **Extensions:** `NoImplicitPrelude`, `OverloadedStrings`
- **Key libraries:** `parsec`, `megaparsec`, `aeson`, `yaml`, `pandoc`, `xlsx`
- **Ecosystem:** Ampersand compiles ADL (Ampersand Definition Language) into a
  PHP/Angular framework backed by a MariaDB 12.3 database.

## Build & test workflow

**Always run `stack build` after changing code and before testing with
`stack exec ampersand`.** This is a hard requirement — without a build you test
stale code.

Standard cycle:

1. Change code
2. `stack build` (or `stack build --fast`)
3. `stack exec ampersand -- check <file.adl>`
4. Iterate

`stack test` builds the compiler before it runs the suite, so while a suite runs,
the compiler of that worktree is already built and another session can `check`
with it instead of waiting; `validate` waits (see Gotcha).
Stef on 7 October 2026: "Omdat de regressiesuite draait is de compiler daar al
beschikbaar. Dan hoef je niet te wachten tot de hele regressie klaar is."

## Common commands

- **Fast build:** `stack build --fast`
- **Run the regression suite:** `stack test`
  (or `nice -n 10 time stack test 2>&1 | tee test.log`)
- **Check a specific ADL file:** `stack exec ampersand -- check <path/to/file.adl>`
- **CLI help:** `stack exec ampersand -- --help`
- **Lint:** `hlint src/`
- **Generate docs:** `stack haddock`

## Test infrastructure

- The regression test set is in `testing/`.
- `stack test` also runs a QuickCheck roundtrip: it generates parse trees
  (`src/Ampersand/Test/Parser/ArbitraryTree.hs`), prints them
  (`src/Ampersand/ADL1/PrettyPrinters.hs`) and parses them again
  (`src/Ampersand/Test/Parser/QuickChecks.hs`).
  A change of the syntax therefore changes the parser, the prettyprinter and the
  generator together, or the new syntax stays untested.
  On 20 October 2026 Stef wrote, after `NAMED` had been added to the parser only:
  "Je bent vergeten de quickcheck op de syntax in de regressietest aan te passen.
  Zie het nieuwe issue van Han." (issue #1736).
- `stack test` also runs the round trip over FormalAmpersand: it grinds the scripts in
  `testing/Travis/testcases/FormalAmpersandRoundtrip/` into a meta-population,
  restores a script from it (`src/Ampersand/Input/FromMetaPopulation.hs`)
  and compares the two; everything comes back except the atoms.
  The round trip is the test of the meatgrinder, so a change of the metamodel
  also changes `FromMetaPopulation.hs`
  (`docs/reference-material/metamodel-and-meatgrinder.md`).
  On 30 November 2026 a session that searched for the round trip found nothing;
  Stef: "Het verrast me dat je daar niets van hebt teruggevonden."
- `stack test` grinds a beginner's script with FormalAmpersand (`--build-recipe Grind`, as RAP does)
  and fails on any warning (`src/Ampersand/Test/FormalAmpersand/WarningsTest.hs`),
  because RAP shows every warning about FormalAmpersand to a user who never wrote that rule (issue #1814).
  A new rule in FormalAmpersand, or a new kind of warning, must keep that script free of warnings.
  `ampersand check --build-recipe Grind <script>` shows the warnings RAP shows.

## Debugging & development

- **Type holes:** Put `_` in the code to have GHC infer the expected type.
- **Debug.Trace:** Use for runtime debugging output.
- **HLS:** Use the Haskell Language Server in VS Code for real-time error checking.

## Release notes are enforced on pull requests

Every pull request that changes a file **outside `docs/`** must add an entry to
`ReleaseNotes.md`, or the CI check **"Check release notes / changelog"**
(the `dangoslen/changelog-enforcer` action) fails. Add a bullet under an
`## Unreleased` section at the top of `ReleaseNotes.md`.

A fix that a session releases on its own has its release in the pull request of the fix:
the version in `package.yaml` and `ampersand.cabal`,
and the heading `## vX.Y.Z (date)` above its bullet instead of `## Unreleased`.
No workflow asks for a separate release pull request: the changelog enforcer wants
a change of `ReleaseNotes.md` under any heading, and `release.yml` starts on
`gh release create`, which follows the merge either way.
Before the push that sets the version, `git fetch --tags` and `gh release list --limit 5` show
whether the version number is still free; after `gh pr merge --auto` GitHub merges on its own.
A release that bundles pull requests that are already merged keeps a pull request of its own.
On 26 December 2026 the fix of #1814 went to `main` as PR #1815 and its release as PR #1816.
The release commit changed three lines, the version twice and the heading,
and its required checks ran for 57m5s on Linux and 1h4m13s on Windows.
Stef on 27 December 2026: "Waarom deed je deze fix met twee PR's?
Kan een fix zoals deze ook met één pull request gedaan worden?
Moet je workflow daarvoor iets worden aangepast?
Kan dat zonder de bruikbaarheid van die workflow aan te tasten?"

Pull requests that touch **only** `docs/**` are exempt — that workflow sets
`paths-ignore: docs/**` — so pure documentation changes need no ReleaseNotes entry.

## Branching & merging

- The **`documentation`** branch is merged **directly** (fast-forward / direct
  merge) — **no pull request**. Other branches (notably `main`) go through a PR.
- `main` requires no review (since 30 October 2026) and the repository has
  auto-merge on. After `gh pr create`, run `gh pr merge <nr> --auto --merge`;
  GitHub merges when the six required checks are green and every review
  conversation is resolved. `--admin` is never used.
- The required build jobs (`ci2.yml`, `codeQuality.yml`) sit behind the job
  `changes`, which runs them only when a build input changed since the
  merge-base with `main`; a skipped job counts as passed. A PR whose head
  commit predates that job (before PR #1752) and changed only text has no
  checks on its head and needs a new push, such as a merge of `main`.
- The required checks of a pull request that changes a build input take about an hour:
  for PR #1816 on 26 December 2026 "Build and test on Linux" took 57m5s
  and "Build and test on Windows" 1h4m13s.
  A wait for such a pull request is one background command with a time limit above that hour,
  which ends with a message when the limit passes.
  That day a session waited in the foreground with a limit of 560 seconds:
  five calls in a row ended with exit 1 and "PR 1816 still open after 560s",
  and the sixth saw the merge.
- A job chooses its runner with `runs-on: ${{ vars.UBUNTU_RUNNER || 'ubuntu-latest' }}`
  (or `vars.WINDOWS_RUNNER`), and the name of a required check holds no runner
  version ("Build and test on Linux", "Build and test on Windows").
  A new runner version is then a change of the repository variable, and the
  protection rule of `main` keeps naming checks that run.
  Stef asked for this on 21 October 2026, after a required check named after
  `ubuntu-22.04` blocked the pipeline while nothing ran on that version any more:
  "Kan je zoiets niet met een variabele regelen, zodat het altijd en overal
  correct blijft draaien?" (PR #1740).
- The branch **`incremental-evaluation`** does not go to `main` for now.
  A branch for its work starts from `incremental-evaluation`, not from `main`,
  and is merged into it and pushed without a pull request.
  A request to merge or release something that sits on that branch concerns
  only the part outside the incremental evaluation.
  Stef corrected this three times: on 6 October 2026 PR #1703 had brought it
  into `main` "per ongeluk ... terwijl incremental-evaluation daar nog niet klaar
  voor is" (reverted with #1713); the same day "op incremental-evaluation doen we
  niet aan PR's. Daar mergen en pushen we gewoon. Weet je nog?"; and on
  8 October "ik bedoel alleen de EXCEPT wijziging, NIET de incrementele evaluatie!".
- A push to `main` or `documentation` that changes `docs/**` automatically
  rebuilds the site: `.github/workflows/triggerDocsUpdate.yml` dispatches the
  `DeployToPages` workflow in the `AmpersandTarski.github.io` repo. No manual
  deploy and no PR are needed to publish docs.
- The site build runs Docusaurus with `onBrokenLinks: 'throw'` on case-sensitive
  Linux, so a link whose casing differs from the target file (fine on macOS)
  breaks the build. Keep doc filenames and links lowercase.

## Which repository does the work

A change lands in the repository it changes, made by a session in that repository:
the compiler here, the prototype framework in its own repository, and a project
that uses Ampersand, such as FC5, in the project.
A finding here that asks for work elsewhere goes there as an issue or as a
task file for the session of that repository.
Stef on 30 October 2026: "Dingen die de Ampersand-compiler veranderen moet de
Ampersand-repo doen. Dingen die FC5 wijzigen moet een agent daar doen. Dingen die
het prototype-framework raken moet die repo daar doen", and later that day
"Nee, het FC5-werk doen we bij FC5."

A fix of a compiler bug includes a search of the prototype framework for code that compensates
for that bug; such a compensation is reverted along with the fix, by the framework's session.
Stef on 15 December 2026, after the fix of the DATETIME truncation (#1809):
"Let speciaal op eventuele compensatie van de fout die je zojuist hersteld hebt.
Het zou best kunnen dat het Framework daarin heeft geprobeerd jouw fout te compenseren.
Dat moet dan teruggedraaid worden."
That time the framework compensated nothing, and its own two errors went into prototype#602.

## Documentation

- Text that is published from this repository (documentation, issues, release
  notes) describes a client's register instead of naming it; a project name such as FC5 may stay.
  Stef on 28 October 2026, about issue #1744: "Noem het maar 'een landelijk geldend
  register van de Rijksoverheid'. Je mag het project en de context gerust FC5
  blijven noemen, want die naam zegt een buitenstaander niets."
  An article and the landing page may name the client's agency: on 4 November 2026 Stef wrote
  "de NVWA mag in het artikel bij naam genoemd worden",
  and `docs/landingpage/1-interested-visitor.md` has named it since August 2026.
  An issue that reports a finding from a client's project is anonymised:
  it names neither the agency nor the files of that project, and it keeps the numbers and the mechanism.
  On 22 November 2026 the auto mode classifier refused `gh issue create` for a text
  that named the agency and the rules of the client's project,
  and gave "[Sensitive Information Leakage]" as its reason.
  The session asked "hoe wil je het issue geplaatst hebben?",
  with A "Zoals de tekst nu is, met de NVWA en de regelnamen van FC5"
  and B "Geanonimiseerd: 'een register van exporteisen', zonder de bestandsnamen van FC5,
  met de getallen en het mechanisme ongewijzigd"; on 25 November Stef answered "B."
- The documentation site (Docusaurus) is assembled from the `docs/` folders of
  several repositories. Ampersand's docs are published from the **`documentation`**
  branch, not `main`.
  A task that updates the documentation therefore starts from `origin/documentation`,
  not from the branch the checkout happens to be on.
  On 30 November 2026 a session planned a documentation update for v6.0.2 from the branch
  `migration-plan`; Stef: "Sorry, niet migration-plan maar origin/documentation uiteraard."
- Internal or work-in-progress notes must not be published. Put them under a
  `_`-prefixed path (e.g. `docs/_notes/`); Docusaurus excludes `_`-prefixed files by
  default. Long-lived developer notes live in `memorybank/`.
- `scripts/check-docs-sidebar.js` (run in CI) fails on duplicate sidebar ids, broken
  sidebar references, and scratch notes in the published tree. Run it before pushing
  documentation changes.
- `scripts/check-docs-links.js` (run in CI) fails on broken **intra-repo** doc links —
  including links to a `README`/`index` without `.md` (those map to the folder route,
  not `/README`) and casing mismatches. It deliberately skips cross-repo links
  (`../../prototype/...`, `../../../rap/...`) and external links to avoid false
  positives, so a green run never blocks a good PR. Link cross-repo and README targets
  with the `.md` extension so Docusaurus resolves them to the right route.
- Broken links on the published site, cross-repo and external ones included, are measured
  by the link tester `scripts/check-links.py` of the repository `AmpersandTarski.github.io`
  (PR #15 there, merged on 4 December 2026), which reports every broken link with its source.
  A session that repairs the site runs it before and after, instead of searching link by link.
  Stef on 4 December 2026, while a session repaired the site: "Misschien is het handig om een
  broken-links-tester te schrijven. Of heb je die al? Gewoon een programmaatje wat alle links
  ophaalt uit broncode dan wel een website, en die daarna met curl toetst of hij gebroken is,
  en alle broken links overzichtelijk rapporteert met bronvermelding, zodat je geen tokens
  hoeft te verspillen aan dat soort onderzoek".
- `scripts/check-docs-examples.js` (run in CI on the branch `documentation`) compiles
  every code block that starts with `CONTEXT` with the released compiler image.
  Blocks that include each other get `title="<file>.adl"` in the fence; a fragment or
  a grammar rule gets `no-check`. Run it before pushing documentation changes.

## Language design

The language forbids only what must be forbidden.
A restriction in the typechecker or the parser has a reason that a comment,
the documentation or a design choice records; a restriction whose reason has
gone is lifted rather than worked around.
Stef on 10 October 2026, finding that `Document /\ Claim` was refused while
both specialise `Artefact`: "Een ontwerpprincipe van de Ampersand-taal is: alleen
dingen verbieden als het moet. Een nutteloos verbod heffen we op en daarom wil
ik weten wat het nut van dit verbod is." (issue #1716).

The same holds for the prelude and the runtime: they add no constraint that the compiler
already guarantees or that a process rule is meant to repair.
On 30 December 2026 a proposal put `TOT` on a relation of the prelude that routes a violation to an actor;
Stef: "Die TOT hoort niet in de prelude. De compiler is ervoor verantwoordelijk dat elke overtreding
bij een actor ligt. In dat geval zal de controle op TOT nooit afgaan en is TOT hier overbodig.
Maar het kan ook dat de software op runtime moet garanderen dat er een actor is.
Dat kan dus ook met een procesregel zijn. In dat geval is TOT zelfs schadelijk,
want hij blokkeert al voordat die procesregel iets kan doen."
On 31 December he added: "Ik wil dat er geen extra resticties bijkomen."

A script uses what the language and the framework offer before it imitates it.
Changes that belong together, such as a new atom and the pairs a rule demands of it,
go through a `TRANSACTIONAL INTERFACE`
(`docs/reference-material/interfaces.md#transactional-interfaces`),
whose standard screen has Save and Cancel.
Stef on 10 October 2026, about an extra "add" button in a demonstration:
"Je hebt geprobeerd een transactie te 'faken' door met die 'add'-knop te werken.
Maar je hebt in Ampersand gewoon een TRANSACTIONAL INTERFACE. Gebruik die".

A language extension adds no keyword for what a term in the existing operators expresses.
On 10 December 2026, choosing between two proposals for the work baskets of `ACTOR`,
Stef took the one without a new exclusion: "B. De uitsluiting kan je immers met de - operator bouwen."
The language therefore has no `EXCEPT` after `TO`; an interface on a basket uses the difference operator
(item 6 of the actor choices in `memorybank/multi-context/DesignChoices.md`).

A language extension adds no implicit name that the typechecker cannot give a signature.
A predefined relation has a signature like any declared relation, such as `causer[Violation*Actor]`;
what has no single signature, such as the source and target of a violation of any rule,
becomes syntax, as `SRC` and `TGT` already are in a `VIEW` and a `VIOLATION` statement.
On 16 December 2026 a proposal had the relations `src` and `tgt` and a built-in concept `VIOLATION`;
Stef: "Wat is hun signatuur? (Hoe ga je bijvoorbeeld om met `"Request" : src` in een INTERFACE definitie?)",
then "Ik heb moeite met het concept `VIOLATION OF approved`. Dat breekt wel erg veel.
We hebben dan alsnog "magische" relaties zoals src en tgt nodig.
Ik heb ook moeite met een ingebouwd concept VIOLATION, omdat de magie dan nog groter wordt."
He proposed syntax for product types instead, so that a script declares such a concept before it uses it.
A product type has any number of relations, not only two.
Stef on 27 December 2026: "Ik wil dat je n-aire producttypes ontwerpt, dus voor een willekeurig aantal relaties."

A built-in concept is spelled like any concept, with one capital, and a keyword in capitals:
the keyword `ACTOR` introduces the concept `Actor`, as in `causer[Violation*Actor]`
(`src/Ampersand/FSpec/ToFSpec/ViolationAtoms.hs`).
Stef on 30 December 2026, after a proposal had named the concept `ACTOR`:
"Ik wil dat het concept ACTOR overal Actor gaat heten, volgens de spellingsconventie voor concepten.
Het keyword ACTOR moet in hoofdletters blijven, volgens de spellingsconventie voor keywords."

A language extension changes nothing for a script that does not use it.
Stef on 11 December 2026, about `ACTOR`: "Een script dat geen actoren specificeert moet draaien als vanouds.
Elke gebruiker ziet alles. Maar een script dat een actor in een bepaalde rol definieert
moet zich op de nieuwe manier gedragen."

A change of the language is documented for its users before it is built:
a guide with worked examples and the reference material, both on the branch `documentation`.
Writing that documentation can change the design while a change costs no code yet.
Stef on 10 December 2026, after a proposal for `ACTOR`: "Schrijf eerst de documentatie voor gebruikers,
voor studenten en zowel in de guides als in het reference material. Het kan zijn dat het schrijven van
deze documentatie nog nieuwe inzichten oplevert, die nuttig kunnen zijn voordat je gaat bouwen.
Zorg ook voor goede en begrijpelijke voorbeelden, vooral in de guides."
FormalAmpersand (`AmpersandData/FormalAmpersand/`) is the formal specification of the language,
so a change of the language is built there too before the compiler follows.
Stef on 30 December 2026, about the proposal for product types:
"Ik wil dat je dit voorstel eerst bouwt in FormalAmpersand en in de documentatie,
want daar kunnen nog wijzigingen uit voortkomen.
FormalAmpersand is hier de formele specificatie van de Ampersand-taal, dus die moet kloppen met het voorstel."

A change of the syntax that breaks existing scripts comes with a script that rewrites them,
such as `scripts/interfaces-outside-contexts.py` for v6.0.0,
and that script runs on every Ampersand file of this repository, `memorybank/` included.
For v6.0.0 it rewrote 360 interfaces in 139 scripts (commit 9059d9037),
and a second commit (a714573e4) still had to rewrite two scripts in `memorybank/`.
The scripts inside the documentation count as Ampersand files too: the example scripts in
`docs/exercises.md` and `docs/guides/installing-ampersand.md` are rewritten and compiled
along with `testing/Travis/testcases/Misc/Hello.adl`.
The rewrite for v6.0.0 left both Markdown examples uncompilable until commit 06b36171b on
3 December 2026, after Stef wrote: "Vervang ook de syntax in de voorbeeldscripts in
exercises.md en installing-ampersand.md en het Hello World-script."
Asked to convert the Ampersand files elsewhere on the disk, a session leaves a project
that is pinned to a compiler version as it is, and converts a project that is not pinned
or that follows `latest`; a worktree of the compiler on an older branch may be removed.
Stef on 29 November 2026, after "Ik zie anders dat er in een heleboel bestanden nog
INTERFACEs binnen de CONTEXT zitten": "Projecten die gepind staan op een specifieke versie
van de compiler wil je laten staan. Projecten die niet gepind staan, dan wel op latest staan,
wil je natuurlijk wel omzetten. De werkkopien van de compiler op oudere takken mag je
opruimen. Die staan toch veilig in git."

## Performance claims

A change whose motive is performance is measured before it is built, and the
measurement tries to refute the claim: the claims are registered first, then an
experiment at several sizes looks for the case where they fail.
`memorybank/derived-views/experiment/` (`preregistration.md`, `results.md`) is an example.
Stef on 21 October 2026: "Doe dat wel met proeven vooraf. Ik wil zeker weten dat
het de performancewinst oplevert die het belooft." On 29 October: "De kwantitatieve
metingen zijn ad-hoc en zeggen dus niet zoveel. Ik zou graag een experiment zien
waarin we met kwantitatieve metingen proberen de kwalitatieve claims tegen te
spreken. Als dat mislukt, is dat veel overtuigender."

## Proof track

Machine-checked proofs are part of the deliverable, not an afterthought.

- `proofs/` holds the proof sessions (Isabelle/HOL today; **prefer Lean 4 with
  mathlib for new formalisations**). `docs/proofs/README.md` is the published
  register: claims `PRF-n` and trails `TRAIL-n`, with statuses
  `machine-checked` / `paper proof` / `stated` / `in progress`.
- Identifiers are permanent — never renumber, never reuse; check the git
  history before assigning a number.
- A new or changed proof session gets its register row **in the same change**.
  `scripts/check-proof-track.js` (CI workflow "Documentation hygiene") enforces
  the register's consistency; run it before pushing.
- Ordinary documentation pages refer to a claim only via the fixed one-liner
  `*Proof track: [PRF-n — <claim>](../proofs/README.md#prf-n).*` — no formal
  notation or proof sketches outside `docs/proofs/`.
- Claim `machine-checked` only after observing the build yourself
  (`isabelle build -D proofs/<session>`, or `lake build` for Lean). One
  `isabelle build` at a time — concurrent builds corrupt the shared heap
  database.
- **Planning discipline:** a task that changes semantics-bearing code — the
  rewrite laws in `NormalForms.hs`, the delta calculus, the SQL generation of
  terms, the typology/affected-conjunct logic — includes a proof obligation:
  state the claim in the register (status `stated`) as part of the task, and
  plan the proof. The claim precedes the proof; the proof precedes the
  confidence.

## Data migration

The method of *Data Migration under a Changing Schema in Ampersand*
(Joosten and Joosten, RAMiCS 2024) is the specification of every migration:
the guide `docs/guides/systems-of-contexts.md`, the demonstration in
`demos/migration/` and the compiler follow it.
The migration context includes the existing and the desired system, so every
invariant of the desired system holds in the migration system.
A new rule that the existing data violates is relaxed in the migration script
with steps 3 to 5 of the article: a role maintains the rule, a relation registers
every atom that satisfies it, and a blocking invariant keeps such an atom to the
rule, so a repaired violation cannot return.
The script of the desired system and the prototype framework contain nothing
that serves the migration.
A design that the article does not contain, such as a preprocessor flag, a
plain process rule, or knowledge of the migration in the framework, is the signal
to read the article again before building.
Stef corrected this six times in three sessions in October 2026:
on the 7th "Ik begrijp niet waarom de preprocessorvariabele Migrating nodig is.
Die komt in het artikel niet voor", "De nieuwe invariant van het gewenste systeem
geldt tijdens de migratie nog niet. Dat moet wel het geval zijn", and "Het markeren
van een invariant met een compiler directive (--#IFNOT Migrating) vind ik niet goed";
on the 13th "ik wil niet dat het prototype framework te veel weet van de semantiek
van de back-end"; on the 16th "Als je het artikel goed leest, zie je dat het niet
zomaar een procesregel is" and "Oei, dan zijn de demo-scripts niet gebouwd zoals
het artikel voorschrijft."

An included context keeps its own rules, and the including context checks only its own.
The migration context sees everything in `old` and `new`, takes over no rule of either,
and writes only in `new`; an interface may rely on the invariants of the contexts it includes.
The article does not say which application does that work:
`old` may run as a service of its own or share the database and the application of the migration context.
Stef on 28 November 2026: "Zeg je nu dat het migratiesysteem de regels van old nog een keer
extra berekent? Dat is niet de bedoeling. Zie het artikel.", then "De insluitende context
(migratie) doet alleen zijn eigen regels. ... Dus er worden helemaal geen regels overgenomen",
and "Een interface mag ook rekenen op de invarianten van de contexten die hij importeert".

Only the violations that old data cause of an invariant of the desired system decrease during a migration;
the migration system tolerates them for a while, and every other violation may grow.
Stef on 28 November 2026: "Eis 3 gaat alleen over overtredingen door oude gegevens van invarianten
in het nieuwe systeem. ... Die, en alleen die overtredingen nemen in de loop van de tijd af.
Lees het artikel erop na. Alle andere overtredingen mogen gerust toenemen in aantal.
Je moet wel goed lezen!"

The migration compiles the old script with the compiler of today and assumes that it generates the
tables of the production database; the old compiler only serves to detect when that assumption fails.
Stef on 26 November 2026: "Het artikel houdt geen rekening met verschillende compilers. ...
Nu gaan we uit van de aanname dat de compiler precies dezelfde tabellen genereert en proberen
we alleen te detecteren of die aanname klopt. Meer niet."

## Gotcha

- The `.gitignore` pattern `*GitHub*` accidentally matches `.github/`, so adding a
  **new** workflow file requires `git add -f`.
- The `.gitignore` patterns `*.py` and `*.json` ignore every Python script and JSON
  file, also a measurement script or data file under `memorybank/` that a note
  refers to; add such a file with `git add -f`.
- `ampersand validate` and `ampersand incremental-bench --sql` write their PHP
  helper to a **fixed** temp path (`$TMPDIR/tmpPhpQueryOfAmpersand.php`, see
  `executePHPStr` in `src/Ampersand/Prototype/PHP.hs`) and use a temp database
  named after the context. Two concurrent runs (e.g. an interactive
  `ampersand validate` next to a running `stack test`) clobber each other's
  script and fail spuriously with exit 60 or a "Parse error on php result"
  fatal (exit 2). Serialize them: never run either while the regression suite
  is running; `scripts/test-local.sh` serializes suite runs between terminals
  with the lock directory `/tmp/ampersand-regression-db.lock`, and a manual
  run should take that lock too (`mkdir` it, run, `rmdir` it). An interrupted
  harness leaves its temp database behind; drop it before the next run.
