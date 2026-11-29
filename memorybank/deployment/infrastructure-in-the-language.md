# Should Ampersand specify the static infrastructure of an information system?

Research note, 29 November 2026, written at the request of Stef Joosten.
Status: proposal, nothing decided.

## The question

Since compiler v5.10.0 one script can describe a system of contexts, each with a database of its own,
and `ampersand deploy` generates a compose file with one container per database (DC-17, DC-21).
The migration of the RAMiCS 2024 article is the first case study: three applications, two databases that the migration context reads,
and an ingress that moves from one application to another while the scripts stay the same.

Stef asked three questions on 29 November 2026.

1. Ampersand wants to be independent of implementations, so the concept of a container does not belong in the language.
   That two contexts share a database does belong there, because it has semantic consequences.
   By default the interfaces for one role could be mapped on one container, which needs no change of the language.
   Other distributions, such as functionality that must always be deployed together, might need one.
   Are there more use cases, and do they justify an extension of the language?
2. For a distributed information system it can be useful to generate compose files or Helm charts from an architecture specification.
   Should that have syntax of its own, inside the language or outside it, and why?
3. How do others do this, which interests are at stake, and what do we propose?

The short answer: keep the language as it is, with `NAMED` as the one statement about infrastructure,
and put every other choice of deployment in a descriptor next to the script that the compiler checks against the model.
The sections below give the criterion, the measurements, the comparison with other approaches, and the options.

## A criterion

A fact about deployment belongs in the language if it changes which states of the data are admissible,
which application guards a rule, or what one transaction spans, and if it is the same in every environment.
A fact that varies per environment (development, test, production) is configuration.
A fact that follows from the script is derived by the compiler and written by nobody.

The criterion separates the cases that came up.

| Fact | Changes admissible states, guard or transaction? | Same in every environment? | Where it belongs |
| --- | --- | --- | --- |
| Two contexts share a database (`NAMED`) | yes: one transaction spans both, the tables are laid out as one context, one application guards the rules of both | yes | the language (exists since v5.12.0) |
| Which application guards a rule | yes | yes | derived from owner, `NAMED` and `wr` |
| The order of installation | no | yes | derived (`installOrder` in `system.json`) |
| Which interfaces one front-end offers | no, as long as every change goes to the back-end that guards the rules | no: development may run everything in one container | descriptor, with a derived default |
| Front-end and back-end must be deployed together | yes, if a front-end compiled from another version of the model talks to the back-end | yes | derived: one compilation is one release unit |
| Databases that read each other share a database server | yes: MariaDB joins across databases on one server only (DC-13, consideration 3) | yes | derived as a constraint, checked against the descriptor |
| Number of replicas, ports, host names, TLS, secrets, resources | no | no | configuration of the platform |
| Where the ingress points during a migration | no, for the semantics of each context; the article assumes it as a fact about traffic | no: it changes per phase while the scripts stay the same | operation of the deployment |

So the one statement about infrastructure that passes the criterion is the one that Ampersand already has.

## What exists today

`ampersand deploy` writes `system.json`, `compose.yaml`, a Dockerfile per application and `install.sh`.
For the migration of `demos/migration/kurk` that is one service per context (`migration`, `old`, `new`) on one MariaDB server,
and `system.json` lists per context its service, the variable with its database name, the contexts it reaches, and the order of installation.
Each image contains the back-end and the Angular front-end of one context; Apache serves both from one origin.

Three properties of the prototype framework matter for a split into front-end and back-end.

- The back-end already allows several containers of one application.
  `backend/bootstrap/framework.php` sets `session.use_strict_mode` to 0 with the comment
  "when deploying multiple containers for the same application, the user isn't redirected to the same container for subsequent requests",
  and the session is an atom in the database.
- The back-end writes files to `global.dataPath` (`/var/www/data`, for uploads), on the local disk of the container.
  Several containers need a shared volume or object storage for that.
- The front-end assumes the origin of its back-end.
  Issue #1686 lists the couplings at framework commit `0438d0a4`: a relative API path, a same-site session cookie, no CORS,
  and a bundle that is locked to one model by its checksum (see also prototype#450).
  On the current `main` (`a71be845`) three of them are still there:
  `backend-interceptor.ts:21` prepends the relative path `api/v1/`, `Session.php` sets the cookie with `SameSite=Lax`,
  and the only `Access-Control-Allow-Origin` header is that of the OpenAPI endpoint.
  The fourth I did not check again.

The framework also has a door (OK-32, since 3 November 2026): behind an identity service every request presents its roles,
by a header from a trusted proxy or by a signed token, and the session gets exactly those roles.
So the roles of a user can come from outside, which is what a front-end per role or per organisation needs.

## Two measurements

**A front-end as a context.**
The way without new syntax is to write a context that has interfaces only and includes the context whose data it shows.
I measured that with compiler v5.15.0 on a register with a role `Clerk` and a portal with two interfaces for a role `Citizen`
(scratch files, not kept).

- Without `NAMED` the portal compiles and `ampersand deploy` gives it a container of its own.
  It also gives it a database of its own.
  That database has no table for a concept or relation of the portal, which declares none,
  but it has the tables of `SESSION` and of `PrototypeContext`: the sessions, the menu, the roles and the descriptions of the interfaces.
  So the sessions of the citizens live in the database of the portal, and those of the clerks in the database of the register.
  The application of the portal checks the invariants of the register (DC-16),
  and its interface `Move` has update rights on `Register.address` (`interfaces.json`), which it writes through a view in the database of the register.
  Writing through an interface in an included context is what the migration script does as well (`new.r CRUD`);
  issue #1755 observed it, and issue #1719 and open point 4 of `DesignChoices.md` ask how it relates to the relation `wr` of the article on multi-contexts,
  which counts only `ENFORCE` and `CLASSIFY` as writing.
- With `CONTEXT Portal NAMED Register INCLUDES Register` the portal becomes the one application of the database `Register`,
  and the interfaces of the register are not generated (warning of DC-21).
  The clerk loses her screens.

So "a front-end is a context" works, at the price of a database for sessions and menus per front-end and a second application that guards the same rules,
and it does not combine with a shared database.
The cause is the rule "one database, one application" of DC-21.
Its reasons are of the framework: an installation drops the whole database, and the application compares the model hash of the database with its own.
Those reasons hold for a back-end; a front-end that installs nothing and talks to the back-end through its API is not subject to them.

**Interfaces per role in a production model.**
Stef proposes one container per role as the default.
I counted the roles of the interfaces in the output of compiler v5.15.0 for a production model of a government register
(the relation `ifcRoles` in `populations.json`).
The model has 49 interfaces and four human roles, besides `Anonymous`.
26 interfaces serve one role and 23 serve two to five roles;
per role the counts are 43, 25, 23 and 2, and 25 interfaces belong to exactly one human role.
With one front-end per role, 23 interfaces would be built into two or more front-ends.
That costs little at run time, because a front-end is static files,
but it shows that in this model a role does not mark a separate application: the roles overlap more than they divide.

## How others do it

The approaches fall into two groups: a description of the deployment next to the model, in a language or file of its own,
and annotations on the code that a build turns into manifests.

- **ArchiMate** separates the application layer (application components, interfaces, data objects) from the technology layer (nodes, system software, artifacts),
  and relates them by realisation and assignment.
  The application layer says what the system does; the technology layer says where it runs.
- **The C4 model and Structurizr** describe software systems and containers in a model,
  and deployment in separate deployment environments in which a `containerInstance` refers to a container of the model and sits in a `deploymentNode`
  ([language reference](https://docs.structurizr.com/dsl/language), [deployment groups](https://docs.structurizr.com/dsl/cookbook/deployment-groups/)).
  One container can be deployed in several environments, each placed differently.
- **Jolie**, a programming language for microservices, separates every program into a behaviour and a deployment part.
  The behaviour refers to ports abstractly, and the deployment part says how a port communicates and whether a service is embedded or reached remotely,
  so that a service can move out of process without a change of its behaviour
  ([Montesi et al., Service-oriented programming with Jolie](https://www.fabriziomontesi.com/files/mgz14.pdf), [Microservices: a Language-based Approach](https://arxiv.org/pdf/1704.08073)).
- **Service Weaver** (Google, 2023) lets a developer write one program of components and decides at deployment which components share a process;
  a call between components in one process is a method call, and between processes an RPC
  ([introduction](https://opensource.googleblog.com/2023/03/introducing-service-weaver-framework-for-writing-distributed-applications.html)).
  A copy of its README says that the project moved to maintenance mode on 5 December 2024; I did not reach the official page.
- **Ballerina** generates Docker and Kubernetes artefacts from a program.
  Articles from about 2018 describe annotations such as `@kubernetes:Deployment` in the source code;
  the current documentation generates the artefacts with `bal build --cloud=k8s` and takes overrides from a separate file, `Cloud.toml`
  ([containerized deployment](https://ballerina.io/learn/containerized-deployment/), [Cloud.toml reference](https://wso2.com/integration-platform/docs/reference/project/cloudtoml-reference)).
  I found no statement of the reason for that move.
- **.NET Aspire** describes the parts of a distributed application in an app host, and `aspire publish` generates compose files or Kubernetes manifests
  with placeholders for what each environment fills in; applying them is left to the platform's own tools
  ([deployment overview](https://learn.microsoft.com/dotnet/aspire/deployment/overview)).
  The community tool Aspirate turns the same manifest into Helm charts or Kustomize manifests.
- **TOSCA** (OASIS) is a standard language for topologies: node templates and relationship templates form a graph,
  with requirements and capabilities that an orchestrator matches ([TOSCA v2.0](https://docs.oasis-open.org/tosca/TOSCA/v2.0/TOSCA-v2.0.html)).
- **The twelve-factor app** requires a strict separation of configuration from code, where configuration is "everything that is likely to vary between deploys",
  and separates build, release and run ([config](https://12factor.net/config), [build, release, run](https://www.12factor.net/build-release-run)).
- **Database per service** is the pattern in which each service keeps its data private and others reach it through its API;
  a shared database gives ACID transactions across services at the price of coupling
  ([database per service](https://microservices.io/patterns/data/database-per-service), [shared database](https://microservices.io/patterns/data/shared-database.html)).
  `NAMED` is the choice between these two, made per pair of contexts, and that is why it has semantic consequences.

Two lessons follow.
First, every approach keeps the logical model free of physical placement and puts the placement in a separate part that refers to the model.
That part can be in the same language: a layer of ArchiMate, a deployment environment of Structurizr, the deployment part of a Jolie program.
Or it can be a file of its own: `Cloud.toml` of Ballerina, the configuration of Service Weaver, the published manifest of Aspire.
The approaches that generate deployments for several environments (Ballerina, Aspire, Service Weaver) keep what differs per environment in the file of its own.
Second, the descriptions that last (ArchiMate, TOSCA, twelve-factor) do not name a platform; the generators that name one (Aspire, Aspirate, Ballerina) are tools around the description.

## Interests

These are the interests that a choice has to weigh, with what serves each.

- **Independence of implementation.** A script describes concepts, relations, rules, interfaces and roles; that is what makes it reusable and provable.
  Nothing platform-specific in the script.
- **Semantic correctness.** Whatever changes the truth of a rule or the span of a transaction must be visible in the script, so that the compiler and the proofs can see it.
  That is the reason for `NAMED`.
- **Maintainability.** One source per fact: the compiler derives what follows from the script, so a compose file cannot drift from the model.
  The project's CLAUDE.md puts this first.
- **Operability.** Operators use compose, Helm, Kustomize or a platform of their own, and those change faster than Ampersand.
  A generator that Ampersand maintains for each of them is work that never ends; a manifest of facts that their tools read is not.
- **Scaling and availability.** Front-ends are static files and can be served anywhere; back-ends of one database can be replicated if their files are shared.
- **Security.** Which screens are reachable from the internet is a choice of exposure; who may do what stays the business of roles in the back-end and of the door.
  A front-end that leaves a screen out does not protect anything, because the API still serves it.
- **Ownership.** Contexts of different organisations, such as a register and a permit system, are deployed by different parties; the description of one must not dictate the other.

## Use cases

Each use case has its source; the ones without a source are marked as ideas.

1. **Migration** (RAMiCS 2024; `demos/migration`): three applications, one database server, an ingress that moves twice.
   Needs: derived installation order and database names (exists), and an ingress that operations switches (exists in the demonstrator, outside the script).
2. **Register and permits of two organisations** (guide `docs/guides/systems-of-contexts.md`): each context its own database and application.
   Needs: nothing new.
3. **A mobile app against a remote back-end** (issue #1686): the front-end separated from the back-end.
   Needs: the framework split (API base URL, CORS, a session carrier other than a same-site cookie).
4. **An application behind an identity service** (OK-32, OK-33; Werkplaats#132, the artefact map on a server): roles come from the request.
   Needs: nothing new in the language; a front-end per audience is a route behind the door.
5. **Several containers of one application** (comment in `framework.php`): replicas of a back-end.
   Needs: shared storage for `global.dataPath`; replicas are platform configuration.
6. **Interfaces of an included context** (issue #1755, open): an application offers the screens of what it includes.
   Needs: that change of the compiler; it removes the reason to write a front-end as a context.
7. Idea: **public screens apart from internal ones** — the production model above has a public role next to internal ones.
   Needs: a front-end per exposure zone, chosen in the descriptor, derived by default from `Anonymous` and public interfaces.
8. Idea (Stef): **functionality that must always be deployed together**.
   The part that has a semantic reason is version compatibility between a front-end and its back-end, and that follows from compiling them from one model.
   A further check that the compiler can make on any grouping: every role that maintains a rule reaches, in some front-end, an interface that changes a relation of that rule, so that its violations can be repaired.

None of these use cases needs a statement in the language beyond `NAMED`.
Use case 8 needs a check, which works on a descriptor as well as on syntax.

## Options

| | What it is | What it promises | What remains at the end | What it costs |
| --- | --- | --- | --- | --- |
| A | Status quo: one container with front-end and back-end per database | nothing new | use cases 3, 5 and 7 unsolved | nothing |
| B | Syntax in the script, such as `APPLICATION Desk FOR Clerk` or `INTERFACE … IN Desk` | groupings checked by the type checker, in one file | configuration in the script that differs per environment; parser, printer and QuickCheck generator grow together (CLAUDE.md); every platform concept that arrives later asks for more syntax | a language extension, its documentation and its proofs |
| B′ | A statement outside every `CONTEXT` block, where `NAMED` already stands, such as `CONTEXT Portal SERVES Citizen` | the same checks as B, in a separate part of the script as in Jolie or Structurizr; the contexts stay free of infrastructure | one grouping for every environment, so development and production share it; the same growth of parser, printer and generator as B | a smaller language extension than B |
| C | A deployment descriptor next to the script (for example `system.yaml`) that refers to contexts, roles and interfaces; the compiler checks it and writes the compose file from it | groupings and exposure per environment, one descriptor per environment; the script stays free of infrastructure | a second file to keep consistent, which the compiler checks | a schema for the descriptor, a check in `deploy`, documentation |
| D | A front-end written as a context that includes what it shows | no change of compiler or framework | an empty database per front-end, a second guard of the same rules, and no combination with `NAMED` (measured) | none now, confusion later |
| E | The compiler writes only a manifest of derived facts (`system.json`); operators write compose or Helm themselves or with their own tools | the least work for Ampersand; every platform possible | each project writes its own deployment, and nothing checks it against the model | extending `system.json` |

## Proposal

1. **Leave the language as it is.**
   `NAMED` is the statement about infrastructure that passes the criterion, and it states a semantic choice: one transaction, one table layout and one guard for the contexts on a database.
   No container, application or front-end in the script.
   Option B falls away, because the placement differs per environment and the semantics does not change with it.
   Option B′ is the strongest alternative, because it keeps the contexts clean and uses the place where `NAMED` already stands.
   It falls away for the same reason as B, but with less force: if a project's grouping of front-ends turns out to be the same in every environment,
   B′ can be added later without breaking a descriptor, because the descriptor would only override it.
2. **Read `NAMED` as one back-end, not one application.**
   The rule of DC-21, one application per database, has reasons in the installer and the model hash, which apply to the back-end.
   Once the framework separates front-end and back-end (#1686, phase 2), a database keeps one back-end, which may have replicas,
   and any number of front-ends talk to it.
   The sessions then live in the database of that back-end, as they do now for its own front-end, and a front-end needs no database at all.
   That removes the need for option D, and with #1755 a front-end can offer the screens of every context its back-end reaches.
3. **Extend `system.json` to a manifest of derived facts, and add a descriptor for the choices** (options E and C together).
   The manifest lists per back-end its contexts, its database, what it reads and writes, its roles and its interfaces per role, and the constraint that databases that read each other share a server.
   The descriptor groups interfaces or roles into front-ends, with one front-end for all interfaces as the default, and names an exposure per front-end.
   `ampersand deploy` checks the descriptor against the manifest: every name exists, every interface is in some front-end,
   and every role that maintains a rule reaches an interface that can repair it (use case 8).
   The descriptor is written per environment, as `Cloud.toml` is for Ballerina, so development can keep one front-end for everything.
4. **Keep generators outside the core of the language.**
   `ampersand deploy` keeps writing compose files, because development and the demonstrator need them.
   A Helm chart or Kustomize output comes from a template that reads the manifest and the descriptor, when a project asks for it,
   in the way that Aspirate reads the manifest of Aspire.
5. **Settle the open question about writing through interfaces before the manifest lists what a back-end writes.**
   An interface of an including context can change a relation of an included context, and the migration needs that (`new.r CRUD`).
   The relation `wr` of the article on multi-contexts counts only `ENFORCE` and `CLASSIFY`,
   and the rights per database of issue #1719 are derived from it.
   Open point 4 of `DesignChoices.md` (directly or through the API of the owner) is the same question;
   the manifest of proposal 3 needs its answer, because it lists what each back-end writes.

What this costs, roughly: the framework split of #1686 phase 2 (the largest part, in the framework repository),
shared storage for `global.dataPath`, a schema and a check for the descriptor in `ampersand deploy`, and documentation.
The language, the parser, the type checker and the proofs do not change.

## Related issues

- #1307 (namespaces) and #1509 (their semantics): the systems of contexts on which this note builds; prototype#114 (several databases) is solved by them.
- #1755 (interfaces of included contexts): removes the reason to write a front-end as a context.
- #1686 (front-end as a mobile app): its phase 2 is the framework split that proposal 2 needs.
- prototype#450 (the model checksum for pipelines): the release unit of use case 8, made visible to a pipeline.
- #1719 (rights per database) and open point 3 of `DesignChoices.md`: need the answer of proposal 5; a descriptor can hold a database user per back-end.
- prototype#495 (a signal over another database shows the last evaluation) and open point 2: unchanged by this proposal; front-ends do not evaluate rules.
- #1405 (does a deployment implement a schema): the manifest of proposal 3 is the description of a deployment against which that check can run.

## Decisions for Stef

1. Does the grouping of interfaces over front-ends stay out of the language (proposal 1)?
   **Decided on 29 November 2026: both A and B.**
   Stef: "Ik wil het in afzonderlijke bestanden kunnen onderbrengen, of in het script buiten elk CONTEXT-blok, naar believen. Ik wil per keer kunnen kiezen."
   So the choices of deployment are statements that stand outside every `CONTEXT` block, next to the inclusion statement with `NAMED`,
   and a script may hold them, or a file of their own may, at the choice of the author each time.
   This replaces proposal 1 and the descriptor of proposal 3 as written above: option B′ and option C become one mechanism.
   The contexts themselves stay free of infrastructure.
   **Decided on 29 November 2026, as a consequence:** the compiler does not distinguish the files.
   Stef: "Het script en het meegegeven bestand mogen dezelfde extensie hebben, bijvoorbeeld .adl. Van buiten kan de compiler ze dus niet onderscheiden.
   Als allebei iets zeggen over dezelfde front-end hangt het ervan af: als het strijdig is krijgt de gebruiker een foutmelding.
   Als het niet strijdig is implementeert de compiler het gewoon."
   So all statements about deployment that the compiled files contain are joined, and no file takes precedence.
   This is the rule that `NAMED` already follows: every inclusion statement that names the database of a context has to name the same one.
   An environment gets its own deployment by a file of its own that includes the script with `INCLUDE "main.adl"` and adds its statements;
   `ampersand deploy productie.adl` then compiles both, and no new option of the command is needed.
   **Decided on 29 November 2026:** statements contradict each other if together they do not lead to an architecture that can be built.
   Stef: "strijdig zijn feiten die niet leiden tot een bouwbare architectuur. Bijvoorbeeld als een context op twee verschillende database wordt afgebeeld."
   So the joined statements are an error exactly when no deployment exists that realises all of them,
   and every other combination is built, also when two statements give one thing two values that can both be realised.
   The compiler already refuses four combinations of `NAMED` for this reason (`docs/reference-material/syntax-of-ampersand.md`, section Databases):
   a context on two databases, a shared database without a context on it that includes the others,
   two databases that read each other, and a context that reads a shared database without including the context that installs it.
   Statements about front-ends add conditions of the same kind, such as that every interface of a front-end is served by one back-end that reaches the contexts its terms read.
   Some of these conditions come from what the prototype framework can build today rather than from the semantics,
   so the list of conditions belongs to the version of the compiler and the framework, and shrinks when the framework can build more.
   A combination that can be built but looks unintended, such as a role that maintains a rule without reaching an interface that can repair it, gets a warning.
2. Does `NAMED` mean one back-end with any number of front-ends (proposal 2)?
   **Decided on 29 November 2026:** a back-end has any number of front-ends, and a front-end has exactly one back-end.
   Stef: "Er is een goede reden voor één back-end per front-end, want dan kunnen we garanderen dat er één end-point is.
   Als de front-end meerdere contexten moet aandoen, dan moet dat in de INCLUDE structuur worden geregeld. [...]
   De interface met naam i wordt dus gekoppeld aan (de back-end van) Gnu, en i mag dus niet in een ander bestand aan Argh worden gekoppeld.
   Meerdere front-end applicaties per back-end is dus heel normaal."
   So an interface belongs to the back-end of the context that declares it.
   A front-end that shows data of several contexts gets a context of its own that includes them and declares its interfaces, as `Gnu` includes `Foo` and `Bar`.
   A statement that puts an interface in a front-end of another back-end is contradictory in the sense of decision 1, because no architecture realises it.
   This is the measured route "a front-end as a context", now as the intended way; its context has a back-end and a database for its sessions and menu.
   **Decided on 29 November 2026, for a shared database:** contexts that share a database with `NAMED` have one back-end together,
   and the interfaces of all of them connect to it, as front-ends of that one back-end.
   They stay separate contexts with disjoint name spaces: in `Gnu`, `r` and `foo.r` are two relations.
   Stef: "Ik bedoel A. We laten de naamruimtes disjunct om een reden, dus die moeten we dan niet op één hoop gooien."
   Only the back-end has two names, which point to the same back-end.
   A context that is a fragment of another one, with the same context name and no inclusion, is a different mechanism and remains one name space.
   **Decided on 29 November 2026:** `NAMED` names the back-end of a context, with its database, and keeps its word.
   Stef: "Ja, zo is het goed. Hij wijst inderdaad naar de back-end en niet naar de database."
   Without `NAMED` the back-end of a context carries the name of the context, so `CONTEXT Gnu NAMED Foo INCLUDES Foo` puts `Gnu` on the back-end of `Foo`.
   The reference (`docs/reference-material/syntax-of-ampersand.md`, section Databases), the guide and DC-21 say "database" where they mean this back-end;
   they are to be rewritten together with the change of the framework that lets one back-end have several front-ends.
3. Is a descriptor next to the script the place for deployment choices, with compose generated by the compiler and Helm by a template (proposals 3 and 4)?
   **Decided on 29 November 2026: A.** Stef: "Doe A."
   The place of the deployment choices was settled by decision 1: statements outside every `CONTEXT` block.
   `ampersand deploy` writes the compose file, as it does now, and a `system.json` extended with the front-ends, the back-ends and their interfaces.
   A Helm chart, or the output for another platform, comes from a template outside the compiler that reads that manifest,
   made when a project asks for it.
4. Does writing through an interface in an included context count as writing in the sense of `wr` (proposal 5, open point 4)?
   **Decided on 29 November 2026:** an interface may change a relation of an included context, as far as its CRUD rights allow.
   Stef: "Het scherm van Gnu ziet foo.wr en kan daar dus prima naartoe schrijven, als de INTERFACE hem tenminste de nodige rechten (crud) geeft."
   So `wr(k)` contains, besides `k` and the owners of the symbols that `k` enforces,
   the owners of the relations that an interface of `k` can create, update or delete.
   The compiler derives this from the CRUD rights of the interfaces, and the rights per database of issue #1719 follow from it.
   The definition of `wr` in the article on multi-contexts (equation `writes`) is to be widened accordingly;
   section 5.3 of the extended migration article already says so.

## Work that follows from the decisions

1. Framework (prototype repository): let one back-end have several front-ends, which is phase 2 of #1686
   (a configurable API base URL, CORS, a session carrier that works across origins),
   and keep `global.dataPath` on storage that replicas of a back-end share.
2. Compiler: statements about front-ends outside every `CONTEXT` block, in the script or in a file of their own, joined from all files;
   a check that refuses a combination that no architecture realises and warns about one that looks unintended;
   `system.json` extended with front-ends, back-ends and their interfaces.
   The syntax of these statements is still to be designed; parser, printer and QuickCheck generator change together.
3. Compiler: `wr` includes the owners of the relations that an interface can change, and the database rights of #1719 follow from `wr`.
4. Compiler: #1755, so that the back-end of a context offers the interfaces of the contexts on it.
5. Documentation: `NAMED` names the back-end of a context, in the reference, the guide and DC-21, together with item 1.
6. Article on multi-contexts: widen equation `writes` with the interfaces.

## Interfaces outside contexts (decided on 29 November 2026)

Stef decided in four steps that an interface no longer belongs to a context block, and that this breaking change of the syntax is worth it.

1. "De interfaces van een ingesloten context gaan we niet meer meenemen. Het migratie-artikel laat zien waarom.
   Daar willen we de interfaces van old niet in de migratie context hebben en de interfaces van new juist wel.
   Dan moeten we ze in de migratie context maar gewoon kopieren. Dan blijft de INCLUDE-semantiek in ieder geval eenvoudig en uitlegbaar
   en kunnen we het migratie-voorbeeld helemaal in Ampersand bouwen, zonder kunstgrepen."
   This reverses the direction of issue #1755.
2. "We moeten de INTERFACE definitie van Ampersand dan ook veranderen. Die komt voortaan ook buiten de context. Dat is dus breaking syntax, maar dat heb ik er voor over."
3. "Een nieuw statement zegt: INTERFACE i ON Gnu FOR Clerk", where `FROM` names the file in which the context stands:
   "In een bestand kunnen meerdere contexten staan, dus ligt het voor de hand om "ON Kurk" verplicht te maken en te eisen dat Kurk in dat bestand voorkomt."
4. "Ik wil de declaratie van de interface kunnen scheiden van het gebruik ervan." A use finds its declaration in the file in which the use stands, including the files that file brings in with `INCLUDE` (choice A).

The resulting syntax, outside every `CONTEXT` block:

```text
-- declaration: what an interface shows, without a context
INTERFACE newinterface : "_SESSION";V[SESSION*A] CRuD BOX<TABLE>
  [ "A" : I cRud, "B" : r CRUD ]

-- use: on which context it runs, and for whom
INTERFACE newinterface ON Kurk FROM "desired.adl" FOR User
```

- `ON` is required and names a context; `FROM` names the file in which that context stands, which has to contain it, and is left out when the context stands in the same file.
- The compiler checks a declaration for every use, with the names as the context after `ON` knows them; one declaration can thus run on several contexts that have such names.
- Two declarations with the same name in different files are different interfaces.
- An interface runs on the back-end of its context; on a database that contexts share with `NAMED`, that is the one back-end of the database.
  So the interfaces of all contexts on a shared database connect to one back-end, without interfaces travelling along an inclusion.
- A front-end follows the same form: `FRONTEND Portal ON Gnu FOR Citizen` (the AI agent's choice of form, to match the use of an interface).
