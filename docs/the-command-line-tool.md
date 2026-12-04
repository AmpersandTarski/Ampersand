---
description: >-
  If you want to check your script, generate documentation, generate prototypes
  or use any other feature of Ampersand, you need to run the Ampersand compiler.
  This page tells you how.
---

# Running the Ampersand compiler (CLI)

## Purpose

In many situations, you can avoid running the Ampersand compiler from the command line. For instance, by compiling and running your script in a Docker container, as [Deploying your prototype](./guides/deploying-your-prototype.md) describes. However, in situations that you run Ampersand from the command line, this page is the place to be.

## Prerequisites

We assume you have `docker` running on your computer and that you are connected to the internet. In that case you don't have to install anything.

## Command

The following is the base command on Linux (works for bash as well as zsh)

```bash
docker run -it -v $(pwd):/scripts ampersandtarski/ampersand
```

On Windows the way to refer to the current directory depends on your shell. In PowerShell:

```powershell
docker run -it -v ${PWD}:/scripts ampersandtarski/ampersand
```

In the classic Command Prompt (`cmd.exe`):

```
docker run -it -v %cd%:/scripts ampersandtarski/ampersand
```

This runs the Ampersand compiler (from your command prompt). The first time you do this, docker will take some time to download the images it needs.

## Synopsis

```bash
docker run -it -v "$(pwd)":/scripts ampersandtarski/ampersand COMMAND [OPTIONS] FILE
```

In the sequel we will use `ampersand` as an alias for `docker run -it -v "$(pwd)":/scripts ampersandtarski/ampersand`

## Description

The command `ampersand` takes a file as input. It must contain a valid ampersand script, i.e. a script that complies to the [syntax](./reference-material/how-to-read-syntax-statements) and semantics of ampersand. The compiler will not generate any output unless the script is valid.

## Examples

```bash
ampersand documentation --format docx --verbose Hawaii.adl  # generates a specification document for Hawaii.adl
ampersand check Delivery.adl                                # just check Delivery.adl for errors
ampersand proto --proto-dir "D:\htdocs\CvM\" Contracts.adl  # generate a prototype from Contracts.adl and write the application to the specified directory.
ampersand --help
ampersand --help --verbose
ampersand --version
```

## Help!

The help system of the command line interface shows help specific for the command you give. If you run `ampersand --help`, you wil get a list of all possible commands with their description. You can get help for each of these commands by asking for it. e.g. `ampersand documentation --help`.

## Bugs

We are happy to receive [bug reports at AmpersandTarski](https://github.com/AmpersandTarski/ampersand/issues) . However, please try to help us by first checking that it has not been reported already. You can do so by searching the issues. When in doubt however, don't hesitate to [create a new issue](https://github.com/AmpersandTarski/ampersand/issues).

## Exit status

In case the Ampersand compiler is called by software and fails, it is useful to have an exit code to give some information about the nature of the failure. The Ampersand compiler [produces the following exit codes](https://github.com/AmpersandTarski/Ampersand/blob/main/src/Ampersand/Basics/Exit.hs):

| Code | Name | Meaning                                                                           |
| --| --| -----------------------------------------------------------------------|
| 0  | Success  | Compilation has terminated without failures                                       |
| 2  | Fatal  | This is a software error in the Ampersand compiler, that should never have occured in operational use. Please [report an issue](https://github.com/AmpersandTarski/ampersand/issues). |
| 10 | Invalid  | The script is not valid and the compiler has produced error messages to help you diagnose your mistake(s).  |
| 20 | Inconsistent | The population would violate invariants. The compiler cannot generate a violation-free database.  |
| 30 | Invalid SQL  | An SQL query gives other results than the semantics of Ampersand prescribes. This should never occur, so please [report an issue](https://github.com/AmpersandTarski/ampersand/issues). |
| 50 | Ampersand violations | There are sanity checks on your script that have produced violations, so the compiler will not generate an application. |
| 60 | Composer | The installation of Composer failed, so the front-end application will not work. This is most likely a configuration error. |
| 70 | Wrong arguments  | The command-line arguments by which the compiler was called contain errors. Inspect the compiler output for a diagnosis.  |
| 80 | Back-end | The compiler failed to install the prototype framework. This is most likely a configuration error.  |


## Commands

Ampersand provides several commands for different purposes. Each command processes your Ampersand script in a different way.

### check

Validates your script for syntax and type errors without generating any output.

```bash
ampersand check MyModel.adl
```

This command:
- Parses your script
- Checks for syntax errors
- Performs type checking
- Reports any errors found

Use this command for quick validation during development.

### validate

Compares the results of rule evaluation in Haskell and SQL to test the correctness of the Ampersand compiler's SQL generation.

```bash
ampersand validate MyModel.adl
```

This command:
- Compiles your script as a prototype (loads PrototypeContext)
- Creates a temporary database
- Evaluates all expressions in both Haskell and SQL
- Reports mismatches between Haskell and SQL results

**Requirements:**
- PHP command-line with MySQL support must be installed
- The script must compile without errors

**When to use:**
- Testing the Ampersand compiler itself
- Debugging SQL generation issues
- Verifying that database queries match the formal semantics

Note: This command is for compiler development and debugging, not for normal use.

### proto

Generates a working prototype application from your script.

```bash
ampersand proto --proto-dir /var/www/myapp MyModel.adl
ampersand proto --production MyModel.adl   # build for a production deployment
```

Use `--production` to build for a production deployment: developer interfaces are hidden and
the OpenAPI description (`openapi.json`) is not generated, so the prototype publishes no API
docs. A development build (the default) does both. `--[no-]openapi` overrides whether the
spec is generated. The build target is passed to the framework as `global.productionEnv`,
which keeps generation and publication consistent. See the prototype documentation and
[Generating an OpenAPI description](the-tools-we-use/openapi-generation.md) for details.

`--derived-views` generates every derived relation (`ENFORCE r := term`) as a database view
on the SQL of its term, instead of a table that the ExecEngine maintains. A relation named
in `--materialize` (repeat the option, or separate names with commas) stays a stored table;
the compiler's report per derived relation says whether the database merges a view into the
queries that read it or computes it in full at every use, and how many rules read it, which
is what the choice turns on.
See [Derived relations as views](reference-material/syntax-of-ampersand.md#derived-relations-as-views)
for what becomes a view, what stays stored, and what a prototype framework needs for it.

`--foreign-keys` adds the constraints that a database enforces by itself to `database.sql`:
a `FOREIGN KEY` from every column that holds an atom to the key column of the table of its
concept, and a `UNIQUE` constraint on every column that holds the unique side of a relation
(`INJ`, and `UNI` where the relation is stored on its target side), both after all tables.
A bulk load that writes rows in its own order must run with `SET FOREIGN_KEY_CHECKS=0` and
switch the checks on again afterwards. The conjunct of a multiplicity that such a `UNIQUE`
enforces gets the cost profile `structural` in `conjuncts.json`.

`--schema-views` adds the named external schema to `database.sql`: one view per conjunct
(`conj_<id>`, the id of `conjuncts.json`, selecting the violations) and one view per interface
field (`ifc_<interface>_<field>`, along the path of the field, with the names escaped as the
REST API escapes them, selecting the pairs of the field's term). The JSON files keep their
queries; the views make the same queries visible to the database, to `EXPLAIN`, to a report
and to another front end.

### deploy

```bash
ampersand deploy main.adl --output-dir deploy
```

Generates what is needed to run a [system of contexts](./reference-material/syntax-of-ampersand.md#systems-of-contexts), in which every database has a back-end of its own, with any number of front-ends:

- `compose.yaml` with one MariaDB server, one service per back-end, and one service per front-end;
- `<service>/Dockerfile`, which builds the back-end of one database on the prototype framework, or a front-end;
- `<frontend>/nginx.conf`, with which a front-end serves its interfaces and passes `/api/` on to its back-end;
- `install.sh`, which installs the applications, a database after every database it reads;
- `.env.example` with the names of the databases and the ports;
- `db-init/01-grants.sh` with a database user per back-end: every right on its own database, `SELECT` on the databases it reads, and `SELECT`, `INSERT`, `UPDATE` and `DELETE` on the databases it writes;
- `system.json` with the same facts for a program to read;
- `README.md`, which lists the databases, the contexts on each, the services with their ports, the front-ends, and the order of installation.

The compose file builds the images from the directory of the root file, so the output directory lies inside that directory, at any depth.
The images build on the prototype framework that `FRAMEWORK_IMAGE` names, and the compiler in it compiles the scripts, so it has to know the syntax in which they are written.

The script names the databases: a context lands on a database with its own name, unless an inclusion statement gives it another name with `NAMED`, and contexts with the same database name share one database.
The compose file takes every name from the environment, with the name in the script as the default (`REGISTRY_DBNAME=Registry`).
So you can still decide at deployment which version runs on which database.
A new name means a new, empty database: a new version runs next to the old one until its data has been migrated.

Two options of the other commands serve a system of contexts.
`--context <name>` compiles one context of the system, by its name or alias in the root file; the generated Dockerfiles use it for the context that installs each database.
`--all-concept-tables` gives every concept a table, which a context needs if other contexts include it; the generated Dockerfiles set it.
`--for-frontend <name>` makes `ampersand proto` generate the interfaces of one front-end of a `FRONTEND` statement; the Dockerfile of a front-end uses it.

### serve

Keeps the compiler running as an HTTP/JSON service, so that other programs can ask it questions.

```bash
ampersand serve
```

Use this command when a program rather than a person calls the compiler,
for instance an editor that checks a script while the user is typing.
The service listens on port 8080, or on the port in the environment variable `AMPERSAND_SERVE_PORT`.
See [Running the compiler as a service](the-tools-we-use/ampersand-as-a-service.md) for the questions it answers.

### documentation

Generates documentation from your specification.

```bash
ampersand documentation MyModel.adl
```

See the section below for details.

## Generating Documentation from Your Model

Ampersand is aimed at deriving software directly from a formal specification provided by the user. One of the outcomes of this process is a generated document that reflects the user's specification in a structured and analyzable format.

This document serves as an intermediate artifact in the software generation process. It is not written manually, but generated automatically based on the specification defined in the Ampersand language. It provides a concrete representation of the business rules, data structures, and constraints as interpreted by the Ampersand engine.

The purpose of this document is twofold:

1. **Transparency** – It helps users verify that their specification has been interpreted correctly.
2. **Foundation for Code Generation** – It acts as a foundation upon which further software artifacts—such as databases, user interfaces, and integrity checks—can be derived.

By aligning this document tightly with the user's formal specification, Ampersand ensures consistency, traceability, and correctness throughout the software development process.


### How to use

You can generate documentation from your model using the following command:

```bash
ampersand documentation MyModel.adl
```

This command produces several types of documentation derived from your specification. By default, it generates a <a href="https://fileinfo.com/extension/docx" target="_blank" rel="noopener noreferrer">.docx</a> file containing a number of structured chapters, each serving a different audience and purpose.

### Document Structure

The generated document typically includes the following chapters:

1. **Introduction**  
   Describes what the reader can expect from the rest of the document.  
   If your specification includes a `PURPOSE CONTEXT` statement, its content will appear here, allowing the modeler to guide the reader's understanding of the model's intent.

2. **Shared Language**  
   A chapter specifically intended for business stakeholders.  
   It focuses on the **business rules** in your model. If all rules are annotated with `PURPOSE` and `MEANING`, this chapter becomes an ideal tool for coordinating agreements and understanding with the business.

3. **Diagnosis**  
   Presents validation results regarding the **quality of the specification**.  
   This chapter is meant to assist the modeler in identifying inconsistencies or potential issues and improving the overall quality of the specification.

4. **Conceptual Analysis**  
   This chapter supports discussions on **functional requirements**.  
   It targets readers with experience in conceptual modeling.  
   - All **patterns** in the model are discussed sequentially.  
   - Concepts and relations defined within a pattern are discussed in that pattern's section.  
   - Remaining concepts and relations are discussed at the end of the chapter.

5. **Data Structure**  
   The most **technical** chapter, intended for software engineers.  
   It includes:
   - The **classification structure** (from `CLASSIFY` statements)  
   - All rules that must be implemented  
   - A **logical data model** with discussion  
   - A **technical data model** with discussion

### Visuals


The document includes **visuals** (diagrams) in multiple chapters and on various topics.

Three of them draw your model as a whole, each at its own level of detail: the object model shows the entity types and their relations, the logical data model adds every concept with its attributes, and the technical data model shows the tables of the database. What each one contains, and which to use when, is described under [data-model pictures](./reference-material/data-model-pictures.md).

By default, visuals are generated just before the document itself is created. This ensures that the graphics are always up-to-date with the most recent state of the model. However, sometimes it is practical to generate the document and the visuals separately. Depending on your specific needs, the following options might help you in your specific case:

## Command Line Options for documentation

Generate a functional design document from your Ampersand model specification.

### Usage

```bash
ampersand documentation [OPTIONS] AMPERSAND_SCRIPT
```

### Available Options

:::note 

Only the most relevant options are listed here. For a full list, run `ampersand documentation --help`.

:::

| Option | Description | Default |
|---|---|---|
| `--[no-]Intro` | Include or exclude the **Intro** chapter. | *included*  |
| `--[no-]SharedLang`  | Include or exclude the **Shared Language** chapter. | *included*  |
| `--[no-]Diagnosis` | Include or exclude the **Diagnosis** chapter. | *included*  |
| `--[no-]ConceptualAnalysis`  | Include or exclude the **Conceptual Analysis** chapter. | *included*  |
| `--[no-]DataAnalysis`  | Include or exclude the **Data Analysis** chapter. | *included*  |
| `--datamodelOnly`  | Generate only datamodel images (implies `--no-text`). | *disabled*  |
| `--[no-]graphics` | Enable or disable generation of graphics before generating the document.  | *enabled* |
| `--graphicFormats FORMAT1,FORMAT2,...` | Comma-separated list of graphic formats to generate (no spaces). Possible values: bmp, gv, jpg, pdf, txt, png, svg, tif. Note that there must not be any spaces in this list. | `[gv,png]`  |
| `--focus-of-visuals FOCUS1,FOCUS2,...` | Comma-separated list of focuses for graphics (no spaces). Possible choices: context, pattern, rule, relation, concept. Note that there must not be any spaces in this list. | `[context,pattern]`  |
| `--[no-]text`  | Enable or disable generation of the document file containing text and graphics.  | *enabled* |
| `--format FORMAT`  | Output document format.  | `docx` |
| `--language OUTPUTLANGUAGE`  | Set output language: `NL` (Dutch) or `EN` (English). Defaults to your context language. | *context language*  |
| `--[no-]legal-refs` | Enable/disable generation of a table of legal references in the Natural Language chapter. | *disabled*  |
| `--output-dir DIR`  | Specify directory where output files will be written.  | *current working directory* |
| `--help` | Show help text. | |





### Example

```bash
ampersand documentation --no-Intro --format docx MyModel.adl
