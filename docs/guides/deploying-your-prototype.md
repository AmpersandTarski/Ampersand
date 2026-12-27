---
description: >-
  Run your first Ampersand prototype on your own computer in about ten minutes.
  All you need is Docker; the compiler, the database and the web server come in containers.
---

# Deploying your Prototype

This page takes you from an empty folder to a running prototype on your own computer.
Docker is the only thing you install.
The Ampersand compiler, the database and the web application each run in a container that Docker downloads for you,
so the steps are nearly the same on Windows, macOS and Linux; where they differ, this page says so.

If you have never used Docker, [this video](https://youtu.be/XqHTJfTVnoQ) (8 minutes) shows what it does to bring up an Ampersand program as a web application on your own machine.

To start with a working example, follow the [Ampersand project-template quickstart](https://github.com/AmpersandTarski/project-template#run-enrollment).
It runs the Enrollment example locally or in GitHub Codespaces and shows how to run your own ADL script.
The steps below walk through creating a project from an empty folder.

## What you need

- [Docker Desktop](https://docs.docker.com/get-started/get-docker/), started, on a computer with an internet connection.
  On Linux, Docker Engine with the `docker compose` plugin does the same.
- A terminal: Terminal on macOS, PowerShell on Windows, or any shell on Linux.
- About 2 GB of free disk space for the images, which Docker downloads the first time only.

## Step 1: write a script

Make an empty folder, for instance `hello`, and save the following script in it as `hello.adl`.

```ampersand
CONTEXT Hello IN ENGLISH

RELATION name[Person*Name] [UNI,TOT]
MEANING "Every person has one name."
RELATION likes[Person*Fruit]
MEANING "A person likes a fruit."

POPULATION name[Person*Name] CONTAINS
  [ ("p1", "Ann"), ("p2", "Bob") ]
POPULATION likes[Person*Fruit] CONTAINS
  [ ("p1", "apple"), ("p1", "pear"), ("p2", "plum") ]

ENDCONTEXT

INTERFACE People ON Hello : "_SESSION";V[SESSION*Person] cRud BOX
  [ "name" : name cRUd
  , "likes" : likes CRUD
  ]
```

The script says that a person has one name and likes any number of fruits, and it starts with two people.
The interface `People` lists every person, with a name you can change and fruits you can add and remove.
The page [Interfaces](../reference-material/interfaces.md) explains the letters `CRUD`.

## Step 2: let the compiler write the Docker files

Open a terminal in the folder `hello` and run the compiler from its Docker image.

On macOS and Linux:

```bash
docker run --rm --platform linux/amd64 -u "$(id -u):$(id -g)" -v "$PWD":/work -w /work ampersandtarski/ampersand deploy hello.adl --output-dir deploy
```

The option `-u` makes the files yours instead of the root user's, so you can edit them afterwards.

On Windows, in PowerShell:

```powershell
docker run --rm --platform linux/amd64 -v "${PWD}:/work" -w /work ampersandtarski/ampersand deploy hello.adl --output-dir deploy
```

The compiler checks the script and writes a folder `deploy` with everything Docker needs:
a `compose.yaml` with the application and a MariaDB database, a `Dockerfile` that builds the application from your script, and `install.sh`, which fills the database.
If the script has a mistake, the compiler names the line and writes nothing, so you correct the script and run the command again.
The images exist for `linux/amd64`; `--platform linux/amd64` lets a Mac with an Apple chip run them too.

## Step 3: start the prototype

```bash
cd deploy
docker compose up -d --build
./install.sh
```

The first command builds the application from your script and starts it next to its database.
The first time, Docker downloads the images, which takes a few minutes; after that it takes about a minute.
The second command creates the tables and loads the population of your script.
On Windows, run `./install.sh` in Git Bash, or open `http://localhost:8080/api/v1/admin/installer` in your browser, which does the same.

## Step 4: use it

Open [http://localhost:8080](http://localhost:8080) in your browser and choose **People** in the menu.
You see Ann, who likes apples and pears, and Bob, who likes plums.
Add a fruit to Bob, change Ann's name, and reload the page: the changes are in the database.

## Change the script and run again

Go back to the folder `hello` with `cd ..`, edit `hello.adl`, run the command of step 2 there, and then the commands of step 3.
The compiler overwrites the folder `deploy`.
`install.sh` replaces the database with the population of the script, so changes you made in the browser are gone.

To stop the prototype, run `docker compose down` in the folder `deploy`; `docker compose down -v` also removes the database.

## In trouble?

- **`no matching manifest for linux/arm64`**: the option `--platform linux/amd64` is missing from the command of step 2.
- **`port is already allocated`**: another program uses port 8080.
  Copy `deploy/.env.example` to `deploy/.env`, set `HELLO_PORT` to a free port, such as 8090, and run step 3 again.
- **`Cannot connect to the Docker daemon`**: Docker Desktop is not running; start it and wait until it says that Docker is running.
- **The page shows no People menu**: `install.sh` did not run, or it ran before the database was ready; run it again.
- **A message of the compiler**: it names a file, a line and a column.
  The [syntax of Ampersand](../reference-material/syntax-of-ampersand.md) and the [frequently asked questions](./frequently-asked-questions.md) explain most of them.

## Where to go next

- The [tutorial](../tutorial-rap4.md) builds a larger example step by step with this same recipe.
- The [examples](../examples.md) show small scripts for one construct each.
- This guide is about one prototype: one script, one application, one database.
  If your specification consists of several contexts that include each other, the same command `ampersand deploy` generates an application per database; the guide [Several information systems that use each other](./systems-of-contexts.md#running-the-system) shows the steps.
- The command-line options of the compiler are on the page [The command-line tool](../the-command-line-tool.md).
