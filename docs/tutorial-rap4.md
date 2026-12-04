# Tutorial

- Ampersand is meant to develop information systems.
- This tutorial will get you going with Ampersand. Consult your tutor with questions.
- You have a [tool](#your-tool) to experiment with, supplemented by this video (in Dutch) to make your start even easier:

<iframe width="100%" height="444" src="https://www.youtube.com/embed/ZISLjxJqkqw" title="YouTube video player" frameborder="0" allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture; web-share" allowfullscreen></iframe>

This tutorial is meant for Business- or IT professionals who want to learn about information systems development. Knowledge about Ampersand is not presumed. The text offers pointers for you to find out many things on your own. This tutorial is intended for individual study, but you can always ask your tutor if things are unclear. The required theory is also available in Learning Unit 3 of the coursebook of the course Rule-Based Design (IM0403), taught at the Open University of the Netherlands.

## Overview

1. You will start by [looking at an information system called "Enrollment"](#example-system-enrollment) and learn what a simple specification looks like. 
2. Then you will [run that system on your own computer](#your-tool), with Docker. The same three commands turn any script of your own into a working web-based prototype, enabling you to complete the course.
3. Next, we will have a look at [the conceptual model](#conceptual-model-enrollment) behind the Enrollment system. You will learn to interpret one rule based on the given concepts and relations. You will see some basics of relational algebra, just to grasp the flavour of formally defining rules.

## Example system: Enrollment

In this section, you will learn the basic structure of information systems according to Ampersand. By studying a simple system, you will learn how Ampersand represents such systems.

We will study an information system called "Enrollment". The purpose of that system is to enroll students for modules. Students can enroll (or be enrolled) for any module that is part of the course they take.

Try it out on your own computer: the section [Your tool](#your-tool) below shows how to run the code of this section as a prototype, in about ten minutes. Then choose **Overview** in the main menu on the left. Browse through the data and change things. Find out which courses, students, and modules there are and try to see what happens if you add or remove information from the system. You can use this assignment as a guide:

### Assignment

- Who are the three students and what are the courses they take?
- Is there a module `HRM`?
  - Add, in the tab Course, the module HRM to the Management course: type `HRM` in the search field of **Add Module**. The system sees that the module is unknown, and offers a blue plus button next to the search field to add it.
  - Each change is saved at once; a green message **updated** confirms it.
  - Note that this change is also visible in the tab Modules.
- Now enroll student `John` for the module `Business Rules`. You can do this either in the tab Students or the tab Modules. We will later see why this is the case.
- Now enroll student `Peter` for the module `Business Rules`.
  - This will trigger a red message because this student does not take the course Business IT. Its second line names the student, the module and the course.
  - Look-up in the code below where this message is defined. It is the line that starts with `RULE`. You don't have to understand the syntax at this point.
  - Close the message with its cross. The change was refused, so Peter is still not enrolled.
  - Reload the page before you make the next change. The page of this version of the prototype keeps offering the refused change until you reload it, and then refuses every next change with the same message.
- Try to remove the course `Business IT` from `Susan` in the tab Students.
  - The modules in the tab Course have a red minus sign to remove them, but Susan's course has none. The trash can at the end of the row would remove Susan herself.
  - Look up in the code the definition of the `RELATION takes`. The keyword `[TOT]` says that every student takes a course, so the prototype offers no way to remove the last course of a student.
- Bring back the initial data whenever you like:
  - Click on **Prototype**, at the top left, to go to the home page.
  - Click on the button **Installer**, and then on **Reinstall** under *With default population*. The button turns green when the application is installed.
  - Choose **Overview** again and the initial data is back.
  - Have a look at the code below, to find where the initial data is defined.
- Have a look at the code-part at the end called INTERFACE and compare it with the screen. Note which parts you recognize. The syntax of the code is discussed in the documentation.

This information system was built by the following code:

```
CONTEXT Enrollment IN ENGLISH
PURPOSE CONTEXT Enrollment
{+ A complete course consists of several modules.
Students of a course can enroll for any module that is part of the course.
+}

PATTERN Courses
-- The concepts
CONCEPT Student "Someone who wants to study at this institute"
PURPOSE CONCEPT Student
{+We have to know what person studies at this institute, so the system needs to keep track of them.+}
CONCEPT Course "A complete course that prepares for a diploma"
PURPOSE CONCEPT Course
{+We have to know what courses there are, so the system needs to keep track of them.+}
CONCEPT Module "An educational entity with a single exam"
PURPOSE CONCEPT Module
{+We have to know what modules exist, so the system needs to keep track of them.+}

-- The relations and the initial population
RELATION takes [Student*Course][TOT]
MEANING "A student takes a complete course"

POPULATION takes CONTAINS
[ ("Peter", "Management")
; ("Susan", "Business IT")
; ("John", "Business IT")
]

RELATION isPartOf[Module*Course]
MEANING "A module part of a complete course"

POPULATION isPartOf[Module*Course] CONTAINS
[ ("Finance", "Management")
; ("Business Rules", "Business IT")
; ("Business Analytics", "Business IT")
; ("IT-Governance", "Business IT")
; ("IT-Governance", "Management")
]

RELATION isEnrolledFor [Student*Module]
MEANING "Students enroll for each module in the course separately"

-- The one rule in this model
RULE ModuleEnrollment: isEnrolledFor |- takes;isPartOf~
MEANING "A student can enroll for any module that is part of the course the student takes"
MESSAGE "Attempt to enroll student(s) for a module that is not part of the student's course."
VIOLATION (TXT "Student ", SRC I, TXT " enrolled for the module ", TGT I, TXT " which is not part of the course ", SRC I[Student];takes)
ENDPATTERN

ENDCONTEXT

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

## Your tool: Ampersand on your own computer {#your-tool}

This section runs the Enrollment system on your own computer.
You need [Docker Desktop](https://docs.docker.com/get-started/get-docker/), started, and a terminal.
The compiler, the database and the web application each run in a container that Docker downloads for you.

1. Make an empty folder `enrollment`, and save the code of the previous section in it as `enrollment.adl`.
   The code starts with `CONTEXT` and ends with the closing bracket of the `INTERFACE`.
2. Open a terminal in that folder and let the compiler check the script and write the Docker files:

   ```bash
   docker run --rm --platform linux/amd64 -u "$(id -u):$(id -g)" -v "$PWD":/work -w /work ampersandtarski/ampersand deploy enrollment.adl --output-dir deploy
   ```

   In PowerShell on Windows, leave out `-u "$(id -u):$(id -g)"` and write `"${PWD}:/work"` instead of `"$PWD":/work`.
3. Start the prototype and load the initial data:

   ```bash
   cd deploy
   docker compose up -d --build
   ./install.sh
   ```

4. Open [http://localhost:8080](http://localhost:8080) and choose **Overview** in the main menu on the left.

The first time, Docker downloads its images, which takes a few minutes.
The page [Deploying your prototype](./guides/deploying-your-prototype.md) explains each step, and what to do if a step fails.

If you find a problem in the software, please [make an issue](https://github.com/AmpersandTarski/Ampersand/issues).
This way you can help improve Ampersand's tooling, for which the Ampersand team is very grateful.

## Conceptual Model: Enrollment

In the code you can find the MEANING of each relation in natural language. In the model, each relation represents a set of pairs. The relation `takes` is filled with `(Student, Course)` -pairs that each specify a specific course that that specific student is taking. The same student can appear in more pairs and the same course can appear in more pairs. But each combination is unique, a specific pair (x,y) can only appear in the set once.

![conceptual model of Enrollment](<assets/br-course-pagina-1 (1).png>)

You have seen the web application Enrollment in action. You have seen the code that defines the system in such a way that Ampersand can generate the web application. Now we will have a look at the conceptual model that is defined in that code. In this tutorial we will only describe the example to make you more familiar with the terminology. Just try to recognize what is described in the code and in the working system.

We have three ingredients:

- CONCEPT
- RELATION
- RULE

Before we discuss these three main ingredients, we will discuss the other keywords you see in the code.

- INTERFACE is not crucial for the conceptual model, but still crucial for the web application. It uses the conceptual model to define the tabs and fields displayed. We will come back to this later.
- The text after MEANING and PURPOSE is printed in the documentation that Ampersand can generate.
- MESSAGE and VIOLATION are used to display messages on screen to the user about rule violations.
- POPULATION provides the web application with actual data to test the rules with. Adding data to the system can also be done with an excel sheet. The data specifies elements that populate the concepts and whether or not these elements are connected to each other in a specific relation.

### The core of the model

The goal of the model is to define rules that will govern the behavior of the system. Rules are about relations and relations link elements of one concept with elements of another concept. So we need all three ingredients (concept, relation and rule) to define the model. Deciding about these ingredients, their name and their attributes is exactly the modeling that you will learn in this course.

A conceptual model of Enrollment can be represented with a diagram:

![](<assets/br-course-pagina-1 (1) (1).png>)


In the code you can find the MEANING of each relation in natural English. In the model, each relation represents a set of pairs. The relation `takes` is filled with `(Student, Course)` -pairs that each specify a specific course that that specific student is taking. The same student can appear in more pairs and the same course can appear in more pairs. But each combination is unique, a specific pair (x,y) can only appear in the set once.

In the code you see the keyword `[TOT]` in the definition of the relation `takes`. It is called a multiplicity. The multiplicity 'total' means that each student must take at least one course.

#### Assignment

**Question 1**: given the initial dataset in the source-code of Enrollment, what pairs are in the relation `isPartOf`?

**Question 2**: given the initial dataset in the source-code of Enrollment, which students are enrolled for which modules?

Check your answer in the web application Enrollment.

### The rule

So let’s finally go to the one rule that governs this information system: `isEnrolledFor |- takes ; isPartOf~`

The rule consists of two parts with `|-` as separator. On each side of the separator you find a relation. On the left-hand side we have the relation `isEnrolledFor` and on the right-hand side you see a relation that is not explicitly defined in the model. This relation is constructed with two relations that are in the model: `takes` and `isPartOf~` (pronounced as “isPartOf-flip”, indicating the relation in opposite direction). This constructed relation consists of (`Student`, `Module`)-pairs with **a specific student** that is taking **a course** that contains (among others) **this specific module**.
Try to trace this last description in the model and note that although the result is a pair of two elements, there are actually three concepts involved.
Let’s call this new relation `canEnrollFor`.

Now we can pronounce the rule in more or less natural language: "isEnrolledFor implies canEnrollFor". If the first is true than the second must also be true.

Everytime the user of the system tries to enroll a student for a module, the rule checks whether this student can be enrolled for this module based on the course the student is taking. If this enrollement is not allowed, the rule produces a violation message. In fact, with each ‘save’ in the database, all information in the database is checked against this rule.

#### Assignment

Try to reason about the answers to the following questions based on the conceptual model and the rule. After that, try it out in the system.

**Question 1**: Suppose the user adds to the database that student Peter is enrolled for the module IT-Governance. Will this cause a violation message?

**Question 2**: Next, what will happen when the module IT-Governance is no longer a part of the course Business IT. Why?

**Question 3**: Think of an entry you can do in the system to generate a violation message and try it out in the system.

**Question 4**: John is a hard working student and he wants to take a second course, Management. Will the system allow this? Why?

**Question 5**: The multiplicity \[TOT] seem to work as a rule. What is the difference between a multiplicity, like `TOT`, and a rule, like `isEnrolledFor |- takes ; isPartOf~`?

### What have you learned?

- an information system may be seen as a system of relations and rules that governs data, supplemented by user interfaces that give access to that data.
- a rule engine executes the rules on all data regularly

### What's next?

This concludes your first steps to get acquainted with Ampersand script and with running it on your own computer.
The Open University Coursebook contains all theoretical background you need to start understanding and creating your own model.
The documentation site you are reading now offers more practical and up to date information about the language Ampersand.
For the syntax and meaning of Ampersand constructs, consult the reference-material.
For more in depth information about modeling in Ampersand [click here](./modeling/README.md).
For the rest... have a look around and feel free to ask questions.

## Making your first Ampersand script

### Open your editor, copy a correct script into it, and have some fun...

Any text editor will do. [Visual Studio Code](https://code.visualstudio.com/) with the extension [Ampersand Language Support](https://marketplace.visualstudio.com/items?itemName=AmpersandTarski.language-ampersand) colours the keywords of Ampersand.

### Assignment

- Open the file `enrollment.adl` that you made in the section [Your tool](#your-tool).
  In the folder `enrollment`, not in `deploy`, run the command of step 2 again.
  When the compiler is done, it lists the files that it generated; if the script has a mistake, it names the line and the column instead.
  Please make it a habit to read the messages of the compiler carefully each time you compile a script.
- Run the commands of step 3, open [http://localhost:8080](http://localhost:8080), choose **Overview**, and have a look around.
- Generate documentation of your script:

  ```bash
  docker run --rm --platform linux/amd64 -u "$(id -u):$(id -g)" -v "$PWD":/work -w /work ampersandtarski/ampersand documentation enrollment.adl --format docx --output-dir docs
  ```

  The folder `docs` now holds a functional design, `enrollment.docx`, and a spreadsheet with a diagnosis of the script.
  During the course you can have a better look there.

During the remainder of this course you will compile and run your own scripts in this way, so it pays to familiarize yourself with it.

You are now going to change some code and view the results in your prototype.

- If you want to keep the original script, copy `enrollment.adl` to another name first.
- Let's add the possibility to register teachers in this system:
  - Define a new concept with the keyword CONCEPT: `CONCEPT Teacher`with a short description. Note that concept names start with an Uppercase and that all quotes need to be double quotes.
  - Define the relation between Module and Teacher with the keyword RELATION: `RELATION providedBy[Module*Teacher]` `MEANING "A module is provided by a teacher"` Note that relation names start with lowercase.
  - You can define an initial set of teachers and relate them to a module following the examples already available in the script. But you can also add the data later using the prototype. (Adding initial data in the script is a lot of work. There is another method, using spreadsheets. This is another topic in this tutorial.)
  - Add an interface for the teachers in the third tab, the one for Modules. Below the codelines for "Modules" and above the line for "Course": `, "Teacher" : providedBy CRUD`
  - Save the script, run the command of step 2 again in the folder `enrollment` and the commands of step 3 in the folder `deploy`, and see the result in the third tab called "Modules". `install.sh` replaces the database, because the structure of the database has changed with your script.
  - Note that we have not defined any rules about teachers, so anything you fill in, is OK for this system.
- Try to understand what you see in the script by making other changes, compile and inspect the changes; learn by doing. Try for instance to create a new course with modules and teachers. Demonstrate your changes to your peers and discuss the results.

### What have you learned?

After finishing your assignment, you have learned:

- that the tool Ampersand helps you to develop information systems.
- to recognize details in the source code of your specification and relate them to the information system "Enrollment" that you have been playing with;
- that you can formalize a rule of the business in Ampersand.
- that business rule constrain data in a database.
- how to compile a script and run it as a prototype on your own computer.
- the first basic keywords of Ampersand script and their effect on the prototype.

### Want to learn more?

1. How can I create my own information system? Go to [Your tool](#your-tool).
2. What is the conceptual model behind an Ampersand model? Go to [Conceptual Model: Enrollment](#conceptual-model-enrollment).
3. How can I upload [bulk data](./reference-material/syntax-of-ampersand#population-in-spreadsheets) from spreadsheets into my application?

### Continue learning

You now have a working prototype and the basics of the language. Good next steps:

- Add a user interface to your model with the [interfaces tutorial](./tutorial/interfaces.md).
- Look up any statement you need in the [Syntax of Ampersand](./reference-material/syntax-of-ampersand.md) — keep it open as your companion.
- Sharpen your skills with the [exercises](./exercises.md), or browse the [examples](./examples.md) for inspiration.
- Lost the overview? Return to the [student learning path](./landingpage/2-student.md).
