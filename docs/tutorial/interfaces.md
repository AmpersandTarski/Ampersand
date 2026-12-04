# Interfaces

<!-- This file is a tutorial about interfaces. -->

Interfaces are meant to expose functionality and data from a [context](../reference-material/syntax-of-ampersand#the-context-statement), to let users or information systems interact with the system by creating, reading, updating, and deleting data.

An interface stands outside the block `CONTEXT … ENDCONTEXT`, in the scripts on this site after `ENDCONTEXT`, and names the context it runs on after the word `ON`, as in `INTERFACE Person ON Staff`.

## Example

The following figure is an example of a user interface, which shows the name, status, e-mail and co-workers of a person called "J. Lovell".

![The interface Person for J. Lovell: name, e-mail and three co-workers](../assets/person-lovell.png)

The specification of this user interface is given in the following interface definition.
It belongs to the script `staff.adl` in [Example: Person](../examples.md#example-interface-structure), which declares the relations and the population, so you can run it as a prototype.

```text
INTERFACE Person ON Staff : I[Person]
BOX
  [ "Name"       : personName
  , "Status"     : personStatus
  , "Email"      : personEmail
  , "Works with" : workswith
  ]
```

To understand this fragment, take notice of:

1. The name of this interface is `Person`. This name immediately follows the keyword `INTERFACE`.
2. The term following the colon, `I[Person]`, is the interface term of this interface.
3. The interface can be applied to any atom from the _domain of the interface term_. So this particular interface is applicable to any atom of type `Person`. In the screenshot, it applies to `"J. Lovell"`.
4. The labels "Name", "Status", "Email", and "Works with" correspond to field names in the user interface.
5. Each term at the right of a field name specifies which data is presented in the field. For this reason it is called the _field term_ for that field. Field name and field term are separated by a colon.
6. Of all pairs `<"J. Lovell", x>` from the field term, the field displays the right atom `x`. A field term always works on one specific atom on the left, which is `"J. Lovell"` in this example.
7. Field terms are subject to type checking. The following relations of `staff.adl` give the field terms their types:

   ```text
   RELATION personName[Person*PersonName] [UNI]
   RELATION personStatus[Person*PersonStatus] [UNI]
   RELATION personEmail[Person*Email] [UNI,TOT]
   RELATION workswith[Person*Person]
   ```

   The source concepts of a field term must match the target concept of the interface term.

8. Looking at the screenshot, we can tell that `"J. Lovell"` has one personName (which is `"J. Lovell"`), it has no personStatus, one personEmail and three persons to work with in `RELATION workswith`.

## Nesting

You can create structure in an interface by nesting.
The script `projects.adl` administers a project, Alfa board, with a project leader and a project member.
Save it in an empty folder; the [Assignment](#assignment) at the end of this page runs it.

```ampersand title="projects.adl"
CONTEXT ProjectAdministration IN ENGLISH

RELATION projectName[Project*ProjectName] [UNI]
RELATION pl[Project*Person] [UNI]
MEANING "The current project leader of a project."
RELATION member[Project*Person]
MEANING "A person is a member of a project."
RELATION project[Assignment*Project] [UNI,TOT]
RELATION assignee[Assignment*Person] [UNI,TOT]
MEANING "An assignment assigns a person to a project."
RELATION personName[Person*PersonName] [UNI]
RELATION personStatus[Person*PersonStatus] [UNI]
RELATION personEmail[Person*Email] [UNI]

POPULATION projectName[Project*ProjectName] CONTAINS [ ("Alfa board", "Alfa board") ]
POPULATION pl[Project*Person] CONTAINS [ ("Alfa board", "P. Leider") ]
POPULATION member[Project*Person] CONTAINS [ ("Alfa board", "M. Lid") ]
POPULATION project[Assignment*Project] CONTAINS
  [ ("a1", "Alfa board"), ("a2", "Alfa board") ]
POPULATION assignee[Assignment*Person] CONTAINS
  [ ("a1", "P. Leider"), ("a2", "M. Lid") ]
POPULATION personName[Person*PersonName] CONTAINS
  [ ("P. Leider", "P. Leider"), ("M. Lid", "M. Lid") ]
POPULATION personEmail[Person*Email] CONTAINS
  [ ("P. Leider", "pleider@example.com"), ("M. Lid", "mlid@example.com") ]

ENDCONTEXT

INTERFACE Project ON ProjectAdministration : I[Project] BOX
  [ "Project"     : I[Project]
  , "Name"        : projectName
  , "Current PL"  : pl
  , "Administration" : I[Project] BOX
     [ "Project leaders" : project~;assignee/\pl BOX
        [ "Name"      : personName
        , "Status"    : personStatus
        , "Email"     : personEmail
        ]
     , "Project members" : project~;assignee/\member BOX
        [ "Name"      : personName
        , "Status"    : personStatus
        , "Email"     : personEmail
        ]
     ]
  ]

INTERFACE Projects ON ProjectAdministration : V[SESSION*Project]
BOX <TABLE>
  [ "Project"     : I[Project]
  , "Name"        : projectName
  , "Current PL"  : pl
  , "Administration" : I[Project]
    BOX <TABS>
     [ "Project leaders" : project~;assignee/\pl
       BOX <TABLE>
        [ "Name"      : personName
        , "Status"    : personStatus
        , "Email"     : personEmail
        ]
     , "Project members" : project~;assignee/\member
       BOX <TABLE>
        [ "Name"      : personName
        , "Status"    : personStatus
        , "Email"     : personEmail
        ]
     ]
  ]
```

The interface `Project` nests boxes, and this is what it shows for Alfa board:

![The interface Project for Alfa board: the box Administration holds a box of project leaders and a box of project members](../assets/project-nested.png)

Notice the following features:

1. The structure of an interface is hierarchical. It consists of boxes within a box. This is because a field term may be followed by a `BOX` with a list of subinterfaces. Without it, it is just a field term.
2. When a field term is followed by a `BOX`, every atom in the _codomain of the field term_ is displayed in a box of its own on the screen. That box behaves like an interface with the field term serving as interface term of that subinterface.
3. By this mechanism, the hierarchical structure of the entire interface translates directly to the hierarchical structure of the web-page in which it is displayed.
4. The source concept of a field term must match with the target concept of the field term outside the box.
5. The target concept of a field term that has a box, must match with the source concepts of each field inside that box.

## Formatting

Especially in more complicated interfaces, you will find it nice to adapt the layout of the fields in the user interface. For this purpose, you can refine the word `BOX` with `<FORM>`, `<TABLE>`, or `<TABS>`. Note that these annotations have no meaning other than to change what the user interface looks like.

The interface `Projects` at the end of `projects.adl` has the same boxes as `Project`, with `BOX <TABLE>` and `BOX <TABS>` instead of plain `BOX`.
Its interface term is `V[SESSION*Project]`, so it lists every project and appears in the menu of the prototype.

![The interface Projects: a table of projects, in which Administration has the tabs Project leaders and Project members](../assets/projects-formatted.png)

Notice the following features:

1. The keyword `BOX <TABS>` turns the box into a layout with tabs.
2. The keyword `BOX <TABLE>` turns the layout 90 degrees into columns.
3. The keyword `BOX <FORM>` is default for any box. It does not change the effect of `BOX`.

## Layout and Widgets

So far you have seen how the `BOX` keyword controls the *layout* of an interface. Under the hood, Ampersand uses **templates** to turn an interface definition into a screen. There are three kinds:

- **Box templates** decide how a box and its sub-boxes are arranged. You have already met `BOX <FORM>` (the default, one field per row), `BOX <TABLE>` (a tabular layout) and `BOX <TABS>` (tabbed sub-boxes). A few more are available:
  - `BOX <RAW>` shows the same data without styling or extra functionality, handy when you supply your own layout.
  - `BOX <PROPBUTTON>` renders a button that sets, clears or toggles a `[PROP,UNI]` property-relation when clicked.
  - `BOX <FILTEREDDROPDOWN>` lets the user pick from a filterable dropdown to populate a relation (and create a new target atom on the fly). `BOX <SELECT>` offers the same through a plain select list.
- **Atomic templates** render the leaf fields (the box items that show a single value). Ampersand picks the right *widget* automatically from the concept's type: a text field for alphanumeric values, a number field, a date picker for dates, a checkbox for booleans, and so on.
- **View templates** are used when a box item refers to a user-defined `VIEW` (for example `pl <PersonEmail>`), so you can control exactly how an atom is shown.

For prototyping you rarely need more than `FORM`, `TABLE` and `TABS`. When you do, the [interface templates section of the syntax reference](../reference-material/syntax-of-ampersand#interface-templates) lists every template and its attributes.

## Assignment

Run the script `projects.adl` as a prototype, with the steps of [Deploying your prototype](../guides/deploying-your-prototype.md) and `projects.adl` instead of `hello.adl`.
The menu has **Projects**, which shows the table above; the three dots next to Alfa board lead to the interface **Project**.
Start by reproducing everything that is shown above, and then change the boxes, for instance by making Project members a `BOX <TABLE>` in the interface `Project`. It is quite likely that you will be trying out your own ideas before you get to the end... Have fun!

## What have you learned?

After finishing your assignment, you have learned:

- to explain how an interface definition is displayed on the screen of a user.
- to predict which data items an interface applies to, if you know which pairs are in an interface term.
- to predict which data items are displayed, if you know which pairs are in a field term.
- to explain which atoms are used in a sub-interface.
- to understand what the keywords `TABS`, `TABLE`, and `FORM` do to your display.

  More than one interface may apply to the same atom. That gives you a choice on runtime to which interface you want to navigate. If no interface applies, that atom is not navigable.
