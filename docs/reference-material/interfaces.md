# Interfaces

<!-- Purpose -->

An interface is a component of an information system that exposes functionality and data from a [context](./syntax-of-ampersand#the-context-statement), to let users or other information systems interact by creating, reading, updating, and deleting data.

## Description

The life of an interface starts when it is deployed and ends when it is pulled back. A typical instance is a user interface based on HTML-CSS that runs in a browser. But an application program interface \(API\) that serves other computers with web interfaces is a perfectly valid instance as well.

The definition of an interface specifies which data is presented to which users. For every different use of the system a different interface can be defined. This may lead to a substantial amount of interfaces for large and complex systems. However, one device will show one interface only at any given moment in time.

[This page] gives syntactic details of interfaces. Please find tutorial explanations [here](../tutorial/interfaces.md).

## Example

The interface `Overview` belongs to the script `enrollment.adl` of the [tutorial](../tutorial-rap4.md#your-tool), which declares the relations and the population it needs.

```text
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

This example specifies three tabs. One shows students, one shows courses and one shows modules. This is what it looks like when run in a browser:

![The interface Overview of the tutorial, with the tab Students open](../assets/enrollment-overview.png)

## Syntax and Meaning {#syntax-of-interface-statements}

This chapter gives the formal syntax of interfaces for the purpose of reference.

Since Ampersand 6, an interface stands outside every `CONTEXT` block.
An interface has a declaration and a use.
The declaration says what the interface shows.
The use says on which context it runs and for which roles.
Mostly one statement gives both.

```
TRANSACTIONAL? INTERFACE <name> <use>? : <term> <crud>? <view>? <subinterface>?
TRANSACTIONAL? API       <name> <use>? : <term> <crud>? <view>? <subinterface>?

INTERFACE <name> <use>

<use> ::= ON <context> (FROM <filename>)? (FOR <roleTerm> (',' <roleTerm>)*)?
```

The first two lines declare an interface; they are identical for user interfaces (`INTERFACE`) and application programming interfaces (`API`).
With `<use>` such a line also uses the interface it declares.
The third line uses an interface that is declared in a statement of its own.
A use puts the interface on the back-end of the context after `ON`.
`FROM` names the file in which that context stands, which has to contain it; leave it out if the context stands in the same file.
`FOR` names the roles for which the interface is meant, as described in [roles](./syntax-of-ampersand.md#role-hierarchies); without `FOR`, the interface is for every role.

```
CONTEXT Garden
  RELATION name[Plot*PlotName] [UNI]
  RELATION keeper[Plot*Gardener] [UNI]
ENDCONTEXT

INTERFACE Plots ON Garden FOR Volunteer : "_SESSION";V[SESSION*Plot] cRud BOX<TABLE>
  [ "plot" : name cRud
  , "keeper" : keeper cRUd
  ]
```

This statement is short for the declaration of `Plots` followed by its use:

```
INTERFACE Plots : "_SESSION";V[SESSION*Plot] cRud BOX<TABLE>
  [ "plot" : name cRud
  , "keeper" : keeper cRUd
  ]
INTERFACE Plots ON Garden FOR Volunteer
```

The long form lets one declaration run on more than one context, with a use for each of them.

A use finds its declaration in the file in which the use stands, or in a file that the context brings in with `INCLUDE`.
The names in the declaration are those of the context after `ON`: `name` and `keeper` are the relations of `Garden`.
The compiler checks the declaration for every use, so one declaration can run on every context that has such names.
Two declarations with the same name in different files are different interfaces.
An interface runs on the back-end of its context.
In a [system of contexts](./syntax-of-ampersand.md#systems-of-contexts), contexts that share a database share its back-end, so the interfaces of all of them run on that back-end.

The script `scripts/interfaces-outside-contexts.py` in the Ampersand repository rewrites a script with interfaces inside its `CONTEXT` blocks into the long form,
and `scripts/interface-on-shorthand.py` joins a declaration and its only use into one statement.

The name of an interface must be unique among the interfaces on a context. The term defines the atoms to which the interface can be applied. The (optional) crud annotation constrains the possible interactions a user can do. The (optional) views determine what the interface will look like. If no view is specified, the interface will look like the screenshot above. Finally the sub-interface contains all the contents, i.e. the fields, field names and the constraints on them. The (optional) keyword `TRANSACTIONAL` marks the interface for [transactional editing](#transactional-interfaces).

The hierarchy of boxes in an interface comes from the following (recursive) syntax of `<subinterface>`.

A sub-interface may be defined on the spot (by `<boxKey> <box>`) or it may link to another interface to reuse its structure:

```
<subinterface> ::= <boxKey> <box>
                 | LINKTO ( INTERFACE | API ) <name>
```

The boxKey is meant to tell the front-end application what the interface looks like. The compiler uses templates to adapt an interface to specific needs regarding its HTML structure. Please read the [documentation of templates](./syntax-of-ampersand#layout-of-user-interfaces) for details.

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

## Layout of user interfaces

Ampersand is meant for back-end design. It offers no features for front-end design. For that purpose we advise you use contemporary front-end tools for web-based applications. Your Ampersand application is [designed to be adaptable](./architecture-of-an-ampersand-application), especially for this purpose.

However, Ampersand offers a few layout features that let you place items. It has three built-in layout options, [colums](#table-layout), [rows](#forms-layout) and [tabs](#tabs-layout), which you can mix freely.

<a name="table-layout"></a>

### Table layout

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

This interface shows three columns in the user interface, **Students**, **Course** and **Modules**. The first column is not readable, because the [CRUD annotation](#CRUD) blocks this column for reading. It would have shown students in each row, because the target of `V[SESSION*Student]`is `Student`. The second column shows courses in two columns, **Course** and **Modules**. The third column shows modules in three columns. This is what the user will see on the screen.

![Column-oriented layout of a user interface with columns in each row](<../assets/COLS layout example.png>)

<a name="forms-layout"></a>

### ROW layout

The row layout uses `BOX <FORM>` to instruct the front-end application to layout the user interface row by row. Here is an example of an interface, which uses the row layout on the top level.

```
INTERFACE Overview : "_SESSION"                  cRud
BOX <FORM>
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

This interface shows three rows in the user interface, **Students**, **Course** and **Modules**. The first column shows students in each of its rows. Each student is shown in the column layout. The second row shows courses in two columns, **Course** and **Modules**. Please read about [templates](./syntax-of-ampersand#layout-of-user-interfaces) if you are curious which other ways of displaying information there are besides `BOX <FORM>`. Please read the [explanation of CRUD annotations](#CRUD) if you are curious about the CRUD annotations. This is what the user will see on the screen.

![Row-oriented layout of a user interface with columns in each row](<../assets/ROWS layout example.png>)

<a name="tabs-layout"></a>

### Tabs layout

The column layout uses `BOX <TABS>` to instruct the front-end application to tabs in the user interface. Here is an example of an interface, which uses the column layout.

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

<a name="layout-and-widgets"></a>

### Your own layout and your own widgets \(HTML and CSS\)

You don't have to put up with the [Ampersand built-in layout options](./syntax-of-ampersand#layout-of-user-interfaces) if they don't suit your purpose. You can change most anything by writing your own HTML templates: a **custom BOX template** controls the layout of a box, while a **custom VIEW template** controls how a single atom is displayed. You drop the template file in your project's `templates/` folder and reference it from your script (`BOX<yourtemplate>` or a `HTML TEMPLATE` clause in a `VIEW`). See [Creating Custom BOX Templates](../../prototype/guides/creating-custom-box-templates) and [Creating Custom VIEW Templates](../../prototype/guides/creating-custom-view-templates).

## Transactional interfaces {#transactional-interfaces}

An interface may be declared **transactional** by writing the keyword `TRANSACTIONAL` in front of `INTERFACE` (or `API`):

```
TRANSACTIONAL INTERFACE EditBooking ON Hotel FOR Clerk : I[Booking]
  [ "Guest"     : booking_guest    CRUd
  , "Room"      : booking_room      CRUd
  , "Check-in"  : booking_checkin   CRUd
  , "Check-out" : booking_checkout  CRUd
  ]
```

A transactional interface behaves as a single **optimistic transaction**:

1. Entering the interface opens a transaction. Every field edit is **buffered**, not committed straight away.
2. The transaction may be committed only when **all invariants hold**. Saving is blocked as long as any invariant rule is violated by the buffered state.
3. **Save** commits the whole buffer **atomically**. After a successful commit the data is definitive, so ordinary `RULE`/`ENFORCE` maintenance applies to it as usual.
4. **Cancel** discards the buffer (a rollback); navigating away without saving rolls back as well.
5. Only invariants gate the commit. Process and signal rules behave as usual.

Because the choice lives in the model, a transactional interface stays transactional wherever it is reused — including as a sub-interface via `LINKTO`:

```
INTERFACE Bookings ON Hotel FOR Clerk : I[SESSION]
  [ "My bookings" : sessionBookings BOX<TABLE>
      [ "When" : booking_period
      , "Edit" : I[Booking] LINKTO INTERFACE EditBooking   -- opens transactionally
      ]
  ]
```

The compiler records the flag in the generated `interfaces.json` (as `isTransactional`), from which the prototype framework drives the transactional edit mode: a distinct accent border holding **Save** and **Cancel**. **Save** shows from the moment the interface opens and is disabled while any invariant is violated; hovering a disabled **Save** shows the concrete violation messages. **Cancel** appears only while there are buffered edits to roll back.

## CRUD {#CRUD}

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

The next sections give some more detailed information on the run time semantics for CRUD annotations as implemented in Ampersand.

### Create

| CRUD | for a box                                                                                                                                                                                        | for a field.                                                                                                                                                                                                                                       |
| ---- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| C    | ![Creating atoms is done by pressing the + button](../assets/box-crud-create.png) A + (plus) button is displayed that lets you create a new atom, but only if the box-expression is editable. | ![Creating atoms is done by pressing the + button](../assets/create-field.png) Enter a new atom and a `+` button appears. Click the + to add that atom to the listed set of atoms. If you enter an atom that exists (Peter), you can select it. |
| c    | Atoms cannot be created                                                                                                                                                                          | Atoms cannot be created                                                                                                                                                                                                                            |

### Read

| Read | CRUD for boxes      |     | CRUD for fields     |
| ---- | ------------------- | --- | ------------------- |
| R    | Read is allowed     |     | Read is allowed     |
| r    | Read is not allowed |     | Read is not allowed |

### Update

| Update | CRUD for boxes                                                                                                                                                                                                                                      | CRUD for fields                                                                                                                                                                                                                                       |
| ------ | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| U      | ![Deleting a pair is done with the - button](../assets/box-crud-update.png) Removing and/or adding a pair (src,tgt) is allowed if expr is editable and the atom exists. Deleting a pair is done with the - button; the atom will NOT be deleted. | ![Deleting a pair is done with the - button](../assets/field-crud-update.png) Removing and/or adding a pair (src,tgt) is allowed if expr is editable and the atom exists. Deleting a pair is done with the - button; the atom will NOT be deleted. |
| u      | Update is not allowed                                                                                                                                                                                                                               | Update is not allowed                                                                                                                                                                                                                                 |

### Delete

| Delete | CRUD for boxes                                                                                                                                                                 | CRUD for fields                                                                                                                       |
| ------ | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ | ------------------------------------------------------------------------------------------------------------------------------------- |
| D      | ![Deleting a pair is done with the - button](../assets/box-crud-delete.png) Deleting a pair is done with the - (minus) button. Deleting an atom is done with the trash bin. | ![Deleting a pair is done with the - button](../assets/field-crud-delete.png) Delete atom (tgt) and all pairs in which it is used. |
| d      | delete not allowed                                                                                                                                                             | delete not allowed                                                                                                                    |

A top-level Update or Create are common in my own scripts, e.g. to create an overview of People and be able to create a new Person: `INTERFACE "People" : V[SESSION*Person] CRud BOX <TABLE> []`. And update is also possible.

### Things to remember

1. The red minus is enabled by `U`. It unlinks an atom (by deleting a pair from a relation) and leaves the atom alone.
2. The red trash bin is enabled by `D`. It removes an atom and all pairs in which that atom is used.

### Background

Motivations for CRUD-functionality are found in the [GitHub discussions on CRUD](https://github.com/AmpersandTarski/Ampersand/issues?utf8=%E2%9C%93&q=is%3Aissue+label%3Acrud+) functionality.

## Creating Custom BOX Templates

The Prototype Framework documentation contains detailed reference material on the built-in BOX templates (including `BOX <PROPBUTTON>`) and a guide for creating your own custom templates. See:

- [Built-in BOX Templates](../../prototype/reference-material/built-in-box-templates) — reference for `PROPBUTTON` and other specialized templates
- [Creating Custom BOX Templates](../../prototype/guides/creating-custom-box-templates) — step-by-step guide for building new templates
- [Creating Custom VIEW Templates](../../prototype/guides/creating-custom-view-templates) — guide for building VIEW HTML templates with the rendering pipeline explained
