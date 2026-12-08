# Type checking in relation algebra

This folder holds the source of the new version of *Type Checking by Domain Analysis in Ampersand*,
which Stef Joosten and Sebastiaan Joosten published at RAMiCS 2015.
The new version shows that the main part of a type checker can be written in relation algebra,
as rules of the language it checks.
It agrees with the type checker of the current compiler.
The plan is phase 6 of [issue #1794](https://github.com/AmpersandTarski/Ampersand/issues/1794).

The source stands next to the code it describes,
so that its formulas can come from the rules of FormalAmpersand
and its theorems can refer to the Lean proofs in [`proofs/`](../../../proofs/).
A rule that changes then shows in the next build of the article.

Build the article with:

```sh
latexmk -pdf typecheck.tex
```

The class `llncs` and the style `splncs04` of Springer come with TeX Live.
The build files, the PDF included, stay out of git.
