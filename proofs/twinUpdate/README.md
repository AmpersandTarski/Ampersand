# An update of the twin equals parsing the edited script

Supports the update command of `ampersand serve` in `src/Ampersand/Twin/Update.hs` and `src/Ampersand/Twin/Shift.hs`.
The theorems are the artefact of claim PRF-34 in `docs/proofs/README.md` (issue #1781, step 3).

The twin keeps the script of the user next to its P-structure.
An update gives the new text of one element (a `RELATION`, a `MEANING` or a `PURPOSE`),
or the text of a new element that goes at the end of the context or of a pattern.
The twin parses only that text, at the place where the element begins,
and moves the origin of every element after it by the difference in length.

`TwinUpdate.lean` models a script as a list of items:
a separator, which the parser skips, or the text of an element.
Parsing gives every element with its origin, the offset where its text begins.
The parser of one element is a parameter `read`, so the theorems hold for every nonterminal.

It proves:

- **`update_eq_parse`:** replacing the text `t` of one element by a nonempty text `t'`
  and parsing the whole script gives the parse of the old script
  with that element read from `t'` and every later origin moved by `|t'| − |t|`.
- **`insert_eq_parse`:** inserting a new element with text `t'` and a separator `s` between two parts of a script
  gives the parse of the old script with the new element at the place of the insertion
  and every later origin moved by `|t'| + |s|`.
- **`parseFrom_add`** and **`parseFrom_append`:** the lemmas that both theorems use.

The model takes lexical closure as given: the new script splits into the same items as the old one.
The Haskell code checks that on every update by reading the span back, and refuses the update otherwise.
An offset stands for a line and column; `offsetOf` and `positionOf` in the Haskell code convert between the two.

`lake build` in this directory checks the proofs; `lake env lean Axioms.lean` lists the axioms they use.
`lake-build.txt` holds the observed output.
