/-
  PRF-34: an update of the twin by the text of one nonterminal equals parsing the script
  in which the text of that element is replaced (Ampersand issue #1781, step 3).

  The twin of `ampersand serve` keeps the user's script next to its P-structure.
  An update gives the text `t'` of one nonterminal for an element with text `t`.
  The twin parses `t'` at the place where the element begins, replaces the element,
  and moves the origin of every element after it by the difference in length
  (`updateRelation`, `updatePurpose`, `updateMeaning` and `insertElement` in
  `src/Ampersand/Twin/Update.hs`, with the moves of `src/Ampersand/Twin/Shift.hs`).
  The claim is that this gives what a parse of the whole new script gives.

  The model. A script is a list of items: a separator (white space and comments, which the
  parser skips) or the text of an element. Parsing gives every element with its origin,
  the offset in the script where its text begins; `read` stands for the parser of the
  nonterminal, applied to the text of one element. An offset stands for a line and column:
  `offsetOf` and `positionOf` in `Ampersand.Twin.Span` and `Ampersand.Twin.Shift` convert
  between the two, so a move of offsets is a move of lines and columns.

  What the model takes as given: that the new script splits into the same items as the old one,
  with `t'` in the place of `t`. That is lexical closure: `t'` read at the place of `t` ends where
  `t'` ends, so no trailing comment or merging token changes what follows. The Haskell code
  checks it on every update by reading the span back (`replaceText`), and refuses the update
  otherwise; the tests `Ampersand.Test.Twin.UpdateTest` check the same equation on the Haskell
  code with QuickCheck, comparing every origin.

  The file uses the Lean core library only.
-/

namespace TwinUpdate

/-- An item of a script: a separator, which the parser skips, or the text of an element. -/
inductive Item where
  | sep (s : List Char)
  | elem (t : List Char)

/-- The number of characters of an item. -/
def Item.len : Item → Nat
  | .sep s => s.length
  | .elem t => t.length

/-- An item is a nonempty element when it is an element with at least one character:
    every element of Ampersand has at least one token. -/
def Item.nonemptyElem : Item → Prop
  | .sep _ => True
  | .elem t => t ≠ []

variable {E : Type}

/-- Parse a list of items that starts at offset `n`: every element read, with the offset where it begins. -/
def parseFrom (read : List Char → E) : Nat → List Item → List (E × Nat)
  | _, [] => []
  | n, .sep s :: rest => parseFrom read (n + s.length) rest
  | n, .elem t :: rest => (read t, n) :: parseFrom read (n + t.length) rest

/-- The offset where item `i` begins, in a list that starts at offset `n`. -/
def offsetFrom : Nat → List Item → Nat → Nat
  | n, [], _ => n
  | n, _ :: _, 0 => n
  | n, x :: rest, i + 1 => offsetFrom (n + x.len) rest i

/-- The update that the twin performs on the parsed elements: the element that begins at `o`,
    whose text has `oldLen` characters, becomes `read t'`, and every element that begins after
    its text moves by the difference in length. -/
def update (read : List Char → E) (o oldLen : Nat) (t' : List Char) : List (E × Nat) → List (E × Nat) :=
  List.map fun p =>
    if p.2 = o then (read t', o)
    else if o + oldLen ≤ p.2 then (p.1, p.2 + t'.length - oldLen)
    else p

/-- Every element of a parse that starts at `n` begins at `n` or later. -/
theorem parseFrom_ge (read : List Char → E) :
    ∀ (l : List Item) (n : Nat), ∀ p ∈ parseFrom read n l, n ≤ p.2 := by
  intro l
  induction l with
  | nil => intro n p hp; simp [parseFrom] at hp
  | cons x rest ih =>
    intro n p hp
    cases x with
    | sep s =>
      have := ih (n + s.length) p hp
      omega
    | elem t =>
      simp only [parseFrom, List.mem_cons] at hp
      rcases hp with h | h
      · subst h; simp
      · have := ih (n + t.length) p h
        omega

/-- Parsing from a later offset moves every origin by the difference. -/
theorem parseFrom_add (read : List Char → E) :
    ∀ (l : List Item) (n d : Nat),
      parseFrom read (n + d) l = (parseFrom read n l).map (fun p => (p.1, p.2 + d)) := by
  intro l
  induction l with
  | nil => intro n d; simp [parseFrom]
  | cons x rest ih =>
    intro n d
    cases x with
    | sep s =>
      simp only [parseFrom]
      have := ih (n + s.length) d
      rw [show n + d + s.length = n + s.length + d by omega]
      exact this
    | elem t =>
      simp only [parseFrom, List.map_cons, List.cons.injEq, true_and]
      have := ih (n + t.length) d
      rw [show n + d + t.length = n + t.length + d by omega]
      exact this

/-- The offset of an item is at least the offset where the list starts. -/
theorem offsetFrom_ge : ∀ (l : List Item) (n i : Nat), n ≤ offsetFrom n l i := by
  intro l
  induction l with
  | nil => intro n i; simp [offsetFrom]
  | cons x rest ih =>
    intro n i
    cases i with
    | zero => simp [offsetFrom]
    | succ j =>
      have := ih (n + x.len) j
      simp only [offsetFrom]
      omega

/-- **PRF-34, replacement.** Replacing the text `t` of element `i` by a nonempty text `t'` and
    parsing the new script gives the parse of the old script with the twin's update applied:
    the element at the offset of `i` read from `t'`, and every later element moved by the
    difference in length. -/
theorem update_eq_parse (read : List Char → E) :
    ∀ (l : List Item) (n i : Nat) (t t' : List Char),
      (∀ x ∈ l, x.nonemptyElem) →
      l[i]? = some (.elem t) →
      t' ≠ [] →
      parseFrom read n (l.set i (.elem t')) =
        update read (offsetFrom n l i) t.length t' (parseFrom read n l) := by
  intro l
  induction l with
  | nil => intro n i t t' _ h; simp at h
  | cons x rest ih =>
    intro n i t t' hne hi ht'
    have hrest : ∀ y ∈ rest, y.nonemptyElem := fun y hy => hne y (List.mem_cons_of_mem x hy)
    cases i with
    | zero =>
      simp only [List.getElem?_cons_zero, Option.some.injEq] at hi
      subst hi
      have ht : t ≠ [] := hne (.elem t) (List.mem_cons_self ..)
      have htpos : 0 < t.length := List.length_pos_iff.mpr ht
      simp only [List.set_cons_zero, parseFrom, offsetFrom, update, List.map_cons, ↓reduceIte, List.cons.injEq]
      refine ⟨trivial, ?_⟩
      -- The elements after the replaced one, from both sides, as moves of one parse from offset 0.
      have h1 : parseFrom read (n + t'.length) rest = (parseFrom read 0 rest).map (fun p => (p.1, p.2 + (n + t'.length))) := by
        have := parseFrom_add read rest 0 (n + t'.length)
        simpa using this
      have h2 : parseFrom read (n + t.length) rest = (parseFrom read 0 rest).map (fun p => (p.1, p.2 + (n + t.length))) := by
        have := parseFrom_add read rest 0 (n + t.length)
        simpa using this
      rw [h1, h2, List.map_map]
      apply List.map_congr_left
      intro p _
      have hne : ¬ (p.2 + (n + t.length) = n) := by omega
      have hle : n + t.length ≤ p.2 + (n + t.length) := by omega
      simp only [Function.comp_apply, hne, hle, ite_false, ite_true, Prod.mk.injEq, true_and]
      omega
    | succ j =>
      simp only [List.getElem?_cons_succ] at hi
      cases x with
      | sep s =>
        simp only [List.set_cons_succ, parseFrom, offsetFrom, Item.len]
        exact ih (n + s.length) j t t' hrest hi ht'
      | elem u =>
        have hu : u ≠ [] := hne (.elem u) (List.mem_cons_self ..)
        have hupos : 0 < u.length := List.length_pos_iff.mpr hu
        have hge := offsetFrom_ge rest (n + u.length) j
        have hneq : ¬ (n = offsetFrom (n + u.length) rest j) := by omega
        have hnle : ¬ (offsetFrom (n + u.length) rest j + t.length ≤ n) := by omega
        simp only [List.set_cons_succ, parseFrom, offsetFrom, Item.len]
        rw [ih (n + u.length) j t t' hrest hi ht']
        simp only [update, List.map_cons, hneq, hnle, ite_false]

/-- Parsing a list of items that is cut in two gives the parse of the first part
    followed by the parse of the second part from the offset where the first part ends. -/
theorem parseFrom_append (read : List Char → E) :
    ∀ (a b : List Item) (n : Nat),
      parseFrom read n (a ++ b) = parseFrom read n a ++ parseFrom read (n + (a.map Item.len).sum) b := by
  intro a
  induction a with
  | nil => intro b n; simp [parseFrom]
  | cons x rest ih =>
    intro b n
    cases x with
    | sep s =>
      simp only [List.cons_append, parseFrom, List.map_cons, List.sum_cons, Item.len]
      rw [ih b (n + s.length), Nat.add_assoc]
    | elem t =>
      simp only [List.cons_append, parseFrom, List.map_cons, List.sum_cons, Item.len, List.cons_append]
      rw [ih b (n + t.length), Nat.add_assoc]

/-- **PRF-34, insertion.** Inserting a new element with text `t'`, followed by a separator `s`
    (the new line the twin writes after it), between two parts `a` and `b` of a script, gives the
    parse of the old script with the new element at the offset where `b` began, and every element
    of `b` moved by the length of what was inserted. -/
theorem insert_eq_parse (read : List Char → E) (a b : List Item) (n : Nat) (t' s : List Char) :
    parseFrom read n (a ++ .elem t' :: .sep s :: b) =
      parseFrom read n a ++ (read t', n + (a.map Item.len).sum) ::
        (parseFrom read (n + (a.map Item.len).sum) b).map (fun p => (p.1, p.2 + (t'.length + s.length))) := by
  rw [parseFrom_append]
  simp only [parseFrom, List.append_cancel_left_eq, List.cons.injEq, true_and]
  rw [show n + (a.map Item.len).sum + t'.length + s.length
        = n + (a.map Item.len).sum + (t'.length + s.length) by omega,
    parseFrom_add]

end TwinUpdate
