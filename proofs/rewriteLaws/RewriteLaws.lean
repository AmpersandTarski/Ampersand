/-!
# The absorption laws of the normaliser

The identity laws of the normaliser follow at the end of this file (claim PRF-28).

The normaliser of Ampersand rewrites terms with the law set `tceDerivRules`
in `src/Ampersand/FSpec/ToFSpec/NormalForms.hs`.
Five of those laws are absorption laws.
This file states them in the set semantics of Ampersand and proves them.
The second law used to read `(r ∪ ¬s) ∩ s = s − r`; that law is false,
and `absorb2_old_refuted` shows a witness.
Its correction, `(r ∪ ¬s) ∩ s = r ∩ s`, is `absorb2`.

A relation of signature `[A*B]` is a predicate on pairs.
The complement `¬s` of Ampersand, written `-s`, is typed: it is `V[A*B] − s`.
So a relation `V` stands for the universe of the signature,
and `r ⊆ V` is the typing premise that every well-typed term satisfies.
Two of the five laws need that premise; the other three hold without it.
-/

namespace RewriteLaws

/-- A relation between `α` and `β`: a set of pairs, given by its membership predicate. -/
def Rel (α β : Type) := α → β → Prop

variable {α β : Type}

/-- `r ⊆ s`: every pair of `r` is a pair of `s`. -/
def Sub (r s : Rel α β) : Prop := ∀ a b, r a b → s a b

/-- `r ∪ s`, written `r \/ s` in Ampersand. -/
def union (r s : Rel α β) : Rel α β := fun a b => r a b ∨ s a b

/-- `r ∩ s`, written `r /\ s` in Ampersand. -/
def inter (r s : Rel α β) : Rel α β := fun a b => r a b ∧ s a b

/-- `r − s`, written `r - s` in Ampersand. -/
def diff (r s : Rel α β) : Rel α β := fun a b => r a b ∧ ¬ s a b

/-- The typed complement `¬s` of Ampersand: `V − s`, where `V` is the universe of the signature. -/
def cpl (V s : Rel α β) : Rel α β := diff V s

/-- Two relations with the same pairs are equal. -/
theorem ext {r s : Rel α β} (h : ∀ a b, r a b ↔ s a b) : r = s := by
  funext a b
  exact propext (h a b)

/-- Law 1: `(r ∪ s) ∩ s = s`. -/
theorem absorb1 (r s : Rel α β) : inter (union r s) s = s := by
  apply ext
  intro a b
  constructor
  · intro h
    exact h.2
  · intro h
    exact ⟨Or.inr h, h⟩

/-- Law 2, corrected: `(r ∪ ¬s) ∩ s = r ∩ s`.
No typing premise is needed, because `-s` and `s` share no pair whatever `V` is. -/
theorem absorb2 (V r s : Rel α β) : inter (union r (cpl V s)) s = inter r s := by
  apply ext
  intro a b
  constructor
  · intro h
    rcases h with ⟨hr | hc, hs⟩
    · exact ⟨hr, hs⟩
    · exact absurd hs hc.2
  · intro h
    exact ⟨Or.inl h.1, h.2⟩

/-- The former law 2, `(r ∪ ¬s) ∩ s = s − r`, is false.
Take `r = s = V = {(a,b)}`: the left-hand side contains `(a,b)`, the right-hand side is empty. -/
theorem absorb2_old_refuted :
    ∃ (V r s : Rel Unit Unit), inter (union r (cpl V s)) s ≠ diff s r := by
  refine ⟨fun _ _ => True, fun _ _ => True, fun _ _ => True, ?_⟩
  intro h
  have hl : inter (union (fun _ _ => True) (cpl (fun _ _ => True) (fun _ _ => True)))
      (fun (_ : Unit) (_ : Unit) => True) () () :=
    ⟨Or.inl trivial, trivial⟩
  have hr : ¬ diff (fun (_ : Unit) (_ : Unit) => True) (fun _ _ => True) () () :=
    fun h' => h'.2 trivial
  exact hr (h ▸ hl)

/-- Law 3: `(r ∩ s) ∪ s = s`. -/
theorem absorb3 (r s : Rel α β) : union (inter r s) s = s := by
  apply ext
  intro a b
  constructor
  · intro h
    rcases h with ⟨_, hs⟩ | hs
    · exact hs
    · exact hs
  · intro h
    exact Or.inr h

/-- Law 4: `(r ∩ ¬s) ∪ s = r ∪ s`, for a well-typed `r` (`r ⊆ V`). -/
theorem absorb4 (V r s : Rel α β) (hr : Sub r V) :
    union (inter r (cpl V s)) s = union r s := by
  apply ext
  intro a b
  constructor
  · intro h
    rcases h with ⟨hra, _⟩ | hs
    · exact Or.inl hra
    · exact Or.inr hs
  · intro h
    rcases h with hra | hs
    · rcases Classical.em (s a b) with hs | hns
      · exact Or.inr hs
      · exact Or.inl ⟨hra, hr a b hra, hns⟩
    · exact Or.inr hs

/-- Law 5: `(r ∩ s) ∪ ¬s = r ∪ ¬s`, for a well-typed `r` (`r ⊆ V`). -/
theorem absorb5 (V r s : Rel α β) (hr : Sub r V) :
    union (inter r s) (cpl V s) = union r (cpl V s) := by
  apply ext
  intro a b
  constructor
  · intro h
    rcases h with ⟨hra, _⟩ | hc
    · exact Or.inl hra
    · exact Or.inr hc
  · intro h
    rcases h with hra | hc
    · rcases Classical.em (s a b) with hs | hns
      · exact Or.inl ⟨hra, hs⟩
      · exact Or.inr ⟨hr a b hra, hns⟩
    · exact Or.inr hc

/-!
## The identity laws of the normaliser (claim PRF-28, issue #1775)

The normaliser drops an identity from a composition with the laws `I;x = x` and `x;I = x`
in `nM` of `src/Ampersand/FSpec/ToFSpec/NormalForms.hs`.
For this part, a concept is a set of atoms, given by its membership predicate on a universe `U`,
and a relation of signature `[S*T]` is a relation `r` with `r ⊆ S × T`.
The identity `I[C]` relates every atom of `C` to itself.
The complement of a term of signature `[S*T]` is taken over `S × T`,
so it is `cpl (box S T) r`.

`idLeft` and `idRight` are the two laws with the premise of the code:
the concept of the identity is the concept it meets.
The other three theorems refute the laws as they were before issue #1775:
`idLeft_unguarded_refuted` drops `I[B]` for a specialisation `B` (the case of the issue),
`idLeft_general_changes_complement` drops `I[A]` for a generalisation `A`, which keeps the pairs
but changes the complement, and `meet_changes_complement` does the same for `I[A];I[B] = I[B]`.
-/

/-- `S × T`: the universe of the signature `[S*T]`. -/
def box {U : Type} (S T : U → Prop) : Rel U U := fun a b => S a ∧ T b

/-- The identity `I[C]`. -/
def iden {U : Type} (C : U → Prop) : Rel U U := fun a b => C a ∧ a = b

/-- The composition `r;s`. -/
def comp {U : Type} (r s : Rel U U) : Rel U U := fun a c => ∃ b, r a b ∧ s b c

/-- `I[C];r = r` for every `r` of signature `[C*T]`. -/
theorem idLeft {U : Type} (C T : U → Prop) (r : Rel U U) (hr : Sub r (box C T)) :
    comp (iden C) r = r := by
  apply ext
  intro a b
  constructor
  · intro h
    obtain ⟨c, ⟨_, hac⟩, hcb⟩ := h
    exact hac ▸ hcb
  · intro h
    exact ⟨a, ⟨(hr a b h).1, rfl⟩, h⟩

/-- `r;I[C] = r` for every `r` of signature `[S*C]`. -/
theorem idRight {U : Type} (S C : U → Prop) (r : Rel U U) (hr : Sub r (box S C)) :
    comp r (iden C) = r := by
  apply ext
  intro a b
  constructor
  · intro h
    obtain ⟨c, hac, _, hcb⟩ := h
    exact hcb ▸ hac
  · intro h
    exact ⟨b, h, (hr a b h).2, rfl⟩

/-- The law `I;x = x` without its premise is false.
The witness is the case of issue #1775 with `a1 = false` and `b1 = true`:
`B = {true}` and `r = {(false, false)}`, so `(false, false)` is in `r` and not in `I[B];r`. -/
theorem idLeft_unguarded_refuted :
    ∃ (B : Bool → Prop) (r : Rel Bool Bool), comp (iden B) r ≠ r := by
  refine ⟨fun x => x = true, fun a b => a = false ∧ b = false, ?_⟩
  intro h
  have hr : (fun a b : Bool => a = false ∧ b = false) false false := ⟨rfl, rfl⟩
  have hc : comp (iden (fun x : Bool => x = true)) (fun a b : Bool => a = false ∧ b = false) false false :=
    Eq.mpr (congrFun (congrFun h false) false) hr
  obtain ⟨c, ⟨hB, hfc⟩, _⟩ := hc
  exact absurd hB (by decide)

/-- Dropping the identity of a generalisation keeps the pairs and changes the complement.
With `A` the whole of `Bool`, its specialisation `B = {true}` and `x` empty,
`I[A];x = x`, while `-(I[A];x)` over `A × A` contains `(false, false)` and `-x` over `B × A` does not. -/
theorem idLeft_general_changes_complement :
    ∃ (A B : Bool → Prop) (x : Rel Bool Bool),
      Sub x (box B A) ∧ (∀ u, B u → A u) ∧ comp (iden A) x = x ∧
        cpl (box A A) (comp (iden A) x) ≠ cpl (box B A) x := by
  refine ⟨fun _ => True, fun u => u = true, fun _ _ => False, ?_, ?_, ?_, ?_⟩
  · intro a b h
    exact h.elim
  · intro _ _
    trivial
  · exact idLeft (fun _ => True) (fun _ => True) (fun _ _ => False) (fun _ _ h => h.elim)
  · intro h
    have hl : cpl (box (fun _ : Bool => True) (fun _ => True))
        (comp (iden (fun _ : Bool => True)) (fun _ _ => False)) false false := by
      refine ⟨⟨trivial, trivial⟩, ?_⟩
      intro hc
      obtain ⟨_, _, hf⟩ := hc
      exact hf
    have hr := Eq.mp (congrFun (congrFun h false) false) hl
    exact absurd hr.1.1 (by decide)

/-- The law `I[A];I[B] = I[meet(A,B)]` keeps the pairs and changes the complement.
With `A` the whole of `Bool` and `B = {true}`, `-(I[A];I[B])` over `A × B` contains `(false, true)`,
and `-I[B]` over `B × B` does not. -/
theorem meet_changes_complement :
    ∃ (A B : Bool → Prop),
      cpl (box A B) (comp (iden A) (iden B)) ≠ cpl (box B B) (iden B) := by
  refine ⟨fun _ => True, fun u => u = true, ?_⟩
  intro h
  have hl : cpl (box (fun _ : Bool => True) (fun u => u = true))
      (comp (iden (fun _ : Bool => True)) (iden (fun u => u = true))) false true := by
    refine ⟨⟨trivial, rfl⟩, ?_⟩
    intro hc
    obtain ⟨_, ⟨_, h1⟩, ⟨_, h2⟩⟩ := hc
    exact absurd (h1.trans h2) (by decide)
  have hr := Eq.mp (congrFun (congrFun h false) true) hl
  exact absurd hr.1.1 (by decide)

/-!
## The violation term of a rule with a union on the left (claim PRF-33)

The violation term of a rule `x |- y` is `-(-x ∪ y)`.
When `x` is a union, the conjunctive normal form writes `-x` as `V − x`,
so De Morgan turns the violation term into the intersection `-(V − x) ∩ -y`.
Both members are complements, and the rule "all-negative intersection" of the normaliser,
`-p ∩ -q = V − (p ∪ q)`, turned it into `V − (y ∪ (V − x))`,
whose SQL enumerates `V` (issue #1814).
The normaliser now first applies `-(V − x) = x` (`cpl_cpl`), so the term becomes `x − y`.
`allNegative_old_term` shows that the old term had the same pairs,
so the change alters the shape of the term and keeps its meaning.
-/

/-- The law `-(V − x) = x`, for `x ⊆ V`. -/
theorem cpl_cpl (V x : Rel α β) (hx : Sub x V) : cpl V (cpl V x) = x := by
  apply ext
  intro a b
  constructor
  · intro h
    exact Classical.byContradiction fun hn => h.2 ⟨h.1, hn⟩
  · intro h
    exact ⟨hx a b h, fun hc => hc.2 h⟩

/-- De Morgan: `-(r ∪ s) = -r ∩ -s`. -/
theorem cpl_union (V r s : Rel α β) : cpl V (union r s) = inter (cpl V r) (cpl V s) := by
  apply ext
  intro a b
  constructor
  · intro h
    exact ⟨⟨h.1, fun hr => h.2 (Or.inl hr)⟩, ⟨h.1, fun hs => h.2 (Or.inr hs)⟩⟩
  · intro h
    exact ⟨h.1.1, fun hu => hu.elim h.1.2 h.2.2⟩

/-- An anchored complement: `x ∩ -y = x − y`, for `x ⊆ V`. -/
theorem inter_cpl (V x y : Rel α β) (hx : Sub x V) : inter x (cpl V y) = diff x y := by
  apply ext
  intro a b
  constructor
  · intro h
    exact ⟨h.1, h.2.2⟩
  · intro h
    exact ⟨h.1, ⟨hx a b h.1, h.2⟩⟩

/-- `r ∩ s = s ∩ r`. -/
theorem inter_comm (r s : Rel α β) : inter r s = inter s r := by
  apply ext
  intro a b
  exact ⟨fun h => ⟨h.2, h.1⟩, fun h => ⟨h.2, h.1⟩⟩

/-- The violation term of `x |- y` is `x − y`: the form the normaliser gives now. -/
theorem unionLeft_violation (V x y : Rel α β) (hx : Sub x V) :
    cpl V (union (cpl V x) y) = diff x y :=
  calc cpl V (union (cpl V x) y)
      = inter (cpl V (cpl V x)) (cpl V y) := cpl_union V (cpl V x) y
    _ = inter x (cpl V y) := by rw [cpl_cpl V x hx]
    _ = diff x y := inter_cpl V x y hx

/-- The term `V − (y ∪ (V − x))` that the normaliser gave up to v6.7.3 has the same pairs as `x − y`. -/
theorem allNegative_old_term (V x y : Rel α β) (hx : Sub x V) :
    diff V (union y (cpl V x)) = diff x y :=
  calc diff V (union y (cpl V x))
      = inter (cpl V y) (cpl V (cpl V x)) := cpl_union V y (cpl V x)
    _ = inter (cpl V y) x := by rw [cpl_cpl V x hx]
    _ = inter x (cpl V y) := inter_comm (cpl V y) x
    _ = diff x y := inter_cpl V x y hx

end RewriteLaws
