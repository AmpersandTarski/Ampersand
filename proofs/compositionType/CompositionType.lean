/-
  The type of a composition `r;s` of two relations, as the compiler decides it and as a process rule
  of FormalAmpersand decides it, gives the same verdict.

  The compiler accepts `r;s` exactly when the target `t` of `r` and the source `s` of `s` have a meet
  (`checkIntra` in `src/Ampersand/ADL1/P2A_Converters.hs`, which calls `meet` in
  `src/Ampersand/Core/AbstractSyntaxTree.hs`). For two plain concepts, `meet` (`meetPlain`) is:

    * the concept itself when `t = s`;
    * otherwise `meetX`: the more specific one when they are comparable, else the greatest common
      specialisation, found with `foldr maximum` over the common lower bounds;
    * when `meetX` finds nothing, the implicit meet `ISECT {t, s}` (issue #1716), provided `joinX`
      finds a common generalisation, with `foldr minimum` over the common upper bounds,
      that is not marked MULTITABLE;
    * otherwise no meet.

  The model takes the concepts of one context as a list `cs`, the closure `isa*` as a Boolean
  relation `le` that is a partial order (an alias set of the compiler is one concept here), and the
  marking MULTITABLE as a predicate `mt`. The typology check of `meetPlain` is left out: concepts in
  different typologies are not comparable and have no common bound, so `meetX` and `joinX` give
  `none` for them anyway.

  The process rule says: `t` and `s` have a common lower bound, or they have a minimal common upper
  bound that is not MULTITABLE. In relation algebra, for a composition `x` with `first;bind` = r and
  `second;bind` = s:

    D = first;bind;target;isaStar~ /\ second;bind;source;isaStar~       (common lower bounds)
    U = first;bind;target;isaStar  /\ second;bind;source;isaStar        (common upper bounds)
    L = U - U;(isaStar - isaStar~)                                      (minimal common upper bounds)
    rule:  I[Composition] |- D;D~ \/ L;(I - mt);L~

  `rule_iff_meet` proves that the rule holds for (t, s) exactly when the compiler finds a meet,
  under one hypothesis: a pair with a common upper bound has a least one. Without it, `foldr minimum`
  picks one of several minimal upper bounds by the order of the list, which no rule can follow.

  The file uses the Lean core library only.
-/

namespace CompositionType

variable {C : Type} [DecidableEq C]

/-- `maximum` of `meetX`: the more generic of two lower bounds. -/
def maxi (le : C → C → Bool) (x y : C) : C := if le x y then y else x

/-- `minimum` of `joinX`: the more specific of two upper bounds. -/
def mini (le : C → C → Bool) (x y : C) : C := if le x y then x else y

/-- The first element folded with `f` over the rest, as `case ... of x : xs -> Just (foldr f x xs)`. -/
def pick (f : C → C → C) : List C → Option C
  | [] => none
  | x :: xs => some (xs.foldr f x)

/-- `x` is a common lower bound of `a` and `b`, other than `a` and `b`. -/
def lower (le : C → C → Bool) (a b x : C) : Bool := le x a && le x b && !(x == a) && !(x == b)

/-- `x` is a common upper bound of `a` and `b`, other than `a` and `b`. -/
def upper (le : C → C → Bool) (a b x : C) : Bool := le a x && le b x && !(x == a) && !(x == b)

/-- `meetX`: the greatest common specialisation, if any. -/
def meetX (cs : List C) (le : C → C → Bool) (a b : C) : Option C :=
  if a = b then some a
  else if le a b then some a
  else if le b a then some b
  else pick (maxi le) (cs.filter (lower le a b))

/-- `joinX`: the least common generalisation, if any. -/
def joinX (cs : List C) (le : C → C → Bool) (a b : C) : Option C :=
  if a = b then some a
  else if le a b then some b
  else if le b a then some a
  else pick (mini le) (cs.filter (upper le a b))

/-- Whether `meetPlain` finds a meet: a named one, or the implicit meet under a join that is not
    MULTITABLE. -/
def compilerMeets (cs : List C) (le : C → C → Bool) (mt : C → Bool) (a b : C) : Bool :=
  if a = b then true
  else match meetX cs le a b with
    | some _ => true
    | none => match joinX cs le a b with
      | some j => !mt j
      | none => false

/-- The process rule for the pair (t, s): a common lower bound, or a minimal common upper bound
    that is not MULTITABLE. -/
def ruleHolds (cs : List C) (le : C → C → Bool) (mt : C → Bool) (t s : C) : Prop :=
  (∃ c ∈ cs, le c t = true ∧ le c s = true) ∨
  (∃ j ∈ cs, le t j = true ∧ le s j = true ∧ mt j = false ∧
    ¬ ∃ k ∈ cs, le t k = true ∧ le s k = true ∧ le k j = true ∧ le j k = false)

structure PartialOrder' (le : C → C → Bool) : Prop where
  refl : ∀ a, le a a = true
  trans : ∀ a b c, le a b = true → le b c = true → le a c = true
  antisymm : ∀ a b, le a b = true → le b a = true → a = b

theorem mem_lower (cs : List C) (le : C → C → Bool) (a b x : C) :
    x ∈ cs.filter (lower le a b) ↔ x ∈ cs ∧ le x a = true ∧ le x b = true ∧ x ≠ a ∧ x ≠ b := by
  simp [List.mem_filter, lower, and_assoc]

theorem mem_upper (cs : List C) (le : C → C → Bool) (a b x : C) :
    x ∈ cs.filter (upper le a b) ↔ x ∈ cs ∧ le a x = true ∧ le b x = true ∧ x ≠ a ∧ x ≠ b := by
  simp [List.mem_filter, upper, and_assoc]

omit [DecidableEq C] in
theorem pick_isSome (f : C → C → C) (L : List C) : (pick f L).isSome = true ↔ L ≠ [] := by
  cases L <;> simp [pick]

omit [DecidableEq C] in
/-- The result of a `foldr` with a function that returns one of its arguments is in the list. -/
theorem foldr_mem (f : C → C → C) (hf : ∀ x y, f x y = x ∨ f x y = y) (x : C) (xs : List C) :
    xs.foldr f x ∈ x :: xs := by
  induction xs with
  | nil => simp
  | cons y ys ih =>
    simp only [List.foldr_cons]
    rcases hf y (ys.foldr f x) with h | h
    · rw [h]; simp
    · rw [h]
      rcases List.mem_cons.mp ih with h' | h'
      · rw [h']; simp
      · simp [h']

/-- `foldr minimum` over a list with a least element yields that element. -/
theorem foldr_mini_least (le : C → C → Bool) (po : PartialOrder' le) (l x : C) (xs : List C)
    (hl : l ∈ x :: xs) (hleast : ∀ y ∈ x :: xs, le l y = true) :
    xs.foldr (mini le) x = l := by
  induction xs with
  | nil => simp at hl; simp [hl]
  | cons y ys ih =>
    simp only [List.foldr_cons]
    have hacc : ys.foldr (mini le) x ∈ x :: ys :=
      foldr_mem (mini le) (fun a b => by unfold mini; split <;> simp) x ys
    by_cases hy : y = l
    · subst hy
      have : le y (ys.foldr (mini le) x) = true :=
        hleast _ (by rcases List.mem_cons.mp hacc with h | h <;> simp [h])
      simp [mini, this]
    · have hl' : l ∈ x :: ys := by
        rcases List.mem_cons.mp hl with h | h
        · simp [h]
        · rcases List.mem_cons.mp h with h | h
          · exact absurd h.symm hy
          · simp [h]
      have ih' := ih hl' (fun z hz => hleast z (by
        rcases List.mem_cons.mp hz with h | h
        · simp [h]
        · simp [h]))
      rw [ih']
      unfold mini
      split
      · rename_i h
        exact po.antisymm _ _ h (hleast y (by simp))
      · rfl

/-- `meetX` finds something exactly when there is a common lower bound. -/
theorem meetX_isSome_iff (cs : List C) (le : C → C → Bool) (po : PartialOrder' le) (a b : C)
    (ha : a ∈ cs) (hb : b ∈ cs) :
    (meetX cs le a b).isSome = true ↔ ∃ c ∈ cs, le c a = true ∧ le c b = true := by
  unfold meetX
  by_cases hab : a = b
  · subst hab; simp; exact ⟨a, ha, po.refl a⟩
  · simp only [hab, ite_false]
    by_cases h1 : le a b = true
    · simp [h1]; exact ⟨a, ha, po.refl a, h1⟩
    · simp only [h1, Bool.false_eq_true, ite_false]
      by_cases h2 : le b a = true
      · simp [h2]; exact ⟨b, hb, h2, po.refl b⟩
      · simp only [h2, Bool.false_eq_true, ite_false, pick_isSome, ne_eq, List.eq_nil_iff_forall_not_mem,
          Classical.not_forall, Classical.not_not, mem_lower]
        constructor
        · rintro ⟨x, hx, hxa, hxb, _, _⟩
          exact ⟨x, hx, hxa, hxb⟩
        · rintro ⟨c, hc, hca, hcb⟩
          have hca' : c ≠ a := by rintro rfl; exact h1 hcb
          have hcb' : c ≠ b := by rintro rfl; exact h2 hca
          exact ⟨c, hc, hca, hcb, hca', hcb'⟩

/-- The compiler finds a meet exactly when the process rule holds, provided every pair with a
    common upper bound has a least one. -/
theorem rule_iff_meet (cs : List C) (le : C → C → Bool) (mt : C → Bool) (po : PartialOrder' le)
    (t s : C) (ht : t ∈ cs) (hs : s ∈ cs)
    (hlub : (∃ j ∈ cs, le t j = true ∧ le s j = true) →
      ∃ l ∈ cs, le t l = true ∧ le s l = true ∧
        ∀ k ∈ cs, le t k = true → le s k = true → le l k = true) :
    compilerMeets cs le mt t s = true ↔ ruleHolds cs le mt t s := by
  unfold compilerMeets ruleHolds
  by_cases hts : t = s
  · subst hts; simp; exact Or.inl ⟨t, ht, po.refl t⟩
  · simp only [hts, ite_false]
    have hmx := meetX_isSome_iff cs le po t s ht hs
    cases hm : meetX cs le t s with
    | some m =>
      simp
      exact Or.inl (hmx.mp (by simp [hm]))
    | none =>
      have hnoD : ¬ ∃ c ∈ cs, le c t = true ∧ le c s = true := by
        intro h; have := hmx.mpr h; simp [hm] at this
      have h1 : le t s = false := by
        cases h : le t s
        · rfl
        · exact absurd ⟨t, ht, po.refl t, h⟩ hnoD
      have h2 : le s t = false := by
        cases h : le s t
        · rfl
        · exact absurd ⟨s, hs, h, po.refl s⟩ hnoD
      simp only [hnoD, false_or]
      have hj : joinX cs le t s = pick (mini le) (cs.filter (upper le t s)) := by
        simp [joinX, hts, h1, h2]
      rw [hj]
      generalize hL : cs.filter (upper le t s) = L
      cases L with
      | nil =>
        -- no common upper bound other than t and s, hence none at all
        simp only [pick, Bool.false_eq_true, false_iff]
        rintro ⟨j, hj, htj, hsj, _, _⟩
        have hjt : j ≠ t := by rintro rfl; rw [h2] at hsj; exact Bool.noConfusion hsj
        have hjs : j ≠ s := by rintro rfl; rw [h1] at htj; exact Bool.noConfusion htj
        have hmem := (mem_upper cs le t s j).mpr ⟨hj, htj, hsj, hjt, hjs⟩
        rw [hL] at hmem; simp at hmem
      | cons x xs =>
        have hsub : ∀ y ∈ x :: xs, y ∈ cs ∧ le t y = true ∧ le s y = true := by
          intro y hy
          rw [← hL, mem_upper] at hy
          exact ⟨hy.1, hy.2.1, hy.2.2.1⟩
        obtain ⟨l, hl, htl, hsl, hleast⟩ :=
          hlub ⟨x, (hsub x (by simp)).1, (hsub x (by simp)).2.1, (hsub x (by simp)).2.2⟩
        have hlt : l ≠ t := by rintro rfl; rw [h2] at hsl; exact Bool.noConfusion hsl
        have hls : l ≠ s := by rintro rfl; rw [h1] at htl; exact Bool.noConfusion htl
        have hlmem : l ∈ x :: xs := by
          rw [← hL, mem_upper]; exact ⟨hl, htl, hsl, hlt, hls⟩
        have hfold : xs.foldr (mini le) x = l :=
          foldr_mini_least le po l x xs hlmem (fun y hy =>
            hleast y (hsub y hy).1 (hsub y hy).2.1 (hsub y hy).2.2)
        simp only [pick, hfold]
        constructor
        · intro hmt
          refine ⟨l, hl, htl, hsl, by simpa using hmt, ?_⟩
          rintro ⟨k, hk, htk, hsk, _, hlk⟩
          rw [hleast k hk htk hsk] at hlk; exact Bool.noConfusion hlk
        · rintro ⟨j, hj', htj, hsj, hmtj, hmin⟩
          have hlj : le l j = true := hleast j hj' htj hsj
          have hjl : le j l = true := by
            cases h : le j l
            · exact absurd ⟨l, hl, htl, hsl, hlj, h⟩ hmin
            · rfl
          have := po.antisymm _ _ hjl hlj
          subst this
          simp [hmtj]

/-- An example: `B ISA A` and `C ISA A`, so B and C are siblings under A. Their meet is the
    implicit `ISECT {B, C}` when A is not MULTITABLE, and none when it is. -/
inductive Ex | A | B | C deriving DecidableEq

def exLe : Ex → Ex → Bool
  | .A, .A | .B, .B | .C, .C | .B, .A | .C, .A => true
  | _, _ => false

example : compilerMeets [Ex.A, .B, .C] exLe (fun _ => false) .B .C = true := by decide
example : compilerMeets [Ex.A, .B, .C] exLe (fun c => c == .A) .B .C = false := by decide

end CompositionType
