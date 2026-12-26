{-# LANGUAGE TypeSynonymInstances #-}

module Ampersand.ADL1.Expression
  ( Expressions,
    anchorComplements,
    hasUnanchoredComplement,
    subst,
    primitives,
    subExpressions,
    isMp1,
    isEDcD,
    isPos,
    isNeg,
    deMorganERad,
    deMorganECps,
    deMorganEUni,
    deMorganEIsc,
    notCpl,
    isCpl,
    isFlipped,
    isFitForCrudC,
    isFitForCrudR,
    isFitForCrudU,
    isFitForCrudD,
    exprIsc2list,
    exprUni2list,
    exprCps2list,
    exprRad2list,
    exprPrd2list,
    insParentheses,
  )
where

import Ampersand.Basics
import Ampersand.Core.AbstractSyntaxTree
import RIO.List (delete, sortOn)
import qualified RIO.NonEmpty as NE
import qualified RIO.Set as Set

-- | The anchored-complement rewrite (issue #562).
--
--   The SQL generator translates a complement @-e@ that is not the direct
--   operand of an intersection or difference via the closed world V[A*B]:
--   a Cartesian product of two concept tables. When the complement occurs
--   inside an intersection that also has a complement-free member g (the
--   "anchor"), that product is avoidable: @g /\ -e = g - e@, which compiles
--   into an anti-join that only enumerates the tuples of g. The DBMS cannot
--   perform this rewrite itself, because the intersection members reach it
--   as separately materialized derived tables.
--
--   This pass pushes every anchor through unions and differences until each
--   reachable complement is absorbed into an anchored difference:
--
--     * R1 (absorb):     @g /\ -e          = g - e@
--     * R2 (distribute): @g /\ (p \/ q)    = (g /\ p) \/ (g /\ q)@,
--                        applied only when p or q contains a reachable
--                        complement (guard against pointless tree growth)
--     * R3 (push):       @g /\ (p - q)     = (g /\ p) - q@
--
--   R1 follows from @-e = V - e@ and @g /\ V = g@ (every well-typed term is
--   contained in V of its signature); R2 is distributivity; R3 is
--   associativity of @/\@ with @p - q = p /\ -q@. Each rule preserves the
--   signature of the term, so well-typedness is preserved. Termination: R1
--   removes a complement; R2 and R3 move an anchor strictly closer to the
--   complements in a finite tree. proofs/anchoredComplements/AnchoredRewrite.thy
--   machine-checks R1, R2 and R3 (Isabelle/HOL).
--
--   Complements that this pass cannot reach (no anchor available, or the
--   complement is hidden inside e.g. a composition) are left untouched; for
--   those the Cartesian product is semantically necessary.
anchorComplements :: Expression -> Expression
anchorComplements expr =
  case expr of
    EIsc {} -> anchorIsc . fmap anchorComplements . exprIsc2list $ expr
    EEqu (l, r) -> EEqu (anchorComplements l, anchorComplements r)
    EInc (l, r) -> EInc (anchorComplements l, anchorComplements r)
    EUni (l, r) -> EUni (anchorComplements l, anchorComplements r)
    EDif (l, r) -> EDif (anchorComplements l, anchorComplements r)
    ELrs (l, r) -> ELrs (anchorComplements l, anchorComplements r)
    ERrs (l, r) -> ERrs (anchorComplements l, anchorComplements r)
    EDia (l, r) -> EDia (anchorComplements l, anchorComplements r)
    ECps (l, r) -> ECps (anchorComplements l, anchorComplements r)
    ERad (l, r) -> ERad (anchorComplements l, anchorComplements r)
    EPrd (l, r) -> EPrd (anchorComplements l, anchorComplements r)
    EKl0 e -> EKl0 (anchorComplements e)
    EKl1 e -> EKl1 (anchorComplements e)
    EFlp e -> EFlp (anchorComplements e)
    ECpl e -> ECpl (anchorComplements e)
    EBrk e -> anchorComplements e
    EDcD {} -> expr
    EDcI {} -> expr
    EBin {} -> expr
    EDcV {} -> expr
    EMp1 {} -> expr
  where
    -- Rewrite one intersection, given its flattened members (each already
    -- rewritten). If a member with a reachable complement and an anchor are
    -- both present, fold the anchor through the needy members; otherwise the
    -- intersection is left as it is.
    anchorIsc :: NE.NonEmpty Expression -> Expression
    anchorIsc ms =
      case (needy, anchors) of
        (_ : _, g : _) ->
          intersect (foldl' anchor g needy NE.:| delete g rest)
        _ -> intersect members
      where
        members = exprIsc2list . intersect $ ms -- re-flatten: members rewritten by anchorComplements may be intersections again
        (needy, rest) = NE.partition hasReachableCpl members
        anchors = sortOn anchorRank . filter isAnchor $ rest
        intersect :: NE.NonEmpty Expression -> Expression
        intersect (h NE.:| tl) = foldl' (./\.) h tl

    -- Anchors must be complement-free and must not be shielded from this
    -- rewrite for other reasons: V *is* the Cartesian product, and Mp1
    -- members (singleton values) get dedicated, cheaper treatment in the
    -- SQL generator's intersection case.
    isAnchor :: Expression -> Bool
    isAnchor e = case e of
      EDcV {} -> False
      EMp1 {} -> False
      ECpl {} -> False
      _ -> not (hasReachableCpl e)

    -- Prefer a stored relation over other terms as the anchor: it is a
    -- directly indexed table and typically small.
    anchorRank :: Expression -> Int
    anchorRank e = case e of
      EDcD {} -> 0
      EFlp EDcD {} -> 0
      EDcI {} -> 1
      _ -> 2

    -- A complement counts as reachable when R1-R3 can move an anchor onto
    -- it: through unions, through intersections, and through the left-hand
    -- side of a difference. Complements of Mp1 and V are excluded: they do
    -- not make the SQL generator compute a Cartesian product.
    hasReachableCpl :: Expression -> Bool
    hasReachableCpl e = case e of
      ECpl EMp1 {} -> False
      ECpl EDcV {} -> False
      ECpl _ -> True
      EBrk x -> hasReachableCpl x
      EUni (l, r) -> hasReachableCpl l || hasReachableCpl r
      EIsc (l, r) -> hasReachableCpl l || hasReachableCpl r
      -- V - x is the image of the complement -x under the conjunctive normal form (issue #1814).
      EDif (EDcV {}, _) -> True
      EDif (l, _) -> hasReachableCpl l
      _ -> False

    -- anchor g m = an expression equivalent to g /\ m in which the anchor g
    -- has been pushed onto every reachable complement of m (rules R1-R3).
    anchor :: Expression -> Expression -> Expression
    anchor g m = case m of
      EBrk x -> anchor g x
      ECpl x
        | hasReachableCpl m -> g .-. x -- R1
      EUni (l, r)
        | hasReachableCpl m -> anchor g l .\/. anchor g r -- R2 (guarded)
      EDif (EDcV {}, x) -> g .-. x -- R1, absorb: g /\ (V - x) = g - x
      EDif (l, r)
        | hasReachableCpl l -> anchor g l .-. r -- R3
      EIsc {} -> anchorIsc (g NE.<| exprIsc2list m)
      _ -> g ./\. m

-- | True when the expression, offered to the SQL generator as it is, makes
--   the generator enumerate all pairs of two concept tables to compute a
--   complement. On the output of 'anchorComplements' this identifies exactly
--   the complements for which no anchor was available, so the product is
--   semantically necessary:
--
--     * a surviving @ECpl e@ node: it is compiled via the closed world
--       V[A*B] (except for the complements of a singleton value, of I and
--       of V, which have dedicated, product-free translations);
--     * a difference @V - e@: the image of an un-anchorable complement
--       under the conjunctive normal form, compiled with V as its
--       left-hand table.
--
--   The right-hand side of any other difference @l - e@ is a complement in
--   anchored position (an anti-join bounded by l), so it does not count;
--   its subexpressions are still inspected.
hasUnanchoredComplement :: Expression -> Bool
hasUnanchoredComplement expr =
  case expr of
    ECpl e -> case e of
      EMp1 {} -> False
      EDcV {} -> False
      EDcI {} -> False
      _ -> True
    EDif (l, r) -> isTopV l || hasUnanchoredComplement l || hasUnanchoredComplement r
    EEqu (l, r) -> hasUnanchoredComplement l || hasUnanchoredComplement r
    EInc (l, r) -> hasUnanchoredComplement l || hasUnanchoredComplement r
    EIsc (l, r) -> hasUnanchoredComplement l || hasUnanchoredComplement r
    EUni (l, r) -> hasUnanchoredComplement l || hasUnanchoredComplement r
    ELrs (l, r) -> hasUnanchoredComplement l || hasUnanchoredComplement r
    ERrs (l, r) -> hasUnanchoredComplement l || hasUnanchoredComplement r
    EDia (l, r) -> hasUnanchoredComplement l || hasUnanchoredComplement r
    ECps (l, r) -> hasUnanchoredComplement l || hasUnanchoredComplement r
    ERad (l, r) -> hasUnanchoredComplement l || hasUnanchoredComplement r
    EPrd (l, r) -> hasUnanchoredComplement l || hasUnanchoredComplement r
    EKl0 e -> hasUnanchoredComplement e
    EKl1 e -> hasUnanchoredComplement e
    EFlp e -> hasUnanchoredComplement e
    EBrk e -> hasUnanchoredComplement e
    EDcD {} -> False
    EDcI {} -> False
    EBin {} -> False
    EDcV {} -> False
    EMp1 {} -> False
  where
    isTopV :: Expression -> Bool
    isTopV (EDcV _) = True
    isTopV (EBrk e) = isTopV e
    isTopV _ = False

-- | subst is used to replace each occurrence of a relation
--   with an expression. The parameter expr will therefore be applied to a
--   term of the form Erel rel.
subst :: (Relation, Expression) -> Expression -> Expression
subst (decl, expr) = subs
  where
    subs (EEqu (l, r)) = EEqu (subs l, subs r)
    subs (EInc (l, r)) = EInc (subs l, subs r)
    subs (EIsc (l, r)) = EIsc (subs l, subs r)
    subs (EUni (l, r)) = EUni (subs l, subs r)
    subs (EDif (l, r)) = EDif (subs l, subs r)
    subs (ELrs (l, r)) = ELrs (subs l, subs r)
    subs (ERrs (l, r)) = ERrs (subs l, subs r)
    subs (EDia (l, r)) = EDia (subs l, subs r)
    subs (ECps (l, r)) = ECps (subs l, subs r)
    subs (ERad (l, r)) = ERad (subs l, subs r)
    subs (EPrd (l, r)) = EPrd (subs l, subs r)
    subs (EKl0 e) = EKl0 (subs e)
    subs (EKl1 e) = EKl1 (subs e)
    subs (EFlp e) = EFlp (subs e)
    subs (ECpl e) = ECpl (subs e)
    subs (EBrk e) = EBrk (subs e)
    subs e@(EDcD d)
      | d == decl = expr
      | otherwise = e
    subs e@EDcI {} = e
    subs e@EBin {} = e
    subs e@EDcV {} = e
    subs e@EMp1 {} = e

type Expressions = Set.Set Expression

primitives :: Expression -> Expressions
primitives expr =
  case expr of
    (EEqu (l, r)) -> primitives l `Set.union` primitives r
    (EInc (l, r)) -> primitives l `Set.union` primitives r
    (EIsc (l, r)) -> primitives l `Set.union` primitives r
    (EUni (l, r)) -> primitives l `Set.union` primitives r
    (EDif (l, r)) -> primitives l `Set.union` primitives r
    (ELrs (l, r)) -> primitives l `Set.union` primitives r
    (ERrs (l, r)) -> primitives l `Set.union` primitives r
    (EDia (l, r)) -> primitives l `Set.union` primitives r
    (ECps (l, r)) -> primitives l `Set.union` primitives r
    (ERad (l, r)) -> primitives l `Set.union` primitives r
    (EPrd (l, r)) -> primitives l `Set.union` primitives r
    (EKl0 e) -> primitives e
    (EKl1 e) -> primitives e
    (EFlp e) -> primitives e
    (ECpl e) -> primitives e
    (EBrk e) -> primitives e
    EDcD {} -> Set.singleton expr
    EDcI {} -> Set.singleton expr
    EBin {} -> Set.singleton expr
    EDcV {} -> Set.singleton expr
    EMp1 {} -> Set.singleton expr

subExpressions :: Expression -> Expressions
subExpressions expr =
  case expr of
    (EEqu (l, r)) -> Set.singleton expr `Set.union` subExpressions l `Set.union` subExpressions r
    (EInc (l, r)) -> Set.singleton expr `Set.union` subExpressions l `Set.union` subExpressions r
    (EIsc (l, r)) -> Set.singleton expr `Set.union` subExpressions l `Set.union` subExpressions r
    (EUni (l, r)) -> Set.singleton expr `Set.union` subExpressions l `Set.union` subExpressions r
    (EDif (l, r)) -> Set.singleton expr `Set.union` subExpressions l `Set.union` subExpressions r
    (ELrs (l, r)) -> Set.singleton expr `Set.union` subExpressions l `Set.union` subExpressions r
    (ERrs (l, r)) -> Set.singleton expr `Set.union` subExpressions l `Set.union` subExpressions r
    (EDia (l, r)) -> Set.singleton expr `Set.union` subExpressions l `Set.union` subExpressions r
    (ECps (l, r)) -> Set.singleton expr `Set.union` subExpressions l `Set.union` subExpressions r
    (ERad (l, r)) -> Set.singleton expr `Set.union` subExpressions l `Set.union` subExpressions r
    (EPrd (l, r)) -> Set.singleton expr `Set.union` subExpressions l `Set.union` subExpressions r
    (EKl0 e) -> Set.singleton expr `Set.union` subExpressions e
    (EKl1 e) -> Set.singleton expr `Set.union` subExpressions e
    (EFlp e) -> Set.singleton expr `Set.union` subExpressions e
    (ECpl e) -> Set.singleton expr `Set.union` subExpressions e
    (EBrk e) -> Set.singleton expr `Set.union` subExpressions e
    EDcD {} -> Set.singleton expr
    EDcI {} -> Set.singleton expr
    EBin {} -> Set.singleton expr
    EDcV {} -> Set.singleton expr
    EMp1 {} -> Set.singleton expr

-- | The rule of De Morgan requires care with respect to the complement.
--   The following function provides a function to manipulate with De Morgan correctly.
deMorganERad :: Expression -> Expression
deMorganERad (ECpl (ERad (l, r))) =
  notCpl (deMorganERad l) .:. notCpl (deMorganERad r)
deMorganERad (ERad (l, r)) =
  notCpl (notCpl (deMorganERad l) .:. notCpl (deMorganERad r))
deMorganERad e = e

deMorganECps :: Expression -> Expression
deMorganECps (ECpl (ECps (l, r))) =
  notCpl (deMorganECps l) .!. notCpl (deMorganECps r)
deMorganECps (ECps (l, r)) =
  notCpl (notCpl (deMorganECps l) .!. notCpl (deMorganECps r))
deMorganECps e = e

deMorganEUni :: Expression -> Expression
deMorganEUni (ECpl (EUni (l, r))) =
  notCpl (deMorganEUni l) ./\. notCpl (deMorganEUni r)
deMorganEUni (EUni (l, r)) =
  notCpl (notCpl (deMorganEUni l) ./\. notCpl (deMorganEUni r))
deMorganEUni e = e

deMorganEIsc :: Expression -> Expression
deMorganEIsc (ECpl (EIsc (l, r))) =
  notCpl (deMorganEIsc l) .\/. notCpl (deMorganEIsc r)
deMorganEIsc (EIsc (l, r)) =
  notCpl (notCpl (deMorganEIsc l) .\/. notCpl (deMorganEIsc r))
deMorganEIsc e = e

notCpl :: Expression -> Expression
notCpl (ECpl e) = e
notCpl e = ECpl e

isCpl :: Expression -> Bool
isCpl ECpl {} = True
isCpl _ = False

isPos :: Expression -> Bool
isPos = not . isNeg

isNeg :: Expression -> Bool
isNeg = isCpl

isMp1 :: Expression -> Bool
isMp1 EMp1 {} = True
isMp1 _ = False

isEDcD :: Expression -> Bool
isEDcD EDcD {} = True
isEDcD _ = False

isFlipped :: Expression -> Bool
isFlipped EFlp {} = True
isFlipped (EBrk e) = isFlipped e
isFlipped _ = False

-- | Function to determine that the term
--   could be used to create a new atom in its target concept
isFitForCrudC :: Expression -> Bool
isFitForCrudC expr =
  case expr of
    EFlp e -> isFitForCrudC e
    EBrk e -> isFitForCrudC e
    ECps (_, _) -> True
    EMp1 {} -> False
    _ -> True

-- EDcI{} -> True -- TODO: set to False when functionality of +menu is adapted from I[Cpt] to V[SESSION*Cpt] expressions (see Issue #884)

-- | Function to determine that the term
--   could be used to read the population of its target concept
isFitForCrudR :: Expression -> Bool
isFitForCrudR _ = True

-- | Function to determine that the term
--   could be used to insert or delete a pair in the population of a relation
isFitForCrudU :: Expression -> Bool
isFitForCrudU expr =
  case expr of
    EDcD {} -> True
    EFlp e -> isFitForCrudU e
    EBrk e -> isFitForCrudU e
    ECps (e, EDcI {}) -> isFitForCrudU e
    ECps (_, _) -> False
    _ -> False

-- | Function to determine that the term is simple, that it
--   could be used to update the population of a relation
isFitForCrudD :: Expression -> Bool
isFitForCrudD _ = True

exprIsc2list, exprUni2list, exprCps2list, exprRad2list, exprPrd2list :: Expression -> NE.NonEmpty Expression
exprIsc2list (EIsc (l, r)) = exprIsc2list l <> exprIsc2list r
exprIsc2list r = r NE.:| []
exprUni2list (EUni (l, r)) = exprUni2list l <> exprUni2list r
exprUni2list r = r NE.:| []
exprCps2list (ECps (l, r)) = exprCps2list l <> exprCps2list r
exprCps2list r = r NE.:| []
exprRad2list (ERad (l, r)) = exprRad2list l <> exprRad2list r
exprRad2list r = r NE.:| []
exprPrd2list (EPrd (l, r)) = exprPrd2list l <> exprPrd2list r
exprPrd2list r = r NE.:| []

insParentheses :: Expression -> Expression
insParentheses = insPar 0
  where
    wrap :: Integer -> Integer -> Expression -> Expression
    wrap i j e' = if i <= j then e' else EBrk (insPar 0 e')
    insPar :: Integer -> Expression -> Expression
    insPar i (EEqu (l, r)) = wrap i 0 (insPar 1 l .==. insPar 1 r)
    insPar i (EInc (l, r)) = wrap i 0 (insPar 1 l .|-. insPar 1 r)
    insPar i x@EIsc {} = wrap i 2 (foldr1 (./\.) (fmap (insPar 3) (exprIsc2list x)))
    insPar i x@EUni {} = wrap i 2 (foldr1 (.\/.) (fmap (insPar 3) (exprUni2list x)))
    insPar i (EDif (l, r)) = wrap i 4 (insPar 5 l .-. insPar 5 r)
    insPar i (ELrs (l, r)) = wrap i 6 (insPar 7 l ./. insPar 7 r)
    insPar i (ERrs (l, r)) = wrap i 6 (insPar 7 l .\. insPar 7 r)
    insPar i (EDia (l, r)) = wrap i 6 (insPar 7 l .<>. insPar 7 r)
    insPar i x@ECps {} = wrap i 8 (foldr1 (.:.) (fmap (insPar 9) (exprCps2list x)))
    insPar i x@ERad {} = wrap i 8 (foldr1 (.!.) (fmap (insPar 9) (exprRad2list x)))
    insPar i x@EPrd {} = wrap i 8 (foldr1 (.*.) (fmap (insPar 9) (exprPrd2list x)))
    insPar _ (EKl0 e) = EKl0 (insPar 10 e)
    insPar _ (EKl1 e) = EKl1 (insPar 10 e)
    insPar _ (EFlp e) = EFlp (insPar 10 e)
    insPar _ (ECpl e) = ECpl (insPar 10 e)
    insPar i (EBrk e) = insPar i e
    insPar _ x = x -- x@EDcD{} or EDcI{} or EDcV{} or EMp1{}
    foldr1 :: (Expression -> Expression -> Expression) -> NE.NonEmpty Expression -> Expression
    foldr1 fun nonempty = foldr fun (NE.last nonempty) (NE.init nonempty)
