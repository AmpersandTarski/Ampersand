-- | Which declaration every relation in a script stands for, as the typechecker decided it.
--
-- A twin holds the context as the user wrote it, so a relation in a term may have no signature,
-- as in @owns;owns~@ while the script declares @owns[Person*Realty]@ and @owns[Company*Realty]@.
-- Only the typechecker knows which declaration such an occurrence is bound to.
-- Its verdict is in the A-structure, but an expression there no longer has the origin of its occurrences.
-- So the bindings pair the occurrences of a statement in the P-structure, from left to right,
-- with the relations of the same statement in the A-structure, in the same order.
-- A statement whose two lists differ in length or in a name, because the typechecker rewrote its term
-- (as it does with @r%@), gets no bindings; its occurrences are then bound by name and signature alone.
module Ampersand.Twin.Bindings
  ( Bindings,
    bindings,
    namedRelsOf,
  )
where

import Ampersand.ADL1.Expression ()
import Ampersand.Basics
import Ampersand.Core.AbstractSyntaxTree
import Ampersand.Core.ParseTree
import Data.Data (cast)
import qualified RIO.Map as Map
import qualified RIO.Set as Set

-- | For an occurrence of a relation, by its origin, the origin of the declaration it is bound to.
--   For a purpose of a relation, the occurrence is the relation that the purpose names.
type Bindings = Map.Map Origin Origin

-- | The bindings of every occurrence of a relation in a context that typechecked into the given A-structure.
bindings :: P_Context -> A_Context -> Bindings
bindings pCtx aCtx =
  Map.fromList
    $ concat
      [ byName rr_nm namedRelsOf rrnm (pRules pCtx) aRules (\a -> relLeaves (formalExpression a) <> foldMap (foldMap relLeaves) (rrviol a)),
        byName ix_name namedRelsOf idName (pIdents pCtx) aIdents (foldMap relLeaves . identityAts),
        byName vd_nm namedRelsOf vdname (pViews pCtx) aViews (concatMap relLeaves . vdats),
        byName ifc_Name (namedRelsOf . ifc_Obj) ifcname (ctx_ifcs pCtx) (ctxifcs aCtx) (objLeaves . ifcObj),
        byOrigin (pEnforces pCtx) aEnforces (\a -> enfRel a : relLeaves (enfExpr a)),
        purposes
      ]
  where
    aRules = Set.toList (ctxrs aCtx) <> concatMap (Set.toList . ptrls) (ctxpats aCtx)
    aIdents = ctxks aCtx <> concatMap ptids (ctxpats aCtx)
    aViews = ctxvs aCtx <> concatMap ptvds (ctxpats aCtx)
    aEnforces = ctxEnforces aCtx <> concatMap ptenfs (ctxpats aCtx)
    aPurposes = ctxps aCtx <> concatMap ptxps (ctxpats aCtx)
    byName ::
      (p -> Name) ->
      (p -> [P_NamedRel]) ->
      (a -> Name) ->
      [p] ->
      [a] ->
      (a -> [Relation]) ->
      [(Origin, Origin)]
    byName pName pLeaves aName ps as aLeaves =
      let aMap = Map.fromList [(aName a, a) | a <- as]
       in concat [pairUp (pLeaves p) (aLeaves a) | p <- ps, Just a <- [Map.lookup (pName p) aMap]]
    byOrigin ps as aLeaves =
      let aMap = Map.fromList [(origin a, a) | a <- as]
       in concat [pairUp (namedRelsOf p) (aLeaves a) | p <- ps, Just a <- [Map.lookup (origin p) aMap]]
    purposes =
      let aMap = Map.fromList [(origin a, d) | a <- aPurposes, ExplRelation d <- [explObj a]]
       in [ (origin r, origin d)
            | p <- pPurposes pCtx,
              PRef2Relation r <- [pexObj p],
              Just d <- [Map.lookup (origin p) aMap],
              name r == name d
          ]

-- | Pairs occurrences with relations when both lists tell the same story.
pairUp :: [P_NamedRel] -> [Relation] -> [(Origin, Origin)]
pairUp ps as
  | length ps == length as && and (zipWith (\p a -> name p == name a) ps as) = zipWith (\p a -> (origin p, origin a)) ps as
  | otherwise = []

-- | The occurrences of relations in a statement, from left to right.
namedRelsOf :: (Foldable f) => f TermPrim -> [P_NamedRel]
namedRelsOf = foldMap prim
  where
    prim p = case p of
      PNamedR r -> [r]
      PFlipped q -> prim q
      _ -> []

-- | The relations in an A-structure, from left to right.
--   It does not look inside a relation, which holds no occurrences.
relLeaves :: (Data a) => a -> [Relation]
relLeaves x = case cast x of
  Just (EDcD d) -> [d]
  Just _ -> concat (gmapQ relLeaves x)
  Nothing -> case (cast x :: Maybe Relation) of
    Just _ -> []
    Nothing -> concat (gmapQ relLeaves x)

-- | The relations in a box of an interface, from left to right: its term, then the items of its sub-interface.
objLeaves :: ObjectDef -> [Relation]
objLeaves obj = relLeaves (objExpression obj) <> foldMap sub (objmsub obj)
  where
    sub si = case si of
      Box {siObjs = items} -> concat [objLeaves o | BxExpr o <- items]
      InterfaceRef {} -> []

pRules :: P_Context -> [P_Rule TermPrim]
pRules ctx = ctx_rs ctx <> concatMap pt_rls (ctx_pats ctx)

pIdents :: P_Context -> [P_IdentDef]
pIdents ctx = ctx_ks ctx <> concatMap pt_ids (ctx_pats ctx)

pViews :: P_Context -> [P_ViewDef]
pViews ctx = ctx_vs ctx <> concatMap pt_vds (ctx_pats ctx)

pEnforces :: P_Context -> [P_Enforce TermPrim]
pEnforces ctx = ctx_enfs ctx <> concatMap pt_enfs (ctx_pats ctx)

pPurposes :: P_Context -> [PPurpose]
pPurposes ctx = ctx_ps ctx <> concatMap pt_xps (ctx_pats ctx)
