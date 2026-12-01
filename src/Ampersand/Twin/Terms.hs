-- | Edits on the terms of a twin, as FormalAmpersand holds them.
--
-- The meatgrinder writes every term with the full signature of every relation in it
-- (see 'Ampersand.Core.A2P_Converters.aExpression2pTermPrim'), so that @owns;drives~@
-- reaches the population as @owns[Person*Realty];drives[Person*Car]~@.
-- In such a text every occurrence of a relation names the declaration it is bound to,
-- because a context has at most one relation with a given name and signature.
-- Renaming a declaration is therefore a syntactic edit of those texts:
-- the occurrences with the old name and the same signature get the new name, and no other occurrence changes.
-- An occurrence without a signature, which the meatgrinder never writes, is left alone.
module Ampersand.Twin.Terms
  ( readTerm,
    renameRelation,
    renameConcept,
    relationUses,
  )
where

import Ampersand.Basics
import Ampersand.Core.ParseTree
import Ampersand.Input.ADL1.CtxError (Guarded)
import Ampersand.Input.ADL1.Parser (pRule)
import Ampersand.Input.ADL1.ParsingLib (pEndOfFile, runParser)

-- | Reads the text of a term, the term of a rule included, which has @|-@ or @=@ at its top.
--   The whole text must be read, so that no part of the term is lost unnoticed.
readTerm ::
  -- | what the term belongs to, for error messages
  FilePath ->
  Text ->
  Guarded (Term TermPrim)
readTerm context = runParser (pRule <* pEndOfFile) context

-- | @renameRelation old sgn new@ gives every occurrence of the relation @old[sgn]@ the name @new@.
renameRelation :: Name -> P_Sign -> Name -> Term TermPrim -> Term TermPrim
renameRelation old sgn new = fmap prim
  where
    prim p = case p of
      PNamedR r | isBoundTo old sgn r -> PNamedR r {p_nrnm = new}
      PFlipped q -> PFlipped (prim q)
      _ -> p

-- | @renameConcept old new@ replaces the concept @old@ by @new@ wherever a term names a concept:
--   in the signature of a relation, and in @I[C]@, @V[C*D]@, an atom @'a'[C]@ and a typed operator.
--   Concept names are unique within a context, so every such place is the concept itself.
renameConcept :: Name -> Name -> Term TermPrim -> Term TermPrim
renameConcept old new = fmap prim
  where
    cpt c = case c of
      PCpt nm | nm == old -> PCpt new
      _ -> c
    prim p = case p of
      Pid o c -> Pid o (cpt c)
      Patm o v mc -> Patm o v (cpt <$> mc)
      Pfull o s t -> Pfull o (cpt s) (cpt t)
      PBind o oper c -> PBind o oper (cpt c)
      PNamedR r -> PNamedR r {p_mbSign = (\(P_Sign s t) -> P_Sign (cpt s) (cpt t)) <$> p_mbSign r}
      PFlipped q -> PFlipped (prim q)
      PI {} -> p
      PVee {} -> p
      PBin {} -> p

-- | The places where the relation @nm[sgn]@ occurs in a term, from left to right as the text reads.
--   The first one is where a link to the first use of the relation points.
relationUses :: Name -> P_Sign -> Term TermPrim -> [Origin]
relationUses nm sgn = foldMap uses
  where
    uses p = case p of
      PNamedR r | isBoundTo nm sgn r -> [origin r]
      PFlipped q -> uses q
      _ -> []

isBoundTo :: Name -> P_Sign -> P_NamedRel -> Bool
isBoundTo nm sgn r = name r == nm && p_mbSign r == Just sgn
