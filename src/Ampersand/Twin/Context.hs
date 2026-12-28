-- | Edits on the context of a twin, which is the P-structure of the script as the user wrote it.
--
-- A rename concerns one declaration of a relation, and with it every place that stands for that declaration:
-- the relations in the terms of rules (with their violations), identities, views, enforcements and interfaces,
-- the populations and the purposes.
-- A place with a signature stands for the declaration with that name and signature.
-- A place without one stands for the declaration that the typechecker bound it to ('Bindings');
-- when the typechecker never saw it, it stands for the only declaration with its name,
-- and when there are more, the rename is refused, because the place could be either.
module Ampersand.Twin.Context
  ( Binder (..),
    declarations,
    renameRelationIn,
  )
where

import Ampersand.Basics
import Ampersand.Core.ParseTree
import Ampersand.Core.ShowPStruct (showP)
import Ampersand.Input.ADL1.CtxError (Guarded, mkGenericParserError)
import Ampersand.Twin.Bindings (Bindings, namedRelsOf)
import qualified RIO.Map as Map

-- | What decides which declaration a place in the context stands for.
data Binder = Binder
  { binderBindings :: !Bindings,
    binderDeclarations :: ![P_Relation]
  }

-- | The declarations of relations in a context, in its patterns included.
declarations :: P_Context -> [P_Relation]
declarations ctx = ctx_ds ctx <> concatMap pt_dcs (ctx_pats ctx)

data Bound = Yes | No | Either' deriving (Eq)

-- | Whether a place stands for the declaration @d@.
--   A population may give the source and the target of its relation apart from the name,
--   which counts as a signature where it gives both and narrows the candidates where it gives one.
bindsTo :: Binder -> P_Relation -> (Maybe P_Concept, Maybe P_Concept) -> P_NamedRel -> Bound
bindsTo b d (hSrc, hTgt) r
  | Just o <- Map.lookup (origin r) (binderBindings b),
    Just bound <- listToMaybe [x | x <- binderDeclarations b, origin x == o] =
      if same bound d then Yes else No
  | name r /= dec_nm d = No
  | Just s <- p_mbSign r = if s == dec_sign d then Yes else No
  | otherwise = case nubSigns [x | x <- binderDeclarations b, dec_nm x == name r, fits x] of
      [s] | s == dec_sign d -> Yes
      ss | dec_sign d `notElem` ss -> No
      _ -> Either'
  where
    same x y = dec_nm x == dec_nm y && dec_sign x == dec_sign y
    fits x = maybe True (== pSrc (dec_sign x)) hSrc && maybe True (== pTgt (dec_sign x)) hTgt
    nubSigns = foldr (\x acc -> if dec_sign x `elem` acc then acc else dec_sign x : acc) []

-- | @renameRelationIn b d new ctx@ gives the declaration @d@ the name @new@, and with it every place that stands for @d@.
--   It is refused when a place without a signature could stand for @d@ as well as for another declaration.
renameRelationIn :: Binder -> P_Relation -> Name -> P_Context -> Guarded P_Context
renameRelationIn b d new ctx = case [r | (r, Either') <- uses] of
  r : _ ->
    mkGenericParserError (origin r)
      $ "The relation "
      <> fullName r
      <> " here fits more than one relation, so the Atlas cannot tell whether "
      <> fullName d
      <> showP (dec_sign d)
      <> " is meant. Give it a signature here first."
  [] -> pure (mapContext ctx)
  where
    decl x = if dec_nm x == dec_nm d && dec_sign x == dec_sign d then x {dec_nm = new} else x
    use r = if bindsTo b d (Nothing, Nothing) r == Yes then r {p_nrnm = new} else r
    prim p = case p of
      PNamedR r -> PNamedR (use r)
      PFlipped q -> PFlipped (prim q)
      _ -> p
    terms :: (Functor f) => f TermPrim -> f TermPrim
    terms = fmap prim
    purpose p = case pexObj p of
      PRef2Relation r -> p {pexObj = PRef2Relation (use r)}
      _ -> p
    population p = case p of
      P_RelPopu {p_nmdr = r, p_src = s, p_tgt = t}
        | bindsTo b d (s, t) r == Yes -> p {p_nmdr = r {p_nrnm = new}}
      _ -> p
    relation x = (decl x) {dec_records = terms <$> dec_records x}
    mapContext c =
      c
        { ctx_pats = inPattern <$> ctx_pats c,
          ctx_rs = terms <$> ctx_rs c,
          ctx_ds = relation <$> ctx_ds c,
          ctx_ks = terms <$> ctx_ks c,
          ctx_vs = terms <$> ctx_vs c,
          ctx_ifcs = (\ifc -> ifc {ifc_Obj = terms (ifc_Obj ifc)}) <$> ctx_ifcs c,
          ctx_ps = purpose <$> ctx_ps c,
          ctx_pops = population <$> ctx_pops c,
          ctx_enfs = terms <$> ctx_enfs c
        }
    inPattern pat =
      pat
        { pt_rls = terms <$> pt_rls pat,
          pt_dcs = relation <$> pt_dcs pat,
          pt_ids = terms <$> pt_ids pat,
          pt_vds = terms <$> pt_vds pat,
          pt_xps = purpose <$> pt_xps pat,
          pt_pop = population <$> pt_pop pat,
          pt_enfs = terms <$> pt_enfs pat
        }
    -- Every place that names a relation, with whether it stands for d.
    pats = ctx_pats ctx
    uses =
      [ (r, bindsTo b d (Nothing, Nothing) r)
        | r <-
            concat
              [ foldMap namedRelsOf (ctx_rs ctx <> concatMap pt_rls pats),
                foldMap namedRelsOf (ctx_ks ctx <> concatMap pt_ids pats),
                foldMap namedRelsOf (ctx_vs ctx <> concatMap pt_vds pats),
                foldMap (namedRelsOf . ifc_Obj) (ctx_ifcs ctx),
                foldMap namedRelsOf (ctx_enfs ctx <> concatMap pt_enfs pats),
                foldMap (foldMap namedRelsOf . dec_records) (declarations ctx),
                [r | p <- ctx_ps ctx <> concatMap pt_xps pats, PRef2Relation r <- [pexObj p]]
              ]
      ]
        <> [ (r, bindsTo b d (s, t) r)
             | P_RelPopu {p_nmdr = r, p_src = s, p_tgt = t} <- ctx_pops ctx <> concatMap pt_pop pats
           ]
